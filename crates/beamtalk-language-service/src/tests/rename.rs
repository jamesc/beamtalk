// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Static rename planning (BT-5007): class rename across files, unary / binary
//! / keyword selector rename, nested sends in keyword arguments, the confirmed
//! vs candidate split (ADR 0114), overrides, and every refusal.

use super::common::*;

/// Builds a service from `(path, source)` pairs. Exactly one source holds an
/// `@@` caret marker, removed before indexing; returns its file and position.
fn setup(files: &[(&str, &str)]) -> (SimpleLanguageService, Utf8PathBuf, Position) {
    let mut service = SimpleLanguageService::new();
    let mut caret = None;
    for (path, text) in files {
        let path = Utf8PathBuf::from(*path);
        let text = if let Some(at) = text.find("@@") {
            let before = &text[..at];
            let line = u32::try_from(before.matches('\n').count()).unwrap();
            let col =
                u32::try_from(before.len() - before.rfind('\n').map_or(0, |i| i + 1)).unwrap();
            caret = Some((path.clone(), Position::new(line, col)));
            text.replacen("@@", "", 1)
        } else {
            (*text).to_string()
        };
        service.update_file(path, text);
    }
    let (file, pos) = caret.expect("one source needs an @@ caret");
    (service, file, pos)
}

/// Applies `edits` for one file to the service's current text of it.
fn apply(service: &SimpleLanguageService, file: &str, edits: &[RenameEdit]) -> String {
    let file = Utf8PathBuf::from(file);
    let mut text = service.file_source(&file).expect("file indexed");
    let mut mine: Vec<&RenameEdit> = edits.iter().filter(|e| e.file == file).collect();
    mine.sort_by_key(|e| std::cmp::Reverse(e.span.start()));
    for e in mine {
        text.replace_range(e.span.start() as usize..e.span.end() as usize, &e.new_text);
    }
    text
}

fn candidate_edits(plan: &RenamePlan) -> Vec<RenameEdit> {
    plan.candidates.iter().flatten().cloned().collect()
}

#[test]
fn class_rename_covers_declaration_and_references_across_files() {
    let (svc, file, pos) = setup(&[
        ("/p/Counter.bt", "Object subclass: Coun@@ter\n  inc => 1\n"),
        (
            "/p/use.bt",
            "Counter subclass: Sub\n  make => Counter new\n  twin: other :: Counter => other\n",
        ),
    ]);
    let plan = svc.plan_rename(&file, pos, "Tally").expect("plan");
    assert!(plan.candidates.is_empty());
    assert_eq!(
        apply(&svc, "/p/Counter.bt", &plan.confirmed),
        "Object subclass: Tally\n  inc => 1\n"
    );
    assert_eq!(
        apply(&svc, "/p/use.bt", &plan.confirmed),
        "Tally subclass: Sub\n  make => Tally new\n  twin: other :: Tally => other\n"
    );
    let mv = plan.file_move.expect("file named after the class moves");
    assert_eq!(mv.from, "/p/Counter.bt");
    assert_eq!(mv.to, "/p/Tally.bt");
}

#[test]
fn class_rename_from_a_reference_site_and_no_move_when_file_name_differs() {
    let (svc, file, pos) = setup(&[
        ("/p/models.bt", "Object subclass: Counter\n  inc => 1\n"),
        ("/p/use.bt", "x := Coun@@ter new\n"),
    ]);
    let plan = svc.plan_rename(&file, pos, "Tally").expect("plan");
    assert!(plan.file_move.is_none());
    assert_eq!(
        apply(&svc, "/p/use.bt", &plan.confirmed),
        "x := Tally new\n"
    );
    assert_eq!(
        apply(&svc, "/p/models.bt", &plan.confirmed),
        "Object subclass: Tally\n  inc => 1\n"
    );
}

#[test]
fn class_rename_refuses_collision_invalid_name_and_target_file() {
    let (svc, file, pos) = setup(&[
        ("/p/Counter.bt", "Object subclass: Coun@@ter\n  inc => 1\n"),
        ("/p/Other.bt", "Object subclass: Other\n  go => 1\n"),
    ]);
    let err = svc.plan_rename(&file, pos, "Other").unwrap_err();
    assert!(err.message.contains("already exists"), "{}", err.message);
    let err = svc.plan_rename(&file, pos, "tally").unwrap_err();
    assert!(
        err.message.contains("not a valid class name"),
        "{}",
        err.message
    );
    let err = svc.plan_rename(&file, pos, "Counter").unwrap_err();
    assert!(err.message.contains("same"), "{}", err.message);
}

#[test]
fn class_rename_refuses_stdlib_class() {
    let (mut svc, file, pos) = setup(&[
        ("/std/Widget.bt", "Object subclass: Wid@@get\n  go => 1\n"),
        ("/p/use.bt", "Widget new\n"),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/Widget.bt"));
    let err = svc.prepare_rename(&file, pos).unwrap_err();
    assert!(err.message.contains("standard library"), "{}", err.message);
    assert!(svc.plan_rename(&file, pos, "Gadget").is_err());
}

#[test]
fn class_rename_refuses_dependency_class() {
    let (svc, file, pos) = setup(&[
        (
            "/p/_build/deps/json/src/Parser.bt",
            "Object subclass: Par@@ser\n  go => 1\n",
        ),
        ("/p/use.bt", "Parser new\n"),
    ]);
    let err = svc.prepare_rename(&file, pos).unwrap_err();
    assert!(err.message.contains("dependency"), "{}", err.message);
}

#[test]
fn prepare_rename_refuses_literals_keywords_and_locals() {
    for src in [
        "x := 4@@2\n",
        "x := 'he@@llo'\n",
        "Object subclass: Foo\n  bar: a =>\n    t := a.\n    @@t\n",
        "@@\n",
    ] {
        let (svc, file, pos) = setup(&[("/p/a.bt", src)]);
        let err = svc.prepare_rename(&file, pos).unwrap_err();
        assert!(
            err.message.contains("Only class names"),
            "{src}: {}",
            err.message
        );
    }
}

#[test]
fn prepare_rename_returns_token_and_whole_selector_placeholder() {
    let (svc, file, pos) = setup(&[("/p/a.bt", "Object subclass: Foo\n  at: i put@@: v => v\n")]);
    let prepared = svc.prepare_rename(&file, pos).expect("prepared");
    assert_eq!(prepared.placeholder, "at:put:");
    assert_eq!(prepared.kind, RenameKind::Selector);
    let src = svc.file_source(&file).unwrap();
    assert_eq!(
        &src[prepared.span.start() as usize..prepared.span.end() as usize],
        "put:"
    );
}

#[test]
fn unary_selector_rename_splits_confirmed_and_candidates() {
    let (svc, file, pos) = setup(&[
        (
            "/p/Counter.bt",
            "Object subclass: Counter\n  inc@@rement => 1\n  twice => self increment + self increment\n  other => self class increment\n",
        ),
        (
            "/p/Sub.bt",
            "Counter subclass: Sub\n  more => super increment\n",
        ),
        ("/p/use.bt", "x := Counter new increment\n"),
    ]);
    let plan = svc.plan_rename(&file, pos, "bump").expect("plan");
    assert_eq!(
        apply(&svc, "/p/Counter.bt", &plan.confirmed),
        "Object subclass: Counter\n  bump => 1\n  twice => self bump + self bump\n  other => self class increment\n"
    );
    assert_eq!(
        apply(&svc, "/p/Sub.bt", &plan.confirmed),
        "Counter subclass: Sub\n  more => super bump\n"
    );
    // The external send and the class-side `self class increment` are candidates.
    assert_eq!(
        apply(&svc, "/p/use.bt", &plan.confirmed),
        "x := Counter new increment\n"
    );
    assert_eq!(
        apply(&svc, "/p/use.bt", &candidate_edits(&plan)),
        "x := Counter new bump\n"
    );
    assert_eq!(plan.candidates.len(), 2);
}

#[test]
fn binary_selector_rename() {
    let (svc, file, pos) = setup(&[(
        "/p/Vec.bt",
        "Object subclass: Vec\n  @@+ other => other\n  double => self + self\n  twice: v => v + v\n",
    )]);
    let plan = svc.plan_rename(&file, pos, "plus").unwrap_err();
    assert!(plan.message.contains("binary selector"), "{}", plan.message);
    let plan = svc.plan_rename(&file, pos, "<+>").expect("plan");
    assert_eq!(
        apply(&svc, "/p/Vec.bt", &plan.confirmed),
        "Object subclass: Vec\n  <+> other => other\n  double => self <+> self\n  twice: v => v + v\n"
    );
    assert_eq!(
        apply(&svc, "/p/Vec.bt", &candidate_edits(&plan)),
        "Object subclass: Vec\n  + other => other\n  double => self + self\n  twice: v => v <+> v\n"
    );
}

#[test]
fn keyword_selector_rename_edits_token_spans_with_nested_sends() {
    let (svc, file, pos) = setup(&[
        (
            "/p/Box.bt",
            "Object subclass: Box\n  at: i pu@@t: v => v\n  fill => self at: (self at: 1 put: 2) put: (self at: 3 put: 4)\n  text => 'at: put:'\n",
        ),
        ("/p/use.bt", "d at: 1 put: (d at: 2 put: 3)\n"),
    ]);
    // Arity must match.
    assert!(svc.plan_rename(&file, pos, "store:").is_err());
    let plan = svc.plan_rename(&file, pos, "set:to:").expect("plan");
    assert_eq!(
        apply(&svc, "/p/Box.bt", &plan.confirmed),
        "Object subclass: Box\n  set: i to: v => v\n  fill => self set: (self set: 1 to: 2) to: (self set: 3 to: 4)\n  text => 'at: put:'\n"
    );
    assert_eq!(
        apply(&svc, "/p/use.bt", &candidate_edits(&plan)),
        "d set: 1 to: (d set: 2 to: 3)\n"
    );
}

#[test]
fn cascade_messages_are_found() {
    let (svc, file, pos) = setup(&[(
        "/p/a.bt",
        "Object subclass: Foo\n  g@@o => 1\n  run => self go; go\n  ext => x go; go\n",
    )]);
    let plan = svc.plan_rename(&file, pos, "stop").expect("plan");
    assert_eq!(
        apply(&svc, "/p/a.bt", &plan.confirmed),
        "Object subclass: Foo\n  stop => 1\n  run => self stop; stop\n  ext => x go; go\n"
    );
    assert_eq!(plan.candidates.len(), 2);
}

#[test]
fn override_in_subclass_is_renamed_with_the_family_and_its_self_and_super_sends() {
    let (svc, file, pos) = setup(&[
        (
            "/p/Base.bt",
            "Object subclass: Base\n  gr@@eet => 1\n  hello => self greet\n",
        ),
        (
            "/p/Sub.bt",
            "Base subclass: Sub\n  greet => super greet\n  hi => self greet\n",
        ),
    ]);
    let plan = svc.plan_rename(&file, pos, "salute").expect("plan");
    assert_eq!(
        apply(&svc, "/p/Base.bt", &plan.confirmed),
        "Object subclass: Base\n  salute => 1\n  hello => self salute\n"
    );
    assert_eq!(
        apply(&svc, "/p/Sub.bt", &plan.confirmed),
        "Base subclass: Sub\n  salute => super salute\n  hi => self salute\n"
    );
    assert!(plan.candidates.is_empty());
}

/// BT-5879: the UAT repro. Renaming `speak` on the declaring class edits the
/// declaration, the subclass override and the `self speak` send.
#[test]
fn renaming_a_declaration_edits_the_override_and_the_send() {
    let (svc, file, pos) = setup(&[
        (
            "/w/src/animal.bt",
            "Actor subclass: Animal\n  @@speak -> String => \"...\"\n  describe -> String => self speak\n",
        ),
        (
            "/w/src/dog.bt",
            "Animal subclass: Dog\n  speak -> String => \"woof\"\n",
        ),
    ]);
    let plan = svc.plan_rename(&file, pos, "talk").expect("plan");
    assert_eq!(
        apply(&svc, "/w/src/animal.bt", &plan.confirmed),
        "Actor subclass: Animal\n  talk -> String => \"...\"\n  describe -> String => self talk\n"
    );
    assert_eq!(
        apply(&svc, "/w/src/dog.bt", &plan.confirmed),
        "Animal subclass: Dog\n  talk -> String => \"woof\"\n"
    );
    assert!(plan.candidates.is_empty());
}

#[test]
fn self_send_in_superclass_is_a_candidate_and_unrelated_class_is_untouched() {
    let (svc, file, pos) = setup(&[
        ("/p/A.bt", "Object subclass: A\n  g@@o => 1\n"),
        ("/p/B.bt", "A subclass: B\n  go => 2\n  run => self go\n"),
        ("/p/T.bt", "Object subclass: T\n  tick => self go\n"),
    ]);
    // Renaming A>>go renames B's override and B's `self go` with it; T is
    // unrelated, so its send is only a candidate.
    let plan = svc.plan_rename(&file, pos, "walk").expect("plan");
    assert_eq!(
        apply(&svc, "/p/A.bt", &plan.confirmed),
        "Object subclass: A\n  walk => 1\n"
    );
    assert_eq!(
        apply(&svc, "/p/B.bt", &plan.confirmed),
        "A subclass: B\n  walk => 2\n  run => self walk\n"
    );
    assert_eq!(
        apply(&svc, "/p/T.bt", &plan.confirmed),
        "Object subclass: T\n  tick => self go\n"
    );
    assert_eq!(plan.candidates.len(), 1);
}

#[test]
fn renaming_an_override_is_refused_rather_than_detaching_it() {
    // Before BT-5079 this renamed B>>go and its `self go` sends, leaving
    // A>>go (and every caller that reaches it) behind.
    let (svc, file, pos) = setup(&[
        ("/p/A.bt", "Object subclass: A\n  go => 1\n"),
        ("/p/B.bt", "A subclass: B\n  g@@o => 2\n  run => self go\n"),
    ]);
    let err = svc.plan_rename(&file, pos, "walk").unwrap_err();
    assert!(err.message.contains("overrides"), "{}", err.message);
}

#[test]
fn class_side_and_instance_side_are_distinct() {
    let (svc, file, pos) = setup(&[(
        "/p/a.bt",
        "Object subclass: Foo\n  class ma@@ke => self new\n  other => self make\n  class again => self make\n",
    )]);
    let plan = svc.plan_rename(&file, pos, "build").expect("plan");
    assert_eq!(
        apply(&svc, "/p/a.bt", &plan.confirmed),
        "Object subclass: Foo\n  class build => self new\n  other => self make\n  class again => self build\n"
    );
    assert_eq!(plan.candidates.len(), 1);
}

#[test]
fn selector_rename_refuses_collision_and_ambiguity_and_stdlib() {
    let (svc, file, pos) = setup(&[(
        "/p/a.bt",
        "Object subclass: Foo\n  g@@o => 1\n  stop => 2\n",
    )]);
    let err = svc.plan_rename(&file, pos, "stop").unwrap_err();
    assert!(err.message.contains("already defines"), "{}", err.message);

    // A send whose selector several classes define is ambiguous.
    let (svc, file, pos) = setup(&[
        ("/p/a.bt", "Object subclass: A\n  go => 1\n"),
        ("/p/b.bt", "Object subclass: B\n  go => 1\n"),
        ("/p/use.bt", "x g@@o\n"),
    ]);
    let err = svc.prepare_rename(&file, pos).unwrap_err();
    assert!(err.message.contains("several classes"), "{}", err.message);

    // A selector defined only in the stdlib is refused.
    let (mut svc, file, pos) = setup(&[
        ("/std/S.bt", "Object subclass: S\n  size => 0\n"),
        ("/p/use.bt", "x si@@ze\n"),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/S.bt"));
    let err = svc.prepare_rename(&file, pos).unwrap_err();
    assert!(err.message.contains("standard library"), "{}", err.message);
}

#[test]
fn send_cursor_resolves_the_unique_defining_class() {
    let (svc, file, pos) = setup(&[
        ("/p/a.bt", "Object subclass: A\n  go => 1\n"),
        ("/p/use.bt", "x g@@o\n"),
    ]);
    let plan = svc.plan_rename(&file, pos, "walk").expect("plan");
    assert_eq!(
        apply(&svc, "/p/a.bt", &plan.confirmed),
        "Object subclass: A\n  walk => 1\n"
    );
    assert_eq!(
        apply(&svc, "/p/use.bt", &candidate_edits(&plan)),
        "x walk\n"
    );
}

// ---- BT-5079: inheritance, state defaults, package qualifiers, perform sites ----

#[test]
fn selector_rename_refuses_when_an_ancestor_defines_the_old_selector() {
    // `Sub>>size` overrides `Base>>size`: renaming only Sub's copy would
    // silently detach the override (callers still reach `Base>>size`).
    let (svc, file, pos) = setup(&[
        ("/p/Base.bt", "Object subclass: Base\n  size => 1\n"),
        ("/p/Sub.bt", "Base subclass: Sub\n  si@@ze => 2\n"),
    ]);
    let err = svc.plan_rename(&file, pos, "count").unwrap_err();
    assert_eq!(
        err.message,
        refusal_text(
            "ancestor_override_template",
            &[
                ("{old}", "size"),
                ("{class}", "Sub"),
                ("{ancestor}", "Base")
            ]
        )
    );
}

#[test]
fn selector_rename_refuses_when_a_stdlib_ancestor_defines_the_old_selector() {
    let (mut svc, file, pos) = setup(&[
        ("/std/Coll.bt", "Object subclass: Coll\n  size => 0\n"),
        ("/p/Sub.bt", "Coll subclass: Sub\n  si@@ze => 2\n"),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/Coll.bt"));
    let err = svc.plan_rename(&file, pos, "count").unwrap_err();
    assert!(err.message.contains("overrides"), "{}", err.message);
}

#[test]
fn selector_rename_refuses_new_name_defined_by_an_ancestor_or_descendant() {
    let (svc, file, pos) = setup(&[
        ("/p/Base.bt", "Object subclass: Base\n  bar => 1\n"),
        ("/p/Sub.bt", "Base subclass: Sub\n  fo@@o => 2\n"),
    ]);
    let err = svc.plan_rename(&file, pos, "bar").unwrap_err();
    assert_eq!(
        err.message,
        refusal_text(
            "ancestor_defines_new_template",
            &[("{old}", "foo"), ("{new}", "bar"), ("{ancestor}", "Base")]
        )
    );

    let (svc, file, pos) = setup(&[
        ("/p/Base.bt", "Object subclass: Base\n  fo@@o => 1\n"),
        ("/p/Sub.bt", "Base subclass: Sub\n  bar => 2\n"),
    ]);
    let err = svc.plan_rename(&file, pos, "bar").unwrap_err();
    assert!(err.message.contains("Sub"), "{}", err.message);

    // The other side is unaffected.
    let (svc, file, pos) = setup(&[
        ("/p/Base.bt", "Object subclass: Base\n  fo@@o => 1\n"),
        ("/p/Sub.bt", "Base subclass: Sub\n  class bar => 2\n"),
    ]);
    svc.plan_rename(&file, pos, "bar")
        .expect("other side is fine");
}

#[test]
fn class_rename_reaches_a_class_used_only_in_a_state_default() {
    let (svc, file, pos) = setup(&[
        ("/p/models.bt", "Object subclass: St@@ack\n  push => 1\n"),
        (
            "/p/Holder.bt",
            "Object subclass: Holder\n  state: s = Stack new\n  state: cv = Stack new\n  get => s\n",
        ),
    ]);
    let plan = svc.plan_rename(&file, pos, "Pile").expect("plan");
    let out = apply(&svc, "/p/Holder.bt", &plan.confirmed);
    assert!(!out.contains("Stack"), "dangling reference left: {out}");
}

#[test]
fn class_rename_skips_references_qualified_by_another_package() {
    let (mut svc, file, pos) = setup(&[
        ("/p/Json.bt", "Object subclass: Js@@on\n  go => 1\n"),
        (
            "/p/use.bt",
            "Object subclass: Use\n  a => Json new\n  b => http@Json new\n",
        ),
    ]);
    svc.set_root_packages(vec![(Utf8PathBuf::from("/p"), "mine".into())]);
    let plan = svc.plan_rename(&file, pos, "Doc").expect("plan");
    assert_eq!(
        apply(&svc, "/p/use.bt", &plan.confirmed),
        "Object subclass: Use\n  a => Doc new\n  b => http@Json new\n"
    );
}

/// BT-7398: also where the name is a type.
#[test]
fn class_rename_keeps_the_package_of_a_qualified_type() {
    let (mut svc, file, pos) = setup(&[
        ("/p/Json.bt", "Object subclass: Js@@on\n  go => 1\n"),
        (
            "/p/use.bt",
            "Object subclass: Use\n  a: x :: mine@Json -> http@Json => x match: [y :: mine@Json -> y]\n",
        ),
    ]);
    svc.set_root_packages(vec![(Utf8PathBuf::from("/p"), "mine".into())]);
    let plan = svc.plan_rename(&file, pos, "Doc").expect("plan");
    assert_eq!(
        apply(&svc, "/p/use.bt", &plan.confirmed),
        "Object subclass: Use\n  a: x :: mine@Doc -> http@Json => x match: [y :: mine@Doc -> y]\n"
    );
}

#[test]
fn selector_rename_reports_symbols_and_perform_arguments_as_candidates() {
    let (svc, file, pos) = setup(&[(
        "/p/a.bt",
        "Object subclass: Foo\n  g@@o => 1\n  a => self perform: #go\n  b => self respondsTo: #go\n  c => #go\n",
    )]);
    let plan = svc.plan_rename(&file, pos, "walk").expect("plan");
    let cands = candidate_edits(&plan);
    let out = apply(&svc, "/p/a.bt", &cands);
    assert!(
        out.contains("perform: #walk") && out.contains("respondsTo: #walk"),
        "{out}"
    );
    // A bare symbol literal elsewhere is also a candidate.
    assert!(out.contains("c => #walk"), "{out}");
    // Never applied by default.
    assert!(!apply(&svc, "/p/a.bt", &plan.confirmed).contains("#walk"));
}

#[test]
fn caret_directly_after_an_identifier_is_outside_it_for_every_request() {
    // BT-5079 decision: identifier hit tests are half-open `[start, end)` in
    // rename, prepareRename, definition, hover and references, matching the
    // pinned definition behaviour. `Foo|` is not on `Foo`; `|Foo` and `Fo|o` are.
    let mut svc = SimpleLanguageService::new();
    let file = Utf8PathBuf::from("/p/a.bt");
    svc.update_file(
        file.clone(),
        "Object subclass: Foo\n  go => 1\n\nx := Foo\n".to_string(),
    );
    let end = Position::new(3, 8); // directly after `Foo`
    let start = Position::new(3, 5);
    assert!(svc.prepare_rename(&file, end).is_err());
    assert!(svc.plan_rename(&file, end, "Bar").is_err());
    assert!(svc.goto_definition(&file, end).is_none());
    let h = svc.hover(&file, end);
    assert!(h.is_none(), "{h:?}");
    assert!(svc.find_references(&file, end).is_empty());
    for pos in [start, Position::new(3, 7)] {
        assert!(svc.prepare_rename(&file, pos).is_ok());
        assert!(svc.plan_rename(&file, pos, "Bar").is_ok());
        assert!(svc.goto_definition(&file, pos).is_some());
        assert!(svc.hover(&file, pos).is_some());
        assert!(!svc.find_references(&file, pos).is_empty());
    }
}

#[test]
fn find_references_skips_references_qualified_by_another_package() {
    let mut svc = SimpleLanguageService::new();
    svc.set_root_packages(vec![(Utf8PathBuf::from("/p"), "mine".into())]);
    let json = Utf8PathBuf::from("/p/Json.bt");
    let usage = Utf8PathBuf::from("/p/use.bt");
    svc.update_file(
        json.clone(),
        "Object subclass: Json\n  go => 1\n".to_string(),
    );
    svc.update_file(
        usage.clone(),
        "Object subclass: Use\n  a => Json new\n  b => http@Json new\n  c => mine@Json new\n"
            .to_string(),
    );
    let refs = svc.find_references(&json, Position::new(0, 20));
    let in_use: Vec<u32> = refs
        .iter()
        .filter(|l| l.file == usage)
        .map(|l| l.span.start())
        .collect();
    let text = svc.file_source(&usage).unwrap();
    let lines: Vec<&str> = in_use
        .iter()
        .map(|s| {
            let line_start = text[..*s as usize].rfind('\n').map_or(0, |i| i + 1);
            text[line_start..].lines().next().unwrap().trim()
        })
        .collect();
    assert_eq!(lines, ["a => Json new", "c => mine@Json new"], "{refs:?}");
}

#[test]
fn protocol_rename_covers_uses_clause_and_native_declaration() {
    let (svc, file, pos) = setup(&[
        (
            "/p/Prot.bt",
            "Protocol define: Pri@@ntable\n  show -> String\n",
        ),
        (
            "/p/Widget.bt",
            "Object subclass: Widget\n  uses: Printable\n  go => 1\n",
        ),
        (
            "/p/stubs/ffi.bt",
            "declare native: lists\n  wrap: x :: Printable -> Printable\n",
        ),
    ]);
    let plan = svc.plan_rename(&file, pos, "Showable").expect("plan");
    assert_eq!(
        apply(&svc, "/p/Widget.bt", &plan.confirmed),
        "Object subclass: Widget\n  uses: Showable\n  go => 1\n"
    );
    assert_eq!(
        apply(&svc, "/p/stubs/ffi.bt", &plan.confirmed),
        "declare native: lists\n  wrap: x :: Showable -> Showable\n"
    );
}

#[test]
fn selector_rename_never_edits_read_only_files() {
    let (mut svc, file, pos) = setup(&[
        ("/p/A.bt", "Object subclass: A\n  g@@o => 1\n"),
        (
            "/std/S.bt",
            "Object subclass: S\n  run: a :: A => a go\n  sym => #go\n",
        ),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/S.bt"));
    let plan = svc.plan_rename(&file, pos, "walk").expect("plan");
    assert!(plan.confirmed.iter().all(|e| e.file != "/std/S.bt"));
    assert!(
        plan.candidates
            .iter()
            .flatten()
            .all(|e| e.file != "/std/S.bt")
    );
}

#[test]
fn selector_rename_refuses_when_a_read_only_descendant_overrides_it() {
    let (mut svc, file, pos) = setup(&[
        ("/p/A.bt", "Object subclass: A\n  g@@o => 1\n"),
        ("/std/B.bt", "A subclass: B\n  go => 2\n"),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/B.bt"));
    let err = svc.plan_rename(&file, pos, "walk").unwrap_err();
    assert_eq!(
        err.message,
        read_only_override_refusal("go", "A", "B"),
        "{}",
        err.message
    );
}

/// BT-5888: the refusal text for a read-only override, from the template the
/// live `renameSelector:to:` reads too
/// (`beamtalk_behaviour_intrinsics_rename_selector_tests`), so a change to
/// either surface's wording fails the other's test.
fn read_only_override_refusal(old: &str, class: &str, override_class: &str) -> String {
    refusal_text(
        "template",
        &[
            ("{old}", old),
            ("{class}", class),
            ("{override}", override_class),
        ],
    )
}

/// A refusal template from the shared fixture, with its placeholders filled.
/// BT-5895 added the ancestor-side templates the live primitive reads too.
fn refusal_text(key: &str, replacements: &[(&str, &str)]) -> String {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
        "../../runtime/apps/beamtalk_runtime/test/fixtures/\
         rename_selector_read_only_override_refusal.json",
    );
    let raw = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("read fixture {}: {e}", path.display()));
    let fixture: serde_json::Value = serde_json::from_str(&raw).expect("fixture is JSON");
    let mut text = fixture[key].as_str().expect(key).to_string();
    for (placeholder, value) in replacements {
        text = text.replace(placeholder, value);
    }
    text
}

/// BT-5188: `overriding: #(#sel)` in a subclass acknowledges that a
/// protocol's `sel` replaces the inherited one; renaming the inherited
/// method would silently make the acknowledgement stale. Refused, naming
/// the class, protocol and selector.
#[test]
fn selector_rename_refuses_when_a_uses_clause_names_it() {
    let (svc, file, pos) = setup(&[
        ("/p/Prot.bt", "Protocol define: Greets\n  greet => 1\n"),
        ("/p/Base.bt", "Object subclass: Base\n  gr@@eet => 2\n"),
        (
            "/p/Kid.bt",
            "Base subclass: Kid\n  uses: Greets overriding: #(#greet)\n",
        ),
    ]);
    let err = svc.plan_rename(&file, pos, "hello").unwrap_err();
    assert!(
        err.message.contains("Kid")
            && err.message.contains("Greets")
            && err.message.contains("#greet")
            && err.message.contains("overriding:"),
        "{}",
        err.message
    );
}

/// BT-5188: the same for `excluding:` on the class itself.
#[test]
fn selector_rename_refuses_when_an_excluding_clause_names_it() {
    let (svc, file, pos) = setup(&[
        ("/p/Prot.bt", "Protocol define: Greets\n  greet => 1\n"),
        (
            "/p/Own.bt",
            "Object subclass: Own\n  uses: Greets excluding: #(#greet)\n  gr@@eet => 2\n",
        ),
    ]);
    let err = svc.plan_rename(&file, pos, "hello").unwrap_err();
    assert!(
        err.message.contains("Own") && err.message.contains("excluding:"),
        "{}",
        err.message
    );
}

/// BT-5188: a `uses:` clause of an unrelated class naming the selector does
/// not block the rename.
#[test]
fn selector_rename_ignores_uses_clauses_of_unrelated_classes() {
    let (svc, file, pos) = setup(&[
        ("/p/Prot.bt", "Protocol define: Greets\n  greet => 1\n"),
        ("/p/Base.bt", "Object subclass: Base\n  gr@@eet => 2\n"),
        (
            "/p/Other.bt",
            "Object subclass: Other\n  uses: Greets excluding: #(#greet)\n",
        ),
    ]);
    assert!(svc.plan_rename(&file, pos, "hello").is_ok());
}

/// BT-5188: refusals name the selector and the class it was resolved to.
#[test]
fn selector_rename_refusal_for_read_only_call_names_class_and_selector() {
    let (mut svc, file, pos) = setup(&[
        (
            "/p/A.bt",
            "Object subclass: A\n  g@@o => 1\n  run => self go\n",
        ),
        ("/std/S.bt", "A subclass: S\n  walk => self go\n"),
    ]);
    svc.mark_stdlib_file(Utf8PathBuf::from("/std/S.bt"));
    let err = svc.plan_rename(&file, pos, "walk2").unwrap_err();
    assert!(err.message.contains("#go on A"), "{}", err.message);
}

/// BT-5188: `uses:` composes instance methods, so a class-side rename is not
/// blocked by a clause naming an instance selector of the same name.
#[test]
fn class_side_selector_rename_ignores_uses_clauses() {
    let (svc, file, pos) = setup(&[
        ("/p/Prot.bt", "Protocol define: Greets\n  greet => 1\n"),
        (
            "/p/Base.bt",
            "Object subclass: Base\n  class gr@@eet => 2\n",
        ),
        (
            "/p/Kid.bt",
            "Base subclass: Kid\n  uses: Greets overriding: #(#greet)\n",
        ),
    ]);
    assert!(svc.plan_rename(&file, pos, "hello").is_ok());
}

/// The rename corpus shared with the Erlang runtime (BT-6233): `renameTo:` and
/// `renameSelector:to:` take their reference positions from the compiler, and
/// `beamtalk_rename_references_conformance_tests` runs every case of
/// `rename_references_conformance.json` through those commands. Here the same
/// cases run through the span functions behind them AND through the LSP
/// planner, so the three cannot disagree without a test failing. Edit the JSON
/// only: both sides pick it up.
#[test]
fn rename_matches_the_shared_conformance_corpus() {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
        "../../runtime/apps/beamtalk_runtime/test/fixtures/rename_references_conformance.json",
    );
    let raw = std::fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
    let corpus: serde_json::Value =
        serde_json::from_str(&raw).expect("rename_references_conformance.json is JSON");
    let cases = corpus.as_array().expect("an array of cases");
    assert!(cases.len() > 5);
    for case in cases {
        let field = |key: &str| {
            case[key]
                .as_str()
                .unwrap_or_else(|| panic!("{key}"))
                .to_string()
        };
        let (name, kind) = (field("name"), field("kind"));
        let (old, new) = (field("old"), field("new"));
        let (method, expected) = (field("method"), field("expected"));
        // The host class's superclass, `Object` unless the case says otherwise.
        let superclass = case["superclass"].as_str().unwrap_or("Object");

        // The span function the runtime calls, on the method's own text.
        let mut spans: Vec<(u32, u32, String)> = if kind == "class" {
            crate::queries::references_provider::find_class_reference_spans(&method, &old)
                .expect("the corpus methods parse")
                .into_iter()
                .map(|s| (s.start(), s.end(), new.clone()))
                .collect()
        } else {
            beamtalk_core::method_source_walker::find_selector_send_spans(
                &method,
                &old,
                &new,
                superclass == "Actor",
            )
            .expect("a valid new selector")
            .into_iter()
            .flatten()
            .map(|s| (s.span.start(), s.span.end(), s.new_text))
            .collect()
        };
        spans.sort_by_key(|s| std::cmp::Reverse(s.0));
        let mut rewritten = method.clone();
        for (start, end, text) in &spans {
            rewritten.replace_range(*start as usize..*end as usize, text);
        }
        assert_eq!(rewritten, expected, "span function: {name}");

        // The LSP planner on the same method inside a host class.
        let mut files = Vec::new();
        if kind == "class" {
            files.push((
                "/p/target.bt",
                format!("Object subclass: @@{old}\n  inc => 1\n"),
            ));
            files.push(("/p/host.bt", format!("Object subclass: Host\n  {method}\n")));
        } else {
            let definition = field("definition");
            let host = format!("{superclass} subclass: Host\n  @@{definition}\n  {method}\n");
            files.push(("/p/host.bt", host));
        }
        let borrowed: Vec<(&str, &str)> = files.iter().map(|(p, t)| (*p, t.as_str())).collect();
        let (svc, file, pos) = setup(&borrowed);
        let plan = svc.plan_rename(&file, pos, &new).unwrap_or_else(|e| {
            panic!("LSP plan for {name}: {}", e.message);
        });
        let host_after = apply(&svc, "/p/host.bt", &plan.confirmed);
        // The planner rewrites the method exactly as the span function does;
        // a selector rename also rewrites the host's own definition above it.
        assert!(
            host_after.ends_with(&format!("  {expected}\n")),
            "LSP planner: {name}\n{host_after}"
        );
    }
}
