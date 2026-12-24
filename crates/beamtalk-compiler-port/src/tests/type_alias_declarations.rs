// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0108 Phase 8: type Name = ... REPL declarations -- with and without a doc comment, rejecting multiple declarations in one turn, and `known_type_aliases` resolving/round-tripping an alias declared in an earlier turn.

use super::*;

// -------------------------------------------------------------------
// ADR 0108 Phase 8: `type Name = ...` REPL declarations
// -------------------------------------------------------------------

/// True when a response field is present and is the atom `undefined`
/// (Rust's `None`, e.g. an alias declaration with no doc comment).
fn response_field_is_undefined_atom(term: &Term, key: &str) -> bool {
    let Term::Map(map) = term else {
        return false;
    };
    matches!(map_get(map, key), Some(Term::Atom(a)) if a.name == "undefined")
}

#[test]
fn type_alias_declaration_without_doc_comment() {
    let response = handle_compile_expression(&compile_expression_request(
        "type Direction = #north | #south | #east | #west",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    let Term::Map(m) = &response else {
        panic!("expected a map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "kind"), Some(&atom("type_alias_definition")));
    assert_eq!(
        response_field_str(&response, "alias_name").as_deref(),
        Some("Direction")
    );
    assert_eq!(
        response_field_str(&response, "expansion").as_deref(),
        Some("#north | #south | #east | #west")
    );
    assert!(
        response_field_is_undefined_atom(&response, "doc_comment"),
        "no doc comment on the declaration must round-trip as `undefined`, \
             not an empty string: {response:?}"
    );
}

#[test]
fn type_alias_declaration_with_doc_comment() {
    let response = handle_compile_expression(&compile_expression_request(
        "/// How a supervised child restarts after exit.\n\
             type RestartStrategy = #temporary | #transient | #permanent",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    assert_eq!(
        response_field_str(&response, "alias_name").as_deref(),
        Some("RestartStrategy")
    );
    assert_eq!(
        response_field_str(&response, "expansion").as_deref(),
        Some("#temporary | #transient | #permanent")
    );
    assert_eq!(
        response_field_str(&response, "doc_comment").as_deref(),
        Some("How a supervised child restarts after exit.")
    );
}

#[test]
fn multiple_type_alias_declarations_in_one_turn_is_an_error() {
    let response = handle_compile_expression(&compile_expression_request(
        "type A = Integer\ntype B = String",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "resp: {response:?}"
    );
}

/// `known_type_aliases` (ADR 0108 Phase 8) makes an alias declared in an
/// *earlier* REPL turn resolvable in the current turn's `::` annotation
/// — the cross-turn persistence mechanism this issue adds, since an
/// alias has no live BEAM artifact for the session to recover it from
/// the way a REPL-declared class is recovered. Asserts on the
/// `matchExhaustive:` diagnostic text (not just "no unresolved-type
/// error") so this also proves `Direction` expanded to the exact
/// closed singleton union — not merely a silently-accepted unknown name.
#[test]
fn known_type_aliases_resolves_alias_from_earlier_turn() {
    let request = Map::from([
        (atom("command"), atom("compile_expression")),
        (
            atom("source"),
            binary(
                "scrutinee :: Direction := #north. \
                     scrutinee matchExhaustive: [#north -> 0; #south -> 1; #east -> 2]",
            ),
        ),
        (atom("module"), binary("bt@test_module")),
        (
            atom("known_type_aliases"),
            Term::from(List::from(vec![binary(
                "type Direction = #north | #south | #east | #west",
            )])),
        ),
    ]);
    let response = handle_compile_expression(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "resp: {response:?}"
    );
    let diags = response_diagnostics(&response).expect("diagnostics");
    let found = diags.elements.iter().any(|d| {
        let Term::Map(m) = d else { return false };
        map_get(m, "message")
            .and_then(term_to_string)
            .is_some_and(|msg| {
                msg.contains("non-exhaustive matchExhaustive:") && msg.contains("#west")
            })
    });
    assert!(
        found,
        "expected a non-exhaustive matchExhaustive: `#west` diagnostic \
             (proves Direction resolved to the closed union, not an unresolved-type \
             fallback), got: {response:?}"
    );
}

/// BT-6671: an alias whose Erlang type is that of an alias declared in an
/// earlier turn is rejected; redeclaring that alias itself is not.
#[test]
fn a_declaration_colliding_with_a_loaded_alias_is_an_error() {
    let declare = |source: &str| {
        handle_compile_expression(&Map::from([
            (atom("command"), atom("compile_expression")),
            (atom("source"), binary(source)),
            (atom("module"), binary("bt@test_module")),
            (
                atom("known_type_aliases"),
                Term::from(List::from(vec![binary("type MyType = Integer")])),
            ),
        ]))
    };
    let rejected = declare("type My_type = String");
    assert_eq!(
        response_status(&rejected).as_deref(),
        Some("error"),
        "resp: {rejected:?}"
    );
    let text = format!(
        "{:?}",
        response_diagnostics(&rejected).expect("diagnostics")
    );
    assert!(text.contains("hint"), "{text}");
    let accepted = declare("type MyType = String");
    assert_eq!(
        response_status(&accepted).as_deref(),
        Some("ok"),
        "resp: {accepted:?}"
    );
}

/// The `known_type_aliases` round trip (declare → `unparse_type_annotation_display`
/// → resend as `type Name = <expansion>` → reparse) is not limited to simple
/// singleton unions — ADR 0108 Semantics explicitly allows any `TypeAnnotation`
/// on the RHS, including `\`/`&` forms (`type PublicTag = Symbol \ (#reserved |
/// #internal)`). Pins that a `Difference` RHS survives the same declare-then-use
/// two-turn round trip `known_type_aliases_resolves_alias_from_earlier_turn`
/// exercises for a plain union, since the reparse path
/// (`extract_known_type_aliases`) silently drops any alias whose expansion text
/// fails to reparse — a regression here would fail closed (the alias just
/// vanishes) rather than loudly, so it needs its own pin.
#[test]
fn known_type_aliases_round_trips_a_difference_rhs() {
    let declare_response = handle_compile_expression(&compile_expression_request(
        "type PublicTag = Symbol \\ (#reserved | #internal)",
    ));
    assert_eq!(
        response_status(&declare_response).as_deref(),
        Some("ok"),
        "resp: {declare_response:?}"
    );
    let expansion = response_field_str(&declare_response, "expansion")
        .expect("expansion field must be present");

    let request = Map::from([
        (atom("command"), atom("compile_expression")),
        (atom("source"), binary("tag :: PublicTag := #anything")),
        (atom("module"), binary("bt@test_module")),
        (
            atom("known_type_aliases"),
            Term::from(List::from(vec![binary(&format!(
                "type PublicTag = {expansion}"
            ))])),
        ),
    ]);
    let response = handle_compile_expression(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "a Difference-RHS alias declared in an earlier turn must still resolve \
             (not silently vanish) when referenced in a later turn's `::` annotation: \
             {response:?}"
    );
}

/// ADR 0164 §1: a parametric declaration answers its parameter names, which
/// the session resends as the replayed line's parameter list; a
/// non-parametric one answers none.
#[test]
fn type_alias_declaration_answers_its_parameters() {
    let response = handle_compile_expression(&compile_expression_request(
        "type Table(K, V) = Dictionary(K, V)",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    assert_eq!(
        response_field_str(&response, "alias_name").as_deref(),
        Some("Table")
    );
    assert_eq!(
        response_field_str_list(&response, "params"),
        Some(vec!["K".to_string(), "V".to_string()])
    );

    let plain = handle_compile_expression(&compile_expression_request("type Port2 = Integer"));
    assert_eq!(response_field_str_list(&plain, "params"), Some(vec![]));
}

/// A parametric alias replayed from an earlier turn keeps its parameters: the
/// line `type Option(T) = T | Nil` resolves without an unbound-parameter error.
#[test]
fn known_type_aliases_carries_alias_parameters() {
    let request = Map::from([
        (atom("command"), atom("compile_expression")),
        (
            atom("source"),
            binary("type Other(T) = Option(T) | Integer"),
        ),
        (atom("module"), binary("bt@test_module")),
        (
            atom("known_type_aliases"),
            Term::from(List::from(vec![binary("type Option(T) = T | Nil")])),
        ),
    ]);
    let response = handle_compile_expression(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
}

/// BT-6524: a file that declares only `type` aliases compiles like it does in
/// `beamtalk build`: a module, no classes, the same result a class file gets.
#[test]
fn alias_only_file_compiles_to_a_module() {
    let response = handle_compile(&compile_request(
        "type Thing = Integer | String\ntype Pair = Tuple(Thing, Thing)\n",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
    let Term::Map(ref m) = response else {
        panic!("Expected a map response, got: {response:?}");
    };
    assert!(map_get(m, "module_name").is_some(), "{response:?}");
}

// -------------------------------------------------------------------
// BT-6589: `project_alias_declarations` (aliases of the project's files)
// -------------------------------------------------------------------

#[test]
fn project_alias_declarations_lists_parameters_recursion_and_doc() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::write(
        dir.path().join("beamtalk.toml"),
        "[package]\nname = \"p\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(dir.path().join("src")).unwrap();
    std::fs::write(
        dir.path().join("src/types.bt"),
        "/// A pair.\ntype Pair(K, V) = Tuple(K, V)\ntype Tree = Integer | List(Tree)\n",
    )
    .unwrap();
    let request = Map::from([
        (atom("command"), atom("project_alias_declarations")),
        (atom("project_root"), binary(&dir.path().to_string_lossy())),
    ]);
    let response = handle_project_alias_declarations(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")));
    let Some(Term::List(rows)) = map_get(m, "aliases") else {
        panic!("Expected aliases list: {response:?}");
    };
    let row = |name: &str| -> &Map {
        rows.elements
            .iter()
            .find_map(|t| match t {
                Term::Map(r)
                    if map_get(r, "name").and_then(term_to_string).as_deref() == Some(name) =>
                {
                    Some(r)
                }
                _ => None,
            })
            .unwrap_or_else(|| panic!("no row for {name}: {response:?}"))
    };
    let pair = row("Pair");
    assert_eq!(map_get(pair, "recursive"), Some(&atom("false")));
    assert_eq!(
        map_get(pair, "doc").and_then(term_to_string).as_deref(),
        Some("A pair.")
    );
    assert_eq!(
        map_get(pair, "source_file")
            .and_then(term_to_string)
            .as_deref(),
        Some("src/types.bt")
    );
    assert_eq!(map_get(row("Tree"), "recursive"), Some(&atom("true")));
    assert!(map_get(row("Tree"), "doc").is_none());
}

/// BT-6625: the REPL turn reply says whether the alias is recursive, so the
/// session can show the marker `:help` and LiveView show for project aliases.
#[test]
fn type_alias_declaration_reports_recursion() {
    let flag = |source: &str| {
        let response = handle_compile_expression(&compile_expression_request(source));
        assert_eq!(
            response_status(&response).as_deref(),
            Some("ok"),
            "resp: {response:?}"
        );
        let Term::Map(m) = &response else {
            panic!("expected a map response, got: {response:?}");
        };
        map_get(m, "recursive").cloned()
    };
    assert_eq!(
        flag("type Tree = Integer | Array(Tree)"),
        Some(atom("true")),
        "a self-referencing alias is recursive"
    );
    assert_eq!(
        flag("type Plain = Integer | String"),
        Some(atom("false")),
        "a non-recursive alias says so"
    );
}

/// What an expression typed at the prompt of a workspace at `root` warns about.
fn prompt_warnings(root: &std::path::Path, source: &str) -> Vec<String> {
    let mut request = compile_expression_request(source);
    request
        .map
        .insert(atom("project_root"), binary(&root.to_string_lossy()));
    let response = handle_compile_expression(&request);
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "{response:?}"
    );
    response_warning_messages(&response)
}

/// BT-7053: the prompt knows the `type` names of the project the workspace runs.
#[test]
fn an_expression_at_the_prompt_has_the_project_aliases() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path();
    std::fs::write(
        root.join("beamtalk.toml"),
        "[package]\nname = \"p\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(root.join("src")).unwrap();
    let types = root.join("src/types.bt");
    std::fs::write(&types, "type Num = Number | String\n").unwrap();
    let sends = "Object subclass: Sink\n  \
         class one: x :: Num -> Integer => 1\n  \
         class many: xs :: List(Num) -> Integer => 1\n  \
         class run -> Integer =>\n    \
         Sink many: #(3)\n    \
         Sink one: true\n";

    let warnings = prompt_warnings(root, sends);
    assert!(
        !warnings.iter().any(|w| w.contains("many:")),
        "{warnings:?}"
    );
    assert!(warnings.iter().any(|w| w.contains("one:")), "{warnings:?}");

    // A changed alias counts once its file is loaded.
    std::fs::write(&types, "type Num = Boolean\n").unwrap();
    let load = Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary("type Num = Boolean\n")),
        (atom("source_path"), binary(&types.to_string_lossy())),
        (atom("project_root"), binary(&root.to_string_lossy())),
    ]);
    handle_compile(&load);
    let warnings = prompt_warnings(root, sends);
    assert!(warnings.iter().any(|w| w.contains("many:")), "{warnings:?}");
    assert!(!warnings.iter().any(|w| w.contains("one:")), "{warnings:?}");

    // The prompt can still declare the name anew.
    prompt_warnings(root, "type Num = Integer");
}

/// The `message` of every diagnostic in a `diagnostics` response.
fn messages(response: &Term) -> Vec<String> {
    response_diagnostics(response)
        .expect("a diagnostics list")
        .elements
        .iter()
        .filter_map(|diagnostic| match diagnostic {
            Term::Map(m) => map_get(m, "message").and_then(term_to_string),
            _ => None,
        })
        .collect()
}

/// The run box checks its buffer with `diagnostics`, naming no file, and gets
/// the names that evaluating it would have. A problem in the project's aliases,
/// which the build reports, fails neither.
#[test]
fn text_with_no_file_is_checked_as_at_the_prompt() {
    let dir = tempfile::tempdir().expect("temp dir");
    let root = dir.path().join("app");
    let dep = dir.path().join("dep");
    let package = |root: &std::path::Path, name: &str, extra: &str, types: &str| {
        std::fs::create_dir_all(root.join("src")).unwrap();
        std::fs::write(
            root.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n{extra}"),
        )
        .unwrap();
        std::fs::write(root.join("src/types.bt"), types).unwrap();
    };
    package(&dep, "dep", "", "internal type Num = Boolean\n");
    package(
        &root,
        "app",
        "[dependencies]\ndep = { path = \"../dep\" }\n",
        "type Num = Number | String\ntype Loop = Loop\n",
    );
    let sends = "Object subclass: Sink\n  \
         class many: xs :: List(Num) -> Integer => 1\n  \
         class run -> Integer => Sink many: #(3)\n";

    let warnings = prompt_warnings(&root, sends);
    assert!(
        !warnings.iter().any(|w| w.contains("many:")),
        "{warnings:?}"
    );

    let request = Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary(sends)),
        (atom("project_root"), binary(&root.to_string_lossy())),
    ]);
    let messages = messages(&handle_diagnostics(&request));
    assert!(
        !messages
            .iter()
            .any(|m| m.contains("many:") || m.contains("Loop") || m.contains("collides")),
        "{messages:?}"
    );
}

/// Typed text that clashes with an alias, the session's or the project's, is
/// still rejected in a project workspace (ADR 0108 § Namespace).
#[test]
fn a_typed_class_cannot_take_an_alias_name_in_a_project() {
    let dir = tempfile::tempdir().expect("temp dir");
    std::fs::create_dir_all(dir.path().join("src")).unwrap();
    std::fs::write(
        dir.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.path().join("src/types.bt"),
        "type Num = Number | String\n",
    )
    .unwrap();

    for (name, session) in [("Num", Vec::new()), ("Money", vec!["type Money = Integer"])] {
        let request = Map::from([
            (atom("command"), atom("diagnostics")),
            (
                atom("source"),
                binary(&format!("Object subclass: {name}\n  one => 1\n")),
            ),
            (atom("project_root"), binary(&dir.path().to_string_lossy())),
            (
                atom("known_type_aliases"),
                Term::from(List::from(
                    session.into_iter().map(binary).collect::<Vec<_>>(),
                )),
            ),
        ]);
        let response = handle_diagnostics(&request);
        let messages = messages(&response);
        assert!(
            messages.iter().any(|m| m.contains("collides with")),
            "{name}: {messages:?}"
        );
        // The mark is on the typed name, not at the alias's offset in its file.
        let starts: Vec<Option<Term>> = response_diagnostics(&response)
            .expect("a diagnostics list")
            .elements
            .iter()
            .filter_map(|diagnostic| match diagnostic {
                Term::Map(m) => Some(map_get(m, "start").cloned()),
                _ => None,
            })
            .collect();
        let typed_name = i64::try_from("Object subclass: ".len()).unwrap();
        if name == "Num" {
            assert!(
                starts.contains(&Some(Term::from(eetf::FixInteger::from(
                    i32::try_from(typed_name).unwrap()
                )))),
                "{starts:?}"
            );
        }
    }
}
