// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 decision 2: the callee prologue.
//!
//! The prologue is emitted from the method-head emitters, outside `ThreadedIr`,
//! so ADR 0111's `verify()` does not see it; this module is its own check. The
//! shipped allowlist is not the subject here: the `.core` tests do not depend on it, so each
//! installs a test class with [`fault::with_argument_guard_classes`]. The two
//! scope tests at the end read the shipped file on purpose: they pin its grammar.
//!
//! * `.core` shape: a prologue is a chain of `case`s over total tests, each
//!   failing arm one `raise_arg_type/6`, and **removing exactly that text gives
//!   back the unguarded `.core`** (the body is unchanged when the test passes).
//! * Placement: Beamtalk bodies, `native:` facades, actor methods (before any
//!   state access) and class-side methods ("on Probe class").
//! * Exemptions: `_` parameters, `@unchecked`, `native:` actors, user code.
//! * Behaviour (needs `erlc` and the built runtime): a wrong argument raises
//!   the one wording, a right one answers what it did before.

use super::{
    GuardScope, allowlist_entries, allowlisted_classes, class_guards_param_type, class_is_guarded,
    parse_allowlist,
};
use crate::core_erlang::fault;
use crate::core_erlang::tests::{erlc_available, repo_root};
use crate::core_erlang::{CodegenOptions, generate_module};
use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
use std::path::{Path, PathBuf};
use std::process::Command;

const PROBE: &str = "GuardProbe";

/// The `.core` of `src` compiled in `stdlib_mode` as module `name`, with
/// `classes` on the allowlist.
fn core_with(classes: &[&str], stdlib_mode: bool, src: &str, name: &str) -> String {
    let (module, diagnostics) = crate::core_erlang::tests::parse_normalised(src);
    assert!(
        diagnostics
            .iter()
            .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
        "fixture failed to parse: {diagnostics:?}\n{src}"
    );
    fault::with_argument_guard_classes(classes, || {
        generate_module(
            &module,
            CodegenOptions::new(name)
                .with_stdlib_mode(stdlib_mode)
                .with_source(src),
        )
        .expect("codegen should succeed")
    })
}

fn guarded(src: &str) -> String {
    core_with(&[PROBE], true, src, "bt@stdlib@guard_probe")
}

fn unguarded(src: &str) -> String {
    core_with(&[], true, src, "bt@stdlib@guard_probe")
}

/// `.core` with every run of whitespace collapsed to one space, so a nested
/// body compares equal to the same body at a different indentation.
fn flat(core: &str) -> String {
    core.split_whitespace().collect::<Vec<_>>().join(" ")
}

/// The prologue text of one guarded parameter, flat: the opening of its `case`
/// and the failing arm with the closing `end`. `test` is the test call with
/// `{}` where the parameter's variable goes; the variable (`_index@1`) is read
/// off the raise in `core`, so the test does not depend on the fresh-variable
/// counter.
fn prologue(
    core: &str,
    test: &str,
    self_var: &str,
    selector: &str,
    n: usize,
    param: &str,
    ty: &str,
) -> (String, String) {
    let head = format!(
        "call 'beamtalk_error':'raise_arg_type'(call 'beamtalk_primitive':'class_of'({self_var}), '{selector}', {n}, '{param}', '{ty}', "
    );
    let core = flat(core);
    let at = core
        .find(&head)
        .unwrap_or_else(|| panic!("no raise for `{param}` in\n{core}"))
        + head.len();
    let var = &core[at..at + core[at..].find(')').expect("raise is closed")];
    (
        format!(
            "case {} of <'true'> when 'true' ->",
            test.replace("{}", var)
        ),
        format!("<'false'> when 'true' -> {head}{var}) end"),
    )
}

/// `guarded` minus exactly the given prologue texts equals `unguarded`: the
/// prologue added nothing else, and the body sits unchanged in the passing arm.
fn assert_only_prologue_added(src: &str, removed: &[(String, String)]) {
    let with = flat(&guarded(src));
    let without = flat(&unguarded(src));
    assert_ne!(with, without, "the prologue must change the output:\n{src}");
    let mut stripped = with.clone();
    for (open, close) in removed {
        assert!(stripped.contains(open), "missing `{open}` in\n{with}");
        assert!(stripped.contains(close), "missing `{close}` in\n{with}");
        stripped = stripped.replacen(open, "", 1).replacen(close, "", 1);
    }
    assert_eq!(
        flat(&stripped),
        without,
        "the guarded .core is not the unguarded .core plus the prologue"
    );
}

const VALUE_CLASS: &str = "\
Object subclass: GuardProbe
  at: index :: Integer -> Integer => index + 1
  both: a :: Integer and: b :: String -> Integer => a
  unused: _ignored :: Integer -> Integer => 1
  loose: x :: Object -> Integer => 1
  marked: x :: Integer -> Integer @unchecked(x) => x
  hooked: n :: Number -> Number @unchecked(n) => n
  rounded: n :: Number -> Number => n
  union: x :: Integer | String -> Integer => 1
  untyped: x -> Integer => 1
  class make: n :: Integer -> Integer => n
";

#[test]
fn the_shipped_allowlist_parses_and_names_each_class_once() {
    let classes: Vec<&str> = allowlisted_classes().collect();
    let mut sorted = classes.clone();
    sorted.sort_unstable();
    sorted.dedup();
    assert_eq!(
        classes.len(),
        sorted.len(),
        "a class is listed twice: {classes:?}"
    );
    // Decision 8: `native:` actors are out of v1 and never listed.
    for out in ["Subprocess", "ReactiveSubprocess"] {
        assert!(!class_is_guarded(out), "{out} is a native: actor");
    }
}

#[test]
fn another_class_on_the_list_leaves_the_core_unchanged() {
    // The allowlist keys on the class being compiled: a list that names some
    // other class, and the shipped list, give the same `.core`.
    let other = core_with(
        &["SomethingElse"],
        true,
        VALUE_CLASS,
        "bt@stdlib@guard_probe",
    );
    assert_eq!(other, unguarded(VALUE_CLASS));
}

#[test]
fn user_code_is_never_guarded_even_for_a_listed_name() {
    let user = core_with(&[PROBE], false, VALUE_CLASS, "bt@stdlib@guard_probe");
    assert_eq!(
        user,
        core_with(&[], false, VALUE_CLASS, "bt@stdlib@guard_probe")
    );
}

#[test]
fn a_typed_parameter_gets_one_case_and_the_body_is_unchanged() {
    let src = "Object subclass: GuardProbe\n  at: index :: Integer -> Integer => index + 1\n";
    let on = prologue(
        &guarded(src),
        "call 'erlang':'is_integer'({})",
        "Self",
        "at:",
        1,
        "index",
        "Integer",
    );
    assert_only_prologue_added(src, &[on]);
}

#[test]
fn each_checkable_parameter_gets_its_own_case_in_order() {
    let src =
        "Object subclass: GuardProbe\n  both: a :: Integer and: b :: String -> Integer => a\n";
    let core = guarded(src);
    let first = prologue(
        &core,
        "call 'erlang':'is_integer'({})",
        "Self",
        "both:and:",
        1,
        "a",
        "Integer",
    );
    // The `String` row's expression form, as the one table renders it.
    let string_test = flat(
        &crate::core_erlang::patterns::argument_guard_test(
            crate::core_erlang::routing::argument_check_for_class("String").unwrap(),
            &beamtalk_cerl_doc::leaf::var("PLACEHOLDER"),
        )
        .to_pretty_string(),
    )
    .replace("PLACEHOLDER", "{}");
    let second = prologue(&core, &string_test, "Self", "both:and:", 2, "b", "String");
    assert_only_prologue_added(src, &[first, second]);
}

#[test]
fn parameters_without_a_check_get_no_prologue() {
    // Rule A (`_`), `@unchecked`, the ADR 0116 `Number` exemption, `Object`,
    // a union and an unannotated parameter: no guard, so no change at all.
    for method in [
        "unused: _ignored :: Integer -> Integer => 1",
        "loose: x :: Object -> Integer => 1",
        "marked: x :: Integer -> Integer @unchecked(x) => x",
        "hooked: n :: Number -> Number @unchecked(n) => n",
        "union: x :: Integer | String -> Integer => 1",
        "untyped: x -> Integer => 1",
    ] {
        let src = format!("Object subclass: GuardProbe\n  {method}\n");
        assert_eq!(guarded(&src), unguarded(&src), "{method}");
    }
}

#[test]
fn a_number_parameter_without_the_exemption_is_guarded() {
    let src = "Object subclass: GuardProbe\n  rounded: n :: Number -> Number => n\n";
    let on = prologue(
        &guarded(src),
        "call 'erlang':'is_number'({})",
        "Self",
        "rounded:",
        1,
        "n",
        "Number",
    );
    assert_only_prologue_added(src, &[on]);
}

#[test]
fn a_class_side_method_is_reported_on_the_class() {
    let src = "Object subclass: GuardProbe\n  class make: n :: Integer -> Integer => n\n";
    let on = prologue(
        &guarded(src),
        "call 'erlang':'is_integer'({})",
        "ClassSelf",
        "make:",
        1,
        "n",
        "Integer",
    );
    assert_only_prologue_added(src, &[on]);
}

#[test]
fn a_native_facade_is_guarded_before_the_delegate_call() {
    let src = "Object subclass: GuardProbe native: guard_probe_backing\n  at: index :: Integer -> Integer => self delegate\n  class make: n :: Integer -> Integer => self delegate\n";
    let core = flat(&guarded(src));
    for (selector, native) in [("at:", "'at'"), ("make:", "'make'")] {
        // The delegate call is the passing arm of the test, so it runs only
        // once the argument is known to be an `Integer`.
        let passing = format!(
            "<'true'> when 'true' -> call 'beamtalk_erlang_proxy':'native_call'('guard_probe_backing', {native},"
        );
        let at = core.find(&passing).unwrap_or_else(|| {
            panic!("{selector}: the delegate call is not the passing arm of a test in\n{core}")
        });
        assert!(
            core[..at].trim_end().ends_with(") of"),
            "{selector}: the delegate arm does not follow a `case`:\n{}",
            &core[at.saturating_sub(120)..at]
        );
        assert!(
            core[..at].rfind("is_integer").is_some_and(|i| at - i < 60),
            "{selector}"
        );
    }
    assert!(
        core.contains("'raise_arg_type'(call 'beamtalk_primitive':'class_of'(Self), 'at:', 1,"),
        "{core}"
    );
    assert!(
        core.contains(
            "'raise_arg_type'(call 'beamtalk_primitive':'class_of'(ClassSelf), 'make:', 1,"
        ),
        "{core}"
    );
}

#[test]
fn an_actor_method_is_guarded_before_any_state_access() {
    let src = "Actor subclass: GuardProbe\n  state: total :: Integer = 0\n  add: n :: Integer -> Integer =>\n    self.total := self.total + n\n    self.total\n";
    let core = flat(&guarded(src));
    let raise = core
        .find("'raise_arg_type'(call 'beamtalk_primitive':'class_of'(Self), 'add:', 1, 'n', 'Integer',")
        .unwrap_or_else(|| panic!("no actor prologue in\n{core}"));
    let test = core
        .find("call 'erlang':'is_integer'(_n@")
        .expect("the test");
    let first_state_access = core
        .find("_EntryStore")
        .expect("the actor body stores its entry state");
    // The prologue sits in the `[N]` arity clause, ahead of the body's entry store.
    assert!(
        test < first_state_access,
        "the test must precede the entry store:\n{core}"
    );
    // The failing arm touches no actor state: it is the raise and nothing else.
    let failing = &core[raise..];
    let failing = &failing[..failing.find(" end ").unwrap_or(failing.len())];
    assert!(!failing.contains("beamtalk_actor_state"), "{failing}");
}

#[test]
fn a_native_actor_is_never_guarded() {
    let src = "Actor subclass: GuardProbe native: guard_probe_backing\n  add: n :: Integer -> Integer => self delegate\n";
    assert_eq!(guarded(src), unguarded(src));
}

// ── Behaviour ────────────────────────────────────────────────────────────────

/// The runtime's compiled `ebin` directories, empty when the runtime is not
/// built (`beamtalk_error` is what the failing arm calls).
fn runtime_ebins() -> Vec<PathBuf> {
    let root = repo_root().join("runtime/_build");
    let mut found = Vec::new();
    for profile in ["default", "test"] {
        let lib = root.join(profile).join("lib");
        let Ok(entries) = std::fs::read_dir(&lib) else {
            continue;
        };
        found.extend(
            entries
                .flatten()
                .map(|e| e.path().join("ebin"))
                .filter(|p| p.join("beamtalk_error.beam").is_file()),
        );
        if !found.is_empty() {
            return found;
        }
    }
    found
}

fn erlc(dir: &Path, name: &str, core: &str) {
    let path = dir.join(format!("{name}.core"));
    std::fs::write(&path, core).unwrap();
    let out = Command::new("erlc")
        .args(["+from_core", "-o"])
        .arg(dir)
        .arg(&path)
        .output()
        .expect("erlc runs");
    assert!(
        out.status.success(),
        "erlc rejected {name}:\n{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
}

#[test]
fn a_wrong_argument_raises_the_one_wording_and_a_right_one_behaves_as_before() {
    let require = std::env::var_os("BEAMTALK_REQUIRE_RUNTIME").is_some();
    if !erlc_available() {
        return;
    }
    let ebins = runtime_ebins();
    let src = "Object subclass: GuardProbe\n  at: index :: Integer -> Integer => index + 1\n  unused: _ignored :: Integer -> Integer => 7\n  class make: n :: Integer -> Integer => n * 2\n  both: a :: Integer and: b :: Boolean -> Integer => a\n";
    let dir = std::env::temp_dir().join(format!("bt6207-prologue-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    // Both builds, so "behaves as before" is a comparison, not a guess.
    erlc(
        &dir,
        "guard_probe_on",
        &core_with(&[PROBE], true, src, "guard_probe_on"),
    );
    erlc(
        &dir,
        "guard_probe_off",
        &core_with(&[], true, src, "guard_probe_off"),
    );
    if ebins.is_empty() {
        assert!(
            !require,
            "BEAMTALK_REQUIRE_RUNTIME set but the runtime ebins are missing"
        );
        eprintln!("runtime not built; compile-only");
        let _ = std::fs::remove_dir_all(&dir);
        return;
    }
    // `Msg` answers `{Kind, Message}` of a raised `#beamtalk_error{}` (tuple
    // elements 2 and 5 of the record), or `{raw, Reason}` for anything else.
    let script = r#"
Msg = fun(F) -> try F(), none catch _:#{error := E} when is_tuple(E), element(1, E) =:= beamtalk_error -> {element(2, E), element(5, E)}; _:Other -> {raw, Other} end end,
Text = fun({beamtalk_string, B}) -> B; (B) -> io_lib:format("~p", [B]) end,
Run = fun(M) -> {M:'at:'({beamtalk_object, 'GuardProbe', guard_probe, self()}, 4), M:'unused:'({beamtalk_object, 'GuardProbe', guard_probe, self()}, <<"not an integer">>), M:'class_make:'({'$beamtalk_class', 'GuardProbe', self()}, 21)} end,
io:format("ON ~p~n", [Run(guard_probe_on)]),
io:format("OFF ~p~n", [Run(guard_probe_off)]),
{K, Msg1} = Msg(fun() -> guard_probe_on:'at:'({beamtalk_object, 'GuardProbe', guard_probe, self()}, {beamtalk_string, <<"x">>}) end),
io:format("WRONG ~p ~ts~n", [K, Text(Msg1)]),
{K2, Msg2} = Msg(fun() -> guard_probe_on:'both:and:'({beamtalk_object, 'GuardProbe', guard_probe, self()}, 1, 5) end),
io:format("WRONG2 ~p ~ts~n", [K2, Text(Msg2)]),
{K3, Msg3} = Msg(fun() -> guard_probe_on:'class_make:'({'$beamtalk_class', 'GuardProbe', self()}, nope) end),
io:format("WRONG3 ~p ~ts~n", [K3, Text(Msg3)]),
{K4, Msg4} = Msg(fun() -> guard_probe_on:'at:'({beamtalk_object, 'SubProbe', guard_probe, self()}, nope) end),
io:format("WRONG4 ~p ~ts~n", [K4, Text(Msg4)]),
io:format("OFFWRONG ~p~n", [Msg(fun() -> guard_probe_off:'at:'({beamtalk_object, 'GuardProbe', guard_probe, self()}, {beamtalk_string, <<"x">>}) end)]),
io:format("DONE~n"), halt().
"#;
    let mut cmd = Command::new("erl");
    cmd.arg("-noshell").arg("-pa").arg(&dir);
    for e in &ebins {
        cmd.arg("-pa").arg(e);
    }
    let out = cmd.arg("-eval").arg(script).output().expect("erl runs");
    let text = String::from_utf8_lossy(&out.stdout).to_string();
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        text.contains("DONE"),
        "erl did not finish:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let line = |tag: &str| {
        text.lines()
            .find(|l| l.starts_with(tag))
            .unwrap_or_else(|| panic!("no {tag} line in\n{text}"))
            .to_string()
    };
    // A right argument answers what it did before, with and without the prologue
    // (and an unused `_` parameter accepts anything).
    assert_eq!(
        line("ON ").trim_start_matches("ON "),
        line("OFF ").trim_start_matches("OFF "),
        "{text}"
    );
    assert!(line("ON ").contains("{5,7,42}"), "{text}");
    assert!(line("WRONG ").contains("type_error"), "{text}");
    assert!(
        line("WRONG ").contains("Argument 1 of 'at:' on GuardProbe expects Integer, got String"),
        "{text}"
    );
    assert!(
        line("WRONG2 ")
            .contains("Argument 2 of 'both:and:' on GuardProbe expects Boolean, got Integer"),
        "{text}"
    );
    assert!(
        line("WRONG3 ")
            .contains("Argument 1 of 'make:' on GuardProbe class expects Integer, got Symbol"),
        "{text}"
    );
    // BT-6267: a receiver of a subclass is named, not the declaring class.
    assert!(
        line("WRONG4 ").contains("Argument 1 of 'at:' on SubProbe expects Integer, got Symbol"),
        "{text}"
    );
    // Without the prologue the wrong argument is not a `type_error` of this wording.
    assert!(!line("OFFWRONG ").contains("expects Integer"), "{text}");
}

/// Not a test of behaviour: builds `bt@stdlib@guard_probe` with and without
/// the prologue into `$BEAMTALK_GUARD_BENCH_DIR/{off,on}` for
/// `scripts/probes/stdlib_bad_args/bench_guard.escript generated`, which times
/// the real generated function. Run by hand:
///
/// ```text
/// BEAMTALK_GUARD_BENCH_DIR=/tmp/guard-bench cargo test -p beamtalk-codegen --lib \
///     bench_modules -- --ignored
/// ```
#[test]
#[ignore = "writes the modules scripts/probes/stdlib_bad_args/bench_guard.escript times"]
fn bench_modules() {
    let Some(dir) = std::env::var_os("BEAMTALK_GUARD_BENCH_DIR") else {
        panic!("set BEAMTALK_GUARD_BENCH_DIR to the directory the modules go in");
    };
    let src = "Object subclass: GuardProbe\n  at: index :: Integer -> Integer => index + 1\n";
    for (sub, core) in [("off", unguarded(src)), ("on", guarded(src))] {
        let out = Path::new(&dir).join(sub);
        std::fs::create_dir_all(&out).unwrap();
        erlc(&out, "bt@stdlib@guard_probe", &core);
    }
}

/// The `TAG value@@` entry of the actor driver's output, whitespace collapsed.
/// An entry ends at `@@` because the actor's crash report (a cast) is logged
/// between entries.
fn tagged_value(text: &str, tag: &str) -> String {
    let flat_text = flat(text);
    let start = flat_text
        .find(&format!("{tag} "))
        .unwrap_or_else(|| panic!("no {tag} in\n{text}"))
        + tag.len()
        + 1;
    let rest = &flat_text[start..];
    let end = rest
        .find("@@")
        .unwrap_or_else(|| panic!("{tag} unterminated in\n{text}"));
    rest[..end].trim().to_string()
}

/// The Erlang driver of the actor test: one `TAG value@@` line per send.
const ACTOR_SCRIPT: &str = r#"
{ok, _} = application:ensure_all_started(beamtalk_stdlib),
Shape = fun(#{error := E} = Ex) -> {maps:get('$beamtalk_class', Ex), E}; (Other) -> {raw, Other} end,
Spawn = fun() -> 'bt@stdlib@guard_probe':spawn() end,
Sync = fun(Obj, Sel, Args) -> try beamtalk_message_dispatch:send(Obj, Sel, Args), none catch error:Ex -> Shape(Ex) end end,
Cast = fun(Sel) ->
    {beamtalk_object, _, _, P} = Obj = Spawn(),
    Mon = erlang:monitor(process, P),
    ok = beamtalk_message_dispatch:cast(Obj, Sel, [<<"x">>]),
    receive {'DOWN', Mon, _, _, {Ex, _Stack}} -> Shape(Ex); {'DOWN', Mon, _, _, Why} -> {raw, Why} after 5000 -> {raw, no_exit} end
end,
Bad = <<"x">>,
A = Spawn(),
io:format("SYNC_PROLOGUE ~0p@@~n", [Sync(A, 'add:', [Bad])]),
io:format("SYNC_BODY ~0p@@~n", [Sync(A, 'bodyAdd:', [Bad])]),
%% The actor carries on after a sync error, and the failed call changed nothing.
io:format("SURVIVES ~0p@@~n", [beamtalk_message_dispatch:send(A, 'add:', [2])]),
io:format("PERFORM_PROLOGUE ~0p@@~n", [Sync(A, 'perform:withArguments:', ['add:', [Bad]])]),
io:format("PERFORM_BODY ~0p@@~n", [Sync(A, 'perform:withArguments:', ['bodyAdd:', [Bad]])]),
io:format("PERFORM_TIMEOUT_PROLOGUE ~0p@@~n", [Sync(A, 'perform:withArguments:timeout:', ['add:', [Bad], 1000])]),
io:format("PERFORM_TIMEOUT_BODY ~0p@@~n", [Sync(A, 'perform:withArguments:timeout:', ['bodyAdd:', [Bad], 1000])]),
io:format("PERFORM_OK ~0p@@~n", [beamtalk_message_dispatch:send(A, 'perform:withArguments:', ['add:', [3]])]),
io:format("CAST_PROLOGUE ~0p@@~n", [Cast('add:')]),
io:format("CAST_BODY ~0p@@~n", [Cast('bodyAdd:')]),
io:format("DONE~n"), halt().
"#;

/// ADR 0160 decision 2, BT-6227: the prologue runs inside the actor process, so
/// its error must reach the caller in the shape of an error the method body
/// raises, across every send boundary Beamtalk code has: a sync send (`.`), a
/// cast (`!`, where the error is the actor's exit reason, ADR 0134) and
/// `perform:`/`perform:withArguments:`. A future is not a send shape of
/// Beamtalk code (BT-5909); `beamtalk_actor:async_send/4` is FFI-only and the
/// generated `handle_cast` never settles a future, with or without a prologue.
///
/// The probe is a test-only allowlisted class (`GuardProbe`; the shipped list
/// stays empty). `add:` is guarded by the prologue; `bodyAdd:` is unguarded and
/// raises, from its body, the same `raise_arg_type` for selector `add:`, so
/// the two errors are comparable field by field (class, kind, selector,
/// wording, hint and details).
#[test]
fn an_actor_prologue_error_reaches_the_caller_in_the_shape_of_a_body_raised_one() {
    let require = std::env::var_os("BEAMTALK_REQUIRE_RUNTIME").is_some();
    if !erlc_available() {
        return;
    }
    // Every dependency of the started `beamtalk_stdlib` application (telemetry, ...), not
    // only the runtime: this test boots the application.
    let ebins: Vec<PathBuf> = runtime_ebins()
        .first()
        .and_then(|e| e.parent()?.parent().map(Path::to_path_buf))
        .map(|lib| {
            std::fs::read_dir(lib)
                .into_iter()
                .flatten()
                .flatten()
                .map(|e| e.path().join("ebin"))
                .filter(|p| p.is_dir())
                .collect()
        })
        .unwrap_or_default();
    let stdlib_ebin = repo_root().join("runtime/apps/beamtalk_stdlib/ebin");
    if ebins.is_empty() || !stdlib_ebin.join("bt@stdlib@actor.beam").is_file() {
        assert!(
            !require,
            "BEAMTALK_REQUIRE_RUNTIME set but the runtime or stdlib ebins are missing"
        );
        eprintln!("runtime not built; skipping");
        return;
    }
    let src = "Actor subclass: GuardProbe\n  state: total :: Integer = 0\n  add: n :: Integer -> Integer =>\n    self.total := self.total + n\n    self.total\n  bodyAdd: n -> Integer =>\n    Erlang beamtalk_error raise_arg_type: #GuardProbe sel: #add: n: 1 p: #n e: #Integer v: n\n";
    let dir = std::env::temp_dir().join(format!("bt6227-actor-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    erlc(&dir, "bt@stdlib@guard_probe", &guarded(src));
    // `Shape` is the part of an error the caller sees, without the stack.
    let mut cmd = Command::new("erl");
    cmd.arg("-noshell").arg("-pa").arg(&dir);
    for e in ebins.iter().chain([&stdlib_ebin]) {
        cmd.arg("-pa").arg(e);
    }
    let out = cmd
        .arg("-eval")
        .arg(ACTOR_SCRIPT)
        .output()
        .expect("erl runs");
    let text = String::from_utf8_lossy(&out.stdout).to_string();
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        text.contains("DONE"),
        "erl did not finish:\n{text}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let value = |tag: &str| tagged_value(&text, tag);
    let wording = "Argument 1 of 'add:' on GuardProbe expects Integer, got Binary";
    let sync = value("SYNC_PROLOGUE");
    assert!(
        sync.contains("'TypeError'") && sync.contains("type_error"),
        "{text}"
    );
    assert!(sync.contains(wording), "{text}");
    assert!(sync.contains("parameter => n"), "{text}");
    for (prologue, body) in [
        ("SYNC_PROLOGUE", "SYNC_BODY"),
        ("PERFORM_PROLOGUE", "PERFORM_BODY"),
        ("PERFORM_TIMEOUT_PROLOGUE", "PERFORM_TIMEOUT_BODY"),
        ("CAST_PROLOGUE", "CAST_BODY"),
    ] {
        assert_eq!(
            value(prologue),
            value(body),
            "{prologue} and {body} differ:\n{text}"
        );
        assert!(value(prologue).contains(wording), "{prologue}: {text}");
    }
    // The failed sync call left the state alone (0 + 2), and a right argument
    // still works through `perform:` (2 + 3).
    assert_eq!(value("SURVIVES"), "2", "{text}");
    assert_eq!(value("PERFORM_OK"), "5", "{text}");
}

#[test]
fn a_block_only_entry_guards_block_parameters_and_no_others() {
    // BT-6187: `Class block-only` is a class migrated in two steps. The scope is
    // kept for the next class that needs it; BT-6211 finished the nine that
    // used it, so none of them carries it any more (next test).
    let block = DeclaredType::generic("Block", vec![DeclaredType::simple("E")]);
    let bare_block = DeclaredType::simple("Block");
    let integer = DeclaredType::simple("Integer");
    let entries: Vec<_> = parse_allowlist("Partial block-only\nWhole # a comment\n").collect();
    assert_eq!(
        entries,
        [
            ("Partial", GuardScope::BlockOnly),
            ("Whole", GuardScope::All)
        ]
    );
    assert!(GuardScope::BlockOnly.covers(&block), "Block(E)");
    assert!(GuardScope::BlockOnly.covers(&bare_block), "Block");
    assert!(!GuardScope::BlockOnly.covers(&integer), "Integer");
    // A class listed without the suffix guards every table type, and one that
    // is not listed guards nothing.
    assert!(GuardScope::All.covers(&integer));
    assert!(class_guards_param_type("String", &integer));
    assert!(!class_guards_param_type("NotAStdlibClass", &block));
}

#[test]
fn the_nine_block_only_classes_are_fully_migrated() {
    // BT-6211 dropped `block-only` from List, Collection, Dictionary, Interval,
    // Array, Tuple, Block, Object and UndefinedObject, and added the classes the
    // probe covers: every non-block row of them is checked too.
    let integer = DeclaredType::simple("Integer");
    for class in [
        "List",
        "Collection",
        "Dictionary",
        "Interval",
        "Array",
        "Tuple",
        "Block",
        "Object",
        "UndefinedObject",
        "Set",
        "Bag",
        "Boolean",
        "True",
        "False",
        "Result",
    ] {
        assert_eq!(
            allowlist_entries().find(|(name, _)| *name == class),
            Some((class, GuardScope::All)),
            "{class}"
        );
        assert!(class_guards_param_type(class, &integer), "{class} Integer");
    }
    assert!(
        allowlist_entries().all(|(_, scope)| scope == GuardScope::All),
        "no class is left on the `block-only` scope"
    );
}

#[test]
fn the_allowlist_grammar_is_a_class_with_an_optional_block_only() {
    let parsed: Vec<_> = parse_allowlist("# c\nA\nB block-only  # why\n\n  C\n").collect();
    assert_eq!(
        parsed,
        [
            ("A", GuardScope::All),
            ("B", GuardScope::BlockOnly),
            ("C", GuardScope::All)
        ]
    );
}

#[test]
#[should_panic(expected = "unexpected text after the scope")]
fn text_after_the_scope_word_is_rejected() {
    let _ = parse_allowlist("List block-only typo\n").count();
}
