// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6560: a generated actor module compiles through `erlc +from_core`
//! without a single warning.
//!
//! The issue reported that every generated actor module fails
//! `erlc +from_core +warnings_as_errors` and prints nothing. No generated code
//! raises a warning: OTP's `core_lint` returns `{ok, [{File, []}]}` for any
//! Core Erlang file, and `compile` treats that non-empty list as a warning, so
//! `+warnings_as_errors` rejects even a hand-written one-function module (see
//! `erlc_warnings_in_temp_dir`). So these tests check what the flag would: that
//! `erlc` prints no warning.

use beamtalk_core::test_helpers::test_support::erlc_warnings_in_temp_dir;

use crate::core_erlang::{CodegenOptions, generate_module};

fn core_of(src: &str, module: &str) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (parsed, _) = beamtalk_core::source_analysis::parse(tokens);
    generate_module(&parsed, CodegenOptions::new(module)).expect("codegen")
}

fn warnings_of(src: &str, module: &str) -> Option<String> {
    let code = core_of(src, module);
    erlc_warnings_in_temp_dir("bt6560", &[(module.to_string(), code)])
        .unwrap_or_else(|e| panic!("erlc rejected the generated module:\n{e}"))
}

#[test]
fn generated_actor_compiles_without_warnings() {
    let src = "Actor subclass: Counter\n  state: n :: Integer = 0\n  increment => self.n := self.n + 1\n  value => self.n\n";
    if let Some(w) = warnings_of(src, "bt6560_counter") {
        assert!(
            w.trim().is_empty(),
            "erlc warned on a generated actor:\n{w}"
        );
    }
}

/// Pins the premise: `+warnings_as_errors` is unusable on `from_core` input
/// because of OTP, not because of our codegen. If OTP fixes `core_lint`, this
/// fails and the tests above can use the flag directly.
#[test]
fn warnings_as_errors_rejects_any_core_module() {
    if !super::erlc_available() {
        return;
    }
    let dir = beamtalk_core::test_helpers::unique_temp_dir("bt6560_werror");
    std::fs::create_dir_all(&dir).expect("temp dir");
    let file = dir.join("m.core");
    std::fs::write(
        &file,
        "module 'm' ['f'/0]\n  attributes []\n'f'/0 = fun () -> 'ok'\nend\n",
    )
    .expect("write");
    let out = std::process::Command::new("erlc")
        .args(["+from_core", "+warnings_as_errors", "-o"])
        .arg(&dir)
        .arg(&file)
        .output()
        .expect("erlc");
    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        !out.status.success(),
        "OTP's core_lint no longer trips +warnings_as_errors (BT-6560): use the flag in this file's tests"
    );
}

/// BT-6639: a discarded value — a statement-position loop's construct value
/// (`element/2`) and a discarded conditional or field write whose value is a
/// literal — leaves no dead call or never-used term for erlc to report.
#[test]
fn discarded_values_raise_no_erlc_warning() {
    let statements = [
        "#(1, 2, 3) do: [:x | self.k := self.k + x]",
        "#(1, 2, 3) inject: 0 into: [:a :x | self.k := self.k + x]",
        "[self.k < 5] whileTrue: [self.k := self.k + 1]",
        "3 timesRepeat: [self.k := self.k + 1]",
        "1 to: 3 do: [:i | self.k := self.k + i]",
        "self.k := 0",
        "n > 0 ifTrue: [self.k := 0]",
        "n > 0 ifTrue: [self.k := n] ifFalse: [self.k := 0]",
        "n > 0 ifFalse: [self.k := 0] ifTrue: [self.k := 1]",
        "n > 0 and: [self.k := 0]",
        "n > 0 or: [self.k := 0]",
    ];
    for (i, statement) in statements.iter().enumerate() {
        let src = format!(
            "Actor subclass: Looper\n  state: k :: Integer = 0\n  run: n :: Integer =>\n    {statement}\n    self.k\n"
        );
        if let Some(w) = warnings_of(&src, &format!("bt6639_looper{i}")) {
            assert!(
                w.trim().is_empty(),
                "erlc warned on a discarded value in `{statement}`:\n{w}"
            );
        }
    }
}

/// The issue's actor: a statement-position loop plus a conditional with field
/// assignments in one method.
#[test]
fn loop_and_conditional_in_one_actor_raise_no_erlc_warning() {
    let src = "Actor subclass: Mixed\n  state: k :: Integer = 0\n  run: n :: Integer =>\n    #(1, 2, 3) do: [:x | self.k := self.k + x]\n    n > 0 ifTrue: [self.k := n] ifFalse: [self.k := 0]\n    self.k\n";
    if let Some(w) = warnings_of(src, "bt6639_mixed") {
        assert!(w.trim().is_empty(), "erlc warned:\n{w}");
    }
}

/// The value of a discarded conditional is never read, so each arm ends
/// `'nil'` after its effects instead of yielding the assigned literal.
#[test]
fn discarded_conditional_arms_end_in_nil() {
    let src = "Actor subclass: Looper\n  state: k :: Integer = 0\n  run: n :: Integer =>\n    n > 0 ifTrue: [self.k := 0]\n    self.k\n";
    let code = core_of(src, "bt6639_arms");
    assert!(
        code.contains("in 'nil' <'false'>"),
        "taken arm should end 'nil':\n{code}"
    );
}

/// BT-6666: in an actor, a value type and a class method, a construct whose
/// value or whose rebound local nobody reads leaves no dead `element/2` or
/// `maps:get/2` for erlc to report. Each statement runs in every kind of
/// method, so the rule is not tied to one lowering.
#[test]
fn unread_folds_and_rebinds_raise_no_erlc_warning() {
    let writes_field = [
        "#(1, 2, 3) do: [:x | self.k := self.k + x]",
        "#(1, 2, 3) do: [:x | self.k := self.k + x. total := total + x]",
        "3 timesRepeat: [self.k := self.k + 1]",
        "n > 0 ifTrue: [self.k := n]",
    ];
    // A value type refuses these: it has no `Self` to thread there.
    let writes_field_nested = [
        "#(1, 2, 3) do: [:x | #(1) do: [:y | self.k := self.k + y]]",
        "n > 0 ifTrue: [#(1) do: [:y | self.k := self.k + y]. self.k := n]",
        "[#(1) do: [:y | self.k := self.k + y]. 1] on: Error do: [:e | self.k := 0]",
        "[self.k < 5] whileTrue: [3 timesRepeat: [self.k := self.k + 1]]",
    ];
    let writes_local = [
        "1 to: 3 do: [:i | total := total + i]",
        "#(1, 2, 3) do: [:x | total := total + x]",
        "#(1, 2, 3) do: [:x | total := total + x. other := x]",
        "#(1, 2, 3) do: [:x | #(4) do: [:y | total := total + y]. other := x]",
        "#(1, 2, 3) inject: 0 into: [:a :x | total := total + x. a + x]",
        "#(1, 2, 3) collect: [:x | total := total + x. x]",
        "#(1, 2, 3) detect: [:x | total := total + x. x > 1] ifNone: [nil]",
        "[total < 5] whileTrue: [total := total + 1. other := total]",
        "3 timesRepeat: [total := total + 1]",
        "#{#a => 1} doWithKey: [:key :v | total := total + v]",
        "n > 0 ifTrue: [total := 1]",
        "n > 0 ifTrue: [1 to: 3 do: [:i | total := total + i]. other := 1]",
        "[total := 1] on: Error do: [:e | total := 2]",
        "[total := 1] ensure: [other := 2]",
    ];
    let method = |statement: &str| {
        format!("run: n :: Integer =>\n    total := 0\n    other := 0\n    {statement}\n    n\n")
    };
    let mut modules: Vec<(String, String)> = Vec::new();
    let mut add = |src: &str| {
        let module = format!("bt6666_m{}", modules.len());
        let code = core_of(src, &module);
        modules.push((module, code));
    };
    let everywhere = || writes_field.iter().chain(&writes_local);
    for statement in everywhere().chain(&writes_field_nested) {
        let method = method(statement);
        add(&format!(
            "Actor subclass: Looper\n  state: k :: Integer = 0\n  {method}"
        ));
    }
    for statement in everywhere() {
        let method = method(statement);
        add(&format!(
            "Value subclass: Looper\n  field: k :: Integer = 0\n  {method}"
        ));
    }
    for statement in writes_local {
        let method = method(statement);
        add(&format!("Object subclass: Looper\n  class {method}"));
    }
    let warnings = erlc_warnings_in_temp_dir("bt6666", &modules)
        .unwrap_or_else(|e| panic!("erlc rejected a generated module:\n{e}"));
    if let Some(w) = warnings {
        assert!(w.trim().is_empty(), "erlc warned:\n{w}");
    }
}

/// BT-6666: a discarded construct value is not emitted at all.
#[test]
fn a_discarded_construct_value_is_dropped() {
    let src = "Value subclass: Looper\n  field: k :: Integer = 0\n  run =>\n    #(1, 2, 3) do: [:x | self.k := self.k + x]\n    self.k\n";
    let code = core_of(src, "bt6666_dropped");
    assert!(
        !code.contains("let _FoldResult"),
        "nothing reads the fold's own accumulator:\n{code}"
    );
}

/// BT-7064: a name a destructuring pattern binds and nobody reads leaves no
/// "the result of calling element/2 is ignored".
#[test]
fn unused_destructured_names_raise_no_erlc_warning() {
    let statements = [
        "{_a, _b} := self pair",
        "{a, b} := self pair",
        "{a, 2} := self pair",
        "#[_a, _b] := #[1, 2]",
        "#(_a, ..._rest) := #(1, 2)",
        "#{#a => _a} := self dict",
        "#{\"a\" => _a} := self dict",
        "#{?#a => _a = 2, ?#b => _b} := self dict",
        "#{?#a => _a = \"two\", ?\"c\" => _c = -1.5} := self dict",
        "#{?#a => _a = 2} := #{#a => 1}",
        "self dict match: [#{?#a => _a = 2} -> self pair]",
        "self dict match: [#{?#a => _a = \"two\" :: String, ?#b => _b} -> self pair]",
    ];
    for (i, statement) in statements.iter().enumerate() {
        for (kind, parent) in ["Actor", "Object"].iter().enumerate() {
            let src = format!(
                "{parent} subclass: Looper\n  pair => Erlang erlang list_to_tuple: #(1, 2)\n  dict => Erlang maps from_list: #()\n  run =>\n    {statement}\n    1\n"
            );
            if let Some(w) = warnings_of(&src, &format!("bt7064_looper{kind}_{i}")) {
                assert!(
                    w.trim().is_empty(),
                    "erlc warned on `{statement}` in an {parent}:\n{w}"
                );
            }
        }
    }
}

/// BT-7327: a send, a type pattern or `isKindOf:` on a value that erlc knows to be
/// a `String` leaves no "this clause cannot match".
#[test]
fn a_known_string_receiver_raises_no_erlc_warning() {
    let statements = [
        "\"abc\" foldCase",
        "s := \"abc\"\n    s foldCase",
        "\"n: {(self.k := self.k + 1)}\" foldCase",
        "s := \"n: {(self.k := self.k + 1)}\"\n    s foldCase",
        "y := 0\n    s := \"n: {(y := y + 1)}\"\n    s foldCase\n    y",
        "s := \"a\" ++ self name\n    s foldCase",
        "\"n: {(self.k := self.k + 1)}\" isKindOf: Binary",
        "\"n: {(self.k := self.k + 1)}\" match: [s :: String -> 1]",
        "\"n: {(self.k := self.k + 1)}\" match: [s :: Binary -> 1]",
    ];
    let mut known = 0;
    for (i, statement) in statements.iter().enumerate() {
        let src = format!(
            "Actor subclass: Looper\n  state: k :: Integer = 0\n  name -> String => \"x\"\n  run =>\n    {statement}\n"
        );
        let module = format!("bt7327_known_{i}");
        let code = core_of(&src, &module);
        // Without the mark, erlc warns about some of these.
        let unmarked = code.replace("-| ['compiler_generated']", "-| []");
        for (code, marked) in [(code, true), (unmarked, false)] {
            let Some(w) = erlc_warnings_in_temp_dir("bt7327", &[(module.clone(), code)])
                .unwrap_or_else(|e| panic!("erlc rejected the module of `{statement}`:\n{e}"))
            else {
                return;
            };
            if marked {
                assert!(w.trim().is_empty(), "erlc warned on `{statement}`:\n{w}");
            } else if w.contains("cannot match") {
                known += 1;
            }
        }
    }
    assert!(known > 0, "no statement has a receiver that erlc knows");
}

/// BT-7330: a `match:` with an arm that matches every value has no closing clause,
/// so erlc reports none that cannot match where it knows the value.
#[test]
fn a_match_with_a_catch_all_arm_raises_no_erlc_warning() {
    let subject = "\"n: {(self.k := self.k + 1)}\"";
    let arms = [
        "s :: String -> 1; _ -> 2",
        "s :: Binary -> 1; _ -> 2",
        "s :: String -> 1; other -> other",
        "s :: Integer -> 1; #a -> 2; _ -> 3",
        "#[a] -> a; _ -> 2",
        "s :: String when: [s > \"o\"] -> 1; _ -> 2",
        "other -> other; s :: String -> 2",
    ];
    for (i, arms) in arms.iter().enumerate() {
        let src = format!(
            "Actor subclass: Looper\n  state: k :: Integer = 0\n  run => {subject} match: [{arms}]\n"
        );
        let module = format!("bt7330_match_{i}");
        let code = core_of(&src, &module);
        assert!(
            !code.contains("raise_pattern_mismatch"),
            "`{arms}` always finds an arm:\n{code}"
        );
        if let Some(w) = warnings_of(&src, &module) {
            assert!(w.trim().is_empty(), "erlc warned on `{arms}`:\n{w}");
        }
    }
}

/// BT-7330: only `_` or a variable without a guard matches every value. A guarded
/// one can fail, and which values a class covers can change in a running system.
#[test]
fn a_match_without_a_certain_catch_all_keeps_the_closing_clause() {
    for arms in [
        "s :: String -> 1; _ when: [x > 1] -> 2",
        "s :: String -> 1; other when: [other > 1] -> 2",
        "s :: String -> 1; s :: Object -> 2",
        "s :: Integer -> 1; s :: Number -> 2",
    ] {
        let src = format!("Object subclass: Looper\n  run: x => x match: [{arms}]\n");
        let code = core_of(&src, "bt7330_kept");
        assert!(
            code.contains("raise_pattern_mismatch"),
            "`{arms}` can miss:\n{code}"
        );
    }
}
