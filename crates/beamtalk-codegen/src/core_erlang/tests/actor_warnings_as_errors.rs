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
