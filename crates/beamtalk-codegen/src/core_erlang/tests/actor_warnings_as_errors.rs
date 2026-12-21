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
