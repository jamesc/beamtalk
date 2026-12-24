// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6895: a large string literal in a binary construction or in a `when:`
//! guard is written as one Core Erlang string, not as a segment per byte
//! (about 48 characters of `.core` each).

use crate::core_erlang::{CodegenOptions, generate_module};
use beamtalk_core::test_helpers::test_support::erlc_batched_in_temp_dir;

const TEXT_BYTES: usize = 4000;

fn core_of(body: &str, module: &str) -> String {
    let src = format!("Object subclass: Big\n  class run: s =>\n    {body}\n");
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
    let (parsed, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    assert!(diagnostics.is_empty(), "{body}: {diagnostics:?}");
    generate_module(&parsed, CodegenOptions::new(module)).expect("codegen")
}

/// Every body with `TEXT` in place of a large literal stays small, and erlc
/// takes it. `factor`: the most characters of Core Erlang per byte of text; the
/// module holds the method's source as well.
fn assert_compact(bodies: &[&str], factor: usize) {
    let text = "large text ".repeat(TEXT_BYTES / 11 + 1);
    let modules: Vec<(String, String)> = bodies
        .iter()
        .enumerate()
        .map(|(i, body)| {
            let module = format!("bt6895_m{i}");
            let code = core_of(&body.replace("TEXT", &text), &module);
            assert!(
                code.len() < factor * text.len() + 8000,
                "{body}: {} characters of Core Erlang for {} bytes of text",
                code.len(),
                text.len()
            );
            (module, code)
        })
        .collect();
    erlc_batched_in_temp_dir("bt6895", &modules)
        .unwrap_or_else(|e| panic!("erlc rejected a module:\n{e}"));
}

#[test]
fn a_large_literal_in_a_binary_construction_is_one_string() {
    assert_compact(
        &[
            "<<\"TEXT\">>",
            "<<1:8, \"TEXT\", 2:8>>",
            "<<\"TEXT\"/utf8>>",
        ],
        3,
    );
}

/// The zero bytes of these encodings are octal escapes, so a character of the
/// text takes more of the generated string.
#[test]
fn a_large_wide_literal_in_a_binary_construction_is_one_string() {
    assert_compact(
        &[
            "<<\"TEXT\"/utf16>>",
            "<<\"TEXT\"/utf16-little>>",
            "<<\"TEXT\"/utf32>>",
            "<<\"TEXT\"/utf32-little>>",
        ],
        16,
    );
}

/// One guard per way a `match:` lowers its arms.
#[test]
fn a_large_literal_in_a_guard_is_one_string() {
    assert_compact(
        &[
            "s match: [x when: [x =:= \"TEXT\"] -> 1; _ -> 2]",
            "s match: [x when: [\"TEXT\" < x] -> 1; _ -> 2]",
            "s match: [x :: String when: [x =:= \"TEXT\"] -> 1; _ -> 2]",
            "s match: [{x, 1} when: [x =:= \"TEXT\"] -> 1; _ -> 2]",
            "s match: [#[x, 1] when: [x =:= \"TEXT\"] -> 1; _ -> 2]",
            "s match: [<<n:8, _/binary>> when: [s =:= \"TEXT\"] -> n; _ -> 2]",
            "s match: [x when: [x =:= 1] -> (x match: [y when: [y =:= \"TEXT\"] -> 1; _ -> 2]); _ -> 3]",
        ],
        6,
    );
}

/// A small literal stays in the guard, and nothing is bound ahead for it.
#[test]
fn a_small_literal_in_a_guard_stays_there() {
    let code = core_of(
        "s match: [x when: [x =:= \"abc\"] -> 1; _ -> 2]",
        "bt6895_small",
    );
    assert!(!code.contains("GuardText"), "{code}");
}
