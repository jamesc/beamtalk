// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5852: a `^` that throws to the REPL eval's boundary sets
//! `sentinel_tags::REPL_RETURN_TAKEN` in the bindings it carries to the catch
//! arm, to the index of the top-level statement holding it, so the workspace
//! announces only the assignments that ran. A `^` that is the input's whole
//! last statement (no throw) and an input with no `^` carry no marker.

use beamtalk_codegen::core_erlang::sentinel_tags::REPL_RETURN_TAKEN;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_repl::codegen::{generate_repl_expressions, generate_repl_expressions_traced};
use std::collections::HashMap;

fn expressions(src: &str) -> Vec<beamtalk_core::ast::Expression> {
    let (parsed, diags) = parse(lex_with_eof(src));
    assert!(diags.is_empty(), "parse {src}: {diags:?}");
    parsed
        .expressions
        .into_iter()
        .map(|s| s.expression)
        .collect()
}

/// The `maps:put` of the marker the generated code holds, per throw site, as
/// the statement indices it records, in source order.
fn marker_indices(code: &str) -> Vec<String> {
    let needle = format!("'{REPL_RETURN_TAKEN}', ");
    code.match_indices(&needle)
        .map(|(at, _)| {
            code[at + needle.len()..]
                .chars()
                .take_while(char::is_ascii_digit)
                .collect()
        })
        .collect()
}

fn plain(src: &str) -> String {
    generate_repl_expressions(&expressions(src), "bt5852_plain").expect("codegen")
}

fn traced(src: &str) -> String {
    generate_repl_expressions_traced(&expressions(src), src, "bt5852_trace", HashMap::new())
        .expect("codegen")
}

#[test]
fn a_taken_return_records_its_statement_in_plain_and_traced_eval() {
    for (src, expected) in [
        ("a := 1. #(65) do: [:e | ^ e]. b := 2", vec!["1"]),
        ("#(65) do: [:e | ^ e]. b := 2", vec!["0"]),
        ("a := 1. b := 2. 1 > 2 ifTrue: [^ 3]. c := 3", vec!["2"]),
        ("a := 1. ^ 7. b := 2", vec!["1"]),
    ] {
        for (mode, code) in [("plain", plain(src)), ("traced", traced(src))] {
            assert_eq!(marker_indices(&code), expected, "{mode}: {src}");
        }
    }
}

#[test]
fn no_marker_without_a_throwing_return() {
    for src in ["a := 1. b := 2", "a := 1. ^ a", "a := [:x | ^ x]. 1"] {
        for (mode, code) in [("plain", plain(src)), ("traced", traced(src))] {
            assert!(!code.contains(REPL_RETURN_TAKEN), "{mode}: {src}\n{code}");
        }
    }
}
