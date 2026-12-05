// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5831: a destructuring pattern matches by exact length, like a `match:`
//! arm. When the right-hand side's length is known at compile time (a
//! literal, or a `Tuple(..)` type), a mismatch is a compile error.

use super::common::*;
use crate::source_analysis::Severity;

fn length_errors(body: &str) -> Vec<Diagnostic> {
    let src = format!("Object subclass: Probe\n  class run =>\n{body}\n    0\n");
    let (module, hierarchy) = parse_and_build(&src);
    run_with_expect(&module, &hierarchy)
        .into_iter()
        .filter(|d| d.message.starts_with("Destructuring pattern needs"))
        .collect()
}

fn one_error(body: &str) -> String {
    let diags = length_errors(body);
    assert_eq!(diags.len(), 1, "{body}: {diags:#?}");
    assert_eq!(diags[0].severity, Severity::Error, "{body}");
    diags[0].message.to_string()
}

#[test]
fn too_many_list_elements_is_an_error() {
    assert_eq!(
        one_error("    #(a, b) := #(1, 2, 3)"),
        "Destructuring pattern needs exactly 2 elements, but the value has 3"
    );
}

#[test]
fn too_few_list_elements_is_an_error() {
    assert_eq!(
        one_error("    x := 1\n    #(a, b, c) := #(x, 2)"),
        "Destructuring pattern needs exactly 3 elements, but the value has 2"
    );
}

#[test]
fn array_mismatch_hints_at_a_rest_pattern() {
    let diags = length_errors("    #[a] := #[1, 2]");
    assert_eq!(diags.len(), 1, "{diags:#?}");
    assert!(
        diags[0].hint.as_deref().unwrap_or("").contains("..._"),
        "{diags:#?}"
    );
}

#[test]
fn exact_length_is_accepted() {
    assert!(length_errors("    #(a, b) := #(1, 2)").is_empty());
    assert!(length_errors("    #[a, b] := #[1, 2]").is_empty());
    assert!(length_errors("    #(a, b) := #[1, 2]").is_empty());
    assert!(length_errors("    {a, b} := {1, 2}").is_empty());
}

#[test]
fn rest_pattern_needs_at_least_its_elements() {
    assert!(length_errors("    #(a, ...r) := #(1, 2, 3)").is_empty());
    assert!(length_errors("    #(a, b, ...r) := #(1, 2)").is_empty());
    assert!(length_errors("    #[a, ..._] := #[1, 2, 3]").is_empty());
    assert_eq!(
        one_error("    #(a, b, ..._) := #(1)"),
        "Destructuring pattern needs at least 2 elements, but the value has 1"
    );
}

#[test]
fn tuple_literal_and_tuple_type_mismatch_is_an_error() {
    assert_eq!(
        one_error("    {a, b} := {1, 2, 3}"),
        "Destructuring pattern needs exactly 2 elements, but the value has 3"
    );
    assert_eq!(
        one_error("    t := {1, 2, 3}\n    {a, b} := t"),
        "Destructuring pattern needs exactly 2 elements, but the value has 3"
    );
}

#[test]
fn cons_and_empty_patterns_over_a_list_literal() {
    assert_eq!(
        one_error("    #(h | t) := #()"),
        "Destructuring pattern needs at least 1 element, but the value has 0"
    );
    assert_eq!(
        one_error("    #() := #(1)"),
        "Destructuring pattern needs exactly 0 elements, but the value has 1"
    );
    assert!(length_errors("    #(h | t) := #(1)").is_empty());
}

#[test]
fn unknown_length_is_left_to_the_runtime() {
    assert!(length_errors("    xs := #(1, 2, 3) reversed\n    #(a, b) := xs").is_empty());
}
