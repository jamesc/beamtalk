// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5843: a destructuring pattern of the wrong kind for a statically known
//! value is a compile error. A tuple pattern reads a Tuple, a positional
//! pattern a List or an Array, and a cons or empty pattern a List.

use super::common::*;
use crate::source_analysis::Severity;

fn shape_errors(body: &str) -> Vec<Diagnostic> {
    let src = format!(
        "Object subclass: Probe\n  class run: t :: Tuple with: xs :: List with: arr :: Array with: n :: Tuple | Nil with: o =>\n{body}\n    0\n"
    );
    let (module, hierarchy) = parse_and_build(&src);
    run_with_expect(&module, &hierarchy)
        .into_iter()
        .filter(|d| d.message.starts_with("Destructuring pattern"))
        .collect()
}

fn one_error(body: &str) -> Diagnostic {
    let diags = shape_errors(body);
    assert_eq!(diags.len(), 1, "{body}: {diags:#?}");
    assert_eq!(diags[0].severity, Severity::Error, "{body}");
    diags[0].clone()
}

#[test]
fn positional_pattern_over_a_tuple_literal_is_an_error() {
    let d = one_error("    #(a, b) := {1, 2}");
    assert_eq!(
        d.message,
        "Destructuring pattern reads a List or an Array, but the value is a Tuple"
    );
    assert!(d.hint.as_deref().unwrap_or("").contains("{a, b}"), "{d:#?}");
}

#[test]
fn positional_pattern_over_a_tuple_type_is_an_error() {
    assert_eq!(
        one_error("    #[a, b] := t").message,
        "Destructuring pattern reads a List or an Array, but the value is a Tuple"
    );
    assert_eq!(
        one_error("    p := {1, 2}\n    #(a, b) := p").message,
        "Destructuring pattern reads a List or an Array, but the value is a Tuple"
    );
}

#[test]
fn tuple_pattern_over_a_list_or_array_is_an_error() {
    assert_eq!(
        one_error("    {a, b} := #(1, 2)").message,
        "Destructuring pattern reads a Tuple, but the value is a List"
    );
    assert_eq!(
        one_error("    {a, b} := arr").message,
        "Destructuring pattern reads a Tuple, but the value is an Array"
    );
    assert_eq!(
        one_error("    {a, b} := xs").message,
        "Destructuring pattern reads a Tuple, but the value is a List"
    );
}

#[test]
fn cons_pattern_over_an_array_or_tuple_is_an_error() {
    assert_eq!(
        one_error("    #(h | r) := #[1]").message,
        "Destructuring pattern reads a List, but the value is an Array"
    );
    assert_eq!(
        one_error("    #(h | r) := t").message,
        "Destructuring pattern reads a List, but the value is a Tuple"
    );
    assert_eq!(
        one_error("    #() := arr").message,
        "Destructuring pattern reads a List, but the value is an Array"
    );
}

#[test]
fn matching_kinds_are_accepted() {
    for body in [
        "    {a, b} := t",
        "    #(a, b) := xs",
        "    #(a, b) := arr",
        "    #[a, ...r] := xs",
        "    #(h | r) := xs",
        "    #(a, b) := #[1, 2]",
    ] {
        assert!(
            shape_errors(body).is_empty(),
            "{body}: {:#?}",
            shape_errors(body)
        );
    }
}

#[test]
fn unknown_kind_is_left_to_the_runtime() {
    // An unannotated parameter, and a union of two kinds.
    assert!(shape_errors("    #(a, b) := o").is_empty());
    assert!(shape_errors("    {a, b} := o").is_empty());
    assert!(
        shape_errors("    v := o isNil ifTrue: [t] ifFalse: [xs]\n    #(a, b) := v").is_empty()
    );
}

#[test]
fn a_nilable_tuple_is_still_a_tuple() {
    // `nil` raises `#pattern_mismatch` anyway; the non-nil part decides.
    assert_eq!(
        one_error("    #(a, b) := n").message,
        "Destructuring pattern reads a List or an Array, but the value is a Tuple"
    );
}
