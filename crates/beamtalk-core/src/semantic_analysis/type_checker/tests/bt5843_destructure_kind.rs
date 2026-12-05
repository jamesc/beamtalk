// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5843: a destructuring pattern of the wrong kind for a statically known
//! value. A tuple pattern reads a Tuple, a positional pattern a List or an
//! Array, and a cons or empty pattern a List. A literal of another kind is a
//! compile error; a `Tuple` / `List` / `Array` type of another kind is a
//! `type` warning, since a declared type is trusted, not tested.

use super::common::*;
use crate::source_analysis::Severity;

fn shape_diags(body: &str) -> Vec<Diagnostic> {
    let src = format!(
        "Object subclass: Probe\n  class run: t :: Tuple with: xs :: List with: arr :: Array with: n :: Tuple | Nil with: o =>\n{body}\n    0\n"
    );
    let (module, hierarchy) = parse_and_build(&src);
    run_with_expect(&module, &hierarchy)
        .into_iter()
        .filter(|d| d.message.starts_with("Destructuring pattern"))
        .collect()
}

fn one(body: &str, severity: Severity) -> Diagnostic {
    let diags = shape_diags(body);
    assert_eq!(diags.len(), 1, "{body}: {diags:#?}");
    assert_eq!(diags[0].severity, severity, "{body}: {diags:#?}");
    diags[0].clone()
}

const READS_SEQ_GOT_TUPLE: &str =
    "Destructuring pattern reads a List or an Array, but the value is a Tuple";

// ---- Literals: certain, so an error ----

#[test]
fn positional_pattern_over_a_tuple_literal_is_an_error() {
    let d = one("    #(a, b) := {1, 2}", Severity::Error);
    assert_eq!(d.message, READS_SEQ_GOT_TUPLE);
    assert!(d.hint.as_deref().unwrap_or("").contains("{a, b}"), "{d:#?}");
}

#[test]
fn tuple_pattern_over_a_list_literal_is_an_error() {
    let d = one("    {a, b} := #(1, 2)", Severity::Error);
    assert_eq!(
        d.message,
        "Destructuring pattern reads a Tuple, but the value is a List"
    );
    assert!(
        d.hint.as_deref().unwrap_or("").contains("#(a, b)"),
        "{d:#?}"
    );
}

#[test]
fn cons_pattern_over_an_array_literal_is_an_error() {
    let d = one("    #(h | r) := #[1]", Severity::Error);
    assert_eq!(
        d.message,
        "Destructuring pattern reads a List, but the value is an Array"
    );
    assert!(
        d.hint.as_deref().unwrap_or("").contains("#(h, ...t)"),
        "{d:#?}"
    );
}

#[test]
fn empty_pattern_over_an_array_hints_is_empty() {
    let d = one("    #() := #[]", Severity::Error);
    assert_eq!(
        d.message,
        "Destructuring pattern reads a List, but the value is an Array"
    );
    let hint = d.hint.as_deref().unwrap_or("");
    assert!(hint.contains("isEmpty") && !hint.contains("..."), "{d:#?}");
}

// ---- Types: trusted, not tested, so a `type` warning ----

#[test]
fn positional_pattern_over_a_tuple_type_warns() {
    let d = one("    #[a, b] := t", Severity::Warning);
    assert_eq!(d.message, READS_SEQ_GOT_TUPLE);
    assert_eq!(d.category, Some(DiagnosticCategory::Type));
    // A local typed from a tuple literal is a type too.
    assert_eq!(
        one("    p := {1, 2}\n    #(a, b) := p", Severity::Warning).message,
        READS_SEQ_GOT_TUPLE
    );
}

#[test]
fn tuple_pattern_over_a_list_or_array_type_warns() {
    assert_eq!(
        one("    {a, b} := arr", Severity::Warning).message,
        "Destructuring pattern reads a Tuple, but the value is an Array"
    );
    assert_eq!(
        one("    {a, b} := xs", Severity::Warning).message,
        "Destructuring pattern reads a Tuple, but the value is a List"
    );
}

#[test]
fn cons_and_empty_patterns_over_an_array_or_tuple_type_warn() {
    assert_eq!(
        one("    #(h | r) := t", Severity::Warning).message,
        "Destructuring pattern reads a List, but the value is a Tuple"
    );
    assert_eq!(
        one("    #() := arr", Severity::Warning).message,
        "Destructuring pattern reads a List, but the value is an Array"
    );
}

#[test]
fn a_nilable_tuple_is_still_a_tuple() {
    // `nil` raises `#pattern_mismatch` anyway; the non-nil part decides.
    assert_eq!(
        one("    #(a, b) := n", Severity::Warning).message,
        READS_SEQ_GOT_TUPLE
    );
}

#[test]
fn a_type_warning_can_be_expected() {
    assert!(shape_diags("    @expect type\n    #(a, b) := t").is_empty());
}

// ---- No mismatch ----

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
            shape_diags(body).is_empty(),
            "{body}: {:#?}",
            shape_diags(body)
        );
    }
}

#[test]
fn unknown_kind_is_left_to_the_runtime() {
    // An unannotated parameter, and a union of two kinds.
    assert!(shape_diags("    #(a, b) := o").is_empty());
    assert!(shape_diags("    {a, b} := o").is_empty());
    assert!(shape_diags("    v := o isNil ifTrue: [t] ifFalse: [xs]\n    #(a, b) := v").is_empty());
}
