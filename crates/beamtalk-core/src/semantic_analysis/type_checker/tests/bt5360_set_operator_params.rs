// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5360: `\` (difference) and `&` (intersection) parameter types are
//! enforced at call sites (ADR 0102, ADR 0068).
//!
//! Before the fix both renderings were "an unknown class" to the name-based
//! argument rules, so every argument passed: `#north` into `Symbol \ #north`,
//! `"seven"` into `Integer & Comparable`. Covers literals, variables (bound,
//! declared and narrowed), `Dynamic` (gradual, BT-5338/BT-5345), aliases,
//! annotated locals, and sends to an intersection-typed receiver.

use super::common::*;

const DEMO: &str = r#"
Protocol define: Barker
  bark -> String

Object subclass: Animal
  speak -> String => "x"
Animal subclass: Dog
  bark -> String => "woof"
Animal subclass: Cat

type NotNorth = Symbol \ #north
type IntCmp = Integer & Comparable
type Pet = Animal & Barker
type Puppy = Animal & Dog
type Ord = Comparable

Object subclass: Sink
  notNorth: _d :: Symbol \ #north -> Integer => 1
  both: _n :: Integer & Comparable -> Integer => 1
  pet: _a :: Animal & Barker -> Integer => 1
  ordered: _c :: Collection(Object) & Comparable -> Integer => 1
  aliasNotNorth: _d :: NotNorth -> Integer => 1
  aliasBoth: _n :: IntCmp -> Integer => 1
  aliasPet: _a :: Pet -> Integer => 1
  collapsed: _d :: Animal & Dog -> Integer => 1
  adopt: _p :: Puppy -> Integer => 1
  ordered1: _o :: Ord -> Integer => 1
  impossible: _n :: Integer & String -> Integer => 1
"#;

/// The argument-mismatch warnings for the sends in `body`, a method of a
/// class `H` that holds a `Sink` in `s`.
fn arg_mismatches(body: &str) -> Vec<String> {
    let source = format!("{DEMO}\nObject subclass: H\n{body}\n");
    analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("Argument 1 of"))
        .collect()
}

fn assert_rejected(body: &str, expected_fragment: &str) {
    let msgs = arg_mismatches(body);
    assert!(
        msgs.iter().any(|m| m.contains(expected_fragment)),
        "expected a mismatch containing {expected_fragment:?} for:\n{body}\ngot: {msgs:?}"
    );
}

fn assert_accepted(body: &str) {
    let msgs = arg_mismatches(body);
    assert!(
        msgs.is_empty(),
        "expected no mismatch for:\n{body}\ngot: {msgs:?}"
    );
}

// --- `\`: difference -------------------------------------------------------

#[test]
fn difference_param_rejects_the_excluded_literal() {
    assert_rejected(
        "  go -> Integer => Sink new notNorth: #north",
        "expects Symbol \\ #north, got #north",
    );
}

#[test]
fn difference_param_accepts_another_singleton() {
    assert_accepted("  go -> Integer => Sink new notNorth: #south");
}

#[test]
fn difference_param_rejects_a_plain_symbol() {
    assert_rejected(
        "  go: s :: Symbol -> Integer => Sink new notNorth: s",
        "expects Symbol \\ #north, got Symbol",
    );
}

#[test]
fn difference_param_rejects_a_variable_bound_to_the_excluded_singleton() {
    assert_rejected(
        "  go -> Integer =>\n    x := #north\n    Sink new notNorth: x",
        "got #north",
    );
}

#[test]
fn difference_param_accepts_a_variable_narrowed_by_a_guard() {
    assert_accepted(
        "  go: s :: Symbol -> Integer =>\n    s =:= #north ifTrue: [^0]\n    Sink new notNorth: s",
    );
}

#[test]
fn difference_param_accepts_a_variable_declared_with_the_difference() {
    assert_accepted("  go: s :: Symbol \\ #north -> Integer => Sink new notNorth: s");
}

#[test]
fn difference_param_rejects_a_non_symbol() {
    assert_rejected(
        "  go -> Integer => Sink new notNorth: \"north\"",
        "got String",
    );
}

#[test]
fn difference_alias_param_is_enforced() {
    assert_rejected(
        "  go -> Integer => Sink new aliasNotNorth: #north",
        "expects NotNorth (Symbol \\ #north), got #north",
    );
    assert_accepted("  go -> Integer => Sink new aliasNotNorth: #south");
}

// --- `&`: intersection ------------------------------------------------------

#[test]
fn intersection_param_rejects_a_value_outside_the_class_half() {
    assert_rejected(
        "  go -> Integer => Sink new both: \"seven\"",
        "expects Integer & Comparable, got String",
    );
    assert_rejected(
        "  go -> Integer => Sink new both: 3.5",
        "expects Integer & Comparable, got Float",
    );
    assert_rejected(
        "  go: n :: Number -> Integer => Sink new both: n",
        "got Number",
    );
}

#[test]
fn intersection_param_accepts_a_value_of_both_halves() {
    assert_accepted("  go -> Integer => Sink new both: 3");
    assert_accepted("  go: n :: Integer & Comparable -> Integer => Sink new both: n");
}

#[test]
fn intersection_param_rejects_a_subclass_missing_the_protocol_half() {
    let source = format!("{DEMO}\nObject subclass: H\n  go -> Integer => Sink new pet: Cat new\n");
    let diags = analyse_diags(&source);
    assert!(
        diags.iter().any(|d| d
            .message
            .contains("Cat does not conform to protocol Barker")),
        "{diags:?}"
    );
    let source = format!("{DEMO}\nObject subclass: H\n  go -> Integer => Sink new pet: Dog new\n");
    let diags: Vec<_> = analyse_diags(&source)
        .into_iter()
        .filter(|d| {
            d.message.contains("conform to protocol Barker")
                || d.message.starts_with("Argument 1 of")
        })
        .collect();
    assert!(diags.is_empty(), "{diags:?}");
    assert_rejected(
        "  go -> Integer => Sink new pet: \"woof\"",
        "expects Animal & Barker, got String",
    );
}

#[test]
fn intersection_alias_param_is_enforced() {
    assert_rejected(
        "  go -> Integer => Sink new aliasBoth: \"seven\"",
        "expects IntCmp (Integer & Comparable), got String",
    );
    assert_accepted("  go -> Integer => Sink new aliasBoth: 4");
}

#[test]
fn generic_intersection_param_gets_no_type_argument_warning() {
    // A `List(Integer)` is a `Collection(Object)`; it is rejected only for
    // missing `Comparable`, not by comparing type arguments against the
    // whole `Collection(Object) & Comparable` rendering.
    let source =
        format!("{DEMO}\nObject subclass: H\n  go -> Integer => Sink new ordered: #(1, 2)\n");
    let msgs: Vec<_> = analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("ordered:") || m.contains("Comparable"))
        .collect();
    assert_eq!(
        msgs,
        vec!["List does not conform to protocol Comparable".to_string()],
        "{msgs:?}"
    );
    assert_accepted("  go -> Integer => Sink new ordered: \"abc\"");
}

// --- gradual typing ---------------------------------------------------------

#[test]
fn dynamic_argument_is_accepted_outside_a_typed_class() {
    assert_accepted("  go: v -> Integer => Sink new notNorth: v");
    assert_accepted("  go: v -> Integer => Sink new both: v");
}

#[test]
fn dynamic_argument_hits_the_dynamic_in_typed_class_lint() {
    for send in ["notNorth: v", "both: v"] {
        let source = format!("{DEMO}\ntyped Object subclass: H\n  go: v => Sink new {send}\n");
        let diags = analyse_diags(&source);
        assert!(
            diags
                .iter()
                .any(|d| d.message.contains("inferred as Dynamic in typed class")),
            "{send}: {diags:?}"
        );
        assert!(
            !diags.iter().any(|d| d.message.starts_with("Argument 1 of")),
            "{send}: {diags:?}"
        );
    }
}

// --- annotated locals and receivers ----------------------------------------

#[test]
fn difference_local_accepts_another_singleton_but_not_a_plain_symbol() {
    let mismatches = |body: &str| {
        let source = format!("Object subclass: H\n{body}\n");
        analyse_diags(&source)
            .iter()
            .map(|d| d.message.to_string())
            .filter(|m| m.starts_with("Type mismatch"))
            .collect::<Vec<_>>()
    };
    let ok = mismatches("  go -> Integer =>\n    _w :: Symbol \\ #north := #south\n    1");
    assert!(ok.is_empty(), "{ok:?}");
    let bad = mismatches("  go: s :: Symbol -> Integer =>\n    _w :: Symbol \\ #north := s\n    1");
    assert_eq!(bad.len(), 1, "{bad:?}");
}

#[test]
fn send_to_an_intersection_receiver_is_checked_for_dnu() {
    let source = "Object subclass: H\n  go: items :: Collection(Object) & Comparable -> Integer =>\n    items frobnicate\n    items size\n  lt: items :: Collection(Object) & Comparable -> Boolean => items < items\n  inc: n :: Integer & Comparable -> Integer => n + 1\n";
    let dnus: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("does not understand"))
        .collect();
    assert_eq!(
        dnus,
        vec!["Collection does not understand 'frobnicate'".to_string()]
    );
}

#[test]
fn send_to_an_intersection_receiver_infers_the_member_result() {
    let source = "Object subclass: H\n  inc: n :: Integer & Comparable -> Integer =>\n    _s :: String := n + 1\n    1\n";
    let diags = analyse_diags(source);
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("declared as String, got Integer")),
        "{diags:?}"
    );
}

#[test]
fn intersection_alias_param_checks_the_protocol_half() {
    let source =
        format!("{DEMO}\nObject subclass: H\n  go -> Integer => Sink new aliasPet: Cat new\n");
    let diags = analyse_diags(&source);
    assert!(
        diags.iter().any(|d| d
            .message
            .contains("Cat does not conform to protocol Barker")),
        "{diags:?}"
    );
}

#[test]
fn type_variable_argument_to_a_difference_param_is_not_rejected() {
    let source = format!(
        "{DEMO}\nObject subclass: Box(T)\n  put: x :: T -> Integer => Sink new notNorth: x\n"
    );
    let msgs: Vec<_> = analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.starts_with("Argument 1 of"))
        .collect();
    assert!(msgs.is_empty(), "{msgs:?}");
}

#[test]
fn difference_state_slot_and_field_accept_a_fitting_singleton() {
    let source = "Actor subclass: Heading\n  state: heading :: Symbol \\ #north = #south\n  east =>\n    self.heading := #east\n    1\n  north =>\n    self.heading := #north\n    1\n";
    let msgs: Vec<_> = analyse_diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("declared as Symbol \\ #north"))
        .collect();
    assert_eq!(
        msgs,
        vec!["Type mismatch: field `heading` declared as Symbol \\ #north, got #north".to_string()],
        "only `#north` is rejected: {msgs:?}"
    );
}

#[test]
fn intersection_the_resolver_collapses_is_still_enforced() {
    // `Animal & Dog` resolves to `Dog`, `Integer & String` to `Never`; the
    // rendered spelling must not reach the name rules (unknown class).
    assert_rejected(
        "  go -> Integer => Sink new collapsed: \"str\"",
        "expects Animal & Dog, got String",
    );
    assert_rejected(
        "  go -> Integer => Sink new collapsed: Cat new",
        "expects Animal & Dog, got Cat",
    );
    assert_accepted("  go -> Integer => Sink new collapsed: Dog new");
    assert_rejected(
        "  go -> Integer => Sink new impossible: 3",
        "expects Integer & String, got Integer",
    );
    assert_accepted("  go: v -> Integer => Sink new impossible: v");
}

#[test]
fn alias_to_an_intersection_the_resolver_collapses_is_still_enforced() {
    assert_rejected(
        "  go -> Integer => Sink new adopt: \"woof\"",
        "expects Puppy (Animal & Dog), got String",
    );
    assert_accepted("  go -> Integer => Sink new adopt: Dog new");
}

#[test]
fn alias_to_a_plain_protocol_reports_nonconformance_once() {
    // `spelled_alias_expansion` also expands an alias to a plain protocol
    // before the conformance check: a non-conforming argument gets the one
    // conformance warning, and a conforming one none.
    let source =
        format!("{DEMO}\nObject subclass: H\n  go -> Integer => Sink new ordered1: Cat new\n");
    let msgs: Vec<_> = analyse_diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("Comparable") || m.contains("ordered1:"))
        .collect();
    assert_eq!(
        msgs,
        vec!["Cat does not conform to protocol Comparable".to_string()]
    );
    assert_accepted("  go -> Integer => Sink new ordered1: 3");
}
