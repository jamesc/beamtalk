// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6317 (ADR 0161 step 4b): a union value's members are judged with their
//! type arguments at a field assignment and at a state default, as the string
//! rule did (`Array(Integer)` against `Array(String)`); only a bare value is
//! reduced to its class.

use super::common::*;

fn mismatches(diags: &[Diagnostic]) -> usize {
    diags
        .iter()
        .filter(|d| d.message.contains("Type mismatch") || d.message.contains("declared as"))
        .count()
}

#[test]
fn generic_union_member_is_checked_at_a_field_assignment() {
    let diags = diags(
        r"
typed Actor subclass: Holder
  state: items :: Array(String) | Nil = nil
  set: flag :: Boolean =>
    self.items := flag ifTrue: [#[1, 2]] ifFalse: [nil]
",
    );
    assert!(mismatches(&diags) > 0, "got: {diags:#?}");
}

#[test]
fn generic_union_member_is_checked_at_a_state_default() {
    let diags = diags(
        r"
typed Actor subclass: Holder
  state: items :: Array(String) | Nil = (true ifTrue: [#[1, 2]] ifFalse: [nil])
",
    );
    assert!(mismatches(&diags) > 0, "got: {diags:#?}");
}

#[test]
fn matching_generic_union_member_is_accepted() {
    let diags = diags(
        r#"
typed Actor subclass: Holder
  state: items :: Array(String) | Nil = nil
  set: flag :: Boolean =>
    self.items := flag ifTrue: [#["a"]] ifFalse: [nil]
"#,
    );
    assert_eq!(mismatches(&diags), 0, "got: {diags:#?}");
}

/// A union value with one unjudged member (a class the hierarchy does not
/// know) is accepted whole by a set-operator parameter, alone or inside a
/// union: the gradual rule is the same on both (BT-6317 review).
#[test]
fn unjudged_union_member_is_gradual_for_a_set_operator_parameter() {
    let diags = diags(
        r"
typed Value subclass: Probe
  alone: s :: Symbol \ #north -> Integer => 1
  inUnion: s :: (Symbol \ #north) | Nil -> Integer => 1
  go: x :: NoSuchClass | String -> Integer =>
    self alone: x
    self inUnion: x
    1
",
    );
    assert!(
        !diags.iter().any(|d| d.message.contains("expects")),
        "got: {diags:#?}"
    );
}
