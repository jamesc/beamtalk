// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6316 (ADR 0161 step 4a-1): argument checks judge by `assignable`. Each
//! test pins a case the string rule answered by accident (an unknown name in
//! a union text waved it through) and the structured rule must still answer.

use super::common::*;

fn expects_arg(diags: &[Diagnostic]) -> bool {
    diags.iter().any(|d| d.message.contains("expects"))
}

/// A class literal and `self` in a class method are class objects; against a
/// union of metatypes they are accepted when a class is below a member.
#[test]
fn class_object_argument_fits_a_union_of_metatypes() {
    let diags = diags(
        r"
Object subclass: Spec
  withKind: k :: Actor class | Nil -> Spec => self

Actor subclass: Worker
  class spec -> Spec => Spec new withKind: self
  class literal -> Spec => Spec new withKind: Worker
",
    );
    assert!(!expects_arg(&diags), "got: {diags:#?}");
}

/// A singleton argument fits `Symbol`, and a class instance does not.
#[test]
fn singleton_argument_is_judged_as_a_symbol() {
    let diags = diags(
        r"
typed Value subclass: Source
  take: s :: Symbol -> Integer => 1
  ok -> Integer => self take: #ok
  bad -> Integer => self take: 3
",
    );
    assert_eq!(
        diags
            .iter()
            .filter(|d| d.message.contains("expects"))
            .count(),
        1,
        "only the integer argument should warn, got: {diags:#?}"
    );
}

/// Every member of a union argument is judged: one misfit is a hint, none
/// fitting is a warning (D7).
#[test]
fn union_argument_members_are_all_judged() {
    let diags = diags(
        r"
typed Value subclass: Source
  take: n :: Integer -> Integer => 1
  mixed: x :: Integer | String -> Integer => self take: x
",
    );
    assert!(expects_arg(&diags), "got: {diags:#?}");
}

/// Hover records a type for an expression unless it carries no provenance:
/// `Dynamic(SelfUnresolved)` behaves as `Dynamic(Unknown)` and is skipped
/// with it, while a `Dynamic` with a reason a person can act on is kept.
#[test]
fn hover_skips_an_unresolved_self_like_unknown() {
    let expr = int_lit(1);
    let mut checker = TypeChecker::new();
    for (reason, recorded) in [
        (DynamicReason::Unknown, false),
        (DynamicReason::SelfUnresolved, false),
        (DynamicReason::UnannotatedParam, true),
    ] {
        checker.post_process_expr_type(&expr, &InferredType::Dynamic(reason));
        assert_eq!(
            checker.type_map().get(expr.span()).is_some(),
            recorded,
            "{reason:?}"
        );
        checker = TypeChecker::new();
    }
}

/// `Beamtalk help:selector:` finds the class by its name too, so only what is no
/// name is an error (BT-7357).
#[test]
fn the_class_of_a_help_may_be_given_by_name() {
    let diags = diags(
        r#"
Object subclass: Asks
  class: x -> String => Beamtalk help: Integer selector: #abs
  symbol: x -> String => Beamtalk help: #Integer selector: #abs
  string: x -> String => Beamtalk help: "Integer" selector: #abs
  number: x -> String => Beamtalk help: 3 selector: #abs
"#,
    );
    let found: Vec<_> = diags
        .iter()
        .filter(|d| d.message.contains("expects"))
        .map(|d| d.message.as_str())
        .collect();
    assert!(
        matches!(found[..], [only] if only.ends_with("got Integer")),
        "{found:?}"
    );
}
