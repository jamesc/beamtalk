// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6350 (ADR 0161 follow-up): a bare argument's type arguments are compared
//! with the parameter's, not only its class name. Phase 4 kept the argument path
//! name-only (`class_only`), so `List(Integer)` passed where `List(String)` is
//! declared went unreported.

use super::common::*;

fn type_messages(source: &str) -> Vec<String> {
    let module = parse_ok(source);
    crate::semantic_analysis::analyse(&module)
        .result
        .diagnostics
        .into_iter()
        .filter(|d| matches!(d.category, Some(DiagnosticCategory::Type)))
        .map(|d| d.message.to_string())
        .collect()
}

const PROBE: &str = "Value subclass: Probe\n  \
    takeStrings: l :: List(String) -> Integer => 1\n  \
    takeNumbers: l :: List(Number) -> Integer => 1\n  \
    takeAny: l :: List -> Integer => 1\n  \
    takePairs: d :: Dictionary(Symbol, Integer) -> Integer => 1\n";

#[test]
fn a_mismatched_type_argument_is_reported() {
    let msgs = type_messages(&format!(
        "{PROBE}  bad: l :: List(Integer) -> Integer => self takeStrings: l\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("takeStrings:"), "got: {msgs:#?}");
}

#[test]
fn a_matching_type_argument_is_accepted() {
    let msgs = type_messages(&format!(
        "{PROBE}  ok: l :: List(String) -> Integer => self takeStrings: l\n"
    ));
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

#[test]
fn a_subclass_type_argument_is_accepted_and_a_bare_side_is_gradual() {
    let msgs = type_messages(&format!(
        "{PROBE}  sub: l :: List(Integer) -> Integer => self takeNumbers: l\n  \
           bareActual: l :: List -> Integer => self takeStrings: l\n  \
           bareExpected: l :: List(Integer) -> Integer => self takeAny: l\n"
    ));
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

#[test]
fn a_dictionary_value_type_argument_is_compared() {
    let msgs = type_messages(&format!(
        "{PROBE}  bad: d :: Dictionary(Symbol, String) -> Integer => self takePairs: d\n  \
           ok: d :: Dictionary(Symbol, Integer) -> Integer => self takePairs: d\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("takePairs:"), "got: {msgs:#?}");
}

/// The class side is where the argument path alone decides: the variance pass
/// (`check_variance_in_expr`) reads an *instance* receiver's class, so a
/// class-method call's `List(Integer)` argument was compared by name only.
const CLASS_SIDE: &str = "Value subclass: Probe\n  \
    class takeStrings: l :: List(String) -> Integer => 1\n  \
    class takeNumbers: l :: List(Number) -> Integer => 1\n  \
    class takeAny: l :: List -> Integer => 1\n";

#[test]
fn a_class_side_call_with_a_mismatched_type_argument_is_reported() {
    let msgs = type_messages(&format!(
        "{CLASS_SIDE}  class bad: l :: List(Integer) -> Integer => self takeStrings: l\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("takeStrings:"), "got: {msgs:#?}");
}

#[test]
fn a_class_side_call_with_matching_gradual_or_wider_type_arguments_is_accepted() {
    let msgs = type_messages(&format!(
        "{CLASS_SIDE}  class ok: l :: List(String) -> Integer => self takeStrings: l\n  \
           class sub: l :: List(Integer) -> Integer => self takeNumbers: l\n  \
           class bareActual: l :: List -> Integer => self takeStrings: l\n  \
           class bareExpected: l :: List(Integer) -> Integer => self takeAny: l\n"
    ));
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

#[test]
fn a_class_literal_receiver_compares_the_type_argument_too() {
    let msgs = type_messages(&format!(
        "{CLASS_SIDE}Value subclass: Caller\n  \
           bad: l :: List(Integer) -> Integer => Probe takeStrings: l\n  \
           ok: l :: List(String) -> Integer => Probe takeStrings: l\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("takeStrings:"), "got: {msgs:#?}");
}

/// The argument check and the variance pass spell the expected type differently
/// (`nil` stays `nil` in the declared spelling, `Nil` once resolved), so the pass
/// must skip an argument by span, not by message text: one warning, not two.
#[test]
fn nil_in_a_type_argument_warns_once_on_an_instance_side_call() {
    let msgs = type_messages(
        "Value subclass: Probe\n  \
           takeMaybe: l :: List(String | nil) -> Integer => 1\n  \
           run: l :: List(Integer) -> Integer => self takeMaybe: l\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
}

/// A protocol in a type argument is judged structurally (the registry-aware
/// judgment), on the class side and the instance side: `Box` conforms to
/// `Sized`, so a `List(Box)` variable fits a `List(Sized)` parameter.
#[test]
fn a_protocol_type_argument_is_judged_structurally() {
    let msgs = type_messages(
        "Protocol define: Sized\n  size -> Integer\n\n\
         Object subclass: Box\n  size -> Integer => 1\n\
         Object subclass: Taker\n  \
           class sized: xs :: List(Sized) -> Integer => 1\n  \
           class run: l :: List(Box) -> Integer => self sized: l\n  \
           takeSized: xs :: List(Sized) -> Integer => 1\n  \
           runInstance: l :: List(Box) -> Integer => self takeSized: l\n",
    );
    assert_eq!(msgs, Vec::<String>::new());
}

const OPT: &str = "type Opt = #a | #b\n";

/// D13 is an argument rule: a `Symbol` type-argument slot fits a symbol-literal
/// slot only at a call, instance side or class side.
#[test]
fn a_symbol_slot_fits_a_symbol_literal_slot_for_an_argument() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  \
           take: xs :: List(Opt) -> Integer => 1\n  \
           run: ys :: List(Symbol) -> Integer => self take: ys\n  \
           class takeC: xs :: List(Opt) -> Integer => 1\n  \
           class runC: ys :: List(Symbol) -> Integer => self takeC: ys\n"
    ));
    assert_eq!(msgs, Vec::<String>::new());
}

/// A declared return stays strict: `List(Symbol)` is not a `List(Opt)`.
#[test]
fn a_symbol_slot_does_not_fit_a_symbol_literal_slot_for_a_return() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  ret: syms :: List(Symbol) -> List(Opt) => syms\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(
        msgs[0].contains("List(#a | #b)") || msgs[0].contains("List(Opt)"),
        "got: {msgs:#?}"
    );
}

/// A shape slot is unchanged: `#{#k => Symbol}` is not a `#{#k => #a}`.
#[test]
fn a_shape_slot_is_unchanged() {
    let msgs = type_messages(
        "Value subclass: P\n  \
           shape: s :: #{#k => Symbol} -> Integer =>\n    \
             t :: #{#k => #a} := s\n    \
             t size\n",
    );
    assert!(
        msgs.iter()
            .any(|m| m.contains("not assignable") || m.contains("Type mismatch")),
        "got: {msgs:#?}"
    );
}

/// D13 reaches a nullable parameter and a nested slot too, not only a top-level
/// `Known` parameter (BT-6320 review).
#[test]
fn a_symbol_slot_fits_through_a_union_parameter_and_a_nested_slot() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  \
           takeMaybe: xs :: List(Opt) | Nil -> Integer => 1\n  \
           runMaybe: ys :: List(Symbol) -> Integer => self takeMaybe: ys\n  \
           takeNested: xs :: List(List(Opt)) -> Integer => 1\n  \
           runNested: ys :: List(List(Symbol)) -> Integer => self takeNested: ys\n  \
           class takeMaybeC: xs :: List(Opt) | Nil -> Integer => 1\n  \
           class runMaybeC: ys :: List(Symbol) -> Integer => self takeMaybeC: ys\n  \
           takeList: xs :: List(Opt) -> Integer => 1\n  \
           runUnion: ys :: List(Symbol) | List(Symbol) -> Integer => self takeList: ys\n"
    ));
    assert_eq!(msgs, Vec::<String>::new());
}

/// D13 forgives a `Symbol` slot only: a slot that is itself a wrong symbol
/// literal still warns (`List(#c)` is never a `List(#a | #b)`).
#[test]
fn a_wrong_symbol_literal_slot_still_warns() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  \
           take: xs :: List(Opt) -> Integer => 1\n  \
           run: ys :: List(#c) -> Integer => self take: ys\n  \
           runMixed: ys :: List(#a | #c) -> Integer => self take: ys\n  \
           class takeC: xs :: List(Opt) -> Integer => 1\n  \
           class runC: ys :: List(#c) -> Integer => self takeC: ys\n"
    ));
    assert_eq!(msgs.len(), 3, "got: {msgs:#?}");
    // Each call names the argument type that warns (BT-6377: pin which sites warn).
    assert!(
        msgs.iter()
            .filter(|m| m.contains("'take:'") && m.contains("got List(#c)"))
            .count()
            == 1,
        "instance side List(#c): {msgs:#?}"
    );
    assert!(
        msgs.iter()
            .filter(|m| m.contains("'take:'") && m.contains("got List(#a | #c)"))
            .count()
            == 1,
        "instance side List(#a | #c): {msgs:#?}"
    );
    assert!(
        msgs.iter()
            .filter(|m| m.contains("'takeC:'") && m.contains("got List(#c)"))
            .count()
            == 1,
        "class side List(#c): {msgs:#?}"
    );
}

/// D13 widens per union member: a `Symbol` slot in one member does not excuse a
/// wrong literal in a sibling (`List(#c) | List(Symbol)`).
#[test]
fn a_mixed_union_argument_warns_for_the_wrong_literal_member() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  \
           take: xs :: List(Opt) -> Integer => 1\n  \
           runMixedUnion: ys :: List(#c) | List(Symbol) -> Integer => self take: ys\n"
    ));
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("List(#c)"), "got: {msgs:#?}");
}

/// A union argument of a `Symbol`-slot list and a right-literal list is still accepted.
#[test]
fn a_union_argument_of_symbol_slot_lists_is_accepted() {
    let msgs = type_messages(&format!(
        "{OPT}Value subclass: P\n  \
           take: xs :: List(Opt) -> Integer => 1\n  \
           runUnion: ys :: List(Symbol) | List(#a) -> Integer => self take: ys\n"
    ));
    assert!(
        msgs.iter().all(|m| !m.contains("'take:'")),
        "got: {msgs:#?}"
    );
}
