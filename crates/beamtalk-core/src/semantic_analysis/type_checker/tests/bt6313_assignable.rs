// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6313 (ADR 0161 step 2): [`assignable`] pins each owner decision D1–D10
//! with the smallest pair that shows it, and the boundary function's alias
//! dependencies.

use super::super::assignability::{
    Mode, assignable, assignable_with_variance, resolve_declared_boundary, return_refinement,
};
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;

fn h() -> ClassHierarchy {
    ClassHierarchy::with_builtins()
}

fn ty(text: &str) -> InferredType {
    resolve_declared_boundary(&DeclaredType::parse(text), &h(), None, None).0
}

fn lenient(actual: &str, expected: &str) -> bool {
    assignable(&ty(actual), &ty(expected), &h(), Mode::Lenient)
}

fn strict(actual: &str, expected: &str) -> bool {
    assignable(&ty(actual), &ty(expected), &h(), Mode::Strict)
}

#[test]
fn nominal_subtyping_and_unknown_classes() {
    assert!(lenient("Integer", "Number"));
    assert!(strict("Integer", "Number"));
    assert!(!lenient("Number", "Integer"));
    assert!(!strict("Integer", "String"));
    // The unknown-class escape is the lenient mode's alone.
    assert!(lenient("NoSuchClass", "Integer"));
    assert!(!strict("NoSuchClass", "Integer"));
    assert!(lenient("Integer", "NoSuchClass"));
    assert!(!strict("Integer", "NoSuchClass"));
}

#[test]
fn d3_self_is_opaque_and_gradual_in_both_modes() {
    assert!(lenient("Integer", "Self"));
    assert!(strict("Integer", "Self"));
    assert!(strict("Self", "Integer"));
}

#[test]
fn d4_nil_spellings_resolve_to_one_class_and_reject_non_members() {
    assert!(strict("Nil", "UndefinedObject"));
    assert!(strict("Nil", "Integer | Nil"));
    assert!(strict("nil", "Integer | Nil"));
    // A lowercase `nil` member no longer disables the check for the union.
    assert!(!lenient("Float", "Integer | String | nil"));
    assert!(!strict("Float", "Integer | String | nil"));
    assert!(!lenient("#a", "nil"));
}

#[test]
fn d5_a_type_variable_is_gradual_in_both_modes() {
    assert!(lenient("A", "B"));
    assert!(strict("A", "B"));
    assert!(strict("T", "Integer"));
    assert!(strict("Integer", "T"));
    assert!(strict("List(T)", "List(Integer)"));
}

#[test]
fn d6_a_union_inside_a_type_argument_needs_every_member() {
    assert!(!lenient("Array(Integer | String)", "Array(Integer)"));
    assert!(!strict("Array(Integer | String)", "Array(Integer)"));
    assert!(lenient("Array(Integer)", "Array(Integer | String)"));
    assert!(lenient(
        "Array(Integer | String)",
        "Array(Integer | String)"
    ));
    assert!(!lenient("Array(Array(Integer))", "Array(Array(String))"));
}

#[test]
fn d7_a_union_actual_needs_every_member_in_both_modes() {
    assert!(!lenient("Integer | String", "Integer"));
    assert!(!strict("Integer | String", "Integer"));
    assert!(lenient("Integer | String", "String | Integer"));
    // Equal singleton unions agree whatever the member order.
    assert!(lenient(
        "#permanent | #transient",
        "#transient | #permanent"
    ));
    assert!(strict("#permanent | #transient", "#transient | #permanent"));
}

#[test]
fn d8_a_union_expected_is_judged_in_the_callers_mode() {
    assert!(lenient("Foo", "Integer | String"));
    assert!(!strict("Foo", "Integer | String"));
    assert!(strict("Integer", "Integer | String"));
    assert!(!strict("Float", "Integer | String"));
}

#[test]
fn d9_the_class_shortcut_is_kept_until_class_literals_infer_meta() {
    assert!(lenient("Integer", "Class"));
    assert!(lenient("Array(Integer)", "Class"));
    assert!(!strict("Integer", "Class"));
}

#[test]
fn d10_never_and_dynamic() {
    assert!(strict("Never", "Integer"));
    assert!(strict("Never", "Never"));
    assert!(strict("Never", "Class"));
    assert!(!lenient("Integer", "Never"));
    assert!(!strict("Integer", "Never"));
    // Gradual: `Dynamic` flows into and out of everything, `Never` included.
    assert!(strict("Dynamic", "Never"));
    assert!(strict("Dynamic", "Integer"));
    assert!(strict("Integer", "Dynamic"));
}

#[test]
fn singletons_are_below_symbol_not_the_reverse() {
    assert!(strict("#ok", "#ok"));
    assert!(strict("#ok", "Symbol"));
    assert!(strict("#ok", "#ok | #error"));
    assert!(!strict("#ok", "#error"));
    assert!(!lenient("Symbol", "#ok"));
    assert!(strict("#ok", "Object"));
    assert!(!strict("#ok", "String"));
}

#[test]
fn generic_arguments_and_positional_tuples() {
    assert!(lenient("Array", "Array(Integer)"));
    assert!(lenient("Array(Integer)", "Array"));
    assert!(!lenient("Array(Integer)", "Array(String)"));
    assert!(!lenient(
        "Tuple(Integer, String)",
        "Tuple(Integer, String, Symbol)"
    ));
    assert!(lenient("Tuple", "Tuple(Integer, String)"));
}

#[test]
fn variance_follows_the_class_not_the_mode() {
    let h = h();
    let covariant = |a: &str, e: &str| assignable_with_variance(&ty(a), &ty(e), &h);
    // An unsealed or mutable class falls back to the strict rule.
    assert_eq!(
        covariant("Array(Integer)", "Array(Number)"),
        strict("Array(Integer)", "Array(Number)")
    );
    assert!(!covariant("Integer", "String"));
}

#[test]
fn return_refinement_is_conservative_for_opaque_types() {
    let h = h();
    let refines = |a: &str, e: &str| return_refinement(&ty(a), &ty(e), &h);
    assert!(refines("Integer", "Number"));
    assert!(!refines("String | Result(String, Error)", "String"));
    assert!(refines("Integer", "Self"));
    assert!(refines("T", "Integer"));
    assert!(refines("Integer", "Integer | Nil"));
}

#[test]
fn the_boundary_returns_the_aliases_it_expanded() {
    let h = h();
    let (module, _) = crate::source_analysis::parse(crate::source_analysis::lex_with_eof(
        "type Speed = #slow | #fast\ntype Pace = Speed | #stop\n",
    ));
    let mut aliases = AliasRegistry::new();
    let _ = aliases.add_pre_loaded(
        AliasRegistry::extract_alias_infos(&module),
        &h,
        &crate::semantic_analysis::protocol_registry::ProtocolRegistry::new(),
        None,
    );
    let (resolved, deps) =
        resolve_declared_boundary(&DeclaredType::parse("Pace"), &h, Some(&aliases), None);
    assert_eq!(
        deps,
        vec![EcoString::from("Pace"), EcoString::from("Speed")]
    );
    assert!(assignable(&ty("#slow"), &resolved, &h, Mode::Strict));
    assert!(!assignable(&ty("#other"), &resolved, &h, Mode::Strict));
    let (plain, no_deps) =
        resolve_declared_boundary(&DeclaredType::parse("Integer"), &h, Some(&aliases), None);
    assert_eq!(plain.display_name(), "Integer");
    assert!(no_deps.is_empty());
}
