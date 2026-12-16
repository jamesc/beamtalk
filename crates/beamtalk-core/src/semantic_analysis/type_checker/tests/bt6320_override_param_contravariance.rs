// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6320 (ADR 0161 follow-up): an override's parameter types are contravariant.
//! The parent's parameter type must fit the child's, so a child may widen a
//! parameter (`Object` for `Integer`) but not narrow it (`Integer` for
//! `Object`): a caller holding the parent type may pass anything the parent
//! accepts. Return types stay covariant.

use super::common::*;

fn override_warnings(source: &str) -> Vec<String> {
    let module = parse_ok(source);
    crate::semantic_analysis::analyse(&module)
        .result
        .diagnostics
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("incompatible with parent's"))
        .collect()
}

#[test]
fn a_narrowing_parameter_override_warns() {
    let msgs = override_warnings(
        "Object subclass: Base\n  foo: x :: Object -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: Integer -> Integer => 2\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("Parameter 1 of 'foo:'"), "got: {msgs:#?}");
}

#[test]
fn a_widening_parameter_override_is_accepted() {
    let msgs = override_warnings(
        "Object subclass: Base\n  foo: x :: Integer -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: Object -> Integer => 2\n",
    );
    assert_eq!(msgs, Vec::<String>::new());
}

#[test]
fn an_identical_and_an_unrelated_parameter_override() {
    let same = override_warnings(
        "Object subclass: Base\n  foo: x :: Integer -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: Integer -> Integer => 2\n",
    );
    assert_eq!(same, Vec::<String>::new());
    let unrelated = override_warnings(
        "Object subclass: Base\n  foo: x :: Integer -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: String -> Integer => 2\n",
    );
    assert_eq!(unrelated.len(), 1, "got: {unrelated:#?}");
}

#[test]
fn a_class_side_override_is_contravariant_too() {
    let narrowing = override_warnings(
        "Object subclass: Base\n  class foo: x :: Number -> Integer => 1\n\
         Base subclass: Child\n  class foo: x :: Integer -> Integer => 2\n",
    );
    assert_eq!(narrowing.len(), 1, "got: {narrowing:#?}");
    let widening = override_warnings(
        "Object subclass: Base\n  class foo: x :: Integer -> Integer => 1\n\
         Base subclass: Child\n  class foo: x :: Number -> Integer => 2\n",
    );
    assert_eq!(widening, Vec::<String>::new());
}

#[test]
fn a_union_parameter_override_widens_and_narrows_by_member() {
    // Parent takes `Integer`; a child taking `Integer | String` accepts it.
    let widening = override_warnings(
        "Object subclass: Base\n  foo: x :: Integer -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: Integer | String -> Integer => 2\n",
    );
    assert_eq!(widening, Vec::<String>::new());
    // Parent takes `Integer | String`; a child taking only `Integer` rejects a String.
    let narrowing = override_warnings(
        "Object subclass: Base\n  foo: x :: Integer | String -> Integer => 1\n\
         Base subclass: Child\n  foo: x :: Integer -> Integer => 2\n",
    );
    assert_eq!(narrowing.len(), 1, "got: {narrowing:#?}");
}

#[test]
fn return_types_stay_covariant() {
    let narrowing = override_warnings(
        "Object subclass: Base\n  foo -> Number => 1\n\
         Base subclass: Child\n  foo -> Integer => 2\n",
    );
    assert_eq!(narrowing, Vec::<String>::new());
    let widening = override_warnings(
        "Object subclass: Base\n  foo -> Integer => 1\n\
         Base subclass: Child\n  foo -> Number => 2\n",
    );
    assert_eq!(widening.len(), 1, "got: {widening:#?}");
    assert!(
        widening[0].contains("Return type of 'foo'"),
        "got: {widening:#?}"
    );
}
