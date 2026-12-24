// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7042: the getters of a built-in class that inherits from `Value` through
//! another class (`Collection(Integer) subclass: Interval`) are known, as a
//! user's class of that shape has them.

use super::common::*;

#[test]
fn a_getter_of_an_indirect_builtin_value_has_its_type() {
    let diags = diags_with_expect(
        "typed Object subclass: User\n  \
           bounds: i :: Interval -> Integer => i from + i to + i step\n  \
           wrong: i :: Interval -> String => i from\n  \
           counts: b :: Bag(Symbol) -> Dictionary(Symbol, Integer) => b counts\n  \
           reason: e :: ActorStopped -> Symbol => e reason\n",
    );
    let [wrong] = diags.as_slice() else {
        panic!("one finding expected: {diags:#?}");
    };
    assert!(wrong.message.contains("body returns Integer"), "{wrong:?}");
}

#[test]
fn a_selector_that_does_not_exist_is_still_reported() {
    let diags = diags_with_expect("Object subclass: User\n  x => (1 to: 3) fromm\n");
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("does not understand")),
        "{diags:#?}"
    );
}

/// Every built-in value has a getter for each of its fields.
#[test]
fn every_builtin_value_has_its_getters() {
    let hierarchy = ClassHierarchy::with_builtins();
    let mut indirect = 0;
    for (name, info) in hierarchy.iter_classes() {
        if !hierarchy.is_value_subclass(name) || info.state.is_empty() {
            continue;
        }
        assert!(info.is_value, "{name}");
        indirect += usize::from(info.superclass.as_deref() != Some("Value"));
        for field in &info.state {
            assert!(
                info.methods.iter().any(|m| m.selector == *field),
                "{name} has no getter `{field}`"
            );
        }
    }
    assert!(indirect > 0, "no indirect built-in value to check");
}
