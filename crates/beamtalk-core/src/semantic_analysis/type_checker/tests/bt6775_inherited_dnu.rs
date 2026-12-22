// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! An inherited `doesNotUnderstand:args:` override is seen: a send to a
//! subclass of an override gets no "does not understand" hint (BT-6775).

use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::receiver_knowledge::classify_receiver;

const ROOTS: [&str; 3] = ["Value", "Object", "Actor"];

/// `Base < root`, `Mid < Base`, `Leaf < Mid`, with `method` on `Base`.
fn chain(root: &str, method: &str, sends: &str) -> Vec<String> {
    let source = format!(
        "{root} subclass: Base\n{method}\n\nBase subclass: Mid\n\nMid subclass: Leaf\n\n{sends}\n"
    );
    diags_parse_ok(&source)
        .into_iter()
        .map(|d| d.message.to_string())
        .collect()
}

fn assert_no_dnu(messages: &[String], context: &str) {
    assert!(
        !messages.iter().any(|m| m.contains("does not understand")),
        "{context}: {messages:?}"
    );
}

fn dnu_count(messages: &[String]) -> usize {
    messages
        .iter()
        .filter(|m| m.contains("does not understand"))
        .count()
}

#[test]
fn instance_override_is_inherited() {
    let method = "  doesNotUnderstand: selector args: arguments => 1";
    for root in ROOTS {
        for class in ["Base", "Mid", "Leaf"] {
            let new = if root == "Actor" { "spawn" } else { "new" };
            let messages = chain(root, method, &format!("{class} {new} zork"));
            assert_no_dnu(&messages, &format!("{root} / {class}"));
        }
    }
}

#[test]
fn class_side_override_is_inherited() {
    let method = "  class doesNotUnderstand: selector args: arguments => 1";
    for root in ROOTS {
        for class in ["Base", "Mid", "Leaf"] {
            let messages = chain(root, method, &format!("{class} zork"));
            assert_no_dnu(&messages, &format!("{root} / {class} class"));
        }
    }
}

#[test]
fn no_override_keeps_the_hint() {
    for root in ROOTS {
        let new = if root == "Actor" { "spawn" } else { "new" };
        for class in ["Base", "Mid", "Leaf"] {
            let instance = chain(root, "  other => 1", &format!("{class} {new} zork"));
            assert_eq!(dnu_count(&instance), 1, "{root} / {class}: {instance:?}");
            let class_side = chain(root, "  other => 1", &format!("{class} zork"));
            assert_eq!(
                dnu_count(&class_side),
                1,
                "{root} / {class}: {class_side:?}"
            );
        }
    }
}

#[test]
fn an_override_covers_only_its_own_side() {
    let instance_only = chain(
        "Value",
        "  doesNotUnderstand: selector args: arguments => 1",
        "Leaf zork",
    );
    assert_eq!(dnu_count(&instance_only), 1, "{instance_only:?}");
    let class_only = chain(
        "Value",
        "  class doesNotUnderstand: selector args: arguments => 1",
        "Leaf new zork",
    );
    assert_eq!(dnu_count(&class_only), 1, "{class_only:?}");
}

#[test]
fn a_method_inherited_through_an_override_keeps_its_block_parameter_types() {
    let messages = chain(
        "Value",
        "  doesNotUnderstand: selector args: arguments => 1\n\n  \
         visit: block :: Block(Integer, Object) => block value: 1",
        "Leaf new visit: [:n | n zork]",
    );
    assert_eq!(dnu_count(&messages), 1, "{messages:?}");
}

/// The block parameters of a method found on a union member stay typed when the
/// member inherits an override.
#[test]
fn a_union_member_inheriting_an_override_contributes_its_block_parameter_types() {
    let messages = chain(
        "Value",
        "  doesNotUnderstand: selector args: arguments => 1\n\n  \
         visit: block :: Block(Integer, Object) => block value: 1",
        "Value subclass: Other\n  visit: block :: Block(String, Object) => block value: \"s\"\n\n\
         Value subclass: Probe\n  probe: u :: Leaf | Other => u visit: [:n | n zork]",
    );
    // Both members contribute, so `Integer` and `String` merge to `Dynamic` and
    // `n zork` gets no hint. Skipping `Leaf` would leave `String`, and one hint.
    assert_eq!(dnu_count(&messages), 0, "{messages:?}");
}

/// The control for the test above: the same union send, with members that agree
/// on the block parameter type, does get a hint. So the silence there can only
/// come from merging the two types.
#[test]
fn a_union_send_types_the_block_parameters_its_members_agree_on() {
    let messages = chain(
        "Value",
        "  visit: block :: Block(Integer, Object) => block value: 1",
        "Value subclass: Other\n  visit: block :: Block(Integer, Object) => block value: 2\n\n\
         Value subclass: Probe\n  probe: u :: Leaf | Other => u visit: [:n | n zork]",
    );
    assert_eq!(dnu_count(&messages), 1, "{messages:?}");
}

/// `ProtoObject`'s own definition is the root default, so a receiver typed
/// `ProtoObject` is fully known, like one typed `Object`.
#[test]
fn the_root_default_is_not_an_override() {
    let hierarchy = ClassHierarchy::with_builtins();
    assert!(!hierarchy.has_instance_dnu_override("ProtoObject"));
    assert!(classify_receiver("ProtoObject", &hierarchy, false).is_closed_complete());
}
