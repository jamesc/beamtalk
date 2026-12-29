// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6644: `self.x` where `x` is not a declared field of the class or an
//! ancestor is a compile error (it used to fail at run time with
//! "key not found"), with a "did you mean `self x`?" hint when a unary
//! method `x` exists.

use super::*;
use crate::source_analysis::Severity;

/// `(message, hint)` of each "unknown field" diagnostic from `analyse(src)`.
fn unknown_fields(src: &str) -> Vec<(String, String)> {
    analyse(&parse_bt(src))
        .result
        .diagnostics
        .into_iter()
        .filter(|d| d.message.starts_with("unknown field"))
        .inspect(|d| assert_eq!(d.severity, Severity::Error))
        .map(|d| {
            (
                d.message.to_string(),
                d.hint.map(|h| h.to_string()).unwrap_or_default(),
            )
        })
        .collect()
}

#[test]
fn value_read_of_method_name_suggests_unary_send() {
    let hits = unknown_fields(
        "Value subclass: Helper\n  field: a :: Integer = 0\n  b -> Integer => 3\n  c -> Integer => self.b",
    );
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert_eq!(hits[0].0, "unknown field `b` on `Helper`");
    assert!(hits[0].1.contains("did you mean `self b`?"), "{hits:?}");
}

#[test]
fn actor_read_of_undeclared_state_is_error() {
    let hits = unknown_fields(
        "Actor subclass: Counter\n  state: count :: Integer = 0\n  bad => self.cuont",
    );
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert_eq!(hits[0].0, "unknown field `cuont` on `Counter`");
    assert!(hits[0].1.contains("did you mean `self.count`?"), "{hits:?}");
}

#[test]
fn actor_write_of_undeclared_state_is_error() {
    let hits = unknown_fields(
        "Actor subclass: Counter\n  state: count :: Integer = 0\n  bad => self.total := 1",
    );
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert_eq!(hits[0].0, "unknown field `total` on `Counter`");
}

#[test]
fn value_write_of_undeclared_field_is_unknown_field_error() {
    let hits =
        unknown_fields("Value subclass: Point\n  field: x :: Integer = 0\n  bad => self.y := 1");
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert_eq!(hits[0].0, "unknown field `y` on `Point`");
}

#[test]
fn inherited_and_declared_fields_are_fine() {
    let hits = unknown_fields(
        "Actor subclass: Base\n  state: n :: Integer = 0\nBase subclass: Derived\n  state: m :: Integer = 0\n  sum => self.n + self.m\n  bump => self.m := self.m + 1",
    );
    assert!(hits.is_empty(), "{hits:?}");
}

#[test]
fn read_inside_nested_block_is_checked() {
    let hits = unknown_fields(
        "Actor subclass: Counter\n  state: count :: Integer = 0\n  bad => #(1) do: [:i | self.nope]",
    );
    assert_eq!(hits.len(), 1, "{hits:?}");
}

#[test]
fn unknown_superclass_chain_is_exempt() {
    let hits = unknown_fields("Elsewhere subclass: Child\n  bad => self.fromParent");
    assert!(hits.is_empty(), "{hits:?}");
}

#[test]
fn testcase_fixture_fields_are_exempt() {
    let hits = unknown_fields(
        "TestCase subclass: FooTest\n  setUp => self.result := 1\n  testIt => self assert: self.result equals: 1",
    );
    assert!(hits.is_empty(), "{hits:?}");
}

#[test]
fn value_write_of_undeclared_field_draws_only_the_unknown_field_error() {
    let n = analyse(&parse_bt(
        "Value subclass: Point\n  field: x :: Integer = 0\n  bad => self.y := 1",
    ))
    .result
    .diagnostics
    .iter()
    .filter(|d| d.severity == Severity::Error)
    .count();
    assert_eq!(n, 1);
}

#[test]
fn field_added_by_field_at_put_is_not_reported() {
    let hits = unknown_fields(
        "Actor subclass: Dyn\n  state: n :: Integer = 0\n  setup => self fieldAt: #extra put: 1\n  extra => self.extra",
    );
    assert!(hits.is_empty(), "{hits:?}");
}

/// BT-6731: a field that only code outside the class adds, with
/// `obj fieldAt: #extra put: 1`, is still reported (a documented limit): the
/// class does not say that it has one.
#[test]
fn field_added_only_from_outside_the_class_is_still_reported() {
    let hits = unknown_fields(
        "Object subclass: Client\n  fill: obj :: Dyn => obj fieldAt: #extra put: 1\n\n\
         Actor subclass: Dyn\n  state: n :: Integer = 0\n  extra => self.extra",
    );
    assert_eq!(hits.len(), 1, "{hits:?}");
    assert_eq!(hits[0].0, "unknown field `extra` on `Dyn`");
}

#[test]
fn self_rebinding_block_in_value_method_keeps_the_slot_error() {
    // `[:self | …]` rebinds `self`, so the undeclared-field check skips it and
    // the value-slot check still owns the write, as it did before BT-6644.
    let diags = analyse(&parse_bt(
        "Value subclass: Point\n  field: x :: Integer = 0\n  bad => [:self | self.y := 1]",
    ))
    .result
    .diagnostics;
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("Cannot assign to slot `y`")),
        "{diags:?}"
    );
}
