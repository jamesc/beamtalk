// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Field reads of `Value` methods, and the metadata the runtime reads to answer
//! for a field an instance lacks (BT-6773).

use super::{assert_has, assert_lacks, codegen_named};

/// Every field a method reads is matched once, in its head, and the body has
/// no read left: a loop, a branch or a repeated read costs no further lookup.
#[test]
fn a_value_method_matches_its_fields_in_the_head() {
    let code = codegen_named(
        "Value subclass: Pt\n  field: x = 0\n  field: y = 0\n  \
         near: k => #(1, 2) collect: [:n | (self.x * self.x) + self.y + n + k]\n",
        "bt@pt",
    );
    assert_has(
        "one match, and a retry with the completed instance",
        &code,
        &[
            "'x' := _Slot",
            "'y' := _Slot",
            "call 'beamtalk_value_shape':'complete'(Self, ['x', 'y'])",
            "apply 'near:'/2(_Completed",
        ],
    );
    assert_lacks(
        "no other read of a field",
        &code,
        &["call 'maps':'get'('x'", "call 'maps':'get'('y'"],
    );
}

#[test]
fn a_method_that_reads_no_field_has_no_head_match() {
    let code = codegen_named(
        "Value subclass: Pt\n  field: x = 0\n  twice: k => k + k\n",
        "bt@pt",
    );
    assert_lacks("no completion", &code, &["'complete'"]);
}

/// A `TestCase` may assign `self.x`, so a read must see the latest `Self{N}`;
/// an actor's state is migrated and an `Object` has no fields.
#[test]
fn only_an_immutable_value_reads_fields_in_the_head() {
    for src in [
        "TestCase subclass: T\n  field: x = 0\n  setUp => self.x := 1\n  testX => self.x\n",
        "Actor subclass: A\n  state: x = 0\n  readX => self.x\n",
    ] {
        assert_lacks(src, &codegen_named(src, "bt@t"), &["'complete'"]);
    }
}

/// `required_fields` lists the fields that have no default and do not admit
/// `nil`, an alias resolved.
#[test]
fn meta_lists_the_required_fields_of_a_value() {
    let code = codegen_named(
        "type MaybeInt = Integer | Nil\n\ntyped Value subclass: V\n  \
         field: a :: Integer = 1\n  field: b :: Integer\n  field: c :: Integer | Nil\n  \
         field: d :: MaybeInt\n",
        "bt@v",
    );
    assert_has("only b", &code, &["'required_fields' => ['b']"]);
    let code = codegen_named("Value subclass: V\n  field: a = 1\n", "bt@v");
    assert_lacks("omitted when empty", &code, &["required_fields"]);
}
