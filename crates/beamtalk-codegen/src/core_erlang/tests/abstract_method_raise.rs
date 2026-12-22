// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6635: a method whose whole body is `self subclassResponsibility`
//! (`MethodDefinition::is_abstract_body`) raises through
//! `beamtalk_error:raise_subclass_responsibility/4`, so the error names the
//! method and the class that declared it. Anywhere else the send stays the
//! ordinary `Object>>subclassResponsibility`.

use super::{assert_compiles_through_erlc, assert_has, assert_lacks, codegen_checked};

const RAISE: &str = "call 'beamtalk_error':'raise_subclass_responsibility'(";

#[test]
fn instance_side_abstract_body_names_the_method() {
    let code = codegen_checked(
        "abstract Value subclass: Shape\n  area => self subclassResponsibility\n",
        "bt@shape",
    );
    assert_has(
        "instance-side abstract body",
        &code,
        &[RAISE, "'Shape', 'false', 'area')"],
    );
    assert_compiles_through_erlc("bt@shape", &code);
}

#[test]
fn class_side_abstract_body_names_the_method() {
    let code = codegen_checked(
        "abstract Value subclass: Shape\n  class unit => ^ self subclassResponsibility\n",
        "bt@shape",
    );
    assert_has(
        "class-side abstract body",
        &code,
        &[RAISE, "'Shape', 'true', 'unit')"],
    );
    assert_compiles_through_erlc("bt@shape", &code);
}

/// A method that raises `subclassResponsibility` on one path only has a real
/// default: the send is the ordinary one.
#[test]
fn conditional_subclass_responsibility_is_an_ordinary_send() {
    let code = codegen_checked(
        "Value subclass: Shape\n  area: x => x isNil ifTrue: [self subclassResponsibility] ifFalse: [x]\n",
        "bt@shape",
    );
    assert_lacks("conditional raise", &code, &[RAISE]);
}

#[test]
fn actor_abstract_body_names_the_method() {
    let code = codegen_checked(
        "abstract Actor subclass: Worker\n  work => self subclassResponsibility\n",
        "bt@worker",
    );
    assert_has(
        "actor abstract body",
        &code,
        &[RAISE, "'Worker', 'false', 'work')"],
    );
    assert_compiles_through_erlc("bt@worker", &code);
}
