// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0166 (decision 1): a send to an element of an annotated collection
//! compiles to the guarded `Mod:dispatch/3` call, and the same send over a
//! bare `List` stays a dynamic send.
//!
//! The element type flows from `List(Body)` into a `do:`/`inject:into:`/
//! `collect:` block parameter and into the result of `first`, `inject:into:`
//! and `collect:`. The guarded shape itself (a class-tag guard around
//! `Mod:dispatch/3`, no `Mod:x/1`, no map pattern) is unchanged.

use super::{assert_has, assert_lacks, codegen};

/// The caller comes first (`generate_module` compiles the first class); the
/// element class `Body` second. `ELEM` is the element type of the list.
fn caller(elem: &str, method: &str) -> String {
    format!(
        concat!(
            "Object subclass: Caller\n",
            "  {method}\n\n",
            "sealed Value subclass: Body\n",
            "  field: x :: Integer = 0\n",
        ),
        method = method.replace("ELEM", elem)
    )
}

const GUARDED: &str = "call 'bt@body':'dispatch'('x'";
/// The runtime send of the selector `x`, whatever the receiver variable.
const DYNAMIC_X: &str = ", 'x', [])";
const DYNAMIC: &str = "beamtalk_message_dispatch':'send'(";
/// The class-tag guard's arm for the element class.
const TAG_ARM: &str = "<~{'$beamtalk_class' := 'Body'}~> when 'true'";

fn assert_guarded(what: &str, method: &str) {
    let code = codegen(&caller("List(Body)", method));
    assert_has(
        &format!("{what}: should be a guarded dispatch/3 call."),
        &code,
        &[GUARDED],
    );
    assert_has(
        &format!("{what}: the guard is the class tag."),
        &code,
        &["<~{'$beamtalk_class' := ", TAG_ARM],
    );
    assert_lacks(
        &format!("{what}: no direct Mod:__method_x/1 call."),
        &code,
        &["call 'bt@body':'__method_x'("],
    );
    super::assert_compiles_through_erlc("test", &code);
}

fn assert_dynamic(what: &str, method: &str) {
    let code = codegen(&caller("List", method));
    assert_lacks(
        &format!("{what}: a bare List gives no guarded call."),
        &code,
        &[GUARDED],
    );
    assert_has(
        &format!("{what}: a bare List send stays dynamic."),
        &code,
        &[DYNAMIC, DYNAMIC_X],
    );
    // The `x` send itself (not only some other send, such as `acc + …`) goes
    // through the runtime send.
    let x_sends = code
        .lines()
        .filter(|l| l.contains(DYNAMIC) && l.contains(DYNAMIC_X))
        .count();
    assert!(
        x_sends >= 1,
        "{what}: expected the `x` send on beamtalk_message_dispatch:send. Got:\n{code}"
    );
}

const DO: &str =
    "run: ps :: ELEM -> Integer =>\n    last := 0\n    ps do: [:o | last := o x]\n    last";
const FIRST: &str = "run: ps :: ELEM -> Integer => ps first x";
const INJECT: &str = "run: ps :: ELEM -> Integer =>\n    ps inject: 0 into: [:acc :o | acc + o x]";
const COLLECT: &str = "run: ps :: ELEM -> List =>\n    ps collect: [:o | o x]";
const INJECT_RESULT: &str =
    "run: ps :: ELEM -> Integer =>\n    (ps inject: ps first into: [:acc :o | o]) x";
const COLLECT_RESULT: &str = "run: ps :: ELEM -> Integer =>\n    (ps collect: [:o | o]) first x";

#[test]
fn do_block_parameter_send_is_guarded() {
    assert_guarded("do: block parameter", DO);
}

#[test]
fn first_result_send_is_guarded() {
    assert_guarded("first result", FIRST);
}

#[test]
fn inject_into_block_parameter_send_is_guarded() {
    assert_guarded("inject:into: block parameter", INJECT);
}

#[test]
fn collect_block_parameter_send_is_guarded() {
    assert_guarded("collect: block parameter", COLLECT);
}

#[test]
fn inject_into_result_send_is_guarded() {
    assert_guarded("inject:into: result", INJECT_RESULT);
}

#[test]
fn collect_result_send_is_guarded() {
    assert_guarded("collect: result", COLLECT_RESULT);
}

#[test]
fn bare_list_element_sends_stay_dynamic() {
    assert_dynamic("do:", DO);
    assert_dynamic("first", FIRST);
    assert_dynamic("inject:into:", INJECT);
    assert_dynamic("collect:", COLLECT);
}
