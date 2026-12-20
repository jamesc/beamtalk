// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6545: a `Block`'s parameter types are contravariant, its result
//! covariant (the one `assignable` rule, ADR 0161). A non-shape parameter slot
//! is in fact bivariant: it also keeps the narrower direction for the stdlib's
//! loose slots (`on:do:`, `to:by:do:`); only shape slots are contravariant-only.

use super::common::*;

#[test]
fn wider_parameter_block_is_accepted_where_narrower_is_expected() {
    let msgs = messages(
        "typed Object subclass: Demo\n  find: xs :: List(Integer) pred: p :: Block(Object, Boolean) -> Integer =>\n    xs detect: p ifNone: [0]\n",
    );
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn narrower_parameter_block_stays_accepted_for_loose_stdlib_slots() {
    // `on:do:` declares its handler `Block(Object, Object)`; a handler taking
    // an `Error` must stay clean.
    let msgs = messages(
        "typed Object subclass: Demo\n  run -> Integer =>\n    [1 + 1] on: Error do: [:e :: Error | 0]\n",
    );
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn block_result_stays_covariant() {
    let msgs = messages(
        "typed Object subclass: Demo\n  take: p :: Block(Integer, Object) -> Integer => 0\n  ok: q :: Block(Integer, Integer) -> Integer => self take: q\n  bad: r :: Block(Integer, Object) -> Integer => self takeInt: r\n  takeInt: p :: Block(Integer, Integer) -> Integer => 0\n",
    );
    assert_eq!(msgs.len(), 1, "{msgs:#?}");
    assert!(msgs[0].contains("takeInt:"), "{msgs:#?}");
}
