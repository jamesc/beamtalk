// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7116: every context the checker judges with knows the protocols, so a
//! protocol is judged by conformance wherever it is named: behind an alias, in
//! a type argument, as the element of a typed list and as the parameter of an
//! `on:do:` handler.

use super::bt7111_package_protocol_conformance::{assert_marked_lines, diags_beside};
use super::common::*;

const ENGINE: &str = "Protocol define: Engine\n  start: n :: Integer -> Integer\n";
const GOOD: &str = "Value subclass: Good\n  start: n :: Integer -> Integer => n\n";
const BAD: &str = "Value subclass: Bad\n  other => 1\n";

/// `source` beside [`ENGINE`], [`GOOD`] and [`BAD`] reports exactly its marked
/// lines, whether the protocol is another file's (as `build` and as the
/// language server hand it in) or the same file's.
#[track_caller]
fn assert_reports(source: &str) {
    let others = [ENGINE, GOOD, BAD];
    for protocol_entries in [false, true] {
        let diags = diags_beside(&others, source, protocol_entries);
        assert_marked_lines(source, &diags);
    }
    let same_file = format!("{}{source}", others.concat());
    assert_marked_lines(&same_file, &diags_beside(&[], &same_file, false));
}

#[test]
fn an_alias_of_a_protocol_is_judged_as_the_protocol() {
    assert_reports(
        "type Motor = Engine\n\
         Value subclass: User\n  \
           take: e :: Motor => e\n  \
           ok => self take: Good new\n  \
           no => self take: Bad new // reported\n",
    );
}

#[test]
fn a_protocol_in_a_type_argument_is_judged_by_conformance() {
    assert_reports(
        "Value subclass: User\n  \
           ok: g :: List(Good) =>\n    \
             es :: List(Engine) := g\n    \
             es\n  \
           no: b :: List(Bad) =>\n    \
             es :: List(Engine) := b // reported\n    \
             es\n",
    );
}

/// `add:` takes the list's element type, which only the receiver names.
#[test]
fn a_type_parameter_bound_to_a_protocol_is_judged_by_conformance() {
    assert_reports(
        "Value subclass: User\n  \
           ok: es :: List(Engine) => es add: Good new\n  \
           no: es :: List(Engine) => es add: Bad new // reported\n",
    );
}

/// The handler can receive a value of the protocol: the exception class
/// conforms, or a subclass of it may.
#[test]
fn a_handler_parameter_typed_as_a_protocol_may_receive_the_exception() {
    let messaged = "Protocol define: Messaged\n  message -> String\n";
    let source = "Value subclass: User\n  \
                    ok => [1] on: Error do: [:e :: Messaged | 2]\n  \
                    may => [1] on: Error do: [:e :: Engine | 2]\n  \
                    no => [1] on: Error do: [:e :: Integer | 2] // reported\n";
    for protocol_entries in [false, true] {
        let diags = diags_beside(&[ENGINE, messaged], source, protocol_entries);
        let never: Vec<Diagnostic> = diags
            .into_iter()
            .filter(|d| d.message.contains("the handler never receives"))
            .collect();
        assert_marked_lines(source, &never);
    }
}

/// The set operations a declared type resolves through read the protocols too.
#[test]
fn a_difference_resolved_beside_a_protocol_keeps_it() {
    assert_reports(
        "Value subclass: User\n  \
           take: e :: (Engine | Nil) \\ Nil => e\n  \
           ok => self take: Good new\n",
    );
}
