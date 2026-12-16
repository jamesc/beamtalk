// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rules 4 and 6: a parenthesised expression that spans lines closes
//! with its `)` alone at the indent of the line its `(` opens on; a message
//! after it stays on that closing line when it fits.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

fn assert_round_trips(source: &str) {
    let once = formatted(source);
    assert_eq!(formatted(&once), once, "second pass changed it");
    assert_eq!(
        ast_fingerprint(&parse_source(source)),
        ast_fingerprint(&parse_source(&once)),
        "a different program:\n{once}"
    );
}

#[test]
fn a_paren_that_fits_is_unchanged() {
    let src = "Object subclass: Foo\n\n  m => (a and: [b]) ifTrue: [c]\n";
    assert_eq!(formatted(src), src);
}

#[test]
fn a_multi_line_paren_closes_alone_and_a_unary_message_follows_it() {
    let src = "Object subclass: Foo\n\n  select: block =>\n    result := (self inject: #() into: [:acc :each | (block value: each) ifTrue: [acc addFirst: each] ifFalse: [acc]]) reversed\n    result\n";
    assert_eq!(
        formatted(src),
        "Object subclass: Foo

  select: block =>
    result := (self
      inject: #()
      into: [:acc :each | (block value: each) ifTrue: [acc addFirst: each] ifFalse: [acc]]
    ) reversed
    result
"
    );
    assert_round_trips(src);
}

#[test]
fn a_keyword_message_after_a_multi_line_paren_stays_on_the_closing_line_when_it_fits() {
    let src = "Object subclass: Foo\n\n  m =>\n    (self computeSomethingVeryLongIndeedWith: argumentNumberOne and: argumentNumberTwo andAlso: argumentNumberThree) ifTrue: [a] ifFalse: [b]\n";
    let out = formatted(src);
    assert!(out.contains("\n    ) ifTrue: [a] ifFalse: [b]\n"), "{out}");
    assert_round_trips(src);
}

#[test]
fn a_keyword_message_that_does_not_fit_the_closing_line_breaks_under_it() {
    let tail = "x".repeat(60);
    let src = format!(
        "Object subclass: Foo\n\n  m =>\n    (self computeSomethingVeryLongIndeedWith: argumentNumberOne and: argumentNumberTwo andAlso: argumentNumberThree) ifTrue: [{tail}] ifFalse: [{tail}]\n"
    );
    let out = formatted(&src);
    assert!(
        out.contains("\n    )\n      ifTrue: [") || out.contains("\n    ) ifTrue: [\n"),
        "{out}"
    );
    assert_round_trips(&src);
}

#[test]
fn a_match_arm_breaks_after_the_arrow_then_the_paren_closes_at_the_body_indent() {
    let src = "Object subclass: Foo\n\n  m: aBlock =>\n    aBlock match: [\n      block :: Block -> block value;\n      other :: Object -> (self rejectArgument: aBlock selector: #and: position: 1 parameter: #aBlock expected: Boolean)\n    ]\n";
    let out = formatted(src);
    assert!(out.contains("other :: Object ->\n        (self"), "{out}");
    assert!(out.contains("\n        )\n"), "{out}");
    assert_round_trips(src);
}
