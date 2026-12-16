// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 7: `cond ifTrue: [one statement]` hugs the keyword only when
//! the block holds several statements or the two-line form does not fit.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

fn in_method(body: &str) -> String {
    format!("Object subclass: Foo\n\n  m =>\n    {body}\n")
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
fn a_one_statement_block_that_fits_under_its_receiver_goes_there() {
    let src = in_method(
        "someCondition isTrueOrSomethingLongEnoughToPushThingsOver ifTrue: [self doSomethingWith: anArgument and: another]",
    );
    assert_eq!(
        formatted(&src),
        "Object subclass: Foo

  m =>
    someCondition isTrueOrSomethingLongEnoughToPushThingsOver
      ifTrue: [self doSomethingWith: anArgument and: another]
"
    );
    assert_round_trips(&src);
}

#[test]
fn a_one_statement_block_too_wide_for_the_two_line_form_hugs() {
    let long = "x".repeat(70);
    let src = in_method(&format!(
        "someCondition isTrueOrSomethingLongEnoughToPushThingsOver ifTrue: [self doSomething: {long} with: {long}]"
    ));
    let out = formatted(&src);
    assert!(out.contains("ifTrue: [\n"), "hugs the keyword: {out}");
    assert_round_trips(&src);
}

#[test]
fn a_block_of_several_statements_still_hugs() {
    let src = in_method(
        "someCondition ifTrue: [self doFirstThing: anArgument. self doSecondThing: anotherArgument. self doThird: more]",
    );
    let out = formatted(&src);
    assert!(out.contains("someCondition ifTrue: [\n"), "{out}");
    assert_round_trips(&src);
}

#[test]
fn a_send_that_fits_stays_on_one_line() {
    let src = in_method("cond ifTrue: [self foo]");
    assert_eq!(
        formatted(&src),
        "Object subclass: Foo\n\n  m => cond ifTrue: [self foo]\n"
    );
}

/// The two-line form is judged at the column the keyword would move to: the
/// same send goes under its receiver at a shallow depth and hugs at a deep one.
#[test]
fn the_two_line_form_is_judged_at_its_real_column() {
    let body = format!("self doSomethingWith: {}", "x".repeat(60));
    let send = format!("someCondition isTrueOrSomethingLongEnough ifTrue: [{body}]");
    // `ifTrue: [<body>]` is 91 columns: under the receiver at indent 6 it is 97 and fits.
    let shallow = in_method(&send);
    let out = formatted(&shallow);
    assert!(
        out.contains("\n      ifTrue: [self doSomethingWith: "),
        "{out}"
    );
    // Four blocks in, the keyword line would start at column 14 and run to 105: too wide.
    let deep = format!(
        "Object subclass: Foo\n\n  m =>\n    a do: [:x |\n      b do: [:y |\n        c do: [:z |\n          d do: [:w |\n            {send}\n          ]\n        ]\n      ]\n    ]\n"
    );
    assert_round_trips(&deep);
    let out = formatted(&deep);
    assert!(
        out.contains("ifTrue: [\n"),
        "hugs where the two-line form is too wide: {out}"
    );
}
