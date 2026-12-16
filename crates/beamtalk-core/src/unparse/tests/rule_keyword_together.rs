// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 3: a one-keyword send breaks before its keyword only when
//! that makes the line fit; a `++` argument breaks before its own `++`; a
//! collection literal argument hugs the keyword like a block.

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
fn a_send_whose_argument_cannot_fit_anywhere_keeps_its_keyword_in_place() {
    let long = "x".repeat(110);
    let src = in_method(&format!("self error: \"{long}\""));
    let out = formatted(&src);
    assert!(
        out.contains(&format!("\n    self error: \"{long}\"\n")),
        "{out}"
    );
    assert_round_trips(&src);
}

#[test]
fn a_send_that_fits_when_the_keyword_moves_still_breaks_before_it() {
    let receiver = "someReceiverExpression".repeat(2);
    let src = in_method(&format!(
        "{receiver} withKey: \"a key of about sixty characters, so it fits on a line of its own\""
    ));
    let out = formatted(&src);
    assert!(
        out.contains(&format!(
            "\n    {receiver}\n      withKey: \"a key of about sixty characters, so it fits on a line of its own\"\n"
        )),
        "{out}"
    );
    assert_round_trips(&src);
}

#[test]
fn a_concat_argument_keeps_its_head_and_breaks_before_its_plus_plus() {
    let src = in_method(
        "self error: \"JsonMapping: \" ++ aClass name asString ++ \" inherits class jsonMapping from \" ++ definer name asString ++ \" but adds fields \" ++ extra printString",
    );
    assert_eq!(
        formatted(&src),
        "Object subclass: Foo

  m =>
    self error: \"JsonMapping: \" ++ aClass name asString ++ \" inherits class jsonMapping from \"
      ++ definer name asString ++ \" but adds fields \" ++ extra printString
"
    );
    assert_round_trips(&src);
}

#[test]
fn a_collection_literal_argument_hugs_the_keyword() {
    let src = in_method(
        "acc add: #{#class => aClass, #selector => methodSel, #line => line, #announcementClass => cls, #more => stuff}",
    );
    let out = formatted(&src);
    assert!(out.contains("\n    acc add: #{\n"), "{out}");
    assert!(out.ends_with("\n    }\n"), "{out}");
    assert_round_trips(&src);
    // A literal that fits is unchanged.
    let short = in_method("acc add: #{#a => 1}");
    assert_eq!(
        formatted(&short),
        "Object subclass: Foo\n\n  m => acc add: #{#a => 1}\n"
    );
}

/// Breaking before the keyword is judged at the column the keyword would move
/// to, so one send breaks at a shallow depth and stays together at a deep one.
#[test]
fn breaking_helps_only_where_the_keyword_line_would_fit() {
    let key = "k".repeat(84);
    let send = format!("someReceiverObject at: \"{key}\"");
    // `at: "<key>"` is 90 columns. Under the receiver at indent 6 it is 96:
    // it fits there, and the send does not fit on one line.
    let shallow = format!("Object subclass: Foo\n\n  m =>\n    {send}\n");
    let out = formatted(&shallow);
    assert!(out.contains("someReceiverObject\n      at: \""), "{out}");
    // Three blocks in, the keyword line would start at column 12 and be 102
    // wide, so breaking does not help and the send stays together.
    let deep = format!(
        "Object subclass: Foo\n\n  m =>\n    xs do: [:a |\n      ys do: [:b |\n        zs do: [:c |\n          {send}\n        ]\n      ]\n    ]\n"
    );
    let out = formatted(&deep);
    assert!(
        out.contains(&format!("\n          someReceiverObject at: \"{key}\"\n")),
        "{out}"
    );
    assert_round_trips(&deep);
}
