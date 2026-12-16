// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 9: in a run of consecutive sends of one multi-keyword
//! selector, if one breaks they all break.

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

const RUN: &str = "Object subclass: Foo\n\n  m =>\n    report check: \"short\" is: a isOk\n    report check: \"a much longer description that pushes this send well past the line\" is: (a isRemote and: [a node =:= w1])\n    report check: \"also short\" is: b isOk\n";

#[test]
fn when_one_send_in_a_run_breaks_they_all_break() {
    assert_eq!(
        formatted(RUN),
        "Object subclass: Foo

  m =>
    report
      check: \"short\"
      is: a isOk
    report
      check: \"a much longer description that pushes this send well past the line\"
      is: (a isRemote and: [a node =:= w1])
    report
      check: \"also short\"
      is: b isOk
"
    );
    assert_round_trips(RUN);
}

#[test]
fn a_run_that_fits_stays_on_one_line_each() {
    let src = "Object subclass: Foo\n\n  m =>\n    report check: \"a\" is: a isOk\n    report check: \"b\" is: b isOk\n";
    assert_eq!(formatted(src), src);
}

#[test]
fn a_different_selector_ends_the_run() {
    let src = "Object subclass: Foo\n\n  m =>\n    report check: \"a much longer description that pushes this send well past the line\" is: (a isRemote and: [a node =:= w1])\n    other note: \"x\" with: y\n    report check: \"short\" is: a isOk\n";
    let out = formatted(src);
    assert!(out.contains("\n    other note: \"x\" with: y\n"), "{out}");
    assert!(
        out.contains("\n    report check: \"short\" is: a isOk\n"),
        "{out}"
    );
    assert_round_trips(src);
}

#[test]
fn a_lone_send_of_a_selector_is_not_a_run() {
    let src = "Object subclass: Foo\n\n  m =>\n    self foo\n    report check: \"short\" is: a isOk\n    self bar\n";
    assert_eq!(formatted(src), src);
}

/// Whether a member of the run fits is decided at the column the run stands
/// in: the same run stays one line each at a shallow depth and breaks whole at
/// a deep one.
#[test]
fn the_run_is_judged_at_its_real_column() {
    // `report check: "<pad>" is: a isOk` is 94 columns: it fits at indent 4
    // and not at indent 10.
    let pad = "p".repeat(94 - "report check: \"\" is: a isOk".len());
    let run = format!(
        "report check: \"short\" is: a isOk\n{{indent}}report check: \"{pad}\" is: a isOk\n"
    );
    let shallow = format!(
        "Object subclass: Foo\n\n  m =>\n    {}",
        run.replace("{indent}", "    ")
    );
    let out = formatted(&shallow);
    assert!(
        out.contains("\n    report check: \"short\" is: a isOk\n"),
        "{out}"
    );

    let deep = format!(
        "Object subclass: Foo\n\n  m =>\n    xs do: [:a |\n      ys do: [:b |\n        zs do: [:c |\n          {}        ]\n      ]\n    ]\n",
        run.replace("{indent}", "          ")
    );
    let out = formatted(&deep);
    assert!(
        out.contains("\n          report\n            check: \"short\"\n            is: a isOk\n"),
        "the short member breaks with the long one: {out}"
    );
    assert_round_trips(&deep);
}
