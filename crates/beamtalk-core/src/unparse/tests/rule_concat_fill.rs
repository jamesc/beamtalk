// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 1: a `++` chain that does not fit fills like prose.
//!
//! Operands are packed onto a line and a break goes before a `++` only when
//! that operand would overflow the line; continuation lines are indented 2.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

fn in_method(body: &str) -> String {
    format!("Object subclass: Foo\n\n  m =>\n    {body}\n")
}

#[test]
fn a_chain_that_fits_stays_on_one_line() {
    let src = in_method("\"a\" ++ b ++ \"c\"");
    assert_eq!(
        formatted(&src),
        "Object subclass: Foo\n\n  m => \"a\" ++ b ++ \"c\"\n"
    );
}

#[test]
fn a_long_chain_packs_operands_and_breaks_only_on_overflow() {
    let src = in_method(
        "\"SupervisionSpec(\" ++ cls ++ idPart ++ namePart ++ \", restart: \" ++ self restart displayString ++ \")\"",
    );
    assert_eq!(
        formatted(&src),
        "Object subclass: Foo

  m =>
    \"SupervisionSpec(\"
      ++ cls ++ idPart ++ namePart ++ \", restart: \" ++ self restart displayString ++ \")\"
"
    );
}

#[test]
fn every_line_of_a_filled_chain_fits_the_limit() {
    let operands: Vec<String> = (0..30).map(|i| format!("part{i}")).collect();
    let src = in_method(&operands.join(" ++ "));
    let out = formatted(&src);
    assert!(out.lines().count() > 3, "{out}");
    for line in out.lines() {
        assert!(line.chars().count() <= 100, "over the limit: {line}\n{out}");
    }
    // Continuation lines start with `++` and sit 2 deeper than the first.
    for line in out.lines().skip(4) {
        assert!(line.starts_with("      ++ "), "{line}");
    }
}

#[test]
fn a_filled_chain_is_stable_and_parses_to_the_same_program() {
    let operands: Vec<String> = (0..30).map(|i| format!("part{i}")).collect();
    let src = in_method(&operands.join(" ++ "));
    let once = formatted(&src);
    assert_eq!(formatted(&once), once, "second pass changed it");
    assert_eq!(
        ast_fingerprint(&parse_source(&src)),
        ast_fingerprint(&parse_source(&once)),
    );
}
