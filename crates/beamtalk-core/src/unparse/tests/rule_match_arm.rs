// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 2: a `match:` arm that does not fit breaks its body after the
//! `->`, not its pattern, unless the pattern and its guard cannot fit.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

const LONG_ARM: &str = "Object subclass: Foo\n\n  quote: order =>\n    order match: [\n      {#parcel, speed, grams} when: [grams > 0] -> (self isSpeed: speed) ifTrue: [Result ok: (self priceFor: speed weight: grams)] ifFalse: [Result error: \"unknown speed\"];\n      _ -> Result error: \"not a parcel order\"\n    ]\n";

#[test]
fn a_long_arm_keeps_its_pattern_whole_and_breaks_after_the_arrow() {
    assert_eq!(
        formatted(LONG_ARM),
        "Object subclass: Foo

  quote: order =>
    order match: [
      {#parcel, speed, grams} when: [grams > 0] ->
        (self isSpeed: speed)
          ifTrue: [Result ok: (self priceFor: speed weight: grams)]
          ifFalse: [Result error: \"unknown speed\"];
      _ -> Result error: \"not a parcel order\"
    ]
"
    );
}

#[test]
fn an_arm_that_fits_stays_on_one_line() {
    let src = "Object subclass: Foo\n\n  m: x =>\n    x match: [\n      {#ok, v} -> v;\n      _ -> nil\n    ]\n";
    assert_eq!(formatted(src), src);
}

#[test]
fn a_pattern_that_cannot_fit_with_its_guard_still_breaks() {
    let long = "a".repeat(40);
    let src = format!(
        "Object subclass: Foo\n\n  m: x =>\n    x match: [\n      {{#{long}, {long}, {long}}} when: [{long} > 0] -> 1;\n      _ -> 0\n    ]\n"
    );
    let out = formatted(&src);
    assert!(
        out.contains("{\n"),
        "pattern breaks when it cannot fit: {out}"
    );
    assert_eq!(formatted(&out), out, "second pass changed it");
}

#[test]
fn a_broken_arm_is_stable_and_parses_to_the_same_program() {
    let once = formatted(LONG_ARM);
    assert_eq!(formatted(&once), once, "second pass changed it");
    assert_eq!(
        ast_fingerprint(&parse_source(LONG_ARM)),
        ast_fingerprint(&parse_source(&once)),
    );
}
