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

/// The arm's head is measured at the column it stands in, not at a fixed
/// guess: the same arm keeps its pattern whole at one depth and breaks it at
/// a deeper one.
#[test]
fn the_head_is_measured_at_the_arms_real_column() {
    // `{#ok, <pad>} ->` is 90 columns flat.
    let pad = "p".repeat(90 - "{#ok, } ->".len());
    let arm =
        format!("{{#ok, {pad}}} -> self handle: {pad} with: more and: evenMore andAlso: stillMore");
    let shallow = format!(
        "Object subclass: Foo\n\n  m: x =>\n    x match: [\n      {arm};\n      _ -> nil\n    ]\n"
    );
    let out = formatted(&shallow);
    assert!(
        out.contains(&format!("\n      {{#ok, {pad}}} ->\n        self")),
        "{out}"
    );

    let deep = format!(
        "Object subclass: Foo\n\n  m: x =>\n    xs do: [:a |\n      ys do: [:b |\n        x match: [\n          {arm};\n          _ -> nil\n        ]\n      ]\n    ]\n"
    );
    let out = formatted(&deep);
    assert!(
        out.contains("{\n"),
        "pattern breaks where it cannot fit: {out}"
    );
    assert_eq!(formatted(&out), out, "second pass changed it");
}
