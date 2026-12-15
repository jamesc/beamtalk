// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, single-arm `match:`, bit-syntax patterns and type aliases
//! (BT-6309).

use super::common::*;

fn next(source: &str) -> String {
    format_source_with_layout(source, Layout::Next).expect("source formats")
}

fn current(source: &str) -> String {
    format_source_with_layout(source, Layout::Current).expect("source formats")
}

fn method(body: &str) -> String {
    format!("Object subclass: Foo\n\n  run: x =>\n{body}\n")
}

fn assert_stable(src: &str) {
    let pass1 = next(src);
    assert_eq!(next(&pass1), pass1, "not idempotent:\n{src}\n{pass1}");
}

/// `    x match: [#a -> "<padding>"]`, exactly `len` columns.
fn single_arm_of_len(len: usize) -> String {
    let fixed = "    x match: [#a -> \"\"]".len();
    format!("    x match: [#a -> \"{}\"]", "p".repeat(len - fixed))
}

#[test]
fn a_single_arm_that_fits_stays_inline_and_one_column_more_breaks_it() {
    let fits = method(&single_arm_of_len(100));
    assert_eq!(next(&fits), fits);

    let wide = single_arm_of_len(101);
    let pad = "p".repeat(101 - "    x match: [#a -> \"\"]".len());
    assert_eq!(
        next(&method(&wide)),
        format!(
            "Object subclass: Foo

  run: x =>
    x match: [
      #a -> \"{pad}\"
    ]
"
        )
    );
    // `current` leaves the line past the limit.
    assert_eq!(current(&method(&wide)), method(&wide));
}

#[test]
fn a_single_arm_decides_by_its_real_column_at_several_depths() {
    // 89 columns on its own: fits at indent 4, 6 and 10 (99), not at 12 (101).
    let long = format!("x match: [#a -> \"{}\"]", "p".repeat(70));
    assert_eq!(long.len(), 89);
    let nested = |depth: usize| {
        let mut body = long.clone();
        for _ in 0..depth {
            body = format!("[:a | {body}]");
        }
        next(&method(&format!("    {body}")))
    };
    assert!(nested(0).contains(&long), "{}", nested(0));
    assert!(nested(1).contains(&long), "{}", nested(1));
    assert!(nested(3).contains(&long), "{}", nested(3));
    let deep = nested(4);
    assert!(!deep.contains(&long), "{deep}");
    assert!(deep.contains("x match: [\n"), "{deep}");
    assert!(deep.lines().all(|l| l.len() <= 100), "{deep}");
}

#[test]
fn a_single_arm_with_a_multi_line_body_breaks_like_several_arms() {
    let src = method(
        "    x match: [\n      #a -> xs do: [:e |\n        e foo\n        e bar\n      ]\n    ]",
    );
    let out = next(&src);
    assert!(
        out.contains("    x match: [\n      #a -> xs do: [:e |"),
        "{out}"
    );
    assert!(out.trim_end().ends_with("\n    ]"), "{out}");
    assert!(!out.contains("]]"), "{out}");
    assert_stable(&src);
}

#[test]
fn several_arms_are_unchanged() {
    let src = method("    x match: [\n      #a -> 1;\n      #b -> 2\n    ]");
    assert_eq!(next(&src), current(&src));
}

#[test]
fn a_short_single_arm_is_unchanged() {
    for body in [
        "    x match: [#a -> 1]",
        "    x matchExhaustive: [#a -> 1]",
        "    x match: [{#ok, v} -> v]",
    ] {
        assert_eq!(next(&method(body)), current(&method(body)), "{body}");
    }
}

#[test]
fn bit_syntax_wraps_at_its_commas() {
    let fits =
        method("    x match: [<<header:8, length:16/big, payload:length/binary>> -> payload]");
    assert!(
        next(&fits).contains(
            "run: x => x match: [<<header:8, length:16/big, payload:length/binary>> -> payload]"
        ),
        "{}",
        next(&fits)
    );

    // The arm breaks off `match: [` first; the pattern fits on its own line.
    let src = method(
        "    x match: [<<header:8, length:16/big, payload:length/binary, checksum:32/unsigned, trailer:8>> -> payload]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    x match: [
      <<header:8, length:16/big, payload:length/binary, checksum:32/unsigned, trailer:8>> -> payload
    ]
"
    );
    // Too wide for its own line: the pattern wraps at its commas.
    let wider = method(
        "    x match: [<<header:8, length:16/big, payload:length/binary, checksummmmmmmmmmm:32/unsigned, trailerrrrrrrrrrr:8, morrrrrrrrrrrrre:16>> -> payload]",
    );
    let out = next(&wider);
    assert!(out.contains("      <<\n        header:8,\n"), "{out}");
    assert!(out.contains("\n      >> -> payload\n"), "{out}");
    assert_stable(&wider);
}

/// `type T = A | A | ...` with `members` members of `#aaaaaaaaaa` (11 columns)
/// and a last member padded so the line is exactly `len` columns.
fn union_alias_of_len(len: usize) -> String {
    let head = "type Tee = ";
    let mut members: Vec<String> = Vec::new();
    let mut used = head.len();
    while len - used > 14 + 11 {
        used += if members.is_empty() { 11 } else { 14 };
        members.push("#aaaaaaaaaa".to_string());
    }
    let rest = len - used - 3;
    members.push(format!("#{}", "b".repeat(rest - 1)));
    let text = format!("{head}{}\n", members.join(" | "));
    assert_eq!(text.trim_end().len(), len);
    text
}

#[test]
fn a_type_alias_union_wraps_at_its_bars_when_it_does_not_fit() {
    let fits = union_alias_of_len(100);
    assert_eq!(next(&fits), fits);

    let wide = union_alias_of_len(101);
    let out = next(&wide);
    assert_ne!(out, wide);
    assert!(
        out.starts_with("type Tee = #aaaaaaaaaa\n  | #aaaaaaaaaa\n"),
        "{out}"
    );
    assert!(out.lines().all(|l| l.len() <= 100), "{out}");
    assert!(out.lines().skip(1).all(|l| l.starts_with("  | ")), "{out}");
    // `current` never wraps an alias.
    assert_eq!(current(&wide), wide);
    assert_stable(&wide);
}

#[test]
fn a_type_alias_generic_wraps_its_arguments() {
    let fits = "type Hnd = Block(Integer, String, Boolean)\n";
    assert_eq!(next(fits), fits);
    let src = "type Handler = Block(Integer, String, Dictionary(String, Integer), Result(Integer, String), Boolean, Another, Yetanother)\n";
    assert_eq!(
        next(src),
        "type Handler = Block(
  Integer,
  String,
  Dictionary(String, Integer),
  Result(Integer, String),
  Boolean,
  Another,
  Yetanother
)
"
    );
}

#[test]
fn a_type_alias_difference_and_intersection_wrap_at_the_operator() {
    for op in ["\\", "&"] {
        let long = "VeryLongTypeNameNumberOne".repeat(2);
        let src = format!("type Tee = {long} {op} {long}Two\n");
        let out = next(&src);
        assert_eq!(
            out,
            format!("type Tee = {long}\n  {op} {long}Two\n"),
            "{op}"
        );
        let short = format!("type Tee = A {op} B\n");
        assert_eq!(next(&short), short);
        assert_stable(&src);
    }
}

#[test]
fn annotations_outside_a_type_alias_stay_on_one_line() {
    let union = "#aaaaaaaaaa | #bbbbbbbbbb | #cccccccccc | #dddddddddd | #eeeeeeeeee | #ffffffffff | #gggggggggg | #hhhhhhhhhh";
    let src = format!("Object subclass: Foo\n\n  run: x :: {union} =>\n    x\n");
    assert!(
        next(&src).contains(&format!("run: x :: {union} =>")),
        "{}",
        next(&src)
    );
}

#[test]
fn next_match_and_types_are_stable_and_keep_the_program() {
    for src in [
        method(&single_arm_of_len(101)),
        method("    x match: [\n      #a -> 1\n    ]"),
        union_alias_of_len(130),
        "type Tee = Result(#aaaaaaaaaaaaaaaaaaaa | #bbbbbbbbbbbbbbbbbbbb | #cccccccccccccccccccc, #dddddddddddddddddddd | #eeeeeeeeeeeeeeeeeeee)\n".to_string(),
    ] {
        assert_stable(&src);
    }
}
