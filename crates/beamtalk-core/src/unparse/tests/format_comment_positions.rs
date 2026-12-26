// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The pinned list of comment positions `fmt` supports (BT-5788).
//!
//! One test per position. A *kept* comment survives `format_source` and the
//! output is stable under a second pass. A *refused* comment makes
//! `format_source` return an error naming the comment's line, so `fmt` leaves
//! the file unchanged instead of losing it:
//! [`FormatError::CommentInsideExpression`] inside a statement or field
//! default, [`FormatError::CommentsChanged`] elsewhere.
//! `docs/beamtalk-tooling.md` describes these positions for users; a
//! position moving from refused to kept flips its test here.
//!
//! Every [`GapSlot`] has a fixture in [`gap_slot_fixture`], whose match is
//! exhaustive, and each fixture is checked to record that slot, so a new
//! slot cannot be added without a kept-comment test for it.

use super::common::*;
use crate::ast::GapSlot;

/// What `fmt` does with the comment in a fixture.
enum Expect {
    /// The comment survives formatting.
    Kept,
    /// Formatting is refused; the refusal names this 1-based line.
    Refused(usize),
}

#[track_caller]
fn check(source: &str, expect: &Expect) {
    let result = format_source(source);
    match expect {
        Expect::Kept => {
            let formatted =
                result.unwrap_or_else(|e| panic!("fmt refused {source:?}, expected kept: {e}"));
            assert!(
                formatted.contains("// c"),
                "comment lost from {source:?}: {formatted:?}"
            );
            assert_eq!(
                format_source(&formatted).as_deref(),
                Ok(formatted.as_str()),
                "fmt is not idempotent on {source:?}"
            );
        }
        Expect::Refused(line) => {
            let err = result.expect_err("expected fmt to refuse");
            let (comment, lines) = match &err {
                FormatError::CommentsChanged { missing, lines, .. } => {
                    (missing.first().map(String::as_str), lines)
                }
                FormatError::CommentInsideExpression { comment, lines } => {
                    (Some(comment.as_str()), lines)
                }
                _ => panic!("unexpected refusal for {source:?}: {err:?}"),
            };
            assert_eq!((comment, lines.as_slice()), (Some("// c"), &[*line][..]));
            let message = err.to_string();
            assert!(
                message.contains(&format!("// c on line {line}")),
                "refusal does not name line {line}: {message}"
            );
        }
    }
}

macro_rules! positions {
    ($($name:ident: $expect:expr, $source:expr;)*) => {
        $(
            #[test]
            fn $name() {
                check($source, &$expect);
            }
        )*
    };
}

use Expect::{Kept, Refused};

// --- Kept: statements and declarations ---

positions! {
    before_a_statement: Kept, "// c\nx := 1\n";
    after_a_statement: Kept, "x := 1 // c\n";
    end_of_file: Kept, "x := 1\n// c\n";
    before_a_class: Kept, "// c\nObject subclass: Foo\n  bar => 1\n";
    before_a_method: Kept, "Object subclass: Foo\n  // c\n  bar => 1\n";
    before_a_class_method: Kept, "Object subclass: Foo\n  // c\n  class bar => 1\n";
    between_methods: Kept, "Object subclass: Foo\n  bar => 1\n\n  // c\n  baz => 2\n";
    end_of_a_class: Kept, "Object subclass: Foo\n  bar => 1\n  // c\n";
    after_a_method_body: Kept, "Object subclass: Foo\n  bar => 1 // c\n";
    first_line_of_a_method_body: Kept, "Object subclass: Foo\n  bar =>\n    // c\n    1\n";
    after_a_state_declaration: Kept, "Object subclass: Foo\n  state: x = 0 // c\n  bar => 1\n";
    first_line_of_a_block_body: Kept, "b := [\n  // c\n  1]\n";
}

// --- Kept: the gaps inside expressions (`GapSlot`) ---

/// A source whose only comment sits in `slot`'s gap.
fn gap_slot_fixture(slot: GapSlot) -> &'static str {
    match slot {
        GapSlot::BeforeKeyword => "x foo: 1 // c\n  bar: 2\n",
        GapSlot::BeforeCascadeMessage => "x foo; // c\n  bar\n",
        GapSlot::AroundBinaryOperator => "x := 1 + // c\n  2\n",
        GapSlot::AfterOpenParen => "x := ( // c\n  1)\n",
        GapSlot::BeforeCloseParen => "x := (1 // c\n  )\n",
        GapSlot::BeforeBlockParam => "b := [ // c\n  :a | a]\n",
        GapSlot::BeforeBlockBar => "b := [:a // c\n  | a]\n",
        GapSlot::BeforeBlockClose => "b := [1\n  // c\n  ]\n",
        GapSlot::BeforeValue => "x := // c\n  1\n",
        GapSlot::AfterKeyword => "x foo: // c\n  1\n",
        GapSlot::BeforeMatch => "x // c\n  match: [1 -> 2]\n",
        GapSlot::AfterMatchOpen => "x match: [ // c\n  _ -> 3]\n",
        GapSlot::BeforeMatchGuard => "x match: [n // c\n  when: [n > 0] -> 2]\n",
        GapSlot::BeforeMatchArrow => "x match: [n when: [n > 0] // c\n  -> 2]\n",
        GapSlot::AfterMatchArrow => "x match: [1 ->\n  // c\n  2]\n",
        GapSlot::AfterMatchArm => "x match: [1 -> 2; // c\n  _ -> 3]\n",
        GapSlot::AfterBlockOpen => "b := [:a | // c\n  a]\n",
    }
}

#[track_caller]
fn check_gap_slot(slot: GapSlot) {
    let source = gap_slot_fixture(slot);
    let module = parse_source(source);
    assert!(
        format!("{module:?}").contains(&format!("{slot:?}: GapComments")),
        "fixture {source:?} does not record a {slot:?} gap"
    );
    check(source, &Kept);
}

macro_rules! gap_slots {
    ($($name:ident: $slot:ident;)*) => {
        $(
            #[test]
            fn $name() {
                check_gap_slot(GapSlot::$slot);
            }
        )*
    };
}

gap_slots! {
    gap_before_keyword: BeforeKeyword;
    gap_before_cascade_message: BeforeCascadeMessage;
    gap_around_binary_operator: AroundBinaryOperator;
    gap_after_open_paren: AfterOpenParen;
    gap_before_close_paren: BeforeCloseParen;
    gap_before_block_param: BeforeBlockParam;
    gap_before_block_bar: BeforeBlockBar;
    gap_before_block_close: BeforeBlockClose;
    gap_before_value: BeforeValue;
    gap_after_keyword: AfterKeyword;
    gap_before_match: BeforeMatch;
    gap_after_match_open: AfterMatchOpen;
    gap_before_match_guard: BeforeMatchGuard;
    gap_before_match_arrow: BeforeMatchArrow;
    gap_after_match_arrow: AfterMatchArrow;
    gap_after_match_arm: AfterMatchArm;
    gap_after_block_open: AfterBlockOpen;
}

// --- Kept: inside and between match arms (BT-6739) ---

/// Each comment keeps its place in the arm, the output is a fixed point, and a
/// method body around it parses to the same program.
#[test]
fn comments_in_a_match_arm_stay_where_they_were_written() {
    let arm =
        |arm: &str| format!("Object subclass: A\n\n  f: x =>\n    x match: [\n{arm}\n    ]\n");
    for written in [
        // Between `->` and the body, on either line, also before a nested match.
        "      1 ->\n        // c\n        2;\n      _ -> 3  // trailing",
        "      1 ->  // c\n        2;\n      _ -> 3",
        "      1 ->\n        // c\n        x match: [_ -> 1];\n      _ -> 3",
        "      n when: [n > 0] ->\n        // c\n        n + 1;\n      _ -> 3",
        "      1 ->\n        // c\n        ^2;\n      _ -> 3",
        // Before the guard and before the arrow.
        "      n\n        // c\n        when: [n > 0] -> 2;\n      _ -> 3",
        "      n when: [n > 0]\n        // c\n        -> 2;\n      _ -> 3",
        // Between two arms.
        "      1 -> 2;\n      // c\n      _ -> 3",
        // First thing after the last arm's `->`, also after a blank line.
        "      1 -> 1;\n      _ ->\n        // c\n        2",
        "      1 -> 1;\n      _ ->\n\n        // c\n        2",
    ] {
        let source = arm(written);
        assert_eq!(format_source(&source).as_deref(), Ok(source.as_str()));
    }
}

// --- Refused: inside a match guard ---

positions! {
    before_a_match_guards_bracket: Refused(2), "x match: [n when:\n  // c\n  [n > 0] -> 2; _ -> 3]\n";
    after_a_match_guards_bracket: Refused(1), "x match: [n when: [ // c\n  n > 0] -> 2; _ -> 3]\n";
    before_a_match_guards_closing_bracket: Refused(1), "x match: [n when: [n > 0 // c\n  ] -> 2; _ -> 3]\n";
}

// --- Kept: collection literals and unary chains ---

positions! {
    before_a_map_pair: Kept, "m := #{\n  // c\n  #a => 1\n}\n";
    after_a_map_pair: Kept, "m := #{#a => 1, // c\n  #b => 2}\n";
    after_a_map_arrow: Kept, "m := #{#a => // c\n  1}\n";
    after_a_list_element: Kept, "l := #(1, // c\n  2)\n";
    after_an_array_element: Kept, "a := #[1, // c\n  2]\n";
    between_unary_messages: Kept, "x foo // c\n  bar\n";
}

// --- Kept: positions the formatter lost before BT-6302 ---

positions! {
    after_a_method_arrow: Kept, "Object subclass: A\n  foo =>  // c\n    1\n";
    after_a_method_arrow_multi_statement: Kept, "Object subclass: A\n  foo =>  // c\n    x := 1\n    x + 1\n";
    after_an_interpolated_string_statement: Kept, "Object subclass: A\n  foo =>\n    x := \"bad {uri}\"  // c\n    x\n";
    after_a_cast: Kept, "Object subclass: A\n  foo =>\n    w bar!  // c\n    1\n";
    after_a_cast_at_module_level: Kept, "w bar!  // c\nx := 1\n";
    after_a_cast_in_a_block: Kept, "b := [\n  w bar!  // c\n  1]\n";
    before_a_uses_clause: Kept, "Object subclass: A\n  // c\n  uses: Foo\n  foo => 1\n";
    after_a_uses_clause: Kept, "Object subclass: A\n  uses: Foo  // c\n  foo => 1\n";
    after_a_tuple_pattern_element: Kept, "Object subclass: A\n  foo =>\n    {a,  // c\n    b} := c\n    a\n";
    after_a_map_pattern_pair: Kept, "Object subclass: A\n  foo =>\n    #{\"a\" => a,  // c\n    \"b\" => b} := c\n    a\n";
    before_a_map_pattern_pair: Kept, "Object subclass: A\n  foo =>\n    #{\n      // c\n      \"a\" => a} := c\n    a\n";
}

/// Each BT-6302 position keeps its comment *where it was written*, not only
/// somewhere in the output: the exact text, which a second pass leaves alone.
#[test]
fn bt_6302_comments_stay_where_they_were_written() {
    let cases: &[(&str, &str)] = &[
        (
            "Object subclass: A\n  foo =>  // c\n    1\n",
            "Object subclass: A\n\n  foo =>  // c\n    1\n",
        ),
        (
            "Object subclass: A\n  foo =>  // c\n    x := 1\n    x + 1\n",
            "Object subclass: A\n\n  foo =>  // c\n    x := 1\n    x + 1\n",
        ),
        (
            "Object subclass: A\n  foo =>\n    x := \"bad {uri}\"  // c\n    x\n",
            "Object subclass: A\n\n  foo =>\n    x := \"bad {uri}\"  // c\n    x\n",
        ),
        (
            "Object subclass: A\n  foo =>\n    x match: [ // c\n      _ -> 3\n    ]\n",
            "Object subclass: A\n\n  foo =>\n    x match: [  // c\n      _ -> 3\n    ]\n",
        ),
        (
            "Object subclass: A\n  foo =>\n    w bar!  // c\n    1\n",
            "Object subclass: A\n\n  foo =>\n    w bar!  // c\n    1\n",
        ),
        (
            "Object subclass: A\n  // c\n  uses: Foo\n  foo => 1\n",
            "Object subclass: A\n  // c\n  uses: Foo\n\n  foo => 1\n",
        ),
        (
            "Object subclass: A\n  uses: Foo  // c\n  foo => 1\n",
            "Object subclass: A\n  uses: Foo  // c\n\n  foo => 1\n",
        ),
        (
            "Object subclass: A\n  foo =>\n    #{\"a\" => a,  // c\n    \"b\" => b} := c\n    a\n",
            "Object subclass: A\n\n  foo =>\n    #{\n      \"a\" => a,  // c\n      \"b\" => b\n    } := c\n    a\n",
        ),
        (
            "Object subclass: A\n  foo =>\n    {a,  // c\n    b} := c\n    a\n",
            "Object subclass: A\n\n  foo =>\n    {\n      a,  // c\n      b\n    } := c\n    a\n",
        ),
    ];
    for (source, expected) in cases {
        let formatted = format_source(source).unwrap_or_else(|e| panic!("{source:?}: {e}"));
        assert_eq!(&formatted, expected, "for {source:?}");
        assert_eq!(
            format_source(&formatted).as_deref(),
            Ok(formatted.as_str()),
            "not idempotent for {source:?}"
        );
    }
}

/// A blank line before a `|>` stage is kept (BT-6302), not dropped.
#[test]
fn a_blank_line_before_a_pipeline_stage_is_kept() {
    let source = "Object subclass: A\n  foo =>\n    b\n\n      |> size\n";
    let formatted = format_source(source).expect("a blank line before `|>` formats");
    assert!(
        formatted.contains("b\n\n      |> size"),
        "the blank line before `|>` was lost: {formatted:?}"
    );
    assert_eq!(
        format_source(&formatted).as_deref(),
        Ok(formatted.as_str()),
        "fmt is not idempotent"
    );
}

// --- Kept: method headers (BT-7059) ---

positions! {
    between_method_selector_parts: Kept, "Object subclass: Foo\n  at: i // c\n    put: v => 1\n";
    before_a_method_arrow: Kept, "Object subclass: Foo\n  bar // c\n    => 1\n";
    inside_a_parameter_type_annotation: Kept, "Object subclass: Foo\n  at: i :: // c\n    Integer => 1\n";
    inside_a_return_type_annotation: Kept, "Object subclass: Foo\n  bar -> // c\n    Integer => 1\n";
}

/// A header comment moves to the end of the keyword part it is written in.
#[test]
fn a_header_comment_follows_its_keyword_part() {
    let source = "Object subclass: Foo\n\n  at: i :: // c\n    Integer\n      put: v => 1\n";
    assert_eq!(
        format_source(source).as_deref(),
        Ok("Object subclass: Foo\n\n  at: i :: Integer  // c\n      put: v =>\n    1\n")
    );
}

// --- Refused: headers, type annotations, interpolations and patterns ---

positions! {
    inside_a_class_header: Refused(1), "Object subclass: // c\n  Foo\n  bar => 1\n";
    after_a_class_header_superclass: Refused(1), "Object // c\n  subclass: Foo\n  bar => 1\n";
    inside_a_state_declaration: Refused(2), "Object subclass: Foo\n  state: x // c\n    = 0\n";
    inside_a_state_type_annotation: Refused(2), "Object subclass: Foo\n  state: x :: // c\n    Integer = 0\n";
    inside_an_interpolation: Refused(1), "s := \"a{x // c\n}b\"\n";
    inside_a_map_pattern: Refused(1), "x match: [#{#a => // c\n  v} -> v]\n";
}

// --- The refusal names the line ---

#[test]
fn refusal_names_the_line_of_the_earliest_lost_comment() {
    let source = "x := 1\n\nObject subclass: Foo\n  state: x // z\n    = 0\n  state: y :: // a\n    Integer = 0\n";
    let err = format_source(source).expect_err("both comments are in refused positions");
    let FormatError::CommentsChanged { missing, lines, .. } = &err else {
        panic!("unexpected refusal: {err:?}");
    };
    assert_eq!(missing, &["// z", "// a"], "missing is in source order");
    assert_eq!(lines, &[4]);
    assert!(
        err.to_string().contains("// z on line 4 and 1 more"),
        "{err}"
    );
}

#[test]
fn a_string_holding_the_comment_text_does_not_move_the_line() {
    let source = "s := \"// c\"\nObject subclass: Foo\n  state: x // c\n    = 0\n";
    check(source, &Refused(3));
}

/// When a lost comment's text is also written where it is kept, the output
/// cannot say which copy was lost, so every candidate line is named.
#[test]
fn a_repeated_comment_names_every_candidate_line() {
    let source = "Object // c\n  subclass: Foo\n  bar => 1 // c\n";
    let err = format_source(source).expect_err("the header comment is refused");
    let FormatError::CommentsChanged { lines, .. } = &err else {
        panic!("unexpected refusal: {err:?}");
    };
    assert_eq!(lines, &[1, 3]);
    assert!(
        err.to_string().contains("// c on one of lines 1 or 3"),
        "{err}"
    );
}
