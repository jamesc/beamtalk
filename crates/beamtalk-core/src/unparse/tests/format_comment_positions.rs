// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The pinned list of comment positions `fmt` supports (BT-5788).
//!
//! One test per position. A *kept* comment survives `format_source` and the
//! output is stable under a second pass. A *refused* comment makes
//! `format_source` return [`FormatError::CommentsChanged`] naming the
//! comment's line, so `fmt` leaves the file unchanged instead of losing it.
//!
//! This list is mirrored in `docs/beamtalk-tooling.md` § "Comment
//! positions". A position moving from refused to kept (the printer learning
//! to place it) flips its test here; update the docs table with it.

use super::common::*;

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
            assert!(
                matches!(
                    &err,
                    FormatError::CommentsChanged { missing, line: Some(l), .. }
                        if l == line && missing.first().map(String::as_str) == Some("// c")
                ),
                "unexpected refusal for {source:?}: {err:?}"
            );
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

// --- Kept: the twelve `GapSlot` positions inside expressions ---

positions! {
    gap_before_keyword: Kept, "x foo: 1 // c\n  bar: 2\n";
    gap_before_cascade_message: Kept, "x foo; // c\n  bar\n";
    gap_around_binary_operator: Kept, "x := 1 + // c\n  2\n";
    gap_after_open_paren: Kept, "x := ( // c\n  1)\n";
    gap_before_close_paren: Kept, "x := (1 // c\n  )\n";
    gap_before_block_param: Kept, "b := [ // c\n  :a | a]\n";
    gap_before_block_bar: Kept, "b := [:a // c\n  | a]\n";
    gap_before_block_close: Kept, "b := [1 // c\n  ]\n";
    gap_before_value: Kept, "x := // c\n  1\n";
    gap_after_keyword: Kept, "x foo: // c\n  1\n";
    gap_before_match: Kept, "x // c\n  match: [1 -> 2]\n";
    gap_after_match_arm: Kept, "x match: [1 -> 2; // c\n  _ -> 3]\n";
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

// --- Refused: headers, type annotations, interpolations and patterns ---

positions! {
    inside_a_class_header: Refused(1), "Object subclass: // c\n  Foo\n  bar => 1\n";
    after_a_class_header_superclass: Refused(1), "Object // c\n  subclass: Foo\n  bar => 1\n";
    between_method_selector_parts: Refused(2), "Object subclass: Foo\n  at: i // c\n    put: v => 1\n";
    before_a_method_arrow: Refused(2), "Object subclass: Foo\n  bar // c\n    => 1\n";
    inside_a_state_declaration: Refused(2), "Object subclass: Foo\n  state: x // c\n    = 0\n";
    inside_a_state_type_annotation: Refused(2), "Object subclass: Foo\n  state: x :: // c\n    Integer = 0\n";
    inside_a_parameter_type_annotation: Refused(2), "Object subclass: Foo\n  at: i :: // c\n    Integer => 1\n";
    inside_a_return_type_annotation: Refused(2), "Object subclass: Foo\n  bar -> // c\n    Integer => 1\n";
    inside_an_interpolation: Refused(1), "s := \"a{x // c\n}b\"\n";
    inside_a_map_pattern: Refused(1), "x match: [#{#a => // c\n  v} -> v]\n";
    inside_a_destructuring_pattern: Refused(1), "{a, // c\n  b} := t\n";
}

// --- The refusal names the line of the first lost comment ---

#[test]
fn refusal_names_the_line_of_the_earliest_lost_comment() {
    let source = "x := 1\n\nObject subclass: Foo\n  at: i // z\n    put: v => 1\n  bar -> // a\n    Integer => 1\n";
    let err = format_source(source).expect_err("both comments are in refused positions");
    let FormatError::CommentsChanged { missing, line, .. } = &err else {
        panic!("unexpected refusal: {err:?}");
    };
    assert_eq!(missing, &["// z", "// a"], "missing is in source order");
    assert_eq!(*line, Some(4));
    assert!(
        err.to_string().contains("// z on line 4 and 1 more"),
        "{err}"
    );
}

#[test]
fn a_string_holding_the_comment_text_does_not_move_the_line() {
    let source = "s := \"// c\"\nObject subclass: Foo\n  bar // c\n    => 1\n";
    check(source, &Refused(3));
}
