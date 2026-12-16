// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 8: `header => body` shares a line only when the joined line
//! is at most 80 columns (four fifths of the line length) or the body is one
//! atomic thing.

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

/// `  m => self a + <padding>`, exactly `len` columns.
fn joined_of_len(len: usize) -> String {
    let head = "  m => self a + ";
    format!(
        "Object subclass: Foo\n\n{head}{}\n",
        "x".repeat(len - head.len())
    )
}

#[test]
fn a_joined_line_of_80_columns_stays_joined() {
    let src = joined_of_len(80);
    assert_eq!(formatted(&src), src);
    assert_round_trips(&src);
}

#[test]
fn a_joined_line_of_81_columns_moves_the_body_under_the_header() {
    let src = joined_of_len(81);
    let out = formatted(&src);
    assert_eq!(
        out,
        format!(
            "Object subclass: Foo\n\n  m =>\n    self a + {}\n",
            "x".repeat(81 - 16)
        )
    );
    assert_round_trips(&src);
}

#[test]
fn an_atomic_body_stays_joined_however_long_the_header() {
    let header = "fetch: aKey from: aSource timeout: aTimeout retries: aCount -> Object";
    for body in ["@primitive fetchFrom", "self delegate", "result"] {
        let src = format!("Object subclass: Foo\n\n  {header} => {body}\n");
        let out = formatted(&src);
        assert!(out.contains(&format!(" => {body}\n")), "{body}: {out}");
        assert_round_trips(&src);
    }
}

#[test]
fn the_limit_follows_the_configured_line_length() {
    let src = joined_of_len(90);
    // 120 columns: the limit is 96, so 90 stays joined.
    let at_120 = format_source_at(&src, LineLength::new(120).unwrap()).expect("formats");
    assert_eq!(at_120, src);
    // 100 columns: the limit is 80, so 90 moves under the header.
    let at_100 = format_source_at(&src, LineLength::new(100).unwrap()).expect("formats");
    assert!(at_100.contains("  m =>\n    self a + "), "{at_100}");
}

/// The body's trailing comment is part of the joined line.
#[test]
fn a_trailing_comment_counts_toward_the_joined_limit() {
    // `  m => self a + <pad>` is 70 columns; the comment adds 42.
    let comment = "// a comment of about forty columns long!";
    let line = joined_of_len(70);
    let with_comment = format!("{}  {comment}\n", line.trim_end());
    assert_eq!(
        with_comment.lines().last().map(str::len),
        Some(70 + 2 + comment.len())
    );
    let out = formatted(&with_comment);
    assert!(
        out.contains("  m =>\n    self a + ") && out.contains(comment),
        "the body goes under its header: {out}"
    );
    assert_round_trips(&with_comment);
    // Without the comment the same body stays joined.
    assert_eq!(formatted(&line), line);
    // A short comment that keeps the line within 80 columns does not move it.
    let short = format!("{}  // ok\n", line.trim_end());
    assert_eq!(formatted(&short), short);
}
