// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, step 1 (BT-6305): fits decisions at the real column.

use super::common::*;

fn next(source: &str) -> String {
    format_source(source).expect("source formats")
}

/// `body` as the statement of `run:` in a class, `depth` single-statement
/// blocks deep.
fn nested_in_blocks(body: &str, depth: usize) -> String {
    let mut body = body.to_string();
    for _ in 0..depth {
        body = format!("[:a | {body}]");
    }
    format!("Object subclass: Foo\n\n  run: a and: b =>\n    {body}\n")
}

/// The longest line of `text`, in characters.
fn longest_line(text: &str) -> usize {
    text.lines().map(|l| l.chars().count()).max().unwrap_or(0)
}

/// Layout widths: `next` fits lines into 100 columns.
const WIDTH: usize = 100;

/// 94 columns on its own: fits at indent 4 (98) and indent 6 (100), not at
/// indent 8 (102).
const CHAIN: &str = r#""alpha alpha alpha alpha alpha alpha" ++ a printString ++ "beta beta beta..." ++ b printString"#;
/// 93 columns on its own: 97 at indent 4, 99 at indent 6, 101 at indent 8.
const CASCADE: &str = r#"Transcript show: "aaaaaaaaaaaaaaaaaaa"; show: "bbbbbbbbbbbbbbbbbbb"; show: "cccccccccccccccc""#;

#[test]
fn a_concat_chain_that_fits_where_it_stands_stays_on_one_line() {
    assert_eq!(CHAIN.len(), 94);
    // Fits at indent 4 and, inside one block, at indent 6 (100 columns).
    for depth in 0..=1 {
        let src = nested_in_blocks(CHAIN, depth);
        let out = next(&src);
        assert!(out.contains(CHAIN), "depth {depth}:\n{out}");
        assert!(longest_line(&out) <= WIDTH, "depth {depth}:\n{out}");
    }
    // One column more and the same chain no longer fits at indent 6.
    let wider = format!("{CHAIN} ++ \"!\"");
    let out = next(&nested_in_blocks(&wider, 1));
    assert!(!out.contains(&wider), "{out}");
}

#[test]
fn a_concat_chain_breaks_when_it_does_not_fit_at_its_real_column() {
    // At column 0 the chain is 94 wide, so it fits however it is measured
    // there. `next` measures where the chain stands: 102 columns at depth 2.
    let src = nested_in_blocks(CHAIN, 2);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    [:a |
      [:a |
        \"alpha alpha alpha alpha alpha alpha\"
          ++ a printString
          ++ \"beta beta beta...\"
          ++ b printString
      ]
    ]
"
    );

    let src = nested_in_blocks(CHAIN, 3);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    [:a |
      [:a |
        [:a |
          \"alpha alpha alpha alpha alpha alpha\"
            ++ a printString
            ++ \"beta beta beta...\"
            ++ b printString
        ]
      ]
    ]
"
    );
}

#[test]
fn a_concat_chain_in_a_statement_breaks_by_its_real_column() {
    // `x := ` puts the chain at column 9: 103 wide, over the limit.
    let src = format!("Object subclass: Foo\n\n  run: a and: b =>\n    x := {CHAIN}\n    x\n");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    x := \"alpha alpha alpha alpha alpha alpha\"
      ++ a printString
      ++ \"beta beta beta...\"
      ++ b printString
    x
"
    );
}

#[test]
fn a_cascade_breaks_when_it_does_not_fit_at_its_real_column() {
    // 93 columns: one line at indent 4 and 6, but 101 at indent 8.
    assert_eq!(CASCADE.len(), 93);
    for depth in 0..=1 {
        let src = nested_in_blocks(CASCADE, depth);
        assert!(next(&src).contains(CASCADE), "depth {depth}");
    }

    let src = nested_in_blocks(CASCADE, 2);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    [:a |
      [:a |
        Transcript show: \"aaaaaaaaaaaaaaaaaaa\";
          show: \"bbbbbbbbbbbbbbbbbbb\";
          show: \"cccccccccccccccc\"
      ]
    ]
"
    );
}

#[test]
fn a_cascade_that_breaks_at_column_0_breaks_everywhere() {
    let long = r#"Transcript show: "aaaaaaaaaaaaaaaaaaaaaaaaaaaa"; show: "bbbbbbbbbbbbbbbbbbbbbbbbbbbb"; show: "cccccccccccccccccccccccccccc""#;
    assert!(long.len() > WIDTH);
    for depth in 0..3 {
        let src = nested_in_blocks(long, depth);
        assert!(next(&src).contains(";\n"), "depth {depth}");
    }
}

#[test]
fn a_send_with_a_multi_statement_block_still_breaks_its_keywords() {
    // The "argument is multi-line" test sees a newline the block holds
    // itself.
    let src = "Object subclass: Foo\n\n  run: a =>\n    a at: 1 ifAbsent: [\n      self log.\n      0\n    ]\n";
    assert_eq!(
        next(src),
        "Object subclass: Foo

  run: a =>
    a
      at: 1
      ifAbsent: [
        self log
        0
      ]
"
    );
}

#[test]
fn next_output_is_stable_and_keeps_the_program() {
    // `format_source` re-parses and compares the AST and the
    // comments itself; the second pass must also be a no-op.
    let wide_chain_in_send = format!(
        "Object subclass: Foo\n\n  run: a and: b =>\n    self log: {CHAIN} level: #info\n    self log: a\n"
    );
    let mut sources = vec![wide_chain_in_send];
    for depth in 0..5 {
        sources.push(nested_in_blocks(CHAIN, depth));
        sources.push(nested_in_blocks(CASCADE, depth));
    }
    for src in sources {
        let pass1 = next(&src);
        assert_eq!(next(&pass1), pass1, "not idempotent:\n{src}\n{pass1}");
    }
}

/// BT-6364: an expression inside a string interpolation `{...}` is laid out
/// flat and never broken, even when the line is too long; the string stays
/// on one line.
#[test]
fn an_interpolated_expression_that_would_break_stays_on_one_line() {
    let src = concat!(
        "Object subclass: Foo\n\n",
        "  describe: tokens =>\n",
        "    \"TokenSet(access: {tokens redact: tokens accessToken keepingLast: 4 withMask: \"****\" andMore: tokens refreshToken})\"\n",
    );
    let out = next(src);
    assert_eq!(out, src, "interpolation must not break:\n{out}");
    assert_eq!(next(&out), out, "not idempotent");
}

/// The same holds when the interpolation is an argument of a longer send.
#[test]
fn an_interpolated_send_argument_never_splits_the_string() {
    let src = concat!(
        "Object subclass: Foo\n\n",
        "  describe: tokens =>\n",
        "    self log: \"value: {tokens redact: tokens accessToken keepingLast: 4 withMask: \"****\" andMore: tokens refreshToken}\" level: #info\n",
    );
    let out = next(src);
    for line in out.lines() {
        let quotes = line.matches('"').count();
        assert!(quotes % 2 == 0, "string split across lines:\n{out}");
    }
    assert!(out.contains("{tokens redact: tokens accessToken keepingLast: 4 withMask: \"****\" andMore: tokens refreshToken}"), "{out}");
    assert_eq!(next(&out), out, "not idempotent");
}
