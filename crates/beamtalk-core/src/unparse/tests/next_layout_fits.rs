// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, step 1 (BT-6305): fits decisions at the real column.

use super::common::*;

fn next(source: &str) -> String {
    format_source_with_layout(source, Layout::Next).expect("source formats")
}

fn current(source: &str) -> String {
    format_source_with_layout(source, Layout::Current).expect("source formats")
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

const CHAIN: &str = r#""alpha alpha alpha" ++ a printString ++ "beta beta beta" ++ b printString"#;
const CASCADE: &str =
    r#"Transcript show: "aaaaaaaaaaaa"; show: "bbbbbbbbbbbb"; show: "cccccccccccc""#;

#[test]
fn a_concat_chain_that_fits_where_it_stands_stays_on_one_line() {
    // 74 columns: fits at indent 4 and, inside one block, at indent 6.
    for depth in 0..=1 {
        let src = nested_in_blocks(CHAIN, depth);
        let out = next(&src);
        assert!(out.contains(CHAIN), "depth {depth}:\n{out}");
        assert_eq!(out, current(&src), "depth {depth}");
    }
}

#[test]
fn a_concat_chain_breaks_when_it_does_not_fit_at_its_real_column() {
    // At column 0 the chain is 74 wide and `current` keeps it on one line at
    // every depth, so it reaches 82 and 84 columns. `next` measures where
    // the chain stands.
    let src = nested_in_blocks(CHAIN, 2);
    assert!(longest_line(&current(&src)) > 80);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    [:a |
      [:a |
        \"alpha alpha alpha\"
          ++ a printString
          ++ \"beta beta beta\"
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
          \"alpha alpha alpha\"
            ++ a printString
            ++ \"beta beta beta\"
            ++ b printString
        ]
      ]
    ]
"
    );
}

#[test]
fn a_concat_chain_in_a_statement_breaks_by_its_real_column() {
    // `x := ` puts the chain at column 9: 83 wide, over the limit.
    let src = format!("Object subclass: Foo\n\n  run: a and: b =>\n    x := {CHAIN}\n    x\n");
    assert!(longest_line(&current(&src)) > 80);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    x := \"alpha alpha alpha\"
      ++ a printString
      ++ \"beta beta beta\"
      ++ b printString
    x
"
    );
}

#[test]
fn a_cascade_breaks_when_it_does_not_fit_at_its_real_column() {
    // 73 columns: one line at indent 4 (both layouts), but 81 at indent 8.
    let src = nested_in_blocks(CASCADE, 0);
    assert_eq!(next(&src), current(&src));
    assert!(next(&src).contains(CASCADE));

    let src = nested_in_blocks(CASCADE, 2);
    assert!(longest_line(&current(&src)) > 80);
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: a and: b =>
    [:a |
      [:a |
        Transcript show: \"aaaaaaaaaaaa\";
          show: \"bbbbbbbbbbbb\";
          show: \"cccccccccccc\"
      ]
    ]
"
    );
}

#[test]
fn a_cascade_that_breaks_at_column_0_breaks_everywhere() {
    let long = r#"Transcript show: "aaaaaaaaaaaaaaaaaaaa"; show: "bbbbbbbbbbbbbbbbbbbb"; show: "cccccccccccccccccccc""#;
    for depth in 0..3 {
        let src = nested_in_blocks(long, depth);
        assert_eq!(next(&src), current(&src), "depth {depth}");
        assert!(next(&src).contains(";\n"), "depth {depth}");
    }
}

#[test]
fn a_send_with_a_multi_statement_block_still_breaks_its_keywords() {
    // The "argument is multi-line" test sees a newline the block holds
    // itself, in either layout.
    let src = "Object subclass: Foo\n\n  run: a =>\n    a at: 1 ifAbsent: [\n      self log.\n      0\n    ]\n";
    assert_eq!(next(src), current(src));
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
    // `format_source_with_layout` re-parses and compares the AST and the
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
