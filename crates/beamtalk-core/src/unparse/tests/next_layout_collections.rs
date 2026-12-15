// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, list, array and tuple literals (BT-6308).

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

/// A collection of symbols written `open`..`close`, exactly `len` columns.
fn collection_of_len(open: &str, close: &str, len: usize) -> String {
    let mut elements: Vec<String> = Vec::new();
    let mut used = open.len() + close.len();
    // `#aaaaaaaaaa` is 11 columns, plus `, ` between elements.
    while len - used > 13 + 11 {
        used += if elements.is_empty() { 11 } else { 13 };
        elements.push("#aaaaaaaaaa".to_string());
    }
    // The last element takes the remaining columns.
    let rest = len - used - if elements.is_empty() { 0 } else { 2 };
    elements.push(format!("#{}", "b".repeat(rest - 1)));
    let text = format!("{open}{}{close}", elements.join(", "));
    assert_eq!(text.len(), len);
    text
}

/// `name := <collection>` at the given indent.
fn assignment(collection: &str, indent: usize) -> String {
    method(&format!("{}x := {collection}", " ".repeat(indent)))
}

#[test]
fn a_collection_that_fits_stays_on_one_line_and_one_more_column_wraps_it() {
    // `    x := ` is 9 columns, so 91 columns of collection fill the line.
    for (open, close) in [("#(", ")"), ("#[", "]"), ("{", "}")] {
        let fits = assignment(&collection_of_len(open, close, 91), 4);
        let out = next(&fits);
        assert!(out.contains(&collection_of_len(open, close, 91)), "{out}");
        assert_eq!(out, fits, "{open}");

        let wide = collection_of_len(open, close, 92);
        let out = next(&assignment(&wide, 4));
        assert!(!out.contains(&wide), "{open}:\n{out}");
        assert!(out.contains(&format!("x := {open}\n")), "{open}:\n{out}");
        assert!(out.lines().all(|l| l.len() <= 100), "{out}");
        assert!(
            out.trim_end().ends_with(&format!("\n    {close}")),
            "{open}:\n{out}"
        );
        // `current` never wraps these.
        assert_eq!(current(&assignment(&wide, 4)), assignment(&wide, 4));
    }
}

#[test]
fn a_wrapped_collection_has_one_element_per_line_and_the_closer_alone() {
    let src = method(
        "    wide := #(#alphaaaaaaaaaaaaa, #betaaaaaaaaaaaaaaa, #gammaaaaaaaaaaaaaa, #deltaaaaaaaaaaaaaa, #epsilonnnnnnnnnnnn, #zetaaaaaaaaaaaaaaaa)",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    wide := #(
      #alphaaaaaaaaaaaaa,
      #betaaaaaaaaaaaaaaa,
      #gammaaaaaaaaaaaaaa,
      #deltaaaaaaaaaaaaaa,
      #epsilonnnnnnnnnnnn,
      #zetaaaaaaaaaaaaaaaa
    )
"
    );
    let tuple = method(
        "    wide := {#ok, \"alphaaaaaaaaaaaaaaaaaaa\", \"betaaaaaaaaaaaaaaaaaaaaaaa\", \"gammaaaaaaaaaaaaaaaaaaaaaaaaaaaa\", 4}",
    );
    assert_eq!(
        next(&tuple),
        "Object subclass: Foo

  run: x =>
    wide := {
      #ok,
      \"alphaaaaaaaaaaaaaaaaaaa\",
      \"betaaaaaaaaaaaaaaaaaaaaaaa\",
      \"gammaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",
      4
    }
"
    );
}

#[test]
fn a_collection_decides_by_its_real_column_at_several_depths() {
    // 85 columns: with `x := ` it fits at indent 4 (94) and indent 10 (100)
    // but not at indent 12.
    let list = collection_of_len("#(", ")", 85);
    let nested = |depth: usize| {
        let mut body = format!("x := {list}");
        for _ in 0..depth {
            body = format!("[:a | {body}]");
        }
        next(&method(&format!("    {body}")))
    };
    assert!(nested(0).contains(&list), "{}", nested(0));
    assert!(nested(1).contains(&list), "{}", nested(1));
    assert!(nested(3).contains(&list), "{}", nested(3));
    let deep = nested(4);
    assert!(!deep.contains(&list), "{deep}");
    assert!(deep.contains("x := #(\n"), "{deep}");
    assert!(deep.lines().all(|l| l.len() <= 100), "{deep}");
}

#[test]
fn a_tail_goes_on_the_last_line_after_a_bar() {
    let fits = method("    x := #(1, 2 | rest)");
    assert_eq!(
        next(&fits),
        "Object subclass: Foo\n\n  run: x => x := #(1, 2 | rest)\n"
    );
    let src = method(
        "    x := #(#alphaaaaaaaaaaaaaaaaaaaaaa, #betaaaaaaaaaaaaaaaaaaaaaaa, #gammaaaaaaaaaaaaaaaaaaaaaaaaa, #deltaaaaaaaaaaaaaaaa | restOfTheList)",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    x := #(
      #alphaaaaaaaaaaaaaaaaaaaaaa,
      #betaaaaaaaaaaaaaaaaaaaaaaa,
      #gammaaaaaaaaaaaaaaaaaaaaaaaaa,
      #deltaaaaaaaaaaaaaaaa
      | restOfTheList
    )
"
    );
}

#[test]
fn nested_collections_wrap_from_the_outside_in() {
    let inner = "{#alphaaaaaaaaaa, #betaaaaaaaaaaa}";
    let src = method(&format!(
        "    x := #({inner}, {inner}, {inner}, {inner}, {inner}, {inner})"
    ));
    assert_eq!(
        next(&src),
        format!(
            "Object subclass: Foo

  run: x =>
    x := #(
      {inner},
      {inner},
      {inner},
      {inner},
      {inner},
      {inner}
    )
"
        )
    );
}

#[test]
fn a_collection_with_a_multi_statement_block_breaks_every_element() {
    let src = method("    {#ok, [:a |\n      a foo\n      a bar\n    ]}");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    {
      #ok,
      [:a |
        a foo
        a bar
      ]
    }
"
    );
}

#[test]
fn patterns_wrap_like_literals() {
    let src = method(
        "    x match: [\n      {#ok, value} -> value\n      {#error, reasonnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn, detailssssssssssssssssssssssssssssssssssssss, moreeeeeeeeeeeeeeeeeeee} -> 0\n    ]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    x match: [
      {#ok, value} -> value;
      {
        #error,
        reasonnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn,
        detailssssssssssssssssssssssssssssssssssssss,
        moreeeeeeeeeeeeeeeeeeee
      } -> 0
    ]
"
    );
}

#[test]
fn a_collection_argument_wraps_inside_its_send() {
    let src = method(
        "    self foo: #(#alphaaaaaaaaaaaaa, #betaaaaaaaaaaaaaaa, #gammaaaaaaaaaaaaaa, #deltaaaaaaaaaaaaaa, #epsilonnnnnnnnnnnn)",
    );
    let out = next(&src);
    assert!(out.lines().all(|l| l.len() <= 100), "{out}");
    assert!(out.contains("      #alphaaaaaaaaaaaaa,\n"), "{out}");
}

#[test]
fn next_collections_are_stable_and_keep_the_program() {
    for body in [
        "    x := #(1, 2 | rest)",
        "    x := {#ok, #(1, 2, 3), #[4, 5]}",
        "    x := #(#alphaaaaaaaaaaaaa, #betaaaaaaaaaaaaaaa, #gammaaaaaaaaaaaaaa, #deltaaaaaaaaaaaaaa, #epsilonnnnnnnnnnnn)",
        "    [:a | [:b | x := #[\"alphaaaaaaaaaaaaaaaaaaa\", \"betaaaaaaaaaaaaaaaaaaaaa\", \"gammaaaaaaaaaaaaaaaaaaaaa\", \"deltaaaaaaaaaaaaaaaaaa\"]]]",
    ] {
        assert_stable(&method(body));
    }
}
