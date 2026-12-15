// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, comments (BT-6310).

use super::common::*;

fn next(source: &str) -> String {
    format_source_with_layout(source, Layout::Next).expect("source formats")
}

fn current(source: &str) -> String {
    format_source_with_layout(source, Layout::Current).expect("source formats")
}

fn method(body: &str) -> String {
    format!("Object subclass: Foo\n\n  run: xs =>\n{body}\n")
}

fn assert_stable(src: &str) {
    let pass1 = next(src);
    assert_eq!(next(&pass1), pass1, "not idempotent:\n{src}\n{pass1}");
}

// --- A comment after `[` stays on the `[` line ---

#[test]
fn a_comment_after_a_block_opener_stays_on_its_line() {
    let src = method("    xs do: [ // plain open\n      x foo\n    ]");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: xs =>
    xs do: [  // plain open
      x foo
    ]
"
    );
    // `current` moves it into the body, on its own line.
    assert_eq!(
        current(&src),
        "Object subclass: Foo

  run: xs =>
    xs
      do: [
        // plain open
        x foo
      ]
"
    );
}

#[test]
fn a_comment_after_the_bar_stays_on_the_header_line() {
    let src = method("    xs do: [:x | // after the bar\n      x foo\n      x bar\n    ]");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: xs =>
    xs do: [:x |  // after the bar
      x foo
      x bar
    ]
"
    );
}

#[test]
fn the_opener_comment_and_the_comments_below_it_keep_their_places() {
    let src = method(
        "    xs do: [:x | // on the opener\n      // own line\n      x foo // trailing\n      x bar\n    ]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: xs =>
    xs do: [:x |  // on the opener
      // own line
      x foo  // trailing
      x bar
    ]
"
    );
}

#[test]
fn an_opener_comment_at_every_nesting_depth() {
    let src = method(
        "    xs do: [:a | // one\n      a items do: [:b | // two\n        b parts do: [ // three\n          self handle: b\n        ]\n      ]\n    ]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: xs =>
    xs do: [:a |  // one
      a items do: [:b |  // two
        b parts do: [  // three
          self handle: b
        ]
      ]
    ]
"
    );
}

#[test]
fn a_block_without_an_opener_comment_is_unchanged() {
    // No comment on the opener line: nothing moves, and the own-line comment
    // stays inside the body.
    assert_eq!(
        next(&method("    xs do: [:x | x foo]")),
        "Object subclass: Foo\n\n  run: xs => xs do: [:x | x foo]\n"
    );
    assert_eq!(
        next(&method("    xs do: [:x |\n      x foo\n      x bar\n    ]")),
        "Object subclass: Foo

  run: xs =>
    xs do: [:x |
      x foo
      x bar
    ]
"
    );
    assert_eq!(
        next(&method(
            "    xs do: [\n      // own line\n      x foo\n    ]"
        )),
        "Object subclass: Foo

  run: xs =>
    xs do: [
      // own line
      x foo
    ]
"
    );
}

// --- One trailing-comment gap ---

#[test]
fn a_comment_after_an_element_of_a_commented_collection_has_two_spaces() {
    let src = method("    ys := #(1, // one\n      2, // two\n      3)");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: xs =>
    ys := #(
      1,  // one
      2,  // two
      3
    )
"
    );
    assert!(current(&src).contains("1, // one"), "{}", current(&src));
}

#[test]
fn every_trailing_comment_in_a_class_has_two_spaces() {
    let src = "Object subclass: Foo // header\n  state: a = 0 // state\n  run: xs => // arrow\n    y := 1 // statement\n    z := #{#a => 1, // pair\n      #b => 2}\n";
    for line in next(src).lines() {
        if let Some(at) = line.find("//") {
            let before = &line[..at];
            if !before.trim().is_empty() {
                assert!(
                    before.ends_with("  ") && !before.ends_with("   "),
                    "{line:?}"
                );
            }
        }
    }
}

// --- A blank line between groups of state declarations ---

#[test]
fn a_blank_line_between_groups_of_state_declarations_is_kept() {
    let src =
        "Object subclass: Foo\n  state: a = 0\n  state: b = 1\n\n  state: c = 2\n  state: d = 3\n";
    assert_eq!(next(src), src);
    // `current` squeezes the groups together.
    assert_eq!(
        current(src),
        "Object subclass: Foo\n  state: a = 0\n  state: b = 1\n  state: c = 2\n  state: d = 3\n"
    );
}

#[test]
fn several_blank_lines_between_state_groups_become_one() {
    let src = "Object subclass: Foo\n  state: a = 0\n\n\n\n  state: b = 1\n";
    assert_eq!(
        next(src),
        "Object subclass: Foo\n  state: a = 0\n\n  state: b = 1\n"
    );
}

#[test]
fn a_blank_line_before_the_first_state_declaration_is_not_added() {
    let src = "Object subclass: Foo\n\n  state: a = 0\n  state: b = 1\n";
    assert_eq!(
        next(src),
        "Object subclass: Foo\n  state: a = 0\n  state: b = 1\n"
    );
}

#[test]
fn a_blank_line_before_a_commented_state_group_is_kept() {
    let src = "Object subclass: Foo\n  state: a = 0\n\n  // the second group\n  state: b = 1\n  field: c = 2\n";
    let out = next(src);
    assert!(
        out.contains("  state: a = 0\n\n  // the second group\n  state: b = 1\n"),
        "{out}"
    );
    // Value classes use `field:`, and expected-error annotations keep their blank line too.
    let value = "Value subclass: Point\n  field: x = 0\n\n  field: y = 0\n";
    assert_eq!(next(value), value);
    assert_stable(src);
}

#[test]
fn next_comments_are_stable_and_keep_every_comment() {
    for src in [
        method("    xs do: [:x | // after the bar\n      x foo\n      x bar\n    ]"),
        method("    xs do: [ // empty-ish\n    ]"),
        method("    xs do: [ // c\n      :x | x foo\n    ]"),
        "Object subclass: Foo\n  state: a = 0 // one\n\n  state: b = 1 // two\n".to_string(),
        method("    ys := #(1, // one\n      2)"),
    ] {
        assert_stable(&src);
    }
}
