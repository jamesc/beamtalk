// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, `///` doc-comment reflow (BT-6345).

use super::common::*;

fn next(source: &str) -> String {
    format_source_with_layout(source, Layout::Next).expect("source formats")
}

fn current(source: &str) -> String {
    format_source_with_layout(source, Layout::Current).expect("source formats")
}

/// A class with `doc` (each line prefixed `/// `) on the class and on a
/// method, which sits at indent 2.
fn class_with_docs(doc: &[&str]) -> String {
    let prefixed = |indent: &str| {
        doc.iter()
            .map(|l| {
                if l.is_empty() {
                    format!("{indent}///\n")
                } else {
                    format!("{indent}/// {l}\n")
                }
            })
            .collect::<String>()
    };
    format!(
        "{}Object subclass: Foo\n\n{}  run => 1\n",
        prefixed(""),
        prefixed("  ")
    )
}

const LONG: &str = "alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar papa quebec romeo";

fn doc_lines(out: &str) -> Vec<&str> {
    out.lines()
        .filter(|l| l.trim_start().starts_with("///"))
        .collect()
}

#[test]
fn a_paragraph_that_fits_stays_exactly_as_written() {
    let src = class_with_docs(&[
        "A short first line.",
        "Another short   line with  odd spacing.",
        "",
        "Second paragraph.",
    ]);
    assert_eq!(next(&src), src);
}

#[test]
fn three_110_column_lines_become_about_four() {
    assert_eq!(LONG.len(), 110);
    let src = format!("/// {LONG}\n/// {LONG}\n/// {LONG}\nObject subclass: Foo\n\n  run => 1\n");
    assert_eq!(
        next(&src),
        "/// alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar
/// papa quebec romeo alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike
/// november oscar papa quebec romeo alpha bravo charlie delta echo foxtrot golf hotel india juliet
/// kilo lima mike november oscar papa quebec romeo
Object subclass: Foo

  run => 1
"
    );
    // `current` never reflows.
    assert_eq!(current(&src), src);
}

#[test]
fn a_nested_comment_is_filled_to_its_own_indent() {
    let src = class_with_docs(&[LONG, LONG, LONG]);
    let out = next(&src);
    // Class-level lines fit 96 columns of text, a method's 94: every line,
    // with its marker and indent, is within 100 columns.
    for line in doc_lines(&out) {
        assert!(line.chars().count() <= 100, "{line:?}");
    }
    let lines = doc_lines(&out);
    assert_eq!(lines.len(), 8);
    // The method's lines are the same text broken two columns earlier.
    assert!(lines[0].starts_with("/// alpha"), "{lines:?}");
    assert!(lines[4].starts_with("  /// alpha"), "{lines:?}");
    // Where they differ: the second line of the class doc takes `mike`, the
    // method's, two columns narrower, stops at `lima`.
    assert!(lines[1].ends_with(" lima mike"), "{lines:?}");
    assert!(lines[5].ends_with(" kilo lima"), "{lines:?}");
    // Words only moved.
    let words = |l: &[&str]| -> Vec<String> {
        l.iter()
            .flat_map(|x| {
                x.split_whitespace()
                    .skip(1)
                    .map(str::to_string)
                    .collect::<Vec<_>>()
            })
            .collect()
    };
    assert_eq!(words(&lines[..4]), words(&lines[4..]));
}

#[test]
fn a_blank_line_ends_a_paragraph_and_only_the_long_one_is_filled() {
    let src = class_with_docs(&["Short first paragraph.", "", LONG, LONG, "", "Short last."]);
    let out = next(&src);
    let lines = doc_lines(&out);
    assert_eq!(lines[0], "/// Short first paragraph.");
    assert_eq!(lines[1], "///");
    assert!(lines.contains(&"/// Short last."), "{lines:?}");
    assert_eq!(
        lines.iter().filter(|l| l.trim() == "///").count(),
        4,
        "{lines:?}"
    );
}

#[test]
fn code_fences_examples_expects_tables_and_headings_are_never_touched() {
    let untouched = [
        "```beamtalk",
        "x foo: 1 bar: 2   // => 3 and a long explanation that goes on and on and on and on for a while",
        "a very long line of code inside the fence that is well over the limit and must stay as written here",
        "```",
        "@expect type reason words words words words words words words words words words words words words",
        "| a | b | c | d | e | f | g | h | i | j | k | l | m | n | o | p | q | r | s | t | u | v | w | x | y |",
        "# A heading that is far too long for the limit but must stay as it is on one line, really long",
    ];
    let mut doc: Vec<&str> = vec![LONG];
    doc.extend(untouched);
    doc.push(LONG);
    let src = class_with_docs(&doc);
    let out = next(&src);
    for line in untouched {
        assert_eq!(
            out.lines()
                .filter(|l| l.trim() == format!("/// {line}"))
                .count(),
            2,
            "{line}\n{out}"
        );
    }
    // The paragraphs on either side are filled separately, not joined to the
    // untouched lines between them.
    assert!(out.contains("/// papa quebec romeo\n"), "{out}");
}

#[test]
fn a_btskip_marker_is_never_split() {
    let marker = "<!-- btskip: illustrative: `WorkflowEngine` is a placeholder class, not defined in the example -->";
    let src = class_with_docs(&[marker, "```beamtalk", "x foo   // => 1", "```"]);
    assert_eq!(next(&src), src);
}

#[test]
fn list_items_are_filled_one_at_a_time_with_hanging_continuations() {
    let src = class_with_docs(&[
        "Items:",
        "- alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar papa",
        "- short item",
        "1. alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar papa quebec",
    ]);
    let out = next(&src);
    let method: Vec<&str> = doc_lines(&out)
        .into_iter()
        .filter(|l| l.starts_with("  ///"))
        .collect();
    assert_eq!(
        method,
        [
            "  /// Items:",
            "  /// - alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar",
            "  ///   papa",
            "  /// - short item",
            "  /// 1. alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november",
            "  ///    oscar papa quebec",
        ]
    );
}

#[test]
fn breaks_only_at_spaces_never_inside_a_backtick_span_or_a_url() {
    let span = "`Block(Element, Object) -> Boolean with a long explanation inside the span of backticks here`";
    let url = "https://example.com/a/very/long/url/that/does/not/fit/on/any/line/at/all/and/keeps/going/and/going/on";
    let src = class_with_docs(&[&format!(
        "Words before {span} and words after, then {url} and a tail."
    )]);
    let out = next(&src);
    assert!(out.contains(span), "{out}");
    assert!(out.contains(url), "{out}");
    // Each stays on a line by itself when it cannot share one.
    assert!(
        out.lines()
            .any(|l| l.trim_start().trim_start_matches("/// ") == span),
        "{out}"
    );
    assert!(
        out.lines()
            .any(|l| l.trim_start().trim_start_matches("/// ") == url),
        "{out}"
    );
}

#[test]
fn doc_comments_on_state_and_protocol_members_are_filled_too() {
    let src = format!(
        "Object subclass: Foo\n  /// {LONG}\n  /// {LONG}\n  state: x = 0\n\n  /// {LONG}\n  /// {LONG}\n  run => 1\n"
    );
    let out = next(&src);
    for line in doc_lines(&out) {
        assert!(line.chars().count() <= 100, "{line:?}");
    }
    assert_eq!(doc_lines(&out).len(), 6, "{out}");
}

#[test]
fn reflow_is_idempotent_and_keeps_every_word() {
    let src = class_with_docs(&[
        LONG,
        LONG,
        "",
        "- alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo lima mike november oscar papa quebec",
        "```",
        "code   stays",
        "```",
        LONG,
    ]);
    let once = next(&src);
    assert_eq!(next(&once), once);
    let words = |s: &str| -> Vec<String> {
        s.lines()
            .filter_map(|l| l.trim_start().strip_prefix("///"))
            .flat_map(|l| l.split_whitespace().map(str::to_string).collect::<Vec<_>>())
            .collect()
    };
    assert_eq!(words(&once), words(&src));
}
