// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lint: flag a line longer than the project's `[format] line-length`
//! (BT-6344).
//!
//! `beamtalk fmt` lays code out to the same [`LineLength`], so a code line
//! that is still too long after formatting is one the formatter cannot break:
//! a comment, a string literal or a single token. This pass reports those
//! lines, once each, with the column where the line goes over.
//!
//! A line is not reported when its length is not the author's to fix:
//!
//! - an expected-output line, or a line whose overflow is inside the
//!   `// =>` annotation (`// => value` is data the test compares against);
//! - a line whose overflow is inside one string literal (breaking the literal
//!   would change the string), with nothing after it but closing punctuation;
//! - a line with a URL (`scheme://`), which cannot be wrapped;
//! - a `///` doc-comment table row or a line inside a code fence of a `///`
//!   doc comment (their layout is the example's);
//! - a line that is a single unbreakable token (an identifier, a path, a
//!   comment marker and one long word).
//!
//! Unlike the other passes it reads the source text, not the tree, so it is
//! not a [`crate::LintPass`]: [`long_line_diagnostics`] takes the text and the
//! limit, and `beamtalk_package::lint_pipeline` calls it beside the passes.
//! The category is [`DiagnosticCategory::LongLine`], so
//! `long-line = "off"` in `[diagnostics]` switches it off. It is a warning: it
//! is shown, and `beamtalk lint` still passes; `long-line = "error"` makes it
//! fail the run.

use beamtalk_core::source_analysis::{Diagnostic, DiagnosticCategory, TokenKind, lex_with_eof};
use beamtalk_core::span::Span;
use beamtalk_core::unparse::LineLength;

/// One lint diagnostic for each line of `source` longer than `limit` columns
/// that is not exempt (see the module docs).
///
/// Columns are characters, 1-based in the message: a line "goes over at column
/// `limit + 1`".
#[must_use]
pub fn long_line_diagnostics(source: &str, limit: LineLength) -> Vec<Diagnostic> {
    let limit = limit.get();
    let literals = string_spans(source);
    let mut diagnostics = Vec::new();
    let mut in_doc_fence = false;
    let mut line_start = 0usize;
    let mut next_literal = 0usize;

    for raw in source.split('\n') {
        let line = raw.strip_suffix('\r').unwrap_or(raw);
        let start = line_start;
        line_start += raw.len() + 1;

        let doc_text = line.trim_start().strip_prefix("///");
        if let Some(text) = doc_text {
            if text.trim_start().starts_with("```") {
                in_doc_fence = !in_doc_fence;
                // The fence line itself is short in practice; if not, it is
                // part of the fence and exempt like its body.
                continue;
            }
        } else {
            in_doc_fence = false;
        }

        let columns = line.chars().count();
        if columns <= limit {
            continue;
        }
        // The byte offset in the line of the first character past the limit.
        let over_at = line
            .char_indices()
            .nth(limit)
            .map_or(line.len(), |(i, _)| i);

        let exempt = doc_text.is_some_and(|text| in_doc_fence || is_table_row(text))
            || overflows_expected_output(line, over_at)
            || line.contains("://")
            || is_single_token(line)
            || overflow_is_in_one_literal(&literals, &mut next_literal, line, start, over_at);
        if exempt {
            continue;
        }

        let from = u32::try_from(start + over_at).unwrap_or(u32::MAX);
        let to = u32::try_from(start + line.len()).unwrap_or(u32::MAX);
        diagnostics.push(
            Diagnostic::warning(
                format!(
                    "line is {columns} columns, over the {limit}-column limit \
                     (goes over at column {})",
                    limit + 1
                ),
                Span::new(from, to),
            )
            .with_category(DiagnosticCategory::LongLine)
            .with_hint(
                "Shorten or split the line, raise `line-length` in `[format]` in \
                 beamtalk.toml, or set `long-line = \"off\"` in `[diagnostics]`",
            ),
        );
    }
    diagnostics
}

/// The span of every string literal, in source order: a plain string is one
/// token; an interpolated one runs from its opening piece to its closing piece
/// and so includes the interpolated expressions, so a line that overflows
/// inside `"... {expr} ..."` overflows inside one literal.
fn string_spans(source: &str) -> Vec<Span> {
    let mut spans = Vec::new();
    let mut open: Vec<u32> = Vec::new();
    for token in lex_with_eof(source) {
        match token.kind() {
            TokenKind::String(_) if open.is_empty() => spans.push(token.span()),
            TokenKind::StringStart(_) => open.push(token.span().start()),
            TokenKind::StringEnd(_) => {
                if let Some(start) = open.pop()
                    && open.is_empty()
                {
                    spans.push(Span::new(start, token.span().end()));
                }
            }
            _ => {}
        }
    }
    spans
}

/// Whether the text after a `///` is a Markdown table row.
fn is_table_row(doc_text: &str) -> bool {
    doc_text.trim_start().starts_with('|')
}

/// Whether the overflow starts inside a `// =>` annotation, or the line is
/// one (the annotation starts the line, after any indent).
fn overflows_expected_output(line: &str, over_at: usize) -> bool {
    line.find("// =>").is_some_and(|at| at <= over_at)
}

/// Whether the line has no place to break: after the indent and a leading
/// comment marker it is one run of non-blank characters.
fn is_single_token(line: &str) -> bool {
    let text = line.trim_start();
    let text = text
        .strip_prefix("///")
        .or_else(|| text.strip_prefix("//"))
        .unwrap_or(text);
    !text.trim().contains(char::is_whitespace)
}

/// Whether the first overflowing byte (`over_at` in `line`, which starts at
/// byte `line_start` of the source) is inside a string literal that runs to
/// the end of the line (or past it), leaving only closing punctuation after
/// it. `next` is the cursor into `literals`, which only moves forward.
fn overflow_is_in_one_literal(
    literals: &[Span],
    next: &mut usize,
    line: &str,
    line_start: usize,
    over_at: usize,
) -> bool {
    let over = u32::try_from(line_start + over_at).unwrap_or(u32::MAX);
    while *next < literals.len() && literals[*next].end() <= over {
        *next += 1;
    }
    let Some(literal) = literals.get(*next).filter(|l| l.start() <= over) else {
        return false;
    };
    let line_end = line_start + line.len();
    let literal_end = usize::try_from(literal.end()).unwrap_or(usize::MAX);
    if literal_end >= line_end {
        return true;
    }
    line[literal_end - line_start..]
        .chars()
        .all(|c| c.is_whitespace() || matches!(c, ')' | ']' | '}' | '.' | ',' | ';' | '!'))
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::source_analysis::Severity;

    const LIMIT: usize = 40;
    const LIMIT_COLUMNS: i64 = 40;

    fn check(source: &str) -> Vec<Diagnostic> {
        long_line_diagnostics(source, LineLength::new(LIMIT_COLUMNS).unwrap())
    }

    /// Breakable comment text of exactly `n` columns, `// ` included.
    fn comment_of(n: usize) -> String {
        let body = "word ".repeat(n).chars().take(n - 3).collect::<String>();
        let line = format!(
            "// {}",
            body.trim_end().to_string() + &"x".repeat(n - 3 - body.trim_end().len())
        );
        assert_eq!(line.chars().count(), n);
        line
    }

    #[test]
    fn a_line_at_the_limit_is_clean() {
        assert!(check(&format!("{}\n", comment_of(LIMIT))).is_empty());
    }

    #[test]
    fn a_line_one_over_is_reported_once_at_the_column_it_goes_over() {
        let diags = check(&format!("{}\n", comment_of(LIMIT + 1)));
        assert_eq!(diags.len(), 1, "{diags:?}");
        let d = &diags[0];
        assert_eq!(d.severity, Severity::Warning);
        assert_eq!(d.category, Some(DiagnosticCategory::LongLine));
        assert!(
            d.message
                .contains(&format!("goes over at column {}", LIMIT + 1)),
            "{}",
            d.message
        );
        assert!(
            d.message.contains(&format!("{} columns", LIMIT + 1)),
            "{}",
            d.message
        );
        assert_eq!(d.span.start() as usize, LIMIT);
        assert_eq!(d.span.end() as usize, LIMIT + 1);
    }

    #[test]
    fn each_long_line_is_reported_on_its_own_and_only_once() {
        let source = format!("{}\nshort\n{}\n", comment_of(60), comment_of(70));
        let diags = check(&source);
        assert_eq!(diags.len(), 2, "{diags:?}");
        assert!(diags[0].message.contains("60 columns"));
        assert!(diags[1].message.contains("70 columns"));
    }

    #[test]
    fn columns_are_characters_not_bytes() {
        // 30 two-byte characters: 60 bytes but 33 columns with the marker.
        let line = format!("// {}\n", "é".repeat(30));
        assert!(check(&line).is_empty());
        let over = format!("// {} é\n", "é".repeat(LIMIT));
        let d = &check(&over)[0];
        // The span starts at the byte of column LIMIT: 3 ASCII + (LIMIT - 3) two-byte chars.
        assert_eq!(d.span.start() as usize, 3 + (LIMIT - 3) * 2);
    }

    #[test]
    fn crlf_does_not_count_toward_the_length() {
        let line = format!("{}\r\n", comment_of(LIMIT));
        assert!(check(&line).is_empty());
    }

    #[test]
    fn expected_output_lines_are_exempt() {
        let long = "v".repeat(80);
        assert!(check(&format!("    // => {long} {long}\n")).is_empty());
        // The overflow is inside a trailing `// =>` annotation.
        assert!(check(&format!("x foo: 1  // => {long} {long}\n")).is_empty());
        // Long code before the annotation is still reported.
        let diags = check(&format!("x foo: {} bar: 1  // => 1\n", "aaaa ".repeat(10)));
        assert_eq!(diags.len(), 1, "{diags:?}");
    }

    #[test]
    fn overflow_inside_a_single_string_literal_is_exempt() {
        let text = "long ".repeat(20);
        assert!(check(&format!("x := \"{text}\"\n")).is_empty());
        // Closing punctuation after the literal does not make it reportable.
        assert!(check(&format!("self foo: (\"{text}\").\n")).is_empty());
    }

    #[test]
    fn a_multi_line_string_literal_is_exempt_on_every_line() {
        let text = "long ".repeat(20);
        let source = format!("x := \"first\n{text}\nlast\"\n");
        assert!(check(&source).is_empty());
    }

    #[test]
    fn an_interpolated_string_piece_is_exempt_when_the_overflow_is_in_it() {
        let text = "long ".repeat(20);
        assert!(check(&format!("x := \"a {{n}} {text}\"\n")).is_empty());
    }

    #[test]
    fn overflow_in_the_expression_of_an_interpolated_string_is_exempt() {
        let text = "long ".repeat(10);
        let source = format!("fail: \"head {{a printString}} {text} tail {{b printString}}\"\n");
        assert!(check(&source).is_empty());
    }

    #[test]
    fn a_string_does_not_exempt_code_that_overflows_after_it() {
        let diags = check(&format!(
            "x foo: \"short\" bar: {} baz: 1\n",
            "aaaa ".repeat(10)
        ));
        assert_eq!(diags.len(), 1, "{diags:?}");
        // Code after the literal on the same line is not "only closers".
        let text = "long ".repeat(10);
        let diags = check(&format!("x foo: \"{text}\" bar: baz qux\n"));
        assert_eq!(diags.len(), 1, "{diags:?}");
    }

    #[test]
    fn lines_with_a_url_are_exempt() {
        let line = format!(
            "// see https://example.com/{} for more words\n",
            "p/".repeat(30)
        );
        assert!(check(&line).is_empty());
        let line = format!(
            "/// see http://example.com/{} for more words\n",
            "p/".repeat(30)
        );
        assert!(check(&line).is_empty());
    }

    #[test]
    fn doc_comment_table_rows_are_exempt_but_plain_comment_rows_are_not() {
        let row = format!("/// | {} | b |\n", "cell ".repeat(15));
        assert!(check(&row).is_empty());
        let plain = format!("// | {} | b |\n", "cell ".repeat(15));
        assert_eq!(check(&plain).len(), 1);
    }

    #[test]
    fn doc_comment_code_fence_lines_are_exempt() {
        let code = "x foo: aaaa bar: bbbb baz: cccc qux: dddd";
        let source = format!(
            "/// {} more prose to run past the limit\n/// ```beamtalk\n/// {code} {code}\n/// ```\n/// {} more\n",
            "prose ".repeat(3),
            "prose ".repeat(8)
        );
        let diags = check(&source);
        // Only the first (prose) and last (prose) lines are reported: the
        // fence body is not.
        let lines: Vec<usize> = diags
            .iter()
            .map(|d| source[..d.span.start() as usize].matches('\n').count())
            .collect();
        assert_eq!(lines, vec![0, 4], "{diags:?}");
    }

    #[test]
    fn a_fence_ends_with_the_doc_comment() {
        // An unclosed fence does not swallow the code below the comment.
        let source = format!("/// ```\n/// open\nfoo: {} bar: 1\n", "aaaa ".repeat(10));
        assert_eq!(check(&source).len(), 1);
    }

    #[test]
    fn a_single_unbreakable_token_is_exempt() {
        assert!(check(&format!("// {}\n", "x".repeat(80))).is_empty());
        assert!(check(&format!("/// {}\n", "x".repeat(80))).is_empty());
        assert!(check(&format!("    {}\n", "x".repeat(80))).is_empty());
        // Two tokens can be broken between.
        assert_eq!(
            check(&format!("// {} {}\n", "x".repeat(30), "y".repeat(30))).len(),
            1
        );
    }

    #[test]
    fn a_long_code_line_is_reported() {
        let diags = check(&format!("x foo: {} bar: 1\n", "aaaa ".repeat(12)));
        assert_eq!(diags.len(), 1, "{diags:?}");
    }
}
