// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The formatter's round-trip safety net (BT-5183).
//!
//! `beamtalk fmt` overwrites a file in place, so a printer bug that drops a
//! comment or changes a literal is silent data loss. [`verify_round_trip`]
//! is the one check that stands between the printer and the disk: it
//! re-parses the formatted text and refuses the result unless
//!
//! 1. the formatted text parses without an error diagnostic,
//! 2. the multiset of comments (kind + text) is unchanged,
//! 3. every number literal keeps its source spelling (`16rFF`, `1e10`), and
//! 4. the program is unchanged: the two ASTs agree once source positions and
//!    comment placement are erased ([`ast_fingerprint`]).
//!
//! The comment and spelling checks read straight from the lexer's tokens
//! rather than from the AST, so a comment the parser never attached anywhere
//! (the original BT-5183 failure mode), or a number the AST holds only as a
//! value, is still counted.

use std::fmt::Write as _;

use crate::ast::{Expression, Module};
use crate::source_analysis::{
    Severity, Span, Token, TokenKind, Trivia, expect_line_length, lex_with_eof, parse,
};

/// Why [`super::format_source`] refused to produce output.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum FormatError {
    /// The input has a parse error. Formatting a broken file could corrupt
    /// it, so the formatter does not try.
    ParseErrors,
    /// The formatted text does not parse cleanly. This is a formatter bug.
    OutputDoesNotParse,
    /// The formatted text lost, gained or changed comments. This is a
    /// formatter bug.
    CommentsChanged {
        /// Comments in the input that are missing from the output, ordered
        /// by the first input line holding each.
        missing: Vec<String>,
        /// The input lines (1-based) holding the first comment in `missing`,
        /// so the refusal names where it is (BT-5788). One line unless the
        /// same text is written more than once and only some copies were
        /// lost: the output cannot say which, so every candidate is named.
        /// Empty when nothing is missing.
        lines: Vec<usize>,
        /// Comments in the output that are not in the input.
        added: Vec<String>,
    },
    /// The formatter has no place for a comment at this spot inside an
    /// expression (BT-7145). Moving the comment lets the file be formatted.
    CommentInsideExpression {
        /// The first such comment.
        comment: String,
        /// The input lines (1-based) holding it.
        lines: Vec<usize>,
    },
    /// The formatted text respells a number literal (`16rFF` as `255`). This
    /// is a formatter bug.
    NumberSpellingChanged {
        /// Spellings in the input that are missing from the output.
        missing: Vec<String>,
        /// Spellings in the output that are not in the input.
        added: Vec<String>,
    },
    /// The formatted text has fewer or more `@expect` directives. The parser
    /// keeps some of them nowhere in the AST, so the AST check alone would not
    /// see one go (BT-7123). This is a formatter bug.
    ExpectDirectivesChanged,
    /// The formatted text parses to a different program. This is a formatter
    /// bug.
    AstChanged {
        /// The first line where the two AST fingerprints differ, for the bug
        /// report.
        first_difference: String,
    },
}

/// Writes where a comment is: ` on line 4`, or every line it may be on.
fn write_lines(f: &mut std::fmt::Formatter<'_>, lines: &[usize]) -> std::fmt::Result {
    match lines {
        [] => Ok(()),
        [line] => write!(f, " on line {line}"),
        [rest @ .., last] => {
            let rest: Vec<String> = rest.iter().map(usize::to_string).collect();
            write!(f, " on one of lines {} or {last}", rest.join(", "))
        }
    }
}

impl std::fmt::Display for FormatError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ParseErrors => write!(f, "the source has parse errors"),
            Self::OutputDoesNotParse => write!(
                f,
                "formatter bug: the formatted output does not parse; the file was left unchanged"
            ),
            Self::CommentsChanged {
                missing,
                lines,
                added,
            } => {
                write!(
                    f,
                    "formatter bug: formatting would change the file's comments; the file was left unchanged"
                )?;
                if let Some(first) = missing.first() {
                    write!(f, " (lost: {first}")?;
                    write_lines(f, lines)?;
                    if missing.len() > 1 {
                        write!(f, " and {} more", missing.len() - 1)?;
                    }
                    write!(f, ")")?;
                }
                if let Some(first) = added.first() {
                    write!(f, " (added: {first})")?;
                }
                Ok(())
            }
            Self::CommentInsideExpression { comment, lines } => {
                write!(
                    f,
                    "cannot keep a comment written inside an expression ({comment}"
                )?;
                write_lines(f, lines)?;
                write!(
                    f,
                    "): move it to a line above the statement; the file was left unchanged"
                )
            }
            Self::NumberSpellingChanged { missing, added } => {
                write!(
                    f,
                    "formatter bug: formatting would respell number literals; the file was left unchanged"
                )?;
                if !missing.is_empty() {
                    write!(f, " (lost: {})", missing.join(", "))?;
                }
                if !added.is_empty() {
                    write!(f, " (added: {})", added.join(", "))?;
                }
                Ok(())
            }
            Self::ExpectDirectivesChanged => write!(
                f,
                "formatter bug: formatting would drop or add an `@expect`; the file was left unchanged"
            ),
            Self::AstChanged { first_difference } => write!(
                f,
                "formatter bug: formatting would change the program; the file was left unchanged (first difference: {first_difference})"
            ),
        }
    }
}

impl std::error::Error for FormatError {}

impl FormatError {
    /// Why the text was refused, for a caller that has no file to leave unchanged.
    #[must_use]
    pub fn reason(&self) -> String {
        self.to_string()
            .replace("; the file was left unchanged", "")
    }
}

/// Checks that `formatted` is a faithful rewrite of `source`, whose parse is
/// `module`. See the module docs for what "faithful" means.
pub(super) fn verify_round_trip(
    source: &str,
    module: &Module,
    formatted: &str,
) -> Result<(), FormatError> {
    let (reparsed, diags) = parse(lex_with_eof(formatted));
    if diags.iter().any(|d| d.severity == Severity::Error) {
        return Err(FormatError::OutputDoesNotParse);
    }

    // The formatter re-fills long `///` paragraphs (BT-6345), which moves
    // line breaks: doc comments are compared word by word.
    let before = comment_multiset_by_word(source);
    let after = comment_multiset_by_word(formatted);
    if before != after {
        let (missing, lines) = locate_missing(source, multiset_difference(&before, &after));
        let added = multiset_difference(&after, &before);
        let interior = comments_inside_statements(source, module);
        let interior_after = comments_inside_statements(formatted, &reparsed);
        // `added` may be two of these written as one line.
        if let Some(comment) = missing.first()
            // Lost from a statement: no fewer copies stand outside one than before.
            && missing.iter().all(|lost| {
                let count = |list: &[String]| list.iter().filter(|c| *c == lost).count();
                let outside = |all: &[String], inside: &[String]| {
                    count(all).saturating_sub(count(inside))
                };
                count(&interior) > 0 && outside(&after, &interior_after) >= outside(&before, &interior)
            })
        {
            return Err(FormatError::CommentInsideExpression {
                comment: comment.clone(),
                lines,
            });
        }
        return Err(FormatError::CommentsChanged {
            missing,
            lines,
            added,
        });
    }

    // Re-filling only moves line breaks, so each doc-comment block must keep
    // its words in order: a reflow that reordered words, or moved one into
    // another block, would pass the multiset check above.
    let doc_before = doc_comments_by_declaration(module);
    let doc_after = doc_comments_by_declaration(&reparsed);
    if doc_before != doc_after {
        let at = doc_before
            .iter()
            .zip(&doc_after)
            .position(|(b, a)| b != a)
            .unwrap_or_else(|| doc_before.len().min(doc_after.len()));
        return Err(FormatError::CommentsChanged {
            missing: doc_before.get(at).cloned().into_iter().collect(),
            lines: Vec::new(),
            added: doc_after.get(at).cloned().into_iter().collect(),
        });
    }

    let before = doc_word_blocks(source);
    let after = doc_word_blocks(formatted);
    if before != after {
        let render = |blocks: &[Vec<String>], other: &[Vec<String>]| -> Vec<String> {
            // The first block the other side lacks; failing that (the same
            // blocks in different counts), the first block that differs.
            let block = blocks.iter().find(|b| !other.contains(b)).or_else(|| {
                blocks
                    .iter()
                    .zip(other)
                    .find(|(b, o)| b != o)
                    .map(|(b, _)| b)
            });
            block
                .map(|b| {
                    let words: Vec<&str> = b
                        .iter()
                        .filter_map(|w| w.strip_prefix("///").filter(|w| !w.is_empty()))
                        .collect();
                    words.join(" ")
                })
                .into_iter()
                .collect()
        };
        return Err(FormatError::CommentsChanged {
            missing: render(&before, &after),
            lines: Vec::new(),
            added: render(&after, &before),
        });
    }

    let before = number_spellings(source);
    let after = number_spellings(formatted);
    if before != after {
        return Err(FormatError::NumberSpellingChanged {
            missing: multiset_difference(&before, &after),
            added: multiset_difference(&after, &before),
        });
    }

    if expect_count(source) != expect_count(formatted) {
        return Err(FormatError::ExpectDirectivesChanged);
    }

    let before = ast_fingerprint(module);
    let after = ast_fingerprint(&reparsed);
    if before != after {
        let first_difference = first_difference(&before, &after);
        return Err(FormatError::AstChanged { first_difference });
    }
    Ok(())
}

/// The number of `@expect` directives in `source`.
fn expect_count(source: &str) -> usize {
    lex_with_eof(source)
        .iter()
        .filter(|token| *token.kind() == TokenKind::AtExpect)
        .count()
}

/// A short window of `before` and `after` around their first difference.
fn first_difference(before: &str, after: &str) -> String {
    let at = before
        .bytes()
        .zip(after.bytes())
        .position(|(a, b)| a != b)
        .unwrap_or_else(|| before.len().min(after.len()));
    let window = |s: &str| {
        let mut start = at.saturating_sub(40);
        while !s.is_char_boundary(start) {
            start -= 1;
        }
        let mut end = (at + 40).min(s.len());
        while !s.is_char_boundary(end) {
            end += 1;
        }
        s[start..end].to_string()
    };
    let mut out = String::new();
    let _ = write!(out, "`…{}…` became `…{}…`", window(before), window(after));
    out
}

/// Every comment in `source`, as its kind marker plus its trimmed text, in
/// sorted order. Read from the lexer's trivia so that a comment no AST node
/// holds still counts.
///
/// Comment text is compared trimmed because the printer normalises the space
/// after `//`; the words themselves must
/// survive. Line endings are stripped for the same reason (a CRLF file's
/// comments carry a trailing `\r` in the trivia).
#[cfg(test)]
pub(crate) fn comment_multiset(source: &str) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for (marker, text) in comments_by_token(&lex_with_eof(source))
        .into_iter()
        .flatten()
        .flatten()
        .filter(|(marker, _)| *marker != BLANK_LINE)
    {
        out.push(normalise_comment(marker, text));
    }
    out.sort();
    out
}

/// [`comment_multiset`] with every `///` line counted as its words, so that
/// a doc comment whose line breaks moved still matches: only whitespace may
/// change. A blank `///` line stays one entry, so paragraph breaks are
/// still counted exactly.
pub(crate) fn comment_multiset_by_word(source: &str) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    for (marker, text) in comments_by_token(&lex_with_eof(source))
        .into_iter()
        .flatten()
        .flatten()
        .filter(|(marker, _)| *marker != BLANK_LINE)
    {
        let body = text.strip_prefix("///").unwrap_or(text);
        if marker == "///" && !body.trim().is_empty() {
            out.extend(body.split_whitespace().map(|word| format!("///{word}")));
        } else {
            out.push(normalise_comment(marker, text));
        }
    }
    out.sort();
    out
}

/// The comments of `source`, whose parse is `module`, that stand between two
/// tokens of one statement or field default.
fn comments_inside_statements(source: &str, module: &Module) -> Vec<String> {
    let classes = module.classes.iter();
    let methods = classes
        .clone()
        .flat_map(|class| class.methods.iter().chain(&class.class_methods))
        .chain(module.method_definitions.iter().map(|smd| &smd.method))
        .chain(module.protocols.iter().flat_map(|p| &p.provided_methods));
    let spans: Vec<Span> = methods
        .flat_map(|method| &method.body)
        .chain(&module.expressions)
        .map(|statement| statement.expression.span())
        .chain(
            classes
                .flat_map(|class| class.state.iter())
                .filter_map(|field| field.default_value.as_ref())
                .map(Expression::span),
        )
        .collect();
    let tokens = lex_with_eof(source);
    let mut inside = Vec::new();
    for (token, [leading, trailing]) in tokens.iter().zip(comments_by_token(&tokens)) {
        let (start, end) = (token.span().start(), token.span().end());
        let within = |first: bool| {
            spans.iter().any(|span| {
                if first {
                    span.start() < start && start < span.end()
                } else {
                    span.start() <= start && end < span.end()
                }
            })
        };
        for (comments, first) in [(leading, true), (trailing, false)] {
            if within(first) {
                inside.extend(
                    comments
                        .into_iter()
                        .filter(|(marker, _)| *marker != BLANK_LINE)
                        .map(|(marker, text)| normalise_comment(marker, text)),
                );
            }
        }
    }
    inside
}

/// The doc-comment blocks of `source`: each run of `///` lines that sits
/// together in one trivia list with no blank line between them, as its words (`///word`) in order with one
/// `///` entry per blank doc line, the blocks sorted. A reflow keeps every
/// block's word sequence exactly; the printer may legitimately move a whole
/// block, so the blocks are compared as a set.
pub(crate) fn doc_word_blocks(source: &str) -> Vec<Vec<String>> {
    let mut blocks: Vec<Vec<String>> = Vec::new();
    for comments in comments_by_token(&lex_with_eof(source))
        .into_iter()
        .flatten()
    {
        let mut block: Vec<String> = Vec::new();
        for (marker, text) in comments {
            if marker == "///" {
                let body = text.strip_prefix("///").unwrap_or(text);
                if body.trim().is_empty() {
                    block.push("///".to_string());
                } else {
                    block.extend(body.split_whitespace().map(|w| format!("///{w}")));
                }
            } else if !block.is_empty() {
                blocks.push(std::mem::take(&mut block));
            }
        }
        if !block.is_empty() {
            blocks.push(block);
        }
    }
    blocks.sort();
    blocks
}

/// The [`MarkedComment`] marker of a blank line among the comments.
const BLANK_LINE: &str = "";

/// A comment's marker and raw text.
type MarkedComment<'a> = (&'static str, &'a str);

/// The leading and the trailing comments of each of `tokens`. The parser makes a `//` of a
/// `///` at the end of an `@expect` line, so that it does not document the declaration
/// below; it counts as one here. Any other `///` behind code is kept as it is written.
fn comments_by_token(tokens: &[Token]) -> Vec<[Vec<MarkedComment<'_>>; 2]> {
    let mut comments: Vec<[Vec<MarkedComment<'_>>; 2]> = tokens
        .iter()
        .map(|token| {
            [token.leading_trivia(), token.trailing_trivia()]
                .map(|trivia| trivia.iter().filter_map(comment_trivia).collect())
        })
        .collect();
    let expects = (0..tokens.len()).filter(|&at| *tokens[at].kind() == TokenKind::AtExpect);
    for at in expects {
        // The printer drops a `.` at the end of the line, so it makes no difference.
        let next_line = tokens[at + 1..]
            .iter()
            .position(|token| token.has_leading_newline() || token.kind().is_eof())
            .map_or(tokens.len(), |offset| at + 1 + offset);
        let period = usize::from(*tokens[next_line - 1].kind() == TokenKind::Period);
        let line = &tokens[at..next_line - period];
        if expect_line_length(line) != Some(line.len()) {
            continue;
        }
        for (marker, text) in &mut comments[next_line - 1][1] {
            if *marker == "///" {
                (*marker, *text) = ("//", &text[1..]);
            }
        }
    }
    comments
}

/// A comment trivia's marker and raw text; `None` for whitespace.
fn comment_trivia(trivia: &Trivia) -> Option<(&'static str, &str)> {
    match trivia {
        // A blank line, which ends a doc-comment block; not a comment.
        Trivia::Whitespace(ws) => (ws.matches('\n').count() > 1).then_some((BLANK_LINE, "")),
        Trivia::LineComment(s) => Some(("//", s.as_str())),
        Trivia::DocComment(s) => Some(("///", s.as_str())),
    }
}

/// Every comment in `source` in source order, as the 1-based line it starts
/// on and its [`normalise_comment`] form. [`comment_multiset_by_word`] counts
/// a `///` line as its words, so a missing `///` word has no entry here and
/// [`locate_missing`] reports no line for it.
///
/// The lexer's trivia carry no spans, so each comment is found by its text in
/// the layout around its token: leading trivia lie between the previous
/// token's end and this token's start, trailing trivia after this token's
/// end. Searching only there means a string literal that happens to hold
/// the same text is never mistaken for the comment.
fn located_comments(source: &str) -> Vec<(usize, String)> {
    let tokens = lex_with_eof(source);
    let mut out = Vec::new();
    let mut cursor = 0usize;
    // The line at `counted_to`, advanced as comments are found, so the
    // whole file is scanned for newlines once.
    let mut counted_to = 0usize;
    let mut line = 1usize;
    let mut locate = |cursor: &mut usize, limit: usize, (marker, text): MarkedComment<'_>| {
        let limit = limit.max(*cursor).min(source.len());
        let at = source
            .get(*cursor..limit)
            .and_then(|layout| layout.find(text))
            .map_or(*cursor, |offset| *cursor + offset);
        *cursor = (at + text.len()).min(source.len());
        if at > counted_to {
            line += source
                .get(counted_to..at)
                .map_or(0, |gap| gap.matches('\n').count());
            counted_to = at;
        }
        out.push((line, normalise_comment(marker, text)));
    };
    for (i, [leading, trailing]) in comments_by_token(&tokens).into_iter().enumerate() {
        let span = tokens[i].span();
        for comment in leading.into_iter().filter(|(m, _)| *m != BLANK_LINE) {
            locate(&mut cursor, span.start() as usize, comment);
        }
        cursor = cursor.max(span.end() as usize);
        let next_start = tokens
            .get(i + 1)
            .map_or(source.len(), |next| next.span().start() as usize);
        for comment in trailing.into_iter().filter(|(m, _)| *m != BLANK_LINE) {
            locate(&mut cursor, next_start, comment);
        }
    }
    out
}

/// The comments of `source` that `written`, a rewrite of it, does not hold, as
/// the 1-based line of `source` each starts on and its text, in source order.
/// Of equal comments, the later ones are the missing ones (BT-7059).
///
/// A rewrite re-wraps `///` paragraphs, so a `///` line is held when its words
/// are all among those of the `///` lines of `written`.
#[must_use]
pub fn unwritten_comments(source: &str, written: &str) -> Vec<(usize, String)> {
    let mut held: Vec<String> = located_comments(written)
        .into_iter()
        .flat_map(|(_, text)| comment_parts(&text))
        .collect();
    located_comments(source)
        .into_iter()
        .filter(|(_, text)| {
            // A line that is not wholly held takes nothing from later ones.
            let mut rest = held.clone();
            let all_held = comment_parts(text).iter().all(|part| {
                let at = rest.iter().position(|h| h == part);
                at.map(|at| rest.swap_remove(at)).is_some()
            });
            if all_held {
                held = rest;
            }
            !all_held
        })
        .collect()
}

/// What [`unwritten_comments`] matches of a [`normalise_comment`] form: each
/// word of a `///` line, else the whole comment (a blank `///` line included).
fn comment_parts(comment: &str) -> Vec<String> {
    match comment.strip_prefix("/// ") {
        Some(body) if !body.trim().is_empty() => body
            .split_whitespace()
            .map(|word| format!("/// {word}"))
            .collect(),
        _ => vec![comment.to_string()],
    }
}

/// `missing` (comment texts lost from the output) ordered by the first input
/// line holding each, and every input line holding the first of them.
fn locate_missing(source: &str, mut missing: Vec<String>) -> (Vec<String>, Vec<usize>) {
    let located = located_comments(source);
    let lines_of = |text: &str| -> Vec<usize> {
        located
            .iter()
            .filter(|(_, t)| t == text)
            .map(|(line, _)| *line)
            .collect()
    };
    missing.sort_by_key(|text| lines_of(text).first().copied().unwrap_or(usize::MAX));
    let lines = missing
        .first()
        .map(|text| lines_of(text))
        .unwrap_or_default();
    (missing, lines)
}

/// The spelling of every number literal token in `source`, without a
/// leading `-`, in sorted order.
///
/// The sign is dropped because the printer may legitimately move it between
/// tokens (a pattern's `- 5` prints as `-5`); the value, sign included, is
/// checked by the AST comparison.
pub(crate) fn number_spellings(source: &str) -> Vec<String> {
    let mut out: Vec<String> = lex_with_eof(source)
        .into_iter()
        .filter_map(|token| match token.kind() {
            TokenKind::Integer(s) | TokenKind::Float(s) => {
                Some(s.strip_prefix('-').unwrap_or(s).to_string())
            }
            _ => None,
        })
        .collect();
    out.sort();
    out
}

/// `marker` followed by the comment body with its delimiters and surrounding
/// whitespace removed. A `//` comment whose body is glued to the marker
/// (`//// banner`, [`crate::ast::comment_body_is_glued`]) keeps it glued, so
/// `//// banner` and `// // banner` differ (BT-5726).
fn normalise_comment(marker: &str, text: &str) -> String {
    let body = match marker {
        "///" => text.strip_prefix("///").unwrap_or(text),
        "//" => text.strip_prefix("//").unwrap_or(text),
        _ => text,
    };
    let mut out = String::from(marker);
    if !(marker == "//" && crate::ast::comment_body_is_glued(body)) {
        out.push(' ');
    }
    let mut first = true;
    for line in body.trim().lines() {
        if !first {
            out.push('\n');
        }
        first = false;
        out.push_str(line.trim());
    }
    out
}

/// The elements of `a` not matched by an element of `b` (both sorted).
fn multiset_difference(a: &[String], b: &[String]) -> Vec<String> {
    let mut out = Vec::new();
    let mut j = 0;
    for item in a {
        while j < b.len() && b[j] < *item {
            j += 1;
        }
        if j < b.len() && b[j] == *item {
            j += 1;
        } else {
            out.push(item.clone());
        }
    }
    out
}

/// Fields of the AST's `Debug` form that hold comments or comment layout.
/// [`ast_fingerprint`] drops them; comments are checked separately, by
/// [`comment_multiset`], because the printer may legitimately move a comment
/// between attachment points (a statement's trailing comment becomes the
/// next statement's leading one).
const COMMENT_FIELDS: &[&str] = &[
    "comments:",
    "header_comments:",
    "end_comments:",
    "doc_comment:",
    "file_leading_comments:",
    "file_trailing_comments:",
    "literal_comments:",
    "preceding_blank_line:",
];

/// A rendering of `module` that is equal for two modules exactly when they
/// are the same program: [`debug_without_layout`] with the comment fields
/// dropped too.
pub(crate) fn ast_fingerprint(module: &Module) -> String {
    debug_without_layout(module, COMMENT_FIELDS)
}

/// `value`'s `Debug` form with every span erased and every field named in
/// `dropped_fields` (each written `name:`) removed, so two trees that differ
/// only in source positions (and in those fields) render alike.
///
/// One left-to-right scan over the compact `{:?}` form: string and char
/// literals are copied through untouched, `Span { start: .., end: .. }`
/// becomes `Span` whatever field holds it (`span`, `key_span`, a tuple
/// position), and a dropped field is removed with its whole value by
/// bracket matching. This is the one span-eraser:
/// `test_helpers::test_support::without_spans` delegates here.
pub(crate) fn debug_without_layout(
    value: &impl std::fmt::Debug,
    dropped_fields: &[&str],
) -> String {
    const SPAN: &str = "Span { start: ";
    let debug = format!("{value:?}");
    let mut out = String::with_capacity(debug.len());
    let mut rest = debug.as_str();
    while let Some(c) = rest.chars().next() {
        if c == '"' || c == '\'' {
            let len = quoted_len(rest, c);
            out.push_str(&rest[..len]);
            rest = &rest[len..];
            continue;
        }
        if rest.starts_with(SPAN) {
            out.push_str("Span");
            let close = rest.find('}').map_or(rest.len(), |i| i + 1);
            rest = &rest[close..];
            continue;
        }
        let at_field_start = out.ends_with("{ ") || out.ends_with(", ");
        if at_field_start
            && let Some(field) = dropped_fields.iter().find(|f| {
                rest.strip_prefix(**f)
                    .is_some_and(|after| after.starts_with(' '))
            })
        {
            let value_start = field.len() + 1;
            let value_len = value_len(&rest[value_start..]);
            rest = &rest[value_start + value_len..];
            if let Some(after) = rest.strip_prefix(", ") {
                // More fields follow: the `{ ` / `, ` already written leads
                // into the next one.
                rest = after;
            } else {
                // The dropped field was the last: take back its separator.
                out.truncate(out.len() - 2);
            }
            continue;
        }
        out.push(c);
        rest = &rest[c.len_utf8()..];
    }
    out
}

/// The byte length of the `Debug` string or char literal at the start of
/// `s`, opened by `quote`, including both quotes.
fn quoted_len(s: &str, quote: char) -> usize {
    let mut escaped = false;
    for (i, c) in s.char_indices().skip(1) {
        if escaped {
            escaped = false;
        } else if c == '\\' {
            escaped = true;
        } else if c == quote {
            return i + 1;
        }
    }
    s.len()
}

/// One entry per declaration that can carry a doc comment, in tree order: its
/// `doc_comment` with each run of whitespace collapsed to one space (a run
/// with two or more line breaks, a paragraph break, to `\u{b6}`), or an empty
/// string when it has none. Reflow only moves line breaks, so this is equal
/// before and after formatting exactly when each doc comment stayed on its
/// declaration with its words in order; [`COMMENT_FIELDS`] drops the field
/// from [`ast_fingerprint`], so this is the check that ties a doc to its
/// declaration.
pub(crate) fn doc_comments_by_declaration(module: &Module) -> Vec<String> {
    let mut out: Vec<String> = Vec::new();
    let mut add =
        |doc: &Option<String>| out.push(doc.as_deref().map(normalise_doc).unwrap_or_default());
    for class in &module.classes {
        add(&class.doc_comment);
        class.state.iter().for_each(|d| add(&d.doc_comment));
        class.methods.iter().for_each(|m| add(&m.doc_comment));
        class.class_methods.iter().for_each(|m| add(&m.doc_comment));
    }
    for method in &module.method_definitions {
        add(&method.method.doc_comment);
    }
    for protocol in &module.protocols {
        add(&protocol.doc_comment);
        protocol
            .method_signatures
            .iter()
            .for_each(|m| add(&m.doc_comment));
        protocol
            .class_method_signatures
            .iter()
            .for_each(|m| add(&m.doc_comment));
        protocol
            .provided_methods
            .iter()
            .for_each(|m| add(&m.doc_comment));
    }
    for alias in &module.type_aliases {
        add(&alias.doc_comment);
    }
    for native in &module.native_declarations {
        add(&native.doc_comment);
        native
            .method_signatures
            .iter()
            .for_each(|m| add(&m.doc_comment));
    }
    out
}

/// `doc` with each whitespace run collapsed (see [`doc_comments_by_declaration`]).
fn normalise_doc(doc: &str) -> String {
    let mut out = String::with_capacity(doc.len());
    let mut run = String::new();
    for c in doc.chars() {
        if c.is_whitespace() {
            run.push(c);
            continue;
        }
        if !run.is_empty() && !out.is_empty() {
            out.push(if run.matches('\n').count() >= 2 {
                '\u{b6}'
            } else {
                ' '
            });
        }
        run.clear();
        out.push(c);
    }
    out
}

/// The byte length of the `Debug` value at the start of `s`: up to the first
/// `,` or closing bracket at nesting depth zero.
fn value_len(s: &str) -> usize {
    let mut depth = 0usize;
    let mut i = 0;
    while let Some(c) = s[i..].chars().next() {
        match c {
            '"' | '\'' => {
                i += quoted_len(&s[i..], c);
                continue;
            }
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' | ',' if depth == 0 => return i,
            ')' | ']' | '}' => depth -= 1,
            _ => {}
        }
        i += c.len_utf8();
    }
    s.len()
}
