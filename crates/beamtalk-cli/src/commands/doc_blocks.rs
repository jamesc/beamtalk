// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk code blocks in documentation: extraction, the not-run marker, and
//! splitting a block into evaluable units (BT-6175).
//!
//! **DDD Context:** CLI / Test System
//!
//! One definition of "a documented example" serves every doc surface that is
//! run as a test. `beamtalk test-docs` uses it for Markdown pages and, with
//! `--doc-comments`, for the stdlib `///` examples (BT-6176): the same
//! [`extract_blocks`], [`SkipMarker`] and [`parse_units`], with a leading `///`
//! or `//!` removed from every line first ([`Source::DocComments`]). In a doc
//! comment the marker is `/// <!-- btskip: reason -->` on the line before the
//! fence.
//!
//! ## What a block is
//!
//! A ` ```beamtalk ` fence is a block. **An unmarked block is run.** Put a
//! marker on the line before the fence to exclude it:
//!
//! ```markdown
//! <!-- btskip: needs a second node -->
//! ```
//!
//! The reason after the colon is required and is printed with the not-run
//! count; a marker without one is an error, so a block can never be silenced
//! without saying why. The marker is the only way to exclude a block.
//!
//! ## Assertions
//!
//! Within a block, an expression's result is checked by a `// =>` line after
//! it, or at the end of its own line. The expected text is the REPL's display
//! of the value (`#(1, 2, 3)`, `"abc"`, `#sym`), compared exactly. `_` is a
//! wildcard (see [`beamtalk_cli::assertion_pattern`]). `// => ERROR: text`
//! asserts the expression fails and its error message (a runtime error or a
//! compile diagnostic) contains `text`, or that its error kind is `text`.
//! An expression with no `// =>` is still run; it only has to succeed.

use crate::commands::util::find_assertion_marker_pos;
use beamtalk_core::source_analysis::{entry_line, is_input_complete, leaves_string_open};
use miette::Result;

/// The tag that introduces a not-run reason inside the marker comment.
const SKIP_TAG: &str = "btskip";

/// A parsed not-run marker.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct SkipMarker {
    /// Why the block is not run. Empty only for a malformed marker.
    pub reason: String,
}

impl SkipMarker {
    /// Parse a marker from one line of text (`<!-- btskip: reason -->`), with a
    /// leading `///` / `//!` for doc comments. `None` if the line is not a marker.
    pub(crate) fn parse(line: &str, source: Source) -> Option<Self> {
        let text = strip_doc_prefix(line, source);
        let inner = text.strip_prefix("<!--")?.strip_suffix("-->")?.trim();
        let rest = inner.strip_prefix(SKIP_TAG)?;
        let reason = rest.strip_prefix(':').unwrap_or("").trim();
        if !rest.is_empty() && !rest.starts_with(':') {
            return None; // `btskipper`, not our tag
        }
        Some(Self {
            reason: reason.to_string(),
        })
    }
}

/// Where blocks live: a Markdown page, or `///` / `//!` doc comments in source.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Source {
    /// A Markdown page: lines are taken as written, so a `///` example shown
    /// inside a ` ```text ` fence is not mistaken for a block.
    Markdown,
    /// Doc comments in a `.bt` file: every line carries a `///` or `//!` prefix
    /// that is removed first (BT-6176). A line without the prefix ends the
    /// comment, so a fence still open there is unterminated.
    DocComments,
}

/// Strip surrounding whitespace and, for doc comments, one leading `///` or `//!` prefix.
fn strip_doc_prefix(line: &str, source: Source) -> &str {
    let t = line.trim();
    if source == Source::Markdown {
        return t;
    }
    t.strip_prefix("///")
        .or_else(|| t.strip_prefix("//!"))
        .map_or(t, str::trim)
}

/// One ` ```beamtalk ` fence.
#[derive(Debug, Clone)]
pub(crate) struct DocBlock {
    /// 1-based line of the first code line (the line after the fence).
    pub first_line: usize,
    /// The block's text, doc-comment prefixes removed, one `\n` per line.
    pub text: String,
    /// `Some` when a not-run marker precedes the fence.
    pub skip: Option<SkipMarker>,
}

fn is_beamtalk_fence(line: &str, source: Source) -> bool {
    let t = strip_doc_prefix(line, source);
    t == "```beamtalk" || t == "``` beamtalk"
}

/// `true` when `line` is a `///` or `//!` doc-comment line.
fn is_doc_line(line: &str) -> bool {
    let t = line.trim_start();
    t.starts_with("///") || t.starts_with("//!")
}

/// Extract every ` ```beamtalk ` block of `content`, with its not-run marker.
///
/// The marker is the last non-blank line before the fence. A fence that is
/// never closed (end of file, or for doc comments the end of the comment) is an
/// error naming `file` and the fence's line, so a stray fence can never silently
/// drop an example.
pub(crate) fn extract_blocks(content: &str, source: Source, file: &str) -> Result<Vec<DocBlock>> {
    let mut blocks = Vec::new();
    let mut current: Option<DocBlock> = None;
    let mut prev_nonblank = "";
    for (idx, line) in content.lines().enumerate() {
        if source == Source::DocComments
            && current.is_some()
            && !is_doc_line(line)
            && !line.trim().is_empty()
        {
            break; // the comment ended inside the fence: reported below
        }
        let stripped = strip_doc_prefix(line, source);
        if let Some(block) = current.as_mut() {
            if stripped.starts_with("```") {
                blocks.extend(current.take());
            } else {
                block.text.push_str(stripped_code_line(line, source));
                block.text.push('\n');
            }
        } else if (source == Source::Markdown || is_doc_line(line))
            && is_beamtalk_fence(line, source)
        {
            current = Some(DocBlock {
                first_line: idx + 2,
                text: String::new(),
                skip: SkipMarker::parse(prev_nonblank, source),
            });
        }
        if !line.trim().is_empty() {
            prev_nonblank = line;
        }
    }
    if let Some(open) = current {
        miette::bail!(
            "{file}:{}: unterminated ```beamtalk fence: the closing ``` is missing, so the block \
             would be silently dropped",
            open.first_line - 1
        );
    }
    Ok(blocks)
}

/// A code line inside a block, minus a `/// ` doc-comment prefix for doc comments.
fn stripped_code_line(line: &str, source: Source) -> &str {
    if source == Source::Markdown {
        return line;
    }
    let t = line.trim_start();
    if let Some(rest) = t.strip_prefix("///").or_else(|| t.strip_prefix("//!")) {
        rest.strip_prefix(' ').unwrap_or(rest)
    } else {
        line
    }
}

/// What an expression's `// =>` line expects.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Expect {
    /// No assertion: the expression is run and must succeed.
    Runs,
    /// The REPL display of the value, exactly (or a `_` pattern).
    Value(String),
    /// The expression fails; the error message contains this text, or the
    /// error kind equals it.
    Error(String),
}

/// One evaluable unit: an expression, or a whole class/method definition.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Unit {
    /// 1-based line in the file where the unit starts.
    pub line: usize,
    /// The source to evaluate.
    pub source: String,
    /// What to check about the result.
    pub expect: Expect,
}

/// Cut a trailing `// comment` (a `//` after whitespace, outside a string literal) off an
/// assertion, so an example can annotate its expected value:
/// `x size  // => 3  // graphemes, not bytes`.
fn strip_trailing_comment(text: &str) -> &str {
    let bytes = text.as_bytes();
    let mut in_string = false;
    let mut i = 0;
    while i < bytes.len() {
        match bytes[i] {
            b'\\' if in_string => i += 1,
            b'"' => in_string = !in_string,
            b'/' if !in_string
                && bytes.get(i + 1) == Some(&b'/')
                && (i == 0 || bytes[i - 1].is_ascii_whitespace()) =>
            {
                return text[..i].trim_end();
            }
            _ => {}
        }
        i += 1;
    }
    text
}

fn parse_expect(text: &str) -> Expect {
    let text = strip_trailing_comment(text.trim());
    match text.strip_prefix("ERROR:") {
        Some(rest) => Expect::Error(rest.trim().to_string()),
        None => Expect::Value(text.to_string()),
    }
}

/// `true` for a column-0 line that opens a definition spanning several lines.
fn is_definition_start(line: &str) -> bool {
    if line.is_empty() || line.starts_with(char::is_whitespace) || line.starts_with("//") {
        return false;
    }
    if line.contains(" subclass: ") || line.starts_with("Protocol define:") {
        return true;
    }
    // `Counter >> increment =>` and `Counter class >> make =>`
    let mut words = line.split_whitespace();
    let first = words.next().unwrap_or("");
    let starts_upper = first.chars().next().is_some_and(char::is_uppercase);
    let second = words.next().unwrap_or("");
    starts_upper && (second == ">>" || (second == "class" && words.next() == Some(">>")))
}

/// Split `block` into units.
///
/// An expression runs until [`is_input_complete`] says it is whole, so a
/// multi-line block literal or cascade is one unit. A definition runs to the
/// next column-0 line that is neither blank nor a comment.
pub(crate) fn parse_units(block: &DocBlock) -> Vec<Unit> {
    let lines: Vec<&str> = block.text.lines().collect();
    let line_no = |i: usize| block.first_line + i;
    let mut units = Vec::new();
    let mut i = 0;
    while i < lines.len() {
        let line = lines[i];
        let t = line.trim();
        if t.is_empty() || (t.starts_with("//") && !t.starts_with("// =>")) {
            i += 1;
            continue;
        }
        if t.starts_with("// =>") {
            i += 1; // orphan: the tail of an assertion we do not model
            continue;
        }
        let start = i;
        let mut expect = Expect::Runs;
        let source;
        if is_definition_start(line) {
            let mut end = i + 1;
            while end < lines.len() {
                let l = lines[end];
                let lt = l.trim();
                let continues = lt.is_empty()
                    || l.starts_with(char::is_whitespace)
                    || (lt.starts_with("//") && !lt.starts_with("// =>"));
                if !continues {
                    break;
                }
                end += 1;
            }
            // Trailing blank/comment lines belong to the gap, not the definition.
            let mut last = end;
            while last > i + 1 {
                let lt = lines[last - 1].trim();
                if lt.is_empty() || lt.starts_with("//") {
                    last -= 1;
                } else {
                    break;
                }
            }
            source = lines[i..last].join("\n");
            i = last;
        } else {
            let mut expr_lines: Vec<String> = Vec::new();
            loop {
                let raw = lines[i];
                let (code, inline) = match find_assertion_marker_pos(raw) {
                    Some(pos) if !raw.trim_start().starts_with("//") => {
                        (&raw[..pos], Some(&raw[pos + "// =>".len()..]))
                    }
                    _ => (raw, None),
                };
                let so_far = expr_lines.join("\n");
                expr_lines.push(entry_line(&so_far, code.trim_end()).to_string());
                i += 1;
                if let Some(text) = inline {
                    expect = parse_expect(text);
                    break;
                }
                let joined = expr_lines.join("\n");
                // `|>` stages are continuation lines in a file, though each prefix is whole.
                let pipeline_next = lines.get(i).is_some_and(|l| l.trim().starts_with("|>"));
                if (is_input_complete(&joined) && !pipeline_next) || i >= lines.len() {
                    break;
                }
                let next = lines[i].trim();
                let open = leaves_string_open(&joined);
                if next.starts_with("// =>")
                    || (!open && !pipeline_next && (next.is_empty() || next.starts_with("//")))
                {
                    break;
                }
            }
            source = expr_lines.join("\n");
        }
        if expect == Expect::Runs
            && i < lines.len()
            && let Some(rest) = lines[i].trim().strip_prefix("// =>")
        {
            expect = parse_expect(rest);
            i += 1;
        }
        units.push(Unit {
            line: line_no(start),
            source,
            expect,
        });
    }
    units
}

#[cfg(test)]
mod tests {
    use super::*;

    fn block(text: &str) -> DocBlock {
        DocBlock {
            first_line: 1,
            text: text.to_string(),
            skip: None,
        }
    }

    #[test]
    fn marker_needs_a_reason_to_be_well_formed() {
        let m =
            SkipMarker::parse("<!-- btskip: needs a second node -->", Source::Markdown).unwrap();
        assert_eq!(m.reason, "needs a second node");
        assert_eq!(
            SkipMarker::parse("<!-- btskip -->", Source::Markdown)
                .unwrap()
                .reason,
            ""
        );
        assert!(SkipMarker::parse("<!-- btskipper: x -->", Source::Markdown).is_none());
        assert!(SkipMarker::parse("plain text", Source::Markdown).is_none());
    }

    #[test]
    fn marker_accepts_doc_comment_prefix() {
        let m =
            SkipMarker::parse("/// <!-- btskip: illustrative -->", Source::DocComments).unwrap();
        assert_eq!(m.reason, "illustrative");
    }

    #[test]
    fn extract_blocks_attaches_the_marker_to_the_next_fence() {
        let md = "<!-- btskip: why -->\n\n```beamtalk\n1\n```\n\n```beamtalk\n2\n```\n";
        let blocks = extract_blocks(md, Source::Markdown, "t.md").unwrap();
        assert_eq!(blocks.len(), 2);
        assert_eq!(blocks[0].skip.as_ref().unwrap().reason, "why");
        assert!(blocks[1].skip.is_none());
        assert_eq!(blocks[1].first_line, 8);
    }

    #[test]
    fn extract_blocks_ignores_other_languages() {
        assert!(
            extract_blocks("```erlang\nfoo.\n```\n", Source::Markdown, "t.md")
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn extract_blocks_strips_doc_comment_prefix() {
        let src = "/// ```beamtalk\n/// 1 + 1  // => 2\n/// ```\n";
        let blocks = extract_blocks(src, Source::DocComments, "t.bt").unwrap();
        assert_eq!(blocks[0].text, "1 + 1  // => 2\n");
    }

    #[test]
    fn extract_blocks_in_markdown_ignores_a_doc_comment_example_in_a_text_fence() {
        let md = "```text\n/// ```beamtalk\n/// 1 + 1  // => 2\n/// ```\n```\n";
        assert!(
            extract_blocks(md, Source::Markdown, "t.md")
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn unterminated_fence_is_an_error_naming_file_and_line() {
        let err = extract_blocks("text\n```beamtalk\n1 + 1\n", Source::Markdown, "p.md")
            .unwrap_err()
            .to_string();
        assert!(err.contains("p.md:2"), "{err}");
        assert!(err.contains("unterminated"), "{err}");
    }

    #[test]
    fn doc_comment_fence_open_at_the_end_of_the_comment_is_an_error() {
        let src = "/// ```beamtalk\n/// 1 + 1  // => 2\nObject subclass: Foo\n/// ```\n";
        let err = extract_blocks(src, Source::DocComments, "foo.bt")
            .unwrap_err()
            .to_string();
        assert!(err.contains("foo.bt:1"), "{err}");
    }

    #[test]
    fn doc_comment_mode_ignores_a_fence_outside_a_doc_comment() {
        let src = "// ```beamtalk\n// 1\n// ```\n";
        assert!(
            extract_blocks(src, Source::DocComments, "t.bt")
                .unwrap()
                .is_empty()
        );
    }

    #[test]
    fn doc_comment_marker_precedes_the_fence() {
        let src = "  /// <!-- btskip: BUG: x -->\n  /// ```beamtalk\n  /// 1  // => 2\n  /// ```\n";
        let b = extract_blocks(src, Source::DocComments, "t.bt").unwrap();
        assert_eq!(b[0].skip.as_ref().unwrap().reason, "BUG: x");
        assert_eq!(b[0].first_line, 3);
    }

    #[test]
    fn units_inline_and_next_line_assertions() {
        let units = parse_units(&block("1 + 1  // => 2\n3 + 4\n// => 7\nx := 5\n"));
        assert_eq!(units.len(), 3);
        assert_eq!(units[0].expect, Expect::Value("2".into()));
        assert_eq!(units[0].source, "1 + 1");
        assert_eq!(units[1].expect, Expect::Value("7".into()));
        assert_eq!(units[2].expect, Expect::Runs);
        assert_eq!(units[2].line, 4);
    }

    #[test]
    fn units_error_assertion() {
        let units = parse_units(&block("1 / 0\n// => ERROR: badarith\n"));
        assert_eq!(units[0].expect, Expect::Error("badarith".into()));
    }

    #[test]
    fn units_assertion_may_carry_a_trailing_comment() {
        let units = parse_units(&block(
            "\"世界\" length  // => 2  // graphemes, not bytes\n\"a // b\"\n// => \"a // b\"  // quoted slashes stay\n",
        ));
        assert_eq!(units[0].expect, Expect::Value("2".into()));
        assert_eq!(units[1].expect, Expect::Value("\"a // b\"".into()));
    }

    #[test]
    fn units_pipeline_stages_continue_the_expression() {
        let units = parse_units(&block(
            "#(1, 2) select: [:x | x > 0]\n  |> collect: [:x | x * 2]  // => #(2, 4)\n",
        ));
        assert_eq!(units.len(), 1);
        assert!(units[0].source.contains("|> collect:"));
        assert_eq!(units[0].expect, Expect::Value("#(2, 4)".into()));
    }

    #[test]
    fn units_multiline_expression_is_one_unit() {
        let units = parse_units(&block(
            "#(1, 2) collect: [:x |\n  x * 2\n]\n// => #(2, 4)\n",
        ));
        assert_eq!(units.len(), 1);
        assert_eq!(units[0].expect, Expect::Value("#(2, 4)".into()));
        assert!(units[0].source.contains("x * 2"));
    }

    #[test]
    fn units_class_definition_is_one_unit_and_keeps_blank_lines() {
        let src = "Object subclass: Foo\n  bar => 1\n\n  baz => 2\n\nFoo new bar  // => 1\n";
        let units = parse_units(&block(src));
        assert_eq!(units.len(), 2);
        assert!(units[0].source.starts_with("Object subclass: Foo"));
        assert!(units[0].source.contains("baz => 2"));
        assert_eq!(units[1].source, "Foo new bar");
    }

    #[test]
    fn units_method_definition_is_a_definition() {
        let src = "Counter >> increment =>\n  self.n := self.n + 1\n";
        let units = parse_units(&block(src));
        assert_eq!(units.len(), 1);
        assert!(units[0].source.contains("self.n"));
    }

    #[test]
    fn units_marker_in_string_is_not_an_assertion() {
        let units = parse_units(&block("\"a // => b\"  // => \"a // => b\"\n"));
        assert_eq!(units[0].source, "\"a // => b\"");
    }
}
