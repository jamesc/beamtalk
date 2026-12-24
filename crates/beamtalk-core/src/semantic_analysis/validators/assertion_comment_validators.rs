// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Warn on a `// =>` comment inside a method of a `TestCase` subclass.
//!
//! **DDD Context:** Compilation
//!
//! `// =>` is an assertion in expression tests (`.btscript` files and doc
//! examples). In a `TestCase` method it is an ordinary comment, so a test that
//! relies on it asserts nothing and passes.
//!
//! This scans the source text rather than the AST: a `Comment::span` is stamped
//! with the following node's span, not the comment's own (see
//! [`crate::near_miss_divider`]).

use crate::ast::{MethodDefinition, Module};
use crate::semantic_analysis::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span, lex_with_eof};

/// Appends a warning for each `// =>` comment written inside a method of a
/// `TestCase` subclass.
///
/// "Inside" means after the method's header and before its last token, on the
/// line of its last token, or on a following line indented more than the line
/// the header is on (a `// => 3` on its own line after the last statement).
/// A comment set off by a blank line and followed by no further indented code
/// is a top-level note, however it is indented.
pub fn check_testcase_assertion_comments(
    module: &Module,
    source: &str,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let methods: Vec<&MethodDefinition> = module
        .methods_with_owner()
        .filter(|(class_name, _, _)| hierarchy.is_testcase_subclass(class_name))
        .map(|(_, _, method)| method)
        .collect();
    if methods.is_empty() {
        return;
    }
    for comment in assertion_comments(source) {
        if methods
            .iter()
            .any(|method| is_inside(source, method.span, comment))
        {
            diagnostics.push(
                Diagnostic::warning(
                    "`// =>` is not checked inside a TestCase method: it is an ordinary comment \
                     here, so it asserts nothing",
                    comment,
                )
                .with_hint(
                    "Assert with `self assert: actual equals: expected`; `// =>` is only checked \
                     in .btscript files and doc examples",
                )
                .with_category(DiagnosticCategory::Lint),
            );
        }
    }
}

/// Spans of every `//` (not `///`) comment whose text starts with `=>`.
///
/// Lexer trivia carries no offsets, so the positions come from the source.
/// Only the gaps between tokens are searched, so a `//` inside a string is never
/// read as a comment. A gap holds whitespace, comments and the `{` and `}` of a
/// string interpolation.
fn assertion_comments(source: &str) -> Vec<Span> {
    let mut found = Vec::new();
    let mut gap_start = 0;
    for token in lex_with_eof(source) {
        let span = token.span();
        let gap_end = span.start() as usize;
        if let Some(gap) = source.get(gap_start..gap_end) {
            let mut line_start = gap_start;
            for line in gap.split_inclusive('\n') {
                if let Some(at) = line.find("//") {
                    let comment = line[at..].trim_end();
                    if !comment.starts_with("///") && comment[2..].trim_start().starts_with("=>") {
                        let start = line_start + at;
                        found.push(Span::from(start..start + comment.len()));
                    }
                }
                line_start += line.len();
            }
        }
        gap_start = gap_start.max(span.end() as usize);
    }
    found
}

/// Whether `comment` belongs to the method spanning `method`.
fn is_inside(source: &str, method: Span, comment: Span) -> bool {
    let start = method.start() as usize;
    let end = code_end(source, method);
    let at = comment.start() as usize;
    if at < start {
        return false;
    }
    if at < end {
        return true;
    }
    let Some(between) = source.get(end..at) else {
        return false;
    };
    // On the line of the method's last token.
    if !between.contains('\n') {
        return true;
    }
    // Nothing but comments and blank lines since the method ended, and the
    // comment is indented into the method's body.
    let only_trivia = between
        .lines()
        .skip(1)
        .all(|line| line.trim().is_empty() || line.trim_start().starts_with("//"));
    // The header line's indentation, not the span's column: the span of a
    // standalone `Foo >> bar` method need not start its line.
    only_trivia
        && column(source, at) > indentation(source, start)
        && !is_top_level_note(source, between, comment)
}

/// The end of the last token of `method`. Its span also covers the comments on
/// the lines after that, which are judged here by where they stand.
fn code_end(source: &str, method: Span) -> usize {
    let text = source.get(method.as_range()).unwrap_or_default();
    let last = lex_with_eof(text)
        .iter()
        .rfind(|token| !token.kind().is_eof())
        .map_or(0, |token| token.span().end() as usize);
    method.start() as usize + last
}

/// Whether `comment`, after `between` (the text since a method's last token),
/// is a note about the file rather than the method: a blank line sets it off,
/// and the next code is not indented.
fn is_top_level_note(source: &str, between: &str, comment: Span) -> bool {
    let lines: Vec<&str> = between.split('\n').collect();
    // The first piece ends the method's line, the last indents the comment's.
    let set_off = lines
        .get(1..lines.len().saturating_sub(1))
        .is_some_and(|full| full.iter().any(|line| line.trim().is_empty()));
    set_off
        && source
            .get(comment.end() as usize..)
            .unwrap_or_default()
            .lines()
            .skip(1)
            .find(|line| !line.trim().is_empty() && !line.trim_start().starts_with("//"))
            .is_none_or(|line| !line.starts_with([' ', '\t']))
}

/// Leading whitespace, in bytes, of the line holding `offset`.
fn indentation(source: &str, offset: usize) -> usize {
    let line = &source[offset - column(source, offset)..];
    line.len() - line.trim_start_matches([' ', '\t']).len()
}

/// Byte offset of `offset` from the start of its line.
fn column(source: &str, offset: usize) -> usize {
    offset
        - source[..offset]
            .rfind('\n')
            .map_or(0, |newline| newline + 1)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::{Severity, parse};

    fn check(source: &str) -> Vec<Diagnostic> {
        let (module, _) = parse(lex_with_eof(source));
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_testcase_assertion_comments(&module, source, &hierarchy, &mut diagnostics);
        diagnostics
    }

    fn flagged_lines(source: &str) -> Vec<usize> {
        check(source)
            .iter()
            .map(|d| source[..d.span.start() as usize].matches('\n').count() + 1)
            .collect()
    }

    #[test]
    fn trailing_assertion_comment_in_test_method_warns() {
        let source = "TestCase subclass: FooTest\n  testFoo =>\n    1 + 2 // => 3\n";
        let diagnostics = check(source);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert_eq!(diagnostics[0].category, Some(DiagnosticCategory::Lint));
        assert_eq!(&source[diagnostics[0].span.as_range()], "// => 3");
    }

    #[test]
    fn assertion_comment_on_its_own_line_warns() {
        // Between statements, and dangling after the last one (at the end of
        // the file, and before another method).
        let source = "TestCase subclass: FooTest\n  testA =>\n    1 + 2\n    // => 3\n    \
                      self assert: true\n  testB =>\n    2\n    //=> _\n\n  testC =>\n    3\n    // => 3\n";
        assert_eq!(flagged_lines(source), vec![4, 8, 12]);
    }

    #[test]
    fn indirect_subclass_standalone_and_one_line_methods_warn() {
        let source = "TestCase subclass: Base\n\nBase subclass: FooTest\n  testA => 1 // => 1\n\n\
                      FooTest >> testB => 2 // => 2\n";
        assert_eq!(flagged_lines(source), vec![4, 6]);
    }

    #[test]
    fn own_line_comment_after_standalone_method_warns() {
        let source = "TestCase subclass: FooTest\n\nFooTest >> testB =>\n    2\n    // => 2\n\n\
                      // => at the left margin belongs to no method\n";
        assert_eq!(flagged_lines(source), vec![5]);
    }

    #[test]
    fn an_indented_note_set_off_before_the_next_declaration_is_silent() {
        let source = "TestCase subclass: FooTest\n  testA =>\n    1\n\n    // => about Bar\n\n\
                      Object subclass: Bar\n  foo => 1\n";
        assert!(check(source).is_empty(), "{:?}", check(source));
        let at_end = "TestCase subclass: FooTest\n  testA =>\n    1\n\n   // => the end\n";
        assert!(check(at_end).is_empty(), "{:?}", check(at_end));
    }

    #[test]
    fn a_comment_glued_to_the_method_or_before_more_of_the_class_still_warns() {
        let glued =
            "TestCase subclass: FooTest\n  testA =>\n    1\n    // => 1\n\nObject subclass: Bar\n";
        assert_eq!(flagged_lines(glued), vec![4]);
        let more = "TestCase subclass: FooTest\n  testA =>\n    1\n\n    // => 1\n  testB => 2\n";
        assert_eq!(flagged_lines(more), vec![5]);
    }

    #[test]
    fn doc_comments_strings_and_other_classes_are_silent() {
        let source = "/// ```beamtalk\n/// 1 + 2 // => 3\n/// ```\nTestCase subclass: FooTest\n  \
                      /// 1 // => 1\n  testA =>\n    self assert: \"// => 3\" equals: \"x\"\n    \
                      // the arrow => is prose here\n\n  // => between methods\n  testB => \
                      self assert: true\n\nObject subclass: Bar\n  foo => 1 // => 1\n";
        assert!(check(source).is_empty(), "{:?}", check(source));
    }
}
