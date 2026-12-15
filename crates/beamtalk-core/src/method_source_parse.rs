// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one parse of a bare method's source text.
//!
//! **DDD Context:** Compilation (shared leaf below Language Service and Code
//! Generation)
//!
//! A bare method definition (`CompiledMethod source`, a slice resolved by
//! `resolve_method_span`) is not a valid top-level form, so every per-method
//! source query wraps it in a synthetic class header before lexing and
//! parsing, then translates positions back to the input's coordinates by
//! subtracting the header. [`ParsedMethodSource::parse`] is that wrap, lex,
//! parse and the coordinate translation, once; the sends, class-reference,
//! FFI, announce and field-access queries all call it.
//!
//! The parse diagnostics are kept ([`ParsedMethodSource::has_errors`]). A
//! query that only reads (find-references, senders-of) may treat a method that
//! does not parse as having no hits; a query that drives a rewrite must not,
//! because a method it cannot read may still hold the text being rewritten.

use crate::ast::Module;
use crate::source_analysis::{Diagnostic, Severity, Span, lex_with_eof, parse};

/// The synthetic class a method's text is parsed inside.
///
/// The name cannot collide with a user or stdlib class, so the wrapper never
/// contributes a reference of its own.
pub const METHOD_SCOPE_CLASS: &str = "__SyntheticMethodScope";

/// The text put before a method's source so a bare method parses as a class
/// member. Two lines, which [`METHOD_SCOPE_PREFIX_LINES`] counts.
///
/// The second line is a state declaration so the class header is closed
/// before the method begins: without it a method whose selector is `native:`
/// `shapeVersion:` or `handleScope:` reads as a class header clause (BT-6253).
pub const METHOD_SCOPE_PREFIX: &str =
    "Object subclass: __SyntheticMethodScope\n  state: __scope = nil\n";

/// Lines [`METHOD_SCOPE_PREFIX`] adds ahead of the method's own first line.
pub const METHOD_SCOPE_PREFIX_LINES: u32 = 2;

/// A method's source text, wrapped and parsed.
#[derive(Debug)]
pub struct ParsedMethodSource {
    /// `METHOD_SCOPE_PREFIX` followed by the method source. Spans and lines in
    /// `module` index into this text.
    pub wrapped: String,
    /// The parsed wrapper. Tolerant: sub-trees that parsed still appear when
    /// there are errors.
    pub module: Module,
    /// The parser's diagnostics for `wrapped`.
    pub diagnostics: Vec<Diagnostic>,
}

impl ParsedMethodSource {
    /// Wrap, lex and parse `method_source`.
    #[must_use]
    pub fn parse(method_source: &str) -> Self {
        let wrapped = format!("{METHOD_SCOPE_PREFIX}{method_source}");
        let (module, diagnostics) = parse(lex_with_eof(&wrapped));
        Self {
            wrapped,
            module,
            diagnostics,
        }
    }

    /// Whether the method text failed to parse cleanly: some diagnostic is an
    /// error, so the tree may be missing parts of the method.
    #[must_use]
    pub fn has_errors(&self) -> bool {
        self.diagnostics
            .iter()
            .any(|d| d.severity == Severity::Error)
    }

    /// The first error message, for reporting why a method could not be read.
    #[must_use]
    pub fn first_error(&self) -> Option<&str> {
        self.diagnostics
            .iter()
            .find(|d| d.severity == Severity::Error)
            .map(|d| d.message.as_str())
    }

    /// Byte length of the wrapper prefix.
    #[must_use]
    pub fn prefix_len() -> u32 {
        u32::try_from(METHOD_SCOPE_PREFIX.len()).unwrap_or(u32::MAX)
    }

    /// A byte offset of `wrapped` as a byte offset of the method source, or
    /// `None` when it lies inside the synthetic prefix.
    #[must_use]
    pub fn input_offset(offset: u32) -> Option<u32> {
        offset.checked_sub(Self::prefix_len())
    }

    /// A 1-based line of `wrapped` as a 1-based line of the method source,
    /// clamped to the method's first line.
    #[must_use]
    pub fn input_line(wrapped_line: u32) -> u32 {
        wrapped_line
            .saturating_sub(METHOD_SCOPE_PREFIX_LINES)
            .max(1)
    }

    /// A span of `wrapped` as a span of the method source.
    #[must_use]
    pub fn input_span(span: Span) -> Span {
        let prefix = Self::prefix_len();
        Span::new(
            span.start().saturating_sub(prefix),
            span.end().saturating_sub(prefix),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn clean_method_has_no_errors() {
        let parsed = ParsedMethodSource::parse("foo => 1");
        assert!(!parsed.has_errors(), "{:?}", parsed.diagnostics);
        assert_eq!(parsed.first_error(), None);
    }

    #[test]
    fn broken_method_reports_an_error() {
        let parsed = ParsedMethodSource::parse("foo => (1 +");
        assert!(parsed.has_errors());
        assert!(parsed.first_error().is_some());
    }

    #[test]
    fn header_clause_selectors_parse_as_methods() {
        for source in [
            "native: x => x foo: Counter",
            "shapeVersion: x => x bar: Counter",
            "handleScope: x => x baz: Counter",
        ] {
            let parsed = ParsedMethodSource::parse(source);
            assert!(!parsed.has_errors(), "{source}: {:?}", parsed.diagnostics);
            let class = &parsed.module.classes[0];
            assert!(class.backing_module.is_none(), "{source}");
            assert!(class.shape_version.is_none(), "{source}");
            assert_eq!(class.methods.len(), 1, "{source}");
        }
    }

    #[test]
    fn prefix_is_two_lines_and_names_the_scope_class() {
        assert_eq!(
            METHOD_SCOPE_PREFIX.matches('\n').count(),
            usize::try_from(METHOD_SCOPE_PREFIX_LINES).unwrap()
        );
        assert!(METHOD_SCOPE_PREFIX.contains(METHOD_SCOPE_CLASS));
    }

    #[test]
    fn coordinates_translate_back_to_the_input() {
        assert_eq!(ParsedMethodSource::input_line(1), 1);
        assert_eq!(ParsedMethodSource::input_offset(0), None);
        assert_eq!(
            ParsedMethodSource::input_offset(ParsedMethodSource::prefix_len() + 3),
            Some(3)
        );
        assert_eq!(
            ParsedMethodSource::input_line(METHOD_SCOPE_PREFIX_LINES + 1),
            1
        );
        assert_eq!(
            ParsedMethodSource::input_line(METHOD_SCOPE_PREFIX_LINES + 3),
            3
        );
        let p = ParsedMethodSource::prefix_len();
        assert_eq!(
            ParsedMethodSource::input_span(Span::new(p + 4, p + 9)),
            Span::new(4, 9)
        );
    }
}
