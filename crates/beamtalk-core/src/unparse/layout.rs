// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The formatter's line width: [`LineLength`], default 100 columns (owner
//! decision, BT-6303), set per project by `[format] line-length` in
//! `beamtalk.toml` (BT-6344).
//!
//! Every fits decision of the unparser, in a group or at a column-0 render,
//! reads [`line_width`], and nothing else in the unparser names a width. The
//! printers are recursive free functions with no context to carry one, so the
//! width is a scoped ambient value: [`with_line_length`] sets it for the
//! duration of one call on the current thread and restores the previous value
//! after, even on a panic. A caller that formats for a project wraps the whole
//! operation once (`format_source_at`, or the compiler port around a request),
//! and every unparse underneath, in codegen included, agrees with it.

use beamtalk_cerl_doc::Document;
use std::cell::Cell;
use std::fmt;

/// The line length when no project sets one.
pub const DEFAULT_LINE_LENGTH: u16 = 100;

/// The smallest line length `[format] line-length` accepts. Below this a
/// signature cannot fit beside its indent and every line would break.
pub const MIN_LINE_LENGTH: u16 = 20;

/// The largest line length `[format] line-length` accepts.
pub const MAX_LINE_LENGTH: u16 = 1000;

/// A line length in columns, within [`MIN_LINE_LENGTH`]`..=`[`MAX_LINE_LENGTH`].
///
/// The one value `beamtalk fmt` lays out to and the `long-line` lint checks
/// against, so the two always agree.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LineLength(u16);

impl LineLength {
    /// `columns` as a line length.
    ///
    /// # Errors
    ///
    /// [`LineLengthError`] when `columns` is outside the accepted range.
    pub fn new(columns: i64) -> Result<Self, LineLengthError> {
        u16::try_from(columns)
            .ok()
            .filter(|c| (MIN_LINE_LENGTH..=MAX_LINE_LENGTH).contains(c))
            .map(Self)
            .ok_or(LineLengthError(columns))
    }

    /// The columns a line may fill.
    #[must_use]
    pub fn get(self) -> usize {
        usize::from(self.0)
    }
}

impl Default for LineLength {
    fn default() -> Self {
        Self(DEFAULT_LINE_LENGTH)
    }
}

impl fmt::Display for LineLength {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(f)
    }
}

/// A line length outside the accepted range.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct LineLengthError(i64);

impl fmt::Display for LineLengthError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "line-length {} is out of range — expected a whole number from {MIN_LINE_LENGTH} to {MAX_LINE_LENGTH}",
            self.0
        )
    }
}

impl std::error::Error for LineLengthError {}

thread_local! {
    static CURRENT: Cell<LineLength> = Cell::new(LineLength::default());
    /// Columns the unparse's column 0 stands in from the real line start: the
    /// indent a method is re-laid for (`reindent_method_source`), 0 otherwise.
    static BASE_INDENT: Cell<usize> = const { Cell::new(0) };
}

/// Runs `f` for a document that will be indented by `indent` columns, so
/// limits measured from column 0 allow for them.
pub(crate) fn with_base_indent<T>(indent: usize, f: impl FnOnce() -> T) -> T {
    struct Restore(usize);
    impl Drop for Restore {
        fn drop(&mut self) {
            BASE_INDENT.with(|c| c.set(self.0));
        }
    }
    let _restore = Restore(BASE_INDENT.with(|c| c.replace(indent)));
    f()
}

/// The line length in force on this thread: the innermost [`with_line_length`]
/// scope, else the default.
#[must_use]
pub fn current_line_length() -> LineLength {
    CURRENT.with(Cell::get)
}

/// Runs `f` with `length` as the line length of every unparse on this thread,
/// restoring the previous one after.
pub fn with_line_length<T>(length: LineLength, f: impl FnOnce() -> T) -> T {
    struct Restore(LineLength);
    impl Drop for Restore {
        fn drop(&mut self) {
            CURRENT.with(|c| c.set(self.0));
        }
    }
    let _restore = Restore(CURRENT.with(|c| c.replace(length)));
    f()
}

/// The columns a line may fill, as the pretty-printer takes them.
pub(crate) fn line_width() -> isize {
    isize::try_from(current_line_length().get()).unwrap_or(isize::MAX)
}

/// The widest a `header => body` line may be to share one line with a body
/// that is not atomic (BT-6375 rule 8): four fifths of the line length, 80
/// columns at the default 100.
pub(crate) fn joined_body_limit() -> usize {
    (current_line_length().get() * 4 / 5).saturating_sub(BASE_INDENT.with(Cell::get))
}

/// `doc` rendered at [`line_width`].
pub(crate) fn render(doc: &Document<'_>) -> String {
    doc.to_pretty_string_width(line_width())
}

/// `doc` rendered for a column `indent_cols` in: the budget is the line width
/// less the indent, so every break decision is the one a render at that
/// indentation makes.
pub(crate) fn render_indented(doc: &Document<'_>, indent_cols: usize) -> String {
    let indent = isize::try_from(indent_cols).unwrap_or(isize::MAX);
    doc.to_pretty_string_width(line_width().saturating_sub(indent).max(0))
}

/// `doc` rendered with every group flat: a width no line reaches.
pub(crate) fn render_flat(doc: &Document<'_>) -> String {
    doc.to_pretty_string_width(1_000_000)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::unparse::{format_source, format_source_at};

    fn len(n: i64) -> LineLength {
        LineLength::new(n).expect("in range")
    }

    #[test]
    fn a_send_fits_up_to_100_columns_and_breaks_beyond() {
        assert_eq!(current_line_length().get(), 100);
        let fits = format!("x foo: {} bar: 1\n", "a".repeat(86));
        assert_eq!(fits.trim_end().len(), 100);
        assert_eq!(format_source(&fits).ok().as_deref(), Some(fits.as_str()));
        let long = format!("x foo: {} bar: 1\n", "a".repeat(87));
        let out = format_source(&long).expect("formats");
        assert!(out.starts_with("x\n  foo: "), "got: {out}");
    }

    /// One method whose body is 86 columns wide (it breaks at 80 only, once its `=>` and indent are counted) and one
    /// 112 wide (it breaks at 80 and 100, not at 120).
    const SOURCE: &str = concat!(
        "Object subclass: Greeter\n",
        "  short => self say: \"hello\" to: name repeating: count withPrefix: \"greeting\" andSuffix: \"x\"\n",
        "  long => self say: \"hello\" to: name repeating: count withPrefix: \"greeting\" andSuffix: \"done\" andMore: \"extra\"\n",
    );

    #[test]
    fn at_80_both_long_bodies_break() {
        let out = format_source_at(SOURCE, len(80)).expect("formats");
        assert_eq!(
            out,
            concat!(
                "Object subclass: Greeter\n\n",
                "  short =>\n",
                "    self\n",
                "      say: \"hello\"\n",
                "      to: name\n",
                "      repeating: count\n",
                "      withPrefix: \"greeting\"\n",
                "      andSuffix: \"x\"\n\n",
                "  long =>\n",
                "    self\n",
                "      say: \"hello\"\n",
                "      to: name\n",
                "      repeating: count\n",
                "      withPrefix: \"greeting\"\n",
                "      andSuffix: \"done\"\n",
                "      andMore: \"extra\"\n",
            )
        );
    }

    #[test]
    fn at_100_a_body_over_80_columns_leaves_its_header_and_the_longer_one_breaks() {
        let out = format_source_at(SOURCE, len(100)).expect("formats");
        assert_eq!(out, format_source(SOURCE).expect("default"));
        assert_eq!(
            out,
            concat!(
                "Object subclass: Greeter\n\n",
                "  short =>\n",
                "    self say: \"hello\" to: name repeating: count withPrefix: \"greeting\" andSuffix: \"x\"\n\n",
                "  long =>\n",
                "    self\n",
                "      say: \"hello\"\n",
                "      to: name\n",
                "      repeating: count\n",
                "      withPrefix: \"greeting\"\n",
                "      andSuffix: \"done\"\n",
                "      andMore: \"extra\"\n",
            )
        );
    }

    #[test]
    fn at_120_the_joined_limit_is_96_and_the_longer_body_leaves_its_header() {
        let out = format_source_at(SOURCE, len(120)).expect("formats");
        assert_eq!(
            out,
            concat!(
                "Object subclass: Greeter\n\n",
                "  short => self say: \"hello\" to: name repeating: count withPrefix: \"greeting\" andSuffix: \"x\"\n\n",
                "  long =>\n",
                "    self say: \"hello\" to: name repeating: count withPrefix: \"greeting\" andSuffix: \"done\" andMore: \"extra\"\n",
            )
        );
    }

    #[test]
    fn a_formatted_file_is_idempotent_at_every_width() {
        for w in [60_i64, 80, 100, 120] {
            let once = format_source_at(SOURCE, len(w)).expect("formats");
            assert_eq!(
                format_source_at(&once, len(w)).expect("again"),
                once,
                "width {w}"
            );
        }
    }

    #[test]
    fn a_doc_comment_is_refilled_to_the_width() {
        let doc = format!(
            "/// {}\nObject subclass: A\n",
            "word ".repeat(30).trim_end()
        );
        for w in [60_i64, 120] {
            let out = format_source_at(&doc, len(w)).expect("formats");
            assert!(
                out.lines()
                    .all(|l| l.chars().count() <= usize::try_from(w).unwrap()),
                "width {w}:\n{out}"
            );
        }
    }

    #[test]
    fn the_range_is_checked() {
        assert!(LineLength::new(19).is_err());
        assert!(LineLength::new(20).is_ok());
        assert!(LineLength::new(1000).is_ok());
        assert!(LineLength::new(1001).is_err());
        assert!(LineLength::new(-1).is_err());
        let msg = LineLength::new(0).unwrap_err().to_string();
        assert!(msg.contains("from 20 to 1000"), "got: {msg}");
    }

    #[test]
    fn a_scope_nests_and_restores() {
        assert_eq!(current_line_length().get(), 100);
        with_line_length(len(80), || {
            assert_eq!(current_line_length().get(), 80);
            with_line_length(len(120), || assert_eq!(current_line_length().get(), 120));
            assert_eq!(current_line_length().get(), 80);
        });
        assert_eq!(current_line_length().get(), 100);
    }

    #[test]
    fn a_scope_restores_after_a_panic() {
        let result = std::panic::catch_unwind(|| with_line_length(len(60), || panic!("boom")));
        assert!(result.is_err());
        assert_eq!(current_line_length().get(), 100);
    }

    /// The unparser names no width of its own: every layout decision goes
    /// through this module, so a bare number elsewhere would split `fmt` from
    /// the `long-line` lint and ignore `[format] line-length`.
    #[test]
    fn the_unparser_has_no_bare_width_number() {
        let dir = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("src/unparse");
        let mut offenders = Vec::new();
        for entry in std::fs::read_dir(&dir).expect("unparse dir") {
            let path = entry.expect("entry").path();
            let is_source = path.extension().is_some_and(|e| e == "rs");
            if !is_source || path.file_name().is_some_and(|n| n == "layout.rs") {
                continue;
            }
            let text = std::fs::read_to_string(&path).expect("read");
            for (i, line) in text.lines().enumerate() {
                let code = line.split("//").next().unwrap_or("");
                if code.contains("to_pretty_string_width") || code.contains("WIDTH") {
                    offenders.push(format!("{}:{}: {}", path.display(), i + 1, line.trim()));
                }
            }
        }
        assert!(
            offenders.is_empty(),
            "bare widths:\n{}",
            offenders.join("\n")
        );
    }
}
