// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Wadler-Lindig document tree for Core Erlang code generation (ADR 0018).
//!
//! **DDD Context:** Compilation — Code Generation (shared leaf, ADR 0117 step 4)
//!
//! This crate provides a composable `Document` type for building Core Erlang
//! output declaratively. Instead of writing directly to a string buffer with
//! manual indentation tracking, codegen functions return `Document` values
//! that are rendered in a final pass.
//!
//! It is a shared leaf: both `beamtalk-core`'s `codegen` (Core Erlang
//! generation) and `unparse` (Beamtalk-source pretty-printing) depend on this
//! crate directly, and neither depends on the other for it — see
//! `docs/development/architecture-principles.md` §6 and
//! `docs/ADR/0117-beamtalk-core-crate-split.md`, Decision step 4.
//!
//! The [`hash`] module provides a FNV-1a 64-bit hash shared by
//! `beamtalk-codegen` (long-selector atom mangling) and `beamtalk-build`
//! (spec-mapping stamp). It has no dependency on Core Erlang output and lives
//! here because `beamtalk-cerl-doc` is the only zero-dependency shared leaf
//! below both consumers.
//!
//! # Example
//!
//! ```
//! use beamtalk_cerl_doc::{Document, line, nest, nil};
//! use beamtalk_cerl_doc::docvec;
//!
//! let doc = docvec![
//!     "'method_table'/0 = fun () ->",
//!     nest(4, docvec![line(), "~{entries}~"]),
//! ];
//! assert_eq!(doc.to_pretty_string(), "'method_table'/0 = fun () ->\n    ~{entries}~");
//! ```
//!
//! Based on Gleam's Document implementation, adapted for Beamtalk's needs.

pub mod binary;
pub mod escape;
pub mod form;
pub mod hash;
pub mod leaf;

/// Indentation width used throughout Core Erlang generation.
pub const INDENT: isize = 4;

/// Default line width for pretty-printing (characters per line).
pub const DEFAULT_LINE_WIDTH: isize = 80;

/// A pretty-printable document tree.
///
/// Documents are composable, immutable tree structures that describe
/// the layout of Core Erlang output. They are rendered to strings
/// in a final pass, with automatic indentation handling.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Document<'a> {
    /// A borrowed string literal.
    Str(&'a str),
    /// An owned string — the internal backing for the typed-leaf helpers
    /// ([`leaf`] and `unparse::leaf`).
    ///
    /// **Internal, not part of the public `Document` API (ADR 0089 Phase 3).**
    /// Codegen call sites must construct text leaves through a typed-leaf
    /// helper (`leaf::atom`, `leaf::var`, `leaf::int_lit`, …), never build this
    /// variant directly. Rust cannot give an enum variant a narrower visibility
    /// than its enum, so this variant is nominally `pub`; the open-leaf escape
    /// hatch that once let unescaped strings reach the output is closed
    /// structurally instead by removing the
    /// `Document::String`/`Document::Eco` variants and the
    /// `Documentable for String`/`EcoString` impls. The only sanctioned way to
    /// introduce a runtime-derived leaf is a typed-leaf constructor, which is
    /// the single place this variant is built.
    Owned(String),
    /// A newline followed by current indentation.
    Line,
    /// Increase indentation for nested content.
    Nest(isize, Box<Document<'a>>),
    /// A sequence of documents.
    Vec(Vec<Document<'a>>),
    /// A complete `( node -| [Line ...] )` line-annotation node, built only by
    /// [`leaf::annotated`] / [`leaf::annotated_bare`]. Renders exactly as its
    /// inner document; it exists so a caller can ask "is this already an
    /// annotation node?" ([`Document::is_annotated`]) by type rather than by
    /// inspecting leaf text (Core Erlang cannot annotate an annotated node).
    ///
    /// **Internal, not part of the public `Document` API (ADR 0089):** codegen
    /// constructs it only through the `leaf` helpers.
    Annotated(Box<Document<'a>>),
    /// A group that can be rendered flat or broken across lines.
    Group(Box<Document<'a>>),
    /// A group that is laid out like [`Document::Group`], but that the fit
    /// check of an *earlier* group measures only up to its first break
    /// instead of treating it as flat. A run of these fills a line: each one
    /// breaks only when its own content would overflow (BT-6375).
    Fill(Box<Document<'a>>),
    /// A choice made while printing, by whether text fits where it will stand
    /// (BT-6375). It prints `yes` when every probe, laid out flat, fits the
    /// line from the column it starts at, and `no` otherwise.
    ///
    /// Unlike a [`Document::Group`] it makes no layout of its own: the probes
    /// only measure, and the chosen document is printed in the mode the
    /// `Fits` is in.
    Fits {
        /// What must fit, each measured flat from the same column. The first
        /// is followed by the text after the `Fits` up to the next break, as
        /// a group's content is, unless `restart` is set.
        probes: Vec<Document<'a>>,
        /// `Some(n)`: measure from the column `n` past the current indent, as
        /// if a line were broken here and the probes came after it.
        restart: Option<isize>,
        /// `Some(n)`: the line is `n` columns wide at most, when that is
        /// less than the printer's width.
        cap: Option<isize>,
        /// Measure each probe as it would print: up to the first break its
        /// own groups would take, instead of flat to the end. "Does the first
        /// line of this fit?" for text that can break inside itself.
        first_line: bool,
        /// Printed when every probe fits.
        yes: Box<Document<'a>>,
        /// Printed when one does not.
        no: Box<Document<'a>>,
    },
    /// A document shared by reference: printed as the inner document, but
    /// cloning it is O(1). A layout that offers the same text in several
    /// alternatives (and measures it) holds one `Shared` instead of a copy per
    /// alternative, so nesting such layouts stays linear (BT-4531). Build with
    /// [`shared`].
    Shared(std::sync::Arc<Document<'a>>),
    /// A break point — rendered as given string when flat, newline when broken.
    Break {
        /// Text emitted when the group is rendered in broken (multi-line) mode.
        broken: &'a str,
        /// Text emitted when the group is rendered in flat (single-line) mode.
        unbroken: &'a str,
    },
    /// One of two documents, chosen by the mode of the enclosing group: the
    /// first when that group is broken (multi-line), the second when it is
    /// flat. Outside any group the mode is broken. Build with [`if_broken`].
    IfBroken(Box<Document<'a>>, Box<Document<'a>>),
    /// Increases indentation for the inner document only when the enclosing
    /// group is broken. Build with [`nest_if_broken`].
    NestIfBroken(isize, Box<Document<'a>>),
    /// Empty document.
    Nil,
}

/// Coerce a value into a `Document`.
pub trait Documentable<'a> {
    /// Converts this value into a `Document`.
    fn to_doc(self) -> Document<'a>;
}

impl<'a> Documentable<'a> for &'a str {
    fn to_doc(self) -> Document<'a> {
        Document::Str(self)
    }
}

impl<'a> Documentable<'a> for Document<'a> {
    fn to_doc(self) -> Document<'a> {
        self
    }
}

impl<'a> Documentable<'a> for Vec<Document<'a>> {
    fn to_doc(self) -> Document<'a> {
        Document::Vec(self)
    }
}

impl<'a> Documentable<'a> for usize {
    fn to_doc(self) -> Document<'a> {
        // Delegate to the typed integer-leaf helper (ADR 0089) so integer
        // leaves flow through the single sanctioned constructor.
        leaf::int_lit(i64::try_from(self).unwrap_or(i64::MAX))
    }
}

impl<'a> Documentable<'a> for isize {
    fn to_doc(self) -> Document<'a> {
        // Delegate to the typed integer-leaf helper (ADR 0089).
        leaf::int_lit(i64::try_from(self).unwrap_or(i64::MAX))
    }
}

/// Join multiple documents together in a vector.
///
/// Each element is converted to a `Document` via the `Documentable` trait.
/// Documents are concatenated directly — no separator is inserted.
///
/// ```
/// use beamtalk_cerl_doc::docvec;
/// use beamtalk_cerl_doc::Document;
///
/// let doc = docvec!["hello", " ", "world"];
/// assert_eq!(doc.to_pretty_string(), "hello world");
/// ```
#[macro_export]
macro_rules! docvec {
    () => {
        $crate::Document::Vec(Vec::new())
    };

    ($first:expr $(,)?) => {
        $crate::Document::Vec(
            vec![$crate::Documentable::to_doc($first)]
        )
    };

    ($first:expr, $($rest:expr),+ $(,)?) => {
        match $crate::Documentable::to_doc($first) {
            $crate::Document::Vec(mut vec) => {
                $(
                    vec.push($crate::Documentable::to_doc($rest));
                )*
                $crate::Document::Vec(vec)
            },
            first => {
                $crate::Document::Vec(
                    vec![first, $($crate::Documentable::to_doc($rest)),+]
                )
            }
        }
    };
}

/// Creates a `Line` document — a mandatory newline followed by indentation.
#[must_use]
pub fn line() -> Document<'static> {
    Document::Line
}

/// Creates a `Nil` document — an empty document.
#[must_use]
pub fn nil() -> Document<'static> {
    Document::Nil
}

/// Creates a `Nest` document — increases indentation for the inner document.
#[must_use]
pub fn nest(indent: isize, doc: Document<'_>) -> Document<'_> {
    Document::Nest(indent, Box::new(doc))
}

/// Creates a `Group` document — attempts to render on one line, breaks if needed.
#[must_use]
pub fn group(doc: Document<'_>) -> Document<'_> {
    Document::Group(Box::new(doc))
}

/// Creates a `Fill` document: a [`group`] whose break an earlier group's fit
/// check does not count as flat. Put one in front of each item of a run that
/// should pack onto lines (`a ++ b ++ c`): an item moves to the next line only
/// when it would overflow the current one.
#[must_use]
pub fn fill(doc: Document<'_>) -> Document<'_> {
    Document::Fill(Box::new(doc))
}

/// A choice by fit (see [`Document::Fits`]): `yes` when `probe`, flat, fits
/// from the column the choice starts at, with the text after it up to the next
/// break; `no` otherwise.
#[must_use]
pub fn fits<'a>(probe: Document<'a>, yes: Document<'a>, no: Document<'a>) -> Document<'a> {
    fits_all(vec![probe], yes, no)
}

/// Like [`fits`], for several probes that must all fit from the same column
/// (the lines of a run that should break together).
#[must_use]
pub fn fits_all<'a>(
    probes: Vec<Document<'a>>,
    yes: Document<'a>,
    no: Document<'a>,
) -> Document<'a> {
    Document::Fits {
        probes,
        restart: None,
        cap: None,
        first_line: false,
        yes: Box::new(yes),
        no: Box::new(no),
    }
}

/// Like [`fits`], measured from the column `indent` past the current indent:
/// "would `probe` fit if the line broke here?" The text after the choice is
/// not counted.
#[must_use]
pub fn fits_after_break<'a>(
    indent: isize,
    probe: Document<'a>,
    yes: Document<'a>,
    no: Document<'a>,
) -> Document<'a> {
    Document::Fits {
        probes: vec![probe],
        restart: Some(indent),
        cap: None,
        first_line: false,
        yes: Box::new(yes),
        no: Box::new(no),
    }
}

/// Like [`fits`], measuring the probe's first line (see
/// [`Document::Fits::first_line`]) instead of its flat width.
#[must_use]
pub fn fits_first_line<'a>(
    probe: Document<'a>,
    yes: Document<'a>,
    no: Document<'a>,
) -> Document<'a> {
    Document::Fits {
        probes: vec![probe],
        restart: None,
        cap: None,
        first_line: true,
        yes: Box::new(yes),
        no: Box::new(no),
    }
}

/// Like [`fits_after_break`], measuring the probe's first line.
#[must_use]
pub fn fits_first_line_after_break<'a>(
    indent: isize,
    probe: Document<'a>,
    yes: Document<'a>,
    no: Document<'a>,
) -> Document<'a> {
    Document::Fits {
        probes: vec![probe],
        restart: Some(indent),
        cap: None,
        first_line: true,
        yes: Box::new(yes),
        no: Box::new(no),
    }
}

/// Like [`fits`], with the line capped at `cap` columns when that is less than
/// the printer's width.
#[must_use]
pub fn fits_within<'a>(
    cap: isize,
    probe: Document<'a>,
    yes: Document<'a>,
    no: Document<'a>,
) -> Document<'a> {
    Document::Fits {
        probes: vec![probe],
        restart: None,
        cap: Some(cap),
        first_line: false,
        yes: Box::new(yes),
        no: Box::new(no),
    }
}

/// `doc`, shared: cloning the result does not copy `doc` (see
/// [`Document::Shared`]).
#[must_use]
pub fn shared(doc: Document<'_>) -> Document<'_> {
    Document::Shared(std::sync::Arc::new(doc))
}

/// Creates a `Break` document — renders `broken` string followed by a newline
/// when in break mode, or `unbroken` string when in flat mode.
#[must_use]
pub fn break_<'a>(broken: &'a str, unbroken: &'a str) -> Document<'a> {
    Document::Break { broken, unbroken }
}

/// Creates an `IfBroken` document: `broken` when the enclosing group is
/// rendered broken, `flat` when it is rendered flat. Lets a layout indent or
/// shape what follows a break by whether that break was taken.
#[must_use]
pub fn if_broken<'a>(broken: Document<'a>, flat: Document<'a>) -> Document<'a> {
    Document::IfBroken(Box::new(broken), Box::new(flat))
}

/// Creates a `NestIfBroken` document: like [`nest`], but the indentation
/// applies only when the enclosing group is rendered broken. Lets what
/// follows a taken break sit one level deeper than what follows a break that
/// was not taken, without writing the content twice.
#[must_use]
pub fn nest_if_broken(indent: isize, doc: Document<'_>) -> Document<'_> {
    Document::NestIfBroken(indent, Box::new(doc))
}

/// Joins documents with a separator between each pair.
#[must_use]
pub fn join<'a>(
    docs: impl IntoIterator<Item = Document<'a>>,
    separator: &Document<'a>,
) -> Document<'a> {
    let docs: Vec<_> = docs.into_iter().collect();
    if docs.is_empty() {
        return Document::Nil;
    }
    let mut result = Vec::with_capacity(docs.len() * 2 - 1);
    let mut first = true;
    for doc in docs {
        if !first {
            result.push(separator.clone());
        }
        result.push(doc);
        first = false;
    }
    Document::Vec(result)
}

/// Concatenates documents without any separator.
#[must_use]
pub fn concat<'a>(docs: impl IntoIterator<Item = Document<'a>>) -> Document<'a> {
    Document::Vec(docs.into_iter().collect())
}

// --- Rendering ---

/// Rendering mode for break/group layout decisions.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    /// All breaks render as their unbroken string (flat).
    Flat,
    /// All breaks render as newlines (broken).
    Break,
}

/// Pre-allocated indentation buffer. Lines are indented at most this many spaces;
/// deeper indentation falls back to a per-call allocation (rare in practice).
const INDENT_BUF: &str = "                                                                                                                                ";

/// Convert `usize` to `isize`, saturating at `isize::MAX`.
///
/// Used for column tracking in the renderer. String lengths never exceed
/// `isize::MAX` in practice, but we handle it gracefully.
#[inline]
fn len_as_isize(len: usize) -> isize {
    isize::try_from(len).unwrap_or(isize::MAX)
}

impl Document<'_> {
    /// Whether this document is exactly one annotation node built by
    /// [`leaf::annotated`], [`leaf::annotated_bare`] (BT-4392) or
    /// [`leaf::compiler_generated`].
    #[must_use]
    pub fn is_annotated(&self) -> bool {
        matches!(self, Document::Annotated(_))
    }

    /// The first `want` non-empty text leaves of this document, in order,
    /// without rendering it (BT-6094). The answer is always a prefix of the
    /// rendered text: `Nest`, `Group` and `Annotated` render their inner
    /// document verbatim, so the walk descends through them, while a `Line` or
    /// a `Break` renders text that depends on the layout, so the walk stops
    /// there (a shorter answer than `want` means the head ended). A verifier
    /// that only needs the head of a lowered block reads it here in
    /// O(`want`) rather than pretty-printing the whole block; it never names
    /// the `Owned` backing variant.
    #[must_use]
    pub fn leading_leaves(&self, want: usize) -> Vec<&str> {
        /// Pushes leaves of `doc` until `want` are held; `false` once the
        /// walk must stop (enough leaves, or text it cannot read unrendered).
        fn walk<'d>(doc: &'d Document<'_>, out: &mut Vec<&'d str>, want: usize) -> bool {
            if out.len() >= want {
                return false;
            }
            match doc {
                Document::Str(s) => {
                    if !s.is_empty() {
                        out.push(s);
                    }
                    out.len() < want
                }
                Document::Owned(s) => {
                    if !s.is_empty() {
                        out.push(s);
                    }
                    out.len() < want
                }
                Document::Nest(_, inner)
                | Document::Group(inner)
                | Document::Fill(inner)
                | Document::Annotated(inner) => walk(inner, out, want),
                Document::Vec(parts) => parts.iter().all(|part| walk(part, out, want)),
                Document::Nil => true,
                Document::Fits { yes, .. } => walk(yes, out, want),
                Document::Shared(inner) => walk(inner, out, want),
                Document::Line
                | Document::Break { .. }
                | Document::IfBroken(..)
                | Document::NestIfBroken(..) => false,
            }
        }
        let mut out = Vec::with_capacity(want);
        walk(self, &mut out, want);
        out
    }

    /// Whether the document holds a newline that does not depend on the
    /// layout: a [`Document::Line`], or a text leaf with a line break in it.
    ///
    /// A [`Document::Break`] does not count: whether it becomes a newline is
    /// decided by the width of the enclosing group at render time, so it is
    /// not a property of the document alone. An [`Document::IfBroken`] counts
    /// only when both of its branches do. Use this to ask "is this
    /// *structurally* multi-line?" without rendering at an assumed column.
    #[must_use]
    pub fn contains_hard_line(&self) -> bool {
        match self {
            Document::Line => true,
            Document::Str(s) => s.contains('\n'),
            Document::Owned(s) => s.contains('\n'),
            Document::Nest(_, inner)
            | Document::Group(inner)
            | Document::Fill(inner)
            | Document::Annotated(inner)
            | Document::NestIfBroken(_, inner) => inner.contains_hard_line(),
            Document::Vec(docs) => docs.iter().any(Document::contains_hard_line),
            Document::IfBroken(broken, flat) => {
                broken.contains_hard_line() && flat.contains_hard_line()
            }
            Document::Fits { yes, no, .. } => yes.contains_hard_line() && no.contains_hard_line(),
            Document::Shared(inner) => inner.contains_hard_line(),
            Document::Break { .. } | Document::Nil => false,
        }
    }

    /// Renders the document to a string using the default line width.
    ///
    /// Uses the Wadler-Lindig algorithm: `Group` nodes are rendered flat when
    /// their content fits within [`DEFAULT_LINE_WIDTH`] columns, and broken
    /// (multi-line) otherwise.
    #[must_use]
    pub fn to_pretty_string(&self) -> String {
        self.to_pretty_string_width(DEFAULT_LINE_WIDTH)
    }

    /// Renders the document to a string using the given line width.
    ///
    /// Uses the Wadler-Lindig algorithm iteratively with a work-list. When
    /// deciding whether to render a `Group` flat, the fit check considers both
    /// the group's content **and** all trailing siblings in the same container,
    /// so a group is only flattened when `group + continuation` fits within
    /// `width` columns — matching the standard Wadler-Lindig semantics.
    #[must_use]
    pub fn to_pretty_string_width(&self, width: isize) -> String {
        use std::collections::VecDeque;

        let mut output = String::new();
        let mut col = 0_isize;

        // Lazy indentation: instead of writing spaces immediately after a
        // newline, we record the pending indent and only emit it when actual
        // text content follows. This avoids generating trailing whitespace
        // on blank lines, eliminating the need for a post-processing pass.
        let mut pending_indent: Option<isize> = None;

        // Work list: (indent, mode, document_ref).
        // Elements are processed front-to-back; items pushed with push_front
        // are processed next, allowing us to expand composite documents in order.
        let mut work: VecDeque<(isize, Mode, &Document<'_>)> = VecDeque::new();
        work.push_back((0, Mode::Break, self));

        while let Some((indent, mode, doc)) = work.pop_front() {
            match doc {
                Document::Nil => {}
                Document::Str(s) => {
                    if let Some(ind) = pending_indent.take() {
                        write_indent(&mut output, ind);
                    }
                    output.push_str(s);
                    col += len_as_isize(s.len());
                }
                Document::Owned(s) => {
                    if let Some(ind) = pending_indent.take() {
                        write_indent(&mut output, ind);
                    }
                    output.push_str(s.as_str());
                    col += len_as_isize(s.len());
                }
                Document::Line => {
                    // Trim any trailing whitespace before emitting newline.
                    trim_trailing_spaces(&mut output);
                    output.push('\n');
                    pending_indent = Some(indent);
                    col = indent;
                }
                Document::Nest(extra, inner) => {
                    work.push_front((indent + extra, mode, inner));
                }
                Document::Vec(docs) => {
                    // Push in reverse so the first element is processed first.
                    for d in docs.iter().rev() {
                        work.push_front((indent, mode, d));
                    }
                }
                Document::Annotated(inner) => {
                    work.push_front((indent, mode, inner));
                }
                Document::Shared(inner) => work.push_front((indent, mode, inner)),
                Document::NestIfBroken(extra, inner) => {
                    let extra = if mode == Mode::Break { *extra } else { 0 };
                    work.push_front((indent + extra, mode, inner));
                }
                Document::IfBroken(broken, flat) => {
                    let chosen = if mode == Mode::Break { broken } else { flat };
                    work.push_front((indent, mode, chosen));
                }
                Document::Fits {
                    probes,
                    restart,
                    cap,
                    first_line,
                    yes,
                    no,
                } => {
                    let line_end = cap.map_or(width, |cap| cap.min(width));
                    let start = restart.map_or(col, |extra| indent + extra);
                    let remaining = line_end - start;
                    let empty = VecDeque::new();
                    let all_fit = probes.iter().enumerate().all(|(i, probe)| {
                        let after = if i == 0 && restart.is_none() {
                            &work
                        } else {
                            &empty
                        };
                        fits_deque(remaining, probe, Mode::Flat, *first_line, after)
                    });
                    work.push_front((indent, mode, if all_fit { yes } else { no }));
                }
                Document::Group(inner) | Document::Fill(inner) => {
                    // Fit check: group content in Flat mode + continuation in
                    // their current modes, to correctly account for trailing
                    // siblings that share the same line.
                    let remaining = width - col;
                    let fits_flat = fits_deque(remaining, inner.as_ref(), Mode::Flat, false, &work);
                    let child_mode = if fits_flat { Mode::Flat } else { Mode::Break };
                    work.push_front((indent, child_mode, inner));
                }
                Document::Break { broken, unbroken } => match mode {
                    Mode::Break => {
                        if let Some(ind) = pending_indent.take() {
                            write_indent(&mut output, ind);
                        }
                        output.push_str(broken);
                        // Trim any trailing whitespace before emitting newline,
                        // matching the original post-processing behavior.
                        trim_trailing_spaces(&mut output);
                        output.push('\n');
                        pending_indent = Some(indent);
                        col = indent;
                    }
                    Mode::Flat => {
                        if let Some(ind) = pending_indent.take() {
                            write_indent(&mut output, ind);
                        }
                        output.push_str(unbroken);
                        col += len_as_isize(unbroken.len());
                    }
                },
            }
        }

        output
    }
}

/// Returns `true` if rendering `doc` in `doc_mode` followed by the continuation
/// items in `continuation` fits within `remaining` columns before the next
/// mandatory line break.
///
/// This avoids copying the entire work deque into a new collection. Instead it
/// walks the document using a small local stack, then lazily iterates the
/// continuation deque only if the primary document didn't already determine
/// the result (which it almost always does — groups typically contain a Line
/// or Break within a few nodes).
fn fits_deque(
    remaining: isize,
    doc: &Document<'_>,
    doc_mode: Mode,
    first_line: bool,
    continuation: &std::collections::VecDeque<(isize, Mode, &Document<'_>)>,
) -> bool {
    // Small local stack for expanding documents without cloning the deque.
    // With `first_line` the document is measured as text that follows (its
    // groups take their own layout and the measure ends at their first break).
    let mut local: Vec<(Mode, &Document<'_>, bool)> = Vec::new();
    local.push((doc_mode, doc, first_line));

    // Index into continuation (front-to-back iteration order).
    let mut cont_idx = 0;
    let mut remaining = remaining;

    loop {
        // Try to get the next item from the local stack, or from continuation.
        let (mode, current, in_continuation) = if let Some(item) = local.pop() {
            item
        } else {
            // Local stack exhausted — pull next continuation item.
            if cont_idx >= continuation.len() {
                return remaining >= 0;
            }
            let (_, cont_mode, cont_doc) = continuation[cont_idx];
            cont_idx += 1;
            (cont_mode, cont_doc, true)
        };

        if remaining < 0 {
            return false;
        }

        match current {
            Document::Nil => {}
            Document::Str(s) => remaining -= len_as_isize(s.len()),
            Document::Owned(s) => remaining -= len_as_isize(s.len()),
            Document::Line => return true,
            Document::Break { unbroken, .. } => match mode {
                Mode::Flat => remaining -= len_as_isize(unbroken.len()),
                Mode::Break => return true,
            },
            Document::Nest(_, inner)
            | Document::NestIfBroken(_, inner)
            | Document::Annotated(inner) => local.push((mode, inner, in_continuation)),
            Document::Shared(inner) => local.push((mode, inner, in_continuation)),
            Document::Vec(docs) => {
                for d in docs.iter().rev() {
                    local.push((mode, d, in_continuation));
                }
            }
            Document::IfBroken(broken, flat) => {
                local.push((
                    mode,
                    if mode == Mode::Break { broken } else { flat },
                    in_continuation,
                ));
            }
            // A group after the text being measured will take its own layout:
            // flat if it fits, else broken at its first break. The measure
            // ends at that first break, since the line can end there.
            Document::Group(inner) => {
                let group_mode = if in_continuation {
                    Mode::Break
                } else {
                    Mode::Flat
                };
                local.push((group_mode, inner, in_continuation));
            }
            // A choice by fit inside what is being measured is measured in its
            // `yes` form, flat. One that follows it decides for itself at print
            // time and may start a new line, so it ends the measure like a
            // break does.
            Document::Fits { yes, .. } => {
                if in_continuation {
                    return remaining >= 0;
                }
                local.push((mode, yes, in_continuation));
            }
            // A fill that follows the group being checked decides for itself
            // (the printer measures it on its own), so its first break is
            // where the line can end, whatever mode its parent is in. One
            // inside the group being checked is flat with it.
            Document::Fill(inner) => {
                let fill_mode = if in_continuation { Mode::Break } else { mode };
                local.push((fill_mode, inner, in_continuation));
            }
        }
    }
}

/// Removes trailing ASCII spaces and tabs from the end of the output string.
///
/// Called just before emitting a newline to ensure no line has trailing
/// whitespace, matching the original post-processing behavior.
#[inline]
fn trim_trailing_spaces(output: &mut String) {
    let trimmed_len = output.trim_end_matches([' ', '\t']).len();
    output.truncate(trimmed_len);
}

/// Writes `indent` spaces to the output string using a pre-allocated buffer.
fn write_indent(output: &mut String, indent: isize) {
    // SAFETY: `indent.max(0)` is non-negative, so the cast to `usize` cannot lose sign.
    #[allow(clippy::cast_sign_loss)]
    let n = indent.max(0) as usize;
    if n <= INDENT_BUF.len() {
        output.push_str(&INDENT_BUF[..n]);
    } else {
        // Rare: extremely deep nesting beyond the buffer.
        output.push_str(INDENT_BUF);
        for _ in INDENT_BUF.len()..n {
            output.push(' ');
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn if_broken_follows_the_enclosing_group() {
        let doc = |text: &'static str| {
            group(concat([
                Document::Str("a"),
                nest(2, concat([break_("", " "), Document::Str(text)])),
                if_broken(Document::Str(" [broken]"), Document::Str(" [flat]")),
            ]))
        };
        assert_eq!(doc("b").to_pretty_string(), "a b [flat]");
        assert_eq!(doc("b").to_pretty_string_width(3), "a\n  b [broken]");
        // Outside a group the mode is broken.
        assert_eq!(
            if_broken(Document::Str("x"), Document::Str("y")).to_pretty_string(),
            "x"
        );
    }

    #[test]
    fn nest_if_broken_indents_only_after_a_taken_break() {
        let doc = group(concat([
            Document::Str("a"),
            nest(2, concat([break_("", " "), Document::Str("b")])),
            nest_if_broken(2, nest(2, concat([line(), Document::Str("c")]))),
        ]));
        assert_eq!(doc.to_pretty_string(), "a b\n  c");
        assert_eq!(doc.to_pretty_string_width(2), "a\n  b\n    c");
    }

    #[test]
    fn contains_hard_line_ignores_width_dependent_breaks() {
        let wrapped = group(concat([
            Document::Str("a"),
            break_("", " "),
            Document::Str("b"),
        ]));
        assert!(!wrapped.contains_hard_line());
        assert!(wrapped.to_pretty_string_width(1).contains('\n'));
        assert!(nest(2, concat([Document::Str("a"), line()])).contains_hard_line());
        assert!(Document::Str("a\nb").contains_hard_line());
        assert!(!leaf::var("X").contains_hard_line());
    }

    #[test]
    fn leading_leaves_is_a_prefix_of_the_rendered_text() {
        // Transparent wrappers are descended through, in order.
        let wrapped = Document::Vec(vec![
            Document::Group(Box::new(Document::Str("let "))),
            Document::Annotated(Box::new(Document::Nest(
                2,
                Box::new(Document::Vec(vec![
                    Document::Nil,
                    leaf::var("_ASCapture@1"),
                ])),
            ))),
            Document::Str(" = "),
        ]);
        assert_eq!(wrapped.leading_leaves(2), vec!["let ", "_ASCapture@1"]);
        assert_eq!(
            wrapped.leading_leaves(5),
            vec!["let ", "_ASCapture@1", " = "]
        );
        // A layout-dependent leaf ends the prefix: nothing after it is returned.
        let broken = Document::Vec(vec![
            Document::Str("a"),
            Document::Break {
                broken: "\n",
                unbroken: " ",
            },
            Document::Str("b"),
        ]);
        assert_eq!(broken.leading_leaves(3), vec!["a"]);
        let lined = Document::Vec(vec![Document::Line, Document::Str("late")]);
        assert!(lined.leading_leaves(1).is_empty());
        // Every answer is a prefix of the rendering.
        let rendered = wrapped.to_pretty_string();
        assert!(rendered.starts_with(&wrapped.leading_leaves(2).concat()));
    }

    #[test]
    fn str_document() {
        let doc = Document::Str("hello");
        assert_eq!(doc.to_pretty_string(), "hello");
    }

    #[test]
    fn owned_document() {
        let doc = Document::Owned("world".to_string());
        assert_eq!(doc.to_pretty_string(), "world");
    }

    #[test]
    fn nil_document() {
        let doc = Document::Nil;
        assert_eq!(doc.to_pretty_string(), "");
    }

    #[test]
    fn line_document() {
        let doc = Document::Vec(vec![Document::Str("a"), Document::Line, Document::Str("b")]);
        assert_eq!(doc.to_pretty_string(), "a\nb");
    }

    #[test]
    fn nest_document() {
        let doc = Document::Vec(vec![
            Document::Str("fun () ->"),
            nest(4, Document::Vec(vec![line(), Document::Str("body")])),
        ]);
        assert_eq!(doc.to_pretty_string(), "fun () ->\n    body");
    }

    #[test]
    fn nested_nest() {
        let doc = nest(
            2,
            Document::Vec(vec![
                line(),
                Document::Str("outer"),
                nest(2, Document::Vec(vec![line(), Document::Str("inner")])),
            ]),
        );
        assert_eq!(doc.to_pretty_string(), "\n  outer\n    inner");
    }

    #[test]
    fn vec_document() {
        let doc = Document::Vec(vec![
            Document::Str("a"),
            Document::Str("b"),
            Document::Str("c"),
        ]);
        assert_eq!(doc.to_pretty_string(), "abc");
    }

    #[test]
    fn docvec_macro_empty() {
        let doc = docvec![];
        assert_eq!(doc.to_pretty_string(), "");
    }

    #[test]
    fn docvec_macro_single() {
        let doc = docvec!["hello"];
        assert_eq!(doc.to_pretty_string(), "hello");
    }

    #[test]
    fn docvec_macro_multiple() {
        let doc = docvec!["a", "b", "c"];
        assert_eq!(doc.to_pretty_string(), "abc");
    }

    #[test]
    fn docvec_macro_mixed_types() {
        let owned = "world".to_string();
        let doc = docvec!["hello ", Document::Owned(owned)];
        assert_eq!(doc.to_pretty_string(), "hello world");
    }

    #[test]
    fn docvec_macro_with_line() {
        let doc = docvec!["first", line(), "second"];
        assert_eq!(doc.to_pretty_string(), "first\nsecond");
    }

    #[test]
    fn docvec_flattens_leading_vec() {
        // When the first element is already a Vec, it should be flattened
        let inner = docvec!["a", "b"];
        let doc = docvec![inner, "c"];
        // Should be Vec[a, b, c] not Vec[Vec[a, b], c]
        assert_eq!(doc.to_pretty_string(), "abc");
        if let Document::Vec(v) = doc {
            assert_eq!(v.len(), 3);
        } else {
            panic!("Expected Vec");
        }
    }

    #[test]
    fn join_documents() {
        let docs = vec![Document::Str("a"), Document::Str("b"), Document::Str("c")];
        let doc = join(docs, &Document::Str(", "));
        assert_eq!(doc.to_pretty_string(), "a, b, c");
    }

    #[test]
    fn join_empty() {
        let docs: Vec<Document> = vec![];
        let doc = join(docs, &Document::Str(", "));
        assert_eq!(doc.to_pretty_string(), "");
    }

    #[test]
    fn join_single() {
        let docs = vec![Document::Str("only")];
        let doc = join(docs, &Document::Str(", "));
        assert_eq!(doc.to_pretty_string(), "only");
    }

    #[test]
    fn group_fits_inline() {
        // "a b" is 3 chars — fits in 80 columns, so group renders flat
        let doc = group(docvec!["a", break_("", " "), "b"]);
        assert_eq!(doc.to_pretty_string(), "a b");
    }

    #[test]
    fn group_breaks_when_too_long() {
        // 80 'x' chars + " y" overflows width=80, so group breaks
        let long = "x".repeat(79);
        let doc = group(docvec![Document::Owned(long), break_("", " "), "y"]);
        assert_eq!(doc.to_pretty_string(), "x".repeat(79) + "\ny");
    }

    #[test]
    fn group_fits_with_explicit_narrow_width() {
        // "ab" is 2 chars; with width=1 it overflows, group breaks
        let doc = group(docvec!["a", break_("", ""), "b"]);
        assert_eq!(doc.to_pretty_string_width(1), "a\nb");
    }

    #[test]
    fn group_fit_considers_continuation_docs() {
        // group("a b") fits in 4 chars alone, but "a b c" = 5 chars overflows width=4.
        // The fit check must consider trailing " c" sibling, so the group breaks.
        let doc = docvec![group(docvec!["a", break_("", " "), "b"]), " c"];
        assert_eq!(doc.to_pretty_string_width(4), "a\nb c");
    }

    #[test]
    fn break_document() {
        let doc = docvec![
            "a",
            Document::Break {
                broken: "",
                unbroken: " ",
            },
            "b",
        ];
        // In break mode, renders broken string + newline
        assert_eq!(doc.to_pretty_string(), "a\nb");
    }

    #[test]
    fn concat_documents() {
        let docs = vec![
            Document::Str("hello"),
            Document::Str(" "),
            Document::Str("world"),
        ];
        let doc = concat(docs);
        assert_eq!(doc.to_pretty_string(), "hello world");
    }

    #[test]
    fn documentable_usize() {
        let doc: Document = 42_usize.to_doc();
        assert_eq!(doc.to_pretty_string(), "42");
    }

    #[test]
    fn documentable_isize() {
        let doc: Document = (-1_isize).to_doc();
        assert_eq!(doc.to_pretty_string(), "-1");
    }

    #[test]
    fn realistic_core_erlang_function() {
        let doc = docvec![
            "'method_table'/0 = fun () ->",
            nest(
                INDENT,
                docvec![line(), "~{'increment' => 0, 'value' => 0}~",]
            ),
        ];
        assert_eq!(
            doc.to_pretty_string(),
            "'method_table'/0 = fun () ->\n    ~{'increment' => 0, 'value' => 0}~"
        );
    }

    #[test]
    fn realistic_let_binding() {
        let doc = docvec![
            "let _BlockFun = apply receiver () in ",
            "let _HandlerFun = apply handler () in ",
            "try apply _BlockFun () ",
            "of _Result -> _Result ",
            "catch <_Type, _Error, _Stack> -> ",
            "primop 'raw_raise'(_Type, _Error, _Stack)",
        ];
        assert_eq!(
            doc.to_pretty_string(),
            "let _BlockFun = apply receiver () in \
             let _HandlerFun = apply handler () in \
             try apply _BlockFun () \
             of _Result -> _Result \
             catch <_Type, _Error, _Stack> -> \
             primop 'raw_raise'(_Type, _Error, _Stack)"
        );
    }

    #[test]
    fn realistic_module_header() {
        let doc = docvec![
            "module 'counter' ['eval'/1]\n",
            "  attributes []\n",
            "\n",
            "'eval'/1 = fun (Bindings) ->\n",
            nest(
                INDENT,
                docvec![
                    line(),
                    "let State = Bindings in\n",
                    "    let Result = body in\n",
                    "    {Result, State}\n",
                ]
            ),
            "end\n",
        ];
        let expected = "module 'counter' ['eval'/1]\n\
                        \x20 attributes []\n\
                        \n\
                        'eval'/1 = fun (Bindings) ->\n\
                        \n\
                        \x20   let State = Bindings in\n\
                        \x20   let Result = body in\n\
                        \x20   {Result, State}\n\
                        end\n";
        assert_eq!(doc.to_pretty_string(), expected);
    }
}

#[cfg(test)]
mod fill_tests {
    use super::*;

    #[test]
    fn a_run_of_fills_packs_lines_and_ignores_a_far_overflow() {
        let items = ["aaaa", "bbbb", "cccc", "dddddddddddddddddddddddddddd"];
        let rest: Vec<Document<'static>> = items
            .iter()
            .map(|i| fill(concat([break_("", " "), Document::Str(i)])))
            .collect();
        let doc = concat([Document::Str("x"), nest(2, concat(rest))]);
        assert_eq!(
            doc.to_pretty_string_width(16),
            "x aaaa bbbb cccc\n  dddddddddddddddddddddddddddd"
        );
    }
}

#[cfg(test)]
mod fits_tests {
    use super::*;

    fn s(text: &'static str) -> Document<'static> {
        Document::Str(text)
    }

    #[test]
    fn fits_picks_yes_when_the_probe_fits_from_the_real_column() {
        let doc = concat([s("abcd "), fits(s("1234"), s("YES"), s("NO"))]);
        assert_eq!(doc.to_pretty_string_width(9), "abcd YES");
        assert_eq!(doc.to_pretty_string_width(8), "abcd NO");
    }

    #[test]
    fn fits_counts_the_text_after_it_up_to_the_next_break() {
        let doc = concat([
            fits(s("1234"), s("YES"), s("NO")),
            s("tail"),
            break_("", " "),
            s("later"),
        ]);
        assert_eq!(doc.to_pretty_string_width(8), "YEStail\nlater");
        assert_eq!(doc.to_pretty_string_width(7), "NOtail\nlater");
    }

    #[test]
    fn a_fits_after_a_group_ends_the_groups_measure() {
        // The group is 4 wide and the choice after it is 20 wide flat, but it
        // may break, so the group fits in 6 columns.
        let doc = concat([
            group(concat([s("ab"), break_("", " "), s("cd")])),
            fits(
                s("12345678901234567890"),
                s(" long"),
                nest(2, concat([line(), s("long")])),
            ),
        ]);
        assert_eq!(doc.to_pretty_string_width(6), "ab cd\n  long");
    }

    #[test]
    fn a_group_after_a_group_ends_the_first_groups_measure_at_its_first_break() {
        // `ab cd` fits in 6 columns. The group after it is 30 wide flat, but
        // it will break at its own break, so it does not push the first one
        // onto separate lines.
        let doc = concat([
            group(concat([s("ab"), break_("", " "), s("cd")])),
            group(concat([
                s(" "),
                break_("", ""),
                s("123456789012345678901234567890"),
            ])),
        ]);
        assert_eq!(
            doc.to_pretty_string_width(6),
            "ab cd\n123456789012345678901234567890"
        );
    }

    #[test]
    fn fits_after_break_measures_from_the_indent_not_the_column() {
        // The probe is 6 wide: it fits at indent 2 in 8 columns although the
        // current column (10) is past the width.
        let doc = nest(
            2,
            concat([
                s("0123456789"),
                fits_after_break(0, s("123456"), s("YES"), s("NO")),
            ]),
        );
        assert_eq!(doc.to_pretty_string_width(8), "0123456789YES");
        assert_eq!(doc.to_pretty_string_width(7), "0123456789NO");
    }

    #[test]
    fn fits_within_caps_the_line_below_the_printer_width() {
        let doc = concat([s("ab"), fits_within(6, s("cdef"), s("YES"), s("NO"))]);
        assert_eq!(doc.to_pretty_string_width(100), "abYES");
        let doc = concat([s("ab"), fits_within(5, s("cdef"), s("YES"), s("NO"))]);
        assert_eq!(doc.to_pretty_string_width(100), "abNO");
        // A cap above the width does not widen the line.
        let doc = concat([s("ab"), fits_within(100, s("cdef"), s("YES"), s("NO"))]);
        assert_eq!(doc.to_pretty_string_width(5), "abNO");
    }

    #[test]
    fn first_line_measures_up_to_the_probes_first_break_not_its_flat_width() {
        // `(ab` + break + `cdef` is 8 wide flat but its first line is 3.
        let probe = group(concat([s("(ab"), break_("", " "), s("cdef)")]));
        let flat = fits(probe.clone(), s("YES"), s("NO"));
        assert_eq!(flat.to_pretty_string_width(5), "NO");
        let first = fits_first_line(probe, s("YES"), s("NO"));
        assert_eq!(first.to_pretty_string_width(5), "YES");
        let too_narrow = fits_first_line(
            group(concat([s("(abcdef"), break_("", " "), s("x)")])),
            s("YES"),
            s("NO"),
        );
        assert_eq!(too_narrow.to_pretty_string_width(5), "NO");
    }

    #[test]
    fn shared_prints_like_its_inner_document_and_clones_cheaply() {
        let inner = shared(group(concat([s("a"), break_("", " "), s("b")])));
        let doc = concat([inner.clone(), s(" "), inner]);
        assert_eq!(doc.to_pretty_string_width(80), "a b a b");
        assert_eq!(doc.to_pretty_string_width(2), "a\nb a\nb");
    }

    #[test]
    fn fits_all_needs_every_probe_to_fit() {
        let probes = |second: &'static str| vec![s("1234"), s(second)];
        let yes = fits_all(probes("12345"), s("YES"), s("NO"));
        assert_eq!(yes.to_pretty_string_width(5), "YES");
        let no = fits_all(probes("123456"), s("YES"), s("NO"));
        assert_eq!(no.to_pretty_string_width(5), "NO");
    }

    #[test]
    fn a_fit_choice_works_under_a_flat_parent_with_forced_lines() {
        // The decision is the choice's own, not the enclosing group's mode.
        let doc = group(concat([
            s("x"),
            line(),
            fits(s("12345678"), s("YES"), s("NO")),
        ]));
        assert_eq!(doc.to_pretty_string_width(6), "x\nNO");
        assert_eq!(doc.to_pretty_string_width(10), "x\nYES");
    }

    #[test]
    fn fill_after_a_line_packs_like_prose() {
        let rest: Vec<Document<'static>> = ["bbbb", "cccc", "dddd"]
            .iter()
            .map(|i| fill(concat([break_("", " "), Document::Str(i)])))
            .collect();
        let doc = group(concat([s("x"), line(), s("aaaa"), nest(2, concat(rest))]));
        assert_eq!(doc.to_pretty_string_width(11), "x\naaaa bbbb\n  cccc dddd");
    }
}
