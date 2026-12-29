// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Byte-span resolver for method definitions (ADR 0082, Phase 0).
//!
//! **DDD Context:** Source Analysis (Compilation context per ADR 0082).
//!
//! Given the source text of a `.bt` file and a target `(class, selector, kind)`,
//! [`resolve_method_span`] returns the exact byte span of that method's
//! definition — from the first significant token of the definition through the
//! trailing newline that terminates its last body line.
//!
//! # Why this exists
//!
//! ADR 0082 ("Method-Level Edit and Save in the Live Workspace") chose
//! **byte-span replacement**, not AST round-trip, as its flush splice strategy.
//! At flush time a new file body is produced by copying bytes verbatim outside
//! the target span and substituting the patched method source inside it. No
//! reformat, no AST reprint of unchanged content. The load-bearing assumption
//! is that the parser can resolve *any* method's exact byte span against
//! arbitrary `.bt` files. This module — and its corpus round-trip test — exist
//! to validate that assumption before any flush code is written (Phase 0).
//!
//! This is internal scaffolding, not a user-facing feature: the resolver is the
//! proof of concept that the splice approach is sound.
//!
//! # Span boundaries
//!
//! The returned span covers:
//! - **start**: the beginning of the line of the method's first **leading
//!   comment** (its `///` doc comment, when present) or its `@expect`, including that line's
//!   indentation; or, when the method has no leading comment, the beginning of
//!   the method's own line (including its indentation). The doc comment and
//!   indentation are *included* so the span is the verbatim, full-line region a
//!   user edits and `Workspace flush` rewrites — a method's doc comment is part
//!   of its definition. For a standalone `Class >> selector` extension
//!   the same rule applies, anchored at the class-name line.
//! - **end**: the byte immediately after the trailing newline that terminates
//!   the last source line of the body (so the span includes the body and its
//!   trailing newline, per ADR 0082's "start..end including body and trailing
//!   newline"). If the body's last line is the final line of the file with no
//!   trailing newline, the end is clamped to the file length.
//!
//! Definitions can share a line, with a `.` between them: `Object subclass: P x => 1. y => 2`.
//! Then the span is only the method's own part of the line (BT-7141): from its text, or that
//! of its doc comment, to where the next one begins, or to the line's newline. So the spans
//! of two methods never overlap, and one flush can write both.
//!
//! Splicing `source[span]` back into `source` at `span` is therefore an exact
//! no-op: `source[..start] ++ source[span] ++ source[end..] == source`.

use crate::ast::{ClassDefinition, MessageSelector, MethodDefinition, Module};
use crate::source_analysis::{Diagnostic, Span, lex_with_eof, parse};

/// Which side of a class a method lives on.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MethodSide {
    /// An instance method (the default; e.g. `increment => ...`).
    Instance,
    /// A class-side method (`class new: name => ...` or `Class class >> ...`).
    Class,
}

impl MethodSide {
    /// Human-readable name for diagnostics.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            MethodSide::Instance => "instance",
            MethodSide::Class => "class",
        }
    }
}

/// Why a method span could not be resolved.
///
/// Resolution never panics on well-formed *or* malformed input — every failure
/// is one of these structured variants (ADR 0082 acceptance criterion: "Failures
/// (selector not found, ambiguous) return a structured error, never a panic").
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SpanResolveError {
    /// No class with the requested name was found in the source.
    ClassNotFound {
        /// The class name that was searched for.
        class: String,
    },
    /// The class exists but has no method matching `(selector, side)`.
    SelectorNotFound {
        /// The class that was searched.
        class: String,
        /// The selector that was searched for.
        selector: String,
        /// Which side (instance/class) was searched.
        side: MethodSide,
    },
    /// More than one definition matched `(class, selector, side)` — the source
    /// is malformed (duplicate methods) or the resolver cannot disambiguate.
    Ambiguous {
        /// The class that was searched.
        class: String,
        /// The selector that matched more than once.
        selector: String,
        /// Which side (instance/class) was searched.
        side: MethodSide,
        /// How many definitions matched.
        count: usize,
    },
    /// The replacement selector of a rename is not a selector (BT-5728): it
    /// would be spliced into source as text, so it is refused before any
    /// span is resolved. Checked with
    /// [`crate::source_analysis::validate_selector_input`], the one rule.
    InvalidSelector {
        /// The rejected replacement text.
        selector: String,
        /// Why it was rejected.
        reason: String,
    },
}

impl std::fmt::Display for SpanResolveError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            SpanResolveError::ClassNotFound { class } => {
                write!(f, "class `{class}` not found in source")
            }
            SpanResolveError::SelectorNotFound {
                class,
                selector,
                side,
            } => write!(
                f,
                "{side} method `{selector}` not found in class `{class}`",
                side = side.as_str()
            ),
            SpanResolveError::Ambiguous {
                class,
                selector,
                side,
                count,
            } => write!(
                f,
                "{side} method `{selector}` in class `{class}` is ambiguous ({count} definitions)",
                side = side.as_str()
            ),
            SpanResolveError::InvalidSelector { reason, .. } => {
                write!(f, "cannot rename to it: {reason}")
            }
        }
    }
}

impl std::error::Error for SpanResolveError {}

/// Resolves the byte span of a method definition in `source`.
///
/// `class` is the class name (e.g. `"AtomicCounter"`), `selector` is the
/// canonical selector string (e.g. `"increment"`, `"incrementBy:"`, `"at:put:"`,
/// `"+"`), and `side` selects the instance vs class side.
///
/// The returned [`Span`] covers the method definition including its trailing
/// newline; see the module docs for exact boundary semantics. Splicing the
/// span's own bytes back is a guaranteed no-op.
///
/// Parser [`Diagnostic`]s produced while parsing `source` are returned alongside
/// the result so callers can surface parse problems (per the project convention
/// that user-facing operations return `(Result, Vec<Diagnostic>)`). The span
/// `Result` is the resolver's own outcome; an empty diagnostics vector means the
/// source parsed cleanly.
///
/// The `Result` is [`SpanResolveError`] if the class is absent, the selector is
/// absent on the requested side, or the match is ambiguous. Never panics.
pub fn resolve_method_span(
    source: &str,
    class: &str,
    selector: &str,
    side: MethodSide,
) -> (Result<Span, SpanResolveError>, Vec<Diagnostic>) {
    let tokens = lex_with_eof(source);
    let (module, diagnostics) = parse(tokens);
    let result = resolve_in_module(&module, source, class, selector, side);
    (result, diagnostics)
}

/// Resolves against an already-parsed module, avoiding repeated lexing/parsing.
///
/// `pub(crate)` so the corpus round-trip test can parse each file once and
/// resolve many methods against the same [`Module`].
pub(crate) fn resolve_in_module(
    module: &Module,
    source: &str,
    class: &str,
    selector: &str,
    side: MethodSide,
) -> Result<Span, SpanResolveError> {
    let (class_seen, matches) = find_matching_definitions(module, class, selector, side);

    match matches.len() {
        0 if !class_seen => Err(SpanResolveError::ClassNotFound {
            class: class.to_string(),
        }),
        0 => Err(SpanResolveError::SelectorNotFound {
            class: class.to_string(),
            selector: selector.to_string(),
            side,
        }),
        // Each match contributes the *AST span* of its definition (whose end is
        // its last body token or kept comment line; the trailing newline and
        // leading doc comment are added by `definition_span`).
        1 => Ok(definition_span(source, matches[0].resolve_span)),
        count => Err(SpanResolveError::Ambiguous {
            class: class.to_string(),
            selector: selector.to_string(),
            side,
            count,
        }),
    }
}

/// One method definition matched by [`find_matching_definitions`], paired
/// with the span [`resolve_in_module`] should anchor [`definition_span`]
/// from.
///
/// `resolve_span` is NOT always `method.span`: for a standalone
/// `Class >> selector` extension (ADR 0066), `method.span` starts at the
/// SELECTOR token (`increment` in `Counter >> increment => ...`), but the
/// construct's class name and selector can sit on different source lines
/// (nothing in the grammar requires them adjacent) — anchoring from
/// `method.span` alone would then silently drop the class-name line (and
/// any doc comment attached above it) from the resolved definition span.
/// `resolve_span` is always the WIDER `StandaloneMethodDefinition::span`
/// (anchored at the class-name token) for that case; for an ordinary class-body
/// method there is no such outer wrapper, so `resolve_span` is `method.span`,
/// from the method's `@expect` on if it has one ([`span_from_expect`]).
#[derive(Clone, Copy)]
pub(crate) struct MatchedDefinition<'a> {
    /// The matched method's own AST node — its `selector`/`is_sealed`/
    /// `is_internal`/`is_class_method` fields, used by
    /// [`crate::method_source_walker::find_definition_selector_spans`]
    /// (ADR 0114) to resolve the DEFINITION's own bare
    /// selector-token span, which is unaffected by the class-name-vs-
    /// selector line question above (a selector-token walk never needs to
    /// reach back to the class name).
    pub method: &'a MethodDefinition,
    /// The span [`resolve_in_module`] passes to [`definition_span`] — see
    /// this struct's own doc for why it can differ from `method.span`.
    pub resolve_span: Span,
}

/// Every method definition matching `(class, selector, side)` — both
/// ordinary class-body methods and standalone `Class >> selector` extension
/// definitions (ADR 0066) — plus whether `class` was seen in `module` at
/// all. Shared by [`resolve_in_module`] (which needs each match's
/// `resolve_span` to compute the doc-comment-inclusive [`definition_span`])
/// and [`crate::method_source_walker::find_definition_selector_spans`]
/// (ADR 0114), which needs the matched `method`'s own fields
/// instead — so both resolvers agree, by construction, on exactly which
/// method counts as "the" match rather than duplicating this traversal.
pub(crate) fn find_matching_definitions<'a>(
    module: &'a Module,
    class: &str,
    selector: &str,
    side: MethodSide,
) -> (bool, Vec<MatchedDefinition<'a>>) {
    let mut matches: Vec<MatchedDefinition<'a>> = Vec::new();
    let mut class_seen = false;

    for class_def in &module.classes {
        if class_def.name.name.as_str() != class {
            continue;
        }
        class_seen = true;
        collect_matches(class_def, selector, side, &mut matches);
    }

    // Protocol provisions (ADR 0127 §1): a protocol's provided methods are
    // instance-side definitions living inside the protocol body, so a
    // `Protocol >> selector` live patch / removal resolves to the same
    // doc-comment-inclusive full-line span a class-body method does — which
    // is what lets the ChangeLog flush splice a protocol patch into the
    // protocol's own file. Class-side provisions do not exist in v1.
    for protocol in &module.protocols {
        if protocol.name.name.as_str() != class {
            continue;
        }
        class_seen = true;
        if side != MethodSide::Instance {
            continue;
        }
        for method in &protocol.provided_methods {
            if method.selector.matches(selector) {
                matches.push(MatchedDefinition {
                    method,
                    resolve_span: span_from_expect(method.expect.as_ref(), method.span),
                });
            }
        }
    }

    // Standalone `Class >> selector` extension definitions (ADR 0066). These
    // live at module level rather than inside a class body. They count as the
    // same class for span-resolution purposes. `resolve_span` uses the
    // WHOLE standalone construct's own span (anchored at the class-name
    // token), not `standalone.method.span` (anchored at the selector) — see
    // `MatchedDefinition`'s own doc for why that distinction matters.
    for standalone in &module.method_definitions {
        if standalone.class_name.name.as_str() != class {
            continue;
        }
        class_seen = true;
        let standalone_side = if standalone.is_class_method {
            MethodSide::Class
        } else {
            MethodSide::Instance
        };
        if standalone_side == side && standalone.method.selector.matches(selector) {
            matches.push(MatchedDefinition {
                method: &standalone.method,
                resolve_span: standalone.span,
            });
        }
    }

    (class_seen, matches)
}

/// Collects the instance/class method definitions in `class_def` matching
/// the selector and side. `resolve_span` is `method.span` (and the `@expect`)
/// here — an ordinary class-body method has no outer wrapper construct
/// distinct from its own span (see `MatchedDefinition`'s doc for the standalone-extension
/// case where that's NOT true).
fn collect_matches<'a>(
    class_def: &'a ClassDefinition,
    selector: &str,
    side: MethodSide,
    out: &mut Vec<MatchedDefinition<'a>>,
) {
    let methods = match side {
        MethodSide::Instance => &class_def.methods,
        MethodSide::Class => &class_def.class_methods,
    };
    for method in methods {
        if method.selector.matches(selector) {
            out.push(MatchedDefinition {
                method,
                resolve_span: span_from_expect(method.expect.as_ref(), method.span),
            });
        }
    }
}

/// The span of a method or field with the `@expect` that belongs to it, which its AST span
/// leaves out: it stands above it, and the doc comment above that.
pub(crate) fn span_from_expect<A, B>(expect: Option<&(A, B, Span)>, span: Span) -> Span {
    expect.map_or(span, |(_, _, expect)| expect.merge(span))
}

/// Computes the definition span for a method (or a field declaration) whose AST
/// span is `method_span`.
///
/// The start backs up to the beginning of the method's own line (including its
/// indentation) and then across any contiguous preceding `///` doc-comment lines
/// (the method's doc block), so the span includes the doc comment and indentation.
/// The doc comment lives in `MethodDefinition::doc_comment` without a
/// span, so it is located here from the source text rather than the AST. The end
/// extends past the trailing newline of the last body line (ADR 0082). The result
/// is a verbatim slice: splicing it back is an exact no-op. Of a line that it shares,
/// only the method's own part is in it (see the module docs).
#[must_use]
pub fn definition_span(source: &str, method_span: Span) -> Span {
    let own_line = own_line_start(source, method_span);

    let line_end = extend_to_line_end(source, method_span.end());
    let rest = &source[method_span.end() as usize..line_end as usize];
    let after = rest.trim_start();
    // The span of a method does not include the `.` or, for a cast, the `!` that ends it.
    let after = after
        .strip_prefix(['.', '!'])
        .map_or(after, str::trim_start);
    let ends_line = after.is_empty() || after.starts_with("//");
    if let (Some(block_start), true) = (own_line, ends_line) {
        return Span::new(block_start, line_end);
    }

    let start = if let Some(block_start) = own_line {
        // What follows takes this one's place. With less indentation, the parser would
        // take the line below for a part of it.
        let block = &source[block_start as usize..];
        block_start + byte_len(&block[..block.len() - block.trim_start().len()])
    } else {
        method_span.start()
    };
    let left = if ends_line {
        &rest[rest.trim_end_matches(['\n', '\r']).len()..]
    } else {
        after
    };
    Span::new(start, line_end - byte_len(left))
}

/// The start of the line of a definition, and of the `///` comment above it, when nothing
/// else stands before the definition on that line.
pub(crate) fn own_line_start(source: &str, definition: Span) -> Option<u32> {
    let start = line_start(source, definition.start());
    source[start as usize..definition.start() as usize]
        .trim()
        .is_empty()
        .then(|| doc_block_start(source, start))
}

#[expect(
    clippy::cast_possible_truncation,
    reason = "source files over 4GB are not supported (Span uses u32)"
)]
fn byte_len(text: &str) -> u32 {
    text.len() as u32
}

/// Returns the byte offset of the start of the line containing `offset` — the
/// byte just after the preceding newline, or 0 at the start of the file.
///
/// `pub(crate)`: also used by [`crate::source_analysis::method_category`] to
/// locate a `// === Name ===` divider comment's own line when walking
/// backward from a method's header line — the same backward-walk
/// shape as [`doc_block_start`] below, just hunting for a different line kind.
#[expect(
    clippy::cast_possible_truncation,
    reason = "source files over 4GB are not supported (Span uses u32)"
)]
pub(crate) fn line_start(source: &str, offset: u32) -> u32 {
    let bytes = source.as_bytes();
    let mut i = (offset as usize).min(bytes.len());
    while i > 0 && bytes[i - 1] != b'\n' {
        i -= 1;
    }
    i as u32
}

/// Walks backward from `method_line_start` (the start of the method's own line)
/// across contiguous preceding lines that are `///` doc-comment lines, returning
/// the start offset of the earliest such line — i.e. the start of the method's
/// doc block. Stops at the first line that is not a `///` comment (a blank line,
/// a regular `//` comment, or another definition), so only the doc comment
/// directly attached to the method is pulled in.
pub(crate) fn doc_block_start(source: &str, method_line_start: u32) -> u32 {
    let mut start = method_line_start;
    while start > 0 {
        // The line immediately above: from its start up to `start`.
        let prev_line_start = line_start(source, start - 1);
        let line = &source[prev_line_start as usize..start as usize];
        if line.trim_start().starts_with("///") {
            start = prev_line_start;
        } else {
            break;
        }
    }
    start
}

/// Returns the byte offset just past the next newline at or after `offset`,
/// clamped to the source length. If there is no newline before EOF (the final
/// line lacks a trailing newline), returns the source length.
///
/// `pub(crate)`: also used by [`crate::source_analysis::method_category`]
/// to compute a divider comment line's own span once
/// [`line_start`] has located its start.
#[expect(
    clippy::cast_possible_truncation,
    reason = "source files over 4GB are not supported (Span uses u32)"
)]
pub(crate) fn extend_to_line_end(source: &str, offset: u32) -> u32 {
    let bytes = source.as_bytes();
    let len = bytes.len();
    let mut i = (offset as usize).min(len);
    while i < len {
        let b = bytes[i];
        i += 1;
        if b == b'\n' {
            break;
        }
    }
    i as u32
}

/// Selector matching helper. Compares the canonical selector string.
trait SelectorMatch {
    fn matches(&self, selector: &str) -> bool;
}

impl SelectorMatch for MessageSelector {
    fn matches(&self, selector: &str) -> bool {
        self.name().as_str() == selector
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// In-crate fixture mirroring the shapes the resolver must handle: a
    /// class-side keyword method, an instance method, a keyword method with a
    /// multi-line body, and an instance method preceded by a doc comment.
    ///
    /// An inline string (rather than `include_str!` of `stdlib/src/*.bt`) keeps
    /// these unit tests self-contained so the crate still compiles from a source
    /// distribution that omits the workspace `stdlib/` directory. The full
    /// stdlib + `examples/` corpus is exercised by the corpus round-trip tests,
    /// which read those files at runtime and skip when absent.
    const ATOMIC: &str = "\
typed Object subclass: AtomicCounter

  /// Create a new named counter starting at 0 (class method).
  class sealed new: name :: Symbol -> AtomicCounter =>
    (Erlang beamtalk_atomic_counter) new: name

  /// Atomically add 1. Returns the new value.
  increment -> Integer => (Erlang beamtalk_atomic_counter) increment: self

  /// Atomically add N. Returns the new value.
  incrementBy: n :: Integer -> Integer =>
    (Erlang beamtalk_atomic_counter) incrementBy: self by: n

  /// Read the current value.
  value -> Integer => (Erlang beamtalk_atomic_counter) readValue: self
";

    /// Test helper: resolve and assert there were no parse diagnostics, then
    /// return the span result.
    fn resolve(
        source: &str,
        class: &str,
        selector: &str,
        side: MethodSide,
    ) -> Result<Span, SpanResolveError> {
        let (result, diagnostics) = resolve_method_span(source, class, selector, side);
        assert!(
            diagnostics.is_empty(),
            "fixture should parse cleanly, got diagnostics: {diagnostics:?}"
        );
        result
    }

    #[test]
    fn resolves_protocol_provided_method() {
        // ADR 0127 §1: a protocol's provision resolves like a class method,
        // and a required signature (no body) is not a match.
        let src = "\
Protocol define: Greetable
  greeting -> Integer

  /// One more than the greeting.
  greetingPlusOne -> Integer => self greeting + 1
";
        let span = resolve(src, "Greetable", "greetingPlusOne", MethodSide::Instance)
            .expect("provision should resolve");
        let text = &src[span.as_range()];
        assert!(text.starts_with("  /// One more"), "got: {text:?}");
        assert!(text.ends_with('\n'), "got: {text:?}");
        assert!(matches!(
            resolve(src, "Greetable", "greeting", MethodSide::Instance),
            Err(SpanResolveError::SelectorNotFound { .. })
        ));
        assert!(matches!(
            resolve(src, "Greetable", "greetingPlusOne", MethodSide::Class),
            Err(SpanResolveError::SelectorNotFound { .. })
        ));
    }

    /// BT-7141: what is left of a source without the method.
    #[test]
    fn a_method_on_a_shared_line_is_only_its_own_part() {
        use MethodSide::{Class, Instance};
        let line = "Object subclass: P x => 1. class y => (2). z: a => a foo: 3";
        let cases = [
            (
                line,
                "x",
                Instance,
                "Object subclass: P class y => (2). z: a => a foo: 3",
            ),
            (
                line,
                "y",
                Class,
                "Object subclass: P x => 1. z: a => a foo: 3",
            ),
            (
                line,
                "z:",
                Instance,
                "Object subclass: P x => 1. class y => (2). ",
            ),
            (
                "Object subclass: P x => 1",
                "x",
                Instance,
                "Object subclass: P ",
            ),
            // The rest of the file keeps its lines, also with Windows line ends.
            (
                "Object subclass: P x => 1. y => 2 // Two.\r\n  z => 3\r\n",
                "y",
                Instance,
                "Object subclass: P x => 1. \r\n  z => 3\r\n",
            ),
            (
                "Object subclass: P\n\n  /// One.\n  x => 1. y => 2.\n  z => 3\n",
                "x",
                Instance,
                "Object subclass: P\n\n  y => 2.\n  z => 3\n",
            ),
            (
                "Object subclass: P\n  x => 1. y =>\n    2\n  z => 3\n",
                "y",
                Instance,
                "Object subclass: P\n  x => 1. \n  z => 3\n",
            ),
            // On a line of its own it takes the whole line, with its `.` and comment.
            (
                "Object subclass: P\n  x => 1. // One.\n  y => 2\n",
                "x",
                Instance,
                "Object subclass: P\n  y => 2\n",
            ),
        ];
        for (source, selector, side, left) in cases {
            let span = resolve_method_span(source, "P", selector, side)
                .0
                .unwrap_or_else(|e| panic!("{selector} of {source:?}: {e}"));
            assert_eq!(splice(source, span, ""), left, "{selector} of {source:?}");
            let methods = |text: &str| {
                let (module, _) = parse(lex_with_eof(text));
                module.classes[0].methods.len() + module.classes[0].class_methods.len()
            };
            assert_eq!(methods(left), methods(source) - 1, "{left:?}");
        }
    }

    /// The texts of the methods of `text` in their order, or `None` with a syntax error.
    fn method_texts(text: &str) -> Option<Vec<String>> {
        let (module, diagnostics) = parse(lex_with_eof(text));
        if diagnostics
            .iter()
            .any(|d| d.severity == crate::source_analysis::Severity::Error)
        {
            return None;
        }
        let mut found: Vec<(u32, String)> = module
            .classes
            .iter()
            .flat_map(|c| c.methods.iter().chain(&c.class_methods))
            .chain(module.protocols.iter().flat_map(|p| &p.provided_methods))
            .map(|m| {
                (
                    m.span.start(),
                    text[m.span.start() as usize..m.span.end() as usize].to_string(),
                )
            })
            .collect();
        found.sort();
        Some(found.into_iter().map(|(_, m)| m).collect::<Vec<_>>())
    }

    /// `method` and what separates it from the next. The `!` of a cast stands for the `.`.
    fn ended(method: &str, by: &str) -> String {
        let by = if method.ends_with('!') && by.trim_start().starts_with('.') {
            by.replacen('.', "", 1)
        } else {
            by.to_string()
        };
        format!("{method}{by}")
    }

    /// BT-7141: generated layouts of three methods. Whichever one is taken out, the text of
    /// everything else is still there, and still means the same.
    #[test]
    fn a_removed_method_takes_nothing_else_with_it() {
        const METHODS: [(&str, &str, MethodSide); 10] = [
            ("a1 => self foo; bar: 1; + 2", "a1", MethodSide::Instance),
            ("class b1 => \"b. b2 => 2 // no\"", "b1", MethodSide::Class),
            ("c1: x => x foo. ^x bar", "c1:", MethodSide::Instance),
            ("d1 => [:x | x. 3.5]", "d1", MethodSide::Instance),
            ("+ other => other", "+", MethodSide::Instance),
            ("e1 => #(1, $.)", "e1", MethodSide::Instance),
            ("@expect dnu class f1 => 1 nope", "f1", MethodSide::Class),
            ("g1 =>\n    3 foo.\n    4", "g1", MethodSide::Instance),
            ("h1 => self foo: 1!", "h1", MethodSide::Instance),
            (
                "i1 =>\n    3 foo!\n    self poke: 4!",
                "i1",
                MethodSide::Instance,
            ),
        ];
        const BETWEEN: [&str; 5] = [". ", " .    ", ".\n  ", "\n\n  ", " // n. z => 1\n  "];
        const HEADS: [&str; 4] = [
            "Value subclass: P ",
            "Value subclass: P\n  ",
            "Value subclass: P\n\n  /// Doc. z => 1\n  ",
            "Protocol define: P\n  ",
        ];
        const TAILS: [&str; 4] = ["", ".", "\n", "\n\nValue subclass: Q a1 => 9. b1 => 8\n"];

        let mut removals = 0;
        let mut wrong = Vec::new();
        for (n, head) in HEADS.iter().enumerate() {
            for case in 0..TAILS.len() * BETWEEN.len() * BETWEEN.len() * METHODS.len() * 2 {
                let mut rest = case;
                let mut pick = |len: usize| {
                    let picked = rest % len;
                    rest /= len;
                    picked
                };
                let (tail, first, second) = (
                    TAILS[pick(TAILS.len())],
                    BETWEEN[pick(BETWEEN.len())],
                    BETWEEN[pick(BETWEEN.len())],
                );
                let shift = pick(METHODS.len());
                let eol = ["\n", "\r\n"][pick(2)];
                let members = [0, 1, 2 + n].map(|i| METHODS[(shift + i) % METHODS.len()]);
                if head.starts_with("Protocol")
                    && members.iter().any(|(.., side)| *side == MethodSide::Class)
                {
                    continue;
                }
                let [a, b, c] = members.map(|(text, ..)| text);
                let (a, b, c) = (ended(a, first), ended(b, second), ended(c, tail));
                let source = format!("{head}{a}{b}{c}").replace('\n', eol);
                let Some(all) = method_texts(&source) else {
                    wrong.push(format!("does not parse: {source:?}"));
                    continue;
                };
                for (i, (text, selector, side)) in members.iter().enumerate() {
                    removals += 1;
                    let (span, _) = resolve_method_span(&source, "P", selector, *side);
                    let Ok(span) = span else {
                        wrong.push(format!("{selector} is not found: {source:?}"));
                        continue;
                    };
                    let left = splice(&source, span, "");
                    let mut others = all.clone();
                    others.remove(i);
                    let class = head.lines().next().unwrap().trim_end();
                    let end = tail.trim_start_matches(['.', '\n']).replace('\n', eol);
                    let is_right = method_texts(&left) == Some(others)
                        && !left.contains(&text.replace('\n', eol))
                        && left.starts_with(class)
                        && left.ends_with(&end);
                    if !is_right {
                        wrong.push(format!("{selector}: {source:?} -> {left:?}"));
                    }
                }
            }
        }
        assert!(
            wrong.is_empty(),
            "{} of {removals}:\n{}",
            wrong.len(),
            wrong[..wrong.len().min(20)].join("\n")
        );
        assert!(removals > 5_000, "{removals}");
    }

    #[test]
    fn resolves_instance_method() {
        let span = resolve(ATOMIC, "AtomicCounter", "increment", MethodSide::Instance)
            .expect("increment should resolve");
        let text = &ATOMIC[span.as_range()];
        // The span is the verbatim full-line slice: indented doc comment first,
        // then the method, through the trailing newline.
        assert!(
            text.starts_with("  /// Atomically add 1"),
            "span starts at the indented doc line: {text:?}"
        );
        assert!(text.contains("increment -> Integer =>"), "got: {text:?}");
        assert!(
            text.ends_with('\n'),
            "span should include trailing newline: {text:?}"
        );
        // No-op splice is identity.
        assert_eq!(splice(ATOMIC, span, text), ATOMIC);
    }

    #[test]
    fn resolves_keyword_method() {
        let span = resolve(
            ATOMIC,
            "AtomicCounter",
            "incrementBy:",
            MethodSide::Instance,
        )
        .expect("incrementBy: should resolve");
        let text = &ATOMIC[span.as_range()];
        assert!(
            text.contains("/// Atomically add N"),
            "doc included: {text:?}"
        );
        assert!(text.contains("incrementBy: n :: Integer"), "got: {text:?}");
        // Multi-line body: the `=>` is on one line, the call on the next.
        assert!(
            text.contains("by: n"),
            "should cover full multi-line body: {text:?}"
        );
        assert!(text.ends_with('\n'));
        assert_eq!(splice(ATOMIC, span, text), ATOMIC);
    }

    #[test]
    fn resolves_class_method() {
        let span = resolve(ATOMIC, "AtomicCounter", "new:", MethodSide::Class)
            .expect("class new: should resolve");
        let text = &ATOMIC[span.as_range()];
        assert!(
            text.contains("/// Create a new named counter"),
            "doc included: {text:?}"
        );
        assert!(text.contains("class sealed new: name"), "got: {text:?}");
        assert!(text.ends_with('\n'));
        assert_eq!(splice(ATOMIC, span, text), ATOMIC);
    }

    #[test]
    fn instance_and_class_sides_are_distinct() {
        // `new:` only exists on the class side; asking for it as an instance
        // method must miss.
        let err = resolve(ATOMIC, "AtomicCounter", "new:", MethodSide::Instance)
            .expect_err("new: is class-side only");
        assert!(matches!(err, SpanResolveError::SelectorNotFound { .. }));
    }

    #[test]
    fn class_not_found_is_structured_error() {
        let err = resolve(ATOMIC, "NoSuchClass", "increment", MethodSide::Instance)
            .expect_err("missing class");
        assert_eq!(
            err,
            SpanResolveError::ClassNotFound {
                class: "NoSuchClass".to_string()
            }
        );
    }

    #[test]
    fn selector_not_found_is_structured_error() {
        let err = resolve(
            ATOMIC,
            "AtomicCounter",
            "noSuchSelector",
            MethodSide::Instance,
        )
        .expect_err("missing selector");
        assert_eq!(
            err,
            SpanResolveError::SelectorNotFound {
                class: "AtomicCounter".to_string(),
                selector: "noSuchSelector".to_string(),
                side: MethodSide::Instance,
            }
        );
    }

    #[test]
    fn ambiguous_duplicate_method_is_structured_error() {
        // Two methods with the same selector on the same side.
        let src = "Object subclass: Dup\n  foo => 1\n  foo => 2\n";
        let err = resolve(src, "Dup", "foo", MethodSide::Instance).expect_err("duplicate foo");
        assert_eq!(
            err,
            SpanResolveError::Ambiguous {
                class: "Dup".to_string(),
                selector: "foo".to_string(),
                side: MethodSide::Instance,
                count: 2,
            }
        );
    }

    #[test]
    fn binary_selector_method() {
        let src = "Object subclass: Vec\n  + other => self\n";
        let span = resolve(src, "Vec", "+", MethodSide::Instance).expect("+ should resolve");
        let text = &src[span.as_range()];
        // No doc comment: the span starts at the method's own indentation.
        assert_eq!(text, "  + other => self\n", "got: {text:?}");
        assert_eq!(splice(src, span, text), src);
    }

    #[test]
    fn last_method_without_trailing_newline_clamps_to_eof() {
        let src = "Object subclass: Tail\n  done => 42";
        let span = resolve(src, "Tail", "done", MethodSide::Instance).expect("done resolves");
        assert_eq!(span.end() as usize, src.len());
        let text = &src[span.as_range()];
        assert_eq!(splice(src, span, text), src);
    }

    #[test]
    fn doc_comment_is_included_in_span() {
        // A method's leading doc comment is part of its definition span so the
        // editor and `Workspace flush` operate on the same verbatim region —
        // excluding it would let flush duplicate the doc.
        let span = resolve(ATOMIC, "AtomicCounter", "value", MethodSide::Instance)
            .expect("value resolves");
        let text = &ATOMIC[span.as_range()];
        assert!(
            text.starts_with("  /// Read the current value."),
            "doc comment included, indented: {text:?}"
        );
        assert!(text.contains("value -> Integer =>"));
        // Verbatim full-line slice: round-trips exactly.
        assert_eq!(splice(ATOMIC, span, text), ATOMIC);
    }

    #[test]
    fn an_expect_and_the_doc_comment_above_it_are_in_the_span() {
        for header in ["one => 1", "class one => 1"] {
            let method = format!("  /// One.\n  @expect unused\n  {header}\n");
            let src =
                format!("Object subclass: C\n  zero => 0\n\n  // Note.\n{method}\n  two => 2\n");
            let side = if header.starts_with("class") {
                MethodSide::Class
            } else {
                MethodSide::Instance
            };
            let span = resolve(&src, "C", "one", side).expect("one resolves");
            assert_eq!(&src[span.as_range()], method);
        }
        let src = "Protocol define: P\n\n  /// One.\n  @expect unused\n  one => 1\n";
        let span = resolve(src, "P", "one", MethodSide::Instance).expect("one resolves");
        assert_eq!(
            &src[span.as_range()],
            "  /// One.\n  @expect unused\n  one => 1\n"
        );
        let method = "/// One.\n@expect unused\nC >> one => 1\n";
        let src = format!("Object subclass: C\n  zero => 0\n\n// Note.\n{method}");
        let span = resolve(&src, "C", "one", MethodSide::Instance).expect("one resolves");
        assert_eq!(&src[span.as_range()], method);
    }

    #[test]
    fn span_without_doc_starts_at_indentation() {
        // No leading comment: the span still backs up to the method's own
        // indentation so the splice carries it.
        let src = "Object subclass: C\n  foo => 1\n";
        let span = resolve(src, "C", "foo", MethodSide::Instance).expect("foo resolves");
        assert_eq!(&src[span.as_range()], "  foo => 1\n");
    }

    #[test]
    fn standalone_extension_span_is_anchored_at_class_name_not_selector() {
        // A standalone `Class >> selector` extension's class
        // name and its `>> selector` can sit on different source lines —
        // nothing in the grammar requires them adjacent. `find_matching_
        // definitions`'s `resolve_span` must anchor `definition_span` from
        // the WHOLE standalone construct's own span (class-name-rooted),
        // not `MethodDefinition::span` alone (selector-rooted) — using the
        // latter silently dropped the class-name line (and any doc comment
        // above it) from the resolved span, corrupting `Workspace flush`'s
        // splice target for this (admittedly rare) formatting.
        let src = "Object subclass: Counter\n  x => 1\n\nCounter\n  >> increment => self\n";
        let span =
            resolve(src, "Counter", "increment", MethodSide::Instance).expect("increment resolves");
        assert_eq!(&src[span.as_range()], "Counter\n  >> increment => self\n");
        assert_eq!(splice(src, span, &src[span.as_range()]), src);
    }

    #[test]
    fn replacing_a_doc_commented_method_does_not_duplicate_the_doc() {
        // Guards against editing a doc-commented method and flushing
        // duplicating the doc and mangling the next method. With the
        // doc-inclusive span, splicing the edited verbatim slice round-trips.
        let src = "Actor subclass: Counter\n\
                   \x20 /// Decrease by one.\n\
                   \x20 decrement -> Integer => self.value := self.value - 1\n\
                   \n\
                   \x20 /// The next thing.\n\
                   \x20 next => 2\n";
        let span =
            resolve(src, "Counter", "decrement", MethodSide::Instance).expect("decrement resolves");
        // What the editor sends back: the verbatim slice with only the body changed.
        let edited =
            "  /// Decrease by one.\n  decrement -> Integer => self.value := self.value - 2\n";
        let out = splice(src, span, edited);
        assert_eq!(
            out,
            "Actor subclass: Counter\n\
             \x20 /// Decrease by one.\n\
             \x20 decrement -> Integer => self.value := self.value - 2\n\
             \n\
             \x20 /// The next thing.\n\
             \x20 next => 2\n"
        );
        // The doc appears exactly once and the following method is intact.
        assert_eq!(out.matches("/// Decrease by one.").count(), 1);
        assert!(out.contains("  /// The next thing.\n  next => 2\n"));
    }

    #[test]
    fn returns_parser_diagnostics_alongside_result() {
        // A user-facing operation surfaces parse problems rather than swallowing
        // them. The class still resolves; the diagnostics carry the parse issue.
        let src = "Object subclass: Broken\n  ok => 1\n  bad => @@@\n";
        let (result, diagnostics) = resolve_method_span(src, "Broken", "ok", MethodSide::Instance);
        assert!(result.is_ok(), "ok method should still resolve: {result:?}");
        assert!(
            !diagnostics.is_empty(),
            "malformed body should produce parse diagnostics"
        );
    }

    /// Test helper: replace `span` in `source` with `replacement`.
    fn splice(source: &str, span: Span, replacement: &str) -> String {
        let mut out = String::with_capacity(source.len());
        out.push_str(&source[..span.start() as usize]);
        out.push_str(replacement);
        out.push_str(&source[span.end() as usize..]);
        out
    }
}
