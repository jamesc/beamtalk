// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Byte-span resolver for a class's header + state declarations (ADR 0082
//! extension).
//!
//! **DDD Context:** Source Analysis (Compilation context per ADR 0082).
//!
//! Given the source text of a `.bt` file and a target class name,
//! [`resolve_class_span`] returns the byte span of that class's declaration
//! line through its last `state:`/`field:` declaration — **never** its
//! methods.
//!
//! # Why this exists, and why it stops before the methods
//!
//! The cockpit `:def` tab's "Compile" action recompiles a small,
//! *synthesized* skeleton of an already-loaded class:
//! `beamtalk_repl_ops_browse:class_definition_text/7` builds it purely from
//! runtime reflection — `{modifier keywords }{Superclass} subclass: {Name}`
//! plus one `field:`/`state:` line (with its own `:: Type` annotation where
//! declared) per instance variable — and explicitly carries **no method
//! bodies** ("Pharo convention", per that function's own doc). This resolver
//! exists to compute the byte range in the on-disk file that a `Workspace
//! flush` of that skeleton is allowed to touch: this module's own
//! [`resolve_class_in_module`] doc and test suite are the record of *why*
//! the span must never reach past the last state declaration.
//!
//! Naively using the whole `ClassDefinition::span` (header through the last
//! *method*) would make a flush splice the header+state skeleton over the
//! header+state+**all methods** region — permanently erasing every method's
//! source from the file on disk. This module's span deliberately ends at
//! the last `state:`/`field:` declaration (or the header line itself, when
//! there is none) specifically so a flush can never reach a method.
//!
//! `state:`/`field:` declarations are legal Beamtalk anywhere in a class body
//! (interleaved with, or after, methods), so "the last state declaration"
//! must be read positionally, not by parse-list order, and is additionally
//! clamped to never extend past the start of the *first* method (instance or
//! class-side) in the class — even if that means excluding a state
//! declaration that textually follows an earlier method. See this module's
//! test `excludes_a_method_that_precedes_a_later_state_declaration`.
//!
//! This span backs the CHANGES-dock diff
//! (`beamtalk_workspace_changelog_views:disk_class_body/2`, read-only) and,
//! because the skeleton itself is round-trip-safe (modifier keywords, the
//! `field:`/`state:` keyword choice, and `::` type annotations all
//! survive a resubmit — see `class_definition_text/7`),
//! `beamtalk_repl_loader_changelog_entries:add_class_def_flushability/2` also uses it to mark a
//! `'class-def'` `ChangeEntry` `flushable: true` and to compute the actual
//! `Workspace flush` splice region. This module's own "never reaches a
//! method" guarantee (above) is exactly what makes that splice safe: a class
//! with all its `state:`/`field:` declarations positioned before its first
//! method round-trips losslessly; a class with a `state:`/`field:`
//! declaration positioned *after* a method has that declaration excluded
//! from the span by the same clamp (see
//! `excludes_a_method_that_precedes_a_later_state_declaration` below) — safe
//! for the read-only diff, but means such a class's full current field list
//! (from reflection) is not byte-reconstructable from this span alone.
//! Splicing a live-reflected skeleton (which lists every field regardless of
//! position) into a span that excludes a trailing field would duplicate that
//! field's declaration rather than losing it. `beamtalk_repl_loader:
//! class_def_span_contains_all_state_fields/3` guards the flush path
//! against exactly this: it compares
//! the field set [`class_state_field_defaults`] reports for the whole disk
//! file against the field set it reports for just the resolved span, and
//! refuses to flush whenever a field lies outside the span this module
//! resolves.
//!
//! # Span boundaries — also EXCLUDES the doc comment
//!
//! Unlike [`crate::source_analysis::method_span::resolve_method_span`], which
//! pulls a method's leading `///` doc comment into its span (the
//! method editor round-trips the whole definition, doc comment included),
//! this resolver's span starts at the class's own declaration line and never
//! backs up across `///` lines. The `:def` tab's skeleton never carries the
//! doc comment either (it is a separate, independently-fetched surface —
//! `browse_class_definition/1`'s `comment` field, rendered as "Class
//! comment" per `workspace_live.ex`'s `doc_summary_label/1`).
//!
//! - **start**: the beginning of the class's own declaration line (including
//!   indentation and any leading modifier keywords, which are part of
//!   `ClassDefinition::span`). A file-level license header, a plain `//`
//!   comment, or the class's own `///` doc comment above it are never pulled
//!   in.
//! - **end**: when the class declares at least one `state:`/`field:`, the
//!   byte immediately after the trailing newline of the *last* declaration's
//!   own line. When it declares none, the end of the declaration line itself
//!   (the header is always a single line by this codebase's convention —
//!   every example in `stdlib/src/*.bt` is one line, however many modifier
//!   keywords or type parameters it carries).
//!
//! Splicing `source[span]` back into `source` at `span` is an exact no-op,
//! same guarantee as the method-span resolver — and, unlike a first version
//! of this module, is also guaranteed to never include a method's bytes.

use crate::ast::ClassDefinition;
use crate::source_analysis::method_span::{extend_to_line_end, line_start};
use crate::source_analysis::{Diagnostic, Span, lex_with_eof, parse};

/// Why a class span could not be resolved. Never panics on well-formed or
/// malformed input.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ClassSpanResolveError {
    /// No class with the requested name was found in the source.
    ClassNotFound {
        /// The class name that was searched for.
        class: String,
    },
    /// More than one class definition matched the requested name — the
    /// source is malformed (duplicate class declarations) or the resolver
    /// cannot disambiguate.
    Ambiguous {
        /// The class name that matched more than once.
        class: String,
        /// How many definitions matched.
        count: usize,
    },
}

impl std::fmt::Display for ClassSpanResolveError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ClassSpanResolveError::ClassNotFound { class } => {
                write!(f, "class `{class}` not found in source")
            }
            ClassSpanResolveError::Ambiguous { class, count } => {
                write!(f, "class `{class}` is ambiguous ({count} definitions)")
            }
        }
    }
}

impl std::error::Error for ClassSpanResolveError {}

/// Resolve the byte span of `class`'s declaration line through its last
/// `state:`/`field:` declaration in `source` (ADR 0082 extension).
///
/// See the module doc for why this stops before any method — it is the
/// load-bearing property of this resolver. Parser [`Diagnostic`]s produced
/// while parsing `source` are returned alongside the result, same convention
/// as `resolve_method_span`.
pub fn resolve_class_span(
    source: &str,
    class: &str,
) -> (Result<Span, ClassSpanResolveError>, Vec<Diagnostic>) {
    let tokens = lex_with_eof(source);
    let (module, diagnostics) = parse(tokens);
    let result = find_class_def(&module, class)
        .map(|class_def| class_header_and_state_span(source, class_def));
    (result, diagnostics)
}

/// Where a new method of `class` (a class or a protocol) goes in `source`: the
/// byte offset of the line after the last line of its body.
///
/// Whatever follows the body, such as a type alias or a `Class >> selector`
/// definition, ends it for the parser, so a method written further down is not
/// part of the class and the file no longer parses (BT-6940). Indented comment
/// lines directly below the last member belong to the body.
///
/// The offset is the end of the source when the body's last line has no newline.
pub fn resolve_method_insertion(
    source: &str,
    class: &str,
) -> (Result<u32, ClassSpanResolveError>, Vec<Diagnostic>) {
    let (module, diagnostics) = parse(lex_with_eof(source));
    let protocol = module
        .protocols
        .iter()
        .find(|protocol| protocol.name.name.as_str() == class);
    let body = match protocol {
        Some(protocol) => Ok(protocol.span),
        None => find_class_def(&module, class).map(|class_def| class_def.span),
    };
    let insertion = body.map(|span| {
        let mut end = extend_to_line_end(source, span.end());
        loop {
            let line = source[end as usize..].split_inclusive('\n').next();
            match line {
                Some(line) if is_indented_comment(line) => end = extend_to_line_end(source, end),
                _ => break end,
            }
        }
    });
    (insertion, diagnostics)
}

/// A `///` line documents the definition after it, so it is not part of the body.
fn is_indented_comment(line: &str) -> bool {
    let text = line.trim_start();
    line.starts_with([' ', '\t']) && text.starts_with("//") && !text.starts_with("///")
}

/// For every `state:`/`field:` declaration of `class` in `source`, its field
/// name and whether it carries a default value (ADR 0082 extension).
///
/// Backs `beamtalk_repl_loader:class_def_source_is_skeleton_shaped/2`'s
/// sibling safety check: a `'class-def'` `ChangeLog` entry's resubmitted
/// skeleton (`beamtalk_repl_ops_browse:class_definition_text/7`) is built
/// from LIVE runtime reflection, which recovers a compiled class's field
/// *default-value TEXT* for no class at all — only `__beamtalk_meta/0`'s
/// `field_has_default` boolean says whether one exists, never what it is
/// (`beamtalk_class_builder`-created classes are the sole exception, and
/// those are file-less — never reach a flushable `'class-def'` entry in the
/// first place, since `class_source_file/1` requires a real `sourceFile`).
/// So a skeleton resubmitted for ANY real, file-backed class always renders
/// `default => null` for every field, even when the on-disk declaration has
/// one — silently deleting it on splice. The loader calls this function
/// against BOTH the on-disk source and the candidate replacement text and
/// refuses to flush when a field that had a default on disk does not have
/// one in the candidate — see that function's doc for the comparison.
///
/// Returns `None` when `class` cannot be uniquely resolved in `source` (not
/// found, or ambiguous) — same failure shape as [`resolve_class_span`]; the
/// caller treats that as "cannot confirm safety" and refuses to flush.
pub fn class_state_field_defaults(source: &str, class: &str) -> Option<Vec<(String, bool)>> {
    let tokens = lex_with_eof(source);
    let (module, _diagnostics) = parse(tokens);
    let class_def = find_class_def(&module, class).ok()?;
    Some(
        class_def
            .state
            .iter()
            .map(|s| (s.name.name.to_string(), s.default_value.is_some()))
            .collect(),
    )
}

fn find_class_def<'a>(
    module: &'a crate::ast::Module,
    class: &str,
) -> Result<&'a ClassDefinition, ClassSpanResolveError> {
    let matches: Vec<&ClassDefinition> = module
        .classes
        .iter()
        .filter(|class_def| class_def.name.name.as_str() == class)
        .collect();

    match matches.len() {
        0 => Err(ClassSpanResolveError::ClassNotFound {
            class: class.to_string(),
        }),
        1 => Ok(matches[0]),
        count => Err(ClassSpanResolveError::Ambiguous {
            class: class.to_string(),
            count,
        }),
    }
}

/// Computes the header+state span for `class_def`. See the module doc's
/// "Span boundaries" section — this is the one function responsible for the
/// "never reaches a method" guarantee the whole module exists for.
///
/// `class_def.state` is a parse-order list, not necessarily a *positional*
/// ordering relative to methods: Beamtalk legally allows `state:`/`field:`
/// declarations interleaved with or placed after methods (see
/// `crates/beamtalk-core/src/source_analysis/parser/tests/expression_tests.rs::class_state_after_methods`
/// / `class_members_fully_interleaved`). Naively extending to
/// `state.last()`'s line end can therefore land past an earlier method's
/// start. The end is clamped to the start of the first method (instance or
/// class-side) in the class, whichever comes first — this can trim off a
/// state declaration that textually follows that method, but never
/// compromises the "never reaches a method" guarantee.
fn class_header_and_state_span(source: &str, class_def: &ClassDefinition) -> Span {
    let header_line_start = line_start(source, class_def.span.start());

    let candidate_end = match class_def.state.iter().map(|s| s.span.end()).max() {
        Some(last_state_end) => extend_to_line_end(source, last_state_end),
        // No state declarations: the span is just the (single-line, by
        // convention) header line itself.
        None => extend_to_line_end(source, header_line_start),
    };

    let first_method_start = class_def
        .methods
        .iter()
        .chain(class_def.class_methods.iter())
        .map(|m| m.span.start())
        .min();

    let end = match first_method_start {
        Some(method_start) if method_start < candidate_end => line_start(source, method_start),
        _ => candidate_end,
    };

    Span::new(header_line_start, end)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn splice(source: &str, span: Span, replacement: &str) -> String {
        let mut out = String::new();
        out.push_str(&source[..span.start() as usize]);
        out.push_str(replacement);
        out.push_str(&source[span.end() as usize..]);
        out
    }

    #[test]
    fn resolves_class_with_no_state_or_methods() {
        let source = "Object subclass: Counter\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        assert_eq!(&source[span.start() as usize..span.end() as usize], source);
    }

    #[test]
    fn resolves_header_and_state_only() {
        let source = "Object subclass: Counter\n  state: count = 0\n  state: step = 1\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        assert_eq!(&source[span.start() as usize..span.end() as usize], source);
    }

    /// The load-bearing guarantee this whole module exists for: a class with
    /// methods must have a span that stops at the last state declaration, so
    /// splicing a header+state-only replacement into it can never touch —
    /// let alone delete — a method's source.
    #[test]
    fn excludes_methods_even_though_they_share_the_class_ast_span() {
        let source = "Object subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n\n  class new => self basicNew\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Object subclass: Counter\n  state: count = 0\n");
        assert!(!slice.contains("increment"));
        assert!(!slice.contains("class new"));
    }

    /// Regression: a `state:`/`field:` declaration that textually follows
    /// a method must
    /// not pull that method into the span. `class_def.state.last()` alone
    /// (parse-order, not position-order relative to methods) would extend
    /// the span through `increment` here — see this codebase's parser tests
    /// `class_state_after_methods` / `class_members_fully_interleaved` for
    /// why this input is legal Beamtalk that must be handled correctly, not
    /// rejected.
    #[test]
    fn excludes_a_method_that_precedes_a_later_state_declaration() {
        let source = "Actor subclass: Counter\n  increment => self.value := self.value + 1\n  state: value = 0\n  getValue => ^self.value\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Actor subclass: Counter\n");
        assert!(!slice.contains("increment"));
        assert!(!slice.contains("state: value"));
        assert!(!slice.contains("getValue"));
    }

    #[test]
    fn excludes_methods_when_class_has_no_state_at_all() {
        let source = "Object subclass: Greeter\n  greet => 'hello'\n";
        let (result, _diags) = resolve_class_span(source, "Greeter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert_eq!(slice, "Object subclass: Greeter\n");
        assert!(!slice.contains("greet"));
    }

    #[test]
    fn excludes_license_header_and_doc_comment() {
        // Unlike a method's span, the class span must NOT pull in the leading
        // `///` doc comment — see the module doc: the cockpit `:def` tab
        // never resubmits the doc comment either.
        let source = "// Copyright 2026\n// SPDX-License-Identifier: Apache-2.0\n\n/// A counter.\nObject subclass: Counter\n  state: count = 0\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let slice = &source[span.start() as usize..span.end() as usize];
        assert!(
            slice.starts_with("Object subclass: Counter"),
            "got: {slice:?}"
        );
        assert!(!slice.contains("Copyright"));
        assert!(!slice.contains("A counter."));
    }

    #[test]
    fn splicing_a_new_definition_preserves_doc_comment_and_methods_on_disk() {
        // The end-to-end guarantee the exclusions above exist for: splicing a
        // `:def`-tab-style replacement (no doc comment, no methods) into the
        // resolved span must leave both untouched.
        let source = "/// Original doc.\nObject subclass: Counter\n  state: count = 0\n\n  increment => self.count := self.count + 1\n";
        let (result, _diags) = resolve_class_span(source, "Counter");
        let span = result.expect("class should resolve");
        let spliced = splice(
            source,
            span,
            "Object subclass: Counter\n  state: count = 1\n",
        );
        assert_eq!(
            spliced,
            "/// Original doc.\nObject subclass: Counter\n  state: count = 1\n\n  increment => self.count := self.count + 1\n"
        );
    }

    #[test]
    fn class_not_found_is_structured_error() {
        let source = "Object subclass: Counter\n  state: count = 0\n";
        let (result, _diags) = resolve_class_span(source, "Missing");
        assert_eq!(
            result,
            Err(ClassSpanResolveError::ClassNotFound {
                class: "Missing".to_string()
            })
        );
    }

    // --- resolve_method_insertion tests (BT-6940) ---

    /// `|` marks the expected offset.
    #[track_caller]
    fn assert_insertion(name: &str, marked: &str) {
        let expected = marked.find('|').expect("a marked offset");
        let source = marked.replacen('|', "", 1);
        let (offset, _diagnostics) = resolve_method_insertion(&source, name);
        assert_eq!(offset.map(|o| o as usize), Ok(expected), "in {source:?}");
    }

    #[test]
    fn method_insertion_is_the_end_of_the_class_body() {
        for marked in [
            "Value subclass: A\n\n  one => 1\n|",
            "Value subclass: A\n\n  one => 1|",
            "Value subclass: A\n\n  one => 1\n|\n\n",
            "Value subclass: A\n|",
            "Value subclass: A\n|type S = #plus\n",
            "Value subclass: A\n  field: size = 0\n|\ntype S = #plus\n",
            "Value subclass: A\n\n  one => 1\n|\n/// Doc.\ntype S = #plus\n",
            "Value subclass: A\n\n  one => 1\n|\nA >> two => 2\n",
            "Value subclass: A\n\n  one => 1\n|\nA class >> two => 2\n",
            "Value subclass: A\n\n  class one => 1\n|A >> two => 2\n",
            "Value subclass: A\n\n  one => 1 // One\n  // Still in the body\n|\n// Not\n",
            "Value subclass: A\n\n  one => 1\n|  /// About two.\nA >> two => 2\n",
            "Value subclass: A\n\n  one =>\n    x := 1\n    x + 1\n|\ntype S = #plus\n",
            "type S = #plus\n\nValue subclass: A\n\n  one => \"\n  // text\n\"\n|",
        ] {
            assert_insertion("A", marked);
        }
    }

    #[test]
    fn method_insertion_in_a_protocol() {
        assert_insertion(
            "P",
            "Protocol define: P\n\n  one -> Integer\n\n  two => 2\n|\ntype S = #plus\n",
        );
    }

    #[test]
    fn method_insertion_needs_the_class() {
        let (offset, _diagnostics) = resolve_method_insertion("type S = #plus\n", "A");
        assert_eq!(
            offset,
            Err(ClassSpanResolveError::ClassNotFound {
                class: "A".to_string()
            })
        );
    }

    // --- class_state_field_defaults tests (ADR 0082 extension) ---

    #[test]
    fn class_state_field_defaults_reports_presence_per_field() {
        let source = "Actor subclass: Counter\n  state: count = 0\n  state: label :: String\n";
        let defaults = class_state_field_defaults(source, "Counter").expect("class should resolve");
        assert_eq!(
            defaults,
            vec![("count".to_string(), true), ("label".to_string(), false),]
        );
    }

    #[test]
    fn class_state_field_defaults_empty_for_no_state() {
        let source = "Object subclass: Counter\n  greet => 'hello'\n";
        let defaults = class_state_field_defaults(source, "Counter").expect("class should resolve");
        assert_eq!(defaults, Vec::new());
    }

    #[test]
    fn class_state_field_defaults_none_for_missing_class() {
        let source = "Object subclass: Counter\n  state: count = 0\n";
        assert_eq!(class_state_field_defaults(source, "Missing"), None);
    }

    #[test]
    fn class_state_field_defaults_none_for_ambiguous_class() {
        let source = "Object subclass: Counter\nObject subclass: Counter\n  state: count = 0\n";
        assert_eq!(class_state_field_defaults(source, "Counter"), None);
    }

    /// A state declaration positioned after a method is legal (see
    /// `excludes_a_method_that_precedes_a_later_state_declaration` above) —
    /// unlike `resolve_class_span`'s byte span, this function reads
    /// `class_def.state` directly (no positional clamp needed, since it
    /// reports field presence rather than a splice-safe byte range), so it
    /// still reports that field's default-presence correctly.
    #[test]
    fn class_state_field_defaults_includes_state_after_a_method() {
        let source = "Actor subclass: Counter\n  increment => self.value := self.value + 1\n  state: value = 0\n";
        let defaults = class_state_field_defaults(source, "Counter").expect("class should resolve");
        assert_eq!(defaults, vec![("value".to_string(), true)]);
    }
}
