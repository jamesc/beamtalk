// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beautiful error diagnostics using miette.
//!
//! Converts beamtalk-core diagnostics into miette-formatted errors with:
//! - Source code context with syntax highlighting
//! - Arrows pointing to the error location
//! - Diagnostic codes for easy reference
//! - Support for multiple errors and warnings

// Suppress unused_assignments for struct fields used by derive macros
#![allow(unused_assignments)]

use beamtalk_core::source_analysis::{Diagnostic as CoreDiagnostic, Severity, Span};
use beamtalk_process::errln;
use miette::{Diagnostic, SourceSpan};

/// A compilation diagnostic with rich formatting.
#[derive(Debug, Diagnostic, thiserror::Error)]
#[error("{message}")]
#[diagnostic(code(beamtalk::compile))]
pub struct CompileDiagnostic {
    /// Error or warning (stored for potential future use)
    pub severity: Severity,
    /// Human-readable error message
    pub message: String,
    /// Source code for context
    #[source_code]
    pub src: miette::NamedSource<String>,
    /// Location of the error
    #[label("{label}")]
    pub span: SourceSpan,
    /// Label for the error span (interpolated by miette derive macro)
    pub label: String,
    /// Optional help text (e.g., "Use --allow-primitives flag...")
    #[help]
    pub help: Option<String>,
}

impl CompileDiagnostic {
    /// Create a new diagnostic from a beamtalk-core diagnostic.
    ///
    /// When the core diagnostic has notes, they are appended to the
    /// message with line references for origin tracing.
    pub fn from_core_diagnostic(
        diagnostic: &CoreDiagnostic,
        source_path: &str,
        source: &str,
    ) -> Self {
        let label = match diagnostic.severity {
            Severity::Error => "error here",
            Severity::Warning => "warning here",
            Severity::Lint => "lint here",
            Severity::Hint => "hint here",
        };

        // Append notes to the message for origin tracing.
        // Notes include context like "variable has type V because it came from
        // `Dictionary at:ifAbsent:` at line 42".
        let message = if diagnostic.notes.is_empty() {
            diagnostic.message.to_string()
        } else {
            use std::fmt::Write;
            let mut msg = diagnostic.message.to_string();
            for note in &diagnostic.notes {
                if let Some(note_span) = note.span {
                    let offset = (note_span.start() as usize).min(source.len());
                    let line = source[..offset].chars().filter(|c| *c == '\n').count() + 1;
                    let _ = write!(msg, "\n  = {} (line {})", note.message, line);
                } else {
                    let _ = write!(msg, "\n  = {}", note.message);
                }
            }
            msg
        };

        // A diagnostic's span is not always guaranteed to describe
        // an offset within *this* file's buffer — e.g. a cross-package alias
        // collision diagnostic carries the span of the pre-loaded alias's
        // declaration site, which belongs to whichever file originally
        // declared it, not the file currently being rendered. Rendering such
        // a span unclamped crashes miette's snippet extraction with an
        // `OutOfBounds` read (or worse, silently renders a garbled snippet
        // from unrelated bytes that happen to fall in range). Clamp to the
        // buffer length, mirroring the `.min(source.len())` guard already
        // used for note spans above.
        let start = (diagnostic.span.start() as usize).min(source.len());
        let end = (diagnostic.span.end() as usize)
            .min(source.len())
            .max(start);

        Self {
            severity: diagnostic.severity,
            message,
            src: miette::NamedSource::new(source_path, source.to_string()),
            span: (start, end - start).into(),
            label: label.to_string(),
            help: diagnostic.hint.as_ref().map(ToString::to_string),
        }
    }
}

/// Prints each of `diagnostics` as a beautiful miette report against
/// `source`, respecting `options.suppress_warnings`/`options.warnings_as_errors`
/// and always skipping `Lint`-severity diagnostics (shown only by `beamtalk
/// lint`).
///
/// Shared by `compile_source_with_bindings` (a freshly-compiled
/// file) and `build.rs`'s incremental-skip path (an unchanged file's
/// diagnostics, replayed from the on-disk diagnostics cache so they don't
/// silently vanish from `beamtalk build`'s output once a file stops being
/// recompiled) — extracted so the suppression rules can't drift between the
/// two call sites.
pub fn print_diagnostics_text(
    diagnostics: &[CoreDiagnostic],
    source_path: &str,
    source: &str,
    options: &beamtalk_core::CompilerOptions,
) {
    for diagnostic in diagnostics {
        // Flattened-provision diagnostics lie in the protocol's file, not
        // this one — `print_provision_diagnostics` renders them.
        if diagnostic.provision.is_some() || is_suppressed(diagnostic, options) {
            continue;
        }
        record_diagnostic(diagnostic, source_path, source);
        let compile_diag = CompileDiagnostic::from_core_diagnostic(diagnostic, source_path, source);
        errln!("{:?}", miette::Report::new(compile_diag));
    }
}

/// What `beamtalk build --format json` has gathered so far: the diagnostics
/// (already rendered as JSON objects) and any other facts the build reports
/// (`files_compiled`, `output_dir`, ...). `None` outside a JSON build, so the
/// text path pays one lock and a `None` check per diagnostic.
#[derive(Default)]
struct Collected {
    diagnostics: Vec<serde_json::Value>,
    facts: serde_json::Map<String, serde_json::Value>,
}

static COLLECTOR: std::sync::Mutex<Option<Collected>> = std::sync::Mutex::new(None);

fn with_collector(f: impl FnOnce(&mut Collected)) {
    if let Ok(mut guard) = COLLECTOR.lock()
        && let Some(c) = guard.as_mut()
    {
        f(c);
    }
}

/// Start collecting the diagnostics and facts a build reports, for
/// `--format json`. Human rendering to stderr is unaffected.
pub fn collect_begin() {
    if let Ok(mut guard) = COLLECTOR.lock() {
        *guard = Some(Collected::default());
    }
}

/// Record one named fact (e.g. `files_compiled`) for the JSON report. A no-op
/// unless [`collect_begin`] was called.
pub fn collect_fact(key: &str, value: serde_json::Value) {
    with_collector(|c| {
        c.facts.insert(key.to_string(), value);
    });
}

/// Stop collecting and return the diagnostics and facts gathered.
pub fn collect_finish() -> (
    Vec<serde_json::Value>,
    serde_json::Map<String, serde_json::Value>,
) {
    let collected = COLLECTOR
        .lock()
        .ok()
        .and_then(|mut g| g.take())
        .unwrap_or_default();
    (collected.diagnostics, collected.facts)
}

pub(crate) fn record_diagnostic(diagnostic: &CoreDiagnostic, file: &str, source: &str) {
    with_collector(|c| {
        c.diagnostics
            .push(located_diagnostic_to_json(file, source, diagnostic));
    });
}

/// 1-based `(line, column)` of byte `offset` in `source` (column counts
/// characters). An offset past the end clamps to the end.
fn line_column(source: &str, offset: u32) -> (usize, usize) {
    let mut end = (offset as usize).min(source.len());
    while !source.is_char_boundary(end) {
        end -= 1;
    }
    let before = &source[..end];
    let line = before.matches('\n').count() + 1;
    let line_start = before.rfind('\n').map_or(0, |i| i + 1);
    (line, before[line_start..].chars().count() + 1)
}

/// The `beamtalk build --format json` diagnostic object: where it is
/// (`file`, `line`, `column`, 1-based), what it is (`severity`, `code`, the
/// diagnostic's category name or `null`, `message`), the optional `hint` and
/// `notes` (`message` plus the 1-based `line`/`column` of the note's span, both
/// `null` for a note with none; `[]` when there are no notes).
#[must_use]
pub fn located_diagnostic_to_json(
    file: &str,
    source: &str,
    diagnostic: &CoreDiagnostic,
) -> serde_json::Value {
    let (line, column) = line_column(source, diagnostic.span.start());
    let notes: Vec<serde_json::Value> = diagnostic
        .notes
        .iter()
        .map(|n| {
            let at = n.span.map(|s| line_column(source, s.start()));
            serde_json::json!({
                "message": n.message.as_str(),
                "line": at.map(|(l, _)| l),
                "column": at.map(|(_, c)| c),
            })
        })
        .collect();
    serde_json::json!({
        "file": file,
        "line": line,
        "column": column,
        "severity": format!("{:?}", diagnostic.severity).to_lowercase(),
        "code": diagnostic.category.map(beamtalk_core::source_analysis::category_name),
        "message": diagnostic.message.as_str(),
        "hint": diagnostic.hint.as_deref(),
        "notes": notes,
    })
}

/// Whether `diagnostic` is hidden from text output: lints (shown only by
/// `beamtalk lint`) and, under `suppress_warnings`, warnings and hints. The
/// `InternalVerifier` warning (a compiler bug the user can only report,
/// ADR 0111 Addendum 17) is exempt from `suppress_warnings`: hiding it would
/// restore the silent miscompile that BT-3724 exists to remove.
fn is_suppressed(diagnostic: &CoreDiagnostic, options: &beamtalk_core::CompilerOptions) -> bool {
    matches!(diagnostic.severity, Severity::Lint)
        || (options.suppress_warnings
            && !options.warnings_as_errors
            && matches!(diagnostic.severity, Severity::Warning | Severity::Hint)
            && diagnostic.category
                != Some(beamtalk_core::source_analysis::DiagnosticCategory::InternalVerifier))
}

/// Prints the flattened-provision diagnostics among `diagnostics` (ADR 0127
/// §3, "Source locations") against the *protocol's* file, once each: the
/// per-user copies are merged first
/// ([`beamtalk_core::source_analysis::merge_provision_diagnostics`]), so a
/// provision shared by A and B is reported a single time with a "while
/// flattening into A, B" note. `protocol_sources` supplies each protocol's
/// path and text; a protocol without an entry is rendered by name with no
/// snippet rather than against an unrelated file.
pub fn print_provision_diagnostics(
    diagnostics: impl IntoIterator<Item = CoreDiagnostic>,
    protocol_sources: &beamtalk_core::semantic_analysis::ProtocolSourceMap,
    options: &beamtalk_core::CompilerOptions,
) {
    for (merged, compile_diag) in
        render_provision_diagnostics(diagnostics, protocol_sources, options)
    {
        // Record the merged diagnostic itself (real `code`, notes kept
        // separate), attributed to the protocol's file.
        record_diagnostic(&merged, compile_diag.src.name(), compile_diag.src.inner());
        errln!("{:?}", miette::Report::new(compile_diag));
    }
}

// `dedupe_provision_diagnostics` and `provision_report_target` live in
// `beamtalk_core::semantic_analysis::protocol_source`, shared with MCP lint.
pub(crate) use beamtalk_core::semantic_analysis::protocol_source::{
    dedupe_provision_diagnostics, provision_report_target,
};

/// Takes out of a run's `diagnostics` the provision findings that
/// [`crate::beam_compiler::ProvisionSink::flush`] left unprinted as `repeated`,
/// so the summary counts what was reported.
pub(crate) fn remove_repeated_provisions(
    diagnostics: &mut Vec<CoreDiagnostic>,
    repeated: &[CoreDiagnostic],
) {
    diagnostics.retain(|d| {
        d.provision.as_ref().is_none_or(|origin| {
            !repeated.iter().any(|r| {
                r.span == d.span
                    && r.message == d.message
                    && r.provision.as_ref().is_some_and(|other| {
                        other.protocol == origin.protocol && other.package == origin.package
                    })
            })
        })
    });
}

/// The reports [`print_provision_diagnostics`] prints, each paired with the
/// merged core diagnostic it renders (for the JSON report), separated out so
/// the merge-and-attribute step is testable.
fn render_provision_diagnostics(
    diagnostics: impl IntoIterator<Item = CoreDiagnostic>,
    protocol_sources: &beamtalk_core::semantic_analysis::ProtocolSourceMap,
    options: &beamtalk_core::CompilerOptions,
) -> Vec<(CoreDiagnostic, CompileDiagnostic)> {
    let tagged = diagnostics.into_iter().filter(|d| d.provision.is_some());
    beamtalk_core::source_analysis::merge_provision_diagnostics(tagged)
        .into_iter()
        .filter(|d| !is_suppressed(d, options))
        .filter_map(|diagnostic| {
            let (path, text) = provision_report_target(&diagnostic, protocol_sources)?;
            let rendered = CompileDiagnostic::from_core_diagnostic(&diagnostic, &path, text);
            Some((diagnostic, rendered))
        })
        .collect()
}

/// Render a beamtalk-core diagnostic as the single JSON shape every
/// `--format=json` diagnostic stream uses (`beamtalk lint`'s per-diagnostic
/// lines, and `load_project_stub_registry`'s stub diagnostics).
///
/// Extracted so the JSON schema (`file`/`severity`/`message`/`span_start`/
/// `span_end`/`hint`/`notes`) is defined once — per AGENTS.md's "No
/// duplicate implementations" rule, copy-pasting this shape a second time
/// would let the two call sites silently drift apart on a future schema
/// change (a new field, a renamed key).
#[must_use]
pub fn diagnostic_to_json(file: &str, diagnostic: &CoreDiagnostic) -> serde_json::Value {
    let notes: Vec<serde_json::Value> = diagnostic
        .notes
        .iter()
        .map(|n| {
            serde_json::json!({
                "message": n.message.as_str(),
                "span_start": n.span.map(Span::start),
                "span_end": n.span.map(Span::end),
            })
        })
        .collect();
    serde_json::json!({
        "file": file,
        "severity": format!("{:?}", diagnostic.severity).to_lowercase(),
        "message": diagnostic.message.as_str(),
        "span_start": diagnostic.span.start(),
        "span_end": diagnostic.span.end(),
        "hint": diagnostic.hint.as_deref(),
        "notes": notes,
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn line_column_is_one_based_and_counts_chars() {
        let src = "ab\n\u{e9}cd\n";
        assert_eq!(line_column(src, 0), (1, 1));
        assert_eq!(line_column(src, 3), (2, 1));
        // `\u{e9}` is two bytes; the column after it is 2, not 3.
        assert_eq!(line_column(src, 5), (2, 2));
        assert_eq!(line_column(src, 4), (2, 1), "mid-char offset rounds down");
        assert_eq!(line_column(src, 999), (3, 1), "past-end offset clamps");
    }

    #[test]
    fn located_diagnostic_json_has_documented_fields() {
        let d = CoreDiagnostic::error("boom", Span::new(3, 4));
        let j = located_diagnostic_to_json("a.bt", "ab\ncd", &d);
        assert_eq!(j["file"], "a.bt");
        assert_eq!(j["line"], 2);
        assert_eq!(j["column"], 1);
        assert_eq!(j["severity"], "error");
        assert!(j["code"].is_null());
        assert_eq!(j["message"], "boom");
        assert!(j["hint"].is_null());
        assert_eq!(j["notes"], serde_json::json!([]));
    }

    #[test]
    fn located_diagnostic_json_keeps_notes_separate() {
        let d = CoreDiagnostic::error("boom", Span::new(0, 1))
            .with_note("located", Some(Span::new(3, 4)))
            .with_note("floating", None);
        let j = located_diagnostic_to_json("a.bt", "ab\ncd", &d);
        assert_eq!(j["message"], "boom");
        assert_eq!(j["notes"][0]["message"], "located");
        assert_eq!(j["notes"][0]["line"], 2);
        assert_eq!(j["notes"][0]["column"], 1);
        assert!(j["notes"][1]["line"].is_null());
    }

    use super::*;
    use beamtalk_core::source_analysis::Span;

    #[test]
    fn test_from_core_diagnostic_error() {
        let core_diag = CoreDiagnostic::error("Expected expression", Span::new(10, 15));
        let source = "test := [1 + ].";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.severity, Severity::Error);
        assert_eq!(diag.message, "Expected expression");
        assert_eq!(diag.span.offset(), 10);
        assert_eq!(diag.span.len(), 5);
        assert_eq!(diag.label, "error here");
    }

    #[test]
    fn test_from_core_diagnostic_warning() {
        let core_diag = CoreDiagnostic::warning("Unused variable", Span::new(5, 8));
        let source = "test := 42";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.severity, Severity::Warning);
        assert_eq!(diag.message, "Unused variable");
        assert_eq!(diag.span.offset(), 5);
        assert_eq!(diag.span.len(), 3);
        assert_eq!(diag.label, "warning here");
    }

    #[test]
    fn test_from_core_diagnostic_lint() {
        let core_diag = CoreDiagnostic::lint("Trailing caret is redundant", Span::new(5, 10));
        let source = "foo => ^bar";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.severity, Severity::Lint);
        assert_eq!(diag.label, "lint here");
    }

    #[test]
    fn test_from_core_diagnostic_zero_length_span() {
        let core_diag = CoreDiagnostic::error("Unexpected EOF", Span::new(10, 10));
        let source = "test := [1";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.span.offset(), 10);
        assert_eq!(diag.span.len(), 0);
    }

    #[test]
    fn test_from_core_diagnostic_clamps_span_beyond_source_length() {
        // A diagnostic whose span was computed against a *different*
        // file's (longer) source buffer — e.g. a cross-package alias
        // collision, whose span points into the declaring dependency's file
        // — must not crash miette's snippet extraction with an `OutOfBounds`
        // read when rendered against the much shorter buffer of whichever
        // file is currently being reported on.
        let core_diag =
            CoreDiagnostic::error("Pre-loaded type alias collision", Span::new(1556, 1638));
        let source = "short";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert!(diag.span.offset() <= source.len());
        assert!(diag.span.offset() + diag.span.len() <= source.len());
    }

    #[test]
    fn test_from_core_diagnostic_clamps_span_partially_beyond_source_length() {
        // A span that starts in-bounds but ends beyond the buffer (e.g. the
        // current file happens to be long enough to contain the start
        // offset but not the whole foreign span) must also clamp cleanly
        // rather than reporting a length that runs past the buffer.
        let core_diag = CoreDiagnostic::error("Some diagnostic", Span::new(2, 100));
        let source = "short";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.span.offset(), 2);
        assert_eq!(diag.span.len(), source.len() - 2);
    }

    #[test]
    fn test_from_core_diagnostic_preserves_message() {
        let message = "Custom error message with details";
        let core_diag = CoreDiagnostic::error(message, Span::new(0, 5));
        let source = "test := 42";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);

        assert_eq!(diag.message, message);
    }

    #[test]
    fn test_from_core_diagnostic_with_notes() {
        // Notes should be appended to the message with line references
        let source =
            "line1\nline2\nval := dict at: key ifAbsent: [\"default\"]\nval ++ \" suffix\"";
        let core_diag = CoreDiagnostic::warning(
            "`++` on String expects a String argument, got V",
            Span::new(50, 65),
        )
        .with_note(
            "note: `Dictionary at:ifAbsent:` returns generic type `V`",
            Some(Span::new(12, 48)),
        );

        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);
        assert!(
            diag.message.contains("Dictionary at:ifAbsent:"),
            "Message should include the origin note"
        );
        assert!(
            diag.message.contains("line 3"),
            "Message should include line number of origin, got: {}",
            diag.message
        );
    }

    #[test]
    fn test_from_core_diagnostic_no_notes() {
        // Diagnostics without notes should not have extra text
        let core_diag = CoreDiagnostic::warning("simple warning", Span::new(0, 5));
        let source = "test := 42";
        let diag = CompileDiagnostic::from_core_diagnostic(&core_diag, "test.bt", source);
        assert_eq!(diag.message, "simple warning");
    }

    #[test]
    fn provision_diagnostics_shared_by_two_users_render_once_in_the_protocol_file() {
        use beamtalk_core::semantic_analysis::{ProtocolSource, ProtocolSourceMap};

        let protocol_text = "Protocol define: Broken\n  probe -> Integer => 3 bogus\n";
        let sources: ProtocolSourceMap = [(
            "Broken".into(),
            ProtocolSource {
                path: Some("src/broken.bt".into()),
                text: protocol_text.into(),
                package: None,
            },
        )]
        .into_iter()
        .collect();
        let span_start = u32::try_from(protocol_text.find("bogus").unwrap()).unwrap();
        let per_user = |user: &str| {
            CoreDiagnostic::error(
                "Integer does not understand bogus",
                Span::new(span_start, span_start + 5),
            )
            .with_provision_origin("Broken", user)
        };
        let own = CoreDiagnostic::error("user's own", Span::new(0, 1));

        let rendered = render_provision_diagnostics(
            vec![per_user("Alpha"), own, per_user("Beta")],
            &sources,
            &beamtalk_core::CompilerOptions::default(),
        );

        assert_eq!(rendered.len(), 1, "{rendered:?}");
        assert_eq!(rendered[0].1.src.name(), "src/broken.bt");
        assert_eq!(rendered[0].1.span.offset(), span_start as usize);
        assert!(
            rendered[0]
                .1
                .message
                .contains("while flattening into Alpha, Beta"),
            "{}",
            rendered[0].1.message
        );
    }

    #[test]
    fn internal_verifier_warning_is_not_hidden_by_no_warnings() {
        use beamtalk_core::source_analysis::DiagnosticCategory;
        let options = beamtalk_core::CompilerOptions {
            suppress_warnings: true,
            ..beamtalk_core::CompilerOptions::default()
        };
        let ordinary = CoreDiagnostic::warning("unused variable", Span::new(0, 5));
        let internal = CoreDiagnostic::warning("internal: invariant violated", Span::new(0, 5))
            .with_category(DiagnosticCategory::InternalVerifier);
        assert!(is_suppressed(&ordinary, &options));
        assert!(!is_suppressed(&internal, &options));
    }
}

/// A [`miette::Report`] with a `help:` line saying what to do about it.
///
/// miette takes a report's help from the innermost error of a `wrap_err`
/// chain, so a hint cannot be added to an existing report by wrapping it.
/// This keeps the report's message and cause chain as they are and supplies
/// the help itself (BT-5416, BT-5447).
#[derive(Debug)]
struct WithHelp {
    report: miette::Report,
    help: String,
}

impl std::fmt::Display for WithHelp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(&*self.report, f)
    }
}

impl std::error::Error for WithHelp {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.report.source()
    }
}

impl Diagnostic for WithHelp {
    fn code<'a>(&'a self) -> Option<Box<dyn std::fmt::Display + 'a>> {
        self.report.code()
    }

    fn severity(&self) -> Option<miette::Severity> {
        self.report.severity()
    }

    fn help<'a>(&'a self) -> Option<Box<dyn std::fmt::Display + 'a>> {
        Some(Box::new(&self.help))
    }

    fn url<'a>(&'a self) -> Option<Box<dyn std::fmt::Display + 'a>> {
        self.report.url()
    }

    fn source_code(&self) -> Option<&dyn miette::SourceCode> {
        self.report.source_code()
    }

    fn labels(&self) -> Option<Box<dyn Iterator<Item = miette::LabeledSpan> + '_>> {
        self.report.labels()
    }

    fn related<'a>(&'a self) -> Option<Box<dyn Iterator<Item = &'a dyn Diagnostic> + 'a>> {
        self.report.related()
    }

    fn diagnostic_source(&self) -> Option<&dyn Diagnostic> {
        self.report.diagnostic_source()
    }
}

/// `report` with `help` as its `help:` line, replacing any it had.
pub(crate) fn with_help(report: miette::Report, help: impl Into<String>) -> miette::Report {
    miette::Report::new(WithHelp {
        report,
        help: help.into(),
    })
}

#[cfg(test)]
mod with_help_tests {
    use super::*;
    use miette::WrapErr;

    fn render(report: &miette::Report) -> String {
        let mut out = String::new();
        miette::GraphicalReportHandler::new_themed(miette::GraphicalTheme::unicode_nocolor())
            .render_report(&mut out, report.as_ref())
            .unwrap();
        out
    }

    #[test]
    fn keeps_the_message_and_causes_and_adds_the_help_line() {
        let report = with_help(
            Err::<(), _>(miette::miette!("inner cause"))
                .wrap_err("outer message")
                .unwrap_err(),
            "delete it and try again",
        );
        let text = render(&report);
        assert!(text.contains("outer message"), "{text}");
        assert!(text.contains("inner cause"), "{text}");
        assert!(text.contains("help: delete it and try again"), "{text}");
    }
}

/// A report for `err`, an I/O error writing `path`, under `context`.
///
/// A permission or read-only-filesystem error gets a hint naming the nearest
/// existing directory at or above `path`: the one that must be made writable
/// (a project on a read-only mount, a permissions slip; BT-5447). Any other
/// error is reported as it is.
pub(crate) fn write_error(
    err: std::io::Error,
    path: &std::path::Path,
    context: impl std::fmt::Display + Send + Sync + 'static,
) -> miette::Report {
    let unwritable = matches!(
        err.kind(),
        std::io::ErrorKind::PermissionDenied | std::io::ErrorKind::ReadOnlyFilesystem
    );
    let report = miette::Report::from_err(err).wrap_err(context);
    if !unwritable {
        return report;
    }
    let absolute = std::path::absolute(path).unwrap_or_else(|_| path.to_path_buf());
    let dir = absolute
        .ancestors()
        .find(|p| p.exists())
        .unwrap_or(&absolute);
    with_help(
        report,
        format!(
            "make sure you can write to '{}' (it is read-only, or you lack permission), \
             then run the command again",
            dir.display()
        ),
    )
}

#[cfg(test)]
mod write_error_tests {
    use super::*;

    /// BT-5447: a build in a read-only project says what to do, naming the
    /// nearest existing directory (the project, when `_build/` is not there).
    #[test]
    fn an_unwritable_path_gets_a_hint_naming_the_existing_directory() {
        let project = tempfile::TempDir::new().unwrap();
        let build_dir = project.path().join("_build").join("dev");
        for kind in [
            std::io::ErrorKind::PermissionDenied,
            std::io::ErrorKind::ReadOnlyFilesystem,
        ] {
            let report = write_error(std::io::Error::from(kind), &build_dir, "Failed to create");
            let help = report.help().map(|h| h.to_string()).unwrap_or_default();
            assert!(help.starts_with("make sure you can write to"), "{help}");
            assert!(
                help.contains(&format!("'{}'", project.path().display())),
                "{help}"
            );
        }
    }

    #[test]
    fn any_other_io_error_gets_no_hint() {
        let report = write_error(
            std::io::Error::from(std::io::ErrorKind::StorageFull),
            std::path::Path::new("x"),
            "Failed to create",
        );
        assert!(report.help().is_none());
    }
}
