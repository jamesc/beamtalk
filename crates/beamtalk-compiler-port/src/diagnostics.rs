// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Diagnostic filtering and partitioning.
//!
//! Splits a checker's flat `Diagnostic` list into the error/warning
//! subsets each response shape needs, and the structured [`DiagInfo`]
//! wire representation `respond`'s richer diagnostic responses build
//! from.

use beamtalk_core::semantic_analysis::protocol_source::{
    ProtocolSourceMap, provision_report_target,
};

// ---------------------------------------------------------------------------
// Diagnostic filtering helpers
// ---------------------------------------------------------------------------

/// Collect error-severity diagnostics as references for `diagnostic_error_response`.
pub(crate) fn filter_error_diagnostics(
    diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
) -> Vec<&beamtalk_core::source_analysis::Diagnostic> {
    diagnostics
        .iter()
        .filter(|d| matches!(d.severity, beamtalk_core::source_analysis::Severity::Error))
        .collect()
}

/// A warning as it travels to the REPL: the diagnostic's message plus its
/// optional hint, kept as separate fields (BT-4449). The port never folds
/// the hint into the message — each surface renders it its own way.
///
/// A warning of a file compile also says where it is, for a caller that
/// compiles many files and shows their warnings together (BT-6983).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct Warning {
    /// Human-readable warning message.
    pub(crate) message: String,
    /// The diagnostic's hint (e.g. ADR 0144's `missing: class defaultPort`).
    pub(crate) hint: Option<String>,
    /// The line of the diagnosed text (from 1), in `file` when that is there.
    pub(crate) line: Option<u32>,
    /// The file of the text when it is another than the compiled one: a
    /// protocol's, for a method the class has from it.
    pub(crate) file: Option<String>,
    /// What the diagnostic is about (BT-6062). When the code then fails on just
    /// that, the REPL shows the error alone (BT-7377).
    pub(crate) subject: Option<beamtalk_core::source_analysis::DiagnosticSubject>,
}

impl Warning {
    /// A warning with no hint (port-synthesised warnings, verifier output).
    pub(crate) fn message_only(message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            ..Self::default()
        }
    }

    /// The warning carried by a compiler `Diagnostic`.
    pub(crate) fn from_diagnostic(d: &beamtalk_core::source_analysis::Diagnostic) -> Self {
        Self {
            message: d.message.to_string(),
            hint: d.hint.as_ref().map(ToString::to_string),
            subject: d.subject.clone(),
            ..Self::default()
        }
    }

    /// [`near_miss_divider_warnings`] of a compiled file, each with its line.
    pub(crate) fn dividers_of_file(source: &str) -> Vec<Self> {
        near_miss_dividers(source)
            .iter()
            .map(|d| Self {
                line: Some(reported_place(d, source, &ProtocolSourceMap::new()).1),
                ..Self::from_diagnostic(d)
            })
            .collect()
    }

    /// The warnings and hints of a compiled file, each with its place. A lint
    /// is left out, as `beamtalk build` does.
    pub(crate) fn of_file(
        diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
        source: &str,
        protocol_sources: &ProtocolSourceMap,
    ) -> Vec<Self> {
        use beamtalk_core::source_analysis::Severity;
        diagnostics
            .iter()
            .filter(|d| matches!(d.severity, Severity::Warning | Severity::Hint))
            .map(|d| {
                let (file, line) = reported_place(d, source, protocol_sources);
                Self {
                    line: Some(line),
                    file,
                    ..Self::from_diagnostic(d)
                }
            })
            .collect()
    }
}

/// Where a diagnostic of a compiled file is: its line, and the file when that is
/// the one of a protocol whose text the request carried.
pub(crate) fn reported_place(
    diagnostic: &beamtalk_core::source_analysis::Diagnostic,
    source: &str,
    protocol_sources: &ProtocolSourceMap,
) -> (Option<String>, u32) {
    match provision_report_target(diagnostic, protocol_sources) {
        // No text: a protocol of the request's own source.
        Some((file, text)) if !text.is_empty() => (Some(file), diagnostic.span.line_number(text)),
        _ => (None, diagnostic.span.line_number(source)),
    }
}

impl From<&DiagInfo> for Warning {
    fn from(d: &DiagInfo) -> Self {
        Self {
            message: d.message.clone(),
            hint: d.hint.clone(),
            subject: d.subject.clone(),
            ..Self::default()
        }
    }
}

/// A warning for each near-miss section divider in `source`, the text being
/// compiled (BT-7059). They are lint diagnostics, which
/// [`partition_diagnostics`] and [`Warning::of_file`] leave out.
pub(crate) fn near_miss_divider_warnings(source: &str) -> Vec<Warning> {
    near_miss_dividers(source)
        .iter()
        .map(Warning::from_diagnostic)
        .collect()
}

fn near_miss_dividers(source: &str) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
    let mut diagnostics = Vec::new();
    beamtalk_core::near_miss_divider::check_near_miss_dividers(source, &mut diagnostics);
    diagnostics
}

/// Collect warning/hint/lint diagnostics as [`Warning`]s for response construction.
///
/// Includes `Lint` severity so REPL users see effect-free statement hints.
pub(crate) fn collect_warnings(
    diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
) -> Vec<Warning> {
    diagnostics
        .iter()
        .filter(|d| {
            matches!(
                d.severity,
                beamtalk_core::source_analysis::Severity::Warning
                    | beamtalk_core::source_analysis::Severity::Hint
                    | beamtalk_core::source_analysis::Severity::Lint
            )
        })
        .map(Warning::from_diagnostic)
        .collect()
}

/// Structured diagnostic info returned in compilation responses.
pub(crate) struct DiagInfo {
    /// Human-readable diagnostic message.
    pub(crate) message: String,
    /// The diagnostic's hint, if any (BT-4449: carried through to REPL warnings).
    pub(crate) hint: Option<String>,
    /// Severity level (`"error"`, `"warning"`, `"lint"`, or `"hint"`).
    pub(crate) severity: String,
    /// Diagnostic category (`"Dnu"`, `"Type"`, ...), when the checker tagged
    /// one — `None` for parse errors and other untagged diagnostics
    /// (ADR 0105 Phase 1: the re-check orchestration filters
    /// findings by category).
    pub(crate) category: Option<String>,
    /// What the diagnostic is about, as the compiler's typed subject (BT-6062),
    /// so the workspace's live-edit recheck attributes it without parsing
    /// `message`. `None` when the diagnostic carries none.
    pub(crate) subject: Option<beamtalk_core::source_analysis::DiagnosticSubject>,
    /// Byte offset where the diagnosed span begins.
    pub(crate) start: u32,
    /// Byte offset where the diagnosed span ends.
    pub(crate) end: u32,
}

/// Render a `Diagnostic`'s category as the same `PascalCase` label
/// `beamtalk lint` / `beamtalk-mcp` use (`category_name`), or `None` when
/// the diagnostic carries no category.
pub(crate) fn diag_category(d: &beamtalk_core::source_analysis::Diagnostic) -> Option<String> {
    d.category
        .map(|c| beamtalk_core::source_analysis::category_name(c).to_string())
}

/// Separate diagnostics into errors and warnings, returning structured info.
pub(crate) fn partition_diagnostics(
    diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
) -> (Vec<DiagInfo>, Vec<DiagInfo>) {
    let errors = diagnostics
        .iter()
        .filter(|d| matches!(d.severity, beamtalk_core::source_analysis::Severity::Error))
        .map(|d| DiagInfo {
            message: d.message.to_string(),
            hint: d.hint.as_ref().map(ToString::to_string),
            severity: "error".to_string(),
            category: diag_category(d),
            subject: d.subject.clone(),
            start: d.span.start(),
            end: d.span.end(),
        })
        .collect();
    let warnings = diagnostics
        .iter()
        .filter(|d| {
            matches!(
                d.severity,
                beamtalk_core::source_analysis::Severity::Warning
                    | beamtalk_core::source_analysis::Severity::Hint
            )
        })
        .map(|d| DiagInfo {
            message: d.message.to_string(),
            hint: d.hint.as_ref().map(ToString::to_string),
            severity: match d.severity {
                beamtalk_core::source_analysis::Severity::Hint => "hint".to_string(),
                _ => "warning".to_string(),
            },
            category: diag_category(d),
            subject: d.subject.clone(),
            start: d.span.start(),
            end: d.span.end(),
        })
        .collect();
    (errors, warnings)
}
