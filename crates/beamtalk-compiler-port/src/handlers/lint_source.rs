// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `lint_source` command (BT-7491): what `beamtalk lint` finds in a class after an edit
//! and didn't find before it.

use std::collections::HashMap;

use beamtalk_core::source_analysis::method_span::{MethodSide, resolve_method_span};
use beamtalk_core::source_analysis::{
    Diagnostic, DiagnosticCategory, Severity, lex_with_eof, parse,
};
use beamtalk_core::span::Span;
use beamtalk_core::unparse::current_line_length;
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_bool, term_to_string};
use beamtalk_language_service::queries::diagnostic_provider::compute_lint_findings;
use eetf::{FixInteger, List, Map, Term};

use super::analysis_prelude::{SourceExtent, extract_class_indexes, request_package};
use crate::diagnostics::diag_category;
use crate::project_context::RequestScope;
use crate::respond::error_response;

/// Handle a `lint_source` request: the lint findings of `source`, the text of a class, that
/// weren't in `was`, its text before an edit.
///
/// Request fields:
///   - `source`, and `was` (absent for a new class),
///   - `class_name`, `selector` and `is_class_method` when the edit was one of a method,
///   - `source_path` and what every compile gets about the live image: the project's
///     `[diagnostics]` and `[format]` tables apply as in `beamtalk lint`.
///
/// Response: `lints`, one map for each finding with its `message`, `hint`,
/// `rule` (the category, when it has one of its own) and `line`, which counts from the start of the method when `in_method` is true, else
/// from the start of `source`. `before` is the number of findings that stood there before the
/// edit, in the method, or in the class when no method is given.
///
/// What the compiler reports for the class isn't repeated: every compile sends that. A finding
/// in a method that a protocol provides belongs to the protocol's file and is left out.
pub(crate) fn handle_lint_source(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let was = match map_get(request, "was") {
        None => None,
        Some(term) => match term_to_string(term) {
            Some(was) => Some(was),
            None => return error_response(&["Invalid 'was' field".to_string()]),
        },
    };
    let found = match findings(request, &source) {
        Ok(found) => found,
        Err(response) => return response,
    };
    // Most edits have none, and then the text before needs no analysis.
    let old = match was {
        Some(was) if !found.is_empty() => match findings(request, &was) {
            Ok(old) => counted(&old, &was),
            Err(response) => return response,
        },
        _ => HashMap::new(),
    };
    let method = edited_method(request, &source);
    let (new, before) = added(found, &source, old, method);
    let lints: Vec<Term> = new
        .iter()
        .map(|finding| lint_term(finding, &source, method))
        .collect();
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("lints"), Term::from(List::from(lints))),
        (
            atom("before"),
            Term::from(FixInteger::from(i32::try_from(before).unwrap_or(i32::MAX))),
        ),
    ]))
}

/// The lint findings of `source`, in the scope that a compile of it has.
fn findings(request: &Map, source: &str) -> Result<Vec<Diagnostic>, Term> {
    let stdlib_mode = map_get(request, "stdlib_mode")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let source_path = map_get(request, "source_path").and_then(term_to_string);
    let scope = RequestScope::for_source(source_path.as_deref().filter(|_| !stdlib_mode), None)
        .in_workspace(request);
    // As for a changed method: the text may be only the class, without the file's aliases.
    let package = request_package(request, &scope, SourceExtent::Part)?;
    let (_, superclasses) = extract_class_indexes(request)?;
    let (module, parse_diagnostics) = parse(lex_with_eof(source));
    let mut found = compute_lint_findings(
        &module,
        source,
        parse_diagnostics,
        &package,
        scope.diagnostics_table(),
        scope.analysis_project(),
        &beamtalk_core::CompilerOptions {
            stdlib_mode,
            loaded_superclasses: Some(superclasses),
            is_test_source: scope.is_test_source(),
            ..Default::default()
        },
        |analysis| {
            beamtalk_lint::lint_diagnostics(
                &module,
                source,
                &analysis.class_hierarchy,
                &analysis.type_map,
                current_line_length(),
            )
        },
    );
    found.retain(|d| {
        d.provision.is_none() && (d.severity == Severity::Lint || d.category.is_some())
    });
    found.sort_by_key(|d| (d.span.start(), d.span.end()));
    Ok(found)
}

/// What makes two findings the same one: the rule, what it says, and the first line of the
/// code it is about. Not the place, which every edit above it moves, and not all of the code:
/// a finding can be about a whole method or class.
type Identity = (Option<String>, String, String);

fn identity(finding: &Diagnostic, source: &str) -> Identity {
    let about = source
        .get(finding.span.start() as usize..finding.span.end() as usize)
        .unwrap_or_default();
    (
        diag_category(finding),
        finding.message.to_string(),
        about.lines().next().unwrap_or_default().trim().to_string(),
    )
}

fn counted(findings: &[Diagnostic], source: &str) -> HashMap<Identity, usize> {
    let mut counts = HashMap::new();
    for finding in findings {
        *counts.entry(identity(finding, source)).or_default() += 1;
    }
    counts
}

/// The findings that `old` doesn't have, in the order of the text, and how many of the others
/// are in `method`, or anywhere without one.
fn added(
    found: Vec<Diagnostic>,
    source: &str,
    mut old: HashMap<Identity, usize>,
    method: Option<Span>,
) -> (Vec<Diagnostic>, usize) {
    let is_edited = |finding: &Diagnostic| method.is_none_or(|m| contains(m, finding.span));
    // Of two that are the same, the one outside the changed method is the old one.
    let (edited, others): (Vec<_>, Vec<_>) = found.into_iter().partition(is_edited);
    let mut new = Vec::new();
    let mut before = 0;
    for (finding, counts) in others
        .into_iter()
        .map(|finding| (finding, false))
        .chain(edited.into_iter().map(|finding| (finding, true)))
    {
        match old.get_mut(&identity(&finding, source)) {
            Some(left) if *left > 0 => {
                *left -= 1;
                before += usize::from(counts);
            }
            _ => new.push(finding),
        }
    }
    new.sort_by_key(|d| (d.span.start(), d.span.end()));
    (new, before)
}

fn contains(outer: Span, inner: Span) -> bool {
    outer.start() <= inner.start() && inner.end() <= outer.end()
}

/// Where the method that the request names is in `source`.
fn edited_method(request: &Map, source: &str) -> Option<Span> {
    let class = map_get(request, "class_name").and_then(term_to_string)?;
    let selector = map_get(request, "selector").and_then(term_to_string)?;
    let side = match map_get(request, "is_class_method").and_then(term_to_bool) {
        Some(true) => MethodSide::Class,
        _ => MethodSide::Instance,
    };
    resolve_method_span(source, &class, &selector, side).0.ok()
}

fn lint_term(finding: &Diagnostic, source: &str, method: Option<Span>) -> Term {
    let in_method = method.filter(|m| contains(*m, finding.span));
    let line = finding.span.line_number(source);
    let line = match in_method {
        // The span of a method can begin with the end of the line before it.
        Some(m) => line + 1 - first_text_line(source, m),
        None => line,
    };
    let mut entries = vec![
        (atom("message"), binary(&finding.message)),
        (
            atom("line"),
            Term::from(FixInteger::from(i32::try_from(line).unwrap_or(i32::MAX))),
        ),
        (
            atom("in_method"),
            atom(if in_method.is_some() { "true" } else { "false" }),
        ),
    ];
    // Most passes have only the category of all lints; what they say is their message.
    let rule =
        diag_category(finding).filter(|_| finding.category != Some(DiagnosticCategory::Lint));
    entries.extend(rule.map(|rule| (atom("rule"), binary(&rule))));
    entries.extend(
        finding
            .hint
            .as_ref()
            .map(|hint| (atom("hint"), binary(hint))),
    );
    Term::from(Map::from(entries.into_iter().collect::<HashMap<_, _>>()))
}

/// The line on which the text of `method` begins, blank lines left out.
fn first_text_line(source: &str, method: Span) -> u32 {
    let text = &source[method.start() as usize..method.end() as usize];
    let blank = text.len() - text.trim_start().len();
    let start = method.start() + u32::try_from(blank).unwrap_or(0);
    Span::new(start, start).line_number(source)
}
