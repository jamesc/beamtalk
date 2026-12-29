// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `diagnostics` (syntax/semantic check only) and `version` request
//! handlers.

use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string, term_to_string_list};
use eetf::{Map, Term};

use super::analysis_prelude::{SourceExtent, request_package};
use crate::diagnostics::{DiagInfo, diag_category};
use crate::project_context::RequestScope;
use crate::respond::{diagnostics_ok_response, error_response};

/// Handle a `diagnostics` request (syntax/semantic check only).
///
/// The optional `mode` field selects the grammar the buffer is analysed under:
///
///   * absent / `"expression"` — the buffer is a top-level script (the cockpit
///     Workspace + REPL editors): full-module `parse` + semantic analysis.
///   * `"method"` — the buffer is a BARE method body (the System Browser
///     method-editor tabs, e.g. `decrement => self.value := self.value - 1`).
///     A bare body is not a valid top-level construct, so `parse` reports a
///     false `expected expression, found =>` at the method-body separator.
///     We parse it with `parse_method` (the same standalone entry
///     `compile_method` uses) and return PARSE-ONLY diagnostics: a method
///     analysed outside its class has no field/`self`/type context, so running
///     semantic analysis here would emit false positives. Those checks run on
///     Compile (`compile_method`, which has class context); live squiggles
///     cover syntax.
///
/// The optional `known_vars` field (BT-6877) lists names the script may read
/// as already bound, as for `compile_expression`. Method bodies, and
/// `"method"` mode, do not see them.
///
/// The optional `class_hierarchy` field (ADR 0105 Phase 1) carries
/// pre-loaded class metadata — the same channel `compile_expression` /
/// `compile_method` already accept — so a re-check can inject a reloaded
/// class's *new* signature and see the resulting diagnostics located and
/// severity-tagged (`"expression"` mode only; `"method"` mode stays
/// class-context-free per the paragraph above).
///
/// The optional `protocol_registry` field rides the same opt-in as
/// `class_hierarchy` (`beamtalk_compiler_server` threads both together, gated
/// on the same `class_hierarchy => true` request flag) and carries the live
/// image's ambient protocol cache. Without it, a protocol registered in
/// another file reaches `analyse_full` only as a zero-method `ClassInfo` in
/// `class_hierarchy` (the image's `beamtalk_object_class`/class-registration
/// path has no concept of "this class is actually a protocol"), which
/// defeats `assignable`'s nominal-mismatch escape hatch and makes
/// every selector on a protocol-typed receiver look unresolved. Supplying
/// the real protocol names (and their required selectors) lets the existing
/// filter in `analyse_full` drop the synthetic class entry
/// the same way it already does for the LSP's `ProjectIndex` path.
///
/// The optional `protocol_sources` field (BT-6924) carries the image's
/// protocols with their method bodies, as for `compile`, so a class that `uses:`
/// a protocol of another file is not reported for it.
///
/// The optional `source_path` field (BT-4325) names the file the buffer
/// edits. Under a manifest, the check runs with that file's project scope —
/// its `[diagnostics]` table, cross-file and dependency `type` aliases, and
/// FFI registry — resolved by the same [`RequestScope`] `compile` uses, so
/// the editor reports what `load_project` reports for the same file. No
/// path (a scratch buffer, a REPL expression) or a manifest-less file keeps
/// the legacy scope (port-process cwd table, no registry, session aliases
/// only). `"method"` mode is parse-only and ignores it.
pub(crate) fn handle_diagnostics(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };

    let mode = map_get(request, "mode").and_then(term_to_string);
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (diagnostics, referenced_aliases) = if mode.as_deref() == Some("method") {
        let (_method, parse_diagnostics) = beamtalk_core::source_analysis::parse_method(tokens);
        (parse_diagnostics, Vec::new())
    } else {
        let (module, parse_diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        // BT-6877: the names a REPL session has bound, as `compile_expression`
        // gets them, so reading one is not reported as undefined.
        let known_vars = map_get(request, "known_vars")
            .and_then(term_to_string_list)
            .unwrap_or_default();
        let known_var_refs: Vec<&str> = known_vars.iter().map(String::as_str).collect();
        // Keystroke path: no `project_batch`, so each request re-verifies
        // the memoized scope (re-reads the manifest, walks and stats the
        // project's inputs); the alias re-parse and registry load re-run
        // only when a fingerprint changed. The buffer is its whole file, so
        // the saved copy's own aliases give way to the buffer's.
        let source_path = map_get(request, "source_path").and_then(term_to_string);
        let scope = RequestScope::for_source(source_path.as_deref(), None).in_workspace(request);
        let package = match request_package(request, &scope, SourceExtent::WholeFile) {
            Ok(package) => package,
            Err(resp) => return resp,
        };
        let (mut diagnostics, analysis) =
            beamtalk_language_service::queries::diagnostic_provider::compute_diagnostics_and_analysis(
                &module,
                parse_diagnostics,
                &known_var_refs,
                &package,
                scope.diagnostics_table(),
                scope.analysis_project(),
                &beamtalk_core::CompilerOptions {
                    is_test_source: scope.is_test_source(),
                    ..Default::default()
                },
                beamtalk_core::compilation::diagnostics_policy::PreChecks::default(),
                Some(&source),
            );
        // A finding in a method that a protocol of another file provides has its
        // position in that file, not in the buffer.
        // An `@expect` in the protocol's method applies in every user, as in
        // `beamtalk build`; it matches on spans, so before they are moved.
        beamtalk_core::compilation::diagnostics_policy::apply_protocol_expect_directives(
            package.protocol_defs(),
            &mut diagnostics,
        );
        beamtalk_core::semantic_analysis::protocol_source::anchor_provision_diagnostics(
            &mut diagnostics,
            &module,
            package.protocol_sources(),
        );
        (diagnostics, analysis.result.referenced_aliases)
    };

    let all_diags: Vec<DiagInfo> = diagnostics.iter().map(diag_info).collect();

    diagnostics_ok_response(&all_diags, &referenced_aliases)
}

/// Map a compiler `Diagnostic` to the wire `DiagInfo` (byte-offset span +
/// stringified severity) the cockpit's `@codemirror/lint` source consumes.
pub(crate) fn diag_info(d: &beamtalk_core::source_analysis::Diagnostic) -> DiagInfo {
    DiagInfo {
        message: d.message.to_string(),
        hint: d.hint.as_ref().map(ToString::to_string),
        severity: d.severity.as_str().to_string(),
        category: diag_category(d),
        subject: d.subject.clone(),
        start: d.span.start(),
        end: d.span.end(),
    }
}

/// Handle a `version` request.
pub(crate) fn handle_version() -> Term {
    let version = env!("BEAMTALK_VERSION");
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("version"), binary(version)),
    ]))
}
