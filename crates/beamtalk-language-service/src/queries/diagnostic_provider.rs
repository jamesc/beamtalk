// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Diagnostic provider for the language service.
//!
//! **DDD Context:** Language Service
//!
//! This domain service implements the `DiagnosticProvider` from the DDD model.
//! It collects errors and warnings from multiple compilation phases (lexing,
//! parsing, semantic analysis) and reports them to the editor. The provider
//! follows LSP terminology and aligns with the ubiquitous language defined in
//! `docs/beamtalk-ddd-model.md`.
//!
//! # Design
//!
//! Diagnostics come from multiple sources:
//! - Lexical errors (invalid tokens)
//! - Parse errors (syntax errors)
//! - Semantic errors (type errors, undefined references, mutations, etc.)
//!
//! # Performance
//!
//! Must respond in <50ms for typical file sizes.
//!
//! # References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - LSP specification: Language Server Protocol publishDiagnostics notification

use beamtalk_core::compilation::diagnostics_policy::{
    DiagnosticsTable, FinalizeOptions, PreChecks, finalize_diagnostics,
};
use beamtalk_core::semantic_analysis;
#[cfg(test)]
use beamtalk_core::source_analysis::DiagnosticCategory;
use beamtalk_core::source_analysis::{Diagnostic, Severity};

pub use beamtalk_core::compilation::project_diagnostics::{
    ProjectDiagnosticContext, compute_project_diagnostics,
    compute_project_diagnostics_with_analysis,
};

// ADR 0117 Decision step 5: `compute_diagnostics`,
// `compute_diagnostics_with_known_vars`, `apply_expect_directives`, and
// `apply_expect_directives`'s private helpers moved to
// `beamtalk_core::compilation::diagnostics_policy` and are re-exported here
// under their original names/paths — every existing call site (inside this
// module's own tests, and external callers like `beamtalk-mcp`/`beamtalk-cli`)
// keeps compiling unchanged. They're pure Compilation-context diagnostics
// post-processing with zero Language-Service-specific types (no `Position`,
// `Completion`, ...) — like `apply_diagnostics_table`, their existing
// neighbor in that module — so this isn't a Language-Service item reaching
// backward into Compilation; it's recognizing they were always Compilation's
// and relocating them somewhere both `beamtalk-core`'s own unit tests and
// this crate can reach without a dev-dependency cycle: `beamtalk-core`'s
// unit tests (compiled as part of the same `--cfg test` build as the
// library) cannot depend on this crate, which itself depends on
// `beamtalk-core`, without one.
pub use beamtalk_core::compilation::diagnostics_policy::{
    apply_expect_directives, apply_expect_directives_excluding_lint_only, compute_diagnostics,
    compute_diagnostics_with_known_vars,
};

/// Computes diagnostics with native type registry for FFI type warnings (ADR 0075).
///
/// When `native_types` is `Some`, FFI calls get typed return inference and
/// keyword mismatch / argument type warnings from the registry.
#[must_use]
pub fn compute_diagnostics_with_native_types(
    module: &beamtalk_core::ast::Module,
    parse_diagnostics: Vec<Diagnostic>,
    native_types: Option<
        std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>,
    >,
) -> Vec<Diagnostic> {
    let mut all_diagnostics = parse_diagnostics;
    let unresolved_ffi_checked;
    let native_types_read = native_types.is_some();

    if native_types_read {
        let options = beamtalk_core::CompilerOptions::default();
        let ctx = beamtalk_core::semantic_analysis::AnalysisContext::default()
            .with_options(&options)
            .with_native_type_registry(native_types);
        let analysis_result = beamtalk_core::semantic_analysis::analyse_full(module, ctx);
        unresolved_ffi_checked = analysis_result.unresolved_ffi_checked;
        all_diagnostics.extend(analysis_result.result.diagnostics);
    } else {
        let analysis_result = beamtalk_core::semantic_analysis::analyse(module);
        unresolved_ffi_checked = analysis_result.unresolved_ffi_checked;
        all_diagnostics.extend(analysis_result.result.diagnostics);
    }

    // No `[diagnostics]` table here: opt-in lints stay off.
    finalize_repl_diagnostics(
        module,
        all_diagnostics,
        unresolved_ffi_checked,
        native_types_read,
        &DiagnosticsTable::new(),
        PreChecks::default(),
        // Every `@expect` category stays validated on this path, as before.
        true,
    )
}

/// The finalizer call shared by the REPL / compiler-port entry points: no
/// source text (no near-miss dividers) and no lint passes. The REPL/port
/// callers pass `validate_lint_pass_expects = false`; only
/// `compute_diagnostics_with_native_types` passes `true`, to keep its
/// historical validate-every-category `@expect` behaviour.
fn finalize_repl_diagnostics(
    module: &beamtalk_core::ast::Module,
    diagnostics: Vec<Diagnostic>,
    unresolved_ffi_checked: bool,
    native_types_read: bool,
    diagnostics_overrides: &DiagnosticsTable,
    pre_checks: PreChecks<'_>,
    validate_lint_pass_expects: bool,
) -> Vec<Diagnostic> {
    finalize_diagnostics(
        module,
        diagnostics,
        FinalizeOptions {
            overrides: diagnostics_overrides,
            validate_lint_pass_expects,
            unresolved_ffi_checked,
            native_types_read,
            source: None,
            pre_checks,
        },
    )
}

/// Computes diagnostics with pre-defined REPL variables and pre-loaded class
/// entries from BEAM metadata (ADR 0050 Phase 4).
///
/// `pre_loaded_classes` are injected into the `ClassHierarchy` before `TypeChecking`,
/// making REPL-session user classes visible to the `TypeChecker`.
///
/// This is the REPL's diagnostics entry point (called from
/// `beamtalk-compiler-port`'s `compile_expression`/`compile`/`diagnostics`
/// request handlers). `diagnostics_overrides` is the package's `beamtalk.toml`
/// `[diagnostics]` severity-override table (ADR 0100 Rule 3); applying it
/// here — after `@expect` suppression, mirroring the order
/// [`compute_project_diagnostics`] uses — closes the surface-parity
/// gap: a package that sets `dnu = "error"` fails `beamtalk build`, shows
/// an `Error` in the LSP, *and* shows an `Error` at the REPL,
/// instead of a REPL-only soft `Hint`. Pass an empty table (the `Default`)
/// for callers with no manifest context, which is a complete no-op.
#[must_use]
pub fn compute_diagnostics_with_known_vars_and_classes(
    module: &beamtalk_core::ast::Module,
    parse_diagnostics: Vec<Diagnostic>,
    known_vars: &[&str],
    pre_loaded_classes: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    diagnostics_overrides: &beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable,
) -> Vec<Diagnostic> {
    let package =
        beamtalk_core::semantic_analysis::PackageContext::new().with_classes(pre_loaded_classes);
    let ctx = beamtalk_core::semantic_analysis::AnalysisContext::default()
        .with_known_vars(known_vars)
        .with_package(&package);
    let mut analysis_result = beamtalk_core::semantic_analysis::analyse_full(module, ctx);
    let mut diagnostics = parse_diagnostics;
    diagnostics.extend(std::mem::take(&mut analysis_result.diagnostics));
    finalize_repl_diagnostics(
        module,
        diagnostics,
        analysis_result.unresolved_ffi_checked,
        // No project, so no Erlang types.
        false,
        diagnostics_overrides,
        PreChecks::default(),
        false,
    )
}

/// Computes diagnostics with pre-defined REPL variables, pre-loaded classes,
/// and pre-loaded type aliases from earlier REPL turns (ADR 0108 Phase 8).
///
/// Mirrors [`compute_diagnostics_with_known_vars_and_classes`] — see its doc
/// — with `pre_loaded_aliases` additionally injected into the `AliasRegistry`
/// before `TypeChecking`, so a `::` annotation referencing a `type Name = ...`
/// declared in an *earlier* turn of the same session resolves instead of
/// producing an unresolved-type diagnostic.
#[must_use]
pub fn compute_diagnostics_with_known_vars_classes_and_aliases(
    module: &beamtalk_core::ast::Module,
    parse_diagnostics: Vec<Diagnostic>,
    known_vars: &[&str],
    pre_loaded_classes: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    pre_loaded_aliases: Vec<beamtalk_core::semantic_analysis::AliasInfo>,
    diagnostics_overrides: &beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable,
) -> Vec<Diagnostic> {
    let package = beamtalk_core::semantic_analysis::PackageContext::new()
        .with_classes(pre_loaded_classes)
        .with_aliases(pre_loaded_aliases);
    let ctx = beamtalk_core::semantic_analysis::AnalysisContext::default()
        .with_known_vars(known_vars)
        .with_package(&package);
    let mut analysis_result = beamtalk_core::semantic_analysis::analyse_full(module, ctx);
    let mut diagnostics = parse_diagnostics;
    diagnostics.extend(std::mem::take(&mut analysis_result.diagnostics));
    finalize_repl_diagnostics(
        module,
        diagnostics,
        analysis_result.unresolved_ffi_checked,
        // No project, so no Erlang types.
        false,
        diagnostics_overrides,
        PreChecks::default(),
        false,
    )
}

/// The analysis of `module` against `package` and `project`, with its diagnostics after the
/// parser's, not finalized yet.
fn analyse_with_package(
    module: &beamtalk_core::ast::Module,
    parse_diagnostics: Vec<Diagnostic>,
    known_vars: &[&str],
    package: &beamtalk_core::semantic_analysis::PackageContext,
    project: &beamtalk_core::semantic_analysis::ProjectAnalysisContext,
    options: &beamtalk_core::CompilerOptions,
    source: Option<&str>,
) -> (Vec<Diagnostic>, semantic_analysis::AnalysedModule) {
    let mut ctx = beamtalk_core::semantic_analysis::AnalysisContext::default()
        .with_options(options)
        .with_known_vars(known_vars)
        .with_package(package)
        .with_native_type_registry(project.native_type_registry.clone())
        .with_known_erlang_modules(project.known_erlang_modules.clone());
    ctx.knowledge_scope = project.knowledge_scope;
    if let Some(package) = project.package_name.as_deref() {
        ctx = ctx.with_current_package(package);
    }
    if let Some(known_packages) = &project.known_packages {
        ctx = ctx.with_known_packages(known_packages.clone());
    }
    let mut analysis_result = beamtalk_core::semantic_analysis::analyse_full(module, ctx);
    // Diagnostics are consumed by the finalizer below;
    // take them out so the rest of `analysis_result` can be returned for
    // codegen without cloning it.
    let analysis_diagnostics = std::mem::take(&mut analysis_result.diagnostics);
    let mut diagnostics = parse_diagnostics;
    diagnostics.extend(analysis_diagnostics);
    if let Some(source) = source {
        semantic_analysis::check_testcase_assertion_comments(
            module,
            source,
            &analysis_result.class_hierarchy,
            &mut diagnostics,
        );
    }
    (diagnostics, analysis_result)
}

/// What `beamtalk lint` reports about `module` and [`compute_diagnostics_and_analysis`] does
/// not (BT-7491): the findings of `lints`, the lint passes, and the lint findings of the
/// analysis. The module's `@expect` directives and the `[diagnostics]` table apply to them.
///
/// `lints` is handed in because the passes are in a crate of their own. The near-miss section
/// dividers are left out: every compile reports those already.
#[must_use]
#[allow(clippy::too_many_arguments)] // the project context the analysis is threaded through
pub fn compute_lint_findings(
    module: &beamtalk_core::ast::Module,
    source: &str,
    parse_diagnostics: Vec<Diagnostic>,
    package: &beamtalk_core::semantic_analysis::PackageContext,
    diagnostics_overrides: &DiagnosticsTable,
    project: &beamtalk_core::semantic_analysis::ProjectAnalysisContext,
    options: &beamtalk_core::CompilerOptions,
    lints: impl FnOnce(&semantic_analysis::AnalysedModule) -> Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    let (diagnostics, analysis) = analyse_with_package(
        module,
        parse_diagnostics,
        &[],
        package,
        project,
        options,
        Some(source),
    );
    let finalize = |diagnostics, linted| {
        finalize_repl_diagnostics(
            module,
            diagnostics,
            analysis.unresolved_ffi_checked,
            project.native_type_registry.is_some(),
            diagnostics_overrides,
            PreChecks::default(),
            linted,
        )
    };
    let mut all = lints(&analysis);
    all.extend(diagnostics.iter().cloned());
    let compiled = finalize(diagnostics, false);
    finalize(all, true)
        .into_iter()
        .filter(|d| {
            d.severity == Severity::Lint
                || !compiled
                    .iter()
                    .any(|c| c.span == d.span && c.message == d.message)
        })
        .collect()
}

/// [`compute_diagnostics_with_known_vars_classes_and_aliases`], additionally
/// returning the full [`AnalysedModule`](semantic_analysis::AnalysedModule) —
/// class hierarchy, semantic facts, inferred method return types, and the
/// `referenced_aliases` the compiler port ships back to populate the
/// Erlang-side alias-name → dependent-class index (`beamtalk_alias_xref`,
/// ADR 0108 hot-reload re-check trigger) — and taking the file's
/// [`ProjectAnalysisContext`](beamtalk_core::semantic_analysis::ProjectAnalysisContext).
///
/// Used by every compiler-port handler (`compile`, `compile_method`,
/// `diagnostics`, and `compile_expression`'s class/protocol-defining paths)
/// so they analyse a file under one scope; the ones that go on to run
/// codegen hand the analysis to `generate_analysed_module`
/// instead of re-deriving it from scratch.
///
/// `source` is the module's text when the caller holds the whole file or
/// class definition; it enables the `// =>`-in-`TestCase` warning.
///
/// `package` is the caller's cross-file knowledge: classes, protocols
/// (signature-only metadata for conformance/Dnu diagnostics), aliases, and,
/// ADR 0127 §10a / BT-3593, the full AST of every provision-bearing protocol
/// resolved from outside this module, which `trait_expansion::expand_module`
/// needs to flatten a cross-file/cross-package `uses:` line. A caller with no
/// such protocol to carry (a bare expression or a single-method patch, where
/// `uses:` cannot appear standalone) leaves the protocol ASTs empty: a `uses:`
/// then only resolves against protocols defined in the SAME module.
// Nine inputs, each independently load-bearing: the package is one bag, the rest are per-request.
#[allow(clippy::too_many_arguments)]
#[must_use]
pub fn compute_diagnostics_and_analysis(
    module: &beamtalk_core::ast::Module,
    parse_diagnostics: Vec<Diagnostic>,
    known_vars: &[&str],
    package: &beamtalk_core::semantic_analysis::PackageContext,
    diagnostics_overrides: &beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable,
    project: &beamtalk_core::semantic_analysis::ProjectAnalysisContext,
    options: &beamtalk_core::CompilerOptions,
    pre_checks: PreChecks<'_>,
    source: Option<&str>,
) -> (Vec<Diagnostic>, semantic_analysis::AnalysedModule) {
    let (diagnostics, analysis_result) = analyse_with_package(
        module,
        parse_diagnostics,
        known_vars,
        package,
        project,
        options,
        source,
    );
    let unresolved_ffi_checked = analysis_result.unresolved_ffi_checked;
    let diagnostics = finalize_repl_diagnostics(
        module,
        diagnostics,
        unresolved_ffi_checked,
        project.native_type_registry.is_some(),
        diagnostics_overrides,
        pre_checks,
        false,
    );
    (diagnostics, analysis_result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::source_analysis::{Severity, lex_with_eof, parse};

    #[test]
    fn compute_diagnostics_returns_parse_errors() {
        let source = "x := :="; // Invalid syntax
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let diagnostics = compute_diagnostics(&module, parse_diags);

        assert!(!diagnostics.is_empty());
    }

    #[test]
    fn compute_diagnostics_empty_for_valid_code() {
        let source = "x := 42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let diagnostics = compute_diagnostics(&module, parse_diags);

        assert!(diagnostics.is_empty());
    }

    #[test]
    fn compute_diagnostics_no_error_for_field_assignment_in_field_stored_block() {
        // self.onTick := [:x | self.sum := 0] must NOT emit the
        // stored-closure field error (ADR 0137: a block that writes a field is
        // legal wherever it is stored).
        let source = "self.onTick := [:x | self.sum := 0]";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_field_error = diagnostics.iter().any(|d| {
            d.message.contains("cannot assign to field") && d.message.contains("stored closure")
        });
        assert!(
            !has_field_error,
            "Should not have field-in-stored-block error for a block stored \
             into a field (BT-2797), got: {diagnostics:?}"
        );
    }

    #[test]
    fn compute_diagnostics_no_warning_for_captured_variable_mutation_in_stored_block() {
        // ADR 0041 Phase 3: Captured variable mutations in stored blocks are
        // supported via the Tier 2 stateful block protocol. No warning needed.
        let source = "count := 0. myBlock := [count := count + 1]";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let diagnostics = compute_diagnostics(&module, parse_diags);

        // Should NOT have a warning for captured variable mutation — Tier 2 handles it correctly
        let has_stale_warning = diagnostics
            .iter()
            .any(|d| d.message.contains("has no effect on outer scope"));
        assert!(
            !has_stale_warning,
            "Unexpected stale warning for captured variable mutation: {diagnostics:?}"
        );
    }

    #[test]
    fn compute_diagnostics_no_error_for_control_flow_blocks() {
        // Test: 10 timesRepeat: [self.sum := 0]
        let source = "10 timesRepeat: [self.sum := 0]";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let diagnostics = compute_diagnostics(&module, parse_diags);

        // Should NOT have field assignment error for control flow blocks
        let has_field_error = diagnostics
            .iter()
            .any(|d| d.message.contains("cannot assign to field"));
        assert!(
            !has_field_error,
            "Should not have field assignment error for control flow, got: {diagnostics:?}"
        );
    }

    #[test]
    fn compute_diagnostics_with_known_vars_suppresses_undefined_error() {
        // Without known vars, 'x' would be undefined
        let source = "x + 1";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        // With empty known_vars, should report undefined variable
        let diags_without = compute_diagnostics_with_known_vars(&module, parse_diags.clone(), &[]);
        assert!(
            diags_without
                .iter()
                .any(|d| d.message.contains("Undefined variable: x")),
            "Should report undefined variable without known vars"
        );

        // With 'x' in known_vars, should NOT report undefined
        let diags_with = compute_diagnostics_with_known_vars(&module, parse_diags, &["x"]);
        assert!(
            !diags_with
                .iter()
                .any(|d| d.message.contains("Undefined variable: x")),
            "Should not report undefined variable when in known_vars, got: {diags_with:?}"
        );
    }

    #[test]
    fn compute_diagnostics_with_known_vars_handles_multiple_vars() {
        // Expression using multiple REPL variables
        let source = "x + y * z";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        // All three should be recognized as known
        let diagnostics =
            compute_diagnostics_with_known_vars(&module, parse_diags, &["x", "y", "z"]);

        let has_undefined = diagnostics
            .iter()
            .any(|d| d.message.contains("Undefined variable"));
        assert!(
            !has_undefined,
            "Should not report any undefined variables, got: {diagnostics:?}"
        );
    }

    /// ADR 0100 Rule 3 surface parity: the REPL's diagnostics
    /// entry point must apply the `[diagnostics]` table exactly like
    /// `beamtalk build` and the LSP — a `dnu = "error"`
    /// override promotes the default `Hint` on an unresolved selector to
    /// `Error`, and an empty table (no manifest) is a complete no-op.
    #[test]
    fn compute_diagnostics_with_known_vars_and_classes_applies_severity_overrides() {
        use beamtalk_core::compilation::diagnostics_policy::{
            DiagnosticSeverityOverride, DiagnosticsTable,
        };
        use beamtalk_core::source_analysis::{DiagnosticCategory, Severity};

        let source = "\"hello\" frobnicate";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        // Baseline: empty table (no manifest) is a no-op — Rule 1 default is Hint.
        let baseline = compute_diagnostics_with_known_vars_and_classes(
            &module,
            parse_diags.clone(),
            &[],
            vec![],
            &DiagnosticsTable::new(),
        );
        assert!(
            baseline.iter().any(
                |d| d.category == Some(DiagnosticCategory::Dnu) && d.severity == Severity::Hint
            ),
            "expected a Dnu Hint with no overrides: {baseline:?}"
        );

        let mut table = DiagnosticsTable::new();
        table.insert(DiagnosticCategory::Dnu, DiagnosticSeverityOverride::Error);
        let overridden = compute_diagnostics_with_known_vars_and_classes(
            &module,
            parse_diags,
            &[],
            vec![],
            &table,
        );
        assert!(
            overridden
                .iter()
                .any(|d| d.category == Some(DiagnosticCategory::Dnu)
                    && d.severity == Severity::Error),
            "dnu = \"error\" override must promote the Dnu diagnostic to Error: {overridden:?}"
        );
    }

    // ── Actor subclass new/new: errors ──

    #[test]
    fn error_actor_subclass_new() {
        // Counter is an Actor subclass — using `new` should error
        let source = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1\n\nCounter new";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics.iter().any(|d| {
            d.message.contains("Actor subclass")
                && d.message.contains("spawn")
                && d.severity == beamtalk_core::source_analysis::Severity::Error
        });
        assert!(has_error, "Expected actor new error, got: {diagnostics:?}");
    }

    #[test]
    fn error_actor_subclass_new_with_args() {
        let source = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1\n\nCounter new: #{value => 0}";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics.iter().any(|d| {
            d.message.contains("Actor subclass")
                && d.message.contains("spawn")
                && d.message.contains("new:")
                && d.severity == beamtalk_core::source_analysis::Severity::Error
        });
        assert!(has_error, "Expected actor new: error, got: {diagnostics:?}");
    }

    #[test]
    fn no_warn_actor_subclass_spawn() {
        let source = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1\n\nCounter spawn";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_warning = diagnostics.iter().any(|d| {
            d.message.contains("Actor subclass")
                && d.severity == beamtalk_core::source_analysis::Severity::Warning
        });
        assert!(
            !has_warning,
            "Should not warn on spawn, got: {diagnostics:?}"
        );
    }

    #[test]
    fn no_warn_non_actor_new() {
        // Object subclass using new should NOT warn
        let source =
            "Object subclass: Point\n  state: x = 0\n  state: y = 0\n  getX => self.x\n\nPoint new";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_warning = diagnostics
            .iter()
            .any(|d| d.message.contains("Actor subclass") && d.message.contains("spawn"));
        assert!(
            !has_warning,
            "Should not warn for non-Actor subclass, got: {diagnostics:?}"
        );
    }

    #[test]
    fn warn_actor_new_has_hint() {
        let source = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1\n\nCounter new";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let diag = diagnostics
            .iter()
            .find(|d| d.message.contains("Actor subclass"))
            .expect("Should have actor warning");
        assert!(
            diag.hint.as_ref().is_some_and(|h| h.contains("spawn")),
            "Should have hint about spawn, got: {:?}",
            diag.hint
        );
    }

    // ── Field name validation ──

    #[test]
    fn warn_unknown_field_in_new() {
        let source = "Object subclass: Point\n  state: x = 0\n  state: y = 0\n  getX => self.x\n\nPoint new: #{#z => 1}";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_warning = diagnostics
            .iter()
            .any(|d| d.message.contains("unknown field") && d.message.contains('z'));
        assert!(
            has_warning,
            "Expected unknown field warning, got: {diagnostics:?}"
        );
    }

    #[test]
    fn no_warn_valid_fields_in_new() {
        let source = "Object subclass: Point\n  state: x = 0\n  state: y = 0\n  getX => self.x\n\nPoint new: #{#x => 1, #y => 2}";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_field_warning = diagnostics
            .iter()
            .any(|d| d.message.contains("unknown field"));
        assert!(
            !has_field_warning,
            "Should not warn for valid fields, got: {diagnostics:?}"
        );
    }

    #[test]
    fn warn_unknown_field_has_hint() {
        let source = "Object subclass: Point\n  state: x = 0\n  state: y = 0\n  getX => self.x\n\nPoint new: #{#z => 1}";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let diag = diagnostics
            .iter()
            .find(|d| d.message.contains("unknown field"))
            .expect("Should have unknown field warning");
        assert!(
            diag.hint
                .as_ref()
                .is_some_and(|h| h.contains('x') && h.contains('y')),
            "Should hint about declared fields, got: {:?}",
            diag.hint
        );
    }

    // ── Actor new inside a method body ──

    #[test]
    fn error_actor_new_inside_method_body() {
        // Actor new error should also fire inside method bodies
        let source = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1\n\nObject subclass: Factory\n  make => Counter new";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics.iter().any(|d| {
            d.message.contains("Actor subclass")
                && d.message.contains("spawn")
                && d.severity == beamtalk_core::source_analysis::Severity::Error
        });
        assert!(
            has_error,
            "Expected actor new error inside method, got: {diagnostics:?}"
        );
    }

    #[test]
    fn no_warn_class_without_state_in_new() {
        // Classes with no declared state should not warn about fields
        let source = "Object subclass: Empty\n  greet => 42\n\nEmpty new: #{#x => 1}";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_field_warning = diagnostics
            .iter()
            .any(|d| d.message.contains("unknown field"));
        assert!(
            !has_field_warning,
            "Should not warn about fields for class with no state, got: {diagnostics:?}"
        );
    }

    #[test]
    fn type_checker_warning_with_hint() {
        // Type checker should surface warnings with "Did you mean" hints
        let source = "42 lenght";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let type_warning = diagnostics.iter().find(|d| d.message.contains(" has no "));
        assert!(
            type_warning.is_some(),
            "Should emit type warning for unknown selector. Got: {diagnostics:?}"
        );
    }

    #[test]
    fn type_checker_dnu_severity_is_hint() {
        use beamtalk_core::source_analysis::Severity;

        let source = "42 foo";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu_diag = diagnostics.iter().find(|d| d.message.contains(" has no "));
        assert!(
            dnu_diag.is_some(),
            "Should have DNU diagnostic. Got: {diagnostics:?}"
        );
        assert_eq!(
            dnu_diag.unwrap().severity,
            Severity::Hint,
            "DNU diagnostics should be Hint severity, not Warning"
        );
    }

    // ── Empty method body warnings ──

    #[test]
    fn error_empty_instance_method_body() {
        let source = "Object subclass: Foo\n  doNothing =>";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics.iter().any(|d| {
            d.message.contains("doNothing")
                && d.message.contains("empty body")
                && d.severity == beamtalk_core::source_analysis::Severity::Error
        });
        assert!(has_error, "Expected empty body error, got: {diagnostics:?}");
    }

    #[test]
    fn error_empty_class_method_body() {
        let source = "Object subclass: Foo\n  class reset =>";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics.iter().any(|d| {
            d.message.contains("reset")
                && d.message.contains("empty body")
                && d.severity == beamtalk_core::source_analysis::Severity::Error
        });
        assert!(
            has_error,
            "Expected empty body error for class method, got: {diagnostics:?}"
        );
    }

    #[test]
    fn no_warning_for_nonempty_method() {
        let source = "Object subclass: Foo\n  getValue => 42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_empty_warning = diagnostics.iter().any(|d| d.message.contains("empty body"));
        assert!(
            !has_empty_warning,
            "Should not warn about non-empty method, got: {diagnostics:?}"
        );
    }

    #[test]
    fn empty_body_error_has_hint() {
        let source = "Object subclass: Foo\n  doNothing =>";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let error = diagnostics
            .iter()
            .find(|d| d.message.contains("empty body"));
        assert!(error.is_some(), "Expected error, got: {diagnostics:?}");
        assert!(error.unwrap().hint.is_some(), "Error should have a hint");
    }

    // ── @expect directive ──

    #[test]
    fn expect_dnu_suppresses_dnu_hint() {
        // @expect dnu before a message send that has a DNU hint
        let source = "@expect dnu\n42 foo";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "DNU hint should be suppressed by @expect dnu, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_dnu_stale_when_no_dnu() {
        // @expect dnu where there is no DNU diagnostic → stale warning
        let source = "@expect dnu\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "Should emit stale @expect error, got: {diagnostics:?}"
        );
    }

    #[test]
    fn default_off_narrowing_cast_neither_satisfies_nor_hides_expect_all() {
        // BT-4719: with `narrowing-cast` off, `@expect all` over a lone
        // narrowing cast is stale on every path, not just one.
        let source = "Object subclass: Reader\n  @expect all\n  read: opts :: Dictionary =>\n    n :: Integer := opts at: #max\n    n";
        let (module, parse_diags) = parse(lex_with_eof(source));
        let table = beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable::new();
        let via_native = compute_diagnostics_with_native_types(&module, parse_diags.clone(), None);
        let via_repl = compute_diagnostics_with_known_vars_and_classes(
            &module,
            parse_diags,
            &[],
            vec![],
            &table,
        );
        let texts = |ds: &[Diagnostic]| -> Vec<String> {
            ds.iter().map(|d| d.message.to_string()).collect()
        };
        assert_eq!(texts(&via_native), texts(&via_repl));
        assert!(
            via_repl
                .iter()
                .all(|d| d.category != Some(DiagnosticCategory::NarrowingCast)),
            "{via_repl:?}"
        );
    }

    #[test]
    fn explicit_off_narrowing_cast_matches_absent_key_for_expect_all() {
        use beamtalk_core::compilation::diagnostics_policy::DiagnosticSeverityOverride;
        let source = "Object subclass: Reader\n  @expect all\n  read: opts :: Dictionary =>\n    n :: Integer := opts at: #max\n    n";
        let run = |table: &beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable| {
            let (module, parse_diags) = parse(lex_with_eof(source));
            compute_diagnostics_with_known_vars_and_classes(
                &module,
                parse_diags,
                &[],
                vec![],
                table,
            )
            .iter()
            .map(|d| d.message.to_string())
            .collect::<Vec<_>>()
        };
        let absent = run(&beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable::new());
        let mut off = beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable::new();
        off.insert(
            DiagnosticCategory::NarrowingCast,
            DiagnosticSeverityOverride::Off,
        );
        assert_eq!(absent, run(&off));
    }

    #[test]
    fn expect_all_suppresses_any_diagnostic() {
        // @expect all suppresses any diagnostic on the following expression
        let source = "@expect all\n42 foo";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect all should suppress DNU, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_dnu_in_method_body() {
        // @expect dnu inside a method body
        let source = "Object subclass: Foo\n  test =>\n    @expect dnu\n    42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "DNU hint in method should be suppressed, got: {diagnostics:?}"
        );
    }

    // ── @expect type covers method-not-found at type-erasure boundaries ──

    #[test]
    fn expect_type_suppresses_dnu_hint() {
        // @expect type suppresses DNU hints in addition to type-mismatch warnings.
        let source = "@expect type\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect type should suppress DNU hint, got: {diagnostics:?}"
        );
        // And no stale error either
        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            !stale,
            "@expect type must not be stale when DNU hint is present, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_type_stale_when_neither_type_nor_dnu() {
        // @expect type is still stale when there is no type or DNU diagnostic.
        let source = "@expect type\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "@expect type on `42` (no diagnostic) must emit stale warning, got: {diagnostics:?}"
        );
    }

    #[test]
    fn unknown_expect_category_is_parse_error() {
        // @expect typo should emit a parse error (prevents silent suppression of nothing)
        let source = "@expect selfcapture\n42 foo";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics
            .iter()
            .any(|d| d.message.contains("unknown @expect category"));
        assert!(
            has_error,
            "Typo in @expect category should be a parse error, got: {diagnostics:?}"
        );
    }

    // ── Combined `@expect cat1, cat2` form ──

    #[test]
    fn expect_combined_categories_suppresses_dnu() {
        // @expect dnu, type is still valid single-line syntax when only one
        // category is actually needed — the comma form must not break the
        // plain single-category case.
        let source = "@expect dnu, type\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        assert!(
            parse_diags.is_empty(),
            "Should have no parse errors, got: {parse_diags:?}"
        );
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu, type should suppress DNU hint, got: {diagnostics:?}"
        );
        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            !stale,
            "@expect dnu, type must not be stale when DNU hint is present, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_combined_categories_unknown_name_skipped_valid_still_applies() {
        // A typo mixed into a category list should still report an
        // "unknown @expect category" error for the bad name, while the
        // other, valid name in the same directive still suppresses.
        let source = "@expect selfcapture, dnu\n42 foo";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let has_error = diagnostics
            .iter()
            .any(|d| d.message.contains("unknown @expect category"));
        assert!(
            has_error,
            "Typo in one of several categories should still be a parse error, got: {diagnostics:?}"
        );
        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "the other, valid category in the list should still suppress DNU, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_combined_categories_comma_does_not_continue_across_a_newline() {
        // A trailing comma at the end of an
        // @expect line (e.g. a typo or an aborted edit) must not have the
        // next line's leading identifier silently absorbed into the
        // category list just because it happens to spell a real category
        // name (`type` here doubles as a very plausible variable/receiver
        // name). The comma-continuation must be same-line only, mirroring
        // the existing same-line rule for the reason string.
        let source = "@expect dnu,\ntype unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, _parse_diags) = parse(tokens);

        match &module.expressions[0].expression {
            beamtalk_core::ast::Expression::ExpectDirective { categories, .. } => {
                assert_eq!(
                    categories,
                    &[beamtalk_core::ast::ExpectCategory::Dnu],
                    "the next line's `type` must not be absorbed into the category list"
                );
            }
            other => panic!("expected ExpectDirective, got: {other:?}"),
        }
        // The dangling comma must be consumed with its own diagnostic (not
        // left dangling as a stray token) so `type unknownMethod` still
        // parses as its own statement.
        assert_eq!(module.expressions.len(), 2, "got: {:?}", module.expressions);
        assert!(
            matches!(
                &module.expressions[1].expression,
                beamtalk_core::ast::Expression::MessageSend { .. }
            ),
            "the next line must still parse as its own statement, got: {:?}",
            module.expressions[1].expression
        );
    }

    #[test]
    fn expect_combined_categories_dangling_comma_does_not_truncate_class_body() {
        // A trailing comma at the end of a
        // declaration-level `@expect` line must not be left dangling —
        // `parse_class_body`'s caller treats a stray `,` as "not a valid
        // declaration" and would otherwise silently drop every subsequent
        // state/method declaration in the class (the same failure mode the
        // reason-string lookahead guards against).
        let source = "\
Object subclass: Foo
  @expect dnu,
  state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags
                .iter()
                .any(|d| d.message.contains("trailing ','")),
            "expected a diagnostic about the dangling comma, got: {parse_diags:?}"
        );
        assert!(
            !parse_diags.iter().any(|d| d
                .message
                .contains("must precede a state/field or method declaration")),
            "the class body must not be treated as truncated, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration after the dangling comma must still parse, got: {:?}",
            module.classes[0].state
        );
    }

    #[test]
    fn expect_declaration_no_category_garbage_does_not_truncate_class_body() {
        // Review follow-up: `@expect` immediately followed by a non-identifier,
        // non-string, same-line token (e.g. a stray `,`) with zero valid
        // categories parsed must not be left dangling either — same
        // class-body-truncation risk the dangling-comma-in-a-list fix
        // addresses, but for the "no identifier at all" branch.
        let source = "\
Object subclass: Foo
  @expect ,
  state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.iter().any(|d| d
                .message
                .contains("@expect must be followed by a category name")),
            "expected a parse error for the missing category, got: {parse_diags:?}"
        );
        assert!(
            !parse_diags.iter().any(|d| d
                .message
                .contains("must precede a state/field or method declaration")),
            "the class body must not be treated as truncated, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration after the bad @expect must still parse, got: {:?}",
            module.classes[0].state
        );
    }

    #[test]
    fn expect_declaration_no_category_on_own_line_preserves_next_line_declaration() {
        // Companion to the test above: when `@expect` has nothing at all
        // after it on its own line, the real next declaration on the
        // *following* line must be left completely alone (not consumed as
        // if it were garbage) — it's the legitimate next declaration, e.g.
        // a category name simply forgotten.
        let source = "\
Object subclass: Foo
  @expect
  state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.iter().any(|d| d
                .message
                .contains("@expect must be followed by a category name")),
            "expected a parse error for the missing category, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration on the next line must still parse, got: {:?}",
            module.classes[0].state
        );
    }

    #[test]
    fn expect_declaration_no_category_same_line_as_real_declaration_is_not_swallowed() {
        // Review follow-up: `@expect` with the category forgotten and NO
        // separator at all before the real declaration on the *same* line
        // (`@expect state: x = 0`) must not have `state:` swallowed as if
        // it were garbage — `state:` lexes as a Keyword, not an Identifier,
        // so it falls into the same "no category" recovery branch as a
        // stray `,`, but unlike a stray `,` it IS the real next
        // declaration and must be left alone.
        let source = "\
Object subclass: Foo
  @expect state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.iter().any(|d| d
                .message
                .contains("@expect must be followed by a category name")),
            "expected a parse error for the missing category, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration must not be swallowed, got: {:?}",
            module.classes[0].state
        );
    }

    #[test]
    fn expect_combined_categories_comma_continuation_into_a_declaration_keyword_is_not_swallowed() {
        // Review follow-up: the comma-continuation loop can also land on a
        // declaration keyword — `@expect dnu, state: x = 0` continues past
        // the comma (both `dnu,` and `state:` are on the same line), then
        // hits `state:` expecting another category identifier. `state:`
        // must be left alone here too, for the same reason as the test
        // above.
        let source = "\
Object subclass: Foo
  @expect dnu, state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.iter().any(|d| d
                .message
                .contains("@expect must be followed by a category name")),
            "expected a parse error for the missing second category, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration must not be swallowed, got: {:?}",
            module.classes[0].state
        );
    }

    #[test]
    fn expect_combined_categories_round_trips_through_unparse() {
        // @expect unresolved_ffi, type should round-trip through unparse.
        let source = "@expect unresolved_ffi, type\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect unresolved_ffi, type"),
            "Unparsed output should contain the combined category list, got: {output}"
        );
    }

    #[test]
    fn expect_combined_categories_on_method_declaration_round_trips() {
        // The motivating case: a combined @expect on a method
        // declaration (the form that previously required splitting into two
        // methods, since stacking two separate `@expect` lines before a
        // declaration was rejected outright).
        let source = "\
typed Object subclass: MyTyped
  @expect unresolved_ffi, type
  publicKeyModule => Erlang public_key
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        assert!(
            parse_diags.is_empty(),
            "Should have no parse errors, got: {parse_diags:?}"
        );

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect unresolved_ffi, type"),
            "Unparsed output should contain the combined category list, got: {output}"
        );
    }

    #[test]
    fn expect_with_no_category_on_declaration_does_not_truncate_class_body() {
        // A category-less `@expect` (not even an
        // invalid category name) followed by a stray token, e.g. a reason
        // string with nothing to attach to, must not derail parsing of the
        // rest of the class body. `parse_expect_tail`'s reason-string
        // lookahead deliberately runs even when no category was found, so
        // the stray string is consumed as a (discarded) reason rather than
        // left for `parse_class_body`'s caller to trip over as "not a valid
        // declaration" — which would otherwise silently end the class body
        // right there.
        let source = "\
Object subclass: Foo
  @expect \"oops\"
  state: x = 0
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.iter().any(|d| d
                .message
                .contains("@expect must be followed by a category name")),
            "expected a parse error for the missing category, got: {parse_diags:?}"
        );
        assert!(
            !parse_diags.iter().any(|d| d
                .message
                .contains("must precede a state/field or method declaration")),
            "the class body must not be treated as truncated, got: {parse_diags:?}"
        );
        assert_eq!(module.classes.len(), 1, "got: {:?}", module.classes);
        assert_eq!(
            module.classes[0].state.len(),
            1,
            "the state: x declaration after the bad @expect must still parse, got: {:?}",
            module.classes[0].state
        );
    }

    // ── Dead block assignment warning + @expect dead_assignment ──

    // ── @expect dead_assignment parsing and stale detection ──

    #[test]
    fn expect_dead_assignment_stale_when_no_diagnostic() {
        // @expect dead_assignment with no matching diagnostic → stale
        let source = "@expect dead_assignment\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "Should emit stale @expect when no dead assignment, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_dead_assignment_parses_correctly() {
        // @expect dead_assignment should parse without errors
        let source = "@expect dead_assignment\n42";
        let tokens = lex_with_eof(source);
        let (_, parse_diags) = parse(tokens);

        let has_parse_error = parse_diags
            .iter()
            .any(|d| d.message.contains("unknown @expect"));
        assert!(
            !has_parse_error,
            "dead_assignment should be a recognized @expect category, got: {parse_diags:?}"
        );
    }

    // ── Declaration-level @expect ──────────────────────────────────────

    #[test]
    fn typed_state_no_default_no_warning() {
        // A type annotation replaces the need for a default value.
        // `state: deps :: OrchestratorDeps` (no default) should produce no
        // uninitialized warning.
        let source = "\
Actor subclass: MyActor
  state: running :: Dictionary = #{}
  state: deps :: OrchestratorDeps
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let uninitialized = diagnostics
            .iter()
            .any(|d| d.message.contains("uninitialized"));
        assert!(
            !uninitialized,
            "Typed state without default should not warn (BT-1947), got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_type_on_method_suppresses_missing_annotation() {
        // @expect type before a method in a typed class should suppress
        // missing-type-annotation warnings.
        let source = "\
typed Object subclass: MyTyped
  @expect type
  first => 42
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let missing_annotation = diagnostics
            .iter()
            .any(|d| d.message.contains("Missing") && d.message.contains("type annotation"));
        assert!(
            !missing_annotation,
            "@expect type should suppress missing annotation warnings, got: {diagnostics:?}"
        );
    }

    #[test]
    fn stale_expect_on_state_declaration() {
        // @expect unused on a state field that is actually used should emit
        // a stale warning (since there is no unused-field diagnostic).
        let source = "\
Object subclass: Foo
  @expect unused
  state: x = 0

  getX => self.x
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "Should emit stale @expect when no matching diagnostic, got: {diagnostics:?}"
        );
    }

    #[test]
    fn stale_expect_on_method_declaration() {
        // @expect type on a fully-annotated method in a typed class should be stale.
        let source = "\
typed Object subclass: MyTyped
  @expect type
  getValue -> Integer => 42
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "Should emit stale @expect when method already has annotations, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_type_on_state_round_trips_through_unparse() {
        // Parsing and unparsing @expect type on state should round-trip.
        let source = "\
Actor subclass: MyActor
  @expect type
  state: deps :: OrchestratorDeps
";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect type"),
            "Unparsed output should contain @expect type, got: {output}"
        );
        assert!(
            output.contains("state: deps :: OrchestratorDeps"),
            "Unparsed output should contain the state declaration, got: {output}"
        );
    }

    #[test]
    fn expect_type_on_method_round_trips_through_unparse() {
        // Parsing and unparsing @expect type on a method should round-trip.
        let source = "\
typed Object subclass: MyTyped
  @expect type
  first => 42
";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect type"),
            "Unparsed output should contain @expect type, got: {output}"
        );
    }

    #[test]
    fn expect_before_invalid_position_in_class_body() {
        // @expect at the end of a class body (not before state/method) should error.
        let source = "\
Object subclass: Foo
  state: x = 0
  @expect type

Object subclass: Bar
  state: y = 0
";
        let tokens = lex_with_eof(source);
        let (_, parse_diags) = parse(tokens);

        let invalid_pos = parse_diags
            .iter()
            .any(|d| d.message.contains("must precede"));
        assert!(
            invalid_pos,
            "@expect before invalid position should produce error, got: {parse_diags:?}"
        );
    }

    // ── TypeAnnotation category ──

    #[test]
    fn expect_type_annotation_suppresses_missing_annotation() {
        // @expect type_annotation before a method in a typed class should suppress
        // missing-type-annotation warnings but not type mismatch warnings.
        let source = "\
typed Object subclass: MyTyped
  @expect type_annotation
  first => 42
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let missing_annotation = diagnostics
            .iter()
            .any(|d| d.message.contains("Missing") && d.message.contains("type annotation"));
        assert!(
            !missing_annotation,
            "@expect type_annotation should suppress missing annotation warnings, got: {diagnostics:?}"
        );
        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            !stale,
            "@expect type_annotation should not be stale, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_type_annotation_does_not_suppress_type_mismatch() {
        // @expect type_annotation should NOT suppress DNU/type-mismatch warnings.
        let source = "@expect type_annotation\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            dnu,
            "@expect type_annotation should NOT suppress DNU hints, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_type_annotation_on_state_field() {
        // @expect type_annotation on a state field in a typed class should suppress
        // the missing-annotation warning for that field.
        let source = "\
typed Object subclass: MyTyped
  @expect type_annotation
  state: count = 0
  getValue -> Integer => 42
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let missing_state = diagnostics.iter().any(|d| {
            d.message
                .contains("Missing type annotation for state field `count`")
        });
        assert!(
            !missing_state,
            "@expect type_annotation should suppress state field warning, got: {diagnostics:?}"
        );
    }

    // ── @expect reason strings ──

    #[test]
    fn expect_with_reason_parses_correctly() {
        // @expect dnu "FFI boundary" should parse without errors.
        let source = "@expect dnu \"FFI boundary\"\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        assert!(
            parse_diags.is_empty(),
            "Should have no parse errors, got: {parse_diags:?}"
        );
        let diagnostics = compute_diagnostics(&module, Vec::new());
        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu with reason should still suppress DNU, got: {diagnostics:?}"
        );
    }

    #[test]
    fn stale_expect_with_reason_includes_reason_text() {
        // Stale @expect with reason should include the reason in the warning message.
        let source = "@expect dnu \"FFI boundary\"\n42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .find(|d| d.message.contains("stale @expect"));
        assert!(
            stale.is_some(),
            "Should emit stale warning, got: {diagnostics:?}"
        );
        assert!(
            stale.unwrap().message.contains("FFI boundary"),
            "Stale warning should include reason text, got: {}",
            stale.unwrap().message
        );
    }

    #[test]
    fn expect_with_reason_round_trips_through_unparse() {
        // @expect type "reason" should round-trip through unparse.
        let source = "@expect dnu \"FFI boundary\"\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect dnu \"FFI boundary\""),
            "Unparsed output should contain reason string, got: {output}"
        );
    }

    #[test]
    fn expect_with_reason_on_declaration_round_trips() {
        // @expect type_annotation "migrating" on a declaration should round-trip.
        let source = "\
typed Object subclass: MyTyped
  @expect type_annotation \"migrating\"
  first => 42
";
        let tokens = lex_with_eof(source);
        let (module, _) = parse(tokens);

        let output = beamtalk_core::unparse::unparse_module(&module);
        assert!(
            output.contains("@expect type_annotation \"migrating\""),
            "Unparsed output should contain reason string, got: {output}"
        );
    }

    // ── Drift prevention — every Warning/Hint must have a category ──

    /// Compiles a source snippet and returns only the Warning/Hint diagnostics.
    fn warnings_and_hints(source: &str) -> Vec<Diagnostic> {
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let all = compute_diagnostics(&module, parse_diags);
        all.into_iter()
            .filter(|d| {
                matches!(
                    d.severity,
                    beamtalk_core::source_analysis::Severity::Warning
                        | beamtalk_core::source_analysis::Severity::Hint
                        | beamtalk_core::source_analysis::Severity::Lint
                )
            })
            .collect()
    }

    /// Every Warning/Hint/Lint diagnostic MUST have a category.
    ///
    /// This test compiles source snippets that trigger diagnostics from every
    /// compiler phase (parser, name resolver, semantic analysis, type checker,
    /// lint validators, etc.). If a new warning or hint is added anywhere in
    /// the compiler without setting `.with_category(...)`, this test will fail.
    ///
    /// To fix a failure: find the `Diagnostic::warning(...)` or
    /// `Diagnostic::hint(...)` call that produces the uncategorised diagnostic
    /// and chain `.with_category(DiagnosticCategory::Foo)` onto it.
    #[test]
    fn all_warnings_and_hints_have_categories() {
        // Each snippet is designed to trigger one or more Warning/Hint diagnostics
        // from a specific compiler phase. We collect them all and assert that every
        // single one has `category.is_some()`.
        let snippets: Vec<(&str, &str)> = vec![
            // ── Name resolver: unused variable ──
            (
                "unused variable",
                "Object subclass: Foo\n  bar => x := 42. 0",
            ),
            // ── Name resolver: variable shadowing ──
            (
                "variable shadowing",
                "Object subclass: Foo\n  bar =>\n    x := 1.\n    [| :x | x + 1] value: 2",
            ),
            // ── Name resolver: unreachable code ──
            (
                "unreachable code after early return",
                "Object subclass: Foo\n  bar => ^1. 2",
            ),
            // ── Type checker: DNU hint ──
            (
                "DNU hint on unknown method",
                "typed Object subclass: Foo\n  state: x :: Integer = 0\n  bar => self.x noSuchMethod",
            ),
            // ── Type checker: type mismatch hint ──
            (
                "type mismatch in typed class",
                "typed Object subclass: Foo\n  state: x :: Integer = 0\n  bar => self.x := \"hello\"",
            ),
            // ── Lint validator: always-true condition ──
            ("always-true condition", "true ifTrue: [1] ifFalse: [2]"),
            // Note: "actor new" (`Actor subclass: A ... A new`) used to live here as
            // a Warning/Hint exemplar, but a later change lifted Actor's `new`/`new:` into
            // real, hierarchy-resolvable `class sealed new`/`new:` declarations on
            // actor.bt — so the TypeChecker no longer treats the send as unknown and
            // stops contributing a Warning/Hint diagnostic for it (the DNU-style
            // secondary signal this snippet exercised). The actual "use spawn, not
            // new" protection is untouched: `check_actor_new_usage`
            // still raises a hard compile Error independent of hierarchy resolution
            // — see `semantic_analysis::tests::test_actor_new_error_in_standalone_method`
            // and `error_actor_subclass_new` below — just not a Warning/Hint/Lint this
            // category-completeness test cares about, so the snippet was removed
            // rather than left permanently vacuous.
            // ── Type checker: missing type annotation in typed class ──
            (
                "missing type annotation in typed class",
                "typed Object subclass: Foo\n  state: x = 0\n  bar => self.x",
            ),
            // ── Type checker: Dynamic inference warning in typed class ──
            (
                "dynamic inference in typed class",
                "typed Object subclass: Foo\n  state: x :: Integer = 0\n  bar :: Integer => self.x abs",
            ),
        ];

        let mut failures: Vec<String> = Vec::new();

        for (label, source) in &snippets {
            let diags = warnings_and_hints(source);
            for diag in &diags {
                if diag.category.is_none() {
                    failures.push(format!(
                        "[{label}] {severity:?} diagnostic has no category: \"{msg}\"",
                        severity = diag.severity,
                        msg = diag.message
                    ));
                }
            }
        }

        assert!(
            failures.is_empty(),
            "Found Warning/Hint/Lint diagnostics without categories \
             (drift prevention BT-1923):\n  {}",
            failures.join("\n  ")
        );
    }

    /// Sanity check — the drift prevention snippets actually produce diagnostics.
    ///
    /// If this test fails, it means the snippets no longer trigger any warnings/hints,
    /// which would make the category assertion vacuously true (and useless).
    #[test]
    fn drift_prevention_snippets_produce_diagnostics() {
        // A subset of snippets that should always produce at least one warning/hint.
        let must_produce = vec![
            (
                "unused variable",
                "Object subclass: Foo\n  bar => x := 42. 0",
            ),
            ("always-true condition", "true ifTrue: [1] ifFalse: [2]"),
            // "actor new" removed — see the matching note in
            // `all_warnings_and_hints_have_categories` above; it no longer produces
            // a Warning/Hint/Lint diagnostic now that Actor's `new`/`new:` are real,
            // resolvable class methods, only the unrelated hard compile Error this
            // Warning/Hint-scoped test doesn't collect.
            (
                "missing type annotation in typed class",
                "typed Object subclass: Foo\n  state: x = 0\n  bar => self.x",
            ),
        ];

        for (label, source) in must_produce {
            let diags = warnings_and_hints(source);
            assert!(
                !diags.is_empty(),
                "Snippet [{label}] should produce at least one Warning/Hint/Lint diagnostic \
                 but produced none — update the drift prevention test snippets"
            );
        }
    }

    // ── @expect inside block bodies ──────────────────────────────────

    #[test]
    fn expect_dnu_inside_block_body_suppresses_dnu() {
        // @expect dnu inside an ifTrue: [...] block body should suppress the DNU
        // hint on the next expression inside the same block.
        let source = "\
Object subclass: Foo
  test =>
    true ifTrue: [
      @expect dnu
      42 unknownMethod
    ]
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu inside block body should suppress DNU hint, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_dnu_inside_nested_block_works() {
        // @expect dnu inside a nested block (block-inside-block) should work.
        let source = "\
Object subclass: Foo
  test =>
    true ifTrue: [
      true ifTrue: [
        @expect dnu
        42 unknownMethod
      ]
    ]
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu inside nested block should suppress DNU, got: {diagnostics:?}"
        );
    }

    #[test]
    fn stale_expect_inside_block_body_is_reported() {
        // @expect dnu inside a block body where no DNU diagnostic fires should
        // produce a stale @expect warning.
        let source = "\
Object subclass: Foo
  test =>
    true ifTrue: [
      @expect dnu
      42
    ]
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            stale,
            "Stale @expect inside block body should be reported, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_at_method_level_still_works() {
        // Existing @expect at method-body level must remain unchanged.
        let source = "\
Object subclass: Foo
  test =>
    @expect dnu
    42 unknownMethod
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu at method level should still suppress DNU, got: {diagnostics:?}"
        );
    }

    #[test]
    fn expect_at_module_level_still_works() {
        // Existing @expect at module level must remain unchanged.
        let source = "@expect dnu\n42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let dnu = diagnostics.iter().any(|d| d.message.contains(" has no "));
        assert!(
            !dnu,
            "@expect dnu at module level should still suppress DNU, got: {diagnostics:?}"
        );
    }

    // ── Unified pipeline consistency ──────────────────────────────────

    #[test]
    fn project_diagnostics_matches_legacy_path() {
        // The unified `compute_project_diagnostics` must produce the
        // same diagnostics as the old `compute_diagnostics_with_native_types`
        // when given equivalent inputs (no cross-file classes, no dep registry).
        let source = "42 unknownMethod";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        // Old path
        let old_diags = compute_diagnostics_with_native_types(&module, parse_diags.clone(), None);

        // New unified path with default context (no project-level inputs)
        let ctx = ProjectDiagnosticContext::default();
        let new_diags = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        // Both should contain a DNU hint
        let old_dnu = old_diags.iter().any(|d| d.message.contains(" has no "));
        let new_dnu = new_diags.iter().any(|d| d.message.contains(" has no "));
        assert_eq!(
            old_dnu, new_dnu,
            "Old and new pipelines should agree on DNU diagnostics"
        );

        // Same number of diagnostics
        assert_eq!(
            old_diags.len(),
            new_diags.len(),
            "Old path produced {} diagnostics, new path produced {}: \nold: {old_diags:?}\nnew: {new_diags:?}",
            old_diags.len(),
            new_diags.len(),
        );
    }

    #[test]
    fn project_diagnostics_expect_type_in_typed_class() {
        // This is the exact case that previously diverged between CLI
        // and LSP. In a typed class, calling a method with no return annotation
        // triggers "expression inferred as Dynamic". `@expect type` must
        // suppress that warning in both pipelines.
        let source = "\
typed Object subclass: Callee
  helper => 42

typed Object subclass: Caller
  @expect type
  run => Callee new helper
";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let ctx = ProjectDiagnosticContext::default();
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        let stale = diagnostics
            .iter()
            .any(|d| d.message.contains("stale @expect"));
        assert!(
            !stale,
            "@expect type should not be stale in unified pipeline \
             (BT-2009 divergence case), got: {diagnostics:?}"
        );
    }

    #[test]
    fn project_diagnostics_with_cross_file_classes() {
        // When cross-file class metadata is provided, the unified
        // pipeline should use it for type checking. This verifies the
        // cross-file classes are actually threaded through to semantic analysis.

        // Parse a "helper" module to extract its ClassInfo
        let helper_source = "\
Object subclass: Helper
  greet => 42
";
        let helper_tokens = lex_with_eof(helper_source);
        let (helper_module, _) = parse(helper_tokens);
        let helper_infos =
            beamtalk_core::semantic_analysis::ClassHierarchy::extract_class_infos(&helper_module);

        // Parse a "user" module that references the helper class.
        // With cross-file classes, the type checker knows about Helper
        // and can verify `greet` exists, so no DNU hint is produced.
        let user_source = "Helper new greet";
        let user_tokens = lex_with_eof(user_source);
        let (user_module, parse_diags) = parse(user_tokens);

        // With cross-file classes: Helper is known, `greet` resolves cleanly.
        let package =
            beamtalk_core::semantic_analysis::PackageContext::new().with_classes(helper_infos);
        let ctx = ProjectDiagnosticContext {
            package: Some(&package),
            ..Default::default()
        };
        let diagnostics = compute_project_diagnostics(&user_module, user_source, parse_diags, &ctx);

        // `greet` should NOT produce a DNU hint when Helper is in the hierarchy.
        let dnu_greet = diagnostics
            .iter()
            .any(|d| d.message.contains(" has no ") && d.message.contains("greet"));
        assert!(
            !dnu_greet,
            "With cross-file classes, 'greet' should be resolved, got: {diagnostics:?}"
        );
    }

    #[test]
    fn project_diagnostics_surfaces_near_miss_divider() {
        // `compute_project_diagnostics` (the LSP-facing pipeline)
        // must actually surface a near-miss-divider finding, not just the
        // lint module's own unit tests in isolation.
        let source = "Object subclass: Foo\n  // === Section ====\n  bar => 1\n";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let ctx = ProjectDiagnosticContext::default();
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        let near_miss = diagnostics
            .iter()
            .find(|d| d.message.contains("section divider"));
        let near_miss = near_miss.unwrap_or_else(|| {
            panic!("expected a near-miss-divider diagnostic, got: {diagnostics:?}")
        });
        assert_eq!(near_miss.severity, Severity::Lint);
    }

    #[test]
    fn project_diagnostics_lint_error_override_does_not_promote_near_miss_divider() {
        // `apply_diagnostics_table` keys
        // purely on `DiagnosticCategory`, regardless of a diagnostic's
        // starting severity — so a project that sets `[diagnostics] lint =
        // "error"` must not be able to promote the near-miss-divider
        // diagnostic to `Severity::Error` and break `beamtalk build`
        // (which unconditionally skips `Severity::Lint`, but has no such
        // exemption for `Error`). Every other lint pass never reaches this
        // pipeline at all, so this key must stay a no-op for this one too.
        let source = "Object subclass: Foo\n  // === Section ====\n  bar => 1\n";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let mut overrides = beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable::new();
        overrides.insert(
            DiagnosticCategory::Lint,
            beamtalk_core::compilation::diagnostics_policy::DiagnosticSeverityOverride::Error,
        );
        let ctx = ProjectDiagnosticContext {
            diagnostics_overrides: overrides,
            ..Default::default()
        };
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        let near_miss = diagnostics
            .iter()
            .find(|d| d.message.contains("section divider"));
        let near_miss = near_miss.unwrap_or_else(|| {
            panic!("expected a near-miss-divider diagnostic, got: {diagnostics:?}")
        });
        assert_eq!(
            near_miss.severity,
            Severity::Lint,
            "near-miss-divider severity must never be promoted by the \
             `[diagnostics]` table, even when `lint = \"error\"` is set — \
             got: {diagnostics:?}"
        );
    }

    /// BT-5890: the LSP reports a reserved protocol name with the same text as
    /// the build, alongside the class shadowing warning rather than instead.
    #[test]
    fn project_diagnostics_reserve_stdlib_protocol_names() {
        let source = "Protocol define: Printable\n  asString -> String";
        let (module, parse_diags) = parse(lex_with_eof(source));
        let ctx = ProjectDiagnosticContext {
            options: beamtalk_core::CompilerOptions {
                stdlib_mode: false,
                ..Default::default()
            },
            ..Default::default()
        };
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);
        assert!(
            diagnostics.iter().any(|d| d.severity == Severity::Error
                && d.message == "`Printable` is a stdlib protocol; rename your protocol"),
            "{diagnostics:?}"
        );

        // The stdlib itself declares these protocols.
        let ctx = ProjectDiagnosticContext {
            options: beamtalk_core::CompilerOptions {
                stdlib_mode: true,
                ..Default::default()
            },
            ..Default::default()
        };
        let (module, parse_diags) = parse(lex_with_eof(source));
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);
        assert!(
            !diagnostics
                .iter()
                .any(|d| d.message.contains("is a stdlib protocol")),
            "{diagnostics:?}"
        );
    }

    #[test]
    fn project_diagnostics_stdlib_shadowing_in_non_stdlib_mode() {
        // The unified pipeline should run stdlib name shadowing
        // checks when stdlib_mode is false.
        let source = "Object subclass: Integer\n  foo => 42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let ctx = ProjectDiagnosticContext {
            options: beamtalk_core::CompilerOptions {
                stdlib_mode: false,
                ..Default::default()
            },
            ..Default::default()
        };
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        let has_shadow = diagnostics
            .iter()
            .any(|d| d.message.contains("conflicts with a stdlib class"));
        assert!(
            has_shadow,
            "Should warn about shadowing stdlib class name 'Integer', got: {diagnostics:?}"
        );
    }

    #[test]
    fn project_diagnostics_no_stdlib_shadowing_in_stdlib_mode() {
        // The unified pipeline should NOT run stdlib name shadowing
        // checks when stdlib_mode is true.
        let source = "Object subclass: Integer\n  foo => 42";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);

        let ctx = ProjectDiagnosticContext {
            options: beamtalk_core::CompilerOptions {
                stdlib_mode: true,
                ..Default::default()
            },
            ..Default::default()
        };
        let diagnostics = compute_project_diagnostics(&module, source, parse_diags, &ctx);

        let has_shadow = diagnostics
            .iter()
            .any(|d| d.message.contains("conflicts with a stdlib class"));
        assert!(
            !has_shadow,
            "Should NOT warn about shadowing in stdlib_mode, got: {diagnostics:?}"
        );
    }

    // ── ADR 0124 §6 (BT-3554): DefiniteAssignment surfaces through the same
    // `compute_diagnostics` pipeline every other category does — one Actor
    // finding, one Value finding. The predicate itself and its many edge
    // cases are covered exhaustively by
    // `beamtalk-core`'s `type_checker/tests/actor_construction_definite_assignment.rs`
    // and `value_construction_definite_assignment.rs`; these two just pin
    // that the language-service entry point the LSP/REPL/MCP actually call
    // reaches the same diagnostic, with its category, severity and hint text
    // intact end-to-end.

    #[test]
    fn definite_assignment_actor_finding_reaches_diagnostic_provider() {
        // `Connection spawn` supplies no `socket`, and no `initialize`
        // assigns it — the ADR 0124 §6 Implementation A2b (BT-1948) warning.
        let source =
            "typed Actor subclass: Connection\n  state: socket :: Integer\n\nConnection spawn";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let finding = diagnostics
            .iter()
            .find(|d| d.category == Some(DiagnosticCategory::DefiniteAssignment))
            .unwrap_or_else(|| {
                panic!("expected a DefiniteAssignment finding, got: {diagnostics:?}")
            });
        assert_eq!(finding.severity, Severity::Warning);
        assert!(
            finding.message.contains("socket") && finding.message.contains("Connection"),
            "message should name the unassigned field and its class: {}",
            finding.message
        );
        assert!(
            finding.hint.as_ref().is_some_and(|h| h.contains("late")),
            "hint should offer `late` as one of the Actor fixes: {finding:?}"
        );
    }

    #[test]
    fn definite_assignment_value_finding_reaches_diagnostic_provider() {
        // `Snapshot new` resolves to the auto-generated constructor and
        // supplies no `payload` — the ADR 0124 §6 Implementation A3+A4
        // (BT-3552) warning; the *only* definite-assignment check a Value
        // ever gets, since Values have no runtime post-`initialize` backstop.
        let source = "typed Value subclass: Snapshot\n  field: payload :: Integer\n\nSnapshot new";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let finding = diagnostics
            .iter()
            .find(|d| d.category == Some(DiagnosticCategory::DefiniteAssignment))
            .unwrap_or_else(|| {
                panic!("expected a DefiniteAssignment finding, got: {diagnostics:?}")
            });
        assert_eq!(finding.severity, Severity::Warning);
        assert!(
            finding.message.contains("payload") && finding.message.contains("Snapshot"),
            "message should name the unassigned field and its class: {}",
            finding.message
        );
        // No `late` fix for a Value (`late field:` is rejected, ADR 0124 §1)
        // — only supply/default/widen.
        assert!(
            finding.hint.as_ref().is_some_and(|h| !h.contains("late")),
            "a Value's hint must not offer `late` — it's rejected on `field:`: {finding:?}"
        );
    }

    // ── ADR 0124 §4d (BT-3555): UnguardedLateRead surfaces through the same
    // `compute_diagnostics` pipeline every other category does. The check
    // itself and its guard shapes are covered exhaustively by
    // `beamtalk-core`'s
    // `semantic_analysis::validators::unguarded_late_read_validators` unit
    // tests; this just pins that the language-service entry point the
    // LSP/REPL/MCP actually call reaches the same diagnostic, with its
    // category, severity and hint text intact end-to-end.

    #[test]
    fn unguarded_late_read_finding_reaches_diagnostic_provider() {
        // `terminate:` reads `self.proc` directly, with no `hasField:` guard
        // — ADR 0124 §4d, Implementation B6.
        let source = "typed Actor subclass: CodexClient\n  late state: proc :: Integer\n\n  terminate: reason => self.proc";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let finding = diagnostics
            .iter()
            .find(|d| d.category == Some(DiagnosticCategory::UnguardedLateRead))
            .unwrap_or_else(|| {
                panic!("expected an UnguardedLateRead finding, got: {diagnostics:?}")
            });
        assert_eq!(finding.severity, Severity::Warning);
        assert!(
            finding.message.contains("proc") && finding.message.contains("terminate:"),
            "message should name the unguarded slot and the lifecycle hook: {}",
            finding.message
        );
        assert!(
            finding
                .hint
                .as_ref()
                .is_some_and(|h| h.contains("hasField: #proc")),
            "hint should suggest the `hasField:` guard: {finding:?}"
        );
    }

    #[test]
    fn guarded_late_read_does_not_reach_diagnostic_provider() {
        // Same slot, guarded by `(self hasField: #proc) ifTrue: [...]` — no
        // finding at all.
        let source = "typed Actor subclass: CodexClient\n  late state: proc :: Integer\n\n  terminate: reason =>\n    (self hasField: #proc)\n      ifTrue: [self.proc]\n    nil";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.category == Some(DiagnosticCategory::UnguardedLateRead)),
            "a guarded read must not produce an UnguardedLateRead finding, got: {diagnostics:?}"
        );
    }

    // ── ADR 0134 (BT-3959): HandleInfoNoCatchAll surfaces through the same
    // `compute_diagnostics` pipeline. The check's arm shapes are covered by
    // `beamtalk-core`'s
    // `semantic_analysis::validators::handleinfo_catch_all_validators` unit
    // tests; this pins that the LSP/REPL/MCP entry point reaches it with its
    // category, severity and hint intact, and that a catch-all silences it.

    #[test]
    fn handle_info_no_catch_all_finding_reaches_diagnostic_provider() {
        let source = "Server subclass: Watcher\n  handleInfo: msg =>\n    msg match: [\n      {#tick, n} -> n;\n      #stop -> nil\n    ]";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let finding = diagnostics
            .iter()
            .find(|d| d.category == Some(DiagnosticCategory::HandleInfoNoCatchAll))
            .unwrap_or_else(|| {
                panic!("expected a HandleInfoNoCatchAll finding, got: {diagnostics:?}")
            });
        assert_eq!(finding.severity, Severity::Warning);
        assert!(
            finding.message.contains("`msg`") && finding.message.contains("#pattern_mismatch"),
            "message should name the scrutinee and the raised error: {}",
            finding.message
        );
        assert!(
            finding
                .hint
                .as_ref()
                .is_some_and(|h| h.contains("_ -> nil")),
            "hint should suggest the `_ -> nil` arm: {finding:?}"
        );
    }

    // ADR 0168 § 5: `PendingCallUnanswered` takes the same path. Its cases are
    // covered by `beamtalk-core`'s `pending_call_validators` unit tests.
    #[test]
    fn unanswered_pending_call_reaches_diagnostic_provider() {
        let source = "Actor subclass: Asker\n  ask: a :: Actor =>\n    PendingCall send: #run to: a\n    nil";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        let finding = diagnostics
            .iter()
            .find(|d| d.category == Some(DiagnosticCategory::PendingCallUnanswered))
            .unwrap_or_else(|| panic!("expected a finding, got: {diagnostics:?}"));
        assert_eq!(finding.severity, Severity::Warning);
        assert!(finding.message.contains("`Asker` is not a Server"));
    }

    #[test]
    fn handle_info_with_catch_all_does_not_reach_diagnostic_provider() {
        let source = "Server subclass: Watcher\n  handleInfo: msg =>\n    msg match: [\n      {#tick, n} -> n;\n      _ -> nil\n    ]";
        let tokens = lex_with_eof(source);
        let (module, parse_diags) = parse(tokens);
        let diagnostics = compute_diagnostics(&module, parse_diags);

        assert!(
            !diagnostics
                .iter()
                .any(|d| d.category == Some(DiagnosticCategory::HandleInfoNoCatchAll)),
            "a catch-all arm must silence the lint, got: {diagnostics:?}"
        );
    }
}
