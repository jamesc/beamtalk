// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The per-file diagnostic context and the project-level diagnostic pipeline.
//!
//! **DDD Context:** Compilation
//!
//! One context struct ([`ProjectDiagnosticContext`]) describes everything a
//! file is analysed against, whichever surface asks (`beamtalk build`, the
//! LSP, `beamtalk lint` and the MCP lint tools). Analysis is
//! [`analyse_with_context`]; the stages after it are owned by
//! [`finalize_diagnostics`](crate::compilation::diagnostics_policy::finalize_diagnostics),
//! which [`finalize_with_context`] fills in from the same struct. A surface
//! that runs extra passes between the two (`beamtalk lint`'s dedicated lint
//! passes) calls them one after the other instead of passing a hook in.

use crate::ast::Module;
use crate::compilation::diagnostics_policy::{FinalizeOptions, PreChecks, finalize_diagnostics};
use crate::semantic_analysis::validators::check_testcase_assertion_comments;
use crate::semantic_analysis::{AnalysedModule, AnalysisContext, analyse_full};
use crate::source_analysis::Diagnostic;

/// Project-level context for the unified diagnostic pipeline.
///
/// Bundles all optional inputs that vary between the CLI compiler and the LSP.
/// Both callers construct a `ProjectDiagnosticContext` and pass it to
/// [`compute_project_diagnostics`], ensuring the same post-analysis passes
/// run in both environments.
///
/// Fields that the LSP cannot supply (e.g. `dep_registry` in standalone mode)
/// are `Option` / default and the pipeline skips the corresponding pass.
#[derive(Debug, Default)]
pub struct ProjectDiagnosticContext<'a> {
    /// Compiler options (`stdlib_mode`, `warnings_as_errors`, etc.).
    pub options: crate::CompilerOptions,
    /// The package-level knowledge the file is analysed against, built once
    /// per package and shared by every file: the classes, protocols (metadata
    /// and the ASTs `uses:` flattening needs), protocol sources and type
    /// aliases of the other files and of the dependencies. `None` for a caller
    /// with no cross-file knowledge to offer — the pipeline degrades to
    /// same-file-only resolution.
    ///
    pub package: Option<&'a crate::semantic_analysis::PackageContext>,
    /// Whether the package's classes named like a class the file declares itself
    /// are left out of what analysis sees
    /// ([`AnalysisContext::excluding_own_classes`]). A caller that hands over
    /// the whole package's list (`beamtalk build`, `beamtalk lint`) sets it
    /// rather than filtering a copy of the list per file; the language service,
    /// whose list already omits the file's own contribution, leaves it off.
    pub exclude_own_classes: bool,
    /// Native type registry for FFI call inference (ADR 0075).
    pub native_type_registry:
        Option<std::sync::Arc<crate::semantic_analysis::type_checker::NativeTypeRegistry>>,
    /// Optional dependency registry for cross-package collision detection.
    pub dep_registry: Option<&'a crate::semantic_analysis::DependencyRegistry>,
    /// Whether to promote transitive dependency usage warnings to errors.
    pub strict_deps: bool,
    /// Per-category diagnostic severity overrides from `beamtalk.toml`'s
    /// `[diagnostics]` section (ADR 0100 Rule 3). Empty when the
    /// package has no manifest or no `[diagnostics]` section — absence
    /// preserves today's Rule 1 completeness-ladder defaults. Applied here,
    /// inside the shared pipeline, so the CLI (`beamtalk build`) and the LSP
    /// can never disagree about the resulting severity — see
    /// `crate::compilation::diagnostics_policy::apply_diagnostics_table`.
    pub diagnostics_overrides: crate::compilation::diagnostics_policy::DiagnosticsTable,
    /// The package's `[format] line-length` (BT-6344): what the `long-line`
    /// lint checks lines against, and what `beamtalk fmt` lays out to. The
    /// default (100) with no manifest.
    pub line_length: crate::unparse::LineLength,
    /// Whether the file being analysed lives under a project's `stubs/`
    /// directory (ADR 0075) — `declare native:` is only
    /// legal there. Callers derive this from the file path they're about to
    /// analyse (e.g. `SimpleLanguageService::diagnostics`); defaulting to
    /// `false` matches `AnalysisContext::is_stub_file`'s own default, so a
    /// caller that never sets this still correctly rejects `declare native:`
    /// outside `stubs/`.
    pub is_stub_file: bool,
    /// Basename (without extension) of the file being analysed, or `None`
    /// when there is no real file backing the module (REPL sessions,
    /// in-memory snippets). Used by
    /// [`check_class_file_name_agreement`](crate::semantic_analysis::module_validator::check_class_file_name_agreement)
    /// to validate that the file name agrees with the class it
    /// declares — a mismatch silently breaks self-dispatch codegen with no
    /// other diagnostic. Callers derive this from the file path they're
    /// about to analyse, mirroring `is_stub_file` above.
    pub source_file_stem: Option<String>,
}

/// Runs semantic analysis for `module` against `ctx`'s cross-file context.
///
/// The returned [`AnalysedModule`] still holds its own diagnostics; the caller
/// takes them (and may run further passes against its class hierarchy) before
/// calling [`finalize_with_context`].
#[must_use]
pub fn analyse_with_context(module: &Module, ctx: &ProjectDiagnosticContext<'_>) -> AnalysedModule {
    let mut analysis_ctx = AnalysisContext::default()
        .with_options(&ctx.options)
        .with_native_type_registry(ctx.native_type_registry.clone())
        .with_is_stub_file(ctx.is_stub_file);
    if let Some(package) = ctx.package {
        analysis_ctx = analysis_ctx.with_package(package);
    }
    if ctx.exclude_own_classes {
        analysis_ctx = analysis_ctx.excluding_own_classes();
    }
    analyse_full(module, analysis_ctx)
}

/// Finalizes `diagnostics` (the caller's assembled list) for a file analysed
/// against `ctx`: [`finalize_diagnostics`] with the pre-checks and tail the
/// context implies. `validate_lint_pass_expects` is true only for a caller that ran
/// `beamtalk-lint`'s passes (see [`FinalizeOptions`]).
#[must_use]
pub fn finalize_with_context(
    module: &Module,
    source: &str,
    mut diagnostics: Vec<Diagnostic>,
    analysis: &AnalysedModule,
    validate_lint_pass_expects: bool,
    ctx: &ProjectDiagnosticContext<'_>,
) -> Vec<Diagnostic> {
    check_testcase_assertion_comments(module, source, &analysis.class_hierarchy, &mut diagnostics);
    finalize_diagnostics(
        module,
        diagnostics,
        FinalizeOptions {
            overrides: &ctx.diagnostics_overrides,
            validate_lint_pass_expects,
            unresolved_ffi_checked: analysis.unresolved_ffi_checked,
            native_types_read: ctx.native_type_registry.is_some(),
            source: Some(source),
            pre_checks: PreChecks {
                file_stem: ctx.source_file_stem.as_deref(),
                stdlib_shadowing: !ctx.options.stdlib_mode,
                dep_registry: ctx.dep_registry,
                strict_deps: ctx.strict_deps,
                extra: Vec::new(),
            },
        },
    )
}

/// The project-level diagnostic pipeline: analysis followed by finalization.
///
/// `initial_diagnostics` are pre-analysis diagnostics (parse errors and any
/// earlier passes, e.g. `@primitive` validation); semantic and post-analysis
/// diagnostics are appended. `source` is the module's raw text, which the
/// near-miss-divider check needs for an accurate comment span.
#[must_use]
pub fn compute_project_diagnostics(
    module: &Module,
    source: &str,
    initial_diagnostics: Vec<Diagnostic>,
    ctx: &ProjectDiagnosticContext<'_>,
) -> Vec<Diagnostic> {
    compute_project_diagnostics_with_analysis(module, source, initial_diagnostics, ctx).0
}

/// [`compute_project_diagnostics`], additionally returning the
/// [`AnalysedModule`] its `analyse_full` call produced, so a caller that goes
/// on to run codegen (the CLI build) can lower it and hand it to codegen
/// instead of re-deriving it.
#[must_use]
pub fn compute_project_diagnostics_with_analysis(
    module: &Module,
    source: &str,
    initial_diagnostics: Vec<Diagnostic>,
    ctx: &ProjectDiagnosticContext<'_>,
) -> (Vec<Diagnostic>, AnalysedModule) {
    let mut diagnostics = initial_diagnostics;
    let mut analysis_result = analyse_with_context(module, ctx);
    // Take the diagnostics out so the rest of `AnalysisResult` can be handed
    // to codegen without cloning it.
    diagnostics.extend(std::mem::take(&mut analysis_result.diagnostics));
    let diagnostics =
        finalize_with_context(module, source, diagnostics, &analysis_result, false, ctx);
    (diagnostics, analysis_result)
}
