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
use crate::semantic_analysis::{AnalysisContext, AnalysisResult, analyse_full};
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
    /// Cross-file class metadata from other compilation units.
    /// Injected into the class hierarchy before type checking so that
    /// cross-file method resolution works.
    pub cross_file_classes: Vec<crate::semantic_analysis::class_hierarchy::ClassInfo>,
    /// Pre-loaded protocol definitions from other source files.
    pub pre_loaded_protocols: Vec<crate::semantic_analysis::protocol_registry::ProtocolInfo>,
    /// Full ASTs of provision-bearing protocols from other source files or
    /// dependency packages (ADR 0127 §10a; BT-3591) — carries the actual
    /// provided-method bodies `trait_expansion::expand_module` needs to
    /// flatten a cross-file/cross-package `uses:`, unlike `pre_loaded_protocols`
    /// above (name/signature metadata only). Empty for a caller with no
    /// cross-file/cross-package carrying to offer.
    pub pre_loaded_protocol_defs: Vec<crate::ast::ProtocolDefinition>,
    /// Source identity (file and declaring package) of the protocols in
    /// `pre_loaded_protocol_defs` (ADR 0127 §3) — analysis resolves a
    /// provision's free class names in the protocol's package. Empty keeps
    /// resolution in the user's package.
    pub pre_loaded_protocol_sources: crate::semantic_analysis::ProtocolSourceMap,
    /// Pre-loaded type alias definitions from other source files in the same
    /// package (ADR 0108). Mirrors `pre_loaded_protocols` — seeded
    /// into the `AliasRegistry` before the current module's own aliases are
    /// registered, so a `type Name = ...` declared in a different file
    /// resolves cross-file the same way a cross-file class reference already
    /// does. Empty for callers that don't (yet) supply project-wide alias
    /// metadata — the pipeline degrades to today's same-file-only resolution.
    pub pre_loaded_aliases: Vec<crate::semantic_analysis::AliasInfo>,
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
/// The returned [`AnalysisResult`] still holds its own diagnostics; the caller
/// takes them (and may run further passes against its class hierarchy) before
/// calling [`finalize_with_context`].
#[must_use]
pub fn analyse_with_context(module: &Module, ctx: &ProjectDiagnosticContext<'_>) -> AnalysisResult {
    // `pre_loaded_aliases` is threaded through so a cross-file/package type
    // alias resolves the way a cross-file class reference does — see
    // `AnalysisContext::pre_loaded_aliases`'s doc.
    let analysis_ctx = AnalysisContext::default()
        .with_options(&ctx.options)
        .with_pre_loaded_classes(ctx.cross_file_classes.clone())
        .with_pre_loaded_protocols(ctx.pre_loaded_protocols.clone())
        .with_pre_loaded_protocol_defs(ctx.pre_loaded_protocol_defs.clone())
        .with_protocol_sources(ctx.pre_loaded_protocol_sources.clone())
        .with_pre_loaded_aliases(ctx.pre_loaded_aliases.clone())
        .with_native_type_registry(ctx.native_type_registry.clone())
        .with_is_stub_file(ctx.is_stub_file);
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
    diagnostics: Vec<Diagnostic>,
    unresolved_ffi_checked: bool,
    validate_lint_pass_expects: bool,
    ctx: &ProjectDiagnosticContext<'_>,
) -> Vec<Diagnostic> {
    finalize_diagnostics(
        module,
        diagnostics,
        FinalizeOptions {
            overrides: &ctx.diagnostics_overrides,
            validate_lint_pass_expects,
            unresolved_ffi_checked,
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
/// [`AnalysisResult`] its `analyse_full` call produced, so a caller that goes
/// on to run codegen (the CLI build) can thread it into
/// `CodegenOptions::with_analysis` instead of re-deriving it.
#[must_use]
pub fn compute_project_diagnostics_with_analysis(
    module: &Module,
    source: &str,
    initial_diagnostics: Vec<Diagnostic>,
    ctx: &ProjectDiagnosticContext<'_>,
) -> (Vec<Diagnostic>, AnalysisResult) {
    let mut diagnostics = initial_diagnostics;
    let mut analysis_result = analyse_with_context(module, ctx);
    // Take the diagnostics out so the rest of `AnalysisResult` can be handed
    // to codegen without cloning it.
    diagnostics.extend(std::mem::take(&mut analysis_result.diagnostics));
    let diagnostics = finalize_with_context(
        module,
        source,
        diagnostics,
        analysis_result.unresolved_ffi_checked,
        false,
        ctx,
    );
    (diagnostics, analysis_result)
}
