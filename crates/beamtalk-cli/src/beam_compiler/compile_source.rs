// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk source → Core Erlang front end: analysis and code generation.
//!
//! **DDD Context:** Compilation
//!
//! `CompileContext` and `ClassHierarchyContext` carry the cross-file inputs;
//! `compile_source_with_bindings` runs lex → parse → analyse → codegen for one
//! file and `write_core_erlang_with_bindings` writes the result. This is the
//! front-end half of the former `beam_compiler.rs` (BT-4700); the
//! `BeamCompiler` driver stays in the parent module. Behaviour is unchanged and
//! every item is re-exported from `beam_compiler` under its old path.

use super::{validate_module_name, write_core_erlang_bytes};
use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};
use tracing::{debug, error, instrument, trace};

/// Cross-file class hierarchy data needed during compilation.
///
/// Groups the three class hierarchy indexes that are threaded through the
/// compilation pipeline — eliminating repeated parameter triples in
/// `compile_file`, `compile_source_with_bindings`, and
/// `write_core_erlang_with_bindings`.
///
/// **DDD Context:** Compilation
#[derive(Debug, Clone, Default)]
pub struct ClassHierarchyContext {
    /// Maps Beamtalk class names to their compiled Erlang module names.
    /// E.g., `"AppSup"` → `"bt@my_app@supervision@app_sup"`.
    pub class_module_index: std::collections::HashMap<String, String>,
    /// Maps class names to their direct superclass names.
    /// E.g., `"MyChild"` → `"MyParent"`.
    pub class_superclass_index: std::collections::HashMap<String, String>,
    /// The package-level knowledge every file of the build is analysed and
    /// generated against, shared by all of them: the `ClassInfo`s of all source
    /// files in the compilation unit and of the dependencies (injected into
    /// each file's hierarchy so cross-file method resolution works without
    /// reading BEAM files), cross-file protocols (metadata, and the ASTs
    /// `uses:` flattening needs, with the file each was parsed from) and type
    /// aliases. See [`PackageContext`](beamtalk_core::semantic_analysis::PackageContext)
    /// for what each list means. Built once per build; the CLI build path
    /// leaves the protocol metadata empty and fills the aliases from every
    /// source file in the unit, including the file being compiled, since
    /// analysis lets the module's own declaration win.
    pub package: std::sync::Arc<beamtalk_core::semantic_analysis::PackageContext>,
}

/// Compilation context bundling hierarchy data with dependency resolution settings.
///
/// Groups the `ClassHierarchyContext`, optional dependency registry, and
/// strict-deps flag that are threaded through `compile_file` and
/// `compile_source_with_bindings`. Avoids passing these as separate parameters.
///
/// **DDD Context:** Compilation
#[derive(Debug, Default)]
pub struct CompileContext<'a> {
    /// Cross-file class hierarchy indexes.
    pub hierarchy: ClassHierarchyContext,
    /// Optional dependency registry for cross-package collision detection.
    pub dep_registry: Option<&'a beamtalk_core::semantic_analysis::DependencyRegistry>,
    /// Whether to promote transitive dependency usage warnings to errors.
    pub strict_deps: bool,
    /// Native type registry for FFI call inference during build (ADR 0075).
    ///
    /// When set, semantic analysis threads it through
    /// [`beamtalk_core::semantic_analysis::AnalysisContext::with_native_type_registry`]
    /// so that `Erlang <module> <function>:` calls get return type inference and
    /// argument type checking in build output, not just the LSP.
    pub native_type_registry: Option<std::sync::Arc<NativeTypeRegistry>>,
    /// Per-category diagnostic severity overrides from `beamtalk.toml`'s
    /// `[diagnostics]` section (ADR 0100 Rule 3). Empty when the package has
    /// no manifest or no `[diagnostics]` section — absence preserves today's
    /// Rule 1 completeness-ladder defaults.
    ///
    /// An unchanged file's diagnostics, replayed from `build.rs`'s
    /// diagnostics sidecar instead of recompiled, keep whatever
    /// `diagnostics_overrides` (and `suppress_warnings`/`warnings_as_errors`)
    /// were in effect the last time that file was *actually* compiled.
    /// Editing `beamtalk.toml`'s `[diagnostics]` table, or passing different
    /// warning flags, without touching any `.bt` source therefore doesn't
    /// re-filter already-unchanged files until they're next recompiled
    /// (content change or `--force`) — a known, narrow limitation of the
    /// replay path, not a bug in this field itself.
    pub diagnostics_overrides: beamtalk_package::manifest::DiagnosticsTable,
    /// Where diagnostics that lie in a flattened trait provision's protocol
    /// file are reported (ADR 0127 §3). Disabled by default (each file
    /// prints its own immediately); a whole-package build enables it so a
    /// provision shared by many users is reported once across all of them.
    pub provision_sink: ProvisionSink,
}

/// Collects flattened-provision diagnostics across the files of one build so
/// they can be reported once, against the protocol's file (ADR 0127 §3,
/// "Source locations"). See [`CompileContext::provision_sink`].
#[derive(Debug, Default)]
pub struct ProvisionSink {
    collected: Option<std::sync::Mutex<Held>>,
}

#[derive(Debug, Default)]
struct Held {
    provisions: Vec<beamtalk_core::source_analysis::Diagnostic>,
    /// What the analysed files reported in their own text.
    reported: Vec<beamtalk_core::semantic_analysis::protocol_source::ReportedFinding>,
}

impl ProvisionSink {
    /// A sink that accumulates until [`Self::flush`].
    #[must_use]
    pub fn collecting() -> Self {
        Self {
            collected: Some(std::sync::Mutex::new(Held::default())),
        }
    }

    /// Reports the provision-tagged diagnostics among `diagnostics`, those of
    /// the file at `path`: held until [`Self::flush`] when collecting, printed
    /// now otherwise.
    pub fn report(
        &self,
        path: &str,
        diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
        protocol_sources: &beamtalk_core::semantic_analysis::ProtocolSourceMap,
        options: &beamtalk_core::CompilerOptions,
    ) {
        let tagged = diagnostics
            .iter()
            .filter(|d| d.provision.is_some())
            .cloned();
        if let Some(collected) = &self.collected {
            let mut held = collected
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            held.provisions.extend(tagged);
            held.reported.extend(
                beamtalk_core::semantic_analysis::protocol_source::ReportedFinding::of_file(
                    path,
                    diagnostics,
                ),
            );
        } else {
            crate::diagnostic::print_provision_diagnostics(tagged, protocol_sources, options);
        }
    }

    fn take(&self) -> Held {
        self.collected
            .as_ref()
            .map_or_else(Held::default, |collected| {
                std::mem::take(
                    &mut *collected
                        .lock()
                        .unwrap_or_else(std::sync::PoisonError::into_inner),
                )
            })
    }

    /// Takes everything collected so far, leaving the sink empty (always
    /// empty for a non-collecting sink).
    #[cfg(test)]
    pub(crate) fn drain(&self) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
        self.take().provisions
    }

    /// Prints everything collected so far (merged across users) and empties
    /// the sink. A no-op for a non-collecting sink. Returns what it left out
    /// because the protocol's own file already reported it.
    pub fn flush(
        &self,
        protocol_sources: &beamtalk_core::semantic_analysis::ProtocolSourceMap,
        options: &beamtalk_core::CompilerOptions,
    ) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
        let mut held = self.take();
        let repeated = beamtalk_core::semantic_analysis::protocol_source::take_reported_provisions(
            &mut held.provisions,
            &held.reported,
            protocol_sources,
        );
        crate::diagnostic::print_provision_diagnostics(held.provisions, protocol_sources, options);
        repeated
    }
}

/// Reports the package's pre-loaded type alias collisions once (BT-6135):
/// each is printed against the file that declares the colliding alias (read
/// from disk for its line numbers), not against whichever file's analysis
/// found it. File analysis leaves them out
/// ([`PackageContext::with_alias_collisions_reported_by_caller`]), so this is
/// the only report. Returns the diagnostics reported, for the run's summary and
/// verdict.
///
/// [`PackageContext::with_alias_collisions_reported_by_caller`]: beamtalk_core::semantic_analysis::PackageContext::with_alias_collisions_reported_by_caller
pub fn report_alias_collisions(
    ctx: &CompileContext<'_>,
    options: &beamtalk_core::CompilerOptions,
) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
    let mut reported = Vec::new();
    for collision in ctx
        .hierarchy
        .package
        .alias_collisions(options.current_package.as_deref())
    {
        let (path, source) = beamtalk_package::lint_pipeline::alias_collision_report_target(
            &collision,
            &beamtalk_package::unsaved_sources::UnsavedSources::default(),
        );
        crate::diagnostic::print_diagnostics_text(
            std::slice::from_ref(&collision.diagnostic),
            &path,
            &source,
            options,
        );
        reported.push(collision.diagnostic);
    }
    reported
}

/// What [`write_core_erlang_with_bindings`] compiles: exactly one tree, so a
/// module and an analysis from different sources cannot be paired by mistake.
///
/// `analysed` is the output of
/// [`analyse_full`](beamtalk_core::semantic_analysis::analyse_full), lowered
/// for codegen; codegen compiles its prepared tree and consumes its class
/// hierarchy, semantic facts and inferred return types. `Written` is the
/// self-sufficient path: codegen derives all of that itself.
#[derive(Debug)]
pub enum CoreErlangInput<'a> {
    /// A module with no analysis: codegen analyses it itself.
    Written(&'a beamtalk_core::ast::Module),
    /// A lowered analysed module (the build pipeline).
    Analysed(Box<beamtalk_core::semantic_analysis::AnalysedModule>),
}

/// Writes Core Erlang code with primitive bindings.
///
/// ADR 0007 Phase 3: Same as [`write_core_erlang`] but accepts
/// a binding table for pragma-driven dispatch.
///
/// Returns the `ThreadedIr` verifier diagnostics (ADR 0111 amendment, BT-3724)
/// — warnings only; the file is written regardless. The caller prints them.
///
/// # Errors
///
/// Returns an error if the module name is invalid, code generation fails,
/// or the output file cannot be written.
#[allow(clippy::too_many_arguments)]
pub fn write_core_erlang_with_bindings(
    input: CoreErlangInput<'_>,
    module_name: &str,
    output_path: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
    bindings: &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable,
    hierarchy: &ClassHierarchyContext,
    source: Option<(&str, Option<&str>)>,
    package_root: Option<std::path::PathBuf>,
    native_type_registry: Option<std::sync::Arc<NativeTypeRegistry>>,
) -> Result<Vec<beamtalk_core::source_analysis::Diagnostic>> {
    validate_module_name(module_name)?;

    let codegen_options = codegen_options(
        module_name,
        options,
        bindings,
        hierarchy,
        source,
        package_root,
        native_type_registry,
    );
    // When the caller ran `analyse_full` itself (via
    // `compute_project_diagnostics_with_analysis`), codegen compiles the
    // analysed module's prepared tree and consumes its class hierarchy,
    // semantic facts and inferred method return types instead of re-deriving
    // all of them, including a second full type-checking pass.
    write_core_erlang_with_options(input, codegen_options, output_path)
}

/// The options a file is generated with.
fn codegen_options(
    module_name: &str,
    options: &beamtalk_core::CompilerOptions,
    bindings: &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable,
    hierarchy: &ClassHierarchyContext,
    source: Option<(&str, Option<&str>)>,
    package_root: Option<std::path::PathBuf>,
    native_type_registry: Option<std::sync::Arc<NativeTypeRegistry>>,
) -> beamtalk_codegen::core_erlang::CodegenOptions {
    let (source_text, source_path) = match source {
        Some((text, path)) => (Some(text), path),
        None => (None, None),
    };
    beamtalk_codegen::core_erlang::CodegenOptions::new(module_name)
        .with_bindings(bindings.clone())
        .with_source_opt(source_text)
        .with_stdlib_mode(options.stdlib_mode)
        // ADR 0167 §4: development and test builds only. The one stdlib build is
        // what releases ship, so its constructors are covered by the sweep
        // (`beamtalk_constructor_sweep`) and not checked at run time.
        .with_constructor_check(!options.optimize_beam && !options.stdlib_mode)
        .with_class_module_index(hierarchy.class_module_index.clone())
        .with_class_superclass_index(hierarchy.class_superclass_index.clone())
        .with_source_path_opt(source_path)
        .with_package_root(package_root)
        // The package's classes and cross-module type aliases (so an
        // alias-typed annotation referencing a `type Name = ...` from another
        // module in the same compilation unit resolves to a `user_type`
        // reference in generated `-spec`/`-type` attributes instead of falling
        // through to `any()`): one shared context, not a copy per file. The
        // generator still copies the protocol sources out of it per file.
        .with_package(std::sync::Arc::clone(&hierarchy.package))
        .with_native_type_registry(native_type_registry)
        // ADR 0098 Phase 3: bake the producing-toolchain identity into __beamtalk_meta.
        .with_provenance(
            env!("BEAMTALK_VERSION"),
            crate::commands::build_stamp::current_otp_version(),
        )
}

/// What `beamtalk check` finds in one file: what analysis finds and, if that lets
/// the file pass, what code generation refuses, such as a field that a `TestCase`
/// assigns in a block (BT-7410). `beamtalk build` and `beamtalk test` stop at the
/// same mistakes.
///
/// Prints nothing, so files can be checked at the same time; the caller hands the
/// findings to [`report_findings`].
///
/// # Errors
///
/// The file cannot be read.
pub(crate) fn check_source(
    source_path: &Utf8Path,
    module_name: &str,
    options: &beamtalk_core::CompilerOptions,
    bindings: &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable,
    ctx: &CompileContext<'_>,
    cached_ast: Option<crate::commands::build::CachedAst>,
) -> Result<CheckedSource> {
    let AnalysedSource {
        source,
        mut diagnostics,
        mut analysed,
    } = analyse_source(source_path, options, ctx, cached_ast)?;
    if !diagnostics_are_errors(&diagnostics, options, &ctx.diagnostics_overrides) {
        beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysed);
        let embedded = beamtalk_project::package::embedded_source_path(source_path.as_std_path());
        let codegen_options = codegen_options(
            module_name,
            options,
            bindings,
            &ctx.hierarchy,
            Some((&source, Some(embedded.as_str()))),
            beamtalk_project::package::find_package_root(source_path.as_std_path()),
            ctx.native_type_registry.clone(),
        );
        let refusal =
            beamtalk_codegen::core_erlang::refusal_of_analysed_module(analysed, codegen_options);
        diagnostics.extend(refusal.map(|mut refusal| {
            // As analysis stamps it: no package for a protocol of this one.
            if let Some(origin) = refusal.provision.as_mut()
                && origin.package.as_deref() == options.current_package.as_deref()
            {
                origin.package = None;
            }
            refusal
        }));
    }
    Ok(CheckedSource {
        source,
        diagnostics,
    })
}

/// What [`check_source`] found in a file.
pub(crate) struct CheckedSource {
    pub(crate) source: String,
    pub(crate) diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
}

/// Generates Core Erlang with fully prepared `codegen_options` and writes it,
/// returning only the `ThreadedIr` verifier diagnostics (warnings; the output
/// is written regardless — ADR 0111 amendment, BT-3724).
///
/// Split out of [`write_core_erlang_with_bindings`] so a test can inject a
/// verifier violation through the options.
fn write_core_erlang_with_options(
    input: CoreErlangInput<'_>,
    codegen_options: beamtalk_codegen::core_erlang::CodegenOptions,
    output_path: &Utf8Path,
) -> Result<Vec<beamtalk_core::source_analysis::Diagnostic>> {
    let generated = match input {
        CoreErlangInput::Analysed(analysed) => {
            beamtalk_codegen::core_erlang::generate_analysed_module_surfacing_verifier(
                *analysed,
                codegen_options,
            )
        }
        CoreErlangInput::Written(module) => {
            beamtalk_codegen::core_erlang::generate_module_surfacing_verifier(
                module,
                codegen_options,
            )
        }
    };
    let (core_erlang, verifier_diagnostics) = generated
        .into_diagnostic()
        .wrap_err("Failed to generate Core Erlang")?;

    write_core_erlang_bytes(&core_erlang, output_path)?;
    Ok(verifier_diagnostics)
}

/// Compiles a Beamtalk source file (.bt) to Core Erlang (.core).
///
/// This is the single compilation domain service used by all CLI commands
/// (build, build-stdlib). It handles the full pipeline:
/// read source → lex → parse → validate → report diagnostics → generate Core Erlang.
///
/// # Arguments
///
/// * `source_path` - Path to the `.bt` source file
/// * `module_name` - Module name for the generated Core Erlang
/// * `core_output` - Path where the `.core` file should be written
/// * `options` - Compiler options (stdlib mode, primitive handling)
///
/// # Errors
///
/// Returns an error if reading, parsing, or code generation fails,
/// or if any diagnostic has error severity.
#[instrument(skip_all, fields(path = %source_path, module = module_name))]
pub fn compile_source(
    source_path: &Utf8Path,
    module_name: &str,
    core_output: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    compile_source_with_bindings(
        source_path,
        module_name,
        core_output,
        options,
        &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
        &CompileContext::default(),
        None,
    )
    .map(|_diags| ())
}

/// Whether `diagnostics` fail the build/check gate: any error-severity
/// diagnostic, or — under `warnings_as_errors` — any warning/hint.
///
/// Deprecation-category warnings and structural validation warnings
/// (`UnresolvedClass`, `UnresolvedFfi`, `ArityMismatch`) are excluded from
/// warnings-as-errors because they can produce false positives when compiling
/// single files that reference classes, FFI modules, or arities defined in
/// other compilation units.
///
/// ADR 0100 Rule 3: that exclusion is itself the Rule 1 default
/// for those categories — an explicit `[diagnostics]` table entry for one
/// of them is a deliberate, package-level opt back in to promotion, so it
/// wins over the exclusion (per the "explicit table value wins over the
/// exclusion" precedence note).
///
/// Shared by [`compile_source_with_bindings`] (`beamtalk build`) and `beamtalk
/// check` so both surfaces fail on exactly the same diagnostics.
pub(crate) fn diagnostics_are_errors(
    diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
    options: &beamtalk_core::CompilerOptions,
    diagnostics_overrides: &beamtalk_package::manifest::DiagnosticsTable,
) -> bool {
    diagnostics.iter().any(|d| {
        d.severity == beamtalk_core::source_analysis::Severity::Error
            || (options.warnings_as_errors
                && matches!(
                    d.severity,
                    beamtalk_core::source_analysis::Severity::Warning
                        | beamtalk_core::source_analysis::Severity::Hint
                )
                && (!matches!(
                    d.category,
                    Some(
                        beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedClass
                            | beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedFfi
                            | beamtalk_core::source_analysis::DiagnosticCategory::ArityMismatch
                    )
                ) || d
                    .category
                    .is_some_and(|c| diagnostics_overrides.contains_key(&c))))
    })
}

/// A source file with what analysis found in it.
pub(crate) struct AnalysedSource {
    pub(crate) source: String,
    pub(crate) diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
    pub(crate) analysed: beamtalk_core::semantic_analysis::AnalysedModule,
}

/// Prints the `diagnostics` of the file at `source_path`. One that lies in a
/// protocol's file goes to `ctx`'s [`ProvisionSink`].
pub(crate) fn report_findings(
    source_path: &Utf8Path,
    source: &str,
    diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
    options: &beamtalk_core::CompilerOptions,
    ctx: &CompileContext<'_>,
) {
    if diagnostics.is_empty() {
        return;
    }
    debug!(
        diagnostic_count = diagnostics.len(),
        "Found diagnostics during analysis"
    );
    crate::diagnostic::print_diagnostics_text(diagnostics, source_path.as_str(), source, options);
    ctx.provision_sink.report(
        source_path.as_str(),
        diagnostics,
        ctx.hierarchy.package.protocol_sources(),
        options,
    );
}

/// Run lexing, parsing, `@primitive` validation, and the unified
/// semantic-analysis diagnostic pipeline for one source file. Prints nothing:
/// the caller hands the diagnostics to [`report_findings`].
///
/// This is the analysis front-half of [`compile_source_with_bindings`],
/// extracted so `beamtalk check` runs byte-identical checker diagnostics
/// without emitting bytecode. Both go on to code generation with the returned
/// `AnalysedModule`: `build` for the code, `check` ([`check_source`]) only for
/// what it refuses. `cached_ast` reuses Pass 1's pre-parsed source + `Module`
/// when available, exactly as the build path does.
///
/// # Errors
///
/// The file cannot be read.
pub(crate) fn analyse_source(
    source_path: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
    ctx: &CompileContext<'_>,
    cached_ast: Option<crate::commands::build::CachedAst>,
) -> Result<AnalysedSource> {
    // Reuse pre-parsed source + AST from Pass 1 when available,
    // otherwise read and parse from disk (single-file mode, REPL, etc.).
    let (source, module, mut diagnostics) = if let Some(cached) = cached_ast {
        trace!("Using cached AST from Pass 1 for '{}'", source_path);
        // Reuse parse diagnostics from Pass 1 so syntax errors are still reported.
        (cached.source, cached.module, cached.diagnostics)
    } else {
        // Read source file
        let source = std::fs::read_to_string(source_path)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read file '{source_path}'"))?;

        // Lex and parse
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
        let (mut module, mut diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        // One compilation unit per class (BT-4721); a cached Pass 1 AST is already folded.
        diagnostics.extend(beamtalk_core::compilation::fold_same_file_extensions(
            &mut module,
        ));
        // ADR 0152: a `>>` whose target this file does not define is an error.
        diagnostics.extend(beamtalk_core::compilation::reject_cross_file_extensions(
            &module,
        ));
        (source, module, diagnostics)
    };

    // Run @primitive validation (ADR 0007)
    let primitive_diags =
        beamtalk_core::semantic_analysis::primitive_validator::validate_primitives(
            &module, options,
        );
    diagnostics.extend(primitive_diags);

    // Unified post-analysis diagnostic pipeline.
    // Semantic analysis + all post-analysis passes + @expect suppression are now
    // handled by a single function shared between CLI and LSP.
    let diag_ctx = beamtalk_core::compilation::project_diagnostics::ProjectDiagnosticContext {
        options: beamtalk_core::CompilerOptions {
            // The other options are the package's; this one is the file's.
            is_test_source: options.current_package.is_some()
                && beamtalk_project::package::is_test_source(source_path.as_std_path()),
            ..options.clone()
        },
        // The package's classes, protocols and cross-file/package type aliases
        // from Pass 1, shared by every file. Analysis leaves out the classes
        // this file declares itself (`exclude_own_classes`) and the module's
        // own aliases, so no per-file filtered copy is made.
        package: Some(&ctx.hierarchy.package),
        exclude_own_classes: true,
        native_type_registry: ctx.native_type_registry.clone(),
        dep_registry: ctx.dep_registry,
        strict_deps: ctx.strict_deps,
        // ADR 0100 Rule 3: `compute_project_diagnostics`
        // applies this table itself (after `@expect` suppression, before
        // returning) — the single shared pipeline both the CLI and the LSP
        // call, so severity can never drift between the two surfaces.
        diagnostics_overrides: ctx.diagnostics_overrides.clone(),
        // Only the lint pipeline reads the line length (the `long-line`
        // lint); a build reports no lints.
        line_length: beamtalk_core::unparse::LineLength::default(),
        // This compile pipeline never reaches a `stubs/`
        // file — `find_source_files`/`collect_lint_files` exclude
        // `stubs/` from the walk that feeds it, and `declare native:`
        // stub declarations are parsed separately by
        // `load_project_stub_registry`, never through here.
        is_stub_file: false,
        // File basename (without extension), so the shared
        // pipeline can validate it agrees with the class declared here —
        // see `ProjectDiagnosticContext::source_file_stem`'s doc.
        source_file_stem: source_path
            .file_stem()
            .map(std::string::ToString::to_string),
    };
    // Capture the `AnalysisResult` this pipeline's `analyse_full`
    // call already produced, so it can be handed to codegen below instead of
    // codegen re-deriving the class hierarchy, semantic facts, and inferred
    // method return types from scratch (a second full type-checking pass).
    let (new_diagnostics, analysis_result) =
        beamtalk_core::compilation::project_diagnostics::compute_project_diagnostics_with_analysis(
            &module,
            &source,
            diagnostics,
            &diag_ctx,
        );
    diagnostics = new_diagnostics;
    // ADR 0127 §3: an `@expect` written in a protocol's provided method
    // suppresses that provision's diagnostic here, on the using file's copy,
    // before it is cached, counted or published in the protocol's file.
    beamtalk_core::compilation::diagnostics_policy::apply_protocol_expect_directives(
        ctx.hierarchy.package.protocol_defs(),
        &mut diagnostics,
    );

    trace!("Parsed successfully: {}", source_path);

    Ok(AnalysedSource {
        source,
        diagnostics,
        analysed: analysis_result,
    })
}

/// Compiles a Beamtalk source file to Core Erlang with primitive bindings.
///
/// ADR 0007 Phase 3: Same as [`compile_source`] but accepts a
/// [`PrimitiveBindingTable`] for pragma-driven dispatch.
///
/// # Errors
///
/// Returns an error if reading, parsing, or code generation fails,
/// or if any diagnostic has error severity.
#[allow(clippy::too_many_lines)]
#[instrument(skip_all, fields(path = %source_path, module = module_name))]
pub(crate) fn compile_source_with_bindings(
    source_path: &Utf8Path,
    module_name: &str,
    core_output: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
    bindings: &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable,
    ctx: &CompileContext<'_>,
    cached_ast: Option<crate::commands::build::CachedAst>,
) -> Result<Vec<beamtalk_core::source_analysis::Diagnostic>> {
    trace!("Compiling module '{}' with bindings", module_name);

    // Analysis (lex/parse, `@primitive` validation, semantic analysis +
    // post-analysis passes, `@expect` suppression, diagnostic printing) is
    // shared with `beamtalk check` — see [`analyse_source`].
    let AnalysedSource {
        source,
        diagnostics,
        analysed: mut analysis_result,
    } = analyse_source(source_path, options, ctx, cached_ast)?;
    report_findings(source_path, &source, &diagnostics, options, ctx);

    // Fail on the same diagnostics `beamtalk check` fails on — see
    // [`diagnostics_are_errors`]. Diagnostics were already printed.
    if diagnostics_are_errors(&diagnostics, options, &ctx.diagnostics_overrides) {
        error!("Compilation failed for '{}'", source_path);
        miette::bail!("Failed to compile '{source_path}'");
    }

    // Save diagnostics for the caller to build a summary.
    let mut returned_diags = diagnostics;

    // Generate Core Erlang (with source text for CompiledMethod introspection, and bindings)
    // Embed a package-relative path (BT-4940), never the build machine's
    // absolute one: the runtime resolves it against the project root when it
    // needs the file on disk. Line annotations and the 'file' attribute use
    // the same string, so BEAM stacktraces stay usable (even for stdlib). The
    // `beamtalk_source` attribute is suppressed for stdlib mode in codegen
    // (source_path_attr checks stdlib_mode).
    let embed_source_path =
        beamtalk_project::package::embedded_source_path(source_path.as_std_path());
    let embed_source_path = Some(embed_source_path.as_str());
    // Codegen takes the whole shared package context, *unfiltered*: unlike
    // analysis (`exclude_own_classes`), codegen also needs the entries sharing
    // a name with this file's own classes, because a dependency exporting the
    // same name is a runtime collision that keeps sealed-Value sends to it
    // dynamic (BT-4151). Folding them into the hierarchy is still a no-op:
    // codegen only fills vacant names, and this file's classes already occupy
    // theirs. The aliases are likewise unfiltered: they include the current
    // file's own, and codegen's merge
    // (`AliasRegistry::from_module_declarations_with_pre_loaded`) lets the
    // module's own declaration win, as semantic analysis does. Codegen
    // therefore takes `ctx.hierarchy` as it is.
    // Lower the analysed (prepared) tree at the driver boundary: inferred
    // return types, supervisor_kind, class_kind. Nothing mutates it between
    // `compute_project_diagnostics_with_analysis` above and here.
    beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysis_result);
    let verifier_diagnostics = write_core_erlang_with_bindings(
        // Hand off the `AnalysedModule` this function's own
        // `compute_project_diagnostics_with_analysis` call above already
        // computed (see below).
        CoreErlangInput::Analysed(Box::new(analysis_result)),
        module_name,
        core_output,
        options,
        bindings,
        &ctx.hierarchy,
        Some((&source, embed_source_path)),
        beamtalk_project::package::find_package_root(source_path.as_std_path()),
        ctx.native_type_registry.clone(),
    )
    .wrap_err_with(|| format!("Failed to generate Core Erlang for '{source_path}'"))?;

    // The standard library is never changed in a workspace.
    if !options.stdlib_mode {
        super::source_chunk::write_source(core_output, &source)?;
    }

    // ADR 0111 amendment (BT-3724): `internal:` verifier findings are
    // warnings raised after the error gate above, so they never fail a build
    // (not even under `--warnings-as-errors`); they are printed and returned
    // for the caller's summary like any other diagnostic.
    if !verifier_diagnostics.is_empty() {
        crate::diagnostic::print_diagnostics_text(
            &verifier_diagnostics,
            source_path.as_str(),
            &source,
            options,
        );
        returned_diags.extend(verifier_diagnostics);
    }

    trace!("Generated Core Erlang: {}", core_output);
    Ok(returned_diags)
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;
    use std::fs;
    use tempfile::TempDir;

    /// BT-3724 (ADR 0111 amendment): an injected `ThreadedIr` verifier
    /// violation reaches the CLI build path as an `internal:` warning, and the
    /// build still succeeds and writes its output.
    #[test]
    fn injected_verifier_violation_is_a_warning_and_build_succeeds() {
        use beamtalk_core::source_analysis::{DiagnosticCategory, Severity};

        let temp = TempDir::new().unwrap();
        let output_path = Utf8PathBuf::from_path_buf(temp.path().join("probe.core")).unwrap();
        let tokens =
            beamtalk_core::source_analysis::lex_with_eof("Object subclass: Probe\n  go => 1\n");
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);

        let options = beamtalk_codegen::core_erlang::CodegenOptions::new("probe");
        let clean = write_core_erlang_with_options(
            CoreErlangInput::Written(&module),
            options.clone(),
            &output_path,
        )
        .unwrap();
        assert!(
            clean.is_empty(),
            "valid program emits no new diagnostics: {clean:?}"
        );

        let diags = write_core_erlang_with_options(
            CoreErlangInput::Written(&module),
            options.with_injected_verifier_violation(),
            &output_path,
        )
        .expect("a verifier finding must not fail the build");
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(diags[0].severity, Severity::Warning);
        assert_eq!(
            diags[0].category,
            Some(DiagnosticCategory::InternalVerifier)
        );
        assert!(diags[0].message.starts_with("internal: "));
        assert!(output_path.exists());
    }

    #[test]
    #[serial_test::parallel(cwd)]
    fn test_compile_source_valid() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let source_file = temp_path.join("test.bt");
        let core_file = temp_path.join("test.core");
        fs::write(&source_file, "test := [1 + 2].").unwrap();

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source(&source_file, "test", &core_file, &options);

        assert!(result.is_ok());
        assert!(core_file.exists());
        let content = fs::read_to_string(core_file).unwrap();
        assert!(content.contains("module 'test'"));
    }

    /// ADR 0167 §4: the check of constructors is in a
    /// development build only. An optimised build (`beamtalk release`, an
    /// escript, `--optimize`) and the stdlib, which every release ships, must
    /// not name it.
    #[test]
    fn test_only_a_development_build_checks_constructors() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("tag.bt");
        fs::write(
            &source_file,
            "Object subclass: Tag\n\n  class new -> Tag => (Erlang erlang) make_ref\n",
        )
        .unwrap();

        let checks = |options: beamtalk_core::CompilerOptions| {
            let core_file = temp_path.join("tag.core");
            compile_source(&source_file, "bt@tag", &core_file, &options).unwrap();
            fs::read_to_string(core_file)
                .unwrap()
                .contains("beamtalk_constructor_check")
        };
        let default = beamtalk_core::CompilerOptions::default;
        assert!(checks(default()));
        assert!(!checks(beamtalk_core::CompilerOptions {
            optimize_beam: true,
            ..default()
        }));
        assert!(!checks(beamtalk_core::CompilerOptions {
            stdlib_mode: true,
            ..default()
        }));
    }

    #[test]
    fn test_compile_source_syntax_error() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let source_file = temp_path.join("bad.bt");
        let core_file = temp_path.join("bad.core");
        fs::write(&source_file, "test := [1 + ].").unwrap();

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source(&source_file, "bad", &core_file, &options);

        let msg = format!("{:#}", result.unwrap_err());
        assert!(
            msg.starts_with("Failed to compile '") && msg.ends_with("bad.bt'"),
            "unexpected error: {msg}"
        );
    }

    #[test]
    fn test_compile_source_missing_file() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let source_file = temp_path.join("nonexistent.bt");
        let core_file = temp_path.join("nonexistent.core");

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source(&source_file, "nonexistent", &core_file, &options);

        let msg = format!("{:#}", result.unwrap_err());
        assert!(
            msg.starts_with("Failed to read file '")
                && msg.contains("nonexistent.bt': ")
                && msg.ends_with("(os error 2)"),
            "unexpected error: {msg}"
        );
    }

    #[test]
    fn test_compile_source_sealed_class_violation() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let source = "Integer subclass: MyInt\n  doubled => self * 2\n";
        let source_file = temp_path.join("sealed.bt");
        let core_file = temp_path.join("sealed.core");
        fs::write(&source_file, source).unwrap();

        // Verify parse and primitive validation produce no errors —
        // so compile_source failure must come from semantic analysis.
        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module, parse_diags) = beamtalk_core::source_analysis::parse(tokens);
        assert!(
            !parse_diags
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error),
            "Source should parse without errors"
        );
        let options = beamtalk_core::CompilerOptions::default();
        let prim_diags = beamtalk_core::semantic_analysis::primitive_validator::validate_primitives(
            &module, &options,
        );
        assert!(
            !prim_diags
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error),
            "Primitive validation should produce no errors"
        );

        let result = compile_source(&source_file, "sealed", &core_file, &options);
        assert!(
            result.is_err(),
            "Sealed class violation should fail compilation via semantic analysis"
        );
    }

    #[test]
    fn test_compile_source_sealed_method_override() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let source = "Object subclass: Parent\n  sealed frozen => 42\n\nParent subclass: Child\n  frozen => 99\n";
        let source_file = temp_path.join("sealed_method.bt");
        let core_file = temp_path.join("sealed_method.core");
        fs::write(&source_file, source).unwrap();

        // Verify parse and primitive validation produce no errors —
        // so compile_source failure must come from semantic analysis.
        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module, parse_diags) = beamtalk_core::source_analysis::parse(tokens);
        assert!(
            !parse_diags
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error),
            "Source should parse without errors"
        );
        let options = beamtalk_core::CompilerOptions::default();
        let prim_diags = beamtalk_core::semantic_analysis::primitive_validator::validate_primitives(
            &module, &options,
        );
        assert!(
            !prim_diags
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error),
            "Primitive validation should produce no errors"
        );

        let result = compile_source(&source_file, "sealed_method", &core_file, &options);
        assert!(
            result.is_err(),
            "Sealed method override should fail compilation via semantic analysis"
        );
    }

    /// Source that triggers an actor-new Error (using `new` on an Actor subclass).
    /// Promoted from warning to error.
    const ACTOR_NEW_SOURCE: &str =
        "Actor subclass: TestActorWarnings\n  doNothing => nil\n\nTestActorWarnings new";

    #[test]
    fn test_actor_new_is_compile_error() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("actor_new.bt");
        let core_file = temp_path.join("actor_new.core");
        fs::write(&source_file, ACTOR_NEW_SOURCE).unwrap();

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source(&source_file, "actor_new", &core_file, &options);

        // Actor new is now an error, not a warning — always fails
        assert!(
            result.is_err(),
            "Should fail to compile: actor new is a compile-time error: {result:?}"
        );
    }

    #[test]
    fn test_warnings_as_errors_overrides_suppress_warnings() {
        // suppress_warnings: true alone would suppress and allow compilation;
        // combined with warnings_as_errors: true, the failure must still happen.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("actor_new.bt");
        let core_file = temp_path.join("actor_new.core");
        fs::write(&source_file, ACTOR_NEW_SOURCE).unwrap();

        let options = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            suppress_warnings: true,
            ..Default::default()
        };
        let result = compile_source(&source_file, "actor_new", &core_file, &options);

        assert!(
            result.is_err(),
            "warnings_as_errors must override suppress_warnings: compilation should fail"
        );
    }

    // ---- ADR 0100 Rule 3 `[diagnostics]` table tests ----

    /// Source with a DNU hint on a known, closed receiver (`String` has no
    /// `frobnicate`) — mirrors the fixture `lint.rs` uses for the same hint.
    const DNU_HINT_SOURCE: &str = "\"hello\" frobnicate";

    /// Source with a top-level reference to a class that doesn't exist —
    /// triggers `DiagnosticCategory::UnresolvedClass` at `Warning` severity
    /// (see `structural_validators::tests::test_unresolved_class_warns_on_unknown`).
    const UNRESOLVED_CLASS_SOURCE: &str = "NonExistentClassBt2793";

    fn diagnostics_table_ctx(
        table: beamtalk_package::manifest::DiagnosticsTable,
    ) -> CompileContext<'static> {
        CompileContext {
            diagnostics_overrides: table,
            ..CompileContext::default()
        }
    }

    /// Like [`diagnostics_table_ctx`], but with a non-empty
    /// `pre_loaded_classes` — with the default `KnowledgeScope::ModuleOnly`,
    /// `check_unresolved_classes` only runs when other classes are in view
    /// (`report_unknown_names` in `analyse_full`), as in a real multi-file
    /// package build. A single standalone file otherwise can't tell an unresolved
    /// class name apart from one defined in a sibling file it hasn't seen.
    fn diagnostics_table_ctx_with_cross_file_classes(
        table: beamtalk_package::manifest::DiagnosticsTable,
    ) -> CompileContext<'static> {
        use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;

        let sibling = ClassInfo {
            ..ClassInfo::test("SiblingBt2793", Some("Object"))
        };

        CompileContext {
            hierarchy: ClassHierarchyContext {
                package: beamtalk_core::semantic_analysis::PackageContext::new()
                    .with_classes(vec![sibling])
                    .into_shared(),
                ..ClassHierarchyContext::default()
            },
            diagnostics_overrides: table,
            ..CompileContext::default()
        }
    }

    #[test]
    fn test_diagnostics_table_absent_dnu_hint_does_not_fail_build() {
        // Baseline: with no [diagnostics] table, a bare Dnu Hint never fails
        // the build on its own (Rule 1 default).
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("dnu.bt");
        let core_file = temp_path.join("dnu.core");
        fs::write(&source_file, DNU_HINT_SOURCE).unwrap();

        let options = beamtalk_core::CompilerOptions::default();
        let diags = compile_source_with_bindings(
            &source_file,
            "dnu",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(beamtalk_package::manifest::DiagnosticsTable::new()),
            None,
        )
        .expect("Dnu hint alone must not fail the build");

        assert!(
            diags.iter().any(
                |d| d.category == Some(beamtalk_core::source_analysis::DiagnosticCategory::Dnu)
            ),
            "fixture should still produce a Dnu diagnostic: {diags:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_off_drops_dnu_diagnostic() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("dnu.bt");
        let core_file = temp_path.join("dnu.core");
        fs::write(&source_file, DNU_HINT_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::Dnu,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Off,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let diags = compile_source_with_bindings(
            &source_file,
            "dnu",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(table),
            None,
        )
        .expect("off-category diagnostics must not fail the build");

        assert!(
            !diags.iter().any(
                |d| d.category == Some(beamtalk_core::source_analysis::DiagnosticCategory::Dnu)
            ),
            "dnu = \"off\" must drop the Dnu diagnostic entirely: {diags:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_expect_directive_wins_over_error_override() {
        // ADR 0100 Rule 3 precedence step 1: a site-level `@expect dnu`
        // always wins, regardless of the `[diagnostics]` table. `@expect`
        // suppression runs inside `compute_project_diagnostics`, *before*
        // `apply_diagnostics_table` — so even `dnu = "error"` never sees a
        // diagnostic that `@expect dnu` already removed.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("dnu.bt");
        let core_file = temp_path.join("dnu.core");
        fs::write(&source_file, "@expect dnu\n\"hello\" frobnicate").unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::Dnu,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Error,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source_with_bindings(
            &source_file,
            "dnu",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(table),
            None,
        );

        assert!(
            result.is_ok(),
            "@expect dnu must suppress the diagnostic before dnu = \"error\" ever sees it: \
             {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_error_fails_build_without_warnings_as_errors() {
        // dnu = "error" sets the category's *base* severity to Error — this
        // must fail the build unconditionally, independent of
        // --warnings-as-errors (ADR 0100 Rule 3 precedence: the table sets
        // base severity; --warnings-as-errors is a separate, later promotion
        // pass over whatever the table leaves as Warning/Hint).
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("dnu.bt");
        let core_file = temp_path.join("dnu.core");
        fs::write(&source_file, DNU_HINT_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::Dnu,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Error,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source_with_bindings(
            &source_file,
            "dnu",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(table),
            None,
        );

        assert!(
            result.is_err(),
            "dnu = \"error\" must fail the build even without --warnings-as-errors: {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_severity_floor_protects_hard_errors() {
        // `ActorNew` (`Actor
        // subclass new` must always fail the build) is emitted at
        // Severity::Error unconditionally, not via the Rule 1 completeness
        // ladder. A table entry like `actor-new = "warn"` must NOT silently
        // downgrade it — the severity floor keeps hard structural errors
        // out of reach of Rule 3's escalation-only table.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("actor_new.bt");
        let core_file = temp_path.join("actor_new.core");
        fs::write(&source_file, ACTOR_NEW_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::ActorNew,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Warn,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source_with_bindings(
            &source_file,
            "actor_new",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(table),
            None,
        );

        assert!(
            result.is_err(),
            "actor-new = \"warn\" must not downgrade the hard ActorNew error: {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_severity_floor_ignores_off_on_hard_error() {
        // Same severity-floor guarantee for "off": must not silently drop a
        // hard-error diagnostic either.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("actor_new.bt");
        let core_file = temp_path.join("actor_new.core");
        fs::write(&source_file, ACTOR_NEW_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::ActorNew,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Off,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source_with_bindings(
            &source_file,
            "actor_new",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx(table),
            None,
        );

        assert!(
            result.is_err(),
            "actor-new = \"off\" must not drop the hard ActorNew error: {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_absent_unresolved_class_excluded_from_warnings_as_errors() {
        // Baseline (today's default): UnresolvedClass is excluded from
        // --warnings-as-errors promotion, so this must still succeed.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("unresolved.bt");
        let core_file = temp_path.join("unresolved.core");
        fs::write(&source_file, UNRESOLVED_CLASS_SOURCE).unwrap();

        let options = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            ..Default::default()
        };
        let result = compile_source_with_bindings(
            &source_file,
            "unresolved",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx_with_cross_file_classes(
                beamtalk_package::manifest::DiagnosticsTable::new(),
            ),
            None,
        );

        assert!(
            result.is_ok(),
            "UnresolvedClass must stay excluded from --warnings-as-errors with no \
             [diagnostics] override: {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_explicit_entry_lifts_gradual_migration_exclusion() {
        // An explicit [diagnostics] entry for a gradual-migration category
        // (UnresolvedClass) is a deliberate opt back in to promotion — it
        // must win over the default --warnings-as-errors exclusion (ADR 0100
        // Rule 3: "explicit table value wins over the exclusion").
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("unresolved.bt");
        let core_file = temp_path.join("unresolved.core");
        fs::write(&source_file, UNRESOLVED_CLASS_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedClass,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Warn,
        );

        let options = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            ..Default::default()
        };
        let result = compile_source_with_bindings(
            &source_file,
            "unresolved",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx_with_cross_file_classes(table),
            None,
        );

        assert!(
            result.is_err(),
            "explicit unresolved-class = \"warn\" + --warnings-as-errors must fail: {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_hint_override_also_lifts_gradual_migration_exclusion() {
        // The exclusion-lift keys off
        // table *presence* for the category, not the chosen severity value —
        // per ADR 0100 Rule 3's literal precedence note ("the explicit table
        // value wins over the exclusion"), so `unresolved-class = "hint"`
        // (not just `"warn"`) also opts the category back into
        // --warnings-as-errors promotion. This is intentional (see the
        // `[diagnostics]` section of docs/beamtalk-packages.md) — pinned here
        // so the behaviour doesn't drift silently.
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("unresolved.bt");
        let core_file = temp_path.join("unresolved.core");
        fs::write(&source_file, UNRESOLVED_CLASS_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedClass,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Hint,
        );

        let options = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            ..Default::default()
        };
        let result = compile_source_with_bindings(
            &source_file,
            "unresolved",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx_with_cross_file_classes(table),
            None,
        );

        assert!(
            result.is_err(),
            "unresolved-class = \"hint\" + --warnings-as-errors must also fail \
             (any explicit entry lifts the exclusion, not just \"warn\"): {result:?}"
        );
    }

    #[test]
    fn test_diagnostics_table_lint_override_stays_inert_under_warnings_as_errors() {
        // Contrast with the "hint" case above: `"lint"` rewrites the
        // diagnostic to `Severity::Lint`, which `--warnings-as-errors` never
        // promotes (it only promotes `Warning`/`Hint`) — so even though the
        // exclusion is lifted, the build still succeeds. Lint diagnostics are
        // also suppressed from normal build output entirely (shown only by
        // `beamtalk lint`).
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("unresolved.bt");
        let core_file = temp_path.join("unresolved.core");
        fs::write(&source_file, UNRESOLVED_CLASS_SOURCE).unwrap();

        let mut table = beamtalk_package::manifest::DiagnosticsTable::new();
        table.insert(
            beamtalk_core::source_analysis::DiagnosticCategory::UnresolvedClass,
            beamtalk_package::manifest::DiagnosticSeverityOverride::Lint,
        );

        let options = beamtalk_core::CompilerOptions {
            warnings_as_errors: true,
            ..Default::default()
        };
        let result = compile_source_with_bindings(
            &source_file,
            "unresolved",
            &core_file,
            &options,
            &beamtalk_codegen::core_erlang::primitive_bindings::PrimitiveBindingTable::new(),
            &diagnostics_table_ctx_with_cross_file_classes(table),
            None,
        );

        assert!(
            result.is_ok(),
            "unresolved-class = \"lint\" must stay inert under --warnings-as-errors \
             (Lint severity is never promoted): {result:?}"
        );
    }

    /// Keyword/class-kind mismatches are now hard compile errors
    /// (promoted from deprecation warnings in Phase 4 of ADR 0067).
    #[test]
    fn test_keyword_class_kind_mismatch_is_compile_error() {
        let temp = TempDir::new().unwrap();
        let temp_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let source_file = temp_path.join("mismatch.bt");
        let core_file = temp_path.join("mismatch.core");
        // Object subclass with state: is now a hard compile error
        fs::write(
            &source_file,
            "Object subclass: BadObj\n  state: x = 0\n  value => self.x",
        )
        .unwrap();

        let options = beamtalk_core::CompilerOptions::default();
        let result = compile_source(&source_file, "bt@mismatch", &core_file, &options);

        assert!(
            result.is_err(),
            "Object subclass with state: should be a compile error: {result:?}"
        );
    }
}
