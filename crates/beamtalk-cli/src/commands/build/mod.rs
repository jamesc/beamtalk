// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Build beamtalk projects.
//!
//! This module is the `build` command's entry point ([`build`]) and pass
//! orchestration ([`execute_build_passes`]). The individual build stages live
//! in sibling modules, split by concern:
//!
//! - [`changes`] — per-file change detection and stale-artifact cleanup
//! - [`environment`] — build-environment setup and dependency resolution
//! - [`class_index`] — Pass 1 class/protocol/alias index construction
//! - [`stubs`] — ADR 0075 native FFI type-spec and stub-registry resolution
//! - [`native`] — ADR 0072 native Erlang compilation (rebar3 + erlc)
//! - [`outputs`] — OTP application packaging (`.app` file, corpus files)
//! - [`sources`] — source-file discovery and per-file Core Erlang/BEAM compilation
//!
//! Items consumed outside this module (by `build_stdlib.rs`, `test.rs`,
//! `lint.rs`, `deps/path.rs`, `fmt.rs`, `type_coverage.rs`, and
//! `beam_compiler.rs`) are re-exported below so `crate::commands::build::X`
//! paths keep working unchanged.

use beamtalk_cli::env::Env;
use beamtalk_process::{errln, outln};
use std::collections::{HashMap, HashSet};
use std::fs;

use beamtalk_package::ffi_type_registry::ResolvedTypeRegistry;
use beamtalk_project::dependency_inputs;
use camino::{Utf8Path, Utf8PathBuf};
use miette::Result;
use tracing::{debug, error, info, instrument, trace};

use crate::beam_compiler::{ClassHierarchyContext, CompileContext};
use crate::commands::deps::toolchain::explain_manifest_error;
use compile_loop::{
    CompileSession, SourceUnit, UnitCompiled, UnitPlan, UnitSink, compile_package_sources,
};

mod changes;
mod class_index;
pub(crate) mod compile_loop;
mod dependencies;
mod environment;
pub(crate) mod native;
mod outputs;
mod package_inputs;
mod sources;
mod stubs;
mod surface_key;

// Re-exports so `crate::commands::build::X` paths used by `build_stdlib.rs`,
// `test.rs`, `lint.rs`, `fmt.rs`, `type_coverage.rs`, `beam_compiler.rs`, and
// `deps/path.rs` keep working unchanged.
pub(crate) use changes::{
    BuildGraphEdges, ChangeDetectionResult, clean_stale_artifacts, clean_stale_bt_artifacts,
    detect_changes,
};
pub(crate) use class_index::{
    CachedAst, FileIndex, Pass1Index, SurfaceInputs, analysis_surface, build_class_index,
    build_class_module_index, collect_all_alias_infos, collect_all_class_infos,
    collect_sibling_src_alias_infos, flatten_package_class_infos, reject_dependency_class_clashes,
    reject_test_class_clashes, scan_source_file,
};
pub(crate) use dependencies::build_dependencies;
pub(crate) use environment::{
    BuildEnvironment, DependencyContext, lock_check_build, package_identity, project_root_of,
    resolve_and_validate_dependencies, setup_build_environment, setup_check_environment,
    setup_maybe_empty_build_environment,
};
pub(crate) use native::{
    NativeSources, Rebar3Result, collect_rebar3_ebin_paths, compile_native_sources,
    compile_own_native_for_check,
};
pub(crate) use outputs::{
    CLASS_CORPUS_FILE, EXAMPLE_CORPUS_FILE, PackageBuildOutputs, build_alias_metadata,
    build_class_metadata, generate_package_corpus, generate_package_outputs,
};
pub(crate) use package_inputs::{
    MergedPackageInputs, NativeScope, PackageCompileInputs, PackageSurface, resolve_native_registry,
};
#[cfg(test)]
pub(crate) use sources::compile_file;
#[cfg(test)]
pub(crate) use sources::compile_file_with_surface;
pub use sources::{collect_formattable_files_from_dir, collect_source_files_from_dir};
pub(crate) use sources::{
    compile_to_beam, compute_file_module_pairs, compute_relative_module, find_source_files,
    package_module_name,
};
pub(crate) use stubs::{
    dependency_stub_dirs, extract_type_specs, render_stub_reports, resolve_package_type_registry,
    warn_missing_types,
};

// Re-exported only for `build::tests` (which relies on `super::*` to see
// every build-stage helper as if this were still one flat file). None of
// these has a production caller outside
// its own defining submodule, so re-exporting them unconditionally would be
// an unused-import warning under `-D warnings` in a non-test build.
// `beamtalk test` pre-loads package and dependency protocols (BT-4446).
#[cfg(test)]
pub(crate) use class_index::{
    collect_all_protocol_infos, collect_project_alias_infos, collect_project_protocol_infos,
};
#[cfg(test)]
pub(crate) use native::{
    NativeLockState, aggregate_native_dependencies, check_native_module_collisions,
    compile_native_erlang_with_deps, generate_class_header, generate_rebar_config,
    native_lock_state, prepare_rebar_lock, rebar3_path, validate_native_class_references,
};

/// Results from the two compilation passes (class index + source compilation).
/// Produced by [`execute_build_passes`].
struct BuildPassesResult {
    /// All module names (both compiled and unchanged), needed for .app generation.
    module_names: Vec<String>,
    /// File-to-module mapping for all source files.
    file_module_pairs: Vec<(Utf8PathBuf, String, Utf8PathBuf)>,
    /// Class hierarchy context used for post-processing (app file generation, etc.).
    hierarchy: ClassHierarchyContext,
    /// The project's own classes (no dependency's), for the `.app` class
    /// list and `class_corpus.json` (BT-4387).
    own_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    /// Native compilation result, if native Erlang sources were compiled.
    native_result: Option<Rebar3Result>,
    /// Diagnostic summary aggregated from all compiled files.
    diagnostic_summary: beamtalk_core::source_analysis::DiagnosticSummary,
}

/// Build beamtalk source files.
///
/// This command compiles .bt files to .beam bytecode via Core Erlang.
///
/// When `force` is false, per-file change detection compares each `.bt`
/// source's content hash against the hash recorded for its `.beam` output
/// and only recompiles changed files.
#[instrument(skip_all, fields(path = %path))]
pub fn build(
    env: &Env,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
    force: bool,
) -> Result<()> {
    build_in(env, path, options, force, setup_build_environment)
}

/// [`build`] of the package at `path` for `beamtalk test`, which also runs a
/// package that has only tests.
pub(crate) fn build_for_tests(
    env: &Env,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    build_in(
        env,
        path,
        options,
        false,
        setup_maybe_empty_build_environment,
    )
}

/// Refuse to build in a folder whose name, or that of a folder above it, is not
/// valid UTF-8 (BT-6867): the build records absolute paths as JSON. A path that
/// can't be resolved is reported where it is read.
fn refuse_folder_not_utf8(path: &str) -> Result<()> {
    match beamtalk_core::paths::canonicalize_utf8(path) {
        Err(e) if e.kind() == std::io::ErrorKind::InvalidData => Err(miette::miette!("{e}")),
        _ => Ok(()),
    }
}

fn build_in(
    env: &Env,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
    force: bool,
    setup: fn(&str) -> Result<BuildEnvironment>,
) -> Result<()> {
    info!("Starting build");

    refuse_folder_not_utf8(path)?;
    crate::commands::build_stamp::require_usable_toolchain()?;
    warn_if_otp_out_of_window();

    // Serialise package builds of one project across processes (BT-5075): the
    // build, dependency resolution and `beamtalk.lock` all write `_build/` and
    // the lock. Taken *before* the manifest and source list are read (BT-5133),
    // so a build that waited on `deps add` sees the manifest it left behind.
    // Held to the end of `build`; released on every exit path.
    let _project_lock = environment::lock_package_build(env, path)?;

    let build_env =
        setup(path).map_err(|e| explain_manifest_error(env, &project_root_of(path), e))?;
    crate::diagnostic::collect_fact("output_dir", build_env.build_dir.as_str().into());

    let options = prepare_options(&build_env, path, options);
    let options = &options;

    let dep_inputs = dependency_inputs::scan(&build_env.project_root);
    let dep_ctx = resolve_and_validate_dependencies(env, &build_env, options)?;
    let passes = execute_build_passes(env, &build_env, options, &dep_ctx, &dep_inputs, force)?;

    // Print diagnostic summary at end of successful build.
    // Suppressed when --no-warnings is set (suppress_warnings), matching
    // the behaviour of individual warning suppression during compilation.
    if !options.suppress_warnings && !passes.diagnostic_summary.is_empty() {
        errln!();
        errln!("{}", passes.diagnostic_summary);
        // Counted, but not printed above: `lint` reports them.
        if passes.diagnostic_summary.totals_by_severity().lint > 0 {
            errln!("  `beamtalk lint` shows the lints.");
        }
    }

    post_process_package_artifacts(&build_env, &dep_ctx, &passes)?;
    write_provenance_stamp(&build_env, options);

    Ok(())
}

/// [`build`] with `--format json`: the human rendering still goes to stderr
/// and the exit code is unchanged, and stdout gets exactly one JSON document
/// (see `docs/cli-json-output.md`), also when the build fails.
pub fn build_json(
    env: &Env,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
    force: bool,
) -> Result<()> {
    crate::diagnostic::collect_begin();
    let result = build(env, path, options, force);
    let (diagnostics, facts) = crate::diagnostic::collect_finish();
    let report = build_report_json(
        &diagnostics,
        &facts,
        result.as_ref().err().map(ToString::to_string).as_deref(),
    );
    outln!("{report}");
    result
}

/// How many of the JSON `diagnostics` have `severity` (shared by the `build`
/// and `check` reports).
pub(crate) fn count_severity(diagnostics: &[serde_json::Value], severity: &str) -> usize {
    diagnostics
        .iter()
        .filter(|d| d["severity"] == severity)
        .count()
}

/// The `beamtalk build --format json` document: `success`, the `diagnostics`
/// array, an `error` string (`null` unless the build failed) and a `summary`
/// of counts. Counts a build never reached are `0`; `output_dir` is `null`
/// when the build stopped before locating it.
pub(crate) fn build_report_json(
    diagnostics: &[serde_json::Value],
    facts: &serde_json::Map<String, serde_json::Value>,
    error: Option<&str>,
) -> serde_json::Value {
    let count = |severity: &str| count_severity(diagnostics, severity);
    let fact_count = |key: &str| {
        facts
            .get(key)
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0)
    };
    serde_json::json!({
        "success": error.is_none(),
        "error": error,
        "diagnostics": diagnostics,
        "summary": {
            "files_compiled": fact_count("files_compiled"),
            "files_unchanged": fact_count("files_unchanged"),
            "errors": count("error"),
            "warnings": count("warning"),
            "hints": count("hint"),
            "output_dir": facts.get("output_dir").cloned().unwrap_or(serde_json::Value::Null),
        },
    })
}

/// Shape `options` for a build or check of `path`: the cross-file knowledge
/// flags and the package identity, which depend on the manifest and on whether
/// `path` is a package directory. Shared by `build` and `check`, which must
/// analyse identically.
pub(crate) fn prepare_options(
    build_env: &BuildEnvironment,
    path: &str,
    options: &beamtalk_core::CompilerOptions,
) -> beamtalk_core::CompilerOptions {
    // A package directory build walks every project source file
    // (Pass 1) before any per-file analysis runs (Pass 2), so the injected
    // cross-file knowledge is project-complete. Declare that to the
    // receiver-knowledge classifier (ADR 0100 Rule 2 sequencing guard).
    // A single-file build (`beamtalk build foo.bt`) sees only that file, and
    // a manifest-less directory build skips Pass 1 entirely — both keep the
    // conservative `ModuleOnly` default.
    let mut options = options.clone();
    // The scope comes from the rule `lint`/`test` share.
    let scope = beamtalk_package::manifest::PackageCheckerScope::for_manifest(
        build_env.full_manifest.as_ref(),
    );
    // ADR 0070 Phase 2: a `pkg@Class` qualifier must name a declared
    // dependency, the package itself or the stdlib. `None` (no manifest)
    // skips the check.
    options.known_packages.clone_from(&scope.known_packages);
    if Utf8Path::new(path).is_dir() {
        options.knowledge_scope = scope.knowledge_scope;
    }
    // Set the current package so E0401/E0402 visibility checks
    // (`check_class_visibility`/`check_alias_leaked_visibility`) actually run
    // — they're gated on `current_package: Some(_)` and silently emit zero
    // diagnostics otherwise. `None` for single-file/manifest-less builds,
    // which have no package boundary to enforce.
    options.current_package =
        package_identity(build_env.pkg_manifest(), options.stdlib_mode).map(str::to_owned);
    options
}

/// Everything Pass 2 (per-file analysis) needs beyond Pass 1's class index,
/// shared by `build` and `check`.
pub(crate) struct Pass2Inputs {
    /// `options` plus the project-known Erlang modules for `unresolved_ffi`.
    pub(crate) options: beamtalk_core::CompilerOptions,
    /// `stubs/` diagnostics (skipped signatures, version drift, errors).
    pub(crate) stub_diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
    /// The ADR 0075 FFI type registry.
    pub(crate) native_type_registry:
        Option<std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>>,
    /// Hash of the stub inputs, for the incremental build graph (unused by
    /// `check`, which is always cold).
    pub(crate) stub_inputs_hash: String,
}

/// Resolve the Pass 2 inputs: the project-known Erlang modules (BT-4022) and
/// the ADR 0075 type registry with its stub diagnostics. Call it after native
/// compilation so freshly compiled native modules and dependency ebins are
/// visible; `check` compiles the native sources first too (BT-5342).
///
/// # Errors
///
/// The runtime is of another build than this program.
pub(crate) fn pass2_inputs(
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    options: &beamtalk_core::CompilerOptions,
) -> Result<Pass2Inputs> {
    let scope = NativeScope::Build {
        has_manifest: build_env.pkg_manifest().is_some(),
        stdlib_mode: options.stdlib_mode,
    };
    let mut known_erlang_modules =
        beamtalk_core::ffi_type_specs::collect_installed_erlang_modules();
    known_erlang_modules.extend_modules(package_inputs::project_known_modules(
        &build_env.project_root,
        scope,
    ));
    let options = beamtalk_core::CompilerOptions {
        known_erlang_modules,
        ..options.clone()
    };

    // ADR 0075: auto-extracted type specs from OTP and dependency .beam files
    // (cached in `_build/type_cache/`: incremental builds read zero .beam
    // files when the cache is fresh), resolved through the full stub chain.
    let resolved_registry =
        resolve_native_registry(&build_env.project_root, scope, &dep_ctx.resolved_deps)?;
    let stub_diagnostics: Vec<_> = resolved_registry.diagnostics().cloned().collect();
    let ResolvedTypeRegistry {
        registry,
        stub_inputs_hash,
        ..
    } = resolved_registry;
    Ok(Pass2Inputs {
        options,
        stub_diagnostics,
        native_type_registry: registry.map(std::sync::Arc::new),
        stub_inputs_hash,
    })
}

/// The per-file compile context for Pass 2, built from Pass 1's `index`.
/// Shared by `build` and `check`.
pub(crate) fn new_compile_context<'a>(
    build_env: &BuildEnvironment,
    index: &'a class_index::ClassIndexResult,
    native_type_registry: Option<
        std::sync::Arc<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>,
    >,
) -> CompileContext<'a> {
    CompileContext {
        hierarchy: ClassHierarchyContext {
            class_module_index: index.class_module_index.clone(),
            class_superclass_index: index.class_superclass_index.clone(),
            // Alias collisions are reported once by the build, in the
            // declaring file.
            package: PackageSurface {
                classes: index.all_class_infos.clone(),
                protocols: index.all_protocol_infos.clone(),
                protocol_defs: index.all_protocol_defs.clone(),
                protocol_sources: index.all_protocol_sources.clone(),
                aliases: index.all_alias_infos.clone(),
            }
            .into_package_context(true),
        },
        dep_registry: if index.dep_registry.is_empty() {
            None
        } else {
            Some(&index.dep_registry)
        },
        strict_deps: build_env
            .full_manifest
            .as_ref()
            .is_some_and(|m| m.package.strict_deps),
        native_type_registry,
        // ADR 0100 Rule 3: the package's `[diagnostics]` severity-override
        // table, empty when there's no manifest or no `[diagnostics]` section.
        diagnostics_overrides: build_env
            .full_manifest
            .as_ref()
            .map(|m| m.diagnostics.clone())
            .unwrap_or_default(),
        // ADR 0127 §3: a provision shared by several users is reported once,
        // against its protocol's file, after every file has been compiled.
        provision_sink: crate::beam_compiler::ProvisionSink::collecting(),
    }
}

/// When compiling a file failed, prints the provision diagnostics gathered so
/// far before the error propagates — otherwise a build stopped by a type error
/// in a shared provision would never show it (ADR 0127 §3).
fn flush_provision_on_error<T>(
    result: Result<T>,
    ctx: &CompileContext<'_>,
    options: &beamtalk_core::CompilerOptions,
) -> Result<T> {
    if result.is_err() {
        let _ = ctx
            .provision_sink
            .flush(ctx.hierarchy.package.protocol_sources(), options);
    }
    result
}

/// Phase 5-8: Build the class index (Pass 1), merge dependency indexes,
/// compile changed source files (Pass 2), and compile Core Erlang to BEAM.
fn execute_build_passes(
    env: &Env,
    build_env: &BuildEnvironment,
    options: &beamtalk_core::CompilerOptions,
    dep_ctx: &DependencyContext,
    dep_inputs: &dependency_inputs::DependencyInputs,
    force: bool,
) -> Result<BuildPassesResult> {
    // ADR 0098 Phase 1: gate the build on provenance before Pass 1, so a
    // toolchain, flag or OTP mismatch forces a full rebuild regardless of mtime.
    let force = force || provenance_requires_rebuild(build_env, options);

    // BT-5074: derive every file's module first, so two files that map to one
    // module fail the build before any pass runs.
    let file_module_pairs = compute_file_module_pairs(build_env)?;

    let mut index = build_class_index(build_env, dep_ctx, options, force)?;
    let force = if index.force_pass2 { true } else { force };

    if force {
        crate::commands::build_cache::discard_native_beam_records(&build_env.layout.native_dir());
    }
    let native_result = compile_native_sources(
        env,
        build_env,
        dep_ctx,
        &index.class_module_index,
        NativeSources::All,
    )?;
    // The dependencies are complete, whatever becomes of the project's own files.
    dependencies::record_built(build_env, dep_inputs)?;

    // BT-4022: resolve the Pass 2 inputs *after* native compilation, so a
    // fresh checkout - where rebar3 has only just produced the dep ebins this
    // build - already sees them during Pass 2 analysis. Shadow `options` so every
    // Pass 2 `compile_file` (and only Pass 2; Pass 1 never runs `analyse_full`)
    // carries them.
    let Pass2Inputs {
        options: pass2_options,
        stub_diagnostics,
        native_type_registry,
        stub_inputs_hash,
    } = pass2_inputs(build_env, dep_ctx, options)?;
    let options = &pass2_options;
    // BT-4485 / BT-5074: type diagnostics and the inline-FFI proofs both read the
    // resolved FFI type table, so fold its digest into every file's cache key
    // with the stub inputs.
    let stub_inputs_hash = fold_native_registry(stub_inputs_hash, native_type_registry.as_deref());

    let edges = build_graph_edges(build_env, options, &index, stub_inputs_hash);

    // Per-file change detection — only recompile files whose source
    // is newer than the corresponding .beam output. Pass 1's already-computed
    // content hashes (`index.source_hashes`) let this skip re-hashing
    // any file Pass 1 already hashed this build.
    let mut changes = detect_changes(
        &build_env.source_files,
        &build_env.build_dir,
        &file_module_pairs,
        force,
        &index.source_hashes,
        &edges,
    );

    // Warn about orphaned .beam files (source deleted but .beam remains)
    for orphan in &changes.orphaned_beam_files {
        errln!(
            "warning: orphaned .beam file {orphan} has no corresponding .bt source (source may have been deleted)"
        );
    }

    // Pass 2: compile each file with the full class → module index.
    // Reuse cached ASTs from Pass 1 to avoid re-reading and re-parsing.
    // Only compile files that have changed since last build.
    let mut cached_asts = std::mem::take(&mut index.cached_asts);
    let compile_ctx = new_compile_context(build_env, &index, native_type_registry);
    fail_on_broken_stubs(&stub_diagnostics, options, &compile_ctx)?;
    // BT-6135: the package's alias collisions, once, in the declaring file;
    // like a broken stub they fail the build before any file compiles.
    let alias_collisions = crate::beam_compiler::report_alias_collisions(&compile_ctx, options);
    if crate::beam_compiler::diagnostics_are_errors(
        &alias_collisions,
        options,
        &compile_ctx.diagnostics_overrides,
    ) {
        error!("Build failed for type alias errors");
        miette::bail!("build failed: type alias errors");
    }
    let stub_diagnostics = [stub_diagnostics, alias_collisions].concat();

    // Collect ALL module names for .app generation (both changed and unchanged),
    // but only compile changed files.
    let (module_names, diagnostic_summary) = compile_changes(
        &IncrementalCompile {
            what: "files",
            output_dir: &build_env.build_dir,
            pairs: &file_module_pairs,
            options,
            compile_ctx: &compile_ctx,
            edges: &edges,
        },
        &mut changes,
        &mut cached_asts,
        stub_diagnostics,
    )?;

    Ok(BuildPassesResult {
        module_names,
        file_module_pairs,
        hierarchy: compile_ctx.hierarchy,
        own_class_infos: index.own_class_infos,
        native_result,
        diagnostic_summary,
    })
}

/// A set of source files to bring up to date in one output directory.
pub(crate) struct IncrementalCompile<'a, 'c> {
    /// What the files are, for the progress line ("files", "fixtures").
    pub(crate) what: &'a str,
    /// Where the `.beam` files and the sidecars that describe them live.
    pub(crate) output_dir: &'a Utf8Path,
    /// Every file, changed or not.
    pub(crate) pairs: &'a [SourceUnit],
    pub(crate) options: &'a beamtalk_core::CompilerOptions,
    pub(crate) compile_ctx: &'a CompileContext<'c>,
    pub(crate) edges: &'a BuildGraphEdges,
}

/// Compile what [`detect_changes`] found changed among `work.pairs` to
/// `.beam`, replay the cached diagnostics of the rest, and record in the
/// sidecars of `work.output_dir` what the next [`detect_changes`] compares
/// with. `beamtalk build` compiles a package's sources through it and
/// `beamtalk test` the fixtures.
///
/// Returns the module of every file, compiled or not, and the summary of all
/// their diagnostics, which `seed_diagnostics` start.
pub(crate) fn compile_changes(
    work: &IncrementalCompile<'_, '_>,
    changes: &mut ChangeDetectionResult,
    cached_asts: &mut HashMap<Utf8PathBuf, CachedAst>,
    seed_diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
) -> Result<(
    Vec<String>,
    beamtalk_core::source_analysis::DiagnosticSummary,
)> {
    let pass2 = Pass2Files {
        pairs: work.pairs,
        changed_set: changes
            .changed_files
            .iter()
            .map(Utf8PathBuf::as_path)
            .collect(),
        options: work.options,
        compile_ctx: work.compile_ctx,
        edges: work.edges,
        // An unchanged file's diagnostics from its last actual compile, so they
        // can be replayed instead of silently vanishing the moment the file
        // stops being recompiled.
        previous_diagnostics: crate::commands::build_cache::load_diagnostics_cache(work.output_dir),
    };
    let mut compiled = pass2.run(cached_asts, &mut changes.source_hashes, seed_diagnostics)?;

    let repeated = work.compile_ctx.provision_sink.flush(
        work.compile_ctx.hierarchy.package.protocol_sources(),
        work.options,
    );

    let summary = finish_pass2(work, &mut compiled, changes, &repeated)?;
    Ok((compiled.module_names, summary))
}

/// The cross-file inputs folded into every file's build-graph cache key
/// (ADR 0127 §10a; BT-3591, BT-4690).
///
/// A class's `uses:` line makes its file's cache key depend on that
/// protocol's content too — see `detect_changes`'s doc. `protocol_hashes`
/// covers every provision-bearing protocol known to this build (same-package
/// cross-file + dependency); `file_protocol_uses` comes from Pass 1's
/// `ClassIndexResult` (which itself persists it in the incremental cache — see
/// `IncrementalPass1Result.file_protocol_uses`), so it covers every source
/// file regardless of whether Pass 1 re-scanned it this build, not just the
/// ones in `index.cached_asts` (a cache-fresh file has no `cached_asts` entry
/// at all).
fn build_graph_edges(
    build_env: &BuildEnvironment,
    options: &beamtalk_core::CompilerOptions,
    index: &class_index::ClassIndexResult,
    stub_inputs_hash: String,
) -> BuildGraphEdges {
    let protocol_hashes = crate::commands::util::protocol_hashes(
        &index.all_protocol_defs,
        index.file_protocol_uses.values().flatten(),
        environment::package_identity(build_env.pkg_manifest(), options.stdlib_mode),
    );
    let mut surface_keys = index.surface_keys.clone();
    if let Some(keys) = &mut surface_keys {
        // Package-wide inputs no class name addresses, folded like the full hash.
        keys.globals =
            fold_known_erlang_modules(keys.globals.clone(), &options.known_erlang_modules);
    }
    BuildGraphEdges {
        file_protocol_uses: index.file_protocol_uses.clone(),
        protocol_hashes,
        analysis_surface_hash: fold_known_erlang_modules(
            index.analysis_surface_hash.clone(),
            &options.known_erlang_modules,
        ),
        stub_inputs_hash,
        surface_keys,
    }
}

/// BT-4550: a broken `stubs/` file yields error-severity diagnostics (stub
/// files are parsed too) - fail the build on those instead of merely counting
/// them in the summary while exiting 0. A wrong stub silently skews FFI typing
/// for every file. Warning-severity stub diagnostics (e.g. drift warnings)
/// still pass, via the shared gate `beamtalk check` uses.
fn fail_on_broken_stubs(
    stub_diagnostics: &[beamtalk_core::source_analysis::Diagnostic],
    options: &beamtalk_core::CompilerOptions,
    compile_ctx: &CompileContext<'_>,
) -> Result<()> {
    if crate::beam_compiler::diagnostics_are_errors(
        stub_diagnostics,
        options,
        &compile_ctx.diagnostics_overrides,
    ) {
        error!("Build failed for stub declarations");
        miette::bail!("build failed: stub declarations contain errors");
    }
    Ok(())
}

/// Everything Pass 2's per-file loop needs to know about the build.
struct Pass2Files<'a, 'c> {
    pairs: &'a [(Utf8PathBuf, String, Utf8PathBuf)],
    changed_set: HashSet<&'a Utf8Path>,
    options: &'a beamtalk_core::CompilerOptions,
    compile_ctx: &'a CompileContext<'c>,
    edges: &'a BuildGraphEdges,
    previous_diagnostics: HashMap<String, Vec<beamtalk_core::source_analysis::Diagnostic>>,
}

/// What Pass 2's per-file loop produced.
struct Pass2Compiled<'a> {
    /// Module of every file (compiled and unchanged), for `.app` generation.
    module_names: Vec<String>,
    /// Core Erlang files handed to erlc this build.
    core_files: Vec<Utf8PathBuf>,
    /// Source of every file in the erlc batch, for invalidation if it fails.
    batch_files: Vec<&'a str>,
    /// Diagnostics from all files (compiled or replayed) plus `stubs/`.
    all_build_diags: Vec<beamtalk_core::source_analysis::Diagnostic>,
    /// The diagnostics sidecar this build writes back out. Rebuilt from
    /// scratch (never mutated in place) so a file removed from the project, or
    /// one whose diagnostics changed, never leaves a stale entry.
    new_diagnostics_cache: HashMap<String, Vec<beamtalk_core::source_analysis::Diagnostic>>,
    /// Every changed file (always known) plus every unchanged file whose
    /// diagnostics were found in the cache and replayed, or recompiled because
    /// they weren't.
    files_with_known_diagnostics: usize,
    /// Unchanged files recompiled solely because the diagnostics sidecar had
    /// no entry for them (a fresh sidecar right after upgrading to this
    /// feature, corruption, or a cache-version bump) — their .beam is already
    /// current, only their diagnostics were unknown. Counted separately so the
    /// "Compiling N of M files" summary still reflects what `core_files` holds.
    diagnostics_cache_miss_recompiles: usize,
}

impl<'a> Pass2Compiled<'a> {
    /// Record a file that was compiled this build.
    fn record_compiled(
        &mut self,
        file: &'a Utf8Path,
        core_file: &Utf8Path,
        file_diags: Vec<beamtalk_core::source_analysis::Diagnostic>,
    ) {
        self.files_with_known_diagnostics += 1;
        self.new_diagnostics_cache
            .insert(file.as_str().to_string(), file_diags.clone());
        self.all_build_diags.extend(file_diags);
        self.core_files.push(core_file.to_path_buf());
        self.batch_files.push(file.as_str());
    }
}

impl<'a> Pass2Files<'a, '_> {
    /// Compile every changed file (and any unchanged file with no cached
    /// diagnostics), replaying cached diagnostics for the rest.
    /// `seed_diagnostics` (the `stubs/` diagnostics) start the summary.
    fn run(
        &self,
        cached_asts: &mut HashMap<Utf8PathBuf, CachedAst>,
        source_hashes: &mut HashMap<String, String>,
        seed_diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
    ) -> Result<Pass2Compiled<'a>> {
        let out = Pass2Compiled {
            module_names: Vec::new(),
            core_files: Vec::new(),
            batch_files: Vec::new(),
            all_build_diags: seed_diagnostics,
            new_diagnostics_cache: HashMap::with_capacity(self.pairs.len()),
            files_with_known_diagnostics: 0,
            diagnostics_cache_miss_recompiles: 0,
        };

        let mut sink = BuildSink {
            files: self,
            out,
            source_hashes,
        };
        compile_package_sources(
            &CompileSession::new(self.options, self.compile_ctx),
            self.pairs,
            cached_asts,
            &mut sink,
        )?;
        Ok(sink.out)
    }

    /// The error that stops the build at a file, with where to see those of the
    /// other files (BT-7096). An error with a cause has more to say than that a
    /// file has errors, and stays as it is.
    fn stopped_at(&self, error: miette::Report) -> miette::Report {
        if self.pairs.len() < 2 || error.help().is_some() || error.chain().len() > 1 {
            return error;
        }
        miette::miette!(
            help = "The build stops at the first file with errors. `beamtalk check` lists those of all files.",
            "{error}"
        )
    }

    /// Show, judge and report an unchanged file's cached diagnostics as if it
    /// had just been compiled.
    fn replay_cached_diagnostics(
        &self,
        file: &Utf8Path,
        cached_diags: &[beamtalk_core::source_analysis::Diagnostic],
    ) -> Result<()> {
        if !cached_diags.is_empty() {
            // A cached diagnostic's span is only valid against the exact
            // content that produced it — `changed_set` already
            // guarantees this file's content hash hasn't moved since
            // then, so re-reading it now is safe to render against.
            if let Ok(source) = fs::read_to_string(file) {
                crate::diagnostic::print_diagnostics_text(
                    cached_diags,
                    file.as_str(),
                    &source,
                    self.options,
                );
            }
        }
        // A replayed provision diagnostic joins the other users' so it is
        // still reported once, against the protocol's file; before the verdict
        // below, so that a failing build shows it.
        self.compile_ctx.provision_sink.report(
            file.as_str(),
            cached_diags,
            self.compile_ctx.hierarchy.package.protocol_sources(),
            self.options,
        );
        // The cache holds the diagnostics a build produced, not that
        // build's verdict, so judge them against *this* run's options:
        // `--warnings-as-errors` must fail on a replayed warning exactly
        // as it does on a freshly compiled one (CI runs on warm caches).
        if crate::beam_compiler::diagnostics_are_errors(
            cached_diags,
            self.options,
            &self.compile_ctx.diagnostics_overrides,
        ) {
            miette::bail!("Failed to compile '{file}'");
        }
        Ok(())
    }
}

/// `build`'s policy for the shared compile loop: compile what changed (and any
/// unchanged file with no cached diagnostics), replay the rest, stop at the
/// first failing file and re-key each compiled file on the surface it consulted
/// (BT-4690).
struct BuildSink<'p, 'a, 'c> {
    files: &'p Pass2Files<'a, 'c>,
    out: Pass2Compiled<'a>,
    source_hashes: &'p mut HashMap<String, String>,
}

impl<'a> UnitSink<'a> for BuildSink<'_, 'a, '_> {
    fn plan(&mut self, unit: &'a SourceUnit) -> Result<UnitPlan> {
        let (file, module_name, _) = unit;
        self.out.module_names.push(module_name.clone());

        if self.files.changed_set.contains(file.as_path()) {
            return Ok(UnitPlan::Compile);
        }

        if let Some(cached_diags) = self.files.previous_diagnostics.get(file.as_str()) {
            trace!(file = %file, "Skipping unchanged file (diagnostics replayed from cache)");
            flush_provision_on_error(
                self.files.replay_cached_diagnostics(file, cached_diags),
                self.files.compile_ctx,
                self.files.options,
            )
            .map_err(|e| self.files.stopped_at(e))?;
            self.out.files_with_known_diagnostics += 1;
            self.out
                .all_build_diags
                .extend(cached_diags.iter().cloned());
            self.out
                .new_diagnostics_cache
                .insert(file.as_str().to_string(), cached_diags.clone());
            return Ok(UnitPlan::Handled);
        }

        // Unchanged, but no diagnostics cache entry — recompile now
        // so the gap closes within this one build instead of leaving the
        // file silently unreported until its content next changes or
        // `--force` is used. The compile transparently falls back to
        // reading and parsing from disk when Pass 1 didn't cache this file's
        // AST either (its own, separate incremental cache), so this is safe
        // even though the file was never in `cached_asts`.
        debug!(file = %file, "Unchanged file has no diagnostics cache entry — recompiling");
        self.out.diagnostics_cache_miss_recompiles += 1;
        Ok(UnitPlan::Compile)
    }

    fn finished(&mut self, unit: &'a SourceUnit, outcome: Result<UnitCompiled>) -> Result<()> {
        let (file, _, core_file) = unit;
        let compiled =
            flush_provision_on_error(outcome, self.files.compile_ctx, self.files.options)
                .map_err(|e| self.files.stopped_at(e))?;
        if let Some(surface) = &compiled.surface {
            changes::record_compiled_surface(self.source_hashes, self.files.edges, file, surface);
        }
        self.out
            .record_compiled(file, core_file, compiled.diagnostics);
        Ok(())
    }
}

/// Compile the batch to BEAM, persist the sidecars and summarise diagnostics.
fn finish_pass2(
    work: &IncrementalCompile<'_, '_>,
    compiled: &mut Pass2Compiled<'_>,
    changes: &changes::ChangeDetectionResult,
    repeated_provisions: &[beamtalk_core::source_analysis::Diagnostic],
) -> Result<beamtalk_core::source_analysis::DiagnosticSummary> {
    let output_dir = work.output_dir;
    let total_files = work.pairs.len();
    // BT-5074: the beams are moved into place one after another, so a build that
    // fails or is killed between two moves can leave a new beam beside a
    // stored hash that still describes the previous content. Forget the batch's
    // hashes *before* compiling; success writes them back below. Skipped when
    // nothing compiles, so a no-change build does no extra sidecar I/O.
    if !compiled.batch_files.is_empty() {
        crate::commands::build_cache::invalidate_beam_hashes(
            output_dir,
            compiled.batch_files.iter().copied(),
        );
    }
    let miss_recompiles = compiled.diagnostics_cache_miss_recompiles;
    let compiled_count = changes.changed_files.len() + miss_recompiles;
    let unchanged_count = changes
        .unchanged_files
        .len()
        .saturating_sub(miss_recompiles);
    crate::diagnostic::collect_fact("files_compiled", compiled_count.into());
    crate::diagnostic::collect_fact("files_unchanged", unchanged_count.into());
    compile_to_beam(
        work.what,
        output_dir,
        &compiled.core_files,
        compiled_count,
        unchanged_count,
        total_files,
    )?;

    // Persist diagnostics before the beam-hash sidecar. If the
    // process dies between these two writes, the hash cache must be the one
    // left stale — an unchanged-looking file whose diagnostics entry is
    // missing/superseded falls through to "unknown" and gets skipped safely,
    // whereas writing the hash cache first would let a crash leave it
    // already matching the new content while the diagnostics cache still
    // held the superseded file's diagnostics, which would then get replayed
    // as if it were current.
    crate::commands::build_cache::save_diagnostics_cache(
        output_dir,
        &compiled.new_diagnostics_cache,
    );
    // Only persist the beam-hash sidecar once compilation has
    // actually succeeded (the `?` above already returned on failure) — the
    // saved hashes assert "this content produced the `.beam` now on disk".
    // BT-5417: record each output's hash too, so the next build notices a
    // `.beam` that was overwritten or corrupted after this one wrote it.
    let mut hashes = changes.source_hashes.clone();
    changes::record_beam_output_hashes(output_dir, work.pairs, &mut hashes);
    crate::commands::build_cache::save_beam_hash_cache(output_dir, &hashes);

    let mut all_build_diags = std::mem::take(&mut compiled.all_build_diags);
    crate::diagnostic::remove_repeated_provisions(&mut all_build_diags, repeated_provisions);
    let all_build_diags = crate::diagnostic::dedupe_provision_diagnostics(all_build_diags);
    Ok(
        beamtalk_core::source_analysis::DiagnosticSummary::from_diagnostics(
            &all_build_diags,
            compiled.files_with_known_diagnostics,
        ),
    )
}

/// ADR 0125 §3.1: warn (not fail) when the running OTP major falls outside
/// the declared support window (`otp-support.toml`) — `beamtalk build` may
/// be developing ahead of or behind the window; `beamtalk release` turns the
/// same check into a build-blocking error (`release::check_otp_window`).
/// Silent when the OTP major cannot be probed (fails open, matching the
/// provenance stamp's own probe-failure handling).
pub(crate) fn warn_if_otp_out_of_window() {
    if let Some(msg) = otp_out_of_window_warning(current_otp_major()) {
        errln!("warning: {msg}");
    }
}

/// Pure message-builder behind [`warn_if_otp_out_of_window`], split out so
/// the warning text is testable without depending on the host's actual OTP
/// installation.
pub(crate) fn otp_out_of_window_warning(major: Option<u32>) -> Option<String> {
    let major = major?;
    let window = beamtalk_cli::otp_support::window();
    if window.contains(major) {
        return None;
    }
    Some(format!(
        "Erlang/OTP {major} is outside the supported window ({}) declared in \
         otp-support.toml — this build may not be representative of a supported deployment.",
        window.display_range()
    ))
}

/// The running toolchain's OTP major, or `None` if it could not be probed.
/// Shared by [`warn_if_otp_out_of_window`] and `release::check_otp_window`,
/// so both read the same probe [`build_stamp::current_otp_version`] already
/// uses for provenance stamping.
pub(crate) fn current_otp_major() -> Option<u32> {
    crate::commands::build_stamp::current_otp_version()
        .and_then(beamtalk_cli::otp_support::major_from_version_str)
}

/// The build-mode flags (BT-5074) that belong in the provenance stamp.
pub(crate) fn env_build_flags(options: &beamtalk_core::CompilerOptions) -> String {
    crate::commands::build_stamp::build_flags(
        options.stdlib_mode,
        options.allow_primitives,
        options.optimize_beam,
    )
}

/// ADR 0098 Phase 1: build-scope provenance gate.
///
/// Returns `true` when the build scope was produced by a different
/// toolchain (a `beamtalk_version`, dirty-tag or OTP-version mismatch), under
/// different build-mode flags, or the stamp is missing/corrupt/unknown-schema
/// — meaning every module must be recompiled regardless of mtime. On a miss the
/// version-sensitive Pass 1 metadata cache is discarded too (its `ClassInfo` is
/// compiler-derived). A manifest-less build is gated the same way on a stamp
/// in its `build/` directory (BT-5794): its beam-hash and diagnostics sidecars
/// are keyed on source content, not on the toolchain or flags. (It keeps no
/// Pass 1 cache, so the discard is a no-op there.)
fn provenance_requires_rebuild(
    build_env: &BuildEnvironment,
    options: &beamtalk_core::CompilerOptions,
) -> bool {
    let current_otp = crate::commands::build_stamp::current_otp_version();
    match crate::commands::build_stamp::read_stamp_status_with_flags(
        &build_env.stamp_path(),
        current_otp,
        &env_build_flags(options),
    ) {
        crate::commands::build_stamp::StampStatus::Fresh => false,
        crate::commands::build_stamp::StampStatus::Stale(reason) => {
            info!("Build provenance miss ({reason}) — forcing full rebuild");
            crate::commands::build_cache::discard_pass1_cache(&build_env.build_dir);
            true
        }
    }
}

/// ADR 0098 Phase 1: write the build scope's provenance stamp, for a package
/// and a manifest-less build alike (BT-5794). Called LAST, after every
/// artifact in the scope has landed, so a crash mid-build never leaves a stamp
/// claiming freshness for incomplete output. Best-effort (a write failure just
/// means the next build sees no stamp and rebuilds).
fn write_provenance_stamp(build_env: &BuildEnvironment, options: &beamtalk_core::CompilerOptions) {
    crate::commands::build_stamp::write_stamp_with_flags(
        &build_env.stamp_path(),
        crate::commands::build_stamp::current_otp_version(),
        &env_build_flags(options),
    );
}

/// Phase 9: Clean stale artifacts and generate OTP application outputs
/// (.app file, corpus, supervisor callback) for package builds.
fn post_process_package_artifacts(
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    passes: &BuildPassesResult,
) -> Result<()> {
    let Some(pkg) = build_env.pkg_manifest() else {
        return Ok(());
    };

    // For stale artifact cleanup, we need ALL expected .beam files
    // (both newly compiled and unchanged), not just the ones from this build.
    let all_expected_beams: Vec<Utf8PathBuf> = passes
        .file_module_pairs
        .iter()
        .map(|(_, module_name, _)| build_env.build_dir.join(format!("{module_name}.beam")))
        .collect();
    clean_stale_artifacts(&build_env.build_dir, &all_expected_beams, &pkg.name)?;
    let native_module_names: Vec<String> = passes
        .native_result
        .as_ref()
        .map(|r| r.module_names.clone())
        .unwrap_or_default();
    // ADR 0072 §7: Direct hex dep names for the {applications, [...]} list
    let hex_dep_names: Vec<String> = build_env
        .full_manifest
        .as_ref()
        .map(|m| m.native_dependencies.keys().cloned().collect())
        .unwrap_or_default();
    let bt_dep_names: Vec<String> = dep_ctx
        .resolved_deps
        .iter()
        .filter(|d| d.is_direct)
        .map(|d| d.name.clone())
        .collect();
    generate_package_outputs(
        &build_env.build_dir,
        &build_env.project_root,
        pkg,
        &passes.hierarchy,
        &PackageBuildOutputs {
            module_names: &passes.module_names,
            native_module_names: &native_module_names,
            bt_dep_names: &bt_dep_names,
            hex_dep_names: &hex_dep_names,
            source_files: &build_env.source_files,
            own_class_infos: &passes.own_class_infos,
        },
    )?;

    Ok(())
}

/// Fold the resolved native type registry into the stub-inputs hash that keys
/// incremental builds (BT-5074, superseding the BT-4485 proofs-only fold).
///
/// The registry holds the `-spec`s extracted from `native/*.erl`, hex
/// dependencies and OTP, plus stub declarations. Both type diagnostics and
/// the inline-FFI codegen of BT-4485 read it, so a changed spec must re-check
/// the callers. `None` (no registry resolved) leaves the hash untouched. Any
/// resolved registry, even one holding only auto-extracted OTP specs, changes
/// the key, so most packages get a one-time full re-check after upgrading.
pub(crate) fn fold_native_registry(
    stub_inputs_hash: String,
    registry: Option<&beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>,
) -> String {
    let Some(registry) = registry else {
        return stub_inputs_hash;
    };
    let fp = registry.fingerprint();
    let registry_hash = beamtalk_package::content_hash::sha256_hex(fp.as_bytes());
    beamtalk_package::content_hash::sha256_hex(
        format!("{stub_inputs_hash}\nregistry:{registry_hash}").as_bytes(),
    )
}

/// Fold the project-known Erlang modules (BT-4022) into the analysis
/// surface hash (BT-4336): the `unresolved_ffi` check reads them, so adding
/// or removing a `native/*.erl` module or a hex dependency's module
/// re-checks every file instead of replaying a stale (or missing) warning.
/// The set now includes the installed OTP's modules (BT-4724), so an OTP
/// change re-checks too, and the check-enabled flag is folded in so a build
/// without `erl` never replays a cached warning. A disabled, empty set leaves
/// the hash untouched.
pub(crate) fn fold_known_erlang_modules(
    analysis_surface_hash: String,
    known_erlang_modules: &beamtalk_core::ffi_type_specs::KnownErlangModules,
) -> String {
    if known_erlang_modules.modules().is_empty() && !known_erlang_modules.check_enabled() {
        return analysis_surface_hash;
    }
    let mut modules: Vec<&str> = known_erlang_modules
        .modules()
        .iter()
        .map(String::as_str)
        .collect();
    modules.sort_unstable();
    let enabled = u8::from(known_erlang_modules.check_enabled());
    beamtalk_package::content_hash::sha256_hex(
        format!(
            "{analysis_surface_hash}\nerlang:{enabled}:{}",
            modules.join(",")
        )
        .as_bytes(),
    )
}

#[cfg(test)]
mod tests;

#[cfg(test)]
mod otp_window_tests {
    use super::otp_out_of_window_warning;

    #[test]
    fn none_when_major_unknown() {
        assert_eq!(otp_out_of_window_warning(None), None);
    }

    #[test]
    fn none_when_major_in_window() {
        let window = beamtalk_cli::otp_support::window();
        assert_eq!(otp_out_of_window_warning(Some(window.min_major)), None);
        assert_eq!(otp_out_of_window_warning(Some(window.max_major)), None);
    }

    #[test]
    fn warns_below_window() {
        let window = beamtalk_cli::otp_support::window();
        let msg = otp_out_of_window_warning(Some(window.min_major - 1)).expect("should warn");
        assert!(msg.contains("outside the supported window"), "{msg}");
        assert!(msg.contains(&window.display_range()), "{msg}");
    }

    #[test]
    fn warns_above_window() {
        let window = beamtalk_cli::otp_support::window();
        let msg = otp_out_of_window_warning(Some(window.max_major + 1)).expect("should warn");
        assert!(msg.contains("outside the supported window"), "{msg}");
    }
}

/// Linux only: other file systems refuse such a name.
#[cfg(all(test, target_os = "linux"))]
mod not_utf8_tests {
    use super::refuse_folder_not_utf8;
    use std::ffi::OsStr;
    use std::os::unix::ffi::OsStrExt;

    #[test]
    fn refuses_a_folder_and_names_it() {
        let temp = tempfile::tempdir().unwrap();
        let folder = temp.path().join(OsStr::from_bytes(b"caf\xE9"));
        std::fs::create_dir(&folder).unwrap();
        // `build .` in the folder; a link gives it a name to pass here.
        let link = temp.path().join("link");
        std::os::unix::fs::symlink(&folder, &link).unwrap();

        let err = refuse_folder_not_utf8(link.to_str().unwrap()).unwrap_err();
        assert!(
            err.to_string().contains(r#"caf\xE9" is not valid UTF-8"#),
            "{err}"
        );
        assert!(refuse_folder_not_utf8(temp.path().to_str().unwrap()).is_ok());
        assert!(refuse_folder_not_utf8("no/such/folder").is_ok());
    }
}
