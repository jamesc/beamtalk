// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Source-file discovery, module-name computation, and per-file Core Erlang /
//! BEAM compilation (Pass 2).

use beamtalk_process::errln;

use crate::beam_compiler::BeamCompiler;
#[cfg(test)]
use crate::beam_compiler::CompileContext;
use beamtalk_core::file_walker::{FileWalker, collect_project_source_files};
#[cfg(test)]
use beamtalk_core::semantic_analysis::consulted::ConsultedSurface;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use tracing::info;

#[cfg(test)]
use super::class_index::CachedAst;
#[cfg(test)]
use super::compile_loop::{CompileSession, compile_unit};
use super::compile_loop::{SourceUnit, UnitScope, derive_units};
use super::environment::BuildEnvironment;

/// Find all `.bt` source files at the given path.
///
/// If `path` is a file, returns it (must have `.bt` extension).
/// If `path` is a directory, searches `src/` subdirectory first, falling back
/// to the directory itself.
pub(crate) fn find_source_files(path: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    if path.is_file() {
        return FileWalker::source_files().walk(path);
    }

    if !path.exists() {
        miette::bail!("Path '{}' does not exist", path);
    }

    collect_project_source_files(path)
}

/// Collect all `.bt` source files from a directory tree.
///
/// Returns an error if the directory does not exist or cannot be read.
pub fn collect_source_files_from_dir(dir: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    FileWalker::source_files().walk(dir)
}

/// Collect all `.bt` and `.btscript` source files from a directory tree.
///
/// Used by `beamtalk fmt` to find all formattable files when given a directory
/// path. Returns an error if the directory does not exist or cannot be read.
pub fn collect_formattable_files_from_dir(dir: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    FileWalker::format_files().walk(dir)
}

/// Compute the relative module path from a source file.
///
/// When `source_root` is provided (i.e., a `src/` directory exists), computes
/// the path relative to it. Subdirectories become `@` segments.
///
/// Examples:
/// - `src/counter.bt` → `counter`
/// - `src/util/math.bt` → `util@math`
///
/// Falls back to the file stem when no source root is available.
///
/// ADR 0119 step 0: the segment-validation and per-segment
/// `to_module_name` conversion delegate to
/// `beamtalk_core::semantic_analysis::relative_module_segments` — the one
/// implementation of "how a file path becomes module-name segments" shared
/// with the new `ClassModuleRegistry`'s Pass-1 construction (AGENTS.md's "No
/// duplicate implementations" rule) — rather than re-implementing the loop
/// here.
pub(crate) fn compute_relative_module(
    file: &Utf8Path,
    source_root: Option<&Utf8Path>,
) -> Result<String> {
    if let Some(root) = source_root
        && let Ok(relative) = file.strip_prefix(root)
    {
        let segments = beamtalk_core::semantic_analysis::relative_module_segments(relative)
            .into_diagnostic()?;
        return Ok(segments.join("@"));
    }
    // Fallback: use file stem
    let stem = file.file_stem().unwrap_or("unknown");
    Ok(beamtalk_core::ast::to_module_name(stem))
}

/// The Erlang module name of `file` in package `pkg_name`
/// (`bt@{package}@{relative_path}`, ADR 0026): [`compute_relative_module`]
/// qualified with the package. The one place Pass 1, Pass 2 and the trait
/// flattening derive it (BT-3679).
pub(crate) fn package_module_name(
    file: &Utf8Path,
    source_root: Option<&Utf8Path>,
    pkg_name: &str,
) -> Result<String> {
    // BT-4868: under the source root this is the shared `module_name_for_path`
    // (also used by `beamtalk test` and the REPL loader's compiler-port command).
    if let Some(root) = source_root
        && let Ok(relative) = file.strip_prefix(root)
    {
        return beamtalk_core::semantic_analysis::module_name_for_path(
            relative,
            pkg_name,
            beamtalk_core::semantic_analysis::ModuleRootKind::Src,
        )
        .into_diagnostic();
    }
    let relative_module = compute_relative_module(file, source_root)?;
    Ok(crate::commands::util::bt_qualified_module_name(
        pkg_name,
        &relative_module,
    ))
}

/// Compute file-module-core triples for all source files.
///
/// For each `.bt` source file, computes the Erlang module name (using the
/// package naming convention for package builds) and the corresponding
/// `.core` output path, rejecting an illegal stem or two files that derive one
/// module (BT-5074) before anything compiles.
pub(crate) fn compute_file_module_pairs(build_env: &BuildEnvironment) -> Result<Vec<SourceUnit>> {
    let pkg_manifest = build_env.pkg_manifest();
    derive_units(
        &build_env.source_files,
        &build_env.build_dir,
        UnitScope::Package,
        |file, stem| {
            // ADR 0026: Package mode uses bt@{package}@{relative_path} naming
            // ADR 0016: Single-file mode uses bt@{module} naming
            if let Some(pkg) = pkg_manifest {
                // Only `check` has test files here (BT-7340). Named as `beamtalk test` does.
                if let Ok(relative) = file.strip_prefix(build_env.project_root.join("test")) {
                    return beamtalk_core::semantic_analysis::module_name_for_path(
                        relative,
                        &pkg.name,
                        beamtalk_core::semantic_analysis::ModuleRootKind::Test,
                    )
                    .into_diagnostic();
                }
                package_module_name(file, build_env.source_root.as_deref(), &pkg.name)
            } else {
                Ok(crate::commands::util::bt_module_name_from_stem(stem))
            }
        },
    )
}

/// [`compile_unit`] for one file, returning its diagnostics with the consulted
/// surface (BT-4586), for tests that compile a file outside a run.
#[cfg(test)]
pub(crate) fn compile_file_with_surface(
    path: &Utf8Path,
    module_name: &str,
    core_file: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
    ctx: &CompileContext<'_>,
    cached_ast: Option<CachedAst>,
) -> Result<(
    Vec<beamtalk_core::source_analysis::Diagnostic>,
    ConsultedSurface,
)> {
    let unit = (
        path.to_path_buf(),
        module_name.to_owned(),
        core_file.to_path_buf(),
    );
    let compiled = compile_unit(&CompileSession::new(options, ctx), &unit, cached_ast)?;
    let surface = compiled
        .surface
        .expect("a Core-emitting compile always records its consulted surface");
    Ok((compiled.diagnostics, surface))
}

/// [`compile_file_with_surface`] keeping only the diagnostics, for tests that
/// do not look at what the file consulted.
#[cfg(test)]
pub(crate) fn compile_file(
    path: &Utf8Path,
    module_name: &str,
    core_file: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
    ctx: &CompileContext<'_>,
    cached_ast: Option<CachedAst>,
) -> Result<Vec<beamtalk_core::source_analysis::Diagnostic>> {
    compile_file_with_surface(path, module_name, core_file, options, ctx, cached_ast)
        .map(|(diags, _surface)| diags)
}

/// Compile Core Erlang files to BEAM bytecode, reporting incremental build
/// status to the user. `what` names the files in that report ("files",
/// "fixtures").
pub(crate) fn compile_to_beam(
    what: &str,
    build_dir: &Utf8Path,
    core_files: &[Utf8PathBuf],
    changed_count: usize,
    unchanged_count: usize,
    total_files: usize,
) -> Result<()> {
    // Report incremental build status.
    if core_files.is_empty() {
        errln!("All {total_files} {what} unchanged — nothing to compile");
        info!("All files up-to-date — nothing to compile");
    } else if unchanged_count > 0 {
        errln!("Compiling {changed_count} of {total_files} {what} ({unchanged_count} unchanged)");
        info!(count = core_files.len(), "Compiling changed files to BEAM");
    } else {
        errln!("Compiling {total_files} {what}");
        info!(count = core_files.len(), "Compiling changed files to BEAM");
    }

    // Compile Core Erlang to BEAM (no-op if nothing changed).
    let beam_count = if core_files.is_empty() {
        0
    } else {
        let compiler = BeamCompiler::new(build_dir.to_path_buf());
        let beam_files = compiler
            .compile_batch(core_files)
            .wrap_err("Failed to compile Core Erlang to BEAM")?;
        beam_files.len()
    };

    info!(
        beam_count,
        skipped = unchanged_count,
        "Build completed successfully"
    );
    Ok(())
}
