// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Build environment setup (source discovery, project root, manifest, build
//! directory) and dependency resolution/validation.

use beamtalk_cli::env::Env;
use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, Result};
use tracing::{debug, error, info};

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_package::manifest;

use super::native::check_native_module_collisions;
use super::sources::find_source_files;

/// Resolved environment for a build: source files, project root, manifest, and
/// build directory. Produced by [`setup_build_environment`].
pub(crate) struct BuildEnvironment {
    /// All `.bt` source files discovered for this build.
    pub(crate) source_files: Vec<Utf8PathBuf>,
    /// The project root directory (directory input or parent of file input).
    pub(crate) project_root: Utf8PathBuf,
    /// The fully parsed manifest, if `beamtalk.toml` exists.
    pub(crate) full_manifest: Option<manifest::ParsedManifest>,
    /// The build layout helper for computing standard paths.
    pub(crate) layout: BuildLayout,
    /// The output directory for compiled artifacts (ebin/ or build/).
    pub(crate) build_dir: Utf8PathBuf,
    /// The `src/` directory if it exists, used for relative module path computation.
    pub(crate) source_root: Option<Utf8PathBuf>,
}

impl BuildEnvironment {
    /// Convenience accessor for the package manifest, if present.
    pub(crate) fn pkg_manifest(&self) -> Option<&manifest::PackageManifest> {
        self.full_manifest.as_ref().map(|m| &m.package)
    }

    /// The build scope's provenance stamp (ADR 0098): `_build/dev/` for a
    /// package, the `build/` output directory for a manifest-less build
    /// (BT-5794), so both get the same toolchain/flags/OTP gate.
    pub(crate) fn stamp_path(&self) -> Utf8PathBuf {
        if self.full_manifest.is_some() {
            self.layout.stamp_path()
        } else {
            beamtalk_core::build_layout::stamp_path_in(&self.build_dir)
        }
    }
}

/// Resolved dependencies and their associated metadata. Produced by
/// [`resolve_and_validate_dependencies`].
pub(crate) struct DependencyContext {
    /// The resolved dependency list (empty for non-package builds).
    pub(crate) resolved_deps: Vec<crate::commands::deps::path::ResolvedDependency>,
    /// Whether native hex dependencies exist in the dependency graph.
    pub(crate) has_native_deps: bool,
}

/// The name of the package this build is compiling, or `None` when the build
/// has no package boundary at all.
///
/// Normally that's just the manifest's package name — a single-file or
/// manifest-less directory build compiles a loose pile of sources with nothing
/// to enforce a boundary against.
///
/// `--stdlib-mode` is the exception. The stdlib carries no
/// `beamtalk.toml`, but every file it compiles belongs to one package, so any
/// manifest-less `--stdlib-mode` build — in practice `beamtalk build
/// --stdlib-mode <dir>`, what `just dialyzer-specs` runs over a flat copy of
/// `stdlib/src/*.bt` in a bare temp dir — reports the same identity
/// `build_stdlib::stdlib_compiler_options` and the LSP's
/// [`STDLIB_PACKAGE_MARKER`](beamtalk_language_service::STDLIB_PACKAGE_MARKER)
/// use. (`test_internal_alias_resolves_cross_file_within_stdlib` pins
/// `build_stdlib`'s hardcoded literal to that constant so the two stdlib
/// compile paths cannot drift apart.)
///
/// Both callers below depend on the manifest and stdlib answers being the same
/// one: `build` stamps it onto `CompilerOptions::current_package` (the boundary
/// `AliasRegistry::add_pre_loaded` enforces) and `build_class_index` stamps it
/// onto each collected `AliasInfo::package` (the side that boundary is checked
/// against). A mismatch would silently drop every `internal` stdlib alias
/// instead of seeding it.
///
/// A manifest always wins: `--stdlib-mode` is about how to compile, not about
/// renaming a package that already named itself.
pub(crate) fn package_identity(
    pkg_manifest: Option<&manifest::PackageManifest>,
    stdlib_mode: bool,
) -> Option<&str> {
    pkg_manifest
        .map(|pkg| pkg.name.as_str())
        .or_else(|| stdlib_mode.then_some(beamtalk_language_service::STDLIB_PACKAGE_MARKER))
}

/// The project root a build of `path` uses: `path` itself for a directory,
/// its parent for a single file.
pub(crate) fn project_root_of(path: &str) -> Utf8PathBuf {
    let source_path = Utf8PathBuf::from(path);
    if source_path.is_dir() {
        source_path
    } else {
        // A bare file name's parent is the empty path: that is `.`.
        source_path
            .parent()
            .filter(|p| !p.as_str().is_empty())
            .map_or_else(|| Utf8PathBuf::from("."), Utf8Path::to_path_buf)
    }
}

/// Whether a build of `path` is a package build (a `beamtalk.toml` sits in its
/// project root) and so takes the project build lock. A cheap stat, so the
/// lock can be taken before the manifest is parsed.
pub(crate) fn is_package_build(path: &str) -> bool {
    project_root_of(path).join("beamtalk.toml").exists()
}

/// Take the project build lock for `build` over `path`: `None` when `path` is
/// not a package build. Outside a package `build` writes `build/`, never
/// `_build/` (it skips dependency resolution and the native step), so there is
/// nothing under the project lock to serialise with. Held by the caller to its
/// end; released on every exit path.
///
/// # Errors
///
/// Returns an error if the lock cannot be taken (see
/// [`crate::commands::dir_lock::lock_project_build`]).
pub(crate) fn lock_package_build(
    env: &Env,
    path: &str,
) -> Result<Option<crate::commands::dir_lock::ProjectBuildLock>> {
    if is_package_build(path) {
        crate::commands::dir_lock::lock_project_build(env, &project_root_of(path)).map(Some)
    } else {
        Ok(None)
    }
}

/// The project build lock `check` holds for its run, and whether it may run
/// the native step under it.
pub(crate) struct CheckBuildLock {
    /// Held for its `Drop`, which releases the lock at the end of `check`.
    #[cfg_attr(not(test), allow(dead_code))]
    lock: Option<crate::commands::dir_lock::ProjectBuildLock>,
    run_native_step: bool,
}

impl CheckBuildLock {
    /// Whether `check` runs the native step: always in a package, and outside
    /// one only when it holds the project lock, so the step never writes
    /// `_build/` unlocked however `native/` changes during the run.
    pub(crate) fn run_native_step(&self) -> bool {
        self.run_native_step
    }

    /// Whether the project build lock is held.
    #[cfg(test)]
    pub(crate) fn is_locked(&self) -> bool {
        self.lock.is_some()
    }
}

/// Take the project build lock for `check` over `path` whenever its native
/// step would write `_build/` (BT-5815), so it serialises with `build`,
/// `test` and the rest in or out of a package.
///
/// In a package the lock is always taken, as for `build`. Outside one it is
/// taken only when [`super::native::own_native_step_writes_build`] holds, and
/// the native step runs only then. That step is non-fatal, so failing to take
/// the lock outside a package is a warning that skips it, not an error.
///
/// # Errors
///
/// Returns an error if the lock cannot be taken for a package build (see
/// [`crate::commands::dir_lock::lock_project_build`]).
pub(crate) fn lock_check_build(env: &Env, path: &str) -> Result<CheckBuildLock> {
    if is_package_build(path) {
        return Ok(CheckBuildLock {
            lock: lock_package_build(env, path)?,
            run_native_step: true,
        });
    }
    let root = project_root_of(path);
    if !super::native::own_native_step_writes_build(&root) {
        return Ok(CheckBuildLock {
            lock: None,
            run_native_step: false,
        });
    }
    match crate::commands::dir_lock::lock_project_build(env, &root) {
        Ok(lock) => Ok(CheckBuildLock {
            lock: Some(lock),
            run_native_step: true,
        }),
        Err(e) => {
            errln!(
                "warning: could not take the project build lock ({e:#}); skipping native \
                 Erlang sources for check, so FFI types from native/ modules may be \
                 inferred as Dynamic"
            );
            Ok(CheckBuildLock {
                lock: None,
                run_native_step: false,
            })
        }
    }
}

/// Phase 1-3: Discover source files, resolve the project root and manifest,
/// and create the build output directory.
pub(crate) fn setup_build_environment(path: &str) -> Result<BuildEnvironment> {
    setup_build_environment_inner(path, true)
}

/// Like [`setup_build_environment`], but for `beamtalk check`: in
/// single-file mode (no `beamtalk.toml`) the `build/` directory sits inside
/// the checked directory and `check` writes nothing there, so it is not
/// created — a check of a source tree such as `stdlib/src` must leave
/// `git status` clean (BT-6555). Package mode still creates
/// `_build/dev/ebin` (git-ignored; the incremental cache lives there).
pub(crate) fn setup_check_environment(path: &str) -> Result<BuildEnvironment> {
    setup_build_environment_inner(path, false)
}

fn setup_build_environment_inner(
    path: &str,
    create_single_file_build_dir: bool,
) -> Result<BuildEnvironment> {
    let source_path = Utf8PathBuf::from(path);

    // Find source files
    let source_files = find_source_files(&source_path)?;

    if source_files.is_empty() {
        error!("No .bt source files found in '{}'", path);
        miette::bail!("No .bt source files found in '{path}'");
    }

    info!(count = source_files.len(), "Found source files");
    debug!("Building {} file(s)", source_files.len());

    environment_for(path, source_files, create_single_file_build_dir)
}

/// [`setup_build_environment`] for a project that may have no source files:
/// `beamtalk deps build` compiles none of them, and `beamtalk test` runs a
/// package that has only tests.
pub(crate) fn setup_maybe_empty_build_environment(path: &str) -> Result<BuildEnvironment> {
    let source_files =
        beamtalk_core::file_walker::collect_project_source_files(Utf8Path::new(path))?;
    environment_for(path, source_files, false)
}

fn environment_for(
    path: &str,
    source_files: Vec<Utf8PathBuf>,
    create_single_file_build_dir: bool,
) -> Result<BuildEnvironment> {
    // Determine project root (for directory input, use the path; for file input, use parent)
    let project_root = project_root_of(path);

    // Look for package manifest (full parse includes dependencies for
    // transitive dep tracking — ADR 0070 Phase 3)
    let full_manifest = manifest::find_manifest_full(&project_root)?;
    if let Some(pkg) = full_manifest.as_ref().map(|m| &m.package) {
        info!(name = %pkg.name, version = %pkg.version, "Found package manifest");
        debug!(?pkg, "Package manifest details");
    } else {
        debug!("No beamtalk.toml found, using default behavior");
    }

    // Create build directory relative to project root
    // ADR 0026 §5: Package mode outputs to _build/dev/ebin/, single-file mode keeps build/
    let layout = BuildLayout::new(&project_root);
    let build_dir = if full_manifest.is_some() {
        crate::commands::build_links::check_project_dirs(&layout)?;
        layout.ebin_dir()
    } else {
        project_root.join("build")
    };

    if full_manifest.is_some() || create_single_file_build_dir {
        debug!("Creating build directory: {}", build_dir);
        std::fs::create_dir_all(&build_dir).map_err(|e| {
            crate::diagnostic::write_error(
                e,
                build_dir.as_std_path(),
                format!("Failed to create build directory '{build_dir}'"),
            )
        })?;
    }

    // Determine the source root for computing relative module paths
    let src_dir = project_root.join("src");
    let source_root = if src_dir.exists() {
        Some(src_dir)
    } else {
        None
    };

    Ok(BuildEnvironment {
        source_files,
        project_root,
        full_manifest,
        layout,
        build_dir,
        source_root,
    })
}

/// Phase 4: Resolve transitive dependencies, check for native module collisions,
/// and determine whether native hex dependencies exist in the graph.
pub(crate) fn resolve_and_validate_dependencies(
    env: &Env,
    build_env: &BuildEnvironment,
    options: &beamtalk_core::CompilerOptions,
) -> Result<DependencyContext> {
    // ADR 0070 Phase 1: Resolve and compile dependencies when needed.
    // Uses staleness detection: no-op when lockfile is fresh and deps are compiled.
    // Otherwise resolves the full transitive graph in topological order.
    let resolved_deps = if build_env.pkg_manifest().is_some() {
        crate::commands::deps::ensure_deps_resolved(env, &build_env.project_root, options)?
    } else {
        Vec::new()
    };

    // ADR 0072 Phase 1: Check for native Erlang module name collisions across
    // packages before compilation. BEAM has a flat module namespace — only one
    // version of any module can be loaded, so duplicates must be caught early.
    if let Some(pkg) = build_env.pkg_manifest() {
        check_native_module_collisions(env, &build_env.project_root, &pkg.name, &resolved_deps)?;
    }

    // ADR 0072: Determine whether native hex deps exist (needed to choose
    // the compilation path later). The actual native compilation is deferred
    // until after Pass 1 so we can generate the beamtalk_classes.hrl header
    // that native .erl files can include.
    let has_native_deps = build_env
        .full_manifest
        .as_ref()
        .is_some_and(|m| !m.native_dependencies.is_empty())
        || resolved_deps
            .iter()
            .try_fold(false, |acc, dep| -> Result<bool> {
                let manifest_path = dep.root.join("beamtalk.toml");
                if !manifest_path.exists() {
                    return Ok(acc);
                }
                let m = manifest::parse_dependency_manifest_full(&manifest_path).wrap_err_with(
                    || format!("Failed to parse dependency manifest at {manifest_path}"),
                )?;
                Ok(acc || !m.native_dependencies.is_empty())
            })?;

    Ok(DependencyContext {
        resolved_deps,
        has_native_deps,
    })
}
