// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Dependency resolution for Beamtalk packages (ADR 0070 Phase 1).
//!
//! **DDD Context:** Build System
//!
//! This module handles fetching and resolving package dependencies declared in
//! `beamtalk.toml`. Phase 1 supports:
//! - **Path dependencies:** local filesystem paths (for monorepo/development)
//! - **Git dependencies:** clone repos, check out tag/branch/rev, resolve to exact SHA
//! - **Registry dependencies:** an exact version resolved through the registry
//!   index into a `(git url, tag)` pair, then fetched as a git dependency
//! - **Lockfile:** `beamtalk.lock` pins exact commit SHAs for reproducible builds
//! - **Topological ordering:** compile dependencies in correct order (leaves first)
//! - **Cycle detection:** clear error when circular dependencies are found
//! - **Single-version policy:** error when same package appears at different versions

#[cfg(test)]
mod choice_tests;
pub mod cli;
mod fit;
pub mod git;
pub mod graph;
pub mod lockfile;
pub mod outdated;
pub mod path;
pub(crate) mod pending_edit;
pub mod registry;
mod release_manifests;
#[cfg(test)]
mod shelf;
mod snapshot;
pub(crate) mod toolchain;
#[cfg(test)]
mod update_tests;
pub mod upgrade;
#[cfg(test)]
mod walker_differential_tests;

// Re-export commonly used items
pub(crate) use fit::is_new_series;
pub use path::collect_dep_ebin_paths;

use beamtalk_cli::env::Env;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr};
use std::collections::HashSet;
use std::time::SystemTime;
use tracing::{debug, info};

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::file_walker::collect_project_source_files;
use beamtalk_package::manifest;
use beamtalk_project::dependency_inputs;

/// Ensure dependencies are resolved and compiled, with staleness detection.
///
/// This implements the "Cargo model" from ADR 0070: build/test/repl
/// automatically fetch and compile dependencies when needed. When the
/// lockfile is fresh and all dependency ebin directories already contain
/// compiled `.beam` files, recompilation is skipped — only the class
/// module index is rebuilt from source (fast, no erlc).
///
/// Staleness triggers (any one causes full re-resolution + compilation):
/// - `beamtalk.toml` has dependencies but no lockfile exists and git deps are present
/// - `beamtalk.toml` was modified after the lockfile
/// - The transitive dependency graph changed shape since the last successful
///   resolve — e.g. an intermediate manifest swapped a dependency between a
///   git and a path source
/// - Any dependency's `_build/deps/{name}/ebin/` directory is missing or empty
///
/// Always returns `ResolvedDependency` structs with class module indexes
/// so that the caller can merge them for cross-package class resolution.
///
/// On every path (fresh, resolved, no dependencies) the `min-beamtalk` of the
/// project and its dependencies is checked against this toolchain
/// ([`toolchain`]).
pub fn ensure_deps_resolved(
    env: &Env,
    project_root: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
) -> Result<Vec<path::ResolvedDependency>> {
    let manifest_path = project_root.join("beamtalk.toml");
    if !manifest_path.exists() {
        return Ok(Vec::new());
    }

    // Resolution clones into `_build/deps/` and rewrites `beamtalk.lock`; hold
    // the project build lock (re-entrant under `build`) and read state under it.
    let _project_lock = crate::commands::dir_lock::lock_project_build(env, project_root)?;

    let parsed = manifest::parse_manifest_full(&manifest_path)?;
    if parsed.dependencies.is_empty() {
        graph::check_overrides_used(&parsed.overrides, |_| false)?;
        toolchain::check_on_disk(env, project_root, parsed.registry.as_ref())?;
        clean_all_stale_deps(project_root)?;
        return Ok(Vec::new());
    }

    let inputs = dependency_inputs::scan(project_root);
    let fresh = deps_are_fresh(env, project_root, &parsed, &dep_stamp_flags(options));
    // A workspace must not take up what is written from here on before a build
    // has finished it (BT-6888).
    if !(fresh && dependency_inputs::is_current(project_root, &inputs)) {
        dependency_inputs::mark_incomplete(project_root, &inputs)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to update the build record of '{project_root}'"))?;
    }
    let resolved = if fresh {
        info!("Dependencies are fresh, skipping compilation");
        toolchain::check_on_disk(env, project_root, parsed.registry.as_ref())?;
        collect_fresh_deps(project_root, &parsed)?
    } else {
        info!("Dependencies need resolution, resolving...");
        let resolved = graph::resolve_dependency_graph(env, project_root, options)?;
        // Record the graph we just resolved as the baseline the next build's
        // structural freshness check compares against. Discovery is
        // re-run *after* resolution so every git/registry checkout and every
        // transitive manifest is on disk and the recorded graph is complete.
        record_dep_graph_snapshot(project_root, &parsed);
        // Also when the build then fails: what was compiled stays (BT-6957).
        dependency_inputs::record_resolved(project_root, &inputs)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to update the build record of '{project_root}'"))?;
        resolved
    };

    clean_stale_deps(project_root, &resolved)?;
    // Not a part of compiling a dependency: a changed README compiles nothing.
    for dep in &resolved {
        crate::commands::package_readme::update_package_readme(
            project_root,
            &dep.root,
            &dep.ebin_path,
        )?;
    }

    Ok(resolved)
}

/// The build-mode flags that reach dependency compiles
/// (`dependency_compile_options` clones them from the downstream build), and so
/// belong in each dependency's provenance stamp (BT-5133).
pub(crate) fn dep_stamp_flags(options: &beamtalk_core::CompilerOptions) -> String {
    crate::commands::build_stamp::build_flags(
        options.stdlib_mode,
        options.allow_primitives,
        options.optimize_beam,
    )
}

/// Remove stale dependency directories from `_build/deps/`.
///
/// Compares the expected set of dependency names derived from `resolved_deps`
/// against directories that exist on disk under `_build/deps/`. Any directory
/// not in the expected set is treated as stale and is deleted to prevent its
/// `.beam` files from polluting code paths and type specs.
///
/// This is a no-op only when `_build/deps/` does not exist. If the expected
/// set is empty, all dependency directories under `_build/deps/` are
/// considered stale and deleted.
pub fn clean_stale_deps(
    project_root: &Utf8Path,
    resolved_deps: &[path::ResolvedDependency],
) -> Result<()> {
    let layout = BuildLayout::new(project_root);
    let deps_dir = layout.deps_dir();

    if !deps_dir.exists() {
        return Ok(());
    }

    let expected: std::collections::HashSet<&str> =
        resolved_deps.iter().map(|d| d.name.as_str()).collect();

    let entries = std::fs::read_dir(&deps_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read deps directory '{deps_dir}'"))?;

    for entry in entries {
        let entry = entry.into_diagnostic()?;
        let path = entry.path();

        let Some(dir_name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };

        if !path.is_dir() {
            continue;
        }

        if !expected.contains(dir_name) {
            info!(dep = %dir_name, "Removing stale dependency directory");
            std::fs::remove_dir_all(&path)
                .into_diagnostic()
                .wrap_err_with(|| {
                    format!(
                        "Failed to remove stale dependency directory '{}'",
                        path.display()
                    )
                })?;
        }
    }

    Ok(())
}

/// Remove stale dependency directories when no dependencies are declared.
///
/// When a project's `beamtalk.toml` has no `[dependencies]` section, any
/// existing `_build/deps/` contents are entirely stale.
/// This is called from the empty-dependencies early-return path in
/// `ensure_deps_resolved`.
pub fn clean_all_stale_deps(project_root: &Utf8Path) -> Result<()> {
    clean_stale_deps(project_root, &[])
}

/// A discovered dependency root (direct or transitive) for freshness checking.
struct DiscoveredDep {
    name: String,
    root: Utf8PathBuf,
    is_direct: bool,
    /// Whether this is a path dep (true) or git dep (false).
    is_path_dep: bool,
    /// For transitive deps, the chain of intermediate dep names.
    via_chain: Vec<String>,
    /// How this dependency was declared by its immediate parent manifest
    /// (path / git / registry, with the declared version or reference).
    ///
    /// Carried so freshness checks (`deps_are_fresh`'s `has_locked_deps` and
    /// `locked_deps_match`) can compare the *declared* spec against the
    /// lockfile for every dependency in the transitive graph, not just the
    /// root manifest's `[dependencies]` — a monorepo's root
    /// commonly declares only a path dependency, with the git/registry dep
    /// whose version actually matters appearing several levels down.
    source: beamtalk_core::compilation::DependencySource,
    /// Whether `source` is from the project's `[overrides]`.
    overridden: bool,
    /// Everyone who names this dependency, `source`'s manifest first.
    named_by: Vec<beamtalk_project::dependency_graph::NamedBy>,
    /// Names of this dependency's own direct dependencies, from its
    /// `beamtalk.toml` — the edges [`collect_fresh_deps`] orders the graph by.
    deps: Vec<String>,
}

/// Recursively discover all dependency names and roots by walking manifests.
///
/// Returns all deps (direct + transitive) without compilation or ebin checks.
/// Used by both `deps_are_fresh` and `collect_fresh_deps` to handle the full
/// transitive graph rather than just direct deps.
///
/// Note: this is the shared breadth-first walk
/// ([`beamtalk_project::dependency_graph::walk_dependencies`]) with the CLI's
/// policy — the same walk the offline scan used by MCP `lint` /
/// `diagnostic_summary` and the LSP runs, so the two cannot drift. The
/// fetching, cycle-checking resolution in `graph.rs` stays a separate
/// depth-first walk (see its module docs).
fn discover_all_dep_roots(
    project_root: &Utf8Path,
    manifest: &manifest::ParsedManifest,
) -> Result<Vec<DiscoveredDep>> {
    use beamtalk_core::compilation::DependencySource;
    use beamtalk_project::dependency_graph::{WalkPolicy, walk_dependencies};

    /// The CLI's policy over the shared walk: a non-UTF-8 path is an error, and
    /// a missing checkout is still reported (with no dependencies of its own).
    struct CliPolicy;

    impl WalkPolicy for CliPolicy {
        type Error = miette::Report;

        fn non_utf8_path(
            &mut self,
            name: &str,
            path: &std::path::Path,
        ) -> std::result::Result<(), Self::Error> {
            Err(miette::miette!(
                "Dependency '{name}': {}",
                beamtalk_process::utf8_path::not_utf8(path)
            ))
        }

        fn skip_missing_checkout(&self) -> bool {
            false
        }

        fn read_dependencies(
            &mut self,
            name: &str,
            root: &Utf8Path,
        ) -> Option<beamtalk_core::compilation::DependencyMap> {
            match manifest::parse_dependency_manifest_full(&root.join("beamtalk.toml")) {
                Ok(parsed) => Some(parsed.dependencies),
                Err(e) => {
                    // Not silent (BT-5133): its transitive edges are lost.
                    tracing::warn!(dep = %name, error = %e, "Dependency manifest unreadable; its dependencies are unknown");
                    None
                }
            }
        }
    }

    let layout = BuildLayout::new(project_root);
    let outcome = walk_dependencies(
        project_root,
        manifest.dependencies.clone(),
        &layout.deps_dir(),
        &mut CliPolicy,
    )?;

    Ok(outcome
        .dependencies
        .into_iter()
        .map(|dep| DiscoveredDep {
            is_path_dep: matches!(dep.source, DependencySource::Path { .. }),
            deps: dep
                .own_dependencies
                .map(|own| own.keys().cloned().collect())
                .unwrap_or_default(),
            name: dep.name,
            root: dep.root,
            is_direct: dep.is_direct,
            via_chain: dep.via_chain,
            source: dep.source,
            overridden: dep.overridden,
            named_by: dep.named_by,
        })
        .collect())
}

/// Collect `ResolvedDependency` structs for already-compiled dependencies.
///
/// Rebuilds the class module index from each dependency's source files
/// without recompiling. This is the fast path for the "deps are fresh" case.
/// Discovers the full transitive graph so that transitive deps are not lost.
///
/// Dependencies are visited in the compile order of the graph compile
/// ([`beamtalk_core::compilation::dep_order::topological_order`]) and each is indexed against
/// the dependencies before it that it reaches in the graph
/// ([`path::with_dependency_closure`], BT-4375), exactly as
/// `compile_dependency_at` does, so the exported (flattened) `class_infos` are
/// identical to a cold build's (BT-3684).
fn collect_fresh_deps(
    project_root: &Utf8Path,
    parsed: &manifest::ParsedManifest,
) -> Result<Vec<path::ResolvedDependency>> {
    let all_deps = discover_all_dep_roots(project_root, parsed)?;
    let dependencies = all_deps
        .iter()
        .map(|dep| (dep.name.clone(), dep.deps.clone()))
        .collect();
    let compile_order = beamtalk_core::compilation::dep_order::topological_order(
        &dependencies,
        &parsed.package.name,
    )?;
    let mut resolved: Vec<path::ResolvedDependency> = Vec::new();

    for name in compile_order {
        let Some(dep) = all_deps.iter().find(|dep| dep.name == name) else {
            continue;
        };
        let mut fresh =
            path::with_dependency_closure(&mut resolved, &dependencies, &dep.name, |prior| {
                path::index_compiled_dependency(project_root, &dep.root, &dep.name, prior)
            })?;
        fresh.is_direct = dep.is_direct;
        fresh.via_chain.clone_from(&dep.via_chain);

        debug!(
            dep = %dep.name,
            classes = fresh.class_module_index.len(),
            is_direct = dep.is_direct,
            "Loaded fresh dependency class index"
        );

        resolved.push(fresh);
    }

    Ok(resolved)
}

/// The version to use of `dep`, or `None` when those who name it do not all name it from the registry and in one compatible series: resolving
/// again then says what is wrong.
fn chosen_version(dep: &DiscoveredDep) -> Option<&str> {
    use beamtalk_core::compilation::DependencySource;

    if let (true, DependencySource::Registry { version }) = (dep.overridden, &dep.source) {
        return Some(version);
    }
    let versions: Vec<&str> = dep
        .named_by
        .iter()
        .map(|by| match &by.source {
            DependencySource::Registry { version } => Some(version.as_str()),
            _ => None,
        })
        .collect::<Option<_>>()?;
    let highest = fit::highest(versions.iter().copied())?;
    versions
        .iter()
        .all(|version| fit::series(version) == fit::series(highest))
        .then_some(highest)
}

/// Check that every git/registry dependency discovered anywhere in the
/// transitive graph — not just the root manifest's `[dependencies]` — still
/// matches what the lockfile actually pinned.
///
/// For a registry dep this means the locked version is still the highest one
/// that a manifest names, and the registry (`BEAMTALK_REGISTRY`, or a
/// `[registry] url` edit) is still the same. For a plain git dep it means the locked URL and
/// reference (tag/branch/rev) still match.
///
/// A version or tag bump must force re-resolution even when it's declared by
/// an *intermediate* path dependency's own manifest several levels below the
/// root — e.g. the root declares only `utils = { path = "../utils" }`
/// and `utils/beamtalk.toml` bumps `yaml` from `"0.2.1"` to `"0.3.0"`. Mtime
/// comparisons can miss this (edits landing within the same timestamp
/// granularity, or an intermediate dep's own ebin mtime happening to still
/// look current), so this is a deterministic field comparison against the
/// lockfile instead — the same technique used for registry switches,
/// generalized to the whole transitive graph and to plain git deps too.
fn locked_deps_match(
    env: &Env,
    project_root: &Utf8Path,
    all_deps: &[DiscoveredDep],
    root_manifest: &manifest::ParsedManifest,
) -> bool {
    use beamtalk_core::compilation::DependencySource;

    let requested: Vec<&DiscoveredDep> = all_deps
        .iter()
        .filter(|dep| {
            matches!(
                dep.source,
                DependencySource::Git { .. } | DependencySource::Registry { .. }
            )
        })
        .collect();

    if requested.is_empty() {
        return true;
    }

    let lock = match lockfile::Lockfile::read(project_root) {
        Ok(Some(lock)) => lock,
        Ok(None) => {
            debug!("Lockfile missing for git/registry deps — deps are stale");
            return false;
        }
        Err(e) => {
            debug!(error = %e, "Failed to read lockfile — deps are stale");
            return false;
        }
    };

    // The registry is a property of the whole project being built — the
    // root manifest's `[registry]` governs every registry dependency in the
    // graph, direct or transitive, because a dependency cannot redirect
    // resolution to a registry of its own (see graph.rs's
    // `DiscoveryContext::registry_location`). So it's resolved once here
    // rather than per dependency.
    let current_registry = registry::registry_identity(env, root_manifest.registry.as_ref());

    let layout = BuildLayout::new(project_root);

    for dep in requested {
        // The lock pins a commit, not just a (url, reference) request. A
        // lockfile whose `sha` changed while the tag/branch text did not (a
        // teammate ran `deps update` and committed it) must invalidate the
        // existing checkout, so require its HEAD to equal the locked SHA. A
        // missing or unreadable checkout counts as stale too.
        if let Some(entry) = lock.get(&dep.name)
            && !git::verify_checkout(
                &dep.name,
                &layout.dep_checkout_dir(&dep.name),
                &entry.resolved_sha,
            )
        {
            debug!(
                dep = %dep.name,
                locked_sha = %entry.resolved_sha,
                "Checkout HEAD differs from locked commit — deps are stale"
            );
            return false;
        }
        match &dep.source {
            // The locked version has to be the one that a resolve would choose.
            DependencySource::Registry { .. } => match lock.get(&dep.name) {
                Some(entry)
                    if entry.registry_version.as_ref().is_some_and(|rv| {
                        chosen_version(dep) == Some(rv.version.as_str())
                            && rv.registry.as_deref() == Some(current_registry.as_str())
                    }) => {}
                Some(_) => {
                    debug!(
                        dep = %dep.name,
                        "Registry dep version or registry differs from lockfile — deps are stale"
                    );
                    return false;
                }
                None => {
                    debug!(dep = %dep.name, "Registry dep not in lockfile — deps are stale");
                    return false;
                }
            },
            DependencySource::Git { url, reference } => match lock.get(&dep.name) {
                Some(entry) if &entry.url == url && &entry.reference == reference => {}
                Some(_) => {
                    debug!(
                        dep = %dep.name,
                        "Git dep url or reference differs from lockfile — deps are stale"
                    );
                    return false;
                }
                None => {
                    debug!(dep = %dep.name, "Git dep not in lockfile — deps are stale");
                    return false;
                }
            },
            DependencySource::Path { .. } => {
                unreachable!("filtered to Git/Registry sources above")
            }
        }
    }

    true
}

/// Check whether all dependencies (direct and transitive) are already
/// resolved and compiled.
///
/// Returns `true` (fresh) when:
/// 1. All dependency ebin directories exist under `_build/deps/{name}/ebin/`
/// 2. The lockfile exists and is newer than `beamtalk.toml` (for git and
///    registry deps anywhere in the transitive graph), OR there are only
///    path dependencies (which don't use a lockfile)
/// 3. Every git/registry dep's locked version or reference still matches
///    what its declaring manifest (root or transitive) currently requests
/// 4. The transitive graph's shape (names, declaring chains, declared
///    sources) still matches the snapshot recorded by the last successful
///    resolve — see [`snapshot`]
fn deps_are_fresh(
    env: &Env,
    project_root: &Utf8Path,
    manifest: &manifest::ParsedManifest,
    flags: &str,
) -> bool {
    use beamtalk_core::compilation::DependencySource;

    // Discover the full transitive graph up front: both the lockfile
    // requirement below and the version/reference-match check need to see
    // every git/registry dep in the graph, not just the root manifest's
    // `[dependencies]` — a monorepo's root commonly declares only a path
    // dependency, with the git/registry dep whose version actually matters
    // declared several levels down. If discovery itself fails
    // (e.g. non-UTF-8 path), treat as stale.
    let all_deps = match discover_all_dep_roots(project_root, manifest) {
        Ok(deps) => deps,
        Err(e) => {
            debug!(error = %e, "Failed to discover dep roots — deps are stale");
            return false;
        }
    };

    // The resolve says what is wrong with an override that nothing uses.
    if graph::check_overrides_used(&manifest.overrides, |name| {
        all_deps.iter().any(|dep| dep.name == name)
    })
    .is_err()
    {
        return false;
    }

    // Structural check: compare the graph's *shape* — every dep's
    // name, declaring chain, and declared source — against what the last
    // successful resolve recorded. This is the only check that notices a
    // dependency's source type swapping (a git dep becoming a path dep of the
    // same name, or vice versa) in an intermediate manifest: the root mtime
    // guard stays silent, `locked_deps_match` no longer sees the dep as
    // git/registry, and the stale `ebin/` from the old source is still sitting
    // at the same path, so every value-based check below is satisfied.
    if let snapshot::SnapshotStatus::Stale(reason) = snapshot::check(project_root, &all_deps) {
        debug!(%reason, "Dependency graph changed since last resolve — deps are stale");
        return false;
    }

    // Registry deps resolve into git checkouts and are pinned in the lockfile
    // just like git deps, so they carry the same lockfile requirement —
    // whether declared directly by the root or by a path dependency several
    // levels down.
    let has_locked_deps = all_deps.iter().any(|dep| {
        matches!(
            dep.source,
            DependencySource::Git { .. } | DependencySource::Registry { .. }
        )
    });

    // Check lockfile freshness for git/registry deps
    if has_locked_deps {
        let lockfile_path = project_root.join(lockfile::LOCKFILE_NAME);
        if !lockfile_path.exists() {
            debug!("Lockfile missing but git/registry deps present — deps are stale");
            return false;
        }

        // Compare modification times: if beamtalk.toml is newer than lockfile, stale
        let manifest_path = project_root.join("beamtalk.toml");
        if let (Ok(manifest_meta), Ok(lock_meta)) = (
            std::fs::metadata(&manifest_path),
            std::fs::metadata(&lockfile_path),
        ) && let (Ok(manifest_mtime), Ok(lock_mtime)) =
            (manifest_meta.modified(), lock_meta.modified())
            && manifest_mtime > lock_mtime
        {
            debug!("beamtalk.toml is newer than lockfile — deps are stale");
            return false;
        }

        // The mtime check above only looks at the root manifest, and even
        // there can miss an edit that lands within the same timestamp
        // granularity — so compare every discovered git/registry dep's
        // declared version or reference against what is actually locked,
        // wherever in the transitive graph it was declared.
        if !locked_deps_match(env, project_root, &all_deps, manifest) {
            return false;
        }
    }

    let inputs = dependency_inputs::scan(project_root);
    for dep in &all_deps {
        if let Err(reason) = check_output(project_root, dep, &inputs, flags) {
            debug!(dep = %dep.name, %reason, "Dependency must be compiled — deps are stale");
            return false;
        }
    }

    true
}

/// Whether the compiled output of `dep` is there, comes from this toolchain with
/// these `flags`, and is not older than what it was compiled from; the error is
/// why not. `inputs` is what is on disk now.
fn check_output(
    project_root: &Utf8Path,
    dep: &DiscoveredDep,
    inputs: &dependency_inputs::DependencyInputs,
    flags: &str,
) -> std::result::Result<(), String> {
    let layout = BuildLayout::new(project_root);
    let ebin_dir = layout.dep_ebin_dir(&dep.name);
    if !ebin_dir.exists() {
        return Err("its ebin directory is missing".to_string());
    }

    let stamp_path = layout.dep_stamp_path(&dep.name);
    let Some(built_at) = last_built(&dep.root, &ebin_dir, &stamp_path) else {
        return Err("it has no compiled output".to_string());
    };

    // ADR 0098 Phase 2: provenance gate. A dependency compiled by a different
    // toolchain (a missing/corrupt/version-mismatched stamp) must be rebuilt,
    // not reused — this is the beamtalk-http stale-`_build` fix, and it also
    // treats pre-stamp deps as stale exactly once on the first build after
    // this ships. mtime cannot detect a toolchain change.
    if let crate::commands::build_stamp::StampStatus::Stale(reason) =
        crate::commands::build_stamp::read_stamp_status_with_flags(
            &stamp_path,
            crate::commands::build_stamp::current_otp_version(),
            flags,
        )
    {
        return Err(format!("its provenance differs: {reason}"));
    }

    // Check if the dep's beamtalk.toml is newer than compiled output.
    // This catches transitive manifest changes (e.g., a dep changing its
    // own git dep to a new tag) that wouldn't be caught by root mtime checks.
    let dep_manifest = dep.root.join("beamtalk.toml");
    if modified(&dep_manifest).is_some_and(|edited| edited > built_at) {
        return Err(format!("{dep_manifest} is newer than its compiled output"));
    }

    // For path deps, check if source files are newer than compiled output.
    // Git deps don't need mtime checking — the lockfile handles freshness.
    if dep.is_path_dep && source_newer_than(&dep.root, built_at) {
        return Err("a source is newer than its compiled output".to_string());
    }

    // What a modification time does not show: a source that was removed, or
    // replaced by an older file (BT-6888), and any change in `priv/`, which
    // is copied when the dependency is compiled (BT-6957).
    if dep.is_path_dep && dependency_inputs::sources_changed(project_root, inputs, &dep.name) {
        return Err("it has other sources than its last build".to_string());
    }

    Ok(())
}

/// The dependencies whose compiled output is what compiling them again would
/// give, when the graph as a whole is not fresh (BT-7365): the same package from
/// the same source with the same files as when it was last built, and every
/// dependency below it as well, since a package is compiled against those.
///
/// To be asked when everything is on disk. Without a record of the last build
/// there are none.
fn still_built(
    project_root: &Utf8Path,
    manifest: &manifest::ParsedManifest,
    options: &beamtalk_core::CompilerOptions,
) -> HashSet<String> {
    let Ok(all_deps) = discover_all_dep_roots(project_root, manifest) else {
        return HashSet::new();
    };
    let inputs = dependency_inputs::scan(project_root);
    let flags = dep_stamp_flags(options);
    let declared_as_before = snapshot::unchanged(project_root, &all_deps);
    let same_files = dependency_inputs::with_recorded_files(project_root, &inputs);
    let mut stale: HashSet<&str> = all_deps
        .iter()
        .filter(|dep| {
            !(declared_as_before.contains(&dep.name)
                && same_files.contains(&dep.name)
                && check_output(project_root, dep, &inputs, &flags).is_ok())
        })
        .map(|dep| dep.name.as_str())
        .collect();
    // What is above a stale one is stale too.
    loop {
        let above: Vec<&str> = all_deps
            .iter()
            .filter(|dep| !stale.contains(dep.name.as_str()))
            .filter(|dep| dep.deps.iter().any(|below| stale.contains(below.as_str())))
            .map(|dep| dep.name.as_str())
            .collect();
        if above.is_empty() {
            break;
        }
        stale.extend(above);
    }
    all_deps
        .iter()
        .filter(|dep| !stale.contains(dep.name.as_str()))
        .map(|dep| dep.name.clone())
        .collect()
}

/// Record the just-resolved dependency graph so the next build's structural
/// freshness check has a baseline to compare against.
///
/// Best-effort by design: discovery or writing failing here must not fail a
/// build that has already resolved and compiled successfully. A missing
/// snapshot simply makes the next `deps_are_fresh` return `false`, which
/// re-resolves and tries again.
fn record_dep_graph_snapshot(project_root: &Utf8Path, manifest: &manifest::ParsedManifest) {
    match discover_all_dep_roots(project_root, manifest) {
        Ok(all_deps) => snapshot::write(project_root, &all_deps),
        Err(e) => {
            debug!(error = %e, "Failed to discover dep roots — dependency-graph snapshot not recorded");
        }
    }
}

/// When the dependency at `dep_root` was last compiled: the time of its oldest
/// `.beam` file (conservative: a source newer than any of them is a reason to
/// compile again). One without sources has no `.beam` file, so for that it is
/// the time of the stamp that every compile writes (BT-7027). `None` if it was
/// not compiled, or if it has sources but no `.beam` file.
fn last_built(dep_root: &Utf8Path, ebin_dir: &Utf8Path, stamp: &Utf8Path) -> Option<SystemTime> {
    let oldest_beam = std::fs::read_dir(ebin_dir)
        .into_iter()
        .flatten()
        .filter_map(std::result::Result::ok)
        .filter(|e| e.path().extension().is_some_and(|ext| ext == "beam"))
        .filter_map(|e| e.metadata().ok()?.modified().ok())
        .min();
    oldest_beam.or_else(|| {
        let sources = collect_project_source_files(dep_root).ok()?;
        sources.is_empty().then(|| modified(stamp)).flatten()
    })
}

/// Whether a `.bt` source of the package at `dep_root` was modified after
/// `built_at`.
fn source_newer_than(dep_root: &Utf8Path, built_at: SystemTime) -> bool {
    collect_project_source_files(dep_root)
        .unwrap_or_default()
        .iter()
        .filter_map(|source| modified(source))
        .any(|edited| edited > built_at)
}

fn modified(path: &Utf8Path) -> Option<SystemTime> {
    std::fs::metadata(path).ok()?.modified().ok()
}

/// Shared test fixture helpers for all `deps` sub-module tests.
///
/// Accessible from child modules (`path`, `graph`, …) via
/// `use super::super::test_support::*`.
#[cfg(test)]
pub(crate) mod test_support {
    use std::fs;

    /// Write a minimal `beamtalk.toml` into `dir`.
    pub fn write_manifest(dir: &std::path::Path, name: &str, version: &str, deps: &str) {
        let content = format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n\n{deps}");
        fs::write(dir.join("beamtalk.toml"), content).unwrap();
    }

    /// The `HEAD` commit SHA of the git repository at `dir`.
    pub fn get_git_sha(dir: &std::path::Path) -> String {
        let output = std::process::Command::new("git")
            .args(["rev-parse", "HEAD"])
            .current_dir(dir)
            .output()
            .unwrap();
        String::from_utf8_lossy(&output.stdout).trim().to_string()
    }

    /// Create `dir/src/<filename>` with the given content.
    pub fn write_source(dir: &std::path::Path, filename: &str, content: &str) {
        let src_dir = dir.join("src");
        fs::create_dir_all(&src_dir).unwrap();
        fs::write(src_dir.join(filename), content).unwrap();
    }

    /// Writes `<root>/consumer/` (with `consumer_files` under `src/`, and
    /// `consumer_manifest_extra` appended to its manifest) depending on a path
    /// dependency `<root>/producer/` (with `producer_files` under `src/`).
    /// Fakes the producer's compiled state so `ensure_deps_resolved` takes
    /// the fresh, no-compile path (`collect_fresh_deps` →
    /// `build_dep_class_index`) — fast, and needs no Erlang toolchain.
    /// Returns the consumer root.
    pub fn consumer_with_fresh_path_dependency(
        root: &camino::Utf8Path,
        producer_files: &[(&str, &str)],
        consumer_manifest_extra: &str,
        consumer_files: &[(&str, &str)],
    ) -> camino::Utf8PathBuf {
        let producer = root.join("producer");
        fs::create_dir_all(&producer).unwrap();
        write_manifest(producer.as_std_path(), "producer", "0.1.0", "");
        for (name, content) in producer_files {
            write_source(producer.as_std_path(), name, content);
        }

        let consumer = root.join("consumer");
        fs::create_dir_all(&consumer).unwrap();
        write_manifest(
            consumer.as_std_path(),
            "consumer",
            "0.1.0",
            &format!(
                "[dependencies]\nproducer = {{ path = \"../producer\" }}\n\n{consumer_manifest_extra}"
            ),
        );
        for (name, content) in consumer_files {
            write_source(consumer.as_std_path(), name, content);
        }

        let layout = beamtalk_core::build_layout::BuildLayout::new(&consumer);
        let ebin_dir = layout.dep_ebin_dir("producer");
        fs::create_dir_all(&ebin_dir).unwrap();
        for (name, _) in producer_files {
            let stem = name.trim_end_matches(".bt");
            fs::write(ebin_dir.join(format!("bt@producer@{stem}.beam")), b"BEAM").unwrap();
        }
        crate::commands::build_stamp::write_stamp(
            &layout.dep_stamp_path("producer"),
            crate::commands::build_stamp::current_otp_version(),
        );
        consumer
    }
}

#[cfg(test)]
mod tests {
    use super::test_support::*;
    use super::*;
    use std::collections::BTreeMap;
    use std::collections::HashMap;
    use std::fs;
    use tempfile::TempDir;

    /// `deps_are_fresh` with the dependency-graph snapshot pre-seeded
    /// from the graph currently on disk — i.e. as if the last successful
    /// resolve had produced exactly this graph.
    ///
    /// Every freshness test other than the structural ones below is about a
    /// *value* changing (an mtime, a locked version, a provenance stamp) while
    /// the graph's shape stays put, so seeding the snapshot keeps those
    /// assertions testing what they name rather than passing vacuously on a
    /// missing snapshot.
    fn deps_are_fresh_with_snapshot(
        env: &Env,
        root: &camino::Utf8Path,
        parsed: &manifest::ParsedManifest,
    ) -> bool {
        record_dep_graph_snapshot(root, parsed);
        deps_are_fresh(env, root, parsed, "")
    }

    fn create_dep_ebin_with_beam(project_root: &std::path::Path, dep_name: &str) {
        let root_utf8 = camino::Utf8PathBuf::from_path_buf(project_root.to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root_utf8);
        let ebin_dir = layout.dep_ebin_dir(dep_name);
        fs::create_dir_all(&ebin_dir).unwrap();
        // Create a fake .beam file
        fs::write(ebin_dir.join(format!("bt@{dep_name}@helper.beam")), b"BEAM").unwrap();
        // Git/registry freshness compares the checkout HEAD to the locked SHA.
        init_checkout_repo(project_root, dep_name);
        // ADR 0098 Phase 2: a compiled dep carries a current-toolchain provenance
        // stamp, mirroring a real build, so the freshness check treats it as fresh.
        crate::commands::build_stamp::write_stamp(
            &layout.dep_stamp_path(dep_name),
            crate::commands::build_stamp::current_otp_version(),
        );
    }

    /// Turn `_build/deps/<name>` into a real git repo whose HEAD is
    /// `e6be664b…` (an empty commit with a pinned author/date), so
    /// the freshness check's locked-commit comparison has something to read.
    fn init_checkout_repo(project_root: &std::path::Path, dep_name: &str) -> String {
        let root_utf8 = camino::Utf8PathBuf::from_path_buf(project_root.to_path_buf()).unwrap();
        let checkout = BuildLayout::new(&root_utf8).dep_checkout_dir(dep_name);
        fs::create_dir_all(&checkout).unwrap();
        let run = |args: &[&str]| {
            let out = std::process::Command::new("git")
                .args(args)
                .current_dir(&checkout)
                .env("GIT_AUTHOR_NAME", "t")
                .env("GIT_AUTHOR_EMAIL", "t@t")
                .env("GIT_COMMITTER_NAME", "t")
                .env("GIT_COMMITTER_EMAIL", "t@t")
                .env("GIT_AUTHOR_DATE", "2026-01-01T00:00:00Z")
                .env("GIT_COMMITTER_DATE", "2026-01-01T00:00:00Z")
                .output()
                .unwrap();
            assert!(out.status.success(), "git {args:?}: {out:?}");
            String::from_utf8_lossy(&out.stdout).trim().to_string()
        };
        run(&["init", "-q"]);
        run(&[
            "-c",
            "commit.gpgsign=false",
            "commit",
            "-q",
            "--allow-empty",
            "-m",
            "init",
        ]);
        run(&["rev-parse", "HEAD"])
    }

    #[test]
    fn test_ensure_deps_no_manifest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = ensure_deps_resolved(env, &root, &options).unwrap();
        assert!(result.is_empty());
    }

    #[test]
    fn test_ensure_deps_no_dependencies() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        write_manifest(temp.path(), "my_app", "0.1.0", "");
        let options = beamtalk_core::CompilerOptions::default();

        let result = ensure_deps_resolved(env, &root, &options).unwrap();
        assert!(result.is_empty());
    }

    #[test]
    fn test_deps_fresh_with_compiled_path_dep() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dep directory with manifest and source
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );

        // Create compiled ebin
        create_dep_ebin_with_beam(temp.path(), "utils");

        // Create main manifest with path dep
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        // Path deps with compiled ebin should be fresh
        assert!(deps_are_fresh_with_snapshot(env, &root, &parsed));
    }

    #[test]
    fn test_deps_stale_when_build_flags_differ_from_dep_stamp() {
        let env = &beamtalk_cli::env::Env::from_process();
        // BT-5133: flags reach dependency compiles, so a dependency built
        // without `--allow-primitives` is stale for a build that passes it.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );
        create_dep_ebin_with_beam(temp.path(), "utils");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        record_dep_graph_snapshot(&root, &parsed);
        assert!(deps_are_fresh(env, &root, &parsed, ""));
        assert!(!deps_are_fresh(env, &root, &parsed, "allow-primitives"));
    }

    #[test]
    fn test_deps_stale_when_dep_stamp_version_mismatch() {
        let env = &beamtalk_cli::env::Env::from_process();
        // ADR 0098 Phase 2: a dep compiled by a different toolchain (here, a
        // forged older `beamtalk_version` in the stamp) must be treated as stale
        // even though its ebin/.beam and mtimes look fine — the beamtalk-http fix.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );

        // Compiled ebin + a current-toolchain stamp → fresh.
        create_dep_ebin_with_beam(temp.path(), "utils");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "should start fresh"
        );

        // Forge an older-toolchain stamp: same shape, different version.
        let layout = BuildLayout::new(&root);
        let stamp = layout.dep_stamp_path("utils");
        fs::write(
            &stamp,
            r#"{"schema":1,"beamtalk_version":"0.0.0-ancient","otp_release":null,"built_at":"2026-01-01T00:00:00Z"}"#,
        )
        .unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "dep with a mismatched-version stamp should be stale (rebuild, not reuse)"
        );
    }

    #[test]
    fn test_deps_stale_missing_ebin() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dep directory
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");

        // Create main manifest with path dep — no ebin dir
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        assert!(!deps_are_fresh_with_snapshot(env, &root, &parsed));
    }

    #[test]
    fn test_deps_stale_empty_ebin() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dep directory
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");

        // Create ebin dir but no .beam files
        let test_layout = BuildLayout::new(&root);
        let ebin_dir = test_layout.dep_ebin_dir("utils");
        fs::create_dir_all(&ebin_dir).unwrap();

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        assert!(!deps_are_fresh_with_snapshot(env, &root, &parsed));
    }

    #[test]
    fn test_deps_stale_git_no_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create compiled ebin for git dep
        create_dep_ebin_with_beam(temp.path(), "json");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\njson = { git = \"https://example.com/json\", tag = \"v1.0\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        // Git deps without lockfile should be stale
        assert!(!deps_are_fresh_with_snapshot(env, &root, &parsed));
    }

    #[test]
    fn test_deps_stale_path_source_newer_than_ebin() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dep directory with manifest
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");

        // Create compiled ebin FIRST (older mtime)
        create_dep_ebin_with_beam(temp.path(), "utils");

        // Small delay to ensure mtime differs
        std::thread::sleep(std::time::Duration::from_millis(50));

        // Then create source file (newer mtime)
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hello\"\n",
        );

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        // Source is newer than beam → stale
        assert!(!deps_are_fresh_with_snapshot(env, &root, &parsed));
    }

    #[test]
    fn test_collect_fresh_deps_returns_class_index() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dep with source
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );

        // Create compiled ebin
        create_dep_ebin_with_beam(temp.path(), "utils");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        let result = collect_fresh_deps(&root, &parsed).unwrap();
        assert_eq!(result.len(), 1);
        assert_eq!(result[0].name, "utils");
        assert!(
            result[0].class_module_index.contains_key("Helper"),
            "Should contain Helper class in index: {:?}",
            result[0].class_module_index
        );
        assert_eq!(
            result[0].class_module_index.get("Helper").unwrap(),
            "bt@utils@helper"
        );
    }

    /// BT-3678: the fresh-deps fast path exports a dependency's class with the
    /// provided methods of a trait declared in the dependency's own
    /// dependency, although that dependency is discovered after it.
    #[test]
    fn test_collect_fresh_deps_flattens_transitive_dep_trait() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let a_dir = temp.path().join("pkg_a");
        fs::create_dir_all(&a_dir).unwrap();
        write_manifest(&a_dir, "pkg_a", "0.1.0", "");
        write_source(
            &a_dir,
            "retryable.bt",
            "Protocol define: Retryable\n  name -> String\n\n  retryTag -> String => self name\n",
        );
        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&b_dir).unwrap();
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            "[dependencies]\npkg_a = { path = \"../pkg_a\" }",
        );
        write_source(
            &b_dir,
            "widget.bt",
            "Object subclass: Widget\n  uses: pkg_a@Retryable\n  name -> String => \"w\"\n",
        );
        create_dep_ebin_with_beam(temp.path(), "pkg_a");
        create_dep_ebin_with_beam(temp.path(), "pkg_b");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\npkg_b = { path = \"pkg_b\" }",
        );
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        let result = collect_fresh_deps(&root, &parsed).unwrap();
        let b = result.iter().find(|d| d.name == "pkg_b").unwrap();
        let widget = b.class_infos.iter().find(|c| c.name == "Widget").unwrap();
        assert!(
            widget.methods.iter().any(|m| m.selector == "retryTag"),
            "Widget must carry pkg_a's provided `retryTag`: {:?}",
            widget
                .methods
                .iter()
                .map(|m| &m.selector)
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn test_deps_stale_transitive_ebin_missing() {
        let env = &beamtalk_cli::env::Env::from_process();
        // my_app -> utils -> shared
        // utils ebin exists, shared ebin is missing → should be stale
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create shared (leaf dep)
        let shared_dir = temp.path().join("shared");
        fs::create_dir_all(&shared_dir).unwrap();
        write_manifest(&shared_dir, "shared", "0.1.0", "");

        // Create utils (depends on shared)
        let utils_dir = temp.path().join("utils");
        fs::create_dir_all(&utils_dir).unwrap();
        write_manifest(
            &utils_dir,
            "utils",
            "0.1.0",
            "[dependencies]\nshared = { path = \"../shared\" }",
        );

        // Create compiled ebin for utils (direct dep) but NOT for shared (transitive)
        create_dep_ebin_with_beam(temp.path(), "utils");

        // Create main manifest
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        // Should be stale because transitive dep "shared" has no ebin
        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Should detect missing transitive dep ebin as stale"
        );
    }

    #[test]
    fn test_collect_fresh_deps_includes_transitive() {
        // my_app -> utils -> shared
        // Both compiled — collect_fresh_deps should return both
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create shared (leaf dep) with source
        let shared_dir = temp.path().join("shared");
        fs::create_dir_all(&shared_dir).unwrap();
        write_manifest(&shared_dir, "shared", "0.1.0", "");
        write_source(
            &shared_dir,
            "base.bt",
            "Object subclass: Base\n  name => \"base\"\n",
        );

        // Create utils (depends on shared) with source
        let utils_dir = temp.path().join("utils");
        fs::create_dir_all(&utils_dir).unwrap();
        write_manifest(
            &utils_dir,
            "utils",
            "0.1.0",
            "[dependencies]\nshared = { path = \"../shared\" }",
        );
        write_source(
            &utils_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );

        // Create compiled ebin for both deps
        create_dep_ebin_with_beam(temp.path(), "utils");
        create_dep_ebin_with_beam(temp.path(), "shared");

        // Create main manifest
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        let result = collect_fresh_deps(&root, &parsed).unwrap();
        let names: Vec<&str> = result.iter().map(|r| r.name.as_str()).collect();

        assert!(
            names.contains(&"utils"),
            "Should include direct dep: {names:?}"
        );
        assert!(
            names.contains(&"shared"),
            "Should include transitive dep: {names:?}"
        );

        // Check is_direct metadata
        let utils = result.iter().find(|r| r.name == "utils").unwrap();
        assert!(utils.is_direct, "utils should be marked as direct");

        let shared = result.iter().find(|r| r.name == "shared").unwrap();
        assert!(!shared.is_direct, "shared should be marked as transitive");
    }

    #[test]
    fn test_discover_all_dep_roots_diamond_dedup() {
        // Diamond: my_app -> A, my_app -> B, A -> shared, B -> shared
        // shared should appear only once
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let shared_dir = temp.path().join("shared");
        fs::create_dir_all(&shared_dir).unwrap();
        write_manifest(&shared_dir, "shared", "0.1.0", "");

        let a_dir = temp.path().join("pkg_a");
        fs::create_dir_all(&a_dir).unwrap();
        write_manifest(
            &a_dir,
            "pkg_a",
            "0.1.0",
            "[dependencies]\nshared = { path = \"../shared\" }",
        );

        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&b_dir).unwrap();
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            "[dependencies]\nshared = { path = \"../shared\" }",
        );

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\npkg_a = { path = \"pkg_a\" }\npkg_b = { path = \"pkg_b\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        let deps = discover_all_dep_roots(&root, &parsed).unwrap();
        let shared_count = deps.iter().filter(|d| d.name == "shared").count();
        assert_eq!(
            shared_count, 1,
            "Diamond dep 'shared' should appear exactly once, got {shared_count}"
        );
        assert_eq!(deps.len(), 3, "Should have pkg_a, pkg_b, shared");
    }

    #[test]
    fn test_deps_fresh_with_git_dep_and_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create a fake git checkout dir FIRST (older mtime)
        let layout = BuildLayout::new(&root);
        let checkout = layout.dep_checkout_dir("json");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            "[package]\nname = \"json\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();

        // Small delay so ebin is strictly newer than the checkout manifest
        std::thread::sleep(std::time::Duration::from_millis(50));

        // Create compiled ebin AFTER checkout (newer mtime)
        create_dep_ebin_with_beam(temp.path(), "json");

        // Create root manifest
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\njson = { git = \"https://example.com/json\", tag = \"v1.0\" }",
        );

        // Create a lockfile newer than the root manifest
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            "# This is auto-generated by beamtalk. Do not edit manually.\n\
             # It pins exact versions of dependencies for reproducible builds.\n\n\
             [[package]]\n\
             name = \"json\"\n\
             url = \"https://example.com/json\"\n\
             reference = \"tag:v1.0\"\n\
             sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
        )
        .unwrap();

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        // Git dep with lockfile + compiled ebin should be fresh
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Git dep with lockfile and ebin should be fresh"
        );
    }

    /// BT-5073: a lockfile whose `sha` alone changed (same url + reference
    /// text) must invalidate the existing checkout.
    #[test]
    fn test_deps_stale_when_only_locked_sha_changes() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        create_dep_ebin_with_beam(temp.path(), "json");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\njson = { git = \"https://example.com/json\", branch = \"main\" }",
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
        let write_lock = |sha: &str| {
            fs::write(
                temp.path().join("beamtalk.lock"),
                format!(
                    "[[package]]\nname = \"json\"\nurl = \"https://example.com/json\"\n\
                     reference = \"branch:main\"\nsha = \"{sha}\"\n"
                ),
            )
            .unwrap();
        };
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        write_lock("e6be664b5599c7ac5f3c0e5dbbafac018b6c760c");
        assert!(deps_are_fresh_with_snapshot(env, &root, &parsed));

        write_lock("0123456789abcdef0123456789abcdef01234567");
        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "a new locked sha with unchanged url/reference must be stale"
        );
    }

    #[test]
    fn test_deps_are_fresh_false_when_manifest_newer_than_lock() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create compiled ebin
        create_dep_ebin_with_beam(temp.path(), "json");

        // Create checkout
        let layout = BuildLayout::new(&root);
        let checkout = layout.dep_checkout_dir("json");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            "[package]\nname = \"json\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();

        // Create lockfile first
        fs::write(
            temp.path().join("beamtalk.lock"),
            "# This is auto-generated by beamtalk. Do not edit manually.\n\
             # It pins exact versions of dependencies for reproducible builds.\n\n\
             [[package]]\n\
             name = \"json\"\n\
             url = \"https://example.com/json\"\n\
             reference = \"tag:v1.0\"\n\
             sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
        )
        .unwrap();

        std::thread::sleep(std::time::Duration::from_millis(50));

        // Then create manifest (newer than lockfile)
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\njson = { git = \"https://example.com/json\", tag = \"v1.0\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Should be stale when manifest is newer than lockfile"
        );
    }

    #[test]
    fn test_deps_stale_transitive_manifest_changed() {
        let env = &beamtalk_cli::env::Env::from_process();
        // root -> middle(path) -> leaf(path)
        // All ebin compiled, but then middle's beamtalk.toml is modified
        // (e.g. changing leaf's path). Should detect as stale.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create leaf dep
        let leaf_dir = temp.path().join("leaf");
        fs::create_dir_all(&leaf_dir).unwrap();
        write_manifest(&leaf_dir, "leaf", "0.1.0", "");

        // Create middle dep (depends on leaf)
        let middle_dir = temp.path().join("middle");
        fs::create_dir_all(&middle_dir).unwrap();
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"../leaf\" }",
        );

        // Create compiled ebin for both FIRST (older mtime)
        create_dep_ebin_with_beam(temp.path(), "middle");
        create_dep_ebin_with_beam(temp.path(), "leaf");

        // Small delay then modify middle's manifest (newer mtime)
        std::thread::sleep(std::time::Duration::from_millis(50));
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"../leaf\" }  # changed",
        );

        // Root manifest
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nmiddle = { path = \"middle\" }",
        );

        let manifest_path = root.join("beamtalk.toml");
        let parsed = manifest::parse_manifest_full(&manifest_path).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Should detect transitive manifest change as stale"
        );
    }

    #[test]
    fn test_clean_stale_deps_removes_unknown_dirs() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);

        // Create ebin dirs for "utils" (expected) and "old_lib" (stale)
        create_dep_ebin_with_beam(temp.path(), "utils");
        create_dep_ebin_with_beam(temp.path(), "old_lib");

        let resolved = vec![path::ResolvedDependency {
            name: "utils".to_string(),
            root: camino::Utf8PathBuf::from_path_buf(temp.path().join("utils")).unwrap(),
            ebin_path: layout.dep_ebin_dir("utils"),
            class_module_index: HashMap::default(),
            class_infos: Vec::new(),
            protocol_infos: Vec::new(),
            protocol_defs: Vec::new(),
            protocol_sources: std::collections::HashMap::default(),
            alias_infos: Vec::new(),
            is_direct: true,
            via_chain: Vec::new(),
            stubs_dir: None,
        }];

        clean_stale_deps(&root, &resolved).unwrap();

        // "utils" should still exist, "old_lib" should be gone
        assert!(layout.dep_ebin_dir("utils").exists());
        assert!(
            !layout.dep_checkout_dir("old_lib").exists(),
            "Stale dep 'old_lib' should have been removed"
        );
    }

    #[test]
    fn test_clean_stale_deps_preserves_all_expected() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);

        create_dep_ebin_with_beam(temp.path(), "a");
        create_dep_ebin_with_beam(temp.path(), "b");

        let resolved = vec![
            path::ResolvedDependency {
                name: "a".to_string(),
                root: camino::Utf8PathBuf::from_path_buf(temp.path().join("a")).unwrap(),
                ebin_path: layout.dep_ebin_dir("a"),
                class_module_index: HashMap::default(),
                class_infos: Vec::new(),
                protocol_infos: Vec::new(),
                protocol_defs: Vec::new(),
                protocol_sources: std::collections::HashMap::default(),
                alias_infos: Vec::new(),
                is_direct: true,
                via_chain: Vec::new(),
                stubs_dir: None,
            },
            path::ResolvedDependency {
                name: "b".to_string(),
                root: camino::Utf8PathBuf::from_path_buf(temp.path().join("b")).unwrap(),
                ebin_path: layout.dep_ebin_dir("b"),
                class_module_index: HashMap::default(),
                class_infos: Vec::new(),
                protocol_infos: Vec::new(),
                protocol_defs: Vec::new(),
                protocol_sources: std::collections::HashMap::default(),
                alias_infos: Vec::new(),
                is_direct: true,
                via_chain: Vec::new(),
                stubs_dir: None,
            },
        ];

        clean_stale_deps(&root, &resolved).unwrap();

        assert!(layout.dep_ebin_dir("a").exists());
        assert!(layout.dep_ebin_dir("b").exists());
    }

    #[test]
    fn test_clean_stale_deps_no_deps_dir() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // No _build/deps/ directory — should be a no-op
        clean_stale_deps(&root, &[]).unwrap();
    }

    #[test]
    fn test_clean_all_stale_deps_removes_everything() {
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);

        create_dep_ebin_with_beam(temp.path(), "leftover");

        clean_all_stale_deps(&root).unwrap();

        assert!(
            !layout.dep_checkout_dir("leftover").exists(),
            "All deps should be removed when no deps are declared"
        );
    }

    // --- Registry dependency freshness ---

    /// Lay out a project with one compiled registry dep locked at
    /// `locked_version`, whose manifest asks for `manifest_version`.
    fn setup_registry_project(
        temp: &TempDir,
        manifest_version: &str,
        locked_version: &str,
    ) -> camino::Utf8PathBuf {
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let layout = BuildLayout::new(&root);
        let checkout = layout.dep_checkout_dir("yaml");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            format!("[package]\nname = \"yaml\"\nversion = \"{locked_version}\"\n"),
        )
        .unwrap();

        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "yaml");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            &format!("[dependencies]\nyaml = \"{manifest_version}\"\n"),
        );

        // Lockfile must be newer than the manifest so only the version
        // comparison can make the deps stale. The project declares no
        // `[registry] url`, so the currently configured registry is always
        // `registry::DEFAULT_REGISTRY_URL` — record that as the lock entry's
        // registry so these tests exercise the version comparison alone,
        // not the registry comparison (covered separately below).
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            format!(
                "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
                 [[package]]\n\
                 name = \"yaml\"\n\
                 version = \"{locked_version}\"\n\
                 registry = \"{}\"\n\
                 url = \"https://example.test/yaml\"\n\
                 reference = \"tag:v{locked_version}\"\n\
                 sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
                registry::DEFAULT_REGISTRY_URL
            ),
        )
        .unwrap();

        root
    }

    #[test]
    fn test_registry_dep_fresh_when_locked_version_matches() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_registry_project(&temp, "0.2.1", "0.2.1");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Registry dep locked at the requested version should be fresh"
        );
    }

    #[test]
    fn test_registry_dep_stale_when_manifest_version_differs() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        // Manifest asks for 0.3.0 but the lockfile pins 0.2.1.
        let root = setup_registry_project(&temp, "0.3.0", "0.2.1");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A version bump in beamtalk.toml must force re-resolution"
        );
    }

    #[test]
    fn test_registry_dep_stale_without_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_registry_project(&temp, "0.2.1", "0.2.1");
        fs::remove_file(temp.path().join("beamtalk.lock")).unwrap();
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "Registry deps require a lockfile, like git deps"
        );
    }

    #[test]
    fn test_registry_dep_stale_when_lock_entry_has_no_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_registry_project(&temp, "0.2.1", "0.2.1");

        // A pre-registry lock entry (no `version`) can't prove the pin matches.
        fs::write(
            temp.path().join("beamtalk.lock"),
            "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
             [[package]]\n\
             name = \"yaml\"\n\
             url = \"https://example.test/yaml\"\n\
             reference = \"tag:v0.2.1\"\n\
             sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
        )
        .unwrap();

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "An unversioned lock entry should force re-resolution"
        );
    }

    /// A registry configured via a *relative* `[registry] url` must stay
    /// fresh regardless of the project's absolute checkout path. Recording
    /// the resolved (and therefore checkout-specific) absolute path instead
    /// of the raw configured value would make a project using a vendored,
    /// relatively-pathed registry spuriously stale every time it's built
    /// from a different absolute path — e.g. a dev machine vs. CI.
    #[test]
    fn test_registry_dep_fresh_with_relative_local_registry_path() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // A vendored registry index checked into the project itself.
        fs::create_dir_all(root.join("vendor/registry/packages")).unwrap();

        let layout = BuildLayout::new(&root);
        let checkout = layout.dep_checkout_dir("yaml");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            "[package]\nname = \"yaml\"\nversion = \"0.2.1\"\n",
        )
        .unwrap();

        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "yaml");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[registry]\nurl = \"vendor/registry\"\n\n[dependencies]\nyaml = \"0.2.1\"\n",
        );

        // The lock records the raw configured value ("vendor/registry"), not
        // the absolute path it resolves to under this particular temp dir.
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
             [[package]]\n\
             name = \"yaml\"\n\
             version = \"0.2.1\"\n\
             registry = \"vendor/registry\"\n\
             url = \"https://example.test/yaml\"\n\
             reference = \"tag:v0.2.1\"\n\
             sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
        )
        .unwrap();

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "a relative [registry] url must stay fresh regardless of the \
             project's absolute checkout path"
        );
    }

    /// A lock entry pinned by a different registry than the one currently
    /// configured must not be trusted, even when its recorded version still
    /// matches the manifest.
    #[test]
    fn test_registry_dep_stale_when_registry_differs() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_registry_project(&temp, "0.2.1", "0.2.1");

        // The project declares no `[registry] url`, so the default registry
        // applies — which is not `https://old-registry.example/registry`.
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
             [[package]]\n\
             name = \"yaml\"\n\
             version = \"0.2.1\"\n\
             registry = \"https://old-registry.example/registry\"\n\
             url = \"https://example.test/yaml\"\n\
             reference = \"tag:v0.2.1\"\n\
             sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
        )
        .unwrap();

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A lock entry from a different registry must force re-resolution"
        );
    }

    #[test]
    fn test_discover_all_dep_roots_registry_uses_checkout_dir() {
        let temp = TempDir::new().unwrap();
        let root = setup_registry_project(&temp, "0.2.1", "0.2.1");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        let deps = discover_all_dep_roots(&root, &parsed).unwrap();
        assert_eq!(deps.len(), 1);
        assert_eq!(deps[0].name, "yaml");
        assert_eq!(
            deps[0].root,
            BuildLayout::new(&root).dep_checkout_dir("yaml")
        );
        assert!(!deps[0].is_path_dep);
        assert!(deps[0].is_direct);
    }

    // --- Transitive freshness checks ---
    //
    // `has_locked_deps` and the version/reference-vs-lockfile comparison must
    // account for git/registry deps declared by a *transitive* dependency,
    // not just the root manifest's `[dependencies]` — the standard monorepo
    // layout has the root declare only a path dependency, with the
    // git/registry dependency whose version actually matters declared
    // several levels down. Each helper below writes its dep's manifest,
    // then sleeps and writes that dep's compiled ebin, so its own
    // manifest time check never fires — isolating these tests
    // to the new transitive-lockfile comparison rather than the pre-existing
    // per-dep mtime fallback.

    /// Lay out `root -> utils (path) -> yaml (registry)`, with `utils`'s
    /// manifest requesting `manifest_version` of `yaml` and the lockfile
    /// pinning `locked_version`. `root` declares no dependency of its own
    /// other than the `utils` path dep.
    fn setup_transitive_registry_project(
        temp: &TempDir,
        manifest_version: &str,
        locked_version: &str,
    ) -> camino::Utf8PathBuf {
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);

        // yaml: registry dep, checked out and compiled at `locked_version`.
        let checkout = layout.dep_checkout_dir("yaml");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            format!("[package]\nname = \"yaml\"\nversion = \"{locked_version}\"\n"),
        )
        .unwrap();
        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "yaml");

        // utils: path dep declaring yaml, itself compiled fresh afterwards.
        let utils_dir = temp.path().join("utils");
        fs::create_dir_all(&utils_dir).unwrap();
        write_manifest(
            &utils_dir,
            "utils",
            "0.1.0",
            &format!("[dependencies]\nyaml = \"{manifest_version}\"\n"),
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "utils");

        // root: only a path dep — no direct git/registry dep at all.
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        // Lockfile, newer than everything above, pinning yaml at
        // `locked_version` from the default registry.
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            format!(
                "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
                 [[package]]\n\
                 name = \"yaml\"\n\
                 version = \"{locked_version}\"\n\
                 registry = \"{}\"\n\
                 url = \"https://example.test/yaml\"\n\
                 reference = \"tag:v{locked_version}\"\n\
                 sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n",
                registry::DEFAULT_REGISTRY_URL
            ),
        )
        .unwrap();

        root
    }

    #[test]
    fn test_transitive_registry_dep_fresh_when_locked_version_matches() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_registry_project(&temp, "0.2.1", "0.2.1");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A transitive registry dep locked at the requested version should be fresh"
        );
    }

    #[test]
    fn test_transitive_registry_dep_requires_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The root manifest itself declares only a path dep, so
        // `has_locked_deps` must still come out true because `utils`
        // transitively declares a registry dep.
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_registry_project(&temp, "0.2.1", "0.2.1");
        fs::remove_file(temp.path().join("beamtalk.lock")).unwrap();
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A registry dep declared by a transitive path dependency must still require a lockfile"
        );
    }

    #[test]
    fn test_transitive_registry_dep_stale_when_manifest_version_bumped() {
        let env = &beamtalk_cli::env::Env::from_process();
        // utils/beamtalk.toml asks for 0.3.0 but the lockfile pins 0.2.1 —
        // this is the exact monorepo scenario above: the root declares no
        // registry dependency of its own at all.
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_registry_project(&temp, "0.3.0", "0.2.1");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A version bump in a transitive dependency's manifest must force re-resolution"
        );
    }

    /// Lay out `root -> middle (path) -> leaf (git)`, with `middle`'s
    /// manifest requesting `manifest_tag` for `leaf` and the lockfile
    /// pinning `locked_tag`. `root` declares no dependency of its own other
    /// than the `middle` path dep.
    fn setup_transitive_git_project(
        temp: &TempDir,
        manifest_tag: &str,
        locked_tag: &str,
    ) -> camino::Utf8PathBuf {
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);

        // leaf: git dep, checked out and compiled.
        let checkout = layout.dep_checkout_dir("leaf");
        fs::create_dir_all(&checkout).unwrap();
        fs::write(
            checkout.join("beamtalk.toml"),
            "[package]\nname = \"leaf\"\nversion = \"1.0.0\"\n",
        )
        .unwrap();
        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "leaf");

        // middle: path dep declaring leaf as a git dependency, itself
        // compiled fresh afterwards.
        let middle_dir = temp.path().join("middle");
        fs::create_dir_all(&middle_dir).unwrap();
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            &format!(
                "[dependencies]\nleaf = {{ git = \"https://example.com/leaf\", tag = \"{manifest_tag}\" }}\n"
            ),
        );
        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), "middle");

        // root: only a path dep — no direct git/registry dep at all.
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nmiddle = { path = \"middle\" }",
        );

        // Lockfile, newer than everything above, pinning leaf at `locked_tag`.
        std::thread::sleep(std::time::Duration::from_millis(50));
        fs::write(
            temp.path().join("beamtalk.lock"),
            format!(
                "# This file is auto-generated by beamtalk. Do not edit manually.\n\n\
                 [[package]]\n\
                 name = \"leaf\"\n\
                 url = \"https://example.com/leaf\"\n\
                 reference = \"tag:{locked_tag}\"\n\
                 sha = \"e6be664b5599c7ac5f3c0e5dbbafac018b6c760c\"\n"
            ),
        )
        .unwrap();

        root
    }

    #[test]
    fn test_transitive_git_dep_fresh_when_locked_tag_matches() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_git_project(&temp, "v1.0", "v1.0");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A transitive git dep locked at the requested tag should be fresh"
        );
    }

    #[test]
    fn test_transitive_git_dep_requires_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The root manifest itself declares only a path dep, so
        // `has_locked_deps` must still come out true because `middle`
        // transitively declares a git dep.
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_git_project(&temp, "v1.0", "v1.0");
        fs::remove_file(temp.path().join("beamtalk.lock")).unwrap();
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A git dep declared by a transitive path dependency must still require a lockfile"
        );
    }

    #[test]
    fn test_transitive_git_dep_stale_when_tag_bumped() {
        let env = &beamtalk_cli::env::Env::from_process();
        // middle/beamtalk.toml asks for tag v2.0 but the lockfile pins v1.0 —
        // the git-dep analogue of the monorepo scenario above: the root
        // declares no git dependency of its own at all.
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_git_project(&temp, "v2.0", "v1.0");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh_with_snapshot(env, &root, &parsed),
            "A tag bump in a transitive git dependency's manifest must force re-resolution"
        );
    }

    // --- Structural freshness checks ---
    //
    // Every check above compares a *value* — an mtime, a locked version, a
    // provenance stamp. None of them notices a dependency's declared *source
    // type* changing while its name stays put in an intermediate manifest.
    // These tests cover that gap, and each one first proves the gap is real by
    // asserting the swapped graph looks fresh to every other check once the
    // snapshot is re-recorded to match it.

    /// Rewrite a compiled dependency's ebin so its `.beam` files are newer than
    /// any manifest the test has just edited — neutralising the
    /// manifest time check so the assertion isolates the
    /// structural check.
    fn recompile_dep(temp: &TempDir, dep_name: &str) {
        std::thread::sleep(std::time::Duration::from_millis(50));
        create_dep_ebin_with_beam(temp.path(), dep_name);
    }

    #[test]
    fn test_intermediate_git_to_path_swap_is_stale() {
        let env = &beamtalk_cli::env::Env::from_process();
        // root -> middle (path) -> leaf, where middle's manifest swaps leaf
        // from a git dep to a path dep. The root manifest is never touched.
        let temp = TempDir::new().unwrap();
        let root = setup_transitive_git_project(&temp, "v1.0", "v1.0");
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        // Baseline: the graph as it stands is what the last resolve produced.
        record_dep_graph_snapshot(&root, &parsed);
        assert!(
            deps_are_fresh(env, &root, &parsed, ""),
            "should start fresh"
        );

        // The swap: leaf becomes a local path dependency of middle. Its stale
        // `_build/deps/leaf/ebin/` from the git checkout stays exactly where
        // it was, and `beamtalk.lock` still pins the old git revision.
        let leaf_src = temp.path().join("leaf");
        fs::create_dir_all(&leaf_src).unwrap();
        write_manifest(&leaf_src, "leaf", "1.0.0", "");
        write_manifest(
            &temp.path().join("middle"),
            "middle",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"../leaf\" }\n",
        );
        recompile_dep(&temp, "middle");
        recompile_dep(&temp, "leaf");

        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "A git-to-path swap in an intermediate manifest must be detected as stale"
        );

        // The gap this closes: with the snapshot re-recorded to match the
        // swapped graph, every other freshness check is satisfied — nothing
        // else in `deps_are_fresh` can see the swap at all.
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "no non-structural check should be able to detect the swap"
        );
    }

    #[test]
    fn test_intermediate_path_to_git_swap_is_stale() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The reverse direction: middle declares leaf as a path dep, then
        // swaps it to a git dep at the same name. There is no lockfile at all
        // in the starting state, because the graph is pure-path.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let leaf_src = temp.path().join("leaf");
        fs::create_dir_all(&leaf_src).unwrap();
        write_manifest(&leaf_src, "leaf", "1.0.0", "");
        create_dep_ebin_with_beam(temp.path(), "leaf");

        let middle_dir = temp.path().join("middle");
        fs::create_dir_all(&middle_dir).unwrap();
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"../leaf\" }\n",
        );
        recompile_dep(&temp, "middle");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nmiddle = { path = \"middle\" }",
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        record_dep_graph_snapshot(&root, &parsed);
        assert!(
            deps_are_fresh(env, &root, &parsed, ""),
            "should start fresh"
        );

        // The swap. A git dep with no lock entry is already caught by
        // `locked_deps_match`, so this asserts the structural check agrees
        // rather than that it is the only thing catching it.
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            "[dependencies]\nleaf = { git = \"https://example.com/leaf\", tag = \"v1.0\" }\n",
        );
        recompile_dep(&temp, "middle");

        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "A path-to-git swap in an intermediate manifest must be detected as stale"
        );
    }

    #[test]
    fn test_intermediate_path_dep_moved_is_stale() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A path dependency's declared *path* moving is the same class of
        // structural change: same name, different source, artifacts left
        // behind at `_build/deps/leaf/ebin/`.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        for dir in ["leaf", "leaf_v2"] {
            let src = temp.path().join(dir);
            fs::create_dir_all(&src).unwrap();
            write_manifest(&src, "leaf", "1.0.0", "");
        }
        create_dep_ebin_with_beam(temp.path(), "leaf");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"leaf\" }",
        );
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        record_dep_graph_snapshot(&root, &parsed);
        assert!(
            deps_are_fresh(env, &root, &parsed, ""),
            "should start fresh"
        );

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nleaf = { path = \"leaf_v2\" }",
        );
        let moved = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();

        assert!(
            !deps_are_fresh(env, &root, &moved, ""),
            "A path dependency pointed at a different directory must be stale"
        );
    }

    #[test]
    fn test_deps_stale_when_no_graph_snapshot_recorded() {
        let env = &beamtalk_cli::env::Env::from_process();
        // "Fail toward rebuild", matching ADR 0098's stance on a missing
        // provenance stamp: with no record of what the last resolve produced,
        // there is nothing to compare the current graph against.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        create_dep_ebin_with_beam(temp.path(), "utils");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "An otherwise-fresh project with no graph snapshot must re-resolve once"
        );

        record_dep_graph_snapshot(&root, &parsed);
        assert!(
            deps_are_fresh(env, &root, &parsed, ""),
            "and be fresh once the snapshot has been recorded"
        );
    }

    #[test]
    fn test_deps_stale_when_graph_snapshot_corrupt() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        create_dep_ebin_with_beam(temp.path(), "utils");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "should start fresh"
        );

        fs::write(BuildLayout::new(&root).dep_graph_path(), "{not json").unwrap();
        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "A corrupt graph snapshot must force re-resolution"
        );
    }

    #[test]
    fn test_deps_stale_when_graph_snapshot_has_old_schema() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A schema-1 snapshot (before BT-4394 recorded each dependency's
        // own edges) is unusable, so the next build re-resolves and
        // rewrites it.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        create_dep_ebin_with_beam(temp.path(), "utils");
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            deps_are_fresh_with_snapshot(env, &root, &parsed),
            "should start fresh"
        );

        fs::write(
            BuildLayout::new(&root).dep_graph_path(),
            r#"{"schema": 1, "deps": [{"name": "utils", "via": [], "source": "path: utils"}]}"#,
        )
        .unwrap();
        assert!(
            !deps_are_fresh(env, &root, &parsed, ""),
            "An old-schema graph snapshot must force re-resolution"
        );
    }

    #[test]
    fn test_graph_snapshot_records_every_diamond_edge() {
        // my_app -> {a, b}; a -> c; b -> c. Discovery reaches `c` through
        // `a` first, but the snapshot must record `b -> c` too (BT-4394).
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        for (name, deps) in [
            ("a", "[dependencies]\nc = { path = \"../c\" }"),
            ("b", "[dependencies]\nc = { path = \"../c\" }"),
            ("c", ""),
        ] {
            let dir = temp.path().join(name);
            fs::create_dir_all(&dir).unwrap();
            write_manifest(&dir, name, "0.1.0", deps);
        }
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\na = { path = \"a\" }\nb = { path = \"b\" }",
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        record_dep_graph_snapshot(&root, &parsed);
        let snapshot = beamtalk_core::compilation::dep_graph::read_dep_graph_snapshot(
            BuildLayout::new(&root).dep_graph_path().as_std_path(),
        )
        .unwrap();
        let edges: Vec<(&str, Vec<&str>)> = snapshot
            .deps
            .iter()
            .map(|e| {
                (
                    e.name.as_str(),
                    e.dependencies.iter().map(String::as_str).collect(),
                )
            })
            .collect();
        assert_eq!(
            edges,
            [("a", vec!["c"]), ("b", vec!["c"]), ("c", Vec::new())]
        );
    }

    #[test]
    fn test_ensure_deps_resolved_records_a_snapshot_that_reads_back_fresh() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The round trip that matters for build times: the snapshot a real
        // resolve records must satisfy the *next* freshness check. If the
        // graph recorded after resolution ever disagreed with the graph
        // discovered before it, every build would re-resolve from scratch.
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hi\"\n",
        );
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            "[dependencies]\nutils = { path = \"utils\" }",
        );

        let options = beamtalk_core::CompilerOptions::default();
        let resolved = ensure_deps_resolved(env, &root, &options).unwrap();
        assert_eq!(resolved.len(), 1, "utils should have resolved");

        assert!(
            BuildLayout::new(&root).dep_graph_path().exists(),
            "a successful resolve must record the dependency-graph snapshot"
        );

        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        assert!(
            deps_are_fresh(env, &root, &parsed, ""),
            "the recorded snapshot must read back as fresh — otherwise every \
             build re-resolves"
        );
    }

    /// BT-4958: a copied workspace keeps a marker whose absolute line names the
    /// original tree. A build that finds the dependency fresh must still
    /// rewrite it, so both lines agree with where the dependency is now.
    #[test]
    fn test_fresh_path_dependency_build_rewrites_a_stale_source_root_marker() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let consumer = consumer_with_fresh_path_dependency(
            &root,
            &[("helper.bt", "Object subclass: Helper\n  greet => \"hi\"\n")],
            "",
            &[],
        );
        let layout = BuildLayout::new(&consumer);
        let marker = layout
            .dep_ebin_dir("producer")
            .join(path::SOURCE_ROOT_MARKER);
        fs::write(&marker, "../../../../producer\n/original/tree/producer").unwrap();
        let parsed = manifest::parse_manifest_full(&consumer.join("beamtalk.toml")).unwrap();
        record_dep_graph_snapshot(&consumer, &parsed);

        let options = beamtalk_core::CompilerOptions::default();
        let resolved = ensure_deps_resolved(env, &consumer, &options).unwrap();
        assert_eq!(resolved.len(), 1);

        let producer =
            beamtalk_core::paths::canonicalize(root.join("producer").as_std_path()).unwrap();
        let written = fs::read_to_string(&marker).unwrap();
        let lines: Vec<&str> = written.lines().collect();
        assert_eq!(
            lines.last().copied(),
            Some(producer.to_str().unwrap()),
            "absolute line must name the dependency's current root: {written:?}"
        );
        assert!(!written.contains("/original/tree"), "{written:?}");
    }

    /// BT-3684 fixture. `pkg_a` and `pkg_b` both declare a `Retryable` trait,
    /// providing `aTag` and `bTag` respectively. Compile order (leaves first,
    /// largest name first among equals) is `pkg_b, pkg_d, pkg_a, pkg_c`, while
    /// discovery order is `pkg_a, pkg_b, pkg_c, pkg_d`:
    ///
    /// - `pkg_c` (depends on both) writes `uses: pkg_a@Retryable`;
    /// - `pkg_d` (depends on `pkg_b` only) writes a bare `uses: Retryable`;
    /// - `pkg_b` writes `uses: pkg_b@Retryable` for its own trait.
    fn overlapping_protocol_project(temp: &TempDir) -> camino::Utf8PathBuf {
        use std::fmt::Write as _;
        let package = |name: &str, deps: &[&str], trait_tag: Option<&str>, user: Option<&str>| {
            let dir = temp.path().join(name);
            fs::create_dir_all(&dir).unwrap();
            let mut section = String::new();
            for d in deps {
                if section.is_empty() {
                    section.push_str("[dependencies]\n");
                }
                writeln!(section, "{d} = {{ path = \"../{d}\" }}").unwrap();
            }
            write_manifest(&dir, name, "0.1.0", &section);
            if let Some(tag) = trait_tag {
                write_source(
                    &dir,
                    "retryable.bt",
                    &format!(
                        "Protocol define: Retryable\n  name -> String\n\n  {tag} -> String => self name\n"
                    ),
                );
            }
            if let Some(uses) = user {
                let letter = name.trim_start_matches("pkg_");
                write_source(
                    &dir,
                    &format!("from_{letter}.bt"),
                    &format!(
                        "Object subclass: From{}\n  uses: {uses}\n  name -> String => \"w\"\n",
                        letter.to_uppercase()
                    ),
                );
            }
        };
        package("pkg_a", &[], Some("aTag"), None);
        package("pkg_b", &[], Some("bTag"), Some("pkg_b@Retryable"));
        package("pkg_c", &["pkg_a", "pkg_b"], None, Some("pkg_a@Retryable"));
        package("pkg_d", &["pkg_b"], None, Some("Retryable"));
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            "[dependencies]\npkg_a = { path = \"../pkg_a\" }\npkg_b = { path = \"../pkg_b\" }\n\
             pkg_c = { path = \"../pkg_c\" }\npkg_d = { path = \"../pkg_d\" }",
        );
        camino::Utf8PathBuf::from_path_buf(root).unwrap()
    }

    /// Class name -> the selectors of its trait-provided methods, for the
    /// classes of `infos` that carry any. Independent of `ClassInfo::package`,
    /// which the offline scan does not stamp.
    fn provided_surface<'a>(
        infos: impl IntoIterator<
            Item = &'a beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo,
        >,
    ) -> BTreeMap<String, Vec<String>> {
        let mut surface = BTreeMap::new();
        for info in infos {
            let mut provided: Vec<String> = info
                .methods
                .iter()
                .filter(|m| m.origin.is_some())
                .map(|m| m.selector.to_string())
                .collect();
            if !provided.is_empty() {
                provided.sort();
                surface.insert(info.name.to_string(), provided);
            }
        }
        surface
    }

    /// The trait-provided surface every export path must produce for
    /// [`overlapping_protocol_project`].
    fn expected_overlap_surface() -> BTreeMap<String, Vec<String>> {
        BTreeMap::from([
            ("FromB".to_string(), vec!["bTag".to_string()]),
            ("FromC".to_string(), vec!["aTag".to_string()]),
            ("FromD".to_string(), vec!["bTag".to_string()]),
        ])
    }

    fn classes_by_dependency(
        deps: &[path::ResolvedDependency],
    ) -> BTreeMap<String, Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>> {
        deps.iter()
            .map(|d| (d.name.clone(), d.class_infos.clone()))
            .collect()
    }

    /// `app` uses `low`, `high`, which uses `low`, and `other`, each with a class.
    fn layered_project(temp: &TempDir) -> camino::Utf8PathBuf {
        let root = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let package = |name: &str, deps: &str, source: &str| {
            let dir = root.join(name);
            fs::create_dir_all(&dir).unwrap();
            write_manifest(dir.as_std_path(), name, "0.1.0", deps);
            write_source(dir.as_std_path(), &format!("{name}.bt"), source);
        };
        let low = "low = { path = \"../low\" }\n";
        package("low", "", "Object subclass: Low\n\n  one => 1\n");
        package(
            "high",
            &format!("[dependencies]\n{low}"),
            "Low subclass: High\n\n  two => 2\n",
        );
        package("other", "", "Object subclass: Other\n\n  three => 3\n");
        package(
            "app",
            &format!(
                "[dependencies]\n{low}high = {{ path = \"../high\" }}\n\
                 other = {{ path = \"../other\" }}\n"
            ),
            "Object subclass: App\n",
        );
        root.join("app")
    }

    /// Build the dependencies, and say which of them that compiled.
    fn compiled_by_a_build(app: &Utf8Path) -> (Result<()>, Vec<&'static str>) {
        let env = &beamtalk_cli::env::Env::from_process();
        let layout = BuildLayout::new(app);
        // Every compile writes the stamp again, and an unchanged output has none removed.
        let written = |name: &str| modified(&layout.dep_stamp_path(name));
        let names = ["high", "low", "other"];
        let before = names.map(written);
        let options = beamtalk_core::CompilerOptions::default();
        let result = ensure_deps_resolved(env, app, &options).map(|resolved| {
            let mut found: Vec<_> = resolved.iter().map(|dep| dep.name.as_str()).collect();
            found.sort_unstable();
            assert_eq!(found, names, "all are resolved, compiled or not");
            assert!(resolved.iter().all(|dep| dep.class_infos.len() == 1));
        });
        let compiled = names
            .into_iter()
            .zip(before)
            .filter(|(name, before)| written(name).is_some_and(|now| Some(now) != *before))
            .map(|(name, _)| name)
            .collect();
        (result, compiled)
    }

    /// BT-7365: a changed dependency is compiled again with those that use it, and
    /// no other one.
    #[test]
    fn only_a_changed_dependency_and_those_above_it_are_compiled() {
        let temp = TempDir::new().unwrap();
        let app = layered_project(&temp);
        let change = |name: &str, source: &str| {
            let dir = app.parent().unwrap().join(name);
            write_source(dir.as_std_path(), &format!("{name}.bt"), source);
        };
        let build = || {
            let (result, compiled) = compiled_by_a_build(&app);
            result.unwrap();
            compiled
        };
        assert_eq!(build(), ["high", "low", "other"]);
        assert!(build().is_empty());

        change("other", "Object subclass: Other\n\n  three => 33\n");
        assert_eq!(build(), ["other"]);
        change("low", "Object subclass: Low\n\n  one => 11\n");
        assert_eq!(build(), ["high", "low"]);
        // No dependency is another one, only what the project says about them.
        fs::remove_file(BuildLayout::new(&app).dep_graph_path()).unwrap();
        assert_eq!(
            build(),
            ["high", "low", "other"],
            "nothing tells what was built"
        );
    }

    /// A build that fails halfway has compiled `low` and not `high`: the next one
    /// must not take `high` for built from the new `low`.
    #[test]
    fn those_above_are_compiled_after_a_build_that_failed_before_them() {
        let temp = TempDir::new().unwrap();
        let app = layered_project(&temp);
        compiled_by_a_build(&app).0.unwrap();

        let root = app.parent().unwrap().to_path_buf();
        let high = root.join("high");
        write_source(
            root.join("low").as_std_path(),
            "low.bt",
            "Object subclass: Low\n\n  one => 11\n",
        );
        let good = fs::read_to_string(high.join("src/high.bt")).unwrap();
        write_source(
            high.as_std_path(),
            "high.bt",
            "Low subclass: High\n\n  two => (\n",
        );
        let (result, compiled) = compiled_by_a_build(&app);
        assert!(result.is_err());
        assert_eq!(compiled, ["low"]);

        write_source(high.as_std_path(), "high.bt", &good);
        let (result, compiled) = compiled_by_a_build(&app);
        result.unwrap();
        assert_eq!(compiled, ["high", "low"]);
    }

    /// BT-3684: a dependency's `uses: pkg@Name` flattens `pkg`'s protocol even
    /// when an unrelated dependency declares a same-named one, and a bare
    /// `uses:` resolves against the dependencies compiled before it — in a cold
    /// graph compile …
    #[test]
    fn test_overlapping_dependency_protocols_cold_graph_compile() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = overlapping_protocol_project(&temp);
        let options = beamtalk_core::CompilerOptions::default();

        let cold = graph::resolve_dependency_graph(env, &root, &options).unwrap_or_else(|e| {
            panic!("every dependency must compile against its own protocols: {e:?}")
        });

        assert_eq!(
            provided_surface(cold.iter().flat_map(|d| &d.class_infos)),
            expected_overlap_surface()
        );
    }

    /// … in the fresh-deps fast path, whose exports equal a cold build's …
    #[test]
    fn test_overlapping_dependency_protocols_fresh_deps_match_cold_build() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = overlapping_protocol_project(&temp);
        let parsed = manifest::parse_manifest_full(&root.join("beamtalk.toml")).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let fresh = collect_fresh_deps(&root, &parsed).unwrap();
        let cold = graph::resolve_dependency_graph(env, &root, &options).unwrap();

        assert_eq!(
            provided_surface(fresh.iter().flat_map(|d| &d.class_infos)),
            expected_overlap_surface()
        );
        assert_eq!(
            classes_by_dependency(&fresh),
            classes_by_dependency(&cold),
            "exported class_infos differ between a cold build and the fresh-deps path"
        );
    }

    /// … and in the offline scan, which does not stamp `ClassInfo::package`
    /// and so is compared by trait-provided surface.
    #[test]
    fn test_overlapping_dependency_protocols_offline_scan_matches_cold_build() {
        let temp = TempDir::new().unwrap();
        let root = overlapping_protocol_project(&temp);

        let (_, offline, _) =
            beamtalk_package::dependency_classes::resolve_dependency_class_infos(&root);

        assert_eq!(provided_surface(&offline), expected_overlap_surface());
    }
}
