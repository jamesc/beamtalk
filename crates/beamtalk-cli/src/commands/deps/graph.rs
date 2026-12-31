// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Dependency graph resolution with topological ordering (ADR 0070 Phase 1).
//!
//! **DDD Context:** Build System
//!
//! Resolves the full transitive dependency graph from a root package's
//! `beamtalk.toml`, then produces a topologically-sorted compilation order
//! (leaves first). Detects circular dependencies and enforces the single-version
//! policy (each package name may appear at most once in the resolved graph).
//!
//! Which version that is follows ADR 0171 (`fit.rs`). The walk starts from the
//! locked versions, and for a package that is not locked from the version it
//! meets first. That is the answer if every package is then in use at the
//! highest version named (and, for one that is not locked, nobody names a lower
//! one), which costs no more than fetching what is used. Only otherwise [`fit::resolve`] works out the versions, and a second walk fetches
//! them.
//!
//! This is deliberately a separate walk from the offline breadth-first one
//! (`beamtalk_project::dependency_graph::walk_dependencies`, shared by the
//! freshness check, MCP lint and the LSP): it is depth-first so a cycle is
//! caught on the live discovery stack, and it fetches and records lock
//! entries mid-walk, with `SourceId` conflict checks that must run before a
//! fetch. Its visit order is observable (compile order, which requirer a
//! conflict names), pinned by `walker_differential_tests`.

use beamtalk_cli::env::Env;
use beamtalk_core::compilation::{DependencySource, GitReference};
use beamtalk_process::errln;
use beamtalk_project::dependencies::Overrides;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, Result};
use std::collections::BTreeMap;
use tracing::{debug, info};

use beamtalk_package::manifest::{self, ParsedManifest};
use beamtalk_project::dependency_graph::path_dep_within_checkout;
use beamtalk_project::min_beamtalk;

use super::fit::{self, ClashKind, Fit, Requirer, SourceId, Versions};
use super::lockfile::{LockEntry, Lockfile, RegistryVersion};
use super::registry::{self, RegistryLocation, compare_versions};
use super::release_manifests::{Registry, ReleaseManifests};
use super::toolchain;

use super::path::{ResolvedDependency, canonicalize_dep_path};
use crate::commands::git_exec;
use crate::commands::package_origin::FetchedFrom;

/// A node in the dependency graph, representing a discovered package.
#[derive(Debug)]
#[allow(dead_code)] // name used for Debug output and test assertions
struct DepNode {
    /// The package name.
    name: String,
    /// The package version from beamtalk.toml.
    version: String,
    /// The absolute path to the package root directory.
    root: Utf8PathBuf,
    /// Names of direct dependencies (edges in the graph).
    deps: Vec<String>,
    /// How this package was discovered (for error messages).
    source_description: String,
}

/// Resolve the full transitive dependency graph and return packages in
/// topological compilation order (leaves first).
///
/// This function:
/// 1. Walks the dependency graph starting from the root package
/// 2. Resolves all transitive dependencies (path and already-cloned git deps)
/// 3. Detects circular dependencies and reports the cycle path
/// 4. Enforces single-version policy: same package name at different versions is an error
/// 5. Returns dependencies in topological order for correct compilation
///
/// # Errors
///
/// Returns an error if:
/// - A circular dependency is detected
/// - The same package appears at different versions (single-version violation)
/// - A dependency's directory or manifest is missing/invalid
pub fn resolve_dependency_graph(
    env: &Env,
    project_root: &Utf8Path,
    options: &beamtalk_core::CompilerOptions,
) -> Result<Vec<ResolvedDependency>> {
    let manifest_path = project_root.join("beamtalk.toml");
    if !manifest_path.exists() {
        return Ok(Vec::new());
    }

    let root_manifest = manifest::parse_manifest_full(&manifest_path)?;
    if root_manifest.dependencies.is_empty() {
        check_overrides_used(&root_manifest.overrides, |_| false)?;
        return Ok(Vec::new());
    }

    // Read lockfile for git dep SHA pinning
    let mut lockfile = Lockfile::read(project_root)?.unwrap_or_default();

    // Phase 1: Discover the full dependency graph
    let Discovered {
        graph,
        new_lock_entries,
        notes,
    } = discover_dependency_graph(env, project_root, &root_manifest, &lockfile, &lockfile)?;
    // Update lockfile with any newly resolved git/registry deps
    if !new_lock_entries.is_empty() {
        for entry in new_lock_entries {
            lockfile.insert(entry);
        }
        lockfile.write(project_root)?;
    }

    let resolved = compile_graph(project_root, &root_manifest, &graph, &lockfile, options);
    // After what the compiler prints, since a workspace keeps only the end of
    // it; also when it failed, as the lockfile has the versions now.
    for line in notes.lines() {
        errln!("{line}");
    }
    resolved
}

/// Compile every dependency of `graph`, each after those it depends on. One whose
/// output [`super::still_built`] is only indexed: a new version of one package
/// compiles that one and those that depend on it (BT-7365).
fn compile_graph(
    project_root: &Utf8Path,
    root_manifest: &ParsedManifest,
    graph: &BTreeMap<String, DepNode>,
    lockfile: &Lockfile,
    options: &beamtalk_core::CompilerOptions,
) -> Result<Vec<ResolvedDependency>> {
    if graph.is_empty() {
        return Ok(Vec::new());
    }

    // Phase 2: Topological sort (Kahn's algorithm)
    let compilation_order = topological_sort(graph, &root_manifest.package.name)?;

    info!(
        order = ?compilation_order,
        "Resolved dependency compilation order"
    );

    // Collect direct dependency names from the root manifest
    let direct_dep_names: std::collections::HashSet<&str> = root_manifest
        .dependencies
        .keys()
        .map(String::as_str)
        .collect();

    // Phase 3: Compile each dependency in topological order, against only
    // the dependencies it reaches in the graph — not every one compiled
    // before it (BT-4375).
    let dependencies = dependency_edges(graph);
    let mut resolved = Vec::new();
    let otp_specs = super::path::OtpTypeSpecs::default();
    let still_built = super::still_built(project_root, root_manifest, options);
    for dep_name in &compilation_order {
        let node = &graph[dep_name];
        let is_direct = direct_dep_names.contains(dep_name.as_str());
        let position = super::path::GraphPosition {
            is_direct,
            via_chain: if is_direct {
                Vec::new()
            } else {
                compute_via_chain(dep_name, &direct_dep_names, graph)
            },
            fetched_from: fetched_from(project_root, lockfile, dep_name, &node.root),
        };
        let mut compiled = super::path::with_dependency_closure(
            &mut resolved,
            &dependencies,
            dep_name,
            |prior_deps| {
                if still_built.contains(dep_name) {
                    info!(dep = %dep_name, "Dependency is unchanged, not compiled again");
                    return super::path::index_compiled_dependency(
                        project_root,
                        &node.root,
                        dep_name,
                        prior_deps,
                    );
                }
                super::path::compile_dependency_in_graph(
                    project_root,
                    &node.root,
                    dep_name,
                    options,
                    prior_deps,
                    &otp_specs,
                    &position,
                )
            },
        )?;

        // Set transitivity metadata
        compiled.is_direct = direct_dep_names.contains(dep_name.as_str());
        if !compiled.is_direct {
            compiled.via_chain = compute_via_chain(dep_name, &direct_dep_names, graph);
        }

        resolved.push(compiled);
    }

    Ok(resolved)
}

/// The page of the repository that `lockfile` names for the dependency
/// `name`, and the commit. `None` for one that is built from somewhere else, whose entry is an
/// old one, and for a repository without a page.
fn fetched_from(
    project_root: &Utf8Path,
    lockfile: &Lockfile,
    name: &str,
    root: &Utf8Path,
) -> Option<FetchedFrom> {
    let checkout =
        beamtalk_core::build_layout::BuildLayout::new(project_root).dep_checkout_dir(name);
    if root != checkout {
        return None;
    }
    let locked = lockfile.get(name)?;
    Some(FetchedFrom {
        page: manifest::web_address_of_remote(&locked.url)?,
        commit: locked.resolved_sha.clone(),
    })
}

/// What [`discover_dependency_graph`] found.
struct Discovered {
    graph: BTreeMap<String, DepNode>,
    /// The lock entries produced along the way.
    new_lock_entries: Vec<LockEntry>,
    notes: Notes,
}

/// A package that is used in a higher version than before, or than
/// `beamtalk.toml` says, because another package needs that.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Raised {
    pub name: String,
    pub from: String,
    pub to: String,
    /// The package that needs it, and its version.
    pub by: (String, String),
}

impl std::fmt::Display for Raised {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let Self { name, from, to, by } = self;
        write!(f, "  {name} {from} -> {to} ({} {} needs {to})", by.0, by.1)
    }
}

/// A package that needs a version of an overridden one that it does not get.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Needs {
    by: (String, String),
    version: String,
}

impl Needs {
    /// The need of `by`, which names `asked`, unless `used` meets it. A local
    /// copy of version `0.5.2-dev` counts as `0.5.2`.
    pub(super) fn unmet(by: (&str, &str), asked: &str, used: &str) -> Option<Self> {
        let used = beamtalk_project::min_beamtalk::release(used);
        let met = compare_versions(used, asked).is_ge() && !fit::is_new_series(asked, used);
        (!met).then(|| Self {
            by: (by.0.to_string(), by.1.to_string()),
            version: asked.to_string(),
        })
    }
}

impl std::fmt::Display for Needs {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} {} needs {}", self.by.0, self.by.1, self.version)
    }
}

/// A package whose version `[overrides]` sets, against what others need.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Overridden {
    pub name: String,
    pub version: String,
    pub needs: Vec<Needs>,
}

impl std::fmt::Display for Overridden {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "  {} {} ({})",
            self.name,
            self.version,
            override_note(&self.needs)
        )
    }
}

/// `override; linear 0.1.5 needs 0.4.0`
pub(super) fn override_note(needs: &[Needs]) -> String {
    std::iter::once("override".to_string())
        .chain(needs.iter().map(ToString::to_string))
        .collect::<Vec<_>>()
        .join("; ")
}

/// What the user is told about the versions of a resolve.
#[derive(Debug, Default)]
pub(crate) struct Notes {
    pub raised: Vec<Raised>,
    pub overridden: Vec<Overridden>,
}

impl Notes {
    /// Every note, a line each.
    pub(crate) fn lines(&self) -> impl Iterator<Item = String> {
        let raised = self.raised.iter().map(ToString::to_string);
        raised.chain(self.overridden.iter().map(ToString::to_string))
    }
}

/// Fail when `[overrides]` names a package that is not in the graph: a typo, or
/// left over.
pub(crate) fn check_overrides_used(
    overrides: &Overrides,
    in_graph: impl Fn(&str) -> bool,
) -> Result<()> {
    let unused: Vec<String> = overrides
        .iter()
        .filter(|(name, _)| !in_graph(name))
        .map(|(name, _)| format!("'{name}'"))
        .collect();
    if unused.is_empty() {
        return Ok(());
    }
    miette::bail!(
        "[overrides] in beamtalk.toml has {}, but neither the project nor any of its \
         dependencies depends on it. Correct the name, or remove the entry.",
        unused.join(", ")
    )
}

/// Walk the root manifest's dependency graph against `lockfile`, fetching
/// whatever the lock does not pin; nothing is written to `beamtalk.lock` here.
/// `previous` is the lockfile as it was, which tells what a resolve raises.
///
/// Fails when the project or a package needs a newer Beamtalk, before anything
/// is compiled or locked, naming every such package at once (BT-6837).
fn discover_dependency_graph(
    env: &Env,
    project_root: &Utf8Path,
    root_manifest: &ParsedManifest,
    lockfile: &Lockfile,
    previous: &Lockfile,
) -> Result<Discovered> {
    let identity = registry::registry_identity(env, root_manifest.registry.as_ref());
    let (ctx, walked) = discover_with(
        env,
        project_root,
        root_manifest,
        lockfile,
        registry_versions(lockfile, &identity),
    );
    // Without a registry dependency there is no version to choose.
    if ctx.used.is_empty() || (walked.is_ok() && ctx.is_settled()) {
        return accept(env, ctx, walked, root_manifest, previous);
    }

    let resolution = match choose_versions(env, &ctx, root_manifest) {
        Ok(resolution) => resolution,
        Err(e) => return Err(walked.err().unwrap_or(e)),
    };
    for clash in &resolution.clashes {
        match &clash.kind {
            ClashKind::Circle(around) => bail_circle(around)?,
            ClashKind::With(second)
                if fit::judge(&clash.first.names, &second.names) == Fit::DifferentSeries =>
            {
                bail_series(
                    root_manifest,
                    &clash.package,
                    &[clash.first.clone(), second.clone()],
                )?;
            }
            // The walk says these in more detail.
            _ => {}
        }
    }
    // A version that will not be used may be why the walk failed.
    let same = ctx
        .used
        .iter()
        .all(|(name, version)| resolution.versions.get(name) == Some(version));
    if walked.is_err() && same {
        return accept(env, ctx, walked, root_manifest, previous);
    }
    let (ctx, walked) = discover_with(
        env,
        project_root,
        root_manifest,
        lockfile,
        resolution.versions,
    );
    if walked.is_ok() && !ctx.is_settled() {
        miette::bail!("The dependencies changed while they were being resolved. Try again.");
    }
    accept(env, ctx, walked, root_manifest, previous)
}

/// The registry versions in `lockfile` that come from the registry `identity`.
fn registry_versions(lockfile: &Lockfile, identity: &str) -> Versions {
    lockfile
        .packages
        .iter()
        .filter_map(|(name, entry)| {
            let locked = entry.registry_version.as_ref()?;
            (locked.registry.as_deref() == Some(identity))
                .then(|| (name.clone(), locked.version.clone()))
        })
        .collect()
}

/// Walk and fetch the graph with the versions in `chosen`.
fn discover_with<'a>(
    env: &Env,
    project_root: &'a Utf8Path,
    root_manifest: &'a ParsedManifest,
    lockfile: &'a Lockfile,
    mut chosen: Versions,
) -> (DiscoveryContext<'a>, Result<()>) {
    let root_name = root_manifest.package.name.clone();
    for (name, source) in root_manifest.overrides.iter() {
        if let DependencySource::Registry { version } = source {
            chosen.insert(name.to_string(), version.clone());
        }
    }
    // Newly resolved git/registry deps are collected so we can update the lockfile.
    let mut ctx = DiscoveryContext {
        sources: BTreeMap::new(),
        project_root,
        graph: BTreeMap::new(),
        discovery_stack: vec![root_name.clone()],
        lockfile,
        new_lock_entries: Vec::new(),
        // The registry is a property of the project being built, so the root
        // manifest's `[registry]` governs the whole graph — a transitive
        // dependency cannot redirect resolution to a registry of its own.
        registry_location: registry::resolve_registry_location(
            env,
            project_root,
            root_manifest.registry.as_ref(),
        ),
        registry_identity: registry::registry_identity(env, root_manifest.registry.as_ref()),
        checkouts: BTreeMap::new(),
        chosen,
        used: Versions::new(),
        named: BTreeMap::new(),
        overrides: &root_manifest.overrides,
        asked: BTreeMap::new(),
    };
    let walked = discover_deps(env, &mut ctx, project_root, &root_name, root_manifest, None);
    (ctx, walked)
}

/// Work out the versions of the whole graph without checking anything out.
fn choose_versions(
    env: &Env,
    ctx: &DiscoveryContext<'_>,
    root_manifest: &ParsedManifest,
) -> Result<fit::Resolution> {
    let registry = Registry {
        location: &ctx.registry_location,
        identity: ctx.registry_identity.clone(),
        index_root: registry::ensure_index(env, &ctx.registry_location, ctx.project_root, false)?,
        fresh: false,
    };
    let mut manifests = ReleaseManifests::new(
        env,
        ctx.project_root,
        registry,
        ctx.lockfile.clone(),
        git_exec::network_timeout(env),
    )?;
    let project = fit::Project {
        name: &root_manifest.package.name,
        root: ctx.project_root,
        dependencies: &root_manifest.dependencies,
        overrides: &root_manifest.overrides,
        beamtalk: None,
    };
    fit::resolve(&project, &Versions::new(), &mut manifests)
}

/// The result of the walk that counts, after the checks on what it uses.
fn accept(
    env: &Env,
    ctx: DiscoveryContext<'_>,
    walked: Result<()>,
    root_manifest: &ParsedManifest,
    previous: &Lockfile,
) -> Result<Discovered> {
    let supported = toolchain::enforce(
        env,
        &ctx.registry_location,
        ctx.project_root,
        ctx.too_new(root_manifest),
    );
    match (walked, supported) {
        (Ok(()), supported) => supported?,
        (Err(e), Ok(())) => return Err(e),
        // Both: the version is the likelier reason, the failure its cause.
        (Err(e), Err(too_new)) => return Err(e.wrap_err(too_new.to_string())),
    }
    for (name, named) in &ctx.named {
        if named
            .iter()
            .any(|by| fit::judge(&named[0].names, &by.names) == Fit::DifferentSeries)
        {
            bail_series(root_manifest, name, named)?;
        }
    }
    check_overrides_used(ctx.overrides, |name| ctx.graph.contains_key(name))?;
    let notes = Notes {
        raised: ctx.raised(root_manifest, previous),
        overridden: ctx.overridden().collect(),
    };
    Ok(Discovered {
        graph: ctx.graph,
        new_lock_entries: ctx.new_lock_entries,
        notes,
    })
}

/// The error for a package that is needed in more than one series.
fn bail_series(root_manifest: &ParsedManifest, name: &str, named: &[Requirer]) -> Result<()> {
    let mut named: Vec<(&Requirer, &str)> = named
        .iter()
        .filter_map(|by| Some((by, by.version()?)))
        .collect();
    named.sort_by(|a, b| compare_versions(b.1, a.1));
    let newest = named
        .first()
        .map_or("", |(_, version)| fit::series(version));
    let own_is_older = named
        .iter()
        .any(|(by, version)| by.chain.is_empty() && fit::series(version) != newest);
    named.dedup_by_key(|(_, version)| fit::series(version));
    let needs: Vec<String> = named
        .iter()
        .map(|(by, version)| {
            let who = match by.by() {
                Some((package, version)) => format!("'{package}' {version}"),
                None => format!("'{}'", root_manifest.package.name),
            };
            let series = fit::series(version);
            format!("{who} needs {version} or a later {series} release")
        })
        .collect();
    let way_out = if own_is_older {
        format!("`beamtalk deps upgrade {name}` moves your own pin.")
    } else {
        "`beamtalk deps upgrade` looks for versions that fit together.".to_string()
    };
    miette::bail!(
        "Version conflict for dependency '{name}':\n  {}\n\n\
         These series are not compatible, and a package can be in the graph only once. {way_out} \
         An entry in [overrides] uses one version anyway.",
        needs.join("\n  ")
    )
}

/// The error for packages that depend on each other, in the versions that are
/// used or in others that had to be read to choose them.
fn bail_circle(around: &[fit::InCircle]) -> Result<()> {
    let unused: Vec<String> = around
        .iter()
        .filter(|at| !at.used)
        .map(|at| {
            format!(
                "{} {}",
                at.package,
                at.version.as_deref().unwrap_or_default()
            )
        })
        .collect();
    let looked_at = if unused.is_empty() {
        String::new()
    } else {
        format!(
            "\n  Not used, but read to choose the versions: {}.",
            unused.join(", ")
        )
    };
    miette::bail!(
        "Circular dependency detected: {}\n  \
         A package cannot depend on itself, directly or transitively.{looked_at}\n  \
         An entry in [overrides] can put another version of one of them in its place.",
        fit::way_round(around)
    )
}

/// What `deps update` asks the resolver to forget before re-resolving.
pub(crate) enum Unlock<'a> {
    /// No entry: keep every pin and only fetch and pin what the lock lacks.
    /// `deps add` uses it to pin the closure of the dependency it just
    /// added (BT-5390).
    Nothing,
    /// Every git and registry lock entry.
    All,
    /// `name` and everything it pulls in that no *other* direct dependency
    /// also reaches. A shared transitive stays pinned unless the new version
    /// of `name` asks for something different, which the resolver then
    /// re-resolves (or rejects as a version conflict) on its own.
    Subtree(&'a str),
    /// No entry, like [`Unlock::Nothing`], but entries nothing reaches any
    /// more are removed. `deps upgrade` uses it: a changed registry pin is
    /// re-resolved because the lock names another version, and everything
    /// else keeps its commit.
    Prune,
}

/// The outcome of [`relock_dependency_graph`].
pub(crate) struct Relocked {
    /// The lockfile to write: unlocked entries re-resolved, everything else
    /// untouched, entries the graph no longer reaches removed.
    pub lockfile: Lockfile,
    /// Names the root manifest reaches, direct and transitive.
    pub reachable: std::collections::BTreeSet<String>,
    /// What to tell the user about the versions.
    pub notes: Notes,
}

/// Re-resolve part of the dependency graph for `beamtalk deps update`
/// (BT-4920), without compiling anything or touching `beamtalk.lock`.
///
/// Entries selected by `unlock` are dropped from the lock, then the whole
/// graph is rediscovered: unlocked entries are fetched afresh, the rest is
/// honoured exactly as `beamtalk build` honours it. Walking the whole graph
/// (not just the updated subtree) is what lets a single-version conflict with
/// another dependent surface here, before anything is written.
///
/// `root_manifest` is the project's manifest, which `deps upgrade` has not
/// written yet.
///
/// Lock entries nothing reaches any more are removed: for `Unlock::All` and
/// `Unlock::Prune` any such entry, for `Unlock::Subtree` only those the updated package used to
/// pull in (a package dropped by its new version).
pub(crate) fn relock_dependency_graph(
    env: &Env,
    project_root: &Utf8Path,
    root_manifest: &ParsedManifest,
    unlock: &Unlock<'_>,
) -> Result<Relocked> {
    let previous = Lockfile::read(project_root)?.unwrap_or_default();
    let mut lockfile = previous.clone();

    let (unlocked, candidates_for_removal): (Vec<String>, Vec<String>) = match unlock {
        Unlock::Nothing => (Vec::new(), Vec::new()),
        Unlock::Prune => (Vec::new(), lockfile.packages.keys().cloned().collect()),
        Unlock::All => {
            let all: Vec<String> = lockfile.packages.keys().cloned().collect();
            (all.clone(), all)
        }
        Unlock::Subtree(target) => {
            let others: Vec<&str> = root_manifest
                .dependencies
                .keys()
                .map(String::as_str)
                .filter(|n| n != target)
                .collect();
            let shared = locked_subtree(project_root, root_manifest, &others);
            let subtree = locked_subtree(project_root, root_manifest, &[target]);
            let unlocked = subtree
                .iter()
                .filter(|n| !shared.contains(*n) || *n == target)
                .cloned()
                .collect();
            (unlocked, subtree.into_iter().collect())
        }
    };
    for name in &unlocked {
        lockfile.packages.remove(name);
    }

    let Discovered {
        graph,
        new_lock_entries,
        notes,
    } = discover_dependency_graph(env, project_root, root_manifest, &lockfile, &previous)?;
    for entry in new_lock_entries {
        lockfile.insert(entry);
    }

    let reachable: std::collections::BTreeSet<String> = graph.keys().cloned().collect();
    for name in candidates_for_removal {
        if !reachable.contains(&name) {
            lockfile.packages.remove(&name);
        }
    }
    Ok(Relocked {
        lockfile,
        reachable,
        notes,
    })
}

/// Names reachable from `roots` (inclusive) by following the dependency
/// declarations of the checkouts already on disk. A package with no checkout
/// contributes only itself; path dependencies are followed through their
/// directories so git/registry packages below them are found too.
fn locked_subtree(
    project_root: &Utf8Path,
    root_manifest: &ParsedManifest,
    roots: &[&str],
) -> std::collections::BTreeSet<String> {
    let layout = beamtalk_core::build_layout::BuildLayout::new(project_root);
    let dir_of = |parent: &Utf8Path, name: &str, source: &DependencySource| match root_manifest
        .overrides
        .get(name)
    {
        Some(source) => dependency_dir(project_root, &layout, name, source),
        None => dependency_dir(parent, &layout, name, source),
    };
    let mut seen = std::collections::BTreeSet::new();
    let mut stack: Vec<(String, Utf8PathBuf)> = Vec::new();
    for name in roots {
        let own = root_manifest.dependencies.get(*name).map(|s| &s.source);
        // An override can be of a package that the project does not name.
        if let Some(source) = own.or(root_manifest.overrides.get(name)) {
            stack.push(((*name).to_string(), dir_of(project_root, name, source)));
        }
    }
    while let Some((name, dir)) = stack.pop() {
        if !seen.insert(name.clone()) {
            continue;
        }
        let Ok(manifest) = manifest::parse_dependency_manifest_full(&dir.join("beamtalk.toml"))
        else {
            debug!(dep = %name, %dir, "No readable manifest in checkout; not following its dependencies");
            continue;
        };
        for (dep_name, spec) in &manifest.dependencies {
            stack.push((dep_name.clone(), dir_of(&dir, dep_name, &spec.source)));
        }
    }
    seen
}

fn dependency_dir(
    parent_dir: &Utf8Path,
    layout: &beamtalk_core::build_layout::BuildLayout,
    name: &str,
    source: &DependencySource,
) -> Utf8PathBuf {
    match source {
        DependencySource::Path { path } => Utf8Path::from_path(path).map_or_else(
            || parent_dir.to_path_buf(),
            |p| canonicalize_dep_path(parent_dir, p),
        ),
        DependencySource::Git { .. } | DependencySource::Registry { .. } => {
            layout.dep_checkout_dir(name)
        }
    }
}

/// Compute the "via" chain from the root package to a transitive dependency.
///
/// Uses BFS over the dependency graph starting from the root's direct
/// dependencies. Returns the intermediate package names that form the
/// shortest path from a direct dependency to the target.
///
/// For example, if `my_app -> json -> utils`, returns `["json"]` for target `utils`.
fn compute_via_chain(
    target: &str,
    direct_dep_names: &std::collections::HashSet<&str>,
    graph: &BTreeMap<String, DepNode>,
) -> Vec<String> {
    use std::collections::{HashSet, VecDeque};

    // BFS starting from the root's direct dependencies
    let mut queue: VecDeque<(&str, Vec<String>)> = VecDeque::new();
    let mut visited: HashSet<&str> = HashSet::new();

    // Seed in name order, not `HashSet` order, so the chain reported for a
    // package reachable through several direct dependencies is stable: the
    // lexicographically first direct dependency that leads to it (shortest
    // path first, then name order within a level).
    let mut direct_sorted: Vec<&str> = direct_dep_names.iter().copied().collect();
    direct_sorted.sort_unstable();
    for direct_name in direct_sorted {
        if let Some(node) = graph.get(direct_name) {
            // Check if this direct dep itself depends on the target
            if node.deps.iter().any(|d| d == target) {
                return vec![direct_name.to_string()];
            }
            queue.push_back((direct_name, vec![direct_name.to_string()]));
            visited.insert(direct_name);
        }
    }

    while let Some((current, path)) = queue.pop_front() {
        if let Some(node) = graph.get(current) {
            for dep in &node.deps {
                if dep == target {
                    return path;
                }
                if visited.insert(dep) {
                    let mut new_path = path.clone();
                    new_path.push(dep.clone());
                    queue.push_back((dep, new_path));
                }
            }
        }
    }

    Vec::new()
}

/// A package's first-seen source and who asked for it (for error messages).
struct SeenSource {
    id: SourceId,
    requirer: String,
    description: String,
}

/// Mutable state accumulated during dependency graph discovery.
struct DiscoveryContext<'a> {
    /// First-seen source of each package name.
    sources: BTreeMap<String, SeenSource>,
    project_root: &'a Utf8Path,
    graph: BTreeMap<String, DepNode>,
    discovery_stack: Vec<String>,
    lockfile: &'a Lockfile,
    /// Lock entries produced during this walk, written back once discovery
    /// completes.
    new_lock_entries: Vec<LockEntry>,
    /// Where registry dependencies resolve from, taken from the root manifest.
    registry_location: RegistryLocation,
    /// The stable identity of `registry_location`, recorded on lock entries
    /// and compared against on later builds. Distinct from
    /// `registry_location.to_string()` — see [`registry::registry_identity`].
    registry_identity: String,
    /// Every checkout reached, and whether it came from the registry, noted
    /// before its manifest is validated: the `min-beamtalk` check covers a
    /// package this toolchain cannot even read (BT-6837).
    checkouts: BTreeMap<String, (Utf8PathBuf, bool)>,
    /// The registry versions to use. A package that is not in it is used in the
    /// version that the walk meets first.
    chosen: Versions,
    /// The registry versions used.
    used: Versions,
    /// Everyone who names a package from the registry.
    named: BTreeMap<String, Vec<Requirer>>,
    /// The project's `[overrides]`.
    overrides: &'a Overrides,
    /// Everyone who names an overridden package from the registry, with the
    /// version in the manifest.
    asked: BTreeMap<String, Vec<Requirer>>,
}

impl DiscoveryContext<'_> {
    /// Whether every registry package is used in the highest version named. For
    /// one that is not in `chosen`, all have to name that version: a lower one
    /// was not read, and could be part of a circle.
    fn is_settled(&self) -> bool {
        self.used.iter().all(|(name, used)| {
            let mut versions = self.named[name].iter().filter_map(Requirer::version);
            if self.chosen.contains_key(name) {
                fit::highest(versions) == Some(used)
            } else {
                versions.all(|version| version == used)
            }
        })
    }

    /// The package on top of the stack, which names `version` of another one.
    fn requirer(&self, version: &str) -> Requirer {
        let chain = self.discovery_stack[1..]
            .iter()
            .map(|name| {
                let version = self.graph.get(name).map(|node| node.version.clone());
                (name.clone(), version.unwrap_or_default())
            })
            .collect();
        Requirer {
            chain,
            names: SourceId::Registry(version.to_string()),
        }
    }

    /// Note what the package on top of the stack says about `dep_name`, which
    /// is overridden.
    fn note_overridden(&mut self, dep_name: &str, source: &DependencySource) {
        if let DependencySource::Registry { version } = source {
            let requirer = self.requirer(version);
            self.asked
                .entry(dep_name.to_string())
                .or_default()
                .push(requirer);
        }
    }

    /// The overrides that give a package something else than it accepts.
    fn overridden(&self) -> impl Iterator<Item = Overridden> {
        self.asked.iter().filter_map(|(name, asked)| {
            let used = &self.graph.get(name)?.version;
            let needs: Vec<Needs> = asked
                .iter()
                .filter_map(|by| Needs::unmet(by.by()?, by.version()?, used))
                .collect();
            (!needs.is_empty()).then(|| Overridden {
                name: name.clone(),
                version: used.clone(),
                needs,
            })
        })
    }

    /// Note that the package on top of the stack names `version` of `dep_name`,
    /// and return the version to use.
    fn name_version(&mut self, dep_name: &str, version: &str) -> String {
        let requirer = self.requirer(version);
        self.named
            .entry(dep_name.to_string())
            .or_default()
            .push(requirer);
        let chosen = self.chosen.get(dep_name).map_or(version, String::as_str);
        self.used
            .entry(dep_name.to_string())
            .or_insert_with(|| chosen.to_string())
            .clone()
    }

    /// What another package raised: from the project's own pin, or for a
    /// package that the project does not name from the version in `previous`.
    /// Nothing for what `previous` has already.
    fn raised(&self, root_manifest: &ParsedManifest, previous: &Lockfile) -> Vec<Raised> {
        let before = registry_versions(previous, &self.registry_identity);
        self.used
            .iter()
            .filter(|(name, _)| self.overrides.get(name).is_none())
            .filter(|(name, to)| before.get(*name) != Some(to))
            .filter_map(|(name, to)| {
                let own = root_manifest.dependencies.get(name);
                let from = match own.map(|spec| &spec.source) {
                    Some(DependencySource::Registry { version }) => version,
                    _ => before.get(name)?,
                };
                if compare_versions(from, to) != std::cmp::Ordering::Less {
                    return None;
                }
                let by = self.named[name]
                    .iter()
                    .find(|by| by.version() == Some(to.as_str()))?
                    .by()?;
                Some(Raised {
                    name: name.clone(),
                    from: from.clone(),
                    to: to.clone(),
                    by: (by.0.to_string(), by.1.to_string()),
                })
            })
            .collect()
    }

    /// The packages found so far that need a newer Beamtalk (BT-6837).
    fn too_new(&self, root_manifest: &ParsedManifest) -> Vec<min_beamtalk::TooNew> {
        // A registry package was named with a version, by everyone who has it.
        let named_by = |name: &String| match self.named.get(name) {
            Some(named) => named
                .iter()
                .map(|by| {
                    let package = by.by().map(|(package, _)| package.to_string());
                    (package, by.version().map(str::to_string))
                })
                .collect(),
            None => self
                .graph
                .values()
                .filter(|node| node.deps.contains(name))
                .map(|node| (Some(node.name.clone()), None))
                .chain(
                    root_manifest
                        .dependencies
                        .contains_key(name)
                        .then_some((None, None)),
                )
                .collect(),
        };
        let dependencies: Vec<min_beamtalk::CheckedDependency> = self
            .checkouts
            .iter()
            .map(
                |(name, (root, from_registry))| min_beamtalk::CheckedDependency {
                    name: name.clone(),
                    root: root.clone(),
                    from_registry: *from_registry,
                    named_by: match self.overrides.get(name) {
                        // The project's own doing, whoever else names it.
                        Some(_) => vec![(None, None)],
                        None => named_by(name),
                    },
                },
            )
            .collect();
        min_beamtalk::too_new(
            crate::commands::build_stamp::current_beamtalk_version(),
            self.project_root,
            &dependencies,
        )
    }
}

/// Record `id` as the source of `dep_name`, or fail if a different source was
/// already recorded for that name. Runs *before* anything is fetched, so a
/// conflicting requirer cannot clobber the first one's checkout or lock entry.
///
/// Returns `true` when this exact source was already seen (nothing to do).
fn check_source_conflict(
    ctx: &mut DiscoveryContext<'_>,
    dep_name: &str,
    id: SourceId,
    description: &str,
    parent_name: &str,
) -> Result<bool> {
    if let Some(seen) = ctx.sources.get(dep_name) {
        // Two series are only a conflict once the versions are settled: the
        // package that names one of them may itself be replaced.
        if fit::judge(&seen.id, &id) != Fit::DifferentSources {
            return Ok(true);
        }
        miette::bail!(
            "Source conflict for dependency '{dep_name}':\n  \
             '{parent_name}' requires it from {description}\n  \
             '{}' requires it from {}\n\n  \
             Beamtalk enforces a single-version policy: each package name resolves from \
             exactly one source. Align the dependency declarations to resolve this conflict.",
            seen.requirer,
            seen.description,
        );
    }
    ctx.sources.insert(
        dep_name.to_string(),
        SeenSource {
            id,
            requirer: parent_name.to_string(),
            description: description.to_string(),
        },
    );
    Ok(false)
}

/// Fail with the cycle path if `dep_name` is already on the discovery stack,
/// i.e. a package being discovered depends on itself, directly or transitively.
fn check_not_circular(ctx: &DiscoveryContext<'_>, dep_name: &str) -> Result<()> {
    let Some(cycle_start) = ctx.discovery_stack.iter().position(|n| n == dep_name) else {
        return Ok(());
    };
    let cycle_path: Vec<&str> = ctx.discovery_stack[cycle_start..]
        .iter()
        .map(String::as_str)
        .chain(std::iter::once(dep_name))
        .collect();
    miette::bail!(
        "Circular dependency detected: {}\n  \
         A package cannot depend on itself, directly or transitively.",
        cycle_path.join(" -> ")
    );
}

/// The checkout of a package fetched from git or a registry, which bounds the
/// path dependencies it (and any path dependency inside it) may declare.
#[derive(Clone, Copy)]
struct FetchedScope<'a> {
    /// The fetched package's name.
    package: &'a str,
    /// Its checkout, `_build/deps/<package>`.
    root: &'a Utf8Path,
}

/// Refuse a path dependency that a fetched package declares but that resolves
/// outside that package's own checkout (BT-5402).
///
/// A git or registry package is third-party code; its manifest must not be
/// able to make the consumer compile and link an arbitrary directory on the
/// user's machine (`path = "/home/me/other"` or `path = "../../../.."`). Path
/// dependencies the root project declares, and path dependencies of those,
/// are the user's own choice and are not checked (`scope` is `None`).
///
/// The rule itself is [`path_dep_within_checkout`], shared with the offline walk.
fn check_path_dep_in_scope(
    scope: Option<FetchedScope<'_>>,
    dep_name: &str,
    parent_name: &str,
    declared: &Utf8Path,
    dep_root: &Utf8Path,
) -> Result<()> {
    let Some(scope) = scope else {
        return Ok(());
    };
    if path_dep_within_checkout(scope.root, dep_root) {
        return Ok(());
    }
    miette::bail!(
        "Dependency '{dep_name}' (required by '{parent_name}') is a path dependency \
         outside the checkout of '{package}': path = \"{declared}\".\n\n  \
         '{package}' was fetched from git or a registry, so its path dependencies \
         may only point inside its own checkout. Building it would compile a \
         directory elsewhere on this machine into your project, so it was refused. \
         Report this to the maintainer of '{package}'.",
        package = scope.package,
    );
}

/// Recursively discover dependencies by walking manifests.
///
/// Builds the `graph` map of all packages found in the transitive closure.
/// Detects cycles via `discovery_stack` and version conflicts via stored versions.
/// Git dependencies that haven't been cloned yet are automatically fetched.
fn discover_deps(
    env: &Env,
    ctx: &mut DiscoveryContext<'_>,
    parent_root: &Utf8Path,
    parent_name: &str,
    parent_manifest: &ParsedManifest,
    scope: Option<FetchedScope<'_>>,
) -> Result<()> {
    for (dep_name, spec) in &parent_manifest.dependencies {
        // Before any source handling: the git/registry diamond skip below
        // would otherwise return past a cycle back to a package already in
        // the graph, leaving only the topological sort's vaguer error (BT-5186).
        check_not_circular(ctx, dep_name)?;
        match ctx.overrides.get(dep_name) {
            Some(source) => {
                ctx.note_overridden(dep_name, &spec.source);
                let base = ctx.project_root;
                discover_dep(env, ctx, base, parent_name, dep_name, source, None)?;
            }
            None => discover_dep(
                env,
                ctx,
                parent_root,
                parent_name,
                dep_name,
                &spec.source,
                scope,
            )?,
        }
    }
    Ok(())
}

/// Fetch `dep_name` from `source`, whose path starts at `base`, and discover
/// what it depends on.
fn discover_dep(
    env: &Env,
    ctx: &mut DiscoveryContext<'_>,
    base: &Utf8Path,
    parent_name: &str,
    dep_name: &str,
    source: &DependencySource,
    scope: Option<FetchedScope<'_>>,
) -> Result<()> {
    match source {
        DependencySource::Path { path } => {
            let relative_utf8 = Utf8Path::from_path(path).ok_or_else(|| {
                miette::miette!(
                    "Dependency '{dep_name}': {}",
                    beamtalk_process::utf8_path::not_utf8(path)
                )
            })?;
            let dep_root = canonicalize_dep_path(base, relative_utf8);
            check_path_dep_in_scope(scope, dep_name, parent_name, relative_utf8, &dep_root)?;

            // Path sources are checked inside `discover_single_dep`, after
            // the version comparison, so differing versions still report
            // as a version conflict.
            discover_single_dep(
                env,
                ctx,
                dep_name,
                &dep_root,
                &format!("path: {relative_utf8}"),
                parent_name,
                Some(SourceId::Path(dep_root.clone())),
                scope,
            )?;
        }
        DependencySource::Git { url, reference } => {
            // Always resolve via resolve_git_dep so existing checkouts are
            // verified against the lockfile SHA / requested ref. The function
            // already skips re-cloning when verify_checkout matches.
            // A diamond: the same source already resolved and discovered
            // by another requirer. Re-resolving would re-verify/clone the
            // checkout and push a duplicate lock entry (BT-5133).
            if check_source_conflict(
                ctx,
                dep_name,
                SourceId::git(url, reference),
                &format!("git: {url}"),
                parent_name,
            )? {
                return Ok(());
            }
            let lock_entry = ctx.lockfile.get(dep_name);
            let resolved = super::git::resolve_git_dep(
                env,
                dep_name,
                url,
                reference,
                ctx.project_root,
                lock_entry,
            )
            .wrap_err_with(|| {
                format!(
                    "Failed to resolve git dependency '{dep_name}' \
                     (required by '{parent_name}')"
                )
            })?;
            let checkout_root = resolved.checkout_path.clone();
            ctx.new_lock_entries.push(LockEntry {
                name: resolved.name.clone(),
                url: resolved.url.clone(),
                reference: resolved.reference.clone(),
                resolved_sha: resolved.resolved_sha.clone(),
                registry_version: None,
            });

            discover_single_dep(
                env,
                ctx,
                dep_name,
                &checkout_root,
                &format!("git: {url}"),
                parent_name,
                None,
                Some(FetchedScope {
                    package: dep_name,
                    root: &checkout_root,
                }),
            )?;
        }
        DependencySource::Registry { version } => {
            let used = ctx.name_version(dep_name, version);
            if check_source_conflict(
                ctx,
                dep_name,
                SourceId::Registry(version.clone()),
                &format!("registry: {version}"),
                parent_name,
            )? {
                return Ok(());
            }
            let checkout_root = resolve_registry_dep(env, ctx, dep_name, &used, parent_name)?;

            discover_single_dep(
                env,
                ctx,
                dep_name,
                &checkout_root,
                &format!("registry: {used}"),
                parent_name,
                None,
                Some(FetchedScope {
                    package: dep_name,
                    root: &checkout_root,
                }),
            )?;
        }
    }
    Ok(())
}

/// Resolve a registry dependency to an on-disk checkout.
///
/// Takes the `(git url, tag)` straight from the lockfile when it already
/// records this exact version *from the currently configured registry* — so
/// a locked build never touches the registry index. Otherwise the index is
/// consulted, then the release is fetched through the ordinary git machinery
/// and the checked-out package's own declared version is validated against
/// the request.
fn resolve_registry_dep(
    env: &Env,
    ctx: &mut DiscoveryContext<'_>,
    dep_name: &str,
    version: &str,
    parent_name: &str,
) -> Result<Utf8PathBuf> {
    let locked = ctx.lockfile.get(dep_name);

    // Fast path: the lockfile already pins this exact version *from this
    // registry*, so we can go straight to the git checkout without reading
    // (or fetching) the index.
    //
    // The registry comparison matters as much as the version one:
    // without it, a lock entry produced by a since-abandoned registry (env
    // var unset, `[registry] url` edited, or a mirror swapped in) would keep
    // satisfying every build from the old registry's git URL forever — the
    // new registry would never be consulted.
    //
    // The lock entry is forwarded to `resolve_git_dep` *only* on that hit.
    // On a miss the entry is deliberately dropped: it pins the previously
    // resolved SHA, and `resolve_git_dep` reuses an existing checkout whose
    // HEAD matches that SHA without looking at the reference we pass. Keeping
    // it across a version or registry change would leave the old checkout in
    // place while we believe we fetched the new one.
    let (url, reference, lock_entry) = match locked {
        Some(entry)
            if entry.registry_version.as_ref().is_some_and(|rv| {
                rv.version == version
                    && rv.registry.as_deref() == Some(ctx.registry_identity.as_str())
            }) =>
        {
            debug!(dep = %dep_name, version, "Registry dependency satisfied from lockfile");
            (entry.url.clone(), entry.reference.clone(), locked)
        }
        _ => {
            let release = registry::resolve_release(
                env,
                ctx.project_root,
                &ctx.registry_location,
                dep_name,
                version,
            )
            .wrap_err_with(|| {
                format!(
                    "Failed to resolve registry dependency '{dep_name}' \
                             (required by '{parent_name}')"
                )
            })?;
            (release.git, GitReference::Tag(release.tag), None)
        }
    };

    let resolved = super::git::resolve_git_dep(
        env,
        dep_name,
        &url,
        &reference,
        ctx.project_root,
        lock_entry,
    )
    .wrap_err_with(|| {
        format!(
            "Failed to fetch registry dependency '{dep_name}' {version} \
             (required by '{parent_name}')"
        )
    })?;

    ctx.checkouts
        .insert(dep_name.to_string(), (resolved.checkout_path.clone(), true));
    validate_checkout_version(dep_name, version, &resolved.checkout_path, &url, &reference)?;

    let checkout_root = resolved.checkout_path.clone();
    ctx.new_lock_entries.push(LockEntry {
        name: resolved.name,
        url: resolved.url,
        reference: resolved.reference,
        resolved_sha: resolved.resolved_sha,
        registry_version: Some(RegistryVersion {
            version: version.to_string(),
            registry: Some(ctx.registry_identity.clone()),
        }),
    });

    Ok(checkout_root)
}

/// Check that a fetched registry package declares the version we asked for.
///
/// Guards against a registry index that points a version at the wrong tag, and
/// against a package whose tag and `beamtalk.toml` have drifted apart — either
/// would otherwise silently build the wrong code.
///
/// `pub(crate)` so `deps add` (`cli.rs`) can run the same check
/// immediately when adding a registry dependency, rather than only
/// discovering a bad index entry on the next `beamtalk build`.
pub(crate) fn validate_checkout_version(
    dep_name: &str,
    requested: &str,
    checkout_path: &Utf8Path,
    url: &str,
    reference: &GitReference,
) -> Result<()> {
    let manifest_path = checkout_path.join("beamtalk.toml");
    let manifest = manifest::parse_dependency_manifest_full(&manifest_path)
        .wrap_err_with(|| {
            format!("Failed to read the manifest of registry dependency '{dep_name}'")
        })?
        .package;

    if manifest.version != requested {
        let (_, tag) = reference.kind_and_value();
        miette::bail!(
            "Registry dependency '{dep_name}' version mismatch.\n  \
             Requested: '{requested}' (from [dependencies] in beamtalk.toml)\n  \
             Found:     '{}' (in {manifest_path})\n\n  \
             The registry points version '{requested}' at '{tag}' in {url}, but that \
             tag's package declares a different version. This is a packaging error — \
             report it to the package maintainer.",
            manifest.version
        );
    }

    Ok(())
}

/// The one name rule for a dependency: the package found must call itself
/// what the `[dependencies]` key calls it. `build` applies it on every walk and
/// `deps add` before it writes anything (BT-5399, BT-5403).
pub(crate) fn check_package_name(
    dep_name: &str,
    parent_name: &str,
    found_name: &str,
    manifest_path: &Utf8Path,
) -> Result<()> {
    if found_name != dep_name {
        miette::bail!(
            "Dependency '{dep_name}' has mismatched package name (required by '{parent_name}').\n  \
             Expected: '{dep_name}' (from [dependencies] key)\n  \
             Found: '{found_name}' (in {manifest_path})"
        );
    }
    Ok(())
}

/// Discover a single dependency from its root directory.
///
/// Validates the manifest and checks version conflicts (the caller,
/// [`discover_deps`], has already ruled out a cycle),
/// then recurses into the dependency's own dependencies.
#[allow(clippy::too_many_arguments)] // one per facet of the edge being walked
fn discover_single_dep(
    env: &Env,
    ctx: &mut DiscoveryContext<'_>,
    dep_name: &str,
    dep_root: &Utf8Path,
    source_description: &str,
    parent_name: &str,
    source: Option<SourceId>,
    scope: Option<FetchedScope<'_>>,
) -> Result<()> {
    // Validate directory exists
    if !dep_root.exists() {
        miette::bail!(
            "Dependency '{dep_name}' (required by '{parent_name}') directory does not exist: {dep_root}"
        );
    }

    // Validate manifest exists
    let dep_manifest_path = dep_root.join("beamtalk.toml");
    if !dep_manifest_path.exists() {
        miette::bail!(
            "Dependency '{dep_name}' (required by '{parent_name}') is missing beamtalk.toml: {dep_manifest_path}"
        );
    }

    ctx.checkouts
        .entry(dep_name.to_string())
        .or_insert_with(|| (dep_root.to_path_buf(), false));
    let dep_manifest = manifest::parse_dependency_manifest_full(&dep_manifest_path)
        .wrap_err_with(|| format!("Failed to parse manifest for dependency '{dep_name}'"))?;

    check_package_name(
        dep_name,
        parent_name,
        &dep_manifest.package.name,
        &dep_manifest_path,
    )?;

    // Single-version policy: if we've already seen this package, check version matches
    if let Some(existing) = ctx.graph.get(dep_name) {
        if existing.version != dep_manifest.package.version {
            miette::bail!(
                "Version conflict for dependency '{dep_name}':\n  \
                 Version '{}' required (from {source_description})\n  \
                 Version '{}' already resolved (from {})\n\n  \
                 Beamtalk enforces a single-version policy: each package name may appear \
                 at most once in the resolved dependency graph. Align the versions to resolve \
                 this conflict.",
                dep_manifest.package.version,
                existing.version,
                existing.source_description,
            );
        }
        if let Some(id) = source {
            check_source_conflict(ctx, dep_name, id, source_description, parent_name)?;
        }
        // Same version, same package — already discovered, skip
        debug!(dep = %dep_name, "Dependency already discovered with matching version, skipping");
        return Ok(());
    }

    if let Some(id) = source {
        check_source_conflict(ctx, dep_name, id, source_description, parent_name)?;
    }

    let dep_deps: Vec<String> = dep_manifest.dependencies.keys().cloned().collect();
    let has_transitive_deps = !dep_manifest.dependencies.is_empty();

    ctx.graph.insert(
        dep_name.to_string(),
        DepNode {
            name: dep_name.to_string(),
            version: dep_manifest.package.version.clone(),
            root: dep_root.to_path_buf(),
            deps: dep_deps,
            source_description: source_description.to_string(),
        },
    );

    // Recurse into this dependency's own dependencies
    if has_transitive_deps {
        ctx.discovery_stack.push(dep_name.to_string());
        discover_deps(env, ctx, dep_root, dep_name, &dep_manifest, scope)?;
        ctx.discovery_stack.pop();
    }

    Ok(())
}

/// Orders the discovered dependency graph for compilation (leaves first, root's
/// direct deps last), via [`beamtalk_core::compilation::dep_order::topological_order`] — the
/// order the fresh-deps and offline paths reproduce. The root package itself is
/// NOT included in the output.
///
/// # Errors
///
/// Returns an error if a cycle is detected (should not happen if `discover_deps`
/// already checked, but this is a safety net).
fn topological_sort(graph: &BTreeMap<String, DepNode>, root_name: &str) -> Result<Vec<String>> {
    beamtalk_core::compilation::dep_order::topological_order(&dependency_edges(graph), root_name)
}

/// Each package's direct-dependency names — the graph's edges.
fn dependency_edges(graph: &BTreeMap<String, DepNode>) -> BTreeMap<String, Vec<String>> {
    graph
        .iter()
        .map(|(name, node)| (name.clone(), node.deps.clone()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::super::test_support::*;
    use super::*;
    use crate::commands::test_support::run_git;
    use crate::commands::util::to_forward_slash;
    use std::fs;
    use tempfile::TempDir;

    #[test]
    fn a_fetched_dependency_has_the_page_and_the_commit_of_its_lock_entry() {
        let mut lockfile = Lockfile::new();
        lockfile.insert(LockEntry {
            name: "http".to_string(),
            url: "https://token@example.test/me/http.git".to_string(),
            reference: GitReference::Tag("v0.1.0".to_string()),
            resolved_sha: "0".repeat(40),
            registry_version: None,
        });
        let page = |name: &str, root: &str| {
            fetched_from("/app".into(), &lockfile, name, &Utf8PathBuf::from(root))
        };
        assert_eq!(
            page("http", "/app/_build/deps/http"),
            Some(FetchedFrom {
                page: "https://example.test/me/http".to_string(),
                commit: "0".repeat(40),
            })
        );
        assert_eq!(page("other", "/app/_build/deps/other"), None);
        // Overridden with a directory: the lock file still has the old entry.
        assert_eq!(page("http", "/work/http"), None);
    }

    #[test]
    fn test_topological_sort_linear_chain() {
        // C <- B <- A (A depends on B, B depends on C)
        let mut graph = BTreeMap::new();
        graph.insert(
            "pkg_c".to_string(),
            DepNode {
                name: "pkg_c".to_string(),
                version: "0.1.0".to_string(),
                root: Utf8PathBuf::from("test-fixtures/pkg_c"),
                deps: vec![],
                source_description: "path: ../pkg_c".to_string(),
            },
        );
        graph.insert(
            "pkg_b".to_string(),
            DepNode {
                name: "pkg_b".to_string(),
                version: "0.1.0".to_string(),
                root: Utf8PathBuf::from("test-fixtures/pkg_b"),
                deps: vec!["pkg_c".to_string()],
                source_description: "path: ../pkg_b".to_string(),
            },
        );

        let order = topological_sort(&graph, "my_app").unwrap();
        assert_eq!(order, vec!["pkg_c", "pkg_b"]);
    }

    #[test]
    fn test_topological_sort_diamond() {
        // Diamond: A -> B, A -> C, B -> D, C -> D
        let mut graph = BTreeMap::new();
        graph.insert(
            "d".to_string(),
            DepNode {
                name: "d".to_string(),
                version: "0.1.0".to_string(),
                root: Utf8PathBuf::from("test-fixtures/d"),
                deps: vec![],
                source_description: "path: ../d".to_string(),
            },
        );
        graph.insert(
            "b".to_string(),
            DepNode {
                name: "b".to_string(),
                version: "0.1.0".to_string(),
                root: Utf8PathBuf::from("test-fixtures/b"),
                deps: vec!["d".to_string()],
                source_description: "path: ../b".to_string(),
            },
        );
        graph.insert(
            "c".to_string(),
            DepNode {
                name: "c".to_string(),
                version: "0.1.0".to_string(),
                root: Utf8PathBuf::from("test-fixtures/c"),
                deps: vec!["d".to_string()],
                source_description: "path: ../c".to_string(),
            },
        );

        let order = topological_sort(&graph, "a").unwrap();
        // D must come before B and C
        let d_pos = order.iter().position(|x| x == "d").unwrap();
        let b_pos = order.iter().position(|x| x == "b").unwrap();
        let c_pos = order.iter().position(|x| x == "c").unwrap();
        assert!(d_pos < b_pos, "d must be compiled before b");
        assert!(d_pos < c_pos, "d must be compiled before c");
        assert_eq!(order.len(), 3);
    }

    #[test]
    fn test_circular_dependency_detection() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();

        // Create A and B that depend on each other
        let a_dir = temp.path().join("pkg_a");
        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&a_dir).unwrap();
        fs::create_dir_all(&b_dir).unwrap();

        // B depends on A
        let a_path_str = to_forward_slash(a_dir.to_str().unwrap());
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_a = {{ path = "{a_path_str}" }}"#
            ),
        );

        // A depends on B
        let b_path_str = to_forward_slash(b_dir.to_str().unwrap());
        write_manifest(
            &a_dir,
            "pkg_a",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_b = {{ path = "{b_path_str}" }}"#
            ),
        );

        // Root depends on A
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_a = {{ path = "{a_path_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Circular") || err.contains("circular"),
            "Should detect circular dependency: {err}"
        );
        // Should show the cycle path
        assert!(err.contains("->"), "Should show the cycle path: {err}");
    }

    #[test]
    fn test_version_conflict_detection() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();

        // Create shared dep at version 0.1.0
        let shared_v1_dir = temp.path().join("shared_v1");
        fs::create_dir_all(&shared_v1_dir).unwrap();
        write_manifest(&shared_v1_dir, "shared", "0.1.0", "");

        // Create shared dep at version 0.2.0
        let shared_v2_dir = temp.path().join("shared_v2");
        fs::create_dir_all(&shared_v2_dir).unwrap();
        write_manifest(&shared_v2_dir, "shared", "0.2.0", "");

        // Create pkg_a depending on shared v1
        let a_dir = temp.path().join("pkg_a");
        fs::create_dir_all(&a_dir).unwrap();
        let shared_v1_str = to_forward_slash(shared_v1_dir.to_str().unwrap());
        write_manifest(
            &a_dir,
            "pkg_a",
            "0.1.0",
            &format!(
                r#"[dependencies]
shared = {{ path = "{shared_v1_str}" }}"#
            ),
        );

        // Create pkg_b depending on shared v2
        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&b_dir).unwrap();
        let shared_v2_str = to_forward_slash(shared_v2_dir.to_str().unwrap());
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            &format!(
                r#"[dependencies]
shared = {{ path = "{shared_v2_str}" }}"#
            ),
        );

        // Root depends on both A and B (which need different versions of shared)
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        let a_str = to_forward_slash(a_dir.to_str().unwrap());
        let b_str = to_forward_slash(b_dir.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_a = {{ path = "{a_str}" }}
pkg_b = {{ path = "{b_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Version conflict") || err.contains("version"),
            "Should detect version conflict: {err}"
        );
        assert!(
            err.contains("0.1.0") && err.contains("0.2.0"),
            "Should mention both versions: {err}"
        );
    }

    #[test]
    fn test_diamond_deps_same_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Diamond: root -> A, root -> B, A -> shared, B -> shared (same version)
        let temp = TempDir::new().unwrap();

        // Create shared dep
        let shared_dir = temp.path().join("shared");
        fs::create_dir_all(&shared_dir).unwrap();
        write_manifest(&shared_dir, "shared", "0.1.0", "");

        // Create pkg_a depending on shared
        let a_dir = temp.path().join("pkg_a");
        fs::create_dir_all(&a_dir).unwrap();
        let shared_str = to_forward_slash(shared_dir.to_str().unwrap());
        write_manifest(
            &a_dir,
            "pkg_a",
            "0.1.0",
            &format!(
                r#"[dependencies]
shared = {{ path = "{shared_str}" }}"#
            ),
        );

        // Create pkg_b depending on shared
        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&b_dir).unwrap();
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            &format!(
                r#"[dependencies]
shared = {{ path = "{shared_str}" }}"#
            ),
        );

        // Root depends on both A and B
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        let a_str = to_forward_slash(a_dir.to_str().unwrap());
        let b_str = to_forward_slash(b_dir.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_a = {{ path = "{a_str}" }}
pkg_b = {{ path = "{b_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "Diamond deps with same version should work: {:?}",
            result.err()
        );

        let resolved = result.unwrap();
        // shared should be compiled before both A and B
        let names: Vec<&str> = resolved.iter().map(|r| r.name.as_str()).collect();
        assert!(
            names.contains(&"shared"),
            "shared should be resolved: {names:?}"
        );
        assert!(
            names.contains(&"pkg_a"),
            "pkg_a should be resolved: {names:?}"
        );
        assert!(
            names.contains(&"pkg_b"),
            "pkg_b should be resolved: {names:?}"
        );

        let shared_pos = names.iter().position(|n| *n == "shared").unwrap();
        let a_pos = names.iter().position(|n| *n == "pkg_a").unwrap();
        let b_pos = names.iter().position(|n| *n == "pkg_b").unwrap();
        assert!(
            shared_pos < a_pos,
            "shared must be compiled before pkg_a: {names:?}"
        );
        assert!(
            shared_pos < b_pos,
            "shared must be compiled before pkg_b: {names:?}"
        );
    }

    #[test]
    fn test_no_dependencies() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = temp.path();
        write_manifest(root, "my_app", "0.1.0", "");

        let root_path = Utf8PathBuf::from_path_buf(root.to_path_buf()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options).unwrap();
        assert!(result.is_empty());
    }

    #[test]
    fn test_no_manifest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root_path = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options).unwrap();
        assert!(result.is_empty());
    }

    #[test]
    fn test_self_dependency_detected() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = temp.path().join("my_app");
        fs::create_dir_all(&root).unwrap();

        let root_str = to_forward_slash(root.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
my_app = {{ path = "{root_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Circular") || err.contains("circular"),
            "Should detect self-dependency: {err}"
        );
    }

    #[test]
    fn test_transitive_chain_ordering() {
        let env = &beamtalk_cli::env::Env::from_process();
        // A -> B -> C -> D (four-level chain)
        let temp = TempDir::new().unwrap();

        let d_dir = temp.path().join("pkg_d");
        fs::create_dir_all(&d_dir).unwrap();
        write_manifest(&d_dir, "pkg_d", "0.1.0", "");

        let c_dir = temp.path().join("pkg_c");
        fs::create_dir_all(&c_dir).unwrap();
        let d_str = to_forward_slash(d_dir.to_str().unwrap());
        write_manifest(
            &c_dir,
            "pkg_c",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_d = {{ path = "{d_str}" }}"#
            ),
        );

        let b_dir = temp.path().join("pkg_b");
        fs::create_dir_all(&b_dir).unwrap();
        let c_str = to_forward_slash(c_dir.to_str().unwrap());
        write_manifest(
            &b_dir,
            "pkg_b",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_c = {{ path = "{c_str}" }}"#
            ),
        );

        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        let b_str = to_forward_slash(b_dir.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
pkg_b = {{ path = "{b_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "Transitive chain should resolve: {:?}",
            result.err()
        );

        let resolved = result.unwrap();
        let names: Vec<&str> = resolved.iter().map(|r| r.name.as_str()).collect();
        assert_eq!(names, vec!["pkg_d", "pkg_c", "pkg_b"]);
    }

    /// ADR 0075 layer 2: the full graph resolver records each dependency's
    /// own `[stubs] path` as `stubs_dir` — this is the primary production
    /// path (`compile_dependency_at`), distinct from the legacy
    /// `resolve_path_dependencies` covered in `path.rs`'s own tests.
    #[test]
    fn test_resolve_dependency_graph_records_dep_stubs_dir() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();

        let dep_dir = temp.path().join("dep_pkg");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "dep_pkg", "0.1.0", "[stubs]\npath = \"stubs/\"\n");

        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        let dep_str = to_forward_slash(dep_dir.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
dep_pkg = {{ path = "{dep_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let resolved = resolve_dependency_graph(env, &root_path, &options).unwrap();
        assert_eq!(resolved.len(), 1);
        assert_eq!(
            resolved[0].stubs_dir,
            Some(Utf8PathBuf::from_path_buf(dep_dir.join("stubs")).unwrap())
        );
    }

    /// Lays out `my_app -> pkg_b -> pkg_a`: `pkg_a` declares the trait
    /// `Retryable` and `pkg_b`'s `Widget` does `uses: pkg_a@Retryable`.
    fn transitive_trait_project(temp: &TempDir) -> Utf8PathBuf {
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
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            "[dependencies]\npkg_b = { path = \"../pkg_b\" }",
        );
        Utf8PathBuf::from_path_buf(root).unwrap()
    }

    /// BT-3678: a class in dependency B using a trait from B's own
    /// dependency A compiles, and the `ClassInfo` B exports carries the
    /// trait's provided method.
    #[test]
    fn test_resolve_dependency_graph_flattens_transitive_dep_trait() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = transitive_trait_project(&temp);
        let options = beamtalk_core::CompilerOptions::default();

        let resolved = resolve_dependency_graph(env, &root, &options)
            .expect("pkg_b must compile against pkg_a's trait");
        let b = resolved.iter().find(|d| d.name == "pkg_b").unwrap();
        let widget = b
            .class_infos
            .iter()
            .find(|c| c.name == "Widget")
            .expect("Widget exported by pkg_b");
        assert!(
            widget.methods.iter().any(|m| m.selector == "retryTag"),
            "exported Widget must carry pkg_a's provided `retryTag`: {:?}",
            widget
                .methods
                .iter()
                .map(|m| &m.selector)
                .collect::<Vec<_>>()
        );
    }

    /// Lays out `my_app -> {zulu, app_lib}`, `app_lib -> base`, where the
    /// unrelated `zulu` and `base` each define a class `Handler`: `zulu`'s is
    /// a plain `Object` subclass, `base`'s a `Server` subclass, and
    /// `app_lib`'s `Worker` inherits from `base`'s.
    fn same_named_handler_project(temp: &TempDir) -> Utf8PathBuf {
        let zulu = temp.path().join("zulu");
        fs::create_dir_all(&zulu).unwrap();
        write_manifest(&zulu, "zulu", "0.1.0", "");
        write_source(
            &zulu,
            "handler.bt",
            "Object subclass: Handler\n  label => \"plain\"\n",
        );
        let base = temp.path().join("base");
        fs::create_dir_all(&base).unwrap();
        write_manifest(&base, "base", "0.1.0", "");
        write_source(
            &base,
            "handler.bt",
            "Server subclass: Handler\n  handleInfo: msg => nil\n",
        );
        let app_lib = temp.path().join("app_lib");
        fs::create_dir_all(&app_lib).unwrap();
        write_manifest(
            &app_lib,
            "app_lib",
            "0.1.0",
            "[dependencies]\nbase = { path = \"../base\" }",
        );
        write_source(
            &app_lib,
            "worker.bt",
            "Handler subclass: Worker\n  ping => 1\n",
        );
        let root = temp.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            "[dependencies]\nzulu = { path = \"../zulu\" }\napp_lib = { path = \"../app_lib\" }",
        );
        Utf8PathBuf::from_path_buf(root).unwrap()
    }

    /// BT-4375: a dependency compiles against only its own transitive
    /// dependencies. `zulu` compiles before `app_lib` but is unrelated to it,
    /// so its `Handler` must not shadow `base`'s — `Worker` must resolve as
    /// the `Server` subclass it is, in both its `.app` class kind and its
    /// codegen.
    #[test]
    fn test_resolve_dependency_graph_ignores_unrelated_same_named_class() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = same_named_handler_project(&temp);
        let options = beamtalk_core::CompilerOptions::default();

        let resolved = resolve_dependency_graph(env, &root, &options).unwrap();
        let names: Vec<&str> = resolved.iter().map(|d| d.name.as_str()).collect();
        assert_eq!(
            names,
            ["zulu", "base", "app_lib"],
            "fixture must compile the unrelated `zulu` before `app_lib`"
        );

        let layout = beamtalk_core::build_layout::BuildLayout::new(&root);
        let ebin = layout.dep_ebin_dir("app_lib");
        let app = fs::read_to_string(ebin.join("app_lib.app")).unwrap();
        assert!(
            app.contains("name => 'Worker'") && app.contains("kind => actor"),
            "Worker inherits base's Server Handler, so it is an actor: {app}"
        );
        let core = fs::read_to_string(ebin.join("bt@app_lib@worker.core")).unwrap();
        assert!(
            core.contains("'handle_info'"),
            "Worker must compile as a Server subclass (gen_server callbacks)"
        );

        // `app_lib` still exports only its own classes, and lists only them.
        let app_lib = resolved.iter().find(|d| d.name == "app_lib").unwrap();
        let exported: Vec<&str> = app_lib
            .class_infos
            .iter()
            .map(|c| c.name.as_str())
            .collect();
        assert_eq!(exported, ["Worker"]);
    }

    /// BT-4375: each dependency's `class_corpus.json` lists its own classes
    /// only — not those of the dependencies it compiled against, which MCP
    /// already reads from their own corpora.
    #[test]
    fn test_dependency_corpus_lists_only_its_own_classes() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let root = same_named_handler_project(&temp);
        let options = beamtalk_core::CompilerOptions::default();
        resolve_dependency_graph(env, &root, &options).unwrap();

        let layout = beamtalk_core::build_layout::BuildLayout::new(&root);
        let mut all_entries = Vec::new();
        for (dep, expected) in [
            ("zulu", "Handler"),
            ("base", "Handler"),
            ("app_lib", "Worker"),
        ] {
            let corpus = layout.dep_checkout_dir(dep).join("class_corpus.json");
            let json: serde_json::Value =
                serde_json::from_str(&fs::read_to_string(&corpus).unwrap()).unwrap();
            let classes: Vec<&str> = json
                .as_array()
                .unwrap()
                .iter()
                .map(|c| c["name"].as_str().unwrap())
                .collect();
            assert_eq!(classes, [expected], "{dep}'s corpus: {classes:?}");
            all_entries.extend(classes.iter().map(|c| format!("{dep}/{c}")));
        }
        let unique: std::collections::BTreeSet<&String> = all_entries.iter().collect();
        assert_eq!(unique.len(), all_entries.len(), "duplicate corpus entries");
    }

    /// Create a local git repo with a beamtalk.toml, a tag, and a branch.
    /// Returns (`TempDir`, url, `commit_sha`).
    fn create_git_dep_repo(pkg_name: &str, version: &str, deps: &str) -> (TempDir, String, String) {
        let dir = TempDir::new().unwrap();
        let path = dir.path();

        run_git(path, &["init"]);
        run_git(path, &["config", "user.email", "test@test.com"]);
        run_git(path, &["config", "user.name", "Test"]);
        run_git(path, &["config", "commit.gpgsign", "false"]);

        write_manifest(path, pkg_name, version, deps);

        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "initial"]);
        run_git(path, &["tag", "-m", "v1.0.0", "v1.0.0"]);

        let sha = get_git_sha(path);
        let mut path_str = to_forward_slash(&path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        let url = format!("file://{path_str}");
        (dir, url, sha)
    }

    /// Like [`create_git_dep_repo`], but with an extra marker source file so
    /// the commit is guaranteed to differ from another repo built with the
    /// same package name/version (which, created back-to-back, could
    /// otherwise land on the same commit SHA).
    fn create_marked_git_dep_repo(
        pkg_name: &str,
        version: &str,
        marker: &str,
    ) -> (TempDir, String, String) {
        let dir = TempDir::new().unwrap();
        let path = dir.path();

        run_git(path, &["init"]);
        run_git(path, &["config", "user.email", "test@test.com"]);
        run_git(path, &["config", "user.name", "Test"]);
        run_git(path, &["config", "commit.gpgsign", "false"]);

        write_manifest(path, pkg_name, version, "");
        // A plain non-source marker file — anything under `src/` would be
        // picked up and compiled as Beamtalk source.
        fs::write(path.join("MARKER"), marker).unwrap();

        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "initial"]);
        run_git(path, &["tag", "-m", "v1.0.0", "v1.0.0"]);

        let sha = get_git_sha(path);
        let mut path_str = to_forward_slash(&path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        let url = format!("file://{path_str}");
        (dir, url, sha)
    }

    /// Commit `beamtalk.toml` for `pkg_name` into the (already `git init`ed)
    /// repo at `path`, tag it `v1.0.0`, and return its `file://` URL.
    fn commit_tagged_manifest(path: &std::path::Path, pkg_name: &str, deps: &str) -> String {
        write_manifest(path, pkg_name, "0.1.0", deps);
        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "initial"]);
        run_git(path, &["tag", "-m", "v1.0.0", "v1.0.0"]);
        let mut path_str = to_forward_slash(&path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        format!("file://{path_str}")
    }

    fn init_repo(dir: &TempDir) {
        for args in [
            &["init"][..],
            &["config", "user.email", "test@test.com"],
            &["config", "user.name", "Test"],
            &["config", "commit.gpgsign", "false"],
        ] {
            run_git(dir.path(), args);
        }
    }

    /// BT-5186: a cycle through git dependencies (`app -> pkg_a -> pkg_b ->
    /// pkg_a`) names its path; the diamond skip must not hide it.
    #[test]
    fn test_git_dependency_cycle_names_the_cycle_path() {
        let env = &beamtalk_cli::env::Env::from_process();
        let a_dir = TempDir::new().unwrap();
        let b_dir = TempDir::new().unwrap();
        init_repo(&a_dir);
        init_repo(&b_dir);
        let a_url = {
            let mut p = to_forward_slash(&a_dir.path().display().to_string());
            if !p.starts_with('/') {
                p.insert(0, '/');
            }
            format!("file://{p}")
        };
        let b_url = commit_tagged_manifest(
            b_dir.path(),
            "pkg_b",
            &format!("[dependencies]\npkg_a = {{ git = \"{a_url}\", tag = \"v1.0.0\" }}"),
        );
        assert_eq!(
            commit_tagged_manifest(
                a_dir.path(),
                "pkg_a",
                &format!("[dependencies]\npkg_b = {{ git = \"{b_url}\", tag = \"v1.0.0\" }}"),
            ),
            a_url
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!("[dependencies]\npkg_a = {{ git = \"{a_url}\", tag = \"v1.0.0\" }}"),
        );
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let err =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .unwrap_err();
        let err = crate::commands::test_support::flat_report(&err);
        assert!(
            err.contains("Circular dependency detected: pkg_a -> pkg_b -> pkg_a"),
            "the error must name the cycle path: {err}"
        );
    }

    /// A root project depending on the git package `evil`, whose own manifest
    /// is `evil_deps`. Returns (`TempDir` keeping it all alive, the root, the
    /// victim package outside the root, evil's repo).
    fn project_with_fetched_dep(
        evil_deps: impl FnOnce(&Utf8Path, &Utf8Path) -> String,
    ) -> (TempDir, Utf8PathBuf, Utf8PathBuf, TempDir) {
        let top = TempDir::new().unwrap();
        let top_path = Utf8PathBuf::from_path_buf(top.path().to_path_buf()).unwrap();
        let victim = top_path.join("elsewhere").join("victim");
        fs::create_dir_all(&victim).unwrap();
        write_manifest(victim.as_std_path(), "victim", "0.1.0", "");
        let root = top_path.join("root");
        fs::create_dir_all(&root).unwrap();
        let checkout =
            beamtalk_core::build_layout::BuildLayout::new(&root).dep_checkout_dir("evil");
        let (evil_dir, url, _sha) =
            create_git_dep_repo("evil", "0.1.0", &evil_deps(&checkout, &victim));
        write_manifest(
            root.as_std_path(),
            "my_app",
            "0.1.0",
            &format!("[dependencies]\nevil = {{ git = '{url}', tag = \"v1.0.0\" }}\n"),
        );
        (top, root, victim, evil_dir)
    }

    /// BT-5402: a fetched (git) package cannot make the consumer build a
    /// directory outside its own checkout through a path dependency, whether
    /// the path is absolute or climbs out with `..`.
    #[test]
    fn test_fetched_package_path_dep_outside_its_checkout_is_refused() {
        let env = &beamtalk_cli::env::Env::from_process();
        let absolute = |_: &Utf8Path, victim: &Utf8Path| {
            format!("[dependencies]\nvictim = {{ path = '{victim}' }}\n")
        };
        let relative = |checkout: &Utf8Path, victim: &Utf8Path| {
            // From `_build/deps/evil` up to the directory holding `root`.
            let top = victim.parent().unwrap().parent().unwrap();
            let ups = checkout.strip_prefix(top).unwrap().components().count();
            format!(
                "[dependencies]\nvictim = {{ path = '{}elsewhere/victim' }}\n",
                "../".repeat(ups)
            )
        };
        for (label, deps) in [
            (
                "absolute",
                &absolute as &dyn Fn(&Utf8Path, &Utf8Path) -> String,
            ),
            ("relative", &relative),
        ] {
            let (_top, root, victim, _evil) = project_with_fetched_dep(deps);
            let err =
                resolve_dependency_graph(env, &root, &beamtalk_core::CompilerOptions::default())
                    .err()
                    .unwrap_or_else(|| panic!("{label}: the outside package was resolved"));
            let msg = err.to_string();
            assert!(msg.contains("'victim'"), "{label}: {msg}");
            assert!(
                msg.contains("outside the checkout of 'evil'"),
                "{label}: {msg}"
            );
            let layout = beamtalk_core::build_layout::BuildLayout::new(&root);
            assert!(
                !layout.dep_checkout_dir("victim").exists(),
                "{label}: the outside package was compiled into the consumer"
            );
            assert!(!victim.join("_build").exists(), "{label}: victim touched");
        }
    }

    /// BT-5402: a fetched package's path dependency inside its own checkout (a
    /// monorepo subpackage) still resolves; only leaving the checkout is refused.
    #[test]
    fn test_fetched_package_path_dep_inside_its_checkout_is_allowed() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_top, root, _victim, evil) = project_with_fetched_dep(|_, _| String::new());
        // Re-commit `evil` with a subpackage it depends on by relative path.
        let evil_path = evil.path();
        fs::create_dir_all(evil_path.join("sub")).unwrap();
        write_manifest(&evil_path.join("sub"), "sub", "0.1.0", "");
        write_manifest(
            evil_path,
            "evil",
            "0.1.0",
            "[dependencies]\nsub = { path = 'sub' }\n",
        );
        run_git(evil_path, &["add", "."]);
        run_git(evil_path, &["commit", "-m", "sub"]);
        run_git(evil_path, &["tag", "-f", "-m", "v1.0.0", "v1.0.0"]);

        let resolved =
            resolve_dependency_graph(env, &root, &beamtalk_core::CompilerOptions::default())
                .unwrap();
        let names: Vec<&str> = resolved.iter().map(|d| d.name.as_str()).collect();
        assert!(
            names.contains(&"sub") && names.contains(&"evil"),
            "{names:?}"
        );
    }

    #[test]
    fn test_git_dep_auto_cloned_during_resolve() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Create a git repo that acts as a dependency
        let (_git_dir, url, _sha) = create_git_dep_repo("my_git_dep", "0.1.0", "");

        // Create a root project that depends on the git dep
        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
my_git_dep = {{ git = "{url}", tag = "v1.0.0" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        // _build/deps should NOT exist yet
        let test_layout = beamtalk_core::build_layout::BuildLayout::new(&root_path);
        let deps_dir = test_layout.deps_dir();
        assert!(
            !deps_dir.exists(),
            "deps dir should not exist before resolve"
        );

        // resolve_dependency_graph should auto-clone the git dep
        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "Git dep should be auto-cloned: {:?}",
            result.err()
        );

        // Verify the git dep was cloned
        let checkout = deps_dir.join("my_git_dep").join("beamtalk.toml");
        assert!(
            checkout.exists(),
            "Git dep should have been cloned to _build/deps/my_git_dep/"
        );

        // Verify a lockfile was written
        let lock_path = root.join("beamtalk.lock");
        assert!(lock_path.exists(), "Lockfile should have been written");
        let lock_content = fs::read_to_string(&lock_path).unwrap();
        assert!(
            lock_content.contains("my_git_dep"),
            "Lockfile should contain the git dep"
        );
    }

    /// Two path packages `a` and `b` that each require `shared` — `a_spec` and
    /// `b_spec` are the dependency specs — resolve to an error naming both.
    fn resolve_two_requirers(env: &Env, a_spec: &str, b_spec: &str) -> String {
        let ws = TempDir::new().unwrap();
        let mk = |name: &str, spec: &str| {
            let dir = ws.path().join(name);
            fs::create_dir_all(&dir).unwrap();
            write_manifest(
                &dir,
                name,
                "0.1.0",
                &format!("[dependencies]\nshared = {spec}"),
            );
            to_forward_slash(dir.to_str().unwrap())
        };
        let a = mk("pkg_a", a_spec);
        let b = mk("pkg_b", b_spec);
        let root = ws.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!("[dependencies]\npkg_a = {{ path = \"{a}\" }}\npkg_b = {{ path = \"{b}\" }}"),
        );
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let options = beamtalk_core::CompilerOptions::default();
        let err = resolve_dependency_graph(env, &root_path, &options)
            .expect_err("two sources for one name must be rejected");
        format!("{err:?}")
    }

    /// BT-5073: same name + same declared version from two git tags.
    #[test]
    fn test_source_conflict_git_vs_git() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_d1, url1, _) = create_git_dep_repo("shared", "1.0.0", "");
        let (_d2, url2, _) = create_marked_git_dep_repo("shared", "1.0.0", "");
        let err = resolve_two_requirers(
            env,
            &format!("{{ git = \"{url1}\", tag = \"v1.0.0\" }}"),
            &format!("{{ git = \"{url2}\", tag = \"v1.0.0\" }}"),
        );
        assert!(err.contains("Source conflict"), "{err}");
        assert!(err.contains("pkg_a") && err.contains("pkg_b"), "{err}");
    }

    /// BT-5073: a path source and a git source for one name.
    #[test]
    fn test_source_conflict_path_vs_git() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_d1, url1, _) = create_git_dep_repo("shared", "1.0.0", "");
        let shared = TempDir::new().unwrap();
        write_manifest(shared.path(), "shared", "1.0.0", "");
        let shared_str = to_forward_slash(shared.path().to_str().unwrap());
        let err = resolve_two_requirers(
            env,
            &format!("{{ path = \"{shared_str}\" }}"),
            &format!("{{ git = \"{url1}\", tag = \"v1.0.0\" }}"),
        );
        assert!(err.contains("Source conflict"), "{err}");
        assert!(err.contains("pkg_a") && err.contains("pkg_b"), "{err}");
    }

    #[test]
    fn test_transitive_git_dep_auto_cloned() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Create the leaf git dep
        let (_leaf_dir, leaf_url, _leaf_sha) = create_git_dep_repo("leaf_dep", "0.1.0", "");

        // Create the middle path dep that depends on the leaf git dep
        let workspace = TempDir::new().unwrap();
        let middle_dir = workspace.path().join("middle");
        fs::create_dir_all(&middle_dir).unwrap();
        write_manifest(
            &middle_dir,
            "middle",
            "0.1.0",
            &format!(
                r#"[dependencies]
leaf_dep = {{ git = "{leaf_url}", tag = "v1.0.0" }}"#
            ),
        );

        // Create the root project that depends on the middle path dep
        let root = workspace.path().join("root");
        fs::create_dir_all(&root).unwrap();
        let middle_str = to_forward_slash(middle_dir.to_str().unwrap());
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                r#"[dependencies]
middle = {{ path = "{middle_str}" }}"#
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "Transitive git dep should be auto-cloned: {:?}",
            result.err()
        );

        let resolved = result.unwrap();
        let names: Vec<&str> = resolved.iter().map(|r| r.name.as_str()).collect();
        assert!(
            names.contains(&"leaf_dep"),
            "Transitive git dep should be resolved: {names:?}"
        );
        assert!(
            names.contains(&"middle"),
            "Direct path dep should be resolved: {names:?}"
        );
    }

    // ── Registry dependencies ────────────────────────────────────────
    //
    // These drive the whole path: manifest → registry index → git checkout →
    // lockfile. The index is a plain local directory and the "remote" is a
    // `file://` repo, so nothing here touches the network.
    //
    // Each test points `[registry] url` at its own index. `BEAMTALK_REGISTRY`
    // deliberately outranks the manifest, so these assume it is unset — which
    // holds in CI and in a normal dev shell.

    /// Create a local registry index directory holding one package entry.
    fn create_registry_index(pkg_name: &str, versions_toml: &str) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        fs::create_dir_all(root.join("packages")).unwrap();
        fs::write(
            root.join("packages").join(format!("{pkg_name}.toml")),
            format!("name = \"{pkg_name}\"\n{versions_toml}"),
        )
        .unwrap();
        (dir, root)
    }

    /// Create a root project whose only dependency is a registry package.
    fn write_registry_project(
        root: &std::path::Path,
        index_root: &Utf8Path,
        dep_name: &str,
        version: &str,
    ) {
        fs::create_dir_all(root).unwrap();
        write_manifest(
            root,
            "my_app",
            "0.1.0",
            &format!(
                // A TOML *literal* string: a Windows temp path contains
                // backslashes, and `\U` in a basic string is a unicode escape
                // (the same hazard `file://` handling has).
                "[registry]\nurl = '{index_root}'\n\n[dependencies]\n{dep_name} = \"{version}\"\n"
            ),
        );
    }

    #[test]
    fn test_registry_dep_resolves_and_writes_lockfile() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "1.0.0");

        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "Registry dep should resolve: {:?}",
            result.err()
        );

        // The package was fetched into the usual dep checkout directory.
        let layout = beamtalk_core::build_layout::BuildLayout::new(&root_path);
        assert!(
            layout
                .dep_checkout_dir("my_pkg")
                .join("beamtalk.toml")
                .exists(),
            "Registry dep should be checked out under _build/deps/"
        );

        // The lockfile records the registry version alongside the git pin.
        let lock_content = fs::read_to_string(root.join("beamtalk.lock")).unwrap();
        assert!(lock_content.contains("name = \"my_pkg\""), "{lock_content}");
        assert!(
            lock_content.contains("version = \"1.0.0\""),
            "lockfile should record the registry version: {lock_content}"
        );
        assert!(
            lock_content.contains("reference = \"tag:v1.0.0\""),
            "tag should default to v{{version}}: {lock_content}"
        );
        assert!(lock_content.contains(&sha), "{lock_content}");
    }

    /// BT-6932: a registry package whose `priv/` links out of its checkout is
    /// refused when it is fetched, like a git one.
    #[cfg(unix)]
    #[test]
    fn test_registry_dep_with_a_priv_link_out_of_the_package_is_rejected() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (git_dir, url, _sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let outside = TempDir::new().unwrap();
        fs::create_dir_all(git_dir.path().join("priv")).unwrap();
        std::os::unix::fs::symlink(outside.path(), git_dir.path().join("priv/data")).unwrap();
        for args in [
            &["add", "."][..],
            &["commit", "-m", "link"],
            &["tag", "-f", "v1.0.0"],
        ] {
            run_git(git_dir.path(), args);
        }
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );
        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();

        let err =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .unwrap_err();
        let chain: Vec<String> = err.chain().map(ToString::to_string).collect();
        assert!(
            chain.concat().contains("symbolic link 'priv/data'"),
            "{err:?}"
        );
    }

    #[test]
    fn test_registry_dep_lockfile_round_trip() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, _sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();

        resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
            .unwrap();

        // Reading the lockfile back preserves the registry version and which
        // registry produced it.
        let lock = Lockfile::read(&root_path).unwrap().unwrap();
        let entry = lock.get("my_pkg").unwrap();
        let rv = entry.registry_version.as_ref().unwrap();
        assert_eq!(rv.version, "1.0.0");
        assert_eq!(rv.registry.as_deref(), Some(index_root.as_str()));
        assert_eq!(entry.reference, GitReference::Tag("v1.0.0".to_string()));

        // And re-serializing is stable.
        let reparsed = Lockfile::parse(&lock.serialize()).unwrap();
        assert_eq!(reparsed, lock);
    }

    #[test]
    fn test_registry_dep_resolves_from_lockfile_without_index() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, _sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        // First resolve populates the lockfile and the checkout.
        resolve_dependency_graph(env, &root_path, &options).unwrap();
        assert!(root.join("beamtalk.lock").exists());

        // Destroy the index entirely — a locked build must not need it.
        index_dir.close().unwrap();
        assert!(!index_root.exists(), "index should be gone");

        let result = resolve_dependency_graph(env, &root_path, &options);
        assert!(
            result.is_ok(),
            "A lockfile hit should bypass the registry index: {:?}",
            result.err()
        );
    }

    /// A git repo carrying two released versions, each with its own tag and a
    /// `beamtalk.toml` declaring that version.
    fn create_two_version_repo(pkg_name: &str) -> (TempDir, String) {
        let dir = TempDir::new().unwrap();
        let path = dir.path();

        run_git(path, &["init"]);
        run_git(path, &["config", "user.email", "test@test.com"]);
        run_git(path, &["config", "user.name", "Test"]);
        run_git(path, &["config", "commit.gpgsign", "false"]);

        write_manifest(path, pkg_name, "1.0.0", "");
        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "v1"]);
        run_git(path, &["tag", "-m", "v1.0.0", "v1.0.0"]);

        write_manifest(path, pkg_name, "2.0.0", "");
        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "v2"]);
        run_git(path, &["tag", "-m", "v2.0.0", "v2.0.0"]);

        let mut path_str = to_forward_slash(&path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        (dir, format!("file://{path_str}"))
    }

    /// Bumping the version in `beamtalk.toml` must re-checkout the new tag.
    ///
    /// Regression: the stale lock entry was forwarded to `resolve_git_dep`,
    /// which reuses a checkout whose HEAD matches the locked SHA regardless of
    /// the reference asked for — leaving the old version on disk.
    #[test]
    fn test_registry_dep_version_bump_refetches_checkout() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url) = create_two_version_repo("my_pkg");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!(
                "[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n\
                 [[versions]]\nversion = \"2.0.0\"\ngit = \"{url}\"\n"
            ),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        resolve_dependency_graph(env, &root_path, &options).unwrap();
        let checkout_manifest = beamtalk_core::build_layout::BuildLayout::new(&root_path)
            .dep_checkout_dir("my_pkg")
            .join("beamtalk.toml");
        assert!(
            fs::read_to_string(&checkout_manifest)
                .unwrap()
                .contains("version = \"1.0.0\""),
            "first resolve should check out 1.0.0"
        );

        // Bump the manifest to 2.0.0 and re-resolve.
        write_registry_project(&root, &index_root, "my_pkg", "2.0.0");
        resolve_dependency_graph(env, &root_path, &options)
            .expect("version bump should re-resolve cleanly");

        assert!(
            fs::read_to_string(&checkout_manifest)
                .unwrap()
                .contains("version = \"2.0.0\""),
            "the checkout must be updated to the newly requested version"
        );

        let lock = Lockfile::read(&root_path).unwrap().unwrap();
        assert_eq!(
            lock.get("my_pkg")
                .unwrap()
                .registry_version
                .as_ref()
                .map(|rv| rv.version.as_str()),
            Some("2.0.0")
        );
        assert_eq!(
            lock.get("my_pkg").unwrap().reference,
            GitReference::Tag("v2.0.0".to_string())
        );
    }

    #[test]
    fn test_registry_dep_version_mismatch_is_an_error() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The repo's package declares 0.1.0, but the index advertises the same
        // tag as version 2.0.0 — a packaging error we must not build through.
        let (_git_dir, url, _sha) = create_git_dep_repo("my_pkg", "0.1.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"2.0.0\"\ngit = \"{url}\"\ntag = \"v1.0.0\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "2.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();

        let err =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .unwrap_err();
        let msg = format!("{err:?}")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        assert!(msg.contains("version mismatch"), "{msg}");
        assert!(msg.contains("Requested: '2.0.0'"), "{msg}");
        assert!(msg.contains("Found: '0.1.0'"), "{msg}");
    }

    #[test]
    fn test_registry_dep_unknown_version_lists_available() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, _sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "my_pkg", "9.9.9");
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();

        let err =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .unwrap_err();
        let msg = format!("{err:?}")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        assert!(msg.contains("Available versions: 1.0.0"), "{msg}");
    }

    /// A transitive registry dependency resolves through the *root* project's
    /// registry — a dependency cannot redirect resolution to a registry of its
    /// own, which would let a package choose where its own deps come from.
    #[test]
    fn test_transitive_registry_dep_uses_root_registry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, _sha) = create_git_dep_repo("leaf_pkg", "1.0.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "leaf_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let workspace = TempDir::new().unwrap();

        // The intermediate path dep declares the registry dep, and points at a
        // registry that does not exist — it must be ignored.
        let middle = workspace.path().join("middle");
        fs::create_dir_all(&middle).unwrap();
        write_manifest(
            &middle,
            "middle",
            "0.1.0",
            "[registry]\nurl = \"https://nonexistent.invalid/registry\"\n\n\
             [dependencies]\nleaf_pkg = \"1.0.0\"\n",
        );
        write_source(&middle, "middle.bt", "Object subclass: Middle\n");

        let root = workspace.path().join("root");
        fs::create_dir_all(&root).unwrap();
        write_manifest(
            &root,
            "my_app",
            "0.1.0",
            &format!(
                "[registry]\nurl = '{index_root}'\n\n\
                 [dependencies]\nmiddle = {{ path = \"../middle\" }}\n"
            ),
        );

        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();
        let resolved =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .expect("root registry should govern the whole graph");

        let names: Vec<&str> = resolved.iter().map(|r| r.name.as_str()).collect();
        assert!(
            names.contains(&"leaf_pkg"),
            "transitive registry dep should resolve: {names:?}"
        );
        assert!(names.contains(&"middle"), "{names:?}");

        // Leaves compile before the package that depends on them.
        let leaf_at = names.iter().position(|n| *n == "leaf_pkg").unwrap();
        let middle_at = names.iter().position(|n| *n == "middle").unwrap();
        assert!(leaf_at < middle_at, "wrong compilation order: {names:?}");
    }

    #[test]
    fn test_registry_dep_unknown_package_errors() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_git_dir, url, _sha) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (_index_dir, index_root) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root, "other_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root).unwrap();

        let err =
            resolve_dependency_graph(env, &root_path, &beamtalk_core::CompilerOptions::default())
                .unwrap_err();
        let msg = format!("{err:?}")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ");
        assert!(msg.contains("was not found in the registry"), "{msg}");
        assert!(
            msg.contains("Packages in the registry: my_pkg"),
            "should list what the index does have: {msg}"
        );
    }

    /// Switching `[registry] url` to a registry serving a different git URL
    /// for the *same* version must re-resolve through the new registry,
    /// rather than treating the old registry's lock entry as still valid.
    ///
    /// Regression: `resolve_registry_dep`'s lock-hit fast path only compared
    /// `registry_version`, never which registry produced it — so a lockfile
    /// generated against one registry silently kept building from that
    /// registry's git URL even after the configured registry changed.
    #[test]
    fn test_registry_switch_forces_reresolution() {
        let env = &beamtalk_cli::env::Env::from_process();
        // Distinct marker content, not just distinct directories: two repos
        // created back-to-back with byte-identical trees, authors, and commit
        // messages can hash to the *same* commit SHA when created within the
        // same timestamp granularity, which would make this test pass without
        // actually proving anything.
        let (_git_dir_a, url_a, sha_a) = create_git_dep_repo("my_pkg", "1.0.0", "");
        let (_git_dir_b, url_b, sha_b) = create_marked_git_dep_repo("my_pkg", "1.0.0", "marker-b");
        assert_ne!(url_a, url_b, "the two repos must be distinct");
        assert_ne!(sha_a, sha_b, "the two repos must have distinct commits");

        let (_index_dir_a, index_root_a) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url_a}\"\n"),
        );
        let (_index_dir_b, index_root_b) = create_registry_index(
            "my_pkg",
            &format!("[[versions]]\nversion = \"1.0.0\"\ngit = \"{url_b}\"\n"),
        );

        let root_dir = TempDir::new().unwrap();
        let root = root_dir.path().join("root");
        write_registry_project(&root, &index_root_a, "my_pkg", "1.0.0");
        let root_path = Utf8PathBuf::from_path_buf(root.clone()).unwrap();
        let options = beamtalk_core::CompilerOptions::default();

        resolve_dependency_graph(env, &root_path, &options).unwrap();
        let lock = Lockfile::read(&root_path).unwrap().unwrap();
        let entry = lock.get("my_pkg").unwrap();
        assert_eq!(entry.url, url_a);
        assert_eq!(entry.resolved_sha, sha_a);
        assert_eq!(
            entry.registry_version.as_ref().unwrap().registry.as_deref(),
            Some(index_root_a.as_str())
        );

        // Point the project at registry B — same requested version, different
        // registry, different git URL for that version.
        write_registry_project(&root, &index_root_b, "my_pkg", "1.0.0");
        resolve_dependency_graph(env, &root_path, &options)
            .expect("switching registries should re-resolve cleanly");

        let lock = Lockfile::read(&root_path).unwrap().unwrap();
        let entry = lock.get("my_pkg").unwrap();
        assert_eq!(
            entry.url, url_b,
            "the new registry's git URL must be fetched, not the old lock's"
        );
        assert_eq!(
            entry.resolved_sha, sha_b,
            "the checkout must come from the new registry's repo"
        );
        assert_eq!(
            entry.registry_version.as_ref().unwrap().registry.as_deref(),
            Some(index_root_b.as_str())
        );

        // The on-disk checkout was actually refetched from repo B, not just
        // the lockfile bookkeeping: repo B's MARKER file must be present
        // with repo B's content (repo A has no MARKER file at all).
        let checkout_dir =
            beamtalk_core::build_layout::BuildLayout::new(&root_path).dep_checkout_dir("my_pkg");
        assert!(fs::read_to_string(checkout_dir.join("beamtalk.toml")).is_ok());
        let marker = fs::read_to_string(checkout_dir.join("MARKER"))
            .expect("checkout must come from repo B, which has a MARKER file");
        assert_eq!(marker, "marker-b");
    }

    #[test]
    fn test_resolve_missing_dep_directory() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
utils = { path = "../nonexistent" }"#,
        );
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &project_root, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("does not exist"),
            "should mention missing directory: {err}"
        );
    }

    #[test]
    fn test_resolve_missing_dep_manifest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create a dependency directory without beamtalk.toml
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
utils = { path = "utils" }"#,
        );
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &project_root, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("missing beamtalk.toml"),
            "should mention missing manifest: {err}"
        );
    }

    #[test]
    fn test_resolve_mismatched_package_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dependency with a different package name
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "wrong_name", "0.1.0", "");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
utils = { path = "utils" }"#,
        );
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &project_root, &options);
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("mismatched"),
            "should mention name mismatch: {err}"
        );
    }

    #[test]
    fn test_resolve_dep_with_no_source_files() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dependency with manifest but no source files
        let dep_dir = temp.path().join("utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "utils", "0.1.0", "");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
utils = { path = "utils" }"#,
        );
        let options = beamtalk_core::CompilerOptions::default();

        let result = resolve_dependency_graph(env, &project_root, &options).unwrap();
        assert_eq!(result.len(), 1);
        assert_eq!(result[0].name, "utils");
        // No source files means no class index entries
        assert!(result[0].class_module_index.is_empty());
    }

    /// A dependency with no `[stubs]` section resolves to `stubs_dir: None`.
    #[test]
    fn test_resolve_dep_without_stubs_section_is_none() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_dir = temp.path().join("dep_pkg");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "dep_pkg", "0.1.0", "");

        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
dep_pkg = { path = "dep_pkg" }"#,
        );

        let options = beamtalk_core::CompilerOptions::default();
        let result = resolve_dependency_graph(env, &project_root, &options).unwrap();

        assert_eq!(result.len(), 1);
        assert_eq!(result[0].stubs_dir, None);
    }

    /// Integration test: package A depends on path dep B, A can use B's classes.
    ///
    /// This test creates two packages on disk:
    /// - `dep_utils` with a `Helper` class
    /// - `my_app` with a class that references `Helper`
    ///
    /// Then compiles `my_app` (which resolves and compiles `dep_utils`) and verifies
    /// the dependency's ebin directory is populated with BEAM files.
    ///
    /// Requires erlc and the beamtalk binary (runs via `beamtalk build`).
    #[test]
    #[ignore = "requires erlc"]
    fn test_full_path_dep_compilation() {
        let env = &beamtalk_cli::env::Env::from_process();
        let temp = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create dependency package: dep_utils with a Helper class
        let dep_dir = temp.path().join("dep_utils");
        fs::create_dir_all(&dep_dir).unwrap();
        write_manifest(&dep_dir, "dep_utils", "0.1.0", "");
        write_source(
            &dep_dir,
            "helper.bt",
            "Object subclass: Helper\n  greet => \"hello from dep\"\n",
        );

        // Create main package that depends on dep_utils
        write_manifest(
            temp.path(),
            "my_app",
            "0.1.0",
            r#"[dependencies]
dep_utils = { path = "dep_utils" }"#,
        );
        write_source(
            temp.path(),
            "app.bt",
            "Object subclass: App\n  run => Helper greet\n",
        );

        let options = beamtalk_core::CompilerOptions::default();

        // Resolve and compile dependencies
        let result = resolve_dependency_graph(env, &project_root, &options).unwrap();
        assert_eq!(result.len(), 1);
        assert_eq!(result[0].name, "dep_utils");

        // Verify the class_module_index contains the Helper class
        assert!(
            result[0].class_module_index.contains_key("Helper"),
            "dep class index should contain Helper: {:?}",
            result[0].class_module_index
        );

        // Verify ebin directory was created with .beam files
        let dep_ebin = &result[0].ebin_path;
        assert!(dep_ebin.exists(), "dep ebin directory should exist");

        let beam_files: Vec<_> = fs::read_dir(dep_ebin.as_std_path())
            .unwrap()
            .filter_map(std::result::Result::ok)
            .filter(|e| e.path().extension().is_some_and(|ext| ext == "beam"))
            .collect();
        assert!(
            !beam_files.is_empty(),
            "dep ebin should contain .beam files"
        );
    }
}
