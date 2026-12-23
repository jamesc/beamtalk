// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Best-effort, offline resolution of a project's dependency classes.
//!
//! **DDD Context:** Build System
//!
//! `beamtalk build` / `beamtalk lint` merge each declared dependency's class
//! metadata into the `ClassHierarchy` via [`crate::deps`]'s full resolution
//! pipeline (`ensure_deps_resolved`), which can fetch missing git
//! dependencies over the network and recompile stale ones. The MCP server's
//! offline `lint` and `diagnostic_summary` tools are documented as working
//! without a live REPL connection and must not trigger surprise network I/O
//! or writes under `_build/` as a side effect of a diagnostics query.
//!
//! This module instead reads whatever dependency checkouts are *already*
//! present on disk — under `_build/deps/<name>/` for git dependencies (the
//! [`beamtalk_core::build_layout::BuildLayout`] convention), or at their declared
//! local path for path dependencies — exactly the state left behind by a
//! prior `beamtalk build`. Dependencies that have never been fetched/built
//! are silently skipped, matching the existing best-effort philosophy of
//! `beamtalk lint`'s own dependency resolution (and the native type
//! registry, which likewise falls back to "no data" when its build artifact
//! is missing).
//!
//! Without this, MCP `lint`/`diagnostic_summary` report false-positive
//! `Unresolved class` diagnostics for every class defined only in a
//! dependency, because [`beamtalk_project::package`] only walks the
//! package's own `src/`/`test/` directories.
//!
//! **Protocol ASTs (ADR 0127 §10a; BT-3591):** alongside each dependency's
//! `ClassInfo`s, [`resolve_dependency_protocol_defs`] yields the full AST of
//! every *provision-bearing* protocol declared in that dependency's source —
//! the trait-flattening counterpart to the class-metadata resolution above.
//! `trait_expansion::expand_module` needs a used protocol's actual provided
//! methods, not just its name/signature, to flatten a cross-package `uses:`
//! against it; this is the only source that data can come from on this
//! offline path (a checkout with no `.bt` source has none to give — see that
//! function's own doc for the "neither source nor
//! `'__beamtalk_protocol_source'/0`" case, which is not yet implementable
//! here since nothing on this Rust-side path reads a compiled `.beam`
//! module's exports).
//!
//! **Transitive dependencies:** [`resolve_dependency_class_infos`]
//! walks the full transitive dependency graph — not just the project's own
//! direct `[dependencies]` table — with
//! [`beamtalk_project::dependency_graph::discover_dependency_graph`], which
//! reads each discovered dependency's own `beamtalk.toml` (when its checkout
//! is already present on disk) and queues its dependencies in turn. The LSP
//! uses the same walk (BT-4611), so both see the same graph. The CLI's own
//! transitive walk for `ensure_deps_resolved` (`discover_all_dep_roots` in
//! `crate::commands::deps`) reports errors rather than skipping, so it stays
//! separate, but shares the checkout-path step
//! ([`beamtalk_project::dependency_graph::dep_root_for_source`]). As with
//! direct dependencies, a checkout that hasn't been fetched yet (missing
//! `_build/deps/<name>/`) is silently skipped rather than fetched — no
//! network I/O.
//!
//! **Caching:** the MCP server's `lint`/`diagnostic_summary` tools
//! call [`resolve_dependency_class_infos`] on *every* request. Without
//! caching, a project with several sizeable dependencies re-lexes and
//! re-parses every dependency `.bt` file on every call — cost that scales
//! with total dependency source size, not just the files actually being
//! linted. [`scan_dep`] therefore keeps a process-lifetime
//! cache of resolved `ClassInfo`s per dependency checkout path, keyed by a
//! cheap [`DepFingerprint`] (file count + latest mtime) so a checkout
//! replaced by a later `beamtalk build`/re-fetch is detected and
//! re-resolved. This adds no network I/O or persistent state.

use crate::manifest;
use beamtalk_core::ast::ProtocolDefinition;
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_project::dependency_graph::{dependency_source_dir, discover_dependency_graph};
use camino::{Utf8Path, Utf8PathBuf};
use std::collections::{BTreeMap, HashMap};
use std::sync::{Mutex, OnceLock, PoisonError};
use std::time::SystemTime;
use tracing::warn;

/// Resolve dependency class metadata for `project_root` without performing
/// any network I/O.
///
/// Returns `(has_package_dependencies, class_infos, protocol_defs)`:
/// - `has_package_dependencies` mirrors `beamtalk lint`'s `run_lint`-computed
///   flag: read from the manifest's
///   `[dependencies]` table regardless of whether any individual dependency
///   could actually be resolved on disk, so a dependency that hasn't been
///   fetched yet doesn't flip diagnostic behaviour between runs.
/// - `class_infos` contains every class defined in a dependency whose
///   checkout is present on disk.
/// - `protocol_defs` contains the full AST of every *provision-bearing*
///   protocol defined in a dependency whose checkout is present on disk
///   (ADR 0127 §10a; BT-3591) — the trait-flattening counterpart to
///   `class_infos`, so a cross-package `uses:` can flatten against it
///   instead of reporting "no source available" (see
///   `trait_expansion::expand_module`'s doc). A dependency whose checkout
///   isn't present on disk contributes nothing here either — same
///   best-effort skip as `class_infos`.
///
/// Returns `(false, Vec::new(), Vec::new())` if `project_root` has no
/// `beamtalk.toml`.
#[must_use]
pub fn resolve_dependency_class_infos(
    project_root: &Utf8Path,
) -> (bool, Vec<ClassInfo>, Vec<ProtocolDefinition>) {
    let scan = resolve_dependency_class_infos_with_sources(project_root);
    (
        scan.has_package_dependencies,
        scan.class_infos,
        scan.protocol_defs,
    )
}

/// Everything [`resolve_dependency_class_infos_with_sources`] reads from the
/// dependency checkouts on disk.
#[derive(Debug, Default)]
pub struct DependencyScan {
    /// Whether the manifest declares `[dependencies]` — see
    /// [`resolve_dependency_class_infos`].
    pub has_package_dependencies: bool,
    /// Whether some dependency is not on disk, or a manifest or source file
    /// could not be read or parsed, so the classes below may not be all of them.
    pub missing_dependencies: bool,
    /// Every class defined in a dependency whose checkout is on disk.
    pub class_infos: Vec<ClassInfo>,
    /// Every provision-bearing protocol AST from those dependencies.
    pub protocol_defs: Vec<ProtocolDefinition>,
    /// The source identity of each protocol in `protocol_defs`.
    pub protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
    /// Every protocol those dependencies declare, stamped with its package.
    pub protocol_infos: Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    /// Every type alias they declare, `internal` ones included (see
    /// [`dependency_protocol_alias_infos`]).
    pub alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Each scanned dependency's own package-bundled FFI stub directory (ADR
    /// 0075 layer 2), in compile order — the dependency stub tier MCP `lint`
    /// types FFI calls with, as `beamtalk lint` does (BT-4643).
    pub stub_dirs: Vec<crate::ffi_type_registry::DependencyStubsDir>,
}

/// One dependency of a package, as found on disk by [`dependency_layout`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependencyCheckout {
    /// The name it is declared under.
    pub name: String,
    /// Its checkout root.
    pub root: Utf8PathBuf,
    /// Where its Beamtalk source lives: `src/`, or the root itself
    /// ([`dependency_source_dir`]).
    pub src: Utf8PathBuf,
    /// Names of its own direct dependencies, from its `beamtalk.toml`.
    pub dependencies: Vec<String>,
    /// Its own `[stubs] path` (ADR 0075 layer 2), if it declares one.
    pub stubs_dir: Option<Utf8PathBuf>,
}

/// A package's declared dependencies, as far as they are on disk — the one
/// walk `beamtalk lint`'s offline scan ([`resolve_dependency_class_infos_with_sources`])
/// and the LSP's dependency preload (BT-4777) both start from, so they agree
/// on what is a dependency, where it lives and whether the picture is
/// complete. No network I/O.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DependencyLayout {
    /// Whether the manifest declares `[dependencies]` — the rule
    /// `build`/`lint`/`test` share (a malformed manifest conservatively
    /// assumes dependencies; no manifest, none).
    pub has_package_dependencies: bool,
    /// Whether `beamtalk.toml` exists but could not be read. Nothing is
    /// known about the dependencies then ([`Self::found`] is empty and
    /// [`Self::all_found`] is `false`).
    pub manifest_unreadable: bool,
    /// The manifest's `[package] name`, when it was read.
    pub package_name: Option<String>,
    /// Every transitive dependency found on disk, in discovery order.
    pub found: Vec<DependencyCheckout>,
    /// Whether that is all of them: each transitive dependency was found
    /// with a UTF-8 path and a readable manifest. `true` for a directory
    /// with no manifest, which has none to miss.
    pub all_found: bool,
}

impl DependencyLayout {
    /// Each found dependency's own package-bundled FFI stub directory (ADR
    /// 0075 layer 2), in compile order — the dependency stub tier
    /// [`crate::ffi_type_registry::resolve_package_type_registry`] takes.
    #[must_use]
    pub fn stub_dirs(&self) -> Vec<crate::ffi_type_registry::DependencyStubsDir> {
        let root_name = self.package_name.as_deref().unwrap_or_default();
        order_for_compile(
            self.found.iter().collect(),
            root_name,
            |dep| &dep.name,
            |dep| &dep.dependencies,
        )
        .into_iter()
        .filter_map(|dep| {
            Some(crate::ffi_type_registry::DependencyStubsDir {
                package: dep.name.clone(),
                stubs_dir: dep.stubs_dir.clone()?,
            })
        })
        .collect()
    }
}

/// Walk `project_root`'s transitive dependency graph over whatever
/// checkouts are on disk ([`DependencyLayout`]).
#[must_use]
pub fn dependency_layout(project_root: &Utf8Path) -> DependencyLayout {
    let read = manifest::find_manifest_full(project_root);
    // A manifest that cannot be read conservatively counts as declaring some.
    let has_package_dependencies = match &read {
        Ok(Some(parsed)) => !parsed.dependencies.is_empty(),
        Ok(None) => false,
        Err(_) => true,
    };
    let parsed = match read {
        Ok(Some(parsed)) => parsed,
        Ok(None) => {
            return DependencyLayout {
                has_package_dependencies,
                manifest_unreadable: false,
                package_name: None,
                found: Vec::new(),
                all_found: true,
            };
        }
        Err(_) => {
            return DependencyLayout {
                has_package_dependencies,
                manifest_unreadable: true,
                package_name: None,
                found: Vec::new(),
                all_found: false,
            };
        }
    };
    let package_name = parsed.package.name.clone();
    let graph = discover_dependency_graph(project_root, parsed.dependencies);
    let found = graph
        .found
        .into_iter()
        .map(|dep| {
            let stubs_dir =
                manifest::parse_dependency_manifest_full(&dep.root.join("beamtalk.toml"))
                    .ok()
                    .and_then(|dep_manifest| dep_manifest.stubs_dir(&dep.root));
            DependencyCheckout {
                src: dependency_source_dir(&dep.root),
                name: dep.name,
                root: dep.root,
                dependencies: dep.dependencies,
                stubs_dir,
            }
        })
        .collect();
    DependencyLayout {
        has_package_dependencies,
        manifest_unreadable: false,
        package_name: Some(package_name),
        found,
        all_found: graph.all_found,
    }
}

/// [`resolve_dependency_class_infos`], also returning the source identity
/// (path and text) of every carried dependency protocol, first definition
/// wins — so a diagnostic raised in a flattened provision of a dependency's
/// trait is reported against that trait's file and line (ADR 0127 §3).
#[must_use]
pub fn resolve_dependency_class_infos_with_sources(project_root: &Utf8Path) -> DependencyScan {
    let layout = dependency_layout(project_root);
    let has_package_dependencies = layout.has_package_dependencies;
    let mut missing_dependencies = !layout.all_found;
    let mut protocol_sources = beamtalk_core::semantic_analysis::ProtocolSourceMap::new();
    let Some(root_name) = layout.package_name else {
        return DependencyScan {
            has_package_dependencies,
            missing_dependencies,
            protocol_sources,
            ..DependencyScan::default()
        };
    };
    let mut class_infos = Vec::new();
    let mut protocol_defs = Vec::new();
    let mut protocol_infos = Vec::new();
    let mut alias_infos = Vec::new();
    let mut scanned: Vec<DiscoveredDep> = Vec::new();

    // The transitive walk over whatever checkouts are on disk — no network
    // I/O — shared with the LSP (BT-4611, BT-4777).
    for dep in layout.found {
        let scan = scan_dep(&dep.root, &dep.name);
        missing_dependencies |= scan
            .as_ref()
            .is_none_or(|scan| !scan.all_read || scan.parse_errors);
        if let Some(scan) = scan {
            scanned.push(DiscoveredDep {
                name: dep.name,
                dependencies: dep.dependencies,
                scan,
                stubs_dir: dep.stubs_dir,
            });
        }
    }

    // Flatten in the compile order of the graph compile, each dependency
    // against its own protocols and then those of the dependencies before it
    // that it reaches in the graph (BT-3678, BT-4375), so the exports equal a
    // cold build's (BT-3684).
    let dependencies: BTreeMap<String, Vec<String>> = scanned
        .iter()
        .map(|dep| (dep.name.clone(), dep.dependencies.clone()))
        .collect();
    // Each dependency flattened so far, with its own protocol ASTs.
    let mut flattened: Vec<(String, Vec<ProtocolDefinition>)> = Vec::new();
    let ordered = compile_order(scanned, &root_name);
    for dep in &ordered {
        let closure =
            beamtalk_core::compilation::dep_order::dependency_closure(&dependencies, &dep.name);
        let prior_protocol_defs = flattened
            .iter()
            .filter(|(name, _)| closure.contains(name))
            .flat_map(|(_, defs)| defs.iter().cloned());
        let exports = dep.scan.into_exports(prior_protocol_defs);
        class_infos.extend(exports.class_infos);
        beamtalk_core::semantic_analysis::protocol_source::merge_protocol_sources(
            &mut protocol_sources,
            exports.protocol_sources,
        );
        protocol_infos.extend(exports.protocol_infos);
        alias_infos.extend(exports.alias_infos);
        // The ASTs carry this dependency's own internal aliases expanded
        // (BT-4707), before a later dependency or the consumer flattens them.
        let own_protocol_defs = exports.protocol_defs;
        protocol_defs.extend(own_protocol_defs.iter().cloned());
        flattened.push((dep.name.clone(), own_protocol_defs));
    }

    let stub_dirs = ordered
        .iter()
        .filter_map(|dep| {
            Some(crate::ffi_type_registry::DependencyStubsDir {
                package: dep.name.clone(),
                stubs_dir: dep.stubs_dir.clone()?,
            })
        })
        .collect();

    DependencyScan {
        has_package_dependencies,
        missing_dependencies,
        class_infos,
        protocol_defs,
        protocol_sources,
        protocol_infos,
        alias_infos,
        stub_dirs,
    }
}

impl From<DependencyScan> for crate::lint_pipeline::DependencyMetadata {
    fn from(scan: DependencyScan) -> Self {
        Self {
            missing_dependencies: scan.missing_dependencies,
            class_infos: scan.class_infos,
            protocol_infos: scan.protocol_infos,
            protocol_defs: scan.protocol_defs,
            protocol_sources: scan.protocol_sources,
            alias_infos: scan.alias_infos,
        }
    }
}

/// A dependency module's protocol and type-alias infos, as a consumer
/// pre-loads them: protocols stamped with `dep_name` so the registry applies
/// the `uses:` shadowing rule to a bare type annotation too (BT-3941), and
/// every alias stamped with it, `internal` ones included, so
/// `AliasRegistry::add_pre_loaded`'s seeding-boundary filter can drop those.
///
/// Shared by the build path's dependency index and this module's offline
/// scan, so both surfaces pre-load the same dependency metadata (BT-4585).
#[must_use]
pub fn dependency_protocol_alias_infos(
    module: &beamtalk_core::ast::Module,
    dep_name: &str,
    file: Option<&str>,
) -> (
    Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
) {
    let mut protocol_infos =
        beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::extract_protocol_infos(
            module,
        );
    for info in &mut protocol_infos {
        info.package = Some(dep_name.into());
    }
    let alias_infos =
        beamtalk_core::semantic_analysis::alias_registry::AliasRegistry::extract_package_alias_infos(
            module,
            Some(dep_name),
            file,
        );
    (protocol_infos, alias_infos)
}

/// A dependency found on disk by [`resolve_dependency_class_infos`]'s walk.
struct DiscoveredDep {
    name: String,
    /// Names of its own direct dependencies, from its `beamtalk.toml`.
    dependencies: Vec<String>,
    scan: std::sync::Arc<ScannedDependency>,
    /// Its own `[stubs] path` (ADR 0075 layer 2), if it declares one.
    stubs_dir: Option<Utf8PathBuf>,
}

/// `deps` in the order the graph compile (`beamtalk build`) compiles them
/// ([`beamtalk_core::compilation::dep_order::topological_order`]); in discovery order, with a
/// warning, if the graph has a cycle. Dependencies named only as an edge —
/// whose checkout is not on disk — are not part of it.
fn compile_order(deps: Vec<DiscoveredDep>, root_name: &str) -> Vec<DiscoveredDep> {
    order_for_compile(deps, root_name, |dep| &dep.name, |dep| &dep.dependencies)
}

/// [`compile_order`] over any per-dependency record — shared with
/// [`DependencyLayout::stub_dirs`], so both order a package's dependencies
/// the way the graph compile does.
fn order_for_compile<T>(
    deps: Vec<T>,
    root_name: &str,
    name: impl Fn(&T) -> &str,
    edges: impl Fn(&T) -> &[String],
) -> Vec<T> {
    let graph = deps
        .iter()
        .map(|dep| (name(dep).to_string(), edges(dep).to_vec()))
        .collect();
    let order = match beamtalk_core::compilation::dep_order::topological_order(&graph, root_name) {
        Ok(order) => order,
        Err(e) => {
            warn!(error = %e, "Dependency graph is not orderable; flattening in discovery order");
            return deps;
        }
    };
    let mut by_name: HashMap<String, T> = deps
        .into_iter()
        .map(|dep| (name(&dep).to_string(), dep))
        .collect();
    order
        .iter()
        .filter_map(|name| by_name.remove(name))
        .collect()
}

/// Cheap staleness signal for a dependency's source tree: the
/// number of `.bt` files under it plus the latest modification time across
/// them, both far cheaper to compute than reading, lexing, and parsing every
/// file — so checking this on every call is worth it even though a cache
/// *hit* still pays for one [`std::fs::metadata`] call per file. A dependency
/// checkout is only ever replaced wholesale by a later `beamtalk
/// build`/re-fetch, so this (rather than hashing file contents) is enough to
/// detect that.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct DepFingerprint {
    file_count: usize,
    max_mtime: Option<SystemTime>,
}

impl DepFingerprint {
    fn of(files: &[Utf8PathBuf]) -> Self {
        let max_mtime = files
            .iter()
            .filter_map(|f| std::fs::metadata(f).and_then(|m| m.modified()).ok())
            .max();
        Self {
            file_count: files.len(), // count from walker; metadata() failures don't adjust this
            max_mtime,
        }
    }
}

/// One source file of a scanned dependency and the classes it declares, for a
/// consumer that indexes them by module (`beamtalk build`'s class → module
/// index; the module name is the consumer's rule).
#[derive(Debug, Clone)]
pub struct ScannedDependencyFile {
    pub path: Utf8PathBuf,
    /// Class names in declaration order.
    pub class_names: Vec<String>,
}

/// A scanned dependency: its *unflattened* class infos plus the trait users
/// and provision-bearing protocol ASTs (ADR 0127 §10a; BT-3591) to flatten
/// them with once every dependency's protocols are known (BT-3678).
///
/// The one reading of a dependency's sources, shared by `beamtalk build` (its
/// dependency class index) and `beamtalk lint` / MCP `lint`
/// ([`resolve_dependency_class_infos_with_sources`]), so they agree on what a
/// dependency exports (BT-6045).
#[derive(Debug)]
pub struct ScannedDependency {
    /// The package this is (stamped on every class, protocol and alias).
    pub dep_name: String,
    /// The source files that were read, in path order.
    pub files: Vec<ScannedDependencyFile>,
    /// Every class, trait provisions not yet flattened in; each is stamped with
    /// the package, and marked `surface_incomplete` when its file has parse
    /// errors (as `build`'s Pass 1 marks the package's own).
    pub class_infos: Vec<ClassInfo>,
    trait_users: beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector,
    /// Its protocols and type aliases ([`dependency_protocol_alias_infos`]).
    protocol_infos: Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Whether every file could be read.
    all_read: bool,
    /// Whether a file has parse errors, so the parser may have dropped one of
    /// its declarations.
    parse_errors: bool,
}

/// What a dependency exports to its consumers: its [`ScannedDependency`] with
/// trait provisions flattened and its `internal` aliases expanded.
#[derive(Debug, Default)]
pub struct DependencyExports {
    pub class_infos: Vec<ClassInfo>,
    pub protocol_infos: Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    /// The carried protocol ASTs, `internal` aliases expanded (BT-4707).
    pub protocol_defs: Vec<ProtocolDefinition>,
    pub alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Source identity of each protocol in `protocol_defs` (ADR 0127 §3).
    pub protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
}

impl ScannedDependency {
    /// The exports of this dependency: its classes flattened against its own
    /// protocols and then `extra_protocol_defs` — those of the dependencies it
    /// may `uses:` (BT-3678) — so a cold build and the offline scan export the
    /// same `class_infos` (BT-3684).
    pub fn into_exports(
        &self,
        extra_protocol_defs: impl IntoIterator<Item = ProtocolDefinition>,
    ) -> DependencyExports {
        let mut class_infos = self.class_infos.clone();
        self.trait_users
            .flatten(&mut class_infos, extra_protocol_defs, Some(&self.dep_name));
        // BT-4615: after flattening, which replaces trait-users' infos.
        let mut protocol_infos = self.protocol_infos.clone();
        crate::dependency_aliases::expand_dependency_class_aliases(
            &self.alias_infos,
            &mut class_infos,
            &mut protocol_infos,
        );
        // BT-4707: the exported protocol ASTs too — flattened (above) against
        // the unexpanded ones in this dependency's own alias scope.
        let mut protocol_defs = self.trait_users.protocol_defs().to_vec();
        crate::dependency_aliases::expand_dependency_protocol_defs(
            &self.alias_infos,
            &mut protocol_defs,
        );
        DependencyExports {
            class_infos,
            protocol_infos,
            protocol_defs,
            alias_infos: self.alias_infos.clone(),
            protocol_sources: self.trait_users.protocol_sources().clone(),
        }
    }
}

/// A [`ScannedDependency`] tagged with the [`DepFingerprint`] it was scanned under.
type CachedDepClassInfos = (DepFingerprint, std::sync::Arc<ScannedDependency>);

/// Process-lifetime cache of [`scan_dep`] results, keyed by
/// dependency checkout path. See the module docs for why this
/// exists. Not persisted to disk — cleared automatically when the process
/// (e.g. the `beamtalk-mcp` server) restarts.
static CLASS_INFO_CACHE: OnceLock<Mutex<HashMap<Utf8PathBuf, CachedDepClassInfos>>> =
    OnceLock::new();

fn class_info_cache() -> &'static Mutex<HashMap<Utf8PathBuf, CachedDepClassInfos>> {
    CLASS_INFO_CACHE.get_or_init(|| Mutex::new(HashMap::new()))
}

#[cfg(test)]
static PARSE_CALLS: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// The `.bt` sources of the dependency at `dep_root`: its `src/` (or the
/// checkout root without one), without `stubs/` — type-only and a hard error
/// outside the stubs-registry pipeline (ADR 0075). The rule every surface
/// shares ([`beamtalk_core::file_walker::collect_project_source_files`]).
///
/// # Errors
///
/// Returns an error if the source directory cannot be walked.
pub fn dependency_source_files(dep_root: &Utf8Path) -> miette::Result<Vec<Utf8PathBuf>> {
    beamtalk_core::file_walker::collect_project_source_files(dep_root)
}

/// Reads every source of the dependency at `dep_root` into a
/// [`ScannedDependency`]. Nothing is cached; see [`scan_dep`] for the
/// process-lifetime cache the offline `lint` surfaces add.
///
/// A file that cannot be read is skipped with a warning (and the scan is then
/// not cacheable); one that fails to parse still contributes what parsed.
///
/// # Errors
///
/// Returns an error if the dependency's source directory cannot be walked.
pub fn scan_dependency_sources(
    dep_root: &Utf8Path,
    dep_name: &str,
) -> miette::Result<ScannedDependency> {
    Ok(scan_source_files(
        &dependency_source_files(dep_root)?,
        dep_name,
    ))
}

fn scan_source_files(files: &[Utf8PathBuf], dep_name: &str) -> ScannedDependency {
    #[cfg(test)]
    PARSE_CALLS.fetch_add(1, std::sync::atomic::Ordering::Relaxed);

    let mut scanned_files = Vec::new();
    let mut class_infos = Vec::new();
    // Trait users and provision-bearing protocols (ADR 0127 §10a; BT-3591).
    let mut trait_users =
        beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector::for_package(
            dep_name,
        );
    let mut protocol_infos = Vec::new();
    let mut alias_infos = Vec::new();
    let mut all_read = true;
    let mut parse_errors = false;
    for file in files {
        let source = match std::fs::read_to_string(file) {
            Ok(source) => source,
            Err(e) => {
                warn!(dep = %dep_name, file = %file, error = %e, "Failed to read dependency source file");
                all_read = false;
                continue;
            }
        };

        let tokens = lex_with_eof(&source);
        let (mut module, parse_diags) = parse(tokens);
        // One compilation unit per class (BT-4721): a dependency's same-file
        // `>>` is a method of its class, as `beamtalk build`'s scan sees it.
        let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);
        let mut file_class_infos =
            beamtalk_core::semantic_analysis::ClassHierarchy::extract_class_infos(&module);
        // A file with parse *errors* may have an under-recovered method
        // surface, so its classes are marked `surface_incomplete` and the
        // receiver-knowledge classifier treats them as `Open`.
        if parse_diags
            .iter()
            .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        {
            parse_errors = true;
            for info in &mut file_class_infos {
                info.surface_incomplete = true;
            }
        }
        // Stamped while each file's classes are still isolated, as `build`'s
        // Pass 1 stamps the package's own (see `stamp_package_on_infos`).
        beamtalk_core::semantic_analysis::ClassHierarchy::stamp_package_on_infos(
            &mut file_class_infos,
            dep_name,
        );
        class_infos.extend(file_class_infos);
        trait_users.add_source_file(&module, file.as_str(), &source, Some(dep_name));
        let (module_protocols, module_aliases) =
            dependency_protocol_alias_infos(&module, dep_name, Some(file.as_str()));
        protocol_infos.extend(module_protocols);
        alias_infos.extend(module_aliases);
        scanned_files.push(ScannedDependencyFile {
            path: file.clone(),
            class_names: module
                .classes
                .iter()
                .map(|c| c.name.name.to_string())
                .collect(),
        });
    }

    ScannedDependency {
        dep_name: dep_name.to_string(),
        files: scanned_files,
        class_infos,
        trait_users,
        protocol_infos,
        alias_infos,
        all_read,
        parse_errors,
    }
}

/// [`scan_dependency_sources`], reusing a cached result when the dependency's
/// [`DepFingerprint`] hasn't changed since the last call. `None` if its source
/// directory can't be walked.
fn scan_dep(dep_root: &Utf8Path, dep_name: &str) -> Option<std::sync::Arc<ScannedDependency>> {
    let search_dir = dependency_source_dir(dep_root);

    let files = match dependency_source_files(dep_root) {
        Ok(files) => files,
        Err(e) => {
            warn!(dep = %dep_name, error = %e, "Failed to walk dependency source directory");
            return None;
        }
    };

    let fingerprint = DepFingerprint::of(&files);
    let cache = class_info_cache();
    let cached = cache
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .get(&search_dir)
        .filter(|(cached_fingerprint, _)| *cached_fingerprint == fingerprint)
        .map(|(_, scanned)| std::sync::Arc::clone(scanned));
    if cached.is_some() {
        return cached;
    }

    let scanned = std::sync::Arc::new(scan_source_files(&files, dep_name));
    // Only cache a result derived from every file being read successfully —
    // caching a partial result under this fingerprint would make a transient read failure
    // (e.g. a lock from a concurrent `beamtalk build`) sticky until the fingerprint changes.
    if scanned.all_read {
        cache.lock().unwrap_or_else(PoisonError::into_inner).insert(
            search_dir.clone(),
            (fingerprint, std::sync::Arc::clone(&scanned)),
        );
    }
    Some(scanned)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    fn write(path: &std::path::Path, contents: &str) {
        if let Some(parent) = path.parent() {
            fs::create_dir_all(parent).unwrap();
        }
        fs::write(path, contents).unwrap();
    }

    const APP_MANIFEST_WITH_DEPS: &str = "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nmid = { path = \"../mid\" }\n";

    #[test]
    fn layout_without_a_manifest_has_nothing_to_miss() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        let layout = dependency_layout(root);
        assert!(!layout.has_package_dependencies);
        assert!(!layout.manifest_unreadable);
        assert!(layout.found.is_empty());
        assert!(layout.all_found);
    }

    #[test]
    fn layout_with_a_malformed_manifest_assumes_dependencies() {
        let tmp = TempDir::new().unwrap();
        write(
            &tmp.path().join("beamtalk.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\nbad = 42\n",
        );
        let layout = dependency_layout(Utf8Path::from_path(tmp.path()).unwrap());
        assert!(layout.has_package_dependencies);
        assert!(layout.manifest_unreadable);
        assert!(layout.found.is_empty());
        assert!(!layout.all_found);
    }

    /// BT-7014: the parser drops a class whose header it cannot read, so the
    /// classes found are not all of them, on a cached scan too.
    #[test]
    fn a_dependency_file_with_parse_errors_is_a_missing_part() {
        for (source, expected) in [
            ("Object subclass: Dep\n", false),
            ("Collection(E subclass: Dep\n", true),
        ] {
            let tmp = TempDir::new().unwrap();
            let base = Utf8Path::from_path(tmp.path()).unwrap();
            for (path, text) in [
                (
                    "app/beamtalk.toml",
                    "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
                     [dependencies]\ndep = { path = \"../dep\" }\n",
                ),
                (
                    "dep/beamtalk.toml",
                    "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
                ),
                ("dep/src/dep.bt", source),
            ] {
                write(&base.join(path).into_std_path_buf(), text);
            }
            for _ in 0..2 {
                let scan = resolve_dependency_class_infos_with_sources(&base.join("app"));
                assert_eq!(scan.missing_dependencies, expected, "{source}");
            }
        }
    }

    #[test]
    fn layout_finds_path_dependencies_transitively_with_their_stubs() {
        let tmp = TempDir::new().unwrap();
        let base = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            &base.join("app/beamtalk.toml").into_std_path_buf(),
            APP_MANIFEST_WITH_DEPS,
        );
        write(
            &base.join("mid/beamtalk.toml").into_std_path_buf(),
            "[package]\nname = \"mid\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nleaf = { path = \"../leaf\" }\n\n[stubs]\npath = \"stubs/\"\n",
        );
        write(
            &base.join("mid/src/m.bt").into_std_path_buf(),
            "Object subclass: Mid\n",
        );
        write(
            &base.join("leaf/beamtalk.toml").into_std_path_buf(),
            "[package]\nname = \"leaf\"\nversion = \"0.1.0\"\n",
        );

        let layout = dependency_layout(&base.join("app"));
        assert!(layout.has_package_dependencies);
        assert!(layout.all_found);
        assert_eq!(layout.package_name.as_deref(), Some("app"));
        let found: Vec<_> = layout
            .found
            .iter()
            .map(|d| (d.name.as_str(), d.src.clone()))
            .collect();
        assert_eq!(
            found,
            [
                ("mid", base.join("mid/src")),
                // No `src/`: the checkout root is the source directory.
                ("leaf", base.join("leaf")),
            ]
        );
        let stubs = layout.stub_dirs();
        assert_eq!(stubs.len(), 1, "only `mid` declares a stubs dir");
        assert_eq!(stubs[0].package, "mid");
        assert_eq!(stubs[0].stubs_dir, base.join("mid/stubs"));
    }

    // `resolve_dependency_class_infos` reads/writes a
    // process-wide `CLASS_INFO_CACHE` (and, in test builds, the
    // `PARSE_CALLS` counter used to observe cache hits/misses). Every test
    // in this module is serialized under the same key so they can't race on
    // that shared state when the test binary runs with multiple threads.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn no_manifest_returns_empty() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(!has_deps);
        assert!(infos.is_empty());
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn no_dependencies_section_returns_false_and_empty() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n",
        );
        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(!has_deps);
        assert!(infos.is_empty());
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn git_dependency_checkout_present_resolves_classes() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        // Simulate a prior `beamtalk build` having already fetched the dep.
        write(
            tmp.path()
                .join("_build/deps/http/src/http_server.bt")
                .as_path(),
            "Object subclass: HTTPServer\n",
        );

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(
            infos.iter().any(|c| c.name == "HTTPServer"),
            "expected HTTPServer in resolved class infos, got {infos:?}"
        );
    }

    /// BT-3673: the offline dependency scan flattens a trait declared in one
    /// of the dependency's files into the `ClassInfo` of its user in another,
    /// so a consumer's typed call to the provided method does not report DNU.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn dependency_class_infos_flatten_cross_file_trait_provisions() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        let dep_src = tmp.path().join("_build/deps/http/src");
        write(
            dep_src.join("tagged.bt").as_path(),
            "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
        );
        write(
            dep_src.join("widget.bt").as_path(),
            "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"w\"\n",
        );

        let (_, infos, _) = resolve_dependency_class_infos(root);
        let widget = infos
            .iter()
            .find(|c| c.name == "Widget")
            .expect("Widget resolved from the dependency checkout");
        assert!(
            widget.methods.iter().any(|m| m.selector == "tag"),
            "Widget must carry Tagged's provided `tag`: {:?}",
            widget
                .methods
                .iter()
                .map(|m| &m.selector)
                .collect::<Vec<_>>()
        );
    }

    /// BT-4615: the MCP-lint scanner expands a dependency's `internal type`
    /// aliases *after* trait flattening, which re-extracts a trait-user's
    /// `ClassInfo` from its AST. Both the class's own method and a provision
    /// from the dependency's protocol mention the alias.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn dependency_internal_alias_is_expanded_after_trait_flattening() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        let dep_src = tmp.path().join("_build/deps/http/src");
        write(
            dep_src.join("tagged.bt").as_path(),
            "internal type Secret = Integer\n\
             Protocol define: Tagged\n  name -> String\n\n  tag -> Secret => 1\n",
        );
        write(
            dep_src.join("widget.bt").as_path(),
            "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"w\"\n  \
             thing -> Secret => 42\n",
        );

        let (_, infos, _) = resolve_dependency_class_infos(root);
        let widget = infos.iter().find(|c| c.name == "Widget").unwrap();
        for sel in ["thing", "tag"] {
            let ret = widget
                .methods
                .iter()
                .find(|m| m.selector == sel)
                .and_then(|m| m.return_type.as_ref())
                .map(ToString::to_string);
            assert_eq!(ret.as_deref(), Some("Integer"), "{sel}");
        }
    }

    /// BT-3915: a dependency's `uses: Comparable` of its *own* `Comparable`
    /// resolves to that protocol in the offline (MCP) export, as in the real
    /// compile (`deps/path.rs`) — never to the stdlib's same-named one, which
    /// only a *consumer's* bare `uses: Comparable` gets.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn dependency_own_stdlib_named_protocol_is_flattened_not_the_stdlibs() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nranks = { git = \"https://example.com/ranks.git\", tag = \"v1.0.0\" }\n",
        );
        let dep_src = tmp.path().join("_build/deps/ranks/src");
        write(
            dep_src.join("comparable.bt").as_path(),
            "Protocol define: Comparable\n  < other -> Boolean\n\n  foo => 1\n",
        );
        write(
            dep_src.join("rank.bt").as_path(),
            "Object subclass: Rank\n  uses: Comparable\n  < other => true\n",
        );

        let (_, infos, _) = resolve_dependency_class_infos(root);
        let rank = infos
            .iter()
            .find(|c| c.name == "Rank")
            .expect("Rank resolved from the dependency checkout");
        let selectors: Vec<_> = rank.methods.iter().map(|m| &m.selector).collect();
        assert!(
            selectors.iter().any(|s| *s == "foo"),
            "Rank must carry its own package's `foo`: {selectors:?}"
        );
        assert!(
            !selectors.iter().any(|s| *s == "between:and:"),
            "Rank must not carry the stdlib Comparable's provisions: {selectors:?}"
        );
    }

    /// ADR 0127 §10a / BT-3591: a dependency's *provision-bearing* protocol
    /// (a trait) is yielded as a full AST alongside its `ClassInfo`s, so a
    /// cross-package `uses: http@Retryable` can flatten against it — the
    /// trait-flattening counterpart to the class-resolution test above. A
    /// requirement-only protocol in the same dependency is carried too
    /// (BT-5881), so a cross-package `uses:` of it resolves.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn git_dependency_checkout_present_resolves_provision_bearing_protocol_defs() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path()
                .join("_build/deps/http/src/retryable.bt")
                .as_path(),
            "Protocol define: Retryable\n  \
             attempt -> Boolean\n\n  \
             retryTwice -> Boolean => self attempt or: [self attempt]\n",
        );
        write(
            tmp.path()
                .join("_build/deps/http/src/printable.bt")
                .as_path(),
            "Protocol define: Printable\n  asString -> String\n",
        );

        let (has_deps, _infos, protocol_defs) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert_eq!(
            protocol_defs.len(),
            2,
            "expected both protocols to be carried, got {protocol_defs:?}"
        );
        let mut names: Vec<_> = protocol_defs.iter().map(|d| d.name.name.as_str()).collect();
        names.sort_unstable();
        assert_eq!(names, ["Printable", "Retryable"]);
    }

    /// A registry dependency lands in the same `_build/deps/<name>/`
    /// checkout as a git dependency, so the offline walk must find its classes
    /// the same way.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn registry_dependency_checkout_present_resolves_classes() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nyaml = \"0.2.1\"\n",
        );
        write(
            tmp.path()
                .join("_build/deps/yaml/src/yaml_parser.bt")
                .as_path(),
            "Object subclass: YAMLParser\n",
        );

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(
            infos.iter().any(|c| c.name == "YAMLParser"),
            "expected YAMLParser in resolved class infos, got {infos:?}"
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn git_dependency_not_yet_fetched_is_skipped() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );

        // No `_build/deps/http/` checkout — best-effort skip, not an error.
        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(infos.is_empty());
    }

    /// BT-4585: the offline scan carries the dependency's protocol and
    /// type-alias infos — stamped with its package, `internal` aliases
    /// included for `AliasRegistry::add_pre_loaded` to filter — so MCP
    /// `lint` pre-loads the same dependency metadata as `beamtalk lint`.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn path_dependency_protocol_and_alias_infos_are_collected() {
        let tmp = TempDir::new().unwrap();
        let project_dir = tmp.path().join("app");
        let root = Utf8Path::from_path(project_dir.as_path()).unwrap();
        write(
            project_dir.join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nutils = { path = \"../utils\" }\n",
        );
        write(
            tmp.path().join("utils/src/types.bt").as_path(),
            "type Status = #active | #inactive\n\
             internal type Secret = Integer\n\n\
             Protocol define: Greetable\n  greet -> String\n",
        );

        let metadata: crate::lint_pipeline::DependencyMetadata =
            resolve_dependency_class_infos_with_sources(root).into();
        let greetable = metadata
            .protocol_infos
            .iter()
            .find(|p| p.name == "Greetable")
            .expect("Greetable protocol info");
        assert_eq!(greetable.package.as_deref(), Some("utils"));
        let status = metadata
            .alias_infos
            .iter()
            .find(|a| a.name == "Status")
            .expect("Status alias info");
        assert!(!status.is_internal);
        assert_eq!(status.package.as_deref(), Some("utils"));
        assert!(
            metadata
                .alias_infos
                .iter()
                .any(|a| a.name == "Secret" && a.is_internal),
            "internal aliases are carried for the seeding filter: {:?}",
            metadata.alias_infos
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn path_dependency_resolves_classes() {
        // Both the project and its sibling path dependency live inside the
        // same `TempDir` (`<tmp>/app/` and `<tmp>/utils/`) so `../utils`
        // resolves within the isolated tempdir rather than escaping into its
        // shared parent, which would leak files outside the fixture and risk
        // collisions between concurrent test runs.
        let tmp = TempDir::new().unwrap();
        let project_dir = tmp.path().join("app");
        let root = Utf8Path::from_path(project_dir.as_path()).unwrap();
        write(
            project_dir.join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nutils = { path = \"../utils\" }\n",
        );
        write(
            tmp.path().join("utils/src/utils.bt").as_path(),
            "Object subclass: Utils\n",
        );

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(
            infos.iter().any(|c| c.name == "Utils"),
            "expected Utils in resolved class infos, got {infos:?}"
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn cache_hit_avoids_reparsing_unchanged_dependency() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path()
                .join("_build/deps/http/src/http_server.bt")
                .as_path(),
            "Object subclass: HTTPServer\n",
        );

        // Reset to a known baseline: a prior
        // test panicking mid-run under `#[serial]` would otherwise leave
        // this process-wide counter at an arbitrary value, making a
        // spurious failure here harder to diagnose than "expected 0, got N".
        PARSE_CALLS.store(0, std::sync::atomic::Ordering::Relaxed);

        let (_, infos1, _) = resolve_dependency_class_infos(root);
        let calls_after_first = PARSE_CALLS.load(std::sync::atomic::Ordering::Relaxed);
        assert!(
            calls_after_first > 0,
            "first call should have parsed the dependency file, got 0 parse calls"
        );
        let (_, infos2, _) = resolve_dependency_class_infos(root);
        let calls_after_second = PARSE_CALLS.load(std::sync::atomic::Ordering::Relaxed);

        assert_eq!(
            calls_after_first, calls_after_second,
            "second call against an unchanged checkout should be served from cache, not re-parsed"
        );
        assert_eq!(infos1, infos2);
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn changed_dependency_file_is_detected_and_reparsed() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
        );
        let dep_file = tmp.path().join("_build/deps/http/src/http_server.bt");
        write(dep_file.as_path(), "Object subclass: HTTPServer\n");

        // Reset to a known baseline — see the comment in
        // `cache_hit_avoids_reparsing_unchanged_dependency` above.
        PARSE_CALLS.store(0, std::sync::atomic::Ordering::Relaxed);

        let (_, infos1, _) = resolve_dependency_class_infos(root);
        assert!(infos1.iter().any(|c| c.name == "HTTPServer"));
        let calls_after_first = PARSE_CALLS.load(std::sync::atomic::Ordering::Relaxed);
        assert!(
            calls_after_first > 0,
            "first call should have parsed the dependency file, got 0 parse calls"
        );

        // Simulate a rebuild replacing the checkout's contents. Bump the
        // mtime forward explicitly (rather than relying on real wall-clock
        // time, which can land within the same mtime-resolution tick on
        // some filesystems) so the fingerprint reliably observes the change.
        write(dep_file.as_path(), "Object subclass: HTTPClient\n");
        let bumped = std::fs::metadata(&dep_file).unwrap().modified().unwrap()
            + std::time::Duration::from_secs(5);
        std::fs::OpenOptions::new()
            .write(true)
            .open(&dep_file)
            .unwrap()
            .set_modified(bumped)
            .unwrap();

        let (_, infos2, _) = resolve_dependency_class_infos(root);
        let calls_after_second = PARSE_CALLS.load(std::sync::atomic::Ordering::Relaxed);

        assert!(
            calls_after_second > calls_after_first,
            "changed dependency checkout should be re-parsed, not served from a stale cache"
        );
        assert!(
            infos2.iter().any(|c| c.name == "HTTPClient"),
            "expected fresh parse to see the updated class, got {infos2:?}"
        );
        assert!(
            !infos2.iter().any(|c| c.name == "HTTPServer"),
            "cache should not have served the stale HTTPServer class, got {infos2:?}"
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn new_file_added_to_dependency_is_detected() {
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nutils = { git = \"https://example.com/utils.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/utils/src/a.bt").as_path(),
            "Object subclass: A\n",
        );

        let (_, infos1, _) = resolve_dependency_class_infos(root);
        assert!(infos1.iter().any(|c| c.name == "A"));
        assert!(!infos1.iter().any(|c| c.name == "B"));

        // Adding a file changes the fingerprint's file count immediately,
        // unlike mtime alone which can be coarse-grained on some
        // filesystems.
        write(
            tmp.path().join("_build/deps/utils/src/b.bt").as_path(),
            "Object subclass: B\n",
        );

        let (_, infos2, _) = resolve_dependency_class_infos(root);
        assert!(
            infos2.iter().any(|c| c.name == "B"),
            "expected newly added file's class to be picked up, got {infos2:?}"
        );
    }

    // Transitive dependency walk regression tests.

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn transitive_git_dependency_class_is_resolved() {
        // app -> a (direct, declared in app's own manifest) -> b (transitive,
        // declared only in a's checked-out manifest). Both checkouts already
        // exist under `_build/deps/`, simulating a prior `beamtalk build`.
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\na = { git = \"https://example.com/a.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/a/beamtalk.toml").as_path(),
            "[package]\nname = \"a\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nb = { git = \"https://example.com/b.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/a/src/a_class.bt").as_path(),
            "Object subclass: AClass\n",
        );
        // `b` is never declared in app's own beamtalk.toml — only reachable
        // by walking `a`'s manifest.
        write(
            tmp.path().join("_build/deps/b/src/b_class.bt").as_path(),
            "Object subclass: BClass\n",
        );

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(
            infos.iter().any(|c| c.name == "AClass"),
            "expected direct dependency's class, got {infos:?}"
        );
        assert!(
            infos.iter().any(|c| c.name == "BClass"),
            "expected transitive dependency's class to be resolved, got {infos:?}"
        );
    }

    /// BT-3678: a class of dependency `b` using a trait of `b`'s own
    /// dependency `a` (discovered after `b`) carries the provided method.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn transitive_dependency_trait_is_flattened_into_user() {
        let tmp = TempDir::new().unwrap();
        let app_dir = tmp.path().join("app");
        let root = Utf8Path::from_path(app_dir.as_path()).unwrap();
        write(
            app_dir.join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nb = { path = \"../b\" }\n",
        );
        write(
            tmp.path().join("b/beamtalk.toml").as_path(),
            "[package]\nname = \"b\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\na = { path = \"../a\" }\n",
        );
        write(
            tmp.path().join("b/src/widget.bt").as_path(),
            "Object subclass: Widget\n  uses: a@Tagged\n  name -> String => \"w\"\n",
        );
        write(
            tmp.path().join("a/src/tagged.bt").as_path(),
            "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
        );

        let (_, infos, protocol_defs) = resolve_dependency_class_infos(root);
        let widget = infos.iter().find(|c| c.name == "Widget").unwrap();
        assert!(
            widget.methods.iter().any(|m| m.selector == "tag"),
            "Widget must carry a's provided `tag`: {:?}",
            widget
                .methods
                .iter()
                .map(|m| &m.selector)
                .collect::<Vec<_>>()
        );
        assert_eq!(
            protocol_defs.len(),
            1,
            "only a's Tagged is provision-bearing"
        );
    }

    /// BT-4707: dependency `a`'s `internal type Secret` is expanded in the
    /// protocol AST it exports, so dependency `b` — which has its *own*
    /// `internal type Secret = String` — flattens `a@Tagged`'s `tag` as
    /// `Integer`, not `b`'s `String`; and the exported AST itself (what a
    /// consumer's `uses: a@Tagged` flattens) names no internal alias.
    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn dependency_internal_aliases_are_expanded_in_exported_protocol_defs() {
        let tmp = TempDir::new().unwrap();
        let app_dir = tmp.path().join("app");
        let root = Utf8Path::from_path(app_dir.as_path()).unwrap();
        write(
            app_dir.join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nb = { path = \"../b\" }\n",
        );
        write(
            tmp.path().join("b/beamtalk.toml").as_path(),
            "[package]\nname = \"b\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\na = { path = \"../a\" }\n",
        );
        write(
            tmp.path().join("b/src/widget.bt").as_path(),
            "internal type Secret = String\n\
             Object subclass: Widget\n  uses: a@Tagged\n  name -> String => \"w\"\n",
        );
        write(
            tmp.path().join("a/src/tagged.bt").as_path(),
            "internal type Secret = Integer\n\
             Protocol define: Tagged\n  name -> String\n\n  tag -> Secret => 1\n",
        );

        let (_, infos, protocol_defs) = resolve_dependency_class_infos(root);
        let widget = infos.iter().find(|c| c.name == "Widget").unwrap();
        let tag = widget
            .methods
            .iter()
            .find(|m| m.selector == "tag")
            .and_then(|m| m.return_type.as_ref())
            .map(ToString::to_string);
        assert_eq!(tag.as_deref(), Some("Integer"), "not b's own `Secret`");

        let tagged = protocol_defs
            .iter()
            .find(|p| p.name.name == "Tagged")
            .expect("a's Tagged");
        assert_eq!(
            tagged.provided_methods[0]
                .return_type
                .as_ref()
                .map(beamtalk_core::ast::TypeAnnotation::type_name)
                .as_deref(),
            Some("Integer"),
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn transitive_path_dependency_class_is_resolved() {
        // app -> a (path dep of app) -> b (path dep of a, relative to a's
        // own directory, not app's).
        let tmp = TempDir::new().unwrap();
        let app_dir = tmp.path().join("app");
        let root = Utf8Path::from_path(app_dir.as_path()).unwrap();
        write(
            app_dir.join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\na = { path = \"../a\" }\n",
        );
        write(
            tmp.path().join("a/beamtalk.toml").as_path(),
            "[package]\nname = \"a\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nb = { path = \"../b\" }\n",
        );
        write(
            tmp.path().join("a/src/a_class.bt").as_path(),
            "Object subclass: AClass\n",
        );
        write(
            tmp.path().join("b/src/b_class.bt").as_path(),
            "Object subclass: BClass\n",
        );

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(
            infos.iter().any(|c| c.name == "BClass"),
            "expected transitive path dependency's class to be resolved, got {infos:?}"
        );
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn unfetched_transitive_dependency_is_skipped() {
        // `a` is checked out and declares a dependency on `b`, but `b`
        // itself has never been fetched — best-effort skip, not an error.
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\na = { git = \"https://example.com/a.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/a/beamtalk.toml").as_path(),
            "[package]\nname = \"a\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nb = { git = \"https://example.com/b.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/a/src/a_class.bt").as_path(),
            "Object subclass: AClass\n",
        );
        // No `_build/deps/b/` checkout.

        let (has_deps, infos, _) = resolve_dependency_class_infos(root);
        assert!(has_deps);
        assert!(infos.iter().any(|c| c.name == "AClass"));
        assert!(!infos.iter().any(|c| c.name == "BClass"));
    }

    #[test]
    #[serial_test::serial(dependency_class_cache)]
    fn diamond_transitive_dependency_is_resolved_once() {
        // app depends directly on both `p` and `q`; both `p` and `q` depend
        // on the same `shared` package. `shared`'s classes must appear
        // exactly once despite being reachable via two paths.
        let tmp = TempDir::new().unwrap();
        let root = Utf8Path::from_path(tmp.path()).unwrap();
        write(
            tmp.path().join("beamtalk.toml").as_path(),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\n\
             p = { git = \"https://example.com/p.git\", tag = \"v1.0.0\" }\n\
             q = { git = \"https://example.com/q.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/p/beamtalk.toml").as_path(),
            "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nshared = { git = \"https://example.com/shared.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path().join("_build/deps/q/beamtalk.toml").as_path(),
            "[package]\nname = \"q\"\nversion = \"0.1.0\"\n\n\
             [dependencies]\nshared = { git = \"https://example.com/shared.git\", tag = \"v1.0.0\" }\n",
        );
        write(
            tmp.path()
                .join("_build/deps/shared/src/shared_class.bt")
                .as_path(),
            "Object subclass: SharedClass\n",
        );

        let (_, infos, _) = resolve_dependency_class_infos(root);
        let shared_count = infos.iter().filter(|c| c.name == "SharedClass").count();
        assert_eq!(
            shared_count, 1,
            "diamond-reachable dependency's class should appear exactly once, got {infos:?}"
        );
    }
}
