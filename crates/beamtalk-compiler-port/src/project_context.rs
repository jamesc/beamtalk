// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Per-project analysis context for file-based `compile` requests (BT-4322).
//!
//! **DDD Context:** Compilation
//!
//! The workspace `load_project`/`load_file` path compiles one file per
//! `compile` request, while `beamtalk build` typechecks every file with the
//! whole package in scope. A `compile` that sees none of that package scope
//! reports diagnostics the build never does: an FFI call with no registry
//! behind it infers `Dynamic (untyped FFI)`, and a `type` alias declared in
//! another file reads as an unknown name (so a `field: x :: Scheme = #http`
//! default mismatches). Under the project's own `[diagnostics] type =
//! "error"` those warnings fail the load of a package the build accepts.
//!
//! This module derives the compiled file's project from its `source_path`
//! (walk up to the enclosing `beamtalk.toml`, exactly the manifest that
//! scopes a `beamtalk build`) and assembles the three pieces of package
//! scope the build threads into every file's analysis, reusing the same
//! core loaders the build itself uses:
//!
//! - the project's own `[diagnostics]` table
//!   ([`load_diagnostics_table_for_root`]),
//! - the project's native Erlang FFI registry, replayed from its
//!   `_build/type_cache/` ([`load_native_type_registry_from`]) with the
//!   project-local `stubs/` tier applied on top
//!   ([`load_project_stub_registry`], the loader `beamtalk build` uses;
//!   BT-4378),
//! - the project's cross-file `type` aliases plus its resolved dependencies'
//!   aliases, stamped by
//!   [`extract_package_alias_infos`](AliasRegistry::extract_package_alias_infos)
//!   — the same extraction, project-first ordering and package stamping as
//!   the build's Pass 1 (`collect_project_protocol_and_alias_infos`, and
//!   `extract_dep_protocol_alias_metadata` for dependencies). The dependency
//!   set is the build's resolved graph (`_build/deps/.dep-graph.json`)
//!   pruned to what `beamtalk.toml` still declares
//!   ([`resolved_dependency_names`]), not a listing of `_build/deps/`,
//!   which keeps the checkouts of removed dependencies (BT-4378). The
//!   listing is used only when the snapshot is missing or unusable
//!   (BT-4394).
//!
//! The alias scan and the registry are memoized per project root (exact
//! path→(mtime, length) fingerprints, so any source, stub, manifest or cache
//! change re-resolves — including a same-mtime edit that changes the size,
//! BT-4365). A `compile` request carrying a `project_batch` token — one
//! per workspace `load_project` — verifies those fingerprints only on the
//! batch's first request for that root; the rest of the batch reuses the
//! verified scope, so a load stats the project once rather than once per
//! file. A file with no enclosing manifest keeps the legacy behaviour
//! (port-process cwd table, no registry, session aliases only).
//!
//! Deliberately out of scope: the build's distribution and package-bundled
//! stub tiers (`resolve_package_type_registry`), which need each
//! dependency's resolved manifest, and the build's live spec extraction (the
//! tiered cache's cold path). A project that was never built — no
//! `_build/type_cache/` — gets only its `stubs/` tier, like the port's
//! completion path and the LSP's cache replay get none. Path
//! dependencies are in scope (BT-4326): their sources live at the declared
//! path, outside `_build/deps/`, found by walking manifests like the build's
//! discovery, and dependencies merge in the build's compilation order.
//!
//! The editor `diagnostics/3` entry point resolves the same scope as
//! `compile` when its request carries the buffer's `source_path`
//! ([`RequestScope`], BT-4325); without one — a scratch buffer or an
//! expression typed at the REPL — it keeps the legacy scope, as does
//! `compile_expression` (REPL input belongs to no file's project). A request that
//! names the workspace's project (`project_root`) also knows, for text that
//! belongs to no file, that project's `type` aliases (BT-7053), and its Erlang
//! modules ([`RequestScope::in_workspace`], BT-6925); those are read from disk for
//! each request that does not belong to a file of the project itself. On the
//! keystroke path the memo above means a keystroke re-stats the project but
//! never re-parses it unless a fingerprint changed.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};
use std::time::SystemTime;

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::dep_graph::{
    DepGraphSnapshotError, declared_dependency_names_from_manifest_toml, read_dep_graph_snapshot,
    resolved_dependency_names,
};
use beamtalk_core::compilation::dep_order::topological_order;
use beamtalk_core::compilation::diagnostics_policy::DiagnosticsTable;
use beamtalk_core::compilation::ffi_stubs::{PROJECT_STUBS_DIR, load_project_stub_registry};
use beamtalk_core::compilation::load_diagnostics_table_for_root;
use beamtalk_core::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
use beamtalk_core::semantic_analysis::{KnowledgeScope, ProjectAnalysisContext};
use beamtalk_etf::{map_get, term_to_string};
use beamtalk_project::dependencies::parse_manifest_dependencies;
use beamtalk_project::dependency_graph::discover_dependency_graph;
use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use eetf::Map;

use crate::registry::load_native_type_registry_from;

/// The project scope a single `compile` request resolves to.
#[derive(Clone)]
pub(crate) struct FileProjectContext {
    /// The project's own `[diagnostics]` table.
    pub diagnostics_table: DiagnosticsTable,
    /// Registry + known modules + package name for
    /// `compute_diagnostics_and_analysis`.
    pub analysis_project: ProjectAnalysisContext,
    /// Cross-file aliases: the project's own first, then each resolved
    /// dependency's, mirroring the build's merge order.
    pub aliases: Vec<ProjectAlias>,
    /// Every class and protocol that the project and its dependencies declare.
    /// A load compiles the project file by file, so the request's classes do
    /// not include the ones that come later.
    pub declared_names: Arc<HashSet<EcoString>>,
}

/// One project or dependency `type` alias, with the file declaring it — so
/// a request whose own source *is* that file (an editor buffer, possibly
/// unsaved) can drop the on-disk copy's aliases in favour of its own
/// (BT-4325).
#[derive(Clone)]
pub(crate) struct ProjectAlias {
    /// The declaring file, as the project source walk produced it.
    pub file: PathBuf,
    /// The alias itself, stamped with its package.
    pub info: AliasInfo,
}

/// Merge session-carried aliases with a project's: a name the session
/// already defines keeps the session's declaration. The REPL's "current
/// turn wins" rule applies — a same-named project alias would otherwise be
/// reported as a hard alias/alias collision the moment the project
/// reloads, breaking the redefine-in-session flow that works today.
/// Everything else appends project-first, mirroring the build's order.
fn merge_aliases<'a>(
    session_aliases: Vec<AliasInfo>,
    project_aliases: impl Iterator<Item = &'a AliasInfo>,
) -> Vec<AliasInfo> {
    let session_names: HashSet<String> = session_aliases
        .iter()
        .map(|info| info.name.to_string())
        .collect();
    let mut merged = session_aliases;
    merged.extend(
        project_aliases
            .filter(|info| !session_names.contains(info.name.as_str()))
            .cloned(),
    );
    merged
}

/// The installed OTP + runtime modules for requests with no project (REPL
/// expressions, loose files), so `unresolved_ffi` keeps checking them (BT-4724).
/// Memoized once the OTP probe succeeds (the set cannot change within a
/// process); a failed probe is retried on the next request.
fn installed_erlang_modules() -> beamtalk_core::ffi_type_specs::KnownErlangModules {
    static INSTALLED: std::sync::OnceLock<beamtalk_core::ffi_type_specs::KnownErlangModules> =
        std::sync::OnceLock::new();
    if let Some(known) = INSTALLED.get() {
        return known.clone();
    }
    let known = beamtalk_core::ffi_type_specs::collect_installed_erlang_modules();
    if known.check_enabled() {
        let _ = INSTALLED.set(known.clone());
    }
    known
}

/// The analysis scope one request runs under: its file's project when
/// `source_path` sits under a manifest, otherwise the legacy port-process
/// scope (cwd `[diagnostics]` table, no registry, session aliases only).
///
/// The one place `compile`, `compile_method` and `diagnostics/3` pick their
/// scope, so the editor's diagnostics and a `load_project` compile of the
/// same file can never drift apart again (BT-4325).
pub(crate) struct RequestScope {
    project: Option<FileProjectContext>,
    legacy_project: ProjectAnalysisContext,
    /// The request's own file, canonicalized — `None` without a path or
    /// when the file does not exist on disk (an unsaved new buffer).
    own_file: Option<PathBuf>,
    /// The project the workspace runs (the request's `project_root`).
    workspace_root: Option<Utf8PathBuf>,
    /// Whether the text belongs to no file: typed at the prompt, or in the run
    /// box. Not so for a file that merely has no project.
    names_no_file: bool,
}

impl RequestScope {
    /// Resolve the scope for a request carrying `source_path` (and, for a
    /// `load_project` compile, its `project_batch` token). `None` — no path,
    /// a manifest-less file, or a stdlib compile the caller already
    /// excluded — is the legacy scope.
    pub(crate) fn for_source(source_path: Option<&str>, batch: Option<&str>) -> Self {
        Self {
            project: source_path.and_then(|path| project_context_for_source(path, batch)),
            legacy_project: ProjectAnalysisContext {
                known_erlang_modules: installed_erlang_modules(),
                ..ProjectAnalysisContext::default()
            },
            own_file: source_path.and_then(|path| beamtalk_core::paths::canonicalize(path).ok()),
            workspace_root: None,
            names_no_file: false,
        }
    }

    /// This scope with the Erlang modules of the project the workspace runs, the
    /// request's `project_root` (BT-6925): its own `native/`, its dependencies' and
    /// its rebar3 packages. The workspace has them all on its code path, so an
    /// `Erlang` send to one is no unknown module, wherever it is compiled: at the
    /// prompt, which belongs to no file, or in a file of a dependency, whose own
    /// project knows its dependencies only once it was built by itself.
    pub(crate) fn in_workspace(mut self, request: &Map) -> Self {
        self.names_no_file = map_get(request, "source_path").is_none();
        if let Some(root) = map_get(request, "project_root").and_then(term_to_string) {
            let root = self.workspace_root.insert(Utf8PathBuf::from(root)).clone();
            // A file of that project has them from its own scope, which is memoized.
            let is_own = beamtalk_core::paths::canonicalize(&root)
                .is_ok_and(|root| self.own_root().is_some_and(|own| own == root));
            if !is_own {
                // A file from outside the project (a dependency's) that is
                // loaded can change what [`Self::aliases`] answers at the prompt.
                if self.own_file.is_some() {
                    let batch = map_get(request, "project_batch").and_then(term_to_string);
                    project_context_for_source(root.as_str(), batch.as_deref());
                }
                let analysis = match &mut self.project {
                    Some(project) => &mut project.analysis_project,
                    None => &mut self.legacy_project,
                };
                analysis.known_erlang_modules.extend_modules(
                    beamtalk_core::ffi_type_specs::collect_project_known_erlang_modules(&root),
                );
            }
        }
        self
    }

    /// The `[diagnostics]` table: the project's own, else the port cwd's.
    pub(crate) fn diagnostics_table(&self) -> &DiagnosticsTable {
        match &self.project {
            Some(project) => &project.diagnostics_table,
            None => crate::registry::diagnostics_overrides(),
        }
    }

    /// Registry + known modules + package name for
    /// `compute_diagnostics_and_analysis`.
    pub(crate) fn analysis_project(&self) -> &ProjectAnalysisContext {
        match &self.project {
            Some(project) => &project.analysis_project,
            None => &self.legacy_project,
        }
    }

    /// The names that the file's project declares, for
    /// [`PackageContext::with_declared_names`](beamtalk_core::semantic_analysis::PackageContext::with_declared_names).
    pub(crate) fn declared_names(&self) -> Arc<HashSet<EcoString>> {
        self.project
            .as_ref()
            .map(|project| Arc::clone(&project.declared_names))
            .unwrap_or_default()
    }

    /// The package that the request's file is in. A request that belongs to no file,
    /// such as one from the prompt, is in the package that the workspace runs. `None`
    /// without any project.
    pub(crate) fn own_package(&self) -> Option<String> {
        match &self.project {
            Some(project) => project.analysis_project.package_name.clone(),
            None => beamtalk_project::package::read_package_name(
                self.workspace_root.as_deref()?.as_std_path(),
            ),
        }
    }

    /// The package that declares the file at `path`.
    pub(crate) fn package_of_file(path: &str) -> Option<String> {
        beamtalk_project::package::read_package_name(&find_project_root(path)?)
    }

    /// The project directory of the request's own file.
    fn own_root(&self) -> Option<PathBuf> {
        find_project_root(self.own_file.as_deref()?.to_str()?)
    }

    /// The dependencies of the project the workspace runs, or else of the request's
    /// file, in the order `beamtalk build` compiles them.
    pub(crate) fn dependency_order(&self) -> Vec<String> {
        let own_root = || Utf8PathBuf::from_path_buf(self.own_root()?).ok();
        let Some(root) = self.workspace_root.clone().or_else(own_root) else {
            return Vec::new();
        };
        let manifest =
            std::fs::read_to_string(root.join("beamtalk.toml").as_std_path()).unwrap_or_default();
        dependency_roots(&root, &manifest)
            .found
            .into_iter()
            .map(|(_, name)| name)
            .collect()
    }

    /// The request's session aliases merged with every project alias
    /// ([`merge_aliases`]: session wins, then project-first). For a request
    /// whose source is only *part* of its file (a `compile_method` patch
    /// carries the class, not the file's `type` declarations), so the
    /// file's own on-disk aliases must stay in scope.
    pub(crate) fn aliases(&self, session_aliases: Vec<AliasInfo>) -> Vec<AliasInfo> {
        match &self.project {
            Some(project) => merge_aliases(
                session_aliases,
                project.aliases.iter().map(|alias| &alias.info),
            ),
            None => self.with_workspace_aliases(session_aliases),
        }
    }

    /// This scope for text typed at the prompt, which belongs to no file even
    /// if the request names one.
    pub(crate) fn of_typed_text(mut self) -> Self {
        self.names_no_file = true;
        self
    }

    /// Whether [`Self::aliases`] adds those of the project the workspace runs:
    /// for text that belongs to no file.
    pub(crate) fn uses_workspace_aliases(&self) -> bool {
        self.names_no_file && self.workspace_root.is_some()
    }

    /// `session_aliases` with, for text that belongs to no file, the aliases of
    /// the project the workspace runs: its own, and what its dependencies
    /// export.
    fn with_workspace_aliases(&self, session_aliases: Vec<AliasInfo>) -> Vec<AliasInfo> {
        if !self.uses_workspace_aliases() {
            return session_aliases;
        }
        let Some((own, project)) = self.workspace_root.as_deref().and_then(loaded_aliases) else {
            return session_aliases;
        };
        let visible = project
            .iter()
            .map(|alias| &alias.info)
            .filter(|info| !info.is_internal || info.package.as_deref().unwrap_or_default() == own);
        merge_aliases(session_aliases, visible)
    }

    /// [`Self::aliases`] for a request whose source is its *whole* file
    /// (`compile`, an editor buffer for `diagnostics`): the on-disk copy's
    /// own aliases are dropped, since the request's source declares the
    /// file's aliases itself. Otherwise an alias deleted or renamed in an
    /// unsaved buffer would stay in scope from the saved copy, and the
    /// editor would accept code `load_project` rejects once saved
    /// (BT-4325). For a `load_project` compile the source *is* the saved
    /// file, so this is the same scope the build gives it.
    pub(crate) fn whole_file_aliases(&self, session_aliases: Vec<AliasInfo>) -> Vec<AliasInfo> {
        match &self.project {
            Some(project) => merge_aliases(
                session_aliases,
                project
                    .aliases
                    .iter()
                    .filter(|alias| self.own_file.as_deref() != Some(alias.file.as_path()))
                    .map(|alias| &alias.info),
            ),
            None => self.with_workspace_aliases(session_aliases),
        }
    }
}

/// Memoized per-root scope. Fingerprints are exact path→(mtime, length)
/// maps, so any added/removed/modified file re-resolves on the next verified
/// compile.
struct CachedProject {
    alias_files: Vec<Fingerprint>,
    registry_files: Vec<Fingerprint>,
    /// Whether every file in `alias_files` was read and parsed.
    declarations_read: bool,
    /// The scope last resolved for this root.
    context: FileProjectContext,
    /// The `project_batch` whose request last verified the fingerprints
    /// above: later requests of that batch reuse `context` without stats.
    verified_batch: Option<String>,
}

/// Upper bound on memoized project scopes: a long-lived port compiling many
/// distinct checkouts (e.g. one tempdir per test) must not pin a native
/// registry per root forever. Overflow evicts everything; the only cost is
/// a rescan.
const MAX_CACHED_PROJECTS: usize = 64;

/// One file's memo key: its path plus `(mtime, length)`, or `None` when the
/// file is missing or unstatable.
///
/// The length is free (the same `metadata()` call returns it) and catches an
/// edit that keeps the mtime — two writes within one coarse filesystem tick
/// (NTFS stamps from a ~15.6 ms clock), or `cp -p`/`rsync -t` — as long as
/// the size changes (BT-4365). A same-size, same-mtime edit is the accepted
/// residual: hashing contents would read every source on every verified
/// compile, which is the cost this memo exists to avoid.
pub(crate) type Fingerprint = (PathBuf, Option<(SystemTime, u64)>);

/// The `(mtime, length)` stamp of a stat result, or `None` when the
/// platform cannot report an mtime.
fn metadata_stamp(metadata: &std::fs::Metadata) -> Option<(SystemTime, u64)> {
    Some((metadata.modified().ok()?, metadata.len()))
}

/// Fingerprint of a single file (a missing file fingerprints as absent, so
/// creating or deleting it re-resolves).
fn file_fingerprint(path: &Path) -> Fingerprint {
    let stamp = std::fs::metadata(path)
        .ok()
        .and_then(|m| metadata_stamp(&m));
    (path.to_path_buf(), stamp)
}

static PROJECT_CACHE: std::sync::LazyLock<Mutex<HashMap<PathBuf, CachedProject>>> =
    std::sync::LazyLock::new(|| Mutex::new(HashMap::new()));

fn cache_lock() -> std::sync::MutexGuard<'static, HashMap<PathBuf, CachedProject>> {
    PROJECT_CACHE
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// Derive the file's project root: the nearest ancestor directory of
/// `source_path` holding a `beamtalk.toml`. Returns `None` for a manifest-less
/// file (stdlib-style single-file compiles), preserving legacy behaviour.
fn find_project_root(source_path: &str) -> Option<PathBuf> {
    let path = Path::new(source_path);
    let absolute = if path.is_absolute() {
        path.to_path_buf()
    } else {
        std::env::current_dir().ok()?.join(path)
    };
    // The one shared walk (canonicalises, guards the empty path); the file
    // itself is the start, so a manifest beside it is found first.
    beamtalk_project::package::find_package_root(&absolute)
}

/// BT-5800: the package class-name errors (ADR 0070 §3) for the project file at
/// `source_path`, the same ones `beamtalk build` reports — stdlib reservation,
/// a class named like a dependency's, two dependencies defining one name. Empty
/// for a file with no enclosing manifest, which has no package graph.
///
/// `batch` is the `load_project` token: the project's graph is scanned once
/// per batch, not once per file.
pub(crate) fn package_class_errors(
    source_path: &str,
    batch: Option<&str>,
    module: &beamtalk_core::ast::Module,
) -> Vec<beamtalk_core::source_analysis::Diagnostic> {
    let Some(root) = find_project_root(source_path) else {
        return Vec::new();
    };
    let (Ok(root), Ok(file)) = (
        Utf8PathBuf::from_path_buf(root),
        Utf8PathBuf::from_path_buf(PathBuf::from(source_path)),
    ) else {
        return Vec::new();
    };
    beamtalk_project::package_class_names::diagnostics_for_file(&root, &file, module, batch)
}

/// The project's source files for alias extraction: the one shared
/// [`collect_project_source_files`](beamtalk_core::file_walker::collect_project_source_files)
/// rule the build itself uses, so a layout change there applies here too.
/// A walk failure degrades to no project aliases (`None`, with a warning)
/// rather than failing the compile — the sibling file is unreadable, not the
/// file being compiled.
fn project_source_files(root: &Utf8Path) -> Option<Vec<Utf8PathBuf>> {
    match beamtalk_core::file_walker::collect_project_source_files(root) {
        Ok(files) => Some(files),
        Err(error) => {
            tracing::warn!(
                root = %root,
                %error,
                "project alias scan: failed to walk source dir, continuing with no project aliases"
            );
            None
        }
    }
}

/// The `.bt` files of the project's `test/` directory that are not among its
/// `sources` (the root itself is the source dir of a project with no `src/`).
/// `None` when the directory cannot be walked.
fn project_test_files(root: &Utf8Path, sources: &[Utf8PathBuf]) -> Option<Vec<Utf8PathBuf>> {
    let test_dir = root.join("test");
    if !test_dir.is_dir() {
        return Some(Vec::new());
    }
    let mut files = beamtalk_core::file_walker::FileWalker::source_files()
        .walk(&test_dir)
        .ok()?;
    files.retain(|file| !sources.contains(file));
    Some(files)
}

/// The source files that say what a project declares: its own and those of its
/// resolved dependencies.
struct ProjectFiles {
    /// Each dependency's root and package name, in the build's order.
    dependencies: Vec<(Utf8PathBuf, String)>,
    /// The files of each package with its name, in the build's merge order: the
    /// project first.
    packages: Vec<(Vec<Utf8PathBuf>, String)>,
    /// The project's `test/` files, known by name only: a load with tests
    /// compiles them too, but the build of the sources does not see them.
    tests: Vec<Utf8PathBuf>,
    /// Whether that is all of them: no dependency is missing, and every
    /// directory could be walked.
    complete: bool,
}

impl ProjectFiles {
    fn list(root: &Utf8Path, manifest_toml: &str, package_name: &str) -> Self {
        let DependencyRoots {
            found: dependencies,
            mut complete,
        } = dependency_roots(root, manifest_toml);
        let mut walked = |files: Option<Vec<Utf8PathBuf>>| {
            complete &= files.is_some();
            files.unwrap_or_default()
        };
        let own = walked(project_source_files(root));
        let tests = walked(project_test_files(root, &own));
        let mut packages = vec![(own, package_name.to_string())];
        for (dep_root, dep_name) in &dependencies {
            packages.push((walked(project_source_files(dep_root)), dep_name.clone()));
        }
        Self {
            dependencies,
            packages,
            tests,
            complete,
        }
    }

    fn all(&self) -> Vec<Utf8PathBuf> {
        let sources = self.packages.iter().flat_map(|(files, _)| files);
        sources.chain(&self.tests).cloned().collect()
    }

    fn declarations(&self) -> Declarations {
        let mut declarations = Declarations::new();
        for (files, package) in &self.packages {
            declarations.add_files(files, Some(package));
        }
        declarations.add_files(&self.tests, None);
        declarations
    }
}

/// What the files of a project and its dependencies declare.
struct Declarations {
    aliases: Vec<ProjectAlias>,
    /// The names of their classes, protocols and `type` aliases, those of the
    /// tests' aliases too, which `aliases` leaves out.
    names: HashSet<EcoString>,
    /// Whether every file was read and parsed, so that `names` has them all.
    complete: bool,
}

impl Declarations {
    fn new() -> Self {
        Self {
            aliases: Vec::new(),
            names: HashSet::new(),
            complete: true,
        }
    }

    /// Parse every file and add the names it declares. `alias_package`
    /// also adds its `type` aliases, stamped with that package by the build's own
    /// [`extract_package_alias_infos`](AliasRegistry::extract_package_alias_infos).
    /// Unreadable files are skipped, like the build's scan.
    fn add_files(&mut self, files: &[Utf8PathBuf], alias_package: Option<&str>) {
        for file in files {
            let Ok(source) = std::fs::read_to_string(file.as_std_path()) else {
                self.complete = false;
                continue;
            };
            let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
            let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
            // The parser may have dropped a declaration it could not read.
            self.complete &= !diagnostics
                .iter()
                .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error);
            self.names
                .extend(module.classes.iter().map(|class| class.name.name.clone()));
            self.names
                .extend(module.protocols.iter().map(|p| p.name.name.clone()));
            self.names
                .extend(module.type_aliases.iter().map(|a| a.name.name.clone()));
            let Some(package) = alias_package else {
                continue;
            };
            self.aliases.extend(
                AliasRegistry::extract_package_alias_infos(
                    &module,
                    Some(package),
                    Some(file.as_str()),
                )
                .into_iter()
                .map(|info| ProjectAlias {
                    file: file.as_std_path().to_path_buf(),
                    info,
                }),
            );
        }
    }
}

/// Exact path→(mtime, length) fingerprint of a file set (sorted, so
/// comparison is a single `==`). Any add/remove/modify changes it.
/// Unstatable files are carried as `None` rather than dropped, so a file
/// flipping between readable and unreadable still re-resolves.
pub(crate) fn fingerprint(files: &[Utf8PathBuf]) -> Vec<Fingerprint> {
    let mut entries: Vec<Fingerprint> = files
        .iter()
        .map(|f| file_fingerprint(f.as_std_path()))
        .collect();
    entries.sort();
    entries
}

/// Fingerprint of a directory's immediate entries: paths plus
/// `(mtime, length)`, with an unstatable entry carried as `None` (see
/// [`fingerprint`]).
fn dir_file_fingerprint(dir: &Path) -> Vec<Fingerprint> {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return Vec::new();
    };
    let mut files: Vec<Fingerprint> = entries
        .flatten()
        .map(|e| {
            let stamp = e.metadata().ok().and_then(|m| metadata_stamp(&m));
            (e.path(), stamp)
        })
        .collect();
    files.sort();
    files
}

/// Fingerprint of the project-local stub tier: every stub file the shared
/// loader reads (it walks `stubs/` recursively), so adding, editing or
/// deleting a stub re-resolves the registry. Like [`fingerprint`], a stub
/// that cannot be stat'ed is carried as `None`, not dropped.
fn stub_file_fingerprint(root: &Utf8Path) -> Vec<Fingerprint> {
    let stubs_dir = root.join(PROJECT_STUBS_DIR);
    if !stubs_dir.is_dir() {
        return Vec::new();
    }
    let files = beamtalk_core::file_walker::FileWalker::source_files()
        .walk(&stubs_dir)
        .unwrap_or_default();
    fingerprint(&files)
}

/// Fingerprint for the memoized registry: the type-cache entries, the
/// project-local stub files, and the native inputs the extraction reads —
/// dependency `.beam` files and the project's own `native/*.erl` sources.
/// The replay itself re-validates each entry against its beam mtime, but the
/// memo would bypass that check, so the fingerprint must cover the inputs
/// too: otherwise a dependency rebuild without a fresh `beamtalk build`
/// would keep serving the old specs until the port restarts. (An OTP upgrade
/// mid-session is the accepted residual — it warrants a restart anyway.)
fn registry_fingerprint(root: &Utf8Path, cache_dir: &Path) -> Vec<Fingerprint> {
    let mut entries = dir_file_fingerprint(cache_dir);
    for ebin in beamtalk_core::ffi_type_specs::collect_project_dependency_ebin_dirs(root) {
        entries.extend(dir_file_fingerprint(ebin.as_std_path()));
    }
    entries.extend(dir_file_fingerprint(root.join("native").as_std_path()));
    entries.extend(stub_file_fingerprint(root));
    entries.sort();
    entries
}

/// The project's resolved dependencies with a source root on disk — unpacked
/// under `_build/deps/` (hex/git) or at the declared path (path dependencies,
/// BT-4326) — each with its package name, in the build's compilation order.
///
/// The set is the build's resolved graph (`_build/deps/.dep-graph.json`)
/// pruned to what `manifest_toml`'s `[dependencies]` still declares
/// ([`resolved_dependency_names`]) — not a listing of `_build/deps/`, which
/// keeps the checkout of a dependency since removed from `beamtalk.toml`.
///
/// A missing or unusable snapshot (never written, written by an older
/// toolchain or schema, a best-effort write that failed, or corrupt) falls
/// back to the manifest's directly declared dependencies plus every
/// `_build/deps/` checkout that has a manifest
/// ([`unresolved_graph_dependency_names`]), so the REPL does not reject code
/// `beamtalk build` accepts — transitive dependencies included — until the
/// next build rewrites the snapshot. The listing is only a fallback: with a
/// usable snapshot, a checkout outside the resolved graph never contributes.
///
/// Where each dependency lives is the shared offline walk's call
/// ([`discover_dependency_graph`]: path dependencies at the declared path,
/// relative to the declaring manifest, git/registry ones under
/// `_build/deps/<name>/`); this function only prunes it by the snapshot and
/// orders the result.
///
/// [`DependencyRoots::complete`] is `false` when a dependency is missing from
/// the result, whether it is not on disk or not in the snapshot yet.
fn dependency_roots(root: &Utf8Path, manifest_toml: &str) -> DependencyRoots {
    let layout = BuildLayout::new(root);
    let declared = declared_dependency_names_from_manifest_toml(manifest_toml);
    let resolved_names = match read_dep_graph_snapshot(layout.dep_graph_path().as_std_path()) {
        Ok(snapshot) => Some(resolved_dependency_names(&snapshot, &declared)),
        Err(reason) => {
            if reason != DepGraphSnapshotError::Missing {
                tracing::debug!(
                    root = %root,
                    %reason,
                    "dependency-graph snapshot unusable; falling back to _build/deps/ checkouts"
                );
            }
            None
        }
    };

    // A manifest whose `[dependencies]` the shared parser rejects has no
    // walkable graph; its declared names are still looked up under
    // `_build/deps/` below.
    let direct =
        parse_manifest_dependencies(manifest_toml, &layout.project_root().join("beamtalk.toml"));
    let manifest_read = direct.is_ok();
    let graph = discover_dependency_graph(root, direct.unwrap_or_default());
    let reached: Vec<String> = graph.found.iter().map(|dep| dep.name.clone()).collect();
    let mut located: BTreeMap<String, LocatedDependency> = graph
        .found
        .into_iter()
        // Without a usable snapshot every dependency a manifest reaches
        // counts: a transitive path dependency has no checkout to list.
        .filter(|dep| {
            resolved_names
                .as_ref()
                .is_none_or(|names| names.contains(&dep.name))
        })
        // A dependency with no manifest cannot be built, so it contributes
        // nothing.
        .filter(|dep| dep.root.join("beamtalk.toml").is_file())
        .map(|dep| {
            (
                dep.name,
                LocatedDependency {
                    root: dep.root,
                    declared: dep.dependencies,
                },
            )
        })
        .collect();

    // Names the walk did not reach (the unusable-snapshot fallback listing, or
    // a snapshot entry whose declaring manifest changed) are looked for under
    // `_build/deps/`.
    let names = resolved_names
        .unwrap_or_else(|| unresolved_graph_dependency_names(&layout.deps_dir(), declared));
    for name in names {
        if !located.contains_key(&name)
            && let Some(dep) = read_checkout(layout.dep_checkout_dir(&name))
        {
            located.insert(name, dep);
        }
    }

    let complete =
        manifest_read && graph.all_found && reached.iter().all(|name| located.contains_key(name));
    let edges: BTreeMap<String, Vec<String>> = located
        .iter()
        .map(|(name, dep)| (name.clone(), dep.declared.clone()))
        .collect();
    // A cycle is a build error, so a project with one never has a snapshot
    // worth ordering; fall back to name order rather than failing a compile.
    let order = topological_order(&edges, "")
        .unwrap_or_else(|_| located.keys().cloned().collect::<Vec<_>>());
    DependencyRoots {
        found: order
            .into_iter()
            .filter_map(|name| located.remove(&name).map(|dep| (dep.root, name)))
            .collect(),
        complete,
    }
}

/// What [`dependency_roots`] found.
struct DependencyRoots {
    /// Each dependency's root and package name, in compilation order.
    found: Vec<(Utf8PathBuf, String)>,
    /// Whether that is every dependency the manifests reach.
    complete: bool,
}

/// A resolved dependency's on-disk root and the names its own manifest
/// declares.
struct LocatedDependency {
    root: Utf8PathBuf,
    declared: Vec<String>,
}

/// Read `dep_root`'s manifest, or `None` when it has none (a dependency with
/// no manifest cannot be built, so it contributes nothing).
fn read_checkout(dep_root: Utf8PathBuf) -> Option<LocatedDependency> {
    let manifest = std::fs::read_to_string(dep_root.join("beamtalk.toml").as_std_path()).ok()?;
    Some(LocatedDependency {
        declared: declared_dependency_names_from_manifest_toml(&manifest),
        root: dep_root,
    })
}

/// The dependency set when there is no usable resolved graph: the directly
/// declared names plus every `_build/deps/` checkout directory holding a
/// `beamtalk.toml`. A checkout left over from a removed dependency is
/// included too; without the snapshot nothing tells it apart from a
/// transitive dependency, and over-including only risks accepting an alias
/// the build would reject, while under-including rejects code the build
/// accepts.
fn unresolved_graph_dependency_names(
    deps_dir: &Utf8Path,
    declared: Vec<String>,
) -> BTreeSet<String> {
    let mut names: BTreeSet<String> = declared.into_iter().collect();
    if let Ok(entries) = deps_dir.read_dir_utf8() {
        names.extend(
            entries
                .flatten()
                .filter(|entry| entry.path().join("beamtalk.toml").is_file())
                .map(|entry| entry.file_name().to_string()),
        );
    }
    names
}

/// The project's FFI registry: its `_build/type_cache/` replay with the
/// project-local `stubs/` tier applied on top (project stubs win per
/// function/arity, as in the build's resolution chain). `None` when neither
/// contributes anything.
fn load_project_registry(utf8_root: &Utf8Path) -> Option<Arc<NativeTypeRegistry>> {
    let mut registry = load_native_type_registry_from(utf8_root.as_std_path());
    if let Some(stubs) = load_project_stub_registry(utf8_root, None) {
        registry.apply_overrides(stubs.registry);
    }
    (registry.module_count() > 0).then(|| Arc::new(registry))
}

/// Assemble the [`FileProjectContext`] for the project enclosing
/// `source_path`, or `None` when no manifest encloses it.
///
/// `batch` is the request's `project_batch` token, when it carries one. The
/// first request of a batch for a given root verifies the fingerprints (and
/// re-reads the manifest); every later request of the same batch reuses
/// that verified scope without re-statting the project. A `load_project`
/// does not edit the project mid-batch, and the next batch — or any request
/// without a token — verifies afresh.
fn project_context_for_source(
    source_path: &str,
    batch: Option<&str>,
) -> Option<FileProjectContext> {
    let root = find_project_root(source_path)?;
    if let Some(batch) = batch {
        let cache = cache_lock();
        if let Some(entry) = cache.get(&root)
            && entry.verified_batch.as_deref() == Some(batch)
        {
            return Some(entry.context.clone());
        }
    }
    resolve_project_context(root, batch)
}

/// The aliases of the project at `root` as its files were last loaded: the
/// memoized scan, without looking at the files again, because this runs for every
/// line typed at the prompt. Loading a file checks them ([`resolve_project_context`]).
fn loaded_aliases(root: &Utf8Path) -> Option<(String, Vec<ProjectAlias>)> {
    let root = find_project_root(root.as_str())?;
    let cached = cache_lock().get(&root).map(|entry| entry.context.clone());
    let context = match cached {
        Some(context) => context,
        None => resolve_project_context(root, None)?,
    };
    let package = context.analysis_project.package_name.clone();
    Some((package.unwrap_or_default(), context.aliases))
}

/// Resolve `root`'s scope against its current fingerprints — reusing the
/// memoized scan when they are unchanged — and record it as verified for
/// `batch`.
fn resolve_project_context(root: PathBuf, batch: Option<&str>) -> Option<FileProjectContext> {
    let utf8_root = Utf8PathBuf::from_path_buf(root.clone()).ok()?;
    let manifest_path = root.join("beamtalk.toml");

    let manifest = std::fs::read_to_string(&manifest_path).unwrap_or_default();
    let package_name = beamtalk_project::package::read_package_name(&root).unwrap_or_default();
    let diagnostics_table = load_diagnostics_table_for_root(root.as_path());

    let files = ProjectFiles::list(&utf8_root, &manifest, &package_name);
    // The manifests and the dependency-graph snapshot decide the package
    // stamps and the dependency set, so a change to either — a `[package]
    // name` rename, a removed dependency, a re-resolve — re-resolves too.
    let mut alias_fingerprint = fingerprint(&files.all());
    alias_fingerprint.push(file_fingerprint(&manifest_path));
    alias_fingerprint.push(file_fingerprint(
        BuildLayout::new(&utf8_root).dep_graph_path().as_std_path(),
    ));
    for (dep_root, _) in &files.dependencies {
        alias_fingerprint.push(file_fingerprint(
            dep_root.join("beamtalk.toml").as_std_path(),
        ));
    }
    alias_fingerprint.sort();

    let registry_files = registry_fingerprint(
        &utf8_root,
        BuildLayout::new(&utf8_root).type_cache_dir().as_std_path(),
    );

    let mut cache = cache_lock();
    // The known Erlang modules ride the registry's memo: their inputs
    // (dependency `.beam` files, `native/*.erl`) are exactly the registry
    // fingerprint's.
    let (aliases, declared_names, declarations_read, registry, known_erlang_modules) = match cache
        .get(&root)
    {
        Some(entry)
            if entry.alias_files == alias_fingerprint && entry.registry_files == registry_files =>
        {
            (
                entry.context.aliases.clone(),
                Arc::clone(&entry.context.declared_names),
                entry.declarations_read,
                entry.context.analysis_project.native_type_registry.clone(),
                {
                    // A disabled set means the OTP probe failed (e.g. no
                    // `erl` on PATH). Failures are not memoized, so retry
                    // just this set; keep the alias/registry memo (BT-4724).
                    let cached = &entry.context.analysis_project.known_erlang_modules;
                    if cached.check_enabled() {
                        cached.clone()
                    } else {
                        beamtalk_core::ffi_type_specs::collect_known_erlang_modules(&utf8_root)
                    }
                },
            )
        }
        _ => {
            let declarations = files.declarations();
            (
                declarations.aliases,
                Arc::new(declarations.names),
                declarations.complete,
                load_project_registry(&utf8_root),
                beamtalk_core::ffi_type_specs::collect_known_erlang_modules(&utf8_root),
            )
        }
    };

    // ADR 0070 Phase 2: a `pkg@Class` qualifier must name a declared
    // dependency, the package itself or the stdlib - the declared names
    // only, read by the same strict parser `PackageCheckerScope` reads them
    // with (not the transitive `dep_roots`). A manifest with no `[package]
    // name`, or whose `[dependencies]` that parser rejects, has no package
    // set, so the check is skipped, as on `build`.
    let known_packages = (!package_name.is_empty())
        .then(|| parse_manifest_dependencies(&manifest, &utf8_root.join("beamtalk.toml")).ok())
        .flatten()
        .map(|declared| {
            beamtalk_core::semantic_analysis::known_qualifier_packages(
                Some(&package_name),
                declared.keys().map(String::as_str),
            )
        });
    let context = FileProjectContext {
        diagnostics_table,
        analysis_project: ProjectAnalysisContext {
            known_packages,
            package_name: (!package_name.is_empty()).then_some(package_name),
            native_type_registry: registry,
            known_erlang_modules,
            // The files on disk say what the project declares, so this holds
            // while a load still fills the workspace's classes.
            knowledge_scope: if files.complete && declarations_read {
                KnowledgeScope::ProjectComplete
            } else {
                KnowledgeScope::Incomplete
            },
        },
        aliases,
        declared_names,
    };
    if !cache.contains_key(&root) && cache.len() >= MAX_CACHED_PROJECTS {
        cache.clear();
    }
    cache.insert(
        root,
        CachedProject {
            alias_files: alias_fingerprint,
            registry_files,
            declarations_read,
            context: context.clone(),
            verified_batch: batch.map(str::to_string),
        },
    );
    Some(context)
}

/// The source path a workspace (in-memory) compile embeds (BT-4940).
///
/// Inside a package this is the package-relative path, same as
/// `beamtalk build`. A file with no enclosing `beamtalk.toml` keeps its
/// absolute path: these modules live only in the running node (never in a
/// shipped `.beam`), and the runtime has no project root to resolve a bare
/// file name against, so `reload`/`sourceFile` would otherwise lose the file.
pub(crate) fn embedded_source_path(source_path: &str) -> String {
    beamtalk_project::package::embedded_source_path_in_package(std::path::Path::new(source_path))
        .unwrap_or_else(|| source_path.to_string())
}
