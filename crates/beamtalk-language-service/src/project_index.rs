// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Cross-file project index for the language service.
//!
//! **DDD Context:** Language Service — Aggregate Root
//!
//! `ProjectIndex` manages a merged [`ClassHierarchy`] across all open files,
//! pre-indexed with stdlib classes from `lib/*.bt`. It supports incremental
//! updates (add/remove/update file) and provides the foundation for cross-file
//! go-to-definition, find-references, and class-aware completions.
//!
//! # Architecture (ADR 0024, Phase 1)
//!
//! ```text
//! ProjectIndex (Aggregate Root)
//! ├── merged ClassHierarchy (builtins + stdlib + all open files)
//! ├── per-file class names (for incremental updates)
//! └── stdlib class names (pre-indexed from lib/*.bt)
//! ```

use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
use beamtalk_core::semantic_analysis::{
    AliasInfo, AliasRegistry, ClassHierarchy, PackageContext, ProtocolInfo, ProtocolRegistry,
};
use beamtalk_core::source_analysis::{Diagnostic, lex_with_eof, parse};
use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

/// Builds `module`'s [`ClassHierarchy`] with ADR 0127 trait provenance.
///
/// Flattens every `uses:` line into a *clone* of `module` (the caller's AST
/// is untouched), builds the hierarchy from the flattened clone so provided
/// methods are present, then stamps `MethodInfo::origin` — the same sequence
/// `analyse_full` runs, so hover and the other hierarchy-backed LSP queries
/// see the same provenance as diagnostics (BT-3655). `external_protocols`
/// carries carried protocols from other files/packages, keyed by
/// bare name and is supplied lazily (`external_protocols`), so the (clone-heavy)
/// cross-file collection only runs when some class has a `uses:` line.
/// `current_package` is the file's package as diagnostics compile it
/// ([`ProjectIndex::alias_package_for_file`]), so a bare `uses:` resolves to
/// the same protocol here as there — e.g. never to a dependency's
/// stdlib-named protocol (BT-3915).
/// Expansion diagnostics are discarded: `diagnostics()` already
/// reports them via the full analysis pipeline.
pub(crate) fn build_hierarchy_with_trait_origins(
    module: &beamtalk_core::ast::Module,
    current_package: Option<&str>,
    external_protocols: impl FnOnce()
        -> beamtalk_core::semantic_analysis::trait_expansion::ProtocolDefMap,
) -> (ClassHierarchy, Vec<Diagnostic>) {
    use beamtalk_core::semantic_analysis::flattened_hierarchy::{
        FlattenSpec, flattened_hierarchy_of,
    };
    use beamtalk_core::semantic_analysis::trait_expansion;

    // The cross-file collection is clone-heavy, so it only runs when some class
    // has a `uses:` line.
    let external_protocols = if module.classes.iter().any(|c| !c.uses.is_empty()) {
        external_protocols()
    } else {
        HashMap::new()
    };
    let (flattened, _flattened_module) = flattened_hierarchy_of(
        module,
        FlattenSpec {
            external_protocols: &external_protocols,
            package: trait_expansion::known_package(current_package),
            stdlib_mode: false,
            peel: false,
        },
    );
    (flattened.hierarchy, flattened.hierarchy_diagnostics)
}

// `CURRENT_PROJECT_PACKAGE_MARKER` — the package stamp used for a same-project
// (non-dependency, non-stdlib) file under no known workspace root — is defined
// in `beamtalk-core` (it is also how trait resolution recognises a package that
// is not really known, BT-3684); see its doc.
use beamtalk_core::semantic_analysis::CURRENT_PROJECT_PACKAGE_MARKER;

/// Package stamp for a stdlib file's `AliasInfo.package`, mirroring the CLI
/// build pipeline's convention (`build_stdlib.rs`'s `generate_app_file`,
/// `class_hierarchy/builtins.rs`'s `ClassInfo.package` stamping) — stdlib is
/// always its own package, distinct from both a project's own aliases and
/// any fetched dependency's. One definition, in `beamtalk-core`
/// (`stdlib_protocols::STDLIB_PACKAGE`), shared with the compiler's stdlib
/// protocol fallback (BT-3915).
pub use beamtalk_core::semantic_analysis::stdlib_protocols::STDLIB_PACKAGE as STDLIB_PACKAGE_MARKER;

/// Whether `file` lives in a dependency checkout (`_build/deps/<name>/src/`).
pub(crate) fn is_dependency_file(file: &Utf8Path) -> bool {
    dependency_package_for_path(file).is_some()
}

/// Whether `a` and `b` are files of the same dependency package.
pub(crate) fn same_dependency_package(a: &Utf8Path, b: &Utf8Path) -> bool {
    match (
        dependency_package_for_path(a),
        dependency_package_for_path(b),
    ) {
        (Some(x), Some(y)) => x == y,
        _ => false,
    }
}

/// Derives the dependency package name for `file` from its path.
///
/// Delegates to [`beamtalk_project::package::dep_name_for_path`], the
/// authoritative encoding of the `_build/deps/<name>/src/` convention.
/// Returns `None` for a file with no such path segment (a same-project file).
fn dependency_package_for_path(file: &Utf8Path) -> Option<EcoString> {
    beamtalk_project::package::dep_name_for_path(file.as_std_path()).map(EcoString::from)
}

/// The entry of the most specific registered root containing `file`
/// ("most specific" = longest root path, so a root nested inside another
/// resolves to its own entry). The one root-containment rule alias stamping
/// and `pkg@Class` qualifier validation share.
pub(crate) fn most_specific_root<'a, T>(
    roots: &'a [(Utf8PathBuf, T)],
    file: &Utf8Path,
) -> Option<&'a (Utf8PathBuf, T)> {
    roots
        .iter()
        .filter(|(root, _)| file.starts_with(root))
        .max_by_key(|(root, _)| root.as_str().len())
}

/// Whether `file` lives in a fetched dependency checkout
/// (`_build/deps/<name>/…`), whose package is its own, never the consumer's.
pub(crate) fn is_dependency_checkout_file(file: &Utf8Path) -> bool {
    dependency_package_for_path(file).is_some()
}

/// What a file exports to the rest of the project; see
/// [`ProjectIndex::file_interface`].
#[derive(Debug, Clone, PartialEq, Default)]
pub struct FileInterface {
    classes: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    /// `(name, (params, expansion), is_internal, package)`, span-free.
    aliases: Vec<(EcoString, AliasShape, bool, Option<EcoString>)>,
    protocols: Vec<ProtocolInfo>,
}

/// A file's interface borrowed from the index (see
/// [`ProjectIndex::file_interface_matches`]).
struct InterfaceView<'a> {
    classes: Vec<&'a beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    aliases: Vec<(&'a EcoString, AliasShape, bool, &'a Option<EcoString>)>,
    protocols: Vec<&'a ProtocolInfo>,
}

/// What another file sees of a type alias: its declared parameters (ADR
/// 0164) and its right-hand side as written. Both count: adding a parameter
/// changes what a name in the body means (`Key` becomes the parameter, not
/// a class) and how `Box(Integer)` resolves elsewhere, even when the body's
/// text does not change.
pub type AliasShape = (Vec<EcoString>, DeclaredType);

/// `ProtocolInfo` equality ignoring where the protocol is declared: moving a
/// declaration does not change what other files see. Destructured
/// exhaustively so a new field must be considered here.
fn protocol_eq_ignoring_span(a: &ProtocolInfo, b: &ProtocolInfo) -> bool {
    let ProtocolInfo {
        name,
        type_params,
        methods,
        class_methods,
        provided,
        package,
        span: _,
    } = a;
    *name == b.name
        && *type_params == b.type_params
        && *methods == b.methods
        && *class_methods == b.class_methods
        && *provided == b.provided
        && *package == b.package
}

/// What [`ProjectIndex::file_interface_name_changes`] found.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct InterfaceNameChanges {
    /// A name the baseline lacks appeared.
    pub added: bool,
    /// A name the baseline has disappeared.
    pub removed: bool,
}

/// The kinds of name [`interface_names`] collects.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
enum NameKind {
    Class,
    Selector,
    ClassSelector,
    Alias,
    Protocol,
    ProtocolSelector,
    ProtocolClassSelector,
}

/// Every name an interface exports, as `(kind, owner, name)`; `owner` is the
/// class or protocol a selector belongs to, empty otherwise.
fn interface_names<'a>(
    classes: impl Iterator<Item = &'a beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    aliases: impl Iterator<Item = &'a EcoString>,
    protocols: impl Iterator<Item = &'a ProtocolInfo>,
) -> HashSet<(NameKind, &'a str, &'a str)> {
    let mut names = HashSet::new();
    for class in classes {
        names.insert((NameKind::Class, "", class.name.as_str()));
        for m in &class.methods {
            names.insert((NameKind::Selector, class.name.as_str(), m.selector.as_str()));
        }
        for m in &class.class_methods {
            names.insert((
                NameKind::ClassSelector,
                class.name.as_str(),
                m.selector.as_str(),
            ));
        }
    }
    for alias in aliases {
        names.insert((NameKind::Alias, "", alias.as_str()));
    }
    for protocol in protocols {
        names.insert((NameKind::Protocol, "", protocol.name.as_str()));
        for m in &protocol.methods {
            names.insert((
                NameKind::ProtocolSelector,
                protocol.name.as_str(),
                m.selector.as_str(),
            ));
        }
        for m in &protocol.class_methods {
            names.insert((
                NameKind::ProtocolClassSelector,
                protocol.name.as_str(),
                m.selector.as_str(),
            ));
        }
    }
    names
}

/// Cross-file project index holding a merged class hierarchy.
///
/// **DDD Context:** Language Service — Aggregate Root
///
/// The `ProjectIndex` aggregates class information from all open files
/// and the stdlib, providing a project-wide view used by providers
/// (definition, completion, diagnostics).
#[derive(Debug, Clone)]
pub struct ProjectIndex {
    /// Merged class hierarchy (builtins + stdlib + all open files).
    merged_hierarchy: ClassHierarchy,
    /// Per-file tracking of which class names came from which file.
    file_classes: HashMap<Utf8PathBuf, Vec<EcoString>>,
    /// Per-file class hierarchies for correct rebuild on conflicts.
    file_hierarchies: HashMap<Utf8PathBuf, ClassHierarchy>,
    /// Class names from stdlib (never removed during file updates).
    stdlib_class_names: HashSet<EcoString>,
    /// Tracks which files were loaded as stdlib sources.
    stdlib_files: HashSet<Utf8PathBuf>,
    /// Merged type alias registry across all indexed files (ADR 0108 Phase
    /// 8) — the alias-namespace counterpart to `merged_hierarchy`.
    /// Rebuilt from [`Self::file_aliases`] on every [`Self::update_file_aliases`]
    /// / [`Self::remove_file`] call; see [`Self::rebuild_alias_registry`]'s
    /// doc for why a full rebuild (rather than incremental removal) is used.
    merged_aliases: Arc<AliasRegistry>,
    /// Per-file tracking of which [`AliasInfo`] entries came from which file
    /// (mirrors `file_classes`), so [`Self::rebuild_alias_registry`] can
    /// recompute `merged_aliases` deterministically after an incremental
    /// update or removal.
    file_aliases: HashMap<Utf8PathBuf, Vec<Arc<AliasInfo>>>,
    /// Per-file tracking of which [`ProtocolInfo`] declarations came from
    /// which file — the protocol-namespace counterpart to
    /// `file_classes`/`file_aliases`, feeding
    /// [`Self::cross_file_protocol_infos_for`]. Unlike `file_aliases`, there
    /// is no merged registry to rebuild: protocols have no `internal` modifier at the AST level (see
    /// `beamtalk-cli`'s `collect_project_protocol_and_alias_infos` doc), so
    /// every declared protocol is exported project-wide with no
    /// collision/visibility bookkeeping needed here.
    file_protocols: HashMap<Utf8PathBuf, Vec<Arc<ProtocolInfo>>>,
    /// Per-file full ASTs of protocols
    /// declared in that
    /// file — the trait-flattening counterpart to `file_protocols` (ADR 0127
    /// §10a; BT-3591). `ProtocolInfo` above carries name/signature metadata
    /// only, enough for conformance resolution; flattening a
    /// cross-file `uses:` needs the provided methods' actual bodies, which
    /// only live here. Feeds [`Self::cross_file_protocol_defs_for`].
    file_protocol_defs:
        HashMap<Utf8PathBuf, Vec<std::sync::Arc<beamtalk_core::ast::ProtocolDefinition>>>,
    /// Per-file set of bare protocol names that file's classes `uses:`
    /// (BT-3591) — the input side of the protocol → users edge below.
    /// Package-qualified `uses: pkg@Name` is tracked by its bare `Name`,
    /// mirroring `trait_expansion`'s own resolution (protocols share one
    /// flat project-wide namespace, like classes).
    file_protocol_uses: HashMap<Utf8PathBuf, HashSet<EcoString>>,
    /// Reverse index of `file_protocol_uses`: for each protocol name, every
    /// currently-indexed file whose classes `uses:` it. This is the
    /// "protocol → users" edge `ProjectIndex` gains for BT-3591 — a protocol
    /// file's editor/LSP handler consults [`Self::users_of_protocol`] to
    /// find which other open files need their diagnostics recomputed after
    /// the protocol's provisions change.
    protocol_users: HashMap<EcoString, HashSet<Utf8PathBuf>>,
    /// Per-workspace-root real package name, keyed by root directory.
    ///
    /// Populated by [`Self::set_root_packages`] — `beamtalk-lsp` reads each
    /// root's `beamtalk.toml` `[package] name` (mirroring its existing
    /// `[diagnostics]`-table precedent, `Backend::load_diagnostics_table`)
    /// and passes the result in, since `beamtalk-core` deliberately has no
    /// manifest parser of its own (see [`CURRENT_PROJECT_PACKAGE_MARKER`]'s
    /// doc). Consulted by [`Self::package_for_alias_stamping`] so two
    /// distinct real packages opened as sibling workspace roots get distinct
    /// stamps instead of colliding on the same fixed marker.
    root_packages: Vec<(Utf8PathBuf, EcoString)>,
    /// Per-file protocol registries built by [`Self::protocol_registry_for`]
    /// (BT-4456). Cleared by every mutator that can change what the build
    /// reads (`merged_hierarchy`, `file_protocols`, the stdlib/package
    /// classification).
    protocol_registry_cache: ProtocolRegistryCache,
    /// The whole index as one package (every file's aliases, classes and
    /// protocols), whose alias seeding finds the package's alias collisions
    /// once (BT-6135) — see [`Self::alias_collisions_in`]. Cleared with every
    /// other derived fact.
    package_wide_cache: PackageWideCache,
    /// Bumped by every mutation that can change what a type pass over a file
    /// reads from this index (BT-6041). See [`Self::generation`].
    generation: u64,
}

/// One cached [`ProjectIndex::protocol_registry_for`] result, valid while the
/// index is unchanged (the cache is cleared on every mutation) and the module's
/// own protocol declarations equal `module_protocols`.
#[derive(Debug)]
struct CachedProtocolRegistry {
    module_protocols: Vec<beamtalk_core::ast::ProtocolDefinition>,
    registry: Arc<ProtocolRegistry>,
}

/// Interior-mutable cache behind `&self` queries. `Clone` yields an *empty*
/// cache: a cloned index must not share entries with the original.
#[derive(Debug, Default)]
struct ProtocolRegistryCache(std::sync::Mutex<HashMap<Utf8PathBuf, CachedProtocolRegistry>>);

impl Clone for ProtocolRegistryCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl ProtocolRegistryCache {
    fn clear(&mut self) {
        self.0
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .clear();
    }
}

/// Interior-mutable cache of the index as a [`PackageContext`]. `Clone`
/// yields an *empty* cache, like [`ProtocolRegistryCache`].
#[derive(Debug, Default)]
struct PackageWideCache(std::sync::Mutex<Option<Arc<PackageContext>>>);

impl Clone for PackageWideCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl PackageWideCache {
    fn clear(&mut self) {
        *self
            .0
            .get_mut()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
    }
}

impl ProjectIndex {
    /// Drops everything cached from the index's current contents and starts a
    /// new [`Self::generation`]. Every `&mut self` method that can change what
    /// a file's hover/completion type pass reads (the merged hierarchy, the
    /// protocols, the stdlib/package classification, the alias registry) calls
    /// this, so a cached result is only ever served for an unchanged index.
    fn invalidate_derived(&mut self) {
        self.protocol_registry_cache.clear();
        self.package_wide_cache.clear();
        self.generation += 1;
    }

    /// Identifies the index's current contents for caches built from them
    /// (BT-6041): it changes whenever a mutator that clears the protocol
    /// registry cache runs, and whenever the merged alias registry is rebuilt,
    /// so an analysis cached under one generation is never served under
    /// another. A clone carries its source's generation: it starts as the same
    /// contents.
    #[must_use]
    pub fn generation(&self) -> u64 {
        self.generation
    }

    /// Create a new empty `ProjectIndex` with only built-in classes.
    #[must_use]
    pub fn new() -> Self {
        Self {
            merged_hierarchy: ClassHierarchy::with_builtins(),
            file_classes: HashMap::new(),
            file_hierarchies: HashMap::new(),
            stdlib_class_names: HashSet::new(),
            stdlib_files: HashSet::new(),
            merged_aliases: Arc::new(AliasRegistry::new()),
            file_aliases: HashMap::new(),
            file_protocols: HashMap::new(),
            file_protocol_defs: HashMap::new(),
            file_protocol_uses: HashMap::new(),
            protocol_users: HashMap::new(),
            root_packages: Vec::new(),
            protocol_registry_cache: ProtocolRegistryCache::default(),
            package_wide_cache: PackageWideCache::default(),
            generation: 0,
        }
    }

    /// Create a `ProjectIndex` pre-indexed with stdlib classes from source files.
    ///
    /// Each `(path, source)` pair is parsed and its class definitions are
    /// merged into the project-wide hierarchy.
    ///
    /// Returns `(Self, Vec<Diagnostic>)`: hierarchy construction is
    /// infallible, so problems are reported only as diagnostics.
    pub fn with_stdlib(stdlib_sources: &[(Utf8PathBuf, String)]) -> (Self, Vec<Diagnostic>) {
        let mut index = Self::new();
        let mut all_diagnostics = Vec::new();
        // Parse every file first so a trait declared in one stdlib file can
        // be flattened into a class that `uses:` it in another (BT-3655);
        // the per-file hierarchy build below needs all provision-bearing
        // protocols up front, regardless of file order.
        let parsed: Vec<_> = stdlib_sources
            .iter()
            .map(|(path, source)| {
                let (mut module, _parse_diagnostics) = parse(lex_with_eof(source));
                // One compilation unit per class (BT-4721).
                let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);
                (path, module)
            })
            .collect();
        let stdlib_protocols: beamtalk_core::semantic_analysis::trait_expansion::ProtocolDefMap =
            parsed
                .iter()
                .flat_map(|(_, module)| module.protocols.iter())
                .map(|p| (p.name.name.clone(), std::sync::Arc::new(p.clone())))
                .collect();
        for (path, module) in parsed {
            let (mut file_hierarchy, hierarchy_diags) =
                build_hierarchy_with_trait_origins(&module, Some(STDLIB_PACKAGE_MARKER), || {
                    stdlib_protocols.clone()
                });
            all_diagnostics.extend(hierarchy_diags);

            // Register protocol definitions as synthetic class entries
            file_hierarchy.register_protocol_classes(&module);

            // Track which classes came from this stdlib file
            let class_names: Vec<EcoString> = file_hierarchy
                .class_names()
                .filter(|name| !ClassHierarchy::is_builtin_class(name))
                .cloned()
                .collect();
            index.stdlib_class_names.extend(class_names.iter().cloned());
            index.stdlib_files.insert(path.clone());
            index.file_classes.insert(path.clone(), class_names);
            index
                .file_hierarchies
                .insert(path.clone(), file_hierarchy.clone());
            index.merged_hierarchy.merge(&file_hierarchy);

            // ADR 0108 Phase 8: track stdlib `type` declarations
            // too, so a stdlib-defined alias is offered in completions and
            // resolves go-to-definition/hover/find-references the same as
            // any project-file alias. Collision detection against
            // `merged_hierarchy` runs once at the end via
            // `rebuild_alias_registry` (after every stdlib file's classes
            // have been merged), not per-file here, so a stdlib alias
            // colliding with a class declared in a *later* stdlib file is
            // still caught.
            // Stdlib aliases are stamped `stdlib`, not the
            // same-project marker — see `STDLIB_PACKAGE_MARKER`'s doc.
            let mut alias_infos = AliasRegistry::extract_alias_infos(&module);
            for info in &mut alias_infos {
                info.package = Some(EcoString::from(STDLIB_PACKAGE_MARKER));
                info.file = Some(path.as_str().into());
            }
            if !alias_infos.is_empty() {
                index.file_aliases.insert(
                    path.clone(),
                    alias_infos.into_iter().map(Arc::new).collect(),
                );
            }

            // Track stdlib `Protocol define: ...` declarations too,
            // so a stdlib-defined protocol resolves cross-file (conformance
            // checks) the same as any project-file protocol —
            // mirrors the alias tracking immediately above.
            let protocol_infos = ProtocolRegistry::extract_protocol_infos(&module);
            if !protocol_infos.is_empty() {
                index.file_protocols.insert(
                    path.clone(),
                    protocol_infos.into_iter().map(Arc::new).collect(),
                );
            }
            // Stdlib protocols' full ASTs (BT-3591) —
            // mirrors the `ProtocolInfo` tracking immediately above; see
            // `file_protocol_defs`'s doc.
            let protocol_defs: Vec<_> = module
                .protocols
                .iter()
                .cloned()
                .map(std::sync::Arc::new)
                .collect();
            if !protocol_defs.is_empty() {
                index.file_protocol_defs.insert(path.clone(), protocol_defs);
            }
            index.update_file_protocol_uses(path.clone(), &module);
        }
        index.rebuild_alias_registry();
        (index, all_diagnostics)
    }

    /// Returns the merged class hierarchy across all files.
    #[must_use]
    pub fn hierarchy(&self) -> &ClassHierarchy {
        &self.merged_hierarchy
    }

    /// Returns the merged type alias registry across all indexed files
    /// (ADR 0108 Phase 8) — the alias-namespace counterpart to
    /// [`Self::hierarchy`]. Used by completion/definition/references/hover
    /// providers to resolve alias names project-wide.
    #[must_use]
    pub fn alias_registry(&self) -> &AliasRegistry {
        &self.merged_aliases
    }

    /// [`Self::alias_registry`] as the shared `Arc`, which the hover,
    /// completion and signature-help type pass hands to its `TypeChecker`
    /// without a deep clone per request (BT-4456). The `Arc` is replaced, not
    /// mutated, on every rebuild, so a clone taken here is a stable snapshot.
    #[must_use]
    pub fn alias_registry_arc(&self) -> &Arc<AliasRegistry> {
        &self.merged_aliases
    }

    /// Add or update a file in the index.
    ///
    /// If the file was previously indexed, its old class definitions are
    /// removed and then re-merged from remaining files to handle conflicts
    /// correctly (two files defining the same class name).
    pub fn update_file(&mut self, file: Utf8PathBuf, hierarchy: &ClassHierarchy) {
        self.invalidate_derived();
        // Remove old classes from this file (if any)
        if let Some(old_names) = self.file_classes.remove(&file) {
            self.merged_hierarchy.remove_classes(&old_names);
            self.file_hierarchies.remove(&file);

            // Re-merge classes from other files that may have been shadowed
            self.remerge_classes(&old_names);
        }

        // Stamp the file's package on its classes, as the build does, so a
        // `pkg@Class` of another package is told apart (BT-7144).
        let mut hierarchy = hierarchy.clone();
        if let Some(package) = self.known_package_for_file(&file) {
            hierarchy.stamp_package(&package);
        }

        // Track new class names from this file
        let new_names: Vec<EcoString> = hierarchy
            .class_names()
            .filter(|name| !ClassHierarchy::is_builtin_class(name))
            .cloned()
            .collect();

        self.file_classes.insert(file.clone(), new_names.clone());
        self.merged_hierarchy.merge(&hierarchy);
        self.file_hierarchies.insert(file, hierarchy);

        // BT-5080: `merge` is last-writer-wins, but `remerge_classes` (run when
        // a file is removed or edited) picks the sorted-first path, so the
        // winner of a class defined in two files depended on edit order. Resolve
        // every class this file shares with another file the same way
        // `remerge_classes` does: the sorted-first path wins, always.
        let shared: Vec<EcoString> = new_names
            .into_iter()
            .filter(|name| self.files_defining(name).nth(1).is_some())
            .collect();
        if !shared.is_empty() {
            self.remerge_classes(&shared);
        }

        // ADR 0108 Phase 8: a class/protocol change in *this* file
        // can create or resolve a namespace collision with an alias
        // declared in a *different* file — `rebuild_alias_registry`'s
        // collision check runs against `merged_hierarchy`, not just
        // same-file siblings, so e.g. this file newly defining `class Foo`
        // must evict an already-registered `type Foo = ...` alias from
        // elsewhere in the project (the class wins the namespace), and
        // removing/renaming a colliding class must let a previously-shadowed
        // alias re-register. Skipped when no file has any tracked alias
        // (`file_aliases.is_empty()`) — the common case for a project that
        // doesn't use type aliases at all — so an alias-less project's class
        // edits pay no extra cost from this check.
        if !self.file_aliases.is_empty() {
            self.rebuild_alias_registry();
        }
    }

    /// Add or update a file's type alias declarations in the project index
    /// (ADR 0108 Phase 8) — the alias-namespace counterpart to
    /// [`Self::update_file`]. Call after [`Self::update_file`] so the merged
    /// `ClassHierarchy` used for alias/class collision detection already
    /// reflects this call's class/protocol changes.
    ///
    /// An empty `aliases` clears the file's prior entry.
    ///
    /// No-ops (skips [`Self::rebuild_alias_registry`] entirely) when `file`
    /// had no tracked aliases before *and* `aliases` is empty now — this
    /// method is called on every [`Self::update_file`]-adjacent LSP
    /// `update_file`/keystroke, and the overwhelming majority of files in a
    /// project declare no `type` aliases at all, so the common case must not
    /// pay for an O(every-file-with-aliases) rebuild it can't possibly
    /// change the outcome of (unlike [`Self::update_file`]'s
    /// `ClassHierarchy::merge`, which is bounded by the *incoming* file's
    /// own class count, `rebuild_alias_registry` has no incremental API and
    /// must re-walk every alias-bearing file from scratch — see its doc).
    ///
    /// Stamps each entry's `AliasInfo.package` from `file`'s own
    /// path (overwriting whatever the caller passed in, if anything) — see
    /// [`package_for_alias_stamping`] — so [`Self::cross_file_alias_infos_for`]
    /// and [`Self::rebuild_alias_registry`] both have real package data for
    /// [`AliasRegistry::add_pre_loaded`]'s internal/cross-package exclusion
    /// to act on, instead of every entry looking package-less.
    pub fn update_file_aliases(&mut self, file: Utf8PathBuf, aliases: Vec<AliasInfo>) {
        let had_aliases = self.file_aliases.contains_key(&file);
        if aliases.is_empty() {
            if !had_aliases {
                return;
            }
            self.file_aliases.remove(&file);
        } else {
            let package = self.alias_package_for_file(&file);
            let stamped: Vec<Arc<AliasInfo>> = aliases
                .into_iter()
                .map(|mut info| {
                    info.package = Some(package.clone());
                    info.file = Some(file.as_str().into());
                    Arc::new(info)
                })
                .collect();
            self.file_aliases.insert(file, stamped);
        }
        self.rebuild_alias_registry();
    }

    /// The `internal type` aliases indexed for the other files of `file`'s
    /// dependency package (BT-4778). `internal` is package-private
    /// (ADR 0108), so a dependency file's signatures expand against these
    /// plus its own.
    pub fn dependency_sibling_aliases(&self, file: &Utf8Path) -> Vec<AliasInfo> {
        self.file_aliases
            .iter()
            .filter(|(other, _)| {
                other.as_path() != file && same_dependency_package(other.as_path(), file)
            })
            .flat_map(|(_, infos)| infos.iter().map(|info| (**info).clone()))
            .collect()
    }

    /// `file`'s currently indexed `internal` aliases as `(name, (params,
    /// expansion))` (see [`AliasShape`]: adding a parameter changes the
    /// expansion even when the body's text does not). `DeclaredType` carries
    /// no spans, so moving an alias without changing it is not a change. Used
    /// for detecting a change that makes its siblings' exported signatures
    /// stale (BT-4778).
    pub fn internal_aliases_of(&self, file: &Utf8PathBuf) -> Vec<(EcoString, AliasShape)> {
        self.file_aliases
            .get(file)
            .map(|v| {
                v.iter()
                    .filter(|i| i.is_internal)
                    .map(|i| {
                        (
                            i.name.clone(),
                            (i.params.clone(), DeclaredType::from(&i.annotation)),
                        )
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    /// Add or update a file's protocol declarations in the project index
    /// — the protocol-namespace counterpart to
    /// [`Self::update_file_aliases`]. Call after [`Self::update_file`], same
    /// ordering rationale.
    ///
    /// An empty `protocols` clears the file's prior entry (mirrors
    /// [`Self::update_file_aliases`]). No merged-registry rebuild needed
    /// here — see [`Self::file_protocols`]'s doc for why — so there is no
    /// expensive step for the no-op-early-return below to actually save;
    /// it exists purely so this method's shape mirrors
    /// [`Self::update_file_aliases`]'s for a reader comparing the two.
    pub fn update_file_protocols(&mut self, file: Utf8PathBuf, mut protocols: Vec<ProtocolInfo>) {
        self.invalidate_derived();
        // Stamped as the file's classes are, so `ProtocolRegistry::add_pre_loaded`
        // applies the BT-3915 shadow rule to type annotations, as the CLI does
        // (BT-3946), and `pkg@Name` as a type finds the protocol's package
        // (BT-7398). Without a known package they stay unstamped (the current
        // package's).
        let package = self.known_package_for_file(&file);
        for info in &mut protocols {
            info.package.clone_from(&package);
        }
        let had_protocols = self.file_protocols.contains_key(&file);
        if protocols.is_empty() {
            if !had_protocols {
                return;
            }
            self.file_protocols.remove(&file);
        } else {
            self.file_protocols
                .insert(file, protocols.into_iter().map(Arc::new).collect());
        }
    }

    /// Add or update a file's carried protocol ASTs (ADR 0127
    /// §10a; BT-3591) — the trait-flattening counterpart to
    /// [`Self::update_file_protocols`]. Call alongside it whenever a file is
    /// (re)indexed. An empty `protocol_defs` clears the file's prior entry.
    pub fn update_file_protocol_defs(
        &mut self,
        file: Utf8PathBuf,
        mut protocol_defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    ) {
        // A dependency's protocols are stamped with its package, so a qualified
        // `uses: dep@Name` resolves to them (BT-3684); a project file's stay
        // unstamped (the current package's).
        let dependency = dependency_package_for_path(&file);
        for def in &mut protocol_defs {
            def.package.clone_from(&dependency);
        }
        if protocol_defs.is_empty() {
            self.file_protocol_defs.remove(&file);
        } else {
            self.file_protocol_defs.insert(
                file,
                protocol_defs.into_iter().map(std::sync::Arc::new).collect(),
            );
        }
    }

    /// The file declaring the provision-bearing protocol `name` of `package`
    /// (`None` for the project's own), the first by path.
    #[must_use]
    pub fn protocol_file(&self, name: &str, package: Option<&str>) -> Option<&Utf8PathBuf> {
        self.file_protocol_defs
            .iter()
            .filter(|(_, defs)| {
                defs.iter()
                    .any(|def| def.name.name == name && def.package.as_deref() == package)
            })
            .map(|(file, _)| file)
            .min()
    }

    /// Records which bare protocol names `module`'s classes `uses:` (BT-3591)
    /// — the input side of the protocol → users edge — and rebuilds the
    /// reverse [`Self::protocol_users`] index. Call whenever `file` is
    /// (re)indexed, alongside [`Self::update_file`]/[`Self::update_file_protocols`].
    pub fn update_file_protocol_uses(
        &mut self,
        file: Utf8PathBuf,
        module: &beamtalk_core::ast::Module,
    ) {
        let used: HashSet<EcoString> = module
            .classes
            .iter()
            .flat_map(|c| c.uses.iter().map(|u| u.protocol.name.clone()))
            .collect();

        // Drop this file from every protocol's user set before re-adding it
        // under its current `uses:` set — a protocol this file no longer
        // uses must not linger as a stale edge.
        if let Some(previously_used) = self.file_protocol_uses.get(&file) {
            for name in previously_used {
                if let Some(users) = self.protocol_users.get_mut(name) {
                    users.remove(&file);
                    if users.is_empty() {
                        self.protocol_users.remove(name);
                    }
                }
            }
        }

        if used.is_empty() {
            self.file_protocol_uses.remove(&file);
        } else {
            for name in &used {
                self.protocol_users
                    .entry(name.clone())
                    .or_default()
                    .insert(file.clone());
            }
            self.file_protocol_uses.insert(file, used);
        }
    }

    /// Returns every currently-indexed file whose classes `uses:` the
    /// protocol named `protocol_name` (BT-3591's protocol → users edge) —
    /// the set a protocol file's editor/LSP handler re-analyses after that
    /// protocol's provisions change. Bare name only, matching how
    /// [`Self::update_file_protocol_uses`] records a package-qualified
    /// `uses: pkg@Name` under its bare `Name`.
    #[must_use]
    pub fn users_of_protocol(&self, protocol_name: &str) -> Vec<Utf8PathBuf> {
        self.protocol_users
            .get(protocol_name)
            .map(|users| users.iter().cloned().collect())
            .unwrap_or_default()
    }

    /// Rebuilds [`Self::merged_aliases`] from scratch across every indexed
    /// file's tracked [`AliasInfo`] entries, in deterministic (sorted-path)
    /// iteration order — mirrors [`Self::remerge_classes`]'s determinism
    /// rationale.
    ///
    /// [`AliasRegistry`] has no incremental removal API (unlike
    /// [`ClassHierarchy::remove_classes`]), so a full rebuild is the
    /// simplest correct way to keep the merged view in sync with
    /// [`Self::update_file_aliases`] / [`Self::remove_file`]. Alias counts
    /// are small relative to class counts (one entry per `type`
    /// declaration in a project), so this is not a hot-path performance
    /// concern. Collision diagnostics from [`AliasRegistry::add_pre_loaded`]
    /// are discarded here — they were already surfaced once, per file, by
    /// the full semantic-analysis pipeline behind `diagnostics()`; this
    /// rebuild only needs the resulting table, not a second round of
    /// diagnostics.
    ///
    /// Seeds with `current_package =
    /// Some(`[`CURRENT_PROJECT_PACKAGE_MARKER`]`)` — every same-project
    /// file's aliases were stamped with that same marker by
    /// [`Self::update_file_aliases`] (stdlib/dependency files get
    /// [`STDLIB_PACKAGE_MARKER`]/a dependency's directory-derived name
    /// instead, via [`Self::alias_package_for_file`]), so
    /// [`AliasRegistry::add_pre_loaded`]'s exclusion correctly drops an
    /// `internal` alias stamped with a *different* package (a dependency's
    /// directory-derived name, or [`STDLIB_PACKAGE_MARKER`]) from this
    /// project-wide merged view, while keeping every same-project `internal`
    /// alias visible throughout the project.
    fn rebuild_alias_registry(&mut self) {
        let mut registry = AliasRegistry::new();
        let mut sorted_paths: Vec<&Utf8PathBuf> = self.file_aliases.keys().collect();
        sorted_paths.sort();
        let empty_protocols = ProtocolRegistry::new();
        for path in sorted_paths {
            let infos = self.file_aliases[path].clone();
            let _ = registry.add_pre_loaded_shared(
                infos,
                &self.merged_hierarchy,
                &empty_protocols,
                Some(CURRENT_PROJECT_PACKAGE_MARKER),
            );
        }
        self.merged_aliases = Arc::new(registry);
        self.package_wide_cache.clear();
        // The merged alias registry is an input of every file's type pass.
        self.generation += 1;
    }

    /// Remove a file from the index.
    ///
    /// Classes defined only in this file are removed from the merged hierarchy.
    /// Classes also defined in other files are preserved (re-merged).
    pub fn remove_file(&mut self, file: &Utf8PathBuf) {
        self.invalidate_derived();
        if self.stdlib_files.contains(file) {
            // Stdlib files are never truly removed — preserve their hierarchy
            return;
        }
        let mut classes_changed = false;
        if let Some(old_names) = self.file_classes.remove(file) {
            self.file_hierarchies.remove(file);

            // Remove all classes from this file (including stdlib overrides)
            self.merged_hierarchy.remove_classes(&old_names);

            // Re-merge classes from remaining files that shared a name
            // (this restores stdlib definitions if they were shadowed)
            self.remerge_classes(&old_names);
            classes_changed = true;
        }
        // ADR 0108 Phase 8: drop this file's aliases too, mirroring
        // the class-removal handling above. A rebuild is also needed (once,
        // not twice) when this file's *classes* changed and some other
        // file's alias might have been shadowed by (or is now unshadowed
        // from) one of them — the same cross-file collision case
        // `update_file` now guards against; see its doc.
        let had_aliases = self.file_aliases.remove(file).is_some();
        if had_aliases || (classes_changed && !self.file_aliases.is_empty()) {
            self.rebuild_alias_registry();
        }
        // Drop this file's protocols too, mirroring the alias
        // removal above — no rebuild needed (no merged registry; see
        // `file_protocols`'s doc).
        self.file_protocols.remove(file);
        self.file_protocol_defs.remove(file);
        // Drop this file's `uses:` edges too — mirrors the protocol removal
        // immediately above; `update_file_protocol_uses(file, &empty
        // module)` would do the same work but a removed file has no module
        // left to pass, so the reverse-index cleanup is inlined here.
        if let Some(previously_used) = self.file_protocol_uses.remove(file) {
            for name in &previously_used {
                if let Some(users) = self.protocol_users.get_mut(name) {
                    users.remove(file);
                    if users.is_empty() {
                        self.protocol_users.remove(name);
                    }
                }
            }
        }
    }

    /// Re-merge class definitions from remaining files for the given class names.
    ///
    /// When a file is removed/updated, classes it defined may also exist in
    /// other files. This method restores the first definition found, using
    /// deterministic (sorted by path) iteration order.
    fn remerge_classes(&mut self, names: &[EcoString]) {
        // Sort file paths for deterministic conflict resolution
        // Project files outrank stdlib files (a user class intentionally
        // overrides a stdlib one); within each kind the sorted-first path wins.
        let mut sorted_paths: Vec<&Utf8PathBuf> = self.file_hierarchies.keys().collect();
        sorted_paths.sort_by_key(|p| (self.stdlib_files.contains(*p), *p));

        let mut changed = false;
        for name in names {
            for path in &sorted_paths {
                if let Some(info) = self.file_hierarchies[*path].get_class(name) {
                    self.merged_hierarchy
                        .insert_class(name.clone(), info.clone());
                    changed = true;
                    break;
                }
            }
        }
        if changed {
            self.merged_hierarchy.rebuild_all_indexes();
        }
    }

    /// Files whose per-file hierarchy defines class `name`.
    fn files_defining<'a>(&'a self, name: &'a str) -> impl Iterator<Item = &'a Utf8PathBuf> + 'a {
        self.file_hierarchies
            .iter()
            .filter(move |(_, h)| h.get_class(name).is_some())
            .map(|(p, _)| p)
    }

    /// Whether the standard library declares the class or protocol `name`:
    /// a built-in class, or a name that only stdlib files declare. With no
    /// file declaring it, a protocol of the compiler's own stdlib copy counts.
    #[must_use]
    pub fn is_stdlib_class_or_protocol(&self, name: &str) -> bool {
        if ClassHierarchy::is_builtin_class(name) {
            return true;
        }
        let mut declaring = self.files_defining(name).peekable();
        if declaring.peek().is_none() {
            return beamtalk_core::semantic_analysis::stdlib_protocols::is_reserved_stdlib_protocol_name(name);
        }
        declaring.all(|file| self.is_stdlib_file(file))
    }

    /// Classes defined by `file` that another (non-stdlib) indexed file also
    /// defines (BT-5080), as `(class name, other file, winning file)`.
    ///
    /// The winner is the sorted-first path, the same deterministic rule
    /// [`Self::remerge_classes`] applies. Stdlib files are excluded: shadowing
    /// a stdlib class has its own diagnostic.
    #[must_use]
    pub fn duplicate_classes_of(
        &self,
        file: &Utf8PathBuf,
    ) -> Vec<(EcoString, Utf8PathBuf, Utf8PathBuf)> {
        if self.stdlib_files.contains(file) {
            return Vec::new();
        }
        let Some(names) = self.file_classes.get(file) else {
            return Vec::new();
        };
        let mut out = Vec::new();
        for name in names {
            let mut others: Vec<&Utf8PathBuf> = self
                .files_defining(name)
                .filter(|p| *p != file && !self.stdlib_files.contains(*p))
                .collect();
            if others.is_empty() {
                continue;
            }
            // BT-5131: a project file outranks a dependency checkout copy
            // (`_build/deps/...`), whatever the paths sort like.
            let rank = |p: &Utf8PathBuf| (is_dependency_checkout_file(p), p.clone());
            others.sort_by_key(|p| rank(p));
            let winner = if rank(file) < rank(others[0]) {
                file.clone()
            } else {
                others[0].clone()
            };
            out.push((name.clone(), others[0].clone(), winner));
        }
        out
    }

    /// Returns the set of files currently indexed.
    #[must_use]
    pub fn indexed_files(&self) -> Vec<&Utf8PathBuf> {
        self.file_classes.keys().collect()
    }

    /// Returns the class names contributed by a specific file.
    #[must_use]
    pub fn classes_in_file(&self, file: &Utf8PathBuf) -> Option<&[EcoString]> {
        self.file_classes.get(file).map(Vec::as_slice)
    }

    /// The interface `file` exports to other files (BT-5109, BT-5131): every
    /// class it defines with its full `ClassInfo` (superclass, methods and
    /// their signatures, state), plus its type aliases and protocols, sorted
    /// by name. Two calls compare equal exactly when nothing another file can
    /// observe has changed, so a method added, removed or re-typed, an alias
    /// re-pointed or a protocol requirement edited makes them differ, while
    /// an edit to a method body, or merely moving a declaration, does not.
    #[must_use]
    pub fn file_interface(&self, file: &Utf8PathBuf) -> Option<FileInterface> {
        let view = self.interface_view(file)?;
        Some(FileInterface {
            classes: view.classes.into_iter().cloned().collect(),
            aliases: view
                .aliases
                .into_iter()
                .map(|(name, ty, internal, package)| (name.clone(), ty, internal, package.clone()))
                .collect(),
            protocols: view
                .protocols
                .into_iter()
                .map(|p| ProtocolInfo {
                    span: beamtalk_core::span::Span::default(),
                    ..p.clone()
                })
                .collect(),
        })
    }

    /// Whether `file`'s current interface equals `baseline`, as
    /// [`Self::file_interface`] would compare (a file that is not indexed,
    /// or `None`, counts as exporting nothing) — but by reference, without
    /// cloning the file's `ClassInfo`s (BT-5188: it runs under the service
    /// lock after edits).
    #[must_use]
    pub fn file_interface_matches(
        &self,
        file: &Utf8PathBuf,
        baseline: Option<&FileInterface>,
    ) -> bool {
        let empty = FileInterface::default();
        let base = baseline.unwrap_or(&empty);
        let Some(view) = self.interface_view(file) else {
            return *base == empty;
        };
        view.classes.len() == base.classes.len()
            && view.classes.iter().zip(&base.classes).all(|(a, b)| *a == b)
            && view.aliases.len() == base.aliases.len()
            && view.aliases.iter().zip(&base.aliases).all(
                |((name, ty, internal, package), (bn, bt, bi, bp))| {
                    *name == bn && ty == bt && internal == bi && *package == bp
                },
            )
            && view.protocols.len() == base.protocols.len()
            && view
                .protocols
                .iter()
                .zip(&base.protocols)
                .all(|(a, b)| protocol_eq_ignoring_span(a, b))
    }

    /// Which names `file`'s current interface gained and lost relative to
    /// `baseline` (BT-5731): classes, type aliases, protocols, and the
    /// instance- and class-side selectors of its classes and protocols.
    /// Nothing else (superclasses, signatures, state) counts. `None`, or a
    /// file that is not indexed, counts as exporting nothing.
    #[must_use]
    pub fn file_interface_name_changes(
        &self,
        file: &Utf8PathBuf,
        baseline: Option<&FileInterface>,
    ) -> InterfaceNameChanges {
        let empty = FileInterface::default();
        let base = baseline.unwrap_or(&empty);
        let now = self.interface_view(file).map_or_else(HashSet::new, |view| {
            interface_names(
                view.classes.iter().copied(),
                view.aliases.iter().map(|(name, ..)| *name),
                view.protocols.iter().copied(),
            )
        });
        let before = interface_names(
            base.classes.iter(),
            base.aliases.iter().map(|(name, ..)| name),
            base.protocols.iter(),
        );
        InterfaceNameChanges {
            added: now.iter().any(|n| !before.contains(n)),
            removed: before.iter().any(|n| !now.contains(n)),
        }
    }

    /// The borrowed parts of `file`'s interface, sorted by name; shared by
    /// [`Self::file_interface`] and [`Self::file_interface_matches`].
    fn interface_view(&self, file: &Utf8PathBuf) -> Option<InterfaceView<'_>> {
        let aliases_indexed = self.file_aliases.get(file);
        let protocols_indexed = self.file_protocols.get(file);
        if !self.file_classes.contains_key(file)
            && aliases_indexed.is_none()
            && protocols_indexed.is_none()
        {
            return None;
        }
        let mut classes: Vec<&beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo> =
            match (self.file_classes.get(file), self.file_hierarchies.get(file)) {
                (Some(names), Some(hierarchy)) => names
                    .iter()
                    .filter_map(|n| hierarchy.get_class(n))
                    .collect(),
                _ => Vec::new(),
            };
        classes.sort_by(|a, b| a.name.cmp(&b.name));
        let mut aliases: Vec<_> = aliases_indexed
            .into_iter()
            .flatten()
            .map(|i| {
                (
                    &i.name,
                    (i.params.clone(), DeclaredType::from(&i.annotation)),
                    i.is_internal,
                    &i.package,
                )
            })
            .collect();
        aliases.sort_by(|a, b| a.0.cmp(b.0));
        let mut protocols: Vec<&ProtocolInfo> = protocols_indexed
            .into_iter()
            .flatten()
            .map(|p| &**p)
            .collect();
        protocols.sort_by(|a, b| a.name.cmp(&b.name));
        Some(InterfaceView {
            classes,
            aliases,
            protocols,
        })
    }

    /// Returns `true` if `file` was loaded as part of the stdlib source set.
    ///
    /// `SimpleLanguageService::diagnostics` uses this to suppress the
    /// "conflicts with a stdlib class" shadowing check for stdlib files
    /// themselves (which would otherwise flag every class they define).
    #[must_use]
    pub fn is_stdlib_file(&self, file: &Utf8PathBuf) -> bool {
        self.stdlib_files.contains(file)
    }

    /// Returns `true` if `file` lives under a known workspace root's
    /// `stubs/` directory (ADR 0075).
    ///
    /// `beamtalk build`/`beamtalk lint` never reach `analyse_full` for a
    /// stub file at all (they exclude `stubs/` from their own file walks and
    /// parse stub declarations directly via `load_project_stub_registry`),
    /// so unlike [`Self::is_stdlib_file`] there is no explicit "loaded as a
    /// stub" tracked set to check membership against — a stub file is simply
    /// whatever the editor opens under `stubs/`, never preloaded (see
    /// `beamtalk-lsp`'s `collect_preload_files`, which only walks
    /// `src/`/`test/`). Derives the answer instead from [`Self::root_packages`]
    /// (populated by `beamtalk-lsp` from each workspace root's
    /// `beamtalk.toml`), mirroring [`Self::package_for_alias_stamping`]'s
    /// root-containment check. Returns `false` before any root is
    /// registered — the same race already tolerated for alias package
    /// stamping (see `set_root_packages`'s doc).
    #[must_use]
    pub fn is_stub_file(&self, file: &Utf8Path) -> bool {
        self.root_packages
            .iter()
            .any(|(root, _)| file.starts_with(root.join("stubs")))
    }

    /// Whether `file` is a test source of a known workspace root, see
    /// [`beamtalk_core::CompilerOptions::is_test_source`]. `false` before any
    /// root is registered, as for [`Self::is_stub_file`].
    #[must_use]
    pub fn is_test_file(&self, file: &Utf8Path) -> bool {
        self.root_packages
            .iter()
            .any(|(root, _)| beamtalk_core::ffi_type_specs::is_project_test_file(root, file))
    }

    /// Sets the real package name for each known workspace root.
    ///
    /// Replaces the entire root->package map — call once at startup with
    /// every workspace root's `beamtalk.toml` `[package] name` (mirrors
    /// [`Self::set_root_packages`]'s sibling, `set_diagnostics_overrides`, on
    /// `SimpleLanguageService`). A root with no resolvable package name
    /// should simply be omitted; [`Self::package_for_alias_stamping`] falls
    /// back to [`CURRENT_PROJECT_PACKAGE_MARKER`] for any file that doesn't
    /// fall under a known root.
    ///
    /// **Note: every call must pass the *complete* root set.** Each call
    /// replaces the whole map and re-stamps tracked aliases against it, so
    /// passing a subset re-stamps files under the omitted roots back to the
    /// fallback marker — e.g. a future `didChangeWorkspaceFolders` handler
    /// must not call this with only the newly added root, or every file
    /// under the original roots silently reverts to the `$project` stamp.
    ///
    /// Safely re-appliable — any file whose aliases were already
    /// stamped (e.g. a `didOpen` that raced the LSP's `initialized()`
    /// sequence and got the same-project fallback marker) is re-stamped
    /// against the new root map, so call order relative to
    /// [`Self::update_file_aliases`] no longer matters for correctness.
    pub fn set_root_packages(&mut self, root_packages: Vec<(Utf8PathBuf, EcoString)>) {
        self.invalidate_derived();
        self.root_packages = root_packages;
        let files = self.file_hierarchies.keys().cloned().collect();
        self.restamp_file_classes(files);
        self.restamp_file_protocols();
        self.restamp_file_aliases();
    }

    /// The protocol counterpart of [`Self::restamp_file_classes`].
    fn restamp_file_protocols(&mut self) {
        let files: Vec<Utf8PathBuf> = self.file_protocols.keys().cloned().collect();
        for file in files {
            let package = self.known_package_for_file(&file);
            for info in self.file_protocols.get_mut(&file).into_iter().flatten() {
                if info.package != package {
                    Arc::make_mut(info).package.clone_from(&package);
                }
            }
        }
    }

    /// The package `file`'s classes belong to, if it is known: the
    /// dependency's, the stdlib's or the workspace root's.
    fn known_package_for_file(&self, file: &Utf8PathBuf) -> Option<EcoString> {
        let package = self.alias_package_for_file(file);
        (package != CURRENT_PROJECT_PACKAGE_MARKER).then_some(package)
    }

    /// The class counterpart of [`Self::restamp_file_aliases`]. It overwrites:
    /// a more specific root may have been registered since a file was first
    /// stamped.
    fn restamp_file_classes(&mut self, files: Vec<Utf8PathBuf>) {
        let mut restamped: Vec<EcoString> = Vec::new();
        for file in files {
            let package = self.known_package_for_file(&file);
            let Some(names) = self.file_classes.get(&file) else {
                continue;
            };
            let Some(hierarchy) = self.file_hierarchies.get_mut(&file) else {
                continue;
            };
            let stale = names.iter().any(|name| {
                hierarchy
                    .get_class(name)
                    .is_some_and(|info| info.package != package)
            });
            if stale {
                hierarchy.map_class_infos(|info| info.package.clone_from(&package));
                restamped.extend(names.iter().cloned());
            }
        }
        if !restamped.is_empty() {
            self.remerge_classes(&restamped);
        }
    }

    /// Re-derives the package stamp for every tracked alias entry and
    /// rebuilds the merged registry if any stamp changed.
    ///
    /// Called by [`Self::set_root_packages`] and [`Self::mark_stdlib_file`]
    /// so a file indexed *before* those startup calls (a `didOpen`/
    /// `didChange` racing the LSP's `initialized()` sequence) is corrected
    /// in place instead of keeping a stale stamp until its next edit. The
    /// common startup path — roots and stdlib membership registered before
    /// any file is indexed — finds no tracked aliases (or no stamp
    /// differences) and skips the `rebuild_alias_registry` cost entirely.
    ///
    /// Cost: O(all tracked alias-bearing files) per call, even when only one
    /// file's stamp actually changed — callers on hot paths should not reach
    /// for this casually. Bounded in practice: only files that raced the
    /// startup sequence ever produce a stamp difference.
    fn restamp_file_aliases(&mut self) {
        let files: Vec<Utf8PathBuf> = self.file_aliases.keys().cloned().collect();
        let mut changed = false;
        for file in files {
            let package = self.alias_package_for_file(&file);
            if let Some(infos) = self.file_aliases.get_mut(&file) {
                for info in infos {
                    if info.package.as_ref() != Some(&package) {
                        Arc::make_mut(info).package = Some(package.clone());
                        changed = true;
                    }
                }
            }
        }
        if changed {
            self.rebuild_alias_registry();
        }
    }

    /// The package to stamp on every [`AliasInfo`] extracted from `file`
    /// the dependency name if `file` is under a
    /// `_build/deps/<name>/src/` directory (see [`dependency_package_for_path`]);
    /// otherwise the real package name of the most specific known workspace
    /// root containing `file` (see [`Self::set_root_packages`]); otherwise
    /// [`CURRENT_PROJECT_PACKAGE_MARKER`] (no root registered, or a
    /// REPL/script file under no root at all).
    ///
    /// "Most specific" = longest matching root path, so a root nested inside
    /// another root's directory tree resolves to its own package, not the
    /// outer root's.
    fn package_for_alias_stamping(&self, file: &Utf8Path) -> EcoString {
        if let Some(package) = dependency_package_for_path(file) {
            return package;
        }
        most_specific_root(&self.root_packages, file).map_or_else(
            || EcoString::from(CURRENT_PROJECT_PACKAGE_MARKER),
            |(_, package)| package.clone(),
        )
    }

    /// Marks `file` as a stdlib source, without indexing it.
    ///
    /// [`Self::with_stdlib`] is the only other way a file becomes
    /// `is_stdlib_file`-true, but it is a separate constructor used by
    /// `beamtalk-cli`'s build pipeline and tests — the real running LSP never
    /// calls it, instead feeding every preloaded file (user and stdlib alike)
    /// through the same [`Self::update_file`]/[`Self::update_file_aliases`]
    /// path. Prefer calling this *before* [`Self::update_file_aliases`] for
    /// a stdlib file, but the ordering is no longer load-bearing:
    /// if the file's aliases were already stamped (a `didOpen` racing the
    /// LSP's `initialized()` preload), they are re-stamped
    /// [`STDLIB_PACKAGE_MARKER`] here instead of keeping the same-project
    /// marker until the next edit.
    pub fn mark_stdlib_file(&mut self, file: Utf8PathBuf) {
        self.invalidate_derived();
        let had_aliases = self.file_aliases.contains_key(&file);
        let newly_marked = self.stdlib_files.insert(file.clone());
        if newly_marked {
            // Only this file's package can have changed.
            self.restamp_file_classes(vec![file]);
            self.restamp_file_protocols();
            if had_aliases {
                self.restamp_file_aliases();
            }
        }
    }

    /// Returns cross-file `ClassInfo` entries for diagnostic computation.
    ///
    /// Returns all `ClassInfo` entries from the merged hierarchy that were NOT
    /// contributed by the given `file`. This is the LSP equivalent of the CLI's
    /// `ClassHierarchy::cross_file_class_infos` filtering.
    #[must_use]
    pub fn cross_file_class_infos_for(
        &self,
        file: &Utf8PathBuf,
    ) -> Vec<std::sync::Arc<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>> {
        let current_file_classes: std::collections::HashSet<&EcoString> = self
            .file_classes
            .get(file)
            .map(|names| names.iter().collect())
            .unwrap_or_default();

        self.merged_hierarchy
            .iter_shared_classes()
            .filter(|(name, _)| {
                !ClassHierarchy::is_builtin_class(name) && !current_file_classes.contains(name)
            })
            .map(|(_, info)| std::sync::Arc::clone(info))
            .collect()
    }

    /// The index as one package: every tracked file's classes, protocols and
    /// aliases (project files, then dependencies, then stdlib, each sorted by
    /// path, so which of two same-named aliases is the colliding one does not
    /// depend on hash order). Built on first use after a change and shared.
    fn package_wide(&self) -> Arc<PackageContext> {
        let mut cached = self
            .package_wide_cache
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(package) = &*cached {
            return Arc::clone(package);
        }
        // No file is "this" file: nothing is left out.
        let nobody = Utf8PathBuf::new();
        let package = Arc::new(
            PackageContext::new()
                .with_shared_classes(self.cross_file_class_infos_for(&nobody))
                .with_shared_protocols(
                    self.files_in_precedence_order(&self.file_protocols, &nobody, true)
                        .flat_map(|infos| infos.iter().map(Arc::clone))
                        .collect(),
                )
                .with_shared_aliases(
                    self.files_in_precedence_order(&self.file_aliases, &nobody, true)
                        .flat_map(|infos| infos.iter().map(Arc::clone))
                        .collect(),
                ),
        );
        *cached = Some(Arc::clone(&package));
        package
    }

    /// The package's pre-loaded alias collisions that are declared in `file`:
    /// each reported once, in the file that declares the colliding alias, and
    /// in no other (BT-6135). `file`'s own diagnostics are analysed without
    /// them ([`PackageContext::with_alias_collisions_reported_by_caller`]).
    #[must_use]
    pub fn alias_collisions_in(&self, file: &Utf8PathBuf) -> Vec<Diagnostic> {
        self.alias_collisions_declared_in(file)
            .into_iter()
            .map(|collision| collision.diagnostic)
            .collect()
    }

    /// [`Self::alias_collisions_in`], with each collision's alias name.
    #[must_use]
    pub fn alias_collisions_declared_in(
        &self,
        file: &Utf8PathBuf,
    ) -> Vec<beamtalk_core::semantic_analysis::AliasCollision> {
        // The collisions are the edited package's: a dependency's or the
        // stdlib's own file reports none, even against a project alias. A
        // clash between two dependencies' aliases is therefore shown in no
        // editor file (neither is editable); the CLI still prints it against
        // the dependency's file.
        if self.is_stdlib_file(file) || is_dependency_file(file) {
            return Vec::new();
        }
        let current_package = self.alias_package_for_file(file);
        self.package_wide()
            .alias_collisions(Some(current_package.as_str()))
            .into_iter()
            .filter(|collision| collision.file.as_deref() == Some(file.as_str()))
            .collect()
    }

    /// Returns cross-file `AliasInfo` entries for diagnostic computation
    /// — the alias-namespace analogue of
    /// [`Self::cross_file_class_infos_for`]. Returns every tracked alias
    /// declaration from files other than `file`, for seeding into
    /// `ProjectDiagnosticContext::pre_loaded_aliases` so a `type Name = ...`
    /// declared in a different project file resolves during LSP diagnostics
    /// the same way a cross-file class reference already does.
    ///
    /// Every returned entry's `package` is populated (by
    /// [`Self::update_file_aliases`]/[`Self::with_stdlib`] at insertion time,
    /// not here) — an `internal` entry from a different package than `file`'s
    /// own is *not* filtered out by this method; the caller must pass
    /// [`Self::alias_package_for_file`]`(file)` as `current_package` to
    /// [`AliasRegistry::add_pre_loaded`] (via `CompilerOptions::current_package`)
    /// so that existing seeding-boundary exclusion — which already runs
    /// downstream wherever these entries are seeded — has real package data
    /// to filter on, mirroring how the file-classes analogue,
    /// [`Self::cross_file_class_infos_for`], relies on the type checker's own
    /// downstream `internal` visibility check rather than filtering here.
    #[must_use]
    pub fn cross_file_alias_infos_for(&self, file: &Utf8PathBuf) -> Vec<Arc<AliasInfo>> {
        self.file_aliases
            .iter()
            .filter(|(path, _)| *path != file)
            .flat_map(|(_, infos)| infos.iter().map(Arc::clone))
            .collect()
    }

    /// Returns cross-file `ProtocolInfo` entries for diagnostic computation
    /// — the protocol-namespace analogue of
    /// [`Self::cross_file_alias_infos_for`]. Returns every tracked protocol
    /// declaration from files other than `file` (same-project or indexed
    /// `_build/deps/*/src/` dependency files), for seeding into
    /// `ProjectDiagnosticContext::pre_loaded_protocols` so a `Protocol
    /// define: Name ...` declared in a different project file or dependency
    /// resolves during LSP diagnostics (conformance checks) the
    /// same way `beamtalk build`/`beamtalk lint` already do. No
    /// package filtering — protocols have no `internal` modifier, so every
    /// declared protocol is exported project-wide (see [`Self::file_protocols`]'s
    /// doc).
    #[must_use]
    pub fn cross_file_protocol_infos_for(&self, file: &Utf8PathBuf) -> Vec<Arc<ProtocolInfo>> {
        self.files_in_precedence_order(&self.file_protocols, file, true)
            .flat_map(|infos| infos.iter().map(Arc::clone))
            .collect()
    }

    /// The protocol registry `file`'s hover/completion type pass resolves
    /// against: every cross-file protocol ([`Self::cross_file_protocol_infos_for`])
    /// plus `module`'s own, registered in the order and with the package the
    /// diagnostics pipeline uses, so a `P class` annotation (ADR 0144) types
    /// the same in the editor as in `beamtalk build`. Collision diagnostics
    /// are dropped — the diagnostics provider reports them.
    ///
    /// Returned as an `Arc`, which the providers hand on to the type pass's
    /// `TypeChecker` without a second deep clone (BT-4450). Cached per file
    /// (BT-4456): a repeat call returns the same `Arc` while the index is
    /// unchanged and `module` declares the same protocols; any index mutation
    /// drops the cache.
    #[must_use]
    pub fn protocol_registry_for(
        &self,
        file: &Utf8PathBuf,
        module: &beamtalk_core::ast::Module,
    ) -> Arc<ProtocolRegistry> {
        let mut cache = self
            .protocol_registry_cache
            .0
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(hit) = cache.get(file)
            && hit.module_protocols == module.protocols
        {
            return Arc::clone(&hit.registry);
        }
        let package = self.alias_package_for_file(file);
        let mut registry = ProtocolRegistry::new();
        let _ = registry.seed_and_register_module_shared(
            module,
            &self.cross_file_protocol_infos_for(file),
            &self.merged_hierarchy,
            beamtalk_core::semantic_analysis::trait_expansion::known_package(Some(&package)),
        );
        let registry = Arc::new(registry);
        cache.insert(
            file.clone(),
            CachedProtocolRegistry {
                module_protocols: module.protocols.clone(),
                registry: Arc::clone(&registry),
            },
        );
        registry
    }

    /// The per-file entries of `map` other than `file`'s own, in the one
    /// precedence order every "first definition wins" consumer relies on
    /// (BT-3915): project files, then dependency files, then — when
    /// `include_stdlib` — the preloaded stdlib files, each sorted by path.
    /// Project before dependencies is `beamtalk build`'s order (its Pass 1
    /// concatenates the project's protocols ahead of the dependencies'); a
    /// plain path sort would put `_build/deps/…` ahead of `src/…`. A `HashMap`
    /// walk would make a same-named protocol's resolution depend on hash order.
    /// A dependency's protocol named like a stdlib protocol still comes first
    /// here but never wins a bare `uses:` over the stdlib's: the shared
    /// resolver (`trait_expansion::resolve_protocol_key`) skips it, as on every
    /// other surface (BT-3915, Option A).
    fn files_in_precedence_order<'a, T>(
        &'a self,
        map: &'a HashMap<Utf8PathBuf, T>,
        file: &Utf8PathBuf,
        include_stdlib: bool,
    ) -> impl Iterator<Item = &'a T> {
        let mut entries: Vec<(&Utf8PathBuf, &T)> = map
            .iter()
            .filter(|(path, _)| *path != file)
            .filter(|(path, _)| include_stdlib || !self.is_stdlib_file(path))
            .collect();
        // Project (0), then dependencies (1), then stdlib (2).
        let tier = |path: &Utf8PathBuf| {
            if self.is_stdlib_file(path) {
                2
            } else {
                u8::from(dependency_package_for_path(path).is_some())
            }
        };
        entries.sort_by(|(a, _), (b, _)| (tier(a), a.as_str()).cmp(&(tier(b), b.as_str())));
        entries.into_iter().map(|(_, value)| value)
    }

    /// Returns the cross-file protocol ASTs a compile path carries
    /// for diagnostic computation (ADR 0127 §10a; BT-3591) — the trait-flattening
    /// counterpart to [`Self::cross_file_protocol_infos_for`]. Feeds
    /// `ProjectDiagnosticContext::pre_loaded_protocol_defs` so a
    /// cross-file/cross-package `uses:` flattens in the LSP the same way
    /// `beamtalk build` already does.
    #[must_use]
    pub fn cross_file_protocol_defs_for(
        &self,
        file: &Utf8PathBuf,
    ) -> Vec<std::sync::Arc<beamtalk_core::ast::ProtocolDefinition>> {
        // A preloaded stdlib file's protocols are served to a non-stdlib file
        // by the compiler's baked stdlib tier (`stdlib_protocols`, BT-3915),
        // as on every other surface — carrying them here too would put the
        // stdlib's `Comparable` *ahead* of that tier, unstamped, competing
        // with the project's own. Stdlib files still see each other's live.
        let include_stdlib = self.is_stdlib_file(file);
        self.files_in_precedence_order(&self.file_protocol_defs, file, include_stdlib)
            .flat_map(|defs| defs.iter().map(std::sync::Arc::clone))
            .collect()
    }

    /// The package identity to pass as `current_package` when seeding `file`'s
    /// diagnostics/analysis with cross-file aliases — pairs with
    /// [`Self::cross_file_alias_infos_for`]'s entries, which were stamped
    /// with the exact same derivation at insertion time (see
    /// [`package_for_alias_stamping`]), so `AliasRegistry::add_pre_loaded`'s
    /// `info.package.as_deref() != current_package` comparison lines up.
    ///
    /// Checks [`Self::is_stdlib_file`] first (like [`Self::with_stdlib`]
    /// stamps stdlib aliases [`STDLIB_PACKAGE_MARKER`] regardless of path
    /// shape) before falling back to the same path-based derivation
    /// [`Self::update_file_aliases`] uses for every other file.
    #[must_use]
    pub fn alias_package_for_file(&self, file: &Utf8PathBuf) -> EcoString {
        if self.is_stdlib_file(file) {
            EcoString::from(STDLIB_PACKAGE_MARKER)
        } else {
            self.package_for_alias_stamping(file)
        }
    }

    /// Returns the package name for a file, if determinable.
    ///
    /// Uses the file-local hierarchy (not the merged hierarchy) so that
    /// two files defining the same class name in different packages don't
    /// contaminate each other's package resolution. Only checks classes
    /// contributed by this file (from `file_classes`), ignoring builtins
    /// that are always present in every hierarchy.
    ///
    /// Returns `None` for REPL files, scripts, or files whose classes have
    /// no package set (e.g., not yet compiled with a package context).
    #[must_use]
    pub fn package_for_file(&self, file: &Utf8PathBuf) -> Option<EcoString> {
        let class_names = self.file_classes.get(file)?;
        let file_hierarchy = self.file_hierarchies.get(file)?;
        for name in class_names {
            if let Some(info) = file_hierarchy.get_class(name.as_str())
                && let Some(ref pkg) = info.package
            {
                return Some(pkg.clone());
            }
        }
        None
    }
}

impl Default for ProjectIndex {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn trait_origins_external_protocols_only_collected_when_uses_present() {
        use beamtalk_core::source_analysis::{lex_with_eof, parse};
        let calls = std::cell::Cell::new(0);
        let supply = || {
            calls.set(calls.get() + 1);
            HashMap::new()
        };
        let (plain, _) = parse(lex_with_eof("Object subclass: Plain\n  foo => 1"));
        let _ = build_hierarchy_with_trait_origins(&plain, None, supply);
        assert_eq!(calls.get(), 0, "no `uses:` => no cross-file collection");
        let (with_uses, _) = parse(lex_with_eof("Object subclass: Uses\n  uses: Comparable"));
        let _ = build_hierarchy_with_trait_origins(&with_uses, None, supply);
        assert_eq!(calls.get(), 1, "`uses:` => collected exactly once");
    }

    #[test]
    fn new_has_only_builtins() {
        let index = ProjectIndex::new();
        // Should have built-in classes (Object, Integer, etc.)
        assert!(index.hierarchy().has_class("Object"));
        assert!(index.hierarchy().has_class("Integer"));
        assert!(index.file_classes.is_empty());
    }

    #[test]
    fn with_stdlib_indexes_classes() {
        let stdlib = vec![(
            Utf8PathBuf::from("stdlib/src/Counter.bt"),
            "Object subclass: Counter\n  increment => 1".to_string(),
        )];
        let (index, _) = ProjectIndex::with_stdlib(&stdlib);
        assert!(index.hierarchy().has_class("Counter"));
        assert!(
            index
                .stdlib_class_names
                .contains(&EcoString::from("Counter"))
        );
    }

    /// A file's diagnostics see the other files' classes as the very
    /// allocations the index holds, not copies (BT-6044).
    #[test]
    fn cross_file_classes_are_shared_with_the_index_not_copied() {
        let mut index = ProjectIndex::new();
        let (a, b) = (Utf8PathBuf::from("a.bt"), Utf8PathBuf::from("b.bt"));
        for (file, src) in [
            (&a, "Object subclass: Alpha\n  go => 1"),
            (&b, "Object subclass: Beta\n  go => 1"),
        ] {
            let (module, _) = parse(lex_with_eof(src));
            index.update_file(file.clone(), &ClassHierarchy::build(&module).0);
        }

        let seen_from_a = index.cross_file_class_infos_for(&a);
        assert_eq!(seen_from_a.len(), 1);
        assert_eq!(seen_from_a[0].name, "Beta");
        let (_, held) = index
            .hierarchy()
            .iter_shared_classes()
            .find(|(name, _)| name.as_str() == "Beta")
            .unwrap();
        assert!(std::sync::Arc::ptr_eq(&seen_from_a[0], held));
    }

    #[test]
    fn update_file_adds_classes() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("test.bt");

        let tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);

        assert!(index.hierarchy().has_class("Foo"));
        assert_eq!(
            index.classes_in_file(&file).unwrap(),
            &[EcoString::from("Foo")]
        );
    }

    #[test]
    fn update_file_replaces_old_classes() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("test.bt");

        // First version defines Foo
        let tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        assert!(index.hierarchy().has_class("Foo"));

        // Second version defines Bar instead
        let tokens = lex_with_eof("Object subclass: Bar\n  baz => 2");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        assert!(index.hierarchy().has_class("Bar"));
        assert!(!index.hierarchy().has_class("Foo"));
    }

    #[test]
    fn remove_file_removes_classes() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("test.bt");

        let tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        assert!(index.hierarchy().has_class("Foo"));

        index.remove_file(&file);
        assert!(!index.hierarchy().has_class("Foo"));
    }

    #[test]
    fn remove_file_preserves_stdlib() {
        let stdlib = vec![(
            Utf8PathBuf::from("stdlib/src/Counter.bt"),
            "Object subclass: Counter\n  increment => 1".to_string(),
        )];
        let mut index = ProjectIndex::with_stdlib(&stdlib).0;
        assert!(index.hierarchy().has_class("Counter"));

        // Remove the stdlib file — Counter should persist because it's stdlib
        index.remove_file(&Utf8PathBuf::from("stdlib/src/Counter.bt"));
        // Stdlib classes are tracked separately
        assert!(
            index
                .stdlib_class_names
                .contains(&EcoString::from("Counter"))
        );
    }

    #[test]
    fn cross_file_classes_visible() {
        let mut index = ProjectIndex::new();

        let tokens_a = lex_with_eof("Object subclass: ClassA\n  methodA => 1");
        let (module_a, _) = parse(tokens_a);
        let hierarchy_a = ClassHierarchy::build(&module_a).0;
        index.update_file(Utf8PathBuf::from("a.bt"), &hierarchy_a);

        let tokens_b = lex_with_eof("Object subclass: ClassB\n  methodB => 2");
        let (module_b, _) = parse(tokens_b);
        let hierarchy_b = ClassHierarchy::build(&module_b).0;
        index.update_file(Utf8PathBuf::from("b.bt"), &hierarchy_b);

        // Both classes visible in merged hierarchy
        assert!(index.hierarchy().has_class("ClassA"));
        assert!(index.hierarchy().has_class("ClassB"));
    }

    #[test]
    fn remerge_deterministic_on_conflict() {
        // Two files define the same class name with different methods.
        // After removing one, the surviving definition should be deterministic
        // (alphabetically first file wins).
        let mut index = ProjectIndex::new();

        // a.bt defines Dup with methodA
        let tokens_a = lex_with_eof("Object subclass: Dup\n  methodA => 1");
        let (module_a, _) = parse(tokens_a);
        let hierarchy_a = ClassHierarchy::build(&module_a).0;
        index.update_file(Utf8PathBuf::from("a.bt"), &hierarchy_a);

        // b.bt defines Dup with methodB
        let tokens_b = lex_with_eof("Object subclass: Dup\n  methodB => 2");
        let (module_b, _) = parse(tokens_b);
        let hierarchy_b = ClassHierarchy::build(&module_b).0;
        index.update_file(Utf8PathBuf::from("b.bt"), &hierarchy_b);

        // BT-5080: the winner is the sorted-first path (a.bt) regardless of
        // which file was indexed last.
        let class = index.hierarchy().get_class("Dup").unwrap();
        assert!(class.methods.iter().any(|m| m.selector == "methodA"));

        // Remove b.bt — a.bt's definition should survive (deterministic)
        index.remove_file(&Utf8PathBuf::from("b.bt"));
        assert!(index.hierarchy().has_class("Dup"));
        let class = index.hierarchy().get_class("Dup").unwrap();
        assert!(class.methods.iter().any(|m| m.selector == "methodA"));
    }

    fn dup_hierarchy(method: &str) -> ClassHierarchy {
        let (module, _) = parse(lex_with_eof(&format!(
            "Object subclass: Dup\n  {method} => 1"
        )));
        ClassHierarchy::build(&module).0
    }

    /// BT-5080: the winner of a class defined in two files does not depend on
    /// which file was updated last.
    #[test]
    fn duplicate_class_winner_is_independent_of_edit_order() {
        let (a, b) = (Utf8PathBuf::from("a.bt"), Utf8PathBuf::from("b.bt"));
        let selectors = |index: &ProjectIndex| -> Vec<String> {
            index
                .hierarchy()
                .get_class("Dup")
                .unwrap()
                .methods
                .iter()
                .map(|m| m.selector.to_string())
                .collect()
        };
        let mut ab = ProjectIndex::new();
        ab.update_file(a.clone(), &dup_hierarchy("methodA"));
        ab.update_file(b.clone(), &dup_hierarchy("methodB"));
        let mut ba = ProjectIndex::new();
        ba.update_file(b.clone(), &dup_hierarchy("methodB"));
        ba.update_file(a.clone(), &dup_hierarchy("methodA"));
        assert_eq!(selectors(&ab), selectors(&ba));
        assert!(selectors(&ab).contains(&"methodA".to_string()));
        // Re-editing the losing file must not flip the winner.
        ab.update_file(b.clone(), &dup_hierarchy("methodB2"));
        assert!(selectors(&ab).contains(&"methodA".to_string()));
    }

    #[test]
    fn duplicate_classes_of_reports_other_file_and_winner() {
        let (a, b) = (Utf8PathBuf::from("a.bt"), Utf8PathBuf::from("b.bt"));
        let mut index = ProjectIndex::new();
        index.update_file(a.clone(), &dup_hierarchy("methodA"));
        assert!(index.duplicate_classes_of(&a).is_empty());
        index.update_file(b.clone(), &dup_hierarchy("methodB"));
        let dups = index.duplicate_classes_of(&b);
        assert_eq!(dups, vec![("Dup".into(), a.clone(), a.clone())]);
        assert_eq!(index.duplicate_classes_of(&a)[0].2, a);
    }

    #[test]
    fn stdlib_restored_after_user_override_removed() {
        // Stdlib defines Counter with increment.
        // User file shadows Counter with decrement.
        // Removing the user file should restore the stdlib Counter.
        let stdlib = vec![(
            Utf8PathBuf::from("stdlib/src/Counter.bt"),
            "Object subclass: Counter\n  increment => 1".to_string(),
        )];
        let mut index = ProjectIndex::with_stdlib(&stdlib).0;
        assert!(index.hierarchy().has_class("Counter"));

        // User file shadows stdlib Counter
        let user_file = Utf8PathBuf::from("user/counter.bt");
        let tokens = lex_with_eof("Object subclass: Counter\n  decrement => 1");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(user_file.clone(), &hierarchy);

        // User's Counter (with decrement) is now the active definition
        let class = index.hierarchy().get_class("Counter").unwrap();
        assert!(class.methods.iter().any(|m| m.selector == "decrement"));

        // Remove the user file — stdlib Counter should be restored
        index.remove_file(&user_file);
        assert!(index.hierarchy().has_class("Counter"));
        let class = index.hierarchy().get_class("Counter").unwrap();
        assert!(class.methods.iter().any(|m| m.selector == "increment"));
    }

    #[test]
    fn package_for_file_returns_package_from_hierarchy() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("packages/my_app/src/MyClass.bt");

        let tokens = lex_with_eof("Object subclass: MyClass\n  doStuff => 1");
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        // Stamp the package on the hierarchy (simulating build pipeline behaviour)
        hierarchy.stamp_package("my_app");
        index.update_file(file.clone(), &hierarchy);

        assert_eq!(
            index.package_for_file(&file).as_deref(),
            Some("my_app"),
            "package_for_file should return the package from the hierarchy"
        );
    }

    #[test]
    fn package_for_file_returns_none_without_package() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("scratch.bt");

        let tokens = lex_with_eof("Object subclass: Scratch\n  run => 1");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);

        assert_eq!(
            index.package_for_file(&file),
            None,
            "package_for_file should return None when no package is set"
        );
    }

    #[test]
    fn package_for_file_returns_none_for_unknown_file() {
        let index = ProjectIndex::new();
        let file = Utf8PathBuf::from("nonexistent.bt");
        assert_eq!(index.package_for_file(&file), None);
    }

    // Protocol class objects in project index

    #[test]
    fn protocol_classes_visible_cross_file() {
        let mut index = ProjectIndex::new();

        // File A defines a protocol
        let tokens_a = lex_with_eof("Protocol define: Printable\n  asString -> String");
        let (module_a, _) = parse(tokens_a);
        let mut hierarchy_a = ClassHierarchy::build(&module_a).0;
        hierarchy_a.register_protocol_classes(&module_a);
        index.update_file(Utf8PathBuf::from("a.bt"), &hierarchy_a);

        // File B defines a class
        let tokens_b = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (module_b, _) = parse(tokens_b);
        let hierarchy_b = ClassHierarchy::build(&module_b).0;
        index.update_file(Utf8PathBuf::from("b.bt"), &hierarchy_b);

        // Both should be visible in merged hierarchy
        assert!(
            index.hierarchy().has_class("Printable"),
            "Protocol from file A should be visible in merged hierarchy"
        );
        assert!(
            index.hierarchy().has_class("Foo"),
            "Class from file B should be visible in merged hierarchy"
        );
    }

    #[test]
    fn protocol_class_removed_with_file() {
        let mut index = ProjectIndex::new();

        let tokens = lex_with_eof("Protocol define: Printable\n  asString -> String");
        let (module, _) = parse(tokens);
        let mut hierarchy = ClassHierarchy::build(&module).0;
        hierarchy.register_protocol_classes(&module);
        index.update_file(Utf8PathBuf::from("proto.bt"), &hierarchy);
        assert!(index.hierarchy().has_class("Printable"));

        index.remove_file(&Utf8PathBuf::from("proto.bt"));
        assert!(
            !index.hierarchy().has_class("Printable"),
            "Protocol class should be removed when file is removed"
        );
    }

    #[test]
    fn real_class_not_overwritten_by_protocol_cross_file() {
        // If file A defines class Foo and file B defines protocol Foo,
        // the real class should win regardless of indexing order.
        let mut index = ProjectIndex::new();

        // File A: real class
        let tokens_a = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (module_a, _) = parse(tokens_a);
        let hierarchy_a = ClassHierarchy::build(&module_a).0;
        index.update_file(Utf8PathBuf::from("a.bt"), &hierarchy_a);

        // File B: protocol with same name (indexed after)
        let tokens_b = lex_with_eof("Protocol define: Foo\n  baz");
        let (module_b, _) = parse(tokens_b);
        let mut hierarchy_b = ClassHierarchy::build(&module_b).0;
        hierarchy_b.register_protocol_classes(&module_b);
        index.update_file(Utf8PathBuf::from("b.bt"), &hierarchy_b);

        // Real class should still be the active definition
        let class = index.hierarchy().get_class("Foo").unwrap();
        assert_eq!(
            class.superclass.as_deref(),
            Some("Object"),
            "Real class Foo should not be overwritten by protocol Foo from another file"
        );
    }

    // ---- ADR 0108 Phase 8: project-wide alias registry ----

    #[test]
    fn update_file_aliases_no_op_for_alias_less_file_preserves_other_files_aliases() {
        // Perf guard: a file with zero aliases (the common case) must not
        // trigger a registry rebuild that could accidentally disturb
        // aliases tracked for *other* files — and repeatedly calling
        // `update_file_aliases([])` for it (as every keystroke-triggered
        // `SimpleLanguageService::update_file` does) must stay a true no-op.
        let mut index = ProjectIndex::new();

        let alias_tokens = lex_with_eof("type RestartStrategy = #temporary | #transient");
        let (alias_module, _) = parse(alias_tokens);
        let alias_hierarchy = ClassHierarchy::build(&alias_module).0;
        index.update_file(Utf8PathBuf::from("aliases.bt"), &alias_hierarchy);
        index.update_file_aliases(
            Utf8PathBuf::from("aliases.bt"),
            AliasRegistry::extract_alias_infos(&alias_module),
        );
        assert!(index.alias_registry().has_alias("RestartStrategy"));

        // Now repeatedly "edit" an unrelated, alias-less file.
        let plain_tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (plain_module, _) = parse(plain_tokens);
        let plain_hierarchy = ClassHierarchy::build(&plain_module).0;
        for _ in 0..3 {
            index.update_file(Utf8PathBuf::from("foo.bt"), &plain_hierarchy);
            index.update_file_aliases(Utf8PathBuf::from("foo.bt"), Vec::new());
        }

        assert!(
            index.alias_registry().has_alias("RestartStrategy"),
            "an unrelated alias-less file's updates must not disturb other files' aliases"
        );
    }

    #[test]
    fn update_file_aliases_adds_alias_to_merged_registry() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("aliases.bt");

        let tokens = lex_with_eof("type RestartStrategy = #temporary | #transient | #permanent");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file, infos);

        assert!(index.alias_registry().has_alias("RestartStrategy"));
    }

    #[test]
    fn update_file_aliases_replaces_old_aliases() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("aliases.bt");

        let tokens = lex_with_eof("type Foo = Integer");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file.clone(), infos);
        assert!(index.alias_registry().has_alias("Foo"));

        // Re-index the same file with a differently-named alias.
        let tokens = lex_with_eof("type Bar = Symbol");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file, infos);

        assert!(index.alias_registry().has_alias("Bar"));
        assert!(
            !index.alias_registry().has_alias("Foo"),
            "stale alias from the previous version of the file must be dropped"
        );
    }

    /// BT-3946: `update_file_protocols` stamps `ProtocolInfo.package` from the
    /// file's path (shared with aliases/defs), so a dependency's `Comparable`
    /// loses to the stdlib's for a bare type annotation -- the same result
    /// `beamtalk lint` gives -- while the project's own namesake still wins.
    #[test]
    fn update_file_protocols_stamps_package_and_applies_shadow_rule() {
        use beamtalk_core::semantic_analysis::ClassHierarchy;

        let src = "Protocol define: Comparable\n  depOnly -> Boolean\n";
        let infos = || {
            let (module, _) = parse(lex_with_eof(src));
            ProtocolRegistry::extract_protocol_infos(&module)
        };
        let mut index = ProjectIndex::new();
        let dep_file = Utf8PathBuf::from("_build/deps/http/src/Cmp.bt");
        let project_file = Utf8PathBuf::from("src/Own.bt");
        index.update_file_protocols(dep_file.clone(), infos());

        let other = Utf8PathBuf::from("src/Other.bt");
        let from_dep = index.cross_file_protocol_infos_for(&other);
        assert_eq!(from_dep.len(), 1);
        assert_eq!(from_dep[0].package, Some(EcoString::from("http")));

        let current = index.alias_package_for_file(&other).to_string();
        let mut registry = ProtocolRegistry::new();
        let diags = registry.add_pre_loaded_shared(
            from_dep,
            &ClassHierarchy::with_builtins(),
            Some(&current),
        );
        assert!(diags.is_empty(), "{diags:?}");
        assert!(
            registry
                .get("Comparable")
                .is_some_and(|p| p.methods.iter().all(|m| m.selector != "depOnly")),
            "a dependency's Comparable must not win a bare annotation over the stdlib's"
        );

        index.remove_file(&dep_file);
        index.update_file_protocols(project_file, infos());
        let own = index.cross_file_protocol_infos_for(&other);
        assert_eq!(own[0].package, None, "own-package protocols stay unstamped");
    }

    /// BT-4456: `protocol_registry_for` is cached per file — a repeat call
    /// returns the same `Arc` — and any index mutation (here a cross-file
    /// protocol changing) drops the cache so the next call sees it.
    #[test]
    fn protocol_registry_for_is_cached_until_the_index_changes() {
        let parse_module = |src: &str| parse(lex_with_eof(src)).0;
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("src/Own.bt");
        let other = Utf8PathBuf::from("src/Other.bt");
        let module = parse_module("Protocol define: Mine\n  label -> String\n");

        let first = index.protocol_registry_for(&file, &module);
        let second = index.protocol_registry_for(&file, &module);
        assert!(
            Arc::ptr_eq(&first, &second),
            "repeat call must hit the cache"
        );
        assert!(first.has_protocol("Mine"));

        // A different module for the same file (an edit) is not served stale.
        let edited = parse_module("Protocol define: Renamed\n  label -> String\n");
        let after_edit = index.protocol_registry_for(&file, &edited);
        assert!(!Arc::ptr_eq(&first, &after_edit));
        assert!(after_edit.has_protocol("Renamed"));
        assert!(!after_edit.has_protocol("Mine"));

        // A cross-file protocol change invalidates.
        let before = index.protocol_registry_for(&file, &edited);
        assert!(!before.has_protocol("Wire"));
        let wire = parse_module("Protocol define: Wire\n  label -> String\n");
        index.update_file_protocols(other, ProtocolRegistry::extract_protocol_infos(&wire));
        let after = index.protocol_registry_for(&file, &edited);
        assert!(!Arc::ptr_eq(&before, &after));
        assert!(after.has_protocol("Wire"));
    }

    /// BT-4456: every mutator that changes what `protocol_registry_for` reads
    /// (`merged_hierarchy`, `file_protocols`, the stdlib/package
    /// classification) must drop the cache, so removing any one `clear()`
    /// fails here.
    #[test]
    fn every_protocol_registry_input_mutator_invalidates_the_cache() {
        let module = parse(lex_with_eof("Protocol define: Mine\n  label -> String\n")).0;
        let file = Utf8PathBuf::from("src/Own.bt");
        let other = Utf8PathBuf::from("src/Other.bt");
        let hierarchy = ClassHierarchy::with_builtins();
        let mut index = ProjectIndex::new();

        let assert_invalidated =
            |index: &mut ProjectIndex, what: &str, mutate: &dyn Fn(&mut ProjectIndex)| {
                let before = index.protocol_registry_for(&file, &module);
                assert!(
                    Arc::ptr_eq(&before, &index.protocol_registry_for(&file, &module)),
                    "{what}: expected a cache hit before mutating"
                );
                mutate(index);
                assert!(
                    !Arc::ptr_eq(&before, &index.protocol_registry_for(&file, &module)),
                    "{what} must invalidate the protocol registry cache"
                );
            };

        assert_invalidated(&mut index, "update_file", &|i| {
            i.update_file(other.clone(), &hierarchy);
        });
        assert_invalidated(&mut index, "update_file_protocols", &|i| {
            i.update_file_protocols(other.clone(), Vec::new());
        });
        assert_invalidated(&mut index, "remove_file", &|i| i.remove_file(&other));
        assert_invalidated(&mut index, "set_root_packages", &|i| {
            i.set_root_packages(vec![(Utf8PathBuf::from("root"), EcoString::from("pkg"))]);
        });
        assert_invalidated(&mut index, "mark_stdlib_file", &|i| {
            i.mark_stdlib_file(other.clone());
        });
    }

    /// BT-4456: a cloned index starts with an empty cache rather than
    /// sharing the original's entries.
    #[test]
    fn cloned_index_does_not_share_the_protocol_registry_cache() {
        let module = parse(lex_with_eof("Protocol define: Mine\n  label -> String\n")).0;
        let file = Utf8PathBuf::from("src/Own.bt");
        let index = ProjectIndex::new();
        let original = index.protocol_registry_for(&file, &module);
        let cloned = index.clone();
        let from_clone = cloned.protocol_registry_for(&file, &module);
        assert!(!Arc::ptr_eq(&original, &from_clone));
    }

    /// BT-6041: a cached per-file analysis is keyed by [`ProjectIndex::generation`],
    /// so every mutator that can change what a type pass reads must change it —
    /// the same mutators that clear the protocol registry cache, plus the alias
    /// registry rebuild.
    fn generation_after(mutate: impl FnOnce(&mut ProjectIndex)) -> (u64, u64) {
        let mut index = ProjectIndex::new();
        let before = index.generation();
        mutate(&mut index);
        (before, index.generation())
    }

    #[test]
    fn update_file_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            let hierarchy = ClassHierarchy::build(
                &parse(lex_with_eof(
                    "Object subclass: A
",
                ))
                .0,
            )
            .0;
            index.update_file(Utf8PathBuf::from("src/A.bt"), &hierarchy);
        });
        assert_ne!(before, after);
    }

    #[test]
    fn update_file_aliases_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            let infos =
                AliasRegistry::extract_alias_infos(&parse(lex_with_eof("type Id = Integer\n")).0);
            index.update_file_aliases(Utf8PathBuf::from("src/A.bt"), infos);
        });
        assert_ne!(before, after);
    }

    #[test]
    fn update_file_protocols_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            index.update_file_protocols(Utf8PathBuf::from("src/A.bt"), Vec::new());
        });
        // The mutator clears the protocol cache unconditionally, so it moves
        // the generation unconditionally too.
        assert_ne!(before, after);
    }

    #[test]
    fn remove_file_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            index.remove_file(&Utf8PathBuf::from("src/A.bt"));
        });
        assert_ne!(before, after);
    }

    #[test]
    fn set_root_packages_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            index.set_root_packages(vec![(Utf8PathBuf::from("."), "app".into())]);
        });
        assert_ne!(before, after);
    }

    #[test]
    fn mark_stdlib_file_changes_the_generation() {
        let (before, after) = generation_after(|index| {
            index.mark_stdlib_file(Utf8PathBuf::from("stdlib/src/A.bt"));
        });
        assert_ne!(before, after);
    }

    #[test]
    fn reads_and_clones_keep_the_generation() {
        let mut index = ProjectIndex::new();
        index.set_root_packages(vec![(Utf8PathBuf::from("."), "app".into())]);
        let generation = index.generation();
        let _ = index.protocol_registry_for(
            &Utf8PathBuf::from("src/A.bt"),
            &parse(lex_with_eof("x := 1\n")).0,
        );
        assert_eq!(index.generation(), generation);
        assert_eq!(index.clone().generation(), generation);
    }

    /// BT-4456: the alias registry handed to the type pass is the index's own
    /// `Arc`, not a copy, and a rebuild replaces it.
    #[test]
    fn alias_registry_arc_is_shared_and_replaced_on_rebuild() {
        let mut index = ProjectIndex::new();
        assert!(Arc::ptr_eq(
            index.alias_registry_arc(),
            index.alias_registry_arc()
        ));
        let before = Arc::clone(index.alias_registry_arc());
        let (module, _) = parse(lex_with_eof("type Id = Integer\n"));
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(Utf8PathBuf::from("src/A.bt"), infos);
        assert!(!Arc::ptr_eq(&before, index.alias_registry_arc()));
        assert!(!before.has_alias("Id"), "an earlier snapshot is unchanged");
    }

    /// `update_file_aliases` must stamp `AliasInfo.package` from the
    /// file's own path — a dependency file (under `_build/deps/<name>/src/`)
    /// gets `<name>`, a same-project file gets the same-project marker.
    /// `AliasRegistry::add_pre_loaded`'s seeding-boundary exclusion (ADR 0108
    /// Phase 5) has nothing to filter on without this.
    #[test]
    fn update_file_aliases_stamps_package_from_file_path() {
        let mut index = ProjectIndex::new();
        let dep_file = Utf8PathBuf::from("_build/deps/http/src/Types.bt");
        let project_file = Utf8PathBuf::from("src/Types.bt");

        let tokens = lex_with_eof("type Foo = Integer");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(dep_file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(dep_file.clone(), infos);

        let dep_infos = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            dep_infos.iter().find(|i| i.name == "Foo").unwrap().package,
            Some(EcoString::from("http")),
            "a dependency file's alias should be stamped with its directory-derived package name"
        );

        index.remove_file(&dep_file);
        let tokens = lex_with_eof("type Foo = Integer");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(project_file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(project_file, infos);

        let project_infos = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            project_infos
                .iter()
                .find(|i| i.name == "Foo")
                .unwrap()
                .package,
            Some(EcoString::from(CURRENT_PROJECT_PACKAGE_MARKER)),
            "a same-project file's alias should be stamped with the same-project marker"
        );
    }

    /// Review-bot finding on PR #3086: `update_file_aliases` used to call
    /// path-only `package_for_alias_stamping` directly instead of
    /// `Self::alias_package_for_file` (which checks `is_stdlib_file` first).
    /// A stdlib file re-opened through the LSP's normal `update_file`/
    /// `update_file_aliases` flow (e.g. via go-to-definition navigating into
    /// a stdlib source) would overwrite `with_stdlib`'s `STDLIB_PACKAGE_MARKER`
    /// stamp with `CURRENT_PROJECT_PACKAGE_MARKER`, leaking the stdlib file's
    /// `internal` aliases into the project-wide merged view and — for the
    /// stdlib file's own diagnostics, whose `current_package` comes from
    /// `alias_package_for_file` and still says `stdlib` — excluding its own
    /// aliases as if they belonged to a different package.
    #[test]
    fn update_file_aliases_reopen_preserves_stdlib_package_stamp() {
        let stdlib_file = Utf8PathBuf::from("stdlib/Direction.bt");
        let (mut index, _) = ProjectIndex::with_stdlib(&[(
            stdlib_file.clone(),
            "internal type Direction = #north | #south".to_string(),
        )]);
        assert!(index.is_stdlib_file(&stdlib_file));

        // Simulate the LSP re-indexing the same stdlib file after a
        // `textDocument/didOpen` (e.g. the user navigated to it via
        // go-to-definition) — this goes through the same `update_file`/
        // `update_file_aliases` pair as any project file.
        let tokens = lex_with_eof("internal type Direction = #north | #south");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(stdlib_file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(stdlib_file.clone(), infos);

        let reindexed = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            reindexed
                .iter()
                .find(|i| i.name == "Direction")
                .unwrap()
                .package,
            Some(EcoString::from(STDLIB_PACKAGE_MARKER)),
            "re-opening a stdlib file must keep its alias stamped `stdlib`, \
             not fall back to the same-project marker"
        );
    }

    /// The real running LSP never calls `with_stdlib` — it preloads
    /// every workspace file (user and stdlib alike) through `update_file`/
    /// `update_file_aliases`, the same path `beamtalk-lsp`'s
    /// `preload_workspace_source_files` calls `mark_stdlib_file` before,
    /// for stdlib files specifically. Without that call, `is_stdlib_file`
    /// would return `false` and a stdlib `internal` alias would be stamped
    /// the same-project marker instead of `STDLIB_PACKAGE_MARKER`.
    #[test]
    fn mark_stdlib_file_then_update_file_stamps_stdlib_package() {
        let mut index = ProjectIndex::new();
        let stdlib_file = Utf8PathBuf::from("stdlib/Direction.bt");

        // Mirrors `beamtalk-lsp`'s preload loop: mark stdlib membership
        // first, then run the same update_file/update_file_aliases pair
        // every preloaded file (user or stdlib) goes through.
        index.mark_stdlib_file(stdlib_file.clone());
        assert!(index.is_stdlib_file(&stdlib_file));

        let tokens = lex_with_eof("internal type Direction = #north | #south");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(stdlib_file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(stdlib_file, infos);

        let seen = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            seen.iter().find(|i| i.name == "Direction").unwrap().package,
            Some(EcoString::from(STDLIB_PACKAGE_MARKER)),
            "a stdlib file marked via mark_stdlib_file must have its aliases \
             stamped STDLIB_PACKAGE_MARKER, not the same-project marker"
        );
    }

    /// A stdlib file indexed *before* `mark_stdlib_file` (a
    /// `didOpen` racing the LSP's `initialized()` preload) must still end up
    /// with the stdlib package stamp — `mark_stdlib_file` re-stamps
    /// already-tracked aliases instead of relying on call order.
    #[test]
    fn update_file_aliases_then_mark_stdlib_file_restamps_stdlib_package() {
        let mut index = ProjectIndex::new();
        let stdlib_file = Utf8PathBuf::from("stdlib/Direction.bt");

        // Reversed order vs `mark_stdlib_file_then_update_file_stamps_stdlib_package`:
        // the file is indexed first, so its aliases initially get the
        // same-project fallback marker.
        let tokens = lex_with_eof("internal type Direction = #north | #south");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(stdlib_file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(stdlib_file.clone(), infos);

        index.mark_stdlib_file(stdlib_file);

        let seen = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            seen.iter().find(|i| i.name == "Direction").unwrap().package,
            Some(EcoString::from(STDLIB_PACKAGE_MARKER)),
            "mark_stdlib_file must re-stamp aliases indexed before it ran, \
             not leave the same-project marker in place until the next edit"
        );
    }

    /// A file indexed *before* `set_root_packages` (a `didOpen`
    /// racing the LSP's `initialized()` sequence) must still end up stamped
    /// with its root's real package name — `set_root_packages` re-stamps
    /// already-tracked aliases instead of relying on call order.
    #[test]
    fn update_file_aliases_then_set_root_packages_restamps_real_package() {
        let mut index = ProjectIndex::new();
        let root = Utf8PathBuf::from("/workspace/a");
        let file = root.join("Foo.bt");

        let tokens = lex_with_eof("internal type Foo = Integer");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file.clone(), infos);

        // Indexed before any root is known — fallback marker for now.
        let seen = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            seen.iter().find(|i| i.name == "Foo").unwrap().package,
            Some(EcoString::from(CURRENT_PROJECT_PACKAGE_MARKER)),
        );

        index.set_root_packages(vec![(root, EcoString::from("pkg_a"))]);

        let seen = index.cross_file_alias_infos_for(&Utf8PathBuf::from("elsewhere.bt"));
        assert_eq!(
            seen.iter().find(|i| i.name == "Foo").unwrap().package,
            Some(EcoString::from("pkg_a")),
            "set_root_packages must re-stamp aliases indexed before it ran, \
             not leave the fallback marker in place until the next edit"
        );
    }

    /// Two sibling workspace roots, each a genuinely different real
    /// package, must not share the fixed same-project marker — each file's
    /// alias should be stamped with its own root's real package name.
    #[test]
    fn set_root_packages_gives_sibling_roots_distinct_alias_package_stamps() {
        let mut index = ProjectIndex::new();
        let root_a = Utf8PathBuf::from("/workspace/a");
        let root_b = Utf8PathBuf::from("/workspace/b");
        index.set_root_packages(vec![
            (root_a.clone(), EcoString::from("pkg_a")),
            (root_b.clone(), EcoString::from("pkg_b")),
        ]);

        let file_a = root_a.join("Foo.bt");
        let file_b = root_b.join("Foo.bt");

        let tokens = lex_with_eof("internal type Foo = Integer");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file_a.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file_a.clone(), infos);

        let tokens = lex_with_eof("internal type Foo = String");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file_b.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file_b.clone(), infos);

        assert_eq!(
            index.alias_package_for_file(&file_a),
            EcoString::from("pkg_a"),
            "root a's file must be stamped with root a's real package name"
        );
        assert_eq!(
            index.alias_package_for_file(&file_b),
            EcoString::from("pkg_b"),
            "root b's file must be stamped with root b's real package name, \
             not root a's or the shared same-project marker"
        );
    }

    /// A file under no registered root (e.g. a REPL/script file, or
    /// a workspace with no `[package] name`) must keep falling back to
    /// `CURRENT_PROJECT_PACKAGE_MARKER` — registering roots for *other*
    /// workspaces must not regress this case.
    #[test]
    fn set_root_packages_file_outside_any_root_keeps_same_project_marker() {
        let mut index = ProjectIndex::new();
        index.set_root_packages(vec![(
            Utf8PathBuf::from("/workspace/a"),
            EcoString::from("pkg_a"),
        )]);

        let unrooted_file = Utf8PathBuf::from("/elsewhere/Scratch.bt");
        assert_eq!(
            index.alias_package_for_file(&unrooted_file),
            EcoString::from(CURRENT_PROJECT_PACKAGE_MARKER)
        );
    }

    /// Opening a legitimate
    /// `stubs/lists.bt` directly in an editor must not diagnose its
    /// `declare native:` blocks as errors — `is_stub_file` derives that from
    /// the same root-containment check `alias_package_for_file` uses, not a
    /// tracked-membership set (stub files are never preloaded, see
    /// `is_stub_file`'s doc).
    #[test]
    fn is_stub_file_true_for_file_under_a_root_stubs_dir() {
        let mut index = ProjectIndex::new();
        let root = Utf8PathBuf::from("/workspace/a");
        index.set_root_packages(vec![(root.clone(), EcoString::from("pkg_a"))]);

        let stub_file = root.join("stubs").join("lists.bt");
        let src_file = root.join("src").join("Foo.bt");

        assert!(index.is_stub_file(&stub_file));
        assert!(!index.is_stub_file(&src_file));
    }

    /// A file under no registered root (REPL/script, or before `beamtalk-lsp`
    /// has registered the workspace's roots yet) must not be misclassified
    /// as a stub file just because it happens to have "stubs" in its path
    /// outside any known root's `stubs/` directory.
    #[test]
    fn is_stub_file_false_for_unrooted_file() {
        let index = ProjectIndex::new();
        let unrooted_file = Utf8PathBuf::from("/elsewhere/stubs/lists.bt");
        assert!(!index.is_stub_file(&unrooted_file));
    }

    #[test]
    fn remove_file_drops_its_aliases() {
        let mut index = ProjectIndex::new();
        let file = Utf8PathBuf::from("aliases.bt");

        let tokens = lex_with_eof("type RestartStrategy = #temporary | #transient | #permanent");
        let (module, _) = parse(tokens);
        let hierarchy = ClassHierarchy::build(&module).0;
        index.update_file(file.clone(), &hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&module);
        index.update_file_aliases(file.clone(), infos);
        assert!(index.alias_registry().has_alias("RestartStrategy"));

        index.remove_file(&file);
        assert!(!index.alias_registry().has_alias("RestartStrategy"));
    }

    #[test]
    fn alias_colliding_with_cross_file_class_is_not_registered() {
        // Mirrors `AliasRegistry::add_pre_loaded`'s collision check — a
        // cross-file alias whose name collides with a real class must be
        // excluded from the merged registry entirely (the class wins the
        // namespace, per ADR 0108).
        let mut index = ProjectIndex::new();

        let class_tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (class_module, _) = parse(class_tokens);
        let class_hierarchy = ClassHierarchy::build(&class_module).0;
        index.update_file(Utf8PathBuf::from("foo.bt"), &class_hierarchy);

        let alias_tokens = lex_with_eof("type Foo = Integer");
        let (alias_module, _) = parse(alias_tokens);
        let alias_hierarchy = ClassHierarchy::build(&alias_module).0;
        index.update_file(Utf8PathBuf::from("alias_foo.bt"), &alias_hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&alias_module);
        index.update_file_aliases(Utf8PathBuf::from("alias_foo.bt"), infos);

        assert!(
            !index.alias_registry().has_alias("Foo"),
            "alias colliding with a real class must not be registered"
        );
    }

    #[test]
    fn alias_evicted_when_a_later_alias_less_file_defines_a_colliding_class() {
        // Adversarial-review regression: the collision test above only
        // covers the *alias* file's own `update_file`/`update_file_aliases`
        // call triggering the collision check. This pins the other
        // direction — a plain class-only file (`update_file` with no
        // `update_file_aliases` call at all, the common shape for the vast
        // majority of files in a project) must *also* evict an
        // already-registered alias it collides with, not just leave the
        // stale (invalid) alias sitting in the merged registry until some
        // unrelated alias-file edit happens to trigger a rebuild.
        let mut index = ProjectIndex::new();

        // File A: alias `Foo` registers cleanly (no collision yet).
        let alias_tokens = lex_with_eof("type Foo = Integer");
        let (alias_module, _) = parse(alias_tokens);
        let alias_hierarchy = ClassHierarchy::build(&alias_module).0;
        index.update_file(Utf8PathBuf::from("alias_foo.bt"), &alias_hierarchy);
        let infos = AliasRegistry::extract_alias_infos(&alias_module);
        index.update_file_aliases(Utf8PathBuf::from("alias_foo.bt"), infos);
        assert!(index.alias_registry().has_alias("Foo"));

        // File B: a plain class-only file (never calls `update_file_aliases`
        // at all) later defines a colliding class `Foo`.
        let class_tokens = lex_with_eof("Object subclass: Foo\n  bar => 1");
        let (class_module, _) = parse(class_tokens);
        let class_hierarchy = ClassHierarchy::build(&class_module).0;
        index.update_file(Utf8PathBuf::from("foo.bt"), &class_hierarchy);

        assert!(
            !index.alias_registry().has_alias("Foo"),
            "a colliding class defined in an alias-less file's update_file call must evict \
             the already-registered alias, not leave it stale"
        );

        // Removing the colliding class (file B) must let the alias
        // re-register — the inverse direction, exercised via `remove_file`.
        index.remove_file(&Utf8PathBuf::from("foo.bt"));
        assert!(
            index.alias_registry().has_alias("Foo"),
            "removing the colliding class should let the previously-shadowed alias \
             re-register"
        );
    }
}
