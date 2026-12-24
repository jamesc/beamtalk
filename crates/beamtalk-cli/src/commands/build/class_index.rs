// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Pass 1: class-to-module index construction, dependency-index merging, and
//! cross-file protocol/alias collection.

use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::Result;
use std::collections::{HashMap, HashSet};
use std::fs;
use tracing::{debug, warn};

use super::environment::{BuildEnvironment, DependencyContext, package_identity};
use super::package_inputs::DependencyInputs;

/// Cached AST from Pass 1 — holds the source text, parsed `Module`, and any
/// parse diagnostics so Pass 2 can skip re-reading and re-parsing the same file.
#[derive(Debug)]
pub(crate) struct CachedAst {
    pub(crate) source: String,
    pub(crate) module: beamtalk_core::ast::Module,
    pub(crate) diagnostics: Vec<beamtalk_core::source_analysis::Diagnostic>,
}

/// Results from Pass 1: class index building and dependency merging.
pub(crate) struct ClassIndexResult {
    /// Merged class-to-module index (source + dependency classes).
    pub(crate) class_module_index: HashMap<String, String>,
    /// Class-to-superclass index.
    pub(crate) class_superclass_index: HashMap<String, String>,
    /// Unified collection of all `ClassInfo` from source and dependency classes.
    pub(crate) all_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    /// The project's own classes, trait-flattened — the leading entries of
    /// `all_class_infos`, without any dependency's. What the root package's
    /// `class_corpus.json` and `.app` file list; each dependency's classes are
    /// listed by its own corpus under `_build/deps/` (BT-4387).
    pub(crate) own_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    /// Type alias declarations (`type Name = ...`) collected from
    /// every project source file, for cross-file/package alias resolution
    /// during Pass 2. See `collect_project_alias_infos`'s doc for why this
    /// is a plain full scan rather than threaded through the incremental
    /// Pass 1 cache the way `all_class_infos` is.
    ///
    /// Merged with dependency-exported alias infos
    /// (`ResolvedDependency.alias_infos`), so cross-package aliases (e.g.
    /// stdlib's `JsonValue`) resolve the same way cross-package classes do.
    pub(crate) all_alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Unified collection of all `ProtocolInfo` from same-package
    /// cross-file protocol definitions and dependency-exported protocols,
    /// mirroring `all_alias_infos`/`all_class_infos`. Protocols have no
    /// `internal` modifier at the AST level, so every declared protocol
    /// project-wide (and every dependency's) is included unconditionally.
    pub(crate) all_protocol_infos:
        Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    /// Full ASTs of protocols
    /// from same-package cross-file
    /// declarations and dependency packages (ADR 0127 §10a; BT-3591) — the
    /// trait-flattening counterpart to `all_protocol_infos`. Feeds
    /// `ClassHierarchyContext::pre_loaded_protocol_defs` so a cross-file or
    /// cross-package `uses:` flattens instead of reporting "unknown
    /// protocol".
    pub(crate) all_protocol_defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    /// Source identity (file path + text, declaring package) of each
    /// carried protocol in `all_protocol_defs`, project and
    /// dependency alike (ADR 0127 §3; BT-3625, BT-3663) — so a flattened
    /// dependency method maps its lines to the dependency's own file.
    pub(crate) all_protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
    /// Dependency registry for cross-package collision detection.
    pub(crate) dep_registry: beamtalk_core::semantic_analysis::DependencyRegistry,
    /// Cached ASTs from incremental Pass 1, keyed by source file path.
    pub(crate) cached_asts: HashMap<Utf8PathBuf, CachedAst>,
    /// Whether the manifest changed, forcing Pass 2 recompilation.
    pub(crate) force_pass2: bool,
    /// Content hash of every Pass-1-scanned source file, keyed by path
    /// string — empty for manifest-less builds, where Pass 1 never
    /// runs. Reused by `detect_changes` (Pass 2) so it doesn't re-hash a file
    /// whose content Pass 1 already hashed this same build.
    pub(crate) source_hashes: HashMap<String, String>,
    /// Every class's `uses:` protocol names, keyed by the declaring file
    /// (ADR 0127 §10a; BT-3591) — covers every source file Pass 1 knows
    /// about, not just the ones re-scanned this build (see
    /// `IncrementalPass1Result.file_protocol_uses`). Empty for
    /// manifest-less builds, same as `cached_asts`.
    pub(crate) file_protocol_uses: HashMap<Utf8PathBuf, Vec<ecow::EcoString>>,
    /// Hash of the cross-file analysis surface — every pre-loaded class
    /// (trait provisions flattened in), protocol and alias, project and
    /// dependency alike (`util::analysis_surface_hash`; BT-3674, BT-4336).
    /// `detect_changes` folds it into every file's cache key so an unchanged
    /// file is re-checked when a signature it may type-check against
    /// changes. Empty for manifest-less builds.
    pub(crate) analysis_surface_hash: String,
    /// Per-name hashes of that same surface (BT-4690), so a file whose last
    /// build recorded what it consulted keys on that slice only. `None` for
    /// manifest-less builds and when the surface could not be serialised.
    pub(crate) surface_keys: Option<super::surface_key::SurfaceKeys>,
}

/// Phase 5-6: Build the class index (Pass 1) and merge dependency indexes.
///
/// Computes module names for all source files, builds the class-to-module and
/// class-to-superclass indexes, merges dependency class indexes, and validates
/// stdlib reservation violations and project-vs-dependency class name clashes
/// (BT-5786).
#[allow(clippy::too_many_lines)] // linear merge pipeline (source + N deps); the surface-hash step is split out
pub(crate) fn build_class_index(
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    options: &beamtalk_core::CompilerOptions,
    force: bool,
) -> Result<ClassIndexResult> {
    let pkg_manifest = build_env.pkg_manifest();

    // Pass 1: compute module names and build the class → module index.
    // This allows later files to resolve cross-file class references (including
    // classes in package subdirectories) during code generation.
    // Use incremental cache to skip unchanged files in Pass 1.
    let manifest_path = if pkg_manifest.is_some() {
        let p = build_env.project_root.join("beamtalk.toml");
        if p.exists() { Some(p) } else { None }
    } else {
        None
    };
    let (
        mut class_module_index,
        class_superclass_index,
        source_class_infos,
        cached_asts,
        force_pass2,
        source_hashes,
        file_protocol_uses,
    ) = if let Some(pkg) = pkg_manifest {
        let result = crate::commands::build_cache::incremental_build_class_module_index(
            &build_env.source_files,
            build_env.source_root.as_deref(),
            &pkg.name,
            &build_env.build_dir,
            manifest_path.as_deref(),
            force,
        )?;
        // If the manifest changed, force Pass 2 recompilation too —
        // .bt files may be unchanged but semantics depend on the manifest.
        (
            result.class_module_index,
            result.class_superclass_index,
            result.all_class_infos,
            result.cached_asts,
            result.manifest_invalidated,
            result.source_hashes,
            result.file_protocol_uses,
        )
    } else {
        (
            HashMap::new(),
            HashMap::new(),
            Vec::new(),
            HashMap::new(),
            false,
            HashMap::new(),
            HashMap::new(),
        )
    };

    // The project's own classes only, before dependencies' are merged in:
    // the winner of a class declared in several project files (BT-3679).
    let project_class_module_index = class_module_index.clone();

    // ADR 0070: Merge dependency class indexes into the main package's indexes
    // so cross-package class references resolve during compilation.
    // Also build a DependencyRegistry for collision detection (Phase 3).
    // Track direct vs transitive dependencies for W0302 warnings.
    let dep_registry = dependency_registry_for(&dep_ctx.resolved_deps);

    // What the dependencies export (shared with `beamtalk test`'s per-package
    // inputs, `PackageCompileInputs::for_package`), merged with the
    // source-side infos via the collect_all_* helpers.
    let DependencyInputs {
        class_modules: dep_class_modules,
        class_infos: dep_class_infos,
        protocol_infos: dep_protocol_infos,
        protocol_defs: dep_protocol_defs,
        protocol_sources: dep_protocol_sources,
        alias_infos: dep_alias_infos,
    } = DependencyInputs::from_resolved(&dep_ctx.resolved_deps);
    for (class_name, module_name) in dep_class_modules {
        debug!(
            class = %class_name,
            module = %module_name,
            "Adding dependency class to index"
        );
        // BT-5074: first wins, project first. `collect_all_class_infos`
        // below lists the project's infos before the dependencies', so the
        // index and the infos agree on which same-named class is seen first.
        // In a package build a project/dependency clash is then rejected
        // outright (`check_project_dependency_collisions`, BT-5786).
        class_module_index.entry(class_name).or_insert(module_name);
    }

    // Single unified collection of all ClassInfo from all sources.
    // To add a new .bt source location, add its ClassInfo slice here.
    // The project's own classes come first (`own_class_count` of them).
    let own_class_count = source_class_infos.len();
    let mut all_class_infos = collect_all_class_infos(&[&source_class_infos, &dep_class_infos]);

    // ADR 0070 Section 3 (BT-5800): every class-name clash in the resolved
    // graph is an eager error — stdlib reservation, a project class named like
    // a dependency's, and two packages of the graph defining one name — all
    // collected before the build fails.
    // BT-5890: stdlib protocol names are reserved too, so a dependency that
    // only declares protocols still needs the pass.
    reject_project_class_clashes(build_env, dep_ctx, &project_class_module_index, options)?;

    // Same-package cross-file protocol and type-alias
    // resolution, merged with dependency-exported protocols/aliases. Only
    // runs for package builds (matching `pre_loaded_classes`'s existing
    // scope) — a manifest-less directory/single-file build has no package
    // boundary and keeps today's same-file-only resolution.
    //
    // `--stdlib-mode` is the exception (see `package_identity`).
    // `beamtalk build --stdlib-mode <dir>` — what `just dialyzer-specs` runs,
    // over a flat copy of `stdlib/src/*.bt` in a bare temp dir — has no
    // manifest but *is* one coherent package. Without it, `field: restart ::
    // RestartStrategy = #temporary` in `supervision_spec.bt` couldn't see
    // `type RestartStrategy = ...` declared over in `actor.bt`, and
    // `check_state_defaults` reported a false "declared as RestartStrategy,
    // default is #temporary" mismatch against the unexpanded alias name.
    // `just build-stdlib` never hits this: `build_stdlib.rs` seeds its own
    // `pre_loaded_aliases` from a live same-run pre-pass. There are
    // no dependencies to merge in stdlib mode, so the dep-side vectors are
    // empty and the merge helpers are pass-throughs.
    //
    // Protocols and aliases are extracted together in one uncached scan
    // (`collect_project_protocol_and_alias_infos`) rather than two separate
    // ones — a build review finding: scanning the project source set twice
    // here, on top of `build_class_module_index`'s own (incrementally
    // cached) scan for classes, was doing up to three full parses of every
    // file per build.
    let (all_protocol_infos, all_protocol_defs, all_alias_infos, all_protocol_sources) =
        match package_identity(pkg_manifest, options.stdlib_mode) {
            Some(name) => {
                let scan = collect_project_protocol_and_alias_infos(&build_env.source_files, name);
                (
                    collect_all_protocol_infos(&[&scan.protocol_infos, &dep_protocol_infos]),
                    [scan.protocol_defs, dep_protocol_defs].concat(),
                    collect_all_alias_infos(&[&scan.alias_infos, &dep_alias_infos]),
                    // Project sources first, then the dependencies' — the
                    // same first-wins precedence `analyse_full` and
                    // `ProtocolRegistry::add_pre_loaded` give the protocols
                    // themselves (BT-3665).
                    {
                        let mut sources = scan.protocol_sources;
                        for (name, src) in dep_protocol_sources {
                            sources.entry(name).or_insert(src);
                        }
                        sources
                    },
                )
            }
            None => (
                Vec::new(),
                Vec::new(),
                Vec::new(),
                beamtalk_core::semantic_analysis::ProtocolSourceMap::new(),
            ),
        };

    // Pass 1's per-file `ClassInfo` (incrementally cached) holds only each
    // class's own body. A class that `uses:` a trait from another file must
    // reach every other file's analysis with the trait's provided methods
    // flattened in, as codegen flattens them (BT-3668). Only manifest builds
    // have Pass 1 infos (and `file_protocol_uses`) to rewrite; a manifest-less
    // build — including `--stdlib-mode` — is a no-op here.
    let mut analysis_surface_hash = String::new();
    let mut surface_keys = None;
    if let Some(pkg) = package_identity(pkg_manifest, options.stdlib_mode) {
        flatten_trait_user_class_infos(
            &mut all_class_infos,
            &file_protocol_uses,
            &cached_asts,
            &all_protocol_defs,
            &project_class_module_index,
            build_env.source_root.as_deref(),
            pkg,
        );
        (analysis_surface_hash, surface_keys) = analysis_surface(&SurfaceInputs {
            class_infos: &all_class_infos,
            protocol_infos: &all_protocol_infos,
            alias_infos: &all_alias_infos,
            class_superclass_index: &class_superclass_index,
            class_module_index: &class_module_index,
        });
    }

    // Taken after trait flattening, which rewrites only project classes'
    // entries in place, so the own prefix carries the flattened provisions.
    let own_class_infos = all_class_infos[..own_class_count].to_vec();

    Ok(ClassIndexResult {
        class_module_index,
        class_superclass_index,
        all_class_infos,
        own_class_infos,
        all_alias_infos,
        all_protocol_infos,
        all_protocol_defs,
        all_protocol_sources,
        dep_registry,
        cached_asts,
        force_pass2,
        source_hashes,
        file_protocol_uses,
        analysis_surface_hash,
        surface_keys,
    })
}

/// The cross-file context Pass 2 hands `analyse_full`, for hashing.
pub(crate) struct SurfaceInputs<'a> {
    pub(crate) class_infos: &'a [beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo],
    pub(crate) protocol_infos:
        &'a [beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo],
    pub(crate) alias_infos: &'a [beamtalk_core::semantic_analysis::AliasInfo],
    pub(crate) class_superclass_index: &'a HashMap<String, String>,
    pub(crate) class_module_index: &'a HashMap<String, String>,
}

/// The analysis-surface hash and per-name surface keys for a package build,
/// computed after trait flattening.
pub(crate) fn analysis_surface(
    inputs: &SurfaceInputs<'_>,
) -> (String, Option<super::surface_key::SurfaceKeys>) {
    // BT-4336: hashed after flattening, over the cross-file context Pass 2
    // hands `analyse_full` (pre-loaded classes, protocols and aliases; the
    // project-known Erlang modules are folded in by `execute_build_passes`),
    // so any cross-file signature change re-checks every file instead of
    // replaying stale diagnostics.
    let analysis_surface_hash = crate::commands::util::analysis_surface_hash(
        inputs.class_infos,
        inputs.protocol_infos,
        inputs.alias_infos,
    );
    let surface_keys = if analysis_surface_hash.is_empty() {
        None
    } else {
        super::surface_key::SurfaceKeys::build(
            inputs.class_infos,
            inputs.protocol_infos,
            inputs.alias_infos,
            inputs.class_superclass_index,
            inputs.class_module_index,
        )
    };
    (analysis_surface_hash, surface_keys)
}

/// Replaces, in `all_class_infos`, the `ClassInfo` of every class declared in a
/// project file that has `uses:` lines with one that includes the flattened
/// trait provisions (BT-3668).
///
/// `file_protocol_uses` (Pass 1) names the files with `uses:` lines, so only
/// those are re-parsed; the flattening itself is
/// [`beamtalk_core::semantic_analysis::trait_expansion::extract_flattened_class_infos`],
/// the same pass analysis and codegen run. Entries are matched by class name
/// within `pkg_name`, leaving a same-named dependency class alone.
///
/// `project_class_module_index` is Pass 1's class-to-module index of the
/// project's own classes: a class it maps to another file's module is
/// `shadowed` there, so this file's provisions are not written into the slot
/// of the class that wins (BT-3679).
pub(crate) fn flatten_trait_user_class_infos(
    all_class_infos: &mut [beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo],
    file_protocol_uses: &HashMap<Utf8PathBuf, Vec<ecow::EcoString>>,
    cached_asts: &HashMap<Utf8PathBuf, CachedAst>,
    protocol_defs: &[beamtalk_core::ast::ProtocolDefinition],
    project_class_module_index: &HashMap<String, String>,
    source_root: Option<&Utf8Path>,
    pkg_name: &str,
) {
    let mut user_files: Vec<&Utf8PathBuf> = file_protocol_uses
        .iter()
        .filter(|(_, uses)| !uses.is_empty())
        .map(|(file, _)| file)
        .collect();
    user_files.sort();
    // Pass 1 already parsed every changed file; only a cache-fresh file has no
    // `cached_asts` entry and is re-read here.
    let mut reparsed: HashMap<&Utf8PathBuf, beamtalk_core::ast::Module> = HashMap::new();
    for file in &user_files {
        if cached_asts.contains_key(*file) {
            continue;
        }
        match fs::read_to_string(file) {
            Ok(source) => {
                let mut module = beamtalk_core::source_analysis::parse(
                    beamtalk_core::source_analysis::lex_with_eof(&source),
                )
                .0;
                let _ = beamtalk_core::compilation::fold_same_file_extensions(&mut module);
                reparsed.insert(file, module);
            }
            Err(e) => warn!(
                file = %file,
                error = %e,
                "Cannot read source file to flatten trait provisions; typed calls to its provided methods may report does-not-understand"
            ),
        }
    }
    // One pass in sorted path order whatever the cache state, so an
    // incremental build flattens a class duplicated across files exactly as a
    // clean one does.
    let user_modules: Vec<(&beamtalk_core::ast::Module, HashSet<ecow::EcoString>)> = user_files
        .iter()
        .filter_map(|f| {
            let module = cached_asts
                .get(*f)
                .map(|c| &c.module)
                .or_else(|| reparsed.get(*f))?;
            let module_name = match super::sources::package_module_name(f, source_root, pkg_name) {
                Ok(name) => name,
                Err(e) => {
                    warn!(
                        file = %f,
                        error = %e,
                        "Cannot derive module name to flatten trait provisions; typed calls to its provided methods may report does-not-understand"
                    );
                    return None;
                }
            };
            let shadowed = module
                .classes
                .iter()
                .filter(|c| {
                    project_class_module_index
                        .get(c.name.name.as_str())
                        .is_some_and(|winner| *winner != module_name)
                })
                .map(|c| c.name.name.clone())
                .collect();
            Some((module, shadowed))
        })
        .collect();
    let modules = user_modules.iter().map(|(module, shadowed)| {
        beamtalk_core::semantic_analysis::trait_expansion::TraitUserModule { module, shadowed }
    });
    // The replaced classes' names are not needed here: the analysis
    // surface hash covers every class (BT-4336).
    let _replaced =
        beamtalk_core::semantic_analysis::trait_expansion::flatten_trait_user_class_infos(
            all_class_infos,
            modules,
            protocol_defs.iter().cloned(),
            Some(pkg_name),
        );
}

/// Collects `cached_asts`' trait users and carried protocols (in
/// sorted-path order) for [`flatten_trait_user_class_infos`] (BT-3673).
/// `dependency` names the dependency the files belong to, whose protocols are
/// stamped with it (BT-3684); `None` for the package being compiled.
pub(crate) fn package_trait_users(
    cached_asts: &HashMap<Utf8PathBuf, CachedAst>,
    dependency: Option<&str>,
) -> beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector {
    let mut files: Vec<&Utf8PathBuf> = cached_asts.keys().collect();
    files.sort();
    let mut trait_users = dependency.map_or_else(
        beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector::default,
        beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector::for_package,
    );
    for file in files {
        trait_users.add(&cached_asts[file].module);
    }
    trait_users
}

/// Flattens cross-file trait provisions (BT-3673) into the `ClassInfo`s
/// [`build_class_module_index`] returned for a whole package, using the
/// carried protocols of that package's own `cached_asts` followed
/// by `extra_protocol_defs` (e.g. its dependencies', first definition wins).
///
/// For callers that index every file of a package in one non-incremental
/// call (`beamtalk test`'s `src/` index, path dependencies); `build`'s
/// incremental Pass 1 uses [`flatten_trait_user_class_infos`] instead.
pub(crate) fn flatten_package_class_infos(
    class_infos: &mut [beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo],
    cached_asts: &HashMap<Utf8PathBuf, CachedAst>,
    extra_protocol_defs: impl IntoIterator<Item = beamtalk_core::ast::ProtocolDefinition>,
    pkg_name: &str,
) {
    package_trait_users(cached_asts, None).flatten(
        class_infos,
        extra_protocol_defs,
        Some(pkg_name),
    );
}

/// The [`DependencyRegistry`](beamtalk_core::semantic_analysis::DependencyRegistry)
/// of `deps`' exported classes, with each one's transitivity metadata.
pub(crate) fn dependency_registry_for(
    deps: &[crate::commands::deps::path::ResolvedDependency],
) -> beamtalk_core::semantic_analysis::DependencyRegistry {
    let dep_infos: Vec<beamtalk_core::semantic_analysis::DepInfo> = deps
        .iter()
        .map(|dep| beamtalk_core::semantic_analysis::DepInfo {
            name: dep.name.clone(),
            class_module_index: dep.class_module_index.clone(),
            is_direct: dep.is_direct,
            via_chain: dep.via_chain.clone(),
        })
        .collect();
    beamtalk_core::semantic_analysis::build_dependency_registry_with_graph(&dep_infos)
}

/// Fails when a class name clashes anywhere in the project's resolved graph
/// (ADR 0070 Section 3, BT-5800). `project_class_module_index` holds the
/// project's own classes.
pub(crate) fn reject_project_class_clashes(
    build_env: &BuildEnvironment,
    dep_ctx: &DependencyContext,
    project_class_module_index: &HashMap<String, String>,
    options: &beamtalk_core::CompilerOptions,
) -> Result<()> {
    let dep_registry = dependency_registry_for(&dep_ctx.resolved_deps);
    // BT-5890: stdlib protocol names are reserved too, so a dependency that
    // only declares protocols still needs the pass.
    if options.stdlib_mode
        || (dep_registry.is_empty() && !dependencies_declare_protocols(&dep_ctx.resolved_deps))
    {
        return Ok(());
    }
    let own_classes = clashing_project_classes(
        &build_env.source_files,
        &build_env.project_root,
        project_class_module_index,
        &dep_registry,
    );
    reject_package_class_clashes(&own_classes, &dep_ctx.resolved_deps, &dep_registry)
}

/// BT-5800: the project's classes that share a name with a class the
/// dependency graph defines, each with **every** project file that declares it.
///
/// `project_class_module_index` holds one winning module per class (BT-3679), so
/// the declaring files come from reading the project's files — done only for the
/// names that clash, which keeps the common (no-clash) build to a set lookup.
/// File names are shown relative to `project_root`.
pub(crate) fn clashing_project_classes(
    files: &[Utf8PathBuf],
    project_root: &Utf8Path,
    class_module_index: &HashMap<String, String>,
    dep_registry: &beamtalk_core::semantic_analysis::DependencyRegistry,
) -> Vec<beamtalk_core::semantic_analysis::DeclaredClass> {
    let clashing: HashSet<&str> = class_module_index
        .keys()
        .map(String::as_str)
        .filter(|class_name| dep_registry.lookup(class_name).is_some())
        .collect();
    if clashing.is_empty() {
        return Vec::new();
    }
    declaring_files(files, project_root, &clashing)
}

/// BT-5800: fails when a dependency `dep_name` (sources `source_files` under
/// `dep_root`, classes `own_class_module_index`) defines a class named like one
/// of `prior_deps`' — the dependencies it compiles against. Reports the
/// graph-level form, as the root check does for the same graph.
pub(crate) fn reject_dependency_class_clashes(
    source_files: &[Utf8PathBuf],
    dep_root: &Utf8Path,
    dep_name: &str,
    own_class_module_index: &HashMap<String, String>,
    prior_deps: &[crate::commands::deps::path::ResolvedDependency],
    position: &crate::commands::deps::path::GraphPosition,
) -> Result<()> {
    let mut registry = dependency_registry_for(prior_deps);
    // This dependency's own classes join the registry, with the file shown as
    // the module (its own files are shown the way a root build shows them).
    let prior_names: HashSet<&str> = registry.all_class_names().into_iter().collect();
    let clashing: HashSet<&str> = own_class_module_index
        .keys()
        .map(String::as_str)
        .filter(|class| prior_names.contains(class))
        .collect();
    if clashing.is_empty() {
        return Ok(());
    }
    for (class, files) in declaring_files(source_files, dep_root, &clashing) {
        for file in files {
            registry.register_with_transitivity(
                &class,
                dep_name,
                &format!("{dep_name}/{file}"),
                position.is_direct,
                position.via_chain.clone(),
            );
        }
    }
    let export_file = |export: &beamtalk_core::semantic_analysis::ClassExport, _: &str| {
        if export.package == dep_name {
            Some(export.module_name.clone())
        } else {
            dependency_export_file(prior_deps, export)
        }
    };
    let mut diags = Vec::new();
    beamtalk_core::semantic_analysis::check_dependency_collisions(
        &registry,
        &export_file,
        &mut diags,
    );
    bail_on_package_errors(&diags)
}

/// Whether any of `deps` declares a protocol (so the stdlib protocol
/// reservation, BT-5890, has something to check even with no exported class).
fn dependencies_declare_protocols(
    deps: &[crate::commands::deps::path::ResolvedDependency],
) -> bool {
    deps.iter().any(|dep| !dep.protocol_infos.is_empty())
}

/// BT-5800: fails when a class declared in `files` — a package's `test/`
/// sources, which `beamtalk test` compiles into the same node as the package
/// and its dependencies — shares its name with a class the resolved
/// dependencies `deps` define. The package's `src/` classes are checked by
/// `build`.
pub(crate) fn reject_test_class_clashes(
    files: &[Utf8PathBuf],
    project_root: &Utf8Path,
    deps: &[crate::commands::deps::path::ResolvedDependency],
) -> Result<()> {
    let dep_registry = dependency_registry_for(deps);
    if dep_registry.is_empty() && !dependencies_declare_protocols(deps) {
        return Ok(());
    }
    let dep_class_names: HashSet<&str> = dep_registry.all_class_names().into_iter().collect();
    let own_classes = declaring_files(files, project_root, &dep_class_names);
    reject_package_class_clashes(&own_classes, deps, &dep_registry)
}

/// Every file of `files` that declares one of the class names in `only`, as
/// `(class name, files)` with files shown relative to `display_root` in path
/// order. A file that cannot be read declares nothing.
pub(crate) fn declaring_files(
    files: &[Utf8PathBuf],
    display_root: &Utf8Path,
    only: &HashSet<&str>,
) -> Vec<beamtalk_core::semantic_analysis::DeclaredClass> {
    let mut sorted: Vec<&Utf8PathBuf> = files.iter().collect();
    sorted.sort();
    let mut declared: std::collections::BTreeMap<String, Vec<String>> =
        std::collections::BTreeMap::new();
    for file in sorted {
        let Ok(source) = fs::read_to_string(file) else {
            continue;
        };
        let (module, _) = beamtalk_core::source_analysis::parse(
            beamtalk_core::source_analysis::lex_with_eof(&source),
        );
        let shown = file.strip_prefix(display_root).unwrap_or(file).to_string();
        for class in &module.classes {
            if only.contains(class.name.name.as_str()) {
                let files = declared.entry(class.name.name.to_string()).or_default();
                if !files.contains(&shown) {
                    files.push(shown.clone());
                }
            }
        }
    }
    declared.into_iter().collect()
}

/// Fails with every package-level class-name error: stdlib reservation, a
/// class of `own_classes` named like a dependency's, and two packages of the
/// graph defining one name (BT-5800, ADR 0070 §3). Runs the one core check
/// every surface shares, [`beamtalk_core::semantic_analysis::check_package_class_names`].
///
/// `deps` are the resolved dependencies `dep_registry` was built from; they
/// name the file a dependency's class is declared in.
pub(crate) fn reject_package_class_clashes(
    own_classes: &[beamtalk_core::semantic_analysis::DeclaredClass],
    deps: &[crate::commands::deps::path::ResolvedDependency],
    dep_registry: &beamtalk_core::semantic_analysis::DependencyRegistry,
) -> Result<()> {
    let export_file = |export: &beamtalk_core::semantic_analysis::ClassExport, _: &str| {
        dependency_export_file(deps, export)
    };
    let mut diags = Vec::new();
    beamtalk_core::semantic_analysis::check_package_class_names(
        own_classes,
        dep_registry,
        &export_file,
        &mut diags,
    );
    // BT-5890: a dependency's protocol named like a stdlib protocol, reported
    // with the class errors above rather than after them.
    beamtalk_core::semantic_analysis::check_stdlib_protocol_reservations_in_dependencies(
        deps.iter().flat_map(|dep| {
            dep.protocol_infos
                .iter()
                .map(move |p| (dep.name.as_str(), p.name.as_str()))
        }),
        &mut diags,
    );
    bail_on_package_errors(&diags)
}

/// The file of a dependency's source tree that compiles to `export`'s module,
/// shown as `<package>/<path relative to the dependency root>`. `None` when the
/// dependency is not among `deps` or no file derives that module.
fn dependency_export_file(
    deps: &[crate::commands::deps::path::ResolvedDependency],
    export: &beamtalk_core::semantic_analysis::ClassExport,
) -> Option<String> {
    let dep = deps.iter().find(|dep| dep.name == export.package)?;
    let src_dir = dep.root.join("src");
    let source_root = src_dir.is_dir().then_some(src_dir);
    let files = beamtalk_core::file_walker::collect_project_source_files(&dep.root).ok()?;
    files.iter().find_map(|file| {
        let module =
            super::sources::package_module_name(file, source_root.as_deref(), &dep.name).ok()?;
        (module == export.module_name).then(|| {
            let relative = file.strip_prefix(&dep.root).unwrap_or(file);
            format!("{}/{}", dep.name, relative)
        })
    })
}

/// Fail the build with every error-severity package-level diagnostic (no
/// source span: the clash is between packages, not at a point in one file).
fn bail_on_package_errors(diags: &[beamtalk_core::source_analysis::Diagnostic]) -> Result<()> {
    let has_errors = diags
        .iter()
        .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error);
    if has_errors {
        let messages: Vec<String> = diags
            .iter()
            .filter(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
            .map(|d| {
                if let Some(ref hint) = d.hint {
                    format!("{}\n  help: {}", d.message, hint)
                } else {
                    d.message.to_string()
                }
            })
            .collect();
        miette::bail!("{}", messages.join("\n"));
    }
    Ok(())
}

/// What one source file contributes to Pass 1: every class it declares (not
/// only the ones that end up winning a cross-file duplicate), as persisted per
/// file in the incremental Pass 1 cache (`build_cache.rs`).
///
/// Keeping the losing declarations is what lets [`Pass1Index::add_file`] pick a
/// duplicated class's winner from the files' order alone, the same way whatever
/// the cache state: if the winning file later drops the class or is deleted, the
/// remaining declaration is still known (BT-3686).
#[derive(Debug, Clone, Default, serde::Serialize, serde::Deserialize)]
#[allow(clippy::struct_field_names)] // `class_*` names mirror `Pass1Index`/`ClassIndexResult`
pub(crate) struct FileIndex {
    /// Classes declared in the file, mapped to its compiled module name.
    pub(crate) class_module_index: HashMap<String, String>,
    /// Direct superclass of each declared class that has an explicit one.
    pub(crate) class_superclass_index: HashMap<String, String>,
    /// Full `ClassInfo` of each declared class, package-stamped.
    pub(crate) class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
}

/// A freshly scanned source file: its [`FileIndex`] and parsed AST.
pub(crate) struct ScannedFile {
    pub(crate) index: FileIndex,
    pub(crate) ast: CachedAst,
}

/// The package-wide Pass 1 indexes, folded from per-file [`FileIndex`]es in the
/// order of the package's source files. A clean scan and an incremental one
/// (which takes some files' [`FileIndex`] from the cache) both build it with
/// [`Self::add_file`], so they cannot disagree about a class declared in several
/// files: the last file in order wins.
#[derive(Default)]
pub(crate) struct Pass1Index {
    pub(crate) class_module_index: HashMap<String, String>,
    pub(crate) class_superclass_index: HashMap<String, String>,
    pub(crate) all_class_infos: Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
}

impl Pass1Index {
    /// Adds the next source file's contribution.
    pub(crate) fn add_file(&mut self, file: &FileIndex) {
        self.all_class_infos
            .extend(file.class_infos.iter().cloned());
        for (class_name, module_name) in &file.class_module_index {
            if let Some(existing) = self.class_module_index.get(class_name)
                && existing != module_name
            {
                errln!(
                    "Warning: class '{class_name}' is defined in both '{existing}' and \
                         '{module_name}'; using '{module_name}' for cross-file dispatch"
                );
            }
            self.class_module_index
                .insert(class_name.clone(), module_name.clone());
            // Record direct superclass for cross-file hierarchy resolution.
            // When a duplicate class overwrites a prior entry, keep the superclass
            // index consistent by removing any stale mapping if the new definition
            // has no explicit superclass.
            match file.class_superclass_index.get(class_name) {
                Some(superclass) => {
                    self.class_superclass_index
                        .insert(class_name.clone(), superclass.clone());
                }
                None => {
                    self.class_superclass_index.remove(class_name);
                }
            }
        }
    }
}

/// Reads, parses and indexes one source file for Pass 1. `Ok(None)` when it
/// cannot be read: its classes are then skipped.
pub(crate) fn scan_source_file(
    file: &Utf8Path,
    source_root: Option<&Utf8Path>,
    pkg_name: &str,
) -> Result<Option<ScannedFile>> {
    let module_name = super::sources::package_module_name(file, source_root, pkg_name)?;

    let source = match fs::read_to_string(file) {
        Ok(s) => s,
        Err(e) => {
            warn!(
                file = %file,
                error = %e,
                "Cannot read source file during index pass; class resolution from this file will be skipped"
            );
            return Ok(None);
        }
    };
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (mut module, mut diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    if !diagnostics.is_empty() {
        warn!(
            file = %file,
            diagnostic_count = diagnostics.len(),
            "Source file has parse errors during index pass; class resolution from this file may be incomplete"
        );
    }
    // A file with parse *errors* may have an under-recovered method surface
    // (error recovery can drop method definitions), so its classes are marked
    // `surface_incomplete`. The receiver-knowledge classifier downgrades
    // receivers whose superclass chain contains a marked class to `Open`,
    // preventing false unresolved-selector hints against a surface Pass 1
    // never fully saw. Decided from the parse diagnostics only: a fold error is
    // a real diagnostic about complete source, not an under-recovered parse.
    let has_parse_errors = diagnostics
        .iter()
        .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error);
    // A file is one compilation unit for its class (BT-4721): fold same-file
    // extensions into the host class here, so the class index and the cached
    // AST Pass 2 compiles both see the folded class.
    diagnostics.extend(beamtalk_core::compilation::fold_same_file_extensions(
        &mut module,
    ));
    // ADR 0152: a `>>` whose target this file does not define is an error. The
    // diagnostics ride with the cached Pass 1 AST into the file's compile.
    diagnostics.extend(beamtalk_core::compilation::reject_cross_file_extensions(
        &module,
    ));

    // Extract full ClassInfo for cross-file hierarchy resolution.
    let mut class_infos =
        beamtalk_core::semantic_analysis::ClassHierarchy::extract_class_infos(&module);
    if has_parse_errors {
        for info in &mut class_infos {
            info.surface_incomplete = true;
        }
    }
    // Stamp the package now, while each file's classes are still
    // isolated — `analyse_full`'s `stamp_package` only reaches classes
    // built from the *current* module's own AST, never the cross-file
    // `ClassInfo` this Pass 1 index injects into every other file's
    // compilation. Without this, E0401/E0402 treat a same-package class
    // from a sibling file as package-less and never flag it as a leak.
    beamtalk_core::semantic_analysis::ClassHierarchy::stamp_package_on_infos(
        &mut class_infos,
        pkg_name,
    );

    let mut class_module_index = HashMap::new();
    let mut class_superclass_index = HashMap::new();
    for class in &module.classes {
        let class_name = class.name.name.to_string();
        class_module_index.insert(class_name.clone(), module_name.clone());
        // The last declaration in the file decides, as in the package-wide fold.
        if let Some(ref superclass) = class.superclass {
            class_superclass_index.insert(class_name, superclass.name.to_string());
        } else {
            class_superclass_index.remove(&class_name);
        }
    }

    Ok(Some(ScannedFile {
        index: FileIndex {
            class_module_index,
            class_superclass_index,
            class_infos,
        },
        ast: CachedAst {
            source,
            module,
            diagnostics,
        },
    }))
}

/// Build class indexes from a set of source files.
///
/// Returns four items:
/// 1. **Class module index:** Maps class names to compiled module names
///    (e.g. `"SchemeEnv"` → `"bt@sicp_example@scheme@env"`).
/// 2. **Class superclass index:** Maps class names to their direct superclass names
///    (e.g. `"MyChild"` → `"MyParent"`). Used to resolve cross-file
///    inheritance so the compiler can determine value-object vs actor codegen.
/// 3. **Class infos:** Full `ClassInfo` entries extracted from all source files.
///    Injected into the type checker's hierarchy during Pass 2 so
///    cross-file method resolution works without reading BEAM files.
/// 4. **Cached ASTs:** Maps file paths to their parsed `Module` + source
///    text so Pass 2 can reuse them instead of re-reading and re-parsing.
#[allow(clippy::type_complexity)]
pub(crate) fn build_class_module_index(
    source_files: &[Utf8PathBuf],
    source_root: Option<&Utf8Path>,
    pkg_name: &str,
) -> Result<(
    HashMap<String, String>,
    HashMap<String, String>,
    Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo>,
    HashMap<Utf8PathBuf, CachedAst>,
)> {
    let mut index = Pass1Index::default();
    let mut cached_asts: HashMap<Utf8PathBuf, CachedAst> = HashMap::new();

    for file in source_files {
        let Some(scanned) = scan_source_file(file, source_root, pkg_name)? else {
            continue;
        };
        index.add_file(&scanned.index);
        // Cache the parsed AST so Pass 2 doesn't re-read/re-parse.
        cached_asts.insert(file.clone(), scanned.ast);
    }

    Ok((
        index.class_module_index,
        index.class_superclass_index,
        index.all_class_infos,
        cached_asts,
    ))
}

/// Extracts type-alias declarations (`type Name = ...`) from every project
/// source file, for cross-file/package alias resolution during Pass 2.
///
/// Unlike `ClassInfo`, alias metadata is *not* threaded through the
/// incremental Pass 1 cache (`build_cache.rs`'s `.beamtalk-pass1-cache.json`):
/// `AliasInfo` embeds an unresolved `TypeAnnotation`, which (unlike
/// `ClassInfo`'s stringly-typed method signatures) has no `serde` support —
/// adding it would mean threading `Serialize`/`Deserialize` through the AST's
/// `TypeAnnotation` tree purely to satisfy the cache format, a disproportionate
/// blast radius (tracked as a follow-up for anyone who
/// wants the incremental-cache perf win later). Lexing and parsing every
/// project source file just to pull out `type` declarations is cheap relative
/// to the rest of a build, so this always does a full, uncached scan
/// regardless of per-file change detection — every call re-derives the
/// project's alias table from scratch rather than risking staleness.
///
/// Parse errors on an individual file are non-fatal here: that file simply
/// contributes no aliases to the merged set, and the same parse error is
/// already reported through the normal Pass 1 diagnostics path.
pub(crate) fn collect_project_alias_infos(
    source_files: &[Utf8PathBuf],
    pkg_name: &str,
) -> Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo> {
    collect_project_protocol_and_alias_infos(source_files, pkg_name).alias_infos
}

/// Manifest-less "coherent package" fallback for cross-file type-alias
/// resolution (BT-3561): when no `beamtalk.toml` exists anywhere above a
/// test/bootstrap-test root — `stdlib` itself ships no manifest, the exact
/// scenario `beamtalk build --stdlib-mode` already special-cases for the
/// `build` pipeline (see `package_identity`'s doc) — a same-tree `src/`
/// directory next to (or above) that root still holds real `type X = ...`
/// declarations a test/fixture file may reference (e.g.
/// `stdlib/test/fixtures/*.bt` referencing `stdlib/src/json.bt`'s
/// `JsonValue`). `ClassInfo` needs no equivalent fallback: a
/// fixture/test-defined class already resolves via each test pipeline's own
/// fixture class index, and a `src/`-defined class (e.g. stdlib's `Actor`)
/// is reached by ordinary dynamic dispatch, never a compile-time `ClassInfo`
/// lookup.
///
/// Shared by `test.rs`, `test_stdlib.rs`, `test_docs.rs`, and
/// `test_metamorphic.rs` — each independently scans a manifest-less test
/// root for a sibling `src/` and would otherwise duplicate this same
/// ancestor walk (per the repo's no-duplicate-implementations rule).
///
/// Walks upward from `test_path` — mirroring `find_package_root`'s own
/// ancestor walk, keyed on a `src/` sibling instead of `beamtalk.toml` —
/// and returns the first `src/` directory found, or `None` if the ancestor
/// chain has none.
pub(crate) fn implicit_sibling_src_dir(test_path: &Utf8Path) -> Option<Utf8PathBuf> {
    let start = beamtalk_core::paths::canonicalize(test_path)
        .ok()
        .and_then(|abs| Utf8PathBuf::from_path_buf(abs).ok())
        .unwrap_or_else(|| test_path.to_owned());
    let mut dir = if start.is_dir() {
        Some(start)
    } else {
        start.parent().map(Utf8Path::to_path_buf)
    };
    while let Some(d) = dir {
        let candidate = d.join("src");
        if candidate.is_dir() {
            return Some(candidate);
        }
        dir = d.parent().map(Utf8Path::to_path_buf);
    }
    None
}

/// Collects type-alias declarations from the sibling `src/` directory found
/// by [`implicit_sibling_src_dir`], for a manifest-less test/bootstrap-test
/// root (BT-3561/BT-3563). Returns an empty vector when there's no sibling
/// `src/`, or it has no readable source files — the caller merges this into
/// whatever alias infos it already collected (e.g. via
/// `collect_all_alias_infos`), so an empty result is a no-op, not an error.
pub(crate) fn collect_sibling_src_alias_infos(
    test_path: &Utf8Path,
) -> Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo> {
    let Some(src_dir) = implicit_sibling_src_dir(test_path) else {
        return Vec::new();
    };
    let Ok(src_files) = super::sources::collect_source_files_from_dir(&src_dir) else {
        return Vec::new();
    };
    collect_project_alias_infos(&src_files, "")
}

/// Merge alias infos from multiple sources (same-package cross-file +
/// dependency-exported) into one collection, mirroring `collect_all_class_infos`.
/// A plain concatenation — collision diagnostics are handled by
/// `AliasRegistry::add_pre_loaded`, not here.
pub(crate) fn collect_all_alias_infos(
    sources: &[&[beamtalk_core::semantic_analysis::alias_registry::AliasInfo]],
) -> Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo> {
    let total_len: usize = sources.iter().map(|s| s.len()).sum();
    let mut result = Vec::with_capacity(total_len);
    for source in sources {
        result.extend_from_slice(source);
    }
    result
}

/// Extracts protocol declarations (`Protocol define: Name ...`) from every
/// project source file, for same-package cross-file protocol resolution
/// during Pass 2.
///
/// Mirrors `collect_project_alias_infos`: a plain, uncached full scan rather
/// than threaded through the incremental Pass 1 cache. Unlike `AliasInfo`,
/// `ProtocolInfo` carries no `package` field to stamp — protocols have no
/// `internal` modifier at the AST level, so every declared protocol is
/// exported project-wide.
///
/// Parse errors on an individual file are non-fatal here: that file simply
/// contributes no protocols to the merged set, and the same parse error is
/// already reported through the normal Pass 1 diagnostics path.
///
/// `build_class_index`'s production path calls
/// `collect_project_protocol_and_alias_infos` directly to extract both kinds
/// in one scan; `beamtalk test` calls this protocol-only wrapper per package
/// (BT-4446), since it already collects aliases with
/// `collect_project_alias_infos`.
#[cfg(test)]
pub(crate) fn collect_project_protocol_infos(
    source_files: &[Utf8PathBuf],
) -> Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo> {
    collect_project_protocol_and_alias_infos(source_files, "").protocol_infos
}

/// Extracts both protocol and type-alias declarations from every project
/// source file in a single lex/parse pass per file.
///
/// Extracting protocols and aliases each with their own independent
/// re-parse of the full project source set would mean a manifest-based
/// build does up to three full scans of every source file: once
/// (incrementally cached) in `build_class_module_index` for classes, then
/// two more *uncached* scans here for protocols and aliases. This combines
/// those last two into one uncached scan, mirroring how
/// `build_dep_class_index` already extracts both kinds from a single pass
/// over its cached ASTs. The class-index scan stays separate — it's
/// incrementally cached and produces different data
/// (`class_module_index`/`class_superclass_index`), not a natural fit for
/// this merge.
///
/// `pkg_name` is only used to stamp `AliasInfo.package`; pass `""` when only
/// the protocol half of the result is needed (see
/// `collect_project_protocol_infos`, which never stamps a package anyway).
pub(super) fn collect_project_protocol_and_alias_infos(
    source_files: &[Utf8PathBuf],
    pkg_name: &str,
) -> ProjectProtocolScan {
    let mut all_protocols = Vec::new();
    let mut all_protocol_defs = Vec::new();
    let mut all_aliases = Vec::new();
    let mut protocol_sources = beamtalk_core::semantic_analysis::ProtocolSourceMap::new();
    for file in source_files {
        let Ok(source) = fs::read_to_string(file) else {
            continue;
        };
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
        let (module, _diagnostics) = beamtalk_core::source_analysis::parse(tokens);

        all_protocols.extend(
            beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry::extract_protocol_infos(
                &module,
            ),
        );

        // Full ASTs of every protocol (ADR 0127 §10a; BT-3591, BT-5881) — a
        // requirements-only one has nothing to flatten, but a cross-file
        // `uses:` must still resolve to it rather than report "unknown
        // protocol".
        for protocol in &module.protocols {
            // Source identity for flattened-method line mapping (ADR 0127
            // §3; BT-3625): the file the provisions' spans are offsets into.
            // First definition wins, like the defs pushed below.
            beamtalk_core::semantic_analysis::protocol_source::insert_protocol_source(
                &mut protocol_sources,
                &protocol.name.name,
                beamtalk_core::semantic_analysis::ProtocolSource {
                    path: Some(file.as_str().into()),
                    text: source.as_str().into(),
                    // `""` when the caller only wants the protocol half (see
                    // this function's `pkg_name` doc).
                    package: (!pkg_name.is_empty()).then(|| pkg_name.into()),
                },
            );
            all_protocol_defs.push(protocol.clone());
        }

        all_aliases.extend(
            beamtalk_core::semantic_analysis::alias_registry::AliasRegistry::extract_package_alias_infos(
                &module,
                Some(pkg_name),
                Some(file.as_str()),
            ),
        );
    }
    ProjectProtocolScan {
        protocol_infos: all_protocols,
        protocol_defs: all_protocol_defs,
        alias_infos: all_aliases,
        protocol_sources,
    }
}

/// Everything [`collect_project_protocol_and_alias_infos`] extracts from one
/// uncached scan of the project's source files.
pub(super) struct ProjectProtocolScan {
    pub(super) protocol_infos:
        Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo>,
    pub(super) protocol_defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    pub(super) alias_infos: Vec<beamtalk_core::semantic_analysis::alias_registry::AliasInfo>,
    /// Source file of each carried protocol in `protocol_defs`.
    pub(super) protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
}

/// Merge protocol infos from multiple sources (same-package cross-file +
/// dependency-exported) into one collection, mirroring `collect_all_class_infos`
/// / `collect_all_alias_infos`.
pub(crate) fn collect_all_protocol_infos(
    sources: &[&[beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo]],
) -> Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo> {
    let total_len: usize = sources.iter().map(|s| s.len()).sum();
    let mut result = Vec::with_capacity(total_len);
    for source in sources {
        result.extend_from_slice(source);
    }
    result
}

/// Collect `ClassInfo` from multiple sources into a single unified vector.
///
/// This is the single entry point for gathering all `ClassInfo`
/// metadata across the project. Callers provide `ClassInfo` slices from each
/// source (package sources, dependencies, fixtures, etc.) and get back a
/// merged vector suitable for the type checker and structural validator.
///
/// Adding a new `.bt` source location only requires adding its `ClassInfo`
/// slice to the input list — no separate wiring needed.
pub(crate) fn collect_all_class_infos(
    sources: &[&[beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo]],
) -> Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo> {
    let total_len: usize = sources.iter().map(|s| s.len()).sum();
    let mut result = Vec::with_capacity(total_len);
    for source in sources {
        result.extend_from_slice(source);
    }
    result
}
