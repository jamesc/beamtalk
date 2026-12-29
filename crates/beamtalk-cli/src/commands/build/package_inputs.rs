// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The inputs a package's sources are compiled against (BT-6045): its own
//! class index, the classes, aliases and protocols its dependencies export,
//! the project-known Erlang modules, and the ADR 0075 native type registry.
//!
//! `build`, `check` and `beamtalk test` each used to derive these by hand, and
//! every new compiler input had to be added in each place (BT-4094, BT-4446 and
//! BT-3673 were drift fixes for exactly that). The pieces now live here, once:
//!
//! * [`DependencyInputs`]: what resolved dependencies add to a compile.
//!   `build_class_index` and [`PackageCompileInputs::for_package`] both read it.
//! * [`NativeScope`] and [`resolve_native_registry`] / [`project_known_modules`]:
//!   the FFI half. `pass2_inputs` and `beamtalk test` both call them.
//! * [`PackageCompileInputs::for_package`]: a package's whole input set from
//!   its root, with its dependencies resolved once, for the callers that scan
//!   `src/` in one non-incremental pass (`beamtalk test`).

use beamtalk_cli::env::Env;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::build_worker_protocol::RuntimeMismatch;
use beamtalk_core::ffi_type_specs::KnownErlangModules;
use beamtalk_core::semantic_analysis::alias_registry::AliasInfo;
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo;
use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
use beamtalk_core::semantic_analysis::{ProtocolSourceMap, protocol_source};
use beamtalk_package::ffi_type_registry::ResolvedTypeRegistry;
use beamtalk_package::manifest;
use camino::{Utf8Path, Utf8PathBuf};
use std::collections::{HashMap, HashSet};
use tracing::warn;

use super::class_index::{
    collect_all_alias_infos, collect_all_class_infos, collect_all_protocol_infos,
    collect_project_protocol_and_alias_infos, flatten_package_class_infos,
};
use super::{build_class_module_index, collect_source_files_from_dir};
use crate::commands::deps::path::ResolvedDependency;
use crate::commands::util::collect_beam_module_names;

/// The classes, protocols and aliases a compile resolves against, before they
/// become the one shared [`PackageContext`](beamtalk_core::semantic_analysis::PackageContext).
/// `build`, a dependency compile and `beamtalk test` each assemble these from
/// their own sources; this is the one place they are turned into the context.
#[derive(Default)]
pub(crate) struct PackageSurface {
    pub(crate) classes: Vec<ClassInfo>,
    pub(crate) protocols: Vec<ProtocolInfo>,
    pub(crate) protocol_defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    pub(crate) protocol_sources: ProtocolSourceMap,
    pub(crate) aliases: Vec<AliasInfo>,
}

impl PackageSurface {
    /// The shared package context. `collisions_reported_by_caller` is set by a
    /// whole-package build, which reports alias collisions once, in the
    /// declaring file (BT-6135), instead of in every file.
    pub(crate) fn into_package_context(
        self,
        collisions_reported_by_caller: bool,
    ) -> std::sync::Arc<beamtalk_core::semantic_analysis::PackageContext> {
        let package = beamtalk_core::semantic_analysis::PackageContext::new()
            .with_classes(self.classes)
            .with_protocols(self.protocols)
            .with_protocol_defs(self.protocol_defs)
            .with_protocol_sources(self.protocol_sources)
            .with_aliases(self.aliases);
        if collisions_reported_by_caller {
            package.with_alias_collisions_reported_by_caller()
        } else {
            package
        }
        .into_shared()
    }
}

/// A package's `(class → module, class → superclass)` indexes.
pub(crate) type ClassIndexPair = (HashMap<String, String>, HashMap<String, String>);

/// What a package's resolved dependencies add to its compile: the one place
/// that reads a [`ResolvedDependency`]'s exported class metadata.
///
/// Callers choose the class-index precedence themselves: `build` keeps the
/// project's entry on a clash (`or_insert`, BT-5074), `beamtalk test` lets the
/// dependency's entry overwrite the package's per-package index (BT-4094).
#[derive(Default)]
pub(crate) struct DependencyInputs {
    /// `(class name, module name)` of every dependency class, in dependency order.
    pub(crate) class_modules: Vec<(String, String)>,
    pub(crate) class_infos: Vec<ClassInfo>,
    pub(crate) protocol_infos: Vec<ProtocolInfo>,
    pub(crate) protocol_defs: Vec<beamtalk_core::ast::ProtocolDefinition>,
    /// First definition wins across dependencies, as for the protocols themselves.
    pub(crate) protocol_sources: ProtocolSourceMap,
    pub(crate) alias_infos: Vec<AliasInfo>,
}

impl DependencyInputs {
    /// Collects what `deps` export, in dependency order.
    pub(crate) fn from_resolved(deps: &[ResolvedDependency]) -> Self {
        let mut inputs = Self::default();
        for dep in deps {
            inputs.class_modules.extend(
                dep.class_module_index
                    .iter()
                    .map(|(class, module)| (class.clone(), module.clone())),
            );
            inputs.class_infos.extend(dep.class_infos.iter().cloned());
            inputs
                .protocol_infos
                .extend(dep.protocol_infos.iter().cloned());
            inputs
                .protocol_defs
                .extend(dep.protocol_defs.iter().cloned());
            protocol_source::merge_protocol_sources(
                &mut inputs.protocol_sources,
                dep.protocol_sources.clone(),
            );
            inputs.alias_infos.extend(dep.alias_infos.iter().cloned());
        }
        inputs
    }
}

/// Which surface the native FFI inputs are for. They differ in one thing: a
/// test run also sees the package's compiled `native/test/` helpers (BT-5186).
#[derive(Clone, Copy)]
pub(crate) enum NativeScope {
    /// `beamtalk build` / `check`: the package's `src/` and its native output.
    Build {
        has_manifest: bool,
        stdlib_mode: bool,
    },
    /// `beamtalk test`: `Build` plus the `native/test/` helpers.
    Test,
}

/// The ADR 0075 type registry for the package at `root`: auto-extraction, then
/// the dependency, package-bundled and project-local stub tiers
/// ([`super::resolve_package_type_registry`]). `deps` must already be resolved
/// (and compiled) — extraction scans their `.beam` files.
///
/// # Errors
///
/// The runtime is of another build than this program.
pub(crate) fn resolve_native_registry(
    root: &Utf8Path,
    scope: NativeScope,
    deps: &[ResolvedDependency],
) -> miette::Result<ResolvedTypeRegistry> {
    let layout = BuildLayout::new(root);
    let extracted = match scope {
        NativeScope::Build {
            has_manifest,
            stdlib_mode,
        } => super::extract_type_specs(&layout, has_manifest, stdlib_mode),
        // Includes the package's compiled `native/test/` helpers (BT-5186).
        NativeScope::Test => {
            beamtalk_package::native_type_specs::extract_project_test_type_specs(&layout)
        }
    };
    super::resolve_package_type_registry(
        root,
        extracted,
        deps,
        Some(crate::commands::OutputFormat::Text),
    )
}

/// The Erlang modules the package at `root` itself makes known for the
/// `unresolved_ffi` check (BT-4022): its own native output, its dependencies'
/// ebins, its `native/*.erl` sources and, for a test run, the compiled
/// `native/test/` helpers (BT-5186). Add the installed set with
/// [`beamtalk_core::ffi_type_specs::collect_installed_erlang_modules`].
pub(crate) fn project_known_modules(root: &Utf8Path, scope: NativeScope) -> HashSet<String> {
    let mut known = beamtalk_core::ffi_type_specs::collect_project_known_erlang_modules(root);
    if matches!(scope, NativeScope::Test)
        && let Some(helpers) = beamtalk_core::ffi_type_specs::project_test_helper_ebin_dir(root)
        && let Ok(modules) = collect_beam_module_names(&helpers)
    {
        known.extend(modules);
    }
    known
}

/// Everything the sources of one package at `root` are compiled against,
/// scanned from `src/` in one non-incremental pass, with the package's
/// dependencies resolved exactly once.
///
/// `beamtalk test` builds one per discovered package and merges them
/// ([`MergedPackageInputs::merge`]); `build` keeps its incremental Pass 1
/// (`build_class_index`) but reads the same [`DependencyInputs`] and native
/// inputs.
pub(crate) struct PackageCompileInputs {
    pub(crate) root: Utf8PathBuf,
    /// The package's dependencies, resolved with the run's own options. Kept so
    /// later steps (the post-build native refresh, the test-class clash check)
    /// do not resolve them again.
    pub(crate) resolved_deps: Vec<ResolvedDependency>,
    /// Resolving `resolved_deps` failed in [`Self::for_package`], so it is empty
    /// for that reason; [`Self::resolve_again_if_failed`] retries it.
    resolve_failed: bool,
    /// The `src/` class → module and class → superclass indexes; `None` when
    /// `src/` could not be scanned.
    pub(crate) source_index: Option<ClassIndexPair>,
    /// `src/`'s classes, trait provisions flattened in (BT-3673).
    pub(crate) source_class_infos: Vec<ClassInfo>,
    pub(crate) source_alias_infos: Vec<AliasInfo>,
    pub(crate) source_protocol_infos: Vec<ProtocolInfo>,
    pub(crate) dependencies: DependencyInputs,
    /// This package's own contribution to the FFI registry.
    pub(crate) native_type_registry: Option<NativeTypeRegistry>,
    /// This package's own project-known Erlang modules (no installed set).
    pub(crate) known_modules: HashSet<String>,
}

impl PackageCompileInputs {
    /// Scans `root`'s `src/`, resolves its dependencies once with `options`
    /// and derives the native inputs for `scope`.
    ///
    /// A dependency that fails to resolve is warned about and leaves the
    /// dependency-side inputs empty; the build that follows reports it.
    ///
    /// # Errors
    ///
    /// The runtime is of another build than this program: nothing that follows
    /// can work, and a warning would only say it a second time.
    pub(crate) fn for_package(
        env: &Env,
        root: &Utf8Path,
        package: &manifest::PackageManifest,
        options: &beamtalk_core::CompilerOptions,
        scope: NativeScope,
    ) -> miette::Result<Self> {
        let mut resolve_failed = false;
        let resolved_deps = match crate::commands::deps::ensure_deps_resolved(env, root, options) {
            Ok(deps) => deps,
            Err(e) if e.is::<RuntimeMismatch>() => return Err(e),
            Err(e) => {
                resolve_failed = true;
                warn!(
                    error = %e,
                    "Failed to resolve dependencies for the package compile inputs; \
                     dependency classes and native modules may not be available"
                );
                Vec::new()
            }
        };
        let dependencies = DependencyInputs::from_resolved(&resolved_deps);

        let mut source_index = None;
        let mut source_class_infos = Vec::new();
        let mut source_alias_infos = Vec::new();
        let mut source_protocol_infos = Vec::new();
        let src_dir = root.join("src");
        if let Ok(src_files) = collect_source_files_from_dir(&src_dir) {
            let source_root = src_dir.exists().then_some(src_dir);
            if let Ok((class_map, superclass_map, mut class_infos, cached_asts)) =
                build_class_module_index(&src_files, source_root.as_deref(), &package.name)
            {
                source_index = Some((class_map, superclass_map));
                // `beamtalk test` builds the `src/` index per package, so
                // flatten cross-file trait provisions here as `build` does
                // (BT-3673): a typed call to a provided method on a `src/`
                // class whose trait lives in another file must not report
                // "does not understand".
                flatten_package_class_infos(
                    &mut class_infos,
                    &cached_asts,
                    dependencies.protocol_defs.iter().cloned(),
                    &package.name,
                );
                source_class_infos = class_infos;
            }
            // Same-package `src/` aliases (ADR 0108) and protocols (BT-4446),
            // so a test/fixture file resolves them as `build` does — in one
            // scan, as `build_class_index` does.
            let scan = collect_project_protocol_and_alias_infos(&src_files, &package.name);
            source_alias_infos = scan.alias_infos;
            source_protocol_infos = scan.protocol_infos;
        }

        let mut inputs = Self {
            root: root.to_owned(),
            resolved_deps,
            resolve_failed,
            source_index,
            source_class_infos,
            source_alias_infos,
            source_protocol_infos,
            dependencies,
            native_type_registry: None,
            known_modules: HashSet::new(),
        };
        inputs.refresh_native(scope)?;
        Ok(inputs)
    }

    /// Resolves the dependencies again when the first attempt in
    /// [`Self::for_package`] failed, returning the error if it fails again, so
    /// a failure that start-of-run warned about is still reported hard where a
    /// check needs the dependencies (the test-class clash check, BT-5800).
    pub(crate) fn resolve_again_if_failed(
        &mut self,
        env: &Env,
        options: &beamtalk_core::CompilerOptions,
    ) -> miette::Result<()> {
        if self.resolve_failed {
            self.resolved_deps =
                crate::commands::deps::ensure_deps_resolved(env, &self.root, options)?;
            self.resolve_failed = false;
        }
        Ok(())
    }

    /// Recomputes the inputs that read compiled native and dependency output
    /// (known Erlang modules, FFI type registry) — call it after the package
    /// build has produced that output (BT-4809). Reuses the dependencies
    /// resolved by [`Self::for_package`].
    pub(crate) fn refresh_native(&mut self, scope: NativeScope) -> miette::Result<()> {
        self.known_modules = project_known_modules(&self.root, scope);
        self.native_type_registry =
            resolve_native_registry(&self.root, scope, &self.resolved_deps)?.registry;
        Ok(())
    }
}

/// The inputs of several packages compiled together, as `beamtalk test` does
/// when run from a directory holding more than one.
pub(crate) struct MergedPackageInputs {
    /// Per-package `(class → module, class → superclass)` indexes, source plus
    /// that package's own dependencies, so a test file sees only its own
    /// package's classes (no false cross-package name collisions).
    pub(crate) per_package_index: HashMap<Utf8PathBuf, ClassIndexPair>,
    /// Every package's class → module index (fixtures compile against this).
    pub(crate) class_module_index: HashMap<String, String>,
    pub(crate) class_superclass_index: HashMap<String, String>,
    pub(crate) class_infos: Vec<ClassInfo>,
    pub(crate) alias_infos: Vec<AliasInfo>,
    pub(crate) protocol_infos: Vec<ProtocolInfo>,
}

impl MergedPackageInputs {
    /// Merges `packages` in order: every package's own `src/` first, then its
    /// dependencies' entries over it, then — across packages — all source
    /// infos ahead of all dependency infos.
    pub(crate) fn merge(packages: &[PackageCompileInputs]) -> Self {
        let mut merged = Self {
            per_package_index: HashMap::new(),
            class_module_index: HashMap::new(),
            class_superclass_index: HashMap::new(),
            class_infos: Vec::new(),
            alias_infos: Vec::new(),
            protocol_infos: Vec::new(),
        };
        let mut source_class_infos = Vec::new();
        let mut source_alias_infos = Vec::new();
        let mut source_protocol_infos = Vec::new();
        let mut dep_class_infos = Vec::new();
        let mut dep_alias_infos = Vec::new();
        let mut dep_protocol_infos = Vec::new();
        for pkg in packages {
            if let Some((class_map, superclass_map)) = &pkg.source_index {
                merged.per_package_index.insert(
                    pkg.root.clone(),
                    (class_map.clone(), superclass_map.clone()),
                );
                merged.class_module_index.extend(class_map.clone());
                merged.class_superclass_index.extend(superclass_map.clone());
            }
            for (class, module) in &pkg.dependencies.class_modules {
                merged
                    .class_module_index
                    .insert(class.clone(), module.clone());
                // BT-4094: each test file compiles against its own package's
                // index, not the merged one, so the dependency entries must
                // land there too. Without them a direct-called `sealed`
                // dependency class method misses the codegen registry and
                // falls back to the `bt@<snake>` heuristic instead of
                // `bt@<package>@<module>`, failing at runtime with `undef`.
                if let Some((package_index, _)) = merged.per_package_index.get_mut(&pkg.root) {
                    package_index.insert(class.clone(), module.clone());
                }
            }
            source_class_infos.extend(pkg.source_class_infos.iter().cloned());
            source_alias_infos.extend(pkg.source_alias_infos.iter().cloned());
            source_protocol_infos.extend(pkg.source_protocol_infos.iter().cloned());
            dep_class_infos.extend(pkg.dependencies.class_infos.iter().cloned());
            dep_alias_infos.extend(pkg.dependencies.alias_infos.iter().cloned());
            dep_protocol_infos.extend(pkg.dependencies.protocol_infos.iter().cloned());
        }
        // Single unified collection of every source's ClassInfo/AliasInfo/
        // ProtocolInfo. Fixture infos are added later by `compile_fixtures`.
        merged.class_infos = collect_all_class_infos(&[&source_class_infos, &dep_class_infos]);
        merged.alias_infos = collect_all_alias_infos(&[&source_alias_infos, &dep_alias_infos]);
        merged.protocol_infos =
            collect_all_protocol_infos(&[&source_protocol_infos, &dep_protocol_infos]);
        merged
    }

    /// The FFI type registry of every package, merged with `apply_overrides`;
    /// `None` when no package contributed one.
    pub(crate) fn native_type_registry(
        packages: &[PackageCompileInputs],
    ) -> Option<std::sync::Arc<NativeTypeRegistry>> {
        let mut merged = NativeTypeRegistry::default();
        let mut merged_any = false;
        for registry in packages
            .iter()
            .filter_map(|pkg| pkg.native_type_registry.clone())
        {
            merged.apply_overrides(registry);
            merged_any = true;
        }
        merged_any.then(|| std::sync::Arc::new(merged))
    }

    /// The installed Erlang modules plus every package's own, for the
    /// `unresolved_ffi` check (BT-4022). Seeded with the installed set so loose
    /// test files (no discovered package) still get the check.
    pub(crate) fn known_erlang_modules(packages: &[PackageCompileInputs]) -> KnownErlangModules {
        let mut known = beamtalk_core::ffi_type_specs::collect_installed_erlang_modules();
        for pkg in packages {
            known.extend_modules(pkg.known_modules.clone());
        }
        known
    }
}
