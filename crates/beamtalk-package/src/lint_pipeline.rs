// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `beamtalk lint` analysis pipeline, shared by CLI `beamtalk lint` and
//! the MCP `lint`/`diagnostic_summary` tools (BT-4585).
//!
//! **DDD Context:** Language Service
//!
//! Both surfaces used to run their own copy of the two-pass pipeline, and the
//! MCP copy lagged: no pre-loaded protocol infos or type aliases, the
//! `ModuleOnly` knowledge scope instead of the package's project-complete
//! one, no `.erl` linting and no dedup of repeated pre-loaded alias
//! collisions. Since MCP `lint` gained the `warnings_as_errors` gate
//! (BT-4336), those gaps could flip its verdict. Now there is one pipeline:
//!
//! 1. [`collect_lint_files`] picks the `.bt` and `.erl` targets for a path, and
//!    [`split_by_package`] the package each `.bt` file belongs to; the next two
//!    steps run once for each package.
//! 2. [`parse_package_sources`] (Pass 1) parses every file in the package —
//!    not only the targets — and extracts the cross-file context: classes,
//!    protocols, carried protocol ASTs, type aliases and trait users.
//! 3. [`analyse_package`] (Pass 2) merges the dependencies' metadata,
//!    flattens trait provisions and analyses each target file with [`analyse_file`], reporting each one to
//!    a callback, then routes flattened-provision diagnostics to their
//!    protocol's file.
//!    Each file's `TypeMap` rides along on [`FileLint`], so CLI
//!    `type-coverage` and MCP `diagnostic_summary` measure coverage against
//!    the same context (BT-4718).
//! 4. [`LintGate`] tallies the verdict: Lint-severity diagnostics, plus the
//!    live-recheck set under `--warnings-as-errors`.
//!
//! The surfaces supply only what genuinely differs between them:
//!
//! - **Dependency metadata** ([`DependencyMetadata`]): the CLI resolves
//!   dependencies with `ensure_deps_resolved` (which may fetch and build);
//!   MCP reads whatever checkouts are already on disk
//!   ([`crate::dependency_classes`]), so a diagnostics query never touches
//!   the network. On a package whose dependencies are fetched both see the
//!   same metadata.
//! - **The FFI type registry**: passed in by the caller.

use std::sync::Arc;

use beamtalk_core::ast::{Module, ProtocolDefinition};
use beamtalk_core::compilation::diagnostics_policy::{self, DiagnosticsTable};
use beamtalk_core::compilation::project_diagnostics::{
    ProjectDiagnosticContext, analyse_with_context, finalize_with_context,
};
use beamtalk_core::compilation::{ScannedSource, scan_source};
use beamtalk_core::file_walker::FileWalker;
use beamtalk_core::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::semantic_analysis::protocol_registry::{ProtocolInfo, ProtocolRegistry};
use beamtalk_core::semantic_analysis::protocol_source::{
    ReportedFinding, dedupe_provision_diagnostics, merge_protocol_sources, provision_report_target,
    take_reported_provisions,
};
use beamtalk_core::semantic_analysis::trait_expansion::TraitUserCollector;
use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;
use beamtalk_core::semantic_analysis::{
    ClassHierarchy, KnowledgeScope, PackageContext, ProtocolSourceMap, TypeMap,
};
use beamtalk_core::source_analysis::{Diagnostic, Severity};
use beamtalk_project::package;
use camino::{Utf8Path, Utf8PathBuf};
use tracing::warn;

use crate::erlang_lint::{self, ErlangLintDiagnostic};
use crate::manifest::{PackageCheckerScope, package_checker_scope};
use crate::unsaved_sources::{UnsavedSources, canonical};

/// Walk ancestors from `start` to find the package root (the directory
/// holding `beamtalk.toml`).
///
/// Camino wrapper around [`beamtalk_project::package::find_package_root`],
/// which canonicalizes relative paths such as `test/` first. `None` when no
/// ancestor has a manifest, or the root is not UTF-8.
#[must_use]
pub fn find_package_root(start: &Utf8Path) -> Option<Utf8PathBuf> {
    package::find_package_root(start.as_std_path()).and_then(|p| Utf8PathBuf::from_path_buf(p).ok())
}

/// Collect the `.bt` and `.erl` files `beamtalk lint <path>` checks.
///
/// A file target must be a `.bt` or `.erl` file. A directory target yields
/// its `.bt` files (minus each package's type-only `stubs/`, ADR 0075) plus
/// the `native/` `.erl` files of its package and of each package below it, but
/// not those of other projects cloned there ([`is_of_other_project`]).
///
/// # Errors
///
/// When `source_path` does not exist, is a file of another kind, or yields
/// no files at all. `path` is the user's spelling, used in the messages.
pub fn collect_lint_files(
    source_path: &Utf8Path,
    path: &str,
) -> miette::Result<(Vec<Utf8PathBuf>, Vec<Utf8PathBuf>)> {
    collect_unsaved_lint_files(source_path, path, &UnsavedSources::default())
}

/// [`collect_lint_files`] as they will be once `unsaved` is written: with the new files, and
/// without the deleted ones.
///
/// # Errors
///
/// As [`collect_lint_files`].
pub fn collect_unsaved_lint_files(
    source_path: &Utf8Path,
    path: &str,
    unsaved: &UnsavedSources,
) -> miette::Result<(Vec<Utf8PathBuf>, Vec<Utf8PathBuf>)> {
    let mut erl_files: Vec<Utf8PathBuf> = Vec::new();

    let is_new_file = unsaved.is_new(source_path);
    let new_files = if is_new_file || source_path.is_file() {
        Vec::new()
    } else {
        unsaved.new_below(source_path)
    };

    let mut source_files = if is_new_file {
        vec![source_path.to_path_buf()]
    } else if source_path.is_file() {
        match source_path.extension() {
            Some("bt") => vec![source_path.to_path_buf()],
            Some("erl") => {
                erl_files.push(source_path.to_path_buf());
                Vec::new()
            }
            _ => miette::bail!("File '{}' is not a .bt or .erl source file", path),
        }
    } else if source_path.is_dir() {
        let project_root =
            find_package_root(source_path).unwrap_or_else(|| source_path.to_path_buf());
        match collect_native_erl_files(source_path, &project_root) {
            Ok(files) => erl_files = files,
            Err(e) => warn!("failed to scan native directory: {e}"),
        }
        // `stubs/` is excluded (ADR 0075): it's type-only and never
        // compiled, but this walk has no src/-only scoping to exclude it
        // implicitly the way `find_source_files` does, so a `declare
        // native:` stub file would otherwise be swept in and rejected here
        // as a hard error. `project_root` is canonical but the walk yields
        // paths as `source_path` spells them (a symlink, macOS `/var`,
        // a Windows 8.3 name), so compare canonically (BT-4656 follow-up).
        FileWalker::lint_files()
            .walk(source_path)?
            .into_iter()
            .filter(|f| !is_of_other_project(source_path, f))
            .filter(|f| {
                let root = nested_package_root(source_path, f).unwrap_or(&project_root);
                !package::is_under_stubs_dir(root.as_std_path(), f.as_std_path())
            })
            .collect()
    } else if new_files.is_empty() {
        miette::bail!("Path '{}' does not exist", path);
    } else {
        // A folder that only the unsaved files make.
        Vec::new()
    };

    source_files.retain(|file| !unsaved.is_deleted(file));
    source_files.extend(new_files);

    if source_files.is_empty() && erl_files.is_empty() {
        miette::bail!("No .bt or .erl source files found in '{path}'");
    }

    Ok((source_files, erl_files))
}

/// The `native/` `.erl` files of the package at `package_root`, which holds the
/// directory `source_path`, and of each package below `source_path`. What
/// `beamtalk lint` checks and `beamtalk fmt` formats.
///
/// # Errors
///
/// When a directory cannot be read.
pub fn collect_native_erl_files(
    source_path: &Utf8Path,
    package_root: &Utf8Path,
) -> miette::Result<Vec<Utf8PathBuf>> {
    let native_dir = package_root.join("native");
    let mut files = if native_dir.is_dir() {
        FileWalker::native_erl_files().walk(&native_dir)?
    } else {
        Vec::new()
    };
    files.extend(
        FileWalker::lint_erl_files()
            .walk(source_path)?
            .into_iter()
            .filter(|f| {
                nested_package_root(source_path, f)
                    .is_some_and(|root| f.starts_with(root.join("native")))
            }),
    );
    Ok(files)
}

/// The `.bt` targets that belong to one package.
#[derive(Debug, PartialEq, Eq)]
pub struct PackageTargets {
    /// The path [`parse_package_sources`] finds the package from.
    pub lint_path: Utf8PathBuf,
    /// The package's targets.
    pub source_files: Vec<Utf8PathBuf>,
    /// Whether the package lies below the linted directory. Its dependencies
    /// are read from the checkouts on disk, never fetched: nobody asked to
    /// build it.
    pub nested: bool,
}

/// Group `source_files`, collected for `source_path`, by package (BT-7096).
///
/// A directory below `source_path` with its own `beamtalk.toml` is a package of
/// its own: its files are checked against its dependencies and settings, not
/// those of the package around it. The linted path's own files come first; that
/// group is left out only if it has no file and another group does.
#[must_use]
pub fn split_by_package(
    source_path: &Utf8Path,
    source_files: Vec<Utf8PathBuf>,
) -> Vec<PackageTargets> {
    let mut own = Vec::new();
    let mut nested: std::collections::BTreeMap<Utf8PathBuf, Vec<Utf8PathBuf>> =
        std::collections::BTreeMap::new();
    for file in source_files {
        match nested_package_root(source_path, &file) {
            Some(root) => nested.entry(root.to_path_buf()).or_default().push(file),
            None => own.push(file),
        }
    }
    let mut packages = Vec::new();
    if !own.is_empty() || nested.is_empty() {
        packages.push(PackageTargets {
            lint_path: source_path.to_path_buf(),
            source_files: own,
            nested: false,
        });
    }
    packages.extend(
        nested
            .into_iter()
            .map(|(lint_path, source_files)| PackageTargets {
                lint_path,
                source_files,
                nested: true,
            }),
    );
    packages
}

/// The nearest directory with a `beamtalk.toml` that holds `file` and lies
/// below `source_path`, spelled as `file` is.
fn nested_package_root<'a>(source_path: &Utf8Path, file: &'a Utf8Path) -> Option<&'a Utf8Path> {
    file.ancestors()
        .skip(1)
        .take_while(|dir| *dir != source_path && dir.starts_with(source_path))
        .find(|dir| dir.join("beamtalk.toml").is_file())
}

/// Whether `file`, found below the directory `source_path`, is in a clone or
/// worktree below a package that is no part of it and has no package of its own
/// (BT-7258): nobody asked to check that project. The package holds `source_path`
/// or lies below it. Not so when `source_path` is in that clone itself.
#[must_use]
pub fn is_of_other_project(source_path: &Utf8Path, file: &Utf8Path) -> bool {
    file.parent()
        .is_some_and(|dir| find_package_root(dir).is_none())
        && (nested_package_root(source_path, file).is_some()
            || find_package_root(source_path).is_some())
}

/// Read and lint one native `.erl` file.
///
/// # Errors
///
/// When the file cannot be read.
pub fn lint_erl_file(path: &Utf8Path) -> std::io::Result<Vec<ErlangLintDiagnostic>> {
    let source = std::fs::read_to_string(path)?;
    Ok(erlang_lint::lint_erl_file(path, &source))
}

/// The package's dependencies' contribution to the cross-file context, read
/// by whichever resolver the surface uses (see the module docs).
#[derive(Debug, Default)]
pub struct DependencyMetadata {
    /// Whether some dependency's classes could not be read, so the package is
    /// not analysed as [`KnowledgeScope::ProjectComplete`].
    pub missing_dependencies: bool,
    /// Every class the dependencies define, trait provisions flattened.
    pub class_infos: Vec<ClassInfo>,
    /// Every protocol they declare, stamped with its package.
    pub protocol_infos: Vec<ProtocolInfo>,
    /// The full ASTs of their carried protocols (ADR 0127 §10a; BT-3591).
    pub protocol_defs: Vec<ProtocolDefinition>,
    /// The source identity of each protocol in `protocol_defs`.
    pub protocol_sources: ProtocolSourceMap,
    /// Every type alias they declare, `internal` ones included — the
    /// seeding-boundary filter runs in `AliasRegistry::add_pre_loaded`.
    pub alias_infos: Vec<AliasInfo>,
}

/// A lint target parsed by Pass 1.
#[derive(Debug)]
pub struct ParsedFile {
    /// The file's path, as collected.
    pub path: Utf8PathBuf,
    /// Its source text.
    pub source: String,
    /// Its parsed module.
    pub module: Module,
    /// The parser's diagnostics.
    pub parse_diagnostics: Vec<Diagnostic>,
}

/// The package's own cross-file context, from Pass 1
/// ([`parse_package_sources`]), plus the parsed lint targets.
#[derive(Debug)]
pub struct PackageSources {
    /// The package root, `None` for files outside any package.
    pub package_root: Option<Utf8PathBuf>,
    /// The knowledge scope, dependency flag and package name, from one
    /// manifest read by the rule `build`/`test` share.
    pub scope: PackageCheckerScope,
    /// Every class in the package's source files, package-stamped.
    pub class_infos: Vec<ClassInfo>,
    /// Every protocol declared in them.
    pub protocol_infos: Vec<ProtocolInfo>,
    /// The full ASTs of their carried protocols.
    pub protocol_defs: Vec<ProtocolDefinition>,
    /// Every type alias declared in them, package-stamped.
    pub alias_infos: Vec<AliasInfo>,
    /// Their trait users, flattened in Pass 2 once the dependencies'
    /// protocols are merged in (BT-3673).
    pub trait_users: TraitUserCollector,
    /// The lint targets, in extraction order.
    pub targets: Vec<ParsedFile>,
    /// The texts that were read in the place of the files on disk.
    pub unsaved: UnsavedSources,
}

impl PackageSources {
    /// The package name, for E0401/E0402 visibility checks.
    #[must_use]
    pub fn current_package(&self) -> Option<&str> {
        self.scope.package_name.as_deref()
    }
}

/// Pass 1: parse every source file of `lint_path`'s package, not only the
/// `targets`, and extract the cross-file context.
///
/// Inside a package, extraction covers the package's `src/` and `test/`
/// ([`beamtalk_project::package::resolve_extraction_files`]) plus the
/// targets, so a test file that references a `src/` class resolves it.
/// Outside one, only the targets are parsed and the scope is `ModuleOnly`.
///
/// `on_unreadable(file, is_target, error)` is called for each file that
/// cannot be read; the file is skipped. A source directory that cannot be
/// walked is logged. Either way Pass 1 has not seen the whole package, so
/// the scope drops to `ModuleOnly`: claiming `ProjectComplete` would turn
/// the missing classes into "genuinely unresolved" ones.
pub fn parse_package_sources(
    lint_path: &Utf8Path,
    targets: &[Utf8PathBuf],
    on_unreadable: impl FnMut(&Utf8Path, bool, &std::io::Error),
) -> PackageSources {
    parse_unsaved_package_sources(
        lint_path,
        targets,
        &UnsavedSources::default(),
        on_unreadable,
    )
}

/// [`parse_package_sources`] with the texts that `unsaved` has.
pub fn parse_unsaved_package_sources(
    lint_path: &Utf8Path,
    targets: &[Utf8PathBuf],
    unsaved: &UnsavedSources,
    mut on_unreadable: impl FnMut(&Utf8Path, bool, &std::io::Error),
) -> PackageSources {
    let package_root = find_package_root(lint_path);
    let mut scope = package_checker_scope(package_root.as_deref());
    let current_package = scope.package_name.clone();
    let current_package = current_package.as_deref();

    let target_paths: Vec<std::path::PathBuf> = targets
        .iter()
        .map(|t| t.as_std_path().to_path_buf())
        .collect();
    let (extraction_files, target_set, walk_errors) =
        package::resolve_extraction_files_with_errors(lint_path.as_std_path(), &target_paths);
    for (dir, e) in &walk_errors {
        warn!(
            "failed to walk '{}' for cross-file class extraction: {e}",
            dir.display()
        );
    }
    let mut complete = walk_errors.is_empty();
    // The classes that aren't on disk yet, for the files that use them.
    let wanted: Vec<_> = target_paths.iter().map(|t| canonical(t)).collect();
    let new_files = ["src", "test"]
        .iter()
        .filter_map(|dir| Some(unsaved.new_below(&package_root.as_ref()?.join(dir))))
        .flatten()
        .map(Utf8PathBuf::into_std_path_buf)
        .filter(|file| !wanted.contains(&canonical(file)));
    let mut files = extraction_files;
    files.extend(new_files);
    if files.iter().any(|file| !file.exists()) {
        // Where they will be once they are written.
        files.sort();
    }

    let mut class_infos = Vec::new();
    let mut protocol_infos = Vec::new();
    let mut protocol_defs = Vec::new();
    let mut alias_infos = Vec::new();
    let mut trait_users = TraitUserCollector::default();
    let mut parsed_targets = Vec::new();

    for file in files {
        let file = Utf8PathBuf::from_path_buf(file)
            .unwrap_or_else(|p| Utf8PathBuf::from(p.to_string_lossy().into_owned()));
        let is_target = target_set.contains(&package::try_canonicalize(file.as_std_path()));
        if unsaved.is_deleted(&file) {
            continue;
        }
        let source = match unsaved.read(&file) {
            Ok(source) => source,
            Err(e) => {
                on_unreadable(&file, is_target, &e);
                complete = false;
                continue;
            }
        };

        let ScannedSource {
            module,
            diagnostics: parse_diagnostics,
            has_parse_errors,
            class_infos: file_class_infos,
        } = scan_source(&source, current_package);
        // The parser may have dropped a declaration it could not read.
        complete &= !has_parse_errors;
        class_infos.extend(file_class_infos);
        // Also records each carried protocol's source identity (ADR 0127
        // §3), first definition wins.
        trait_users.add_source_file(&module, file.as_str(), &source, current_package);
        protocol_infos.extend(ProtocolRegistry::extract_protocol_infos(&module));
        protocol_defs.extend(module.protocols.iter().cloned());
        // Stamped like `build`'s `collect_project_alias_infos`, so
        // `AliasRegistry::add_pre_loaded`'s seeding-boundary filter can tell
        // a same-package alias from a dependency's `internal` one.
        alias_infos.extend(AliasRegistry::extract_package_alias_infos(
            &module,
            current_package,
            Some(file.as_str()),
        ));

        if is_target {
            parsed_targets.push(ParsedFile {
                path: file,
                source,
                module,
                parse_diagnostics,
            });
        }
    }

    if !complete {
        scope.knowledge_scope = KnowledgeScope::Incomplete;
    }

    PackageSources {
        package_root,
        scope,
        class_infos,
        protocol_infos,
        protocol_defs,
        alias_infos,
        trait_users,
        targets: parsed_targets,
        unsaved: unsaved.clone(),
    }
}

/// Analyse one parsed module the way `beamtalk lint` does.
///
/// Keeps the parser's `Error`, `Warning` and `Lint` diagnostics, then runs
/// [`analyse_with_context`]: semantic analysis against `ctx` (categorised
/// diagnostics only), then the lint passes against its cross-file hierarchy
/// (BT-4183), then the shared finalizer
/// ([`finalize_with_context`]): the file-name check, `@expect`
/// directives, the `[diagnostics]` table and near-miss section dividers. Returns the diagnostics and the class hierarchy (for type
/// inference).
#[must_use]
pub fn analyse_file(
    module: &Module,
    source: &str,
    parse_diagnostics: Vec<Diagnostic>,
    ctx: ProjectDiagnosticContext<'_>,
) -> (Vec<Diagnostic>, ClassHierarchy) {
    let (diags, hierarchy, _) = analyse_file_with_types(module, source, parse_diagnostics, ctx);
    (diags, hierarchy)
}

/// [`analyse_file`], also returning the file's `TypeMap` (BT-4718).
#[must_use]
#[allow(clippy::needless_pass_by_value)] // callers hand over a context they build per file
pub fn analyse_file_with_types(
    module: &Module,
    source: &str,
    parse_diagnostics: Vec<Diagnostic>,
    ctx: ProjectDiagnosticContext<'_>,
) -> (Vec<Diagnostic>, ClassHierarchy, TypeMap) {
    let mut diags: Vec<_> = parse_diagnostics
        .into_iter()
        .filter(|d| {
            matches!(
                d.severity,
                Severity::Error | Severity::Warning | Severity::Lint
            )
        })
        .collect();

    // Analysis, then the dedicated lint passes against its cross-file
    // hierarchy (BT-4183), then the one finalizer every surface shares.
    // Lint-pass diagnostics go ahead of the analysis ones, the order the
    // surfaces reported them in before the finalizer existed. Analysis keeps
    // categorised diagnostics plus every `Error` (an uncategorised structural
    // error fails `build` and a REPL load, so a lint gate that dropped it
    // would pass a file neither accepts — BT-4377).
    let mut analysis = analyse_with_context(module, &ctx);
    diags.extend(beamtalk_lint::lint_diagnostics(
        module,
        source,
        &analysis.class_hierarchy,
        &analysis.result.type_map,
        ctx.line_length,
    ));
    diags.extend(
        std::mem::take(&mut analysis.diagnostics)
            .into_iter()
            .filter(|d| d.category.is_some() || d.severity == Severity::Error),
    );
    let diags = finalize_with_context(module, source, diags, &analysis, true, &ctx);
    (
        diags,
        analysis.result.class_hierarchy,
        analysis.result.type_map,
    )
}

/// The file an alias collision is reported against and that file's text (the
/// collision's span is an offset into it): the declaring file, as `unsaved` or the disk
/// has it, or `<type alias>` with no text when the declaring file is unknown or
/// unreadable. The one place every surface that prints collisions resolves it.
#[must_use]
pub fn alias_collision_report_target(
    collision: &beamtalk_core::semantic_analysis::AliasCollision,
    unsaved: &UnsavedSources,
) -> (String, String) {
    match collision.file.as_deref() {
        Some(file) => (
            file.to_string(),
            unsaved.read(Utf8Path::new(file)).unwrap_or_default(),
        ),
        None => ("<type alias>".to_string(), String::new()),
    }
}

/// One target file's result from [`analyse_package`].
#[derive(Debug)]
pub struct FileLint<'a> {
    /// The file's path.
    pub path: &'a Utf8Path,
    /// Its source text, for line numbers.
    pub source: &'a str,
    /// Its parsed module.
    pub module: &'a Module,
    /// The class hierarchy it was analysed against.
    pub class_hierarchy: &'a ClassHierarchy,
    /// The types inferred against that same context, for type coverage.
    pub type_map: &'a TypeMap,
    /// Its diagnostics, minus those raised inside a flattened trait
    /// provision (reported against the protocol's file instead).
    pub diagnostics: Vec<Diagnostic>,
}

/// A diagnostic reported against a file other than the one being analysed:
/// one raised inside a flattened trait provision, routed to the protocol's
/// file (ADR 0127 §3, BT-3665), or a package alias collision whose declaring
/// file is not a lint target (BT-6135).
#[derive(Debug)]
pub struct ProvisionDiagnostic {
    /// The file the diagnostic belongs to.
    pub path: String,
    /// That file's source text; the diagnostic's span is an offset into it.
    /// Empty when the text is not known.
    pub source: String,
    /// The diagnostic, merged across the classes that use the protocol.
    pub diagnostic: Diagnostic,
}

/// Pass 2: analyse every lint target in `sources` against the package's and
/// its `dependencies`' cross-file context.
///
/// Each target's diagnostics go to `on_file` as soon as it is analysed, so
/// the CLI can stream them. Diagnostics raised inside a flattened trait
/// provision are held back, merged across the using classes and returned,
/// each routed to its protocol's file.
#[allow(clippy::too_many_lines)] // one pass over the targets; the per-file context is the bulk
pub fn analyse_package(
    sources: PackageSources,
    dependencies: DependencyMetadata,
    native_type_registry: Option<&Arc<NativeTypeRegistry>>,
    mut on_file: impl FnMut(FileLint<'_>),
) -> Vec<ProvisionDiagnostic> {
    let PackageSources {
        package_root,
        scope,
        mut class_infos,
        mut protocol_infos,
        mut protocol_defs,
        mut alias_infos,
        trait_users,
        targets,
        unsaved,
    } = sources;
    // A name declared by a dependency nobody read is not an unknown name.
    let knowledge_scope = if dependencies.missing_dependencies {
        KnowledgeScope::Incomplete
    } else {
        scope.knowledge_scope
    };
    let current_package = scope.package_name.as_deref();

    // The package's own carried protocols first, then the dependencies' —
    // first definition wins (BT-3915).
    let mut protocol_sources = trait_users.protocol_sources().clone();
    class_infos.extend(dependencies.class_infos);
    protocol_infos.extend(dependencies.protocol_infos);
    protocol_defs.extend(dependencies.protocol_defs);
    merge_protocol_sources(&mut protocol_sources, dependencies.protocol_sources);
    alias_infos.extend(dependencies.alias_infos);

    // Flatten cross-file trait provisions into the same-package infos, as
    // `build` does (BT-3673) — after the dependency merge so a `uses:` of a
    // dependency's trait resolves too.
    trait_users.flatten(
        &mut class_infos,
        protocol_defs.iter().cloned(),
        current_package,
    );

    // BT-4022: project-known Erlang modules for the `unresolved_ffi` check.
    let known_erlang_modules = package_root.as_deref().map_or_else(
        // No package: the project tier is empty but installed OTP and the
        // runtime still apply, so loose files keep the check.
        beamtalk_core::ffi_type_specs::collect_installed_erlang_modules,
        beamtalk_core::ffi_type_specs::collect_known_erlang_modules,
    );
    // BT-5251: `native/test/` helpers are known to files under `test/` only.
    let test_helper_modules = package_root
        .as_deref()
        .map(beamtalk_core::ffi_type_specs::collect_project_test_helper_modules)
        .unwrap_or_default();
    // BT-4377: the package's `[diagnostics]` table, via the loader the
    // compiler port (REPL) and LSP use.
    let diagnostics_overrides = package_root
        .as_deref()
        .map_or_else(DiagnosticsTable::new, |root| {
            diagnostics_policy::load_diagnostics_table_for_root(root.as_std_path())
        });

    // BT-6344: `[format] line-length`, the width `beamtalk fmt` uses, so the
    // `long-line` lint and the formatter agree.
    let line_length = package_root
        .as_deref()
        .map_or_else(Default::default, |root| {
            beamtalk_core::compilation::format_settings::load_line_length_for_root(
                root.as_std_path(),
            )
        });

    let mut provision_diags = Vec::new();
    let mut reported = Vec::new();

    // Built once, shared by every target below.
    let package = PackageContext::new()
        .with_classes(class_infos)
        .with_protocols(protocol_infos)
        .with_protocol_defs(protocol_defs)
        .with_protocol_sources(protocol_sources)
        .with_aliases(alias_infos)
        // Reported here, once, in the declaring file — not by each file's analysis.
        .with_alias_collisions_reported_by_caller();
    let mut alias_collisions = package.alias_collisions(current_package);

    for target in targets {
        // `collect_lint_files`'s `stubs/` exclusion only covers its
        // directory walk, so a direct `stubs/lists.bt` target is recognised
        // here.
        let is_stub_file = package_root.as_deref().is_some_and(|root| {
            package::is_under_stubs_dir(root.as_std_path(), target.path.as_std_path())
        });
        let is_test_source = package_root.as_deref().is_some_and(|root| {
            beamtalk_core::ffi_type_specs::is_project_test_file(root, &target.path)
        });
        let mut file_known_modules = known_erlang_modules.clone();
        if is_test_source {
            file_known_modules.extend_modules(test_helper_modules.clone());
        }
        let (diags, class_hierarchy, type_map) = analyse_file_with_types(
            &target.module,
            &target.source,
            target.parse_diagnostics,
            ProjectDiagnosticContext {
                options: beamtalk_core::CompilerOptions {
                    knowledge_scope,
                    current_package: current_package.map(str::to_string),
                    is_test_source,
                    known_packages: scope.known_packages.clone(),
                    stdlib_mode: package::is_under_stdlib_src_dir(target.path.as_std_path()),
                    known_erlang_modules: file_known_modules,
                    ..Default::default()
                },
                package: Some(&package),
                exclude_own_classes: true,
                native_type_registry: native_type_registry.cloned(),
                diagnostics_overrides: diagnostics_overrides.clone(),
                line_length,
                is_stub_file,
                source_file_stem: target.path.file_stem().map(str::to_string),
                ..Default::default()
            },
        );

        let mut diags = diags;

        // ADR 0127 §3 / BT-3665: a diagnostic in a flattened trait provision
        // has a span in the *protocol's* file, so it is held back and
        // published once, in that file, after the loop. An `@expect` in the
        // protocol's provided method suppresses it.
        diagnostics_policy::apply_protocol_expect_directives(package.protocol_defs(), &mut diags);
        let (provisions, mut own): (Vec<_>, Vec<_>) =
            diags.into_iter().partition(|d| d.provision.is_some());
        provision_diags.extend(provisions);
        reported.extend(ReportedFinding::of_file(target.path.as_str(), &own));
        // The package's alias collisions declared in this file, each reported once.
        let (declared_here, elsewhere): (Vec<_>, Vec<_>) = alias_collisions
            .into_iter()
            .partition(|c| c.file.as_deref() == Some(target.path.as_str()));
        alias_collisions = elsewhere;
        own.extend(declared_here.into_iter().map(|c| c.diagnostic));

        on_file(FileLint {
            path: &target.path,
            source: &target.source,
            module: &target.module,
            class_hierarchy: &class_hierarchy,
            type_map: &type_map,
            diagnostics: own,
        });
    }

    let _ = take_reported_provisions(&mut provision_diags, &reported, package.protocol_sources());
    let mut routed: Vec<ProvisionDiagnostic> = dedupe_provision_diagnostics(provision_diags)
        .into_iter()
        .filter_map(|diagnostic| {
            let (path, source) = provision_report_target(&diagnostic, package.protocol_sources())?;
            Some(ProvisionDiagnostic {
                path,
                source: source.to_string(),
                diagnostic,
            })
        })
        .collect();
    // A collision declared in a file that is not a lint target (a
    // dependency's) is reported against that file.
    routed.extend(alias_collisions.into_iter().map(|collision| {
        let (path, source) = alias_collision_report_target(&collision, &unsaved);
        ProvisionDiagnostic {
            path,
            source,
            diagnostic: collision.diagnostic,
        }
    }));
    routed
}

/// The `beamtalk lint` verdict, tallied over every reported diagnostic.
///
/// Plain `beamtalk lint` fails on Lint-severity diagnostics (`.erl` lint
/// findings included). `--warnings-as-errors` also fails on the
/// live-recheck set a REPL `load-project` rejects
/// ([`diagnostics_policy::is_live_recheck_failure`], BT-4334).
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct LintGate {
    /// Lint-severity diagnostics.
    pub lint: usize,
    /// Error-severity diagnostics (BT-4942). Plain `beamtalk lint` fails on
    /// these whatever the category — an unknown package qualifier, a parse
    /// error, any other semantic error — not only under
    /// `--warnings-as-errors`.
    pub error: usize,
    /// Live-recheck failures: any `Error` plus non-error `Dnu`/`Type`.
    pub live_recheck: usize,
}

impl LintGate {
    /// Count one `.bt` diagnostic.
    pub fn count(&mut self, diag: &Diagnostic) {
        if diag.severity == Severity::Lint {
            self.lint += 1;
        }
        if diag.severity == Severity::Error {
            self.error += 1;
        }
        if diagnostics_policy::is_live_recheck_failure(diag) {
            self.live_recheck += 1;
        }
    }

    /// Count `n` `.erl` lint findings (all Lint-severity).
    pub fn count_erlang(&mut self, n: usize) {
        self.lint += n;
    }

    /// Whether the run fails: on any Lint or Error diagnostic, and with
    /// `warnings_as_errors` on any live-recheck failure too.
    #[must_use]
    pub fn fails(&self, warnings_as_errors: bool) -> bool {
        self.lint > 0 || self.error > 0 || (warnings_as_errors && self.live_recheck > 0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::source_analysis::DiagnosticCategory;

    /// BT-5905: the effect-free-statement lint has one owner (`analyse_full`),
    /// so the full lint pipeline (analysis + lint passes) reports it once.
    #[test]
    fn effect_free_statement_reported_once_by_full_pipeline() {
        let source = "Object subclass: Foo\n  answer =>\n    42\n    7\n";
        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module, parse_diags) = beamtalk_core::source_analysis::parse(tokens);
        assert!(parse_diags.is_empty(), "parse failed: {parse_diags:?}");

        let (diags, _) = analyse_file(
            &module,
            source,
            parse_diags,
            ProjectDiagnosticContext::default(),
        );

        let effect_free: Vec<_> = diags
            .iter()
            .filter(|d| d.message.contains("has no effect"))
            .collect();
        assert_eq!(
            effect_free.len(),
            1,
            "expected one effect-free lint, got: {effect_free:?}"
        );
    }

    #[test]
    fn find_package_root_from_subdir() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = temp.path();
        std::fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let src = root.join("src");
        std::fs::create_dir_all(&src).unwrap();

        // Use the canonical form of root for the expected value: on macOS
        // `/tmp` resolves to `/private/tmp`; on Windows short/long path names
        // differ. `find_package_root` canonicalises internally, so the expected
        // value must do the same to match.
        let root_utf8 =
            camino::Utf8PathBuf::from_path_buf(beamtalk_core::paths::canonicalize(root).unwrap())
                .unwrap();
        let src_utf8 =
            camino::Utf8PathBuf::from_path_buf(beamtalk_core::paths::canonicalize(&src).unwrap())
                .unwrap();

        // From subdir, should find parent
        assert_eq!(find_package_root(&src_utf8), Some(root_utf8.clone()));

        // From root itself, should find it directly
        assert_eq!(find_package_root(&root_utf8), Some(root_utf8.clone()));
    }

    #[test]
    fn find_package_root_from_file() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = temp.path();
        std::fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let src = root.join("src");
        std::fs::create_dir_all(&src).unwrap();
        std::fs::write(src.join("foo.bt"), "Object subclass: Foo\n").unwrap();

        let file_utf8 = camino::Utf8PathBuf::from_path_buf(src.join("foo.bt")).unwrap();
        // Canonicalise root — see find_package_root_from_subdir for rationale.
        let root_utf8 =
            camino::Utf8PathBuf::from_path_buf(beamtalk_core::paths::canonicalize(root).unwrap())
                .unwrap();

        assert_eq!(find_package_root(&file_utf8), Some(root_utf8));
    }

    #[test]
    fn find_package_root_none_without_manifest() {
        let temp = tempfile::TempDir::new().unwrap();
        let dir = camino::Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        assert_eq!(find_package_root(&dir), None);
    }

    /// BT-7258: `lint` of a package leaves out a clone of another project below
    /// it, and `lint` of that clone doesn't.
    #[test]
    fn collect_lint_files_leaves_out_a_clone_of_another_project() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let write = |path: &str| {
            let file = root.join(path);
            std::fs::create_dir_all(file.parent().unwrap()).unwrap();
            std::fs::write(file, "").unwrap();
        };
        let files = |dir: &Utf8Path| {
            collect_lint_files(dir, dir.as_str())
                .unwrap()
                .0
                .iter()
                .map(|f| f.strip_prefix(&root).unwrap().as_str().replace('\\', "/"))
                .collect::<Vec<_>>()
        };
        for path in [
            "src/a.bt",
            "src/clone/.git/HEAD",
            "src/clone/b.bt",
            "work/clone/.git/HEAD",
            "work/clone/lib/c.bt",
        ] {
            write(path);
        }
        // In no package: every file below the directory, as before.
        assert_eq!(
            files(&root),
            ["src/a.bt", "src/clone/b.bt", "work/clone/lib/c.bt"]
        );

        write("beamtalk.toml");
        assert_eq!(files(&root), ["src/a.bt", "src/clone/b.bt"]);
        assert_eq!(files(&root.join("work/clone")), ["work/clone/lib/c.bt"]);

        // The same from a directory above the package, where a clone in no
        // package is checked too.
        write("above/app/beamtalk.toml");
        write("above/app/src/d.bt");
        write("above/app/clone/.git/HEAD");
        write("above/app/clone/lib/e.bt");
        write("above/loose/.git/HEAD");
        write("above/loose/f.bt");
        std::fs::remove_file(root.join("beamtalk.toml")).unwrap();
        assert_eq!(
            files(&root.join("above")),
            ["above/app/src/d.bt", "above/loose/f.bt"]
        );
        std::fs::remove_dir_all(root.join("above")).unwrap();
        write("beamtalk.toml");

        // A clone with a package of its own is checked as that package (BT-7096).
        write("work/clone/beamtalk.toml");
        assert_eq!(
            files(&root),
            ["src/a.bt", "src/clone/b.bt", "work/clone/lib/c.bt"]
        );
    }

    /// `find_package_root` must work for relative paths like `test/`
    /// by canonicalizing the start path.
    ///
    /// Serialized on `cwd` because it temporarily mutates the process working
    /// directory, matching the convention used by tests in `run.rs` / `test.rs`.
    #[test]
    #[serial_test::serial(cwd)]
    fn find_package_root_canonicalizes_relative_paths() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = temp.path();
        std::fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        let test_dir = root.join("test");
        std::fs::create_dir_all(&test_dir).unwrap();

        // Run the check from the package root with a relative argument.
        let relative = camino::Utf8PathBuf::from("test");
        let found = beamtalk_workspace::test_cwd::with_cwd(root, || find_package_root(&relative));

        let expected =
            camino::Utf8PathBuf::from_path_buf(beamtalk_core::paths::canonicalize(root).unwrap())
                .unwrap();
        assert_eq!(found, Some(expected));
    }

    fn package_with(files: &[(&str, &str)]) -> (tempfile::TempDir, Utf8PathBuf) {
        let temp = tempfile::TempDir::new().unwrap();
        // Canonical root: the pipeline reports the canonical spelling of
        // package files (`/private/var/...` on macOS, `\\?\C:\...` with
        // long names on Windows), so expected paths must start from it.
        let root =
            Utf8PathBuf::from_path_buf(beamtalk_core::paths::canonicalize(temp.path()).unwrap())
                .unwrap();
        std::fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        std::fs::create_dir_all(root.join("src")).unwrap();
        for (name, text) in files {
            std::fs::write(root.join("src").join(name), text).unwrap();
        }
        (temp, root)
    }

    /// BT-7096: each nested package's files, without its `stubs/`, are a group
    /// of their own; a package in a nested one too.
    #[test]
    fn split_by_package_groups_files_by_their_nearest_manifest() {
        let (_temp, root) = package_with(&[("a.bt", "Object subclass: A\n")]);
        for dir in ["bench/node", "bench/node/deeper"] {
            let dir = root.join(dir);
            for sub in ["src", "stubs"] {
                std::fs::create_dir_all(dir.join(sub)).unwrap();
                std::fs::write(dir.join(sub).join("b.bt"), "Object subclass: B\n").unwrap();
            }
            std::fs::write(dir.join("beamtalk.toml"), "[package]\nname = \"n\"\n").unwrap();
            for sub in ["native", "native/include", "priv", "_build/deps/d/native"] {
                std::fs::create_dir_all(dir.join(sub)).unwrap();
                std::fs::write(dir.join(sub).join("n.erl"), "-module(n).\n").unwrap();
            }
        }
        let native = |path: &Utf8Path| collect_lint_files(path, path.as_str()).unwrap().1;
        let nested_native = [
            root.join("bench/node/deeper/native/n.erl"),
            root.join("bench/node/native/n.erl"),
        ];
        assert_eq!(native(&root), nested_native);
        assert_eq!(native(&root.join("bench")), nested_native);
        assert_eq!(native(&root.join("bench/node")).len(), 2);
        let groups = |path: &Utf8Path| {
            let (files, _) = collect_lint_files(path, path.as_str()).unwrap();
            split_by_package(path, files)
        };
        let group = |dir: &str, file: &str, nested| PackageTargets {
            lint_path: root.join(dir),
            source_files: vec![root.join(dir).join("src").join(file)],
            nested,
        };
        let below = [
            group("bench/node", "b.bt", true),
            group("bench/node/deeper", "b.bt", true),
        ];
        let [own, rest @ ..] = &groups(&root)[..] else {
            panic!("no group")
        };
        assert_eq!(own.source_files, [root.join("src/a.bt")]);
        assert_eq!((own.lint_path.as_path(), own.nested), (&*root, false));
        assert_eq!(rest, below);
        // No file of the linted directory's own.
        assert_eq!(groups(&root.join("bench")), below);
        // The linted package is not nested in itself.
        assert!(!groups(&root.join("bench/node"))[0].nested);
    }

    /// `stubs/` stays excluded when the package is reached through a
    /// non-canonical path (here a symlink; on macOS `/var` vs
    /// `/private/var`, on Windows an 8.3 name). The walk yields the
    /// caller's spelling and `find_package_root` the canonical one, so a
    /// plain `starts_with` let the stubs in as lint targets.
    #[cfg(unix)]
    #[test]
    fn collect_lint_files_excludes_stubs_via_symlinked_root() {
        let (_temp, root) = package_with(&[("a.bt", "Object subclass: A\n")]);
        std::fs::create_dir_all(root.join("stubs")).unwrap();
        std::fs::write(root.join("stubs").join("s.bt"), "class Foo { @@@@ }").unwrap();
        let link_dir = tempfile::TempDir::new().unwrap();
        let link = Utf8PathBuf::from_path_buf(link_dir.path().join("pkg")).unwrap();
        std::os::unix::fs::symlink(root.as_std_path(), link.as_std_path()).unwrap();

        let (files, _) = collect_lint_files(&link, link.as_str()).unwrap();
        assert!(
            files.iter().all(|f| !f.as_str().contains("stubs")),
            "stubs/ must not be lint targets: {files:?}"
        );
        assert!(
            files.iter().any(|f| f.as_str().ends_with("a.bt")),
            "{files:?}"
        );
    }

    #[test]
    fn complete_package_parse_is_project_complete() {
        let (_temp, root) = package_with(&[("a.bt", "Object subclass: A\n")]);
        let target = root.join("src").join("a.bt");
        let sources = parse_package_sources(&root, &[target], |f, _, e| panic!("{f}: {e}"));
        assert_eq!(
            sources.scope.knowledge_scope,
            KnowledgeScope::ProjectComplete
        );
        assert_eq!(sources.targets.len(), 1);
    }

    /// The unresolved-class messages of a package that names `Gone` in `a.bt`
    /// and also has `other_files`.
    fn unknown_in_package(other_files: &[(&str, &str)], missing_dependencies: bool) -> Vec<String> {
        let mut files = vec![("a.bt", "Object subclass: A\n  go => Gone new\n")];
        files.extend(other_files);
        let (_temp, root) = package_with(&files);
        let target = root.join("src").join("a.bt");
        let sources = parse_package_sources(&root, &[target], |f, _, e| panic!("{f}: {e}"));
        let dependencies = DependencyMetadata {
            missing_dependencies,
            ..DependencyMetadata::default()
        };
        let mut found = Vec::new();
        analyse_package(sources, dependencies, None, |file| {
            found.extend(
                file.diagnostics
                    .iter()
                    .filter(|d| d.message.contains("No class is called"))
                    .map(|d| d.message.to_string()),
            );
        });
        found
    }

    #[test]
    fn one_class_package_reports_an_unknown_class() {
        let found = unknown_in_package(&[], false);
        assert_eq!(found.len(), 1, "{found:?}");
    }

    /// The name may be a class of the dependency that is not there to read.
    #[test]
    fn a_missing_dependency_reports_no_unknown_class() {
        for other_files in [&[][..], &[("b.bt", "Object subclass: B\n")]] {
            let found = unknown_in_package(other_files, true);
            assert!(found.is_empty(), "{other_files:?}: {found:?}");
        }
    }

    /// The parser drops a class whose header it cannot read.
    #[test]
    fn a_package_file_with_parse_errors_reports_no_unknown_class() {
        let found = unknown_in_package(&[("b.bt", "Collection(E subclass: Gone\n")], false);
        assert!(found.is_empty(), "{found:?}");
    }

    /// An unreadable package file leaves Pass 1 without some of the
    /// package's classes, so the scope must not claim `ProjectComplete`
    /// (MCP `lint` reports the file and carries on; BT-4585 review).
    #[test]
    fn unreadable_package_file_makes_the_scope_incomplete() {
        let (_temp, root) = package_with(&[("a.bt", "Object subclass: A\n")]);
        // Not UTF-8, so `read_to_string` fails even for root (which
        // bypasses permission bits).
        std::fs::write(root.join("src").join("b.bt"), [0xff, 0xfe, 0xfd]).unwrap();
        let target = root.join("src").join("a.bt");
        let mut unreadable = Vec::new();
        let sources = parse_package_sources(&root, &[target], |f, is_target, _| {
            unreadable.push((f.to_path_buf(), is_target));
        });
        assert_eq!(
            unreadable,
            vec![(root.join("src").join("b.bt"), false)],
            "the dangling file should be reported as an unreadable non-target"
        );
        assert_eq!(sources.scope.knowledge_scope, KnowledgeScope::Incomplete);
        assert_eq!(sources.targets.len(), 1);
    }

    /// BT-5251: a `native/test/` helper is known to `test/*.bt` but not to
    /// `src/*.bt`, in lint.
    #[test]
    fn test_helpers_known_to_test_files_only() {
        if !beamtalk_core::ffi_type_specs::collect_installed_erlang_modules().check_enabled() {
            return; // no OTP: the unresolved_ffi check is off
        }
        let call = "Object subclass: Probe\n  run => (Erlang bt5251_helper) ping\n";
        let (_temp, root) = package_with(&[("probe.bt", call)]);
        std::fs::create_dir_all(root.join("test")).unwrap();
        std::fs::write(
            root.join("test").join("probe_test.bt"),
            call.replace("Probe", "ProbeTest"),
        )
        .unwrap();
        std::fs::create_dir_all(root.join("native").join("test")).unwrap();
        std::fs::write(
            root.join("native").join("test").join("bt5251_helper.erl"),
            "-module(bt5251_helper).\n",
        )
        .unwrap();

        let targets = vec![
            root.join("src").join("probe.bt"),
            root.join("test").join("probe_test.bt"),
        ];
        let sources = parse_package_sources(&root, &targets, |f, _, e| panic!("{f}: {e}"));
        let mut flagged = Vec::new();
        analyse_package(sources, DependencyMetadata::default(), None, |lint| {
            let hit = lint
                .diagnostics
                .iter()
                .any(|d| d.message.contains("bt5251_helper"));
            flagged.push((lint.path.file_name().unwrap().to_string(), hit));
        });
        flagged.sort();
        assert_eq!(
            flagged,
            vec![
                ("probe.bt".to_string(), true),
                ("probe_test.bt".to_string(), false)
            ],
            "src/ must still flag the helper; test/ must not"
        );
    }

    /// BT-7491: what a workspace has not written counts as if it had.
    #[test]
    fn unsaved_files_are_checked_as_they_will_be_written() {
        let (_temp, root) = package_with(&[
            ("clean.bt", "Object subclass: Clean\n  run => New new run\n"),
            ("gone.bt", "Object subclass: Gone\n  run => (1)\n"),
        ]);
        let src = root.join("src");
        let mut unsaved = UnsavedSources::default();
        unsaved.insert(src.join("gone.bt").as_std_path(), None);
        unsaved.insert(
            src.join("new.bt").as_std_path(),
            Some("Value subclass: New\n  run => (2)\n".to_string()),
        );
        let findings = |path: &Utf8Path| {
            let (files, _) = collect_unsaved_lint_files(path, path.as_str(), &unsaved).unwrap();
            let sources =
                parse_unsaved_package_sources(path, &files, &unsaved, |f, _, e| panic!("{f}: {e}"));
            let mut found = Vec::new();
            analyse_package(sources, DependencyMetadata::default(), None, |lint| {
                let file = lint.path.file_name().unwrap();
                found.extend(
                    lint.diagnostics
                        .iter()
                        .map(|d| format!("{file}: {}", d.message)),
                );
                found.sort();
            });
            found
        };
        assert_eq!(findings(&src), ["new.bt: unnecessary parentheses"]);
        assert_eq!(
            findings(&src.join("new.bt")),
            ["new.bt: unnecessary parentheses"]
        );
        // The class that isn't on disk is known to the file that uses it.
        assert!(findings(&src.join("clean.bt")).is_empty());
    }

    /// The span of a collision counts in the text that was parsed.
    #[test]
    fn an_alias_collision_is_shown_in_the_unsaved_text() {
        let (_temp, root) = package_with(&[("size.bt", "on disk")]);
        let file = root.join("src").join("size.bt");
        let collision = beamtalk_core::semantic_analysis::AliasCollision {
            file: Some(file.as_str().into()),
            alias: "Size".into(),
            diagnostic: Diagnostic::warning("twice", beamtalk_core::span::Span::new(0, 1)),
        };
        let mut unsaved = UnsavedSources::default();
        let text = |unsaved: &UnsavedSources| alias_collision_report_target(&collision, unsaved).1;
        assert_eq!(text(&unsaved), "on disk");
        unsaved.insert(file.as_std_path(), Some("unsaved".to_string()));
        assert_eq!(text(&unsaved), "unsaved");
    }

    // --- the `long-line` lint (BT-6344) ---

    /// A class whose one method has a comment of `columns` columns.
    fn class_with_comment(columns: usize) -> String {
        let comment = format!(
            "// {}",
            "word "
                .repeat(columns)
                .chars()
                .take(columns - 3)
                .collect::<String>()
        );
        format!("Object subclass: Probe\n  {comment}\n  run => 1\n")
    }

    /// The `long-line` diagnostics `beamtalk lint` reports for `source` in a
    /// package whose manifest is `manifest`.
    fn long_lines(manifest: &str, source: &str) -> Vec<Diagnostic> {
        let (_temp, root) = package_with(&[("probe.bt", source)]);
        std::fs::write(root.join("beamtalk.toml"), manifest).unwrap();
        let targets = vec![root.join("src").join("probe.bt")];
        let sources = parse_package_sources(&root, &targets, |f, _, e| panic!("{f}: {e}"));
        let mut found = Vec::new();
        analyse_package(sources, DependencyMetadata::default(), None, |lint| {
            found.extend(
                lint.diagnostics
                    .into_iter()
                    .filter(|d| d.category == Some(DiagnosticCategory::LongLine)),
            );
        });
        found
    }

    const PKG: &str = "[package]\nname = \"pkg\"\nversion = \"0.1.0\"\n";

    #[test]
    fn long_line_warns_at_the_default_and_follows_the_manifests_line_length() {
        // 110 columns, indent included: over the default 100.
        let source = class_with_comment(108);
        let found = long_lines(PKG, &source);
        assert_eq!(found.len(), 1, "{found:?}");
        assert_eq!(found[0].severity, Severity::Warning);
        assert!(
            found[0].message.contains("over the 100-column limit"),
            "{}",
            found[0].message
        );

        let wide = format!("{PKG}\n[format]\nline-length = 120\n");
        assert!(
            long_lines(&wide, &source).is_empty(),
            "120 columns holds the line"
        );

        let narrow = format!("{PKG}\n[format]\nline-length = 80\n");
        let found = long_lines(&narrow, &class_with_comment(90));
        assert_eq!(found.len(), 1, "{found:?}");
        assert!(
            found[0].message.contains("over the 80-column limit"),
            "{}",
            found[0].message
        );
        assert!(
            found[0].message.contains("column 81"),
            "{}",
            found[0].message
        );
    }

    #[test]
    fn long_line_can_be_switched_off_or_escalated_in_diagnostics() {
        let source = class_with_comment(108);
        let off = format!("{PKG}\n[diagnostics]\nlong-line = \"off\"\n");
        assert!(long_lines(&off, &source).is_empty());
        let error = format!("{PKG}\n[diagnostics]\nlong-line = \"error\"\n");
        let found = long_lines(&error, &source);
        assert_eq!(found.len(), 1);
        assert_eq!(found[0].severity, Severity::Error);
    }

    #[test]
    fn long_line_does_not_fail_the_lint_gate() {
        let (_temp, root) = package_with(&[("probe.bt", &class_with_comment(108))]);
        let targets = vec![root.join("src").join("probe.bt")];
        let sources = parse_package_sources(&root, &targets, |f, _, e| panic!("{f}: {e}"));
        let mut gate = LintGate::default();
        analyse_package(sources, DependencyMetadata::default(), None, |lint| {
            for d in &lint.diagnostics {
                gate.count(d);
            }
        });
        assert!(
            !gate.fails(false),
            "a warning is shown, not a failure: {gate:?}"
        );
    }
}
