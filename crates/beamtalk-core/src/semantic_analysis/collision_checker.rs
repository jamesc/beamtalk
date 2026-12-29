// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Cross-package class collision detection (ADR 0070 Phase 3).
//!
//! **DDD Context:** Semantic Analysis
//!
//! Detects when two packages of the resolved dependency graph define the same
//! class name, and enforces stdlib class name reservation for dependencies.
//!
//! Every clash is **eager** (BT-5800, amending ADR 0070 Section 3): the runtime
//! class registry is keyed by bare class name, so any two packages defining one
//! name is a silent replacement at runtime, whether or not code names it.
//! [`check_package_class_names`] is the one entry point every surface calls.
//! The use-site check ([`check_collision_at_use_sites`]) remains for callers
//! that see only a dependency registry, where it adds the qualified-name hint.
//!
//! **References:**
//! - `docs/ADR/0070-package-namespaces-and-dependencies.md` Section 3

use std::collections::{HashMap, HashSet};

use ecow::EcoString;

use crate::ast::{Expression, Module};
use crate::ast_walker;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, ClassInfo};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};

/// A record of which package exports a given class name.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassExport {
    /// The package that exports this class.
    pub package: String,
    /// The compiled BEAM module name (e.g. `bt@json@parser`).
    pub module_name: String,
    /// Whether this export comes from a direct dependency (`true`) or a
    /// transitive dependency (`false`).
    pub is_direct: bool,
    /// For transitive dependencies, the chain of direct dependencies through
    /// which this package is reached. E.g., if `my_app` depends on `json`
    /// which depends on `utils`, then for `utils` this would be `["json"]`.
    /// Empty for direct dependencies.
    pub via_chain: Vec<String>,
}

/// Registry of class names exported by dependencies, indexed by class name.
///
/// When a class name maps to more than one entry, it is ambiguous and must
/// be referenced with a package qualifier (`json@Parser`).
#[derive(Debug, Clone, Default)]
pub struct DependencyRegistry {
    /// Maps unqualified class names to their exporting packages.
    /// A class with 2+ entries is ambiguous.
    exports: HashMap<String, Vec<ClassExport>>,
}

impl DependencyRegistry {
    /// Creates a new empty registry.
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns true if the registry has any entries.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.exports.is_empty()
    }

    /// Registers a class exported by a direct dependency.
    pub fn register(&mut self, class_name: &str, package: &str, module_name: &str) {
        self.register_with_transitivity(class_name, package, module_name, true, Vec::new());
    }

    /// Registers a class exported by a dependency with transitivity metadata.
    ///
    /// `is_direct` indicates whether this is a direct dependency (`true`) or
    /// transitive (`false`). `via_chain` lists the intermediate packages for
    /// transitive dependencies (e.g., `["json"]` if reached through `json`).
    pub fn register_with_transitivity(
        &mut self,
        class_name: &str,
        package: &str,
        module_name: &str,
        is_direct: bool,
        via_chain: Vec<String>,
    ) {
        self.exports
            .entry(class_name.to_string())
            .or_default()
            .push(ClassExport {
                package: package.to_string(),
                module_name: module_name.to_string(),
                is_direct,
                via_chain,
            });
    }

    /// Returns the packages that export the given class name, if any.
    #[must_use]
    pub fn lookup(&self, class_name: &str) -> Option<&[ClassExport]> {
        self.exports.get(class_name).map(Vec::as_slice)
    }

    /// Returns true if the given class name is ambiguous (exported by 2+ packages).
    #[must_use]
    pub fn is_ambiguous(&self, class_name: &str) -> bool {
        self.exports.get(class_name).is_some_and(|exports| {
            declared_by_multiple_packages(exports.iter().map(|e| Some(e.package.as_str())))
        })
    }

    /// Returns all class names that are exported by dependencies, sorted so
    /// diagnostics emitted per class come out in a stable order (BT-5184).
    #[must_use]
    pub fn all_class_names(&self) -> Vec<&str> {
        let mut names: Vec<&str> = self.exports.keys().map(String::as_str).collect();
        names.sort_unstable();
        names
    }
}

/// The one "exported by more than one package" rule (ADR 0070 Phase 3),
/// shared by [`DependencyRegistry::is_ambiguous`] and
/// [`shadowed_class_names`]: `packages` lists the declaring package of every
/// declaration of a single class name (`None` for a package-less unit — a
/// REPL workspace class or a single-file build), and the name is ambiguous
/// when they name two or more distinct packages. Repeated declarations from
/// one package (e.g. a class duplicated across a package's own files,
/// BT-3679) are one package's export, not a collision.
fn declared_by_multiple_packages<'a>(packages: impl IntoIterator<Item = Option<&'a str>>) -> bool {
    let mut packages = packages.into_iter();
    let Some(first) = packages.next() else {
        return false;
    };
    packages.any(|package| package != first)
}

/// BT-4151: the class names declared by more than one package among
/// `declarations` — `(class name, declaring package)` pairs, the package
/// `None` for a package-less unit.
///
/// The runtime class registry is keyed by bare class name, so two packages'
/// same-named classes (legal under qualified references, `json@Parser` +
/// `xml@Parser`) collide when both load: last-wins, with only a
/// `record_class_collision_warning`. In such a node an instance's
/// `'$beamtalk_class'` tag cannot say which package's class built it, so
/// anything that pins one package's module at compile time (codegen's
/// sealed-Value direct dispatch, BT-4151, and its class-reference direct
/// calls and constructors, BT-4271) would diverge from dynamic
/// dispatch, which follows load order. Callers pass every class
/// declaration their compilation scope can see — dependencies' and the
/// unit's own — and treat each name returned here as unresolvable to a
/// single module.
#[must_use]
pub fn shadowed_class_names<'a>(
    declarations: impl IntoIterator<Item = (&'a str, Option<&'a str>)>,
) -> ShadowedClassNames {
    let mut packages_by_class: HashMap<&'a str, Vec<Option<&'a str>>> = HashMap::new();
    for (class_name, package) in declarations {
        packages_by_class
            .entry(class_name)
            .or_default()
            .push(package);
    }
    packages_by_class
        .into_iter()
        .filter(|(_, packages)| declared_by_multiple_packages(packages.iter().copied()))
        .map(|(class_name, _)| EcoString::from(class_name))
        .collect()
}

/// BT-4283: [`shadowed_class_names`] over one compilation scope — the
/// `pre_loaded` class declarations a producer hands in (every
/// cross-file/dependency/ambient declaration it can see) plus `module`'s own
/// classes, declared by `own_package`. The one place that turns a scope into
/// the shadowed set: the codegen driver and [`analyse_full`] both call it,
/// and the result reaches every consumer through
/// [`ClassHierarchy::is_shadowed_class`] (codegen's `is_shadowed_class` gate
/// reads the same [`ShadowedClassNames::is_shadowed`]).
///
/// A pre-loaded entry for one of `module`'s own classes is usually that same
/// class seen from outside (its Pass 1 info, or its live entry on a REPL
/// reload), not a rival. It counts as the unit's own declaration when its
/// package is either name the unit goes by: `own_package`, or the package
/// `own_hierarchy` (built from `module`) records for that class — which can
/// differ, e.g. for `beamtalk test`'s unqualified `bt@<stem>` modules, whose
/// module name encodes no package while analysis stamps one (BT-4152).
///
/// [`analyse_full`]: crate::semantic_analysis::analyse_full
#[must_use]
pub fn shadowed_class_names_in_scope<'c>(
    pre_loaded: impl IntoIterator<Item = &'c ClassInfo>,
    module: &Module,
    own_package: Option<&str>,
    own_hierarchy: &ClassHierarchy,
) -> ShadowedClassNames {
    let is_own_declaration = |info: &ClassInfo| {
        module
            .classes
            .iter()
            .any(|class| class.name.name == info.name)
            && (info.package.as_deref() == own_package
                || own_hierarchy
                    .get_class(info.name.as_str())
                    .is_some_and(|own| own.package == info.package))
    };
    shadowed_class_names(
        pre_loaded
            .into_iter()
            .map(|info| {
                let package = if is_own_declaration(info) {
                    own_package
                } else {
                    info.package.as_deref()
                };
                (info.name.as_str(), package)
            })
            .chain(
                module
                    .classes
                    .iter()
                    .map(|class| (class.name.name.as_str(), own_package)),
            ),
    )
}

/// The class names declared by more than one package in a compilation scope
/// ([`shadowed_class_names`], BT-4151): each is one last-wins runtime class,
/// so no compile-time verdict about it may assume a single package's class.
///
/// [`Self::is_shadowed`] is THE shadowing predicate (BT-4283): codegen's
/// `is_shadowed_class` gate and [`ClassHierarchy::is_shadowed_class`] (read by
/// the block-escape validators and lints) both answer through it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct ShadowedClassNames(HashSet<EcoString>);

impl ShadowedClassNames {
    /// Whether `class_name` is declared by more than one package in scope.
    #[must_use]
    pub fn is_shadowed(&self, class_name: &str) -> bool {
        self.0.contains(class_name)
    }

    /// These names and `more`.
    #[must_use]
    pub fn with<'a>(mut self, more: impl IntoIterator<Item = &'a str>) -> Self {
        self.0.extend(more.into_iter().map(EcoString::from));
        self
    }

    /// Whether no class name in scope is shadowed.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
}

impl FromIterator<EcoString> for ShadowedClassNames {
    fn from_iter<I: IntoIterator<Item = EcoString>>(iter: I) -> Self {
        Self(iter.into_iter().collect())
    }
}

/// Build a `DependencyRegistry` from per-dependency class module indexes.
///
/// Each entry in `dep_indexes` is `(package_name, class_module_index)` where
/// `class_module_index` maps class names to their compiled BEAM module names.
///
/// All dependencies are treated as direct (no transitive metadata).
/// Use [`build_dependency_registry_with_graph`] for transitive dep tracking.
#[must_use]
#[allow(clippy::implicit_hasher)]
pub fn build_dependency_registry(
    dep_indexes: &[(String, HashMap<String, String>)],
) -> DependencyRegistry {
    let mut registry = DependencyRegistry::new();
    for (package, index) in dep_indexes {
        for (class_name, module_name) in index {
            registry.register(class_name, package, module_name);
        }
    }
    registry
}

/// Information about a resolved dependency, including transitivity metadata.
#[derive(Debug, Clone)]
pub struct DepInfo {
    /// The package name.
    pub name: String,
    /// Maps class names to compiled BEAM module names.
    pub class_module_index: HashMap<String, String>,
    /// Whether this is a direct dependency of the root package.
    pub is_direct: bool,
    /// For transitive deps, the chain of packages through which this dep is reached.
    /// E.g., `["json"]` if the root depends on `json` which depends on this package.
    pub via_chain: Vec<String>,
}

/// Build a `DependencyRegistry` from dependency info that includes
/// transitivity metadata (ADR 0070 Phase 3).
///
/// This variant tracks whether each class export comes from a direct or
/// transitive dependency, enabling the W0302 warning for transitive dep usage.
#[must_use]
pub fn build_dependency_registry_with_graph(dep_infos: &[DepInfo]) -> DependencyRegistry {
    let mut registry = DependencyRegistry::new();
    for dep in dep_infos {
        for (class_name, module_name) in &dep.class_module_index {
            registry.register_with_transitivity(
                class_name,
                &dep.name,
                module_name,
                dep.is_direct,
                dep.via_chain.clone(),
            );
        }
    }
    registry
}

/// Check for stdlib reservation violations from dependencies.
///
/// Emits an error for each dependency class whose name matches a reserved
/// stdlib class name (e.g., `Integer`, `String`, `Actor`). This is checked
/// eagerly — unlike collision detection, stdlib reservation violations are
/// always reported, even if the name is never referenced.
///
/// Returns diagnostics with a synthetic span (0, 0) since the offending
/// class definition is in a dependency, not in the current compilation unit.
pub fn check_stdlib_reservation(registry: &DependencyRegistry, diagnostics: &mut Vec<Diagnostic>) {
    for class_name in registry.all_class_names() {
        if ClassHierarchy::is_runtime_protected_class(class_name)
            && let Some(exports) = registry.lookup(class_name)
        {
            for export in exports {
                diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "Dependency '{}' exports class `{}` which conflicts with a \
                                 stdlib class name. Stdlib class names are reserved.",
                            export.package, class_name
                        ),
                        Span::new(0, 0),
                    )
                    .with_hint(format!(
                        "The dependency must rename its `{class_name}` class. \
                             Stdlib names like `{class_name}` cannot be shadowed by dependencies."
                    )),
                );
            }
        }
    }
}

/// BT-5890: check that no dependency declares a protocol named like a stdlib
/// protocol. Eager, like [`check_stdlib_reservation`]: reported whether or not
/// anything names the protocol. Diagnostics carry a synthetic span (0, 0) and
/// name the dependency, which is where the fix is.
pub fn check_stdlib_protocol_reservations_in_dependencies<'a>(
    dep_protocols: impl IntoIterator<Item = (&'a str, &'a str)>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (package, protocol_name) in dep_protocols {
        if super::stdlib_protocols::is_reserved_stdlib_protocol_name(protocol_name) {
            let mut diag = super::validators::stdlib_protocol_reservation_diagnostic(
                protocol_name,
                Span::new(0, 0),
            );
            diag.message = format!(
                "Dependency '{package}' declares protocol `{protocol_name}`, \
                 but `{protocol_name}` is a stdlib protocol; the dependency must rename it"
            )
            .into();
            diagnostics.push(diag);
        }
    }
}

/// A package's class, with every file that declares it (a class declared in
/// several files of one package, BT-3679, names each).
pub type DeclaredClass = (String, Vec<String>);

/// Resolves the file a dependency's export of a class is declared in, for the
/// message. `None` falls back to the export's module name.
pub type ExportFileResolver<'a> = &'a dyn Fn(&ClassExport, &str) -> Option<String>;

/// The first export of each package, ordered by package name: a package that
/// exports one name from two of its own files is one package. The order is the
/// packages', not the registry's, so every surface — whichever order it walks
/// the dependency graph in — prints the same text (BT-5800).
fn first_export_per_package(exports: &[ClassExport]) -> Vec<&ClassExport> {
    let mut packages: Vec<&ClassExport> = Vec::new();
    for export in exports {
        if !packages.iter().any(|p| p.package == export.package) {
            packages.push(export);
        }
    }
    packages.sort_by(|a, b| a.package.cmp(&b.package));
    packages
}

/// `'pkg' (pkg@Class, via 'a' -> 'b', declared in <file>)`'s inner part.
fn describe_export(export: &ClassExport, class_name: &str, file: Option<&str>) -> String {
    let package = &export.package;
    let mut parts = vec![format!("{package}@{class_name}")];
    if !export.via_chain.is_empty() {
        parts.push(format!("via '{}'", export.via_chain.join("' -> '")));
    }
    parts.push(format!(
        "declared in {}",
        file.unwrap_or(export.module_name.as_str())
    ));
    parts.join(", ")
}

/// BT-5800: the one class-name check over a resolved package graph (ADR 0070
/// Section 3), shared by every surface — `build`/`check`/`test`, a dependency's
/// own compile, REPL `load_project` and LSP diagnostics — so each reports the
/// same errors with the same text. It collects, before the caller fails:
///
/// 1. stdlib reservation ([`check_stdlib_reservation`]);
/// 2. a class of `own_classes` sharing its name with a class a dependency
///    (direct or transitive) exports;
/// 3. a class name defined by two or more dependencies in the graph —
///    including a dependency and one of its own dependencies — whether or not
///    any code names it.
///
/// The runtime class registry is keyed by bare class name and the module
/// loaded last wins ([`shadowed_class_names`]), so each of 2 and 3 is a silent
/// replacement at runtime. `own_classes` pairs each class with **every** file
/// that declares it, as it should appear in the message; `export_file` names
/// the file a dependency's export is declared in. Diagnostics carry a synthetic
/// span (0, 0): the clash is between packages, not at a point in one file.
///
/// **References:** ADR 0070 Section 3
pub fn check_package_class_names(
    own_classes: &[DeclaredClass],
    registry: &DependencyRegistry,
    export_file: ExportFileResolver<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    check_stdlib_reservation(registry, diagnostics);
    check_project_dependency_collisions(own_classes, registry, export_file, diagnostics);
    check_dependency_collisions(registry, export_file, diagnostics);
}

/// BT-5786: check that no project class shares its name with a class a
/// dependency (direct or transitive) exports. Part of
/// [`check_package_class_names`].
pub fn check_project_dependency_collisions(
    own_classes: &[DeclaredClass],
    registry: &DependencyRegistry,
    export_file: ExportFileResolver<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let mut own_classes: Vec<&DeclaredClass> = own_classes.iter().collect();
    own_classes.sort_unstable();
    for (class_name, files) in own_classes {
        let Some(exports) = registry.lookup(class_name) else {
            continue;
        };
        let declared_in = files.join(" and ");
        for export in first_export_per_package(exports) {
            let package = export.package.as_str();
            let file = export_file(export, class_name);
            let detail = describe_export(export, class_name, file.as_deref());
            // A transitive dependency is not in the project's manifest: the
            // dependency to remove is the direct one that brings it in.
            let removable = export.via_chain.first().map_or(package, String::as_str);
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Class '{class_name}' in {declared_in} is also defined by \
                         dependency '{package}' ({detail})"
                    ),
                    Span::new(0, 0),
                )
                .with_hint(format!(
                    "A running system has one class per name, so one '{class_name}' \
                     would silently replace the other. Rename the '{class_name}' in \
                     {declared_in}, or remove the dependency on '{removable}'."
                )),
            );
        }
    }
}

/// BT-5800: check that no two packages of the resolved dependency graph define
/// the same class name (ADR 0070 Section 3, amended). One error per class name,
/// naming every package and declaring file. Stdlib-reserved names are left to
/// [`check_stdlib_reservation`]. Part of [`check_package_class_names`].
pub fn check_dependency_collisions(
    registry: &DependencyRegistry,
    export_file: ExportFileResolver<'_>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class_name in registry.all_class_names() {
        if ClassHierarchy::is_runtime_protected_class(class_name) {
            continue;
        }
        let Some(exports) = registry.lookup(class_name) else {
            continue;
        };
        let packages = first_export_per_package(exports);
        if packages.len() < 2 {
            continue;
        }
        let described: Vec<String> = packages
            .iter()
            .map(|export| {
                let file = export_file(export, class_name);
                format!(
                    "'{}' ({})",
                    export.package,
                    describe_export(export, class_name, file.as_deref())
                )
            })
            .collect();
        // Removing one dependency is the way out; for a transitive one that is
        // the direct dependency bringing it in.
        let mut removable: Vec<String> = packages
            .iter()
            .map(|export| format!("'{}'", export.via_chain.first().unwrap_or(&export.package)))
            .collect();
        let mut seen = HashSet::new();
        removable.retain(|r| seen.insert(r.clone()));
        diagnostics.push(
            Diagnostic::error(
                format!(
                    "Class '{class_name}' is defined by more than one package in the \
                     dependency graph: {}",
                    described.join("; ")
                ),
                Span::new(0, 0),
            )
            .with_hint(format!(
                "A running system has one class per name, so one '{class_name}' \
                 would silently replace the other, even where no code names it. \
                 {}, or ask the package author to rename the class. Or rename it in your \
                 own copy of {}, and put the copy in its place under [overrides] in \
                 beamtalk.toml.",
                if let [only] = removable.as_slice() {
                    format!("Remove the dependency on {only}")
                } else {
                    format!(
                        "Remove one of the dependencies ({})",
                        removable.join(" or ")
                    )
                },
                packages
                    .iter()
                    .map(|export| format!("'{}'", export.package))
                    .collect::<Vec<_>>()
                    .join(" or ")
            )),
        );
    }
}

/// Check for ambiguous class references in a module.
///
/// Walks the AST looking for unqualified `ClassReference` expressions. When
/// the referenced class name is ambiguous (exported by 2+ packages), emits
/// an error suggesting qualified names.
///
/// References that already have a package qualifier (`json@Parser`) are not
/// checked — they are unambiguous by definition.
///
/// Also checks superclass references in class definitions.
pub fn check_collision_at_use_sites(
    module: &Module,
    registry: &DependencyRegistry,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if registry.is_empty() {
        return;
    }

    // Check superclass references in class definitions
    for class in &module.classes {
        if let Some(ref superclass) = class.superclass {
            // Only check unqualified superclass references
            if class.superclass_package.is_none() {
                check_ambiguous_reference(
                    superclass.name.as_str(),
                    superclass.span,
                    registry,
                    diagnostics,
                );
            }
        }
    }

    // Check standalone method definition targets (Tonel-style `Class >> method`)
    for standalone in &module.method_definitions {
        check_ambiguous_reference(
            standalone.class_name.name.as_str(),
            standalone.class_name.span,
            registry,
            diagnostics,
        );
    }

    // Walk all expressions looking for unqualified ClassReference nodes
    ast_walker::walk_module(module, &mut |expr| {
        if let Expression::ClassReference {
            name,
            package: None,
            span,
            ..
        } = expr
        {
            check_ambiguous_reference(name.name.as_str(), *span, registry, diagnostics);
        }
    });
}

/// Emit an error if the given class name is ambiguous in the dependency registry.
fn check_ambiguous_reference(
    class_name: &str,
    span: Span,
    registry: &DependencyRegistry,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Some(exports) = registry.lookup(class_name)
        && registry.is_ambiguous(class_name)
    {
        // A package that exports the name twice (e.g. from two of its own
        // files) is listed once, in first-registration order.
        let mut packages: Vec<&str> = Vec::new();
        for export in exports {
            if !packages.contains(&export.package.as_str()) {
                packages.push(export.package.as_str());
            }
        }

        let qualified_suggestions: Vec<String> = packages
            .iter()
            .map(|package| format!("{package}@{class_name}"))
            .collect();

        let note_lines: Vec<String> = packages
            .iter()
            .map(|package| {
                format!("'{class_name}' is defined in package '{package}' ({package}@{class_name})")
            })
            .collect();

        diagnostics.push(
            Diagnostic::error(
                format!("Class name '{class_name}' is exported by multiple dependencies"),
                span,
            )
            .with_hint(format!(
                "{}\nUse qualified name: {}",
                note_lines.join("\n"),
                qualified_suggestions.join(" or ")
            )),
        );
    }
}

/// Check for usage of classes from transitive (non-direct) dependencies.
///
/// When a class reference resolves to a package that is only a transitive
/// dependency (not declared in the root package's `[dependencies]`), this
/// emits a warning W0302 (or an error when `strict_deps` is `true`).
///
/// The warning message includes the "via" chain showing how the transitive
/// dependency is reached. For example:
///
/// ```text
/// warning[W0302]: Class 'StringUtils' is from transitive dependency 'utils' (via 'json')
///   = help: add 'utils' to [dependencies] in beamtalk.toml to make this explicit
/// ```
///
/// **References:** ADR 0070 Section 2
pub fn check_transitive_dep_usage(
    module: &Module,
    registry: &DependencyRegistry,
    strict_deps: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if registry.is_empty() {
        return;
    }

    // Check superclass references
    for class in &module.classes {
        if let Some(ref superclass) = class.superclass
            && class.superclass_package.is_none()
        {
            check_transitive_reference(
                superclass.name.as_str(),
                superclass.span,
                registry,
                strict_deps,
                diagnostics,
            );
        }
    }

    // Check standalone method definition targets
    for standalone in &module.method_definitions {
        check_transitive_reference(
            standalone.class_name.name.as_str(),
            standalone.class_name.span,
            registry,
            strict_deps,
            diagnostics,
        );
    }

    // Walk all expressions looking for unqualified ClassReference nodes
    ast_walker::walk_module(module, &mut |expr| {
        if let Expression::ClassReference {
            name,
            package: None,
            span,
            ..
        } = expr
        {
            check_transitive_reference(
                name.name.as_str(),
                *span,
                registry,
                strict_deps,
                diagnostics,
            );
        }
    });
}

/// Emit a warning (or error in strict mode) if the given class name comes
/// from a transitive dependency.
fn check_transitive_reference(
    class_name: &str,
    span: Span,
    registry: &DependencyRegistry,
    strict_deps: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Some(exports) = registry.lookup(class_name) {
        // Only check single-package exports (ambiguous names are handled by
        // check_collision_at_use_sites and would produce a confusing double error)
        if exports.len() == 1 {
            let export = &exports[0];
            if !export.is_direct {
                let via_desc = if export.via_chain.is_empty() {
                    String::new()
                } else {
                    format!(" (via '{}')", export.via_chain.join("' -> '"))
                };

                let message = format!(
                    "Class '{}' is from transitive dependency '{}'{}",
                    class_name, export.package, via_desc
                );

                let diag = if strict_deps {
                    Diagnostic::error(message, span)
                } else {
                    Diagnostic::warning(message, span).with_category(DiagnosticCategory::Type)
                };

                diagnostics.push(diag.with_hint(format!(
                    "Add '{}' to [dependencies] in beamtalk.toml to make this explicit",
                    export.package
                )));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::Severity;
    use crate::test_helpers::test_support::parse_bt;

    fn make_registry(entries: &[(&str, &str, &str)]) -> DependencyRegistry {
        let mut registry = DependencyRegistry::new();
        for (class, pkg, module) in entries {
            registry.register(class, pkg, module);
        }
        registry
    }

    // ── DependencyRegistry unit tests ─────────────────────────────────────

    #[test]
    fn empty_registry_has_no_ambiguity() {
        let registry = DependencyRegistry::new();
        assert!(!registry.is_ambiguous("Parser"));
        assert!(registry.is_empty());
    }

    #[test]
    fn single_export_is_not_ambiguous() {
        let registry = make_registry(&[("Parser", "json", "bt@json@parser")]);
        assert!(!registry.is_ambiguous("Parser"));
    }

    #[test]
    fn two_exports_same_name_is_ambiguous() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);
        assert!(registry.is_ambiguous("Parser"));
    }

    #[test]
    fn different_names_are_not_ambiguous() {
        let registry = make_registry(&[
            ("JsonParser", "json", "bt@json@json_parser"),
            ("XmlParser", "xml", "bt@xml@xml_parser"),
        ]);
        assert!(!registry.is_ambiguous("JsonParser"));
        assert!(!registry.is_ambiguous("XmlParser"));
    }

    #[test]
    fn same_package_registered_twice_is_not_ambiguous() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "json", "bt@json@sub@parser"),
        ]);
        assert!(!registry.is_ambiguous("Parser"));
    }

    // ── shadowed_class_names (BT-4151) ────────────────────────────────────

    #[test]
    fn shadowed_class_names_flags_two_packages() {
        let shadowed = shadowed_class_names([
            ("Parser", Some("json")),
            ("Parser", Some("xml")),
            ("Lexer", Some("json")),
        ]);
        assert_eq!(shadowed, ["Parser".into()].into_iter().collect());
    }

    #[test]
    fn shadowed_class_names_counts_package_less_unit_as_a_package() {
        // A workspace/single-file class sharing a name with a package's
        // class collides at runtime just the same.
        let shadowed = shadowed_class_names([("Parser", None), ("Parser", Some("json"))]);
        assert!(shadowed.is_shadowed("Parser"));
    }

    #[test]
    fn shadowed_class_names_ignores_repeats_from_one_package() {
        let shadowed = shadowed_class_names([
            ("Parser", Some("json")),
            ("Parser", Some("json")),
            ("Widget", None),
            ("Widget", None),
        ]);
        assert!(shadowed.is_empty(), "{shadowed:?}");
    }

    // ── check_project_dependency_collisions (BT-5786) ─────────────────────

    fn own(classes: &[(&str, &[&str])]) -> Vec<DeclaredClass> {
        classes
            .iter()
            .map(|(name, files)| {
                (
                    (*name).to_string(),
                    files.iter().map(|f| (*f).to_string()).collect(),
                )
            })
            .collect()
    }

    fn project_collisions(
        own_classes: &[(&str, &[&str])],
        registry: &DependencyRegistry,
    ) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        check_project_dependency_collisions(
            &own(own_classes),
            registry,
            &|_, _| None,
            &mut diagnostics,
        );
        diagnostics
    }

    fn messages(diagnostics: &[Diagnostic]) -> Vec<&str> {
        diagnostics.iter().map(|d| d.message.as_str()).collect()
    }

    #[test]
    fn project_class_named_like_a_direct_dependency_class_is_an_error() {
        let registry = make_registry(&[("Parser", "json", "bt@json@parser")]);
        let diagnostics = project_collisions(&[("Parser", &["src/parser.bt"])], &registry);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].severity,
            crate::source_analysis::Severity::Error
        );
        assert_eq!(
            diagnostics[0].message,
            "Class 'Parser' in src/parser.bt is also defined by dependency 'json' \
             (json@Parser, declared in bt@json@parser)"
        );
        assert!(
            diagnostics[0]
                .hint
                .as_deref()
                .is_some_and(|h| h.contains("remove the dependency on 'json'")),
            "{:?}",
            diagnostics[0].hint
        );
    }

    #[test]
    fn project_class_with_a_unique_name_is_not_an_error() {
        let registry = make_registry(&[("Parser", "json", "bt@json@parser")]);
        assert!(project_collisions(&[("Lexer", &["src/lexer.bt"])], &registry).is_empty());
    }

    #[test]
    fn project_class_clash_names_each_package_once() {
        // `json` exports `Parser` from two of its own files: one diagnostic
        // for `json`, one for `xml`.
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "json", "bt@json@sub@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);
        let diagnostics = project_collisions(&[("Parser", &["src/parser.bt"])], &registry);
        assert_eq!(
            messages(&diagnostics),
            [
                "Class 'Parser' in src/parser.bt is also defined by dependency 'json' \
                 (json@Parser, declared in bt@json@parser)",
                "Class 'Parser' in src/parser.bt is also defined by dependency 'xml' \
                 (xml@Parser, declared in bt@xml@parser)",
            ]
        );
    }

    /// BT-5800 point 4: a project class declared in several files names each.
    #[test]
    fn project_class_declared_in_several_files_names_every_file() {
        let registry = make_registry(&[("Parser", "json", "bt@json@parser")]);
        let diagnostics = project_collisions(&[("Parser", &["src/a.bt", "src/b.bt"])], &registry);
        assert_eq!(diagnostics.len(), 1);
        assert!(
            diagnostics[0]
                .message
                .starts_with("Class 'Parser' in src/a.bt and src/b.bt is also defined"),
            "{}",
            diagnostics[0].message
        );
    }

    #[test]
    fn project_class_clash_with_a_transitive_dependency_names_the_chain() {
        let registry = build_dependency_registry_with_graph(&[DepInfo {
            name: "utils".to_string(),
            class_module_index: HashMap::from([(
                "Parser".to_string(),
                "bt@utils@parser".to_string(),
            )]),
            is_direct: false,
            via_chain: vec!["json".to_string()],
        }]);
        let diagnostics = project_collisions(&[("Parser", &["src/parser.bt"])], &registry);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].message,
            "Class 'Parser' in src/parser.bt is also defined by dependency 'utils' \
             (utils@Parser, via 'json', declared in bt@utils@parser)"
        );
        // `utils` is not in the project's manifest; `json` is what to remove.
        assert!(
            diagnostics[0]
                .hint
                .as_deref()
                .is_some_and(|h| h.contains("remove the dependency on 'json'")),
            "{:?}",
            diagnostics[0].hint
        );
    }

    #[test]
    fn project_class_clashes_are_reported_in_name_order() {
        let registry = make_registry(&[
            ("Alpha", "json", "bt@json@alpha"),
            ("Zeta", "json", "bt@json@zeta"),
        ]);
        let diagnostics = project_collisions(
            &[("Zeta", &["src/zeta.bt"]), ("Alpha", &["src/alpha.bt"])],
            &registry,
        );
        assert!(diagnostics[0].message.starts_with("Class 'Alpha'"));
        assert!(diagnostics[1].message.starts_with("Class 'Zeta'"));
    }

    // ── check_dependency_collisions (BT-5800) ─────────────────────────────

    fn dependency_collisions(registry: &DependencyRegistry) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        check_dependency_collisions(registry, &|_, _| None, &mut diagnostics);
        diagnostics
    }

    /// BT-5800 point 1: two dependencies defining one class name are an error
    /// even though no code names the class (it was lazy, ADR 0070 §3).
    #[test]
    fn two_dependencies_defining_one_class_name_is_an_eager_error() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "utils", "bt@utils@parser"),
        ]);
        let diagnostics = dependency_collisions(&registry);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].severity,
            crate::source_analysis::Severity::Error
        );
        assert_eq!(
            diagnostics[0].message,
            "Class 'Parser' is defined by more than one package in the dependency \
             graph: 'json' (json@Parser, declared in bt@json@parser); \
             'utils' (utils@Parser, declared in bt@utils@parser)"
        );
        assert_eq!(
            diagnostics[0].hint.as_deref(),
            Some(
                "A running system has one class per name, so one 'Parser' would silently \
                 replace the other, even where no code names it. Remove one of the \
                 dependencies ('json' or 'utils'), or ask the package author to rename the \
                 class. Or rename it in your own copy of 'json' or 'utils', and put the copy \
                 in its place under [overrides] in beamtalk.toml."
            )
        );
    }

    #[test]
    fn dependency_clash_names_the_declaring_files_the_resolver_gives() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "utils", "bt@utils@parser"),
        ]);
        let mut diagnostics = Vec::new();
        check_dependency_collisions(
            &registry,
            &|export, _| Some(format!("{}/src/parser.bt", export.package)),
            &mut diagnostics,
        );
        assert!(
            diagnostics[0]
                .message
                .contains("declared in json/src/parser.bt")
                && diagnostics[0]
                    .message
                    .contains("declared in utils/src/parser.bt"),
            "{}",
            diagnostics[0].message
        );
    }

    #[test]
    fn dependency_clash_through_a_transitive_dependency_names_the_chain() {
        let registry = build_dependency_registry_with_graph(&[
            DepInfo {
                name: "json".to_string(),
                class_module_index: HashMap::from([(
                    "Parser".to_string(),
                    "bt@json@parser".to_string(),
                )]),
                is_direct: true,
                via_chain: Vec::new(),
            },
            DepInfo {
                name: "utils".to_string(),
                class_module_index: HashMap::from([(
                    "Parser".to_string(),
                    "bt@utils@parser".to_string(),
                )]),
                is_direct: false,
                via_chain: vec!["json".to_string()],
            },
        ]);
        let diagnostics = dependency_collisions(&registry);
        assert_eq!(diagnostics.len(), 1);
        assert!(
            diagnostics[0].message.contains("via 'json'"),
            "{}",
            diagnostics[0].message
        );
    }

    #[test]
    fn one_package_exporting_a_name_twice_is_not_a_dependency_clash() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "json", "bt@json@sub@parser"),
        ]);
        assert!(dependency_collisions(&registry).is_empty());
    }

    #[test]
    fn dependency_clash_leaves_a_reserved_stdlib_name_to_the_reservation_check() {
        let registry = make_registry(&[
            ("String", "pkg_a", "bt@pkg_a@string"),
            ("String", "pkg_b", "bt@pkg_b@string"),
        ]);
        assert!(dependency_collisions(&registry).is_empty());
    }

    // ── check_package_class_names (BT-5800 point 3) ───────────────────────

    /// A stdlib-reservation error no longer hides a clash: both are collected.
    #[test]
    fn package_class_names_collects_reservation_and_clash_errors_together() {
        let registry = make_registry(&[
            ("Integer", "math_ext", "bt@math_ext@integer"),
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "utils", "bt@utils@parser"),
        ]);
        let mut diagnostics = Vec::new();
        check_package_class_names(
            &own(&[("Parser", &["src/parser.bt"])]),
            &registry,
            &|_, _| None,
            &mut diagnostics,
        );
        let messages = messages(&diagnostics);
        assert!(
            messages
                .iter()
                .any(|m| m.contains("conflicts with a stdlib class name")),
            "{messages:?}"
        );
        assert_eq!(
            messages
                .iter()
                .filter(|m| m.starts_with("Class 'Parser' in src/parser.bt is also defined"))
                .count(),
            2,
            "{messages:?}"
        );
        assert!(
            messages
                .iter()
                .any(|m| m.starts_with("Class 'Parser' is defined by more than one package")),
            "{messages:?}"
        );
    }

    // ── build_dependency_registry ─────────────────────────────────────────

    #[test]
    fn build_registry_from_dep_indexes() {
        let deps = vec![
            (
                "json".to_string(),
                HashMap::from([("Parser".to_string(), "bt@json@parser".to_string())]),
            ),
            (
                "xml".to_string(),
                HashMap::from([("Parser".to_string(), "bt@xml@parser".to_string())]),
            ),
        ];

        let registry = build_dependency_registry(&deps);
        assert!(registry.is_ambiguous("Parser"));

        let exports = registry.lookup("Parser").unwrap();
        assert_eq!(exports.len(), 2);
    }

    // ── Stdlib reservation checks ─────────────────────────────────────────

    #[test]
    fn stdlib_reservation_error_for_protected_name() {
        let registry = make_registry(&[("Integer", "math_ext", "bt@math_ext@integer")]);
        let mut diagnostics = Vec::new();
        check_stdlib_reservation(&registry, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1);
        assert!(diagnostics[0].message.contains("Integer"));
        assert!(diagnostics[0].message.contains("math_ext"));
        assert_eq!(diagnostics[0].severity, Severity::Error);
    }

    #[test]
    fn stdlib_reservation_no_error_for_user_name() {
        let registry = make_registry(&[("MyParser", "json", "bt@json@my_parser")]);
        let mut diagnostics = Vec::new();
        check_stdlib_reservation(&registry, &mut diagnostics);
        assert!(diagnostics.is_empty());
    }

    #[test]
    fn stdlib_reservation_multiple_deps_same_protected_name() {
        let registry = make_registry(&[
            ("String", "pkg_a", "bt@pkg_a@string"),
            ("String", "pkg_b", "bt@pkg_b@string"),
        ]);
        let mut diagnostics = Vec::new();
        check_stdlib_reservation(&registry, &mut diagnostics);
        // Each offending export gets its own error
        assert_eq!(diagnostics.len(), 2);
    }

    // ── Collision detection at use sites ───────────────────────────────────

    #[test]
    fn collision_error_for_ambiguous_class_reference() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);

        // Source uses unqualified Parser
        let module = parse_bt("Parser new");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert_eq!(diagnostics.len(), 1);
        assert!(
            diagnostics[0]
                .message
                .contains("exported by multiple dependencies")
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        // Hint should suggest qualified names
        let hint = diagnostics[0].hint.as_deref().unwrap_or("");
        assert!(
            hint.contains("json@Parser"),
            "hint should suggest json@Parser: {hint}"
        );
        assert!(
            hint.contains("xml@Parser"),
            "hint should suggest xml@Parser: {hint}"
        );
    }

    #[test]
    fn collision_hint_lists_a_package_registered_twice_once() {
        // BT-4271 ride-along: `json` exports `Parser` from two of its own
        // modules; the hint names each package once.
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "json", "bt@json@sub@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);

        let module = parse_bt("Parser new");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert_eq!(diagnostics.len(), 1);
        let hint = diagnostics[0].hint.as_deref().unwrap_or("");
        assert_eq!(
            hint,
            "'Parser' is defined in package 'json' (json@Parser)\n\
             'Parser' is defined in package 'xml' (xml@Parser)\n\
             Use qualified name: json@Parser or xml@Parser"
        );
    }

    #[test]
    fn no_collision_when_name_not_referenced() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);

        // Source does not use Parser at all
        let module = parse_bt("42 + 1");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert!(
            diagnostics.is_empty(),
            "No error when ambiguous name is never referenced"
        );
    }

    #[test]
    fn no_collision_for_single_export() {
        let registry = make_registry(&[("Helper", "utils", "bt@utils@helper")]);

        let module = parse_bt("Helper new");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert!(
            diagnostics.is_empty(),
            "No collision when class is exported by only one package"
        );
    }

    #[test]
    fn collision_in_superclass_reference() {
        let registry = make_registry(&[
            ("Base", "pkg_a", "bt@pkg_a@base"),
            ("Base", "pkg_b", "bt@pkg_b@base"),
        ]);

        let module = parse_bt("Base subclass: Derived\n  value => 1");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        // Should detect collision in superclass reference (exactly once)
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected exactly 1 collision diagnostic for superclass, got {}: {diagnostics:?}",
            diagnostics.len()
        );
        assert!(
            diagnostics[0]
                .message
                .contains("exported by multiple dependencies")
        );
    }

    #[test]
    fn no_collision_for_qualified_reference() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);

        // Source uses qualified json@Parser — no collision
        let module = parse_bt("json@Parser new");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert!(
            diagnostics.is_empty(),
            "No collision for qualified class reference: {diagnostics:?}"
        );
    }

    #[test]
    fn collision_in_standalone_method_target() {
        let registry = make_registry(&[
            ("Parser", "json", "bt@json@parser"),
            ("Parser", "xml", "bt@xml@parser"),
        ]);

        // Standalone method on ambiguous class name
        let module = parse_bt("Parser >> customParse: input => input");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);

        assert_eq!(
            diagnostics.len(),
            1,
            "Should detect collision in standalone method target: {diagnostics:?}"
        );
        assert!(
            diagnostics[0]
                .message
                .contains("exported by multiple dependencies")
        );
    }

    #[test]
    fn collision_with_empty_registry_is_noop() {
        let registry = DependencyRegistry::new();
        let module = parse_bt("Parser new");
        let mut diagnostics = Vec::new();
        check_collision_at_use_sites(&module, &registry, &mut diagnostics);
        assert!(diagnostics.is_empty());
    }

    // ── Transitive dependency detection ─────────────────────────────────────

    /// Helper to create a registry with transitivity metadata.
    fn make_transitive_registry(
        entries: &[(&str, &str, &str, bool, Vec<String>)],
    ) -> DependencyRegistry {
        let mut registry = DependencyRegistry::new();
        for (class, pkg, module, is_direct, via) in entries {
            registry.register_with_transitivity(class, pkg, module, *is_direct, via.clone());
        }
        registry
    }

    #[test]
    fn transitive_dep_emits_warning() {
        let registry = make_transitive_registry(&[(
            "StringUtils",
            "utils",
            "bt@utils@string_utils",
            false,
            vec!["json".to_string()],
        )]);

        let module = parse_bt("StringUtils new");
        let mut diagnostics = Vec::new();
        check_transitive_dep_usage(&module, &registry, false, &mut diagnostics);

        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("StringUtils"),
            "Message should mention class name: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0].message.contains("utils"),
            "Message should mention package name: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0].message.contains("via 'json'"),
            "Message should include via chain: {}",
            diagnostics[0].message
        );
        let hint = diagnostics[0].hint.as_deref().unwrap_or("");
        assert!(
            hint.contains("Add 'utils' to [dependencies]"),
            "Hint should suggest adding dep: {hint}"
        );
    }

    #[test]
    fn strict_deps_promotes_warning_to_error() {
        let registry = make_transitive_registry(&[(
            "StringUtils",
            "utils",
            "bt@utils@string_utils",
            false,
            vec!["json".to_string()],
        )]);

        let module = parse_bt("StringUtils new");
        let mut diagnostics = Vec::new();
        check_transitive_dep_usage(&module, &registry, true, &mut diagnostics);

        assert_eq!(diagnostics.len(), 1);
        assert_eq!(
            diagnostics[0].severity,
            Severity::Error,
            "strict-deps should produce an error, not a warning"
        );
        assert!(diagnostics[0].message.contains("StringUtils"));
    }

    #[test]
    fn direct_dep_no_transitive_warning() {
        let registry = make_transitive_registry(&[(
            "Helper",
            "utils",
            "bt@utils@helper",
            true, // direct dep
            Vec::new(),
        )]);

        let module = parse_bt("Helper new");
        let mut diagnostics = Vec::new();
        check_transitive_dep_usage(&module, &registry, false, &mut diagnostics);

        assert!(
            diagnostics.is_empty(),
            "Direct dependency should not trigger transitive warning: {diagnostics:?}"
        );
    }

    #[test]
    fn transitive_dep_no_warning_when_not_referenced() {
        let registry = make_transitive_registry(&[(
            "StringUtils",
            "utils",
            "bt@utils@string_utils",
            false,
            vec!["json".to_string()],
        )]);

        let module = parse_bt("42 + 1");
        let mut diagnostics = Vec::new();
        check_transitive_dep_usage(&module, &registry, false, &mut diagnostics);

        assert!(
            diagnostics.is_empty(),
            "No warning when transitive class is not referenced"
        );
    }

    #[test]
    fn transitive_dep_in_superclass_emits_warning() {
        let registry = make_transitive_registry(&[(
            "Base",
            "core_lib",
            "bt@core_lib@base",
            false,
            vec!["framework".to_string()],
        )]);

        let module = parse_bt("Base subclass: MyClass\n  value => 1");
        let mut diagnostics = Vec::new();
        check_transitive_dep_usage(&module, &registry, false, &mut diagnostics);

        assert_eq!(
            diagnostics.len(),
            1,
            "Transitive dep in superclass should warn: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    #[test]
    fn build_registry_with_graph_tracks_transitivity() {
        let dep_infos = vec![
            DepInfo {
                name: "json".to_string(),
                class_module_index: HashMap::from([(
                    "Parser".to_string(),
                    "bt@json@parser".to_string(),
                )]),
                is_direct: true,
                via_chain: Vec::new(),
            },
            DepInfo {
                name: "utils".to_string(),
                class_module_index: HashMap::from([(
                    "StringUtils".to_string(),
                    "bt@utils@string_utils".to_string(),
                )]),
                is_direct: false,
                via_chain: vec!["json".to_string()],
            },
        ];

        let registry = build_dependency_registry_with_graph(&dep_infos);

        // Direct dep
        let parser_exports = registry.lookup("Parser").unwrap();
        assert_eq!(parser_exports.len(), 1);
        assert!(parser_exports[0].is_direct);
        assert!(parser_exports[0].via_chain.is_empty());

        // Transitive dep
        let utils_exports = registry.lookup("StringUtils").unwrap();
        assert_eq!(utils_exports.len(), 1);
        assert!(!utils_exports[0].is_direct);
        assert_eq!(utils_exports[0].via_chain, vec!["json".to_string()]);
    }

    /// BT-5184: `all_class_names` walked a `HashMap`, so the reservation
    /// errors came out in a different order per registry (each has its own
    /// hash seed).
    #[test]
    fn stdlib_reservation_errors_are_sorted_on_every_run() {
        let entries = [
            ("String", "pkg", "bt@pkg@string"),
            ("Integer", "pkg", "bt@pkg@integer"),
            ("Actor", "pkg", "bt@pkg@actor"),
            ("Symbol", "pkg", "bt@pkg@symbol"),
            ("Float", "pkg", "bt@pkg@float"),
            ("Boolean", "pkg", "bt@pkg@boolean"),
        ];
        let run = || {
            let mut diagnostics = Vec::new();
            check_stdlib_reservation(&make_registry(&entries), &mut diagnostics);
            diagnostics
                .iter()
                .map(|d| d.message.to_string())
                .collect::<Vec<_>>()
        };
        let first = run();
        assert_eq!(first.len(), entries.len(), "{first:?}");
        let mut sorted = first.clone();
        sorted.sort();
        assert_eq!(first, sorted);
        for _ in 0..20 {
            assert_eq!(run(), first);
        }
    }
}
