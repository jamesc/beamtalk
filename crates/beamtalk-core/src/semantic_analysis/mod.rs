// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Semantic analysis for Beamtalk.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module performs semantic analysis on the AST, including:
//! - Variable scope and lifetime analysis (via `scope` module)
//! - Pattern variable binding in match expressions
//! - Block context determination (control flow, stored, passed)
//! - Capture analysis for blocks
//! - Mutation tracking for captured variables in blocks
//!
//! The analysis produces diagnostics and metadata used by the code generator.

use crate::ast::{Module, normalize};
use crate::source_analysis::{Diagnostic, DiagnosticSubject, Span};
use ecow::EcoString;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::Arc;
use trait_expansion::ProtocolDefMap;

pub mod actor_hibernation;
pub mod actor_secrets;
pub mod actor_spawn;
pub mod alias_expansion;
pub mod alias_graph;
pub mod alias_registry;
mod analysed_module;
mod block_analyzer;
pub mod block_facts;
pub mod class_hierarchy;
pub mod class_kind_writeback;
pub mod class_module_registry;
pub mod collision_checker;
pub mod consulted;
pub mod definite_assignment;
pub mod facts;
pub mod flattened_hierarchy;
pub mod initialize_assigns;
pub mod lowering;
pub(crate) mod method_validators;
pub mod module_validator;
pub mod name_resolver;
mod namespace_collision;
pub(crate) mod near_names;
pub mod number_coercion;
pub(crate) mod ordinary_block_sends;
pub use ordinary_block_sends::copy_marks_to as copy_ordinary_send_marks;
pub mod package_context;
pub(crate) mod pattern_bindings;
pub mod primitive_validator;
pub mod protocol_registry;
pub mod protocol_source;
pub mod receiver_knowledge;
pub mod removed_names;
pub mod return_type_writeback;
pub(crate) mod scope;
pub mod stdlib_protocols;
pub(crate) mod string_utils;
pub mod supervisor_kind_writeback;
pub mod trait_expansion;
pub mod type_checker;
pub mod validators;
pub mod value_secrets;
mod walk_steps;

// Property-based tests for semantic analysis (ADR 0011 Phase 2)
#[cfg(test)]
mod property_tests;
#[cfg(test)]
pub mod test_helpers;

/// Package stamp used for a same-project (non-dependency, non-stdlib) file
/// under no known workspace root, in the language service's
/// `AliasInfo.package` and as its `current_package`.
///
/// The language service reads each workspace root's real `[package] name` when
/// it has one; this fixed marker is only the fallback for a file under no
/// registered root (a REPL/script file, a workspace with no `[package] name`, or
/// a `didOpen` that races the root-package load) — not a real package name, but
/// stable and consistent within one `ProjectIndex`, which is all
/// [`AliasRegistry::add_pre_loaded`]'s internal/cross-package exclusion needs to
/// tell a same-project alias apart from a dependency's. `$` is not a valid
/// character in a `beamtalk.toml` package name, so it can never collide with a
/// real package.
///
/// It is a placeholder, not a package: [`trait_expansion::known_package`] treats
/// it as an unknown package, so a qualified `uses: pkg@Name` is not rejected for
/// naming the project's real package (BT-3684).
pub const CURRENT_PROJECT_PACKAGE_MARKER: &str = "$project";

pub use alias_registry::{
    AliasDecl, AliasDeclaration, AliasInfo, AliasRegistry, SeededDiagnostic, alias_declarations,
    alias_declarations_in_files,
};
pub use analysed_module::AnalysedModule;
pub use block_facts::BlockMutationAnalysis;
pub use block_facts::analyze_block;
pub use class_hierarchy::ClassHierarchy;
pub use class_kind_writeback::apply_class_kind_writeback;
pub use class_module_registry::{
    ClassModuleRegistry, ClassModuleRegistryError, ModuleName, ModuleNamingScheme, ModuleRootKind,
    PackageId, RegistryEntry, module_name_for_path, relative_module_segments,
    validate_stdlib_module_name,
};
pub use collision_checker::{
    ClassExport, DeclaredClass, DepInfo, DependencyRegistry, ExportFileResolver,
    ShadowedClassNames, build_dependency_registry, build_dependency_registry_with_graph,
    check_collision_at_use_sites, check_dependency_collisions, check_package_class_names,
    check_project_dependency_collisions, check_stdlib_protocol_reservations_in_dependencies,
    check_stdlib_reservation, check_transitive_dep_usage, shadowed_class_names,
    shadowed_class_names_in_scope,
};
pub use definite_assignment::{is_nilable_type_annotation, requires_definite_assignment};
pub use facts::{DispatchKind, SemanticFacts, compute_semantic_facts};
pub use initialize_assigns::{analyze_initialize_assigns, has_dynamic_field_writer};
pub use lowering::{apply_codegen_writebacks, lower_analysed_module_for_codegen};
pub use name_resolver::{NameOccurrence, NameResolver, resolve_variable_names};
pub use package_context::{AliasCollision, PackageContext};
pub use pattern_bindings::{extract_match_arm_bindings, extract_pattern_bindings};
pub use protocol_registry::{ProtocolInfo, ProtocolRegistry};
pub use protocol_source::{ProtocolSource, ProtocolSourceMap};
pub use receiver_knowledge::{KnowledgeScope, ReceiverKnowledge, classify_receiver};
pub use return_type_writeback::{
    apply_return_type_writeback, apply_return_type_writeback_from_map,
    clear_return_type_writeback_for_key, clear_return_type_writeback_for_keys,
};
pub use scope::BindingKind;
pub use supervisor_kind_writeback::apply_supervisor_kind_writeback;
pub use type_checker::{
    ClassCoverage, CoverageReport, DynamicEntry, DynamicReason, InferredType, MethodReturnKey,
    NarrowingEntry, TypeChecker, TypeMap, TypeProvenance, infer_method_return_types, infer_types,
    infer_types_and_returns, is_generic_type_param, type_keyword_class,
};

pub use validators::{check_testcase_assertion_comments, dangling_expect_error};

/// Warn when a user-defined class name shadows a stdlib built-in.
///
/// Must NOT be called for stdlib compilation (`stdlib_mode = true`). Call
/// this alongside `validate_primitives`, guarded by `!options.stdlib_mode`.
pub fn check_stdlib_name_shadowing(
    module: &Module,
    diagnostics: &mut Vec<crate::source_analysis::Diagnostic>,
) {
    validators::check_stdlib_name_shadowing(module, diagnostics);
}

/// Error when a module declares a protocol named like a stdlib protocol
/// (BT-5890). Same call sites and guard as [`check_stdlib_name_shadowing`].
pub fn check_stdlib_protocol_reservation(
    module: &Module,
    diagnostics: &mut Vec<crate::source_analysis::Diagnostic>,
) {
    validators::check_stdlib_protocol_reservation(module, diagnostics);
}

/// Result of semantic analysis.
///
/// Also carries [`SemanticFacts`] and inferred method return types
/// (`method_return_types`) alongside the class hierarchy, protocol registry,
/// and alias registry already here — the full set of analysis outputs codegen
/// needs. This lets a driver that already ran [`analyse_full`] for
/// diagnostics hand the *same* analysis, as an [`AnalysedModule`], to codegen
/// instead of codegen re-deriving its own
/// view (a fresh `ClassHierarchy::build`, a fresh `compute_semantic_facts`,
/// and a full re-run of `infer_method_return_types`).
#[derive(Debug, Clone)]
pub struct AnalysisResult {
    /// Diagnostics (errors and warnings) from analysis.
    pub diagnostics: Vec<Diagnostic>,

    /// Whether the `unresolved_ffi` check actually ran (BT-4724). `false` when
    /// OTP discovery was unavailable, so an `@expect unresolved_ffi` cannot
    /// be validated and must not be reported as stale.
    pub unresolved_ffi_checked: bool,

    /// Block metadata indexed by block span.
    pub block_info: HashMap<Span, BlockInfo>,

    /// Static class hierarchy (built-in + user-defined classes).
    pub class_hierarchy: ClassHierarchy,

    /// Protocol registry (ADR 0068 Phase 2b).
    pub protocol_registry: ProtocolRegistry,

    /// Type alias registry (ADR 0108 Phase 2).
    pub alias_registry: AliasRegistry,

    /// Pre-codegen semantic facts computed in the same pass as the rest of
    /// analysis — block mutation/capture profiles, dispatch classification,
    /// and non-local-return spans. Consumed by codegen via
    /// `generate_analysed_module` instead of a second
    /// `compute_semantic_facts` call.
    pub semantic_facts: facts::SemanticFacts,

    /// Inferred return types for unannotated methods, keyed by
    /// `(ClassName, Selector, IsClassMethod)`. Populated from the same
    /// [`TypeChecker`] pass that builds `type_map` during Phase 2 below, so
    /// codegen's return-type writeback pass can consume it instead of
    /// re-running a second, full `infer_method_return_types` call.
    /// `Dynamic` results are omitted (absence = dynamic), matching
    /// [`type_checker::infer_method_return_types`]'s own contract.
    pub method_return_types: HashMap<type_checker::MethodReturnKey, InferredType>,

    /// Every alias name transitively referenced by an annotation resolved
    /// during this compile (ADR 0108 hot-reload re-check trigger).
    ///
    /// Sorted and deduplicated. Populated from
    /// [`type_checker::TypeChecker::take_referenced_aliases`] — see that
    /// method's doc for why the set already spans the full transitive
    /// expansion walk (resolving `p :: B` where `type B = A | #z` records
    /// both `B` and `A`). Consumed by the compiler port to answer "does this
    /// class's compile depend on alias X?" without re-parsing — the
    /// alias-name-keyed candidate lookup a live alias redefinition's
    /// re-check trigger needs (unlike ADR 0107's `trigger_leaf_change/1`,
    /// which has no such key and sweeps every live class).
    ///
    /// **Scope boundary:** only spans the annotation-resolution call sites
    /// that were switched to `resolve_type_annotation_with_alias_deps`
    /// (method parameters, return types, local `::` assignments —
    /// every production caller that already threads
    /// `alias_registry`). A `state:`/`field:` declared type does **not**
    /// currently flow through alias resolution at all (`check_state_defaults`
    /// compares against `type_annotation.type_name()`, the raw written name,
    /// never `resolve_type_annotation`), so a state field typed with an
    /// alias is invisible to this set today — harmless *only* because state
    /// fields don't expand aliases yet either. If a future change adds alias
    /// expansion to state-field types, that call site must also be switched
    /// to the `_with_alias_deps` variant, or its class silently drops out of
    /// `beamtalk_alias_xref` and a live redefinition stops re-checking it.
    pub referenced_aliases: Vec<EcoString>,

    /// Per-expression inferred types (ADR 0025), keyed by file-absolute
    /// `Span`. Recovered from the same [`TypeChecker`] pass that already
    /// computes `method_return_types` above — `analyse_full` destructures
    /// the `Analyser` at the end of analysis to recover it (rather than a
    /// consuming accessor mid-pass, since `analyser.result` is still
    /// consumed afterward for `block_info`/`diagnostics`).
    ///
    /// Consumed by codegen (via `generate_analysed_module` /
    /// `CoreErlangGenerator::type_map`) to project a message send's receiver
    /// type onto the xref `recv_type` field (ADR 0115 Phase 2) — see
    /// `docs/internal/adr-0115-phase1-spike-findings.md` §1a/§1d for why
    /// this field is plumbed through here rather than recomputed downstream.
    pub type_map: TypeMap,
}

impl AnalysisResult {
    /// Adds alias names a later pass expanded to [`Self::referenced_aliases`],
    /// keeping it sorted and deduplicated (BT-6367).
    fn merge_referenced_aliases(&mut self, names: impl IntoIterator<Item = EcoString>) {
        self.referenced_aliases.extend(names);
        self.referenced_aliases.sort();
        self.referenced_aliases.dedup();
    }

    /// Create a new empty analysis result.
    #[must_use]
    pub fn new() -> Self {
        Self::with_hierarchy(ClassHierarchy::empty())
    }

    /// Create an analysis result around an existing class hierarchy.
    ///
    /// `new()` uses an empty hierarchy because `analyse_full` replaces it in
    /// the hierarchy phase; building the builtins just to discard them was a
    /// full deep clone per analysis (BT-5910).
    fn with_hierarchy(class_hierarchy: ClassHierarchy) -> Self {
        Self {
            diagnostics: Vec::new(),
            unresolved_ffi_checked: false,
            block_info: HashMap::new(),
            class_hierarchy,
            protocol_registry: ProtocolRegistry::new(),
            alias_registry: AliasRegistry::new(),
            semantic_facts: facts::SemanticFacts::default(),
            method_return_types: HashMap::new(),
            referenced_aliases: Vec::new(),
            type_map: TypeMap::new(),
        }
    }
}

impl Default for AnalysisResult {
    fn default() -> Self {
        Self::with_hierarchy(ClassHierarchy::with_builtins())
    }
}

/// Information about a block expression.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct BlockInfo {
    /// Variables captured from outer scopes.
    pub captures: Vec<CapturedVar>,
}

/// A variable captured from an outer scope.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CapturedVar {
    /// Name of the captured variable.
    pub name: EcoString,

    /// Span where the variable was defined.
    pub defined_at: Span,
}

/// A mutation that occurs within a block or method.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Mutation {
    /// Kind of mutation.
    pub kind: MutationKind,

    /// Span of the mutation.
    pub span: Span,
}

/// Type of mutation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MutationKind {
    /// Assignment to a local variable.
    LocalVariable { name: EcoString },

    /// Assignment to a captured variable.
    CapturedVariable { name: EcoString },

    /// Assignment to an object field.
    Field { name: EcoString },
}

/// Bundles the knobs threaded through [`analyse_full`], the single semantic
/// analysis entry point (consolidating what was formerly a wrapper family).
///
/// Call sites build a context with the builder methods below —
/// `AnalysisContext::default().with_known_vars(...).with_natives(...)` — and
/// pass it to `analyse_full` instead of calling one of a dozen
/// progressively-richer `analyse_with_*` free functions. Each field's
/// `Default` reproduces today's most conservative behaviour (empty
/// cross-file knowledge, `ModuleOnly` scope, no package context) — so a
/// context that leaves a field unset degrades safely (quietly loses
/// precision) rather than silently misbehaving.
#[derive(Debug, Default)]
#[allow(clippy::struct_excessive_bools)] // Independent orthogonal flags, not a state machine.
pub struct AnalysisContext<'a> {
    /// Pre-defined variables treated as already bound (REPL context).
    pub known_vars: &'a [&'a str],
    /// Permits built-in classes to subclass sealed classes; only set when
    /// compiling stdlib sources.
    pub stdlib_mode: bool,
    /// Suppresses the effect-free module-level expression lint
    /// (bootstrap-test compilation).
    pub skip_module_expression_lint: bool,
    /// The package-level knowledge this file is analysed against: the classes,
    /// protocols and aliases of the package's other files and of its
    /// dependencies, built once per package (see [`PackageContext`]). `None`
    /// is the conservative default — no cross-file knowledge.
    ///
    /// Type aliases from here also carry the aliases declared in earlier turns
    /// of a REPL session (ADR 0108 Phase 8): aliases erase to nothing at
    /// runtime, so there is no live BEAM artifact to recover them from, and the
    /// REPL layer re-parses each previously declared `type Name = ...` every
    /// turn. A REPL/script session has no `current_package`, so there is no
    /// package boundary to enforce and carried-over `internal` aliases stay
    /// visible.
    pub package: Option<&'a PackageContext>,
    /// Whether the package's classes named like a class this module declares are
    /// left out of the cross-file view. The build and lint callers set this
    /// ([`Self::excluding_own_classes`]): a file's own classes come from its own
    /// AST, and a same-named entry of another package must not count as
    /// cross-file knowledge about it. Callers whose class list already omits the
    /// module (the language service, the compiler port) leave it off.
    pub exclude_own_classes: bool,
    /// Known package names for package-qualifier validation (ADR 0070
    /// Phase 2). `None` skips the check entirely.
    pub known_packages: Option<std::collections::HashSet<String>>,
    /// The package the module being analysed belongs to (ADR 0071).
    pub current_package: Option<&'a str>,
    /// See [`crate::CompilerOptions::is_test_source`].
    pub is_test_source: bool,
    /// Native type registry for FFI call inference (ADR 0075).
    pub native_type_registry: Option<std::sync::Arc<type_checker::NativeTypeRegistry>>,
    /// How complete the injected cross-file class knowledge is (ADR 0100
    /// Rule 2). Defaults to the conservative `ModuleOnly`.
    pub knowledge_scope: KnowledgeScope,
    /// Whether the module being analysed comes from a `stubs/` directory
    /// (ADR 0075). `declare native:` is only legal there — defaulting to
    /// `false` means any caller that doesn't know about stub files (the
    /// common case today) correctly rejects it.
    pub is_stub_file: bool,
    /// Erlang modules the `unresolved_ffi` check treats as known: the
    /// installed OTP, the runtime's bundled applications, and the package's
    /// own dependency/`native/` modules (BT-4022, BT-4724), via
    /// [`crate::ffi_type_specs::collect_known_erlang_modules`]. The default
    /// has the check *disabled*, so callers with no filesystem (REPL
    /// sessions, single-expression compiles) emit no unresolved-module
    /// warnings.
    pub known_erlang_modules: crate::ffi_type_specs::KnownErlangModules,
    /// See [`crate::CompilerOptions::loaded_superclasses`].
    pub loaded_superclasses: Option<&'a HashMap<String, String>>,
}

impl<'a> AnalysisContext<'a> {
    /// Pre-defined variables treated as already bound (REPL context).
    ///
    /// Prevents "Undefined variable" errors for REPL session variables.
    #[must_use]
    pub fn with_known_vars(mut self, known_vars: &'a [&'a str]) -> Self {
        self.known_vars = known_vars;
        self
    }

    /// Applies the subset of [`crate::CompilerOptions`] that semantic
    /// analysis cares about: `stdlib_mode`, `skip_module_expression_lint`,
    /// `current_package`, `is_test_source`, `knowledge_scope`,
    /// `known_erlang_modules`, `known_packages`, `loaded_superclasses`.
    #[must_use]
    pub fn with_options(mut self, options: &'a crate::CompilerOptions) -> Self {
        self.stdlib_mode = options.stdlib_mode;
        self.skip_module_expression_lint = options.skip_module_expression_lint;
        self.current_package = options.current_package.as_deref();
        self.is_test_source = options.is_test_source;
        self.knowledge_scope = options.knowledge_scope;
        self.known_erlang_modules
            .clone_from(&options.known_erlang_modules);
        self.known_packages.clone_from(&options.known_packages);
        self.loaded_superclasses = options.loaded_superclasses.as_ref();
        self
    }

    /// The package-level knowledge to analyse against — see the `package`
    /// field's doc.
    #[must_use]
    pub fn with_package(mut self, package: &'a PackageContext) -> Self {
        self.package = Some(package);
        self
    }

    /// Leaves the package's classes named like a class this module declares out
    /// of the cross-file view — see the `exclude_own_classes` field's doc.
    #[must_use]
    pub fn excluding_own_classes(mut self) -> Self {
        self.exclude_own_classes = true;
        self
    }

    /// Known package names for package-qualifier validation (ADR 0070 Phase
    /// 2). Unknown package qualifiers produce compile errors.
    ///
    /// Build the set with [`known_qualifier_packages`]. Production callers
    /// reach it through [`crate::CompilerOptions::known_packages`] and
    /// [`ProjectAnalysisContext::known_packages`].
    #[allow(clippy::implicit_hasher)] // concrete HashSet is simpler for callers
    #[must_use]
    pub fn with_known_packages(
        mut self,
        known_packages: std::collections::HashSet<String>,
    ) -> Self {
        self.known_packages = Some(known_packages);
        self
    }

    /// Native type registry for FFI call inference (ADR 0075). When `Some`,
    /// FFI calls (`Erlang <module> <function>:`) get return type inference
    /// and keyword mismatch warnings from the registry.
    #[must_use]
    pub fn with_native_type_registry(
        mut self,
        native_type_registry: Option<std::sync::Arc<type_checker::NativeTypeRegistry>>,
    ) -> Self {
        self.native_type_registry = native_type_registry;
        self
    }

    /// Whether the module being analysed comes from a `stubs/` directory
    /// (ADR 0075) — see the `is_stub_file` field's own doc.
    #[must_use]
    pub fn with_is_stub_file(mut self, is_stub_file: bool) -> Self {
        self.is_stub_file = is_stub_file;
        self
    }

    /// Erlang module names the `unresolved_ffi` check treats as known
    /// (BT-4022, BT-4724) — see the
    /// `known_erlang_modules` field's own doc. Callers that build an
    /// `AnalysisContext` from [`crate::CompilerOptions`] via
    /// [`with_options`](Self::with_options) get this from
    /// [`CompilerOptions::known_erlang_modules`](crate::CompilerOptions::known_erlang_modules)
    /// automatically and should not call this as well.
    #[must_use]
    pub fn with_known_erlang_modules(
        mut self,
        known_erlang_modules: crate::ffi_type_specs::KnownErlangModules,
    ) -> Self {
        self.known_erlang_modules = known_erlang_modules;
        self
    }

    /// The package the module being analysed belongs to (ADR 0071).
    /// Needed by file-at-a-time callers that know the file's package
    /// (BT-4322); [`with_options`](Self::with_options) covers the
    /// [`crate::CompilerOptions`]-driven callers.
    #[must_use]
    pub fn with_current_package(mut self, package: &'a str) -> Self {
        self.current_package = Some(package);
        self
    }
}

/// The package names a `pkg@Class` qualifier may name (ADR 0070 Phase 2),
/// for the package `current_package` whose manifest declares
/// `dependencies`: those dependencies, the package itself (a package may
/// qualify its own classes) and the stdlib, which every package depends on
/// implicitly.
///
/// The one rule every compile path shares (`build`, `check`, `lint`, `test`,
/// the compiler port behind the REPL, the LSP).
/// Callers with no package (single files, an unreadable manifest) pass no
/// set at all, which skips the check.
#[must_use]
pub fn known_qualifier_packages<'n>(
    current_package: Option<&'n str>,
    dependencies: impl IntoIterator<Item = &'n str>,
) -> std::collections::HashSet<String> {
    dependencies
        .into_iter()
        .chain(current_package)
        .chain(std::iter::once(stdlib_protocols::STDLIB_PACKAGE))
        .map(str::to_owned)
        .collect()
}

/// Project-scoped analysis context a file-based caller assembles from the
/// compiled file's own package (BT-4322).
///
/// `beamtalk build` typechecks every file with the whole package in scope:
/// the file's package name, the package's native Erlang FFI registry, and
/// the package's project-known Erlang modules. A per-file `compile` that
/// leaves those at their defaults reports diagnostics the build never does
/// (untyped-FFI `Dynamic` in `typed` classes, unknown cross-file aliases).
/// This struct carries the [`AnalysisContext`] pieces a file-at-a-time
/// caller (the compiler port's `compile`, backing REPL `load_project`)
/// fills in from the file's project; the language service's
/// `compute_diagnostics_and_analysis` applies them. `Default` (no package,
/// no registry, check disabled) leaves the `unresolved_ffi` check off for
/// callers with no project on disk (REPL expressions, editor diagnostics).
#[derive(Debug, Clone, Default)]
pub struct ProjectAnalysisContext {
    /// Package names a `pkg@Class` qualifier may name, applied as
    /// [`AnalysisContext::known_packages`]; `None` skips the check.
    pub known_packages: Option<std::collections::HashSet<String>>,
    /// The compiled file's package name (`[package] name`), applied as
    /// [`AnalysisContext::current_package`].
    pub package_name: Option<String>,
    /// The package's native Erlang FFI type registry, applied as
    /// [`AnalysisContext::native_type_registry`].
    pub native_type_registry: Option<std::sync::Arc<type_checker::NativeTypeRegistry>>,
    /// The package's project-known Erlang modules, applied as
    /// [`AnalysisContext::known_erlang_modules`].
    pub known_erlang_modules: crate::ffi_type_specs::KnownErlangModules,
    /// How completely the caller sees the file's project, applied as
    /// [`AnalysisContext::knowledge_scope`].
    pub knowledge_scope: KnowledgeScope,
}

/// Perform semantic analysis on a module.
///
/// This is the main entry point for semantic analysis. It orchestrates the
/// `NameResolver` and `TypeChecker` domain services to analyze the module AST
/// and returns diagnostics and metadata for code generation.
///
/// **DDD Context:** Semantic Analysis
///
/// This function orchestrates the following domain services:
/// - `NameResolver`: Resolves identifiers to bindings and detects undefined variables
/// - `TypeChecker`: Validates type constraints (currently stub)
/// - `Analyser`: Performs block context analysis, capture tracking, and mutation detection
///
/// # Examples
///
/// ```
/// # use beamtalk_core::semantic_analysis::analyse;
/// # use beamtalk_core::ast::Module;
/// # use beamtalk_core::source_analysis::Span;
/// let module = Module::new(vec![], Span::default());
/// let result = analyse(&module);
/// assert_eq!(result.diagnostics.len(), 0);
/// ```
pub fn analyse(module: &Module) -> AnalysedModule {
    analyse_full(module, AnalysisContext::default())
}

/// ADR 0131 (BT-3754): only the outer-local threading compile errors for
/// `module` — §6 ([`DiagnosticCategory::Tier2BlockNoReturnChannel`]) and the
/// Phase 0 allow-set ([`DiagnosticCategory::UnthreadedLocalWrite`]) —
/// as [`analyse_full`] reports them, against `hierarchy` and with no
/// REPL-known variables, except that it has no type map: a lookup receiver is
/// judged non-`Dictionary` only syntactically (`self`/`super`), so a typed one
/// (`cache :: Ets`) is rejected by [`analyse_full`] alone.
///
/// For `beamtalk-lint`'s `dead_block_assignment` pass, which must not warn about
/// a write these errors already reject: it asks this function rather than
/// keeping a second copy of their exemption rules.
///
/// Reads the operand-normalised tree (BT-4238,
/// [`normalised`](crate::ast::normalize::normalised)), as [`analyse_full`]
/// does. A caller that matches the returned spans against its own walk must
/// walk that tree too (`beamtalk-lint`'s pass runner hands every
/// span-joining pass the normalised module).
///
/// [`DiagnosticCategory::Tier2BlockNoReturnChannel`]: crate::source_analysis::DiagnosticCategory::Tier2BlockNoReturnChannel
/// [`DiagnosticCategory::UnthreadedLocalWrite`]: crate::source_analysis::DiagnosticCategory::UnthreadedLocalWrite
#[must_use]
pub fn local_threading_diagnostics(module: &Module, hierarchy: &ClassHierarchy) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();
    validators::check_local_threading(
        &normalize::normalised(module),
        hierarchy,
        None,
        &[],
        &mut diagnostics,
    );
    diagnostics
}

/// Perform semantic analysis on a module with a fully-populated
/// [`AnalysisContext`] — the single entry point that replaces the former
/// `analyse_with_*` wrapper family — REPL known-vars, compiler
/// options, cross-file classes/protocols/aliases, native FFI types,
/// cross-file extensions, and package-qualifier validation all thread
/// through `ctx`, built via its `with_*` builder methods.
///
/// ADR 0075: When `ctx.native_type_registry` is `Some`, FFI calls (`Erlang <module> <function>:`)
/// get return type inference and keyword mismatch warnings from the registry.
///
/// # Examples
///
/// ```
/// # use beamtalk_core::semantic_analysis::{analyse_full, AnalysisContext};
/// # use beamtalk_core::ast::Module;
/// # use beamtalk_core::source_analysis::Span;
/// let module = Module::new(vec![], Span::default());
/// let known_vars = ["x"];
/// let ctx = AnalysisContext::default().with_known_vars(&known_vars);
/// let result = analyse_full(&module, ctx);
/// assert_eq!(result.diagnostics.len(), 0);
/// ```
#[allow(clippy::too_many_lines)] // the phases in order, each a call; the length is the phase list
pub fn analyse_full(module: &Module, ctx: AnalysisContext<'_>) -> AnalysedModule {
    let AnalysisContext {
        known_vars,
        stdlib_mode,
        skip_module_expression_lint,
        package,
        exclude_own_classes,
        known_packages,
        current_package,
        is_test_source,
        native_type_registry,
        knowledge_scope,
        is_stub_file,
        known_erlang_modules,
        loaded_superclasses,
    } = ctx;

    let mut result = AnalysisResult::new();

    // No package is the conservative default: no cross-file knowledge.
    let empty_package = PackageContext::default();
    let package = package.unwrap_or(&empty_package);
    let cross_file_classes = cross_file_class_view(package, module, exclude_own_classes);

    // The module as written, before flattening replaces `module` (see
    // `flatten_module`). Checks about what the author *wrote* (the package
    // qualifiers, Phase 7) read this.
    let written_module = module;
    let FlattenedModule {
        module: mut prepared_module,
        peeled_parens,
        hierarchy,
        hierarchy_diagnostics,
        trait_package,
        resolved_uses,
        provisions:
            ProvisionScope {
                external_protocols,
                provision_packages,
                known_packages,
            },
    } = flatten_module(
        module,
        &mut result,
        collect_provision_scope(
            package,
            &cross_file_classes,
            current_package,
            known_packages,
        ),
        current_package,
        stdlib_mode,
    );
    let module: &Module = &prepared_module;

    install_class_hierarchy(
        &mut result,
        hierarchy,
        hierarchy_diagnostics,
        knowledge_scope,
        current_package,
    );

    result
        .class_hierarchy
        .set_declared_names(Arc::clone(package.declared_names()));

    // Whether a name declared nowhere in view is unknown, rather than declared
    // in something this run has not seen. The caller says so with
    // `ProjectComplete` — also when the package has no other class, which an
    // empty list alone cannot tell apart from "nobody looked" — and rules it
    // out with `Incomplete`. A caller that hands over other classes without
    // saying either (the compiler port at the prompt, with the workspace's live
    // classes) has shown its view reaches past this module.
    let report_unknown_names = match knowledge_scope {
        KnowledgeScope::ProjectComplete => true,
        KnowledgeScope::Incomplete => false,
        KnowledgeScope::ModuleOnly => !cross_file_classes.is_empty(),
    };

    inject_cross_file_classes(
        module,
        &mut result,
        cross_file_classes,
        package.protocols(),
        current_package,
        stdlib_mode,
    );
    register_protocols_and_check_traits(
        module,
        &mut result,
        package.protocols(),
        trait_package,
        &external_protocols,
    );
    register_type_aliases(
        module,
        &mut result,
        package,
        exclude_own_classes,
        current_package,
    );

    resolve_types_and_blocks(
        &mut prepared_module,
        &mut result,
        known_vars,
        native_type_registry.clone(),
        skip_module_expression_lint,
        current_package,
    );

    let module: &Module = &prepared_module;
    attribute_pass_findings(module, &mut result, |module, result| {
        run_validators(
            module,
            result,
            &ValidatorContext {
                written_module,
                native_type_registry: native_type_registry.as_deref(),
                known_vars,
                stdlib_mode,
                skip_module_expression_lint,
                known_erlang_modules: &known_erlang_modules,
                is_stub_file,
                known_packages: known_packages.as_ref(),
                current_package,
                is_test_source,
                provision_packages: &provision_packages,
                loaded_superclasses,
                knowledge_scope,
            },
            report_unknown_names,
        );
    });

    stdlib_protocols::stamp_provision_packages(&mut result.diagnostics, &resolved_uses);

    AnalysedModule {
        module: prepared_module,
        peeled_parens,
        stdlib_protocol_uses: trait_expansion::stdlib_uses_of(&resolved_uses),
        result,
    }
}

/// The package's classes as `module` sees them: shared entries, never copies.
/// A file's own classes come from its own AST, so with `exclude_own_classes`
/// the package's entries named like one of them are left out.
fn cross_file_class_view<'p>(
    package: &'p PackageContext,
    module: &Module,
    exclude_own_classes: bool,
) -> Vec<&'p Arc<class_hierarchy::ClassInfo>> {
    if exclude_own_classes {
        let own: HashSet<&str> = module
            .classes
            .iter()
            .map(|c| c.name.name.as_str())
            .collect();
        package
            .classes()
            .iter()
            .filter(|ci| !own.contains(ci.name.as_str()))
            .collect()
    } else {
        package.classes().iter().collect()
    }
}

/// Phases 1-3: name resolution, type checking, then block context analysis.
fn resolve_types_and_blocks(
    module: &mut Module,
    result: &mut AnalysisResult,
    known_vars: &[&str],
    native_type_registry: Option<std::sync::Arc<type_checker::NativeTypeRegistry>>,
    skip_module_expression_lint: bool,
    current_package: Option<&str>,
) {
    // Phase 1: Name Resolution
    let mut name_resolver = NameResolver::new();
    name_resolver.define_known_vars(known_vars, module.span);
    name_resolver.attribute_provisions(&result.class_hierarchy, module);
    name_resolver.resolve_module(module);
    name_resolver.name_sends_to_self(&result.class_hierarchy);
    result.diagnostics.extend(name_resolver.take_diagnostics());

    // Extract the root scope from NameResolver to pass to Analyser.
    // This avoids rebuilding it - it already contains:
    // - Built-in identifiers (true, false, nil)
    // - Known REPL variables
    // - Top-level bindings of the module
    // The class, method and block scopes were popped as name resolution left
    // them, so their bindings are not here: the Analyser defines those again
    // as it walks each body.
    let scope = name_resolver.into_scope();

    // `module` is `analyse_full`'s prepared tree, already operand-normalised:
    // the type checker adopts it without scanning it again.
    let (type_map, known_remote_spans) = type_check_module(
        &normalize::NormalisedModule::prepared(module),
        result,
        native_type_registry,
        skip_module_expression_lint,
        current_package,
    );
    // BT-6640: with types known, mark the sends of a Block-intrinsic selector
    // whose receiver can never be a Block, *before* anything classifies them.
    ordinary_block_sends::mark_ordinary_block_sends(
        module,
        &type_map,
        &result.class_hierarchy,
        &result.protocol_registry,
    );
    // Pre-codegen semantic facts, computed once here on the prepared AST
    // instead of by codegen. After the marking above, which classification
    // reads.
    result.semantic_facts = facts::compute_semantic_facts(module);
    analyse_block_contexts(module, result, scope, type_map, &known_remote_spans);
}

/// The module after Phase -1, with what later phases need from it.
struct FlattenedModule<'m> {
    /// The prepared tree: extensions folded, `uses:` flattened, operands
    /// peeled. Owned, and handed back to the caller in [`AnalysedModule`].
    module: Module,
    /// What peeling removed from `module`.
    peeled_parens: normalize::PeeledParens,
    /// The hierarchy of `module`, built by [`flattened_hierarchy`] right after
    /// flattening and stamped with trait provenance.
    hierarchy: ClassHierarchy,
    hierarchy_diagnostics: Vec<Diagnostic>,
    trait_package: Option<&'m str>,
    /// Which package each `uses:` line resolved its protocol in.
    resolved_uses: trait_expansion::ResolvedUses,
    provisions: ProvisionScope,
}

/// Phase -1: Trait flattening (ADR 0127 §3, BT-3588) — expand every
/// `uses:` line into its class's own body *before* anything else sees
/// the module, exactly where the ADR places it ("Expansion … runs
/// before `ClassHierarchy` is built").
///
/// This builds the prepared tree on a clone of `module`, which stays the
/// caller's as-written tree. The clone is returned to the caller (BT-6043,
/// [`AnalysedModule::module`]) rather than dropped, so lowering and codegen
/// apply analysis's span-keyed tables to the very tree they describe instead
/// of rebuilding it.
fn flatten_module<'m>(
    module: &Module,
    result: &mut AnalysisResult,
    provisions: ProvisionScope,
    current_package: Option<&'m str>,
    stdlib_mode: bool,
) -> FlattenedModule<'m> {
    // The package a qualified `uses: pkg@Name` is compared with (BT-3684); the
    // language service's placeholder package is not one.
    let trait_package = trait_expansion::known_package(current_package);
    let prepared = prepare_module(
        module,
        result,
        &provisions.external_protocols,
        trait_package,
        stdlib_mode,
    );
    FlattenedModule {
        module: prepared.module,
        peeled_parens: prepared.peeled_parens,
        hierarchy: prepared.hierarchy,
        hierarchy_diagnostics: prepared.hierarchy_diagnostics,
        trait_package,
        resolved_uses: prepared.resolved_uses,
        provisions,
    }
}

/// What flattening `uses:` provisions needs from outside the module (ADR 0127).
struct ProvisionScope {
    /// Every protocol carried in from outside this module, first definition
    /// winning (see [`collect_provision_scope`]).
    external_protocols: ProtocolDefMap,
    /// Protocol name -> declaring package, where known.
    provision_packages: HashMap<EcoString, EcoString>,
    /// `known_packages` extended with every provision's declaring package.
    known_packages: Option<HashSet<String>>,
}

/// Phase -1 (first half): merge the carried protocol definitions and resolve
/// their free class names, ahead of `uses:` expansion.
fn collect_provision_scope(
    package: &PackageContext,
    cross_file_classes: &[&Arc<class_hierarchy::ClassInfo>],
    current_package: Option<&str>,
    known_packages: Option<HashSet<String>>,
) -> ProvisionScope {
    // `external_protocols` (ADR 0127 §10a; BT-3591) merges every
    // protocol carried in from outside this module — used both by
    // `expand_module` (in `prepare_module`) and by `check_after_hierarchy`
    // later (Phase 0.55), which needs the same protocol definitions to check
    // a cross-file/cross-package `uses:` line's requirements and
    // `excluding:`/`overriding:` names.
    //
    // First definition wins on a name clash (project before dependencies),
    // matching `ProtocolRegistry::add_pre_loaded`'s first-wins skip (pinned by
    // `package_context`'s `the_registry_and_the_flattener_pick_the_same_first_definition`) — a
    // last-wins `collect()` here would let the registry and the flattener
    // disagree about which same-named protocol a `uses:` line resolves to.
    let protocol_sources = package.protocol_sources();
    let mut external_protocols =
        trait_expansion::first_wins_protocol_map(package.protocol_defs().iter().map(Arc::clone));
    // ADR 0127 §3 "Name resolution": a provision's free class names resolve
    // in the protocol's package, so a same-named class in this module's
    // package cannot capture them. Done on the carried definitions, before
    // expansion, so `result.external_protocols` (which codegen's own
    // `expand_module` re-reads) is already resolved.
    trait_expansion::resolve_provision_names(
        &mut external_protocols,
        protocol_sources,
        cross_file_classes.iter().map(|ci| &***ci),
        current_package,
    );

    // Protocol name -> declaring package, for the protocols whose package is
    // known (see `ProtocolSource::package`).
    let provision_packages: HashMap<EcoString, EcoString> = protocol_sources
        .iter()
        .filter_map(|(name, src)| Some((name.clone(), src.package.clone()?)))
        .collect();
    // A flattened provision's resolved names are package-qualified with the
    // protocol's package (`resolve_provision_names`), which is a dependency
    // of this package but need not be a *declared* one.
    let known_packages = known_packages.map(|mut known| {
        known.extend(provision_packages.values().map(ToString::to_string));
        known
    });

    ProvisionScope {
        external_protocols,
        provision_packages,
        known_packages,
    }
}

/// What [`prepare_module`] built.
struct PreparedModule {
    module: Module,
    peeled_parens: normalize::PeeledParens,
    hierarchy: ClassHierarchy,
    hierarchy_diagnostics: Vec<Diagnostic>,
    resolved_uses: trait_expansion::ResolvedUses,
}

/// Phase -1 and Phase 0 (first half): fold same-file extensions on an owned
/// clone, then flatten `uses:` lines, peel operands and build the class
/// hierarchy as [`flattened_hierarchy::flatten_and_build_hierarchy`] does for
/// every caller of that sequence.
fn prepare_module(
    module: &Module,
    result: &mut AnalysisResult,
    external_protocols: &ProtocolDefMap,
    trait_package: Option<&str>,
    stdlib_mode: bool,
) -> PreparedModule {
    let mut owned = module.clone();
    // BT-4721: a file is one compilation unit for its class. The compile
    // pipelines fold same-file extensions before analysis, so this is a no-op
    // there; the language service and lint hand over the module as parsed, and
    // get the same fold (and the same duplicate diagnostics) here.
    if owned
        .method_definitions
        .iter()
        .any(|md| crate::compilation::is_same_file_extension(&owned, md.class_name.name.as_str()))
    {
        result
            .diagnostics
            .extend(crate::compilation::fold_same_file_extensions(&mut owned));
    }
    // BT-4059: operands are peeled after expansion so spliced-in provisions are
    // normalised too, and before anything below reads the module — `(e) foo`
    // must analyse exactly like `e foo`.
    let flattened = flattened_hierarchy::flatten_and_build_hierarchy(
        &mut owned,
        flattened_hierarchy::FlattenSpec {
            external_protocols,
            package: trait_package,
            stdlib_mode,
            peel: true,
        },
    );
    result.diagnostics.extend(flattened.expansion_diagnostics);
    PreparedModule {
        module: owned,
        peeled_parens: flattened.peeled_parens,
        hierarchy: flattened.hierarchy,
        hierarchy_diagnostics: flattened.hierarchy_diagnostics,
        resolved_uses: flattened.resolved_uses,
    }
}

/// Phase 0 (second half): install the class hierarchy and record how complete
/// the injected cross-file knowledge is.
fn install_class_hierarchy(
    result: &mut AnalysisResult,
    hierarchy: ClassHierarchy,
    hierarchy_diagnostics: Vec<Diagnostic>,
    knowledge_scope: KnowledgeScope,
    current_package: Option<&str>,
) {
    // Phase 0: Build Class Hierarchy (ADR 0006 Phase 1a)
    result.class_hierarchy = hierarchy;
    result.diagnostics.extend(hierarchy_diagnostics);

    // Record how complete the injected cross-file knowledge is so the
    // receiver-knowledge classifier can consult it (ADR 0100 Rule 2).
    result.class_hierarchy.set_knowledge_scope(knowledge_scope);

    // ADR 0071: Stamp current package on AST-derived classes
    if let Some(pkg) = current_package {
        result.class_hierarchy.stamp_package(pkg);
    }
}

/// Inject cross-file class metadata (REPL session classes, other files of the
/// package, dependencies) into the hierarchy.
fn inject_cross_file_classes(
    module: &Module,
    result: &mut AnalysisResult,
    cross_file_classes: Vec<&Arc<class_hierarchy::ClassInfo>>,
    pre_loaded_protocols: &[Arc<ProtocolInfo>],
    current_package: Option<&str>,
    stdlib_mode: bool,
) {
    // Filter out pre-loaded class entries whose names match a protocol
    // definition in the current module. The compiler server's class cache
    // includes synthetic protocol class entries from prior loads; injecting
    // them into the hierarchy would cause a spurious "namespace collision"
    // error when `register_module` sees the protocol name as an existing class.
    //
    // The same goes for entries named like a *pre-loaded* (cross-file)
    // protocol: the language service registers every protocol as a synthetic
    // class entry (`register_protocol_classes`) and hands those along
    // with the real cross-file classes, so a protocol defined in another file
    // would reach the hierarchy as a plain class. `has_class` then defeats
    // `assignable`'s "unknown type → compatible" escape hatch and the
    // nominal walk flags a false "declares return type P, but body returns C"
    // / "expects P, got C" for a class that structurally conforms. `beamtalk
    // build` never has such entries — protocols live only in the registry —
    // and the registry seeding below is what makes the name resolve, so
    // dropping them keeps LSP diagnostics identical to the CLI.
    let pre_loaded_classes = if !cross_file_classes.is_empty()
        && (!module.protocols.is_empty() || !pre_loaded_protocols.is_empty())
    {
        let protocol_names: std::collections::HashSet<&ecow::EcoString> = module
            .protocols
            .iter()
            .map(|p| &p.name.name)
            .chain(pre_loaded_protocols.iter().map(|p| &p.name))
            .collect();
        cross_file_classes
            .into_iter()
            .filter(|ci| !protocol_names.contains(&ci.name))
            .collect()
    } else {
        cross_file_classes
    };

    // BT-4283: before the pre-loaded entries are folded into the hierarchy
    // (which keeps one entry per name), record which class names more than
    // one package in scope declares — the same rule over the same kind of
    // scope the codegen driver uses, so the analysis sees the shadowing that
    // codegen sees.
    let shadowed = shadowed_class_names_in_scope(
        pre_loaded_classes.iter().map(|ci| &***ci),
        module,
        current_package,
        &result.class_hierarchy,
    );
    result.class_hierarchy.set_shadowed_class_names(shadowed);

    // ADR 0050 Phase 4: inject REPL-session class metadata before TypeChecking
    let has_cross_file_classes = !pre_loaded_classes.is_empty();
    if has_cross_file_classes {
        // BT-6769: a sealed class or method of an ancestor in another file is
        // known only once these are in.
        let incomplete = result
            .class_hierarchy
            .incomplete_sealed_checks(module, stdlib_mode);
        result
            .class_hierarchy
            .add_shared_classes(pre_loaded_classes);
        result.class_hierarchy.recheck_sealed_rules(
            incomplete,
            stdlib_mode,
            &mut result.diagnostics,
        );
    }
    result
        .class_hierarchy
        .unlink_superclasses_of_other_packages(module, stdlib_mode, &mut result.diagnostics);
    if has_cross_file_classes {
        // Re-propagate class kind after cross-file classes are injected.
        // Both module-local classes (whose superclass is in another file) and
        // cross-file classes (whose is_value wasn't set at extraction time) may
        // need fixup. propagate_class_kind handles AST classes from this module;
        // propagate_cross_file_class_kind handles all remaining classes.
        result.class_hierarchy.propagate_class_kind(module);
        result.class_hierarchy.propagate_cross_file_class_kind();
    }
}

/// Phases 0.5 and 0.55: register protocols, then run the trait semantic checks.
fn register_protocols_and_check_traits(
    module: &Module,
    result: &mut AnalysisResult,
    pre_loaded_protocols: &[Arc<ProtocolInfo>],
    trait_package: Option<&str>,
    external_protocols: &ProtocolDefMap,
) {
    // Phase 0.5: Protocol Registration (ADR 0068 Phase 2b)
    // Register protocol definitions from the module into the protocol registry.
    // Must happen after the class hierarchy is fully built (for namespace collision
    // checks) and before type checking (so protocol names resolve in type annotations).
    //
    // Seed the registry with pre-loaded protocols (e.g. BUnit fixture
    // protocols) *before* registering the current module's protocols so that
    // fixture protocol names are visible to conformance resolution and the
    // unresolved-class validator. Pre-loaded entries whose names also appear
    // in the current module are skipped — this mirrors `cross_file_class_infos`
    // and prevents spurious "Duplicate protocol definition" errors when a
    // fixture file is itself being compiled (its own protocols are already
    // present in the pre_loaded slice).
    let proto_diags = result.protocol_registry.seed_and_register_module_shared(
        module,
        pre_loaded_protocols,
        &result.class_hierarchy,
        trait_package,
    );
    result.diagnostics.extend(proto_diags);

    // Phase 0.55: Trait semantic checks (ADR 0127 §3 step 5, §3a, §5, §7;
    // BT-3589) — the post-`ClassHierarchy` half of the two-part expansion
    // pass Phase -1 started above. Needs both `class_hierarchy` (for
    // `resolves_selector`/`find_method` over the *flattened* hierarchy and
    // the `overriding:` superclass-chain walk) and `protocol_registry` (for
    // the protocol-side self-send bound), so it
    // cannot run any earlier than this. See `trait_expansion`'s module doc.
    result
        .diagnostics
        .extend(trait_expansion::check_after_hierarchy(
            module,
            &result.class_hierarchy,
            &result.protocol_registry,
            external_protocols,
            trait_package,
        ));
}

/// Phase 0.6: register type aliases (baked stdlib, pre-loaded, then this module's).
fn register_type_aliases(
    module: &Module,
    result: &mut AnalysisResult,
    package: &PackageContext,
    exclude_own_classes: bool,
    current_package: Option<&str>,
) {
    // Phase 0.6: Type Alias Registration (ADR 0108 Phase 2/5/8)
    // Must happen after both the class hierarchy and protocol registry are
    // fully built for the current module — aliases share the class/protocol
    // namespace, and this ordering (classes → protocols → aliases) is what
    // gives `AliasRegistry::register_module` bidirectional collision
    // detection within a single batch compile (see its doc comment).
    //
    // Seed the registry with pre-loaded aliases (e.g. other files in
    // the same package, or a dependency's exported aliases) *before*
    // registering the current module's own aliases — mirrors the protocol
    // seeding immediately above. Skip pre-loaded entries whose names also
    // appear in the current module (current-module wins), and let
    // `add_pre_loaded` itself apply the seeding-boundary exclusion for
    // `internal` entries from a *different* package (ADR 0108 Semantics) —
    // a same-package `internal` entry (e.g. another file in the same
    // multi-file package) is still seeded, since ADR 0108 scopes `internal`
    // aliases to the whole declaring *package*, not just the declaring file.
    //
    // ADR 0108 Phase 8: the same field/call also carries aliases declared in
    // earlier turns of the same REPL session — filtering out any name the
    // current module/turn itself redeclares (current turn wins, same as
    // above) keeps a live `type Foo = ...` redefinition from tripping
    // `register_module`'s duplicate-name check (ADR 0108 Semantics: a live
    // session can legally redefine an alias). `referenced_aliases` (the ADR
    // 0108 hot-reload re-check trigger, below) is what lets the Erlang side
    // re-check dependent annotation sites once this redefinition installs. A
    // REPL session has no `current_package`, so the seeding-boundary
    // exclusion above never filters a carried-over `internal` alias out.
    //
    // BT-4039: seed the compiler-baked stdlib alias snapshot
    // (`ClassHierarchy::generated_stdlib_aliases`) as the last resolution
    // tier — the alias counterpart to `ClassHierarchy::with_builtins`'s
    // always-on stdlib classes, and to `stdlib_protocols`'s last-tier
    // `uses:` fallback. Without it, application code referencing a stdlib
    // alias (`field: t :: Timeout = 5`) sees an opaque name and draws a
    // false "Type mismatch: state" warning for every member-compatible
    // default, while the same union written inline (or a package-local
    // alias) resolves fine. Seeding here — the one funnel every surface
    // (CLI `build`/`test`/`lint`, LSP diagnostics, MCP lint, compiler-port)
    // analyses through — keeps surfaces from disagreeing.
    //
    // Skipped when compiling the stdlib itself (live sources win; the
    // snapshot could lag the working tree — same rule as the protocol
    // fallback). A same-named current-module alias, pre-loaded alias, or
    // known class/protocol always wins over the snapshot (filtered
    // silently, not diagnosed — the snapshot is an implicit fallback, not
    // an explicit declaration, so it must never change the meaning of a
    // name that already resolved, nor break a package with e.g. its own
    // `Timeout` class).
    let current_alias_names: std::collections::HashSet<&EcoString> =
        module.type_aliases.iter().map(|a| &a.name.name).collect();
    if !package.alias_problems_left_to_the_build()
        && let Some(seeding) =
            replayable_alias_seeding(module, package, exclude_own_classes, current_package)
    {
        // The package's aliases were seeded once, for every file this file's own
        // declarations cannot affect: take that outcome, and leave in the
        // consulted surface what seeding here would have.
        result.alias_registry = seeding.registry.clone();
        let replayed = (seeding.diagnostics.iter())
            .filter(|d| !skips_alias_collision(package, d))
            .cloned()
            .collect();
        result.diagnostics.extend(drop_reported_alias_problems(
            package,
            current_package,
            replayed,
        ));
        for name in &seeding.consulted_names {
            consulted::record_name(name);
        }
        if seeding.scanned {
            consulted::record_scan(consulted::ScanKind::AliasSeeding);
        }
    } else {
        let (diagnostics, _) = seed_package_aliases(
            &mut result.alias_registry,
            &result.class_hierarchy,
            &result.protocol_registry,
            &current_alias_names,
            package.aliases(),
            current_package,
        );
        let seeded = diagnostics
            .into_iter()
            .filter(|seeded| !is_left_to_the_build(module, package, seeded))
            .map(|seeded| at_the_typed_name(module, package, seeded))
            .filter(|d| !skips_alias_collision(package, d))
            .collect();
        result.diagnostics.extend(drop_reported_alias_problems(
            package,
            current_package,
            seeded,
        ));
    }
    if !module.type_aliases.is_empty() {
        let alias_diags = result.alias_registry.register_module(
            module,
            &result.class_hierarchy,
            &result.protocol_registry,
        );
        let alias_diags = drop_reported_local_collisions(
            module,
            package,
            current_package,
            (&result.class_hierarchy, &result.protocol_registry),
            alias_diags,
        );
        result.diagnostics.extend(drop_reported_alias_problems(
            package,
            current_package,
            alias_diags,
        ));
    }
}

/// Seeds `registry` with the aliases outside the module under analysis: the
/// compiler-baked stdlib snapshot, then `pre_loaded_aliases` (other files of the
/// package, dependencies, earlier REPL turns), all but those named like an alias
/// the module declares itself (`own_alias_names`: the module wins). Returns the
/// diagnostics seeding reports, and whether it ran a seeding call at all (each
/// one reads the alias-seeding surface the incremental build keys on).
///
/// The one implementation of this step: [`register_type_aliases`] runs it for a
/// file, and [`build_alias_seeding`] runs it once for a package.
fn seed_package_aliases(
    registry: &mut AliasRegistry,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
    own_alias_names: &HashSet<&EcoString>,
    pre_loaded_aliases: &[Arc<AliasInfo>],
    current_package: Option<&str>,
) -> (Vec<SeededDiagnostic>, bool) {
    let mut diagnostics = Vec::new();
    let mut scanned = false;
    if !stdlib_protocols::is_stdlib_package(current_package) {
        let pre_loaded_names: HashSet<&EcoString> =
            pre_loaded_aliases.iter().map(|a| &a.name).collect();
        let baked_stdlib_aliases: Vec<Arc<AliasInfo>> =
            ClassHierarchy::generated_stdlib_aliases_shared()
                .iter()
                .filter(|info| {
                    !own_alias_names.contains(&info.name)
                        && !pre_loaded_names.contains(&info.name)
                        && !hierarchy.has_class(info.name.as_str())
                        && !protocols.has_protocol(info.name.as_str())
                })
                .map(Arc::clone)
                .collect();
        if !baked_stdlib_aliases.is_empty() {
            scanned = true;
            diagnostics.extend(registry.add_pre_loaded_attributed(
                baked_stdlib_aliases,
                hierarchy,
                protocols,
                current_package,
            ));
        }
    }
    if !pre_loaded_aliases.is_empty() {
        scanned = true;
        let cross_file_aliases: Vec<_> = pre_loaded_aliases
            .iter()
            .filter(|a| !own_alias_names.contains(&a.name))
            .cloned()
            .collect();
        diagnostics.extend(registry.add_pre_loaded_attributed(
            cross_file_aliases,
            hierarchy,
            protocols,
            current_package,
        ));
    }
    (diagnostics, scanned)
}

/// Whether `diagnostic` is a pre-loaded alias collision the caller reports
/// itself ([`PackageContext::alias_collisions`]), so a file's analysis leaves it
/// out: it is a fact about the package, not about the file being analysed.
fn skips_alias_collision(package: &PackageContext, diagnostic: &Diagnostic) -> bool {
    package.alias_collisions_reported_by_caller()
        && diagnostic.subject == Some(DiagnosticSubject::PreLoadedAliasCollision)
}

/// A clash of a typed class or protocol with a project or session alias is
/// reported at the typed name, naming the alias's file if it has one: the
/// finding's own span is an offset into the alias's declaring text.
fn at_the_typed_name(
    module: &Module,
    package: &PackageContext,
    seeded: alias_registry::SeededDiagnostic,
) -> Diagnostic {
    let mut diagnostic = seeded.diagnostic;
    // An alias without a file has no span any caller can place.
    let relocate = package.alias_problems_left_to_the_build() || seeded.file.is_none();
    let (true, Some(alias)) = (relocate, seeded.alias) else {
        return diagnostic;
    };
    let typed = (module.classes.iter().map(|c| &c.name))
        .chain(module.protocols.iter().map(|p| &p.name))
        .find(|name| name.name == alias);
    if let Some(name) = typed {
        diagnostic.span = name.span;
        if let Some(file) = seeded.file {
            diagnostic.hint = Some(format!("Type alias `{alias}` is declared in `{file}`").into());
        }
    }
    diagnostic
}

/// Whether `seeded` is a problem that project files have without the analysed
/// text, for a `package` that leaves those to the build. Kept: what is about a
/// session alias (it has no file), and a clash with a class or protocol that
/// `module` declares. A report about no one alias is a cycle among the loaded
/// aliases; one that the text closes is reported when it is registered.
fn is_left_to_the_build(
    module: &Module,
    package: &PackageContext,
    seeded: &alias_registry::SeededDiagnostic,
) -> bool {
    package.alias_problems_left_to_the_build()
        && !seeded.alias.as_ref().is_some_and(|alias| {
            seeded.file.is_none()
                || module.classes.iter().any(|class| class.name.name == *alias)
                || module.protocols.iter().any(|p| p.name.name == *alias)
        })
}

/// `diagnostics` (from registering `module`'s own aliases) without the
/// "already defined as a class/protocol" error for an alias the package reports
/// as a collision itself ([`PackageContext::alias_collisions`]): both describe
/// one clash, and the package-level report is the one that is shown, once. An
/// alias is recognised by its name span, so no other diagnostic is touched.
fn drop_reported_local_collisions(
    module: &Module,
    package: &PackageContext,
    current_package: Option<&str>,
    (hierarchy, protocols): (&ClassHierarchy, &ProtocolRegistry),
    diagnostics: Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    if !package.alias_collisions_reported_by_caller() {
        return diagnostics;
    }
    let reported: HashSet<EcoString> = package
        .alias_collisions(current_package)
        .into_iter()
        .map(|collision| collision.alias)
        .chain(package.reported_alias_names().iter().cloned())
        .collect();
    let covered: HashSet<Span> = module
        .type_aliases
        .iter()
        .filter(|alias| {
            reported.contains(&alias.name.name)
                && (hierarchy.has_class(&alias.name.name)
                    || protocols.has_protocol(&alias.name.name))
        })
        .map(|alias| alias.name.span)
        .collect();
    diagnostics
        .into_iter()
        .filter(|d| {
            !(d.category == Some(crate::source_analysis::DiagnosticCategory::Type)
                && d.subject.is_none()
                && covered.contains(&d.span)
                && d.severity == crate::source_analysis::Severity::Error)
        })
        .collect()
}

/// `diagnostics` without the ones the package's caller reports itself
/// ([`PackageContext::alias_collisions`]). A recursive alias is found again by
/// every file that sees its aliases, with the same text and span; only an equal
/// diagnostic is dropped, so one the caller does not have is kept.
fn drop_reported_alias_problems(
    package: &PackageContext,
    current_package: Option<&str>,
    mut diagnostics: Vec<Diagnostic>,
) -> Vec<Diagnostic> {
    if diagnostics.is_empty() || !package.alias_collisions_reported_by_caller() {
        return diagnostics;
    }
    let reported = package.alias_collisions(current_package);
    diagnostics.retain(|d| {
        !reported.iter().any(|c| c.diagnostic == *d)
            && !package.reported_alias_problems().contains(d)
    });
    diagnostics
}

impl PackageContext {
    /// The package's pre-loaded alias problems for `current_package`: a
    /// recursive alias ADR 0164 §3 rejects (BT-7404), or a collision, an alias
    /// named like a class or a protocol, or declared twice differently. Found
    /// once per package (the same cached seeding every file replays) and
    /// attributed to the file that declares the colliding alias, so every
    /// surface reports each collision once, in that file.
    #[must_use]
    pub fn alias_collisions(&self, current_package: Option<&str>) -> Vec<AliasCollision> {
        self.alias_seeding(current_package, || {
            build_alias_seeding(self, current_package)
        })
        .collisions
        .clone()
    }
}

/// The package's alias seeding, when a file's alias registration can take it as
/// is instead of seeding for itself — `None` when it cannot.
///
/// What seeding reports and leaves behind depends on the module only through
/// the class names, protocol names and alias names the module itself declares.
/// The package's seeding is computed against the whole package, so it is
/// the file's own seeding exactly when
///
/// - the package lists every class of every file (`exclude_own_classes`, set by
///   the callers that hand over the whole package) and this file's classes are
///   among them, so no class name is new to this file's hierarchy;
/// - the module declares no protocol and no alias, so neither the protocol
///   registry nor the alias names it seeds against differ from the package's.
///
/// Any other file seeds for itself, as it always did.
fn replayable_alias_seeding(
    module: &Module,
    package: &PackageContext,
    exclude_own_classes: bool,
    current_package: Option<&str>,
) -> Option<Arc<package_context::AliasSeeding>> {
    #[cfg(test)]
    if REPLAY_DISABLED.with(std::cell::Cell::get) {
        return None;
    }
    if !exclude_own_classes
        || !module.type_aliases.is_empty()
        || !module.protocols.is_empty()
        || !module
            .classes
            .iter()
            .all(|class| package.has_class_named(class.name.name.as_str()))
    {
        return None;
    }
    Some(package.alias_seeding(current_package, || {
        build_alias_seeding(package, current_package)
    }))
}

#[cfg(test)]
thread_local! {
    /// Test switch: seed every file for itself, as before the package's seeding
    /// was shared, so a test can compare the two.
    static REPLAY_DISABLED: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Runs `f` with every file seeding its own aliases (see `REPLAY_DISABLED`).
/// The switch is restored even if `f` panics, so a failing comparison cannot
/// leave replay off for later tests on the same thread.
#[cfg(test)]
fn without_alias_seeding_replay<R>(f: impl FnOnce() -> R) -> R {
    struct Restore;
    impl Drop for Restore {
        fn drop(&mut self) {
            REPLAY_DISABLED.with(|d| d.set(false));
        }
    }
    REPLAY_DISABLED.with(|d| d.set(true));
    let _restore = Restore;
    f()
}

/// Seeds an alias registry with `package`'s aliases the way a file with no
/// declarations of its own sees them: that file's hierarchy (the builtins and
/// the package's classes, less any named like a package protocol) and its
/// protocol registry (the package's protocols and the stdlib's).
fn build_alias_seeding(
    package: &PackageContext,
    current_package: Option<&str>,
) -> package_context::AliasSeeding {
    // Nothing built here is a read of the file being analysed.
    let _unrecorded = consulted::ConsultedScope::begin();
    let protocol_names: HashSet<&EcoString> = package.protocols().iter().map(|p| &p.name).collect();
    let mut hierarchy = ClassHierarchy::with_builtins();
    hierarchy.add_shared_classes(
        package
            .classes()
            .iter()
            .filter(|class| !protocol_names.contains(&class.name)),
    );
    let mut protocols = ProtocolRegistry::new();
    let _ = protocols.seed_and_register_module_shared(
        &Module::new(Vec::new(), Span::default()),
        package.protocols(),
        &hierarchy,
        trait_expansion::known_package(current_package),
    );
    let mut registry = AliasRegistry::new();
    let (attributed, scanned) = seed_package_aliases(
        &mut registry,
        &hierarchy,
        &protocols,
        &HashSet::new(),
        package.aliases(),
        current_package,
    );
    let collisions = attributed
        .iter()
        .filter_map(|s| {
            // A recursive alias without a file (the stdlib's baked snapshot)
            // has no place to be reported once: each file keeps it.
            let alias = match &s.recursive {
                Some(alias) => s.file.as_ref().and(Some(alias)),
                None => s.alias.as_ref().filter(|_| {
                    s.diagnostic.subject == Some(DiagnosticSubject::PreLoadedAliasCollision)
                }),
            }?;
            Some(package_context::AliasCollision {
                file: s.file.clone(),
                alias: alias.clone(),
                diagnostic: s.diagnostic.clone(),
            })
        })
        .collect();
    let diagnostics = attributed.into_iter().map(|s| s.diagnostic).collect();
    let consulted_names = if stdlib_protocols::is_stdlib_package(current_package) {
        Vec::new()
    } else {
        let pre_loaded_names: HashSet<&EcoString> =
            package.aliases().iter().map(|a| &a.name).collect();
        ClassHierarchy::generated_stdlib_aliases_shared()
            .iter()
            .filter(|info| !pre_loaded_names.contains(&info.name))
            .map(|info| info.name.clone())
            .collect()
    };
    package_context::AliasSeeding {
        registry,
        diagnostics,
        collisions,
        scanned,
        consulted_names,
    }
}

/// Phase 2: type checking (ADR 0025 Phase 1 — zero-syntax inference). Returns
/// the `TypeMap` and the known-remote provenance the block-capture check reads.
fn type_check_module(
    normalised: &normalize::NormalisedModule<'_>,
    result: &mut AnalysisResult,
    native_type_registry: Option<std::sync::Arc<type_checker::NativeTypeRegistry>>,
    skip_module_expression_lint: bool,
    current_package: Option<&str>,
) -> (
    type_checker::TypeMap,
    HashMap<Span, type_checker::known_remote::KnownRemote>,
) {
    // Phase 2: Type Checking (ADR 0025 Phase 1 — zero-syntax inference)
    // ADR 0071 Phase 3: Create type checker with package context for
    // internal method visibility enforcement (E0403).
    let mut type_checker = if let Some(pkg) = current_package {
        TypeChecker::with_package(pkg)
    } else {
        TypeChecker::new()
    };
    // ADR 0075: Wire native type registry for FFI call inference.
    if let Some(registry) = native_type_registry {
        type_checker.set_native_type_registry(registry);
    }
    type_checker.set_skip_module_expression_lint(skip_module_expression_lint);
    type_checker.check_normalised_with_protocols_and_aliases(
        normalised,
        &result.class_hierarchy,
        &result.protocol_registry,
        &result.alias_registry,
    );
    let module: &Module = normalised;
    result.diagnostics.extend(type_checker.take_diagnostics());
    // ADR 0108 hot-reload re-check trigger: sorted, deduplicated snapshot of
    // every alias name this compile's annotations transitively depended on —
    // see the field's own doc.
    let mut referenced_aliases: Vec<EcoString> =
        type_checker.take_referenced_aliases().into_iter().collect();
    referenced_aliases.sort();
    result.referenced_aliases = referenced_aliases;
    // Capture the method-return-type inferences this same
    // `TypeChecker` pass already computed, so codegen's return-type
    // writeback pass can consume them instead of re-running inference.
    result.method_return_types = type_checker.take_method_return_types();
    let type_map = type_checker.take_type_map();
    // ADR 0126 §6: known-remote provenance recorded during the pass just
    // taken above — consumed below by the block-argument Hint check, which
    // runs after inference with no live `TypeEnv`.
    let known_remote_spans = type_checker.take_known_remote_spans();

    // Lint redundant local-variable type annotations using the
    // populated TypeMap. Must run before the Analyser consumes `type_map`.
    attribute_pass_findings(module, result, |module, result| {
        validators::check_redundant_local_type_annotation(
            module,
            &type_map,
            &mut result.diagnostics,
        );
        // BT-4719: opt-in (dropped by the `[diagnostics]` policy unless enabled).
        validators::check_narrowing_local_type_annotation(
            module,
            &type_map,
            &result.class_hierarchy,
            &mut result.diagnostics,
        );
    });

    (type_map, known_remote_spans)
}

/// Phase 3: block context analysis (captures, mutations, context determination).
fn analyse_block_contexts(
    module: &Module,
    result: &mut AnalysisResult,
    scope: scope::Scope,
    type_map: type_checker::TypeMap,
    known_remote_spans: &HashMap<Span, type_checker::known_remote::KnownRemote>,
) {
    // Phase 3: Block Context Analysis (captures, mutations, context determination)
    // Receive scope from NameResolver and TypeMap from TypeChecker
    let mut analyser = Analyser::with_scope(scope, type_map);

    analyser.attribute_provisions(&result.class_hierarchy, module);
    analyser.analyse_module(module);
    // ADR 0103 Phase 2: block-capture sendability. Runs here where
    // both the type_map (owned by the analyser) and the computed block captures
    // are live.
    attribute_pass_findings(module, result, |module, result| {
        let sendability_aliases = validators::check_block_capture_sendability(
            module,
            &result.class_hierarchy,
            analyser.type_map(),
            &analyser.result.block_info,
            Some(&result.alias_registry),
            known_remote_spans,
            &mut result.diagnostics,
        );
        result.merge_referenced_aliases(sendability_aliases);
    });
    // ADR 0115 Phase 2: recover the `TypeMap` by destructuring
    // `analyser` here — a consuming accessor mid-pass isn't viable since
    // `analyser.result` is still read/moved-from below (`diagnostics`, then
    // `block_info`), per the ADR 0115 Phase 1 spike's §1d plumbing note.
    let Analyser {
        result: analyser_result,
        type_map: analyser_type_map,
        ..
    } = analyser;
    result.diagnostics.extend(analyser_result.diagnostics);
    result.block_info = analyser_result.block_info;
    result.type_map = analyser_type_map;
}

/// Inputs the post-analysis validator run needs beyond `module` and the
/// [`AnalysisResult`] under construction.
///
/// Gathers what `analyse_full` previously kept as locals, so the validator
/// phases can live in their own functions (BT-5042) without a long
/// parameter list.
#[allow(clippy::struct_excessive_bools)] // Independent orthogonal flags, not a state machine.
struct ValidatorContext<'a> {
    /// The module as the user wrote it, before trait flattening.
    written_module: &'a Module,
    /// What the Erlang modules the package can call export (ADR 0075).
    native_type_registry: Option<&'a type_checker::NativeTypeRegistry>,
    known_vars: &'a [&'a str],
    stdlib_mode: bool,
    skip_module_expression_lint: bool,
    known_erlang_modules: &'a crate::ffi_type_specs::KnownErlangModules,
    is_stub_file: bool,
    known_packages: Option<&'a std::collections::HashSet<String>>,
    current_package: Option<&'a str>,
    /// See [`crate::CompilerOptions::is_test_source`].
    is_test_source: bool,
    provision_packages: &'a HashMap<EcoString, EcoString>,
    /// See [`crate::CompilerOptions::loaded_superclasses`].
    loaded_superclasses: Option<&'a HashMap<String, String>>,
    knowledge_scope: KnowledgeScope,
}

/// Runs every `validators::check_*` pass over `module` in phase order
/// (Phases 4–8 of [`analyse_full`]), appending to `result.diagnostics`.
/// `report_unknown_names` is the open-world gate for the unresolved-name
/// checks, decided in [`analyse_full`].
///
/// Order is observable in the emitted diagnostics, so the phases below run
/// in exactly the order they did inline.
fn run_validators(
    module: &Module,
    result: &mut AnalysisResult,
    cx: &ValidatorContext<'_>,
    report_unknown_names: bool,
) {
    // Phase 4: Abstract instantiation check
    validators::check_abstract_instantiation(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    run_class_aware_validators(module, result, cx);
    run_native_and_match_validators(module, result, cx);
    run_structural_validators(module, result, cx, report_unknown_names);
    run_visibility_validators(module, result, cx);
}

/// Runs `validate`, a pass that only reports on `module`, and attributes to its protocol whatever it finds
/// in a method flattened in from one (ADR 0127): the span of such a finding is in
/// the protocol's file. A finding is in the provisions of one `uses:` of one class
/// when a run without them does not report it, so a pass needs to know nothing
/// about provisions. The passes that build something as they go (name resolution,
/// type checking, block analysis) attribute by the method they are in instead.
fn attribute_pass_findings(
    module: &Module,
    result: &mut AnalysisResult,
    validate: impl Fn(&Module, &mut AnalysisResult),
) {
    let mut provisions: BTreeMap<(EcoString, EcoString), Vec<(EcoString, Span)>> = BTreeMap::new();
    for class in &module.classes {
        for method in &class.methods {
            let selector = method.selector.name();
            if let Some(protocol) = result
                .class_hierarchy
                .provision_of(&class.name.name, &selector)
            {
                provisions
                    .entry((class.name.name.clone(), protocol))
                    .or_default()
                    .push((selector, method.span));
            }
        }
    }

    let before = result.diagnostics.len();
    validate(module, result);
    if provisions.is_empty() || result.diagnostics.len() == before {
        return;
    }
    let mut found = result.diagnostics.split_off(before);
    let earlier = std::mem::take(&mut result.diagnostics);

    for ((user, protocol), methods) in provisions {
        let mut without = module.clone();
        for class in without.classes.iter_mut().filter(|c| c.name.name == user) {
            class
                .methods
                .retain(|m| !methods.iter().any(|(s, _)| *s == m.selector.name()));
        }
        validate(&without, result);
        let mut remaining = std::mem::take(&mut result.diagnostics);
        // Findings already attributed take their copies first, so that of two
        // alike findings the other one is left for this provision.
        for attributed in [true, false] {
            for diagnostic in found
                .iter_mut()
                .filter(|d| d.provision.is_some() == attributed)
            {
                if let Some(index) = remaining
                    .iter()
                    .position(|d| d.span == diagnostic.span && d.message == diagnostic.message)
                {
                    remaining.swap_remove(index);
                } else if !attributed
                    // A finding about a class is at its name, in the module's file.
                    && !module.classes.iter().any(|c| c.name.span == diagnostic.span)
                    && methods.iter().any(|(_, span)| {
                        span.start() <= diagnostic.span.start()
                            && diagnostic.span.end() <= span.end()
                    })
                {
                    diagnostic.set_provision_origin(protocol.clone(), user.clone());
                }
            }
        }
    }

    result.diagnostics = earlier;
    result.diagnostics.append(&mut found);
}

/// `(class, selector)` to protocol, for the instance methods of `module` that are
/// flattened provisions.
fn provided_methods(
    hierarchy: &ClassHierarchy,
    module: &Module,
) -> HashMap<(EcoString, EcoString), EcoString> {
    let methods = module.classes.iter().flat_map(|class| {
        let name = &class.name.name;
        class.methods.iter().map(move |m| (name, m.selector.name()))
    });
    methods
        .filter_map(|(class, selector)| {
            let protocol = hierarchy.provision_of(class, &selector)?;
            Some(((class.clone(), selector), protocol))
        })
        .collect()
}

/// Phase 5: class-aware diagnostics.
fn run_class_aware_validators(
    module: &Module,
    result: &mut AnalysisResult,
    cx: &ValidatorContext<'_>,
) {
    // Phase 5: Class-aware diagnostics
    validators::check_actor_new_usage(module, &result.class_hierarchy, &mut result.diagnostics);
    validators::check_object_new_usage(module, &result.class_hierarchy, &mut result.diagnostics);
    validators::check_new_field_names(module, &result.class_hierarchy, &mut result.diagnostics);
    // Reject user names that collide with the reserved internal `__`
    // state-key namespace (`__local__…`, `__methods__`, `__class_mod__`).
    validators::check_reserved_internal_names(module, &mut result.diagnostics);
    // Reject method declarations for the equality operators codegen
    // lowers straight to Erlang BIFs (`=:=`, `=/=`, `==`, `/=`, ADR 0002) —
    // they never dispatch, so such a method is silently dead code.
    validators::check_non_overridable_operator_methods(module, &mut result.diagnostics);
    // BT-6774, BT-6845: `hash`, `isNil`, `class` and the others that the
    // compiler answers itself, so a class's own would never be used.
    validators::check_compiler_answered_methods(
        module,
        &result.class_hierarchy,
        cx.stdlib_mode,
        &mut result.diagnostics,
    );
    validators::check_empty_method_bodies(module, &mut result.diagnostics);
    // ADR 0153: a class has no slots, so class-side `self.x` is an error.
    validators::check_class_side_self_field_access(module, &mut result.diagnostics);
    // BT-6644: `self.x` where `x` is no declared field is a compile error.
    validators::check_undeclared_self_fields(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-4302: a class method that creates a resource tied to the caller.
    validators::check_class_method_ffi(module, result, cx.native_type_registry);
    // ADR 0131 §6 and Phase 0 (BT-3745): outer-local writes that no
    // construct threads back are compile errors, not silent wrong answers.
    validators::check_local_threading(
        module,
        &result.class_hierarchy,
        Some(&result.type_map),
        cx.known_vars,
        &mut result.diagnostics,
    );
    validators::check_value_slot_assignment(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // Warn when a TestCase subclass's `setUp` mutates a field via
    // `self.field := value` but its last statement doesn't return the
    // updated self — the mutation is silently dropped for the test method.
    validators::check_testcase_setup_drops_field_assignments(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // ADR 0103: `handleScope:` is only meaningful on Object-kind classes.
    validators::check_handle_scope_on_object(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // ADR 0123 §1–§2: `shapeVersion:`/`migrateFromVN:` native refusal,
    // unreachable-migration warning and
    // Dictionary-return-type check.
    validators::check_shape_version_and_migrations(module, &mut result.diagnostics);
    // ADR 0103: nudge undeclared FFI-wrapping handle classes. Suppressed for
    // stdlib compilation — the builtin tier table already covers the stdlib.
    if !cx.stdlib_mode {
        validators::check_undeclared_handle_class(
            module,
            &result.class_hierarchy,
            &mut result.diagnostics,
        );
    }
    // Reject cast (!) on value types
    validators::check_cast_on_value_type(module, &result.class_hierarchy, &mut result.diagnostics);
    // Warn on redundant assignment (x := x)
    validators::check_redundant_assignment(module, &mut result.diagnostics);
    // Warn on literal boolean conditions (always true / always false)
    validators::check_literal_boolean_condition(module, &mut result.diagnostics);
    // BT-6751: a stored loop condition that reads a local the body assigns
    validators::check_stored_loop_condition(module, &mut result.diagnostics);
    // Warn on redundant `super initialize` in Actor initialize methods (ADR 0078 Phase 2)
    validators::check_redundant_super_initialize(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-6635: a concrete class must define the abstract methods it inherits
    validators::check_inherited_abstract_methods(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-7030: a generic class that says nothing about its generic superclass
    validators::check_generic_superclass_arguments(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // Error on -> Nil return type on Value instance methods
    validators::check_value_nil_return(module, &result.class_hierarchy, &mut result.diagnostics);
    // Validate supervisionPolicy overrides + warn for children without explicit policy
    validators::check_supervision_policy_override(module, &mut result.diagnostics);
    validators::check_children_supervision_policy(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-4567: `class secretState` / `class secretSelectors` declarations
    actor_secrets::check_actor_secret_declarations(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-6858: `class hibernateAfter` declarations
    actor_hibernation::check_actor_hibernation(
        module,
        &result.class_hierarchy,
        cx.native_type_registry,
        &mut result.diagnostics,
    );
    // BT-6812: `class secretFields` declarations
    value_secrets::check_value_secret_declarations(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // ADR 0135 §2: class-side supervisor configuration is a compile error
    validators::check_class_side_supervisor_config(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
}

/// Phase 5 (continued): native-actor, slot, `late`, `match:` and effect-free-statement validation.
fn run_native_and_match_validators(
    module: &Module,
    result: &mut AnalysisResult,
    cx: &ValidatorContext<'_>,
) {
    // BT-6659: a `when:` guard may hold only guard expressions
    validators::check_match_guard_expressions(module, &mut result.diagnostics);
    // Native actor validation (ADR 0056)
    validators::check_native_state_fields(module, &result.class_hierarchy, &mut result.diagnostics);
    // BT-4577: a native actor's instance methods must be `self delegate`
    validators::check_native_actor_instance_method_bodies(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    validators::check_native_delegate_return_type(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );
    // BT-4961/BT-4964: a concrete class under a native class must declare its own `native:`
    validators::check_native_subclass_declares_native(
        module,
        &result.class_hierarchy,
        cx.stdlib_mode,
        &mut result.diagnostics,
    );
    // Reserved-word backing-function check for native Objects (ADR 0101)
    validators::check_native_delegate_reserved_word(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Error on data keyword / class-kind mismatch (ADR 0067 Phase 4)
    validators::check_data_keyword_class_kind(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Error on Value subclass slots that collide on the auto-generated
    // `with*:` setter selector (case-insensitive first-letter collision).
    validators::check_value_slot_case_collision(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Error on malformed `late` slot declarations (ADR 0124 §1, §5, B1):
    // `late field:` on a Value, no type annotation, a nil-admitting type
    // (BT-4061), or a default value.
    let late_slot_aliases = validators::check_late_slot_declarations(
        module,
        &result.class_hierarchy,
        &result.protocol_registry,
        &result.alias_registry,
        &mut result.diagnostics,
    );
    result.merge_referenced_aliases(late_slot_aliases);

    // Codegen's list of the fields an actor's start checks for a value
    // (`requires_definite_assignment`) expands the alias of each default-less
    // typed slot (BT-6370).
    let init_nil_check_aliases =
        definite_assignment::init_nil_check_alias_deps(module, &result.alias_registry);
    result.merge_referenced_aliases(init_nil_check_aliases);

    // Warn on an unguarded `late`-slot read reachable from
    // `terminate:`/`handleInfo:` (ADR 0124 §4d, B6): both lifecycle hooks
    // swallow a raised error rather than crashing, so a read that raises
    // `UninitializedStateError` there fails silently.
    validators::check_unguarded_late_reads_in_lifecycle_hooks(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Warn on a `handleInfo:` whose body is a `match:` with no catch-all arm
    // (ADR 0134, BT-3959): an unmatched stray message raises
    // `#pattern_mismatch` and, since errors in `handleInfo:` crash the
    // server, takes it down.
    validators::check_handle_info_catch_all(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Error on `self after: ms` without its message, and on a message that can't
    // be sent later (ADR 0172 §2).
    validators::check_later_sends(module, &result.class_hierarchy, &mut result.diagnostics);

    // Warn on a `PendingCall send:to:` in an actor whose `handleInfo:` never
    // sees the answer (ADR 0168 § 5).
    validators::check_pending_call_receiver(
        module,
        &result.class_hierarchy,
        &mut result.diagnostics,
    );

    // Warn on a raw message to an actor that never sees it (ADR 0172 § 6).
    validators::check_raw_messages(
        module,
        &result.class_hierarchy,
        &result.type_map,
        &mut result.diagnostics,
    );

    // Warn on a `match:` arm whose body is a bare block literal (BT-4028):
    // the arm answers the Block without running it. Skipped when every arm
    // is a block literal (an intentional block-valued match).
    validators::check_match_arm_block(module, &mut result.diagnostics);

    // Error on non-exhaustive match: for sealed types (e.g. Result missing error: arm)
    validators::check_match_exhaustiveness(module, &mut result.diagnostics);

    // Warn on local variable assignments inside match arm bodies (footgun — the
    // assignment has no effect because Core Erlang case arms don't leak bindings).
    validators::warn_assignment_in_match_arms(module, &mut result.diagnostics);

    // Lint on effect-free statements (suppressed during normal compile).
    // Module-level expressions are checked by default; set skip_module_expression_lint
    // to opt out (bootstrap-test compilation uses this).
    validators::check_effect_free_statements(
        module,
        &result.type_map,
        &mut result.diagnostics,
        cx.skip_module_expression_lint,
    );
}

/// Phases 5b–7: structural validation, module-level validation and package-qualifier validation.
fn run_structural_validators(
    module: &Module,
    result: &mut AnalysisResult,
    cx: &ValidatorContext<'_>,
    report_unknown_names: bool,
) {
    // What to say of a `package@Name` that nothing declares. Only a view of the
    // whole project knows all classes of the package (a workspace has it when it
    // loads a file of a project). At the prompt, and in a file outside a project,
    // the class may be loaded later.
    let unknown_qualified = match (report_unknown_names, cx.knowledge_scope) {
        (false, _) => validators::Unknown::NotReported,
        (true, KnowledgeScope::ProjectComplete) => validators::Unknown::Error,
        (true, _) => validators::Unknown::Warning,
    };

    // Phase 5b: Structural validation
    // Only check unresolved classes when unknown means undeclared. Otherwise
    // any class reference might be a cross-file dependency that we simply
    // don't know about yet.
    if report_unknown_names {
        validators::check_unresolved_classes(
            module,
            &result.class_hierarchy,
            &result.protocol_registry,
            &mut result.diagnostics,
        );
    }
    // BT-7127: warn when a class is compiled as an actor only because its
    // superclass is unknown. What a workspace has loaded is known exactly, so
    // such a compile needs no other knowledge.
    if report_unknown_names || cx.loaded_superclasses.is_some() {
        validators::check_superclass_known(
            module,
            &result.class_hierarchy,
            cx.loaded_superclasses,
            unknown_qualified == validators::Unknown::Error,
            &mut result.diagnostics,
        );
    }
    // BT-6523 (and ADR 0108's alias typos): warn when a type annotation
    // names no class, protocol, alias or type parameter. Gated on
    // `report_unknown_names` for the same open-world reason as the
    // unresolved-class check above: a class from a file or dependency this
    // run has not seen would be a false positive, not a real typo.
    if report_unknown_names {
        validators::check_unresolved_type_annotations(
            module,
            &result.class_hierarchy,
            &result.protocol_registry,
            &result.alias_registry,
            &mut result.diagnostics,
        );
    }
    // ADR 0107 Phase A: validate `Pattern::Type` class names in
    // `match:` arms (unknown class, abstract class with no subclass, `Character`
    // exclusion). A class with subclasses is legal (BT-4319).
    // The unknown-class branch is internally gated on `report_unknown_names`,
    // same open-world policy as `check_unresolved_classes` above; the
    // abstract-class and `Character` checks run unconditionally.
    validators::check_type_pattern_classes(
        module,
        &result.class_hierarchy,
        &result.protocol_registry,
        report_unknown_names,
        &mut result.diagnostics,
    );
    // Warn on Erlang FFI calls to unknown modules. `known_erlang_modules`
    // carries the installed OTP, the runtime's apps and the package's own
    // dependency/native modules (BT-4022, BT-4724); a disabled set skips
    // the check.
    result.unresolved_ffi_checked = cx.known_erlang_modules.check_enabled();
    validators::check_unresolved_ffi_modules(
        module,
        cx.known_erlang_modules,
        &mut result.diagnostics,
    );
    // Warn on Erlang FFI calls with wrong arity for known functions.
    validators::check_ffi_arity(module, &mut result.diagnostics);
    // `declare native:` is only valid in stubs/.
    validators::check_native_declaration_location(module, cx.is_stub_file, &mut result.diagnostics);

    // Phase 6: Module-level validation
    let module_diags = module_validator::validate_single_definition(module);
    result.diagnostics.extend(module_diags);

    // Phase 7: Package qualifier validation (ADR 0070 Phase 2)
    let names = validators::PackageNames {
        known_packages: cx.known_packages,
        current_package: cx.current_package,
        hierarchy: &result.class_hierarchy,
        protocols: &result.protocol_registry,
        aliases: &result.alias_registry,
        unknown: unknown_qualified,
    };
    validators::check_package_qualifiers(cx.written_module, &names, &mut result.diagnostics);
    // `package@Class` as a type (ADR 0070 §4)
    validators::check_type_name_packages(cx.written_module, &names, &mut result.diagnostics);
}

/// Phase 8: visibility enforcement (ADR 0071).
fn run_visibility_validators(
    module: &Module,
    result: &mut AnalysisResult,
    cx: &ValidatorContext<'_>,
) {
    // Phase 8: Visibility enforcement (ADR 0071)
    // E0401: cross-package internal class references
    // E0402: leaked visibility — internal class/alias in public signature
    validators::check_class_visibility(
        module,
        &result.class_hierarchy,
        &result.alias_registry,
        cx.current_package,
        cx.is_test_source,
        cx.provision_packages,
        &mut result.diagnostics,
    );
    // E0402 (ADR 0164 §4): an internal recursive alias in any exported
    // signature, which cannot be inlined there. No other package reads the
    // signatures of a test source.
    if !cx.is_test_source {
        validators::check_internal_recursive_alias_exports(
            module,
            &result.class_hierarchy,
            &result.alias_registry,
            cx.current_package,
            &mut result.diagnostics,
        );
    }
    // ADR 0127 §3 "Name resolution": flattened provisions are checked
    // against their protocol's package instead.
    validators::check_provision_visibility(
        module,
        &result.class_hierarchy,
        cx.current_package,
        cx.provision_packages,
        &mut result.diagnostics,
    );
    // E0402: internal method satisfying a public protocol requirement
    validators::check_leaked_method_visibility(
        module,
        &result.class_hierarchy,
        &result.protocol_registry,
        cx.current_package,
        &mut result.diagnostics,
    );
    // E0402 (ADR 0108 Semantics): a public alias whose expansion
    // transitively reaches an internal class/alias leaks it, even when the
    // internal name never appears directly in any signature. Nobody outside
    // the package can use an alias of a test source.
    if !cx.is_test_source {
        validators::check_alias_leaked_visibility(
            module,
            &result.class_hierarchy,
            &result.alias_registry,
            cx.current_package,
            &mut result.diagnostics,
        );
    }
    // W0401: subclass method shadowing an internal superclass method
    // Only meaningful in a package context — skip for REPL/scripts
    if cx.current_package.is_some() {
        validators::check_internal_method_shadow(
            module,
            &result.class_hierarchy,
            &mut result.diagnostics,
        );
    }
}

mod analyser;
use analyser::{Analyser, ExprContext};

#[cfg(test)]
mod tests;
