// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//! Static class hierarchy for compile-time method resolution.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module implements the `ClassHierarchy` domain service from ADR 0006 Phase 1a.
//! It provides compile-time knowledge of the full class hierarchy, consumed by:
//! - **Codegen**: method table generation, actor detection, fast-path decisions
//! - **LSP**: completions with inherited methods, hover info
//! - **Diagnostics**: sealed class enforcement, method existence validation
//!
//! The hierarchy uses simple depth-first MRO (no multiple inheritance).
use crate::ast::{ClassDefinition, MethodDefinition, Module};
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use ecow::EcoString;
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, OnceLock};
mod builtins;
pub(crate) mod class_info;
mod class_map;
pub(crate) mod declared_type;
mod hierarchy_queries;
mod method_resolution;

/// `(path, source text)` of every stdlib file declaring a provision-bearing
/// protocol, from `generated_builtins.rs` — read by
/// [`crate::semantic_analysis::stdlib_protocols`] (BT-3915).
pub(crate) fn generated_stdlib_protocol_files() -> Vec<(&'static str, &'static str)> {
    builtins::stdlib_protocol_files()
}
#[cfg(test)]
mod tests;
pub use class_info::{
    AutoConstructors, ClassInfo, DirectConstructors, InitializeAssignsSummary, MethodInfo,
    ResourceMethod, SuperclassTypeArg, format_default_value,
};
pub use declared_type::{DeclaredShapeField, DeclaredType};
pub use hierarchy_queries::{
    Ancestors, AncestorsOrObject, superclass_chain_includes_actor, superclass_chain_includes_value,
};
/// Per-class selector index: maps class name → (selector → method vec position).
type SelectorIndexMap = HashMap<EcoString, HashMap<EcoString, usize>>;

#[cfg(any(test, feature = "test"))]
thread_local! {
    /// Test-only instrumentation: counts calls to
    /// [`ClassHierarchy::build_with_options`] (which [`ClassHierarchy::build`]
    /// delegates to) — the from-scratch hierarchy construction pass. Used by a
    /// codegen test to verify that a driver threading an `AnalysisResult` into
    /// codegen via `generate_analysed_module` doesn't trigger a second
    /// build. `#[cfg(any(test, feature = "test"))]` — compiled out of plain
    /// release/production builds (ADR 0117 Decision step 5): the `feature =
    /// "test"` half exists because the codegen test that reads this lives in
    /// the standalone `beamtalk-codegen` crate, whose own tests need it to
    /// see this (`#[cfg(test)]` alone only applies to this crate's own
    /// `--cfg test` build).
    ///
    /// Thread-local, not a shared global counter — see
    /// `type_checker::CHECK_MODULE_CALL_COUNT`'s doc for why a global counter's
    /// absolute value would be meaningless under `cargo test`'s concurrency.
    pub static BUILD_CALL_COUNT: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };

    /// Test-only instrumentation (BT-5910): counts deep clones of the cached
    /// builtin hierarchy made by [`ClassHierarchy::with_builtins`]. Pins that
    /// one `analyse_full` clones the builtins at most once. Thread-local for
    /// the same reason as [`BUILD_CALL_COUNT`].
    pub static BUILTIN_CLONE_COUNT: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}
/// The classes some of whose class methods the runtime answers itself when a
/// subclass is sent them, without running the body: an actor's or a
/// supervisor's start, and a test run (`beamtalk_class_dispatch`'s
/// `class_object_send/4` and the `test_run` and `named_spawn` verdicts of its
/// owner memo). A class method inherited from one of them keeps the dynamic
/// send ([`ClassHierarchy::inherited_direct_call_definer`]): the run-time guard
/// declines a direct call of such a selector on every send
/// (`beamtalk_class_dispatch:in_caller_owner/2`), so it would only cost time.
const RUNTIME_ANSWERED_CLASSES: &[&str] = &["Actor", "Supervisor", "DynamicSupervisor", "TestCase"];

/// Static class hierarchy built during semantic analysis.
///
/// Provides compile-time knowledge of the full class hierarchy,
/// including built-in classes and user-defined classes from the AST.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ClassHierarchy {
    classes: class_map::ClassMap,
    /// Per-class selector → method-vec index for instance methods.
    /// Enables O(1) selector lookups instead of linear scans.
    method_indexes: Arc<SelectorIndexMap>,
    /// Per-class selector → method-vec index for class methods.
    class_method_indexes: Arc<SelectorIndexMap>,
    /// Names of synthetic protocol class entries.
    ///
    /// Tracked so `merge()` can prefer real class definitions over
    /// synthetic protocol entries when files define both.
    protocol_classes: HashSet<EcoString>,
    /// How complete the knowledge injected into this hierarchy is.
    ///
    /// Stamped by `analyse_full` from the orchestrator's
    /// `CompilerOptions::knowledge_scope`. Defaults to
    /// [`KnowledgeScope::ModuleOnly`]; consulted by the receiver-knowledge
    /// classifier (ADR 0100 Rule 2).
    knowledge_scope: crate::semantic_analysis::receiver_knowledge::KnowledgeScope,
    /// Classes and protocols declared outside the module under analysis whose
    /// definitions may not be in `classes` (yet). Read only through
    /// [`Self::is_declared`].
    declared_names: Arc<HashSet<EcoString>>,
    /// The class names more than one package in this compilation's scope
    /// declares (BT-4151/BT-4283), installed by `analyse_full` and the
    /// codegen driver from [`crate::semantic_analysis::shadowed_class_names_in_scope`].
    /// Read only through [`Self::is_shadowed_class`].
    shadowed_class_names: crate::semantic_analysis::ShadowedClassNames,
}
impl ClassHierarchy {
    /// Returns true if the given class name is a built-in class.
    ///
    /// This is a fast O(1) check suitable for hot paths.
    #[must_use]
    pub fn is_builtin_class(name: &str) -> bool {
        builtins::is_builtin_class(name)
    }
    /// Returns true if `name` is a built-in class identified by its Erlang
    /// term shape rather than a tagged constructor (BT-4964; today `String`).
    #[must_use]
    pub fn is_term_shape_builtin_class(name: &str) -> bool {
        builtins::is_term_shape_builtin_class(name)
    }

    /// Returns true if the given class name has runtime shadowing protection.
    ///
    /// Only stdlib classes with the `bt@stdlib@` module prefix are protected
    /// at runtime.
    #[must_use]
    pub fn is_runtime_protected_class(name: &str) -> bool {
        builtins::is_runtime_protected_class(name)
    }
    /// Returns true if the given class name is a *generated* stdlib built-in
    /// class — one with a real `stdlib/src/*.bt` source file, parsed by
    /// `beamtalk build-stdlib`.
    ///
    /// ADR 0119 step 0: this is the one correct, already-parsed
    /// answer to "is this a known stdlib class" — `beamtalk-codegen`'s
    /// `is_known_stdlib_type` delegates to it instead of the deleted
    /// `STDLIB_CLASS_NAMES` file-stem directory scan.
    #[must_use]
    pub fn is_generated_builtin_class(name: &str) -> bool {
        builtins::is_generated_builtin_class(name)
    }
    /// Build a selector-to-index map from a method vec.
    fn build_selector_index(methods: &[MethodInfo]) -> HashMap<EcoString, usize> {
        let mut index = HashMap::with_capacity(methods.len());
        for (i, m) in methods.iter().enumerate() {
            index.entry(m.selector.clone()).or_insert(i);
        }
        index
    }
    /// Build selector indexes for all classes in the map.
    fn build_all_indexes(classes: &class_map::ClassMap) -> (SelectorIndexMap, SelectorIndexMap) {
        let mut mi = HashMap::with_capacity(classes.iter_unrecorded().len());
        let mut cmi = HashMap::with_capacity(classes.iter_unrecorded().len());
        for (name, info) in classes.iter_unrecorded() {
            mi.insert(name.clone(), Self::build_selector_index(&info.methods));
            cmi.insert(
                name.clone(),
                Self::build_selector_index(&info.class_methods),
            );
        }
        (mi, cmi)
    }
    /// Rebuild the selector indexes of just the named classes (BT-5910).
    ///
    /// Use after adding or mutating a bounded set of classes so the builtin
    /// indexes are not rebuilt. Names no longer in the map have their index
    /// entries dropped.
    pub fn reindex_classes<'a>(&mut self, names: impl IntoIterator<Item = &'a EcoString>) {
        for name in names {
            if let Some(info) = self.classes.get_unrecorded(name) {
                let mi = Self::build_selector_index(&info.methods);
                let cmi = Self::build_selector_index(&info.class_methods);
                Arc::make_mut(&mut self.method_indexes).insert(name.clone(), mi);
                Arc::make_mut(&mut self.class_method_indexes).insert(name.clone(), cmi);
            } else {
                Arc::make_mut(&mut self.method_indexes).remove(name);
                Arc::make_mut(&mut self.class_method_indexes).remove(name);
            }
        }
    }

    /// Rebuild selector indexes for all classes.
    ///
    /// Call after bulk mutations (e.g. `add_module_classes`, `merge`, `add_from_beam_meta`)
    /// so that `resolves_selector` / `find_method` use O(1) lookups.
    pub fn rebuild_all_indexes(&mut self) {
        let (mi, cmi) = Self::build_all_indexes(&self.classes);
        self.method_indexes = Arc::new(mi);
        self.class_method_indexes = Arc::new(cmi);
    }
    /// Build a class hierarchy from built-in definitions and a parsed module.
    ///
    /// Returns `(hierarchy, diagnostics)` where diagnostics may include
    /// errors (e.g., sealed class violations). Hierarchy construction is
    /// infallible: problems are reported as diagnostics, never as a failure.
    pub fn build(module: &Module) -> (Self, Vec<Diagnostic>) {
        Self::build_with_options(module, false)
    }
    /// Build a class hierarchy with explicit stdlib compilation mode.
    ///
    /// When `stdlib_mode` is true, built-in classes (e.g. `Character`) are
    /// permitted to subclass sealed classes. This exemption is **not** granted
    /// based on class name alone — only when the compiler knows it is compiling
    /// stdlib sources.
    ///
    /// Returns `(hierarchy, diagnostics)`; construction is infallible.
    pub fn build_with_options(module: &Module, stdlib_mode: bool) -> (Self, Vec<Diagnostic>) {
        // Test-only instrumentation — see `BUILD_CALL_COUNT`'s doc.
        #[cfg(any(test, feature = "test"))]
        BUILD_CALL_COUNT.with(|c| c.set(c.get() + 1));

        let mut hierarchy = Self::with_builtins();
        let diagnostics = hierarchy.add_module_classes(module, stdlib_mode);
        // Only the module's own classes changed; the builtin indexes cloned
        // from the cache are already correct (BT-5910).
        hierarchy.reindex_classes(module.classes.iter().map(|c| &c.name.name));
        #[cfg(any(test, feature = "test"))]
        {
            let (mi, cmi) = Self::build_all_indexes(&hierarchy.classes);
            debug_assert!(
                mi == *hierarchy.method_indexes && cmi == *hierarchy.class_method_indexes,
                "incremental reindex diverged from a full rebuild"
            );
        }
        (hierarchy, diagnostics)
    }
    /// Register protocol definitions as synthetic class entries.
    ///
    /// Each protocol definition (e.g., `protocol Printable`) gets a synthetic
    /// `ClassInfo` entry as a sealed abstract subclass of `Protocol`, with
    /// class-side methods `requiredMethods` and `conformingClasses`.
    ///
    /// This enables LSP features (completions, `has_class` checks) to work
    /// with protocol names the same way they work with class names.
    ///
    /// Called from the language service layer *after* `build()`, not during it,
    /// to avoid interfering with `ProtocolRegistry::register_module`'s
    /// namespace collision checks.
    pub fn register_protocol_classes(&mut self, module: &Module) {
        let mut inserted = false;
        for protocol_def in &module.protocols {
            let name = &protocol_def.name.name;
            // Don't overwrite real classes (namespace collision is diagnosed elsewhere)
            if self.classes.contains_key(name.as_str()) {
                continue;
            }
            let class_methods = vec![
                MethodInfo::synthesized(
                    "requiredMethods",
                    name.clone(),
                    Some(DeclaredType::simple("List")),
                    vec![],
                    Some(
                        format!("Return the required method selectors for the `{name}` protocol.")
                            .into(),
                    ),
                )
                .sealed(),
                MethodInfo::synthesized(
                    "conformingClasses",
                    name.clone(),
                    Some(DeclaredType::simple("List")),
                    vec![],
                    Some(format!("Return the classes conforming to the `{name}` protocol.").into()),
                )
                .sealed(),
            ];
            self.classes.insert(
                name.clone(),
                ClassInfo {
                    name: name.clone(),
                    // Synthetic protocol root: no .bt source, no synthesized constructors.
                    auto_ctors: None,
                    superclass: Some("Protocol".into()),
                    is_sealed: true,
                    is_abstract: true,
                    is_typed: true,
                    is_internal: false,
                    package: None,
                    is_value: false,
                    is_native: false,
                    handle_scope: None,
                    surface_incomplete: false,
                    // Synthetic: no `.bt` `new:` to inspect.
                    in_caller_constructors: Vec::new(),
                    resource_methods: Vec::new(),
                    slot_getters: Vec::new(),
                    // Synthetic entry: no compiled module exists.
                    is_module_less: true,
                    state: vec![],
                    state_types: HashMap::new(),
                    state_has_default: HashMap::new(),
                    state_kinds: HashMap::new(),
                    initialize_assigns: std::collections::BTreeSet::new(),
                    has_dynamic_field_writer: false,
                    methods: vec![],
                    class_methods,
                    type_params: vec![],
                    superclass_type_args: vec![],
                },
            );
            self.protocol_classes.insert(name.clone());
            inserted = true;
        }
        if inserted {
            self.rebuild_all_indexes();
        }
    }
    /// Create a hierarchy with no classes at all — not even the builtins.
    ///
    /// A cheap placeholder for slots that are overwritten before being read
    /// (BT-5910); use [`Self::with_builtins`] for a usable hierarchy.
    #[must_use]
    pub fn empty() -> Self {
        Self {
            classes: class_map::ClassMap::from(HashMap::new()),
            method_indexes: Arc::default(),
            class_method_indexes: Arc::default(),
            protocol_classes: HashSet::new(),
            knowledge_scope: crate::semantic_analysis::receiver_knowledge::KnowledgeScope::default(
            ),
            declared_names: Arc::default(),
            shadowed_class_names: crate::semantic_analysis::ShadowedClassNames::default(),
        }
    }

    /// Create a hierarchy with only built-in classes.
    ///
    /// The built-in class map is computed once and cached in a `OnceLock`.
    /// Each call clones the cached map so callers can add user-defined
    /// classes without mutating the shared original.
    #[must_use]
    pub fn with_builtins() -> Self {
        static BUILTIN_HIERARCHY: OnceLock<ClassHierarchy> = OnceLock::new();
        #[cfg(any(test, feature = "test"))]
        BUILTIN_CLONE_COUNT.with(|c| c.set(c.get() + 1));
        BUILTIN_HIERARCHY
            .get_or_init(|| {
                let classes = class_map::ClassMap::from(builtins::builtin_classes());
                let (method_indexes, class_method_indexes) = Self::build_all_indexes(&classes);
                Self {
                    classes,
                    method_indexes: Arc::new(method_indexes),
                    class_method_indexes: Arc::new(class_method_indexes),
                    protocol_classes: HashSet::new(),
                    knowledge_scope:
                        crate::semantic_analysis::receiver_knowledge::KnowledgeScope::default(),
                    declared_names: Arc::default(),
                    shadowed_class_names: crate::semantic_analysis::ShadowedClassNames::default(),
                }
            })
            .clone()
    }

    /// Returns every stdlib type alias declaration (`type Name = ...`),
    /// bootstrapped from `generated_builtins.rs`'s persisted alias-source
    /// table the same way [`Self::with_builtins`] bootstraps stdlib classes
    /// from that file's `generated_builtin_classes()`.
    ///
    /// Every entry is stamped with the stdlib package identity (see
    /// [`STDLIB_PACKAGE`](crate::semantic_analysis::stdlib_protocols::STDLIB_PACKAGE)),
    /// so [`AliasRegistry::add_pre_loaded`](crate::semantic_analysis::alias_registry::AliasRegistry::add_pre_loaded)'s
    /// seeding-boundary check treats these exactly like live stdlib aliases:
    /// an `internal` stdlib alias seeded into a downstream compile is
    /// excluded, the same as a dependency's `internal` alias.
    ///
    /// BT-4039: [`analyse_full`](crate::semantic_analysis::analyse_full)
    /// seeds this snapshot as the last alias-resolution tier of every
    /// non-stdlib compile, so application code can reference a stdlib alias
    /// (e.g. `field: t :: Timeout = 5`) without declaring or importing it —
    /// mirroring how [`Self::with_builtins`] makes stdlib *classes* visible
    /// everywhere. A same-named local declaration (current module,
    /// pre-loaded package/dependency alias, or known class/protocol) always
    /// wins over the snapshot, so seeding only ever resolves names that
    /// would otherwise stay opaque — it never changes the meaning of a name
    /// that already resolved. Compiling the stdlib itself never seeds the
    /// snapshot (live sources win; a snapshot could lag the working tree).
    ///
    /// The underlying re-parse (one `AliasRegistry::from_source_text` call
    /// per stdlib alias) is computed once and cached in a `OnceLock`, exactly
    /// like [`Self::with_builtins`]'s cached class map — each call clones the
    /// cached `Vec` rather than re-lexing every stored declaration string
    /// from scratch.
    #[must_use]
    pub fn generated_stdlib_aliases() -> Vec<crate::semantic_analysis::alias_registry::AliasInfo> {
        Self::generated_stdlib_aliases_shared()
            .iter()
            .map(|alias| (**alias).clone())
            .collect()
    }

    /// [`Self::generated_stdlib_aliases`] as the shared entries themselves,
    /// built once per process: analysis seeds every file's alias registry from
    /// these without copying them.
    #[must_use]
    pub fn generated_stdlib_aliases_shared()
    -> &'static [Arc<crate::semantic_analysis::alias_registry::AliasInfo>] {
        static STDLIB_ALIASES: OnceLock<
            Vec<Arc<crate::semantic_analysis::alias_registry::AliasInfo>>,
        > = OnceLock::new();
        STDLIB_ALIASES.get_or_init(|| {
            let mut aliases = builtins::stdlib_aliases();
            for info in &mut aliases {
                info.package = Some(EcoString::from(
                    crate::semantic_analysis::stdlib_protocols::STDLIB_PACKAGE,
                ));
            }
            aliases.into_iter().map(Arc::new).collect()
        })
    }

    /// How complete the knowledge injected into this hierarchy is.
    #[must_use]
    pub fn knowledge_scope(&self) -> crate::semantic_analysis::receiver_knowledge::KnowledgeScope {
        self.knowledge_scope
    }

    /// Declare how complete the knowledge injected into this hierarchy is
    /// (ADR 0100 Rule 2 sequencing guard).
    ///
    /// Only orchestrators that have genuinely walked the whole project (CLI
    /// build Pass 1, lint's package walk, the LSP after workspace preload)
    /// may claim [`KnowledgeScope::ProjectComplete`].
    pub fn set_knowledge_scope(
        &mut self,
        scope: crate::semantic_analysis::receiver_knowledge::KnowledgeScope,
    ) {
        self.knowledge_scope = scope;
    }

    /// Installs the names from
    /// [`PackageContext::with_declared_names`](crate::semantic_analysis::PackageContext::with_declared_names).
    pub(crate) fn set_declared_names(&mut self, names: Arc<HashSet<EcoString>>) {
        self.declared_names = names;
    }

    /// Whether `name` is a class of this hierarchy, or a class or protocol
    /// known to be declared elsewhere in the project. The question the
    /// unknown-name checks ask; every other check needs the definition and asks
    /// [`Self::has_class`].
    #[must_use]
    pub(crate) fn is_declared(&self, name: &str) -> bool {
        self.has_class(name) || self.declared_names.contains(name)
    }

    /// Installs the class names declared by more than one package in this
    /// compilation's scope (BT-4283; see
    /// [`crate::semantic_analysis::shadowed_class_names_in_scope`]).
    pub fn set_shadowed_class_names(
        &mut self,
        names: crate::semantic_analysis::ShadowedClassNames,
    ) {
        self.shadowed_class_names = names;
    }

    /// Whether `class_name` is declared by more than one package in this
    /// compilation's scope, so the runtime class a reference to it reaches is
    /// a last-wins collision this hierarchy's single entry need not describe
    /// (BT-4151). Answers through
    /// [`crate::semantic_analysis::ShadowedClassNames::is_shadowed`], the
    /// predicate codegen's `is_shadowed_class` gate also reads.
    #[must_use]
    pub fn is_shadowed_class(&self, class_name: &str) -> bool {
        // Cross-package state: whether another package declares `class_name`.
        crate::semantic_analysis::consulted::record_name(class_name);
        self.shadowed_class_names.is_shadowed(class_name)
    }

    /// Mark the classes defined in `module` as having a possibly-incomplete
    /// method surface (parse-error guard).
    ///
    /// Called by orchestrators when the file that produced `module` had parse
    /// **errors** — error recovery may have dropped method definitions, so
    /// the recorded surface cannot be trusted as complete. See
    /// [`Self::has_incomplete_surface_in_chain`].
    pub fn mark_module_classes_surface_incomplete(&mut self, module: &Module) {
        for class in &module.classes {
            if let Some(info) = self.classes.get_mut(class.name.name.as_str()) {
                info.surface_incomplete = true;
            }
        }
    }
    /// Whether a send of the class-side `selector` to `class_name` runs in the
    /// caller's process instead of the class's `gen_server`, however it is
    /// reached (ADR 0142 §1). THE one rule, the static form of the runtime's
    /// (`beamtalk_class_dispatch`'s in-caller owner memo); nothing keeps a
    /// second copy. Since ADR 0153 removed class variables the chain plays no
    /// part: the selector must not be process-bound
    /// ([`ClassInfo::is_process_bound_class_selector`]). A class method named
    /// `fieldAt:`, `hasField:` etc. is no exception: since BT-5155 the class
    /// process no longer intercepts those selectors.
    /// A class's own explicit constructor of the in-caller shape
    /// ([`ClassInfo::in_caller_constructors`]) runs in the caller too, when its
    /// chain allows it.
    ///
    /// `sealed` and `class sealed` play no part. The method may be inherited:
    /// a dynamic send runs an inherited stateless method in the caller too
    /// (BT-4300). The lints that ask where a class method runs
    /// (`actor-state-abroad`, `class-method-process-resource`) and the
    /// local-threading escape analysis read this (for a class *reference*
    /// receiver, through [`Self::class_reference_send_runs_in_caller`], which
    /// adds shadowing); codegen reads [`Self::is_direct_call_eligible`] and
    /// [`Self::inherited_direct_call_definer`], which add who defines the
    /// method. Like every compile-time verdict it
    /// describes the classes as compiled: an ADR 0084 runtime fun installed
    /// later replaces the compiled method at run time, which the guard of
    /// every static direct call re-checks (it turns the static call off). The
    /// fun still runs in the caller unless the selector is process-bound
    /// (ADR 0153 §5).
    #[must_use]
    pub fn runs_class_method_in_caller(&self, class_name: &str, selector: &str) -> bool {
        if self.get_class(class_name).is_some_and(|c| {
            c.in_caller_constructors
                .iter()
                .any(|own| own.as_str() == selector)
        }) && self.constructor_chain_allows_in_caller(class_name)
        {
            // BT-4501: such a constructor is published out of
            // `process_bound_class_selectors` (codegen), so it runs in the
            // caller like any in-caller class method. The published shapes are
            // chain-independent (BT-4640); the chain half is answered here
            // against this hierarchy.
            return true;
        }
        !ClassInfo::is_process_bound_class_selector(selector)
    }

    /// Whether a send of the class-side `selector` to the class *reference*
    /// `class_name` (`Parser parse: ...`, `json@Parser parse: ...`) is known to
    /// run in the caller: [`Self::runs_class_method_in_caller`], unless the
    /// name is shadowed ([`Self::is_shadowed_class`], BT-4283). A shadowed
    /// name is one last-wins runtime class, so this hierarchy's entry need not
    /// be the class the send reaches, and codegen sends it dynamically: a
    /// block passed to it may run in that class's constructor owner. Local threading's
    /// passed-block escape and the `actor-state-abroad` lint ask this for a class
    /// reference receiver; a `self class` receiver is the running class
    /// itself and asks [`Self::runs_class_method_in_caller`] directly.
    #[must_use]
    pub fn class_reference_send_runs_in_caller(&self, class_name: &str, selector: &str) -> bool {
        !self.is_shadowed_class(class_name)
            && self.runs_class_method_in_caller(class_name, selector)
    }

    /// Whether a static send of the class-side `selector` to the literal class
    /// `class_name` compiles to the guarded direct call (ADR 0142 §2): the
    /// method runs in the caller ([`Self::runs_class_method_in_caller`]) and
    /// `class_name` itself defines it. For a method it inherits, see
    /// [`Self::inherited_direct_call_definer`].
    /// Module codegen's direct-call table (`compute_direct_call_eligible`) and
    /// REPL codegen (which reuses it) read this.
    ///
    /// A compile-time verdict only: every call site it enables is guarded at
    /// run time by `beamtalk_class_shadow_flags:direct_call_ok/2`, which
    /// re-checks shadows against the live classes.
    #[must_use]
    pub fn is_direct_call_eligible(&self, class_name: &str, selector: &str) -> bool {
        self.get_class(class_name)
            .is_some_and(|class| class.class_methods.iter().any(|m| m.selector == selector))
            && self.runs_class_method_in_caller(class_name, selector)
    }

    /// The ancestor whose class method a static send of `selector` to the
    /// literal class `class_name` may call directly (BT-6690): the nearest one
    /// that defines it, when `class_name` does not and the method runs in the
    /// caller for both.
    ///
    /// `None` when the chain reaches an unknown superclass first (it could
    /// define the selector), and for a method of
    /// [`RUNTIME_ANSWERED_CLASSES`].
    ///
    /// As for [`Self::is_direct_call_eligible`], a compile-time verdict that the
    /// run-time guard re-checks: a class between the two that gains the
    /// selector later is asked for it.
    #[must_use]
    pub fn inherited_direct_call_definer(&self, class_name: &str, selector: &str) -> Option<&str> {
        let definer = self
            .ancestors(class_name)
            .find(|class| class.class_methods.iter().any(|m| m.selector == selector))?
            .name
            .as_str();
        (definer != class_name
            && !RUNTIME_ANSWERED_CLASSES.contains(&definer)
            && self.runs_class_method_in_caller(class_name, selector)
            && self.is_direct_call_eligible(definer, selector))
        .then_some(definer)
    }

    /// The protocol that `class`'s instance method `selector` was flattened in
    /// from (ADR 0127), when it is a provision rather than a method the class
    /// declares.
    #[must_use]
    pub fn provision_of(&self, class: &str, selector: &str) -> Option<EcoString> {
        let class = self.get_class(class)?;
        let method = class.methods.iter().find(|m| m.selector == selector)?;
        method.origin.clone()
    }

    /// Look up a class by name.
    #[must_use]
    pub fn get_class(&self, name: &str) -> Option<&ClassInfo> {
        self.classes.get(name)
    }

    /// Whether what this hierarchy holds under `name` describes the class a
    /// reference means: any reference without a package, and `package@name`
    /// only for a class known to be `package`'s. A check that judges a class by
    /// its reference asks this first; the package is checked when the code runs.
    #[must_use]
    pub fn describes_reference(&self, name: &str, package: Option<&str>) -> bool {
        package.is_none_or(|package| {
            self.is_class_of_package(name, package) && !self.is_shadowed_class(name)
        })
    }

    /// Whether the class held under `name` is known to be `package`'s. `false`
    /// for a class with no package information, such as one made at the prompt.
    #[must_use]
    pub fn is_class_of_package(&self, name: &str, package: &str) -> bool {
        self.get_class(name)
            .and_then(|class| class.package.as_deref())
            == Some(package)
    }

    /// Whether the package-qualified reference `package@name` names a class
    /// other than the one this hierarchy holds under the bare `name` — the
    /// hierarchy is keyed by bare name, so when two packages both define
    /// `name` only one is described here. `false` for an unqualified
    /// reference, an unknown class, or a class without package information.
    #[must_use]
    pub fn qualified_ref_names_other_class(&self, name: &str, package: Option<&str>) -> bool {
        let Some(package) = package else {
            return false;
        };
        self.classes
            .get(name)
            .and_then(|c| c.package.as_deref())
            .is_some_and(|held| held != package)
    }
    /// Check if a class exists in the hierarchy.
    #[must_use]
    pub fn has_class(&self, name: &str) -> bool {
        self.classes.contains_key(name)
    }
    /// [`has_class`](Self::has_class) without recording a dependency.
    ///
    /// For the alias-seeding collision check, which the build keys on a digest
    /// of the package's alias problems instead of on every alias name (BT-4791).
    #[must_use]
    pub(crate) fn has_class_unrecorded(&self, name: &str) -> bool {
        self.classes.contains_key_unrecorded(name)
    }
    /// Check if `name` is a synthetic protocol class entry.
    ///
    /// Returns `true` when `register_protocol_classes` inserted the entry for a
    /// protocol definition. Returns `false` for real classes (even if those
    /// classes extend `Protocol` directly) and for names that aren't in the
    /// hierarchy at all.
    ///
    /// Used by goto-definition to distinguish "name refers to a protocol" from
    /// "name refers to a class we haven't loaded a source file for" when a
    /// protocol and a real class share a name across files.
    #[must_use]
    pub fn is_protocol_class(&self, name: &str) -> bool {
        crate::semantic_analysis::consulted::record_name(name);
        self.protocol_classes.contains(name)
    }
    /// Returns an iterator over all class names in the hierarchy.
    pub fn class_names(&self) -> impl Iterator<Item = &EcoString> {
        self.classes.keys()
    }
    /// Add minimal class entries from a cross-file superclass index.
    ///
    /// For each class in the index that isn't already in the hierarchy, adds a
    /// stub `ClassInfo` with just the name and superclass. This allows
    /// `superclass_chain` to resolve the full inheritance chain for classes
    /// whose parents are defined in other files.
    ///
    /// After all entries are inserted, walks the ancestor chain for
    /// each new class to resolve `is_value` correctly for indirect subclasses.
    ///
    /// Returns whether any stub was actually inserted — `false` means
    /// every class in `index` was already present, so a caller holding a
    /// hierarchy-derived cache (e.g. codegen's handed-off `method_return_types`)
    /// can trust it's still valid without recomputing.
    pub fn add_external_superclasses(
        &mut self,
        index: &std::collections::HashMap<String, String>,
    ) -> bool {
        // Track which classes are newly inserted so the is_value
        // fixup loop only walks them and their descendants, not everything.
        let mut newly_inserted: HashSet<EcoString> = HashSet::new();
        for (class_name, superclass_name) in index {
            // Construction: backfilling stubs reads every name of the injected
            // index to write the map. A file observes a stub only through a
            // by-name read (recorded), and the build keys a name on its index
            // entry too, so the backfill itself is not a dependency (BT-4690).
            if !self.classes.contains_key_unrecorded(class_name.as_str()) {
                let eco_name = EcoString::from(class_name.as_str());
                newly_inserted.insert(eco_name.clone());
                self.classes.insert(
                    eco_name,
                    ClassInfo {
                        name: EcoString::from(class_name.as_str()),
                        // Index fallback for unknown classes: fail closed.
                        auto_ctors: None,
                        superclass: Some(EcoString::from(superclass_name.as_str())),
                        is_sealed: false,
                        // Unknown for a stub. A class whose declaration is in
                        // scope never becomes one: drivers hand its full
                        // `ClassInfo` (with `is_abstract`) in first — Pass 1
                        // infos in a build, BEAM metadata in the REPL — and
                        // this backfill fills only vacant names (BT-4391).
                        is_abstract: false,
                        is_typed: false,
                        is_internal: false,
                        package: None,
                        // Temporarily set from direct superclass; fixed below.
                        is_value: superclass_name == "Value",
                        is_native: false,
                        handle_scope: None,
                        // A stub carries only name + superclass — its
                        // method surface is genuinely unknown, so receivers
                        // whose chain includes it must never be classified
                        // ClosedComplete.
                        surface_incomplete: true,
                        // Stub: its `new:` (if any) is unknown; the constructor owner is the safe default.
                        in_caller_constructors: Vec::new(),
                        resource_methods: Vec::new(),
                        slot_getters: Vec::new(),
                        // Stub: no compiled module is known.
                        is_module_less: true,
                        state: Vec::new(),
                        state_types: HashMap::new(),
                        state_has_default: HashMap::new(),
                        state_kinds: HashMap::new(),
                        initialize_assigns: std::collections::BTreeSet::new(),
                        has_dynamic_field_writer: false,
                        methods: Vec::new(),
                        class_methods: Vec::new(),
                        type_params: Vec::new(),
                        superclass_type_args: Vec::new(),
                    },
                );
            }
        }
        if newly_inserted.is_empty() {
            return false;
        }
        // Fix is_value for indirect Value subclasses now that all
        // entries are in the hierarchy and superclass_chain can walk them.
        // Only check newly-inserted classes and existing classes
        // whose direct superclass is newly inserted (transitively). Use a
        // worklist to find all affected descendants without walking every
        // class in the hierarchy.
        let mut to_check: Vec<EcoString> = newly_inserted.iter().cloned().collect();
        // Find existing classes whose direct superclass is newly inserted,
        // and transitively their descendants too.
        let mut visited: HashSet<EcoString> = newly_inserted.clone();
        let mut i = 0;
        while i < to_check.len() {
            let parent = to_check[i].clone();
            i += 1;
            // Find all classes whose direct superclass is `parent`.
            for (name, info) in self.classes.iter_unrecorded() {
                if !visited.contains(name)
                    && let Some(ref sup) = info.superclass
                    && sup == &parent
                {
                    visited.insert(name.clone());
                    to_check.push(name.clone());
                }
            }
        }
        for class_name in &to_check {
            let is_value = self.is_value_subclass(class_name.as_str());
            if let Some(info) = self.classes.get_mut(class_name.as_str())
                && is_value
                && !info.is_value
            {
                info.is_value = true;
            }
        }
        true
    }
    /// Populate the hierarchy with user-class entries pre-deserialized from
    /// `__beamtalk_meta/0` maps (ADR 0050 Phase 4).
    ///
    /// Skips builtins (stdlib has richer data) and classes already present
    /// in the hierarchy (AST-derived entries from `build()` are authoritative
    /// over cached BEAM metadata, which may be stale during redefinition).
    ///
    /// Returns whether any entry was actually inserted — see
    /// [`Self::add_external_superclasses`]'s doc for why callers care.
    pub fn add_from_beam_meta(&mut self, classes: Vec<ClassInfo>) -> bool {
        let mut inserted: Vec<EcoString> = Vec::new();
        for info in classes {
            if !Self::is_builtin_class(&info.name) {
                let name = info.name.clone();
                if self.classes.insert_if_vacant(name.clone(), info) {
                    inserted.push(name);
                }
            }
        }
        // Only the inserted classes need indexing; builtin indexes stay (BT-5910).
        self.reindex_classes(inserted.iter());
        !inserted.is_empty()
    }
    /// [`Self::add_from_beam_meta`] for classes that are already shared: each
    /// entry is added as another pointer to the same `ClassInfo`, never a copy
    /// (the package's classes are folded into every file's hierarchy this way,
    /// see [`PackageContext`](crate::semantic_analysis::PackageContext)). Same
    /// rules: builtins and names already present are skipped.
    pub fn add_shared_classes<'a>(
        &mut self,
        classes: impl IntoIterator<Item = &'a Arc<ClassInfo>>,
    ) -> bool {
        let mut inserted: Vec<EcoString> = Vec::new();
        for info in classes {
            if !Self::is_builtin_class(&info.name)
                && self
                    .classes
                    .insert_shared_if_vacant(info.name.clone(), Arc::clone(info))
            {
                inserted.push(info.name.clone());
            }
        }
        self.reindex_classes(inserted.iter());
        !inserted.is_empty()
    }
    /// Whether this hierarchy's entry for `name` is the very `ClassInfo`
    /// allocation `shared` points to — i.e. it was folded in by
    /// [`Self::add_shared_classes`] and not copied since. Not a read of the
    /// hierarchy for analysis: it records nothing.
    #[must_use]
    pub fn shares_class_with(&self, name: &str, shared: &Arc<ClassInfo>) -> bool {
        self.classes
            .get_arc_unrecorded(name)
            .is_some_and(|own| Arc::ptr_eq(own, shared))
    }
    /// Set the `package` field on all non-builtin classes that don't already
    /// have a package assigned (ADR 0071).
    ///
    /// Called after `build_with_options` to stamp the current compilation unit's
    /// package name onto AST-derived classes. Classes loaded from BEAM metadata
    /// already carry their own package from the `__beamtalk_meta/0` map.
    pub fn stamp_package(&mut self, package: &str) {
        let pkg: EcoString = EcoString::from(package);
        for (_, info) in self
            .classes
            .iter_mut_where(|name, info| info.package.is_none() && !Self::is_builtin_class(name))
        {
            info.package = Some(pkg.clone());
        }
    }
    /// Rewrites every non-builtin class in place (BT-4778: expanding a
    /// dependency's internal aliases in the signatures the LSP indexes).
    pub fn map_class_infos(&mut self, mut f: impl FnMut(&mut ClassInfo)) {
        for (_, info) in self
            .classes
            .iter_mut_where(|name, _| !Self::is_builtin_class(name))
        {
            f(info);
        }
    }
    /// Extract `ClassInfo` entries from a parsed module without diagnostics.
    ///
    /// Same ClassInfo-building logic as `add_module_classes` Pass 1,
    /// but without duplicate-method checks or inserting into a hierarchy.
    /// Used by the build's Pass 1 to collect class metadata from all source files
    /// for cross-file hierarchy resolution in Pass 2.
    #[must_use]
    pub fn extract_class_infos(module: &Module) -> Vec<ClassInfo> {
        module
            .classes
            .iter()
            .map(ClassInfo::from_class_definition)
            .collect()
    }
    /// Set the `package` field on every entry in `class_infos` that doesn't
    /// already have one (ADR 0071).
    ///
    /// [`Self::extract_class_infos`] builds `ClassInfo` purely from a single
    /// file's AST, with `package: None` — it has no project-wide context. A
    /// project's Pass 1 (`beamtalk build`'s cross-file class index, `beamtalk
    /// lint`'s package walk) collects these across every source file *before*
    /// injecting them into any file's `ClassHierarchy`, so [`Self::stamp_package`]
    /// (which stamps a live hierarchy's own AST-derived classes) never reaches
    /// them. Without this, `check_class_visibility`/`check_alias_leaked_visibility`
    /// (E0401/E0402) silently treat a same-package class defined in a *sibling*
    /// file as package-less — same as a builtin or REPL class — and never flag
    /// it as a leak.
    pub fn stamp_package_on_infos(class_infos: &mut [ClassInfo], package: &str) {
        let pkg: EcoString = EcoString::from(package);
        for info in class_infos {
            if info.package.is_none() && !Self::is_builtin_class(&info.name) {
                info.package = Some(pkg.clone());
            }
        }
    }
    /// Filter `all_class_infos` to exclude classes defined in `module`,
    /// returning only cross-file class metadata suitable for injection into
    /// semantic analysis.
    ///
    /// Used by both `lint` and `build` to avoid duplicating classes that the
    /// current module's `ClassHierarchy::build()` will add from the AST.
    #[must_use]
    pub fn cross_file_class_infos(
        all_class_infos: &[ClassInfo],
        module: &Module,
    ) -> Vec<ClassInfo> {
        let current: std::collections::HashSet<&str> = module
            .classes
            .iter()
            .map(|c| c.name.name.as_str())
            .collect();
        all_class_infos
            .iter()
            .filter(|ci| !current.contains(ci.name.as_str()))
            .cloned()
            .collect()
    }
    /// Iterate every class as the shared entry it is stored as, so a caller can
    /// hand a class on (a [`PackageContext`](crate::semantic_analysis::PackageContext))
    /// without copying it. Records a whole-hierarchy scan (BT-4586).
    pub fn iter_shared_classes(&self) -> impl Iterator<Item = (&EcoString, &Arc<ClassInfo>)> {
        self.classes.iter_shared()
    }
    /// Iterate every class. Records a whole-hierarchy scan (BT-4586).
    pub fn iter_classes(&self) -> impl Iterator<Item = (&EcoString, &ClassInfo)> {
        self.classes.iter()
    }
    /// Mutable by-name access, for `ProjectIndex` conflict resolution and
    /// post-registration fix-ups. A write: not recorded.
    ///
    /// **Important:** after changing method lists, call
    /// [`rebuild_all_indexes()`](Self::rebuild_all_indexes) to keep selector
    /// indexes consistent with the class data.
    pub fn get_class_mut(&mut self, name: &str) -> Option<&mut ClassInfo> {
        self.classes.get_mut(name)
    }
    /// Insert (or replace) a class entry under `name`. A write: not recorded.
    ///
    /// **Important:** call [`rebuild_all_indexes()`](Self::rebuild_all_indexes) afterwards.
    pub fn insert_class(&mut self, name: EcoString, info: ClassInfo) {
        self.classes.insert(name, info);
    }
    /// Merge another hierarchy's user-defined classes into this one.
    ///
    /// Built-in classes from `other` are skipped (they already exist in `self`).
    /// User-defined classes from `other` overwrite any existing entry with the
    /// same name, allowing incremental file updates.
    ///
    /// Synthetic protocol class entries never overwrite real class
    /// definitions. A real incoming class *does* overwrite a synthetic protocol.
    pub fn merge(&mut self, other: &ClassHierarchy) {
        let mut changed = false;
        for (name, info) in other.classes.iter_unrecorded() {
            if builtins::is_builtin_class(name) {
                continue;
            }
            let incoming_is_protocol = other.protocol_classes.contains(name);
            let existing_is_real =
                self.classes.contains_key_unrecorded(name) && !self.protocol_classes.contains(name);
            // Don't let a synthetic protocol entry overwrite a real class
            if incoming_is_protocol && existing_is_real {
                continue;
            }
            // If a real class replaces a synthetic protocol, unmark it
            if !incoming_is_protocol && self.protocol_classes.contains(name) {
                self.protocol_classes.remove(name);
            }
            // Track synthetic protocol entries
            if incoming_is_protocol {
                self.protocol_classes.insert(name.clone());
            }
            self.classes.insert(name.clone(), info.clone());
            changed = true;
        }
        if changed {
            self.rebuild_all_indexes();
        }
    }
    /// Remove all classes that were defined in the given set of class names.
    ///
    /// Built-in classes are never removed.
    pub fn remove_classes(&mut self, names: &[EcoString]) {
        for name in names {
            if !builtins::is_builtin_class(name) {
                self.classes.remove(name);
                Arc::make_mut(&mut self.method_indexes).remove(name);
                Arc::make_mut(&mut self.class_method_indexes).remove(name);
                self.protocol_classes.remove(name);
            }
        }
    }
    /// Check for duplicate methods within a list of methods.
    ///
    /// The duplicate rule itself is [`crate::ast::duplicate_methods`] (shared
    /// with the codegen backstop).
    fn check_duplicate_methods(
        methods: &[crate::ast::MethodDefinition],
        class_name: &EcoString,
        is_class_method: bool,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        let label = if is_class_method {
            "class method"
        } else {
            "method"
        };
        for dup in crate::ast::duplicate_methods(methods) {
            let selector = dup.method.selector.name();
            diagnostics.push(
                Diagnostic::error(
                    format!("Duplicate {label} `{selector}` in class `{class_name}`"),
                    dup.method.span,
                )
                .with_hint(format!(
                    "A {label} with this selector is already defined at offset {}",
                    dup.first_span.start()
                ))
                .with_category(DiagnosticCategory::Type),
            );
        }
    }
    /// The name of `class`'s superclass in this hierarchy, which is what
    /// inheritance follows. A check of what `class` inherits asks for this,
    /// not for the name in the source.
    pub(in crate::semantic_analysis) fn superclass_link(
        &self,
        class: &ClassDefinition,
    ) -> Option<EcoString> {
        match self.get_class(&class.name.name) {
            Some(info) => info.superclass.clone(),
            // A check run on its own, without the module's classes.
            None => class.superclass.as_ref().map(|s| s.name.clone()),
        }
    }

    /// Unlinks each class of `module` whose superclass is written `pkg@Name`
    /// from a `Name` of another package: it is linked to `pkg@Name`, which
    /// names no class here, so nothing is inherited from `Name` (BT-7188).
    /// The file's sealed-rule errors in `diagnostics` are reported again to match.
    ///
    /// A `Name` with no package keeps the link: the runtime counts it as the
    /// root package's, or as that of the class it replaced, so it may well be
    /// `pkg`'s, and its kind decides how the subclass is compiled.
    ///
    /// Call once every class of the other files is in.
    pub(in crate::semantic_analysis) fn unlink_superclasses_of_other_packages(
        &mut self,
        module: &Module,
        stdlib_mode: bool,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        if module
            .classes
            .iter()
            .all(|c| c.superclass_package.is_none())
        {
            return;
        }
        // Every class of the file: one below an unlinked class loses errors too.
        let before: Vec<_> = module
            .classes
            .iter()
            .map(|class| (class, self.sealed_rule_errors(class, stdlib_mode)))
            .collect();
        for class in &module.classes {
            let (Some(package), Some(superclass)) = (&class.superclass_package, &class.superclass)
            else {
                continue;
            };
            let name = superclass.name.as_str();
            if !self.qualified_ref_names_other_class(name, Some(&package.name)) {
                continue;
            }
            if let Some(info) = self.classes.get_mut(&class.name.name) {
                info.superclass = Some(format!("{}@{name}", package.name).into());
            }
        }
        // Asked again even where nothing was unlinked: the first check ran
        // before the file's classes had their package. Which classes are asked
        // is decided by the links as they are now. A class still below a
        // shadowed name keeps its first errors, as in `recheck_sealed_rules`.
        for (class, first) in before {
            if self.has_shadowed_ancestor(class) {
                continue;
            }
            let after = self.sealed_rule_errors(class, stdlib_mode);
            diagnostics.retain(|reported| {
                !first
                    .iter()
                    .chain(&after)
                    .any(|error| error.span == reported.span && error.message == reported.message)
            });
            diagnostics.extend(after);
        }
    }

    /// Check whether a class is allowed to subclass its declared superclass.
    ///
    /// Returns a diagnostic if the superclass is sealed and the subclass is not
    /// exempt. Exemptions are only granted to built-in classes when compiling
    /// in stdlib mode.
    ///
    /// Note: This gates on `stdlib_mode` (compilation context) rather than
    /// class names. Runtime-protected classes are an additional layer
    /// that applies at runtime; this compile-time check is stricter.
    fn check_sealed_superclass(
        &self,
        class: &ClassDefinition,
        stdlib_mode: bool,
    ) -> Option<Diagnostic> {
        let superclass = class.superclass.as_ref()?;
        let link = self.superclass_link(class)?;
        let super_info = self.classes.get(&link)?;
        if super_info.can_be_subclassed() {
            return None;
        }
        // Only exempt built-in classes when compiling stdlib.
        // A user-defined class with the same name (e.g. `Character`)
        // must still respect sealed enforcement.
        if stdlib_mode && Self::is_builtin_class(class.name.name.as_str()) {
            return None;
        }
        Some(
            Diagnostic::error(
                format!("Cannot subclass sealed class `{}`", superclass.name),
                superclass.span,
            )
            .with_hint(format!(
                "Class `{}` is sealed and cannot be extended — use composition instead",
                superclass.name
            ))
            .with_category(DiagnosticCategory::Inheritance),
        )
    }
    /// Add classes from a parsed module. Returns diagnostics for errors.
    ///
    /// Uses a two-pass approach to avoid definition-order sensitivity:
    /// Pass 1 registers all classes so ancestor lookups are complete;
    /// Pass 2 runs sealed-override and superclass checks.
    fn add_module_classes(&mut self, module: &Module, stdlib_mode: bool) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        // Pass 1: Build and register ClassInfo for every class in the module.
        // Duplicate-selector checks only need the class's own methods, so they
        // run here too. Sealed checks are deferred to Pass 2.
        for class in &module.classes {
            // Check for duplicate method selectors (no ancestor lookup needed)
            Self::check_duplicate_methods(
                &class.methods,
                &class.name.name,
                false,
                &mut diagnostics,
            );
            Self::check_duplicate_methods(
                &class.class_methods,
                &class.name.name,
                true,
                &mut diagnostics,
            );
            let class_info = ClassInfo::from_class_definition(class);
            self.classes.insert(class.name.name.clone(), class_info);
        }
        // Pass 1.5: Propagate ClassKind through the hierarchy.
        // Classes whose direct superclass is not "Actor"/"Value" but whose
        // ancestors include Actor or Value need their is_value flag corrected
        // and auto-slot methods synthesized.
        self.propagate_class_kind(module);
        // Pass 2: All classes in this module are now registered. Run sealed
        // superclass and method-override checks so ancestor lookups are
        // deterministic regardless of class definition order within the module.
        for class in &module.classes {
            diagnostics.extend(self.sealed_rule_errors(class, stdlib_mode));
        }
        diagnostics
    }
    /// The classes of `module` with an ancestor in a file this hierarchy does
    /// not know yet, each with the sealed-rule errors reported so far.
    ///
    /// [`Self::build_with_options`] sees one module, so there the superclass
    /// chain of such a class ends at the first ancestor defined elsewhere and
    /// only `Object`'s sealed methods count. Take this list before the other
    /// files' classes go into the hierarchy, and give it to
    /// [`Self::recheck_sealed_rules`] after.
    pub(in crate::semantic_analysis) fn incomplete_sealed_checks<'m>(
        &self,
        module: &'m Module,
        stdlib_mode: bool,
    ) -> Vec<(&'m ClassDefinition, Vec<Diagnostic>)> {
        module
            .classes
            .iter()
            .filter(|class| self.has_cross_file_parent(&class.name.name))
            .map(|class| (class, self.sealed_rule_errors(class, stdlib_mode)))
            .collect()
    }
    /// Names the protocol and the class in each sealed-rule error about a
    /// provision in `diagnostics`. The build reports them before the methods
    /// are known to be provisions.
    pub(in crate::semantic_analysis) fn name_sealed_provisions(
        &self,
        module: &Module,
        stdlib_mode: bool,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        let named: Vec<Diagnostic> = module
            .classes
            .iter()
            .flat_map(|class| self.sealed_rule_errors(class, stdlib_mode))
            .filter(|error| error.provision.is_some())
            .collect();
        diagnostics.retain(|reported| {
            !named
                .iter()
                .any(|error| error.span == reported.span && error.message == reported.message)
        });
        diagnostics.extend(named);
    }

    /// The sealed-class and sealed-method checks again, now that the other
    /// files' classes are known (BT-6769). In `diagnostics`, the errors of this
    /// check replace those of the first one, which may say less, or repeat for a
    /// method what is now one error about the superclass.
    ///
    /// An ancestor that is still unknown is no error: the walk ends there. A
    /// class with an ancestor whose name more than one package declares keeps
    /// its first errors (the runtime decides which one is loaded).
    pub(in crate::semantic_analysis) fn recheck_sealed_rules(
        &self,
        incomplete: Vec<(&ClassDefinition, Vec<Diagnostic>)>,
        stdlib_mode: bool,
        diagnostics: &mut Vec<Diagnostic>,
    ) {
        for (class, first) in incomplete {
            if !self.has_shadowed_ancestor(class) {
                // By place and message: the hint of `first` may name a package
                // that was not known when the error was reported.
                diagnostics.retain(|reported| {
                    !first.iter().any(|old| {
                        old.span == reported.span
                            && old.message == reported.message
                            && old.provision == reported.provision
                    })
                });
                diagnostics.extend(self.sealed_rule_errors(class, stdlib_mode));
            }
        }
    }
    fn has_shadowed_ancestor(&self, class: &ClassDefinition) -> bool {
        self.superclass_chain(&class.name.name)
            .iter()
            .any(|ancestor| self.is_shadowed_class(ancestor))
    }
    /// The errors for `class` extending a sealed class, or overriding a sealed
    /// method of an ancestor.
    fn sealed_rule_errors(&self, class: &ClassDefinition, stdlib_mode: bool) -> Vec<Diagnostic> {
        let mut diagnostics = Vec::new();
        // A sealed `Name` not known to be `pkg`'s: the runtime refuses the
        // class, for its package or else for the seal, so neither the seal nor
        // any of its methods is reported here (BT-7188).
        if let Some(package) = &class.superclass_package
            && let Some(link) = self.superclass_link(class)
            && !self.is_class_of_package(&link, &package.name)
            && self
                .get_class(&link)
                .is_some_and(|info| !info.can_be_subclassed())
        {
            return diagnostics;
        }
        // The class is still registered, so downstream passes (codegen routing,
        // completions) can reason about it despite the error.
        //
        // Every method of a sealed class counts as sealed (BT-5008), so when
        // the superclass is itself sealed, a per-method override error would
        // repeat the same mistake once per method.
        if let Some(diag) = self.check_sealed_superclass(class, stdlib_mode) {
            return vec![diag];
        }
        let Some(superclass) = self.superclass_link(class) else {
            return diagnostics;
        };
        // Built-in stdlib classes (e.g. Metaclass) may override sealed methods
        // when compiling in stdlib mode.
        if stdlib_mode && Self::is_builtin_class(class.name.name.as_str()) {
            return diagnostics;
        }
        // Abstract stdlib classes (e.g. Behaviour) provide class-side dispatch
        // methods whose selectors coincide with sealed instance-side methods on
        // Object, but are dispatched through a separate runtime namespace. They
        // must still respect sealed class-side methods.
        if !(stdlib_mode && class.is_abstract) {
            for method in &class.methods {
                let selector = method.selector.name();
                // These have their own error, `check_compiler_answered_methods`
                // and, for the operators, `check_non_overridable_operator_methods`.
                if method.selector.is_answered_by_compiler() {
                    continue;
                }
                if let Some((owner, _)) =
                    self.find_sealed_method_in_ancestors(&superclass, &selector)
                {
                    let mut error = self.sealed_override_error(&selector, &owner, false, method);
                    if let Some(protocol) = self.provision_of(&class.name.name, &selector) {
                        error.set_provision_origin(protocol, class.name.name.clone());
                    }
                    diagnostics.push(error);
                }
            }
        }
        for method in &class.class_methods {
            let selector = method.selector.name();
            if let Some((owner, _)) =
                self.find_sealed_class_method_in_ancestors(&superclass, &selector)
            {
                diagnostics.push(self.sealed_override_error(&selector, &owner, true, method));
            }
        }
        diagnostics
    }
    /// The error for `method` overriding `owner`'s sealed `selector`.
    fn sealed_override_error(
        &self,
        selector: &str,
        owner: &str,
        class_side: bool,
        method: &MethodDefinition,
    ) -> Diagnostic {
        let package = self
            .classes
            .get(owner)
            .and_then(|info| info.package.as_ref())
            .map(|package| format!(" (package `{package}`)"))
            .unwrap_or_default();
        let advice = if class_side && owner == "Value" && matches!(selector, "new" | "new:") {
            "a Value is always built from its fields; give the constructor a name of its \
             own, for example `class withDefaults => self new: #{...}`"
        } else {
            "use a different method name"
        };
        Diagnostic::error(
            format!("Cannot override sealed method `{selector}` from class `{owner}`"),
            method.span,
        )
        .with_hint(format!(
            "Method `{selector}` is sealed in `{owner}`{package} — {advice}"
        ))
        .with_category(DiagnosticCategory::Inheritance)
    }
}
impl Default for ClassHierarchy {
    fn default() -> Self {
        Self::with_builtins()
    }
}
