// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type checking and inference for semantic analysis (ADR 0025 Phase 1).
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module implements zero-syntax type inference. It walks the AST,
//! infers types from literals, assignments, and message sends, then
//! validates message sends against `ClassHierarchy` method tables.
//!
//! **Key design decisions:**
//! - Warnings only, never errors (avoid false positives)
//! - `Dynamic` type = no checking (fallback for unknowns)
//! - Classes with `doesNotUnderstand:args:` override suppress warnings
//! - Cascade receiver type unchanged
//!
//! **References:**
//! - `docs/ADR/0025-gradual-typing-and-protocols.md` — Phase 1

use crate::ast::Module;
use crate::ast::normalize::NormalisedModule;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::{Diagnostic, Span};
use ecow::EcoString;
use std::collections::HashMap;
use std::sync::Arc;

#[cfg(any(test, feature = "test"))]
thread_local! {
    /// Test-only instrumentation: counts calls to
    /// [`TypeChecker::check_module`] — the actual full type-checking pass (a
    /// costly operation to run twice per file). Used by a codegen test to
    /// verify that a driver threading an
    /// `AnalysisResult` into codegen via `generate_analysed_module` doesn't
    /// trigger a second pass. `#[cfg(any(test, feature = "test"))]` — compiled
    /// out of plain release/production builds, so it has no runtime cost or
    /// behavioural effect there (ADR 0117 Decision step 5): the
    /// `feature = "test"` half exists because the codegen test that reads
    /// this lives in the standalone `beamtalk-codegen` crate, whose own
    /// tests need it to see this (`#[cfg(test)]` alone only applies to
    /// this crate's own `--cfg test` build).
    ///
    /// Thread-local (not a shared global counter): `cargo test` runs many tests
    /// concurrently across threads, and plenty of *other* tests call
    /// `check_module` too — a global counter's absolute value is meaningless
    /// under that concurrency. A thread-local counter isolates each test's own
    /// before/after delta from unrelated tests running on other threads, since a
    /// single `#[test]` function body always runs start-to-finish on one thread
    /// with no other test scheduled onto it in between.
    pub static CHECK_MODULE_CALL_COUNT: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

mod assignability;
mod bare_generic;
pub use bare_generic::BareGenericDeclaration;
mod binary_string_compare;
mod class_order;
mod destructure_shape;
mod diagnostic_facts;
mod env_key;
mod exhaustiveness;
mod guard_ordering;
pub use guard_ordering::GUARD_ORDERABLE_ROOTS;
mod inference;
// ADR 0126 §6: known-remote flow-fact classification, shared between the
// live-`TypeEnv` message-argument check (`validation/`) and the
// span-indexed post-hoc block-argument check
// (`semantic_analysis::validators::sendability_validators`) — `pub(crate)`
// since both consumers live outside this module.
pub(crate) mod known_remote;
mod narrowing;
pub mod native_type_registry;
pub mod native_types;
mod path_read;
mod protocol;
#[cfg(test)]
pub(crate) mod recursive_alias_probe;
mod shape_assignability;
mod shape_keyed;
// `pub`, not `pub(crate)` (ADR 0117 Decision step 5) —
// `hover_tier_label` is reached by `beamtalk-language-service`'s
// `queries::hover_provider` from the standalone crate.
pub mod sendability;
#[cfg(test)]
mod tests;
mod type_algebra;
mod type_context;
mod type_resolver;
mod types;
mod validation;
pub(crate) mod well_known;

pub use inference::cascade_drops_update;
pub use native_type_registry::{
    DeclaredSignatureTypes, FFI_ARG_BINARY_GUARD, FFI_ARG_MAP_GUARD, FFI_ARG_RUNTIME_GUARDS,
    FFI_RAW_ARG_REJECT_GUARD, FfiArgKinds, FunctionSignature, NativeTypeRegistry, ParamType,
    ffi_annotation_type, ffi_arg_is_block, ffi_arg_kinds, ffi_arg_passes_unchanged,
    ffi_result_passes_unchanged,
};
pub use native_types::{
    is_specs_line, is_specs_result_error, is_specs_result_ok, load_native_declarations,
    map_type_name, parse_specs_line,
};
pub use shape_keyed::is_shape_keyed_selector;
pub use type_resolver::type_keyword_class;
pub(in crate::semantic_analysis) use type_resolver::{
    AliasDeps, ResolutionContext, resolve_bare_declared_name, resolve_type_annotation,
};
pub use types::{
    DynamicReason, InferredType, ShapeFieldType, TypeProvenance, is_generic_type_param,
};

pub(crate) use env_key::EnvKey;
pub(crate) use inference::TypeStringContext;
pub(crate) use type_context::TypeCx;

/// Map of expression spans to their inferred types.
///
/// Used by LSP providers (hover, completions) to query types at cursor positions.
/// Keyed by full span (start + end) to avoid collisions between nested expressions
/// that share the same start offset (e.g., a message send and its receiver).
#[derive(Debug, Clone, Default)]
pub struct TypeMap {
    types: HashMap<Span, InferredType>,
    /// BT-5298: while a speculative pass runs, the prior entry of every span
    /// it records, so [`TypeMap::rollback_journal`] can restore the map.
    journal: Option<Vec<(Span, Option<InferredType>)>>,
    /// ADR 0166 §3a: the bare-generic provenance of every expression that is
    /// a bare collection or one of its elements, by expression span (see
    /// [`bare_generic`]).
    bare_generics: HashMap<Span, bare_generic::BareGenericFact>,
    /// The `bare_generics` table as it was when a speculative pass began,
    /// restored by [`TypeMap::rollback_journal`].
    bare_generics_journal: Option<HashMap<Span, bare_generic::BareGenericFact>>,
}

impl TypeMap {
    /// Creates an empty type map.
    #[must_use]
    pub fn new() -> Self {
        Self {
            types: HashMap::new(),
            journal: None,
            bare_generics: HashMap::new(),
            bare_generics_journal: None,
        }
    }

    /// Looks up the inferred type for an expression span.
    ///
    /// Returns `None` if no type is recorded at that span.
    #[must_use]
    pub fn get(&self, span: Span) -> Option<&InferredType> {
        self.types.get(&span)
    }

    /// Returns an iterator over all `(Span, InferredType)` entries.
    pub fn iter(&self) -> impl Iterator<Item = (Span, &InferredType)> {
        self.types.iter().map(|(&span, ty)| (span, ty))
    }

    /// Returns the total number of entries in the type map.
    #[must_use]
    pub fn len(&self) -> usize {
        self.types.len()
    }

    /// Returns `true` if the type map is empty.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.types.is_empty()
    }

    /// ADR 0166 §3a: the bare-generic declaration the expression at `span`
    /// is an *element* of — a block parameter of a collection iteration over
    /// a bare `List`, a `first`/`at:` result, or a local assigned from one —
    /// if it has one. An explicit `List(Dynamic)` is never bare.
    #[must_use]
    pub fn bare_generic_element(&self, span: Span) -> Option<&BareGenericDeclaration> {
        match self.bare_generics.get(&span)? {
            bare_generic::BareGenericFact::Element(decl) => Some(decl),
            bare_generic::BareGenericFact::Collection(_) => None,
        }
    }

    /// The bare-generic provenance of the expression at `span`, if any.
    pub(in crate::semantic_analysis::type_checker) fn bare_generic(
        &self,
        span: Span,
    ) -> Option<&bare_generic::BareGenericFact> {
        self.bare_generics.get(&span)
    }

    /// Records the bare-generic provenance of the expression at `span`.
    fn insert_bare_generic(&mut self, span: Span, fact: bare_generic::BareGenericFact) {
        self.bare_generics.insert(span, fact);
    }

    /// Forgets the bare-generic provenance of the expression at `span`.
    fn remove_bare_generic(&mut self, span: Span) {
        self.bare_generics.remove(&span);
    }

    /// Records an inferred type for an expression span.
    fn insert(&mut self, span: Span, ty: InferredType) {
        let prior = self.types.insert(span, ty);
        if let Some(journal) = &mut self.journal {
            journal.push((span, prior));
        }
    }

    /// BT-5298: start recording every insert so it can be undone.
    fn begin_journal(&mut self) {
        debug_assert!(self.journal.is_none(), "speculative passes do not nest");
        self.journal = Some(Vec::new());
        self.bare_generics_journal = Some(self.bare_generics.clone());
    }

    /// BT-5298: undo every insert since [`TypeMap::begin_journal`], newest
    /// first, and stop recording.
    fn rollback_journal(&mut self) {
        if let Some(bare_generics) = self.bare_generics_journal.take() {
            self.bare_generics = bare_generics;
        }
        let Some(journal) = self.journal.take() else {
            return;
        };
        for (span, prior) in journal.into_iter().rev() {
            match prior {
                Some(ty) => {
                    self.types.insert(span, ty);
                }
                None => {
                    self.types.remove(&span);
                }
            }
        }
    }
}

/// Coverage statistics for a single class.
#[derive(Debug, Clone)]
pub struct ClassCoverage {
    /// Class name.
    pub name: EcoString,
    /// Source file path.
    pub file: String,
    /// Total expressions in the `TypeMap` for this class.
    pub total: usize,
    /// Expressions with non-Dynamic inferred type.
    pub typed: usize,
    /// Narrowing local annotations (unchecked casts, BT-4719) in the class.
    /// Reported on their own: `typed` is unchanged by them.
    pub narrowing_casts: usize,
}

impl ClassCoverage {
    /// Returns coverage as a percentage (0.0–100.0).
    #[must_use]
    #[expect(
        clippy::cast_precision_loss,
        reason = "expression counts are far below f64 mantissa limit"
    )]
    pub fn coverage_percent(&self) -> f64 {
        if self.total == 0 {
            100.0
        } else {
            (self.typed as f64 / self.total as f64) * 100.0
        }
    }
}

/// A Dynamic expression entry for `--detail` output.
#[derive(Debug, Clone)]
pub struct DynamicEntry {
    /// Source file path.
    pub file: String,
    /// Class this expression belongs to.
    pub class_name: EcoString,
    /// Byte offset span.
    pub span: Span,
    /// Why the type is Dynamic.
    pub reason: DynamicReason,
}

/// A narrowing local annotation (unchecked cast) for `--detail` output
/// (BT-4719).
#[derive(Debug, Clone)]
pub struct NarrowingEntry {
    /// Source file path.
    pub file: String,
    /// Class this annotation belongs to.
    pub class_name: EcoString,
    /// Span of the `:: T` annotation.
    pub span: Span,
    /// The declared type, as displayed in diagnostics.
    pub declared: EcoString,
    /// The right-hand side's inferred type: `Dynamic`, or a class name.
    pub rhs: EcoString,
}

/// Coverage report across an entire project.
///
/// Classifies `TypeMap` entries as typed (`Known`/`Union`) or untyped (`Dynamic`)
/// and produces per-class and aggregate statistics.
///
/// **References:** ADR 0077 Section 3
#[derive(Debug, Clone, Default)]
pub struct CoverageReport {
    /// Per-class coverage statistics.
    pub classes: Vec<ClassCoverage>,
    /// All Dynamic expression entries (populated only when detail mode is requested).
    pub dynamic_entries: Vec<DynamicEntry>,
    /// Total expressions across all classes.
    pub total_expressions: usize,
    /// Typed expressions across all classes.
    pub typed_expressions: usize,
    /// Narrowing local annotations across all classes (BT-4719): their own
    /// category, not subtracted from `typed_expressions`.
    pub narrowing_casts: usize,
    /// Each narrowing cast (populated only when detail mode is requested).
    pub narrowing_entries: Vec<NarrowingEntry>,
}

impl CoverageReport {
    /// Returns aggregate coverage as a percentage (0.0–100.0).
    #[must_use]
    #[expect(
        clippy::cast_precision_loss,
        reason = "expression counts are far below f64 mantissa limit"
    )]
    pub fn coverage_percent(&self) -> f64 {
        if self.total_expressions == 0 {
            100.0
        } else {
            (self.typed_expressions as f64 / self.total_expressions as f64) * 100.0
        }
    }

    /// Computes a coverage report from a module's type map.
    ///
    /// Each expression span in the `TypeMap` is assigned to the class whose
    /// definition span contains it.  Expressions outside any class (top-level
    /// scripts) are excluded from the report.
    ///
    /// When `detail` is true, all Dynamic entries are collected into
    /// `dynamic_entries` and every narrowing cast into `narrowing_entries`.
    /// Narrowing casts (BT-4719) are counted per class either way.
    #[must_use]
    pub fn from_module(
        module: &Module,
        type_map: &TypeMap,
        hierarchy: &ClassHierarchy,
        file: &str,
        detail: bool,
    ) -> Self {
        // Build (class_name, class_span) pairs for span containment.
        let class_spans: Vec<(EcoString, Span)> = module
            .classes
            .iter()
            .map(|c| (c.name.name.clone(), c.span))
            .collect();

        // Per-class accumulators: (total, typed)
        let mut class_counts: HashMap<EcoString, (usize, usize)> = HashMap::new();
        for (name, _) in &class_spans {
            class_counts.insert(name.clone(), (0, 0));
        }

        let mut dynamic_entries = Vec::new();

        for (span, ty) in type_map.iter() {
            // Find which class this span belongs to.
            let class_name = class_spans
                .iter()
                .find(|(_, cs)| cs.start() <= span.start() && span.end() <= cs.end())
                .map(|(name, _)| name);

            let Some(class_name) = class_name else {
                continue; // top-level expression, skip
            };

            let Some(counts) = class_counts.get_mut(class_name) else {
                continue;
            };
            counts.0 += 1;

            if let InferredType::Dynamic(reason) = ty {
                if detail {
                    dynamic_entries.push(DynamicEntry {
                        file: file.to_string(),
                        class_name: class_name.clone(),
                        span,
                        reason: *reason,
                    });
                }
            } else {
                counts.1 += 1;
            }
        }

        let mut narrowing_entries = Vec::new();
        let mut narrowing_counts: HashMap<EcoString, usize> = HashMap::new();
        for cast in
            crate::semantic_analysis::validators::find_narrowing_casts(module, type_map, hierarchy)
        {
            let Some((class_name, _)) = class_spans
                .iter()
                .find(|(_, cs)| cs.start() <= cast.span.start() && cast.span.end() <= cs.end())
            else {
                continue; // top-level, like the expression counts
            };
            *narrowing_counts.entry(class_name.clone()).or_default() += 1;
            if detail {
                narrowing_entries.push(NarrowingEntry {
                    file: file.to_string(),
                    class_name: class_name.clone(),
                    span: cast.annotation_span,
                    declared: cast.declared,
                    rhs: cast.rhs,
                });
            }
        }

        let mut classes: Vec<ClassCoverage> = class_spans
            .iter()
            .filter_map(|(name, _)| {
                let (total, typed) = class_counts.get(name)?;
                Some(ClassCoverage {
                    name: name.clone(),
                    file: file.to_string(),
                    total: *total,
                    typed: *typed,
                    narrowing_casts: narrowing_counts.get(name).copied().unwrap_or(0),
                })
            })
            .collect();
        classes.sort_by(|a, b| a.file.cmp(&b.file).then_with(|| a.name.cmp(&b.name)));

        let total_expressions: usize = classes.iter().map(|c| c.total).sum();
        let typed_expressions: usize = classes.iter().map(|c| c.typed).sum();

        let narrowing_casts: usize = classes.iter().map(|c| c.narrowing_casts).sum();

        Self {
            classes,
            dynamic_entries,
            total_expressions,
            typed_expressions,
            narrowing_casts,
            narrowing_entries,
        }
    }

    /// Merges another coverage report into this one.
    pub fn merge(&mut self, other: Self) {
        self.classes.extend(other.classes);
        self.dynamic_entries.extend(other.dynamic_entries);
        self.total_expressions += other.total_expressions;
        self.typed_expressions += other.typed_expressions;
        self.narrowing_casts += other.narrowing_casts;
        self.narrowing_entries.extend(other.narrowing_entries);
    }
}

/// Runs type inference on a module and returns the type map.
///
/// This is the main entry point for LSP providers that need type information
/// at specific positions (hover, completions).
///
/// `native_type_registry` (ADR 0075), when `Some`, lets `(Erlang m)
/// f:` calls resolve to their typed return instead of `Dynamic(UntypedFfi)`,
/// and lets everything downstream of such a call (e.g. `x := (Erlang m) f:.
/// x bar`) see `x`'s real type too — not just the FFI call site itself.
/// `None` preserves the previous behaviour for callers with no registry
/// available (e.g. a bare parse with no build/package context).
#[must_use]
pub fn infer_types(
    module: &Module,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<&NativeTypeRegistry>,
) -> TypeMap {
    let mut checker = TypeChecker::new();
    if let Some(registry) = native_type_registry {
        checker.set_native_type_registry(registry.clone());
    }
    checker.check_module(module, hierarchy);
    checker.take_type_map()
}

/// Key for method return type map: (`ClassName`, Selector, `IsClassMethod`)
///
/// Used by the return-type writeback pass to track inferred return
/// types for each method before writing them back into the AST.
pub type MethodReturnKey = (EcoString, EcoString, bool);

/// Key for the state-field default-value type map: (`ClassName`, `FieldName`)
///
/// Used by [`TypeChecker::state_default_types`] — see that field's doc for
/// why the map exists (BT-3481).
pub type StateDefaultKey = (EcoString, EcoString);

/// Infers return types for all unannotated methods in a module.
///
/// Only returns `InferredType::Known` results (including generic type args).
/// `Dynamic` types are omitted from the map (absence = dynamic, no annotation
/// written back).
///
/// This is used by the return-type writeback pass (ADR 0045 Phase 1b)
/// before codegen so that unannotated user-defined methods appear in the emitted
/// `method_return_types` map, enabling REPL expression completion.
///
/// The map stores [`InferredType`] rather than bare `EcoString` so
/// that generic type arguments (e.g., `List(String)`) are preserved through
/// the inference cache and available to callers for full type comparison.
/// See [`infer_types`]'s doc comment for `native_type_registry`.
#[must_use]
pub fn infer_method_return_types(
    module: &Module,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<&NativeTypeRegistry>,
) -> HashMap<MethodReturnKey, InferredType> {
    let mut checker = TypeChecker::new();
    if let Some(registry) = native_type_registry {
        checker.set_native_type_registry(registry.clone());
    }
    checker.check_module(module, hierarchy);
    checker.take_method_return_types()
}

/// Runs type inference on a module and returns both the type map and the inferred
/// method return types in a single [`TypeChecker`] pass.
///
/// This is the combined entry point used by LSP providers that need both
/// [`TypeMap`] (for hover/completion position types) and method return types
/// (for hierarchy enrichment). Using this avoids the double-pass previously
/// required by calling [`infer_method_return_types`] followed by [`infer_types`].
/// See [`infer_types`]'s doc comment for `native_type_registry`.
#[must_use]
pub fn infer_types_and_returns(
    module: &Module,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<&NativeTypeRegistry>,
) -> (TypeMap, HashMap<MethodReturnKey, InferredType>) {
    let mut checker = TypeChecker::new();
    if let Some(registry) = native_type_registry {
        checker.set_native_type_registry(registry.clone());
    }
    checker.check_module(module, hierarchy);
    (checker.take_type_map(), checker.take_method_return_types())
}

/// [`infer_types_and_returns`], additionally threading a type alias registry
/// (ADR 0108) so a `Simple` annotation naming a registered alias
/// (e.g. `policy :: RestartStrategy`) resolves to its structural expansion —
/// tagged with the alias's display name (see [`TypeProvenance::Aliased`]) —
/// instead of an unresolved nominal class.
///
/// Used by `beamtalk-language-service`'s `queries::hover_provider` so hover on an alias-typed
/// binding shows `RestartStrategy (#temporary | #transient | #permanent)`
/// rather than either the bare expansion or an "unresolved class" mis-read.
///
/// `protocol_registry` likewise lets a `P class` annotation resolve to the
/// protocol metatype (`ProtocolMeta`, ADR 0144) and sends on it resolve
/// against `P`'s `class` requirements, so completion and hover see the same
/// type the compiler does. Only the base pass runs — not the protocol
/// conformance passes of
/// [`TypeChecker::check_module_with_protocols_and_aliases`], whose
/// diagnostics these callers discard. `None` for both registries is
/// identical to [`infer_types_and_returns`].
///
/// All three registries are `Arc`s shared with the caller rather than
/// deep-cloned per call (BT-4450, BT-4456): the LSP runs this on every
/// keystroke.
#[must_use]
pub fn infer_types_and_returns_with_registries(
    module: &Module,
    hierarchy: &ClassHierarchy,
    native_type_registry: Option<Arc<NativeTypeRegistry>>,
    protocol_registry: Option<Arc<ProtocolRegistry>>,
    alias_registry: Option<Arc<AliasRegistry>>,
) -> (TypeMap, HashMap<MethodReturnKey, InferredType>) {
    let mut checker = TypeChecker::new();
    if let Some(registry) = native_type_registry {
        checker.set_native_type_registry(registry);
    }
    if let Some(protocols) = protocol_registry {
        checker.set_protocol_registry(protocols);
    }
    if let Some(aliases) = alias_registry {
        checker.set_alias_registry(aliases);
    }
    checker.check_module(module, hierarchy);
    (checker.take_type_map(), checker.take_method_return_types())
}

/// Type checking domain service.
///
/// **DDD Context:** Semantic Analysis - Domain Service
///
/// Performs zero-syntax type inference (ADR 0025 Phase 1):
/// - Infers types from literals and class references
/// - Tracks variable types through assignments
/// - Validates message sends against class method tables
/// - Emits warnings for unknown selectors with hints
/// - Protocol conformance checking for protocol-typed parameters (ADR 0068 Phase 2b)
/// - FFI call type inference from `NativeTypeRegistry` (ADR 0075)
#[derive(Debug)]
#[allow(clippy::struct_excessive_bools)] // independent per-walk flags, each documented on its field
pub struct TypeChecker {
    /// BT-4102: expected block-parameter types for block literals whose
    /// expected `Block(P…, R)` type is known from a *declaration* rather than
    /// a callee signature (a method's declared return type, or an annotated
    /// local). Keyed by the block literal's span; stashed by
    /// `check_method_body_inner` / `infer_assignment` and consumed (removed)
    /// by the `Expression::Block` arm of `infer_expr`. There is no
    /// expected-type threading through `infer_expr`, so this side channel is
    /// how a declared type reaches the literal.
    pub(super) block_param_pushdown: HashMap<Span, Vec<InferredType>>,
    /// The instance-method blocks of `ClassBuilder` cascades being inferred:
    /// `super` in one belongs to the class being built, not to the enclosing
    /// `self`, so it is not validated against that class.
    builder_method_blocks: std::collections::HashSet<Span>,
    /// How many of `builder_method_blocks` enclose the expression being
    /// inferred.
    pub(super) builder_method_depth: usize,
    /// BT-4526: spans of the sends whose own selector `check_class_side_send`
    /// found unresolved (`DynamicReason::UnresolvedSelector`). The reason
    /// flows on through wrappers and through sends that only pass a block's
    /// result along (`ifTrue:ifFalse:`, `value`), so the typed-class warning
    /// fires only at a send recorded here — the one that owns the selector.
    pub(super) unresolved_selector_sends: std::collections::HashSet<Span>,
    /// BT-6350: spans of the argument expressions whose type arguments
    /// `check_known_arg` has compared with the parameter's. The receiver-side
    /// variance pass (`check_variance_for_send`) skips those, so an argument is
    /// reported once whatever each pass spells.
    pub(super) judged_type_arg_spans: std::collections::HashSet<Span>,
    pub(super) diagnostics: Vec<Diagnostic>,
    pub(super) type_map: TypeMap,
    pub(super) method_return_types: HashMap<MethodReturnKey, InferredType>,
    /// Inferred type of each state field's default-value expression,
    /// keyed by `(class name, field name)` (BT-3481).
    ///
    /// Populated once per class by `inference/mod.rs::check_module`
    /// (Phase 1, alongside `check_state_defaults`) for every state field
    /// that declares both a type annotation and a default value — the only
    /// fields either consumer below ever looks up. `validation/`'s
    /// `check_state_defaults` and `protocol.rs`'s `check_state_variance`
    /// (Phase 2f, which runs strictly after Phase 1 — see
    /// `check_module_with_protocols_and_aliases`) both read from this map
    /// instead of independently re-calling `infer_expr` on the same
    /// default-value expression, which kept the module dependency direction
    /// one-way (`inference` → `validation`, never back) and used to mean a
    /// generic-typed field's default value was inferred twice per compile
    /// with no guarantee the two results agreed.
    ///
    /// A missing key means "nothing to check" (no default value, no type
    /// annotation, or no state at all) — both consumers already guard on
    /// `Option<default_value>`/`Option<type_annotation>` before doing
    /// anything, so a missing entry is never an error case.
    pub(super) state_default_types: HashMap<StateDefaultKey, InferredType>,
    /// The package being compiled (ADR 0071 Phase 3).
    ///
    /// When set, enables cross-package `internal` method visibility enforcement
    /// (E0403). `None` means no package context (REPL, single-file scripts) —
    /// visibility checks are skipped.
    pub(super) current_package: Option<EcoString>,
    /// Protocol registry for `respondsTo:` narrowing (ADR 0068 Phase 2e).
    ///
    /// When set, `detect_narrowing` can refine `respondsTo:` narrowing from
    /// `Dynamic` to a specific protocol type by looking up which protocol
    /// requires the tested selector. Set by `check_module_with_protocols`
    /// before running the main type checking pass.
    pub(super) protocol_registry: Option<Arc<ProtocolRegistry>>,
    /// Type alias registry (ADR 0108 Phase 2).
    ///
    /// When set, [`super::type_resolver::resolve_type_annotation`] expands a
    /// `Simple` annotation naming a registered alias to its declared
    /// expansion (resolution order: `subst` → alias table → nominal class).
    /// Set by [`Self::check_module_with_protocols_and_aliases`] before
    /// running the main type checking pass; `None` means "no aliases in
    /// this compile" and every `Simple` name resolves as an ordinary
    /// nominal class, matching pre-ADR-0108 behaviour.
    pub(super) alias_registry: Option<Arc<AliasRegistry>>,
    /// Every alias name touched while resolving an annotation during this
    /// check (ADR 0108 hot-reload re-check trigger).
    ///
    /// Populated by every production call site that resolves a
    /// [`super::type_resolver::resolve_type_annotation`]-shaped annotation
    /// through [`super::type_resolver::resolve_type_annotation_with_alias_deps`]
    /// instead — see that function's doc for why its returned dependency set
    /// already spans the full transitive expansion walk (`type B = A | #z`
    /// records both `B` and `A`). Flat and unkeyed by site: this compile's
    /// candidate-class re-check granularity is the *whole class* (mirroring
    /// every other ADR 0105 trigger's "re-check unit is the caller's whole
    /// class" — `beamtalk_recheck.erl`'s moduledoc), so a per-site index adds
    /// no value the flat set doesn't already provide for that purpose.
    pub(super) referenced_aliases: type_resolver::AliasDeps,
    /// The unfoldings of recursive aliases made during this analysis (ADR
    /// 0164 §4, §7), lent to every [`TypeCx`] the checker builds
    /// ([`Self::cx`]), so one analysis unfolds each alias once. Dropped with
    /// the checker; never stored.
    pub(super) unfold_memo: std::rc::Rc<type_context::UnfoldMemo>,
    /// Native type registry for FFI call inference (ADR 0075).
    ///
    /// When set, enables return type inference and keyword mismatch warnings
    /// for `Erlang <module> <function>:` calls. Populated from `.beam`
    /// abstract code at build time.
    pub(super) native_type_registry: Option<Arc<NativeTypeRegistry>>,
    /// When set, the type checker is processing a `typed` class and should
    /// emit warnings for expressions that infer as Dynamic (ADR 0077).
    ///
    /// The value is the class name, used in the diagnostic message.
    pub(super) typed_class_context: Option<EcoString>,
    /// Mirror of `AnalysisContext::skip_module_expression_lint`: top-level
    /// statements are written as `// =>` assertions, so `discarded-update`
    /// (like the effect-free lint it defers to) skips them (BT-4522).
    pub(super) skip_module_expression_lint: bool,
    /// True while checking top-level statements under
    /// `skip_module_expression_lint`; gates `check_discarded_update`.
    pub(super) discarded_update_off: bool,
    /// ADR 0126 §6: known-remote provenance recorded at every identifier
    /// *use* site whose current binding is known-remote — mirrors
    /// `type_map`, keyed the same way (by expression span). The live
    /// `TypeEnv`'s flow-sensitive `known_remote` set only exists during
    /// inference; a validator that runs afterward without a live `TypeEnv`
    /// (`sendability_validators.rs`'s block-argument check) consults this
    /// persisted table instead — see `known_remote::classify`'s doc.
    pub(super) known_remote_spans: HashMap<Span, known_remote::KnownRemote>,
    /// BT-4257: the locals some block literal in the body being checked
    /// (a method body, or the module's top-level statements) writes. A block
    /// may run at any later point, so such a local is never treated as a
    /// raw `Binary` — see [`binary_string_compare::block_written_locals`].
    pub(super) block_written_locals: std::collections::HashSet<EcoString>,
    /// BT-5283: the inferred type of every `^expr` visited while checking the
    /// current method body — early returns, `^` inside blocks (non-local
    /// return) and inside match arms alike. Each one answers the method, so
    /// `check_method_body_inner` checks each distinct type against the
    /// declared return type on its own. Cleared at method entry (and before
    /// top-level module expressions, whose `^`s are never read).
    pub(super) collected_returns: Vec<CollectedReturn>,
    /// BT-4636: set while a send's arguments are being inferred, so a block
    /// argument's writes to outer locals are collected in
    /// [`Self::deferred_block_widenings`] and joined into the environment once
    /// every argument is done. Sibling arms (`ifTrue:ifFalse:`) are mutually
    /// exclusive and must not see each other's writes. Cleared on entering a
    /// block body, whose own sends start a fresh frame.
    pub(super) defer_block_widening: bool,
    /// BT-4715: bumped by every send to `self`/`super` that can return (a
    /// callee may write any state field), so a send wrapper can tell whether
    /// one ran anywhere inside it — including inside a block whose child env
    /// is dropped — and invalidate `self.<field>` narrowings in its own env.
    pub(super) self_send_epoch: u64,
    /// BT-4715: true while checking an instance method that lowers through
    /// the value-type body path, where a self-send cannot change the caller's
    /// fields (see `infer_message_send_with_receiver_ty`).
    pub(super) in_value_type_body: bool,
    /// BT-4636: the writes of blocks to outer locals (with the type the block
    /// left them with) and to fields, collected while
    /// [`Self::defer_block_widening`] is set.
    pub(in crate::semantic_analysis::type_checker) deferred_block_widenings:
        Vec<inference::block_outer_writes::DeferredBlockWrite>,
    /// BT-7433: set for a send that is a later message of a cascade. Its
    /// receiver was evaluated before the earlier messages ran, so what it
    /// proves of a local may be out of date (`apply_send_block_widenings`).
    pub(super) later_cascade_message: bool,
    /// BT-5298: the spans of the block literals that run at most once per
    /// evaluation of their send (`ifTrue:` arms, a `value` receiver, ...).
    /// Every other block literal's body starts from the loop-head join of
    /// the outer locals it writes (see `inference::loop_head`).
    pub(super) run_once_blocks: std::collections::HashSet<Span>,
    /// BT-5298: for a block literal that runs interleaved with other
    /// repeatable block literals of the same send (`[...] whileTrue: [...]`,
    /// `do:separatedBy:`), those other blocks: their writes reach its loop
    /// head too.
    pub(super) loop_siblings: HashMap<Span, Vec<crate::ast::Block>>,
    /// BT-7336: for the body of a `whileTrue:` / `whileFalse:` loop, by block
    /// span: the condition's last expression and the answer the body runs
    /// under (see `inference::loop_head`).
    pub(super) loop_conditions: HashMap<Span, std::rc::Rc<(crate::ast::Expression, bool)>>,
    /// BT-7336: for the cleanup block of an `ensure:`, by block span: its
    /// protected block.
    pub(super) protected_blocks: HashMap<Span, crate::ast::Expression>,
    /// BT-5298: the parameter types each block literal's body was last
    /// inferred with, so a later sibling's loop head can infer it again with
    /// the same parameters.
    pub(super) resolved_block_params: HashMap<Span, Vec<InferredType>>,
    /// BT-5298: true during a speculative pass of a block body, whose side
    /// effects are rolled back afterwards.
    pub(super) speculating: bool,
    /// ADR 0166 §3a: the field and return-type bare generics of the module
    /// being checked (see [`bare_generic::index_module`]).
    pub(super) module_bare_generics: bare_generic::ModuleBareGenerics,
    /// ADR 0166 §3a: for a block literal passed to a collection iteration
    /// over a bare generic, the declaration each of its parameters is an
    /// element of, by block span; read when the block's parameters are bound.
    pub(super) block_param_bare_generics: HashMap<Span, Vec<Option<BareGenericDeclaration>>>,
}

impl TypeChecker {
    /// Skip `discarded-update` for top-level statements, as the effect-free
    /// lint does under `skip_module_expression_lint` (BT-4522).
    pub fn set_skip_module_expression_lint(&mut self, skip: bool) {
        self.skip_module_expression_lint = skip;
    }

    /// Creates a new type checker.
    #[must_use]
    pub fn new() -> Self {
        Self {
            diagnostics: Vec::new(),
            type_map: TypeMap::new(),
            method_return_types: HashMap::new(),
            state_default_types: HashMap::new(),
            current_package: None,
            protocol_registry: None,
            alias_registry: None,
            referenced_aliases: type_resolver::AliasDeps::default(),
            unfold_memo: std::rc::Rc::default(),
            native_type_registry: None,
            typed_class_context: None,
            skip_module_expression_lint: false,
            discarded_update_off: false,
            known_remote_spans: HashMap::new(),
            block_written_locals: std::collections::HashSet::new(),
            collected_returns: Vec::new(),
            defer_block_widening: false,
            self_send_epoch: 0,
            in_value_type_body: false,
            deferred_block_widenings: Vec::new(),
            later_cascade_message: false,
            run_once_blocks: std::collections::HashSet::new(),
            loop_siblings: HashMap::new(),
            loop_conditions: HashMap::new(),
            protected_blocks: HashMap::new(),
            resolved_block_params: HashMap::new(),
            speculating: false,
            module_bare_generics: HashMap::new(),
            block_param_bare_generics: HashMap::new(),
            block_param_pushdown: HashMap::new(),
            builder_method_blocks: std::collections::HashSet::new(),
            builder_method_depth: 0,
            unresolved_selector_sends: std::collections::HashSet::new(),
            judged_type_arg_spans: std::collections::HashSet::new(),
        }
    }

    /// Creates a new type checker with a package context for visibility enforcement.
    ///
    /// When `current_package` is set, the type checker emits E0403 diagnostics
    /// for cross-package sends to `internal` methods (ADR 0071 Phase 3).
    #[must_use]
    pub fn with_package(package: &str) -> Self {
        Self {
            diagnostics: Vec::new(),
            type_map: TypeMap::new(),
            method_return_types: HashMap::new(),
            state_default_types: HashMap::new(),
            current_package: Some(EcoString::from(package)),
            protocol_registry: None,
            alias_registry: None,
            referenced_aliases: type_resolver::AliasDeps::default(),
            unfold_memo: std::rc::Rc::default(),
            native_type_registry: None,
            typed_class_context: None,
            skip_module_expression_lint: false,
            discarded_update_off: false,
            known_remote_spans: HashMap::new(),
            block_written_locals: std::collections::HashSet::new(),
            collected_returns: Vec::new(),
            defer_block_widening: false,
            self_send_epoch: 0,
            in_value_type_body: false,
            deferred_block_widenings: Vec::new(),
            later_cascade_message: false,
            run_once_blocks: std::collections::HashSet::new(),
            loop_siblings: HashMap::new(),
            loop_conditions: HashMap::new(),
            protected_blocks: HashMap::new(),
            resolved_block_params: HashMap::new(),
            speculating: false,
            module_bare_generics: HashMap::new(),
            block_param_bare_generics: HashMap::new(),
            block_param_pushdown: HashMap::new(),
            builder_method_blocks: std::collections::HashSet::new(),
            builder_method_depth: 0,
            unresolved_selector_sends: std::collections::HashSet::new(),
            judged_type_arg_spans: std::collections::HashSet::new(),
        }
    }

    /// Bundles `alias_registry`, `referenced_aliases` and `hierarchy` as one
    /// [`type_resolver::ResolutionContext`], so a call site that needs them
    /// resolves a declared type without reaching the fields one by one.
    ///
    /// Takes `&self`: `referenced_aliases` is interior-mutable
    /// ([`type_resolver::AliasDeps`]), so the context records through a shared
    /// borrow and can be built in the same expression as any other `&self` or
    /// `&mut self` reach (e.g. `self.diagnostics.push(...)`) — no sequencing
    /// of separate statements is needed.
    pub(in crate::semantic_analysis) fn resolution_context<'a>(
        &'a self,
        hierarchy: &'a ClassHierarchy,
    ) -> type_resolver::ResolutionContext<'a> {
        type_resolver::ResolutionContext::new(
            self.alias_registry.as_deref(),
            &self.referenced_aliases,
            Some(hierarchy),
        )
        .with_checker_state(
            self.protocol_registry.as_deref(),
            std::rc::Rc::clone(&self.unfold_memo),
        )
    }

    /// Sets the native type registry for FFI call inference (ADR 0075).
    ///
    /// When set, `Erlang <module> <function>:` calls look up return types
    /// and parameter types in the registry instead of defaulting to `Dynamic`.
    pub fn set_native_type_registry(&mut self, registry: impl Into<Arc<NativeTypeRegistry>>) {
        self.native_type_registry = Some(registry.into());
    }

    /// Sets the type alias registry (ADR 0108) for the *base*
    /// [`Self::check_module`] pass — a lighter-weight alternative to
    /// [`Self::check_module_with_protocols_and_aliases`] for callers (e.g.
    /// hover) that only need alias-aware `resolve_type_annotation` (so
    /// `policy :: RestartStrategy` resolves and displays correctly) and not
    /// the additional protocol-conformance passes (2b/2d/2f) the full
    /// wrapper also runs.
    ///
    /// `check_module` itself already reads `self.alias_registry` at every
    /// `resolve_type_annotation` call site (see that field's doc), so
    /// setting it here before calling `check_module` directly is sufficient
    /// — no separate "aliases-only" entry point is needed.
    pub fn set_alias_registry(&mut self, registry: impl Into<Arc<AliasRegistry>>) {
        self.alias_registry = Some(registry.into());
    }

    /// Sets the protocol registry for the *base* [`Self::check_module`]
    /// pass — the protocol counterpart to [`Self::set_alias_registry`], for
    /// callers (hover, completion) that need protocol-aware type resolution
    /// (`P class` → `ProtocolMeta`, ADR 0144; `respondsTo:` narrowing) but
    /// not the conformance passes
    /// [`Self::check_module_with_protocols_and_aliases`] also runs.
    ///
    /// Takes `impl Into<Arc<_>>` like [`Self::set_native_type_registry`], so
    /// a caller that already holds an `Arc` (the language service builds one
    /// registry per request) shares it rather than deep-cloning every
    /// `ProtocolInfo` again (BT-4450).
    pub fn set_protocol_registry(&mut self, registry: impl Into<Arc<ProtocolRegistry>>) {
        self.protocol_registry = Some(registry.into());
    }

    /// The protocol registry the base pass resolves against, if one is set.
    #[must_use]
    pub fn protocol_registry(&self) -> Option<&Arc<ProtocolRegistry>> {
        self.protocol_registry.as_ref()
    }

    /// Returns all diagnostics collected during type checking.
    #[must_use]
    pub fn diagnostics(&self) -> &[Diagnostic] {
        &self.diagnostics
    }

    /// Takes ownership of diagnostics, leaving an empty vec.
    pub fn take_diagnostics(&mut self) -> Vec<Diagnostic> {
        std::mem::take(&mut self.diagnostics)
    }

    /// Returns a reference to the type map built during checking.
    #[must_use]
    pub fn type_map(&self) -> &TypeMap {
        &self.type_map
    }

    /// Takes ownership of the type map, leaving an empty map.
    pub fn take_type_map(&mut self) -> TypeMap {
        std::mem::take(&mut self.type_map)
    }

    /// Takes ownership of the known-remote provenance table built during
    /// checking (ADR 0126 §6), leaving an empty map. See
    /// `known_remote_spans`'s field doc. `pub(crate)`, not `pub`:
    /// `KnownRemote` itself is `pub(crate)` — its only consumers
    /// (`semantic_analysis::mod`'s orchestration, `sendability_validators.rs`)
    /// are inside this crate.
    pub(crate) fn take_known_remote_spans(&mut self) -> HashMap<Span, known_remote::KnownRemote> {
        std::mem::take(&mut self.known_remote_spans)
    }

    /// The inferred return type of an undeclared method that a send of it
    /// answers. A union is left out: nobody declared it, and the caller often
    /// knows which member it gets (a test helper that answers `#none` or a
    /// tuple), so checking the send against every member warns about correct
    /// code (BT-7404). Such a send is unchecked until the method declares its
    /// return type.
    pub(super) fn inferred_return_for_callers(
        &self,
        key: &MethodReturnKey,
    ) -> Option<&InferredType> {
        self.method_return_types
            .get(key)
            .filter(|ty| !matches!(ty, InferredType::Union { .. }))
    }

    /// Takes ownership of the method return types map, leaving an empty map.
    pub fn take_method_return_types(&mut self) -> HashMap<MethodReturnKey, InferredType> {
        std::mem::take(&mut self.method_return_types)
    }

    /// Takes ownership of the alias names referenced during this check (ADR
    /// 0108 hot-reload re-check trigger), leaving an empty set — see
    /// the `referenced_aliases` field's own doc for what "referenced" means
    /// here (the full transitive expansion walk, not just outermost written
    /// names).
    pub fn take_referenced_aliases(&mut self) -> std::collections::HashSet<EcoString> {
        self.referenced_aliases.take()
    }

    /// Checks types in a module using both the class hierarchy and protocol registry.
    ///
    /// This is the protocol-aware entry point used by `analyse_full` when protocols
    /// are present. It delegates to `check_module` for the main type checking pass
    /// and then performs protocol conformance checking on type annotations.
    ///
    /// Thin wrapper around [`Self::check_module_with_protocols_and_aliases`]
    /// with an empty [`AliasRegistry`] — callers that don't have (or don't
    /// need) alias resolution keep working unchanged.
    ///
    /// **References:** ADR 0068 Phase 2b
    #[cfg(test)]
    pub fn check_module_with_protocols(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) {
        self.check_module_with_protocols_and_aliases(
            module,
            hierarchy,
            protocol_registry,
            &AliasRegistry::new(),
        );
    }

    /// `check_module_with_protocols` (the test-only wrapper with an empty
    /// registry), additionally threading a type
    /// alias registry (ADR 0108 Phase 2) so annotations referencing
    /// a `type Name = ...` declaration resolve to their structural expansion
    /// everywhere `resolve_type_annotation` is consulted during the main
    /// type-checking pass (parameter types, return types, typed local
    /// assignments).
    ///
    /// **References:** ADR 0068 Phase 2b, ADR 0108 Phase 2
    pub fn check_module_with_protocols_and_aliases(
        &mut self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        alias_registry: &AliasRegistry,
    ) {
        // BT-4238: every phase below reads the operand-normalised tree (see
        // `check_module`).
        self.check_normalised_with_protocols_and_aliases(
            &NormalisedModule::new(module),
            hierarchy,
            protocol_registry,
            alias_registry,
        );
    }

    /// [`Self::check_module_with_protocols_and_aliases`] for a module already
    /// known to be operand-normalised (BT-6043): `analyse_full` hands in its
    /// prepared tree and no second [`needs_normalising`](crate::ast::normalize::needs_normalising)
    /// scan runs.
    pub fn check_normalised_with_protocols_and_aliases(
        &mut self,
        normalised: &NormalisedModule<'_>,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
        alias_registry: &AliasRegistry,
    ) {
        let module: &Module = normalised;
        // Store the protocol registry for every judgement ([`Self::cx`]) and
        // for `respondsTo:` narrowing (Dynamic → protocol type).
        self.protocol_registry = Some(Arc::new(protocol_registry.clone()));
        // ADR 0108: store the alias table for the duration of this
        // whole method, like the protocol registry: the passes below build
        // their judgements' contexts from `self` ([`Self::cx`]).
        self.alias_registry = Some(Arc::new(alias_registry.clone()));

        // Run the standard type checking pass first
        self.check_normalised_module(normalised, hierarchy);

        // Phase 2a (ADR 0108 hot-reload re-check trigger): record every
        // alias name a protocol's own declared
        // method signatures transitively depend on. Protocol method
        // signatures have no body, so the main `check_module` pass above —
        // which normally records `referenced_aliases` while resolving a
        // class method's `::`-annotated parameters/return type — never
        // visits them. See `record_protocol_signature_referenced_aliases`'s
        // doc for why this dedicated walk is needed.
        self.record_protocol_signature_referenced_aliases(module, protocol_registry);

        // Phase 2b: Protocol conformance checking on type annotations.
        // When a parameter type annotation resolves to a protocol name, check
        // that the argument type (if known) conforms structurally.
        self.check_protocol_conformance_in_module(module, hierarchy, protocol_registry);

        // Type-argument arity: a generic annotation on a class or protocol
        // with no type parameters (`Integer(String)`) is reported.
        self.check_type_arguments_in_module(module, hierarchy, protocol_registry);

        // Phase 2f: Generic variance checking (ADR 0068).
        // When a method parameter expects a generic type (e.g., `Array(Printable)`)
        // and the argument is the same generic class with different type args
        // (e.g., `Array(Integer)`), check covariance for sealed Value classes.
        self.check_generic_variance_in_module(module, hierarchy);

        // Every phase that consults the two registries has run.
        self.protocol_registry = None;
        self.alias_registry = None;
    }
}

impl Default for TypeChecker {
    fn default() -> Self {
        Self::new()
    }
}

/// Describes where a variable got its type.
///
/// Used to generate "variable has type X because ..." notes in diagnostics.
#[derive(Debug, Clone)]
struct TypeOrigin {
    /// Human-readable description of why the variable has this type.
    /// e.g., "returned from `Dictionary at:ifAbsent:` at this location"
    description: EcoString,
    /// The source span where the type was assigned.
    span: Span,
}

/// BT-5283: one `^expr` collected while checking a method body.
#[derive(Debug, Clone)]
pub(super) struct CollectedReturn {
    /// The span of the `^` expression (BT-5292: diagnostics anchor here).
    pub(super) span: Span,
    pub(super) kind: CollectedReturnKind,
}

#[derive(Debug, Clone)]
pub(super) enum CollectedReturnKind {
    /// An ordinary return of the value's inferred type.
    Value(InferredType),
    /// BT-5290: `^x` where the local `x` is known to be a `Result`'s error
    /// variant, recorded as `Result(Never, E)`.
    ResultErrorVariant(InferredType),
}

/// Type environment for tracking variable → type mappings.
///
/// Keyed by [`EnvKey`] so that `self.field` bindings used by
/// narrowing are distinguishable from locals at the type level — no string
/// convention, no prefix-stripping at call sites. Supports nested scopes via
/// `child()` which clones the parent env.
#[derive(Debug, Clone)]
struct TypeEnv {
    bindings: HashMap<EnvKey, InferredType>,
    /// Where each variable got its type.
    origins: HashMap<EnvKey, TypeOrigin>,
    /// Whether we're inside a class method body (self refers to class-side).
    in_class_method: bool,
    /// ADR 0126 §6: known-remote provenance for each binding currently
    /// tracked as remote. Absence means "not known-remote" (the common
    /// case), not "unknown" — flow-sensitive, overwritten by
    /// `infer_assignment` on every reassignment (including back to a
    /// non-remote value, which clears the entry).
    known_remote: HashMap<EnvKey, known_remote::KnownRemote>,
    /// BT-4257: locals currently bound to a value that is provably a raw
    /// `Binary`, never a `String` (see [`binary_string_compare`]). Any write
    /// to a binding clears its entry; `infer_assignment` re-marks it when
    /// the right-hand side is itself a raw-Binary producer.
    raw_binary: std::collections::HashSet<EnvKey>,
    /// BT-4714: locals currently bound to a Boolean condition (`c := x notNil`)
    /// and what that condition proved. Any write to the local, or to a
    /// variable named in its facts, drops the entry (see
    /// [`TypeEnv::invalidate_cond_aliases`]). Narrowing refinements go through
    /// `set` too, so they drop the aliases that mention the refined variable
    /// (safe: only precision is lost).
    cond_aliases: HashMap<EnvKey, narrowing::facts::AliasFacts>,
    /// BT-5290: locals whose `Result(T, E)` value is known to be the error
    /// variant here — inside `x isError ifTrue:`, `x isOk ifFalse:`, the
    /// error block of `x ifError:` / `x ifOk:ifError:`. The binding keeps its
    /// full `Result(T, E)` type, so sends on `x` (`valueOr:`, `value`, …) are
    /// typed exactly as before; only a `^x` reads this fact, recording the
    /// return as [`TypeChecker::result_error_variant`]. A narrowing refinement
    /// to the error variant of the local's current binding lands here (see
    /// [`TypeEnv::push_refinement`]); any write to the binding, including one
    /// in a block (`apply_deferred_block_widenings`), clears it.
    result_error_variants: std::collections::HashSet<EnvKey>,
    /// ADR 0166 §3a: locals bound to a bare generic collection or to one of
    /// its elements, and the declaration it came from (see
    /// [`bare_generic`]). Any write to a binding clears its entry; the
    /// writer re-marks it when the new value carries a fact.
    bare_generics: HashMap<EnvKey, bare_generic::BareGenericFact>,
}

impl TypeEnv {
    fn new() -> Self {
        Self {
            bindings: HashMap::new(),
            origins: HashMap::new(),
            in_class_method: false,
            known_remote: HashMap::new(),
            raw_binary: std::collections::HashSet::new(),
            cond_aliases: HashMap::new(),
            result_error_variants: std::collections::HashSet::new(),
            bare_generics: HashMap::new(),
        }
    }

    /// ADR 0166 §3a: record that `key` holds a bare generic collection or
    /// one of its elements. Call after the binding is written — a write
    /// clears it.
    fn mark_bare_generic(&mut self, key: EnvKey, fact: bare_generic::BareGenericFact) {
        self.bare_generics.insert(key, fact);
    }

    /// ADR 0166 §3a: the bare-generic fact the binding `key` carries.
    fn bare_generic(&self, key: &EnvKey) -> Option<&bare_generic::BareGenericFact> {
        self.bare_generics.get(key)
    }

    fn get(&self, key: &EnvKey) -> Option<InferredType> {
        self.bindings.get(key).cloned()
    }

    /// Local-binding shorthand for [`TypeEnv::get`] — used pervasively for
    /// identifier lookup where the caller has a bare name, not a typed key.
    fn get_local(&self, name: &str) -> Option<InferredType> {
        self.get(&EnvKey::local(name))
    }

    /// Get the origin description for a local variable's type, if tracked.
    fn get_local_origin(&self, name: &str) -> Option<&TypeOrigin> {
        self.origins.get(&EnvKey::local(name))
    }

    fn set(&mut self, key: EnvKey, ty: InferredType) {
        self.raw_binary.remove(&key);
        self.bare_generics.remove(&key);
        self.result_error_variants.remove(&key);
        self.invalidate_cond_aliases(&key);
        self.bindings.insert(key, ty);
    }

    /// Local-binding shorthand for [`TypeEnv::set`].
    fn set_local(&mut self, name: impl Into<EcoString>, ty: InferredType) {
        self.set(EnvKey::Local(name.into()), ty);
    }

    fn remove(&mut self, key: &EnvKey) {
        self.bindings.remove(key);
        self.origins.remove(key);
        self.known_remote.remove(key);
        self.raw_binary.remove(key);
        self.result_error_variants.remove(key);
        self.bare_generics.remove(key);
        self.invalidate_cond_aliases(key);
    }

    /// BT-5290: whether `key`'s `Result` value is known to be the error
    /// variant here (see [`TypeEnv::result_error_variants`]).
    fn is_result_error_variant(&self, key: &EnvKey) -> bool {
        self.result_error_variants.contains(key)
    }

    /// BT-5290: whether any variable is known to be a `Result`'s error
    /// variant here.
    fn has_result_error_variants(&self) -> bool {
        !self.result_error_variants.is_empty()
    }

    /// BT-5290: forget that `key` is known to be a `Result`'s error variant.
    fn clear_result_error_variant(&mut self, key: &EnvKey) {
        self.result_error_variants.remove(key);
    }

    /// BT-4714: `key` was written. Forget the alias held *by* `key` and every
    /// alias whose facts mention `key`.
    fn invalidate_cond_aliases(&mut self, key: &EnvKey) {
        if self.cond_aliases.is_empty() {
            return;
        }
        self.cond_aliases.remove(key);
        self.cond_aliases.retain(|_, facts| !facts.mentions(key));
    }

    /// BT-4714: record that the local `key` holds a condition proving `facts`.
    /// Call after the binding is written — a write clears it.
    fn set_cond_alias(&mut self, key: EnvKey, facts: narrowing::facts::AliasFacts) {
        if facts.is_empty() {
            return;
        }
        self.cond_aliases.insert(key, facts);
    }

    /// BT-4714: the condition facts the local `key` stands for, if any.
    fn cond_alias(&self, key: &EnvKey) -> Option<&narrowing::facts::AliasFacts> {
        self.cond_aliases.get(key)
    }

    /// BT-4257: record that the local `key` is bound to a provably raw
    /// `Binary`, or to a `Result` holding one. Call after the binding is
    /// written — a write clears it.
    fn mark_raw_binary(&mut self, key: EnvKey) {
        self.raw_binary.insert(key);
    }

    /// BT-4257: whether the local `name` is bound to a provably raw `Binary`,
    /// or to a `Result` holding one.
    fn is_raw_binary_local(&self, name: &str) -> bool {
        self.raw_binary.contains(&EnvKey::local(name))
    }

    /// ADR 0126 §6: mark `key` as known-remote with the given provenance,
    /// overwriting any prior fact for the same key.
    fn mark_known_remote(&mut self, key: EnvKey, remote: known_remote::KnownRemote) {
        self.known_remote.insert(key, remote);
    }

    /// ADR 0126 §6: clear a known-remote fact — used when a binding is
    /// reassigned to a value that is not known-remote, so the flow fact
    /// does not survive the reassignment.
    fn clear_known_remote(&mut self, key: &EnvKey) {
        self.known_remote.remove(key);
    }

    /// ADR 0126 §6: the known-remote provenance currently tracked for
    /// `key`, if any.
    fn known_remote(&self, key: &EnvKey) -> Option<known_remote::KnownRemote> {
        self.known_remote.get(key).cloned()
    }

    /// Set a variable's type with origin tracking.
    fn set_with_origin(
        &mut self,
        key: EnvKey,
        ty: InferredType,
        description: impl Into<EcoString>,
        span: Span,
    ) {
        self.origins.insert(
            key.clone(),
            TypeOrigin {
                description: description.into(),
                span,
            },
        );
        self.raw_binary.remove(&key);
        self.result_error_variants.remove(&key);
        self.bare_generics.remove(&key);
        self.invalidate_cond_aliases(&key);
        self.bindings.insert(key, ty);
    }

    /// BT-4715: drop every `self.<field>` narrowing. A send that can reach
    /// `self` may assign any state field, so a nil-test refinement of a field
    /// no longer holds after it; the field reads back as its declared type.
    /// Locals are untouched — no send can rebind a local.
    fn clear_self_field_narrowings(&mut self) {
        let fields: Vec<EnvKey> = self
            .bindings
            .keys()
            .filter(|k| matches!(k, EnvKey::SelfField(_)))
            .cloned()
            .collect();
        for key in fields {
            self.remove(&key);
        }
    }

    /// Create a child scope that inherits parent bindings.
    fn child(&self) -> Self {
        self.clone()
    }

    /// Push a narrowing refinement into this environment.
    ///
    /// Semantically this writes the refined type to the variable binding. How
    /// long the refinement survives is the caller's choice of environment —
    /// block-scope refinements are applied to a child env and dropped when the
    /// child goes out of scope; method-remainder refinements are applied to
    /// the method's own env so they outlive the guard statement — and both
    /// resolve to the same underlying `set`.
    ///
    /// Unifying both paths through this method makes the rule API symmetric
    /// and lets a future rule request method-remainder scope without editing
    /// `inference.rs` at every call site.
    fn push_refinement(&mut self, layer: narrowing::refinement::RefinementLayer) {
        // BT-5290: a narrowing of a local `Result(T, E)` to its error variant
        // (`Result(Never, E)`, from `refine_result_narrowing` or
        // `infer_args_for_result_branches`) is kept as a flow fact, not
        // written to the binding: the binding stays `Result(T, E)`, so
        // `x valueOr: d` still answers `T` and no send that returns normally
        // is typed `Never`. Recognised against the current binding, so a
        // refinement to a `Result(Never, E)` the user declared is an ordinary
        // narrowing. A join of the error variant with the binding itself
        // (`(x isError or: [...x...])`) narrows nothing.
        if let Some(current) = self.bindings.get(&layer.variable)
            && matches!(layer.variable, EnvKey::Local(_))
            && TypeChecker::result_type_args(current)
                .is_some_and(|(success, _)| !matches!(success, InferredType::Never))
        {
            let error_variant = TypeChecker::result_error_variant(current);
            if layer.ty == error_variant {
                self.result_error_variants.insert(layer.variable);
                return;
            }
            if let InferredType::Union { members, .. } = &layer.ty
                && members.iter().all(|m| m == current || *m == error_variant)
            {
                return;
            }
        }
        self.set(layer.variable, layer.ty);
    }
}
