// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Centralised parametric type resolution — `TypeAnnotation` → `InferredType`.
//!
//! **DDD Context:** Semantic Analysis
//!
//! This module is the single source of truth for converting a parsed
//! [`TypeAnnotation`] (from the AST) into an [`InferredType`] while preserving
//! any generic type arguments end-to-end.
//!
//! A per-site flattening of annotations to an `EcoString` base name via
//! ad-hoc `.find('(')` slicing (or dropping `type_args` entirely) would be
//! a shared root cause of type_args-preservation bugs. This module lays
//! down the shared framework once, so a new call site never needs to
//! reinvent that flattening.
//!
//! **References:**
//! - ADRs: 0025 (gradual typing), 0068 (parametric types and protocols)

use std::collections::HashMap;

use ecow::{EcoString, eco_format};

use crate::ast::TypeAnnotation;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::Span;

use super::is_generic_type_param;
use super::well_known::WellKnownClass;
use super::{DynamicReason, InferredType, ShapeFieldType, TypeProvenance, TypeStringContext};
use crate::semantic_analysis::type_checker::TypeCx;

/// Substitution map from a generic type parameter name to its concrete
/// [`InferredType`].
///
/// Used to thread method-local / class-level type-parameter bindings through
/// [`resolve_type_annotation`] so that e.g. `T` resolves to `Integer` inside a
/// call to `Result(T, E) >> value` when the receiver is `Result(Integer, _)`.
///
/// An empty map (the common case, via [`SubstitutionMap::empty`]) means no
/// substitutions apply — all type-parameter identifiers pass through unchanged.
pub(in crate::semantic_analysis) type SubstitutionMap = HashMap<EcoString, InferredType>;

/// Merge a class-level and a method-local substitution map into the single
/// [`SubstitutionMap`] [`resolve_declared_type`] takes, with method-local
/// bindings winning on key collision — the same two-map priority order the
/// What would otherwise be a three-parameter shape — class subst,
/// method subst, `self_type` — collapses to this single map plus the
/// resolver's existing `subst.get("Self")` convention below.
///
/// When `self_type` is `Some`, additionally binds the reserved `"Self"` key
/// to it. Both spellings of a self type route through this binding:
/// [`DeclaredType::SelfType`] (built from [`TypeAnnotation::SelfType`], or
/// parsed from a bare `"Self"` string — `DeclaredType::parse` recognises the
/// flat rendering) reads it in [`Resolver::resolve`]'s dedicated
/// `SelfType` arm, and [`DeclaredType::SelfClass`] derives its metatype from
/// the same key. Binding `"Self"` here reproduces `resolve_type_string`'s
/// dedicated `type_name == "Self"` special case through one shared binding
/// rather than a second lookup path. `"Self"` is reserved (ADR 0108 forbids
/// it as a generic type-param or alias name), so this can never collide with
/// a real substitution entry.
#[must_use]
pub(in crate::semantic_analysis) fn merge_substitutions(
    class_subst: &SubstitutionMap,
    method_subst: &SubstitutionMap,
    self_type: Option<&InferredType>,
) -> SubstitutionMap {
    let mut merged = class_subst.clone();
    merged.extend(method_subst.iter().map(|(k, v)| (k.clone(), v.clone())));
    if let Some(ty) = self_type {
        merged.insert(EcoString::from("Self"), ty.clone());
    }
    merged
}

/// Resolve a [`TypeAnnotation`] into a fully-parameterised [`InferredType`],
/// preserving generic arguments end-to-end.
///
/// Behaviour per variant:
/// * [`TypeAnnotation::Simple`] — plain class names. The type keywords `nil`,
///   `true`, `false` are mapped to `UndefinedObject`, `True`, `False`. The
///   keyword `Never` becomes [`InferredType::Never`]. If the name appears in
///   `subst`, the substituted value wins (method-local / class-level type
///   parameters resolve to their concrete bindings). Otherwise, if the name
///   is registered in `alias_registry` (ADR 0108), the reference
///   expands *eagerly* to the alias's declared annotation, recursively
///   resolved through this same function — so a `RestartStrategy` annotation
///   resolves to the exact `InferredType::Union` its expansion would. This
///   makes the resolution order `subst` → alias table → nominal class,
///   disjoint by construction: ADR 0108 reserves every bare single-letter
///   name for `subst`/generic type parameters and forbids it as an alias
///   name, so the two lookups never contend for the same identifier.
/// * [`TypeAnnotation::Generic`] — builds `Known { class_name: base, type_args }`
///   with every argument recursively resolved through the same rules. Provenance
///   is marked `Declared(span)` since the annotation is user-written.
/// * [`TypeAnnotation::Union`] — resolves each member, then folds through
///   [`InferredType::union_of`] which handles flattening and deduplication.
/// * [`TypeAnnotation::Difference`] — `base \ excluded`, resolved through
///   [`InferredType::difference`] (ADR 0102 §1) with `hierarchy = None` (this
///   resolver only consults the class hierarchy for the `Substitution`
///   placeholder check, never for set operations — see below), so only the
///   singleton flavour (`Symbol \ #foo`) and structurally-reducible cases
///   normalise; the nominal-class flavour (ADR 0102 §5, `Object \
///   Number`) requires a hierarchy and is only produced by narrowing
///   (`refine_class_narrowing` in `inference.rs`), not by annotation
///   resolution.
/// * [`TypeAnnotation::Intersection`] — `left & right`, resolved through
///   [`InferredType::intersect`] (ADR 0102 §1/§3) with `hierarchy =
///   None` (this resolver does not consult the class hierarchy — see below)
///   and the `protocol_registry` parameter passed through unchanged. Class ∩
///   protocol resolves correctly whenever a registry is supplied (protocol
///   names are recognised without needing the hierarchy — protocols and
///   classes share one namespace). Class ∩ class only reduces via nominal
///   subtyping when a *future* caller threads a hierarchy in; without one, two
///   distinct, non-protocol class names conservatively fall to `Never` (same
///   structural-only default `intersect` already uses elsewhere).
/// * [`TypeAnnotation::SelfType`] — returns `Dynamic(Unknown)`. Bare `Self`
///   is resolved at the *call site* where the static receiver class is known;
///   the annotation-resolution pass does not have that context.
/// * [`TypeAnnotation::SelfClass`] — returns `Dynamic(Unknown)`. `Self class`
///   is a metatype that resolves to Dynamic here so
///   that existing patterns like `x class = Foo` keep working; the call-site
///   metatype wrapping lives in the caller.
/// * [`TypeAnnotation::ClassOf`] — `<ClassName> class` resolves to the
///   metatype `Meta{ClassName}` (ADR 0083); `<Protocol> class` for a protocol
///   in `protocol_registry` resolves to the protocol metatype
///   `ProtocolMeta{Protocol}`, the class object of any conforming class
///   (ADR 0144).
/// * [`TypeAnnotation::Singleton`] — `#name` becomes `Known("#name", [])`,
///   matching the existing singleton-as-Symbol-subtype convention.
///
/// The class hierarchy is *not* consulted during annotation resolution —
/// "does this class exist?" is a call-site decision that happens *after* the
/// annotation resolves, not during.
///
/// `protocol_registry` (ADR 0102 §1/§3) is threaded through purely
/// for [`TypeAnnotation::Intersection`] resolution and to recognise a
/// protocol metatype in [`TypeAnnotation::ClassOf`] — every other variant
/// ignores it. Pass `None` when no registry is available (the annotation
/// still resolves; `&`-typed protocol intersections just won't recognise a
/// protocol name and will conservatively fall to `Never`, matching
/// [`InferredType::intersect`]'s documented `None` behaviour).
///
/// `alias_registry` (ADR 0108) is consulted only by
/// [`TypeAnnotation::Simple`] — see that variant's doc above. Pass `None`
/// when no registry is available (a `Simple` name that would otherwise be an
/// alias reference just resolves as an ordinary nominal class, matching
/// pre-ADR-0108 behaviour).
pub(in crate::semantic_analysis) fn resolve_type_annotation(
    ann: &TypeAnnotation,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
) -> InferredType {
    resolve_type_annotation_in(ann, subst, protocol_registry, alias_registry, None)
}

/// [`resolve_type_annotation`] with the class hierarchy in scope: a bare
/// single-capital name is an [`InferredType::TypeVar`] only when the
/// hierarchy has no class of that name (BT-6314). Every production call
/// site that has a hierarchy must use this entry point; the plain form
/// decides by the name's shape alone.
pub(in crate::semantic_analysis) fn resolve_type_annotation_in(
    ann: &TypeAnnotation,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    hierarchy: Option<&ClassHierarchy>,
) -> InferredType {
    let declared = DeclaredType::from(ann);
    resolve_declared_type_in(
        &declared,
        subst,
        protocol_registry,
        alias_registry,
        TypeStringContext::Declared,
        hierarchy,
    )
}

/// [`resolve_type_annotation`], additionally returning the full transitive
/// set of alias names touched while resolving `ann` (ADR 0108 hot-reload
/// re-check trigger).
///
/// `memo` (see [`resolve_type_annotation_inner`]'s doc) already accumulates
/// exactly one entry per alias name *fully* resolved during this one
/// top-level call — including alias-of-alias chains, since expanding `B` in
/// `type B = A | #z` recurses into resolving `A` through the same `memo`
/// before `B` itself is memoized. So `memo`'s keys *are* the transitive
/// dependency set this function needs to report: resolving `p :: B` records
/// both `B` and `A`, exactly the "full transitive expansion walk" ADR 0108's
/// Implementation section requires — a live redefinition of `A` alone must
/// still invalidate `p`'s site even though `A` is never the annotation's own
/// written name.
///
/// Returned as a sorted `Vec` (not the `HashSet` `memo`'s keys would give)
/// so callers get a deterministic order for free — useful for tests and for
/// building a stable compiler-port response field without an extra sort at
/// the call site.
///
/// A plain, non-alias annotation (or one resolved with `alias_registry =
/// None`) returns an empty `Vec`, matching [`resolve_type_annotation`]'s
/// existing "no registry, no alias behaviour" contract.
pub(in crate::semantic_analysis) fn resolve_type_annotation_with_alias_deps(
    ann: &TypeAnnotation,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
) -> (InferredType, Vec<EcoString>) {
    resolve_type_annotation_with_alias_deps_in(ann, subst, protocol_registry, alias_registry, None)
}

/// [`resolve_type_annotation_with_alias_deps`] with the class hierarchy in
/// scope (see [`resolve_type_annotation_in`]).
pub(in crate::semantic_analysis) fn resolve_type_annotation_with_alias_deps_in(
    ann: &TypeAnnotation,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    hierarchy: Option<&ClassHierarchy>,
) -> (InferredType, Vec<EcoString>) {
    let declared = DeclaredType::from(ann);
    resolve_declared_type_in_with_alias_deps(
        &declared,
        subst,
        protocol_registry,
        alias_registry,
        TypeStringContext::Declared,
        hierarchy,
    )
}

/// [`resolve_declared_type`] additionally returning the full transitive set
/// of alias names touched while resolving `dt` — the [`DeclaredType`]
/// counterpart of [`resolve_type_annotation_with_alias_deps`] (ADR 0108
/// hot-reload re-check trigger). See that function's doc for the
/// full rationale; identical here, just walking `DeclaredType` instead of
/// `TypeAnnotation`.
pub(in crate::semantic_analysis) fn resolve_declared_type_with_alias_deps(
    dt: &DeclaredType,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    ctx: TypeStringContext,
) -> (InferredType, Vec<EcoString>) {
    resolve_declared_type_in_with_alias_deps(
        dt,
        subst,
        protocol_registry,
        alias_registry,
        ctx,
        None,
    )
}

/// [`resolve_declared_type_with_alias_deps`] with the class hierarchy in scope
/// (the alias-recording counterpart of [`resolve_declared_type_in`]). The
/// boundary function of ADR 0161 (`assignability::resolve_declared_boundary`)
/// is its one caller.
pub(in crate::semantic_analysis) fn resolve_declared_type_in_with_alias_deps(
    dt: &DeclaredType,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    ctx: TypeStringContext,
    hierarchy: Option<&ClassHierarchy>,
) -> (InferredType, Vec<EcoString>) {
    let mut walk = Resolver::new(subst, protocol_registry, alias_registry, ctx, hierarchy);
    let resolved = walk.resolve(dt);
    let mut touched: Vec<EcoString> = walk
        .memo
        .into_keys()
        .chain(walk.instance_memo.into_values().map(|(name, _)| name))
        .chain(walk.closure_deps)
        .collect();
    touched.sort();
    touched.dedup();
    (resolved, touched)
}

/// Bundles a resolution call's alias state — [`AliasRegistry`] (ADR 0108)
/// and the accumulating `referenced_aliases` dependency set (ADR 0108
/// hot-reload re-check trigger) — as one value.
///
/// The dependency set is an interior-mutable [`AliasDeps`] held by shared
/// reference, so a context records through `&self` and several can coexist.
/// `TypeChecker::resolution_context` builds one over the checker's own fields;
/// a pass outside the checker (sendability tiering, nil admission, alias
/// tooling) builds one over an [`AliasDeps`] of its own and hands the recorded
/// set back through its result (BT-6367). [`Self::resolve_type_annotation`]
/// and [`Self::resolve_declared_type`] resolve and record in one call, so no
/// resolution here can expand an alias and forget to report it. Code that
/// only ever needs `alias_registry` and never tracks dependencies keeps
/// passing `Option<&AliasRegistry>` to the plain `resolve_type_annotation*`
/// entry points.
pub(in crate::semantic_analysis) struct ResolutionContext<'a> {
    alias_registry: Option<&'a AliasRegistry>,
    referenced_aliases: &'a AliasDeps,
    /// The class hierarchy, so a bare single-capital name is a type variable
    /// only when no class has that name (BT-6314). `None` decides by shape.
    hierarchy: Option<&'a ClassHierarchy>,
    /// The checker's protocols, for the judgements made over what this context
    /// resolved (BT-7116). `None` for a pass outside the checker, which makes
    /// none.
    protocols: Option<&'a ProtocolRegistry>,
    /// The unfold memo the judgements made over what this context resolved
    /// share (ADR 0164 §4): the checker's own, or a fresh one for a pass
    /// outside the checker.
    unfold: std::rc::Rc<super::type_context::UnfoldMemo>,
}

/// The accumulating `referenced_aliases` set (ADR 0108 hot-reload re-check
/// trigger): every alias a module's checking touched.
///
/// Interior-mutable so that a resolution which only holds `&self` (a
/// narrowing query, a return-type lookup) records its dependencies like any
/// other, instead of resolving through a path that cannot record (BT-6330).
#[derive(Debug, Default)]
pub(in crate::semantic_analysis) struct AliasDeps(
    std::cell::RefCell<std::collections::HashSet<EcoString>>,
);

impl AliasDeps {
    /// Records `names` as referenced.
    pub(in crate::semantic_analysis) fn extend(&self, names: impl IntoIterator<Item = EcoString>) {
        self.0.borrow_mut().extend(names);
    }

    /// Records one name as referenced.
    pub(in crate::semantic_analysis) fn insert(&self, name: EcoString) {
        self.0.borrow_mut().insert(name);
    }

    /// Takes the recorded set, leaving the accumulator empty.
    pub(in crate::semantic_analysis) fn take(&self) -> std::collections::HashSet<EcoString> {
        std::mem::take(&mut *self.0.borrow_mut())
    }

    /// A copy of the recorded set.
    #[cfg(test)]
    pub(in crate::semantic_analysis) fn snapshot(&self) -> std::collections::HashSet<EcoString> {
        self.0.borrow().clone()
    }
}

impl<'a> ResolutionContext<'a> {
    /// Constructs a context over a registry, a hierarchy and the dependency
    /// set to record into. Inside the checker, reach this through
    /// `TypeChecker::resolution_context`; a pass outside the checker builds
    /// one over its own [`AliasDeps`] and carries that set out through its
    /// result (BT-6367).
    pub(in crate::semantic_analysis) fn new(
        alias_registry: Option<&'a AliasRegistry>,
        referenced_aliases: &'a AliasDeps,
        hierarchy: Option<&'a ClassHierarchy>,
    ) -> Self {
        Self {
            alias_registry,
            referenced_aliases,
            hierarchy,
            protocols: None,
            unfold: std::rc::Rc::default(),
        }
    }

    /// This context with what the checker's judgements read besides the alias
    /// table: its protocols, and its unfold memo `unfold`, which is shared.
    pub(in crate::semantic_analysis) fn with_checker_state(
        mut self,
        protocols: Option<&'a ProtocolRegistry>,
        unfold: std::rc::Rc<super::type_context::UnfoldMemo>,
    ) -> Self {
        self.protocols = protocols;
        self.unfold = unfold;
        self
    }

    /// The context of a judgement over what this context resolved: its alias
    /// table, protocols and unfold memo, with `hierarchy` (ADR 0164 §4).
    pub(in crate::semantic_analysis) fn cx<'b>(
        &'b self,
        hierarchy: &'b ClassHierarchy,
    ) -> TypeCx<'b> {
        self.judgement_cx(Some(hierarchy))
    }

    /// [`Self::cx`] without a hierarchy, for the algebra steps that read none.
    pub(in crate::semantic_analysis) fn structural_cx(&self) -> TypeCx<'_> {
        self.judgement_cx(None)
    }

    fn judgement_cx<'b>(&'b self, hierarchy: Option<&'b ClassHierarchy>) -> TypeCx<'b> {
        TypeCx::with(
            hierarchy,
            self.protocols,
            self.alias_registry,
            std::rc::Rc::clone(&self.unfold),
        )
    }

    /// [`resolve_type_annotation`], recording every alias name touched into
    /// this context's `referenced_aliases` — the single-call replacement for
    /// calling [`resolve_type_annotation_with_alias_deps`] and then manually
    /// extending `self.referenced_aliases` with its returned `Vec`.
    pub(in crate::semantic_analysis) fn resolve_type_annotation(
        &self,
        ann: &TypeAnnotation,
        subst: &SubstitutionMap,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> InferredType {
        let (ty, deps) = resolve_type_annotation_with_alias_deps_in(
            ann,
            subst,
            protocol_registry,
            self.alias_registry,
            self.hierarchy,
        );
        self.referenced_aliases.extend(deps);
        ty
    }

    /// Resolves a [`DeclaredType`] (a field's, a method's return type, a
    /// superclass type argument), recording every alias name touched.
    ///
    /// The one resolving entry point for declared types inside the checker
    /// (BT-6330): there is no variant that expands an alias and forgets to
    /// record it.
    pub(in crate::semantic_analysis) fn resolve_declared_type(
        &self,
        dt: &DeclaredType,
        subst: &SubstitutionMap,
        protocol_registry: Option<&ProtocolRegistry>,
        ctx: TypeStringContext,
    ) -> InferredType {
        let (ty, deps) = resolve_declared_type_in_with_alias_deps(
            dt,
            subst,
            protocol_registry,
            self.alias_registry,
            ctx,
            self.hierarchy,
        );
        self.referenced_aliases.extend(deps);
        ty
    }
}

/// Resolve a [`DeclaredType`] into a fully-parameterised [`InferredType`]
/// — the canonical, span-free recursion that
/// [`resolve_type_annotation`] delegates to (via `DeclaredType::from`)
/// and that a future caller may drive directly from a stored
/// `MethodInfo::return_type` / `param_types` string (via
/// [`DeclaredType::parse`](crate::semantic_analysis::class_hierarchy::DeclaredType::parse))
/// without re-parsing through the AST at all.
///
/// Behaviour is the [`TypeAnnotation`]-based resolver's, verbatim, per
/// variant — see [`resolve_type_annotation`]'s doc for the full per-variant
/// rundown (`Simple`, `Generic`, `Union`, `Difference`,
/// `Intersection`, `SelfType`, `SelfClass`, `ClassOf`, `Singleton`) — plus
/// the [`TypeStringContext`] provenance rules: in
/// [`TypeStringContext::Substitution`], an
/// unresolved bare single-letter type-param name collapses to `Dynamic`
/// (checked only for a bare `Simple` node — a `Generic` base is
/// never a type param) and constructed types are stamped `Substituted`
/// provenance instead of `Declared`.
///
/// **Span degradation.** `DeclaredType` carries no source location, so every
/// provenance this resolver stamps uses [`Span::default()`] rather than a
/// real span — unlike the annotation-based recursion this replaces, which
/// stamped each node's own span. This mirrors the deleted
/// `resolve_type_string`'s own convention (it only ever had
/// `Span::default()` to work with, being string-based) and is behaviourally
/// inert: [`InferredType`]'s `PartialEq`
/// ignores provenance entirely, and the one production reader of a
/// `TypeProvenance`'s payload (`check_impossible_class_comparison`'s
/// `Inferred`-only gate) matches on the *variant*, never the span value.
///
/// [`resolve_type_annotation`]: self::resolve_type_annotation
///
/// **Test-only (BT-6330).** This form takes an alias registry but records
/// nothing, so a production call site that used it could expand an alias
/// without the dependency reaching `referenced_aliases` (ADR 0108's
/// hot-reload re-check trigger). Production code resolves through
/// [`ResolutionContext::resolve_declared_type`] (built by
/// `TypeChecker::resolution_context` inside the checker, or over a pass's own
/// [`AliasDeps`] outside it) or, where no alias registry can exist,
/// [`resolve_declared_type_without_aliases`].
#[cfg(test)]
pub(in crate::semantic_analysis) fn resolve_declared_type(
    dt: &DeclaredType,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    ctx: TypeStringContext,
) -> InferredType {
    resolve_declared_type_in(dt, subst, protocol_registry, alias_registry, ctx, None)
}

/// [`resolve_declared_type`] with the class hierarchy in scope (BT-4245).
///
/// In [`TypeStringContext::Substitution`] an unbound bare single-letter name
/// collapses to `Dynamic` only when it is a type-variable placeholder per
/// [`names_type_var`] — i.e. *not* a real class. A user
/// `Object subclass: E` therefore resolves to `Known(E)` instead of silently
/// degrading to `Dynamic`. Every substituting production call site must use
/// this entry point; plain [`resolve_declared_type`] (no hierarchy) falls
/// back to the shape-only check.
///
/// **Private (BT-6330).** It takes an alias registry and records nothing, so
/// it stays inside this module: the plain `resolve_type_annotation*` entry
/// points (for passes with no `referenced_aliases` accumulator) and the
/// tracking resolvers below build on it. Every other caller goes through
/// [`resolve_declared_type_in_with_alias_deps`] or
/// [`resolve_declared_type_without_aliases`].
fn resolve_declared_type_in(
    dt: &DeclaredType,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    alias_registry: Option<&AliasRegistry>,
    ctx: TypeStringContext,
    hierarchy: Option<&ClassHierarchy>,
) -> InferredType {
    Resolver::new(subst, protocol_registry, alias_registry, ctx, hierarchy).resolve(dt)
}

/// The declared right-hand side of the alias `info`, resolved through the
/// ordinary resolver with `aliases` (ADR 0164 §4): what unfolding a recursive
/// alias reference without arguments answers. References in the body to
/// recursive aliases come back as lazy `AliasRef`s, so this resolves one
/// level. Records nothing: the reference being unfolded already recorded its
/// whole reference closure when it was resolved.
pub(super) fn resolve_alias_body(
    info: &AliasInfo,
    aliases: &AliasRegistry,
    protocols: Option<&ProtocolRegistry>,
    hierarchy: Option<&ClassHierarchy>,
) -> InferredType {
    resolve_declared_type_in(
        &info.declared_body(),
        &SubstitutionMap::new(),
        protocols,
        Some(aliases),
        TypeStringContext::Declared,
        hierarchy,
    )
}

/// [`resolve_declared_type_in`] for a call site that has no alias registry
/// at all, so there is no alias to expand and no dependency to record.
///
/// The signature has no alias parameter on purpose: a site that can see an
/// alias registry cannot reach for this by mistake and skip the recording
/// (BT-6330).
pub(in crate::semantic_analysis) fn resolve_declared_type_without_aliases(
    dt: &DeclaredType,
    subst: &SubstitutionMap,
    protocol_registry: Option<&ProtocolRegistry>,
    ctx: TypeStringContext,
    hierarchy: Option<&ClassHierarchy>,
) -> InferredType {
    resolve_declared_type_in(dt, subst, protocol_registry, None, ctx, hierarchy)
}

/// The state one resolution threads through its recursion: the substitution, the
/// registries, the type-string context and hierarchy (all fixed for the whole
/// resolution), and the alias expansion stack and per-call alias memo that grow
/// as it descends. [`Self::resolve`] is the one recursion every resolver entry
/// point goes through.
struct Resolver<'a> {
    subst: &'a SubstitutionMap,
    protocol_registry: Option<&'a ProtocolRegistry>,
    alias_registry: Option<&'a AliasRegistry>,
    ctx: TypeStringContext,
    hierarchy: Option<&'a ClassHierarchy>,
    expanding: Vec<EcoString>,
    memo: HashMap<EcoString, InferredType>,
    /// Parametric alias instantiations already resolved in this call, keyed
    /// by the reference as written (`Option(Integer)`), with the alias name
    /// for dependency recording (ADR 0164 §5). Kept apart from `memo`, whose
    /// keys are alias names.
    instance_memo: HashMap<EcoString, (EcoString, InferredType)>,
    /// The reference closures of the recursive aliases resolved to a lazy
    /// `AliasRef` in this call (ADR 0164 §7): an annotation that resolves to,
    /// or through, one depends on its whole closure, not only on the names
    /// its resolution happened to expand.
    closure_deps: Vec<EcoString>,
}

impl<'a> Resolver<'a> {
    fn new(
        subst: &'a SubstitutionMap,
        protocol_registry: Option<&'a ProtocolRegistry>,
        alias_registry: Option<&'a AliasRegistry>,
        ctx: TypeStringContext,
        hierarchy: Option<&'a ClassHierarchy>,
    ) -> Self {
        Self {
            subst,
            protocol_registry,
            alias_registry,
            ctx,
            hierarchy,
            expanding: Vec::new(),
            memo: HashMap::new(),
            instance_memo: HashMap::new(),
            closure_deps: Vec::new(),
        }
    }
}

impl Resolver<'_> {
    /// `info` instantiated with `args` (ADR 0164 §5): the arguments are
    /// resolved first, so an alias an argument names is recorded as a
    /// dependency even when its parameter is unused, then substituted
    /// (simultaneously, [`AliasInfo::instantiate`]) into the declared body,
    /// which is resolved. The result is tagged `Aliased` with the
    /// instantiation's display name, `Option(Integer)`. `dt` (the reference as
    /// written) keys `instance_memo`: every name in it resolves the same way
    /// for the whole call.
    fn resolve_alias_instance(
        &mut self,
        info: &AliasInfo,
        dt: &DeclaredType,
        args: &[DeclaredType],
    ) -> InferredType {
        let key = EcoString::from(dt.to_string());
        if let Some((_, cached)) = self.instance_memo.get(&key) {
            return cached.clone();
        }
        let resolved_args: Vec<InferredType> = args.iter().map(|a| self.resolve(a)).collect();
        if self.expanding.contains(&info.name) {
            // As for a bare reference: a cycle that slipped past
            // declaration-time checking resolves to `Dynamic`, never a hang.
            return InferredType::Dynamic(DynamicReason::Unknown);
        }
        let arg_names: Vec<String> = (0..info.params.len())
            .map(|i| {
                resolved_args.get(i).map_or_else(
                    || "Dynamic".to_string(),
                    |a| a.display_as_alias_argument().to_string(),
                )
            })
            .collect();
        let display = eco_format!("{}({})", info.name, arg_names.join(", "));
        self.expanding.push(info.name.clone());
        let resolved = self.resolve(&info.instantiate(args));
        self.expanding.pop();
        let resolved = resolved.tag_alias_expansion(display, Span::default());
        self.instance_memo
            .insert(key, (info.name.clone(), resolved.clone()));
        resolved
    }

    /// The actual resolution recursion, guarded by `expanding` — the stack of
    /// alias names currently being expanded on the current path — and cached by
    /// `memo` — every alias name already *fully* resolved earlier in this same
    /// top-level call.
    ///
    /// Cycle detection *itself* (rejecting a cyclic alias at declaration time,
    /// e.g. `type A = B`, `type B = A`) lives in
    /// [`AliasRegistry::register_module`](crate::semantic_analysis::alias_registry::AliasRegistry::register_module)
    /// and
    /// [`AliasRegistry::redefine_alias`](crate::semantic_analysis::alias_registry::AliasRegistry::redefine_alias)
    /// But eager expansion means a cycle that slips past
    /// declaration-time checking (a live redefinition landing outside the
    /// `redefine_alias` path, or any other gap) would otherwise recurse forever
    /// the first time it's *referenced* — this guard is the "expansion itself
    /// carries a visited-set guard so a cycle that slips through is a
    /// diagnostic, never a hang" promise from that same ADR section, satisfied
    /// here defensively: a name already being expanded on this path resolves to
    /// `Dynamic` instead of recursing again.
    ///
    /// `memo` exists for a different reason: without it, a *legal, acyclic*
    /// chain of aliases that each reference the previous one twice —
    /// `type L1 = L0 | L0`, `type L2 = L1 | L1`, …, `type Ln = L(n-1) | L(n-1)`
    /// — re-expands `L(n-1)` from scratch on both sides of every `|`, doubling
    /// the work at each level (`O(2ⁿ)` total). `expanding` (a path stack) does
    /// not prevent this — it only rejects a name that is an *ancestor* of
    /// itself, and `L(n-1)`'s two references here are siblings, not nested.
    /// Since resolution is a pure function of `(declared_type, subst,
    /// alias_registry, ctx, hierarchy)` and none changes across a single top-level
    /// [`resolve_declared_type`] call (every recursive call below threads them
    /// unchanged), caching by alias name alone is sound *within* one call: the
    /// first full resolution of a name is reused verbatim for every subsequent
    /// reference, turning the exponential re-walk into one resolution per
    /// distinct alias name.
    ///
    /// Alias expansion threads `subst`, `protocol_registry`, `alias_registry`,
    /// and `ctx` through unchanged into the recursive call on the alias's own
    /// (converted) declared body — the same threading
    /// `resolve_type_annotation_inner` uses, so no call site can diverge
    /// (e.g. resetting to an empty `SubstitutionMap`, dropping
    /// `protocol_registry`, or always resolving through the `Declared`-context
    /// AST path) — every call site resolves through this one recursion.
    #[allow(clippy::too_many_lines)] // one match arm per DeclaredType variant — see resolve_declared_type's doc
    fn resolve(&mut self, dt: &DeclaredType) -> InferredType {
        // ADR 0164 §5: a parametric alias applied to arguments
        // (`Option(Integer)`) is an instantiation of the alias, never a
        // nominal class named after it.
        if let DeclaredType::Generic { base, parameters } = dt
            && let Some(registry) = self.alias_registry
            && let Some(info) = registry.get(base).filter(|info| info.is_parametric())
        {
            return self.resolve_alias_instance(info, dt, parameters);
        }
        match dt {
            DeclaredType::Simple(name) => {
                if WellKnownClass::from_str(name) == Some(WellKnownClass::Never) {
                    return InferredType::Never;
                }
                // `Dynamic` must resolve to the real `InferredType::
                // Dynamic` variant, not a `Known{class_name: "Dynamic"}` pseudo-
                // class — otherwise every check written against the `Dynamic`
                // variant (dead-code analysis like `isKindOf:`'s "can never be
                // true" hint, `merge_method_local_binding`'s "Known survives
                // Dynamic" rule, etc.) silently fails to recognise it, since
                // `matches!(ty, InferredType::Dynamic(_))` never matches a
                // disguised `Known`. This matters most as a *nested* type arg
                // (e.g. `Result(Dynamic, Error)`) — a bare, unparameterized
                // `Result` never hits this path at all (no type args to resolve),
                // which is why the bug was invisible until a param was partially
                // parameterized.
                //
                // An FFI spec's `any()`/`term()` return type ("Dynamic"
                // in the wire vocabulary) is not the same *reason* as a
                // user-written `:: Dynamic` — `DynamicSpec` "loses" to a concrete
                // binding observed elsewhere during merge, where `ExplicitDynamic`
                // is authoritative (see `DynamicReason::ExplicitDynamic`'s doc).
                // Folding `native_types::map_type_name` onto this resolver must
                // not collapse that distinction, so `Extracted` context keeps the
                // FFI-specific reason; every other context keeps the pre-existing
                // `ExplicitDynamic`.
                if WellKnownClass::from_str(name) == Some(WellKnownClass::Dynamic) {
                    let reason = if self.ctx == TypeStringContext::Extracted {
                        DynamicReason::DynamicSpec
                    } else {
                        DynamicReason::ExplicitDynamic
                    };
                    return InferredType::Dynamic(reason);
                }
                // Method-local / class-level type-parameter substitution wins over
                // keyword resolution, because `T`, `E`, `R` would otherwise flow
                // through as ordinary class names.
                if let Some(resolved) = self.subst.get(name) {
                    return resolved.clone();
                }
                // An unresolved bare type param (single
                // uppercase letter) collapses to Dynamic in substitution contexts
                // only, so downstream sends don't get false DNU warnings. The
                // `Declared`-context callers (`resolve_type_annotation`'s
                // wrapper) never hit this — an unmapped bare param there passes
                // through as a nominal class name.
                if self.ctx == TypeStringContext::Substitution
                    && names_type_var(name, self.hierarchy)
                {
                    return InferredType::Dynamic(DynamicReason::Unknown);
                }
                // ADR 0108: alias table comes next in the resolution
                // order (`subst` → alias table → nominal class). A reference to
                // an alias name expands eagerly to its declared annotation,
                // recursively resolved through this same function so a chain of
                // aliases (`type B = A | #z`, `type A = #x | #y`) resolves all
                // the way down to a plain structural `InferredType`.
                if let Some(registry) = self.alias_registry
                    && let Some(alias_info) = registry.get(name)
                {
                    // See `Resolver::resolve`'s doc: a name
                    // already fully resolved earlier in this call is reused
                    // verbatim, avoiding the exponential re-walk a chain of
                    // doubling aliases would otherwise trigger.
                    if let Some(cached) = self.memo.get(name) {
                        return cached.clone();
                    }
                    // ADR 0164 §2: a reference to an accepted recursive alias
                    // is a lazy named reference, unfolded on demand by the
                    // judgements (`TypeCx::unfold`), never here.
                    if let Some(closure) = registry.lazy_reference(name)
                        && let Some(decl) = registry.decl(name)
                    {
                        self.closure_deps.extend(closure);
                        let reference = InferredType::AliasRef {
                            name: name.clone(),
                            args: Vec::new(),
                            decl,
                            provenance: declared_type_provenance(self.ctx),
                        };
                        self.memo.insert(name.clone(), reference.clone());
                        return reference;
                    }
                    if self.expanding.contains(name) {
                        // A cycle slipped through declaration-time checking
                        // (e.g. a live redefinition that bypassed
                        // `AliasRegistry::redefine_alias`) — never hang. See
                        // `Resolver::resolve`'s doc.
                        return InferredType::Dynamic(DynamicReason::Unknown);
                    }
                    self.expanding.push(name.clone());
                    let alias_declared = alias_info.declared_body();
                    let resolved = self.resolve(&alias_declared);
                    self.expanding.pop();
                    // ADR 0108: tag the *exact* value just produced
                    // with the alias name for display — see `InferredType::
                    // tag_alias_expansion`'s doc. This is the single
                    // construction point for `TypeProvenance::Aliased`, so
                    // every hover/diagnostic use of this resolved type can
                    // render `RestartStrategy (#temporary | …)` instead of
                    // the bare expansion. Tagged *before* memoizing so a
                    // later reference to the same alias reuses the tagged
                    // value verbatim (see the `memo.get` early-return above).
                    // Span degradation: `Span::default()` — see
                    // `resolve_declared_type`'s doc.
                    let resolved = resolved.tag_alias_expansion(name.clone(), Span::default());
                    self.memo.insert(name.clone(), resolved.clone());
                    return resolved;
                }
                // The one place a bare single-capital name becomes a type
                // variable (BT-6314): every later rule matches the variant.
                if names_type_var(name, self.hierarchy) {
                    return InferredType::TypeVar {
                        name: name.clone(),
                        provenance: declared_type_provenance(self.ctx),
                    };
                }
                let resolved_name = resolve_type_keyword(name);
                InferredType::Known {
                    class_name: resolved_name,
                    type_args: vec![],
                    provenance: declared_type_provenance(self.ctx),
                }
            }
            DeclaredType::Generic { base, parameters } => {
                let type_args: Vec<InferredType> =
                    parameters.iter().map(|p| self.resolve(p)).collect();
                InferredType::Known {
                    class_name: base.clone(),
                    type_args,
                    provenance: declared_type_provenance(self.ctx),
                }
            }
            DeclaredType::Union(types) => {
                let members: Vec<InferredType> = types.iter().map(|t| self.resolve(t)).collect();
                let unioned = InferredType::union_of(&members);
                if self.ctx == TypeStringContext::Substitution {
                    stamp_substituted_provenance(unioned)
                } else {
                    unioned
                }
            }
            DeclaredType::Difference { base, excluded } => {
                // ADR 0102 §1: `base \ excluded` resolves through the shared
                // `difference` set operation. Reducible cases normalise —
                // e.g. an excluded member that drops a union member, or `T \ T`
                // collapsing to `Never`.
                let base_ty = self.resolve(base);
                let excluded_ty = self.resolve(excluded);
                InferredType::difference(
                    &base_ty,
                    &excluded_ty,
                    declared_type_provenance(self.ctx),
                    &TypeCx::for_resolution(self.protocol_registry, self.alias_registry),
                )
            }
            DeclaredType::Intersection { left, right } => {
                // ADR 0102 §1/§3: `left & right` resolves through the
                // shared `intersect` set operation. `intersect` gets `None` for its
                // hierarchy (only the bare-name placeholder check uses it); `protocol_registry` is passed
                // through so class ∩ protocol resolves to the stored
                // `Intersection` instead of falling through to `Never`.
                let left_ty = self.resolve(left);
                let right_ty = self.resolve(right);
                InferredType::intersect(
                    &left_ty,
                    &right_ty,
                    declared_type_provenance(self.ctx),
                    &TypeCx::for_resolution(self.protocol_registry, self.alias_registry),
                )
            }
            DeclaredType::ClassOf(class_name)
                if self
                    .protocol_registry
                    .is_some_and(|r| r.has_protocol(class_name)) =>
            {
                // ADR 0144: `<Protocol> class` is the class object of *any* class
                // conforming to the protocol — not the metatype of the protocol
                // object (that value is typed `:: Protocol`). Protocols and
                // classes share one namespace (a collision is a compile error),
                // so a registered protocol name is never also a class here.
                InferredType::ProtocolMeta {
                    protocol_name: class_name.clone(),
                    provenance: declared_type_provenance(self.ctx),
                }
            }
            DeclaredType::ClassOf(class_name) => {
                // ADR 0083: `<ClassName> class` is the metatype of the named class.
                // The name is carried directly in the annotation, so resolve it to a
                // dedicated `Meta` here (no enclosing-class context needed). A
                // metatype value still satisfies `:: Class` / `:: Behaviour`
                // parameters via the tower subtyping in `validation/`.
                InferredType::Meta {
                    class_name: class_name.clone(),
                    provenance: declared_type_provenance(self.ctx),
                }
            }
            DeclaredType::SelfClass => {
                // ADR 0083: `Self class` is the metatype of the *enclosing* class.
                // That class isn't known to the free-function resolver, so callers
                // that have the receiver class thread it through `subst` under the
                // reserved `Self` key (see `build_self_subst`). Without it, fall
                // back to `Dynamic` so existing patterns keep working.
                if let Some(InferredType::Known { class_name, .. }) = self.subst.get("Self") {
                    return InferredType::Meta {
                        class_name: class_name.clone(),
                        provenance: declared_type_provenance(self.ctx),
                    };
                }
                InferredType::Dynamic(DynamicReason::SelfUnresolved)
            }
            DeclaredType::SelfType => {
                // `Self` needs the static receiver class. A caller that knows it
                // threads it under the reserved `Self` subst key — mirroring
                // `SelfClass` above — so a *nested* `Self` inside a
                // generic/union return type (`Result(Self, Error)`)
                // resolves to the full receiver type (with type args)
                // instead of losing it. A bare top-level `Self` is still handled
                // at the call site directly (see `resolve_type_annotation`'s
                // doc), so this fallback only matters for the nested case.
                // Without a threaded binding, falls back to `Dynamic` — the
                // behaviour for every caller that never threads one.
                //
                // Provenance: unlike the `SelfClass` arm above (which constructs
                // a fresh `Meta` and stamps `declared_type_provenance(ctx)`),
                // this arm returns the bound receiver type *verbatim*, keeping
                // whatever provenance the caller's receiver carried (typically
                // `Inferred`). That's deliberate: the substituted `Self` IS the
                // receiver's type, not a type this annotation constructed, and
                // re-stamping it `Substituted` would erase where it came from —
                // e.g. flow-sensitive narrowing keyed on inferred provenance.
                // Pinned by `substitute_self_in_union_uses_full_receiver_type`
                // (inference.rs), which asserts the receiver's exact
                // `InferredType` (provenance included) survives substitution.
                if let Some(self_ty) = self.subst.get("Self") {
                    return self_ty.clone();
                }
                InferredType::Dynamic(DynamicReason::SelfUnresolved)
            }
            // `Self(…)` needs the declaring class and the receiver, which
            // only the send path has (`resolve_declared_return`). Anywhere
            // else it is unresolved, like a `Self` with no threaded binding.
            DeclaredType::SelfApplied(_) => InferredType::Dynamic(DynamicReason::SelfUnresolved),
            DeclaredType::Singleton(name) => InferredType::Singleton {
                name: name.clone(),
                provenance: declared_type_provenance(self.ctx),
            },
            DeclaredType::Shape { fields, open } => {
                // ADR 0147: a shape resolves field by field through this same
                // recursion, so nested shapes, generic arguments, aliases and
                // type parameters in value position all resolve exactly as they
                // do anywhere else.
                let fields = fields
                    .iter()
                    .map(|f| ShapeFieldType {
                        key: f.key.clone(),
                        value: self.resolve(&f.value),
                        optional: f.optional,
                    })
                    .collect();
                InferredType::Shape {
                    fields,
                    open: *open,
                    provenance: declared_type_provenance(self.ctx),
                }
            }
        }
    }
}

/// `Declared`, `Substituted`, or `Extracted` provenance, chosen by `ctx` — the
/// `DeclaredType` recursion's single construction point for "this was a
/// constructed nominal / generic / metatype / set-op result", including the
/// `Extracted` arm for the folded-in FFI path.
fn declared_type_provenance(ctx: TypeStringContext) -> TypeProvenance {
    match ctx {
        TypeStringContext::Substitution => TypeProvenance::Substituted(Span::default()),
        TypeStringContext::Extracted => TypeProvenance::Extracted,
        TypeStringContext::Declared => TypeProvenance::Declared(Span::default()),
    }
}

/// Re-stamp `Substituted` provenance on a substitution-context union/false-or
/// result. `union_of` derives provenance from the members, and a plain
/// nominal member never wins, so a substituted `V | Nil` would otherwise
/// read as `Inferred`; `Aliased` results keep their tag (re-stamping would
/// lose the alias display name); `Dynamic` and `Never` results carry no
/// provenance and pass through unchanged.
fn stamp_substituted_provenance(mut ty: InferredType) -> InferredType {
    match &mut ty {
        InferredType::Known { provenance, .. }
        | InferredType::TypeVar { provenance, .. }
        | InferredType::Singleton { provenance, .. }
        | InferredType::Union { provenance, .. }
        | InferredType::Meta { provenance, .. }
        | InferredType::ProtocolMeta { provenance, .. }
        | InferredType::Negation { provenance, .. }
        | InferredType::Intersection { provenance, .. }
            if !matches!(provenance, TypeProvenance::Aliased { .. }) =>
        {
            *provenance = TypeProvenance::Substituted(Span::default());
        }
        _ => {}
    }
    ty
}

/// Build an [`InferredType`] for a method receiver from a class definition.
///
/// For a generic class `Logger(T, E)`, returns
/// `Known("Logger", [Known("T", []), Known("E", [])])` — symbolic placeholders
/// that thread the class's type parameters so that substitution can later map
/// them to concrete bindings.
///
/// For a non-generic class `Counter`, returns `Known("Counter", [])`.
///
/// For an unknown class (not in the hierarchy), falls back to
/// `Known(class_name, [])` so callers still see a `Known` type and existing
/// receiver checks do not regress.
///
/// Used by the `self`/`super`/`Self class` receiver-synthesis sites so that
/// `T` / `E` bindings flow correctly through [`build_substitution_map`] when a
/// method on a generic class calls another method on the same receiver.
///
/// [`build_substitution_map`]: super::TypeChecker::build_substitution_map
pub(in crate::semantic_analysis) fn receiver_type_for_class(
    class_name: &EcoString,
    hierarchy: &ClassHierarchy,
) -> InferredType {
    let type_args: Vec<InferredType> = hierarchy
        .get_class(class_name)
        .map(|info| {
            info.type_params
                .iter()
                .map(|param| InferredType::TypeVar {
                    name: param.clone(),
                    provenance: TypeProvenance::Inferred(crate::source_analysis::Span::default()),
                })
                .collect()
        })
        .unwrap_or_default();

    InferredType::Known {
        class_name: class_name.clone(),
        type_args,
        provenance: TypeProvenance::Inferred(crate::source_analysis::Span::default()),
    }
}

/// Build the [`InferredType`] for a `super` expression's receiver, threading
/// the child class's type-arg bindings into the parent class's type-param
/// positions.
///
/// Walks the child's `superclass_type_args` (the `Sub(R) extends Base(R)` /
/// `IntBase extends Base(Integer)` mapping) and resolves each entry against
/// the child's symbolic / concrete type args:
///
/// * [`SuperclassTypeArg::ParamRef`] — looks up the child's type arg at the
///   given index, so `Sub(R) extends Base(R)` makes `super`'s receiver
///   `Known("Base", [Known("R")])` (Sub's R, not Base's symbolic E).
/// * [`SuperclassTypeArg::Concrete`] — substitutes a fixed type, so
///   `IntBase extends Base(Integer)` makes `super`'s receiver
///   `Known("Base", [Known("Integer")])`.
///
/// When the child has no `superclass_type_args` (no `extends Base(...)`
/// annotation), falls back to [`receiver_type_for_class`] which emits the
/// parent's symbolic type-param placeholders.
///
/// [`SuperclassTypeArg::ParamRef`]: crate::semantic_analysis::class_hierarchy::SuperclassTypeArg::ParamRef
/// [`SuperclassTypeArg::Concrete`]: crate::semantic_analysis::class_hierarchy::SuperclassTypeArg::Concrete
///
/// `aliases` (ADR 0108 follow-up) is threaded through to the `Concrete` arm
/// below so an alias-typed `extends Base(SomeAlias)` type argument expands to
/// its declared type instead of staying an opaque nominal class, and the alias
/// is recorded in `referenced_aliases` (BT-6330). A context with no registry
/// leaves such a type argument an opaque nominal class.
pub(in crate::semantic_analysis) fn super_receiver_type(
    child_class: &EcoString,
    child_type_args: &[InferredType],
    parent_class: &EcoString,
    hierarchy: &ClassHierarchy,
    aliases: &ResolutionContext<'_>,
) -> InferredType {
    use crate::semantic_analysis::class_hierarchy::SuperclassTypeArg;

    let Some(child_info) = hierarchy.get_class(child_class) else {
        return receiver_type_for_class(parent_class, hierarchy);
    };

    if child_info.superclass_type_args.is_empty() {
        return receiver_type_for_class(parent_class, hierarchy);
    }

    let parent_type_args: Vec<InferredType> = child_info
        .superclass_type_args
        .iter()
        .map(|sta| match sta {
            SuperclassTypeArg::ParamRef { param_index } => child_type_args
                .get(*param_index)
                .cloned()
                .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown)),
            // Copilot on PR #2064: resolve the structured declared type so
            // concrete generics (`List(Integer)`), unions (`Integer | Nil`),
            // and `Nil` keyword aliases canonicalise correctly instead of
            // becoming an opaque `Known("List(Integer)")`.
            SuperclassTypeArg::Concrete { declared } => aliases.resolve_declared_type(
                declared,
                &SubstitutionMap::new(),
                None,
                TypeStringContext::Declared,
            ),
        })
        .collect();

    InferredType::Known {
        class_name: parent_class.clone(),
        type_args: parent_type_args,
        provenance: TypeProvenance::Inferred(crate::source_analysis::Span::default()),
    }
}

/// Resolves the bare declared name `name` (one `Simple` node) with the
/// hierarchy in scope: an [`InferredType::TypeVar`] for a type variable, a
/// `Known` class otherwise. For a consumer that holds a name from a
/// [`DeclaredType`] rather than a resolved type and must decide whether it
/// is a type variable — it asks the resolver, once, and matches the variant.
pub(in crate::semantic_analysis) fn resolve_bare_declared_name(
    name: &str,
    hierarchy: &ClassHierarchy,
) -> InferredType {
    resolve_declared_type_without_aliases(
        &DeclaredType::Simple(name.into()),
        &SubstitutionMap::new(),
        None,
        TypeStringContext::Declared,
        Some(hierarchy),
    )
}

/// `true` when the bare name `name` denotes a type variable (`E`, `T`, `V`):
/// shaped like a class type parameter ([`is_generic_type_param`]) and, when a
/// hierarchy is in scope, not a real class — a user `Object subclass: E` is a
/// class, judged nominally. Called by the resolver, once per name, and by the
/// block-parameter alias expansion (`TypeChecker::expand_declared_aliases`,
/// BT-6371), which must agree with the resolver on what a type variable is:
/// substitution outranks the alias table. No other rule asks it again
/// (ADR 0161, BT-6314).
pub(in crate::semantic_analysis::type_checker) fn names_type_var(
    name: &str,
    hierarchy: Option<&ClassHierarchy>,
) -> bool {
    is_generic_type_param(name) && hierarchy.is_none_or(|h| !h.has_class(name))
}

/// Resolve type-position keywords to their class names.
///
/// - `nil` / `Nil` → `UndefinedObject`
/// - `false` → `False`
/// - `true` → `True`
/// - Everything else passes through unchanged.
///
/// Both lowercase (`nil`) and capitalised (`Nil`) spellings map to
/// `UndefinedObject` so that `Integer | Nil` type annotations narrow
/// consistently under `isNil` guards.
fn resolve_type_keyword(name: &EcoString) -> EcoString {
    type_keyword_class(name.as_str()).map_or_else(|| name.clone(), EcoString::from)
}

/// The class a type-position keyword (`nil`, `Nil`, `true`, `false`) names,
/// or `None` for any other name. The one list of those keywords: the resolver
/// maps through it, and the unknown-type check accepts them (BT-6523).
#[must_use]
pub fn type_keyword_class(name: &str) -> Option<&'static str> {
    match name {
        "nil" | "Nil" => Some(WellKnownClass::UndefinedObject.as_str()),
        "false" => Some("False"),
        "true" => Some("True"),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::TypeAnnotation;
    use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
    use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
    use crate::semantic_analysis::test_helpers::parse_and_build;
    use crate::source_analysis::Span;

    use crate::test_helpers::test_support::alias_registry_with;
    use crate::test_helpers::test_support::unit_span as span;

    use crate::test_helpers::test_support::unit_ident as ident;

    fn empty_subst() -> SubstitutionMap {
        SubstitutionMap::new()
    }

    /// Hierarchy containing all built-in classes but no user classes.
    ///
    /// `Array(E)` and `Dictionary(K, V)` are generic built-ins, suitable for
    /// exercising `receiver_type_for_class` without the test having to wire up
    /// a `Module` + `ClassDefinition` chain.
    fn builtin_hierarchy() -> ClassHierarchy {
        ClassHierarchy::with_builtins()
    }

    // ---- resolve_type_annotation: simple ----

    #[test]
    fn simple_class_name_resolves_to_known() {
        let ann = TypeAnnotation::Simple(ident("Integer"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("Integer"));
    }

    #[test]
    fn simple_nil_keyword_resolves_to_undefined_object() {
        let ann = TypeAnnotation::Simple(ident("nil"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("UndefinedObject"));
    }

    #[test]
    fn simple_capital_nil_keyword_resolves_to_undefined_object() {
        // `Integer | Nil` annotations — the capital-N spelling must
        // canonicalize to the same class as lowercase `nil` so narrowing under
        // `isNil` works regardless of which the user typed.
        let ann = TypeAnnotation::Simple(ident("Nil"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("UndefinedObject"));
    }

    #[test]
    fn simple_true_false_keywords_resolve() {
        let true_ann = TypeAnnotation::Simple(ident("true"));
        let false_ann = TypeAnnotation::Simple(ident("false"));
        assert_eq!(
            resolve_type_annotation(&true_ann, &empty_subst(), None, None),
            InferredType::known("True")
        );
        assert_eq!(
            resolve_type_annotation(&false_ann, &empty_subst(), None, None),
            InferredType::known("False")
        );
    }

    #[test]
    fn simple_never_keyword_resolves_to_never() {
        let ann = TypeAnnotation::Simple(ident("Never"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::Never);
    }

    // ---- resolve_type_annotation: substitution ----

    #[test]
    fn simple_type_param_substitutes_from_map() {
        let ann = TypeAnnotation::Simple(ident("T"));
        let mut subst = SubstitutionMap::new();
        subst.insert("T".into(), InferredType::known("Integer"));
        let result = resolve_type_annotation(&ann, &subst, None, None);
        assert_eq!(result, InferredType::known("Integer"));
    }

    #[test]
    fn simple_unmapped_type_param_passes_through() {
        // Type params without a substitution entry pass through as-is so that
        // downstream code (e.g. `is_generic_type_param`-aware call sites) can
        // decide whether to fall back to Dynamic.
        let ann = TypeAnnotation::Simple(ident("T"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::type_var("T"));
    }

    // ---- resolve_type_annotation: generic ----

    #[test]
    fn generic_two_args_preserves_type_args() {
        let ann = TypeAnnotation::Generic {
            base: ident("Result"),
            parameters: vec![
                TypeAnnotation::Simple(ident("Integer")),
                TypeAnnotation::Simple(ident("String")),
            ],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        match result {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => {
                assert_eq!(class_name.as_str(), "Result");
                assert_eq!(type_args.len(), 2);
                assert_eq!(type_args[0], InferredType::known("Integer"));
                assert_eq!(type_args[1], InferredType::known("String"));
            }
            other => panic!("Expected Known, got {other:?}"),
        }
    }

    #[test]
    fn nested_generics_preserved() {
        // `List(Dictionary(String, Integer))`
        let inner = TypeAnnotation::Generic {
            base: ident("Dictionary"),
            parameters: vec![
                TypeAnnotation::Simple(ident("String")),
                TypeAnnotation::Simple(ident("Integer")),
            ],
            span: span(),
        };
        let ann = TypeAnnotation::Generic {
            base: ident("List"),
            parameters: vec![inner],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "List");
        assert_eq!(type_args.len(), 1);
        let InferredType::Known {
            class_name: inner_name,
            type_args: inner_args,
            ..
        } = &type_args[0]
        else {
            panic!("expected nested Known");
        };
        assert_eq!(inner_name.as_str(), "Dictionary");
        assert_eq!(inner_args.len(), 2);
        assert_eq!(inner_args[0], InferredType::known("String"));
        assert_eq!(inner_args[1], InferredType::known("Integer"));
    }

    #[test]
    fn generic_with_substitution_applies_to_args() {
        // `Result(T, E)` with subst `{T => Integer, E => String}`
        let ann = TypeAnnotation::Generic {
            base: ident("Result"),
            parameters: vec![
                TypeAnnotation::Simple(ident("T")),
                TypeAnnotation::Simple(ident("E")),
            ],
            span: span(),
        };
        let mut subst = SubstitutionMap::new();
        subst.insert("T".into(), InferredType::known("Integer"));
        subst.insert("E".into(), InferredType::known("String"));
        let result = resolve_type_annotation(&ann, &subst, None, None);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Result");
        assert_eq!(type_args.len(), 2);
        assert_eq!(type_args[0], InferredType::known("Integer"));
        assert_eq!(type_args[1], InferredType::known("String"));
    }

    // ---- resolve_type_annotation: union ----

    #[test]
    fn union_members_resolved_and_deduplicated() {
        let ann = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("String")),
                TypeAnnotation::Simple(ident("nil")),
            ],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        let InferredType::Union { members, .. } = result else {
            panic!("expected Union");
        };
        assert_eq!(members.len(), 2);
        assert!(members.contains(&InferredType::known("String")));
        assert!(members.contains(&InferredType::known("UndefinedObject")));
    }

    #[test]
    fn union_with_generic_member_preserves_type_args() {
        // `Result(Integer, String) | nil`
        let ann = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Generic {
                    base: ident("Result"),
                    parameters: vec![
                        TypeAnnotation::Simple(ident("Integer")),
                        TypeAnnotation::Simple(ident("String")),
                    ],
                    span: span(),
                },
                TypeAnnotation::Simple(ident("nil")),
            ],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        let InferredType::Union { members, .. } = result else {
            panic!("expected Union");
        };
        assert_eq!(members.len(), 2);
        let has_result_with_args = members.iter().any(|m| {
            matches!(
                m,
                InferredType::Known { class_name, type_args, .. }
                if class_name.as_str() == "Result" && type_args.len() == 2
            )
        });
        assert!(
            has_result_with_args,
            "Result member must preserve its two type args: {members:?}"
        );
    }

    // ---- resolve_type_annotation: difference ----

    #[test]
    fn difference_symbol_minus_singleton_produces_negation() {
        // `Symbol \ #foo` → Negation { base: Symbol, excluded: #foo }.
        let ann = TypeAnnotation::difference(
            TypeAnnotation::Simple(ident("Symbol")),
            TypeAnnotation::Singleton {
                name: "foo".into(),
                span: span(),
            },
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        let InferredType::Negation { base, excluded, .. } = result else {
            panic!("expected Negation, got {result:?}");
        };
        assert_eq!(*base, InferredType::known("Symbol"));
        assert_eq!(*excluded, InferredType::singleton("foo"));
    }

    #[test]
    fn difference_of_identical_types_collapses_to_never() {
        // `Integer \ Integer` = Never (reducible case, normalised by `difference`).
        let ann = TypeAnnotation::difference(
            TypeAnnotation::Simple(ident("Integer")),
            TypeAnnotation::Simple(ident("Integer")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::Never);
    }

    #[test]
    fn difference_dropping_union_member_normalises() {
        // `(Integer | String) \ String` drops the `String` member, leaving
        // `Integer` (LHS-union distribution in `difference`).
        let ann = TypeAnnotation::difference(
            TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Simple(ident("Integer")),
                    TypeAnnotation::Simple(ident("String")),
                ],
                span: span(),
            },
            TypeAnnotation::Simple(ident("String")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("Integer"));
    }

    // ---- resolve_type_annotation: intersection ----

    /// Builds a minimal `ProtocolRegistry` containing empty (no required
    /// method) protocols under the given names — enough for `has_protocol`
    /// checks without needing a full conformance fixture.
    fn protocol_registry_with(names: &[&str]) -> ProtocolRegistry {
        use crate::ast::{CommentAttachment, Module, ProtocolDefinition};

        let hierarchy = builtin_hierarchy();
        let proto_module = Module {
            protocols: names
                .iter()
                .map(|name| ProtocolDefinition {
                    name: ident(name),
                    type_params: vec![],
                    method_signatures: vec![],
                    class_method_signatures: vec![],
                    provided_methods: vec![],
                    package: None,
                    comments: CommentAttachment::default(),
                    doc_comment: None,
                    span: span(),
                })
                .collect(),
            ..Module::new(vec![], span())
        };
        let mut registry = ProtocolRegistry::new();
        let diags = registry.register_module(&proto_module, &hierarchy);
        assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
        registry
    }

    #[test]
    fn intersection_of_identical_types_collapses_to_known() {
        // `Integer & Integer` = Integer (identity, reducible).
        let ann = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Integer")),
            TypeAnnotation::Simple(ident("Integer")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("Integer"));
    }

    #[test]
    fn intersection_unrelated_classes_is_never() {
        // `Integer & String` = Never — ADR 0102 §1's example: unrelated
        // classes are disjoint under single inheritance. No protocol registry
        // needed since neither side is a protocol.
        let ann = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Integer")),
            TypeAnnotation::Simple(ident("String")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::Never);
    }

    #[test]
    fn intersection_class_and_protocol_produces_stored_intersection() {
        // `Collection & Comparable` (class ∩ protocol) is the irreducible case
        // ADR 0102 §1/§3 stores — the flagship `&` example from ADR 0068's
        // Protocol Composition section. Requires the protocol registry to
        // recognise `Comparable` as a protocol rather than an unrelated class.
        let registry = protocol_registry_with(&["Comparable"]);
        let ann = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Collection")),
            TypeAnnotation::Simple(ident("Comparable")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), Some(&registry), None);
        let InferredType::Intersection { members, .. } = result else {
            panic!("expected Intersection, got {result:?}");
        };
        assert_eq!(members.len(), 2);
        assert!(members.contains(&InferredType::known("Collection")));
        assert!(members.contains(&InferredType::known("Comparable")));
    }

    #[test]
    fn intersection_without_protocol_registry_falls_back_to_never() {
        // Without a registry, `Collection & Comparable` cannot be distinguished
        // from two unrelated classes and conservatively resolves to `Never` —
        // a documented limitation (see `resolve_type_annotation`'s doc
        // comment): callers that need class ∩ protocol reduction must
        // thread a `ProtocolRegistry` through.
        let ann = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Collection")),
            TypeAnnotation::Simple(ident("Comparable")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::Never);
    }

    #[test]
    fn intersection_of_two_protocols_produces_stored_intersection() {
        // Protocol ∩ protocol is likewise irreducible.
        let registry = protocol_registry_with(&["Printable", "Comparable"]);
        let ann = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Printable")),
            TypeAnnotation::Simple(ident("Comparable")),
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), Some(&registry), None);
        assert!(
            matches!(result, InferredType::Intersection { .. }),
            "expected Intersection, got {result:?}"
        );
    }

    #[test]
    fn grouped_mixed_intersection_then_difference_resolves_transparently() {
        // `(Symbol & Symbol) \ #foo` — writable via grouping parens in
        // type-annotation position. Grouping is transparent in the
        // AST, so the resolver just sees Difference { base: Intersection },
        // no new `InferredType`: the intersection reduces (identity) to
        // `Symbol`, then the difference produces the usual `Negation`.
        let ann = TypeAnnotation::difference(
            TypeAnnotation::intersection(
                TypeAnnotation::Simple(ident("Symbol")),
                TypeAnnotation::Simple(ident("Symbol")),
                span(),
            ),
            TypeAnnotation::Singleton {
                name: "foo".into(),
                span: span(),
            },
            span(),
        );
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        let InferredType::Negation { base, excluded, .. } = result else {
            panic!("expected Negation, got {result:?}");
        };
        assert_eq!(*base, InferredType::known("Symbol"));
        assert_eq!(*excluded, InferredType::singleton("foo"));
    }

    // ---- resolve_type_annotation: Self / Self class ----

    #[test]
    fn self_type_resolves_to_dynamic() {
        let ann = TypeAnnotation::SelfType { span: span() };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert!(matches!(result, InferredType::Dynamic(_)));
    }

    #[test]
    fn self_class_without_self_binding_resolves_to_dynamic() {
        // ADR 0083: `Self class` needs the enclosing class threaded under the
        // reserved `Self` subst key. Without it (the free-function default),
        // it still falls back to Dynamic so existing patterns keep working.
        let ann = TypeAnnotation::SelfClass { span: span() };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert!(matches!(result, InferredType::Dynamic(_)));
    }

    #[test]
    fn self_class_with_self_binding_resolves_to_metatype() {
        // ADR 0083: when callers thread the enclosing class under `Self`,
        // `Self class` resolves to the metatype of that class.
        let ann = TypeAnnotation::SelfClass { span: span() };
        let mut subst = SubstitutionMap::new();
        subst.insert("Self".into(), InferredType::known("Counter"));
        let result = resolve_type_annotation(&ann, &subst, None, None);
        assert_eq!(result.as_meta().map(EcoString::as_str), Some("Counter"));
    }

    #[test]
    fn class_of_resolves_to_metatype() {
        // ADR 0083: `<Name> class` resolves to the metatype of the named class
        // The metatype subtypes into the
        // tower so class-side sends route through `find_class_method`.
        let ann = TypeAnnotation::ClassOf {
            class_name: ident("Actor"),
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result.as_meta().map(EcoString::as_str), Some("Actor"));
    }

    // ---- resolve_type_annotation: singleton ----

    #[test]
    fn singleton_resolves_with_hash_prefix() {
        let ann = TypeAnnotation::Singleton {
            name: "ok".into(),
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::singleton("ok"));
    }

    // ---- resolve_type_annotation: type alias expansion (ADR 0108) ----

    #[test]
    fn alias_reference_expands_to_singleton_union() {
        // `type RestartStrategy = #temporary | #transient | #permanent` —
        // referencing `RestartStrategy` must resolve to the exact same
        // `InferredType::Union` the spelled-out union would.
        let expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Singleton {
                    name: "temporary".into(),
                    span: span(),
                },
                TypeAnnotation::Singleton {
                    name: "transient".into(),
                    span: span(),
                },
                TypeAnnotation::Singleton {
                    name: "permanent".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let registry = alias_registry_with("RestartStrategy", expansion.clone());

        let ann = TypeAnnotation::Simple(ident("RestartStrategy"));
        let aliased_result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        let spelled_out_result = resolve_type_annotation(&expansion, &empty_subst(), None, None);

        assert_eq!(
            aliased_result, spelled_out_result,
            "an alias reference must resolve identically to its spelled-out expansion"
        );
        let InferredType::Union { members, .. } = aliased_result else {
            panic!("expected Union, got {aliased_result:?}");
        };
        assert_eq!(members.len(), 3);
        assert!(members.contains(&InferredType::singleton("temporary")));
    }

    #[test]
    fn alias_reference_without_registry_resolves_as_nominal_class() {
        // Pre-ADR-0108 behaviour is preserved when no alias registry is
        // supplied: a `Simple` name just resolves as an ordinary (unknown)
        // nominal class.
        let ann = TypeAnnotation::Simple(ident("RestartStrategy"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, None);
        assert_eq!(result, InferredType::known("RestartStrategy"));
    }

    #[test]
    fn alias_reference_inside_union_member_expands() {
        // `type Timeout = Integer | #infinity`, referenced as one member of
        // a larger annotation (`Timeout | Nil`) — nested `Simple` positions
        // must also consult the alias table.
        let timeout_expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("Integer")),
                TypeAnnotation::Singleton {
                    name: "infinity".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let registry = alias_registry_with("Timeout", timeout_expansion);

        let ann = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("Timeout")),
                TypeAnnotation::Simple(ident("nil")),
            ],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        let InferredType::Union { members, .. } = result else {
            panic!("expected Union, got {result:?}");
        };
        assert_eq!(members.len(), 3, "Integer, #infinity, UndefinedObject");
        assert!(members.contains(&InferredType::known("Integer")));
        assert!(members.contains(&InferredType::singleton("infinity")));
        assert!(members.contains(&InferredType::known("UndefinedObject")));
    }

    #[test]
    fn chained_alias_reference_expands_through_both_levels() {
        // `type B = A | #z`, `type A = #x | #y` — referencing `B` must
        // expand all the way down to `#x | #y | #z`, not stop at `A`.
        let a_expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Singleton {
                    name: "x".into(),
                    span: span(),
                },
                TypeAnnotation::Singleton {
                    name: "y".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let b_expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("A")),
                TypeAnnotation::Singleton {
                    name: "z".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let mut registry = alias_registry_with("A", a_expansion);
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: b_expansion,
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let ann = TypeAnnotation::Simple(ident("B"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        let InferredType::Union { members, .. } = result else {
            panic!("expected Union, got {result:?}");
        };
        assert_eq!(members.len(), 3);
        assert!(members.contains(&InferredType::singleton("x")));
        assert!(members.contains(&InferredType::singleton("y")));
        assert!(members.contains(&InferredType::singleton("z")));
    }

    // ---- resolve_type_annotation_with_alias_deps (ADR 0108 hot-reload
    // re-check trigger) ----

    #[test]
    fn alias_deps_records_both_levels_of_a_chained_alias() {
        // `type B = A | #z`, `type A = #x | #y` — resolving `p :: B` must
        // record dependency edges for *both* `B` and `A` (ADR 0108
        // Implementation: "recording only the outermost written name would
        // leave a live redefinition of `A` alone unable to trigger a
        // re-check of `p`'s site").
        let a_expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Singleton {
                    name: "x".into(),
                    span: span(),
                },
                TypeAnnotation::Singleton {
                    name: "y".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let b_expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("A")),
                TypeAnnotation::Singleton {
                    name: "z".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let mut registry = alias_registry_with("A", a_expansion);
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: b_expansion,
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let ann = TypeAnnotation::Simple(ident("B"));
        let (_resolved, deps) =
            resolve_type_annotation_with_alias_deps(&ann, &empty_subst(), None, Some(&registry));

        assert_eq!(
            deps,
            vec![EcoString::from("A"), EcoString::from("B")],
            "expected both transitively-referenced alias names, sorted: {deps:?}"
        );
    }

    #[test]
    fn alias_deps_is_empty_for_a_plain_nominal_annotation() {
        // No alias registry consulted, or a name that isn't an alias at
        // all — no dependency edges to record.
        let ann = TypeAnnotation::Simple(ident("Integer"));
        let (_resolved, deps) =
            resolve_type_annotation_with_alias_deps(&ann, &empty_subst(), None, None);
        assert!(deps.is_empty(), "expected no deps, got: {deps:?}");

        let registry = alias_registry_with("A", TypeAnnotation::Simple(ident("Integer")));
        let (_resolved, deps) =
            resolve_type_annotation_with_alias_deps(&ann, &empty_subst(), None, Some(&registry));
        assert!(
            deps.is_empty(),
            "a plain nominal name must not be recorded as an alias dep: {deps:?}"
        );
    }

    #[test]
    fn alias_deps_records_every_member_of_a_union_of_aliases() {
        // `type Combined = X | Y` where both `X` and `Y` are themselves
        // aliases — every alias name touched anywhere in the annotation
        // must be recorded, not just the first.
        let mut registry = alias_registry_with("X", TypeAnnotation::Simple(ident("Integer")));
        registry.register_test_alias(AliasInfo {
            name: "Y".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("String")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        let ann = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("X")),
                TypeAnnotation::Simple(ident("Y")),
            ],
            span: span(),
        };
        let (_resolved, deps) =
            resolve_type_annotation_with_alias_deps(&ann, &empty_subst(), None, Some(&registry));
        assert_eq!(deps, vec![EcoString::from("X"), EcoString::from("Y")]);
    }

    #[test]
    fn repeated_alias_reference_in_one_annotation_both_display_the_alias_name() {
        // `A | A` — the second reference hits `resolve_type_annotation_inner`'s
        // per-call `memo` cache (keyed by alias name), reusing the *first*
        // reference's already-tagged value rather than re-expanding. This
        // pins that the reused value still displays correctly: both members
        // carry the same `Aliased("A", …)`
        // tag, so the union simplifies to the single tagged member, not two
        // untagged copies.
        let registry = alias_registry_with("A", TypeAnnotation::Simple(ident("Integer")));
        let ann = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Simple(ident("A")),
                TypeAnnotation::Simple(ident("A")),
            ],
            span: span(),
        };
        let result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        // `A | A` structurally collapses to a single `Integer` (dedup).
        assert_eq!(result, InferredType::known("Integer"));
        assert_eq!(
            result.display_for_diagnostic().unwrap(),
            "A (Integer)",
            "the reused, memoized value must still carry the alias tag"
        );
    }

    #[test]
    fn subst_wins_over_alias_table_for_same_name() {
        // ADR 0108 resolution order: `subst` (type params) → alias table →
        // nominal class. Disjoint by construction (single-letter alias names
        // are a declaration error), but the resolver itself must still
        // honour the documented order if a caller ever supplies both for
        // the same key.
        let registry = alias_registry_with("Shadowed", TypeAnnotation::Simple(ident("String")));
        let mut subst = SubstitutionMap::new();
        subst.insert("Shadowed".into(), InferredType::known("Integer"));

        let ann = TypeAnnotation::Simple(ident("Shadowed"));
        let result = resolve_type_annotation(&ann, &subst, None, Some(&registry));
        assert_eq!(
            result,
            InferredType::known("Integer"),
            "subst must win over the alias table"
        );
    }

    #[test]
    fn cyclic_alias_reference_resolves_to_dynamic_instead_of_hanging() {
        // ADR 0108 "No recursion": real declaration-time cycle *detection*
        // lives in `AliasRegistry::register_module` /
        // `redefine_alias`, which this test bypasses via the test-only
        // `register_test_alias` — so this exercises the defensive
        // `expanding` guard in isolation, standing in for a cycle that
        // somehow slipped past declaration-time checking. `type A = B`,
        // `type B = A`.
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "A".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("B")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("A")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let ann = TypeAnnotation::Simple(ident("A"));
        let result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        assert!(
            matches!(result, InferredType::Dynamic(_)),
            "a cyclic alias must resolve to Dynamic, not hang: {result:?}"
        );
    }

    #[test]
    fn doubling_alias_chain_does_not_blow_up_exponentially() {
        // A legal, acyclic chain where each level references the previous
        // one *twice* — `type L1 = L0 | L0`, `type L2 = L1 | L1`, … — has no
        // cycle for `expanding` to catch, but re-expanding `L(n-1)` from
        // scratch on both sides of every `|` is `O(2ⁿ)` work without
        // memoization. 40 levels finishes near-instantly with the `memo`
        // cache; without it, this test would not complete in this suite's
        // lifetime. Asserts both a bounded runtime and a correct result
        // (the union always dedups down to the same two singleton members).
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "L0".into(),
            params: vec![],
            annotation: TypeAnnotation::Union {
                types: vec![
                    TypeAnnotation::Singleton {
                        name: "a".into(),
                        span: span(),
                    },
                    TypeAnnotation::Singleton {
                        name: "b".into(),
                        span: span(),
                    },
                ],
                span: span(),
            },
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        for level in 1..=40 {
            let prev = format!("L{}", level - 1);
            registry.register_test_alias(AliasInfo {
                name: format!("L{level}").into(),
                params: vec![],
                annotation: TypeAnnotation::Union {
                    types: vec![
                        TypeAnnotation::Simple(ident(&prev)),
                        TypeAnnotation::Simple(ident(&prev)),
                    ],
                    span: span(),
                },
                is_internal: false,
                package: None,
                span: span(),

                file: None,
            });
        }

        let ann = TypeAnnotation::Simple(ident("L40"));
        let start = std::time::Instant::now();
        let result = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));
        assert!(
            start.elapsed() < std::time::Duration::from_secs(5),
            "resolving a 40-level doubling alias chain must stay near-instant with memoization"
        );
        let InferredType::Union { members, .. } = result else {
            panic!("expected Union, got {result:?}");
        };
        assert_eq!(members.len(), 2);
        assert!(members.contains(&InferredType::singleton("a")));
        assert!(members.contains(&InferredType::singleton("b")));
    }

    // ---- receiver_type_for_class ----
    //
    // The tests below exercise built-in classes only, so they do not depend
    // on AST wiring. The built-in hierarchy contains:
    //   * `Integer`       — non-generic (smoke test for the no-type-args path)
    //   * `Array`         — generic with one type param `E`
    //   * `Dictionary`    — generic with two type params `K`, `V`
    //   * `Collection`    — abstract generic with one type param `E`
    // Anything not in the hierarchy falls through the "unknown class" branch.

    #[test]
    fn receiver_for_non_generic_class_has_no_type_args() {
        let hierarchy = builtin_hierarchy();
        let result = receiver_type_for_class(&"Integer".into(), &hierarchy);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Integer");
        assert!(
            type_args.is_empty(),
            "non-generic class must have no type args"
        );
    }

    #[test]
    fn receiver_for_generic_class_synthesises_symbolic_type_args() {
        // `Dictionary(K, V)` should receive two symbolic type_args
        // `Known("K", [])` / `Known("V", [])` so substitution can later map
        // them to concrete bindings.
        let hierarchy = builtin_hierarchy();
        let result = receiver_type_for_class(&"Dictionary".into(), &hierarchy);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Dictionary");
        assert_eq!(type_args.len(), 2);
        assert_eq!(type_args[0], InferredType::type_var("K"));
        assert_eq!(type_args[1], InferredType::type_var("V"));
    }

    #[test]
    fn receiver_for_single_param_generic_class() {
        // `Array(E)` — covers the single-param generic case.
        let hierarchy = builtin_hierarchy();
        let result = receiver_type_for_class(&"Array".into(), &hierarchy);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Array");
        assert_eq!(type_args, vec![InferredType::type_var("E")]);
    }

    #[test]
    fn receiver_for_unknown_class_falls_back_to_bare_known() {
        // Class not in the hierarchy — resolver must not panic, and returns a
        // bare Known with no type args so call-site receiver checks keep
        // working.
        let hierarchy = builtin_hierarchy();
        let result = receiver_type_for_class(&"ClassThatDoesNotExist".into(), &hierarchy);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "ClassThatDoesNotExist");
        assert!(type_args.is_empty());
    }

    #[test]
    fn receiver_for_abstract_class_still_threads_type_params() {
        // `Collection(E)` is abstract — the helper must still thread the
        // declared type param through.
        let hierarchy = builtin_hierarchy();
        let result = receiver_type_for_class(&"Collection".into(), &hierarchy);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Collection");
        // The builtin `Collection` class declares type params via the generated
        // hierarchy; we just assert the arity matches the class's declaration.
        let expected_arity = hierarchy
            .get_class("Collection")
            .map_or(0, |info| info.type_params.len());
        assert_eq!(type_args.len(), expected_arity);
        // Every synthesised arg is itself a `Known { type_args: [] }` with the
        // param's literal name.
        for (arg, param) in type_args.iter().zip(
            hierarchy
                .get_class("Collection")
                .expect("Collection must be in builtin hierarchy")
                .type_params
                .iter(),
        ) {
            let InferredType::TypeVar { name: arg_name, .. } = arg else {
                panic!("expected a TypeVar for type param, got {arg:?}");
            };
            assert_eq!(arg_name, param);
        }
    }

    // ---- super_receiver_type ----
    //
    // The tests below exercise `super`'s type-arg-forwarding path: `super` sends
    // must thread the *child's* type-arg bindings into the parent's
    // type-param positions via `superclass_type_args` (`ParamRef` for
    // forwarded type params, `Concrete` for fixed types).

    #[test]
    fn super_receiver_threads_child_param_through_param_ref() {
        // `Sub(R) extends Base(R)` — Sub's R forwards to Base's E.
        // Calling super from inside Sub(R) with self typed as
        // Known("Sub", [Known("R")]) should produce Known("Base", [Known("R")]).
        let (_, hierarchy) = parse_and_build(
            "Object subclass: Base(E)\n  state: x :: E = nil\n\nBase(R) subclass: Sub(R)\n",
        );
        let child_type_args = vec![InferredType::known("R")];
        let result = super_receiver_type(
            &"Sub".into(),
            &child_type_args,
            &"Base".into(),
            &hierarchy,
            &ResolutionContext::new(None, &AliasDeps::default(), Some(&hierarchy)),
        );
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Base");
        assert_eq!(type_args, vec![InferredType::known("R")]);
    }

    #[test]
    fn super_receiver_substitutes_concrete_superclass_arg() {
        // `IntBase extends Base(Integer)` — Integer is fixed; Sub has no type
        // params of its own. super's receiver must carry the concrete Integer.
        let (_, hierarchy) = parse_and_build(
            "Object subclass: Base(E)\n  state: x :: E = nil\n\nBase(Integer) subclass: IntBase\n",
        );
        let result = super_receiver_type(
            &"IntBase".into(),
            &[],
            &"Base".into(),
            &hierarchy,
            &ResolutionContext::new(None, &AliasDeps::default(), Some(&hierarchy)),
        );
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Base");
        assert_eq!(type_args, vec![InferredType::known("Integer")]);
    }

    /// `IntBase extends Base(SomeAlias)` where `type SomeAlias =
    /// Integer` — the `Concrete` superclass type arg expands the alias
    /// through the threaded `alias_registry` instead of staying an opaque
    /// nominal class named `SomeAlias`.
    #[test]
    fn super_receiver_expands_alias_typed_concrete_superclass_arg() {
        let (_, hierarchy) = parse_and_build(
            "Object subclass: Base(E)\n  state: x :: E = nil\n\nBase(SomeAlias) subclass: IntBase\n",
        );
        let registry = alias_registry_with("SomeAlias", TypeAnnotation::Simple(ident("Integer")));
        let deps = AliasDeps::default();
        let result = super_receiver_type(
            &"IntBase".into(),
            &[],
            &"Base".into(),
            &hierarchy,
            &ResolutionContext::new(Some(&registry), &deps, Some(&hierarchy)),
        );
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Base");
        assert_eq!(type_args, vec![InferredType::known("Integer")]);
        // BT-6330: expanding the alias also records the dependency.
        assert!(deps.snapshot().contains("SomeAlias"));

        // Without the registry, the alias name stays opaque — the
        // fallback this test guards against regressing back to.
        let unresolved = super_receiver_type(
            &"IntBase".into(),
            &[],
            &"Base".into(),
            &hierarchy,
            &ResolutionContext::new(None, &AliasDeps::default(), Some(&hierarchy)),
        );
        let InferredType::Known { type_args, .. } = unresolved else {
            panic!("expected Known");
        };
        assert_eq!(type_args, vec![InferredType::known("SomeAlias")]);
    }

    #[test]
    fn super_receiver_falls_back_when_no_extends_annotation() {
        // Non-generic child of non-generic parent — no superclass_type_args.
        // super's receiver should match `receiver_type_for_class(parent)`.
        let (_, hierarchy) = parse_and_build("Object subclass: Parent\n\nParent subclass: Child\n");
        let result = super_receiver_type(
            &"Child".into(),
            &[],
            &"Parent".into(),
            &hierarchy,
            &ResolutionContext::new(None, &AliasDeps::default(), Some(&hierarchy)),
        );
        let expected = receiver_type_for_class(&"Parent".into(), &hierarchy);
        assert_eq!(result, expected);
    }

    #[test]
    fn super_receiver_unknown_child_falls_back_safely() {
        // Child class not in hierarchy — must not panic; falls back to the
        // parent's symbolic placeholders.
        let (_, hierarchy) = parse_and_build("Object subclass: Base(E)\n");
        let result = super_receiver_type(
            &"NonExistentChild".into(),
            &[InferredType::known("R")],
            &"Base".into(),
            &hierarchy,
            &ResolutionContext::new(None, &AliasDeps::default(), Some(&hierarchy)),
        );
        let expected = receiver_type_for_class(&"Base".into(), &hierarchy);
        assert_eq!(result, expected);
    }

    // ---- resolve_declared_type ----
    //
    // `resolve_type_annotation` is now a thin `DeclaredType::from` + this
    // function wrapper (always `TypeStringContext::Declared`), so every test
    // above already exercises this recursion indirectly. These tests target
    // `resolve_declared_type` directly, including the `Substitution` context
    // no existing `TypeAnnotation`-based caller reaches yet.

    #[test]
    fn declared_type_simple_matches_annotation_resolution() {
        let dt = DeclaredType::Simple("Integer".into());
        let result =
            resolve_declared_type(&dt, &empty_subst(), None, None, TypeStringContext::Declared);
        assert_eq!(result, InferredType::known("Integer"));
    }

    #[test]
    fn declared_type_never_and_dynamic_keywords() {
        let never = resolve_declared_type(
            &DeclaredType::Simple("Never".into()),
            &empty_subst(),
            None,
            None,
            TypeStringContext::Declared,
        );
        assert_eq!(never, InferredType::Never);

        let dynamic = resolve_declared_type(
            &DeclaredType::Simple("Dynamic".into()),
            &empty_subst(),
            None,
            None,
            TypeStringContext::Declared,
        );
        assert!(matches!(dynamic, InferredType::Dynamic(_)));
    }

    #[test]
    fn declared_type_generic_preserves_type_args() {
        let dt = DeclaredType::Generic {
            base: "Result".into(),
            parameters: vec![
                DeclaredType::Simple("Integer".into()),
                DeclaredType::Simple("String".into()),
            ],
        };
        let result =
            resolve_declared_type(&dt, &empty_subst(), None, None, TypeStringContext::Declared);
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = result
        else {
            panic!("expected Known");
        };
        assert_eq!(class_name.as_str(), "Result");
        assert_eq!(type_args.len(), 2);
    }

    #[test]
    fn declared_type_singleton_resolves_with_hash_prefix() {
        let dt = DeclaredType::Singleton("ok".into());
        let result =
            resolve_declared_type(&dt, &empty_subst(), None, None, TypeStringContext::Declared);
        assert_eq!(result, InferredType::singleton("ok"));
    }

    #[test]
    fn declared_type_substitution_context_collapses_bare_type_param_to_dynamic() {
        // An unmapped bare single-letter param collapses to Dynamic
        // only in `Substitution` context — `Declared` context (what
        // `resolve_type_annotation` always uses) passes it through unchanged
        // as a type variable.
        let dt = DeclaredType::Simple("T".into());
        let declared =
            resolve_declared_type(&dt, &empty_subst(), None, None, TypeStringContext::Declared);
        assert_eq!(declared, InferredType::type_var("T"));

        let substituted = resolve_declared_type(
            &dt,
            &empty_subst(),
            None,
            None,
            TypeStringContext::Substitution,
        );
        assert!(matches!(substituted, InferredType::Dynamic(_)));
    }

    #[test]
    fn declared_type_substitution_context_still_honours_subst_map() {
        // Substitution wins over the bare-param collapse when the map does
        // have an entry for the name.
        let dt = DeclaredType::Simple("T".into());
        let mut subst = SubstitutionMap::new();
        subst.insert("T".into(), InferredType::known("Integer"));
        let result =
            resolve_declared_type(&dt, &subst, None, None, TypeStringContext::Substitution);
        assert_eq!(result, InferredType::known("Integer"));
    }

    #[test]
    fn declared_type_alias_expansion_matches_annotation_based_resolution() {
        let expansion = TypeAnnotation::Union {
            types: vec![
                TypeAnnotation::Singleton {
                    name: "temporary".into(),
                    span: span(),
                },
                TypeAnnotation::Singleton {
                    name: "permanent".into(),
                    span: span(),
                },
            ],
            span: span(),
        };
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "RestartStrategy".into(),
            params: vec![],
            annotation: expansion,
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let dt = DeclaredType::Simple("RestartStrategy".into());
        let via_declared_type = resolve_declared_type(
            &dt,
            &empty_subst(),
            None,
            Some(&registry),
            TypeStringContext::Declared,
        );

        let ann = TypeAnnotation::Simple(ident("RestartStrategy"));
        let via_annotation = resolve_type_annotation(&ann, &empty_subst(), None, Some(&registry));

        assert_eq!(via_declared_type, via_annotation);
        let InferredType::Union { members, .. } = via_declared_type else {
            panic!("expected Union");
        };
        assert_eq!(members.len(), 2);
    }

    #[test]
    fn declared_type_with_alias_deps_records_transitive_names() {
        let mut registry = AliasRegistry::new();
        registry.register_test_alias(AliasInfo {
            name: "A".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("Integer")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });
        registry.register_test_alias(AliasInfo {
            name: "B".into(),
            params: vec![],
            annotation: TypeAnnotation::Simple(ident("A")),
            is_internal: false,
            package: None,
            span: span(),

            file: None,
        });

        let dt = DeclaredType::Simple("B".into());
        let (resolved, deps) = resolve_declared_type_with_alias_deps(
            &dt,
            &empty_subst(),
            None,
            Some(&registry),
            TypeStringContext::Declared,
        );
        assert_eq!(resolved, InferredType::known("Integer"));
        assert_eq!(deps, vec![EcoString::from("A"), EcoString::from("B")]);
    }

    #[test]
    fn declared_type_union_in_substitution_context_stamps_substituted_provenance() {
        // The `Substitution`-
        // context re-stamping: a substituted `V | Nil` reads as
        // `Substituted`, not `Inferred`, so `check_impossible_class_comparison`'s
        // provenance gate stays silent for it.
        let dt = DeclaredType::Union(vec![
            DeclaredType::Simple("Integer".into()),
            DeclaredType::Simple("String".into()),
        ]);
        let result = resolve_declared_type(
            &dt,
            &empty_subst(),
            None,
            None,
            TypeStringContext::Substitution,
        );
        assert_eq!(
            result.provenance(),
            Some(TypeProvenance::Substituted(Span::default()))
        );
    }

    #[test]
    fn declared_type_difference_and_intersection_match_annotation_resolution() {
        let dt_diff = DeclaredType::Difference {
            base: Box::new(DeclaredType::Simple("Symbol".into())),
            excluded: Box::new(DeclaredType::Singleton("foo".into())),
        };
        let ann_diff = TypeAnnotation::difference(
            TypeAnnotation::Simple(ident("Symbol")),
            TypeAnnotation::Singleton {
                name: "foo".into(),
                span: span(),
            },
            span(),
        );
        assert_eq!(
            resolve_declared_type(
                &dt_diff,
                &empty_subst(),
                None,
                None,
                TypeStringContext::Declared
            ),
            resolve_type_annotation(&ann_diff, &empty_subst(), None, None)
        );

        let dt_inter = DeclaredType::Intersection {
            left: Box::new(DeclaredType::Simple("Integer".into())),
            right: Box::new(DeclaredType::Simple("Integer".into())),
        };
        let ann_inter = TypeAnnotation::intersection(
            TypeAnnotation::Simple(ident("Integer")),
            TypeAnnotation::Simple(ident("Integer")),
            span(),
        );
        assert_eq!(
            resolve_declared_type(
                &dt_inter,
                &empty_subst(),
                None,
                None,
                TypeStringContext::Declared
            ),
            resolve_type_annotation(&ann_inter, &empty_subst(), None, None)
        );
    }

    // ---- ADR 0147: map shapes ----

    fn parse_shape_annotation(src: &str) -> TypeAnnotation {
        let tokens = crate::source_analysis::lex_with_eof(&format!(
            "Object subclass: Foo\n  bar -> {src} => nil\n"
        ));
        let (module, diags) = crate::source_analysis::parse(tokens);
        assert!(diags.is_empty(), "parse failed for {src:?}: {diags:?}");
        module.classes[0].methods[0].return_type.clone().unwrap()
    }

    fn resolve_src(src: &str) -> InferredType {
        resolve_type_annotation(&parse_shape_annotation(src), &empty_subst(), None, None)
    }

    #[test]
    fn shape_annotation_resolves_to_inferred_shape() {
        let ty = resolve_src("#{#name => String, ?#age => Integer, ...}");
        assert_eq!(
            ty,
            InferredType::shape(
                vec![
                    ShapeFieldType {
                        key: "name".into(),
                        value: InferredType::known("String"),
                        optional: false,
                    },
                    ShapeFieldType {
                        key: "age".into(),
                        value: InferredType::known("Integer"),
                        optional: true,
                    },
                ],
                true,
            )
        );
        // Declared provenance, like every other annotation-built type.
        assert!(matches!(ty.provenance(), Some(TypeProvenance::Declared(_))));
        assert_eq!(
            ty.display_name(),
            "#{#name => String, ?#age => Integer, ...}"
        );
    }

    #[test]
    fn nested_shape_and_generic_arguments_resolve_structurally() {
        let ty = resolve_src("#{#items => List(#{#id => Integer}), ?#inner => #{#x => nil}}");
        assert_eq!(
            ty.display_name(),
            "#{#items => List(#{#id => Integer}), ?#inner => #{#x => UndefinedObject}}"
        );
        let generic = resolve_src("Result(#{#a => Integer}, String)");
        assert_eq!(generic.display_name(), "Result(#{#a => Integer}, String)");
    }

    #[test]
    fn shape_in_union_stays_a_separate_member() {
        let ty = resolve_src("#{#a => Integer} | #{#b => String} | nil");
        let InferredType::Union { members, .. } = &ty else {
            panic!("expected union, got {ty:?}");
        };
        assert_eq!(members.len(), 3);
        assert!(matches!(members[0], InferredType::Shape { .. }));
        assert!(matches!(members[1], InferredType::Shape { .. }));
    }

    #[test]
    fn shape_field_type_parameter_substitutes() {
        let mut subst = empty_subst();
        subst.insert("T".into(), InferredType::known("Integer"));
        let ann = parse_shape_annotation("#{#value => T}");
        let ty = resolve_type_annotation(&ann, &subst, None, None);
        assert_eq!(ty.display_name(), "#{#value => Integer}");
    }

    #[test]
    fn shape_alias_expands_and_carries_alias_provenance() {
        let registry = alias_registry_with(
            "Point",
            parse_shape_annotation("#{#x => Integer, #y => Integer}"),
        );
        let reference = TypeAnnotation::Simple(ident("Point"));
        let (ty, deps) = resolve_type_annotation_with_alias_deps(
            &reference,
            &empty_subst(),
            None,
            Some(&registry),
        );
        assert!(matches!(ty, InferredType::Shape { .. }), "got {ty:?}");
        assert_eq!(deps, vec![EcoString::from("Point")]);
        assert_eq!(
            ty.alias_display_name().map(EcoString::as_str),
            Some("Point")
        );
        assert_eq!(ty.display_for_diagnostic().unwrap(), "Point");
        // Structurally identical to the written-out shape.
        assert_eq!(ty, resolve_src("#{#y => Integer, #x => Integer}"));
    }

    #[test]
    fn alias_inside_a_shape_field_expands() {
        let registry = alias_registry_with("Port", TypeAnnotation::Simple(ident("Integer")));
        let ann = parse_shape_annotation("#{#port => Port}");
        let (ty, deps) =
            resolve_type_annotation_with_alias_deps(&ann, &empty_subst(), None, Some(&registry));
        assert_eq!(deps, vec![EcoString::from("Port")]);
        let InferredType::Shape { fields, .. } = &ty else {
            panic!("expected shape, got {ty:?}");
        };
        assert_eq!(
            fields[0].value.alias_display_name().map(EcoString::as_str),
            Some("Port")
        );
    }

    #[test]
    fn shape_string_and_annotation_resolve_identically() {
        for src in [
            "#{#a => Integer, ?#b => String, ...}",
            "#{#p => #{#x => Integer}}",
            "List(#{#a => Integer}) | nil",
        ] {
            let from_annotation = resolve_src(src);
            let from_string = resolve_declared_type(
                &DeclaredType::parse(&parse_shape_annotation(src).type_name()),
                &empty_subst(),
                None,
                None,
                TypeStringContext::Declared,
            );
            assert_eq!(from_annotation, from_string, "{src}");
        }
    }

    #[test]
    fn shape_resolves_with_substituted_and_extracted_contexts() {
        let dt = DeclaredType::parse("#{#a => Integer}");
        for ctx in [
            TypeStringContext::Substitution,
            TypeStringContext::Extracted,
        ] {
            let ty = resolve_declared_type(&dt, &empty_subst(), None, None, ctx);
            assert!(matches!(ty, InferredType::Shape { .. }), "{ctx:?}");
        }
    }
}
