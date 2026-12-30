// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one context the type checker's judgements read (ADR 0164 §4).
//!
//! **DDD Context:** Semantic Analysis — Type Checking
//!
//! [`TypeCx`] carries what deciding a question about two types needs besides
//! the types: the class hierarchy, the protocol registry, the alias table and
//! the unfold memo of recursive aliases. Every operation that will have to
//! unfold an [`InferredType::AliasRef`] takes one: `assignable` and
//! `argument_slot_assignable`, `difference` and `intersect`, `contains_shape`,
//! `non_nil_type` and the narrowing helpers, the exhaustiveness residuals and
//! the return-refinement check.
//!
//! **Where a context comes from.** The checker owns one [`UnfoldMemo`] per
//! analysis and lends it, with its alias table and its protocol registry, to
//! every context it builds: [`TypeChecker::cx`](super::TypeChecker::cx),
//! [`TypeChecker::structural_cx`](super::TypeChecker::structural_cx) and the
//! detached [`CxParts`] (for a check that pushes diagnostics while the
//! context is alive); the checker's `ResolutionContext` lends the same. None of them takes the registry as an argument, so a
//! judgement in the checker cannot be built without the alias table or
//! without the protocols (BT-7116). Without the registry a protocol is a
//! class nobody knows, which anything fits or nothing does, silently.
//!
//! The plain constructors are for tests only. Five build a context outside an
//! analysis, each for a stated reason: [`TypeCx::for_resolution`] (the
//! resolver's own set operations), [`TypeCx::detached_without_protocols`] (a
//! static judgement handed the table but not the analysis),
//! [`TypeCx::alias_free`] and [`TypeCx::alias_free_without_protocols`] (types
//! read with no alias table, which hold no `AliasRef`) and [`TypeCx::singletons_only`]. The two that
//! leave the protocols out say so in their name and take the reason as an
//! argument.
//!
//! The memo lives for one analysis (one file, one REPL turn, one LSP
//! analysis) and is dropped with it (ADR 0164 §7): nothing resolved is stored
//! on `AliasInfo`, `ClassInfo` or package metadata.
//!
//! [`InferredType::AliasRef`]: super::InferredType::AliasRef

use std::cell::{Cell, RefCell};
use std::rc::Rc;
use std::sync::{Arc, LazyLock};

use crate::semantic_analysis::alias_registry::{AliasDecl, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::walk_steps;

use super::assignability::Mode;
use super::{DynamicReason, InferredType};
use crate::source_analysis::Span;

/// The unfoldings of recursive aliases made during one analysis, keyed by
/// declaration and arguments (ADR 0164 §4, §7), and the assumptions of
/// the coinductive `assignable` (§4).
///
/// Interior mutability, so that the judgements, which take the context by
/// shared reference, can fill it as they go.
#[derive(Debug, Default)]
pub(crate) struct UnfoldMemo {
    entries: RefCell<Vec<UnfoldEntry>>,
    assumptions: RefCell<Assumptions>,
    /// Set when a query ran past its computed bound and was answered
    /// gradually instead (ADR 0164 §4). That is a checker bug: the
    /// generated-corpus test fails on it.
    exceeded: Cell<bool>,
    /// Forgets every `true` when its pair is left, so that only the current
    /// path answers: the plain algorithm, to compare the answers with.
    #[cfg(test)]
    path_only: Cell<bool>,
}

/// One memoised unfolding: `decl(args)` unfolds to `body`.
#[derive(Debug)]
struct UnfoldEntry {
    decl: AliasDecl,
    args: Vec<InferredType>,
    body: InferredType,
}

/// The relation a pair is judged under: [`assignable_in`] in a mode, or the
/// shape judgement (`shape_assignable`), whose assumptions must not answer
/// each other's.
///
/// [`assignable_in`]: super::assignability::assignable_in
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Judgement {
    Assignable(Mode),
    Shape,
}

/// One pair a judgement meets with an alias reference on either side.
type Pair = (InferredType, InferredType, Judgement);

/// The state of the coinductive `assignable` (ADR 0164 §4) in the current
/// query: the pairs that hold as far as is known, and the pairs proven false.
/// Both are forgotten when the query ends (no pair is open).
#[derive(Debug, Default)]
struct Assumptions {
    /// The pairs being judged, and those judged `true` meanwhile, in the order
    /// they were entered. A `true` may rest on a pair that was still open, so
    /// it holds only as long as that pair does: a pair that turns out false
    /// takes everything entered after it along. What was judged before it was
    /// entered cannot rest on it, and stays.
    trail: Vec<Pair>,
    /// Where in `trail` each pair still being judged stands, the outermost
    /// first: the current derivation path.
    open: Vec<usize>,
    /// Proven false: an extra assumption only makes an answer more true, so a
    /// `false` stays `false` for the rest of the query.
    proven_false: Vec<Pair>,
}

/// How deep the derivation path of one query may grow before the query is
/// answered gradually (ADR 0164 §4). Each entry is a distinct pair, and by
/// §3a and §3b there are finitely many, so a well-formed query never gets
/// near it; reaching it means a checker bug.
const ASSUMPTION_LIMIT: usize = 4096;

/// What [`TypeCx::assume`] found for a pair.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Assumed {
    /// The pair is assumed on the current path, was judged `true` under the
    /// assumptions still made, or the query outgrew its bound: the answer is
    /// `true`.
    Holds,
    /// The pair was proven false earlier in the query.
    Refuted,
    /// The pair is pushed; judge it, then [`TypeCx::discharge`] it.
    Pushed,
}

impl UnfoldMemo {
    /// The memoised unfolding of `decl(args)`, if there is one.
    pub(crate) fn get(&self, decl: &AliasDecl, args: &[InferredType]) -> Option<InferredType> {
        self.entries
            .borrow()
            .iter()
            .find(|e| &e.decl == decl && e.args == args)
            .map(|e| e.body.clone())
    }

    /// Records that `decl(args)` unfolds to `body`.
    pub(crate) fn insert(&self, decl: AliasDecl, args: Vec<InferredType>, body: InferredType) {
        let mut entries = self.entries.borrow_mut();
        if !entries.iter().any(|e| e.decl == decl && e.args == args) {
            entries.push(UnfoldEntry { decl, args, body });
        }
    }

    /// The number of memoised unfoldings.
    pub(crate) fn len(&self) -> usize {
        self.entries.borrow().len()
    }

    /// Judges by the plain algorithm of ADR 0164 §4 from now on.
    #[cfg(test)]
    pub(crate) fn set_path_only(&self) {
        self.path_only.set(true);
    }

    /// Whether a query of this analysis ran past its computed bound and was
    /// answered gradually (ADR 0164 §4): a checker bug.
    #[cfg(test)]
    pub(crate) fn exceeded(&self) -> bool {
        self.exceeded.get()
    }
}

/// An empty hierarchy, the answer of [`TypeCx::hierarchy`] for a context
/// built without one.
static EMPTY_HIERARCHY: LazyLock<ClassHierarchy> = LazyLock::new(ClassHierarchy::empty);

/// The context of a type judgement (ADR 0164 §4): hierarchy, protocols, alias
/// table and the unfold memo.
///
/// Built per analysis, or per judgement where a caller has no longer-lived
/// one; a fresh context starts with an empty memo, so building one is cheap.
#[derive(Debug)]
pub(crate) struct TypeCx<'a> {
    hierarchy: Option<&'a ClassHierarchy>,
    protocols: Option<&'a ProtocolRegistry>,
    aliases: Option<&'a AliasRegistry>,
    /// Shared with every view of this context ([`Self::without_hierarchy`]),
    /// so one analysis unfolds each alias once.
    unfold: Rc<UnfoldMemo>,
}

impl<'a> TypeCx<'a> {
    /// A context for a judgement against `hierarchy`, with no alias table and
    /// a fresh memo. Tests only: production code takes its context from the
    /// checker ([`TypeChecker::cx`](super::TypeChecker::cx)), which always
    /// carries the alias table and the analysis's memo.
    #[cfg(test)]
    #[must_use]
    pub(crate) fn new(
        hierarchy: &'a ClassHierarchy,
        protocols: Option<&'a ProtocolRegistry>,
    ) -> Self {
        Self::with(Some(hierarchy), protocols, None, Rc::default())
    }

    /// A context whose hierarchy may be absent, with no alias table. Tests
    /// only, like [`Self::new`].
    #[cfg(test)]
    #[must_use]
    pub(crate) fn of(
        hierarchy: Option<&'a ClassHierarchy>,
        protocols: Option<&'a ProtocolRegistry>,
    ) -> Self {
        Self::with(hierarchy, protocols, None, Rc::default())
    }

    /// A structural context (no hierarchy, no protocols, no alias table).
    /// Tests only, like [`Self::new`].
    #[cfg(test)]
    #[must_use]
    pub(crate) fn structural() -> Self {
        Self::with(None, None, None, Rc::default())
    }

    /// The context a type resolution builds for the set operations it
    /// applies (`\`, `&`): no hierarchy (the algebra stays structural), the
    /// resolution's protocols and alias table, and a memo of its own. A
    /// resolution has no analysis to share one with, and by ADR 0164 §3c no
    /// set operation meets a recursive alias while a body is resolved.
    #[must_use]
    pub(crate) fn for_resolution(
        protocols: Option<&'a ProtocolRegistry>,
        aliases: Option<&'a AliasRegistry>,
    ) -> Self {
        Self::with(None, protocols, aliases, Rc::default())
    }

    /// A context over an alias table with a memo of its own, for a static
    /// judgement that is handed the table but not the analysis. The table is
    /// what unfolding needs; a fresh memo only costs re-unfolding.
    ///
    /// A protocol is an unknown class to it: `_reason` says at the call why
    /// that cannot matter there (BT-7116).
    #[must_use]
    pub(crate) fn detached_without_protocols(
        hierarchy: Option<&'a ClassHierarchy>,
        aliases: Option<&'a AliasRegistry>,
        _reason: &'static str,
    ) -> Self {
        Self::with(hierarchy, None, aliases, Rc::default())
    }

    /// A context with no alias table, for a judgement over types read with
    /// none (`resolve_declared_boundary` given no registry, as the callers
    /// outside the checker read declared types): an alias name there is
    /// judged as any class name, so no [`InferredType::AliasRef`] can reach
    /// the judgement and nothing needs unfolding.
    #[must_use]
    pub(crate) fn alias_free(
        hierarchy: &'a ClassHierarchy,
        protocols: &'a ProtocolRegistry,
    ) -> Self {
        Self::with(Some(hierarchy), Some(protocols), None, Rc::default())
    }

    /// [`Self::alias_free`] without the protocols, each then an unknown class:
    /// `_reason` says at the call why that is right there (BT-7116).
    #[must_use]
    pub(crate) fn alias_free_without_protocols(
        hierarchy: &'a ClassHierarchy,
        _reason: &'static str,
    ) -> Self {
        Self::with(Some(hierarchy), None, None, Rc::default())
    }

    /// A structural context with no alias table, for the algebra step that
    /// only ever meets symbol singletons (`union_of` merging the excluded
    /// sides of `Symbol \ …` members, which never unfolds, ADR 0164 §4).
    #[must_use]
    pub(crate) fn singletons_only() -> Self {
        Self::with(None, None, None, Rc::default())
    }

    pub(super) fn with(
        hierarchy: Option<&'a ClassHierarchy>,
        protocols: Option<&'a ProtocolRegistry>,
        aliases: Option<&'a AliasRegistry>,
        unfold: Rc<UnfoldMemo>,
    ) -> Self {
        Self {
            hierarchy,
            protocols,
            aliases,
            unfold,
        }
    }

    /// This context with the alias table `aliases`, which unfolding reads.
    #[cfg(test)]
    #[must_use]
    pub(crate) fn with_aliases(mut self, aliases: Option<&'a AliasRegistry>) -> Self {
        self.aliases = aliases;
        self
    }

    /// This context without its hierarchy, sharing its protocols, alias table
    /// and memo: for an algebra step that must stay structural (`nil` is
    /// subtracted by equality, never by subclassing) inside a judgement that
    /// has a hierarchy.
    #[must_use]
    pub(crate) fn without_hierarchy(&self) -> Self {
        Self {
            hierarchy: None,
            protocols: self.protocols,
            aliases: self.aliases,
            unfold: Rc::clone(&self.unfold),
        }
    }

    /// The hierarchy a nominal judgement walks. A context built without one
    /// (a structural or resolution context) answers an empty hierarchy, in which every
    /// class is unknown; no judgement is built that way.
    #[must_use]
    pub(crate) fn hierarchy(&self) -> &'a ClassHierarchy {
        self.hierarchy.unwrap_or(&EMPTY_HIERARCHY)
    }

    /// The hierarchy, when the context has one: the type algebra takes a
    /// nominal step only with it.
    #[must_use]
    pub(crate) fn nominal(&self) -> Option<&'a ClassHierarchy> {
        self.hierarchy
    }

    /// The protocol registry, when the context has one.
    #[must_use]
    pub(crate) fn protocols(&self) -> Option<&'a ProtocolRegistry> {
        self.protocols
    }

    /// The alias table, when the context has one.
    #[must_use]
    #[cfg(test)]
    pub(crate) fn aliases(&self) -> Option<&'a AliasRegistry> {
        self.aliases
    }

    /// The unfold memo of this analysis.
    #[must_use]
    #[cfg(test)]
    pub(crate) fn unfold_memo(&self) -> &UnfoldMemo {
        &self.unfold
    }

    /// One level of the alias reference `ty` (ADR 0164 §4): its declared
    /// right-hand side, resolved through the ordinary resolver, the same
    /// path a non-recursive alias takes, so references in it to recursive
    /// aliases stay lazy. `None` when `ty` is no alias reference.
    ///
    /// Memoised per declaration and arguments for the analysis, never
    /// stored. The alias is read through `AliasRegistry::get`, so it is
    /// recorded as consulted. A reference whose declaration is no longer the
    /// current one (removed, or redeclared by a later REPL turn) unfolds to
    /// `Dynamic` (§7), and so does one the context cannot unfold: no alias
    /// table, arguments (ADR 0164 phase 7), or more unfoldings than the table
    /// has aliases (the computed bound; a checker bug, flagged on the memo).
    pub(crate) fn unfold(&self, ty: &InferredType) -> Option<InferredType> {
        let InferredType::AliasRef {
            name, args, decl, ..
        } = ty
        else {
            return None;
        };
        let Some(aliases) = self.aliases else {
            return Some(InferredType::Dynamic(DynamicReason::Unknown));
        };
        let current = aliases.decl(name);
        if current.as_ref() != Some(decl) {
            return Some(InferredType::Dynamic(DynamicReason::AliasRedefined));
        }
        if !args.is_empty() {
            return Some(InferredType::Dynamic(DynamicReason::Unknown));
        }
        if let Some(body) = self.unfold.get(decl, args) {
            return Some(body);
        }
        if self.unfold.len() >= aliases.len() {
            self.unfold.exceeded.set(true);
            return Some(InferredType::Dynamic(DynamicReason::Unknown));
        }
        let body = super::type_resolver::resolve_alias_body(
            decl.info(),
            aliases,
            self.protocols,
            self.hierarchy,
        );
        // The unfolding is, by construction, the alias's expansion, so it
        // is tagged with its name: a diagnostic or hover over it shows the
        // name and the one level (`Tree (Nil | Integer | List(Tree))`, §8).
        let body = body.tag_alias_expansion(name.clone(), Span::default());
        self.unfold.insert(decl.clone(), args.clone(), body.clone());
        Some(body)
    }

    /// Whether `ty` has an alias reference where [`Self::head_normal`] would
    /// unfold one: at its top, or among the members of a top-level union.
    #[must_use]
    pub(crate) fn is_alias_headed(ty: &InferredType) -> bool {
        match ty {
            InferredType::AliasRef { .. } => true,
            InferredType::Union { members, .. } => members
                .iter()
                .any(|m| matches!(m, InferredType::AliasRef { .. })),
            _ => false,
        }
    }

    /// [`Self::head_normal`] of `ty` when it is alias-headed
    /// ([`Self::is_alias_headed`]), `None` otherwise: for a consumer that
    /// judges a type by its head (a send's receiver, a match's scrutinee, a
    /// value against a declared type) and leaves every other type as it is,
    /// without cloning it (ADR 0164 §4).
    #[must_use]
    pub(crate) fn head_normal_if_alias(&self, ty: &InferredType) -> Option<InferredType> {
        Self::is_alias_headed(ty).then(|| self.head_normal(ty))
    }

    /// [`InferredType::is_open`] of what `ty` stands for (ADR 0164 §4).
    #[must_use]
    pub(crate) fn is_open(&self, ty: &InferredType) -> bool {
        self.head_normal_if_alias(ty)
            .as_ref()
            .unwrap_or(ty)
            .is_open()
    }

    /// `ty` with its top-level alias reference, and the alias references
    /// among the members of a top-level union, unfolded until none is left
    /// (ADR 0164 §4). Nested references (inside a type argument, a shape
    /// field, a set operand) stay lazy. By §3a every reference reaches a
    /// constructor within its component's size; a reference met again at the
    /// top level is cut to `Dynamic`, so this ends whatever it is given.
    pub(crate) fn head_normal(&self, ty: &InferredType) -> InferredType {
        self.head_normal_seen(ty, &mut Vec::new(), &mut Vec::new())
    }

    /// [`Self::head_normal`], with `path` holding the aliases being unfolded
    /// and `done` the references unfolded before. The members of every alias
    /// met end up in one union, so a reference that was unfolded once adds
    /// nothing and is skipped; `path` alone would unfold a reference once per
    /// way to reach it.
    fn head_normal_seen(
        &self,
        ty: &InferredType,
        path: &mut Vec<AliasDecl>,
        done: &mut Vec<InferredType>,
    ) -> InferredType {
        match ty {
            InferredType::AliasRef { decl, .. } => {
                if path.contains(decl) {
                    self.unfold.exceeded.set(true);
                    return InferredType::Dynamic(DynamicReason::Unknown);
                }
                walk_steps::step();
                path.push(decl.clone());
                let unfolded = self
                    .unfold(ty)
                    .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown));
                let normal = self.head_normal_seen(&unfolded, path, done);
                path.pop();
                done.push(ty.clone());
                normal
            }
            InferredType::Union { members, .. }
                if members
                    .iter()
                    .any(|m| matches!(m, InferredType::AliasRef { .. })) =>
            {
                let mut normal: Vec<InferredType> = Vec::with_capacity(members.len());
                for member in members {
                    if !done.contains(member) {
                        normal.push(self.head_normal_seen(member, path, done));
                    }
                }
                // The union of no members is `Never`, which adds nothing to the
                // union this one is a member of; `union_of` reads an empty
                // list as "nothing known".
                if normal.is_empty() {
                    InferredType::Never
                } else {
                    InferredType::union_of(&normal)
                }
            }
            other => other.clone(),
        }
    }

    /// Enters the pair `(actual, expected)` of a coinductive judgement
    /// (ADR 0164 §4): [`Assumed::Holds`] when it is assumed on the current
    /// derivation path or was judged `true` under it, [`Assumed::Refuted`]
    /// when it was proven false earlier in the query, otherwise it is pushed
    /// ([`Assumed::Pushed`]) and the caller judges it and calls
    /// [`Self::discharge`].
    pub(crate) fn assume(
        &self,
        actual: &InferredType,
        expected: &InferredType,
        judgement: Judgement,
    ) -> Assumed {
        let mut state = self.unfold.assumptions.borrow_mut();
        let pair = (actual.clone(), expected.clone(), judgement);
        if state.trail.contains(&pair) {
            return Assumed::Holds;
        }
        if state.proven_false.contains(&pair) {
            return Assumed::Refuted;
        }
        if state.open.len() >= ASSUMPTION_LIMIT {
            self.unfold.exceeded.set(true);
            return Assumed::Holds;
        }
        let place = state.trail.len();
        state.open.push(place);
        state.trail.push(pair);
        Assumed::Pushed
    }

    /// Leaves the pair [`Self::assume`] pushed last, with its verdict. A
    /// `true` stays on the trail; a `false` is remembered as such, and takes
    /// the pairs entered since off the trail, which may have been judged
    /// `true` only because this one was assumed. The query ends, and forgets
    /// both, when no pair is open.
    pub(crate) fn discharge(&self, holds: bool) {
        let mut state = self.unfold.assumptions.borrow_mut();
        let Some(place) = state.open.pop() else {
            return;
        };
        if state.open.is_empty() {
            state.trail.clear();
            state.proven_false.clear();
            return;
        }
        if !holds {
            let pair = state.trail[place].clone();
            state.proven_false.push(pair);
        }
        #[cfg(test)]
        let holds = holds && !self.unfold.path_only.get();
        if !holds {
            state.trail.truncate(place);
        }
    }

    /// Whether `name` names a protocol rather than a class.
    pub(crate) fn names_protocol(&self, name: &str) -> bool {
        super::TypeChecker::names_protocol(name, self.hierarchy(), self.protocols)
    }
}

impl super::TypeChecker {
    /// The context of a judgement against `hierarchy`: this checker's
    /// protocol registry and alias table, and the analysis's unfold memo.
    /// Every judgement the checker makes takes its context from here, from
    /// [`Self::structural_cx`] or from [`Self::cx_parts`], so none can lack
    /// the alias table (ADR 0164 §4) or the protocols (BT-7116).
    #[must_use]
    pub(crate) fn cx<'a>(&'a self, hierarchy: &'a ClassHierarchy) -> TypeCx<'a> {
        TypeCx::with(
            Some(hierarchy),
            self.protocol_registry.as_deref(),
            self.alias_registry.as_deref(),
            Rc::clone(&self.unfold_memo),
        )
    }

    /// A structural context (no hierarchy) with this checker's protocols,
    /// alias table and memo, for the algebra steps that read no hierarchy.
    #[must_use]
    pub(crate) fn structural_cx(&self) -> TypeCx<'_> {
        TypeCx::with(
            None,
            self.protocol_registry.as_deref(),
            self.alias_registry.as_deref(),
            Rc::clone(&self.unfold_memo),
        )
    }
}

/// What a checker's [`TypeCx`] borrows from the checker, held by value: the
/// protocol registry, the alias table and the analysis's memo. For a check that must push
/// diagnostics (`&mut self`) while a context is alive; the context then
/// borrows from these parts, not from the checker.
#[derive(Debug)]
pub(crate) struct CxParts {
    protocols: Option<Arc<ProtocolRegistry>>,
    aliases: Option<Arc<AliasRegistry>>,
    unfold: Rc<UnfoldMemo>,
}

impl CxParts {
    /// The context of a judgement against `hierarchy`, as
    /// [`TypeChecker::cx`](super::TypeChecker::cx) builds it.
    #[must_use]
    pub(crate) fn cx<'a>(&'a self, hierarchy: &'a ClassHierarchy) -> TypeCx<'a> {
        TypeCx::with(
            Some(hierarchy),
            self.protocols.as_deref(),
            self.aliases.as_deref(),
            Rc::clone(&self.unfold),
        )
    }
}

impl super::TypeChecker {
    /// The parts of this checker's contexts, held apart from the checker
    /// ([`CxParts`]).
    #[must_use]
    pub(crate) fn cx_parts(&self) -> CxParts {
        CxParts {
            protocols: self.protocol_registry.clone(),
            aliases: self.alias_registry.clone(),
            unfold: Rc::clone(&self.unfold_memo),
        }
    }
}
