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
//! analysis and lends it, with its alias table, to every context it builds:
//! [`TypeChecker::cx`](super::TypeChecker::cx),
//! [`TypeChecker::cx_with_protocols`](super::TypeChecker::cx_with_protocols),
//! [`TypeChecker::structural_cx`](super::TypeChecker::structural_cx), the
//! detached [`CxParts`] (for a check that pushes diagnostics while the
//! context is alive) and the checker's `ResolutionContext`. The plain
//! constructors are for tests only, so a judgement in the checker cannot be
//! built without the alias table. Three constructors build a context outside
//! an analysis, each for a stated reason: [`TypeCx::for_resolution`] (the
//! resolver's own set operations), [`TypeCx::detached`] (a static judgement
//! handed the table but not the analysis) and [`TypeCx::alias_free`] /
//! [`TypeCx::singletons_only`] (judgements over types read without an alias
//! table, which hold no `AliasRef`).
//!
//! The memo lives for one analysis (one file, one REPL turn, one LSP
//! analysis) and is dropped with it (ADR 0164 §7): nothing resolved is stored
//! on `AliasInfo`, `ClassInfo` or package metadata.
//!
//! [`InferredType::AliasRef`]: super::InferredType::AliasRef

use std::cell::RefCell;
use std::rc::Rc;
use std::sync::{Arc, LazyLock};

use crate::semantic_analysis::alias_registry::{AliasDecl, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

use super::InferredType;

/// The unfoldings of recursive aliases made during one analysis, keyed by
/// declaration and arguments (ADR 0164 §4, §7).
///
/// Empty until unfolding exists (ADR 0164 phase 4b). Interior mutability, so
/// that the judgements, which take the context by shared reference, can fill
/// it as they go.
#[derive(Debug, Default)]
pub(crate) struct UnfoldMemo {
    entries: RefCell<Vec<UnfoldEntry>>,
}

/// One memoised unfolding: `decl(args)` unfolds to `body`.
#[derive(Debug)]
struct UnfoldEntry {
    decl: AliasDecl,
    args: Vec<InferredType>,
    body: InferredType,
}

impl UnfoldMemo {
    /// The memoised unfolding of `decl(args)`, if there is one.
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "read by `unfold` (ADR 0164 phase 4b)")
    )]
    pub(crate) fn get(&self, decl: &AliasDecl, args: &[InferredType]) -> Option<InferredType> {
        self.entries
            .borrow()
            .iter()
            .find(|e| &e.decl == decl && e.args == args)
            .map(|e| e.body.clone())
    }

    /// Records that `decl(args)` unfolds to `body`.
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "written by `unfold` (ADR 0164 phase 4b)")
    )]
    pub(crate) fn insert(&self, decl: AliasDecl, args: Vec<InferredType>, body: InferredType) {
        let mut entries = self.entries.borrow_mut();
        if !entries.iter().any(|e| e.decl == decl && e.args == args) {
            entries.push(UnfoldEntry { decl, args, body });
        }
    }

    /// The number of memoised unfoldings.
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "the bound check of `unfold` (ADR 0164 phase 4b)")
    )]
    pub(crate) fn len(&self) -> usize {
        self.entries.borrow().len()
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
    /// judgement that is handed the table but not the analysis
    /// (`infer_method_local_params`, which its tests call directly). The
    /// table is what unfolding needs; a fresh memo only costs re-unfolding.
    #[must_use]
    pub(crate) fn detached(
        hierarchy: Option<&'a ClassHierarchy>,
        aliases: Option<&'a AliasRegistry>,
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
        protocols: Option<&'a ProtocolRegistry>,
    ) -> Self {
        Self::with(Some(hierarchy), protocols, None, Rc::default())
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

    /// This context without its protocol registry, sharing its hierarchy,
    /// alias table and memo: a protocol name is then judged by the nominal
    /// walk, like any class name.
    #[must_use]
    pub(crate) fn without_protocols(&self) -> Self {
        Self {
            hierarchy: self.hierarchy,
            protocols: None,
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
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "read by `unfold` (ADR 0164 phase 4b)")
    )]
    pub(crate) fn aliases(&self) -> Option<&'a AliasRegistry> {
        self.aliases
    }

    /// The unfold memo of this analysis.
    #[must_use]
    #[cfg_attr(
        not(test),
        expect(dead_code, reason = "read by `unfold` (ADR 0164 phase 4b)")
    )]
    pub(crate) fn unfold_memo(&self) -> &UnfoldMemo {
        &self.unfold
    }

    /// Whether `name` names a protocol rather than a class.
    pub(crate) fn names_protocol(&self, name: &str) -> bool {
        super::TypeChecker::names_protocol(name, self.hierarchy(), self.protocols)
    }
}

impl super::TypeChecker {
    /// The context of a judgement against `hierarchy`, protocols judged
    /// nominally: this checker's alias table and the analysis's unfold memo.
    /// Every judgement the checker makes takes its context from here or from
    /// [`Self::cx_with_protocols`] / [`Self::structural_cx`], so none can
    /// lack the alias table (ADR 0164 §4).
    #[must_use]
    pub(crate) fn cx<'a>(&'a self, hierarchy: &'a ClassHierarchy) -> TypeCx<'a> {
        self.cx_with_protocols(hierarchy, None)
    }

    /// [`Self::cx`] with a protocol registry, so a protocol is judged by
    /// structural conformance rather than by the nominal walk.
    #[must_use]
    pub(crate) fn cx_with_protocols<'a>(
        &'a self,
        hierarchy: &'a ClassHierarchy,
        protocols: Option<&'a ProtocolRegistry>,
    ) -> TypeCx<'a> {
        TypeCx::with(
            Some(hierarchy),
            protocols,
            self.alias_registry.as_deref(),
            Rc::clone(&self.unfold_memo),
        )
    }

    /// A structural context (no hierarchy, no protocols) with this checker's
    /// alias table and memo, for the algebra steps that read no hierarchy.
    #[must_use]
    pub(crate) fn structural_cx(&self) -> TypeCx<'_> {
        TypeCx::with(
            None,
            None,
            self.alias_registry.as_deref(),
            Rc::clone(&self.unfold_memo),
        )
    }
}

/// What a checker's [`TypeCx`] borrows from the checker, held by value: the
/// alias table and the analysis's memo. For a check that must push
/// diagnostics (`&mut self`) while a context is alive; the context then
/// borrows from these parts, not from the checker.
#[derive(Debug)]
pub(crate) struct CxParts {
    aliases: Option<Arc<AliasRegistry>>,
    unfold: Rc<UnfoldMemo>,
}

impl CxParts {
    /// The context of a judgement against `hierarchy` and `protocols`, as
    /// [`TypeChecker::cx_with_protocols`](super::TypeChecker::cx_with_protocols)
    /// builds it.
    #[must_use]
    pub(crate) fn cx<'a>(
        &'a self,
        hierarchy: &'a ClassHierarchy,
        protocols: Option<&'a ProtocolRegistry>,
    ) -> TypeCx<'a> {
        TypeCx::with(
            Some(hierarchy),
            protocols,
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
            aliases: self.alias_registry.clone(),
            unfold: Rc::clone(&self.unfold_memo),
        }
    }
}
