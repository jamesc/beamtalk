// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one "class `X` is below class `Y`" relation (ADR 0161, spec § 1c fact 5).
//!
//! Two places decide a subtype pair of nominal classes: the compatibility
//! rule ([`assignability`](super::assignability)) and the set-operation type
//! algebra (`type_algebra`'s `intersect` / `difference`). They must not each
//! carry their own copy of the singleton rules, and `assignable` must not call
//! the algebra (set operators are an arm of `assignable`), so the relation
//! lives here, below both: a leaf that depends on the hierarchy and nothing
//! else.
//!
//! The order is over [`Instance`]s, not names: a symbol singleton is its own
//! kind, so no rule here scans a name for a leading `#` (BT-6314).
//!
//! Today only `assignability` calls it; moving `type_algebra` onto it is
//! ADR 0161 step 4h.
//!
//! **DDD Context:** Semantic Analysis

// Called by `assignability` only, which is wired to nothing until ADR 0161
// step 4a-1; `type_algebra` moves onto it in step 4h.
#![cfg_attr(not(test), allow(dead_code))]

use crate::semantic_analysis::class_hierarchy::ClassHierarchy;

/// What a value is an instance of, as the order sees it: a nominal class, or
/// the one-value type of a symbol (`#ok`, named here without its `#`; see
/// [`InferredType::Singleton`](super::InferredType::Singleton)).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Instance<'a> {
    /// A nominal class (or protocol) name.
    Class(&'a str),
    /// The symbol singleton `#name`.
    Singleton(&'a str),
}

impl<'a> Instance<'a> {
    /// The class whose method table and ancestors this kind of value answers
    /// with: the class itself, or `Symbol` for a symbol singleton.
    pub(super) fn resolution_class(self) -> &'a str {
        match self {
            Self::Class(name) => name,
            Self::Singleton(_) => "Symbol",
        }
    }
}

/// Whether the hierarchy knows the class that instances of `instance` belong
/// to: the class itself, or `Symbol` for a symbol singleton (`#ok`).
pub(super) fn instance_class_known(instance: Instance<'_>, hierarchy: &ClassHierarchy) -> bool {
    hierarchy.has_class(instance.resolution_class())
}

/// Whether instances of `sub` are all instances of `sup`.
///
/// Singleton-aware: a symbol singleton (`#ok`) is below itself, `Symbol` and
/// every ancestor of `Symbol`, and below no other singleton. Nothing is below
/// a singleton except that singleton, so `Symbol` is not below `#ok`.
///
/// A class the hierarchy does not know is below only itself (the open-world
/// "unknown ⇒ compatible" escape is the caller's decision, not a subtype fact).
pub(super) fn class_is_below(
    sub: Instance<'_>,
    sup: Instance<'_>,
    hierarchy: &ClassHierarchy,
) -> bool {
    if sub == sup {
        return true;
    }
    match sup {
        Instance::Singleton(_) => false,
        Instance::Class(sup) => hierarchy.is_subclass_of(sub.resolution_class(), sup),
    }
}

/// Whether no value can be an instance of both `x` and `y`: two different
/// singletons, or two classes the hierarchy knows with neither below the other
/// (single inheritance). A class the hierarchy does not know overlaps with
/// everything: disjointness is never assumed of an open world (ADR 0100).
pub(super) fn classes_disjoint(
    x: Instance<'_>,
    y: Instance<'_>,
    hierarchy: &ClassHierarchy,
) -> bool {
    if let (Instance::Singleton(a), Instance::Singleton(b)) = (x, y) {
        return a != b;
    }
    instance_class_known(x, hierarchy)
        && instance_class_known(y, hierarchy)
        && !class_is_below(x, y, hierarchy)
        && !class_is_below(y, x, hierarchy)
}

#[cfg(test)]
mod tests {
    use super::Instance::{Class, Singleton};
    use super::*;

    fn h() -> ClassHierarchy {
        ClassHierarchy::with_builtins()
    }

    #[test]
    fn a_class_is_below_itself_and_its_ancestors() {
        let h = h();
        assert!(class_is_below(Class("Integer"), Class("Integer"), &h));
        assert!(class_is_below(Class("Integer"), Class("Number"), &h));
        assert!(class_is_below(Class("Integer"), Class("Object"), &h));
        assert!(!class_is_below(Class("Number"), Class("Integer"), &h));
        assert!(!class_is_below(Class("Integer"), Class("String"), &h));
    }

    #[test]
    fn a_singleton_is_below_symbol_but_symbol_is_not_below_a_singleton() {
        let h = h();
        assert!(class_is_below(Singleton("ok"), Singleton("ok"), &h));
        assert!(class_is_below(Singleton("ok"), Class("Symbol"), &h));
        assert!(class_is_below(Singleton("ok"), Class("Object"), &h));
        assert!(!class_is_below(Singleton("ok"), Singleton("error"), &h));
        assert!(!class_is_below(Class("Symbol"), Singleton("ok"), &h));
        assert!(!class_is_below(Singleton("ok"), Class("String"), &h));
    }

    #[test]
    fn an_unknown_class_is_below_only_itself() {
        let h = h();
        assert!(class_is_below(
            Class("NoSuchClass"),
            Class("NoSuchClass"),
            &h
        ));
        assert!(!class_is_below(Class("NoSuchClass"), Class("Object"), &h));
        assert!(!class_is_below(Class("Integer"), Class("NoSuchClass"), &h));
    }

    #[test]
    fn disjointness_needs_known_unrelated_classes() {
        let h = h();
        assert!(classes_disjoint(Class("Integer"), Class("String"), &h));
        assert!(!classes_disjoint(Class("Integer"), Class("Number"), &h));
        assert!(!classes_disjoint(
            Class("Integer"),
            Class("NoSuchClass"),
            &h
        ));
        assert!(classes_disjoint(Singleton("a"), Singleton("b"), &h));
        assert!(!classes_disjoint(Singleton("a"), Singleton("a"), &h));
        assert!(!classes_disjoint(Singleton("a"), Class("Symbol"), &h));
        assert!(classes_disjoint(Singleton("a"), Class("String"), &h));
    }
}
