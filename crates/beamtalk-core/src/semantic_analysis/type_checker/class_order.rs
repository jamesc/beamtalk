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
//! Today only `assignability` calls it; moving `type_algebra` onto it is
//! ADR 0161 step 4h.
//!
//! **DDD Context:** Semantic Analysis

// Called by `assignability` only, which is wired to nothing until ADR 0161
// step 4a-1; `type_algebra` moves onto it in step 4h.
#![cfg_attr(not(test), allow(dead_code))]

use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::string_utils::is_symbol_singleton_name;

use super::inference::method_resolution_class;

/// Whether the hierarchy knows the class that instances of `name` belong to:
/// the class itself, or `Symbol` for a symbol singleton (`#ok`).
pub(super) fn instance_class_known(name: &str, hierarchy: &ClassHierarchy) -> bool {
    hierarchy.has_class(method_resolution_class(name))
}

/// Whether instances of class `sub` are all instances of class `sup`.
///
/// Singleton-aware: a symbol singleton (`#ok`) is below itself, `Symbol` and
/// every ancestor of `Symbol`, and below no other singleton. Nothing is below
/// a singleton except that singleton, so `Symbol` is not below `#ok`.
///
/// A class the hierarchy does not know is below only itself (the open-world
/// "unknown ⇒ compatible" escape is the caller's decision, not a subtype fact).
pub(super) fn class_is_below(sub: &str, sup: &str, hierarchy: &ClassHierarchy) -> bool {
    if sub == sup {
        return true;
    }
    if is_symbol_singleton_name(sup) {
        return false;
    }
    hierarchy.is_subclass_of(method_resolution_class(sub), sup)
}

/// Whether no value can be an instance of both `x` and `y`: two different
/// singletons, or two classes the hierarchy knows with neither below the other
/// (single inheritance). A class the hierarchy does not know overlaps with
/// everything: disjointness is never assumed of an open world (ADR 0100).
pub(super) fn classes_disjoint(x: &str, y: &str, hierarchy: &ClassHierarchy) -> bool {
    if is_symbol_singleton_name(x) && is_symbol_singleton_name(y) {
        return x != y;
    }
    instance_class_known(x, hierarchy)
        && instance_class_known(y, hierarchy)
        && !class_is_below(x, y, hierarchy)
        && !class_is_below(y, x, hierarchy)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn h() -> ClassHierarchy {
        ClassHierarchy::with_builtins()
    }

    #[test]
    fn a_class_is_below_itself_and_its_ancestors() {
        let h = h();
        assert!(class_is_below("Integer", "Integer", &h));
        assert!(class_is_below("Integer", "Number", &h));
        assert!(class_is_below("Integer", "Object", &h));
        assert!(!class_is_below("Number", "Integer", &h));
        assert!(!class_is_below("Integer", "String", &h));
    }

    #[test]
    fn a_singleton_is_below_symbol_but_symbol_is_not_below_a_singleton() {
        let h = h();
        assert!(class_is_below("#ok", "#ok", &h));
        assert!(class_is_below("#ok", "Symbol", &h));
        assert!(class_is_below("#ok", "Object", &h));
        assert!(!class_is_below("#ok", "#error", &h));
        assert!(!class_is_below("Symbol", "#ok", &h));
        assert!(!class_is_below("#ok", "String", &h));
    }

    #[test]
    fn an_unknown_class_is_below_only_itself() {
        let h = h();
        assert!(class_is_below("NoSuchClass", "NoSuchClass", &h));
        assert!(!class_is_below("NoSuchClass", "Object", &h));
        assert!(!class_is_below("Integer", "NoSuchClass", &h));
    }

    #[test]
    fn disjointness_needs_known_unrelated_classes() {
        let h = h();
        assert!(classes_disjoint("Integer", "String", &h));
        assert!(!classes_disjoint("Integer", "Number", &h));
        assert!(!classes_disjoint("Integer", "NoSuchClass", &h));
        assert!(classes_disjoint("#a", "#b", &h));
        assert!(!classes_disjoint("#a", "#a", &h));
        assert!(!classes_disjoint("#a", "Symbol", &h));
        assert!(classes_disjoint("#a", "String", &h));
    }
}
