// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0161 (BT-6064 spec): the one type-compatibility rule, over
//! [`InferredType`].
//!
//! [`assignable`] answers "is a value of type `actual` accepted where
//! `expected` is declared?" on the structured type: a union is a
//! [`InferredType::Union`], never a `|` scanned out of a name; a type argument
//! is a type, never a re-parsed substring. Text is turned into an
//! [`InferredType`] once, by [`resolve_declared_boundary`], and never again.
//!
//! The rule is the reference of the BT-6064 differential
//! (`tests/bt6064_compat_differential.rs`) promoted, with the owner's
//! decisions D1–D10 (ADR 0161 § Decision 5) applied. **Nothing outside tests
//! calls it yet**: the string rules (`is_type_compatible`, `is_assignable_to`,
//! …) keep answering every production question until the caller-migration
//! steps 4a–4j move each caller over, so production output is unchanged. The
//! snapshot test `bt6313_assignable_snapshot` pins how the two still differ.
//!
//! # Modes
//!
//! [`Mode::Lenient`] is the argument / return rule (`is_type_compatible`): a
//! class the hierarchy does not know is waved through. [`Mode::Strict`] is the
//! slot rule (`is_assignable_to`): there is no unknown-class escape.
//!
//! # Decisions applied
//!
//! | | |
//! |---|---|
//! | D3, D5 | `Self` (resolved to `Dynamic` at the boundary) and a type variable are gradual in both modes |
//! | D4 | `nil`/`true`/`false` resolve to their classes at the boundary, so a union member rejects non-members; the strict rule needs no `Nil` alias |
//! | D6 | a union inside a type argument: every member must fit |
//! | D7 | a union actual: every member must fit, in both modes |
//! | D8 | a union expected is judged in the caller's mode, member by member |
//! | D9 | the `Class` shortcut is kept (lenient only) until class literals infer `Meta` (step 4j) |
//! | D10 | `Never` as actual is assignable in both modes; `Dynamic` is assignable to and from everything, `Never` included |
//!
//! **DDD Context:** Semantic Analysis

// Wired to nothing until ADR 0161 step 4a-1: only the tests call it.
#![cfg_attr(not(test), allow(dead_code))]

use ecow::EcoString;

use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::string_utils::is_symbol_singleton_name;

use super::class_order::{class_is_below, instance_class_known};
use super::{InferredType, TypeChecker, TypeStringContext, is_type_var_placeholder, type_resolver};

/// Which unknown-class rule [`assignable`] applies.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Mode {
    /// Argument and return rule: a class unknown to the hierarchy is
    /// compatible (`is_type_compatible`).
    Lenient,
    /// Slot rule: no unknown-class escape (`is_assignable_to`).
    Strict,
}

impl Mode {
    fn is_lenient(self) -> bool {
        self == Self::Lenient
    }
}

/// The text → type boundary (ADR 0161 Decision 2): the one place a
/// [`DeclaredType`] (what `MethodInfo`, `ClassInfo` and the protocol registry
/// store) becomes an [`InferredType`]. Aliases are expanded here and the names
/// of every alias touched are returned, for the hot-reload dependency set
/// (`referenced_aliases`, ADR 0108).
///
/// `Self` resolves to `Dynamic` (an unresolved receiver is opaque: D3), `Nil`
/// and the lowercase `nil`/`true`/`false` to their classes (D4), a `X class`
/// of a registered protocol to a protocol metatype (ADR 0144). The rule never
/// re-parses what this returns.
pub(super) fn resolve_declared_boundary(
    declared: &DeclaredType,
    hierarchy: &ClassHierarchy,
    aliases: Option<&AliasRegistry>,
    protocols: Option<&ProtocolRegistry>,
) -> (InferredType, Vec<EcoString>) {
    type_resolver::resolve_declared_type_in_with_alias_deps(
        declared,
        &type_resolver::SubstitutionMap::new(),
        protocols,
        aliases,
        TypeStringContext::Declared,
        Some(hierarchy),
    )
}

/// Is a value of type `actual` accepted where `expected` is declared?
///
/// See the module doc for the modes and the decisions this applies.
pub(super) fn assignable(
    actual: &InferredType,
    expected: &InferredType,
    hierarchy: &ClassHierarchy,
    mode: Mode,
) -> bool {
    use InferredType::{Dynamic, Intersection, Meta, Negation, Never, ProtocolMeta, Union};
    match (actual, expected) {
        (Dynamic(_) | Never, _) | (_, Dynamic(_)) => true,
        (_, Never) => false,
        (Union { members, .. }, _) => members
            .iter()
            .all(|m| assignable(m, expected, hierarchy, mode)),
        (_, Union { members, .. }) => members
            .iter()
            .any(|m| assignable(actual, m, hierarchy, mode)),
        _ if actual.contains_shape() || expected.contains_shape() => {
            TypeChecker::shape_assignable(actual, expected, hierarchy).is_ok()
        }
        // Judged by the set-operator and metatype arms (step 2b).
        (Negation { .. } | Intersection { .. } | ProtocolMeta { .. }, _)
        | (_, Negation { .. } | Intersection { .. } | ProtocolMeta { .. }) => true,
        (
            Meta {
                class_name: actual_class,
                ..
            },
            Meta {
                class_name: expected_class,
                ..
            },
        ) => assignable(
            &InferredType::known(actual_class.clone()),
            &InferredType::known(expected_class.clone()),
            hierarchy,
            mode,
        ),
        // A class object is an instance of the metaclass tower.
        (Meta { .. }, InferredType::Known { class_name, .. }) => {
            is_type_var_placeholder(class_name, hierarchy)
                || hierarchy.is_subclass_of("Class", class_name)
        }
        (
            InferredType::Known {
                class_name: actual_class,
                type_args: actual_args,
                ..
            },
            InferredType::Known {
                class_name: expected_class,
                type_args: expected_args,
                ..
            },
        ) => known_assignable(
            actual_class,
            actual_args,
            expected_class,
            expected_args,
            hierarchy,
            mode,
        ),
        // A class is not a class object. (A shape never gets here: the shape
        // guard above took every pair with one.)
        (InferredType::Known { .. }, Meta { .. })
        | (InferredType::Shape { .. }, _)
        | (_, InferredType::Shape { .. }) => false,
    }
}

/// `Known` against `Known`: type variables are gradual, singletons are below
/// `Symbol`, the same class compares its arguments, otherwise the hierarchy.
fn known_assignable(
    actual: &str,
    actual_args: &[InferredType],
    expected: &str,
    expected_args: &[InferredType],
    hierarchy: &ClassHierarchy,
    mode: Mode,
) -> bool {
    if is_type_var_placeholder(actual, hierarchy) || is_type_var_placeholder(expected, hierarchy) {
        return true;
    }
    if actual == expected && is_symbol_singleton_name(actual) {
        return true;
    }
    // `Symbol` is not assignable to `#ok`; nothing but `#ok` is.
    if is_symbol_singleton_name(expected) {
        return false;
    }
    if actual == expected {
        return arguments_assignable(actual, actual_args, expected_args, hierarchy);
    }
    // D9: any known class is an instance of `Class` while class literals still
    // infer as their class name; goes with step 4j.
    if expected == "Class" && instance_class_known(actual, hierarchy) && mode.is_lenient() {
        return true;
    }
    if !instance_class_known(actual, hierarchy) || !instance_class_known(expected, hierarchy) {
        return mode.is_lenient();
    }
    class_is_below(actual, expected, hierarchy)
}

/// The type arguments of two same-class types, slot by slot. A bare side is
/// gradual (`Array` stands for any `Array(_)`) and so is an arity mismatch,
/// except for a positional tuple, whose arity is its shape (BT-4220).
fn arguments_assignable(
    class: &str,
    actual_args: &[InferredType],
    expected_args: &[InferredType],
    hierarchy: &ClassHierarchy,
) -> bool {
    if class == "Tuple"
        && !actual_args.is_empty()
        && !expected_args.is_empty()
        && actual_args.len() != expected_args.len()
    {
        return false;
    }
    if actual_args.is_empty()
        || expected_args.is_empty()
        || actual_args.len() != expected_args.len()
    {
        return true;
    }
    // Arguments are always compared leniently, as `type_args_match` does.
    actual_args
        .iter()
        .zip(expected_args)
        .all(|(a, e)| assignable(a, e, hierarchy, Mode::Lenient))
}

/// [`assignable`] in [`Mode::Strict`] with variance (ADR 0068 Phase 2f,
/// `is_assignable_to_with_variance`): a covariant class (a sealed value
/// class) compares its arguments covariantly; anything else is the strict
/// rule.
pub(super) fn assignable_with_variance(
    actual: &InferredType,
    expected: &InferredType,
    hierarchy: &ClassHierarchy,
) -> bool {
    if let (
        InferredType::Known {
            class_name: actual_class,
            type_args: actual_args,
            ..
        },
        InferredType::Known {
            class_name: expected_class,
            type_args: expected_args,
            ..
        },
    ) = (actual, expected)
        && actual_class == expected_class
        && !actual_args.is_empty()
        && !expected_args.is_empty()
        && hierarchy.is_covariant_class(expected_class)
    {
        if actual_class == "Tuple" && actual_args.len() != expected_args.len() {
            return false;
        }
        return actual_args
            .iter()
            .zip(expected_args)
            .all(|(a, e)| assignable(a, e, hierarchy, Mode::Lenient));
    }
    assignable(actual, expected, hierarchy, Mode::Strict)
}

/// Is the declared return type `actual` an acceptable refinement of the
/// declared return type `expected` (BT-4175)? The structured form of
/// `is_return_type_refinement`.
///
/// Conservative (`true`) for what the nominal walk cannot judge without a
/// substitution context: a type variable, `Dynamic` (so `Self`), a protocol, a
/// set operator, anywhere inside either type. Otherwise a union actual needs
/// every member, a union expected some member, and the rest is the lenient
/// rule.
pub(super) fn return_refinement(
    actual: &InferredType,
    expected: &InferredType,
    hierarchy: &ClassHierarchy,
) -> bool {
    fn opaque(ty: &InferredType, hierarchy: &ClassHierarchy) -> bool {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => {
                is_type_var_placeholder(class_name, hierarchy)
                    || hierarchy.is_protocol_class(class_name)
                    || type_args.iter().any(|a| opaque(a, hierarchy))
            }
            InferredType::Union { members, .. } => members.iter().any(|m| opaque(m, hierarchy)),
            InferredType::Dynamic(_)
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. } => true,
            _ => false,
        }
    }
    if opaque(actual, hierarchy) || opaque(expected, hierarchy) {
        return true;
    }
    match (actual, expected) {
        (InferredType::Union { members, .. }, _) => members
            .iter()
            .all(|m| return_refinement(m, expected, hierarchy)),
        (_, InferredType::Union { members, .. }) => members
            .iter()
            .any(|m| return_refinement(actual, m, hierarchy)),
        _ => assignable(actual, expected, hierarchy, Mode::Lenient),
    }
}
