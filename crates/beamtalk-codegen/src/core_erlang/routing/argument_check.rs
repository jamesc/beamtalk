// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The declared-type → argument-check table of ADR 0160 decision 3: which
//! guard, if any, a generated argument check tests a stdlib parameter of a
//! given declared type with.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! The table is **one place**. It reuses the routing [`Guard`] of each row, so
//! the generated check, the type-pattern test and the direct-call guard cannot
//! disagree on what `Integer` means. It adds only what a routing row cannot
//! say: `Number` (no routing row; defined once here as the union of the
//! `Integer` and `Float` rows) and the explicit list of declared types that
//! get **no** guard, each with its reason ([`NoArgumentCheck`]).
//!
//! Phase 1a (BT-6206) builds this table and uses it nowhere else: the callee
//! prologue (BT-6207) and the call-site emitters (BT-6208) read it, so both
//! paths test a type the same way. No `.core` output changes with this file.
//!
//! The per-parameter facts that sit outside the table (a `_` prefix, the
//! `@unchecked` marker) are read from `MethodInfo`; [`argument_check_for_param`]
//! is the one function that folds them in.

// Phase 1a builds the table; BT-6207 and BT-6208 read it.
#![cfg_attr(not(test), allow(dead_code))]

use super::{Guard, RoutingRow};
use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;

/// How a generated argument check tests a parameter.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::core_erlang) enum ArgumentCheck {
    /// The routing row's own representation test.
    Guard(Guard),
    /// `is_number(X)`, that is `is_integer(X) orelse is_float(X)`: the
    /// `Integer` row's guard or the `Float` row's. Defined once, here; the
    /// `number_check_is_the_union_of_integer_and_float_rows` test pins it.
    ///
    /// Subject to the ADR 0116 exemption: a `Number` parameter whose
    /// semantics include the reflected `*FromNumber:` hooks is `@unchecked`
    /// (see [`NoArgumentCheck::NumberWithReflectedHooks`]).
    Number,
}

/// Why a declared type has no generated argument check. Every type that is
/// not guarded is listed with its reason (ADR 0160 decision 3, "No generated
/// guard"), so a new routing row or declared type cannot silently fall out of
/// the table.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::core_erlang) enum NoArgumentCheck {
    /// `A | B`, an intersection or a `\` difference, and the aliases that
    /// expand to a union (`TimeUnit`, `Timeout`, `RestartStrategy`). Left to
    /// hand-written checks.
    Union,
    /// A protocol type (`Printable`, `Comparable`): conformance needs a
    /// `respondsTo:` lookup, not a guard BIF.
    Protocol,
    /// `Character` is an integer at run time, so `is_integer` would accept
    /// any integer.
    Character,
    /// `Behaviour`: the test is a kind-of lookup, not a guard.
    Behaviour,
    /// A `Number` parameter carrying the ADR 0116 reflected hooks
    /// (`5 + aMoney` reaches `Money>>plusFromNumber:`): an `is_number` guard
    /// would break user numeric types, so it is `@unchecked`.
    NumberWithReflectedHooks,
    /// A generic type variable (`E`, `T`, `K`, `V`), `Object`, `Dynamic` or
    /// `Self`: accepts anything by definition.
    AnyValue,
    /// Actor, `Class`, `Metaclass`, supervisor and other tagged-map or
    /// tagged-tuple classes: the test is a class-table lookup or a nested
    /// `case`, not a guard.
    TaggedClass,
    /// A sealed tagged-map value class (`Array`, `Set`, `Bag`, `Interval`,
    /// `Result`, `DateTime`, …): needs its own renderer and a sealed-ness
    /// proof, out of v1.
    SealedTaggedValue,
    /// A routing row with no representation test (`ZlibStream`, `EtsTid`,
    /// `IoDevice`: plain references or pids at run time, no class guard can
    /// tell them apart).
    NoRepresentationTest,
    /// The parameter is marked `@unchecked(param)` (ADR 0160 §9) or is unused
    /// (`_`-prefixed, Rule A).
    Unchecked,
    /// A name the table does not know: a user class, or a stdlib class not
    /// yet listed. Never guarded (ADR 0160 decision 8).
    NotInTable,
}

/// Declared types the table lists as having no guard, by name. Everything
/// else that is not a routing-row class or `Number` is [`NoArgumentCheck::NotInTable`].
///
/// A routing row with a guard is *not* listed here: its [`RoutingRow::argument_check`]
/// is the entry. `tests::every_unguarded_entry_is_distinct_from_guarded_rows` keeps the
/// two lists disjoint.
const UNGUARDED_TYPES: &[(&str, NoArgumentCheck)] = &[
    ("TimeUnit", NoArgumentCheck::Union),
    ("Timeout", NoArgumentCheck::Union),
    ("RestartStrategy", NoArgumentCheck::Union),
    ("Printable", NoArgumentCheck::Protocol),
    ("Comparable", NoArgumentCheck::Protocol),
    ("Character", NoArgumentCheck::Character),
    ("Behaviour", NoArgumentCheck::Behaviour),
    ("Object", NoArgumentCheck::AnyValue),
    ("Dynamic", NoArgumentCheck::AnyValue),
    ("Self", NoArgumentCheck::AnyValue),
    ("Actor", NoArgumentCheck::TaggedClass),
    ("Class", NoArgumentCheck::TaggedClass),
    ("Metaclass", NoArgumentCheck::TaggedClass),
    ("Supervisor", NoArgumentCheck::TaggedClass),
    ("DynamicSupervisor", NoArgumentCheck::TaggedClass),
    ("Array", NoArgumentCheck::SealedTaggedValue),
    ("Set", NoArgumentCheck::SealedTaggedValue),
    ("Bag", NoArgumentCheck::SealedTaggedValue),
    ("Interval", NoArgumentCheck::SealedTaggedValue),
    ("Result", NoArgumentCheck::SealedTaggedValue),
    ("DateTime", NoArgumentCheck::SealedTaggedValue),
];

impl RoutingRow {
    /// The argument check of a parameter declared as this row's class, or the
    /// reason there is none (ADR 0160 decision 3).
    ///
    /// A row with a representation test is checked by it. `Character` is the
    /// one row with no guard on purpose; the others without one (`Class`,
    /// `Metaclass`, supervisors, `ErlangModule`, `ZlibStream`, `EtsTid`,
    /// `IoDevice`) have no single test.
    pub(in crate::core_erlang) fn argument_check(
        &self,
    ) -> std::result::Result<ArgumentCheck, NoArgumentCheck> {
        if let Some(guard) = self.guard {
            return Ok(ArgumentCheck::Guard(guard));
        }
        Err(match self.class {
            "Character" => NoArgumentCheck::Character,
            "Class" | "Metaclass" | "ErlangModule" | "Supervisor" | "DynamicSupervisor" => {
                NoArgumentCheck::TaggedClass
            }
            _ => NoArgumentCheck::NoRepresentationTest,
        })
    }
}

/// The argument check of a parameter declared as the class named `name`
/// (generic arguments already stripped), or the reason there is none.
///
/// `Number` is defined here once. A routing-row class (or an alias such as
/// `Nil`) answers its row's [`RoutingRow::argument_check`].
pub(in crate::core_erlang) fn argument_check_for_class(
    name: &str,
) -> std::result::Result<ArgumentCheck, NoArgumentCheck> {
    if name == "Number" {
        return Ok(ArgumentCheck::Number);
    }
    if let Some((_, reason)) = UNGUARDED_TYPES.iter().find(|(n, _)| *n == name) {
        return Err(*reason);
    }
    match super::rows()
        .iter()
        .find(|row| row.class == name || row.aliases.contains(&name))
    {
        Some(row) => row.argument_check(),
        None => Err(NoArgumentCheck::NotInTable),
    }
}

/// The argument check of a parameter with declared type `ty`.
///
/// A union, intersection or difference has none; a generic (`List(E)`,
/// `Block(Integer, Dynamic)`) is checked by its head only, as decision 3
/// states (element and block-arity types are not tested); a singleton type
/// has none (`NotInTable`); a bare single-uppercase-letter name is a generic
/// type variable.
pub(in crate::core_erlang) fn argument_check_for_type(
    ty: &DeclaredType,
) -> std::result::Result<ArgumentCheck, NoArgumentCheck> {
    match ty {
        DeclaredType::Simple(name) if is_type_variable(name) => Err(NoArgumentCheck::AnyValue),
        DeclaredType::Simple(name) => argument_check_for_class(name),
        DeclaredType::Generic { base, .. } => argument_check_for_class(base),
        DeclaredType::Union(_)
        | DeclaredType::Difference { .. }
        | DeclaredType::Intersection { .. } => Err(NoArgumentCheck::Union),
        DeclaredType::SelfType => Err(NoArgumentCheck::AnyValue),
        DeclaredType::Singleton(_)
        | DeclaredType::SelfClass
        | DeclaredType::ClassOf(_)
        | DeclaredType::Shape { .. } => Err(NoArgumentCheck::NotInTable),
    }
}

/// The argument check of one parameter of a method: its declared type's check
/// ([`argument_check_for_type`]) unless the per-parameter facts exempt it.
///
/// `ParamFacts` is what `MethodInfo` records (`param_names`, `unchecked_params`):
/// a `_`-prefixed name is unused (Rule A) and an `@unchecked` name is the
/// explicit opt-out. An `@unchecked` `Number` is the ADR 0116 exemption.
pub(in crate::core_erlang) fn argument_check_for_param(
    ty: Option<&DeclaredType>,
    param_name: &str,
    unchecked: bool,
) -> std::result::Result<ArgumentCheck, NoArgumentCheck> {
    let Some(ty) = ty else {
        return Err(NoArgumentCheck::AnyValue);
    };
    let check = argument_check_for_type(ty);
    if unchecked {
        return Err(match check {
            Ok(ArgumentCheck::Number) => NoArgumentCheck::NumberWithReflectedHooks,
            _ => NoArgumentCheck::Unchecked,
        });
    }
    if param_name.starts_with('_') {
        return Err(NoArgumentCheck::Unchecked);
    }
    check
}

/// A generic type variable: a single uppercase ASCII letter (`E`, `T`, `K`, `V`).
fn is_type_variable(name: &str) -> bool {
    let mut chars = name.chars();
    matches!((chars.next(), chars.next()), (Some(c), None) if c.is_ascii_uppercase())
}

#[cfg(test)]
mod tests;
