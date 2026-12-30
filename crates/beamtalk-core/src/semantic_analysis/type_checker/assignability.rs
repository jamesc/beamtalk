// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0161 (BT-6064 spec): the one type-compatibility rule, over
//! [`InferredType`].
//!
//! [`assignable_in`] answers "is a value of type `actual` accepted where
//! `expected` is declared?" on the structured type: a union is a
//! [`InferredType::Union`], never a `|` scanned out of a name; a type argument
//! is a type, never a re-parsed substring. Text is turned into an
//! [`InferredType`] once, by [`resolve_declared_boundary`], and never again.
//!
//! The rule is the reference of the BT-6064 differential
//! (`tests/bt6064_compat_differential.rs`) promoted, with the owner's
//! decisions D1–D12 (ADR 0161 § Decision 5) applied. Every production check
//! asks it (steps 4a–4h); the string rules it replaced (`is_type_compatible`,
//! `is_assignable_to`, …) were deleted in step 5 (BT-6319), and
//! `bt6313_assignable_snapshot` pins this rule against the independent
//! reference oracle.
//!
//! # Modes
//!
//! [`Mode::Lenient`] is the argument / return rule (the old `is_type_compatible`): a
//! class the hierarchy does not know is waved through. [`Mode::Strict`] is the
//! slot rule (the old `is_assignable_to`): there is no unknown-class escape.
//!
//! # What is judged where
//!
//! Every arm of the rule is structural; none re-enters a string rule.
//!
//! | Types | Arm |
//! |---|---|
//! | `Dynamic`, `Never`, unions | the head of [`assignable_in`] (D7, D8, D10) |
//! | map shapes (D1) | [`shape_arm`]: the key rules are `shape_to_shape_by`, shared with `shape_assignable`; a class-vs-class slot is the one `Known` arm below |
//! | `\`, `&` | [`set_operator_arm`]: `A \ B` is "fits `A` and is disjoint from `B`" over the [`class_order`](super::class_order) leaf, `A & B` is "fits every member"; the gradual rule comes first |
//! | class objects (D2) | [`class_object_arm`]: `C class` against `X class` is `C` below `X` (a protocol `X` by conformance, ADR 0144), against any other class it is the metaclass tower |
//! | protocols | the `Known` arm, when the [`TypeCx`] holds a registry: structural conformance, not the nominal walk |
//! | classes | [`known_in`] |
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
//! | D9 | the `Class` shortcut is gone (step 4j): a class literal infers `Meta`, an instance is not a `Class` |
//! | D10 | `Never` as actual is assignable in both modes; `Dynamic` is assignable to and from everything, `Never` included |
//! | D11 | a value typed `Object`, `Behaviour` or `Class` may be the class object a metatype parameter, return type or annotated variable asks for ([`may_hold_class_object`]; BT-6355, BT-7447); [`Mode::Strict`] itself, so a state slot, refuses it |
//! | D12 | a union in an expected type-argument slot is gradual for an extracted FFI spec ([`erase_union_type_args`]) and wherever a shape is compared with a typed `Dictionary` (exactly `Dictionary`, not a subclass); only top-level slots, the other slots and nested unions are still judged (BT-6355) |
//! | D13 | at a call's argument check only, a `Symbol` type-argument slot is accepted where the expected slot is a symbol literal or a union of them (`List(Symbol)` for `List(#a \| #b)`), as a bare `Symbol` is for such a parameter; a declared return, a local and a shape slot judge the slots as written ([`widen_symbol_literal_slots`], BT-6350, scoped BT-6320) |
//!
//! **DDD Context:** Semantic Analysis

use ecow::EcoString;

use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::Diagnostic;

use super::class_order::{Instance, class_is_below, classes_disjoint, instance_class_known};
use super::diagnostic_facts::ClassObjectType;
use super::shape_assignability::ShapeMismatch;
use super::validation::UnionArgCompat;
use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker, TypeStringContext, type_resolver};
use crate::semantic_analysis::type_checker::TypeCx;
use crate::semantic_analysis::type_checker::type_context::{Assumed, Judgement};

impl TypeChecker {
    /// Is a value declared `actual` accepted where `expected` is declared?
    /// Both are read once through [`resolve_declared_boundary`] (no alias
    /// table: an alias name is judged as any class name) and judged by
    /// [`assignable_in`] leniently, a protocol by conformance. For the callers
    /// outside the type checker that hold declared types only, e.g. trait
    /// expansion.
    pub(crate) fn declared_assignable(
        actual: &DeclaredType,
        expected: &DeclaredType,
        hierarchy: &ClassHierarchy,
        protocols: &ProtocolRegistry,
    ) -> bool {
        let read = |declared: &DeclaredType| {
            resolve_declared_boundary(declared, hierarchy, None, Some(protocols), None).0
        };
        assignable_in(
            &read(actual),
            &read(expected),
            &TypeCx::alias_free(hierarchy, protocols),
            Mode::Lenient,
        )
    }
}

impl TypeChecker {
    /// [`Self::declared_assignable`]'s counterpart for a declared return type:
    /// does `actual` refine `expected` ([`return_refinement`]), a protocol
    /// judged by conformance?
    pub(crate) fn declared_return_refines(
        actual: &DeclaredType,
        expected: &DeclaredType,
        hierarchy: &ClassHierarchy,
        protocols: &ProtocolRegistry,
    ) -> bool {
        let read = |declared: &DeclaredType| {
            resolve_declared_boundary(declared, hierarchy, None, Some(protocols), None).0
        };
        return_refinement(
            &read(actual),
            &read(expected),
            &TypeCx::alias_free(hierarchy, protocols),
        )
    }

    /// `diag`, which says that a value declared `actual` does not fit
    /// `expected`, with the protocol methods it lacks named in the hint
    /// (`with_missing_protocol_methods`), for the callers of
    /// [`Self::declared_assignable`].
    pub(crate) fn with_missing_declared_methods(
        diag: Diagnostic,
        actual: &DeclaredType,
        expected: &DeclaredType,
        hierarchy: &ClassHierarchy,
        protocols: &ProtocolRegistry,
    ) -> Diagnostic {
        let read = |declared: &DeclaredType| {
            resolve_declared_boundary(declared, hierarchy, None, Some(protocols), None).0
        };
        Self::with_missing_methods_in(
            diag,
            &read(actual),
            &read(expected),
            &TypeCx::alias_free(hierarchy, protocols),
        )
    }
}

/// Which unknown-class rule [`assignable_in`] applies.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Mode {
    /// Argument and return rule: a class unknown to the hierarchy is
    /// compatible.
    Lenient,
    /// Slot rule: no unknown-class escape.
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
/// `Self` resolves to `receiver` when one is given (the static receiver type
/// the declaration is read against, so a nested `Result(Self, Error)` keeps the
/// full receiver), and otherwise to `Dynamic(SelfUnresolved)` (an unresolved
/// receiver is opaque: D3). `Nil`
/// and the lowercase `nil`/`true`/`false` to their classes (D4), a `X class`
/// of a registered protocol to a protocol metatype (ADR 0144). The rule never
/// re-parses what this returns.
pub(super) fn resolve_declared_boundary(
    declared: &DeclaredType,
    hierarchy: &ClassHierarchy,
    aliases: Option<&AliasRegistry>,
    protocols: Option<&ProtocolRegistry>,
    receiver: Option<&InferredType>,
) -> (InferredType, Vec<EcoString>) {
    let mut subst = type_resolver::SubstitutionMap::new();
    if let Some(receiver) = receiver {
        subst.insert("Self".into(), receiver.clone());
    }
    type_resolver::resolve_declared_type_in_with_alias_deps(
        declared,
        &subst,
        protocols,
        aliases,
        TypeStringContext::Declared,
        Some(hierarchy),
    )
}

/// [`assignable_in`] for the tests that need neither an alias table nor
/// protocols. The checker judges with `assignable_in` and its
/// [`TypeChecker::cx`](super::TypeChecker), which lends both.
#[cfg(test)]
pub(super) fn assignable_alias_free(
    actual: &InferredType,
    expected: &InferredType,
    hierarchy: &ClassHierarchy,
    mode: Mode,
) -> bool {
    assignable_in(actual, expected, &TypeCx::new(hierarchy, None), mode)
}

/// The coinductive step of [`assignable_in`] for a pair with an alias
/// reference on either side (ADR 0164 §4, Amadio–Cardelli): equal references
/// are assignable; a pair assumed on the current derivation path, or judged
/// `true` under it, holds; a pair proven false earlier in the query fails;
/// otherwise the pair is assumed while both sides are head-normalised and
/// judged. A pair that turns out false takes along every `true` reached since
/// it was assumed, so an assumption that failed answers nothing later.
fn alias_arm(actual: &InferredType, expected: &InferredType, cx: &TypeCx<'_>, mode: Mode) -> bool {
    if actual == expected {
        return true;
    }
    match cx.assume(actual, expected, Judgement::Assignable(mode)) {
        Assumed::Holds => true,
        Assumed::Refuted => false,
        Assumed::Pushed => {
            let holds = assignable_in(&cx.head_normal(actual), &cx.head_normal(expected), cx, mode);
            cx.discharge(holds);
            holds
        }
    }
}

/// Is a value of type `actual` accepted where `expected` is declared? See the
/// module doc for the modes and the decisions this applies; the [`TypeCx`]
/// holds the hierarchy, the protocols and the alias table it reads.
pub(super) fn assignable_in(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
    mode: Mode,
) -> bool {
    use InferredType::{
        AliasRef, Dynamic, Intersection, Known, Meta, Negation, Never, ProtocolMeta, Shape,
        Singleton, TypeVar, Union,
    };
    match (actual, expected) {
        (Dynamic(_) | Never, _) | (_, Dynamic(_)) => true,
        // ADR 0164 §4: a recursive alias reference is judged coinductively,
        // on its head-normal form under the assumptions of the current
        // derivation path. Settled here, so no arm below, and no helper they
        // call, sees one at the top.
        (AliasRef { .. }, _) | (_, AliasRef { .. }) => alias_arm(actual, expected, cx, mode),
        // A symbol singleton is below only itself and `Symbol`'s ancestors: no
        // class is below it, and a class object is no singleton.
        (_, Never)
        | (Known { .. }, Singleton { .. })
        | (Singleton { .. }, Meta { .. } | ProtocolMeta { .. }) => false,
        (Union { members, .. }, _) => members.iter().all(|m| assignable_in(m, expected, cx, mode)),
        (_, Union { members, .. }) => fits_a_member(actual, members, |value, member| {
            assignable_in(value, member, cx, mode)
        }),
        (Shape { .. }, _) | (_, Shape { .. }) => shape_arm(actual, expected, cx),
        (Negation { .. } | Intersection { .. }, _) | (_, Negation { .. } | Intersection { .. }) => {
            set_operator_arm(actual, expected, cx, mode)
        }
        (Meta { .. } | ProtocolMeta { .. }, _) => class_object_arm(actual, expected, cx, mode),
        // A type variable is gradual on either side (D5).
        (TypeVar { .. }, _) | (_, TypeVar { .. }) => true,
        // An instance is never a class object (every other expected type is
        // settled above), unless it is gradual: in the lenient mode a class the
        // hierarchy does not know, or a class a class object may itself be an
        // instance of (`Object`, `Behaviour`, `Class`: a value typed so can
        // hold the `Transport class` a parameter asks for, BT-6355). `Integer`
        // or any other class that is not above `Class` still cannot.
        (Known { class_name, .. }, Meta { .. } | ProtocolMeta { .. }) => {
            mode.is_lenient()
                && (!instance_class_known(Instance::Class(class_name), cx.hierarchy())
                    || may_hold_class_object(class_name, cx.hierarchy()))
        }
        // A symbol singleton is a `Symbol`: below itself and `Symbol`'s
        // ancestors, below no other singleton, and nothing but it is below it.
        (Singleton { name: a, .. }, Singleton { name: e, .. }) => a == e,
        (
            Singleton { .. },
            Known {
                class_name,
                type_args,
                ..
            },
        ) => known_in("Symbol", &[], class_name, type_args, cx, mode),
        (
            Known {
                class_name: actual_class,
                type_args: actual_args,
                ..
            },
            Known {
                class_name: expected_class,
                type_args: expected_args,
                ..
            },
        ) => known_in(
            actual_class,
            actual_args,
            expected_class,
            expected_args,
            cx,
            mode,
        ),
    }
}

/// D11: whether a value typed `class_name` may be a class object, because a
/// class object is an instance of it: `Class` and the classes above it
/// (`Behaviour`, `Object`, `ProtoObject`).
pub(super) fn may_hold_class_object(class_name: &str, hierarchy: &ClassHierarchy) -> bool {
    hierarchy.is_subclass_of("Class", class_name)
}

/// Whether `value`, itself no union, fits a union of `members` where `fits`
/// judges it against one: some member takes it, or it is `Boolean` and each of
/// its two values has a member.
pub(super) fn fits_a_member(
    value: &InferredType,
    members: &[InferredType],
    fits: impl Fn(&InferredType, &InferredType) -> bool,
) -> bool {
    let some_member = |value: &InferredType| members.iter().any(|member| fits(value, member));
    some_member(value) || boolean_values(value).is_some_and(|values| values.iter().all(some_member))
}

/// `Boolean` split into the classes of its only two values: a union that takes
/// each (`True | False | Symbol`, as an Erlang spec spells them) takes it.
pub(super) fn boolean_values(ty: &InferredType) -> Option<[InferredType; 2]> {
    match ty {
        InferredType::Known { class_name, .. }
            if WellKnownClass::from_str(class_name) == Some(WellKnownClass::Boolean) =>
        {
            Some([InferredType::known("True"), InferredType::known("False")])
        }
        _ => None,
    }
}

/// A value the open-world and gradual rules never reject (ADR 0100): a type
/// variable, or a class the hierarchy does not know. (`Dynamic`, `Never` and
/// unions are settled before any arm asks.)
fn is_gradual(ty: &InferredType, cx: &TypeCx<'_>) -> bool {
    match ty {
        InferredType::TypeVar { .. } => true,
        InferredType::Known { class_name, .. } => {
            !instance_class_known(Instance::Class(class_name), cx.hierarchy())
        }
        _ => false,
    }
}

/// `Known` against `Known`: type variables are gradual, a protocol is judged by
/// conformance, singletons are below `Symbol`, the same class compares its
/// arguments, otherwise the hierarchy.
fn known_in(
    actual: &str,
    actual_args: &[InferredType],
    expected: &str,
    expected_args: &[InferredType],
    cx: &TypeCx<'_>,
    mode: Mode,
) -> bool {
    let hierarchy = cx.hierarchy();
    if let Some(registry) = cx.protocols() {
        if cx.names_protocol(expected) {
            return conforms_to(actual, expected, registry, cx);
        }
        // A protocol-typed value is *some* conformer: it fits `Object` and its
        // ancestors, but no conformer is provably any narrower class.
        if cx.names_protocol(actual) {
            return known_in("Object", &[], expected, expected_args, cx, mode);
        }
    }
    if actual == expected {
        return arguments_assignable(actual, actual_args, expected_args, cx);
    }
    let (actual, expected_class) = (Instance::Class(actual), Instance::Class(expected));
    if !instance_class_known(actual, hierarchy) || !instance_class_known(expected_class, hierarchy)
    {
        return mode.is_lenient();
    }
    class_is_below(actual, expected_class, hierarchy)
}

/// Whether the class `actual` (or, for a protocol-typed value, the protocol)
/// conforms to the protocol `protocol` by the one structural rule
/// (`ProtocolRegistry::check_conformance`; a protocol value by
/// `subsumes_conformance_to`).
fn conforms_to(actual: &str, protocol: &str, registry: &ProtocolRegistry, cx: &TypeCx<'_>) -> bool {
    if cx.names_protocol(actual) {
        return match (registry.get(actual), registry.get(protocol)) {
            (Some(value), Some(declared)) => {
                value.subsumes_conformance_to(declared, cx.hierarchy())
            }
            _ => false,
        };
    }
    // A singleton is a `Symbol`, not an unknown class the open-world gate would
    // wave through.
    registry
        .check_conformance(actual, protocol, cx.hierarchy())
        .is_ok()
}

/// The type arguments of two same-class types, slot by slot. A bare side is
/// gradual (`Array` stands for any `Array(_)`) and so is an arity mismatch,
/// except for a positional tuple, whose arity is its shape (BT-4220).
///
/// A `Block`'s parameter slots are contravariant (ADR 0147, BT-6545): a
/// `Block(Object, Boolean)` is accepted where a `Block(Integer, Boolean)` is
/// expected. Only the result (the last slot) is covariant. A parameter slot
/// that holds a shape is judged contravariantly only (ADR 0147). Any other
/// parameter slot also keeps accepting the narrower direction, as before: the
/// stdlib declares loose handler slots (`on:do:` takes `Block(Object, Object)`,
/// `to:by:do:` `Block(Number, Object)`) that idiomatic code passes narrower
/// blocks to, and rejecting those would be a false positive. This is a
/// deliberate design decision (BT-6554), not a gap: the one handler slot
/// checked tightly is `on:do:`, by its own rule in
/// `TypeChecker::infer_args_for_on_do` (the parameter type follows the
/// exception class).
fn arguments_assignable(
    class: &str,
    actual_args: &[InferredType],
    expected_args: &[InferredType],
    cx: &TypeCx<'_>,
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
    let last = actual_args.len() - 1;
    // Arguments are always compared leniently, as `assignable` does.
    actual_args
        .iter()
        .zip(expected_args)
        .enumerate()
        .all(|(i, (a, e))| {
            if class == "Block" && i < last {
                argument_slot_assignable(e, a, cx)
                    || (!(a.contains_shape(cx) || e.contains_shape(cx))
                        && argument_slot_assignable(a, e, cx))
            } else {
                argument_slot_assignable(a, e, cx)
            }
        })
}

/// `ty` judged by its class alone: a `Known`, or what is left of one, without
/// its type arguments, any other type as it is. A list literal argument
/// (BT-4385, judged element by element) and the slot sites of
/// `construction.rs` compare this way; a bare argument's type arguments are
/// compared (BT-6350).
pub(super) fn class_only(ty: &InferredType) -> InferredType {
    match ty {
        InferredType::Known { class_name, .. } => InferredType::known(class_name.clone()),
        InferredType::Negation {
            base,
            excluded,
            provenance,
        } => InferredType::Negation {
            base: Box::new(class_only(base)),
            excluded: excluded.clone(),
            provenance: provenance.clone(),
        },
        other => other.clone(),
    }
}

/// How a value judged as one class is named: its own name, or for what is left
/// of a class (`Symbol \ #a`), which is judged like the class, the type as
/// written. `None` for a type that is no single class.
pub(super) fn judged_name(ty: &InferredType) -> Option<EcoString> {
    ty.source_name()
        .or_else(|| matches!(ty, InferredType::Negation { .. }).then(|| ty.display_annotation()))
}

/// The class slot of a shape judgement: is an instance of the class named
/// `actual` accepted where the class named `expected` is declared, leniently?
/// What `shape_assignable` asks for a `Known` pair and `Dictionary` against a
/// shape, with the type arguments judged by the caller.
pub(super) fn class_slot_assignable(actual: &str, expected: &str, cx: &TypeCx<'_>) -> bool {
    assignable_in(
        &InferredType::known(actual),
        &InferredType::known(expected),
        cx,
        Mode::Lenient,
    )
}

/// One type-argument slot: [`assignable_in`], leniently, except that a union
/// `actual` with a member that is no plain class (`Dynamic`, `Never`, a
/// metatype, a nested union) is skipped whole — it cannot be judged without
/// risking a false positive, as `classify_union_members` skips a top-level one.
/// A recursive alias reference is judged like a plain class (ADR 0164 §4): its
/// assignability is decided by unfolding, never by a guess.
pub(super) fn argument_slot_assignable(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
) -> bool {
    if let InferredType::Union { members, .. } = actual
        && members.iter().any(|m| {
            !matches!(
                m,
                InferredType::Known { .. }
                    | InferredType::Singleton { .. }
                    | InferredType::Negation { .. }
                    | InferredType::TypeVar { .. }
                    | InferredType::AliasRef { .. }
            )
        })
    {
        return true;
    }
    assignable_in(actual, expected, cx, Mode::Lenient)
}

/// `expected` with each symbol-literal type argument (`#a`, `#a | #b`, a
/// symbol-union alias) widened to `Symbol` where the matching type argument of
/// an `actuals` member is `Symbol`, or what an arm left of it (D13). Only a
/// call's argument check asks for it: a `List(Symbol)` value may be passed
/// where a `List(#a | #b)` is declared, as a bare `Symbol` is for a
/// symbol-union parameter, while a declared return, a local or a shape slot
/// judge the slots as written, and a slot that is itself a wrong literal
/// (`List(#c)`) is still judged.
pub(super) fn widen_symbol_literal_slots(
    expected: &InferredType,
    actuals: &[&InferredType],
) -> InferredType {
    fn is_symbol_literal_type(ty: &InferredType) -> bool {
        match ty {
            InferredType::Singleton { .. } => true,
            InferredType::Union { members, .. } => members.iter().all(is_symbol_literal_type),
            _ => false,
        }
    }
    /// Whether `actual` is a `Symbol` that may be one of the `literals`: the
    /// bare class, or what is left of it (`Symbol \ #a`) unless every literal
    /// was taken off.
    fn may_be_a_literal(actual: &InferredType, literals: &InferredType) -> bool {
        fn members(ty: &InferredType) -> &[InferredType] {
            match ty {
                InferredType::Union { members, .. } => members,
                other => std::slice::from_ref(other),
            }
        }
        match actual {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => class_name == "Symbol" && type_args.is_empty(),
            InferredType::Negation { base, excluded, .. } => {
                may_be_a_literal(base, literals)
                    && members(literals)
                        .iter()
                        .any(|literal| !members(excluded).contains(literal))
            }
            _ => false,
        }
    }
    fn widen(ty: &InferredType, actuals: &[&InferredType]) -> InferredType {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                provenance,
            } if !type_args.is_empty() => {
                // The actuals of this class whose slots line up with ours.
                let aligned: Vec<&[InferredType]> = actuals
                    .iter()
                    .filter_map(|actual| match actual {
                        InferredType::Known {
                            class_name: a,
                            type_args: a_args,
                            ..
                        } if a == class_name && a_args.len() == type_args.len() => {
                            Some(a_args.as_slice())
                        }
                        _ => None,
                    })
                    .collect();
                let args = type_args
                    .iter()
                    .enumerate()
                    .map(|(i, arg)| {
                        let slot_actuals: Vec<&InferredType> =
                            aligned.iter().map(|a| &a[i]).collect();
                        if is_symbol_literal_type(arg) {
                            if slot_actuals.iter().any(|a| may_be_a_literal(a, arg)) {
                                InferredType::known("Symbol")
                            } else {
                                arg.clone()
                            }
                        } else {
                            widen(arg, &slot_actuals)
                        }
                    })
                    .collect();
                InferredType::Known {
                    class_name: class_name.clone(),
                    type_args: args,
                    provenance: provenance.clone(),
                }
            }
            InferredType::Union {
                members,
                provenance,
            } => InferredType::Union {
                members: members.iter().map(|m| widen(m, actuals)).collect(),
                provenance: provenance.clone(),
            },
            other => other.clone(),
        }
    }
    widen(expected, actuals)
}

/// `ty` with each union type argument replaced by `Dynamic`.
///
/// A union in an *expected* type-argument slot is not judged where the expected
/// type is an extracted approximation (an FFI `-spec`'s `connect_option()`):
/// that slot is gradual, as it was before ADR 0161. Every other slot
/// (`List(Integer)`, the key of `Dictionary(Integer, A | B)`) is still
/// compared. [`shape_assignability`](super::shape_assignability) leaves the same
/// slot unjudged where a shape meets a typed `Dictionary`. BT-6355.
pub(super) fn erase_union_type_args(ty: &InferredType) -> InferredType {
    match ty {
        InferredType::Known {
            class_name,
            type_args,
            provenance,
        } if type_args
            .iter()
            .any(|arg| matches!(arg, InferredType::Union { .. })) =>
        {
            InferredType::Known {
                class_name: class_name.clone(),
                type_args: type_args
                    .iter()
                    .map(|arg| match arg {
                        InferredType::Union { .. } => {
                            InferredType::Dynamic(super::DynamicReason::Unknown)
                        }
                        other => other.clone(),
                    })
                    .collect(),
                provenance: provenance.clone(),
            }
        }
        InferredType::Union { members, .. } => InferredType::union_of(
            &members
                .iter()
                .map(erase_union_type_args)
                .collect::<Vec<_>>(),
        ),
        other => other.clone(),
    }
}

/// A map shape (`#{#a => Integer}`, ADR 0147) on either side. `shape_assignable`'s
/// rules, with the class-vs-class slot judged by [`known_in`] rather than by a
/// string rule: shape to shape by key (`shape_to_shape_by`), shape to class by
/// its `Dictionary(K, V)` view, class to shape only for a gradual `Dictionary`,
/// and a shape against anything else is a mismatch. The slot is judged
/// leniently, as `shape_assignable` always did.
fn shape_arm(actual: &InferredType, expected: &InferredType, cx: &TypeCx<'_>) -> bool {
    use InferredType::{Known, Shape};
    let hierarchy = cx.hierarchy();
    match (actual, expected) {
        (
            Shape {
                fields: actual_fields,
                open: actual_open,
                ..
            },
            Shape {
                fields: expected_fields,
                open: expected_open,
                ..
            },
        ) => TypeChecker::shape_to_shape_by(
            actual_fields,
            *actual_open,
            expected_fields,
            *expected_open,
            &|a, e| {
                if assignable_in(a, e, cx, Mode::Lenient) {
                    Ok(())
                } else {
                    Err(ShapeMismatch::Incompatible)
                }
            },
        )
        .is_ok(),
        (Shape { .. }, InferredType::TypeVar { .. })
        | (InferredType::TypeVar { .. }, Shape { .. }) => true,
        (Shape { .. }, Known { .. }) => actual.dictionary_view().is_some_and(|view| {
            assignable_in(&view, &erase_union_type_args(expected), cx, Mode::Lenient)
        }),
        (
            Known {
                class_name,
                type_args,
                ..
            },
            Shape { .. },
        ) => {
            // Only a `Dictionary` (gradually) can stand in for a shape.
            let dictionary = InferredType::known("Dictionary");
            let nominal = assignable_in(
                &InferredType::known(class_name.clone()),
                &dictionary,
                cx,
                Mode::Lenient,
            );
            if !nominal
                || (class_name != "Dictionary"
                    && hierarchy.has_class(class_name)
                    && !hierarchy.is_subclass_of(class_name, "Dictionary"))
            {
                return false;
            }
            // The gradual generics rule: a bare `Dictionary`, or one with a
            // `Dynamic` or type-variable argument, is accepted; a fully typed
            // `Dictionary(K, V)` is not.
            type_args.is_empty()
                || type_args
                    .iter()
                    .any(|a| matches!(a, InferredType::Dynamic(_) | InferredType::TypeVar { .. }))
        }
        // A shape against a class object, a set operator or anything else.
        _ => false,
    }
}

/// `value ∩ other = ∅`: no instance is of both. A union is disjoint when every
/// member is; a `\` by its base or by what it removed; an `&` when any member
/// is; two classes by the [`class_order`](super::class_order) leaf.
pub(super) fn disjoint(value: &InferredType, other: &InferredType, cx: &TypeCx<'_>) -> bool {
    use InferredType::{Intersection, Negation, Union};
    match (value, other) {
        (Union { members, .. }, _) => members.iter().all(|m| disjoint(m, other, cx)),
        (_, Union { members, .. }) => members.iter().all(|m| disjoint(value, m, cx)),
        (Negation { base, excluded, .. }, _) => {
            disjoint(base, other, cx) || assignable_in(other, excluded, cx, Mode::Lenient)
        }
        (_, Negation { base, excluded, .. }) => {
            disjoint(value, base, cx) || assignable_in(value, excluded, cx, Mode::Lenient)
        }
        (Intersection { members, .. }, _) => members.iter().any(|m| disjoint(m, other, cx)),
        (_, Intersection { members, .. }) => members.iter().any(|m| disjoint(value, m, cx)),
        _ => match (instance_class(value), instance_class(other)) {
            // A protocol is a synthetic class in the hierarchy, but conformance is
            // structural: a class and a protocol it conforms to overlap, and one
            // it does not conform to is not provably disjoint (open world).
            (Some(x), Some(y)) => {
                let names_protocol = |i: Instance<'_>| match i {
                    Instance::Class(name) => cx.names_protocol(name),
                    Instance::Singleton(_) => false,
                };
                !names_protocol(x) && !names_protocol(y) && classes_disjoint(x, y, cx.hierarchy())
            }
            _ => false,
        },
    }
}

/// The class a type's instances belong to: the class itself, `Dictionary` for
/// a map shape, `Class` for a class object.
fn instance_class(ty: &InferredType) -> Option<Instance<'_>> {
    match ty {
        InferredType::Known { class_name, .. } => Some(Instance::Class(class_name)),
        InferredType::Singleton { name, .. } => Some(Instance::Singleton(name)),
        InferredType::Shape { .. } => Some(Instance::Class("Dictionary")),
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => {
            Some(Instance::Class("Class"))
        }
        _ => None,
    }
}

/// A `\` or `&` type on either side (ADR 0102), judged by what they mean
/// rather than by the name their rendering would be: always leniently
/// (`set_operator_accepts` never had an unknown-class escape to take away),
/// and a gradual value fits first (ADR 0100).
///
/// - `value <: base \ excluded` iff `value <: base` and `value` is disjoint
///   from `excluded`.
/// - `value <: A & B` iff it fits every member (a protocol member by
///   conformance, when the [`TypeCx`] has a registry).
/// - A `base \ excluded` value is judged by its base; an `A & B` value fits
///   when one of its class members does, or when it has none (only protocols:
///   not provably unfit).
fn set_operator_arm(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
    mode: Mode,
) -> bool {
    use InferredType::{Intersection, Negation};
    if is_gradual(actual, cx) {
        return true;
    }
    match (actual, expected) {
        (_, Negation { base, excluded, .. }) => {
            assignable_in(actual, base, cx, Mode::Lenient) && disjoint(actual, excluded, cx)
        }
        (_, Intersection { members, .. }) => members
            .iter()
            .all(|m| assignable_in(actual, m, cx, Mode::Lenient)),
        (Negation { base, .. }, _) => assignable_in(base, expected, cx, mode),
        (Intersection { members, .. }, _) => {
            let mut own = members
                .iter()
                .filter(|m| matches!(m, InferredType::Known { class_name, .. } if !cx.names_protocol(class_name)))
                .peekable();
            own.peek().is_none() || own.any(|m| assignable_in(m, expected, cx, mode))
        }
        _ => false,
    }
}

/// A class object (`C class`, `P class`) flowing into `expected`
/// (`metatype_assignable`, BT-4199). `expected` is neither a union (some
/// member accepting it is the union arm) nor a set operator.
///
/// - `X class` (class `X`): `C` is `X` or below it, judged strictly. A type
///   variable `X` accepts any class object.
/// - `X class` (protocol `X`, ADR 0144): a class `C` conforms to `X` (and is
///   not itself a protocol literal, and answers `X`'s returns); a protocol
///   metatype `P class` when `P` subsumes `X`.
/// - Any other class: the class object is modelled as `Class` (or `Protocol`
///   for a protocol literal), walked by the metaclass tower in the caller's
///   mode (ADR 0083).
fn class_object_arm(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
    mode: Mode,
) -> bool {
    let Some(value) = ClassObjectType::of(actual) else {
        return false;
    };
    let hierarchy = cx.hierarchy();
    let declared_class_object = |declared: &str| -> bool {
        if let Some(registry) = cx
            .protocols()
            .filter(|r| TypeChecker::is_protocol_type(declared, hierarchy, r))
        {
            return match value {
                // A protocol literal is the protocol object, not the class
                // object of a conformer.
                ClassObjectType::Class(class) => {
                    !registry.has_protocol(class)
                        && registry
                            .check_conformance(class, declared, hierarchy)
                            .is_ok()
                        && registry
                            .conformance_return_type_mismatches(class, declared, hierarchy)
                            .is_empty()
                }
                ClassObjectType::Protocol(protocol) => {
                    match (registry.get(protocol), registry.get(declared)) {
                        (Some(value), Some(declared)) => {
                            value.subsumes_conformance_to(declared, hierarchy)
                        }
                        _ => false,
                    }
                }
            };
        }
        match value {
            ClassObjectType::Class(class) => assignable_in(
                &InferredType::known(class.clone()),
                &InferredType::known(declared),
                cx,
                Mode::Strict,
            ),
            // The class object of *some* conformer is not provably a subclass
            // of any one named class.
            ClassObjectType::Protocol(_) => false,
        }
    };
    match expected {
        // `T class`, `T` a class type parameter: any class object fits, as for
        // a bare type variable. The resolver decides what names one.
        InferredType::Meta { class_name, .. }
            if matches!(
                type_resolver::resolve_bare_declared_name(class_name, hierarchy),
                InferredType::TypeVar { .. }
            ) =>
        {
            true
        }
        InferredType::Meta { class_name, .. } => declared_class_object(class_name),
        InferredType::ProtocolMeta { protocol_name, .. } => declared_class_object(protocol_name),
        // A type variable accepts any class object.
        InferredType::TypeVar { .. } => true,
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => {
            let runtime_class = match value {
                ClassObjectType::Class(name)
                    if cx.protocols().is_some_and(|r| r.has_protocol(name)) =>
                {
                    "Protocol"
                }
                // A class object conforms to a protocol by its class side, the
                // rule for an argument (`check_protocol_argument_conformance`).
                // Which class a `P class` value is, is unknown: not refused.
                _ if cx.names_protocol(class_name)
                    && let Some(registry) = cx.protocols() =>
                {
                    return match value {
                        ClassObjectType::Class(name) => registry
                            .check_class_side_conformance(name, class_name, cx.hierarchy())
                            .is_ok(),
                        ClassObjectType::Protocol(_) => true,
                    };
                }
                _ => "Class",
            };
            known_in(runtime_class, &[], class_name, type_args, cx, mode)
        }
        _ => false,
    }
}

/// [`assignable_in`] in [`Mode::Strict`] with variance (ADR 0068 Phase 2f,
/// `assignable_with_variance`): a covariant class (a sealed value
/// class) compares its arguments covariantly, a protocol-typed argument by
/// conformance; anything else is the strict rule.
pub(super) fn assignable_with_variance(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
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
        && cx.hierarchy().is_covariant_class(expected_class)
    {
        if actual_class == "Tuple" && actual_args.len() != expected_args.len() {
            return false;
        }
        return actual_args
            .iter()
            .zip(expected_args)
            .all(|(a, e)| assignable_in(a, e, cx, Mode::Lenient));
    }
    assignable_in(actual, expected, cx, Mode::Strict)
}

/// Is the declared return type `actual` an acceptable refinement of the
/// declared return type `expected` (BT-4175)? The structured form of
/// `is_return_type_refinement`.
///
/// Conservative (`true`) for what cannot be judged without a substitution
/// context: a type variable, `Dynamic` (so `Self`) or a class object, anywhere
/// inside either type. A protocol is judged by conformance, and a set operator
/// by its operands, when `cx` has the protocols; without them both are left
/// unjudged too. The rest is the lenient rule of [`assignable_in`].
pub(super) fn return_refinement(
    actual: &InferredType,
    expected: &InferredType,
    cx: &TypeCx<'_>,
) -> bool {
    fn opaque(ty: &InferredType, cx: &TypeCx<'_>) -> bool {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => {
                (cx.protocols().is_none() && cx.names_protocol(class_name))
                    || type_args.iter().any(|a| opaque(a, cx))
            }
            InferredType::Union { members, .. } => members.iter().any(|m| opaque(m, cx)),
            InferredType::Intersection { members, .. } => {
                cx.protocols().is_none() || members.iter().any(|m| opaque(m, cx))
            }
            InferredType::Negation { base, excluded, .. } => {
                cx.protocols().is_none() || opaque(base, cx) || opaque(excluded, cx)
            }
            // `Self`/`Self class` resolve to `Dynamic`; a class object (`X class`)
            // is left to the callers' metatype rule, as the string rule's contract
            // says ("`X class` ... answers `true`").
            InferredType::TypeVar { .. }
            | InferredType::Dynamic(_)
            | InferredType::Meta { .. }
            | InferredType::ProtocolMeta { .. } => true,
            _ => false,
        }
    }
    if opaque(actual, cx) || opaque(expected, cx) {
        return true;
    }
    assignable_in(actual, expected, cx, Mode::Lenient)
}

/// How well a union's members match `expected` (`classify_union_members` with
/// the structured rule as its predicate): the count that fit, the total, and
/// the rendered names of those that did not. `None` when a member is not a
/// plain class (`Dynamic`, `Never`, a metatype, a nested union), which the
/// caller skips rather than risk a false positive.
pub(super) fn classify_union_members_assignable(
    members: &[InferredType],
    expected: &InferredType,
    cx: &TypeCx<'_>,
    mode: Mode,
) -> Option<(usize, usize, Vec<EcoString>)> {
    classify_union_members_assignable_each(members, |_| expected.clone(), cx, mode)
}

/// [`classify_union_members_assignable`] where the expected type is asked for
/// per member: a call's D13 widening ([`widen_symbol_literal_slots`]) must see
/// one member's slots at a time, or a `Symbol` slot in one member would excuse
/// a wrong literal in another.
fn classify_union_members_assignable_each(
    members: &[InferredType],
    expected_for: impl Fn(&InferredType) -> InferredType,
    cx: &TypeCx<'_>,
    mode: Mode,
) -> Option<(usize, usize, Vec<EcoString>)> {
    TypeChecker::classify_union_members_with(members, |member, _| {
        assignable_in(member, &expected_for(member), cx, mode)
    })
}

/// [`classify_union_members_assignable`] as the argument check reads it
/// ([`UnionArgCompat`]), leniently.
pub(super) fn classify_union_arg_assignable(
    members: &[InferredType],
    expected: &InferredType,
    cx: &TypeCx<'_>,
) -> UnionArgCompat {
    union_arg_compat(classify_union_members_assignable(
        members,
        expected,
        cx,
        Mode::Lenient,
    ))
}

/// [`classify_union_arg_assignable`] with the expected type asked for per member
/// ([`classify_union_members_assignable_each`]).
pub(super) fn classify_union_arg_assignable_each(
    members: &[InferredType],
    expected_for: impl Fn(&InferredType) -> InferredType,
    cx: &TypeCx<'_>,
) -> UnionArgCompat {
    union_arg_compat(classify_union_members_assignable_each(
        members,
        expected_for,
        cx,
        Mode::Lenient,
    ))
}

fn union_arg_compat(classified: Option<(usize, usize, Vec<EcoString>)>) -> UnionArgCompat {
    let Some((compat, total, incompatible)) = classified else {
        return UnionArgCompat::Unclassifiable;
    };
    if compat == total {
        UnionArgCompat::AllCompatible
    } else {
        UnionArgCompat::SomeIncompatible {
            compat,
            incompatible,
        }
    }
}
