// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The structured reference (BT-6064, kept after ADR 0161 step 5): the
//! documented compatibility rules written once over [`InferredType`], with the
//! text parsed once at the boundary ([`DeclaredType::parse`] then
//! `resolve_declared_type_in`). It is independent of
//! [`assignable`](super::super::assignability::assignable) on purpose, so the
//! BT-6313 snapshot (`bt6313_assignable_snapshot.rs`) can check the one against
//! the other over a fixed universe. The string rules it was first measured
//! against, and the report-only differential and cost tests, are gone with
//! them.

// The reference spells each rule out arm by arm so it reads against the spec.
#![allow(
    clippy::cast_precision_loss,
    clippy::match_same_arms,
    clippy::too_many_lines,
    clippy::unnested_or_patterns,
    clippy::many_single_char_names
)]

use std::collections::BTreeSet;

use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::type_checker::TypeCx;

// ── the structured reference ────────────────────────────────────────────────

/// Mode of the reference: `lenient` waves a class unknown to the hierarchy
/// through; strict has no unknown-class escape.
pub(super) fn ref_assignable(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
    lenient: bool,
) -> bool {
    use InferredType::{
        AliasRef, Dynamic, Intersection, Known, Meta, Negation, Never, ProtocolMeta, Singleton,
        TypeVar, Union,
    };
    match (actual, expected) {
        // The reference predates recursive aliases (ADR 0164): gradual.
        (Dynamic(_), _)
        | (_, Dynamic(_))
        | (Never, _)
        | (AliasRef { .. }, _)
        | (_, AliasRef { .. }) => true,
        (_, Never) => false,
        (Union { members, .. }, _) => members
            .iter()
            .all(|m| ref_assignable(m, expected, h, lenient)),
        (_, Union { members, .. }) => members
            .iter()
            .any(|m| ref_assignable(actual, m, h, lenient)),
        _ if actual.contains_shape(&TypeCx::new(h, None))
            || expected.contains_shape(&TypeCx::new(h, None)) =>
        {
            TypeChecker::shape_assignable(actual, expected, &TypeCx::new(h, None)).is_ok()
        }
        (Negation { .. } | Intersection { .. }, _) | (_, Negation { .. } | Intersection { .. }) => {
            true // judged by `set_operator_accepts`, not by name rules
        }
        (ProtocolMeta { .. }, _) | (_, ProtocolMeta { .. }) => true,
        // A type variable is gradual on either side (D5).
        (TypeVar { .. }, _) | (_, TypeVar { .. }) => true,
        (
            Meta {
                class_name: a_cls, ..
            },
            Meta {
                class_name: e_cls, ..
            },
        ) => ref_assignable(
            &InferredType::known(a_cls.clone()),
            &InferredType::known(e_cls.clone()),
            h,
            lenient,
        ),
        // A class object is an instance of the metaclass tower.
        (Meta { .. }, Known { class_name, .. }) => h.is_subclass_of("Class", class_name),
        (Known { .. } | Singleton { .. }, Meta { .. }) | (Meta { .. }, Singleton { .. }) => false,
        // A singleton is judged by its source spelling, as the reference
        // has always judged one.
        (Singleton { name: a, .. }, Singleton { name: e, .. }) => {
            ref_known(&format!("#{a}"), &[], &format!("#{e}"), &[], h, lenient)
        }
        (
            Singleton { name: a, .. },
            Known {
                class_name: e_name,
                type_args: e_args,
                ..
            },
        ) => ref_known(&format!("#{a}"), &[], e_name, e_args, h, lenient),
        (
            Known {
                class_name: a_name,
                type_args: a_args,
                ..
            },
            Singleton { name: e, .. },
        ) => ref_known(a_name, a_args, &format!("#{e}"), &[], h, lenient),
        (
            Known {
                class_name: a_name,
                type_args: a_args,
                ..
            },
            Known {
                class_name: e_name,
                type_args: e_args,
                ..
            },
        ) => ref_known(a_name, a_args, e_name, e_args, h, lenient),
        // Unreachable: the shape guard above took every pair with a shape.
        (InferredType::Shape { .. }, _) | (_, InferredType::Shape { .. }) => false,
    }
}

fn is_singleton(name: &str) -> bool {
    name.starts_with('#') && !name.starts_with("#{")
}

fn ref_known(
    a: &str,
    a_args: &[InferredType],
    e: &str,
    e_args: &[InferredType],
    h: &ClassHierarchy,
    lenient: bool,
) -> bool {
    if a == e && is_singleton(a) {
        return true;
    }
    if is_singleton(e) {
        return false; // `Symbol` is not assignable to `#ok`
    }
    if is_singleton(a) {
        // a singleton is a `Symbol`
        return ref_known("Symbol", &[], e, e_args, h, lenient);
    }
    if a == e {
        return ref_args(a, a_args, e_args, h);
    }
    if !h.has_class(a) || !h.has_class(e) {
        return lenient;
    }
    h.is_subclass_of(a, e)
}

fn ref_args(
    base: &str,
    a_args: &[InferredType],
    e_args: &[InferredType],
    h: &ClassHierarchy,
) -> bool {
    let tuple = base == "Tuple";
    if tuple && !a_args.is_empty() && !e_args.is_empty() && a_args.len() != e_args.len() {
        return false;
    }
    if a_args.is_empty() || e_args.is_empty() || a_args.len() != e_args.len() {
        return true; // a bare side is gradual
    }
    let last = a_args.len() - 1;
    a_args.iter().zip(e_args).enumerate().all(|(i, (a, e))| {
        // BT-6545: a `Block`'s parameter slots are contravariant; the
        // narrower direction stays accepted (loose stdlib handler slots).
        ref_assignable(a, e, h, true)
            || (base == "Block" && i < last && ref_assignable(e, a, h, true))
    })
}

/// The variance-aware variant (`is_assignable_to_with_variance`): a covariant
/// class compares its arguments covariantly; anything else is `ref_assignable`
/// strict. Protocol-typed arguments are not modelled (the registry is empty).
pub(super) fn ref_variance(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
) -> bool {
    if let (
        InferredType::Known {
            class_name: a,
            type_args: a_args,
            ..
        },
        InferredType::Known {
            class_name: e,
            type_args: e_args,
            ..
        },
    ) = (actual, expected)
        && a == e
        && !a_args.is_empty()
        && !e_args.is_empty()
        && h.is_covariant_class(e)
    {
        if a == "Tuple" && a_args.len() != e_args.len() {
            return false;
        }
        return a_args
            .iter()
            .zip(e_args)
            .all(|(x, y)| ref_assignable(x, y, h, true));
    }
    ref_assignable(actual, expected, h, false)
}

pub(super) fn to_structured(text: &str, h: &ClassHierarchy) -> InferredType {
    resolve_declared_type_in_test(&DeclaredType::parse(text), h)
}

fn resolve_declared_type_in_test(dt: &DeclaredType, h: &ClassHierarchy) -> InferredType {
    type_resolver::resolve_declared_type_without_aliases(
        dt,
        &type_resolver::SubstitutionMap::new(),
        None,
        TypeStringContext::Declared,
        Some(h),
    )
}

// ── the universe ────────────────────────────────────────────────────────────

pub(super) fn collect_builtin_types(h: &ClassHierarchy, out: &mut BTreeSet<String>) {
    for (_, ci) in h.iter_classes() {
        for m in ci.methods.iter().chain(&ci.class_methods) {
            if let Some(r) = &m.return_type {
                out.insert(r.to_string());
            }
            for p in m.param_types.iter().flatten() {
                out.insert(p.to_string());
            }
        }
        for t in ci.state_types.values() {
            out.insert(t.to_string());
        }
    }
}

/// The shapes the past bugs came from (BT-4042, BT-4220, BT-4175, ADR 0147…).
pub(super) const SEEDS: &[&str] = &[
    "Nil",
    "nil",
    "UndefinedObject",
    "Integer | Nil",
    "Nil | Integer",
    "Array(Integer | String) | Nil",
    "Array(Integer | String)",
    "Array(Integer)",
    "Array(String)",
    "Array(Array(Integer))",
    "Array(Array(String))",
    "Array",
    "Tuple(Integer, String)",
    "Tuple(Integer, String, Symbol)",
    "Tuple",
    "#ok",
    "#error",
    "#ok | #error",
    "#ok | Nil",
    "Symbol",
    "Symbol | Nil",
    "Result(Integer, Error)",
    "Result(String, Error)",
    "Result(Integer, Error) | Nil",
    "Result(String, Error) | Nil",
    "#{#x => Integer}",
    "#{#x => Integer, #y => String}",
    "#{#x => Integer | Nil}",
    "#{#x => Integer} | Nil",
    "Dictionary(Symbol, Integer)",
    "Dictionary",
    "T",
    "E",
    "K",
    "V",
    "T | Nil",
    "List(T)",
    "List(E)",
    "Block(T, R)",
    "Block(Integer, String)",
    "Block",
    "Dynamic",
    "Never",
    "Self",
    "Self class",
    "Integer class",
    "Number class",
    "Object class",
    "Class",
    "Behaviour",
    "Integer | String",
    "String | Integer",
    "Integer | String | Nil",
    "Number",
    "Object",
    "Printable",
    "Comparable",
    "True",
    "False",
    "Boolean",
    "true",
    "false",
    "Integer  |  String",
];

// ── the differential ────────────────────────────────────────────────────────

/// A coarse kind of a structured type, for the group keys of the modes whose
/// cause is not one of D1–D13 (rules the string entry points do not have).
pub(super) fn kind(t: &InferredType, h: &ClassHierarchy) -> &'static str {
    match t {
        InferredType::Singleton { .. } => "singleton",
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => {
            if !type_args.is_empty() {
                "generic"
            } else if !h.has_class(class_name) {
                "unknown-class"
            } else {
                "class"
            }
        }
        InferredType::TypeVar { .. } => "typevar",
        InferredType::Union { .. } => "union",
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => "metatype",
        InferredType::Shape { .. } => "shape",
        InferredType::Dynamic(_) => "dynamic",
        InferredType::Never => "never",
        InferredType::Negation { .. } => "negation",
        InferredType::Intersection { .. } => "intersection",
        InferredType::AliasRef { .. } => "alias-ref",
    }
}

/// The class a type's instances belong to: the class itself, `Dictionary` for
/// a map shape, `Class` for a class object.
fn nominal(t: &InferredType) -> Option<EcoString> {
    match t {
        InferredType::Known { class_name, .. } => Some(class_name.clone()),
        InferredType::Singleton { name, .. } => Some(format!("#{name}").into()),
        InferredType::Shape { .. } => Some("Dictionary".into()),
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => Some("Class".into()),
        _ => None,
    }
}

/// `true` when `a` and `b` share no instance: unrelated classes under single
/// inheritance, or two different singletons.
fn disjoint(a: &InferredType, b: &InferredType, h: &ClassHierarchy) -> bool {
    let (Some(x), Some(y)) = (nominal(a), nominal(b)) else {
        return false;
    };
    let (x, y) = (x.as_str(), y.as_str());
    match (is_singleton(x), is_singleton(y)) {
        (true, true) => x != y,
        (true, false) => !h.is_subclass_of("Symbol", y) && !h.is_subclass_of(y, "Symbol"),
        (false, true) => !h.is_subclass_of("Symbol", x) && !h.is_subclass_of(x, "Symbol"),
        (false, false) => {
            h.has_class(x) && h.has_class(y) && !h.is_subclass_of(x, y) && !h.is_subclass_of(y, x)
        }
    }
}

/// Gradual values (ADR 0100): `Dynamic`, `Never`, a type variable, a class the
/// hierarchy does not know, or a union with such a member always fit.
fn gradual(t: &InferredType, h: &ClassHierarchy) -> bool {
    match t {
        InferredType::Dynamic(_) | InferredType::Never => true,
        InferredType::TypeVar { .. } => true,
        InferredType::Known { class_name, .. } => !h.has_class(class_name),
        InferredType::Union { members, .. } => members.iter().any(|m| gradual(m, h)),
        _ => false,
    }
}

/// Reference arm for `Negation` / `Intersection` declared types (what
/// `set_operator_accepts` decides), written from the type-theoretic meaning:
/// `value <: base \ excluded` iff `value <: base` and `value` is disjoint from
/// `excluded`; `value <: A & B` iff it fits both. Protocol members are not
/// modelled (no registry in this universe).
pub(super) fn ref_set_operator(
    value: &InferredType,
    declared: &InferredType,
    h: &ClassHierarchy,
) -> bool {
    if gradual(value, h) {
        return true;
    }
    match declared {
        InferredType::Negation { base, excluded, .. } => match value {
            InferredType::Union { members, .. } => {
                members.iter().all(|m| ref_set_operator(m, declared, h))
            }
            InferredType::Dynamic(_) | InferredType::Never => true,
            _ => ref_assignable(value, base, h, true) && disjoint(value, excluded, h),
        },
        InferredType::Intersection { members, .. } => {
            members.iter().all(|m| ref_assignable(value, m, h, true))
        }
        InferredType::Union { members, .. } => members.iter().any(|m| {
            if matches!(
                m,
                InferredType::Negation { .. } | InferredType::Intersection { .. }
            ) {
                ref_set_operator(value, m, h)
            } else {
                ref_assignable(value, m, h, true)
            }
        }),
        _ => ref_assignable(value, declared, h, true),
    }
}

/// Reference arm for a class object `C class` flowing into `declared`
/// (`metatype_assignable_to`): some member of a union accepts it; `X class`
/// accepts it when `C` is `X` or a subclass; any other class models the class
/// object as `Class` (the metaclass tower); a type variable accepts it.
/// Protocol metatypes need the registry and are not modelled.
pub(super) fn ref_class_object(class: &str, declared: &InferredType, h: &ClassHierarchy) -> bool {
    match declared {
        InferredType::Union { members, .. } => {
            members.iter().any(|m| ref_class_object(class, m, h))
        }
        InferredType::Intersection { members, .. } => {
            members.iter().all(|m| ref_class_object(class, m, h))
        }
        InferredType::Meta { class_name, .. } => h.is_subclass_of(class, class_name),
        InferredType::TypeVar { .. } => true,
        InferredType::Known { class_name, .. } => {
            // the argument tower is lenient on an unknown class (a singleton is not one)
            !h.has_class(class_name) || h.is_subclass_of("Class", class_name)
        }
        InferredType::Dynamic(_) => true,
        _ => false,
    }
}

/// Reference for `is_return_type_refinement`: opaque shapes (type variable,
/// `Dynamic`, protocol) are `true`; a union actual needs every member, a union
/// expected needs some; everything else is the lenient reference rule.
pub(super) fn ref_refinement(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
) -> bool {
    // Opaque anywhere inside (the rule documents: a generic type parameter,
    // `Self`, `Dynamic`, a protocol, a set operator).
    fn opaque(t: &InferredType, h: &ClassHierarchy) -> bool {
        match t {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => h.is_protocol_class(class_name) || type_args.iter().any(|a| opaque(a, h)),
            InferredType::TypeVar { .. } => true,
            InferredType::Union { members, .. } => members.iter().any(|m| opaque(m, h)),
            InferredType::Dynamic(_)
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. } => true,
            _ => false,
        }
    }
    if opaque(actual, h) || opaque(expected, h) {
        return true;
    }
    match (actual, expected) {
        (InferredType::Union { members, .. }, _) => {
            members.iter().all(|m| ref_refinement(m, expected, h))
        }
        (_, InferredType::Union { members, .. }) => {
            members.iter().any(|m| ref_refinement(actual, m, h))
        }
        _ => ref_assignable(actual, expected, h, true),
    }
}

/// The declared types `set_operator_accepts` is asked about, built the way the
/// resolver builds them (`Symbol \ #north`, `Object \ Integer`, …) since
/// `DeclaredType::parse` cannot read `\` or `&`.
pub(super) fn set_operator_declared(h: &ClassHierarchy) -> Vec<(String, InferredType)> {
    let prov = || TypeProvenance::Inferred(Span::default());
    // A class, or a symbol singleton spelled `#name` (the text boundary).
    let k = |name: &str| match name.strip_prefix('#') {
        Some(symbol) => InferredType::singleton(symbol),
        None => InferredType::known(name),
    };
    let neg = |a: InferredType, b: InferredType| {
        InferredType::difference(&a, &b, prov(), &TypeCx::new(h, None))
    };
    let inter = |a: InferredType, b: InferredType| {
        InferredType::intersect(&a, &b, prov(), &TypeCx::new(h, None))
    };
    let mut out = vec![
        (
            "Symbol \\ #north".to_string(),
            neg(k("Symbol"), k("#north")),
        ),
        (
            "Object \\ Integer".to_string(),
            neg(k("Object"), k("Integer")),
        ),
        (
            "Number \\ Integer".to_string(),
            neg(k("Number"), k("Integer")),
        ),
        (
            "Integer & Number".to_string(),
            inter(k("Integer"), k("Number")),
        ),
    ];
    let nil = k("UndefinedObject");
    out.push((
        "(Symbol \\ #north) | Nil".to_string(),
        InferredType::union_of(&[neg(k("Symbol"), k("#north")), nil]),
    ));
    out.retain(|(_, t)| {
        matches!(
            t,
            InferredType::Negation { .. }
                | InferredType::Intersection { .. }
                | InferredType::Union { .. }
        )
    });
    out
}

/// A handful of class names the class-object rule is asked about.
pub(super) const CLASS_OBJECTS: &[&str] = &[
    "Integer",
    "Object",
    "Actor",
    "Supervisor",
    "Class",
    "Number",
    "String",
    "Symbol",
];
