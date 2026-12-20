// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type compatibility and generics: return refinement, metatype assignability, set-operator and union acceptance, alias expansion and protocol-type queries (the structured rule itself is [`super::super::assignability`]).
//!
//! **DDD Context:** Semantic Analysis

use std::borrow::Cow;
use std::collections::HashMap;

use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};
use ecow::EcoString;

use super::super::assignability::{
    Judge, Mode, assignable_in, resolve_declared_boundary, return_refinement,
};
use super::super::diagnostic_facts::{ClassObjectType, MetatypeNonconformance};
use super::super::type_resolver;
use super::super::{InferredType, TypeChecker};

/// What a caller holds when it asks whether a type reference names an alias:
/// the declared type as the class stored it, or the type it resolved to.
#[derive(Clone, Copy)]
pub(super) enum AliasReference<'a> {
    Declared(&'a DeclaredType),
    Resolved(&'a InferredType),
}

impl TypeChecker {
    /// Is a *declared* return type `actual` an acceptable refinement of a
    /// *declared* return type `expected` (BT-4175)?
    ///
    /// The one covariance rule shared by every "a method stands in for another
    /// signature" check: an instance method overriding an inherited one
    /// (`check_override_return_compatibility`) and a class satisfying a
    /// protocol requirement
    /// ([`ProtocolRegistry::conformance_return_type_mismatches`]). Return
    /// types are covariant, so `actual` must be assignable to `expected`:
    ///
    /// - a union `actual` is compatible iff *every* member is (so
    ///   `String | Result(String, Error)` does not refine `String`);
    /// - a union `expected` accepts `actual` iff *some* member does;
    /// - everything else uses [`assignable`](super::super::assignability::assignable)'s nominal-chain
    ///   rule (invariant type args, `Nil`/`Never` handling, unknown class ⇒
    ///   compatible).
    ///
    /// Deliberately conservative (answers `true`, i.e. "no warning") for
    /// shapes the nominal walk cannot judge without the substitution context
    /// it does not have: anything mentioning a generic type parameter
    /// (`E`, `T`, `K`, `V` — the parent's binding is not substituted here),
    /// `Self`/`Self class`/`X class`, `Dynamic`, a difference or
    /// intersection type, or a protocol name (structural, not nominal).
    pub(crate) fn is_return_type_refinement(
        actual: &DeclaredType,
        expected: &DeclaredType,
        hierarchy: &ClassHierarchy,
    ) -> bool {
        // Both read once through the boundary (`Self`, a type parameter and a
        // protocol stay opaque there), then the structured rule: a union actual
        // needs every member, a union expected some member.
        let read = |declared: &DeclaredType| {
            resolve_declared_boundary(declared, hierarchy, None, None, None).0
        };
        return_refinement(&read(actual), &read(expected), &Judge::new(hierarchy, None))
    }

    /// Whether a class object of `class_name` may fit `expected` although the
    /// hierarchy cannot show it: the class's superclass chain leaves the
    /// hierarchy (a parent in a separately compiled file), and `expected` is a
    /// type a class object can have, so the unknown parent might supply it. That is
    /// a class-object type (`X class`, a protocol metatype), a class of the
    /// metaclass tower (`Class`, `Behaviour`, `Object`, `ProtoObject`) or a
    /// protocol (judged structurally), alone or as a union member. An instance
    /// class such as `Integer` is never a class object's class, whoever the
    /// parent is.
    pub(in super::super) fn class_object_fits_through_unknown_parent(
        class_name: &str,
        expected: &InferredType,
        hierarchy: &ClassHierarchy,
        protocols: Option<&ProtocolRegistry>,
    ) -> bool {
        fn class_object_type(
            expected: &InferredType,
            hierarchy: &ClassHierarchy,
            protocols: Option<&ProtocolRegistry>,
        ) -> bool {
            match expected {
                InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => true,
                // A protocol member is judged structurally, and an unknown parent
                // may supply the class side that satisfies it.
                InferredType::Known { class_name, .. } => {
                    // The hierarchy knows a protocol only once its synthetic class entry is
                    // registered; the registry knows every declared protocol.
                    hierarchy.is_subclass_of("Class", class_name)
                        || hierarchy.is_protocol_class(class_name)
                        || protocols.is_some_and(|registry| {
                            TypeChecker::is_protocol_type(class_name, hierarchy, registry)
                        })
                }
                InferredType::Union { members, .. } => members
                    .iter()
                    .any(|m| class_object_type(m, hierarchy, protocols)),
                _ => false,
            }
        }
        if !hierarchy.has_class(class_name) || !hierarchy.has_cross_file_parent(class_name) {
            return false;
        }
        class_object_type(expected, hierarchy, protocols)
    }

    /// Whether a class object `value` — `C class` (`Meta{C}`) or a protocol
    /// metatype `P class` (`ProtocolMeta{P}`, ADR 0144) — may flow into a slot
    /// or parameter declared `declared` (BT-4199): the class-object arm of
    /// [`assignable_in`], in the caller's `mode` (strict for a slot, lenient
    /// for an argument or a return, as for every other type there). `false`
    /// for a `value` that is no class object.
    pub(in super::super) fn metatype_assignable(
        value: &InferredType,
        declared: &InferredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
        mode: Mode,
    ) -> bool {
        ClassObjectType::of(value).is_some()
            && assignable_in(
                value,
                declared,
                &Judge::new(hierarchy, protocol_registry),
                mode,
            )
    }

    /// ADR 0144: when a class object `C class` fails
    /// `metatype_assignable` because of a declared protocol
    /// metatype part `P class`, the protocol, the selectors `C` is missing
    /// (as [`ProtocolRegistry::check_conformance`] reports them — class-side
    /// ones prefixed `class `) and the requirements it answers with an
    /// incompatible return type (BT-4490,
    /// [`ProtocolRegistry::conformance_return_type_mismatches`]). `None`
    /// when no declared `P class` part is the cause, so the caller keeps its
    /// plain type-mismatch wording.
    pub(in super::super) fn protocol_metatype_nonconformance(
        class_name: &EcoString,
        declared: &InferredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> Option<MetatypeNonconformance> {
        /// The protocols of the `P class` parts of a union or an intersection.
        fn protocol_parts<'a>(
            declared: &'a InferredType,
            hierarchy: &ClassHierarchy,
            registry: &ProtocolRegistry,
            out: &mut Vec<&'a EcoString>,
        ) {
            match declared {
                InferredType::Union { members, .. }
                | InferredType::Intersection { members, .. } => {
                    for member in members {
                        protocol_parts(member, hierarchy, registry, out);
                    }
                }
                InferredType::ProtocolMeta { protocol_name, .. } => out.push(protocol_name),
                // `P class` read without the registry is a plain `Meta{P}`.
                InferredType::Meta { class_name, .. }
                    if TypeChecker::is_protocol_type(class_name, hierarchy, registry) =>
                {
                    out.push(class_name);
                }
                _ => {}
            }
        }
        let registry = protocol_registry?;
        let mut protocols = Vec::new();
        protocol_parts(declared, hierarchy, registry, &mut protocols);
        protocols.into_iter().find_map(|base| {
            let missing = registry
                .check_conformance(class_name, base, hierarchy)
                .err()
                .unwrap_or_default();
            let return_mismatches =
                registry.conformance_return_type_mismatches(class_name, base, hierarchy);
            (!missing.is_empty() || !return_mismatches.is_empty()).then(|| MetatypeNonconformance {
                protocol: base.clone(),
                missing,
                return_mismatches,
            })
        })
    }

    /// The diagnostic for a class object that does not fit a declared slot,
    /// field default or parameter type: the ADR 0144 conformance wording
    /// (`<C> class does not conform to <P> class`, listing the missing
    /// selectors) when a declared `P class` part is the cause, otherwise the
    /// caller's own type-mismatch `message` and `hint`.
    pub(in super::super) fn metatype_mismatch_diagnostic(
        value: ClassObjectType<'_>,
        declared: &InferredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
        message: String,
        hint: String,
        span: Span,
    ) -> Diagnostic {
        let nonconformance = match value {
            ClassObjectType::Class(class_name) => Self::protocol_metatype_nonconformance(
                class_name,
                declared,
                hierarchy,
                protocol_registry,
            ),
            ClassObjectType::Protocol(_) => None,
        };
        match nonconformance {
            Some(nonconformance) => Self::protocol_metatype_nonconformance_diagnostic(
                &value.to_string(),
                &nonconformance,
                span,
            ),
            None => Diagnostic::warning(message, span)
                .with_hint(hint)
                .with_category(DiagnosticCategory::Type),
        }
    }

    /// The ADR 0144 conformance warning: `<C> class does not conform to <P>
    /// class`, with the missing selectors (class-side ones prefixed `class `)
    /// and, after them, the requirements answered with an incompatible
    /// return type (BT-4490).
    pub(in super::super) fn protocol_metatype_nonconformance_diagnostic(
        value_display: &str,
        nonconformance: &MetatypeNonconformance,
        span: Span,
    ) -> Diagnostic {
        let MetatypeNonconformance {
            protocol,
            missing,
            return_mismatches,
        } = nonconformance;
        let mut hint_parts = Vec::new();
        if !missing.is_empty() {
            hint_parts.push(format!("missing: {}", missing.join(", ")));
        }
        if !return_mismatches.is_empty() {
            let mismatches: Vec<String> = return_mismatches
                .iter()
                .map(|m| {
                    let side = if m.class_side { "class " } else { "" };
                    format!(
                        "{side}{} returns {}, expected {}",
                        m.selector, m.actual, m.expected
                    )
                })
                .collect();
            hint_parts.push(format!("return type: {}", mismatches.join(", ")));
        }
        Diagnostic::warning(
            format!("{value_display} does not conform to {protocol} class"),
            span,
        )
        .with_category(DiagnosticCategory::Type)
        .with_hint(hint_parts.join("; "))
    }

    /// Does `declared` reference one of `params`'s keys — a class's own
    /// generic type-param names — either bare (`V`) or nested inside a generic
    /// (`List(E)`, `Dictionary(K, V)`, recursing through deeper nesting like
    /// `Pair(K, List(V))`)?
    ///
    /// Deliberately conservative: a union (`V | Nil`) is left unrecognized
    /// (returns `false`) rather than guessing which member substitution should
    /// apply to — no builtin generic collection method declares a
    /// union-shaped parameter naming a class type param today, so this only
    /// means such a signature keeps the unsubstituted behavior rather than
    /// risking a wrong substitution.
    pub(in super::super) fn declared_references_class_param(
        declared: &DeclaredType,
        params: &HashMap<EcoString, InferredType>,
    ) -> bool {
        match declared {
            DeclaredType::Simple(name) => params.contains_key(name),
            DeclaredType::Generic { parameters, .. } => parameters
                .iter()
                .any(|arg| Self::declared_references_class_param(arg, params)),
            _ => false,
        }
    }

    /// Widen a singleton (or union-of-singletons) type arg to
    /// `Symbol` before using it as a class-type-param substitution target
    /// for argument checking.
    ///
    /// A container/value class's type args, when *inferred* from literal
    /// instances rather than declared, narrow to the literal's singleton
    /// type — `#{#a => 1}` infers `Dictionary(#a, Integer)`, `#(#a, #b)`
    /// infers `List(#a | #b)`, `Result ok: #active` infers
    /// `Result(#active, Dynamic)`. Using that narrow substitution target
    /// invariantly against a *different* literal's singleton (a different
    /// dict key, list element, or Result value — all extremely common,
    /// entirely correct code) would flag a type-arg mismatch that isn't
    /// one. Widening to `Symbol` matches this checker's own existing
    /// singleton/`Symbol` subtyping rule (see `assignable`'s
    /// singleton branch: singletons are subtypes of `Symbol`, so any other
    /// singleton — or any symbol at all — is compatible with a `Symbol`
    /// substitution target).
    ///
    /// This is deliberately scoped to argument-checking substitution only
    /// (called from [`Self::check_argument_types`] and
    /// `check_variance_in_expr`, not from inside
    /// `build_substitution_map`/`build_inherited_substitution_map`
    /// themselves), since those are also used for *return*-type inference
    /// (e.g. `class_method_substitution`), which wants the precise
    /// singleton preserved for narrowing/exhaustiveness — widening there
    /// would lose real information a caller might depend on.
    pub(in super::super) fn widen_singleton_type_arg(ty: &InferredType) -> InferredType {
        let is_singleton = |t: &InferredType| matches!(t, InferredType::Singleton { .. });
        let widens = match ty {
            InferredType::Singleton { .. } => true,
            InferredType::Union { members, .. } => {
                !members.is_empty() && members.iter().all(is_singleton)
            }
            _ => false,
        };
        if widens {
            InferredType::known("Symbol")
        } else {
            ty.clone()
        }
    }

    /// ADR 0108: resolve a declared type name that refers to a
    /// registered type alias (e.g. `"RestartStrategy"`) to its structural
    /// expansion (e.g. `"#temporary | #transient | #permanent"`), so
    /// `assignable`'s nominal
    /// class-hierarchy comparison sees the alias's union members instead of
    /// an opaque, never-registered class name.
    ///
    /// `ClassHierarchy::state_field_type`/`MethodInfo::param_types` store an
    /// alias-typed declaration as the bare alias name —
    /// `TypeAnnotation::type_name()` is purely syntactic and never resolves
    /// through `AliasRegistry`. Re-resolving the *display* string at
    /// these same call sites (`declared_display`/`expected_display`) is not enough
    /// on its own — the string handed to the structural
    /// comparison functions must also be resolved, not left as the bare alias
    /// name ("display-only" would leave a gap): `assignable` in `Mode::Strict` has no "unknown class" escape
    /// hatch, so an unresolved alias name would produce false-positive "Type
    /// mismatch" warnings even for valid union members; `Mode::Lenient`
    /// has one, so an unresolved alias name would make argument-type checking a
    /// silent no-op instead.
    ///
    /// Expands structurally (ADR 0161 step 3f): the reference is read as the
    /// declared type or resolved type its caller holds, so no text is
    /// re-parsed, and it is routed through the shared
    /// [`type_resolver::resolve_declared_type_in_with_alias_deps`] resolver, so an
    /// alias-of-alias chain expands all the way down to a plain structural type
    /// exactly like every other alias reference in the checker. The second
    /// element of the returned pair is the set of alias names touched while
    /// resolving — callers fold it into `self.referenced_aliases` (ADR 0108
    /// hot-reload re-check trigger) the same way every other alias-aware
    /// resolution site does.
    ///
    /// A reference that does not name a registered alias — an ordinary class,
    /// a singleton, or a type already spelled out as a union (e.g.
    /// `Integer | Symbol` from a builtin) — gives `None`, so non-alias
    /// assignability/compatibility behaviour is untouched.
    ///
    /// Deliberately not the more general
    /// [`type_resolver::resolve_declared_type`] (also
    /// alias-registry-aware): that resolver additionally re-parses keywords
    /// (`nil`/`true`/`false`), generics, and pre-spelled unions, which would
    /// change what a *non-alias* declared type resolves to here (e.g.
    /// `"Nil"` -> `"UndefinedObject"`) — a broader behavior change than this
    /// function's scope, and it doesn't report alias deps for hot-reload
    /// tracking. This function only ever touches a name that
    /// `AliasRegistry::get` recognises.
    pub(super) fn expand_alias_structural(
        reference: AliasReference<'_>,
        alias_registry: Option<&AliasRegistry>,
        hierarchy: &ClassHierarchy,
    ) -> Option<(InferredType, Vec<EcoString>)> {
        let registry = alias_registry?;
        let name = match reference {
            AliasReference::Declared(DeclaredType::Simple(name)) => name,
            AliasReference::Resolved(InferredType::Known {
                class_name,
                type_args,
                ..
            }) if type_args.is_empty() => class_name,
            _ => return None,
        };
        registry.get(name)?;
        Some(type_resolver::resolve_declared_type_in_with_alias_deps(
            &DeclaredType::Simple(name.clone()),
            &type_resolver::SubstitutionMap::new(),
            None,
            Some(registry),
            super::super::TypeStringContext::Declared,
            Some(hierarchy),
        ))
    }

    /// `ty` as an alias walker should see it: a parametric alias applied to
    /// arguments (`Opt(Integer)`) is the bare alias name (`Opt`), every
    /// parameter `Dynamic` until ADR 0164 phase 2 substitutes the arguments,
    /// as the resolver reads it; any other type is unchanged. The checker's
    /// `DeclaredType` alias walkers (block-parameter expansion, the
    /// intersection, set-operator and protocol-operand walks) normalise
    /// their input through this, so a parametric reference never reads as
    /// an opaque generic class there. [`Self::expand_alias_structural`] does
    /// not: it gives `None` for `Opt(Integer)`, and its argument-check caller
    /// falls back to the resolver, which reads it the same way.
    pub(in super::super) fn as_alias_reference<'a>(
        &self,
        ty: &'a DeclaredType,
    ) -> Cow<'a, DeclaredType> {
        match ty {
            DeclaredType::Generic { base, .. }
                if self
                    .alias_registry
                    .as_ref()
                    .and_then(|registry| registry.get(base))
                    .is_some_and(AliasInfo::is_parametric) =>
            {
                Cow::Owned(DeclaredType::Simple(base.clone()))
            }
            _ => Cow::Borrowed(ty),
        }
    }

    /// The right-hand side of the alias `name` names, as declared, following
    /// a chain of aliases (`None` when `name` is not an alias). Records the
    /// aliases it expanded.
    pub(in super::super) fn alias_expansion(&mut self, name: &str) -> Option<DeclaredType> {
        let registry = self.alias_registry.clone()?;
        let mut expansion: Option<DeclaredType> = None;
        let mut current = name.to_string();
        // An alias cycle is a reported compile error; the bound only keeps
        // this loop finite on one.
        for _ in 0..16 {
            let Some(info) = registry.get(&current) else {
                break;
            };
            self.referenced_aliases.insert(info.name.clone());
            let next = info.declared_body();
            current = next.to_string();
            let is_alias_name = matches!(next, DeclaredType::Simple(_));
            expansion = Some(next);
            if !is_alias_name {
                break;
            }
        }
        expansion
    }

    /// Whether a value of type `value` fits a slot whose declared type
    /// resolved to a set-theoretic operator type (ADR 0102 §1): `Some(fits)`
    /// for a [`Negation`](InferredType::Negation) (`Symbol \ #north`) or an
    /// [`Intersection`](InferredType::Intersection) (`Integer & Comparable`),
    /// `None` for any other declared type (the caller's ordinary rules apply).
    ///
    /// The name-based rules (`assignable`,
    /// `assignable`) know neither operator: a rendered
    /// `Symbol \ #north` or `Integer & Comparable` is "an unknown class" to
    /// them, which they wave through (BT-5360).
    ///
    /// - **Negation**, judged by the type algebra: `value` fits iff
    ///   `value ∩ declared = value`, so `#south` fits `Symbol \ #north`
    ///   while `#north`, a plain `Symbol` and a `String` do not, and a value
    ///   already narrowed to `Symbol \ #north` does.
    /// - **Intersection** of named types: `value` must fit every *class* member by the
    ///   nominal rule. Protocol members are left to the structural
    ///   conformance check (`check_protocol_argument_conformance`), which
    ///   already splits an `&` parameter into its protocols.
    ///
    /// Gradual typing (ADR 0100, BT-5338): a `Dynamic` or `Never` value, a
    /// type variable or a class unknown to the hierarchy, or a union with
    /// such a member, fits; strictness for untyped values is
    /// the "Dynamic in typed class" lint's job (BT-5345).
    pub(in super::super) fn set_operator_accepts(
        value: &InferredType,
        declared: &InferredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> Option<bool> {
        let cx = Judge::new(hierarchy, protocol_registry);
        // The gradual rules first, as for a union ([`Self::union_accepts`]).
        let fits_any = Self::fits_any_slot(value, hierarchy);
        match declared {
            InferredType::Negation { .. } => {
                Some(fits_any || assignable_in(value, declared, &cx, Mode::Lenient))
            }
            // A metatype intersection (`P class & Q class`, ADR 0144) keeps
            // its own slot rule (`metatype_assignable`).
            InferredType::Intersection { members, .. }
                if members
                    .iter()
                    .all(|m| matches!(m, InferredType::Known { .. })) =>
            {
                // A plain `A & P` judges its class operands here; its protocol
                // operands are the conformance pass's (BT-5360).
                Some(
                    fits_any
                        || Self::intersection_classes(members, hierarchy, protocol_registry)
                            .all(|class| assignable_in(value, class, &cx, Mode::Lenient)),
                )
            }
            // BT-5363: a union with a `\` / `&` member (`(Symbol \ #north) |
            // Nil`).
            InferredType::Union { members, .. }
                if members.iter().any(Self::is_set_operator_member) =>
            {
                Self::union_accepts(value, members, hierarchy, protocol_registry)
            }
            _ => None,
        }
    }

    /// Whether `declared` (an alias to one included) is an intersection with
    /// a union operand at some depth, aliases expanded: `Animal & (Barker |
    /// Nil)`, `(A | B) & P`. Such a type distributes into a union whose
    /// protocol operands only the argument check can judge, so the
    /// conformance pass leaves it alone. `path` holds the aliases being
    /// expanded, stopping at a repeat (an alias cycle is a reported error).
    pub(in super::super) fn intersection_has_union_operand(
        &mut self,
        declared: &DeclaredType,
        path: &mut Vec<EcoString>,
    ) -> bool {
        match &*self.as_alias_reference(declared) {
            DeclaredType::Intersection { left, right } => {
                self.operand_has_union(left, path) || self.operand_has_union(right, path)
            }
            DeclaredType::Simple(name) if !path.contains(name) => {
                let Some(expansion) = self.alias_expansion(name) else {
                    return false;
                };
                path.push(name.clone());
                let found = self.intersection_has_union_operand(&expansion, path);
                path.pop();
                found
            }
            _ => false,
        }
    }

    /// One operand of [`Self::intersection_has_union_operand`]'s
    /// intersection: a union, or (an alias to) an intersection with one.
    fn operand_has_union(&mut self, operand: &DeclaredType, path: &mut Vec<EcoString>) -> bool {
        match &*self.as_alias_reference(operand) {
            DeclaredType::Union(_) => true,
            DeclaredType::Simple(name) if !path.contains(name) => {
                let Some(expansion) = self.alias_expansion(name) else {
                    return false;
                };
                path.push(name.clone());
                let found = self.operand_has_union(&expansion, path);
                path.pop();
                found
            }
            other => self.intersection_has_union_operand(other, path),
        }
    }

    /// Whether `member` is a set-operator type [`Self::set_operator_accepts`]
    /// judges: a negation, or an intersection of named types.
    fn is_set_operator_member(member: &InferredType) -> bool {
        match member {
            InferredType::Negation { .. } => true,
            InferredType::Intersection { members, .. } => members
                .iter()
                .all(|m| matches!(m, InferredType::Known { .. })),
            _ => false,
        }
    }

    /// Whether `value` fits the union of `members` (BT-5363): every member
    /// of `value` fits some declared member. A `\` / `&` member is judged by
    /// the type algebra ([`Self::set_operator_accepts`]), a protocol by
    /// structural conformance, and a class by the nominal rule; an instance
    /// never fits a class-object member.
    ///
    /// The protocol operands of an `&` member are judged here too, since the
    /// protocol-conformance pass does not look inside a union (BT-5364), nor
    /// into an `&` with a union operand (`(A | B) & P`), which distributes
    /// into one and is left to this check. A plain `A & P` never reaches
    /// here: the conformance pass reports `P` (BT-5360).
    ///
    /// A value fits as a whole or not at all: a union value with a member
    /// outside the declared union is rejected, as for a non-union `\` / `&`
    /// parameter (BT-5360). The gradual rules of [`Self::fits_any_slot`]
    /// apply first. `None` when a shape is involved on either side: the
    /// caller's shape rules judge those.
    pub(in super::super) fn union_accepts(
        value: &InferredType,
        members: &[InferredType],
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> Option<bool> {
        let value_members: &[InferredType] = match value {
            InferredType::Union { members, .. } => members,
            other => std::slice::from_ref(other),
        };
        if members.iter().any(InferredType::contains_shape)
            || value_members.iter().any(InferredType::contains_shape)
        {
            return None;
        }
        if Self::fits_any_slot(value, hierarchy) {
            return Some(true);
        }
        let cx = Judge::new(hierarchy, protocol_registry);
        Some(value_members.iter().all(|v| {
            members.iter().any(|d| {
                // A class object is judged against a `\` member by its base.
                let d = match d {
                    InferredType::Negation { base, .. } if ClassObjectType::of(v).is_some() => {
                        base.as_ref()
                    }
                    other => other,
                };
                assignable_in(v, d, &cx, Mode::Lenient)
            })
        }))
    }

    /// A spelled `A & B` or `A \ B` parameter the resolver collapsed to a
    /// plain type (`Animal & Dog` to `Dog`, `Integer & String` to `Never`),
    /// judged against what it collapsed to: `Some(fits)` for a class or
    /// `Never`, `None` for anything else (the caller's rules apply). The
    /// rendered spelling must not reach the name rules, which would read it
    /// as an unknown class and accept anything (BT-5360).
    pub(in super::super) fn collapsed_operator_accepts(
        value: &InferredType,
        resolved: &InferredType,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> Option<bool> {
        let fits_any = Self::fits_any_slot(value, hierarchy);
        match resolved {
            InferredType::Never => Some(fits_any),
            // Any value fits an unbound type variable.
            InferredType::TypeVar { .. } => Some(true),
            InferredType::Known { class_name, .. }
                if !Self::names_protocol(class_name, hierarchy, protocol_registry) =>
            {
                Some(
                    fits_any
                        || assignable_in(
                            value,
                            resolved,
                            &Judge::new(hierarchy, protocol_registry),
                            Mode::Lenient,
                        ),
                )
            }
            InferredType::Singleton { .. } => Some(
                fits_any
                    || assignable_in(
                        value,
                        resolved,
                        &Judge::new(hierarchy, protocol_registry),
                        Mode::Lenient,
                    ),
            ),
            // A spelled union whose `&` / `\` members all collapsed
            // (`(Animal & Dog) | Nil` to `Dog | Nil`, BT-5363).
            InferredType::Union { members, .. } => {
                Self::union_accepts(value, members, hierarchy, protocol_registry)
            }
            _ => None,
        }
    }

    /// Whether `value` fits any slot type for the gradual and open-world
    /// rules alone: `Never`, `Dynamic`, a type variable placeholder (`T`,
    /// BT-4210) or a class the hierarchy does not know, or a union with such
    /// a member. Like the nominal rules, these are never rejected.
    fn fits_any_slot(value: &InferredType, hierarchy: &ClassHierarchy) -> bool {
        let unjudged = |v: &InferredType| match v {
            InferredType::Dynamic(_) | InferredType::TypeVar { .. } => true,
            InferredType::Known { class_name, .. } => !hierarchy.has_class(class_name),
            _ => false,
        };
        match value {
            InferredType::Never => true,
            InferredType::Union { members, .. } => members.iter().any(unjudged),
            other => unjudged(other),
        }
    }

    /// The class (non-protocol) members of a stored intersection's
    /// `members`, in order.
    pub(in super::super) fn intersection_classes<'a>(
        members: &'a [InferredType],
        hierarchy: &'a ClassHierarchy,
        protocol_registry: Option<&'a ProtocolRegistry>,
    ) -> impl Iterator<Item = &'a InferredType> + 'a {
        members.iter().filter(move |m| {
            matches!(m, InferredType::Known { class_name, .. }
                if !Self::names_protocol(class_name, hierarchy, protocol_registry))
        })
    }

    /// Whether `name` names a protocol: a registered protocol that is not a
    /// real class ([`Self::is_protocol_type`]), or, with no registry, a
    /// synthetic protocol entry in the hierarchy.
    pub(in super::super) fn names_protocol(
        name: &str,
        hierarchy: &ClassHierarchy,
        protocol_registry: Option<&ProtocolRegistry>,
    ) -> bool {
        hierarchy.is_protocol_class(name)
            || protocol_registry
                .is_some_and(|registry| Self::is_protocol_type(name, hierarchy, registry))
    }

    // ── Renderers for facts `inference/` detects ──────────────
    //
    // Each of these four takes the plain data record `inference/` built
    // (see `types.rs`'s "diagnostic facts" section) and turns it into the
    // `Diagnostic` this file already owns constructing every other
    // diagnostic with — `inference/` no longer builds a `Diagnostic`
    // directly at these four sites.

    /// Returns true if the given type name refers to a protocol (not a class).
    ///
    /// Used to determine whether a type annotation should trigger structural
    /// conformance checking (protocol) or nominal subtyping (class).
    pub(in super::super) fn is_protocol_type(
        class_name: &str,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> bool {
        // A protocol type is one that's in the registry and either not a class name,
        // or only present as a synthetic protocol class entry (added by register_protocol_classes)
        protocol_registry.has_protocol(class_name)
            && (!hierarchy.has_class(class_name) || hierarchy.is_protocol_class(class_name))
    }
}
