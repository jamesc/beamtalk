// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The "requires definite assignment" predicate (ADR 0124 §6, §7, Implementation A1).
//!
//! **DDD Context:** Semantic Analysis
//!
//! A slot *requires definite assignment* when it is annotated, has no
//! default, its declared type does not admit `nil`, and it is not `late`
//! (ADR 0124 §1 — `late` is exactly the declaration that opts a slot out of
//! this requirement). [`requires_definite_assignment`] is the single,
//! alias-aware, `beamtalk-core`-owned implementation of that predicate —
//! previously duplicated (and wrong) in `beamtalk-codegen`
//! (`gen_server/callbacks.rs`'s `is_nilable_type` / `is_nilable_type_name`,
//! which matched only `TypeAnnotation::Simple("Nil")` inside a `Union` and
//! string-split on `" | "`, missing `UndefinedObject`, ADR 0108 aliases, and
//! ADR 0102 intersection/negation types).
//!
//! **Nilability** is decided by resolving the declared type all the way down
//! to an [`InferredType`] — through [`resolve_declared_type`], which expands
//! ADR 0108 aliases eagerly via the supplied [`AliasRegistry`] — and then
//! asking whether that resolved type admits [`WellKnownClass::is_nil_class`]
//! (`UndefinedObject`, or its legacy `Nil` spelling; both normalise to
//! `UndefinedObject` during resolution). [`is_nilable_inferred`] applies the
//! ADR 0102 set-operator rules:
//! - **Union** — nilable if *any* member is nilable (the ordinary "one of
//!   these could be nil" reading).
//! - **Intersection** (`A & B`) — nilable only if *every* member is nilable:
//!   a value in the intersection must be a member of each operand, so it can
//!   only be `nil` if `nil` itself is a value of every operand.
//! - **Negation** (`base \\ excluded`, ADR 0102 §1) — nilable if `base` is
//!   nilable *and* `excluded` is not: subtracting a nil-admitting type
//!   (`T \\ Nil`) removes `nil` from the result, so a negation whose
//!   `excluded` operand admits `nil` is never nilable regardless of `base`.
//! - Every other resolved shape (`Known` naming a non-nil class, `Meta`,
//!   `Dynamic`, `Never`) is non-nilable — conservative by construction, since
//!   an unresolvable/dynamic type has never been treated as an implicit
//!   escape hatch from the definite-assignment check.
//!
//! `admits_nil_type_annotation` (ADR 0124 B1, BT-4061) answers the same
//! question a second way — subtype-style rather than explicit-member-style:
//! `nil` (a value of `UndefinedObject`) is assignable to the type, so a
//! `late` slot declaring it already has a value for the unassigned state.
//! It resolves through the same [`resolve_declared_type`] + ADR 0102
//! set-operator machinery ([`inferred_admits_nil`], shared with
//! [`is_nilable_inferred`]), but answers the leaves differently: a `Known`
//! class admits when it is the nil class, a superclass of it (`Object`,
//! `ProtoObject` — the nominal chain `assignable` walks to accept
//! `nil` into an `:: Object` slot), or a protocol `nil` provably satisfies;
//! `Dynamic` admits (it accepts every value unchecked); `Meta`/`Never`
//! admit nothing. The two readings differ deliberately: Part A's narrow
//! reading keeps the Warning (and the runtime post-`initialize` backstop)
//! firing on `:: Object`/`:: Dynamic` slots, while B1's wide reading rejects
//! `late` on exactly the types `nil` can flow into. Unknown class names
//! admit nothing — an Error must not fire on what the checker cannot see.
//!
//! `&`/`\` operands resolve without a hierarchy (this module passes none,
//! as Part A always has), so a nominal `Base \ Nil` still reads as its base
//! and a nominal `A & B` collapses to `Never`: the same erasure Part A
//! applies. `&`/`\` in a slot annotation is exotic, and matching the
//! checker's own resolution everywhere beats a second, B1-only reading.
//!
//! This module has no dependency on `beamtalk-codegen` — it lives below both
//! `beamtalk-codegen` and `beamtalk-lsp`/`beamtalk-lint` (the shared-leaf-
//! module pattern, `docs/development/architecture-principles.md` §6), so
//! every surface reaches the same predicate `beamtalk-core` already owns
//! every input for (`AliasRegistry`, `WellKnownClass`).

use crate::ast::{Module, SlotKind, StateDeclaration, TypeAnnotation};
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{
    AliasDeps, InferredType, ResolutionContext, TypeCx, TypeStringContext,
};
use ecow::EcoString;
use std::collections::HashMap;

/// `true` if `decl` must be definitely assigned before `initialize` returns
/// (ADR 0124 §6): it carries a type annotation, has no default value, its
/// type does not admit `nil`, and it is not declared `late`.
///
/// `aliases` resolves any ADR 0108 alias reference in the declared type
/// (e.g. `state: v :: JsonValue` where `type JsonValue = Nil | …`) before
/// deciding nilability — see the module doc for the full resolution and
/// set-operator rules.
///
/// Discards the aliases it expanded; the module-level pass
/// [`init_nil_check_alias_deps`] reports them for codegen's use of this
/// predicate (BT-6370).
#[must_use]
pub fn requires_definite_assignment(decl: &StateDeclaration, aliases: &AliasRegistry) -> bool {
    requires_definite_assignment_recording(decl, aliases, &mut Vec::new())
}

/// [`requires_definite_assignment`] that appends every alias name its
/// resolution expanded to `alias_deps` (ADR 0108's hot-reload re-check
/// trigger, BT-6370). A slot the predicate rejects before reading its type
/// (`late`, has a default, untyped) expands nothing.
pub(in crate::semantic_analysis) fn requires_definite_assignment_recording(
    decl: &StateDeclaration,
    aliases: &AliasRegistry,
    alias_deps: &mut Vec<EcoString>,
) -> bool {
    if decl.slot_kind == SlotKind::Late || decl.default_value.is_some() {
        return false;
    }
    match decl.type_annotation.as_ref() {
        None => false,
        Some(annotation) => {
            let deps = AliasDeps::default();
            let nilable = is_nilable_declared_type(&DeclaredType::from(annotation), aliases, &deps);
            alias_deps.extend(deps.take());
            !nilable
        }
    }
}

/// A state slot [`typed_no_default_fields`] reports as needing a definite
/// assignment before `initialize` returns.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedNoDefaultField {
    /// Beamtalk class name that declared the slot.
    pub owning_class: String,
    /// Slot (state variable) name.
    pub field_name: String,
    /// Human-readable type annotation (used verbatim in diagnostics).
    pub type_name: String,
}

/// The one walk behind codegen's init-time definite-assignment check
/// (ADR 0078, ADR 0124 §6): every typed, default-less, non-nilable, non-`late`
/// state slot of `leaf_class` and its ancestors, parent-first. Own-file
/// classes are read from `module`'s AST ([`requires_definite_assignment`]);
/// cross-file ancestors from the structured `DeclaredType`s in `ClassInfo`
/// metadata (never re-parsed from text). With no
/// `hierarchy`, only the leaf's own AST slots are considered.
///
/// Every alias the nil check expanded is appended to `alias_deps`. Codegen
/// calls this for the fields; semantic analysis calls it for the dependencies
/// (`init_nil_check_alias_deps`), so the two cannot drift (BT-6370).
pub fn typed_no_default_fields(
    module: &Module,
    hierarchy: Option<&ClassHierarchy>,
    leaf_class: &str,
    aliases: &AliasRegistry,
    alias_deps: &mut Vec<EcoString>,
) -> Vec<TypedNoDefaultField> {
    let own_field = |class: &crate::ast::ClassDefinition,
                     decl: &StateDeclaration,
                     deps: &mut Vec<EcoString>| {
        requires_definite_assignment_recording(decl, aliases, deps).then(|| TypedNoDefaultField {
            owning_class: class.name.name.to_string(),
            field_name: decl.name.name.to_string(),
            type_name: decl
                .type_annotation
                .as_ref()
                .map_or_else(|| "Unknown".to_string(), |ta| ta.type_name().to_string()),
        })
    };

    let Some(hierarchy) = hierarchy else {
        // AST only, leaf class slots.
        return module
            .classes
            .iter()
            .find(|c| c.name.name == leaf_class)
            .map(|c| {
                c.state
                    .iter()
                    .filter_map(|s| own_field(c, s, alias_deps))
                    .collect()
            })
            .unwrap_or_default();
    };

    let mut ordered: Vec<EcoString> = hierarchy
        .superclass_chain(leaf_class)
        .into_iter()
        .rev()
        .collect();
    ordered.push(EcoString::from(leaf_class));

    let mut out = Vec::new();
    for name in ordered {
        if matches!(name.as_str(), "Actor" | "Object" | "ProtoObject") {
            continue;
        }
        if let Some(class) = module.classes.iter().find(|c| c.name.name == name) {
            out.extend(
                class
                    .state
                    .iter()
                    .filter_map(|s| own_field(class, s, alias_deps)),
            );
        } else if let Some(info) = hierarchy.get_class(&name) {
            // Cross-file ancestor — `ClassInfo` metadata, declaration order.
            // A missing default-info entry (older BEAM artifact) counts as
            // "has default" and a missing `state_kinds` entry as eager: see
            // `state_field_has_default` / `state_field_kind`.
            for field_name in &info.state {
                let Some(declared) = info.state_types.get(field_name) else {
                    continue; // untyped field — not a typed-no-default
                };
                if requires_definite_assignment_for_declared_type_recording(
                    declared,
                    hierarchy.state_field_has_default(&name, field_name),
                    hierarchy.state_field_kind(&name, field_name),
                    aliases,
                    alias_deps,
                ) {
                    out.push(TypedNoDefaultField {
                        owning_class: info.name.to_string(),
                        field_name: field_name.to_string(),
                        // Rendered for the diagnostic only; the check above
                        // reads the structured type.
                        type_name: declared.to_string(),
                    });
                }
            }
        }
    }
    out
}

/// The aliases codegen's init-time nil check expands for the classes of
/// `module` (BT-6370), from the same walk codegen uses
/// ([`typed_no_default_fields`]). The caller merges the result into
/// `referenced_aliases`, so redefining an alias a field's type uses rechecks
/// the class and regenerates its `init`.
pub(in crate::semantic_analysis) fn init_nil_check_alias_deps(
    module: &Module,
    hierarchy: &ClassHierarchy,
    aliases: &AliasRegistry,
) -> Vec<EcoString> {
    let mut alias_deps = Vec::new();
    for class in &module.classes {
        typed_no_default_fields(
            module,
            Some(hierarchy),
            class.name.name.as_str(),
            aliases,
            &mut alias_deps,
        );
    }
    alias_deps
}

/// [`requires_definite_assignment`] for a caller that only has
/// `ClassHierarchy`/`ClassInfo`-level data — a resolved
/// [`crate::semantic_analysis::class_hierarchy::DeclaredType`], an explicit
/// has-default flag, and a [`SlotKind`] — rather than an AST
/// [`StateDeclaration`]. This is the shape `ClassHierarchy::all_state`
/// walks across cross-file ancestors expose (`state_field_type`,
/// `state_field_has_default`, `state_field_kind`), which have no AST to hand
/// for a superclass compiled in another file.
///
/// Used by ADR 0124 §6/§7's Implementation A3/A4 (the Value
/// construction-site definite-assignment check, `TypeChecker::check_value_construction_definite_assignment`)
/// so the construction-site check and the declaration-site
/// [`requires_definite_assignment`] share one predicate rather than
/// re-deriving the same "no default, not late, not nilable" rule twice.
///
/// Discards the aliases it expanded: for a caller whose result no live alias
/// redefinition can invalidate. The type checker's construction-site check
/// uses [`requires_definite_assignment_for_declared_type_recording`] instead.
#[cfg(test)]
#[must_use]
pub(crate) fn requires_definite_assignment_for_declared_type(
    ty: &DeclaredType,
    has_default: bool,
    slot_kind: SlotKind,
    aliases: &AliasRegistry,
) -> bool {
    requires_definite_assignment_for_declared_type_recording(
        ty,
        has_default,
        slot_kind,
        aliases,
        &mut Vec::new(),
    )
}

/// `requires_definite_assignment_for_declared_type` that appends every alias
/// name its resolution expanded to `alias_deps` (ADR 0108's hot-reload
/// re-check trigger, BT-6367): a class whose only use of an alias is this
/// check must still be rechecked when the alias is redefined.
pub(in crate::semantic_analysis) fn requires_definite_assignment_for_declared_type_recording(
    ty: &DeclaredType,
    has_default: bool,
    slot_kind: SlotKind,
    aliases: &AliasRegistry,
    alias_deps: &mut Vec<EcoString>,
) -> bool {
    if slot_kind == SlotKind::Late || has_default {
        return false;
    }
    let deps = AliasDeps::default();
    let nilable = is_nilable_declared_type(ty, aliases, &deps);
    alias_deps.extend(deps.take());
    !nilable
}

/// `true` if `annotation` admits `nil` once ADR 0108 aliases and ADR 0102
/// intersection/negation operators are resolved — see the module doc.
///
/// Discards the aliases it expanded (codegen's init-time nil check: no live
/// alias redefinition has a result to recheck there).
#[must_use]
pub fn is_nilable_type_annotation(annotation: &TypeAnnotation, aliases: &AliasRegistry) -> bool {
    is_nilable_declared_type(
        &DeclaredType::from(annotation),
        aliases,
        &AliasDeps::default(),
    )
}

/// Shared resolution step for [`is_nilable_type_annotation`],
/// `requires_definite_assignment_for_declared_type_recording` and
/// `admits_nil_type_annotation`: resolve `dt`
/// to an [`InferredType`], expanding aliases through `aliases` (and, when
/// given, keeping class ∩ protocol intersections irreducible instead of
/// collapsing them to `Never`).
fn resolve_for_nil_admission(
    dt: &DeclaredType,
    aliases: &AliasRegistry,
    protocols: Option<&ProtocolRegistry>,
    deps: &AliasDeps,
) -> InferredType {
    let resolved = ResolutionContext::new(Some(aliases), deps, None).resolve_declared_type(
        dt,
        &HashMap::new(),
        protocols,
        TypeStringContext::Declared,
    );
    // A recursive alias resolves to a lazy reference (ADR 0164 §4): judge
    // its unfolding, so `type Json = Nil | … | List(Json)` admits `nil`.
    // The resolver already recorded the alias's whole component as deps.
    TypeCx::for_resolution(protocols, Some(aliases)).head_normal(&resolved)
}

/// Shared resolution step for [`is_nilable_type_annotation`] and
/// `requires_definite_assignment_for_declared_type_recording`: resolve `dt` to an [`InferredType`] (expanding
/// aliases through `aliases`) and check the result for nil-admission.
fn is_nilable_declared_type(dt: &DeclaredType, aliases: &AliasRegistry, deps: &AliasDeps) -> bool {
    let resolved = resolve_for_nil_admission(dt, aliases, None, deps);
    is_nilable_inferred(&resolved)
}

/// `true` if `annotation` admits `nil` subtype-style (ADR 0124 §1, B1,
/// BT-4061): `nil` is assignable to it, so a `late` slot declaring it
/// already has a value for the unassigned state. See the module doc for how
/// this wide reading differs from [`is_nilable_type_annotation`]'s narrow
/// one, and why.
///
/// Discards the aliases it expanded; the `late`-slot validator uses
/// [`admits_nil_type_annotation_recording`] so its aliases reach
/// `referenced_aliases`.
#[cfg(test)]
#[must_use]
pub(crate) fn admits_nil_type_annotation(
    annotation: &TypeAnnotation,
    aliases: &AliasRegistry,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
) -> bool {
    admits_nil_type_annotation_recording(annotation, aliases, hierarchy, protocols, &mut Vec::new())
}

/// `admits_nil_type_annotation` that appends every alias name its
/// resolution expanded to `alias_deps` (ADR 0108's hot-reload re-check
/// trigger, BT-6367).
pub(in crate::semantic_analysis) fn admits_nil_type_annotation_recording(
    annotation: &TypeAnnotation,
    aliases: &AliasRegistry,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
    alias_deps: &mut Vec<EcoString>,
) -> bool {
    let deps = AliasDeps::default();
    let resolved = resolve_for_nil_admission(
        &DeclaredType::from(annotation),
        aliases,
        Some(protocols),
        &deps,
    );
    alias_deps.extend(deps.take());
    inferred_admits_nil(
        &resolved,
        &|class_name| admits_nil_known_class(class_name, hierarchy, protocols),
        true,
    )
}

/// The nominal leaf of `admits_nil_type_annotation`: `true` when `nil` is
/// a value of the named class-or-protocol — the nil class itself, a nominal
/// superclass of it, or a protocol it provably satisfies. Anything else
/// (ordinary classes, unknown names) admits nothing.
fn admits_nil_known_class(
    class_name: &str,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
) -> bool {
    if WellKnownClass::from_str(class_name).is_some_and(WellKnownClass::is_nil_class) {
        return true;
    }
    // `nil`'s nominal supertypes (`Object`, `ProtoObject`): the same chain
    // `assignable` walks to accept `nil` into an
    // `:: Object` slot.
    if hierarchy.is_subclass_of(WellKnownClass::UndefinedObject.as_str(), class_name) {
        return true;
    }
    // A protocol `nil` provably satisfies admits `nil` as a value. A plain
    // unknown name is neither a protocol nor satisfied, so this answers
    // `false` for it too — see `admits_nil_type_annotation`'s doc.
    protocols.conforms_by_known_surface(
        WellKnownClass::UndefinedObject.as_str(),
        class_name,
        hierarchy,
    )
}

/// `true` if a resolved [`InferredType`] admits `nil` — see the module doc
/// for the per-shape rules (Union/Intersection/Negation).
fn is_nilable_inferred(ty: &InferredType) -> bool {
    inferred_admits_nil(
        ty,
        &|class_name| {
            WellKnownClass::from_str(class_name).is_some_and(WellKnownClass::is_nil_class)
        },
        false,
    )
}

/// Shared ADR 0102 set-operator recursion for "does this resolved type admit
/// `nil`" — Union(any)/Intersection(all)/Negation(base ∧ ¬excluded) —
/// parameterized by the two leaf answers that differ per query: how a nominal
/// class name answers, and how `Dynamic` answers. `Meta`/`Never` never admit
/// under either query.
fn inferred_admits_nil(
    ty: &InferredType,
    known_admits_nil: &impl Fn(&str) -> bool,
    dynamic_admits_nil: bool,
) -> bool {
    match ty {
        InferredType::Known { class_name, .. } => known_admits_nil(class_name),
        InferredType::Union { members, .. } => members
            .iter()
            .any(|m| inferred_admits_nil(m, known_admits_nil, dynamic_admits_nil)),
        InferredType::Intersection { members, .. } => members
            .iter()
            .all(|m| inferred_admits_nil(m, known_admits_nil, dynamic_admits_nil)),
        InferredType::Negation { base, excluded, .. } => {
            inferred_admits_nil(base, known_admits_nil, dynamic_admits_nil)
                && !inferred_admits_nil(excluded, known_admits_nil, dynamic_admits_nil)
        }
        // A recursive alias reference (ADR 0164 §4) is head-normalised by
        // `resolve_for_nil_admission`; one nested where `head_normal` does
        // not reach answers as `Dynamic` does.
        InferredType::Dynamic(_) | InferredType::AliasRef { .. } => dynamic_admits_nil,
        // A map shape (ADR 0147) is a dictionary, never `nil`.
        // Unknown names admit nothing, and a type variable is unknown here.
        InferredType::TypeVar { .. }
        | InferredType::Singleton { .. }
        | InferredType::Meta { .. }
        | InferredType::ProtocolMeta { .. }
        | InferredType::Shape { .. }
        | InferredType::Never => false,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Identifier;

    use crate::test_helpers::test_support::{alias_registry_with, test_span as span};

    fn decl(
        type_annotation: Option<TypeAnnotation>,
        default_value: Option<crate::ast::Expression>,
        slot_kind: SlotKind,
    ) -> StateDeclaration {
        StateDeclaration {
            type_annotation,
            default_value,
            slot_kind,
            ..StateDeclaration::new(Identifier::new("x", span()), span())
        }
    }

    fn simple(name: &str) -> TypeAnnotation {
        TypeAnnotation::simple(name, span())
    }

    fn union(names: &[&str]) -> TypeAnnotation {
        TypeAnnotation::union(names.iter().map(|n| simple(n)).collect(), span())
    }

    // ── requires_definite_assignment ──────────────────────────────────────

    #[test]
    fn plain_non_nilable_requires_assignment() {
        let registry = AliasRegistry::new();
        assert!(requires_definite_assignment(
            &decl(Some(simple("Integer")), None, SlotKind::Eager),
            &registry
        ));
    }

    #[test]
    fn untyped_does_not_require_assignment() {
        let registry = AliasRegistry::new();
        assert!(!requires_definite_assignment(
            &decl(None, None, SlotKind::Eager),
            &registry
        ));
    }

    #[test]
    fn defaulted_does_not_require_assignment() {
        let registry = AliasRegistry::new();
        let default = crate::ast::Expression::Literal(crate::ast::Literal::Integer(0), span());
        assert!(!requires_definite_assignment(
            &decl(Some(simple("Integer")), Some(default), SlotKind::Eager),
            &registry
        ));
    }

    #[test]
    fn late_does_not_require_assignment() {
        let registry = AliasRegistry::new();
        assert!(!requires_definite_assignment(
            &decl(Some(simple("Integer")), None, SlotKind::Late),
            &registry
        ));
    }

    // ── is_nilable_type_annotation ────────────────────────────────────────

    #[test]
    fn plain_class_is_not_nilable() {
        let registry = AliasRegistry::new();
        assert!(!is_nilable_type_annotation(&simple("Integer"), &registry));
    }

    #[test]
    fn union_with_nil_is_nilable() {
        let registry = AliasRegistry::new();
        assert!(is_nilable_type_annotation(
            &union(&["Integer", "Nil"]),
            &registry
        ));
    }

    #[test]
    fn union_with_undefined_object_is_nilable() {
        let registry = AliasRegistry::new();
        assert!(is_nilable_type_annotation(
            &union(&["Integer", "UndefinedObject"]),
            &registry
        ));
    }

    #[test]
    fn union_without_nil_is_not_nilable() {
        let registry = AliasRegistry::new();
        assert!(!is_nilable_type_annotation(
            &union(&["Integer", "String"]),
            &registry
        ));
    }

    #[test]
    fn alias_to_nilable_union_is_nilable() {
        let registry = alias_registry_with("JsonValue", union(&["Nil", "Boolean", "Integer"]));
        assert!(is_nilable_type_annotation(&simple("JsonValue"), &registry));
    }

    #[test]
    fn recursive_alias_admits_nil_only_through_its_unfolding() {
        let mut registry = AliasRegistry::new();
        for decl in [
            "type Tree = Nil | Integer | List(Tree)",
            "type Rows = Integer | List(Rows)",
        ] {
            registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
        }
        assert!(is_nilable_type_annotation(&simple("Tree"), &registry));
        assert!(!is_nilable_type_annotation(&simple("Rows"), &registry));
        let hierarchy = ClassHierarchy::with_builtins();
        let protocols = ProtocolRegistry::new();
        assert!(admits_nil_type_annotation(
            &simple("Tree"),
            &registry,
            &hierarchy,
            &protocols
        ));
        assert!(!admits_nil_type_annotation(
            &simple("Rows"),
            &registry,
            &hierarchy,
            &protocols
        ));
    }

    #[test]
    fn alias_to_non_nilable_type_is_not_nilable() {
        let registry = alias_registry_with("Positive", simple("Integer"));
        assert!(!is_nilable_type_annotation(&simple("Positive"), &registry));
    }

    #[test]
    fn intersection_nilable_only_if_every_operand_admits_nil() {
        let registry = AliasRegistry::new();
        let both_nilable = TypeAnnotation::Intersection {
            left: Box::new(union(&["Nil", "String"])),
            right: Box::new(union(&["Nil", "Integer"])),
            span: span(),
        };
        assert!(
            is_nilable_type_annotation(&both_nilable, &registry),
            "an intersection is nilable only when every operand admits nil"
        );

        let one_non_nilable = TypeAnnotation::Intersection {
            left: Box::new(union(&["Nil", "String"])),
            right: Box::new(simple("Integer")),
            span: span(),
        };
        assert!(
            !is_nilable_type_annotation(&one_non_nilable, &registry),
            "an intersection with one non-nilable operand is not nilable"
        );
    }

    #[test]
    fn negation_of_nil_is_not_nilable() {
        let registry = AliasRegistry::new();
        let negation = TypeAnnotation::Difference {
            base: Box::new(union(&["Nil", "String"])),
            excluded: Box::new(simple("Nil")),
            span: span(),
        };
        assert!(
            !is_nilable_type_annotation(&negation, &registry),
            "subtracting Nil from a nilable base is never nilable"
        );
    }

    #[test]
    fn negation_of_non_nil_stays_nilable_when_base_is() {
        let registry = AliasRegistry::new();
        let negation = TypeAnnotation::Difference {
            base: Box::new(union(&["Nil", "String"])),
            excluded: Box::new(simple("String")),
            span: span(),
        };
        assert!(
            is_nilable_type_annotation(&negation, &registry),
            "excluding a non-nilable member leaves a nilable base nilable"
        );
    }

    #[test]
    fn late_slot_kind_excluded_by_requires_definite_assignment_even_when_non_nilable() {
        let registry = AliasRegistry::new();
        let d = decl(Some(union(&["Integer", "String"])), None, SlotKind::Late);
        assert!(!is_nilable_type_annotation(
            d.type_annotation.as_ref().unwrap(),
            &registry
        ));
        assert!(!requires_definite_assignment(&d, &registry));
    }

    // ── requires_definite_assignment_for_declared_type ────────────────────

    #[test]
    fn declared_type_plain_non_nilable_no_default_eager_requires_assignment() {
        let registry = AliasRegistry::new();
        assert!(requires_definite_assignment_for_declared_type(
            &DeclaredType::simple("Integer"),
            false,
            SlotKind::Eager,
            &registry
        ));
    }

    #[test]
    fn declared_type_with_default_does_not_require_assignment() {
        let registry = AliasRegistry::new();
        assert!(!requires_definite_assignment_for_declared_type(
            &DeclaredType::simple("Integer"),
            true,
            SlotKind::Eager,
            &registry
        ));
    }

    #[test]
    fn declared_type_late_does_not_require_assignment_even_without_default() {
        let registry = AliasRegistry::new();
        assert!(!requires_definite_assignment_for_declared_type(
            &DeclaredType::simple("Integer"),
            false,
            SlotKind::Late,
            &registry
        ));
    }

    #[test]
    fn declared_type_nilable_union_does_not_require_assignment() {
        let registry = AliasRegistry::new();
        let ty = DeclaredType::union(vec![
            DeclaredType::simple("Integer"),
            DeclaredType::simple("Nil"),
        ]);
        assert!(!requires_definite_assignment_for_declared_type(
            &ty,
            false,
            SlotKind::Eager,
            &registry
        ));
    }

    #[test]
    fn declared_type_alias_to_nilable_does_not_require_assignment() {
        let registry = alias_registry_with("JsonValue", union(&["Nil", "Boolean", "Integer"]));
        assert!(!requires_definite_assignment_for_declared_type(
            &DeclaredType::simple("JsonValue"),
            false,
            SlotKind::Eager,
            &registry
        ));
    }

    // ── admits_nil_type_annotation (BT-4061: wide, subtype-style) ────────────

    #[test]
    fn admits_nil_object_dynamic_proto_object_but_part_a_does_not() {
        // The deliberate asymmetry between the two readings: B1 rejects
        // `late` on exactly the types `nil` can flow into, while Part A
        // keeps its narrow reading so the Warning (and the runtime
        // backstop) still fire on `:: Object`/`:: Dynamic` slots.
        let aliases = AliasRegistry::new();
        let hierarchy = ClassHierarchy::with_builtins();
        let protocols = ProtocolRegistry::new();
        for name in ["Object", "ProtoObject", "Dynamic"] {
            let annotation = simple(name);
            assert!(
                admits_nil_type_annotation(&annotation, &aliases, &hierarchy, &protocols),
                "{name} admits nil subtype-style (BT-4061)"
            );
            assert!(
                !is_nilable_type_annotation(&annotation, &aliases),
                "Part A keeps its narrow explicit-Nil reading for {name}"
            );
        }
    }

    #[test]
    fn admits_nil_plain_and_unknown_classes_admit_nothing() {
        let aliases = AliasRegistry::new();
        let hierarchy = ClassHierarchy::with_builtins();
        let protocols = ProtocolRegistry::new();
        for name in ["Integer", "Subprocess", "SomeUnknownClass"] {
            assert!(
                !admits_nil_type_annotation(&simple(name), &aliases, &hierarchy, &protocols),
                "{name} admits nothing"
            );
        }
    }

    #[test]
    fn admits_nil_unions_and_aliases_follow_members() {
        let hierarchy = ClassHierarchy::with_builtins();
        let protocols = ProtocolRegistry::new();
        let plain = AliasRegistry::new();
        assert!(admits_nil_type_annotation(
            &union(&["Integer", "Nil"]),
            &plain,
            &hierarchy,
            &protocols
        ));
        assert!(!admits_nil_type_annotation(
            &union(&["Integer", "String"]),
            &plain,
            &hierarchy,
            &protocols
        ));
        let aliased = alias_registry_with("JsonValue", union(&["Nil", "Boolean", "Integer"]));
        assert!(admits_nil_type_annotation(
            &simple("JsonValue"),
            &aliased,
            &hierarchy,
            &protocols
        ));
    }
}
