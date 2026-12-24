// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 §4, §7: the `InferredType::AliasRef` variant, the judgement
//! context `TypeCx`, unfolding and head-normal forms, and the coinductive
//! `assignable`.
//!
//! These build a reference by hand from a registered declaration; the
//! resolver's own references are tested in `adr0164_recursive_alias`.

use super::super::assignability::{Mode, argument_slot_assignable, assignable_in};
use super::common::*;
use crate::semantic_analysis::alias_registry::{AliasDecl, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::type_checker::TypeCx;

fn registry(decls: &[&str]) -> AliasRegistry {
    let mut registry = AliasRegistry::new();
    for decl in decls {
        registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
    }
    registry
}

const JSON: &str = "type Json = Nil | Integer | List(Json)";

fn decl(registry: &AliasRegistry, name: &str) -> AliasDecl {
    registry.decl(name).expect("a declaration")
}

fn alias_ref(registry: &AliasRegistry, name: &str) -> InferredType {
    InferredType::AliasRef {
        name: name.into(),
        args: vec![],
        decl: decl(registry, name),
        provenance: TypeProvenance::Inferred(Span::default()),
    }
}

fn h() -> ClassHierarchy {
    ClassHierarchy::with_builtins()
}

// ---- Equality and display ----

#[test]
fn equality_compares_declaration_name_and_arguments_not_provenance() {
    let reg = registry(&[JSON]);
    let a = alias_ref(&reg, "Json");
    let b = InferredType::AliasRef {
        name: "Json".into(),
        args: vec![],
        decl: decl(&reg, "Json"),
        provenance: TypeProvenance::Declared(Span::new(3, 7)),
    };
    assert_eq!(a, b);
    let with_args = InferredType::AliasRef {
        name: "Json".into(),
        args: vec![InferredType::known("Integer")],
        decl: decl(&reg, "Json"),
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert_ne!(a, with_args);
    // Never equal to its body, or to anything else.
    assert_ne!(a, InferredType::known("Json"));
}

#[test]
fn a_redeclaration_under_the_same_name_is_another_declaration() {
    let old = registry(&[JSON]);
    let new = registry(&["type Json = Nil | String | List(Json)"]);
    assert_ne!(alias_ref(&old, "Json"), alias_ref(&new, "Json"));
    // The same text declared again is the same declaration.
    let same = registry(&[JSON]);
    assert_eq!(alias_ref(&old, "Json"), alias_ref(&same, "Json"));
}

#[test]
fn display_prints_the_name_never_the_body() {
    let reg = registry(&[JSON]);
    let r = alias_ref(&reg, "Json");
    assert_eq!(r.display_name(), "Json");
    assert_eq!(r.display_annotation(), "Json");
    assert_eq!(r.display_for_diagnostic().as_deref(), Some("Json"));
    let with_args = InferredType::AliasRef {
        name: "Tree".into(),
        args: vec![InferredType::known("UndefinedObject")],
        decl: decl(&reg, "Json"),
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert_eq!(with_args.display_name(), "Tree(UndefinedObject)");
    assert_eq!(
        with_args.display_for_diagnostic().as_deref(),
        Some("Tree(Nil)")
    );
    // Inside a union, as one member.
    let union = InferredType::union_of(&[r, InferredType::known("String")]);
    assert_eq!(union.display_name(), "Json | String");
}

#[test]
fn an_alias_tag_on_a_reference_displays_the_outer_name() {
    // `type Doc = Json` with `Json` recursive: `Doc` expands eagerly to
    // `Json`'s reference, displayed through `Doc`.
    let reg = registry(&[JSON]);
    let tagged = alias_ref(&reg, "Json").tag_alias_expansion("Doc".into(), Span::default());
    assert_eq!(tagged, alias_ref(&reg, "Json"));
    assert_eq!(
        tagged.display_for_diagnostic().as_deref(),
        Some("Doc (Json)")
    );
    // A tag naming the reference's own alias prints the name once.
    let own = alias_ref(&reg, "Json").tag_alias_expansion("Json".into(), Span::default());
    assert_eq!(own.display_for_diagnostic().as_deref(), Some("Json"));
}

#[test]
fn a_reference_is_no_single_class() {
    let reg = registry(&[JSON]);
    let r = alias_ref(&reg, "Json");
    assert_eq!(r.as_known(), None);
    assert_eq!(r.selector_class(), None);
    assert!(r.provenance().is_some());
}

// ---- Unions ----

#[test]
fn union_of_keeps_a_reference_as_one_member_and_dedups_equal_ones() {
    let reg = registry(&[JSON]);
    let r = alias_ref(&reg, "Json");
    let u = InferredType::union_of(&[r.clone(), InferredType::known("Integer"), r.clone()]);
    let InferredType::Union { members, .. } = &u else {
        panic!("a union: {u:?}");
    };
    assert_eq!(members, &vec![r.clone(), InferredType::known("Integer")]);
    // A lone reference stays itself, never unfolded.
    assert_eq!(InferredType::union_of(&[r.clone(), InferredType::Never]), r);
    // References to two declarations of one name are two members.
    let other = alias_ref(&registry(&["type Json = Nil | List(Json)"]), "Json");
    let InferredType::Union { members, .. } = InferredType::union_of(&[r, other]) else {
        panic!("a union");
    };
    assert_eq!(members.len(), 2);
}

// ---- Unfolding and the judgements ----

#[test]
fn assignable_unfolds_a_reference_coinductively() {
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    let int = InferredType::known("Integer");
    let string = InferredType::known("String");
    let list_of = |t: InferredType| InferredType::Known {
        class_name: "List".into(),
        type_args: vec![t],
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    for mode in [Mode::Lenient, Mode::Strict] {
        assert!(assignable_in(&int, &r, &cx, mode), "{mode:?}");
        assert!(!assignable_in(&string, &r, &cx, mode), "{mode:?}");
        assert!(!assignable_in(&r, &int, &cx, mode), "{mode:?}");
        assert!(assignable_in(&r, &InferredType::known("Object"), &cx, mode));
        assert!(assignable_in(&r, &r, &cx, mode));
        // `List(Json)` is one of `Json`'s members: judging it assumes the
        // pair `(Json, Json)` on the way down and closes the cycle.
        assert!(assignable_in(&list_of(r.clone()), &r, &cx, mode));
        assert!(assignable_in(&list_of(int.clone()), &r, &cx, mode));
        assert!(!assignable_in(&list_of(string.clone()), &r, &cx, mode));
        // A union is judged member by member against the unfolded reference.
        let u = InferredType::union_of(&[int.clone(), InferredType::known("UndefinedObject")]);
        assert!(assignable_in(&u, &r, &cx, mode));
        assert!(!assignable_in(&r, &u, &cx, mode));
    }
    // The query leaves no assumption behind.
    assert!(!cx.unfold_memo().exceeded());
    assert!(TypeChecker::shape_assignable(&r, &string, &cx).is_err());
}

#[test]
fn independently_declared_aliases_of_the_same_structure_are_interchangeable() {
    let reg = registry(&[
        "type JsonA = Nil | Integer | String | List(JsonA)",
        "type JsonB = Nil | Integer | String | List(JsonB)",
        "type JsonC = Nil | Integer | List(JsonC)",
    ]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let (a, b, c) = (
        alias_ref(&reg, "JsonA"),
        alias_ref(&reg, "JsonB"),
        alias_ref(&reg, "JsonC"),
    );
    assert_ne!(a, b);
    for mode in [Mode::Lenient, Mode::Strict] {
        assert!(assignable_in(&a, &b, &cx, mode), "{mode:?}");
        assert!(assignable_in(&b, &a, &cx, mode), "{mode:?}");
        // A narrower structure is below a wider one, not above it.
        assert!(assignable_in(&c, &a, &cx, mode), "{mode:?}");
        assert!(!assignable_in(&a, &c, &cx, mode), "{mode:?}");
    }
    assert!(!cx.unfold_memo().exceeded());
}

#[test]
fn a_context_without_an_alias_table_judges_a_reference_gradually() {
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None);
    let r = alias_ref(&reg, "Json");
    assert_eq!(
        cx.unfold(&r),
        Some(InferredType::Dynamic(DynamicReason::Unknown))
    );
    for mode in [Mode::Lenient, Mode::Strict] {
        assert!(assignable_in(&r, &InferredType::known("String"), &cx, mode));
        assert!(assignable_in(&InferredType::known("String"), &r, &cx, mode));
    }
}

#[test]
fn a_stale_or_unknown_declaration_unfolds_to_dynamic() {
    let old = registry(&[JSON]);
    let new = registry(&["type Json = Nil | String | List(Json)"]);
    let hierarchy = h();
    let stale = alias_ref(&old, "Json");
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&new));
    assert_eq!(
        cx.unfold(&stale),
        Some(InferredType::Dynamic(DynamicReason::AliasRedefined))
    );
    assert_eq!(
        cx.head_normal(&stale),
        InferredType::Dynamic(DynamicReason::AliasRedefined)
    );
    let empty = AliasRegistry::new();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&empty));
    assert_eq!(
        cx.unfold(&stale),
        Some(InferredType::Dynamic(DynamicReason::AliasRedefined))
    );
    // Not a reference: nothing to unfold.
    assert_eq!(cx.unfold(&InferredType::known("Integer")), None);
}

#[test]
fn unfolding_is_memoised_per_declaration_and_records_the_alias_as_consulted() {
    use crate::semantic_analysis::consulted::ConsultedScope;
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    let scope = ConsultedScope::begin();
    let body = cx.unfold(&r).expect("a reference");
    let consulted = scope.finish();
    assert!(consulted.names.contains("Json"), "{consulted:?}");
    assert_eq!(
        body.display_name(),
        "UndefinedObject | Integer | List(Json)"
    );
    assert_eq!(cx.unfold_memo().len(), 1);
    assert_eq!(cx.unfold(&r), Some(body));
    assert_eq!(cx.unfold_memo().len(), 1);
}

#[test]
fn head_normal_unfolds_the_top_and_union_members_only() {
    let reg = registry(&[JSON, "type Doc = Json | String"]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    assert_eq!(
        cx.head_normal(&r).display_name(),
        "UndefinedObject | Integer | List(Json)"
    );
    let u = InferredType::union_of(&[r.clone(), InferredType::known("String")]);
    assert_eq!(
        cx.head_normal(&u).display_name(),
        "UndefinedObject | Integer | List(Json) | String"
    );
    // A reference under a type argument stays lazy.
    let nested = InferredType::Known {
        class_name: "List".into(),
        type_args: vec![r],
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert_eq!(cx.head_normal(&nested), nested);
}

#[test]
fn a_failed_pair_takes_what_rests_on_it_and_a_query_forgets_its_verdicts() {
    use super::super::type_context::{Assumed, Judgement};
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    let int = InferredType::known("Integer");
    let string = InferredType::known("String");
    assert_eq!(
        cx.assume(&r, &int, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    // Assumed on the current path.
    assert_eq!(
        cx.assume(&r, &int, Judgement::Assignable(Mode::Strict)),
        Assumed::Holds
    );
    // A pair judged true is kept while the pairs it was reached under stand...
    assert_eq!(
        cx.assume(&string, &r, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    cx.discharge(true);
    assert_eq!(
        cx.assume(&string, &r, Judgement::Assignable(Mode::Strict)),
        Assumed::Holds
    );
    // ...and a nested pair that fails is remembered as false, and forgets the
    // true reached under it, but not the one reached before it.
    assert_eq!(
        cx.assume(&r, &string, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    assert_eq!(
        cx.assume(&int, &r, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    cx.discharge(true);
    cx.discharge(false);
    assert_eq!(
        cx.assume(&r, &string, Judgement::Assignable(Mode::Strict)),
        Assumed::Refuted
    );
    assert_eq!(
        cx.assume(&string, &r, Judgement::Assignable(Mode::Strict)),
        Assumed::Holds
    );
    assert_eq!(
        cx.assume(&int, &r, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    cx.discharge(true);
    // The query ends: its verdicts go with it.
    cx.discharge(true);
    assert_eq!(
        cx.assume(&r, &string, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    cx.discharge(true);
    assert_eq!(
        cx.assume(&r, &int, Judgement::Assignable(Mode::Strict)),
        Assumed::Pushed
    );
    cx.discharge(true);
}

#[test]
fn a_union_slot_with_a_reference_member_is_judged_not_skipped() {
    // `argument_slot_assignable` skips a union actual whole when a member is
    // no plain class; a reference is judged like one (ADR 0164 §4), so the
    // `String` member still fails against `Integer`.
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let actual = InferredType::Union {
        members: vec![alias_ref(&reg, "Json"), InferredType::known("String")],
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert!(!argument_slot_assignable(
        &actual,
        &InferredType::known("Integer"),
        &cx
    ));
    // A `Dynamic` member still skips the slot.
    let gradual = InferredType::Union {
        members: vec![
            InferredType::Dynamic(DynamicReason::Unknown),
            InferredType::known("String"),
        ],
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert!(argument_slot_assignable(
        &gradual,
        &InferredType::known("Integer"),
        &cx
    ));
}

#[test]
fn intersect_head_normalises_a_reference() {
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    let int = InferredType::known("Integer");
    let prov = TypeProvenance::Inferred(Span::default());
    assert_eq!(InferredType::intersect(&r, &int, prov.clone(), &cx), int);
    assert_eq!(InferredType::intersect(&int, &r, prov.clone(), &cx), int);
    assert_eq!(
        InferredType::intersect(&r, &InferredType::known("String"), prov.clone(), &cx),
        InferredType::Never
    );
    assert_eq!(InferredType::intersect(&r, &r, prov, &cx), r);
}

#[test]
fn difference_head_normalises_a_reference() {
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    let int = InferredType::known("Integer");
    let prov = TypeProvenance::Inferred(Span::default());
    assert_eq!(
        InferredType::difference(&r, &int, prov.clone(), &cx).display_name(),
        "UndefinedObject | List(Json)"
    );
    assert_eq!(
        InferredType::difference(&int, &r, prov.clone(), &cx),
        InferredType::Never
    );
    assert_eq!(
        InferredType::difference(&r, &r, prov.clone(), &cx),
        InferredType::Never
    );
    let u = InferredType::union_of(&[r.clone(), InferredType::known("String")]);
    assert_eq!(
        InferredType::difference(&u, &r, prov, &cx),
        InferredType::known("String")
    );
}

#[test]
fn non_nil_type_unfolds_a_reference_to_drop_its_nil() {
    let reg = registry(&[JSON, "type Rows = List(Rows)"]);
    let cx = TypeCx::structural().with_aliases(Some(&reg));
    let r = alias_ref(&reg, "Json");
    assert_eq!(
        TypeChecker::non_nil_type(&r, &cx).display_name(),
        "Integer | List(Json)"
    );
    let nullable = InferredType::union_of(&[r.clone(), InferredType::known("UndefinedObject")]);
    assert_eq!(
        TypeChecker::non_nil_type(&nullable, &cx).display_name(),
        "Integer | List(Json)"
    );
    // A reference whose unfolding is no union has no nil to drop.
    let rows = alias_ref(&reg, "Rows");
    assert_eq!(TypeChecker::non_nil_type(&rows, &cx), rows);
}

#[test]
fn contains_shape_reads_a_references_arguments() {
    let reg = registry(&[JSON]);
    let cx = TypeCx::structural();
    assert!(!alias_ref(&reg, "Json").contains_shape(&cx));
    let shape_arg = InferredType::AliasRef {
        name: "Json".into(),
        args: vec![InferredType::Shape {
            fields: vec![],
            open: true,
            provenance: TypeProvenance::Inferred(Span::default()),
        }],
        decl: decl(&reg, "Json"),
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    assert!(shape_arg.contains_shape(&cx));
}

// ---- The context ----

#[test]
fn a_context_starts_with_an_empty_memo_shared_with_its_views() {
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&reg));
    assert_eq!(cx.unfold_memo().len(), 0);
    assert!(cx.aliases().is_some_and(|a| a.has_alias("Json")));
    let structural = cx.without_hierarchy();
    assert!(structural.nominal().is_none());
    assert!(structural.aliases().is_some());
    let d = decl(&reg, "Json");
    structural
        .unfold_memo()
        .insert(d.clone(), vec![], InferredType::known("Integer"));
    // The view's memo is the context's.
    assert_eq!(cx.unfold_memo().len(), 1);
    assert_eq!(
        cx.unfold_memo().get(&d, &[]),
        Some(InferredType::known("Integer"))
    );
    assert_eq!(
        cx.unfold_memo().get(&d, &[InferredType::known("Integer")]),
        None
    );
    // Inserting the same key again keeps one entry.
    cx.unfold_memo()
        .insert(d, vec![], InferredType::known("String"));
    assert_eq!(cx.unfold_memo().len(), 1);
}

#[test]
fn every_context_the_checker_builds_has_its_alias_table_and_one_memo() {
    // Handover 1 and 2 of phase 4a: the checker owns one memo per analysis
    // and lends it, with the alias table, to every context it builds.
    let reg = registry(&[JSON]);
    let hierarchy = h();
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(reg);
    let d = decl(checker.alias_registry.as_deref().expect("set"), "Json");
    checker
        .cx(&hierarchy)
        .unfold_memo()
        .insert(d.clone(), vec![], InferredType::known("Integer"));
    let parts = checker.cx_parts();
    let resolution = checker.resolution_context(&hierarchy);
    let views = [
        checker.cx(&hierarchy),
        checker.structural_cx(),
        parts.cx(&hierarchy),
        resolution.cx(&hierarchy),
        resolution.structural_cx(),
    ];
    for view in &views {
        assert!(view.aliases().is_some_and(|a| a.has_alias("Json")));
        assert_eq!(
            view.unfold_memo().get(&d, &[]),
            Some(InferredType::known("Integer"))
        );
    }
    // A new checker is a new analysis: a new memo.
    let fresh = TypeChecker::new();
    assert_eq!(fresh.cx(&hierarchy).unfold_memo().len(), 0);
}

#[test]
fn a_context_without_a_hierarchy_judges_against_an_empty_one() {
    let cx = TypeCx::structural();
    assert!(cx.nominal().is_none());
    assert!(!cx.hierarchy().has_class("Integer"));
}

// ---- The expanders stop at a recursive alias ----

#[test]
fn structural_expansion_leaves_a_recursive_alias_as_its_name() {
    let reg = registry(&[JSON, "type Doc = Json | String", "type Num = Integer"]);
    let mut seen = Vec::new();
    let expanded =
        reg.expand_structural(&DeclaredType::parse("Doc | Num"), &|_| false, &mut |name| {
            seen.push(name.to_string());
        });
    assert_eq!(expanded.to_string(), "Json | String | Integer");
    seen.sort();
    assert_eq!(seen, ["Doc", "Json", "Num"]);
    let json = reg.expand_structural(&DeclaredType::simple("Json"), &|_| false, &mut |_| {});
    assert_eq!(json, DeclaredType::simple("Json"));
}

#[test]
fn checker_alias_expansion_stops_at_a_recursive_alias() {
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(std::sync::Arc::new(registry(&[
        JSON,
        "type Doc = Json",
        "type Num = Integer",
    ])));
    assert_eq!(checker.alias_expansion(&DeclaredType::simple("Json")), None);
    assert_eq!(
        checker
            .alias_expansion(&DeclaredType::simple("Doc"))
            .map(|(name, body)| (name.to_string(), body.to_string())),
        Some(("Doc".into(), "Json".into()))
    );
    assert_eq!(
        checker
            .alias_expansion(&DeclaredType::simple("Num"))
            .map(|(name, body)| (name.to_string(), body.to_string())),
        Some(("Num".into(), "Integer".into()))
    );
    // A recursive alias it stopped at is still a dependency.
    assert!(checker.referenced_aliases.snapshot().contains("Json"));
}
