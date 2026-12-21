// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6313 (ADR 0161 step 2): [`assignable_alias_free`] pins each owner decision D1–D10
//! with the smallest pair that shows it, and the boundary function's alias
//! dependencies.

use super::super::assignability::{
    Mode, assignable_alias_free, assignable_with_variance, resolve_declared_boundary,
    return_refinement,
};
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::type_checker::TypeCx;

fn h() -> ClassHierarchy {
    ClassHierarchy::with_builtins()
}

fn ty(text: &str) -> InferredType {
    resolve_declared_boundary(&DeclaredType::parse(text), &h(), None, None, None).0
}

fn lenient(actual: &str, expected: &str) -> bool {
    assignable_alias_free(&ty(actual), &ty(expected), &h(), Mode::Lenient)
}

fn strict(actual: &str, expected: &str) -> bool {
    assignable_alias_free(&ty(actual), &ty(expected), &h(), Mode::Strict)
}

#[test]
fn nominal_subtyping_and_unknown_classes() {
    assert!(lenient("Integer", "Number"));
    assert!(strict("Integer", "Number"));
    assert!(!lenient("Number", "Integer"));
    assert!(!strict("Integer", "String"));
    // The unknown-class escape is the lenient mode's alone.
    assert!(lenient("NoSuchClass", "Integer"));
    assert!(!strict("NoSuchClass", "Integer"));
    assert!(lenient("Integer", "NoSuchClass"));
    assert!(!strict("Integer", "NoSuchClass"));
}

#[test]
fn d3_self_is_opaque_and_gradual_in_both_modes() {
    assert!(lenient("Integer", "Self"));
    assert!(strict("Integer", "Self"));
    assert!(strict("Self", "Integer"));
}

#[test]
fn d4_nil_spellings_resolve_to_one_class_and_reject_non_members() {
    assert!(strict("Nil", "UndefinedObject"));
    assert!(strict("Nil", "Integer | Nil"));
    assert!(strict("nil", "Integer | Nil"));
    // A lowercase `nil` member no longer disables the check for the union.
    assert!(!lenient("Float", "Integer | String | nil"));
    assert!(!strict("Float", "Integer | String | nil"));
    assert!(!lenient("#a", "nil"));
}

#[test]
fn d5_a_type_variable_is_gradual_in_both_modes() {
    assert!(lenient("A", "B"));
    assert!(strict("A", "B"));
    assert!(strict("T", "Integer"));
    assert!(strict("Integer", "T"));
    assert!(strict("List(T)", "List(Integer)"));
}

#[test]
fn d6_a_union_inside_a_type_argument_needs_every_member() {
    assert!(!lenient("Array(Integer | String)", "Array(Integer)"));
    assert!(!strict("Array(Integer | String)", "Array(Integer)"));
    assert!(lenient("Array(Integer)", "Array(Integer | String)"));
    assert!(lenient(
        "Array(Integer | String)",
        "Array(Integer | String)"
    ));
    assert!(!lenient("Array(Array(Integer))", "Array(Array(String))"));
}

#[test]
fn d7_a_union_actual_needs_every_member_in_both_modes() {
    assert!(!lenient("Integer | String", "Integer"));
    assert!(!strict("Integer | String", "Integer"));
    assert!(lenient("Integer | String", "String | Integer"));
    // Equal singleton unions agree whatever the member order.
    assert!(lenient(
        "#permanent | #transient",
        "#transient | #permanent"
    ));
    assert!(strict("#permanent | #transient", "#transient | #permanent"));
}

#[test]
fn d8_a_union_expected_is_judged_in_the_callers_mode() {
    assert!(lenient("Foo", "Integer | String"));
    assert!(!strict("Foo", "Integer | String"));
    assert!(strict("Integer", "Integer | String"));
    assert!(!strict("Float", "Integer | String"));
}

#[test]
fn d9_an_instance_is_not_a_class_now_class_literals_infer_meta() {
    // Step 4j deleted the shortcut that accepted any known class as `Class`.
    assert!(!lenient("Integer", "Class"));
    assert!(!lenient("Array(Integer)", "Class"));
    assert!(!strict("Integer", "Class"));
    assert!(lenient("Class", "Class"));
}

#[test]
fn d10_never_and_dynamic() {
    assert!(strict("Never", "Integer"));
    assert!(strict("Never", "Never"));
    assert!(strict("Never", "Class"));
    assert!(!lenient("Integer", "Never"));
    assert!(!strict("Integer", "Never"));
    // Gradual: `Dynamic` flows into and out of everything, `Never` included.
    assert!(strict("Dynamic", "Never"));
    assert!(strict("Dynamic", "Integer"));
    assert!(strict("Integer", "Dynamic"));
}

#[test]
fn singletons_are_below_symbol_not_the_reverse() {
    assert!(strict("#ok", "#ok"));
    assert!(strict("#ok", "Symbol"));
    assert!(strict("#ok", "#ok | #error"));
    assert!(!strict("#ok", "#error"));
    assert!(!lenient("Symbol", "#ok"));
    assert!(strict("#ok", "Object"));
    assert!(!strict("#ok", "String"));
}

#[test]
fn generic_arguments_and_positional_tuples() {
    assert!(lenient("Array", "Array(Integer)"));
    assert!(lenient("Array(Integer)", "Array"));
    assert!(!lenient("Array(Integer)", "Array(String)"));
    assert!(!lenient(
        "Tuple(Integer, String)",
        "Tuple(Integer, String, Symbol)"
    ));
    assert!(lenient("Tuple", "Tuple(Integer, String)"));
}

#[test]
fn variance_follows_the_class_not_the_mode() {
    let h = h();
    let covariant =
        |a: &str, e: &str| assignable_with_variance(&ty(a), &ty(e), &TypeCx::new(&h, None));
    // An unsealed or mutable class falls back to the strict rule.
    assert_eq!(
        covariant("Array(Integer)", "Array(Number)"),
        strict("Array(Integer)", "Array(Number)")
    );
    assert!(!covariant("Integer", "String"));
}

#[test]
fn return_refinement_is_conservative_for_opaque_types() {
    let h = h();
    let refines = |a: &str, e: &str| return_refinement(&ty(a), &ty(e), &TypeCx::new(&h, None));
    assert!(refines("Integer", "Number"));
    assert!(!refines("String | Result(String, Error)", "String"));
    assert!(refines("Integer", "Self"));
    assert!(refines("T", "Integer"));
    assert!(refines("Integer", "Integer | Nil"));
}

#[test]
fn the_boundary_returns_the_aliases_it_expanded() {
    let h = h();
    let (module, _) = crate::source_analysis::parse(crate::source_analysis::lex_with_eof(
        "type Speed = #slow | #fast\ntype Pace = Speed | #stop\n",
    ));
    let mut aliases = AliasRegistry::new();
    let _ = aliases.add_pre_loaded(
        AliasRegistry::extract_alias_infos(&module),
        &h,
        &crate::semantic_analysis::protocol_registry::ProtocolRegistry::new(),
        None,
    );
    let (resolved, deps) =
        resolve_declared_boundary(&DeclaredType::parse("Pace"), &h, Some(&aliases), None, None);
    assert_eq!(
        deps,
        vec![EcoString::from("Pace"), EcoString::from("Speed")]
    );
    assert!(assignable_alias_free(
        &ty("#slow"),
        &resolved,
        &h,
        Mode::Strict
    ));
    assert!(!assignable_alias_free(
        &ty("#other"),
        &resolved,
        &h,
        Mode::Strict
    ));
    let (plain, no_deps) = resolve_declared_boundary(
        &DeclaredType::parse("Integer"),
        &h,
        Some(&aliases),
        None,
        None,
    );
    assert_eq!(plain.display_name(), "Integer");
    assert!(no_deps.is_empty());
}

// ── step 2b: the set-operator, metatype, protocol and shape arms ────────────

mod arms {
    use super::super::bt6313_assignable_snapshot::{World, world};
    use super::*;
    use crate::semantic_analysis::type_checker::assignability::assignable_in;

    /// `text` resolved at the boundary of the fixture world (aliases expanded,
    /// `P class` a protocol metatype).
    fn resolved(w: &World, text: &str) -> InferredType {
        resolve_declared_boundary(
            &DeclaredType::parse(text),
            &w.hierarchy,
            Some(&w.aliases),
            Some(&w.protocols),
            None,
        )
        .0
    }

    fn fits(w: &World, actual: &InferredType, expected: &InferredType, mode: Mode) -> bool {
        assignable_in(
            actual,
            expected,
            &TypeCx::new(&w.hierarchy, Some(&w.protocols)),
            mode,
        )
    }

    fn accepts(w: &World, actual: &str, expected: &str) -> bool {
        fits(
            w,
            &resolved(w, actual),
            &resolved(w, expected),
            Mode::Lenient,
        )
    }

    fn accepts_strictly(w: &World, actual: &str, expected: &str) -> bool {
        fits(
            w,
            &resolved(w, actual),
            &resolved(w, expected),
            Mode::Strict,
        )
    }

    /// A class, or a symbol singleton spelled `#name` (the text boundary).
    fn spelled(name: &str) -> InferredType {
        match name.strip_prefix('#') {
            Some(symbol) => InferredType::singleton(symbol),
            None => InferredType::known(name),
        }
    }

    fn difference(w: &World, base: &str, excluded: &str) -> InferredType {
        InferredType::difference(
            &spelled(base),
            &spelled(excluded),
            TypeProvenance::Inferred(Span::default()),
            &TypeCx::new(&w.hierarchy, None),
        )
    }

    fn intersection(w: &World, a: &str, b: &str) -> InferredType {
        InferredType::intersect(
            &InferredType::known(a),
            &InferredType::known(b),
            TypeProvenance::Inferred(Span::default()),
            &TypeCx::new(&w.hierarchy, Some(&w.protocols)),
        )
    }

    #[test]
    fn a_protocol_is_judged_by_conformance_not_by_the_class_walk() {
        let w = world();
        assert!(accepts(&w, "Dog", "Speaker"));
        assert!(accepts(&w, "Animal", "Speaker"));
        assert!(accepts_strictly(&w, "Dog", "Speaker"));
        assert!(!accepts(&w, "Stone", "Speaker"));
        assert!(accepts(&w, "Stone", "Weighable"));
        // A protocol value is *some* conformer of its own protocol.
        assert!(accepts(&w, "Heavy", "Weighable"));
        assert!(!accepts(&w, "Weighable", "Heavy"));
        assert!(accepts(&w, "Heavy", "Object"));
        assert!(!accepts(&w, "Heavy", "Dog"));
        // A singleton conforms through `Symbol`.
        assert!(!accepts(&w, "#ok", "Speaker"));
        // Without a registry the protocol is a class like any other.
        assert!(!assignable_alias_free(
            &resolved(&w, "Dog"),
            &resolved(&w, "Weighable"),
            &w.hierarchy,
            Mode::Strict
        ));
    }

    #[test]
    fn a_class_object_is_judged_by_its_class_and_by_conformance() {
        let w = world();
        assert!(accepts(&w, "Dog class", "Animal class"));
        assert!(!accepts(&w, "Animal class", "Dog class"));
        assert!(accepts(&w, "Dog class", "Class"));
        assert!(accepts(&w, "Dog class", "Behaviour"));
        assert!(!accepts_strictly(&w, "Dog class", "Integer"));
        // ADR 0144: `C class <: P class` iff `C` conforms to `P`.
        assert!(accepts(&w, "Dog class", "Speaker class"));
        assert!(!accepts(&w, "Stone class", "Speaker class"));
        assert!(accepts(&w, "Heavy class", "Weighable class"));
        assert!(!accepts(&w, "Weighable class", "Heavy class"));
        // A union takes it when some member does (BT-4206).
        assert!(accepts(&w, "Dog class", "Integer | Animal class"));
        assert!(!accepts(&w, "Dog class", "Integer | Stone class"));
        // An instance is never a class object, a type variable always fits.
        assert!(!accepts(&w, "Dog", "Dog class"));
        assert!(accepts(&w, "T", "Dog class"));
        // A protocol literal is the protocol object, not a conformer's class object.
        let literal = InferredType::Meta {
            class_name: "Speaker".into(),
            provenance: TypeProvenance::Inferred(Span::default()),
        };
        assert!(!fits(
            &w,
            &literal,
            &resolved(&w, "Speaker class"),
            Mode::Lenient
        ));
        assert!(fits(&w, &literal, &resolved(&w, "Protocol"), Mode::Lenient));
    }

    #[test]
    fn a_difference_fits_its_base_minus_what_it_removes() {
        let w = world();
        let not_dog = difference(&w, "Animal", "Dog");
        let animal = InferredType::known("Animal");
        let dog = InferredType::known("Dog");
        assert!(!fits(&w, &animal, &not_dog, Mode::Lenient));
        assert!(!fits(&w, &dog, &not_dog, Mode::Lenient));
        assert!(!fits(
            &w,
            &InferredType::known("Stone"),
            &not_dog,
            Mode::Lenient
        ));
        // A gradual value fits first (ADR 0100).
        assert!(fits(&w, &InferredType::known("T"), &not_dog, Mode::Lenient));
        // `Symbol \ #north`: another singleton fits, `Symbol` itself does not.
        let not_north = difference(&w, "Symbol", "#north");
        assert!(fits(
            &w,
            &InferredType::singleton("south"),
            &not_north,
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &InferredType::singleton("north"),
            &not_north,
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &InferredType::known("Symbol"),
            &not_north,
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &InferredType::known("String"),
            &not_north,
            Mode::Lenient
        ));
        // A `\` value is judged by its base, and fits a `\` that removes less.
        assert!(fits(
            &w,
            &not_north,
            &InferredType::known("Symbol"),
            Mode::Lenient
        ));
        assert!(fits(&w, &not_north, &not_north, Mode::Lenient));
        assert!(!fits(
            &w,
            &InferredType::known("Symbol"),
            &not_north,
            Mode::Strict
        ));
    }

    #[test]
    fn a_protocol_is_never_provably_disjoint_from_a_class() {
        let w = world();
        // `Stone` conforms to `Weighable`, so it is not disjoint from it and
        // does not fit `Object \ Weighable`.
        let not_weighable = difference(&w, "Object", "Weighable");
        assert!(!fits(
            &w,
            &InferredType::known("Stone"),
            &not_weighable,
            Mode::Lenient
        ));
        // A class that does not conform is not provably disjoint either.
        assert!(!fits(
            &w,
            &InferredType::known("Dog"),
            &not_weighable,
            Mode::Lenient
        ));
    }

    #[test]
    fn deliberate_gaps_pinned_for_the_caller_migration() {
        let w = world();
        // A shape against a set operator is a mismatch, as `shape_assignable`
        // answers; judging it as a `Dictionary` is a step 4a-4 / 4f decision.
        let not_nil = difference(&w, "Object", "UndefinedObject");
        assert!(!fits(
            &w,
            &resolved(&w, "#{#x => Integer}"),
            &not_nil,
            Mode::Lenient
        ));
        // A singleton is never open-world: an unknown class does not fit `#ok`
        // even leniently, though it fits `Symbol` (as `assignable` does).
        assert!(!accepts(&w, "NoSuchClass", "#ok"));
        assert!(accepts(&w, "NoSuchClass", "Symbol"));
    }

    #[test]
    fn an_intersection_fits_only_what_fits_every_member() {
        let w = world();
        let dog_speaker = intersection(&w, "Dog", "Speaker");
        assert!(fits(
            &w,
            &InferredType::known("Dog"),
            &dog_speaker,
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &InferredType::known("Animal"),
            &dog_speaker,
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &InferredType::known("Stone"),
            &dog_speaker,
            Mode::Lenient
        ));
        // An intersection value fits what one of its class members fits.
        assert!(fits(
            &w,
            &dog_speaker,
            &InferredType::known("Animal"),
            Mode::Lenient
        ));
        assert!(!fits(
            &w,
            &dog_speaker,
            &InferredType::known("Stone"),
            Mode::Lenient
        ));
        // As a member of a union.
        let or_nil = InferredType::union_of(&[dog_speaker, InferredType::known("UndefinedObject")]);
        assert!(fits(
            &w,
            &InferredType::known("Dog"),
            &or_nil,
            Mode::Lenient
        ));
        assert!(fits(&w, &resolved(&w, "Nil"), &or_nil, Mode::Lenient));
        assert!(!fits(
            &w,
            &InferredType::known("Stone"),
            &or_nil,
            Mode::Lenient
        ));
    }

    #[test]
    fn a_shape_is_judged_structurally_with_no_string_rule() {
        let w = world();
        // A closed expected shape names every key it allows.
        assert!(!accepts(
            &w,
            "#{#name => String, #age => Integer}",
            "#{#name => String}"
        ));
        assert!(accepts(
            &w,
            "#{#name => String, #age => Integer}",
            "#{#name => String, ...}"
        ));
        assert!(accepts(&w, "#{#pet => Dog}", "#{#pet => Animal}"));
        assert!(!accepts(&w, "#{#pet => Animal}", "#{#pet => Dog}"));
        assert!(!accepts(
            &w,
            "#{#name => String}",
            "#{#name => String, #age => Integer}"
        ));
        assert!(accepts(&w, "#{#name => String}", "#{?#name => String}"));
        // A shape is a `Dictionary`; a typed `Dictionary` is not a shape.
        assert!(accepts(&w, "#{#name => String}", "Dictionary"));
        assert!(accepts(&w, "Dictionary", "#{#name => String}"));
        assert!(!accepts(
            &w,
            "Dictionary(Symbol, String)",
            "#{#name => String}"
        ));
        assert!(!accepts(&w, "#{#name => String}", "Integer"));
        assert!(!accepts(&w, "Integer", "#{#name => String}"));
        assert!(accepts(
            &w,
            "#{#pet => Dog} | Nil",
            "#{#pet => Animal} | Nil"
        ));
        // A shape inside a type argument of a block's result.
        assert!(accepts(
            &w,
            "Block(Integer, #{#pet => Dog})",
            "Block(Integer, #{#pet => Animal})"
        ));
        assert!(!accepts(
            &w,
            "Block(Integer, #{#pet => Animal})",
            "Block(Integer, #{#pet => Dog})"
        ));
        // A block's shape-typed parameter is contravariant.
        assert!(accepts(
            &w,
            "Block(#{#pet => Animal}, Integer)",
            "Block(#{#pet => Dog}, Integer)"
        ));
        assert!(!accepts(
            &w,
            "Block(#{#pet => Dog}, Integer)",
            "Block(#{#pet => Animal}, Integer)"
        ));
    }

    #[test]
    fn an_alias_is_expanded_at_the_boundary_and_judged_as_what_it_names() {
        let w = world();
        assert!(accepts_strictly(&w, "#slow", "Pace"));
        assert!(!accepts_strictly(&w, "#other", "Pace"));
        assert!(accepts_strictly(&w, "Nil", "Maybe"));
        assert!(accepts_strictly(&w, "Dog", "Cargo"));
        assert!(!accepts_strictly(&w, "Animal", "Cargo"));
        assert!(accepts_strictly(&w, "Pace", "Symbol"));
    }

    #[test]
    fn classifying_a_union_counts_the_members_that_fit() {
        use super::super::super::assignability::classify_union_members_assignable;
        let w = world();
        let judge = TypeCx::new(&w.hierarchy, Some(&w.protocols));
        let union = resolved(&w, "Dog | Stone | Nil");
        let InferredType::Union { members, .. } = &union else {
            panic!("a union: {union:?}");
        };
        let speaker = resolved(&w, "Speaker");
        let (fit, total, rest) =
            classify_union_members_assignable(members, &speaker, &judge, Mode::Lenient).unwrap();
        assert_eq!((fit, total), (1, 3));
        assert_eq!(rest.len(), 2);
        // A non-class member (here a class object) makes the union unclassifiable.
        let with_meta = resolved(&w, "Dog | Dog class");
        let InferredType::Union { members, .. } = &with_meta else {
            panic!("a union: {with_meta:?}");
        };
        assert!(
            classify_union_members_assignable(members, &speaker, &judge, Mode::Lenient).is_none()
        );
    }
}

/// ADR 0161 Gap 3 (BT-6314): `Self` is substituted with the receiver when the
/// boundary is given one, and is the opaque `Dynamic(SelfUnresolved)` when not.
#[test]
fn self_is_the_receiver_or_unresolved_at_the_boundary() {
    use crate::semantic_analysis::type_checker::DynamicReason;
    let h = h();
    let declared = DeclaredType::parse("Result(Self, Error)");
    let receiver = InferredType::known("Integer");

    let (with_receiver, _) = resolve_declared_boundary(&declared, &h, None, None, Some(&receiver));
    assert_eq!(
        with_receiver,
        InferredType::known_with_args("Result", vec![receiver, InferredType::known("Error")]),
    );

    let (without, _) = resolve_declared_boundary(&declared, &h, None, None, None);
    let InferredType::Known { type_args, .. } = &without else {
        panic!("expected Result(..), got {without:?}");
    };
    assert!(
        matches!(
            type_args[0],
            InferredType::Dynamic(DynamicReason::SelfUnresolved)
        ),
        "an unresolved `Self` is `Dynamic(SelfUnresolved)`, got {:?}",
        type_args[0]
    );
}
