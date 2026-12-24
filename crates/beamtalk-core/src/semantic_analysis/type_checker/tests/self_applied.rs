// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `Self(T1, …, Tn)` return types: the receiver's class with the declaring
//! class's type parameters replaced by new arguments.
//!
//! `Collection>>collect:` and both `parallelCollect:` forms are declared
//! `Block(E, R) -> Self(R)`, so every collection without its own override
//! (`Set`, `Bag`, `Queue`, and now `List`/`Array` for `parallelCollect:`)
//! types its result with the block's result type, not its old element type.

use super::super::*;
use super::common::*;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::semantic_analysis::type_checker::inference::generics::SelfAppliedTarget;
use crate::source_analysis::{Severity, Span};

/// The inferred return type of the unannotated instance method `selector` on
/// `class` in `source`, and every diagnostic.
fn returns(source: &str, class: &str, selector: &str) -> (String, Vec<Diagnostic>) {
    let (types, diagnostics) = return_types_and_diags(source);
    let key = (EcoString::from(class), EcoString::from(selector), false);
    let ty = types
        .get(&key)
        .unwrap_or_else(|| panic!("no inferred return type for {class}>>{selector}: {types:?}"))
        .display_name()
        .to_string();
    (ty, diagnostics)
}

/// `body` as the body of `Probe>>probe: x :: <param>`, its inferred type.
fn probe(param: &str, body: &str) -> String {
    let source = format!("Object subclass: Probe\n  probe: x :: {param} => {body}\n");
    let (ty, diagnostics) = returns(&source, "Probe", "probe:");
    let errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert!(errors.is_empty(), "{source}\nerrors: {errors:#?}");
    ty
}

/// Errors in `source`'s diagnostics whose message contains `needle`.
fn errors_containing(source: &str, needle: &str) -> Vec<Diagnostic> {
    diags(source)
        .into_iter()
        .filter(|d| d.severity == Severity::Error && d.message.contains(needle))
        .collect()
}

// ---- Collection>>collect: / parallelCollect: through Self(R) ----

#[test]
fn set_collect_types_with_the_block_result() {
    assert_eq!(
        probe("Set(Integer)", "x collect: [:e | e printString]"),
        "Set(String)"
    );
}

#[test]
fn set_with_all_collect_types_with_the_block_result() {
    let source =
        "Object subclass: Probe\n  probe => (Set withAll: #(1, 2)) collect: [:e | e printString]\n";
    assert_eq!(returns(source, "Probe", "probe").0, "Set(String)");
}

#[test]
fn bag_and_queue_collect_type_with_the_block_result() {
    assert_eq!(
        probe("Bag(Integer)", "x collect: [:e | e printString]"),
        "Bag(String)"
    );
    assert_eq!(
        probe("Queue(Integer)", "x collect: [:e | e printString]"),
        "Queue(String)"
    );
}

#[test]
fn list_and_array_parallel_collect_type_with_the_block_result() {
    // The `List` and `Array` `parallelCollect:` overrides are gone: the
    // inherited `Self(R)` gives the same type.
    assert_eq!(
        probe("List(Integer)", "x parallelCollect: [:e | e printString]"),
        "List(String)"
    );
    assert_eq!(
        probe("Array(Integer)", "x parallelCollect: [:e | e printString]"),
        "Array(String)"
    );
    assert_eq!(
        probe(
            "List(Integer)",
            "x parallelCollect: [:e | e printString] maxConcurrency: 2"
        ),
        "List(String)"
    );
}

#[test]
fn list_parallel_collect_of_tuples_is_a_list_of_tuples() {
    let ty = probe("List(Integer)", "x parallelCollect: [:e | {e, e}]");
    assert!(ty.starts_with("List(Tuple"), "got {ty}");
}

#[test]
fn untyped_block_gives_dynamic_element() {
    // A block whose result type is unknown leaves `R` unbound: `Set(Dynamic)`.
    let source =
        "Object subclass: Probe\n  probe: x :: Set(Integer) with: b :: Block => x collect: b\n";
    let ty = returns(source, "Probe", "probe:with:").0;
    assert!(ty.starts_with("Set(Dynamic"), "got {ty}");
}

#[test]
fn tuple_collect_stays_tuple() {
    // `Tuple` has no type parameters and inherits `Collection` unparameterised:
    // the bare receiver class, as plain `Self` gives (amendment 1).
    assert_eq!(probe("Tuple", "x collect: [:e | e]"), "Tuple");
}

#[test]
fn string_collect_keeps_its_override() {
    assert_eq!(probe("String", "x collect: [:c | c uppercase]"), "String");
}

// ---- Mapping through the inheritance chain ----

/// A generic base with a `Self(R)` method, the subclass header, and a probe.
fn mapped(subclass: &str, receiver: &str) -> String {
    let source = format!(
        "Object subclass: Base(E)\n  \
           remap: b :: Block(E, R) -> Self(R) => self\n\
         {subclass}\n\
         Object subclass: Probe\n  \
           probe: x :: {receiver} => x remap: [:e | 42]\n"
    );
    returns(&source, "Probe", "probe:").0
}

#[test]
fn self_applied_on_the_declaring_class() {
    assert_eq!(mapped("", "Base(String)"), "Base(Integer)");
}

#[test]
fn self_applied_keeps_unmapped_receiver_parameters() {
    // `Pair(K, V)` extends `Base(V)`: `E := R` lands in `V`, `K` is kept —
    // the `Dictionary(K, V)` shape.
    assert_eq!(
        mapped("Base(V) subclass: Pair(K, V)", "Pair(String, Symbol)"),
        "Pair(String, Integer)"
    );
}

#[test]
fn self_applied_follows_a_forwarded_parameter() {
    assert_eq!(
        mapped("Base(E) subclass: Same(E)", "Same(String)"),
        "Same(Integer)"
    );
}

#[test]
fn self_applied_does_not_link_parameters_by_name() {
    // BT-7030: nothing says that the two `E`s are the same.
    assert_eq!(
        mapped("Base subclass: Same(E)", "Same(String)"),
        "Base(Integer)"
    );
}

#[test]
fn self_applied_on_a_fixed_parameter_is_the_declaring_class() {
    // `Fixed` extends `Base(String)`: nowhere to put `R`.
    assert_eq!(
        mapped("Base(String) subclass: Fixed", "Fixed"),
        "Base(Integer)"
    );
}

#[test]
fn self_applied_on_an_unparameterised_subclass_is_the_receiver() {
    assert_eq!(mapped("Base subclass: Raw", "Raw"), "Raw");
}

#[test]
fn self_applied_on_a_nested_parameter_is_the_declaring_class() {
    assert_eq!(
        mapped("Base(List(X)) subclass: Nest(X)", "Nest(String)"),
        "Base(Integer)"
    );
}

#[test]
fn self_applied_on_a_duplicated_parameter_is_the_declaring_class() {
    let source = "Object subclass: Two(A, B)\n  \
                    both: b :: Block(A, R) -> Self(R, R) => self\n\
                  Two(X, X) subclass: Dup(X)\n\
                  Object subclass: Probe\n  \
                    probe: x :: Dup(String) => x both: [:e | 42]\n";
    assert_eq!(
        returns(source, "Probe", "probe:").0,
        "Two(Integer, Integer)"
    );
}

#[test]
fn self_applied_resolves_per_union_member() {
    let (_, hierarchy) = parse_and_build(
        "Object subclass: Base(E)\n  \
           remap: b :: Block(E, R) -> Self(R) => self\n\
         Base(V) subclass: Pair(K, V)\n",
    );
    let module = parse_ok("x remap: [:e | 42]");
    let generic = |class: &str, args: &[&str]| InferredType::Known {
        class_name: class.into(),
        type_args: args.iter().map(|a| InferredType::known(*a)).collect(),
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    let receiver = InferredType::union_of(&[
        generic("Base", &["String"]),
        generic("Pair", &["Symbol", "String"]),
    ]);
    let ty = infer_with_locals(
        &module.expressions[0].expression,
        &hierarchy,
        &[("x", receiver)],
    );
    assert_eq!(ty.display_name(), "Base(Integer) | Pair(Symbol, Integer)");
}

#[test]
fn self_applied_through_super_resolves_against_the_current_class() {
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => self\n\
                  Base(E) subclass: Sub(E)\n  \
                    viaSuper => super remap: [:e | 42]\n";
    let ty = returns(source, "Sub", "viaSuper").0;
    assert!(ty == "Sub(Integer)" || ty == "Base(Integer)", "got {ty}");
}

/// BT-6789: `Self(R)` over `super` is positioned against the sender's own
/// parameters. A sender that fixes the parameter has nowhere to put `R`, so
/// the answer is the declaring class, as for any inherited send.
#[test]
fn self_applied_through_super_maps_renamed_and_fixed_parameters() {
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => self\n\
                  Base(T) subclass: Sub(T)\n  \
                    viaSuper => super remap: [:e | \"x\"]\n\
                  Base(Integer) subclass: Fixed\n  \
                    viaSuper => super remap: [:e | \"x\"]\n";
    assert_eq!(returns(source, "Sub", "viaSuper").0, "Sub(String)");
    assert_eq!(returns(source, "Fixed", "viaSuper").0, "Base(String)");
}

#[test]
fn stdlib_collection_classes_map_self_applied() {
    // Where `Collection(E)`'s `E` lands in each stdlib collection.
    let hierarchy = ClassHierarchy::with_builtins();
    let target = |class: &str| TypeChecker::self_applied_target(&hierarchy, class, "Collection");
    for class in ["List", "Array", "Set", "Bag", "Queue"] {
        assert_eq!(
            target(class),
            SelfAppliedTarget::Receiver(vec![0]),
            "{class}"
        );
    }
    // `Dictionary(K, V)` extends `Collection(V)`: `R` lands in `V`, `K` is kept.
    assert_eq!(target("Dictionary"), SelfAppliedTarget::Receiver(vec![1]));
    // `Interval` extends `Collection(Integer)`: the declaring class.
    assert_eq!(target("Interval"), SelfAppliedTarget::Declaring);
    // No type parameters, `Collection` inherited unparameterised: the receiver.
    for class in ["Tuple", "Binary", "String"] {
        assert_eq!(target(class), SelfAppliedTarget::Raw, "{class}");
    }
}

// ---- Checking the declaring method's body ----

#[test]
fn declaring_body_is_checked_against_the_declaring_class() {
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => 42\n";
    let found: Vec<_> = diags(source)
        .into_iter()
        .filter(|d| d.message.contains("declares return type"))
        .collect();
    assert_eq!(found.len(), 1, "{found:#?}");
    assert!(found[0].message.contains("Base(R)"), "{found:#?}");
}

// ---- Diagnostics ----

#[test]
fn self_applied_in_a_parameter_is_an_error() {
    let source = "Object subclass: Base(E)\n  take: x :: Self(E) => x\n";
    assert_eq!(
        errors_containing(source, "only allowed as the whole return type").len(),
        1
    );
}

#[test]
fn self_applied_nested_in_a_return_type_is_an_error() {
    for ret in ["Self(R) | Nil", "Result(Self(R), Error)"] {
        let source =
            format!("Object subclass: Base(E)\n  remap: b :: Block(E, R) -> {ret} => nil\n");
        assert_eq!(
            errors_containing(&source, "only allowed as the whole return type").len(),
            1,
            "{source}"
        );
    }
}

#[test]
fn self_applied_in_a_field_or_local_is_an_error() {
    let source = "Object subclass: Base(E)\n  \
                    field: f :: Self(E) = nil\n  \
                    m => y :: Self(E) := nil. y\n";
    assert_eq!(
        errors_containing(source, "only allowed as the whole return type").len(),
        2
    );
}

#[test]
fn self_applied_on_a_non_generic_class_is_an_error() {
    let source = "Object subclass: Plain\n  remap: b :: Block(Integer, R) -> Self(R) => self\n";
    let found = errors_containing(source, "needs a generic class");
    assert_eq!(found.len(), 1, "{:#?}", diags(source));
    assert!(found[0].message.contains("`Plain` has no type parameters"));
}

#[test]
fn self_applied_with_the_wrong_arity_is_an_error() {
    let source = "Object subclass: Base(E)\n  remap: b :: Block(E, R) -> Self(R, R) => self\n";
    let found = errors_containing(source, "takes 1 type argument for `Base`");
    assert_eq!(found.len(), 1, "{:#?}", diags(source));
}

#[test]
fn self_applied_on_the_class_side_is_an_error() {
    let source = "Object subclass: Base(E)\n  class make -> Self(Integer) => self new\n";
    assert_eq!(
        errors_containing(source, "only allowed as the whole return type").len(),
        1
    );
}

#[test]
fn self_applied_in_a_protocol_is_an_error() {
    let source = "Protocol define: Mappable(E)\n  remap: b :: Block(E, R) -> Self(R)\n";
    let found = errors_containing(source, "only allowed as the whole return type");
    assert_eq!(found.len(), 1, "{:#?}", diags(source));
}

// ---- Overrides ----

/// Warnings about an override's return type in `source`.
fn override_warnings(source: &str) -> Vec<Diagnostic> {
    diags(source)
        .into_iter()
        .filter(|d| d.message.contains("incompatible with parent's"))
        .collect()
}

#[test]
fn override_with_the_receiver_class_and_a_renamed_variable_is_accepted() {
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => self\n\
                  Base(E) subclass: Sub(E)\n  \
                    remap: b :: Block(E, T) -> Sub(T) => self\n";
    assert!(override_warnings(source).is_empty(), "{:#?}", diags(source));
}

#[test]
fn override_narrowing_a_fixed_parameter_class_is_accepted() {
    // `Interval>>collect: -> List(R)`: `List(R)` is a `Base(R)`-shaped
    // `Collection(R)`; here a `Base(R)` subclass stands in.
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => self\n\
                  Base(E) subclass: Other(E)\n\
                  Base(String) subclass: Fixed\n  \
                    remap: b :: Block(String, R) -> Other(R) => Other new\n";
    assert!(override_warnings(source).is_empty(), "{:#?}", diags(source));
}

#[test]
fn override_with_an_unrelated_type_warns() {
    let source = "Object subclass: Base(E)\n  \
                    remap: b :: Block(E, R) -> Self(R) => self\n\
                  Base(E) subclass: Sub(E)\n  \
                    remap: b :: Block(E, R) -> String => \"x\"\n";
    assert_eq!(override_warnings(source).len(), 1, "{:#?}", diags(source));
}

// ---- `-> Self class` must answer the receiver's class (species) ----

#[test]
fn self_class_answering_an_unrelated_class_is_an_error() {
    let source = "Object subclass: Mine\n  species -> Self class => List\n";
    let found = errors_containing(source, "declares return type Self class");
    assert_eq!(found.len(), 1, "{:#?}", diags(source));
}

#[test]
fn self_class_answering_own_class_or_a_declared_other_is_accepted() {
    let source = "Object subclass: Mine\n  \
                    species -> Self class => self class\n  \
                    other -> List class => List\n  \
                    mine -> Self class => Mine\n";
    assert!(
        errors_containing(source, "declares return type").is_empty(),
        "{:#?}",
        diags(source)
    );
}

// ---- Round trips ----

#[test]
fn self_applied_round_trips_through_parse_and_display() {
    for text in ["Self(R)", "Self(List(R), K)", "Self(Integer | String)"] {
        let parsed = DeclaredType::parse(text);
        assert!(
            matches!(parsed, DeclaredType::SelfApplied(_)),
            "{text} parsed as {parsed:?}"
        );
        assert_eq!(parsed.to_string(), text);
    }
}

#[test]
fn self_applied_parses_from_source() {
    let module =
        parse_ok("Object subclass: Base(E)\n  remap: b :: Block(E, R) -> Self(R) => self\n");
    let ret = module.classes[0].methods[0].return_type.as_ref().unwrap();
    assert!(
        matches!(ret, TypeAnnotation::SelfApplied { arguments, .. } if arguments.len() == 1),
        "{ret:?}"
    );
    assert_eq!(ret.type_name(), "Self(R)");
}

#[test]
fn stdlib_collection_methods_declare_self_applied() {
    let hierarchy = ClassHierarchy::with_builtins();
    for selector in [
        "collect:",
        "parallelCollect:",
        "parallelCollect:maxConcurrency:",
    ] {
        let method = hierarchy.find_method("Collection", selector).unwrap();
        assert_eq!(
            method.return_type,
            Some(DeclaredType::SelfApplied(vec![DeclaredType::simple("R")])),
            "Collection>>{selector}"
        );
    }
}

#[test]
fn every_stdlib_parallel_collect_is_marked_spawning() {
    let hierarchy = ClassHierarchy::with_builtins();
    let mut seen = 0;
    for (_, class) in hierarchy.iter_classes() {
        for method in &class.methods {
            if method.selector.starts_with("parallelCollect:") {
                seen += 1;
                assert!(
                    method.spawns_block,
                    "{}>>{} is not marked spawns_block",
                    class.name, method.selector
                );
            }
        }
    }
    assert!(seen >= 2, "found {seen} parallelCollect: definitions");
}

// ---- Precision: rigid type variables and `self delegate` ----

#[test]
fn self_applied_keeps_the_callers_type_variable() {
    // As an ordinary `-> Blk(R)` send does: `R` bound to the caller's own
    // `T` stays `T`, in a block that returns the send too.
    let source = "Object subclass: Blk(E)\n  \
                    remap: f :: Block(E, R) -> Self(R) => self\n  \
                    send: f :: Block(E, T) => self remap: f\n  \
                    inBlock: f :: Block(E, T) => [self remap: f]\n";
    assert_eq!(returns(source, "Blk", "send:").0, "Blk(T)");
    assert_eq!(returns(source, "Blk", "inBlock:").0, "Block(Blk(T))");
}

#[test]
fn self_delegate_trusts_a_self_applied_return_type() {
    let (module, hierarchy) = parse_and_build(
        "Actor subclass: Proxy(E) native: beamtalk_proxy\n  \
           remap: f :: Block(E, R) -> Self(R) => self delegate\n",
    );
    let checker = check(&module, &hierarchy);
    let body = &module.classes[0].methods[0].body[0].expression;
    let ty = checker.type_map().get(body.span()).expect("delegate type");
    assert_eq!(ty.display_name(), "Proxy(R)");
}
