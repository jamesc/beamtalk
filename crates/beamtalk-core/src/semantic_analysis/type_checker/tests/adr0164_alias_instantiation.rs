// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 phase 2: instantiating non-recursive parametric aliases (§5).
//! `Option(Integer)` substitutes its argument into the declared body and
//! resolves the result, tagged `Aliased` with the display name
//! `Option(Integer)`; a bare `Option` has `Dynamic` arguments; a wrong
//! argument count warns; method-local type parameters are inferred through
//! an alias.

use super::super::*;
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;

fn alias_table(decls: &[&str]) -> AliasRegistry {
    let mut registry = AliasRegistry::new();
    for decl in decls {
        registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
    }
    registry
}

/// `text` resolved as a declared annotation against `registry`, with the
/// aliases its resolution recorded.
fn resolve_with_deps(
    text: &str,
    subst: &HashMap<EcoString, InferredType>,
    registry: &AliasRegistry,
) -> (InferredType, Vec<EcoString>) {
    let ann = AliasRegistry::from_source_text(&format!("type Probe = {text}"))
        .expect("an annotation")
        .annotation;
    super::super::type_resolver::resolve_type_annotation_with_alias_deps_in(
        &ann,
        subst,
        None,
        Some(registry),
        None,
    )
}

fn resolve(text: &str, registry: &AliasRegistry) -> InferredType {
    resolve_with_deps(text, &HashMap::new(), registry).0
}

fn display(ty: &InferredType) -> String {
    ty.display_for_diagnostic().expect("a display").to_string()
}

fn warnings_containing(source: &str, needle: &str) -> Vec<String> {
    analyse_diags(source)
        .into_iter()
        .filter(|d| d.message.contains(needle))
        .map(|d| d.message.to_string())
        .collect()
}

// ---- Instantiation ----

#[test]
fn instantiation_substitutes_and_displays_the_alias_with_its_arguments() {
    let registry = alias_table(&["type Option(T) = T | Nil"]);
    let ty = resolve("Option(Integer)", &registry);
    assert_eq!(display(&ty), "Option(Integer) (Integer | Nil)");
}

#[test]
fn bare_parametric_alias_has_dynamic_arguments() {
    // `Dynamic | Nil` is `Dynamic` (a union absorbs into `Dynamic`).
    let registry = alias_table(&[
        "type Option(T) = T | Nil",
        "type Table(V) = Dictionary(String, V)",
    ]);
    assert!(
        matches!(resolve("Option", &registry), InferredType::Dynamic(_)),
        "{:?}",
        resolve("Option", &registry)
    );
    assert_eq!(
        resolve("Table", &registry).display_annotation(),
        "Dictionary(String, Dynamic)"
    );
}

#[test]
fn an_alias_argument_displays_by_its_name() {
    let registry = alias_table(&["type Option(T) = T | Nil", "type Port = Integer"]);
    let ty = resolve("Option(Port)", &registry);
    assert_eq!(display(&ty), "Option(Port) (Integer | Nil)");
}

#[test]
fn substitution_is_simultaneous_so_an_argument_is_not_captured() {
    // `Pair(B, Integer)` binds `A := B` and `B := Integer` at once: the
    // argument `B` (the caller's type variable, bound to `String` here) is
    // never rewritten to `Integer`.
    let registry = alias_table(&["type Pair(A, B) = Dictionary(A, B)"]);
    let mut subst = HashMap::new();
    subst.insert(EcoString::from("B"), InferredType::known("String"));
    let (ty, _) = resolve_with_deps("Pair(B, Integer)", &subst, &registry);
    assert_eq!(
        ty.display_annotation(),
        "Dictionary(String, Integer)",
        "{ty:?}"
    );
}

#[test]
fn the_body_is_resolved_after_substituting() {
    // The substituted body names another alias, which resolves in turn.
    let registry = alias_table(&[
        "type Option(T) = T | Nil",
        "type Table(V) = Dictionary(String, Option(V))",
    ]);
    let ty = resolve("Table(Integer)", &registry);
    assert_eq!(
        ty.display_annotation(),
        "Dictionary(String, Integer | UndefinedObject)"
    );
    assert_eq!(
        display(&ty),
        "Table(Integer) (Dictionary(String, Integer | Nil))"
    );
}

#[test]
fn nested_instantiations_resolve() {
    let registry = alias_table(&["type Option(T) = T | Nil"]);
    let ty = resolve("List(Option(Symbol))", &registry);
    assert_eq!(ty.display_annotation(), "List(Symbol | UndefinedObject)");
}

#[test]
fn a_missing_argument_is_dynamic_and_an_extra_one_is_ignored() {
    let registry = alias_table(&["type Pair(A, B) = Dictionary(A, B)"]);
    assert_eq!(
        resolve("Pair(String)", &registry).display_annotation(),
        "Dictionary(String, Dynamic)"
    );
    assert_eq!(
        resolve("Pair(String, Integer, Symbol)", &registry).display_annotation(),
        "Dictionary(String, Integer)"
    );
}

#[test]
fn an_argument_alias_is_a_dependency_even_when_its_parameter_is_unused() {
    // Hot reload (ADR 0108): redefining `Port` must re-check the annotation,
    // so the argument is resolved through the recording path.
    let registry = alias_table(&["type Tagged(T) = Integer", "type Port = Integer"]);
    let (_, deps) = resolve_with_deps("Tagged(Port)", &HashMap::new(), &registry);
    assert!(deps.contains(&EcoString::from("Tagged")), "{deps:?}");
    assert!(deps.contains(&EcoString::from("Port")), "{deps:?}");
}

#[test]
fn a_diagnostic_names_the_instantiation() {
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  run =>
    x :: Option(Integer) := #sym.
    x
";
    let hits = warnings_containing(source, "Option(Integer)");
    assert_eq!(hits.len(), 1, "{:?}", analyse_diags(source));
    assert!(
        hits[0].contains("Option(Integer) (Integer | Nil)"),
        "{}",
        hits[0]
    );
}

#[test]
fn a_valid_value_for_an_instantiation_is_clean() {
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  run =>
    x :: Option(Integer) := 3.
    y :: Option(Integer) := nil.
    x
";
    assert_eq!(messages(source), Vec::<String>::new());
}

// ---- Argument count ----

#[test]
fn too_many_arguments_warn_with_the_alias_wording() {
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  run =>
    x :: Option(Integer, String) := nil.
    x
";
    let hits = warnings_containing(source, "type alias `Option`");
    assert_eq!(
        hits,
        vec!["type alias `Option` takes 1 type argument but was given 2".to_string()]
    );
}

#[test]
fn too_few_arguments_warn_with_the_alias_wording() {
    let source = r"
type Pair(A, B) = Dictionary(A, B)

Object subclass: Probe
  run: p :: Pair(String) => p
";
    let hits = warnings_containing(source, "type alias `Pair`");
    assert_eq!(
        hits,
        vec!["type alias `Pair` takes 2 type arguments but was given 1".to_string()]
    );
}

#[test]
fn a_bare_parametric_alias_and_the_right_count_are_silent() {
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  run: a :: Option with: b :: Option(Integer) => a
";
    assert_eq!(
        warnings_containing(source, "type argument"),
        Vec::<String>::new()
    );
}

#[test]
fn arguments_to_an_alias_without_parameters_take_the_class_wording() {
    let source = r"
type Port = Integer

Object subclass: Probe
  run: p :: Port(String) => p
";
    let hits = warnings_containing(source, "type arguments");
    assert_eq!(
        hits,
        vec!["Port has no type parameters but was given type arguments".to_string()]
    );
}

// ---- Method-local type parameters through an alias ----

#[test]
fn method_local_param_is_inferred_through_an_alias() {
    let registry = alias_table(&["type Option(T) = T | Nil"]);
    let method = method_info("foo:", vec![Some("Option(T)")], Some("T"));
    let hierarchy = ClassHierarchy::with_builtins();
    for arg in [
        InferredType::known("Integer"),
        InferredType::union_of(&[
            InferredType::known("Integer"),
            InferredType::known("UndefinedObject"),
        ]),
    ] {
        let subst = TypeChecker::infer_method_local_params(
            &method,
            std::slice::from_ref(&arg),
            &HashMap::new(),
            &hierarchy,
            "TestCase",
            Some(&registry),
        );
        assert_eq!(
            subst.get("T").map(InferredType::display_annotation),
            Some("Integer".into()),
            "{arg:?}"
        );
    }
}

#[test]
fn method_local_param_is_inferred_through_a_hand_written_nullable_union() {
    // The same binding as through `Option(T)`, written out as `T | Nil`
    // with no alias: the `Nil` member of the argument is stripped first.
    let method = method_info("foo:", vec![Some("T | Nil")], Some("T"));
    let hierarchy = ClassHierarchy::with_builtins();
    for arg in [
        InferredType::known("Integer"),
        InferredType::union_of(&[
            InferredType::known("Integer"),
            InferredType::known("UndefinedObject"),
        ]),
    ] {
        let subst = TypeChecker::infer_method_local_params(
            &method,
            std::slice::from_ref(&arg),
            &HashMap::new(),
            &hierarchy,
            "TestCase",
            None,
        );
        assert_eq!(
            subst.get("T").map(InferredType::display_annotation),
            Some("Integer".into()),
            "{arg:?}"
        );
    }
}

#[test]
fn a_union_with_two_type_variables_binds_neither() {
    let method = method_info("foo:", vec![Some("A | B")], Some("A"));
    let hierarchy = ClassHierarchy::with_builtins();
    let subst = TypeChecker::infer_method_local_params(
        &method,
        &[InferredType::known("Integer")],
        &HashMap::new(),
        &hierarchy,
        "TestCase",
        None,
    );
    assert!(subst.is_empty(), "{subst:?}");
}

#[test]
fn a_send_answers_the_type_bound_through_an_alias() {
    // `foo: 3` binds `T := Integer`, so the result is an `Integer` and
    // `size` is not one of its methods.
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  foo: x :: Option(T) -> T => x
  run => (self foo: 3) frobnicate
";
    let hits = warnings_containing(source, "frobnicate");
    assert_eq!(hits.len(), 1, "{:?}", analyse_diags(source));
    assert!(hits[0].contains("Integer"), "{}", hits[0]);
}

#[test]
fn an_argument_mismatch_names_the_instantiation() {
    let source = r"
type Option(T) = T | Nil

Object subclass: Probe
  take: x :: Option(Integer) => x
  run => self take: #sym
";
    let hits = warnings_containing(source, "#sym");
    assert_eq!(hits.len(), 1, "{:?}", analyse_diags(source));
    assert!(
        hits[0].contains("Option(Integer) (Integer | Nil)"),
        "{}",
        hits[0]
    );
}

#[test]
fn a_state_field_mismatch_names_the_instantiation() {
    let source = r"
type Option(T) = T | Nil

Actor subclass: Probe
  state: x :: Option(Integer) = nil
  run => self.x := #sym
";
    let hits = warnings_containing(source, "Type mismatch");
    assert_eq!(hits.len(), 1, "{:?}", analyse_diags(source));
    assert!(
        hits[0].contains("Option(Integer) (Integer | Nil)"),
        "{}",
        hits[0]
    );
}

// ---- Hot-reload dependencies (ADR 0164 §7) ----

/// The aliases checking `source` against `registry` recorded as referenced
/// (`beamtalk_alias_xref` is fed from them, and a live redefinition of any of
/// them re-checks the class).
fn referenced_by_checking(source: &str, registry: &AliasRegistry) -> Vec<String> {
    let module = parse_ok(source);
    let hierarchy = ClassHierarchy::build(&module).0;
    let protocols = ProtocolRegistry::new();
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(registry.clone());
    checker.check_type_arguments_in_module(&module, &hierarchy, &protocols);
    checker.check_module_with_protocols_and_aliases(&module, &hierarchy, &protocols, registry);
    let mut referenced: Vec<String> = checker
        .take_referenced_aliases()
        .into_iter()
        .map(|n| n.to_string())
        .collect();
    referenced.sort();
    referenced
}

#[test]
fn a_parameter_typed_by_an_instantiation_records_the_alias() {
    // An arity change (`Opt(T)` -> `Opt(T, E)`) reaches this method only if
    // its annotation recorded `Opt`.
    let registry = alias_table(&["type Opt(T) = T | Nil"]);
    let got = referenced_by_checking(
        "Object subclass: B\n  orZero: x :: Opt(Integer) -> Integer =>\n    x isNil ifTrue: [0] ifFalse: [x]\n",
        &registry,
    );
    assert_eq!(got, vec!["Opt".to_string()]);
}
