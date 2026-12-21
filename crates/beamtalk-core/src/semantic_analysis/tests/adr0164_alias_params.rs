// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 phase 1: the declaration checks on a type alias's parameters
//! (§5 and § Error examples), the unbound-parameter message pointing at the
//! new syntax, `AliasInfo.params`, and recursive aliases staying rejected.

use super::*;
use crate::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::Severity;

fn parse_module(src: &str) -> crate::ast::Module {
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, diagnostics) = crate::source_analysis::parse(tokens);
    assert!(diagnostics.is_empty(), "parse diagnostics: {diagnostics:?}");
    module
}

/// The diagnostics analysis reports for `src`, as `(severity, message)`.
fn diagnostics(src: &str) -> Vec<(Severity, String)> {
    analyse(&parse_module(src))
        .diagnostics
        .iter()
        .map(|d| (d.severity, d.message.to_string()))
        .collect()
}

fn errors(src: &str) -> Vec<String> {
    diagnostics(src)
        .into_iter()
        .filter(|(s, _)| *s == Severity::Error)
        .map(|(_, m)| m)
        .collect()
}

fn warnings(src: &str) -> Vec<String> {
    diagnostics(src)
        .into_iter()
        .filter(|(s, _)| *s == Severity::Warning)
        .map(|(_, m)| m)
        .collect()
}

#[test]
fn used_parameters_are_clean() {
    let src = "type Option(T) = T | Nil\n\
               type Table(V) = Dictionary(String, V)\n\
               type Reducer(A, X) = Block(A, X, A)\n\
               type Keyed(Key) = Dictionary(Key, Integer)\n";
    assert_eq!(diagnostics(src), vec![]);
}

#[test]
fn duplicate_parameter_is_an_error() {
    assert_eq!(
        errors("type Pair(T, T) = Tuple(T, T)\n"),
        vec!["duplicate type parameter `T` in type alias `Pair`"]
    );
}

#[test]
fn parameter_with_the_name_of_a_class_is_an_error() {
    assert_eq!(
        errors("type Box(String) = List(String)\n"),
        vec![
            "type parameter `String` of `Box` has the name of a class; \
             use a type parameter name such as `T`"
        ]
    );
}

#[test]
fn parameter_with_the_name_of_a_protocol_is_an_error() {
    let errs = errors(
        "Protocol define: Greeter\n  greet -> String\n\n\
         type Box(Greeter) = List(Greeter)\n",
    );
    assert_eq!(
        errs,
        vec![
            "type parameter `Greeter` of `Box` has the name of a protocol; \
             use a type parameter name such as `T`"
        ]
    );
}

#[test]
fn parameter_with_the_name_of_an_alias_is_an_error() {
    // The alias is declared after the one whose parameter shadows it.
    let errs = errors("type Box(Millis) = List(Millis)\ntype Millis = Integer\n");
    assert_eq!(
        errs,
        vec![
            "type parameter `Millis` of `Box` has the name of a type alias; \
             use a type parameter name such as `T`"
        ]
    );
}

#[test]
fn parameter_given_type_arguments_is_an_error() {
    assert_eq!(
        errors("type Apply(F, T) = F(T)\n"),
        vec!["type parameter `F` cannot take type arguments"]
    );
}

#[test]
fn rejected_duplicate_declaration_gets_no_parameter_diagnostics() {
    // The second `Pair` is rejected as a duplicate; its unused parameter is
    // not reported on top of that.
    let src = "type Pair(T) = Tuple(T, T)\ntype Pair(U) = Integer\n";
    let all = diagnostics(src);
    assert_eq!(all.len(), 1, "{all:?}");
    assert!(
        all[0].1.starts_with("Duplicate type alias definition"),
        "{all:?}"
    );
}

#[test]
fn unused_parameter_is_a_warning() {
    let src = "type Tagged(T) = Integer\n";
    assert_eq!(errors(src), Vec::<String>::new());
    assert_eq!(
        warnings(src),
        vec![
            "type parameter `T` is not used in `Tagged`; aliases are transparent, \
             so it has no effect"
        ]
    );
}

#[test]
fn parameter_used_only_in_a_nested_position_counts_as_used() {
    let src = "type Nested(T) = List(Dictionary(String, T | Nil)) | #{#x => T}\n";
    assert_eq!(diagnostics(src), vec![]);
}

#[test]
fn unbound_parameter_message_points_at_the_declaration_syntax() {
    assert_eq!(
        errors("type Timeout = Integer | T\n"),
        vec![
            "unbound type parameter `T` in type alias `Timeout`; \
             declare it: `type Timeout(T) = ...`"
        ]
    );
}

#[test]
fn unbound_parameter_message_keeps_the_declared_parameters() {
    assert_eq!(
        errors("type Pick(A) = A | B\n"),
        vec![
            "unbound type parameter `B` in type alias `Pick`; \
             declare it: `type Pick(A, B) = ...`"
        ]
    );
}

#[test]
fn recursive_aliases_with_parameters_stay_rejected() {
    // ADR 0164 phase 4b accepts a recursive alias without parameters; one
    // with parameters waits for phase 7.
    let errs = errors("type Tree(T) = T | List(Tree(T))\n");
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(errs[0].starts_with("type alias cycle"), "{errs:?}");
    assert!(
        errs[0].ends_with("with parameters are not supported yet"),
        "{errs:?}"
    );

    let errs = errors("type JsonTree = Nil | Integer | List(JsonTree)\n");
    assert!(errs.is_empty(), "{errs:?}");
}

#[test]
fn alias_info_carries_the_declared_parameters() {
    let module = parse_module("type Table(K, V) = Dictionary(K, V)\ntype Port = Integer\n");
    let infos = AliasRegistry::extract_alias_infos(&module);
    let params: Vec<(String, Vec<String>)> = infos
        .iter()
        .map(|i| {
            (
                i.name.to_string(),
                i.params.iter().map(ToString::to_string).collect(),
            )
        })
        .collect();
    assert_eq!(
        params,
        vec![
            ("Table".to_string(), vec!["K".to_string(), "V".to_string()]),
            ("Port".to_string(), vec![]),
        ]
    );
}

#[test]
fn compiled_alias_metadata_round_trips_parameters() {
    // Compiled alias metadata (the stdlib's generated alias sources, a
    // dependency's or an earlier REPL turn's declaration) is the declaration
    // text, re-parsed with `from_source_text`.
    let info = AliasRegistry::from_source_text("type Option(T) = T | Nil").expect("an alias");
    assert_eq!(info.params, vec![EcoString::from("T")]);
}

#[test]
fn compiled_alias_metadata_without_parameters_reads_as_none() {
    // Metadata written before parameters existed has no parameter list.
    let info: AliasInfo =
        AliasRegistry::from_source_text("type RestartStrategy = #permanent | #transient")
            .expect("an alias");
    assert!(info.params.is_empty());
}

fn redefine(registry: &mut AliasRegistry, src: &str) -> Vec<crate::source_analysis::Diagnostic> {
    let module = parse_module(src);
    let hierarchy = ClassHierarchy::with_builtins();
    registry.redefine_alias(
        &module.type_aliases[0],
        &hierarchy,
        &ProtocolRegistry::new(),
    )
}

#[test]
fn live_redefinition_with_an_unused_parameter_commits_with_the_warning() {
    let mut registry = AliasRegistry::new();
    let diags = redefine(&mut registry, "type Tagged(T) = Integer");
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, Severity::Warning);
    let info = registry.get("Tagged").expect("committed");
    assert_eq!(info.params, vec![EcoString::from("T")]);
}

#[test]
fn live_redefinition_with_a_bad_parameter_is_rejected() {
    let mut registry = AliasRegistry::new();
    assert!(redefine(&mut registry, "type Pair(T) = Tuple(T, T)").is_empty());
    let diags = redefine(&mut registry, "type Pair(T, T) = Tuple(T, T)");
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].severity, Severity::Error);
    // The table keeps the earlier declaration.
    let info = registry.get("Pair").expect("still registered");
    assert_eq!(info.params, vec![EcoString::from("T")]);
}

// ---- Resolution until phase 2: every parameter is `Dynamic` ----

use crate::semantic_analysis::type_checker::{InferredType, resolve_type_annotation};
use std::collections::HashMap;

/// An alias table holding `decls`, one declaration per line.
fn alias_table(decls: &[&str]) -> AliasRegistry {
    let mut registry = AliasRegistry::new();
    for decl in decls {
        registry.register_test_alias(AliasRegistry::from_source_text(decl).expect("an alias"));
    }
    registry
}

/// The annotation `text` as written in a type position.
fn annotation(text: &str) -> crate::ast::TypeAnnotation {
    AliasRegistry::from_source_text(&format!("type Probe = {text}"))
        .expect("an annotation")
        .annotation
}

fn resolve(
    text: &str,
    subst: &HashMap<EcoString, InferredType>,
    registry: &AliasRegistry,
) -> InferredType {
    resolve_type_annotation(&annotation(text), subst, None, Some(registry))
}

/// Whether `ty` contains a type variable or a nominal class named `name`
/// anywhere: an alias parameter that leaked out unbound.
fn leaks(ty: &InferredType, name: &str) -> bool {
    let any = |tys: &[InferredType]| tys.iter().any(|t| leaks(t, name));
    match ty {
        InferredType::TypeVar { .. } => true,
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => class_name == name || any(type_args),
        InferredType::Meta { class_name, .. } => class_name == name,
        InferredType::Union { members, .. } | InferredType::Intersection { members, .. } => {
            any(members)
        }
        InferredType::Negation { base, excluded, .. } => leaks(base, name) || leaks(excluded, name),
        InferredType::Shape { fields, .. } => fields.iter().any(|f| leaks(&f.value, name)),
        InferredType::AliasRef { args, .. } => any(args),
        InferredType::Singleton { .. }
        | InferredType::ProtocolMeta { .. }
        | InferredType::Dynamic(_)
        | InferredType::Never => false,
    }
}

#[test]
fn leaks_sees_a_nested_type_variable_and_nominal_class() {
    // The helper the resolution tests rely on matches the type's variants,
    // so it cannot quietly pass if the types' `Debug` form changes.
    let registry = alias_table(&["type Box = Integer"]);
    let none = HashMap::new();
    assert!(leaks(&resolve("Array(Key)", &none, &registry), "Key"));
    assert!(leaks(&resolve("Integer | T", &none, &registry), "Z"));
    assert!(!leaks(&resolve("Integer | Nil", &none, &registry), "Key"));
}

#[test]
fn parametric_alias_with_arguments_is_instantiated() {
    // Not a nominal class named `Option` (ADR 0164 §5): the argument is
    // substituted into the body.
    let registry = alias_table(&["type Option(T) = T | Nil"]);
    let none = HashMap::new();
    let applied = resolve("Option(Integer)", &none, &registry);
    assert!(!leaks(&applied, "Option"), "{applied:?}");
    assert!(!leaks(&applied, "T"), "{applied:?}");
    assert_eq!(
        applied,
        InferredType::union_of(&[
            InferredType::known("Integer"),
            InferredType::known("UndefinedObject")
        ])
    );
}

#[test]
fn alias_parameter_is_not_read_through_the_callers_substitution() {
    // Inside a generic class `Box(T)`, the caller's map binds `T`; the
    // alias's own `T` is a different variable.
    let registry = alias_table(&["type Option(T) = T | Nil"]);
    let mut subst = HashMap::new();
    subst.insert(EcoString::from("T"), InferredType::known("Integer"));
    assert_eq!(
        resolve("Option", &subst, &registry),
        resolve("Option", &HashMap::new(), &registry)
    );
}

#[test]
fn multi_letter_alias_parameter_is_not_a_nominal_class() {
    let registry = alias_table(&["type Keyed(Key) = Dictionary(Key, Integer)"]);
    let resolved = resolve("Keyed", &HashMap::new(), &registry);
    assert!(!leaks(&resolved, "Key"), "{resolved:?}");
    assert_eq!(
        resolved.as_known().map(EcoString::as_str),
        Some("Dictionary")
    );
}

#[test]
fn non_parametric_alias_applied_to_arguments_is_unchanged() {
    // Only parametric aliases are instantiated; `MyList(Integer)` on a
    // non-parametric alias keeps today's behaviour, with the class-wording
    // warning (`adr0164_alias_instantiation`).
    let registry = alias_table(&["type MyList = List"]);
    let resolved = resolve("MyList(Integer)", &HashMap::new(), &registry);
    assert_eq!(resolved.as_known().map(EcoString::as_str), Some("MyList"));
}

#[test]
fn internal_parametric_alias_with_arguments_is_expanded_for_export() {
    // An exported signature must not carry an internal alias: a consumer
    // package has no `Opt` and would read `Opt(Integer)` as a nominal class.
    // Inside the package it is the instantiation; the bare `Opt` has every
    // parameter `Dynamic` (ADR 0164 §5).
    use crate::semantic_analysis::alias_expansion::InternalAliasExpander;
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    let module = parse_module("internal type Opt(T) = T | Nil\ninternal type Plain = Integer\n");
    let expander =
        InternalAliasExpander::from_alias_infos(&AliasRegistry::extract_alias_infos(&module));
    let bare = expander.expand(&DeclaredType::simple("Opt"));
    assert_eq!(bare.to_string(), "Dynamic | Nil");
    assert_eq!(
        expander
            .expand(&DeclaredType::parse("Opt(Integer)"))
            .to_string(),
        "Integer | Nil"
    );
    // A non-parametric alias given arguments keeps today's behaviour.
    assert_eq!(
        expander
            .expand(&DeclaredType::parse("Plain(Integer)"))
            .to_string(),
        "Plain(Integer)"
    );
}

#[test]
fn an_argument_repeating_a_union_member_is_not_exported_twice() {
    // `Opt(Nil)` of `Opt(T) = T | Nil` is `Nil`, not `Nil | Nil`; a union
    // argument is flattened into the body's union.
    use crate::semantic_analysis::alias_expansion::InternalAliasExpander;
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    let module = parse_module("internal type Opt(T) = T | Nil\n");
    let expander =
        InternalAliasExpander::from_alias_infos(&AliasRegistry::extract_alias_infos(&module));
    let expand = |text: &str| expander.expand(&DeclaredType::parse(text)).to_string();
    assert_eq!(expand("Opt(Nil)"), "Nil");
    assert_eq!(expand("Opt(Integer | Nil)"), "Integer | Nil");
    assert_eq!(expand("List(Opt(Nil))"), "List(Nil)");
    // Under a difference or an intersection too.
    let module = parse_module("internal type Bare(T) = (T | Nil) \\ #x\n");
    let expander =
        InternalAliasExpander::from_alias_infos(&AliasRegistry::extract_alias_infos(&module));
    let bare_nil = expander
        .expand(&DeclaredType::parse("Bare(Nil)"))
        .to_string();
    assert!(!bare_nil.contains("Nil | Nil"), "{bare_nil}");
    // The instantiation the resolver reads is flattened the same way.
    let registry = alias_table(&["type Opt(T) = T | Nil"]);
    let (_, body) = registry
        .instantiation(&DeclaredType::parse("Opt(String | Nil)"))
        .expect("an instantiation");
    assert_eq!(body.to_string(), "String | Nil");
}

#[test]
fn parameter_metaclass_is_dynamic_until_phase_two() {
    // `T class` on a parameter must not name the metaclass of a class `T`:
    // like the parameter itself, it is `Dynamic` until phase 2 substitutes it.
    let registry = alias_table(&["type Meta(T) = T class"]);
    let resolved = resolve("Meta", &HashMap::new(), &registry);
    assert!(!leaks(&resolved, "T"), "{resolved:?}");
    assert!(matches!(resolved, InferredType::Dynamic(_)), "{resolved:?}");
    assert_eq!(diagnostics("type Meta(T) = T class\n"), vec![]);
}

#[test]
fn substitute_maps_a_bound_metaclass_to_the_bound_class() {
    use crate::semantic_analysis::class_hierarchy::DeclaredType;
    let bound = |ty: DeclaredType| vec![(EcoString::from("T"), ty)];
    let meta = DeclaredType::ClassOf("T".into());
    assert_eq!(
        meta.substitute(&bound(DeclaredType::simple("Integer"))),
        DeclaredType::ClassOf("Integer".into())
    );
    assert_eq!(
        meta.substitute(&bound(DeclaredType::parse("Integer | Nil"))),
        DeclaredType::simple("Dynamic")
    );
    assert_eq!(
        DeclaredType::ClassOf("U".into()).substitute(&bound(DeclaredType::simple("Integer"))),
        DeclaredType::ClassOf("U".into())
    );
}
