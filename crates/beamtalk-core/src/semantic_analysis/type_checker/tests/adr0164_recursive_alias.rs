// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 phase 4b (§3, §4, §7): a recursive alias without parameters is
//! accepted, resolves to a lazy `AliasRef`, and is judged by unfolding it.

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

fn resolve_with_deps(text: &str, registry: &AliasRegistry) -> (InferredType, Vec<EcoString>) {
    let ann = AliasRegistry::from_source_text(&format!("type Probe = {text}"))
        .expect("an annotation")
        .annotation;
    super::super::type_resolver::resolve_type_annotation_with_alias_deps_in(
        &ann,
        &HashMap::new(),
        None,
        Some(registry),
        None,
    )
}

const JSON: &str = "type Json = Nil | Integer | String | List(Json)";

// ---- Resolution ----

#[test]
fn a_recursive_alias_resolves_to_a_lazy_reference() {
    let registry = alias_table(&[JSON]);
    let (ty, deps) = resolve_with_deps("Json", &registry);
    assert!(
        matches!(&ty, InferredType::AliasRef { name, args, .. } if name == "Json" && args.is_empty()),
        "{ty:?}"
    );
    assert_eq!(ty.display_for_diagnostic().as_deref(), Some("Json"));
    assert!(deps.iter().any(|d| d == "Json"), "{deps:?}");
}

#[test]
fn a_reference_depends_on_every_alias_of_its_component() {
    // Editing `Item` changes what `Doc` means, so a use of `Doc` is rechecked
    // when `Item` changes (ADR 0164 §7, ADR 0108).
    let registry = alias_table(&["type Doc = Nil | List(Item)", "type Item = Integer | Doc"]);
    let (_, mut deps) = resolve_with_deps("Doc", &registry);
    deps.sort();
    deps.dedup();
    assert_eq!(deps, ["Doc", "Item"]);
}

#[test]
fn a_non_recursive_alias_over_a_recursive_one_expands_around_the_reference() {
    let registry = alias_table(&[JSON, "type Doc = Json | Symbol"]);
    let (ty, _) = resolve_with_deps("Doc", &registry);
    assert_eq!(ty.display_annotation(), "Json | Symbol");
}

// ---- Programs ----

#[test]
fn a_value_of_the_alias_structure_is_accepted() {
    let source = r#"
type Tree = Nil | Integer | String | List(Tree)

Object subclass: Probe
  run =>
    a :: Tree := 3.
    b :: Tree := "s".
    c :: Tree := nil.
    d :: Tree := #(1, "two", nil).
    e :: Tree := #(#(1), #(#("deep"))).
    a
"#;
    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn a_value_outside_the_alias_structure_warns_naming_the_alias() {
    let source = r"
type Tree = Nil | Integer | String | List(Tree)

Object subclass: Probe
  run =>
    a :: Tree := #sym.
    a
";
    let msgs = messages(source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn independently_declared_aliases_of_the_same_structure_are_interchangeable() {
    let source = r"
type JsonA = Nil | Integer | String | List(JsonA)
type JsonB = Nil | Integer | String | List(JsonB)

Object subclass: Probe
  take: b :: JsonB => b
  run: a :: JsonA =>
    b :: JsonB := a.
    self take: a.
    b
";
    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn mutually_recursive_aliases_are_accepted_and_judged() {
    let source = r"
type Doc = Nil | List(Item)
type Item = Integer | Doc

Object subclass: Probe
  run =>
    d :: Doc := #(1, nil, #(2)).
    bad :: Doc := 3.
    d
";
    let msgs = messages(source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
}

#[test]
fn narrowing_a_reference_unfolds_it() {
    let source = r"
type Tree = Nil | Integer | String | List(Tree)

Object subclass: Probe
  run: j :: Tree =>
    j isNil ifTrue: [^0].
    n :: Integer | String | List(Tree) := j.
    n
";
    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn an_unguarded_or_parametric_cycle_is_still_rejected() {
    for src in [
        "type Loop = Loop | Integer\n",
        "type Tree(T) = T | List(Tree(T))\n",
    ] {
        let errs: Vec<_> = analyse_diags(src)
            .into_iter()
            .filter(|d| d.severity == crate::source_analysis::Severity::Error)
            .collect();
        assert_eq!(errs.len(), 1, "{src}: {errs:?}");
    }
}

#[test]
fn a_return_type_naming_a_recursive_alias_is_judged_by_its_unfolding() {
    let source = r#"
type Tree = Nil | Integer | String | List(Tree)

Object subclass: Probe
  good -> Tree => #(1, #("two"))
  bad -> Tree => #sym
"#;
    let msgs = messages(source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("bad"), "{msgs:?}");
}

#[test]
fn a_recursive_shape_alias_is_judged_field_by_field() {
    let source = r#"
type Chain = #{#value => Integer, #next => Chain | Nil}

Object subclass: Probe
  run =>
    good :: Chain := #{#value => 1, #next => #{#value => 2, #next => nil}}.
    bad :: Chain := #{#value => 1, #next => #{#value => "x", #next => nil}}.
    good
"#;
    let msgs = messages(source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
}

#[test]
fn independently_declared_recursive_shapes_are_interchangeable() {
    let source = r"
type ChainA = #{#value => Integer, #next => ChainA | Nil}
type ChainB = #{#value => Integer, #next => ChainB | Nil}

Object subclass: Probe
  run: a :: ChainA =>
    b :: ChainB := a.
    b
";
    assert_eq!(messages(source), Vec::<String>::new());
}

#[test]
fn a_slot_typed_with_a_nilable_recursive_alias_needs_no_value() {
    let source = r"
type Tree = Nil | Integer | List(Tree)
type Rows = Integer | List(Rows)

Value subclass: Holder
  field: doc :: Tree
  field: rows :: Rows

Object subclass: Probe
  run => Holder new
";
    let msgs: Vec<String> = analyse_diags(source)
        .into_iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("`doc`") || m.contains("`rows`"))
        .collect();
    // Only the slot whose alias has no `Nil` must be supplied.
    assert!(msgs.iter().all(|m| !m.contains("`doc`")), "{msgs:?}");
    assert!(msgs.iter().any(|m| m.contains("`rows`")), "{msgs:?}");
}
