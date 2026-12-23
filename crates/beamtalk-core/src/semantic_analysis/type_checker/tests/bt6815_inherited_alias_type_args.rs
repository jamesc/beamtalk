// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6815: a method inherited from `Base(Alias)` is typed with what the
//! alias stands for, whoever sends it: `self`, another object or `super`
//! (`bt6789_super_self_return`).

use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;

/// `type Num = String` and a class that fixes its superclass's parameter to it.
const SOURCE: &str = "\
type Num = String
type Nums = List(Num)

typed Value subclass: Base(E)
  first -> E => self subclassResponsibility
  take: x :: E -> Integer => 1
  each: b :: Block(E, Object) -> Integer => 1
  class make: x :: E -> Integer => 1

typed Base(Num) subclass: Sub

typed Base(Nums) subclass: SubOfList

typed Sub subclass: Leaf
";

/// The messages that `method`, the last one of `source`, raises.
fn messages_in(source: &str, method: &str) -> Vec<String> {
    let start = source.rfind(method).expect("the method is in the source");
    crate::semantic_analysis::analyse(&parse_ok(source))
        .diagnostics
        .iter()
        .filter(|d| d.span.start() as usize >= start)
        .map(|d| d.message.to_string())
        .collect()
}

fn messages(class: &str, method: &str) -> Vec<String> {
    let source = format!("{SOURCE}\ntyped {class} subclass: Probe\n  {method}\n");
    messages_in(&source, method)
}

#[track_caller]
fn assert_reports(class: &str, method: &str, text: &str) {
    let found = messages(class, method);
    assert!(
        found.len() == 1 && found[0].contains(text),
        "expected one diagnostic with {text:?}, got: {found:#?}"
    );
}

#[track_caller]
fn assert_silent(class: &str, method: &str) {
    let found = messages(class, method);
    assert!(found.is_empty(), "got: {found:#?}");
}

#[test]
fn return_type_of_an_inherited_send() {
    for class in ["Sub", "Leaf"] {
        assert_reports(class, "total -> Object => self first abs", "abs");
        assert_silent(class, "total -> Integer => self first size");
    }
    assert_reports("Object", "total: s :: Sub -> Object => s first abs", "abs");
    assert_silent("Object", "total: s :: Leaf -> Integer => s first size");
}

#[test]
fn argument_of_an_inherited_send() {
    assert_reports("Sub", "run -> Integer => self take: 1", "expects String");
    assert_silent("Sub", "run -> Integer => self take: \"a\"");
    assert_reports(
        "Object",
        "run: s :: Leaf -> Integer => s take: 1",
        "expects String",
    );
    assert_silent("Object", "run: s :: Leaf -> Integer => s take: \"a\"");
    // The class side.
    assert_reports("Object", "run -> Integer => Leaf make: 1", "expects String");
    assert_silent("Object", "run -> Integer => Leaf make: \"a\"");
}

#[test]
fn alias_nested_in_an_alias() {
    assert_reports(
        "SubOfList",
        "total -> Object => self first first abs",
        "abs",
    );
    assert_silent("SubOfList", "total -> Object => self first size abs");
}

#[test]
fn block_parameter_of_an_inherited_send() {
    assert_reports("Sub", "run -> Integer => self each: [:x | x abs]", "abs");
    assert_silent("Sub", "run -> Integer => self each: [:x | x size abs]");
}

/// An alias that only the receiver's superclass names, in another file, is
/// recorded, so a change of the alias checks this file again.
#[test]
fn alias_of_another_classes_superclass_is_recorded() {
    let probe = "typed Object subclass: Probe\n  total: s :: Sub -> Integer => s first size\n";
    let (all, hierarchy) = parse_and_build(&format!("{SOURCE}\n{probe}"));
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(AliasRegistry::from_module_declarations(&all));
    checker.check_module(&parse_ok(probe), &hierarchy);
    let referenced = checker.take_referenced_aliases();
    assert!(referenced.iter().any(|n| n == "Num"), "got: {referenced:?}");
}

/// The type arguments of a keyword constructor that a class inherits come from
/// the arguments, through the superclass's parameter mapping.
#[test]
fn inherited_keyword_constructor_type_arguments() {
    let probe = |body: &str| {
        let source = format!(
            "typed Value subclass: PairOf(A, B)\n  field: a :: A\n  field: b :: B\n\n\
             typed PairOf(R, Integer) subclass: Counted(R)\n\n\
             typed Object subclass: Probe\n  {body}\n"
        );
        messages_in(&source, body)
    };
    let found = probe("run -> Counted(String) => Counted a: \"x\" b: 1");
    assert!(found.is_empty(), "got: {found:#?}");
    let found = probe("run -> Counted(String) => Counted a: 1 b: 1");
    assert!(
        found.len() == 1 && found[0].ends_with("but body returns Counted(Integer)"),
        "got: {found:#?}"
    );
}
