// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A generic class or protocol given the wrong number of type arguments warns
//! with the same wording as the parametric-alias warning (ADR 0164 decided
//! question 10): "`Pair` takes 2 type arguments but was given 1".

use super::common::*;

fn arity_warnings(source: &str) -> Vec<String> {
    analyse_diags(source)
        .into_iter()
        .filter(|d| d.message.contains("takes ") && d.message.contains("type argument"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn too_few_arguments_to_a_generic_class_warn() {
    let source = r"
Object subclass: Pair(A, B)
  first => nil

Object subclass: Probe
  run: p :: Pair(Integer) => p
";
    assert_eq!(
        arity_warnings(source),
        vec!["`Pair` takes 2 type arguments but was given 1".to_string()]
    );
}

#[test]
fn too_many_arguments_to_a_generic_class_warn() {
    let source = r"
Object subclass: Box(T)
  first => nil

Object subclass: Probe
  run: b :: Box(Integer, String) => b
";
    assert_eq!(
        arity_warnings(source),
        vec!["`Box` takes 1 type argument but was given 2".to_string()]
    );
}

#[test]
fn stdlib_generic_classes_are_checked() {
    let source = r"
Object subclass: Probe
  run: r :: Result(Integer) with: l :: List(Integer, String) => r
";
    assert_eq!(
        arity_warnings(source),
        vec![
            "`Result` takes 2 type arguments but was given 1".to_string(),
            "`List` takes 1 type argument but was given 2".to_string(),
        ]
    );
}

#[test]
fn a_bare_class_and_the_right_count_are_silent() {
    let source = r"
Object subclass: Box(T)
  first => nil

Object subclass: Probe
  run: a :: Box with: b :: Box(Integer) with: r :: Result with: l :: List(Integer) => a
";
    assert_eq!(arity_warnings(source), Vec::<String>::new());
}

#[test]
fn variadic_classes_are_excluded() {
    let source = r"
Object subclass: Probe
  run: t :: Tuple(Integer, String, Boolean) with: b :: Block(Integer, String, Boolean) => t
";
    assert_eq!(arity_warnings(source), Vec::<String>::new());
}

#[test]
fn nested_arguments_are_checked() {
    let source = r"
Object subclass: Probe
  run: r :: List(Result(Integer)) => r
";
    assert_eq!(
        arity_warnings(source),
        vec!["`Result` takes 2 type arguments but was given 1".to_string()]
    );
}

#[test]
fn uses_with_the_wrong_argument_count_warns() {
    let source = r"
Protocol define: Source(E)
  elements -> List(E)

Object subclass: Both
  uses: Source(Integer, String)
  elements => #()
";
    assert_eq!(
        arity_warnings(source),
        vec!["`Source` takes 1 type argument but was given 2".to_string()]
    );
}

#[test]
fn a_bare_uses_and_the_right_count_are_silent() {
    let source = r"
Protocol define: Source(E)
  elements -> List(E)

Object subclass: One
  uses: Source(Integer)
  elements => #()

Object subclass: Two
  uses: Source
  elements => #()
";
    assert_eq!(arity_warnings(source), Vec::<String>::new());
}

#[test]
fn superclass_with_the_wrong_argument_count_warns() {
    let source = r"
Object subclass: Box(T)
  first => nil

Box(Integer, String) subclass: B
  second => nil
";
    assert_eq!(
        arity_warnings(source),
        vec!["`Box` takes 1 type argument but was given 2".to_string()]
    );
}

#[test]
fn superclass_with_the_right_count_is_silent() {
    let source = r"
Object subclass: Box(T)
  first => nil

Box(Integer) subclass: B
  second => nil

Box subclass: C
  third => nil
";
    assert_eq!(arity_warnings(source), Vec::<String>::new());
}

fn no_type_param_warnings(source: &str) -> Vec<String> {
    analyse_diags(source)
        .into_iter()
        .filter(|d| d.message.contains("has no type parameters"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn uses_type_arguments_on_a_non_generic_protocol_warn() {
    let source = r"
Protocol define: Plain
  elements -> Integer

Object subclass: Both
  uses: Plain(Integer)
  elements => 1
";
    assert_eq!(
        no_type_param_warnings(source),
        vec!["Plain has no type parameters but was given type arguments".to_string()]
    );
}

#[test]
fn superclass_type_arguments_on_a_non_generic_class_warn() {
    let source = r"
Object subclass: Plain
  first => nil

Plain(Integer) subclass: B
  second => nil
";
    assert_eq!(
        no_type_param_warnings(source),
        vec!["Plain has no type parameters but was given type arguments".to_string()]
    );
}
