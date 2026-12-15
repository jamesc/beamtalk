// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6314 (ADR 0161 3a/3b): a symbol singleton and a type variable are their
//! own `InferredType` variants, and every flow that used to carry them as a
//! `Known` still carries them. Each test names one flow a variant could
//! silently drop out of; the diagnostic is the evidence the type survived.

use super::common::*;

fn dnu_on(diags: &[Diagnostic], needle: &str) -> bool {
    diags
        .iter()
        .any(|d| d.message.contains(needle) && d.message.contains("does not understand"))
}

/// An unannotated method that answers a symbol has `#ok` as its inferred
/// return type, so its caller sees it.
#[test]
fn unannotated_symbol_return_is_cached_for_callers() {
    let diags = diags(
        r"
typed Value subclass: Source
  status => #ok
  use -> Integer =>
    s := self status
    s foo
    1
",
    );
    assert!(
        dnu_on(&diags, "#ok does not understand 'foo'"),
        "the cached `#ok` return should drive a DNU on the caller, got: {diags:#?}"
    );
}

/// A symbol argument binds a method-local type parameter (`A`), so the
/// result of `identity:` is that symbol.
#[test]
fn symbol_argument_binds_a_method_local_type_parameter() {
    let diags = diags(
        r"
typed Value subclass: Source
  ident: x :: A -> A => x
  use -> Integer =>
    t := self ident: #ok
    t bar
    1
",
    );
    assert!(
        dnu_on(&diags, "#ok does not understand 'bar'"),
        "`A` should bind to `#ok`, got: {diags:#?}"
    );
}

/// A binding that is a symbol is kept when a later argument is `Dynamic`
/// (`merge_method_local_binding`): `Dynamic` does not erase it.
#[test]
fn a_singleton_binding_survives_a_dynamic_sibling() {
    let diags = diags(
        r"
typed Value subclass: Source
  pick: x :: A with: y :: A -> A => x
  use: d -> Integer =>
    t := self pick: #ok with: d
    t baz
    1
",
    );
    assert!(
        dnu_on(&diags, "#ok does not understand 'baz'"),
        "the `#ok` binding should survive a Dynamic sibling, got: {diags:#?}"
    );
}

/// A union of symbols still names every missing member in a non-exhaustive
/// `match`.
#[test]
fn non_exhaustive_singleton_match_lists_the_missing_members() {
    let diags = diags(
        r"
typed Value subclass: Source
  go: d :: #north | #south | #east -> Integer =>
    d match: [#north -> 1]
",
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("`#south`, `#east` are not handled")),
        "got: {diags:#?}"
    );
}

/// A superclass type argument naming a real class `E` is that class, not a
/// type variable: `super_receiver_type` resolves it with the hierarchy.
#[test]
fn superclass_type_argument_naming_a_real_class_stays_a_class() {
    let source = "
Object subclass: E

Object subclass: Base(T)
  state: x :: T = nil
  peek -> T => x

Base(E) subclass: Sub
  borrow -> E => super peek
";
    let (module, hierarchy) = parse_and_build(source);
    let sub = module
        .classes
        .iter()
        .find(|c| c.name.name.as_str() == "Sub")
        .expect("Sub class");
    let borrow = sub
        .methods
        .iter()
        .find(|m| m.selector.name() == "borrow")
        .expect("borrow method");
    let expr = &borrow.body.last().expect("a statement").expression;
    let ty = infer_with_locals(
        expr,
        &hierarchy,
        &[(
            "self",
            super::super::type_resolver::receiver_type_for_class(&"Sub".into(), &hierarchy),
        )],
    );
    assert_eq!(ty, InferredType::known("E"), "got {ty:?}");
}
