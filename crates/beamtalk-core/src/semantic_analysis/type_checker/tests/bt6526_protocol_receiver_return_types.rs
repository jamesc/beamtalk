// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6526: a send to a protocol-typed receiver whose selector is one of the
//! protocol's own (required or provided) selectors infers the return type the
//! protocol declares for it, and its arguments are checked against the
//! protocol's parameter types, as for a class-typed receiver. Before the fix
//! every such send inferred `Dynamic` (dynamic receiver), so a mismatch with
//! the method's declared return type was never reported.

use super::common::*;

const SIZED: &str = r"
Protocol define: Sized
  size -> Integer
  doubled -> Integer => self size * 2
  same -> Self => self
  scaled: n :: Integer -> Integer => self size * n
";

fn with_sized(body: &str) -> String {
    format!("{SIZED}\ntyped Value subclass: User\n{body}")
}

fn returns_integer_where_string(msgs: &[String]) -> bool {
    msgs.iter()
        .any(|m| m.contains("Integer") && m.contains("String"))
}

#[test]
fn required_selector_return_type_flows() {
    let msgs = messages(&with_sized("  plain: s :: Sized -> String => s size\n"));
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn required_selector_matching_return_type_is_clean() {
    let msgs = messages(&with_sized("  plain: s :: Sized -> Integer => s size\n"));
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn provided_selector_return_type_flows() {
    let msgs = messages(&with_sized("  plain: s :: Sized -> String => s doubled\n"));
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn self_return_resolves_to_the_protocol() {
    // `same -> Self` on a `Sized` receiver is a `Sized`, so `size` on the
    // result resolves through the protocol again.
    let msgs = messages(&with_sized(
        "  plain: s :: Sized -> String => s same size\n",
    ));
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn argument_types_are_checked_against_the_protocol() {
    let msgs = messages(&with_sized(
        "  plain: s :: Sized -> Integer => s scaled: \"x\"\n",
    ));
    assert!(
        msgs.iter()
            .any(|m| m.contains("scaled:") && m.contains("Integer") && m.contains("String")),
        "{msgs:#?}"
    );
}

#[test]
fn matching_argument_is_clean() {
    let msgs = messages(&with_sized(
        "  plain: s :: Sized -> Integer => s scaled: 3\n",
    ));
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn undeclared_selector_is_still_dnu() {
    let msgs = messages(&with_sized(
        "  plain: s :: Sized -> Object => s frobnicate\n",
    ));
    assert!(
        msgs.iter()
            .any(|m| m == "Sized does not understand 'frobnicate'"),
        "{msgs:#?}"
    );
}

#[test]
fn stdlib_protocol_provided_selector_return_type_flows() {
    let msgs = messages(
        "typed Value subclass: User\n  std: c :: Comparable -> String => c between: c and: c\n",
    );
    assert!(
        msgs.iter()
            .any(|m| m.contains("Boolean") && m.contains("String")),
        "{msgs:#?}"
    );
}

#[test]
fn stdlib_protocol_self_return_is_the_receiver_protocol() {
    // `max: other :: Self -> Self`: the result is a `Comparable`, so `<` on
    // it answers `Boolean`.
    let msgs = messages(
        "typed Value subclass: User\n  std: c :: Comparable -> Boolean => (c max: c) < c\n",
    );
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn generic_protocol_substitutes_receiver_type_args() {
    // `Enumerable(E)>>elements -> List(E)`: with `E = Integer` the result
    // is `List(Integer)`, whose `first` is an `Integer`.
    let msgs = messages(
        "typed Value subclass: User\n  g: xs :: Enumerable(Integer) -> String => xs elements first\n",
    );
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn generic_protocol_without_type_args_is_not_a_false_positive() {
    // A bare `Enumerable` binds no `E`: a return type naming it stays
    // unchecked rather than reporting a mismatch.
    let msgs = messages(
        "typed Value subclass: User\n  g: xs :: Enumerable -> String => xs elements first\n",
    );
    assert!(!msgs.iter().any(|m| m.contains("List")), "{msgs:#?}");
}

#[test]
fn generic_protocol_non_generic_return_type_flows() {
    let msgs = messages("typed Value subclass: User\n  g: xs :: Enumerable -> String => xs size\n");
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn return_type_flows_through_an_alias_of_a_protocol() {
    let msgs = messages(&format!(
        "{SIZED}\ntype HasSize = Sized\n\ntyped Value subclass: User\n  plain: s :: HasSize -> String => s size\n"
    ));
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn return_type_flows_through_an_intersection() {
    let msgs = messages(&format!(
        "{SIZED}\nProtocol define: Named\n  name -> String\n\ntyped Value subclass: User\n  both: s :: Sized & Named -> String => s size\n  name: s :: Sized & Named -> Integer => s name\n"
    ));
    assert_eq!(
        msgs.iter()
            .filter(|m| m.contains("Integer") && m.contains("String"))
            .count(),
        2,
        "{msgs:#?}"
    );
}

#[test]
fn union_member_protocol_selector_return_type_flows() {
    // A `Sized | Nil` receiver: the protocol member answers `size` with its
    // declared `Integer`.
    let msgs = messages(&with_sized(
        "  plain: s :: Sized | Nil -> String => s size\n",
    ));
    assert!(returns_integer_where_string(&msgs), "{msgs:#?}");
}

#[test]
fn block_params_are_typed_from_a_generic_protocol_signature() {
    // `do: block :: Block(E, Object)` with `E = Integer`: the block's `x` is
    // an `Integer`, so `x foo` is a does-not-understand.
    let msgs = messages(
        "typed Value subclass: User\n  g: xs :: Enumerable(Integer) -> Nil => xs do: [:x | x frobnicate]\n",
    );
    assert!(
        msgs.iter()
            .any(|m| m == "Integer does not understand 'frobnicate'"),
        "{msgs:#?}"
    );
}

#[test]
fn argument_does_not_rebind_a_protocol_type_parameter() {
    // `b :: Box(Integer)`: `put: x :: T -> T` answers `Integer` whatever the
    // argument is. A `String` argument is reported, but the result is not
    // retyped `String` (which would make `+ 1` a false positive).
    let msgs = messages(
        "Protocol define: Box(T)\n  put: x :: T -> T\n\ntyped Value subclass: User\n  g: b :: Box(Integer) -> Integer => (b put: \"s\") + 1\n",
    );
    assert!(
        msgs.iter().any(|m| m.contains("put:")),
        "argument mismatch reported: {msgs:#?}"
    );
    assert!(
        !msgs.iter().any(|m| m.contains("String") && m.contains('+')),
        "{msgs:#?}"
    );
    assert_eq!(msgs.len(), 1, "{msgs:#?}");
}

#[test]
fn contravariant_block_argument_does_not_rebind_a_protocol_type_parameter() {
    // `detect: Block(E, Boolean) ifNone: Block(T) -> E | T` with
    // `E = Integer`: a `Block(Object, Boolean)` predicate is a valid
    // argument and must not rebind `E` to `Object`.
    let msgs = messages(
        "typed Value subclass: User\n  g: xs :: Enumerable(Integer) pred: p :: Block(Object, Boolean) -> String => xs detect: p ifNone: [0]\n",
    );
    assert!(
        msgs.iter()
            .any(|m| m.contains("Integer") && m.contains("String") && !m.contains("Object")),
        "{msgs:#?}"
    );
}
