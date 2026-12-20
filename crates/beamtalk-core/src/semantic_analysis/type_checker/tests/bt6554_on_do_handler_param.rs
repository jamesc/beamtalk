// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6554: an `on:do:` handler's parameter type follows the exception class.
//!
//! When the exception-class argument is statically a class, the handler's
//! parameter type is that class's instance type; otherwise it is `Exception`.
//! A handler parameter declared with a type unrelated to it (neither a
//! superclass nor a subclass) can never receive the exception and warns.
//! Every other `Block` parameter slot stays lenient (BT-6545).

use super::common::*;

fn messages(body: &str) -> Vec<String> {
    let source = format!("typed Object subclass: Demo\n{body}\n");
    diags(&source)
        .iter()
        .map(|d| d.message.to_string())
        .collect()
}

fn handler_warnings(body: &str) -> Vec<String> {
    messages(body)
        .into_iter()
        .filter(|m| m.contains("handler parameter type"))
        .collect()
}

#[test]
fn handler_typed_as_the_exception_class_is_clean() {
    let msgs =
        messages("  run -> Object =>\n    [1 + 1] on: TypeError do: [:e :: TypeError | e message]");
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn handler_typed_as_a_superclass_is_clean() {
    for sup in ["Error", "Exception", "Object"] {
        let msgs = messages(&format!(
            "  run -> Object =>\n    [1 + 1] on: TypeError do: [:e :: {sup} | e]"
        ));
        assert!(msgs.is_empty(), "{sup}: {msgs:#?}");
    }
}

#[test]
fn handler_typed_as_a_subclass_is_clean() {
    // `on: Error` also catches a `TypeError`, so a handler that only cares
    // about the narrower class is not unrelated.
    let msgs = messages("  run -> Object =>\n    [1 + 1] on: Error do: [:e :: TypeError | e]");
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn handler_typed_as_an_unrelated_class_warns_naming_both() {
    let warns = handler_warnings(
        "  run -> Object =>\n    [1 + 1] on: TypeError do: [:e :: RuntimeError | e]",
    );
    assert_eq!(warns.len(), 1, "{warns:#?}");
    assert!(warns[0].contains("RuntimeError"), "{warns:#?}");
    assert!(warns[0].contains("TypeError"), "{warns:#?}");
}

#[test]
fn handler_typed_as_a_non_exception_class_warns() {
    let warns =
        handler_warnings("  run -> Object =>\n    [1 + 1] on: Error do: [:e :: Integer | e]");
    assert_eq!(warns.len(), 1, "{warns:#?}");
    assert!(
        warns[0].contains("Integer") && warns[0].contains("Error"),
        "{warns:#?}"
    );
}

#[test]
fn untyped_handler_parameter_is_inferred_as_the_exception_class() {
    let msgs = messages("  run -> Object =>\n    [1 + 1] on: TypeError do: [:e | e frobnicate]");
    assert!(
        msgs.iter()
            .any(|m| m.contains("TypeError") && m.contains("frobnicate")),
        "{msgs:#?}"
    );
}

#[test]
fn class_typed_expression_is_a_static_exception_class() {
    // `cls` is `TypeError class`, a known class's metatype.
    let warns = handler_warnings(
        "  run -> Object =>\n    cls := TypeError.\n    [1 + 1] on: cls do: [:e :: RuntimeError | e]",
    );
    assert_eq!(warns.len(), 1, "{warns:#?}");
    assert!(warns[0].contains("TypeError"), "{warns:#?}");
}

#[test]
fn unknown_exception_class_expression_defaults_to_exception() {
    // A parameter of unknown class type: the handler's type is `Exception`,
    // so an `Error` handler is clean and an `Integer` one warns.
    let ok = handler_warnings(
        "  run: cls :: Object -> Object =>\n    [1 + 1] on: cls do: [:e :: Error | e]",
    );
    assert!(ok.is_empty(), "{ok:#?}");
    let warns = handler_warnings(
        "  run: cls :: Object -> Object =>\n    [1 + 1] on: cls do: [:e :: Integer | e]",
    );
    assert_eq!(warns.len(), 1, "{warns:#?}");
    assert!(warns[0].contains("Exception"), "{warns:#?}");
}

#[test]
fn unknown_exception_class_leaves_untyped_parameter_dynamic() {
    // The filter may name a subclass with its own selectors, so an untyped
    // parameter is not narrowed to `Exception`.
    let msgs =
        messages("  run: cls :: Object -> Object =>\n    [1 + 1] on: cls do: [:e | e frobnicate]");
    assert!(!msgs.iter().any(|m| m.contains("frobnicate")), "{msgs:#?}");
}

#[test]
fn non_literal_handler_block_is_checked() {
    let warns = handler_warnings(
        "  run: h :: Block(Integer, Object) -> Object =>\n    [1 + 1] on: Error do: h",
    );
    assert_eq!(warns.len(), 1, "{warns:#?}");
}

#[test]
fn other_block_slots_stay_lenient() {
    // BT-6545: a narrower parameter type is still accepted for a loose
    // `Block(Object, ...)` slot that is not `on:do:`.
    let msgs = messages("  run: xs :: List(Integer) -> Object =>\n    xs do: [:i :: Integer | i]");
    assert!(msgs.is_empty(), "{msgs:#?}");
}

#[test]
fn a_user_class_on_do_is_not_checked_as_an_exception_handler() {
    // An event API's own `on:do:` takes handlers unrelated to exceptions.
    let source = "Object subclass: ClickEvent\n  x -> Integer => 0\n\nObject subclass: Bus\n  on: topic :: Object do: handler :: Block(Object, Object) -> Nil => nil\n\ntyped Object subclass: Demo\n  run: bus :: Bus -> Object =>\n    bus on: #click do: [:evt :: ClickEvent | evt x].\n    bus on: TypeError do: [:evt :: ClickEvent | evt x]\n";
    let warns: Vec<String> = diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .filter(|m| m.contains("handler parameter type"))
        .collect();
    assert!(warns.is_empty(), "{warns:#?}");
}

#[test]
fn a_user_class_on_do_keeps_its_declared_handler_type() {
    // The exception-class push-down is for `Block>>on:do:` only: `evt` takes
    // `Bus>>on:do:`'s declared `Payload`, not `ClickEvent`: `payload` is
    // understood, and `frobnicate` is reported against `Payload`.
    let source = "Object subclass: ClickEvent\n  x -> Integer => 0\n\nObject subclass: Payload\n  payload -> Integer => 0\n\nObject subclass: Bus\n  on: topic :: Object do: handler :: Block(Payload, Object) -> Nil => nil\n\ntyped Object subclass: Demo\n  run: bus :: Bus -> Object =>\n    bus on: ClickEvent do: [:evt | evt payload. evt frobnicate]\n";
    let msgs: Vec<String> = diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .collect();
    assert!(!msgs.iter().any(|m| m.contains("payload")), "{msgs:#?}");
    assert!(
        msgs.iter()
            .any(|m| m.contains("Payload") && m.contains("frobnicate")),
        "{msgs:#?}"
    );
}

#[test]
fn a_nilable_block_receiver_keeps_the_exception_typing() {
    let source = "typed Object subclass: Demo\n  run: action :: Block(Object) | Nil -> Object =>\n    action on: TypeError do: [:e | e frobnicate].\n    action on: TypeError do: [:e :: RuntimeError | e]\n";
    let msgs: Vec<String> = diags(source)
        .iter()
        .map(|d| d.message.to_string())
        .collect();
    assert!(
        msgs.iter()
            .any(|m| m.contains("TypeError") && m.contains("frobnicate")),
        "{msgs:#?}"
    );
    assert_eq!(
        msgs.iter()
            .filter(|m| m.contains("handler parameter type"))
            .count(),
        1,
        "{msgs:#?}"
    );
}
