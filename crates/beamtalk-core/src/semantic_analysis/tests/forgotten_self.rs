// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7377: a name in a method that nothing defines, but that `self` answers.

use super::*;

fn undefined(src: &str) -> Vec<(String, bool)> {
    analyse(&parse_bt(src))
        .result
        .diagnostics
        .into_iter()
        .filter(|d| {
            d.message.starts_with("Nothing is called") || d.message.starts_with("Undefined")
        })
        .map(|d| (d.message.to_string(), d.hint.is_some()))
        .collect()
}

fn in_method(body: &str) -> Vec<(String, bool)> {
    undefined(&format!(
        "Object subclass: Foo\n  zork => 1\n  class make => 2\n  bar =>\n    {body}\n  class baz =>\n    {body}\n"
    ))
}

const NO_ZORK: &str = "Undefined variable: zork";
const SELF_ZORK: &str = "Nothing is called `zork` here. Did you mean `self zork`?";

#[test]
fn a_method_of_the_class_is_suggested_on_its_side() {
    // Once in the instance method, once in the class method.
    assert_eq!(
        in_method("zork + 1"),
        [(SELF_ZORK.into(), false), (NO_ZORK.into(), true)]
    );
    assert_eq!(
        in_method("make + 1"),
        [
            ("Undefined variable: make".into(), true),
            (
                "Nothing is called `make` here. Did you mean `self make`?".into(),
                false
            )
        ]
    );
}

#[test]
fn an_inherited_method_and_an_extension_count_too() {
    let src = "Object subclass: Foo\n  zork => 1\nFoo subclass: Kid\n  bar => zork + 1\n";
    assert_eq!(undefined(src), [(SELF_ZORK.into(), false)]);
    let src = "Object subclass: Foo\n  zork => 1\n\nFoo >> bar => zork + 1\n";
    assert_eq!(undefined(src), [(SELF_ZORK.into(), false)]);
}

#[test]
fn a_better_known_reason_stays() {
    // On the line under an expression: most likely a message to it.
    let src = "Object subclass: Foo\n  zork => 1\n  bar =>\n    x := 3\n      zork\n    x\n";
    assert_eq!(undefined(src), [(NO_ZORK.into(), true)]);
    // Outside a method, `self` is nothing.
    assert_eq!(undefined("zork + 1"), [(NO_ZORK.into(), true)]);
}
