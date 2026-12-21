// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 follow-through: the stdlib `JsonValue` (`stdlib/src/json.bt`) is
//! recursive, so the elements of a JSON array and the values of a JSON
//! object are `JsonValue`s, not `Dynamic`. The alias reaches application
//! code through the baked stdlib snapshot, with no local declaration.

use super::common::analyse_diags;

fn messages(source: &str) -> Vec<String> {
    analyse_diags(source)
        .into_iter()
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn an_element_of_a_json_array_is_a_json_value() {
    // The `l :: List` arm binds `l :: List(JsonValue)`, so its element is a
    // `JsonValue` and a send no member understands warns. With the old
    // `List` member the element was `Dynamic` and the send was silent.
    let source = "Object subclass: Probe\n  run: v :: JsonValue -> Object =>\n    v match: [\n      l :: List -> l first fooBar;\n      _ -> nil\n    ]\n";
    let got = messages(source);
    assert!(
        got.iter().any(|m| m.contains("fooBar")),
        "expected a warning for `fooBar` on a JsonValue element: {got:?}"
    );
}

#[test]
fn nested_json_values_are_accepted() {
    let source = "Object subclass: Probe\n  run -> JsonValue =>\n    doc :: JsonValue := #(1, nil, #(\"two\", #(3.5, true)))\n    doc\n";
    let got = messages(source);
    assert!(
        !got.iter().any(|m| m.contains("JsonValue")),
        "a nested JSON literal is a JsonValue: {got:?}"
    );
}
