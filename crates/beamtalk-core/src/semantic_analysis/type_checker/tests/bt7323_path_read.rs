// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7323: the type of `atPath:ifAbsent:` follows a literal path through the
//! receiver's type, and is `Dynamic` where that says nothing.

use super::common::*;

fn messages(method: &str) -> Vec<String> {
    let source = format!(
        "typed Object subclass: Probe\n  takeString: s :: String -> String => s\n  takeInteger: n :: Integer -> Integer => n\n\n{method}\n"
    );
    analyse_diags(&source)
        .into_iter()
        .filter(|d| {
            matches!(
                d.category,
                Some(DiagnosticCategory::Type | DiagnosticCategory::Dnu)
            )
        })
        .map(|d| d.message.to_string())
        .collect()
}

#[track_caller]
fn silent(method: &str) {
    let got = messages(method);
    assert!(got.is_empty(), "expected no warning, got {got:#?}");
}

#[track_caller]
fn expects(method: &str, fragment: &str) {
    let got = messages(method);
    assert!(
        got.iter().any(|m| m.contains(fragment)),
        "expected `{fragment}` in {got:#?}"
    );
}

#[test]
fn nested_type_arguments_are_followed() {
    let d = "d :: Dictionary(String, List(Dictionary(String, Integer)))";
    silent(&format!(
        "  m: {d} -> Integer => self takeInteger: (d atPath: #(\"a\", 1, \"b\") ifAbsent: [0])"
    ));
    expects(
        &format!(
            "  m: {d} -> String => self takeString: (d atPath: #(\"a\", 1, \"b\") ifAbsent: [0])"
        ),
        "got Integer",
    );
}

#[test]
fn the_absent_block_adds_its_type() {
    expects(
        "  m: d :: Dictionary(String, Integer) -> Integer => self takeInteger: (d atPath: #(\"a\") ifAbsent: [\"\"])",
        "String",
    );
    // A `^` never answers a value.
    silent(
        "  m: d :: Dictionary(String, Integer) -> Integer => self takeInteger: (d atPath: #(\"a\") ifAbsent: [^0])",
    );
}

#[test]
fn a_path_that_cannot_exist_has_the_type_of_the_block() {
    // An Integer has no keys, and a List has no String key.
    silent(
        "  m: d :: Dictionary(String, Integer) -> String => self takeString: (d atPath: #(\"a\", \"b\") ifAbsent: [\"\"])",
    );
    silent(
        "  m: l :: List(Integer) -> String => self takeString: (l atPath: #(\"a\") ifAbsent: [\"\"])",
    );
}

#[test]
fn a_json_value_stays_one_at_any_depth() {
    silent(
        "  m: d :: Dictionary(String, JsonValue) -> JsonValue => d atPath: #(\"a\", 2, \"b\") ifAbsent: [nil]",
    );
    expects(
        "  m: d :: Dictionary(String, JsonValue) -> Object => (d atPath: #(\"a\", 2, \"b\") ifAbsent: [nil]) fooBar",
        "fooBar",
    );
}

#[test]
fn shape_fields_are_followed() {
    let o = "o :: #{#head => #{#sha => String, ?#size => Integer} | Nil}";
    silent(&format!(
        "  m: {o} -> String => self takeString: (o atPath: #(#head, #sha) ifAbsent: [\"\"])"
    ));
    expects(
        &format!(
            "  m: {o} -> String => self takeString: (o atPath: #(#head, #size) ifAbsent: [\"\"])"
        ),
        "Integer",
    );
}

#[test]
fn an_empty_path_has_the_type_of_the_receiver() {
    expects(
        "  m: l :: List(Integer) -> Integer => self takeInteger: (l atPath: #() ifAbsent: [0])",
        "List",
    );
}

#[test]
fn an_unknown_path_or_value_is_dynamic() {
    silent(
        "  m: d :: Dictionary(String, Integer) at: p :: List(String) -> String => self takeString: (d atPath: p ifAbsent: [\"\"])",
    );
    silent(
        "  m: d :: Dictionary -> String => self takeString: (d atPath: #(\"a\", \"b\") ifAbsent: [\"\"])",
    );
    silent(
        "  m: d :: Dictionary(String, Object) -> String => self takeString: (d atPath: #(\"a\", \"b\") ifAbsent: [\"\"])",
    );
}
