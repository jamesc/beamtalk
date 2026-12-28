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

/// `Dynamic` would be silent too: the wrong use has to warn.
#[test]
fn a_path_that_cannot_exist_is_not_dynamic() {
    for path in ["#(\"a\", \"b\")", "#(\"a\", \"b\", \"c\")"] {
        expects(
            &format!(
                "  m: d :: Dictionary(String, Integer) -> Integer => self takeInteger: (d atPath: {path} ifAbsent: [\"\"])"
            ),
            "got String",
        );
    }
    expects(
        "  m: o :: #{#a => Integer} -> Integer => self takeInteger: (o atPath: #(#b) ifAbsent: [\"\"])",
        "got String",
    );
}

#[test]
fn an_absent_argument_that_is_no_block_warns() {
    for path in ["#(\"a\")", "#()"] {
        expects(
            &format!(
                "  m: d :: Dictionary(String, Integer) -> Object => d atPath: {path} ifAbsent: 5"
            ),
            "expects Block",
        );
    }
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
fn a_key_that_no_closed_shape_has_warns() {
    let o = "o :: #{#head => #{#sha => String} | Nil}";
    let at = |path: &str, o: &str| {
        messages(&format!(
            "  m: {o} -> String => self takeString: (o atPath: {path} ifAbsent: [\"\"])"
        ))
    };
    for path in ["#(#haed, #sha)", "#(#head, #hsa)"] {
        let got = at(path, o);
        assert_eq!(got.len(), 1, "{path}: {got:#?}");
        assert!(got[0].contains("is not a key of"), "{path}: {got:#?}");
    }
    // An open shape, or a plain Dictionary beside the shape, may have it.
    assert!(at("#(#haed)", "o :: #{#head => String, ...}").is_empty());
    assert!(at("#(#a, #b)", "o :: #{#a => #{#c => String} | Dictionary}").is_empty());
}

#[test]
fn a_nullable_receiver_is_followed_once_nil_is_ruled_out() {
    let o = "o :: #{#head => String} | Nil";
    silent(&format!(
        "  m: {o} -> Integer => self takeInteger: (o atPath: #(#head) ifAbsent: [0])"
    ));
    expects(
        &format!(
            "  m: {o} -> Integer =>\n    o isNil ifTrue: [^0]\n    self takeInteger: (o atPath: #(#head) ifAbsent: [0])"
        ),
        "String",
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

/// The language service registers a protocol as a stand-in class; a value that
/// conforms to one may still be a Dictionary or a List.
#[test]
fn a_protocol_does_not_say_what_it_holds() {
    let source = "
Protocol define: Holder
  size -> Integer

typed Object subclass: Probe
  takeInteger: n :: Integer -> Integer => n
  m: d :: Dictionary(String, Holder) -> Integer =>
    self takeInteger: (d atPath: #(\"a\", \"b\") ifAbsent: [\"\"])
";
    let module = parse_source(source);
    let mut hierarchy = ClassHierarchy::build(&module).0;
    hierarchy.register_protocol_classes(&module);
    assert!(hierarchy.is_protocol_class("Holder"));
    let got = check(&module, &hierarchy).take_diagnostics();
    assert!(
        got.iter()
            .all(|d| d.category != Some(DiagnosticCategory::Type)),
        "expected no warning, got {got:#?}"
    );
}
