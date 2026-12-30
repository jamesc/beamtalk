// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7418: values that lost their class on the way to a send, so neither a
//! does-not-understand nor an `internal` method was reported for it.

use super::common::*;
use crate::semantic_analysis::{AnalysisContext, analyse_full};

const CLASSES: &str = "\
typed Value subclass: Template
  render -> String => \"t\"

typed Value subclass: Plain
  render -> String => \"p\"
  plain -> String => \"p\"

typed Value subclass: Gen(T)
  field: item :: T
  open -> T => self.item

";

/// What is said about sends in the class method `body` of a class `Use`.
fn unknown_messages(body: &str) -> Vec<String> {
    in_class(&format!("Object subclass: Use\n  class {body}\n"))
}

fn in_class(source: &str) -> Vec<String> {
    diags_parse_ok_with_expect(&format!("{CLASSES}{source}"))
        .iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Dnu))
        .map(|d| d.message.to_string())
        .collect()
}

/// Each `(method, message)`: `nope` is a message nobody understands, and the
/// report names the class the receiver must have.
fn assert_table(table: &[(&str, &str)]) {
    for (body, expected) in table {
        assert_eq!(unknown_messages(body), [*expected], "{body}");
        let known = body.replace("nope", "render");
        assert_eq!(unknown_messages(&known), [""; 0], "{known}");
    }
}

#[test]
fn the_result_of_a_block_in_a_union_has_the_blocks_result_type() {
    assert_table(&[
        (
            "a: b :: Block(Template) | Nil => b value nope",
            "Template has no `nope`.",
        ),
        (
            "a: b :: Block(Integer, Template) | Nil => (b value: 1) nope",
            "Template has no `nope`.",
        ),
        (
            "a: b :: Block(Template) | Block(Plain) => b value nope",
            "Template, Plain have no `nope` (in union Template | Plain).",
        ),
    ]);
}

#[test]
fn the_element_of_a_union_of_lists_is_one_of_their_elements() {
    assert_table(&[
        (
            "a: l :: List(Template) | List(Plain) => l do: [:x | x nope]",
            "Template, Plain have no `nope` (in union Template | Plain).",
        ),
        (
            "a: l :: List(Template) | Array(Plain) | Nil => l collect: [:x | x nope]",
            "Template, Plain have no `nope` (in union Template | Plain).",
        ),
        (
            "a: l :: List(Template) | Array(Template) => l do: [:x | x nope]",
            "Template has no `nope`.",
        ),
    ]);
    assert_eq!(
        unknown_messages("a: l :: List(Template) | List(Plain) => l do: [:x | x plain]"),
        ["Template has no `plain` (in union Template | Plain)."]
    );
    // An element nobody knows, or that may be any object, is still unchecked.
    for other in ["List", "List(Object)"] {
        let body = format!("a: l :: List(Template) | List(Plain) | {other} => l do: [:x | x nope]");
        assert_eq!(unknown_messages(&body), [""; 0], "{body}");
    }
}

#[test]
fn a_member_that_does_not_say_what_it_passes_leaves_the_element_unknown() {
    // `Bag` may pass a `Bag`; nobody knows what `Elsewhere` passes.
    for other in ["Bag", "Elsewhere", "Dynamic"] {
        for known in ["List(Template) | List(Plain)", "List(Template)"] {
            let source = format!(
                "Object subclass: Bag\n  do: block => block value: self\n  bagOnly => 1\n\n\
                 typed Object subclass: Use\n  \
                 a: l :: {known} | {other} -> Object => l do: [:x | x bagOnly]\n"
            );
            assert_eq!(in_class(&source), [""; 0], "{known} | {other}");
        }
    }
}

#[test]
fn a_declared_type_in_a_destructured_collection_is_checked() {
    let mismatches = |body: &str| {
        diags_parse_ok_with_expect(&format!("{CLASSES}typed Object subclass: Use\n  {body}\n"))
            .iter()
            .filter(|d| d.message.contains("ype mismatch"))
            .count()
    };
    for (body, expected) in [
        (
            "a: l :: List(String) -> Object =>\n    #(a :: Integer, b) := l\n    a",
            1,
        ),
        (
            "a: l :: Array(String) -> Object =>\n    #[_, b :: Integer] := l\n    b",
            1,
        ),
        (
            "a: l :: List(String) -> Object =>\n    #(a :: String, b) := l\n    a",
            0,
        ),
        (
            "a: l :: List(Object) -> Object =>\n    #(a :: Integer, b) := l\n    a",
            0,
        ),
        (
            "a: l :: List -> Object =>\n    #(a :: Integer, b) := l\n    a",
            0,
        ),
        (
            "a: l :: List(String | Integer) -> Object =>\n    #(a :: Integer, b) := l\n    a",
            0,
        ),
    ] {
        assert_eq!(mismatches(body), expected, "{body}");
    }
}

#[test]
fn a_destructured_collection_gives_its_elements() {
    assert_table(&[
        (
            "a: l :: List(Template) =>\n    #(a, b) := l\n    b nope",
            "Template has no `nope`.",
        ),
        (
            "a: l :: Array(Template) =>\n    #[a, _] := l\n    a nope",
            "Template has no `nope`.",
        ),
        (
            "a: l :: List(Template) =>\n    #(_, ...rest) := l\n    rest do: [:t | t nope]",
            "Template has no `nope`.",
        ),
    ]);
    // An untyped list says nothing, nor does a mixed one about each place.
    for ty in ["List", "List(Template | Plain)"] {
        let body = format!("a: l :: {ty} =>\n    #(a, b) := l\n    b plain");
        assert_eq!(unknown_messages(&body), [""; 0], "{body}");
    }
}

#[test]
fn responds_to_keeps_the_class_that_answers() {
    assert_table(&[
        (
            "a: t :: Template => (t respondsTo: #render) ifTrue: [t nope]",
            "Template has no `nope`.",
        ),
        (
            "a: t :: Template | Nil => (t respondsTo: #render) ifTrue: [t nope]",
            "Template has no `nope`.",
        ),
        (
            "a: t :: Template =>\n    (t respondsTo: #render) ifFalse: [^nil]\n    t nope",
            "Template has no `nope`.",
        ),
    ]);
    // The class lacks the method: only an object of a subclass gets here, and
    // what else that one answers is unknown.
    for body in [
        "a: t :: Template => (t respondsTo: #nope) ifTrue: [t nope]",
        "a: t :: Template | Plain => (t respondsTo: #plain) ifTrue: [t plain]",
        "a: t :: Object => (t respondsTo: #nope) ifTrue: [t nope]",
    ] {
        assert_eq!(unknown_messages(body), [""; 0], "{body}");
    }
}

#[test]
fn an_inherited_field_has_the_type_the_subclass_gives_it() {
    for read in ["self.item", "self item", "self open"] {
        let class = |send: &str| {
            in_class(&format!(
                "typed Gen(Template) subclass: Box\n  go -> Object => {read} {send}\n"
            ))
        };
        assert_eq!(class("nope"), ["Template has no `nope`."], "{read}");
        assert_eq!(class("render"), [""; 0], "{read}");
    }
    // The generic class itself knows nothing about its `T`.
    assert_eq!(
        in_class(
            "typed Value subclass: Own(T)\n  field: item :: T\n  go -> Object => self.item nope\n"
        ),
        [""; 0]
    );
}

#[test]
fn a_protected_block_has_the_type_that_it_and_its_handler_agree_on() {
    assert_table(&[
        (
            "a: t :: Template =>\n    v := [t] on: Exception do: [:_e | t]\n    v nope",
            "Template has no `nope`.",
        ),
        (
            "a: t :: Template =>\n    v := [t] on: Exception do: [:e | e signal]\n    v nope",
            "Template has no `nope`.",
        ),
        (
            "a: t :: Template =>\n    v := [t] ensure: [nil]\n    v nope",
            "Template has no `nope`.",
        ),
    ]);
    // An `Object`, and two different results, leave it unknown: the code after it knows which
    // one it got, as a test that reads the error does.
    for body in [
        "a: t :: Template =>\n    v := [t] on: Exception do: [:_e | Plain new]\n    v plain",
        "a: t :: Template =>\n    v := [t] on: Error do: [:e | e]\n    v message",
        "a: o :: Object =>\n    v := [o] on: Error do: [:e | e signal]\n    v nope",
        "a: t :: Template with: h =>\n    v := [t] on: Exception do: [:_e | h]\n    v nope",
    ] {
        assert_eq!(unknown_messages(body), [""; 0], "{body}");
    }
}

/// In a class method `self` is the class object: that the instances have the
/// method says nothing about it, and a subclass may have it on the class side.
#[test]
fn responds_to_of_the_class_object_does_not_ask_the_instances() {
    let guarded = |side: &str| {
        in_class(&format!(
            "Object subclass: Use\n  render => 1\n  \
             {side}go => (self respondsTo: #render) ifTrue: [self render]\n"
        ))
    };
    assert_eq!(guarded("class "), [""; 0]);
    assert_eq!(guarded(""), [""; 0]);
}

/// A recursive alias in a type argument stays a name, so it must be looked
/// through to see that it is a union, or has an `Object` member.
#[test]
fn a_recursive_alias_is_judged_by_what_it_stands_for() {
    // The whole analysis, which reads the aliases.
    let messages = |aliases: &str, body: &str| -> Vec<String> {
        let source = format!("{aliases}\n\nObject subclass: Use\n  class {body}\n");
        let mut context = crate::semantic_analysis::PackageContext::new();
        context = context.with_classes(ClassHierarchy::extract_class_infos(&parse_ok(CLASSES)));
        analyse_full(
            &parse_ok(&source),
            AnalysisContext::default().with_package(&context),
        )
        .result
        .diagnostics
        .iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Dnu))
        .map(|d| d.message.to_string())
        .collect()
    };
    let tree = "type Tree = Template | Plain | List(Tree)";
    assert_eq!(
        messages(tree, "a: l :: List(Tree) =>\n    #(a, b) := l\n    b plain"),
        [""; 0]
    );
    // The alias is known here: as the element of the list it is checked.
    assert_eq!(
        messages(tree, "a: l :: List(Tree) => l do: [:x | x plain]").len(),
        1
    );
    assert_eq!(
        messages(
            "type Any = Object | List(Any)",
            "a: l :: List(Template) | List(Any) => l do: [:x | x nope]"
        ),
        [""; 0]
    );
}
