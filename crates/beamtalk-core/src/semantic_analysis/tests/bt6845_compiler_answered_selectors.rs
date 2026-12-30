// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6845: defining a method that the compiler answers itself is a compile
//! error, however the method gets into a class. `bt6774_hash` covers the parts
//! that every selector shares (a class in another file, `uses:` spans).

use super::*;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::Severity;

/// Method heads for every selector but `hash` and the operators, which have
/// errors of their own.
const HEADS: &[(&str, &str)] = &[
    ("yourself", "yourself"),
    ("class", "class"),
    ("isNil", "isNil"),
    ("notNil", "notNil"),
    ("respondsTo:", "respondsTo: x"),
    ("ifNil:", "ifNil: x"),
    ("ifNotNil:", "ifNotNil: x"),
    ("ifNil:ifNotNil:", "ifNil: x ifNotNil: y"),
    ("ifNotNil:ifNil:", "ifNotNil: x ifNil: y"),
];

fn errors(src: &str, stdlib_mode: bool) -> Vec<String> {
    let (module, parse_errors) =
        crate::source_analysis::parse(crate::source_analysis::lex_with_eof(src));
    assert!(parse_errors.is_empty(), "{src}: {parse_errors:?}");
    let options = crate::CompilerOptions {
        stdlib_mode,
        ..Default::default()
    };
    analyse_full(&module, AnalysisContext::default().with_options(&options))
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn every_way_of_defining_one_is_refused_once() {
    for (selector, head) in HEADS {
        for src in [
            format!("Object subclass: Tag\n  {head} => 1\n"),
            format!("Actor subclass: Tag\n  {head} => 1\n"),
            format!("ProtoObject subclass: Tag\n  {head} => 1\n"),
            format!("Object subclass: Tag\n  class {head} => 1\n"),
            format!("Object subclass: Tag\n\nTag >> {head} => 1\n"),
            format!("Object subclass: Tag\n\nTag class >> {head} => 1\n"),
            format!("Integer >> {head} => 1\n"),
            format!("Protocol define: Tagged\n  {head} -> Integer => 1\n"),
        ] {
            let found = errors(&src, false);
            assert!(
                found.len() == 1
                    && found[0].starts_with(&format!("`{selector}` cannot be defined"))
                    && found[0].contains("the compiler answers"),
                "{src}: {found:#?}"
            );
        }
    }
}

/// A value class gets a getter for each field and a constructor from all of
/// them; an actor and an object do not.
#[test]
fn a_field_that_would_define_one_is_refused() {
    let value = |fields: &[&str]| {
        format!(
            "Value subclass: Tag\n  field: {} = 1\n",
            fields.join(" = 1\n  field: ")
        )
    };
    for (selector, fields) in [
        ("isNil", vec!["isNil"]),
        ("notNil", vec!["a", "notNil"]),
        ("class", vec!["class"]),
        ("yourself", vec!["yourself", "b"]),
        ("hash", vec!["hash"]),
        ("respondsTo:", vec!["respondsTo"]),
        ("ifNil:", vec!["ifNil"]),
        ("ifNil:ifNotNil:", vec!["ifNil", "ifNotNil"]),
    ] {
        let src = value(&fields);
        let found = errors(&src, false);
        assert!(
            found.len() == 1
                && found[0].starts_with(&format!("`{selector}` cannot be defined by "))
                && found[0].contains("field"),
            "{src}: {found:#?}"
        );
    }

    // A value class by way of another one has getters too.
    let indirect =
        "Value subclass: Base\n  field: a = 1\n\nBase subclass: Tag\n  field: class = 1\n";
    let found = errors(indirect, false);
    assert!(
        found
            .iter()
            .any(|e| e.starts_with("`class` cannot be defined by a field")),
        "{indirect}: {found:#?}"
    );

    // A method of that name is written, so the field defines none.
    let written = format!("{}  isNil => true\n", value(&["isNil"]));
    assert_eq!(errors(&written, false).len(), 1, "{written}");

    // `ifNil:other:` is an ordinary name, and so is a getter `ifNil`.
    let ordinary = value(&["ifNil", "other"]);
    assert!(errors(&ordinary, false).is_empty(), "{ordinary}");
    for kind in ["Actor", "Object"] {
        let keyword = if kind == "Actor" { "state" } else { "field" };
        let src = format!("{kind} subclass: Tag\n  {keyword}: isNil = 1\n");
        let found = errors(&src, false);
        assert!(
            !found.iter().any(|e| e.contains("cannot be defined")),
            "{src}: {found:#?}"
        );
    }
}

#[test]
fn a_protocol_may_require_one() {
    for (_, head) in HEADS {
        let src = format!("Protocol define: Tagged\n  {head} -> Object\n");
        assert!(errors(&src, false).is_empty(), "{src}");
    }
}

#[test]
fn a_name_that_only_resembles_one_is_allowed() {
    for head in ["isNil: x", "class: x", "respondsTo", "ifNil", "asYourself"] {
        let src = format!("Object subclass: Tag\n  {head} => 1\n");
        let found = errors(&src, false);
        assert!(found.is_empty(), "{src}: {found:#?}");
    }
}

/// The standard library may define them, so this keeps its definitions to the
/// classes whose answers the compiler gives.
#[test]
fn only_the_root_classes_and_nil_define_them_in_the_standard_library() {
    assert!(errors("Object subclass: Tag\n  isNil => true\n", true).is_empty());
    let hierarchy = ClassHierarchy::with_builtins();
    for (selector, _) in HEADS {
        for (_, info) in hierarchy.iter_classes() {
            let defines = info
                .methods
                .iter()
                .chain(&info.class_methods)
                .any(|m| m.selector == *selector);
            assert!(
                !defines
                    || ["ProtoObject", "Object", "UndefinedObject", "Class"].contains(&&*info.name),
                "{} defines `{selector}`",
                info.name
            );
        }
    }
}

/// BT-7410: `error:` sent to an instance raises at the send, so only a class
/// may define it.
#[test]
fn error_is_refused_on_the_instance_side_only() {
    for src in [
        "Value subclass: Tag\n  error: m => m\n",
        "Actor subclass: Tag\n  error: m => m\n",
        "Object subclass: Tag\n\nTag >> error: m => m\n",
        "Integer >> error: m => m\n",
        "Protocol define: Tagged\n  error: m -> Object => m\n",
    ] {
        let found = errors(src, false);
        assert!(
            found.len() == 1
                && found[0].starts_with("`error:` cannot be defined")
                && found[0].contains("always raises"),
            "{src}: {found:#?}"
        );
        assert!(errors(src, true).is_empty(), "{src}");
    }
    for src in [
        "Object subclass: Tag\n  class error: m => m\n",
        "Object subclass: Tag\n\nTag class >> error: m => m\n",
        // The constructor `Tag error: 2` is on the class side.
        "Value subclass: Tag\n  field: error = 1\n",
        "Protocol define: Tagged\n  error: m -> Object\n",
        "Object subclass: Tag\n  error: m code: c => m\n",
    ] {
        let found = errors(src, false);
        assert!(found.is_empty(), "{src}: {found:#?}");
    }
}
