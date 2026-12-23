// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7030: a class that extends a generic class without type arguments does
//! not bind the superclass's parameters by position or by name.

use super::common::*;

const SOURCE: &str = "\
typed Value subclass: Base(R)
  item -> R => self subclassResponsibility
  take: x :: R -> Integer => 1
  each: b :: Block(R, Object) -> Integer => 1

typed Base(R) subclass: Mid(R)

typed Mid subclass: Raw(X)

typed Mid subclass: SameName(R)

typed Raw subclass: RawTwice(Y)

typed Base(R) subclass: Two(R, Q)

typed Two(R, Q) subclass: Swapped(Q, R)

typed Mid(X) subclass: Passed(X)

typed Mid(Integer) subclass: Fixed(X)

typed Raw(String) subclass: Below

typed Fixed subclass: RawOverFixed(X)
";

/// The messages in `body`, sent to `x`, a `receiver`.
fn messages(receiver: &str, body: &str) -> Vec<String> {
    let source = format!(
        "{SOURCE}\ntyped Object subclass: Probe\n  run: x :: {receiver} -> Object => {body}\n"
    );
    let start = source.rfind(body).expect("the body is in the source");
    crate::semantic_analysis::analyse(&parse_ok(&source))
        .diagnostics
        .iter()
        .filter(|d| d.span.start() as usize >= start)
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn a_raw_superclass_leaves_its_parameters_unbound() {
    for receiver in [
        "Raw(String)",
        "RawTwice(String)",
        "SameName(String)",
        "Below",
    ] {
        for body in [
            "x take: 1",
            "x take: \"a\"",
            "x item abs",
            "x item size",
            "x each: [:e | e abs]",
        ] {
            let found = messages(receiver, body);
            assert!(found.is_empty(), "{receiver}, {body}: {found:#?}");
        }
    }
}

#[test]
fn passed_and_fixed_type_arguments_are_checked() {
    // A level that fixes the parameter counts above a raw one too.
    for (receiver, bad, good) in [
        ("Passed(String)", "1", "\"a\""),
        ("Fixed(String)", "\"a\"", "1"),
        ("RawOverFixed(String)", "\"a\"", "1"),
        ("Swapped(Integer, String)", "1", "\"a\""),
    ] {
        let found = messages(receiver, &format!("x take: {bad}"));
        assert!(
            found.len() == 1 && found[0].contains("expects"),
            "{receiver}: {found:#?}"
        );
        let found = messages(receiver, &format!("x take: {good}"));
        assert!(found.is_empty(), "{receiver}: {found:#?}");
    }
    assert_eq!(messages("Passed(String)", "x item abs").len(), 1);
    assert_eq!(messages("Fixed(String)", "x item size").len(), 1);
}

/// Only a generic class that extends a generic one without arguments is
/// hinted at.
#[test]
fn generic_superclass_without_arguments_gets_a_hint() {
    let hints = |class: &str| -> Vec<String> {
        let source = format!(
            "typed Object subclass: Base(R)\n\ntyped Object subclass: Two(A, B)\n\n{class}\n"
        );
        crate::semantic_analysis::analyse(&parse_ok(&source))
            .diagnostics
            .iter()
            .filter(|d| d.message.contains("without type arguments"))
            .map(|d| {
                assert_eq!(d.severity, crate::source_analysis::Severity::Hint);
                format!("{} / {}", d.message, d.hint.as_deref().unwrap_or(""))
            })
            .collect()
    };
    for (class, example) in [
        ("Base subclass: Leaf(X)", "`Base(X) subclass: Leaf(X)`"),
        (
            "Two subclass: Leaf(B)",
            "`Two(Object, B) subclass: Leaf(B)`",
        ),
        (
            "Two subclass: Leaf(X)",
            "`Two(X, Object) subclass: Leaf(X)`",
        ),
    ] {
        let found = hints(class);
        assert!(
            found.len() == 1 && found[0].contains(example),
            "{class}: {found:#?}"
        );
    }
    for class in [
        "Base subclass: Leaf",
        "Base(X) subclass: Leaf(X)",
        "Base(Integer) subclass: Leaf(X)",
        "Object subclass: Leaf(X)",
    ] {
        let found = hints(class);
        assert!(found.is_empty(), "{class}: {found:#?}");
    }
}
