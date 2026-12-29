// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7404: a method without a declared return type answers what its early
//! `^`s answer too, not only its last expression.

use super::common::*;

/// The inferred return type of `Repro class>>go:`, as shown to users.
fn inferred(body: &str) -> Option<String> {
    let source = format!(
        "typed Object subclass: Repro\n  class go: b :: Boolean =>\n{body}\n\n  \
         class any: x => x\n"
    );
    let (types, _) = return_types_and_diags(&source);
    types
        .get(&("Repro".into(), "go:".into(), true))
        .map(|ty| ty.display_name().to_string())
}

#[test]
fn an_early_return_is_part_of_the_inferred_type() {
    for (body, expected) in [
        ("    b ifTrue: [^1]\n    \"x\"", Some("String | Integer")),
        (
            "    b ifTrue: [^1] ifFalse: [2]\n    \"x\"",
            Some("String | Integer"),
        ),
        // The same type twice is one type; nothing early leaves it alone.
        ("    b ifTrue: [^1]\n    2", Some("Integer")),
        ("    \"x\"", Some("String")),
        // A tail that never answers adds nothing (BT-6660).
        (
            "    b ifTrue: [^1]\n    self error: \"no\"",
            Some("Integer"),
        ),
        // An untyped `^` makes the answer unknown, not the tail's type.
        ("    b ifTrue: [^(self any: 1)]\n    \"x\"", None),
        // A `^` that repeats the tail's class adds nothing new.
        ("    b ifTrue: [^\"y\"]\n    ^\"x\"", Some("String")),
    ] {
        assert_eq!(inferred(body).as_deref(), expected, "{body}");
    }
}

/// `r isError ifTrue: [^r]` passes an error on: what `r` answers when it is ok
/// is no part of that, so the other answer says what the method answers then.
#[test]
fn an_error_passed_on_has_the_success_type_of_the_other_answer() {
    let inferred = |param: &str, tail: &str| {
        let source = format!(
            "typed Object subclass: Repro\n  class go: r :: {param} =>\n    \
             r isError ifTrue: [^r]\n    {tail}\n"
        );
        let (types, _) = return_types_and_diags(&source);
        types[&("Repro".into(), "go:".into(), true)]
            .display_name()
            .to_string()
    };
    assert_eq!(
        inferred("Result(Integer, Error)", "r"),
        "Result(Integer, Error)"
    );
    // The error of an `r` with another success type.
    assert_eq!(
        inferred(
            "Result(Integer, Error)",
            "r map: [:n :: Integer | n printString]"
        ),
        "Result(String, Error)"
    );
}

/// The issue's repro: `(self early: nil) size` was "Integer does not understand
/// 'size'", though the method answers a String there. Its return type is
/// inferred, not declared, so neither answer is held against the caller.
#[test]
fn a_caller_is_not_checked_against_one_of_the_answers() {
    let class = |ret: &str, call: &str| {
        format!(
            "Object subclass: Repro\n  early: x :: Integer | Nil{ret} =>\n    \
             x isNil ifTrue: [^\"b\"]\n    3\n\n  use => (self early: nil) {call}\n"
        )
    };
    for call in ["size", "abs"] {
        assert_clean_diags(&diags_parse_ok_with_expect(&class("", call)), call);
    }
    // A declared union is checked, and so is a single inferred answer.
    let declared = diags_parse_ok_with_expect(&class(" -> Integer | String", "size"));
    assert!(
        declared.iter().any(|d| d.message.contains("size")),
        "{declared:?}"
    );
    let single = "Object subclass: Repro\n  one: b :: Boolean =>\n    b ifTrue: [^1]\n    3\n\n  \
                  use => (self one: true) size\n";
    assert_has_diags(
        &diags_parse_ok_with_expect(single),
        "both answers are Integer",
    );
}
