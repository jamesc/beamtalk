// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7388: a type variable inside a block's declared result is bound from the block.
//!
//! `flatMap: block :: Block(E, List(R)) -> List(R)`: a block that answers a
//! `List(String)` makes the answer a `List(String)`, as `collect:` does for a
//! `Block(E, R)`. A result without type arguments, or of another class, says nothing.

use super::common::*;

/// The return-type mismatches of a method that is declared `-> declared` and answers `body`.
fn mismatches(declared: &str, body: &str) -> Vec<String> {
    let source = format!("\ntyped Value subclass: Bt7388\n  run -> {declared} => {body}\n");
    diags_parse_ok(&source)
        .iter()
        .filter(|d| d.message.contains("but body returns"))
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn bt7388_flat_map_keeps_the_element_type() {
    for receiver in ["#(1, 2)", "(1 to: 2)", "#[1, 2]"] {
        let body = format!("{receiver} flatMap: [:i | #(i printString)]");
        assert_eq!(
            mismatches("List(String)", &body),
            Vec::<String>::new(),
            "{body}"
        );
        let wrong = mismatches("List(Integer)", &body);
        assert_eq!(wrong.len(), 1, "{body}: {wrong:?}");
        assert!(wrong[0].contains("List(String)"), "{body}: {wrong:?}");
    }
}

#[test]
fn bt7388_result_and_then_takes_the_type_of_the_block() {
    let body = "(Result ok: 1) andThen: [:i | Result ok: i printString]";
    assert_eq!(
        mismatches("Result(String, Error)", body),
        Vec::<String>::new()
    );
}

/// An empty list has no element type, and one arm of two says nothing about the other.
#[test]
fn bt7388_a_result_without_type_arguments_is_not_an_error() {
    for body in [
        "#(1, 2) flatMap: [:i | #()]",
        "#(1, 2) flatMap: [:i | i > 1 ifTrue: [#(i printString)] ifFalse: [#()]]",
    ] {
        assert_eq!(
            mismatches("List(Integer)", body),
            Vec::<String>::new(),
            "{body}"
        );
    }
}
