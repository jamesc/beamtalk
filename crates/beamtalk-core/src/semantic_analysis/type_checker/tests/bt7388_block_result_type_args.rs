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
fn bt7388_other_generic_block_results_keep_their_type() {
    for (class, args, body) in [
        (
            "Result",
            ", Error",
            "(Result ok: 1) andThen: [:i | Result ok: i printString]",
        ),
        (
            "Arbitrary",
            "",
            "Arbitrary integer bind: [:i | Arbitrary constant: i printString]",
        ),
    ] {
        assert_eq!(
            mismatches(&format!("{class}(String{args})"), body),
            Vec::<String>::new(),
            "{body}"
        );
        let wrong = mismatches(&format!("{class}(Integer{args})"), body);
        assert_eq!(wrong.len(), 1, "{body}: {wrong:?}");
        assert!(
            wrong[0].contains(&format!("{class}(String")),
            "{body}: {wrong:?}"
        );
    }
}

/// `Block(Integer, List(List(R)))`: the variable is bound two levels down.
#[test]
fn bt7388_a_nested_generic_block_result_keeps_its_type() {
    let run = |declared: &str| {
        let source = format!(
            "\ntyped Value subclass: Bt7388Nested\n  \
             nest: block :: Block(Integer, List(List(R))) -> List(R) => (block value: 1) first\n  \
             run -> List({declared}) => self nest: [:i | #(#(i printString))]\n"
        );
        diags_parse_ok(&source)
            .iter()
            .filter(|d| d.message.contains("'run'") && d.message.contains("but body returns"))
            .count()
    };
    assert_eq!(run("String"), 0);
    assert_eq!(run("Integer"), 1);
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
