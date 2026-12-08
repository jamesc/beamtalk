// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5890: a protocol named like a stdlib protocol is rejected when typed
//! inline at the REPL, alone or together with a class in one input.

use super::*;

/// The `message` of every diagnostic in an error response.
fn diagnostic_messages(response: &Term) -> Vec<String> {
    let Term::Map(map) = response else {
        return Vec::new();
    };
    let Some(Term::List(list)) = map_get(map, "diagnostics") else {
        return Vec::new();
    };
    list.elements
        .iter()
        .filter_map(|d| match d {
            Term::Map(m) => match map_get(m, "message") {
                Some(Term::Binary(b)) => String::from_utf8(b.bytes.clone()).ok(),
                _ => None,
            },
            _ => None,
        })
        .collect()
}

fn rejected_messages(source: &str) -> Vec<String> {
    let response = handle_compile_expression(&compile_expression_request(source));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("error"),
        "{source:?} must be rejected: {response:?}"
    );
    diagnostic_messages(&response)
}

#[test]
fn inline_reserved_protocol_is_rejected() {
    let messages = rejected_messages("Protocol define: Printable\n  asString -> String");
    assert!(
        messages
            .iter()
            .any(|m| m == "`Printable` is a stdlib protocol; rename your protocol"),
        "{messages:?}"
    );
}

#[test]
fn inline_reserved_protocol_with_a_class_is_never_registered() {
    // A class and a protocol cannot share an input at all (one top-level
    // definition per file), so the protocol never reaches the class path.
    let messages = rejected_messages(
        "Protocol define: Printable\n  asString -> String\n\nObject subclass: ReservedHolder\n",
    );
    assert!(!messages.is_empty(), "{messages:?}");
}

#[test]
fn inline_unreserved_protocol_is_accepted() {
    let response = handle_compile_expression(&compile_expression_request(
        "Protocol define: ReservedFine\n  asString -> String",
    ));
    assert_eq!(
        response_status(&response).as_deref(),
        Some("ok"),
        "resp: {response:?}"
    );
}
