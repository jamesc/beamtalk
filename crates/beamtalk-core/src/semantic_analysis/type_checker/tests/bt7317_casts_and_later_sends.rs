// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A cast, and a message sent later, are checked like the plain send
//! (ADR 0172 §2 and §5).

use super::common::*;
use crate::source_analysis::Severity;

/// The class around each send, whose last method is `go`.
fn in_actor(send: &str) -> String {
    format!(
        "typed Actor subclass: Watch\n  \
         look -> Integer => 1\n  \
         add: x :: Integer to: y :: Integer -> Integer => x + y\n  \
         go: other :: Watch or: maybe :: Watch | Nil pid: pid :: Pid any: any :: Dynamic -> Nil =>\n    \
         {send}\n    nil\n"
    )
}

/// What is said, without where, and without the parameters `send` leaves unused.
fn said(send: &str) -> Vec<(Severity, String, Option<String>, Option<DiagnosticCategory>)> {
    analyse_diags(&in_actor(send))
        .into_iter()
        .filter(|d| d.category != Some(DiagnosticCategory::Unused))
        .map(|d| {
            (
                d.severity,
                d.message.to_string(),
                d.hint.map(|hint| hint.to_string()),
                d.category,
            )
        })
        .collect()
}

const WRONG: [&str; 5] = [
    "RECEIVER lok",
    "RECEIVER add: 1",
    "RECEIVER add: 1 too: 2",
    "RECEIVER add: \"a\" to: 2",
    "RECEIVER add: 1 to: #two",
];

#[test]
fn a_wrong_cast_gets_the_diagnostic_of_the_plain_send() {
    for wrong in WRONG {
        for receiver in ["self", "other", "maybe"] {
            let send = wrong.replace("RECEIVER", receiver);
            let plain = said(&send);
            // The argument types of a union receiver aren't checked, with or without `!`.
            let a_type = wrong.contains("\"a\"") || wrong.contains("#two");
            assert_eq!(plain.is_empty(), receiver == "maybe" && a_type, "{send}");
            assert_eq!(said(&format!("{send}!")), plain, "{send}!");
        }
    }
}

#[test]
fn a_wrong_later_send_gets_the_diagnostic_of_the_plain_send() {
    for wrong in WRONG {
        let plain = said(&wrong.replace("RECEIVER", "self"));
        assert!(!plain.is_empty(), "{wrong}");
        let later = wrong.replace("RECEIVER", "(self after: 500)");
        assert_eq!(said(&later), plain, "{later}");
        let piped = wrong.replace("RECEIVER", "self after: 500 |>");
        assert_eq!(said(&piped), plain, "{piped}");
    }
}

#[test]
fn a_right_one_is_silent() {
    for right in [
        "other look!",
        "self add: 1 to: 2!",
        "(self after: 500) look",
        "(self after: 500) add: 1 to: 2",
    ] {
        assert_eq!(said(right), vec![], "{right}");
    }
}

#[test]
fn a_cast_to_an_unknown_type_is_silent() {
    assert_eq!(said("any lok!"), vec![]);
}

#[test]
fn a_cast_to_a_pid_gets_a_hint_of_its_own() {
    // Also for what `Pid` understands: no cast has an effect there.
    for send in ["pid look!", "pid send: 1!", "pid perform: #look!"] {
        let said = said(send);
        assert_eq!(said.len(), 1, "{send}: {said:?}");
        assert_eq!(said[0].0, Severity::Hint);
        assert!(said[0].1.contains("a Pid is not an actor reference"));
    }
    assert_eq!(said("pid send: 1"), vec![]);
}

#[test]
fn a_later_send_answers_a_timer() {
    let source = "typed Actor subclass: Watch\n  \
         look -> Integer => 1\n  \
         start -> Timer => (self after: 500) look\n  \
         wrong -> Integer => (self after: 500) look\n";
    let messages = messages(source);
    assert_eq!(messages.len(), 1, "{messages:?}");
    assert!(messages[0].contains("Timer"), "{messages:?}");
}

/// `perform:` and its like with a literal name (ADR 0172 §2).
#[test]
fn an_unknown_literal_name_gets_the_hint_of_the_plain_send() {
    let plain = said("self lok");
    assert_eq!(plain.len(), 1);
    for send in [
        "self perform: #lok",
        "other perform: #lok",
        "other perform: #lok!",
        "other perform: #lok withArguments: #()",
        "other perform: #lok withArguments: #() timeout: 5",
        "self continueWith: #lok",
        "self continueWith: #lok withArguments: #()",
        "(self after: 500) perform: #lok",
    ] {
        assert_eq!(said(send), plain, "{send}");
    }
}

#[test]
fn a_name_that_is_known_or_computed_is_silent() {
    for send in [
        "self perform: #look",
        "other perform: #add:to: withArguments: #(1, 2)",
        "self continueWith: #look",
        "any perform: #lok",
        "other class class perform: #lok",
        "name := #look. other perform: name",
    ] {
        assert_eq!(said(send), vec![], "{send}");
    }
}
