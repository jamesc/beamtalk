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

/// The methods that `self watch: other then: #name` can name in [`watch_said`].
const WATCHER: &str = "Actor subclass: Watch\n  \
    ended: job :: Actor reason: reason :: ExitReason -> ExitReason => job isAlive. reason\n  \
    of: job :: Watch reason: reason :: ExitReason -> ExitReason => job isAlive. reason\n  \
    any: job reason: reason -> Object => job isAlive. reason\n  \
    text: job :: Actor reason: reason :: String -> String => job isAlive. reason\n  \
    one: job :: Actor -> Boolean => job isAlive\n  \
    go: other :: Watch or: maybe :: Watch | Nil any: any :: Dynamic -> Nil =>\n    ";

fn watch_said(send: &str) -> Vec<String> {
    analyse_diags(&format!("{WATCHER}{send}\n    nil\n"))
        .into_iter()
        .filter(|d| d.category != Some(DiagnosticCategory::Unused))
        .map(|d| d.message.to_string())
        .collect()
}

/// `self watch: job then: #ended:reason:` (ADR 0172 §3): the method is checked
/// for the actor that is watched and an `ExitReason`.
#[test]
fn the_method_of_a_watch_is_checked() {
    let of_watch = "Argument 1 of 'of:reason:' on Watch expects Watch, got Actor";
    for (send, expected) in [
        ("self watch: other then: #ended:reason:", vec![]),
        ("self watch: other then: #of:reason:", vec![]),
        ("self watch: other then: #any:reason:", vec![]),
        ("self watch: any then: #of:reason:", vec![]),
        ("name := #lok. self watch: other then: name", vec![]),
        (
            "actor :: Actor := other. self watch: actor then: #of:reason:",
            vec![of_watch],
        ),
        (
            "self watch: other then: #text:reason:",
            vec!["Argument 2 of 'text:reason:' on Watch expects String, got ExitReason"],
        ),
        (
            "self watch: other then: #one:",
            vec![
                "`one:` takes 1 argument, but the message comes with 2: the actor that ended \
                 and an ExitReason",
            ],
        ),
        // In a cascade too, wherever it stands.
        (
            "self isAlive; watch: other then: #text:reason:",
            vec!["Argument 2 of 'text:reason:' on Watch expects String, got ExitReason"],
        ),
        (
            "actor :: Actor := other. self watch: actor then: #of:reason:; isAlive",
            vec![of_watch],
        ),
        (
            "self watch: 3 then: #ended:reason:",
            vec!["Argument 1 of 'watch:then:' on Watch expects Actor, got Integer"],
        ),
        (
            "self watch: maybe then: #of:reason:",
            vec!["Argument 1 of 'watch:then:' on Watch expects Actor, got Watch | Nil"],
        ),
    ] {
        assert_eq!(watch_said(send), expected, "{send}");
    }
}

#[test]
fn an_unknown_method_of_a_watch_gets_the_hint_of_the_plain_send() {
    let plain = watch_said("self lok: other reason: any");
    assert_eq!(plain.len(), 1, "{plain:?}");
    assert_eq!(watch_said("self watch: other then: #lok:reason:"), plain);
}

/// In any other class `watch:then:` is a method like any other.
#[test]
fn a_watch_in_another_class_is_not_checked() {
    let source = "Object subclass: Zoo\n  \
        watch: x then: y => {x, y}\n  \
        one: x => x\n  \
        go => self watch: 3 then: #one:\n";
    assert_eq!(messages(source), Vec::<String>::new());
}

/// An agent with `run:`, and an actor that asks it. `self ask: agent then: …` stands
/// for `agent` (ADR 0172 §4).
const ASKER: &str = "typed Actor subclass: Agent\n  \
    run: x :: Integer -> String => x printString\n  \
    look -> Nil => nil\n\n\
    typed Actor subclass: Asker\n  \
    text: a :: Result(String, Exception) -> Nil => a isOk. nil\n  \
    number: a :: Result(Integer, Exception) -> Nil => a isOk. nil\n  \
    raw: a :: String -> Nil => a size. nil\n  \
    any: a :: Object -> Nil => a isNil. nil\n  \
    text: a :: Result(String, Exception) for: x :: Integer -> Nil => a isOk. x isZero. nil\n  \
    none -> Nil => nil\n  \
    go: agent :: Agent or: maybe :: Agent | Nil any: any :: Dynamic list: list :: List -> Nil =>\n    ";

fn ask_said(send: &str) -> Vec<String> {
    messages(&format!("{ASKER}{send}\n    nil\n"))
}

#[test]
fn the_message_of_a_question_gets_the_diagnostic_of_the_plain_send() {
    for wrong in ["lok", "run: \"a\"", "run: 1 too: 2", "run"] {
        let plain = ask_said(&format!("agent {wrong}"));
        assert_eq!(plain.len(), 1, "{wrong}: {plain:?}");
        assert_eq!(
            ask_said(&format!("(self ask: agent then: #any:) {wrong}")),
            plain,
            "{wrong}"
        );
    }
}

#[test]
fn the_answer_method_is_checked() {
    for (send, expected) in [
        ("(self ask: agent then: #text:) run: 1", vec![]),
        ("(self ask: agent then: #any:) run: 1", vec![]),
        ("(self ask: any then: #number:) run: 1", vec![]),
        (
            "(self ask: agent then: #any:) perform: #run: withArguments: #(1)",
            vec![],
        ),
        ("name := #lok. (self ask: agent then: name) run: 1", vec![]),
        (
            "(self ask: agent then: #text:for: withArguments: #(1)) run: 1",
            vec![],
        ),
        (
            "(self ask: agent then: #text:for: withArguments: list) run: 1",
            vec![],
        ),
        (
            "(self ask: agent then: #number:) run: 1",
            vec![
                "Argument 1 of 'number:' on Asker expects Result(Integer, Exception), got \
                 Result(String, Exception)",
            ],
        ),
        (
            "(self ask: any then: #raw:) run: 1",
            vec!["Argument 1 of 'raw:' on Asker expects String, got Result(Dynamic, Exception)"],
        ),
        (
            "(self ask: agent then: #none) run: 1",
            vec!["`none` takes 0 arguments, but the message comes with 1: the answer, a Result"],
        ),
        (
            "(self ask: agent then: #text:for:) run: 1",
            vec![
                "`text:for:` takes 2 arguments, but the message comes with 1: the answer, a Result",
            ],
        ),
        (
            "(self ask: agent then: #text:for: withArguments: #(\"a\")) run: 1",
            vec!["Argument 2 of 'text:for:' on Asker expects Integer, got String"],
        ),
        (
            "(self ask: maybe then: #text:) run: 1",
            vec!["Argument 1 of 'ask:then:' on Asker expects Actor, got Agent | Nil"],
        ),
        (
            "(self ask: 3 then: #any:) run: 1",
            vec!["Argument 1 of 'ask:then:' on Asker expects Actor, got Integer"],
        ),
    ] {
        assert_eq!(ask_said(send), expected, "{send}");
    }
}

/// The method that the hint names takes as many arguments as come.
#[test]
fn the_hint_about_an_answer_method_names_one_that_fits() {
    for (send, example) in [
        ("(self ask: agent then: #text:for:) run: 1", "`#answered:`"),
        (
            "(self ask: agent then: #text: withArguments: #(1)) run: 1",
            "`#answered:for:`",
        ),
    ] {
        let hints = analyse_diags(&format!("{ASKER}{send}\n    nil\n"))
            .into_iter()
            .filter_map(|d| d.hint)
            .collect::<Vec<_>>();
        assert!(
            hints.iter().any(|hint| hint.contains(example)),
            "{send}: {hints:?}"
        );
    }
}

#[test]
fn an_unknown_answer_method_gets_the_hint_of_the_plain_send() {
    let plain = ask_said("self lok: any");
    assert_eq!(plain.len(), 1, "{plain:?}");
    assert_eq!(ask_said("(self ask: agent then: #lok:) run: 1"), plain);
}

#[test]
fn a_question_answers_a_pending_call() {
    assert_eq!(
        ask_said("n :: Integer := (self ask: agent then: #text:) run: 1. n isZero"),
        ["Type mismatch: declared as Integer, got PendingCall"]
    );
}
