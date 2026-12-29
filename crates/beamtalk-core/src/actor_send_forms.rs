// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared recognizer for the sends that set up a message to the actor itself
//! (ADR 0172 §2 to §4): `(self after: ms) look`, `self watch: job then: #ended:reason:`,
//! `(self ask: agent then: #answered:) run: prompt`.
//!
//! **DDD Context:** shared leaf — depended on by `semantic_analysis` and by the
//! `beamtalk-codegen` crate; itself depends only on `ast`.
//!
//! There is no AST node for a form: `(self after: ms) look` parses as an ordinary
//! send of `look` to `self after: ms`, and the formatter, the unparser and every
//! query see just that. The type checker types it as a send to `self`
//! (`Actor >> after:` answers `Self`), and the message of `self ask: agent then: …`
//! as one to `agent`; this module tells it, the validator, code generation and
//! rename when those two sends are one message.
//!
//! The *shape* is decided here. Whether it is the form also depends on where it
//! stands: in an instance method of an `Actor` subclass. Anywhere else
//! `after:` and `ask:then:` are methods like any other.
//!
//! `self watch: job then: #ended:reason:` is an ordinary send of a method of
//! `Actor`. Its symbol names the message that comes, so the tools treat it as a
//! send of that name to `self` ([`message_named_to_self`]). So does the symbol of
//! `ask:then:`.

use crate::ast::{Expression, Literal, MessageSelector};
use crate::source_analysis::Span;
use ecow::EcoString;

/// The selector that says "later" (`Actor >> after:`).
pub const AFTER_SELECTOR: &str = "after:";

/// Tells an actor when another one has ended (`Actor >> watch:then:`).
pub const WATCH_SELECTOR: &str = "watch:then:";

/// Says that the answer comes later, to a method (`Actor >> ask:then:`), and the
/// same with more arguments for that method.
pub const ASK_SELECTORS: [&str; 2] = ["ask:then:", "ask:then:withArguments:"];

/// The position of the argument of `selector` that names a message for the
/// receiver itself, if there is one.
#[must_use]
pub fn message_name_argument(selector: &str) -> Option<usize> {
    match selector {
        "perform:"
        | "perform:withArguments:"
        | "perform:withArguments:timeout:"
        | "continueWith:"
        | "continueWith:withArguments:" => Some(0),
        WATCH_SELECTOR => Some(1),
        _ if ASK_SELECTORS.contains(&selector) => Some(1),
        _ => None,
    }
}

/// The message that `self watch: actor then: #ended:reason:` or
/// `self ask: actor then: #answered:` sets up: its name, and the span of the
/// symbol. `None` for any other send and for a computed name.
///
/// In an instance method of an actor the message goes to `self`. In any other
/// class these are methods like any other, so whoever knows the class decides, as
/// for [`delay_of_self_after`].
#[must_use]
pub fn message_named_to_self<'a>(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &'a [Expression],
) -> Option<(&'a EcoString, Span)> {
    let selector = selector.name();
    let selector = selector.as_str();
    if !receiver.is_self() || !(selector == WATCH_SELECTOR || ASK_SELECTORS.contains(&selector)) {
        return None;
    }
    match arguments
        .get(message_name_argument(selector)?)?
        .unwrap_parens()
    {
        Expression::Literal(Literal::Symbol(name), span) => Some((name, *span)),
        _ => None,
    }
}

/// Whether an actor can send itself `selector` later: not what the reference
/// answers or does without a message to the actor (`pid`, `class`, `kill`), and
/// not what belongs to the message being handled (`continueWith:`).
///
/// `later_send_refused_selectors.json` holds the refused ones. The runtime
/// refuses the same (`beamtalk_timer_tests`), also where the name is computed.
#[must_use]
pub fn can_be_sent_later(selector: &str) -> bool {
    !crate::ast::well_known::is_name_answered_by_compiler(selector)
        && !matches!(
            selector,
            AFTER_SELECTOR
                | "continueWith:"
                | "continueWith:withArguments:"
                | "deferReply"
                | "delegate"
                | "isAlive"
                | "isRegistered"
                | "isRemote"
                | "kill"
                | "monitor"
                | "onExit:"
                | "pid"
                | "registeredName"
                | WATCH_SELECTOR
        )
        && !ASK_SELECTORS.contains(&selector)
}

/// Whether an actor can ask another one for `selector`: what it can send itself
/// later, but no `stop`, which the sender carries out and waits for.
///
/// The same fixture holds the refused ones, and `beamtalk_pending_call_tests` is the
/// runtime half.
#[must_use]
pub fn can_be_asked_for(selector: &str) -> bool {
    can_be_sent_later(selector) && !matches!(selector, "stop" | "stopWith:" | "stopWith:timeout:")
}

/// The delay of `self after: ms`, when `expr` is that send: an ordinary (not
/// cast) send of `after:` to the literal `self`.
///
/// Callers pass the *receiver* of the message that is to be sent later. The
/// parentheses around it are looked through, because rename reads the tree as
/// it was written, before `ast::normalize` takes them out.
#[must_use]
pub fn delay_of_self_after(expr: &Expression) -> Option<&Expression> {
    match expr.unwrap_parens() {
        Expression::MessageSend {
            receiver,
            selector: MessageSelector::Keyword(parts),
            arguments,
            is_cast: false,
            ..
        } if receiver.is_self() && parts.len() == 1 && parts[0].keyword == AFTER_SELECTOR => {
            arguments.first()
        }
        _ => None,
    }
}

/// The parts of `self ask: actor then: answer withArguments: arguments`.
#[derive(Debug, Clone, Copy)]
pub struct Question<'a> {
    /// Who is asked.
    pub actor: &'a Expression,
    /// Names the method that gets the answer.
    pub answer: &'a Expression,
    /// The `withArguments:` list, if it is written.
    pub arguments: Option<&'a Expression>,
}

/// The parts of `expr` when it is `self ask: actor then: …`: an ordinary (not
/// cast) send to the literal `self`. Callers pass the *receiver* of the message
/// that is asked, as for [`delay_of_self_after`].
#[must_use]
pub fn question_of_self(expr: &Expression) -> Option<Question<'_>> {
    match expr.unwrap_parens() {
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            is_cast: false,
            ..
        } if receiver.is_self() && ASK_SELECTORS.contains(&selector.name().as_str()) => {
            Some(Question {
                actor: arguments.first()?,
                answer: arguments.get(1)?,
                arguments: arguments.get(2),
            })
        }
        _ => None,
    }
}

/// Whether `expr` is a message sent later or a question: a send whose receiver is
/// `self after: ms` ([`delay_of_self_after`]) or `self ask: actor then: …`
/// ([`question_of_self`]). A cast has the shape too; the validator refuses it.
#[must_use]
pub fn is_form(expr: &Expression) -> bool {
    matches!(expr, Expression::MessageSend { receiver, .. }
        if delay_of_self_after(receiver).is_some() || question_of_self(receiver).is_some())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_ok;

    fn holds(source: &str) -> bool {
        // Every reader sees the tree without operand parentheses.
        let mut module = parse_ok(source);
        crate::ast::normalize::peel_operand_parens(&mut module);
        is_form(&module.expressions[0].expression)
    }

    #[test]
    fn a_send_to_self_after_or_ask_is_a_form() {
        for source in [
            "(self after: 500) look",
            "(self after: 500) look: 1 at: 2",
            "(self after: 500) perform: name",
            "(self after: 500) + 1",
            "((self) after: (500)) look",
            "self after: 500 |> look",
            "(self after: 500) look!",
            "(self ask: agent then: #answered:) run: 1",
            "(self ask: self.agent then: name withArguments: #(1)) perform: other",
            "self ask: agent then: #answered: |> run: 1",
        ] {
            assert!(holds(source), "{source}");
        }
    }

    #[test]
    fn other_sends_are_not() {
        for source in [
            "self after: 500",
            "(worker after: 500) look",
            "(self.worker after: 500) look",
            "(self after: 500 do: [1]) look",
            "(self before: 500) look",
            "self look",
            "self ask: agent then: #answered:",
            "(worker ask: agent then: #answered:) run: 1",
            "(self ask: agent) run: 1",
        ] {
            assert!(!holds(source), "{source}");
        }
    }

    /// The runtime half is in `beamtalk_timer_tests`.
    #[test]
    fn the_refused_selectors_match_the_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_runtime/test/fixtures/later_send_refused_selectors.json",
        );
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).expect("fixture")).expect("JSON");
        for (key, expected) in [("refused", false), ("allowed", true)] {
            for name in fixture[key].as_array().expect(key) {
                let name = name.as_str().expect("a selector");
                assert_eq!(can_be_sent_later(name), expected, "{name}");
                if !expected {
                    assert!(!can_be_asked_for(name), "{name}");
                }
            }
        }
        for name in fixture["refused_only_for_questions"]
            .as_array()
            .expect("list")
        {
            let name = name.as_str().expect("a selector");
            assert!(can_be_sent_later(name) && !can_be_asked_for(name), "{name}");
        }
        assert!(can_be_asked_for("look") && can_be_asked_for("printString"));
    }
}
