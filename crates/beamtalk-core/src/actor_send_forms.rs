// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared recognizer for the sends that say *how* an actor's message is sent
//! (ADR 0172 §2): `(self after: ms) look`.
//!
//! **DDD Context:** shared leaf — depended on by `semantic_analysis` and by the
//! `beamtalk-codegen` crate; itself depends only on `ast`.
//!
//! There is no AST node for the form: it parses as an ordinary send of `look`
//! to `self after: ms`, and the formatter, the unparser and every query see
//! just that. The type checker types it as a send to `self`
//! (`Actor >> after:` answers `Self`); this module tells it, the validator,
//! code generation and rename when those two sends are one message.
//!
//! The *shape* is decided here. Whether it is the form also depends on where it
//! stands: in an instance method of an `Actor` subclass. Anywhere else
//! `after:` is a method like any other.

use crate::ast::{Expression, MessageSelector};

/// The selector that says "later" (`Actor >> after:`).
pub const AFTER_SELECTOR: &str = "after:";

/// Whether the first argument of `selector` is the name of a message for the
/// receiver itself.
#[must_use]
pub fn takes_a_message_name(selector: &str) -> bool {
    matches!(
        selector,
        "perform:"
            | "perform:withArguments:"
            | "perform:withArguments:timeout:"
            | "continueWith:"
            | "continueWith:withArguments:"
    )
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
        )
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

/// Whether `expr` is a message sent later: a send whose receiver is
/// `self after: ms` ([`delay_of_self_after`]). A cast has the shape too; the
/// validator refuses it.
#[must_use]
pub fn is_later_send(expr: &Expression) -> bool {
    matches!(expr, Expression::MessageSend { receiver, .. }
        if delay_of_self_after(receiver).is_some())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_ok;

    fn holds(source: &str) -> bool {
        // Every reader sees the tree without operand parentheses.
        let mut module = parse_ok(source);
        crate::ast::normalize::peel_operand_parens(&mut module);
        is_later_send(&module.expressions[0].expression)
    }

    #[test]
    fn a_send_to_self_after_is_a_later_send() {
        for source in [
            "(self after: 500) look",
            "(self after: 500) look: 1 at: 2",
            "(self after: 500) perform: name",
            "(self after: 500) + 1",
            "((self) after: (500)) look",
            "self after: 500 |> look",
            "(self after: 500) look!",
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
            }
        }
    }
}
