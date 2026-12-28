// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A raw message to an actor that never sees it (ADR 0172 § 6).
//!
//! **DDD Context:** Semantic Analysis
//!
//! Only a `Server`'s `handleInfo:` receives a plain message. A plain `Actor`
//! drops it without a word, and so does a `Server` without a `handleInfo:` of its
//! own ([`super::pending_call_validators::sees_no_raw_message`]).
//!
//! **What warns**, where the actor that would get the message is one of those:
//!
//! 1. `anActor pid send: x`, when the type of `anActor` is known, in any method;
//! 2. `Timer send: x to: self after: ms`, or `every:`, in an instance method;
//! 3. `anActor monitor` in an instance method: the notice comes to `self`.
//!
//! A `Server` that has a `handleInfo:`, or a known subclass with one, may use all
//! three.
//!
//! **What it can't see.** A `Pid` in a slot or variable, a receiver of unknown
//! type, and one typed as `Actor`, which may be a `Server`.
//!
//! **Category.** [`DiagnosticCategory::RawMessageUnseen`], configurable under
//! `[diagnostics]` as `raw-message-unseen`. `@expect all` acknowledges it.

use crate::ast::{Expression, Module};
use crate::ast_walker::{SendRef, methods, walk_sends};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::type_checker::TypeMap;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

use super::pending_call_validators::sees_no_raw_message;
use super::sendability_validators::{is_timer_receiver, receiver_actor_class};

/// Runs the check over every method in `module`: those declared in a class body
/// and standalone `Foo >> bar => ...` definitions.
pub(crate) fn check_raw_messages(
    module: &Module,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (class_name, method, class_side) in methods(module) {
        // A class method runs in its caller, which may see it.
        let own = (!class_side)
            .then(|| sees_no_raw_message(class_name, module, hierarchy))
            .flatten();
        for stmt in &method.body {
            walk_sends(&stmt.expression, &mut |send| {
                let found = to_a_pid(&send, module, hierarchy, type_map).or_else(|| {
                    let reason = own.as_ref()?.reason(class_name);
                    to_itself(&send, hierarchy, type_map, &reason)
                });
                if let Some((message, hint)) = found {
                    diagnostics.push(
                        Diagnostic::warning(message, send.span)
                            .with_hint(hint)
                            .with_category(DiagnosticCategory::RawMessageUnseen),
                    );
                }
            });
        }
    }
}

/// `anActor pid send: x`.
fn to_a_pid(
    send: &SendRef<'_>,
    module: &Module,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
) -> Option<(String, &'static str)> {
    let Expression::MessageSend {
        receiver, selector, ..
    } = send.receiver
    else {
        return None;
    };
    if send.selector.name() != "send:" || selector.name() != "pid" {
        return None;
    }
    let class_name = receiver_actor_class(receiver, type_map)?;
    let unseen = sees_no_raw_message(&class_name, module, hierarchy)?;
    Some((
        format!(
            "{}, so it never sees this message",
            unseen.reason(&class_name)
        ),
        "Send a message that it has a method for: `anActor news: x!`",
    ))
}

/// `Timer send: x to: self after: ms` and `anActor monitor`, whose message comes
/// to the actor that sends them.
fn to_itself(
    send: &SendRef<'_>,
    hierarchy: &ClassHierarchy,
    type_map: &TypeMap,
    reason: &str,
) -> Option<(String, &'static str)> {
    match send.selector.name().as_str() {
        "send:to:after:" | "send:to:every:"
            if is_timer_receiver(send.receiver, hierarchy) && send.arguments.get(1)?.is_self() =>
        {
            Some((
                format!("{reason}, so it never sees this message"),
                "Send a message to a method: `(self after: 500) look`",
            ))
        }
        "monitor" => {
            let class_name = receiver_actor_class(send.receiver, type_map)?;
            hierarchy.is_actor_subclass(&class_name).then(|| {
                (
                    format!("{reason}, so it never sees that the other actor ended"),
                    "Name a method that is told: `self watch: job then: #ended:reason:`",
                )
            })
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::analyse;
    use crate::test_helpers::test_support::parse_ok;

    /// The findings in `go: other` of a class with that head, `Plain`, `Silent`
    /// and `Hears` being an `Actor` and two `Server`s.
    fn findings(head: &str, body: &str) -> Vec<Diagnostic> {
        let src = format!(
            "Actor subclass: Plain\n\n\
             Server subclass: Silent\n\n\
             Server subclass: Hears\n  handleInfo: msg => nil\n\n\
             {head}\n  \
             go: p :: Plain s: s :: Silent h: h :: Hears a: a :: Actor any: any => {body}\n"
        );
        analyse(&parse_ok(&src))
            .diagnostics
            .iter()
            .filter(|d| d.category == Some(DiagnosticCategory::RawMessageUnseen))
            .cloned()
            .collect()
    }

    const PLAIN: &str = "Actor subclass: Mine";
    const HEARS: &str = "Server subclass: Mine\n  handleInfo: msg => nil\n";

    #[test]
    fn a_raw_message_to_an_actor_that_never_sees_it_warns() {
        for (body, class) in [
            ("p pid send: 1", "`Plain` is not a Server"),
            ("s pid send: 1", "`Silent` has no `handleInfo:`"),
            ("[p pid send: 1] value", "`Plain` is not a Server"),
        ] {
            for head in ["Object subclass: Mine", PLAIN, HEARS] {
                let found = findings(head, body);
                assert_eq!(found.len(), 1, "{head} {body}: {found:?}");
                assert_eq!(
                    found[0].message.as_str(),
                    format!("{class}, so it never sees this message")
                );
            }
        }
    }

    /// A class method runs in its caller: what it sends to another actor is lost
    /// all the same, and what it sends to `self` isn't an actor's own message.
    #[test]
    fn a_class_method_warns_about_another_actor_only() {
        for (body, count) in [("p pid send: 1", 1), ("h pid send: 1", 0), ("p monitor", 0)] {
            let method = format!("class poke: p :: Plain h: h :: Hears => {body}");
            for head in [
                format!("{PLAIN}\n  {method}\n"),
                format!(
                    "{PLAIN}\n\nMine {}\n\nObject subclass: Next",
                    method.replacen("class", "class >>", 1)
                ),
            ] {
                let found = findings(&head, "1");
                assert_eq!(found.len(), count, "{head}: {found:?}");
            }
        }
    }

    /// It also runs in a `Server` that has a `handleInfo:`.
    #[test]
    fn a_method_of_actor_itself_is_silent() {
        for body in ["job monitor", "Timer send: 1 to: self after: 5"] {
            let method = format!("Actor >> follow: job :: Actor => {body}");
            let found = findings(&format!("{method}\n\nObject subclass: Mine"), "1");
            assert!(found.is_empty(), "{body}: {found:?}");
        }
    }

    #[test]
    fn a_subclass_that_has_a_handler_may_see_it() {
        let head = "Silent subclass: Loud\n  handleInfo: msg => nil\n\nObject subclass: Mine";
        assert!(findings(head, "s pid send: 1").is_empty());
        assert_eq!(findings(head, "p pid send: 1").len(), 1);
    }

    #[test]
    fn what_may_see_it_is_silent() {
        for body in [
            "h pid send: 1",
            "a pid send: 1",
            "any pid send: 1",
            "p look: 1",
        ] {
            let found = findings(PLAIN, body);
            assert!(found.is_empty(), "{body}: {found:?}");
        }
    }

    #[test]
    fn a_raw_timer_or_monitor_of_its_own_warns_in_an_actor() {
        for body in [
            "Timer send: 1 to: self after: 5",
            "Timer send: 1 to: self every: 5",
            "p monitor",
            "a monitor",
        ] {
            for head in [PLAIN, "Server subclass: Mine"] {
                let found = findings(head, body);
                assert_eq!(found.len(), 1, "{head} {body}: {found:?}");
            }
            for head in [
                HEARS,
                "abstract Server subclass: Mine",
                "Object subclass: Mine",
            ] {
                let found = findings(head, body);
                assert!(found.is_empty(), "{head} {body}: {found:?}");
            }
        }
    }

    #[test]
    fn another_target_or_receiver_is_silent() {
        for body in [
            "Timer send: 1 to: h after: 5",
            "any monitor",
            "any send: 1 to: self after: 5",
        ] {
            let found = findings(PLAIN, body);
            assert!(found.is_empty(), "{body}: {found:?}");
        }
    }
}
