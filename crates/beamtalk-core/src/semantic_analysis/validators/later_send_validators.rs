// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `(self after: ms) look` and `(self ask: agent then: #answered:) run: prompt`
//! written in a way that sends nothing, or with what can't be sent (ADR 0172 §2).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The two sends are compiled as one message, so there is nothing that
//! `self after: ms` alone could answer, nor `self ask: agent then: #answered:`. In an
//! instance method of an actor these are errors:
//!
//! 1. the first part without a message, also in a variable, as an argument or in a
//!    cascade;
//! 2. a `!` after the message: sent later, it has no answer already, and a question
//!    without an answer is none;
//! 3. a message that never goes through the mailbox (`pid`, `isAlive`, `class`),
//!    or that belongs to the message being handled (`continueWith:`,
//!    `deferReply`), also by `perform: #pid`. `stop` can be sent later, but not asked
//!    for;
//! 4. `self ask: self then: …`: an actor can't ask itself;
//! 5. a question by `perform:withArguments:timeout:`: it has no time limit.
//!
//! `self watch: job then: #ended:reason:!` is an error too: the runtime takes a
//! watch from the actor itself only, not by a message (ADR 0172 §3).
//!
//! Anywhere else these are methods like any other. The runtime refuses the last three
//! kinds too, where the name is computed or the actor is in a variable
//! (`beamtalk_timer:later/4`, `beamtalk_pending_call:ask/6`).

use crate::actor_send_forms::{
    AFTER_SELECTOR, ASK_SELECTORS, WATCH_SELECTOR, can_be_asked_for, can_be_sent_later,
    delay_of_self_after, question_of_self,
};
use crate::ast::{Expression, Literal, MethodDefinition, Module};
use crate::ast_walker::{instance_methods, walk_expression};
use crate::semantic_analysis::ClassHierarchy;
use crate::source_analysis::{Diagnostic, Span};

/// Runs the check over every instance method of an actor in `module`: those
/// declared in a class body and standalone `Foo >> bar => ...` definitions.
pub(crate) fn check_later_sends(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (class_name, method) in instance_methods(module) {
        if hierarchy.is_actor_subclass(class_name) {
            check_method(method, diagnostics);
        }
    }
}

/// Which form the receiver of a message is the first part of.
#[derive(Clone, Copy, PartialEq)]
enum Form {
    Later,
    Question,
}

impl Form {
    fn of(receiver: &Expression) -> Option<Self> {
        if delay_of_self_after(receiver).is_some() {
            Some(Self::Later)
        } else if question_of_self(receiver).is_some() {
            Some(Self::Question)
        } else {
            None
        }
    }

    /// The form that a send of `selector` to `self` starts.
    fn started_by(selector: &str) -> Option<Self> {
        if selector == AFTER_SELECTOR {
            Some(Self::Later)
        } else if ASK_SELECTORS.contains(&selector) {
            Some(Self::Question)
        } else {
            None
        }
    }

    const fn name(self) -> &'static str {
        match self {
            Self::Later => "self after:",
            Self::Question => "self ask:then:",
        }
    }

    fn alone(self, span: Span) -> Diagnostic {
        Diagnostic::error(format!("`{}` alone sends nothing", self.name()), span).with_hint(
            match self {
                Self::Later => "Send a message to it: `(self after: 500) look`",
                Self::Question => {
                    "Send a message to it: `(self ask: agent then: #answered:) run: prompt`"
                }
            },
        )
    }

    fn cascade(self, span: Span) -> Diagnostic {
        Diagnostic::error(
            format!("`{}` takes one message, not a cascade", self.name()),
            span,
        )
        .with_hint(match self {
            Self::Later => "Write `(self after: …)` again for each message",
            Self::Question => "Write `(self ask: … then: …)` again for each message",
        })
    }

    fn cast(self, span: Span) -> Diagnostic {
        match self {
            Self::Later => Diagnostic::error(
                "A message sent later has no answer already, so it takes no `!`",
                span,
            )
            .with_hint("Remove the `!`"),
            Self::Question => Diagnostic::error(
                "A message with `!` has no answer, so there is nothing to wait for",
                span,
            )
            .with_hint("Remove the `!`, or send it to the actor itself"),
        }
    }

    fn refused(self, sent: &str, span: Span) -> Option<Diagnostic> {
        match self {
            Self::Later if !can_be_sent_later(sent) => Some(
                Diagnostic::error(
                    format!(
                        "`{sent}` is not sent as a message to the actor, so it can't be sent later"
                    ),
                    span,
                )
                .with_hint("Send a message whose method does it"),
            ),
            Self::Question if !can_be_asked_for(sent) => Some(
                Diagnostic::error(
                    format!(
                        "`{sent}` is not answered by a message to the actor, so it can't be asked \
                         for"
                    ),
                    span,
                )
                .with_hint("Use an ordinary send"),
            ),
            _ => None,
        }
    }
}

fn check_method(method: &MethodDefinition, diagnostics: &mut Vec<Diagnostic>) {
    // The first parts of a form that have their message, or an error already.
    // The walk is pre-order, so a send is seen before its receiver.
    let mut done: Vec<Span> = Vec::new();
    for stmt in &method.body {
        walk_expression(&stmt.expression, &mut |expr| match expr {
            Expression::Cascade { receiver, .. } => {
                if let Expression::MessageSend { receiver, span, .. } = receiver.as_ref()
                    && let Some(form) = Form::of(receiver)
                {
                    done.push(*span);
                    done.push(receiver.span());
                    diagnostics.push(form.cascade(expr.span()));
                }
            }
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast,
                span,
            } if !done.contains(span) => {
                let named = selector.name();
                if let Some(form) = Form::of(receiver) {
                    done.push(receiver.span());
                    if *is_cast {
                        diagnostics.push(form.cast(*span));
                    }
                    let sent = match arguments.first() {
                        Some(Expression::Literal(Literal::Symbol(name), _))
                            if named.starts_with("perform:") =>
                        {
                            name
                        }
                        _ => &named,
                    };
                    diagnostics.extend(form.refused(sent, *span));
                    if form == Form::Question && named == "perform:withArguments:timeout:" {
                        diagnostics.push(
                            Diagnostic::error(
                                "A question has no time limit of its own, so `timeout:` would do \
                                 nothing",
                                *span,
                            )
                            .with_hint(
                                "Use `perform:withArguments:`, and `(self after: ms) tooSlow` for \
                                 the limit",
                            ),
                        );
                    }
                    if question_of_self(receiver).is_some_and(|question| question.actor.is_self()) {
                        diagnostics.push(
                            Diagnostic::error("An actor can't ask itself", *span).with_hint(
                                "Use an ordinary send, or `self continueWith:` for a next step",
                            ),
                        );
                    }
                } else if !receiver.is_self() {
                    // Another object's method of that name.
                } else if let Some(form) = Form::started_by(&named) {
                    diagnostics.push(form.alone(*span));
                } else if *is_cast && named == WATCH_SELECTOR {
                    diagnostics.push(
                        Diagnostic::error(
                            "`self watch:then:` sets up the watch at once, so it takes no `!`",
                            *span,
                        )
                        .with_hint("Remove the `!`"),
                    );
                }
            }
            _ => {}
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::test_helpers::parse_and_build;

    fn errors_in(superclass: &str, body: &str) -> Vec<String> {
        let source = format!("{superclass} subclass: Watch\n  look => 1\n  go: other => {body}\n");
        let (mut module, hierarchy) = parse_and_build(&source);
        // As every analysis sees it.
        crate::ast::normalize::peel_operand_parens(&mut module);
        let mut diagnostics = Vec::new();
        check_later_sends(&module, &hierarchy, &mut diagnostics);
        diagnostics.iter().map(|d| d.message.to_string()).collect()
    }

    #[test]
    fn the_form_is_silent() {
        for body in [
            "(self after: 5) look",
            "self after: 5 |> look",
            "self.next := (self after: 5) look: 1 at: 2",
            "[(self after: 5) look] value",
            "(self after: 5) perform: #look",
            "(self after: 5) perform: other",
            "(self after: 5) stop",
            "other later: ((self after: 5) look)",
            "(self after: (other next: ((self after: 5) look))) look",
            "(self ask: other then: #look:) run",
            "self ask: other then: #look: |> run: 1",
            "self.next := (self ask: other then: #look: withArguments: #(1)) perform: #run",
            "(self ask: ((self ask: other then: #look:) next) then: #look:) run",
        ] {
            assert_eq!(errors_in("Actor", body), Vec::<String>::new(), "{body}");
        }
    }

    #[test]
    fn a_question_that_sends_nothing_or_what_has_no_answer_is_an_error() {
        let alone = "`self ask:then:` alone sends nothing";
        for (body, expected) in [
            ("self ask: other then: #look:", alone),
            ("q := self ask: other then: #look:. q run", alone),
            ("self ask: other then: #look: withArguments: #(1)", alone),
            (
                "(self ask: other then: #look:) run; walk",
                "`self ask:then:` takes one message, not a cascade",
            ),
            (
                "(self ask: other then: #look:) run!",
                "A message with `!` has no answer, so there is nothing to wait for",
            ),
            (
                "(self ask: other then: #look:) stop",
                "`stop` is not answered by a message to the actor, so it can't be asked for",
            ),
            (
                "(self ask: other then: #look:) perform: #pid",
                "`pid` is not answered by a message to the actor, so it can't be asked for",
            ),
            (
                "(self ask: other then: #look:) perform: other withArguments: #() timeout: 5",
                "A question has no time limit of its own, so `timeout:` would do nothing",
            ),
            (
                "(self ask: self then: #look:) run",
                "An actor can't ask itself",
            ),
        ] {
            assert_eq!(errors_in("Actor", body), [expected], "{body}");
            assert_eq!(errors_in("Object", body), Vec::<String>::new(), "{body}");
        }
    }

    #[test]
    fn after_alone_is_an_error() {
        for body in [
            "self after: 5",
            "(self after: 5)",
            "t := self after: 5. t look",
            "other take: (self after: 5)",
            "self after: 5; look",
            "self after: 5!",
            "[self after: 5] value",
            "(self after: (self after: 5)) look",
        ] {
            assert_eq!(
                errors_in("Actor", body),
                ["`self after:` alone sends nothing"],
                "{body}"
            );
        }
    }

    #[test]
    fn a_cascade_on_the_form_is_one_error() {
        assert_eq!(
            errors_in("Actor", "(self after: 5) look; look; look"),
            ["`self after:` takes one message, not a cascade"]
        );
    }

    #[test]
    fn a_cast_of_the_form_is_an_error() {
        let messages = errors_in("Actor", "(self after: 5) look!");
        assert_eq!(messages.len(), 1);
        assert!(messages[0].contains("takes no `!`"), "{messages:?}");
    }

    #[test]
    fn what_never_reaches_the_mailbox_is_an_error() {
        for sent in [
            "pid",
            "class",
            "kill",
            "monitor",
            "isAlive",
            "respondsTo: #look",
            "onExit: [:r | r]",
            "continueWith: #look",
            "deferReply",
            "after: 6",
            "watch: other then: #a:b:",
            "perform: #pid",
            "perform: #respondsTo: withArguments: #(#look)",
        ] {
            let messages = errors_in("Actor", &format!("(self after: 5) {sent}"));
            assert_eq!(messages.len(), 1, "{sent}: {messages:?}");
            assert!(messages[0].contains("can't be sent later"), "{messages:?}");
        }
    }

    #[test]
    fn a_cast_of_a_watch_is_an_error() {
        assert_eq!(
            errors_in("Actor", "self watch: other then: #a:b:"),
            Vec::<String>::new()
        );
        let messages = errors_in("Actor", "self watch: other then: #a:b:!");
        assert_eq!(messages.len(), 1);
        assert!(messages[0].contains("takes no `!`"), "{messages:?}");
        assert_eq!(
            errors_in("Object", "self watch: other then: #a:b:!"),
            Vec::<String>::new()
        );
    }

    #[test]
    fn a_standalone_method_is_checked() {
        let (module, hierarchy) =
            parse_and_build("Actor subclass: Watch\n\nWatch >> go => self after: 5\n");
        let mut diagnostics = Vec::new();
        check_later_sends(&module, &hierarchy, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1);
    }

    /// Elsewhere `after:` is a method like any other.
    #[test]
    fn other_receivers_and_classes_are_silent() {
        assert_eq!(errors_in("Actor", "other after: 5"), Vec::<String>::new());
        for body in [
            "self after: 5",
            "(self after: 5) look!",
            "(self after: 5) pid",
        ] {
            assert_eq!(errors_in("Object", body), Vec::<String>::new(), "{body}");
        }
    }
}
