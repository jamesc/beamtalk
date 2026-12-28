// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `(self after: ms) look` written in a way that sends nothing, or what can't be
//! sent (ADR 0172 §2).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The two sends are compiled as one message, so there is nothing that
//! `self after: ms` alone could answer. In an instance method of an actor these
//! are errors:
//!
//! 1. `self after: ms` without a message, also in a variable, as an argument or
//!    in a cascade;
//! 2. `(self after: ms) look!`: it is a message without an answer already;
//! 3. a message that never goes through the mailbox (`pid`, `isAlive`, `class`),
//!    or that belongs to the message being handled (`continueWith:`,
//!    `deferReply`), also by `perform: #pid`.
//!
//! `self watch: job then: #ended:reason:!` is an error too: the runtime takes a
//! watch from the actor itself only, not by a message (ADR 0172 §3).
//!
//! Anywhere else `after:` is a method like any other. The runtime refuses the
//! third kind too, where the name is computed (`beamtalk_timer:later/4`).

use crate::actor_send_forms::{
    AFTER_SELECTOR, WATCH_SELECTOR, can_be_sent_later, delay_of_self_after,
};
use crate::ast::{Expression, Literal, MethodDefinition, Module};
use crate::ast_walker::walk_expression;
use crate::semantic_analysis::ClassHierarchy;
use crate::source_analysis::{Diagnostic, Span};

/// Runs the check over every instance method of an actor in `module`: those
/// declared in a class body and standalone `Foo >> bar => ...` definitions.
pub(crate) fn check_later_sends(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let class_methods = module.classes.iter().flat_map(|class| {
        class
            .methods
            .iter()
            .map(|method| (class.name.name.as_str(), method))
    });
    let standalone_methods = module
        .method_definitions
        .iter()
        .filter(|def| !def.is_class_method)
        .map(|def| (def.class_name.name.as_str(), &def.method));
    for (class_name, method) in class_methods.chain(standalone_methods) {
        if hierarchy.is_actor_subclass(class_name) {
            check_method(method, diagnostics);
        }
    }
}

fn check_method(method: &MethodDefinition, diagnostics: &mut Vec<Diagnostic>) {
    // The `self after: ms` nodes that have their message, or an error already.
    // The walk is pre-order, so a send is seen before its receiver.
    let mut done: Vec<Span> = Vec::new();
    for stmt in &method.body {
        walk_expression(&stmt.expression, &mut |expr| match expr {
            Expression::Cascade { receiver, .. } => {
                if let Expression::MessageSend { receiver, span, .. } = receiver.as_ref()
                    && delay_of_self_after(receiver).is_some()
                {
                    done.push(*span);
                    done.push(receiver.span());
                    diagnostics.push(
                        Diagnostic::error(
                            "`self after:` takes one message, not a cascade",
                            expr.span(),
                        )
                        .with_hint("Write `(self after: …)` again for each message"),
                    );
                }
            }
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast,
                span,
            } if !done.contains(span) => {
                if delay_of_self_after(receiver).is_some() {
                    done.push(receiver.span());
                    if *is_cast {
                        diagnostics.push(
                            Diagnostic::error(
                                "A message sent later has no answer already, so it takes no `!`",
                                *span,
                            )
                            .with_hint("Remove the `!`"),
                        );
                    }
                    let named = selector.name();
                    let sent = match arguments.first() {
                        Some(Expression::Literal(Literal::Symbol(name), _))
                            if named.starts_with("perform:") =>
                        {
                            name
                        }
                        _ => &named,
                    };
                    if !can_be_sent_later(sent) {
                        diagnostics.push(
                            Diagnostic::error(
                                format!(
                                    "`{sent}` is not sent as a message to the actor, so it can't \
                                     be sent later"
                                ),
                                *span,
                            )
                            .with_hint("Send a message whose method does it"),
                        );
                    }
                } else if receiver.is_self() && selector.name() == AFTER_SELECTOR {
                    diagnostics.push(
                        Diagnostic::error("`self after:` alone sends nothing", *span)
                            .with_hint("Send a message to it: `(self after: 500) look`"),
                    );
                } else if *is_cast && receiver.is_self() && selector.name() == WATCH_SELECTOR {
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
        ] {
            assert_eq!(errors_in("Actor", body), Vec::<String>::new(), "{body}");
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
