// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `PendingCall send:to:` in an actor that never sees the answer
//! (ADR 0168 § 5).
//!
//! **DDD Context:** Semantic Analysis
//!
//! The answer of a pending call is a plain message, which only a `Server`'s
//! `handleInfo:` receives. A plain `Actor` ignores it, and so does `Server`'s own
//! default `handleInfo:`, so the call is silently never answered.
//!
//! **What warns.** A send of `send:to:` or `send:to:withArguments:` to the literal
//! class `PendingCall`, anywhere in an instance method of
//!
//! 1. an `Actor` subclass that is not a `Server`;
//! 2. a `Server` that is not abstract and has no `handleInfo:` in it, an ancestor
//!    below `Server` or a known subclass. (An abstract one may leave it to its
//!    subclasses.)
//!
//! **What it can't see.** A call made in a class method or in a `Value` on the
//! actor's behalf, one made through a variable or `perform:`, and a
//! `handleInfo:` that never sends `answerIn:`. A `native:` actor is skipped: its
//! messages go to its Erlang module.
//!
//! **Category.** [`DiagnosticCategory::PendingCallUnanswered`], configurable under
//! `[diagnostics]` as `pending-call-unanswered`. Like `HandleInfoNoCatchAll` it has
//! no `@expect` category of its own; `@expect all` acknowledges it.

use crate::ast::{Expression, MethodDefinition, Module};
use crate::ast_walker::{instance_methods, walk_sends};
use crate::semantic_analysis::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

const PENDING_CALL_CLASS: &str = "PendingCall";
const SEND_SELECTORS: [&str; 2] = ["send:to:", "send:to:withArguments:"];
const HANDLE_INFO_SELECTOR: &str = "handleInfo:";
const SERVER_CLASS: &str = "Server";
const ACTOR_CLASS: &str = "Actor";

/// Runs the ADR 0168 § 5 check over every instance method in `module`: those
/// declared in a class body and standalone `Foo >> bar => ...` definitions.
pub(crate) fn check_pending_call_receiver(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (class_name, method) in instance_methods(module) {
        if let Some(unseen) = sees_no_raw_message(class_name, module, hierarchy) {
            let message = format!(
                "{}, so it never sees the answer of this call",
                unseen.reason(class_name)
            );
            check_method_body(method, &message, hierarchy, diagnostics);
        }
    }
}

/// Why an actor never sees a plain message.
#[derive(Clone, Copy)]
pub(super) enum Unseen {
    NotAServer,
    NoHandler,
}

impl Unseen {
    /// The first half of a diagnostic about an instance of `class_name`.
    pub(super) fn reason(self, class_name: &str) -> String {
        match self {
            Self::NotAServer => format!("`{class_name}` is not a Server"),
            Self::NoHandler => format!("`{class_name}` has no `handleInfo:`"),
        }
    }
}

/// Why an instance of `class_name` never sees a plain message; `None` when it does,
/// when an instance of a subclass may (`Actor` itself, an abstract `Server`, or one
/// with a known subclass that has a `handleInfo:`), or when the class is not an actor.
pub(super) fn sees_no_raw_message(
    class_name: &str,
    module: &Module,
    hierarchy: &ClassHierarchy,
) -> Option<Unseen> {
    // `Server` is a subclass of `Actor`, so a method of `Actor` also runs in one.
    if class_name == ACTOR_CLASS
        || !hierarchy.is_actor_subclass(class_name)
        || hierarchy.is_native(class_name)
    {
        return None;
    }
    if !hierarchy.is_server_subclass(class_name) {
        return Some(Unseen::NotAServer);
    }
    let has_handler = |name: &str| {
        // The hierarchy does not hold this file's standalone definitions.
        hierarchy
            .find_method(name, HANDLE_INFO_SELECTOR)
            .is_some_and(|method| method.defined_in != SERVER_CLASS)
            || module.method_definitions.iter().any(|def| {
                !def.is_class_method
                    && def.method.selector.name() == HANDLE_INFO_SELECTOR
                    && hierarchy.is_subclass_of(name, def.class_name.name.as_str())
            })
    };
    let may_see_it = hierarchy.is_abstract(class_name)
        || has_handler(class_name)
        || hierarchy
            .all_subclasses(class_name)
            .iter()
            .any(|subclass| has_handler(subclass));
    (!may_see_it).then_some(Unseen::NoHandler)
}

fn check_method_body(
    method: &MethodDefinition,
    message: &str,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for stmt in &method.body {
        walk_sends(&stmt.expression, &mut |send| {
            let to_pending_call = matches!(
                send.receiver,
                Expression::ClassReference { name, package, .. }
                    if name.name == PENDING_CALL_CLASS
                        && hierarchy.describes_reference(
                            &name.name,
                            package.as_ref().map(|p| p.name.as_str()),
                        )
            );
            if to_pending_call && SEND_SELECTORS.contains(&send.selector.name().as_str()) {
                diagnostics.push(
                    Diagnostic::warning(message, send.span)
                        .with_hint(
                            "Write `(self ask: anActor then: #answered:) message`: the answer \
                             comes to the method `answered:`",
                        )
                        .with_category(DiagnosticCategory::PendingCallUnanswered),
                );
            }
        });
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::test_helpers::parse_and_build;

    fn findings(src: &str) -> Vec<Diagnostic> {
        let (module, hierarchy) = parse_and_build(src);
        let mut diagnostics = Vec::new();
        check_pending_call_receiver(&module, &hierarchy, &mut diagnostics);
        diagnostics
    }

    const ASK: &str = "  ask: a => PendingCall send: #run to: a\n";
    const HANDLER: &str = "  handleInfo: msg => nil\n";

    // ── fires ────────────────────────────────────────────────────────────

    #[test]
    fn plain_actor_warns() {
        let src = format!("Actor subclass: Asker\n{ASK}");
        let diags = findings(&src);
        assert_eq!(diags.len(), 1, "got: {diags:?}");
        let d = &diags[0];
        assert_eq!(d.category, Some(DiagnosticCategory::PendingCallUnanswered));
        assert_eq!(
            d.message.as_str(),
            "`Asker` is not a Server, so it never sees the answer of this call"
        );
        assert_eq!(
            d.hint.as_deref(),
            Some(
                "Write `(self ask: anActor then: #answered:) message`: the answer comes to the \
                 method `answered:`"
            )
        );
        assert_eq!(
            &src[d.span.start() as usize..d.span.end() as usize],
            "PendingCall send: #run to: a"
        );
    }

    #[test]
    fn plain_actor_with_a_handle_info_method_warns() {
        // Only `Server` gives `handleInfo:` its meaning (ADR 0065).
        assert_eq!(
            findings(&format!("Actor subclass: Asker\n{HANDLER}\n{ASK}")).len(),
            1
        );
    }

    #[test]
    fn server_without_handle_info_warns() {
        let diags = findings(&format!("Server subclass: Asker\n{ASK}"));
        assert_eq!(diags.len(), 1, "got: {diags:?}");
        assert_eq!(
            diags[0].message.as_str(),
            "`Asker` has no `handleInfo:`, so it never sees the answer of this call"
        );
    }

    #[test]
    fn send_with_arguments_in_a_block_warns() {
        let src = "Actor subclass: Asker\n  ask: list => list collect: [:a | PendingCall send: #run: to: a withArguments: #(1)]\n";
        assert_eq!(findings(src).len(), 1);
    }

    #[test]
    fn standalone_method_warns() {
        let src = "Actor subclass: Asker\n\nAsker >> ask: a => PendingCall send: #run to: a";
        assert_eq!(findings(src).len(), 1);
    }

    #[test]
    fn indirect_actor_subclass_warns() {
        let src = format!("Actor subclass: Base\n\nBase subclass: Asker\n{ASK}");
        assert_eq!(findings(&src).len(), 1);
    }

    // ── silent ───────────────────────────────────────────────────────────

    #[test]
    fn server_with_handle_info_is_silent() {
        assert!(findings(&format!("Server subclass: Asker\n{HANDLER}\n{ASK}")).is_empty());
    }

    #[test]
    fn standalone_handle_info_is_silent() {
        let src = format!("Server subclass: Asker\n{ASK}\nAsker >> handleInfo: msg => nil");
        assert!(findings(&src).is_empty());
    }

    #[test]
    fn inherited_handle_info_is_silent() {
        let src = format!("Server subclass: Base\n{HANDLER}\nBase subclass: Asker\n{ASK}");
        assert!(findings(&src).is_empty());
    }

    #[test]
    fn server_with_a_subclass_that_has_a_handler_is_silent() {
        let base = format!("Server subclass: Asker\n{ASK}\n");
        for heir in [
            format!("Asker subclass: Heir\n{HANDLER}"),
            "Asker subclass: Heir\n\nHeir >> handleInfo: msg => nil".to_string(),
        ] {
            assert!(findings(&format!("{base}{heir}")).is_empty(), "{heir}");
        }
        assert_eq!(findings(&format!("{base}Asker subclass: Heir")).len(), 1);
    }

    #[test]
    fn method_of_actor_itself_is_silent() {
        assert!(findings("Actor >> ask: a => PendingCall send: #run to: a").is_empty());
    }

    #[test]
    fn abstract_server_is_silent() {
        assert!(findings(&format!("abstract Server subclass: Asker\n{ASK}")).is_empty());
    }

    #[test]
    fn class_method_and_value_are_silent() {
        // They run in the caller, which may be a Server.
        let src = "Actor subclass: Asker\n  class ask: a => PendingCall send: #run to: a\n";
        assert!(findings(src).is_empty());
        assert!(findings(&format!("Value subclass: Asker\n{ASK}")).is_empty());
        assert!(findings(&format!("Object subclass: Asker\n{ASK}")).is_empty());
    }

    #[test]
    fn other_classes_and_selectors_are_silent() {
        let src = "Actor subclass: Asker\n  ask: a => Timer send: #run to: a after: 5\n  of: c in: m => c answerIn: m\n";
        assert!(findings(src).is_empty());
    }
}
