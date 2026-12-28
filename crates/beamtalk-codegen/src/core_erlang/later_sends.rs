// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `(self after: ms) look: x` and `(self ask: agent then: #answered:) run: x` as one
//! call of the runtime (ADR 0172 §2, §7).
//!
//! **DDD Context:** Code Generation
//!
//! The form is two sends in the tree: `after:` to `self`, and the message to
//! its answer. There is no object behind it. [`rewrite_later_sends`] turns the
//! two into the one FFI send
//!
//! ```beamtalk
//! (Erlang beamtalk_timer) later: self after: ms send: #look: withArguments: #(x)
//! (Erlang beamtalk_pending_call)
//!   ask: self to: agent then: #answered: withArguments: #() send: #run: arguments: #(x)
//! ```
//!
//! on codegen's own clone of the module, so the delay, the actor and the arguments are
//! evaluated, sequenced and state-threaded by the lowering every FFI send has.
//! The original bodies are returned, so a method's reflected source and its
//! xref ("senders of `look:`") stay as written, as for the guard-return
//! rewrite ([`super::guard_returns`]).
//!
//! `self` goes along because a block may run in another process, where it still
//! names the actor that wrote it: the runtime compares the two.

use std::collections::HashMap;

use beamtalk_core::actor_send_forms::{delay_of_self_after, is_form, question_of_self};
use beamtalk_core::ast::{
    Expression, ExpressionStatement, Identifier, KeywordPart, Literal, MessageSelector,
    MethodDefinition, Module,
};
use beamtalk_core::ast_walker::{walk_expression, walk_expression_mut};
use beamtalk_core::semantic_analysis::ClassHierarchy;
use beamtalk_core::source_analysis::Span;

use crate::core_erlang::guard_returns::MethodKey;

/// The Erlang module that sets the timer: `beamtalk_timer:later/4`.
const LATER_MODULE: &str = "beamtalk_timer";
const LATER_KEYWORDS: [&str; 4] = ["later:", "after:", "send:", "withArguments:"];

/// The Erlang module that asks: `beamtalk_pending_call:ask/6`.
const ASK_MODULE: &str = "beamtalk_pending_call";
const ASK_KEYWORDS: [&str; 6] = [
    "ask:",
    "to:",
    "then:",
    "withArguments:",
    "send:",
    "arguments:",
];

/// Whether `module` has a method [`rewrite_later_sends`] would change, so a
/// caller can skip cloning the module when it has none.
pub(in crate::core_erlang) fn has_later_sends(module: &Module, hierarchy: &ClassHierarchy) -> bool {
    module
        .classes
        .iter()
        .filter(|class| hierarchy.is_actor_subclass(&class.name.name))
        .any(|class| class.methods.iter().any(method_has_later_send))
}

/// Rewrites, in place, every message sent later and every question in an instance
/// method of an actor class, and answers the bodies, as written, of the methods it changed.
pub(in crate::core_erlang) fn rewrite_later_sends(
    module: &mut Module,
    hierarchy: &ClassHierarchy,
) -> HashMap<MethodKey, Vec<ExpressionStatement>> {
    let mut originals = HashMap::new();
    // The driver folds a same-file `X >> m` into X before this runs (BT-4721),
    // so the methods of the module's classes are all there is to rewrite.
    for class in &mut module.classes {
        if !hierarchy.is_actor_subclass(&class.name.name) {
            continue;
        }
        for method in &mut class.methods {
            if !method_has_later_send(method) {
                continue;
            }
            originals.insert(MethodKey::of(method), method.body.clone());
            for stmt in &mut method.body {
                // Pre-order: a form in the delay or an argument of another one
                // is reached below its rewritten parent.
                walk_expression_mut(&mut stmt.expression, &mut rewrite_send);
            }
        }
    }
    originals
}

fn method_has_later_send(method: &MethodDefinition) -> bool {
    method.body.iter().any(|stmt| {
        let mut found = false;
        walk_expression(&stmt.expression, &mut |expr| found |= is_form(expr));
        found
    })
}

/// Rewrites `expr` when it is a message sent later or a question. The validator has
/// refused a cast, so its flag is dropped here.
fn rewrite_send(expr: &mut Expression) {
    let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        is_cast,
        span,
    } = expr
    else {
        return;
    };
    let Some((module, keywords, mut given)) = first_part(receiver) else {
        return;
    };

    // Spans key side tables (types, precomputed operands), so no made-up node
    // may share one with another node: the class reference is empty at the
    // start, the module lookup empty at the end of the receiver, the selector
    // sits where it is written, and the argument list runs from the receiver's
    // end to the end of the send.
    let start = span.start();
    let sent_from = receiver.span().end();
    let selector_span = Span::new(sent_from, sent_from.max(span.end().saturating_sub(1)));
    given.push(Expression::Literal(
        Literal::Symbol(selector.name()),
        selector_span,
    ));
    given.push(Expression::ListLiteral {
        elements: std::mem::take(arguments),
        tail: None,
        span: Span::new(sent_from, span.end()),
    });
    **receiver = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Erlang", Span::new(start, start)),
            package: None,
            span: Span::new(start, start),
        }),
        selector: MessageSelector::Unary(module.into()),
        arguments: Vec::new(),
        is_cast: false,
        span: Span::new(sent_from, sent_from),
    };
    *selector = MessageSelector::Keyword(
        keywords
            .iter()
            .map(|keyword| KeywordPart::new(*keyword, selector_span))
            .collect(),
    );
    *arguments = given;
    *is_cast = false;
}

/// The runtime's function for the form that `receiver` starts, and the arguments that
/// `receiver` holds: the actor itself, then what is written, in that order.
fn first_part(
    receiver: &Expression,
) -> Option<(&'static str, &'static [&'static str], Vec<Expression>)> {
    let Expression::MessageSend { receiver: me, .. } = receiver else {
        return None;
    };
    let me = me.as_ref().clone();
    if let Some(delay) = delay_of_self_after(receiver) {
        return Some((LATER_MODULE, &LATER_KEYWORDS, vec![me, delay.clone()]));
    }
    let question = question_of_self(receiver)?;
    let extra = question.arguments.cloned().unwrap_or_else(|| {
        // Empty where the answer's name starts: no other node is there.
        let at = question.answer.span().start();
        Expression::ListLiteral {
            elements: Vec::new(),
            tail: None,
            span: Span::new(at, at),
        }
    });
    Some((
        ASK_MODULE,
        &ASK_KEYWORDS,
        vec![me, question.actor.clone(), question.answer.clone(), extra],
    ))
}
