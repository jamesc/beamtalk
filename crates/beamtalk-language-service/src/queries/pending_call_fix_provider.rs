// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! "Ask with `ask:then:`" on a `PendingCall send:to:` (ADR 0172 §4), which is
//! deprecated.
//!
//! **DDD Context:** Language Service
//!
//! `PendingCall send: #run: to: agent withArguments: #(prompt)` becomes
//! `(self ask: agent then: #answered:) run: prompt`. The method `answered:` stays to
//! be written, from the arms of `handleInfo:` that read the answer, so the checker's
//! hint for an unknown message is what is left to do.
//!
//! Offered in an instance method of an actor, where `self ask:` is the form. It needs
//! no diagnostic: "deprecated" is a sentence in the doc comment
//! (`docs/development/stdlib-api-consistency.md`).

use beamtalk_core::ast::{Expression, Literal, MessageSelector, Module};
use beamtalk_core::semantic_analysis::ClassHierarchy;

use crate::queries::later_send_fix_provider::walk_actor_methods;
use crate::value_objects::{CodeAction, SourceEdit};

/// The action for each such send that overlaps the range (`start == end` is a
/// cursor).
#[must_use]
pub fn compute_pending_call_actions(
    module: &Module,
    source: &str,
    hierarchy: &ClassHierarchy,
    start: u32,
    end: u32,
) -> Vec<CodeAction> {
    let mut actions = Vec::new();
    walk_actor_methods(module, hierarchy, &mut |expr| {
        let span = expr.span();
        if span.start() <= end
            && start <= span.end()
            && let Some(question) = as_question(expr, source)
        {
            actions.push(CodeAction::with_edits(
                "Ask with `ask:then:`: the answer comes to a method `answered:`, which you write",
                vec![SourceEdit::replace(span, question)],
            ));
        }
    });
    actions
}

/// The text of `(self ask: … then: #answered:) …` for a `PendingCall send:to:`.
fn as_question(expr: &Expression, source: &str) -> Option<String> {
    let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        is_cast: false,
        ..
    } = expr
    else {
        return None;
    };
    let Expression::ClassReference {
        name,
        package: None,
        ..
    } = receiver.unwrap_parens()
    else {
        return None;
    };
    if name.name != "PendingCall" {
        return None;
    }
    let (sent, actor, given) = match (selector.name().as_str(), arguments.as_slice()) {
        ("send:to:", [sent, actor]) => (sent, actor, None),
        ("send:to:withArguments:", [sent, actor, given]) => (sent, actor, Some(given)),
        _ => return None,
    };
    let message = message(sent, given, source)?;
    Some(format!(
        "(self ask: {} then: #answered:) {message}",
        operand(actor, source)?
    ))
}

/// The message as it is written in a send. A name or arguments that show only when it
/// runs go through `perform:`.
fn message(sent: &Expression, given: Option<&Expression>, source: &str) -> Option<String> {
    let arguments = match given.map(Expression::unwrap_parens) {
        None => Some([].as_slice()),
        Some(Expression::ListLiteral {
            elements,
            tail: None,
            ..
        }) => Some(elements.as_slice()),
        Some(_) => None,
    };
    if let Expression::Literal(Literal::Symbol(name), _) = sent.unwrap_parens()
        && let Some(arguments) = arguments
        && let Some(selector) = MessageSelector::from_symbol(name)
    {
        match (&selector, arguments) {
            (MessageSelector::Unary(name), []) => return Some(name.to_string()),
            (MessageSelector::Binary(name), [argument]) => {
                return Some(format!("{name} {}", operand(argument, source)?));
            }
            (MessageSelector::Keyword(parts), _) if parts.len() == arguments.len() => {
                let parts = parts
                    .iter()
                    .zip(arguments)
                    .map(|(part, argument)| {
                        Some(format!("{} {}", part.keyword, operand(argument, source)?))
                    })
                    .collect::<Option<Vec<_>>>()?;
                return Some(parts.join(" "));
            }
            // The wrong number of arguments: not ours to repair.
            _ => return None,
        }
    }
    let name = operand(sent, source)?;
    Some(match given {
        None => format!("perform: {name}"),
        Some(given) => format!("perform: {name} withArguments: {}", operand(given, source)?),
    })
}

/// `expr` as written, in parentheses unless it can stand anywhere without them. A
/// pipeline (`x |> size`) is a send too, but binds looser than any message.
fn operand(expr: &Expression, source: &str) -> Option<String> {
    let text = source.get(expr.span().as_range())?;
    let stands_alone = match expr {
        Expression::MessageSend {
            selector, is_cast, ..
        } => matches!(selector, MessageSelector::Unary(_)) && !is_cast && !text.contains("|>"),
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. }
        | Expression::FieldAccess { .. }
        | Expression::Parenthesized { .. }
        | Expression::Block(..)
        | Expression::ListLiteral { .. }
        | Expression::MapLiteral { .. }
        | Expression::StringInterpolation { .. } => true,
        _ => false,
    };
    // A binary operand can't be a negative number without parentheses.
    let stands_alone = stands_alone && !text.starts_with('-');
    Some(if stands_alone {
        text.to_string()
    } else {
        format!("({text})")
    })
}
