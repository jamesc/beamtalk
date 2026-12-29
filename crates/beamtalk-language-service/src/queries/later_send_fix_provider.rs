// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! "Remove the `!`" on `(self after: ms) look!` (ADR 0172 §2), on
//! `self watch: job then: #ended:reason:!` (§3) and on
//! `(self ask: agent then: #answered:) run: prompt!` (§4).
//!
//! **DDD Context:** Language Service
//!
//! A message sent later has no answer already, a watch is set up at once, and a
//! question is about the answer. So the `!` is an error in an instance method of an actor
//! (`later_send_validators`).

use beamtalk_core::actor_send_forms::{WATCH_SELECTOR, delay_of_self_after, question_of_self};
use beamtalk_core::ast::{Expression, Module};
use beamtalk_core::ast_walker::{instance_methods, walk_expression};
use beamtalk_core::semantic_analysis::ClassHierarchy;
use beamtalk_core::source_analysis::Span;

use crate::value_objects::{CodeAction, SourceEdit};

/// The action for each such send that overlaps the range (`start == end` is a
/// cursor).
#[must_use]
pub fn compute_later_send_actions(
    module: &Module,
    source: &str,
    hierarchy: &ClassHierarchy,
    start: u32,
    end: u32,
) -> Vec<CodeAction> {
    let mut actions = Vec::new();
    walk_actor_methods(module, hierarchy, &mut |expr| {
        if let Expression::MessageSend {
            receiver,
            selector,
            is_cast: true,
            span,
            ..
        } = expr
            && let Some(title) = if delay_of_self_after(receiver).is_some() {
                Some("Remove the `!`: a message sent later has no answer already")
            } else if question_of_self(receiver).is_some() {
                Some("Remove the `!`: with it there is no answer")
            } else if receiver.is_self() && selector.name() == WATCH_SELECTOR {
                Some("Remove the `!`: a watch is set up at once")
            } else {
                None
            }
            && span.start() <= end
            && start <= span.end()
            && let Some(bang) = bang_after(source, *span)
        {
            actions.push(CodeAction::with_edits(
                title,
                vec![SourceEdit::replace(bang, "")],
            ));
        }
    });
    actions
}

/// Every expression in the instance methods of the module's actor classes, where
/// `self` is an actor, also in a method that stands alone (`Foo >> bar => …`).
pub(super) fn walk_actor_methods<F: FnMut(&Expression)>(
    module: &Module,
    hierarchy: &ClassHierarchy,
    visit: &mut F,
) {
    for (class_name, method) in instance_methods(module) {
        if hierarchy.is_actor_subclass(class_name) {
            for stmt in &method.body {
                walk_expression(&stmt.expression, visit);
            }
        }
    }
}

/// The `!` of the cast at `span`: its last character, or the first thing after
/// it.
fn bang_after(source: &str, span: Span) -> Option<Span> {
    let end = span.end() as usize;
    let at = if source.get(..end)?.ends_with('!') {
        end - 1
    } else {
        let rest = source.get(end..)?;
        let spaces = rest.len() - rest.trim_start().len();
        rest.trim_start().starts_with('!').then_some(end + spaces)?
    };
    let at = u32::try_from(at).ok()?;
    Some(Span::new(at, at + 1))
}
