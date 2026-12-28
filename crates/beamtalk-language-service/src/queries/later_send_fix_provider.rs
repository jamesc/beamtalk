// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! "Remove the `!`" on `(self after: ms) look!` (ADR 0172 §2) and on
//! `self watch: job then: #ended:reason:!` (§3).
//!
//! **DDD Context:** Language Service
//!
//! A message sent later has no answer already, and a watch is set up at once. So
//! the `!` is an error in an instance method of an actor
//! (`later_send_validators`).

use beamtalk_core::actor_send_forms::{WATCH_SELECTOR, delay_of_self_after};
use beamtalk_core::ast::{Expression, Module};
use beamtalk_core::ast_walker::walk_expression;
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
    for class in &module.classes {
        if !hierarchy.is_actor_subclass(&class.name.name) {
            continue;
        }
        for stmt in class.methods.iter().flat_map(|method| &method.body) {
            walk_expression(&stmt.expression, &mut |expr| {
                if let Expression::MessageSend {
                    receiver,
                    selector,
                    is_cast: true,
                    span,
                    ..
                } = expr
                    && let Some(title) = if delay_of_self_after(receiver).is_some() {
                        Some("Remove the `!`: a message sent later has no answer already")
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
        }
    }
    actions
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
