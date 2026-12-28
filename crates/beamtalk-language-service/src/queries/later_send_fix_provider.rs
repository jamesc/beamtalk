// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! "Remove the `!`" on `(self after: ms) look!` (ADR 0172 §2).
//!
//! **DDD Context:** Language Service
//!
//! A message sent later has no answer already, so the `!` is an error in an
//! instance method of an actor (`later_send_validators`).

use beamtalk_core::actor_send_forms::delay_of_self_after;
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
                    is_cast: true,
                    span,
                    ..
                } = expr
                    && delay_of_self_after(receiver).is_some()
                    && span.start() <= end
                    && start <= span.end()
                    && let Some(bang) = bang_after(source, *span)
                {
                    actions.push(CodeAction::with_edits(
                        "Remove the `!`: a message sent later has no answer already",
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
