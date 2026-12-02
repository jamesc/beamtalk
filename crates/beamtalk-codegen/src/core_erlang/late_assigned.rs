// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5352: which `self.field` reads in a method body are *definitely
//! assigned* by an earlier statement of that same method.
//!
//! A read of a `late` field raises `uninitialized_state_error` while its slot
//! is unassigned (ADR 0124 §3), so `last_racing_operand` treats it as a
//! racing operand (BT-5339) and hoists it to a temp. A read the method itself
//! assigned earlier on every path cannot raise, so it is stable again and
//! keeps the BT-4279 fast path (`self.a + self.b` with an empty operand
//! prelude).
//!
//! The analysis is deliberately conservative and syntactic. Only a
//! **top-level** statement `self.f := value` (straight-line code: it runs on
//! every path that reaches a later statement) assigns `f`; an assignment
//! buried in a branch, loop or block never counts.
//!
//! A slot can be *un-assigned* (`self clearField: #f`, ADR 0124 §1/B4), by
//! this method, by a self-send it makes, or by any code a send may run. So a
//! statement that may run user code — any send other than a binary operator
//! on anything but `self` (a binary selector to `self` is an ordinary method),
//! a cascade, `super` or a primitive — ends the assigned set: its own reads
//! are not marked and nothing assigned before it survives it (what it
//! assigns itself is added afterwards). Reads inside a block literal are never
//! marked either: the block may escape and run at home later, against the
//! live cell, after another message cleared the slot.

use beamtalk_core::ast::MessageSelector;
use beamtalk_core::ast::{Expression, ExpressionStatement};
use beamtalk_core::ast_walker::{for_each_child, walk_expression};
use beamtalk_core::source_analysis::Span;
use std::collections::HashSet;

/// Name of the field `self.f := …` assigns, for a statement of exactly that
/// shape.
fn assigned_self_field(expr: &Expression) -> Option<&str> {
    let Expression::Assignment { target, .. } = expr.unwrap_parens() else {
        return None;
    };
    match target.as_ref() {
        Expression::FieldAccess {
            receiver, field, ..
        } if receiver.is_self() => Some(field.name.as_str()),
        _ => None,
    }
}

/// Whether evaluating `expr` may run user code that un-assigns a slot.
fn may_run_user_code(expr: &Expression) -> bool {
    let mut runs = false;
    walk_expression(expr, &mut |e| {
        runs |= match e {
            Expression::MessageSend {
                receiver, selector, ..
            } => {
                !matches!(selector, MessageSelector::Binary(_))
                    || receiver.unwrap_parens().is_self()
            }
            Expression::Cascade { .. } | Expression::Super(..) | Expression::Primitive { .. } => {
                true
            }
            _ => false,
        };
    });
    runs
}

/// Records the stable reads under `expr`, never descending into a block.
fn mark_reads(expr: &Expression, assigned: &HashSet<&str>, stable: &mut HashSet<Span>) {
    match expr {
        Expression::Block(_) => return,
        Expression::FieldAccess {
            receiver, field, ..
        } if receiver.is_self() && assigned.contains(field.name.as_str()) => {
            stable.insert(field.span);
        }
        _ => {}
    }
    for_each_child(expr, &mut |child| mark_reads(child, assigned, stable));
}

/// The `field` identifier spans of every `self.f` read in `body` whose field
/// the method definitely assigned in an earlier top-level statement.
pub(super) fn definitely_assigned_reads(body: &[ExpressionStatement]) -> HashSet<Span> {
    let mut assigned: HashSet<&str> = HashSet::new();
    let mut stable: HashSet<Span> = HashSet::new();
    for stmt in body {
        if may_run_user_code(&stmt.expression) {
            assigned.clear();
        } else if !assigned.is_empty() {
            // An assignment target is not a read: record only the value.
            let root = match stmt.expression.unwrap_parens() {
                Expression::Assignment { value, .. }
                    if assigned_self_field(&stmt.expression).is_some() =>
                {
                    value.as_ref()
                }
                other => other,
            };
            mark_reads(root, &assigned, &mut stable);
        }
        if let Some(field) = assigned_self_field(&stmt.expression) {
            assigned.insert(field);
        }
    }
    stable
}
