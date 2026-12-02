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
//! every path that reaches a later statement) assigns `f`. An assignment
//! buried in a branch, loop or block never counts, so a maybe-assigned read
//! stays racing. A read is stable when it sits in a statement strictly after
//! such an assignment — or in the `value` of a later one — and is judged
//! against the set assigned at the *start* of its statement. Slots are never
//! un-assigned, so a block created after the assignment sees it assigned
//! whenever it runs.

use beamtalk_core::ast::{Expression, ExpressionStatement};
use beamtalk_core::ast_walker::walk_expression;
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

/// The `field` identifier spans of every `self.f` read in `body` whose field
/// the method definitely assigned in an earlier top-level statement.
pub(super) fn definitely_assigned_reads(body: &[ExpressionStatement]) -> HashSet<Span> {
    let mut assigned: HashSet<&str> = HashSet::new();
    let mut stable: HashSet<Span> = HashSet::new();
    for stmt in body {
        if !assigned.is_empty() {
            // An assignment target is not a read: record only the value.
            let root = match stmt.expression.unwrap_parens() {
                Expression::Assignment { value, .. }
                    if assigned_self_field(&stmt.expression).is_some() =>
                {
                    value.as_ref()
                }
                other => other,
            };
            walk_expression(root, &mut |e| {
                if let Expression::FieldAccess {
                    receiver, field, ..
                } = e
                    && receiver.is_self()
                    && assigned.contains(field.name.as_str())
                {
                    stable.insert(field.span);
                }
            });
        }
        if let Some(field) = assigned_self_field(&stmt.expression) {
            assigned.insert(field);
        }
    }
    stable
}
