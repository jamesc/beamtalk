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
//! Presence, not value, is assignment (ADR 0124 §2, BT-4061 amendment): any
//! `self.f := v`, `nil` included, makes the slot present, and the guarded read
//! only tests presence, so the value assigned does not matter.
//!
//! A slot can be *un-assigned* (`self clearField: #f`, ADR 0124 §1/B4), by
//! this method, by a self-send it makes, or by any code a send may run (a
//! user operator, a `displayString` override). A statement that may run user
//! code therefore ends the assigned set. Its own reads stay stable only when
//! they are the atomic operands of its single such send, which evaluates them
//! before it runs; any other shape (a cascade, `super`, a primitive, a string
//! interpolation, several sends, a computed operand) marks none of them.
//! Reads inside a block literal are never marked: the block may escape and
//! run at home later, against the live cell, after another message cleared
//! the slot.

use beamtalk_core::ast::MessageSelector;
use beamtalk_core::ast::{Expression, ExpressionStatement};
use beamtalk_core::ast_walker::for_each_child;
use beamtalk_core::source_analysis::Span;
use std::collections::HashSet;

/// Name of the field `self.f := …` assigns, for a statement of exactly that
/// shape.
fn assigned_self_field(expr: &Expression) -> Option<&str> {
    let Expression::Assignment { target, .. } = expr else {
        return None;
    };
    match target.as_ref() {
        Expression::FieldAccess {
            receiver, field, ..
        } if receiver.is_self() => Some(field.name.as_str()),
        _ => None,
    }
}

/// An operand whose evaluation runs nothing: a literal, a name, a class, or
/// a field of `self`.
fn is_atomic(expr: &Expression) -> bool {
    match expr {
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. } => true,
        Expression::FieldAccess { receiver, .. } => receiver.is_self(),
        _ => false,
    }
}

/// What a statement may do to the slots.
struct Effects<'a> {
    /// It may run code that un-assigns a slot, so the assigned set ends with it.
    runs_user_code: bool,
    /// A read in it may be evaluated *after* such code ran (a cascade,
    /// `super`, a primitive, a string interpolation, several such sends, or
    /// one whose operands are not atomic), so none of its reads is marked.
    opaque: bool,
    /// The operands of its single user-code send. They evaluate before it
    /// runs; a sibling read elsewhere in the statement may evaluate after.
    send_operands: Vec<&'a Expression>,
}

/// Pre-order walk keeping the borrow's lifetime (`walk_expression` drops it).
fn visit<'a>(expr: &'a Expression, f: &mut dyn FnMut(&'a Expression)) {
    f(expr);
    for_each_child(expr, &mut |child| visit(child, f));
}

fn statement_effects<'a>(
    expr: &'a Expression,
    no_user_code: &dyn Fn(&Expression, &MessageSelector) -> bool,
) -> Effects<'a> {
    let (mut sends, mut opaque) = (0, false);
    let mut send_operands: Vec<&'a Expression> = Vec::new();
    visit(expr, &mut |e| match e {
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } if !no_user_code(receiver, selector) => {
            sends += 1;
            opaque |= !(is_atomic(receiver) && arguments.iter().all(is_atomic));
            send_operands = std::iter::once(receiver.as_ref())
                .chain(arguments)
                .collect();
        }
        Expression::Cascade { .. }
        | Expression::Super(..)
        | Expression::Primitive { .. }
        | Expression::StringInterpolation { .. } => opaque = true,
        _ => {}
    });
    Effects {
        runs_user_code: sends > 0 || opaque,
        opaque: opaque || sends > 1,
        send_operands,
    }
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
///
/// `no_user_code` answers whether a send is a `no_user_code` primitive
/// (`CoreErlangGenerator::is_no_user_code_send`, the classifier ADR 0137 §4
/// uses); every other send may run user code.
pub(super) fn definitely_assigned_reads(
    body: &[ExpressionStatement],
    no_user_code: &dyn Fn(&Expression, &MessageSelector) -> bool,
) -> HashSet<Span> {
    let mut assigned: HashSet<&str> = HashSet::new();
    let mut stable: HashSet<Span> = HashSet::new();
    for stmt in body {
        let fx = statement_effects(&stmt.expression, no_user_code);
        if !assigned.is_empty() && !fx.opaque {
            if fx.runs_user_code {
                // Only the send's own operands are certain to run before it.
                for operand in &fx.send_operands {
                    mark_reads(operand, &assigned, &mut stable);
                }
            } else {
                // An assignment target is not a read: record only the value.
                let root = match &stmt.expression {
                    Expression::Assignment { value, .. }
                        if assigned_self_field(&stmt.expression).is_some() =>
                    {
                        value.as_ref()
                    }
                    other => other,
                };
                mark_reads(root, &assigned, &mut stable);
            }
        }
        if fx.runs_user_code {
            assigned.clear();
        }
        if let Some(field) = assigned_self_field(&stmt.expression) {
            assigned.insert(field);
        }
    }
    stable
}

impl super::CoreErlangGenerator {
    /// Whether `receiver selector` is statically a `no_user_code` primitive
    /// (ADR 0137 §4): the receiver's inferred class has a method for `selector`
    /// that is a primitive the stdlib marked `no_user_code`. `build-stdlib` rejects
    /// the mark unless the declaring class is `sealed` (no override can run user
    /// code) and every parameter is a primitive value type.
    pub(in crate::core_erlang) fn is_no_user_code_send(
        &self,
        receiver: &Expression,
        selector: &MessageSelector,
    ) -> bool {
        use beamtalk_core::semantic_analysis::InferredType;
        // Only a type the compiler derived (a literal, a constructor): a declared
        // annotation is not checked at run time, so the value may be any class.
        use beamtalk_core::semantic_analysis::TypeProvenance;
        let Some((class_name, TypeProvenance::Inferred(_))) = self
            .type_map
            .get(receiver.span())
            .and_then(InferredType::instance_class)
        else {
            return false;
        };
        self.primitive_bindings
            .is_no_user_code(class_name.as_str(), selector.name().as_str())
    }
}
