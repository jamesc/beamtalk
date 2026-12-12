// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Statement-kind lowerers for the `BodyExprKind` conditional / `match:` /
//! handler arm walker (`control_flow/conditional_arms.rs`, tail: the arm's
//! result value). An actor method body lowers in cell mode (ADR 0156) and has
//! no statement walker of its own.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A kind lowers here once, parameterised by [`StmtTail`] (what a last
//! statement's value becomes) and the [`StmtCx::frame`] it is lowered in (the
//! arm's branch frame).

use super::control_flow::LocalWrite;
use super::threaded_ir::{ThreadedStmt, ValueRef};
use super::{CodeGenError, CoreErlangGenerator, Result};
use crate::core_erlang::threaded_ir::FrameId;
use beamtalk_core::ast::Expression;
use beamtalk_core::source_analysis::Span;

/// What the value of a body's LAST statement becomes.
pub(super) enum StmtTail<'a> {
    /// A conditional arm: the value is recorded as the arm's result, closed
    /// later by the arm's `Return` node.
    Arm {
        last_result: &'a mut Option<ValueRef>,
    },
}

/// The statement a shared lowerer is lowering, and where.
#[derive(Clone, Copy)]
pub(super) struct StmtCx<'a> {
    pub expr: &'a Expression,
    pub span: Span,
    pub is_last: bool,
    /// The arm's branch frame.
    pub frame: FrameId,
}

impl CoreErlangGenerator {
    /// `BodyExprKind::FieldAssignment`: `self.field := value` (C1).
    pub(super) fn lower_stmt_field_assignment(
        &mut self,
        cx: StmtCx<'_>,
        tail: &mut StmtTail<'_>,
        stmts: &mut Vec<ThreadedStmt>,
    ) -> Result<()> {
        let val_var = self.lower_field_assignment_bind(cx.expr, cx.frame, cx.span, stmts)?;
        if cx.is_last {
            let StmtTail::Arm { last_result } = tail;
            **last_result = Some(ValueRef::Var(val_var));
        }
        Ok(())
    }

    /// `BodyExprKind::DestructureAssignment`: `{a, b} := expr`.
    ///
    /// How the body writes the names it binds follows from the tail: the
    /// method root binds them with the extraction's `let`s alone
    /// ([`LocalWrite::Plain`]); an arm also writes each to its frame's slot
    /// ([`LocalWrite::Slot`], BT-4439). A destructuring whose right-hand side
    /// is itself a field write (`{a, b} := (self.x := ...)`, BT-3495) lowers,
    /// in an arm, the write as its own real `Bind`, then destructures the
    /// assigned value; a method body leaves it to `thread_ahead`.
    pub(super) fn lower_stmt_destructure_assignment(
        &mut self,
        cx: StmtCx<'_>,
        tail: &mut StmtTail<'_>,
        stmts: &mut Vec<ThreadedStmt>,
    ) -> Result<()> {
        let StmtCx {
            expr,
            span,
            is_last,
            frame,
        } = cx;
        let Expression::DestructureAssignment { pattern, value, .. } = expr else {
            return Err(CodeGenError::Internal(
                "lower_stmt_destructure_assignment: statement classified DestructureAssignment \
                 is not one"
                    .to_string(),
            ));
        };
        // An arm also writes each name to its frame's slot (BT-4439).
        let write_of = |_: &str| LocalWrite::Slot;
        let field_write = self.local_assign_field_write(value);
        let rhs_var = if let Some(field_write) = field_write {
            let field_val_var =
                self.lower_field_assignment_bind(field_write, frame, span, stmts)?;
            let _ = self.lower_destructure_bind_from_var(
                pattern,
                &field_val_var,
                frame,
                span,
                stmts,
                &write_of,
            )?;
            field_val_var
        } else {
            self.lower_destructure_bind(pattern, value, frame, span, stmts, &write_of)?
                .0
        };
        if is_last {
            let StmtTail::Arm { last_result } = tail;
            **last_result = Some(ValueRef::Var(rhs_var));
        }
        Ok(())
    }
}
