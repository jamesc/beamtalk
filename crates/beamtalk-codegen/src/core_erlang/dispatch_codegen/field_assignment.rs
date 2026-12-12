// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Field-assignment open.
//!
//! The open-document lowering for `self.field := value`, which threads the
//! actor or value state through the rest of the enclosing statement sequence.
//! (`fieldAt:put:` and `clearField:` are lowered elsewhere.)
//!
//! **DDD Context:** Compilation — Code Generation

use crate::core_erlang::control_flow::{Closure, FieldWriteSite};
use crate::core_erlang::threaded_ir::FrameId;
use crate::core_erlang::{CodeGenError, CoreErlangGenerator, Result};

use beamtalk_cerl_doc::Document;
use beamtalk_core::ast::Expression;

impl CoreErlangGenerator {
    /// Generates the opening part of a field assignment with state threading.
    ///
    /// For `self.field := value`, generates:
    /// ```erlang
    /// let _Val = <value> in
    /// let StateN = call 'maps':'put'('field', _Val, StateN-1) in
    /// ```
    ///
    /// The caller is responsible for closing the expression (generating the body
    /// that uses the new state).
    ///
    /// the plain `Actor`/`ValueType` tail (the `else` fallthrough
    /// below) is now a thin `Closure::Open` call into
    /// [`Self::lower_field_write`] — the single lowering core this,
    /// `expressions.rs`'s `generate_field_assignment` (`Closure::Closed`),
    /// and `control_flow::conditionals`'s `lower_field_assignment_bind` (the
    /// un-rendered-`Bind`-push consumption style) all now share. Before this
    /// issue this branch was hand-built and Actor-only — a `ValueType` field
    /// write reaching it (from inside a loop/conditional/block body) would
    /// have silently threaded through the actor `State`/`StateAcc` map, a
    /// variable that does not exist in a value-type method, instead of
    /// `Self` — the missing `ValueType` arm `lower_field_write`'s
    /// [`FieldWriteSite`] dispatch now supplies.
    pub(in crate::core_erlang) fn generate_field_assignment_open(
        &mut self,
        expr: &Expression,
    ) -> Result<(Document<'static>, String)> {
        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::FieldAccess { field, .. } = target.as_ref()
        {
            // ADR 0153: a class has no slots.
            if self.in_class_method() {
                return Err(Self::class_side_field_write_error(
                    &field.name,
                    value.span(),
                ));
            }
            // `ValueType` gains the `Self`-threading arm it
            // lacked before this issue (see this function's own doc
            // comment) — `FieldWriteSite::for_context` is the same
            // dispatch `generate_field_assignment`'s (the `Closed`
            // sibling's) plain-write default uses.
            let site = FieldWriteSite::for_context(self.context);
            // `lower_field_write` returns the val var so callers
            // (e.g. cascade codegen) can reference the assigned value
            // after hoisting the binding.
            return self.lower_field_write(site, Closure::Open, &field.name, value, FrameId::ROOT);
        }
        Err(CodeGenError::Internal(
            "generate_field_assignment_open called on non-field-assignment expression".to_string(),
        ))
    }
}
