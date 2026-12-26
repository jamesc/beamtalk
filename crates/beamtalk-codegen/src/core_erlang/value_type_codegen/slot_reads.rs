// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Field reads of a `Value` method, and what they do when the instance was
//! built before a hot reload added the field (BT-6773).
//!
//! **DDD Context:** Code Generation
//!
//! An instance is a plain map that nothing migrates, so a declared field can
//! be absent from it. The read then answers the field's current default, which
//! `beamtalk_value_shape` works out. Only a miss pays for that:
//!
//! - A slot getter matches its key and tail-calls the runtime when it is absent
//!   ([`CoreErlangGenerator::generate_slot_getter`]).
//! - A method matches every field its body reads in its head, and the body uses
//!   the matched variables. On a miss the head asks the runtime for a completed
//!   copy and calls the method again. A fallback at each `self.x` would instead
//!   leave a call on one side of every read, which forces a stack frame and
//!   stops `erlc` from merging repeated reads of one field.

use super::super::expr_shape::is_field_assignment;
use super::super::selector_mangler::method_fn_name;
use super::super::{CodeGenContext, CoreErlangGenerator};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, join, leaf};
use beamtalk_core::ast::{ClassDefinition, ClassKind, Expression, MethodDefinition};
use beamtalk_core::ast_walker::walk_expression;

/// The runtime module that answers for a field an instance does not hold.
pub(in crate::core_erlang) const VALUE_SHAPE_MODULE: &str = "beamtalk_value_shape";

/// One field a method's head matches: `'field' := Var`.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct SlotVar {
    pub(in crate::core_erlang) field: String,
    pub(in crate::core_erlang) var: String,
}

/// `~{'f' := V, …}~`
fn slot_pattern(slots: &[SlotVar]) -> Document<'static> {
    let pairs: Vec<Document<'static>> = slots
        .iter()
        .map(|slot| {
            docvec![
                leaf::atom(slot.field.clone()),
                " := ",
                leaf::var(slot.var.clone()),
            ]
        })
        .collect();
    docvec!["~{", join(pairs, &Document::Str(", ")), "}~"]
}

/// `case <receiver> of <~{…}~> -> hit <_> -> miss end`.
fn match_slots(
    receiver: &str,
    slots: &[SlotVar],
    hit: Document<'static>,
    miss: Document<'static>,
) -> Document<'static> {
    form::case_of(
        leaf::var(receiver.to_string()),
        [
            form::clause([slot_pattern(slots)], None, hit, Layout::Block),
            form::clause([Document::Str("_")], None, miss, Layout::Block),
        ],
        Layout::Block,
    )
}

/// The field of `slot` in `receiver`, or what the runtime answers for one that it doesn't hold.
fn read_slot(slot: SlotVar, receiver: &str) -> Document<'static> {
    let value = leaf::var(slot.var.clone());
    let missing = form::call(
        VALUE_SHAPE_MODULE,
        "missing_field",
        [
            leaf::atom(slot.field.clone()),
            leaf::var(receiver.to_string()),
        ],
    );
    match_slots(receiver, &[slot], value, missing)
}

impl CoreErlangGenerator {
    /// The fields `method`'s body reads through `self`, in order of first
    /// read, each with a fresh variable for the head to bind.
    ///
    /// Empty unless the class's instances are immutable: `TestCase` methods
    /// may assign `self.x`, so there a read must see the latest `Self{N}`. The
    /// same holds for a `Value` method that assigns a field; the compiler
    /// rejects one, but codegen can be called without that check.
    pub(super) fn method_slot_vars(
        &mut self,
        class: &ClassDefinition,
        method: &MethodDefinition,
    ) -> Vec<SlotVar> {
        let immutable = matches!(self.context, CodeGenContext::ValueType)
            && class.class_kind == ClassKind::Value
            && self
                .class_hierarchy
                .as_ref()
                .is_some_and(|h| h.rejects_slot_assignment(class.name.name.as_str()));
        if !immutable {
            return Vec::new();
        }
        let mut fields: Vec<String> = Vec::new();
        let mut writes_field = false;
        for stmt in &method.body {
            walk_expression(&stmt.expression, &mut |expr| {
                writes_field |= is_field_assignment(expr);
                if let Expression::FieldAccess {
                    receiver, field, ..
                } = expr
                    && receiver.is_self()
                    && !fields.iter().any(|f| f == field.name.as_str())
                {
                    fields.push(field.name.to_string());
                }
            });
        }
        if writes_field {
            return Vec::new();
        }
        fields
            .into_iter()
            .map(|field| {
                let var = self.fresh_temp_var("Slot");
                SlotVar { field, var }
            })
            .collect()
    }

    /// The variable the current method's head bound for `self.<field>`.
    pub(in crate::core_erlang) fn slot_var(&self, field: &str) -> Option<&str> {
        self.method_slots
            .iter()
            .find(|slot| slot.field == field)
            .map(|slot| slot.var.as_str())
    }

    /// Wraps a method body in the head that matches `slots`:
    ///
    /// ```erlang
    /// case Self of
    ///   <~{'x' := Slot1}~> when 'true' -> Body
    ///   <_> when 'true' ->
    ///     let <Completed> = call 'beamtalk_value_shape':'complete'(Self, ['x']) in
    ///     apply '__method_selector'/N(Completed, Arg1, …)
    /// end
    /// ```
    ///
    /// `complete/2` answers a map that holds every field asked for, or raises,
    /// so the second call always takes the first clause. `fn_name` is the
    /// method's function and `params` its parameters, `Self` first.
    pub(super) fn with_slot_head(
        &mut self,
        fn_name: &str,
        params: &[String],
        slots: &[SlotVar],
        body: Document<'static>,
    ) -> Document<'static> {
        if slots.is_empty() {
            return body;
        }
        let completed = self.fresh_temp_var("Completed");
        let fields: Vec<String> = slots.iter().map(|slot| slot.field.clone()).collect();
        let args = std::iter::once(completed.clone()).chain(params.iter().skip(1).cloned());
        let retry = form::let_in(
            leaf::var(completed),
            form::call(
                VALUE_SHAPE_MODULE,
                "complete",
                [leaf::var("Self"), Self::meta_atom_list(&fields)],
            ),
            docvec![
                "apply ",
                leaf::fname(fn_name.to_string(), params.len()),
                "(",
                join(args.map(leaf::var), &Document::Str(", ")),
                ")",
            ],
            Layout::Block,
        );
        docvec![match_slots("Self", slots, body, retry), "\n"]
    }

    /// Generates an auto-getter function for a single slot.
    ///
    /// ```erlang
    /// '__method_x'/1 = fun (Self) ->
    ///   case Self of
    ///     <~{'x' := SlotValue}~> when 'true' -> SlotValue
    ///     <_> when 'true' -> call 'beamtalk_value_shape':'missing_field'('x', Self)
    ///   end
    /// ```
    pub(in crate::core_erlang) fn generate_slot_getter(field_name: &str) -> Document<'static> {
        let slot = SlotVar {
            field: field_name.to_string(),
            var: "SlotValue".to_string(),
        };
        docvec![
            leaf::fname(method_fn_name(field_name), 1),
            " = fun (Self) ->\n",
            read_slot(slot, "Self"),
            "\n\n",
        ]
    }

    /// What the generated getter of `field` does ([`Self::generate_slot_getter`]), at a send of it to
    /// an instance of another class (BT-7120).
    pub(in crate::core_erlang) fn slot_read_doc(
        &mut self,
        field: &str,
        receiver_var: &str,
    ) -> Document<'static> {
        let slot = SlotVar {
            field: field.to_string(),
            var: self.fresh_temp_var("SlotValue"),
        };
        read_slot(slot, receiver_var)
    }
}
