// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Filter list operations: `select:` and `reject:`.

use super::super::super::intrinsics::validate_block_arity_exact;
use super::super::super::{CoreErlangGenerator, Result};
use super::fold_driver::FoldOp;
use crate::core_erlang::carrier::{Lowered, ThreadedCarrier};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression};
use beamtalk_core::construct_descriptors::Construct;

impl CoreErlangGenerator {
    pub(in crate::core_erlang) fn generate_list_select(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        // Validate body block arity (must be 1-arg)
        validate_block_arity_exact(
            body,
            1,
            Construct::Select.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list select: [:item | item > 0]",
        )?;

        // Check if body has state-affecting operations
        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_filter_with_mutations(receiver, body_block, false)
                .map(Lowered::Carrier);
        }

        // Simple case: no mutations, use standard lists:filter
        self.generate_simple_list_op(receiver, body, "filter")
            .map(Lowered::Value)
    }

    pub(in crate::core_erlang) fn generate_list_reject(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        // Validate body block arity (must be 1-arg)
        validate_block_arity_exact(
            body,
            1,
            Construct::Reject.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list reject: [:item | item < 0]",
        )?;

        // Check if body has state-affecting operations
        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_filter_with_mutations(receiver, body_block, true)
                .map(Lowered::Carrier);
        }

        // list reject: is opposite of filter - we need to negate the predicate
        // Add runtime is_list guard for non-list receivers
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::Reject.selector(), 1)?;
        let wrapper_var = self.fresh_temp_var("temp");
        let checked = Self::extract_block_literal(body).is_none();

        Ok(Lowered::Value(docvec![
            "let ",
            leaf::var(list_var.clone()),
            " = ",
            recv_code,
            " in let ",
            leaf::var(body_var.clone()),
            " = ",
            body_code,
            " in case call 'erlang':'is_list'(",
            leaf::var(list_var.clone()),
            ") of <'true'> when 'true' -> ",
            self.list_arm_arg_checks(
                Construct::Reject.selector(),
                &body_var,
                checked,
                docvec![
                    "let ",
                    leaf::var(wrapper_var.clone()),
                    " = fun (X) -> call 'erlang':'not'(",
                    // BT-4366: nested in the wrapper fun, so the apply carries the
                    // send's line itself.
                    self.annotate_current_send_call(docvec![
                        "apply ",
                        leaf::var(body_var.clone()),
                        " (X)"
                    ]),
                    ") in call 'lists':'filter'(",
                    leaf::var(wrapper_var),
                    ", ",
                    leaf::var(list_var.clone()),
                    ")"
                ]
            ),
            " <'false'> when 'true' -> ",
            // BT-4366: the fallback send is nested in the list-type `case`, so the
            // call node carries the send's line itself.
            self.runtime_send_call(
                leaf::var(list_var),
                Construct::Reject.selector(),
                vec![leaf::var(body_var)]
            ),
            " end",
        ]))
    }

    /// Generates stateful `select:`/`reject:` using `lists:foldl` with state threading.
    pub(in crate::core_erlang) fn generate_list_filter_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
        negate: bool,
    ) -> Result<ThreadedCarrier> {
        let op = if negate {
            FoldOp::Reject
        } else {
            FoldOp::Select
        };
        self.generate_fold_with_mutations(receiver, body, op)
    }
}
