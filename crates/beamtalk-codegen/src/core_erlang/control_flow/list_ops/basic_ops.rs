// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Basic list iteration operations: `do:` and `collect:`.

use super::super::super::intrinsics::validate_block_arity_exact;
use super::super::super::{CodeGenError, CoreErlangGenerator, Result};
use super::super::family_slots::FoldFamilySlots;
use super::super::{BodyKind, ListOpKind, ThreadingPlan};
use super::fold_driver::{FoldHead, FoldOp, SequencedReceiver};
use crate::core_erlang::carrier::{Lowered, ThreadedCarrier};
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression};
use beamtalk_core::construct_descriptors::Construct;

impl CoreErlangGenerator {
    /// Generates code for `list do:` iteration.
    ///
    /// Analyzes the body block for state mutations and chooses the appropriate
    /// compilation strategy (pure functional vs stateful with threading).
    pub(in crate::core_erlang) fn generate_list_do(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        // Validate body block arity (must be 1-arg)
        validate_block_arity_exact(
            body,
            1,
            Construct::Do.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list do: [:item | item printString]",
        )?;

        // Check if body is a literal block (enables mutation analysis)
        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            // BT-6689: over an Interval written in place it is a counted loop.
            if let Some(interval) = self.interval_do_over(receiver, body_block) {
                return self
                    .generate_interval_do_with_mutations(&interval)
                    .map(Lowered::Carrier);
            }
            return self
                .generate_list_do_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // Simple case: no mutations, use standard lists:foreach
        self.generate_simple_list_op(receiver, body, "foreach")
            .map(Lowered::Value)
    }

    pub(in crate::core_erlang) fn generate_list_do_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        let sequenced = self.sequence_fold_receiver(receiver)?;
        let (prelude, value) = SequencedReceiver::split(sequenced);
        let carrier = self.generate_list_do_over(receiver, value, body)?;
        Ok(match prelude {
            Some(prelude) => ThreadedCarrier::new(docvec![prelude, carrier.into_doc()]),
            None => carrier,
        })
    }

    #[allow(clippy::too_many_lines)]
    fn generate_list_do_over(
        &mut self,
        receiver: &Expression,
        recv_value: Option<Document<'static>>,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        // Use tuple accumulator when eligible (no field/self-send mutations).
        let FoldHead {
            plan,
            discard,
            list_var,
            recv_code,
            safe_list_var,
            lambda_var,
            item_var,
        } = self.begin_list_fold(
            (receiver, recv_value),
            body,
            ListOpKind::Do,
            Construct::Do.selector(),
            None,
            true,
        )?;

        if plan.use_tuple_acc {
            // Tuple-accumulator path — no StateAcc map allocation per iteration.
            // Initial fold accumulator: {Var1, ..., VarN} built from outer-scope bindings.
            let init_tuple_doc = plan.initial_vars_tuple_doc(self);
            // BT-4178: the accumulator is a tuple, so it gets a fresh name
            // that cannot shadow an enclosing `StateAcc` map the body reads.
            let acc_var = self.fresh_temp_var("AccSt");

            // BT-6096: a value-type body that writes a field carries `Self`
            // in a `{Acc, Self}` wrapper around the tuple accumulator.
            let slots = plan.fold_family_slots(self);
            let init_tuple_doc = match &slots {
                Some(s) => s.wrap_init(init_tuple_doc, self),
                None => init_tuple_doc,
            };

            let mut docs: Vec<Document<'static>> = Vec::new();
            docs.push(super::list_recv_to_safe_list_doc(
                recv_code,
                None,
                list_var,
                safe_list_var.clone(),
            ));
            docs.push(docvec![
                "let ",
                leaf::var(lambda_var.clone()),
                " = fun (",
                leaf::var(item_var.clone()),
                ", ",
                leaf::var(
                    slots
                        .as_ref()
                        .map_or(acc_var.as_str(), FoldFamilySlots::lambda_param)
                        .to_string()
                ),
                ") -> ",
                slots
                    .as_ref()
                    .map_or(Document::Nil, |s| s.lambda_prologue(&acc_var)),
            ]);

            // Unpack vars from the tuple accumulator (element(1..N, AccSt))
            // and lower the body, merged into ONE verified `Threaded` node.
            let lowered = self.lower_tuple_fold_body(
                body,
                &plan,
                &BodyKind::FoldlDo,
                &item_var,
                &acc_var,
                0,
            )?;
            docs.push(lowered.body_doc);

            // After foldl: extract vars from result tuple, repack into StateAcc.
            let fold_result = self.fresh_temp_var("FoldResult");
            let fold_out = slots
                .as_ref()
                .map_or(fold_result.as_str(), FoldFamilySlots::result_var)
                .to_string();
            let unwrap = slots.as_ref().map_or(Document::Nil, |s| {
                s.unwrap_do_result(&fold_result, &plan.threaded_locals)
            });
            let extract_doc = plan.generate_tuple_extract_suffix_doc(&fold_result, 1, self);
            // BT-6096: a fold carrying `Self` (`slots`) is a value-type fold whose body
            // writes a field. Inside a direct-params loop that is a nested field write,
            // which `reject_unthreadable_value_self_field_write` refuses before this
            // point, and a producer site clears `in_direct_params_loop`. The open chain
            // below rebinds locals but not `Self`, and the closed tail's `StateAcc` carrier
            // is not bound in that context, so this combination has no valid lowering:
            // refuse it rather than drop the write.
            if self.loop_mode.in_direct_params_loop && slots.is_some() {
                return Err(CodeGenError::Internal(
                    "a `do:` that writes a value-type field reached the open chain of a \
                     direct-params loop, which cannot carry `Self`"
                        .to_string(),
                ));
            }
            let result_doc = if self.loop_mode.in_direct_params_loop {
                // In direct-params loop context, skip StateAcc repack and omit
                // trailing 'nil'. The extracted vars are left as open let-bindings so they
                // escape to the outer scope (the caller chains the next expression directly).
                // ADR 0118 phase 5b: Signal open scope with no
                // single value (multiple accumulator vars may have been rebound; `do:`
                // itself always answers `nil`) so the annotation guard in
                // generate_expression does not wrap this open let-chain in `( ... -|
                // [annotation] )`, and `threaded_expression`'s generic fallback
                // (`generate_expression_as_value`) substitutes `do:`'s own `nil` contract
                // instead of referencing a nonexistent variable.
                self.loop_mode.direct_params_do_open_chain = true;
                docvec![
                    ThreadingPlan::foldl_call_doc(
                        &lambda_var,
                        init_tuple_doc,
                        &safe_list_var,
                        &fold_out
                    ),
                    unwrap,
                    extract_doc,
                ]
            } else {
                // Re-pack updated locals into StateAcc so the outer method-body
                // threading (`maps:get`) can extract them.
                let tail = plan.closed_fold_tail_doc(self, extract_doc, discard, slots.as_ref());
                docvec![
                    ThreadingPlan::foldl_call_doc(
                        &lambda_var,
                        init_tuple_doc,
                        &safe_list_var,
                        &fold_out
                    ),
                    unwrap,
                    tail,
                ]
            };
            docs.push(result_doc);
            return Ok(ThreadedCarrier::new(Document::Vec(docs)));
        }

        // Map-accumulator path (field mutations or complex control flow present).
        let (pack_doc, init_state) = plan.generate_pack_prefix(self);

        let mut docs: Vec<Document<'static>> = Vec::new();
        docs.push(pack_doc);
        docs.push(super::list_recv_to_safe_list_doc(
            recv_code,
            None,
            list_var,
            safe_list_var.clone(),
        ));
        // BT-3827: a value-type body that writes a field carries `Self` in a
        // `{Acc, Self}` wrapper around the accumulator.
        let slots = plan.fold_family_slots(self);
        docs.push(docvec![
            "let ",
            leaf::var(lambda_var.clone()),
            " = fun (",
            leaf::var(item_var.clone()),
            ", ",
            leaf::var(
                slots
                    .as_ref()
                    .map_or("StateAcc", FoldFamilySlots::lambda_param)
                    .to_string()
            ),
            ") -> ",
            slots
                .as_ref()
                .map_or(Document::Nil, |s| s.lambda_prologue("StateAcc")),
        ]);

        docs.push(self.lower_map_fold_body(
            body,
            &plan,
            &BodyKind::FoldlDo,
            &item_var,
            "StateAcc",
            0,
        )?);

        // After foldl, extract threaded locals and rebind them.
        let fold_result = self.fresh_temp_var("FoldResult");
        let init_acc = match &slots {
            Some(s) => s.wrap_init(leaf::var(init_state), self),
            None => leaf::var(init_state),
        };
        let fold_out = slots
            .as_ref()
            .map_or(fold_result.as_str(), FoldFamilySlots::result_var);
        let mut post_docs: Vec<Document<'static>> = vec![ThreadingPlan::foldl_call_doc(
            &lambda_var,
            init_acc,
            &safe_list_var,
            fold_out,
        )];
        if let Some(s) = &slots {
            post_docs.push(s.unwrap_result(&fold_result));
        }
        post_docs.push(plan.generate_extract_suffix_doc(&fold_result, self));

        let result_open = docvec!["{'nil', ", leaf::var(fold_result)];
        post_docs.push(match &slots {
            Some(s) => s.close_tuple(result_open, self),
            None => docvec![result_open, "}"],
        });
        docs.push(Document::Vec(post_docs));

        Ok(ThreadedCarrier::new(Document::Vec(docs)))
    }

    pub(in crate::core_erlang) fn generate_list_collect(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        // Validate body block arity (must be 1-arg)
        validate_block_arity_exact(
            body,
            1,
            Construct::Collect.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list collect: [:item | item * 2]",
        )?;

        // Check if body has state-affecting operations (self-sends, field writes)
        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_collect_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // Simple case: no mutations, use standard lists:map
        self.generate_simple_list_op(receiver, body, "map")
            .map(Lowered::Value)
    }

    /// Generates stateful `collect:` using `lists:foldl` with state threading.
    pub(in crate::core_erlang) fn generate_list_collect_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::Collect)
    }
}
