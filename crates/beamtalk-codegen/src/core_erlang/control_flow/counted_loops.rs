// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Counted loop control flow code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Generates code for counted loop constructs: `repeat`, and mutation-threading
//! variants of `timesRepeat:`, `to:do:`, and `to:by:do:`.
//! Non-mutating cases are handled by the pure-BT tail-recursive Integer methods.

use super::super::threaded_ir::{
    self, LoopCounter, RenderCtx, ThreadedStmt, ValueRef, VersionPrefix, VersionedVar,
};
use super::super::{CoreErlangGenerator, Result};
use super::family_slots::append_family_slots;
use super::loop_scope::{DirectParamsKind, DirectParamsLoopScope};
use super::plan::ThreadingPlan;
use crate::core_erlang::carrier::ThreadedCarrier;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression, Literal};
use beamtalk_core::construct_descriptors::Construct;

// ─── CountedLoopFrame ─────────────────────────────────────────────────────────

/// Describes the loop-type-specific structure of a counted (`letrec`-based) loop.
///
/// Each `generate_*_with_mutations` for counted loops becomes a thin wrapper
/// that builds a `CountedLoopFrame` and calls `generate_counted_stateful_loop`.
///
/// ADR 0111 Addendum 15: `condition_prelude`/`condition_value` split out of
/// what was one opaque `continue_header` Document (`case <compare> of
/// <'true'> when 'true' -> `) so `generate_counted_stateful_loop*` can feed
/// them into a real `ThreadedStmt::ConditionalLoop` node — empty prelude and
/// a bare compare for `timesRepeat:`/`to:do:`/`to:by:do:`'s `Continue`-free
/// cases, the `let Continue = case ... end in ` sequence plus `Continue`
/// itself for `to:by:do:`. The continue arm itself (`<'true'> when 'true' ->
/// `) is always the same literal across every counted-loop kind (counted
/// loops never negate), so it is not a frame field.
pub(super) struct CountedLoopFrame {
    /// Variable bindings emitted before the `letrec` (e.g. `let N = recv in`).
    pub preamble: Document<'static>,
    /// Name of the letrec function (e.g. `"repeat"` or `"loop"`).
    pub fn_name: String,
    /// Statements that must run before `condition_value` is read — empty for
    /// `timesRepeat:`/`to:do:`/`to:by:do:` without a step sign check;
    /// `to:by:do:`'s `let Continue = case ... end in ` sequence otherwise.
    pub condition_prelude: Document<'static>,
    /// The condition's own scrutinee (a bare counter compare, or `Continue`).
    pub condition_value: Document<'static>,
    /// Expression used as the next counter in the recursive call
    /// (e.g. `"call 'erlang':'+'(I, 1)"`).
    pub next_counter: Document<'static>,
    /// Initial counter argument for the first `apply` call: an integer literal
    /// (e.g. `1`) for `timesRepeat:`, or a variable (e.g. `StartVar`) for `to:do:`.
    pub initial_counter: Document<'static>,
    /// Optional Beamtalk block-parameter name to bind to the gensym'd counter.
    pub body_param: Option<String>,
    /// gensym'd Core Erlang counter variable name (e.g. `_loopidx3`).
    ///
    /// Used as the loop fun's first parameter and threaded through
    /// `condition_value`/`next_counter`. Produced by `fresh_temp_var` (leading
    /// underscore + a monotonic counter), so it does not collide with the common
    /// case of a user local named `i`, which maps to `I` via `to_core_var`. The
    /// unique suffix also keeps it distinct from underscore-prefixed user
    /// identifiers (which `to_core_var` passes through verbatim).
    pub counter: String,
}

impl CountedLoopFrame {
    /// ADR 0111 Addendum 15: builds this frame's `ThreadedStmt::ConditionalLoop::counter`.
    fn loop_counter(&self) -> LoopCounter {
        LoopCounter::new(
            self.counter.clone(),
            self.initial_counter.clone(),
            self.next_counter.clone(),
        )
    }
}

impl CoreErlangGenerator {
    pub(in crate::core_erlang) fn generate_repeat(
        &mut self,
        body: &Expression,
    ) -> Result<Document<'static>> {
        // repeat: infinite loop - execute body forever
        // Generate: letrec '_LoopN'/0 = fun () ->
        //     let _BodyFun = <body> in
        //     let _ = apply _BodyFun& () in apply '_LoopN'/0 ()
        // in apply '_LoopN'/0 ()

        let loop_fn = self.fresh_temp_var(threaded_ir::LOOP_FN_STEM);
        let body_var = self.fresh_temp_var("BodyFun");
        let body_code = self.expression_doc(body)?;
        Ok(docvec![
            "letrec ",
            leaf::fname(loop_fn.clone(), 0),
            " = fun () -> let ",
            leaf::var(body_var.clone()),
            " = ",
            body_code,
            " in let _ = ",
            // BT-4366: the body apply sits inside the loop's `letrec`.
            self.annotate_current_send_call(docvec!["apply ", leaf::var(body_var), " ()"]),
            " in apply ",
            leaf::fname(loop_fn.clone(), 0),
            " () in ",
            self.annotate_current_send_call(docvec!["apply ", leaf::fname(loop_fn, 0), " ()"]),
        ])
    }

    pub(in crate::core_erlang) fn generate_times_repeat_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        let plan = ThreadingPlan::new_for_letrec(self, body, None);
        self.emit_loop_convention_diagnostic(&plan, body.span);

        let n_var = self.fresh_temp_var("temp");
        let receiver_code = self.expression_doc(receiver)?;
        // gensym the loop counter so a user local named `i` (→ Core `I`)
        // cannot collide with the loop fun parameter.
        let counter = self.fresh_temp_var("loopidx");
        // BT-5190: the receiver is the count, and only `Integer` defines
        // `timesRepeat:`. A nil, Float or user-class receiver raises what the
        // pure send raises (`does_not_understand`, or `stateful_block_dispatch`
        // for a class with its own `timesRepeat:`) instead of being
        // term-ordered by `=<` (BT-5167 only raised a `type_error` for nil and
        // let a Float count run).
        let receiver_guard =
            Self::start_guard_doc(receiver, &n_var, Construct::TimesRepeat.selector());

        let frame = CountedLoopFrame {
            preamble: docvec![
                "let ",
                leaf::var(n_var.clone()),
                " = ",
                receiver_code,
                " in ",
                receiver_guard,
            ],
            fn_name: threaded_ir::REPEAT_LOOP_FN.to_string(),
            condition_prelude: Document::Nil,
            condition_value: docvec![
                "call 'erlang':'=<'(",
                leaf::var(counter.clone()),
                ", ",
                leaf::var(n_var),
                ")",
            ],
            next_counter: docvec!["call 'erlang':'+'(", leaf::var(counter.clone()), ", 1)"],
            initial_counter: leaf::int_lit(1),
            body_param: None,
            counter,
        };

        self.generate_counted_stateful_loop(&frame, body, &plan)
            .map(ThreadedCarrier::new)
    }

    pub(in crate::core_erlang) fn generate_to_do_with_mutations(
        &mut self,
        receiver: &Expression,
        limit: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        let plan = ThreadingPlan::new_for_letrec(self, body, None);
        self.emit_loop_convention_diagnostic(&plan, body.span);

        let start_var = self.fresh_temp_var("temp");
        let receiver_code = self.expression_doc(receiver)?;
        let end_var = self.fresh_temp_var("temp");
        let limit_code = self.expression_doc(limit)?;
        // gensym the loop counter (the block param is aliased to it).
        let counter = self.fresh_temp_var("loopidx");

        // Bind the block parameter name (e.g. "i" in [:i | ...])
        let body_param = body.parameters.first().map(|p| p.name.to_string());
        // BT-5215: a non-Integer start raises what the pure send raises.
        let start_guard = Self::start_guard_doc(receiver, &start_var, Construct::ToDo.selector());
        // BT-5167: a nil/non-number limit would be term-ordered by `=<` and a
        // writing block would loop forever; raise the same `type_error` as
        // the stdlib `Integer>>to:by:do:`.
        let number_guard =
            self.number_guard_doc(&start_var, &[(&end_var, "Interval limit must be a number")]);

        let frame = CountedLoopFrame {
            preamble: docvec![
                "let ",
                leaf::var(start_var.clone()),
                " = ",
                receiver_code,
                " in let ",
                leaf::var(end_var.clone()),
                " = ",
                limit_code,
                " in ",
                start_guard,
                number_guard,
            ],
            fn_name: threaded_ir::COUNTED_LOOP_FN.to_string(),
            condition_prelude: Document::Nil,
            condition_value: docvec![
                "call 'erlang':'=<'(",
                leaf::var(counter.clone()),
                ", ",
                leaf::var(end_var),
                ")",
            ],
            next_counter: docvec!["call 'erlang':'+'(", leaf::var(counter.clone()), ", 1)"],
            initial_counter: leaf::var(start_var),
            body_param,
            counter,
        };

        self.generate_counted_stateful_loop(&frame, body, &plan)
            .map(ThreadedCarrier::new)
    }

    /// BT-5136: `do case is_number(Step) and is_number(Limit) of 'false' ->
    /// raise type_error`. A nil or other non-number would otherwise be
    /// term-ordered by `erlang:>`/`<` and the loop would silently do nothing.
    fn number_guard_doc(&mut self, recv_var: &str, checks: &[(&str, &str)]) -> Document<'static> {
        let mut guards = Vec::new();
        for &(var, text) in checks {
            let msg_var = self.fresh_temp_var("NumMsg");
            let raise = form::let_in(
                leaf::var(msg_var.clone()),
                leaf::binary_lit(text),
                self.type_error_raise_doc(recv_var, &msg_var),
                Layout::Flat,
            );
            let is_number = form::call("erlang", "is_number", [leaf::var(var.to_string())]);
            guards.push(form::do_prefix(form::case_of(
                is_number,
                [
                    form::clause([leaf::atom("true")], None, leaf::atom("ok"), Layout::Flat),
                    form::clause([leaf::atom("false")], None, raise, Layout::Flat),
                ],
                Layout::Flat,
            )));
        }
        Document::Vec(guards)
    }

    /// BT-5215: `do case is_integer(Start) of 'false' -> <receiver guard>`.
    /// The start is the receiver of the `to:do:` / `to:by:do:` the loop stands
    /// in for, and only `Integer` defines those; any other start would be
    /// term-ordered by `=<` (a `nil` start silently ran zero iterations). The
    /// pure path sends the selector to the start, so the non-Integer branch
    /// runs the receiver guard every inlined writing fold already uses,
    /// `beamtalk_collection:guard_writing_fold/2`: `does_not_understand` when the
    /// start's class does not respond to `selector` (a `Float` start included),
    /// `stateful_block_dispatch` when it answers it with its own method, which
    /// the inlined loop would bypass, and `ok` only when a stdlib method answers
    /// it, which the loop stands in for. Checked before the limit and step, as
    /// the pure send fails on its receiver first.
    ///
    /// Elided only for an Integer literal start (the common `1 to: n do:`
    /// compiles exactly as before). A declared `:: Integer` is not proof:
    /// annotations are not enforced, and `=<` would order a `nil` silently.
    fn start_guard_doc(start: &Expression, start_var: &str, selector: &str) -> Document<'static> {
        if matches!(start, Expression::Literal(Literal::Integer(_), _)) {
            return Document::Nil;
        }
        let refuse = form::call(
            "beamtalk_collection",
            "guard_writing_fold",
            [leaf::var(start_var.to_string()), leaf::atom(selector)],
        );
        let is_integer = form::call("erlang", "is_integer", [leaf::var(start_var.to_string())]);
        form::do_prefix(form::case_of(
            is_integer,
            [
                form::clause([leaf::atom("true")], None, leaf::atom("ok"), Layout::Flat),
                form::clause([leaf::atom("false")], None, refuse, Layout::Flat),
            ],
            Layout::Flat,
        ))
    }

    /// BT-5098: `do case Step == 0 of 'true' -> raise 'false' -> 'ok' end`.
    /// The raise is the one `Object>>error:` lowering (`object_error_raise_doc`)
    /// that the stdlib `Integer>>to:by:do:` reaches through `self error:`, so
    /// both paths raise the same `user_error` (class from the receiver). Emitted
    /// once in the loop preamble, so the loop body pays nothing.
    fn zero_step_guard_doc(&mut self, recv_var: &str, step_var: &str) -> Document<'static> {
        let msg_var = self.fresh_temp_var("StepMsg");
        let raise = form::let_in(
            leaf::var(msg_var.clone()),
            leaf::binary_lit("Interval step cannot be zero"),
            self.object_error_raise_doc(recv_var, &msg_var),
            Layout::Flat,
        );
        let is_zero = form::call(
            "erlang",
            "==",
            [leaf::var(step_var.to_string()), leaf::int_lit(0)],
        );
        form::do_prefix(form::case_of(
            is_zero,
            [
                form::clause([leaf::atom("true")], None, raise, Layout::Flat),
                form::clause([leaf::atom("false")], None, leaf::atom("ok"), Layout::Flat),
            ],
            Layout::Flat,
        ))
    }

    pub(in crate::core_erlang) fn generate_to_by_do_with_mutations(
        &mut self,
        receiver: &Expression,
        limit: &Expression,
        step: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        let plan = ThreadingPlan::new_for_letrec(self, body, None);
        self.emit_loop_convention_diagnostic(&plan, body.span);

        let start_var = self.fresh_temp_var("temp");
        let receiver_code = self.expression_doc(receiver)?;
        let end_var = self.fresh_temp_var("temp");
        let limit_code = self.expression_doc(limit)?;
        let step_var = self.fresh_temp_var("temp");
        let step_code = self.expression_doc(step)?;
        // BT-5215: a non-Integer start raises what the pure send raises.
        let start_guard = Self::start_guard_doc(receiver, &start_var, Construct::ToByDo.selector());
        // BT-5098: a step of 0 raises, as `Integer>>to:by:do:` does. Checked
        // once here in the preamble (not per iteration).
        let number_guard = self.number_guard_doc(
            &start_var,
            &[
                (&step_var, "Interval step must be a number"),
                (&end_var, "Interval limit must be a number"),
            ],
        );
        let zero_step_guard = self.zero_step_guard_doc(&start_var, &step_var);
        // gensym the loop counter (the block param is aliased to it).
        let counter = self.fresh_temp_var("loopidx");

        let body_param = body.parameters.first().map(|p| p.name.to_string());

        let frame = CountedLoopFrame {
            preamble: docvec![
                "let ",
                leaf::var(start_var.clone()),
                " = ",
                receiver_code,
                " in let ",
                leaf::var(end_var.clone()),
                " = ",
                limit_code,
                " in let ",
                leaf::var(step_var.clone()),
                " = ",
                step_code,
                " in ",
                start_guard,
                number_guard,
                zero_step_guard,
            ],
            fn_name: threaded_ir::COUNTED_LOOP_FN.to_string(),
            condition_prelude: docvec![
                "let Continue = case call 'erlang':'>'(",
                leaf::var(step_var.clone()),
                ", 0) of ",
                "<'true'> when 'true' -> call 'erlang':'=<'(",
                leaf::var(counter.clone()),
                ", ",
                leaf::var(end_var.clone()),
                ") ",
                "<'false'> when 'true' -> ",
                "case call 'erlang':'<'(",
                leaf::var(step_var.clone()),
                ", 0) of ",
                "<'true'> when 'true' -> call 'erlang':'>='(",
                leaf::var(counter.clone()),
                ", ",
                leaf::var(end_var),
                ") ",
                "<'false'> when 'true' -> 'false' ",
                "end ",
                "end in ",
            ],
            condition_value: Document::Str("Continue"),
            next_counter: docvec![
                "call 'erlang':'+'(",
                leaf::var(counter.clone()),
                ", ",
                leaf::var(step_var),
                ")"
            ],
            initial_counter: leaf::var(start_var),
            body_param,
            counter,
        };

        self.generate_counted_stateful_loop(&frame, body, &plan)
            .map(ThreadedCarrier::new)
    }

    /// Generates a stateful counted loop using a `letrec`.
    ///
    /// Handles `timesRepeat:`, `to:do:`, and `to:by:do:` by accepting a `CountedLoopFrame`
    /// that captures the loop-type-specific preamble, condition, and step expression.
    ///
    /// In standard mode the fun signature is `(I, StateAcc)`.
    /// In direct-params mode (no field mutations) it is `(I, Var1, ..., VarN)`
    /// eliminating per-iteration `maps:get` / `maps:put` calls.
    ///
    /// ADR 0111 Addendum 15: lowers to one `ThreadedStmt::ConditionalLoop`
    /// node — `produces` is `[State@0]` plus one entry per family in
    /// `plan.threaded_families()` (at its own live version, since
    /// `self_version` never resets across
    /// `with_branch_context` — see `ThreadingPlan::capture_loop_family_params`);
    /// `counter` carries `frame`'s own gensym'd index name plus its
    /// initial/next expressions (ADR 0111 Addendum 2 Gap 1).
    pub(super) fn generate_counted_stateful_loop(
        &mut self,
        frame: &CountedLoopFrame,
        body: &Block,
        plan: &ThreadingPlan,
    ) -> Result<Document<'static>> {
        if plan.use_direct_params {
            return self.generate_counted_stateful_loop_direct(frame, body, plan);
        }
        if plan.use_hybrid_params {
            return self.generate_counted_stateful_loop_hybrid(frame, body, plan);
        }

        let (pack_doc, init_state) = plan.generate_pack_prefix(self);
        // ADR 0111 Addendum 9, Question 3 / ADR 0122 Decision 3 (BT-3515):
        // see `ThreadingPlan::capture_loop_family_params`'s doc comment —
        // captured before the body's own lowering runs, at most one entry
        // for a Letrec plan.
        let family_params = plan.capture_loop_family_params(self);

        self.push_scope();

        // Bind the block counter param if any (e.g. to:do: [:i | ...] → bind "i" → counter)
        if let Some(ref bt_name) = frame.body_param {
            self.bind_var(bt_name, &frame.counter);
        }

        // Unpack threaded locals at the top of each iteration (ADR
        // 0111 Addendum 15): the returned docs are real
        // `let I = call 'maps':'get'(...) in` text that must render at the
        // top of the letrec fun's own body, before the condition — legacy
        // pushed them into the fun-body `docs` vec immediately before
        // `frame.continue_header` (see `Self::generate_counted_stateful_loop`'s
        // pre-ADR-0111-Addendum-15 history); dropping this return value
        // leaves a threaded local's condition read wired to its PRE-LOOP
        // identity forever, never advancing across iterations.
        let unpack_docs = plan.generate_unpack_at_iteration_start(self);

        let condition_stmt = ThreadedStmt::Statement(frame.condition_prelude.clone(), body.span);
        let condition_value = ValueRef::Doc(frame.condition_value.clone());
        let condition: Vec<ThreadedStmt> = unpack_docs
            .into_iter()
            .map(|doc| ThreadedStmt::Statement(doc, body.span))
            .chain(std::iter::once(condition_stmt))
            .collect();

        let (mut body_stmts, ir_frame) = self.generate_letrec_body_ir(body, plan)?;

        self.pop_scope();

        // ADR 0122 Decision 3 (BT-3515): every threaded family's exit-arm
        // slot routes through the emission helper
        // (`plan.threaded_families()` carries at most one entry for a Letrec
        // plan).
        let exit_arm_tuple = {
            let ctx = RenderCtx::new(self);
            append_family_slots(
                docvec!["{'nil', StateAcc"],
                plan.threaded_families(),
                |prefix| {
                    family_params
                        .iter()
                        .find(|p| &p.prefix == prefix)
                        .expect("append_family_slots only ever asks for a family in `families`")
                        .gensym_seed(ir_frame)
                },
                &ctx,
            )
        };
        let exit_arm = docvec!["<'false'> when 'true' -> ", exit_arm_tuple, " end "];

        let mut produces = vec![VersionedVar::new(VersionPrefix::State, 0, ir_frame)];
        for param in &family_params {
            // ADR 0111 Addendum 15: see `Self::rebase_loop_seed`'s doc
            // comment for why this loop's own family `produces` entry must
            // be `Gensym`-seeded, not the method's live (possibly nonzero)
            // version.
            let real_seed = param.real_seed(ir_frame);
            let gensym_seed = param.gensym_seed(ir_frame);
            Self::rebase_loop_seed(&mut body_stmts, &real_seed, &gensym_seed);
            produces.push(gensym_seed);
        }
        // See `ConditionalLoop::outer_args`'s doc comment: the value
        // actually live at the call site for `produces[0]` is whatever
        // `generate_pack_prefix` produced above, never necessarily the
        // generic ambient-context "State" spelling its own derivation would
        // otherwise fall back to. A trailing family `produces` entry
        // (index 1, when present) needs no such override — it is already
        // `Gensym`-seeded above, and `Gensym` renders identically in every
        // context, so leaving `outer_args` one element short here
        // deliberately falls through to the SAME generic per-entry
        // derivation `render_loop_skeleton` uses for every other entry.
        let outer_args = vec![leaf::var(init_state)];

        let ir = vec![ThreadedStmt::ConditionalLoop {
            fn_name: frame.fn_name.clone(),
            mode: plan.threading_mode(),
            frame: ir_frame,
            threads: plan.threaded_locals.clone(),
            counter: Some(frame.loop_counter()),
            condition,
            condition_families: Vec::new(),
            condition_value,
            continue_arm: Document::Str("<'true'> when 'true' -> "),
            body: body_stmts,
            produces,
            outer_args: Some(outer_args),
            exit_arm,
            entry_line: self.current_send_call_site_line(),
            span: body.span,
        }];
        let errors = self.verify_threaded_ir(&ir);
        self.report_threaded_ir_verify_errors(
            &errors,
            "counted StateAcc ConditionalLoop",
            body.span,
        );
        let rendered = {
            let mut ctx = threaded_ir::RenderCtx::new(self);
            threaded_ir::render(&ir, &mut ctx)
        };

        Ok(docvec![pack_doc, frame.preamble.clone(), " ", rendered])
    }

    /// Direct-params variant of `generate_counted_stateful_loop`.
    ///
    /// Uses `fun (I, Var1, ..., VarN)` instead of `fun (I, StateAcc)`.
    /// The `StateAcc` map is rebuilt only once in the false (exit) arm.
    ///
    /// ADR 0111 Addendum 15: lowers to one `ThreadedStmt::ConditionalLoop`
    /// node — `produces` is each threaded local's `VersionPrefix::Local`
    /// seed; `counter` carries `frame`'s own gensym'd index.
    fn generate_counted_stateful_loop_direct(
        &mut self,
        frame: &CountedLoopFrame,
        body: &Block,
        plan: &ThreadingPlan,
    ) -> Result<Document<'static>> {
        // Build the fun parameter list: (<counter>, Var1, ..., VarN)
        let param_names: Vec<String> = plan
            .threaded_locals
            .iter()
            .map(|v| CoreErlangGenerator::to_core_erlang_var(v))
            .collect();

        // Captured BEFORE `push_scope`/`generate_unpack_at_iteration_start`
        // rebind each threaded local to its generic fun-parameter name —
        // see `ThreadingPlan::initial_direct_args`'s doc comment for why the
        // OUTER call's own argument can differ from that generic name (e.g.
        // a method parameter's own gensym'd `Args`-pattern binding).
        let initial_direct_args = plan.initial_direct_args(self);

        let scope = DirectParamsLoopScope {
            kind: DirectParamsKind::Direct,
            plan,
            body,
            condition: None,
            counter_param: frame
                .body_param
                .as_deref()
                .map(|bt_name| (bt_name, frame.counter.as_str())),
        };
        let outcome = self.with_direct_params_loop_scope(
            &scope,
            |this| {
                // Body — set in_direct_params_loop so nested list ops skip StateAcc repack.
                let prev_direct_params_loop = this.loop_mode.in_direct_params_loop;
                this.loop_mode.in_direct_params_loop = true;
                let lowered = this.generate_letrec_body_ir(body, plan);
                this.loop_mode.in_direct_params_loop = prev_direct_params_loop;
                lowered
            },
            // Build exit StateAcc using the INITIAL param names (current iteration values).
            |this, guarded_op_bracket| {
                let exit_stateacc =
                    plan.generate_exit_stateacc(&param_names, this, guarded_op_bracket);
                docvec!["<'false'> when 'true' -> ", exit_stateacc, " end "]
            },
        )?;
        let condition_stmt = ThreadedStmt::Statement(frame.condition_prelude.clone(), body.span);
        let condition_value = ValueRef::Doc(frame.condition_value.clone());
        let (body_stmts, ir_frame) = outcome.lowered;
        let (exit_arm, prestore) = (outcome.exit_stateacc, outcome.prestore);

        let produces: Vec<VersionedVar> = plan
            .threaded_locals
            .iter()
            .map(|name| VersionedVar::new(VersionPrefix::Local(name.clone()), 0, ir_frame))
            .collect();

        let ir = vec![ThreadedStmt::ConditionalLoop {
            fn_name: frame.fn_name.clone(),
            mode: plan.threading_mode(),
            frame: ir_frame,
            threads: plan.threaded_locals.clone(),
            counter: Some(frame.loop_counter()),
            condition: vec![condition_stmt],
            condition_families: Vec::new(),
            condition_value,
            continue_arm: Document::Str("<'true'> when 'true' -> "),
            body: body_stmts,
            produces,
            outer_args: Some(initial_direct_args.into_iter().map(leaf::var).collect()),
            exit_arm,
            entry_line: self.current_send_call_site_line(),
            span: body.span,
        }];
        let errors = self.verify_threaded_ir(&ir);
        self.report_threaded_ir_verify_errors(
            &errors,
            "counted direct-params ConditionalLoop",
            body.span,
        );
        let rendered = {
            let mut ctx = threaded_ir::RenderCtx::new(self);
            threaded_ir::render(&ir, &mut ctx)
        };

        Ok(docvec![frame.preamble.clone(), " ", prestore, rendered])
    }

    /// Full-extract variant of `generate_counted_stateful_loop`.
    ///
    /// Uses `fun (I, Var1, ..., VarN, RField1, ..., MField1, ...)` — locals, read-only fields,
    /// AND mutated fields as direct fun parameters. No `State` parameter.
    ///
    /// Field reads resolve to direct parameters. Field writes become simple variable
    /// rebindings (no `maps:put` per iteration). At loop exit, mutated fields are repacked
    /// into the initial State map.
    ///
    /// ADR 0111 Addendum 15: lowers to one `ThreadedStmt::ConditionalLoop`
    /// node — `produces` is locals then readonly then mutated fields
    /// (matching the param-list ordering below); `counter` carries `frame`'s
    /// own gensym'd index.
    fn generate_counted_stateful_loop_hybrid(
        &mut self,
        frame: &CountedLoopFrame,
        body: &Block,
        plan: &ThreadingPlan,
    ) -> Result<Document<'static>> {
        // BT-4180: the pre-extraction reads every field from it.
        plan.note_initial_state_read(self);
        let initial_state = plan.initial_state_var.clone();

        // Pre-extract ALL fields (readonly + mutated) before the letrec.
        // Each field is read once from the outer state via maps:get.
        // The leading space before "let" matches the surrounding Core Erlang formatting.
        let (pre_extract_docs, readonly_params, mutated_params) =
            self.pre_extract_hybrid_fields(plan, &initial_state, (" ", ""));

        // Fun param names: locals + readonly fields + mutated fields (NO State param).
        let local_param_names: Vec<String> = plan
            .threaded_locals
            .iter()
            .map(|v| CoreErlangGenerator::to_core_erlang_var(v))
            .collect();
        let mutated_param_names: Vec<String> =
            mutated_params.iter().map(|(_, v)| v.clone()).collect();

        let all_field_params: std::collections::HashMap<String, String> = readonly_params
            .iter()
            .cloned()
            .chain(mutated_params.iter().cloned())
            .collect();

        // Captured BEFORE `push_scope`/`generate_unpack_at_iteration_start`
        // rebind each threaded local to its generic fun-parameter name —
        // see `ThreadingPlan::initial_direct_args`'s doc comment for why the
        // OUTER call's own argument can differ from that generic name (e.g.
        // a method parameter's own gensym'd `Args`-pattern binding). The
        // readonly/mutated field params need no such correction — their
        // fun-parameter name IS the pre-extracted temp var already, both
        // inside the loop and at the outer call site.
        let initial_local_args = plan.initial_direct_args(self);

        // A hybrid loop cannot bracket (its parameters advance past the entry
        // `State`): the shared bracket's checkout only reports loud.
        let scope = DirectParamsLoopScope {
            kind: DirectParamsKind::Hybrid,
            plan,
            body,
            condition: None,
            counter_param: frame
                .body_param
                .as_deref()
                .map(|bt_name| (bt_name, frame.counter.as_str())),
        };
        let outcome = self.with_direct_params_loop_scope(
            &scope,
            // Run body with hybrid field params active.
            |this| this.generate_letrec_hybrid_body_ir(body, plan, &all_field_params),
            // Exit StateAcc: uses initial param names (current iteration's starting values).
            // In the exit arm (false branch), the body hasn't executed, so params are unchanged.
            |this, _bracket| {
                let exit_stateacc = plan.generate_exit_stateacc_full_extract(
                    &local_param_names,
                    &mutated_param_names,
                    &initial_state,
                    this,
                );
                docvec!["<'false'> when 'true' -> ", exit_stateacc, " end "]
            },
        )?;
        let condition_stmt = ThreadedStmt::Statement(frame.condition_prelude.clone(), body.span);
        let condition_value = ValueRef::Doc(frame.condition_value.clone());
        let (body_stmts, ir_frame) = outcome.lowered;
        let (exit_arm, nlr_errors) = (outcome.exit_stateacc, outcome.nlr_errors);

        let produces: Vec<VersionedVar> =
            plan.threaded_locals
                .iter()
                .map(|name| VersionedVar::new(VersionPrefix::Local(name.clone()), 0, ir_frame))
                .chain(readonly_params.iter().map(|(_, var)| {
                    VersionedVar::new(VersionPrefix::Gensym(var.clone()), 0, ir_frame)
                }))
                .chain(mutated_params.iter().map(|(_, var)| {
                    VersionedVar::new(VersionPrefix::Gensym(var.clone()), 0, ir_frame)
                }))
                .collect();

        let ir = vec![ThreadedStmt::ConditionalLoop {
            fn_name: frame.fn_name.clone(),
            mode: plan.threading_mode(),
            frame: ir_frame,
            threads: plan.threaded_locals.clone(),
            counter: Some(frame.loop_counter()),
            condition: vec![condition_stmt],
            condition_families: Vec::new(),
            condition_value,
            continue_arm: Document::Str("<'true'> when 'true' -> "),
            body: body_stmts,
            produces,
            outer_args: Some(
                initial_local_args
                    .into_iter()
                    .chain(readonly_params.iter().map(|(_, var)| var.clone()))
                    .chain(mutated_param_names.clone())
                    .map(leaf::var)
                    .collect(),
            ),
            exit_arm,
            entry_line: self.current_send_call_site_line(),
            span: body.span,
        }];
        let mut errors = self.verify_threaded_ir(&ir);
        errors.extend(nlr_errors);
        self.report_threaded_ir_verify_errors(&errors, "counted hybrid ConditionalLoop", body.span);
        let rendered = {
            let mut ctx = threaded_ir::RenderCtx::new(self);
            threaded_ir::render(&ir, &mut ctx)
        };

        Ok(docvec![
            frame.preamble.clone(),
            Document::Vec(pre_extract_docs),
            " ",
            rendered,
        ])
    }
}

#[cfg(test)]
mod tests {
    use crate::core_erlang::tests::codegen;

    #[test]
    fn test_repeat_generates_infinite_letrec_loop() {
        // BT-4589: a literal `[b] repeat` is canonicalised to
        // `[true] whileTrue: [b]`, so it lowers as that loop, whose condition
        // is always `'true'`.
        let src = "Actor subclass: Server\n  state: x = 0\n\n  run =>\n    [42] repeat\n";
        let code = codegen(src);
        assert!(
            code.contains("letrec"),
            "repeat should generate a letrec. Got:\n{code}"
        );
        assert!(
            code.contains("fun () -> 'true'"),
            "repeat's condition should be a constant `true`. Got:\n{code}"
        );
    }

    #[test]
    fn test_times_repeat_with_field_mutation_threads_actor_state() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // timesRepeat: with field mutation generates state-threading loop with StateAcc
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    3 timesRepeat: [self.n := self.n + 1]\n";
        let code = codegen(src);
        assert!(
            code.contains("letrec"),
            "timesRepeat: with mutation should generate a letrec. Got:\n{code}"
        );
        assert!(
            code.contains("StateAcc"),
            "timesRepeat: with mutation should thread state via StateAcc. Got:\n{code}"
        );
        assert!(
            code.contains("maps':'put'('n'"),
            "timesRepeat: body should update 'n' via maps:put. Got:\n{code}"
        );
    }

    #[test]
    fn test_to_do_with_field_mutation_generates_counted_loop_with_state() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // to:do: with field mutation generates a counted loop with state threading
        let src = "Actor subclass: Ctr\n  state: sum = 0\n\n  run =>\n    1 to: 5 do: [:i | self.sum := self.sum + i]\n";
        let code = codegen(src);
        assert!(
            code.contains("letrec"),
            "to:do: with mutation should generate a letrec. Got:\n{code}"
        );
        assert!(
            code.contains("StateAcc"),
            "to:do: with mutation should thread state via StateAcc. Got:\n{code}"
        );
        assert!(
            code.contains("maps':'put'('sum'"),
            "to:do: body should update 'sum' via maps:put. Got:\n{code}"
        );
    }

    // ── direct-params optimisation ──────────────────────────────────

    #[test]
    fn test_to_do_local_var_only_uses_direct_params() {
        // to:do: with only local-var mutations must use direct fun params, not StateAcc map.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    1 to: 5 do: [:i | sum := sum + i]\n    self.n := sum\n";
        let code = codegen(src);
        assert!(
            code.contains("letrec"),
            "to:do: with local mutation should generate a letrec. Got:\n{code}"
        );
        // Fun signature must be (<gensym'd counter>, Sum@), not (_, StateAcc).
        // the counter is gensym'd (e.g. `_loopidx3`) so it can never
        // collide with a user local named `i` (→ Core `I@`).
        assert!(
            code.contains("= fun (_loopidx") && code.contains(", Sum@) ->"),
            "direct-params: letrec fun should have gensym'd counter + Sum@ params. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "direct-params: letrec fun must not use StateAcc signature. Got:\n{code}"
        );
        // At most one maps:put for the local variable (the exit StateAcc rebuild).
        // Per-iteration maps:put is eliminated.
        assert!(
            code.match_indices("maps':'put'('__local__sum'").count() == 1,
            "direct-params: exactly one maps:put for local sum (exit rebuild). Got:\n{code}"
        );
        // Rebuild at exit must be present.
        assert!(
            code.contains("ExitSA"),
            "direct-params: exit StateAcc must be rebuilt before returning. Got:\n{code}"
        );
    }

    #[test]
    fn test_times_repeat_local_var_only_uses_direct_params() {
        // timesRepeat: with local-var-only mutation uses direct params.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    3 timesRepeat: [sum := sum + 1]\n    self.n := sum\n";
        let code = codegen(src);
        assert!(
            code.contains("= fun (_loopidx") && code.contains(", Sum@) ->"),
            "timesRepeat: direct-params: letrec fun should have gensym'd counter + Sum. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "timesRepeat: direct-params: must not use StateAcc signature. Got:\n{code}"
        );
        assert!(
            code.contains("ExitSA"),
            "timesRepeat: direct-params: exit StateAcc rebuild expected. Got:\n{code}"
        );
    }

    #[test]
    fn test_to_by_do_zero_step_guard_is_in_preamble_not_loop() {
        // BT-5098: the zero-step check runs once, before the letrec, and
        // raises the same user_error as `Integer>>to:by:do:`.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    1 to: 10 by: 2 do: [:i | sum := sum + i]\n    self.n := sum\n";
        let code = codegen(src);
        // The message is a Core Erlang binary literal (bytes), so key on the call.
        let guard = code
            .find("'with_message'")
            .expect("zero-step guard expected");
        let loop_fn = code.find("letrec").expect("letrec expected");
        assert!(
            guard < loop_fn,
            "zero-step guard must precede the letrec. Got:\n{code}"
        );
        assert_eq!(
            code.matches("'with_message'").count(),
            3,
            "step-number, limit-number and zero-step guards. Got:\n{code}"
        );
        assert!(code.contains("'user_error'"), "Got:\n{code}");
        assert!(code.contains("'type_error'"), "Got:\n{code}");
        assert!(
            code.contains("'beamtalk_primitive':'class_of'"),
            "class comes from the receiver, as `self error:`. Got:\n{code}"
        );
    }

    /// BT-5215: an Integer literal start (positive or negative) is proven, so
    /// the common `1 to: n do:` shape emits no start check.
    #[test]
    fn test_to_do_literal_start_emits_no_start_guard() {
        for loop_src in [
            "1 to: n do: [:i | sum := sum + i]",
            "1 to: n by: 2 do: [:i | sum := sum + i]",
            "-3 to: n do: [:i | sum := sum + i]",
        ] {
            let src = format!(
                "Actor subclass: Ctr\n  state: n = 0\n\n  run: n =>\n    sum := 0\n    {loop_src}\n    self.n := sum\n"
            );
            let code = codegen(&src);
            assert!(
                code.contains("letrec"),
                "inlined loop expected. Got:\n{code}"
            );
            assert!(
                !code.contains("'guard_writing_fold'"),
                "a literal start must not be checked. Got:\n{code}"
            );
        }
    }

    /// BT-5215: a non-literal start is checked once, before the limit/step
    /// checks and the letrec, and the non-number branch raises through the
    /// writing-fold receiver guard for the selector the loop stands in for.
    #[test]
    fn test_to_do_non_literal_start_guard_is_in_preamble() {
        for (loop_src, selector) in [
            ("s to: 10 do: [:i | sum := sum + i]", "'to:do:'"),
            ("s to: 10 by: 2 do: [:i | sum := sum + i]", "'to:by:do:'"),
            // A Float is not an Integer: the pure send raises DNU.
            ("1.5 to: 10 do: [:i | sum := sum + i]", "'to:do:'"),
        ] {
            let src = format!(
                "Actor subclass: Ctr\n  state: n = 0\n\n  run: s =>\n    sum := 0\n    {loop_src}\n    self.n := sum\n"
            );
            let code = codegen(&src);
            let guard = code
                .find("'beamtalk_collection':'guard_writing_fold'")
                .expect("start guard expected");
            assert_eq!(
                code.matches("'guard_writing_fold'").count(),
                1,
                "the start is checked once. Got:\n{code}"
            );
            let call = &code[guard..];
            assert!(
                call[..call.find(')').expect("call close")].contains(selector),
                "the guard names {selector}. Got:\n{code}"
            );
            // After the start guard: the limit guard, then the letrec.
            let loop_fn = call.find("letrec").expect("letrec after the start guard");
            assert!(
                call[..loop_fn].contains("'type_error'"),
                "start guard must precede the limit guard and the letrec. Got:\n{code}"
            );
        }
    }

    #[test]
    fn test_to_by_do_local_var_only_uses_direct_params() {
        // to:by:do: with local-var-only mutation uses direct params.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    1 to: 10 by: 2 do: [:i | sum := sum + i]\n    self.n := sum\n";
        let code = codegen(src);
        assert!(
            code.contains("= fun (_loopidx") && code.contains(", Sum@) ->"),
            "to:by:do: direct-params: letrec fun should have gensym'd counter + Sum. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "to:by:do: direct-params: must not use StateAcc signature. Got:\n{code}"
        );
        assert!(
            code.contains("ExitSA"),
            "to:by:do: direct-params: exit StateAcc rebuild expected. Got:\n{code}"
        );
    }

    // ── full-extract direct-params + field extraction ───────

    #[test]
    fn test_to_do_field_plus_local_mutation_uses_full_extract() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // When both field AND local vars are mutated, full-extract mode
        // extracts mutated fields to direct params (no State param in loop).
        // BT-4121: the body holds no guarded operator; one would route the
        // loop to `StateAcc` (a hybrid loop cannot bracket its slow path).
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    1 to: 5 do: [:i | sum := i. self.n := sum]\n    self.n := sum\n";
        let code = codegen(src);
        assert!(
            code.contains("letrec"),
            "full-extract: should generate a letrec. Got:\n{code}"
        );
        // Fun signature must NOT have State — mutated field 'n' is a direct param.
        assert!(
            !code.contains(", Sum@, State) ->"),
            "full-extract: letrec fun must not have State as param. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "full-extract: letrec fun must not use StateAcc signature. Got:\n{code}"
        );
        // Mutated field 'n' is pre-extracted before the letrec.
        assert!(
            code.contains("NField"),
            "full-extract: mutated field 'n' should be extracted as NField param. Got:\n{code}"
        );
        // Field 'n' is pre-extracted with maps:get('n') and repacked at exit.
        assert!(
            code.contains("maps':'get'('n'"),
            "full-extract: field 'n' should be pre-extracted via maps:get. Got:\n{code}"
        );
        // Exit arm packs mutated field AND locals back.
        // Verify the repack is inside the exit arm (near ExitSA), not just from
        // the trailing `self.n := sum` outside the loop.
        assert!(
            code.match_indices("maps':'put'('n'").count() >= 2,
            "full-extract: exit arm must repack 'n' (separate from post-loop assignment). Got:\n{code}"
        );
        assert!(
            code.contains("maps':'put'('__local__sum'"),
            "full-extract: exit arm must pack sum into ExitSA. Got:\n{code}"
        );
    }

    #[test]
    fn test_times_repeat_field_plus_local_mutation_uses_full_extract() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // BT-4121: see `test_to_do_field_plus_local_mutation_uses_full_extract`.
        // timesRepeat: with both field + local mutations uses full-extract mode.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    3 timesRepeat: [sum := 1. self.n := sum]\n    self.n := sum\n";
        let code = codegen(src);
        // No State in fun signature.
        assert!(
            !code.contains(", Sum@, State) ->"),
            "timesRepeat: full-extract: must not have State as param. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "timesRepeat: full-extract: must not use StateAcc signature. Got:\n{code}"
        );
        // Mutated field 'n' is a direct param.
        assert!(
            code.contains("NField"),
            "timesRepeat: full-extract: 'n' should be extracted as NField param. Got:\n{code}"
        );
        // Exit arm repacks 'n' (separate from post-loop `self.n := sum`).
        assert!(
            code.match_indices("maps':'put'('n'").count() >= 2,
            "timesRepeat: full-extract: exit arm must repack 'n'. Got:\n{code}"
        );
        // Exit arm packs locals back.
        assert!(
            code.contains("maps':'put'('__local__sum'"),
            "timesRepeat: full-extract: exit arm must pack sum into ExitSA. Got:\n{code}"
        );
    }

    #[test]
    fn test_to_by_do_field_plus_local_mutation_uses_full_extract() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // to:by:do: with both field + local mutations uses full-extract mode.
        // BT-4121: see `test_to_do_field_plus_local_mutation_uses_full_extract`.
        let src = "Actor subclass: Ctr\n  state: n = 0\n\n  run =>\n    sum := 0\n    1 to: 10 by: 2 do: [:i | sum := i. self.n := sum]\n    self.n := sum\n";
        let code = codegen(src);
        assert!(
            !code.contains(", Sum@, State) ->"),
            "to:by:do: full-extract: must not have State as param. Got:\n{code}"
        );
        assert!(
            !code.contains(", StateAcc) ->"),
            "to:by:do: full-extract: must not use StateAcc signature. Got:\n{code}"
        );
        assert!(
            code.contains("NField"),
            "to:by:do: full-extract: 'n' should be extracted as NField param. Got:\n{code}"
        );
        // Exit arm repacks 'n' (separate from post-loop `self.n := sum`).
        assert!(
            code.match_indices("maps':'put'('n'").count() >= 2,
            "to:by:do: full-extract: exit arm must repack 'n'. Got:\n{code}"
        );
        assert!(
            code.contains("maps':'put'('__local__sum'"),
            "to:by:do: full-extract: exit arm must pack sum into ExitSA. Got:\n{code}"
        );
    }

    // ── value-type local threading for counted loops ────────────────

    #[test]
    fn test_value_type_to_do_write_only_threads_local() {
        // `[:i | last := i]` mutates an outer local write-only. In value-type
        // context this must thread `last` back via the {'nil', StateAcc} tuple even
        // though it is never read inside the block.
        let src = "Object subclass: Calc\n\n  run =>\n    last := 0\n    1 to: 5 do: [:i | last := i]\n    last\n";
        let code = codegen(src);
        assert!(
            code.contains("CountedLoopResult"),
            "value-type to:do: should bind loop result to CountedLoopResult. Got:\n{code}"
        );
        assert!(
            code.contains("element'(2,"),
            "value-type to:do: should extract state from element 2. Got:\n{code}"
        );
        assert!(
            code.contains("maps':'get'('__local__last'"),
            "value-type to:do: should extract write-only local 'last'. Got:\n{code}"
        );
    }

    #[test]
    fn test_value_type_to_do_read_write_threads_local() {
        // read+write `[:i | sum := sum + i]` must thread `sum` back to the caller.
        let src = "Object subclass: Calc\n\n  run =>\n    sum := 0\n    1 to: 5 do: [:i | sum := sum + i]\n    sum\n";
        let code = codegen(src);
        assert!(
            code.contains("maps':'get'('__local__sum'"),
            "value-type to:do: should extract 'sum' from state. Got:\n{code}"
        );
    }

    #[test]
    fn test_value_type_times_repeat_write_only_threads_local() {
        // timesRepeat: with a write-only outer-local mutation threads it back.
        let src = "Object subclass: Calc\n\n  run =>\n    last := 0\n    3 timesRepeat: [last := 7]\n    last\n";
        let code = codegen(src);
        assert!(
            code.contains("maps':'get'('__local__last'"),
            "value-type timesRepeat: should extract write-only local 'last'. Got:\n{code}"
        );
    }

    #[test]
    fn test_value_type_to_by_do_threads_local() {
        // to:by:do: threads outer-local mutations in value-type context.
        let src = "Object subclass: Calc\n\n  run =>\n    last := 0\n    1 to: 10 by: 2 do: [:i | last := i]\n    last\n";
        let code = codegen(src);
        assert!(
            code.contains("maps':'get'('__local__last'"),
            "value-type to:by:do: should extract write-only local 'last'. Got:\n{code}"
        );
    }

    #[test]
    fn test_value_type_counted_loop_last_expr_unwraps_nil() {
        // a mutating counted loop as the method's LAST expression must return
        // the loop's logical value (element 1 = nil), not the raw {'nil', StateAcc} tuple.
        let src = "Object subclass: Calc\n\n  run =>\n    sum := 0\n    1 to: 5 do: [:i | sum := sum + i]\n";
        let code = codegen(src);
        assert!(
            code.contains("element'(1,"),
            "last-expr counted loop should unwrap element 1 (nil). Got:\n{code}"
        );
    }

    #[test]
    fn test_to_do_readonly_field_pre_extracted_as_direct_param() {
        let _pin = crate::core_erlang::tests::pin_threaded_lowering();
        // When the loop body reads a field that it never writes, that field is
        // pre-extracted before the letrec and passed as a direct fun parameter.
        // Body reads self.step (readonly) and writes self.n + local sum (hybrid mode).
        // BT-4121: the body holds no guarded operator; one would route the
        // loop to `StateAcc` (a hybrid loop cannot bracket its slow path).
        let src = "Actor subclass: Ctr\n  state: n = 0\n  state: step = 1\n\n  run =>\n    sum := 0\n    1 to: 5 do: [:i | sum := self.step. self.n := i]\n    sum\n";
        let code = codegen(src);
        // Hybrid mode triggered (field write for n, local sum).
        assert!(
            !code.contains(", StateAcc) ->"),
            "readonly field: must not use StateAcc signature. Got:\n{code}"
        );
        // Readonly field pre-extracted before the letrec with maps:get.
        assert!(
            code.contains("maps':'get'('step'"),
            "readonly field: 'step' should be pre-extracted via maps:get. Got:\n{code}"
        );
        // The pre-extracted value used as a fun parameter (StepField1 or similar).
        assert!(
            code.contains("StepField"),
            "readonly field: fun should have a StepField param. Got:\n{code}"
        );
        // Inside the loop, self.step should NOT generate additional maps:get for 'step'.
        // The single maps:get is the pre-extraction; body uses the param directly.
        assert!(
            code.match_indices("maps':'get'('step'").count() == 1,
            "readonly field: exactly one maps:get for 'step' (pre-extraction only). Got:\n{code}"
        );
        // Mutable field 'n' still uses maps:put for writes.
        assert!(
            code.contains("maps':'put'('n'"),
            "readonly field: 'n' writes should still use maps:put. Got:\n{code}"
        );
    }
}

#[cfg(test)]
mod bt2363_nested_counted_loops {
    use crate::core_erlang::tests::codegen;

    // A nested `timesRepeat:` mutating an outer local must thread the inner
    // loop's `{value, StateAcc}` result back out through the OUTER loop. Previously the
    // outer loop was emitted as a plain `beamtalk_message_dispatch:send` (no threading)
    // and the inner mutation was dropped, returning 0 instead of the accumulated value.
    #[test]
    fn test_nested_times_repeat_threads_outer_local() {
        let src = "Object subclass: NestedRepro\n\n  run =>\n    total := 0\n    3 timesRepeat: [2 timesRepeat: [total := total + 1]]\n    total\n";
        let code = codegen(src);
        // Outer loop must thread via StateAcc (not direct-params), so it can unpack the
        // inner loop's tuple result.
        assert!(
            code.contains("fun (_loopidx") && code.contains(", StateAcc) ->"),
            "outer nested-loop must use StateAcc threading, not direct-params. Got:\n{code}"
        );
        // ADR 0131 Phase 2b: the inner loop is a local-threading producer in the
        // outer loop's `StateAcc` frame: its tuple result is bound to a carrier,
        // `total` is read back from element(2) of it and `Put` into the outer
        // loop's own `StateAcc`, which the next outer iteration receives.
        assert!(
            code.contains("let _ThreadedResult"),
            "outer loop must bind the inner loop result to a producer carrier. Got:\n{code}"
        );
        assert!(
            code.contains("element'(2, _ThreadedResult"),
            "outer loop must extract element(2) of the inner loop tuple. Got:\n{code}"
        );
        assert!(
            code.contains("let StateAcc1 = call 'maps':'put'('__local__total'"),
            "the rebound `total` must be Put into the outer StateAcc. Got:\n{code}"
        );
        // `total` is packed/unpacked under the __local__ key throughout.
        assert!(
            code.contains("maps':'get'('__local__total'")
                && code.contains("maps':'put'('__local__total'"),
            "nested loop must thread 'total' under the __local__ key. Got:\n{code}"
        );
    }

    // write-only outer-local mutation inside a nested counted loop must also be
    // threaded back (the read+write detector alone misses write-only mutations).
    #[test]
    fn test_nested_times_repeat_write_only_outer_local_threaded() {
        let src = "Object subclass: NestedRepro\n\n  run =>\n    last := 0\n    3 timesRepeat: [2 timesRepeat: [last := 7]]\n    last\n";
        let code = codegen(src);
        assert!(
            code.contains("maps':'get'('__local__last'"),
            "write-only nested mutation of 'last' must be threaded. Got:\n{code}"
        );
    }

    // Copilot review: the inner counted loop may be parenthesized
    // (`(2 timesRepeat: [...])`). The cross-scope mutation collectors must peel
    // parens or the write-only detection is silently skipped.
    #[test]
    fn test_nested_parenthesized_times_repeat_threaded() {
        let src = "Object subclass: NestedRepro\n\n  run =>\n    last := 0\n    3 timesRepeat: [(2 timesRepeat: [last := 7])]\n    last\n";
        let code = codegen(src);
        assert!(
            code.contains("maps':'get'('__local__last'"),
            "parenthesized nested mutation of 'last' must be threaded. Got:\n{code}"
        );
    }
}
