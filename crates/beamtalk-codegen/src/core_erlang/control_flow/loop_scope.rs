// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The scope bracket shared by the two direct-params letrec loop emitters
//! (`generate_while_loop_direct`, `generate_counted_stateful_loop_direct`)
//! (BT-4888).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Both lower a loop whose `letrec` fun binds each threaded local as a direct
//! parameter instead of a `StateAcc` map. The sequence around the body is the
//! same in each and used to be written once per emitter, held together by
//! "mirrors the identical … fix" comments:
//!
//! 1. capture the pre-loop `State` variable name in
//!    [`LoopMode::direct_params_outer_state_var`] — the loop's `letrec` fun
//!    binds no `StateAcc`, so a bare mid-body field read needs *some* real,
//!    lexically-in-scope name for the actor state (BT-3562). A loop nested in
//!    another direct-params loop reuses the OUTER loop's captured name (by
//!    then `in_loop_body` is already set, so `current_state_var()` would name
//!    a `StateAcc*` variable one level too deep that no fun ever bound). It
//!    is restored when the body is lowered;
//! 2. push a variable scope;
//! 3. bind the counter parameter (counted loops) and register the
//!    threaded-local → parameter bindings;
//! 4. lower the condition and body (the caller's closure);
//! 5. build the exit `StateAcc` (the caller's closure) and pop the scope.
//!
//! [`LoopMode::direct_params_outer_state_var`]: super::loop_mode::LoopMode::direct_params_outer_state_var

use super::super::{CoreErlangGenerator, Result};
use super::plan::ThreadingPlan;
use beamtalk_cerl_doc::Document;

/// What the loop being lowered looks like to [`CoreErlangGenerator::with_direct_params_loop_scope`].
pub(super) struct DirectParamsLoopScope<'a> {
    pub plan: &'a ThreadingPlan,
    /// `(Beamtalk name, Core var)` of a counted loop's block parameter.
    pub counter_param: Option<(&'a str, &'a str)>,
}

/// What [`CoreErlangGenerator::with_direct_params_loop_scope`] hands back.
pub(super) struct DirectParamsLoopOutcome<B> {
    /// Whatever the `lower` closure answered.
    pub lowered: B,
    /// The exit-arm `StateAcc` the `exit_stateacc` closure built.
    pub exit_stateacc: Document<'static>,
}

impl CoreErlangGenerator {
    /// Runs `lower` (the condition + body) inside the shared direct-params
    /// loop bracket described in the [module docs](self), then builds
    /// the exit `StateAcc` with `exit_stateacc` (which sees what `lower`
    /// answered, e.g. the loop's frame) before popping the scope.
    pub(super) fn with_direct_params_loop_scope<B>(
        &mut self,
        scope: &DirectParamsLoopScope<'_>,
        lower: impl FnOnce(&mut Self) -> Result<B>,
        exit_stateacc: impl FnOnce(&mut Self, &B) -> Document<'static>,
    ) -> Result<DirectParamsLoopOutcome<B>> {
        // (1) Capture the pre-loop `State` name.
        let prev_outer_state = self.loop_mode.direct_params_outer_state_var.take();
        self.loop_mode.direct_params_outer_state_var = Some(
            prev_outer_state
                .clone()
                .unwrap_or_else(|| self.current_state_var()),
        );

        self.push_scope();
        if let Some((bt_name, core_var)) = scope.counter_param {
            self.bind_var(bt_name, core_var);
        }
        // No unpack docs in direct mode (structurally guaranteed by
        // `generate_unpack_at_iteration_start`'s own `if !use_direct_params`
        // guard) — this only registers each threaded local's parameter binding.
        scope.plan.generate_unpack_at_iteration_start(self);

        let lowered = lower(self)?;
        self.loop_mode.direct_params_outer_state_var = prev_outer_state;

        let exit_stateacc = exit_stateacc(self, &lowered);
        self.pop_scope();
        Ok(DirectParamsLoopOutcome {
            lowered,
            exit_stateacc,
        })
    }
}
