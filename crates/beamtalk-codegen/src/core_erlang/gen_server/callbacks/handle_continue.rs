// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor `gen_server` callbacks: `handle_continue/2` (queued actions and the `initialize` step) (split from `callbacks`, BT-5041).
//!
//! **DDD Context:** Compilation — Code Generation

use crate::core_erlang::CoreErlangGenerator;
use crate::core_erlang::sentinel_tags;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, INDENT, leaf, line, nest};
use beamtalk_core::ast::Module;

use super::{arm, arm_inline, bind, case_block, noreply};

impl CoreErlangGenerator {
    /// Generates the `handle_continue/2` callback.
    ///
    /// ADR 0078: the `initialize` step runs the `initialize` of every class in
    /// the hierarchy, parent-first, through `beamtalk_actor_initialize:run/2`,
    /// which reads the chain from the class table (BT-7119). Afterwards the
    /// post-initialize check validates that every typed-no-default field (from
    /// any class in the chain) was set.
    ///
    /// This runs after `init/1` returns, so the `gen_server` message loop is
    /// active and self-sends do not deadlock. OTP guarantees no other messages
    /// are processed before `handle_continue`.
    ///
    /// # Generated Code
    ///
    /// ```erlang
    /// 'handle_continue'/2 = fun (Continue, State) ->
    ///     case Continue of
    ///         <'initialize'> when 'true' ->
    ///             case call 'beamtalk_actor_initialize':'run'('Counter', State) of
    ///                 <{'ok', InitNewState}> when 'true' ->
    ///                     <post-init check on InitNewState>
    ///                 <InitStop> when 'true' -> InitStop
    ///             end
    ///         <{'$bt_continue', [{CastSelector, CastArgs}|ContRest]}> when 'true' -> ...
    ///         <_> when 'true' -> {'noreply', State}
    ///     end
    /// ```
    pub(in crate::core_erlang) fn generate_handle_continue(
        &self,
        module: &Module,
    ) -> Document<'static> {
        let module_name = self.module_name.clone();

        // Find typed-no-default fields (leaf + ancestors) for
        // post-initialize validation.
        let current_class = self.current_class(module);
        let leaf_class_name =
            current_class.map_or_else(|| module_name.clone(), |c| c.name.name.clone());
        let state_keys_owned = self.committed_state_keys(module);
        let state_keys = state_keys_owned.as_ref();
        let success_body = self.generate_post_initialize_check(
            current_class,
            module,
            state_keys,
            &leaf_class_name,
        );

        // The chain is read from the class table at each start (BT-7119), so a
        // class above this one can gain or lose its `initialize` in a reload.
        let inner = case_block(
            form::call(
                "beamtalk_actor_initialize",
                "run",
                [leaf::atom(self.class_name()), leaf::var("State")],
            ),
            [
                arm(
                    [form::tuple([leaf::atom("ok"), leaf::var("InitNewState")])],
                    success_body,
                ),
                // `{'stop', Reason, State}`, already logged.
                arm_inline([leaf::var("InitStop")], leaf::var("InitStop")),
            ],
        );

        let wrapped = Self::pending_actions_wrap(case_block(
            leaf::var("Continue"),
            [
                arm([leaf::atom("initialize")], inner),
                // BT-3968: one queued `self continueWith:`
                // step. The rest of the queue is seeded back
                // first (FIFO: a request made by this step
                // runs after them), then the step dispatches
                // through the very same case as a
                // fire-and-forget cast — pdict stash/restore,
                // strip_local_temps, notify_state_change and
                // the shared no-reply error arms, so a raising
                // step crashes the actor (ADR 0134) — by binding
                // CastSelector / CastArgs in the pattern.
                arm(
                    [form::tuple([
                        leaf::atom(sentinel_tags::CONTINUE),
                        docvec!["[{CastSelector, CastArgs}|ContRest]"],
                    ])],
                    bind(
                        leaf::var("_ContSeeded"),
                        form::call(
                            "beamtalk_actor",
                            "seed_pending_continuations",
                            [leaf::var("ContRest")],
                        ),
                        Self::cast_dispatch_case(&module_name, state_keys),
                    ),
                ),
                arm_inline([leaf::var("_")], noreply(leaf::var("State"))),
            ],
        ));

        let doc = docvec![
            form::fun_def(
                "handle_continue",
                [leaf::var("Continue"), leaf::var("State")],
                docvec![
                    // BT-3992: once the `initialize` step (with its pending
                    // actions applied) has its final result, tell the starter
                    // startup is over — before OTP runs any continuation
                    // `initialize` requested. A no-op for every other step.
                    //
                    // `in` sits on its own line here, a layout no
                    // `form::let_in` produces.
                    "let _ContinueResult =",
                    nest(INDENT, docvec![line(), wrapped]),
                    line(),
                    "in ",
                    form::call(
                        "beamtalk_actor",
                        "ack_initialized",
                        [leaf::var("Continue"), leaf::var("_ContinueResult")],
                    ),
                ],
                Layout::Block,
            ),
            "\n",
            "\n",
        ];
        doc
    }
}
