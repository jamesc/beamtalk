// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! [`LoopMode`]: the generator's loop-body context — fields that used
//! to live as separate [`CoreErlangGenerator`](crate::core_erlang::generator::CoreErlangGenerator)
//! fields, now grouped into one `control_flow`-owned value so the state
//! `control_flow` reads and writes while compiling a loop body is scoped to
//! a single field rather than scattered across the generator's own
//! namespace.

/// Generator state that only has meaning while compiling a loop body:
/// direct-params mode flags and the side channels a loop body hands its
/// caller.
#[derive(Debug, Default)]
pub(in crate::core_erlang) struct LoopMode {
    /// When `true`, the generator is inside a direct-params counted
    /// loop body, where there is no `StateAcc` variable in scope. A nested
    /// construct that threads locals is a local-threading producer there (ADR
    /// 0131) and clears this flag while it lowers
    /// (`with_cleared_direct_params_loop`); other statement lowerings read it to
    /// decide how to emit a closed or open value.
    pub(in crate::core_erlang) in_direct_params_loop: bool,
    /// ADR 0118 phase 5b: narrow side-channel — set deep inside
    /// `generate_expression` (`generate_list_do_with_mutations`/
    /// `generate_dict_do_with_mutations`) exactly when a mutation-threaded
    /// `do:`/dict-`do:` nested in a direct-params loop (`in_direct_params_loop`)
    /// leaves its returned `Document` as an open, dangling let-chain that
    /// answers `do:`'s own `nil` contract rather than a single value. Read
    /// by `threaded_expression`'s generic fallback, which converts it into
    /// the `ThreadedValue` shape every other producer already returns
    /// (`value: ValueRef::Literal("'nil'")`), and by the annotation guard in
    /// `generate_expression` to skip line annotations on the open chain.
    /// Reset to `false` by `threaded_expression` before each compile it
    /// wraps this way; never read or written anywhere else.
    pub(in crate::core_erlang) direct_params_do_open_chain: bool,
    /// BT-3562: for a direct-params `whileTrue:`/`whileFalse:`/
    /// counted loop (locals-only threading — no `StateAcc` accumulator
    /// parameter is ever bound in its `letrec` fun), the enclosing state
    /// variable name exactly as [`super::super::generator::CoreErlangGenerator::current_state_var`]
    /// reported it immediately BEFORE entering the loop body (before
    /// `with_branch_context` resets `state_version` to 0 and `in_loop_body`
    /// starts rendering that same accessor as `StateAcc*`). A direct-params
    /// loop's body is guaranteed to contain no field WRITES
    /// (`ThreadingPlan::select_direct_params`'s `!body_analysis.has_state_effects()`
    /// guard), so the state map is never rebuilt inside the loop — this
    /// captured name stays correct on every iteration, and (unlike
    /// `StateAcc`/`StateAcc0`) is still a real, lexically-in-scope Core
    /// Erlang variable, since the loop's `letrec` fun is a genuine closure
    /// over its enclosing function. `generate_field_access`/the bare-field
    /// fallback consult this (via
    /// [`super::super::generator::CoreErlangGenerator::current_field_read_state_var`])
    /// for a bare mid-body field READ instead of blindly deriving `StateAcc`
    /// from `in_loop_body` — the gap that made such a read compile to a
    /// reference to a `StateAcc` variable the loop never actually bound.
    /// `None` outside a direct-params loop, or when a direct-params loop
    /// site hasn't been updated to capture it (the accessor then falls back
    /// to the previous `current_state_var()` behaviour, unchanged).
    ///
    /// BT-4178: a tuple-accumulator fold binds no `StateAcc` map either (its
    /// lambda's accumulator is a tuple of locals), and its body writes no
    /// field (`ThreadingPlan::select_tuple_acc`), so
    /// `generate_foldl_loop_body` captures the fold's entry state here too.
    pub(in crate::core_erlang) direct_params_outer_state_var: Option<String>,
    /// BT-4178: one log per tuple-accumulator fold body being lowered,
    /// innermost last: every name
    /// `CoreErlangGenerator::current_field_read_state_var` answers inside
    /// it. The fold's checkout verifies each is its entry state
    /// (`threaded_ir::verify_tuple_acc_state_reads`). Behind a `RefCell`
    /// because the accessor takes `&self`.
    pub(in crate::core_erlang) tuple_acc_state_reads: std::cell::RefCell<Vec<Vec<String>>>,
    /// BT-4629: the body-block span of the one `do:`/`doWithKey:` fold whose
    /// threaded locals nobody reads afterwards (a local-threading producer
    /// with a `Discard` tail, `ProducerTail::Discard`). Armed by
    /// `lower_construct_tuple` around the construct's lowering and consumed
    /// (`take_discarded_fold`) at the fold's entry, so a nested fold never
    /// sees it. The closed tuple/bare form then answers `{'nil'}` instead of
    /// repacking the locals into a `{'nil', Map}` carrier nobody unpacks.
    pub(in crate::core_erlang) discarded_fold_block: Option<beamtalk_core::source_analysis::Span>,
}

impl LoopMode {
    /// Creates a fresh `LoopMode` with every field at its inactive default
    /// (`false`/`None`/empty) — the state a generator starts in and returns
    /// to between loop bodies.
    pub(in crate::core_erlang) fn new() -> Self {
        Self::default()
    }
}
