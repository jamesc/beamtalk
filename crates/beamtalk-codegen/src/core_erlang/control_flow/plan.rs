// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `ThreadingPlan` — the pre-computed contract for threading mutable state
//! through a loop or fold body, plus the mode-selection predicates that
//! build it.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! split out of `control_flow/mod.rs`, no logic changes.

use super::super::threaded_ir::{
    ClassMethodDefect, FoldAccShape, FoldCarry, FrameId, RebindFrame, RebindFrameKind,
    StateAccFallbackReason, ThreadingMode, VerifyError, VersionPrefix, VersionedVar,
};
use super::super::threaded_rebind::RebindNaming;
use super::super::{CodeGenContext, CoreErlangGenerator, block_analysis};
use super::analysis::ThreadedFamilies;
use super::family_slots::FoldFamilySlots;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::{Document, join, leaf};
use beamtalk_core::ast::Expression;
use beamtalk_core::source_analysis::Span;

// ─── ThreadingPlan ────────────────────────────────────────────────────────────

/// Selects the naming convention for state-map keys.
#[derive(Clone, Debug)]
pub(in crate::core_erlang) enum KeyStyle {
    /// `__local__x` prefix (actor and value-type methods).
    LocalPrefixed,
    /// Plain variable name (REPL mode).
    ReplPlain,
}

/// ADR 0111 Phase C completion: classifies which family of
/// `TupleAcc`-mode accumulator shape a foldl list-op uses, each with its own
/// canonical leading gate-slot count — the reserved tuple positions ahead of
/// the threaded locals that hold the op's own in-flight result/continuation
/// state. This is the "per-op declaration" / lowering-time source
/// [`threaded_ir::VerifyError::EarlyExitGateSlotMismatch`] cross-checks
/// against the unpack node's own rendering-time `gate_slots` (each call
/// site's own `index_offset - 1`, passed as `generate_foldl_loop_body`'s
/// `node_gate_slots` parameter) —
/// see [`threaded_ir::build_tuple_acc_unpack`]'s doc comment for the full
/// independent-derivation rationale.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(in crate::core_erlang) enum ListOpKind {
    /// `do:` / dict `do:`/`doWithKey:` — no gate slots: `{Var1, ..., VarN}`.
    Do,
    /// `collect:`/`select:`/`reject:`/`inject:into:`/`anySatisfy:`/
    /// `allSatisfy:`/`count:`/`flatMap:`/`groupBy:` — one gate slot
    /// (`{Acc, Var1, ...}`).
    Accumulate,
    /// `detect:`/`takeWhile:`/`dropWhile:`/`partition:` — two gate slots
    /// (`{Result1, Result2, Var1, ...}`): either an early-exit found-item/
    /// continue-flag pair, or (`partition:`) two result lists — same shape,
    /// different semantics, so the SAME gate-slot count applies even though
    /// `partition:` never early-exits.
    TwoSlot,
}

impl ListOpKind {
    /// The canonical leading gate-slot count for this op family — the
    /// `mode_gate_slots` half of this type's independent derivation.
    pub(in crate::core_erlang) const fn gate_slots(self) -> usize {
        match self {
            Self::Do => 0,
            Self::Accumulate => 1,
            Self::TwoSlot => 2,
        }
    }
}

/// Pre-computed contract for threading mutable state through a loop body.
///
/// Created once per loop and shared across pack / unpack / extract steps,
/// eliminating the copy-paste that previously existed in 7+ generators.
#[allow(
    clippy::struct_excessive_bools,
    reason = "each bool is an independent, mutually-orthogonal threading-mode flag \
              (direct-params / tuple-acc / class-vars), not encodable \
              as a single state machine — mirrors CoreErlangGenerator's own allow"
)]
pub(in crate::core_erlang) struct ThreadingPlan {
    /// Variables that must be threaded through the loop's `StateAcc`.
    pub threaded_locals: Vec<String>,
    /// The `StateAcc` variable name in effect before the loop begins.
    pub initial_state_var: String,
    /// Determines how map keys are named for threaded locals.
    pub key_style: KeyStyle,
    /// The code-generation context (Actor, `ValueType`, or `Repl`).
    pub context: CodeGenContext,
    /// The loop/fold body's span, for diagnostics
    /// ([`Self::append_repack_stateacc_doc`]'s BT-4089 pin).
    pub span: Span,
    /// When `true`, thread locals as direct fun parameters instead of a `StateAcc` map.
    ///
    /// Set when the loop body has no field mutations or self-sends.
    /// Eliminates per-iteration `maps:get` / `maps:put` overhead; the `StateAcc`
    /// map is only rebuilt once at loop exit (in the false arm).
    pub use_direct_params: bool,
    /// When `true`, use a flat tuple as the foldl accumulator instead of a `StateAcc` map.
    ///
    /// Set for `do:`, `collect:`, `select:`/`reject:`, `inject:into:` (Group B — foldl-based)
    /// when the body has only local variable mutations (no field writes, no self-sends,
    /// no complex control flow that generates `StateAcc`-dependent code).
    ///
    /// Eliminates per-iteration `maps:get` / `maps:put` for locally-threaded vars.
    /// The accumulator becomes `{Var1, Var2, ..., VarN}` (for `do:`; the bare
    /// local itself when exactly one is threaded, see `fold_acc_shape`) or
    /// `{FoldAcc, Var1, ..., VarN}` (for `collect:` / `inject:`).
    pub use_tuple_acc: bool,
    /// the `TupleAcc` mode's canonical leading gate-slot count,
    /// declared at lowering time from the constructing call site's
    /// [`ListOpKind`] (`0` for plain `Do`; see [`ListOpKind::gate_slots`]).
    /// Only meaningful when `use_tuple_acc` is `true`; independent of each
    /// unpack call's own `index_offset - 1` (`generate_foldl_loop_body`'s
    /// `node_gate_slots`) — see
    /// [`threaded_ir::build_tuple_acc_unpack`]'s doc comment.
    pub tuple_acc_gate_slots: usize,
    /// BT-4116: `Bare` iff the fold is a plain `do:` (no gate slots) threading
    /// exactly one local; see [`FoldAccShape`]. Only meaningful with `use_tuple_acc`.
    pub fold_acc_shape: FoldAccShape,
    /// Why `StateAcc` fallback was chosen (if no optimized mode was selected).
    pub fallback_reason: StateAccFallbackReason,
    /// ADR 0122 Decision 2/3: the storage families
    /// ([`VersionPrefix::SelfVt`]) this loop body threads through its own
    /// extra, explicit trailing slot — never folded into `StateAcc`'s own
    /// map. [`Self::threads_value_self`] is a thin accessor method over this
    /// ONE list.
    ///
    /// Only ever populated for a **Letrec** plan (`new_for_letrec`,
    /// `allow_direct_params: true`): it contains `SelfVt` when the body
    /// threads a value-type `Self` mutation (`self.field := ...` in
    /// [`CodeGenContext::ValueType`], outside a class method,
    /// `generator.loop_body_threads_value_self`) through the loop's own
    /// recursive tail call — one extra trailing `letrec` fun parameter plus a
    /// matching trailing slot on the loop's `{'nil', StateAcc, …}` result
    /// tuple (`Self` is the value-type instance map itself; folding the
    /// loop's `__local__` keys into it would pollute the returned value
    /// object). Any body shape that populates this also always has
    /// `use_direct_params`/`use_tuple_acc` both `false`,
    /// so only the `StateAcc` base-path loop generators (`while_loops.rs`,
    /// `counted_loops.rs`) ever consult it. A `Foldl*` plan is populated only
    /// by [`Self::with_value_self_slot`] (BT-3827: `do:`/`collect:`/
    /// `inject:into:`), which carries `Self` in a `{Acc, Self}` wrapper
    /// around the fold's own accumulator ([`FoldFamilySlots`]) instead of a
    /// `letrec` parameter. Class methods never populate it: a class has no
    /// state of its own (ADR 0153), so there is nothing to thread.
    threaded_families: ThreadedFamilies,
}

/// ADR 0122 Decision 3 (BT-3515): one storage family's pre-loop identity for
/// a **Letrec** loop (`while_loops.rs`/`counted_loops.rs`) — the letrec's
/// own extra trailing fun parameter for this family, plus the version its
/// seed rebases onto. Built by [`ThreadingPlan::capture_loop_family_params`],
/// never assembled by hand — one entry per family in
/// [`ThreadingPlan::threaded_families`]'s canonical order.
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct LoopFamilyParam {
    /// Which storage family this is (`SelfVt` for a Letrec plan — see
    /// [`ThreadingPlan::threaded_families`]'s doc comment).
    pub(in crate::core_erlang) prefix: VersionPrefix,
    /// The letrec fun's own extra formal parameter name for this family —
    /// both the fun signature's identifier and the exit arm's `Gensym`'d
    /// reference to it (`Self::gensym_seed`).
    pub(in crate::core_erlang) param_name: String,
    /// The identity the loop body's own first `Bind` for this family
    /// sources from, before `CoreErlangGenerator::rebase_loop_seed` rebases
    /// it onto [`Self::gensym_seed`] — see
    /// [`ThreadingPlan::capture_loop_family_params`]'s doc comment for the
    /// full "why".
    pub(in crate::core_erlang) seed_version: usize,
}

impl LoopFamilyParam {
    /// This family's REAL pre-loop identity (`generator.current_self_var()`'s
    /// version at loop entry) — the `from` side of
    /// the `rebase_loop_seed` call that re-anchors the loop body's own first
    /// `Bind` for this family onto [`Self::gensym_seed`].
    pub(in crate::core_erlang) fn real_seed(&self, frame: FrameId) -> VersionedVar {
        VersionedVar::new(self.prefix.clone(), self.seed_version, frame)
    }

    /// This family's `Gensym`-seeded identity (version-independent
    /// rendering, matching every other Letrec fun-parameter convention) —
    /// both the `produces` entry the render machinery turns into the
    /// letrec's own fun parameter/recursive-call argument, and the `to` side
    /// of the `rebase_loop_seed` call above.
    pub(in crate::core_erlang) fn gensym_seed(&self, frame: FrameId) -> VersionedVar {
        VersionedVar::new(VersionPrefix::Gensym(self.param_name.clone()), 0, frame)
    }
}

/// BT-6013: which loop-body effects force the `StateAcc` shape in this scope.
///
/// In a *cell scope* (`threads_no_actor_state`: an actor instance method, an
/// actor closure, a class method) a self-send, a field write or a
/// control-flow mutation in a loop body needs no threaded `State`:
///
/// - **Actor method (cell mode, ADR 0156).** Fields live in the cell, not in a
///   threaded `State`: a read is a cell get, a write a cell put, both in place.
///   A self-send is bracketed with a cell store/reload by the call itself
///   (ADR 0137), so it neither reads nor rebinds anything the loop carries. A
///   loop therefore carries exactly its threaded locals.
/// - **Actor closure (ADR 0137 §3).** The closure reaches the same cell through
///   its capture variable; the argument above applies unchanged.
/// - **Class method (ADR 0153, ADR 0142).** A class has no state of its own,
///   and a self-send rebinds nothing, so there is no family to thread.
///
/// BT-6015: in a *value-type* method a loop body's self-send, control-flow
/// mutation and conditional threaded-local write are lifted too (the nested
/// counted-loop guard is not; see below). The invariant, for a value type:
///
/// - A value type has no actor `State`. Its only family is `SelfVt`, the
///   immutable `Self` map, and only a *field write* rebinds it (the field-write
///   guard stays, below). A self-send passes `Self` by value and returns a
///   value (a value-type method cannot mutate its receiver in place), so it
///   reads nothing the loop carries and rebinds nothing.
/// - A control-flow mutation (`c ifTrue: [x := ...]`) and a conditional write
///   of a threaded local rebind *locals*, which a direct-params or tuple-acc
///   loop carries as parameters or accumulator elements. Any *field* write
///   inside them is still caught by the field-write guard.
/// - A nested counted loop that mutates an outer threaded local is NOT lifted:
///   its inner loop returns a `{value, StateAcc}` tuple that the outer loop
///   unpacks through its own `StateAcc` (an existing test pins this).
///
/// BT-6031: the inline conditional write of a threaded local
/// (`x > m ifTrue: [m := x]`) is lifted in a cell scope on the same argument:
/// it rebinds a local, never a field or the cell, so the loop carries exactly
/// its threaded locals.
///
/// BT-6033: nor does a nested list op whose block mutates an outer local (in a
/// cell scope or a value type it is a tuple-acc fold unless its own
/// scope-independent guards, e.g. a tier-2 value call, say otherwise; its locals
/// are rebound through this loop's frame; a REPL loop is never direct-params),
/// nor a
/// fold body ending in a destructure (its locals ride the tuple accumulator
/// like a trailing `name := value`). The verifier rejects a `StateAcc` loop
/// labelled `NestedListOpCrossScope` / `DestructureAsLastExpr` in any scope.
///
/// So a value-type loop whose body writes no field carries exactly its
/// threaded locals; one that writes a field carries `SelfVt` and stays on
/// `StateAcc` (lifting it fails the verifier with `TupleAccWithFamily`).
///
/// A value type's `Self` is an immutable value that a field write *rebinds*,
/// so the field-write guard stays. So does the condition guard
/// (`cond_has_state_effects`): a `whileTrue:` condition runs in its own
/// closure frame whose family must be carried (`ConditionFamilyNotCarried`).
///
/// This is the one place these predicates are decided; every selector and
/// fallback-reason diagnosis below goes through it. The verifier backs it:
/// `ClassMethodDefect::StateAccLoopForLiftedGuard` rejects a cell-scope or
/// value-type `StateAcc` loop labelled with a lifted guard's reason, and
/// `ActorStateInClassMethod`'s family checks reject a lifted loop that still
/// threads a `State` family.
#[derive(Debug, Clone, Copy)]
struct LoopGuards {
    /// The scope threads no actor `State` (`threads_no_actor_state`).
    cell_scope: bool,
    /// BT-6015: a value-type method (`CodeGenContext::ValueType`, not a cell
    /// scope). Its field-write guard is the only one that stays.
    value_type: bool,
    /// BT-6032: a cell scope whose nested-counted-loop guard is lifted (the
    /// same as `cell_scope` unless [`Fault::KeepNestedCountedLoopGuard`]).
    nested_counted_loops_lifted: bool,
}

impl LoopGuards {
    /// A self-send in the body forces `StateAcc` (only outside a cell scope
    /// and a value-type method).
    fn self_sends_need_state(self, body: &block_analysis::BlockMutationAnalysis) -> bool {
        !self.cell_scope && !self.value_type && body.has_self_sends
    }

    /// A field write in the body forces `StateAcc` (only outside a cell scope).
    fn field_writes_need_state(self, body: &block_analysis::BlockMutationAnalysis) -> bool {
        !self.cell_scope && !body.field_writes.is_empty()
    }

    /// Self-sends or field writes: the body touches the `State` family.
    fn body_needs_state(self, body: &block_analysis::BlockMutationAnalysis) -> bool {
        self.self_sends_need_state(body) || self.field_writes_need_state(body)
    }

    /// Control flow with field mutations forces `StateAcc` (only outside a
    /// cell scope and a value-type method; a field write itself is still
    /// [`Self::field_writes_need_state`] in a value type).
    fn cf_mutations_need_state(self, effects: &BodyEffects) -> bool {
        !self.cell_scope && !self.value_type && effects.has_cf_mutations
    }

    /// BT-6032: a nested counted loop writing a threaded outer local forces
    /// `StateAcc` outside a cell scope. In a cell scope an inner loop that is
    /// `DirectParams` or `TupleAcc` returns its locals as a tuple that the outer
    /// loop rebinds. An inner loop that is itself `StateAcc` (a tier-2 value
    /// call on a threaded local or a nested list op, which `select_direct_params`
    /// refuses in every scope) returns `{value, StateAcc}`, which only a
    /// `StateAcc` outer loop unpacks; the guard stays for it
    /// (`BodyEffects::nested_counted_loop_is_state_acc`, which looks through
    /// the inner body: the outer body's own tier-2/list-op flags do not).
    /// A value type keeps the guard (`bt2363_nested_counted_loops`).
    fn nested_counted_loops_need_state(self, effects: &BodyEffects) -> bool {
        (!self.nested_counted_loops_lifted && effects.has_nested_counted_loop_mutation)
            || effects.nested_counted_loop_is_state_acc
    }

    /// BT-6015, BT-6031: an inline conditional writing a threaded local forces
    /// `StateAcc` (only outside a cell scope and a value-type method). The
    /// write rebinds a *local*, which a tuple accumulator carries; any field
    /// write inside the conditional is still [`Self::field_writes_need_state`].
    fn conditional_writes_need_state(self, effects: &BodyEffects) -> bool {
        !self.cell_scope && !self.value_type && effects.has_conditional_threaded_writes
    }
}

/// Pre-computed body-effect predicates for threading strategy selection.
///
/// Analyzing the loop body for various effects (tier-2 calls, control-flow mutations,
/// conditional writes, etc.) requires iterating over all body statements. This struct
/// computes each predicate once and reuses the results across strategy selection and
/// fallback-reason diagnosis.
#[allow(clippy::struct_excessive_bools)]
struct BodyEffects {
    /// Condition block has state effects (field writes or self-sends).
    cond_has_state_effects: bool,
    /// ADR 0137: the body (or condition) holds a call bracketed with a
    /// `State` store/reload (actor instance method), as the block analysis
    /// or codegen's own classifier sees it (BT-4255).
    /// Body has a tier-2 value call assigned to a threaded local.
    has_tier2_threaded_assign: bool,
    /// BT-6033, `Fault::KeepListOpFallbackMirror` only: the pre-BT-6033
    /// guard the body would still trip (a nested list op with a cross-scope
    /// mutation, or a destructure as the last expression). Always `None`
    /// outside that fault: both shapes lower in tuple-acc / direct-params.
    kept_mirror: Option<StateAccFallbackReason>,
    /// Body has a nested counted loop (`timesRepeat:`/`to:do:`/`to:by:do:`)
    /// that mutates a threaded outer local. The inner loop returns a `{value, StateAcc}`
    /// tuple that must be unpacked via `element(2, …)` to thread the local back out —
    /// incompatible with direct-params mode (which has no `StateAcc` to rebuild into).
    has_nested_counted_loop_mutation: bool,
    /// BT-6032: a nested counted loop that mutates a threaded outer local is
    /// itself `StateAcc` for a guard that does not depend on the scope (a
    /// tier-2 value call on a threaded local, a nested list op the tuple
    /// accumulator cannot carry, or its own such nested loop). Its
    /// `{value, StateAcc}` result needs a `StateAcc` outer loop in every scope.
    nested_counted_loop_is_state_acc: bool,
    /// Body has control-flow sub-expressions with field mutations.
    has_cf_mutations: bool,
    /// Body has inline conditionals writing to threaded locals.
    has_conditional_threaded_writes: bool,
    /// BT-4523: the body or condition holds a `^` (nested blocks included,
    /// `facts::block_has_nlr`).
    has_nlr: bool,
}

/// Whether a `whileTrue:`/`whileFalse:` `condition` expression has state
/// effects (a field write or self-send) that need to thread through the
/// loop. Factored out of [`BodyEffects::analyze`]'s own `cond_has_state_effects`
/// so `while_loops.rs`'s mode-SELECTION check (ADR 0118 phase 3:
/// a condition-only mutation must route a trivially-pure body to the
/// mutation-threading path too — see `generate_while_true`/
/// `generate_while_false`) shares one implementation with `ThreadingPlan`'s
/// own gate, per AGENTS.md's no-duplicate-implementations rule.
///
/// A class method threads no family at all (a class has no state of its
/// own, ADR 0153, and a self-send rebinds nothing), so nothing
/// in a class-method condition has a state effect to thread. Answering
/// `true` there (BT-3694) made the loop take the `StateAcc` shape, whose
/// initial state variable does not exist in a class method (an unbound
/// `State`).
///
/// Backed by the verifier (BT-3725): `ThreadedIr`'s
/// `VerifyError::ActorStateInClassMethod` rejects a class-method scope that
/// opens a locals-less `StateAcc` loop or threads the `State`/`SelfVt` family,
/// so a predicate that disagrees with this guard fails `verify()` rather than
/// only `erlc`.
///
/// The rule itself is the `beamtalk-core` leaf
/// [`while_condition_has_state_effects`](beamtalk_core::semantic_analysis::block_facts::while_condition_has_state_effects),
/// for the state effect; BT-4015 adds a condition's own outer-local writes
/// (`loop_condition_written_locals`). The ADR 0131 §6 validator accepts such a
/// write whenever the body is a block literal (BT-4602,
/// `block_facts::while_condition_threads`); that the two agree is checked at
/// lowering time, not by construction: a plain loop whose condition writes an
/// outer local fails `verify()` (`ConditionFamilyNotCarried`), over the
/// generated rows of `while_condition_binding_corpus.rs`.
///
/// BT-3999: an effect counts only when the loop carries it (a threaded local or
/// the scope's ambient carrier), the condition-side twin of BT-3834's
/// `loop_body_has_carried_mutations`; see
/// [`CoreErlangGenerator::while_condition_has_carried_effects`]. `body` is the
/// loop's literal body block, when it has one.
pub(in crate::core_erlang) fn condition_has_state_effects(
    generator: &CoreErlangGenerator,
    condition: &Expression,
    body: Option<&beamtalk_core::ast::Block>,
) -> bool {
    generator.while_condition_has_carried_effects(condition, body)
}

impl BodyEffects {
    /// `stmt` and the sub-expressions of it where a loop body lowers a
    /// local-threading producer (`loop_body_producer_sites`, the one rule the
    /// Phase 0 check and the body lowerings read), with the actor loops and
    /// folds threading only `State` at its other operands (BT-4310,
    /// `family_only_operand_site_exprs`).
    fn statement_and_producer_sites<'a>(
        generator: &CoreErlangGenerator,
        stmt: &'a Expression,
    ) -> Vec<&'a Expression> {
        let mut out = vec![stmt];
        out.extend(beamtalk_core::semantic_analysis::block_facts::loop_body_producer_sites(stmt));
        out.extend(generator.family_only_operand_site_exprs(stmt));
        out
    }

    /// Analyze the loop body and condition to compute all effect predicates.
    fn analyze(
        generator: &CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        condition: Option<&Expression>,
        threaded_locals: &[String],
    ) -> Self {
        let cond_has_state_effects =
            condition.is_some_and(|c| condition_has_state_effects(generator, c, Some(body)));

        // Guard: if any threaded-local assignment's RHS is a Tier-2 block call,
        // fall back to StateAcc mode so `lower_local_var_assignment_bind`
        // can properly unpack the {Result, NewStateAcc} tuple. BT-3982: an
        // evaluated literal block inlined with its writes threaded is one
        // too, whichever lowering takes it (the producer, or the Tier 2 path
        // in a body frame with a private scratch map): either runs on the
        // body's `StateAcc`.
        let has_tier2_threaded_assign = body.body.iter().any(|s| {
            if let Expression::Assignment { target, value, .. } = &s.expression
                && let Expression::Identifier(id) = target.as_ref()
                && threaded_locals.contains(&id.name.to_string())
            {
                return generator.is_tier2_value_call(value)
                    || generator.is_inlined_evaluated_block(value);
            }
            false
        });

        // Detect a nested counted loop that mutates a threaded outer local.
        // Outside a cell scope such an inner loop returns a `{value, StateAcc}` tuple that
        // only a `StateAcc` outer loop can unpack; a cell scope lifts it
        // (`LoopGuards::nested_counted_loops_need_state`).
        let has_nested_counted_loop_mutation = body.body.iter().any(|s| {
            Self::statement_and_producer_sites(generator, &s.expression)
                .into_iter()
                .any(|e| generator.expr_has_nested_counted_loop_threading(e, threaded_locals))
        });

        // BT-6032: the inner loop is `StateAcc` whatever the scope when its own
        // body trips a scope-independent guard (the same tests this function
        // computes for it, recursively).
        let nested_counted_loop_is_state_acc = body.body.iter().any(|s| {
            Self::statement_and_producer_sites(generator, &s.expression)
                .into_iter()
                .filter_map(|e| generator.nested_counted_loop_body(e, threaded_locals))
                .any(|(inner_body, inner_threaded)| {
                    let inner = Self::analyze(generator, inner_body, None, &inner_threaded);
                    inner.has_tier2_threaded_assign
                        || inner.kept_mirror == Some(StateAccFallbackReason::NestedListOpCrossScope)
                        || inner.nested_counted_loop_is_state_acc
                })
        });

        // Guard: control-flow sub-expressions with field mutations (e.g.
        // `flag ifTrue: [self.n := ...]`). These generate `StateAcc`-dependent code.
        //
        // A producer at one of the statement's `loop_body_producer_sites` is
        // control flow with mutations like the statement itself: its carrier
        // threads the `State`.
        //
        // BT-3982: not an evaluated literal block (`is_inlined_evaluated_block`,
        // frame-independent), which `control_flow_has_mutations` claims where
        // its producer applies: the body's mode is chosen as it was when every
        // such block was a Tier 2 inline call (a direct-params or tuple-acc
        // body keeps its private scratch map), and its producer lowers in
        // whichever mode that is.
        let has_cf_mutations = body.body.iter().any(|s| {
            Self::statement_and_producer_sites(generator, &s.expression)
                .into_iter()
                .any(|e| {
                    generator.control_flow_has_mutations(e)
                        && !generator.is_inlined_evaluated_block(e)
                })
        });

        // Guard: inline conditionals that write threaded locals (e.g.
        // `each > max ifTrue: [max := each]`). `control_flow_has_mutations` only
        // catches field writes; this catches the pure-overwrite-local pattern.
        let has_conditional_threaded_writes = body.body.iter().any(|s| {
            CoreErlangGenerator::inline_conditional_writes_threaded(
                &s.expression,
                threaded_locals,
                &generator.semantic_facts,
            )
        });

        // BT-6033: a nested list op with a cross-scope mutation and a
        // destructure as the last expression both lower in direct-params /
        // tuple-acc (the inner fold carries its locals in a tuple), so
        // neither guards. The fault puts the old mirror back.
        let kept_mirror =
            if fault!(KeepListOpFallbackMirror) {
                if body.body.iter().any(|s| {
                    Self::statement_and_producer_sites(generator, &s.expression)
                        .into_iter()
                        .any(|e| {
                            CoreErlangGenerator::fault_nested_list_op_cross_scope(
                                e,
                                &generator.semantic_facts,
                            )
                        })
                }) {
                    Some(StateAccFallbackReason::NestedListOpCrossScope)
                } else if body.body.last().is_some_and(|s| {
                    matches!(s.expression, Expression::DestructureAssignment { .. })
                }) {
                    Some(StateAccFallbackReason::DestructureAsLastExpr)
                } else {
                    None
                }
            } else {
                None
            };

        // BT-4255: with the sends only codegen classifies (a loop or
        // evaluated block that carries nothing is a runtime call with its
        // blocks as closures): a loop that drops its `State` has nothing to
        // bracket them with.

        let has_nlr = beamtalk_core::semantic_analysis::facts::block_has_nlr(body)
            || condition.is_some_and(|c| {
                matches!(c, Expression::Block(cond)
                    if beamtalk_core::semantic_analysis::facts::block_has_nlr(cond))
            });

        Self {
            cond_has_state_effects,
            has_tier2_threaded_assign,
            kept_mirror,
            has_nested_counted_loop_mutation,
            nested_counted_loop_is_state_acc,
            has_cf_mutations,
            has_conditional_threaded_writes,
            has_nlr,
        }
    }
}

impl ThreadingPlan {
    /// Creates a `ThreadingPlan` for a foldl-based loop body (`do:`, `collect:`, etc.).
    ///
    /// Always sets `use_direct_params = false` — foldl loops carry state in a `StateAcc`
    /// accumulator map, so direct-parameter threading is not applicable.
    ///
    /// Also sets `repl_loop_mutated` on the generator when in REPL mode.
    pub fn new(
        generator: &mut CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        condition: Option<&Expression>,
    ) -> Self {
        Self::new_impl(generator, body, condition, false, None, None)
    }

    /// Creates a `ThreadingPlan` for a letrec-based loop body (whileTrue:, timesRepeat:, etc.).
    ///
    /// Sets `use_direct_params = true` when the body has no field mutations or
    /// self-sends, eliminating per-iteration `maps:get`/`maps:put` overhead.
    ///
    /// Only valid for letrec loops where each variable can be passed as a fun parameter.
    pub fn new_for_letrec(
        generator: &mut CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        condition: Option<&Expression>,
    ) -> Self {
        Self::new_impl(generator, body, condition, true, None, None)
    }

    /// Creates a `ThreadingPlan` for a foldl list-op body with tuple accumulator
    /// optimization (`do:`, `collect:`, `select:`/`reject:`, `inject:into:`).
    ///
    /// Sets `use_tuple_acc = true` when eligible: body has only simple local variable
    /// mutations (no field writes, no self-sends, no complex control flow, no tier-2
    /// assignments to threaded locals). Replaces per-iteration `StateAcc` map operations
    /// with a flat tuple accumulator.
    ///
    /// `kind` declares this call site's canonical `TupleAcc` gate-slot
    /// count ([`ListOpKind::gate_slots`]) at construction time — independent
    /// of whatever `index_offset` the caller later passes as
    /// `generate_foldl_loop_body`'s `node_gate_slots`.
    pub fn new_for_foldl_list_op(
        generator: &mut CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        kind: ListOpKind,
    ) -> Self {
        Self::new_impl(generator, body, None, false, Some(kind), None)
    }

    /// [`Self::new_for_foldl_list_op`] for a fold that also packs a handler
    /// block with its body (ADR 0131 Phase 2c: `detect:ifNone:`'s `ifNone:`
    /// block, `producer_handler_arg_index`). The handler's outer-local writes
    /// join the plan's threaded locals, so they ride the fold accumulator
    /// and the handler arm starts from their post-fold values.
    pub fn new_for_foldl_list_op_with_handler(
        generator: &mut CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        kind: ListOpKind,
        handler: Option<&beamtalk_core::ast::Block>,
    ) -> Self {
        Self::new_impl(generator, body, None, false, Some(kind), handler)
    }

    #[allow(
        clippy::too_many_lines,
        reason = "dense, load-bearing ADR 0111/0122 rationale comments explaining each mode-selection \
                  step and why it is ordered where it is — trimming the function without trimming the \
                  documentation would just move the same complexity to a worse-documented call site"
    )]
    fn new_impl(
        generator: &mut CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        condition: Option<&Expression>,
        allow_direct_params: bool,
        tuple_acc_kind: Option<ListOpKind>,
        handler: Option<&beamtalk_core::ast::Block>,
    ) -> Self {
        let allow_tuple_acc = tuple_acc_kind.is_some();
        if generator.is_repl_mode() {
            generator.set_repl_loop_mutated(true);
        }
        let key_style = if generator.is_repl_mode() {
            KeyStyle::ReplPlain
        } else {
            KeyStyle::LocalPrefixed
        };
        let context = generator.context;
        // BT-6013: a cell scope threads no actor `State` (see
        // `LoopGuards::cell_scope`), so a self-send, a field write or a
        // control-flow mutation in the loop body does not force `StateAcc`.
        let guards = LoopGuards {
            cell_scope: generator.threads_no_actor_state() && !fault!(KeepCellLoopGuards),
            // BT-6015: a value-type method (a class method is a cell scope).
            value_type: matches!(context, CodeGenContext::ValueType)
                && !generator.threads_no_actor_state()
                && !fault!(KeepValueTypeLoopGuards),
            nested_counted_loops_lifted: generator.threads_no_actor_state()
                && !fault!(KeepCellLoopGuards)
                && !fault!(KeepNestedCountedLoopGuard),
        };
        let threaded_locals = generator.loop_threaded_locals_with_handler(body, condition, handler);
        // BT-3562 follow-up: `current_field_read_state_var()`, not the raw
        // `current_state_var()` — when this plan is built for a loop nested
        // inside an outer direct-params loop, `in_loop_body` is
        // already `true` here, so the raw accessor would derive a bogus
        // `StateAcc*` name for `initial_state_var` (used by
        // `generate_exit_stateacc`'s exit-arm rebuild, among others)
        // instead of chaining through the outer loop's own already-captured
        // (and still valid) variable. Identical to every other
        // `current_state_var()` call site this issue already fixed; falls
        // through to the exact same value as before outside that one case.
        let initial_state_var = generator.state_var_to_store();

        // Pre-analyze body once — reused across all strategy decisions.
        let body_analysis = block_analysis::analyze_block(body);

        // Pre-compute all body-effect predicates once to avoid repeated iteration.
        let effects = BodyEffects::analyze(generator, body, condition, &threaded_locals);

        // Direct fun parameters for letrec loops.
        let use_direct_params = Self::select_direct_params(
            allow_direct_params,
            &threaded_locals,
            guards,
            &body_analysis,
            &effects,
        );

        // Tuple accumulator for foldl list-ops.
        let use_tuple_acc = Self::select_tuple_acc(
            allow_tuple_acc,
            &threaded_locals,
            context,
            guards,
            &body_analysis,
            &effects,
        );

        // BT-4116: `select_tuple_acc` no longer excludes `ValueType` (a value
        // type's fold bodies read fields from `Self`, not an actor `State`).
        // What it still guarantees is checked by the verifier: a tuple-acc
        // plan threads no family (`TupleAccWithFamily`) and its accumulator
        // statement has its mode's shape (`FoldAccShapeMismatch`).

        // ADR 0111 Phase C, invariant class 3: BT-6033 retired the mirror.
        // In a cell scope or a value type an inner fold that mutates an outer
        // local is tuple-acc unless a scope-independent guard of its own
        // (`has_tier2_threaded_assign`) keeps it on `StateAcc`; a REPL loop
        // never threads locals, so is never direct-params. The one scope left
        // is a non-cell, non-value-type, non-REPL `Actor` context (no method
        // selector, e.g. a `state:` default): no loop compiles there at all
        // today, which `loops_do_not_compile_in_a_state_default_...` pins as
        // a tripwire. The census assertions in the loop-guard corpora prove no
        // generated method pairs `StateAcc` under `DirectParams`;
        // `VerifyError::NestedStateAccFallbackUnderDirectParams` pins it over
        // hand-built IR.

        // Determine fallback reason when no optimized convention was selected.
        let optimized_selected = use_direct_params || use_tuple_acc;
        let any_optimization_allowed = allow_direct_params || allow_tuple_acc;
        let fallback_reason = Self::determine_fallback_reason(
            optimized_selected,
            any_optimization_allowed,
            &threaded_locals,
            context,
            guards,
            &body_analysis,
            &effects,
        );

        // the mode's canonical gate-slot count, declared here at
        // lowering time from the caller's `ListOpKind` — independent of
        // whatever `index_offset` a later `generate_foldl_loop_body` call
        // computes its own `node_gate_slots` from.
        let tuple_acc_gate_slots = tuple_acc_kind.map_or(0, ListOpKind::gate_slots);
        let fold_acc_shape = if use_tuple_acc
            && matches!(tuple_acc_kind, Some(ListOpKind::Do))
            && tuple_acc_gate_slots == 0
            && threaded_locals.len() == 1
        {
            FoldAccShape::Bare
        } else {
            FoldAccShape::Tuple
        };

        // Whether this Letrec loop body threads a value-type `Self` mutation
        // through its own recursive tail call. Letrec-shaped plans only
        // (`allow_direct_params`): a `Foldl*` plan opts in afterwards through
        // `with_value_self_slot`, only for the folds `SELF_THREADING_FOLDS` names.
        // BT-4002: a `whileTrue:`/`whileFalse:` condition that writes a field
        // produces the family too, so the loop carries the union.
        let threads_value_self_answer =
            allow_direct_params && generator.letrec_loop_threads_value_self(condition, body);

        // ADR 0122 Decision 2/3: see `Self::derived_threaded_families`.
        let threaded_families = Self::derived_threaded_families(threads_value_self_answer);

        // BT-3827: a `Foldl*` plan now opts into the SAME top-level detector
        // afterwards (`with_value_self_slot`), so the differential records that
        // detector's answer for a fold too, not the plan's pre-opt-in `false`.
        #[cfg(test)]
        Self::record_family_detector_diff(
            generator,
            body,
            allow_direct_params,
            generator.loop_body_threads_value_self(body),
        );

        Self {
            threaded_locals,
            initial_state_var,
            key_style,
            context,
            span: body.span,
            use_direct_params,
            use_tuple_acc,
            tuple_acc_gate_slots,
            fold_acc_shape,
            fallback_reason,
            threaded_families,
        }
    }

    /// The [`ThreadingMode`] the loop or fold node built from this plan
    /// records — the one place a plan's mode flags become the IR's
    /// `mode` (ADR 0131 §2's "frame mode"), so the `ConditionalLoop`/
    /// `Threaded` node and the frame a nested local-threading producer
    /// lowers its `LocalRebind`s by ([`Self::rebind_frame`]) cannot
    /// disagree. At most one of `use_tuple_acc` (a fold) and
    /// `use_direct_params` (a letrec loop) is ever set.
    pub(in crate::core_erlang) fn threading_mode(&self) -> ThreadingMode {
        if self.use_tuple_acc {
            ThreadingMode::TupleAcc(self.tuple_acc_gate_slots, self.fold_acc_shape)
        } else if self.use_direct_params {
            ThreadingMode::DirectParams
        } else {
            ThreadingMode::StateAcc(self.fallback_reason.clone())
        }
    }

    /// ADR 0131 §2: the frame a producer nested in this plan's body (frame
    /// `frame`) lowers its `LocalRebind`s by — what
    /// [`RebindFrame::of`] reads off the loop node once it is built.
    pub(in crate::core_erlang) fn rebind_frame(&self, frame: FrameId) -> RebindFrame {
        RebindFrame {
            frame,
            kind: RebindFrameKind::Loop(self.threading_mode()),
            threads: self.threaded_locals.clone(),
        }
    }

    /// ADR 0133 Phase 3 (BT-3911): the frame a `whileTrue:`/`whileFalse:`
    /// condition closure (frame `frame`) is lowered in when it is not part of
    /// the loop's own `StateAcc` frame: the loop's mode, threading nothing
    /// (the closure is called once per iteration and hands back only its
    /// boolean, so no outer local leaves it). BT-3912: also the frame of every
    /// other plain closure body (`with_closure_body_frame`): a closed `fun`
    /// that hands back only its value, so it has no `StateAcc` to continue and
    /// extends no `State` chain.
    ///
    /// The frame is a `DirectParams` one whatever the loop's own mode: with
    /// nothing threaded every write is a plain `Let` rebind that dies with the
    /// closure. A `StateAcc` frame would not do — in a REPL input a `StateAcc`
    /// frame runs over the bindings map, so [`RebindFrame::with_repl_binding`]
    /// makes every binding a member and a write `Put`s into a map the closure
    /// never hands back (a step no document can carry, and the write is lost).
    pub(in crate::core_erlang) fn closure_rebind_frame(frame: FrameId) -> RebindFrame {
        RebindFrame {
            frame,
            kind: RebindFrameKind::Loop(ThreadingMode::DirectParams),
            threads: Vec::new(),
        }
    }

    /// ADR 0122 Decision 2/3: the storage families this plan threads
    /// through its own extra trailing slot, in canonical order — see
    /// [`Self::threaded_families`]'s (the field's) own doc comment for the
    /// Letrec/`Foldl*` shape split. Read directly by `while_loops.rs`/
    /// `counted_loops.rs` (BT-3515) to build the letrec's own extra fun
    /// parameter(s) and result-tuple slot(s) via
    /// [`super::family_slots::append_family_slots`], generically over
    /// however many families are present, rather than hand-rolling one
    /// `Option<String>`/`if let` pair per family.
    pub(in crate::core_erlang) fn threaded_families(&self) -> &ThreadedFamilies {
        &self.threaded_families
    }

    /// Whether this (always Letrec-shaped) plan threads a value-type `Self`
    /// mutation through its own extra trailing slot — see
    /// [`Self::threaded_families`]'s (the field's) doc comment.
    pub(in crate::core_erlang) fn threads_value_self(&self) -> bool {
        self.threaded_families.contains(&VersionPrefix::SelfVt)
    }

    /// BT-3827: opts a `Foldl*` plan into threading a value-type `Self` mutation
    /// through its accumulator, when `body` writes a field. Called by the
    /// emitters of the folds [`CoreErlangGenerator::fold_threads_value_self`]
    /// names (`do:`, `collect:`, `inject:into:`) and by no other; every other
    /// fold keeps rejecting a field write
    /// ([`CoreErlangGenerator::reject_unthreadable_value_self_field_write`]).
    ///
    /// The slot rides a `{Acc, Self}` wrapper around the kind's own accumulator,
    /// built and unwrapped by [`FoldFamilySlots`], so no kind's accumulator
    /// shape changes. Same detector as the Letrec loops
    /// ([`CoreErlangGenerator::loop_body_threads_value_self`]), so a fold and a
    /// loop cannot disagree on what a threadable write is.
    ///
    /// A fold that writes a field but is not being compiled by a consumer that
    /// unpacks the result's `Self` slot is the structured rejection
    /// ([`CoreErlangGenerator::value_self_fold_slot`]).
    pub(in crate::core_erlang) fn with_value_self_slot(
        mut self,
        generator: &CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
    ) -> crate::core_erlang::Result<Self> {
        if generator.value_self_fold_slot(body)? {
            self.threaded_families = Self::derived_threaded_families(true);
        }
        Ok(self)
    }

    /// BT-3827: the accumulator wrapper for the families this fold plan
    /// threads, or `None` when it threads none (every pre-existing fold).
    pub(in crate::core_erlang) fn fold_family_slots(
        &self,
        generator: &mut CoreErlangGenerator,
    ) -> Option<FoldFamilySlots> {
        FoldFamilySlots::new(self, generator)
    }

    /// ADR 0122 Decision 3 (BT-3515): captures each family in
    /// [`Self::threaded_families`]'s pre-loop identity, BEFORE the loop
    /// body's own lowering runs — one entry per family, in canonical order,
    /// generic over however many are present (Letrec: at most `SelfVt`).
    /// Replaces `while_loops.rs`'s/`counted_loops.rs`'s former
    /// `plan.threads_value_self.then(|| self.current_self_var())`
    /// `Option<String>` capture with one call, so a future further family
    /// needs no new call-site plumbing.
    ///
    /// `generator.current_self_var()` names the method's own LIVE identity
    /// for that family at loop entry — inherited (never reset) across
    /// `with_branch_context`, so this is stable to call at whatever point in
    /// the loop's own setup the caller already captured it at before this
    /// method existed. `generator.self_version()` names the identity the loop
    /// body's own first `Bind` for that family sources from — needed to
    /// rebase it onto the `produces` seed (`CoreErlangGenerator::rebase_loop_seed`'s
    /// own doc comment has the full "why").
    pub(in crate::core_erlang) fn capture_loop_family_params(
        &self,
        generator: &mut CoreErlangGenerator,
    ) -> Vec<LoopFamilyParam> {
        self.threaded_families
            .as_slice()
            .iter()
            .map(|prefix| match prefix {
                VersionPrefix::SelfVt => LoopFamilyParam {
                    prefix: prefix.clone(),
                    param_name: generator.current_self_var(),
                    seed_version: generator.self_version(),
                },
                other => unreachable!(
                    "a Letrec ThreadingPlan's threaded_families only ever contains \
                     SelfVt, got {other:?}"
                ),
            })
            .collect()
    }

    /// ADR 0122 Decision 2/3: `threads_value_self` as membership in ONE
    /// `ThreadedFamilies` list — the storage shape every consumer reads.
    fn derived_threaded_families(threads_value_self: bool) -> ThreadedFamilies {
        let mut raw_matches = Vec::with_capacity(1);
        if threads_value_self {
            raw_matches.push(VersionPrefix::SelfVt);
        }
        ThreadedFamilies::from_matches(&raw_matches)
    }

    /// BT-3510 differential test only (see
    /// `analysis::FamilyDetectorDiffRecord`'s doc comment) — records the
    /// NEW recursive detector's answer for `body` alongside the OLD
    /// (unchanged) `threads_value_self` answer, so
    /// `family_detector_differential` can compare them over a real compile
    /// of the whole corpus. No effect on production builds — `#[cfg(test)]`
    /// at every call site, never invoked outside a test build.
    #[cfg(test)]
    fn record_family_detector_diff(
        generator: &CoreErlangGenerator,
        body: &beamtalk_core::ast::Block,
        allow_direct_params: bool,
        old_threads_value_self: bool,
    ) {
        let eligible = generator.eligible_families();
        let new_families = generator.body_threaded_families(body, &eligible);
        super::analysis::FAMILY_DETECTOR_DIFF_LOG.with(|log| {
            log.borrow_mut()
                .push(super::analysis::FamilyDetectorDiffRecord {
                    shape: if allow_direct_params {
                        "letrec"
                    } else {
                        "foldl"
                    },
                    span: body.span,
                    old_threads_value_self,
                    new_families,
                });
        });
    }

    /// Select direct fun parameters for letrec loops when the body has no
    /// field mutations, self-sends, tier-2 threaded assignments, or nested list ops
    /// incompatible with direct-params mode.
    fn select_direct_params(
        allow_direct_params: bool,
        threaded_locals: &[String],
        guards: LoopGuards,
        body_analysis: &block_analysis::BlockMutationAnalysis,
        effects: &BodyEffects,
    ) -> bool {
        if !allow_direct_params || threaded_locals.is_empty() {
            return false;
        }
        !guards.body_needs_state(body_analysis)
            && !effects.cond_has_state_effects
            && !effects.has_tier2_threaded_assign
            && effects.kept_mirror != Some(StateAccFallbackReason::NestedListOpCrossScope)
            // BT-6032: lifted in a cell scope only. A value type keeps it
            // (BT-6015): the inner loop's `{value, StateAcc}` tuple is
            // unpacked through this loop's own `StateAcc`
            // (`bt2363_nested_counted_loops` pins it).
            && !guards.nested_counted_loops_need_state(effects)
    }

    /// Select tuple accumulator for foldl list-ops when eligible: body has
    /// only simple local var mutations — no field writes, self-sends, tier-2 assignments,
    /// complex control flow, or conditional threaded writes (outside a cell scope).
    ///
    /// BT-4116: allowed in `ValueType` context too, except for a body that writes a
    /// field (its `Self` rides the `{Acc, Self}` map path, BT-3827).
    fn select_tuple_acc(
        allow_tuple_acc: bool,
        threaded_locals: &[String],
        context: CodeGenContext,
        guards: LoopGuards,
        body_analysis: &block_analysis::BlockMutationAnalysis,
        effects: &BodyEffects,
    ) -> bool {
        // BT-3827: a value-type body that writes a field carries `Self` in a
        // `{Acc, Self}` wrapper (the map path); the tuple accumulator carries
        // locals only.
        if !allow_tuple_acc
            || fault!(ForceStateAccFold)
            || threaded_locals.is_empty()
            || (matches!(context, CodeGenContext::ValueType)
                && !body_analysis.field_writes.is_empty())
        {
            return false;
        }
        !guards.body_needs_state(body_analysis)
            && !effects.has_tier2_threaded_assign
            && !guards.cf_mutations_need_state(effects)
            && !guards.conditional_writes_need_state(effects)
            && effects.kept_mirror != Some(StateAccFallbackReason::DestructureAsLastExpr)
    }

    /// Determine why `StateAcc` fallback was chosen (if no optimized mode was selected).
    ///
    /// `optimized_selected` is true when any optimized convention was chosen.
    /// `any_optimization_allowed` is true when the caller allows direct-params or tuple-acc.
    fn determine_fallback_reason(
        optimized_selected: bool,
        any_optimization_allowed: bool,
        threaded_locals: &[String],
        context: CodeGenContext,
        guards: LoopGuards,
        body_analysis: &block_analysis::BlockMutationAnalysis,
        effects: &BodyEffects,
    ) -> StateAccFallbackReason {
        if optimized_selected {
            return StateAccFallbackReason::None;
        }
        if threaded_locals.is_empty() {
            return StateAccFallbackReason::NoThreadedLocals;
        }
        if !any_optimization_allowed {
            return StateAccFallbackReason::Other("not a letrec loop");
        }
        if guards.self_sends_need_state(body_analysis) {
            return StateAccFallbackReason::SelfSendInBody;
        }
        if guards.field_writes_need_state(body_analysis) {
            // Field writes present (self-sends already excluded above) — check
            // the specific guards.
            return Self::diagnose_guard_failure(guards, body_analysis, effects);
        }
        if matches!(context, CodeGenContext::ValueType) {
            // BT-6032: this mask hid the nested-counted-loop guard (a class
            // method's context is `ValueType`); name it when it is the cause.
            let diagnosed = Self::diagnose_guard_failure(guards, body_analysis, effects);
            if matches!(
                diagnosed,
                StateAccFallbackReason::NestedCountedLoopMutation
                    | StateAccFallbackReason::Other("nested counted loop that is itself StateAcc")
            ) {
                return diagnosed;
            }
            return StateAccFallbackReason::Other("ValueType context");
        }
        // No field writes, not ValueType — check the specific guards that prevented optimization.
        Self::diagnose_guard_failure(guards, body_analysis, effects)
    }

    /// Identify the specific guard that prevented an optimized threading convention.
    ///
    /// Kept (rather than deleted) because the verifier's lifted-guard check
    /// (`StateAccLoopForLiftedGuard`) reads the `SelfSendInBody` /
    /// `InlineConditionalThreadedWrite` labels this produces, and the
    /// loop-guard-lift corpora read `ControlFlowMutations` / `ConditionStateEffects`.
    fn diagnose_guard_failure(
        guards: LoopGuards,
        body_analysis: &block_analysis::BlockMutationAnalysis,
        effects: &BodyEffects,
    ) -> StateAccFallbackReason {
        if let Some(reason) = &effects.kept_mirror {
            reason.clone()
        } else if effects.has_tier2_threaded_assign {
            StateAccFallbackReason::Other("tier-2 value call on threaded local")
        } else if effects.cond_has_state_effects {
            StateAccFallbackReason::ConditionStateEffects
        } else if effects.nested_counted_loop_is_state_acc {
            StateAccFallbackReason::Other("nested counted loop that is itself StateAcc")
        } else if guards.nested_counted_loops_need_state(effects) {
            StateAccFallbackReason::NestedCountedLoopMutation
        } else if guards.cf_mutations_need_state(effects) {
            StateAccFallbackReason::ControlFlowMutations
        } else if guards.conditional_writes_need_state(effects) {
            StateAccFallbackReason::InlineConditionalThreadedWrite
        } else if effects.has_nlr && guards.field_writes_need_state(body_analysis) {
            StateAccFallbackReason::Other("`^` in a field-writing loop body or condition")
        } else if guards.self_sends_need_state(body_analysis) {
            StateAccFallbackReason::SelfSendInBody
        } else {
            StateAccFallbackReason::ControlFlowMutations
        }
    }

    /// Returns a human-readable label for the selected calling convention.
    pub fn convention_label(&self) -> &'static str {
        if self.use_direct_params {
            "direct-params"
        } else if self.use_tuple_acc {
            "tuple-acc"
        } else {
            "StateAcc"
        }
    }

    /// Returns the state-map key for a threaded local variable.
    pub fn state_key(&self, var_name: &str) -> String {
        match self.key_style {
            KeyStyle::LocalPrefixed => CoreErlangGenerator::local_state_key(var_name),
            KeyStyle::ReplPlain => var_name.to_string(),
        }
    }

    /// BT-4089: whether this plan's frame packs its threaded locals from a
    /// fresh map rather than the ambient actor `State` — the one predicate
    /// for the "a frame with no ambient `State` packs from a fresh map" rule,
    /// read by [`Self::generate_pack_prefix`], [`Self::generate_exit_stateacc`]
    /// and [`Self::append_repack_stateacc_doc`] alike.
    ///
    /// A value-type method has no `State` parameter, and neither does a class
    /// method ([`CoreErlangGenerator::threads_no_actor_state`]: an actor
    /// class's class methods still run with `context == Actor`, since the
    /// enclosing class is an actor even though the *method* itself has no
    /// per-instance state) nor an actor cell closure — so all three pack from
    /// `maps:new()`. Every other frame (an actor instance method, the REPL
    /// bindings) packs from [`Self::initial_state_var`].
    pub fn packs_from_fresh_map(&self, generator: &CoreErlangGenerator) -> bool {
        matches!(self.context, CodeGenContext::ValueType) || generator.threads_no_actor_state()
    }

    /// Generates the pack prefix: a `maps:put` chain that loads the initial `StateAcc`.
    ///
    /// Returns `(pack_doc, init_state_var)` where `init_state_var` names the variable
    /// to pass as the initial `StateAcc` argument to the loop.
    ///
    /// For value-type methods, starts from a fresh `maps:new()` instead
    /// of the actor State (which does not exist in value-type context).
    ///
    /// For class methods, also starts from a fresh `maps:new()`: a class
    /// method's signature is `(ClassSelf, Args...)` — there is no `State`
    /// parameter to pack from, even when `self.context` is `Actor` (an actor class's
    /// class methods still run with `context == Actor`, since the enclosing class is
    /// an actor even though the *method* itself has no per-instance state).
    ///
    /// In direct-params mode this is a no-op — returns `(Nil, initial_state_var)` since
    /// variables are passed as separate fun arguments instead.
    ///
    /// `threaded_locals.is_empty()` normally also short-circuits to
    /// `initial_state_var` (nothing to pack) — but that name is the ambient
    /// actor `State`, which does not exist in a value-type method. Before
    /// this issue that only ever mattered for a loop no value-type method
    /// could reach; a `to:do:` whose body's ONLY mutation is
    /// `self.field := ...` reaches it now (`threads_value_self`), and
    /// emitted `apply 'loop'/2 (Start, State)` — an `erlc`
    /// "unbound variable 'State'" compile crash. Such a loop packs from a
    /// fresh `maps:new()` too, exactly like the has-locals value-type case
    /// immediately below.
    ///
    /// BT-4179: nested in a stateless loop that brackets guarded operators
    /// ([`CoreErlangGenerator::state_seeds_from_cell`]) the `State` in scope is
    /// the loop's entry version, which the slow paths have overtaken in the
    /// cell, so the accumulator is seeded from the cell (`take()`), like the
    /// loop's own exit pack ([`Self::generate_exit_stateacc`]); every store
    /// this construct makes would otherwise put the stale entry back. A seed
    /// from the `State` in scope is noted for the loop checkout, which
    /// reports one taken from a bracketing loop's entry `State`.
    pub fn generate_pack_prefix(
        &self,
        generator: &mut CoreErlangGenerator,
    ) -> (Document<'static>, String) {
        if self.use_direct_params {
            return (Document::Nil, self.initial_state_var.clone());
        }
        let mut pack_docs: Vec<Document<'static>> = Vec::new();
        // Value-type methods and class methods have no actor State
        // to pack from — start from a fresh empty map instead.
        let mut current = if self.packs_from_fresh_map(generator) {
            if self.threaded_locals.is_empty() && !self.threads_value_self() {
                return (Document::Nil, self.initial_state_var.clone());
            }
            let init_map_var = generator.fresh_temp_var("InitMap");
            pack_docs.push(docvec![
                "let ",
                leaf::var(init_map_var.clone()),
                " = call 'maps':'new'() in ",
            ]);
            init_map_var
        } else {
            if self.threaded_locals.is_empty() && !self.threads_value_self() {
                return (Document::Nil, self.initial_state_var.clone());
            }
            self.initial_state_var.clone()
        };
        for var_name in &self.threaded_locals {
            let packed_var = generator.fresh_temp_var("Packed");
            let core_var = generator.resolve_local_core_var(var_name);
            let key = self.state_key(var_name);
            pack_docs.push(docvec![
                "let ",
                leaf::var(packed_var.clone()),
                " = call 'maps':'put'(",
                leaf::atom(key),
                ", ",
                leaf::var(core_var),
                ", ",
                leaf::var(current),
                ") in ",
            ]);
            current = packed_var;
        }
        (Document::Vec(pack_docs), current)
    }

    /// Generates `let X = maps:get(key, StateAcc) in` for each threaded local
    /// and registers each binding in the generator's current scope.
    ///
    /// Returns the binding documents to prepend to the loop body.
    ///
    /// In direct-params mode the variables are already fun parameters,
    /// so this only registers the bindings and returns no documents.
    pub fn generate_unpack_at_iteration_start(
        &self,
        generator: &mut CoreErlangGenerator,
    ) -> Vec<Document<'static>> {
        self.generate_unpack_of(generator, &self.threaded_locals)
    }

    /// [`Self::generate_unpack_at_iteration_start`] for `locals` only: binds
    /// each to its generic loop name and, in `StateAcc` mode, reads it from the
    /// current `StateAcc`. BT-4002: a `whileTrue:`/`whileFalse:` condition that
    /// writes a threaded local hands it back in the `StateAcc` its closure
    /// returns, so the body re-reads it from there.
    pub fn generate_unpack_of(
        &self,
        generator: &mut CoreErlangGenerator,
        locals: &[String],
    ) -> Vec<Document<'static>> {
        let mut docs = Vec::new();
        for var_name in locals {
            let core_var = generator.rebind_local_name(var_name, RebindNaming::Canonical);
            if !self.use_direct_params {
                docs.push(docvec![
                    CoreErlangGenerator::state_get_let_doc(
                        core_var,
                        self.state_key(var_name),
                        "StateAcc",
                        None,
                    ),
                    " in ",
                ]);
            }
        }
        docs
    }

    /// Builds `" in let <fold_result> = call 'lists':'foldl'(<lambda>,
    /// <init_acc>, <list>) in "` — the fold call every `Foldl*` call site
    /// emits, built in one place. Class methods thread nothing through a
    /// fold accumulator (ADR 0130 §3), so `init_acc` is always the caller's
    /// own accumulator.
    pub fn foldl_call_doc(
        lambda_var: &str,
        init_acc: Document<'static>,
        safe_list_var: &str,
        fold_result: &str,
    ) -> Document<'static> {
        docvec![
            " in let ",
            leaf::var(fold_result.to_string()),
            " = ",
            Self::foldl_expr_doc(lambda_var, init_acc, safe_list_var),
            " in ",
        ]
    }

    /// Builds the bare `call 'lists':'foldl'(<lambda>, <init_acc>, <list>)`
    /// expression — [`Self::foldl_call_doc`] binds it to a result variable;
    /// the stateless `inject:into:` fast path returns it as the value.
    pub fn foldl_expr_doc(
        lambda_var: &str,
        init_acc: Document<'static>,
        safe_list_var: &str,
    ) -> Document<'static> {
        docvec![
            "call 'lists':'foldl'(",
            leaf::var(lambda_var.to_string()),
            ", ",
            init_acc,
            ", ",
            leaf::var(safe_list_var.to_string()),
            ")",
        ]
    }

    /// Resolves each threaded local's REAL, currently-bound Core Erlang
    /// variable name in the AMBIENT (pre-loop) scope — e.g. a method
    /// parameter unpacked from `Args` under a gensym'd pattern name like
    /// `_startFlag1`, never the generic `to_core_erlang_var` spelling
    /// (`StartFlag`) a plain `:=`-declared local would get. Needed for a
    /// `DirectParams`-mode loop's OUTER initial `apply` argument
    /// list: `param_list`/`body`/`final_args` all correctly use the generic
    /// spelling (the fun's own parameter, always freshly bound to that
    /// name), but the value actually LIVE at the call site is whatever this
    /// Beamtalk name currently resolves to via `lookup_var` — which only
    /// coincides with the generic spelling when the local was itself
    /// declared by a plain `:=` (never a parameter). Falls back to the
    /// generic spelling when `lookup_var` has no entry (never observed in
    /// practice — every threaded local is bound by the time a loop
    /// references it — kept as defense-in-depth, matching this method's own
    /// pre-ADR-0111-Addendum-15 behavior).
    pub fn initial_direct_args(&self, generator: &CoreErlangGenerator) -> Vec<String> {
        self.threaded_locals
            .iter()
            .map(|v| generator.resolve_local_core_var(v))
            .collect()
    }

    /// Generates the exit `{'nil', StateAcc}` expression for the false arm of a
    /// direct-params loop.
    ///
    /// Because variables are carried as fun parameters, not in a map, the
    /// `StateAcc` must be rebuilt once at loop exit so that the caller can extract
    /// updated values using the same `maps:get` protocol as before.
    ///
    /// `param_names` are the Core Erlang names of each threaded local IN THE CURRENT
    /// ITERATION (i.e. the fun parameter names at the point of the false arm).
    /// For the false-arm case these are the initial parameter names, not updated ones.
    ///
    /// Reads [`Self::packs_from_fresh_map`] — this is the direct-params fast
    /// path's own `StateAcc` rebuild, and class methods have no `State` to
    /// rebuild from here either.
    ///
    pub fn generate_exit_stateacc(
        &self,
        param_names: &[String],
        generator: &mut CoreErlangGenerator,
    ) -> Document<'static> {
        let starts_from_fresh_map = self.packs_from_fresh_map(generator);
        if self.threaded_locals.is_empty() && !starts_from_fresh_map {
            return docvec!["{'nil', ", leaf::var(self.initial_state_var.clone()), "}",];
        }
        let mut docs: Vec<Document<'static>> = Vec::new();
        // Value-type methods and class methods have no actor State
        // to rebuild from — start from a fresh empty map instead.
        let mut current = if starts_from_fresh_map {
            let exit_var = generator.fresh_temp_var("ExitSA");
            docs.push(docvec![
                "let ",
                leaf::var(exit_var.clone()),
                " = call 'maps':'new'() in ",
            ]);
            exit_var
        } else {
            self.initial_state_var.clone()
        };
        for (var_name, param) in self.threaded_locals.iter().zip(param_names.iter()) {
            let key = self.state_key(var_name);
            let next_var = generator.fresh_temp_var("ExitSA");
            docs.push(docvec![
                "let ",
                leaf::var(next_var.clone()),
                " = call 'maps':'put'(",
                leaf::atom(key),
                ", ",
                leaf::var(param.clone()),
                ", ",
                leaf::var(current),
                ") in ",
            ]);
            current = next_var;
        }
        docs.push(docvec!["{'nil', ", leaf::var(current), "}",]);
        Document::Vec(docs)
    }

    /// Generates `let X = maps:get(key, FinalState) in` for each threaded local
    /// to extract updated values after the loop completes.
    ///
    /// Returns the extract code as a `Document` (replacing the legacy
    /// `String` variant that used `format!` to produce CE syntax).
    pub fn generate_extract_suffix_doc(
        &self,
        final_state_var: &str,
        generator: &CoreErlangGenerator,
    ) -> Document<'static> {
        let mut docs: Vec<Document<'static>> = Vec::new();
        for var_name in &self.threaded_locals {
            docs.push(docvec![
                CoreErlangGenerator::state_get_let_doc(
                    generator.resolve_local_core_var(var_name),
                    self.state_key(var_name),
                    final_state_var,
                    None,
                ),
                " in ",
            ]);
        }
        Document::Vec(docs)
    }

    // ─── Tuple accumulator helpers ───────────────────────────────────

    /// Returns the current Core Erlang bindings of all threaded locals as a `Document`.
    ///
    /// Example: `threaded_locals = ["sum", "count"]` → `Sum1, Count`.
    /// Returns `Document::Nil` when `threaded_locals` is empty.
    pub fn current_vars_doc(&self, generator: &CoreErlangGenerator) -> Document<'static> {
        join(
            self.threaded_locals
                .iter()
                .map(|v| leaf::var(generator.resolve_local_core_var(v))),
            &Document::Str(", "),
        )
    }

    /// Returns the initial-values tuple `Document` constructed from outer-scope bindings.
    ///
    /// Call this **before** `push_scope()` so the bindings reflect the state before
    /// the loop.  Example: `threaded_locals = ["sum"]` → `{Sum}`.
    /// Returns `Document::Str("{}")` when `threaded_locals` is empty.
    pub fn initial_vars_tuple_doc(&self, generator: &CoreErlangGenerator) -> Document<'static> {
        if self.threaded_locals.is_empty() {
            return Document::Str("{}");
        }
        self.acc_repack_doc(generator)
    }

    /// The [`FoldCarry`] a tuple-acc fold's accumulator statement carries.
    pub fn fold_carry(&self) -> FoldCarry {
        match (self.fold_acc_shape, self.threaded_locals.as_slice()) {
            (FoldAccShape::Bare, [local]) if !fault!(BareFoldTupleRepack) => {
                FoldCarry::BareLocal(local.clone())
            }
            _ => FoldCarry::Locals(self.threaded_locals.clone()),
        }
    }

    /// The `do:`-shaped accumulator value over the current bindings of the
    /// threaded locals: the one local itself for [`FoldAccShape::Bare`],
    /// else `{Var1, ..., VarN}`. Used for the fold's initial value and
    /// every per-iteration repack of a gate-slot-free (`do:`) fold.
    pub fn acc_repack_doc(&self, generator: &CoreErlangGenerator) -> Document<'static> {
        match self.fold_acc_shape {
            FoldAccShape::Bare if fault!(BareFoldTupleRepack) => {
                docvec!["{", self.current_vars_doc(generator), "}"]
            }
            FoldAccShape::Bare => self.current_vars_doc(generator),
            FoldAccShape::Tuple => docvec!["{", self.current_vars_doc(generator), "}"],
        }
    }

    /// Returns element-extraction code after foldl completes for tuple mode as a `Document`.
    ///
    /// Generates `let V = call 'erlang':'element'(idx, acc) in ...` using the
    /// outer-scope binding names (from `lookup_var`) as targets.
    ///
    /// `index_offset` — same convention as `generate_foldl_loop_body`'s `acc_param_name`/`node_gate_slots`.
    pub fn generate_tuple_extract_suffix_doc(
        &self,
        final_acc_var: &str,
        index_offset: usize,
        generator: &CoreErlangGenerator,
    ) -> Document<'static> {
        let mut docs: Vec<Document<'static>> = Vec::new();
        for (i, var_name) in self.threaded_locals.iter().enumerate() {
            let core_var = generator.resolve_local_core_var(var_name);
            if self.fold_acc_shape == FoldAccShape::Bare {
                docs.push(docvec![
                    "let ",
                    leaf::var(core_var),
                    " = ",
                    leaf::var(final_acc_var.to_string()),
                    " in ",
                ]);
                continue;
            }
            let idx = index_offset + i;
            docs.push(docvec![
                "let ",
                leaf::var(core_var),
                " = ",
                form::element(idx, leaf::var(final_acc_var.to_string())),
                " in ",
            ]);
        }
        Document::Vec(docs)
    }

    /// Re-packs updated locals back into the `StateAcc` map after a tuple-acc loop,
    /// returning a `(Document, final_var_name)` pair instead of mutating a `String`.
    ///
    /// The returned `Document` contains the `let PkSt1 = maps:put(...) in ...` chain.
    /// The returned `String` is the name of the final packed-state variable (`PkStN`).
    ///
    /// Must be called AFTER `generate_tuple_extract_suffix_doc` so that the Core Erlang
    /// variable names (e.g. `Total`) refer to the extracted (updated) values.
    ///
    /// BT-4089: seeds from a fresh `maps:new()` in a frame with no ambient
    /// `State` ([`Self::packs_from_fresh_map`]), exactly like
    /// [`Self::generate_pack_prefix`] — the repack used to seed from
    /// [`Self::initial_state_var`] unconditionally, which is the ambient actor
    /// `State`, unbound in an actor class method (`erlc` rejects the module
    /// with `unbound variable 'State'`).
    pub fn append_repack_stateacc_doc(
        &self,
        generator: &mut CoreErlangGenerator,
    ) -> (Document<'static>, String) {
        // Test-only fault injection (BT-4089): the pre-fix repack, seeding
        // from the ambient actor `State` whatever the scope, so the pin below
        // is shown to fire on a real compile
        // (`tests/class_side_operand_producer_corpus.rs`).
        let force_ambient = fault!(TupleAccRepackFromAmbientState);
        let mut docs: Vec<Document<'static>> = Vec::new();
        let mut current = if !force_ambient && self.packs_from_fresh_map(generator) {
            let fresh_map_var = generator.fresh_temp_var("InitMap");
            docs.push(docvec![
                "let ",
                leaf::var(fresh_map_var.clone()),
                " = call 'maps':'new'() in ",
            ]);
            fresh_map_var
        } else {
            // This branch reads the ambient actor `State` by construction. In
            // a frame with none that variable is unbound (BT-4089): fail
            // loudly here, through the shared verifier path, rather than in
            // `erlc`. Reached with a fresh-map frame only under the fault
            // above or a future re-routing of such a frame here.
            if self.packs_from_fresh_map(generator) {
                generator.report_threaded_ir_verify_errors(
                    &[VerifyError::ActorStateInClassMethod {
                        defect: ClassMethodDefect::TupleAccRepackFromAmbientState,
                        at: self.span,
                    }],
                    "tuple-acc repack seeded from the ambient actor State in a frame with none",
                    self.span,
                );
            }
            self.initial_state_var.clone()
        };
        for var_name in &self.threaded_locals {
            let core_var = generator.resolve_local_core_var(var_name);
            let key = self.state_key(var_name);
            let pack_var = generator.fresh_temp_var("PkSt");
            docs.push(docvec![
                "let ",
                leaf::var(pack_var.clone()),
                " = call 'maps':'put'(",
                leaf::atom(key),
                ", ",
                leaf::var(core_var),
                ", ",
                leaf::var(current),
                ") in ",
            ]);
            current = pack_var;
        }
        (Document::Vec(docs), current)
    }

    /// The tail of a closed tuple/bare `do:`-style fold, after the `foldl`
    /// call has bound `extract_doc`'s `FoldResult`. Normally the extracted
    /// locals are repacked into the `{'nil', Map}` carrier the producer site
    /// unpacks. BT-4629: when `discard` (the producer's locals are never read
    /// again, `LoopMode::discarded_fold_block`) nothing reads the map, so the carrier is just `{'nil'}`.
    pub fn closed_fold_tail_doc(
        &self,
        generator: &mut CoreErlangGenerator,
        extract_doc: Document<'static>,
        discard: bool,
    ) -> Document<'static> {
        if discard {
            return docvec!["{'nil'}"];
        }
        let (repack_doc, stateacc) = self.append_repack_stateacc_doc(generator);
        docvec![
            extract_doc,
            repack_doc,
            "{'nil', ",
            leaf::var(stateacc),
            "}"
        ]
    }
}

#[cfg(test)]
mod tests;
