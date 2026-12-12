// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use super::*;
use crate::core_erlang::block_analysis::BlockMutationAnalysis;

/// The non-cell, non-value-type scope: every guard in force (an instance method outside cell mode).
const NOT_CELL: LoopGuards = LoopGuards {
    cell_scope: false,
    value_type: false,
};

/// BT-6013: a cell scope (actor method, actor closure, class method).
const CELL: LoopGuards = LoopGuards {
    cell_scope: true,
    value_type: false,
};

/// BT-6015: a value-type method: only the field-write guard stays.
const VALUE_TYPE: LoopGuards = LoopGuards {
    cell_scope: false,
    value_type: true,
};

// ─── Helper constructors ────────────────────────────────────────────────────

/// Creates a bare `CoreErlangGenerator` (not inside a class method).
fn plain_generator() -> CoreErlangGenerator {
    CoreErlangGenerator::new("test")
}

/// Creates a `BodyEffects` with all flags set to `false`.
fn clean_effects() -> BodyEffects {
    BodyEffects {
        cond_has_state_effects: false,
        has_tier2_threaded_assign: false,
        kept_mirror: None,
        nested_counted_loop_is_state_acc: false,
        has_cf_mutations: false,
        has_conditional_threaded_writes: false,
        has_nlr: false,
    }
}

/// Creates a `BlockMutationAnalysis` with no mutations.
fn clean_body_analysis() -> BlockMutationAnalysis {
    BlockMutationAnalysis::new()
}

/// Creates a `BlockMutationAnalysis` with self-sends.
fn body_with_self_sends() -> BlockMutationAnalysis {
    let mut a = BlockMutationAnalysis::new();
    a.has_self_sends = true;
    a
}

/// Creates a `BlockMutationAnalysis` with field writes.
fn body_with_field_writes(fields: &[&str]) -> BlockMutationAnalysis {
    let mut a = BlockMutationAnalysis::new();
    a.field_writes = fields.iter().map(ToString::to_string).collect();
    a
}

/// Builds a minimal `ThreadingPlan` for testing computed properties.
fn make_plan(
    threaded_locals: Vec<String>,
    key_style: KeyStyle,
    use_direct_params: bool,
    use_tuple_acc: bool,
) -> ThreadingPlan {
    ThreadingPlan {
        threaded_locals,
        initial_state_var: "State".to_string(),
        key_style,
        context: CodeGenContext::Actor,
        span: Span::default(),
        use_direct_params,
        use_tuple_acc,
        tuple_acc_gate_slots: 0,
        fold_acc_shape: FoldAccShape::Tuple,
        fallback_reason: StateAccFallbackReason::None,
        threaded_families: ThreadedFamilies::default(),
    }
}

// ─── StateAccFallbackReason Display tests ───────────────────────────────────

#[test]
fn fallback_reason_display_none() {
    assert_eq!(StateAccFallbackReason::None.to_string(), "none");
}

#[test]
fn fallback_reason_display_self_send() {
    assert_eq!(
        StateAccFallbackReason::SelfSendInBody.to_string(),
        "self-send in loop body"
    );
}

#[test]
fn fallback_reason_display_nested_list_op() {
    assert_eq!(
        StateAccFallbackReason::NestedListOpCrossScope.to_string(),
        "nested list op with cross-scope mutation"
    );
}

#[test]
fn fallback_reason_display_tier2_value_call() {
    assert_eq!(
        StateAccFallbackReason::Tier2ValueCallOnThreaded.to_string(),
        "tier-2 value call on threaded local"
    );
}

#[test]
fn fallback_reason_display_all_variants() {
    // Ensure every variant has a non-empty display string.
    let variants = [
        StateAccFallbackReason::None,
        StateAccFallbackReason::SelfSendInBody,
        StateAccFallbackReason::InlineConditionalThreadedWrite,
        StateAccFallbackReason::ConditionStateEffects,
        StateAccFallbackReason::ControlFlowMutations,
        StateAccFallbackReason::NoThreadedLocals,
        StateAccFallbackReason::Other("other"),
    ];
    for v in &variants {
        assert!(!v.to_string().is_empty(), "variant {v:?} has empty display");
    }
}

// ─── convention_label tests ─────────────────────────────────────────────────

#[test]
fn convention_label_direct_params() {
    let plan = make_plan(vec!["x".into()], KeyStyle::LocalPrefixed, true, false);
    assert_eq!(plan.convention_label(), "direct-params");
}

#[test]
fn convention_label_tuple_acc() {
    let plan = make_plan(vec!["x".into()], KeyStyle::LocalPrefixed, false, true);
    assert_eq!(plan.convention_label(), "tuple-acc");
}

#[test]
fn convention_label_stateacc_fallback() {
    let plan = make_plan(vec!["x".into()], KeyStyle::LocalPrefixed, false, false);
    assert_eq!(plan.convention_label(), "StateAcc");
}

// ─── state_key tests ────────────────────────────────────────────────────────

#[test]
fn state_key_local_prefixed() {
    let plan = make_plan(vec![], KeyStyle::LocalPrefixed, false, false);
    assert_eq!(plan.state_key("count"), "__local__count");
}

#[test]
fn state_key_repl_plain() {
    let plan = make_plan(vec![], KeyStyle::ReplPlain, false, false);
    assert_eq!(plan.state_key("count"), "count");
}

// ─── select_direct_params tests ─────────────────────────────────────────────

#[test]
fn select_direct_params_eligible() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(ThreadingPlan::select_direct_params(
        true, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_not_allowed() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_direct_params(
        false, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_empty_threaded() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &[],
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_direct_params_blocked_by_state_effects() {
    let threaded = vec!["x".to_string()];
    let analysis = body_with_self_sends();
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_direct_params(
        true, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_blocked_by_cond_state_effects() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.cond_has_state_effects = true;
    assert!(!ThreadingPlan::select_direct_params(
        true, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_blocked_by_tier2() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_tier2_threaded_assign = true;
    assert!(!ThreadingPlan::select_direct_params(
        true, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_blocked_by_nested_list_op() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.kept_mirror = Some(StateAccFallbackReason::NestedListOpCrossScope);
    assert!(!ThreadingPlan::select_direct_params(
        true, &threaded, NOT_CELL, &analysis, &effects
    ));
}

#[test]
fn select_direct_params_cell_scope_lifts_self_sends_and_field_writes() {
    let threaded = vec!["x".to_string()];
    let effects = clean_effects();
    assert!(ThreadingPlan::select_direct_params(
        true,
        &threaded,
        CELL,
        &body_with_self_sends(),
        &effects
    ));
    assert!(ThreadingPlan::select_direct_params(
        true,
        &threaded,
        CELL,
        &body_with_field_writes(&["n"]),
        &effects
    ));
}

#[test]
fn select_direct_params_cell_scope_keeps_the_condition_guard() {
    let threaded = vec!["x".to_string()];
    let mut effects = clean_effects();
    effects.cond_has_state_effects = true;
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &threaded,
        CELL,
        &clean_body_analysis(),
        &effects
    ));
}

/// BT-6015, BT-6095: a value-type loop lifts the self-send, the nested
/// counted-loop and (for a tuple accumulator) control-flow and
/// conditional-write guards, and keeps the field-write and condition guards.
#[test]
fn value_type_lifts_self_send_and_nested_counted_loop_for_direct_params() {
    let threaded = vec!["x".to_string()];
    let effects = clean_effects();
    assert!(ThreadingPlan::select_direct_params(
        true,
        &threaded,
        VALUE_TYPE,
        &body_with_self_sends(),
        &effects
    ));
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &threaded,
        NOT_CELL,
        &body_with_self_sends(),
        &effects
    ));
    // BT-6095: the nested counted-loop guard is lifted in a value type too: an
    // inner loop that writes an outer local is `DirectParams`-compatible. What
    // stays is an inner loop that is itself `StateAcc`.
    assert!(ThreadingPlan::select_direct_params(
        true,
        &threaded,
        VALUE_TYPE,
        &clean_body_analysis(),
        &effects
    ));
    let mut inner_state_acc = clean_effects();
    inner_state_acc.nested_counted_loop_is_state_acc = true;
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &threaded,
        VALUE_TYPE,
        &clean_body_analysis(),
        &inner_state_acc
    ));
}

/// BT-6032, BT-6095: no scope keeps the nested counted-loop guard for a loop
/// that writes an outer local; an inner loop that is itself `StateAcc` keeps
/// it in every scope, and names it (not `ControlFlowMutations` /
/// `Other("ValueType context")`).
#[test]
fn nested_counted_loop_guard_stays_only_for_an_inner_state_acc_loop() {
    let threaded = vec!["x".to_string()];
    let clean = clean_effects();
    let mut inner_state_acc = clean_effects();
    inner_state_acc.nested_counted_loop_is_state_acc = true;
    for guards in [CELL, VALUE_TYPE] {
        assert!(ThreadingPlan::select_direct_params(
            true,
            &threaded,
            guards,
            &clean_body_analysis(),
            &clean
        ));
    }
    for guards in [CELL, NOT_CELL, VALUE_TYPE] {
        assert!(!ThreadingPlan::select_direct_params(
            true,
            &threaded,
            guards,
            &clean_body_analysis(),
            &inner_state_acc
        ));
        assert_eq!(
            ThreadingPlan::determine_fallback_reason(
                false,
                true,
                &threaded,
                CodeGenContext::ValueType,
                guards,
                &clean_body_analysis(),
                &inner_state_acc
            ),
            StateAccFallbackReason::NestedLoopIsStateAcc
        );
    }
}

#[test]
fn value_type_keeps_the_field_write_and_condition_guards() {
    let threaded = vec!["x".to_string()];
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &threaded,
        VALUE_TYPE,
        &body_with_field_writes(&["n"]),
        &clean_effects()
    ));
    let mut effects = clean_effects();
    effects.cond_has_state_effects = true;
    assert!(!ThreadingPlan::select_direct_params(
        true,
        &threaded,
        VALUE_TYPE,
        &clean_body_analysis(),
        &effects
    ));
}

#[test]
fn value_type_lifts_cf_mutations_and_conditional_writes_for_tuple_acc() {
    let threaded = vec!["x".to_string()];
    let mut effects = clean_effects();
    effects.has_cf_mutations = true;
    effects.has_conditional_threaded_writes = true;
    assert!(ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::ValueType,
        VALUE_TYPE,
        &body_with_self_sends(),
        &effects
    ));
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &clean_body_analysis(),
        &effects
    ));
}

// ─── select_tuple_acc tests ─────────────────────────────────────────────────

#[test]
fn select_tuple_acc_eligible() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_not_allowed() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_tuple_acc(
        false,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_empty_threaded() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &[],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_allowed_in_value_type_context() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    assert!(ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::ValueType,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_blocked_by_state_effects() {
    let threaded = vec!["x".to_string()];
    let analysis = body_with_field_writes(&["n"]);
    let effects = clean_effects();
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_cell_scope_lifts_self_sends_field_writes_and_cf_mutations() {
    let threaded = vec!["x".to_string()];
    let mut cf = clean_effects();
    cf.has_cf_mutations = true;
    for (analysis, effects) in [
        (body_with_self_sends(), clean_effects()),
        (body_with_field_writes(&["n"]), clean_effects()),
        (clean_body_analysis(), cf),
    ] {
        assert!(ThreadingPlan::select_tuple_acc(
            true,
            &threaded,
            CodeGenContext::Actor,
            CELL,
            &analysis,
            &effects
        ));
    }
}

#[test]
fn select_tuple_acc_cell_scope_lifts_conditional_threaded_writes() {
    // BT-6031: expected result flips (was `!`): the conditional write guard is lifted in a cell scope.
    let threaded = vec!["x".to_string()];
    let mut effects = clean_effects();
    effects.has_conditional_threaded_writes = true;
    assert!(ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        CELL,
        &clean_body_analysis(),
        &effects
    ));
}

#[test]
fn select_tuple_acc_blocked_by_cf_mutations() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_cf_mutations = true;
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_blocked_by_conditional_threaded_writes() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_conditional_threaded_writes = true;
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

#[test]
fn select_tuple_acc_blocked_by_destructure() {
    let threaded = vec!["x".to_string()];
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.kept_mirror = Some(StateAccFallbackReason::DestructureAsLastExpr);
    assert!(!ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects
    ));
}

// ─── determine_fallback_reason tests ────────────────────────────────────────

#[test]
fn fallback_reason_none_when_optimized_selected() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    let reason = ThreadingPlan::determine_fallback_reason(
        true,
        true,
        &["x".to_string()],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert!(matches!(reason, StateAccFallbackReason::None));
}

#[test]
fn fallback_reason_no_threaded_locals() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        true,
        &[],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert!(matches!(reason, StateAccFallbackReason::NoThreadedLocals));
}

#[test]
fn fallback_reason_not_letrec() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        false,
        &["x".to_string()],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert_eq!(reason, StateAccFallbackReason::Other("not a letrec loop"));
}

#[test]
fn fallback_reason_self_send_in_body() {
    let analysis = body_with_self_sends();
    let effects = clean_effects();
    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        true,
        &["x".to_string()],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert!(matches!(reason, StateAccFallbackReason::SelfSendInBody));
}

#[test]
fn fallback_reason_field_writes_delegates_to_diagnose() {
    // Field writes present but no self-sends — should delegate to diagnose_guard_failure.
    let analysis = body_with_field_writes(&["n"]);
    let mut effects = clean_effects();
    effects.has_tier2_threaded_assign = true;
    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        true,
        &["x".to_string()],
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert_eq!(reason, StateAccFallbackReason::Tier2ValueCallOnThreaded);
}

#[test]
fn fallback_reason_value_type_context() {
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        true,
        &["x".to_string()],
        CodeGenContext::ValueType,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert_eq!(reason, StateAccFallbackReason::Other("ValueType context"));
}

// ─── diagnose_guard_failure tests ───────────────────────────────────────────

#[test]
fn diagnose_nested_list_op() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.kept_mirror = Some(StateAccFallbackReason::NestedListOpCrossScope);
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert_eq!(reason, StateAccFallbackReason::NestedListOpCrossScope);
}

#[test]
fn diagnose_tier2_threaded_assign() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_tier2_threaded_assign = true;
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert_eq!(reason, StateAccFallbackReason::Tier2ValueCallOnThreaded);
}

#[test]
fn diagnose_cond_state_effects() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.cond_has_state_effects = true;
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert!(matches!(
        reason,
        StateAccFallbackReason::ConditionStateEffects
    ));
}

#[test]
fn diagnose_cf_mutations() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_cf_mutations = true;
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert!(matches!(
        reason,
        StateAccFallbackReason::ControlFlowMutations
    ));
}

#[test]
fn diagnose_conditional_threaded_writes() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.has_conditional_threaded_writes = true;
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert!(matches!(
        reason,
        StateAccFallbackReason::InlineConditionalThreadedWrite
    ));
}

#[test]
fn diagnose_destructure_as_last_expr() {
    let analysis = clean_body_analysis();
    let mut effects = clean_effects();
    effects.kept_mirror = Some(StateAccFallbackReason::DestructureAsLastExpr);
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert_eq!(reason, StateAccFallbackReason::DestructureAsLastExpr);
}

#[test]
fn diagnose_self_sends_fallback() {
    let analysis = body_with_self_sends();
    let effects = clean_effects();
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert!(matches!(reason, StateAccFallbackReason::SelfSendInBody));
}

#[test]
fn diagnose_guard_priority_order() {
    // When multiple guards are set, the first in priority order wins.
    let analysis = body_with_self_sends();
    let mut effects = clean_effects();
    effects.kept_mirror = Some(StateAccFallbackReason::NestedListOpCrossScope);
    effects.has_tier2_threaded_assign = true;
    effects.cond_has_state_effects = true;
    // nested list op (`Other`) has highest priority in diagnose_guard_failure,
    // ahead of `ConditionStateEffects`
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert_eq!(reason, StateAccFallbackReason::NestedListOpCrossScope);
}

#[test]
fn diagnose_default_is_control_flow_mutations() {
    // No specific guard triggered, no self-sends — falls through to default.
    let analysis = clean_body_analysis();
    let effects = clean_effects();
    let reason = ThreadingPlan::diagnose_guard_failure(NOT_CELL, &analysis, &effects);
    assert!(matches!(
        reason,
        StateAccFallbackReason::ControlFlowMutations
    ));
}

// ─── BodyEffects struct tests ───────────────────────────────────────────────

#[test]
fn body_effects_default_all_false() {
    let effects = clean_effects();
    assert!(!effects.cond_has_state_effects);
    assert!(!effects.has_tier2_threaded_assign);
    assert!(effects.kept_mirror.is_none());
    // BT-6033: was `!effects.last_is_destructure`.
    assert_ne!(
        effects.kept_mirror,
        Some(StateAccFallbackReason::DestructureAsLastExpr)
    );
    assert!(!effects.has_cf_mutations);
    assert!(!effects.has_conditional_threaded_writes);
}

// ─── Integration: combined strategy selection tests ─────────────────────────

#[test]
fn letrec_pure_locals_selects_direct_params() {
    // Letrec with pure local mutations (no field writes, no self-sends)
    // should select direct-params.
    let threaded = vec!["count".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();

    let direct =
        ThreadingPlan::select_direct_params(true, &threaded, NOT_CELL, &analysis, &effects);
    let tuple = ThreadingPlan::select_tuple_acc(
        false,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );

    assert!(direct);
    assert!(!tuple);
}

#[test]
fn foldl_pure_locals_selects_tuple_acc() {
    // Foldl list-op with pure local mutations should select tuple-acc.
    let threaded = vec!["sum".to_string()];
    let analysis = clean_body_analysis();
    let effects = clean_effects();

    let direct =
        ThreadingPlan::select_direct_params(false, &threaded, NOT_CELL, &analysis, &effects);
    let tuple = ThreadingPlan::select_tuple_acc(
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );

    assert!(!direct);
    assert!(tuple);
}

#[test]
fn letrec_field_writes_block_direct_params() {
    // Letrec with field writes (no self-sends) cannot take direct-params; with
    // `Hybrid` gone the loop threads `StateAcc`.
    let threaded = vec!["x".to_string()];
    let analysis = body_with_field_writes(&["counter"]);
    let effects = clean_effects();

    let direct =
        ThreadingPlan::select_direct_params(true, &threaded, NOT_CELL, &analysis, &effects);

    assert!(!direct); // field writes block direct-params
}

#[test]
fn letrec_self_sends_falls_back_to_stateacc() {
    // Letrec with self-sends should fall back to StateAcc.
    let threaded = vec!["x".to_string()];
    let analysis = body_with_self_sends();
    let effects = clean_effects();

    let direct =
        ThreadingPlan::select_direct_params(true, &threaded, NOT_CELL, &analysis, &effects);
    let tuple = ThreadingPlan::select_tuple_acc(
        false,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );

    assert!(!direct);
    assert!(!tuple);

    let reason = ThreadingPlan::determine_fallback_reason(
        false,
        true,
        &threaded,
        CodeGenContext::Actor,
        NOT_CELL,
        &analysis,
        &effects,
    );
    assert!(matches!(reason, StateAccFallbackReason::SelfSendInBody));
}

// ─── closed_fold_tail_doc (BT-4647) ─────────────────────────────────────────

fn closed_tail(discard: bool) -> String {
    let mut generator = plain_generator();
    let plan = make_plan(vec!["x".into()], KeyStyle::LocalPrefixed, false, true);
    plan.closed_fold_tail_doc(&mut generator, Document::Str("EXTRACT "), discard)
        .to_pretty_string()
}

#[test]
fn closed_fold_tail_discarded_is_bare_carrier() {
    assert_eq!(closed_tail(true), "{'nil'}");
}

#[test]
fn closed_fold_tail_keeps_repack_unless_discarded() {
    let tail = closed_tail(false);
    assert!(
        tail.starts_with("EXTRACT ") && tail.contains("{'nil', "),
        "a non-discarded fold repacks its carrier. Got: {tail}"
    );
}
