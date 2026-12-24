// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use super::*;

// ─── Helper constructors ────────────────────────────────────────────────────

/// Creates a bare `CoreErlangGenerator` (not inside a class method).
fn plain_generator() -> CoreErlangGenerator {
    CoreErlangGenerator::new("test")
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
        fold_receiver: None,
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
fn fallback_reason_display_all_variants() {
    // Ensure every variant has a non-empty display string.
    let variants = [
        StateAccFallbackReason::None,
        StateAccFallbackReason::ConditionStateEffects,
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

// ─── ModeChoice::select (BT-6097) ───────────────────────────────────────────
//
// The one place a loop's or fold's threading mode is decided. Outside the REPL
// a loop is `StateAcc` only for a condition with state effects; the generated
// corpus (`tests/no_state_acc_corpus.rs`) proves it over real compiles.

#[test]
fn a_letrec_loop_is_direct_params_outside_the_repl() {
    let choice = ModeChoice::select(ModeInputs {
        allow_direct_params: true,
        allow_tuple_acc: false,
        is_repl: false,
        cond_has_state_effects: false,
    });
    assert!(choice.use_direct_params);
    assert!(!choice.use_tuple_acc);
    assert_eq!(choice.fallback_reason, ModeFallback::None);
}

#[test]
fn a_fold_is_tuple_acc_outside_the_repl() {
    let choice = ModeChoice::select(ModeInputs {
        allow_direct_params: false,
        allow_tuple_acc: true,
        is_repl: false,
        cond_has_state_effects: false,
    });
    assert!(!choice.use_direct_params);
    assert!(choice.use_tuple_acc);
    assert_eq!(choice.fallback_reason, ModeFallback::None);
}

#[test]
fn a_condition_with_state_effects_is_the_one_reason_a_loop_is_state_acc() {
    let choice = ModeChoice::select(ModeInputs {
        allow_direct_params: true,
        allow_tuple_acc: false,
        is_repl: false,
        cond_has_state_effects: true,
    });
    assert!(!choice.use_direct_params);
    assert!(!choice.use_tuple_acc);
    assert_eq!(choice.fallback_reason, ModeFallback::ConditionStateEffects);
}

#[test]
fn a_fold_has_no_condition_so_state_effects_do_not_move_it() {
    let choice = ModeChoice::select(ModeInputs {
        allow_direct_params: false,
        allow_tuple_acc: true,
        is_repl: false,
        cond_has_state_effects: true,
    });
    assert!(choice.use_tuple_acc);
    assert_eq!(choice.fallback_reason, ModeFallback::None);
}

#[test]
fn the_repl_keeps_the_map_for_every_loop_and_fold() {
    for (letrec, fold) in [(true, false), (false, true)] {
        let choice = ModeChoice::select(ModeInputs {
            allow_direct_params: letrec,
            allow_tuple_acc: fold,
            is_repl: true,
            cond_has_state_effects: false,
        });
        assert!(!choice.use_direct_params, "letrec={letrec}");
        assert!(!choice.use_tuple_acc, "fold={fold}");
        assert_eq!(choice.fallback_reason, ModeFallback::Repl);
    }
}

#[test]
fn the_agreement_oracle_forces_a_fold_onto_the_map() {
    crate::core_erlang::fault::with(crate::core_erlang::fault::Fault::ForceStateAccFold, || {
        let choice = ModeChoice::select(ModeInputs {
            allow_direct_params: false,
            allow_tuple_acc: true,
            is_repl: false,
            cond_has_state_effects: false,
        });
        assert!(!choice.use_tuple_acc);
        assert_eq!(choice.fallback_reason, ModeFallback::ForcedFold);
        // A letrec loop is not a fold: the oracle leaves it alone.
        assert!(
            ModeChoice::select(ModeInputs {
                allow_direct_params: true,
                allow_tuple_acc: false,
                is_repl: false,
                cond_has_state_effects: false
            })
            .use_direct_params
        );
    });
}

// ─── closed_fold_tail_doc (BT-4647) ─────────────────────────────────────────

fn closed_tail(discard: bool) -> String {
    let mut generator = plain_generator();
    let plan = make_plan(vec!["x".into()], KeyStyle::LocalPrefixed, false, true);
    plan.closed_fold_tail_doc(&mut generator, Document::Str("EXTRACT "), discard, None)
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
