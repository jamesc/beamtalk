// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3725: `verify_in_scope`'s `ActorStateInClassMethod` — a class-method
//! scope never opens a locals-less `StateAcc` loop or threads the
//! `State`/`SelfVt` family — and ADR 0131 §3's extension to
//! `ScopeKind::ValueType`: a value-type method never threads the actor
//! `State` family.

use super::*;
use crate::core_erlang::threaded_ir::verify_in_scope;

/// The pre-BT-3694-fix shape: `[self foo > 0] whileTrue: [self foo]` inside a
/// class method took the `StateAcc` loop shape with no threaded local (its
/// condition's self-send counted as a state effect), so its seed could only be
/// the ambient actor `State`.
fn locals_less_state_acc_loop(reason: StateAccFallbackReason) -> Vec<ThreadedStmt> {
    let frame = FrameId::new(1);
    vec![ThreadedStmt::ConditionalLoop {
        fn_name: "while".to_string(),
        mode: ThreadingMode::StateAcc(reason),
        frame,
        threads: Vec::new(),
        counter: None,
        condition: Vec::new(),
        condition_families: Vec::new(),
        condition_value: ValueRef::Literal("'true'"),
        continue_arm: Document::Str("<opaque continue arm>"),
        body: Vec::new(),
        produces: vec![VersionedVar::new(VersionPrefix::Bindings, 0, frame)],
        outer_args: Some(vec![leaf::var("State".to_string())]),
        exit_arm: Document::Str("<opaque exit>"),
        entry_line: None,
        span: span(),
    }]
}

/// [`locals_less_state_acc_loop`] with a threaded local (`x`): the loop of a
/// verifier check that is about the *reason*, not about a missing seed.
/// BT-6097: in a class method "locals-less" is the node's empty `threads`.
fn state_acc_loop_threading_a_local(reason: StateAccFallbackReason) -> Vec<ThreadedStmt> {
    let mut ir = locals_less_state_acc_loop(reason);
    let ThreadedStmt::ConditionalLoop { threads, .. } = &mut ir[0] else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    threads.push("x".to_string());
    ir
}

/// BT-6097: in a class method a `StateAcc` node that threads nothing has no seed
/// whatever its label (`ConditionStateEffects` included): the verifier decides it
/// from the node, so it does not depend on `condition_has_state_effects`
/// answering false there.
#[test]
fn class_method_rejects_a_locals_less_condition_effects_loop() {
    let ir = locals_less_state_acc_loop(StateAccFallbackReason::ConditionStateEffects);
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ClassMethod),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::StateAccLoopWithoutLocals,
            at: span(),
        }]
    );
}

#[test]
fn class_method_rejects_locals_less_state_acc_loop() {
    let ir = locals_less_state_acc_loop(StateAccFallbackReason::NoThreadedLocals);
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ClassMethod),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::StateAccLoopWithoutLocals,
            at: span(),
        }]
    );
}

/// BT-6013: a cell scope never sends a loop to `StateAcc` for a self-send in its
/// body (`LoopGuards`), so that label is a guard that was not lifted. BT-6015:
/// a value type lifts the self-send and inline-conditional-write guards too, so
/// both labels are rejected there as well.
#[test]
fn class_method_rejects_state_acc_loop_for_a_lifted_guard() {
    let ir = state_acc_loop_threading_a_local(StateAccFallbackReason::SelfSendInBody);
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ClassMethod),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::StateAccLoopForLiftedGuard,
            at: span(),
        }]
    );
    // BT-6031: the inline conditional write is lifted in a cell scope too.
    for scope in [ScopeKind::ClassMethod, ScopeKind::ValueType] {
        for reason in [
            StateAccFallbackReason::SelfSendInBody,
            StateAccFallbackReason::InlineConditionalThreadedWrite,
        ] {
            assert!(
                verify_in_scope(&state_acc_loop_threading_a_local(reason.clone()), scope).contains(
                    &VerifyError::ActorStateInClassMethod {
                        defect: ClassMethodDefect::StateAccLoopForLiftedGuard,
                        at: span(),
                    }
                ),
                "{scope:?} {reason:?}"
            );
        }
    }
}

/// BT-6019: a cell scope's `StateAcc` loop has one of two reasons:
/// `ConditionStateEffects` (BT-6035, deferred) or the tier-2 value call
/// family. Every other label is a guard that was not lifted, or a label
/// hiding one (`Other("ValueType context")` hid a class method's
/// `ConditionStateEffects`). Fails before the check exists: no error at all.
#[test]
fn class_method_rejects_state_acc_loop_for_an_unexpected_reason() {
    let unexpected = vec![
        StateAccFallbackReason::ControlFlowMutations,
        StateAccFallbackReason::Other("ValueType context"),
        StateAccFallbackReason::Other("not a letrec loop"),
    ];
    for reason in unexpected {
        assert_eq!(
            verify_in_scope(
                &state_acc_loop_threading_a_local(reason.clone()),
                ScopeKind::ClassMethod
            ),
            vec![VerifyError::ActorStateInClassMethod {
                defect: ClassMethodDefect::StateAccLoopForUnexpectedReason,
                at: span(),
            }],
            "{reason:?}"
        );
    }
}

/// BT-6019, BT-6098: the one reason that stays is accepted in a cell scope, and a
/// value type (whose guards stay, BT-6015) is not constrained by the check.
#[test]
fn class_method_accepts_the_state_acc_reasons_that_stay() {
    let reason = StateAccFallbackReason::ConditionStateEffects;
    assert_eq!(
        verify_in_scope(
            &state_acc_loop_threading_a_local(reason.clone()),
            ScopeKind::ClassMethod
        ),
        Vec::new(),
        "{reason:?}"
    );
    assert_eq!(
        verify_in_scope(
            &state_acc_loop_threading_a_local(StateAccFallbackReason::Other("ValueType context")),
            ScopeKind::ValueType
        ),
        Vec::new()
    );
}

#[test]
fn class_method_accepts_state_acc_loop_carrying_locals() {
    // A class-method loop that threads a local rides a `StateAcc` map seeded
    // from a fresh `maps:new()` — legitimate, and its reason is never
    // `NoThreadedLocals`. (BT-6013: not `SelfSendInBody`, which a cell scope
    // never has; `ConditionStateEffects` is a reason that stays.)
    let ir = state_acc_loop_threading_a_local(StateAccFallbackReason::ConditionStateEffects);
    assert_eq!(verify_in_scope(&ir, ScopeKind::ClassMethod), Vec::new());
}

#[test]
fn instance_scope_is_unconstrained_by_the_class_method_invariant() {
    let ir = locals_less_state_acc_loop(StateAccFallbackReason::NoThreadedLocals);
    assert_eq!(verify_in_scope(&ir, ScopeKind::Instance), Vec::new());
    assert_eq!(verify(&ir), Vec::new());
}

/// BT-3999: `[self done] whileTrue: [nil]` in a value-type (or `TestCase`)
/// method took the locals-less `StateAcc` shape and seeded it from the actor
/// `State`, which a value-type method has no binding for.
#[test]
fn value_type_rejects_locals_less_state_acc_loop() {
    let ir = locals_less_state_acc_loop(StateAccFallbackReason::NoThreadedLocals);
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ValueType),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::StateAccLoopWithoutLocals,
            at: span(),
        }]
    );
}

/// BT-6097: a value-type loop that threads no local but carries the method's own
/// `SelfVt` family packs a fresh `maps:new()`: it has a seed. A `Letrec` loop
/// carries the family as a trailing (`Gensym`-seeded) loop parameter.
#[test]
fn value_type_accepts_locals_less_state_acc_loop_carrying_self() {
    // BT-6097: the one reason a value-type loop is still `StateAcc` with no
    // local to carry: its condition has state effects.
    let mut ir = locals_less_state_acc_loop(StateAccFallbackReason::ConditionStateEffects);
    let ThreadedStmt::ConditionalLoop {
        produces, frame, ..
    } = &mut ir[0]
    else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    let frame = *frame;
    produces.push(VersionedVar::new(
        VersionPrefix::Gensym("SelfLoop".to_string()),
        0,
        frame,
    ));
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
    // A class method threads no family: a locals-less loop is still rejected there.
    let ThreadedStmt::ConditionalLoop { mode, .. } = &mut ir[0] else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    *mode = ThreadingMode::StateAcc(StateAccFallbackReason::NoThreadedLocals);
    assert_eq!(verify_in_scope(&ir, ScopeKind::ClassMethod).len(), 1);
}

/// BT-6097: `NoThreadedLocals` is never a value-type loop's or fold's label:
/// a body that threads no local carries `Self` alone (`DirectParams` /
/// `TupleAcc`), so the verifier rejects the `StateAcc` node even when it
/// carries `Self`.
#[test]
fn value_type_rejects_no_threaded_locals_state_acc_even_carrying_self() {
    let mut ir = locals_less_state_acc_loop(StateAccFallbackReason::NoThreadedLocals);
    let ThreadedStmt::ConditionalLoop {
        produces, frame, ..
    } = &mut ir[0]
    else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    let frame = *frame;
    produces.push(VersionedVar::new(
        VersionPrefix::Gensym("SelfLoop".to_string()),
        0,
        frame,
    ));
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ValueType),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::StateAccLoopForLiftedGuard,
            at: span(),
        }]
    );
}

/// A fold carries `SelfVt` through its accumulator; its body binds `Self`.
#[test]
fn value_type_accepts_locals_less_state_acc_fold_binding_self() {
    let frame = FrameId::new(1);
    let ir = vec![ThreadedStmt::Threaded {
        mode: ThreadingMode::StateAcc(StateAccFallbackReason::ConditionStateEffects),
        frame,
        threads: Vec::new(),
        body: vec![ThreadedStmt::Bind {
            target: self_var(1, frame),
            source: self_var(0, frame),
            op: BindOp::Direct(ValueRef::Literal("'ok'")),
            span: span(),
        }],
        produces: vec![VersionedVar::new(VersionPrefix::Bindings, 0, frame)],
        span: span(),
    }];
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
}

#[test]
fn class_method_rejects_state_family_bind() {
    let frame = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: VersionedVar::new(VersionPrefix::Bindings, 1, frame),
        source: VersionedVar::new(VersionPrefix::Bindings, 0, frame),
        op: BindOp::Direct(ValueRef::Literal("'ok'")),
        span: span(),
    }];
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ClassMethod),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::FamilyVersion(VersionPrefix::Bindings),
            at: span(),
        }]
    );
    assert_eq!(verify_in_scope(&ir, ScopeKind::Instance), Vec::new());
}

#[test]
fn class_method_rejects_self_vt_family_bind() {
    let frame = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: self_var(1, frame),
        source: self_var(0, frame),
        op: BindOp::Direct(ValueRef::Literal("'ok'")),
        span: span(),
    }];
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ClassMethod),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::FamilyVersion(VersionPrefix::SelfVt),
            at: span(),
        }]
    );
}

#[test]
fn class_method_accepts_state_acc_map_versions_inside_a_threading_frame() {
    // Inside a `Threaded`/`ConditionalLoop` frame the `State` prefix is the
    // `StateAcc` map's version (it carries threaded locals in a class method),
    // not the actor `State` family — only a method-level `State` bind is.
    let frame = FrameId::new(1);
    let ir = vec![ThreadedStmt::Threaded {
        mode: ThreadingMode::StateAcc(StateAccFallbackReason::ConditionStateEffects),
        frame,
        // BT-6097: it carries a threaded local, as the comment above says.
        threads: vec!["x".to_string()],
        body: vec![ThreadedStmt::Bind {
            target: VersionedVar::new(VersionPrefix::Bindings, 1, frame),
            source: VersionedVar::new(VersionPrefix::Bindings, 0, frame),
            op: BindOp::Direct(ValueRef::Literal("'ok'")),
            span: span(),
        }],
        produces: vec![VersionedVar::new(VersionPrefix::Bindings, 1, frame)],
        span: span(),
    }];
    assert_eq!(verify_in_scope(&ir, ScopeKind::ClassMethod), Vec::new());
}

#[test]
fn class_method_accepts_local_binds() {
    let frame = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: local("Sum", 1, frame),
        source: local("Sum", 0, frame),
        op: BindOp::Direct(ValueRef::Literal("1")),
        span: span(),
    }];
    assert_eq!(verify_in_scope(&ir, ScopeKind::ClassMethod), Vec::new());
}

// ── ADR 0131 §3: ScopeKind::ValueType ────────────────────────────────────

/// The o3 value-type shape's pre-fix IR: `r := (4 =:= 5 ifTrue: [2] ifFalse:
/// [t := t + 1. 1]) + 1` in a value-type method. `inline_control_flow_producer`
/// hard-codes the `State` family, so the conditional's tuple is followed by a
/// method-level `State1 = element(2, CF)` extraction — a `State` the
/// value-type method never had (`erlc`: unbound `State`).
fn o3_value_type_pre_fix_ir() -> Vec<ThreadedStmt> {
    let frame = FrameId::ROOT;
    vec![
        ThreadedStmt::Statement(docvec!["let _CF1 = <conditional tuple> in "], span()),
        ThreadedStmt::Bind {
            target: VersionedVar::new(VersionPrefix::Bindings, 1, frame),
            source: VersionedVar::new(VersionPrefix::Bindings, 0, frame),
            op: BindOp::Direct(ValueRef::Doc(docvec!["call 'erlang':'element'(2, _CF1)"])),
            span: span(),
        },
    ]
}

#[test]
fn value_type_method_rejects_the_actor_state_family() {
    assert_eq!(
        verify_in_scope(&o3_value_type_pre_fix_ir(), ScopeKind::ValueType),
        vec![VerifyError::ActorStateInClassMethod {
            defect: ClassMethodDefect::FamilyVersion(VersionPrefix::Bindings),
            at: span(),
        }]
    );
    // The same IR is an ordinary `State` step in an actor instance method.
    assert_eq!(
        verify_in_scope(&o3_value_type_pre_fix_ir(), ScopeKind::Instance),
        Vec::new()
    );
}

#[test]
fn threaded_scope_derives_value_type_from_the_generator_context() {
    let mut generator = CoreErlangGenerator::new("scope_kind_derivation");
    generator.context = crate::core_erlang::CodeGenContext::ValueType;
    assert_eq!(generator.threaded_scope(), ScopeKind::ValueType);
    // A value type's class-side method is a class method first.
    generator.set_in_class_method(true);
    assert_eq!(generator.threaded_scope(), ScopeKind::ClassMethod);
    generator.set_in_class_method(false);
    generator.context = crate::core_erlang::CodeGenContext::Actor;
    assert_eq!(generator.threaded_scope(), ScopeKind::Instance);
}

#[test]
fn value_type_method_accepts_its_own_self_family() {
    let frame = FrameId::ROOT;
    let ir = vec![ThreadedStmt::Bind {
        target: self_var(1, frame),
        source: self_var(0, frame),
        op: BindOp::Direct(ValueRef::Literal("'ok'")),
        span: span(),
    }];
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
}

#[test]
fn value_type_method_accepts_state_acc_map_versions_inside_a_threading_frame() {
    let frame = FrameId::new(1);
    let ir = vec![ThreadedStmt::Threaded {
        mode: ThreadingMode::StateAcc(StateAccFallbackReason::None),
        frame,
        threads: Vec::new(),
        body: vec![ThreadedStmt::Bind {
            target: VersionedVar::new(VersionPrefix::Bindings, 1, frame),
            source: VersionedVar::new(VersionPrefix::Bindings, 0, frame),
            op: BindOp::Direct(ValueRef::Literal("'ok'")),
            span: span(),
        }],
        produces: vec![VersionedVar::new(VersionPrefix::Bindings, 1, frame)],
        span: span(),
    }];
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
}

/// BT-6033: a fold left on a `StateAcc` map for a real reason, nested in a
/// `DirectParams` loop, is rejected in every scope (the retired
/// `list_op_needs_stateacc_fallback` used to keep it from being selected).
#[test]
fn state_acc_fold_under_direct_params_is_rejected_in_every_scope() {
    let inner_frame = FrameId::new(2);
    let fold = |reason: StateAccFallbackReason| ThreadedStmt::Threaded {
        mode: ThreadingMode::StateAcc(reason),
        frame: inner_frame,
        threads: vec!["acc".to_string()],
        body: Vec::new(),
        produces: Vec::new(),
        span: span(),
    };
    let outer = |inner: ThreadedStmt| {
        vec![ThreadedStmt::Threaded {
            mode: ThreadingMode::DirectParams,
            frame: FrameId::new(1),
            threads: vec!["acc".to_string()],
            body: vec![inner],
            produces: Vec::new(),
            span: span(),
        }]
    };
    for scope in [
        ScopeKind::ClassMethod,
        ScopeKind::ValueType,
        ScopeKind::Repl,
        ScopeKind::Instance,
    ] {
        for reason in [
            StateAccFallbackReason::SelfSendInBody,
            StateAccFallbackReason::InlineConditionalThreadedWrite,
            StateAccFallbackReason::ControlFlowMutations,
        ] {
            assert!(
                verify_in_scope(&outer(fold(reason.clone())), scope)
                    .contains(&VerifyError::NestedStateAccFallbackUnderDirectParams { at: span() }),
                "{scope:?} {reason:?}"
            );
        }
        // A fold with no threaded local seeds from the ambient map: legitimate.
        assert!(
            !verify_in_scope(
                &outer(fold(StateAccFallbackReason::NoThreadedLocals)),
                scope
            )
            .contains(&VerifyError::NestedStateAccFallbackUnderDirectParams { at: span() }),
            "{scope:?}"
        );
    }
}
