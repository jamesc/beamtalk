// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6096: `VerifyError::DirectParamsFamilyNotCarried` over hand-built `DirectParams`
//! `ConditionalLoop` nodes. The same invariant is shown to fire on a real compile, over a
//! generated corpus, by `tests/value_type_letrec_self_corpus.rs`.
//!
//! **Invariant (every scope):** a loop's carried families are those its condition and body
//! produce, in `DirectParams` mode as in `StateAcc` mode. A body that advances the value-type
//! `Self` (a top-level `Bind` of the `SelfVt` family in the loop's frame) needs a `Gensym`-seeded
//! `produces` entry, the loop's own parameter.

use super::*;
use crate::core_erlang::threaded_ir::verify_in_scope;

const FRAME: FrameId = FrameId::new(1);

fn self_bind(source: VersionedVar, target: VersionedVar) -> ThreadedStmt {
    ThreadedStmt::Bind {
        target,
        source,
        op: BindOp::Put {
            field: "m".to_string(),
            value: ValueRef::Var("_Val".to_string()),
        },
        span: span(),
    }
}

/// `1 to: 3 do: [:i | self.m := ...; seen := seen + 1]` as a `DirectParams` loop: `Seen` is the
/// one threaded local, `family` the extra `produces` entry (if any).
fn loop_writing_self(mode: ThreadingMode, family: Option<VersionedVar>) -> Vec<ThreadedStmt> {
    let seed = family.clone().unwrap_or_else(|| self_var(0, FRAME));
    let mut produces = vec![local("seen", 0, FRAME)];
    produces.extend(family);
    vec![ThreadedStmt::ConditionalLoop {
        fn_name: "loop".to_string(),
        mode,
        frame: FRAME,
        threads: vec!["seen".to_string()],
        counter: None,
        condition: Vec::new(),
        condition_families: Vec::new(),
        condition_value: ValueRef::Literal("'true'"),
        continue_arm: Document::Str("<opaque continue arm>"),
        body: vec![self_bind(seed, self_var(1, FRAME))],
        produces,
        outer_args: None,
        exit_arm: Document::Str("<opaque exit>"),
        entry_line: None,
        span: span(),
    }]
}

fn gensym_family() -> VersionedVar {
    VersionedVar::new(VersionPrefix::Gensym("Self".to_string()), 0, FRAME)
}

fn not_carried() -> VerifyError {
    VerifyError::DirectParamsFamilyNotCarried {
        family: VersionPrefix::SelfVt,
        at: span(),
    }
}

/// The shape lifting the planner guard alone produced: `Self1` is bound and never carried.
#[test]
fn a_direct_params_loop_that_writes_self_without_carrying_it_is_rejected() {
    let ir = loop_writing_self(ThreadingMode::DirectParams, None);
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ValueType),
        vec![not_carried()]
    );
}

#[test]
fn a_direct_params_loop_that_carries_self_as_a_loop_parameter_passes() {
    let ir = loop_writing_self(ThreadingMode::DirectParams, Some(gensym_family()));
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
}

/// The parameter exists but the body's first write still reads the method's live
/// `Self`: the seed rebase (`rebase_loop_seed`) was skipped.
#[test]
fn a_family_parameter_the_first_write_does_not_read_is_rejected() {
    let mut ir = loop_writing_self(ThreadingMode::DirectParams, Some(gensym_family()));
    let ThreadedStmt::ConditionalLoop { body, .. } = &mut ir[0] else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    *body = vec![self_bind(self_var(0, FRAME), self_var(1, FRAME))];
    assert_eq!(
        verify_in_scope(&ir, ScopeKind::ValueType),
        vec![not_carried()]
    );
}

/// A loop that writes no `Self` carries no family: nothing to flag.
#[test]
fn a_direct_params_loop_that_writes_no_self_needs_no_family() {
    let mut ir = loop_writing_self(ThreadingMode::DirectParams, None);
    let ThreadedStmt::ConditionalLoop { body, .. } = &mut ir[0] else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    body.clear();
    assert_eq!(verify_in_scope(&ir, ScopeKind::ValueType), Vec::new());
}

/// A `Bind` of `Self` in another frame (a nested construct's own) is not this loop's chain.
#[test]
fn a_self_bind_in_another_frame_is_not_this_loops_family() {
    let mut ir = loop_writing_self(ThreadingMode::DirectParams, None);
    let ThreadedStmt::ConditionalLoop { body, .. } = &mut ir[0] else {
        unreachable!("the fixture is one ConditionalLoop");
    };
    let other = FrameId::new(2);
    *body = vec![self_bind(self_var(0, other), self_var(1, other))];
    assert!(
        !verify_in_scope(&ir, ScopeKind::ValueType).contains(&not_carried()),
        "another frame's Self chain is that frame's own business"
    );
}

/// Only `DirectParams` is judged here: a `StateAcc` loop's family check is
/// `StateAccLoopWithoutLocals` / `carries_family`.
#[test]
fn the_rule_is_for_direct_params_loops_only() {
    let ir = loop_writing_self(
        ThreadingMode::StateAcc(StateAccFallbackReason::ConditionStateEffects),
        None,
    );
    assert!(!verify_in_scope(&ir, ScopeKind::ValueType).contains(&not_carried()));
}
