// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3511 (ADR 0122 Phase 2): the unified storage-family result-tuple
//! append/extract emission helper (`control_flow::family_slots`) — pins the
//! exact `Document` output for the tuple shapes that remain once class
//! variables stopped being a threaded family (ADR 0130: `[State]` and
//! `[State, SelfVt]`, matching
//! `tests/control_flow/list_and_loop_value_threading.rs`'s
//! `{'nil', StateAcc, Self}` byte-for-byte) — and proves the safety net: an
//! extraction that forgets a family `verify()` catches as `UnboundVersion`.
//!
//! Also pins the `Document::Nil` `base` convention BT-3513 added to
//! [`append_family_slots`] for a construct whose own tuple has no element
//! before its one family slot (`value_type_codegen.rs`'s
//! `finish_vt_conditional_branch`, when an arm mutates a family but no
//! outer local).
//!
//! Every test here builds `ThreadedFamilies` and `ThreadedIr` fixtures
//! directly, the same way `threaded_ir/tests/*.rs` pins `render()`/
//! `verify()` shapes without going through a real compile — real-compile
//! coverage for a migrated site lives at that site's own call sites instead
//! (e.g. `value_type_mutation_matrix_test.bt`).

use crate::core_erlang::CoreErlangGenerator;
use crate::core_erlang::control_flow::analysis::ThreadedFamilies;
use crate::core_erlang::control_flow::family_slots::{
    FamilyVersionStep, append_baseline_family_slots, append_family_slots, extract_family_slots,
};
use crate::core_erlang::threaded_ir::{
    FrameId, RenderCtx, ThreadedStmt, ValueRef, VerifyError, VersionPrefix, VersionedVar, render,
    verify,
};
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;

use beamtalk_core::test_helpers::test_support::unit_span as span;

fn state(version: usize) -> VersionedVar {
    VersionedVar::new(VersionPrefix::Bindings, version, FrameId::ROOT)
}

fn self_vt(version: usize) -> VersionedVar {
    VersionedVar::new(VersionPrefix::SelfVt, version, FrameId::ROOT)
}

/// Renders `append_family_slots`/`append_baseline_family_slots`'s output
/// with a throwaway generator's `in_loop_body` set — the context every real
/// `while_loops.rs`/`counted_loops.rs` exit-arm tuple (the two corpus tests
/// this file pins against) renders under, giving `VersionPrefix::Bindings` its
/// `StateAcc` spelling rather than the top-level `State` one.
fn append_in_loop_body(
    base: Document<'static>,
    families: &ThreadedFamilies,
    current: impl Fn(&VersionPrefix) -> VersionedVar,
) -> String {
    let mut generator = CoreErlangGenerator::new("bt@family_slots_append_test");
    generator.in_loop_body = true;
    let ctx = RenderCtx::new(&mut generator);
    append_family_slots(base, families, current, &ctx).to_pretty_string()
}

/// Renders `extract_family_slots`'s produced `Bind`s through the same
/// `render()` production every spliced `Bind` goes through, at the
/// generator's DEFAULT (non-loop-body) context — the context a construct's
/// OWN extraction site runs in today (after the loop/conditional/exception
/// construct has already returned its tuple), so `VersionPrefix::Bindings`
/// renders as plain `State{N}`, not `StateAcc{N}` — matching
/// `conditionals.rs`'s own post-construct `element/N` extraction Binds
/// (`BodyExprKind::ControlFlowWithMutations`).
fn render_extracted(stmts: &[ThreadedStmt]) -> String {
    let mut generator = CoreErlangGenerator::new("bt@family_slots_extract_test");
    let mut ctx = RenderCtx::new(&mut generator);
    render(stmts, &mut ctx).to_pretty_string()
}

// ─── append_family_slots / append_baseline_family_slots ────────────────────

#[test]
fn append_state_only_shape() {
    // ADR 0122's trivial case (`State` already fits — the predicate is
    // always true): a loop with no SelfVt mutation carries only
    // the mandatory scratch-map slot.
    let families = ThreadedFamilies::from_matches(&[VersionPrefix::Bindings]);
    let doc = append_in_loop_body(docvec!["{'nil'"], &families, |prefix| match prefix {
        VersionPrefix::Bindings => state(0),
        other => panic!("unexpected family queried: {other:?}"),
    });
    assert_eq!(doc, "{'nil', StateAcc}");
}

#[test]
fn append_state_and_self_vt_shape() {
    // Matches `tests/control_flow/list_and_loop_value_threading.rs`'s
    // `test_value_type_field_write_in_to_do_threads_self_through_tail_call`
    // exit-arm shape byte-for-byte: `{'nil', StateAcc, Self}`.
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let doc = append_in_loop_body(docvec!["{'nil'"], &families, |prefix| match prefix {
        VersionPrefix::Bindings => state(0),
        VersionPrefix::SelfVt => self_vt(0),
        other => panic!("unexpected family queried: {other:?}"),
    });
    assert_eq!(doc, "{'nil', StateAcc, Self}");
}

#[test]
fn append_empty_families_just_closes_the_base_tuple() {
    let families = ThreadedFamilies::from_matches(&[]);
    let doc = append_in_loop_body(docvec!["{'nil'"], &families, |prefix| {
        panic!("no family should be queried for an empty list, got: {prefix:?}")
    });
    assert_eq!(doc, "{'nil'}");
}

#[test]
fn append_with_nil_base_omits_the_leading_separator_before_the_first_family() {
    // BT-3513: the value-type conditional's per-arm return value when the
    // arm has NO threaded local to open the tuple with — only a `SelfVt`
    // write (`ConditionalWithSelfFieldThreading`). There is no
    // prior tuple element (no `'nil'`, no `Result`, no joined locals list),
    // so `base` is `Document::Nil` and the FIRST family renders with no
    // leading `", "` — a single-element tuple, not `"{, Self1}"`.
    let families = ThreadedFamilies::from_matches(&[VersionPrefix::SelfVt]);
    let mut generator = CoreErlangGenerator::new("bt@family_slots_nil_base_test");
    let ctx = RenderCtx::new(&mut generator);
    let doc = append_family_slots(
        Document::Nil,
        &families,
        |prefix| match prefix {
            VersionPrefix::SelfVt => self_vt(2),
            other => panic!("unexpected family queried: {other:?}"),
        },
        &ctx,
    )
    .to_pretty_string();
    assert_eq!(doc, "{Self2}");
}

#[test]
fn append_with_nil_base_and_two_families_still_separates_the_second() {
    // The `Document::Nil` convention only omits the separator before the
    // VERY FIRST family — a second family (reachable only via
    // `ThreadedFamilies::from_matches`'s general contract, never in practice
    // at the one real `Document::Nil` call site, which carries at most one
    // family) still gets its own leading `", "`.
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let mut generator = CoreErlangGenerator::new("bt@family_slots_nil_base_multi_test");
    let ctx = RenderCtx::new(&mut generator);
    let doc = append_family_slots(
        Document::Nil,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => state(1),
            VersionPrefix::SelfVt => self_vt(2),
            other => panic!("unexpected family queried: {other:?}"),
        },
        &ctx,
    )
    .to_pretty_string();
    assert_eq!(doc, "{State1, Self2}");
}

#[test]
fn append_baseline_family_slots_is_append_family_slots_with_the_baseline_source() {
    // ADR 0122's "non-taken arm" operation: a thin, self-documenting entry
    // point over `append_family_slots`, never a second tuple-building
    // implementation — same families, same base, a different (here:
    // deliberately DIFFERENT-valued, to prove it's really the closure that
    // drives the output, not a hardcoded baseline) version source must
    // produce the exact same shape `append_family_slots` would for that
    // same closure.
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let baseline = |prefix: &VersionPrefix| match prefix {
        VersionPrefix::Bindings => state(0),
        VersionPrefix::SelfVt => self_vt(1),
        other => panic!("unexpected family queried: {other:?}"),
    };
    let mut gen_a = CoreErlangGenerator::new("bt@family_slots_baseline_a");
    let ctx_a = RenderCtx::new(&mut gen_a);
    let via_baseline_op =
        append_baseline_family_slots(docvec!["{'nil'"], &families, baseline, &ctx_a)
            .to_pretty_string();

    let mut gen_b = CoreErlangGenerator::new("bt@family_slots_baseline_b");
    let ctx_b = RenderCtx::new(&mut gen_b);
    let via_append =
        append_family_slots(docvec!["{'nil'"], &families, baseline, &ctx_b).to_pretty_string();

    assert_eq!(via_baseline_op, via_append);
    assert_eq!(via_baseline_op, "{'nil', State, Self1}");
}

#[test]
fn append_and_extract_agree_on_slot_positions_for_both_families_together() {
    // The core invariant the module doc comment advertises ("a construct's
    // append/extract pair can never independently drift on slot order or
    // count"), checked directly rather than only by two separately-pinned
    // shapes that happen to agree: build ONE `ThreadedFamilies` covering
    // both families, append it, then extract from the same `base_arity`,
    // and confirm the `element/N` reads land on exactly the positions
    // `append_family_slots` put each family's value at (2 = StateAcc,
    // 3 = Self, matching `appended`'s own 1-based tuple layout).
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let current = |prefix: &VersionPrefix| match prefix {
        VersionPrefix::Bindings => state(0),
        VersionPrefix::SelfVt => self_vt(0),
        other => panic!("unexpected family queried: {other:?}"),
    };
    let appended = append_in_loop_body(docvec!["{'nil'"], &families, current);
    assert_eq!(appended, "{'nil', StateAcc, Self}");

    let stmts = extract_family_slots(
        "Tuple",
        1,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            VersionPrefix::SelfVt => FamilyVersionStep::new(self_vt(0), self_vt(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    assert_eq!(
        render_extracted(&stmts),
        "let State1 = ( call 'erlang':'element'(2, Tuple) -| ['compiler_generated'] ) in \
         let Self1 = ( call 'erlang':'element'(3, Tuple) -| ['compiler_generated'] ) in "
    );
}

// ─── extract_family_slots ───────────────────────────────────────────────────

#[test]
fn extract_state_only_shape() {
    let families = ThreadedFamilies::from_matches(&[VersionPrefix::Bindings]);
    let stmts = extract_family_slots(
        "Tuple",
        1,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    assert_eq!(
        render_extracted(&stmts),
        "let State1 = ( call 'erlang':'element'(2, Tuple) -| ['compiler_generated'] ) in "
    );
}

#[test]
fn extract_state_and_self_vt_shape() {
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let stmts = extract_family_slots(
        "Tuple",
        1,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            VersionPrefix::SelfVt => FamilyVersionStep::new(self_vt(0), self_vt(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    assert_eq!(
        render_extracted(&stmts),
        "let State1 = ( call 'erlang':'element'(2, Tuple) -| ['compiler_generated'] ) in \
         let Self1 = ( call 'erlang':'element'(3, Tuple) -| ['compiler_generated'] ) in "
    );
}

#[test]
fn extract_family_slots_honors_a_nonzero_base_arity() {
    // Every shape above pins `base_arity: 1` (a bare `{'nil', ...}`
    // loop-exit tuple). A conditional's own `{Value, StateAcc, ...}` base
    // (`finish_vt_conditional_branch`'s two already-filled slots) needs the
    // family slots to start one position later — `base_arity: 2` — so this
    // pins the general `base_arity + i + 1` formula, not just the `1` case
    // every other test in this file happens to share.
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let stmts = extract_family_slots(
        "Tuple",
        2,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            VersionPrefix::SelfVt => FamilyVersionStep::new(self_vt(0), self_vt(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    assert_eq!(
        render_extracted(&stmts),
        "let State1 = ( call 'erlang':'element'(3, Tuple) -| ['compiler_generated'] ) in \
         let Self1 = ( call 'erlang':'element'(4, Tuple) -| ['compiler_generated'] ) in "
    );
}

#[test]
fn extract_family_slots_orders_state_first_whatever_the_input_order() {
    // ADR 0122 Decision 2: `State` is extracted before `SelfVt` whatever order
    // the eligible set arrives in (`threaded_ir::FAMILY_SLOT_ORDER`).
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::SelfVt, VersionPrefix::Bindings]);
    let stmts = extract_family_slots(
        "Tuple",
        1,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            VersionPrefix::SelfVt => FamilyVersionStep::new(self_vt(0), self_vt(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    assert_eq!(
        render_extracted(&stmts),
        "let State1 = ( call 'erlang':'element'(2, Tuple) -| ['compiler_generated'] ) in \
         let Self1 = ( call 'erlang':'element'(3, Tuple) -| ['compiler_generated'] ) in "
    );
}

#[test]
fn extract_family_slots_produces_binds_that_verify_cleanly_when_every_target_is_consumed() {
    let families =
        ThreadedFamilies::from_matches(&[VersionPrefix::Bindings, VersionPrefix::SelfVt]);
    let mut ir = extract_family_slots(
        "Tuple",
        1,
        &families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            VersionPrefix::SelfVt => FamilyVersionStep::new(self_vt(0), self_vt(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    ir.push(ThreadedStmt::Return(
        ValueRef::Var("Result".to_string()),
        state(1),
        span(),
    ));
    assert_eq!(verify(&ir), Vec::new());
}

#[test]
fn extract_family_slots_omitting_a_family_fails_verify_with_unbound_version() {
    // The safety net BT-3511's acceptance criteria names: a caller that
    // builds its `families` list wrong (here: forgets `SelfVt`, exactly
    // BT-3506's "sixth gap" mistake — ADR 0122 §"Why the gaps keep
    // happening") never produces a `SelfVt` `Bind` at all, so any later
    // statement that reads the version the (correct) `append_family_slots`
    // side of the SAME construct claimed to produce is an `UnboundVersion`
    // `verify()` catches — never a silent dropped mutation.
    let extraction_families = ThreadedFamilies::from_matches(&[VersionPrefix::Bindings]); // BUG: omits SelfVt
    let mut ir = extract_family_slots(
        "Tuple",
        1,
        &extraction_families,
        |prefix| match prefix {
            VersionPrefix::Bindings => FamilyVersionStep::new(state(0), state(1)),
            other => panic!("unexpected family queried: {other:?}"),
        },
        span(),
    );
    // The construct's OWN `append_family_slots` call (elsewhere) claimed a
    // `[State, SelfVt]` result tuple, so the code that follows reads
    // `Self1` as if it were live — but nothing here ever bound it.
    ir.push(ThreadedStmt::Return(
        ValueRef::Var("Result".to_string()),
        self_vt(1),
        span(),
    ));
    let errors = verify(&ir);
    assert_eq!(
        errors,
        vec![VerifyError::UnboundVersion {
            var: self_vt(1),
            at: span(),
        }],
        "an extraction that omits a family the construct actually threads \
         must fail verify() with UnboundVersion, got: {errors:?}"
    );
}
