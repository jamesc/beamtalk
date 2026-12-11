// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4121 (ADR 0137): a guarded operator's slow path in a loop that holds
//! no whole `State` runs against the live cell. The loop brackets around it
//! (a store before the loop, a reload woven into its exit) while keeping its
//! direct/tuple-accumulator parameters; anything left unbracketed reports
//! [`VerifyError::UnbracketedGuardedOperator`], never silently.

use super::codegen;
use super::synced_call::{
    GuardedOpCheckout, GuardedOpLoopMarker, GuardedOpNeed, StaleStateUseKind, ThreadedStateUse,
};
use super::threaded_ir::{StaleReadDefect, StateReadSite, UserCodeRegion};
use crate::core_erlang::CoreErlangGenerator;
use crate::core_erlang::fault::{self, Fault};
use beamtalk_core::source_analysis::Span;

fn count(out: &str, pat: &str) -> usize {
    out.matches(pat).count()
}

/// How many bracketed calls `out` holds (each stores through `store/1`).
fn brackets(out: &str) -> usize {
    count(out, "let _Synced")
}

/// The panic message of compiling `src` (a verifier finding is a
/// debug-build panic), or `None` when it compiles.
fn enforce_report(src: &str) -> Option<String> {
    match std::panic::catch_unwind(|| codegen(src)) {
        Ok(_) => None,
        Err(payload) => Some(
            payload
                .downcast_ref::<String>()
                .cloned()
                .or_else(|| {
                    payload
                        .downcast_ref::<&str>()
                        .map(std::string::ToString::to_string)
                })
                .unwrap_or_else(|| "<non-string panic>".to_string()),
        ),
    }
}

fn takes(out: &str) -> usize {
    count(out, "'take'")
}

const ACTOR_PREAMBLE: &str = "Actor subclass: Probe\n  state: n = 0\n\n";

/// BT-4194: the `[...] value` block in a `do:` body is lowered over a scratch
/// map seeded fresh from the loop's locals; a bracket on its guarded operator
/// stored that scratch map into the cell, so the enclosing loop's reload read
/// it back as the `State` and the nest answered stale values. Inside a loop
/// that holds no whole `State` the operator is covered by the loop's bracket
/// instead.
fn loop_nest_value_block(iter: &str) -> String {
    format!(
        "{ACTOR_PREAMBLE}  run: c =>\n    t := 0.\n    m := 0.\n    [m < 2] whileTrue: [m := m + 1. #(1, 2) {iter} [:z | u := 0. [u := u + 1] value. t := u]].\n    t\n"
    )
}

#[test]
fn value_block_over_scratch_in_stateless_loop_does_not_bracket_its_scratch() {
    let src = loop_nest_value_block("do:");
    // Verifier-clean (`SyncedCallOnPrivateScratch` would panic here).
    assert_eq!(enforce_report(&src), None);
    let out = codegen(&src);
    let seeded = out.find("_SeededState").expect("seeded scratch map");
    let region_end = out[seeded..].find("_FoldResult").expect("fold result");
    assert!(
        !out[seeded..seeded + region_end].contains("'store'"),
        "scratch map stored into the cell:\n{out}"
    );
}

#[test]
fn collect_twin_of_value_block_over_scratch_is_verifier_clean() {
    assert_eq!(enforce_report(&loop_nest_value_block("collect:")), None);
}

#[test]
fn numeric_loop_keeps_direct_params() {
    // Gate 3 pin (BT-4121): an arithmetic loop over untyped locals keeps
    // its direct parameters — it is bracketed around the loop, never
    // threaded through it.
    let out = codegen(&format!(
        "{ACTOR_PREAMBLE}  sum: items =>\n    acc := 0.\n    items do: [:m | acc := acc + 1].\n    acc\n"
    ));
    assert_eq!(takes(&out), 1, "takes:\n{out}");
    assert!(
        out.contains(", Acc@, ") && !out.contains("{Acc@}"),
        "bare-accumulator seed kept (no tuple, no map threading):\n{out}"
    );
    assert_eq!(brackets(&out), 0, "no per-operator bracket:\n{out}");
}

#[test]
fn early_return_in_loop_lowers_in_cell_mode() {
    // BT-5981: a `^` in a loop body no longer opts out of cell mode, so the
    // method lowers in cell mode (the `_EntryStore` entry) and the `^` answers the cell
    // as it stands (a field write made before it survives).
    for body in [
        "run: xs =>\n    xs do: [:m | self.n := m. ^ m]\n    self.n\n",
        "run: xs =>\n    acc := 0.\n    xs do: [:m | acc := acc + m. ^ acc]\n    acc\n",
        // A `^` in the loop's condition (receiver) block.
        "run: n =>\n    i := 0.\n    [self.n := i. i == 3 ifTrue: [^ i]. i < n] whileTrue: [i := i + 1]\n    self.n\n",
    ] {
        let src = format!("{ACTOR_PREAMBLE}  {body}");
        let out = codegen(&src);
        assert!(
            out.contains("_EntryStore"),
            "the method lowers in cell mode:\n{out}"
        );
        assert!(out.contains("'$bt_nlr'"), "nlr throw:\n{out}");
        // The throw carries the live cell (a closure's `view(Self, Capture)`,
        // or the cell read in place at the method root) and the catch commits
        // it, so a write made before the `^` survives.
        assert!(
            out.contains("'beamtalk_actor_state':'view'(Self")
                || out.contains("'element'(2, call 'erlang':'get'('$bt_actor_state'))})"),
            "throw carries the live cell:\n{out}"
        );
        assert!(
            out.contains("'beamtalk_actor_state':'commit'(Self"),
            "catch commits the cell:\n{out}"
        );
        assert_eq!(enforce_report(&src), None);
    }
}

// ─── Marker decision table (unit) ────────────────────────────────────────────

fn op_marker(will_bracket: bool, need: bool) -> GuardedOpLoopMarker {
    GuardedOpLoopMarker {
        will_bracket,
        need: need.then(|| GuardedOpNeed {
            selector: "+".to_string(),
            at: Span::new(0, 1),
        }),
        entry_state: "State".to_string(),
        state_uses: Vec::new(),
    }
}

#[test]
fn take_reads_when_any_enclosing_loop_brackets() {
    // `guarded_op_take_reads` is any-over-the-stack, not innermost-only: a
    // bracketing loop's slow paths write the cell during the iteration, so
    // every read in the iteration must be live — including reads in a
    // nested loop with no guarded operator of its own. The take-reads
    // decision is the emitter's prediction; its backstop is the checkout
    // (BT-4180): a read that did not take the cell inside a loop whose
    // checkout bracketed reports `StaleReadInBracketedLoop`
    // (`stale_read_fires_for_every_read_site_in_the_corpus`).
    let mut generator = CoreErlangGenerator::new("test");
    generator.loop_mode.in_direct_params_loop = true;
    generator
        .synced
        .guarded_op_loops
        .borrow_mut()
        .push(op_marker(true, false));
    generator
        .synced
        .guarded_op_loops
        .borrow_mut()
        .push(op_marker(false, false));
    assert!(generator.guarded_op_take_reads());
    generator.synced.guarded_op_loops.borrow_mut().clear();
    generator
        .synced
        .guarded_op_loops
        .borrow_mut()
        .push(op_marker(false, false));
    assert!(!generator.guarded_op_take_reads());
}

#[test]
fn checkout_brackets_when_flagged() {
    let mut generator = CoreErlangGenerator::new("test");
    let out = generator.checkout_guarded_op_loop(op_marker(true, true), false, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Bracket);
    assert!(generator.synced.guarded_op_gaps.is_empty());
}

#[test]
fn checkout_rests_without_operators() {
    let mut generator = CoreErlangGenerator::new("test");
    let out = generator.checkout_guarded_op_loop(op_marker(false, false), false, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Nothing);
    assert!(generator.synced.guarded_op_gaps.is_empty());
}

#[test]
fn checkout_walk_miss_reports_loud() {
    // An operator fired that the push-time walk missed: field reads already
    // lowered against the entry `State` cannot be covered after the fact.
    let mut generator = CoreErlangGenerator::new("test");
    let out = generator.checkout_guarded_op_loop(op_marker(false, true), false, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Nothing);
    assert_eq!(generator.synced.guarded_op_gaps.len(), 1);
    assert_eq!(generator.synced.guarded_op_gaps[0].selector, "+");
}

#[test]
fn checkout_hybrid_reports_loud() {
    // A hybrid loop cannot bracket (its parameters advance past the entry
    // `State`); the mode selection routes these to `StateAcc`, so reaching
    // here means it missed.
    let mut generator = CoreErlangGenerator::new("test");
    let out = generator.checkout_guarded_op_loop(op_marker(true, true), true, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Nothing);
    assert_eq!(generator.synced.guarded_op_gaps.len(), 1);
}

#[test]
fn checkout_nested_propagates_to_outer_marker() {
    // Nested in another stateless loop's fun: no `State` to store, so the
    // need hands outward while this loop still seeds its exit from the cell.
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_guarded_op_loop(
        &beamtalk_core::ast::Block::new(vec![], vec![], Span::new(0, 0)),
        None,
    );
    generator.loop_mode.in_direct_params_loop = true;
    let out = generator.checkout_guarded_op_loop(op_marker(true, true), false, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Bracket);
    assert!(generator.synced.guarded_op_gaps.is_empty());
    let outer = generator.pop_guarded_op_loop();
    assert!(outer.need.is_some());
}

#[test]
fn checkout_nested_without_outer_marker_reports_loud() {
    let mut generator = CoreErlangGenerator::new("test");
    generator.loop_mode.in_direct_params_loop = true;
    let out = generator.checkout_guarded_op_loop(op_marker(true, true), false, Span::new(0, 1));
    assert_eq!(out, GuardedOpCheckout::Nothing);
    assert_eq!(generator.synced.guarded_op_gaps.len(), 1);
}

#[test]
fn note_without_marker_is_loud_unless_windowed() {
    let mut generator = CoreErlangGenerator::new("test");
    generator.note_stateless_guarded_op("+".to_string(), Span::new(0, 1));
    assert_eq!(generator.synced.guarded_op_gaps.len(), 1);
    // Inside a bracket window an outer send-wrap covers the operator.
    generator.synced.window_depth = 1;
    generator.note_stateless_guarded_op("+".to_string(), Span::new(2, 3));
    assert_eq!(generator.synced.guarded_op_gaps.len(), 1);
}

#[test]
fn gaps_finish_as_their_own_variant() {
    // The new rule reports `UnbracketedGuardedOperator`, separately from
    // `UnbracketedUserCodeSend` (kept cleanly separable for BT-4122).
    let result = std::panic::catch_unwind(|| {
        let mut generator = CoreErlangGenerator::new("test");
        generator.note_stateless_guarded_op("+".to_string(), Span::new(0, 1));
        generator.finish_synced_calls(Span::new(0, 1));
    });
    let payload = result.expect_err("finish should report the gap");
    let report = payload
        .downcast_ref::<String>()
        .cloned()
        .or_else(|| {
            payload
                .downcast_ref::<&str>()
                .map(std::string::ToString::to_string)
        })
        .unwrap_or_default();
    assert!(
        report.contains("UnbracketedGuardedOperator"),
        "own variant reported:\n{report}"
    );
    assert!(
        !report.contains("UnbracketedUserCodeSend"),
        "not folded into the send rule:\n{report}"
    );
}

/// BT-4179: the stateless loop shapes that bracket guarded operators, each
/// holding an `on:do:` in its body — directly, or nested in an inner
/// direct-params loop (which hands its need to the bracketing outer loop).
/// `{op}` is the protected block's body and `{h}` the handler block.
const ON_DO_LOOPS: [&str; 6] = [
    "i := 0. [i < 3] whileTrue: [acc := acc + x. [{op}] on: Error do: {h}. i := i + 1]",
    "1 to: 3 do: [:i | acc := acc + x. [{op}] on: Error do: {h}]",
    "3 timesRepeat: [acc := acc + x. [{op}] on: Error do: {h}]",
    "1 to: 3 do: [:i | acc := acc + x. 1 to: 2 do: [:j | k := j. [{op}] on: Error do: {h}]]",
    "i := 0. [i < 3] whileTrue: [acc := acc + x. 2 timesRepeat: [k := k. [{op}] on: Error do: {h}]. i := i + 1]",
    "3 timesRepeat: [acc := acc + x. i := 0. [i < 2] whileTrue: [[{op}] on: Error do: {h}. i := i + 1]]",
];

/// The protected bodies and handlers the corpus crosses with each loop. None
/// sends a message that runs user code: one would make the loop thread `State`
/// (a `StateAcc` loop, where the pre-region `State` is current) instead of
/// staying stateless and bracketing. A protected body or handler that writes
/// a local keeps the loop stateless too.
const ON_DO_PROTECTED: [&str; 4] = ["x - x", "x + x. x - x", "x - x. 0", "k := x - x"];
const ON_DO_HANDLERS: [&str; 4] = ["[:e | nil]", "[nil]", "[:e | e]", "[:e | k := 1]"];

const ON_DO_PREAMBLE: &str = "Actor subclass: Probe\n  state: n = 0\n  state: m = 0\n\n";

fn on_do_loop_src(shape: &str, op: &str, handler: &str) -> String {
    let body = shape.replace("{op}", op).replace("{h}", handler);
    format!("{ON_DO_PREAMBLE}  run: x =>\n    acc := 0.\n    k := 0.\n    {body}.\n    acc + k\n")
}

/// BT-4179: hybrid loops (a field written in the body is held in a fun
/// parameter) holding an `on:do:`, at method level and nested in a loop that
/// brackets guarded operators. A hybrid body holds no guarded operator, no
/// self-send and no send that may run user code (each routes the loop to
/// `StateAcc`), so its `on:do:` cannot run user code that would read the cell,
/// and it never sits under a marker that brackets: no loop that brackets
/// (direct-params, tuple-accumulator) admits a field write in its body. Its
/// boundary stores the threaded `State` (`PreState`).
const ON_DO_HYBRID_LOOPS: [&str; 6] = [
    // Field write.
    "1 to: 2 do: [:j | k := j. self.n := j. [{op}] on: Error do: {h}]",
    // Field read (a read-only field parameter) and write.
    "1 to: 2 do: [:j | k := j. self.n := self.m. [{op}] on: Error do: {h}]",
    "[true] whileTrue: [k := nil. self.n := k. [{op}] on: Error do: {h}]",
    // Nested in a bracketing loop.
    "1 to: 3 do: [:i | acc := acc + x. 1 to: 2 do: [:j | k := j. self.n := j. [{op}] on: Error do: {h}]]",
    "1 to: 3 do: [:i | acc := acc + x. 1 to: 2 do: [:j | k := j. self.n := self.m. [{op}] on: Error do: {h}]]",
    "i := 0. [i < 3] whileTrue: [acc := acc + x. 2 timesRepeat: [k := nil. self.n := k. [{op}] on: Error do: {h}]. i := i + 1]",
];

/// Protected bodies and handlers that keep a hybrid loop hybrid: no operator,
/// no send that may run user code.
const ON_DO_HYBRID_PROTECTED: [&str; 2] = ["0 error: \"boom\"", "0"];
const ON_DO_HYBRID_HANDLERS: [&str; 3] = ["[:e | nil]", "[nil]", "[:e | e]"];

/// Every `on:do:` cell-boundary entry in `out`: the `let` that snapshots the
/// cell or stores the pre-region `State`, rendered immediately before the
/// boundary's `try` (ADR 0137 §5).
fn on_do_entries(out: &str) -> Vec<&str> {
    let entry = regex::Regex::new(
        r"let [^ ]+ = call 'beamtalk_actor_state':'(snapshot|store)'\([^)]*\) in try ",
    )
    .expect("valid regex");
    entry.find_iter(out).map(|m| m.as_str()).collect()
}

#[test]
fn on_do_in_bracketed_loop_snapshots_the_live_cell() {
    // BT-4179: in a stateless loop that brackets guarded operators the
    // loop-entry `State` is stale for the slow paths' cell writes. The
    // `on:do:` boundary snapshots the live cell on entry to the protected
    // block and restores that snapshot on catch — it never stores the
    // loop-entry `State` (which dropped every earlier slow-path write).
    for shape in ON_DO_LOOPS {
        let src = on_do_loop_src(shape, "x - x", "[:e | nil]");
        let out = codegen(&src);
        let entries = on_do_entries(&out);
        assert_eq!(entries.len(), 1, "one on:do: boundary in {shape}:\n{out}");
        assert!(
            entries[0].contains("CellSnap = call 'beamtalk_actor_state':'snapshot'()"),
            "entry snapshots the live cell in {shape}:\n{}",
            entries[0]
        );
        assert!(
            !entries[0].contains("'store'("),
            "entry stores no threaded State in {shape}:\n{}",
            entries[0]
        );
        assert!(
            out.contains("do call 'beamtalk_actor_state':'restore'(Self, _ExClass"),
            "catch restores the entry snapshot in {shape}:\n{out}"
        );
    }
}

#[test]
fn on_do_in_bracketed_loops_corpus_is_verifier_clean() {
    // BT-4179: the generated corpus (every bracketing loop shape × protected
    // body × handler) compiles with no verifier finding, and every boundary
    // snapshots the cell.
    for shape in ON_DO_LOOPS {
        for op in ON_DO_PROTECTED {
            for handler in ON_DO_HANDLERS {
                let src = on_do_loop_src(shape, op, handler);
                assert_eq!(enforce_report(&src), None, "{src}");
                let out = codegen(&src);
                let entries = on_do_entries(&out);
                assert!(!entries.is_empty(), "{src}\n{out}");
                for entry in entries {
                    assert!(entry.contains("CellSnap"), "{src}\n{entry}");
                }
            }
        }
    }
}

/// Compiles each of `srcs` under [`Fault::StaleStateInBracketedLoop`],
/// answering each source with its verifier report.
fn faulted_reports(srcs: Vec<String>) -> Vec<(String, Option<String>)> {
    fault::set(Fault::StaleStateInBracketedLoop, true);
    let reports = srcs
        .into_iter()
        .map(|src| {
            let report = enforce_report(&src);
            (src, report)
        })
        .collect();
    fault::set(Fault::StaleStateInBracketedLoop, false);
    reports
}

#[test]
fn on_do_in_hybrid_loops_corpus_keeps_the_pre_state_boundary() {
    // BT-4179 review: a hybrid loop holds the fields it writes in fun
    // parameters, not the cell. Every shape here reaches hybrid mode (a
    // `Field` parameter), compiles verifier-clean — under the pre-fix gate
    // too, since no enclosing loop brackets — and stores the threaded `State`.
    let mut srcs = Vec::new();
    for shape in ON_DO_HYBRID_LOOPS {
        for op in ON_DO_HYBRID_PROTECTED {
            for handler in ON_DO_HYBRID_HANDLERS {
                let src = on_do_loop_src(shape, op, handler);
                assert_eq!(enforce_report(&src), None, "{src}");
                let out = codegen(&src);
                assert!(out.contains("Field"), "hybrid loop reached:\n{src}\n{out}");
                let entries = on_do_entries(&out);
                assert_eq!(entries.len(), 1, "{src}\n{out}");
                assert!(
                    entries[0].contains("'store'(State"),
                    "{src}\n{}",
                    entries[0]
                );
                srcs.push(src);
            }
        }
    }
    for (src, report) in faulted_reports(srcs) {
        assert_eq!(report, None, "no bracket overtakes the State:\n{src}");
    }
}

/// BT-3913: a field assignment in a conditional arm whose RHS is a
/// local-threading producer (`self.n := #(1, 2) do: ...`) threads the RHS
/// ahead and puts the unwrapped value — the pre-fix arm lowering compiled
/// the RHS in place, dropped the write, and tripped
/// `ProducerSiteNotThreaded`. Verifier-clean; the 733-shape oracle pins the
/// answer (`actor` `arm` `field` cells, all but `value`).
#[test]
fn arm_field_assignment_with_producer_rhs_threads_ahead() {
    let src = format!(
        "{ACTOR_PREAMBLE}  run: c =>\n    t := 0\n    c ifTrue: [self.n := #(1, 2) do: [:e | t := t + e]]\n    t\n"
    );
    assert_eq!(enforce_report(&src), None, "{src}");
    let out = codegen(&src);
    assert!(
        out.contains("'n'"),
        "the arm puts the field it assigns:\n{src}\n{out}"
    );
}

#[test]
fn checkout_reports_only_uses_of_its_entry_state() {
    // A bracketing checkout reports a use of its own entry `State`, and
    // ignores one of a `State` bound inside the loop (from the cell).
    let use_of = |var: &str, kind| ThreadedStateUse {
        kind,
        var: var.to_string(),
        at: Span::new(3, 4),
    };
    let mut generator = CoreErlangGenerator::new("test");
    let mut marker = op_marker(true, true);
    marker.state_uses = vec![
        use_of("State", StaleStateUseKind::OnDoStore),
        use_of("StateAcc", StaleStateUseKind::OnDoStore),
        use_of("State", StaleStateUseKind::StateAccSeed),
    ];
    assert_eq!(
        generator.checkout_guarded_op_loop(marker, false, Span::new(0, 1)),
        GuardedOpCheckout::Bracket
    );
    let kinds: Vec<StaleStateUseKind> = generator
        .synced
        .stale_state_gaps
        .iter()
        .map(|(kind, _)| *kind)
        .collect();
    assert_eq!(
        kinds,
        vec![
            StaleStateUseKind::OnDoStore,
            StaleStateUseKind::StateAccSeed
        ]
    );
}

#[test]
fn checkout_hands_state_uses_to_the_enclosing_marker() {
    // A loop that does not bracket passes its uses outward; the enclosing
    // loop's bracket reports them, and with no bracket anywhere they are
    // dropped.
    let state_use = ThreadedStateUse {
        kind: StaleStateUseKind::OnDoStore,
        var: "State".to_string(),
        at: Span::new(3, 4),
    };
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .synced
        .guarded_op_loops
        .borrow_mut()
        .push(op_marker(true, true));
    let mut inner = op_marker(false, false);
    inner.state_uses.push(state_use.clone());
    assert_eq!(
        generator.checkout_guarded_op_loop(inner, false, Span::new(0, 1)),
        GuardedOpCheckout::Nothing
    );
    assert!(generator.synced.stale_state_gaps.is_empty());
    let outer = generator.pop_guarded_op_loop();
    assert_eq!(outer.state_uses, vec![state_use.clone()]);
    assert_eq!(
        generator.checkout_guarded_op_loop(outer, false, Span::new(0, 1)),
        GuardedOpCheckout::Bracket
    );
    assert_eq!(generator.synced.stale_state_gaps.len(), 1);
    assert_eq!(generator.synced.stale_state_gaps[0].1.at, state_use.at);

    let mut generator = CoreErlangGenerator::new("test");
    let mut lone = op_marker(false, false);
    lone.state_uses.push(state_use);
    generator.checkout_guarded_op_loop(lone, false, Span::new(0, 1));
    assert!(generator.synced.stale_state_gaps.is_empty());
}

// ─── BT-4180: actor-state reads in a bracketed region ────────────────────────

/// Stateless loops that bracket guarded operators, each holding a read
/// payload (`{p}`) after the operator: flat folds, letrec loops and nested
/// loops with no operator of their own.
const BRACKETED_READ_LOOPS: [&str; 8] = [
    "xs do: [:e | acc := acc + e. {p}]",
    "xs collect: [:e | acc := acc + e. {p}]",
    "xs inject: 0 into: [:a :e | acc := acc + e. {p}. a]",
    "i := 0. [i < 3] whileTrue: [acc := acc + x. i := i + 1. {p}]",
    "1 to: 3 do: [:i | acc := acc + x. {p}]",
    "xs do: [:e | xs do: [:f | acc := acc + f. {p}]]",
    "3 timesRepeat: [acc := acc + x. i := 0. [i < 2] whileTrue: [i := i + 1. {p}]]",
    // The condition closure of a bracketing loop.
    "i := 0. [{p}. i < x] whileTrue: [i := i + 1]",
];

/// Read payloads, one per read site the choke point covers: `self.x`, a bare
/// field name, an `on:do:` and a conditional reading a field, an actor
/// closure's creation-time capture and a `^`'s carried state. None writes a
/// local inside a nested construct (that routes a fold to `StateAcc`, a
/// whole `State` bracketed per operator, with no region to check).
const BRACKETED_READ_PAYLOADS: [&str; 6] = [
    "k := self.n",
    "k := n",
    "[self.n] on: Error do: [:z | self.n]",
    "(x == 0) ifTrue: [self.n] ifFalse: [0]",
    "k := [:q | self.n]",
    "^ self.n",
];

fn bracketed_read_src(shape: &str, payload: &str) -> String {
    let body = shape.replace("{p}", payload);
    format!(
        "{ACTOR_PREAMBLE}  run: x over: xs =>\n    acc := 0.\n    k := 0.\n    {body}.\n    acc + k\n"
    )
}

fn bracketed_read_srcs() -> Vec<String> {
    BRACKETED_READ_LOOPS
        .iter()
        .flat_map(|shape| {
            BRACKETED_READ_PAYLOADS
                .iter()
                // A fold body holding an `on:do:` or a conditional threads
                // `StateAcc` (a whole `State`, bracketed per operator): no
                // region to check.
                .filter(move |payload| {
                    !(shape.starts_with("xs ")
                        && (payload.contains("on:") || payload.contains("ifTrue:")))
                })
                .map(move |payload| bracketed_read_src(shape, payload))
        })
        .collect()
}

/// Compiles each of `srcs` under [`Fault::EntryStateReads`], answering each
/// source with its verifier report.
fn entry_state_read_reports(srcs: Vec<String>) -> Vec<(String, Option<String>)> {
    fault::set(Fault::EntryStateReads, true);
    let reports = srcs
        .into_iter()
        .map(|src| {
            let report = enforce_report(&src);
            (src, report)
        })
        .collect();
    fault::set(Fault::EntryStateReads, false);
    reports
}

#[test]
fn reads_in_bracketed_loops_corpus_is_verifier_clean() {
    // BT-4180: every read site in every bracketing loop shape takes the
    // cell, so the checkout finds nothing to report.
    let reported: Vec<String> = bracketed_read_srcs()
        .into_iter()
        .filter_map(|src| enforce_report(&src).map(|r| format!("{src}\n{r}")))
        .collect();
    assert!(reported.is_empty(), "{}", reported.join("\n---\n"));
}

/// Whether `out` reads the actor state from the cell for a payload: a field
/// read over `take()` or an actor closure capturing it. A program without one
/// has no bracketed region around its payload (the mode selection threaded a
/// whole `State` instead), so the fault changes nothing in it.
fn reads_from_the_cell(out: &str) -> bool {
    out.contains("'n', call 'beamtalk_actor_state':'take'()")
        || out.contains("= call 'beamtalk_actor_state':'take'() in fun")
}

#[test]
fn stale_read_fires_for_every_read_site_in_the_corpus() {
    // BT-4180: under the fault every program of the corpus whose payload
    // reads the cell reports, so each read site (and each loop shape, nested
    // ones included) routes through the recording choke point. Every shape
    // and every payload is reached at least once.
    let in_region: Vec<String> = bracketed_read_srcs()
        .into_iter()
        .filter(|src| reads_from_the_cell(&codegen(src)))
        .collect();
    for shape in BRACKETED_READ_LOOPS {
        let head = shape.split("{p}").next().unwrap_or(shape);
        assert!(
            in_region.iter().any(|src| src.contains(head)),
            "shape reaches a bracketed region: {shape}"
        );
    }
    for payload in BRACKETED_READ_PAYLOADS {
        assert!(
            in_region.iter().any(|src| src.contains(payload)),
            "payload reaches a bracketed region: {payload}"
        );
    }
    let silent: Vec<String> = entry_state_read_reports(in_region)
        .into_iter()
        .filter(|(_, report)| {
            !report
                .as_deref()
                .is_some_and(|r| r.contains("StaleReadInBracketedLoop"))
        })
        .map(|(src, report)| format!("{src}\n{report:?}"))
        .collect();
    assert!(
        silent.is_empty(),
        "faulted compiles should report StaleReadInBracketedLoop:\n{}",
        silent.join("\n---\n")
    );
}

#[test]
fn closure_created_in_bracketed_loop_captures_the_cell() {
    // BT-4180: an actor closure created inside a bracketed loop captures the
    // cell at creation (its away-from-home reads see the slow paths' writes
    // of earlier iterations), never the loop-entry `State`.
    let src = format!(
        "{ACTOR_PREAMBLE}  run: xs =>\n    acc := 0.\n    xs collect: [:m | acc := acc + m. [self.n]]\n"
    );
    let out = codegen(&src);
    assert!(
        out.contains("ASCapture") && out.contains("= call 'beamtalk_actor_state':'take'() in fun"),
        "closure capture bound from the cell:\n{out}"
    );
    assert!(
        !out.contains("'n', State)"),
        "no capture of the loop-entry State:\n{out}"
    );
    assert_eq!(enforce_report(&src), None);
}

#[test]
fn checkout_reports_every_read_use_under_a_bracket() {
    // A read that did not take the cell is stale under a bracket whatever
    // variable it read; without a bracket it is handed outward (and dropped
    // with no marker left).
    let read = |var: &str, defect| ThreadedStateUse {
        kind: StaleStateUseKind::Read {
            site: StateReadSite::FieldRead,
            defect,
            region: UserCodeRegion::FoldBody,
        },
        var: var.to_string(),
        at: Span::new(3, 4),
    };
    let mut generator = CoreErlangGenerator::new("test");
    let mut marker = op_marker(true, true);
    marker.state_uses = vec![
        read("State", StaleReadDefect::ThreadedState),
        read("StateAcc", StaleReadDefect::ThreadedState),
        read("FieldN", StaleReadDefect::PreExtractedParam),
    ];
    assert_eq!(
        generator.checkout_guarded_op_loop(marker, false, Span::new(0, 1)),
        GuardedOpCheckout::Bracket
    );
    assert_eq!(generator.synced.stale_state_gaps.len(), 3);

    let mut generator = CoreErlangGenerator::new("test");
    let mut marker = op_marker(false, false);
    marker.state_uses = vec![read("State", StaleReadDefect::ThreadedState)];
    assert_eq!(
        generator.checkout_guarded_op_loop(marker, false, Span::new(0, 1)),
        GuardedOpCheckout::Nothing
    );
    assert!(generator.synced.stale_state_gaps.is_empty());
}

#[test]
fn stale_reads_finish_as_their_own_variant() {
    let mut generator = CoreErlangGenerator::new("test");
    let mut marker = op_marker(true, true);
    marker.state_uses = vec![ThreadedStateUse {
        kind: StaleStateUseKind::Read {
            site: StateReadSite::ClosureCapture,
            defect: StaleReadDefect::ThreadedState,
            region: UserCodeRegion::LetrecLoop,
        },
        var: "State".to_string(),
        at: Span::new(3, 4),
    }];
    generator.checkout_guarded_op_loop(marker, false, Span::new(0, 1));
    let payload = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        generator.finish_synced_calls(Span::new(0, 10));
    }))
    .expect_err("a stale read is a verifier finding");
    let report = payload
        .downcast_ref::<String>()
        .cloned()
        .or_else(|| {
            payload
                .downcast_ref::<&str>()
                .map(std::string::ToString::to_string)
        })
        .unwrap_or_default();
    assert!(
        report.contains("StaleReadInBracketedLoop")
            && report.contains("ClosureCapture")
            && report.contains("LetrecLoop"),
        "{report}"
    );
}

/// BT-4255: every loop shape that can drop its `State` (direct params or a
/// tuple accumulator), carrying the local `acc` with and without a guarded
/// operator. `INNER` is spliced into its body.
const STATELESS_OUTER_LOOPS: &[&str] = &[
    "1 to: 3 do: [:i | acc := acc + x. INNER]",
    "1 to: 3 do: [:i | acc := i. INNER]",
    "1 to: 5 by: 2 do: [:i | acc := acc + x. INNER]",
    "3 timesRepeat: [acc := acc + x. INNER]",
    "[acc < 3] whileTrue: [acc := acc + x. INNER]",
    "[acc > 3] whileFalse: [acc := acc + x. INNER]",
    "xs do: [:e | acc := acc + e. INNER]",
    "xs collect: [:e | acc := acc + e. INNER]",
    "xs select: [:e | acc := acc + e. INNER. true]",
    "xs inject: 0 into: [:a :e | acc := acc + e. INNER. a]",
    // A body that also writes a field (a hybrid candidate).
    "1 to: 3 do: [:i | self.n := i. acc := acc + i. INNER]",
    // The inner call in a conditional arm of the outer body.
    "1 to: 3 do: [:i | acc := acc + x. (x == 0) ifTrue: [INNER]]",
];

/// BT-4255: a loop or evaluated literal block that carries nothing, so it
/// lowers to a runtime call with its blocks as closures. `BODY` is spliced in.
const NON_CARRIED_INNER: &[&str] = &[
    "1 to: 2 do: [:j | BODY]",
    "1 to: 4 by: 2 do: [:j | BODY]",
    "2 timesRepeat: [BODY]",
    "[:j | BODY] value: 1",
    "[BODY] value",
    "#(1, 2) do: [:j | BODY]",
    "[x > 5] whileTrue: [BODY]",
    // An evaluated block whose value is bound (a producer site).
    "u := [BODY] value",
];

/// BT-4255: inner bodies that touch the actor's state (a field read, a
/// guarded operator's slow path, a conditional, an `on:do:`, a `^`).
const STATE_TOUCHING_BODIES: &[&str] = &[
    "self.n",
    "x + x",
    "(x == 0) ifTrue: [self.n] ifFalse: [0]",
    "[self.n] on: Error do: [:z | self.n]",
    "^ self.n",
];

#[test]
fn non_carried_loop_nested_in_a_stateless_loop_is_bracketed() {
    // BT-4255: a loop or evaluated block carrying no local, nested in a loop
    // that could drop its `State`, lowers to a runtime call codegen
    // brackets. Loop mode selection asks codegen's own classifier
    // (`expr_holds_bracketed_call`), so the outer loop keeps a `State` to
    // bracket it with, and every nesting compiles verifier-clean (before the
    // fix each one was an `UnbracketedUserCodeSend`).
    let mut cases = 0;
    let mut reports = Vec::new();
    for outer in STATELESS_OUTER_LOOPS {
        for inner in NON_CARRIED_INNER {
            for body in STATE_TOUCHING_BODIES {
                let stmt = outer.replace("INNER", &inner.replace("BODY", body));
                let src = format!(
                    "{ACTOR_PREAMBLE}  run: x over: xs =>\n    acc := 0.\n    {stmt}.\n    acc\n"
                );
                cases += 1;
                if let Some(report) = enforce_report(&src) {
                    reports.push(format!("{stmt}\n  {report}"));
                }
            }
        }
    }
    assert_eq!(
        cases,
        STATELESS_OUTER_LOOPS.len() * NON_CARRIED_INNER.len() * STATE_TOUCHING_BODIES.len(),
        "the corpus covers every nesting"
    );
    assert!(reports.is_empty(), "{}", reports.join("\n"));
}

#[test]
fn non_carried_loop_in_a_while_condition_is_bracketed() {
    // BT-4255: the gate also asks about the condition of a `whileTrue:` /
    // `whileFalse:` that could drop its `State`.
    let mut reports = Vec::new();
    for inner in NON_CARRIED_INNER {
        for body in STATE_TOUCHING_BODIES {
            let inner = inner.replace("BODY", body);
            for stmt in [
                format!("[{inner}. acc < 3] whileTrue: [acc := acc + x]"),
                format!("[{inner}. acc > 3] whileFalse: [acc := acc + x]"),
            ] {
                let src =
                    format!("{ACTOR_PREAMBLE}  run: x =>\n    acc := 0.\n    {stmt}.\n    acc\n");
                if let Some(report) = enforce_report(&src) {
                    reports.push(format!("{stmt}\n  {report}"));
                }
            }
        }
    }
    assert!(reports.is_empty(), "{}", reports.join("\n"));
}

#[test]
fn inner_closure_reading_the_loops_own_names_keeps_direct_params() {
    // BT-4269: loop mode selection probes the body before the loop binds
    // its block parameter or body temps; a non-carried inner loop whose
    // closure only reads them must not look like a bare field read, so the
    // outer loop keeps its direct parameters (no `StateAcc` fun).
    for stmt in [
        "1 to: 3 do: [:i | acc := acc + i. 1 to: 2 do: [:j | i]]",
        "1 to: 3 do: [:i | acc := acc + i. m := i * 2. 2 timesRepeat: [m]]",
        "[acc < 3] whileTrue: [acc := acc + 1. m := acc. 2 timesRepeat: [m]]",
    ] {
        let src = format!("{ACTOR_PREAMBLE}  run =>\n    acc := 0.\n    {stmt}.\n    acc\n");
        assert_eq!(enforce_report(&src), None, "{stmt}");
        let out = codegen(&src);
        assert!(
            !out.contains(", StateAcc) ->"),
            "{stmt}: direct params\n{out}"
        );
    }
}

/// BT-4369: outer loop shapes for the field-write corpus. Each holds `{body}`
/// and a guarded operator (`t := t + x`, unknown operand types), so the loop
/// brackets whenever mode selection lowers it stateless.
const FIELD_WRITE_LOOPS: &[(&str, &str)] = &[
    ("do", "#(1, 2) do: [:x | {body} t := t + x]"),
    ("to_do", "1 to: 2 do: [:x | {body} t := t + x]"),
    (
        "while",
        "m := 0. [m < 2] whileTrue: [m := m + 1. {body} t := t + m]",
    ),
    ("times_repeat", "2 timesRepeat: [{body} t := t + 1]"),
    (
        "inject",
        "t := #(1, 2) inject: 0 into: [:a :x | {body} a + x]",
    ),
    ("collect", "#(1, 2) collect: [:x | {body} t := t + x. x]"),
];

/// Where the field write sits in the loop body.
const FIELD_WRITE_BODIES: &[(&str, &str)] = &[
    ("direct", "self.n := self.n + 1."),
    (
        "in_arm",
        "c ifTrue: [self.n := self.n + 1] ifFalse: [t := t + 0].",
    ),
    (
        "nested_do",
        "#(1, 2) do: [:z | self.n := self.n + 1. t := t + z].",
    ),
    (
        "nested_separated_by",
        "#(1, 2) do: [:z | t := t + z] separatedBy: [self.n := self.n + 1].",
    ),
    (
        "in_on_do",
        "[self.n := self.n + 1] on: Error do: [:e | t := t + 0].",
    ),
];

fn field_write_corpus() -> Vec<(String, String)> {
    let mut out = Vec::new();
    for (loop_name, loop_tpl) in FIELD_WRITE_LOOPS {
        for (body_name, body) in FIELD_WRITE_BODIES {
            let loop_src = loop_tpl.replace("{body}", body);
            let src = format!(
                "{ACTOR_PREAMBLE}  run: c =>\n    t := 0.\n    {loop_src}.\n    #[t, self.n]\n"
            );
            out.push((format!("{loop_name}/{body_name}"), src));
        }
    }
    out
}

fn with_stateless_field_writes_fault<T>(f: impl FnOnce() -> T) -> T {
    fault::set(Fault::StatelessFieldWrites, true);
    let result = f();
    fault::set(Fault::StatelessFieldWrites, false);
    result
}

/// A field write beside a guarded operator is verifier-clean in every loop
/// shape: mode selection routes the body to a `StateAcc` frame, so the loop
/// never brackets around the write (ADR 0137 §4b).
#[test]
fn field_write_corpus_is_verifier_clean() {
    let corpus = field_write_corpus();
    assert_eq!(
        corpus.len(),
        FIELD_WRITE_LOOPS.len() * FIELD_WRITE_BODIES.len()
    );
    for (name, src) in corpus {
        assert_eq!(enforce_report(&src), None, "{name}:\n{src}");
    }
}

/// An actor closure created in a loop that holds a guarded operator writes
/// through the cell view, is never part of the loop's frame, and records no
/// field write: no finding, with the fault on or off.
#[test]
fn field_write_in_an_actor_closure_is_not_a_finding() {
    for body in [
        "#(1, 2) do: [:x | b := [self.n := self.n + 1]. b value. t := t + x]",
        "m := 0. [m < 2] whileTrue: [m := m + 1. b := [self.n := self.n + 1]. b value. t := t + m]",
    ] {
        let src =
            format!("{ACTOR_PREAMBLE}  run: c =>\n    t := 0.\n    {body}.\n    #[t, self.n]\n");
        assert_eq!(enforce_report(&src), None, "{src}");
        assert_eq!(
            with_stateless_field_writes_fault(|| enforce_report(&src)),
            None,
            "faulted: {src}"
        );
    }
}
