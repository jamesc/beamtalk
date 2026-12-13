// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6015 (codegen audit 7): in a value-type method a self-send, a
//! control-flow mutation or an inline conditional write of a threaded local in
//! a loop body does not send the loop to `StateAcc`.
//!
//! **The invariant, for a value type** (`LoopGuards` in `control_flow/plan.rs`):
//! a value type has no actor `State`; its only family is `SelfVt`, the
//! immutable `Self`, and only a *field write* rebinds it. A self-send passes
//! `Self` by value and returns a value, and a control-flow or conditional write
//! of a *local* rebinds a local, which a direct-params or tuple-acc loop
//! carries. So a value-type loop whose body writes no field carries exactly its
//! threaded locals. The field-write guard and the condition guard stay; the
//! nested-counted-loop guard (bt2363) was lifted by BT-6095.
//!
//! **Proofs**, over a generated grid (loop form x body effect), value type only:
//!
//! 1. every cell compiles through the debug `ThreadedIr` verifier and `erlc`;
//! 2. no loop is `StateAcc` for `SelfSendInBody` or `InlineConditionalThreadedWrite`,
//!    and a loop whose only effects are lifted ones is not `StateAcc` at all;
//! 3. with the guards put back ([`Fault::KeepValueTypeLoopGuards`], the pre-fix
//!    behaviour) every self-send cell is rejected by the verifier
//!    (`StateAccLoopForLiftedGuard`): the check that fails before the fix. A
//!    conditional-write or control-flow-mutation cell with no field write is
//!    labelled `Other` (the value-type-context detail) (the mask in `determine_fallback_reason`), a
//!    label no rule can attribute, so there the corpus shows the loop is
//!    `StateAcc` again (and the rule is pinned by a hand-built-IR unit test);
//! 4. the guards that stay do stay (a field write, a condition with state
//!    effects), and a nested counted loop is not `StateAcc` (BT-6095).
//!
//! The runtime answers are `BUnit` cells: `stdlib/test/value_type_loop_guard_lift_test.bt`.

use super::{assert_all_compile_through_erlc, codegen, erlc_available, verifier_report};
use crate::core_erlang::fault::Fault;
use crate::core_erlang::threaded_ir::census::capture;

/// Loop forms writing the outer local `acc`; `{s}` is the body.
const LOOPS: &[&str] = &[
    "#(1, 2, 3) do: [:x | {s}]",
    "1 to: 3 do: [:x | {s}]",
    "3 timesRepeat: [x := 1. {s}]",
    "i := 0. [i < 3] whileTrue: [x := i. i := i + 1. {s}]",
    "#(1, 2, 3) collect: [:x | {s}. x]",
    "#(1, 2, 3) detect: [:x | {s}. x > 5]",
    "#(1, 2, 3) inject: 0 into: [:a :x | {s}. a + x]",
];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Effect {
    SelfSend,
    CondWrite,
    CfMutation,
    Plain,
}

/// Body effects. Each writes `acc`, so the loop has a threaded local.
const EFFECTS: &[(Effect, &str)] = &[
    (Effect::Plain, "acc := acc + x"),
    (Effect::SelfSend, "acc := acc + (self weigh: x)"),
    (Effect::SelfSend, "self bump. acc := acc + x"),
    (Effect::CondWrite, "x > 1 ifTrue: [acc := acc + x]"),
    (
        Effect::CondWrite,
        "x > 1 ifTrue: [acc := acc + x] ifFalse: [acc := acc - 1]",
    ),
    (
        Effect::CfMutation,
        "acc := acc + x. x > 1 ifTrue: [self bump]",
    ),
    (
        Effect::CfMutation,
        "x > 1 ifTrue: [acc := acc + (self weigh: x)] ifFalse: [self bump]",
    ),
];

const CLASS: &str = "VtGuardProbe";

fn module(methods: &str) -> String {
    format!(
        "Value subclass: {CLASS}\n  state: total = 0\n\n  weigh: x => x + 1\n  bump => self\n\n{methods}"
    )
}

fn method(name: &str, lp: &str, effect: &str) -> String {
    let loop_src = lp.replace("{s}", effect);
    let lines = format!("acc := 0\n{loop_src}\nacc");
    let indented = lines
        .lines()
        .map(|l| format!("    {l}"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("  {name} =>\n{indented}\n\n")
}

struct Cell {
    effect: Effect,
    method: String,
}

fn cells() -> Vec<Cell> {
    let mut out = Vec::new();
    for (l, lp) in LOOPS.iter().enumerate() {
        for (e, (kind, text)) in EFFECTS.iter().enumerate() {
            out.push(Cell {
                effect: *kind,
                method: method(&format!("probe{l}x{e}"), lp, text),
            });
        }
    }
    out
}

/// The census (`meth=`, `mode=`) pairs of the loops of `src`.
pub(super) fn modes(src: &str, fault: Option<Fault>) -> Vec<(String, String)> {
    let run = || capture(|| codegen(src)).1;
    let lines = match fault {
        Some(f) => crate::core_erlang::fault::with(f, run),
        None => run(),
    };
    lines
        .iter()
        .filter_map(|l| {
            let meth = l.split("meth=").nth(1)?.split(' ').next()?.to_string();
            let mode = l.split("mode=").nth(1)?.trim().to_string();
            Some((meth, mode))
        })
        .collect()
}

fn is_lifted_reason(mode: &str) -> bool {
    mode == "StateAcc:SelfSendInBody" || mode == "StateAcc:InlineConditionalThreadedWrite"
}

/// Proof 1: the whole grid compiles through the verifier and `erlc`.
#[test]
fn value_type_loop_guard_lift_grid_compiles_through_verifier_and_erlc() {
    let methods: String = cells().iter().map(|c| c.method.as_str()).collect();
    let src = module(&methods);
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    if erlc_available() {
        assert_all_compile_through_erlc(&[("ValueType".to_string(), codegen(&src))]);
    }
}

/// Proof 2: no value-type loop is `StateAcc` for a lifted guard, and a loop
/// with only lifted effects is not `StateAcc` at all.
#[test]
fn value_type_loops_are_not_state_acc_for_the_lifted_guards() {
    let mut loops_seen = 0;
    for cell in cells() {
        let src = module(&cell.method);
        super::assert_parses(&src);
        let found = modes(&src, None);
        for (meth, mode) in &found {
            loops_seen += 1;
            assert!(
                !is_lifted_reason(mode),
                "{:?}: {meth} {mode}\n{}",
                cell.effect,
                cell.method
            );
        }
        assert!(
            found.iter().all(|(_, mode)| !mode.starts_with("StateAcc")),
            "{:?}: {found:?}\n{}",
            cell.effect,
            cell.method
        );
    }
    assert!(
        loops_seen > 40,
        "{loops_seen} loops seen: the grid is vacuous"
    );
}

/// Proof 3: the pre-fix guards (`KeepValueTypeLoopGuards`) put every lifted
/// cell back on `StateAcc`: either the verifier rejects it
/// (`StateAccLoopForLiftedGuard`, a self-send label), or the loop is `StateAcc`
/// again (the `Other` (the value-type-context detail) mask hides the other labels).
#[test]
fn pre_fix_value_type_guards_are_rejected_by_the_verifier() {
    let mut rejected = 0;
    let mut cond_regressed = 0;
    for cell in cells() {
        if cell.effect == Effect::Plain {
            continue;
        }
        let src = module(&cell.method);
        if let Some(report) = verifier_report(&src, Some(Fault::KeepValueTypeLoopGuards)) {
            assert!(
                report.contains("StateAccLoopForLiftedGuard"),
                "{:?}: {report}\n{}",
                cell.effect,
                cell.method
            );
            rejected += 1;
        } else {
            // A conditional write blocks only the tuple accumulator (folds), so a
            // counted loop stays direct-params: count the cells that regress.
            let guarded = modes(&src, Some(Fault::KeepValueTypeLoopGuards));
            if guarded.iter().any(|(_, m)| m.starts_with("StateAcc")) {
                // A control-flow cell here always holds a self-send, so the
                // verifier catches it above: only conditional writes land here.
                assert_eq!(cell.effect, Effect::CondWrite, "{}", cell.method);
                cond_regressed += 1;
            }
        }
        // A pure self-send cell is always the verifier's catch.
        if cell.effect == Effect::SelfSend {
            assert!(
                verifier_report(&src, Some(Fault::KeepValueTypeLoopGuards)).is_some(),
                "{}",
                cell.method
            );
        }
    }
    assert!(
        rejected > 10 && cond_regressed > 0,
        "{rejected} {cond_regressed}"
    );
}

/// Proof 4: the condition guard stays (a condition with state effects); the
/// nested counted-loop guard is gone (BT-6095) and so is the field-write guard
/// (BT-6096: a fold carries `Self` in the `{Acc, Self}` wrapper, a letrec loop as
/// a trailing parameter; `value_type_fold_family_corpus.rs` and
/// `value_type_letrec_self_corpus.rs` prove them over grids).
#[test]
fn value_type_condition_guard_stays_field_write_and_nested_loop_lifted() {
    let stays = |methods: &str| {
        let src = module(methods);
        super::assert_parses(&src);
        assert_eq!(verifier_report(&src, None), None);
        let found = modes(&src, None);
        assert!(
            found.iter().any(|(_, m)| m.starts_with("StateAcc")),
            "{found:?}\n{methods}"
        );
    };
    // BT-6096: a field write in a fold body (with an outer local) is a tuple-accumulator
    // fold, no longer `StateAcc`.
    let src = module(
        "  run =>\n    acc := 0\n    #(1, 2, 3) do: [:x | acc := acc + x. self.total := self.total + x]\n    acc\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(!found.is_empty(), "{found:?}");
    assert!(found.iter().all(|(_, m)| m == "TupleAcc"), "{found:?}");
    // BT-6095: a nested counted loop mutating an outer local is lifted (was
    // bt2363): no loop of it is `StateAcc`
    // (`nested_counted_loop_lift_corpus.rs` proves it over a grid).
    let src = module(
        "  run =>\n    total := 0\n    3 timesRepeat: [2 timesRepeat: [total := total + 1]]\n    total\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(!found.is_empty(), "{found:?}");
    assert!(
        found.iter().all(|(_, m)| !m.starts_with("StateAcc")),
        "{found:?}"
    );
    // A condition with state effects.
    stays("  run =>\n    i := 0\n    [self bump. i < 3] whileTrue: [i := i + 1]\n    i\n");
}
