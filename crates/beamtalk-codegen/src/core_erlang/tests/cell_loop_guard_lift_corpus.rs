// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6031: an inline conditional that writes a threaded local
//! (`x > m ifTrue: [m := x]`) is lifted on the same argument: it rebinds a
//! local, which a tuple accumulator carries. `Effect::CondWrite` cells cover it.
//!
//! BT-6013 (codegen audit 6): a self-send, a field write or a control-flow
//! mutation in a loop body does not send the loop to `StateAcc` in a cell
//! scope (an actor method, an actor closure, a class method).
//!
//! **The invariant, per scope kind** (`LoopGuards` in `control_flow/plan.rs`):
//!
//! - *Actor method* (cell mode, ADR 0156): a field read or write is an
//!   in-place cell get/put, and a self-send is bracketed with a cell
//!   store/reload by the call itself (ADR 0137). Neither reads nor rebinds
//!   anything a loop carries, so the loop carries exactly its threaded locals.
//! - *Actor closure* (ADR 0137 §3): the closure reaches the same cell through
//!   its capture variable; the same holds.
//! - *Class method* (ADR 0153, ADR 0142): a class has no state of its own and
//!   a self-send rebinds nothing, so there is no family to thread.
//!
//! A value type's `Self` is rebound by a field write, so its guards stay
//! (BT-6015), and a `whileTrue:` condition with state effects stays on
//! `StateAcc` (`ConditionFamilyNotCarried`).
//!
//! **Proofs**, over a generated grid (loop form x body effect x scope kind):
//!
//! 1. every cell compiles through the debug `ThreadedIr` verifier (a wrong lift
//!    is `ActorStateInClassMethod` / a family error) and each module through
//!    `erlc`;
//! 2. in a cell scope no loop is `StateAcc` for `SelfSendInBody` or
//!    `ControlFlowMutations`, and a loop whose only effects are the lifted ones
//!    is not `StateAcc` at all;
//! 3. with the guards put back ([`Fault::KeepCellLoopGuards`], the pre-fix
//!    behaviour) every cell with a self-send is rejected by the verifier
//!    (`StateAccLoopForLiftedGuard`), the check that fails on the repro before
//!    the fix; and a cell with only a field write or a control-flow mutation
//!    is `StateAcc` again, so the corpus is not vacuous;
//! 4. the guards that stay do stay: the same shapes in a value type, and a
//!    condition with state effects, are still `StateAcc`.
//!
//! The runtime answers are `BUnit` cells: `stdlib/test/cell_loop_guard_lift_test.bt`.

use super::{assert_all_compile_through_erlc, codegen, erlc_available, verifier_report};
use crate::core_erlang::fault::Fault;
use crate::core_erlang::threaded_ir::census::capture;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Scope {
    ActorMethod,
    ActorClosure,
    ClassMethod,
    ValueType,
}

const CELL_SCOPES: &[Scope] = &[Scope::ActorMethod, Scope::ActorClosure, Scope::ClassMethod];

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

/// Body effects. Each writes `acc`, so the loop has a threaded local. The
/// first field of the pair says what the effect is, for the mode assertions.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Effect {
    SelfSend,
    FieldWrite,
    CfMutation,
    /// BT-6031: an inline conditional that writes only a threaded local.
    CondWrite,
    All,
    Plain,
}

const EFFECTS: &[(Effect, &str)] = &[
    (Effect::Plain, "acc := acc + x"),
    (Effect::SelfSend, "acc := acc + (self weigh: x)"),
    (Effect::SelfSend, "self bump. acc := acc + x"),
    (
        Effect::FieldWrite,
        "acc := acc + x. self.total := self.total + x",
    ),
    (
        Effect::FieldWrite,
        "self.total := self.total + 1. acc := acc + x",
    ),
    (
        Effect::CfMutation,
        "x > 1 ifTrue: [self.total := self.total + 1]. acc := acc + x",
    ),
    (
        Effect::CfMutation,
        "x > 1 ifTrue: [self.total := self.total + 1] ifFalse: [self.total := 0]. acc := acc + x",
    ),
    (Effect::CondWrite, "x > acc ifTrue: [acc := x]"),
    (
        Effect::CondWrite,
        "x > 1 ifTrue: [acc := acc + x] ifFalse: [acc := acc - 1]",
    ),
    (
        Effect::CondWrite,
        "acc := acc + 1. x > 2 ifTrue: [acc := acc * 2]",
    ),
    (
        Effect::All,
        "acc := acc + (self weigh: x). self.total := self.total + x. x > 1 ifTrue: [self.total := self.total + 1]",
    ),
    (
        Effect::All,
        "self.total := self.total + x. x > 2 ifTrue: [^acc]. acc := acc + (self weigh: x)",
    ),
];

const CLASS: &str = "CellGuardProbe";

fn module(scope: Scope, methods: &str) -> String {
    match scope {
        Scope::ActorMethod | Scope::ActorClosure => format!(
            "Actor subclass: {CLASS}\n  state: total = 0\n\n  weigh: x => x + 1\n  bump => self.total := self.total + 1\n\n{methods}"
        ),
        Scope::ClassMethod => format!(
            "Object subclass: {CLASS}\n\n  class weigh: x => x + 1\n  class bump => 1\n\n{methods}"
        ),
        Scope::ValueType => format!(
            "Value subclass: {CLASS}\n  state: total = 0\n\n  weigh: x => x + 1\n  bump => self\n\n{methods}"
        ),
    }
}

/// The body for `scope`: a class method has no fields and sends to the class.
fn fill(effect: &str, scope: Scope) -> Option<String> {
    match scope {
        // A class has no fields; a value type's field write inside these loops is
        // outside this corpus (BT-6015), its self-send is the guard that must stay.
        Scope::ClassMethod | Scope::ValueType => {
            if effect.contains("self.total") {
                None
            } else {
                Some(effect.to_string())
            }
        }
        _ => Some(effect.to_string()),
    }
}

fn method(scope: Scope, name: &str, lp: &str, effect: &str) -> String {
    let loop_src = lp.replace("{s}", effect);
    let side = if scope == Scope::ClassMethod {
        "class "
    } else {
        ""
    };
    // An actor closure: the loop runs inside a block of the method. The block
    // declares `acc` itself (a stored block may not write an outer local).
    let lines = match scope {
        Scope::ActorClosure => {
            format!("blk := [:ys | acc := 0\n{loop_src}\nacc]\nblk value: 1")
        }
        _ => format!("acc := 0\n{loop_src}\nacc"),
    };
    let indented = lines
        .lines()
        .map(|l| format!("    {l}"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("  {side}{name} =>\n{indented}\n\n")
}

struct Cell {
    scope: Scope,
    effect: Effect,
    method: String,
}

fn cells(scopes: &[Scope]) -> Vec<Cell> {
    let mut out = Vec::new();
    for &scope in scopes {
        for (l, lp) in LOOPS.iter().enumerate() {
            for (e, (kind, text)) in EFFECTS.iter().enumerate() {
                let Some(text) = fill(text, scope) else {
                    continue;
                };
                // A class method has no field: its self-send effect is kept, the
                // field and control-flow effects are skipped by `fill`.
                out.push(Cell {
                    scope,
                    effect: *kind,
                    method: method(scope, &format!("probe{l}x{e}"), lp, &text),
                });
            }
        }
    }
    out
}

/// The census lines of the loops of `src`, one per distinct node: the
/// (`meth=`, `mode=`) pair.
fn modes(src: &str, fault: Option<Fault>) -> Vec<(String, String)> {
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
    mode == "StateAcc:SelfSendInBody"
        || mode == "StateAcc:ControlFlowMutations"
        || mode == "StateAcc:InlineConditionalThreadedWrite"
}

/// Proof 1: the whole grid compiles through the verifier and `erlc`.
#[test]
fn cell_loop_guard_lift_grid_compiles_through_verifier_and_erlc() {
    let all = cells(&[
        Scope::ActorMethod,
        Scope::ActorClosure,
        Scope::ClassMethod,
        Scope::ValueType,
    ]);
    let mut rows = Vec::new();
    for scope in [
        Scope::ActorMethod,
        Scope::ActorClosure,
        Scope::ClassMethod,
        Scope::ValueType,
    ] {
        let methods: String = all
            .iter()
            .filter(|c| c.scope == scope)
            .map(|c| c.method.as_str())
            .collect();
        let src = module(scope, &methods);
        super::assert_parses(&src);
        assert_eq!(verifier_report(&src, None), None, "{scope:?}");
        if erlc_available() {
            rows.push((format!("{scope:?}"), codegen(&src)));
        }
    }
    assert_all_compile_through_erlc(&rows);
}

/// Proof 2: in a cell scope no loop is `StateAcc` for a lifted guard, and a
/// loop with only lifted effects is not `StateAcc` at all (per cell, so a
/// regression names its shape).
#[test]
fn cell_scope_loops_are_not_state_acc_for_the_lifted_guards() {
    let mut loops_seen = 0;
    for cell in cells(CELL_SCOPES) {
        let src = module(cell.scope, &cell.method);
        super::assert_parses(&src);
        let found = modes(&src, None);
        for (meth, mode) in &found {
            loops_seen += 1;
            assert!(
                !is_lifted_reason(mode),
                "{:?} {:?}: {meth} {mode}\n{}",
                cell.scope,
                cell.effect,
                cell.method
            );
        }
        if cell.effect != Effect::All {
            // `All` holds a `^`, whose own guards (the `^` guard, labelled `Other`) are not lifted here.
            assert!(
                found.iter().all(|(_, mode)| !mode.starts_with("StateAcc")),
                "{:?} {:?}: {found:?}\n{}",
                cell.scope,
                cell.effect,
                cell.method
            );
        }
    }
    assert!(
        loops_seen > 100,
        "{loops_seen} loops seen: the grid is vacuous"
    );
}

/// Proof 3: the pre-fix guards (`KeepCellLoopGuards`) put every self-send cell
/// back on `StateAcc`, which the verifier rejects.
#[test]
fn pre_fix_cell_guards_are_rejected_by_the_verifier() {
    let mut rejected = 0;
    let mut state_acc_again = 0;
    let mut cond_write_rejected = 0;
    let mut cond_write_state_acc_again = 0;
    for cell in cells(CELL_SCOPES) {
        let src = module(cell.scope, &cell.method);
        match cell.effect {
            Effect::SelfSend => {
                let report =
                    verifier_report(&src, Some(Fault::KeepCellLoopGuards)).unwrap_or_else(|| {
                        panic!(
                            "{:?}: pre-fix guard not rejected\n{}",
                            cell.scope, cell.method
                        )
                    });
                assert!(
                    report.contains("StateAccLoopForLiftedGuard"),
                    "{:?}: {report}\n{}",
                    cell.scope,
                    cell.method
                );
                rejected += 1;
            }
            Effect::CondWrite => {
                // BT-6031: the guard put back sends a fold to `StateAcc` (a
                // counted loop stays direct-params, which carries locals), and
                // an actor/closure loop labelled for the guard is rejected.
                // A rejected cell never reaches `modes` (the debug verifier
                // panics on it), so the two outcomes are counted apart.
                if let Some(report) = verifier_report(&src, Some(Fault::KeepCellLoopGuards)) {
                    assert!(report.contains("StateAccLoopForLiftedGuard"), "{report}");
                    cond_write_rejected += 1;
                } else {
                    let guarded = modes(&src, Some(Fault::KeepCellLoopGuards));
                    if guarded.iter().any(|(_, m)| m.starts_with("StateAcc")) {
                        cond_write_state_acc_again += 1;
                    }
                }
                let lifted = modes(&src, None);
                assert!(
                    lifted.iter().all(|(_, m)| !m.starts_with("StateAcc")),
                    "{:?}: {lifted:?}\n{}",
                    cell.scope,
                    cell.method
                );
            }
            Effect::FieldWrite | Effect::CfMutation if cell.scope != Scope::ClassMethod => {
                // Not a label the verifier can attribute to a lifted guard, but the
                // loop is back on `StateAcc`: the lift is what moved it.
                let guarded = modes(&src, Some(Fault::KeepCellLoopGuards));
                let lifted = modes(&src, None);
                assert!(
                    guarded.iter().any(|(_, m)| m.starts_with("StateAcc")),
                    "{:?} {:?}: {guarded:?}\n{}",
                    cell.scope,
                    cell.effect,
                    cell.method
                );
                assert!(lifted.iter().all(|(_, m)| !m.starts_with("StateAcc")));
                state_acc_again += 1;
            }
            _ => {}
        }
    }
    assert!(
        rejected > 30 && state_acc_again > 30,
        "{rejected} {state_acc_again}"
    );
    assert!(
        cond_write_state_acc_again + cond_write_rejected > 20 && cond_write_rejected > 0,
        "BT-6031: {cond_write_state_acc_again} conditional-write loops back on StateAcc, {cond_write_rejected} rejected"
    );
}

/// Proof 4: the guards that stay, stay.
#[test]
fn value_type_and_condition_guards_stay() {
    // BT-6015: a value-type self-send loop is no longer `StateAcc` for the
    // self-send (that guard was lifted). The value-type field-write guard
    // and the nested-counted-loop guard stay.
    let mut value_loops = 0;
    for cell in cells(&[Scope::ValueType]) {
        if cell.effect == Effect::SelfSend {
            let src = module(cell.scope, &cell.method);
            let found = modes(&src, None);
            assert!(
                found.iter().all(|(_, m)| m != "StateAcc:SelfSendInBody"),
                "{found:?}\n{}",
                cell.method
            );
            value_loops += 1;
        }
    }
    assert!(value_loops > 5);

    // A value-type field write in a loop still sends it to `StateAcc`.
    let src = module(
        Scope::ValueType,
        "  run =>\n    acc := 0\n    #(1, 2, 3) do: [:x | acc := acc + x. self.total := self.total + x]\n    acc\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(
        found.iter().any(|(_, m)| m.starts_with("StateAcc")),
        "{found:?}"
    );

    // A nested counted loop mutating an outer local still sends the outer
    // loop to `StateAcc` in a value type (bt2363).
    let src = module(
        Scope::ValueType,
        "  run =>\n    total := 0\n    3 timesRepeat: [2 timesRepeat: [total := total + 1]]\n    total\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(
        found.iter().any(|(_, m)| m.starts_with("StateAcc")),
        "{found:?}"
    );

    // A condition with state effects stays on `StateAcc` in a cell scope.
    let src = module(
        Scope::ActorMethod,
        "  run =>\n    i := 0\n    [self bump. self.total < 3] whileTrue: [i := i + 1]\n    i\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(
        found
            .iter()
            .any(|(_, m)| m == "StateAcc:ConditionStateEffects"),
        "{found:?}"
    );
}
