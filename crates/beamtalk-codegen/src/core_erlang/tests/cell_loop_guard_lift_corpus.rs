// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6033: a nested list op whose block mutates an outer local, and a fold
//! body that ends in a destructure, do not send the loop to `StateAcc` either.
//!
//! **Invariant.** A nested list op is a tuple-acc fold in the enclosing loop's
//! frame (ADR 0131 Phase 2b/2c): its locals are rebound through the enclosing
//! loop's own argument chain, so the enclosing loop needs no `StateAcc` map to
//! unpack it into. A destructure as the last expression binds locals exactly as
//! `name := value` does, so a tuple accumulator carries them and the tail
//! repacks as for a trailing assignment. `Effect::NestedListOp` and
//! `DESTRUCTURE_LAST` cover them; `Fault::KeepListOpFallbackMirror` puts the
//! retired `list_op_needs_stateacc_fallback` mirror back, and the verifier then
//! rejects the loops (`NestedListOpCrossScope` / `DestructureAsLastExpr`).
//!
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
    /// BT-6033: a nested list op whose block mutates an outer local.
    NestedListOp,
    /// BT-6033: a nested fold with a tier-2 value call on a threaded local. It
    /// was the shape that could pair a `StateAcc` fold with a `DirectParams`
    /// loop; BT-6098 lifted the guard, so no cell-scope loop of it is `StateAcc`.
    NestedTier2,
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
        Effect::NestedListOp,
        "acc := acc + x. #(1, 2) do: [:y | acc := acc + y]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) collect: [:y | acc := acc + y. y]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) do: [:y | y > acc ifTrue: [acc := y]]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) do: [:y | acc := acc + (self weigh: y)]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) do: [:y | acc := acc + y. #(_a, _b) := #(y, acc)]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) anySatisfy: [:y | acc := acc + y. y > 5]",
    ),
    (
        Effect::NestedListOp,
        "#(1, 2) inject: 0 into: [:a :y | acc := acc + y. a + y]",
    ),
    // A tier-2 value call (an evaluated block) on a threaded local: BT-6098
    // lifted the guard that kept this inner fold on `StateAcc`; the census must
    // see it as a tuple-acc fold in every cell scope (`NestedTier2` is no longer
    // exempt from the no-`StateAcc` check below).
    (
        Effect::NestedTier2,
        "#(1, 2) do: [:y | acc := [acc + y] value]",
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
        || mode == "StateAcc:NestedListOpCrossScope"
        || mode == "StateAcc:DestructureAsLastExpr"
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
        if matches!(cell.effect, Effect::NestedListOp | Effect::NestedTier2) {
            // BT-6033: one probe method (one loop nest) per module here, so a
            // per-method check is per nesting; a multi-method refactor must
            // scope it. A `StateAcc` loop
            // beside a `DirectParams` one would be the pairing the retired mirror
            // kept apart. Generated code is where this is proved (the verifier
            // sees each fold on its own).
            let direct = found.iter().any(|(_, m)| m == "DirectParams");
            let state_acc = found.iter().any(|(_, m)| m.starts_with("StateAcc"));
            assert!(
                !(direct && state_acc),
                "{:?}: {found:?}\n{}",
                cell.scope,
                cell.method
            );
        }
        if !matches!(cell.effect, Effect::All) {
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

/// The one reason a cell-scope loop is still `StateAcc` (BT-6019, BT-6098): the
/// verifier's `StateAccLoopForUnexpectedReason` allows exactly this.
fn is_staying_reason(mode: &str) -> bool {
    mode == "StateAcc:ConditionStateEffects"
}

/// Loops whose condition writes an outer local (BT-6035) and a threaded
/// local assigned from a block value (tier-2): the two shapes that stay
/// `StateAcc` in a cell scope. `{s}` is not used.
const STAYING_BODIES: &[&str] = &[
    "i := 0. [i := i + 1. i < 3] whileTrue: [acc := acc + i]",
    "i := 0. [i := i + 1. i < 3] whileTrue",
    "i := 0. [i := i + 1. i > 3] whileFalse: [acc := acc + i]",
];

/// BT-6098: the tier-2 shapes that used to stay `StateAcc` in a cell scope (a
/// threaded local assigned from an evaluated block that writes it, alone and
/// under a nested counted loop). They are lifted: the block's locals come back
/// as a tuple the loop rebinds.
const LIFTED_TIER2_BODIES: &[&str] = &[
    "1 to: 3 do: [:x | acc := [acc := acc + x. acc] value]",
    "2 timesRepeat: [1 to: 2 do: [:x | acc := [acc := acc + x. acc] value]]",
    "1 to: 3 do: [:x | acc := [:v | acc := acc + v. acc] value: x]",
    "1 to: 3 do: [:x | acc := [acc := acc + x. x] value]",
    "i := 0. [i < 3] whileTrue: [i := i + 1. acc := [acc := acc + i. acc] value]",
];

/// BT-6098: a threaded local assigned from an evaluated block that writes it is
/// no longer a reason for `StateAcc` in any cell scope: every loop of every shape
/// is `DirectParams`, passes the verifier and `erlc`. (Before: `Tier2ValueCallOnThreaded` /
/// `NestedLoopIsStateAcc` in an actor method and closure.)
#[test]
fn tier2_value_call_on_a_threaded_local_is_not_state_acc_in_a_cell_scope() {
    let mut loops_seen = 0;
    let mut rows = Vec::new();
    for (n, body) in LIFTED_TIER2_BODIES.iter().enumerate() {
        for scope in CELL_SCOPES {
            let lines = match scope {
                Scope::ActorClosure => {
                    format!("blk := [:ys | acc := 0\n{body}\nacc]\nblk value: 1")
                }
                _ => format!("acc := 0\n{body}\nacc"),
            };
            let side = if *scope == Scope::ClassMethod {
                "class "
            } else {
                ""
            };
            let indented = lines
                .lines()
                .map(|l| format!("    {l}"))
                .collect::<Vec<_>>()
                .join("\n");
            let m = format!("  {side}lifted{n} =>\n{indented}\n\n");
            let src = module(*scope, &m);
            super::assert_parses(&src);
            assert_eq!(super::verifier_report(&src, None), None, "{scope:?}\n{m}");
            for (meth, mode) in modes(&src, None) {
                loops_seen += 1;
                assert_eq!(mode, "DirectParams", "{scope:?}: {meth}\n{m}");
            }
            if super::erlc_available() {
                rows.push((format!("{scope:?} {n}"), super::codegen(&src)));
            }
        }
    }
    assert!(
        loops_seen >= 15,
        "{loops_seen} loops seen: the grid is vacuous"
    );
    super::assert_all_compile_through_erlc(&rows);
}

/// BT-6019, proof 5: over the generated grid, plus the shapes that stay, no
/// cell-scope `StateAcc` loop carries any reason but the ones that stay, and
/// none hides behind `Other` (a class method's `ConditionStateEffects` used to
/// read `Other("ValueType context")`). The verifier rejects any other reason
/// (`StateAccLoopForUnexpectedReason`), so this also holds for every
/// compiled stdlib method.
#[test]
fn cell_scope_state_acc_loops_have_only_the_reasons_that_stay() {
    let mut staying = std::collections::BTreeSet::new();
    let mut sources: Vec<(Scope, String, String)> = Vec::new();
    for cell in cells(CELL_SCOPES) {
        sources.push((cell.scope, module(cell.scope, &cell.method), cell.method));
    }
    for (n, body) in STAYING_BODIES.iter().enumerate() {
        for scope in CELL_SCOPES {
            let src_body = format!("acc := 0\n{body}\nacc");
            let lines = match scope {
                Scope::ActorClosure => {
                    format!("blk := [:ys | acc := 0\n{body}\nacc]\nblk value: 1")
                }
                _ => src_body,
            };
            let side = if *scope == Scope::ClassMethod {
                "class "
            } else {
                ""
            };
            let indented = lines
                .lines()
                .map(|l| format!("    {l}"))
                .collect::<Vec<_>>()
                .join("\n");
            let m = format!("  {side}stay{n} =>\n{indented}\n\n");
            sources.push((*scope, module(*scope, &m), m));
        }
    }
    for (scope, src, method) in &sources {
        super::assert_parses(src);
        for (meth, mode) in modes(src, None) {
            if mode.starts_with("StateAcc") {
                assert!(
                    is_staying_reason(&mode),
                    "{scope:?}: {meth} {mode}\n{method}"
                );
                staying.insert((format!("{scope:?}"), mode));
            }
        }
    }
    // Not vacuous: the reason that stays is reached in every cell scope.
    for (scope, reason) in [
        ("ActorMethod", "StateAcc:ConditionStateEffects"),
        ("ActorClosure", "StateAcc:ConditionStateEffects"),
        ("ClassMethod", "StateAcc:ConditionStateEffects"),
    ] {
        assert!(
            staying.contains(&(scope.to_string(), reason.to_string())),
            "{scope} {reason} not reached: {staying:?}"
        );
    }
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
                    // BT-6019: a loop the guard put back on `StateAcc` under a
                    // label no lifted-guard check names (`ControlFlowMutations`,
                    // the default of `diagnose_guard_failure`) is rejected by the
                    // unexpected-reason check instead: still `StateAcc` again.
                    if report.contains("StateAccLoopForLiftedGuard") {
                        cond_write_rejected += 1;
                    } else {
                        assert!(
                            report.contains("StateAccLoopForUnexpectedReason"),
                            "{report}"
                        );
                        cond_write_state_acc_again += 1;
                    }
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
                // BT-6019: the verifier now rejects that loop itself (a cell
                // scope's `StateAcc` loop may only carry the reasons that stay),
                // and a rejected cell never reaches `modes`; either outcome
                // shows the loop is back on `StateAcc`.
                if let Some(report) = verifier_report(&src, Some(Fault::KeepCellLoopGuards)) {
                    assert!(
                        report.contains("StateAccLoopForUnexpectedReason"),
                        "{:?} {:?}: {report}\n{}",
                        cell.scope,
                        cell.effect,
                        cell.method
                    );
                } else {
                    let guarded = modes(&src, Some(Fault::KeepCellLoopGuards));
                    assert!(
                        guarded.iter().any(|(_, m)| m.starts_with("StateAcc")),
                        "{:?} {:?}: {guarded:?}\n{}",
                        cell.scope,
                        cell.effect,
                        cell.method
                    );
                }
                let lifted = modes(&src, None);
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
    // self-send (that guard was lifted), nor (BT-6096) for a field write
    // (BT-6095 lifted the nested-counted-loop guard).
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

    // BT-6096: a value-type field write in a fold no longer sends it to `StateAcc`: it is a
    // tuple-accumulator fold carrying `Self` in the `{Acc, Self}` wrapper (proved over a
    // grid in `value_type_fold_family_corpus.rs`).
    let src = module(
        Scope::ValueType,
        "  run =>\n    acc := 0\n    #(1, 2, 3) do: [:x | acc := acc + x. self.total := self.total + x]\n    acc\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(!found.is_empty(), "{found:?}");
    assert!(found.iter().all(|(_, m)| m == "TupleAcc"), "{found:?}");

    // BT-6095: a nested counted loop mutating an outer local no longer sends
    // the outer loop to `StateAcc` in a value type (was bt2363).
    let src = module(
        Scope::ValueType,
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

/// BT-6033 family E: fold forms whose body *ends* in a destructure, so the
/// destructure is the value the fold gathers (`{s}` is the leading effect).
const DESTRUCTURE_LAST: &[&str] = &[
    "#(1, 3) do: [:x | {s}. #(_a, _b) := #(x, acc)]",
    "#(1, 3) collect: [:x | {s}. #(_a, _b) := #(x, acc)]",
    "#(1, 3) inject: 0 into: [:a :x | {s}. #(_p, _q) := #(x, a)]",
    "#(1, 3) select: [:x | {s}. #(_a, _b) := #(x, acc)]",
    "#(1, 3) detect: [:x | {s}. #(_a, _b) := #(x, acc)]",
    "#(1, 3) reject: [:x | {s}. #(_a, _b) := #(x, acc)]",
];

/// The leading effects of a destructure-last body; each writes `acc`.
const DESTRUCTURE_LEADS: &[&str] = &[
    "acc := acc + x",
    "acc := acc + (self weigh: x)",
    "x > acc ifTrue: [acc := x]",
];

fn destructure_cells(scopes: &[Scope]) -> Vec<Cell> {
    let mut out = Vec::new();
    for &scope in scopes {
        for (f, form) in DESTRUCTURE_LAST.iter().enumerate() {
            for (e, lead) in DESTRUCTURE_LEADS.iter().enumerate() {
                out.push(Cell {
                    scope,
                    effect: Effect::NestedListOp,
                    method: method(scope, &format!("destr{f}x{e}"), form, lead),
                });
            }
        }
    }
    out
}

/// Proof 1 (BT-6033 E): every destructure-last cell compiles through the
/// verifier and `erlc`, in every scope (a value type included).
#[test]
fn destructure_last_grid_compiles_through_verifier_and_erlc() {
    let scopes = [
        Scope::ActorMethod,
        Scope::ActorClosure,
        Scope::ClassMethod,
        Scope::ValueType,
    ];
    let all = destructure_cells(&scopes);
    let mut rows = Vec::new();
    for scope in scopes {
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

/// Proof 2 (BT-6033 E): no destructure-last fold is `StateAcc` in any scope.
#[test]
fn destructure_last_folds_are_not_state_acc() {
    let mut folds = 0;
    for cell in destructure_cells(&[
        Scope::ActorMethod,
        Scope::ActorClosure,
        Scope::ClassMethod,
        Scope::ValueType,
    ]) {
        let src = module(cell.scope, &cell.method);
        let found = modes(&src, None);
        assert!(
            found.iter().all(|(_, m)| !m.starts_with("StateAcc")),
            "{:?}: {found:?}\n{}",
            cell.scope,
            cell.method
        );
        folds += found.len();
    }
    assert!(folds > 50, "{folds} folds seen: the grid is vacuous");
}

/// Proof 3 (BT-6033 C and E): with the retired mirror put back
/// (`KeepListOpFallbackMirror`) the verifier rejects the loops it sends to
/// `StateAcc` (`StateAccLoopForLiftedGuard`): the check that fails on the repro
/// before the change. Both families are counted, so the proof is not vacuous.
#[test]
fn pre_fix_list_op_mirror_is_rejected_by_the_verifier() {
    let mut nested_rejected = 0;
    for cell in cells(CELL_SCOPES)
        .into_iter()
        .filter(|c| c.effect == Effect::NestedListOp)
    {
        let src = module(cell.scope, &cell.method);
        if let Some(report) = verifier_report(&src, Some(Fault::KeepListOpFallbackMirror)) {
            assert!(
                report.contains("StateAccLoopForLiftedGuard"),
                "{:?}: {report}\n{}",
                cell.scope,
                cell.method
            );
            nested_rejected += 1;
        }
        // And off the fault the loop is not rejected and not `StateAcc`.
        assert_eq!(verifier_report(&src, None), None);
    }
    assert!(
        nested_rejected > 20,
        "{nested_rejected} nested-list-op cells rejected"
    );

    let mut destructure_rejected = 0;
    for cell in destructure_cells(CELL_SCOPES) {
        let src = module(cell.scope, &cell.method);
        if let Some(report) = verifier_report(&src, Some(Fault::KeepListOpFallbackMirror)) {
            assert!(
                report.contains("StateAccLoopForLiftedGuard"),
                "{:?}: {report}\n{}",
                cell.scope,
                cell.method
            );
            destructure_rejected += 1;
        }
    }
    assert!(
        destructure_rejected > 20,
        "{destructure_rejected} destructure-last cells rejected"
    );
}

/// Proof 4 (BT-6033, REPL): a REPL input's loops thread bindings, not
/// locals, so none is ever `DirectParams` and a nested fold can never sit under
/// one; and neither retired label appears. Every nested-list-op effect of the
/// grid and every destructure-last form is compiled as a REPL input (verifier
/// on); the answers are `tests/repl-protocol/cases/bt6033_nested_list_ops.btscript`.
#[test]
fn repl_loops_are_never_direct_params_over_a_nested_fold() {
    let mut inputs: Vec<String> = Vec::new();
    for lp in LOOPS {
        for (kind, text) in EFFECTS {
            if matches!(kind, Effect::NestedListOp | Effect::NestedTier2) {
                let body = lp.replace("{s}", text);
                inputs.push(format!("acc := 0.\n{body}.\nacc\n"));
            }
        }
    }
    for form in DESTRUCTURE_LAST {
        for lead in DESTRUCTURE_LEADS {
            let body = form.replace("{s}", lead);
            inputs.push(format!("acc := 0.\n{body}.\nacc\n"));
        }
    }
    let mut loops = 0;
    for src in &inputs {
        let (result, lines) = capture(|| super::ensure_relay_corpus::compile_repl(src));
        if let Err(e) = result {
            // A form the REPL itself rejects (parse) is not a counterexample.
            assert!(e.starts_with("parse error"), "{src}: {e}");
            continue;
        }
        for line in &lines {
            loops += 1;
            let mode = line.split("mode=").nth(1).unwrap_or("").trim();
            assert!(
                !mode.starts_with("DirectParams") && !is_lifted_reason(mode),
                "{src}: {line}"
            );
        }
    }
    assert!(loops > 100, "{loops} REPL loops seen: the grid is vacuous");
}

/// BT-6033 tripwire: the one scope with no guard left is a non-cell,
/// non-value-type, non-REPL `Actor` context (code compiled with no method
/// selector, e.g. a `state:` default). No loop compiles there today, nested or
/// not (`generate_expression: a state-threading construct answered a carrier`),
/// so a `DirectParams` loop over a `StateAcc` fold cannot be built in it. If a
/// loop in a `state:` default starts to compile, this fails: add the
/// scope to the census above (and a guard if a pairing shows up).
#[test]
fn loops_do_not_compile_in_a_state_default_so_the_unguarded_scope_has_none() {
    for body in [
        "acc := 0. 1 to: 3 do: [:i | acc := acc + i]. acc",
        "acc := 0. #(1, 2) do: [:x | acc := acc + x]. acc",
        "acc := 0. 1 to: 3 do: [:i | #(1, 2) do: [:x | x > acc ifTrue: [acc := x]]]. acc",
    ] {
        let src = format!(
            "Actor subclass: P\n  state: m = ([:items | {body}] value: #(1, 2))\n\n  get => self.m\n"
        );
        let report = verifier_report(&src, None)
            .unwrap_or_else(|| panic!("a loop in a state default now compiles; census it:\n{src}"));
        assert!(
            report.contains("a state-threading construct answered a carrier"),
            "{report}"
        );
    }
}

/// Proof 2b (BT-6033, value type): the same pairing census for a value type,
/// the scope the retired `nested_non_producer_map_acc_list_op` branch was for.
/// A method with a nested list op (tier-2 inner folds included) never holds a
/// `DirectParams` loop beside a `StateAcc` one, and none carries a retired label.
///
/// Like Proof 2's pairing check, this is per method, not per nesting: it is
/// sound only because each module here holds a single probe method. A
/// multi-method refactor must scope the check to one loop nest.
#[test]
fn value_type_nested_list_ops_never_pair_state_acc_under_direct_params() {
    let mut seen = 0;
    for cell in cells(&[Scope::ValueType])
        .into_iter()
        .filter(|c| matches!(c.effect, Effect::NestedListOp | Effect::NestedTier2))
    {
        let src = module(cell.scope, &cell.method);
        let found = modes(&src, None);
        let direct = found.iter().any(|(_, m)| m == "DirectParams");
        let state_acc = found.iter().any(|(_, m)| m.starts_with("StateAcc"));
        assert!(!(direct && state_acc), "{found:?}\n{}", cell.method);
        assert!(found.iter().all(|(_, m)| !is_lifted_reason(m)), "{found:?}");
        seen += found.len();
    }
    assert!(
        seen > 50,
        "{seen} value-type loops seen: the grid is vacuous"
    );
}
