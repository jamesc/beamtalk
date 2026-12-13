// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6096: a value-type *letrec* loop (`to:do:`, `to:by:do:`, `timesRepeat:`,
//! `whileTrue:`, `whileFalse:`) whose body writes an outer local **and** a field
//! carries `Self` as a trailing fun parameter next to the locals, in
//! `DirectParams` mode.
//!
//! **The invariant** (`LoopGuards` in `control_flow/plan.rs`,
//! `VerifyError::DirectParamsFamilyNotCarried`): a loop's carried families are
//! those its condition and body produce, in *every* threading mode. A value
//! type's only family is `SelfVt`, the immutable `Self`; a field write rebinds
//! it, so a `DirectParams` loop that advances `Self` has a `Gensym`-seeded
//! `produces` entry for it (the loop's own parameter), hands it on in the
//! recursive call, and hands it back as the exit tuple's third slot, which the
//! loop's consumer reads (`extract_vt_loop_family_slot`).
//!
//! Before the fix the planner guard (`field_writes_need_state`) hid that the
//! lowering was missing: lifting the guard alone built a loop that bound
//! `Self1` and never carried it, `erlc`-clean, and every consumer failed with
//! `badarg` on `element(3, ...)`.
//!
//! **Proofs**, over a generated grid (loop form x body). A loop whose field write sits in a
//! nested construct (a conditional arm) is a structured compile error today
//! (`loop_body_threads_value_self`'s accepted scope limit), so the grid holds bare loops:
//!
//! 1. every program compiles through the debug `ThreadedIr` verifier and
//!    `erlc`, and each loop that writes an outer local is `DirectParams`
//!    (the census; a body with a field write and no local is the
//!    `NoThreadedLocals` shape, a later step);
//! 2. every program, run on a BEAM, observes what a Rust interpreter computes
//!    for the same body: the final `Self` fields, the outer local, and (for a
//!    `^` in the body) the early answer;
//! 3. with the family's loop parameter dropped ([`Fault::DropLetrecFamilyParam`])
//!    the verifier rejects every `DirectParams` cell with
//!    `DirectParamsFamilyNotCarried`: the check that fails before the fix;
//! 4. with the guards put back ([`Fault::KeepValueTypeLoopGuards`]) every such
//!    loop is `StateAcc` again: the lift is what moved them.
//!
//! The grid in proof 2 includes [`condition_programs`]: a `while` whose *condition*
//! reads a field its body writes only ends if the condition sees the carried `Self`.

use super::field_assignment_value_position::VT_HEADER;
use super::value_type_fold_family_corpus::run_probes;
use super::value_type_loop_guard_lift_corpus::modes;
use super::{codegen, verifier_report};
use crate::core_erlang::fault::Fault;

/// One statement of a generated loop body. `e` is the loop's element: the
/// counter of a counted loop, the post-increment `i` of a `while` loop, a
/// constant `2` for `timesRepeat:`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Stmt {
    /// `self.m := self.m + e`
    AddToM,
    /// `self.n := e`
    SetNToE,
    /// `self.m := self.n + e`
    SetMFromN,
    /// `t := t + e` (the outer local the loop threads)
    AddToT,
    /// `self.m + e` (a plain expression, no write)
    ReadM,
    /// `e >= 2 ifTrue: [^self.m + e]`: the method's early answer
    EarlyReturn,
}

const POOL: [Stmt; 6] = [
    Stmt::AddToM,
    Stmt::SetNToE,
    Stmt::SetMFromN,
    Stmt::AddToT,
    Stmt::ReadM,
    Stmt::EarlyReturn,
];

impl Stmt {
    fn source(self) -> &'static str {
        match self {
            Self::AddToM => "self.m := self.m + {e}",
            Self::SetNToE => "self.n := {e}",
            Self::SetMFromN => "self.m := self.n + {e}",
            Self::AddToT => "t := t + {e}",
            Self::ReadM => "self.m + {e}",
            Self::EarlyReturn => "{e} >= 2 ifTrue: [^self.m + {e}]",
        }
    }

    fn writes_a_field(self) -> bool {
        matches!(self, Self::AddToM | Self::SetNToE | Self::SetMFromN)
    }

    /// Runs the statement on `state`; `Some(answer)` is a `^` that ends the method.
    fn run(self, e: i64, state: &mut State) -> Option<i64> {
        match self {
            Self::AddToM => state.m += e,
            Self::SetNToE => state.n = e,
            Self::SetMFromN => state.m = state.n + e,
            Self::AddToT => state.t += e,
            Self::ReadM => {}
            Self::EarlyReturn => {
                if e >= 2 {
                    return Some(state.m + e);
                }
            }
        }
        None
    }
}

#[derive(Clone, Copy, Debug)]
struct State {
    m: i64,
    n: i64,
    t: i64,
}

const START: State = State { m: 7, n: 20, t: 0 };

#[derive(Clone, Copy, Debug)]
enum Kind {
    ToDo,
    ToByDo,
    TimesRepeat,
    WhileTrue,
    WhileFalse,
}

impl Kind {
    const ALL: [Self; 5] = [
        Self::ToDo,
        Self::ToByDo,
        Self::TimesRepeat,
        Self::WhileTrue,
        Self::WhileFalse,
    ];

    /// A `while` loop threads its own counter `i`, so it is a letrec loop
    /// with an outer local whatever its body writes.
    fn threads_a_local_of_its_own(self) -> bool {
        matches!(self, Self::WhileTrue | Self::WhileFalse)
    }

    fn source(self, body: &[Stmt]) -> String {
        let stmts = |e: &str| {
            body.iter()
                .map(|s| s.source().replace("{e}", e))
                .collect::<Vec<_>>()
                .join(". ")
        };
        match self {
            // `e` is the block parameter.
            Self::ToDo => format!("1 to: 3 do: [:e | {}]", stmts("e")),
            Self::ToByDo => format!("1 to: 3 by: 1 do: [:e | {}]", stmts("e")),
            // `e` is a constant outer local (read, never written).
            Self::TimesRepeat => format!("e := 2\n    3 timesRepeat: [{}]", stmts("e")),
            Self::WhileTrue => format!(
                "i := 0\n    [i < 3] whileTrue: [i := i + 1. {}]",
                stmts("i")
            ),
            Self::WhileFalse => format!(
                "i := 0\n    [i >= 3] whileFalse: [i := i + 1. {}]",
                stmts("i")
            ),
        }
    }

    /// The elements `e` takes, one per iteration.
    fn elements(self) -> &'static [i64] {
        match self {
            Self::ToDo | Self::ToByDo | Self::WhileTrue | Self::WhileFalse => &[1, 2, 3],
            Self::TimesRepeat => &[2, 2, 2],
        }
    }

    /// The final state, or the early `^` answer.
    fn oracle(self, from: State, body: &[Stmt]) -> Result<State, i64> {
        let mut state = from;
        for e in self.elements() {
            for stmt in body {
                if let Some(answer) = stmt.run(*e, &mut state) {
                    return Err(answer);
                }
            }
        }
        Ok(state)
    }
}

/// Every body of one or two pool statements with a field write, plus hand-picked
/// longer ones interleaving reads, writes, the outer local and the early answer.
fn bodies() -> Vec<Vec<Stmt>> {
    let mut out: Vec<Vec<Stmt>> = Vec::new();
    for a in POOL {
        out.push(vec![a]);
        for b in POOL {
            out.push(vec![a, b]);
        }
    }
    out.push(vec![Stmt::AddToM, Stmt::AddToT, Stmt::SetNToE, Stmt::ReadM]);
    out.push(vec![Stmt::SetNToE, Stmt::SetMFromN, Stmt::AddToM]);
    out.push(vec![
        Stmt::AddToT,
        Stmt::AddToM,
        Stmt::AddToT,
        Stmt::SetMFromN,
        Stmt::EarlyReturn,
    ]);
    out.retain(|body| body.iter().any(|s| s.writes_a_field()));
    out
}

struct Program {
    name: String,
    method: String,
    /// The printed observation (`~w`) the program must answer.
    expected: String,
    /// The loop is a `DirectParams` letrec: it writes an outer local.
    direct: bool,
}

/// What runs before the loop. A loop that does not start from the method's
/// first `Self` version (`Self1`, `Self2`, ...) is the case the seed rebase
/// (`rebase_loop_seed`) exists for: the fun parameter, the outer argument
/// and a `while` condition's read must all name the same live version.
#[derive(Clone, Copy, Debug)]
enum Before {
    /// The loop is the method's first `Self` writer (`Self` is version 0).
    Nothing,
    /// A field write first, so the loop starts from a later `Self` version.
    FieldWrite,
    /// The same loop twice back to back: the second starts from the first's result.
    SameLoopTwice,
}

impl Before {
    const ALL: [Self; 3] = [Self::Nothing, Self::FieldWrite, Self::SameLoopTwice];

    fn setup(self, lp: &str) -> String {
        match self {
            Self::Nothing => lp.to_string(),
            Self::FieldWrite => format!("self.m := self.m + 1\n    {lp}"),
            Self::SameLoopTwice => format!("{lp}\n    {lp}"),
        }
    }

    /// The oracle for one loop (`run`: its final state, or its early `^`
    /// answer, from a given start) after this setup.
    fn oracle(self, run: impl Fn(State) -> Result<State, i64>) -> Result<State, i64> {
        match self {
            Self::Nothing => run(START),
            Self::FieldWrite => run(State {
                m: START.m + 1,
                ..START
            }),
            Self::SameLoopTwice => run(run(START)?),
        }
    }
}

fn grid_programs() -> Vec<Program> {
    let mut out = Vec::new();
    for kind in Kind::ALL {
        for body in bodies() {
            for before in Before::ALL {
                let name = format!("probe{}", out.len());
                let lp = before.setup(&kind.source(&body));
                let method =
                    format!("  {name} =>\n    t := 0\n    {lp}\n    #(self.m, self.n, t)\n");
                let expected = match before.oracle(|from| kind.oracle(from, &body)) {
                    Ok(end) => format!("[{},{},{}]", end.m, end.n, end.t),
                    Err(answer) => answer.to_string(),
                };
                let direct = kind.threads_a_local_of_its_own() || body.contains(&Stmt::AddToT);
                out.push(Program {
                    name,
                    method,
                    expected,
                    direct,
                });
            }
        }
    }
    out
}

/// Bodies that always raise `m` (so a loop on `m` ends), for the field-reading
/// conditions of [`condition_programs`].
fn condition_bodies() -> Vec<Vec<Stmt>> {
    vec![
        vec![Stmt::AddToM],
        vec![Stmt::AddToM, Stmt::AddToT],
        vec![Stmt::AddToT, Stmt::AddToM],
        vec![Stmt::SetMFromN],
        vec![Stmt::AddToM, Stmt::EarlyReturn],
        vec![Stmt::SetNToE, Stmt::AddToM, Stmt::ReadM],
    ]
}

/// The final state (or early answer) of a `while` loop on `m` from `from`:
/// both `[self.m < 20] whileTrue:` and `[self.m >= 20] whileFalse:` run while
/// `m < 20`, until the condition ends the loop.
fn condition_oracle(from: State, body: &[Stmt]) -> Result<State, i64> {
    let mut state = from;
    let mut i = 0;
    while state.m < 20 && i < 50 {
        i += 1;
        for stmt in body {
            if let Some(answer) = stmt.run(i, &mut state) {
                return Err(answer);
            }
        }
    }
    assert!(i < 50, "the oracle loop must end");
    Ok(state)
}

/// A `while` loop whose *condition reads a field the body writes*, from every
/// [`Before`] start (so a loop that begins at a later `Self` version too): the
/// condition must see the iteration's carried `Self`, not the pre-loop one
/// (a stale read never ends the loop). `negate` is `whileFalse:`.
fn condition_programs(first_index: usize) -> Vec<Program> {
    let mut out = Vec::new();
    for negate in [false, true] {
        for body in condition_bodies() {
            for before in Before::ALL {
                let name = format!("probe{}", first_index + out.len());
                let stmts = body
                    .iter()
                    .map(|s| s.source().replace("{e}", "i"))
                    .collect::<Vec<_>>()
                    .join(". ");
                let head = if negate {
                    "[self.m >= 20] whileFalse:"
                } else {
                    "[self.m < 20] whileTrue:"
                };
                let lp = before.setup(&format!("i := 0\n    {head} [i := i + 1. {stmts}]"));
                let method =
                    format!("  {name} =>\n    t := 0\n    {lp}\n    #(self.m, self.n, t)\n");
                let expected = match before.oracle(|from| condition_oracle(from, &body)) {
                    Ok(end) => format!("[{},{},{}]", end.m, end.n, end.t),
                    Err(answer) => answer.to_string(),
                };
                out.push(Program {
                    name,
                    method,
                    expected,
                    direct: true,
                });
            }
        }
    }
    out
}

fn programs() -> Vec<Program> {
    let mut out = grid_programs();
    let conditions = condition_programs(out.len());
    out.extend(conditions);
    out
}

fn module(programs: &[Program]) -> String {
    let methods: Vec<&str> = programs.iter().map(|p| p.method.as_str()).collect();
    format!("{VT_HEADER}\n{}", methods.join("\n"))
}

/// Proofs 1 and 2: the grid compiles through the verifier and `erlc`, each
/// local-writing loop is `DirectParams`, and every program agrees with the
/// oracle when run.
#[test]
fn generated_field_writing_letrec_loops_are_direct_params_and_agree_with_the_oracle() {
    let programs = programs();
    assert!(
        programs.len() >= 150,
        "only {} generated programs: the corpus has thinned out",
        programs.len()
    );
    // Census: no local-writing loop is `StateAcc`; the rest stay the
    // `NoThreadedLocals` shape.
    for p in &programs {
        let found = modes(&module(std::slice::from_ref(p)), None);
        assert!(!found.is_empty(), "no loop seen in\n{}", p.method);
        for (meth, mode) in &found {
            if p.direct {
                assert_eq!(mode, "DirectParams", "{meth}\n{}", p.method);
            } else {
                assert_eq!(mode, "StateAcc:NoThreadedLocals", "{meth}\n{}", p.method);
            }
        }
    }

    assert_agree_with_the_oracle(&programs);
}

/// Compiles `programs` through the debug verifier and `erlc`, runs each on a BEAM
/// and asserts every observation equals its oracle's.
fn assert_agree_with_the_oracle(programs: &[Program]) {
    let src = module(programs);
    super::assert_parses(&src);
    // Debug codegen: the `ThreadedIr` verifier is on and panics on any finding.
    let core = codegen(&src);
    let names: Vec<String> = programs.iter().map(|p| p.name.clone()).collect();
    let self_map = format!("#{{m => {}, n => {}}}", START.m, START.n);
    let Some(observed) = run_probes(&core, &names, &self_map) else {
        // `run_probes` already failed (CI) or noted the skip (local).
        return;
    };
    let mismatches: Vec<String> = programs
        .iter()
        .filter(|p| observed.get(&p.name) != Some(&p.expected))
        .map(|p| {
            format!(
                "{}: expected {}, ran to {:?}\n{}",
                p.name,
                p.expected,
                observed.get(&p.name),
                p.method
            )
        })
        .collect();
    assert!(
        mismatches.is_empty(),
        "{} of {} generated letrec programs disagree with the oracle:\n\n{}",
        mismatches.len(),
        programs.len(),
        mismatches.join("\n")
    );
}

/// A nested *read* of `Self` after a top-level write must see the iteration's
/// `Self`, not the loop parameter or the pre-loop one (nested writes are
/// rejected, nested reads are not).
#[test]
fn a_nested_fold_reading_self_after_a_write_sees_the_iterations_self() {
    let method = |name: &str, lp: &str| Program {
        name: name.to_string(),
        method: format!("  {name} =>\n    t := 0\n    {lp}\n    #(self.m, self.n, t)\n"),
        // m: 7 -> 8 -> 10 -> 13; t sums m after each write: 8 + 10 + 13.
        expected: "[13,20,31]".to_string(),
        direct: true,
    };
    let programs = [method(
        "probe0",
        "1 to: 3 do: [:e | self.m := self.m + e. #(1) do: [:x | t := t + self.m]]",
    )];
    // The outer loop is the `DirectParams` letrec this test is about.
    for p in &programs {
        let found = modes(&module(std::slice::from_ref(p)), None);
        assert!(
            found.iter().any(|(_, mode)| mode == "DirectParams"),
            "{found:?}\n{}",
            p.method
        );
    }
    assert_agree_with_the_oracle(&programs);
}

/// Proof 3: dropping the family's loop parameter is the verifier's catch, in
/// every `DirectParams` cell (the check that fails before the fix).
#[test]
fn dropping_the_family_parameter_of_a_direct_params_loop_is_rejected() {
    let mut rejected = 0;
    for p in programs().iter().filter(|p| p.direct) {
        let report = verifier_report(
            &module(std::slice::from_ref(p)),
            Some(Fault::DropLetrecFamilyParam),
        );
        match report {
            Some(report) => {
                assert!(
                    report.contains("DirectParamsFamilyNotCarried"),
                    "{report}\n{}",
                    p.method
                );
                rejected += 1;
            }
            None => panic!("not rejected:\n{}", p.method),
        }
    }
    assert!(
        rejected > 60,
        "{rejected} cells rejected: the grid is vacuous"
    );
}

/// Proof 4: with the guards put back every `DirectParams` cell is `StateAcc`
/// again, so the lift is what moved them.
#[test]
fn pre_fix_guards_send_every_field_writing_letrec_loop_to_state_acc() {
    let mut regressed = 0;
    for p in programs().iter().filter(|p| p.direct) {
        let found = modes(
            &module(std::slice::from_ref(p)),
            Some(Fault::KeepValueTypeLoopGuards),
        );
        assert!(
            found.iter().all(|(_, m)| m.starts_with("StateAcc")),
            "{found:?}\n{}",
            p.method
        );
        regressed += 1;
    }
    assert!(regressed > 60, "{regressed} cells: the grid is vacuous");
}
