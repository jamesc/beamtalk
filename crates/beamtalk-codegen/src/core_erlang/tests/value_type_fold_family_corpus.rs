// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3827: a value-type `do:` / `collect:` / `inject:into:` whose body writes a field carries
//! `Self` through the fold accumulator (`FoldFamilySlots`). Two proofs over generated corpora,
//! not the repro:
//!
//! 1. **The verifier invariant.** `FoldFamilyNotCarried`: a fold lambda body that advances `Self`
//!    must end in the `Return` that hands the chain's last version out through the accumulator.
//!    The corpus is every fold-writing position of `field_assignment_value_position.rs` x every
//!    statement-level shape; each compiles unbroken with a silent verifier, and with the lambda's
//!    `Return` deliberately dropped ([`Fault::DropFoldFamilySlot`]) the verifier must
//!    report it. (Before the lowering threaded the family the same body was a structured
//!    rejection, so there was no output to check; dropping the `Return` reproduces what lifting
//!    that rejection alone would have emitted.)
//! 2. **Execution against an oracle.** [`oracle_programs`] generates fold bodies from a small
//!    statement pool (field writes reading fields and the element, an outer local, a plain
//!    expression), in every fold kind and three value positions. The module is compiled with the
//!    debug verifier on, through `erlc`, and each probe is *run*; its observed `(m, n, t, value)`
//!    must equal what a Rust interpreter computes. A write the lowering drops, or applies in the
//!    wrong order, fails here although it compiles.
//! 3. **Conditional arms carry the fold's `Self` out (BT-3844, BT-3854, BT-3912).** The same
//!    generated fold bodies, placed in a conditional arm — plain or local-threading,
//!    `ifTrue:` / `ifFalse:` / `ifTrue:ifFalse:` (either or both arms), as an arm statement, an
//!    arm assignment or the arm's value, with the conditional as a statement, the method's last
//!    statement or an assigned value ([`arm_programs`]). The arm is a frame whose fold is a
//!    producer, so every program compiles with a silent verifier and, run on a BEAM, agrees with
//!    an oracle (taken arm: the fold's state; other arm / passthrough: `START`).

use super::field_assignment_value_position::{
    VT_FOLD_REJECTING_SHAPES, VT_HEADER, VT_POSITIONS, VT_SHAPES, is_fold_writing_position,
};
use super::{assert_chunks_cover, chunk, codegen, verifier_report};
use crate::core_erlang::control_flow::SoloBoolean;
use crate::core_erlang::fault::Fault;
use crate::core_erlang::{CodegenOptions, generate_module_surfacing_verifier};

/// `(case name, program)` for every statement-level shape x every fold-writing position.
fn verifier_programs() -> Vec<(String, String)> {
    let mut out = Vec::new();
    for (shape_name, shape, may_reject) in VT_SHAPES {
        if *may_reject || VT_FOLD_REJECTING_SHAPES.contains(shape_name) {
            continue;
        }
        for (i, (position_name, position)) in VT_POSITIONS.iter().enumerate() {
            if !is_fold_writing_position(position) {
                continue;
            }
            let stmt = position.replace("EXPR", "(self.n := 5)");
            out.push((
                format!("{shape_name} / {position_name}"),
                format!(
                    "{VT_HEADER}\n  probe{i} =>\n{}",
                    shape.replace("STMT", &stmt)
                ),
            ));
        }
    }
    out
}

#[test]
fn the_verifier_corpus_covers_every_fold_selector_in_every_statement_shape() {
    let positions: Vec<&str> = VT_POSITIONS
        .iter()
        .filter(|(_, template)| is_fold_writing_position(template))
        .map(|(name, _)| *name)
        .collect();
    let shapes = VT_SHAPES
        .iter()
        .filter(|(name, _, may_reject)| !may_reject && !VT_FOLD_REJECTING_SHAPES.contains(name))
        .count();
    for selector in ["do:", "collect:", "inject:"] {
        assert!(
            positions
                .iter()
                .any(|name| name.starts_with(&selector[..selector.len() - 1])),
            "no fold-writing position exercises `{selector}`: {positions:?}"
        );
    }
    assert!(
        positions.len() >= 10 && shapes >= 3,
        "{} positions x {shapes} shapes: the corpus has thinned out",
        positions.len()
    );
    assert_eq!(verifier_programs().len(), positions.len() * shapes);
}

#[test]
fn every_unbroken_field_writing_fold_compiles_with_a_silent_verifier() {
    let failures: Vec<String> = verifier_programs()
        .into_iter()
        .filter_map(|(name, src)| {
            verifier_report(&src, None).map(|report| format!("{name}: {report}\n{src}"))
        })
        .collect();
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

#[test]
fn a_fold_lambda_that_drops_its_self_return_is_reported_for_every_program() {
    let mut unreported = Vec::new();
    for (name, src) in verifier_programs() {
        match verifier_report(&src, Some(Fault::DropFoldFamilySlot)) {
            Some(report) if report.contains("FoldFamilyNotCarried") => {}
            Some(report) => unreported.push(format!("{name}: wrong report: {report}\n{src}")),
            None => unreported.push(format!("{name}: compiled without a report\n{src}")),
        }
    }
    assert!(unreported.is_empty(), "{}", unreported.join("\n\n"));
}

// ── Execution against an oracle ─────────────────────────────────────────────────────────────

/// One statement of a generated fold body.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Stmt {
    /// `self.m := self.m + e`
    AddToM,
    /// `self.n := e`
    SetNToE,
    /// `self.m := self.n + e`
    SetMFromN,
    /// `t := t + e` (an outer local the fold also threads)
    AddToT,
    /// `self.m + e` (a plain expression, no write)
    ReadM,
    /// `e >= 2 ifTrue: [^self.m + e]`: the method answers early from inside the fold
    /// (BT-6096: the `do:` + local + field write + `^` shape). Not in [`POOL`]: the
    /// early-return programs ([`early_return_programs`]) add it.
    EarlyReturn,
}

const POOL: [Stmt; 5] = [
    Stmt::AddToM,
    Stmt::SetNToE,
    Stmt::SetMFromN,
    Stmt::AddToT,
    Stmt::ReadM,
];

impl Stmt {
    fn source(self) -> &'static str {
        match self {
            Self::AddToM => "self.m := self.m + e",
            Self::SetNToE => "self.n := e",
            Self::SetMFromN => "self.m := self.n + e",
            Self::AddToT => "t := t + e",
            Self::ReadM => "self.m + e",
            Self::EarlyReturn => "e >= 2 ifTrue: [^self.m + e]",
        }
    }

    fn writes_a_field(self) -> bool {
        matches!(self, Self::AddToM | Self::SetNToE | Self::SetMFromN)
    }

    /// Runs the statement on `state`: its value, or `Err(answer)` for a `^` that ends the
    /// method.
    fn run(self, e: i64, state: &mut State) -> Result<i64, i64> {
        Ok(match self {
            Self::AddToM => {
                state.m += e;
                state.m
            }
            Self::SetNToE => {
                state.n = e;
                e
            }
            Self::SetMFromN => {
                state.m = state.n + e;
                state.m
            }
            Self::AddToT => {
                state.t += e;
                state.t
            }
            Self::ReadM => state.m + e,
            Self::EarlyReturn => {
                if e >= 2 {
                    return Err(state.m + e);
                }
                0
            }
        })
    }
}

#[derive(Clone, Copy, Debug)]
struct State {
    m: i64,
    n: i64,
    t: i64,
}

#[derive(Clone, Copy, Debug)]
enum Kind {
    Do,
    Collect,
    Inject,
}

const ELEMENTS: [i64; 3] = [1, 2, 3];
const START: State = State { m: 7, n: 20, t: 0 };

impl Kind {
    fn source(self, body: &[Stmt]) -> String {
        let stmts: Vec<&str> = body.iter().map(|s| s.source()).collect();
        match self {
            Self::Do => format!("#(1, 2, 3) do: [:e | {}]", stmts.join(". ")),
            Self::Collect => format!("#(1, 2, 3) collect: [:e | {}]", stmts.join(". ")),
            // The accumulator is the last statement's value plus the element, so the fold's
            // answer depends on every statement having run in order.
            Self::Inject => format!(
                "#(1, 2, 3) inject: 0 into: [:a :e | {}. a + e]",
                stmts.join(". ")
            ),
        }
    }

    /// The Erlang term the fold answers, as `~w` prints it, and the final state.
    fn oracle(self, from: State, body: &[Stmt]) -> Result<(String, State), i64> {
        let mut state = from;
        let mut collected: Vec<i64> = Vec::new();
        let mut acc = 0;
        for e in ELEMENTS {
            let mut last = 0;
            for stmt in body {
                last = stmt.run(e, &mut state)?;
            }
            match self {
                Self::Do => {}
                Self::Collect => collected.push(last),
                Self::Inject => acc += e,
            }
        }
        let value = match self {
            Self::Do => "nil".to_string(),
            Self::Collect => format!("{collected:?}").replace(' ', ""),
            Self::Inject => acc.to_string(),
        };
        Ok((value, state))
    }
}

#[derive(Clone, Copy, Debug)]
enum Position {
    /// `FOLD.` as a statement, then `r := nil`.
    Statement,
    /// `r := FOLD.`
    Assigned,
    /// `r := #(1, FOLD).`
    ListElement,
}

impl Position {
    const ALL: [Self; 3] = [Self::Statement, Self::Assigned, Self::ListElement];

    fn wrap(self, fold: &str) -> String {
        match self {
            Self::Statement => format!("{fold}.\n    r := nil"),
            Self::Assigned => format!("r := {fold}"),
            Self::ListElement => format!("r := #(1, {fold})"),
        }
    }

    fn value(self, fold_value: &str) -> String {
        match self {
            Self::ListElement => format!("[1,{fold_value}]"),
            Self::Statement => "nil".to_string(),
            Self::Assigned => fold_value.to_string(),
        }
    }
}

/// Every body of one or two pool statements with at least one field write, plus three longer
/// hand-picked ones that interleave reads, writes and the outer local.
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
    ]);
    out.retain(|body| body.iter().any(|s| s.writes_a_field()));
    out
}

/// `(probe name, fold source, expected observation)` for every generated program. The
/// observation is the method's answer `#(m, n, t, r)` printed with `~w`.
fn oracle_programs() -> Vec<(String, String, String)> {
    let mut out = Vec::new();
    for kind in [Kind::Do, Kind::Collect, Kind::Inject] {
        for body in bodies() {
            for position in Position::ALL {
                let name = format!("probe{}", out.len());
                let fold = kind.source(&body);
                let method = format!(
                    "  {name} =>\n    t := 0\n    {}\n    #(self.m, self.n, t, r)\n",
                    position.wrap(&fold)
                );
                let (value, end) = kind
                    .oracle(START, &body)
                    .expect("pool bodies hold no early return");
                let expected =
                    format!("[{},{},{},{}]", end.m, end.n, end.t, position.value(&value));
                out.push((name, method, expected));
            }
        }
    }
    out
}

// ── Tuple-accumulator folds carrying `Self` (BT-6096) ───────────────────────────────────────

/// What runs before the fold (as in `value_type_letrec_self_corpus.rs`): a fold that does not
/// start from the method's first `Self` version, and one that follows another fold.
#[derive(Clone, Copy, Debug)]
enum Before {
    Nothing,
    FieldWrite,
    SameFoldTwice,
}

impl Before {
    const ALL: [Self; 3] = [Self::Nothing, Self::FieldWrite, Self::SameFoldTwice];

    fn setup(self, fold: &str) -> String {
        match self {
            Self::Nothing => fold.to_string(),
            Self::FieldWrite => format!("self.m := self.m + 1\n    {fold}"),
            Self::SameFoldTwice => format!("{fold}\n    {fold}"),
        }
    }

    /// The final state, or the early `^` answer.
    fn oracle(self, kind: Kind, body: &[Stmt]) -> Result<State, i64> {
        let run = |from| kind.oracle(from, body).map(|(_, end)| end);
        match self {
            Self::Nothing => run(START),
            Self::FieldWrite => run(State {
                m: START.m + 1,
                ..START
            }),
            Self::SameFoldTwice => run(run(START)?),
        }
    }
}

/// Bodies of one or two pool statements, or an early return, that write a field, plus longer
/// hand-picked ones with an outer local and a `^`: every shape the fold carries `Self` through
/// the tuple accumulator.
fn early_return_bodies() -> Vec<Vec<Stmt>> {
    let mut out: Vec<Vec<Stmt>> = Vec::new();
    for a in POOL.into_iter().chain([Stmt::EarlyReturn]) {
        for b in POOL.into_iter().chain([Stmt::EarlyReturn]) {
            out.push(vec![a, b]);
        }
    }
    out.push(vec![Stmt::AddToT, Stmt::AddToM, Stmt::EarlyReturn]);
    out.push(vec![
        Stmt::AddToM,
        Stmt::AddToT,
        Stmt::EarlyReturn,
        Stmt::SetNToE,
    ]);
    out.retain(|body| body.iter().any(|s| s.writes_a_field()));
    out.retain(|body| body.contains(&Stmt::EarlyReturn) || body.contains(&Stmt::AddToT));
    out
}

struct TupleAccProgram {
    name: String,
    method: String,
    expected: String,
    /// The fold writes an outer local, so it is a tuple-accumulator fold.
    has_local: bool,
}

fn tuple_acc_programs() -> Vec<TupleAccProgram> {
    let mut out = Vec::new();
    for kind in [Kind::Do, Kind::Collect, Kind::Inject] {
        for body in early_return_bodies() {
            for before in Before::ALL {
                let name = format!("probe{}", out.len());
                let fold = before.setup(&kind.source(&body));
                let method = format!(
                    "  {name} =>\n    t := 0\n    {fold}\n    r := nil\n    #(self.m, self.n, t, r)\n"
                );
                let expected = match before.oracle(kind, &body) {
                    Ok(end) => format!("[{},{},{},nil]", end.m, end.n, end.t),
                    Err(answer) => answer.to_string(),
                };
                out.push(TupleAccProgram {
                    name,
                    method,
                    expected,
                    has_local: body.contains(&Stmt::AddToT),
                });
            }
        }
    }
    out
}

fn tuple_acc_module(programs: &[TupleAccProgram]) -> String {
    let methods: Vec<&str> = programs.iter().map(|p| p.method.as_str()).collect();
    format!("{VT_HEADER}\n{}", methods.join("\n"))
}

/// A value-type fold that writes an outer local and a field is a `TupleAcc` fold carrying
/// `Self` in the `{Acc, Self}` wrapper, whatever else its body does (an early `^`
/// included, the shape that used to keep a `do:` on `StateAcc`), starting from any `Self`
/// version; run on a BEAM it agrees with the oracle.
#[test]
fn field_writing_folds_with_an_outer_local_are_tuple_acc_and_agree_with_the_oracle() {
    let programs = tuple_acc_programs();
    assert!(
        programs.len() >= 100,
        "only {} generated programs: the corpus has thinned out",
        programs.len()
    );
    // The census, one program at a time: every fold is `TupleAcc`; BT-6097: a fold with no
    // local carries `Self` alone in the `{Acc, Self}` wrapper.
    let mut tuple_acc = 0;
    for p in &programs {
        let found = super::value_type_loop_guard_lift_corpus::modes(
            &tuple_acc_module(std::slice::from_ref(p)),
            None,
        );
        assert!(!found.is_empty(), "no fold seen in\n{}", p.method);
        for (meth, mode) in &found {
            assert_eq!(mode, "TupleAcc", "{meth}\n{}", p.method);
            tuple_acc += 1;
        }
    }
    assert!(
        tuple_acc > 60,
        "{tuple_acc} tuple-acc folds: the grid is vacuous"
    );

    let src = tuple_acc_module(&programs);
    super::assert_parses(&src);
    // Debug codegen: the `ThreadedIr` verifier is on and panics on any finding.
    let core = codegen(&src);
    let names: Vec<String> = programs.iter().map(|p| p.name.clone()).collect();
    let self_map = format!("#{{m => {}, n => {}}}", START.m, START.n);
    let Some(observed) = run_probes(&core, &names, &self_map) else {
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
        "{} of {} tuple-acc fold programs disagree with the oracle:\n\n{}",
        mismatches.len(),
        programs.len(),
        mismatches.join("\n")
    );
}

/// A field write the fold cannot carry is refused at compile time, never dropped: a keyed
/// dictionary fold (`doWithKey:`: no `Self` slot, `SELF_THREADING_FOLDS` names only the list
/// folds) and a field-writing fold nested in a loop (nothing unpacks the inner fold's `Self`).
/// Both carry an outer local, so lifting the field-write guard moved their plan to
/// `TupleAcc`; this pins that they still get the structured rejection (the same one as with
/// the guards put back), not a silent drop. A dictionary `do:` is the list fold over
/// `to_list`, so it *does* carry `Self`, in the wrapper.
#[test]
fn field_writes_a_fold_cannot_carry_are_refused_not_dropped() {
    use crate::core_erlang::CodeGenError;
    let refused = [
        // a keyed dictionary fold with an outer local and a field write
        "  run =>\n    t := 0\n    d := #{#a => 1}\n    d doWithKey: [:k :v | self.m := self.m + v. t := t + v]\n    t\n",
        // a field-writing fold nested in a counted loop, with an outer local
        "  run =>\n    t := 0\n    1 to: 3 do: [:i | #(1, 2) do: [:x | t := t + x. self.m := t]]\n    t\n",
        // the same nested in a `while` loop
        "  run =>\n    t := 0\n    i := 0\n    [i < 3] whileTrue: [i := i + 1. #(1, 2) do: [:x | t := t + x. self.m := t]]\n    t\n",
    ];
    for method in refused {
        let src = format!("{VT_HEADER}\n{method}");
        for fault in [None, Some(Fault::KeepValueTypeLoopGuards)] {
            let error = match fault {
                Some(f) => crate::core_erlang::fault::with(f, || super::codegen_error(&src)),
                None => super::codegen_error(&src),
            };
            assert!(
                matches!(
                    error,
                    Some(
                        CodeGenError::FieldAssignmentInUnsupportedBlock { .. }
                            | CodeGenError::ValueSelfMutationLostAcrossNestedLoop { .. }
                    )
                ),
                "expected a structured rejection (fault {fault:?}), got {error:?}\n{method}"
            );
        }
    }

    // A dictionary `do:` is the list fold over `to_list`: it carries `Self` in the wrapper.
    let carried = format!(
        "{VT_HEADER}\n  run =>\n    t := 0\n    d := #{{#a => 1}}\n    d do: [:v | self.m := self.m + v. t := t + v]\n    t\n"
    );
    let core = codegen(&carried);
    assert!(
        core.contains("call 'erlang':'element'(2, _FoldAcc"),
        "the dictionary do: must carry Self in the accumulator wrapper:\n{core}"
    );
}

/// With the guards put back (`KeepValueTypeLoopGuards`, the pre-BT-6096 behaviour) every
/// such fold is `StateAcc` again: the lift is what moved them to `TupleAcc`.
#[test]
fn pre_fix_guards_send_every_tuple_acc_fold_with_a_field_write_to_state_acc() {
    let mut regressed = 0;
    for p in tuple_acc_programs().iter().filter(|p| p.has_local) {
        let found = super::value_type_loop_guard_lift_corpus::modes(
            &tuple_acc_module(std::slice::from_ref(p)),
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

/// Dropping the lambda's `Self` return (`DropFoldFamilySlot`) is the verifier's catch in a
/// `TupleAcc` fold too, not only a `StateAcc` one.
#[test]
fn a_tuple_acc_fold_that_drops_its_self_return_is_reported() {
    let mut reported = 0;
    for p in tuple_acc_programs().iter().filter(|p| p.has_local) {
        let report = verifier_report(
            &tuple_acc_module(std::slice::from_ref(p)),
            Some(Fault::DropFoldFamilySlot),
        );
        let report = report.unwrap_or_else(|| panic!("not reported:\n{}", p.method));
        assert!(
            report.contains("FoldFamilyNotCarried"),
            "{report}\n{}",
            p.method
        );
        reported += 1;
    }
    assert!(reported > 60, "{reported} cells: the grid is vacuous");
}

/// Compiles `core` with `erlc`, runs every probe of `probes` against the `Self` map
/// `self_map` (an Erlang map expression, e.g. `#{m => 7, n => 20}`) and answers
/// `probe name -> printed result`. A probe that does not answer within five seconds (a loop
/// whose exit write was dropped) prints `timeout`. `None` without `erlc`/`erl`.
///
/// Shared with `while_condition_carrier_corpus.rs` (BT-4002); the general runner is
/// [`run_erlang_probes`].
pub(super) fn run_probes(
    core: &str,
    probes: &[String],
    self_map: &str,
) -> Option<std::collections::HashMap<String, String>> {
    let module = core_module_name(core);
    let calls: Vec<(String, String)> = probes
        .iter()
        .map(|p| (p.clone(), format!("'{module}':'{p}'(Self)")))
        .collect();
    // `collect:` rebuilds its result with the runtime's `from_list_like/2`, the identity on a
    // list receiver (the only receiver the probes use).
    let stubs = [(
        "beamtalk_collection",
        "-module(beamtalk_collection).\n-export([from_list_like/2]).\nfrom_list_like(_Receiver, List) -> List.\n",
    )];
    run_erlang_probes(&[core], &stubs, &format!("Self = {self_map}"), &calls)
}

/// The module name a generated Core Erlang module declares.
pub(super) fn core_module_name(core: &str) -> String {
    core.strip_prefix("module '")
        .and_then(|rest| rest.split('\'').next())
        .expect("generated Core Erlang starts with its module name")
        .to_string()
}

/// Compiles each module of `cores` with `erlc` (its `on_load` hook dropped, so it loads
/// without the Beamtalk runtime), and each `(module, source)` of `stubs` (Erlang stand-ins
/// for the runtime modules the probes reach), then evaluates every `(name, expression)` of
/// `calls` in a fresh process, after the Erlang statements `setup` (e.g. `Self = #{}`;
/// its bindings are in scope of every expression), and answers `name -> printed result`
/// (`~w`, an exception as its `catch` value). A probe that does not answer within five
/// seconds prints `timeout`. `None` without `erlc`/`erl`.
pub(super) fn run_erlang_probes(
    cores: &[&str],
    stubs: &[(&str, &str)],
    setup: &str,
    calls: &[(String, String)],
) -> Option<std::collections::HashMap<String, String>> {
    use std::fmt::Write as _;
    use std::process::Command;
    if !super::erlang_available() {
        return None;
    }
    let dir = tempfile::tempdir().expect("temp dir");
    let erlc = |file: &std::path::Path, from_core: bool| {
        let mut cmd = Command::new("erlc");
        if from_core {
            cmd.arg("+from_core");
        }
        let compiled = cmd
            .arg("-o")
            .arg(dir.path())
            .arg(file)
            .output()
            .expect("erlc runs");
        assert!(
            compiled.status.success(),
            "erlc rejected {}:\n{}\n{}",
            file.display(),
            String::from_utf8_lossy(&compiled.stderr),
            String::from_utf8_lossy(&compiled.stdout)
        );
    };
    for core in cores {
        // The module's `on_load` hook registers the class with the runtime: drop it so
        // the module loads bare.
        let core = core.replace("'on_load' = [{'register_class', 0}],", "");
        let module = core_module_name(&core);
        let core_file = dir.path().join(format!("{module}.core"));
        std::fs::write(&core_file, &core).expect("write core");
        erlc(&core_file, true);
    }
    for (module, source) in stubs {
        let stub = dir.path().join(format!("{module}.erl"));
        std::fs::write(&stub, source).expect("write runtime stub");
        erlc(&stub, false);
    }
    // One function per probe: a long `-eval` string exceeds the Windows command-line
    // limit, and one huge function body is slow to compile.
    let mut functions = String::new();
    for (i, (name, expr)) in calls.iter().enumerate() {
        let _ = write!(
            functions,
            "p{}() ->\n    {setup},\n    Parent = self(),\n    \
             Pid = spawn(fun() -> Parent ! {{self(), (catch ({expr}))}} end),\n    \
             R = receive {{Pid, V}} -> V after 5000 -> exit(Pid, kill), timeout end,\n    \
             io:format(\"~s ~w~n\", [\"{name}\", R]).\n",
            i + 1
        );
    }
    let runner = format!(
        "-module(oracle_runner).\n\
         -compile([export_all, nowarn_export_all, nowarn_unused_vars]).\n\
         run() -> lists:foreach(fun(I) -> \
         apply(?MODULE, list_to_atom(\"p\" ++ integer_to_list(I)), []) end, \
         lists:seq(1, {})), halt().\n{functions}",
        calls.len()
    );
    let runner_path = dir.path().join("oracle_runner.erl");
    std::fs::write(&runner_path, runner).expect("write oracle runner");
    erlc(&runner_path, false);
    let output = Command::new("erl")
        .current_dir(dir.path())
        .arg("-noshell")
        .arg("-pa")
        .arg(dir.path())
        .arg("-eval")
        .arg("oracle_runner:run().")
        .output()
        .expect("erl runs");
    let stdout = String::from_utf8_lossy(&output.stdout).into_owned();
    assert!(
        output.status.success() && !stdout.is_empty(),
        "the oracle run produced no output (status {}):\n{}\n{stdout}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    Some(
        stdout
            .lines()
            .filter_map(|line| line.split_once(' '))
            .map(|(name, result)| (name.to_string(), result.to_string()))
            .collect(),
    )
}

#[test]
fn generated_field_writing_folds_agree_with_the_oracle_when_run() {
    let programs = oracle_programs();
    assert!(
        programs.len() >= 150,
        "only {} generated programs: the corpus has thinned out",
        programs.len()
    );
    let methods: Vec<&str> = programs.iter().map(|(_, m, _)| m.as_str()).collect();
    let src = format!("{VT_HEADER}\n{}", methods.join("\n"));
    // Debug codegen: the `ThreadedIr` verifier is on and panics on any finding.
    let core = codegen(&src);
    let names: Vec<String> = programs.iter().map(|(n, _, _)| n.clone()).collect();
    let self_map = format!("#{{m => {}, n => {}}}", START.m, START.n);
    let Some(observed) = run_probes(&core, &names, &self_map) else {
        // `run_probes` already failed (CI) or noted the skip (local).
        return;
    };
    let mut mismatches = Vec::new();
    for (name, method, expected) in &programs {
        match observed.get(name) {
            Some(got) if got == expected => {}
            other => mismatches.push(format!(
                "{name}: expected {expected}, ran to {other:?}\n{method}"
            )),
        }
    }
    assert!(
        mismatches.is_empty(),
        "{} of {} generated fold programs disagree with the oracle:\n\n{}",
        mismatches.len(),
        programs.len(),
        mismatches.join("\n")
    );
}

// ── Conditional arms (BT-3844) ──────────────────────────────────────────────────────────────

/// How a generated fold `FOLD` sits in a conditional arm. `x` is an outer local, so every form but
/// the bare `FOLD` one makes the arm itself a local-threading arm. The bare form is a plain arm
/// only under the selectors whose arms are all `FOLD`: where the other arm writes `x := 5`
/// ([`ARM_SELECTORS`]), that arm puts the whole conditional on the local-threading lowering.
const ARM_FORMS: [&str; 4] = [
    // the fold alone, as the arm's value (no local write of its own)
    "FOLD",
    // local-threading arm, the fold a statement between two local writes
    "x := 1. FOLD. x := x + 1",
    // local-threading arm, the fold assigned to the local
    "x := FOLD. x",
    // local-threading arm, the fold the arm's value
    "x := 1. FOLD",
];

/// The conditional around one or two arms `ARM`.
const ARM_SELECTORS: [&str; 5] = [
    "c ifTrue: [ARM]",
    "c ifFalse: [ARM]",
    "c ifTrue: [ARM] ifFalse: [x := 5]",
    "c ifTrue: [x := 5] ifFalse: [ARM]",
    "c ifTrue: [ARM] ifFalse: [ARM]",
];

/// Where the conditional `COND` sits in the method.
const ARM_POSITIONS: [&str; 3] = [
    // a statement, the fields and locals read after it
    "COND.\n    #(self.m, self.n, t, x)",
    // the method's last statement (its value is the method's answer)
    "COND",
    // an assigned value, read with the fields after it
    "r := COND.\n    #(self.m, self.n, t, x, r)",
];

/// `(probe name, method source)` for every generated fold body x fold kind x arm form x selector
/// x conditional position.
fn arm_programs() -> Vec<(String, String)> {
    let mut out = Vec::new();
    for kind in [Kind::Do, Kind::Collect, Kind::Inject] {
        for body in bodies() {
            let fold = kind.source(&body);
            for form in ARM_FORMS {
                let arm = form.replace("FOLD", &fold);
                for selector in ARM_SELECTORS {
                    let conditional = selector.replace("ARM", &arm);
                    for position in ARM_POSITIONS {
                        let name = format!("probe{}", out.len());
                        let method = format!(
                            "  {name} =>\n    t := 0\n    x := 0\n    c := self.n > 10\n    {}\n",
                            position.replace("COND", &conditional)
                        );
                        out.push((name, method));
                    }
                }
            }
        }
    }
    out
}

/// Runs one conditional arm `form` of [`ARM_FORMS`] (the fold `kind` over `body`) against
/// `state` and the outer local `x`, answering the arm's value. The arm runs at most once, from
/// [`START`]: the receiver `c` is read before it and nothing else writes first.
fn run_arm(kind: Kind, body: &[Stmt], form: usize, x: &mut String, state: &mut State) -> String {
    let (value, end) = kind
        .oracle(START, body)
        .expect("arm bodies hold no early return");
    match form {
        // the fold alone, as the arm's value
        0 => {
            *state = end;
            value
        }
        // `x := 1. FOLD. x := x + 1`
        1 => {
            *state = end;
            *x = "2".to_string();
            "2".to_string()
        }
        // `x := FOLD. x`
        2 => {
            *state = end;
            *x = value.clone();
            value
        }
        // `x := 1. FOLD`
        _ => {
            *state = end;
            *x = "1".to_string();
            value
        }
    }
}

/// `(probe name, method source, expected observation)` for every generated conditional-arm
/// program (the same loops as [`arm_programs`]): the taken arm's effects are the fold's final
/// state and `x`; the other arm and a passthrough leave [`START`]. A skipped solo arm
/// answers its receiver ([`SoloBoolean::non_taken`], BT-4189).
fn arm_oracle_programs() -> Vec<(String, String, String)> {
    let programs = arm_programs();
    let mut out = Vec::with_capacity(programs.len());
    let mut index = 0;
    for kind in [Kind::Do, Kind::Collect, Kind::Inject] {
        for body in bodies() {
            for form in 0..ARM_FORMS.len() {
                for selector in 0..ARM_SELECTORS.len() {
                    for position in 0..ARM_POSITIONS.len() {
                        let (name, method) = &programs[index];
                        index += 1;
                        let mut state = START;
                        let mut x = "0".to_string();
                        // `c := self.n > 10` is read before any arm runs.
                        let c = state.n > 10;
                        let arm = |x: &mut String, state: &mut State| {
                            run_arm(kind, &body, form, x, state)
                        };
                        let value = match selector {
                            // c ifTrue: [ARM] / c ifFalse: [ARM]: the skipped arm
                            // answers the one `SoloBoolean` table's non-taken answer,
                            // the receiver `c` (BT-4189).
                            0 | 1 => {
                                let sel = if selector == 0 {
                                    SoloBoolean::IfTrue
                                } else {
                                    SoloBoolean::IfFalse
                                };
                                if c == sel.block_on_true() {
                                    arm(&mut x, &mut state)
                                } else {
                                    sel.non_taken().evaluate(c).to_string()
                                }
                            }
                            // c ifTrue: [ARM] ifFalse: [x := 5]
                            2 => {
                                if c {
                                    arm(&mut x, &mut state)
                                } else {
                                    x = "5".to_string();
                                    "5".to_string()
                                }
                            }
                            // c ifTrue: [x := 5] ifFalse: [ARM]
                            3 => {
                                if c {
                                    x = "5".to_string();
                                    "5".to_string()
                                } else {
                                    arm(&mut x, &mut state)
                                }
                            }
                            // c ifTrue: [ARM] ifFalse: [ARM]
                            _ => arm(&mut x, &mut state),
                        };
                        let expected = match position {
                            0 => format!("[{},{},{},{}]", state.m, state.n, state.t, x),
                            1 => value,
                            _ => format!("[{},{},{},{},{}]", state.m, state.n, state.t, x, value),
                        };
                        out.push((name.clone(), method.clone(), expected));
                    }
                }
            }
        }
    }
    assert_eq!(index, programs.len());
    out
}

#[test]
fn generated_field_writing_folds_in_conditional_arms_compile_with_a_silent_verifier() {
    let programs = arm_programs();
    assert!(
        programs.len() >= 1000,
        "only {} generated conditional-arm programs: the corpus has thinned out",
        programs.len()
    );
    let failures: Vec<String> = programs
        .iter()
        .filter_map(|(name, method)| {
            let src = format!("{VT_HEADER}\n{method}");
            let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
            let (module, _) = beamtalk_core::source_analysis::parse(tokens);
            match generate_module_surfacing_verifier(&module, CodegenOptions::new("test")) {
                Ok(_) => None,
                Err(error) => Some(format!("{name}: {error:?}\n{method}")),
            }
        })
        .collect();
    assert!(
        failures.is_empty(),
        "{} of {} conditional-arm fold programs do not compile:\n\n{}",
        failures.len(),
        programs.len(),
        failures.join("\n")
    );
}

/// BT-6111: the oracle programs are split into [`ORACLE_CHUNKS`] contiguous chunks, one test
/// each (the whole corpus took 310 s on a CI runner; the Linux nextest limit is 120 s). Each
/// chunk compiles its programs as one module and runs them against the oracle, as the whole
/// corpus did. [`oracle_chunks_cover_the_corpus`] checks the chunks are the corpus.
fn run_oracle_chunk(index: usize) {
    let all_programs = arm_oracle_programs();
    let programs = chunk(&all_programs, index, ORACLE_CHUNKS);
    let methods: Vec<&str> = programs.iter().map(|(_, m, _)| m.as_str()).collect();
    let src = format!("{VT_HEADER}\n{}", methods.join("\n"));
    // Debug codegen: the `ThreadedIr` verifier is on and panics on any finding.
    let core = codegen(&src);
    let names: Vec<String> = programs.iter().map(|(n, _, _)| n.clone()).collect();
    let self_map = format!("#{{m => {}, n => {}}}", START.m, START.n);
    let Some(observed) = run_probes(&core, &names, &self_map) else {
        // `run_probes` already failed (CI) or noted the skip (local).
        return;
    };
    let mut mismatches = Vec::new();
    for (name, method, expected) in programs {
        match observed.get(name) {
            Some(got) if got == expected => {}
            other => mismatches.push(format!(
                "{name}: expected {expected}, ran to {other:?}\n{method}"
            )),
        }
    }
    assert!(
        mismatches.is_empty(),
        "{} of {} conditional-arm fold programs disagree with the oracle:\n\n{}",
        mismatches.len(),
        programs.len(),
        mismatches
            .iter()
            .take(8)
            .cloned()
            .collect::<Vec<_>>()
            .join("\n\n")
    );
}

chunk_tests!(ORACLE_CHUNKS, run_oracle_chunk;
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk0 = 0,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk1 = 1,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk2 = 2,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk3 = 3,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk4 = 4,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk5 = 5,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk6 = 6,
    generated_field_writing_folds_in_conditional_arms_agree_with_the_oracle_when_run_chunk7 = 7,
);

/// BT-6111: the chunks of [`arm_oracle_programs`] are exactly its programs (same programs, same
/// order, same count), and they are the programs of [`arm_programs`], the corpus the
/// compile-only proof above covers.
#[test]
fn oracle_chunks_cover_the_corpus() {
    let programs = arm_oracle_programs();
    assert_chunks_cover("conditional-arm oracle", &programs, ORACLE_CHUNKS);
    let compiled: Vec<(String, String)> = arm_programs();
    let oracle: Vec<(String, String)> = programs
        .iter()
        .map(|(n, m, _)| (n.clone(), m.clone()))
        .collect();
    assert_eq!(
        oracle, compiled,
        "the oracle corpus is not the compile corpus"
    );
}
