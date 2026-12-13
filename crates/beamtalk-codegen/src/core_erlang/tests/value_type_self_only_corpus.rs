// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6097 (codegen audit 7, step 3): a value-type loop or fold whose body writes a field and no
//! outer local carries `Self` alone.
//!
//! **The invariant.** A value type's `self` is immutable, so a field write rebinds it. A body
//! that threads no local therefore carries exactly the `SelfVt` family: a letrec loop as a
//! zero-local `DirectParams` loop with a trailing `Self` fun parameter, a fold as the
//! `{Acc, Self}` wrapper around a zero-local tuple accumulator. A value-type loop or fold is never
//! `StateAcc` for "no threaded locals" (`NoThreadedLocals`), carrying `Self` or not.
//!
//! **Proofs**, over a generated grid (construct x body), value type only:
//!
//! 1. every cell compiles through the debug `ThreadedIr` verifier and `erlc`;
//! 2. no loop is `StateAcc`: a letrec loop is `DirectParams`, a fold `TupleAcc`;
//! 3. with the zero-local shape put back ([`Fault::KeepValueTypeLoopGuards`] puts the planner back
//!    on `StateAcc`) the verifier reports every cell (`StateAccLoopForLiftedGuard`): the check
//!    that fails before the fix;
//! 4. **every gate slot has an answer.** A fold outside `SELF_THREADING_FOLDS` (`select:`,
//!    `detect:`, `takeWhile:`, `partition:`, ...) has no `Self` slot: a field write in its body
//!    stays the structured `FieldAssignmentInUnsupportedBlock` rejection, with a local or
//!    without, never a dropped write and never a `StateAcc` node;
//! 5. a loop whose *condition* writes a field is `StateAcc`, labelled `ConditionStateEffects`
//!    (not `NoThreadedLocals`), until BT-6035.
//!
//! The runtime answers are `BUnit` cells: `stdlib/test/value_type_fold_field_write_test.bt`,
//! `stdlib/test/value_type_loop_field_body_value_position_test.bt`.

use super::field_assignment_value_position::VT_HEADER;
use super::value_type_loop_guard_lift_corpus::modes;
use super::{compile, verifier_report};
use crate::core_erlang::CodeGenError;
use crate::core_erlang::fault::Fault;

/// Loop forms whose body (`{s}`) writes a field and no local; `e` / `i` are the block parameter.
const SELF_THREADING: &[(&str, &str)] = &[
    ("do", "#(1, 2, 3) do: [:e | {s}]"),
    ("collect", "#(1, 2, 3) collect: [:e | {s}]"),
    ("inject", "#(1, 2, 3) inject: 0 into: [:a :e | {s}. a + e]"),
    ("timesRepeat", "3 timesRepeat: [{s}]"),
    ("to_do", "1 to: 3 do: [:e | {s}]"),
    ("to_by_do", "1 to: 5 by: 2 do: [:e | {s}]"),
    ("while_true", "[self.m < 3] whileTrue: [{s}]"),
    ("while_false", "[self.m >= 3] whileFalse: [{s}]"),
];

/// Folds outside `SELF_THREADING_FOLDS`: every gate-slot shape (`ListOpKind`) and
/// the keyed/dictionary-less list folds.
const NON_SELF_THREADING: &[(&str, &str)] = &[
    ("select", "#(1, 2, 3) select: [:e | {s}. true]"),
    ("reject", "#(1, 2, 3) reject: [:e | {s}. true]"),
    ("detect", "#(1, 2, 3) detect: [:e | {s}. true]"),
    (
        "detect_if_none",
        "#(1, 2, 3) detect: [:e | {s}. true] ifNone: [nil]",
    ),
    ("take_while", "#(1, 2, 3) takeWhile: [:e | {s}. true]"),
    ("drop_while", "#(1, 2, 3) dropWhile: [:e | {s}. true]"),
    ("partition", "#(1, 2, 3) partition: [:e | {s}. true]"),
    ("any_satisfy", "#(1, 2, 3) anySatisfy: [:e | {s}. true]"),
    ("all_satisfy", "#(1, 2, 3) allSatisfy: [:e | {s}. true]"),
    ("count", "#(1, 2, 3) count: [:e | {s}. true]"),
    ("flat_map", "#(1, 2, 3) flatMap: [:e | {s}. #(e)]"),
    ("group_by", "#(1, 2, 3) groupBy: [:e | {s}. e]"),
];

/// Body statements: each writes only a field (no outer local).
const BODIES: &[&str] = &[
    "self.m := self.m + 1",
    "self.n := 5",
    "self.m := self.m + 1. self.n := self.m",
];

/// The same bodies with an unrelated outer local also written (a threaded local): the
/// fold gate answer must not depend on it.
const LOCAL_BODIES: &[&str] = &["t := t + 1. self.m := self.m + 1"];

fn method(name: &str, form: &str, body: &str, with_local: bool) -> String {
    let loop_src = form.replace("{s}", body);
    let lines = if with_local {
        format!("t := 0\n{loop_src}\nt")
    } else {
        format!("{loop_src}\nself.m")
    };
    let indented = lines
        .lines()
        .map(|l| format!("    {l}"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("  {name} =>\n{indented}\n\n")
}

struct Cell {
    name: String,
    selector: &'static str,
    method: String,
}

fn cells(forms: &[(&'static str, &'static str)], bodies: &[&str], with_local: bool) -> Vec<Cell> {
    let mut out = Vec::new();
    for (f, (selector, form)) in forms.iter().enumerate() {
        for (b, body) in bodies.iter().enumerate() {
            let name = format!("probe{f}x{b}{}", if with_local { "l" } else { "" });
            out.push(Cell {
                method: method(&name, form, body, with_local),
                name,
                selector,
            });
        }
    }
    out
}

fn module(methods: &str) -> String {
    format!("{VT_HEADER}\n{methods}")
}

fn self_threading_cells() -> Vec<Cell> {
    cells(SELF_THREADING, BODIES, false)
}

/// Proofs 1 and 2: the grid compiles through the verifier, and no loop is `StateAcc`.
#[test]
fn zero_local_field_writing_loops_and_folds_carry_self_alone() {
    let mut seen = 0;
    for cell in self_threading_cells() {
        let src = module(&cell.method);
        super::assert_parses(&src);
        assert_eq!(
            verifier_report(&src, None),
            None,
            "{}\n{}",
            cell.name,
            cell.method
        );
        let found = modes(&src, None);
        assert!(!found.is_empty(), "no loop seen in\n{}", cell.method);
        for (meth, mode) in &found {
            seen += 1;
            // A `whileTrue:` body that writes a field has a plain condition: not `StateAcc`.
            let expected = match cell.selector {
                "do" | "collect" | "inject" => "TupleAcc",
                _ => "DirectParams",
            };
            assert_eq!(
                mode, expected,
                "{meth} ({})\n{}",
                cell.selector, cell.method
            );
        }
    }
    assert!(seen >= 24, "{seen} loops seen: the grid is vacuous");
}

/// Proof 1 (`erlc`): the whole grid is accepted by the Core Erlang compiler.
#[test]
fn zero_local_grid_compiles_through_erlc() {
    let methods: String = self_threading_cells()
        .iter()
        .map(|c| c.method.as_str())
        .collect();
    let src = module(&methods);
    assert_eq!(verifier_report(&src, None), None);
    if super::erlc_available() {
        super::assert_all_compile_through_erlc(&[(
            "FieldAssignVtProbe".to_string(),
            super::codegen(&src),
        )]);
    }
}

/// Proof 3: with the planner back on `StateAcc` every cell is a verifier report.
#[test]
fn a_zero_local_value_type_loop_on_state_acc_is_rejected_by_the_verifier() {
    let mut rejected = 0;
    for cell in self_threading_cells() {
        let src = module(&cell.method);
        let report = verifier_report(&src, Some(Fault::KeepValueTypeLoopGuards));
        let report = report.unwrap_or_else(|| panic!("no report for\n{}", cell.method));
        assert!(
            report.contains("StateAccLoopForLiftedGuard"),
            "{report}\n{}",
            cell.method
        );
        rejected += 1;
    }
    assert!(rejected >= 24, "{rejected}");
}

/// Proof 4: every fold outside `SELF_THREADING_FOLDS` keeps the structured rejection of a field
/// write in its body, with an outer local or without, and none is a `StateAcc` node.
#[test]
fn folds_outside_self_threading_folds_reject_a_field_write_structurally() {
    let mut rejected = 0;
    for with_local in [false, true] {
        let bodies = if with_local { LOCAL_BODIES } else { BODIES };
        for cell in cells(NON_SELF_THREADING, bodies, with_local) {
            let src = module(&cell.method);
            super::assert_parses(&src);
            let result = compile(&src);
            let err = result.expect_err(&cell.method);
            assert!(
                err.contains("field") || err.contains("assignment"),
                "{}: not the field-write rejection: {err}\n{}",
                cell.selector,
                cell.method
            );
            rejected += 1;
        }
    }
    assert!(rejected >= 12, "{rejected} rejections: the grid is vacuous");
}

/// Proof 5: a loop whose condition writes a field stays `StateAcc`, labelled
/// `ConditionStateEffects` (BT-6035), never `NoThreadedLocals`.
#[test]
fn a_condition_that_writes_a_field_is_labelled_condition_state_effects() {
    let src = module(
        "  run =>\n    [\n      self.n := self.n + 1\n      self.n < 3\n    ] whileTrue: [nil]\n    self.n\n",
    );
    super::assert_parses(&src);
    assert_eq!(verifier_report(&src, None), None);
    let found = modes(&src, None);
    assert!(!found.is_empty());
    assert!(
        found
            .iter()
            .all(|(_, m)| m == "StateAcc:ConditionStateEffects"),
        "{found:?}"
    );
}

/// Proof 5, nested: a locals-less loop whose condition writes a field (`ConditionStateEffects`)
/// inside a loop or fold of every form. A field write inside a nested loop is the structured
/// `ValueSelfMutationLostAcrossNestedLoop` rejection, so no such cell reaches the verifier's
/// nested-`StateAcc`-under-`DirectParams` check; what must hold is that no cell panics the
/// verifier (a debug-build internal compiler error): each is a clean compile or that rejection.
#[test]
fn a_condition_that_writes_a_field_nested_in_every_loop_form_never_trips_the_verifier() {
    const INNER: &str = "[self.n := self.n + 1. self.n < 3] whileTrue: [nil]";
    let mut cells = 0;
    let mut rejected = 0;
    for (f, (_, form)) in SELF_THREADING.iter().enumerate() {
        for (b, outer_body) in [
            format!("self.m := self.m + 1. {INNER}"),
            format!("t := t + 1. self.m := self.m + 1. {INNER}"),
            INNER.to_string(),
        ]
        .iter()
        .enumerate()
        {
            let with_local = outer_body.contains("t := t");
            let name = format!("nest{f}x{b}");
            let m = method(&name, form, outer_body, with_local);
            let src = module(&m);
            super::assert_parses(&src);
            let outcome = std::panic::catch_unwind(|| super::codegen_error(&src))
                .unwrap_or_else(|_| panic!("the verifier panicked on\n{m}"));
            cells += 1;
            if let Some(error) = outcome {
                assert!(
                    matches!(
                        error,
                        CodeGenError::ValueSelfMutationLostAcrossNestedLoop { .. }
                    ),
                    "{error:?}\n{m}"
                );
                rejected += 1;
            }
        }
    }
    assert!(cells >= 24, "{cells} cells: the grid is vacuous");
    assert!(
        rejected > 0,
        "no cell was rejected: the nested shape changed"
    );
}
