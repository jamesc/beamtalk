// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135: two shapes the prompt lowers unlike a method.
//!
//! * A construct with an assignment in an operand, `(w := nil) ifNil: [x := 1]`,
//!   or one that is itself assigned in value position, `#[(y := xs count: [:e |
//!   x := e. true]), x]`. **Invariant**: a construct's `{Value, Bindings}` tuple
//!   is unpacked once, by the prelude or by the REPL's assembler. A nil test's
//!   was unpacked by both, and an assigned loop's by neither.
//! * A `match:` guard that names a session variable: the variable lives in the
//!   bindings map, and the guard named a Core variable that nothing binds.
//!
//! `tests/repl-protocol/cases/` checks the answers.

use crate::common::{erlc_batched_in_temp_dir, generate};
use beamtalk_codegen::core_erlang::fault::{Fault, with as with_fault};

/// Constructs that write the binding `x`, with an assignment to `w` in an
/// operand.
const CONSTRUCTS: &[&str] = &[
    "(w := nil) ifNil: [x := 1]",
    "(w := 3) ifNotNil: [:e | x := e]",
    "(w := nil) ifNil: [x := 1] ifNotNil: [:e | x := e]",
    "(w := true) ifTrue: [x := 1]",
    "(w := true) ifTrue: [x := 1] ifFalse: [x := 2]",
    "(w := true) and: [x := 1. true]",
    "(w := #(1, 2)) do: [:e | x := e]",
    "(w := #(1, 2)) collect: [:e | x := e]",
    "(w := #(1, 2)) detect: [:e | x := e. false] ifNone: [0]",
    "#(1, 2) inject: (w := 3) into: [:a :e | x := e. a + e]",
    "1 to: (w := 3) do: [:e | x := e]",
    "(w := 3) timesRepeat: [x := 1]",
    "(w := 3) match: [3 -> x := 1; _ -> x := 2]",
];

/// Guards over every way a `match:` lowers its arms, each reading `x`.
const GUARDS: &[&str] = &[
    "12 match: [v when: [v > x] -> 1; _ -> 0]",
    "12 match: [v when: [(v - 1) > (x + 2)] -> 1; _ -> 0]",
    "{12, 1} match: [{v, 0} -> v; {v, w} when: [v > x] -> 1; _ -> 0]",
    "12 match: [v :: Integer when: [v > x] -> 1; _ -> 0]",
    "{12, 1} match: [{v :: Integer, w} when: [v > x] -> 1; _ -> 0]",
    "#[12] match: [#[v] when: [v > x] -> 1; _ -> 0]",
    "#(12) match: [#(v) when: [v > x] -> 1; _ -> 0]",
    "#{#a => 12} match: [#{#a => v} when: [v > x] -> 1; _ -> 0]",
    "\"abc\" match: [<<b:8, _/binary>> when: [b > x] -> 1; _ -> 0]",
    "1 match: [v when: [v =:= 1] -> (12 match: [w when: [w > x] -> 1; _ -> 0]); _ -> 5]",
    "#(9, 11) collect: [:e | e match: [v when: [v > x] -> 1; _ -> 0]]",
    "(x := 20) match: [v when: [v > x] -> 1; v when: [v =:= x] -> x := 30; _ -> 0]",
];

/// Generates each input with the debug verifier on (a finding panics) and
/// compiles the modules through `erlc`.
fn check(name: &str, inputs: &[String]) {
    let mut failures = Vec::new();
    let mut compiled = Vec::new();
    for (i, src) in inputs.iter().enumerate() {
        let module = format!("bt7135_{name}_{i}");
        match generate(src, &module, &["w", "x", "y"]) {
            Ok(Some(code)) => compiled.push((module, code)),
            Ok(None) => failures.push(format!("{src}\n: rejected")),
            Err(e) => failures.push(format!("{src}\n: {e}")),
        }
    }
    if let Err(e) = erlc_batched_in_temp_dir(&format!("bt7135_{name}"), &compiled) {
        failures.push(format!("erlc: {e}"));
    }
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

#[test]
fn constructs_with_an_assignment_in_an_operand_compile() {
    let inputs: Vec<String> = CONSTRUCTS
        .iter()
        .flat_map(|c| {
            [
                format!("{c}\n"),
                format!("({c})\n"),
                format!("y := {c}\n"),
                format!("#[(y := {c}), x, w]\n"),
                format!("(y := {c}) printString\n"),
                format!("x := 5\nw := 0\n{c}\n#[x, w]\n"),
                format!("x := 5\nw := 0\ny := {c}\n#[x, y, w]\n"),
            ]
        })
        .collect();
    check("construct", &inputs);
}

/// The verifier, not only a wrong answer, catches the lowerings from before the
/// fix.
#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_the_pre_fix_lowerings() {
    let marked = CONSTRUCTS.iter().filter(|c| c.contains("il"));
    let assigned = CONSTRUCTS
        .iter()
        .filter(|c| c.contains("[:e | x := e") && !c.contains("il"))
        .map(|c| format!("#[(y := {c}), x]"));
    let rows = marked
        .map(|c| (Fault::ReplTupleMarkKept, (*c).to_string()))
        .chain(assigned.map(|c| (Fault::ReplAssignedConstructNotASite, c)));
    let mut checked = 0;
    for (fault, input) in rows {
        let report = with_fault(fault, || {
            generate(&format!("{input}\n"), "bt7135_fault", &["w", "x", "y"])
        });
        assert!(
            matches!(&report, Err(e) if e.contains("ConstructCarrierInPlace")),
            "{input}: {report:?}"
        );
        checked += 1;
    }
    assert!(checked >= 7, "only {checked} row(s) checked");
}

#[test]
fn guards_that_read_a_session_variable_compile() {
    let inputs: Vec<String> = GUARDS
        .iter()
        .flat_map(|g| [format!("{g}\n"), format!("x := 10\n{g}\n")])
        .collect();
    check("guard", &inputs);
}
