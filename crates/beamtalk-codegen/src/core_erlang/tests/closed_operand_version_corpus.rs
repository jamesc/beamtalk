// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7162: a state version bound inside a closed document is not the current one after it.
//!
//! The operand of a send in an arm is lowered to a document of its own. A conditional in it that
//! writes a variable of its own arm (`self ap: (p ifTrue: [w := q])`) binds a next `StateAcc`
//! there, and the arm read its outer locals back from that version, which isn't bound outside the
//! operand: the verifier reported `UnboundVersion`, and without it `erlc` refused the module.

use super::{compile, verifier_report};
use crate::core_erlang::fault::Fault;

/// Constructs that write only a variable of their own block.
const OPERANDS: &[&str] = &[
    "p ifTrue: [w := q]",
    "p ifTrue: [w := q. 1] ifFalse: [w := 2]",
    "p ifNil: [w := q]",
    "q ifNotNil: [:e | w := e]",
    "p and: [w := q. true]",
    "p or: [w := q. true]",
    "3 match: [3 -> [w := q. w] value; _ -> 0]",
    "[w := q. w] value",
    "[w := q. w] on: Error do: [:e | w := 1]",
    "q collect: [:e | w := e]",
];

/// Statements that write the outer local `x` around the send `S`.
const STATEMENTS: &[&str] = &[
    "o ifNil: [x := 1. S]",
    "o ifNil: [S. x := 1]",
    "o ifNil: [x := 1. S. x := x + 1]",
    "p ifTrue: [x := 1. S] ifFalse: [x := 2]",
    "q do: [:i | x := i. S]",
    "q inject: 0 into: [:a :i | x := i. S. a]",
    "1 to: 3 do: [:i | x := i. S]",
    "[x < 9] whileTrue: [x := x + 1. S]",
    "[x := 1. S] on: Error do: [:i | x := 2]",
    "3 match: [3 -> [x := 1. S] value; _ -> 0]",
];

/// Sends with the operand `C`.
const SENDS: &[&str] = &[
    "self ap: (C)",
    "q at: (C)",
    "(C) printString",
    "z := self ap: (C)",
];

fn programs() -> impl Iterator<Item = String> {
    ["class run: p with: q and: o", "run: p with: q and: o"]
        .into_iter()
        .flat_map(|header| {
            STATEMENTS.iter().flat_map(move |statement| {
                SENDS.iter().flat_map(move |send| {
                    OPERANDS.iter().map(move |operand| {
                        let statement = statement.replace('S', &send.replace('C', operand));
                        format!(
                            "Object subclass: Probe\n  class ap: a => a\n  ap: a => a\n  \
                             {header} =>\n    x := 5.\n    {statement}.\n    x\n"
                        )
                    })
                })
            })
        })
}

#[test]
fn an_arm_goes_on_from_its_own_version_after_a_closed_operand() {
    let mut failures = Vec::new();
    let mut modules = Vec::new();
    for (i, source) in programs().enumerate() {
        match std::panic::catch_unwind(|| compile(&source)) {
            Ok(Ok(core)) => {
                let name = format!("closed_operand_{i}");
                modules.push((
                    name.clone(),
                    core.replacen("module 'test'", &format!("module '{name}'"), 1),
                ));
            }
            Ok(Err(error)) => failures.push(format!("{error}\n{source}")),
            Err(_) => failures.push(format!("the verifier reports\n{source}")),
        }
    }
    assert!(
        failures.is_empty(),
        "{} fail:\n{}",
        failures.len(),
        failures.join("\n")
    );
    beamtalk_core::test_helpers::test_support::erlc_batched_in_temp_dir("closed_operand", &modules)
        .unwrap_or_else(|error| panic!("{error}"));
}

#[test]
fn the_verifier_reports_a_version_kept_from_a_closed_operand() {
    let reported = programs()
        .filter(|source| {
            verifier_report(source, Some(Fault::ClosedDocumentKeepsVersion))
                .is_some_and(|report| report.contains("UnboundVersion"))
        })
        .count();
    assert!(reported >= 10, "only {reported} are reported");
}

/// Lookups with an assignment in the key or the receiver.
const LOOKUPS: &[&str] = &[
    "d at: (x := 1) ifAbsent: [x := 7]",
    "d at: (x := 1) ifPresent: [:v | x := v]",
    "d at: (x := 1) ifPresent: [:v | v] ifAbsent: [x := 7]",
    "(d := #{2 => 3}) at: 1 ifAbsent: [x := 7]",
    "(d := #{2 => 3}) at: (x := 1) ifAbsent: [x := 7]",
];

/// Statements that run a lookup (`L`) in a frame of their own.
const LOOKUP_STATEMENTS: &[&str] = &[
    "3 timesRepeat: [L]",
    "1 to: 3 do: [:i | L]",
    "q do: [:i | L]",
    "q collect: [:i | L]",
    "[x < 1] whileTrue: [L]",
    "p ifTrue: [L]",
    "o ifNil: [L. 3]",
];

fn lookup_programs() -> impl Iterator<Item = String> {
    ["class run: p with: q and: o", "run: p with: q and: o"]
        .into_iter()
        .flat_map(|header| {
            LOOKUP_STATEMENTS.iter().flat_map(move |statement| {
                LOOKUPS.iter().map(move |lookup| {
                    let statement = statement.replace('L', lookup);
                    format!(
                        "Object subclass: Probe\n  {header} =>\n    x := 0.\n    \
                         d := #{{1 => 2}}.\n    {statement}.\n    #[x, d]\n"
                    )
                })
            })
        })
}

/// BT-7162: what the receiver or the key of a lookup assigns belongs to the frame
/// that the lookup is in. In a loop body the write was lost, which the verifier
/// reports.
#[test]
fn a_write_in_a_lookups_operand_belongs_to_its_frame() {
    let mut reported = 0;
    for source in lookup_programs() {
        assert_eq!(verifier_report(&source, None), None, "{source}");
        reported += usize::from(
            verifier_report(&source, Some(Fault::LookupOperandsInTuple))
                .is_some_and(|report| report.contains("StateEffectEscapesExpression")),
        );
    }
    assert!(reported >= 10, "only {reported} are reported");
}
