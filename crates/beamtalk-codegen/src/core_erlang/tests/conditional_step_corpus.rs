// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135: a statement of a loop body that is a conditional whose receiver is
//! itself a construct that writes a variable of the loop body.
//!
//! `[i < 2] whileTrue: [(p and: [w := 1. p]) ifTrue: [7]. i := i + 1]` never
//! ended at the prompt, and `3 timesRepeat:` with the same body answered the `i`
//! from before the loop. The receiver mints a `State` version inside the
//! conditional's own document, and the step that adopts the conditional's `State`
//! named that version as its source. The body's chain of versions ended before the
//! step, so the loop handed the state from before it to its next iteration.
//!
//! **Invariant** (every frame): the step that adopts a construct's `State` starts
//! from the version live where the construct starts (`ConstructEntry`), so the
//! chain from a frame's entry to its last version has no gap.
//!
//! The answers are checked by `tests/repl-protocol/cases/conditional_step_in_loop.btscript`.

#[cfg(debug_assertions)]
use super::assert_compiles_through_erlc;
use super::ensure_relay_corpus::compile_repl;
#[cfg(debug_assertions)]
use crate::core_erlang::fault::{self, Fault};

/// Every loop that hands its state on through its own recursive call.
const LOOPS: &[&str] = &[
    "[i < 2] whileTrue: [BODY]",
    "[i >= 2] whileFalse: [BODY]",
    "[BODY. i > 3 ifTrue: [^i]] repeat",
    "3 timesRepeat: [BODY]",
    "1 to: 3 do: [:x | BODY]",
    "1 to: 5 by: 2 do: [:x | BODY]",
];

/// A construct in receiver position that writes `w`, a variable of the body.
const RECEIVERS: &[&str] = &[
    "(p and: [w := 1. p])",
    "(p or: [w := 1. p])",
    "(p ifTrue: [w := 1. p] ifFalse: [p])",
    "(5 ifNotNil: [:e | w := e. p])",
    "(5 ifNotNil: [:e | p] ifNil: [w := 1. p])",
    "(p match: [b :: True -> [w := 1. b] value; _ -> p])",
    "((p and: [w := 1. p]) or: [w := 2. p])",
];

/// The conditional around it, whose `State` the body adopts.
const CONDITIONALS: &[&str] = &[
    "RECV ifTrue: [7]",
    "RECV ifFalse: [7]",
    "RECV ifTrue: [7] ifFalse: [8]",
    "RECV and: [p]",
    "RECV or: [p]",
    "RECV ifNil: [7]",
    "RECV ifNotNil: [:g | g]",
    "RECV ifNil: [7] ifNotNil: [:g | g]",
    "v := RECV ifTrue: [7]",
];

fn bodies() -> Vec<String> {
    let mut out = Vec::new();
    for conditional in CONDITIONALS {
        for receiver in RECEIVERS {
            out.push(format!(
                "{}. i := i + 1",
                conditional.replace("RECV", receiver)
            ));
        }
    }
    out
}

/// With debug assertions on, the verifier runs over every input too.
#[test]
fn a_loop_at_the_prompt_hands_on_what_follows_such_a_conditional() {
    for body in bodies() {
        for shape in LOOPS {
            let input = shape.replace("BODY", &body);
            let code = compile_repl(&input).unwrap_or_else(|e| panic!("{input}\n{e}"));
            // The recursive call never hands on the parameter unchanged.
            for tail in [", StateAcc) <", "'(StateAcc) <", " (StateAcc) <"] {
                assert!(!code.contains(tail), "{input}\n{code}");
            }
        }
    }
}

#[cfg(debug_assertions)]
#[test]
fn such_a_conditional_compiles_in_the_loops_of_every_method_kind() {
    for (header, side) in [
        ("Object subclass: StepProbe\n", "class "),
        ("Value subclass: StepProbe\n", ""),
        ("Actor subclass: StepProbe\n  state: g = 0\n", ""),
    ] {
        for shape in LOOPS {
            let mut src = header.to_string();
            for (n, body) in bodies().iter().enumerate() {
                let stmt = shape.replace("BODY", body);
                for part in [
                    "  ",
                    side,
                    "probe",
                    &n.to_string(),
                    ": p =>\n    i := 0\n    ",
                    &stmt,
                    "\n    i\n",
                ] {
                    src.push_str(part);
                }
            }
            assert_compiles_through_erlc("test", &super::codegen(&src));
        }
    }
}

#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_a_step_from_a_version_that_ended() {
    for shape in LOOPS {
        for body in [
            "(p and: [w := 1. p]) ifTrue: [7]. i := i + 1",
            "(5 ifNotNil: [:e | w := e. p]) ifNil: [7]. i := i + 1",
        ] {
            let input = shape.replace("BODY", body);
            let report = fault::with(Fault::ConstructStepFromLastVersion, || compile_repl(&input));
            assert!(
                report
                    .as_ref()
                    .is_err_and(|r| r.contains("NonLinearVersion")),
                "{report:?} for\n{input}"
            );
        }
    }
}
