// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7177, BT-7181, BT-7163: a construct that is read as a value or sent a
//! message, and a fold body that advances nothing.
//!
//! * A `match:` with threaded arms answered a plain document, so its
//!   `{Value, State}` carrier could be taken for the value: `l := e match: [...]`
//!   in a loop of an actor method answered `{2, #{}}`. An arm that is itself a
//!   construct was refused by a class or value method.
//! * At the prompt a `do:` whose body writes nothing answered the body's value
//!   as the bindings map: `xs do: [:e | d at: e ifAbsent: [w := 1. w]]` replaced
//!   the session's bindings when the value was a dictionary.
//! * A statement whose construct has a construct as its receiver read its state
//!   version after both were built, so the verifier refused right code.
//!
//! The first is a matter of types now (`generate_match` answers a `Lowered`, and
//! each reader says which shape it wants), so the corpus proves that every
//! position compiles; for the second the verifier reports the lowering from
//! before the fix.

use super::ensure_relay_corpus::compile_repl;
use super::while_condition_carrier_corpus::{FieldCodegen, codegen_outcome};
use super::{assert_compiles_through_erlc, codegen};
#[cfg(debug_assertions)]
use crate::core_erlang::fault::{self, Fault};

/// Constructs that write only a variable of their own arms.
const ARMS: &[&str] = &[
    "(e > 5 ifTrue: [w := e + 1. w] ifFalse: [e])",
    "(e > 5 ifTrue: [w := e + 1. w])",
    "([w := e + 1. w] on: Error do: [:x | 1])",
    "([w := e + 1. w] ensure: [0])",
    "(e match: [2 -> (e > 5 ifTrue: [w := e + 1. w] ifFalse: [e]); _ -> 3])",
];

/// Where the value of `match:` (`M`) is read.
const READS: &[&str] = &[
    "l := M",
    "l := M. l := l + 1",
    "l := M + 1",
    "l := #[M, 1]",
    "k := M. l := k",
    "l := e max: M",
    "l := #(1) inject: M into: [:p :r | p]",
    "e printString; max: M",
    "(e > 9) ifTrue: [^M]",
    "M",
];

/// The body `B` around the read.
const FRAMES: &[&str] = &[
    "#(1, 2) do: [:e | B]",
    "#(1, 2) collect: [:e | B]",
    "#(1, 2) inject: 0 into: [:a :e | B]",
    "1 to: 3 do: [:e | B]",
    "e := 0. [e < 2] whileTrue: [e := e + 1. B]",
    "e := 1. e > 0 ifTrue: [B]",
    "e := 1. [B] on: Error do: [:x | l := 0]",
    "e := 1. B",
];

fn method_bodies() -> Vec<String> {
    let mut out = Vec::new();
    for arm in ARMS {
        let matched = format!("(e match: [1 -> 5; _ -> {arm}])");
        for read in READS {
            for frame in FRAMES {
                let body = frame.replace('B', &read.replace('M', &matched));
                out.push(format!("l := 0. {body}. l"));
            }
        }
    }
    out
}

fn method_sources(body: &str) -> [String; 3] {
    let body = body.replace(". ", "\n    ");
    [
        format!("Object subclass: CarrierClass\n  class go =>\n    {body}\n"),
        format!("Value subclass: CarrierValue\n  go =>\n    {body}\n"),
        format!("Actor subclass: CarrierActor\n  state: n = 0\n\n  go =>\n    {body}\n"),
    ]
}

#[test]
fn a_match_whose_arm_is_a_construct_compiles_wherever_its_value_is_read() {
    let mut failures = Vec::new();
    for body in method_bodies() {
        for src in method_sources(&body) {
            let outcome = codegen_outcome(&src);
            if outcome != Ok(FieldCodegen::Compiles) {
                failures.push(format!("{src}\n{outcome:?}"));
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} failures:\n{}",
        failures.len(),
        failures.join("\n")
    );
}

#[test]
fn a_match_whose_arm_is_a_construct_passes_erlc() {
    for (i, arm) in ARMS.iter().enumerate() {
        let body = format!("l := 0. #(1, 2) do: [:e | l := (e match: [1 -> 5; _ -> {arm}])]. l");
        for (j, src) in method_sources(&body).iter().enumerate() {
            assert_compiles_through_erlc(&format!("carrier_value_{i}_{j}"), &codegen(src));
        }
    }
}

/// Constructs that end in a `^` on one path, so that the statement reading them
/// steps the state while it is built.
const RECEIVERS: &[&str] = &[
    "(e > 5 ifTrue: [w := e. true] ifFalse: [^e])",
    "(e > 5 ifTrue: [^e] ifFalse: [w := e. true])",
    "(e match: [1 -> (e > 5 ifTrue: [w := e. true] ifFalse: [^e]); _ -> false])",
    "([w := e. e > 5] on: Error do: [:x | ^e])",
    "([w := e. e > 5] ensure: [0])",
];

/// What the receiver `R` is sent, itself a construct.
const SENDS: &[&str] = &[
    "R ifTrue: [Error signal: \"m\"]",
    "R ifTrue: [v := e. v] ifFalse: [0]",
    "R ifFalse: [^0]",
];

/// Where that statement `S` stands in the body around it.
const STATEMENTS: &[&str] = &["S", "S. l := e", "l := e. S", "e > 0 ifTrue: [S]"];

/// Bodies the statement stands in beyond [`FRAMES`].
const HANDLER_FRAMES: &[&str] = &[
    "e := 1. [Error signal: \"m\"] on: Error do: [:x | B]",
    "e := 1. [B] ensure: [0]",
];

#[test]
fn a_construct_sent_to_a_construct_compiles_as_a_statement_of_any_body() {
    let mut rows = Vec::new();
    for receiver in RECEIVERS {
        for send in SENDS {
            let statement = send.replace('R', receiver);
            for around in STATEMENTS {
                let body = around.replace('S', &statement);
                for frame in FRAMES.iter().chain(HANDLER_FRAMES) {
                    let body = format!("l := 0. {}. l", frame.replace('B', &body));
                    rows.extend(method_sources(&body));
                }
            }
        }
    }
    let failures: Vec<String> = rows
        .iter()
        .filter_map(|src| match codegen_outcome(src) {
            Ok(FieldCodegen::Compiles) => None,
            other => Some(format!("{src}\n{other:?}")),
        })
        .collect();
    assert!(
        failures.is_empty(),
        "{} of {} rows fail:\n{}",
        failures.len(),
        rows.len(),
        failures.join("\n")
    );
}

/// `do:` folds at the prompt whose body assigns only in a block that is no
/// construct, so that the body advances nothing.
const PROMPT_FOLDS: &[&str] = &[
    "#(1) do: [:e | B]",
    "d do: [:e | B]",
    "d doWithKey: [:e :f | B]",
    "d keysAndValuesDo: [:e :f | B]",
    "#(1) eachWithIndex: [:e :f | B]",
    "#(1) do: [:g | #(1) do: [:e | B]]",
];

const PROMPT_BODIES: &[&str] = &["d at: e ifAbsent: [w := 1. w]", "[w := 1. w]"];

fn prompt_inputs() -> Vec<String> {
    PROMPT_FOLDS
        .iter()
        .flat_map(|fold| PROMPT_BODIES.iter().map(|b| fold.replace('B', b)))
        .map(|fold| format!("d := #{{1 => 2}}. {fold}. d\n"))
        .collect()
}

#[test]
fn a_prompt_fold_that_advances_nothing_hands_the_bindings_on() {
    for input in prompt_inputs() {
        if let Err(e) = compile_repl(&input) {
            panic!("{input}: {e}");
        }
    }
}

#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_a_fold_value_taken_for_the_bindings() {
    let mut reported = 0;
    for input in prompt_inputs() {
        if let Err(report) = fault::with(Fault::FoldValueAsStateMap, || compile_repl(&input)) {
            assert!(report.contains("FoldLocalsNotCarried"), "{input}: {report}");
            reported += 1;
        }
    }
    assert!(reported >= 5, "only {reported} inputs reach the lowering");
}
