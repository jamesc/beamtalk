// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7162: a conditional, `on:do:` or `ensure:` at the prompt whose block is a
//! variable or a plain value, with a receiver that writes a variable of its own.
//!
//! Nothing of such a send is inlined: it answers a plain value. It counted as a
//! construct that hands on the state its receiver
//! writes, so whatever enclosed it asked for a `{Value, Bindings}` pair. Most
//! enclosing constructs refused to compile; a `match:` arm handed the plain
//! value on, which raised `badarg`, or replaced the session's bindings when the
//! value was a pair itself.

use super::ensure_relay_corpus::compile_repl;
#[cfg(debug_assertions)]
use crate::core_erlang::fault::{self, Fault};

/// Constructs that write only a variable of their own (`w`).
const RECEIVERS: &[&str] = &[
    "(n ifNotNil: [:e | w := 5. w])",
    "(n > 3 ifTrue: [w := true. w] ifFalse: [false])",
    "(#(1) inject: true into: [:s :e | w := s. w])",
    "([w := true. w] on: Error do: [:e | false])",
];

/// Conditionals on the receiver `R` that are not inlined.
const CONDITIONALS: &[&str] = &[
    "(R ifNil: f)",
    "(R ifNil: 7)",
    "(R ifNotNil: f)",
    "(R ifNil: f ifNotNil: f)",
    "(R ifNotNil: f ifNil: f)",
    "(R ifTrue: f)",
    "(R ifFalse: f)",
    "(R ifTrue: f ifFalse: f)",
];

/// Exception constructs that run a closure.
const EXCEPTIONS: &[&str] = &[
    "([w := 5. w] ensure: 7)",
    "([w := 5. w] ensure: f)",
    "([w := 5. w] on: Error do: f)",
    "(f on: Error do: [:x | w := 5. w])",
    "(f ensure: [w := 5. w])",
];

/// Where the send `C` stands.
const POSITIONS: &[&str] = &[
    "C",
    "r := C",
    "3 match: [v -> C; _ -> 0]",
    "r := 3 match: [v when: [v > 0] -> C; _ -> 0]",
    "3 match: [#[v] -> 1; _ -> C]",
    "r := true ifTrue: [C] ifFalse: [0]",
    "#(1) do: [:i | C]",
    "#(1) collect: [:i | C]",
    "[C] on: Error do: [:x | 0]",
];

fn inputs() -> Vec<String> {
    let conditionals = RECEIVERS
        .iter()
        .flat_map(|r| CONDITIONALS.iter().map(|c| c.replace('R', r)));
    conditionals
        .chain(EXCEPTIONS.iter().map(ToString::to_string))
        .flat_map(|c| POSITIONS.iter().map(move |p| p.replace('C', &c)))
        .map(|body| format!("n := 4. f := [7]. {body}. n\n"))
        .collect()
}

#[test]
fn a_construct_on_a_block_variable_answers_a_plain_value_everywhere() {
    let failures: Vec<String> = inputs()
        .into_iter()
        .filter_map(|input| compile_repl(&input).err().map(|e| format!("{input}{e}")))
        .collect();
    assert!(
        failures.is_empty(),
        "{} failures:\n{}",
        failures.len(),
        failures.join("\n")
    );
}

#[cfg(debug_assertions)]
#[test]
fn counted_as_a_construct_it_is_refused_and_never_taken_apart() {
    let mut in_match = 0;
    let mut elsewhere = 0;
    for input in inputs() {
        if let Err(why) = fault::with(Fault::ConstructOnBlockVariableThreads, || {
            compile_repl(&input)
        }) {
            if why.contains("a match: arm that threads") {
                in_match += 1;
            } else {
                elsewhere += 1;
            }
        }
    }
    assert!(
        in_match >= 24 && elsewhere >= 24,
        "refused: {in_match} in a match: arm, {elsewhere} elsewhere"
    );
}
