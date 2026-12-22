// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3811: a field rebind nested in a loop body is lowered in the caller's frame.
//!
//! `self.m := (self.n := i)` in a loop body writes two fields, one nested in the other's
//! right-hand side. The invariant is `VerifyError::BindFrameMismatch` (every `Bind` targets
//! the frame that encloses it). [`field_rebind_is_verified_in_every_loop_and_container`]
//! proves it over loop shape x enclosing container x write shape: each program must pass
//! the debug `ThreadedIr` verifier and compile through `erlc`. (BT-5950: the `Hybrid` loop
//! mode this was written against is deleted, and an actor method lowers in cell mode, so
//! the programs no longer reach a field-parameter rebind; the corpus keeps every case and
//! pins that the same shapes still compile.)

use super::{assert_compiles_through_erlc, codegen};
use std::panic::{AssertUnwindSafe, catch_unwind};

const HEADER: &str = "Actor subclass: FieldRebindProbe
  state: n = 0
  state: m = 0
  state: k = 0

  bump -> Integer =>
    self.n := self.n + 1
    self.n

  take: x -> Integer => x
  take: x with: y -> Integer => x
";

/// A loop whose body is `BODY` and whose index is `i`, ending in the method's value.
const LOOPS: &[(&str, &str)] = &[
    (
        "while_true",
        "    i := 0.\n    [true] whileTrue: [BODY. i := nil].\n    self.n\n",
    ),
    (
        "while_false",
        "    i := 0.\n    [true] whileFalse: [BODY. i := nil].\n    self.n\n",
    ),
    ("to_do", "    1 to: 3 do: [:i | BODY].\n    self.n\n"),
    ("do", "    #(1, 2) do: [:i | BODY].\n    self.n\n"),
    (
        "inject_into",
        "    #(1, 2) inject: 0 into: [:a :i | BODY. a].\n    self.n\n",
    ),
    // BT-6689: a `do:` over an Interval written in place is a counted loop.
    (
        "interval_do",
        "    (1 to: 3) do: [:i | BODY].\n    self.n\n",
    ),
];

/// What encloses the write statement `STMT` inside the loop body.
const CONTAINERS: &[(&str, &str)] = &[
    ("bare", "STMT"),
    ("if_true_arm", "i > 0 ifTrue: [STMT]"),
    ("if_false_arm", "i > 5 ifFalse: [STMT]"),
    (
        "if_true_if_false_arms",
        "i > 1 ifTrue: [STMT] ifFalse: [self.k := i]",
    ),
    ("nested_if_arm", "i > 0 ifTrue: [i < 9 ifTrue: [STMT]]"),
    (
        "arm_then_state_read",
        "i > 0 ifTrue: [STMT. self.k := self.n + self.m]",
    ),
    ("block_value_body", "[STMT] value"),
    ("block_value_arg", "[:x | STMT. x] value: i"),
    ("nested_do", "#(1) do: [:e | STMT]"),
    ("on_do_protected", "[STMT] on: Error do: [:e | 0]"),
    ("ensure_body", "[STMT] ensure: [self.k := 1]"),
];

/// The write: a field write with a nested field write, self-send or read around it.
const WRITES: &[(&str, &str)] = &[
    ("nested_rhs", "self.m := (self.n := i)"),
    ("binary_operand_rhs", "self.m := 1 + (self.n := i)"),
    ("triple_nested_rhs", "self.k := (self.m := (self.n := i))"),
    ("send_arg_in_rhs", "self.m := (self take: (self.n := i))"),
    ("self_send_in_nested_rhs", "self.m := (self.n := self bump)"),
    (
        "nested_rhs_then_read",
        "self.m := (self.n := i). self.k := self.n + self.m",
    ),
];

/// One family per loop of [`LOOPS`] (`per_family_tests!`, BT-3888).
const LOOP_FAMILIES: &[std::ops::Range<usize>] = &[0..1, 1..2, 2..3, 3..4, 4..5, 5..6];

/// The field rebind proof over one family of [`LOOPS`] x every
/// container x every write: the whole proof is the per-loop tests below.
fn field_rebind_is_verified_in_every_loop_and_container(loops: &[(&str, &str)]) {
    let mut failures: Vec<String> = Vec::new();
    for (loop_name, lp) in loops {
        for (container_name, container) in CONTAINERS {
            let methods: Vec<(&str, String)> = WRITES
                .iter()
                .enumerate()
                .map(|(i, (write_name, write))| {
                    let stmt = container.replace("STMT", write);
                    (
                        *write_name,
                        format!("  probe{i} =>\n{}", lp.replace("BODY", &stmt)),
                    )
                })
                .collect();
            // One program per (loop, container) over every write at once...
            let all: Vec<&str> = methods.iter().map(|(_, m)| m.as_str()).collect();
            let src = format!("{HEADER}\n{}", all.join("\n"));
            let compiles = |src: &str| {
                catch_unwind(AssertUnwindSafe(|| {
                    let code = codegen(src);
                    assert_compiles_through_erlc("test", &code);
                    code
                }))
            };
            match compiles(&src) {
                Ok(_) => {}
                // ...and one per write only when that fails, so a failure names its case.
                Err(_) => {
                    for (write_name, method) in &methods {
                        let single = format!("{HEADER}\n{method}");
                        if compiles(&single).is_err() {
                            failures.push(format!(
                                "{loop_name} / {container_name} / {write_name}:\n{single}"
                            ));
                        }
                    }
                }
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} field-rebind case(s) fail verified codegen:\n\n{}",
        failures.len(),
        failures.join("\n\n")
    );
}

beamtalk_core::per_family_tests! {
    list = LOOPS,
    families = LOOP_FAMILIES,
    check = field_rebind_is_verified_in_every_loop_and_container,
    partition = the_field_rebind_tests_cover_every_loop,
    field_rebind_is_verified_in_every_while_true_container => 0,
    field_rebind_is_verified_in_every_while_false_container => 1,
    field_rebind_is_verified_in_every_to_do_container => 2,
    field_rebind_is_verified_in_every_do_container => 3,
    field_rebind_is_verified_in_every_inject_into_container => 4,
    field_rebind_is_verified_in_every_interval_do_container => 5,
}
