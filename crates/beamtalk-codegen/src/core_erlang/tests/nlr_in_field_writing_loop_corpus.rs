// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4523 (ADR 0146 P0): a `^` in a loop body stores and carries a state that
//! includes every field the loop wrote so far, in every loop mode.
//!
//! `1 to: 5 do: [:i | self.n := i. k := i. i == 3 ifTrue: [^k]]` answers 3 and
//! leaves `n` at 3. The corpus is loop shape x `^` position x field write
//! before/after the `^`: every case is verifier-clean and `erlc`-valid.
//! (BT-5950: the `Hybrid` loop mode that this was once the gate against is
//! deleted.)

use super::assert_all_compile_through_erlc;
use super::codegen;

const HEADER: &str = "Actor subclass: NlrFieldWriteProbe
  state: n = 0
";

/// The loops, with body `BODY` and an index (or local) `i`.
const LOOPS: &[(&str, &str)] = &[
    ("to_do", "    1 to: 5 do: [:i | BODY].\n"),
    ("to_by_do", "    1 to: 5 by: 2 do: [:i | BODY].\n"),
    // BT-6689: a `do:` over an Interval written in place is a counted loop.
    ("interval_do", "    (1 to: 5) do: [:i | BODY].\n"),
    ("interval_by_do", "    (5 to: 1 by: -2) do: [:i | BODY].\n"),
    ("times_repeat", "    i := 3.\n    5 timesRepeat: [BODY].\n"),
    ("while_true", "    i := 3.\n    [true] whileTrue: [BODY].\n"),
    (
        "while_false",
        "    i := 3.\n    [false] whileFalse: [BODY].\n",
    ),
    // Fold modes: the invariant holds there too.
    ("do", "    #(1, 2, 3) do: [:i | BODY].\n"),
    (
        "inject_into",
        "    #(1, 2, 3) inject: 0 into: [:a :i | BODY. a].\n",
    ),
];

/// Where the `^` sits in the body.
const RETURNS: &[(&str, &str)] = &[
    ("if_true", "i == 3 ifTrue: [^k]"),
    ("if_true_if_false", "i == 3 ifTrue: [^k] ifFalse: [nil]"),
    ("if_false", "i == 3 ifFalse: [^k]"),
    ("nested_if", "i == 3 ifTrue: [k == 3 ifTrue: [^k]]"),
    ("bare", "^k"),
];

/// The field write before or after the `^`.
const ORDERS: &[(&str, &str)] = &[
    ("write_before", "self.n := i. k := i. RET"),
    ("write_after", "k := i. RET. self.n := i"),
];

/// A `^` in a while loop's condition, with the field write in its body.
const CONDITION_RETURNS: &[(&str, &str)] = &[
    (
        "while_true_condition",
        "    i := 3.\n    [i == 3 ifTrue: [^k]. true] whileTrue: [self.n := i. k := i].\n",
    ),
    (
        "while_false_condition",
        "    i := 3.\n    [i == 3 ifTrue: [^k]. false] whileFalse: [self.n := i. k := i].\n",
    ),
];

fn corpus() -> Vec<(String, String)> {
    let mut out = Vec::new();
    for (loop_name, lp) in LOOPS {
        for (ret_name, ret) in RETURNS {
            for (order_name, order) in ORDERS {
                let body = order.replace("RET", ret);
                out.push((
                    format!("{loop_name} / {ret_name} / {order_name}"),
                    lp.replace("BODY", &body),
                ));
            }
        }
    }
    for (name, lp) in CONDITION_RETURNS {
        out.push(((*name).to_string(), (*lp).to_string()));
    }
    out.into_iter()
        .map(|(name, lp)| {
            (
                name,
                format!("{HEADER}\n  probe =>\n    k := 0.\n{lp}    k\n"),
            )
        })
        .collect()
}

/// Every shape is verifier-clean and compiles through `erlc`.
#[test]
fn nlr_in_a_field_writing_loop_corpus_is_clean_in_every_mode() {
    let mut failures = Vec::new();
    let mut rows = Vec::new();
    for (name, src) in corpus() {
        match std::panic::catch_unwind(|| codegen(&src)) {
            Ok(code) => {
                rows.push((name, code));
            }
            Err(_) => failures.push(format!("{name}: fails verified codegen:\n{src}")),
        }
    }
    assert!(
        failures.is_empty(),
        "{} case(s) failed:\n\n{}",
        failures.len(),
        failures.join("\n\n")
    );
    assert_all_compile_through_erlc(&rows);
}
