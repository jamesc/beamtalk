// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4121 / BT-5982: loops in an actor method (cell mode, ADR 0156): no loop
//! brackets anything, and a `^` in a loop body answers the live cell. (The
//! bracketing proofs of ADR 0137 went with the threaded lowering.)

use super::codegen;

/// The panic message of compiling `src` (a verifier finding is a
/// debug-build panic), or `None` when it compiles.
fn enforce_report(src: &str) -> Option<String> {
    match std::panic::catch_unwind(|| codegen(src)) {
        Ok(_) => None,
        Err(payload) => Some(
            payload
                .downcast_ref::<String>()
                .cloned()
                .or_else(|| {
                    payload
                        .downcast_ref::<&str>()
                        .map(std::string::ToString::to_string)
                })
                .unwrap_or_else(|| "<non-string panic>".to_string()),
        ),
    }
}

const ACTOR_PREAMBLE: &str = "Actor subclass: Probe\n  state: n = 0\n\n";

/// BT-4194: the `[...] value` block in a `do:` body is lowered over a scratch
/// map seeded fresh from the loop's locals; a bracket on its guarded operator
/// stored that scratch map into the cell, so the enclosing loop's reload read
/// it back as the `State` and the nest answered stale values. Inside a loop
/// that holds no whole `State` the operator is covered by the loop's bracket
/// instead.
fn loop_nest_value_block(iter: &str) -> String {
    format!(
        "{ACTOR_PREAMBLE}  run: c =>\n    t := 0.\n    m := 0.\n    [m < 2] whileTrue: [m := m + 1. #(1, 2) {iter} [:z | u := 0. [u := u + 1] value. t := u]].\n    t\n"
    )
}

#[test]
fn value_block_over_scratch_in_stateless_loop_does_not_bracket_its_scratch() {
    let src = loop_nest_value_block("do:");
    // Verifier-clean (a debug-build verifier finding would panic here).
    assert_eq!(enforce_report(&src), None);
    let out = codegen(&src);
    let seeded = out.find("_SeededState").expect("seeded scratch map");
    let region_end = out[seeded..].find("_FoldResult").expect("fold result");
    assert!(
        !out[seeded..seeded + region_end].contains("'store'"),
        "scratch map stored into the cell:\n{out}"
    );
}

#[test]
fn collect_twin_of_value_block_over_scratch_is_verifier_clean() {
    assert_eq!(enforce_report(&loop_nest_value_block("collect:")), None);
}

#[test]
fn numeric_loop_keeps_direct_params() {
    // Gate 3 pin (BT-4121): an arithmetic loop over untyped locals keeps
    // its direct parameters — it is bracketed around the loop, never
    // threaded through it.
    let out = codegen(&format!(
        "{ACTOR_PREAMBLE}  sum: items =>\n    acc := 0.\n    items do: [:m | acc := acc + 1].\n    acc\n"
    ));
    assert_eq!(out.matches("'take'").count(), 1, "takes:\n{out}");
    assert!(
        out.contains(", Acc@, ") && !out.contains("{Acc@}"),
        "bare-accumulator seed kept (no tuple, no map threading):\n{out}"
    );
    assert!(
        !out.contains("let _Synced"),
        "no per-operator bracket:\n{out}"
    );
}

#[test]
fn early_return_in_loop_lowers_in_cell_mode() {
    // BT-5981: a `^` in a loop body no longer opts out of cell mode, so the
    // method lowers in cell mode (the `_EntryStore` entry) and the `^` answers the cell
    // as it stands (a field write made before it survives).
    for body in [
        "run: xs =>\n    xs do: [:m | self.n := m. ^ m]\n    self.n\n",
        "run: xs =>\n    acc := 0.\n    xs do: [:m | acc := acc + m. ^ acc]\n    acc\n",
        // A `^` in the loop's condition (receiver) block.
        "run: n =>\n    i := 0.\n    [self.n := i. i == 3 ifTrue: [^ i]. i < n] whileTrue: [i := i + 1]\n    self.n\n",
    ] {
        let src = format!("{ACTOR_PREAMBLE}  {body}");
        let out = codegen(&src);
        assert!(
            out.contains("_EntryStore"),
            "the method lowers in cell mode:\n{out}"
        );
        assert!(out.contains("'$bt_nlr'"), "nlr throw:\n{out}");
        // The throw carries the live cell (a closure's `view(Self, Capture)`,
        // or the cell read in place at the method root) and the catch commits
        // it, so a write made before the `^` survives.
        assert!(
            out.contains("'beamtalk_actor_state':'view'(Self")
                || out.contains("'element'(2, call 'erlang':'get'('$bt_actor_state'))})"),
            "throw carries the live cell:\n{out}"
        );
        assert!(
            out.contains("'beamtalk_actor_state':'commit'(Self"),
            "catch commits the cell:\n{out}"
        );
        assert_eq!(enforce_report(&src), None);
    }
}
