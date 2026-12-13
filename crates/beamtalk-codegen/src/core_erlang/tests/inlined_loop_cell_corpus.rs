// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6094: the condition and body of a loop a cell-mode actor method runs in
//! place (`whileTrue:`, `whileFalse:`, `repeat`) never leave the method, so
//! their field accesses use the inline cell form of straight-line method code
//! (ADR 0156), not the closure API path (`take()` capture, `get/3`, `put/3`
//! with the `at_home` check on every iteration).
//!
//! 1. Over a generated grid of loops, the lowering is verifier-clean and no
//!    inlined loop block is wrapped in a capture.
//! 2. With the pre-BT-6094 lowering switched on
//!    ([`Fault::InlinedLoopBlockAsClosure`]) the verifier rejects every cell
//!    that reaches an inlined block, so the check fails before the fix over the
//!    whole grid, not just the 11l repro.
//! 3. A block that is a real closure (stored, or passed to a send that is not
//!    inlined) keeps the capture and the API path.

use super::codegen;
use crate::core_erlang::fault::{Fault, with};

const PREAMBLE: &str = "Actor subclass: Probe\n  state: n = 0\n  state: m = 0\n\n";

const LOOPS: [&str; 3] = ["whileTrue:", "whileFalse:", "repeat"];

/// Condition blocks: every shape of field access the plain lowering sees.
const CONDITIONS: [&str; 5] = [
    "self.n < 5",
    "self.n > 0",
    "self.n + self.m < 9",
    "self.m := self.m + 1. self.m < 4",
    "self tick > 0",
];

/// Body statements.
const BODIES: [&str; 6] = [
    "self.n := self.n - 1",
    "self.n := self.n + 1",
    "self.n := self.m",
    "self.n := self.n + 1. self.m := self.m + self.n",
    "self tick",
    "self.m := self.n * 2. self.n := self.m - 1",
];

/// `(source, selector, touches_field)` for every cell of the grid. A loop whose
/// blocks read or write no field never captures the cell (no capture is
/// emitted for an unused closure), so there is nothing for the check to reject.
fn programs() -> Vec<(String, &'static str, bool)> {
    let mut out = Vec::new();
    for selector in LOOPS {
        for body in BODIES {
            if selector == "repeat" {
                // `repeat` has no condition. It never ends here: only the
                // lowering of its body is under test.
                out.push((
                    format!(
                        "{PREAMBLE}  tick => self.n\n\n  run =>\n    [{body}] repeat\n    self.n\n"
                    ),
                    selector,
                    body.contains("self."),
                ));
                continue;
            }
            for cond in CONDITIONS {
                // `whileFalse:` loops until the condition holds: same shapes.
                out.push((
                    format!(
                        "{PREAMBLE}  tick => self.n\n\n  run =>\n    [{cond}] {selector} [{body}]\n    self.n\n"
                    ),
                    selector,
                    cond.contains("self.") || body.contains("self."),
                ));
            }
        }
    }
    out
}

/// The panic message of compiling `src` under `fault` (a verifier finding is
/// a debug-build panic), or `None` when it compiles.
fn report(src: &str, fault: Option<Fault>) -> Option<String> {
    let run = || std::panic::catch_unwind(|| codegen(src));
    let result = match fault {
        Some(f) => with(f, run),
        None => run(),
    };
    result.err().map(|payload| {
        payload
            .downcast_ref::<String>()
            .cloned()
            .or_else(|| payload.downcast_ref::<&str>().map(ToString::to_string))
            .unwrap_or_default()
    })
}

/// Whether any `CondFun`/`BodyFun` the loop binds is a capture-wrapped fun.
fn binds_a_loop_fun_through_a_capture(out: &str) -> bool {
    ["_CondFun@", "_BodyFun@"].iter().any(|stem| {
        out.match_indices(stem).any(|(at, _)| {
            let rest = &out[at..];
            let Some(eq) = rest.find(" = ") else {
                return false;
            };
            rest[eq + 3..].starts_with("let _ASCapture")
        })
    })
}

#[test]
fn inlined_loop_blocks_use_the_inline_cell_form() {
    let mut plain = 0;
    for (src, selector, _) in programs() {
        assert_eq!(report(&src, None), None, "{src}");
        let out = codegen(&src);
        assert!(
            !binds_a_loop_fun_through_a_capture(&out),
            "{selector}: a loop block was lowered as a closure:\n{src}\n{out}"
        );
        if out.contains("_CondFun@") || out.contains("_BodyFun@") {
            plain += 1;
            // No per-iteration runtime API call: the only API path left in
            // these methods is the method's own entry/exit bracket.
            for api in ["'get'(Self, 'n'", "'put'(Self, 'n'", "'get'(Self, 'm'"] {
                assert!(!out.contains(api), "{selector}: `{api}` in:\n{src}\n{out}");
            }
        }
    }
    assert!(plain > 20, "{plain} plain loops: the grid is vacuous");
}

#[test]
fn the_pre_fix_lowering_is_rejected_over_the_whole_grid() {
    let mut rejected = 0;
    for (src, selector, touches_field) in programs() {
        let out = codegen(&src);
        if !touches_field || !(out.contains("_CondFun@") || out.contains("_BodyFun@")) {
            continue; // threaded lowering, or no field access: nothing to reject
        }
        match report(&src, Some(Fault::InlinedLoopBlockAsClosure)) {
            Some(r) => {
                assert!(r.contains("InlinedLoopBlockOnApiPath"), "{r}\n{src}");
                rejected += 1;
            }
            None => panic!("{selector}: not rejected:\n{src}"),
        }
    }
    assert!(
        rejected > 20,
        "{rejected} cells rejected: the grid is vacuous"
    );
}

#[test]
fn a_real_closure_in_a_loop_body_keeps_the_capture_and_the_api_path() {
    let src = format!(
        "{PREAMBLE}  run =>\n    [self.n < 5] whileTrue: [self.n := self.n + 1. self.m := #(1, 2) collect: [:x | x + self.n]]\n    self.m\n"
    );
    assert_eq!(report(&src, None), None, "{src}");
    let out = codegen(&src);
    assert!(
        out.contains("'beamtalk_actor_state':'get'(Self, 'n', _ASCapture"),
        "the collect: block reads through its capture:\n{out}"
    );
}

#[test]
fn a_stored_block_keeps_the_capture_and_the_api_path() {
    let src = format!(
        "{PREAMBLE}  run =>\n    b := [self.n := self.n + 1].\n    [self.n < 5] whileTrue: [b value]\n    self.n\n"
    );
    assert_eq!(report(&src, None), None, "{src}");
    let out = codegen(&src);
    assert!(
        out.contains("'beamtalk_actor_state':'put'(Self, 'n', _ASVal"),
        "the stored block writes through the API:\n{out}"
    );
    assert!(out.contains("'take'()"), "stored block captures:\n{out}");
}

/// The lowering's output is valid Core Erlang: every cell of the grid
/// compiles through `erlc`.
#[test]
fn every_cell_of_the_grid_compiles_through_erlc() {
    let compiled: Vec<(String, String)> = programs()
        .into_iter()
        .enumerate()
        .map(|(i, (src, selector, _))| (format!("{selector}#{i}"), codegen(&src)))
        .collect();
    super::assert_all_compile_through_erlc(&compiled);
}
