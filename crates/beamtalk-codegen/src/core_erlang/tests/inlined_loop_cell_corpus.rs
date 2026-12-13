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

/// One cell of the grid.
struct Cell {
    src: String,
    selector: &'static str,
    /// The body holds a real closure of its own (`inject:into:`, `on:do:`,
    /// `ensure:`, a non-inlined `ifTrue:`), which legitimately keeps the API
    /// path.
    holds_closure: bool,
    /// Under the pre-BT-6094 lowering a block that *reads* a field carries a
    /// `let _ASCapture = take() in` ahead of its `fun`, which is what
    /// `verify_inlined_loop_block` reads. A block that only writes fields still
    /// goes through the API (`put/3` takes `Self`, not the capture) but has no
    /// capture to see, so the check cannot flag it: a `repeat` has no
    /// condition, so a write-only body has no read to carry one.
    capture_visible: bool,
    /// The cell belongs to `scope_branch_programs` (the base grid otherwise).
    scope_branch: bool,
}

/// `(text, reads_field)`: condition blocks, every shape of field access the
/// plain lowering sees.
const CONDITIONS: [(&str, bool); 5] = [
    ("self.n < 5", true),
    ("self.n > 0", true),
    ("self.n + self.m < 9", true),
    ("self.m := self.m + 1. self.m < 4", true),
    ("self tick > 0", false),
];

/// `(text, reads_field)`: body statements.
const BODIES: [(&str, bool); 6] = [
    ("self.n := self.n - 1", true),
    ("self.n := self.n + 1", true),
    ("self.n := self.m", true),
    ("self.n := self.n + 1. self.m := self.m + self.n", true),
    ("self tick", false),
    ("self.m := self.n * 2. self.n := self.m - 1", true),
];

/// The source of a `run` method holding one loop.
fn loop_source(pre: &str, selector: &str, cond: &str, body: &str) -> String {
    if selector == "repeat" {
        // `repeat` has no condition. It never ends here: only the lowering of
        // its body is under test.
        format!("{pre}  tick => self.n\n\n  run =>\n    [{body}] repeat\n    self.n\n")
    } else {
        // `whileFalse:` loops until the condition holds: same shapes.
        format!("{pre}  tick => self.n\n\n  run =>\n    [{cond}] {selector} [{body}]\n    self.n\n")
    }
}

/// Every cell of the grid.
fn programs() -> Vec<Cell> {
    let mut out = Vec::new();
    for selector in LOOPS {
        for (body, body_reads) in BODIES {
            let conds: &[(&str, bool)] = if selector == "repeat" {
                &[("", false)]
            } else {
                &CONDITIONS
            };
            for &(cond, cond_reads) in conds {
                out.push(Cell {
                    src: loop_source(PREAMBLE, selector, cond, body),
                    selector,
                    holds_closure: false,
                    capture_visible: cond_reads || body_reads,
                    scope_branch: false,
                });
            }
        }
    }
    out.extend(scope_branch_programs());
    out
}

/// Moving a loop block from closure scope to method scope also switches the
/// branches inside it that test `in_method_cell_mode()`: a sealed class's
/// self-send is bound statically, a block-local assignment goes through
/// `threaded_expression`, producers (`inject:into:`, `on:do:`, `ensure:`, `^`)
/// see an `Actor` rather than a `Class` root, and `fieldAt:` / `hasField:` read
/// the cell. One program per branch, each in a plain loop (`whileTrue:`,
/// `whileFalse:` and `repeat`), over an unsealed and a sealed `Probe`.
fn scope_branch_programs() -> Vec<Cell> {
    // `(body, holds_closure, reads_field)`.
    let bodies = [
        // sealed self-send beside a field write
        ("self.n := self tick + 1", false, false),
        // a block temp assigned in the body
        ("t := self.n. self.n := t + 1", false, true),
        // a producer writing a block temp
        (
            "self.n := (#(1, 2) inject: 0 into: [:a :b | a + b + self.n])",
            true,
            true,
        ),
        // a nested loop
        (
            "[self.m < 3] whileTrue: [self.m := self.m + 1]. self.n := self.m",
            false,
            true,
        ),
        // protected regions
        ("[self.n := self.n + 1] on: Error do: [:e | 0]", true, true),
        (
            "[self.n := self.n + 1] ensure: [self.m := self.m + 1]",
            true,
            true,
        ),
        // a `super` send (its capture is the method's `State`, not `take()`)
        ("self.m := super printString", false, false),
        // a non-local return directly in the body
        ("self.n := self.n + 1. ^ self.m", false, true),
        // a non-local return from a non-inlined `ifTrue:` (an untyped
        // receiver, so a send with a real closure)
        (
            "self.n := self.n + 1. self.n > 9 ifTrue: [^ self.n]",
            true,
            true,
        ),
        // reflection on the cell
        ("self fieldAt: #n put: (self fieldAt: #m) + 1", false, true),
        (
            "(self hasField: #n) ifTrue: [self.n := self.n + 1]",
            true,
            true,
        ),
    ];
    let mut out = Vec::new();
    for sealed in ["", "sealed "] {
        let pre = format!("{sealed}Actor subclass: Probe\n  state: n = 0\n  state: m = 0\n\n");
        for (body, holds_closure, body_reads) in bodies {
            for selector in LOOPS {
                // The `while` conditions read `self.n`; a `repeat` has none.
                out.push(Cell {
                    src: loop_source(&pre, selector, "self.n < 5", body),
                    selector,
                    holds_closure,
                    capture_visible: selector != "repeat" || body_reads,
                    scope_branch: true,
                });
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

/// Whether the loop reaches `inlined_block_doc` / `inlined_block_expr_doc`: it
/// binds its condition as a `CondFun` fun (a block that cannot be an
/// expression) or, BT-6136, as a `CondVal` expression. A literal `repeat` is a
/// `[true] whileTrue:` (BT-4589), so every plain loop binds one of the two.
fn lowers_an_inlined_loop(out: &str) -> bool {
    ["_CondFun@", "_BodyFun@", "_CondVal@"]
        .iter()
        .any(|stem| out.contains(stem))
}

/// Whether any `CondFun`/`BodyFun`/`CondVal` the loop binds is capture-wrapped
/// (a closure, not an in-place block).
fn binds_a_loop_fun_through_a_capture(out: &str) -> bool {
    ["_CondFun@", "_BodyFun@", "_CondVal@"].iter().any(|stem| {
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
    for cell in programs() {
        let (src, selector) = (&cell.src, cell.selector);
        assert_eq!(report(src, None), None, "{src}");
        let out = codegen(src);
        assert!(
            !binds_a_loop_fun_through_a_capture(&out),
            "{selector}: a loop block was lowered as a closure:\n{src}\n{out}"
        );
        if !cell.holds_closure && lowers_an_inlined_loop(&out) {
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
    let (mut base_rejected, mut scope_rejected) = (0, 0);
    for cell in programs() {
        let (src, selector) = (&cell.src, cell.selector);
        let out = codegen(src);
        // Only a loop that lowers through `inlined_block_doc` (it binds a
        // `CondFun`/`BodyFun`) whose block carries a capture is visible to
        // the check (see `Cell::capture_visible`).
        if !cell.capture_visible || !lowers_an_inlined_loop(&out) {
            continue;
        }
        match report(src, Some(Fault::InlinedLoopBlockAsClosure)) {
            Some(r) => {
                assert!(r.contains("InlinedLoopBlockOnApiPath"), "{r}\n{src}");
                if cell.scope_branch {
                    scope_rejected += 1;
                } else {
                    base_rejected += 1;
                }
            }
            None => panic!("{selector}: not rejected:\n{src}"),
        }
    }
    // A floor per axis: the base grid alone could otherwise carry the count
    // while every scope-branch cell stopped reaching `inlined_block_doc`.
    assert!(
        base_rejected > 50,
        "{base_rejected} base-grid cells rejected: the grid is vacuous"
    );
    assert!(
        scope_rejected > 40,
        "{scope_rejected} scope-branch cells rejected: those axes are vacuous"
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
        .map(|(i, cell)| (format!("{}#{i}", cell.selector), codegen(&cell.src)))
        .collect();
    super::assert_all_compile_through_erlc(&compiled);
}
