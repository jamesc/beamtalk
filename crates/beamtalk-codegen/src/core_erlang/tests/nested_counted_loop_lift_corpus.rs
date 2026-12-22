// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6032 (`StateAcc` family B), BT-6095: a counted loop nested in another
//! loop, whose body writes an outer local the outer loop threads, does not send
//! the outer loop to `StateAcc` in any scope: a cell scope (an actor method, an
//! actor closure, a class method; BT-6032) or a value type (BT-6095).
//!
//! **The invariant** (`ModeChoice` in
//! `control_flow/plan.rs`): an inner counted loop hands its threaded locals
//! back as a tuple (`DirectParams` or `TupleAcc`, never `StateAcc`: proof 1b),
//! and the outer loop rebinds them from it. Nothing in the outer loop's carrier
//! is a `{value, StateAcc}` tuple, so the outer loop carries exactly its
//! threaded locals and `DirectParams` is sound. BT-6095 lifted the value-type
//! half and deleted the guard and its fault
//! (`Fault::KeepNestedCountedLoopGuard`), so the pre-fix behaviour can no
//! longer be switched on for a real compile, and the
//! `NestedCountedLoopMutation` fallback label went with it (nothing produced it
//! any more). A guard that came back would be labelled `Other`, which the
//! verifier rejects outside the REPL (`StateAccLoopForUnexpectedReason`), and
//! proofs 2 and 4 (a loop is `StateAcc` or it is not) catch it on generated
//! code; proof 3 only pins that the retired census name is never printed again.
//!
//! **Proofs**, over a generated grid (outer form x inner form x body shape x
//! scope kind):
//!
//! 1. every cell compiles through the debug `ThreadedIr` verifier and each
//!    module through `erlc`;
//! 2. in every scope, a cell scope and a value type alike, no loop is
//!    `StateAcc` at all, so none for `NestedCountedLoopMutation` (the label
//!    this guard had, instead of the masks it used to fall into);
//! 3. no cell carries the retired census label
//!    (`StateAcc:NestedCountedLoopMutation`) and every cell passes the
//!    verifier: cells whose inner loop writes an outer local and cells whose
//!    inner loop writes only its own local are both counted, so the grid is
//!    not vacuous;
//! 4. a value type's nested-write cells are lowered the way a cell scope's
//!    are (`DirectParams` or `TupleAcc`), which `bt2363_nested_counted_loops`
//!    pinned as `StateAcc` before BT-6095;
//! 5. the REPL, the one other scope, never lowers a loop as `DirectParams`, so
//!    no outer loop sits over a `StateAcc` inner loop there.
//!
//! The runtime answers are `BUnit` cells:
//! `stdlib/test/nested_counted_loop_lift_test.bt`.

use super::{assert_all_compile_through_erlc, codegen, erlc_available, verifier_report};
use crate::core_erlang::threaded_ir::census::capture;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Scope {
    ActorMethod,
    ActorClosure,
    ClassMethod,
    ValueType,
}

const CELL_SCOPES: &[Scope] = &[Scope::ActorMethod, Scope::ActorClosure, Scope::ClassMethod];

const ALL_SCOPES: &[Scope] = &[
    Scope::ActorMethod,
    Scope::ActorClosure,
    Scope::ClassMethod,
    Scope::ValueType,
];

/// Outer letrec loops; `{s}` is the body. (A fold outer never consulted the
/// guard: it selects `TupleAcc`.)
const OUTERS: &[&str] = &[
    "1 to: 2 do: [:k | {s}]",
    "2 timesRepeat: [{s}]",
    "1 to: 4 by: 2 do: [:k | {s}]",
    // BT-6689: a `do:` over an Interval written in place is a counted loop.
    "(1 to: 2) do: [:k | {s}]",
    "j := 0. [j < 2] whileTrue: [j := j + 1. {s}]",
];

/// Inner counted loops writing the outer local `t`.
const INNERS: &[&str] = &[
    "1 to: 2 do: [:x | t := t + x]",
    "2 timesRepeat: [t := t + 1]",
    "1 to: 4 by: 2 do: [:x | t := t + x]",
    // BT-6689: a `do:` over an Interval written in place is a counted loop.
    "(1 to: 4 by: 2) do: [:x | t := t + x]",
    // Two levels down: the middle loop writes `t` through the innermost.
    "1 to: 2 do: [:y | 1 to: 2 do: [:x | t := t + x]]",
];

/// Body shapes around the inner loop `{i}`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Shape {
    /// The inner loop writes an outer local, and nothing else is notable.
    Plain,
    /// `{i}` is the right-hand side of an assignment.
    Assigned,
    /// The outer body also writes `t` itself.
    AlsoWrites,
    /// A self-send beside the inner loop.
    SelfSend,
    /// A field write beside the inner loop (not in a class method).
    FieldWrite,
}

const SHAPES: &[(Shape, &str)] = &[
    (Shape::Plain, "{i}"),
    (Shape::Assigned, "r := {i}"),
    (Shape::AlsoWrites, "{i}. t := t + 10"),
    (Shape::SelfSend, "self bump. {i}"),
    (Shape::SelfSend, "t := t + (self weigh: 1). {i}"),
    (Shape::FieldWrite, "{i}. self.total := self.total + 1"),
];

/// An inner loop that writes only its own local: the guard never applied.
const OWN_LOCAL: &str = "1 to: 2 do: [:x | u := x]";

const CLASS: &str = "NestedLoopProbe";

fn module(scope: Scope, methods: &str) -> String {
    match scope {
        Scope::ActorMethod | Scope::ActorClosure => format!(
            "Actor subclass: {CLASS}\n  state: total = 0\n\n  weigh: x => x + 1\n  bump => self.total := self.total + 1\n\n{methods}"
        ),
        Scope::ClassMethod => format!(
            "Object subclass: {CLASS}\n\n  class weigh: x => x + 1\n  class bump => 1\n\n{methods}"
        ),
        Scope::ValueType => format!(
            "Value subclass: {CLASS}\n  state: total = 0\n\n  weigh: x => x + 1\n  bump => self\n\n{methods}"
        ),
    }
}

/// A class has no fields; a value type's field write sends its loop to
/// `StateAcc` for its own guard (BT-6015), which this corpus does not probe.
fn applies(scope: Scope, shape: Shape) -> bool {
    !(shape == Shape::FieldWrite && matches!(scope, Scope::ClassMethod | Scope::ValueType))
}

fn method(scope: Scope, name: &str, outer: &str, body: &str) -> String {
    let loop_src = outer.replace("{s}", body);
    let side = if scope == Scope::ClassMethod {
        "class "
    } else {
        ""
    };
    // An actor closure: the loops run inside a block of the method, which
    // declares `t` itself (a stored block may not write an outer local).
    let lines = match scope {
        Scope::ActorClosure => format!("blk := [:ys | t := 0\n{loop_src}\nt]\nblk value: 1"),
        _ => format!("t := 0\n{loop_src}\nt"),
    };
    let indented = lines
        .lines()
        .map(|l| format!("    {l}"))
        .collect::<Vec<_>>()
        .join("\n");
    format!("  {side}{name} =>\n{indented}\n\n")
}

struct Cell {
    scope: Scope,
    /// The inner loop writes an outer local (the guard's own case).
    writes_outer: bool,
    method: String,
}

fn cells(scopes: &[Scope]) -> Vec<Cell> {
    let mut out = Vec::new();
    for &scope in scopes {
        for (o, outer) in OUTERS.iter().enumerate() {
            for (i, inner) in INNERS.iter().enumerate() {
                for (s, (shape, text)) in SHAPES.iter().enumerate() {
                    if !applies(scope, *shape) {
                        continue;
                    }
                    out.push(Cell {
                        scope,
                        writes_outer: true,
                        method: method(
                            scope,
                            &format!("probe{o}x{i}x{s}"),
                            outer,
                            &text.replace("{i}", inner),
                        ),
                    });
                }
            }
            out.push(Cell {
                scope,
                writes_outer: false,
                method: method(scope, &format!("own{o}"), outer, OWN_LOCAL),
            });
        }
    }
    out
}

/// The census lines of the loops of `src`: the (`meth=`, `mode=`) pairs.
fn modes(src: &str) -> Vec<(String, String)> {
    capture(|| codegen(src))
        .1
        .iter()
        .filter_map(|l| {
            let meth = l.split("meth=").nth(1)?.split(' ').next()?.to_string();
            let mode = l.split("mode=").nth(1)?.trim().to_string();
            Some((meth, mode))
        })
        .collect()
}

const NESTED_REASON: &str = "StateAcc:NestedCountedLoopMutation";

/// Proof 1: the whole grid compiles through the verifier and `erlc`.
#[test]
fn nested_counted_loop_lift_grid_compiles_through_verifier_and_erlc() {
    let all = cells(ALL_SCOPES);
    let mut rows = Vec::new();
    for &scope in ALL_SCOPES {
        let methods: String = all
            .iter()
            .filter(|c| c.scope == scope)
            .map(|c| c.method.as_str())
            .collect();
        let src = module(scope, &methods);
        super::assert_parses(&src);
        assert_eq!(verifier_report(&src, None), None, "{scope:?}");
        if erlc_available() {
            rows.push((format!("{scope:?}"), codegen(&src)));
        }
    }
    assert_all_compile_through_erlc(&rows);
}

/// Proof 2: in every scope no loop is `StateAcc` (per cell, so a regression
/// names its shape).
#[test]
fn nested_counted_loops_are_not_state_acc_in_any_scope() {
    let mut loops_seen = 0;
    for cell in cells(ALL_SCOPES) {
        let src = module(cell.scope, &cell.method);
        super::assert_parses(&src);
        let found = modes(&src);
        for (meth, mode) in &found {
            loops_seen += 1;
            assert!(
                !mode.starts_with("StateAcc"),
                "{:?}: {meth} {mode}\n{}",
                cell.scope,
                cell.method
            );
        }
    }
    assert!(
        loops_seen > 500,
        "{loops_seen} loops seen: the grid is vacuous"
    );
}

/// Proof 3: no cell, in any scope, carries the retired
/// `NestedCountedLoopMutation` census label. The label no longer exists, so
/// this cannot fail by itself: it is a name pin plus the verifier pass over
/// the grid, and proofs 2 and 4 are the regression guards. Cells whose inner
/// loop writes an outer local and cells that write only their own local are
/// both counted, so the check is not vacuous.
#[test]
fn no_cell_carries_the_retired_nested_counted_loop_label() {
    let mut writes_outer = 0;
    let mut own_local = 0;
    for cell in cells(ALL_SCOPES) {
        let src = module(cell.scope, &cell.method);
        let found = modes(&src);
        assert!(
            found.iter().all(|(_, m)| m != NESTED_REASON),
            "{:?}: {found:?}\n{}",
            cell.scope,
            cell.method
        );
        assert_eq!(
            verifier_report(&src, None),
            None,
            "{:?}\n{}",
            cell.scope,
            cell.method
        );
        if cell.writes_outer {
            writes_outer += 1;
        } else {
            own_local += 1;
        }
    }
    assert!(
        writes_outer > 200 && own_local > 5,
        "{writes_outer} {own_local}"
    );
}

/// Proof 4: a value type's nested-write cells are lowered like a cell scope's:
/// `DirectParams` or `TupleAcc`, never `StateAcc` (it was `StateAcc` before
/// BT-6095, `bt2363_nested_counted_loops`).
#[test]
fn value_type_lowers_the_nested_counted_loop_like_a_cell_scope() {
    let mut checked = 0;
    for cell in cells(&[Scope::ValueType]) {
        if !cell.writes_outer {
            continue;
        }
        let src = module(cell.scope, &cell.method);
        let found = modes(&src);
        assert!(!found.is_empty(), "{}", cell.method);
        assert!(
            found
                .iter()
                .all(|(_, m)| m == "DirectParams" || m == "TupleAcc"),
            "{found:?}\n{}",
            cell.method
        );
        checked += 1;
    }
    assert!(checked > 50, "{checked}");
}

/// Inner loops whose own guard (an inline conditional write of the outer
/// local) is not lifted outside a cell scope or a value type: the shape that
/// could make an inner loop `StateAcc` under a lifted outer loop.
const CONDITIONAL_INNERS: &[&str] = &[
    "2 timesRepeat: [true ifTrue: [t := t + 1]]",
    "1 to: 2 do: [:x | x > 1 ifTrue: [t := t + x]]",
    "1 to: 2 do: [:y | 1 to: 2 do: [:x | x > 1 ifTrue: [t := t + x]]]",
];

/// Proof 5 (REPL scope, the one scope that is neither a cell scope nor a value
/// type): a REPL input's loops thread bindings, not locals, so no loop is ever
/// `DirectParams`, and an outer loop cannot be `DirectParams` over a `StateAcc`
/// inner loop. Every nested-write shape of the grid, plus inner loops with a
/// conditional write, compiles as a REPL input (verifier on), as a top-level
/// statement and inside a block literal that declares its own local, and none is
/// `DirectParams`.
#[test]
fn repl_nested_counted_loops_are_never_direct_params() {
    let mut loops = 0;
    for outer in OUTERS {
        for inner in INNERS.iter().chain(CONDITIONAL_INNERS) {
            let body = outer.replace("{s}", inner);
            for src in [
                format!("t := 0.\n{body}.\nt\n"),
                format!("[:ys | t := 0. {body}. t] value: 1\n"),
            ] {
                let (result, lines) = capture(|| super::ensure_relay_corpus::compile_repl(&src));
                if let Err(e) = result {
                    // A form the REPL itself rejects (parse) is not a counterexample.
                    assert!(e.starts_with("parse error"), "{src}: {e}");
                    continue;
                }
                for line in &lines {
                    loops += 1;
                    let mode = line
                        .split("mode=")
                        .nth(1)
                        .unwrap_or_else(|| panic!("census line without mode=: {line}"))
                        .trim();
                    assert!(!mode.starts_with("DirectParams"), "{src}: {line}");
                }
            }
        }
    }
    assert!(loops > 100, "{loops} REPL loops seen: the grid is vacuous");
}

/// Inner loops that carry a tier-2 value call on `t` (a literal block
/// evaluated on a threaded local) or a list op nested in a counted loop: the
/// shapes the other `DirectParams` guards are about. BT-6033 retired
/// `has_non_tuple_safe_list_op`: the nested list ops here are tuple-acc folds
/// now, and BT-6098 lifted the tier-2 guard that kept the rest on `StateAcc`.
const TIER2_INNERS: &[&str] = &[
    "1 to: 2 do: [:x | t := [:v | v + 1] value: t]",
    "1 to: 2 do: [:x | t := [t := t + x. t] value]",
    "1 to: 2 do: [:x | #(1, 2) do: [:y | y > 1 ifTrue: [t := t + y]]]",
    "2 timesRepeat: [#(1, 2) do: [:x | t := t + x. #(3) do: [:y | t := t + y]]]",
    // BT-6033: more evaluated blocks that write `t` (BT-6098: no guard keeps
    // them on `StateAcc`).
    "2 timesRepeat: [t := [t := t + 1. t] value]",
    "1 to: 4 by: 2 do: [:x | t := [t := t + x. t] value]",
    "1 to: 2 do: [:y | 1 to: 2 do: [:x | t := [t := t + x. t] value]]",
    "1 to: 2 do: [:x | t := [t := t * 2. t + x] value]",
];

/// Proof 1b (BT-6098): these inner shapes used to trip a scope-independent
/// guard of their own (an evaluated block that writes `t` was a tier-2 value
/// call on a threaded local), so the inner loop was `StateAcc` and returned
/// `{value, StateAcc}`, which only a `StateAcc` outer loop unpacks. The guard is
/// gone: the evaluated block hands its locals back as a tuple the loop rebinds,
/// so in every cell, in each outer form, no loop is `StateAcc` at all, and every
/// cell passes the verifier and `erlc`. One method per module, so the census
/// modes are that method's own.
#[test]
fn tier2_inner_loops_nested_in_cell_scope_loops_are_never_state_acc() {
    let mut rows = Vec::new();
    let mut direct_cells = 0;
    for &scope in CELL_SCOPES {
        for (o, outer) in OUTERS.iter().enumerate() {
            for (i, inner) in TIER2_INNERS.iter().enumerate() {
                let src = module(scope, &method(scope, &format!("sa{o}x{i}"), outer, inner));
                super::assert_parses(&src);
                assert_eq!(verifier_report(&src, None), None, "{scope:?} {o} {i}");
                let found = modes(&src);
                assert!(
                    found.iter().all(|(_, m)| !m.starts_with("StateAcc")),
                    "{scope:?} {o} {i}: {found:?}"
                );
                direct_cells += usize::from(found.iter().any(|(_, m)| m == "DirectParams"));
                if erlc_available() {
                    rows.push((format!("{scope:?} {o} {i}"), codegen(&src)));
                }
            }
        }
    }
    assert!(
        direct_cells >= 20,
        "{direct_cells}: the grid is vacuous (no cell has a DirectParams loop)"
    );
    assert_all_compile_through_erlc(&rows);
}
