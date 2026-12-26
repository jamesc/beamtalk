// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135: shapes the prompt lowers unlike a method.
//!
//! * A construct with an assignment in an operand, `(w := nil) ifNil: [x := 1]`,
//!   or one that is itself assigned in value position, `#[(y := xs count: [:e |
//!   x := e. true]), x]`. **Invariant**: a construct's `{Value, Bindings}` tuple
//!   is unpacked once, by the prelude or by the REPL's assembler. A nil test's
//!   was unpacked by both, and an assigned loop's by neither.
//!   A `match:`'s was marked for neither when an arm's value was a construct.
//! * `{v, w} := {1, (x := 2)}`: the value's prelude was closed in it, so `x` was
//!   dropped or unbound.
//! * A `match:` guard that names a session variable: the variable lives in the
//!   bindings map, and the guard named a Core variable that nothing binds.
//!
//! `tests/repl-protocol/cases/` checks the answers.

use crate::common::{erlc_batched_in_temp_dir, generate};
use beamtalk_codegen::core_erlang::fault::{Fault, with as with_fault};

/// Constructs that write the binding `x`, with an assignment to `w` in an
/// operand.
const CONSTRUCTS: &[&str] = &[
    "(w := nil) ifNil: [x := 1]",
    "(w := 3) ifNotNil: [:e | x := e]",
    "(w := nil) ifNil: [x := 1] ifNotNil: [:e | x := e]",
    "(w := true) ifTrue: [x := 1]",
    "(w := true) ifTrue: [x := 1] ifFalse: [x := 2]",
    "(w := true) and: [x := 1. true]",
    "(w := #(1, 2)) do: [:e | x := e]",
    "(w := #(1, 2)) collect: [:e | x := e]",
    "(w := #(1, 2)) detect: [:e | x := e. false] ifNone: [0]",
    "#(1, 2) inject: (w := 3) into: [:a :e | x := e. a + e]",
    "1 to: (w := 3) do: [:e | x := e]",
    "(w := 3) timesRepeat: [x := 1]",
    "(w := 3) match: [3 -> x := 1; _ -> x := 2]",
];

/// `match:`es whose arms write `x` through a construct of their own.
const MATCHES: &[&str] = &[
    "3 match: [3 -> [x := 2. x := x + 1] value; _ -> 0]",
    "3 match: [3 -> [:k | x := k] value: 4; _ -> 0]",
    "3 match: [3 -> (#(1) do: [:e | x := e]); _ -> 0]",
    "3 match: [3 -> (#(1) inject: 0 into: [:a :e | x := e. a + e]); _ -> 0]",
    "3 match: [3 -> (1 to: 3 do: [:e | x := e]); _ -> 0]",
    "3 match: [3 -> (true ifTrue: [x := 2]); _ -> 0]",
    "3 match: [3 -> (nil ifNil: [x := 2]); _ -> 0]",
    "3 match: [3 -> ([x := 2] on: Error do: [:e | 1]); _ -> 0]",
    "3 match: [3 -> (4 match: [4 -> x := 2; _ -> 0]); _ -> 0]",
    "3 match: [v :: Integer -> (#(1) do: [:e | x := e]); _ -> 0]",
    "#[3] match: [#[v] -> (#(1) do: [:e | x := v]); _ -> 0]",
];

/// Positions that read a construct's value (`#`) and are not producer sites: the
/// construct answers its value there, not its `{Value, Bindings}` tuple.
const VALUE_POSITIONS: &[&str] = &[
    "(3 =:= #) ifFalse: [2]",
    "(3 =:= #) and: [true]",
    "(3 =:= #) ifFalse: [^2]",
    "(# =:= 3) ifTrue: [x := 5]",
    "(# =:= 3) ifTrue: [5] ifFalse: [6]",
    "\"{#}\"",
    "\"{# + 1}\"",
    "(nil ifNil: [#]) + 1",
    "(4 - 1) max: #",
];

/// List operations that core's producer table did not list before BT-7162, writing
/// `x`: a producer as the value of an assignment like any other construct.
const LIST_OPS: &[&str] = &[
    "#(1, 2) dropWhile: [:e | x := e. false]",
    "#(1, 2) takeWhile: [:e | x := e. true]",
    "#(1, 2) partition: [:e | x := e. true]",
    "#(1, 2) flatMap: [:e | x := e. #(e)]",
    "(y := #(1, 2)) dropWhile: [:e | x := e. false]",
    "(y := #(1, 2)) flatMap: [:e | x := e. #(e)]",
];

/// Where a list operation (`#`) is assigned within an expression.
const LIST_OP_ASSIGNMENTS: &[&str] = &[
    "a := b := #",
    "a := (b := #)",
    "a := b := (#)",
    "{(a := #) size, x}",
];

/// Folds whose body writes `x` only in the value of a destructuring that binds no
/// name (`P`).
const NAMELESS_FOLDS: &[&str] = &[
    "#(2) do: [:e | P. 0]",
    "#(2) do: [:e | P]",
    "#(2) collect: [:e | P. 0]",
    "#(2) collect: [:e | P]",
    "#(2) inject: 0 into: [:a :e | P. a]",
    "#(2) select: [:e | P. true]",
    "#(2) count: [:e | P. true]",
    "#(2) detect: [:e | P. true] ifNone: [0]",
    "#(2) anySatisfy: [:e | P. true]",
    "#{1 => 2} keysAndValuesDo: [:k :e | P. 0]",
];

/// Constructs that answer 3 and write a name of their own, `n`.
const OWN_WRITES: &[&str] = &[
    "([n := 1. 3] value)",
    "(#(1) inject: 3 into: [:u :e | n := 1. u])",
    "(#(3) detect: [:e | n := 1. true])",
    "(true ifTrue: [n := 1. 3])",
    "([n := 1. 3] on: Error do: [:e | 1])",
    "([n := 1. 3] ensure: [nil])",
    "(4 match: [4 -> [n := 1. 3] value; _ -> 0])",
];

/// Kept blocks with a construct in them: the block is a function, not the
/// construct's tuple.
const KEPT_BLOCKS: &[&str] = &[
    "[#(1) do: [:c | v := c]]",
    "[#(1) do: [:c | v := c]. 5]",
    "[:e | #(1) inject: e into: [:a :c | v := c. a]]",
    "[1 to: 2 do: [:i | v := i]. 5]",
    "[true ifTrue: [v := 1]. 2]",
    "[4 match: [4 -> [v := 1. v] value; _ -> 0]]",
    "[[v := 1] on: Error do: [:e | v := 2]]",
    "[[v := 1. v] value]",
    "[n := 0. {v, z} := (n := {1, 2}). n]",
    "[n := 0. m := #[n, (n := 2)]. #[m, n]]",
    "[n := 0. #[n, (n := 2)]. n]",
    "[:n | #[n, (n := 2)]. n]",
    "[#[1, (n := 2)]. n]",
    "[n := 0. #(1) do: [:e | n := e]. m := #[(n := n + 1), n]. n]",
    "[n := 0. m := #[(n := 3)]. #(1) do: [:e | n := n + e]. n]",
    "[n := 0. h := [m := 1. #[(m := 3)]. m]. #[(n := h value)]. n]",
    "[n := 0. {v, z} := {n, (n := 2)}. n]",
    "[:e | n := e. #[v, z] := #[n, (n := 2)]]",
];

/// Kept blocks in which a construct writes the block's own local `n`.
const KEPT_BLOCKS_WITH_A_WRITTEN_LOCAL: &[&str] = &[
    "[n := 0. #(1, 2) do: [:e | n := n + e]. n]",
    "[:n | #(1, 2) do: [:e | n := n + e]. n]",
    "[n := 0. 1 to: 3 do: [:i | n := n + i]. n]",
    "[n := 0. [n < 3] whileTrue: [n := n + 1]. n]",
    "[n := 0. true ifTrue: [n := 2]. n]",
    "[n := 0. true ifTrue: [#[(n := 3)]]. n]",
    "[n := 0. [n := 2] on: Error do: [:e | n := 3]. n]",
    "[n := 0. [n := 2. n] value. n]",
    "[n := 0. #(1, 2) do: [:e | n := n + e]. #(1) do: [:e | n := n * 2]. n]",
];

/// What tells the `DESTRUCTURES` that hold a construct from the others.
const CONSTRUCT_SELECTORS: &[&str] = &[
    "count:", "inject:", " value)", "ifTrue:", "on:", "match:", "ifNil:",
];

/// Destructurings with an assignment in the right-hand side: to `x`, or to a name of
/// its own (`n`) in the block of a construct there.
const DESTRUCTURES: &[&str] = &[
    "{v, w} := {1, (x := 2)}",
    "{v, w} := {x, (x := 2)}",
    "#(v, w) := #(1, (x := 2))",
    "#[v, w] := #[1, (x := 2)]",
    "#{#k => v} := #{#k => (x := 2)}",
    "{v, w} := (x := {1, 2})",
    "{v, x} := {(x := 4), 5}",
    "{v, w} := {(x := #(1) count: [:e | w := e. true]), w}",
    "{v, w} := {(#(1) inject: 0 into: [:a :e | n := e. a + e]), x}",
    "{v, w} := {([n := 1. 3] value), x}",
    "#[v] := #[(true ifTrue: [n := 1. 3])]",
    "#[v] := #[([4] on: Error do: [:e | n := 1. 3]) - 2]",
    "#(v) := #((4 match: [4 -> [n := 2. n] value; _ -> 0]))",
    "#{#k => v} := #{#k => (nil ifNil: [n := 2])}",
];

/// Guards over every way a `match:` lowers its arms, each reading `x`.
const GUARDS: &[&str] = &[
    "12 match: [v when: [v > x] -> 1; _ -> 0]",
    "12 match: [v when: [(v - 1) > (x + 2)] -> 1; _ -> 0]",
    "{12, 1} match: [{v, 0} -> v; {v, w} when: [v > x] -> 1; _ -> 0]",
    "12 match: [v :: Integer when: [v > x] -> 1; _ -> 0]",
    "{12, 1} match: [{v :: Integer, w} when: [v > x] -> 1; _ -> 0]",
    "#[12] match: [#[v] when: [v > x] -> 1; _ -> 0]",
    "#(12) match: [#(v) when: [v > x] -> 1; _ -> 0]",
    "#{#a => 12} match: [#{#a => v} when: [v > x] -> 1; _ -> 0]",
    "\"abc\" match: [<<b:8, _/binary>> when: [b > x] -> 1; _ -> 0]",
    "1 match: [v when: [v =:= 1] -> (12 match: [w when: [w > x] -> 1; _ -> 0]); _ -> 5]",
    "#(9, 11) collect: [:e | e match: [v when: [v > x] -> 1; _ -> 0]]",
    "(x := 20) match: [v when: [v > x] -> 1; v when: [v =:= x] -> x := 30; _ -> 0]",
];

/// Generates each input with the debug verifier on (a finding panics) and
/// compiles the modules through `erlc`. `w`, `x` and `y` are session variables.
fn check(name: &str, inputs: &[String]) {
    check_with(name, &["w", "x", "y"], inputs);
}

/// [`check`] with `known` as the session's variables.
fn check_with(name: &str, known: &[&str], inputs: &[String]) {
    let mut failures = Vec::new();
    let mut compiled = Vec::new();
    for (i, src) in inputs.iter().enumerate() {
        let module = format!("bt7135_{name}_{i}");
        match generate(src, &module, known) {
            Ok(Some(code)) => compiled.push((module, code)),
            Ok(None) => failures.push(format!("{src}\n: rejected")),
            Err(e) => failures.push(format!("{src}\n: {e}")),
        }
    }
    if let Err(e) = erlc_batched_in_temp_dir(&format!("bt7135_{name}"), &compiled) {
        failures.push(format!("erlc: {e}"));
    }
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

/// BT-7181: the fold hands on the bindings map with the write, not the one that
/// its body got.
#[test]
fn a_fold_hands_on_the_bindings_that_a_nameless_destructuring_advanced() {
    for fold in NAMELESS_FOLDS {
        for pattern in ["{_, _} := {(x := 0), 2}", "#[_, _] := #[(x := 0), 2]"] {
            let input = format!("{}\n", fold.replace('P', pattern));
            let core = generate(&input, "bt7181_nameless", &["w", "x", "y"])
                .unwrap_or_else(|e| panic!("{input}: {e}"))
                .unwrap_or_else(|| panic!("{input}: rejected"));
            assert!(
                core.matches("StateAcc1").count() > 1,
                "{input}: the advanced map is bound and never read:\n{core}"
            );
        }
    }
}

#[test]
fn constructs_with_an_assignment_in_an_operand_compile() {
    let inputs: Vec<String> = CONSTRUCTS
        .iter()
        .flat_map(|c| {
            [
                format!("{c}\n"),
                format!("({c})\n"),
                format!("y := {c}\n"),
                format!("#[(y := {c}), x, w]\n"),
                format!("(y := {c}) printString\n"),
                format!("x := 5\nw := 0\n{c}\n#[x, w]\n"),
                format!("x := 5\nw := 0\ny := {c}\n#[x, y, w]\n"),
            ]
        })
        .collect();
    check("construct", &inputs);
}

#[test]
fn matches_whose_arms_write_through_a_construct_compile() {
    let inputs: Vec<String> = MATCHES
        .iter()
        .flat_map(|m| {
            [
                format!("{m}\n"),
                format!("y := {m}\n"),
                format!("x := 0\n{m}\nx\n"),
                format!("x := 0\ny := {m}\n#[y, x]\n"),
                format!("#[({m}), x]\n"),
            ]
        })
        .collect();
    check("match", &inputs);
}

#[test]
fn destructurings_with_an_assignment_in_the_value_compile() {
    let inputs: Vec<String> = DESTRUCTURES
        .iter()
        .flat_map(|d| {
            let mut rows = vec![format!("{d}\n"), format!("x := 0\n{d}\nx\n")];
            // In a block a construct's write there is rejected (BT-3913).
            if !CONSTRUCT_SELECTORS.iter().any(|c| d.contains(c)) {
                rows.push(format!("true ifTrue: [{d}. x := v]\n"));
                rows.push(format!("#(1, 2) do: [:e | {d}. x := v]\n"));
            }
            rows
        })
        .collect();
    check("destructure", &inputs);
}

#[test]
fn constructs_read_as_values_compile() {
    let inputs: Vec<String> = VALUE_POSITIONS
        .iter()
        .flat_map(|p| {
            OWN_WRITES.iter().flat_map(move |c| {
                let input = p.replace('#', c);
                [format!("{input}\n"), format!("y := {input}\n")]
            })
        })
        // The assignment never completes: rejected (BT-4288).
        .filter(|input| !(input.starts_with("y := ") && input.contains('^')))
        .collect();
    check("value", &inputs);
}

#[test]
fn kept_blocks_with_a_construct_in_them_compile() {
    let inputs: Vec<String> = KEPT_BLOCKS
        .iter()
        .chain(KEPT_BLOCKS_WITH_A_WRITTEN_LOCAL)
        .flat_map(|b| {
            [
                format!("{b}\n"),
                format!("f := {b}\n"),
                format!("f := {b}\ng := {b}\n7\n"),
                format!("#[{b}, 1]\n"),
            ]
        })
        .collect();
    check("kept", &inputs);
}

fn assigned_list_ops() -> impl Iterator<Item = String> {
    LIST_OP_ASSIGNMENTS
        .iter()
        .flat_map(|shape| LIST_OPS.iter().map(move |op| shape.replacen('#', op, 1)))
}

#[test]
fn assigned_list_operations_compile() {
    let inputs: Vec<String> = assigned_list_ops()
        .chain(LIST_OPS.iter().map(|op| format!("a := {op}")))
        .flat_map(|input| [format!("{input}\n"), format!("{input}. x\n")])
        .collect();
    check("list_op", &inputs);
}

/// The verifier, not only a wrong answer, catches the lowerings from before the
/// fix.
#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_the_pre_fix_lowerings() {
    let assigned = CONSTRUCTS
        .iter()
        .filter(|c| c.contains("[:e | x := e") && !c.contains("il"))
        .map(|c| format!("#[(y := {c}), x]"))
        .chain(assigned_list_ops());
    let rows = assigned
        .map(|c| (Fault::ReplAssignedConstructNotASite, c))
        .chain(
            KEPT_BLOCKS_WITH_A_WRITTEN_LOCAL
                .iter()
                // (A block evaluated in place is a producer without a site.)
                .filter(|b| !b.contains("] value"))
                .map(|b| (Fault::ReplClosureSitesNotRegistered, format!("f := {b}"))),
        )
        // (A conditional and a `match:` were unpacked there before, too.)
        .chain(
            OWN_WRITES
                .iter()
                .filter(|c| !c.contains("ifTrue:") && !c.contains("match:"))
                .map(|c| {
                    (
                        Fault::ReplValueKeepsTuple,
                        VALUE_POSITIONS[0].replace('#', c),
                    )
                }),
        );
    let mut checked = 0;
    for (fault, input) in rows {
        let errors: &[&str] = match fault {
            // Some constructs are an internal error of the block lowering first.
            Fault::ReplClosureSitesNotRegistered => {
                &["ReplCachedBindingStale", "not a local-threading producer"]
            }
            _ => &["ConstructCarrierInPlace"],
        };
        let report = with_fault(fault, || {
            generate(&format!("{input}\n"), "bt7135_fault", &["w", "x", "y"])
        });
        assert!(
            matches!(&report, Err(e) if errors.iter().any(|error| e.contains(error))),
            "{input}: {report:?}"
        );
        checked += 1;
    }
    assert!(checked >= 24, "only {checked} row(s) checked");
}

#[test]
fn guards_that_read_a_session_variable_compile() {
    let inputs: Vec<String> = GUARDS
        .iter()
        .flat_map(|g| [format!("{g}\n"), format!("x := 10\n{g}\n")])
        .collect();
    check("guard", &inputs);
}

/// Constructs that write a name of their own (`n`) or a session variable (`x`),
/// some with an assignment in their own operand (`w`).
const WRITING_OPERANDS: &[&str] = &[
    "true ifTrue: [n := 1. true]",
    "nil ifNil: [x := 3. true]",
    "(w := nil) ifNil: [n := 1. true]",
    "(w := nil) ifNil: [:e | n := 1. true]",
    "(w := #(1, 2)) collect: [:e | n := 1]",
    "(w := #(1, 2)) collect: [:e | x := e]",
    "(w := #(1, 2)) takeWhile: [:e | n := 1. true]",
    "(w := #(1, 2)) flatMap: [:e | n := 1. #(e)]",
    "(w := #(1, 2)) detect: [:e | n := 1. true]",
    "#(1, 2) collect: [:e | n := 1]",
    "[n := 1. true] value",
    "[n := 1. true] on: Error do: [:e | false]",
    "4 match: [4 -> [n := 1. true] value; _ -> false]",
];

/// Constructs over such an operand (`#`).
const OVER_AN_OPERAND: &[&str] = &[
    "(#) ifTrue: []",
    "(#) ifTrue: [x := 5]",
    "(#) ifNil: [x := 5]",
    "(#) isNil and: [x := 5. true]",
    "(#) match: [1 -> x := 5; _ -> 0]",
    "(#) match: [1 -> 1; _ -> 0]",
    "(#) do: [:e | x := 5]",
    "(#) do: [:e | e]",
    "(#) collect: [:e | m := 5]",
    "(#) inject: 0 into: [:a :e | x := 5. a]",
    "(#) size timesRepeat: [x := 5]",
    "(#) size",
];

/// Where such a construct (`C`) stands.
const FRAMES: &[&str] = &[
    "C",
    "y := C",
    "#[(C), x]",
    "3 match: [3 -> (C); _ -> 0]",
    "3 match: [v :: Integer -> (C); _ -> 0]",
    "true ifTrue: [C]",
    "true ifTrue: [C. x]",
    "#(1) do: [:i | C]",
    "#(1) do: [:i | C. x := i]",
];

/// BT-7162: an operand that writes a binding is sequenced ahead of the construct
/// that reads it, once, and its bindings map belongs to the frame both are in.
#[test]
fn constructs_over_an_operand_that_writes_a_binding_compile() {
    let mut inputs = Vec::new();
    for frame in FRAMES {
        for over in OVER_AN_OPERAND {
            for operand in WRITING_OPERANDS {
                let input = frame.replace('C', &over.replacen('#', operand, 1));
                if generate(&format!("{input}\n"), "accepted", &["w", "x", "y"]) != Ok(None) {
                    inputs.push(format!("{input}\n"));
                }
            }
        }
    }
    assert!(inputs.len() >= 1000, "only {} are accepted", inputs.len());
    check("operand", &inputs);
}

/// BT-7162: the bindings map of an operand inside a construct that writes nothing
/// itself ends with the construct's value.
#[test]
fn the_verifier_reports_a_version_kept_from_an_operand() {
    for over in ["(#) ifTrue: []", "(#) match: [1 -> 1; _ -> 0]"] {
        let input = format!("{}\n", over.replace('#', "[n := 1. true] value"));
        let report = with_fault(Fault::ClosedDocumentKeepsVersion, || {
            generate(&input, "kept", &["w", "x", "y"])
        });
        assert!(
            matches!(&report, Err(e) if e.contains("UnboundVersion")),
            "{input}: {report:?}"
        );
    }
}

/// Statements that are no producer and hold a send with such an operand (`#`) where no
/// operand site is.
const OVER_A_CASCADE: &[&str] = &[
    "(#) printString size; negated",
    "(#) printString size; max: 3; negated",
    "y := (#) printString size; negated",
    "5 max: 1; min: (#) printString size",
    "y := 5 negated; min: (#) printString size",
    "^#",
    "^(#) printString size; negated",
];

/// BT-7152, BT-7182: what an operand of a cascade writes is there after the cascade,
/// in the statement, in the value of an assignment and in a list operation's body.
#[test]
fn cascades_over_an_operand_that_writes_a_binding_compile() {
    // `x` is new: a construct that writes a session variable is refused as the
    // receiver of `printString` (BT-3913).
    let known = &["w", "y"];
    let mut inputs = Vec::new();
    let mut reported = 0;
    for over in OVER_A_CASCADE {
        for operand in WRITING_OPERANDS {
            let input = format!("{}\n", over.replacen('#', operand, 1));
            if generate(&input, "accepted", known) == Ok(None) {
                continue;
            }
            let closed = with_fault(Fault::ReplCascadeClosed, || {
                generate(&input, "closed", known)
            });
            reported +=
                usize::from(matches!(closed, Err(e) if e.contains("StateEffectEscapesExpression")));
            inputs.push(input);
        }
    }
    assert!(inputs.len() >= 50, "only {} are accepted", inputs.len());
    if cfg!(debug_assertions) {
        assert!(reported >= 10, "only {reported} are reported");
    }
    check_with("cascade", known, &inputs);
}

/// BT-7152: the `^` of an input's last statement has nothing to leave, so the input
/// is compiled as its value and keeps the names that a construct there writes.
#[test]
fn a_returned_construct_is_compiled_as_the_construct() {
    let known = &["w", "y"];
    let (mut compared, mut reported) = (0, 0);
    let constructs = CONSTRUCTS.iter().chain(MATCHES).chain(WRITING_OPERANDS);
    for construct in constructs {
        for frame in ["#", "(#) size", "#[(#), y]"] {
            let plain = frame.replacen('#', construct, 1);
            // The same length, so that every span and line is the same.
            let returned = generate(&format!("^{plain}\n"), "same", known);
            if returned == Ok(None) {
                continue;
            }
            assert_eq!(
                returned,
                generate(&format!(" {plain}\n"), "same", known),
                "{plain}"
            );
            compared += 1;
            let kept = with_fault(Fault::ReplReturnKept, || {
                generate(&format!("^{plain}\n"), "same", known)
            });
            reported +=
                usize::from(matches!(kept, Err(e) if e.contains("ConstructCarrierInPlace")));
        }
    }
    assert!(compared >= 40, "only {compared} are accepted");
    if cfg!(debug_assertions) {
        assert!(reported >= 10, "only {reported} are reported");
    }
    // An assignment under `^` is one in value position, with names of its own.
    let assigned: Vec<String> = WRITING_OPERANDS
        .iter()
        .map(|construct| format!("^v := {construct}\n"))
        .filter(|input| generate(input, "accepted", known) != Ok(None))
        .collect();
    assert!(assigned.len() >= 5, "only {} are accepted", assigned.len());
    check_with("returned", known, &assigned);
}

/// BT-7152: a `^` that ends the input early throws the bindings map with what the
/// construct under it wrote.
#[test]
fn a_construct_returned_early_is_a_producer() {
    let known = &["y"];
    let mut inputs = Vec::new();
    let mut reported = 0;
    for construct in CONSTRUCTS.iter().chain(MATCHES).chain(WRITING_OPERANDS) {
        for frame in [
            "^C. 5",
            "^(C) size. 5",
            "true ifTrue: [^C]. 5",
            "#(1) do: [:i | ^C]. 5",
        ] {
            let input = format!("{}\n", frame.replacen('C', construct, 1));
            if generate(&input, "accepted", known) == Ok(None) {
                continue;
            }
            let lost = with_fault(Fault::ReplAssignedConstructNotASite, || {
                generate(&input, "lost", known)
            });
            reported +=
                usize::from(matches!(lost, Err(e) if e.contains("ConstructCarrierInPlace")));
            inputs.push(input);
        }
    }
    assert!(inputs.len() >= 40, "only {} are accepted", inputs.len());
    if cfg!(debug_assertions) {
        // The others are producer sites wherever they stand.
        assert!(reported >= 3, "only {reported} are reported");
    }
    check_with("early", known, &inputs);
}

/// Reduced programs of BT-7152, BT-7182 and BT-7193, whose lowering the verifier
/// reported, and the session's variables. The others are new: a construct that
/// writes a session variable is refused as the receiver of a message (BT-3913).
const REDUCED: &[(&[&str], &str)] = &[
    (&["x"], "[(true or: [w := \"ab\". true]) ifTrue: [0]] value"),
    (
        &["y", "x"],
        "x ifNotNil: [(x and: [w := x. w]) ifTrue: [y := 2]. y := 3]",
    ),
    (
        &["x"],
        "1 to: 3 do: [:e | (nil ifNotNil: [:f | w := 3. x]) ifNil: [7]]",
    ),
    (
        &["x"],
        "[:e | v := 9223372036854775808. x ifNotNil: [:f | v := 0. -2] ifNil: [v := 1. 2]]",
    ),
    (
        &["x"],
        "#(1) flatMap: [:e | #(2) flatMap: [:f | x := f. #(f)]]",
    ),
    (
        &["y", "x"],
        "y := #(1) flatMap: [:e | #(2) flatMap: [:f | x := f. #(f)]]",
    ),
    (
        &["x"],
        "#(1) collect: [:e | #(2) partition: [:f | x := f. true]]",
    ),
    (
        &["y"],
        "#(1) do: [:e | (#(2) takeWhile: [:f | x := f. true]) size]",
    ),
];

#[test]
fn reduced_random_programs_compile() {
    for (i, (known, input)) in REDUCED.iter().enumerate() {
        let read = known.last().expect("each names one to read");
        let inputs = [format!("{input}\n"), format!("{input}. {read}\n")];
        check_with(&format!("reduced_{i}"), known, &inputs);
    }
}
