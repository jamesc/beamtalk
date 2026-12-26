// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7135: a loop, fold or destructuring statement with an assignment in one of
//! its operands.
//!
//! `(w := xs) do: [:e | t := t + e]` in a class or value-type method answered
//! the `t` from before the loop, with no diagnostic. The assignment in the
//! receiver sends the statement through the producer path
//! (`lower_root_statement_with_producer`), where the loop itself was not a
//! registered producer site: it compiled to a closed expression whose value
//! alone was kept.
//!
//! **Invariant** (every method-root scope): a loop or fold that is a statement
//! hands the locals its blocks write to the statements after it, whichever path
//! lowers the statement. `lower_root_statement_with_producer` checks its own
//! construct as `VerifyError::ProducerSiteNotThreaded`.
//!
//! [`loops_with_an_assignment_in_an_operand_compile`] proves it over loop x
//! operand x method context, and
//! [`the_verifier_reports_the_pre_fix_lowering`] shows that the verifier, not
//! only a wrong answer, catches the lowering from before the fix.
//! `stdlib/test/loop_operand_assignment_test.bt` checks the answers.

use super::while_condition_carrier_corpus::{FieldCodegen, codegen_outcome};
use super::{assert_compiles_through_erlc, codegen};
#[cfg(debug_assertions)]
use crate::core_erlang::fault::Fault;

/// Every loop and fold whose block writes the outer local `n`, with `LIST` or
/// `NUM` where an operand sits.
const LOOPS: &[&str] = &[
    "LIST do: [:e | n := n + e]",
    "LIST do: [:e | n := n + e] separatedBy: [n := n + 1]",
    "LIST collect: [:e | n := n + e]",
    "LIST select: [:e | n := n + e. true]",
    "LIST reject: [:e | n := n + e. true]",
    "LIST detect: [:e | n := n + e. false] ifNone: [0]",
    "LIST anySatisfy: [:e | n := n + e. false]",
    "LIST allSatisfy: [:e | n := n + e. true]",
    "LIST count: [:e | n := n + e. true]",
    "LIST eachWithIndex: [:e :i | n := n + e + i]",
    "LIST inject: NUM into: [:a :e | n := n + e. a + e]",
    "LIST flatMap: [:e | n := n + e. #(e)]",
    "LIST takeWhile: [:e | n := n + e. true]",
    "NUM timesRepeat: [n := n + 1]",
    "NUM to: 5 do: [:i | n := n + i]",
    "1 to: NUM do: [:i | n := n + i]",
    "1 to: 9 by: NUM do: [:i | n := n + i]",
];

/// What stands for `LIST` and `NUM`: the operand itself and deeper in it.
const OPERANDS: &[(&str, &str)] = &[
    ("(w := #(1, 2))", "(w := 2)"),
    ("(#(3) ++ (w := #(1, 2)))", "(1 + (w := 2))"),
    ("(v := (w := #(1, 2)))", "(v := (w := 2))"),
    ("(self keep: (w := #(1, 2)))", "(self keep: (w := 2))"),
];

/// Destructurings with an assignment to `n` in the right-hand side: at a method
/// root they reached the plain expression lowering, which has none for them.
const DESTRUCTURES: &[&str] = &[
    "{v, w} := {1, (n := 2)}",
    "{v, w} := {n, (n := 2)}",
    "#(v, w) := #(1, (n := 2))",
    "#[v, w] := #[1, (n := 2)]",
    "#{#k => v} := #{#k => (n := 2)}",
    "{v, w} := (n := {1, 2})",
    "{v, n} := {(n := 4), 5}",
];

/// Values that write `n` on the way: assigned to `m` in a stored block, the
/// write was lost, or the block did not compile, in class and actor methods.
const ASSIGNED_VALUES: &[&str] = &[
    "n := 5",
    "(n := 5)",
    "(k := (n := 5))",
    "\"a{(n := 5)}\"",
    "(n := 5) + 1",
    "1 max: (n := 5)",
    "(n := 5) abs",
    "#[1, (n := 5)]",
    "{(n := 5), n}",
    "#(1, (n := 5))",
    "(n := 5) max: 1; min: 9",
];

/// Method contexts lowered as a method root: header, and `class ` for a
/// class-side method.
const CONTEXTS: &[(&str, &str)] = &[
    ("Object subclass: LoopOperandProbe\n", "class "),
    ("Object subclass: LoopOperandProbe\n", ""),
    ("Value subclass: LoopOperandProbe\n  field: g = 0\n", ""),
    ("TestCase subclass: LoopOperandProbe\n", ""),
    ("Actor subclass: LoopOperandProbe\n  state: g = 0\n", ""),
];

/// The statements: loop x operand, and with the loop in parentheses.
fn statements() -> Vec<String> {
    let mut out = Vec::new();
    for shape in LOOPS {
        for (list, num) in OPERANDS {
            let stmt = shape.replace("LIST", list).replace("NUM", num);
            out.push(format!("({stmt})"));
            out.push(stmt);
        }
    }
    out
}

fn module((header, side): (&str, &str), stmts: &[String]) -> String {
    let methods: Vec<String> = stmts
        .iter()
        .enumerate()
        .map(|(i, stmt)| {
            format!(
                "  {side}probe{i} =>\n    n := 0\n    v := nil\n    w := nil\n    {stmt}\n    n\n"
            )
        })
        .collect();
    format!(
        "{header}  keep: x => x\n  class keep: x => x\n{}",
        methods.concat()
    )
}

#[test]
fn loops_with_an_assignment_in_an_operand_compile() {
    let stmts = statements();
    for &context in CONTEXTS {
        for stmt in &stmts {
            let src = module(context, std::slice::from_ref(stmt));
            assert_eq!(
                codegen_outcome(&src),
                Ok(FieldCodegen::Compiles),
                "in\n{src}"
            );
        }
        assert_compiles_through_erlc("test", &codegen(&module(context, &stmts)));
    }
}

#[test]
fn destructurings_with_an_assignment_in_the_value_compile() {
    let stmts: Vec<String> = DESTRUCTURES
        .iter()
        .flat_map(|d| {
            [
                (*d).to_string(),
                format!("true ifTrue: [{d}. n := v]"),
                format!("#(1, 2) do: [:e | {d}. n := v]"),
                format!("w := [{d}. n := v] value"),
            ]
        })
        .collect();
    for &context in CONTEXTS {
        assert_compiles_through_erlc("test", &codegen(&module(context, &stmts)));
    }
}

/// The same destructurings in a block kept as a closure, whose locals are its
/// own: in the middle of it, last in it, and in a block inside it.
#[test]
fn destructurings_with_an_assignment_in_the_value_compile_in_a_kept_block() {
    let bodies: Vec<String> = DESTRUCTURES
        .iter()
        .flat_map(|d| {
            [
                format!("b := [n := 0. {d}. n]\n    b value"),
                format!("b := [n := 0. {d}]\n    b value"),
                format!("b := [:e | n := e. {d}. n := v. {d}. n]\n    b value: 1"),
                format!("b := [n := 0. true ifTrue: [{d}. n := v]. n]\n    b value"),
                format!("b := [c := [n := 0. {d}. n]. c value]\n    b value"),
            ]
        })
        .collect();
    for &(header, side) in CONTEXTS {
        let methods: Vec<String> = bodies
            .iter()
            .enumerate()
            .map(|(i, body)| format!("  {side}probe{i} =>\n    {body}\n"))
            .collect();
        let src = format!("{header}{}", methods.concat());
        assert_compiles_through_erlc("test", &codegen(&src));
    }
}

/// Stored blocks with `m := <value>` as a statement: directly in the block, over
/// its parameter, in an arm and in a block inside it.
fn assigned_value_bodies(value: &str) -> [String; 4] {
    [
        format!("b := [n := 0. m := {value}. #[n, m]]\n    b value"),
        format!("b := [:n | m := {value}. #[n, m]]\n    b value: 1"),
        format!("b := [n := 0. true ifTrue: [m := {value}. n := n + m size]. n]\n    b value"),
        format!("b := [c := [n := 0. m := {value}. #[n, m]]. c value]\n    b value"),
    ]
}

#[test]
fn an_assigned_value_that_writes_a_local_of_a_kept_block_compiles() {
    let bodies: Vec<String> = ASSIGNED_VALUES
        .iter()
        .flat_map(|v| assigned_value_bodies(v))
        .collect();
    for &(header, side) in CONTEXTS {
        let methods: Vec<String> = bodies
            .iter()
            .enumerate()
            .map(|(i, body)| format!("  {side}probe{i} =>\n    {body}\n"))
            .collect();
        let src = format!("{header}{}", methods.concat());
        assert_compiles_through_erlc("test", &codegen(&src));
    }
}

#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_a_closed_assigned_value_in_a_kept_block() {
    for (header, side) in [
        ("Object subclass: LoopOperandProbe\n", "class "),
        ("Actor subclass: LoopOperandProbe\n  state: g = 0\n", ""),
    ] {
        for value in ["n := 5", "(k := (n := 5))", "\"a{(n := 5)}\""] {
            let [body, ..] = assigned_value_bodies(value);
            let src = format!("{header}  {side}probe =>\n    {body}\n");
            let report = super::verifier_report(&src, Some(Fault::KeptBlockAssignedValueClosed));
            assert!(
                report
                    .as_deref()
                    .is_some_and(|r| r.contains("UnthreadedLocalAssignment")),
                "{report:?} for\n{src}"
            );
        }
    }
}

#[cfg(debug_assertions)]
#[test]
fn the_verifier_reports_the_pre_fix_lowering() {
    for &context in CONTEXTS.iter().filter(|(h, _)| !h.starts_with("Actor")) {
        for stmt in statements() {
            // Core's producer table does not list these two; they were sites of
            // their own before the fix (`list_op_statement_site`).
            if stmt.contains("flatMap:") || stmt.contains("takeWhile:") {
                continue;
            }
            let src = module(context, &[stmt]);
            let report = super::verifier_report(&src, Some(Fault::StatementConstructNotASite));
            assert!(
                report
                    .as_deref()
                    .is_some_and(|r| super::reports_or_refuses_carrier(
                        r,
                        "ProducerSiteNotThreaded"
                    )),
                "{report:?} for\n{src}"
            );
        }
    }
}
