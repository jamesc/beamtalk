// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-3910 (ADR 0131 §1, §4): every value-position local assignment is a
//! producer, in class, value-type and actor methods. `dropped_assignment_probe`
//! records the local assignments the `Expression::Assignment` arm of
//! `generate_expression` compiles to their value only (dropping the write,
//! BT-3860), and the arm reports them as
//! `VerifyError::UnthreadedLocalAssignment` (a debug-build panic). The corpus
//! ([`dropped_assignment_probe::corpus`]) places a local assignment in every
//! statement and value position, inside every kind of body that has its own
//! statement lowering, and the proof is that it records zero hits and every
//! program compiles. The REPL half is
//! `beamtalk-repl/tests/value_position_assignment_agreement.rs`.

use crate::core_erlang::dropped_assignment_probe::{self, PRELUDE, corpus};
use crate::core_erlang::{CodegenOptions, generate_module_with_warnings};
use beamtalk_core::ast::{Expression, Module};
use beamtalk_core::semantic_analysis::{AnalysisContext, analyse_full};
use beamtalk_core::source_analysis::{Severity, Span, lex_with_eof, parse};
use std::collections::HashSet;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// `body` as the body of a class, a value-type and an actor method.
fn sources(body: &str) -> [String; 4] {
    let mut indented = String::new();
    for line in format!("{PRELUDE}\n{body}").lines() {
        indented.push_str("    ");
        indented.push_str(line);
        indented.push('\n');
    }
    // The legacy module-level dispatch: a top-level `name := [block]` binding.
    let legacy = format!("foo := [:a |\n{indented}]\n");
    [
        format!("Object subclass: AgreeClass\n  class go =>\n{indented}"),
        format!("Value subclass: AgreeValue\n  go =>\n{indented}"),
        format!("Actor subclass: AgreeActor\n  state: n = 0\n\n  go =>\n{indented}"),
        legacy,
    ]
}

/// The assignments codegen drops compiling `module`, or why the compile fails
/// or panics (a verifier finding is a debug-build panic).
///
/// A method's last statement is its value: when it is a bare local assignment,
/// the method returns before anything can read the local, so the class and
/// value-type lowerings compile only its value. That drops nothing, so it is
/// not counted.
fn dropped(module: &Module) -> Result<HashSet<Span>, String> {
    let (compiled, spans) = dropped_assignment_probe::recording(|| {
        catch_unwind(AssertUnwindSafe(|| {
            generate_module_with_warnings(module, CodegenOptions::new("agree"))
                .map(|_| ())
                .map_err(|e| format!("{e:?}"))
        }))
        .unwrap_or_else(|payload| {
            Err(payload
                .downcast_ref::<String>()
                .cloned()
                .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
                .unwrap_or_default())
        })
    });
    let dead: HashSet<Span> = module
        .classes
        .iter()
        .flat_map(|c| c.methods.iter().chain(&c.class_methods))
        .filter_map(|m| match m.body.last()?.expression.unwrap_parens() {
            last @ Expression::Assignment { target, .. }
                if matches!(target.as_ref(), Expression::Identifier(_)) =>
            {
                Some(last.span())
            }
            _ => None,
        })
        .chain(legacy_block_values(module))
        .chain(actor_root_return_values(module))
        .collect();
    compiled.map(|()| spans.into_iter().filter(|s| !dead.contains(s)).collect())
}

/// The value of each root-level `^` of an actor instance method (BT-5982): an
/// actor method lowers in cell mode (ADR 0156), whose root `^` ends the body and
/// answers its value, so a plain local assignment there is the method's value and
/// nothing reads that local afterwards (the statements after the `^` are dead).
/// The class and value-type contexts still lower such a `^` as a producer, so
/// they are not excused.
fn actor_root_return_values(module: &Module) -> Vec<Span> {
    module
        .classes
        .iter()
        .filter(|c| c.superclass.as_ref().is_some_and(|s| s.name == "Actor"))
        .flat_map(|c| &c.methods)
        .flat_map(|m| &m.body)
        .filter_map(|stmt| match &stmt.expression {
            Expression::Return { value, .. } => match value.unwrap_parens() {
                assignment @ Expression::Assignment { target, .. }
                    if matches!(target.as_ref(), Expression::Identifier(_)) =>
                {
                    Some(assignment.span())
                }
                _ => None,
            },
            _ => None,
        })
        .collect()
}

/// The last statement of each top-level `name := [block]` of `module` (a legacy
/// workspace block body): its value, which nothing reads a local after.
fn legacy_block_values(module: &Module) -> Vec<Span> {
    module
        .expressions
        .iter()
        .filter_map(|s| match &s.expression {
            Expression::Assignment { value, .. } => match value.as_ref() {
                Expression::Block(block) => match block.body.last()?.expression.unwrap_parens() {
                    last @ Expression::Assignment { target, .. }
                        if matches!(target.as_ref(), Expression::Identifier(_)) =>
                    {
                        Some(last.span())
                    }
                    _ => None,
                },
                _ => None,
            },
            _ => None,
        })
        .collect()
}

/// The method contexts of [`sources`], in its order: one test each below
/// (`per_family_tests!`, BT-3888).
const CONTEXTS: &[&str] = &["class", "value type", "actor", "legacy"];

/// The families of [`CONTEXTS`]: one context each.
const CONTEXT_FAMILIES: &[std::ops::Range<usize>] = &[0..1, 1..2, 2..3, 3..4];

/// The whole corpus in the method contexts named: the whole proof is the
/// per-context tests below.
fn no_value_position_local_assignment_is_dropped(contexts: &[&str]) {
    assert_eq!(sources("").len(), CONTEXTS.len(), "one source per context");
    let mut compiled = 0;
    let mut failures = Vec::new();
    for body in corpus() {
        let all = sources(&body);
        for context in contexts {
            let src = &all[CONTEXTS
                .iter()
                .position(|c| c == context)
                .expect("a context of CONTEXTS")];
            let (module, parse_diags) = parse(lex_with_eof(src));
            assert!(parse_diags.is_empty(), "{src}: {parse_diags:?}");
            let analysis = analyse_full(&module, AnalysisContext::default());
            // A program another check rejects (a `match:` arm's write to an
            // outer local, an assignment in an escaping block) is never
            // compiled.
            if analysis
                .diagnostics
                .iter()
                .any(|d| d.severity == Severity::Error)
            {
                continue;
            }
            match dropped(&module) {
                Ok(dropped) if dropped.is_empty() => compiled += 1,
                Ok(dropped) => failures.push(format!("codegen drops {dropped:?}\n{src}")),
                Err(why) => failures.push(format!("fails to compile: {why}\n{src}")),
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} disagreements:\n{}",
        failures.len(),
        failures.join("\n---\n")
    );
    // Not vacuous: many compiled programs in every context.
    assert!(
        compiled > 100,
        "only {compiled} programs compiled in {contexts:?}"
    );
}

/// BT-3993: a legacy workspace block body whose last statement is a
/// parenthesised `(t := x)` (an assignment of a plain local) compiles with no
/// dropped write: `with_value_assign_sites` lowers that body like an actor
/// method body. The corpus places `(@A)` last with `t := t + 1` and
/// `w := t + 1`; this pins the plain-local right-hand side too, last and
/// followed by a read.
#[test]
fn a_legacy_block_body_ending_in_a_parenthesised_local_assignment_drops_nothing() {
    for tail in ["(t := x)", "((t := x))", "(t := x)\n    t", "x := (t := x)"] {
        let src = format!("foo := [:a |\n    t := 0\n    x := 1\n    {tail}\n]\n");
        let (module, parse_diags) = parse(lex_with_eof(&src));
        assert!(parse_diags.is_empty(), "{src}: {parse_diags:?}");
        let analysis = analyse_full(&module, AnalysisContext::default());
        assert!(
            !analysis
                .diagnostics
                .iter()
                .any(|d| d.severity == Severity::Error),
            "{src}: {:?}",
            analysis.diagnostics
        );
        let dropped = dropped(&module).unwrap_or_else(|why| panic!("{src}: {why}"));
        assert!(dropped.is_empty(), "{src}: drops {dropped:?}");
    }
}

/// BT-4147: a `match:` arm that first-binds a local drops nothing. The
/// `match:` is not a producer for a local nothing binds yet (producers
/// thread outer-bound locals only), so the arm lowers on the legacy path —
/// as a statement that binds, like a conditional's arm, not as an
/// expression that drops the write. Same-variable first-binding, another
/// variable, and a nested first-binding inside the arm.
#[test]
fn a_match_arm_that_first_binds_a_local_drops_nothing() {
    let check = |src: &str| {
        let (module, parse_diags) = parse(lex_with_eof(src));
        assert!(parse_diags.is_empty(), "{src}: {parse_diags:?}");
        let analysis = analyse_full(&module, AnalysisContext::default());
        assert!(
            !analysis
                .diagnostics
                .iter()
                .any(|d| d.severity == Severity::Error),
            "{src}: {:?}",
            analysis.diagnostics
        );
        let dropped = dropped(&module).unwrap_or_else(|why| panic!("{src}: {why}"));
        assert!(dropped.is_empty(), "{src}: drops {dropped:?}");
    };
    for body in [
        "r := x match: [1 -> (q := 11); _ -> (q := 20)]\n    r",
        "r := x match: [1 -> (v := (q := 5)); _ -> 0]\n    r",
    ] {
        for src in sources(body) {
            check(&src);
        }
    }
    // Same-variable first-binding needs its target unbound: no prelude.
    check(
        "Object subclass: FirstBind\n  nested: x y: y =>\n    t := x match: [\n      1 -> (t := 11);\n      _ -> (t := 20)\n    ]\n    t\n",
    );
}

beamtalk_core::per_family_tests! {
    list = CONTEXTS,
    families = CONTEXT_FAMILIES,
    check = no_value_position_local_assignment_is_dropped,
    partition = the_value_position_assignment_agreement_tests_cover_every_context,
    no_value_position_local_assignment_is_dropped_in_class_methods => 0,
    no_value_position_local_assignment_is_dropped_in_value_type_methods => 1,
    no_value_position_local_assignment_is_dropped_in_actor_methods => 2,
    no_value_position_local_assignment_is_dropped_in_legacy_module_bodies => 3,
}
