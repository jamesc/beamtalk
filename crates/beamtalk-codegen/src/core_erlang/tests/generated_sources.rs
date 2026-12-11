// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-4020 / BT-5982: the generated actor-program corpus (the construct matrix,
//! the statement corpus and the drawn programs) shared by `paren_transparency`,
//! and the check that its construct matrix compiles through `erlc`. (The
//! `UnbracketedUserCodeSend` site probe that used to live here went with the
//! cell brackets.)

use crate::core_erlang::CodegenOptions;
use crate::core_erlang::dropped_assignment_probe::{PRELUDE, corpus};
use beamtalk_core::ast::MessageSelector;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_core::test_helpers::test_support::draw_programs;
use beamtalk_core::unparse::unparse_module;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// Programs per generated module.
const BATCH: usize = 128;

/// [`generated_sources`] for `n` programs. Shared with `paren_transparency`.
pub(super) fn generated_sources_of(n: usize) -> Vec<String> {
    let mut drawn = draw_programs("GenSitesProbe", n);
    let mut sources = Vec::new();
    while !drawn.is_empty() {
        let rest = drawn.split_off(drawn.len().min(BATCH));
        let mut batch = std::mem::replace(&mut drawn, rest);
        let mut module = batch.remove(0);
        for (i, program) in batch.into_iter().enumerate() {
            let mut run = program.classes[0].methods[0].clone();
            run.selector = MessageSelector::Unary(format!("run{}", i + 1).into());
            module.classes[0].methods.push(run);
        }
        sources.push(unparse_module(&module).replacen(
            "Object subclass: GenSitesProbe",
            "Actor subclass: GenSitesProbe",
            1,
        ));
    }
    sources
}

/// The statement-position corpus of `dropped_assignment_probe`, as actor methods.
pub(super) fn statement_sources() -> Vec<String> {
    corpus()
        .into_iter()
        .map(|body| {
            let mut indented = String::new();
            for line in format!("{PRELUDE}\n{body}").lines() {
                indented.push_str("    ");
                indented.push_str(line);
                indented.push('\n');
            }
            format!("Actor subclass: AgreeActor\n  state: n = 0\n\n  go =>\n{indented}")
        })
        .collect()
}

/// User-code expressions: calls that may run user code, in several shapes.
const PAYLOADS: &[&str] = &[
    "o foo",
    "o foo: 1",
    "a + b",
    "a < b",
    "self printString",
    "self bar",
    "o foo: (a + b)",
    "xs size",
    "o foo: (a < b)",
];

/// Constructs a payload `@P` can sit in: every position of every inlined
/// construct the code generator lowers specially, nested ones included.
const CONSTRUCTS: &[&str] = &[
    "@P",
    "x := @P",
    "self.n := @P",
    "^ @P",
    "a ifTrue: [@P] ifFalse: [0]",
    "a ifTrue: [@P]",
    "a ifFalse: [@P]",
    "(a ifTrue: [1] ifFalse: [2]) + (@P)",
    "(@P) ifTrue: [1] ifFalse: [2]",
    "a ifNil: [@P] ifNotNil: [:v | v]",
    "a and: [@P]",
    "(@P) and: [a]",
    "a or: [@P]",
    "[@P. a] whileTrue: [b]",
    "[a] whileTrue: [@P]",
    "[a] whileFalse: [@P]",
    "[@P] whileFalse: [b]",
    "1 to: 3 do: [:i | @P]",
    "1 to: 3 by: 2 do: [:i | @P]",
    "3 timesRepeat: [@P]",
    "xs do: [:e | @P]",
    "xs collect: [:e | @P]",
    "xs select: [:e | @P]",
    "xs reject: [:e | @P]",
    "xs inject: 0 into: [:acc :e | @P]",
    "xs detect: [:e | @P] ifNone: [nil]",
    "xs anySatisfy: [:e | @P]",
    "xs count: [:e | @P]",
    "xs doWithKey: [:k :e | @P]",
    "[@P] on: Error do: [:e | @P]",
    "[a] on: Error do: [:e | @P]",
    "[@P] ensure: [@P]",
    "[@P] value",
    "[:p | @P] value: 1",
    "[:p | p] value: (@P)",
    "d at: #k ifAbsent: [@P]",
    "d keysAndValuesDo: [:k :v | @P]",
    "o foo: (@P)",
    "a ifTrue: [1] ifFalse: [^0] printString",
    "(a ifTrue: [1] ifFalse: [2]) < (@P)",
    "[a] whileTrue: [b] printString",
    "(@P) foo",
    "#(1, (@P))",
    "#{#k => (@P)}",
    "o foo; bar: (@P)",
    "x := xs collect: [:e | @P]. x",
    "xs do: [:e | a ifTrue: [@P]]",
    "[a] whileTrue: [xs do: [:e | @P]]",
    "xs do: [:e | [@P] on: Error do: [:z | 0]]",
    "1 to: 3 do: [:i | xs do: [:e | @P]]",
    "xs do: [:e | (x := @P) > 0]",
    "[a] whileTrue: [(x := @P) > 0]",
    "1 to: 3 do: [:i | (x := @P) > 0]",
    "xs do: [:e | self.n := @P]",
    "[a] whileTrue: [self.n := @P]",
    "a ifTrue: [self.n := @P] ifFalse: [self.n := 0]",
    "[self.n := @P] on: Error do: [:e | 0]",
];

/// Statements ahead of the construct, so it is not always the first one.
const PREFIXES: &[&str] = &["", "t := 0.", "self.n := self.n + 1.", "x := o foo."];

/// The construct matrix, every payload x construct x prefix, as actor methods.
pub(super) fn construct_sources() -> Vec<String> {
    let mut out = Vec::new();
    for payload in PAYLOADS {
        for construct in CONSTRUCTS {
            for prefix in PREFIXES {
                let stmt = construct.replace("@P", payload);
                let body = format!("{prefix}\n    {stmt}");
                out.push(format!(
                    "Actor subclass: ConstructProbe\n  state: n = 0\n\n  bar => 1\n\n  go: o with: a with: b over: xs and: d =>\n    {body}\n"
                ));
            }
        }
    }
    out
}

/// BT-4180: stateless loops that bracket a guarded operator, wrapping a read
/// payload `@P` placed after it (nested loops included): every actor-state
/// read in them must take the cell, or the checkout logs a `stale-read` site.
const BRACKETED_CONSTRUCTS: &[&str] = &[
    "xs do: [:e | x := x + e. @P]",
    "xs collect: [:e | x := x + e. @P]",
    "xs inject: 0 into: [:acc :e | acc + e. @P]",
    "[a] whileTrue: [x := x + 1. @P]",
    "[@P. x < b] whileTrue: [x := x + 1]",
    "1 to: 3 do: [:i | x := x + i. @P]",
    "3 timesRepeat: [x := x + b. @P]",
    "1 to: 3 do: [:i | x := x + i. xs do: [:e | @P]]",
    "xs do: [:e | xs do: [:f | x := x + f. @P]]",
    "d keysAndValuesDo: [:k :v | x := x + v. @P]",
];

/// BT-4180: actor-state reads of every site kind the choke point covers.
const READ_PAYLOADS: &[&str] = &[
    "self.n",
    "n",
    "t := self.n",
    "[self.n] on: Error do: [:e | self.n]",
    "a ifTrue: [self.n]",
    "a ifTrue: [self.n] ifFalse: [0]",
    "[:q | self.n]",
    "t := [:q | self.n]",
    "^ self.n",
    "[self.n] ensure: [0]",
];

/// BT-4180: the bracketed-loop matrix, every read payload x bracketed
/// construct x prefix, as actor methods.
pub(super) fn bracketed_read_sources() -> Vec<String> {
    let mut out = Vec::new();
    for payload in READ_PAYLOADS {
        for construct in BRACKETED_CONSTRUCTS {
            for prefix in PREFIXES {
                let stmt = construct.replace("@P", payload);
                let body = format!("{prefix}\n    {stmt}");
                out.push(format!(
                    "Actor subclass: ConstructProbe\n  state: n = 0\n\n  bar => 1\n\n  go: o with: a with: b over: xs and: d =>\n    x := 0.\n    {body}\n"
                ));
            }
        }
    }
    out
}

/// The construct matrix compiled through `erlc`: a bracket must never produce
/// an unbound `State` version or any other `erlc` failure; failures are listed
/// with their source.
#[test]
fn the_construct_matrix_compiles_through_erlc() {
    if !super::erlc_available() {
        return;
    }
    let compile = |module: &beamtalk_core::ast::Module| {
        catch_unwind(AssertUnwindSafe(|| {
            crate::core_erlang::generate_module(module, CodegenOptions::new("probe"))
        }))
        .ok()
        .and_then(Result::ok)
    };
    let through_erlc = |code: &str| {
        catch_unwind(AssertUnwindSafe(|| {
            super::assert_compiles_through_erlc("probe", code);
        }))
        .is_ok()
    };
    // Every `BT4020_ERLC_STRIDE`-th construct (default 8): a full run is ~12 minutes.
    let stride = std::env::var("BT4020_ERLC_STRIDE")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(8);
    let mut failures: Vec<String> = Vec::new();
    for src in construct_sources().into_iter().step_by(stride).chain(
        bracketed_read_sources()
            .into_iter()
            .step_by(stride.div_ceil(4)),
    ) {
        let (module, _) = parse(lex_with_eof(&src));
        let Some(code) = compile(&module) else {
            continue;
        };
        if !through_erlc(&code) {
            failures.push(src);
        }
    }
    assert!(
        failures.is_empty(),
        "BT-4020: {} construct(s) do not compile through erlc:\n{}",
        failures.len(),
        failures.join("\n---\n")
    );
}
