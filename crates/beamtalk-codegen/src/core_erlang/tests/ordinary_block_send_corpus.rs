// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6640: a Block-intrinsic selector (`on:do:`, `ensure:`, `whileTrue:`,
//! `whileFalse:`) sent to a receiver that can never be a `Block` is an
//! ordinary message send to the receiver's own method.
//!
//! Semantic analysis decides this once, after type checking, and records it
//! on the send's selector (`MessageSelector::is_ordinary_send`); every
//! state-threading classifier and the code generator read that one fact.
//!
//! **Invariant** (every scope kind): the classification of the enclosing
//! statement and the lowering of the send agree. Whatever the block argument
//! writes, a send the lowering treats as ordinary is never classified as a
//! construct, so no row reaches the internal "expected a state-threading
//! carrier" error or a debug-verifier finding.
//!
//! [`ordinary_block_send_corpus_is_diagnosed_or_compiles`] proves it over
//! class kind x selector x block-argument write x statement position: each row
//! is either rejected by a semantic diagnostic (a block that writes an outer
//! local, ADR 0133, which is what any user method gets) or compiles through
//! `erlc`.

use super::assert_all_compile_through_erlc;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// `(selector call template, block argument arity)`: `{B}` is the block.
const CALLS: &[&str] = &[
    "r on: 1 do: [:k | {W}. k]",
    "r ensure: [{W}. 1]",
    "r whileTrue: [{W}. 1]",
    "r whileFalse: [{W}. 1]",
];

/// The selector atom each call template sends.
fn selector_of(call: &str) -> &'static str {
    if call.contains("on: 1 do:") {
        "on:do:"
    } else if call.contains("ensure:") {
        "ensure:"
    } else if call.contains("whileTrue:") {
        "whileTrue:"
    } else {
        "whileFalse:"
    }
}

/// What the block argument writes: nothing, an outer local, and (actor only)
/// a field.
const WRITES: &[(&str, bool)] = &[
    ("1", false),
    ("x := x + 1", false),
    ("self.n := self.n + 1", true),
];

/// Where the call `{C}` sits.
const POSITIONS: &[&str] = &[
    "{C}",
    "x := {C}",
    "^{C}",
    "self use: ({C})",
    "3 timesRepeat: [{C}]",
    "(x > 0) ifTrue: [{C}]",
    "[{C}] on: Error do: [:e | 0]",
    "x := ({C}) + 1",
];

fn source(actor: bool, call: &str, write: &str, position: &str) -> String {
    let body = position.replace("{C}", &call.replace("{W}", write));
    let (header, state, probe) = if actor {
        ("Actor subclass: Reg", "  state: n :: Integer = 0\n", "")
    } else {
        ("Value subclass: Reg", "", "")
    };
    format!(
        "{header}\n{state}{probe}\
  on: k :: Integer do: b :: Block(Integer, Integer) -> Integer => b value: k\n\
  ensure: b :: Block(Integer) -> Integer => b value\n\
  whileTrue: b :: Block(Integer) -> Integer => b value\n\
  whileFalse: b :: Block(Integer) -> Integer => b value\n\
  use: v :: Integer -> Integer => v\n\
  probe: r :: Reg -> Integer =>\n    x := 0\n    {body}\n    x\n"
    )
}

fn rows() -> Vec<(String, String, &'static str)> {
    let mut rows = Vec::new();
    for actor in [true, false] {
        for call in CALLS {
            for (write, field) in WRITES {
                if *field && !actor {
                    continue;
                }
                for position in POSITIONS {
                    let name = format!(
                        "{}|{call}|{write}|{position}",
                        if actor { "actor" } else { "value" }
                    );
                    rows.push((
                        name,
                        source(actor, call, write, position),
                        selector_of(call),
                    ));
                }
            }
        }
    }
    rows
}

#[test]
fn ordinary_block_send_corpus_is_diagnosed_or_compiles() {
    let mut compiled: Vec<(String, String)> = Vec::new();
    let mut diagnosed = 0;
    for (name, src, selector) in rows() {
        let (module, parse) = super::parse_normalised(&src);
        assert!(
            parse
                .iter()
                .all(|d| d.severity != beamtalk_core::source_analysis::Severity::Error),
            "row '{name}' failed to parse: {parse:?}\n{src}"
        );
        let analysis = beamtalk_core::semantic_analysis::analyse_full(
            &module,
            beamtalk_core::semantic_analysis::AnalysisContext::default(),
        );
        if analysis
            .result
            .diagnostics
            .iter()
            .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        {
            diagnosed += 1;
            continue;
        }
        let outcome = catch_unwind(AssertUnwindSafe(|| {
            crate::core_erlang::generate_analysed_module(
                analysis,
                crate::core_erlang::CodegenOptions::new("ordinary_block_send_row"),
            )
        }));
        match outcome {
            Ok(Ok(core)) => {
                // Lowered as the send it is: the selector is sent, not
                // inlined as the Block intrinsic.
                // The Block intrinsics bind their receiver and condition
                // blocks to these temporaries; a send of a user method never
                // does.
                // (The `[{C}] on: Error do:` position holds a genuine Block
                // `on:do:` of its own, which uses them.)
                assert!(
                    name.contains("Error do:")
                        || (!core.contains("_BlockFun") && !core.contains("_CondFun")),
                    "row '{name}': {selector} was lowered as the Block intrinsic\n{src}"
                );
                compiled.push((name, core));
            }
            Ok(Err(e)) => panic!("row '{name}': codegen refused an ordinary send: {e}\n{src}"),
            Err(payload) => {
                let message = payload
                    .downcast_ref::<String>()
                    .cloned()
                    .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
                    .unwrap_or_default();
                panic!("row '{name}': codegen panicked: {message}\n{src}");
            }
        }
    }
    assert!(
        diagnosed > 0 && !compiled.is_empty(),
        "the corpus must hold both diagnosed ({diagnosed}) and compiled ({}) rows",
        compiled.len()
    );
    assert_all_compile_through_erlc(&compiled);
}
