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
//!
//! BT-6664: a receiver that may or may not be a `Block` (untyped, `Object`)
//! gets both lowerings behind `is_function(Receiver, 0)`.
//! [`guarded_block_send_corpus_holds_both_arms`] runs the same rows with such a
//! receiver, and [`block_receivers_get_no_guard`] with one known to be a block.
//! What each arm answers is checked by running it
//! (`stdlib/test/untyped_block_selectors_test.bt`).

use super::assert_all_compile_through_erlc;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// Call templates on the receiver `r`; `{W}` is what the block argument writes.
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

fn source(actor: bool, param: &str, call: &str, write: &str, position: &str) -> String {
    let body = position.replace("{C}", &call.replace("{W}", write));
    let (header, state) = if actor {
        ("Actor subclass: Reg", "  state: n :: Integer = 0\n")
    } else {
        ("Value subclass: Reg", "")
    };
    format!(
        "{header}\n{state}\
  on: k :: Integer do: b :: Block(Integer, Integer) -> Integer => b value: k\n\
  ensure: b :: Block(Integer) -> Integer => b value\n\
  whileTrue: b :: Block(Integer) -> Integer => b value\n\
  whileFalse: b :: Block(Integer) -> Integer => b value\n\
  use: v :: Integer -> Integer => v\n\
  probe: {param} -> Integer =>\n    x := 0\n    {body}\n    x\n"
    )
}

/// The rows for a `probe:` whose parameter is declared as `param`: name,
/// source, and the selector the call sends.
fn rows(param: &str) -> Vec<(String, String, &'static str)> {
    let mut rows = Vec::new();
    for actor in [true, false] {
        for call in CALLS {
            for (write, field) in WRITES {
                if *field && !actor {
                    continue;
                }
                for position in POSITIONS {
                    let name = format!(
                        "{}|{param}|{call}|{write}|{position}",
                        if actor { "actor" } else { "value" }
                    );
                    rows.push((
                        name,
                        source(actor, param, call, write, position),
                        selector_of(call),
                    ));
                }
            }
        }
    }
    rows
}

/// Compiles `src` as the driver does. `None` when a semantic error diagnoses
/// it; panics when codegen refuses it or the verifier finds a fault.
fn compile_row(name: &str, src: &str) -> Option<String> {
    let (module, parse) = super::parse_normalised(src);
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
        return None;
    }
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        crate::core_erlang::generate_analysed_module(
            analysis,
            crate::core_erlang::CodegenOptions::new("ordinary_block_send_row"),
        )
    }));
    match outcome {
        Ok(Ok(core)) => Some(core),
        Ok(Err(e)) => panic!("row '{name}': codegen refused the send: {e}\n{src}"),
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

#[test]
fn ordinary_block_send_corpus_is_diagnosed_or_compiles() {
    let mut compiled: Vec<(String, String)> = Vec::new();
    let mut diagnosed = 0;
    for (name, src, selector) in rows("r :: Reg") {
        let Some(core) = compile_row(&name, &src) else {
            diagnosed += 1;
            continue;
        };
        // Lowered as the send it is: the selector is sent, not inlined as the
        // Block intrinsic, which binds its receiver and condition blocks to
        // these temporaries; a send of a user method never does.
        // (The `[{C}] on: Error do:` position holds a genuine Block `on:do:`
        // of its own, which uses them.)
        assert!(
            name.contains("Error do:")
                || (!core.contains("_BlockFun") && !core.contains("_CondFun")),
            "row '{name}': {selector} was lowered as the Block intrinsic\n{src}"
        );
        compiled.push((name, core));
    }
    assert!(
        diagnosed > 0 && !compiled.is_empty(),
        "the corpus must hold both diagnosed ({diagnosed}) and compiled ({}) rows",
        compiled.len()
    );
    assert_all_compile_through_erlc(&compiled);
}

/// Whether `core` tests at run time that the value a guarded intrinsic binds
/// its receiver to is a block.
fn is_guarded(core: &str) -> bool {
    ["_BlockFun", "_CondFun", "_CondBlock"]
        .iter()
        .any(|var| core.contains(&format!("call 'erlang':'is_function'({var}")))
}

/// BT-6664: with a receiver that may or may not be a Block, every row that is
/// not diagnosed tests the receiver and holds the other arm too: the ordinary
/// send, or, for a loop that threads a write no send can hand back, the refusal.
#[test]
fn guarded_block_send_corpus_holds_both_arms() {
    let mut compiled: Vec<(String, String)> = Vec::new();
    let mut refusing = 0;
    for param in ["r", "r :: Object"] {
        for (name, src, selector) in rows(param) {
            let Some(core) = compile_row(&name, &src) else {
                // A closure of a construct that is not lowered in place may
                // not write an outer local; a loop body may.
                assert!(
                    name.contains("x := x + 1|") && !selector.starts_with("while"),
                    "row '{name}' was diagnosed\n{src}"
                );
                continue;
            };
            assert!(is_guarded(&core), "row '{name}' has no guard\n{src}");
            let refuses = core.contains("'guard_writing_fold'");
            assert_eq!(
                refuses,
                name.contains("x := x + 1|") && selector.starts_with("while"),
                "row '{name}': only a loop that threads a write refuses\n{src}"
            );
            let sends = core.contains("'send'(_BlockFun") || core.contains("'send'(_CondFun");
            assert!(
                refuses != sends,
                "row '{name}': the other arm sends {selector}\n{src}"
            );
            refusing += usize::from(refuses);
            compiled.push((name, core));
        }
    }
    assert!(
        refusing > 0 && refusing < compiled.len(),
        "the corpus must hold both kinds of guarded row"
    );
    assert_all_compile_through_erlc(&compiled);
}

/// A receiver known to be a block keeps the intrinsic with no guard.
#[test]
fn block_receivers_get_no_guard() {
    let mut compiled: Vec<(String, String)> = Vec::new();
    for (name, src, _) in rows("r :: Block(Boolean)") {
        if let Some(core) = compile_row(&name, &src) {
            assert!(!is_guarded(&core), "row '{name}'\n{src}");
            assert!(
                !core.contains("'guard_writing_fold'"),
                "row '{name}'\n{src}"
            );
            compiled.push((name, core));
        }
    }
    assert!(!compiled.is_empty());
    assert_all_compile_through_erlc(&compiled);
}
