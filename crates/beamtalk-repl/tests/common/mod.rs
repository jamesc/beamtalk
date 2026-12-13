// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared helpers for the `beamtalk-repl` integration-test binaries.

// One shared batched-`erlc` driver lives in `beamtalk_core::test_helpers`
// (BT-4886) so the REPL and codegen test crates don't each carry a copy.
#[allow(unused_imports)] // some test binaries don't call every helper
pub use beamtalk_core::test_helpers::test_support::{erlc_batched, erlc_batched_in_temp_dir};

use beamtalk_core::ast::Expression;
use beamtalk_core::semantic_analysis::{AnalysisContext, analyse_full};
use beamtalk_core::source_analysis::{Severity, lex_with_eof, parse};
use beamtalk_repl::codegen::{generate_repl_expressions, generate_repl_expressions_traced};
use std::collections::HashMap;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// The message of a caught panic payload (`""` when it is not a string).
#[allow(dead_code)] // some test binaries don't call every helper
pub fn panic_message(payload: &(dyn std::any::Any + Send)) -> String {
    payload
        .downcast_ref::<String>()
        .cloned()
        .or_else(|| payload.downcast_ref::<&str>().map(|s| (*s).to_string()))
        .unwrap_or_default()
}

/// The one REPL codegen driver: generates `expressions` as eval
/// (`trace == false`) or trace (`trace == true`, from `src`) module `module`.
/// A codegen error or a panic (the debug verifier) is an `Err`.
#[allow(dead_code)] // some test binaries don't call every helper
pub fn generate_expressions(
    expressions: &[Expression],
    src: &str,
    module: &str,
    trace: bool,
) -> Result<String, String> {
    match catch_unwind(AssertUnwindSafe(|| {
        if trace {
            generate_repl_expressions_traced(expressions, src, module, HashMap::new())
        } else {
            generate_repl_expressions(expressions, module)
        }
    })) {
        Ok(Ok(code)) => Ok(code),
        Ok(Err(e)) => Err(format!("codegen: {e:?}")),
        Err(payload) => Err(format!("panic: {}", panic_message(payload.as_ref()))),
    }
}

/// `Ok(Some(code))` for an input the Phase 0 check accepts; `Ok(None)` when it
/// rejects it. Any parse diagnostic, a codegen error and a panic (the debug
/// verifier) are `Err`. `known` are the workspace bindings the input starts
/// from. (`repl_loop_body_return` differs on purpose: it asserts on parse
/// diagnostics and reports a Phase 0 rejection as `Err`.)
#[allow(dead_code)] // some test binaries don't call every helper
pub fn generate(src: &str, module: &str, known: &[&str]) -> Result<Option<String>, String> {
    let (parsed, diags) = parse(lex_with_eof(src));
    if !diags.is_empty() {
        return Err(format!("parse: {diags:?}"));
    }
    let analysis = analyse_full(&parsed, AnalysisContext::default().with_known_vars(known));
    if analysis
        .diagnostics
        .iter()
        .any(|d| d.severity == Severity::Error)
    {
        return Ok(None);
    }
    let expressions: Vec<_> = parsed
        .expressions
        .into_iter()
        .map(|s| s.expression)
        .collect();
    generate_expressions(&expressions, src, module, false).map(Some)
}
