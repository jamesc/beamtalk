// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5947 (ADR 0156 C3): the `ThreadingMode` census behind
//! `just verify-threaded-ir`'s histogram.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! When `BEAMTALK_THREADING_MODE_CENSUS` names a file, every
//! [`ThreadedStmt::Threaded`] / [`ThreadedStmt::ConditionalLoop`] node the
//! generator hands to the verifier appends one line to it. Unset (the
//! default) nothing is read, written or allocated beyond the env lookup, so
//! generated code is unchanged. A node is verified more than once when it is
//! re-wrapped, so the aggregator (`scripts/ci/threading-mode-histogram.py`)
//! counts each `file:line@offset scope meth kind mode` once.

use super::ir::{StateAccFallbackReason, ThreadedStmt, ThreadingMode};
use super::verify::ScopeKind;
use std::fmt::Write as _;
use std::io::Write;

/// Environment variable naming the census file (append-only).
pub(in crate::core_erlang) const CENSUS_ENV: &str = "BEAMTALK_THREADING_MODE_CENSUS";

/// BT-6010: the kind of body a census node was lowered in, derived from the
/// generator context (`CoreErlangGenerator::census_method_kind`), not from
/// [`ScopeKind`]: `ScopeKind::ClassMethod` is what `threads_no_actor_state()`
/// maps to, which since ADR 0156's cell mode also covers actor instance
/// methods' closures, so it cannot tell them from class methods.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(in crate::core_erlang) enum MethodKind {
    /// An actor instance method body lowered in cell mode.
    ActorMethod,
    /// A block inside an actor instance method (an actor closure, ADR 0137 §3).
    ActorClosure,
    /// A class-side method body.
    ClassMethod,
    /// A value-type instance method body.
    ValueType,
    /// A REPL input.
    Repl,
    /// Anything else (e.g. an actor body outside cell mode, a `state:` default).
    Other,
}

/// The mode as one whitespace-free token: `DirectParams`, `TupleAcc`,
/// or `StateAcc:<fallback reason>`.
fn mode_label(mode: &ThreadingMode) -> String {
    match mode {
        ThreadingMode::DirectParams => "DirectParams".to_string(),
        ThreadingMode::TupleAcc(..) => "TupleAcc".to_string(),
        ThreadingMode::StateAcc(reason) => {
            let reason = match reason {
                StateAccFallbackReason::None => "None".to_string(),
                other => format!("{other:?}"),
            };
            format!(
                "StateAcc:{}",
                reason.split(['(', ' ', '{']).next().unwrap_or("")
            )
        }
    }
}

#[cfg(test)]
pub(in crate::core_erlang) use capture_sink::capture;

/// Whether this thread is capturing the census for a test (always `false`
/// outside `cfg(test)`).
pub(in crate::core_erlang) fn capturing() -> bool {
    #[cfg(test)]
    {
        capture_sink::active()
    }
    #[cfg(not(test))]
    {
        false
    }
}

/// Appends one line per mode-carrying node of `ir` (recursively) to the
/// census file, if `BEAMTALK_THREADING_MODE_CENSUS` is set. `locate` maps a
/// node's span to `file:line@byte-offset`.
pub(in crate::core_erlang) fn record(
    ir: &[ThreadedStmt],
    scope: ScopeKind,
    method: MethodKind,
    locate: &dyn Fn(beamtalk_core::source_analysis::Span) -> String,
) {
    let path = std::env::var_os(CENSUS_ENV);
    if path.is_none() && !capturing() {
        return;
    }
    let mut lines = String::new();
    collect(ir, scope, method, locate, &mut lines);
    if lines.is_empty() {
        return;
    }
    #[cfg(test)]
    capture_sink::push(&lines);
    let Some(path) = path else {
        return;
    };
    if let Ok(mut f) = std::fs::OpenOptions::new()
        .create(true)
        .append(true)
        .open(path)
    {
        let _ = f.write_all(lines.as_bytes());
    }
}

fn collect(
    ir: &[ThreadedStmt],
    scope: ScopeKind,
    method: MethodKind,
    locate: &dyn Fn(beamtalk_core::source_analysis::Span) -> String,
    out: &mut String,
) {
    for stmt in ir {
        match stmt {
            ThreadedStmt::Threaded {
                mode, body, span, ..
            } => {
                let _ = writeln!(
                    out,
                    "THREADMODE {} scope={scope:?} meth={method:?} kind=Threaded mode={}",
                    locate(*span),
                    mode_label(mode)
                );
                collect(body, scope, method, locate, out);
            }
            ThreadedStmt::ConditionalLoop {
                mode,
                body,
                condition,
                span,
                ..
            } => {
                let _ = writeln!(
                    out,
                    "THREADMODE {} scope={scope:?} meth={method:?} kind=ConditionalLoop mode={}",
                    locate(*span),
                    mode_label(mode)
                );
                collect(condition, scope, method, locate, out);
                collect(body, scope, method, locate, out);
            }
            ThreadedStmt::MethodBody { body, .. } | ThreadedStmt::BranchArm { body, .. } => {
                collect(body, scope, method, locate, out);
            }
            _ => {}
        }
    }
}

/// BT-6013: test-only in-process census. A corpus test reads the modes the
/// generator chose for the program it compiles without going through the
/// process-wide environment variable.
#[cfg(test)]
mod capture_sink {
    use std::cell::RefCell;

    thread_local! {
        static LINES: RefCell<Option<Vec<String>>> = const { RefCell::new(None) };
    }

    pub(super) fn active() -> bool {
        LINES.with(|l| l.borrow().is_some())
    }

    pub(super) fn push(text: &str) {
        LINES.with(|l| {
            if let Some(lines) = l.borrow_mut().as_mut() {
                lines.extend(text.lines().map(str::to_string));
            }
        });
    }

    /// Runs `f` with the census captured on this thread; answers the distinct
    /// lines (a node is verified more than once when it is re-wrapped).
    pub(in crate::core_erlang) fn capture<R>(f: impl FnOnce() -> R) -> (R, Vec<String>) {
        LINES.with(|l| *l.borrow_mut() = Some(Vec::new()));
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f));
        let mut lines = LINES.with(|l| l.borrow_mut().take()).unwrap_or_default();
        lines.sort();
        lines.dedup();
        match result {
            Ok(r) => (r, lines),
            Err(payload) => std::panic::resume_unwind(payload),
        }
    }
}
