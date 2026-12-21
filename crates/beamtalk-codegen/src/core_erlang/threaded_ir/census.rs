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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::core_erlang::leaf;
    use crate::core_erlang::threaded_ir::ir::{
        BindOp, FoldAccShape, FrameId, ValueRef, VersionPrefix, VersionedVar,
    };
    use beamtalk_cerl_doc::Document;
    use beamtalk_core::source_analysis::Span;
    use regex::Regex;

    fn locate(span: Span) -> String {
        format!("t.bt:1@{}", span.start())
    }

    fn threaded(mode: ThreadingMode, start: u32, body: Vec<ThreadedStmt>) -> ThreadedStmt {
        ThreadedStmt::Threaded {
            mode,
            frame: FrameId::new(1),
            threads: Vec::new(),
            body,
            produces: Vec::new(),
            span: Span::new(start, start + 1),
        }
    }

    fn while_loop(
        mode: ThreadingMode,
        start: u32,
        condition: Vec<ThreadedStmt>,
        body: Vec<ThreadedStmt>,
    ) -> ThreadedStmt {
        let frame = FrameId::new(2);
        ThreadedStmt::ConditionalLoop {
            fn_name: "while".to_string(),
            mode,
            frame,
            threads: Vec::new(),
            counter: None,
            condition,
            condition_families: Vec::new(),
            condition_value: ValueRef::Literal("'true'"),
            continue_arm: Document::Str("<continue>"),
            body,
            produces: vec![VersionedVar::new(VersionPrefix::Bindings, 0, frame)],
            outer_args: Some(vec![leaf::var("State".to_string())]),
            exit_arm: Document::Str("<exit>"),
            entry_line: None,
            span: Span::new(start, start + 1),
        }
    }

    fn collect_lines(ir: &[ThreadedStmt]) -> Vec<String> {
        let mut out = String::new();
        collect(
            ir,
            ScopeKind::ValueType,
            MethodKind::ValueType,
            &locate,
            &mut out,
        );
        out.lines().map(str::to_string).collect()
    }

    #[test]
    fn mode_label_names_each_mode_as_one_token() {
        assert_eq!(mode_label(&ThreadingMode::DirectParams), "DirectParams");
        assert_eq!(
            mode_label(&ThreadingMode::TupleAcc(2, FoldAccShape::Tuple)),
            "TupleAcc"
        );
        assert_eq!(
            mode_label(&ThreadingMode::TupleAcc(1, FoldAccShape::Bare)),
            "TupleAcc"
        );
    }

    #[test]
    fn mode_label_keeps_only_the_fallback_reason_variant_name() {
        let label = |reason| mode_label(&ThreadingMode::StateAcc(reason));
        assert_eq!(label(StateAccFallbackReason::None), "StateAcc:None");
        assert_eq!(
            label(StateAccFallbackReason::NoThreadedLocals),
            "StateAcc:NoThreadedLocals"
        );
        assert_eq!(
            label(StateAccFallbackReason::ConditionStateEffects),
            "StateAcc:ConditionStateEffects"
        );
        // `Other(detail)` debug-prints with a parenthesised, space-bearing payload:
        // the label drops it so the token stays whitespace-free.
        assert_eq!(
            label(StateAccFallbackReason::Other("forced by the oracle")),
            "StateAcc:Other"
        );
    }

    #[test]
    fn collect_emits_one_line_per_mode_carrying_node() {
        let ir = vec![
            threaded(ThreadingMode::DirectParams, 10, Vec::new()),
            while_loop(
                ThreadingMode::StateAcc(StateAccFallbackReason::ConditionStateEffects),
                20,
                Vec::new(),
                Vec::new(),
            ),
        ];
        assert_eq!(
            collect_lines(&ir),
            vec![
                "THREADMODE t.bt:1@10 scope=ValueType meth=ValueType kind=Threaded mode=DirectParams",
                "THREADMODE t.bt:1@20 scope=ValueType meth=ValueType kind=ConditionalLoop \
                 mode=StateAcc:ConditionStateEffects",
            ]
        );
    }

    #[test]
    fn collect_descends_into_wrappers_bodies_and_loop_conditions() {
        let ir = vec![ThreadedStmt::MethodBody {
            frame: FrameId::ROOT,
            threads: Vec::new(),
            span: Span::default(),
            body: vec![ThreadedStmt::BranchArm {
                frame: FrameId::new(3),
                threads: Vec::new(),
                body: vec![while_loop(
                    ThreadingMode::DirectParams,
                    30,
                    // a node in the condition block is counted ...
                    vec![threaded(ThreadingMode::DirectParams, 31, Vec::new())],
                    // ... and so is one in the body, nested in a `Threaded`.
                    vec![threaded(
                        ThreadingMode::TupleAcc(1, FoldAccShape::Bare),
                        32,
                        vec![threaded(ThreadingMode::DirectParams, 33, Vec::new())],
                    )],
                )],
            }],
        }];
        let offsets: Vec<String> = collect_lines(&ir)
            .iter()
            .map(|l| l.split_whitespace().nth(1).unwrap().to_string())
            .collect();
        assert_eq!(
            offsets,
            vec!["t.bt:1@30", "t.bt:1@31", "t.bt:1@32", "t.bt:1@33"]
        );
    }

    #[test]
    fn collect_ignores_nodes_that_carry_no_mode() {
        let frame = FrameId::ROOT;
        let ir = vec![ThreadedStmt::Bind {
            target: VersionedVar::new(VersionPrefix::Bindings, 1, frame),
            source: VersionedVar::new(VersionPrefix::Bindings, 0, frame),
            op: BindOp::Put {
                field: "k".to_string(),
                value: ValueRef::Literal("1"),
            },
            span: Span::default(),
        }];
        assert!(
            collect_lines(&ir).is_empty(),
            "a plain Bind is not a census node"
        );
    }

    #[test]
    fn lines_match_the_histogram_scripts_grammar() {
        // `scripts/ci/threading-mode-histogram.py` parses these lines with this
        // pattern: the census output is a contract with it.
        let line = Regex::new(r"^THREADMODE (\S+) scope=(\w+) meth=(\w+) kind=(\w+) mode=(\S+)$")
            .expect("regex");
        let ir = vec![
            threaded(
                ThreadingMode::TupleAcc(2, FoldAccShape::Tuple),
                1,
                Vec::new(),
            ),
            while_loop(
                ThreadingMode::StateAcc(StateAccFallbackReason::Other("a detail (with parens)")),
                2,
                Vec::new(),
                Vec::new(),
            ),
        ];
        let lines = collect_lines(&ir);
        assert_eq!(lines.len(), 2);
        for l in &lines {
            assert!(line.is_match(l), "census line does not parse: {l}");
        }
    }

    #[test]
    fn capture_returns_distinct_sorted_lines_and_the_closure_result() {
        let ir = vec![
            threaded(ThreadingMode::DirectParams, 9, Vec::new()),
            threaded(ThreadingMode::DirectParams, 2, Vec::new()),
        ];
        let (answer, lines) = capture(|| {
            assert!(capturing());
            // A node verified twice (re-wrapped) records twice, captured once.
            record(
                &ir,
                ScopeKind::ClassMethod,
                MethodKind::ActorClosure,
                &locate,
            );
            record(
                &ir,
                ScopeKind::ClassMethod,
                MethodKind::ActorClosure,
                &locate,
            );
            42
        });
        assert_eq!(answer, 42);
        assert!(!capturing(), "capture clears the sink on exit");
        assert_eq!(
            lines,
            vec![
                "THREADMODE t.bt:1@2 scope=ClassMethod meth=ActorClosure kind=Threaded \
                 mode=DirectParams",
                "THREADMODE t.bt:1@9 scope=ClassMethod meth=ActorClosure kind=Threaded \
                 mode=DirectParams",
            ]
        );
    }

    #[test]
    fn capture_skips_an_ir_with_no_mode_carrying_node() {
        let ((), lines) = capture(|| {
            record(&[], ScopeKind::Repl, MethodKind::Repl, &locate);
        });
        assert!(lines.is_empty());
    }

    #[test]
    fn capture_resumes_a_panic_and_clears_the_sink() {
        let result = std::panic::catch_unwind(|| {
            capture(|| -> () { panic!("boom") });
        });
        assert!(result.is_err(), "the panic propagates out of capture");
        assert!(
            !capturing(),
            "the sink is cleared even when the closure panics"
        );
    }
}
