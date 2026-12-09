// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5919: the legacy Tier 2 stateful-block path is dead for every source the
//! validator accepts.
//!
//! A block that writes a captured local is lowered in place by the construct
//! that runs it, never as a closure value (ADR 0133). Semantic analysis rejects
//! every position that would store, return or pass one, so a block that writes
//! a captured local and reaches `generate_block_fun` is only answered, never
//! run, and lowers as a closed `fun` that raises `stateful_block_dispatch`
//! (`generate_unrun_writing_block`). That lowering cannot tell a validator gap
//! from an answered block, so this corpus is what pins the line: it compiles,
//! through the full
//! pipeline (parse, `analyse_full`, lowering for codegen, codegen with the
//! analysis handed off), every combination of
//!
//! - host kind: class method, actor method, value-type method, REPL root;
//! - position: the statement, a loop body, a conditional arm, a `match:` arm, a
//!   protected block, a handler block, nested twice;
//! - holder: the writing block stored, returned, passed, evaluated in place,
//!   held as a loop or conditional body, as a handler, or answered by a `match:`
//!   arm (which does not run it);
//! - what the block writes: a local, a field, both,
//!
//! and requires that every holder is classified: a holder whose construct runs
//! the block never takes the unrun lowering, a holder that only answers it does,
//! and a holder that stores, returns or passes it is rejected by the validator
//! (so a validator gap fails here, not at run time). Every accepted source
//! compiles without an internal error. (Before
//! the deletion the same corpus ran with `reach::hit` markers on the builders
//! and the prescan promotion: zero hits.)

use crate::core_erlang::fault::recording_producers;
use crate::core_erlang::reach;
use crate::core_erlang::{
    CodeGenContext, CodeGenError, CodegenOptions, CoreErlangGenerator,
    generate_module_with_warnings,
};
use beamtalk_core::ast::Expression;
use beamtalk_core::semantic_analysis::{
    AnalysisContext, analyse_full, lower_analysed_module_for_codegen,
};
use beamtalk_core::source_analysis::{Severity, lex_with_eof, parse};

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Host {
    Class,
    Actor,
    ValueType,
    Repl,
}

const HOSTS: [Host; 4] = [Host::Class, Host::Actor, Host::ValueType, Host::Repl];

/// What the writing block does: `(label, statements, writes a field)`.
const WRITES: &[(&str, &str, bool)] = &[
    ("local", "t := t + 1", false),
    ("field", "self.n := self.n + 1", true),
    ("both", "t := t + 1. self.n := self.n + 1", true),
];

/// Where the writing block sits: `{b}` is the holder statement.
const POSITIONS: &[&str] = &[
    "{b}",
    "1 to: 3 do: [:i | {b}]",
    "xs do: [:e | {b}]",
    "3 timesRepeat: [{b}]",
    "c ifTrue: [{b}]",
    "c ifTrue: [0] ifFalse: [{b}]",
    "c match: [#a -> [{b}] value; _ -> 0]",
    "c match: [#a -> 0; _ -> ([{b}] value)]",
    "[{b}] on: Error do: [:e | 0]",
    "[0] on: Error do: [:e | {b}]",
    "[{b}] ensure: [u := u + 1]",
    "1 to: 2 do: [:i | c ifTrue: [{b}]]",
    "c ifTrue: [xs do: [:e | {b}]]",
    "xs do: [:e | c match: [#a -> [{b}] value; _ -> 0]]",
];

/// What holds the writing block `[{w}]`: `(label, statement)`.
const HOLDERS: &[(&str, &str)] = &[
    ("stored", "v := [{w}]. v value"),
    ("stored-unused", "v := [{w}]"),
    (
        "stored-conditional",
        "v := c ifTrue: [[{w}]] ifFalse: [[0]]. v value",
    ),
    ("returned", "^[{w}]"),
    ("passed", "xs collect: [{w}. 1]"),
    ("passed-block", "self probeTake: [{w}]"),
    ("value", "[{w}] value"),
    ("value-arg", "[:x | {w}] value: 1"),
    ("loop", "xs do: [:e | {w}]"),
    ("counted", "1 to: 2 do: [:i | {w}]"),
    ("repeat", "2 timesRepeat: [{w}]"),
    ("while", "[t < 3] whileTrue: [{w}]"),
    ("fold", "xs inject: 0 into: [:a :e | {w}. a + e]"),
    ("conditional", "c ifTrue: [{w}]"),
    ("conditional-both", "c ifTrue: [{w}] ifFalse: [{w}]"),
    ("protected", "[{w}] on: Error do: [:e | 0]"),
    ("handler", "[0] on: Error do: [:e | {w}]"),
    ("cleanup", "[0] ensure: [{w}]"),
    // The arm answers the block without running it (the repro of BT-5914).
    ("arm-block", "c match: [#a -> [{w}]; _ -> [{w}]]"),
    ("arm-block-one", "c match: [#a -> [{w}]; _ -> 0]"),
    (
        "arm-block-param",
        "c match: [#a -> [:x | {w}]; _ -> [:x | 0]]",
    ),
    ("arm-block-paren", "c match: [#a -> ([{w}]); _ -> 0]"),
    (
        "arm-block-guard",
        "c match: [x when: [x isNil] -> [{w}]; _ -> 0]",
    ),
    (
        "arm-block-value",
        "(c match: [#a -> [{w}]; _ -> [0]]) value",
    ),
    (
        "arm-block-assigned",
        "r := c match: [#a -> [{w}]; _ -> [{w}]]. r",
    ),
    ("arm-block-returned", "^c match: [#a -> [{w}]; _ -> [{w}]]"),
    (
        "arm-block-passed",
        "self probeTake: (c match: [#a -> [{w}]; _ -> [{w}]])",
    ),
    (
        "arm-block-collected",
        "xs collect: [:e | c match: [#a -> [{w}]; _ -> [{w}]]]",
    ),
    (
        "arm-block-folded",
        "xs inject: 0 into: [:a :e | c match: [#a -> [{w}]; _ -> [{w}]]]",
    ),
    ("arm-inplace", "c match: [#a -> ({w}); _ -> 0]"),
    (
        "arm-mixed-write",
        "c match: [#a -> (t := t + 1); _ -> [{w}]]",
    ),
    (
        "arm-mixed-write-first",
        "c match: [#a -> [{w}]; _ -> (t := t + 1)]",
    ),
    ("arm-mixed-value", "c match: [#a -> 0; _ -> [{w}] value]"),
    (
        "arm-block-three",
        "c match: [#a -> [{w}]; #b -> [{w}]; _ -> 0]",
    ),
    (
        "arm-nested-match",
        "c match: [#a -> (c match: [#a -> [{w}]; _ -> 0]); _ -> 0]",
    ),
    ("arm-binding", "c match: [x -> [{w}]]"),
    ("arm-tuple", "{c, 1} match: [{#a, k} -> [{w}]; _ -> 0]"),
    ("cond-arm-block", "c ifTrue: [[{w}]] ifFalse: [0]"),
    ("cond-arm-block-stmt", "c ifTrue: [[{w}]. 1] ifFalse: [0]"),
    ("loop-block-body", "xs do: [:e | [{w}]]"),
    ("block-in-block", "[[{w}]] value"),
    ("block-last-of-handler", "[0] on: Error do: [:e | [{w}]]"),
    (
        "cond-block-value",
        "(c ifTrue: [[{w}]] ifFalse: [[0]]) value",
    ),
];

/// Holders whose construct runs the writing block (or whose source the
/// validator rejects): the unrun closure never appears for these.
const RUN_HOLDERS: &[&str] = &[
    "value",
    "value-arg",
    "loop",
    "counted",
    "repeat",
    "while",
    "fold",
    "conditional",
    "conditional-both",
    "protected",
    "handler",
    "cleanup",
    "arm-inplace",
    "arm-mixed-value",
];

/// Holders the validator must reject for a block that writes a local: the block
/// is stored, returned or passed (ADR 0133).
const REJECTED_HOLDERS: &[&str] = &[
    "stored",
    "stored-unused",
    "stored-conditional",
    "returned",
    "passed",
    "passed-block",
    "arm-block-assigned",
    "arm-block-value",
    "arm-block-returned",
    "arm-block-passed",
    "cond-block-value",
];

/// Holders the validator may accept but codegen rejects with a structured error
/// (a guard that is not a comparison): they never compile, so never lower a block.
const CODEGEN_REJECTED_HOLDERS: &[&str] = &["arm-block-guard"];

/// Holders that only answer the writing block, never run it: the lowering in
/// place of BT-5919.
const ANSWERED_HOLDERS: &[&str] = &[
    "arm-block",
    "arm-block-one",
    "arm-block-param",
    "arm-block-paren",
    // BT-5964: the validator accepts these although the answered block is the
    // collected or folded value; it raises `stateful_block_dispatch` if applied.
    // They move to `REJECTED_HOLDERS` when the validator follows arm values.
    "arm-block-collected",
    "arm-block-folded",
    "arm-block-three",
    "arm-mixed-write",
    "arm-mixed-write-first",
    "arm-nested-match",
    "arm-binding",
    "arm-tuple",
    "cond-arm-block",
    "cond-arm-block-stmt",
    "loop-block-body",
    "block-in-block",
    "block-last-of-handler",
];

fn method_source(host: Host, body: &str) -> String {
    let indented: String = body
        .lines()
        .fold(String::new(), |acc, l| acc + "    " + l + "\n");
    let prelude = "    t := 0\n    u := 0\n    c := #a\n    xs := #(1, 2, 3)\n";
    match host {
        Host::Class => format!(
            "Object subclass: Probe\n\n  class probeTake: _b => 0\n\n  class run =>\n{prelude}{indented}    t\n"
        )
        .replace("self probeTake:", "Probe probeTake:"),
        Host::Actor => format!(
            "Actor subclass: Probe\n  state: n = 0\n\n  probeTake: _b => 0\n\n  run =>\n{prelude}{indented}    t\n"
        ),
        Host::ValueType => format!(
            "Object subclass: Probe\n  field: n = 0\n\n  probeTake: _b => 0\n\n  run =>\n{prelude}{indented}    t\n"
        ),
        Host::Repl => unreachable!("the REPL root has no method"),
    }
}

/// Compiles one source for `host`; `None` when the validator rejects it.
fn compile(host: Host, src: &str) -> Option<Result<(), CodeGenError>> {
    let (module, parse_diagnostics) = parse(lex_with_eof(src));
    if !parse_diagnostics.is_empty() {
        return None;
    }
    let known = ["t", "u", "c", "xs", "r", "v"];
    let ctx = if host == Host::Repl {
        AnalysisContext::default().with_known_vars(&known)
    } else {
        AnalysisContext::default()
    };
    let analysis = analyse_full(&module, ctx);
    if analysis
        .diagnostics
        .iter()
        .any(|d| d.severity == Severity::Error)
    {
        return None;
    }
    if host == Host::Repl {
        let statements: Vec<&Expression> =
            module.expressions.iter().map(|s| &s.expression).collect();
        let (result, _) = recording_producers(|| {
            let mut generator = CoreErlangGenerator::new("tier2_dead_repl");
            generator.context = CodeGenContext::Repl;
            generator.set_is_repl_mode(true);
            generator.push_scope();
            generator.bind_var("__bindings__", "Bindings");
            for stmt in &statements {
                if generator
                    .repl_statement_with_producers(stmt, stmt)?
                    .is_none()
                {
                    generator.expression_doc_with_repl_mutation_tracking(stmt)?;
                }
            }
            Ok::<(), CodeGenError>(())
        });
        return Some(result);
    }
    let mut lowered = module.clone();
    lower_analysed_module_for_codegen(&mut lowered, &analysis);
    Some(
        generate_module_with_warnings(
            &lowered,
            CodegenOptions::new("tier2_dead").with_analysis(analysis),
        )
        .map(|_| ()),
    )
}

#[test]
#[allow(clippy::too_many_lines)]
fn no_validated_source_reaches_a_closure_that_writes_a_captured_local() {
    let (mut sources, mut accepted, mut compiled, mut writing_accepted) = (0, 0, 0, 0);
    let mut arm_block_accepted = 0;
    let mut unrun: std::collections::BTreeMap<&str, usize> = std::collections::BTreeMap::new();
    let mut internal: Vec<String> = Vec::new();
    let mut rejected: Vec<String> = Vec::new();
    let mut codegen_rejected: std::collections::BTreeMap<&str, usize> =
        std::collections::BTreeMap::new();
    let mut compiled_by: std::collections::BTreeMap<&str, usize> =
        std::collections::BTreeMap::new();
    let mut accepted_local: std::collections::BTreeMap<&str, usize> =
        std::collections::BTreeMap::new();
    for host in HOSTS {
        for (write_label, write, writes_field) in WRITES {
            // A class has no slots to write and the REPL root has no `self`.
            if *writes_field && matches!(host, Host::Class | Host::Repl) {
                continue;
            }
            for position in POSITIONS {
                for (holder_label, holder) in HOLDERS {
                    let stmt = position.replace("{b}", &holder.replace("{w}", write));
                    let src = if host == Host::Repl {
                        // The REPL has no `self` to send `probeTake:` to.
                        if stmt.contains("self probeTake:") {
                            continue;
                        }
                        format!("t := 0\nu := 0\nc := #a\nxs := #(1, 2, 3)\n{stmt}\n")
                    } else {
                        method_source(host, &stmt)
                    };
                    sources += 1;
                    reach::take();
                    let Some(result) = compile(host, &src) else {
                        continue;
                    };
                    if reach::take().contains("unrun_writing_block") {
                        *unrun.entry(*holder_label).or_insert(0) += 1;
                    }
                    accepted += 1;
                    let writes_local = *write_label != "field";
                    if writes_local {
                        *accepted_local.entry(*holder_label).or_insert(0) += 1;
                        writing_accepted += 1;
                        if holder_label.starts_with("arm-block") {
                            arm_block_accepted += 1;
                        }
                    }
                    match result {
                        Ok(()) => {
                            compiled += 1;
                            *compiled_by.entry(*holder_label).or_insert(0) += 1;
                        }
                        Err(CodeGenError::Internal(message)) => {
                            internal.push(format!(
                                "{host:?}/{write_label}/{holder_label}: {message}\n{src}"
                            ));
                        }
                        // A structured rejection is allowed: it names the construct.
                        Err(error) => {
                            // A structured rejection names a construct; a block that
                            // only writes a local is never one, outside the holders
                            // whose guard codegen cannot lower.
                            if CODEGEN_REJECTED_HOLDERS.contains(holder_label) {
                                *codegen_rejected.entry(*holder_label).or_insert(0) += 1;
                            }
                            if *write_label == "local"
                                && !CODEGEN_REJECTED_HOLDERS.contains(holder_label)
                            {
                                rejected.push(format!("{host:?}/{holder_label}: {error:?}\n{src}"));
                            }
                        }
                    }
                }
            }
        }
    }
    // A block the construct runs is lowered in place by it. The closure that
    // is never run (`generate_unrun_writing_block`) is for a block that is only
    // answered; a run block that reached it would have its write dropped.
    for holder in RUN_HOLDERS {
        assert!(
            !unrun.contains_key(holder),
            "a block the `{holder}` construct runs was lowered as an unrun closure: {unrun:?}"
        );
    }
    for (label, _) in HOLDERS {
        let classified = [
            RUN_HOLDERS,
            ANSWERED_HOLDERS,
            REJECTED_HOLDERS,
            CODEGEN_REJECTED_HOLDERS,
        ]
        .iter()
        .filter(|list| list.contains(label))
        .count();
        assert_eq!(
            classified, 1,
            "holder `{label}` must be in exactly one list"
        );
    }
    for holder in REJECTED_HOLDERS {
        assert!(
            !accepted_local.contains_key(holder),
            "the validator accepted a block that writes a local in `{holder}`: {accepted_local:?}"
        );
    }
    for holder in ANSWERED_HOLDERS {
        assert!(
            unrun.contains_key(holder),
            "no accepted `{holder}` source lowered its writing block as an unrun closure: {unrun:?}"
        );
    }
    assert!(
        internal.is_empty(),
        "validated sources reached an internal error:\n{}",
        internal.join("\n---\n")
    );
    assert!(sources > 3000, "only {sources} sources generated");
    assert!(
        rejected.is_empty(),
        "a source that only writes a local was rejected by codegen:\n{}",
        rejected.join("\n---\n")
    );
    for holder in CODEGEN_REJECTED_HOLDERS {
        assert!(
            codegen_rejected.contains_key(holder),
            "no source of `{holder}` reached codegen: the holder tests nothing"
        );
        assert!(
            !compiled_by.contains_key(holder) && !unrun.contains_key(holder),
            "`{holder}` is rejected by codegen but compiled: {compiled_by:?} {unrun:?}"
        );
    }
    assert!(accepted > 500, "only {accepted} sources accepted");
    assert!(compiled > 400, "only {compiled} sources compiled");
    assert!(
        writing_accepted > 300,
        "only {writing_accepted} accepted sources write a local"
    );
    assert!(
        arm_block_accepted > 20,
        "only {arm_block_accepted} accepted sources hold a writing `match:` arm block"
    );
}
