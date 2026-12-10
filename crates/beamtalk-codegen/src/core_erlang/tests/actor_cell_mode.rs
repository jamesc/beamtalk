// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0156 Phase 2 (BT-5949): cell mode is the default lowering of an actor
//! instance method.
//!
//! In cell mode its fields are read and written inline on the tagged cell
//! `{Owner, Map}`, nothing threads `State`, and it answers
//! `{reply, Value, take()}`. `with_actor_cell_mode(false)` keeps the threaded
//! lowering for the tests of the bracket machinery that the opt-out methods
//! still use. These pin the shape and the one fact that crosses the
//! Rust/Erlang boundary.

use crate::core_erlang::{CodegenOptions, generate_module};

const SRC: &str =
    "Actor subclass: Cm\n  state: n = 0\n  bump =>\n    self.n := self.n + 1\n    self.n\n";

fn core(cell_mode: bool) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(SRC);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    generate_module(
        &module,
        CodegenOptions::new("cm").with_actor_cell_mode(cell_mode),
    )
    .expect("codegen")
}

/// No option set: an actor instance method lowers in cell mode.
#[test]
fn the_default_is_cell_mode() {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(SRC);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("cm")).expect("codegen");
    assert_eq!(code, core(true));
    assert!(
        code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
        "{code}"
    );
}

#[test]
fn the_flag_off_threads_state_and_touches_no_cell_inline() {
    let code = core(false);
    assert!(
        !code.contains("'erlang':'get'('$bt_actor_state')"),
        "{code}"
    );
}

#[test]
fn the_flag_on_reads_and_writes_the_tagged_cell_inline_and_answers_the_cell() {
    let code = core(true);
    assert!(
        code.contains("call 'erlang':'element'(2, call 'erlang':'get'('$bt_actor_state'))"),
        "{code}"
    );
    assert!(
        code.contains("call 'erlang':'put'('$bt_actor_state', {call 'erlang':'element'(1,"),
        "{code}"
    );
    assert!(
        code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
        "{code}"
    );
    assert!(
        code.contains("call 'beamtalk_actor_state':'store'(State)"),
        "{code}"
    );
}

/// The inline form names the cell's process-dictionary key once, here and in
/// `beamtalk_actor_state.erl`'s `?CELL`: the two must be the same atom.
#[test]
fn cell_key_matches_the_runtime_define() {
    let erl = std::fs::read_to_string(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/../../runtime/apps/beamtalk_runtime/src/beamtalk_actor_state.erl"
    ))
    .expect("read beamtalk_actor_state.erl");
    let line = erl
        .lines()
        .find(|l| l.starts_with("-define(CELL,"))
        .expect("-define(CELL, ...)");
    assert!(
        line.contains(&format!(
            "'{}'",
            crate::core_erlang::actor_state_access::CELL_KEY
        )),
        "{line}"
    );
}

const ENSURE_SRC: &str = "Actor subclass: Ce\n  state: n = 0\n  runEnsure: blk =>\n    [blk value] ensure: [self.n := 40]\n    0\n";

fn ensure_core(cell_mode: bool) -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(ENSURE_SRC);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    generate_module(
        &module,
        CodegenOptions::new("ce").with_actor_cell_mode(cell_mode),
    )
    .expect("codegen")
}

/// BT-5977: a cell-mode `ensure:` whose cleanup writes the cell tells the
/// test-build commit check before it re-raises, so a foreign `^` that leaves
/// the cell ahead of the throw is not reported as a stale cell.
#[test]
fn the_flag_on_ensure_notes_the_unwound_throw_before_the_reraise() {
    let code = ensure_core(true);
    let note = code
        .find("call 'beamtalk_actor_state':'note_unwound'(")
        .unwrap_or_else(|| panic!("no note_unwound: {code}"));
    let raise = code[note..]
        .find("primop 'raw_raise'")
        .unwrap_or_else(|| panic!("no raw_raise after the note: {code}"));
    assert!(
        !code[note..note + raise].contains("apply "),
        "note_unwound must sit directly before the re-raise, after the cleanup: {code}"
    );
}

#[test]
fn the_flag_off_ensure_output_is_unchanged() {
    let code = ensure_core(false);
    assert!(!code.contains("'note_unwound'"), "{code}");
}

/// BT-5980: a nil conditional whose arm assigns a local lowers in cell mode
/// (no opt-out). The arm is a closure; a producer right-hand side in it
/// (`s := xs inject: 0 into: [...]` writing the arm's own `m`) unpacks the
/// locals its carrier packs, so `m` and `s` read the fold's results rather
/// than the raw `{Value, Map}` tuple.
#[test]
fn a_nil_arm_that_assigns_a_local_lowers_in_cell_mode_and_unpacks_a_fold_producer() {
    let src = "Actor subclass: Nm\n  state: n = 0\n  arm: c =>\n    c ifNotNil: [:_x |\n      m := 0\n      s := #(1, 2) inject: 0 into: [:acc :e | m := m + e. acc + e]\n      m + s]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("nm")).expect("codegen");
    assert!(
        code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
        "the method lowers in cell mode: {code}"
    );
    assert!(
        code.contains("call 'maps':'get'('__local__m', call 'erlang':'element'(2, _ThreadedResult"),
        "the arm unpacks the fold's local: {code}"
    );
}

/// BT-5980: the same producer right-hand side in a class-method closure
/// (`threads_no_actor_state` covers class methods too) unpacks the local its
/// fold writes, instead of binding the raw `{Value, Map}` carrier.
#[test]
fn a_class_method_closure_unpacks_a_fold_producer_assigned_to_a_local() {
    let src = "Object subclass: Cm2\n  class run: xs =>\n    xs collect: [:x |\n      m := 0\n      s := #(1, 2) inject: 0 into: [:acc :e | m := m + e. acc + e]\n      m + s]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("cm2")).expect("codegen");
    assert!(
        code.contains("call 'maps':'get'('__local__m', call 'erlang':'element'(2, _ThreadedResult"),
        "the closure unpacks the fold's local: {code}"
    );
}

/// BT-5980: a producer nested in an operand of the assigned value
/// (`s := 1 + (xs inject: ...)`) in a nil arm also unpacks its local.
#[test]
fn a_nil_arm_unpacks_a_fold_producer_nested_in_an_assigned_operand() {
    let src = "Actor subclass: Nn\n  state: n = 0\n  arm: c =>\n    c ifNotNil: [:_x |\n      m := 0\n      s := 1 + (#(1, 2) inject: 0 into: [:acc :e | m := m + e. acc + e])\n      m + s]\n";
    let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    let code = generate_module(&module, CodegenOptions::new("nn")).expect("codegen");
    assert!(
        code.contains("call 'maps':'get'('__local__m', call 'erlang':'element'(2, _ThreadedResult"),
        "the arm unpacks the nested fold's local: {code}"
    );
}

/// BT-5980 (ADR 0156 Phase 2c): a `flatMap:`, `takeWhile:`, `dropWhile:`,
/// `partition:` or `sort:` statement whose block writes an outer local lowers in
/// cell mode (no opt-out) and rebinds that local from its construct tuple, so the
/// write is not dropped.
#[test]
fn a_list_op_statement_writing_an_outer_local_rebinds_it_in_cell_mode() {
    let blocks = [
        ("flatMap:", "[:i | n := n + 1. #(i)]"),
        ("takeWhile:", "[:i | n := n + 1. i < 9]"),
        ("dropWhile:", "[:i | n := n + 1. i < 9]"),
        ("partition:", "[:i | n := n + 1. i < 9]"),
        ("sort:", "[:a :b | n := n + 1. a < b]"),
    ];
    for (selector, block) in blocks {
        let src = format!(
            "Actor subclass: Lo\n  state: k = 0\n  run =>\n    n := 0\n    #(3, 1, 2) {selector} {block}\n    n\n"
        );
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let code = generate_module(&module, CodegenOptions::new("lo")).expect("codegen");
        assert!(
            code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
            "{selector}: lowers in cell mode: {code}"
        );
        assert!(
            code.contains(
                "call 'maps':'get'('__local__n', call 'erlang':'element'(2, _ThreadedResult"
            ),
            "{selector}: rebinds the written local: {code}"
        );
    }
}

/// BT-5980: a list-op statement nested in a loop body (`do:`) or a nil arm hands
/// its write to the enclosing construct: the module is cell mode, compiles
/// through `erlc`, and the list op rebinds `n` from its own construct tuple.
/// (The threaded lowering fails its verifier on the loop-body shape, so no
/// fixture the audit corpora compile threaded can hold it.)
#[test]
fn a_list_op_statement_nested_in_a_loop_body_or_a_nil_arm_rebinds_its_local() {
    for body in [
        "#(1, 2) do: [:x | #(1, 2, 3) takeWhile: [:i | n := n + 1. true]. x]",
        "#(1, 2) do: [:x | #(1, 2, 3) takeWhile: [:i | n := n + 1. true]]",
        "1 ifNotNil: [:_x | #(1, 2, 3) partition: [:i | n := n + 1. i > 1]. nil]",
    ] {
        let src = format!(
            "Actor subclass: Nest\n  state: k = 0\n  run =>\n    n := 0\n    {body}\n    n\n"
        );
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let code = generate_module(&module, CodegenOptions::new("nest")).expect("codegen");
        assert!(
            code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
            "`{body}` lowers in cell mode: {code}"
        );
        assert!(
            code.contains("call 'maps':'get'('__local__n'"),
            "`{body}` rebinds the written local: {code}"
        );
        crate::core_erlang::tests::assert_compiles_through_erlc("nest", &code);
    }
}
