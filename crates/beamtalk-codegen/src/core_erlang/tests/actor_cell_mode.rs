// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0156 Phase 2 (BT-5949): cell mode is the default lowering of an actor
//! instance method.
//!
//! In cell mode its fields are read and written inline on the tagged cell
//! `{Owner, Map}`, nothing threads `State`, and it answers
//! `{reply, Value, take()}`. There is no other lowering (BT-5982 deleted the
//! threaded one). These pin the shape and the one fact that crosses the
//! Rust/Erlang boundary.

use crate::core_erlang::{CodegenOptions, generate_module};

const SRC: &str =
    "Actor subclass: Cm\n  state: n = 0\n  bump =>\n    self.n := self.n + 1\n    self.n\n";

fn core() -> String {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(SRC);
    let (module, _) = beamtalk_core::source_analysis::parse(tokens);
    generate_module(&module, CodegenOptions::new("cm")).expect("codegen")
}

/// No option set: an actor instance method lowers in cell mode.
#[test]
fn the_default_is_cell_mode() {
    let code = core();
    assert!(
        code.contains("{'reply', _CellReply, call 'beamtalk_actor_state':'take'()}"),
        "{code}"
    );
}

#[test]
fn reads_and_writes_the_tagged_cell_inline_and_answers_the_cell() {
    let code = core();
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
        code.contains(
            "call 'maps':'get'('__local__m', ( call 'erlang':'element'(2, _ThreadedResult"
        ),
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
        code.contains(
            "call 'maps':'get'('__local__m', ( call 'erlang':'element'(2, _ThreadedResult"
        ),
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
        code.contains(
            "call 'maps':'get'('__local__m', ( call 'erlang':'element'(2, _ThreadedResult"
        ),
        "the arm unpacks the nested fold's local: {code}"
    );
}

/// BT-5980 (ADR 0156 Phase 2c): a `flatMap:`, `takeWhile:`, `dropWhile:` or
/// `partition:` statement whose block writes an outer local lowers in
/// cell mode (no opt-out) and rebinds that local from its construct tuple, so the
/// write is not dropped.
#[test]
fn a_list_op_statement_writing_an_outer_local_rebinds_it_in_cell_mode() {
    let blocks = [
        ("flatMap:", "[:i | n := n + 1. #(i)]"),
        ("takeWhile:", "[:i | n := n + 1. i < 9]"),
        ("dropWhile:", "[:i | n := n + 1. i < 9]"),
        ("partition:", "[:i | n := n + 1. i < 9]"),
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
                "call 'maps':'get'('__local__n', ( call 'erlang':'element'(2, _ThreadedResult"
            ),
            "{selector}: rebinds the written local: {code}"
        );
    }
}

/// BT-5997: in a cell frame the stateful fold of `takeWhile:`/`dropWhile:` skips
/// the block once the flag is false (so they stop at the first false), and
/// `partition:` answers the `Dictionary` non-actor code answers, not a list pair.
#[test]
fn an_outer_local_list_op_in_cell_mode_stops_at_the_first_false_and_partition_answers_a_dictionary()
{
    let lower = |selector: &str| {
        let src = format!(
            "Actor subclass: Lo\n  state: k = 0\n  run =>\n    n := 0\n    #(3, 1, 2) {selector} [:i | n := n + 1. i < 9]\n    n\n"
        );
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let code = generate_module(&module, CodegenOptions::new("lo")).expect("codegen");
        crate::core_erlang::tests::assert_compiles_through_erlc("lo", &code);
        code
    };
    let take = lower("takeWhile:");
    assert!(
        take.contains("case StillTaking of <'false'> when 'true' ->"),
        "takeWhile: skips the block once it has stopped: {take}"
    );
    let drop = lower("dropWhile:");
    assert!(
        drop.contains("case StillDropping of <'false'> when 'true' ->")
            && drop.contains("'setelement'(1,"),
        "dropWhile: keeps the item without evaluating the block once it has started keeping: {drop}"
    );
    let partition = lower("partition:");
    assert!(
        partition.contains("call 'beamtalk_list':'partition_result'("),
        "partition: answers a Dictionary: {partition}"
    );
}

/// BT-6008: in a class method and a value-type method the stateful fold of
/// `takeWhile:`/`dropWhile:` also skips the block once the flag is false, and
/// `partition:` answers the `Dictionary`, not a list pair. Compiles through `erlc`.
#[test]
fn an_outer_local_list_op_in_class_and_value_methods_stops_at_the_first_false_and_partition_answers_a_dictionary()
 {
    let lower = |header: &str, method: &str, selector: &str| {
        let src = format!(
            "{header}\n  {method} items =>\n    n := 0\n    items {selector} [:i | n := n + 1. i < 9]\n    n\n"
        );
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        let code = generate_module(&module, CodegenOptions::new("lo")).expect("codegen");
        crate::core_erlang::tests::assert_compiles_through_erlc("lo", &code);
        code
    };
    for (kind, header, method) in [
        ("class method", "Object subclass: Lo", "class run:"),
        ("value-type method", "Value subclass: Lo", "run:"),
    ] {
        let take = lower(header, method, "takeWhile:");
        assert!(
            take.contains("case StillTaking of <'false'> when 'true' ->"),
            "{kind}: takeWhile: skips the block once it has stopped: {take}"
        );
        let drop = lower(header, method, "dropWhile:");
        assert!(
            drop.contains("case StillDropping of <'false'> when 'true' ->")
                && drop.contains("'setelement'(1,"),
            "{kind}: dropWhile: keeps the item without evaluating the block: {drop}"
        );
        let partition = lower(header, method, "partition:");
        assert!(
            partition.contains("call 'beamtalk_list':'partition_result'("),
            "{kind}: partition: answers a Dictionary: {partition}"
        );
    }
}

/// BT-6008: the list ops that core's producer table lists since BT-7162, as a statement
/// in a class or value-type method, compiles through `erlc` in each position it
/// can take: a statement, the last expression, a `do:` and a `to:do:` body and a
/// conditional arm. (A `ThreadedIr` invariant violation panics in codegen, so a
/// shape the lowering mishandles fails here, not in a user's build.)
#[test]
fn a_list_op_statement_in_a_class_or_value_method_compiles_in_every_position() {
    let ops = [
        "flatMap: [:i | n := n + 1. #(i)]",
        "takeWhile: [:i | n := n + 1. i < 9]",
        "dropWhile: [:i | n := n + 1. i < 9]",
        "partition: [:i | n := n + 1. i < 9]",
    ];
    let positions = [
        ("statement", "    #(3, 1, 2) OP\n    n\n"),
        ("last", "    #(3, 1, 2) OP\n"),
        ("do_body", "    #(1, 2) do: [:k | #(3, 1, 2) OP]\n    n\n"),
        (
            "to_do_body",
            "    1 to: 2 do: [:k | #(3, 1, 2) OP]\n    n\n",
        ),
        ("arm", "    flag ifTrue: [#(3, 1, 2) OP]\n    n\n"),
        ("closure", "    [:k | #(3, 1, 2) OP. n] value: 1\n"),
        ("closure_local", "    [m := 0. #(3, 1, 2) OPM. m] value\n"),
    ];
    for (kind, header, method) in [
        ("class", "Object subclass: Lo", "class run: flag =>"),
        ("value", "Value subclass: Lo", "run: flag =>"),
    ] {
        for op in ops {
            for (position, body) in positions {
                let src = format!(
                    "{header}\n  {method}\n    n := 0\n{}",
                    body.replace("OPM", &op.replace("n := n", "m := m"))
                        .replace("OP", op)
                );
                let tokens = beamtalk_core::source_analysis::lex_with_eof(&src);
                let (module, _) = beamtalk_core::source_analysis::parse(tokens);
                let code = generate_module(&module, CodegenOptions::new("lo"))
                    .unwrap_or_else(|e| panic!("{kind} {position} `{op}`: {e:?}\n{src}"));
                crate::core_erlang::tests::assert_compiles_through_erlc("lo", &code);
            }
        }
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

/// BT-6034 (owner-approved contract change): the `sort:` rows of
/// `a_list_op_statement_writing_an_outer_local_rebinds_it_in_cell_mode` (an
/// actor) and `a_list_op_statement_in_a_class_or_value_method_compiles_in_every_position`
/// (a class and a value-type method). A `sort:` comparator that writes an outer
/// local rebound the local from its construct tuple; `lists:sort/2` controls the
/// comparison order, so semantic analysis now rejects the write and codegen
/// refuses it, in every scope and every position the other list ops compile in.
#[test]
fn a_sort_statement_writing_an_outer_local_is_refused_in_every_scope_and_position() {
    let op = "sort: [:a :b | n := n + 1. a < b]";
    let positions = [
        ("statement", "    #(3, 1, 2) OP\n    n\n"),
        ("last", "    #(3, 1, 2) OP\n"),
        ("do_body", "    #(1, 2) do: [:k | #(3, 1, 2) OP]\n    n\n"),
        (
            "to_do_body",
            "    1 to: 2 do: [:k | #(3, 1, 2) OP]\n    n\n",
        ),
        ("arm", "    flag ifTrue: [#(3, 1, 2) OP]\n    n\n"),
        ("closure", "    [:k | #(3, 1, 2) OP. n] value: 1\n"),
        ("closure_local", "    [m := 0. #(3, 1, 2) OPM. m] value\n"),
    ];
    for (kind, header, method) in [
        (
            "actor",
            "Actor subclass: Lo\n  state: k = 0\n",
            "run: flag =>",
        ),
        ("class", "Object subclass: Lo\n", "class run: flag =>"),
        ("value", "Value subclass: Lo\n", "run: flag =>"),
    ] {
        for (position, body) in positions {
            let src = format!(
                "{header}  {method}\n    n := 0\n{}",
                body.replace("OPM", &op.replace("n := n", "m := m"))
                    .replace("OP", op)
            );
            crate::core_erlang::tests::assert_sort_comparator_write_refused(
                &format!("{kind} {position}"),
                &src,
            );
        }
    }
}

/// BT-6034 review: the refusal gate must be the validator's rule (a write to a
/// captured local or REPL binding), not the broader threading gate. In the REPL a
/// comparator's OWN block local counts as a write for that gate, so
/// `sort: [:a :b | d := a - b. d < 0]` must still compile; the comparator that
/// assigns a REPL binding is semantic analysis' error.
#[test]
fn a_repl_sort_comparator_assigning_only_its_own_local_compiles() {
    use super::ensure_relay_corpus::compile_repl;
    for src in [
        "#(2, 1) sort: [:a :b | d := a - b. d < 0]",
        "#(2, 1) sort: [:a :b | a < b]",
        "t := 3. #(2, 1) sort: [:a :b | a < t]",
    ] {
        let code = compile_repl(src).unwrap_or_else(|e| panic!("`{src}` must compile: {e}"));
        assert!(code.contains("'sort_with'"), "`{src}`: {code}");
    }
    // A write to a REPL binding is semantic analysis' error (the session's known
    // variables; `a_sort_comparator_assigning_an_outer_local_is_rejected_in_every_context_and_position`
    // covers the REPL root). Were it to reach codegen, the comparator is a plain
    // closure that raises `stateful_block_dispatch` when called, never a silent drop.
    let code = compile_repl("n := 0. #(2, 1) sort: [:a :b | n := n + 1. a < b]")
        .expect("codegen does not refuse a REPL-binding write");
    assert!(code.contains("'stateful_block_dispatch'"), "{code}");
}

/// BT-6034 review: the accepted side of the contract at codegen level, in an
/// actor (a field read and a self-send in the comparator), a class method and a
/// value type (a comparator with its own block local, reading a captured local).
#[test]
fn a_sort_comparator_that_assigns_no_outer_local_compiles_in_every_scope() {
    for (label, src) in [
        (
            "actor",
            "Actor subclass: Lo\n  state: k = 3\n  cmp: a with: b => a < b\n  run =>\n    #(3, 1, 2) sort: [:a :b | self.k > 2. self cmp: a with: b]\n",
        ),
        (
            "class",
            "Object subclass: Lo\n  class run =>\n    t := 3\n    #(3, 1, 2) sort: [:a :b | d := a - b. d < t]\n",
        ),
        (
            "value",
            "Value subclass: Lo\n  run =>\n    t := 3\n    #(3, 1, 2) sort: [:a :b | d := a - b. d < t]\n",
        ),
    ] {
        assert!(
            crate::core_erlang::tests::codegen_error(src).is_none(),
            "{label}: must compile:\n{src}"
        );
    }
}
