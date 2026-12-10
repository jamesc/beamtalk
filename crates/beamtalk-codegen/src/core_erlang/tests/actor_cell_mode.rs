// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0156 Phase 1 (BT-5948): the temporary cell-mode flag.
//!
//! Off, an actor instance method lowers as it always did; on, its fields are
//! read and written inline on the tagged cell `{Owner, Map}`, nothing threads
//! `State`, and it answers `{reply, Value, take()}`. The agreement oracle
//! (`just test-cell-mode-oracle`) is what compares the two by running them;
//! these pin the shape and the one fact that crosses the Rust/Erlang boundary.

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
