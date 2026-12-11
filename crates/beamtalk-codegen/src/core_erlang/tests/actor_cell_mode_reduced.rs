// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0156 (BT-5982): the cell-mode versions of the actor-field lowering
//! tests that asserted the shape of the deleted threaded lowering
//! (`StateAcc` / `State1` threading, the cell brackets).
//!
//! Each row of `data/actor_cell_mode_reduced.bt.txt` is the source one of those
//! tests compiled (the row label is the old test's name). What the old test said
//! about *behaviour* is kept: the construct compiles, passes the verifier and
//! `erlc`, and a field write inside it reaches the actor-state cell. The shape
//! it asserted (`StateAcc`, `maps:put(.., State1)`, a bracket) is gone with the
//! lowering that produced it.

use super::assert_all_compile_through_erlc;
use crate::core_erlang::{CodegenOptions, generate_module};

const ROWS: &str = include_str!("data/actor_cell_mode_reduced.bt.txt");

/// `(label, source)` for every row of the fixture.
fn rows() -> Vec<(&'static str, &'static str)> {
    ROWS.split("//// ")
        .filter(|chunk| !chunk.trim().is_empty())
        .map(|chunk| {
            let (label, src) = chunk
                .split_once('\n')
                .expect("a row is a label line then a source");
            (label.trim(), src)
        })
        .collect()
}

/// Whether the source writes a field of `self` (`self.x := ...`).
fn writes_a_field(src: &str) -> bool {
    src.lines().any(|line| {
        line.match_indices("self.").any(|(at, _)| {
            let rest = &line[at + "self.".len()..];
            let name_len = rest
                .find(|c: char| !(c.is_alphanumeric() || c == '_'))
                .unwrap_or(rest.len());
            name_len > 0 && rest[name_len..].trim_start().starts_with(":=")
        })
    })
}

#[test]
fn every_row_lowers_in_cell_mode_verifies_and_compiles_through_erlc() {
    let rows = rows();
    assert!(rows.len() > 50, "the fixture lost its rows: {}", rows.len());
    let mut compiled: Vec<(String, String)> = Vec::new();
    for (label, src) in &rows {
        let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
        let (module, _) = beamtalk_core::source_analysis::parse(tokens);
        // A verifier finding is a debug-build panic here.
        let code = generate_module(&module, CodegenOptions::new("cm_row"))
            .unwrap_or_else(|e| panic!("[{label}] codegen failed: {e:?}\n{src}"));
        assert!(
            code.contains("'beamtalk_cell_mode' = ['true']"),
            "[{label}] module is not cell-mode shaped:\n{code}"
        );
        // (`StateAcc` stays: a loop that threads locals names its accumulator so.)
        for gone in ["_Synced"] {
            assert!(
                !code.contains(gone),
                "[{label}] cell mode must not emit the threaded lowering's `{gone}`:\n{code}"
            );
        }
        if writes_a_field(src) {
            assert!(
                code.contains("call 'erlang':'put'('$bt_actor_state'")
                    || code.contains("call 'beamtalk_actor_state':'put'("),
                "[{label}] a field write must reach the actor-state cell:\n{code}"
            );
        }
        compiled.push(((*label).to_string(), code));
    }
    assert_all_compile_through_erlc(&compiled);
}

#[test]
fn field_write_detection_sees_assignments_only() {
    assert!(writes_a_field("  m => self.n := self.n + 1"));
    assert!(writes_a_field("    self.count   := 0"));
    assert!(!writes_a_field("  m => self.n + 1"));
    assert!(!writes_a_field("  m => self.n = 1"));
}
