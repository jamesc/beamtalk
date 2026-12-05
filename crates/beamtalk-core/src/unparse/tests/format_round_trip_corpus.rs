// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Corpus-wide round-trip invariant for `format_source` (BT-5183).
//!
//! Formats every `.bt` file under `stdlib/`, `examples/`, `tests/` and the
//! unparser's own fixtures, and asserts for each:
//!
//! - `format_source` accepts it: its built-in safety net found the same
//!   comments and the same AST (modulo spans) after formatting;
//! - the comment multiset and the AST fingerprint agree with the input
//!   (checked again, independently of `format_source`'s own gate, so that
//!   weakening the gate cannot make this test pass vacuously);
//! - formatting is idempotent.
//!
//! The walk, the pinned skips and the report live in
//! `format_round_trip_guards`, which also checks them in the fast tier
//! (BT-5726): only the parity-case DSL files and the pinned negative
//! fixtures may be skipped, a stale pin fails, and a missing or empty
//! corpus directory fails. A failure lists the skipped files and why.

use super::super::format_source;
use super::format_round_trip_guards::{NEGATIVE_FIXTURES, corpus_sources, round_trip_report};

#[test]
fn format_source_round_trips_every_corpus_file() {
    let sources = corpus_sources();
    let report = round_trip_report(&sources, format_source, NEGATIVE_FIXTURES);
    assert!(
        report.failures.is_empty(),
        "{} of {} corpus files do not round-trip through `format_source` ({} problems):\n{}\n\n\
         skipped for parse errors:\n{}",
        report.failing_files(),
        sources.len(),
        report.failures.len(),
        report.problems().join("\n"),
        report.skipped.join("\n")
    );
    assert!(report.formatted > 0, "no corpus file was formatted");
}
