// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `unparse` tests, split by feature (mirroring the `type_checker/tests/`
//! layout).
//!
//! Shared fixtures live in `common`. Each feature module is kept well under
//! the ~2000-line guideline in `rust-guidelines.md` § Testing so parallel PRs
//! adding tests rarely conflict on the same region.

mod common;

mod binary_construction_round_trip;
mod canonical_source;
mod corpus_conformance_tests;
mod declaration_order_and_blank_lines;
mod escape_corpus_conformance;
mod expect_placement;
mod format_comment_positions;
mod format_round_trip_corpus;
mod format_round_trip_guards;
mod format_source_and_comments;
mod format_source_fidelity;
mod keyword_and_protocol_round_trip;
mod line_break_property_tests;
mod method_save_comments;
mod next_layout_blocks;
mod next_layout_collections;
mod next_layout_comments;
mod next_layout_doc_reflow;
mod next_layout_fits;
mod next_layout_keyword_sends;
mod next_layout_match_and_types;
mod next_layout_method_headers;
mod pipeline_round_trip;
mod property_tests;
mod protocol_signature_wrap;
mod reindent_and_literal_display;
mod round_trip_and_idempotency;
mod rule_concat_fill;
mod rule_fill_collections;
mod rule_joined_body;
mod rule_keyword_firstline;
mod rule_keyword_together;
mod rule_match_arm;
mod rule_one_statement_block;
mod rule_paren_close;
mod rule_run_of_sends;
mod rule_wrapped_signature;
mod statement_layouts;
mod statements_and_class_formatting;
mod traits_round_trip;
