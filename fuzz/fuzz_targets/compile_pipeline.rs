// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Fuzz target for the full compile pipeline: lex → parse → analyse → codegen.
//!
//! `parse_arbitrary` (the other fuzz target) stops at the parser. This target
//! pushes arbitrary input all the way through semantic analysis and Core
//! Erlang code generation — the deeper failures live here: inputs that parse
//! and analyse cleanly, then generate invalid or panicking codegen (BT-3124).
//!
//! # Success Criteria
//!
//! The pipeline passes fuzzing if:
//! - No stage panics on any input (including replacement characters from
//!   invalid UTF-8)
//! - Whenever `generate_analysed_module` returns `Ok`, the output is structurally
//!   valid Core Erlang — the same checks
//!   `core_erlang_validity_tests.rs`'s proptest suite runs, shared via
//!   `beamtalk_core::test_helpers::test_support` so the two never drift.
//!
//! We do not assert anything about `analyse`'s or `generate_module`'s
//! diagnostics/errors: arbitrary byte soup is expected to fail analysis or
//! codegen far more often than it succeeds. Only a panic, or a structurally
//! broken `Ok` output, counts as a fuzzing failure. Codegen only runs when
//! analysis reported no errors, as in the real pipeline.
//!
//! # Corpus Seeding
//!
//! Seeded live from `stdlib/test/*.bt` and `tests/repl-protocol/cases/*.btscript`
//! (richer, more semantically valid programs than `parse_arbitrary`'s corpus
//! needs, since this target's interesting mutations start from code that gets
//! *past* the parser) -- passed as extra `cargo fuzz run` corpus directories
//! (see the `Justfile`'s `fuzz`/`fuzz-corpus-lint` recipes and
//! `.github/workflows/fuzz.yml`), not copied into the repo.
//! `fuzz/corpus/compile_pipeline/` itself is gitignored and holds only
//! fuzzer-discovered growth.

#![no_main]

use beamtalk_codegen::core_erlang::{CodegenOptions, generate_analysed_module};
use beamtalk_core::semantic_analysis::analyse;
use beamtalk_core::source_analysis::{Severity, lex_with_eof, parse};
use beamtalk_core::test_helpers::test_support::core_erlang_structural_issues;
use libfuzzer_sys::fuzz_target;

fuzz_target!(|data: &[u8]| {
    // Convert to UTF-8 using lossy conversion so invalid bytes become U+FFFD
    // replacement characters rather than being skipped entirely.
    let source = String::from_utf8_lossy(data);

    let tokens = lex_with_eof(&source);
    let (module, parse_diagnostics) = parse(tokens);

    // Success = no panic. We don't care whether analysis finds errors — most
    // fuzzer-mutated input will fail semantic checks, and that's fine. Analysis
    // runs on parser-recovered ASTs too: the language service analyses them on
    // every keystroke, so a panic there is a real finding.
    let mut analysis = analyse(&module);

    // The real compile pipeline never runs codegen on a module whose parse or
    // analysis diagnostics include an error (`compute_diagnostics` folds the
    // parse diagnostics in), and codegen's `ThreadedIr` verifier
    // `debug_assert!`s (by design) on shapes those errors reject up front
    // (e.g. the ADR 0131 Phase 0 allow-set errors, or the AST recovered from an
    // unclosed block — nightly run 249, BT-3847). Fuzzing codegen past them only
    // finds unreachable panics (nightly runs 244-247), so stop here.
    if parse_diagnostics
        .iter()
        .chain(analysis.diagnostics.iter())
        .any(|d| d.severity == Severity::Error)
    {
        return;
    }

    let options = CodegenOptions::new("fuzz_compile_pipeline");
    beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysis);

    // Success = no panic. When codegen succeeds, the output must be
    // structurally valid Core Erlang — the same bar the proptest suite holds
    // codegen to, via the shared checker.
    if let Ok(output) = generate_analysed_module(analysis, options) {
        let issues = core_erlang_structural_issues(&output);
        assert!(
            issues.is_empty(),
            "generate_module produced structurally invalid Core Erlang for input {:?}:\n{}",
            source,
            issues.join("\n"),
        );
    }
});
