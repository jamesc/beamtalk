// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Auto-generated compiler snapshot tests.
//!
//! Test cases are discovered from the `cases/` directory.
//! Each subdirectory with a `main.bt` file becomes a test.
//!
//! Each test case generates:
//! - parser check - a span-free parse -> unparse -> re-parse round trip for
//!   error-free cases; `{case}_parser_diagnostics` (compact) for cases with
//!   parse errors; `{case}_parser` (full AST dump) only for the cases in
//!   `PARSER_DUMP_CASES`, which exercise error recovery
//! - `{case}_semantic` - Semantic error diagnostics
//! - codegen - targeted assertions on the Core Erlang function or clause the
//!   case exists to pin (`targeted.rs`), with a snapshot of just those methods
//!   where the exact text is the point. There is no whole-file Core Erlang
//!   snapshot (BT-6050); `just core-diff` is the whole-output regression check
//!
//! There is deliberately no lexer snapshot: the lexer is covered by unit and
//! property tests in `beamtalk-core`.
//!
//! Additionally, a compilation test verifies the generated Core Erlang
//! compiles successfully with `erlc +from_core` (skipped if erlc unavailable).

use beamtalk_codegen::core_erlang::{CodegenOptions, generate_module};
use beamtalk_core::semantic_analysis;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use camino::Utf8PathBuf;
use std::fmt::Write as _;
use std::fs;

#[path = "compiler_tests/targeted.rs"]
mod targeted;

/// Helper function to read test case source files
fn read_test_case(case_name: &str) -> String {
    let manifest_dir = env!("CARGO_MANIFEST_DIR");
    let path = Utf8PathBuf::from(manifest_dir)
        .join("cases")
        .join(case_name)
        .join("main.bt");
    fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("Failed to read test case '{case_name}' at {path}: {e}"))
}

/// Sibling `.bt` files in a case directory (everything except `main.bt`),
/// as `(file name, source)` pairs sorted by name.
///
/// ADR 0127 requires a protocol and the class that `uses:` it to live in
/// *separate* files, so a trait case is a directory with `main.bt` (the user)
/// plus one sibling file per provision-bearing protocol. Those siblings are
/// the cross-file protocol carrier — exactly what the CLI build hands to
/// `analyse_full` as `pre_loaded_protocol_defs` — so the case exercises the
/// legal cross-file path end to end. Empty for every ordinary single-file
/// case.
fn read_sibling_sources(case_name: &str) -> Vec<(String, String)> {
    let dir = Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("cases")
        .join(case_name);
    let mut siblings: Vec<(String, String)> = fs::read_dir(&dir)
        .unwrap_or_else(|e| panic!("Failed to read case dir {dir}: {e}"))
        .filter_map(Result::ok)
        .filter_map(|entry| {
            let name = entry.file_name().to_string_lossy().into_owned();
            if name == "main.bt" || !name.to_ascii_lowercase().ends_with(".bt") {
                return None;
            }
            let text = fs::read_to_string(entry.path())
                .unwrap_or_else(|e| panic!("Failed to read {name}: {e}"));
            Some((name, text))
        })
        .collect();
    siblings.sort();
    siblings
}

/// Parses each sibling file and returns the provision-bearing protocol ASTs
/// plus their source identity (file name + text), as the CLI's Pass 1 does.
fn sibling_protocols(
    siblings: &[(String, String)],
) -> (
    Vec<beamtalk_core::ast::ProtocolDefinition>,
    semantic_analysis::ProtocolSourceMap,
) {
    let mut defs = Vec::new();
    let mut sources = semantic_analysis::ProtocolSourceMap::new();
    for (name, text) in siblings {
        let (module, _) = parse(lex_with_eof(text));
        for protocol in module
            .protocols
            .into_iter()
            .filter(|p| !p.provided_methods.is_empty())
        {
            sources.insert(
                protocol.name.name.clone(),
                semantic_analysis::ProtocolSource {
                    path: Some(name.as_str().into()),
                    text: text.as_str().into(),
                    package: None,
                },
            );
            defs.push(protocol);
        }
    }
    (defs, sources)
}

/// Cases whose parser test pins the full `{:#?}` AST dump plus diagnostics.
///
/// Reserved for cases that exercise error recovery or parser diagnostics,
/// where the (partial) AST shape is the thing under test. Every other case
/// gets the span-free round-trip check in [`test_parser_check`], so adding an
/// AST field does not rewrite dozens of snapshots.
const PARSER_DUMP_CASES: &[&str] = &[
    "boundary_deeply_nested",
    "boundary_mixed_errors",
    "boundary_unicode_identifiers",
    "character_literals",
    "control_flow_mutations",
    "control_flow_mutations_errors",
    "error_recovery_invalid_syntax",
    "error_recovery_malformed_message",
    "future_pattern_matching",
    "set_theoretic_operators",
];

/// Cases whose source is rejected by analysis and that codegen refuses too: the
/// codegen test pins the refusal instead of the Core Erlang, and there is no
/// `erlc` run. (The `legacy_block_*` cases left this list in BT-6023: a legacy
/// top-level block lowers in cell mode, so codegen now generates Core for them
/// and `erlc` compiles it; their `_semantic` snapshots still pin the analysis
/// rejection.)
const CODEGEN_REJECTED_CASES: &[&str] = &[
    "class_side_self_field_removed",
    "error_recovery_broken_block",
];

/// Parser check for a given test case.
///
/// * Allowlisted cases ([`PARSER_DUMP_CASES`]): full AST dump + diagnostics.
/// * Other cases with parse errors: a compact `severity span: message`
///   diagnostics snapshot (no AST).
/// * Error-free cases: parse, unparse, re-parse and unparse again, asserting
///   the re-parse is error-free and the unparse is a fixed point.
fn test_parser_check(case_name: &str) {
    let source = read_test_case(case_name);
    let (module, diagnostics) = parse(lex_with_eof(&source));

    if PARSER_DUMP_CASES.contains(&case_name) {
        let mut output = format!("AST:\n{module:#?}\n");
        if !diagnostics.is_empty() {
            output.push_str("\nDiagnostics:\n");
            for diag in &diagnostics {
                writeln!(output, "{diag:?}").expect("write to String");
            }
        }
        insta::assert_snapshot!(format!("{case_name}_parser"), output);
        return;
    }

    let has_errors = diagnostics
        .iter()
        .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error);
    if has_errors {
        let output = diagnostics
            .iter()
            .map(|d| {
                format!(
                    "{:?} {}..{}: {}",
                    d.severity,
                    d.span.start(),
                    d.span.end(),
                    d.message
                )
            })
            .collect::<Vec<_>>()
            .join("\n");
        insta::assert_snapshot!(format!("{case_name}_parser_diagnostics"), output);
        return;
    }

    let pass1 = beamtalk_core::unparse::unparse_module(&module);
    let (module2, diagnostics2) = parse(lex_with_eof(&pass1));
    let errors2: Vec<_> = diagnostics2
        .iter()
        .filter(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        .collect();
    assert!(
        errors2.is_empty(),
        "unparsed output of '{case_name}' fails to re-parse: {errors2:?}\n\n{pass1}"
    );
    let pass2 = beamtalk_core::unparse::unparse_module(&module2);
    // Compared verbatim, comments included.
    assert_eq!(
        pass1, pass2,
        "unparse is not a fixed point for '{case_name}':\n--- pass 1\n{pass1}\n--- pass 2\n{pass2}"
    );
}

/// Test the Core Erlang codegen output for a given test case
fn test_codegen_snapshot(case_name: &str) {
    if CODEGEN_REJECTED_CASES.contains(&case_name) {
        let refusal = generated_cases()
            .get(case_name)
            .unwrap_or_else(|| panic!("unknown test case '{case_name}'"))
            .as_ref()
            .expect_err("codegen should refuse this case");
        insta::assert_snapshot!(format!("{case_name}_codegen_refused"), refusal);
        return;
    }
    let (_module_name, core_erlang) = generate_core_erlang(case_name);
    if targeted::check(case_name, &core_erlang) {
        // Converted case (BT-6050): the whole-file snapshot must be gone, or
        // it would silently go stale (nothing reads it any more).
        let stale = Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("tests")
            .join("snapshots")
            .join(format!("compiler_tests__{case_name}_codegen.snap"));
        assert!(
            !stale.exists(),
            "'{case_name}' has targeted codegen assertions; delete the stale whole-file snapshot {stale}"
        );
        return;
    }
    panic!(
        "'{case_name}' has no targeted codegen assertions: add a check for it in \
         tests/compiler_tests/targeted.rs, or list it in `ERLC_ONLY` with the snapshot \
         that pins it. Whole-file Core Erlang snapshots are not used (BT-6050); \
         `just core-diff` is the whole-output regression check."
    );
}

/// Snapshot of exactly one function (option (b) of BT-6050), named
/// `{case}_codegen_{label}`. Lives here, not in `targeted`, so insta keeps the
/// `compiler_tests__` prefix and the shared `snapshots/` directory.
fn snapshot_function(case: &str, label: &str, function: &str) {
    insta::assert_snapshot!(format!("{case}_codegen_{label}"), function);
}

/// Core Erlang for `source` as a single-file module named after `case_name`
/// (the same options the case itself uses). For targeted checks that compare
/// two spellings of the same program.
fn generate_from_source(case_name: &str, source: &str) -> String {
    let (module, _diagnostics) = parse(lex_with_eof(source));
    let module_name = case_name.replace('-', "_");
    generate_module(&module, CodegenOptions::new(&module_name))
        .unwrap_or_else(|e| panic!("Codegen failed for '{case_name}': {e}"))
}

/// Helper function to generate Core Erlang from a test case.
///
/// Returns a tuple of (`module_name`, `core_erlang_code`).
///
/// Uses workspace mode for code generation.
fn generate_core_erlang(case_name: &str) -> (String, String) {
    generated_cases()
        .get(case_name)
        .unwrap_or_else(|| panic!("unknown test case '{case_name}'"))
        .clone()
        .unwrap_or_else(|e| panic!("{e}"))
}

/// Case name -> `(module_name, core_erlang)` or the generation failure message.
type GeneratedCases = std::collections::HashMap<String, Result<(String, String), String>>;

/// Every case's `(module_name, core_erlang)`, generated once per test run and
/// shared by the codegen snapshot and `erlc` tests. A failed generation is
/// stored as its panic message so the one test for that case reports it.
fn generated_cases() -> &'static GeneratedCases {
    static CACHE: std::sync::OnceLock<GeneratedCases> = std::sync::OnceLock::new();
    CACHE.get_or_init(|| {
        ALL_CASES
            .iter()
            .map(|case| {
                let generated = std::panic::catch_unwind(|| generate_core_erlang_uncached(case))
                    .map_err(|p| {
                        p.downcast_ref::<String>()
                            .cloned()
                            .or_else(|| p.downcast_ref::<&str>().map(ToString::to_string))
                            .unwrap_or_else(|| format!("Codegen panicked for '{case}'"))
                    });
                ((*case).to_string(), generated)
            })
            .collect()
    })
}

fn generate_core_erlang_uncached(case_name: &str) -> (String, String) {
    let source = read_test_case(case_name);
    let tokens = lex_with_eof(&source);
    let (module, _diagnostics) = parse(tokens);

    // Generate Core Erlang with a module name derived from the test case
    let module_name = case_name.replace('-', "_");
    let options = CodegenOptions::new(&module_name);

    let siblings = read_sibling_sources(case_name);
    if siblings.is_empty() {
        let core_erlang = generate_module(&module, options)
            .unwrap_or_else(|e| panic!("Codegen failed for '{case_name}': {e}"));
        return (module_name, core_erlang);
    }

    // Cross-file trait case: the CLI build pipeline —
    // `analyse_full` (with the sibling protocols) -> `lower_analysed_module_for_codegen`
    // -> `generate_analysed_module(..)`.
    let (protocol_defs, protocol_sources) = sibling_protocols(&siblings);
    let package = semantic_analysis::PackageContext::new().with_protocol_defs(protocol_defs);
    let mut analysis = semantic_analysis::analyse_full(
        &module,
        semantic_analysis::AnalysisContext::default().with_package(&package),
    );
    semantic_analysis::lower_analysed_module_for_codegen(&mut analysis);
    let core_erlang = beamtalk_codegen::core_erlang::generate_analysed_module(
        analysis,
        options
            .with_source(&source)
            .with_source_path_opt(Some("main.bt"))
            .with_protocol_sources(protocol_sources),
    )
    .unwrap_or_else(|e| panic!("Codegen failed for '{case_name}': {e}"));

    (module_name, core_erlang)
}

/// Per-case `erlc` verdict. All cases' Core Erlang is compiled once per run
/// with `erlc_batched` (batches of 32) instead of one `erlc` spawn per case;
/// `Err` carries the combined output of every failing batch.
fn batched_erlc_verdict() -> &'static Result<(), String> {
    static VERDICT: std::sync::OnceLock<Result<(), String>> = std::sync::OnceLock::new();
    VERDICT.get_or_init(|| {
        let modules: Vec<(String, String)> = ALL_CASES
            .iter()
            .filter_map(|case| generated_cases().get(*case)?.as_ref().ok().cloned())
            .collect();
        let dir = tempfile::TempDir::new().expect("Failed to create temp dir");
        beamtalk_core::test_helpers::test_support::erlc_batched(dir.path(), &modules)
    })
}

/// Test that the generated Core Erlang compiles successfully with erlc.
///
/// Skipped if `erlc` is not on the PATH, unless `CI` or `BEAMTALK_REQUIRE_ERLANG`
/// is set, in which case a missing `erlc` fails the test.
/// `erlc` runs once for the whole corpus (see [`batched_erlc_verdict`]); each
/// case's test only recompiles its own module when that batch run failed.
fn test_codegen_compiles(case_name: &str) {
    // Skips locally when `erlc` is missing; fails under `CI` or
    // `BEAMTALK_REQUIRE_ERLANG` (BT-5034).
    if !beamtalk_core::test_helpers::test_support::erlc_available() {
        return;
    }

    if CODEGEN_REJECTED_CASES.contains(&case_name) {
        return;
    }
    let (module_name, core_erlang) = generate_core_erlang(case_name);

    // The batch is only the fast path: `erlc` stops at the first failing file
    // of a batch, and its output cannot be attributed reliably by substring.
    // So when the batch failed, recompile this case alone: every failing case
    // then reports its own diagnostics, and a passing case stays green.
    if batched_erlc_verdict().is_err() {
        let result = beamtalk_core::test_helpers::test_support::erlc_batched_in_temp_dir(
            "package_compiler_case",
            &[(module_name, core_erlang.clone())],
        );
        assert!(
            result.is_ok(),
            "erlc compilation failed for '{}':\n{}\n\nGenerated Core Erlang:\n{}",
            case_name,
            result.unwrap_err(),
            core_erlang
        );
    }
}

/// Shared helper for semantic analysis diagnostic snapshots.
///
/// Runs the full semantic analysis pipeline, filters diagnostics by `severity`,
/// and captures the result in a snapshot named `{case_name}_{snapshot_suffix}`.
fn test_diagnostics_snapshot(
    case_name: &str,
    severity: beamtalk_core::source_analysis::Severity,
    heading: &str,
    none_text: &str,
    snapshot_suffix: &str,
) {
    let source = read_test_case(case_name);
    let tokens = lex_with_eof(&source);
    let (module, _parser_diagnostics) = parse(tokens);

    // Cross-file trait cases analyse `main.bt` against its sibling protocol
    // files (see `read_sibling_sources`); every other case is single-file.
    let siblings = read_sibling_sources(case_name);
    let result = if siblings.is_empty() {
        semantic_analysis::analyse(&module)
    } else {
        let package = semantic_analysis::PackageContext::new()
            .with_protocol_defs(sibling_protocols(&siblings).0);
        semantic_analysis::analyse_full(
            &module,
            semantic_analysis::AnalysisContext::default().with_package(&package),
        )
    };

    let diagnostics: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.severity == severity)
        .collect();

    let snapshot_name = format!("{case_name}_{snapshot_suffix}");
    if diagnostics.is_empty() {
        // Clean cases assert inline instead of snapshotting `none_text`: a
        // snapshot exists only for cases that have diagnostics. A leftover
        // snapshot means the case used to report diagnostics and now silently
        // reports none, so fail loudly rather than let it go stale.
        let stale = Utf8PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("tests")
            .join("snapshots")
            .join(format!("compiler_tests__{snapshot_name}.snap"));
        assert!(
            !stale.exists(),
            "{none_text} for '{case_name}', but a stale snapshot exists at {stale}; \
             delete it (the clean result is asserted inline)"
        );
        return;
    }

    let mut output = format!("{} ({}):\n", heading, diagnostics.len());
    for diag in &diagnostics {
        writeln!(output, "  - {}", diag.message).expect("write to String");
    }
    insta::assert_snapshot!(snapshot_name, output);
}

/// Test semantic analysis error diagnostics for a given test case.
///
/// Runs the full semantic analysis pipeline (class hierarchy, name resolution,
/// type checking, block analysis) and captures error diagnostics in a snapshot.
fn test_semantic_snapshot(case_name: &str) {
    test_diagnostics_snapshot(
        case_name,
        beamtalk_core::source_analysis::Severity::Error,
        "Semantic errors",
        "No semantic errors",
        "semantic",
    );
}

/// Test semantic analysis warnings for a given test case.
///
/// Runs the full semantic analysis pipeline and captures WARNING-level
/// diagnostics in a snapshot. Used to verify that typed class annotation
/// warnings are properly emitted.
fn test_warnings_snapshot(case_name: &str) {
    test_diagnostics_snapshot(
        case_name,
        beamtalk_core::source_analysis::Severity::Warning,
        "Warnings",
        "No warnings",
        "warnings",
    );
}

// Test cases will be generated here by build.rs
include!(concat!(env!("OUT_DIR"), "/generated_tests.rs"));

/// BT-490 / ADR 0019 Phase 3: Workspace bindings compile as normal class references.
/// Transcript, Beamtalk, Workspace are no longer special-cased — they go through
/// standard class dispatch (`class_send`) like any other class.
/// BT-6138: bare `=` is not a Beamtalk operator, so `isEqual := $A = $A` in the
/// `character_literals` case is `isEqual := $A` plus one stray-`=` parse error
/// (and nothing else). Equality is `=:=`/`==`; see the language features doc.
#[test]
fn test_character_literals_bare_equals_is_a_parse_error() {
    let source = read_test_case("character_literals");
    let (_module, diagnostics) = parse(lex_with_eof(&source));
    let messages: Vec<String> = diagnostics.iter().map(|d| d.message.to_string()).collect();
    assert_eq!(
        messages,
        vec!["Unexpected token: expected expression, found =".to_string()],
        "only the bare `=` in `isEqual := $A = $A` is a parse error"
    );
    let error_line = source
        .lines()
        .position(|l| l.starts_with("isEqual := $A = $A"))
        .expect("case keeps the malformed line");
    let start = diagnostics[0].span.start() as usize;
    let line_of_error = source[..start].matches('\n').count();
    assert_eq!(
        line_of_error, error_line,
        "the error is on the `isEqual` line"
    );
}

#[test]
fn test_workspace_binding_compiles_as_normal_class() {
    let source = "Actor subclass: Greeter\n  greet => Transcript show: \"Hello\"";
    let tokens = lex_with_eof(source);
    let (module, _) = parse(tokens);

    // Both batch and workspace mode should succeed — no special treatment
    let batch_result = generate_module(&module, CodegenOptions::new("test_batch"));
    assert!(
        batch_result.is_ok(),
        "Transcript should compile in batch mode: {:?}",
        batch_result.err()
    );

    let ws_result = generate_module(&module, CodegenOptions::new("test_ws"));
    assert!(
        ws_result.is_ok(),
        "Transcript should compile in workspace mode: {:?}",
        ws_result.err()
    );

    // `Transcript` is a sealed, stateless class-side facade (ADR 0129), so the
    // send is direct-called rather than routed through `class_send`.
    let batch_code = batch_result.unwrap();
    assert!(
        batch_code.contains("Transcript"),
        "Batch mode should reference the Transcript class, got:\n{batch_code}"
    );
    assert_eq!(
        non_static_call_key_persistent_term_reads(&batch_code),
        0,
        "Should NOT generate a persistent_term binding lookup, got:\n{batch_code}"
    );

    // ADR 0019 Phase 4: Actor methods in workspace mode use class_send only,
    // no persistent_term fallback (removed in BT-491).
    let ws_code = ws_result.unwrap();
    assert!(
        ws_code.contains("Transcript"),
        "Workspace mode should reference the Transcript class, got:\n{ws_code}"
    );
    assert_eq!(
        non_static_call_key_persistent_term_reads(&ws_code),
        0,
        "Workspace mode should NOT use a persistent_term binding (ADR 0019 Phase 4), got:\n{ws_code}"
    );
}

/// `persistent_term` reads in `code` other than guarded static class sends'
/// static call keys (BT-4316): each of those reads is paired with exactly one
/// miss-path `static_call_target` call, so any surplus read is something else
/// (such as the BT-491 workspace-binding lookup).
fn non_static_call_key_persistent_term_reads(code: &str) -> usize {
    let reads = code.matches("call 'persistent_term':").count();
    let static_keys = code
        .matches("call 'beamtalk_class_shadow_flags':'static_call_target'(")
        .count();
    reads.saturating_sub(static_keys)
}

/// BT-941: Smoke test — typed class annotation warnings are emitted correctly.
///
/// A `typed` class with missing annotations should surface type checker
/// warnings. This verifies the warning pipeline works end-to-end.
#[test]
fn test_typed_class_warnings_warnings() {
    test_warnings_snapshot("typed_class_warnings");
}

/// BT-2746 / ADR 0102 §4: the advisory, non-exhaustive `match:` warning over
/// a closed singleton union is pinned end-to-end through the compiler
/// pipeline here — `BUnit` cannot observe compiler warnings (BT-2745's
/// finding), so this is the one place the warning-*appearing* case (as
/// opposed to the silence cases, pinned in
/// `stdlib/test/singleton_match_exhaustiveness_test.bt` and
/// `stdlib/test/set_theoretic_operators_e2e_test.bt`) is verified.
#[test]
fn test_set_theoretic_operators_warnings() {
    test_warnings_snapshot("set_theoretic_operators");
}
