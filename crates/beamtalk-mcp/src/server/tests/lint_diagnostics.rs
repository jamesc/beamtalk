// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lint and diagnostic-summary tests: near-miss dividers, module-name mismatches, stub-file suppression, native-declaration locations, and the shared FFI/native-type-registry fixtures they exercise.

use super::*;
use beamtalk_package::unsaved_sources::UnsavedSources;
use camino::Utf8PathBuf;

/// The FFI type registry MCP `lint` analyses the package at `dir` against.
fn lint_registry(
    dir: &std::path::Path,
) -> Option<beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry> {
    beamtalk_package::ffi_type_registry::lint_type_registry(
        Some(camino::Utf8Path::from_path(dir).expect("UTF-8 temp dir")),
        &[],
        &[],
    )
    .registry
}

// --- run_lint_structured ---

#[test]
fn run_lint_structured_nonexistent_path() {
    let result = run_lint_structured(
        "/nonexistent/path/that/does/not/exist",
        &UnsavedSources::default(),
    );
    assert_eq!(result.total, 1);
    assert!(result.errors.len() == 1);
    assert!(result.warnings.is_empty());
    assert!(result.errors[0].message.contains("does not exist"));
}

#[test]
fn run_lint_structured_non_bt_file() {
    // Use a temp file so the test is portable across platforms.
    let temp = tempfile::TempDir::new().unwrap();
    let path = Utf8PathBuf::from_path_buf(temp.path().join("non_bt.txt"))
        .expect("temp dir should be UTF-8");
    std::fs::write(path.as_std_path(), "not beamtalk").unwrap();
    let result = run_lint_structured(path.as_str(), &UnsavedSources::default());
    assert_eq!(result.total, 1);
    assert!(result.errors.len() == 1);
    // The CLI's message, from the shared `collect_lint_files` (BT-4585).
    assert!(
        result.errors[0]
            .message
            .contains("is not a .bt or .erl source file"),
        "{result:?}"
    );
}

/// MCP `lint` checks native `.erl` files the way `beamtalk lint` does
/// (BT-4585): a directory target picks up the package's `native/` files,
/// and each finding counts toward `lint_failures`.
#[test]
fn run_lint_structured_lints_native_erl_files() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(dir.join("src").join("ok.bt"), "Object subclass: Ok\n").unwrap();
    std::fs::create_dir_all(dir.join("native")).unwrap();
    // No `-moduledoc`: one Erlang lint finding.
    std::fs::write(
        dir.join("native").join("app_ffi.erl"),
        "-module(app_ffi).\n-export([]).\n",
    )
    .unwrap();

    let result = run_lint_structured(dir.to_str().unwrap(), &UnsavedSources::default());
    assert!(
        result
            .warnings
            .iter()
            .any(|d| d.file.ends_with("app_ffi.erl") && d.message.contains("moduledoc")),
        "the .erl file's missing -moduledoc should be reported: {result:?}"
    );
    assert!(result.lint_failures >= 1, "{result:?}");
    assert!(result.fails(true), "{result:?}");
}

#[test]
fn run_lint_structured_includes_dnu_diagnostics() {
    // MCP lint must include DNU diagnostics from semantic analysis,
    // matching CLI `beamtalk lint` behavior.
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("dnu_test.bt");
    std::fs::write(
        &file,
        r#"Object subclass: DnuTest

  class demo =>
    s := "hello"
    val := s sqrt
    val
"#,
    )
    .unwrap();
    let result = run_lint_structured(file.to_str().unwrap(), &UnsavedSources::default());
    let has_dnu = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .any(|d| d.message.contains(" has no "));
    assert!(
        has_dnu,
        "MCP lint should report DNU diagnostics from semantic analysis, got: {result:?}",
    );
}

#[test]
fn run_lint_structured_expect_type_suppresses_dnu() {
    // @expect type should suppress DNU diagnostics in MCP lint,
    // just as it does in CLI lint.
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("expect_test.bt");
    std::fs::write(
        &file,
        r#"Object subclass: ExpectTest

  class demo =>
    s := "hello"
    @expect type
    val := s sqrt
    val
"#,
    )
    .unwrap();
    let result = run_lint_structured(file.to_str().unwrap(), &UnsavedSources::default());
    let has_dnu = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .any(|d| d.message.contains(" has no "));
    assert!(
        !has_dnu,
        "@expect type should suppress DNU in MCP lint, got: {result:?}",
    );
}

// ── near-miss `// === Name ===` divider ────────────────────────────────
//
// These exercise the real `lint`/`diagnostic_summary` entry points
// (`run_lint_structured`), not
// `near_miss_divider::scan_source` directly — that's already covered by
// that module's own `scan_source_locates_the_near_miss_comment_line_precisely`
// test.

#[test]
fn run_lint_structured_near_miss_divider_span_points_at_comment_line() {
    // The shared `lint_pipeline::analyse_file` threads `source` through so the near-miss
    // check can scan the raw text directly. The AST-based
    // `NearMissDividerPass` alternative would report the wrong span here:
    // its `Comment::span` is actually `bar`'s token span (line 3), not the
    // comment's own line (line 2).
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("near_miss_test.bt");
    std::fs::write(
        &file,
        "Object subclass: Foo\n  // === Section ====\n  bar => 1\n",
    )
    .unwrap();
    let result = run_lint_structured(file.to_str().unwrap(), &UnsavedSources::default());
    let near_misses: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("section divider"))
        .collect();
    assert_eq!(
        near_misses.len(),
        1,
        "expected exactly one near-miss-divider diagnostic: {result:?}"
    );
    assert_eq!(
        near_misses[0].line,
        Some(2),
        "span should point at the comment's own line (2), not `bar`'s line (3): {result:?}"
    );
}

#[test]
fn run_lint_structured_multiple_near_miss_dividers_get_distinct_correctly_attributed_lines() {
    // Two near-misses in one file must not get their lines mixed up.
    let temp = tempfile::TempDir::new().unwrap();
    let file = temp.path().join("multi_near_miss_test.bt");
    std::fs::write(
        &file,
        "Object subclass: Foo\n  // === First ====\n  bar => 1\n\n  // == Second ==\n  baz => 2\n",
    )
    .unwrap();
    let result = run_lint_structured(file.to_str().unwrap(), &UnsavedSources::default());
    let mut lines: Vec<u32> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("section divider"))
        .filter_map(|d| d.line)
        .collect();
    lines.sort_unstable();
    assert_eq!(
        lines,
        vec![2, 5],
        "each near-miss should be attributed to its own comment line, not the other's: {result:?}"
    );
}

/// ADR 0127 §10a / BT-3591: `lint_pipeline::analyse_file`'s `pre_loaded_protocol_defs`
/// argument must actually reach
/// `PackageContext::with_protocol_defs`, so a dependency-sourced
/// trait (a provision-bearing protocol) can flatten into a `uses:` class
/// during MCP `lint`/`diagnostic_summary` instead of reporting "unknown
/// protocol". `trait_expansion`'s "unknown protocol"/"no source available"
/// diagnostics carry no `DiagnosticCategory` (unlike
/// `check_native_declaration_location`'s, see the test below), so — like
/// `analysis_is_stub_file_suppresses_native_declaration_location_error`
/// above — this asserts on `analyse_full`'s pre-filter diagnostics directly
/// rather than `lint_pipeline::analyse_file`'s own `category.is_some()`-filtered
/// return, which would otherwise silently drop them either way.
#[test]
fn analysis_pre_loaded_protocol_defs_flattens_cross_package_uses() {
    let protocol_source = "Protocol define: Ranked\n  \
        < other :: Self -> Boolean\n\n  \
        max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]\n";
    let (protocol_module, protocol_parse_diags) = parse(lex_with_eof(protocol_source));
    assert!(protocol_parse_diags.is_empty());
    let protocol_defs = protocol_module.protocols;
    assert_eq!(protocol_defs.len(), 1);

    let source = "Value subclass: Version\n  \
        uses: Ranked\n  \
        field: major :: Integer = 0\n\n  \
        < other :: Version -> Boolean => self.major < other major\n";
    let tokens = lex_with_eof(source);
    let (module, _parse_diags) = parse(tokens);

    let has_unknown_protocol = |defs: Vec<beamtalk_core::ast::ProtocolDefinition>| {
        let package =
            beamtalk_core::semantic_analysis::PackageContext::new().with_protocol_defs(defs);
        let analysis_ctx =
            beamtalk_core::semantic_analysis::AnalysisContext::default().with_package(&package);
        let result = beamtalk_core::semantic_analysis::analyse_full(&module, analysis_ctx);
        result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("unknown protocol"))
    };

    assert!(
        !has_unknown_protocol(protocol_defs),
        "expected the dependency-sourced trait to resolve with pre_loaded_protocol_defs seeded"
    );
    assert!(
        has_unknown_protocol(Vec::new()),
        "expected the negative control (no pre_loaded_protocol_defs) to report \
         `uses: Ranked` as unresolvable"
    );
}

/// Analogous to
/// `beamtalk_language_service::project_index::tests::is_stub_file_true_for_file_under_a_root_stubs_dir`:
/// `lint_pipeline::analyse_file`'s `is_stub_file` argument must actually reach
/// `AnalysisContext::is_stub_file` — verified here by calling it directly
/// with `is_stub_file: false` on a module containing a `declare
/// native:` block and confirming `check_native_declaration_location`
/// still runs (would reject it if this test's own module lived in
/// `src/`), then with `is_stub_file: true` (what a real `stubs/` call
/// site derives) and confirming it no longer would.
///
/// This test asserts on `analyse_full`'s
/// pre-filter diagnostics — built with the identical `AnalysisContext`
/// construction `lint_pipeline::analyse_file` uses — rather than
/// `lint_pipeline::analyse_file`'s own return value, because
/// `check_native_declaration_location`'s diagnostic also needs a
/// `DiagnosticCategory` to survive `lint_pipeline::analyse_file`'s
/// `category.is_some()` filter; asserting on the pre-filter diagnostics
/// isolates the `is_stub_file` wiring from that unrelated filter, so this
/// test actually exercises it instead of vacuously passing either way. The
/// CLI's `declare_native_outside_stubs_is_reported` covers the
/// *returned*-diagnostics (post-filter, with category) case.
#[test]
fn analysis_is_stub_file_suppresses_native_declaration_location_error() {
    let source = "declare native: lists\n";
    let tokens = lex_with_eof(source);
    let (module, _parse_diags) = parse(tokens);

    let has_location_error = |is_stub_file: bool| {
        let analysis_ctx = beamtalk_core::semantic_analysis::AnalysisContext::default()
            .with_is_stub_file(is_stub_file);
        let result = beamtalk_core::semantic_analysis::analyse_full(&module, analysis_ctx);
        result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("only valid in stubs/ directory"))
    };

    assert!(
        has_location_error(false),
        "declare native: outside stubs/ should still be rejected"
    );
    assert!(
        !has_location_error(true),
        "declare native: inside stubs/ should not be rejected"
    );
}

/// End-to-end (MCP-level): opening a legitimate `stubs/lists.bt` via the
/// MCP `lint` tool must not report a false "only valid in stubs/
/// directory" error. The earlier `analysis_is_stub_file_...`
/// test asserts the `is_stub_file` wiring actually
/// discriminates stub vs. non-stub at the `AnalysisContext` level (the
/// only level that can observe it, per that test's doc on the
/// category-filter gap); this one pins the MCP-surface behaviour.
#[test]
fn run_lint_structured_stub_file_declare_native_no_location_error() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"stub-test\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    let stubs_dir = dir.join("stubs");
    std::fs::create_dir_all(&stubs_dir).unwrap();
    let stub_file = stubs_dir.join("lists.bt");
    std::fs::write(&stub_file, "declare native: lists\n").unwrap();

    let stub_result = run_lint_structured(stub_file.to_str().unwrap(), &UnsavedSources::default());
    let stub_location_errors: Vec<_> = stub_result
        .errors
        .iter()
        .filter(|d| d.message.contains("only valid in stubs/ directory"))
        .collect();
    assert!(
        stub_location_errors.is_empty(),
        "a legitimate stubs/lists.bt should not report a native-declaration \
             location error via MCP lint, got: {stub_result:?}"
    );
}

/// `lint_type_registry` (the registry MCP `lint` builds) extracts live from OTP `.beam`
/// files for a manifest-backed project with no prior `beamtalk build` —
/// analogous to `commands::lint`'s
/// `lint_extracts_type_specs_live_on_cold_cache_bt_2851` in the CLI
/// binary.
#[test]
fn lint_type_registry_extracts_live_on_cold_cache() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    // No `_build/` directory exists yet — the cold-cache case.
    assert!(!dir.join("_build").exists());

    let Some(registry) = lint_registry(dir) else {
        // OTP `.beam` discovery is environment-dependent (e.g. a sandbox
        // with no OTP install on disk); skip rather than false-fail.
        beamtalk_core::test_helpers::test_support::skip_or_fail("OTP .beam files");
        return;
    };
    assert!(
        registry.lookup("lists", "reverse", 1).is_some(),
        "live extraction with no prior build must still find lists:reverse/1"
    );
    // The extractor writes the same cache a `beamtalk build`/`beamtalk
    // lint` run would, so a subsequent call reads it back instead of
    // re-extracting.
    assert!(dir.join("_build").join("type_cache").exists());
}

/// MCP `lint` must see the same FFI argument-type registry
/// `beamtalk lint`/`beamtalk build` do, so a well-specced `(Erlang m) f:`
/// call does not fall back to `Dynamic(UntypedFfi)` and trip the
/// "Dynamic in typed class" warning — mirrors
/// `commands::lint`'s `ffi_call_with_registry_does_not_warn_dynamic_in_typed_class`.
/// Without a live registry, `lint_pipeline::analyse_file` analyses with `None`,
/// so this warning fires unconditionally regardless of whether the
/// runtime's `.beam` files carry a real `-spec`.
#[test]
fn run_lint_structured_ffi_call_does_not_warn_dynamic_in_typed_class() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    let file = dir.join("src").join("ffi_test.bt");
    std::fs::write(
            &file,
            "sealed typed Value subclass: FfiTest\n\n  check -> Dynamic =>\n    Erlang lists reverse: (1 to: 3) asArray\n",
        )
        .unwrap();

    if lint_registry(dir).is_none() {
        beamtalk_core::test_helpers::test_support::skip_or_fail("OTP .beam files");
        return;
    }

    let result = run_lint_structured(file.to_str().unwrap(), &UnsavedSources::default());
    let untyped_ffi: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("untyped FFI"))
        .collect();
    assert!(
        untyped_ffi.is_empty(),
        "with a live registry, MCP lint must not warn untyped FFI; got: {untyped_ffi:?}"
    );
}

/// MCP lint must resolve cross-file classes from the full package
/// source set (src/ + test/). Without this, `@expect type` annotations that
/// suppress diagnostics referencing classes from other files in the same
/// package are falsely reported as stale.
#[test]
fn run_lint_structured_cross_file_classes() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    let src_dir = dir.join("src");
    let test_dir = dir.join("test");
    std::fs::create_dir_all(&src_dir).unwrap();
    std::fs::create_dir_all(&test_dir).unwrap();

    // Create a beamtalk.toml so find_package_root works.
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"cross-test\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    // Define an Actor in src/ — Actor subclasses are known types.
    std::fs::write(
        src_dir.join("my_actor.bt"),
        "Actor subclass: MyActor\n  run => 42\n",
    )
    .unwrap();

    // A test file that uses `@expect all` on `MyActor new` — the `new`
    // message on an Actor produces an instantiation_error diagnostic that
    // the @expect suppresses. Without cross-file class info, the @expect
    // would be reported as stale.
    std::fs::write(
        test_dir.join("my_actor_test.bt"),
        "Object subclass: MyActorTest\n\n  class run =>\n    @expect all\n    MyActor new\n",
    )
    .unwrap();

    // Lint only the test file, but cross-file resolution should still see
    // MyActor from src/.
    let test_file = test_dir.join("my_actor_test.bt");
    let result = run_lint_structured(test_file.to_str().unwrap(), &UnsavedSources::default());

    let stale = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .any(|d| d.message.contains("stale @expect"));
    assert!(
        !stale,
        "MCP lint with cross-file classes should not report @expect as stale, got: {result:?}",
    );
}

/// Write a fixture project whose `src/` declares an `internal` class in
/// one file and leaks it through a public method's signature in a
/// *sibling* file, mirroring `docs/guide-names-and-visibility.md`'s
/// TokenBuffer/Parser example (and the CLI's `cli_build.rs` regression
/// for the same fixture). Returns the fixture's `TempDir` (keep
/// it alive for the duration of the test) and the path to
/// `src/parser.bt`.
fn write_cross_file_visibility_leak_fixture() -> (tempfile::TempDir, std::path::PathBuf) {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    let src_dir = dir.join("src");
    std::fs::create_dir_all(&src_dir).unwrap();

    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    std::fs::write(
        src_dir.join("token_buffer.bt"),
        "internal Object subclass: TokenBuffer\n  data => nil\n",
    )
    .unwrap();
    let parser_file = src_dir.join("parser.bt");
    std::fs::write(
        &parser_file,
        "Object subclass: Parser\n  tokenize: input :: String -> TokenBuffer => nil\n",
    )
    .unwrap();

    (temp, parser_file)
}

/// Regression: `current_package` must be threaded into
/// `lint_pipeline::analyse_file`'s `CompilerOptions`, or `check_class_visibility`
/// (E0401/E0402) silently emits zero diagnostics for MCP `lint`, unlike
/// `beamtalk build`/`beamtalk lint`.
#[test]
fn run_lint_structured_reports_e0402_for_cross_file_internal_class_leak() {
    let (_temp, parser_file) = write_cross_file_visibility_leak_fixture();
    let result = run_lint_structured(parser_file.to_str().unwrap(), &UnsavedSources::default());

    let leaked = result.warnings.iter().chain(result.errors.iter()).any(|d| {
        d.message
            .contains("Internal class 'TokenBuffer' appears in public signature")
    });
    assert!(
        leaked,
        "MCP lint should report E0402 for the cross-file internal class leak, got: {result:?}",
    );
}

/// Same as `run_lint_structured_reports_e0402_for_cross_file_internal_class_leak`
/// but for the `diagnostic_summary` tool.
#[test]
fn compute_diagnostic_summary_reports_e0402_for_cross_file_internal_class_leak() {
    let (_temp, parser_file) = write_cross_file_visibility_leak_fixture();
    let result = compute_diagnostic_summary(parser_file.to_str().unwrap());

    let visibility_total = result["totals_by_category"]["Visibility"]["total"]
        .as_u64()
        .unwrap_or(0);
    assert!(
        visibility_total > 0,
        "diagnostic_summary should report the E0402 visibility leak, got: {result:?}",
    );
}

/// BT-3673: a package where trait `Tagged` and its user `Widget` live in
/// separate files, plus a `Caller` file with a typed call to the provided
/// `tag` and (as a non-vacuous control) to a method that does not exist.
/// Returns the temp dir (keep alive) and the path of `src/caller.bt`.
fn write_cross_file_trait_fixture() -> (tempfile::TempDir, std::path::PathBuf) {
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        src.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> String => self name\n",
    )
    .unwrap();
    std::fs::write(
        src.join("widget.bt"),
        "Object subclass: Widget\n  uses: Tagged\n  name -> String => \"w\"\n",
    )
    .unwrap();
    let caller = src.join("caller.bt");
    std::fs::write(
        &caller,
        "Object subclass: Caller\n  describe: w :: Widget -> String => w tag\n  broken: w :: Widget => w bogus\n",
    )
    .unwrap();
    (temp, caller)
}

/// BT-3673: MCP `lint` flattens a cross-file trait's provided methods into
/// the user class's `ClassInfo` as `beamtalk lint`/`build` do — no DNU for
/// `tag`, while the genuinely missing `bogus` is still reported.
#[test]
fn run_lint_structured_resolves_cross_file_trait_provided_method_bt_3673() {
    let (_temp, caller) = write_cross_file_trait_fixture();
    let result = run_lint_structured(caller.to_str().unwrap(), &UnsavedSources::default());
    let messages: Vec<&str> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .map(|d| d.message.as_str())
        .collect();
    assert!(
        messages.iter().any(|m| m.contains("has no `bogus`.")),
        "control: `bogus` must be reported as DNU, got: {messages:?}"
    );
    assert!(
        !messages.iter().any(|m| m.contains("has no `tag`.")),
        "provided method `tag` must resolve on a cross-file trait user, got: {messages:?}"
    );
}

/// BT-3673: same for the `diagnostic_summary` tool — exactly one DNU (the
/// control `bogus`), none for the provided `tag`.
#[test]
fn compute_diagnostic_summary_resolves_cross_file_trait_provided_method_bt_3673() {
    let (_temp, caller) = write_cross_file_trait_fixture();
    let result = compute_diagnostic_summary(caller.to_str().unwrap());
    assert_eq!(
        result["totals_by_category"]["Dnu"]["total"].as_u64(),
        Some(1),
        "only the control `bogus` call may be a DNU, got: {result:?}"
    );
}

/// BT-3915: a package's own requirements-only `Comparable` in a sibling file
/// shadows the stdlib's for `uses: Comparable` in MCP `lint`, as in `beamtalk
/// lint` (`package_requirements_only_protocol_shadows_the_stdlib_one_bt_3915`):
/// `Rank` gains none of the stdlib's provisions, so its own
/// `self between: ...` is a DNU, and no "unknown protocol" is reported.
#[test]
fn run_lint_structured_package_comparable_shadows_the_stdlib_one_bt_3915() {
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        src.join("comparable.bt"),
        "Protocol define: Comparable\n  < other -> Boolean\n",
    )
    .unwrap();
    let rank = src.join("Rank.bt");
    std::fs::write(
        &rank,
        "Value subclass: Rank\n  uses: Comparable\n  field: level :: Integer = 0\n\n  \
         < other :: Rank -> Boolean => self.level < other level\n\n  \
         inside -> Boolean => self between: self and: self\n",
    )
    .unwrap();

    let result = run_lint_structured(rank.to_str().unwrap(), &UnsavedSources::default());
    let messages: Vec<&str> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .map(|d| d.message.as_str())
        .collect();
    assert!(
        !messages.iter().any(|m| m.contains("unknown protocol")),
        "the package's own Comparable must resolve, got: {messages:?}"
    );
    assert!(
        messages
            .iter()
            .any(|m| m.contains("has no `between:and:`.")),
        "Rank must not gain the stdlib Comparable's provisions, got: {messages:?}"
    );
}

/// BT-3915 / BT-3665: a diagnostic raised inside a flattened provision of a
/// same-package trait is reported against the *protocol's* file and line, as
/// `beamtalk lint` reports it — never at an offset into each using file — and
/// once per diagnostic, not once per file analysed.
#[test]
fn run_lint_structured_reports_provision_diagnostics_in_the_protocol_file_bt_3915() {
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        src.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> Integer => self name\n",
    )
    .unwrap();
    std::fs::write(
        src.join("alpha.bt"),
        "Object subclass: Alpha\n  uses: Tagged\n  name -> String => \"a\"\n",
    )
    .unwrap();
    std::fs::write(
        src.join("beta.bt"),
        "Object subclass: Beta\n  uses: Tagged\n  name -> String => \"b\"\n",
    )
    .unwrap();

    let result = run_lint_structured(src.to_str().unwrap(), &UnsavedSources::default());
    let provision: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("declares return type Integer"))
        .collect();
    assert_eq!(
        provision.len(),
        2,
        "one per using class (Alpha, Beta), each once: {provision:?}"
    );
    for diag in &provision {
        assert!(
            diag.file.ends_with("tagged.bt") && diag.line == Some(4),
            "reported against the protocol's file and line: {diag:?}"
        );
    }
}

/// BT-3915: a diagnostic raised in a flattened provision of a *dependency's*
/// trait is reported against that trait's file and line too — the offline
/// dependency scan carries its protocol sources — not as `<protocol Name>`.
#[test]
fn run_lint_structured_reports_dependency_provision_diagnostics_in_its_file_bt_3915() {
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
    )
    .unwrap();
    // A prior `beamtalk build` having fetched the dependency.
    let dep_src = temp.path().join("_build/deps/http/src");
    std::fs::create_dir_all(&dep_src).unwrap();
    std::fs::write(
        dep_src.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> Integer => self name\n",
    )
    .unwrap();
    std::fs::write(
        src.join("alpha.bt"),
        "Object subclass: Alpha\n  uses: Tagged\n  name -> String => \"a\"\n",
    )
    .unwrap();

    let result = run_lint_structured(src.to_str().unwrap(), &UnsavedSources::default());
    let provision: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("declares return type Integer"))
        .collect();
    assert_eq!(provision.len(), 1, "{result:?}");
    assert!(
        provision[0].file.ends_with("tagged.bt") && provision[0].line == Some(4),
        "reported against the dependency trait's file and line: {:?}",
        provision[0]
    );
}

/// BT-3944: `uses: http@Tagged` where the package defines its own `Tagged` too —
/// a diagnostic in the flattened provision of http's `Tagged` is reported
/// against http's file and line, never against the package's `tagged.bt`
/// (the bare name belongs to the package's protocol).
#[test]
fn run_lint_structured_qualified_dependency_provision_diagnostic_lands_in_dependency_file_bt_3944()
{
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nhttp = { git = \"https://example.com/http.git\", tag = \"v1.0.0\" }\n",
    )
    .unwrap();
    let dep_src = temp.path().join("_build/deps/http/src");
    std::fs::create_dir_all(&dep_src).unwrap();
    std::fs::write(
        dep_src.join("tagged.bt"),
        "Protocol define: Tagged\n  name -> String\n\n  tag -> Integer => self name\n",
    )
    .unwrap();
    // The package's own `Tagged`, with a different shape so a bare-name lookup
    // would compute the wrong file and line.
    std::fs::write(
        src.join("tagged.bt"),
        "// own\n// own\n// own\n// own\n// own\nProtocol define: Tagged\n  name -> String\n\n  \
         label -> String => self name\n",
    )
    .unwrap();
    std::fs::write(
        src.join("alpha.bt"),
        "Object subclass: Alpha\n  uses: http@Tagged\n  name -> String => \"a\"\n",
    )
    .unwrap();

    let result = run_lint_structured(src.to_str().unwrap(), &UnsavedSources::default());
    let provision: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("declares return type Integer"))
        .collect();
    assert_eq!(provision.len(), 1, "{result:?}");
    assert!(
        // Compare path components, not a `/`-joined string: on Windows the
        // file is a verbatim `\\?\C:\...\deps\http\src\tagged.bt` path.
        std::path::Path::new(&provision[0].file).ends_with(
            std::path::Path::new("deps")
                .join("http")
                .join("src")
                .join("tagged.bt")
        ) && provision[0].line == Some(4),
        "reported against http's file and line: {:?}",
        provision[0]
    );
}

/// BT-4022: MCP `lint` must agree with `beamtalk lint` — an FFI call to a
/// hex-dependency module (a `.beam` in the compiled rebar3 dep ebin dir)
/// or to the package's own `native/*.erl` must not warn `Unknown Erlang
/// module`, while a genuinely unknown module still does.
#[test]
fn run_lint_structured_knows_hex_dep_and_native_modules_but_warns_on_unknown() {
    let temp = tempfile::TempDir::new().unwrap();
    let root = temp.path();
    std::fs::create_dir_all(root.join("src")).unwrap();
    std::fs::write(
        root.join("beamtalk.toml"),
        "[package]\nname = \"mcp_ffi_fixture\"\nversion = \"0.1.0\"\n\n[dependencies]\n",
    )
    .unwrap();
    // Stand-in for a previous `beamtalk build`'s rebar3 output — only the
    // `.beam` stem is ever read, never its content.
    let hex_ebin = root.join("_build/dev/native/default/lib/fakelib/ebin");
    std::fs::create_dir_all(&hex_ebin).unwrap();
    std::fs::write(hex_ebin.join("fakelib.beam"), b"not a real beam").unwrap();
    std::fs::create_dir_all(root.join("native")).unwrap();
    std::fs::write(
        root.join("native/my_nif.erl"),
        "-module(my_nif).\n-export([ping/0]).\nping() -> pong.\n",
    )
    .unwrap();
    std::fs::write(
        root.join("src/FfiUser.bt"),
        "hex_result := Erlang fakelib ping: 1.\n\
         native_result := Erlang my_nif ping.\n\
         unknown_result := Erlang definitely_unknown_xyz ping.\n",
    )
    .unwrap();

    let result = run_lint_structured(
        root.join("src").to_str().unwrap(),
        &UnsavedSources::default(),
    );
    let messages: Vec<&str> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .map(|d| d.message.as_str())
        .collect();
    assert!(
        messages
            .iter()
            .any(|m| m.contains("Unknown Erlang module `definitely_unknown_xyz`")),
        "genuinely unknown module should still warn: {messages:?}"
    );
    assert!(
        !messages
            .iter()
            .any(|m| m.contains("Unknown Erlang module `fakelib`")),
        "hex-dep module should not warn: {messages:?}"
    );
    assert!(
        !messages
            .iter()
            .any(|m| m.contains("Unknown Erlang module `my_nif`")),
        "own native module should not warn: {messages:?}"
    );
}

/// BT-4183: MCP `lint` runs the lint passes against the cross-file
/// hierarchy, as `beamtalk lint` does
/// (`actor_state_abroad_resolves_out_of_file_actor_ancestor_bt_4183`): a
/// subclass whose actor ancestor lives in a sibling file resolves as an
/// actor, so its `Timer` block writing an inherited field warns in its file.
#[test]
fn run_lint_structured_resolves_out_of_file_actor_ancestor_bt_4183() {
    let temp = tempfile::TempDir::new().unwrap();
    let src = temp.path().join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        temp.path().join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        src.join("Base.bt"),
        "Actor subclass: Base\n  state: count = 0\n",
    )
    .unwrap();
    std::fs::write(
        src.join("Sub.bt"),
        "Base subclass: Sub\n  startLate => Timer after: 100 do: [self.count := 1]\n",
    )
    .unwrap();

    let result = run_lint_structured(temp.path().to_str().unwrap(), &UnsavedSources::default());
    let abroad: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("block writes field 'count' of Sub"))
        .collect();
    assert_eq!(abroad.len(), 1, "got: {:?}", result.warnings);
    assert!(abroad[0].file.ends_with("Sub.bt"), "{}", abroad[0].file);
}

/// BT-4643: MCP `lint` merges the project's own `stubs/` tier (ADR 0075)
/// into its FFI type registry, as `beamtalk lint` does, so a stub-typed
/// argument mismatch is reported. `parity_stub_native` is not a real module,
/// so the stub is the only type source and no OTP install is needed.
#[test]
fn run_lint_structured_reports_project_stub_argument_mismatch() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::create_dir_all(dir.join("stubs")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("stubs").join("parity_stub_native.bt"),
        "declare native: parity_stub_native\n  double: x :: Integer -> Integer\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("src").join("caller.bt"),
        "Object subclass: Caller\n  bad => Erlang parity_stub_native double: \"text\"\n",
    )
    .unwrap();

    let result = run_lint_structured(dir.to_str().unwrap(), &UnsavedSources::default());
    assert!(
        result
            .warnings
            .iter()
            .chain(result.errors.iter())
            .any(|d| d.message.contains("expects Integer") && d.message.contains("got String")),
        "the project stub must type the FFI argument; got: {result:?}"
    );
}

/// BT-4643: MCP `lint` takes the dependency stub tier from the dependency
/// checkouts already on disk — here a path dependency declaring
/// `[stubs] path` — without fetching anything.
#[test]
fn run_lint_structured_reports_dependency_stub_argument_mismatch() {
    let temp = tempfile::TempDir::new().unwrap();
    let app = temp.path().join("app");
    let dep = temp.path().join("dep");
    std::fs::create_dir_all(app.join("src")).unwrap();
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::create_dir_all(dep.join("native_stubs")).unwrap();
    std::fs::write(
        app.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n\n[stubs]\npath = \"native_stubs\"\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("native_stubs").join("dep_stub_native.bt"),
        "declare native: dep_stub_native\n  double: x :: Integer -> Integer\n",
    )
    .unwrap();
    std::fs::write(
        app.join("src").join("caller.bt"),
        "Object subclass: Caller\n  bad => Erlang dep_stub_native double: \"text\"\n",
    )
    .unwrap();

    let result = run_lint_structured(app.to_str().unwrap(), &UnsavedSources::default());
    assert!(
        result
            .warnings
            .iter()
            .chain(result.errors.iter())
            .any(|d| d.message.contains("expects Integer") && d.message.contains("got String")),
        "the dependency's stub must type the FFI argument; got: {result:?}"
    );
}

/// BT-4643: MCP `lint` on a `stdlib/src` target (no `beamtalk.toml`) types
/// FFI calls with the runtime's own specs, as `beamtalk lint` does — the CLI
/// twin is `lint_types_ffi_calls_into_stdlibs_own_backing_modules_bt_3597`.
#[test]
fn run_lint_structured_types_stdlib_ffi_with_runtime_specs() {
    if beamtalk_package::native_type_specs::extract_stdlib_type_specs()
        .registry
        .is_none()
    {
        eprintln!(
            "skipping run_lint_structured_types_stdlib_ffi_with_runtime_specs: \
             runtime .beam files not built in this environment"
        );
        return;
    }
    let temp = tempfile::TempDir::new().unwrap();
    let stdlib_src = temp.path().join("stdlib").join("src");
    std::fs::create_dir_all(&stdlib_src).unwrap();
    std::fs::write(
        stdlib_src.join("FfiTypeSpecStdlib.bt"),
        "typed Object subclass: FfiTypeSpecStdlib\n\n  \
         check: x :: String -> Boolean => (Erlang beamtalk_uuid) isValid: x\n",
    )
    .unwrap();

    // Non-vacuous: the runtime specs this path uses do type the call.
    let registry = beamtalk_package::ffi_type_registry::lint_type_registry(
        None,
        &[Utf8PathBuf::from_path_buf(stdlib_src.join("FfiTypeSpecStdlib.bt")).unwrap()],
        &[],
    )
    .registry
    .expect("a stdlib/src target gets the runtime specs");
    assert!(
        registry.module_functions("beamtalk_uuid").is_some(),
        "the runtime specs must cover beamtalk_uuid"
    );

    let result = run_lint_structured(stdlib_src.to_str().unwrap(), &UnsavedSources::default());
    let dynamic: Vec<_> = result
        .warnings
        .iter()
        .chain(result.errors.iter())
        .filter(|d| d.message.contains("inferred as Dynamic") || d.message.contains("untyped FFI"))
        .collect();
    assert!(
        dynamic.is_empty(),
        "stdlib FFI calls must type against the runtime specs; got: {result:?}"
    );
}

/// BT-4643: a broken stub file's diagnostics are reported, but outside the
/// gate, as CLI `beamtalk lint` streams them: neither verdict fails on them.
#[test]
fn run_lint_structured_broken_stub_file_reports_without_failing() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::create_dir_all(dir.join("stubs")).unwrap();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("stubs").join("broken.bt"),
        "class Foo { @@@@invalid syntax }",
    )
    .unwrap();
    std::fs::write(dir.join("src").join("plain.bt"), "Object subclass: Plain\n").unwrap();

    let result = run_lint_structured(dir.to_str().unwrap(), &UnsavedSources::default());
    assert!(
        result
            .warnings
            .iter()
            .any(|d| d.file.ends_with("broken.bt")),
        "the broken stub's diagnostics must be reported; got: {result:?}"
    );
    assert!(result.errors.is_empty(), "{result:?}");
    assert!(!result.fails(false), "{result:?}");
    assert!(!result.fails(true), "{result:?}");
}

/// ADR 0070 Phase 2 (BT-4921): MCP `lint` shares `beamtalk lint`'s package
/// scope, so an undeclared `pkg@Class` qualifier is reported and the
/// package's own name and the stdlib are accepted.
#[test]
fn run_lint_structured_reports_unknown_package_qualifier() {
    let temp = tempfile::TempDir::new().unwrap();
    let dir = temp.path();
    std::fs::write(
        dir.join("beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    std::fs::write(
        dir.join("src").join("qualified.bt"),
        "Object subclass: Qualified\n  own => app@Qualified\n  base => stdlib@Object\n  other => nosuchpkg@Widget\n",
    )
    .unwrap();

    let result = run_lint_structured(dir.to_str().unwrap(), &UnsavedSources::default());
    let unknown: Vec<_> = result
        .errors
        .iter()
        .chain(result.warnings.iter())
        .filter(|d| d.message.contains("Unknown package"))
        .collect();
    assert_eq!(unknown.len(), 1, "only nosuchpkg is unknown: {result:?}");
    assert!(unknown[0].message.contains("nosuchpkg"), "{unknown:?}");
    // BT-4942: same failure state as CLI `beamtalk lint`, which now exits
    // non-zero on any error-severity diagnostic.
    assert!(
        result.fails(false),
        "unknown package must fail lint: {result:?}"
    );
}
