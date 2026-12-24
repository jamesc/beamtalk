// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk lint`.
//!
//! Verifies exit codes, stdout JSON shape, and stderr text output for both
//! happy- and error-path cases. Uses `assert_cmd` against the built
//! `beamtalk` binary and a hermetic fixture project per test.

use crate::cli_common;

use predicates::prelude::*;
use predicates::str::contains;

/// ADR 0075 end-to-end regression: `beamtalk lint` must
/// not sweep `stubs/*.bt` into ordinary lint input — `collect_lint_files`
/// has no src/-only scoping (unlike `beamtalk build`'s `find_source_files`),
/// so without an explicit exclusion, a legitimate `declare native:` stub
/// file was reported as a hard error ("only valid in stubs/ directory").
#[test]
fn lint_succeeds_with_project_local_stubs_directory() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("stubs")).expect("mkdir stubs");
    std::fs::write(
        project.path().join("stubs/lists.bt"),
        "declare native: lists\n  reverse: list :: List -> List\n",
    )
    .expect("write stubs/lists.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success();
}

/// `collect_lint_files`'s `stubs/` exclusion above only
/// applies to a *directory* walk (no path argument) — a direct single-file
/// target bypasses it entirely, so once `check_native_declaration_location`'s
/// diagnostic gained a category (making it survive `lint_pipeline::analyse_file`'s
/// `category.is_some()` filter), a legitimate `stubs/lists.bt` linted
/// directly by path would have started reporting a false "only valid in
/// stubs/ directory" error. `lint_pipeline::analyse_package` derives
/// `is_stub_file` itself (`beamtalk_project::package::is_under_stubs_dir`)
/// for CLI and MCP `lint` alike.
#[test]
fn lint_direct_file_target_succeeds_on_legitimate_stub_file() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("stubs")).expect("mkdir stubs");
    std::fs::write(
        project.path().join("stubs/lists.bt"),
        "declare native: lists\n  reverse: list :: List -> List\n",
    )
    .expect("write stubs/lists.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "stubs/lists.bt"])
        .assert()
        .stderr(contains("only valid in stubs/ directory").not());
}

/// Review follow-up on PR #3679: `load_project_stub_registry`'s own stub
/// diagnostics (skipped signatures, version drift) used to always render as
/// miette text on stderr regardless of `--format`, so a machine consumer of
/// `lint --format=json`'s stdout stream never saw them. `lists` is a real
/// OTP module auto-extract actually inspects, so declaring a function it
/// doesn't really export triggers a genuine version-drift warning — this
/// asserts that warning now appears as a JSON line on stdout, the same way
/// every other lint diagnostic does under `--format=json`.
#[test]
fn lint_json_format_streams_stub_diagnostics_as_json_lines() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("stubs")).expect("mkdir stubs");
    std::fs::write(
        project.path().join("stubs/lists.bt"),
        "declare native: lists\n  definitelyNotARealExport: x :: Integer -> Dynamic\n",
    )
    .expect("write stubs/lists.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .stdout(contains("definitelyNotARealExport"))
        .stdout(contains("out of date"))
        .stderr(contains("definitelyNotARealExport").not());
}

/// Regression: `check_native_declaration_location`'s diagnostic must
/// carry a `DiagnosticCategory`, or `lint_pipeline::analyse_file`'s
/// `.filter(|d| d.category.is_some())` would silently drop it — a direct
/// file-target `beamtalk lint <file>` pointed at a `declare native:` block
/// outside `stubs/` would report no diagnostic at all, even though `beamtalk
/// build`/`check` rejects the same file. `collect_lint_files`'s
/// `stubs/` exclusion (see `lint_succeeds_with_project_local_stubs_directory`
/// above) only applies to *directory* walks, so a direct file target
/// bypasses it entirely and must be judged purely on the diagnostic's own
/// category.
///
/// Asserts the diagnostic and its summary row are now printed. Not asserted
/// here: process exit code — `run_lint`'s own failure threshold
/// (`total_lint_count`) only counts `Severity::Lint` diagnostics; this one is
/// `Severity::Error` like several other pre-existing, already-categorized
/// structural diagnostics (e.g. `EmptyBody`, `Type`, `Visibility`), so it
/// stays outside that threshold's scope — widening `run_lint`'s failure
/// threshold is a separate concern from this diagnostic's category-filter
/// fix.
#[test]
fn lint_direct_file_target_reports_declare_native_outside_stubs() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/misplaced_native.bt"),
        "declare native: lists\n  reverse: list :: List -> List\n",
    )
    .expect("write src/misplaced_native.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "src/misplaced_native.bt"])
        .assert()
        .stderr(contains("only valid in stubs/ directory"))
        .stderr(contains("NativeDeclarationLocation"));
}

#[test]
fn lint_clean_project_text_format_exits_zero() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success();
}

#[test]
fn lint_clean_project_json_format_emits_summary() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .success()
        // JSON line summary is on stdout; text summary goes to stderr.
        // For a clean project we get the summary object only.
        .stdout(contains("\"type\":\"summary\""))
        .stdout(contains("\"total\":0"));
}

#[test]
fn lint_dirty_file_text_format_fails() {
    let project = cli_common::fixture_project();
    // Trigger a real lint (unnecessary trailing `.` is Severity::Lint).
    std::fs::write(
        project.path().join("src/Bad.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Bad\n\
         \x20\x20greet => \"hi\".\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("lint diagnostic"));
}

#[test]
fn lint_dirty_file_json_format_emits_per_diag_lines() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Bad.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Bad\n\
         \x20\x20greet => \"hi\".\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .failure()
        // Per-diagnostic JSON lines are emitted to stdout.
        .stdout(contains("\"severity\":\"lint\""))
        .stdout(contains("\"type\":\"summary\""));
}

#[test]
fn expect_type_on_ffi_arg_mismatch_is_not_stale_across_lint_and_build_bt_2851() {
    // `beamtalk lint`'s FFI arg-type check and the compiler's own
    // diagnostic pass (used by `build`/`test`) must agree on which
    // diagnostics an `@expect type` annotation suppresses. Populating
    // lint's native-type registry by only reading whatever
    // `_build/type_cache/` happens to hold (written by a *previous*
    // `beamtalk build`) would let it drift from build's live extraction:
    // on a project that has never been built — the case here — a
    // cache-only read would silently return no registry, so lint would
    // skip the FFI arg-type check build performs; an `@expect type`
    // written for that build-time diagnostic would then be flagged "stale
    // @expect" by lint even though it legitimately suppresses the same
    // diagnostic on the build surface.
    //
    // `Erlang lists reverse: 42` is a genuine FFI positional arg-type
    // mismatch (`lists:reverse/1` expects `List`) that both surfaces detect
    // via `check_ffi_argument_types` once they share a registry.
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/FfiMismatch.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: FfiMismatch\n\
         \n\
         \x20\x20@expect type\n\
         \x20\x20class badCall => Erlang lists reverse: 42\n",
    )
    .unwrap();

    // No `_build/` exists yet — the cold-cache case that would trigger a
    // false "stale @expect" from lint without a shared registry.
    assert!(!project.path().join("_build").exists());

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("stale @expect").not());

    // Same project, now built — the compiler's own diagnostic pass must
    // agree with lint: the `@expect type` is not stale there either.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains("stale @expect").not());
}

/// Writes a protocol with a provided method whose body has a type error
/// (`3 bogus`), plus a class that flattens it via `uses:` (ADR 0127 §3).
/// `expect` is spliced in above the offending provided method.
fn write_broken_provision_project(project: &std::path::Path, expect: &str) {
    std::fs::write(
        project.join("src/Broken.bt"),
        format!(
            "// Copyright 2026 James Casey\n\
             // SPDX-License-Identifier: Apache-2.0\n\
             \n\
             Protocol define: Broken\n\
             \x20\x20name -> String\n\
             \n\
             {expect}\
             \x20\x20probe -> Integer => 3 bogus\n"
        ),
    )
    .unwrap();
    std::fs::write(
        project.join("src/Alpha.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Alpha\n\
         \x20\x20uses: Broken\n\
         \x20\x20name -> String => \"alpha\"\n",
    )
    .unwrap();
}

/// BT-3671: a flattened-provision diagnostic is published once, in the
/// protocol's file — so an `@expect` written above the offending provided
/// method must suppress it there (and not be reported stale) on both the
/// `lint` and `build` surfaces. Without the `@expect` both surfaces report it.
#[test]
fn expect_in_protocol_file_suppresses_provision_diagnostic_on_lint_and_build_bt_3671() {
    // Baseline: no `@expect` — both surfaces publish the provision diagnostic
    // against the protocol's file.
    let project = cli_common::fixture_project();
    write_broken_provision_project(project.path(), "");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .stderr(contains("does not understand"));
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .stderr(contains("does not understand"));

    // With the `@expect`: suppressed on both, and not stale.
    let project = cli_common::fixture_project();
    write_broken_provision_project(project.path(), "  @expect type\n");
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .stdout(contains("does not understand").not())
        .stderr(contains("stale @expect").not());
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .stderr(contains("does not understand").not())
        .stderr(contains("stale @expect").not());
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .stderr(contains("does not understand").not())
        .stderr(contains("stale @expect").not());
}

/// BT-3671 review follow-up: with two provided methods, an `@expect` above the
/// *second* one must attach to it (not be swallowed into the first method's
/// body) so it suppresses that method's provision diagnostic on `lint` and
/// `build`.
#[test]
fn expect_above_second_provided_method_suppresses_on_lint_and_build_bt_3671() {
    let project = cli_common::fixture_project();
    write_broken_provision_project(project.path(), "");
    std::fs::write(
        project.path().join("src/Broken.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Broken\n\
         \x20\x20name -> String\n\
         \n\
         \x20\x20fine -> Integer => 1\n\
         \x20\x20@expect type\n\
         \x20\x20probe -> Integer => 3 bogus\n",
    )
    .unwrap();
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .stderr(contains("does not understand").not())
        .stderr(contains("stale @expect").not());
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .stderr(contains("does not understand").not())
        .stderr(contains("stale @expect").not());
}

/// `beamtalk lint` requires `@expect dead_assignment` to suppress a
/// real `DeadAssignment` diagnostic — without the pragma, lint fails.
///
/// The block statement `[x := 2]` is discarded (an arm statement that is not
/// the arm's value) and assigns the captured outer local `x`, so the write is
/// dead. It is not an ADR 0133 escaping-block compile error (`beamtalk build`
/// must not hit one; a stored block, or one passed as an Erlang FFI argument,
/// is that error since BT-3902 and BT-3917), so the dead-block-assignment lint
/// pass (`beamtalk-lint`'s `DeadBlockAssignmentPass`) flags the reassignment,
/// wrapped in a class method so it goes through the full CLI pipeline instead
/// of the pass in isolation.
#[test]
fn dead_assignment_lint_fires_without_expect_bt_3384() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/DeadAssignmentNoExpect.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: DeadAssignmentNoExpect\n\
         \n\
         \x20\x20demo =>\n\
         \x20\x20\x20\x20x := 1\n\
         \x20\x20\x20\x20true ifTrue: [[x := 2]. 0] ifFalse: [nil]\n\
         \x20\x20\x20\x20x\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("lint diagnostic"));
}

/// Acceptance criterion: a lint-only `@expect` category —
/// `dead_assignment`, produced only by `beamtalk lint`'s dedicated
/// `beamtalk-lint` passes — must not be reported "stale @expect" by
/// `beamtalk build`/`beamtalk test`, since neither ever runs the check that
/// could confirm or refute it. Without this, `beamtalk lint` would require
/// the pragma (0 diagnostics only with it present) while `beamtalk
/// build`/`beamtalk test` would report that same pragma as stale on the
/// exact same file — no state of the source would satisfy both simultaneously.
///
/// Same fixture as [`dead_assignment_lint_fires_without_expect_bt_3384`],
/// with `@expect dead_assignment` added above the method — mirrors
/// [`expect_type_on_ffi_arg_mismatch_is_not_stale_across_lint_and_build_bt_2851`]'s
/// lint-then-build shape, extended to also cover `beamtalk test`.
#[test]
fn expect_dead_assignment_not_stale_across_lint_build_and_test_bt_3384() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/DeadAssignmentExpect.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: DeadAssignmentExpect\n\
         \n\
         \x20\x20@expect dead_assignment\n\
         \x20\x20demo =>\n\
         \x20\x20\x20\x20x := 1\n\
         \x20\x20\x20\x20true ifTrue: [[x := 2]. 0] ifFalse: [nil]\n\
         \x20\x20\x20\x20x\n",
    )
    .unwrap();

    // beamtalk lint: the pragma suppresses the real DeadAssignment
    // diagnostic and is not itself stale.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("stale @expect").not());

    // beamtalk build: never runs the lint passes that would produce a
    // DeadAssignment diagnostic in the first place, so the same pragma must
    // not be flagged stale from build's point of view either.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .assert()
        .success()
        .stderr(contains("stale @expect").not());

    // beamtalk test: same diagnostic pipeline as build — must agree too.
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("test")
        .assert()
        .success()
        .stderr(contains("stale @expect").not());
}

/// BT-3597 follow-up: `beamtalk lint stdlib/src` must type FFI calls into
/// stdlib's own backing Erlang modules the same way `beamtalk build-stdlib`
/// does (ADR 0075's `extract_stdlib_type_specs`), not fall back to `Dynamic`
/// just because stdlib has no `beamtalk.toml` to anchor the ordinary
/// `package_root`-gated registry lookup on.
///
/// `is_under_stdlib_src_dir` is purely path-shape based (any ancestor
/// `stdlib/src` pair), so a hermetic temp dir shaped that way exercises the
/// same code path as the real `stdlib/src` without depending on it.
/// `beamtalk_uuid:isValid/1` is a real exported function in this repo's
/// own built runtime (pinned via `BEAMTALK_RUNTIME_DIR`, see
/// `cli_common::beamtalk`), so a correctly-populated registry infers its
/// return type instead of reporting the expression Dynamic.
#[test]
fn lint_types_ffi_calls_into_stdlibs_own_backing_modules_bt_3597() {
    let temp = tempfile::TempDir::new().unwrap();
    let stdlib_src = temp.path().join("stdlib").join("src");
    std::fs::create_dir_all(&stdlib_src).unwrap();
    std::fs::write(
        stdlib_src.join("FfiTypeSpecStdlib.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         typed Object subclass: FfiTypeSpecStdlib\n\
         \n\
         \x20\x20check: x :: String -> Boolean => (Erlang beamtalk_uuid) isValid: x\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .args(["lint", stdlib_src.to_str().unwrap()])
        .assert()
        .success()
        .stderr(contains("inferred as Dynamic").not())
        .stderr(contains("untyped FFI").not());
}

/// BT-4965: a file under `stdlib/test` gets the same FFI registry `beamtalk
/// test` gives it (the runtime's own specs), so an `@expect type` that the
/// build needs is not reported as stale by lint. Before the fix lint only
/// gave `stdlib/src` that registry, the FFI type error never fired under
/// lint, and the marker looked stale (a contributor following the warning
/// broke the `test-bunit` compile).
///
/// Path-shape only, like the BT-3597 twin above: a hermetic
/// `<tmp>/stdlib/test` exercises the same gate as the real tree.
#[test]
fn lint_does_not_report_needed_expect_type_stale_under_stdlib_test_bt_4965() {
    let temp = tempfile::TempDir::new().unwrap();
    let stdlib_test = temp.path().join("stdlib").join("test");
    std::fs::create_dir_all(&stdlib_test).unwrap();
    std::fs::write(
        stdlib_test.join("ffi_expect_test.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: FfiExpectTest\n\
         \n\
         \x20\x20bad =>\n\
         \x20\x20\x20\x20@expect type\n\
         \x20\x20\x20\x20Erlang beamtalk_character is_digit: #notAnInteger\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .args(["lint", stdlib_test.to_str().unwrap()])
        .assert()
        .success()
        .stderr(contains("stale @expect").not());
}

#[test]
fn lint_missing_path_exits_nonzero() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "does/not/exist.bt"])
        .assert()
        .failure()
        .stderr(predicates::str::is_match("does not exist|not found").unwrap());
}

/// BT-3673: a typed call to a trait-provided method on a class whose `uses:`
/// trait lives in another file must not report "does not understand" from
/// `beamtalk lint` (it already doesn't from `build`). The `bogus` call is the
/// non-vacuous control: DNU reporting is live, only `tag` is provided.
#[test]
fn lint_resolves_cross_file_trait_provided_method_bt_3673() {
    let project = cli_common::fixture_project();
    cli_common::write_cross_file_trait_sources(&project.path().join("src"));
    std::fs::write(
        project.path().join("src/Caller.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Caller\n\
         \x20\x20describe: w :: Widget -> String => w tag\n\
         \x20\x20broken: w :: Widget => w bogus\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stderr.contains("does not understand 'bogus'"),
        "control: `bogus` must be reported as DNU, got:\n{stderr}"
    );
    assert!(
        !stderr.contains("does not understand 'tag'"),
        "provided method `tag` must resolve on a cross-file trait user, got:\n{stderr}"
    );
}

/// BT-5890 (replaces BT-3915's "a package's own protocol shadows the stdlib's"):
/// a package declaring a protocol named like a stdlib protocol fails `build`.
#[test]
fn package_declaring_a_stdlib_protocol_name_fails_the_build_bt_5890() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/comparable.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Comparable\n\
         \x20\x20< other -> Boolean\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(project.path())
        .arg("build")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{output:?}");
    assert!(
        stderr.contains("`Comparable` is a stdlib") && stderr.contains("rename"),
        "got:\n{stderr}"
    );
}

/// BT-5890 (replaces BT-3915's "a dependency's protocol never shadows the
/// stdlib's"): a dependency declaring a stdlib-named protocol fails the
/// consumer's `build` with the shared reservation text.
#[test]
fn dependency_declaring_a_stdlib_protocol_name_fails_the_consumer_build_bt_5890() {
    let root = tempfile::tempdir().unwrap();
    let dep = root.path().join("producer");
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"producer\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/comparable.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Comparable\n\
         \x20\x20< other -> Boolean\n",
    )
    .unwrap();

    let consumer = root.path().join("consumer");
    std::fs::create_dir_all(consumer.join("src")).unwrap();
    std::fs::write(
        consumer.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nproducer = { path = \"../producer\" }\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("src/Plain.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Plain\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(&consumer)
        .arg("build")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "{output:?}");
    // The dependency's own compile fails on the per-file check first, so the
    // shared reservation text is what the consumer's build shows.
    assert!(
        stderr.contains("`Comparable` is a stdlib"),
        "got:\n{stderr}"
    );
}

/// BT-3673: a path dependency whose own classes use a cross-file trait must
/// compile (its multi-file compile now sees sibling-file protocols) and be
/// consumable: `beamtalk lint` and `beamtalk build` of the consumer succeed
/// and report no unknown protocol / DNU for a provided method. (A package
/// with dependencies suppresses DNU hints by design, so the exported
/// `ClassInfo` itself is asserted by `build_dep_class_index_flattens_*`.)
#[test]
fn consumer_of_dependency_with_cross_file_trait_compiles_bt_3673() {
    let root = tempfile::tempdir().unwrap();
    let dep = root.path().join("producer");
    cli_common::write_cross_file_trait_sources(&dep.join("src"));
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"producer\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();

    let consumer = root.path().join("consumer");
    std::fs::create_dir_all(consumer.join("src")).unwrap();
    std::fs::write(
        consumer.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nproducer = { path = \"../producer\" }\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("src/Caller.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Caller\n\
         \x20\x20describe: w :: Widget -> String => w tag\n",
    )
    .unwrap();

    for cmd in ["lint", "build"] {
        let output = cli_common::beamtalk()
            .current_dir(&consumer)
            .arg(cmd)
            .output()
            .unwrap();
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            output.status.success()
                && !stderr.contains("unknown protocol")
                && !stderr.contains("does not understand"),
            "{cmd}: dependency with a cross-file trait must compile and resolve `tag`, got:\n{stderr}"
        );
    }
}

/// BT-3944: `uses: producer@Tagged` where the consumer defines its own `Tagged`
/// too — a diagnostic in the flattened provision of the dependency's `Tagged`
/// is reported against the dependency's file and line, not the consumer's
/// `src/tagged.bt` (which the bare name resolves to).
#[test]
fn qualified_dependency_provision_diagnostic_lands_in_dependency_file_bt_3944() {
    let root = tempfile::tempdir().unwrap();
    let dep = root.path().join("producer");
    std::fs::create_dir_all(dep.join("src")).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"producer\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    std::fs::write(
        dep.join("src/tagged.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Protocol define: Tagged\n\
         \x20\x20name -> String\n\
         \n\
         \x20\x20tag -> Integer => self name\n",
    )
    .unwrap();

    let consumer = root.path().join("consumer");
    std::fs::create_dir_all(consumer.join("src")).unwrap();
    std::fs::write(
        consumer.join("beamtalk.toml"),
        "[package]\nname = \"consumer\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\nproducer = { path = \"../producer\" }\n",
    )
    .unwrap();
    // The consumer's own `Tagged`, shaped differently from the dependency's.
    std::fs::write(
        consumer.join("src/tagged.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         // own\n// own\n// own\n// own\n\
         Protocol define: Tagged\n\
         \x20\x20name -> String\n\
         \n\
         \x20\x20label -> String => self name\n",
    )
    .unwrap();
    std::fs::write(
        consumer.join("src/alpha.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Alpha\n\
         \x20\x20uses: producer@Tagged\n\
         \x20\x20name -> String => \"a\"\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(&consumer)
        .arg("lint")
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    let provision_line = stderr
        .lines()
        .position(|l| l.contains("declares return type Integer"))
        .unwrap_or_else(|| panic!("provision diagnostic expected, got:\n{stderr}"));
    // The location line follows the message (`--> file:line:col`).
    let location = stderr
        .lines()
        .skip(provision_line)
        .find(|l| l.contains("tagged.bt"))
        .unwrap_or_else(|| panic!("no file location after the diagnostic:\n{stderr}"));
    assert!(
        location.contains("producer") && location.contains("tagged.bt:7"),
        "reported against the dependency's file and line, got: {location}\n{stderr}"
    );
}

/// BT-4022: an FFI call to a hex-dependency module (a `.beam` in the
/// compiled rebar3 dep ebin dir) or to the package's own `native/*.erl`
/// must not warn `Unknown Erlang module`, while a genuinely unknown
/// module still does. `beamtalk lint` never compiles native code itself,
/// so the dep ebin is planted to stand in for a previous `beamtalk build`'s
/// rebar3 output (only the `.beam` stem is ever read, never its content).
#[test]
fn lint_knows_hex_dep_and_native_modules_but_warns_on_unknown() {
    let project = cli_common::fixture_project();

    // Stand-in for `_build/dev/native/default/lib/telemetry/ebin/` after a
    // rebar3 hex-dep compile — `beamtalk lint` reads only the stem.
    let hex_ebin = project
        .path()
        .join("_build/dev/native/default/lib/fakelib/ebin");
    std::fs::create_dir_all(&hex_ebin).expect("mkdir hex ebin");
    std::fs::write(hex_ebin.join("fakelib.beam"), b"not a real beam").expect("write fake beam");

    std::fs::create_dir_all(project.path().join("native")).expect("mkdir native");
    std::fs::write(
        project.path().join("native/my_nif.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(my_nif).\n\
         -moduledoc \"Fixture native module for the BT-4022 lint test.\".\n\
         -export([ping/0]).\n\
         -doc \"Returns `pong`.\".\n\
         ping() -> pong.\n",
    )
    .expect("write native/my_nif.erl");

    std::fs::write(
        project.path().join("src/FfiUser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         hex_result := Erlang fakelib ping: 1.\n\
         native_result := Erlang my_nif ping.\n\
         unknown_result := Erlang definitely_unknown_xyz ping.\n",
    )
    .expect("write src/FfiUser.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("Unknown Erlang module `definitely_unknown_xyz`"))
        .stderr(contains("Unknown Erlang module `fakelib`").not())
        .stderr(contains("Unknown Erlang module `my_nif`").not());
}

/// BT-4724: modules of the *installed* OTP that the old hand-written list
/// lacked (`global`, `erl_epmd`, ...) lint clean, discovered from the one
/// shared `erl` probe.
#[test]
fn lint_knows_every_installed_otp_module() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/FfiUser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         a := Erlang global registered_names.\n\
         b := Erlang erl_epmd names.\n\
         c := Erlang pg which_groups.\n\
         d := Erlang definitely_unknown_xyz ping.\n",
    )
    .expect("write src/FfiUser.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("Unknown Erlang module `definitely_unknown_xyz`"))
        .stderr(contains("Unknown Erlang module `global`").not())
        .stderr(contains("Unknown Erlang module `erl_epmd`").not())
        .stderr(contains("Unknown Erlang module `pg`").not());
}

/// A project whose one call needs the types of an Erlang module: the call is
/// fine with them, and "inferred as Dynamic" without.
#[cfg(unix)]
fn project_with_a_typed_erlang_call() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/FfiUser.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         /// Reverses.\n\
         typed Object subclass: FfiUser\n\
         \n\
         \x20\x20/// The reversed list.\n\
         \x20\x20class turn: xs :: List -> List => Erlang lists reverse: xs\n",
    )
    .expect("write src/FfiUser.bt");
    project
}

/// `erl` that does not run (here as a version manager refuses to)
/// leaves lint without the types of Erlang/OTP. It says so, with the reason,
/// and gives no verdict; it used to report correct calls as untyped and a
/// needed `@expect type` as stale. No Erlang module is called unknown
/// (BT-4724).
#[cfg(unix)]
#[test]
fn lint_without_the_types_of_otp_is_an_error() {
    use std::os::unix::fs::PermissionsExt as _;

    let project = project_with_a_typed_erlang_call();
    let lint = |path: Option<&std::path::Path>| {
        let mut command = cli_common::beamtalk();
        command.current_dir(project.path()).arg("lint");
        if let Some(path) = path {
            command.env("PATH", path);
        }
        command.assert()
    };
    let bin = tempfile::TempDir::new().expect("tempdir");
    let refused = || {
        lint(Some(bin.path()))
            .failure()
            .stderr(contains("types of some Erlang functions could not be read"))
            .stderr(contains("Nothing was checked"))
            .stderr(contains("inferred as Dynamic").not())
            .stderr(contains("Unknown Erlang module").not())
    };

    // No `erl` at all.
    refused().stderr(contains("`erl` was not found on PATH"));

    let erl = bin.path().join("erl");
    std::fs::write(
        &erl,
        "#!/bin/sh\necho 'config is not trusted' >&2\nexit 1\n",
    )
    .expect("erl");
    std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).expect("chmod");
    refused()
        .stderr(contains(format!("`{}` failed", erl.display())))
        .stderr(contains("config is not trusted"))
        .stderr(contains("`mise trust`"));

    // The failed runs left nothing behind that a good one would use.
    lint(None).success();
}

/// BT-4183: the lint passes run against `analyse_full`'s cross-file
/// hierarchy, so a subclass whose actor ancestor is declared in another file
/// of the package resolves as an actor and its away block warns
/// `actor-state-abroad` in the subclass's file. Linted module-locally (the
/// old behaviour) `Sub` resolved non-actor and the warning was missed.
#[test]
fn actor_state_abroad_resolves_out_of_file_actor_ancestor_bt_4183() {
    let project = cli_common::fixture_project();
    let src = project.path().join("src");
    std::fs::write(
        src.join("Base.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Base\n\
         \x20\x20state: count = 0\n",
    )
    .unwrap();
    std::fs::write(
        src.join("Sub.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Base subclass: Sub\n\
         \x20\x20startLate => Timer after: 100 do: [self.count := 1]\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);
    let abroad: Vec<&str> = stdout
        .lines()
        .filter(|l| l.contains("block writes field 'count' of Sub"))
        .collect();
    assert_eq!(
        abroad.len(),
        1,
        "expected one actor-state-abroad diagnostic, got:\n{stdout}"
    );
    assert!(abroad[0].contains("Sub.bt"), "{}", abroad[0]);
    assert!(!output.status.success(), "lint must fail:\n{stdout}");
}

/// BT-4942: an error-severity diagnostic (here ADR 0070's unknown package
/// qualifier) must fail plain `beamtalk lint`, not only
/// `--warnings-as-errors`. The gate used to count `Severity::Lint` alone, so
/// every `Error` diagnostic printed and still exited 0.
#[test]
fn lint_unknown_package_qualifier_exits_nonzero_bt_4942() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Qualified.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Qualified\n\
         \x20\x20other => nosuchpkg@Widget\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("Unknown package 'nosuchpkg'"))
        .stderr(contains("1 error diagnostic found in"))
        .stderr(contains("REPL load-project parity").not());
}

/// BT-4942: a known qualifier (the package's own name) stays clean.
#[test]
fn lint_known_package_qualifier_exits_zero_bt_4942() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Qualified.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Qualified\n\
         \x20\x20other => cli_subprocess_fixture@Greeter\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success();
}

const HEADER: &str = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";

/// BT-4929: `uses: nosuchpkg@Foo` is an unknown package, reported once — the
/// flattener's own "no source available" error for the same line is replaced,
/// not added to.
#[test]
fn lint_uses_unknown_package_qualifier_is_reported_once_bt_4929() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Widget.bt"),
        format!(
            "{HEADER}Object subclass: Widget\n  uses: nosuchpkg@Foo\n  name -> String => \"w\"\n"
        ),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains(
            "Unknown package 'nosuchpkg' in protocol reference 'nosuchpkg@Foo'",
        ))
        .stderr(contains("no source available").not())
        .stderr(contains("1 error diagnostic found in"));
}

/// BT-4929: `uses: pkg@Proto` naming the package itself is a known qualifier;
/// the package check adds nothing. (It resolves to the package's own protocol.)
#[test]
fn lint_uses_known_package_qualifier_is_accepted_bt_4929() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Foo.bt"),
        format!(
            "{HEADER}Protocol define: Foo\n  name -> String\n\n  shout -> String => self name\n"
        ),
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Widget.bt"),
        format!(
            "{HEADER}Object subclass: Widget\n  uses: cli_subprocess_fixture@Foo\n  name -> String => \"w\"\n"
        ),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("Unknown package").not());
}

/// BT-4929: a protocol's provided-method body is walked too.
#[test]
fn lint_protocol_provided_method_unknown_package_qualifier_bt_4929() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Greets.bt"),
        format!(
            "{HEADER}Protocol define: Greets\n  name -> String\n\n  greet -> Object => nosuchpkg@Widget new\n"
        ),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains(
            "Unknown package 'nosuchpkg' in qualified reference 'nosuchpkg@Widget'",
        ))
        .stderr(contains("1 error diagnostic found in"));
}

#[test]
fn lint_protocol_provided_method_known_package_qualifier_bt_4929() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Greets.bt"),
        format!(
            "{HEADER}Protocol define: Greets\n  name -> String\n\n  greet -> Object => cli_subprocess_fixture@Greeter new\n"
        ),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("Unknown package").not());
}

/// BT-4929 (review): a qualifier written once in a protocol's provided method
/// is one error however many classes `uses:` the protocol. A class and a
/// protocol cannot share a file, so the users are in other files of the
/// package: the error is reported in the protocol's file only, not again
/// against each user's. (The same-file case is covered by the `analyse_full`
/// tests in `flattened_provision_diagnostics.rs`.)
#[test]
fn lint_protocol_provided_method_qualifier_reported_once_with_users_in_other_files_bt_4929() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Greets.bt"),
        format!(
            "{HEADER}Protocol define: Greets\n  name -> String\n\n  greet -> Object => nosuchpkg@Widget new\n"
        ),
    )
    .unwrap();
    for user in ["A", "B"] {
        std::fs::write(
            project.path().join(format!("src/{user}.bt")),
            format!("{HEADER}Object subclass: {user}\n  uses: Greets\n  name -> String => \"x\"\n"),
        )
        .unwrap();
    }

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("Greets.bt"))
        .stderr(contains("1 error diagnostic found in"));
}

/// BT-4955: a directory listed in `.beamtalk-lint-exempt` is not reported on
/// (and does not fail the run), while an identical finding elsewhere still
/// fails, and the exempt files still feed cross-file context.
#[test]
fn lint_exempt_file_silences_listed_directory_only() {
    let project = cli_common::fixture_project();
    let body = "Object subclass: Shaped\n  go =>\n    ^1\n";
    std::fs::create_dir_all(project.path().join("fixtures")).expect("mkdir fixtures");
    std::fs::write(project.path().join("fixtures/shaped.bt"), body).expect("write fixture");
    std::fs::write(
        project.path().join(".beamtalk-lint-exempt"),
        "# test\nfixtures/\n",
    )
    .expect("write exempt file");

    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success();

    std::fs::write(
        project.path().join("other.bt"),
        body.replace("Shaped", "Other"),
    )
    .expect("write non-exempt file");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("redundant"));
}

// --- `[format] line-length` and the `long-line` lint (BT-6344) ---

/// A fixture project whose manifest is the stock one plus `extra`, and whose
/// `src/Probe.bt` has an 86-column comment line (over 80, under the default 100).
fn long_line_project(extra: &str) -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    let manifest = project.path().join("beamtalk.toml");
    let mut text = std::fs::read_to_string(&manifest).expect("read manifest");
    text.push_str(extra);
    std::fs::write(&manifest, text).expect("write manifest");
    let comment = format!("// {} x", "word ".repeat(16).trim_end());
    assert_eq!(comment.chars().count() + 2, 86, "fixture line width");
    std::fs::write(
        project.path().join("src/Probe.bt"),
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n\
             Object subclass: Probe\n  {comment}\n  run => 1\n"
        ),
    )
    .expect("write src/Probe.bt");
    project
}

#[test]
fn lint_reports_a_long_line_as_a_warning_and_still_exits_zero() {
    let project = long_line_project("\n[format]\nline-length = 80\n");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains(
            "over the 80-column limit (goes over at column 81)",
        ));
}

#[test]
fn lint_is_silent_about_a_line_under_the_default_limit() {
    let project = long_line_project("");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("-column limit").not());
}

#[test]
fn lint_long_line_can_be_switched_off_in_diagnostics() {
    let project =
        long_line_project("\n[format]\nline-length = 80\n\n[diagnostics]\nlong-line = \"off\"\n");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .success()
        .stderr(contains("-column limit").not());
}

#[test]
fn lint_long_line_can_be_made_to_fail_in_diagnostics() {
    let project =
        long_line_project("\n[format]\nline-length = 80\n\n[diagnostics]\nlong-line = \"error\"\n");
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("lint")
        .assert()
        .failure()
        .stderr(contains("over the 80-column limit"));
}

#[test]
fn lint_and_fmt_stop_on_an_invalid_line_length() {
    let project = long_line_project("\n[format]\nline-length = 5\n");
    for args in [vec!["lint"], vec!["fmt", "src"]] {
        cli_common::beamtalk()
            .current_dir(project.path())
            .args(&args)
            .assert()
            .failure()
            .stderr(contains("line-length 5 is out of range"));
    }
}

/// A `// =>` comment in a `TestCase` method asserts nothing, so `lint` says so.
/// The same comment in a doc comment or a `.btscript` file is silent.
#[test]
fn lint_warns_on_assertion_comment_in_testcase_method() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("test")).expect("mkdir test");
    std::fs::write(
        project.path().join("test/assertion_comment_test.bt"),
        "/// ```beamtalk\n/// 1 + 2 // => 3\n/// ```\nTestCase subclass: AssertionCommentTest\n  \
         testSum =>\n    1 + 2 // => 3\n",
    )
    .expect("write test file");
    std::fs::write(
        project.path().join("test/expr.btscript"),
        "1 + 2\n// => 3\n",
    )
    .expect("write btscript");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .stdout(contains("is not checked inside a TestCase method").count(1));
}

/// A class is a test class through a base class in another file too, as test
/// discovery has it.
#[test]
fn lint_warns_on_assertion_comment_under_a_base_class_in_another_file() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("test")).expect("mkdir test");
    std::fs::write(
        project.path().join("test/z_base_test.bt"),
        "TestCase subclass: ZBaseTest\n  helper => 7\n",
    )
    .expect("write base");
    std::fs::write(
        project.path().join("test/a_leaf_test.bt"),
        "ZBaseTest subclass: ALeafTest\n  testLeaf => self helper // => 7\n",
    )
    .expect("write leaf");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["lint", "--format=json"])
        .assert()
        .stdout(contains("is not checked inside a TestCase method").count(1));
}
