// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk test`.
//!
//! Verifies exit code mapping (pass = 0, fail = nonzero) and the text
//! summary format. Uses a hermetic fixture project per test.

use crate::cli_common;

use predicates::prelude::*;
use predicates::str::contains;

#[test]
fn test_passes_for_passing_suite() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stdout(contains("1 passed"))
        .stdout(contains("0 failed"));
}

/// BT-6934: with `--show-logs` (BT-7169) what a test, or the code it runs, logs
/// or writes to stderr reaches the person running it; stdout stays the results,
/// also as JSON.
#[test]
fn test_shows_warnings_on_stderr_bt_6934() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("test/WarnTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: WarnTest\n\
         \n\
         \x20\x20testWarns =>\n\
         \x20\x20\x20\x20Logger warning: \"a test warning\"\n\
         \x20\x20\x20\x20Logger info: \"a test info\"\n\
         \x20\x20\x20\x20Logger enableDebug: WarnTest\n\
         \x20\x20\x20\x20Logger debug: \"a trace\"\n\
         \x20\x20\x20\x20Logger disableDebug: WarnTest\n\
         \x20\x20\x20\x20Logger debug: \"after\"\n\
         \x20\x20\x20\x20Console errorLine: \"a test error line\"\n\
         \x20\x20\x20\x20self assert: 1 equals: 1\n",
    )
    .unwrap();

    for format in ["text", "json"] {
        let output = cli_common::beamtalk_std()
            .current_dir(project.path())
            .args(["test", "--show-logs", "--format", format])
            .output()
            .expect("run the tests");
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "stderr:\n{stderr}");
        assert_eq!(stderr.matches("[warning]").count(), 1, "stderr:\n{stderr}");
        assert!(
            stderr.contains("[warning] a test warning"),
            "stderr:\n{stderr}"
        );
        // BT-6954
        assert!(stderr.contains("[debug] a trace"), "stderr:\n{stderr}");
        assert_eq!(stderr.matches("[debug]").count(), 1, "stderr:\n{stderr}");
        assert!(!stdout.contains("a trace"), "stdout:\n{stdout}");
        assert!(stderr.contains("a test error line"), "stderr:\n{stderr}");
        assert!(!stderr.contains("a test info"), "stderr:\n{stderr}");
        assert!(!stdout.contains("a test warning"), "stdout:\n{stdout}");
        if format == "json" {
            serde_json::from_str::<serde_json::Value>(&stdout).expect("one JSON document");
        }
    }
}

#[test]
fn test_fails_for_failing_suite() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("test/FailTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: FailTest\n\
         \n\
         \x20\x20testFails => self assert: 1 equals: 2\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stdout(contains("1 failed").or(contains("FAIL")));
}

#[test]
fn test_file_may_name_an_internal_class_in_a_signature_bt_7390() {
    // Nothing outside the package can use a test class, so its signatures leak
    // nothing: neither `beamtalk test` nor `beamtalk lint` reports E0402. The
    // same signature in `src/` stays an error for both, and for `build`.
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/TokenBuffer.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         internal Value subclass: TokenBuffer\n\
         \x20\x20data => nil\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("test/LeakTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: LeakTest\n\
         \n\
         \x20\x20tokenize: _input :: String -> TokenBuffer => TokenBuffer new\n\
         \x20\x20testData => self assert: (self tokenize: \"a\") data equals: nil\n",
    )
    .unwrap();

    let run = |args: &[&str]| {
        cli_common::beamtalk()
            .current_dir(project.path())
            .args(args)
            .assert()
    };
    run(&["test", "--quiet"]).success();
    run(&["lint", "test"]).success();

    std::fs::write(
        project.path().join("src/Leak.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Leak\n\
         \x20\x20tokenize: _input :: String -> TokenBuffer => TokenBuffer new\n",
    )
    .unwrap();
    for args in [&["test", "--quiet"][..], &["lint", "src"], &["build"]] {
        let output = run(args).failure().get_output().clone();
        let text = [output.stdout, output.stderr].concat();
        let text = String::from_utf8_lossy(&text);
        // miette wraps the message to the terminal's width.
        assert!(
            text.contains("Internal class 'TokenBuffer' appears in public signature"),
            "{args:?}: {text}"
        );
    }
}

/// BT-2922: `beamtalk test` knows the package of the test files it compiles, so
/// one that names an internal class of another package is refused (E0401).
#[test]
fn test_file_may_not_name_an_internal_class_of_another_package() {
    let project = cli_common::fixture_project();
    let write = |path: &str, text: &str| {
        let file = project.path().join(path);
        std::fs::create_dir_all(file.parent().unwrap()).unwrap();
        std::fs::write(file, text).unwrap();
    };
    write(
        "tokens/beamtalk.toml",
        "[package]\nname = \"tokens\"\nversion = \"0.1.0\"\n",
    );
    write(
        "tokens/src/TokenBuffer.bt",
        "internal Value subclass: TokenBuffer\n  data => nil\n",
    );
    let manifest = std::fs::read_to_string(project.path().join("beamtalk.toml")).unwrap();
    write(
        "beamtalk.toml",
        &format!("{manifest}tokens = {{ path = \"tokens\" }}\n"),
    );
    write(
        "test/ForeignTest.bt",
        "TestCase subclass: ForeignTest\n\n  testData => self assert: TokenBuffer new data equals: nil\n",
    );

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        // miette wraps the message to the terminal's width.
        .stderr(contains(
            "Class 'TokenBuffer' is internal to package 'tokens'",
        ));
}

/// BT-7268: `test .` in a project doesn't run the tests of a project kept in a
/// folder below it, nor build its sources into the project, whether
/// `.gitignore` names that folder or not. Without a `src/`, the project is
/// built from its whole folder; there the nested project also holds a copy of
/// `Aa`, as a clone of the project would.
#[test]
fn test_dot_skips_a_nested_project_bt_7268() {
    for (with_gitignore, with_src) in [(false, true), (true, true), (false, false), (true, false)] {
        let project = tempfile::tempdir().unwrap();
        cli_common::write_outer_with_nested_project(project.path(), with_gitignore);
        if !with_src {
            let aa = std::fs::read_to_string(project.path().join("src/Aa.bt")).unwrap();
            std::fs::remove_dir_all(project.path().join("src")).unwrap();
            std::fs::write(project.path().join("Aa.bt"), &aa).unwrap();
            std::fs::write(project.path().join(".factory/other/src/Aa.bt"), &aa).unwrap();
        }
        cli_common::beamtalk()
            .current_dir(project.path())
            .args(["test", ".", "--quiet"])
            .assert()
            .success()
            .stdout(contains("1 passed"))
            .stdout(contains("0 failed"))
            .stdout(contains("BbTest").not())
            .stdout(contains("Building package 'other'").not());
    }
}

/// BT-7268: a nested project named, or run from inside, is still tested.
#[test]
fn test_names_a_nested_project_directly_bt_7268() {
    let project = tempfile::tempdir().unwrap();
    cli_common::write_outer_with_nested_project(project.path(), false);
    let inner = project.path().join(".factory/other");
    for (dir, args) in [
        (
            project.path(),
            ["test", ".factory/other", "--quiet"].as_slice(),
        ),
        (inner.as_path(), ["test", "--quiet"].as_slice()),
        (inner.as_path(), ["test", ".", "--quiet"].as_slice()),
    ] {
        cli_common::beamtalk()
            .current_dir(dir)
            .args(args)
            .assert()
            .success()
            .stdout(contains("1 passed"))
            .stdout(contains("0 failed"));
    }
}

#[test]
fn test_no_tests_found_succeeds() {
    let project = cli_common::fixture_project();
    // Remove the only test file to exercise the "no tests" path.
    std::fs::remove_file(project.path().join("test/GreeterTest.bt")).unwrap();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stdout(contains("No tests found"));
}

/// A test file with a syntax error (BT-4304). Before the fix, discovery
/// dropped the parse diagnostics, so this read as "No tests found", exit 0.
const BROKEN_TEST_SOURCE: &str = "// Copyright 2026 James Casey\n\
     // SPDX-License-Identifier: Apache-2.0\n\
     \n\
     TestCase subclass: BrokenTest\n\
     \n\
     \x20\x20testBroken => self assert: (1 + ) equals: 3\n";

#[test]
fn test_single_file_with_parse_error_fails_with_diagnostics() {
    let project = cli_common::fixture_project();
    std::fs::remove_file(project.path().join("test/GreeterTest.bt")).unwrap();
    std::fs::write(
        project.path().join("test/BrokenTest.bt"),
        BROKEN_TEST_SOURCE,
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet", "test/BrokenTest.bt"])
        .assert()
        .failure()
        .stdout(contains("No tests found").not())
        .stderr(contains("Failed to parse test file").and(contains("BrokenTest.bt")));
}

#[test]
fn test_directory_with_one_unparsable_file_fails() {
    let project = cli_common::fixture_project();
    // GreeterTest.bt still parses; the broken file must not be skipped.
    std::fs::write(
        project.path().join("test/BrokenTest.bt"),
        BROKEN_TEST_SOURCE,
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stderr(contains("Failed to parse test file").and(contains("BrokenTest.bt")));
}

#[test]
fn test_script_runs_btscript_files() {
    // test-script reads `.btscript` files and asserts on `// =>` annotations.
    // Synthesize a tiny one in the fixture project to keep the test hermetic.
    let project = cli_common::fixture_project();
    let script_dir = project.path().join("scripts");
    std::fs::create_dir_all(&script_dir).unwrap();
    let script = script_dir.join("smoke.btscript");
    std::fs::write(
        &script,
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         3 + 4\n\
         // => 7\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test-script", "--quiet"])
        .arg(&script)
        .assert()
        .success()
        .stdout(contains("1 passed").or(contains("0 failed")));
}

#[test]
fn test_script_fails_on_assertion_mismatch() {
    let project = cli_common::fixture_project();
    let script_dir = project.path().join("scripts");
    std::fs::create_dir_all(&script_dir).unwrap();
    let script = script_dir.join("bad.btscript");
    std::fs::write(
        &script,
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         3 + 4\n\
         // => 99\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test-script", "--quiet"])
        .arg(&script)
        .assert()
        .failure();
}

/// BT-3673: `beamtalk test` indexes the package `src/` itself; a typed call
/// (from a test class) to a trait-provided method on a `src/` class whose
/// trait lives in another `src/` file must not report "does not understand".
#[test]
fn test_resolves_cross_file_trait_provided_method_bt_3673() {
    let project = cli_common::fixture_project();
    cli_common::write_cross_file_trait_sources(&project.path().join("src"));
    std::fs::write(
        project.path().join("test/WidgetTagTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: WidgetTagTest\n\
         \n\
         \x20\x20describe: w :: Widget -> String => w tag\n\
         \x20\x20broken: w :: Widget => w bogus\n\
         \x20\x20testTag => self assert: 1 equals: 1\n",
    )
    .unwrap();

    let output = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .output()
        .unwrap();
    let all = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(
        all.contains("does not understand 'bogus'"),
        "control: `bogus` must be reported as DNU, got:\n{all}"
    );
    assert!(
        !all.contains("does not understand 'tag'"),
        "provided method `tag` must resolve on a cross-file trait user, got:\n{all}"
    );
}

/// BT-4446: `beamtalk test` must pre-load the package's `src/` protocols
/// as `beamtalk build` does, so a test file resolves `P class` (ADR 0144)
/// against the protocol's `class` requirements. Before, the protocol was
/// unknown in test compilation and `g :: Salutation class := Bonjour` failed as
/// a plain type mismatch under `--warnings-as-errors`.
#[test]
fn test_file_resolves_src_protocol_metatype_bt_4446() {
    let project = cli_common::fixture_project();
    let header = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";
    std::fs::write(
        project.path().join("src/salutation.bt"),
        format!("{header}Protocol define: Salutation\n  class greet: n :: Integer -> String\n"),
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/bonjour.bt"),
        format!(
            "{header}sealed Object subclass: Bonjour\n  \
             class sealed greet: n :: Integer -> String => \"bonjour {{n printString}}\"\n"
        ),
    )
    .unwrap();
    std::fs::write(
        project.path().join("test/SalutationTest.bt"),
        format!(
            "{header}TestCase subclass: SalutationTest\n\
             \n\
             \x20\x20run: g :: Salutation class -> String => g greet: 1\n\
             \n\
             \x20\x20testArgument => self assert: (self run: Bonjour) equals: \"bonjour 1\"\n\
             \n\
             \x20\x20testLocal =>\n\
             \x20\x20\x20\x20g :: Salutation class := Bonjour\n\
             \x20\x20\x20\x20self assert: (g greet: 2) equals: \"bonjour 2\"\n"
        ),
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet", "--warnings-as-errors"])
        .assert()
        .success()
        .stdout(contains("0 failed"));
}

/// BT-4152: `beamtalk test` emits fixture modules unqualified
/// (`bt@<stem>`) while stamping the fixture's own class with
/// `package = Some(current_package)`. A sealed fixture Value whose
/// methods send to `self` (or to a same-class-typed parameter) must
/// direct-call the emitted module — not the never-emitted
/// `bt@<package>@<class>`, which raised `Undefined function` at runtime.
#[test]
fn test_sealed_fixture_value_self_sends_dispatch_bt_4152() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("test/fixtures")).unwrap();
    std::fs::write(
        project.path().join("test/fixtures/sealed_counter.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         sealed Value subclass: SealedCounter\n\
         \x20\x20field: count :: Integer = 21\n\
         \n\
         \x20\x20doubled -> Integer => self count + self count\n\
         \n\
         \x20\x20plus: other :: SealedCounter -> Integer =>\n\
         \x20\x20\x20\x20self count + other count\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("test/SealedCounterTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: SealedCounterTest\n\
         \n\
         \x20\x20testSelfSend =>\n\
         \x20\x20\x20\x20c := SealedCounter new\n\
         \x20\x20\x20\x20self assert: c doubled equals: 42\n\
         \n\
         \x20\x20testTypedParamSend =>\n\
         \x20\x20\x20\x20c := SealedCounter new\n\
         \x20\x20\x20\x20self assert: (c plus: SealedCounter new) equals: 42\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stdout(contains("3 passed"))
        .stdout(contains("0 failed"));
}

/// BT-4094: a test class calling a `sealed` dependency-package class method
/// must compile the call against `bt@<package>@<module>`, as `src/` and
/// fixtures do — not the `bt@<snake>` heuristic, which fails at runtime
/// with `Undefined function`.
///
/// Each test file compiles against its own package's class index, which
/// used to omit dependency classes (only the merged, fixture-facing index
/// had them), so the direct-call table resolved e.g. `Catalina start:` to
/// `bt@catalina:'class_start:'` instead of `bt@catalina@catalina`.
///
/// Uses a `path` dependency so the test is hermetic (no network access).
#[test]
fn test_file_calls_sealed_dependency_class_method_bt_4094() {
    let project = cli_common::fixture_project();
    let root = project.path();

    // Dependency package exposing a sealed class with nullary and keyword
    // class methods (mirroring `ServerConfig optionNames` / `Catalina start:`).
    std::fs::create_dir_all(root.join("depkit/src")).unwrap();
    std::fs::write(
        root.join("depkit/beamtalk.toml"),
        "# Copyright 2026 James Casey\n\
         # SPDX-License-Identifier: Apache-2.0\n\
         \n\
         [package]\n\
         name = \"depkit\"\n\
         version = \"0.1.0\"\n\
         \n\
         [dependencies]\n",
    )
    .unwrap();
    std::fs::write(
        root.join("depkit/src/DepWidget.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         sealed Object subclass: DepWidget\n\
         \x20\x20class sealed answer => 42\n\
         \x20\x20class sealed double: n => n + n\n",
    )
    .unwrap();

    // Depend on it from the fixture project via a relative path.
    let manifest = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
    assert!(
        manifest.ends_with("[dependencies]\n"),
        "fixture manifest shape changed; update this test's append"
    );
    std::fs::write(
        root.join("beamtalk.toml"),
        format!("{manifest}depkit = {{ path = \"depkit\" }}\n"),
    )
    .unwrap();

    std::fs::write(
        root.join("test/DepProbeTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: DepProbeTest\n\
         \n\
         \x20\x20testAnswer => self assert: DepWidget answer equals: 42\n\
         \x20\x20testDouble => self assert: (DepWidget double: 21) equals: 42\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(root)
        .args(["test", "--quiet"])
        .assert()
        .success()
        // GreeterTest (1) + DepProbeTest (2).
        .stdout(contains("3 passed"))
        .stdout(contains("0 failed"));
}

/// BT-4022: `beamtalk test` must agree with `build`/`lint` — an FFI call
/// in a test file to the package's own `native/*.erl` module must not warn
/// `Unknown Erlang module`, while a genuinely unknown module still does.
/// The native call is executed (proving the module resolves at runtime);
/// the unknown call sits in a never-invoked helper so the suite still
/// passes while analysis still checks it.
#[test]
fn test_knows_own_native_module_but_warns_on_unknown() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("native")).expect("mkdir native");
    std::fs::write(
        project.path().join("native/my_nif.erl"),
        "%% Copyright 2026 James Casey\n\
         %% SPDX-License-Identifier: Apache-2.0\n\
         -module(my_nif).\n\
         -moduledoc \"Fixture native module for the BT-4022 test.\".\n\
         -export([ping/0]).\n\
         -doc \"Returns `pong`.\".\n\
         ping() -> pong.\n",
    )
    .expect("write native/my_nif.erl");
    std::fs::write(
        project.path().join("test/NativeFfiTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: NativeFfiTest\n\
         \n\
         \x20\x20probeUnknown => Erlang definitely_unknown_xyz ping\n\
         \n\
         \x20\x20testNative => self assert: (Erlang my_nif ping) equals: #pong\n",
    )
    .expect("write test/NativeFfiTest.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stderr(contains("Unknown Erlang module `definitely_unknown_xyz`"))
        .stderr(contains("Unknown Erlang module `my_nif`").not());
}

/// BT-7218: a method whose body is `self delegate` below `@expect` directives
/// still runs its backing function, on both sides of a `native:` Object and in
/// a `native:` Actor. Its parameters are not reported unused, the constructor
/// warning is suppressed, and a directive that matches nothing is stale.
#[test]
fn test_delegates_below_an_expect_directive_bt_7218() {
    let project = cli_common::copied_fixture_project(
        "crates/beamtalk-cli/tests/fixtures/expect_delegate_package",
    );
    cli_common::beamtalk()
        .current_dir(project.path())
        .arg("test")
        .assert()
        .success()
        .stdout(contains("4 passed").and(contains("0 failed")))
        .stderr(contains("stale @expect type \"matches nothing\""))
        .stderr(contains("class_method_process_resource").not())
        .stderr(contains("ends with the caller").not())
        .stderr(contains("creates a resource").not())
        .stderr(contains("Unused parameter").not());
}

/// BT-4723: `beamtalk test <file>` / `<dir>` for a test nested below `test/`
/// must compile the package's `test/fixtures/`, as a full run does, including
/// when the test still carries the deprecated `// @load test/fixtures/...`
/// directive (warns, no module-collision error). The `class_not_found` naming
/// is covered by `beamtalk_class_dispatch_tests`.
#[test]
fn test_scoped_run_loads_package_fixtures_bt_4723() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("test/fixtures")).unwrap();
    std::fs::create_dir_all(project.path().join("test/sub")).unwrap();
    std::fs::write(
        project.path().join("test/fixtures/scoped_fixture.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         sealed Value subclass: ScopedFixture\n\
         \x20\x20field: n :: Integer = 7\n\
         \n\
         \x20\x20seven -> Integer => self n\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("test/sub/ScopedFixtureTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: ScopedFixtureTest\n\
         \n\
         \x20\x20testUsesFixture =>\n\
         \x20\x20\x20\x20self assert: ScopedFixture new seven equals: 7\n",
    )
    .unwrap();

    for target in ["test/sub/ScopedFixtureTest.bt", "test/sub"] {
        cli_common::beamtalk()
            .current_dir(project.path())
            .args(["test", "--quiet", target])
            .assert()
            .success()
            .stdout(contains("1 passed"))
            .stdout(contains("0 failed"));
    }
}

/// BT-4723: a scoped run whose test still uses the deprecated `@load` of a file
/// under the package's `test/fixtures` warns instead of bailing with a
/// module-name collision.
#[test]
fn test_scoped_run_with_load_directive_into_fixtures_bt_4723() {
    let project = cli_common::fixture_project();
    std::fs::create_dir_all(project.path().join("test/fixtures")).unwrap();
    std::fs::create_dir_all(project.path().join("test/sub")).unwrap();
    std::fs::write(
        project.path().join("test/fixtures/loaded_fixture.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         sealed Value subclass: LoadedFixture\n\
         \x20\x20field: n :: Integer = 9\n\
         \n\
         \x20\x20nine -> Integer => self n\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("test/sub/LoadedFixtureTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         // @load test/fixtures/loaded_fixture.bt\n\
         \n\
         TestCase subclass: LoadedFixtureTest\n\
         \n\
         \x20\x20testUsesFixture =>\n\
         \x20\x20\x20\x20self assert: LoadedFixture new nine equals: 9\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet", "test/sub/LoadedFixtureTest.bt"])
        .assert()
        .success()
        .stdout(contains("1 passed"))
        .stdout(contains("0 failed"));
}

/// A failing test whose stack is deeper than the default 3 frames.
fn write_deep_failure(project: &std::path::Path) {
    std::fs::write(
        project.join("test/DeepFailTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: DeepFailTest\n\
         \n\
         \x20\x20testDeep => #(1, 2, 3) do: [:each | Error signal: \"deep boom\"]\n",
    )
    .unwrap();
}

/// BT-4821: `--raw-mfa` lists each frame with its raw `module:function/arity`
/// beside the display name; the default output has none and names the switch
/// when frames were left out. (Failure details go to stderr.)
#[test]
fn test_raw_mfa_shows_raw_frames_bt_4821() {
    let project = cli_common::fixture_project();
    write_deep_failure(project.path());

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stderr(contains("deep boom"))
        .stderr(contains("  [bt@").not())
        .stderr(contains("frames hidden; --raw-mfa shows all)"));

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet", "--raw-mfa"])
        .assert()
        .failure()
        .stderr(contains("deep boom"))
        .stderr(contains(
            "[bt@cli_subprocess_fixture@test@deep_fail_test:__method_testDeep/1]",
        ))
        .stderr(contains("[beamtalk_test_case:run_test_method_body/4]"))
        .stderr(contains("--raw-mfa shows all").not());
}

/// BT-7074: the trace of a failure names the test method once: its own frame is
/// recognised, so no entry without a line is added for it.
#[test]
fn test_failure_trace_names_the_test_method_once() {
    let project = cli_common::fixture_project();
    write_deep_failure(project.path());

    let output = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--format", "json"])
        .output()
        .unwrap();
    let report: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    let frames = report["classes"]
        .as_array()
        .unwrap()
        .iter()
        .flat_map(|class| class["tests"].as_array().unwrap())
        .find(|test| test["name"] == "testDeep")
        .unwrap()["frames"]
        .as_array()
        .unwrap();
    let functions: Vec<_> = frames
        .iter()
        .filter(|frame| frame["selector"] == "testDeep" && frame["block"] == false)
        .map(|frame| &frame["function"])
        .collect();
    assert_eq!(functions, ["__method_testDeep"], "{frames:#?}");
}

/// Writes `native/my_native.erl` and a test that calls `outer/1` through it.
/// `empty_clause` is the body of the `inner([])` clause, the line that fails.
fn write_native_frame_fixture(project: &std::path::Path, empty_clause: &str) {
    std::fs::create_dir_all(project.join("native")).expect("mkdir native");
    std::fs::write(
        project.join("native/my_native.erl"),
        format!(
            "%% Copyright 2026 James Casey\n\
             %% SPDX-License-Identifier: Apache-2.0\n\
             -module(my_native).\n\
             -moduledoc \"Fixture native module for the BT-4822 test.\".\n\
             -export([outer/1]).\n\
             -doc \"Fails one frame down.\".\n\
             outer(X) ->\n\
             \x20\x20\x20\x20Y = inner(X),\n\
             \x20\x20\x20\x20{{ok, Y}}.\n\
             %% Two clauses, so the compiler cannot prove `inner/1` never returns and\n\
             %% turn the call in `outer/1` into a tail call that drops its frame.\n\
             inner([]) -> {empty_clause};\n\
             inner([H | _]) -> H.\n"
        ),
    )
    .expect("write native/my_native.erl");
    std::fs::write(
        project.join("test/NativeFrameTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: NativeFrameTest\n\
         \n\
         \x20\x20testNativeFails => Erlang my_native outer: (List new)\n",
    )
    .expect("write test/NativeFrameTest.bt");
}

/// BT-4822 (ADR 0139 decision 3): Erlang code a Beamtalk package ships in
/// `native/*.erl` is written by a person, so its frames show in the default
/// trace as `module:function/arity (file:line)`, while OTP plumbing stays hidden
/// and no compiler-made name (`bt@...`) appears.
#[test]
fn test_native_package_frames_show_in_default_trace_bt_4822() {
    let project = cli_common::fixture_project();
    write_native_frame_fixture(project.path(), "erlang:error({boom, 1})");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stderr(contains("my_native:outer/1 (native/my_native.erl:"))
        .stderr(contains("my_native:inner/1 (native/my_native.erl:"))
        .stderr(contains("NativeFrameTest>>testNativeFails"))
        .stderr(contains("bt@").not())
        .stderr(contains("beamtalk_test_case:").not())
        .stderr(contains("beamtalk_erlang_proxy:").not());
}

/// BT-4838: `badarg` (and `badarith`, `function_clause`) from FFI code take the
/// specific `type_error` path, which used to raise with a fresh stack and lose
/// the Erlang frame that failed. The `badarg` variant of the test above.
#[test]
fn test_native_badarg_frames_show_in_default_trace_bt_4838() {
    let project = cli_common::fixture_project();
    write_native_frame_fixture(project.path(), "hd(not_a_list_at_runtime([]))");
    let native = project.path().join("native/my_native.erl");
    let mut src = std::fs::read_to_string(&native).unwrap();
    src.push_str("not_a_list_at_runtime(X) -> X.\n");
    std::fs::write(&native, src).unwrap();

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stderr(contains("Type error"))
        .stderr(contains("my_native:inner/1 (native/my_native.erl:"))
        .stderr(contains("my_native:outer/1 (native/my_native.erl:"))
        .stderr(contains("NativeFrameTest>>testNativeFails"))
        .stderr(contains("bt@").not())
        .stderr(contains("beamtalk_erlang_proxy:").not());
}

/// BT-4850: a `TestCase` that calls an actor which raises shows the actor's
/// raise-site frames (`Class>>selector (file.bt:N)`), as `beamtalk run` does, then
/// the test method; no compiler-made name appears. Covers an Erlang failure and a
/// does-not-understand raised inside the actor.
#[test]
fn test_actor_raise_site_frames_show_in_the_failure_bt_4850() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Boomer.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Actor subclass: Boomer\n\
         \n\
         \x20\x20boom =>\n\
         \x20\x20\x20\x20x := Erlang maps get: #missing from: (Dictionary new).\n\
         \x20\x20\x20\x20x\n\
         \n\
         \x20\x20boomDnu =>\n\
         \x20\x20\x20\x20self noSuchThing.\n\
         \x20\x20\x20\x201\n",
    )
    .expect("write src/Boomer.bt");
    std::fs::write(
        project.path().join("test/BoomerTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: BoomerTest\n\
         \n\
         \x20\x20testBoom =>\n\
         \x20\x20\x20\x20b := Boomer spawn.\n\
         \x20\x20\x20\x20b boom\n\
         \n\
         \x20\x20testBoomDnu =>\n\
         \x20\x20\x20\x20b := Boomer spawn.\n\
         \x20\x20\x20\x20b boomDnu\n",
    )
    .expect("write test/BoomerTest.bt");

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .failure()
        .stderr(contains("  at maps:get/2"))
        .stderr(contains("  at Boomer>>boom (src/Boomer.bt:7)"))
        .stderr(contains("  at Boomer>>boomDnu (src/Boomer.bt:11)"))
        .stderr(contains("BoomerTest>>testBoom"))
        .stderr(contains("BoomerTest>>testBoomDnu"))
        .stderr(contains("Boomer>>dispatch").not())
        .stderr(contains("bt@").not());
}

/// BT-5196: the deprecated `--full-traces` alias is gone (BT-4821 renamed it
/// `--raw-mfa`); the new flag is documented and the old one is rejected.
#[test]
fn test_full_traces_alias_is_removed_bt_5196() {
    cli_common::beamtalk()
        .args(["test", "--quiet", "--full-traces"])
        .assert()
        .failure()
        .stderr(contains("unexpected argument '--full-traces'"));

    cli_common::beamtalk()
        .args(["test", "--help"])
        .assert()
        .success()
        .stdout(contains("--raw-mfa"))
        .stdout(contains("--full-traces").not());
}

/// BT-6061: `beamtalk test --profile` prints the table of the methods the run
/// spent its time in, after the results.
#[test]
fn test_profile_prints_the_slowest_methods_table() {
    let project = cli_common::fixture_project();
    cli_common::add_actor_test(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet", "--profile"])
        .assert()
        .success()
        .stdout(contains("1 failed").not())
        .stdout(contains("Profile: "))
        .stdout(contains(" ms wall"))
        .stdout(contains("method"))
        .stdout(contains("total us"))
        .stdout(contains("Pinger>>ping"));
}

/// Without `--profile` the run is not profiled: no table.
#[test]
fn test_without_profile_prints_no_table() {
    let project = cli_common::fixture_project();
    cli_common::add_actor_test(project.path());
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stdout(contains("Profile: ").not())
        .stdout(contains("Pinger>>ping").not());
}

/// Writes `source`, with the licence header, to `path` under `root`.
fn write_bt(root: &std::path::Path, path: &str, source: &str) {
    let path = root.join(path);
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(
        path,
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n{source}"
        ),
    )
    .unwrap();
}

/// A fixture project whose test classes reach `TestCase` through shared base
/// classes declared in other test files (BT-6694). `aleaf_test.bt` sorts before
/// its base.
fn base_class_project() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    let root = project.path();
    std::fs::remove_file(root.join("test/GreeterTest.bt")).unwrap();
    write_bt(
        root,
        "test/aleaf_test.bt",
        "ZBaseTest subclass: ALeafTest\n  testLeaf => self assert: self helper equals: 7\n",
    );
    write_bt(
        root,
        "test/zbase_test.bt",
        "TestCase subclass: ZBaseTest\n  helper => 7\n  testBase => self assert: true\n",
    );
    // A base with only helpers, an intermediate one, and a leaf below them.
    write_bt(
        root,
        "test/support/bare_base_test.bt",
        "TestCase subclass: BareBaseTest\n  field: n = 3\n  helper => self.n\n",
    );
    write_bt(
        root,
        "test/support/bare_mid_test.bt",
        "BareBaseTest subclass: BareMidTest\n  twice => self helper * 2\n",
    );
    write_bt(
        root,
        "test/sub/bare_leaf_test.bt",
        "BareMidTest subclass: BareLeafTest\n  testBare => self assert: self twice equals: 6\n",
    );
    project
}

#[test]
fn test_runs_subclass_of_base_class_in_another_test_file() {
    let project = base_class_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test"])
        .assert()
        .success()
        // ALeafTest runs its own test and the inherited one; the bases holding
        // only helpers are not run.
        .stdout(contains("ALeafTest: 2 tests, 2 passed"))
        .stdout(contains("ZBaseTest: 1 tests, 1 passed"))
        .stdout(contains("BareLeafTest: 1 tests, 1 passed"))
        .stdout(contains("BareBaseTest").not())
        .stdout(contains("BareMidTest").not())
        .stdout(contains("4 tests, 4 passed, 0 failed"));
}

#[test]
fn test_scoped_run_loads_base_classes_from_other_test_files() {
    let project = base_class_project();
    for (path, expected) in [
        ("test/aleaf_test.bt", "2 tests, 2 passed, 0 failed"),
        ("test/sub", "1 tests, 1 passed, 0 failed"),
    ] {
        cli_common::beamtalk()
            .current_dir(project.path())
            .args(["test", path])
            .assert()
            .success()
            .stdout(contains(expected));
    }
}

#[test]
fn test_runs_subclass_of_dependency_test_base_class() {
    let dir = tempfile::tempdir().unwrap();
    write_bt(
        dir.path(),
        "dep/src/DepBase.bt",
        "TestCase subclass: DepBase\n  testInherited => self assert: true\n",
    );
    std::fs::write(
        dir.path().join("dep/beamtalk.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    write_bt(
        dir.path(),
        "app/test/FromDepTest.bt",
        "DepBase subclass: FromDepTest\n  testOwn => self assert: true\n",
    );
    std::fs::write(
        dir.path().join("app/beamtalk.toml"),
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n\
         [dependencies]\ndep = { path = \"../dep\" }\n",
    )
    .unwrap();

    cli_common::beamtalk()
        .current_dir(dir.path().join("app"))
        .args(["test"])
        .assert()
        .success()
        .stdout(contains("FromDepTest: 2 tests, 2 passed"));
}

/// Runs `beamtalk` with `args` in `project`, with a UTF-8 locale and with
/// `LC_ALL=C`, and returns both outputs (stdout, then stderr).
#[cfg(unix)]
fn outputs_in_two_locales(project: &std::path::Path, args: &[&str]) -> [String; 2] {
    ["C.UTF-8", "C"].map(|locale| {
        let output = cli_common::beamtalk()
            .current_dir(project)
            .env("LC_ALL", locale)
            .args(args)
            .output()
            .unwrap();
        String::from_utf8([output.stdout, output.stderr].concat()).expect("UTF-8")
    })
}

/// BT-6945: the text of a failure reaches the user as it is, as text and as
/// JSON, whatever the locale. It used to be encoded as UTF-8 twice.
#[cfg(unix)]
#[test]
fn test_failure_keeps_non_ascii_text_bt_6945() {
    let project = cli_common::fixture_project();
    write_bt(
        project.path(),
        "test/accent_test.bt",
        "TestCase subclass: AccentTest\n  testText => self assert: \"é日本\" equals: \"è\"\n",
    );
    for args in [&["test"][..], &["test", "--format", "json"]] {
        for output in outputs_in_two_locales(project.path(), args) {
            assert!(
                output.contains("Expected è, got é日本"),
                "{args:?}: {output}"
            );
        }
    }
}

/// BT-6945: a file that cannot be written fails the build with its path, also
/// in a directory with a name outside Latin-1. The compile worker crashed on
/// that path and the build waited for it for ever.
#[cfg(unix)]
#[test]
fn build_error_names_a_file_in_a_non_latin1_directory_bt_6945() {
    let dir = tempfile::tempdir().unwrap();
    let project = dir.path().join("日本");
    // A file name has at most 255 bytes: `<module>.beam` fits, but not the longer
    // name under which the worker stages it.
    let long = format!("F{}", "o".repeat(239));
    write_bt(
        &project,
        &format!("src/{long}.bt"),
        &format!("Object subclass: {long}\n\n  class a -> Integer => 1\n"),
    );
    std::fs::write(
        project.join("beamtalk.toml"),
        "[package]\nname = \"jp\"\nversion = \"0.1.0\"\n",
    )
    .unwrap();
    // miette wraps long lines, so compare without white space, and without the
    // bar that it puts before a continued line.
    let compact = |output: &str| -> String {
        output
            .chars()
            .filter(|c| !c.is_whitespace() && *c != '│')
            .collect()
    };
    for output in outputs_in_two_locales(&project, &["build"]) {
        let text = compact(&output);
        assert!(text.contains("日本/_build/dev/ebin/bt@jp@f"), "{output}");
        assert!(text.contains("enametoolong"), "{output}");
    }
}

/// BT-7325: the CLI moves a beam into place, and names the one that it cannot.
#[cfg(unix)]
#[test]
fn build_error_names_a_beam_that_cannot_be_replaced() {
    let project = cli_common::fixture_project();
    let beam = "_build/dev/ebin/bt@cli_subprocess_fixture@stuck.beam";
    write_bt(
        project.path(),
        "src/Stuck.bt",
        "Object subclass: Stuck\n\n  class a -> Integer => 1\n",
    );
    std::fs::create_dir_all(project.path().join(beam)).unwrap();
    for output in outputs_in_two_locales(project.path(), &["build"]) {
        let text: String = output.split_whitespace().collect();
        assert!(
            text.contains(&format!("Failedtowrite'./{beam}'")),
            "{output}"
        );
        assert!(text.contains("Isadirectory"), "{output}");
    }
}

/// BT-6945: as above for `test-script`: the expression, both values and the
/// text of a crash.
#[cfg(unix)]
#[test]
fn test_script_failure_keeps_non_ascii_text_bt_6945() {
    let project = cli_common::fixture_project();
    write_bt(
        project.path(),
        "accent.btscript",
        "\"é日本\"\n// => è\n\nError signal: \"ü語\"\n// => 1\n",
    );
    for output in outputs_in_two_locales(project.path(), &["test-script", "accent.btscript"]) {
        for text in ["`\"é日本\"`", "expected: è\n", "got:      é日本\n", "ü語"] {
            assert!(output.contains(text), "no {text}: {output}");
        }
    }
}
