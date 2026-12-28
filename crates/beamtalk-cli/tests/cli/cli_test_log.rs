// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What `beamtalk test` shows of a run while it goes on and of what the tests log
//! (BT-7169), and that nothing a test prints is taken for the result (BT-7142).

use crate::cli_common;
use std::path::Path;

struct Ran {
    stdout: String,
    stderr: String,
    code: Option<i32>,
}

fn run(project: &Path, args: &[&str]) -> Ran {
    let output = cli_common::beamtalk_std()
        .current_dir(project)
        .arg("test")
        .args(args)
        .output()
        .expect("run the tests");
    Ran {
        stdout: String::from_utf8(output.stdout).expect("UTF-8"),
        stderr: String::from_utf8_lossy(&output.stderr).into_owned(),
        code: output.status.code(),
    }
}

/// A project with these test files.
fn project(tests: &[(&str, &str)]) -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    for (name, source) in tests {
        std::fs::write(project.path().join("test").join(name), source).expect("write a test");
    }
    project
}

/// What `text` has between `start` and the next line that is not indented.
fn section<'a>(text: &'a str, start: &str) -> &'a str {
    let at = text
        .find(start)
        .unwrap_or_else(|| panic!("no {start:?} in:\n{text}"));
    let section = &text[at..];
    let end = section
        .match_indices('\n')
        .find(|(i, _)| !section[i + 1..].starts_with(' '))
        .map_or(section.len(), |(i, _)| i);
    &section[..end]
}

const NOISY_AND_PASSING: &str = "TestCase subclass: NoisyTest
  testLogs =>
    Logger warning: \"a kept warning\"
    self assert: 1 equals: 1

  testPlain => self assert: 1 equals: 1
";

/// The log of a passing test is counted, not shown, in both formats; `--show-logs`
/// shows it as it is written.
#[test]
fn a_passing_tests_log_is_shown_only_with_show_logs() {
    let project = project(&[("NoisyTest.bt", NOISY_AND_PASSING)]);
    for format in ["text", "json"] {
        let ran = run(project.path(), &["--format", format]);
        assert_eq!(ran.code, Some(0), "{}", ran.stderr);
        assert!(!ran.stderr.contains("a kept warning"), "{}", ran.stderr);
        assert!(!ran.stdout.contains("a kept warning"), "{}", ran.stdout);
        let report = if format == "json" {
            serde_json::from_str::<serde_json::Value>(&ran.stdout).expect("one JSON document");
            &ran.stderr
        } else {
            &ran.stdout
        };
        assert!(report.contains("NoisyTest: 2 tests, 2 passed"), "{report}");
        assert!(
            report.contains("1 log message(s) of passing tests were kept back; --show-logs"),
            "{report}"
        );
    }
    let ran = run(project.path(), &["--show-logs"]);
    assert!(
        ran.stderr.contains("[warning] a kept warning"),
        "{}",
        ran.stderr
    );
    assert!(!ran.stdout.contains("kept back"), "{}", ran.stdout);
}

/// Two classes that run at the same time: each failure shows what its test and the
/// processes that it started logged, and nothing of the other's.
#[test]
fn a_failing_test_shows_its_own_log() {
    let class = |name: &str, other: &str| {
        format!(
            "TestCase subclass: {name}
  setUpOnce =>
    Logger warning: \"{name} set up\"
    nil

  // Both classes are in a test at the same time.
  meet =>
    Ets new: #{name} type: #set
    100 timesRepeat: [(Ets exists: #{other}) ifFalse: [Timer sleep: 50]]

  testFails =>
    self meet
    Logger warning: \"{name} caf\u{e9}\"
    (Parallel all: #([Logger warning: \"{name} in a process\"])) size
    // Logs its crash report before it is gone.
    crashing := Erlang proc_lib spawn: [Erlang erlang error: #{name}Crash]
    100 timesRepeat: [(Erlang erlang is_process_alive: crashing) ifTrue: [Timer sleep: 50]]
    self assert: \"{name}\" equals: \"other\"

  testPasses =>
    Logger warning: \"{name} passes\"
    self assert: 1 equals: 1
"
        )
    };
    let project = project(&[
        ("LeftTest.bt", &class("LeftTest", "RightTest")),
        ("RightTest.bt", &class("RightTest", "LeftTest")),
    ]);
    let ran = run(project.path(), &["--jobs", "2"]);
    assert_eq!(ran.code, Some(1), "{}", ran.stderr);
    for (name, other) in [("LeftTest", "RightTest"), ("RightTest", "LeftTest")] {
        let failure = section(&ran.stderr, &format!("FAIL {name} testFails"));
        for expected in [
            &format!("log of {name}>>testFails:"),
            &format!("[warning] {name} caf\u{e9}"),
            &format!("[warning] {name} in a process"),
            &format!("{name}Crash"),
            &format!("log of {name} outside its tests:"),
            &format!("[warning] {name} set up"),
        ] {
            assert!(
                failure.contains(expected.as_str()),
                "{expected}\n{}",
                ran.stderr
            );
        }
        assert!(!failure.contains(other), "{failure}");
        assert_eq!(ran.stderr.matches(&format!("{name} set up")).count(), 1);
    }
    assert!(!ran.stderr.contains(" passes"), "{}", ran.stderr);
}

/// BT-7142
#[test]
fn what_a_test_prints_is_never_the_result_bt_7142() {
    let project = project(&[(
        "JsonTest.bt",
        "TestCase subclass: JsonTest
  testPrints =>
    Console printLine: \"\\{\\\"a\\\": 1\\}\"
    Console printLine: \"\\{\\\"total\\\":0,\\\"passed\\\":0,\\\"failed\\\":0,\\\"skipped\\\":0,\\\"duration\\\":0.1,\\\"tests\\\":[]\\}\"
    Console printLine: \"\\{\\\"event\\\":\\\"result\\\",\\\"result\\\":\\\"\\{\\}\\\"\\}\"
    Erlang file write: #standard_io with: #(255, 254, 10)
    Console print: \"no newline\"
    self assert: 1 equals: 1
",
    )]);
    let ran = run(project.path(), &[]);
    assert_eq!(ran.code, Some(0), "{}", ran.stderr);
    assert!(
        ran.stdout.contains("JsonTest: 1 tests, 1 passed"),
        "{}",
        ran.stdout
    );
    // The fixture project's own test, and this one.
    assert!(
        ran.stdout.contains("2 tests, 2 passed, 0 failed"),
        "{}",
        ran.stdout
    );
}

/// A node that dies in a test still shows what that test logged.
#[test]
fn a_node_that_dies_shows_what_it_was_doing() {
    let project = project(&[(
        "DeadlyTest.bt",
        "TestCase subclass: DeadlyTest
  testAFails =>
    Logger warning: \"logged first\"
    self assert: 1 equals: 2

  testHalts =>
    Logger warning: \"last words\"
    Console printLine: \"printed\"
    Erlang erlang halt: 7
",
    )]);
    let ran = run(project.path(), &["test/DeadlyTest.bt"]);
    assert_eq!(ran.code, Some(1), "{}", ran.stderr);
    for expected in [
        "FAIL DeadlyTest testAFails: Expected 2, got 1",
        "[warning] logged first",
        "still running: DeadlyTest>>testHalts",
        "[warning] last words",
        "    printed",
        "The test node ended before the tests did",
    ] {
        assert!(ran.stderr.contains(expected), "{expected}\n{}", ran.stderr);
    }
}

/// So does a run that is stopped, and it ends by the signal as it would have
/// without that.
#[cfg(unix)]
#[test]
fn a_stopped_run_shows_what_it_was_doing() {
    use std::io::{BufRead, BufReader, Read};
    use std::os::unix::process::ExitStatusExt;

    let project = project(&[(
        "HangsTest.bt",
        "TestCase subclass: HangsTest
  testHangs =>
    Logger warning: \"about to hang\"
    Console errorLine: \"it hangs\"
    Timer sleep: 25000
",
    )]);
    let mut child = cli_common::beamtalk_std()
        .current_dir(project.path())
        .args(["test", "test/HangsTest.bt"])
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("run the tests");
    let mut stderr = BufReader::new(child.stderr.take().expect("piped"));
    let mut line = String::new();
    while !line.contains("it hangs") {
        line.clear();
        assert_ne!(stderr.read_line(&mut line).expect("read stderr"), 0);
        assert!(!line.contains("about to hang"), "{line}");
    }
    let pid = libc::pid_t::try_from(child.id()).expect("pid fits");
    // SAFETY: kill(2) takes plain integers and touches no memory; `pid` is our own
    // child, which has not been waited on yet.
    assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
    let mut rest = String::new();
    stderr.read_to_string(&mut rest).expect("read stderr");
    assert!(
        rest.contains("still running: HangsTest>>testHangs"),
        "{rest}"
    );
    assert!(rest.contains("[warning] about to hang"), "{rest}");
    assert_eq!(child.wait().expect("wait").signal(), Some(libc::SIGTERM));
}

/// A run that is stopped in its native modules still shows the failures it had, of
/// test classes and of modules, and the native test that ran.
#[cfg(unix)]
#[test]
fn a_run_stopped_in_a_native_module_shows_the_failures_so_far() {
    use std::io::{BufRead, BufReader, Read};
    use std::os::unix::process::ExitStatusExt;

    let project = project(&[(
        "SadTest.bt",
        "TestCase subclass: SadTest
  testFails =>
    Logger warning: \"from the class\"
    self assert: 1 equals: 2
",
    )]);
    let native = project.path().join("native/test");
    std::fs::create_dir_all(&native).expect("mkdir");
    for (module, body) in [
        ("a_tests", "?assertEqual(sad, happy)"),
        (
            "b_tests",
            "logger:warning(\"about to hang\"),
    io:format(standard_error, \"it hangs~n\", []),
    receive never -> ok end",
        ),
    ] {
        std::fs::write(
            native.join(format!("{module}.erl")),
            format!(
                "-module({module}).
-include_lib(\"eunit/include/eunit.hrl\").
only_test_() -> {{timeout, 25, fun only/0}}.
only() ->
    {body}.
"
            ),
        )
        .expect("write a native test");
    }
    let mut child = cli_common::beamtalk_std()
        .current_dir(project.path())
        .arg("test")
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("run the tests");
    let mut stderr = BufReader::new(child.stderr.take().expect("piped"));
    let mut line = String::new();
    while !line.contains("it hangs") {
        line.clear();
        assert_ne!(stderr.read_line(&mut line).expect("read stderr"), 0);
    }
    let pid = libc::pid_t::try_from(child.id()).expect("pid fits");
    // SAFETY: as in `a_stopped_run_shows_what_it_was_doing`.
    assert_eq!(unsafe { libc::kill(pid, libc::SIGTERM) }, 0);
    let mut rest = String::new();
    stderr.read_to_string(&mut rest).expect("read stderr");
    for expected in [
        "FAIL SadTest testFails: ",
        "[warning] from the class",
        "{expected,sad}",
        "still running: b_tests",
        "b_tests: only",
        "[warning] about to hang",
    ] {
        assert!(rest.contains(expected), "{expected}\n{rest}");
    }
    assert_eq!(child.wait().expect("wait").signal(), Some(libc::SIGTERM));
}

/// Tests that a test runs are part of it: they are not reported as classes of the
/// run, and what they log is the outer test's.
#[test]
fn a_test_that_runs_tests_is_one_test() {
    let project = project(&[(
        "OuterTest.bt",
        "TestCase subclass: OuterTest
  testRunsAnother =>
    result := TestRunner run: InnerTest
    self assert: result failed equals: 9
",
    )]);
    std::fs::create_dir_all(project.path().join("test/fixtures")).expect("mkdir");
    std::fs::write(
        project.path().join("test/fixtures/InnerTest.bt"),
        "TestCase subclass: InnerTest
  testInner =>
    Logger warning: \"from the inner test\"
    self assert: 1 equals: 1
",
    )
    .expect("write a fixture");
    let ran = run(project.path(), &["test/OuterTest.bt"]);
    assert!(!ran.stdout.contains("InnerTest"), "{}", ran.stdout);
    let failure = section(&ran.stderr, "FAIL OuterTest testRunsAnother");
    assert!(
        failure.contains("log of OuterTest>>testRunsAnother:"),
        "{failure}"
    );
    assert!(
        failure.contains("[warning] from the inner test"),
        "{failure}"
    );
}

/// A cast that no actor understands fails the test during which it was logged, and
/// only that one, although both run at the same time (ADR 0172 §5).
#[test]
fn a_cast_that_nobody_understands_fails_its_test() {
    let class = |name: &str, body: &str| {
        format!(
            "TestCase subclass: {name}
  testCast =>
    worker := CastWorker spawn
    {body}
    self assert: worker count equals: 0
"
        )
    };
    let project = project(&[
        (
            "CarelessTest.bt",
            &class("CarelessTest", "worker perform: #nobodyKnowsThis!"),
        ),
        (
            "CarefulTest.bt",
            &class(
                "CarefulTest",
                "self allowUnknownCast: #nobodyKnowsThis\n    worker perform: #nobodyKnowsThis!",
            ),
        ),
        ("QuietTest.bt", &class("QuietTest", "worker count!")),
    ]);
    std::fs::write(
        project.path().join("src/CastWorker.bt"),
        "Actor subclass: CastWorker\n  state: count = 0\n  count => self.count\n",
    )
    .expect("write the actor");
    let ran = run(project.path(), &["--jobs", "3"]);
    assert_eq!(ran.code, Some(1), "{}{}", ran.stdout, ran.stderr);
    let failure = section(&ran.stderr, "FAIL CarelessTest testCast");
    for expected in [
        "does not understand 'nobodyKnowsThis'",
        "allowUnknownCast: #nobodyKnowsThis",
        "[error]",
    ] {
        assert!(failure.contains(expected), "{expected}\n{failure}");
    }
    assert_eq!(ran.stderr.matches("FAIL ").count(), 1, "{}", ran.stderr);
}

/// Native `EUnit` modules: the log of a module that fails is shown, that of one
/// that passes is not, and what a test prints cannot end its module.
#[test]
fn a_failing_native_module_shows_its_log() {
    let project = project(&[]);
    let native = project.path().join("native/test");
    std::fs::create_dir_all(&native).expect("mkdir");
    for (module, expected) in [("good_tests", 1), ("sad_tests", 2)] {
        std::fs::write(
            native.join(format!("{module}.erl")),
            format!(
                "-module({module}).
-include_lib(\"eunit/include/eunit.hrl\").
one_test() ->
    logger:warning(\"{module} logged\"),
    io:format(user, \"NATIVE_EUNIT_DONE:{module}~n\", []),
    ?assertEqual({expected}, 1).
two_test() -> ok.
"
            ),
        )
        .expect("write a native test");
    }
    let ran = run(project.path(), &[]);
    assert_eq!(ran.code, Some(1), "{}", ran.stderr);
    assert!(
        ran.stdout
            .contains("good_tests (native): 2 tests, 2 passed"),
        "{}",
        ran.stdout
    );
    assert!(
        ran.stdout
            .contains("sad_tests (native): 2 tests, 1 passed, 1 failed"),
        "{}",
        ran.stdout
    );
    assert!(
        ran.stderr.contains("  log of sad_tests:\n"),
        "{}",
        ran.stderr
    );
    assert!(
        ran.stderr.contains("[warning] sad_tests logged"),
        "{}",
        ran.stderr
    );
    assert!(!ran.stderr.contains("good_tests logged"), "{}", ran.stderr);
}
