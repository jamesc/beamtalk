// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The colours of `beamtalk test` on a terminal, and none anywhere else (BT-7238).

use crate::cli_common;
use std::path::Path;

/// Three failures: an assertion, an error with a hint, and one that logged an error.
fn project() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("test/ColorTest.bt"),
        "TestCase subclass: ColorTest
  testAssert =>
    self assert: 1 equals: 2
    nil

  testError => (File readAll: \"missing.txt\") unwrap

  testLogs =>
    Logger error: \"it broke\"
    self fail: \"no\"
",
    )
    .expect("write a test");
    project
}

/// The stdout and stderr of `beamtalk test` with pipes.
fn piped(project: &Path, args: &[&str]) -> (String, String) {
    let output = cli_common::beamtalk_std()
        .current_dir(project)
        .arg("test")
        .args(args)
        .output()
        .expect("run the tests");
    let text = |bytes| String::from_utf8(bytes).expect("UTF-8");
    (text(output.stdout), text(output.stderr))
}

/// To a pipe: no codes, an empty line between two failures, and the hint.
#[test]
fn a_pipe_gets_plain_text() {
    let project = project();
    let (stdout, stderr) = piped(project.path(), &[]);
    assert!(
        !stdout.contains('\x1b') && !stderr.contains("\x1b[1;31mFAIL"),
        "{stderr}"
    );
    let assertion = stderr
        .find("FAIL ColorTest testAssert: Expected 2, got 1\n  at ")
        .unwrap_or_else(|| panic!("{stderr}"));
    let error = stderr
        .find("\n\nFAIL ColorTest testError: ")
        .unwrap_or_else(|| panic!("{stderr}"));
    let logs = stderr
        .find("\n\nFAIL ColorTest testLogs: no\n")
        .unwrap_or_else(|| panic!("{stderr}"));
    assert!(assertion < error && error < logs, "{stderr}");
    assert!(stderr[error..logs].contains("\nHint: "), "{stderr}");
    assert!(!stderr.contains("\n\n\n"), "{stderr}");
}

#[cfg(unix)]
mod on_a_terminal {
    use super::{piped, project};
    use crate::cli_common::terminal::shown;

    const FAIL: &str = "\x1b[1;31mFAIL\x1b[0m \x1b[1mColorTest\x1b[0m \x1b[1mtestAssert\x1b[0m: Expected \x1b[32m2\x1b[0m, got \x1b[31m1\x1b[0m\n";

    #[test]
    fn failures_have_colours() {
        let project = project();
        let text = shown(project.path(), r#""$0" test"#, &[]);
        for expected in [
            FAIL,
            // The line that failed, and the place in the test.
            "\x1b[1m    > 3 |     self assert: 1 equals: 2\x1b[0m\n",
            "\x1b[2m      4 |     nil\x1b[0m\n",
            "\n  at ColorTest>>testAssert (test/ColorTest.bt:3)\n",
            "\n\x1b[2m  at TestCase>>",
            "\x1b[0m\x1b[31m[error]\x1b[0m\x1b[2m it broke\x1b[0m\n",
            "4 tests, 1 passed, \x1b[31m3 failed\x1b[0m (",
        ] {
            assert!(text.contains(expected), "no {expected:?} in\n{text:?}");
        }
        let text = shown(project.path(), r#""$0" test test/GreeterTest.bt"#, &[]);
        assert!(text.contains("\x1b[32m1 file(s), 1 tests"), "{text:?}");
    }

    #[test]
    fn the_environment_turns_colour_off() {
        let project = project();
        for env in [("NO_COLOR", "1"), ("TERM", "dumb")] {
            let text = shown(project.path(), r#""$0" test"#, &[env]);
            assert!(text.contains("FAIL ColorTest testAssert: Expected 2, got 1\n"));
            assert!(text.contains(" 3 failed ("), "{text:?}");
        }
    }

    /// Each stream decides for itself.
    #[test]
    fn a_redirected_stream_has_no_colour() {
        let project = project();
        shown(project.path(), r#""$0" test 2>err.txt"#, &[]);
        let errors = std::fs::read_to_string(project.path().join("err.txt")).expect("err.txt");
        assert!(errors.contains("FAIL ColorTest testAssert: Expected 2, got 1\n"));
        let text = shown(project.path(), r#""$0" test >out.txt"#, &[]);
        assert!(text.contains(FAIL), "{text:?}");
        let report = std::fs::read_to_string(project.path().join("out.txt")).expect("out.txt");
        assert!(!report.contains('\x1b'), "{report:?}");
    }

    #[test]
    fn json_has_no_colour() {
        let project = project();
        let text = shown(project.path(), r#""$0" test --format json >out.json"#, &[]);
        assert!(text.contains("FAIL ColorTest testAssert: Expected 2, got 1\n"));
        let json = std::fs::read_to_string(project.path().join("out.json")).expect("out.json");
        let (piped, _) = piped(project.path(), &["--format", "json"]);
        let tests = |json: &str| {
            let json: serde_json::Value = serde_json::from_str(json).expect("one JSON document");
            json["classes"].clone()
        };
        assert!(!json.contains("\\u001b"), "{json}");
        assert_eq!(tests(&json), tests(&piped));
    }
}
