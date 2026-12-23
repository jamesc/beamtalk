// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7004: a program started without an input (a service, a scheduled task,
//! `prog < NUL`) reads end of input, and what it prints afterwards is not lost.
//! On Windows the first read used to end the node's stdout.
//!
//! A release's `eval` and `rpc` are in `cli_release`.

use crate::cli_common;
use std::process::{Command, Output, Stdio};

fn project() -> tempfile::TempDir {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Reader.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Reader\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x20Console printLine: \"before\"\n\
         \x20\x20\x20\x20Console printLine: Console readLine printString\n\
         \x20\x20\x20\x20Console printLine: Console readAll printString\n\
         \x20\x20\x20\x20Console printLine: \"after\"\n\
         \x20\x20\x20\x20Program exit: 3\n",
    )
    .expect("write src/Reader.bt");
    project
}

fn assert_reads_end_of_input(cmd: &mut Command) {
    let output: Output = cmd.stdin(Stdio::null()).output().expect("run the program");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert_eq!(
        stdout.lines().collect::<Vec<_>>(),
        ["before", "nil", "\"\"", "after"],
        "stderr:\n{stderr}"
    );
    assert_eq!(output.status.code(), Some(3), "stderr:\n{stderr}");
}

#[test]
fn run_reads_end_of_input_from_a_null_stdin_bt_7004() {
    let project = project();
    assert_reads_end_of_input(
        cli_common::beamtalk_run_std()
            .current_dir(project.path())
            .args(["Reader", "go"]),
    );
}

/// `beamtalk test` gives its node a null stdin whatever its own is. The node
/// prints the results after the tests, so a read must not cost it stdout.
#[test]
fn a_test_reads_end_of_input_and_the_results_are_reported_bt_7004() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    let tests = project.path().join("test");
    std::fs::create_dir_all(&tests).expect("create test/");
    std::fs::write(
        tests.join("ReaderTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: ReaderTest\n\
         \n\
         \x20\x20testReads =>\n\
         \x20\x20\x20\x20self assert: Console readLine equals: nil\n\
         \x20\x20\x20\x20self assert: Console readAll equals: \"\"\n",
    )
    .expect("write test/ReaderTest.bt");
    let output = cli_common::beamtalk_std()
        .current_dir(project.path())
        .args(["test", "test/ReaderTest.bt"])
        .output()
        .expect("run the tests");
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        stdout.contains("1 tests, 1 passed, 0 failed"),
        "stdout:\n{stdout}\nstderr:\n{stderr}"
    );
    assert_eq!(output.status.code(), Some(0), "stderr:\n{stderr}");
}

#[test]
fn an_escript_reads_end_of_input_from_a_null_stdin_bt_7004() {
    cli_common::require_built_stdlib();
    let project = project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--escript", "--entry", "Reader go", "-o", "out"])
        .assert()
        .success();
    let program = if cfg!(windows) { "out.cmd" } else { "out" };
    assert_reads_end_of_input(&mut Command::new(project.path().join(program)));
}
