// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6953: a reader that hangs up (`beamtalk run … 2>&1 | head -1`) never
//! makes the CLI panic (exit 101). The command does its work and exits with
//! the status it would have had with a reader.
//!
//! Each command runs with a pipe whose read end is already dropped, so its
//! first write fails: nothing here depends on timing.

use crate::cli_common;
use beamtalk_core::build_worker_protocol::COMPILE_ERROR;
use std::io::{BufRead, BufReader, Write};
use std::process::{Command, Output, Stdio};

#[derive(Clone, Copy, Debug)]
enum Closed {
    Stdout,
    Stderr,
    Both,
}

/// A pipe nobody will ever read.
fn closed_pipe() -> Stdio {
    let (reader, writer) = std::io::pipe().expect("pipe");
    drop(reader);
    writer.into()
}

/// Run `cmd` once per [`Closed`] case and check it exits with `status`. The
/// stream that stays open carries no panic.
fn assert_survives(cmd: impl Fn() -> Command, status: i32, check: impl Fn(Closed, &Output)) {
    for closed in [Closed::Stdout, Closed::Stderr, Closed::Both] {
        let mut cmd = cmd();
        cmd.stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        if matches!(closed, Closed::Stdout | Closed::Both) {
            cmd.stdout(closed_pipe());
        }
        if matches!(closed, Closed::Stderr | Closed::Both) {
            cmd.stderr(closed_pipe());
        }
        let output = cmd.output().expect("run beamtalk");
        let text = format!(
            "{}{}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        assert!(!text.contains("panicked"), "{closed:?} closed:\n{text}");
        assert_eq!(
            output.status.code(),
            Some(status),
            "{closed:?} closed:\n{text}"
        );
        check(closed, &output);
    }
}

fn command_in(project: &std::path::Path, args: &[&str]) -> Command {
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    cmd
}

#[test]
fn run_still_runs_the_program_bt_6953() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Marker.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Marker\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x20Console printLine: \"out\"\n\
         \x20\x20\x20\x20Console errorLine: \"err\"\n\
         \x20\x20\x20\x20Console errorLine: \"and again\"\n\
         \x20\x20\x20\x20(File writeAll: \"ran\" contents: \"yes\") unwrap\n\
         \x20\x20\x20\x20Program exit: 3\n",
    )
    .expect("write src/Marker.bt");
    let marker = project.path().join("ran");

    assert_survives(
        || {
            let _ = std::fs::remove_file(&marker);
            command_in(project.path(), &["run", "Marker", "go"])
        },
        3,
        |closed, _| {
            assert!(
                marker.is_file(),
                "{closed:?} closed: the program did not run"
            );
        },
    );
}

#[test]
fn build_still_builds_bt_6953() {
    let project = cli_common::fixture_project();
    assert_survives(
        || command_in(project.path(), &["build", "--force"]),
        0,
        |_, _| {},
    );
}

/// BT-6971: what the Erlang side of a build and of a release's launcher writes
/// to a closed stderr is dropped, and the node ends with the status it would
/// have had. A raise ends it with another.
#[test]
fn a_node_survives_a_closed_stderr_bt_6971() {
    let cases: [(&str, &str, i32); 4] = [
        (
            "warnings of a build",
            "beamtalk_compile_diagnostics:print_warnings(\
             [{\"x.core\", [{none, erl_lint, {unused_var, 'X'}}]}]), halt(7).",
            7,
        ),
        // Nothing to read: the worker ends with 0 once it has answered.
        (
            "a request the build worker refuses",
            "beamtalk_build_worker:main().",
            0,
        ),
        (
            "the usage of a release's eval",
            "beamtalk_release_launcher:eval_main().",
            2,
        ),
        // No `vm.args`: the check refuses to start the release.
        (
            "a release that cannot start",
            "beamtalk_release_launcher:tls_preflight_main().",
            2,
        ),
    ];
    let ebins: Vec<_> =
        std::fs::read_dir(cli_common::project_root().join("runtime/_build/default/lib"))
            .expect("the built runtime")
            .map(|app| app.expect("app").path().join("ebin"))
            .collect();
    for (what, eval, status) in cases {
        let env = beamtalk_cli::env::Env::from_process();
        let mut cmd = beamtalk_process::erl::ErlCommand::program(&env).into_command();
        cmd.arg("-noshell").arg("-pa").args(&ebins);
        let mut child = cmd
            .args(["-eval", eval])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(closed_pipe())
            .spawn()
            .expect("spawn erl");
        let mut stdin = child.stdin.take().expect("stdin");
        // The other nodes may be gone before they read it.
        let _ = stdin.write_all(b"not a request.\n");
        // The worker takes a stdin that ends before the last line of its answer for
        // a dead parent.
        let mut answer = Vec::new();
        for line in BufReader::new(child.stdout.take().expect("stdout")).lines() {
            answer.push(line.expect("read stdout"));
            if answer.last().is_some_and(|line| line == COMPILE_ERROR) {
                break;
            }
        }
        drop(stdin);
        let status_code = child.wait().expect("wait").code();
        assert_eq!(status_code, Some(status), "{what}: {answer:?}");
    }
}

#[test]
fn test_keeps_its_verdict_bt_6953() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    assert_survives(|| command_in(project.path(), &["test"]), 0, |_, _| {});

    std::fs::write(
        project.path().join("test/FailingTest.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         TestCase subclass: FailingTest\n\
         \n\
         \x20\x20testFails => self assert: 1 equals: 2\n",
    )
    .expect("write test/FailingTest.bt");
    assert_survives(|| command_in(project.path(), &["test"]), 1, |_, _| {});
}

#[test]
fn a_listing_and_an_error_end_quietly_bt_6953() {
    let project = cli_common::fixture_project();
    assert_survives(
        || command_in(project.path(), &["deps", "list"]),
        0,
        |_, _| {},
    );
    assert_survives(
        || command_in(project.path(), &["build", "no-such-directory"]),
        1,
        |_, _| {},
    );
}

/// Output that is wanted and cannot be written is not success. `/dev/full`
/// fails every write with `ENOSPC`.
#[cfg(target_os = "linux")]
#[test]
fn a_full_disk_on_stdout_fails_the_command_bt_6953() {
    let full = std::fs::File::options()
        .write(true)
        .open("/dev/full")
        .expect("open /dev/full");
    let output = cli_common::beamtalk_std()
        .arg("--print-sysroot")
        .stdout(full)
        .output()
        .expect("run beamtalk");
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("failed to write to stdout"), "{stderr}");
    assert_eq!(output.status.code(), Some(1), "{stderr}");
}
