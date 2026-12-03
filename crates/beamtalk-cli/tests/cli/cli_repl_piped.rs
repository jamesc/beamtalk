// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The REPL reads piped stdin (BT-5562, BT-5563, BT-5661, BT-5702, BT-5667).
//!
//! beamtalk-uat drives the REPL through a pty on Linux and macOS. Windows has
//! none, so there it pipes the keystrokes: `1 + 1\r` (Enter is `\r`), then
//! end of input for Ctrl-D. `beamtalk repl` skipped its loop for any
//! non-terminal stdin, so it evaluated nothing and printed no prompt, and
//! `workspace attach` handed the pipe to rustyline, which never sees end of
//! input on a Windows pipe. Each test here sends exactly what the uat driver
//! sends and expects a prompt, the value, a second prompt and exit 0.
//!
//! Runs on Windows, where uat drives the REPL this way; elsewhere it is
//! ignored with the other live-workspace tests.

use crate::cli_common;

/// What uat's Windows driver writes to the REPL's stdin.
const PIPED_KEYSTROKES: &str = "1 + 1\r";

/// Assert a piped REPL session answered `1 + 1` like a terminal one: the
/// connection banner, a prompt, the value `2` on its own line, another
/// prompt after it, and exit 0.
fn assert_evaluated_piped_input(what: &str, out: &std::process::Output) {
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    let both = format!("--- stdout ---\n{stdout}\n--- stderr ---\n{stderr}");
    assert_eq!(out.status.code(), Some(0), "{what} must exit 0\n{both}");
    assert!(
        stdout.contains("Connected to REPL backend"),
        "{what}: no connection banner\n{both}"
    );
    let first = stdout
        .find("> ")
        .unwrap_or_else(|| panic!("{what}: no prompt before the input\n{both}"));
    let rest = &stdout[first + 2..];
    let value = rest
        .lines()
        .position(|l| l.trim() == "2")
        .unwrap_or_else(|| panic!("{what}: `1 + 1` was not answered with 2\n{both}"));
    let after_value: String = rest.lines().skip(value + 1).collect::<Vec<_>>().join("\n");
    assert!(
        after_value.contains("> "),
        "{what}: no prompt after the value\n{both}"
    );
}

/// uat `cli/repl.test.ts::repl --foreground evaluates an expression, exits 0
/// on Ctrl+D, and leaves no node behind` (BT-5562).
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn repl_foreground_evaluates_piped_input_bt_5562() {
    let project = cli_common::fixture_project();
    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["repl", "--foreground"])
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(std::time::Duration::from_mins(4))
        .output()
        .expect("run beamtalk repl --foreground");
    assert_evaluated_piped_input("repl --foreground", &out);
}

/// uat J10 (`workspace attach <name>` in a second shell, BT-5702).
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn workspace_attach_evaluates_piped_input_bt_5702() {
    let project = cli_common::fixture_project();
    let name = format!("bt5702-{}", std::process::id());
    let _stop = StopNamed {
        project: project.path().to_path_buf(),
        name: name.clone(),
    };
    let created = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "create", &name, "--background"])
        .timeout(std::time::Duration::from_mins(3))
        .output()
        .expect("run beamtalk workspace create");
    assert!(
        created.status.success(),
        "workspace create failed: {}",
        String::from_utf8_lossy(&created.stderr)
    );
    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "attach", &name])
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(std::time::Duration::from_mins(2))
        .output()
        .expect("run beamtalk workspace attach");
    assert_evaluated_piped_input("workspace attach", &out);
}

/// Stops the named workspace a test created, pass or fail.
struct StopNamed {
    project: std::path::PathBuf,
    name: String,
}

impl Drop for StopNamed {
    fn drop(&mut self) {
        let _ = cli_common::beamtalk()
            .current_dir(&self.project)
            .args(["workspace", "stop", &self.name])
            .timeout(std::time::Duration::from_mins(1))
            .output();
    }
}
