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
    // The value on a line of its own anywhere in the output, as uat checks
    // it (`/^\s*2\s*$/m` over the whole output): not `> 2` on the prompt's
    // line (BT-5753).
    let value_at = stdout
        .lines()
        .position(|l| l.trim() == "2")
        .unwrap_or_else(|| {
            panic!("{what}: `1 + 1` was not answered with 2 on its own line\n{both}")
        });
    let lines: Vec<&str> = stdout.lines().collect();
    // The prompt the input answered, ended on its own line just before it.
    assert!(
        value_at > 0 && lines[value_at - 1].trim_end() == ">",
        "{what}: the line before the value is not the bare `> ` prompt\n{both}"
    );
    let after_value = lines[value_at + 1..].join("\n");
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
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: Some(name.clone()),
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

/// The index of the line of `text` that is exactly `value`, as uat looks for
/// a REPL's answer (`/^value\r?$/m`): a value printed on the prompt's line
/// (`> 2`) does not count (BT-5752).
fn own_line(text: &str, value: &str) -> Option<usize> {
    text.lines()
        .position(|l| l.strip_suffix('\r').unwrap_or(l) == value)
}

/// uat J10 `repl --workspace attaches and evaluates` and `a second shell:
/// workspace attach sees the same bindings` (BT-5752): each value is on a line
/// of its own, a `Workspace bind:as:` binding is seen from the second shell,
/// and the first shell's `:=` binding is not.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn repl_workspace_then_attach_share_workspace_bindings_bt_5752() {
    let project = cli_common::fixture_project();
    let name = format!("bt5752-{}", std::process::id());
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: Some(name.clone()),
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
    let session = |args: &[&str], keys: &str| {
        let out = cli_common::beamtalk()
            .current_dir(project.path())
            .args(args)
            .write_stdin(keys)
            .timeout(std::time::Duration::from_mins(2))
            .output()
            .expect("run a piped REPL session");
        let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
        let both = format!(
            "--- stdout ---\n{stdout}\n--- stderr ---\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(out.status.code(), Some(0), "{args:?} must exit 0\n{both}");
        (stdout, both)
    };

    let (first, both) = session(
        &["repl", "--workspace", &name],
        "j10local := 424200 + 42\rWorkspace bind: j10local as: #j10shared\rj10local\r",
    );
    assert!(
        own_line(&first, "424242").is_some(),
        "repl --workspace: 424242 is not on its own line\n{both}"
    );

    let (second, both) = session(&["workspace", "attach", &name], "j10shared + 1\rj10local\r");
    assert!(
        own_line(&second, "424243").is_some(),
        "workspace attach: the workspace binding is not seen (424243 on its own line)\n{both}"
    );
    assert!(
        own_line(&second, "424242").is_none(),
        "workspace attach: the first shell's := binding leaked\n{both}"
    );
}
