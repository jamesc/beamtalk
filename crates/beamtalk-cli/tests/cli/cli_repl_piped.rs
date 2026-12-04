// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The REPL reads piped stdin (BT-5562, BT-5563, BT-5661, BT-5702, BT-5667,
//! BT-5752, BT-5753).
//!
//! beamtalk-uat drives the REPL through a pty on Linux and macOS. Windows has
//! none, so there it pipes the keystrokes: `1 + 1\r` (Enter is `\r`), then
//! end of input for Ctrl-D. `beamtalk repl` skipped its loop for any
//! non-terminal stdin, so it evaluated nothing and printed no prompt, and
//! `workspace attach` handed the pipe to rustyline, which never sees end of
//! input on a Windows pipe. Each test here sends exactly what the uat driver
//! sends and expects each answer on a line of its own (not on the prompt's
//! line, which nothing echoes on a pipe) and exit 0.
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
    let value_at = own_line(&stdout, "2").unwrap_or_else(|| {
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
    let (name, _stop) = create_named_workspace(&project, "bt5702");
    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "attach", &name])
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(std::time::Duration::from_mins(2))
        .output()
        .expect("run beamtalk workspace attach");
    assert_evaluated_piped_input("workspace attach", &out);
}

/// The index of the first line of `text` that is `value` with only
/// whitespace around it: uat looks for a REPL's answer with `/^\s*2\s*$/m`
/// (cli/repl.test.ts) and `/^424242\r?$/m` (J10). A value printed on the
/// prompt's line (`> 2`) does not count (BT-5752, BT-5753).
fn own_line(text: &str, value: &str) -> Option<usize> {
    text.lines().position(|l| l.trim() == value)
}

/// How many lines of `text` are `value` on their own (see [`own_line`]).
fn own_lines(text: &str, value: &str) -> usize {
    text.lines().filter(|l| l.trim() == value).count()
}

/// `workspace create <prefix>-<pid> --background` in `project`. The guard
/// stops the workspace when dropped.
fn create_named_workspace(
    project: &tempfile::TempDir,
    prefix: &str,
) -> (String, cli_common::WorkspaceStopGuard) {
    let name = format!("{prefix}-{}", std::process::id());
    let stop = cli_common::WorkspaceStopGuard {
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
    (name, stop)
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
    let (name, _stop) = create_named_workspace(&project, "bt5752");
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
    // The assignment's value, the bind's `nil`, then the read of the local.
    assert_eq!(
        own_lines(&first, "424242"),
        2,
        "repl --workspace: 424242 (assignment and read) not twice on its own line\n{both}"
    );
    assert!(
        own_line(&first, "nil").is_some(),
        "repl --workspace: Workspace bind:as: did not answer nil on its own line\n{both}"
    );

    let (second, both) = session(&["workspace", "attach", &name], "j10shared + 1\rj10local\r");
    // BT-5733: attach says each shell has its own session and how to share.
    assert!(
        second.contains("this shell has its own session")
            && second.contains("Workspace bind: x as: #name"),
        "workspace attach: the binding-scope note is missing\n{both}"
    );
    assert!(
        own_line(&second, "424243").is_some(),
        "workspace attach: the workspace binding is not seen (424243 on its own line)\n{both}"
    );
    assert!(
        own_line(&second, "424242").is_none(),
        "workspace attach: the first shell's := binding leaked\n{both}"
    );
    // ...and `j10local` was evaluated here, not dropped: it is undefined.
    assert!(
        both.contains("Undefined variable: j10local"),
        "workspace attach: `j10local` was not evaluated as undefined\n{both}"
    );
}
