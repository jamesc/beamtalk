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
//! The `[y/N]` confirmation and the server's request for input read the same
//! piped stdin, and must split it the same way (BT-5764).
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

/// Line ends a driver may send for Enter: a terminal's `\r\n` and the `\r`
/// that uat's Windows driver sends.
const LINE_ENDS: [(&str, &str); 2] = [("\\r\\n", "\r\n"), ("\\r", "\r")];

/// Run `beamtalk repl --foreground` in the fixture project with `input` piped
/// to its stdin.
fn run_piped_repl(input: String) -> std::process::Output {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["repl", "--foreground"])
        .write_stdin(input)
        .timeout(std::time::Duration::from_mins(4))
        .output()
        .expect("run beamtalk repl --foreground")
}

/// The `[y/N]` confirmation reads piped stdin with the REPL's own line reader
/// (BT-5764). It used to call `read_line`, so the `\n` left over from the
/// `\r\n` that ended `:remove-class` was read as an empty answer (declined,
/// then `y` evaluated as an expression), and a `\r`-only answer was read
/// together with every later keystroke up to end of input.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn piped_confirmation_answer_is_one_line_bt_5764() {
    for (name, end) in LINE_ENDS {
        let out = run_piped_repl(format!(
            "Greeter new hello{end}:remove-class Greeter{end}y{end}Greeter{end}"
        ));
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        let both = format!("--- stdout ---\n{stdout}\n--- stderr ---\n{stderr}");
        assert_eq!(out.status.code(), Some(0), "Enter as {name}: exit\n{both}");
        // Greeter was loaded before the removal, so `not found` below
        // comes from the removal, not from a class that never loaded.
        assert!(
            stdout.lines().any(|l| l.trim() == "\"hello\""),
            "Enter as {name}: Greeter was not loaded before the removal\n{both}"
        );
        assert!(
            !stdout.contains("Aborted"),
            "Enter as {name}: `y` did not confirm the removal\n{both}"
        );
        // The prompt's line is ended once the answer is read, so what the
        // removal prints does not join it.
        assert!(
            stdout.lines().any(|l| l.trim_end().ends_with("[y/N]")),
            "Enter as {name}: the [y/N] prompt's line was not ended\n{both}"
        );
        assert!(
            both.contains("Class 'Greeter' not found"),
            "Enter as {name}: Greeter was not removed\n{both}"
        );
    }
}

/// The server's request for input (`Console readLine` in the REPL) reads
/// piped stdin with the REPL's own line reader (BT-5764), so it gets one
/// line, and the next line is evaluated as the next expression.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn piped_need_input_answer_is_one_line_bt_5764() {
    for (name, end) in LINE_ENDS {
        let out = run_piped_repl(format!("Console readLine{end}hello{end}3 + 4{end}"));
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        let both = format!("--- stdout ---\n{stdout}\n--- stderr ---\n{stderr}");
        assert_eq!(out.status.code(), Some(0), "Enter as {name}: exit\n{both}");
        assert!(
            stdout.lines().any(|l| l.trim() == "\"hello\""),
            "Enter as {name}: `Console readLine` did not answer \"hello\" on its own line\n{both}"
        );
        assert!(
            stdout.lines().any(|l| l.trim() == "7"),
            "Enter as {name}: the line after the answer was not evaluated\n{both}"
        );
    }
}
