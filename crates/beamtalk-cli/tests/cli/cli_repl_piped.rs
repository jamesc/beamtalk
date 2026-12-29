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

/// An actor of the project that reads stdin while the project starts gets end
/// of input, in the REPL's own node and in a workspace in the background alike
/// (BT-7008). On Windows the read ended the node's stdout, so the REPL waited
/// for a port that never came.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn an_actor_that_reads_stdin_does_not_stop_the_start_bt_7008() {
    let project = cli_common::fixture_project();
    cli_common::make_releasable(project.path());
    cli_common::add_reader_actor(project.path());
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    for args in [&["repl", "--foreground"][..], &["repl"][..]] {
        let out = cli_common::beamtalk()
            .current_dir(project.path())
            .args(args)
            .write_stdin("(FixtureSup current which: Reader) unwrap lineRead isNil\r1 + 1\r")
            .timeout(std::time::Duration::from_mins(3))
            .output()
            .expect("run a piped REPL session");
        assert_evaluated_piped_input(&format!("{args:?}"), &out);
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            own_line(&stdout, "true").is_some(),
            "{args:?}: the actor did not read end of input\n{stdout}\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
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
            both.contains("No class is called `Greeter`."),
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

/// A string literal holding class source is read up to its closing quote,
/// whether typed line by line (Enter as uat's Windows driver sends it) or
/// pasted in one go (`\n` line ends): the column-1 `Object subclass: Foo`
/// line does not cut the string off, and each line after the opening quote
/// is prompted for with the open-string continuation prompt (BT-5778). The
/// indentation inside the string is kept (BT-5836).
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn piped_string_holding_class_source_waits_for_its_closing_quote_bt_5778() {
    for (how, end) in [
        ("typed, Enter as \\r", "\r"),
        ("pasted, \\n line ends", "\n"),
    ] {
        let out = run_piped_repl(format!(
            "s := \"doc{end}Object subclass: Foo{end}  bar => 1{end}\"{end}s size{end}"
        ));
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        let both = format!("--- stdout ---\n{stdout}\n--- stderr ---\n{stderr}");
        assert_eq!(out.status.code(), Some(0), "{how}: exit\n{both}");
        assert!(
            !both.contains("is not closed before the definition"),
            "{how}: the string was submitted before its closing quote\n{both}"
        );
        assert_eq!(
            stdout.matches("..\"> ").count(),
            3,
            "{how}: each line inside the string should get the open-string prompt\n{both}"
        );
        // 36: the indentation of `  bar => 1` is inside the string, so it
        // is kept (BT-5836); trimmed, the string was 34.
        assert!(
            own_line(&stdout, "36").is_some(),
            "{how}: `s size` was not 36 (the string with the class source, indentation kept)\n{both}"
        );
    }
}

/// A space character literal at the end of a line (`c := $ `) binds the
/// space, whether typed (Enter as `\r\n` or `\r`, see `LINE_ENDS`) or
/// pasted (`\n` line ends). Trimming the line used to leave a bare `$`, so the REPL
/// waited for another line and bound the newline instead (BT-5846).
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn piped_trailing_space_character_literal_is_a_space_bt_5846() {
    let pasted = [("\\n (pasted)", "\n")];
    for (name, end) in LINE_ENDS.iter().chain(&pasted) {
        let how = format!("Enter as {name}");
        let out = run_piped_repl(format!("c := $ {end}c =:= (Character value: 32){end}"));
        let stdout = String::from_utf8_lossy(&out.stdout);
        let stderr = String::from_utf8_lossy(&out.stderr);
        let both = format!("--- stdout ---\n{stdout}\n--- stderr ---\n{stderr}");
        assert_eq!(out.status.code(), Some(0), "{how}: exit\n{both}");
        assert!(
            own_line(&stdout, "true").is_some(),
            "{how}: `c` was not the space character (32)\n{both}"
        );
    }
}

/// Ending a `beamtalk repl` by killing its process tree must leave the
/// workspace running (BT-5966, BT-5967, BT-5969, BT-5970).
///
/// beamtalk-uat's J6 REPL tests end each session with `taskkill /PID <repl>
/// /T /F` and then run `beamtalk workspace stop`. On Windows the node was a
/// child of the REPL, so `/T` killed it too and `workspace stop` failed with
/// `Workspace '<id>' is not running`. The workspace is persistent: closing
/// the shell it was opened from does not end it.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn workspace_survives_killing_the_repls_process_tree_bt_5966() {
    use std::io::{BufRead, BufReader};
    use std::process::Stdio;
    use std::sync::mpsc;
    use std::time::Duration;

    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = cli_common::beamtalk_std()
        .current_dir(project.path())
        .arg("repl")
        .stdin(Stdio::piped()) // held open: the REPL waits for a line
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn beamtalk repl");
    let stdout = repl.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if tx.send(line).is_err() {
                return;
            }
        }
    });
    let mut seen = String::new();
    loop {
        let line = rx
            .recv_timeout(Duration::from_mins(3))
            .unwrap_or_else(|e| panic!("the REPL never connected ({e}); saw:\n{seen}"));
        seen.push_str(&line);
        seen.push('\n');
        if line.contains("Connected to REPL backend") {
            break;
        }
    }

    // What a terminal closing or a test harness does to end a REPL: kill it
    // and everything it started.
    let pid = repl.id().to_string();
    if cfg!(windows) {
        let killed = std::process::Command::new("taskkill")
            .args(["/PID", &pid, "/T", "/F"])
            .output()
            .expect("run taskkill");
        assert!(
            killed.status.success(),
            "taskkill: {}{}",
            String::from_utf8_lossy(&killed.stdout),
            String::from_utf8_lossy(&killed.stderr)
        );
    } else {
        repl.kill().expect("kill the REPL");
    }
    let _ = repl.wait();

    let stopped = cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "stop"])
        .timeout(Duration::from_mins(1))
        .output()
        .expect("run beamtalk workspace stop");
    let both = format!(
        "{}{}",
        String::from_utf8_lossy(&stopped.stdout),
        String::from_utf8_lossy(&stopped.stderr)
    );
    assert!(
        stopped.status.success() && !both.contains("is not running"),
        "the workspace was killed with the REPL's process tree:\n{both}"
    );
}
