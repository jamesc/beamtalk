// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6935: `Console isTerminal`, `isErrorTerminal`, `isInputTerminal` and
//! `columns` answer for the program's own streams, on a pseudo terminal and
//! with pipes, under `beamtalk run` and as an escript.

use crate::cli_common;
use portable_pty::{CommandBuilder, PtySize, native_pty_system};
use std::ffi::OsString;
use std::io::{Read, Write};
use std::path::Path;
use std::process::{Command, Stdio};

const COLUMNS: u16 = 97;

/// A project whose `Asker go` writes its answers to `answers.txt`: what a
/// pseudo terminal shows is mixed with escape sequences.
fn project() -> tempfile::TempDir {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Asker.bt"),
        "// Copyright 2026 James Casey\n\
         // SPDX-License-Identifier: Apache-2.0\n\
         \n\
         Object subclass: Asker\n\
         \n\
         \x20\x20class go -> Nil =>\n\
         \x20\x20\x20\x20answers := #(Console isInputTerminal, Console isTerminal, Console isErrorTerminal, Console columns)\n\
         \x20\x20\x20\x20(File writeAll: \"answers.txt\" contents: answers printString) unwrap\n",
    )
    .expect("write src/Asker.bt");
    project
}

fn answers(project: &Path) -> String {
    let file = project.join("answers.txt");
    let text = std::fs::read_to_string(&file).expect("the program wrote its answers");
    std::fs::remove_file(&file).expect("remove answers.txt");
    text
}

/// Run `command` with the project as its directory, on a pseudo terminal.
fn on_a_terminal(project: &Path, command: &[OsString]) -> String {
    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 40,
            cols: COLUMNS,
            pixel_width: 0,
            pixel_height: 0,
        })
        .expect("open a pseudo terminal");
    let mut cmd = CommandBuilder::from_argv(command.to_vec());
    cmd.cwd(project);
    for (key, value) in std::env::vars_os() {
        cmd.env(key, value);
    }
    for (key, value) in cli_common::test_env() {
        cmd.env(key, value);
    }
    let mut child = pair.slave.spawn_command(cmd).expect("start the program");
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().expect("terminal reader");
    let mut writer = pair.master.take_writer().expect("terminal writer");
    // A Windows pseudo console asks where the cursor is when it starts, and
    // waits for the answer.
    let _ = writer.write_all(b"\x1b[1;1R").and_then(|()| writer.flush());
    std::thread::spawn(move || {
        let mut shown = [0u8; 4096];
        while reader.read(&mut shown).is_ok_and(|n| n > 0) {}
    });
    let status = child.wait().expect("wait for the program");
    // Closing a Windows pseudo console can block until its output is drained.
    std::mem::forget(pair.master);
    assert!(status.success(), "{command:?}: {status:?}");
    answers(project)
}

fn with_pipes(project: &Path, command: &[OsString]) -> String {
    let output = Command::new(&command[0])
        .args(&command[1..])
        .envs(cli_common::test_env())
        .current_dir(project)
        .stdin(Stdio::piped())
        .output()
        .expect("run the program");
    assert!(output.status.success(), "{command:?}: {output:?}");
    answers(project)
}

fn assert_answers(project: &Path, command: &[OsString]) {
    assert_eq!(
        on_a_terminal(project, command),
        format!("#(true, true, true, {COLUMNS})")
    );
    assert_eq!(with_pipes(project, command), "#(false, false, false, nil)");

    // One stream redirected, the others still on the terminal.
    #[cfg(unix)]
    for (redirected, expected) in [
        (
            r#""$0" "$@" </dev/null"#,
            format!("#(false, true, true, {COLUMNS})"),
        ),
        (
            r#""$0" "$@" | cat"#,
            format!("#(true, false, true, {COLUMNS})"),
        ),
        (
            r#""$0" "$@" 2>/dev/null"#,
            format!("#(true, true, false, {COLUMNS})"),
        ),
    ] {
        let mut shell: Vec<OsString> = vec!["sh".into(), "-c".into(), redirected.into()];
        shell.extend_from_slice(command);
        assert_eq!(on_a_terminal(project, &shell), expected, "{redirected}");
    }
    // Windows takes the null device for a console.
    #[cfg(windows)]
    {
        let output = Command::new(&command[0])
            .args(&command[1..])
            .envs(cli_common::test_env())
            .current_dir(project)
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .status()
            .expect("run the program");
        assert!(output.success(), "{command:?}: {output:?}");
        assert_eq!(answers(project), "#(false, false, false, nil)");
    }
}

#[test]
fn run_knows_its_terminal_bt_6935() {
    let project = project();
    let command = [
        cli_common::beamtalk_binary().into(),
        "run".into(),
        "Asker".into(),
        "go".into(),
    ];
    assert_answers(project.path(), &command);
}

#[test]
fn an_escript_knows_its_terminal_bt_6935() {
    let project = project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--escript", "--entry", "Asker go", "-o", "asker"])
        .assert()
        .success();
    let program = project.path().join("asker");
    let command: Vec<OsString> = if cfg!(windows) {
        vec!["cmd".into(), "/c".into(), "asker.cmd".into()]
    } else {
        vec![program.into()]
    };
    assert_answers(project.path(), &command);
}
