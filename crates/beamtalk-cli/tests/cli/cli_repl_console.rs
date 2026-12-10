// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk repl` on a real console (BT-5968, BT-5971).
//!
//! beamtalk-uat drives the REPL through a pty on Linux and macOS, and through
//! a `ConPTY` (a Windows pseudo console) on Windows. `cli_repl_piped` covers a
//! piped stdin; these tests give the REPL a console as its stdin and stdout, so
//! the terminal paths run: rustyline for the prompt, a cooked `read_line` for
//! the `[y/N]` confirmation, and the console's Ctrl-C for an interrupt.
//!
//! Runs on Windows (`ConPTY`), where the bugs were found; elsewhere it is
//! ignored with the other live-workspace tests.

use std::io::{Read, Write};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

use portable_pty::{CommandBuilder, PtySize, native_pty_system};

use crate::cli_common;

/// A `beamtalk repl` running on a pseudo console.
struct ConsoleRepl {
    writer: Box<dyn Write + Send>,
    output: Arc<Mutex<String>>,
    child: Box<dyn portable_pty::Child + Send + Sync>,
    // Held so the console lives as long as the REPL does.
    _master: Box<dyn portable_pty::MasterPty + Send>,
}

impl ConsoleRepl {
    fn start(project: &std::path::Path) -> Self {
        let pair = native_pty_system()
            .openpty(PtySize {
                rows: 40,
                cols: 200,
                pixel_width: 0,
                pixel_height: 0,
            })
            .expect("open a pseudo console");
        let mut cmd = CommandBuilder::new(cli_common::beamtalk_binary());
        cmd.arg("repl");
        cmd.cwd(project);
        for (key, value) in cli_common::test_env() {
            cmd.env(key, value);
        }
        cmd.env_remove("RUST_LOG");
        let child = pair
            .slave
            .spawn_command(cmd)
            .expect("spawn beamtalk repl on a console");
        drop(pair.slave);
        let mut reader = pair.master.try_clone_reader().expect("console reader");
        let writer = pair.master.take_writer().expect("console writer");
        let output = Arc::new(Mutex::new(String::new()));
        let sink = Arc::clone(&output);
        std::thread::spawn(move || {
            let mut buf = [0u8; 4096];
            while let Ok(n) = reader.read(&mut buf) {
                if n == 0 {
                    return;
                }
                sink.lock()
                    .unwrap()
                    .push_str(&String::from_utf8_lossy(&buf[..n]));
            }
        });
        let mut repl = Self {
            writer,
            output,
            child,
            _master: pair.master,
        };
        repl.wait_for(0, "Connected to REPL backend", Duration::from_mins(3));
        repl.wait_for(0, "> ", Duration::from_mins(1));
        repl
    }

    /// Everything shown so far, without terminal escapes.
    fn shown(&self) -> String {
        strip_escapes(&self.output.lock().unwrap())
    }

    /// Type `text` as keystrokes.
    fn type_keys(&mut self, text: &str) {
        self.writer.write_all(text.as_bytes()).expect("type");
        self.writer.flush().expect("flush keystrokes");
    }

    /// Wait until `needle` is shown after byte `from` of [`Self::shown`];
    /// returns the position just past it.
    fn wait_for(&mut self, from: usize, needle: &str, within: Duration) -> usize {
        let deadline = Instant::now() + within;
        loop {
            let shown = self.shown();
            if let Some(at) = shown.get(from..).and_then(|t| t.find(needle)) {
                return from + at + needle.len();
            }
            assert!(
                Instant::now() < deadline,
                "`{needle}` was not shown within {within:?}; the console showed:\n{shown}"
            );
            if let Ok(Some(status)) = self.child.try_wait() {
                panic!("the REPL exited ({status:?}) before it showed `{needle}`:\n{shown}");
            }
            std::thread::sleep(Duration::from_millis(50));
        }
    }

    /// Send a line and wait for the prompt after it. Returns what it printed.
    fn eval(&mut self, line: &str, within: Duration) -> String {
        let from = self.shown().len();
        self.type_keys(&format!("{line}\r"));
        let end = self.wait_for(from, "\n> ", within);
        self.shown()[from..end].to_string()
    }
}

impl Drop for ConsoleRepl {
    fn drop(&mut self) {
        let _ = self.child.kill();
    }
}

/// `text` without ANSI escape sequences (CSI and OSC) and carriage returns.
fn strip_escapes(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    let mut chars = text.chars().peekable();
    while let Some(c) = chars.next() {
        match c {
            '\x1b' => match chars.next() {
                Some('[') => {
                    for n in chars.by_ref() {
                        if ('\x40'..='\x7e').contains(&n) {
                            break;
                        }
                    }
                }
                Some(']') => {
                    while let Some(n) = chars.next() {
                        if n == '\x07' || (n == '\x1b' && chars.next() == Some('\\')) {
                            break;
                        }
                    }
                }
                _ => {}
            },
            '\r' => {}
            c => out.push(c),
        }
    }
    out
}

/// BT-5968: `:remove-class` asks, and `y` removes the class without the
/// REPL stopping to answer. The `[y/N]` answer is read from a console, not a
/// pipe, so it takes the REPL's terminal path.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn remove_class_answers_on_a_console_bt_5968() {
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());
    let within = Duration::from_mins(1);

    assert!(
        repl.eval("Greeter new hello", within).contains("\"hello\""),
        "Greeter did not load:\n{}",
        repl.shown()
    );

    let from = repl.shown().len();
    repl.type_keys(":remove-class Greeter\r");
    let asked = repl.wait_for(from, "[y/N]", within);
    repl.type_keys("n\r");
    repl.wait_for(asked, "Aborted", within);
    repl.wait_for(asked, "\n> ", within);

    let from = repl.shown().len();
    repl.type_keys(":remove-class Greeter\r");
    let asked = repl.wait_for(from, "[y/N]", within);
    repl.type_keys("y\r");
    repl.wait_for(asked, "\n> ", within);
    assert!(
        repl.eval("Greeter new", within).contains("not found"),
        "the class was not removed:\n{}",
        repl.shown()
    );
}

/// BT-5971: Ctrl-C at the console interrupts an evaluation that never ends,
/// and the REPL answers the next line.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn ctrl_c_interrupts_an_evaluation_on_a_console_bt_5971() {
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());

    let from = repl.shown().len();
    repl.type_keys("[true] whileTrue: [1 + 1]\r");
    // sleep: let the evaluation start before the interrupt arrives.
    std::thread::sleep(Duration::from_secs(2));
    repl.type_keys("\x03");
    repl.wait_for(from, "Interrupted", Duration::from_secs(30));
    assert!(
        repl.eval("1 + 1", Duration::from_secs(30)).contains('2'),
        "the REPL did not answer after the interrupt:\n{}",
        repl.shown()
    );
}
