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

/// Strips ANSI escape sequences (CSI and OSC) and carriage returns from a
/// stream, one chunk at a time: a sequence split across two reads is still
/// removed, so the text already produced never changes (offsets into it stay
/// valid).
#[derive(Default)]
struct Stripper {
    state: StripState,
    /// Bytes of a UTF-8 character cut by the end of a chunk.
    partial: Vec<u8>,
    /// The parameters of the CSI sequence being read.
    params: String,
    /// Whether the text so far ends at the start of a line.
    at_line_start: bool,
}

#[derive(Default, Clone, Copy, PartialEq)]
enum StripState {
    #[default]
    Text,
    Escape,
    Csi,
    Osc,
    OscEscape,
}

impl Stripper {
    fn feed(&mut self, chunk: &[u8]) -> String {
        self.partial.extend_from_slice(chunk);
        let bytes = std::mem::take(&mut self.partial);
        let (text, rest) = match std::str::from_utf8(&bytes) {
            Ok(t) => (t, &bytes[bytes.len()..]),
            Err(e) if e.error_len().is_none() => {
                let (ok, rest) = bytes.split_at(e.valid_up_to());
                (std::str::from_utf8(ok).unwrap_or(""), rest)
            }
            Err(_) => return String::from_utf8_lossy(&bytes).into_owned(),
        };
        let mut out = String::new();
        for c in text.chars() {
            self.state = match self.state {
                StripState::Text if c == '\x1b' => StripState::Escape,
                StripState::Text => {
                    if c != '\r' {
                        out.push(c);
                        self.at_line_start = c == '\n';
                    }
                    StripState::Text
                }
                StripState::Escape if c == '[' => {
                    self.params.clear();
                    StripState::Csi
                }
                StripState::Escape if c == ']' => StripState::Osc,
                StripState::Csi if !('\x40'..='\x7e').contains(&c) => {
                    self.params.push(c);
                    StripState::Csi
                }
                StripState::Csi => {
                    // A pseudo console draws a screen: it moves the cursor
                    // instead of printing a newline or a space. Read a move to
                    // the first column as a line break and a move right as a
                    // space.
                    match c {
                        'H' if self.params.ends_with(";1") && !self.at_line_start => {
                            out.push('\n');
                            self.at_line_start = true;
                        }
                        'C' => {
                            out.push(' ');
                            self.at_line_start = false;
                        }
                        _ => {}
                    }
                    StripState::Text
                }
                StripState::Osc if c == '\x1b' => StripState::OscEscape,
                StripState::Osc if c != '\x07' => StripState::Osc,
                // The end of a sequence: BEL, or the `\` of ST.
                _ => StripState::Text,
            };
        }
        self.partial = rest.to_vec();
        out
    }
}

/// A `beamtalk repl` running on a pseudo console.
struct ConsoleRepl {
    writer: Arc<Mutex<Box<dyn Write + Send>>>,
    /// What the console showed, without terminal escapes.
    output: Arc<Mutex<String>>,
    /// Everything the console wrote, escapes included, for a failure report.
    raw: Arc<Mutex<Vec<u8>>>,
    child: Box<dyn portable_pty::Child + Send + Sync>,
    // Held for the console's life, and never dropped: closing a Windows
    // pseudo console waits for its output to drain and can block a test that
    // has already failed.
    _master: std::mem::ManuallyDrop<Box<dyn portable_pty::MasterPty + Send>>,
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
        // `CommandBuilder`'s own base environment is the registry's on Windows,
        // which lacks the `PATH` a CI job's toolchain setup adds (`erl`), so pass
        // this process's environment as `std::process::Command` would.
        for (key, value) in std::env::vars_os() {
            cmd.env(key, value);
        }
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
        let writer: Arc<Mutex<Box<dyn Write + Send>>> = Arc::new(Mutex::new(
            pair.master.take_writer().expect("console writer"),
        ));
        let output = Arc::new(Mutex::new(String::new()));
        let raw = Arc::new(Mutex::new(Vec::new()));
        let (sink, raw_sink, answer) = (Arc::clone(&output), Arc::clone(&raw), Arc::clone(&writer));
        std::thread::spawn(move || {
            let mut stripper = Stripper::default();
            let mut buf = [0u8; 4096];
            while let Ok(n) = reader.read(&mut buf) {
                if n == 0 {
                    return;
                }
                let chunk = &buf[..n];
                // A Windows pseudo console asks where the cursor is (`ESC [ 6 n`)
                // when it starts, and shows nothing until the host answers.
                if chunk.windows(4).any(|w| w == b"\x1b[6n") {
                    let mut w = answer.lock().unwrap();
                    let _ = w.write_all(b"\x1b[1;1R").and_then(|()| w.flush());
                }
                raw_sink.lock().unwrap().extend_from_slice(chunk);
                let text = stripper.feed(chunk);
                sink.lock().unwrap().push_str(&text);
            }
        });
        let mut repl = Self {
            writer,
            output,
            raw,
            child,
            _master: std::mem::ManuallyDrop::new(pair.master),
        };
        repl.wait_for(0, "Connected to REPL backend", Duration::from_mins(3));
        repl.wait_for(0, "> ", Duration::from_mins(1));
        repl
    }

    /// Everything shown so far, without terminal escapes.
    fn shown(&self) -> String {
        self.output.lock().unwrap().clone()
    }

    /// Type `text` as keystrokes.
    fn type_keys(&mut self, text: &str) {
        let mut w = self.writer.lock().unwrap();
        w.write_all(text.as_bytes()).expect("type");
        w.flush().expect("flush keystrokes");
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
            if Instant::now() >= deadline {
                let raw = String::from_utf8_lossy(&self.raw.lock().unwrap()).into_owned();
                panic!(
                    "`{needle}` was not shown within {within:?}; the console showed:\n{shown}\n--- raw ---\n{raw:?}"
                );
            }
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

#[cfg(test)]
mod tests {
    use super::Stripper;

    /// What a Windows pseudo console sent for the REPL's first prompt (taken
    /// from a CI run): the screen is drawn with cursor moves, not newlines.
    const CONPTY_START: &str = "\x1b[6n\x1b[m\x1b]0;beamtalk.exe\x07\x1b[?25h\x1b[?25lBeamtalk v0.8.0 (2026-12-10)\r\nType :help for available commands, :exit to quit.\x1b[4;1H\x1b[?25hCompiling 1 files\r\nConnected to REPL backend on port 65412.\r\n[beamtalk] session: session_1\x1b[12;1H>\x1b[K\x1b[1C\x1b[?25h";

    #[test]
    fn a_console_screen_reads_as_lines_with_a_prompt() {
        let shown = Stripper::default().feed(CONPTY_START.as_bytes());
        assert!(shown.contains("quit.\nCompiling 1 files"), "{shown:?}");
        assert!(shown.ends_with("session: session_1\n> "), "{shown:?}");
    }

    #[test]
    fn a_sequence_split_across_reads_is_still_removed() {
        let mut stripper = Stripper::default();
        let mut shown = String::new();
        for chunk in CONPTY_START.as_bytes().chunks(3) {
            shown.push_str(&stripper.feed(chunk));
        }
        assert_eq!(shown, Stripper::default().feed(CONPTY_START.as_bytes()));
    }
}
