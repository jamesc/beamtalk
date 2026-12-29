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

/// The width of the pseudo console the tests open.
const CONSOLE_COLS: u16 = 200;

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
                        // A move across the whole row is the console parking the
                        // cursor at the row's end before a carriage return, not
                        // a space in the text (it put one before the prompt).
                        'C' if self.params.parse::<u16>().unwrap_or(1) < CONSOLE_COLS => {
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
                cols: CONSOLE_COLS,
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
            // The last bytes of the previous read, so a query split across two
            // reads is still seen.
            let mut tail: Vec<u8> = Vec::new();
            while let Ok(n) = reader.read(&mut buf) {
                if n == 0 {
                    return;
                }
                let chunk = &buf[..n];
                tail.extend_from_slice(chunk);
                // A Windows pseudo console asks where the cursor is (`ESC [ 6 n`)
                // when it starts, and shows nothing until the host answers.
                if tail.windows(4).any(|w| w == b"\x1b[6n") {
                    let mut w = answer.lock().unwrap();
                    let _ = w.write_all(b"\x1b[1;1R").and_then(|()| w.flush());
                }
                tail.drain(..tail.len().saturating_sub(3));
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

    /// Send a line that asks `[y/N]`, answer it, and wait for the prompt
    /// after the answer. Returns what the answer printed.
    fn confirm(&mut self, line: &str, answer: &str, within: Duration) -> String {
        let from = self.shown().len();
        self.type_keys(&format!("{line}\r"));
        let asked = self.wait_for(from, "[y/N]", within);
        self.type_keys(&format!("{answer}\r"));
        let end = self.wait_for(asked, "\n> ", within);
        self.shown()[asked..end].to_string()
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

/// The live counter the uat journey uses: one actor class in its own file.
const COUNTER_SOURCE: &str = "// Copyright 2026 James Casey\n\
// SPDX-License-Identifier: Apache-2.0\n\
\n\
/// A live counter.\n\
Actor subclass: Counter\n\
  state: count :: Integer = 0\n\
\n\
  /// Add one and answer the new count.\n\
  increment -> Integer => self.count := self.count + 1\n";

/// BT-5968: `:remove-class` asks, `y` removes the class (and stops its live
/// actor) without the REPL stopping to answer, and `:flush-destructive` then
/// deletes the file. The `[y/N]` answers are read from a console, not a pipe,
/// so they take the REPL's terminal path.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn remove_class_answers_on_a_console_bt_5968() {
    let project = cli_common::fixture_project();
    let counter_file = project.path().join("src").join("Counter.bt");
    std::fs::write(&counter_file, COUNTER_SOURCE).expect("write src/Counter.bt");
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());
    let within = Duration::from_mins(1);

    // A live actor of the class, as the journey has when it removes it.
    let spawned = repl.eval("Counter spawn increment", within);
    assert!(spawned.contains('1'), "{spawned:?}\n{}", repl.shown());

    // Where the class says its source is, so a failure below shows the paths
    // the workspace compared (BT-5968).
    repl.eval("Counter sourceFile", within);

    let declined = repl.confirm(":remove-class Counter", "n", within);
    assert!(declined.contains("Aborted"), "{declined:?}");
    let still = repl.eval("Counter spawn increment", within);
    assert!(
        still.contains('1'),
        "after n the class still spawns: {still:?}"
    );

    repl.confirm(":remove-class Counter", "y", within);
    let gone = repl.eval("Counter spawn", within);
    assert!(
        gone.contains("not found") || gone.contains("Unresolved") || gone.contains("Error"),
        "the class was not removed: {gone:?}\n{}",
        repl.shown()
    );

    repl.eval(":changes", within);
    repl.confirm(":flush-destructive", "y", within);
    assert!(
        !counter_file.exists(),
        "`:flush-destructive` did not delete {}:\n{}",
        counter_file.display(),
        repl.shown()
    );
}

/// BT-6025: the whole beamtalk-uat J6 journey on a console. BT-5968's test
/// removes a class that was never renamed or flushed; the journey removes
/// `Tally` after a method rename and a class rename have each been flushed, with
/// a live actor left by the declined removal. Its last step
/// (`:remove-class` n, y, then `:flush-destructive` y) exceeded the journey's
/// 60 s hang guard on Windows. The last step is timed against that same guard.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn journey_remove_class_after_flushed_renames_on_a_console_bt_6025() {
    let project = cli_common::fixture_project();
    let src = project.path().join("src");
    let file = src.join("Counter.bt");
    std::fs::write(&file, COUNTER_SOURCE).expect("write src/Counter.bt");
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());
    let within = Duration::from_mins(1);
    let src_has = |text: &str| {
        std::fs::read_dir(&src)
            .unwrap()
            .any(|e| std::fs::read_to_string(e.unwrap().path()).is_ok_and(|c| c.contains(text)))
    };

    let out = repl.confirm(":rename-method Counter increment bump", "y", within);
    assert!(!out.contains("Error"), "{out:?}");
    let out = repl.confirm(":flush-destructive", "y", within);
    assert!(!out.to_lowercase().contains("conflict"), "{out:?}");
    assert!(src_has("bump ->"), "{}", repl.shown());

    let out = repl.confirm(":rename-class Counter Tally", "y", within);
    assert!(!out.contains("Error"), "{out:?}");
    let spawned = repl.eval("Tally spawn bump", within);
    assert!(spawned.contains('1'), "{spawned:?}");
    let out = repl.confirm(":flush-destructive", "y", within);
    assert!(!out.to_lowercase().contains("conflict"), "{out:?}");
    assert!(src_has("Actor subclass: Tally"), "{}", repl.shown());

    // The journey's last step, under its 60 s guard.
    let started = Instant::now();
    let declined = repl.confirm(":remove-class Tally", "n", within);
    assert!(declined.contains("Aborted"), "{declined:?}");
    let still = repl.eval("Tally spawn", within);
    assert!(still.contains("Actor(Tally"), "{still:?}");
    repl.confirm(":remove-class Tally", "y", within);
    let gone = repl.eval("Tally spawn", within);
    assert!(
        gone.contains("not found") || gone.contains("Unresolved") || gone.contains("Error"),
        "{gone:?}"
    );
    repl.confirm(":flush-destructive", "y", within);
    assert!(
        !src_has("subclass: Tally"),
        "the file is deleted:\n{}",
        repl.shown()
    );
    assert!(
        started.elapsed() < Duration::from_mins(1),
        "the last journey step took {:?}, over beamtalk-uat's 60 s guard",
        started.elapsed()
    );
}

/// Whether a console `eval` result, which starts with the echoed input line,
/// has a line that is exactly `want`.
fn has_line(out: &str, want: &str) -> bool {
    out.lines().skip(1).any(|l| l.trim() == want)
}

/// The beamtalk-uat `counter_live` fixture's `src/counter.bt` (lower-case file
/// name, a `count` reader), with its `test/counter_test.bt`.
const UAT_COUNTER_SOURCE: &str = "// Copyright 2026 James Casey\n\
// SPDX-License-Identifier: Apache-2.0\n\
\n\
/// J6's live counter: one actor whose state must survive a hot reload.\n\
Actor subclass: Counter\n\
  state: count :: Integer = 0\n\
\n\
  /// Add one and answer the new count.\n\
  increment -> Integer => self.count := self.count + 1\n\
\n\
  /// The current count.\n\
  count -> Integer => self.count\n";

const UAT_COUNTER_TEST: &str = "// Copyright 2026 James Casey\n\
// SPDX-License-Identifier: Apache-2.0\n\
\n\
TestCase subclass: CounterTest\n\
\n\
  testIncrement =>\n\
    c := Counter spawn\n\
    c increment\n\
    self assert: c count equals: 1\n";

/// BT-6025: the J6 step sequence exactly as beamtalk-uat sends it: its
/// `counter_live` fixture (file `src/counter.bt`, not `Counter.bt`), every `n`
/// answer before its `y`, `:changes` and `:dirty` before the flush, and the
/// REPL must still be alive and answering after each confirmation prompt (the
/// uat Windows run saw the REPL process exit with code 1 right after the
/// `:remove-class Tally` prompt).
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn journey_exact_sequence_keeps_the_repl_alive_bt_6025() {
    let project = cli_common::fixture_project();
    let src = project.path().join("src");
    std::fs::write(src.join("counter.bt"), UAT_COUNTER_SOURCE).expect("write counter.bt");
    std::fs::create_dir_all(project.path().join("test")).unwrap();
    std::fs::write(
        project.path().join("test").join("counter_test.bt"),
        UAT_COUNTER_TEST,
    )
    .unwrap();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());
    let within = Duration::from_mins(1);
    let src_has = |text: &str| {
        std::fs::read_dir(&src)
            .unwrap()
            .any(|e| std::fs::read_to_string(e.unwrap().path()).is_ok_and(|c| c.contains(text)))
    };
    let alive = |repl: &mut ConsoleRepl, what: &str| {
        let out = repl.eval("1 + 1", within);
        assert!(
            has_line(&out, "2"),
            "the REPL is not answering after {what}: {out:?}\n{}",
            repl.shown()
        );
    };

    let out = repl.eval(":remove-method Counter nope", within);
    assert!(out.contains("does not define #nope"), "{out:?}");

    let out = repl.confirm(":rename-method Counter increment bump", "n", within);
    assert!(out.contains("Aborted"), "{out:?}");
    alive(&mut repl, "declining :rename-method");
    let out = repl.confirm(":rename-method Counter increment bump", "y", within);
    assert!(
        !out.contains("Aborted") && !out.contains("Error"),
        "{out:?}"
    );
    let out = repl.eval("Counter spawn bump", within);
    assert!(has_line(&out, "1"), "{out:?}");

    let out = repl.confirm(":flush-destructive", "n", within);
    assert!(out.contains("Aborted"), "{out:?}");
    assert!(src_has("increment ->"));
    let out = repl.confirm(":flush-destructive", "y", within);
    assert!(!out.to_lowercase().contains("conflict"), "{out:?}");
    assert!(src_has("bump ->") && !src_has("increment ->"));

    let out = repl.confirm(":rename-class Counter Tally", "n", within);
    assert!(out.contains("Aborted"), "{out:?}");
    let out = repl.confirm(":rename-class Counter Tally", "y", within);
    assert!(
        !out.contains("Aborted") && !out.contains("Error"),
        "{out:?}"
    );
    let out = repl.eval("Tally spawn bump", within);
    assert!(has_line(&out, "1"), "{out:?}");
    assert!(src_has("Actor subclass: Counter"));
    repl.eval(":changes", within);
    let dirty = repl.eval(":dirty", within);
    assert!(dirty.contains("Tally"), "{dirty:?}");
    let out = repl.confirm(":flush-destructive", "y", within);
    assert!(!out.to_lowercase().contains("conflict"), "{out:?}");
    assert!(src_has("Actor subclass: Tally"));

    let declined = repl.confirm(":remove-class Tally", "n", within);
    assert!(declined.contains("Aborted"), "{declined:?}");
    alive(&mut repl, "declining :remove-class");
    let still = repl.eval("Tally spawn", within);
    assert!(still.contains("Actor(Tally"), "{still:?}");
    repl.confirm(":remove-class Tally", "y", within);
    let gone = repl.eval("Tally spawn", within);
    assert!(
        gone.contains("not found") || gone.contains("Unresolved") || gone.contains("Error"),
        "{gone:?}"
    );
    repl.confirm(":flush-destructive", "y", within);
    assert!(!src_has("subclass: Tally"), "{}", repl.shown());
}

/// BT-6220: the J6 `:help` step exactly as beamtalk-uat sends it. `:help
/// <Class>` is Transcript text that ends where the doc ends, with no line
/// break; the prompt was drawn after its last line, so a driver that looks for
/// the prompt at a line start (`\n> `) never saw it and hung.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn help_topics_end_their_line_before_the_prompt_bt_6220() {
    let project = cli_common::fixture_project();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut repl = ConsoleRepl::start(project.path());
    let within = Duration::from_mins(1);

    let out = repl.eval(":help", within);
    assert!(out.contains(":remove-class"), "{out:?}");
    let out = repl.eval(":help Integer", within);
    assert!(out.contains("Integer"), "{out:?}");
    let out = repl.eval(":help Integer class parse:", within);
    assert!(out.contains("parse:"), "{out:?}");
    let out = repl.eval(":help NoSuchClass", within);
    assert!(
        out.to_lowercase().contains("nosuchclass") && out.contains("No class is called"),
        "{out:?}"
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
    let interrupted = repl.wait_for(from, "Interrupted", Duration::from_secs(30));
    // The prompt that follows the interrupt is not the answer to the next line.
    repl.wait_for(interrupted, "\n> ", Duration::from_secs(30));
    assert!(
        repl.eval("1 + 1", Duration::from_secs(30)).contains('2'),
        "the REPL did not answer after the interrupt:\n{}",
        repl.shown()
    );
}

/// beamtalk-uat's terminal for an interactive REPL (BT-5971): a Python relay that opens
/// its own `ConPTY` (flags 0, 200x50) and runs the REPL on it, with keystrokes piped to
/// the relay's stdin. [`ConsoleRepl`] drives `portable-pty` instead, and passes there.
const UAT_RELAY: &str = include_str!("../fixtures/uat_repl_relay.py");

/// `beamtalk repl` the way beamtalk-uat starts it: through [`UAT_RELAY`], run by a
/// parent with no console (as Node runs it), in an isolated home with a private epmd.
struct RelayRepl {
    child: std::process::Child,
    stdin: std::process::ChildStdin,
    output: Arc<Mutex<String>>,
}

/// `lib/env.ts` `childEnv`: an isolated home and a private epmd. A bundle gets no
/// dev-tree pins (compiler port, runtime dir): it must find its own, as uat's does.
fn apply_uat_env(cmd: &mut std::process::Command, home: &std::path::Path, epmd: u16, bundle: bool) {
    if !bundle {
        cmd.envs(cli_common::test_env());
    }
    cmd.env_remove("RUST_LOG")
        .env("HOME", home)
        .env("USERPROFILE", home)
        .env("APPDATA", home.join("AppData").join("Roaming"))
        .env("LOCALAPPDATA", home.join("AppData").join("Local"))
        .env("XDG_CONFIG_HOME", home.join(".config"))
        .env("XDG_CACHE_HOME", home.join(".cache"))
        .env("XDG_DATA_HOME", home.join(".local").join("share"))
        .env("TMPDIR", home)
        .env("TEMP", home)
        .env("TMP", home)
        .env("NO_COLOR", "1")
        .env("ERL_EPMD_PORT", epmd.to_string())
        .envs(cli_common::mise_dirs_of_real_home());
}

/// Stops the project's workspace in the same home and epmd the REPL used.
struct RelayWorkspaceStop {
    bin: std::path::PathBuf,
    project: std::path::PathBuf,
    home: std::path::PathBuf,
    epmd: u16,
    bundle: bool,
}

impl Drop for RelayWorkspaceStop {
    fn drop(&mut self) {
        let mut cmd = std::process::Command::new(&self.bin);
        apply_uat_env(&mut cmd, &self.home, self.epmd, self.bundle);
        let _ = cmd
            .args(["workspace", "stop"])
            .current_dir(&self.project)
            .output();
    }
}

impl RelayRepl {
    fn start(
        project: &std::path::Path,
        home: &std::path::Path,
        epmd: &cli_common::PrivateEpmd,
    ) -> Self {
        let relay = home.join("repl-relay.py");
        std::fs::write(&relay, UAT_RELAY).expect("write the relay");
        let (bin, bundle) = cli_common::beamtalk_under_test();
        let spec = serde_json::json!({
            "cmd": bin,
            "args": ["repl"],
            "cwd": project,
        });
        let python = if cfg!(windows) { "python" } else { "python3" };
        let mut cmd = std::process::Command::new(python);
        cmd.arg("-I")
            .arg(&relay)
            .arg(spec.to_string())
            .current_dir(project)
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped());
        apply_uat_env(&mut cmd, home, epmd.0, bundle);
        #[cfg(windows)]
        {
            // Node's `windowsHide: true`: the relay has no console of its own.
            use std::os::windows::process::CommandExt;
            cmd.creation_flags(0x0800_0000);
        }
        let mut child = cmd.spawn().expect("start the relay");
        let stdin = child.stdin.take().expect("relay stdin");
        let mut stdout = child.stdout.take().expect("relay stdout");
        let mut stderr = child.stderr.take().expect("relay stderr");
        let output = Arc::new(Mutex::new(String::new()));
        let sink = Arc::clone(&output);
        std::thread::spawn(move || {
            let mut stripper = Stripper::default();
            let mut buf = [0u8; 4096];
            while let Ok(n) = stdout.read(&mut buf) {
                if n == 0 {
                    return;
                }
                let text = stripper.feed(&buf[..n]);
                sink.lock().unwrap().push_str(&text);
            }
        });
        let errs = Arc::clone(&output);
        std::thread::spawn(move || {
            let mut text = String::new();
            let _ = stderr.read_to_string(&mut text);
            if !text.is_empty() {
                let mut shown = errs.lock().unwrap();
                shown.push_str("\n[relay stderr] ");
                shown.push_str(&text);
            }
        });
        let mut repl = Self {
            child,
            stdin,
            output,
        };
        repl.wait_for(0, "Connected to REPL backend", Duration::from_mins(3));
        repl.wait_for(0, "\n>", Duration::from_mins(1));
        repl
    }

    fn shown(&self) -> String {
        self.output.lock().unwrap().clone()
    }

    fn type_keys(&mut self, text: &str) {
        self.stdin.write_all(text.as_bytes()).expect("type");
        self.stdin.flush().expect("flush keystrokes");
    }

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
                panic!("the relay exited ({status:?}) before it showed `{needle}`:\n{shown}");
            }
            std::thread::sleep(Duration::from_millis(50));
        }
    }
}

impl Drop for RelayRepl {
    fn drop(&mut self) {
        let _ = self.child.kill();
    }
}

/// BT-5971: beamtalk-uat's J6 step, sent the way uat sends it: a project with a live
/// actor class, the REPL started through uat's own `ConPTY` relay, a private epmd, an
/// isolated home. `[true] whileTrue: [1 + 1]`, then a raw `\x03` two seconds later.
/// The REPL must say `Interrupted` within 30 s and answer `1 + 1`.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn ctrl_c_interrupts_an_evaluation_through_the_uat_relay_bt_5971() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src").join("counter.bt"),
        UAT_COUNTER_SOURCE,
    )
    .expect("write counter.bt");
    let home = tempfile::tempdir().expect("an isolated home");
    let epmd = cli_common::PrivateEpmd::new();
    let (bin, bundle) = cli_common::beamtalk_under_test();
    let _stop = RelayWorkspaceStop {
        bin,
        project: project.path().to_path_buf(),
        home: home.path().to_path_buf(),
        epmd: epmd.0,
        bundle,
    };
    let mut repl = RelayRepl::start(project.path(), home.path(), &epmd);

    let from = repl.shown().len();
    repl.type_keys("[true] whileTrue: [1 + 1]\r");
    // sleep: let the evaluation start before the interrupt arrives (uat waits 2 s).
    std::thread::sleep(Duration::from_secs(2));
    repl.type_keys("\x03");
    let interrupted = repl.wait_for(from, "Interrupted", Duration::from_secs(30));
    repl.wait_for(interrupted, "\n>", Duration::from_secs(30));
    let from = repl.shown().len();
    repl.type_keys("1 + 1\r");
    let end = repl.wait_for(from, "\n>", Duration::from_secs(30));
    assert!(
        has_line(&repl.shown()[from..end], "2"),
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

    /// After an error's output a console parks the cursor at the end of the row
    /// (`ESC [ 200 C`) before the carriage return that starts the prompt's row
    /// (taken from a CI run). That is not a space before the prompt.
    #[test]
    fn a_whole_row_cursor_move_is_not_a_space() {
        let shown = Stripper::default()
            .feed(b"(7 frames hidden)\r\n\x1b[?25l\x1b[200C\r>\x1b[K\x1b[1C\x1b[?25h");
        assert_eq!(shown, "(7 frames hidden)\n> ");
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
