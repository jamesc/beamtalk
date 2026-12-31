// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Follow the test node of `beamtalk test` while it runs (BT-7169, BT-7142).
//!
//! The node writes records to its stdout among whatever the tests print there
//! (`beamtalk_test_report.erl` describes them). Each starts with a mark that is
//! random and new for the run, so nothing a test prints is taken for a record.
//! From them this module
//!
//! - reports each class as it finishes, and what is still running when nothing was
//!   reported for a while;
//! - keeps what each test logs, for the report of the tests that fail. The log is
//!   kept here and not in the node, so that it is still there when the node dies;
//! - shows what was going on when the run ends without a result, or is stopped.
//!
//! **DDD Context:** CLI / Test System

use super::execution::{eunit_counts, unfinished_log};
use super::failure::{Colors, Failure};
use crate::commands::OutputFormat;
use crate::commands::repl::color::Painter;
use beamtalk_process::{errln, tether};
use miette::{IntoDiagnostic, Result, WrapErr};
use std::collections::{HashSet, VecDeque};
use std::io::Read;
use std::process::Command;
use std::sync::mpsc::{RecvTimeoutError, sync_channel};
use std::time::{Duration, Instant};

/// How long nothing may be reported before the run says what it is doing.
const SILENCE: Duration = Duration::from_secs(30);

/// How often the run looks for a signal while the node writes nothing.
const TICK: Duration = Duration::from_millis(200);
/// How long the last output of a stopped node is read, if it writes on and on.
const LAST_OUTPUT: Duration = Duration::from_secs(1);

/// The most kept of one test's log, in bytes: half from its start, half from its
/// end.
const LOG_LIMIT: usize = 64 * 1024;

/// What a log line belongs to: a test, or a class (or native module) outside its
/// tests.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Scope {
    class: String,
    test: Option<String>,
}

impl std::fmt::Display for Scope {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.test {
            Some(test) => write!(f, "{}>>{test}", self.class),
            None => write!(f, "{}", self.class),
        }
    }
}

/// Text with a size limit: the start and the end are kept.
#[derive(Debug, Default)]
struct Excerpt {
    head: Vec<String>,
    head_bytes: usize,
    tail: VecDeque<String>,
    tail_bytes: usize,
    left_out: usize,
}

impl Excerpt {
    fn push(&mut self, entry: &str) {
        const HALF: usize = LOG_LIMIT / 2;
        let mut entry = entry.trim_end_matches(['\n', '\r']).to_string();
        if entry.len() > HALF {
            let cut = (0..=HALF).rev().find(|i| entry.is_char_boundary(*i));
            let rest = entry.split_off(cut.unwrap_or(0));
            entry = format!("{entry}\n... ({} bytes left out)", rest.len());
        }
        if self.tail.is_empty() && self.head_bytes + entry.len() <= HALF {
            self.head_bytes += entry.len();
            self.head.push(entry);
            return;
        }
        self.tail_bytes += entry.len();
        self.tail.push_back(entry);
        while self.tail_bytes > HALF && self.tail.len() > 1 {
            if let Some(dropped) = self.tail.pop_front() {
                self.tail_bytes -= dropped.len();
                self.left_out += 1;
            }
        }
    }

    fn is_empty(&self) -> bool {
        self.head.is_empty() && self.tail.is_empty()
    }

    /// The text, indented; `unit` names what an entry is.
    fn render(&self, indent: &str, unit: &str) -> String {
        let left_out =
            (self.left_out > 0).then(|| format!("... ({} {unit} left out)", self.left_out));
        let entries = self.head.iter().chain(&left_out).chain(&self.tail);
        let mut shown = String::new();
        for line in entries.flat_map(|entry| entry.lines()) {
            shown.extend([indent, line, "\n"]);
        }
        shown
    }
}

/// The log of one [`Scope`].
#[derive(Debug)]
struct ScopeLog {
    scope: Scope,
    text: Excerpt,
    messages: usize,
    /// What processes of tests that had passed logged while this ran. A server
    /// that one test started may serve the next, so it can be about this one.
    meanwhile: Excerpt,
    /// The scope has ended; a process that it started may still log.
    ended: bool,
    /// Ended without a failure, so its log is only counted.
    passed: bool,
    late: bool,
}

/// What the tests of a run logged, for the report at its end.
#[derive(Debug, Default)]
pub(super) struct RunLog {
    scopes: Vec<ScopeLog>,
    /// Log messages of what passed.
    of_passed: usize,
    /// The run is of native modules, whose log is not split by test.
    native: bool,
}

impl RunLog {
    fn entry(&mut self, scope: &Scope) -> &mut ScopeLog {
        // From the end: it is nearly always one that started last.
        let index = self.scopes.iter().rposition(|s| s.scope == *scope);
        let index = index.unwrap_or_else(|| {
            self.scopes.push(ScopeLog {
                scope: scope.clone(),
                text: Excerpt::default(),
                messages: 0,
                meanwhile: Excerpt::default(),
                ended: false,
                passed: false,
                late: false,
            });
            self.scopes.len() - 1
        });
        &mut self.scopes[index]
    }

    /// Keep `text`, which a process of `scope` logged while the tests or classes
    /// `running` ran.
    fn push(&mut self, scope: &Scope, running: &[Scope], text: &str) {
        let entry = self.entry(scope);
        if entry.passed {
            self.of_passed += 1;
            for scope in running {
                self.entry(scope).meanwhile.push(text);
            }
            return;
        }
        entry.messages += 1;
        if entry.ended && !entry.late {
            entry.late = true;
            entry.text.push("-- logged after it had ended:");
        }
        entry.text.push(text);
    }

    fn end(&mut self, scope: &Scope, passed: bool) {
        let entry = self.entry(scope);
        entry.ended = true;
        entry.passed = passed;
        if passed {
            entry.text = Excerpt::default();
            entry.meanwhile = Excerpt::default();
            let messages = std::mem::take(&mut entry.messages);
            self.of_passed += messages;
        }
    }

    /// How many log messages came from tests that passed.
    pub(super) fn of_passed(&self) -> usize {
        self.of_passed
    }

    /// The log to show with the failure of `test` in `class`, once: the test's own
    /// and, with the first failure of the class, what the class logged outside its
    /// tests. Ends in a newline unless it is empty.
    pub(super) fn take_for_failure(&mut self, class: &str, test: &str) -> String {
        let mut shown = String::new();
        for test in [Some(test), None] {
            let index = self
                .scopes
                .iter()
                .position(|s| s.scope.class == class && s.scope.test.as_deref() == test);
            if let Some(index) = index {
                let log = self.scopes.remove(index);
                shown.push_str(&self.render(&log));
            }
        }
        shown
    }

    /// What is left after every failure took its log: of tests that never ended.
    pub(super) fn take_rest(&mut self) -> String {
        let rest = std::mem::take(&mut self.scopes);
        rest.iter().map(|log| self.render(log)).collect()
    }

    fn render(&self, log: &ScopeLog) -> String {
        let outside = if self.native || log.scope.test.is_some() {
            ""
        } else {
            " outside its tests"
        };
        let own = format!("  log of {}{outside}:", log.scope);
        let meanwhile = "  logged meanwhile by processes of tests that had passed:";
        let mut shown = String::new();
        for (title, text) in [(own.as_str(), &log.text), (meanwhile, &log.meanwhile)] {
            if !text.is_empty() {
                let text = text.render("    ", "log messages");
                shown.extend([title, "\n", text.as_str()]);
            }
        }
        shown
    }
}

/// The record of the run's result.
#[derive(Debug)]
pub(super) struct RunnerResult {
    /// The JSON document of `beamtalk_test_runner:result_to_json/1`.
    pub(super) json: String,
    /// The table of a profiled run.
    pub(super) profile_text: Option<String>,
}

/// One native module that ended.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct NativeModule {
    pub(super) name: String,
    /// `(passed, failed, skipped)`.
    pub(super) counts: (usize, usize, usize),
    /// What `EUnit` and the module printed.
    pub(super) output: String,
}

/// What a finished run told.
#[derive(Debug)]
pub(super) struct Run {
    pub(super) result: Option<RunnerResult>,
    /// The native modules that ended.
    pub(super) native: Vec<NativeModule>,
    /// What was printed after the last of them.
    pub(super) unfinished_output: String,
    pub(super) log: RunLog,
    /// The classes already reported.
    pub(super) reported: HashSet<String>,
}

/// Where a line of the report goes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum To {
    /// The report: stdout, or stderr with `--format json`.
    Report,
    Stderr,
}

/// Writes a line of the report.
type Say<'a> = Box<dyn FnMut(To, &dyn std::fmt::Display) + 'a>;

/// What the run has told so far.
struct Monitor<'a> {
    mark: Vec<u8>,
    quiet: bool,
    native: bool,
    /// The colours of stderr.
    painter: Painter,
    say: Say<'a>,
    last_said: Instant,
    running: Vec<(Scope, Instant)>,
    tests_ended: usize,
    failures: Vec<(Scope, String)>,
    /// What the tests printed, for a run that ends without a result.
    printed: Excerpt,
    run: Run,
}

impl<'a> Monitor<'a> {
    fn new(
        mark: &str,
        quiet: bool,
        native: bool,
        say: impl FnMut(To, &dyn std::fmt::Display) + 'a,
    ) -> Self {
        Self {
            mark: mark.as_bytes().to_vec(),
            quiet,
            native,
            painter: Painter::PLAIN,
            say: Box::new(say),
            last_said: Instant::now(),
            running: Vec::new(),
            tests_ended: 0,
            failures: Vec::new(),
            printed: Excerpt::default(),
            run: Run {
                result: None,
                native: Vec::new(),
                unfinished_output: String::new(),
                log: RunLog {
                    native,
                    ..RunLog::default()
                },
                reported: HashSet::new(),
            },
        }
    }

    fn say(&mut self, to: To, line: impl std::fmt::Display) {
        (self.say)(to, &line);
        self.last_said = Instant::now();
    }

    /// Take one line of the node's stdout. A record can follow text that a test
    /// printed without a newline.
    fn line(&mut self, line: &[u8]) {
        let at = line
            .windows(self.mark.len())
            .position(|window| window == self.mark);
        let printed = &line[..at.unwrap_or(line.len())];
        if !printed.is_empty() {
            self.output(&String::from_utf8_lossy(printed));
        }
        let Some(at) = at else { return };
        let record = &line[at + self.mark.len()..];
        match serde_json::from_slice::<serde_json::Value>(record) {
            Ok(record) => self.record(&record),
            // Another program wrote to the same stdout in the middle of it.
            Err(error) => {
                let text = String::from_utf8_lossy(record).into_owned();
                self.say(
                    To::Stderr,
                    format!("warning: unreadable report from the test node ({error}): {text}"),
                );
            }
        }
    }

    fn output(&mut self, text: &str) {
        if self.native {
            self.run.unfinished_output.push_str(text);
        } else {
            self.printed.push(text);
        }
    }

    fn record(&mut self, record: &serde_json::Value) {
        let text = |key: &str| record[key].as_str().unwrap_or_default().to_string();
        let count =
            |key: &str| usize::try_from(record[key].as_u64().unwrap_or(0)).unwrap_or(usize::MAX);
        let scope = Scope {
            class: text("class"),
            test: record["test"].as_str().map(String::from),
        };
        match record["event"].as_str().unwrap_or_default() {
            "start" => self.running.push((scope, Instant::now())),
            "log" => {
                let running = self.running_scopes();
                let running: Vec<Scope> = running.iter().map(|(s, _)| s.clone()).collect();
                // Native modules run one at a time, but `EUnit`'s server stays in
                // the scope of the first one.
                let scope = match running.first() {
                    Some(module) if self.native => module,
                    _ => &scope,
                };
                self.run.log.push(scope, &running, &text("text"));
            }
            "test_end" => {
                self.tests_ended += 1;
                let failed = record["status"] == "fail";
                self.end(&scope, !failed);
                if failed {
                    self.failures.push((scope, text("message")));
                }
            }
            "class_end" => {
                let failed = count("failed");
                self.end(&scope, failed == 0);
                let line = class_line(&scope.class, count("passed"), failed, count("skipped"));
                self.class_ended(scope.class, &line, failed + count("skipped") == 0);
            }
            "native_end" => {
                let output = std::mem::take(&mut self.run.unfinished_output);
                let counts = eunit_counts(&output, record["ok"] == true);
                let (passed, failed, skipped) = counts;
                self.end(&scope, failed == 0);
                let line = class_line(
                    &format!("{} (native)", scope.class),
                    passed,
                    failed,
                    skipped,
                );
                self.run.native.push(NativeModule {
                    name: scope.class.clone(),
                    counts,
                    output,
                });
                self.class_ended(scope.class, &line, failed + skipped == 0);
            }
            "result" => {
                self.run.result = Some(RunnerResult {
                    json: text("result"),
                    profile_text: record["profileText"].as_str().map(String::from),
                });
            }
            // A newer or older runtime than this binary; nothing depends on it.
            other => tracing::warn!(event = other, "unknown record from the test node"),
        }
    }

    fn end(&mut self, scope: &Scope, passed: bool) {
        self.running.retain(|(running, _)| running != scope);
        self.run.log.end(scope, passed);
    }

    fn class_ended(&mut self, class: String, line: &str, all_passed: bool) {
        self.run.reported.insert(class);
        if !(all_passed && self.quiet) {
            self.say(To::Report, line);
        }
    }

    /// Say what is running if nothing was said for `silence`.
    fn note_silence(&mut self, silence: Duration) {
        if self.last_said.elapsed() < silence {
            return;
        }
        let running = self.running_scopes();
        let doing = if running.is_empty() {
            "waiting for the test node".to_string()
        } else {
            let running: Vec<String> = running
                .iter()
                .map(|(scope, since)| format!("{scope} ({} s)", since.elapsed().as_secs()))
                .collect();
            format!("running {}", running.join(", "))
        };
        let done = if self.native {
            String::new()
        } else {
            format!("{} tests done, ", self.tests_ended)
        };
        self.say(To::Stderr, format!("  ... {done}{doing}"));
    }

    /// What runs now: the tests, and the classes that are between two tests or in
    /// their `setUpOnce`.
    fn running_scopes(&self) -> Vec<&(Scope, Instant)> {
        self.running
            .iter()
            .filter(|(scope, _)| {
                scope.test.is_some()
                    || !self
                        .running
                        .iter()
                        .any(|(other, _)| other.test.is_some() && other.class == scope.class)
            })
            .collect()
    }

    /// Show all that a run which ends without a result has told: the failures, what
    /// was running, and what those logged. `with_output` adds what they printed.
    fn report_unfinished(&mut self, with_output: bool) {
        for module in std::mem::take(&mut self.run.native) {
            if module.counts.1 > 0 {
                self.say(To::Stderr, module.output.trim_end());
            }
        }
        for (i, (scope, message)) in std::mem::take(&mut self.failures).iter().enumerate() {
            let test = scope.test.as_deref().unwrap_or_default();
            let log = self.run.log.take_for_failure(&scope.class, test);
            let failure = Failure {
                class: Some(&scope.class),
                test,
                error: message,
                frames: None,
                log: &log,
            };
            if i > 0 {
                self.say(To::Stderr, "");
            }
            self.say(To::Stderr, failure.render(self.painter));
        }
        let running: Vec<String> = self
            .running_scopes()
            .iter()
            .map(|(scope, since)| {
                format!(
                    "still running: {scope} ({:.1} s)",
                    since.elapsed().as_secs_f64()
                )
            })
            .collect();
        for line in running {
            self.say(To::Stderr, &line);
        }
        // `EUnit`'s, which names the test that runs.
        let native_output = std::mem::take(&mut self.run.unfinished_output);
        if !native_output.is_empty() {
            self.say(To::Stderr, native_output.trim_end());
        }
        if let Some(rest) = unfinished_log(&mut self.run.log, self.painter) {
            self.say(To::Stderr, rest);
        }
        if with_output {
            let printed = std::mem::take(&mut self.printed);
            if !printed.is_empty() {
                let printed = printed.render("    ", "lines");
                self.say(
                    To::Stderr,
                    format!("  the tests printed:\n{}", printed.trim_end()),
                );
            }
        }
    }
}

/// The line that reports a finished class.
pub(super) fn class_line(name: &str, passed: usize, failed: usize, skipped: usize) -> String {
    let total = passed + failed + skipped;
    if failed > 0 {
        format!("  {name}: {total} tests, {passed} passed, {failed} failed \u{2717}")
    } else if skipped > 0 {
        format!("  {name}: {total} tests, {passed} passed, {skipped} skipped \u{2713}")
    } else {
        format!("  {name}: {total} tests, {total} passed \u{2713}")
    }
}

/// A new mark for the records of one run.
pub(super) fn new_mark() -> String {
    format!("@@beamtalk-{:032x}@@", rand::random::<u128>())
}

/// How a run is reported while it goes on.
#[derive(Debug, Clone, Copy)]
pub(super) struct Reporting {
    pub(super) format: OutputFormat,
    pub(super) colors: Colors,
    /// `--quiet`: no line for a class whose tests all passed.
    pub(super) quiet: bool,
    /// The node runs native `EUnit` modules, not test classes.
    pub(super) native: bool,
}

/// Run the test node `cmd`, whose records start with `mark`, to its end. If a signal
/// stops the run, `show_earlier` shows the failures of the nodes before this one.
///
/// # Errors
///
/// The node can't be run, or test classes end without a result; what the node was
/// doing is on stderr then. (A run of native modules that ends early is an answer:
/// it lacks the modules that did not end.)
pub(super) fn run_node(
    cmd: &mut Command,
    mark: &str,
    reporting: Reporting,
    show_earlier: impl FnOnce(),
) -> Result<Run> {
    let signal = StopSignal::watch();
    let spawned = tether::spawn_node(cmd.stdout(std::process::Stdio::piped()));
    let (mut child, _tether) = spawned
        .into_diagnostic()
        .wrap_err("Failed to start the test node")?;
    let stdout = child.stdout.take().expect("stdout is piped");
    let mut monitor = Monitor::new(
        mark,
        reporting.quiet,
        reporting.native,
        |to, line| match to {
            To::Report => crate::commands::human_line(reporting.format, line),
            To::Stderr => errln!("{line}"),
        },
    );
    monitor.painter = reporting.colors.stderr;
    let stopped = follow(&mut monitor, stdout, SILENCE, || signal.received())
        .into_diagnostic()
        .wrap_err("Failed to read from the test node")?;
    if let Some(stopped) = stopped {
        show_earlier();
        monitor.report_unfinished(false);
        // The node ends with this process (`tether`).
        StopSignal::stop(stopped);
    }
    let status = child
        .wait()
        .into_diagnostic()
        .wrap_err("Failed to wait for the test node")?;
    if !reporting.native && monitor.run.result.is_none() {
        monitor.report_unfinished(true);
        miette::bail!("The test node ended before the tests did ({status})");
    }
    Ok(monitor.run)
}

/// Hand each line of `stdout` to `monitor` until it ends (`None`) or `stopped`
/// answers a signal. What the node had written by then is still read.
fn follow(
    monitor: &mut Monitor<'_>,
    mut stdout: impl Read + Send + 'static,
    silence: Duration,
    mut stopped: impl FnMut() -> Option<i32>,
) -> std::io::Result<Option<i32>> {
    // Bounded: a node that writes faster than its log is shown must wait.
    let (send, chunks) = sync_channel(64);
    std::thread::spawn(move || {
        let mut chunk = vec![0; 16 * 1024];
        loop {
            let read = match stdout.read(&mut chunk) {
                Ok(0) => return,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                read => read.map(|n| chunk[..n].to_vec()),
            };
            let failed = read.is_err();
            if send.send(read).is_err() || failed {
                return;
            }
        }
    });
    // Bytes: what a test prints need not be UTF-8.
    let mut unfinished = Vec::new();
    let mut signal = None;
    let mut deadline = None;
    loop {
        if signal.is_none() {
            signal = stopped();
        }
        if signal.is_some() {
            let deadline = *deadline.get_or_insert_with(|| Instant::now() + LAST_OUTPUT);
            if Instant::now() >= deadline {
                break;
            }
        }
        match chunks.recv_timeout(TICK) {
            Ok(chunk) => take_lines(monitor, &mut unfinished, &chunk?),
            // Nothing more was written.
            Err(RecvTimeoutError::Timeout) if signal.is_some() => break,
            Err(RecvTimeoutError::Timeout) => {}
            Err(RecvTimeoutError::Disconnected) => {
                // The signal may have ended the node as well.
                signal = signal.or_else(&mut stopped);
                break;
            }
        }
        if signal.is_none() {
            monitor.note_silence(silence);
        }
    }
    if !unfinished.is_empty() {
        monitor.line(&unfinished);
    }
    Ok(signal)
}

/// Hand the lines that `chunk` completes to `monitor`; the rest stays in `unfinished`.
fn take_lines(monitor: &mut Monitor<'_>, unfinished: &mut Vec<u8>, chunk: &[u8]) {
    for part in chunk.split_inclusive(|byte| *byte == b'\n') {
        unfinished.extend_from_slice(part);
        if part.ends_with(b"\n") {
            monitor.line(unfinished);
            unfinished.clear();
        }
    }
}

/// The signals that stop a run (Ctrl-C, a CI job's time limit), taken so that the
/// run can say what it was doing. A second one ends the process at once.
struct StopSignal {
    #[cfg(unix)]
    received: std::sync::Arc<std::sync::atomic::AtomicUsize>,
    #[cfg(windows)]
    received: std::sync::Arc<std::sync::atomic::AtomicBool>,
}

#[cfg(unix)]
impl StopSignal {
    fn watch() -> Self {
        use signal_hook::consts::{SIGINT, SIGTERM};
        use std::sync::Arc;
        use std::sync::atomic::{AtomicBool, AtomicUsize};
        // One set for the process: the run can have two nodes.
        static WATCHED: std::sync::OnceLock<Arc<AtomicUsize>> = std::sync::OnceLock::new();
        let received = WATCHED.get_or_init(|| {
            let received = Arc::new(AtomicUsize::new(0));
            let seen = Arc::new(AtomicBool::new(false));
            for signal in [SIGINT, SIGTERM] {
                // In this order: the first signal arms the default for the second.
                let _ = signal_hook::flag::register_conditional_default(signal, Arc::clone(&seen));
                let _ = signal_hook::flag::register(signal, Arc::clone(&seen));
                let value = usize::try_from(signal).unwrap_or_default();
                let _ = signal_hook::flag::register_usize(signal, Arc::clone(&received), value);
            }
            received
        });
        Self {
            received: Arc::clone(received),
        }
    }

    fn received(&self) -> Option<i32> {
        let signal = self.received.load(std::sync::atomic::Ordering::SeqCst);
        i32::try_from(signal).ok().filter(|signal| *signal != 0)
    }

    /// End as if the signal had not been taken, so the caller sees the same status.
    fn stop(signal: i32) -> ! {
        let _ = signal_hook::low_level::emulate_default_handler(signal);
        std::process::exit(128 + signal)
    }
}

#[cfg(windows)]
impl StopSignal {
    fn watch() -> Self {
        Self {
            received: crate::commands::util::sigint_flag(),
        }
    }

    fn received(&self) -> Option<i32> {
        self.received
            .load(std::sync::atomic::Ordering::SeqCst)
            .then_some(windows_sys::Win32::Foundation::STATUS_CONTROL_C_EXIT)
    }

    fn stop(status: i32) -> ! {
        std::process::exit(status)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::cell::RefCell;

    const MARK: &str = "@@mark@@";

    /// Feed `lines` to a monitor and answer what it said and the run.
    fn monitored(quiet: bool, native: bool, lines: &[&str]) -> (Vec<(To, String)>, Run) {
        let said = RefCell::new(Vec::new());
        let mut monitor = Monitor::new(MARK, quiet, native, |to, line| {
            said.borrow_mut().push((to, line.to_string()));
        });
        for line in lines {
            monitor.line(format!("{line}\n").as_bytes());
        }
        let run = std::mem::replace(
            &mut monitor.run,
            Monitor::new(MARK, quiet, native, |_, _| {}).run,
        );
        drop(monitor);
        (said.into_inner(), run)
    }

    fn log(class: &str, test: &str, message: &str) -> String {
        format!(r#"{MARK}{{"event":"log","class":"{class}","test":"{test}","text":"{message}"}}"#)
    }

    fn test_end(class: &str, test: &str, status: &str) -> String {
        format!(
            r#"{MARK}{{"event":"test_end","class":"{class}","test":"{test}","status":"{status}","message":"why"}}"#
        )
    }

    /// BT-7142
    #[test]
    fn what_a_test_prints_is_never_the_result() {
        let printed = r#"{"event":"result","result":"{\"total\":9}"}"#;
        let real = r#"{"event":"result","result":"{\"total\":1}","profileText":null}"#;
        let (_, run) = monitored(
            false,
            false,
            &[
                printed,
                "@@mark@ {\"total\":7}",
                &format!("no newline{MARK}{real}"),
                printed,
            ],
        );
        assert_eq!(run.result.expect("result").json, r#"{"total":1}"#);
    }

    #[test]
    fn a_class_is_reported_when_it_ends() {
        let end = |class: &str, failed: usize| {
            format!(
                r#"{MARK}{{"event":"class_end","class":"{class}","total":2,"passed":{},"failed":{failed},"skipped":0}}"#,
                2 - failed
            )
        };
        let lines = [end("B", 0), end("A", 1)];
        let lines = [lines[0].as_str(), lines[1].as_str()];
        let (said, run) = monitored(false, false, &lines);
        assert_eq!(
            said,
            [
                (To::Report, "  B: 2 tests, 2 passed \u{2713}".to_string()),
                (
                    To::Report,
                    "  A: 2 tests, 1 passed, 1 failed \u{2717}".to_string()
                ),
            ]
        );
        assert!(run.reported.contains("A") && run.reported.contains("B"));
        let (said, _) = monitored(true, false, &lines);
        assert_eq!(said.len(), 1, "{said:?}");
    }

    #[test]
    fn a_failing_test_shows_its_own_log_only() {
        let lines = [
            log("A", "bad", "one"),
            log("A", "good", "two"),
            log("B", "bad", "three"),
            format!(r#"{MARK}{{"event":"log","class":"A","text":"setUpOnce"}}"#),
            test_end("A", "bad", "fail"),
            test_end("A", "good", "pass"),
            log("A", "bad", "four"),
            log("A", "good", "five"),
        ];
        let lines: Vec<&str> = lines.iter().map(String::as_str).collect();
        let (said, mut run) = monitored(false, false, &lines);
        assert_eq!(said, []);
        assert_eq!(
            run.log.take_for_failure("A", "bad"),
            "  log of A>>bad:\n    one\n    -- logged after it had ended:\n    four\n\
             \x20 log of A outside its tests:\n    setUpOnce\n"
        );
        // Of the passing test, before and after its end.
        assert_eq!(run.log.of_passed(), 2);
        // `B>>bad` never ended: its class was killed.
        assert_eq!(run.log.take_rest(), "  log of B>>bad:\n    three\n");
        assert_eq!(run.log.take_rest(), "");
    }

    /// A server that one test started can log because of the next.
    #[test]
    fn a_failing_test_shows_what_the_processes_of_earlier_tests_logged() {
        let start =
            |test: &str| format!(r#"{MARK}{{"event":"start","class":"A","test":"{test}"}}"#);
        let lines = [
            start("first"),
            test_end("A", "first", "pass"),
            log("A", "first", "before"),
            start("bad"),
            log("A", "first", "during"),
            test_end("A", "bad", "fail"),
            log("A", "first", "after"),
        ];
        let lines: Vec<&str> = lines.iter().map(String::as_str).collect();
        let (_, mut run) = monitored(false, false, &lines);
        assert_eq!(
            run.log.take_for_failure("A", "bad"),
            "  logged meanwhile by processes of tests that had passed:\n    during\n"
        );
        assert_eq!(run.log.of_passed(), 3);
    }

    #[test]
    fn a_long_log_keeps_its_start_and_its_end() {
        let mut text = Excerpt::default();
        let line = |i: usize| format!("{i:09}");
        for i in 0..20_000 {
            text.push(&line(i));
        }
        let shown = text.render("", "log messages");
        let kept = shown.lines().count() - 1;
        assert!(shown.starts_with(&format!("{}\n", line(0))));
        assert!(shown.ends_with(&format!("{}\n", line(19_999))));
        assert!(shown.contains(&format!("... ({} log messages left out)", 20_000 - kept)));
        assert!(text.head_bytes + text.tail_bytes <= LOG_LIMIT);

        let mut text = Excerpt::default();
        text.push(&"\u{e9}".repeat(LOG_LIMIT));
        let shown = text.render("", "log messages");
        assert!(shown.ends_with(&format!("... ({} bytes left out)\n", LOG_LIMIT * 3 / 2)));
    }

    #[test]
    fn a_run_without_a_result_shows_what_it_was_doing() {
        let said = RefCell::new(String::new());
        let mut monitor = Monitor::new(MARK, false, false, |to, line| {
            assert_eq!(to, To::Stderr);
            said.borrow_mut().push_str(&line.to_string());
            said.borrow_mut().push('\n');
        });
        let start = |json: &str| format!("{MARK}{{\"event\":\"start\",{json}}}\n");
        for line in [
            start(r#""class":"A""#),
            start(r#""class":"A","test":"bad""#),
            log("A", "bad", "first") + "\n",
            test_end("A", "bad", "fail") + "\n",
            test_end("A", "worse", "fail") + "\n",
            start(r#""class":"A","test":"hangs""#),
            log("A", "hangs", "second") + "\n",
            start(r#""class":"B""#),
        ] {
            monitor.line(line.as_bytes());
        }
        // Not UTF-8, and cut off in the middle of a line.
        monitor.line(b"caf\xe9");
        monitor.report_unfinished(true);
        drop(monitor);
        let said = said.into_inner();
        for expected in [
            "FAIL A bad: why\n  log of A>>bad:\n    first\n\nFAIL A worse: why\n",
            "still running: A>>hangs (",
            "still running: B (",
            "  log of A>>hangs:\n    second\n",
            "  the tests printed:\n    caf\u{fffd}\n",
        ] {
            assert!(said.contains(expected), "no {expected:?} in\n{said}");
        }
        assert!(!said.contains("still running: A ("), "{said}");
    }

    #[test]
    fn a_silent_run_says_what_it_is_doing() {
        let said = RefCell::new(Vec::new());
        let mut monitor = Monitor::new(MARK, false, false, |_, line| {
            said.borrow_mut().push(line.to_string());
        });
        let start = format!(r#"{MARK}{{"event":"start","class":"A","test":"slow"}}"#);
        monitor.line(start.as_bytes());
        monitor.note_silence(Duration::from_hours(1));
        assert!(said.borrow().is_empty());
        monitor.note_silence(Duration::ZERO);
        assert_eq!(
            *said.borrow(),
            ["  ... 0 tests done, running A>>slow (0 s)"]
        );
    }

    #[test]
    fn a_native_module_takes_the_output_before_its_end() {
        let end = |module: &str, ok: bool| {
            format!(r#"{MARK}{{"event":"native_end","class":"{module}","ok":{ok}}}"#)
        };
        let (said, run) = monitored(
            false,
            true,
            &[
                "  All 2 tests passed.",
                &end("a_tests", true),
                "*failed*",
                &end("b_tests", false),
                "cut off",
            ],
        );
        let modules: Vec<_> = run.native.iter().map(|m| (&*m.name, m.counts)).collect();
        assert_eq!(modules, [("a_tests", (2, 0, 0)), ("b_tests", (0, 1, 0))]);
        assert_eq!(run.native[1].output, "*failed*\n");
        assert_eq!(run.unfinished_output, "cut off\n");
        assert_eq!(said[0].1, "  a_tests (native): 2 tests, 2 passed \u{2713}");
    }

    #[test]
    fn following_stops_at_the_end_or_at_a_signal() {
        let mut monitor = Monitor::new(MARK, false, false, |_, _| {});
        let result = format!("{MARK}{{\"event\":\"result\",\"result\":\"{{}}\"}}");
        let input = std::io::Cursor::new(format!("\u{0}\n{result}"));
        let stopped = follow(&mut monitor, input, SILENCE, || None).unwrap();
        assert_eq!(stopped, None);
        assert!(monitor.run.result.is_some());
        let input = std::io::Cursor::new("printed before the signal");
        let mut monitor = Monitor::new(MARK, false, true, |_, _| {});
        let stopped = follow(&mut monitor, input, SILENCE, || Some(15)).unwrap();
        assert_eq!(stopped, Some(15));
        assert_eq!(monitor.run.unfinished_output, "printed before the signal");
        // A signal that is seen only after the output ended.
        let mut asked = 0;
        let signal = || {
            asked += 1;
            (asked > 1).then_some(15)
        };
        let input = std::io::Cursor::new(Vec::new());
        assert_eq!(
            follow(&mut monitor, input, SILENCE, signal).unwrap(),
            Some(15)
        );
    }
}
