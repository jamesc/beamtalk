// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! End-to-end tests of the `beamtalk-exec` binary over its port protocol
//! (BT-5195): `{packet, 4}` ETF commands on stdin, events on stdout.
//!
//! `BEAMTALK_EXEC_TEST_BIN` overrides the binary under test, so the same tests
//! can be pointed at an older build to show what they catch.

mod support;

use std::io::{self, Read, Write};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{self, Receiver};
use std::thread;
use std::time::{Duration, Instant};

use beamtalk_etf::{self as etf, atom, int_term, term_to_bytes, term_to_string};
use eetf::Term;
use support::{
    HANG_GUARD, command, is_event, payload, spawn_with as spawn, strs,
    write_stdin_term as write_stdin,
};

fn exec_binary() -> String {
    std::env::var("BEAMTALK_EXEC_TEST_BIN")
        .unwrap_or_else(|_| env!("CARGO_BIN_EXE_beamtalk-exec").to_string())
}

/// A running port: commands in, decoded events out.
struct PortProcess {
    process: Child,
    commands: Option<ChildStdin>,
    events: Receiver<Term>,
    seen: Vec<Term>,
}

impl PortProcess {
    fn start() -> Self {
        Self::start_stalled(Duration::ZERO)
    }

    /// Start a port whose events are not read for `stall`: its stdout pipe
    /// fills, so its sends block as they would under BEAM backpressure.
    fn start_stalled(stall: Duration) -> Self {
        Self::launch(Command::new(exec_binary()), stall)
    }

    fn launch(mut command: Command, stall: Duration) -> Self {
        let mut process = command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .expect("start beamtalk-exec");
        let commands = process.stdin.take();
        let mut stdout = process.stdout.take().expect("stdout");
        let (tx, events) = mpsc::channel();
        thread::spawn(move || {
            // sleep: models a backpressured BEAM that reads nothing for `stall`.
            thread::sleep(stall);
            while let Ok(Some(packet)) = etf::read_packet(&mut stdout) {
                let term = Term::decode(io::Cursor::new(packet)).expect("decode event");
                if tx.send(term).is_err() {
                    break;
                }
            }
        });
        Self {
            process,
            commands,
            events,
            seen: Vec::new(),
        }
    }

    fn send(&mut self, command: &Term) {
        let mut body = Vec::new();
        command.encode(&mut body).expect("encode");
        let stdin = self.commands.as_mut().expect("commands open");
        etf::write_packet(stdin, &body).expect("write command");
        stdin.flush().expect("flush");
    }

    /// Receive events until one matches; return it.
    fn wait_for(&mut self, what: &str, pred: impl Fn(&Term) -> bool) -> Term {
        let deadline = Instant::now() + HANG_GUARD;
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            match self.events.recv_timeout(left) {
                Ok(event) => {
                    self.seen.push(event.clone());
                    if pred(&event) {
                        return event;
                    }
                }
                Err(e) => panic!("no {what} within {HANG_GUARD:?} ({e}); saw {:?}", self.seen),
            }
        }
    }

    fn wait_for_exit(&mut self, child_id: i32) -> Term {
        let exit = self.wait_for(&format!("exit for child {child_id}"), |e| {
            is_event(e, "exit", child_id)
        });
        payload(&exit).clone()
    }

    fn output(&self, stream: &str, child_id: i32) -> Vec<u8> {
        self.seen
            .iter()
            .filter(|e| is_event(e, stream, child_id))
            .flat_map(|e| term_to_bytes(payload(e)).expect("binary payload"))
            .collect()
    }
}

impl Drop for PortProcess {
    fn drop(&mut self) {
        let _ = self.process.kill();
        let _ = self.process.wait();
    }
}

/// A shell command line that prints `text` and exits.
fn echo(text: &str) -> (&'static str, Vec<Term>) {
    if cfg!(windows) {
        ("cmd", strs(&["/c", &format!("echo {text}")]))
    } else {
        ("/bin/sh", strs(&["-c", &format!("echo {text}")]))
    }
}

/// A command that runs for minutes and never reads its stdin.
fn never_reads() -> (&'static str, Vec<Term>) {
    if cfg!(windows) {
        ("cmd", strs(&["/c", "ping -n 300 127.0.0.1 >nul"]))
    } else {
        ("/bin/sleep", strs(&["300"]))
    }
}

// ── Command loop ────────────────────────────────────────────────

#[test]
fn a_child_runs_to_completion_and_the_port_exits_at_eof() {
    let mut port = PortProcess::start();
    let (exe, args) = echo("hello");
    port.send(&spawn(1, exe, args));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    let out = String::from_utf8(port.output("stdout", 1)).unwrap();
    assert_eq!(out.trim_end(), "hello");

    drop(port.commands.take());
    let deadline = Instant::now() + HANG_GUARD;
    loop {
        if let Some(status) = port.process.try_wait().expect("try_wait") {
            assert!(status.success(), "{status:?}");
            break;
        }
        assert!(Instant::now() < deadline, "port did not exit at EOF");
        thread::sleep(Duration::from_millis(10)); // sleep: poll for the port to exit
    }
}

// ── BT-5195 item 3: malformed args ──────────────────────────────

/// Before BT-5195 the child was spawned with no arguments.
#[test]
fn malformed_args_are_answered_with_an_error_and_no_spawn() {
    let mut port = PortProcess::start();
    let (exe, mut args) = echo("never");
    args.push(atom("not_a_binary"));
    port.send(&spawn(3, exe, args));
    let error = port.wait_for("error event", |e| is_event(e, "error", 3));
    let reason = term_to_string(payload(&error)).expect("reason is a binary");
    assert!(reason.contains("args"), "{reason}");
    assert_eq!(port.wait_for_exit(3), int_term(-1));
    assert!(port.output("stdout", 3).is_empty(), "nothing ran");
}

// ── BT-5195 item 2: stdin off the command thread ────────────────

/// Before BT-5195 the first large write to a child that never reads blocked
/// the port's only command thread, so nothing else (not even `kill`) ran.
#[test]
fn a_child_that_never_reads_does_not_stall_the_port() {
    let mut port = PortProcess::start();
    let (exe, args) = never_reads();
    port.send(&spawn(1, exe, args));
    let chunk = vec![b'x'; 1 << 20];
    for _ in 0..80 {
        port.send(&write_stdin(1, &chunk));
    }
    let error = port.wait_for("queue-full error", |e| is_event(e, "error", 1));
    let reason = term_to_string(payload(&error)).unwrap();
    assert!(reason.contains("stdin queue full"), "{reason}");

    // Other children still work...
    let (exe, args) = echo("other");
    port.send(&spawn(2, exe, args));
    assert_eq!(port.wait_for_exit(2), int_term(0));
    // ...and so does `kill`.
    port.send(&command("kill", 1, vec![]));
    port.wait_for_exit(1);
}

/// BT-5248: every `write_stdin` gets one answer, in order, so the BEAM can
/// tell which write was dropped: `stdin_queued` for the ones accepted, `error`
/// for the one that overflowed the queue (and every one after it).
#[test]
fn every_write_is_answered_and_the_overflowing_one_gets_the_error() {
    let mut port = PortProcess::start();
    let (exe, args) = never_reads();
    port.send(&spawn(1, exe, args));
    let chunk = vec![b'x'; 1 << 20];
    let writes = 12;
    for _ in 0..writes {
        port.send(&write_stdin(1, &chunk));
    }
    let mut answers = Vec::new();
    for _ in 0..writes {
        let answer = port.wait_for("answer to a write", |e| {
            is_event(e, "stdin_queued", 1) || is_event(e, "error", 1)
        });
        answers.push(is_event(&answer, "stdin_queued", 1));
    }
    // An accepted write is acked first; once one is refused, all later ones are.
    assert!(answers[0], "the first write is accepted: {answers:?}");
    let first_refused = answers.iter().position(|ok| !ok).expect("one overflows");
    assert!(
        answers[first_refused..].iter().all(|ok| !ok),
        "no write is accepted after one was dropped: {answers:?}"
    );
    port.send(&command("kill", 1, vec![]));
    port.wait_for_exit(1);
}

// ── BT-5269: the writer thread reports each queued write ────────

/// A queued write that reaches the pipe is reported `stdin_written`, after
/// its `stdin_queued`. The child is this binary's own `--cat` mode, so the
/// test runs on every platform.
#[test]
fn a_write_the_child_takes_is_reported_written() {
    let mut port = PortProcess::start();
    port.send(&spawn(1, &exec_binary(), strs(&["--cat"])));
    port.send(&write_stdin(1, b"hello\n"));
    port.wait_for("stdin_queued", |e| is_event(e, "stdin_queued", 1));
    port.wait_for("stdin_written", |e| is_event(e, "stdin_written", 1));
    port.send(&command("close_stdin", 1, vec![]));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    assert_eq!(port.output("stdout", 1), b"hello\n");
}

/// Before BT-5269 a queued write whose child had closed its stdin was lost
/// with no event: only the next write got an `error`.
#[cfg(unix)]
#[test]
fn a_queued_write_whose_child_closed_stdin_is_reported_failed() {
    let mut port = PortProcess::start();
    port.send(&spawn(
        1,
        "/bin/sh",
        strs(&["-c", "exec 0<&-; echo closed; exec sleep 300"]),
    ));
    port.wait_for("stdout", |e| is_event(e, "stdout", 1));
    port.send(&write_stdin(1, b"lost\n"));
    port.wait_for("stdin_queued", |e| is_event(e, "stdin_queued", 1));
    let failed = port.wait_for("stdin_failed", |e| {
        is_event(e, "stdin_failed", 1) || is_event(e, "stdin_written", 1)
    });
    assert!(is_event(&failed, "stdin_failed", 1), "{failed:?}");
    let reason = term_to_string(payload(&failed)).expect("reason is a binary");
    assert!(reason.contains("no longer reads"), "{reason}");
    port.send(&command("kill", 1, vec![]));
    port.wait_for_exit(1);
}

// ── BT-5195 item 1: a grandchild holding the pipes ──────────────

/// Before BT-5195 `exit` waited for the pipes to close, which a background
/// grandchild never does.
#[cfg(unix)]
#[test]
fn exit_arrives_while_a_grandchild_holds_the_pipes() {
    let mut port = PortProcess::start();
    port.send(&spawn(1, "/bin/sh", strs(&["-c", "sleep 300 & echo $!"])));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    let grandchild: i32 = String::from_utf8(port.output("stdout", 1))
        .unwrap()
        .trim()
        .parse()
        .expect("grandchild pid");
    assert!(support::process_running(grandchild));
    // Its group is still killable through the port.
    port.send(&command("kill", 1, vec![]));
    support::wait_until_gone(grandchild);
}

/// BT-5774: the idle clock must not run while a reader is blocked sending
/// output to a backpressured port. The child writes more than the port's
/// stdout pipe holds and exits at once; nothing reads the port for longer
/// than the drain grace. Before the fix `exit` was sent once the reader had
/// been blocked for the grace, and the rest of the output was dropped.
#[cfg(unix)]
#[test]
fn exit_waits_for_a_reader_blocked_by_backpressure() {
    const BYTES: usize = 100 * 1024;
    let mut port = PortProcess::start_stalled(Duration::from_secs(5));
    port.send(&spawn(
        1,
        "/bin/sh",
        strs(&["-c", &format!("head -c {BYTES} /dev/zero")]),
    ));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    assert_eq!(
        port.output("stdout", 1).len(),
        BYTES,
        "every byte of output arrives before exit"
    );
}

// ── BT-5195 item 4: children die with the port ──────────────────

#[cfg(unix)]
mod unix {
    use super::*;
    use std::os::unix::process::ExitStatusExt;

    use support::{process_running as running, wait_until_gone};

    /// Start a child that prints its own pid and its grandchild's, then
    /// waits; return both.
    fn child_and_grandchild(port: &mut PortProcess) -> (i32, i32) {
        port.send(&spawn(
            1,
            "/bin/sh",
            strs(&["-c", "sleep 300 & echo $$ $!; wait"]),
        ));
        let line = port.wait_for("pids", |e| is_event(e, "stdout", 1));
        let text = String::from_utf8(term_to_bytes(payload(&line)).unwrap()).unwrap();
        let pids: Vec<i32> = text
            .split_whitespace()
            .map(|p| p.parse().expect("pid"))
            .collect();
        assert!(running(pids[0]) && running(pids[1]));
        (pids[0], pids[1])
    }

    /// Before BT-5195 a port killed with SIGKILL left its children running for ever.
    #[test]
    fn sigkill_of_the_port_kills_child_and_grandchild() {
        let mut port = PortProcess::start();
        let (child, grandchild) = child_and_grandchild(&mut port);
        port.process.kill().expect("SIGKILL the port");
        port.process.wait().expect("reap the port");
        wait_until_gone(child);
        wait_until_gone(grandchild);
    }

    /// SIGTERM is handled: children are stopped, then the port exits 143.
    /// Before BT-5195 the port died of the signal and the children survived.
    #[test]
    fn sigterm_of_the_port_stops_children_and_exits_143() {
        let mut port = PortProcess::start();
        let (child, grandchild) = child_and_grandchild(&mut port);
        let port_pid = i32::try_from(port.process.id()).unwrap();
        // SAFETY: kill(2) to the port process this test started.
        unsafe { libc::kill(port_pid, libc::SIGTERM) };
        let status = port.process.wait().expect("reap the port");
        assert_eq!(
            (status.code(), status.signal()),
            (Some(143), None),
            "the port handles SIGTERM and exits 128 + 15"
        );
        wait_until_gone(child);
        wait_until_gone(grandchild);
    }
}

// ── BT-5195 item 6: --cat ───────────────────────────────────────

/// `--cat` copies bytes unchanged: before BT-5195 it stopped at the first
/// non-UTF-8 line (still exiting 0) and rewrote `\r\n` as `\n`.
#[test]
fn cat_mode_passes_binary_input_through_unchanged() {
    let input: &[u8] = b"line one\r\n\xff\xfe\x00 not utf-8\nlast, no newline";
    let mut cat = Command::new(exec_binary())
        .arg("--cat")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("start --cat");
    let mut stdin = cat.stdin.take().unwrap();
    let writer = thread::spawn(move || stdin.write_all(input));
    let mut out = Vec::new();
    cat.stdout.take().unwrap().read_to_end(&mut out).unwrap();
    writer.join().unwrap().expect("write input");
    let status = cat.wait().unwrap();
    assert!(status.success(), "{status:?}");
    assert_eq!(out, input);
}

// ── BT-6719: children start with a clean signal state ───────────

/// The port's SIGTERM-to-SIGKILL grace (`KILL_GRACE` in `src/main.rs`).
#[cfg(unix)]
const KILL_GRACE: Duration = Duration::from_secs(2);

#[cfg(unix)]
impl PortProcess {
    /// Spawn `/bin/sh -c script` as child 1 and wait for it to print a line
    /// ending in `ready`; return the output up to then.
    fn spawn_script(&mut self, script: &str) -> String {
        self.send(&spawn(1, "/bin/sh", strs(&["-c", script])));
        loop {
            self.wait_for("output", |e| is_event(e, "stdout", 1));
            let out = String::from_utf8_lossy(&self.output("stdout", 1)).into_owned();
            if out.ends_with("ready\n") {
                return out;
            }
        }
    }

    /// Close the port as the BEAM does, and keep collecting its events until
    /// it has stopped every child and exited.
    fn close_and_wait(&mut self) {
        drop(self.commands.take());
        let deadline = Instant::now() + HANG_GUARD;
        loop {
            let left = deadline.saturating_duration_since(Instant::now());
            match self.events.recv_timeout(left) {
                Ok(event) => self.seen.push(event),
                Err(mpsc::RecvTimeoutError::Disconnected) => return,
                Err(e) => panic!("port did not exit ({e}); saw {:?}", self.seen),
            }
        }
    }
}

/// A port whose own SIGHUP, SIGINT and SIGTERM are ignored, as inherited from
/// a parent that ignores them (the BEAM does so for SIGFPE).
#[cfg(unix)]
fn start_with_ignored_signals() -> PortProcess {
    use std::os::unix::process::CommandExt;
    let mut command = Command::new(exec_binary());
    // SAFETY: signal(2) is async-signal-safe and the closure allocates nothing.
    unsafe {
        command.pre_exec(|| {
            for sig in [libc::SIGHUP, libc::SIGINT, libc::SIGTERM] {
                libc::signal(sig, libc::SIG_IGN);
            }
            Ok(())
        });
    }
    PortProcess::launch(command, Duration::ZERO)
}

/// Before BT-6719 the signal stayed pending (blocked) or was discarded
/// (ignored), so the shell outlived its own `kill` and exited 0.
#[test]
#[cfg(unix)]
fn a_child_inherits_no_blocked_or_ignored_termination_signal() {
    for (name, number) in [
        ("HUP", libc::SIGHUP),
        ("INT", libc::SIGINT),
        ("TERM", libc::SIGTERM),
    ] {
        let mut port = start_with_ignored_signals();
        let script = format!("kill -{name} $$; echo survived");
        port.send(&spawn(1, "/bin/sh", strs(&["-c", &script])));
        let code = port.wait_for_exit(1);
        assert_eq!(code, int_term(128 + number), "SIG{name}");
        assert!(port.output("stdout", 1).is_empty(), "SIG{name}");
    }
}

/// A shell and its background grandchild both die of the SIGTERM. Before
/// BT-6719 they ran until the SIGKILL, [`KILL_GRACE`] later.
#[test]
#[cfg(unix)]
fn closing_stops_a_child_and_its_grandchild_before_the_kill_grace() {
    for kill_first in [true, false] {
        let mut port = PortProcess::start();
        let out = port.spawn_script("sleep 300 & echo $$ $!; echo ready; wait");
        let pids: Vec<i32> = out
            .lines()
            .next()
            .expect("pid line")
            .split_whitespace()
            .map(|p| p.parse().expect("pid"))
            .collect();
        assert_eq!(pids.len(), 2, "{out:?}");

        let started = Instant::now();
        if kill_first {
            // `proc close` in Beamtalk: `kill`, then the port is closed.
            port.send(&command("kill", 1, vec![]));
        }
        drop(port.commands.take());
        // Time the processes, not the port's exit: it also waits for the
        // orphaned grandchild to be reaped, which is up to the host's init.
        for pid in pids {
            support::wait_until_gone(pid);
        }
        let took = started.elapsed();
        assert!(
            took < KILL_GRACE * 3 / 4,
            "kill_first={kill_first}: {took:?}"
        );
        port.close_and_wait();
    }
}

/// The child's TERM handler runs, both on `kill` and when the port closes.
#[test]
#[cfg(unix)]
fn a_childs_term_handler_runs_on_close() {
    for kill_first in [true, false] {
        let mut port = PortProcess::start();
        // `read` waits in the shell itself: waiting for a foreground command
        // would let `dash` unblock the signal and hide a blocked mask.
        port.spawn_script("trap 'echo cleaned; exit 7' TERM; echo ready; read line");
        if kill_first {
            port.send(&command("kill", 1, vec![]));
            assert_eq!(port.wait_for_exit(1), int_term(7));
        }
        port.close_and_wait();
        let out = String::from_utf8_lossy(&port.output("stdout", 1)).into_owned();
        assert!(out.contains("cleaned"), "kill_first={kill_first}: {out:?}");
    }
}

/// A child that ignores SIGTERM is still killed with SIGKILL, on `kill` and on close.
#[test]
#[cfg(unix)]
fn a_child_that_ignores_term_is_still_killed() {
    for kill_first in [true, false] {
        let mut port = PortProcess::start();
        let out = port.spawn_script("trap '' TERM; echo $$; echo ready; exec sleep 300");
        let pid: i32 = out.lines().next().expect("pid").parse().expect("pid");
        if kill_first {
            port.send(&command("kill", 1, vec![]));
            assert_eq!(port.wait_for_exit(1), int_term(128 + libc::SIGKILL));
        }
        port.close_and_wait();
        support::wait_until_gone(pid);
    }
}

// ── BT-6730: spawn_clean ────────────────────────────────────────

/// A `spawn_clean` command: `spawn`, but `env` is the whole environment.
fn spawn_clean(child_id: i32, executable: &str, env: &[(&str, &str)]) -> Term {
    let env: std::collections::HashMap<Term, Term> = env
        .iter()
        .map(|(k, v)| {
            (
                beamtalk_etf::binary(k.as_bytes()),
                beamtalk_etf::binary(v.as_bytes()),
            )
        })
        .collect();
    let args = if cfg!(windows) {
        strs(&["/c", "set"])
    } else {
        Vec::new()
    };
    let Term::Map(mut map) = spawn(child_id, executable, args) else {
        unreachable!("spawn is a map")
    };
    map.map.insert(atom("command"), atom("spawn_clean"));
    map.map
        .insert(atom("env"), Term::from(eetf::Map::from(env)));
    Term::from(map)
}

/// The port's own environment (which a plain `spawn` inherits) is not passed
/// on, and the command is acknowledged before anything else about the child.
#[test]
#[cfg(unix)]
fn a_clean_child_sees_exactly_the_given_variables() {
    let mut command = Command::new(exec_binary());
    command.env("BT_PARENT_MARKER", "secret");
    let mut port = PortProcess::launch(command, Duration::ZERO);
    port.send(&spawn_clean(1, "/usr/bin/env", &[("BT_ONLY", "1")]));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    assert_eq!(port.output("stdout", 1), b"BT_ONLY=1\n");
    assert!(
        is_event(&port.seen[0], "spawn_accepted", 1),
        "{:?}",
        port.seen
    );

    port.send(&spawn(2, "/usr/bin/env", Vec::new()));
    port.wait_for_exit(2);
    let inherited = String::from_utf8(port.output("stdout", 2)).unwrap();
    assert!(inherited.contains("BT_PARENT_MARKER=secret"), "{inherited}");
}

/// A bare name is still found without a `PATH`, in the system default one.
#[test]
#[cfg(unix)]
fn a_clean_child_without_path_is_looked_up_in_the_default_path() {
    let mut port = PortProcess::start();
    port.send(&spawn_clean(1, "env", &[]));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    assert!(port.output("stdout", 1).is_empty());
}

/// A clean spawn that fails is reported like any other failed spawn.
#[test]
#[cfg(unix)]
fn a_failed_clean_spawn_is_answered_with_an_error_and_exit() {
    let mut port = PortProcess::start();
    port.send(&spawn_clean(1, "/no/such/executable", &[]));
    port.wait_for("error event", |e| is_event(e, "error", 1));
    assert_eq!(port.wait_for_exit(1), int_term(-1));
}

/// `cmd` adds a few variables of its own (`PROMPT`, `COMSPEC`, ...), so only
/// check what came from where.
#[test]
#[cfg(windows)]
fn a_clean_child_inherits_nothing_on_windows() {
    let mut command = Command::new(exec_binary());
    command.env("BT_PARENT_MARKER", "secret");
    let mut port = PortProcess::launch(command, Duration::ZERO);
    port.send(&spawn_clean(1, "cmd", &[("BT_ONLY", "1")]));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    let out = String::from_utf8_lossy(&port.output("stdout", 1)).into_owned();
    assert!(out.contains("BT_ONLY=1"), "{out}");
    assert!(!out.contains("BT_PARENT_MARKER"), "{out}");
}

// ── BT-6882: start ──────────────────────────────────────────────

/// A `start` command: `spawn`, answered with `started` or `start_failed`.
fn start(child_id: i32, executable: &str, args: &[&str], extra: Vec<(Term, Term)>) -> Term {
    let Term::Map(mut map) = spawn(child_id, executable, strs(args)) else {
        unreachable!("spawn is a map")
    };
    map.map.insert(atom("command"), atom("start"));
    map.map.extend(extra);
    Term::from(map)
}

/// Send `command` and return the `Why` and `Reason` of its `start_failed`.
fn start_failure(port: &mut PortProcess, command: &Term) -> (Term, String) {
    port.send(command);
    let event = port.wait_for("start_failed", |e| is_event(e, "start_failed", 1));
    let Term::Tuple(tuple) = &event else {
        unreachable!("an event is a tuple")
    };
    (
        tuple.elements[2].clone(),
        term_to_string(&tuple.elements[3]).expect("reason is a binary"),
    )
}

/// A failed `start` is answered once, with no `error` or `exit`: the answer of
/// the next command is the next event.
#[test]
fn a_start_that_fails_is_answered_with_start_failed_alone() {
    let mut port = PortProcess::start();
    let (why, _) = start_failure(
        &mut port,
        &start(1, "bt6882-no-such-program", &[], Vec::new()),
    );
    assert_eq!(why, atom("not_found"));
    port.send(&command("kill", 1, Vec::new()));
    port.wait_for("error for the kill", |e| is_event(e, "error", 1));
    assert_eq!(port.seen.len(), 2, "{:?}", port.seen);
}

#[test]
fn a_start_says_started_before_anything_else() {
    let mut port = PortProcess::start();
    let (exe, args) = echo("hello");
    let Term::Map(mut map) = spawn(1, exe, args) else {
        unreachable!("spawn is a map")
    };
    map.map.insert(atom("command"), atom("start"));
    port.send(&Term::from(map));
    assert_eq!(port.wait_for_exit(1), int_term(0));
    assert!(is_event(&port.seen[0], "started", 1), "{:?}", port.seen);
}

#[test]
fn a_start_in_a_missing_directory_names_the_directory_as_the_problem() {
    let mut port = PortProcess::start();
    let (exe, _) = echo("hello");
    let missing = vec![(
        atom("dir"),
        beamtalk_etf::binary(b"bt6882-no-such-directory"),
    )];
    let (why, _) = start_failure(&mut port, &start(1, exe, &[], missing));
    assert_eq!(why, atom("bad_directory"));
}

#[test]
#[cfg(unix)]
fn a_start_of_a_file_that_is_not_executable_says_so() {
    let mut port = PortProcess::start();
    let manifest = concat!(env!("CARGO_MANIFEST_DIR"), "/Cargo.toml");
    let (why, _) = start_failure(&mut port, &start(1, manifest, &[], Vec::new()));
    assert_eq!(why, atom("not_executable"));
}

/// A `start` of the bare name `program` with `path` as the child's `PATH`.
#[cfg(unix)]
fn start_with_path(program: &str, path: &str) -> Term {
    let env = Term::from(eetf::Map::from(std::collections::HashMap::from([(
        beamtalk_etf::binary(b"PATH"),
        beamtalk_etf::binary(path.as_bytes()),
    )])));
    start(1, program, &[], vec![(atom("env"), env)])
}

/// "Permission denied" for a bare name need not be about a program: a directory
/// of that name in `PATH` gives it too, also for root (BT-7165).
#[test]
#[cfg(unix)]
fn a_start_of_a_name_that_no_file_in_path_has_is_not_found() {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::create_dir(dir.path().join("bt7165-program")).expect("create directory");
    let path = dir.path().to_str().expect("UTF-8 path");
    let mut port = PortProcess::start();
    let (why, reason) = start_failure(&mut port, &start_with_path("bt7165-program", path));
    assert_eq!(
        (why, reason.as_str()),
        (atom("not_found"), "program not found")
    );
}

/// A file of that name that may not be run is still that.
#[test]
#[cfg(unix)]
fn a_start_of_a_name_in_path_that_is_not_executable_says_so() {
    let mut port = PortProcess::start();
    let command = start_with_path("Cargo.toml", env!("CARGO_MANIFEST_DIR"));
    let (why, _) = start_failure(&mut port, &command);
    assert_eq!(why, atom("not_executable"));
}

/// Without any `PATH` the operating system searches its default, not the working
/// directory: a file of the name that lies there is not the program.
#[test]
#[cfg(unix)]
fn a_missing_program_without_any_path_is_not_found_in_the_working_directory() {
    let mut command = Command::new(exec_binary());
    command.env_remove("PATH");
    let mut port = PortProcess::launch(command, Duration::ZERO);
    let dir = vec![(
        atom("dir"),
        beamtalk_etf::binary(env!("CARGO_MANIFEST_DIR").as_bytes()),
    )];
    let (why, reason) = start_failure(&mut port, &start(1, "Cargo.toml", &[], dir));
    assert_eq!(
        (why, reason.as_str()),
        (atom("not_found"), "program not found")
    );
}

/// A directory in `PATH` that may not be entered: the program is not found, and
/// the reason says that not all of `PATH` was searched, without naming it.
#[test]
#[cfg(unix)]
fn a_closed_directory_in_path_does_not_make_a_missing_program_not_executable() {
    use std::os::unix::fs::PermissionsExt;
    let dir = tempfile::tempdir().expect("tempdir");
    let closed = dir.path().join("closed");
    std::fs::create_dir(&closed).expect("create directory");
    std::fs::set_permissions(&closed, std::fs::Permissions::from_mode(0o000)).expect("close it");
    if std::fs::read_dir(&closed).is_ok() {
        eprintln!("not checked: this user may enter every directory");
        return;
    }
    let path = format!("/usr/bin:{}", closed.to_str().expect("UTF-8 path"));
    let mut port = PortProcess::start();
    let (why, reason) = start_failure(&mut port, &start_with_path("bt7165-no-such", &path));
    assert_eq!(why, atom("not_found"));
    assert_eq!(
        reason,
        "program not found, but a directory in PATH could not be searched: permission denied"
    );
}

/// A refused command never repeats an argument or an environment value.
#[test]
fn a_refused_start_does_not_repeat_arguments() {
    let mut port = PortProcess::start();
    let Term::Map(mut map) = start(1, "env", &[], Vec::new()) else {
        unreachable!("start is a map")
    };
    map.map.insert(
        atom("args"),
        Term::from(eetf::List::from(vec![beamtalk_etf::binary(
            b"planted-\xff",
        )])),
    );
    let (why, reason) = start_failure(&mut port, &Term::from(map));
    assert_eq!(why, atom("failed"));
    assert_eq!(reason, "args element 0 is not a UTF-8 string");
}

/// `cmd.exe` would cut the command line of a batch file at a line break and run
/// the rest, so such an argument is refused. The refusal is a failed start that
/// does not repeat the argument, and the batch file never runs (BT-7000).
#[test]
#[cfg(windows)]
fn a_start_of_a_batch_file_with_a_line_break_in_an_argument_is_refused() {
    let dir = tempfile::tempdir().expect("tempdir");
    let script = dir.path().join("args.bat");
    std::fs::write(
        &script,
        "@echo off\r\necho started>\"%~dp0started.txt\"\r\n",
    )
    .expect("write args.bat");
    let script = script.to_str().expect("UTF-8 path");
    for arg in ["a\r\necho INJECTED", "a\necho INJECTED", "a\recho INJECTED"] {
        let mut port = PortProcess::start();
        let (why, reason) = start_failure(&mut port, &start(1, script, &[arg], Vec::new()));
        assert_eq!(why, atom("failed"), "{arg:?}");
        assert_eq!(reason, "batch file arguments are invalid", "{arg:?}");
    }
    assert!(!dir.path().join("started.txt").exists());
}

/// The `ENOENT` of a missing `#!` interpreter is not the program's: by path,
/// and by a name found in the `PATH` given.
#[test]
#[cfg(unix)]
fn a_start_of_a_script_without_its_interpreter_says_so() {
    let fixtures = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/fixtures");
    let by_path = format!("{fixtures}/missing-interpreter");
    let env = Term::from(eetf::Map::from(std::collections::HashMap::from([(
        beamtalk_etf::binary(b"PATH"),
        beamtalk_etf::binary(fixtures.as_bytes()),
    )])));
    for command in [
        start(1, &by_path, &[], Vec::new()),
        start(1, "missing-interpreter", &[], vec![(atom("env"), env)]),
    ] {
        let mut port = PortProcess::start();
        let (why, reason) = start_failure(&mut port, &command);
        assert_eq!(why, atom("failed"));
        assert!(reason.contains("interpreter"), "{reason}");
    }
}
