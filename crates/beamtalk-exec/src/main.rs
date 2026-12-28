// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! OTP Port binary for subprocess management (ADR 0051).
//!
//! **DDD Context:** Runtime (Anti-Corruption Layer boundary)
//!
//! Reads ETF-encoded commands from BEAM via `{packet, 4}` framing, manages
//! subprocesses with separate stdout/stderr pipes, and sends events back
//! to the BEAM as ETF-encoded tuples.
//!
//! # Protocol
//!
//! ## Commands (BEAM → exec binary) — ETF maps
//!
//! - `#{command => spawn, child_id => N, executable => Bin, args => [Bin],
//!       env => #{Bin => Bin | nil}, dir => Bin}`
//! - `#{command => spawn_clean, ...}` — as `spawn`, but `env` is the child's
//!   whole environment: nothing is inherited from the port (BT-6730). It is a
//!   command of its own so that an older binary, which ignores unknown fields,
//!   refuses it rather than starting the child with everything.
//! - `#{command => start, child_id => N, executable => Bin, args => [Bin],
//!       env => #{Bin => Bin | nil}, clean_env => bool, dir => Bin}` — as `spawn`
//!   (or, with `clean_env => true`, `spawn_clean`, which refuses `nil`), but answered with exactly
//!   one `started` or `start_failed` before any other event for the child
//!   (BT-6882). A `start` that fails gets no `error` and no `exit`. It is a
//!   command of its own so that an older binary refuses it with `error`, and
//!   so that the events of `spawn` stay as they were for older BEAM code.
//! - `#{command => kill, child_id => N}`
//! - `#{command => write_stdin, child_id => N, data => Bin}`
//! - `#{command => close_stdin, child_id => N}`
//! - `#{command => replace, child_id => N, from => Bin, to => Bin}` — move the
//!   file `from` over `to` in one step (BT-6379). `child_id` names the request,
//!   not a child.
//!
//! ## Events (exec binary → BEAM) — ETF tuples
//!
//! - `{stdout, ChildId, Data}`
//! - `{stderr, ChildId, Data}`
//! - `{spawn_accepted, ChildId}` — a `spawn_clean` was understood; sent before
//!   any other event it causes, whether or not the child then starts.
//! - `{started, ChildId}` — the program of a `start` is running.
//! - `{start_failed, ChildId, Why, Reason}` — the program of a `start` was not
//!   started. `Why` is `not_found`, `not_executable`, `bad_directory` or
//!   `failed`; `Reason` is a binary with the operating system's message (or
//!   what was wrong with the command). For `not_found` it is this port's own
//!   text, which Beamtalk shows as it is. It never holds an argument or an
//!   environment value.
//! - `{stdin_queued, ChildId}` — a `write_stdin` for `ChildId` was accepted
//!   into its stdin queue. Every well-formed `write_stdin` (one naming a
//!   `child_id`) gets exactly one answer, this or an `error`, in command
//!   order, so the BEAM can tell which write was dropped (BT-5248).
//! - `{stdin_written, ChildId}` — the oldest queued write for `ChildId` has
//!   been written into the child's stdin pipe (BT-5269).
//! - `{stdin_failed, ChildId, Reason}` — the writer thread could not write
//!   the oldest queued write (the child exited or closed its stdin). That
//!   write and every one queued behind it are dropped, and later
//!   `write_stdin`s get an `error` (BT-5269). `Reason` is a binary.
//!
//!   A queued write gets at most one of these two, in queue order, and
//!   always after its `stdin_queued`. Neither is sent after `exit`. Before
//!   `exit` the port waits up to [`DRAIN_GRACE`] for every queued write to be
//!   reported (after the output drain, so `exit` can come up to
//!   [`DRAIN_MAX`] + [`DRAIN_GRACE`] after the child exits); one still
//!   unreported then (its pipe is full and held open by a process that does
//!   not read it) gets none: `exit` ends it.
//! - `{exit, ChildId, ExitCode}` — the last event the child itself produces;
//!   a command for the id sent after it is still answered (`stdin_queued` or
//!   `error`). A failed `spawn` gets `{exit, ChildId, -1}` (unless the id
//!   belongs to a live child).
//! - `{replaced, ChildId}`, `{replace_failed, ChildId, Posix}` — the one answer
//!   to a `replace`. After `replace_failed` both files are as they were.
//!   `Posix` is `exdev`, `enoent`, `eacces` or `eio`.
//! - `{error, ChildId, Command, Reason}` — the `Command` (`spawn`,
//!   `write_stdin`, …) naming `ChildId` failed: malformed `args`/`env`,
//!   unknown child, full stdin queue, …. `Reason` is a binary.
//!
//! # Lifecycle (BT-5195)
//!
//! - **Exit.** `exit` is sent once the child has exited and its stdout and
//!   stderr have reached EOF. If they have not, because a grandchild holds
//!   them, it is sent once no output has arrived for [`DRAIN_GRACE`] (and at
//!   most [`DRAIN_MAX`] after the exit, plus up to [`DRAIN_GRACE`] more for
//!   stdin reports, see Events). Output arriving later is dropped, so `exit`
//!   stays last.
//! - **What stays registered.** On Unix the child's entry, and so its process
//!   group, stays registered (killable by `kill`, and killed when the port
//!   stops) until the group is empty, so a background grandchild dies with the
//!   port. A process that leaves the group (`setsid`) is not tracked, even
//!   while it holds the pipes. On Windows the entry, and so the kill-on-close
//!   Job Object, lives until the pipes close.
//! - **Stdin.** Writes go to a per-child writer thread through a queue holding
//!   at most [`STDIN_QUEUE_BYTES`]; a write that would overflow it fails with
//!   an `error` event. The command thread never blocks on a child. The writer
//!   thread reports each queued write as written or failed (BT-5269), so the
//!   BEAM can answer a write whose child exited before taking it. "Written"
//!   means the bytes are in the pipe, not that the child read them.
//! - **Port death.** Unix children run in their own session. They are killed
//!   when the BEAM closes the port (stdin EOF), on SIGTERM/SIGHUP, and, when
//!   the port dies any other way, by the [`watchdog`] process and (Linux,
//!   direct child) `PR_SET_PDEATHSIG`. Windows children run in a kill-on-close
//!   Job Object, assigned before they run.

mod cat;
mod read_link;
mod replace;
#[cfg(test)]
#[path = "../tests/support/mod.rs"]
mod test_support;
#[cfg(unix)]
use beamtalk_process::watchdog;

use std::collections::HashMap;
use std::io::{self, Read, Write};
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::{Duration, Instant};

use beamtalk_etf::{
    self as etf, atom, binary as binary_term, int_term, map_get, term_to_bytes,
    term_to_env_map_checked, term_to_string, term_to_string_list_checked, tuple3,
};
#[cfg(unix)]
use beamtalk_process::escalate::{Outcome, terminate_and_wait};
use clap::{ArgAction, Parser};
use eetf::{Map, Term};
use tracing::{debug, error, warn};
use tracing_subscriber::EnvFilter;

// ────────────────────────────────────────────────────────────────
// Tunables

/// Grace period between SIGTERM and SIGKILL.
const KILL_GRACE: Duration = Duration::from_secs(2);
/// Poll interval while waiting for a child to be reaped.
#[cfg_attr(windows, allow(dead_code))]
const KILL_POLL: Duration = Duration::from_millis(50);
/// After a child exits, `exit` waits for its output pipes to reach EOF, but
/// gives up once no output has arrived for this long: a grandchild may hold
/// the pipes open for ever.
const DRAIN_GRACE: Duration = Duration::from_secs(2);
/// The longest `exit` waits for the output pipes, however busy they are.
const DRAIN_MAX: Duration = Duration::from_secs(30);
/// Bytes a child's stdin queue may hold before writes are refused.
const STDIN_QUEUE_BYTES: usize = 8 << 20;
/// How often a reaper checks whether an exited child's process group is empty.
#[cfg(unix)]
const GROUP_POLL: Duration = Duration::from_millis(100);
/// How often a draining reaper runs its per-tick check (Unix: has the
/// reaped child's group emptied?).
const DRAIN_TICK: Duration = Duration::from_millis(100);

// ────────────────────────────────────────────────────────────────
// Domain-specific ETF helpers (not shared via beamtalk-etf)

/// Extract a `u32` child ID from a `FixInteger` term.
fn term_to_child_id(term: &Term) -> Option<u32> {
    match term {
        Term::FixInteger(n) => u32::try_from(n.value).ok(),
        _ => None,
    }
}

// ────────────────────────────────────────────────────────────────
// Event encoding

type SharedWriter = Arc<Mutex<Box<dyn Write + Send>>>;

/// Encode an ETF term and write it as a `{packet, 4}` framed packet.
fn send_event(writer: &SharedWriter, event: &Term) {
    send_event_after(writer, event, || {});
}

/// [`send_event`], running `before_write` once the writer lock is held and
/// before any byte of the packet is written: whatever it does is in place
/// before the BEAM can read the event, and no other event can be written
/// in between.
fn send_event_after(writer: &SharedWriter, event: &Term, before_write: impl FnOnce()) {
    let mut buf = Vec::new();
    match event.encode(&mut buf) {
        Ok(()) => {
            if let Ok(mut out) = writer.lock() {
                before_write();
                if let Err(e) = etf::write_packet(&mut *out, &buf) {
                    error!("Failed to write event packet: {e}");
                }
            }
        }
        Err(e) => {
            error!("Failed to encode event term: {e}");
        }
    }
}

/// `child_id` as the ETF integer the BEAM sent.
///
/// Ids arrive as `FixInteger`s (`i32`) and are decoded with `u32::try_from`,
/// so every id this port holds fits back into an `i32`.
fn child_id_term(child_id: u32) -> Term {
    int_term(i32::try_from(child_id).unwrap_or(i32::MAX))
}

fn stdout_event(child_id: u32, data: &[u8]) -> Term {
    tuple3(atom("stdout"), child_id_term(child_id), binary_term(data))
}

fn stderr_event(child_id: u32, data: &[u8]) -> Term {
    tuple3(atom("stderr"), child_id_term(child_id), binary_term(data))
}

fn exit_event(child_id: u32, code: i32) -> Term {
    tuple3(atom("exit"), child_id_term(child_id), int_term(code))
}

fn spawn_accepted_event(child_id: u32) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("spawn_accepted"),
        child_id_term(child_id),
    ]))
}

fn started_event(child_id: u32) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("started"),
        child_id_term(child_id),
    ]))
}

fn start_failed_event(child_id: u32, failure: &SpawnError) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("start_failed"),
        child_id_term(child_id),
        atom(failure.why()),
        binary_term(failure.to_string().as_bytes()),
    ]))
}

fn stdin_queued_event(child_id: u32) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("stdin_queued"),
        child_id_term(child_id),
    ]))
}

fn stdin_written_event(child_id: u32) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("stdin_written"),
        child_id_term(child_id),
    ]))
}

fn stdin_failed_event(child_id: u32, reason: &str) -> Term {
    tuple3(
        atom("stdin_failed"),
        child_id_term(child_id),
        binary_term(reason.as_bytes()),
    )
}

fn replaced_event(child_id: u32) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("replaced"),
        child_id_term(child_id),
    ]))
}

fn replace_failed_event(child_id: u32, error: &io::Error) -> Term {
    tuple3(
        atom("replace_failed"),
        child_id_term(child_id),
        atom(replace::posix_name(error)),
    )
}

fn error_event(child_id: u32, command: &str, reason: &str) -> Term {
    Term::from(eetf::Tuple::from(vec![
        atom("error"),
        child_id_term(child_id),
        atom(command),
        binary_term(reason.as_bytes()),
    ]))
}

// ────────────────────────────────────────────────────────────────
// Child process state

/// Serialises one child's events so that `exit` is always its last.
///
/// Reader threads send output through [`Self::send`]; the reaper sends
/// `exit` through [`Self::send_exit`]. Both hold `output` while writing, so
/// no output event can follow `exit`. The gate's identity (`Arc::ptr_eq`)
/// also tells one incarnation of a `child_id` from a later one.
#[derive(Default)]
struct EventGate {
    /// Held for the whole of every write through the gate, which can block
    /// while the BEAM applies backpressure to the port's stdout. Only the
    /// threads that write take it: anything that merely asks whether `exit`
    /// was sent reads [`Self::exit_sent`] instead (BT-5804).
    output: Mutex<()>,
    /// Set, under `output` and the port's writer lock, just before `exit` is
    /// written (see [`Self::send_exit`]). Readable without
    /// `output`, so the command thread and the reaper can check it while
    /// holding the children lock without waiting on a blocked write.
    exit_sent: AtomicBool,
    /// Set by the reaper as soon as `wait()` returns: the child's PID is
    /// free, so its group number can be recycled once the group empties.
    reaped: AtomicBool,
    /// Set once the watchdog has been told to drop this child's group, so
    /// it is told exactly once (Unix).
    #[cfg_attr(windows, allow(dead_code))]
    forgotten: AtomicBool,
    /// The child's stdin queue state, shared by the command thread and the
    /// writer thread. Its lock orders this child's stdin answers: it is held
    /// while a write is queued and acknowledged (`stdin_queued`) and while
    /// the writer thread reports one (`stdin_written`/`stdin_failed`).
    stdin: Mutex<StdinState>,
    /// Signalled whenever the writer thread has reported a write.
    stdin_settled: std::sync::Condvar,
    /// Output chunks being forwarded right now (see [`Forwarding`]).
    forwarding: AtomicUsize,
}

impl EventGate {
    /// Send an output event, unless `exit` has already been sent.
    fn send(&self, writer: &SharedWriter, event: &Term) {
        let _output = self.output_lock();
        if !self.exit_sent() {
            send_event(writer, event);
        }
    }

    /// Send `exit` (once) and close the gate.
    ///
    /// The flag is set under the port's writer lock, just before `exit` is
    /// written: by the time the BEAM can read `exit` (and reuse the id), a
    /// `spawn` of the id sees it free; and a new child given the id cannot
    /// get an event out ahead of this `exit`, since that needs the writer
    /// lock too.
    fn send_exit(&self, writer: &SharedWriter, child_id: u32, code: i32) {
        let _output = self.output_lock();
        if !self.exit_sent() {
            send_event_after(writer, &exit_event(child_id, code), || {
                self.exit_sent.store(true, Ordering::Release);
            });
        }
    }

    /// The guard holds no data, so a panic while it was held leaves nothing
    /// inconsistent: recover rather than never sending `exit`.
    fn output_lock(&self) -> std::sync::MutexGuard<'_, ()> {
        self.output
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn mark_reaped(&self) {
        self.reaped.store(true, Ordering::Release);
    }

    #[cfg_attr(windows, allow(dead_code))]
    fn reaped(&self) -> bool {
        self.reaped.load(Ordering::Acquire)
    }

    /// Whether `exit` has been (or is being) written. Never waits on the
    /// gate's writes.
    fn exit_sent(&self) -> bool {
        self.exit_sent.load(Ordering::Acquire)
    }

    fn stdin_state(&self) -> std::sync::MutexGuard<'_, StdinState> {
        self.stdin
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    /// Wait, at most `max`, until every queued stdin write has been reported
    /// (BT-5269). Called before `exit`, which closes the gate: a write the
    /// child took just before exiting is then reported written rather than
    /// lost. A write can stay unreported only while the pipe is full and
    /// still open (a grandchild holds it without reading).
    fn await_stdin_reports(&self, max: Duration) {
        let state = self.stdin_state();
        let _ = self
            .stdin_settled
            .wait_timeout_while(state, max, |s| s.unreported > 0 && !s.failed);
    }
}

/// Per-child management state stored in the shared map.
///
/// The `Child` handle is given to a reaper thread at spawn time. The entry
/// outlives the child while anything it left behind remains (see the module
/// doc, "What stays registered"), so that can still be killed through it.
struct ChildEntry {
    /// Queue to the child's stdin writer thread; `None` after `close_stdin`.
    stdin: Option<StdinQueue>,
    /// This incarnation's event gate.
    gate: Arc<EventGate>,
    /// Process group ID (Unix only). After `setsid()`, pgid == child PID.
    #[cfg(unix)]
    pgid: libc::pid_t,
    /// Job Object (Windows only) holding the child's whole process tree.
    #[cfg(windows)]
    job: beamtalk_process::winjob::JobHandle,
}

type ChildMap = Arc<Mutex<HashMap<u32, ChildEntry>>>;

/// Everything a command handler needs.
#[derive(Clone)]
struct Port {
    writer: SharedWriter,
    children: ChildMap,
    /// How long a reaper waits for the output pipes before sending `exit`.
    drain: Duration,
    /// Told about every child process group (Unix). Started on the first
    /// `spawn`, so a port that never spawns costs no second process.
    #[cfg(unix)]
    watchdog: Arc<std::sync::OnceLock<Option<watchdog::Watchdog>>>,
    /// The binary to start the watchdog from (`None`: no watchdog, as in
    /// unit tests).
    #[cfg(unix)]
    watchdog_exe: Option<std::path::PathBuf>,
}

impl Port {
    fn new(writer: SharedWriter) -> Self {
        Self {
            writer,
            children: Arc::new(Mutex::new(HashMap::new())),
            drain: DRAIN_GRACE,
            #[cfg(unix)]
            watchdog: Arc::default(),
            #[cfg(unix)]
            watchdog_exe: None,
        }
    }

    /// The watchdog, started now if this is the first `spawn`.
    #[cfg(unix)]
    fn watchdog_for_spawn(&self) -> Option<&watchdog::Watchdog> {
        self.watchdog
            .get_or_init(|| {
                let exe = self.watchdog_exe.as_ref()?;
                watchdog::Watchdog::start(exe)
                    .inspect_err(|e| warn!("watchdog not started: {e}"))
                    .ok()
            })
            .as_ref()
    }

    /// Remove `child_id` if it is still the incarnation behind `gate`, and
    /// tell the watchdog its group is done.
    fn remove_child(&self, child_id: u32, gate: &Arc<EventGate>) {
        let Ok(mut map) = self.children.lock() else {
            return;
        };
        if map
            .get(&child_id)
            .is_some_and(|e| Arc::ptr_eq(&e.gate, gate))
            && let Some(entry) = map.remove(&child_id)
        {
            self.forget(&entry);
        }
    }

    /// Tell the watchdog that `entry`'s group must no longer be signalled.
    #[cfg_attr(windows, allow(clippy::unused_self))]
    fn forget(&self, entry: &ChildEntry) {
        #[cfg(unix)]
        self.forget_pgid(entry.pgid, &entry.gate);
        #[cfg(windows)]
        let _ = entry;
    }

    /// Tell the watchdog, once per child, that `pgid` must no longer be
    /// signalled.
    #[cfg(unix)]
    fn forget_pgid(&self, pgid: libc::pid_t, gate: &EventGate) {
        if gate.forgotten.swap(true, Ordering::AcqRel) {
            return;
        }
        if let Some(watchdog) = self.watchdog.get().and_then(Option::as_ref) {
            watchdog.unregister(pgid);
        }
    }
}

#[cfg(unix)]
impl ChildEntry {
    /// The process group to signal, or `None` once the child has been reaped
    /// and its group has emptied: the number may already belong to another
    /// group, and the reaper just has not noticed yet (it polls every
    /// [`GROUP_POLL`]).
    fn signallable_pgid(&self) -> Option<libc::pid_t> {
        if self.gate.forgotten.load(Ordering::Acquire) {
            return None; // Emptied, or recycled into another child's group.
        }
        (!self.gate.reaped() || watchdog::group_exists(self.pgid)).then_some(self.pgid)
    }
}

/// Force-stop everything in `entry`'s process group or job, at once.
fn force_kill(entry: &ChildEntry) {
    #[cfg(unix)]
    if let Some(pgid) = entry.signallable_pgid() {
        // SAFETY: SIGKILL to a process group this port created.
        unsafe { libc::kill(-pgid, libc::SIGKILL) };
    }
    #[cfg(windows)]
    if let Err(e) = entry.job.terminate(1) {
        warn!("TerminateJobObject failed: {e}");
    }
}

// ────────────────────────────────────────────────────────────────
// Command handlers

/// A validated `spawn` request.
struct SpawnRequest {
    child_id: u32,
    executable: String,
    args: Vec<String>,
    /// Variables to set, or with `None` to remove from the inherited ones.
    env: HashMap<String, Option<String>>,
    /// Start the child with only `env` (`spawn_clean`).
    clean_env: bool,
    /// `None` inherits the port's working directory.
    dir: Option<String>,
    /// Send `started` once the child runs (`start`).
    report_start: bool,
}

/// Why a child was not started.
#[derive(Debug)]
enum SpawnError {
    /// The working directory cannot be used.
    Directory(io::Error),
    /// The operating system did not start the program.
    Program(io::Error),
    /// The program's file is there, so what was not found is what it names to
    /// run it: a `#!` interpreter or the loader.
    Interpreter,
    /// No file of the program's name is in a directory of `PATH`. `unsearched`:
    /// one of them could not be looked into.
    NotInPath { unsearched: bool },
    /// The command was refused, or this port could not carry it out.
    Refused(String),
}

impl SpawnError {
    /// The `Why` atom of a `start_failed` event.
    fn why(&self) -> &'static str {
        match self {
            Self::Directory(_) => "bad_directory",
            Self::NotInPath { .. } => "not_found",
            Self::Program(e) => match e.kind() {
                io::ErrorKind::NotFound => "not_found",
                io::ErrorKind::PermissionDenied => "not_executable",
                _ => "failed",
            },
            Self::Interpreter | Self::Refused(_) => "failed",
        }
    }

    /// Classify the error of a spawn: the operating system reports a directory
    /// it cannot enter, and an interpreter that is missing, the same way as a
    /// program it cannot run. A closed directory in `PATH` makes Linux answer
    /// "permission denied" for a program that is nowhere; macOS passes over it.
    /// So all three are looked at after the failure.
    fn from_spawn(error: io::Error, request: &SpawnRequest) -> Self {
        if let Some(Err(dir_error)) = request.dir.as_deref().map(directory_error) {
            return Self::Directory(dir_error);
        }
        let missing = error.kind() == io::ErrorKind::NotFound;
        if !missing && error.kind() != io::ErrorKind::PermissionDenied {
            return Self::Program(error);
        }
        match path_directories(request) {
            _ if program_file_exists(request) => {
                if missing {
                    Self::Interpreter
                } else {
                    Self::Program(error)
                }
            }
            Some(directories) => Self::NotInPath {
                unsearched: directories.iter().any(|dir| {
                    directory_error(&dir.to_string_lossy())
                        .is_err_and(|e| e.kind() == io::ErrorKind::PermissionDenied)
                }),
            },
            None => Self::Program(error),
        }
    }
}

impl std::fmt::Display for SpawnError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Program(e) if e.kind() == io::ErrorKind::NotFound => {
                f.write_str("program not found")
            }
            Self::Directory(e) | Self::Program(e) => e.fmt(f),
            // Which directory is not said: `PATH` can be a variable of the caller's.
            Self::NotInPath { unsearched: true } => f.write_str(
                "program not found, but a directory in PATH could not be searched: permission denied",
            ),
            Self::NotInPath { unsearched: false } => f.write_str("program not found"),
            Self::Interpreter => {
                f.write_str("the file exists, but the interpreter or loader it names was not found")
            }
            Self::Refused(reason) => f.write_str(reason),
        }
    }
}

impl From<String> for SpawnError {
    fn from(reason: String) -> Self {
        Self::Refused(reason)
    }
}

/// Whether the file the spawn of `request` would run is there: its path, or
/// for a bare name a file of that name in the `PATH` the child is given.
#[cfg(unix)]
fn program_file_exists(request: &SpawnRequest) -> bool {
    let program = &request.executable;
    match path_directories(request) {
        Some(directories) => directories.iter().any(|dir| dir.join(program).is_file()),
        None => spawn_base(request).join(program).is_file(),
    }
}

/// What a relative path of `request` starts from.
#[cfg(unix)]
fn spawn_base(request: &SpawnRequest) -> &std::path::Path {
    std::path::Path::new(request.dir.as_deref().unwrap_or("."))
}

/// The directories a bare program name is looked for in, by the `PATH` the
/// child is given; `None` for a program given as a path.
#[cfg(unix)]
fn path_directories(request: &SpawnRequest) -> Option<Vec<std::path::PathBuf>> {
    if request.executable.contains('/') {
        return None;
    }
    let path = match request.env.get("PATH") {
        Some(Some(path)) => Some(path.into()),
        // With no `PATH`, the operating system's default is searched.
        Some(None) => Some("/bin:/usr/bin".into()),
        None if request.clean_env => Some("/bin:/usr/bin".into()),
        None => std::env::var_os("PATH"),
    };
    let path: std::ffi::OsString = path.unwrap_or_else(|| "/bin:/usr/bin".into());
    let base = spawn_base(request);
    Some(
        std::env::split_paths(&path)
            .map(|dir| base.join(dir))
            .collect(),
    )
}

/// Windows names no interpreter in a file, so `NotFound` is the program's.
#[cfg(not(unix))]
fn program_file_exists(_request: &SpawnRequest) -> bool {
    false
}

/// Windows answers "not found" itself, whatever it could not look into.
#[cfg(not(unix))]
fn path_directories(_request: &SpawnRequest) -> Option<Vec<std::path::PathBuf>> {
    None
}

/// Why `dir` cannot be a child's working directory, if it cannot.
fn directory_error(dir: &str) -> io::Result<()> {
    if !std::fs::metadata(dir)?.is_dir() {
        return Err(io::Error::from(io::ErrorKind::NotADirectory));
    }
    #[cfg(unix)]
    {
        let path = std::ffi::CString::new(dir)
            .map_err(|e| io::Error::new(io::ErrorKind::InvalidInput, e))?;
        // SAFETY: access(2) reads a NUL-terminated path.
        if unsafe { libc::access(path.as_ptr(), libc::X_OK) } != 0 {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}

/// Decode a `spawn` request. A field that is present but malformed is an
/// error, never a silent default (BT-5195).
fn parse_spawn(request: &Map, clean_env: bool) -> Result<SpawnRequest, String> {
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;
    let executable = map_get(request, "executable")
        .and_then(term_to_string)
        .ok_or("missing or invalid executable")?;
    let args = map_get(request, "args")
        .map(|t| term_to_string_list_checked(t, "args"))
        .transpose()?
        .unwrap_or_default();
    let env = map_get(request, "env")
        .map(|t| term_to_env_map_checked(t, "env"))
        .transpose()?
        .unwrap_or_default();
    if clean_env && env.values().any(Option::is_none) {
        return Err("a clean environment has no variable to remove".to_string());
    }
    // Empty string means "inherit cwd" — only call current_dir for non-empty paths.
    let dir = map_get(request, "dir")
        .map(|t| term_to_string(t).ok_or("dir must be a UTF-8 string"))
        .transpose()?
        .filter(|s| !s.is_empty());
    Ok(SpawnRequest {
        child_id,
        executable,
        args,
        env,
        clean_env,
        dir,
        report_start: false,
    })
}

fn handle_spawn(request: &Map, port: &Port, clean_env: bool) -> Result<(), String> {
    let request = parse_spawn(request, clean_env)?;
    claim_child_id(request.child_id, port)?;
    spawn_child(&request, port).map_err(|e| match e {
        SpawnError::Refused(reason) => reason,
        e => format!("spawn failed: {e}"),
    })
}

/// A `start` command: `spawn`, answered with `started` or `start_failed`.
/// Only a command that names no child is left to the caller to report.
fn handle_start(request: &Map, port: &Port) -> Result<(), String> {
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;
    let start = || -> Result<(), SpawnError> {
        let clean_env = match map_get(request, "clean_env") {
            None => false,
            Some(Term::Atom(a)) if a.name == "true" => true,
            Some(Term::Atom(a)) if a.name == "false" => false,
            Some(_) => return Err("clean_env must be a boolean".to_string().into()),
        };
        let request = SpawnRequest {
            report_start: true,
            ..parse_spawn(request, clean_env)?
        };
        claim_child_id(child_id, port)?;
        spawn_child(&request, port)
    };
    if let Err(failure) = start() {
        warn!("start failed: {failure}");
        send_event(&port.writer, &start_failed_event(child_id, &failure));
    }
    Ok(())
}

/// Make `child_id` free for a new child.
///
/// A live child keeps its id: the spawn is refused. An entry whose child has
/// already been reported as exited, but whose pipes a grandchild still holds,
/// is no longer the BEAM's child, so its group is killed and the id reused.
/// The check never waits on the gate's writes (BT-5804): a reader blocked
/// by backpressure does not hold up the command thread.
fn claim_child_id(child_id: u32, port: &Port) -> Result<(), String> {
    let mut map = port
        .children
        .lock()
        .map_err(|e| format!("children lock poisoned: {e}"))?;
    match map.get(&child_id) {
        None => Ok(()),
        Some(entry) if entry.gate.exit_sent() => {
            if let Some(entry) = map.remove(&child_id) {
                force_kill(&entry);
                port.forget(&entry);
            }
            Ok(())
        }
        Some(_) => Err(format!("child_id {child_id} already in use")),
    }
}

fn spawn_child(request: &SpawnRequest, port: &Port) -> Result<(), SpawnError> {
    let child_id = request.child_id;
    let mut cmd = Command::new(&request.executable);
    cmd.args(&request.args);
    if request.clean_env {
        cmd.env_clear();
    }
    for (name, value) in &request.env {
        match value {
            Some(value) => cmd.env(name, value),
            None => cmd.env_remove(name),
        };
    }
    if let Some(d) = &request.dir {
        cmd.current_dir(d);
    }
    cmd.stdin(Stdio::piped());
    cmd.stdout(Stdio::piped());
    cmd.stderr(Stdio::piped());

    #[cfg(unix)]
    configure_unix_child(&mut cmd);

    // Held from before the fork until the entry is in the map: the child's
    // group exists as soon as its `setsid` runs, and until a stale entry with
    // the same (recycled) number is retired below, no reaper or delayed-kill
    // thread may look at the map.
    let mut map = port
        .children
        .lock()
        .map_err(|e| format!("children lock poisoned: {e}"))?;

    // Windows: start suspended, join a kill-on-close job, then resume, so
    // nothing the child starts can escape the job (BT-5195). No console window.
    #[cfg(windows)]
    let (mut child, job) = {
        use std::os::windows::process::CommandExt;
        const CREATE_NO_WINDOW: u32 = 0x0800_0000;
        cmd.creation_flags(CREATE_NO_WINDOW | beamtalk_process::winjob::CREATE_SUSPENDED);
        beamtalk_process::winjob::spawn_in_job(&mut cmd)
            .map_err(|e| SpawnError::from_spawn(e, request))?
    };
    // Unix: the watchdog runs before the first child does, so no child is
    // ever started without one to clean up after a dead port.
    #[cfg(unix)]
    let watchdog = port.watchdog_for_spawn();
    #[cfg(not(windows))]
    let mut child = cmd
        .spawn()
        .map_err(|e| SpawnError::from_spawn(e, request))?;

    // After setsid(), the child's pgid equals its own pid.
    #[cfg(unix)]
    let pgid = libc::pid_t::try_from(child.id()).map_err(|e| format!("child pid: {e}"))?;
    let (Some(stdout), Some(stderr)) = (child.stdout.take(), child.stderr.take()) else {
        // Unreachable with `Stdio::piped()`; do not leave the child running.
        let _ = child.kill();
        let _ = child.wait();
        return Err("stdout/stderr not captured".to_string().into());
    };
    let gate = Arc::new(EventGate::default());
    let stdin = child
        .stdin
        .take()
        .map(|s| spawn_stdin_writer(child_id, s, &port.writer, &gate));
    // Under the children lock, like the reaper's unregister, so a group
    // number's `-` and `+` cannot interleave.
    #[cfg(unix)]
    {
        forget_recycled(&map, pgid, port);
        if let Some(watchdog) = watchdog {
            watchdog.register(pgid);
        }
    }
    map.insert(
        child_id,
        ChildEntry {
            stdin,
            gate: Arc::clone(&gate),
            #[cfg(unix)]
            pgid,
            #[cfg(windows)]
            job,
        },
    );
    drop(map);

    // Before the readers and the reaper exist, so no event of the child can
    // precede it.
    if request.report_start {
        send_event(&port.writer, &started_event(child_id));
    }

    let (reader_tx, reader_rx) = mpsc::channel();
    spawn_reader_thread(
        child_id,
        stdout,
        port,
        &gate,
        Stream::Stdout,
        reader_tx.clone(),
    );
    spawn_reader_thread(child_id, stderr, port, &gate, Stream::Stderr, reader_tx);

    let port = port.clone();
    thread::spawn(move || {
        reap(
            child,
            child_id,
            &port,
            &gate,
            reader_rx,
            #[cfg(unix)]
            pgid,
        );
    });

    Ok(())
}

/// The reaper thread: wait for the child, report its exit once its output is
/// drained, and keep its entry until nothing it left behind remains.
/// (`reader_rx` is taken by value so Unix can drop it once drained.)
#[cfg_attr(windows, allow(clippy::needless_pass_by_value))]
fn reap(
    mut child: std::process::Child,
    child_id: u32,
    port: &Port,
    gate: &Arc<EventGate>,
    reader_rx: Receiver<ReaderEvent>,
    #[cfg(unix)] pgid: libc::pid_t,
) {
    let exit_code = match child.wait() {
        Ok(status) => beamtalk_process::exit_code::shell_exit_code(status),
        Err(e) => {
            error!("wait() failed for child {child_id}: {e}");
            -1
        }
    };
    gate.mark_reaped();
    // Unix: from now on the group number can be recycled once the group
    // empties, so the watchdog is told the moment it does, even during
    // the drain (a `setsid` grandchild can hold the pipes for a while).
    #[cfg(unix)]
    let group_gone = || {
        if !gate.forgotten.load(Ordering::Acquire) {
            // Under the children lock, so a spawn that reuses this group
            // number cannot register it between the check and the unregister
            // (and a spawn that already reused it has forgotten this entry).
            let _map = port
                .children
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            if !watchdog::group_exists(pgid) {
                port.forget_pgid(pgid, gate);
            }
        }
        gate.forgotten.load(Ordering::Acquire)
    };
    // Let the readers deliver the rest of the output for as long as it
    // keeps flowing, then report the exit whether or not a grandchild
    // still holds the pipes.
    let mut open_pipes = 2;
    #[cfg(unix)]
    drain_readers(
        &reader_rx,
        &gate.forwarding,
        &mut open_pipes,
        port.drain,
        DRAIN_MAX,
        || {
            group_gone();
        },
    );
    #[cfg(not(unix))]
    drain_readers(
        &reader_rx,
        &gate.forwarding,
        &mut open_pipes,
        port.drain,
        DRAIN_MAX,
        || {},
    );
    gate.await_stdin_reports(port.drain);
    gate.send_exit(&port.writer, child_id, exit_code);
    // Keep the entry, so whatever the child left behind stays killable
    // (and dies with the port), for as long as there is anything left.
    #[cfg(unix)]
    {
        // Nothing reads reader events any more; let the readers' sends
        // fail rather than pile up while a chatty grandchild lives.
        drop(reader_rx);
        while !group_gone() {
            thread::sleep(GROUP_POLL);
        }
    }
    #[cfg(not(unix))]
    drain_readers(
        &reader_rx,
        &gate.forwarding,
        &mut open_pipes,
        Duration::MAX,
        Duration::MAX,
        || {},
    );
    port.remove_child(child_id, gate);
}

/// What a reader thread tells the reaper.
enum ReaderEvent {
    /// A chunk of output was forwarded.
    Progress,
    /// The pipe reached EOF (or failed); the reader is done.
    Eof,
}

/// A chunk being forwarded (BT-5774): counted in the gate's `forwarding`
/// while the send lasts, which can be as long as the BEAM applies
/// backpressure, then reported as `Progress`. A drop guard, so a send that
/// panics still ends the count.
struct Forwarding<'a> {
    gate: &'a EventGate,
    to_reaper: &'a mpsc::Sender<ReaderEvent>,
}

impl<'a> Forwarding<'a> {
    fn start(gate: &'a EventGate, to_reaper: &'a mpsc::Sender<ReaderEvent>) -> Self {
        gate.forwarding.fetch_add(1, Ordering::AcqRel);
        Self { gate, to_reaper }
    }
}

impl Drop for Forwarding<'_> {
    fn drop(&mut self) {
        // `Progress` first: the reaper restarts its idle clock from it, so
        // the count must not reach zero before it is queued.
        let _ = self.to_reaper.send(ReaderEvent::Progress);
        self.gate.forwarding.fetch_sub(1, Ordering::AcqRel);
    }
}

/// Wait for the reader threads to reach EOF, for at most `max`, and giving up
/// once no output has been forwarded for `idle`.
///
/// The idle limit does not end the wait while a reader is forwarding a chunk
/// (`forwarding` is non-zero, BT-5774): a send blocks for as long as the
/// BEAM applies backpressure, which is not a quiet pipe, and `exit` sent then
/// would drop the output still to come. The idle clock restarts when the
/// send completes. `max` is a wall-clock cap regardless.
///
/// A reader that panicked drops its sender instead of sending `Eof`, which
/// ends the wait once no sender is left. `tick` runs at least every
/// [`DRAIN_TICK`] while waiting.
fn drain_readers(
    events: &Receiver<ReaderEvent>,
    forwarding: &AtomicUsize,
    open_pipes: &mut usize,
    idle: Duration,
    max: Duration,
    mut tick: impl FnMut(),
) {
    let start = Instant::now();
    let mut quiet_since = start;
    while *open_pipes > 0 {
        let now = Instant::now();
        if forwarding.load(Ordering::Acquire) > 0 {
            quiet_since = now;
        }
        let left = idle
            .saturating_sub(now - quiet_since)
            .min(max.saturating_sub(now - start));
        if left.is_zero() {
            return;
        }
        tick();
        match events.recv_timeout(left.min(DRAIN_TICK)) {
            Ok(ReaderEvent::Progress) => quiet_since = Instant::now(),
            Ok(ReaderEvent::Eof) => *open_pipes -= 1,
            Err(RecvTimeoutError::Timeout) => {}
            Err(RecvTimeoutError::Disconnected) => *open_pipes = 0,
        }
    }
}

/// A child's stdin queue: writes in, a writer thread out, bounded by the
/// number of bytes waiting. Clones share one queue; only the command thread
/// pushes.
#[derive(Clone)]
struct StdinQueue {
    tx: mpsc::Sender<Vec<u8>>,
    /// Set once a write has been dropped: the child's input stream has a
    /// hole in it, so no later write may reach it either.
    broken: Arc<AtomicBool>,
    /// The child's gate, which holds the state shared with the writer thread.
    gate: Arc<EventGate>,
    /// Where `stdin_queued` goes.
    events: SharedWriter,
}

impl StdinQueue {
    /// Queue `data` for the child without blocking.
    ///
    /// Refused when the bytes already waiting plus `data` would exceed
    /// [`STDIN_QUEUE_BYTES`]. A write into an empty queue is always accepted,
    /// whatever its size, so a single large write still goes through. Once a
    /// write has been refused, every later write is refused too, even after
    /// the child catches up: otherwise it would read a stream with a line
    /// missing from the middle.
    ///
    /// An accepted write is acknowledged here with `stdin_queued`, under the
    /// stdin lock, so the writer thread's report on it cannot come first.
    fn push(&self, child_id: u32, data: Vec<u8>) -> Result<(), String> {
        if self.broken.load(Ordering::Acquire) {
            return Err(format!(
                "stdin input for child {child_id} was dropped earlier; \
                 refusing later writes"
            ));
        }
        let mut stdin = self.gate.stdin_state();
        if stdin.failed {
            return Err(format!(
                "stdin closed for child {child_id}: the child no longer reads its input"
            ));
        }
        let len = data.len();
        let pending = stdin.pending;
        if pending > 0 && pending.saturating_add(len) > STDIN_QUEUE_BYTES {
            self.broken.store(true, Ordering::Release);
            return Err(format!(
                "stdin queue full for child {child_id}: {pending} bytes pending, \
                 the child is not reading its input"
            ));
        }
        if self.tx.send(data).is_err() {
            // Unreachable while `failed` is clear: the writer thread only
            // ends on a failed write, or once every sender is gone.
            return Err(format!(
                "stdin closed for child {child_id}: the child no longer reads its input"
            ));
        }
        stdin.pending += len;
        stdin.unreported += 1;
        send_event(&self.events, &stdin_queued_event(child_id));
        Ok(())
    }
}

/// What a child's stdin queue and its writer thread share (in [`EventGate`]).
#[derive(Default)]
struct StdinState {
    /// Bytes accepted (`stdin_queued`) but not yet reported written; bounds
    /// the queue.
    pending: usize,
    /// Writes accepted but not yet reported, counted apart from `pending` so
    /// a zero-length write is waited for too.
    unreported: usize,
    /// Set once the writer thread has failed: no write is queued after its
    /// `stdin_failed`.
    failed: bool,
}

/// Start the thread that owns `stdin` and feeds it from a [`StdinQueue`].
///
/// Each write is reported once it is in the pipe (`stdin_written`). A write
/// that fails (the child closed its stdin or exited) is reported as
/// `stdin_failed`, which also covers every write queued behind it, and ends
/// the thread, so later `write_stdin` commands are refused rather than
/// queued (BT-5269). Dropping the queue (`close_stdin`, or the entry going
/// away) lets the thread finish the queued writes and then close the pipe:
/// EOF for the child. Reports go through the child's [`EventGate`], so none
/// follows `exit`; the reaper waits a bounded time for them before `exit`
/// (see [`EventGate::await_stdin_reports`]).
fn spawn_stdin_writer(
    child_id: u32,
    stdin: impl Write + Send + 'static,
    events: &SharedWriter,
    gate: &Arc<EventGate>,
) -> StdinQueue {
    let (tx, rx) = mpsc::channel::<Vec<u8>>();
    let report_to = Arc::clone(events);
    let writer_gate = Arc::clone(gate);
    thread::spawn(move || {
        let gate = writer_gate;
        let mut stdin = stdin;
        for data in rx {
            let result = stdin.write_all(&data).and_then(|()| stdin.flush());
            let mut state = gate.stdin_state();
            match result {
                Ok(()) => {
                    gate.send(&report_to, &stdin_written_event(child_id));
                    state.pending = state.pending.saturating_sub(data.len());
                    state.unreported = state.unreported.saturating_sub(1);
                }
                Err(e) => {
                    debug!("stdin write failed for child {child_id}: {e}");
                    let reason = format!(
                        "stdin closed for child {child_id}: the child no longer reads its input ({e})"
                    );
                    gate.send(&report_to, &stdin_failed_event(child_id, &reason));
                    // Every write still queued is covered by this report.
                    state.failed = true;
                    state.pending = 0;
                    state.unreported = 0;
                }
            }
            drop(state);
            gate.stdin_settled.notify_all();
            if gate.stdin_state().failed {
                return;
            }
        }
    });
    StdinQueue {
        tx,
        broken: Arc::new(AtomicBool::new(false)),
        gate: Arc::clone(gate),
        events: Arc::clone(events),
    }
}

#[derive(Clone, Copy)]
enum Stream {
    Stdout,
    Stderr,
}

/// Spawn a reader thread that forwards one output stream as events.
fn spawn_reader_thread<R: Read + Send + 'static>(
    child_id: u32,
    reader: R,
    port: &Port,
    gate: &Arc<EventGate>,
    stream: Stream,
    to_reaper: mpsc::Sender<ReaderEvent>,
) {
    let writer = Arc::clone(&port.writer);
    let gate = Arc::clone(gate);
    thread::spawn(move || {
        let mut buf = [0u8; 4096];
        let mut reader = reader;
        loop {
            match reader.read(&mut buf) {
                Ok(0) => break,
                Ok(n) => {
                    let event = match stream {
                        Stream::Stdout => stdout_event(child_id, &buf[..n]),
                        Stream::Stderr => stderr_event(child_id, &buf[..n]),
                    };
                    let _forwarding = Forwarding::start(&gate, &to_reaper);
                    gate.send(&writer, &event);
                }
                Err(e) => {
                    debug!("read error for child {child_id}: {e}");
                    break;
                }
            }
        }
        let _ = to_reaper.send(ReaderEvent::Eof);
    });
}

/// Unix child setup, run in the forked child before `exec`.
///
/// - `setsid`: the child leads a new session and process group, so the whole
///   group can be signalled and a terminal signal aimed at the BEAM does not
///   reach it.
/// - Linux: `PR_SET_PDEATHSIG(SIGKILL)`, so the child dies with the port even
///   if the port is killed with SIGKILL. The signal fires when the *thread* that forked
///   exits, which is why children are spawned only on the command thread.
/// - A clean signal state ([`reset_signals`]), so the child sees the SIGTERM
///   that `kill` and shutdown send it.
#[cfg(unix)]
fn configure_unix_child(cmd: &mut Command) {
    use std::os::unix::process::CommandExt;
    #[cfg(target_os = "linux")]
    // SAFETY: getpid(2) has no preconditions.
    let parent = unsafe { libc::getpid() };
    // SAFETY: the closure calls only async-signal-safe functions (setsid,
    // prctl, getppid, signal, sigemptyset, pthread_sigmask) and allocates
    // nothing.
    unsafe {
        cmd.pre_exec(move || {
            if libc::setsid() < 0 {
                return Err(io::Error::last_os_error());
            }
            #[cfg(target_os = "linux")]
            {
                if libc::prctl(libc::PR_SET_PDEATHSIG, libc::SIGKILL) < 0 {
                    return Err(io::Error::last_os_error());
                }
                // The port died between fork and prctl: the signal will never
                // come, so do not start.
                if libc::getppid() != parent {
                    return Err(io::Error::from_raw_os_error(libc::ESRCH));
                }
            }
            reset_signals()
        });
    }
}

/// Give a forked child an empty signal mask and default dispositions.
///
/// Both survive `exec`, and `std::process::Command` resets neither (bar
/// SIGPIPE's disposition). The mask is the port's own (see
/// [`block_termination_signals`]); ignored signals are whatever the port
/// inherited (the BEAM ignores SIGFPE). Async-signal-safe.
#[cfg(unix)]
fn reset_signals() -> io::Result<()> {
    // The standard signals are 1..=31 on Linux and macOS.
    for sig in 1..32 {
        // SAFETY: SIG_DFL installs no handler code. SIGKILL and SIGSTOP are
        // refused, which leaves them at the default they always have.
        unsafe { libc::signal(sig, libc::SIG_DFL) };
    }
    // SAFETY: sigemptyset initialises the local set before pthread_sigmask
    // reads it; the old-set pointer may be null.
    let rc = unsafe {
        let mut none: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&raw mut none);
        libc::pthread_sigmask(libc::SIG_SETMASK, &raw const none, std::ptr::null_mut())
    };
    if rc == 0 {
        Ok(())
    } else {
        Err(io::Error::from_raw_os_error(rc))
    }
}

/// Retire every entry holding `pgid`, the PID (and so group) of a child just
/// spawned. The kernel never hands out a PID that is still a live process, a
/// zombie or a live group's ID, so such an entry is stale, reaped or not (its
/// reaper may not have marked it yet): its group emptied and the number now
/// names the new child's. It must never signal it. Called with the children
/// lock held.
#[cfg(unix)]
fn forget_recycled(map: &HashMap<u32, ChildEntry>, pgid: libc::pid_t, port: &Port) {
    for stale in map.values().filter(|e| e.pgid == pgid) {
        port.forget_pgid(pgid, &stale.gate);
    }
}

/// Whether `child_id` is still registered as the incarnation behind `gate`.
#[cfg(unix)]
fn still_registered(children: &ChildMap, child_id: u32, gate: &Arc<EventGate>) -> bool {
    children
        .lock()
        .is_ok_and(|m| m.get(&child_id).is_some_and(|e| Arc::ptr_eq(&e.gate, gate)))
}

fn handle_kill(request: &Map, port: &Port) -> Result<(), String> {
    handle_kill_with(request, port, KILL_GRACE, thread::sleep)
}

/// Unix kill: SIGTERM now, SIGKILL after `grace` on a helper thread. `wait`
/// is how the helper sleeps between polls (injected so tests can prove that
/// nothing waits on the command thread). Windows terminates the Job Object at
/// once and ignores both.
fn handle_kill_with(
    request: &Map,
    port: &Port,
    grace: Duration,
    wait: fn(Duration),
) -> Result<(), String> {
    #[cfg(windows)]
    let _ = (grace, wait);
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;

    let map = port
        .children
        .lock()
        .map_err(|e| format!("children lock poisoned: {e}"))?;
    let entry = map
        .get(&child_id)
        .ok_or_else(|| format!("child {child_id} not found"))?;

    #[cfg(unix)]
    {
        let gate = Arc::clone(&entry.gate);
        let Some(pgid) = entry.signallable_pgid() else {
            return Ok(()); // Exited, and nothing it left behind remains.
        };
        // SIGTERM to the whole process group, still under the lock (so a
        // spawn cannot recycle the number in between). The group outlives
        // the child while a grandchild holds the pipes, so this reaches it too.
        // SAFETY: kill(2) to a process group this port created.
        let rc = unsafe { libc::kill(-pgid, libc::SIGTERM) };
        drop(map);
        if rc < 0 {
            let err = io::Error::last_os_error();
            if err.raw_os_error() == Some(libc::ESRCH) {
                return Ok(()); // Process group already gone.
            }
            warn!("SIGTERM to pgid -{pgid} failed: {err}");
        }

        // Escalate to SIGKILL on a helper thread: waiting here would freeze
        // every other command.
        let children = Arc::clone(&port.children);
        thread::spawn(move || {
            let outcome = terminate_and_wait(
                grace,
                KILL_POLL,
                wait,
                || {}, // SIGTERM already sent above.
                || !still_registered(&children, child_id, &gate),
            );
            if outcome == Outcome::GraceExpired {
                // Re-check under the lock: never signal a reused child_id (a
                // new child), nor a group that has emptied since.
                if let Ok(map) = children.lock()
                    && let Some(entry) = map.get(&child_id)
                    && Arc::ptr_eq(&entry.gate, &gate)
                    && let Some(pgid) = entry.signallable_pgid()
                {
                    // SAFETY: SIGKILL to a process group this port created.
                    unsafe { libc::kill(-pgid, libc::SIGKILL) };
                }
            }
        });
    }

    #[cfg(windows)]
    if let Err(e) = entry.job.terminate(1) {
        warn!("TerminateJobObject failed for child {child_id}: {e}");
    }

    Ok(())
}

fn handle_write_stdin(request: &Map, port: &Port) -> Result<(), String> {
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;
    let data = map_get(request, "data")
        .and_then(term_to_bytes)
        .ok_or("missing or invalid data")?;

    let queue = {
        let map = port
            .children
            .lock()
            .map_err(|e| format!("children lock poisoned: {e}"))?;
        let entry = map
            .get(&child_id)
            .ok_or_else(|| format!("child {child_id} not found"))?;
        entry
            .stdin
            .clone()
            .ok_or("stdin already closed for this child")?
    };
    // Never blocks on the child: the writer thread does the (possibly
    // blocking) I/O. Answers `stdin_queued` itself, so the writer's report
    // cannot precede it; the children lock is not held while it does.
    queue.push(child_id, data)
}

fn handle_close_stdin(request: &Map, port: &Port) -> Result<(), String> {
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;

    let mut map = port
        .children
        .lock()
        .map_err(|e| format!("children lock poisoned: {e}"))?;
    let entry = map
        .get_mut(&child_id)
        .ok_or_else(|| format!("child {child_id} not found"))?;
    // Dropping the queue lets the writer thread finish the queued writes and
    // then close the pipe, sending EOF to the child.
    entry.stdin = None;
    Ok(())
}

/// Answers `replaced` or `replace_failed` itself, on the command thread: the
/// BEAM sends the next `replace` only after the answer.
fn handle_replace(request: &Map, port: &Port) -> Result<(), String> {
    let child_id = map_get(request, "child_id")
        .and_then(term_to_child_id)
        .ok_or("missing or invalid child_id")?;
    let path = |key: &str| {
        map_get(request, key)
            .and_then(term_to_string)
            .ok_or_else(|| format!("missing or invalid {key}"))
    };
    let (from, to) = (path("from")?, path("to")?);
    let event = match beamtalk_process::replace::replace(from.as_ref(), to.as_ref()) {
        Ok(()) => replaced_event(child_id),
        Err(error) => replace_failed_event(child_id, &error),
    };
    send_event(&port.writer, &event);
    Ok(())
}

fn handle_command(term: &Term, port: &Port) -> Result<(), String> {
    let Term::Map(map) = term else {
        return Err("command must be a map".to_string());
    };

    let command = match map_get(map, "command") {
        Some(Term::Atom(a)) => a.name.as_str(),
        _ => return Err("missing or invalid 'command' field".to_string()),
    };

    match command {
        "spawn" => handle_spawn(map, port, false),
        "spawn_clean" => {
            // First, so the BEAM can tell this binary from one too old to
            // know the command.
            if let Some(child_id) = command_child_id(term) {
                send_event(&port.writer, &spawn_accepted_event(child_id));
            }
            handle_spawn(map, port, true)
        }
        "start" => handle_start(map, port),
        "kill" => handle_kill(map, port),
        "write_stdin" => handle_write_stdin(map, port),
        "close_stdin" => handle_close_stdin(map, port),
        "replace" => handle_replace(map, port),
        _ => Err(format!("unknown command: {command}")),
    }
}

/// The `child_id` a command names, if it names a valid one.
fn command_child_id(term: &Term) -> Option<u32> {
    let Term::Map(map) = term else { return None };
    map_get(map, "child_id").and_then(term_to_child_id)
}

/// The command's name, or `undefined` when it has none.
fn command_name(term: &Term) -> &str {
    match term {
        Term::Map(map) => match map_get(map, "command") {
            Some(Term::Atom(a)) => a.name.as_str(),
            _ => "undefined",
        },
        _ => "undefined",
    }
}

/// The `child_id` that needs a synthetic exit event after `term` failed, if any.
///
/// Only a failed `spawn` qualifies, and only when no live child holds the id
/// (one whose `exit` has not been sent yet):
/// a duplicate-id spawn is rejected while the id belongs to a different,
/// still-running child, and an exit event for it would tell the BEAM that
/// child had died.
fn failed_spawn_child_id(term: &Term, children: &ChildMap) -> Option<u32> {
    let Term::Map(map) = term else { return None };
    if !matches!(map_get(map, "command"), Some(Term::Atom(a)) if a.name == "spawn" || a.name == "spawn_clean")
    {
        return None;
    }
    let child_id = command_child_id(term)?;
    // An entry whose `exit` was already sent is no longer the BEAM's child.
    let live = children
        .lock()
        .is_ok_and(|m| m.get(&child_id).is_some_and(|e| !e.gate.exit_sent()));
    (!live).then_some(child_id)
}

/// Read and run commands from `input` until EOF, then kill every child.
///
/// A failed command naming a `child_id` is answered with an `error` event;
/// a failed `spawn` is also answered with `exit -1` (see
/// [`failed_spawn_child_id`]).
fn run_command_loop(input: &mut impl Read, port: &Port) {
    loop {
        let packet = match etf::read_packet(input) {
            Ok(Some(data)) => data,
            Ok(None) => break, // EOF — BEAM closed the port.
            Err(e) => {
                error!("Failed to read packet: {e}");
                break;
            }
        };

        let term = match Term::decode(io::Cursor::new(&packet)) {
            Ok(t) => t,
            Err(e) => {
                error!("ETF decode error: {e}");
                continue;
            }
        };

        // An accepted `write_stdin` was answered `stdin_queued` by
        // `StdinQueue::push`, so the BEAM learns which write is dropped, not
        // just that one was (BT-5248).
        match handle_command(&term, port) {
            Ok(()) => {}
            Err(e) => {
                warn!("Command error: {e}");
                if let Some(child_id) = command_child_id(&term) {
                    send_event(
                        &port.writer,
                        &error_event(child_id, command_name(&term), &e),
                    );
                }
                if let Some(child_id) = failed_spawn_child_id(&term, &port.children) {
                    send_event(&port.writer, &exit_event(child_id, -1));
                }
            }
        }
    }

    // BEAM closed the port — terminate all running children.
    kill_all_children(&port.children);
}

/// Send SIGTERM to all running process groups, wait up to 2 s, then SIGKILL.
fn kill_all_children(children: &ChildMap) {
    #[cfg(unix)]
    kill_all_children_within(children, KILL_GRACE, thread::sleep);

    #[cfg(windows)]
    kill_all_children_windows(children);
}

/// Unix: SIGTERM every group, wait up to `grace` for the reapers to drain the
/// map (each entry goes once its child has exited and its group is empty),
/// then SIGKILL the survivors.
#[cfg(unix)]
fn kill_all_children_within(children: &ChildMap, grace: Duration, wait: fn(Duration)) {
    let pgids = || -> Vec<libc::pid_t> {
        children
            .lock()
            .map(|m| {
                m.values()
                    .filter_map(ChildEntry::signallable_pgid)
                    .collect()
            })
            .unwrap_or_default()
    };
    let initial = pgids();
    if initial.is_empty() {
        return; // Nothing to wait for — exit promptly.
    }
    let outcome = terminate_and_wait(
        grace,
        KILL_POLL,
        wait,
        || {
            for pgid in &initial {
                // SAFETY: SIGTERM to a process group this port created.
                unsafe { libc::kill(-pgid, libc::SIGTERM) };
            }
        },
        || children.lock().is_ok_and(|m| m.is_empty()),
    );
    if outcome == Outcome::GraceExpired {
        for pgid in pgids() {
            // SAFETY: SIGKILL to a process group this port created.
            unsafe { libc::kill(-pgid, libc::SIGKILL) };
        }
    }
}

/// Windows: terminate all Job Objects to kill all process trees.
#[cfg(windows)]
fn kill_all_children_windows(children: &ChildMap) {
    if let Ok(map) = children.lock() {
        for (child_id, entry) in map.iter() {
            if let Err(e) = entry.job.terminate(1) {
                warn!("TerminateJobObject failed for child {child_id}: {e}");
            }
        }
    }
}

// ────────────────────────────────────────────────────────────────
// Termination signals (Unix)

/// The signals that stop the port politely: SIGTERM, and SIGHUP.
#[cfg(unix)]
fn termination_signals() -> libc::sigset_t {
    // SAFETY: sigemptyset/sigaddset initialise and fill a local sigset_t.
    unsafe {
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&raw mut set);
        libc::sigaddset(&raw mut set, libc::SIGTERM);
        libc::sigaddset(&raw mut set, libc::SIGHUP);
        set
    }
}

/// Block the termination signals in this thread. Called first thing in
/// `main`, so every thread started later inherits the mask and only the
/// [`spawn_signal_thread`] thread receives them (via `sigwait`). Children
/// would inherit the mask, so [`reset_signals`] clears it before `exec`.
#[cfg(unix)]
fn block_termination_signals() {
    let set = termination_signals();
    // SAFETY: pthread_sigmask with a valid set and a null old-set pointer.
    unsafe { libc::pthread_sigmask(libc::SIG_BLOCK, &raw const set, std::ptr::null_mut()) };
}

/// On SIGTERM or SIGHUP, kill every child (as at stdin EOF) and exit with
/// `128 + signal`.
#[cfg(unix)]
fn spawn_signal_thread(children: ChildMap) {
    thread::spawn(move || {
        let set = termination_signals();
        let mut sig: libc::c_int = 0;
        // SAFETY: sigwait with a valid set and out-pointer; the set is blocked
        // in every thread (see block_termination_signals).
        if unsafe { libc::sigwait(&raw const set, &raw mut sig) } != 0 {
            return;
        }
        debug!("received signal {sig}; stopping children");
        kill_all_children(&children);
        std::process::exit(128 + sig);
    });
}

// ────────────────────────────────────────────────────────────────
// CLI

#[derive(Debug, Parser)]
#[command(
    name = "beamtalk-exec",
    about = "Beamtalk subprocess management port (ADR 0051)",
    version = env!("BEAMTALK_BUILD_ID")
)]
struct Cli {
    /// Increase logging verbosity (-v: debug, -vv+: trace)
    #[arg(short, long, action = ArgAction::Count)]
    verbose: u8,

    /// Run as a cat replacement: copy stdin to stdout byte for byte, flushing
    /// after every line. Used on Windows where pipe buffering prevents
    /// interactive I/O with regular programs.
    #[arg(long = "cat", hide = true)]
    cat_mode: bool,

    /// Write the target stored in the symbolic link PATH to stdout, without
    /// following it. Used on Windows, where OTP can only resolve a link.
    #[arg(long = "read-link", value_name = "PATH", hide = true)]
    read_link: Option<std::path::PathBuf>,

    /// Run as a watchdog (Unix): end the processes named on stdin once stdin
    /// closes. Started by the port itself and by `beamtalk`.
    #[arg(long = "watchdog", hide = true)]
    watchdog_mode: bool,
}

fn directive_for_verbosity(v: u8) -> &'static str {
    match v {
        0 => "warn",
        1 => "debug",
        _ => "trace",
    }
}

fn main() {
    let cli = Cli::parse();

    if cli.cat_mode {
        cat::run();
    }
    if let Some(path) = &cli.read_link {
        read_link::run(path);
    }
    #[cfg(unix)]
    if cli.watchdog_mode {
        watchdog::run(KILL_GRACE);
    }

    // Before any thread exists, so every thread inherits the mask.
    #[cfg(unix)]
    block_termination_signals();

    // Only initialise tracing when explicitly requested — default must produce
    // no stderr output to avoid interfering with the OTP port protocol.
    let has_rust_log = std::env::var("RUST_LOG").is_ok();
    if has_rust_log || cli.verbose > 0 {
        let env_filter = if has_rust_log {
            EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("warn"))
        } else {
            EnvFilter::new(directive_for_verbosity(cli.verbose))
        };
        let _ = tracing_subscriber::fmt()
            .with_env_filter(env_filter)
            .with_writer(std::io::stderr)
            // Its report of a failed write is an `eprintln!` (BT-6953).
            .log_internal_errors(false)
            .with_ansi(false)
            .try_init();
    }

    #[cfg_attr(not(unix), allow(unused_mut))]
    let mut port = Port::new(Arc::new(Mutex::new(Box::new(io::stdout()))));

    #[cfg(unix)]
    {
        port.watchdog_exe = std::env::current_exe()
            .inspect_err(|e| warn!("no watchdog, cannot find own binary: {e}"))
            .ok();
        spawn_signal_thread(Arc::clone(&port.children));
    }

    // Children are spawned on this (the main) thread only: Linux's
    // PR_SET_PDEATHSIG fires when the forking thread exits.
    run_command_loop(&mut io::stdin().lock(), &port);
}

// ────────────────────────────────────────────────────────────────
// Tests

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::*;
    use eetf::List;
    use serial_test::serial;
    #[cfg(unix)]
    use std::path::Path;

    // NOTE: Packet framing tests are in beamtalk-etf.

    // ── Test harness ────────────────────────────────────────────

    /// A closed directory in `PATH`: Linux answers "permission denied" for a
    /// program that is nowhere, macOS "not found". Both are reported the same.
    #[test]
    #[cfg(unix)]
    fn a_closed_path_directory_is_reported_alike_whatever_the_system_answered() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().expect("tempdir");
        let closed = dir.path().join("closed");
        std::fs::create_dir(&closed).expect("create directory");
        std::fs::set_permissions(&closed, std::fs::Permissions::from_mode(0o000))
            .expect("close it");
        if std::fs::read_dir(&closed).is_ok() {
            eprintln!("not checked: this user may enter every directory");
            return;
        }
        let path = closed.to_str().expect("UTF-8 path").to_string();
        let request = SpawnRequest {
            child_id: 1,
            executable: "bt7165-no-such".to_string(),
            args: Vec::new(),
            env: HashMap::from([("PATH".to_string(), Some(path))]),
            clean_env: false,
            dir: None,
            report_start: true,
        };
        for kind in [io::ErrorKind::PermissionDenied, io::ErrorKind::NotFound] {
            let failure = SpawnError::from_spawn(kind.into(), &request);
            assert!(
                matches!(failure, SpawnError::NotInPath { unsearched: true }),
                "{kind:?}: {failure:?}"
            );
        }
    }

    /// A writer that keeps every byte the port writes.
    #[derive(Clone, Default)]
    struct Capture(Arc<Mutex<Vec<u8>>>);

    impl Write for Capture {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.0.lock().unwrap().extend_from_slice(buf);
            Ok(buf.len())
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    impl Capture {
        /// Every event written so far, decoded.
        fn events(&self) -> Vec<Term> {
            let bytes = self.0.lock().unwrap().clone();
            let mut cursor = io::Cursor::new(bytes);
            let mut events = Vec::new();
            while let Ok(Some(packet)) = etf::read_packet(&mut cursor) {
                events.push(Term::decode(io::Cursor::new(packet)).expect("decode event"));
            }
            events
        }

        /// Wait until some event matches `pred`, and return all events.
        fn wait_for(&self, what: &str, pred: impl Fn(&Term) -> bool) -> Vec<Term> {
            let deadline = Instant::now() + HANG_GUARD;
            loop {
                let events = self.events();
                if events.iter().any(&pred) {
                    return events;
                }
                assert!(
                    Instant::now() < deadline,
                    "no {what} event within {HANG_GUARD:?}; events: {events:?}"
                );
                thread::sleep(Duration::from_millis(10)); // sleep: poll the capture
            }
        }

        fn wait_for_exit(&self, child_id: i32) -> Vec<Term> {
            self.wait_for("exit", |e| is_event(e, "exit", child_id))
        }
    }

    fn test_port() -> (Port, Capture) {
        let capture = Capture::default();
        let port = Port::new(Arc::new(Mutex::new(Box::new(capture.clone()))));
        (port, capture)
    }

    /// Concatenated `stream` payloads for `child_id`.
    fn output(events: &[Term], stream: &str, child_id: i32) -> Vec<u8> {
        events
            .iter()
            .filter(|e| is_event(e, stream, child_id))
            .flat_map(|e| term_to_bytes(payload(e)).expect("binary payload"))
            .collect()
    }

    fn exit_code_of(events: &[Term], child_id: i32) -> Term {
        let exit = events
            .iter()
            .find(|e| is_event(e, "exit", child_id))
            .expect("exit event");
        payload(exit).clone()
    }

    /// BT-5774: a reader blocked forwarding a chunk (BEAM backpressure)
    /// holds the drain open past the idle limit; the idle clock restarts
    /// when the send completes.
    #[test]
    fn drain_waits_for_a_reader_blocked_on_a_send() {
        let idle = Duration::from_millis(200);
        let gate = Arc::new(EventGate::default());
        let (tx, rx) = mpsc::channel();
        let started = Instant::now();
        let (blocked_tx, blocked_rx) = mpsc::channel();
        let reader_gate = Arc::clone(&gate);
        let reader = thread::spawn(move || {
            let forwarding = Forwarding::start(&reader_gate, &tx);
            blocked_tx.send(()).unwrap();
            // sleep: a send blocked for several idle periods.
            thread::sleep(idle * 4);
            drop(forwarding);
            let _ = tx.send(ReaderEvent::Eof);
            let _ = tx.send(ReaderEvent::Eof);
        });
        blocked_rx.recv().unwrap();
        let mut open_pipes = 2;
        drain_readers(
            &rx,
            &gate.forwarding,
            &mut open_pipes,
            idle,
            HANG_GUARD,
            || {},
        );
        assert_eq!(open_pipes, 0, "the drain lasts until both pipes reach EOF");
        assert!(started.elapsed() >= idle * 4);
        reader.join().unwrap();
    }

    /// The `max` cap still ends the drain while a send is blocked.
    #[test]
    fn drain_max_is_a_wall_clock_cap() {
        let gate = EventGate::default();
        let (tx, rx) = mpsc::channel();
        let _forwarding = Forwarding::start(&gate, &tx);
        let mut open_pipes = 2;
        let started = Instant::now();
        drain_readers(
            &rx,
            &gate.forwarding,
            &mut open_pipes,
            Duration::from_millis(50),
            Duration::from_millis(300),
            || {},
        );
        assert_eq!(open_pipes, 2);
        assert!(started.elapsed() < HANG_GUARD);
    }

    fn is_registered(port: &Port, child_id: u32) -> bool {
        port.children.lock().unwrap().contains_key(&child_id)
    }

    fn wait_until_unregistered(port: &Port, child_id: u32) {
        let deadline = Instant::now() + HANG_GUARD;
        while is_registered(port, child_id) {
            assert!(Instant::now() < deadline, "child {child_id} not removed");
            thread::sleep(Duration::from_millis(10)); // sleep: poll for the reaper thread
        }
    }

    /// Run `f` on another thread and fail if it does not return in time: a
    /// command that blocks the command thread is the bug under test.
    fn must_return<T: Send + 'static>(what: &str, f: impl FnOnce() -> T + Send + 'static) -> T {
        let (tx, rx) = mpsc::channel();
        thread::spawn(move || {
            let _ = tx.send(f());
        });
        rx.recv_timeout(HANG_GUARD)
            .unwrap_or_else(|_| panic!("{what} blocked the command thread"))
    }

    // ── ETF event encoding ──────────────────────────────────────

    #[test]
    fn stdout_event_encodes_correctly() {
        let event = stdout_event(42, b"hello");
        let mut buf = Vec::new();
        event.encode(&mut buf).unwrap();
        let decoded = Term::decode(io::Cursor::new(buf)).unwrap();
        assert_eq!(
            decoded,
            tuple3(atom("stdout"), int_term(42), binary_term(b"hello"))
        );
    }

    #[test]
    fn stderr_event_encodes_correctly() {
        let event = stderr_event(7, b"err");
        let (tag, id) = parts(&event);
        assert_eq!((tag, id), ("stderr", &int_term(7)));
    }

    #[test]
    fn exit_event_encodes_correctly() {
        assert_eq!(
            exit_event(1, 0),
            tuple3(atom("exit"), int_term(1), int_term(0))
        );
    }

    #[test]
    fn error_event_encodes_correctly() {
        assert_eq!(
            error_event(3, "spawn", "bad"),
            Term::from(eetf::Tuple::from(vec![
                atom("error"),
                int_term(3),
                atom("spawn"),
                binary_term(b"bad")
            ]))
        );
    }

    #[test]
    fn stdin_queued_event_encodes_correctly() {
        assert_eq!(
            stdin_queued_event(3),
            Term::from(eetf::Tuple::from(vec![atom("stdin_queued"), int_term(3)]))
        );
    }

    // ── Command parsing ─────────────────────────────────────────

    #[test]
    fn replace_commands_are_each_answered_by_name() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = |name: &str| dir.path().join(name).to_str().expect("path").to_string();
        for name in ["a", "b", "new-a"] {
            std::fs::write(path(name), name).expect("write");
        }
        let replace = |id: i32, from: &str, to: &str| {
            Term::from(Map::from([
                (atom("command"), atom("replace")),
                (atom("child_id"), int_term(id)),
                (atom("from"), binary_term(path(from).as_bytes())),
                (atom("to"), binary_term(path(to).as_bytes())),
            ]))
        };
        let input: Vec<u8> = [replace(7, "new-a", "a"), replace(8, "missing", "b")]
            .iter()
            .flat_map(packet)
            .collect();
        let (port, capture) = test_port();
        run_command_loop(&mut io::Cursor::new(input), &port);
        assert_eq!(
            capture.events(),
            [
                Term::from(eetf::Tuple::from(vec![atom("replaced"), int_term(7)])),
                tuple3(atom("replace_failed"), int_term(8), atom("enoent")),
            ]
        );
        let text = |name: &str| std::fs::read_to_string(path(name)).expect("read");
        assert_eq!((text("a"), text("b")), ("new-a".into(), "b".into()));
    }

    #[test]
    fn handle_command_not_a_map_returns_error() {
        let (port, _) = test_port();
        assert!(handle_command(&atom("not_a_map"), &port).is_err());
    }

    #[test]
    fn handle_command_unknown_command_returns_error() {
        let (port, _) = test_port();
        let req = Term::from(Map::from([(atom("command"), atom("unknown_cmd"))]));
        assert!(handle_command(&req, &port).is_err());
    }

    #[test]
    fn handle_command_missing_command_returns_error() {
        let (port, _) = test_port();
        let req = Term::from(Map::from([(atom("other"), atom("value"))]));
        assert!(handle_command(&req, &port).is_err());
    }

    #[test]
    fn term_to_child_id_valid() {
        assert_eq!(term_to_child_id(&int_term(99)), Some(99));
    }

    #[test]
    fn term_to_child_id_negative_returns_none() {
        assert_eq!(term_to_child_id(&int_term(-1)), None);
    }

    #[test]
    fn term_to_child_id_non_integer_returns_none() {
        assert_eq!(term_to_child_id(&atom("foo")), None);
    }

    // ── Malformed spawn requests (BT-5195 item 3) ───────────────

    /// Before BT-5195 a bad element made the whole list default to empty and
    /// the child was spawned with no arguments (or no environment).
    #[test]
    fn malformed_args_or_env_are_rejected_without_spawning() {
        let (port, _) = test_port();
        let mut bad_args = spawn_term(40, "/bin/sh", &[]);
        let mut bad_env = spawn_term(41, "/bin/sh", &[]);
        let mut bad_dir = spawn_term(42, "/bin/sh", &[]);
        let Term::Map(m) = &mut bad_args else {
            unreachable!()
        };
        m.map.insert(
            atom("args"),
            Term::from(List::from(vec![binary_term(b"-c"), atom("not_a_binary")])),
        );
        let Term::Map(m) = &mut bad_env else {
            unreachable!()
        };
        m.map.insert(
            atom("env"),
            Term::from(Map::from([(binary_term(b"K"), binary_term(&[0xff]))])),
        );
        let Term::Map(m) = &mut bad_dir else {
            unreachable!()
        };
        m.map.insert(atom("dir"), int_term(5));

        let err = handle_command(&bad_args, &port).unwrap_err();
        assert!(err.contains("args element 1"), "{err}");
        let err = handle_command(&bad_env, &port).unwrap_err();
        assert!(err.contains("env value for 'K'"), "{err}");
        let err = handle_command(&bad_dir, &port).unwrap_err();
        assert!(err.contains("dir"), "{err}");
        assert!(port.children.lock().unwrap().is_empty(), "nothing spawned");
    }

    #[test]
    fn absent_args_and_env_default_to_empty() {
        let req = Map::from([
            (atom("child_id"), int_term(1)),
            (atom("executable"), binary_term(b"x")),
        ]);
        let parsed = parse_spawn(&req, false).expect("parse");
        assert!(parsed.args.is_empty() && parsed.env.is_empty() && parsed.dir.is_none());
    }

    // ── Command loop (BT-5195 item 8) ───────────────────────────

    fn packet(term: &Term) -> Vec<u8> {
        let mut body = Vec::new();
        term.encode(&mut body).unwrap();
        let mut framed = Vec::new();
        etf::write_packet(&mut framed, &body).unwrap();
        framed
    }

    /// Commands that fail get an `error` event naming the child; a failed
    /// spawn also gets `exit -1`; an undecodable packet is skipped; EOF ends
    /// the loop.
    #[test]
    fn command_loop_answers_failures_and_stops_at_eof() {
        let (port, capture) = test_port();
        let mut bad_spawn = spawn_term(5, "/bin/sh", &[]);
        let Term::Map(m) = &mut bad_spawn else {
            unreachable!()
        };
        m.map.insert(atom("args"), atom("not_a_list"));

        let mut input = Vec::new();
        input.extend(packet(&bad_spawn));
        let mut garbage = Vec::new();
        etf::write_packet(&mut garbage, b"\x83garbage").unwrap();
        input.extend(garbage);
        input.extend(packet(&command("kill", 6, vec![])));
        input.extend(packet(&write_stdin_term(7, b"x")));
        input.extend(packet(&command("bogus", 8, vec![])));
        input.extend(packet(&atom("not_a_map")));

        run_command_loop(&mut io::Cursor::new(input), &port);

        let events = capture.events();
        let summary: Vec<(String, Term)> = events
            .iter()
            .map(|e| {
                let (tag, id) = parts(e);
                (tag.to_string(), id.clone())
            })
            .collect();
        assert_eq!(
            summary,
            vec![
                ("error".to_string(), int_term(5)),
                ("exit".to_string(), int_term(5)),
                ("error".to_string(), int_term(6)),
                ("error".to_string(), int_term(7)),
                ("error".to_string(), int_term(8)),
            ]
        );
        assert_eq!(exit_code_of(&events, 5), int_term(-1));
        let reason = term_to_string(payload(&events[0])).unwrap();
        assert!(reason.contains("args"), "{reason}");
        let command_of = |e: &Term| match e {
            Term::Tuple(t) => t.elements[2].clone(),
            _ => unreachable!(),
        };
        assert_eq!(command_of(&events[0]), atom("spawn"));
        assert_eq!(command_of(&events[3]), atom("write_stdin"));
        assert_eq!(command_of(&events[4]), atom("bogus"));
    }

    /// A child spawned through the loop reports its output and exit; EOF on
    /// the command stream then returns.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn command_loop_runs_a_child_to_completion() {
        let (port, capture) = test_port();
        let (mut reader, mut writer) = io::pipe().expect("pipe");
        let loop_port = port.clone();
        let handle = thread::spawn(move || {
            run_command_loop(&mut reader, &loop_port);
        });
        writer
            .write_all(&packet(&spawn_term(9, "/bin/sh", &["-c", "echo hello"])))
            .unwrap();
        let events = capture.wait_for_exit(9);
        assert_eq!(output(&events, "stdout", 9), b"hello\n");
        assert_eq!(exit_code_of(&events, 9), int_term(0));
        assert!(
            is_event(events.last().unwrap(), "exit", 9),
            "exit is the last event: {events:?}"
        );
        drop(writer);
        must_return("loop at EOF", move || handle.join().unwrap());
    }

    // ── spawn / kill integration (Unix) ─────────────────────────

    #[test]
    #[cfg(unix)]
    #[serial]
    fn spawn_true_succeeds_and_exits() {
        let (port, capture) = test_port();
        handle_command(&spawn_term(1, "/usr/bin/env", &["true"]), &port).expect("spawn `env true`");
        let events = capture.wait_for_exit(1);
        assert_eq!(exit_code_of(&events, 1), int_term(0));
        wait_until_unregistered(&port, 1);
    }

    #[test]
    #[cfg(unix)]
    #[serial]
    fn spawn_with_stderr_and_working_dir() {
        let (port, capture) = test_port();
        let mut req = spawn_term(11, "/bin/sh", &["-c", "pwd; echo err >&2"]);
        let dir = std::env::temp_dir().canonicalize().unwrap();
        let Term::Map(m) = &mut req else {
            unreachable!()
        };
        m.map
            .insert(atom("dir"), binary_term(dir.to_str().unwrap().as_bytes()));
        handle_command(&req, &port).expect("spawn");
        let events = capture.wait_for_exit(11);
        assert_eq!(output(&events, "stderr", 11), b"err\n");
        let pwd = String::from_utf8(output(&events, "stdout", 11)).unwrap();
        assert_eq!(
            Path::new(pwd.trim()).canonicalize().unwrap(),
            dir,
            "child ran in `dir`"
        );
    }

    #[test]
    fn write_stdin_to_nonexistent_child_returns_error() {
        let (port, _) = test_port();
        let req = Map::from([
            (atom("child_id"), int_term(99)),
            (atom("data"), binary_term(b"hello\n")),
        ]);
        assert!(handle_write_stdin(&req, &port).is_err());
    }

    #[test]
    fn kill_nonexistent_child_returns_error() {
        let (port, _) = test_port();
        let req = Map::from([(atom("child_id"), int_term(999))]);
        assert!(handle_kill(&req, &port).is_err());
    }

    #[test]
    #[cfg(unix)]
    #[serial]
    fn spawn_duplicate_child_id_is_rejected() {
        let (port, capture) = test_port();
        handle_command(&spawn_term(20, "/bin/sleep", &["60"]), &port)
            .expect("first spawn must succeed");
        let err = handle_command(&spawn_term(20, "/usr/bin/env", &["true"]), &port)
            .expect_err("duplicate child_id must be rejected");
        assert!(err.contains("already in use"), "{err}");
        assert_eq!(
            failed_spawn_child_id(&spawn_term(20, "x", &[]), &port.children),
            None,
            "no exit event for the live child"
        );

        handle_kill(&Map::from([(atom("child_id"), int_term(20))]), &port)
            .expect("kill must succeed");
        capture.wait_for_exit(20);
        wait_until_unregistered(&port, 20);
    }

    // ── Grandchild holding the pipes (BT-5195 item 1) ───────────

    /// Before BT-5195 the reaper joined the readers before sending `exit`, so
    /// a grandchild holding stdout meant `exit` never came, and the entry was
    /// already gone so the grandchild could not be killed.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn exit_is_sent_while_a_grandchild_holds_the_pipes() {
        let (mut port, capture) = test_port();
        port.drain = Duration::from_millis(100);
        // The shell prints its grandchild's pid and exits; `sleep` keeps the
        // shell's stdout and stderr open.
        handle_command(
            &spawn_term(50, "/bin/sh", &["-c", "sleep 300 & echo $!"]),
            &port,
        )
        .expect("spawn");
        let events = capture.wait_for_exit(50);
        assert_eq!(exit_code_of(&events, 50), int_term(0));
        let grandchild: libc::pid_t = String::from_utf8(output(&events, "stdout", 50))
            .unwrap()
            .trim()
            .parse()
            .expect("grandchild pid");
        assert!(process_running(grandchild));

        // Still registered, so the grandchild's group is still killable.
        assert!(is_registered(&port, 50));
        handle_kill(&Map::from([(atom("child_id"), int_term(50))]), &port)
            .expect("kill after exit");
        wait_until_unregistered(&port, 50);
        let deadline = Instant::now() + HANG_GUARD;
        while process_running(grandchild) {
            assert!(Instant::now() < deadline, "grandchild survived kill");
            thread::sleep(Duration::from_millis(10)); // sleep: poll for the grandchild to die
        }
        assert!(
            is_event(capture.events().last().unwrap(), "exit", 50),
            "nothing follows exit"
        );
    }

    /// Shutdown still signals a group whose leader has exited.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn kill_all_children_reaches_a_lingering_grandchild() {
        let (mut port, capture) = test_port();
        port.drain = Duration::ZERO;
        handle_command(&spawn_term(51, "/bin/sh", &["-c", "sleep 300 &"]), &port).expect("spawn");
        capture.wait_for_exit(51);
        assert!(is_registered(&port, 51));
        kill_all_children_within(&port.children, HANG_GUARD, thread::sleep);
        assert!(port.children.lock().unwrap().is_empty());
    }

    /// An id whose child has been reported as exited can be reused; the old
    /// group is killed and its late output never reaches the new child.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn an_exited_childs_id_can_be_reused() {
        let (mut port, capture) = test_port();
        port.drain = Duration::ZERO;
        handle_command(&spawn_term(52, "/bin/sh", &["-c", "sleep 300 &"]), &port)
            .expect("first spawn");
        capture.wait_for_exit(52);
        port.drain = DRAIN_GRACE;
        handle_command(&spawn_term(52, "/bin/sh", &["-c", "echo second"]), &port)
            .expect("reuse after exit");
        let deadline = Instant::now() + HANG_GUARD;
        loop {
            let events = capture.events();
            let exits = events.iter().filter(|e| is_event(e, "exit", 52)).count();
            if exits == 2 {
                assert_eq!(output(&events, "stdout", 52), b"second\n");
                break;
            }
            assert!(Instant::now() < deadline, "second exit missing: {events:?}");
            thread::sleep(Duration::from_millis(10)); // sleep: poll the capture
        }
        wait_until_unregistered(&port, 52);
    }

    // ── Stdin off the command thread (BT-5195 item 2) ───────────

    /// Before BT-5195 the first write past the pipe buffer blocked the command
    /// thread for ever, and with it `kill` and every other child.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn a_child_that_never_reads_cannot_block_the_command_thread() {
        let (port, capture) = test_port();
        handle_command(&spawn_term(60, "/bin/sleep", &["300"]), &port).expect("spawn");

        let chunk = vec![b'x'; 1 << 20]; // far beyond any pipe buffer
        let writer_port = port.clone();
        let refused = must_return("write_stdin", move || {
            (0..(STDIN_QUEUE_BYTES >> 20) + 3)
                .map(|_| handle_command(&write_stdin_term(60, &chunk), &writer_port))
                .find_map(Result::err)
        });
        let err = refused.expect("a full queue refuses the write");
        assert!(err.contains("stdin queue full"), "{err}");

        let kill_port = port.clone();
        must_return("kill", move || {
            handle_command(&command("kill", 60, vec![]), &kill_port)
        })
        .expect("kill");
        let events = capture.wait_for_exit(60);
        assert_eq!(exit_code_of(&events, 60), int_term(128 + libc::SIGTERM));
    }

    /// A writer that blocks each write until the test releases it.
    struct GatedWriter(Receiver<()>);

    impl Write for GatedWriter {
        fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
            self.0.recv().map_err(|_| io::Error::other("gate closed"))?;
            Ok(buf.len())
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    /// Once a write is dropped, later writes are refused even after the
    /// child has caught up, so the child never reads `A C` without `B`.
    #[test]
    fn a_dropped_write_breaks_the_stdin_stream_for_good() {
        let (release, gate) = mpsc::channel();
        let (port, _capture) = test_port();
        let events = Arc::new(EventGate::default());
        let queue = spawn_stdin_writer(1, GatedWriter(gate), &port.writer, &events);
        queue
            .push(1, vec![b'A'; STDIN_QUEUE_BYTES])
            .expect("A fits");
        let err = queue.push(1, b"B".to_vec()).expect_err("B overflows");
        assert!(err.contains("queue full"), "{err}");
        // The child catches up: A is written and nothing is pending.
        release.send(()).unwrap();
        let deadline = Instant::now() + HANG_GUARD;
        while events.stdin_state().pending > 0 {
            assert!(Instant::now() < deadline, "A never written");
            thread::sleep(Duration::from_millis(1)); // sleep: poll for the writer thread
        }
        let err = queue
            .push(1, b"C".to_vec())
            .expect_err("C must not follow a dropped B");
        assert!(err.contains("dropped earlier"), "{err}");
    }

    /// BT-5804: a reader blocked forwarding output (BEAM backpressure on the
    /// port's stdout) must not stall the command thread. A `spawn` of the
    /// same id, and the check behind a failed spawn, read the gate while
    /// holding the children lock; they answer at once instead of waiting
    /// for the blocked write.
    #[test]
    #[cfg(unix)]
    fn a_reader_blocked_by_backpressure_does_not_stall_a_spawn_of_its_id() {
        let (release, pipe) = mpsc::channel();
        let port = Port::new(Arc::new(Mutex::new(Box::new(GatedWriter(pipe)))));
        let gate = Arc::new(EventGate::default());
        port.children.lock().unwrap().insert(
            52,
            ChildEntry {
                stdin: None,
                gate: Arc::clone(&gate),
                pgid: 1,
            },
        );
        let (blocked_tx, blocked_rx) = mpsc::channel();
        let reader = {
            let (gate, writer) = (Arc::clone(&gate), Arc::clone(&port.writer));
            thread::spawn(move || {
                gate.send(
                    &writer,
                    &Term::from(eetf::Tuple::from(vec![atom("blocked"), int_term(52)])),
                );
                blocked_tx.send(()).unwrap();
            })
        };
        // The reader is inside `send` once the writer lock is taken and its
        // write waits for `release`.
        let deadline = Instant::now() + HANG_GUARD;
        while port.writer.try_lock().is_ok() {
            assert!(
                Instant::now() < deadline,
                "the reader never started its send"
            );
            thread::sleep(Duration::from_millis(1)); // sleep: poll for the reader thread
        }
        let claim_port = port.clone();
        let claimed = must_return("spawn of a blocked reader's id", move || {
            claim_child_id(52, &claim_port)
        });
        assert_eq!(claimed, Err("child_id 52 already in use".to_string()));
        let check_port = port.clone();
        let synthetic_exit = must_return("failed spawn check", move || {
            failed_spawn_child_id(&spawn_term(52, "x", &[]), &check_port.children)
        });
        assert_eq!(synthetic_exit, None, "child 52 is still live");
        assert!(
            blocked_rx.try_recv().is_err(),
            "the reader was released early"
        );
        // Let every write of the packet through.
        drop(release);
        must_return("the released reader", move || reader.join().unwrap());
        // Never signal pgid 1.
        port.children.lock().unwrap().clear();
    }

    /// A pipe whose reader has gone: every write fails.
    struct BrokenPipe;

    impl Write for BrokenPipe {
        fn write(&mut self, _buf: &[u8]) -> io::Result<usize> {
            Err(io::ErrorKind::BrokenPipe.into())
        }
        fn flush(&mut self) -> io::Result<()> {
            Ok(())
        }
    }

    /// Event tags in order, for one child.
    fn tags_for(events: &[Term], child_id: i32) -> Vec<&str> {
        events
            .iter()
            .filter(|e| parts(e).1 == &int_term(child_id))
            .map(|e| parts(e).0)
            .collect()
    }

    /// BT-5269: a queued write the writer thread cannot deliver (the child
    /// exited or closed its stdin) is reported, naming the child, after its
    /// `stdin_queued`; later writes are refused. Before, nothing was sent
    /// and the line was lost silently.
    #[test]
    fn a_queued_write_the_child_never_takes_is_reported_as_failed() {
        let (port, capture) = test_port();
        let gate = Arc::new(EventGate::default());
        let queue = spawn_stdin_writer(7, BrokenPipe, &port.writer, &gate);
        queue.push(7, b"lost\n".to_vec()).expect("queued");
        let events = capture.wait_for("stdin_failed", |e| is_event(e, "stdin_failed", 7));
        assert_eq!(tags_for(&events, 7), ["stdin_queued", "stdin_failed"]);
        let failed = events
            .iter()
            .find(|e| is_event(e, "stdin_failed", 7))
            .unwrap();
        let reason = term_to_string(payload(failed)).expect("reason is a binary");
        assert!(reason.contains("no longer reads"), "{reason}");
        let err = queue
            .push(7, b"later\n".to_vec())
            .expect_err("no write is queued after stdin_failed");
        assert!(err.contains("no longer reads"), "{err}");
        assert_eq!(tags_for(&capture.events(), 7).len(), 2, "nothing more sent");
    }

    /// BT-5269: each queued write is reported written once it is in the pipe,
    /// always after its own `stdin_queued`.
    #[test]
    fn each_queued_write_is_reported_written_after_its_ack() {
        let (port, capture) = test_port();
        let gate = Arc::new(EventGate::default());
        let pipe = Capture::default();
        let queue = spawn_stdin_writer(8, pipe.clone(), &port.writer, &gate);
        for line in [&b"a\n"[..], b"b\n", b"c\n"] {
            queue.push(8, line.to_vec()).expect("queued");
        }
        let deadline = Instant::now() + HANG_GUARD;
        let tags = loop {
            let events = capture.events();
            let tags: Vec<String> = tags_for(&events, 8)
                .into_iter()
                .map(str::to_string)
                .collect();
            if tags.iter().filter(|t| *t == "stdin_written").count() == 3 {
                break tags;
            }
            assert!(Instant::now() < deadline, "writes never reported: {tags:?}");
            thread::sleep(Duration::from_millis(1)); // sleep: poll for the writer thread
        };
        let (mut queued, mut written) = (0, 0);
        for tag in &tags {
            match tag.as_str() {
                "stdin_queued" => queued += 1,
                "stdin_written" => written += 1,
                other => panic!("unexpected {other}: {tags:?}"),
            }
            assert!(
                written <= queued,
                "a write reported before its ack: {tags:?}"
            );
        }
        assert_eq!(*pipe.0.lock().unwrap(), b"a\nb\nc\n");
    }

    /// BT-5269: `exit` waits for the report on a write still in progress,
    /// so a write the child took just before exiting is reported written
    /// rather than dropped by the closed gate.
    #[test]
    fn exit_waits_for_the_report_on_a_write_in_progress() {
        let (release, pipe) = mpsc::channel();
        let (port, capture) = test_port();
        let gate = Arc::new(EventGate::default());
        let queue = spawn_stdin_writer(5, GatedWriter(pipe), &port.writer, &gate);
        queue.push(5, b"last\n".to_vec()).expect("queued");
        let reaper = {
            let (gate, writer) = (Arc::clone(&gate), Arc::clone(&port.writer));
            thread::spawn(move || {
                gate.await_stdin_reports(HANG_GUARD);
                gate.send_exit(&writer, 5, 0);
            })
        };
        // The write completes only now, while the reaper waits (or before it
        // starts to): either way its report comes before `exit`.
        release.send(()).unwrap();
        reaper.join().unwrap();
        assert_eq!(
            tags_for(&capture.events(), 5),
            ["stdin_queued", "stdin_written", "exit"]
        );
    }

    /// A large write reaches a child that reads, and `close_stdin` delivers
    /// EOF after the queued data.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn a_large_stdin_write_reaches_the_child() {
        let (port, capture) = test_port();
        handle_command(&spawn_term(61, "/bin/cat", &[]), &port).expect("spawn");
        let data: Vec<u8> = (0..(4u32 << 20))
            .map(|i| u8::try_from(i % 251).unwrap())
            .collect();
        handle_command(&write_stdin_term(61, &data[..1 << 20]), &port).expect("write 1");
        handle_command(&write_stdin_term(61, &data[1 << 20..]), &port).expect("write 2");
        handle_command(&command("close_stdin", 61, vec![]), &port).expect("close");
        let events = capture.wait_for_exit(61);
        assert_eq!(exit_code_of(&events, 61), int_term(0));
        assert!(
            output(&events, "stdout", 61) == data,
            "cat echoed every byte"
        );
        let err = handle_command(&write_stdin_term(61, b"late"), &port);
        assert!(err.is_err(), "write after close/exit is refused");
    }

    #[test]
    #[cfg(unix)]
    #[serial]
    fn write_to_a_child_that_closed_stdin_is_refused() {
        let (port, capture) = test_port();
        // `exec 0<&-` closes stdin; the child then waits to be killed.
        handle_command(
            &spawn_term(
                62,
                "/bin/sh",
                &["-c", "exec 0<&-; echo closed; exec sleep 300"],
            ),
            &port,
        )
        .expect("spawn");
        capture.wait_for("stdout", |e| is_event(e, "stdout", 62));
        // BT-5269: the first write is acknowledged as queued, then reported
        // failed by the writer thread (EPIPE), naming the child.
        handle_command(&write_stdin_term(62, b"x"), &port).expect("queued");
        capture.wait_for("stdin_failed", |e| is_event(e, "stdin_failed", 62));
        let deadline = Instant::now() + HANG_GUARD;
        let err = loop {
            // The writer thread has stopped: the next write is refused here.
            if let Err(e) = handle_command(&write_stdin_term(62, b"x"), &port) {
                break e;
            }
            assert!(Instant::now() < deadline, "writes never refused");
            thread::sleep(Duration::from_millis(10)); // sleep: let the writer thread see EPIPE
        };
        assert!(err.contains("no longer reads"), "{err}");
        handle_command(&command("kill", 62, vec![]), &port).expect("kill");
        capture.wait_for_exit(62);
    }

    // ── Port death (BT-5195 item 4) ─────────────────────────────

    /// Linux: the child gets SIGKILL when the thread that spawned it (the
    /// port's command thread) dies, even if nothing else runs.
    #[test]
    #[cfg(target_os = "linux")]
    #[serial]
    fn linux_child_dies_with_the_spawning_thread() {
        let (port, capture) = test_port();
        let spawn_port = port.clone();
        thread::spawn(move || handle_command(&spawn_term(70, "/bin/sleep", &["300"]), &spawn_port))
            .join()
            .unwrap()
            .expect("spawn");
        let events = capture.wait_for_exit(70);
        assert_eq!(exit_code_of(&events, 70), int_term(128 + libc::SIGKILL));
    }

    // ── Shutdown / kill behaviour (BT-5028) ─────────────────────

    #[test]
    #[cfg(unix)]
    fn kill_all_children_with_no_children_does_not_wait() {
        // An hour-long grace would hang the test (not just slow it) if the
        // empty case waited, so no wall-clock assertion is needed.
        let (port, _) = test_port();
        kill_all_children_within(&port.children, Duration::from_hours(1), |_| {
            panic!("an empty child map must not wait");
        });
    }

    /// Once the child is reaped and its group has emptied, the group number
    /// is never signalled again, even before `exit` is sent (the drain).
    #[test]
    #[cfg(unix)]
    #[serial]
    fn a_reaped_childs_empty_group_is_not_signalled() {
        use std::os::unix::process::CommandExt;
        let mut child = Command::new("true").process_group(0).spawn().unwrap();
        let pgid = libc::pid_t::try_from(child.id()).unwrap();
        child.wait().unwrap();
        let entry = ChildEntry {
            stdin: None,
            gate: Arc::default(),
            pgid,
        };
        assert_eq!(
            entry.signallable_pgid(),
            Some(pgid),
            "not reaped yet: still ours"
        );
        entry.gate.mark_reaped();
        assert!(!entry.gate.exit_sent());
        assert_eq!(entry.signallable_pgid(), None, "reaped and empty");
    }

    /// A spawn that gets a recycled group number forgets the reaped entry
    /// that held it, which is then never signalled, although "its" group
    /// (now the new child's) exists.
    #[test]
    #[cfg(unix)]
    #[serial]
    fn a_recycled_group_number_is_not_signalled_through_the_old_entry() {
        use std::os::unix::process::CommandExt;
        let (port, _) = test_port();
        // Stands in for the new child that was given the recycled number.
        let mut live = Command::new("sleep")
            .arg("300")
            .process_group(0)
            .spawn()
            .unwrap();
        let pgid = libc::pid_t::try_from(live.id()).unwrap();
        let entry = |reaped: bool, pgid: libc::pid_t| {
            let e = ChildEntry {
                stdin: None,
                gate: Arc::default(),
                pgid,
            };
            if reaped {
                e.gate.mark_reaped();
            }
            e
        };
        let mut map = HashMap::new();
        map.insert(1, entry(true, pgid)); // stale: reaped, number recycled
        map.insert(2, entry(false, pgid)); // reaper not done yet: stale all the same
        map.insert(3, entry(true, pgid + 1)); // a different group
        assert_eq!(map[&1].signallable_pgid(), Some(pgid), "group exists");
        forget_recycled(&map, pgid, &port);
        assert_eq!(map[&1].signallable_pgid(), None, "retired: not ours");
        assert!(map[&1].gate.forgotten.load(Ordering::Acquire));
        assert!(map[&2].gate.forgotten.load(Ordering::Acquire));
        assert!(!map[&3].gate.forgotten.load(Ordering::Acquire));
        live.kill().unwrap();
        live.wait().unwrap();
    }

    #[test]
    #[cfg(unix)]
    fn failed_spawn_of_live_child_id_emits_no_exit_event() {
        let (port, _) = test_port();
        port.children.lock().unwrap().insert(
            7,
            ChildEntry {
                stdin: None,
                gate: Arc::default(),
                pgid: 1,
            },
        );
        let spawn = |id: i32| spawn_term(id, "x", &[]);
        // An entry whose `exit` was sent (a grandchild still holds its
        // group) no longer counts as live: a failed spawn of its id gets
        // `exit -1` like any other.
        port.children.lock().unwrap().insert(
            9,
            ChildEntry {
                stdin: None,
                gate: Arc::new(EventGate {
                    exit_sent: AtomicBool::new(true),
                    reaped: AtomicBool::new(true),
                    forgotten: AtomicBool::new(false),
                    ..EventGate::default()
                }),
                pgid: 1,
            },
        );
        assert_eq!(failed_spawn_child_id(&spawn(7), &port.children), None);
        assert_eq!(failed_spawn_child_id(&spawn(8), &port.children), Some(8));
        assert_eq!(failed_spawn_child_id(&spawn(9), &port.children), Some(9));
        assert_eq!(
            failed_spawn_child_id(&command("kill", 8, vec![]), &port.children),
            None
        );
        // Never signal pgid 1.
        port.children.lock().unwrap().clear();
    }

    #[test]
    #[cfg(unix)]
    #[serial]
    fn kill_of_term_ignoring_child_returns_without_blocking_the_loop() {
        let (port, capture) = test_port();
        handle_command(
            &spawn_term(
                30,
                "/bin/sh",
                &["-c", "trap '' TERM; echo ready; while :; do sleep 1; done"],
            ),
            &port,
        )
        .expect("spawn must succeed");
        capture.wait_for("ready", |e| is_event(e, "stdout", 30));
        let pgid = port
            .children
            .lock()
            .unwrap()
            .get(&30)
            .expect("registered")
            .pgid;

        // Test threads are named; the escalation helper is not. Waiting on the
        // command thread (the old behaviour) therefore panics here.
        let kill = Map::from([(atom("child_id"), int_term(30))]);
        handle_kill_with(&kill, &port, Duration::from_hours(1), |d| {
            assert!(
                thread::current().name().is_none(),
                "handle_kill must not wait on the command thread"
            );
            thread::sleep(d);
        })
        .expect("kill must succeed");
        assert!(is_registered(&port, 30));

        // Cleanup: SIGKILL the group ourselves; the reaper then drains the map,
        // which also ends the helper thread's poll loop.
        // SAFETY: SIGKILL to the process group of a child we spawned.
        unsafe { libc::kill(-pgid, libc::SIGKILL) };
        capture.wait_for_exit(30);
        wait_until_unregistered(&port, 30);
    }

    // ── Windows ─────────────────────────────────────────────────

    #[test]
    #[cfg(windows)]
    #[serial]
    fn spawn_cmd_reports_output_and_exit_on_windows() {
        let (port, capture) = test_port();
        handle_command(&spawn_term(1, "cmd", &["/c", "echo hi&& exit 3"]), &port)
            .expect("spawn cmd");
        let events = capture.wait_for_exit(1);
        assert_eq!(exit_code_of(&events, 1), int_term(3));
        let stdout = String::from_utf8_lossy(&output(&events, "stdout", 1)).into_owned();
        assert!(stdout.contains("hi"), "{stdout:?}");
        wait_until_unregistered(&port, 1);
    }

    /// `kill` terminates the job, and with it a grandchild holding the pipes.
    #[test]
    #[cfg(windows)]
    #[serial]
    fn kill_terminates_the_job_on_windows() {
        let (mut port, capture) = test_port();
        port.drain = Duration::from_millis(100);
        handle_command(
            &spawn_term(2, "cmd", &["/c", "ping -n 300 127.0.0.1"]),
            &port,
        )
        .expect("spawn");
        handle_command(&command("kill", 2, vec![]), &port).expect("kill");
        let events = capture.wait_for_exit(2);
        assert_eq!(exit_code_of(&events, 2), int_term(1));
        wait_until_unregistered(&port, 2);
    }

    #[test]
    #[cfg(windows)]
    #[serial]
    fn a_child_that_never_reads_cannot_block_the_command_thread_on_windows() {
        let (port, capture) = test_port();
        handle_command(
            &spawn_term(3, "cmd", &["/c", "ping -n 300 127.0.0.1 >nul"]),
            &port,
        )
        .expect("spawn");
        let chunk = vec![b'x'; 1 << 20];
        let writer_port = port.clone();
        let refused = must_return("write_stdin", move || {
            (0..(STDIN_QUEUE_BYTES >> 20) + 3)
                .map(|_| handle_command(&write_stdin_term(3, &chunk), &writer_port))
                .find_map(Result::err)
        });
        assert!(refused.is_some(), "a full queue refuses the write");
        let kill_port = port.clone();
        must_return("kill", move || {
            handle_command(&command("kill", 3, vec![]), &kill_port)
        })
        .expect("kill");
        capture.wait_for_exit(3);
    }
}
