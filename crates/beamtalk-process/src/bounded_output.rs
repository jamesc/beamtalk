// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Run a child and collect its output with one deadline for the whole thing
//! (BT-5376).
//!
//! `Command::output()` waits for the child to exit *and* for its stdout and
//! stderr to reach end of output. If the child starts a process that keeps a
//! copy of those pipes (a daemon, a detached node, epmd), the second wait never
//! ends. [`output_within`] bounds both: it waits for the child and its pipes
//! until the deadline, then stops waiting, kills the child and what it started if
//! it is still running, and reports how far it got. Reader threads still blocked on a pipe
//! a descendant holds are left to end when that descendant does.
//!
//! **DDD Context:** Shared Infrastructure

use std::io::{self, Read};
use std::process::{Command, ExitStatus, Stdio};
use std::sync::{Arc, Mutex, mpsc};
use std::time::{Duration, Instant};

/// After the child exits, how long its pipes get to close even when the
/// deadline has passed, so a child that exits right at the deadline is not
/// counted as holding them.
const PIPE_GRACE: Duration = Duration::from_millis(200);

/// What [`output_within`] collected.
#[derive(Debug)]
pub struct BoundedOutput {
    /// The child's exit status, if it exited on its own within the limit.
    /// `None` means it was still running and was killed.
    pub status: Option<ExitStatus>,
    /// Whether stdout and stderr both reached end of output in time. `false`
    /// with `status: Some(_)` means a process the child started still holds
    /// them.
    pub pipes_closed: bool,
    /// Everything read from stdout (all of it when `pipes_closed`).
    pub stdout: Vec<u8>,
    /// Everything read from stderr (all of it when `pipes_closed`).
    pub stderr: Vec<u8>,
}

impl BoundedOutput {
    /// The child exited on its own and its pipes closed: what `output()`
    /// would have returned.
    pub fn is_complete(&self) -> bool {
        self.status.is_some() && self.pipes_closed
    }
}

/// Run `cmd` with stdin closed and stdout/stderr piped, and collect its output
/// for at most `limit`. See the module docs. The child ends with this process
/// ([`tether`](crate::tether)).
///
/// # Errors
///
/// Only if the child cannot be spawned.
pub fn output_within(cmd: &mut Command, limit: Duration) -> io::Result<BoundedOutput> {
    let deadline = Instant::now() + limit;
    cmd.stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let (mut child, tether) = crate::tether::spawn(cmd)?;

    let (eof_tx, eof_rx) = mpsc::channel::<()>();
    let pipes: [Option<Box<dyn Read + Send>>; 2] = [
        child
            .stdout
            .take()
            .map(|p| Box::new(p) as Box<dyn Read + Send>),
        child
            .stderr
            .take()
            .map(|p| Box::new(p) as Box<dyn Read + Send>),
    ];
    let buffers = pipes.map(|pipe| {
        let buf = Arc::new(Mutex::new(Vec::new()));
        if let Some(pipe) = pipe {
            let (sink, eof_tx) = (Arc::clone(&buf), eof_tx.clone());
            std::thread::spawn(move || drain(pipe, &sink, &eof_tx));
        } else {
            let _ = eof_tx.send(());
        }
        buf
    });
    drop(eof_tx);

    let mut open_pipes = 2;
    let mut status = None;
    loop {
        if status.is_none() {
            status = child.try_wait()?;
        }
        while open_pipes > 0 && eof_rx.try_recv().is_ok() {
            open_pipes -= 1;
        }
        if status.is_some() && open_pipes == 0 {
            break;
        }
        let now = Instant::now();
        if now >= deadline {
            if status.is_none() {
                tether.kill(&mut child);
                let _ = child.wait();
            } else {
                // Exited (just) in time: give its pipes a moment to close.
                let grace = now + PIPE_GRACE;
                while open_pipes > 0
                    && eof_rx
                        .recv_timeout(grace.saturating_duration_since(Instant::now()))
                        .is_ok()
                {
                    open_pipes -= 1;
                }
            }
            break;
        }
        // sleep: polling the child's exit and its pipes' end of output.
        std::thread::sleep(Duration::from_millis(10).min(deadline - now));
    }

    let [stdout, stderr] = buffers.map(|b| std::mem::take(&mut *lock(&b)));
    Ok(BoundedOutput {
        status,
        pipes_closed: open_pipes == 0,
        stdout,
        stderr,
    })
}

/// Read `pipe` to end of output into `sink`, then signal `eof`.
fn drain(mut pipe: Box<dyn Read + Send>, sink: &Mutex<Vec<u8>>, eof: &mpsc::Sender<()>) {
    let mut chunk = [0u8; 8192];
    loop {
        match pipe.read(&mut chunk) {
            Ok(0) => break,
            Ok(n) => lock(sink).extend_from_slice(&chunk[..n]),
            Err(e) if e.kind() == io::ErrorKind::Interrupted => {}
            Err(_) => break,
        }
    }
    let _ = eof.send(());
}

fn lock(m: &Mutex<Vec<u8>>) -> std::sync::MutexGuard<'_, Vec<u8>> {
    m.lock().unwrap_or_else(std::sync::PoisonError::into_inner)
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    fn sh(script: &str) -> Command {
        let mut cmd = Command::new("sh");
        cmd.args(["-c", script]);
        cmd
    }

    #[test]
    fn collects_both_streams_of_a_child_that_exits() {
        let out = output_within(&mut sh("echo out; echo err >&2"), Duration::from_secs(10))
            .expect("spawn");
        assert!(out.is_complete());
        assert!(out.status.unwrap().success());
        assert_eq!(out.stdout, b"out\n");
        assert_eq!(out.stderr, b"err\n");
    }

    #[test]
    fn a_descendant_holding_the_pipes_is_reported_not_waited_for() {
        let started = Instant::now();
        let out = output_within(
            &mut sh("echo started; sleep 30 & exit 0"),
            Duration::from_millis(500),
        )
        .expect("spawn");
        assert!(started.elapsed() < Duration::from_secs(5));
        assert!(out.status.unwrap().success());
        assert!(!out.pipes_closed);
        assert!(!out.is_complete());
        assert_eq!(out.stdout, b"started\n");
    }

    #[test]
    fn a_child_still_running_at_the_deadline_is_killed() {
        let started = Instant::now();
        let out = output_within(
            &mut sh("echo partial; exec sleep 30"),
            Duration::from_millis(500),
        )
        .expect("spawn");
        assert!(started.elapsed() < Duration::from_secs(5));
        assert!(out.status.is_none());
        assert_eq!(out.stdout, b"partial\n");
    }

    #[test]
    fn what_a_child_killed_at_the_deadline_started_is_killed_too() {
        let out = output_within(
            &mut sh("sleep 30 & echo $!; wait"),
            Duration::from_millis(500),
        )
        .expect("spawn");
        assert!(out.status.is_none());
        let started: u32 = String::from_utf8(out.stdout)
            .unwrap()
            .trim()
            .parse()
            .unwrap();
        let waited = Instant::now();
        while !crate::descendants::process_tree(started).is_empty() {
            assert!(waited.elapsed() < Duration::from_secs(5), "still running");
            std::thread::yield_now();
        }
    }
}
