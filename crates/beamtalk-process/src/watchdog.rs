// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Unix watchdog: `beamtalk-exec --watchdog`, a process that ends the children of
//! another one when that one dies, however it dies.
//!
//! **DDD Context:** Shared Infrastructure
//!
//! Two binaries use it: `beamtalk-exec` for its children's process groups (below),
//! and `beamtalk` for the build tools it runs ([`tether`](crate::tether)), each with
//! everything it started. Those stay in the terminal's foreground group, where git
//! can ask for a password, so they are named by pid: `*<pid>` when one starts and
//! `/<pid>` when it is done. They are killed outright: a build tool that got time to
//! end could still write.
//!
//! In `beamtalk-exec` each child runs in its own session (`setsid`), so it is not in the port's
//! process group and nothing kills it when the port dies abnormally (BT-5195).
//! A SIGTERM handler covers a polite stop and `PR_SET_PDEATHSIG` covers the
//! direct child on Linux, but neither covers SIGKILL of the port on macOS,
//! nor grandchildren anywhere. So the port re-executes itself as
//! `beamtalk-exec --watchdog` (on its first `spawn`, so a port that never
//! spawns costs no extra process), keeping the write end of the watchdog's
//! stdin.
//! The port writes `+<pgid>` when it starts a child's group and `-<pgid>` when
//! the group is done. When the port dies, however it dies, the OS closes that
//! pipe; the watchdog reads EOF, SIGTERMs every group still registered, waits
//! the grace period, SIGKILLs any survivor and exits.
//!
//! The watchdog ignores SIGINT, SIGTERM, SIGHUP and SIGPIPE: a Ctrl+C or
//! hangup aimed at the BEAM's process group must not kill it before the port.

use std::collections::BTreeSet;
use std::io::{self, BufRead, Write};
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::Mutex;
use std::time::Duration;

use crate::descendants::kill_tree;
use crate::escalate::{Outcome, terminate_and_wait};
use tracing::warn;

/// Poll interval while waiting for the groups to go.
const POLL: Duration = Duration::from_millis(50);

/// A process's handle on its watchdog.
#[derive(Debug)]
pub struct Watchdog {
    pipe: Mutex<ChildStdin>,
    /// Held so the handle is not dropped; the watchdog outlives its owner by
    /// design and is reaped by whoever inherits it.
    _process: Child,
}

impl Watchdog {
    /// Start `exe --watchdog` with a pipe on its stdin.
    ///
    /// # Errors
    ///
    /// `exe` can't be started.
    pub fn start(exe: &std::path::Path) -> io::Result<Self> {
        let mut process = Command::new(exe)
            .arg("--watchdog")
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()?;
        let pipe = process
            .stdin
            .take()
            .ok_or_else(|| io::Error::other("watchdog stdin not captured"))?;
        Ok(Self {
            pipe: Mutex::new(pipe),
            _process: process,
        })
    }

    /// Tell the watchdog that `pgid` is a live child group.
    pub fn register(&self, pgid: libc::pid_t) {
        self.send(&format!("+{pgid}\n"));
    }

    /// Tell the watchdog that `pgid` is done and must not be signalled.
    pub fn unregister(&self, pgid: libc::pid_t) {
        self.send(&format!("-{pgid}\n"));
    }

    /// Tell the watchdog that `pid` runs, to be killed with all its descendants.
    pub fn register_tree(&self, pid: u32) {
        self.send(&format!("*{pid}\n"));
    }

    /// Tell the watchdog that `pid` is done and must not be signalled.
    pub fn unregister_tree(&self, pid: u32) {
        self.send(&format!("/{pid}\n"));
    }

    fn send(&self, line: &str) {
        if let Ok(mut pipe) = self.pipe.lock()
            && let Err(e) = pipe.write_all(line.as_bytes())
        {
            warn!("watchdog write failed: {e}");
        }
    }
}

/// Run `--watchdog` mode on the process's stdin, then exit.
pub fn run(grace: Duration) -> ! {
    for sig in [libc::SIGINT, libc::SIGTERM, libc::SIGHUP, libc::SIGPIPE] {
        // SAFETY: signal(2) with SIG_IGN installs no handler code.
        unsafe { libc::signal(sig, libc::SIG_IGN) };
    }
    watch(io::stdin().lock(), grace, std::thread::sleep);
    std::process::exit(0);
}

/// Track the lines from `input`; at EOF (or a read error), stop every tree and
/// group still registered.
fn watch(input: impl BufRead, grace: Duration, sleep: impl FnMut(Duration)) {
    let mut groups = BTreeSet::new();
    let mut trees = BTreeSet::new();
    for line in input.lines() {
        let Ok(line) = line else { break };
        let Some((op, id)) = line.split_at_checked(1) else {
            continue;
        };
        // An id <= 1 would signal init or every process we may signal.
        let Some(id) = id.parse::<libc::pid_t>().ok().filter(|&p| p > 1) else {
            continue;
        };
        match op {
            "+" => {
                groups.insert(id);
            }
            "-" => {
                groups.remove(&id);
            }
            "*" => {
                trees.insert(id);
            }
            "/" => {
                trees.remove(&id);
            }
            _ => {}
        }
    }
    for pid in trees {
        kill_tree(pid.unsigned_abs());
    }
    stop_groups(&groups, grace, sleep);
}

/// SIGTERM every group, wait up to `grace` for all of them to go, then
/// SIGKILL the survivors.
fn stop_groups(groups: &BTreeSet<libc::pid_t>, grace: Duration, sleep: impl FnMut(Duration)) {
    if groups.is_empty() {
        return;
    }
    let outcome = terminate_and_wait(
        grace,
        POLL,
        sleep,
        || signal_groups(groups, libc::SIGTERM),
        || groups.iter().all(|&pgid| !group_exists(pgid)),
    );
    if outcome == Outcome::GraceExpired {
        signal_groups(groups, libc::SIGKILL);
    }
}

fn signal_groups(groups: &BTreeSet<libc::pid_t>, sig: libc::c_int) {
    for &pgid in groups {
        // SAFETY: kill(2) to a process group; pgid > 1 is checked on input.
        unsafe { libc::kill(-pgid, sig) };
    }
}

/// Whether any process is still in process group `pgid`.
#[must_use]
pub fn group_exists(pgid: libc::pid_t) -> bool {
    // SAFETY: kill(2) with signal 0 only checks for existence.
    let rc = unsafe { libc::kill(-pgid, 0) };
    rc == 0 || io::Error::last_os_error().raw_os_error() != Some(libc::ESRCH)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::os::unix::process::{CommandExt, ExitStatusExt};

    /// `sleep 300` in its own session, as the port starts children.
    fn session_leader() -> Child {
        let mut cmd = Command::new("sleep");
        cmd.arg("300");
        cmd.process_group(0);
        cmd.spawn().expect("spawn sleep")
    }

    #[test]
    fn eof_terminates_registered_groups() {
        let mut child = session_leader();
        let pgid = libc::pid_t::try_from(child.id()).unwrap();
        let input = format!("+{pgid}\n");
        watch(input.as_bytes(), Duration::from_hours(1), |d| {
            // The child is ours, so it only goes once reaped: reap it here.
            if matches!(child.try_wait(), Ok(Some(_))) {
                return;
            }
            std::thread::sleep(d);
        });
        let status = child.wait().expect("wait");
        assert_eq!(status.signal(), Some(libc::SIGTERM));
    }

    #[test]
    fn unregistered_groups_are_left_alone() {
        let mut child = session_leader();
        let pgid = libc::pid_t::try_from(child.id()).unwrap();
        let input = format!("+{pgid}\n-{pgid}\n+1\n+0\n+-5\nnonsense\n");
        watch(input.as_bytes(), Duration::from_hours(1), |_| {
            panic!("nothing registered, so nothing to wait for");
        });
        assert!(child.try_wait().expect("try_wait").is_none());
        child.kill().expect("kill");
        child.wait().expect("wait");
    }

    #[test]
    fn eof_kills_a_registered_tree_with_its_descendants() {
        let mut child = Command::new("sh")
            .args(["-c", "sleep 300 & echo ready; wait"])
            .stdout(Stdio::piped())
            .spawn()
            .expect("spawn");
        let mut ready = String::new();
        io::BufReader::new(child.stdout.take().unwrap())
            .read_line(&mut ready)
            .expect("read ready");
        let tree = crate::descendants::process_tree(child.id());
        assert_eq!(tree.len(), 2, "sh and its sleep: {tree:?}");
        let gone = |pid: u32| {
            // SAFETY: signal 0 only checks for existence.
            unsafe { libc::kill(libc::pid_t::try_from(pid).unwrap(), 0) != 0 }
        };

        let input = format!("*{}\n", child.id());
        watch(input.as_bytes(), Duration::ZERO, |_| {});

        assert_eq!(child.wait().expect("wait").signal(), Some(libc::SIGKILL));
        let is_zombie = |pid: u32| {
            let out = Command::new("ps")
                .args(["-o", "stat=", "-p", &pid.to_string()])
                .output()
                .expect("run ps");
            out.stdout.trim_ascii_start().starts_with(b"Z")
        };
        for pid in tree {
            // The `sleep` is init's to reap; nothing more runs in a zombie.
            let deadline = std::time::Instant::now() + Duration::from_secs(10);
            while !gone(pid) && !is_zombie(pid) {
                assert!(std::time::Instant::now() < deadline, "{pid} survived");
                std::thread::yield_now();
            }
        }
    }

    #[test]
    fn a_tree_that_is_done_is_left_alone() {
        let mut child = session_leader();
        let input = format!("*{0}\n/{0}\n*1\n\n", child.id());
        watch(input.as_bytes(), Duration::ZERO, |_| {});
        assert!(child.try_wait().expect("try_wait").is_none());
        child.kill().expect("kill");
        child.wait().expect("wait");
    }

    #[test]
    fn survivors_of_the_grace_period_are_killed() {
        let mut cmd = Command::new("sh");
        // `trap '' TERM` ignores SIGTERM; `exec sleep` keeps that disposition.
        cmd.args(["-c", "trap '' TERM; echo ready; exec sleep 300"]);
        cmd.stdout(Stdio::piped());
        cmd.process_group(0);
        let mut child = cmd.spawn().expect("spawn");
        let mut ready = String::new();
        io::BufReader::new(child.stdout.take().unwrap())
            .read_line(&mut ready)
            .expect("read ready");
        let pgid = libc::pid_t::try_from(child.id()).unwrap();
        watch(format!("+{pgid}\n").as_bytes(), Duration::ZERO, |_| {});
        let status = child.wait().expect("wait");
        assert_eq!(status.signal(), Some(libc::SIGKILL));
    }
}
