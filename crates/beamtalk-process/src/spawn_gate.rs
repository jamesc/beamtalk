// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A process-wide gate on starting child processes (BT-5629).
//!
//! [`descendants::kill_and_reap`](crate::descendants::kill_and_reap) walks the
//! process tree and kills it, but a thread that was between two child
//! processes (the LSP's `erl` probes run one after another on blocking
//! threads) can start its next one just after the last walk, and nothing
//! sees it. Under load that gap is as long as the walk's settle time, so a
//! BEAM outlived the server.
//!
//! The fix is to stop new children, not to out-wait the threads: spawn sites
//! that can run while a binary shuts down start their child through
//! [`spawn`] / [`output`] (or hold an [`enter`] permit across the spawn
//! call). `kill_and_reap` calls [`close`] first. `close` waits for every
//! spawn in flight, and from then on every spawn fails, so the walk that
//! follows sees the whole tree and nothing can add to it.

use std::io;
use std::process::{Child, Command, Output, Stdio};
use std::sync::RwLock;

/// A gate that is open until [`SpawnGate::close`]. The process-wide one is
/// behind [`enter`] and [`close`]; the type is public so tests can use their
/// own.
#[derive(Debug, Default)]
pub struct SpawnGate {
    closed: RwLock<bool>,
}

/// Held across a spawn call; while any permit is alive, [`SpawnGate::close`]
/// waits.
#[derive(Debug)]
pub struct SpawnPermit<'a>(
    #[allow(dead_code, reason = "held for its Drop")] std::sync::RwLockReadGuard<'a, bool>,
);

impl SpawnGate {
    /// An open gate.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            closed: RwLock::new(false),
        }
    }

    /// Permission to start one child, or an error once the gate is closed.
    ///
    /// # Errors
    ///
    /// The gate is closed: the process is shutting down.
    pub fn enter(&self) -> io::Result<SpawnPermit<'_>> {
        let guard = self
            .closed
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if *guard {
            return Err(io::Error::other(
                "not starting a process: the server is shutting down",
            ));
        }
        Ok(SpawnPermit(guard))
    }

    /// Close the gate: wait for spawns in flight, then refuse every later
    /// one. Idempotent.
    pub fn close(&self) {
        *self
            .closed
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = true;
    }
}

static GATE: SpawnGate = SpawnGate::new();

/// Permission to start one child through the process-wide gate.
///
/// # Errors
///
/// The gate is closed ([`close`]): the process is shutting down.
pub fn enter() -> io::Result<SpawnPermit<'static>> {
    GATE.enter()
}

/// Close the process-wide gate. Called by
/// [`descendants::kill_and_reap`](crate::descendants::kill_and_reap); there
/// is no way back.
pub fn close() {
    GATE.close();
}

/// `cmd.spawn()` through the process-wide gate.
///
/// # Errors
///
/// The gate is closed, or the spawn itself fails.
pub fn spawn(cmd: &mut Command) -> io::Result<Child> {
    let _permit = enter()?;
    cmd.spawn()
}

/// `cmd.output()` through the process-wide gate. Like `Command::output` it
/// sets stdin to null and stdout/stderr to piped, replacing any the caller
/// set. Only the spawn is gated,
/// the wait for the output is not (a child that is already running is the
/// kill's to deal with).
///
/// # Errors
///
/// The gate is closed (an error whose message says the server is shutting
/// down, so callers that log it can tell shutdown from a broken `erl`), or
/// the spawn or the read fails.
pub fn output(cmd: &mut Command) -> io::Result<Output> {
    let child = spawn(
        cmd.stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped()),
    )?;
    child.wait_with_output()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_open_gate_admits_and_a_closed_one_refuses() {
        let gate = SpawnGate::new();
        drop(gate.enter().expect("open gate admits"));
        gate.close();
        assert!(gate.enter().is_err());
        gate.close();
        assert!(gate.enter().is_err(), "close is idempotent");
    }

    #[test]
    fn close_waits_for_a_spawn_in_flight() {
        let gate = std::sync::Arc::new(SpawnGate::new());
        let permit_gate = std::sync::Arc::clone(&gate);
        let (held_tx, held_rx) = std::sync::mpsc::channel();
        let (release_tx, release_rx) = std::sync::mpsc::channel::<()>();
        let holder = std::thread::spawn(move || {
            let _permit = permit_gate.enter().expect("open");
            held_tx.send(()).expect("signal held");
            release_rx.recv().expect("release");
        });
        held_rx.recv().expect("permit held");
        let closer_gate = std::sync::Arc::clone(&gate);
        let closer = std::thread::spawn(move || closer_gate.close());
        // sleep: give `close` time to block on the permit; if it did not
        // wait, it would have finished by now.
        std::thread::sleep(std::time::Duration::from_millis(100));
        assert!(
            !closer.is_finished(),
            "close returned with a spawn in flight"
        );
        release_tx.send(()).expect("release holder");
        holder.join().expect("holder");
        closer.join().expect("closer");
        assert!(gate.enter().is_err());
    }
}
