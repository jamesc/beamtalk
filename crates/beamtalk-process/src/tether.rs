// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Run a program that ends with this process, however this process ends (BT-7026).
//!
//! A build runs `rebar3`, `erlc` and `git`, which write below `_build/`. When the
//! build is killed, the operating system releases its project build lock; a tool
//! that ran on would write into the next build. A program that reads its stdin can
//! notice that itself (the compile worker does, BT-7019). These don't, so:
//!
//! - Unix: the [`watchdog`](crate::watchdog) kills the program and everything it
//!   started. It is a second process, since a killed one can do nothing any more; it
//!   starts with the first program and serves them all.
//! - Windows: the program runs in a kill-on-close job.
//!
//! An Erlang node goes through [`spawn_node`]: it is shut down rather than killed,
//! and what it started is its own to end. That may be `epmd`, which other nodes use,
//! or a workspace that is meant to run on (BT-7038).
//!
//! **DDD Context:** Shared Infrastructure

use std::io;
use std::process::{Child, Command, ExitStatus, Output, Stdio};

/// Ties a running program to this process. Keep it until the program has ended:
/// dropping it unties the program and leaves what is still running alone. A finished
/// `git` may have left its clean-up running, and a `beamtalk` a workspace.
#[derive(Debug)]
pub struct Tether {
    #[cfg(unix)]
    pid: u32,
    #[cfg(windows)]
    job: Option<crate::winjob::JobHandle>,
}

/// Start `cmd` tied to this process.
///
/// Without a `beamtalk-exec` beside this binary (a unit test) the program is not
/// tied, only logged: it is needed to build, the tie is not.
///
/// # Errors
///
/// `cmd` can't be started.
#[cfg(not(windows))]
pub fn spawn(cmd: &mut Command) -> io::Result<(Child, Tether)> {
    spawn_with(cmd, crate::watchdog::Watchdog::register_tree)
}

/// Start the Erlang node `cmd` tied to this process. When this process is gone, the
/// node is shut down (Unix, by SIGTERM; killed if that takes too long) or killed
/// (Windows). See the module docs for what it started.
///
/// # Errors
///
/// As [`spawn`].
#[cfg(not(windows))]
pub fn spawn_node(cmd: &mut Command) -> io::Result<(Child, Tether)> {
    spawn_with(cmd, crate::watchdog::Watchdog::register_node)
}

#[cfg(not(windows))]
fn spawn_with(
    cmd: &mut Command,
    register: fn(&crate::watchdog::Watchdog, u32),
) -> io::Result<(Child, Tether)> {
    // Before the program, so that it never runs without one.
    let watchdog = watchdog();
    let child = crate::spawn_gate::spawn(cmd)?;
    let pid = child.id();
    if let Some(watchdog) = watchdog {
        register(watchdog, pid);
    }
    Ok((child, Tether { pid }))
}

/// Start `cmd` tied to this process. It must not set creation flags of its own.
///
/// # Errors
///
/// `cmd` can't be started, or not in a job.
#[cfg(windows)]
pub fn spawn(cmd: &mut Command) -> io::Result<(Child, Tether)> {
    spawn_with(cmd, crate::winjob::spawn_in_job)
}

/// Start the Erlang node `cmd` tied to this process, but nothing that it starts. It
/// must not set creation flags of its own.
///
/// # Errors
///
/// As [`spawn`].
#[cfg(windows)]
pub fn spawn_node(cmd: &mut Command) -> io::Result<(Child, Tether)> {
    spawn_with(cmd, crate::winjob::spawn_alone_in_job)
}

#[cfg(windows)]
fn spawn_with(
    cmd: &mut Command,
    in_job: fn(&mut Command) -> io::Result<(Child, crate::winjob::JobHandle)>,
) -> io::Result<(Child, Tether)> {
    use std::os::windows::process::CommandExt;
    let _permit = crate::spawn_gate::enter()?;
    cmd.creation_flags(crate::winjob::CREATE_SUSPENDED);
    let (child, job) = in_job(cmd)?;
    Ok((child, Tether { job: Some(job) }))
}

impl Tether {
    /// Kill `child`, the program of this tether, and what it started: all that would
    /// end with this process.
    pub fn kill(&self, child: &mut Child) {
        #[cfg(unix)]
        crate::descendants::kill_tree(self.pid);
        #[cfg(windows)]
        if let Some(Err(error)) = self.job.as_ref().map(|job| job.terminate(1)) {
            tracing::warn!(%error, "what the program started was not killed");
        }
        // Without a process table or a job, at least the program itself.
        let _ = child.kill();
    }
}

#[cfg(not(windows))]
impl Drop for Tether {
    fn drop(&mut self) {
        if let Some(watchdog) = watchdog() {
            watchdog.unregister_tree(self.pid);
        }
    }
}

#[cfg(windows)]
impl Drop for Tether {
    fn drop(&mut self) {
        if let Some(Err(error)) = self.job.take().map(crate::winjob::JobHandle::release) {
            tracing::warn!(%error, "what the program left running was ended with it");
        }
    }
}

#[cfg(not(windows))]
fn watchdog() -> Option<&'static crate::watchdog::Watchdog> {
    static WATCHDOG: std::sync::OnceLock<Option<crate::watchdog::Watchdog>> =
        std::sync::OnceLock::new();
    WATCHDOG
        .get_or_init(|| {
            let Some(exe) = crate::erl::exec_helper(&crate::erl::Env::from_process()) else {
                tracing::debug!("no beamtalk-exec: build tools can outlive this process");
                return None;
            };
            crate::watchdog::Watchdog::start(&exe)
                .inspect_err(|error| tracing::warn!(%error, "watchdog not started"))
                .ok()
        })
        .as_ref()
}

/// [`Command::output`] for a tied program.
///
/// # Errors
///
/// As [`spawn`], and when the output can't be read.
pub fn output(cmd: &mut Command) -> io::Result<Output> {
    cmd.stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    let (child, _tether) = spawn(cmd)?;
    child.wait_with_output()
}

/// Run an Erlang node tied to this process and collect its stdout; stdin and stderr
/// stay as `cmd` has them.
///
/// # Errors
///
/// As [`output`].
pub fn node_output(cmd: &mut Command) -> io::Result<Output> {
    let (child, _tether) = spawn_node(cmd.stdout(Stdio::piped()))?;
    child.wait_with_output()
}

/// [`Command::status`] for a tied program.
///
/// # Errors
///
/// As [`spawn`], and when the program can't be waited for.
pub fn status(cmd: &mut Command) -> io::Result<ExitStatus> {
    let (mut child, _tether) = spawn(cmd)?;
    child.wait()
}
