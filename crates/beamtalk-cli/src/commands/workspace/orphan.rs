// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Start a workspace node that is not a descendant of the CLI that started it.
//!
//! On Unix `erl -detached` double-forks, so the node's parent is `init` and
//! nothing that kills the CLI's process tree reaches it. Windows has no
//! `-detached` that works from a Rust spawn (see `startup_command`), so the
//! node was a direct child of `beamtalk repl`, and Windows records a
//! process's parent at creation: `taskkill /T` (what a terminal closing, a
//! test harness, or an editor does to end a `beamtalk repl`) walked from the
//! REPL to the node and killed it. The persistent workspace the user had
//! started was gone, and the next `beamtalk workspace stop` reported
//! `Workspace '<id>' is not running` (BT-5966, BT-5967, BT-5969, BT-5970).
//!
//! The fix is the Windows equivalent of the double fork: the CLI starts a
//! short-lived copy of itself (`beamtalk spawn-orphan -- <program> <args>`),
//! which starts the node and exits at once. The node's recorded parent is a
//! dead process, so no walk from the CLI finds it.
//!
//! **DDD Context:** Runtime

use std::ffi::OsString;
use std::io;
use std::path::Path;
use std::process::{Command, Stdio};

#[cfg(windows)]
use std::os::windows::process::CommandExt;

/// `CREATE_NO_WINDOW`: no console window pops up for the node.
#[cfg(windows)]
const CREATE_NO_WINDOW: u32 = 0x0800_0000;
/// `CREATE_NEW_PROCESS_GROUP`: the node ignores the CLI's Ctrl-C.
#[cfg(windows)]
const CREATE_NEW_PROCESS_GROUP: u32 = 0x0000_0200;

/// The hidden subcommand [`spawn_orphaned`] re-runs the CLI as.
#[cfg(windows)]
const SPAWN_ORPHAN_SUBCOMMAND: &str = "spawn-orphan";

/// Spawn `cmd` so that it outlives, and is not a descendant of, this process.
///
/// `startup_log`, when given, is where the node's stderr goes (the caller has
/// already pointed `cmd`'s own stderr there; a [`Command`] cannot be asked
/// for it back, so the Windows launcher opens it again).
///
/// # Errors
///
/// Returns the OS error if the node (or, on Windows, the launcher that starts
/// it) cannot be spawned.
pub(super) fn spawn_orphaned(cmd: Command, startup_log: Option<&Path>) -> io::Result<()> {
    #[cfg(windows)]
    {
        if let Some(mut launcher) = launcher_command(&cmd, startup_log) {
            let status = launcher.status()?;
            return if status.success() {
                Ok(())
            } else {
                // The launcher's stderr is the startup log: say what it wrote.
                let said = startup_log.map(log_tail).unwrap_or_default();
                Err(io::Error::other(format!(
                    "the detached-node launcher exited with {status}{said}"
                )))
            };
        }
    }
    #[cfg(not(windows))]
    let _ = startup_log;
    // Unix (`-detached` makes the node independent), or a Windows process
    // that is not the `beamtalk` binary (a test harness).
    let mut cmd = cmd;
    cmd.spawn().map(drop)
}

/// The last lines of the startup log at `path`, as a block that follows an
/// error message; empty when the log is missing or empty.
#[cfg(windows)]
fn log_tail(path: &Path) -> String {
    let text = std::fs::read_to_string(path).unwrap_or_default();
    let lines: Vec<&str> = text.lines().rev().take(20).collect();
    if lines.is_empty() {
        return String::new();
    }
    let tail: Vec<&str> = lines.into_iter().rev().collect();
    format!("\nstartup log ({}):\n{}", path.display(), tail.join("\n"))
}

/// The command that runs `beamtalk spawn-orphan -- <cmd>`, with `cmd`'s
/// working directory and (cleared, then explicit) environment. `None` when
/// this process is not the `beamtalk` binary, which is the only thing that can
/// answer the subcommand.
#[cfg(windows)]
fn launcher_command(cmd: &Command, startup_log: Option<&Path>) -> Option<Command> {
    // EXPERIMENT (not for merge): pre-#6204 behaviour, node is a direct child.
    if std::env::var_os("BEAMTALK_NO_ORPHAN_EXPERIMENT").is_none() {
        return None;
    }
    let exe = std::env::current_exe().ok()?;
    let is_cli = exe
        .file_stem()
        .is_some_and(|s| s.eq_ignore_ascii_case("beamtalk"));
    if !is_cli {
        return None;
    }
    let mut launcher = Command::new(exe);
    launcher
        .arg(SPAWN_ORPHAN_SUBCOMMAND)
        .arg("--")
        .arg(cmd.get_program())
        .args(cmd.get_args());
    // `cmd` was built with `env_clear()` and explicit variables; the launcher
    // passes exactly those on to the node by inheritance.
    launcher.env_clear();
    for (key, value) in cmd.get_envs() {
        if let Some(value) = value {
            launcher.env(key, value);
        }
    }
    if let Some(dir) = cmd.get_current_dir() {
        launcher.current_dir(dir);
    }
    launcher.stdin(Stdio::null()).stdout(Stdio::null());
    let log = startup_log.and_then(|p| {
        std::fs::OpenOptions::new()
            .create(true)
            .append(true)
            .open(p)
            .ok()
    });
    launcher.stderr(log.map_or_else(Stdio::null, Stdio::from));
    launcher.creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP);
    Some(launcher)
}

/// `beamtalk spawn-orphan -- <program> <args...>`: start `program` with the
/// inherited environment and working directory, and return without waiting
/// for it, so it is left with no live parent.
///
/// # Errors
///
/// Fails when no program is given or it cannot be started.
pub fn run_spawn_orphan(command_line: &[OsString]) -> miette::Result<()> {
    let (program, args) = command_line
        .split_first()
        .ok_or_else(|| miette::miette!("spawn-orphan needs a program to start"))?;
    let mut cmd = Command::new(program);
    cmd.args(args).stdin(Stdio::null()).stdout(Stdio::null());
    #[cfg(windows)]
    cmd.creation_flags(CREATE_NO_WINDOW | CREATE_NEW_PROCESS_GROUP);
    cmd.spawn().map(drop).map_err(|e| {
        miette::miette!("Failed to start detached BEAM node: {e}\nIs Erlang/OTP installed?")
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn spawn_orphan_needs_a_program() {
        assert!(run_spawn_orphan(&[]).is_err());
    }

    #[test]
    fn spawn_orphan_reports_a_program_that_does_not_start() {
        let err = run_spawn_orphan(&[OsString::from("beamtalk-no-such-program-bt5966")])
            .expect_err("a missing program is an error");
        assert!(err.to_string().contains("Failed to start"), "{err}");
    }
}
