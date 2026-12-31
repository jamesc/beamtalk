// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared leaf: OS child-process helpers (BT-5195).
//!
//! **DDD Context:** Shared Infrastructure
//!
//! Several binaries manage OS child processes: `beamtalk-exec` (the runtime's
//! subprocess port), `beamtalk-desktop-broker` (desktop fronts),
//! `beamtalk-workspace` (stopping a workspace node) and `beamtalk run`. The
//! rules they share live here, once:
//!
//! - [`command_line`]: find running processes by their command line (BT-7478).
//! - [`escalate`]: ask a process to stop, wait a bounded grace period, then
//!   force it.
//! - [`exit_code`]: the shell convention for a child's exit status.
//! - `winjob` (Windows only): a kill-on-close Job Object and a suspended
//!   start that assigns the child before it runs.
//! - [`std_handles`]: keep the handles a binary was started with (its
//!   caller's pipes) out of the children it spawns (Windows), so a detached
//!   node never holds a caller's pipe.
//! - [`console`]: the binaries' own stdout and stderr, which a reader that
//!   hangs up never turns into a panic (BT-6953).
//! - [`bounded_output`]: a child's output with one deadline covering the
//!   child *and* its pipes, which a descendant may hold open.
//! - [`descendants`]: kill and reap every process a binary started before
//!   it exits, on any OS (BT-5641).
//! - [`spawn_gate`]: refuse new children once shutdown starts, so the
//!   `descendants` walk is final (BT-5629).
//! - [`erl`]: the one builder for every `erl` command line (BT-6055).
//! - [`ssh`]: `ssh://` workspace addresses and the injection-safe `ssh`
//!   argument vector (ADR 0165), including the option-like host check git
//!   dependency URLs share (BT-5425).
//! - [`ssh_run`]: run that `ssh` as a child, wait with Ctrl-C ignored, add
//!   the 127/255 hint and return its status; shared by `beamtalk` and
//!   `beamtalk-mcp` (ADR 0165).
//! - [`file_lock`]: the exclusive file lock that beamtalk processes keep out of
//!   each other's way with (BT-7348).
//! - [`fs_retry`]: file operations that ride out Windows' transient sharing
//!   errors.
//! - [`proc_stat`]: read a field of a Linux `/proc/<pid>/stat` line.
//! - [`replace`]: move one file over another in one step, on Windows too.
//! - [`tether`]: run a build tool that ends with this process, even when this
//!   process is killed (BT-7026).
//! - [`utf8_path`]: the refusal of a file name that is not valid UTF-8
//!   (BT-6867); here because every binary and `beamtalk-workspace` use it.
//! - `watchdog` (Unix only): the `beamtalk-exec --watchdog` process behind it.
//! - `winproc` (Windows only): the process table, a process's executable
//!   path, its command line and the TCP ports it listens on.

// BT-6953: `println!` and `eprintln!` panic when the reader has gone away.
// Write through `beamtalk_process::console` instead.
#![warn(clippy::print_stdout, clippy::print_stderr)]

pub mod bounded_output;
pub mod command_line;
pub mod console;
pub mod descendants;
pub mod erl;
pub mod escalate;
pub mod exit_code;
pub mod file_lock;
pub mod fs_retry;
pub mod proc_stat;
pub mod replace;
pub mod spawn_gate;
pub mod ssh;
pub mod ssh_run;
pub mod ssh_stdout_guard;
pub mod std_handles;
pub mod styled;
pub mod tether;
pub mod utf8_path;
#[cfg(unix)]
pub mod watchdog;
#[cfg(windows)]
pub mod winjob;
#[cfg(windows)]
pub mod winproc;
