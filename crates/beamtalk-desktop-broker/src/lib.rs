// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Desktop attach connection-broker core (ADR 0097).
//!
//! Implements the desktop shell's connection-broker responsibilities per
//! ADR 0097 ("Desktop Attach Client — One Front Node per Workspace"):
//! discovery of live workspaces, per-instance spawn with the
//! loopback/no-OIDC/entropy-seeded-sname posture, two-stage readiness
//! probing, post-attach monitoring, and orphan reaping.
//!
//! ```text
//! discover_workspaces() ─┐
//!                        ▼
//!         pick a workspace, spawn::launch_front
//!         (refuses on OIDC; spawns the front with PORT=0 and waits for
//!          it to report the port it bound — see port's module docs)
//!                        │
//!                        ▼
//!          readiness::wait_ready (two-stage: HTTP up, then /readiness,
//!          each with its own readiness::ProbeTimeouts budget)
//!                        │
//!            ┌───────────┴───────────┐
//!            ▼                       ▼
//!         Ready                   Failed / TimedOut
//!            │                  (surface to UI before
//!            ▼                   the window opens)
//!   reap::save_record (bookkeeping,
//!   for orphan reaping on a future
//!   broker restart) + monitor::Monitor
//!   (periodic /readiness re-poll)
//! ```
//!
//! ## What this crate is not
//!
//! This is the broker **core** — a plain Rust library with no GUI
//! dependency. It does not:
//! - build or wire a picker UI
//! - bundle or wire an actual Tauri shell / packaging lane
//! - bundle or supervise the Rust `beamtalk` toolchain (it *invokes* the
//!   user's already-installed CLI for workspace create/stop — [`cli_ops`] —
//!   never links or ships it, per ADR constraint 1)
//!
//! A future shell crate depends on this one for the process-supervision
//! logic and adds the window/event-loop/UI layer on top.
//!
//! **DDD Context:** Desktop Shell

/// Open an address, a folder or a log in the person's own programs.
pub mod browser;
pub mod cancel;
/// Create/start/stop workspaces via the installed `beamtalk` CLI (ADR 0097 Broker §5).
pub mod cli_ops;
/// Workspace discovery: enumerate `metadata.json`, check epmd liveness.
pub mod discovery;
/// Broker error type.
pub mod error;
/// Which version a built IDE is, and whether it fits a workspace.
pub mod ide_release;
/// Where the IDE comes from: a source tree, or a download that is checked.
pub mod ide_source;
/// Post-attach connection monitoring: periodic `/readiness` re-poll.
pub mod monitor;
/// Refuse-to-spawn guard for OIDC configuration.
pub mod oidc_guard;
/// Port handoff: the front binds port 0 and reports the port it got.
pub mod port;
/// When projects were last open, and which ones the list leaves out.
pub mod projects;
/// What a release publishes, fetched and checked.
pub mod published;
/// Two-stage readiness probe (HTTP up, then `/readiness`).
pub mod readiness;
/// Orphan reaping: PID-file sweep hardened against PID reuse.
pub mod reap;
/// The `PATH` on which a desktop app finds the person's programs.
pub mod search_path;
/// Distribution sname prediction (`BT_ATTACH_NODE_SUFFIX` contract).
pub mod sname;
/// Spawn a per-workspace front with the required env/posture.
pub mod spawn;
#[cfg(all(test, unix))]
mod test_program;
/// Windows Job Object wrapper tying a spawned front's process tree to this
/// handle's lifetime — see the module doc comment for why
/// `Child::kill()` alone is not enough on Windows. Shared with
/// `beamtalk-exec` through `beamtalk-process` (BT-5195).
#[cfg(windows)]
pub use beamtalk_process::winjob;

#[cfg(test)]
mod test_support;

pub use discovery::{WorkspaceSummary, discover_workspaces};
pub use error::{BrokerError, Result};
pub use spawn::{LaunchConfig, SpawnConfig, launch_front, spawn_front};
