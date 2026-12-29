// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Workspace shutdown orchestration.
//!
//! Owns graceful → force-kill fallback shutdown: the TCP shutdown message,
//! the OS-level process kill, the exit-wait probe, and the top-level
//! `stop_workspace` orchestrator. Extracting "how to stop a workspace"
//! here leaves `lifecycle.rs` as a pure create/start/list/status orchestrator.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::BeamtalkPaths;
use beamtalk_cli::env::Env;
use beamtalk_process::{errln, outln};
use std::net::TcpStream;
use std::time::Duration;

use miette::{Result, miette};

use super::epmd::wait_for_epmd_deregistration;
use super::node_state::{
    TCP_READ_TIMEOUT_MS, answers_on_port, is_process_alive, recorded_process_alive,
};
use super::process::{is_starting, settle_cut_off_start};
use super::storage::{
    NodeInfo, acquire_workspace_lock, cleanup_stale_node_info, get_node_info,
    read_workspace_cookie, workspace_dir, workspace_exists,
};
use beamtalk_repl_protocol::handshake::AUTH_REJECTED_PREFIX;
use beamtalk_repl_protocol::{ReplResponse, RequestBuilder};
#[cfg(not(unix))]
use beamtalk_workspace::pid_liveness::kill_process;
use beamtalk_workspace::pid_liveness::{still_same_process, wait_until_ended};
use beamtalk_workspace::starts::{self, Start};
use beamtalk_workspace::unsaved_edits::unsaved_edits_notice;

use crate::commands::protocol::ProtocolClient;

/// TCP connect timeout for exit probe in milliseconds.
const EXIT_PROBE_CONNECT_TIMEOUT_MS: u64 = 500;

/// How long to wait for port release after a forced kill, in seconds.
const FORCE_KILL_WAIT_TIMEOUT_SECS: u64 = 5;

/// How long a killed start may take to be gone.
const START_END_TIMEOUT: Duration = Duration::from_secs(10);

/// Why [`tcp_send_shutdown`] did not get a shutdown accepted.
///
/// The two are told apart because they call for opposite things: a node that
/// *refused* is alive and answering, so `workspace stop` reports the refusal
/// and never kills it (BT-6274); a *failed* exchange (connection refused,
/// timeout, dropped socket) says nothing about the node, so `stop` may fall
/// back to the force-kill.
#[derive(Debug)]
pub(super) enum ShutdownError {
    /// The node answered and refused the `shutdown` (wrong or missing cookie).
    Refused(String),
    /// No answer: the connection or the exchange failed.
    Failed(miette::Report),
}

impl std::fmt::Display for ShutdownError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Refused(reason) => write!(f, "Shutdown rejected: {reason}"),
            Self::Failed(report) => write!(f, "{report}"),
        }
    }
}

impl From<miette::Report> for ShutdownError {
    fn from(report: miette::Report) -> Self {
        Self::Failed(report)
    }
}

/// Send a WebSocket shutdown message to a workspace (ADR 0020).
///
/// Connects to the workspace's WebSocket endpoint, authenticates with the
/// cookie, sends a `{"op":"shutdown","cookie":"..."}` message, and waits for
/// acknowledgement. The workspace will call `init:stop()` for OTP-level
/// graceful teardown.
///
/// A refusal is read with [`ReplResponse::is_error`], so it is recognised in
/// both shapes: the structured error (`status` carries `error`) the server
/// sends, and the id-less legacy `{"type":"error"}` frame a node from before
/// BT-6274 sent. Reading only an `error` key took a refusal for an ack.
pub(super) fn tcp_send_shutdown(
    paths: &BeamtalkPaths,
    host: &str,
    port: u16,
    cookie: &str,
) -> std::result::Result<(), ShutdownError> {
    // The `shutdown` admin surface is exempt from the version lock on both
    // sides (BT-4327): the server skips its auth gate for it and restricts
    // the connection to the `shutdown` op, and this client skips the
    // post-auth `describe` check. Stopping a stale node must succeed
    // precisely when its versions do not match this client's.
    let mut client = ProtocolClient::connect_for_shutdown_in(
        &paths.workspaces_base_dir()?,
        host,
        port,
        cookie,
        Some(Duration::from_millis(TCP_READ_TIMEOUT_MS)),
    )
    .map_err(|e| {
        // The node rejects a wrong cookie at the handshake, before any `shutdown`
        // op: that is the same refusal, from a node that answered.
        let reason = e.to_string();
        if reason.starts_with(AUTH_REJECTED_PREFIX) {
            ShutdownError::Refused(reason)
        } else {
            ShutdownError::Failed(e)
        }
    })?;

    // Send shutdown request with cookie
    let request = RequestBuilder::shutdown(cookie);
    let response = client.send_raw(&request)?;

    let response: ReplResponse =
        serde_json::from_value(response).map_err(|e| miette!("Unreadable shutdown reply: {e}"))?;
    if response.is_error() {
        let reason = response
            .error_message()
            .unwrap_or("the node gave no reason")
            .to_string();
        return Err(ShutdownError::Refused(reason));
    }

    Ok(())
}

/// Poll until a workspace exits or timeout is reached.
///
/// Uses a lightweight TCP connect probe to check liveness (cross-platform).
/// Returns `Ok(())` if the workspace stops responding within `timeout_secs`,
/// or an error suggesting `--force` if it doesn't.
pub(super) fn wait_for_workspace_exit(host: &str, port: u16, timeout_secs: u64) -> Result<()> {
    let interval = Duration::from_millis(100);
    let deadline = std::time::Instant::now() + Duration::from_secs(timeout_secs);
    let addr: std::net::SocketAddr = format!("{host}:{port}")
        .parse()
        .map_err(|e| miette!("Invalid address: {e}"))?;

    while std::time::Instant::now() < deadline {
        // Lightweight connect-only probe (no JSON exchange).
        // Connection refused = port released = process exited.
        if TcpStream::connect_timeout(&addr, Duration::from_millis(EXIT_PROBE_CONNECT_TIMEOUT_MS))
            .is_err()
        {
            return Ok(());
        }
        std::thread::sleep(interval);
    }

    Err(miette!(
        "Workspace on port {} did not exit within {}s. Try --force.",
        port,
        timeout_secs
    ))
}

/// Force-kill a process by PID.
///
/// Cross-platform: `SIGKILL` on Unix and `TerminateProcess` on Windows, via
/// `beamtalk_workspace::pid_liveness::kill_process`.
/// Used as fallback when TCP graceful shutdown fails or times out.
///
/// `start_time` is the process start time recorded in `node.info`. When it is
/// `Some`, the kill is skipped if the PID's current start time differs: the
/// recorded node has exited and the OS recycled its PID for an unrelated
/// process, which must not be killed. `None` (unrecorded) trusts the PID.
pub(super) fn force_kill_process(pid: u32, start_time: Option<u64>) -> Result<()> {
    // PID 0 is sentinel for when PID tracking is unavailable
    if pid == 0 {
        return Err(miette!(
            "Cannot force-kill: process ID unavailable. \
             Try stopping gracefully (without --force)."
        ));
    }

    beamtalk_workspace::pid_liveness::kill_process(pid, None, || {
        still_same_process(pid, start_time)
    })
    .map_err(|err| miette!("Failed to kill process {pid}: {err}"))
}

/// Force-kill a process and wait for it to release its port.
///
/// Combines `force_kill_process` and `wait_for_workspace_exit` into a single
/// operation used in multiple shutdown fallback paths.
fn force_kill_and_wait(
    pid: u32,
    start_time: Option<u64>,
    host: &str,
    port: u16,
    timeout_secs: u64,
) -> Result<()> {
    force_kill_process(pid, start_time)?;
    wait_for_workspace_exit(host, port, timeout_secs).map_err(|_| {
        miette!(
            "Workspace did not release port {} within {}s after forced stop. \
             It may still be shutting down; retry shortly.",
            port,
            timeout_secs
        )
    })
}

/// How long `stop` waits, once the port is released, for the node's OS
/// process to exit (BT-5398). Matches the graceful-shutdown budget: OTP
/// teardown, including `workspace_meta`'s final persist, can take 10+
/// seconds under load, and must not be cut short.
const NODE_EXIT_WAIT_TIMEOUT_SECS: u64 = 30;

/// How long to wait for epmd to drop the name once the node's process has
/// exited (BT-5398), or, when the process cannot be identified, in its place.
const EPMD_DEREGISTER_AFTER_EXIT_SECS: u64 = 2;
const EPMD_DEREGISTER_UNIDENTIFIED_SECS: u64 = 10;

/// How [`ensure_node_gone`] ends a node whose process outlives its port. One
/// value in production ([`ExitPolicy::GRACEFUL`] or [`ExitPolicy::FORCED`]);
/// tests pass shorter waits, or a kill that does nothing.
#[derive(Clone, Copy)]
struct ExitPolicy {
    /// How long the process may take to exit by itself.
    exit_wait: Duration,
    /// How long it may take to exit once it was killed.
    kill_wait: Duration,
    /// Ends the process, given its recorded PID and start time.
    kill: fn(u32, Option<u64>) -> Result<()>,
}

impl ExitPolicy {
    /// After an accepted `shutdown`: OTP teardown gets its full budget.
    const GRACEFUL: Self = Self {
        exit_wait: Duration::from_secs(NODE_EXIT_WAIT_TIMEOUT_SECS),
        kill_wait: Duration::from_secs(FORCE_KILL_WAIT_TIMEOUT_SECS),
        kill: force_kill_process,
    };
    /// After a kill: there is no teardown left to wait for.
    const FORCED: Self = Self {
        exit_wait: Duration::from_secs(FORCE_KILL_WAIT_TIMEOUT_SECS),
        ..Self::GRACEFUL
    };
}

/// Poll until the recorded process has ended and its ports are free; `false`
/// when it is still that process, not ended, after `timeout`.
pub(super) fn wait_for_process_exit(info: &NodeInfo, timeout: Duration) -> bool {
    let identified = info.pid != 0 && info.start_time.is_some();
    !identified || wait_until_ended(info.pid, info.start_time, timeout)
}

/// Make sure the node `info` describes has really gone: its OS process has
/// exited and epmd no longer holds its name (BT-5398).
///
/// A node that releases its REPL port is still tearing down OTP, and may
/// never finish: `init:stop/0` waits for every application and for the output
/// queued to every port. One still alive after the policy's `exit_wait` is
/// killed, as a node whose port never closes is (BT-6894).
///
/// Only a process identified by its recorded PID *and* start time is waited
/// on or killed; a bare PID may by now be someone else's.
///
/// # Errors
///
/// When the process is still alive, or cannot be told to have gone. The
/// caller must then keep `node.info`, which is all that `stop --force`,
/// `list` and `prune` know the node by.
fn ensure_node_gone(workspace_id: &str, info: &NodeInfo, policy: ExitPolicy) -> Result<()> {
    if info.pid == 0 || info.start_time.is_none() {
        // epmd is the only witness left. A name still held while the PID is
        // alive means the node most likely is too.
        let _ = wait_for_epmd_deregistration(&info.node_name, EPMD_DEREGISTER_UNIDENTIFIED_SECS);
        if info.pid != 0
            && is_process_alive(info.pid)
            && beamtalk_workspace::epmd::is_registered(&info.node_name).unwrap_or(false)
        {
            return Err(miette!(
                "Workspace '{workspace_id}' closed its port, but its node still seems to be \
                 running: PID {} is alive and epmd still holds '{}'. The node's start time was \
                 not recorded, so the process was not killed. Check what it is and end it.",
                info.pid,
                info.node_name
            ));
        }
        return Ok(());
    }

    if !wait_for_process_exit(info, policy.exit_wait) {
        errln!(
            "Workspace node (PID {}) closed its port but did not exit within {}s, force-killing...",
            info.pid,
            policy.exit_wait.as_secs()
        );
        (policy.kill)(info.pid, info.start_time)?;
        if !wait_for_process_exit(info, policy.kill_wait) {
            return Err(miette!(
                "Workspace '{workspace_id}' was not stopped: its node (PID {}) is still running \
                 after a forced stop. Run `beamtalk workspace stop {workspace_id} --force` to \
                 try again.",
                info.pid
            ));
        }
    }
    // epmd drops a name when its node's connection closes, so once the
    // process is gone this is a short wait. Best-effort: the same short name
    // can belong to another node on a shared epmd (another HOME), which is
    // not this stop's to wait out; `workspace create` reports that case.
    let _ = wait_for_epmd_deregistration(&info.node_name, EPMD_DEREGISTER_AFTER_EXIT_SECS);
    Ok(())
}

/// Stop a running node through its `shutdown` op, force-killing only when the
/// op got no answer (BT-6274: never after a refusal).
///
/// A node that answered and *refused* is alive and was told nothing, so killing
/// it would override its refusal: the refusal is the error, and `stop` exits
/// non-zero. A shutdown that could not be sent, or that was acknowledged but
/// whose port never closed, falls back to the force-kill (if the PID is known).
fn stop_gracefully(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    info: &NodeInfo,
    host: &str,
    cookie: &str,
) -> Result<()> {
    match tcp_send_shutdown(paths, host, info.port, cookie) {
        Ok(()) => {
            // Wait for the workspace to actually exit.
            // OTP init:stop() does orderly application teardown which
            // can take 10+ seconds under CI load.
            if wait_for_workspace_exit(host, info.port, 30).is_err() {
                // Graceful shutdown acknowledged but process didn't exit
                // Fall back to force-kill (if PID available)
                if info.pid == 0 {
                    return Err(miette!(
                        "Graceful shutdown timed out. Cannot force-kill \
                         (process ID unknown). Please manually stop \
                         the BEAM process or retry."
                    ));
                }
                errln!("Graceful shutdown timed out, force-killing...");
                force_kill_and_wait(
                    info.pid,
                    info.start_time,
                    host,
                    info.port,
                    FORCE_KILL_WAIT_TIMEOUT_SECS,
                )?;
            }
            Ok(())
        }
        Err(ShutdownError::Refused(reason)) => Err(miette!(
            "Workspace '{workspace_id}' refused the shutdown request: {reason}\n\
             The workspace was not stopped. If the stored cookie is stale, \
             `beamtalk workspace stop --force {workspace_id}` kills the node by PID."
        )),
        Err(e @ ShutdownError::Failed(_)) => {
            // TCP shutdown failed (e.g. connection refused, timeout)
            // Fall back to force-kill (if PID available)
            if info.pid == 0 {
                return Err(miette!(
                    "TCP shutdown failed ({e}). Cannot force-kill \
                     (process ID unknown). Please manually stop \
                     the BEAM process or retry."
                ));
            }
            errln!("TCP shutdown failed ({e}), force-killing...");
            force_kill_and_wait(
                info.pid,
                info.start_time,
                host,
                info.port,
                FORCE_KILL_WAIT_TIMEOUT_SECS,
            )
        }
    }
}

/// End the node `info` that this command has just started and cannot use
/// (BT-7352): as `stop` does, or by its PID if it does not take that.
pub(super) fn end_started_node(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    info: &NodeInfo,
    cookie: &str,
) -> Result<()> {
    if stop_gracefully(paths, workspace_id, info, info.connect_host(), cookie).is_err() {
        force_kill_process(info.pid, info.start_time)?;
    }
    ensure_node_gone(workspace_id, info, ExitPolicy::GRACEFUL)
}

/// Stop a workspace by name or ID.
///
/// If `name_or_id` is `None`, attempts to find the workspace for the current directory.
///
/// Uses TCP shutdown (graceful OTP teardown via `init:stop()`) as primary
/// mechanism. Falls back to OS-level force-kill if `force` is true or if
/// graceful shutdown times out, whether the port never closes or the process
/// never exits after it. Reports "stopped" and forgets the node only once its
/// process has gone (BT-6894).
///
/// A start that is under way ends too ([`end_starts`]).
///
/// Unsaved edits of a running workspace are said first, with the place of their
/// text (BT-7095). With `confirm`, it is asked with that text and `false` leaves
/// the workspace running; without it, the text is printed and the stop goes on.
pub fn stop_workspace(
    env: &Env,
    paths: &BeamtalkPaths,
    name_or_id: Option<&str>,
    force: bool,
    confirm: Option<fn(&str) -> bool>,
) -> Result<()> {
    // Before the lock: a start of this workspace must not wait for an answer.
    let workspace_id = super::lifecycle::resolve_workspace_id_or_cwd(paths, name_or_id)?;
    if let Some(notice) = unsaved_edits_of_running(paths, &workspace_id)? {
        match confirm {
            Some(confirm) if !confirm(&notice) => {
                return Err(miette!("Workspace '{workspace_id}' was not stopped"));
            }
            Some(_) => {}
            None => errln!("{notice}"),
        }
    }
    let ended_a_start = end_starts(paths, &workspace_id)?;
    let policy = if force {
        ExitPolicy::FORCED
    } else {
        ExitPolicy::GRACEFUL
    };
    // By its ID: without its start, the current directory may stand for another one.
    let target = if ended_a_start {
        Some(workspace_id.as_str())
    } else {
        name_or_id
    };
    stop_workspace_with(env, paths, target, force, policy, ended_a_start)
}

/// End the starts under way of the workspace, or let one that has begun its node
/// finish: it holds the workspace's lock, and the stop that waits for that finds the
/// node (BT-7373). Returns whether there were any.
fn end_starts(paths: &BeamtalkPaths, workspace_id: &str) -> Result<bool> {
    let under_way = starts::under_way(&workspace_dir(paths, workspace_id)?);
    for start in &under_way {
        if start.pid == std::process::id() {
            continue;
        }
        if start.cancel() {
            errln!(
                "Ending the start of workspace '{workspace_id}' (PID {})...",
                start.pid
            );
            kill_start(start)?;
        } else {
            errln!("Workspace '{workspace_id}' is starting. It is stopped once it has started...");
        }
    }
    Ok(!under_way.is_empty())
}

/// End the process of a cancelled `start` and what it runs, such as the compiler.
fn kill_start(start: &Start) -> Result<()> {
    let is_target = || still_same_process(start.pid, start.start_time);
    // On Windows what it runs is in jobs that end with it.
    #[cfg(unix)]
    if is_target() {
        beamtalk_process::descendants::kill_tree(start.pid);
    }
    #[cfg(not(unix))]
    kill_process(start.pid, None, is_target)
        .map_err(|e| miette!("Failed to end the start (PID {}): {e}", start.pid))?;
    if wait_until_ended(start.pid, start.start_time, START_END_TIMEOUT) {
        Ok(())
    } else {
        Err(miette!(
            "The start of the workspace (PID {}) was ended but its process is still there",
            start.pid
        ))
    }
}

/// What to say about the unsaved edits of a workspace whose node still runs.
/// `None` for one that does not: its edits went when it stopped.
fn unsaved_edits_of_running(paths: &BeamtalkPaths, workspace_id: &str) -> Result<Option<String>> {
    let Some(info) = get_node_info(paths, workspace_id)? else {
        return Ok(None);
    };
    if !recorded_process_alive(&info) && !answers_on_port(paths, &info, Some(workspace_id)) {
        return Ok(None);
    }
    Ok(unsaved_edits_notice(&workspace_dir(paths, workspace_id)?))
}

/// The workspace's node. One that still starts, although its start was killed, is waited
/// for: before it has its port it can only be killed. A start that gave up on its node has
/// recorded it in `node.info`, and nobody knows whether such a node comes up.
fn node_once_started(paths: &BeamtalkPaths, workspace_id: &str) -> Result<Option<NodeInfo>> {
    let recorded = workspace_dir(paths, workspace_id)?.join("node.info");
    let mut said = false;
    loop {
        let info = get_node_info(paths, workspace_id)?;
        let starts = info.as_ref().is_some_and(|info| {
            !recorded.exists()
                && is_starting(paths, workspace_id)
                && recorded_process_alive(info)
                && !answers_on_port(paths, info, Some(workspace_id))
        });
        if !starts {
            return Ok(info);
        }
        if !said {
            errln!("Workspace '{workspace_id}' is starting. It is stopped once it has started...");
            said = true;
        }
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// [`stop_workspace`] with the policy for a node that outlives its port.
fn stop_workspace_with(
    env: &Env,
    paths: &BeamtalkPaths,
    name_or_id: Option<&str>,
    force: bool,
    policy: ExitPolicy,
    ended_a_start: bool,
) -> Result<()> {
    let workspace_id = super::lifecycle::resolve_workspace_id_or_cwd(paths, name_or_id)?;

    // Serialize stop with create/start operations on the same workspace.
    // Prevents a concurrent get_or_start_workspace from observing "not running"
    // and starting a new node while stop is still draining or cleaning up.
    // Released when `_lock` is dropped at end of scope (including error paths).
    let _lock = acquire_workspace_lock(env, paths, &workspace_id)?;

    if !workspace_exists(paths, &workspace_id)? {
        if ended_a_start {
            // It removed the workspace that it had created.
            outln!("Workspace '{workspace_id}' stopped");
            return Ok(());
        }
        return Err(match name_or_id {
            Some(name) => miette!("Workspace '{name}' does not exist"),
            None => miette!(
                "No workspace found for current directory. Specify a name: beamtalk workspace stop <name>"
            ),
        });
    }

    // Its CLI may have been killed before the node could be seen (BT-7408).
    let ended_a_start = settle_cut_off_start(paths, &workspace_id)? || ended_a_start;
    let node_info = if force {
        get_node_info(paths, &workspace_id)?
    } else {
        node_once_started(paths, &workspace_id)?
    };

    match node_info {
        Some(info) if answers_on_port(paths, &info, Some(&workspace_id)) => {
            let host = info.connect_host();
            if force {
                // Force-kill: skip graceful shutdown, go straight to OS kill.
                // On Windows PID may be 0 (sentinel) — fall back to graceful.
                if info.pid == 0 {
                    return Err(miette!(
                        "Force-kill is not available (process ID unknown). \
                         Use graceful shutdown instead (omit --force)."
                    ));
                }
                // Ensure the node has actually released its port before returning.
                force_kill_and_wait(
                    info.pid,
                    info.start_time,
                    host,
                    info.port,
                    FORCE_KILL_WAIT_TIMEOUT_SECS,
                )?;
            } else {
                errln!(
                    "Stopping workspace '{workspace_id}' (port {})...",
                    info.port
                );

                // Try graceful TCP shutdown first
                let cookie = read_workspace_cookie(paths, &workspace_id)?;
                stop_gracefully(paths, &workspace_id, &info, host, &cookie)?;
            }

            // BT-5398: the port closing is not the node exiting. Wait until
            // the OS process is gone and epmd has dropped its name, so a
            // `workspace create` of the same name straight after this
            // returns does not collide with the old registration.
            // On an error `node.info` stays, so the node can still be found.
            ensure_node_gone(&workspace_id, &info, policy)?;

            // Clean up node.info after process has exited
            cleanup_stale_node_info(paths, &workspace_id)?;

            outln!("Workspace '{workspace_id}' stopped");
            Ok(())
        }
        // Hung: the process is alive but its port does not answer, so the
        // graceful path cannot reach it. `--force` kills it (PID-reuse safe:
        // `recorded_process_alive` matched the recorded start time).
        Some(info) if recorded_process_alive(&info) => {
            if !force {
                let problem = match info.reported_port() {
                    Some(port) => format!("nothing answers on port {port}"),
                    None => "it has not reported a port".to_string(),
                };
                return Err(miette!(
                    "Workspace '{workspace_id}' is not responding (PID {} is alive but \
                     {problem}). Use --force to kill it.",
                    info.pid
                ));
            }
            force_kill_process(info.pid, info.start_time)?;
            ensure_node_gone(&workspace_id, &info, policy)?;
            cleanup_stale_node_info(paths, &workspace_id)?;
            outln!("Workspace '{workspace_id}' stopped");
            Ok(())
        }
        _ if ended_a_start => {
            outln!("Workspace '{workspace_id}' stopped");
            Ok(())
        }
        _ => Err(miette!("Workspace '{}' is not running", workspace_id)),
    }
}

/// Tests for the actual stop-a-running-node logic: the TCP
/// shutdown request/ack, the exit-wait probe, the force-kill fallback, and
/// `stop_workspace`'s orchestration across all of the above. The existing
/// CLI-subprocess test (`cli_workspace.rs`) only covers the "workspace
/// doesn't exist" error path — none of the branches below had any coverage.
#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{WorkspaceFixture, closed_port};
    use std::net::TcpListener;
    use tungstenite::{Message, WebSocket};

    /// How the fake workspace backend answers the one `shutdown` request.
    #[derive(Clone, Copy)]
    enum ShutdownReply {
        /// The ack: `{"id": <request id>, "status": ["done"]}`.
        Ack,
        /// The refusal the real server sends (BT-6274): the ops layer's
        /// structured error, with the request's `id`, `error`, `error_kind`
        /// and `status: ["done", "error"]`.
        Refused(&'static str),
        /// The id-less legacy frame (`{"type":"error","message":...}`) a node
        /// from before BT-6274 sent for the same refusal.
        LegacyRefused(&'static str),
        /// The node rejects the cookie at the handshake (`auth_error`), as it
        /// does for a wrong cookie before any `shutdown` op is sent.
        AuthRejected(&'static str),
        /// The connection closes without any reply (a transport failure).
        Hangup,
    }

    /// Spawn a fake workspace backend that completes the ADR 0020 auth
    /// handshake, waits for exactly one `{"op":"shutdown",...}` request, and
    /// answers it as `reply` says. The listening socket is dropped as soon as this one
    /// connection is handled, so a subsequent TCP probe (as
    /// `wait_for_workspace_exit` performs) sees the port close — simulating
    /// the BEAM node actually exiting after `init:stop()`.
    ///
    /// This is another hand-rolled instance of the same ADR 0020 handshake
    /// double as `test_support::spawn_auth_ok_server` and
    /// the `tokio`-async doubles in `beamtalk-lsp`/`beamtalk-mcp` — consolidating
    /// all of these is tracked separately; not folded into `spawn_auth_ok_server`
    /// itself since none of the existing doubles model "one request then the
    /// port closes".
    fn spawn_shutdown_server(reply: ShutdownReply) -> u16 {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind fake server");
        let port = listener.local_addr().expect("local_addr").port();
        std::thread::spawn(move || {
            // `stop_workspace` first probes the port with a connect-only
            // `answers_on_port` check, which is not a WebSocket client: skip
            // any connection that does not complete the upgrade so the
            // real exchange that follows is the one served.
            let mut ws = loop {
                let Ok((stream, _)) = listener.accept() else {
                    return;
                };
                if let Ok(ws) = tungstenite::accept(stream) {
                    break ws;
                }
            };
            let send = |ws: &mut WebSocket<std::net::TcpStream>, v: serde_json::Value| {
                let _ = ws.send(Message::Text(v.to_string().into()));
            };
            send(&mut ws, serde_json::json!({"op": "auth-required"}));
            // The shutdown client authenticates as the `shutdown` surface
            // and skips the version handshake (BT-4327) — like the real
            // server, this fake requires that surface for the shutdown flow.
            // Its `describe` answers below are deliberately stale to prove
            // the exemption: a version-checking `connect` would fail here.
            let shutdown_surface = crate::commands::test_support::read_auth_frame(&mut ws)
                .and_then(|auth| {
                    auth.get("client")
                        .and_then(|v| v.as_str())
                        .map(str::to_string)
                })
                .unwrap_or_default()
                == "shutdown";
            if let ShutdownReply::AuthRejected(message) = reply {
                send(
                    &mut ws,
                    serde_json::json!({"type": "auth_error", "message": message}),
                );
                return;
            }
            if !shutdown_surface {
                send(
                    &mut ws,
                    serde_json::json!({"type": "auth_error", "message": "expected shutdown surface"}),
                );
                return;
            }
            send(&mut ws, serde_json::json!({"type": "auth_ok"}));
            send(
                &mut ws,
                serde_json::json!({"op": "session-started", "session": "sess-test"}),
            );
            // A version-checking client would send its connect-time
            // `describe` first (BT-4327) — but the shutdown client is
            // exempt and never does. Answer any `describe` with
            // deliberately STALE versions so these tests prove the
            // exemption: shutdown succeeds even though the versions do
            // not match (a non-exempt client would fail here).
            loop {
                let Ok(Message::Text(text)) = ws.read() else {
                    return;
                };
                let Ok(req) = serde_json::from_str::<serde_json::Value>(&text) else {
                    continue;
                };
                if crate::commands::test_support::answer_describe(
                    &mut ws,
                    &req,
                    Some(&crate::commands::test_support::stale_versions()),
                ) {
                    continue;
                }
                let id = req.get("id").cloned().unwrap_or(serde_json::Value::Null);
                match reply {
                    ShutdownReply::Ack => {
                        send(&mut ws, serde_json::json!({"id": id, "status": ["done"]}));
                    }
                    ShutdownReply::Refused(message) => send(
                        &mut ws,
                        serde_json::json!({
                            "id": id,
                            "error": message,
                            "error_kind": "auth_error",
                            "status": ["done", "error"]
                        }),
                    ),
                    ShutdownReply::LegacyRefused(message) => send(
                        &mut ws,
                        serde_json::json!({"type": "error", "message": message}),
                    ),
                    ShutdownReply::AuthRejected(_) | ShutdownReply::Hangup => {}
                }
                break;
            }
            // `ws` (and the captured `listener`) drop here, closing the port.
        });
        port
    }

    // -- tcp_send_shutdown ---------------------------------------------

    #[test]
    fn tcp_send_shutdown_acks_returns_ok() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Ack);
        tcp_send_shutdown(paths, "127.0.0.1", port, "cookie").expect("ack should succeed");
    }

    #[test]
    fn tcp_send_shutdown_succeeds_against_version_mismatched_node() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-4327 exemption: `spawn_shutdown_server` answers `describe`
        // with stale versions, but the shutdown client never sends one —
        // stopping a stale node must succeed precisely when its versions
        // do not match this client's. (A version-checking `connect`
        // against this same fake would fail.)
        let port = spawn_shutdown_server(ShutdownReply::Ack);
        tcp_send_shutdown(paths, "127.0.0.1", port, "cookie")
            .expect("shutdown of a stale node should succeed");
    }

    #[test]
    fn tcp_send_shutdown_rejected_returns_err_with_message() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Refused("bad cookie"));
        let err = tcp_send_shutdown(paths, "127.0.0.1", port, "cookie").unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("Shutdown rejected"), "got: {msg}");
        assert!(msg.contains("bad cookie"), "got: {msg}");
        assert!(matches!(err, ShutdownError::Refused(_)), "got: {msg}");
    }

    /// BT-6274: a node from before the fix refuses with the id-less legacy
    /// frame; the CLI still reads that as a refusal.
    #[test]
    fn tcp_send_shutdown_legacy_error_frame_is_a_refusal() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::LegacyRefused("Invalid shutdown cookie"));
        let err = tcp_send_shutdown(paths, "127.0.0.1", port, "cookie").unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("Shutdown rejected"), "got: {msg}");
        assert!(msg.contains("Invalid shutdown cookie"), "got: {msg}");
        assert!(matches!(err, ShutdownError::Refused(_)), "got: {msg}");
    }

    /// A wrong cookie is rejected at the handshake, before the `shutdown` op.
    #[test]
    fn tcp_send_shutdown_handshake_auth_rejection_is_a_refusal() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::AuthRejected("Invalid cookie"));
        let err = tcp_send_shutdown(paths, "127.0.0.1", port, "cookie").unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("Invalid cookie"), "got: {msg}");
        assert!(matches!(err, ShutdownError::Refused(_)), "got: {msg}");
    }

    #[test]
    fn tcp_send_shutdown_transport_failure_is_not_a_refusal() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Hangup);
        let err = tcp_send_shutdown(paths, "127.0.0.1", port, "cookie").unwrap_err();
        assert!(matches!(err, ShutdownError::Failed(_)), "got: {err}");
    }

    // -- wait_for_workspace_exit -----------------------------------------

    #[test]
    fn wait_for_workspace_exit_returns_ok_once_port_closes() {
        // Simulate the node having already exited with a port nothing can
        // be listening on (BT-4058) — no bind/drop window for a parallel
        // test to steal the port through.
        wait_for_workspace_exit("127.0.0.1", closed_port(), 5).expect("port already closed");
    }

    #[test]
    fn wait_for_workspace_exit_times_out_while_port_stays_open() {
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();

        let err = wait_for_workspace_exit("127.0.0.1", port, 1).unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("did not exit within 1s"), "got: {msg}");
        assert!(msg.contains("--force"), "got: {msg}");

        drop(listener);
    }

    // -- force_kill_process ------------------------------------------------

    #[test]
    fn force_kill_process_pid_zero_returns_sentinel_error() {
        let err = force_kill_process(0, None).unwrap_err();
        assert!(err.to_string().contains("process ID unavailable"));
    }

    #[cfg(unix)]
    #[test]
    fn force_kill_process_kills_a_real_running_child() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn sleep");
        let pid = child.id();

        force_kill_process(pid, None).expect("force_kill_process should succeed");

        // Reap the killed child (avoids a zombie) and confirm it is
        // actually gone, not just that the syscall returned 0.
        let status = child.wait().expect("wait on killed child");
        assert!(!status.success(), "SIGKILL'd child should not exit(0)");
        assert!(!beamtalk_workspace::pid_liveness::is_process_alive(pid));
    }

    #[cfg(unix)]
    #[test]
    fn force_kill_process_already_exited_process_returns_ok() {
        // `true` exits immediately; once reaped, signalling its PID hits the
        // ESRCH branch, which `force_kill_process` treats as success (the
        // goal — "not running" — is already achieved).
        let mut child = std::process::Command::new("true")
            .spawn()
            .expect("spawn true");
        let pid = child.id();
        child.wait().expect("wait for true to exit");

        force_kill_process(pid, None).expect("killing an already-exited pid should be Ok");
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn force_kill_process_skips_a_pid_whose_start_time_changed() {
        // `cat` exits 0 when its stdin closes, so "was it killed?" is read from
        // its exit status rather than raced against signal delivery.
        let mut child = std::process::Command::new("cat")
            .stdin(std::process::Stdio::piped())
            .spawn()
            .expect("spawn cat");
        let pid = child.id();
        let real = beamtalk_workspace::pid_liveness::proc_start_time(pid)
            .expect("start time readable for a live child");

        // A recorded start time that differs means the PID was recycled: the
        // process now holding it is not the recorded node and must survive.
        force_kill_process(pid, Some(real + 1)).expect("a mismatch is a skip, not an error");
        drop(child.stdin.take()); // EOF: a surviving `cat` exits cleanly
        let status = child.wait().expect("wait for cat");
        assert!(
            status.success(),
            "mismatched start time must not kill the process, got {status:?}"
        );
    }

    #[cfg(any(target_os = "linux", target_os = "macos"))]
    #[test]
    fn force_kill_process_kills_when_the_start_time_matches() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn sleep");
        let pid = child.id();
        let real = beamtalk_workspace::pid_liveness::proc_start_time(pid)
            .expect("start time readable for a live child");

        force_kill_process(pid, Some(real)).expect("matching start time kills");
        let status = child.wait().expect("reap killed child");
        assert!(!status.success(), "matching start time must kill");
    }

    // -- force_kill_and_wait ------------------------------------------------

    #[cfg(unix)]
    #[test]
    fn force_kill_and_wait_reports_when_port_does_not_release_after_kill() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn sleep");
        let pid = child.id();
        // Deliberately unrelated to `child`: the kill succeeds but this port
        // never closes, exercising the "did not release port" fallback.
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();

        let err = force_kill_and_wait(pid, None, "127.0.0.1", port, 1).unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("did not release port"), "got: {msg}");
        assert!(msg.contains("retry shortly"), "got: {msg}");

        let _ = child.wait();
        drop(listener);
    }

    // -- stop_workspace orchestration ---------------------------------------

    /// BT-5398 review: the post-stop wait never kills, and never waits on a
    /// PID it cannot identify (no recorded start time: the PID may have been
    /// reused by an unrelated process).
    #[cfg(unix)]
    #[test]
    fn ensure_node_gone_never_touches_an_unidentified_pid() {
        let mut child = std::process::Command::new("sleep")
            .arg("30")
            .spawn()
            .expect("spawn sleep");
        let info = NodeInfo {
            node_name: "bt_5398_unidentified@localhost".to_string(),
            port: crate::commands::test_support::closed_port(),
            pid: child.id(),
            start_time: None,
            nonce: None,
            bind_addr: None,
        };
        let started = std::time::Instant::now();
        ensure_node_gone("bt-5398", &info, ExitPolicy::GRACEFUL)
            .expect("nothing says the node is still there");
        assert!(
            started.elapsed() < Duration::from_secs(5),
            "an unidentified PID must not be waited on"
        );
        assert!(
            child.try_wait().unwrap().is_none(),
            "an unidentified PID must not be killed"
        );
        let _ = child.kill();
        let _ = child.wait();
    }

    /// A child standing in for a node that closes its port but never exits
    /// (BT-6894): it is recorded, with its start time, in the `node.info` of a
    /// workspace whose fake server acks the shutdown and closes the port.
    #[cfg(unix)]
    struct LingeringNode {
        child: std::process::Child,
        fixture: WorkspaceFixture,
    }

    #[cfg(unix)]
    impl LingeringNode {
        fn new(paths: &BeamtalkPaths, label: &str) -> Self {
            let child = std::process::Command::new("sleep")
                .arg("60")
                .spawn()
                .expect("spawn sleep");
            let port = spawn_shutdown_server(ShutdownReply::Ack);
            let fixture = WorkspaceFixture::new(paths, label, port, child.id());
            let mut info = get_node_info(paths, &fixture.id).unwrap().unwrap();
            info.start_time = beamtalk_workspace::pid_liveness::proc_start_time(child.id());
            assert!(info.start_time.is_some(), "a live child has a start time");
            super::super::storage::save_node_info(paths, &fixture.id, &info).unwrap();
            Self { child, fixture }
        }
    }

    #[cfg(unix)]
    impl Drop for LingeringNode {
        fn drop(&mut self) {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }

    /// The production policy with waits a test can afford.
    #[cfg(unix)]
    const QUICK: ExitPolicy = ExitPolicy {
        exit_wait: Duration::from_millis(200),
        ..ExitPolicy::GRACEFUL
    };

    /// BT-6894: `stop` used to warn, delete `node.info` and print "stopped"
    /// while the node's process was still running.
    #[cfg(unix)]
    #[test]
    fn stop_workspace_ends_a_node_that_closes_its_port_but_does_not_exit() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let node = LingeringNode::new(paths, "lingering");

        stop_workspace_with(env, paths, Some(&node.fixture.id), false, QUICK, false)
            .expect("stop ends the node");

        assert!(
            !is_process_alive(node.child.id()),
            "stop reported success while the node's process was still running"
        );
        assert!(get_node_info(paths, &node.fixture.id).unwrap().is_none());
    }

    /// BT-6894: when the process cannot be ended, `stop` fails and keeps
    /// `node.info`, so a later `stop --force` still finds the node.
    #[cfg(unix)]
    #[test]
    fn stop_workspace_keeps_a_node_it_could_not_end_for_a_later_force() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let node = LingeringNode::new(paths, "survivor");
        let id = node.fixture.id.clone();
        let no_kill = ExitPolicy {
            kill_wait: Duration::from_millis(200),
            kill: |_, _| Ok(()),
            ..QUICK
        };

        let err = stop_workspace_with(env, paths, Some(&id), false, no_kill, false).unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("was not stopped"), "got: {msg}");
        assert!(
            msg.contains(&format!("PID {}", node.child.id())),
            "got: {msg}"
        );
        assert!(msg.contains(&format!("stop {id} --force")), "got: {msg}");
        assert!(is_process_alive(node.child.id()), "still alive");
        assert!(
            get_node_info(paths, &id).unwrap().is_some(),
            "node.info must stay while the process lives"
        );

        stop_workspace(env, paths, Some(&id), true, None).expect("--force finds and ends it");
        assert!(!is_process_alive(node.child.id()), "killed");
        assert!(get_node_info(paths, &id).unwrap().is_none());
    }

    #[test]
    fn stop_workspace_graceful_shutdown_succeeds_and_cleans_up() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Ack);
        // pid is unused on this path: the server acks and its port closes,
        // so `wait_for_workspace_exit` succeeds without ever force-killing.
        let fixture = WorkspaceFixture::new(paths, "graceful", port, 999_999);

        stop_workspace(env, paths, Some(&fixture.id), false, None)
            .expect("graceful stop should succeed");

        assert!(
            get_node_info(paths, &fixture.id).unwrap().is_none(),
            "cleanup_stale_node_info should have removed node.info"
        );
    }

    /// BT-7095: a stop says which edits are in no file. With no one to ask it goes
    /// on, exit code and all; a "no" leaves the workspace and its files alone.
    #[test]
    fn stop_workspace_with_unsaved_edits_asks_only_when_it_can() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Ack);
        let fixture = WorkspaceFixture::new(paths, "stop_unsaved", port, 0);
        let changes = workspace_dir(paths, &fixture.id).unwrap().join("changes");
        std::fs::create_dir(&changes).unwrap();
        std::fs::write(
            changes.join("changes.jsonl"),
            r#"{"epoch":1,"intent":"durable","flushed":false,"kind":"instance","class":"Cart","selector":"total","source_ref":"000000-source.bt"}"#,
        )
        .unwrap();

        let decline: fn(&str) -> bool = |notice| {
            assert!(
                notice.contains("1 change isn't in your files yet:"),
                "{notice}"
            );
            assert!(notice.contains("Cart >> total"), "{notice}");
            false
        };
        let err = stop_workspace(env, paths, Some(&fixture.id), false, Some(decline)).unwrap_err();
        assert!(err.to_string().contains("was not stopped"), "{err}");
        assert!(get_node_info(paths, &fixture.id).unwrap().is_some());

        stop_workspace(env, paths, Some(&fixture.id), false, None).expect("stops without asking");
        assert!(get_node_info(paths, &fixture.id).unwrap().is_none());
        assert!(changes.join("changes.jsonl").exists());
    }

    /// Without unsaved edits nobody is asked.
    #[test]
    fn stop_workspace_without_unsaved_edits_does_not_ask() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Ack);
        let fixture = WorkspaceFixture::new(paths, "stop_saved", port, 0);
        let never: fn(&str) -> bool = |notice| panic!("asked: {notice}");
        stop_workspace(env, paths, Some(&fixture.id), false, Some(never)).expect("stops");
    }

    /// BT-6274: a refused shutdown is reported and never force-killed. The
    /// node's PID is a live child here, so a kill would be visible.
    #[cfg(unix)]
    #[test]
    fn stop_workspace_refused_shutdown_errors_without_force_kill() {
        for reply in [
            ShutdownReply::Refused("Invalid cookie"),
            ShutdownReply::LegacyRefused("Invalid shutdown cookie"),
            ShutdownReply::AuthRejected("Invalid cookie"),
        ] {
            let env = &beamtalk_cli::env::Env::from_process();
            let home = crate::commands::test_support::TestHome::new();
            let paths = home.paths();
            let port = spawn_shutdown_server(reply);
            let mut child = std::process::Command::new("sleep")
                .arg("30")
                .spawn()
                .expect("spawn sleep");
            let fixture = WorkspaceFixture::new(paths, "refused", port, child.id());

            let err = stop_workspace(env, paths, Some(&fixture.id), false, None).unwrap_err();
            let msg = err.to_string();
            assert!(msg.contains("refused"), "got: {msg}");
            assert!(msg.contains("Invalid"), "got: {msg}");
            assert!(!msg.contains("force-killing"), "got: {msg}");
            assert!(
                child.try_wait().unwrap().is_none(),
                "a refused shutdown must not kill the node"
            );
            assert!(
                get_node_info(paths, &fixture.id).unwrap().is_some(),
                "a refused shutdown must leave node.info alone"
            );
            let _ = child.kill();
            let _ = child.wait();
        }
    }

    /// The force-kill fallback stays for a graceful shutdown that never got
    /// an answer (here the connection closes; pid 0 cannot be killed, so the
    /// error says so instead of panicking or hanging).
    #[test]
    fn stop_workspace_tcp_shutdown_failed_and_pid_unknown_errors() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = spawn_shutdown_server(ShutdownReply::Hangup);
        let fixture = WorkspaceFixture::new(paths, "tcp-fail-pid0", port, 0);

        let err = stop_workspace(env, paths, Some(&fixture.id), false, None).unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("TCP shutdown failed"), "got: {msg}");
        assert!(msg.contains("process ID unknown"), "got: {msg}");
    }

    #[test]
    fn stop_workspace_force_flag_with_unknown_pid_errors() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // A listener with nobody driving the ADR 0020 protocol on it is
        // enough for `answers_on_port`'s TCP probe — `--force` skips
        // graceful shutdown entirely, so no handshake ever happens.
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let fixture = WorkspaceFixture::new(paths, "force-pid0", port, 0);

        let err = stop_workspace(env, paths, Some(&fixture.id), true, None).unwrap_err();
        assert!(
            err.to_string().contains("Force-kill is not available"),
            "got: {err}"
        );

        drop(listener);
    }

    #[test]
    fn stop_workspace_when_node_not_running_errors() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `closed_port` never has a listener (BT-4058) — the node.info
        // entry is stale (the node isn't actually listening), with no
        // bind/drop window for a parallel test to steal the port through.
        let fixture = WorkspaceFixture::new(paths, "not-running", closed_port(), 4_194_304);

        let err = stop_workspace(env, paths, Some(&fixture.id), false, None).unwrap_err();
        assert!(err.to_string().contains("is not running"), "got: {err}");
    }
}
