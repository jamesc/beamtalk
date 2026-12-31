// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Workspace node startup sequence.
//!
//! Owns `start_detached_node` — the entry point that ties together
//! `startup_command` (command construction), `node_state` (liveness checks),
//! and `epmd` (name-conflict detection) to start a BEAM workspace node and
//! wait for it to be ready.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::BeamtalkPaths;
use beamtalk_cli::env::Env;
use beamtalk_process::errln;
use std::net::TcpStream;
use std::path::PathBuf;
use std::process::Stdio;
use std::time::Duration;

use beamtalk_cli::repl_startup::BeamPaths;

use super::storage::read_proc_start_time;
use super::storage::{
    NodeInfo, STARTING_FILE, generate_cookie, get_node_info, get_workspace_metadata,
    read_port_file, remove_file_if_exists, remove_stale_runtime_files, save_node_info,
    save_starting_node, save_workspace_cookie, workspace_dir, workspaces_base_dir,
};

use super::epmd::{EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS, wait_for_epmd_deregistration};
use super::node_state::{
    PID_DISCOVERY_INITIAL_DELAY_MS, PID_DISCOVERY_MAX_RETRIES, PID_DISCOVERY_RETRY_DELAY_MS,
    is_node_running, is_process_alive, recorded_process_alive,
};
use super::permit::{self, Permit};
use super::startup_command::build_detached_node_command;
use super::startup_report;
use beamtalk_workspace::application::APPLICATION_FILE;

use crate::beam_compiler::escape_erlang_string;
use crate::commands::protocol::ProtocolClient;
use crate::commands::slow_start::SlowStart;
use beamtalk_repl_protocol::{RequestBuilder, handshake};
use miette::{Context, IntoDiagnostic, Result, miette};

/// Delay between port file read attempts in milliseconds.
const PORT_DISCOVERY_DELAY_MS: u64 = 500;

/// Maximum number of port file discovery attempts.
///
/// 120 × 500 ms = 60 s budget (BT-6194), the same budget as the readiness
/// probe below. The wait is a ceiling for a *live* node: it bails out early
/// as soon as the process is gone (see the liveness check in
/// `start_detached_node`), so a bigger budget only costs time when a node is
/// alive but slow.
///
/// Measured on 4 cores (debug build, spawn → port file, includes the PID-file
/// wait), `workspace create --background` in an isolated `HOME`:
///
/// | load                      |   n | p50   | p90   | p99   | max   |
/// |---------------------------|-----|-------|-------|-------|-------|
/// | 1 create (baseline)       |   5 | 1.0 s | 1.0 s | 1.0 s | 1.5 s |
/// | 8 in parallel × 5 rounds  |  40 | 2.5 s | 3.5 s | 3.5 s | 3.5 s |
/// | 24 in parallel × 3 rounds |  72 | 5.5 s | 7.1 s | 8.6 s | 8.6 s |
///
/// Start-up is CPU-bound (24 parallel ≈ 24/4 × the 1 s baseline; no lock or
/// serialised step shows), so it scales with how many nodes share the cores.
/// The old 20 s budget (2.3 × the 24-parallel p99) was exceeded on a CI
/// runner that was also running other tests (CI run 49251562617: 2 of 24
/// healthy starts timed out). Formula: budget = max(3 × worst measured p99,
/// the readiness budget) = max(26 s, 60 s) = 60 s.
const PORT_DISCOVERY_MAX_RETRIES: usize = 120;

/// Seconds the port wait lasts before it gives up, for the timeout message.
#[allow(clippy::cast_possible_truncation)] // 120 × 500 ms: far below u64
const PORT_DISCOVERY_BUDGET_SECS: u64 =
    PORT_DISCOVERY_MAX_RETRIES as u64 * PORT_DISCOVERY_DELAY_MS / 1000;

/// Delay between TCP readiness probe retries in milliseconds.
const READINESS_PROBE_DELAY_MS: u64 = 200;

/// Maximum number of TCP readiness probe attempts.
///
/// Phase 1 of readiness probing is a cheap TCP-only connect: ECONNREFUSED on
/// loopback returns in < 1 ms, so each retry costs only `READINESS_PROBE_DELAY_MS`.
/// 300 × 200 ms = 60 s budget — generous for heavily loaded CI runners where
/// BEAM VM startup can take 30+ seconds.
const READINESS_PROBE_MAX_RETRIES: usize = 300;

/// How long the CLI waits at most for a start, all phases together.
fn start_limit() -> Duration {
    let pid = PID_DISCOVERY_INITIAL_DELAY_MS
        + PID_DISCOVERY_MAX_RETRIES as u64 * PID_DISCOVERY_RETRY_DELAY_MS;
    let boot_and_port = 2 * PORT_DISCOVERY_BUDGET_SECS * 1000;
    let connect = READINESS_PROBE_MAX_RETRIES as u64 * READINESS_PROBE_DELAY_MS;
    let health: u64 = (0..WS_HEALTH_RETRIES).map(ws_health_delay_ms).sum();
    Duration::from_millis(pid + boot_and_port + connect + health)
}

/// Whether the last start has not finished: the CLI has not seen it succeed, and the
/// node has not said that its application is up. The node's port opens before that, so
/// one that answers can still fail to start.
pub(super) fn start_unfinished(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    workspace_dir(paths, workspace_id)
        .is_ok_and(|dir| dir.join(STARTING_FILE).exists() && !startup_report::has_started(&dir))
}

/// Whether the node of the last start has said that the start failed.
pub(super) fn start_failed(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    start_unfinished(paths, workspace_id)
        && workspace_dir(paths, workspace_id).is_ok_and(|dir| startup_report::has_failed(&dir))
}

/// Whether the last start has not finished and may still do so: it began less than
/// [`start_limit`] ago and has not failed.
pub(super) fn is_starting(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    start_unfinished(paths, workspace_id)
        && !start_failed(paths, workspace_id)
        && workspace_dir(paths, workspace_id)
            .ok()
            .and_then(|dir| {
                std::fs::metadata(dir.join(STARTING_FILE))
                    .ok()?
                    .modified()
                    .ok()
            })
            .is_some_and(|began| began.elapsed().is_ok_and(|age| age < start_limit()))
}

/// TCP connect timeout for the cheap Phase 1 TCP-only probe in milliseconds.
///
/// On loopback ECONNREFUSED is instant; this cap prevents indefinite hangs on
/// non-loopback addresses (e.g. custom bind-addr). 200 ms is enough to detect
/// a genuinely-listening port without slowing the probe loop.
const TCP_PROBE_TIMEOUT_MS: u64 = 200;

/// TCP read timeout for the Phase 2 WebSocket auth handshake during readiness probing.
///
/// Phase 2 runs only after the TCP probe confirms the port is accepting
/// connections, so cowboy is up. 10 s gives ample headroom for auth on a
/// heavily-loaded CI runner.
const READINESS_READ_TIMEOUT_MS: u64 = 10_000;

/// Maximum Phase 2 WS auth+health retries after TCP port is confirmed open.
///
/// After Phase 1 (TCP) succeeds the cowboy WS handler may still be initialising
/// — TCP accepts immediately once the listener socket is bound, but the WS
/// upgrade can fail until cowboy's request-handling pipeline is fully up.
/// CI observations show cowboy can take > 18 s to
/// register WS routes on heavily loaded runners (e.g. during concurrent startup
/// tests). With exponential backoff (see `ws_health_delay_ms`), 60 retries
/// cover ~70 s of sleep time plus per-attempt connect/auth overhead — ample
/// for even the slowest CI runners.
const WS_HEALTH_RETRIES: usize = 60;

/// Maximum delay between Phase 2 WS health retries in milliseconds.
///
/// Exponential backoff starts at `READINESS_PROBE_DELAY_MS` (200 ms) and
/// doubles every 10 attempts, capping at this value. This gives fast initial
/// probes while avoiding busy-spinning on a WS handler that needs real time
/// to initialise.
const WS_HEALTH_MAX_DELAY_MS: u64 = 2000;

/// Number of TCP readiness probe attempts between BEAM liveness checks.
///
/// At `READINESS_PROBE_DELAY_MS` = 200 ms, interval 25 → liveness checked
/// every ~5 s during the TCP readiness probe loop. The port-file discovery
/// loop uses its own fixed liveness-check interval.
const LIVENESS_CHECK_INTERVAL: usize = 25;

/// Prepare workspace paths and the eval command string for a detached node.
///
/// Resolves the project path, cleans up stale runtime files, writes the
/// startup tombstone, and formats all Erlang-specific strings (bind address,
/// hex deps, OTP app start). Returns the eval command, the project path and the permit
/// that the node needs.
fn prepare_workspace_paths(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    config: &super::WorkspaceConfig<'_>,
) -> Result<(String, PathBuf, Permit)> {
    // Determine idle timeout (explicit arg > environment variable > default)
    let idle_timeout = config
        .max_idle_seconds
        .unwrap_or_else(beamtalk_workspace::idle_timeout_seconds_from_env);

    // Build the eval command to start workspace supervisor and keep running
    let project_path = get_workspace_metadata(paths, workspace_id)?.project_path;
    let project_path_str = project_path
        .to_str()
        .ok_or_else(|| miette!(beamtalk_process::utf8_path::not_utf8(&project_path)))?;
    let project_path_str = escape_erlang_string(project_path_str);

    // If a `starting` tombstone is present, a previous startup was interrupted
    // mid-flight (crash, OOM, SIGKILL, etc.).  Clean up all runtime files —
    // including the tombstone itself — before attempting a fresh start.
    // `remove_stale_runtime_files` also handles the case of stale port/pid/
    // node.info from a previous aborted run without a tombstone.
    remove_stale_runtime_files(paths, workspace_id)?;

    // Clear any previous crash diagnostic so `read_startup_log_detail()` cannot
    // surface a stale run's error for the current attempt. `startup.log` is
    // deliberately owned here rather than by `remove_stale_runtime_files` so
    // that retry helpers (which call `cleanup_stale_node_info` between failed
    // attempts) preserve the log for their panic message.
    let ws_dir = workspace_dir(paths, workspace_id)?;
    remove_file_if_exists(&ws_dir.join("startup.log"))?;
    remove_file_if_exists(&ws_dir.join(startup_report::STATUS_FILE))?;
    remove_file_if_exists(&ws_dir.join(APPLICATION_FILE))?;

    // Write the tombstone before spawning the BEAM node.  If startup is
    // interrupted at any point after this, the next call will detect the file
    // and trigger the cleanup above.
    save_starting_node(
        paths,
        workspace_id,
        &unidentified_node(workspace_id, config),
    )
    .wrap_err("Failed to write the startup tombstone")?;

    // The node writes its own PID, for reliable discovery, into the permit it takes.
    let permit = permit::grant(&ws_dir)
        .into_diagnostic()
        .wrap_err("Failed to write the node's permit")?;
    let pid_file_path = ws_dir.join("pid");
    let pid_file_path_str = pid_file_path
        .to_str()
        .ok_or_else(|| miette!(beamtalk_process::utf8_path::not_utf8(&pid_file_path)))?;
    let pid_file_path_str = escape_erlang_string(pid_file_path_str);
    let paths_of_permit = [&permit.free, &permit.taken].map(|path| {
        // Beside the PID file, whose path is UTF-8.
        escape_erlang_string(&path.to_string_lossy())
    });

    // Compute the startup log path so the eval command's try/catch can write
    // crash diagnostics from within the VM (bypassing -detached's fd redirect).
    let startup_log_path = workspace_dir(paths, workspace_id)?.join("startup.log");
    let startup_log_path_str = startup_log_path
        .to_str()
        .ok_or_else(|| miette!(beamtalk_process::utf8_path::not_utf8(&startup_log_path)))?;
    let startup_log_path_str = escape_erlang_string(startup_log_path_str);

    // Format bind address as Erlang tuple for cowboy socket_opts
    let bind_addr_erl = beamtalk_cli::repl_startup::format_bind_addr_erl(config.bind_addr);

    let application_boot = beamtalk_cli::repl_startup::ApplicationBoot {
        app: config.otp_app_name,
        needs: config.hex_dep_names,
        start: config.application,
        log: Some(&startup_log_path_str),
    }
    .fragment();

    // BT-5418: the project's per-evaluation limits, set before the workspace
    // starts (with the root package; both are pre-start fragments).
    let root_package_start = format!(
        "{}{}",
        beamtalk_cli::repl_startup::project_eval_limits_fragment(&project_path),
        beamtalk_cli::repl_startup::root_package_fragment(config.root_package)
    );

    let eval_cmd = build_workspace_eval_cmd(
        &paths_of_permit,
        &pid_file_path_str,
        &startup_log_path_str,
        workspace_id,
        &project_path_str,
        config.port,
        &bind_addr_erl,
        config.auto_cleanup,
        idle_timeout,
        config.log_level,
        &root_package_start,
        &application_boot,
    );

    Ok((eval_cmd, project_path, permit))
}

/// Configure startup logging for a detached BEAM node (best-effort fallback).
///
/// Redirects the command's stderr to a workspace log file. However, Erlang's
/// `-detached` flag internally redirects all fds to `/dev/null` after forking,
/// so this only captures output from the initial `erl` process before the
/// double-fork — not from the final BEAM node.  The primary crash-capture
/// mechanism is the `try/catch` in the eval command (see `build_workspace_eval_cmd`),
/// which writes directly to `startup.log` via `file:write_file/2`.
///
/// Also configures the OTP kernel logger to write to stderr.
///
/// Returns the log file path and whether logging was successfully enabled.
fn configure_startup_logging(
    paths: &BeamtalkPaths,
    cmd: &mut std::process::Command,
    workspace_id: &str,
) -> Result<(PathBuf, bool)> {
    let startup_log_path = workspace_dir(paths, workspace_id)?.join("startup.log");

    // Override the default /dev/null stderr with a workspace log file.
    // Errors opening the log file are non-fatal — we fall back to /dev/null.
    let startup_log_enabled = match std::fs::OpenOptions::new()
        .create(true)
        .write(true)
        .truncate(true)
        .open(&startup_log_path)
    {
        Ok(log_file) => {
            cmd.stderr(Stdio::from(log_file));
            true
        }
        Err(e) => {
            errln!(
                "Warning: could not open startup log {}: {e}",
                startup_log_path.display()
            );
            false
        }
    };

    // Redirect the OTP default logger handler to stderr via -kernel VM args.
    // Without this, OTP logger events between VM start and the
    // workspace file handler setup in beamtalk_workspace_sup:init/1 go to stdout
    // (which is /dev/null for detached nodes) and are silently lost. Since stderr
    // is already redirected to startup.log above, this captures boot-time OTP
    // events alongside VM crash output in the same file. The -kernel logger config
    // takes effect from the very first moment the VM boots, before any -eval code.
    cmd.arg("-kernel")
        .arg("logger")
        .arg(beamtalk_cli::repl_startup::KERNEL_LOGGER_STDERR);

    Ok((startup_log_path, startup_log_enabled))
}

/// Start a detached BEAM node for a workspace.
/// Returns the `NodeInfo` for the started node.
///
/// If `config.otp_app_name` is `Some(name)`, `application:ensure_all_started(name)` is
/// inserted into the eval sequence after the workspace supervisor starts but before
/// the REPL port is queried. This guarantees all project classes are registered
/// before the OTP supervisor tree is brought up.
///
/// This function's own process-spawn/PID-file/port-file
/// logic is covered by real-BEAM `#[ignore]`d integration tests
/// (`workspace/mod.rs`'s `test_node_start_queries_and_kill_integration`,
/// `test_get_or_start_workspace_lifecycle_integration`,
/// `test_start_detached_node_ignores_stale_port_file_integration`,
/// `test_start_detached_node_cleans_up_tombstone_integration`, and others in
/// that file's integration tier), not a fake process-spawn double — cheaper,
/// and it's the tier this code's own callers already use. Deliberately
/// uncovered: the PID-file-timeout and port-file-timeout error branches below
/// (would need a real BEAM node deliberately made to hang or crash
/// mid-startup, a materially bigger integration-test fixture than exists
/// today) and the `#[cfg(windows)]` spawn path (untestable on this repo's
/// Linux CI). Tracked as a follow-up rather than solved here.
pub fn start_detached_node(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_id: &str,
    beam_paths: &BeamPaths,
    extra_code_paths: &[PathBuf],
    config: &super::WorkspaceConfig<'_>,
) -> Result<NodeInfo> {
    // ADR 0125 §3.1: the workspace node loads the toolchain's `.beam` files,
    // which do not load below the support window's floor — fail fast with
    // `beamtalk doctor`'s message instead of a detached-node boot crash.
    crate::commands::build_stamp::require_usable_toolchain()?;

    let node_name = beamtalk_workspace::workspace_node_name(workspace_id);
    // BT-5431: each node start gets a fresh random cookie. It is written to the
    // workspace's owner-only cookie file before boot, so clients read the value
    // belonging to the node that is actually running.
    let cookie = generate_cookie();
    save_workspace_cookie(paths, workspace_id, &cookie)?;

    // Keep Erlang distribution off untrusted networks (ADR 0091 Decision 5):
    // warn before launch if a pre-existing epmd is already bound to a
    // non-loopback interface. The node will register with that (already-running)
    // daemon, and `ERL_EPMD_ADDRESS` (set in `build_detached_node_command`) only
    // constrains an epmd we start ourselves — so loopback epmd is not automatic.
    super::epmd::warn_if_epmd_promiscuous();

    // Without its node on an error, so that it doesn't come up later (BT-7408).
    let (eval_cmd, project_path, permit) = prepare_workspace_paths(paths, workspace_id, config)?;

    // BT-5185: the node boots its cookie from this private directory; it
    // removes the directory itself once up, and this guard removes whatever
    // is left when start-up returns (the node read it at boot, before writing
    // the PID file waited for below).
    let cookie_home = crate::commands::cookie_env::CookieHome::new(&cookie)
        .into_diagnostic()
        .wrap_err("Failed to create the private cookie directory")?;
    permit
        .note_cookie_home(cookie_home.path())
        .into_diagnostic()
        .wrap_err("Failed to write the node's permit")?;

    // Start detached BEAM node
    let mut cmd = build_detached_node_command(
        env,
        paths,
        &node_name,
        &cookie_home,
        beam_paths,
        extra_code_paths,
        &eval_cmd,
        &project_path,
        config.caller_env,
        config.pass_env,
    );

    let (startup_log_path, startup_log_enabled) =
        configure_startup_logging(paths, &mut cmd, workspace_id)?;

    // BT-5966: on Windows the node must not be a descendant of this CLI, or
    // killing the REPL's process tree (`taskkill /T`) kills the workspace.
    // On Unix `-detached` already makes it independent.
    super::orphan::spawn_orphaned(
        cmd,
        startup_log_enabled.then_some(startup_log_path.as_path()),
    )
    .map_err(|e| miette!("{}", beamtalk_process::erl::spawn_failure(env, "erl", &e)))?;

    // With -detached (Unix) or CREATE_NEW_PROCESS_GROUP (Windows), the spawn() returns
    // immediately and the real BEAM node runs independently. We need to wait for it to start up.
    // The compiler app (ADR 0022) adds ~500ms to startup, and under load
    // (e.g., parallel integration tests) it can take longer.
    //
    // Reliable PID discovery via PID file: the eval command writes the BEAM node's own PID to
    // {workspace_dir}/pid immediately on startup. This avoids flaky sysinfo process-list scanning
    // which can miss newly-forked -detached processes on loaded CI runners (the double-fork in
    // Erlang's daemon mode means the final process PID is not predictable from the outside).
    let mut slow = SlowStart::new();
    let pid = discover_pid(paths, workspace_id, &mut slow).inspect_err(|_| {
        // It may still boot, and then holds the name that the next node needs.
        if let Err(e) = settle_cut_off_start(paths, workspace_id) {
            errln!("warning: {e}");
        }
    })?;
    drop(permit);
    // Recorded on every platform `proc_start_time` supports (Linux, macOS,
    // Windows); `None` elsewhere. Kill paths use it as the PID-identity check.
    let start_time = read_proc_start_time(pid);

    // The port and nonce are filled in once the node reports them.
    let starting = NodeInfo {
        pid,
        start_time,
        ..unidentified_node(workspace_id, config)
    };
    // For the case that this process is killed while it waits (BT-6908).
    if let Err(e) = save_starting_node(paths, workspace_id, &starting) {
        errln!("warning: could not record the starting node (PID {pid}): {e}");
    }

    let node_info = wait_for_node_ready(
        paths,
        workspace_id,
        config,
        starting.clone(),
        &cookie,
        startup_log_enabled.then_some(startup_log_path.as_path()),
        &mut slow,
    )
    .map_err(|err| end_unusable_node(env, paths, workspace_id, &starting, &cookie, err))
    .inspect_err(|err| record_unfinished_node(paths, workspace_id, &starting, err))?;

    // Save node info
    save_node_info(paths, workspace_id, &node_info)?;

    // Remove the tombstone now that startup completed successfully.
    // On any failure path the tombstone is deliberately left in place so the
    // next `start_detached_node` call can detect and clean up the partial state.
    remove_file_if_exists(&workspace_dir(paths, workspace_id)?.join(STARTING_FILE))?;

    Ok(node_info)
}

/// What is known of a node before it runs. The port is 0 until the node reports one:
/// the one it is asked for may belong to another server. The bind address is stored for
/// reconnection.
fn unidentified_node(workspace_id: &str, config: &super::WorkspaceConfig<'_>) -> NodeInfo {
    NodeInfo {
        node_name: beamtalk_workspace::workspace_node_name(workspace_id),
        port: 0,
        pid: 0,
        start_time: None,
        nonce: None,
        bind_addr: config.bind_addr.map(|a| a.to_string()),
    }
}

/// Wait until the node whose PID is known has booted and serves its port, and
/// return `node_info` with the port and nonce it reported.
fn wait_for_node_ready(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    config: &super::WorkspaceConfig<'_>,
    mut node_info: NodeInfo,
    cookie: &str,
    log_path: Option<&std::path::Path>,
    slow: &mut SlowStart,
) -> Result<NodeInfo> {
    let pid = node_info.pid;
    let log_hint = log_path.map(|path| format!("its log: {}", path.display()));
    // The REPL port opens before the application starts, so a healthy port
    // does not mean the start succeeded: wait for the node to say how it went.
    startup_report::wait_for_boot(
        &workspace_dir(paths, workspace_id)?,
        Duration::from_secs(PORT_DISCOVERY_BUDGET_SECS),
        || is_process_alive(pid),
        || slow.waiting_for("the node to start its applications", log_hint.as_deref()),
    )?;

    // Read actual port from port file (written by beamtalk_repl_server after binding).
    // This is essential when port=0 is used (OS assigns ephemeral port).
    // Retry a few times since the BEAM node may still be initializing.
    let (actual_port, nonce) = if config.port == 0 {
        let mut discovered = None;
        for attempt in 0..PORT_DISCOVERY_MAX_RETRIES {
            if let Some(port_nonce) = read_port_file(paths, workspace_id)? {
                discovered = Some(port_nonce);
                break;
            }
            // Bail early if the BEAM process already exited — avoids burning the
            // full discovery budget when the node crashed during OTP app startup
            // (after writing the PID file but before cowboy bound its port).
            // Check every 10 attempts (5 s at PORT_DISCOVERY_DELAY_MS = 500 ms).
            if attempt > 0 && attempt % 10 == 0 && !is_process_alive(pid) {
                let detail = read_startup_log_detail(paths, workspace_id);
                return Err(miette!(
                    "BEAM node (PID {pid}) exited before writing its port file. \
                     The node likely crashed during OTP application startup.{detail}"
                ));
            }
            slow.waiting_for("the node to report its port", None);
            std::thread::sleep(Duration::from_millis(PORT_DISCOVERY_DELAY_MS));
        }
        if let Some(port_nonce) = discovered {
            port_nonce
        } else {
            let alive = is_process_alive(pid);
            let detail = read_startup_log_content(paths, workspace_id)
                .unwrap_or_else(|| "\nThe startup log is empty.".to_string());
            return Err(miette!(
                "{}",
                port_timeout_message(pid, alive, PORT_DISCOVERY_BUDGET_SECS, &detail)
            ));
        }
    } else {
        match read_port_file(paths, workspace_id)? {
            Some((p, n)) => (p, n),
            None => (config.port, None),
        }
    };

    node_info.port = actual_port;
    node_info.nonce = nonce;

    // Wait for WebSocket health endpoint to be fully ready before returning.
    wait_for_tcp_ready(paths, workspace_id, &node_info, cookie, log_path, slow)?;

    Ok(node_info)
}

/// The started node is of another version, and stays so.
#[derive(Debug, thiserror::Error, miette::Diagnostic)]
#[error("{0}")]
struct OtherVersion(String);

/// End the node of a start that failed with [`OtherVersion`], and say so; any
/// other error is passed back. The versions are compared before a node is started
/// ([`crate::commands::runtime_version`]), so this is for a runtime that does not
/// say its version or changed since, or for another protocol.
fn end_unusable_node(
    env: &Env,
    paths: &BeamtalkPaths,
    workspace_id: &str,
    starting: &NodeInfo,
    cookie: &str,
    error: miette::Report,
) -> miette::Report {
    let OtherVersion(versions) = match error.downcast::<OtherVersion>() {
        Ok(other_version) => other_version,
        Err(error) => return error,
    };
    let remedy = crate::commands::runtime_version::remedy(env);
    let pid = starting.pid;
    let mut node_info = starting.clone();
    if let Ok(Some((port, nonce))) = read_port_file(paths, workspace_id) {
        (node_info.port, node_info.nonce) = (port, nonce);
    }
    let ended = super::shutdown::end_started_node(paths, workspace_id, &node_info, cookie)
        .and_then(|()| super::storage::cleanup_stale_node_info(paths, workspace_id));
    match ended {
        Ok(()) => miette!(
            "{versions}\nThe node that was started (PID {pid}) can't be used, so it was stopped \
             again.\n{remedy}"
        ),
        Err(e) => miette!(
            "{versions}\nThe node that was started (PID {pid}) can't be used, but it could not be \
             stopped: {e}\nTo stop it: `beamtalk workspace stop --force {workspace_id}`\n{remedy}"
        ),
    }
}

/// How long a node that reported a failed start may take to exit before it
/// counts as left running.
const FAILED_START_EXIT_WAIT: Duration = Duration::from_secs(2);

/// Keep a node whose start failed, but whose process is still running, on
/// record in `node.info` (BT-6894).
///
/// Without it no command knows the process: `stop` said "not running" and the
/// next start "already in use". With it, a node that does not answer is shown
/// by `list` as unresponsive, named with its PID by the next start and ended by
/// `stop --force`. One that comes up after all is found by its port
/// ([`super::storage::get_node_info`] reads the port file while none is
/// recorded). So is one that accepts connections but failed the health check:
/// the next start reuses it once it has said that it started, and `stop` ends
/// it. Best-effort: the start's own error is the one to report.
fn record_unfinished_node(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    node_info: &NodeInfo,
    start_error: &miette::Report,
) {
    // A node that said its start failed is on its way out.
    let still_running = if start_error.is::<startup_report::StartupEnded>() {
        !super::shutdown::wait_for_process_exit(node_info, FAILED_START_EXIT_WAIT)
    } else {
        super::node_state::recorded_process_alive(node_info)
    };
    if !still_running {
        return;
    }
    let mut node_info = node_info.clone();
    // Without a port file the node has reported no port. The one it was asked
    // for may belong to another server, so 0 ("not known yet") is recorded.
    (node_info.port, node_info.nonce) = read_port_file(paths, workspace_id)
        .ok()
        .flatten()
        .unwrap_or((0, None));
    if let Err(e) = save_node_info(paths, workspace_id, &node_info) {
        errln!(
            "warning: could not record the running node (PID {}): {e}",
            node_info.pid
        );
    }
}

/// End the node of a start whose CLI was killed before the node had written its PID, or gave
/// up on it. `true` if there was such a start. A node with its PID on record is left as it
/// is: [`get_node_info`] finds it. Call it with the workspace's lock held.
///
/// # Errors
///
/// The node is still there, so that no other one can have its name.
pub(super) fn settle_cut_off_start(paths: &BeamtalkPaths, workspace_id: &str) -> Result<bool> {
    let cut_off = permit::revoke(&workspace_dir(paths, workspace_id)?).map_err(|e| {
        miette!(
            "An earlier start of workspace '{workspace_id}' was cut off, and its node could not \
             be ended: {e}.\nEnd that process, then try again."
        )
    })?;
    if cut_off {
        // The process is gone, so its name is free as soon as epmd has seen that. If it is
        // still taken, another node has it, which is for the next start to say.
        let node = beamtalk_workspace::workspace_node_name(workspace_id);
        let _ = wait_for_epmd_deregistration(&node, EPMD_CONFLICT_DEREGISTER_TIMEOUT_SECS);
        remove_stale_runtime_files(paths, workspace_id)?;
    }
    Ok(cut_off)
}

/// Whether a node of the workspace may boot that has no PID on record, of a start that goes
/// on or was cut off. Yes, if that can't be told.
pub(super) fn has_unrecorded_node(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    workspace_dir(paths, workspace_id).is_ok_and(|dir| permit::is_granted(&dir).unwrap_or(true))
}

/// The workspace's node. One that still starts, although its start was killed, is waited
/// for until `is_up`, or until it has failed or taken longer than a start may. A start that
/// gave up on its node has recorded it in `node.info`, and nobody knows whether such a node
/// comes up. Call it with the workspace's lock held: no start is under way then.
pub(super) fn node_once_started(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    is_up: fn(&BeamtalkPaths, &NodeInfo, Option<&str>) -> bool,
    what_then: &str,
) -> Result<Option<NodeInfo>> {
    let recorded = workspace_dir(paths, workspace_id)?.join("node.info");
    let mut said = false;
    loop {
        let info = get_node_info(paths, workspace_id)?;
        let starts = info.as_ref().is_some_and(|info| {
            !recorded.exists()
                && is_starting(paths, workspace_id)
                && recorded_process_alive(info)
                && !is_up(paths, info, Some(workspace_id))
        });
        if !starts {
            return Ok(info);
        }
        if !said {
            errln!("Workspace '{workspace_id}' is starting. {what_then}");
            said = true;
        }
        std::thread::sleep(Duration::from_millis(100));
    }
}

/// [`node_once_started`] for a command that wants to use the node, or to start one if there
/// is none (BT-7478).
pub(super) fn node_to_use(paths: &BeamtalkPaths, workspace_id: &str) -> Result<Option<NodeInfo>> {
    let info = node_once_started(
        paths,
        workspace_id,
        is_node_running,
        "Waiting until it has started...",
    )?;
    // One that said that its start failed is on its way out.
    if let Some(node) = &info
        && start_failed(paths, workspace_id)
        && super::shutdown::wait_for_process_exit(node, FAILED_START_EXIT_WAIT)
    {
        return get_node_info(paths, workspace_id);
    }
    Ok(info)
}

/// The PID the node wrote to its PID file, waiting for it to appear.
fn discover_pid(paths: &BeamtalkPaths, workspace_id: &str, slow: &mut SlowStart) -> Result<u32> {
    for attempt in 0..PID_DISCOVERY_MAX_RETRIES {
        slow.waiting_for("Erlang to start the node", None);
        if attempt > 0 {
            std::thread::sleep(Duration::from_millis(PID_DISCOVERY_RETRY_DELAY_MS));
        } else {
            // Initial delay before first attempt
            std::thread::sleep(Duration::from_millis(PID_DISCOVERY_INITIAL_DELAY_MS));
        }
        if let Some(pid) = read_pid_file(paths, workspace_id)? {
            return Ok(pid);
        }
    }
    let detail = read_startup_log_detail(paths, workspace_id);
    Err(miette!(
        "BEAM node did not write PID file within timeout.\n\
         The workspace may have failed to start.{detail}"
    ))
}

/// Poll until the WebSocket health endpoint responds on the given port.
///
/// **Two-phase approach:**
///
/// 1. **TCP probe** — cheap `connect_timeout` loop until the port accepts.
///    On loopback, ECONNREFUSED returns in < 1 ms, so each retry only costs
///    `READINESS_PROBE_DELAY_MS`. This avoids burning the 10 s WS auth timeout
///    on every probe attempt while the socket is not yet listening.
///
/// 2. **WS health check** — once TCP accepts, perform the full auth handshake
///    and send `{"op":"health"}`. Retried up to `WS_HEALTH_RETRIES` times with
///    exponential backoff (200 ms → 2 s) for transient failures (brief cowboy
///    restart, WS handler not yet registered, scheduler jitter).
///
/// A node of another version ends the wait at once ([`OtherVersion`]).
///
/// Phase 1 checks `is_process_alive` every `LIVENESS_CHECK_INTERVAL` attempts.
/// Phase 2 checks after every attempt; the delay between attempts grows via
/// `ws_health_delay_ms` (exponential backoff).
///
/// `workspace_id` is used to read `startup.log` for inlining into timeout
/// errors. `log_path` is `Some(path)` only when the startup log file was
/// successfully opened; it is included in timeout error messages to guide
/// diagnosis.
fn wait_for_tcp_ready(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    node_info: &NodeInfo,
    cookie: &str,
    log_path: Option<&std::path::Path>,
    slow: &mut SlowStart,
) -> Result<()> {
    let (host, port, pid) = (node_info.connect_host(), node_info.port, node_info.pid);
    let log_suffix = log_path
        .map(|p| format!(" Check {} for startup logs.", p.display()))
        .unwrap_or_default();

    let addr: std::net::SocketAddr = format!("{host}:{port}")
        .parse()
        .map_err(|e| miette!("Invalid workspace address {host}:{port}: {e}"))?;

    // Phase 1: cheap TCP-only probe — wait until the port accepts connections.
    // ECONNREFUSED on loopback is instant, so this loop costs only the sleep
    // per iteration and doesn't consume the expensive WS auth budget.
    let port_ready = 'tcp: {
        for attempt in 0..READINESS_PROBE_MAX_RETRIES {
            if TcpStream::connect_timeout(&addr, Duration::from_millis(TCP_PROBE_TIMEOUT_MS))
                .is_ok()
            {
                break 'tcp true;
            }
            if attempt > 0 && attempt % LIVENESS_CHECK_INTERVAL == 0 && !is_process_alive(pid) {
                return Err(miette!(
                    "BEAM node (PID {pid}) exited before WebSocket endpoint on port \
                     {port} became ready. The node crashed during startup.{log_suffix}"
                ));
            }
            slow.waiting_for("the node to accept connections", None);
            std::thread::sleep(Duration::from_millis(READINESS_PROBE_DELAY_MS));
        }
        false
    };

    if !port_ready {
        return Err(if is_process_alive(pid) {
            miette!(
                "BEAM node started (PID {pid}) but WebSocket health endpoint on port {port} \
                 did not become ready within the timeout. The workspace may be initializing \
                 slowly — try again.{log_suffix}"
            )
        } else {
            miette!(
                "BEAM node (PID {pid}) crashed during startup before WebSocket endpoint \
                 on port {port} became ready. Ensure Erlang/OTP is installed \
                 correctly.{log_suffix}"
            )
        });
    }

    // Phase 2: port is accepting — do the full WS auth + health check.
    // Retried with exponential backoff for transient auth failures (cowboy brief
    // restart, WS handler not yet registered, scheduler jitter). Fast
    // initial probes catch quick readiness; slower later probes avoid
    // busy-spinning while cowboy finishes route registration.
    let request = RequestBuilder::health();
    // Remember the most recent WS-level failure so the final timeout error can name
    // the actual cause (auth/session error, handshake rejection, read timeout)
    // instead of the opaque "health check failed". Without this the recurring
    // "port accepting TCP but WS health failed" flake would be undiagnosable
    // if ProtocolClient::connect's error were discarded.
    let mut last_ws_err: Option<String> = None;
    for attempt in 0..WS_HEALTH_RETRIES {
        match ProtocolClient::connect(
            &workspaces_base_dir(paths)?,
            host,
            port,
            cookie,
            Some(Duration::from_millis(READINESS_READ_TIMEOUT_MS)),
        ) {
            Ok(mut client) => {
                // What this command starts must be of its own build, though it
                // may use a workspace of another one that runs (BT-7416).
                if let Some(mismatch) = client.started_other_build() {
                    return Err(miette::Report::new(OtherVersion(mismatch)));
                }
                match client.send_raw(&request) {
                    Ok(_) => return Ok(()),
                    Err(e) => last_ws_err = Some(format!("health request failed: {e}")),
                }
            }
            Err(e) => {
                let error = e.to_string();
                if let Some(versions) = handshake::version_mismatch(&error) {
                    return Err(miette::Report::new(OtherVersion(versions.to_string())));
                }
                last_ws_err = Some(format!("WebSocket connect/auth failed: {error}"));
            }
        }
        // Check after the first attempt so we don't mask a quick crash with a
        // misleading "port accepting" error variant.
        if attempt > 0 && !is_process_alive(pid) {
            return Err(miette!(
                "BEAM node (PID {pid}) crashed while WebSocket health checks were \
                 in progress on port {port}.{log_suffix}{}{}",
                ws_err_detail(last_ws_err.as_deref()),
                read_startup_log_content(paths, workspace_id).unwrap_or_default()
            ));
        }
        slow.waiting_for("the node to answer", last_ws_err.as_deref());
        std::thread::sleep(Duration::from_millis(ws_health_delay_ms(attempt)));
    }

    Err(if is_process_alive(pid) {
        // The node is alive but never served a healthy `/ws`. Inline the last
        // WS error and any startup.log crash output so the failure is actionable
        // from the CI log alone (server-side details still land in workspace.log).
        // Use read_startup_log_content (not _detail) so we don't append a
        // misleading "Check Erlang/OTP is installed" hint — the node clearly started.
        let ws_detail = ws_err_detail(last_ws_err.as_deref());
        let log_detail = read_startup_log_content(paths, workspace_id).unwrap_or_default();
        miette!(
            "BEAM node started (PID {pid}) and port {port} is accepting TCP connections, \
             but the WebSocket health check failed. The workspace may be in a degraded \
             state — try again.{log_suffix}{ws_detail}{log_detail}"
        )
    } else {
        miette!(
            "BEAM node (PID {pid}) crashed after WebSocket port {port} started accepting. \
             Ensure Erlang/OTP is installed correctly.{log_suffix}{}{}",
            ws_err_detail(last_ws_err.as_deref()),
            read_startup_log_content(paths, workspace_id).unwrap_or_default()
        )
    })
}

/// Format the last WebSocket health-probe error for inclusion in a timeout
/// message. Returns an empty string when no WS error was recorded.
fn ws_err_detail(last_ws_err: Option<&str>) -> String {
    last_ws_err.map_or_else(String::new, |e| format!(" Last WebSocket error: {e}."))
}

/// Compute the delay for a Phase 2 WS health retry with exponential backoff.
///
/// Starts at `READINESS_PROBE_DELAY_MS` (200 ms) and doubles every 10
/// attempts, capping at `WS_HEALTH_MAX_DELAY_MS` (2 s). This keeps initial
/// probes fast while giving a genuinely slow cowboy startup enough breathing
/// room between later attempts.
fn ws_health_delay_ms(attempt: usize) -> u64 {
    let shift = u32::try_from(attempt / 10).unwrap_or(u32::MAX);
    let delay =
        READINESS_PROBE_DELAY_MS.saturating_mul(1u64.checked_shl(shift).unwrap_or(u64::MAX));
    delay.min(WS_HEALTH_MAX_DELAY_MS)
}

/// Maximum bytes of `startup.log` to inline in an error message.
///
/// 4 KiB is enough for a typical Erlang crash reason + stacktrace while
/// keeping terminal output manageable.
const STARTUP_LOG_MAX_BYTES: usize = 4096;

/// Read `startup.log` content (written by the eval try/catch) if present.
///
/// Returns `Some(formatted)` with the log shown inline (truncated to
/// `STARTUP_LOG_MAX_BYTES`) when the file exists and is non-empty, or `None`
/// when there is nothing to show. Callers that know the node is alive use this
/// directly so they do not append a misleading "Erlang/OTP" hint.
fn read_startup_log_content(paths: &BeamtalkPaths, workspace_id: &str) -> Option<String> {
    workspace_dir(paths, workspace_id)
        .ok()
        .map(|d| d.join("startup.log"))
        .and_then(|p| std::fs::read(&p).ok())
        .filter(|bytes| !bytes.is_empty())
        .map(|log| {
            if log.len() <= STARTUP_LOG_MAX_BYTES {
                format!("\nStartup log:\n{}", String::from_utf8_lossy(&log))
            } else {
                // Truncate to the last STARTUP_LOG_MAX_BYTES, keeping the most
                // recent (and usually most relevant) output.  Operating on raw
                // bytes avoids panicking on multibyte UTF-8 boundaries;
                // from_utf8_lossy replaces any split characters with U+FFFD.
                let tail = &log[log.len() - STARTUP_LOG_MAX_BYTES..];
                // Find the first newline to avoid cutting mid-line.
                let start = tail.iter().position(|&b| b == b'\n').map_or(0, |i| i + 1);
                format!(
                    "\nStartup log (last {STARTUP_LOG_MAX_BYTES} bytes, truncated):\n{}",
                    String::from_utf8_lossy(&tail[start..])
                )
            }
        })
}

/// The error for a node that never wrote its port file within the budget.
///
/// The node is detached, so its exit status is not ours to collect: `alive`
/// says whether the process still exists. `detail` is the tail of its startup
/// log (from `read_startup_log_content`), or a note that it is empty.
fn port_timeout_message(pid: u32, alive: bool, waited_secs: u64, detail: &str) -> String {
    let state = if alive {
        "still running (slow to start or hung)"
    } else {
        "no longer running (it exited or crashed)"
    };
    format!(
        "BEAM node did not report its port within {waited_secs} s.\n\
         The node (PID {pid}) is {state}.{detail}"
    )
}

/// Read crash diagnostics from `startup.log` for paths where the node is *not*
/// known to be alive.
///
/// Shows the log inline if present, otherwise falls back to a generic
/// "Check Erlang/OTP is installed" hint — appropriate only when the node may
/// have failed to boot. On "node alive but unhealthy" paths use
/// [`read_startup_log_content`] instead, where that hint would be misleading.
fn read_startup_log_detail(paths: &BeamtalkPaths, workspace_id: &str) -> String {
    read_startup_log_content(paths, workspace_id)
        .unwrap_or_else(|| "\nCheck Erlang/OTP is installed.".to_string())
}

/// Build the Erlang `-eval` string for workspace node startup.
///
/// The entire startup sequence is wrapped in a `try/catch` that hands any
/// failure to `beamtalk_boot_report`, which writes it to `startup.log` and
/// says in `startup.status` how the start ended (see
/// [`startup_report`](super::startup_report)).  Writing the files is necessary
/// because Erlang's `-detached` flag internally redirects all file descriptors
/// (including stderr) to `/dev/null` after forking, so the Rust-side stderr
/// redirect to `startup.log` never captures anything.  Writing to the file
/// from within the VM bypasses the fd redirect entirely.
///
/// Separated from `start_detached_node` to reduce nesting depth and keep the
/// format string at a manageable indentation level.
#[allow(clippy::too_many_arguments)]
fn build_workspace_eval_cmd(
    [permit, taken]: &[String; 2],
    pid_file_path_str: &str,
    startup_log_path_str: &str,
    workspace_id: &str,
    project_path_str: &str,
    port: u16,
    bind_addr_erl: &str,
    auto_cleanup: bool,
    idle_timeout: u64,
    log_level: &str,
    root_package_start: &str,
    application_boot: &str,
) -> String {
    format!(
        "try \
         case beamtalk_boot_report:take_permit(\"{permit}\", \"{taken}\", \
         \"{pid_file_path_str}\") of ok -> ok; withdrawn -> halt(0) end, \
         ok = beamtalk_boot_report:begin_boot(), \
         application:set_env(beamtalk_runtime, log_level, {log_level}), \
         {root_package_start}\
         {{ok, _}} = application:ensure_all_started(beamtalk_workspace), \
         {{ok, _}} = beamtalk_workspace_sup:start_link(\
         #{{mode => workspace, \
         workspace_id => <<\"{workspace_id}\">>, \
         project_path => <<\"{project_path_str}\"/utf8>>, \
         tcp_port => {port}, \
         bind_addr => {bind_addr_erl}, \
         auto_cleanup => {auto_cleanup}, \
         max_idle_seconds => {idle_timeout}}}), \
         logger:remove_handler(default), \
         {application_boot}\
         {{ok, ActualPort}} = beamtalk_repl_server:get_port(), \
         io:format(\"Workspace {workspace_id} started on port ~B~n\", [ActualPort]), \
         ok = beamtalk_boot_report:started(\"{startup_log_path_str}\"), \
         receive stop -> ok end \
         catch C___:R___:S___ -> \
         try beamtalk_boot_report:failed(C___, R___, S___, \"{startup_log_path_str}\") \
         catch _:_ -> \
         Msg___ = iolist_to_binary(io_lib:format(\"~p:~p~n~p~n\", [C___, R___, S___])), \
         file:write_file(\"{startup_log_path_str}\", Msg___, [append]), \
         halt(1) \
         end \
         end."
    )
}

/// Read the PID written by the BEAM node to its workspace PID file.
///
/// The BEAM node writes its own OS PID (via `os:getpid()`) to `{workspace_dir}/pid`
/// as the very first step of its eval command. This is the primary PID discovery
/// mechanism — it is more reliable than sysinfo process-list scanning, which can
/// miss newly-forked `-detached` processes on loaded CI runners.
///
/// Returns `Ok(None)` if the file does not yet exist (node still starting up).
/// Returns `Err` for permission or other unexpected IO failures so the caller
/// surfaces a precise error rather than a generic timeout message.
pub(super) fn read_pid_file(paths: &BeamtalkPaths, workspace_id: &str) -> Result<Option<u32>> {
    let pid_path = workspace_dir(paths, workspace_id)?.join("pid");
    let content = match std::fs::read_to_string(&pid_path) {
        Ok(c) => c,
        Err(err) if err.kind() == std::io::ErrorKind::NotFound => return Ok(None),
        Err(err) => {
            return Err(miette!(
                "Failed to read PID file {}: {err}",
                pid_path.display()
            ));
        }
    };
    // Treat 0 as invalid: it is the "PID unavailable" sentinel used in force-kill flows.
    Ok(match content.trim().parse::<u32>().ok() {
        Some(0) | None => None,
        Some(pid) => Some(pid),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-6894: a start that fails while its node keeps running must leave the
    /// node on record, or nothing can end it; a node that is gone leaves none.
    #[cfg(unix)]
    #[test]
    fn failed_start_records_a_node_that_is_still_running() {
        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = crate::commands::test_support::closed_port();
        let mut child = std::process::Command::new("sleep")
            .arg("60")
            .spawn()
            .expect("spawn sleep");
        let pid = child.id();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "half-started", port, pid);
        let mut info = super::super::storage::get_node_info(paths, &fixture.id)
            .unwrap()
            .unwrap();
        info.start_time = read_proc_start_time(pid);
        let node_info_path = workspace_dir(paths, &fixture.id).unwrap().join("node.info");
        std::fs::remove_file(&node_info_path).unwrap();

        record_unfinished_node(paths, &fixture.id, &info, &miette!("not ready in time"));
        // The node was asked for a fixed port but reported none in time: the
        // port may be another server's, so it is not recorded.
        let port_file = workspace_dir(paths, &fixture.id).unwrap().join("port");
        std::fs::remove_file(&port_file).unwrap();
        record_unfinished_node(paths, &fixture.id, &info, &miette!("no port in time"));
        let detail = super::super::lifecycle::workspace_status(paths, Some(&fixture.id)).unwrap();
        assert_eq!((detail.port, detail.pid), (None, Some(pid)));
        // It is said at once, also while the time that a start may take isn't over: no
        // start is under way that could still finish.
        save_starting_node(paths, &fixture.id, &info).unwrap();
        assert!(is_starting(paths, &fixture.id));
        let err = super::super::stop_workspace(env, paths, Some(&fixture.id), false, None)
            .expect_err("the node does not answer")
            .to_string();
        assert!(err.contains("has not reported a port"), "{err}");
        // It came up after all.
        std::fs::write(&port_file, format!("{port}\nlate-nonce\n")).unwrap();
        let found = super::super::storage::get_node_info(paths, &fixture.id)
            .unwrap()
            .unwrap();
        assert_eq!((found.port, found.pid), (port, pid));
        assert_eq!(found.nonce.as_deref(), Some("late-nonce"));

        super::super::stop_workspace(env, paths, Some(&fixture.id), true, None)
            .expect("stop --force finds the node");
        assert!(!is_process_alive(pid), "the node was ended");

        let _ = child.wait();
        record_unfinished_node(paths, &fixture.id, &info, &miette!("not ready in time"));
        assert!(
            !node_info_path.exists(),
            "a node that is gone is not recorded"
        );
    }

    /// BT-6908: a CLI killed before it recorded the node it started leaves the PID that
    /// the node wrote. A process that got this PID later is not that node.
    #[cfg(unix)]
    #[test]
    fn a_node_whose_start_was_cut_off_is_found_by_its_pid_file() {
        use super::super::lifecycle::WorkspaceStatus;
        use super::super::node_state::is_node_running;

        let env = &Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = crate::commands::test_support::closed_port();
        let mut child = std::process::Command::new("sleep")
            .arg("60")
            .spawn()
            .expect("spawn sleep");
        let pid = child.id();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "cut-off", port, pid);
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        for file in ["node.info", "port"] {
            remove_file_if_exists(&dir.join(file)).unwrap();
        }
        let found = || super::super::storage::get_node_info(paths, &fixture.id).unwrap();
        let date = |file: &str, time| {
            let file = std::fs::File::options().write(true).open(dir.join(file));
            file.unwrap().set_modified(time).unwrap();
        };
        std::fs::write(dir.join("pid"), pid.to_string()).unwrap();
        assert!(found().is_none(), "no start is unfinished");

        let unidentified = NodeInfo {
            node_name: beamtalk_workspace::workspace_node_name(&fixture.id),
            port: 0,
            pid: 0,
            start_time: None,
            nonce: None,
            bind_addr: Some("127.0.0.1".to_string()),
        };
        save_starting_node(paths, &fixture.id, &unidentified).unwrap();
        let earlier = std::time::SystemTime::now() - Duration::from_hours(1);
        date("pid", earlier);
        assert!(found().is_none(), "the process is younger than the file");

        date("pid", std::time::SystemTime::now());
        let node = found().expect("found by its PID file");
        assert_eq!((node.pid, node.port), (pid, 0));
        assert_eq!(node.bind_addr, unidentified.bind_addr);

        let status = || {
            super::super::lifecycle::workspace_status(paths, Some(&fixture.id))
                .unwrap()
                .status
        };
        let refusal = || {
            super::super::unresponsive_node_error(paths, &fixture.id, &found().unwrap())
                .unwrap()
                .to_string()
        };
        assert_eq!(status(), WorkspaceStatus::Starting);
        assert!(refusal().contains(&format!("(PID {pid}) that is still starting")));
        assert!(refusal().contains("--force"));

        // Its port opens before its application is up.
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let port = listener.local_addr().unwrap().port();
        std::fs::write(dir.join("port"), format!("{port}\nnonce\n")).unwrap();
        assert_eq!(status(), WorkspaceStatus::Starting);
        assert!(!is_node_running(
            paths,
            &found().unwrap(),
            Some(&fixture.id)
        ));
        // The node said that its start failed, but goes on.
        let said = dir.join(startup_report::STATUS_FILE);
        std::fs::write(&said, "crash").unwrap();
        assert_eq!(status(), WorkspaceStatus::Unresponsive);
        assert!(refusal().contains("is still running but failed to start"));
        std::fs::remove_file(&said).unwrap();
        // The start began longer ago than it may take.
        date(STARTING_FILE, earlier);
        assert_eq!(status(), WorkspaceStatus::Unresponsive);
        assert!(refusal().contains("has not finished starting"));

        std::fs::write(&said, "ok").unwrap();
        assert_eq!(status(), WorkspaceStatus::Running);
        drop(listener);
        assert!(refusal().contains("does not answer"));
        super::super::stop_workspace(env, paths, Some(&fixture.id), true, None)
            .expect("stop --force finds the node");
        assert!(!is_process_alive(pid), "the node was ended");
        let _ = child.wait();
    }

    // --- ws_health_delay_ms ---

    #[test]
    fn ws_health_delay_starts_at_base_probe_delay() {
        assert_eq!(ws_health_delay_ms(0), READINESS_PROBE_DELAY_MS);
        assert_eq!(ws_health_delay_ms(9), READINESS_PROBE_DELAY_MS);
    }

    #[test]
    fn ws_health_delay_doubles_every_ten_attempts() {
        assert_eq!(ws_health_delay_ms(10), READINESS_PROBE_DELAY_MS * 2);
        assert_eq!(ws_health_delay_ms(19), READINESS_PROBE_DELAY_MS * 2);
        assert_eq!(ws_health_delay_ms(20), READINESS_PROBE_DELAY_MS * 4);
    }

    #[test]
    fn ws_health_delay_caps_at_max_delay() {
        // Far enough along that doubling would blow past the cap.
        assert_eq!(ws_health_delay_ms(1000), WS_HEALTH_MAX_DELAY_MS);
        // Confirm the cap doesn't overflow even for pathologically large attempts.
        assert_eq!(ws_health_delay_ms(usize::MAX), WS_HEALTH_MAX_DELAY_MS);
    }

    // --- ws_err_detail ---

    #[test]
    fn ws_err_detail_empty_when_no_error_recorded() {
        assert_eq!(ws_err_detail(None), "");
    }

    #[test]
    fn ws_err_detail_formats_recorded_error() {
        assert_eq!(
            ws_err_detail(Some("connection refused")),
            " Last WebSocket error: connection refused."
        );
    }

    // --- build_workspace_eval_cmd ---

    #[test]
    fn build_workspace_eval_cmd_includes_all_workspace_parameters() {
        let cmd = build_workspace_eval_cmd(
            &["permit", "taken"].map(|ext| format!("/ws/node.{ext}")),
            "/ws/pid",
            "/ws/startup.log",
            "my-workspace",
            "/home/user/project",
            9000,
            "{127,0,0,1}",
            true,
            14400,
            "info",
            "",
            "",
        );

        let permit = cmd
            .find(r#"take_permit("/ws/node.permit", "/ws/node.taken", "/ws/pid")"#)
            .expect("the node takes its permit, which writes its PID");
        assert!(
            permit < cmd.find("ensure_all_started").unwrap(),
            "a node without a permit must not start anything"
        );
        assert!(cmd.contains("my-workspace"));
        assert!(cmd.contains("/home/user/project"));
        assert!(cmd.contains("mode => workspace"));
        assert!(cmd.contains("tcp_port => 9000"));
        assert!(cmd.contains("bind_addr => {127,0,0,1}"));
        assert!(cmd.contains("auto_cleanup => true"));
        assert!(cmd.contains("max_idle_seconds => 14400"));
        assert!(cmd.contains("log_level, info"));
        assert!(cmd.contains("/ws/startup.log"));
        // The whole sequence must be wrapped in try/catch so a crash writes
        // startup.log instead of being silently swallowed by -detached.
        assert!(cmd.starts_with("try "));
        assert!(cmd.contains("catch C___:R___:S___"));
    }

    #[test]
    fn build_workspace_eval_cmd_includes_optional_fragments_when_present() {
        let cmd = build_workspace_eval_cmd(
            &["permit", "taken"].map(|ext| format!("/ws/node.{ext}")),
            "/ws/pid",
            "/ws/startup.log",
            "ws2",
            "/proj",
            0,
            "any",
            false,
            3600,
            "warning",
            "beamtalk_package:set_root_package(<<\"my_pkg\">>), ",
            "ok = beamtalk_workspace_application:boot(my_application), ",
        );

        assert!(cmd.contains("auto_cleanup => false"));
        let boot_pos = cmd.find("boot(my_application)").unwrap();
        let root_pos = cmd.find("set_root_package").unwrap();
        let sup_pos = cmd.find("beamtalk_workspace_sup:start_link").unwrap();
        assert!(
            root_pos < sup_pos,
            "root package must be recorded before the workspace starts"
        );
        assert!(
            sup_pos < boot_pos,
            "the application starts once the project's classes are registered"
        );
    }

    // --- read_pid_file ---

    #[test]
    fn read_pid_file_returns_none_for_missing_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // A workspace ID that has never been created has no `pid` file on disk.
        let result = read_pid_file(paths, "bt-3326-nonexistent-workspace-test-fixture");
        assert!(matches!(result, Ok(None)));
    }

    #[test]
    fn read_pid_file_returns_pid_for_valid_content() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "read-pid-valid", 0, 1);
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        std::fs::write(dir.join("pid"), "12345\n").unwrap();

        assert_eq!(read_pid_file(paths, &fixture.id).unwrap(), Some(12345));
    }

    #[test]
    fn read_pid_file_treats_zero_as_sentinel_for_no_pid() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // 0 is the "PID unavailable" sentinel used by force-kill flows, not a
        // real PID — must come back as None like a missing file, not Some(0).
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "read-pid-zero", 0, 1);
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        std::fs::write(dir.join("pid"), "0").unwrap();

        assert_eq!(read_pid_file(paths, &fixture.id).unwrap(), None);
    }

    #[test]
    fn read_pid_file_returns_none_for_unparseable_content() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "read-pid-garbage", 0, 1);
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        std::fs::write(dir.join("pid"), "not-a-pid").unwrap();

        assert_eq!(read_pid_file(paths, &fixture.id).unwrap(), None);
    }

    // --- prepare_workspace_paths ---

    fn base_workspace_config() -> crate::commands::workspace::WorkspaceConfig<'static> {
        crate::commands::workspace::WorkspaceConfig {
            port: 0,
            bind_addr: None,
            auto_cleanup: true,
            max_idle_seconds: None,
            log_level: "info",
            otp_app_name: None,
            root_package: None,
            hex_dep_names: &[],
            application: beamtalk_cli::repl_startup::ApplicationStart::Optional,
            caller_env: false,
            pass_env: &[],
        }
    }

    #[test]
    fn prepare_workspace_paths_uses_explicit_idle_timeout_over_default() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "prep-paths-explicit-idle",
            0,
            1,
        );
        let mut config = base_workspace_config();
        config.max_idle_seconds = Some(120);

        let (eval_cmd, _project_path, _permit) =
            prepare_workspace_paths(paths, &fixture.id, &config).unwrap();
        assert!(
            eval_cmd.contains("max_idle_seconds => 120"),
            "explicit max_idle_seconds must override the default: {eval_cmd}"
        );
    }

    #[test]
    // serial: BEAMTALK_WORKSPACE_TIMEOUT is read by `beamtalk_workspace::idle_timeout_seconds_from_env`, another crate that reads the process environment
    #[serial_test::serial(env_var)]
    fn prepare_workspace_paths_falls_back_to_default_idle_timeout() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "prep-paths-default-idle",
            0,
            1,
        );
        let config = base_workspace_config();

        let (eval_cmd, _project_path, _permit) =
            prepare_workspace_paths(paths, &fixture.id, &config).unwrap();
        assert!(
            eval_cmd.contains(&format!(
                "max_idle_seconds => {}",
                beamtalk_workspace::DEFAULT_IDLE_TIMEOUT_SECONDS
            )),
            "no explicit timeout or env var must fall back to the default: {eval_cmd}"
        );
    }

    #[test]
    // serial: BEAMTALK_WORKSPACE_TIMEOUT is read by `beamtalk_workspace::idle_timeout_seconds_from_env`, another crate that reads the process environment
    #[serial_test::serial(env_var)]
    fn prepare_workspace_paths_falls_back_to_env_var_idle_timeout() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "prep-paths-env-idle",
            0,
            1,
        );
        let config = base_workspace_config();

        // SAFETY: serialized via #[serial(env_var)]; removed before returning.
        unsafe { std::env::set_var("BEAMTALK_WORKSPACE_TIMEOUT", "77") };
        let result = prepare_workspace_paths(paths, &fixture.id, &config);
        // SAFETY: see above.
        unsafe { std::env::remove_var("BEAMTALK_WORKSPACE_TIMEOUT") };

        let (eval_cmd, _project_path, _permit) = result.unwrap();
        assert!(
            eval_cmd.contains("max_idle_seconds => 77"),
            "BEAMTALK_WORKSPACE_TIMEOUT must be used when no explicit arg is given: {eval_cmd}"
        );
    }

    #[test]
    fn prepare_workspace_paths_writes_starting_tombstone() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "prep-paths-tombstone",
            0,
            1,
        );
        let config = base_workspace_config();

        prepare_workspace_paths(paths, &fixture.id, &config).unwrap();

        let dir = workspace_dir(paths, &fixture.id).unwrap();
        assert!(
            dir.join("starting").exists(),
            "tombstone must be written before the caller spawns the BEAM node"
        );
    }

    #[test]
    fn prepare_workspace_paths_clears_stale_startup_log() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "prep-paths-clear-log",
            0,
            1,
        );
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        std::fs::write(dir.join("startup.log"), "stale crash from a previous run").unwrap();
        let config = base_workspace_config();

        prepare_workspace_paths(paths, &fixture.id, &config).unwrap();

        assert!(
            !dir.join("startup.log").exists(),
            "a stale startup.log must not leak into the new attempt's error reporting"
        );
    }

    #[test]
    fn prepare_workspace_paths_errors_for_unknown_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let config = base_workspace_config();
        let result = prepare_workspace_paths(paths, "__bt3401_nonexistent_ws__", &config);
        assert!(result.is_err());
    }

    // --- port_timeout_message (BT-6194) ---

    #[test]
    fn port_timeout_message_names_pid_state_and_log_tail_for_a_live_node() {
        let msg = port_timeout_message(4242, true, 60, "\nStartup log:\nboot step 7 reached");
        assert!(msg.contains("did not report its port within 60 s"), "{msg}");
        assert!(msg.contains("PID 4242"), "{msg}");
        assert!(msg.contains("still running"), "{msg}");
        assert!(msg.contains("boot step 7 reached"), "{msg}");
    }

    #[test]
    fn port_timeout_message_says_the_node_died_when_it_is_gone() {
        let msg = port_timeout_message(4242, false, 60, "\nThe startup log is empty.");
        assert!(msg.contains("no longer running"), "{msg}");
        assert!(msg.contains("startup log is empty"), "{msg}");
    }

    /// A node that never reports (its startup log is all there is): the
    /// message built from the real log file carries the *tail* of the log.
    #[test]
    fn port_timeout_message_carries_the_tail_of_a_long_startup_log() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "port-timeout-tail", 0, 1);
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        let mut log = "early noise line\n".repeat(2000);
        log.push_str("LAST-LINE-BEFORE-HANG\n");
        std::fs::write(dir.join("startup.log"), log).unwrap();

        let detail = read_startup_log_content(paths, &fixture.id).expect("log has content");
        let msg = port_timeout_message(1, true, 60, &detail);

        assert!(msg.contains("LAST-LINE-BEFORE-HANG"), "tail kept: {msg}");
        assert!(msg.len() < 8192, "tail is bounded, got {} bytes", msg.len());
    }

    // --- configure_startup_logging ---

    #[test]
    fn configure_startup_logging_enables_log_file_and_sets_kernel_logger_arg() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let fixture =
            crate::commands::test_support::WorkspaceFixture::new(paths, "startup-logging-ok", 0, 1);
        let mut cmd = std::process::Command::new("true");

        let (log_path, enabled) = configure_startup_logging(paths, &mut cmd, &fixture.id).unwrap();

        assert!(enabled, "opening a fresh startup.log must succeed");
        assert_eq!(
            log_path,
            workspace_dir(paths, &fixture.id)
                .unwrap()
                .join("startup.log")
        );
        let args: Vec<_> = cmd.get_args().collect();
        assert!(args.contains(&std::ffi::OsStr::new("-kernel")));
        assert!(args.contains(&std::ffi::OsStr::new("logger")));
    }

    #[test]
    fn configure_startup_logging_falls_back_when_log_path_is_unwritable() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // Make `startup.log` a directory so `OpenOptions::open` fails with a
        // real IO error, exercising the non-fatal fallback branch — still
        // returns Ok with `enabled = false` rather than propagating the error.
        let fixture = crate::commands::test_support::WorkspaceFixture::new(
            paths,
            "startup-logging-fallback",
            0,
            1,
        );
        let dir = workspace_dir(paths, &fixture.id).unwrap();
        std::fs::create_dir(dir.join("startup.log")).unwrap();
        let mut cmd = std::process::Command::new("true");

        let (_log_path, enabled) = configure_startup_logging(paths, &mut cmd, &fixture.id).unwrap();

        assert!(
            !enabled,
            "an unwritable startup.log must be a non-fatal fallback, not an error"
        );
    }

    // --- wait_for_tcp_ready ---

    /// `wait_for_tcp_ready`'s success path: a live BEAM node isn't
    /// actually needed here, since the function itself only ever talks to a
    /// generic WebSocket endpoint (Phase 1 TCP connect, Phase 2 `ProtocolClient`
    /// auth + `{"op":"health"}` request) — `spawn_auth_ok_server`'s fake server
    /// speaks the same wire protocol. `pid` is this test's own process ID, so
    /// `is_process_alive` never trips the crash-detection branches.
    #[test]
    fn wait_for_tcp_ready_succeeds_against_a_healthy_fake_server() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let port = crate::commands::test_support::spawn_auth_ok_server(|_req, ws| {
            let _ = ws.send(tungstenite::Message::Text(
                serde_json::json!({"op": "health-ok"}).to_string().into(),
            ));
        });

        wait_for(paths, port)
            .expect("wait_for_tcp_ready should succeed against a healthy fake server");
    }

    fn wait_for(paths: &BeamtalkPaths, port: u16) -> Result<()> {
        let node_info = NodeInfo {
            node_name: "wait-ready-test@localhost".to_string(),
            port,
            pid: std::process::id(),
            start_time: None,
            nonce: None,
            bind_addr: None,
        };
        let slow = &mut SlowStart::new();
        wait_for_tcp_ready(
            paths,
            "wait-ready-test",
            &node_info,
            "test-cookie",
            None,
            slow,
        )
    }

    /// BT-7352: a node of another version was asked 60 times, over a minute.
    #[test]
    fn wait_for_tcp_ready_ends_at_the_first_version_mismatch() {
        use crate::commands::test_support::{OTHER_VERSION, spawn_counting_auth_error_server};

        let home = crate::commands::test_support::TestHome::new();
        let (port, refused) = spawn_counting_auth_error_server(OTHER_VERSION);
        let error = wait_for(home.paths(), port).expect_err("the node is of another version");
        assert!(error.is::<OtherVersion>(), "{error}");
        let error = error.to_string();
        assert!(error.contains("0.0.0-stale"), "{error}");
        assert!(!error.contains("workspace stop"), "{error}");
        assert_eq!(refused.load(std::sync::atomic::Ordering::SeqCst), 1);
    }

    /// BT-7416: a command uses a workspace of another build, but starts none.
    #[test]
    fn wait_for_tcp_ready_refuses_a_started_node_of_another_build() {
        use beamtalk_repl_protocol::test_versions::{OTHER_BUILD, other_build_versions};
        let home = crate::commands::test_support::TestHome::new();
        let port = crate::commands::test_support::spawn_auth_ok_server_of(
            Some(other_build_versions()),
            |_, _| {},
        );
        let error = wait_for(home.paths(), port).expect_err("the node is of another build");
        assert!(error.is::<OtherVersion>(), "{error}");
        assert!(error.to_string().contains(OTHER_BUILD), "{error}");
    }
}
