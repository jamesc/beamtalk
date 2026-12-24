// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Node liveness queries for workspace BEAM nodes.
//!
//! Owns all "what state is this node in?" queries: OS liveness checks,
//! port-file nonce checks and TCP liveness probes. Isolating these
//! here makes `is_node_running` testable without spawning processes and
//! puts the OS-specific liveness probing code in one auditable place.
//!
//! **DDD Context:** CLI

use super::process::{is_starting, start_failed, start_unfinished};
use super::storage::{NodeInfo, read_port_file};
use beamtalk_cli::env::BeamtalkPaths;
use std::net::TcpStream;
use std::time::Duration;

/// TCP connect timeout in milliseconds.
pub(super) const TCP_CONNECT_TIMEOUT_MS: u64 = 2000;

/// TCP read timeout in milliseconds.
pub(super) const TCP_READ_TIMEOUT_MS: u64 = 5000;

/// Initial delay before first PID discovery attempt in milliseconds.
///
/// With PID-file discovery (vs the old sysinfo process-list scanning), the file
/// appears as soon as the BEAM VM starts its eval command — before OTP apps load.
/// 500ms is enough for `-detached` fork + exec + VM boot on most systems.
pub(super) const PID_DISCOVERY_INITIAL_DELAY_MS: u64 = 500;

/// Delay between PID discovery retry attempts in milliseconds.
pub(super) const PID_DISCOVERY_RETRY_DELAY_MS: u64 = 500;

/// Maximum number of PID discovery attempts.
/// Total worst-case: 500ms initial + 59 × 500ms = 30.0s.
/// The higher budget accommodates loaded CI runners where concurrent workspace
/// starts cause resource contention that slows BEAM VM boot.
pub(super) const PID_DISCOVERY_MAX_RETRIES: usize = 60;

/// Whether the node of a workspace is up and can be used: it answers on its port
/// ([`answers_on_port`]), and its start has finished ([`start_unfinished`]).
///
/// The latter needs `workspace_id`.
pub fn is_node_running(paths: &BeamtalkPaths, info: &NodeInfo, workspace_id: Option<&str>) -> bool {
    !workspace_id.is_some_and(|id| start_unfinished(paths, id))
        && answers_on_port(paths, info, workspace_id)
}

/// Check if a BEAM node is actually running (handle stale node.info files).
///
/// Uses a lightweight TCP connect probe (cross-platform) to verify the
/// workspace port is listening. If the workspace has a nonce, validates it
/// against the port file nonce to detect stale entries (PID reuse after crash).
///
/// When `workspace_id` is `Some`, the port file is read directly from the
/// workspace directory (O(1)). When `None`, all workspace directories are
/// scanned to find a matching port file (O(N) fallback for callers that do
/// not have the workspace ID available).
pub(super) fn answers_on_port(
    paths: &BeamtalkPaths,
    info: &NodeInfo,
    workspace_id: Option<&str>,
) -> bool {
    let host = info.connect_host();
    let addr = format!("{host}:{}", info.port);
    let Ok(addr) = addr.parse::<std::net::SocketAddr>() else {
        return false;
    };

    // Lightweight connect-only probe — if the port is listening, the node is likely alive
    if TcpStream::connect_timeout(&addr, Duration::from_millis(TCP_CONNECT_TIMEOUT_MS)).is_err() {
        return false;
    }

    // If we have a nonce, verify it against the port file for stale detection
    if let Some(ref expected_nonce) = info.nonce {
        let file_nonce = if let Some(id) = workspace_id {
            // Fast path: read port file directly from the known workspace directory.
            // Verify the port matches before using the nonce — if the port file
            // belongs to a different startup, comparing nonces is meaningless.
            match read_port_file(paths, id).ok().flatten() {
                Some((port, _)) if port != info.port => return false, // stale node.info
                Some((_, nonce)) => nonce,
                None => None,
            }
        } else {
            // Fallback: scan all workspace directories (O(N)).
            // If the workspaces root cannot be resolved, trust the TCP probe.
            super::storage::workspaces_base_dir(paths)
                .ok()
                .as_deref()
                .and_then(|root| beamtalk_workspace::read_port_file_nonce_in(root, info.port))
        };
        match file_nonce {
            Some(file_nonce) => file_nonce == *expected_nonce,
            None => true, // No port file — trust the TCP probe
        }
    } else {
        true
    }
}

/// Could a BEAM node for `workspace_id` be alive, and so be a writer of
/// `metadata.json` (BT-5055)?
///
/// Deliberately broader than [`is_node_running`], which asks "can I talk to
/// it": a hung node, or one still booting before it listens, fails the TCP
/// probe but can still persist `metadata.json` at any moment, and
/// `terminate/2` of a stopping node persists it one last time. So a node
/// counts as live when its recorded PID is alive **and** still the process
/// that was started (`start_time` identity, PID-reuse safe), or when the
/// port probe succeeds. Never blocks on the node: one bounded TCP connect
/// plus a PID lookup.
///
/// Errs towards "live": an unreadable `node.info` that is not simply absent
/// is treated as live, because the cost of a wrong "live" is a skipped or
/// refused CLI write (retried later), while the cost of a wrong "stopped" is
/// a lost update.
pub fn workspace_node_may_be_live(paths: &BeamtalkPaths, workspace_id: &str) -> bool {
    let info = match super::storage::get_node_info(paths, workspace_id) {
        Ok(Some(info)) => info,
        Ok(None) => return false,
        Err(_) => return true,
    };
    if answers_on_port(paths, &info, Some(workspace_id)) {
        return true;
    }
    is_process_alive(info.pid)
        && beamtalk_workspace::pid_liveness::still_same_process(info.pid, info.start_time)
}

/// Whether the process `info` records is still that process: alive, and
/// with the recorded start time (PID-reuse safe). `false` when the PID or
/// its start time is unknown, since an unidentified PID proves nothing.
/// With [`is_node_running`] false this means the node is hung (BT-5401's
/// `unresponsive`), not dead (`stale`).
pub(super) fn recorded_process_alive(info: &NodeInfo) -> bool {
    info.pid != 0
        && info.start_time.is_some()
        && is_process_alive(info.pid)
        && beamtalk_workspace::pid_liveness::still_same_process(info.pid, info.start_time)
}

/// The error for a workspace whose node does not answer although its process
/// is still running ([`recorded_process_alive`]); `None` when that process is
/// gone or cannot be identified. Such a node is neither "not running" nor
/// stale, so no command may say so or delete its `node.info`, which is all
/// that `stop --force` knows it by (BT-6894).
pub fn unresponsive_node_error(
    paths: &BeamtalkPaths,
    workspace_id: &str,
    info: &NodeInfo,
) -> Option<miette::Report> {
    recorded_process_alive(info).then(|| {
        if is_starting(paths, workspace_id) {
            return miette::miette!(
                "Workspace '{workspace_id}' has a node (PID {}) that is still starting. Try \
                 again in a moment, or run `beamtalk workspace stop {workspace_id} --force` to \
                 end it.",
                info.pid
            );
        }
        let problem = if start_failed(paths, workspace_id) {
            "failed to start"
        } else if start_unfinished(paths, workspace_id) {
            "has not finished starting"
        } else {
            "does not answer"
        };
        miette::miette!(
            "Workspace '{workspace_id}' has a node (PID {}) that is still running but {problem}. \
             Run `beamtalk workspace stop {workspace_id} --force` to end it, then try \
             again.",
            info.pid
        )
    })
}

/// Check whether a process is alive by PID.
///
/// Implemented in `beamtalk_workspace::pid_liveness`, which is shared with
/// `tests/cli_common` and `beamtalk-desktop-broker`.
pub(super) use beamtalk_workspace::pid_liveness::is_process_alive;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::closed_port;
    use std::net::TcpListener;
    use std::path::Path;

    /// Write a two-line port file (`PORT\nNONCE\n`) into `workspaces_root/ws_id/port`.
    fn write_port_file(workspaces_root: &Path, ws_id: &str, port: u16, nonce: Option<&str>) {
        let ws_dir = workspaces_root.join(ws_id);
        std::fs::create_dir_all(&ws_dir).unwrap();
        let content = match nonce {
            Some(n) => format!("{port}\n{n}\n"),
            None => format!("{port}\n"),
        };
        std::fs::write(ws_dir.join("port"), content).unwrap();
    }

    fn base_node_info(port: u16) -> NodeInfo {
        NodeInfo {
            node_name: "n@localhost".to_string(),
            port,
            pid: 1,
            start_time: None,
            nonce: None,
            bind_addr: None,
        }
    }

    // --- is_node_running: early-return / TCP-probe branches (no fixture needed) ---

    #[test]
    fn is_node_running_false_for_unparseable_connect_host() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `connect_host()` returns `bind_addr` verbatim for anything other than
        // "0.0.0.0"/None, so a non-IP value makes the SocketAddr parse fail —
        // the very first bail branch, before any TCP connect is attempted.
        let mut info = base_node_info(12345);
        info.bind_addr = Some("not-an-ip-address".to_string());
        assert!(!is_node_running(paths, &info, None));
    }

    #[test]
    fn is_node_running_false_when_port_not_listening() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `closed_port` never has a listener (BT-4058): no bind/drop window
        // for a parallel test to steal the port through.
        let info = base_node_info(closed_port());
        assert!(!is_node_running(paths, &info, None));
    }

    #[test]
    fn is_node_running_true_when_listening_and_no_nonce() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // No nonce means the function trusts the TCP probe alone (the final
        // `else { true }` branch) without ever touching a port file.
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();

        assert!(is_node_running(paths, &base_node_info(port), None));
        drop(listener);
    }

    // --- is_node_running: workspace_id fast path (Some(id) -> read_port_file) ---

    #[test]
    fn is_node_running_fast_path_nonce_matches() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let ws_id = format!("bt3401-node-state-match-{}", std::process::id());
        let base = super::super::storage::workspaces_base_dir(paths).unwrap();
        write_port_file(&base, &ws_id, port, Some("nonce-abc"));

        let mut info = base_node_info(port);
        info.nonce = Some("nonce-abc".to_string());
        assert!(is_node_running(paths, &info, Some(&ws_id)));

        drop(listener);
        let _ = std::fs::remove_dir_all(base.join(&ws_id));
    }

    #[test]
    fn is_node_running_fast_path_nonce_mismatch() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let ws_id = format!("bt3401-node-state-mismatch-{}", std::process::id());
        let base = super::super::storage::workspaces_base_dir(paths).unwrap();
        write_port_file(&base, &ws_id, port, Some("nonce-on-disk"));

        let mut info = base_node_info(port);
        info.nonce = Some("nonce-expected".to_string());
        assert!(
            !is_node_running(paths, &info, Some(&ws_id)),
            "mismatched nonce must be treated as a stale/different node"
        );

        drop(listener);
        let _ = std::fs::remove_dir_all(base.join(&ws_id));
    }

    #[test]
    fn is_node_running_fast_path_stale_port_in_file_returns_false() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // The port file on disk belongs to a different (newer) startup than
        // the port recorded in `info` — comparing nonces would be meaningless,
        // so this must short-circuit to false without even reading the nonce.
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let ws_id = format!("bt3401-node-state-stale-port-{}", std::process::id());
        let base = super::super::storage::workspaces_base_dir(paths).unwrap();
        write_port_file(&base, &ws_id, port.wrapping_add(1), Some("whatever"));

        let mut info = base_node_info(port);
        info.nonce = Some("whatever".to_string());
        assert!(!is_node_running(paths, &info, Some(&ws_id)));

        drop(listener);
        let _ = std::fs::remove_dir_all(base.join(&ws_id));
    }

    #[test]
    fn is_node_running_fast_path_no_port_file_trusts_probe() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // A running-but-nonce-carrying `info` with no port file at all for this
        // workspace ID (e.g. the file has not been written yet) must fall back
        // to trusting the TCP probe rather than treating "no file" as stale.
        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let ws_id = format!("bt3401-node-state-no-port-file-{}", std::process::id());
        let base = super::super::storage::workspaces_base_dir(paths).unwrap();
        std::fs::create_dir_all(base.join(&ws_id)).unwrap();

        let mut info = base_node_info(port);
        info.nonce = Some("whatever".to_string());
        assert!(is_node_running(paths, &info, Some(&ws_id)));

        drop(listener);
        let _ = std::fs::remove_dir_all(base.join(&ws_id));
    }

    // --- is_node_running: workspace_id None -> workspaces_base_dir() scan fallback ---

    #[test]
    fn is_node_running_none_fallback_scans_workspaces_base_dir() {
        // A `BeamtalkPaths` rooted in this test's own temp directory: unlike
        // every other test in this file, this one exercises the O(N)
        // `read_port_file_nonce` scan, which walks *every* subdirectory of
        // `workspaces_base_dir()` and returns on the first `port` file whose
        // recorded port matches — it does not check which workspace ID that
        // file belongs to. Against a shared tree, if another concurrently
        // running test's OS-assigned ephemeral port happened to match this
        // test's port before this test's own directory was reached in listing
        // order, the scan would match that unrelated entry (with a different
        // nonce) instead and `is_node_running` would return `false` — a
        // directory-listing-order race that widened under the heavily loaded
        // parallel execution seen on macOS CI runners. A fresh, exclusive temp
        // directory means no other test's entries can ever be present during
        // the scan. Every test now has such a home, so none shares a tree.
        let tmp = tempfile::TempDir::new().unwrap();
        let home_paths = BeamtalkPaths::for_root(tmp.path());
        let paths = &home_paths;

        let listener = TcpListener::bind("127.0.0.1:0").expect("bind");
        let port = listener.local_addr().expect("local_addr").port();
        let ws_id = format!("bt3401-node-state-fallback-{}", std::process::id());
        let base = super::super::storage::workspaces_base_dir(paths).unwrap();
        write_port_file(&base, &ws_id, port, Some("fallback-nonce"));

        let mut info = base_node_info(port);
        info.nonce = Some("fallback-nonce".to_string());
        // workspace_id is None: exercises the O(N) `workspaces_base_dir` scan
        // fallback rather than the fast per-workspace `read_port_file` path.
        assert!(is_node_running(paths, &info, None));

        drop(listener);
    }
}
