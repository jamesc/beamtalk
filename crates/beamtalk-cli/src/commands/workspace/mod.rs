// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Workspace management for persistent BEAM nodes.
//!
//! Workspaces are long-running BEAM nodes that survive REPL disconnects,
//! allowing actors and state to persist across sessions.
//!
//! # Architecture (from ADR 0004)
//!
//! ```text
//! ┌──────────────────────────────────────────────────────────┐
//! │ Workspace: my-feature (detached BEAM node)               │
//! │ Node: beamtalk_workspace_abc123@localhost                │
//! │ Port: OS-assigned  Cookie: ~/.beamtalk/workspaces/abc123/cookie│
//! │                                                           │
//! │   beamtalk_workspace_sup                                 │
//! │     ├─ beamtalk_repl           (TCP server + eval)       │
//! │     ├─ beamtalk_workspace_meta                           │
//! │     ├─ beamtalk_idle_monitor                             │
//! │     └─ beamtalk_session_sup                              │
//! └──────────────────────────────────────────────────────────┘
//! ```
//!
//! # Directory Structure
//!
//! ```text
//! ~/.beamtalk/
//! └── workspaces/
//!     └── abc123/              # Workspace ID (hash of project path)
//!         ├── cookie           # Erlang cookie (chmod 600)
//!         ├── node.info        # Node name, port, PID
//!         ├── starts/          # One record per start that is under way
//!         └── metadata.json    # Project path, created_at
//! ```
//!
//! # Usage
//!
//! ```bash
//! beamtalk workspace create my-feature  # Create new workspace
//! beamtalk workspace list               # List workspaces
//! beamtalk workspace stop my-feature    # Stop workspace
//! beamtalk repl                         # Auto-detect/create workspace
//! ```

/// The application of the project in a workspace: options, and what to say of it.
pub(crate) mod application;
/// CLI subcommands for workspace management (`workspace list`, `workspace stop`, etc.).
pub mod cli;
/// A short-lived hidden node that calls into a running workspace.
pub(crate) mod client;
/// Project root discovery and workspace auto-detection.
/// epmd client: TCP NAMES_REQ protocol, deregistration polling, conflict detection.
mod epmd;
/// Workspace lifecycle operations: create, start, list, status.
pub(crate) mod lifecycle;
/// Node liveness queries: OS process checks, port-file nonce validation, health probes.
mod node_state;
/// Start the workspace node as a process that is not a descendant of the CLI.
mod orphan;
/// A workspace that runs already and is of another build.
mod other_build;
/// The permit that a node needs to boot.
mod permit;
/// Workspace node startup sequence.
mod process;
/// Workspace shutdown orchestration: graceful TCP shutdown, force-kill, exit polling.
mod shutdown;
/// BEAM node command construction for workspace startup.
mod startup_command;
mod startup_report;
/// File I/O operations for workspace metadata, cookies, and node information.
pub mod storage;

pub use lifecycle::{
    ProjectStart, create_workspace, get_or_start_workspace, list_workspaces, prune_workspaces,
    workspace_status,
};
pub use node_state::{is_node_running, unresponsive_node_error};
pub use orphan::run_spawn_orphan;
pub(crate) use other_build::{
    OwnBuild, claim_project_to_compile, compile_beside_other_builds, other_build_beside,
};
pub use shutdown::stop_workspace;
pub use startup_report::{Ending, StartupEnded};
pub use storage::{get_node_info, get_workspace_metadata, read_workspace_cookie, workspace_exists};

/// Shared configuration parameters for workspace startup.
///
/// Consolidates the cohesive set of parameters that flow through
/// `get_or_start_workspace` → `start_detached_node` → `build_workspace_eval_cmd`
/// and into the REPL's `start_beam_node`. Eliminates `clippy::too_many_arguments`
/// suppressions on those functions.
#[derive(Debug, Clone)]
pub struct WorkspaceConfig<'a> {
    /// TCP port for the workspace WebSocket server (0 = OS-assigned).
    pub port: u16,
    /// Network bind address for the WebSocket server.
    pub bind_addr: Option<std::net::Ipv4Addr>,
    /// Whether the workspace should auto-stop when all clients disconnect.
    pub auto_cleanup: bool,
    /// Maximum idle seconds before auto-stop (None = use environment or default).
    pub max_idle_seconds: Option<u64>,
    /// OTP logger level for the workspace node.
    pub log_level: &'a str,
    /// OTP application to start after workspace bootstrap (e.g. project app).
    pub otp_app_name: Option<&'a str>,
    /// Whether that application is started, and what its failure means.
    pub application: beamtalk_cli::repl_startup::ApplicationStart,
    /// The program's root package (from the Rust-parsed manifest), recorded as
    /// the `root_package` runtime fact before the workspace starts (BT-3651).
    pub root_package: Option<&'a str>,
    /// Hex dependency names whose OTP apps should be started before the project app.
    pub hex_dep_names: &'a [String],
    /// Give a newly started node this process's whole environment, less the
    /// variables that would change how it boots
    /// ([`startup_command::is_node_boot_var`]), instead of the usual
    /// allowlist. `beamtalk run .` sets it: the service is the user's own
    /// program, configured the usual way (`PORT=8080 beamtalk run .`), as a
    /// script run already is (BT-5389). Has no effect on a workspace that is
    /// already running.
    pub caller_env: bool,
    /// Without `caller_env`: names of variables of this process that a newly
    /// started node gets besides the allowlist, because the person asked for
    /// each (`--env`, BT-7373).
    pub pass_env: &'a [String],
}

/// Resolve a workspace ID from a project path and optional name.
///
/// Convenience wrapper around [`workspace_id_for`] for callers
/// that already have a project path.
pub fn workspace_id_for_project(
    project_path: &std::path::Path,
    workspace_name: Option<&str>,
) -> miette::Result<String> {
    storage::workspace_id_for(project_path, workspace_name)
}

#[cfg(test)]
mod tests {
    use super::epmd::wait_for_epmd_deregistration;
    use super::lifecycle::{
        WorkspaceKind, WorkspaceStatus, find_workspace_by_project_path, resolve_workspace_id,
    };
    use super::process::start_detached_node;
    use super::shutdown::{force_kill_process, wait_for_workspace_exit};
    #[cfg(target_os = "linux")]
    use super::storage::read_proc_start_time;
    use super::storage::{
        NodeInfo, WorkspaceMetadata, cleanup_stale_node_info, generate_cookie, mark_unused,
        mark_used, read_port_file, read_workspace_cookie, save_node_info, save_workspace_cookie,
        save_workspace_metadata, validate_workspace_name, workspace_dir, workspace_id_for,
        workspace_lockfile_path,
    };
    use super::*;
    use beamtalk_cli::env::{BeamtalkPaths, Env};
    use serial_test::serial;
    use std::fs;
    use std::path::{Path, PathBuf};

    /// Helper to create a unique test workspace ID and clean up after. It
    /// lives under the test's own `TestHome`, so it shares nothing with a
    /// concurrent test.
    struct TestWorkspace {
        id: String,
        paths: BeamtalkPaths,
    }

    impl TestWorkspace {
        fn new(paths: &BeamtalkPaths, prefix: &str) -> Self {
            let id = format!("{prefix}_{}", std::process::id());
            Self {
                id,
                paths: paths.clone(),
            }
        }

        fn dir(&self) -> PathBuf {
            workspace_dir(&self.paths, &self.id).unwrap()
        }
    }

    impl Drop for TestWorkspace {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(self.dir());
            // Clean up lockfile created by acquire_workspace_lock
            if let Ok(lock) = workspace_lockfile_path(&self.paths, &self.id) {
                let _ = fs::remove_file(lock);
            }
        }
    }

    #[test]
    fn test_workspace_id_for_explicit_name() {
        let path = crate::commands::test_support::stable_project_dir();
        let id = workspace_id_for(&path, Some("my_workspace-1")).unwrap();
        assert_eq!(id, "my_workspace-1");
    }

    #[test]
    fn test_workspace_id_for_invalid_name() {
        let path = crate::commands::test_support::stable_project_dir();
        assert!(workspace_id_for(&path, Some("bad/name")).is_err());
        assert!(workspace_id_for(&path, Some("")).is_err());
        assert!(workspace_id_for(&path, Some("has space")).is_err());
        assert!(workspace_id_for(&path, Some("has.dot")).is_err());
        // Whitespace-only names should be rejected
        assert!(workspace_id_for(&path, Some("   ")).is_err());
        assert!(workspace_id_for(&path, Some("\t")).is_err());
    }

    #[test]
    fn test_validate_workspace_name_valid_cases() {
        assert!(validate_workspace_name("myws").is_ok());
        assert!(validate_workspace_name("my-ws").is_ok());
        assert!(validate_workspace_name("my_ws").is_ok());
        assert!(validate_workspace_name("my-ws_123").is_ok());
        assert!(validate_workspace_name("a").is_ok());
        assert!(validate_workspace_name("12345").is_ok());
    }

    #[test]
    fn test_validate_workspace_name_invalid_cases() {
        assert!(validate_workspace_name("").is_err());
        assert!(validate_workspace_name("workspäce").is_err());
        assert!(validate_workspace_name("has space").is_err());
        assert!(validate_workspace_name("has.dot").is_err());
        assert!(validate_workspace_name("has/slash").is_err());
        assert!(validate_workspace_name("ws!@#").is_err());
    }

    #[test]
    fn test_validate_workspace_name_boundary_long_name() {
        let long_name = "a".repeat(256);
        // Very long names are valid per the current implementation (only charset is checked)
        assert!(validate_workspace_name(&long_name).is_ok());
    }

    #[test]
    fn test_workspace_id_for_none_uses_hash() {
        let path = crate::commands::test_support::stable_project_dir();
        let id = workspace_id_for(&path, None).unwrap();
        assert_eq!(id.len(), 12, "ID via hash path should be 12 hex chars");
        assert!(
            id.chars().all(|c| c.is_ascii_hexdigit()),
            "ID should be hex"
        );
    }

    #[test]
    fn test_generate_cookie_length() {
        let cookie = generate_cookie();
        assert_eq!(
            cookie.len(),
            32,
            "Cookie should be 32 chars (24 bytes base64)"
        );
    }

    #[test]
    fn test_generate_cookie_randomness() {
        let c1 = generate_cookie();
        let c2 = generate_cookie();
        assert_ne!(c1, c2, "Cookies should be random");
    }

    #[test]
    fn test_generate_cookie_is_args_file_safe() {
        // A cookie passed via `-args_file` as `-setcookie <cookie>` must not be
        // mistaken for a VM flag, or the node boots with the wrong cookie and
        // every WebSocket auth fails with "Invalid cookie". Run enough
        // iterations to exercise the ~1.5% leading-`-` reroll path.
        for _ in 0..5_000 {
            let cookie = generate_cookie();
            // The live guard: URL-safe base64 can begin with `-`, which the
            // args-file reader treats as a flag prefix. The reroll must prevent it.
            assert!(
                !cookie.starts_with('-'),
                "cookie must not start with '-' (args_file flag prefix): {cookie:?}"
            );
            // Tripwire: `+`/`/` are impossible under URL-safe base64 today, but
            // would reintroduce the original parsing bug if the encoding were ever
            // swapped back to standard base64. Fail loudly if that regresses.
            assert!(
                !cookie.contains('+') && !cookie.contains('/'),
                "cookie encoding must stay args_file-safe (no '+' or '/'): {cookie:?}"
            );
        }
    }

    #[test]
    fn test_workspace_dir_contains_id() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let dir = workspace_dir(paths, "test-ws-123").unwrap();
        assert!(dir.ends_with("workspaces/test-ws-123"));
    }

    #[test]
    fn test_save_and_read_workspace_metadata() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "meta_rt");
        let project_path = std::env::temp_dir().join("test-project");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: project_path.clone(),
            created_at: 1_000_000,
        };

        save_workspace_metadata(paths, &metadata).unwrap();
        let loaded = get_workspace_metadata(paths, &ws.id).unwrap();

        assert_eq!(loaded.workspace_id, ws.id);
        assert_eq!(loaded.project_path, project_path);
        assert_eq!(loaded.created_at, 1_000_000);
    }

    #[test]
    fn test_save_and_read_cookie() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "cookie_rt");
        fs::create_dir_all(ws.dir()).unwrap();

        save_workspace_cookie(paths, &ws.id, "secret-cookie-123").unwrap();
        let cookie = read_workspace_cookie(paths, &ws.id).unwrap();
        assert_eq!(cookie, "secret-cookie-123");

        // Verify permissions (unix only)
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let cookie_path = ws.dir().join("cookie");
            let mode = fs::metadata(&cookie_path).unwrap().permissions().mode();
            assert_eq!(mode & 0o777, 0o600, "Cookie should be owner-only");
        }
    }

    /// Verify cookie file is created with 0600 permissions atomically
    /// (no TOCTOU race where file is briefly world-readable).
    #[cfg(unix)]
    #[test]
    fn test_cookie_permissions_atomic_at_creation() {
        use std::os::unix::fs::PermissionsExt;
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let ws = TestWorkspace::new(paths, "cookie_atomic");
        fs::create_dir_all(ws.dir()).unwrap();

        save_workspace_cookie(paths, &ws.id, "atomic-test-cookie").unwrap();

        let cookie_path = ws.dir().join("cookie");
        let mode = fs::metadata(&cookie_path).unwrap().permissions().mode();
        assert_eq!(
            mode & 0o777,
            0o600,
            "Cookie must be created with 0600 permissions (no race window)"
        );

        // Overwriting an existing cookie should also preserve permissions
        save_workspace_cookie(paths, &ws.id, "updated-cookie").unwrap();
        let mode = fs::metadata(&cookie_path).unwrap().permissions().mode();
        assert_eq!(
            mode & 0o777,
            0o600,
            "Overwritten cookie must retain 0600 permissions"
        );

        let content = fs::read_to_string(&cookie_path).unwrap();
        assert_eq!(content, "updated-cookie");
    }

    /// Verify that overwriting a cookie file that already has insecure
    /// permissions (e.g. 0644 from an older version) tightens it to 0600.
    #[cfg(unix)]
    #[test]
    fn test_cookie_tightens_insecure_existing_permissions() {
        use std::os::unix::fs::PermissionsExt;
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let ws = TestWorkspace::new(paths, "cookie_tighten");
        fs::create_dir_all(ws.dir()).unwrap();

        // Pre-create cookie with insecure permissions (simulates older version)
        let cookie_path = ws.dir().join("cookie");
        fs::write(&cookie_path, "old-insecure-cookie").unwrap();
        fs::set_permissions(&cookie_path, fs::Permissions::from_mode(0o644)).unwrap();
        let mode = fs::metadata(&cookie_path).unwrap().permissions().mode();
        assert_eq!(mode & 0o777, 0o644, "Precondition: cookie should be 0644");

        // save_workspace_cookie must tighten permissions back to 0600
        save_workspace_cookie(paths, &ws.id, "new-secure-cookie").unwrap();
        let mode = fs::metadata(&cookie_path).unwrap().permissions().mode();
        assert_eq!(
            mode & 0o777,
            0o600,
            "Overwriting insecure cookie must tighten permissions to 0600"
        );

        let content = fs::read_to_string(&cookie_path).unwrap();
        assert_eq!(content, "new-secure-cookie");
    }

    #[test]
    fn test_save_and_read_node_info() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "nodeinfo_rt");
        fs::create_dir_all(ws.dir()).unwrap();

        let info = NodeInfo {
            node_name: "beamtalk_test@localhost".to_string(),
            port: 9999,
            pid: 12345,
            start_time: Some(987_654),
            nonce: None,
            bind_addr: None,
        };

        save_node_info(paths, &ws.id, &info).unwrap();
        let loaded = get_node_info(paths, &ws.id).unwrap().unwrap();

        assert_eq!(loaded.node_name, "beamtalk_test@localhost");
        assert_eq!(loaded.port, 9999);
        assert_eq!(loaded.pid, 12345);
        assert_eq!(loaded.start_time, Some(987_654));
    }

    #[test]
    fn test_get_node_info_returns_none_when_missing() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "nodeinfo_missing");
        fs::create_dir_all(ws.dir()).unwrap();

        let result = get_node_info(paths, &ws.id).unwrap();
        assert!(result.is_none());
    }

    #[test]
    fn test_workspace_exists_true_after_creation() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "exists_true");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: std::env::temp_dir().join("test"),
            created_at: 1_000_000,
        };
        save_workspace_metadata(paths, &metadata).unwrap();

        assert!(workspace_exists(paths, &ws.id).unwrap());
    }

    #[test]
    fn test_workspace_exists_false_when_absent() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        assert!(!workspace_exists(paths, "nonexistent_ws_12345").unwrap());
    }

    #[test]
    fn test_cleanup_stale_node_info_removes_file() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "cleanup_test");
        fs::create_dir_all(ws.dir()).unwrap();

        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8888,
            pid: 99999,
            start_time: None,
            nonce: None,
            bind_addr: None,
        };
        save_node_info(paths, &ws.id, &info).unwrap();
        assert!(ws.dir().join("node.info").exists());

        cleanup_stale_node_info(paths, &ws.id).unwrap();
        assert!(!ws.dir().join("node.info").exists());
    }

    #[test]
    fn test_cleanup_stale_node_info_noop_when_missing() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "cleanup_noop");
        fs::create_dir_all(ws.dir()).unwrap();

        // Should not error when file doesn't exist
        cleanup_stale_node_info(paths, &ws.id).unwrap();
    }

    #[test]
    fn test_create_workspace_creates_files() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "create_test");
        let project_path = crate::commands::test_support::stable_project_dir();

        let metadata = create_workspace(env, paths, &project_path, Some(&ws.id)).unwrap();
        assert_eq!(metadata.workspace_id, ws.id);
        assert!(ws.dir().join("metadata.json").exists());
        assert!(ws.dir().join("cookie").exists());
    }

    #[test]
    fn test_create_workspace_idempotent() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "create_idem");
        let project_path = crate::commands::test_support::stable_project_dir();

        let m1 = create_workspace(env, paths, &project_path, Some(&ws.id)).unwrap();
        let m2 = create_workspace(env, paths, &project_path, Some(&ws.id)).unwrap();
        assert_eq!(m1.workspace_id, m2.workspace_id);
        assert_eq!(m1.created_at, m2.created_at);
    }

    #[test]
    fn test_is_node_running_false_for_fake_pid() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let info = NodeInfo {
            node_name: "fake@localhost".to_string(),
            port: 1,
            pid: u32::MAX, // Very unlikely to be a real PID
            start_time: None,
            nonce: None,
            bind_addr: None,
        };
        assert!(!is_node_running(paths, &info, None));
    }

    #[test]
    fn test_is_node_running_false_for_non_beam_pid_even_with_start_time() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // PID 1 typically belongs to init/systemd and is not a BEAM process.
        // This test verifies that a non-BEAM PID is treated as "not running"
        // even if a start_time is present. Comprehensive PID reuse detection,
        // where a reused PID has a mismatched start_time, requires integration
        // tests with actual BEAM processes.
        let info = NodeInfo {
            node_name: "stale@localhost".to_string(),
            port: 1,
            pid: 1, // PID 1 exists but is init, not BEAM
            start_time: Some(999_999_999),
            nonce: None,
            bind_addr: None,
        };
        assert!(!is_node_running(paths, &info, None));
    }

    #[test]
    fn test_is_node_running_false_for_fake_pid_with_start_time() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let info = NodeInfo {
            node_name: "fake@localhost".to_string(),
            port: 1,
            pid: u32::MAX,
            start_time: Some(12345),
            nonce: None,
            bind_addr: None,
        };
        // PID doesn't exist at all
        assert!(!is_node_running(paths, &info, None));
    }

    #[test]
    fn test_node_info_backward_compat_without_start_time() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // Old node.info format: no start_time field
        let ws = TestWorkspace::new(paths, "compat_test");
        fs::create_dir_all(ws.dir()).unwrap();

        let old_json = r#"{"node_name":"old@localhost","port":9999,"pid":12345}"#;
        fs::write(ws.dir().join("node.info"), old_json).unwrap();

        let loaded = get_node_info(paths, &ws.id).unwrap().unwrap();
        assert_eq!(loaded.node_name, "old@localhost");
        assert_eq!(loaded.port, 9999);
        assert_eq!(loaded.pid, 12345);
        assert_eq!(loaded.start_time, None);
    }

    #[test]
    fn test_node_info_with_start_time_round_trips() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "start_time_rt");
        fs::create_dir_all(ws.dir()).unwrap();

        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8080,
            pid: 42,
            start_time: Some(1_234_567_890),
            nonce: None,
            bind_addr: None,
        };
        save_node_info(paths, &ws.id, &info).unwrap();

        let loaded = get_node_info(paths, &ws.id).unwrap().unwrap();
        assert_eq!(loaded.start_time, Some(1_234_567_890));
    }

    #[test]
    fn test_node_info_backward_compat_without_bind_addr() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // Old node.info format: no bind_addr field
        let ws = TestWorkspace::new(paths, "compat_bind");
        fs::create_dir_all(ws.dir()).unwrap();

        let old_json = r#"{"node_name":"old@localhost","port":9999,"pid":12345,"start_time":100}"#;
        fs::write(ws.dir().join("node.info"), old_json).unwrap();

        let loaded = get_node_info(paths, &ws.id).unwrap().unwrap();
        assert_eq!(loaded.bind_addr, None);
        assert_eq!(loaded.connect_host(), "127.0.0.1");
    }

    #[test]
    fn test_node_info_bind_addr_round_trips() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "bind_addr_rt");
        fs::create_dir_all(ws.dir()).unwrap();

        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8080,
            pid: 42,
            start_time: None,
            nonce: None,
            bind_addr: Some("192.168.1.5".to_string()),
        };
        save_node_info(paths, &ws.id, &info).unwrap();

        let loaded = get_node_info(paths, &ws.id).unwrap().unwrap();
        assert_eq!(loaded.bind_addr, Some("192.168.1.5".to_string()));
        assert_eq!(loaded.connect_host(), "192.168.1.5");
    }

    #[test]
    fn test_connect_host_defaults_to_loopback() {
        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8080,
            pid: 1,
            start_time: None,
            nonce: None,
            bind_addr: None,
        };
        assert_eq!(info.connect_host(), "127.0.0.1");
    }

    #[test]
    fn test_connect_host_uses_stored_address() {
        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8080,
            pid: 1,
            start_time: None,
            nonce: None,
            bind_addr: Some("192.168.1.5".to_string()),
        };
        assert_eq!(info.connect_host(), "192.168.1.5");
    }

    #[test]
    fn test_connect_host_maps_all_interfaces_to_loopback() {
        let info = NodeInfo {
            node_name: "test@localhost".to_string(),
            port: 8080,
            pid: 1,
            start_time: None,
            nonce: None,
            bind_addr: Some("0.0.0.0".to_string()),
        };
        assert_eq!(info.connect_host(), "127.0.0.1");
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn test_read_proc_start_time_for_current_process() {
        // Our own PID should have a readable start time
        let pid = std::process::id();
        let start_time = read_proc_start_time(pid);
        assert!(start_time.is_some(), "Should read start time for own PID");
        assert!(start_time.unwrap() > 0, "Start time should be positive");
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn test_read_proc_start_time_none_for_fake_pid() {
        let start_time = read_proc_start_time(u32::MAX);
        assert!(start_time.is_none(), "Fake PID should return None");
    }

    #[test]
    fn test_list_workspaces_returns_created_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "list_test");
        let project_path = std::env::temp_dir().join("list-test-project");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: project_path.clone(),
            created_at: 2_000_000,
        };
        save_workspace_metadata(paths, &metadata).unwrap();

        let workspaces = list_workspaces(paths).unwrap().workspaces;
        let found = workspaces.iter().find(|w| w.workspace_id == ws.id);
        assert!(found.is_some(), "Should find the created workspace");

        let ws_summary = found.unwrap();
        assert_eq!(ws_summary.project_path, Some(project_path));
        assert_eq!(ws_summary.kind, WorkspaceKind::Workspace);
        assert_eq!(ws_summary.status, WorkspaceStatus::Stopped);
        assert!(ws_summary.port.is_none());
    }

    /// The exact bug this guards against: an OTP release with `[release]
    /// console = true` writes only a bare `port` file (no
    /// `metadata.json` — ADR 0125 §1.4), so `list_workspaces` used to
    /// skip it entirely and `beamtalk workspace list` reported "No
    /// workspaces found" for a release node that was actually running.
    #[test]
    fn test_list_workspaces_includes_a_release_node_with_no_metadata_json() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "list_release_test");
        fs::create_dir_all(ws.dir()).unwrap();
        // No metadata.json — only what `beamtalk_repl_server` actually
        // writes for a release node.
        fs::write(ws.dir().join("port"), "0\nsome-nonce").unwrap();

        let workspaces = list_workspaces(paths).unwrap().workspaces;
        let found = workspaces.iter().find(|w| w.workspace_id == ws.id);
        assert!(found.is_some(), "Should find the release node");

        let ws_summary = found.unwrap();
        assert_eq!(ws_summary.kind, WorkspaceKind::Release);
        assert_eq!(ws_summary.project_path, None);
        assert_eq!(ws_summary.created_at, None);
        // Port 0 never actually listens, so the liveness probe reports
        // stopped — this test only checks that the entry is *listed* at
        // all, not the liveness probe itself (already covered by
        // `is_node_running`'s own tests).
        assert_eq!(ws_summary.status, WorkspaceStatus::Stopped);
    }

    #[test]
    fn test_list_workspaces_empty_when_no_workspaces_dir() {
        // list_workspaces handles a missing workspaces/ directory gracefully.
        // BEAMTALK_HOME points at an empty temp dir, never the developer's
        // real ~/.beamtalk (BT-5034).
        let home = tempfile::tempdir().unwrap();
        let home_paths = BeamtalkPaths::for_root(home.path());
        let paths = &home_paths;
        assert!(!home.path().join("workspaces").exists());
        let workspaces = list_workspaces(paths)
            .expect("a missing workspaces dir is not an error")
            .workspaces;
        assert!(workspaces.is_empty(), "got {workspaces:?}");
    }

    #[test]
    fn test_list_workspaces_sorted_by_id() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws_b = TestWorkspace::new(paths, "list_sort_b");
        let ws_a = TestWorkspace::new(paths, "list_sort_a");

        for ws in [&ws_a, &ws_b] {
            let metadata = WorkspaceMetadata {
                project_fingerprint: None,
                workspace_id: ws.id.clone(),
                project_path: std::env::temp_dir().join("sort-test"),
                created_at: 1_000_000,
            };
            save_workspace_metadata(paths, &metadata).unwrap();
        }

        let workspaces = list_workspaces(paths).unwrap().workspaces;
        let ids: Vec<&str> = workspaces
            .iter()
            .filter(|w| w.workspace_id.starts_with("list_sort_"))
            .map(|w| w.workspace_id.as_str())
            .collect();

        let mut sorted_ids = ids.clone();
        sorted_ids.sort_unstable();
        assert_eq!(ids, sorted_ids, "Workspaces should be sorted by ID");
    }

    #[test]
    fn test_stop_workspace_fails_for_nonexistent() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // Takes a lockfile under the workspaces dir: keep it off the real home.
        let result = stop_workspace(env, paths, Some("nonexistent_stop_test_ws"), false, None);
        assert!(result.is_err());
    }

    #[test]
    fn test_stop_workspace_fails_when_not_running() {
        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "stop_not_running");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: std::env::temp_dir().join("stop-test"),
            created_at: 1_000_000,
        };
        save_workspace_metadata(paths, &metadata).unwrap();

        let result = stop_workspace(env, paths, Some(&ws.id), false, None);
        assert!(result.is_err());
        let err = result.unwrap_err().to_string();
        assert!(err.contains("is not running"), "Error: {err}");
    }

    #[test]
    fn test_workspace_status_returns_details() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "status_test");
        let project_path = std::env::temp_dir().join("status-test");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: project_path.clone(),
            created_at: 3_000_000,
        };
        save_workspace_metadata(paths, &metadata).unwrap();

        let detail = workspace_status(paths, Some(&ws.id)).unwrap();
        assert_eq!(detail.workspace_id, ws.id);
        assert_eq!(detail.project_path, project_path);
        assert_eq!(detail.status, WorkspaceStatus::Stopped);
        assert!(detail.node_name.is_none());
        assert!(detail.port.is_none());
        assert!(detail.pid.is_none());
    }

    #[test]
    fn test_workspace_status_fails_for_nonexistent() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let result = workspace_status(paths, Some("nonexistent_status_test_ws"));
        assert!(result.is_err());
        let err = result.unwrap_err().to_string();
        assert!(err.contains("does not exist"), "Error: {err}");
    }

    #[test]
    fn test_workspace_status_display() {
        assert_eq!(WorkspaceStatus::Running.to_string(), "running");
        assert_eq!(WorkspaceStatus::Stopped.to_string(), "stopped");
    }

    #[test]
    fn test_resolve_workspace_id_passthrough() {
        let id = resolve_workspace_id("my-workspace").unwrap();
        assert_eq!(id, "my-workspace");
    }

    #[test]
    fn test_resolve_workspace_id_rejects_path_traversal() {
        assert!(resolve_workspace_id("../../etc").is_err());
        assert!(resolve_workspace_id("../secret").is_err());
        assert!(resolve_workspace_id("foo/bar").is_err());
        assert!(resolve_workspace_id("foo\\bar").is_err());
        assert!(resolve_workspace_id("foo\0bar").is_err());
        // Dots are rejected by validate_workspace_name charset
        assert!(resolve_workspace_id("has.dot").is_err());
        assert!(resolve_workspace_id("..").is_err());
    }

    #[test]
    fn test_resolve_workspace_id_allows_valid_names() {
        assert!(resolve_workspace_id("my-workspace").is_ok());
        assert!(resolve_workspace_id("abc123").is_ok());
        assert!(resolve_workspace_id("test_ws-1").is_ok());
        // Auto-generated hex hash IDs
        assert!(resolve_workspace_id("abcdef012345").is_ok());
    }

    #[test]
    fn test_resolve_workspace_id_trims_whitespace() {
        let id = resolve_workspace_id("  my-workspace  ").unwrap();
        assert_eq!(id, "my-workspace");
    }

    #[test]
    fn test_resolve_workspace_id_rejects_empty_and_whitespace() {
        assert!(resolve_workspace_id("").is_err());
        assert!(resolve_workspace_id("   ").is_err());
    }

    #[test]
    fn test_find_workspace_by_project_path() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let ws = TestWorkspace::new(paths, "find_by_path");
        // Use a unique project path so this test doesn't collide with other
        // tests that also save metadata pointing at current_dir().
        let project_path =
            crate::commands::test_support::stable_project_dir().join("find_by_path_unique");
        let metadata = WorkspaceMetadata {
            project_fingerprint: None,
            workspace_id: ws.id.clone(),
            project_path: project_path.clone(),
            created_at: 1_000_000,
        };
        save_workspace_metadata(paths, &metadata).unwrap();

        let found = find_workspace_by_project_path(paths, &project_path).unwrap();
        assert!(found.is_some(), "Should find workspace by project path");
        assert_eq!(found.unwrap(), ws.id);

        // One that a start left without a node is nobody's (BT-7373).
        mark_unused(paths, &ws.id).unwrap();
        assert_eq!(
            find_workspace_by_project_path(paths, &project_path).unwrap(),
            None
        );
        mark_used(paths, &ws.id).unwrap();
        assert_eq!(
            find_workspace_by_project_path(paths, &project_path).unwrap(),
            Some(ws.id.clone())
        );
    }

    #[test]
    fn test_find_workspace_by_project_path_returns_none() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-5272: reads the workspaces dir under `beamtalk_root_dir()`, so it
        // must hold the shared hermetic home; unguarded, the dir another holder
        // owns can be removed between `exists()` and `read_dir`.
        let result =
            find_workspace_by_project_path(paths, Path::new("/nonexistent/path/test")).unwrap();
        assert!(result.is_none());
    }

    #[test]
    fn test_concurrent_create_workspace_produces_consistent_cookie() {
        use std::sync::{Arc, Barrier};
        use std::thread;

        let env = &beamtalk_cli::env::Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let ws = TestWorkspace::new(paths, "concurrent_create");
        let project_path = crate::commands::test_support::stable_project_dir();
        let ws_id = ws.id.clone();
        let barrier = Arc::new(Barrier::new(10));

        let handles: Vec<_> = (0..10)
            .map(|_| {
                let barrier = Arc::clone(&barrier);
                let ws_id = ws_id.clone();
                let project_path = project_path.clone();
                let paths = paths.clone();
                let env = env.clone();
                thread::spawn(move || {
                    // All threads wait here, then race to create the workspace
                    barrier.wait();
                    let metadata =
                        create_workspace(&env, &paths, &project_path, Some(&ws_id)).unwrap();
                    // Each worker captures the cookie value it observes immediately
                    let cookie = read_workspace_cookie(&paths, &ws_id).unwrap();
                    (metadata, cookie)
                })
            })
            .collect();

        let results: Vec<(WorkspaceMetadata, String)> =
            handles.into_iter().map(|h| h.join().unwrap()).collect();

        // All threads must get the same workspace_id and created_at
        for (metadata, _) in &results {
            assert_eq!(metadata.workspace_id, ws_id);
            assert_eq!(metadata.created_at, results[0].0.created_at);
        }

        // Cookie must be a single consistent value (not corrupted by concurrent writes)
        let first_cookie = &results[0].1;
        assert!(!first_cookie.is_empty(), "Cookie should not be empty");
        assert_eq!(
            first_cookie.len(),
            32,
            "Cookie should be valid (32 chars = 24 bytes base64)"
        );

        for (_, cookie) in &results {
            assert_eq!(
                cookie, first_cookie,
                "All threads must observe the same cookie value"
            );
        }
    }

    #[test]
    fn test_read_port_file_returns_none_when_missing() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "port_missing");
        let _ = fs::create_dir_all(tw.dir());
        let result = read_port_file(paths, &tw.id).unwrap();
        assert_eq!(result, None);
    }

    #[test]
    fn test_read_port_file_returns_port() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "port_read");
        let _ = fs::create_dir_all(tw.dir());
        let port_file = tw.dir().join("port");
        fs::write(&port_file, "54321").unwrap();
        let result = read_port_file(paths, &tw.id).unwrap();
        assert_eq!(result, Some((54321, None)));
    }

    #[test]
    fn test_read_port_file_with_nonce() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "port_nonce");
        let _ = fs::create_dir_all(tw.dir());
        let port_file = tw.dir().join("port");
        fs::write(&port_file, "54321\nabcdef0123456789").unwrap();
        let result = read_port_file(paths, &tw.id).unwrap();
        assert_eq!(result, Some((54321, Some("abcdef0123456789".to_string()))));
    }

    #[test]
    fn test_read_port_file_handles_invalid_content() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "port_invalid");
        let _ = fs::create_dir_all(tw.dir());
        let port_file = tw.dir().join("port");
        fs::write(&port_file, "not_a_port").unwrap();
        let result = read_port_file(paths, &tw.id).unwrap();
        assert_eq!(result, None);
    }

    // ── Integration Tests (require live Erlang/OTP runtime) ────────────
    //
    // These tests spawn real BEAM nodes and are `#[ignore]` by default.
    // Run them with: `just test-integration` or `cargo test -- --ignored`

    /// Guard that kills a BEAM node when dropped, preventing orphans.
    ///
    /// Performs best-effort cleanup: force-kill → wait for port release and,
    /// on Unix, wait for epmd deregistration. This helps the next `#[serial]`
    /// test start from a clean slate (fewer `TIME_WAIT` ports, fewer stale
    /// epmd entries).
    ///
    /// When not already panicking, cleanup failures cause a panic so that
    /// leaked nodes surface as test failures rather than silent flakiness.
    /// During an unwind (test already failed), errors are printed to stderr
    /// to avoid double-panics.
    struct NodeGuard {
        info: NodeInfo,
    }

    impl NodeGuard {
        fn new(info: &NodeInfo) -> Self {
            Self { info: info.clone() }
        }
    }

    impl Drop for NodeGuard {
        fn drop(&mut self) {
            if let Err(e) = force_kill_process(self.info.pid, self.info.start_time) {
                if std::thread::panicking() {
                    eprintln!("NodeGuard: failed to force-kill pid {}: {e}", self.info.pid);
                } else {
                    panic!("NodeGuard: failed to force-kill pid {}: {e}", self.info.pid);
                }
            }
            // Wait for port release so the next test doesn't hit TIME_WAIT.
            if let Err(e) = wait_for_workspace_exit(self.info.connect_host(), self.info.port, 15) {
                if std::thread::panicking() {
                    eprintln!(
                        "NodeGuard: workspace did not exit (pid {}, port {}): {e}",
                        self.info.pid, self.info.port
                    );
                } else {
                    panic!(
                        "NodeGuard: workspace did not exit (pid {}, port {}): {e}",
                        self.info.pid, self.info.port
                    );
                }
            }
            // Wait for epmd deregistration so the next test can reuse node names.
            if let Err(e) = wait_for_epmd_deregistration(&self.info.node_name, 5) {
                if std::thread::panicking() {
                    eprintln!(
                        "NodeGuard: epmd did not deregister '{}': {e}",
                        self.info.node_name
                    );
                } else {
                    panic!(
                        "NodeGuard: epmd did not deregister '{}': {e}",
                        self.info.node_name
                    );
                }
            }
        }
    }

    /// Kill a BEAM node without cleanup (simulates a crash).
    ///
    /// Uses native OS calls for cross-platform process kill, then waits for port
    /// release and (on Unix) epmd deregistration with generous timeouts for
    /// loaded CI machines. This ensures the next operation in the same test
    /// (e.g. restarting a node with the same name) doesn't hit stale state.
    ///
    /// # Panics
    ///
    /// Panics if the PID is the sentinel value (0), the process cannot be
    /// found or killed, or post-kill waits time out.
    fn kill_node_raw(info: &NodeInfo) {
        assert!(
            info.pid != 0,
            "kill_node_raw called with sentinel PID 0 — node PID unknown"
        );
        force_kill_process(info.pid, info.start_time)
            .unwrap_or_else(|e| panic!("failed to kill BEAM process with pid {}: {e}", info.pid));
        wait_for_workspace_exit(info.connect_host(), info.port, 15).unwrap_or_else(|e| {
            panic!(
                "workspace did not exit after forced kill (pid {}, port {}): {e}",
                info.pid, info.port
            )
        });
        // Wait for epmd deregistration so a subsequent node with the same name
        // doesn't get rejected by epmd.
        wait_for_epmd_deregistration(&info.node_name, 5).unwrap_or_else(|e| {
            panic!(
                "epmd did not deregister '{}' after kill: {e}",
                info.node_name
            )
        });
    }

    /// Assert that a node is no longer running, with retries.
    ///
    /// After a kill or stop, the OS may keep the port in `TIME_WAIT` briefly,
    /// causing `is_node_running` to see a spurious TCP connect success.
    /// Retries up to 10 × 500ms = 5s before failing.
    #[track_caller]
    fn assert_node_stopped(paths: &BeamtalkPaths, info: &NodeInfo, msg: &str) {
        for _ in 0..10 {
            if !is_node_running(paths, info, None) {
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(500));
        }
        panic!("{msg}");
    }

    /// Assert that `list_workspaces` reports the given workspace with
    /// `expected` status, with retries to handle port `TIME_WAIT` races.
    #[track_caller]
    fn assert_workspace_status(
        paths: &BeamtalkPaths,
        workspace_id: &str,
        expected: WorkspaceStatus,
    ) {
        let mut last = None;
        for _ in 0..10 {
            let workspaces = list_workspaces(paths).unwrap().workspaces;
            last = workspaces
                .iter()
                .find(|w| w.workspace_id == workspace_id)
                .map(|w| w.status);
            if last == Some(expected) {
                return;
            }
            std::thread::sleep(std::time::Duration::from_millis(500));
        }
        panic!("Workspace '{workspace_id}' should be reported as {expected}, got {last:?}");
    }

    /// Default `WorkspaceConfig` for integration tests.
    ///
    /// Port 0 (OS-assigned), 60 s idle timeout, no extra options.
    fn test_workspace_config() -> WorkspaceConfig<'static> {
        WorkspaceConfig {
            port: 0,
            bind_addr: None,
            auto_cleanup: false,
            max_idle_seconds: Some(60),
            log_level: "info",
            otp_app_name: None,
            root_package: None,
            hex_dep_names: &[],
            application: beamtalk_cli::repl_startup::ApplicationStart::Optional,
            caller_env: false,
            pass_env: &[],
        }
    }

    /// Locate BEAM directories needed to start a workspace node.
    fn beam_dirs_for_tests() -> beamtalk_cli::repl_startup::BeamPaths {
        let runtime_dir = beamtalk_cli::repl_startup::find_runtime_dir()
            .expect("Cannot find runtime dir — run from repo root or set BEAMTALK_RUNTIME_DIR");
        let paths = beamtalk_cli::repl_startup::beam_paths(&runtime_dir);
        assert!(
            beamtalk_cli::repl_startup::has_beam_files(&paths.runtime_ebin),
            "Runtime BEAM files not found at {:?}. Run `cd runtime && rebar3 compile` first.",
            paths.runtime_ebin,
        );
        paths
    }

    /// Start a detached BEAM node for integration tests using default parameters.
    ///
    /// Creates a `TestWorkspace` with the given prefix, creates the workspace
    /// directory, starts a node with standard test defaults (port 0, idle timeout
    /// 60 s, no extra code paths), and wraps it in a `NodeGuard` for automatic
    /// cleanup. Returns all three for use in the test body.
    ///
    /// Retries up to 3 times. Each retry uses a **distinct workspace ID** (and
    /// therefore a distinct epmd node name). This avoids the self-defeating cycle
    /// where a failed attempt's node name lingers in epmd and blocks the next
    /// attempt from registering — the root cause of the previous flakiness.
    /// Failed-attempt workspaces are cleaned up automatically via `TestWorkspace::drop`.
    fn start_test_node(
        env: &Env,
        paths: &BeamtalkPaths,
        prefix: &str,
    ) -> (TestWorkspace, NodeInfo, NodeGuard) {
        let beam_paths = beam_dirs_for_tests();
        let project_path = crate::commands::test_support::stable_project_dir();
        let config = test_workspace_config();

        let mut last_err = None;
        for attempt in 0..3_usize {
            // Each attempt gets its own workspace ID so epmd node names never
            // collide between retries. The failed attempt's TestWorkspace drops
            // at the end of this block, triggering directory + lockfile cleanup.
            let attempt_suffix = if attempt == 0 {
                String::new()
            } else {
                format!("_r{attempt}")
            };
            let tw = TestWorkspace::new(paths, &format!("{prefix}{attempt_suffix}"));
            let _ = create_workspace(env, paths, &project_path, Some(&tw.id)).unwrap();

            match start_detached_node(env, paths, &tw.id, &beam_paths, &[], &config) {
                Ok(node_info) => {
                    let guard = NodeGuard::new(&node_info);
                    return (tw, node_info, guard);
                }
                Err(e) => {
                    eprintln!("start_test_node attempt {}/{} failed: {e}", attempt + 1, 3);
                    // Kill any partially-started node before tw drops (and removes
                    // its workspace dir). No need to wait for epmd deregistration
                    // since the next attempt will use a different node name.
                    let pid_path = workspace_dir(paths, &tw.id).unwrap_or_default().join("pid");
                    if let Ok(contents) = fs::read_to_string(&pid_path)
                        && let Ok(pid) = contents.trim().parse::<u32>()
                    {
                        let _ = force_kill_process(pid, None);
                    }
                    last_err = Some(e);
                    // tw drops here: cleans up workspace dir and lockfile.
                }
            }
        }
        panic!("start_test_node failed after 3 attempts: {last_err:?}");
    }

    /// Retry wrapper for starting a workspace node on a **fixed** workspace ID.
    ///
    /// Unlike `start_test_node` (which creates a fresh workspace ID per retry to
    /// avoid epmd collisions), this helper retries on the **same** workspace ID.
    /// It is intended for tests that need to control the workspace directory
    /// between start/kill/restart cycles (e.g. the stale-port and tombstone tests).
    ///
    /// Between retries: kills any partially-started node (via PID file), cleans
    /// stale runtime files, and waits for epmd deregistration so the next attempt
    /// starts clean.
    ///
    /// `caller_label` is used in diagnostic messages (e.g. `"start_detached_node_with_retry"`).
    /// `start_fn` is a closure that attempts to start the node and returns `miette::Result<T>`.
    fn retry_with_cleanup<T>(
        paths: &BeamtalkPaths,
        workspace_id: &str,
        caller_label: &str,
        mut start_fn: impl FnMut() -> miette::Result<T>,
    ) -> T {
        let node_name = beamtalk_workspace::workspace_node_name(workspace_id);
        let mut last_err = None;
        for attempt in 0..3_usize {
            if attempt > 0 {
                eprintln!(
                    "{caller_label} attempt {}/3 for '{workspace_id}'",
                    attempt + 1
                );
            }
            match start_fn() {
                Ok(value) => return value,
                Err(e) => {
                    eprintln!("{caller_label} attempt {}/3 failed: {e}", attempt + 1);
                    // Kill any partially-started node before retrying.
                    // When the WS health check fails, node.info hasn't been written
                    // yet (it's saved after health check success), so get_node_info
                    // returns None. Read the PID file directly instead — it's written
                    // by the BEAM eval command at the very start of startup.
                    if let Ok(ws_dir) = workspace_dir(paths, workspace_id)
                        && let Ok(contents) = fs::read_to_string(ws_dir.join("pid"))
                        && let Ok(pid) = contents.trim().parse::<u32>()
                    {
                        let _ = force_kill_process(pid, None);
                    }
                    // Clean all stale runtime files (port, pid, node.info, starting
                    // tombstone) so the next attempt starts from a clean slate.
                    cleanup_stale_node_info(paths, workspace_id).ok();
                    // Wait for epmd to release the node name before retrying
                    // with the same workspace ID. Without this, the next attempt
                    // may fail immediately with an epmd name conflict.
                    let _ = wait_for_epmd_deregistration(&node_name, 5);
                    last_err = Some(e);
                }
            }
        }
        panic!("{caller_label} failed after 3 attempts: {last_err:?}");
    }

    /// Retry wrapper for `start_detached_node` on a **fixed** workspace ID.
    ///
    /// Delegates to `retry_with_cleanup` for the shared kill-pid +
    /// `cleanup_stale_node_info` + `wait_for_epmd_deregistration` sequence.
    #[cfg(unix)]
    fn start_detached_node_with_retry(
        env: &Env,
        paths: &BeamtalkPaths,
        workspace_id: &str,
        beam_paths: &beamtalk_cli::repl_startup::BeamPaths,
        config: &WorkspaceConfig<'_>,
    ) -> NodeInfo {
        retry_with_cleanup(
            paths,
            workspace_id,
            "start_detached_node_with_retry",
            || start_detached_node(env, paths, workspace_id, beam_paths, &[], config),
        )
    }

    /// [`get_or_start_workspace`] right after [`ProjectStart::begin`].
    fn start_workspace(
        env: &Env,
        paths: &BeamtalkPaths,
        project_path: &Path,
        workspace_name: Option<&str>,
        beam_paths: &beamtalk_cli::repl_startup::BeamPaths,
        extra_code_paths: &[PathBuf],
        config: &WorkspaceConfig<'_>,
    ) -> miette::Result<(NodeInfo, bool, String)> {
        let start = ProjectStart::begin(env, paths, project_path, workspace_name, beam_paths)?;
        get_or_start_workspace(start, beam_paths, extra_code_paths, config)
    }

    /// Retry wrapper for `get_or_start_workspace` on a fixed workspace ID.
    ///
    /// Delegates to `retry_with_cleanup` for the shared kill-pid +
    /// `cleanup_stale_node_info` + `wait_for_epmd_deregistration` sequence.
    fn get_or_start_workspace_with_retry(
        env: &Env,
        paths: &BeamtalkPaths,
        project_path: &std::path::Path,
        workspace_id: &str,
        beam_paths: &beamtalk_cli::repl_startup::BeamPaths,
        config: &WorkspaceConfig<'_>,
    ) -> (NodeInfo, bool, String) {
        retry_with_cleanup(
            paths,
            workspace_id,
            "get_or_start_workspace_with_retry",
            || {
                start_workspace(
                    env,
                    paths,
                    project_path,
                    Some(workspace_id),
                    beam_paths,
                    &[],
                    config,
                )
            },
        )
    }

    /// BT-5027: with `BEAMTALK_HOME` redirected to a temp directory, the CLI
    /// creates the workspace under `$BEAMTALK_HOME/workspaces/<id>`, so the
    /// detached node must write its `port` file there too (it resolves the
    /// root via `beamtalk_platform:beamtalk_root_dir/0`, which reads the same
    /// variable). Before the fix the env allowlist dropped `BEAMTALK_HOME`, the
    /// node wrote under `~/.beamtalk`, and startup failed with "BEAM node did
    /// not report its port".
    ///
    /// Runs against a `BeamtalkPaths` rooted in its own temp directory, so it
    /// never touches the real `~/.beamtalk`.
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_workspace_starts_under_overridden_beamtalk_home_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = tempfile::TempDir::new().expect("tempdir");
        let home_paths = BeamtalkPaths::for_root(home.path());
        let paths = &home_paths;

        let id = format!("integ_home_{}", std::process::id());
        let project_path = crate::commands::test_support::stable_project_dir();
        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        let (info, started, _) =
            get_or_start_workspace_with_retry(env, paths, &project_path, &id, &beam_paths, &config);
        let _guard = NodeGuard::new(&info);
        assert!(started, "should start a new node");
        assert!(
            is_node_running(paths, &info, Some(&id)),
            "node should be running and reachable"
        );
        assert!(
            home.path()
                .join("workspaces")
                .join(&id)
                .join("port")
                .is_file(),
            "node must write its port file under $BEAMTALK_HOME/workspaces/<id>"
        );

        stop_workspace(env, paths, Some(&id), true, None).expect("force stop should succeed");
        assert_node_stopped(paths, &info, "node should not be running after stop");
    }

    /// Regression test: even after the retry wrapper has exhausted
    /// all three attempts (each running `cleanup_stale_node_info` after failure),
    /// a pre-existing `startup.log` must still be present so the panic message's
    /// "Check …/startup.log" reference is not dangling.
    ///
    /// This exercises `retry_with_cleanup` with an always-failing closure and
    /// catches the final panic so we can inspect the workspace directory.
    #[test]
    fn test_retry_with_cleanup_preserves_startup_log_on_final_failure() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "retry_preserve_log");
        fs::create_dir_all(tw.dir()).unwrap();

        // Simulate a startup.log left behind by a crashing BEAM node.
        let log_path = tw.dir().join("startup.log");
        let log_contents = b"ERROR: epmd name conflict (simulated)\n";
        fs::write(&log_path, log_contents).unwrap();

        // Run retry_with_cleanup with a closure that always errors. It will
        // panic after 3 attempts — capture that panic so the test can continue.
        let ws_id = tw.id.clone();
        let result = std::panic::catch_unwind(|| {
            retry_with_cleanup::<()>(paths, &ws_id, "preserve_log_test", || {
                Err(miette::miette!("simulated failure"))
            });
        });
        assert!(
            result.is_err(),
            "retry_with_cleanup must panic after final attempt"
        );

        // startup.log must survive all three cleanup cycles.
        assert!(
            log_path.exists(),
            "startup.log must still exist after retry_with_cleanup exhausts \
             its attempts, so the panic's diagnostic reference is valid (BT-2057)"
        );
        let preserved = fs::read(&log_path).expect("startup.log should be readable");
        assert_eq!(
            preserved, log_contents,
            "startup.log content must be preserved verbatim across retries"
        );
    }

    /// Combined test: start a node once and exercise all read-only queries against it,
    /// then verify `is_node_running` detects death after a raw kill.
    ///
    /// Replaces four separate tests that each started their own BEAM node:
    /// `test_start_detached_node_integration`, `test_list_workspaces_running_node_integration`,
    /// `test_workspace_status_running_integration`, and
    /// `test_is_node_running_true_then_false_integration`.
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_node_start_queries_and_kill_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let (tw, node_info, _guard) = start_test_node(env, paths, "integ_queries");

        // ── node.info fields ──────────────────────────────────────────────
        let saved = get_node_info(paths, &tw.id)
            .expect("get_node_info should succeed")
            .expect("node.info should exist after start");
        assert_eq!(saved.pid, node_info.pid);
        assert!(
            saved.port > 0,
            "port should be assigned (got {})",
            saved.port
        );
        assert!(
            saved.node_name.contains(&tw.id),
            "node_name should contain workspace ID"
        );

        // ── is_node_running: true while alive ────────────────────────────
        assert!(
            is_node_running(paths, &node_info, Some(&tw.id)),
            "is_node_running should be true for live node"
        );

        // ── PID: corresponds to a running BEAM process ───────────────────
        #[cfg(unix)]
        {
            let pid_i = i32::try_from(node_info.pid).expect("node PID should fit in i32");
            // SAFETY: kill(2) with signal 0 is a standard existence check.
            let alive = unsafe { libc::kill(pid_i, 0) } == 0;
            assert!(
                alive,
                "PID {} should correspond to a running process",
                node_info.pid
            );
        }
        #[cfg(target_os = "linux")]
        {
            let cmdline_path = format!("/proc/{}/cmdline", node_info.pid);
            let cmdline = fs::read_to_string(&cmdline_path)
                .unwrap_or_else(|e| panic!("failed to read {cmdline_path}: {e}"));
            assert!(
                cmdline.contains("beam") || cmdline.contains("erl"),
                "PID {} should be a BEAM process, got cmdline: {:?}",
                node_info.pid,
                cmdline
            );
        }

        // ── list_workspaces: includes this workspace as Running ───────────
        let workspaces = list_workspaces(paths).unwrap().workspaces;
        let found = workspaces
            .iter()
            .find(|w| w.workspace_id == tw.id)
            .expect("list_workspaces should find the running workspace");
        assert_eq!(
            found.status,
            WorkspaceStatus::Running,
            "status should be Running"
        );
        assert_eq!(found.pid, Some(node_info.pid), "PID should match");
        assert!(found.port.is_some_and(|p| p > 0), "port should be non-zero");

        // ── workspace_status: Running with correct fields ─────────────────
        let detail = workspace_status(paths, Some(&tw.id)).unwrap();
        assert_eq!(detail.workspace_id, tw.id);
        assert_eq!(detail.status, WorkspaceStatus::Running);
        assert!(
            detail
                .node_name
                .as_ref()
                .is_some_and(|n| n.contains(&tw.id)),
            "node_name should contain workspace ID"
        );
        assert_eq!(detail.port, Some(node_info.port));
        assert_eq!(detail.pid, Some(node_info.pid));

        // ── is_node_running: false after raw kill ─────────────────────────
        kill_node_raw(&node_info);
        assert_node_stopped(
            paths,
            &node_info,
            "is_node_running should be false after kill",
        );
    }

    /// Full workspace lifecycle: start → reconnect → graceful stop → restart → force stop.
    ///
    /// Also covers `stop_workspace` with both `force=false` (step 3) and `force=true` (step 5),
    /// replacing the former `test_stop_workspace_graceful_integration` and
    /// `test_stop_workspace_force_integration`.
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_get_or_start_workspace_lifecycle_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "integ_lifecycle");
        let project_path = crate::commands::test_support::stable_project_dir();

        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        // Step 1: First call creates workspace and starts node.
        // Retry up to 3 times for transient WS health-check failures on loaded
        // CI runners.
        let (info1, started1, id1) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard1 = NodeGuard::new(&info1);
        assert!(started1, "first call should start a new node");
        assert_eq!(id1, tw.id);
        assert!(
            is_node_running(paths, &info1, Some(&tw.id)),
            "node should be running"
        );

        // Step 2: Second call reconnects to existing node
        let (info2, started2, id2) = start_workspace(
            env,
            paths,
            &project_path,
            Some(&tw.id),
            &beam_paths,
            &[],
            &config,
        )
        .expect("reconnect should succeed");
        assert!(!started2, "second call should reuse existing node");
        assert_eq!(id2, tw.id);
        assert_eq!(info2.pid, info1.pid, "should return same PID");

        let cookie_before_restart = read_workspace_cookie(paths, &tw.id).unwrap();

        // Step 3: Graceful stop via TCP shutdown
        stop_workspace(env, paths, Some(&tw.id), false, None)
            .expect("graceful stop should succeed");
        assert_node_stopped(
            paths,
            &info1,
            "node should not be running after graceful stop",
        );

        // Wait for epmd deregistration before restarting with the same name.
        // 15s here vs 5s in NodeGuard::drop and kill_node_raw: this is the one
        // place where we restart with the *same* node name, so deregistration
        // must fully complete before the next start_detached_node call. On a
        // loaded CI runner (Docker, shared GHA) graceful stop via stop_workspace
        // may take longer to propagate through epmd than a raw SIGKILL would.
        wait_for_epmd_deregistration(&info1.node_name, 15)
            .expect("epmd should deregister node name within timeout");

        // Step 4: Restart — third call starts a new node (with retry, same as step 1)
        let (info3, started3, id3) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard3 = NodeGuard::new(&info3);
        assert!(started3, "third call should start a new node");
        assert_eq!(id3, tw.id);
        // BT-5431: every node start gets its own cookie.
        assert_ne!(
            read_workspace_cookie(paths, &tw.id).unwrap(),
            cookie_before_restart,
            "a restarted node must boot with a fresh cookie"
        );
        assert_ne!(
            info3.pid, info1.pid,
            "restarted node should have different PID"
        );
        assert!(
            is_node_running(paths, &info3, Some(&tw.id)),
            "restarted node should be running"
        );

        // Step 5: Force stop (SIGKILL via stop_workspace API)
        stop_workspace(env, paths, Some(&tw.id), true, None).expect("force stop should succeed");
        assert_node_stopped(paths, &info3, "node should not be running after force stop");
    }

    /// Regression test: concurrent `get_or_start_workspace` calls on the
    /// same workspace ID must not both attempt to start a node. The workspace lock must
    /// cover the full check-is-running + start sequence so the second caller discovers
    /// the node already running after the first caller starts it.
    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_concurrent_get_or_start_workspace_integration() {
        use std::sync::{Arc, Barrier};
        use std::thread;
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let tw = TestWorkspace::new(paths, "integ_concurrent");
        let project_path = crate::commands::test_support::stable_project_dir();

        let beam_paths = Arc::new(beam_dirs_for_tests());

        // Use an Arc<Barrier> so both threads enter get_or_start_workspace at the
        // same time, maximising the chance of hitting the race window.
        let barrier = Arc::new(Barrier::new(2));

        let handles: Vec<_> = (0..2)
            .map(|_| {
                let barrier = Arc::clone(&barrier);
                let project_path = project_path.clone();
                let tw_id = tw.id.clone();
                let beam_paths = Arc::clone(&beam_paths);
                let paths = paths.clone();
                let env = env.clone();
                thread::spawn(move || {
                    let config = WorkspaceConfig {
                        port: 0,
                        bind_addr: None,
                        auto_cleanup: false,
                        max_idle_seconds: Some(60),
                        log_level: "info",
                        otp_app_name: None,
                        root_package: None,
                        hex_dep_names: &[],
                        application: beamtalk_cli::repl_startup::ApplicationStart::Optional,
                        caller_env: false,
                        pass_env: &[],
                    };
                    barrier.wait();
                    start_workspace(
                        &env,
                        &paths,
                        &project_path,
                        Some(&tw_id),
                        &beam_paths,
                        &[],
                        &config,
                    )
                })
            })
            .collect();

        let results: Vec<_> = handles.into_iter().map(|h| h.join().unwrap()).collect();

        // Both calls must succeed
        for result in &results {
            assert!(
                result.is_ok(),
                "get_or_start_workspace should succeed, got: {:?}",
                result.as_ref().err()
            );
        }

        let infos: Vec<_> = results.into_iter().map(|r| r.unwrap()).collect();

        // Safety net: ensure the node is killed even if an assertion below panics.
        let _guard = NodeGuard::new(&infos[0].0);

        // Exactly one caller must have started a new node; the other must have joined it
        let started_count = infos.iter().filter(|(_, started, _)| *started).count();
        assert_eq!(
            started_count, 1,
            "exactly one caller should have started the node; got started_count={started_count}"
        );

        // Both callers must return the same node (same PID and port)
        let (info0, _, id0) = &infos[0];
        let (info1, _, id1) = &infos[1];
        assert_eq!(id0, id1, "both callers must return the same workspace ID");
        assert_eq!(
            info0.pid, info1.pid,
            "both callers must return the same node PID"
        );
        assert_eq!(
            info0.port, info1.port,
            "both callers must return the same node port"
        );
        assert!(
            is_node_running(paths, info0, Some(id0)),
            "node should be running after concurrent start"
        );
    }

    /// Regression test: stale port file from a previous aborted startup
    /// causes `start_detached_node` to connect to the wrong BEAM node, producing
    /// auth failures in `wait_for_tcp_ready` for 30 seconds before timing out.
    ///
    /// Scenario:
    /// 1. A previous node started and wrote its port to the port file.
    /// 2. The node was force-killed and the workspace directory was partially cleaned
    ///    (node.info deleted, but port file survived — e.g. because the BEAM process
    ///    was still holding workspace.log open when `remove_dir_all` ran on Windows, or
    ///    because a restart was attempted before cleanup completed).
    /// 3. A new node is started for the same workspace.
    ///
    /// Without the fix: port discovery reads the stale port on the first iteration,
    /// then `wait_for_tcp_ready` connects to a dead port → ECONNREFUSED × 150 → timeout.
    /// With the fix: `start_detached_node` deletes the stale port file before spawning,
    /// so port discovery waits for the new node to write its own port file.
    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_start_detached_node_ignores_stale_port_file_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "integ_stale_port");
        let project_path = crate::commands::test_support::stable_project_dir();
        let _ = create_workspace(env, paths, &project_path, Some(&tw.id)).unwrap();

        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        // Step 1: Start a node to get a real port, then kill it without cleanup.
        // Retry up to 3 times for transient WS health-check failures.
        let first_info = start_detached_node_with_retry(env, paths, &tw.id, &beam_paths, &config);
        let stale_port = first_info.port;
        kill_node_raw(&first_info);

        // Step 2: Remove node.info but deliberately LEAVE the stale port file.
        // This simulates the scenario where TestWorkspace::Drop's remove_dir_all
        // failed to remove the workspace directory (the BEAM node held workspace.log
        // open), so the directory survived with stale runtime files intact.
        let ws_dir = workspace_dir(paths, &tw.id).unwrap();
        std::fs::remove_file(ws_dir.join("node.info")).expect("node.info should exist after kill");
        // Verify stale port file still exists with the old port
        let port_file_contents = std::fs::read_to_string(ws_dir.join("port"))
            .expect("stale port file should still exist");
        assert!(
            port_file_contents
                .trim_start()
                .starts_with(&stale_port.to_string()),
            "port file should contain stale port {stale_port}: {port_file_contents:?}"
        );

        // Step 3: Start a new node. `get_or_start_workspace` finds no node.info,
        // so it calls `start_detached_node` directly (not via cleanup_stale_node_info).
        // The stale port file must be deleted before discovery, otherwise the loop
        // reads stale_port immediately and wait_for_tcp_ready times out.
        // Retry up to 3 times for transient WS health-check failures.
        let (new_info, started, _) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard = NodeGuard::new(&new_info);

        assert!(started, "should have started a new node");
        assert_ne!(
            new_info.pid, first_info.pid,
            "new node should have a different PID"
        );
        assert!(
            is_node_running(paths, &new_info, Some(&tw.id)),
            "new node should be running and reachable"
        );
    }

    /// Regression test: a `starting` tombstone left by a mid-startup
    /// crash is detected on the next `start_detached_node` call, all stale runtime
    /// files are cleaned up, and the node starts successfully.
    ///
    /// Scenario:
    /// 1. A previous node started successfully (port/pid/node.info written).
    /// 2. After that run, we force-kill the node without cleanup.
    /// 3. We manually write a `starting` tombstone to simulate a partial startup
    ///    (i.e. as if a future startup crashed before completing).
    /// 4. `start_detached_node` is called again — it must detect `starting`,
    ///    clean all stale runtime files, and start successfully.
    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_start_detached_node_cleans_up_tombstone_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "integ_tombstone");
        let project_path = crate::commands::test_support::stable_project_dir();
        let _ = create_workspace(env, paths, &project_path, Some(&tw.id)).unwrap();

        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        // Step 1: Start a node to produce real runtime files, then kill it.
        // Retry up to 3 times for transient WS health-check failures.
        let first_info = start_detached_node_with_retry(env, paths, &tw.id, &beam_paths, &config);
        kill_node_raw(&first_info);

        // Step 2: Write a `starting` tombstone to simulate a partial startup that
        // was interrupted before the node finished initialising.
        let ws_dir = workspace_dir(paths, &tw.id).unwrap();
        std::fs::write(ws_dir.join("starting"), b"")
            .expect("should be able to write starting tombstone");

        // Verify stale runtime files exist (port, pid written by first run).
        assert!(
            ws_dir.join("pid").exists(),
            "stale pid file should exist after kill"
        );

        // Step 3: Start a new node.  The tombstone must be detected, all stale
        // files cleaned, and startup must succeed.
        // Retry up to 3 times for transient WS health-check failures.
        let (new_info, started, _) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard = NodeGuard::new(&new_info);

        assert!(started, "should have started a new node");
        assert_ne!(
            new_info.pid, first_info.pid,
            "new node should have a different PID"
        );
        assert!(
            is_node_running(paths, &new_info, Some(&tw.id)),
            "new node should be running and reachable"
        );
        // Tombstone must be gone after successful startup.
        assert!(
            !ws_dir.join("starting").exists(),
            "starting tombstone should be removed after successful startup"
        );
    }

    /// BT-5126: a real detached workspace node authenticates with its cookie
    /// (the WebSocket health check inside `is_node_running` uses it) while the
    /// cookie is absent from the node's `ps` / `/proc/<pid>/cmdline`.
    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_detached_node_cookie_not_visible_in_ps_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let (tw, node_info, _guard) = start_test_node(env, paths, "integ_cookie_ps");
        let cookie = read_workspace_cookie(paths, &tw.id).unwrap();
        assert!(
            is_node_running(paths, &node_info, Some(&tw.id)),
            "the node must have adopted the cookie (authenticated health check)"
        );
        beamtalk_workspace::test_argv::assert_not_in_argv(node_info.pid, &cookie);
    }

    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_list_workspaces_reports_killed_node_stale_until_pruned_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-5401 (uat J10 "a killed workspace is reported differently from a
        // cleanly stopped one"): a node killed with SIGKILL is `stale`, not
        // `stopped`, in both `list` and `status`, every time it is asked;
        // `prune` then removes it.
        // Use start_test_node for retry logic — WebSocket health check is
        // the most common transient failure cause.
        let (tw, node_info, _guard) = start_test_node(env, paths, "integ_list_stale");

        // Kill the node without cleanup (simulating crash).
        // _guard will also try to kill on drop; force_kill_process(ESRCH) is a no-op.
        kill_node_raw(&node_info);

        assert_workspace_status(paths, &tw.id, WorkspaceStatus::Stale);
        // Asking again must not have turned the crash into `stopped`.
        assert_workspace_status(paths, &tw.id, WorkspaceStatus::Stale);
        assert_eq!(
            workspace_status(paths, Some(&tw.id)).unwrap().status,
            WorkspaceStatus::Stale
        );

        let report =
            prune_workspaces(env, paths, false, Some(&tw.id), false, false).expect("prune");
        assert_eq!(
            report.removed,
            vec![tw.id.clone()],
            "prune removes a stale workspace: {report:?}"
        );
        assert!(
            !list_workspaces(paths)
                .unwrap()
                .workspaces
                .iter()
                .any(|w| w.workspace_id == tw.id),
            "a pruned workspace is no longer listed"
        );
    }

    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_create_straight_after_graceful_stop_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-5398 (uat J10 "workspace create works straight after workspace
        // stop"): `stop` used to return once the REPL port closed, while the
        // node was still exiting and registered with epmd, so starting the
        // same name again failed with a PID-file timeout.
        let tw = TestWorkspace::new(paths, "integ_stop_restart");
        let project_path = crate::commands::test_support::stable_project_dir();
        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        let (first, _, _) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _first_guard = NodeGuard::new(&first);

        stop_workspace(env, paths, Some(&tw.id), false, None).expect("graceful stop");
        assert!(
            !(beamtalk_workspace::pid_liveness::is_process_alive(first.pid)
                && beamtalk_workspace::pid_liveness::still_same_process(
                    first.pid,
                    first.start_time
                )),
            "stop must not return while the node's process is alive"
        );
        assert!(
            !beamtalk_workspace::epmd::is_registered(&first.node_name).unwrap(),
            "stop must not return while epmd still holds the node name"
        );
        assert_workspace_status(paths, &tw.id, WorkspaceStatus::Stopped);

        // No pause, no retry wrapper: the uat repro is back-to-back commands.
        let (second, started, _) = start_workspace(
            env,
            paths,
            &project_path,
            Some(&tw.id),
            &beam_paths,
            &[],
            &config,
        )
        .expect("create straight after stop must succeed");
        let _second_guard = NodeGuard::new(&second);
        assert!(started, "a new node should have been started");
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_node_with_output_stuck_in_a_port_exits_by_itself_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-6894: a child that does not read its stdin, with output queued
        // for it, kept the node's final `halt` flushing for ever: its port was
        // closed but its process never exited.
        let tw = TestWorkspace::new(paths, "integ_stuck_port");
        let project_path = crate::commands::test_support::stable_project_dir();
        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();
        let (info, _, _) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard = NodeGuard::new(&info);
        let cookie = read_workspace_cookie(paths, &tw.id).unwrap();
        let mut client = crate::commands::protocol::ProtocolClient::connect(
            &paths.workspaces_base_dir().unwrap(),
            info.connect_host(),
            info.port,
            &cookie,
            Some(std::time::Duration::from_secs(20)),
        )
        .expect("connect to the node");
        let reply = client
            .send_request::<serde_json::Value>(&beamtalk_repl_protocol::RequestBuilder::eval(
                "p := Erlang erlang open_port: \
                 (Tuple withAll: #(#spawn_executable, \"/bin/sleep\")) \
                 with: #((Tuple withAll: #(#args, #(\"40\"))), #binary). \
                 Erlang erlang port_command: p with: (\"x\" repeat: 1000000)",
            ))
            .expect("queue output for the child");
        assert!(reply.get("error").is_none(), "eval failed: {reply}");

        // The `shutdown` alone: `stop` would kill the node if it did not exit.
        super::shutdown::tcp_send_shutdown(paths, info.connect_host(), info.port, &cookie)
            .expect("shutdown accepted");
        assert!(
            super::shutdown::wait_for_process_exit(&info, std::time::Duration::from_secs(20)),
            "the node must exit by itself"
        );
    }

    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_metadata_names_node_when_start_returns_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-5422 (uat J7 "bin/server <workspace-id> attaches straight after
        // beamtalk run . reports the workspace started"): `bin/server` reads
        // `node_name` from metadata.json, which the node used to write only
        // ~2s after the CLI had returned.
        let tw = TestWorkspace::new(paths, "integ_meta_node_name");
        let project_path = crate::commands::test_support::stable_project_dir();
        let beam_paths = beam_dirs_for_tests();
        let config = test_workspace_config();

        let (info, _, _) = get_or_start_workspace_with_retry(
            env,
            paths,
            &project_path,
            &tw.id,
            &beam_paths,
            &config,
        );
        let _guard = NodeGuard::new(&info);

        let raw = fs::read_to_string(tw.dir().join("metadata.json")).expect("metadata.json");
        let json: serde_json::Value = serde_json::from_str(&raw).expect("valid JSON");
        assert_eq!(
            json.get("node_name").and_then(serde_json::Value::as_str),
            Some(info.node_name.as_str()),
            "metadata.json must name the node as soon as start returns: {raw}"
        );
    }

    /// Run `body` with `ERL_EPMD_PORT` set for this process (and so for the
    /// nodes it starts), then kill the private epmd it started and restore
    /// the variable. Callers are `#[serial(workspace_integration)]` and
    /// `test-integration` runs one test thread.
    #[cfg(unix)]
    fn with_private_epmd_port(body: impl FnOnce(u16)) {
        // A port nothing listens on: bind an ephemeral one, then free it.
        let port = std::net::TcpListener::bind("127.0.0.1:0")
            .and_then(|l| l.local_addr())
            .expect("pick a free port")
            .port();
        let previous = std::env::var_os("ERL_EPMD_PORT");
        // SAFETY: serial integration test, single test thread (see doc).
        unsafe { std::env::set_var("ERL_EPMD_PORT", port.to_string()) };
        let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| body(port)));
        let _ = std::process::Command::new("epmd")
            .args(["-port", &port.to_string(), "-kill"])
            .output();
        // SAFETY: as above.
        unsafe {
            match previous {
                Some(v) => std::env::set_var("ERL_EPMD_PORT", v),
                None => std::env::remove_var("ERL_EPMD_PORT"),
            }
        }
        if let Err(panic) = result {
            std::panic::resume_unwind(panic);
        }
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_detached_node_registers_with_erl_epmd_port_integration() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // BT-5396: with ERL_EPMD_PORT set, the workspace node must register
        // with that epmd, not the default one on 4369.
        with_private_epmd_port(|port| {
            // Snapshot the environment *after* the port is set: the node gets
            // its epmd port from this value.
            let env = &crate::commands::test_support::node_env();
            let tw = TestWorkspace::new(paths, "integ_epmd_port");
            let project_path = crate::commands::test_support::stable_project_dir();
            let beam_paths = beam_dirs_for_tests();
            let config = test_workspace_config();
            let (info, _, _) = get_or_start_workspace_with_retry(
                env,
                paths,
                &project_path,
                &tw.id,
                &beam_paths,
                &config,
            );
            let _guard = NodeGuard::new(&info);

            let short = info.node_name.split('@').next().unwrap();
            let names = std::process::Command::new("epmd")
                .args(["-port", &port.to_string(), "-names"])
                .output()
                .expect("run epmd -names");
            let names = String::from_utf8_lossy(&names.stdout);
            assert!(
                names.contains(&format!("name {short} ")),
                "node must register with the epmd on ERL_EPMD_PORT={port}; it lists: {names}"
            );
            stop_workspace(env, paths, Some(&tw.id), false, None).expect("graceful stop");
        });
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_same_name_under_another_home_reports_name_in_use_integration() {
        // BT-5396: two homes, one epmd, one workspace name. The second start
        // must say the node name is taken, not time out waiting for a PID file.
        with_private_epmd_port(|_port| {
            // Snapshot the environment *after* the port is set (see above).
            let env = &crate::commands::test_support::node_env();
            let id = format!("integ_dup_{}", std::process::id());
            let project_path = crate::commands::test_support::stable_project_dir();
            let beam_paths = beam_dirs_for_tests();
            let config = test_workspace_config();

            let home_a = tempfile::TempDir::new().expect("tempdir");
            let home_b = tempfile::TempDir::new().expect("tempdir");
            let first = {
                let home_paths = BeamtalkPaths::for_root(home_a.path());
                let paths = &home_paths;
                get_or_start_workspace_with_retry(
                    env,
                    paths,
                    &project_path,
                    &id,
                    &beam_paths,
                    &config,
                )
                .0
            };
            let _guard = NodeGuard::new(&first);

            let home_paths = BeamtalkPaths::for_root(home_b.path());
            let paths = &home_paths;
            let started = std::time::Instant::now();
            let err = start_workspace(
                env,
                paths,
                &project_path,
                Some(&id),
                &beam_paths,
                &[],
                &config,
            )
            .expect_err("a second node with the same name must not start");
            let msg = err.to_string();
            assert!(msg.contains("already in use"), "got: {msg}");
            assert!(
                started.elapsed() < std::time::Duration::from_secs(25),
                "must not wait out the PID-file timeout"
            );
        });
    }

    #[test]
    #[cfg(unix)]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_stop_workspace_not_running_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "integ_stop_notrun");
        let project_path = crate::commands::test_support::stable_project_dir();
        let _ = create_workspace(env, paths, &project_path, Some(&tw.id)).unwrap();

        // Workspace exists but no node is running
        let result = stop_workspace(env, paths, Some(&tw.id), false, None);
        assert!(
            result.is_err(),
            "Stopping non-running workspace should fail"
        );
        let err = result.unwrap_err().to_string();
        assert!(
            err.contains("not running"),
            "Error should indicate workspace is not running, got: {err}"
        );
    }

    /// BT-7352: a node of another version was left running, and the start waited
    /// for it for over a minute. The versions are compared before a node is started
    /// (`get_or_start_workspace`), so this starts one directly.
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    #[serial(workspace_integration)]
    fn test_a_started_node_of_another_version_is_stopped_at_once_integration() {
        let env = &crate::commands::test_support::node_env();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        let tw = TestWorkspace::new(paths, "integ_other_version");
        let project_path = crate::commands::test_support::stable_project_dir();
        create_workspace(env, paths, &project_path, Some(&tw.id)).unwrap();

        let mut beam_paths = beam_dirs_for_tests();
        let ebin = tempfile::TempDir::new().unwrap();
        for file in fs::read_dir(&beam_paths.workspace_ebin).unwrap() {
            let file = file.unwrap();
            fs::copy(file.path(), ebin.path().join(file.file_name())).unwrap();
        }
        let app = ebin.path().join("beamtalk_workspace.app");
        let version = beamtalk_repl_protocol::handshake::beamtalk_version();
        let text = fs::read_to_string(&app).unwrap();
        assert!(text.contains(version), "the runtime is of this version");
        fs::write(&app, text.replace(version, "0.0.0-stale")).unwrap();
        beam_paths.workspace_ebin = ebin.path().to_path_buf();

        let error = start_detached_node(
            env,
            paths,
            &tw.id,
            &beam_paths,
            &[],
            &test_workspace_config(),
        )
        .expect_err("the node refuses this command")
        .to_string();
        assert!(error.starts_with("Version mismatch: "), "{error}");
        assert!(error.contains("0.0.0-stale"), "{error}");
        assert!(error.contains("it was stopped again"), "{error}");
        assert!(get_node_info(paths, &tw.id).unwrap().is_none());
        assert!(
            !tw.dir().join("pid").exists(),
            "nothing is left of the start"
        );
        let node_name = beamtalk_workspace::workspace_node_name(&tw.id);
        assert!(!beamtalk_workspace::epmd::is_registered(&node_name).unwrap());
    }
}
