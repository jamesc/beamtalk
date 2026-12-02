// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5658: a workspace starts when the caller's `HOME` is not the user's
//! profile directory.
//!
//! The CLI resolves the workspace directory with `beamtalk_env`, whose home
//! on Windows is the OS profile folder (`HOME` is ignored); the node resolves
//! the same directory with `beamtalk_platform`, which reads `HOME` first. A
//! caller with `HOME` set elsewhere (beamtalk-uat's isolated environment, Git
//! Bash, CI) got a node that wrote its `port` file under `$HOME\.beamtalk`
//! while the CLI waited for it under the profile, and every workspace start
//! failed with "BEAM node did not report its port".
//!
//! No `BEAMTALK_HOME` here: an override makes both sides agree and hides the
//! bug. So on Windows this test's workspace state lands in the runner's real
//! `~\.beamtalk` (Rust cannot be pointed anywhere else); the workspace has a
//! per-run name and is stopped and removed on drop.

use crate::cli_common;

/// The environment every command in this test runs with: `HOME` away from
/// the profile, the real toolchain still reachable, and no `BEAMTALK_HOME`.
fn isolate_home<'a>(
    cmd: &'a mut std::process::Command,
    project: &std::path::Path,
    home: &std::path::Path,
) -> &'a mut std::process::Command {
    cmd.current_dir(project)
        .env("HOME", home)
        .envs(cli_common::mise_dirs_of_real_home())
        .env_remove("BEAMTALK_HOME")
}

/// A workspace started by this test. On drop: stop it; if `stop` could not
/// (a node whose port the CLI never learned has no `node.info`), kill the
/// node by the PID it wrote, but only while that PID still has the start
/// time recorded when `create` returned; then remove its directory.
struct Cleanup {
    project: std::path::PathBuf,
    home: std::path::PathBuf,
    name: String,
    /// The CLI's directory for this workspace, and the node it holds.
    dir: Option<std::path::PathBuf>,
    node: Option<(u32, Option<u64>)>,
}

impl Cleanup {
    fn command(&self, args: &[&str]) -> std::process::Command {
        let mut cmd = cli_common::beamtalk_std();
        isolate_home(&mut cmd, &self.project, &self.home).args(args);
        cmd
    }

    /// Record the workspace directory the CLI uses and the node whose PID
    /// it holds, now, while that PID can only be our node.
    fn record_node(&mut self) {
        let dir = self
            .command(&["workspace", "logs", &self.name, "--path"])
            .output()
            .ok()
            .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_owned())
            .filter(|p| !p.is_empty())
            .and_then(|p| {
                std::path::Path::new(&p)
                    .parent()
                    .map(std::path::Path::to_path_buf)
            });
        self.node = dir
            .as_deref()
            .and_then(|d| std::fs::read_to_string(d.join("pid")).ok())
            .and_then(|s| s.trim().parse::<u32>().ok())
            .filter(|&pid| pid != 0)
            .map(|pid| (pid, beamtalk_workspace::pid_liveness::proc_start_time(pid)));
        self.dir = dir;
    }

    fn clean_up(&self) {
        let _ = cli_common::output_within(
            self.command(&["workspace", "stop", "--force", &self.name]),
            std::time::Duration::from_mins(1),
        );
        if let Some((pid, Some(started))) = self.node {
            let _ = beamtalk_workspace::pid_liveness::kill_process(pid, None, || {
                beamtalk_workspace::pid_liveness::proc_start_time(pid) == Some(started)
            });
        }
        if let Some(dir) = &self.dir {
            let _ = std::fs::remove_dir_all(dir);
        }
    }
}

impl Drop for Cleanup {
    fn drop(&mut self) {
        // Best-effort: a panic here while the test body is already unwinding
        // would abort the whole test binary.
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| self.clean_up()));
    }
}

/// `workspace create --background` under a `HOME` that is not the profile
/// directory reports its port and leaves a workspace `status` can reach.
///
/// Runs on Windows, where the bug was; elsewhere `HOME` *is* Rust's home,
/// so it would only repeat the other live-workspace tests and is ignored
/// with them.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn create_background_reports_its_port_when_home_is_not_the_profile_bt_5658() {
    let project = cli_common::fixture_project();
    let home = tempfile::tempdir().expect("home tempdir");
    let mut guard = Cleanup {
        project: project.path().to_path_buf(),
        home: home.path().to_path_buf(),
        name: format!("bt5658-{}", std::process::id()),
        dir: None,
        node: None,
    };

    let create = guard.command(&["workspace", "create", &guard.name, "--background"]);
    let created = cli_common::output_within(create, std::time::Duration::from_mins(2));
    guard.record_node();
    let out =
        created.unwrap_or_else(|e| panic!("`workspace create --background` did not return: {e}"));
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "workspace create --background failed under HOME={}:\nstdout: {stdout}\nstderr: {stderr}",
        home.path().display()
    );

    let status = cli_common::output_within(
        guard.command(&["workspace", "status", &guard.name]),
        std::time::Duration::from_mins(1),
    )
    .unwrap_or_else(|e| panic!("`workspace status` did not return: {e}"));
    assert!(
        status.status.success(),
        "workspace status failed after create: {}",
        String::from_utf8_lossy(&status.stderr)
    );
}
