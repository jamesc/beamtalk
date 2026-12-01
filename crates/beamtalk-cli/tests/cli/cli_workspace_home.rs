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

/// A workspace started by this test. On drop: stop it, kill the node by the
/// PID it wrote if `stop` could not (a node whose port the CLI never learned
/// has no `node.info`), and remove its directory.
struct Cleanup {
    project: std::path::PathBuf,
    home: std::path::PathBuf,
    name: String,
}

impl Cleanup {
    fn command(&self) -> assert_cmd::Command {
        let mut cmd = cli_common::beamtalk();
        cmd.current_dir(&self.project)
            .env("HOME", &self.home)
            .envs(cli_common::mise_dirs_of_real_home())
            .env_remove("BEAMTALK_HOME");
        cmd
    }
}

impl Drop for Cleanup {
    fn drop(&mut self) {
        // Best-effort: a panic here (say the binary is missing) while the
        // test body is already unwinding would abort the whole test binary.
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| self.clean_up()));
    }
}

impl Cleanup {
    fn clean_up(&self) {
        let log_path = self
            .command()
            .args(["workspace", "logs", &self.name, "--path"])
            .output()
            .ok()
            .map(|o| String::from_utf8_lossy(&o.stdout).trim().to_owned())
            .filter(|p| !p.is_empty())
            .map(std::path::PathBuf::from);
        let _ = self
            .command()
            .args(["workspace", "stop", "--force", &self.name])
            .timeout(std::time::Duration::from_mins(1))
            .output();
        let Some(dir) = log_path.as_deref().and_then(std::path::Path::parent) else {
            return;
        };
        if let Some(pid) = std::fs::read_to_string(dir.join("pid"))
            .ok()
            .and_then(|s| s.trim().parse::<u32>().ok())
            .filter(|&p| p != 0)
        {
            kill(pid);
        }
        let _ = std::fs::remove_dir_all(dir);
    }
}

#[cfg(windows)]
fn kill(pid: u32) {
    let _ = std::process::Command::new("taskkill")
        .args(["/F", "/T", "/PID", &pid.to_string()])
        .output();
}

#[cfg(not(windows))]
fn kill(pid: u32) {
    let _ = std::process::Command::new("kill")
        .args(["-9", &pid.to_string()])
        .output();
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
    let guard = Cleanup {
        project: project.path().to_path_buf(),
        home: home.path().to_path_buf(),
        name: format!("bt5658-{}", std::process::id()),
    };

    let mut create = cli_common::beamtalk_std();
    create
        .current_dir(project.path())
        .env("HOME", home.path())
        .envs(cli_common::mise_dirs_of_real_home())
        .env_remove("BEAMTALK_HOME")
        .args(["workspace", "create", &guard.name, "--background"]);
    let out = cli_common::output_within(create, std::time::Duration::from_mins(2))
        .unwrap_or_else(|e| panic!("`workspace create --background` did not return: {e}"));
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        out.status.success(),
        "workspace create --background failed under HOME={}:\nstdout: {stdout}\nstderr: {stderr}",
        home.path().display()
    );

    let status = guard
        .command()
        .args(["workspace", "status", &guard.name])
        .timeout(std::time::Duration::from_mins(1))
        .output()
        .expect("run workspace status");
    assert!(
        status.status.success(),
        "workspace status failed after create: {}",
        String::from_utf8_lossy(&status.stderr)
    );
}
