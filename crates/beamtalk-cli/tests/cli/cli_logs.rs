// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk workspace logs`.
//!
//! `logs` is a pure file-reading command. Most tests here cover the
//! resolution/validation surface reachable without a live node: missing
//! workspace, unknown workspace name, and invalid `--level`/`--format`
//! argument values. Two go further: a closed-stdout test that writes a log
//! file by hand, and `logs_of_a_freshly_started_workspace_are_not_empty`
//! (BT-5507), which starts a real BEAM node and stops it on drop.

use crate::cli_common;

use predicates::str::contains;

#[test]
fn logs_without_workspace_in_cwd_errors() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "logs"])
        .assert()
        .failure()
        .stderr(contains("No workspace found"));
}

#[test]
fn logs_with_unknown_workspace_name_errors() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "logs", "no-such-workspace-12345"])
        .assert()
        .failure()
        .stderr(contains("does not exist"));
}

#[test]
fn logs_with_invalid_level_errors_before_resolving_workspace() {
    // clap rejects the bad `--level` (usage error, exit 2) before any
    // workspace resolution, even with no workspace present.
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "logs", "--level", "catastrophic"])
        .assert()
        .failure()
        .code(2)
        .stderr(contains("Unknown log level"));
}

#[test]
fn logs_with_invalid_format_errors_before_resolving_workspace() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["workspace", "logs", "--log-format", "yaml"])
        .assert()
        .failure()
        .stderr(contains("invalid value 'yaml'"));
}

#[test]
fn logs_valid_level_and_format_still_fails_without_a_workspace() {
    // Sanity check that valid --level/--format values pass parsing and the
    // command still correctly falls through to workspace resolution.
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "workspace",
            "logs",
            "--level",
            "warning",
            "--log-format",
            "json",
        ])
        .assert()
        .failure()
        .stderr(contains("No workspace found"));
}

/// Create a stopped workspace `name` under a hermetic `BEAMTALK_HOME` and
/// return its log file path (the file itself is not created).
fn workspace_log_path(
    project: &std::path::Path,
    home: &std::path::Path,
    name: &str,
) -> std::path::PathBuf {
    cli_common::beamtalk()
        .current_dir(project)
        .env("BEAMTALK_HOME", home)
        .args(["workspace", "create", name])
        .assert()
        .success();
    let out = cli_common::beamtalk()
        .current_dir(project)
        .env("BEAMTALK_HOME", home)
        .args(["workspace", "logs", name, "--path"])
        .assert()
        .success()
        .get_output()
        .stdout
        .clone();
    std::path::PathBuf::from(String::from_utf8(out).expect("utf8 path").trim())
}

/// `workspace logs | head` closes stdout early. That must not panic in
/// `println!` ("failed printing to stdout: Broken pipe"); the reader hanging
/// up is not an error.
#[test]
fn logs_does_not_panic_when_stdout_is_closed_early() {
    let project = cli_common::fixture_project();
    let home = tempfile::tempdir().expect("home tempdir");
    let log = workspace_log_path(project.path(), home.path(), "bp");

    // 50 lines of ~8 KB each is far more than any pipe buffer holds, so the
    // writer is guaranteed to hit EPIPE once the read end is gone.
    let line = format!("{{\"level\":\"info\",\"msg\":\"{}\"}}\n", "x".repeat(8000));
    std::fs::write(&log, line.repeat(60)).expect("write log");

    let mut child = cli_common::beamtalk_std()
        .current_dir(project.path())
        .env("BEAMTALK_HOME", home.path())
        .args(["workspace", "logs", "bp"])
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("spawn beamtalk");
    // Hang up before the child has started writing.
    drop(child.stdout.take());
    let out = child.wait_with_output().expect("wait");

    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !stderr.contains("panicked"),
        "broken pipe must not panic; stderr: {stderr}"
    );
    assert!(
        out.status.success(),
        "broken pipe should exit quietly, got {:?}; stderr: {stderr}",
        out.status
    );
}

/// Stops the named workspace on drop, so a failed assertion cannot leak a node.
struct StopWorkspaceOnDrop<'a> {
    project: &'a std::path::Path,
    home: &'a std::path::Path,
    name: String,
}

impl Drop for StopWorkspaceOnDrop<'_> {
    fn drop(&mut self) {
        let _ = cli_common::beamtalk()
            .current_dir(self.project)
            .env("BEAMTALK_HOME", self.home)
            .args(["workspace", "stop", &self.name])
            .output();
    }
}

/// BT-5507: a running workspace's `workspace logs` must print at least one
/// JSON log line straight after the workspace is up (macOS printed nothing).
#[test]
fn logs_of_a_freshly_started_workspace_are_not_empty() {
    let project = cli_common::fixture_project();
    let home = tempfile::tempdir().expect("home tempdir");
    // Unique name: the node name is machine-global (epmd), so a fixed name
    // collides with any other running workspace of the same name.
    let name = format!("logs-hot-{}", std::process::id());
    let run = |args: &[&str]| {
        cli_common::beamtalk()
            .current_dir(project.path())
            .env("BEAMTALK_HOME", home.path())
            .args(args)
            .output()
            .expect("run beamtalk")
    };
    let _stop = StopWorkspaceOnDrop {
        project: project.path(),
        home: home.path(),
        name: name.clone(),
    };

    let created = run(&["workspace", "create", &name, "--background"]);
    assert!(
        created.status.success(),
        "create --background failed: {}",
        String::from_utf8_lossy(&created.stderr)
    );
    let logs = run(&["workspace", "logs", &name]);
    let stdout = String::from_utf8_lossy(&logs.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&logs.stderr).into_owned();
    let path = run(&["workspace", "logs", &name, "--path"]);
    let path = String::from_utf8_lossy(&path.stdout).trim().to_owned();
    let diag = format!(
        "log path: {path}; size: {:?}; stderr: {stderr}",
        std::fs::metadata(&path).map(|m| m.len())
    );
    assert!(logs.status.success(), "logs failed: {diag}");
    let lines: Vec<&str> = stdout.lines().filter(|l| !l.is_empty()).collect();
    assert!(!lines.is_empty(), "no log lines on stdout; {diag}");
    for l in &lines {
        let v: serde_json::Value =
            serde_json::from_str(l).unwrap_or_else(|e| panic!("not JSON ({e}): {l}"));
        assert!(v.get("level").is_some(), "no level field: {l}");
    }
    assert_eq!(stderr, "", "stderr must be empty");
}
