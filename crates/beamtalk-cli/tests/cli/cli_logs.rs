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

// The BT-5507 live-node test below is Unix-only: it reproduces uat's isolated
// Unix environment (HOME, XDG_*, TMPDIR), which has no Windows equivalent, and
// BT-5507 is a macOS/Linux report. On Windows the node did not report its port
// under that environment, which says nothing about `workspace logs`.

/// The environment beamtalk-uat gives every `beamtalk` call: an isolated
/// `HOME` and XDG dirs, a fresh `TMPDIR`, and a private epmd port
/// (`ERL_EPMD_PORT`). BT-5507 only showed up under it, not under a bare
/// `BEAMTALK_HOME` override.
#[cfg(unix)]
struct IsolatedEnv {
    vars: Vec<(&'static str, std::ffi::OsString)>,
    epmd_port: u16,
}

#[cfg(unix)]
impl IsolatedEnv {
    fn new(root: &std::path::Path) -> Self {
        let home = root.join("home");
        let tmp = root.join("tmp");
        std::fs::create_dir_all(&home).expect("mkdir home");
        std::fs::create_dir_all(&tmp).expect("mkdir tmp");
        let epmd_port = std::net::TcpListener::bind("127.0.0.1:0")
            .expect("bind a free port")
            .local_addr()
            .expect("local addr")
            .port();
        let mut vars: Vec<(&'static str, std::ffi::OsString)> = vec![
            ("HOME", home.clone().into()),
            ("XDG_CONFIG_HOME", home.join(".config").into()),
            ("XDG_CACHE_HOME", home.join(".cache").into()),
            ("XDG_DATA_HOME", home.join(".local/share").into()),
            ("TMPDIR", tmp.into()),
            ("ERL_EPMD_PORT", epmd_port.to_string().into()),
        ];
        // A mise-managed `erl` shim keeps its installs under the real HOME;
        // point mise at them so the isolated HOME does not hide the toolchain.
        if let Some(real_home) = std::env::var_os("HOME").map(std::path::PathBuf::from) {
            for (var, rel) in [
                ("MISE_DATA_DIR", ".local/share/mise"),
                ("MISE_CONFIG_DIR", ".config/mise"),
                ("MISE_CACHE_DIR", ".cache/mise"),
            ] {
                if std::env::var_os(var).is_none() {
                    vars.push((var, real_home.join(rel).into()));
                }
            }
        }
        Self { vars, epmd_port }
    }

    fn command(&self, cwd: &std::path::Path) -> assert_cmd::Command {
        let mut cmd = cli_common::beamtalk();
        cmd.current_dir(cwd).envs(self.vars.iter().cloned());
        cmd
    }
}

/// Stops the named workspace (and the private epmd) on drop, so a failed
/// assertion cannot leak a node.
#[cfg(unix)]
struct StopWorkspaceOnDrop<'a> {
    env: &'a IsolatedEnv,
    project: std::path::PathBuf,
    name: String,
}

#[cfg(unix)]
impl Drop for StopWorkspaceOnDrop<'_> {
    fn drop(&mut self) {
        let _ = self
            .env
            .command(&self.project)
            .args(["workspace", "stop", "--force", &self.name])
            .output();
        let _ = std::process::Command::new("epmd")
            .args(["-port", &self.env.epmd_port.to_string(), "-kill"])
            .output();
    }
}

/// BT-5507: a running workspace's `workspace logs` must print at least one
/// JSON log line straight after the workspace is up, under beamtalk-uat's
/// isolated environment (macOS printed nothing).
#[cfg(unix)]
#[test]
fn logs_of_a_freshly_started_workspace_are_not_empty() {
    let root = tempfile::tempdir().expect("root tempdir");
    let env = IsolatedEnv::new(root.path());
    let work = root.path().join("work");
    std::fs::create_dir_all(&work).expect("mkdir work");
    env.command(&work).args(["new", "p"]).assert().success();
    let project = work.join("p");

    // Unique name: kept distinct from any other workspace of the same name.
    let name = format!("logs-hot-{}", std::process::id());
    let _stop = StopWorkspaceOnDrop {
        env: &env,
        project: project.clone(),
        name: name.clone(),
    };

    let created = env
        .command(&project)
        .args(["workspace", "create", &name, "--background"])
        .output()
        .expect("run create");
    assert!(
        created.status.success(),
        "create --background failed: {}",
        String::from_utf8_lossy(&created.stderr)
    );
    let logs = env
        .command(&project)
        .args(["workspace", "logs", &name])
        .output()
        .expect("run logs");
    let stdout = String::from_utf8_lossy(&logs.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&logs.stderr).into_owned();
    let path = env
        .command(&project)
        .args(["workspace", "logs", &name, "--path"])
        .output()
        .expect("run logs --path");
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
