// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A workspace under a `HOME` that is not the user's profile directory.
//!
//! BT-5658: the CLI resolved the workspace directory with `beamtalk_env`,
//! whose home on Windows was the OS profile folder (`HOME` ignored); the node
//! resolved it with `beamtalk_platform`, which reads `HOME` first. A caller
//! with `HOME` set elsewhere (beamtalk-uat's isolated environment, Git Bash,
//! CI) got a node that wrote its `port` file under `$HOME\.beamtalk` while
//! the CLI waited for it under the profile. Pinning `BEAMTALK_HOME` on the
//! nodes the CLI starts fixed that, but the CLI's own state (`create`,
//! `list`, `prune`, `logs`) still lived under the profile, shared with the
//! runner's real `~\.beamtalk`. Both sides now resolve `<home>` the same
//! way, `HOME` first, on every platform.
//!
//! No `BEAMTALK_HOME` here: an override makes both sides agree and hides the
//! bug.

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

    /// Run `workspace prune --project <name>` until `dir` is gone, for up to
    /// 30s, and answer the last run's output. `stop` can return while the
    /// node is still exiting and holding `workspace.log` open (Windows
    /// refuses to delete an open file), so a single prune can race it.
    fn prune_until_gone(&self, dir: &std::path::Path) -> String {
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        let mut last = String::new();
        while dir.exists() && std::time::Instant::now() < deadline {
            let out = cli_common::output_within(
                self.command(&["workspace", "prune", "--project", &self.name]),
                std::time::Duration::from_mins(1),
            )
            .unwrap_or_else(|e| panic!("`workspace prune` did not return: {e}"));
            last = format!(
                "stdout: {}\nstderr: {}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            );
            if dir.exists() {
                std::thread::sleep(std::time::Duration::from_millis(500));
            }
        }
        last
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

/// The OS profile folder's workspace directory for `name`: where the CLI
/// used to put state on Windows whatever `HOME` said.
fn profile_workspace_dir(name: &str) -> Option<std::path::PathBuf> {
    dirs::home_dir().map(|p| p.join(".beamtalk").join("workspaces").join(name))
}

/// `workspace create`, `list` and `prune` keep their state under
/// `$HOME\.beamtalk` when `HOME` is not the profile directory, and write
/// nothing under the profile's `.beamtalk`.
///
/// Runs on Windows, where `HOME` and the profile differ; elsewhere `HOME`
/// *is* the OS home, so it is ignored with the other live-workspace tests.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn workspace_state_lives_under_home_not_the_profile() {
    let project = cli_common::fixture_project();
    let home = tempfile::tempdir().expect("home tempdir");
    let home_path = beamtalk_core::paths::canonicalize(home.path()).expect("canonical home");
    let mut guard = Cleanup {
        project: project.path().to_path_buf(),
        home: home_path.clone(),
        name: format!("bt-home-{}", std::process::id()),
        dir: None,
        node: None,
    };
    let in_profile = profile_workspace_dir(&guard.name)
        .filter(|d| !d.starts_with(&home_path))
        .expect("an OS profile directory distinct from the temp HOME");
    let under_home = home_path
        .join(".beamtalk")
        .join("workspaces")
        .join(&guard.name);
    // create
    let created = cli_common::output_within(
        guard.command(&["workspace", "create", &guard.name, "--background"]),
        std::time::Duration::from_mins(2),
    );
    guard.record_node();
    let created = created.unwrap_or_else(|e| panic!("`workspace create` did not return: {e}"));
    assert!(
        created.status.success(),
        "workspace create failed: {}",
        String::from_utf8_lossy(&created.stderr)
    );
    assert!(
        under_home.is_dir(),
        "create must keep state under $HOME\\.beamtalk ({}); the CLI used {:?}",
        under_home.display(),
        guard.dir
    );
    let dir = guard
        .dir
        .clone()
        .expect("`workspace logs --path` names a directory");
    let dir = beamtalk_core::paths::canonicalize(&dir).unwrap_or(dir);
    assert!(
        dir.starts_with(&home_path),
        "`workspace logs --path` must point under HOME={}, got {}",
        home_path.display(),
        dir.display()
    );
    assert!(
        !in_profile.exists(),
        "create wrote state under the profile: {}",
        in_profile.display()
    );

    let log = |name: &str| match std::fs::read(under_home.join(name)) {
        Ok(text) => String::from_utf8_lossy(&text).into_owned(),
        Err(error) => format!("({error})"),
    };
    let run = |args: &[&str]| {
        let out = cli_common::output_within(guard.command(args), std::time::Duration::from_mins(2))
            .unwrap_or_else(|e| panic!("`beamtalk {}` did not return: {e}", args.join(" ")));
        assert!(
            out.status.success(),
            "`beamtalk {}` failed under HOME={}:\nstdout: {}\nstderr: {}\nstartup.log: {}\nworkspace.log: {}",
            args.join(" "),
            home_path.display(),
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr),
            log("startup.log"),
            log("workspace.log")
        );
        String::from_utf8_lossy(&out.stdout).into_owned()
    };

    // list
    let listed = run(&["workspace", "list", "--format", "json"]);
    assert!(
        listed.contains(&guard.name),
        "`workspace list` under HOME must show {}: {listed}",
        guard.name
    );

    // prune (after stop)
    run(&["workspace", "stop", &guard.name]);
    let pruned = guard.prune_until_gone(&under_home);
    assert!(
        !under_home.exists(),
        "prune must remove {} from $HOME\\.beamtalk:\n{pruned}",
        under_home.display()
    );
    let listed = run(&["workspace", "list", "--format", "json"]);
    assert!(
        !listed.contains(&guard.name),
        "pruned workspace still listed: {listed}"
    );
    assert!(
        !in_profile.exists(),
        "a command wrote state under the profile: {}",
        in_profile.display()
    );
}
