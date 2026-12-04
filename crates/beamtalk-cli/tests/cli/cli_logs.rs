// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk workspace logs`.
//!
//! `logs` is a pure file-reading command. Most tests here cover the
//! resolution/validation surface reachable without a live node: missing
//! workspace, unknown workspace name, and invalid `--level`/`--format`
//! argument values. Others go further: a closed-stdout test that writes a log
//! file by hand, and the BT-5507 and BT-5739 tests, which start real BEAM
//! nodes and stop them on drop.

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
        vars.extend(cli_common::mise_dirs_of_real_home());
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

/// Run `workspace create <name> --background` then, straight after it
/// returns, `workspace logs <name>` (and, with `level_info`,
/// `--log-format json --level info`). Returns a diagnostic on failure: the
/// logs command failed, printed nothing, printed a non-JSON line or one
/// without `level`, printed no `info` line, or wrote to stderr.
#[cfg(unix)]
fn create_then_logs(
    env: &IsolatedEnv,
    project: &std::path::Path,
    name: &str,
    level_info: bool,
) -> Result<(), String> {
    let created = env
        .command(project)
        .args(["workspace", "create", name, "--background"])
        .output()
        .expect("run create");
    if !created.status.success() {
        return Err(format!(
            "{name}: create --background failed: {}",
            String::from_utf8_lossy(&created.stderr)
        ));
    }
    let mut args = vec!["workspace", "logs", name];
    if level_info {
        args.extend(["--log-format", "json", "--level", "info"]);
    }
    let logs = env.command(project).args(&args).output().expect("run logs");
    let stdout = String::from_utf8_lossy(&logs.stdout).into_owned();
    let stderr = String::from_utf8_lossy(&logs.stderr).into_owned();
    let path = env
        .command(project)
        .args(["workspace", "logs", name, "--path"])
        .output()
        .expect("run logs --path");
    let path = String::from_utf8_lossy(&path.stdout).trim().to_owned();
    let diag = format!(
        "{name} ({args:?}): log path: {path}; size at logs: {} bytes on stdout, \
         file size now: {:?}; stderr: {stderr}",
        stdout.len(),
        std::fs::metadata(&path).map(|m| m.len())
    );
    if !logs.status.success() {
        return Err(format!("logs failed: {diag}"));
    }
    let lines: Vec<&str> = stdout.lines().filter(|l| !l.is_empty()).collect();
    if lines.is_empty() {
        return Err(format!("no log lines on stdout; {diag}"));
    }
    let mut saw_info = false;
    for l in &lines {
        let v: serde_json::Value =
            serde_json::from_str(l).map_err(|e| format!("not JSON ({e}): {l}; {diag}"))?;
        match v.get("level").and_then(serde_json::Value::as_str) {
            Some("info") => saw_info = true,
            Some(_) => {}
            None => return Err(format!("no level field: {l}; {diag}")),
        }
    }
    if !saw_info {
        return Err(format!("no info line on stdout; {diag}"));
    }
    if !stderr.is_empty() {
        return Err(format!("stderr must be empty; {diag}"));
    }
    Ok(())
}

/// Creates a project under `IsolatedEnv` and returns its path.
#[cfg(unix)]
fn new_isolated_project(env: &IsolatedEnv, root: &std::path::Path) -> std::path::PathBuf {
    let work = root.join("work");
    std::fs::create_dir_all(&work).expect("mkdir work");
    env.command(&work).args(["new", "p"]).assert().success();
    work.join("p")
}

/// BT-5507: a running workspace's `workspace logs` must print at least one
/// JSON log line straight after the workspace is up, under beamtalk-uat's
/// isolated environment (macOS printed nothing).
#[cfg(unix)]
#[test]
fn logs_of_a_freshly_started_workspace_are_not_empty() {
    let root = tempfile::tempdir().expect("root tempdir");
    let env = IsolatedEnv::new(root.path());
    let project = new_isolated_project(&env, root.path());

    // Unique name: kept distinct from any other workspace of the same name.
    let name = format!("logs-hot-{}", std::process::id());
    let _stop = StopWorkspaceOnDrop {
        env: &env,
        project: project.clone(),
        name: name.clone(),
    };
    if let Err(e) = create_then_logs(&env, &project, &name, false) {
        panic!("{e}");
    }
}

/// BT-5507 regression: under parallel load, `workspace logs` straight after
/// `workspace create --background` returned saw an empty log, or one with no
/// `info` lines. The node's file logger (`logger_std_h`, `delayed_write`)
/// still held its startup lines in memory when `create` returned. Runs the
/// create-then-logs sequence for several workspaces at once, twice over;
/// every run must see its startup lines.
#[cfg(unix)]
#[test]
fn logs_after_create_background_see_startup_lines_under_parallel_load() {
    const PARALLEL: usize = 8;
    const ROUNDS: usize = 3;
    let root = tempfile::tempdir().expect("root tempdir");
    let env = IsolatedEnv::new(root.path());
    let project = new_isolated_project(&env, root.path());

    let mut failures = Vec::new();
    for round in 0..ROUNDS {
        let names: Vec<String> = (0..PARALLEL)
            .map(|i| format!("logs-par-{}-{round}-{i}", std::process::id()))
            .collect();
        let _stops: Vec<StopWorkspaceOnDrop<'_>> = names
            .iter()
            .map(|n| StopWorkspaceOnDrop {
                env: &env,
                project: project.clone(),
                name: n.clone(),
            })
            .collect();
        std::thread::scope(|s| {
            let handles: Vec<_> = names
                .iter()
                .enumerate()
                .map(|(i, n)| {
                    let (env, project) = (&env, &project);
                    s.spawn(move || create_then_logs(env, project, n, i % 2 == 1))
                })
                .collect();
            for h in handles {
                if let Err(e) = h.join().expect("worker thread panicked") {
                    failures.push(e);
                }
            }
        });
    }
    assert!(
        failures.is_empty(),
        "{} of {} create-then-logs runs missed startup lines:\n{}",
        failures.len(),
        PARALLEL * ROUNDS,
        failures.join("\n")
    );
}

/// BT-5739 regression: the detached workspace node must not keep a
/// descriptor that `workspace create --background` inherited from its caller.
///
/// The hang it fixes: on macOS Rust's std creates a pipe with `pipe()` and
/// sets `FD_CLOEXEC` in a second call, so in
/// `logs_after_create_background_see_startup_lines_under_parallel_load` one
/// thread's `create` could inherit another thread's `output()` stdout pipe.
/// The node it started then held that pipe's write end, so the other thread's
/// `output()` waited for an EOF that came only when the node stopped, after
/// all threads had joined: a deadlock, killed by nextest's 600 s timeout.
///
/// This test leaks the write end on purpose (any platform), so the mechanism
/// is deterministic: once `create` has exited and this process has dropped
/// its copy, the read end must see EOF while the node is still running.
#[cfg(unix)]
#[test]
fn detached_node_does_not_hold_descriptors_inherited_by_create() {
    use std::io::Read;
    use std::os::fd::AsRawFd;
    use std::os::unix::process::CommandExt;

    let root = tempfile::tempdir().expect("root tempdir");
    let env = IsolatedEnv::new(root.path());
    let project = new_isolated_project(&env, root.path());
    let name = format!("logs-fd-{}", std::process::id());
    let _stop = StopWorkspaceOnDrop {
        env: &env,
        project: project.clone(),
        name: name.clone(),
    };

    let (mut reader, writer) = std::io::pipe().expect("pipe");
    let writer_fd = writer.as_raw_fd();
    // Make the write end inheritable in the `create` child only, as the macOS
    // race leaves it; in this process it stays close-on-exec, so no other
    // test's child (under a threaded `cargo test`) can pick it up.
    let mut create = cli_common::beamtalk_std();
    create
        .current_dir(&project)
        .envs(env.vars.iter().cloned())
        .args(["workspace", "create", &name, "--background"]);
    // SAFETY: the closure calls only fcntl, which is async-signal-safe.
    unsafe {
        create.pre_exec(move || {
            if libc::fcntl(writer_fd, libc::F_SETFD, 0) == 0 {
                Ok(())
            } else {
                Err(std::io::Error::last_os_error())
            }
        });
    }
    let created = create.output().expect("run create");
    assert!(
        created.status.success(),
        "create --background failed: {}",
        String::from_utf8_lossy(&created.stderr)
    );
    drop(writer);

    // Read on a thread so a held pipe fails the test instead of hanging it.
    let (tx, rx) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let mut sink = Vec::new();
        let _ = tx.send(reader.read_to_end(&mut sink).map(|_| ()));
    });
    rx.recv_timeout(std::time::Duration::from_secs(20))
        .unwrap_or_else(|e| {
            panic!(
                "no EOF 20 s after `create --background` exited ({e}): the detached \
                 node '{name}' holds the pipe its launcher inherited (BT-5739)"
            )
        })
        .expect("read inherited pipe");

    // The node must still be up: EOF has to come from the node not holding
    // the pipe, not from the node having died.
    let status = env
        .command(&project)
        .args(["workspace", "status", &name])
        .output()
        .expect("run status");
    let stdout = String::from_utf8_lossy(&status.stdout);
    assert!(
        stdout.contains("Status:    running"),
        "workspace '{name}' should still be running; status stdout: {stdout}; stderr: {}",
        String::from_utf8_lossy(&status.stderr)
    );
}
