// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A REPL session leaves its project directory removable (BT-5756, BT-5757).
//!
//! beamtalk-uat's `repl.startup` runs `beamtalk repl` in a fresh project with
//! no workspace (and, on a fresh runner, no epmd) running, quits, stops the
//! workspace, and removes the project. On Windows the `rmdir` failed with
//! EBUSY: the workspace node was spawned with the project as its working
//! directory, the `epmd -daemon` it started inherited it, and on Windows
//! epmd keeps that directory (a process's cwd is an open handle there) for
//! as long as it runs, which is past every node.
//!
//! Each test gives its session a private epmd (`ERL_EPMD_PORT` on a free
//! port), so the node it starts is the one that starts epmd, as on a fresh
//! runner; the guard kills that epmd afterwards.
//!
//! Runs on Windows, where the directory is held; on Unix epmd moves to `/`
//! itself, so it would only repeat the other live-workspace tests and is
//! ignored with them.

use crate::cli_common;

/// Piped as uat's Windows driver pipes keystrokes (Enter is `\r`). The
/// relative path resolves only if the node's working directory is still the
/// project.
const PIPED_KEYSTROKES: &str = "File exists: \"beamtalk.toml\"\r";

/// Remove `dir`, retrying for a few seconds: `workspace stop` returns once
/// the node's process is gone, but Windows can take a moment to release
/// what it held. What still holds it after that is the bug.
fn remove_dir_within(dir: &std::path::Path) -> std::io::Result<()> {
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(15);
    loop {
        match std::fs::remove_dir_all(dir) {
            Ok(()) => return Ok(()),
            Err(e) if std::time::Instant::now() >= deadline => return Err(e),
            Err(_) => std::thread::sleep(std::time::Duration::from_millis(500)),
        }
    }
}

/// Run `beamtalk repl <extra>` in `project` on epmd `port`; the node finds
/// the project's `beamtalk.toml` by its relative path.
fn run_repl(project: &std::path::Path, epmd: &cli_common::PrivateEpmd, extra: &[&str]) {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .env("ERL_EPMD_PORT", epmd.0.to_string())
        .arg("repl")
        .args(extra)
        .write_stdin(PIPED_KEYSTROKES)
        .timeout(std::time::Duration::from_mins(4))
        .output()
        .expect("run beamtalk repl");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success() && stdout.lines().any(|l| l.trim() == "true"),
        "`beamtalk repl {}` did not find `beamtalk.toml` relative to the project:\n--- stdout ---\n{stdout}\n--- stderr ---\n{}",
        extra.join(" "),
        String::from_utf8_lossy(&out.stderr)
    );
}

/// uat `bench/perf.test.ts::repl.startup` / `repl.eval_rtt`: `beamtalk repl`
/// with no workspace running, Ctrl-D, `workspace stop`, then the project
/// directory can be removed.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn project_dir_is_removable_after_repl_and_workspace_stop_bt_5756() {
    let project = cli_common::fixture_project();
    // Declared after `project`, so the epmd is gone before the temp
    // directory's own cleanup runs.
    let epmd = cli_common::PrivateEpmd::new();
    let _stop = cli_common::WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };

    run_repl(project.path(), &epmd, &[]);

    let stopped = cli_common::beamtalk()
        .current_dir(project.path())
        .env("ERL_EPMD_PORT", epmd.0.to_string())
        .args(["workspace", "stop"])
        .timeout(std::time::Duration::from_mins(2))
        .output()
        .expect("run beamtalk workspace stop");
    assert!(
        stopped.status.success(),
        "workspace stop failed: {}",
        String::from_utf8_lossy(&stopped.stderr)
    );

    // The epmd the node started is still running, as it is on a uat runner.
    assert!(
        std::net::TcpStream::connect(("127.0.0.1", epmd.0)).is_ok(),
        "the workspace node should have started epmd on port {}",
        epmd.0
    );
    if let Err(e) = remove_dir_within(project.path()) {
        panic!(
            "the project directory {} cannot be removed after the REPL session \
             and `workspace stop` ({e}): something the session started still holds it",
            project.path().display()
        );
    }
}

/// The same for `beamtalk repl --foreground`, whose node the REPL stops
/// itself on exit.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn project_dir_is_removable_after_a_foreground_repl_bt_5756() {
    let project = cli_common::fixture_project();
    let epmd = cli_common::PrivateEpmd::new();

    run_repl(project.path(), &epmd, &["--foreground"]);

    if let Err(e) = remove_dir_within(project.path()) {
        panic!(
            "the project directory {} cannot be removed after `repl --foreground` \
             exited ({e}): something the session started still holds it",
            project.path().display()
        );
    }
}
