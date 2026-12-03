// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5641: no BEAM the LSP started outlives it. The steps are
//! beamtalk-uat's J6 "the LSP exits on the exit notification after shutdown"
//! (initialize, initialized, shutdown, exit) and its AST-mode case (no
//! workspace root). Before the fix the `erl` probes the server starts on
//! `initialized` (OTP lib dir, OTP version/ebin discovery, type specs) were
//! still running when `exit` ended the process with `std::process::exit`,
//! which runs no `Drop`; macOS has no parent-death signal, so they lived on.
//!
//! An `erl` shim first on `PATH` records each BEAM's pid and makes it sleep
//! before its real work, standing in for a cold macOS start, so every one is
//! still running when `exit` arrives. After the server has exited each
//! recorded BEAM must be gone. Unix only: the shim is a shell script, and on
//! Windows the server's kill-on-close job covers this.

#![cfg(unix)]

mod support;

use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{Duration, Instant};

/// The real `erl` on `PATH`.
fn real_erl() -> PathBuf {
    let path = std::env::var_os("PATH").expect("PATH");
    std::env::split_paths(&path)
        .map(|dir| dir.join("erl"))
        .find(|p| p.is_file())
        .expect("erl on PATH (the LSP starts BEAMs through it)")
}

/// Write the `erl` shim into `dir`: log `$$` to `log`, then `exec` the real
/// `erl` with a leading `-eval` that sleeps, so the BEAM keeps the shim's
/// pid and is still starting when the client sends `exit`.
fn write_shim(dir: &Path, log: &Path) {
    let shim = dir.join("erl");
    let script = format!(
        "#!/bin/sh\necho $$ >> '{}'\nexec '{}' -eval 'timer:sleep(30000)' \"$@\"\n",
        log.display(),
        real_erl().display()
    );
    std::fs::write(&shim, script).expect("write erl shim");
    let mut perms = std::fs::metadata(&shim)
        .expect("shim metadata")
        .permissions();
    std::os::unix::fs::PermissionsExt::set_mode(&mut perms, 0o755);
    std::fs::set_permissions(&shim, perms).expect("chmod erl shim");
}

/// The pids the shim has logged so far.
fn logged_pids(log: &Path) -> Vec<u32> {
    std::fs::read_to_string(log)
        .unwrap_or_default()
        .lines()
        .filter_map(|l| l.trim().parse().ok())
        .collect()
}

/// Whether `pid` is a live process (not gone, not a zombie awaiting reaping).
fn alive(pid: u32) -> bool {
    let out = Command::new("ps")
        .args(["-o", "stat=", "-p", &pid.to_string()])
        .output()
        .expect("run ps");
    let stat = String::from_utf8_lossy(&out.stdout);
    let stat = stat.trim();
    !stat.is_empty() && !stat.starts_with('Z')
}

/// Open a file and ask hover, completion and documentSymbol, as uat's
/// `lsp/hover`, `lsp/completion` and `lsp/document_symbol` do (ids 10-13),
/// waiting for each reply before `shutdown`.
fn send_navigation_requests(
    stdin: &mut std::process::ChildStdin,
    rx: &std::sync::mpsc::Receiver<serde_json::Value>,
    root: &Path,
) {
    let uri = format!("file://{}/Counter.bt", root.to_string_lossy());
    let text = "Object subclass: Counter\n  increment => 1\n";
    support::send(
        stdin,
        &serde_json::json!({"jsonrpc": "2.0", "method": "textDocument/didOpen",
            "params": {"textDocument": {"uri": uri, "languageId": "beamtalk", "version": 1, "text": text}}}),
    );
    let at =
        serde_json::json!({"textDocument": {"uri": uri}, "position": {"line": 1, "character": 3}});
    for (id, method, params) in [
        (10, "textDocument/hover", at.clone()),
        (11, "textDocument/completion", at),
        (
            12,
            "textDocument/documentSymbol",
            serde_json::json!({"textDocument": {"uri": uri}}),
        ),
    ] {
        support::send(
            stdin,
            &serde_json::json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params}),
        );
        let reply = support::reply(rx, id);
        assert!(reply.get("error").is_none(), "{method} failed: {reply}");
    }
}

/// Run the uat steps against a server whose `erl` is the shim, with `root`
/// as the workspace root (`None`: AST mode), and assert no logged BEAM
/// survives the server.
fn assert_no_beam_outlives_the_server(root: Option<&Path>, with_requests: bool) {
    let scratch = tempfile::tempdir().expect("tempdir");
    let shim_dir = scratch.path().join("bin");
    std::fs::create_dir(&shim_dir).expect("shim dir");
    let log = scratch.path().join("erl-pids.log");
    write_shim(&shim_dir, &log);
    let path = std::env::join_paths(std::iter::once(shim_dir.clone()).chain(
        std::env::split_paths(&std::env::var_os("PATH").expect("PATH")),
    ))
    .expect("join PATH");

    let mut cmd = Command::new(env!("CARGO_BIN_EXE_beamtalk-lsp"));
    cmd.current_dir(root.unwrap_or_else(|| scratch.path()))
        .env("PATH", path);
    let (mut child, mut stdin, rx) = support::start_initialized(cmd, root);

    // `initialized` starts the probes; wait until one BEAM is running.
    let deadline = Instant::now() + Duration::from_secs(30);
    while logged_pids(&log).is_empty() {
        assert!(
            Instant::now() < deadline,
            "beamtalk-lsp started no BEAM within 30s of `initialized`"
        );
        // sleep: polling the shim's pid log.
        std::thread::sleep(Duration::from_millis(20));
    }

    if with_requests {
        send_navigation_requests(&mut stdin, &rx, root.expect("workspace root"));
    }
    support::shutdown_and_exit(&mut stdin, &rx);
    let status = support::wait_exit(&mut child, Duration::from_secs(10));
    drop(stdin);

    let pids = logged_pids(&log);
    let survivors: Vec<u32> = pids.iter().copied().filter(|&p| alive(p)).collect();
    // Never leave a BEAM behind on the test machine, pass or fail.
    for pid in &survivors {
        let _ = Command::new("kill").args(["-9", &pid.to_string()]).status();
    }
    assert!(
        survivors.is_empty(),
        "BEAMs started by beamtalk-lsp outlived it: {survivors:?} (all started: {pids:?})"
    );
    assert_eq!(status.code(), Some(0), "exit status after shutdown + exit");
}

#[test]
fn no_beam_outlives_exit_after_shutdown_with_a_workspace_bt_5641() {
    let project = tempfile::tempdir().expect("project");
    assert_no_beam_outlives_the_server(Some(project.path()), false);
}

#[test]
fn no_beam_outlives_exit_after_shutdown_in_ast_mode_bt_5641() {
    assert_no_beam_outlives_the_server(None, false);
}

/// BT-5629: a normal `shutdown` + `exit` after hover, completion and
/// documentSymbol leaves no BEAM behind either.
#[test]
fn no_beam_outlives_exit_after_navigation_requests_bt_5629() {
    let project = tempfile::tempdir().expect("project");
    assert_no_beam_outlives_the_server(Some(project.path()), true);
}
