// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk-mcp --start` driven the way an MCP client drives it: stdin,
//! stdout and stderr all pipes (BT-5376).

use crate::cli_common;
use crate::cli_common::WorkspaceStopGuard;

use std::io::{BufRead, BufReader, Write};
use std::path::Path;
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::{Arc, Mutex, mpsc};
use std::time::{Duration, Instant};

/// Call `f` with each line of `pipe` (lossily decoded: a line in another code
/// page must not end the read early) until end of output, a read error, or
/// `f` returns `false`.
fn for_each_line(pipe: impl std::io::Read, mut f: impl FnMut(String) -> bool) {
    let mut reader = BufReader::new(pipe);
    let mut buf = Vec::new();
    loop {
        buf.clear();
        match reader.read_until(b'\n', &mut buf) {
            Ok(0) => return,
            Ok(_) => {
                let line = String::from_utf8_lossy(&buf);
                if !f(line.trim_end_matches(['\r', '\n']).to_owned()) {
                    return;
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {}
            Err(_) => return,
        }
    }
}

/// A newline-delimited JSON-RPC client of a `beamtalk-mcp` child, whose every
/// wait is bounded.
pub(crate) struct McpClient {
    child: Child,
    stdin: Option<ChildStdin>,
    /// Lines from stdout; `None` once it reaches end of output.
    lines: mpsc::Receiver<Option<String>>,
    stderr_eof: mpsc::Receiver<()>,
    stderr: Arc<Mutex<String>>,
}

impl McpClient {
    /// `beamtalk-mcp --start` in `project`, with this build's `beamtalk`
    /// first on PATH (`--start` runs `beamtalk workspace start`) and the usual
    /// subprocess-test environment (runtime dir, compiler port, caches).
    ///
    /// `beamtalk-mcp` is another crate's binary: `cargo test -p beamtalk-cli`
    /// alone does not rebuild it, so build the workspace (`just build`) first
    /// or this runs whatever `beamtalk-mcp` was built last.
    pub(crate) fn start(project: &Path) -> Self {
        let beamtalk = cli_common::beamtalk_binary();
        let bin_dir = beamtalk.parent().expect("beamtalk has a parent dir");
        Self::start_with_path_first(project, bin_dir)
    }

    /// `beamtalk-mcp --start` in `project` with `first` at the head of PATH.
    fn start_with_path_first(project: &Path, first: &Path) -> Self {
        Self::spawn(project, first, &["--start"], &[])
    }

    /// `beamtalk-mcp <args>` in `cwd` with `first` at the head of PATH and
    /// `extra_env` set on top of the usual subprocess-test environment.
    pub(crate) fn spawn(
        cwd: &Path,
        first: &Path,
        args: &[&str],
        extra_env: &[(&str, std::ffi::OsString)],
    ) -> Self {
        let mcp = beamtalk_workspace::resolve_sibling_binary("beamtalk-mcp")
            .expect("beamtalk-mcp binary not found; run `cargo build` first");
        Self::spawn_binary(&mcp, cwd, first, args, extra_env)
    }

    /// [`Self::spawn`] of the `beamtalk-mcp` at `mcp`.
    pub(crate) fn spawn_binary(
        mcp: &Path,
        cwd: &Path,
        first: &Path,
        args: &[&str],
        extra_env: &[(&str, std::ffi::OsString)],
    ) -> Self {
        cli_common::require_built_stdlib();
        let path = std::env::join_paths(std::iter::once(first.to_path_buf()).chain(
            std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default()),
        ))
        .expect("join PATH");
        let env: Vec<_> = cli_common::beamtalk_std()
            .get_envs()
            .filter_map(|(k, v)| v.map(|v| (k.to_owned(), v.to_owned())))
            .collect();
        let mut child = Command::new(mcp)
            .args(args)
            .envs(env)
            .env_remove("RUST_LOG")
            .env("PATH", path)
            .envs(extra_env.iter().map(|(k, v)| (*k, v)))
            .current_dir(cwd)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("spawn beamtalk-mcp");

        let (line_tx, lines) = mpsc::channel();
        let stdout = child.stdout.take().expect("piped stdout");
        std::thread::spawn(move || {
            for_each_line(stdout, |line| line_tx.send(Some(line)).is_ok());
            let _ = line_tx.send(None);
        });
        // Drain stderr so the server never blocks on it; keep it for failures.
        let stderr = Arc::new(Mutex::new(String::new()));
        let (sink, (eof_tx, stderr_eof)) = (Arc::clone(&stderr), mpsc::channel());
        let pipe = child.stderr.take().expect("piped stderr");
        std::thread::spawn(move || {
            for_each_line(pipe, |line| {
                let mut s = sink.lock().unwrap();
                s.push_str(&line);
                s.push('\n');
                true
            });
            let _ = eof_tx.send(());
        });
        let stdin = child.stdin.take();
        Self {
            child,
            stdin,
            lines,
            stderr_eof,
            stderr,
        }
    }

    fn fail(&mut self, what: &str) -> ! {
        let _ = self.child.kill();
        panic!(
            "{what}\n--- beamtalk-mcp stderr ---\n{}",
            self.stderr.lock().unwrap()
        );
    }

    pub(crate) fn send(&mut self, body: &str) {
        let stdin = self.stdin.as_mut().expect("stdin open");
        writeln!(stdin, "{body}").expect("write request");
        stdin.flush().expect("flush request");
    }

    /// The reply with `id` (skipping notifications), within `limit`.
    pub(crate) fn reply(&mut self, id: u64, limit: Duration) -> serde_json::Value {
        let deadline = Instant::now() + limit;
        loop {
            match self
                .lines
                .recv_timeout(deadline.saturating_duration_since(Instant::now()))
            {
                Ok(Some(line)) => {
                    if let Ok(v) = serde_json::from_str::<serde_json::Value>(&line)
                        && v.get("id").and_then(serde_json::Value::as_u64) == Some(id)
                    {
                        return v;
                    }
                }
                Ok(None) => self.fail(&format!("stdout closed before reply {id}")),
                Err(_) => self.fail(&format!("no reply {id} within {limit:?}")),
            }
        }
    }

    /// `initialize` as `client`. The answer doesn't wait for the workspace (BT-7373).
    pub(crate) fn initialize(&mut self, client: &str) {
        let request = serde_json::json!({
            "jsonrpc": "2.0", "id": 1, "method": "initialize",
            "params": {
                "protocolVersion": "2024-11-05",
                "capabilities": {},
                "clientInfo": {"name": client, "version": "0"}
            }
        });
        self.send(&request.to_string());
        let init = self.reply(1, Duration::from_secs(30));
        assert!(init.get("error").is_none(), "initialize failed: {init}");
        self.send(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#);
    }

    /// What `evaluate` answers for `code`, asked again while the workspace starts.
    pub(crate) fn evaluate(&mut self, code: &str) -> String {
        let deadline = Instant::now() + Duration::from_secs(150);
        for id in 1000.. {
            let request = serde_json::json!({
                "jsonrpc": "2.0", "id": id, "method": "tools/call",
                "params": {"name": "evaluate", "arguments": {"code": code}}
            });
            self.send(&request.to_string());
            let eval = self.reply(id, Duration::from_mins(1));
            let text = eval["result"]["content"]
                .as_array()
                .into_iter()
                .flatten()
                .filter_map(|block| block["text"].as_str())
                .collect::<Vec<_>>()
                .join("\n");
            if text.contains("still starting") && Instant::now() < deadline {
                continue;
            }
            if eval["result"]["isError"] != serde_json::Value::Bool(false) {
                self.fail(&format!("evaluate failed: {eval}"));
            }
            return text;
        }
        unreachable!("ids don't run out")
    }

    /// Leave without waiting for the server.
    pub(crate) fn close_stdin(&mut self) {
        drop(self.stdin.take());
    }

    /// Close stdin (ending the session) and require end of output on stdout
    /// and stderr within `limit`: nothing the server started may keep the
    /// client's pipes open.
    pub(crate) fn close_and_expect_eof(&mut self, limit: Duration) {
        drop(self.stdin.take());
        let deadline = Instant::now() + limit;
        let left = || deadline.saturating_duration_since(Instant::now());
        let stdout_closed = loop {
            match self.lines.recv_timeout(left()) {
                Ok(Some(_)) => {}
                Ok(None) => break true,
                Err(_) => break false,
            }
        };
        for (pipe, closed) in [
            ("stdout", stdout_closed),
            ("stderr", self.stderr_eof.recv_timeout(left()).is_ok()),
        ] {
            if !closed {
                let state = match self.child.try_wait() {
                    Ok(Some(status)) => format!(
                        "the server exited ({status}) but a process it started still holds its {pipe}"
                    ),
                    _ => "the server was still running".to_string(),
                };
                self.fail(&format!(
                    "no end of output on {pipe} {limit:?} after closing stdin: {state}"
                ));
            }
        }
        let _ = self.child.wait();
    }
}

/// BT-5376: `beamtalk-mcp --start` answers `initialize`, boots the project's
/// workspace, answers a tool call, and once its client closes stdin it exits
/// and both its output pipes reach end of output. On Windows the workspace
/// node (via the launcher) used to inherit copies of the server's stdio,
/// i.e. the client's pipes: `initialize` went unanswered within uat's 120 s
/// and the pipes stayed open after the server was gone. The steps are uat's
/// `j6-interim` `mcp_evaluate`.
///
/// Runs on Windows, where the bug was; elsewhere it is `#[ignore]`d with the
/// other live-workspace tests. Every wait is bounded, so the old hang fails
/// the test instead of stalling the CI leg.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binaries and erlang runtime (boots a live workspace, slow)"
)]
fn mcp_start_answers_and_releases_a_piped_client_bt_5376() {
    let project = cli_common::fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let mut mcp = McpClient::start(project.path());

    mcp.initialize("bt-5376");
    let text = mcp.evaluate("1 + 1");
    assert!(text.contains('2'), "unexpected evaluate result: {text}");

    mcp.close_and_expect_eof(Duration::from_secs(30));
}

/// BT-5411: `beamtalk-mcp --start` runs the `beamtalk` beside it (the same
/// install), not one earlier on PATH. A decoy `beamtalk` first on PATH
/// records that it ran and fails; the server must still boot the workspace
/// and answer `evaluate`, and the decoy must never run. The steps are uat's
/// adversarial `injection` "beamtalk-mcp --start runs its own bundle's
/// beamtalk, not one earlier on PATH (BT-5411)".
#[cfg(unix)]
#[test]
#[ignore = "requires beamtalk binaries and erlang runtime (boots a live workspace, slow)"]
fn mcp_start_runs_its_own_installs_beamtalk_not_paths_bt_5411() {
    use std::os::unix::fs::PermissionsExt;

    let project = cli_common::fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let decoy_dir = tempfile::tempdir().expect("tempdir");
    let marker = decoy_dir.path().join("decoy-ran");
    let decoy = decoy_dir.path().join("beamtalk");
    std::fs::write(
        &decoy,
        format!("#!/bin/sh\ntouch '{}'\nexit 1\n", marker.display()),
    )
    .expect("write decoy");
    std::fs::set_permissions(&decoy, std::fs::Permissions::from_mode(0o755)).expect("chmod");

    let mut mcp = McpClient::start_with_path_first(project.path(), decoy_dir.path());
    mcp.initialize("bt-5411");
    let text = mcp.evaluate("1 + 1");
    assert!(text.contains('2'), "unexpected evaluate result: {text}");

    mcp.close_and_expect_eof(Duration::from_secs(30));
    assert!(
        !marker.exists(),
        "the decoy beamtalk earlier on PATH ran; --start must run its own install's"
    );
}

/// uat's `Big`: one method in a file the flush rewrites (adversarial
/// `signals`, BT-5319).
#[cfg(unix)]
const BIG: &str = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n/// Flushed to by MCP (BT-5319).\nObject subclass: Big\n\n  /// The base value.\n  base => 0\n";

/// Methods saved before each flush, as in uat.
#[cfg(unix)]
const SAVED: usize = 120;

/// The files under `dir` (recursively) that are not `.bt` sources: what a
/// flush must never leave in `src/`.
#[cfg(unix)]
fn non_source_files(dir: &Path) -> Vec<String> {
    let mut out = Vec::new();
    let mut stack = vec![dir.to_path_buf()];
    while let Some(d) = stack.pop() {
        let Ok(entries) = std::fs::read_dir(&d) else {
            continue;
        };
        for e in entries.flatten() {
            let p = e.path();
            if p.is_dir() {
                stack.push(p);
            } else if p.extension().and_then(|x| x.to_str()) != Some("bt") {
                out.push(p.strip_prefix(dir).unwrap_or(&p).display().to_string());
            }
        }
    }
    out.sort();
    out
}

/// BT-5648: an MCP client that dies during `flush` must not find the flush's
/// staging files in `src/`. uat's adversarial `signals` "SIGTERM during an MCP
/// flush" trial 4 sends SIGTERM to `beamtalk-mcp` a few ms into a `flush` of
/// 120 saved methods, then, as soon as the call is cut off, requires that the
/// file is the old one or the whole new one and that `src/` holds no
/// temporary file. The workspace node is not signalled, so the BT-5409
/// SIGTERM cleanup never runs there: the flush goes on without its client.
///
/// Each trial saves its own methods and flushes them; the server is killed
/// after a different delay each time, to land in different moments of the
/// flush. `src/` is watched from the moment the server's output closes (when
/// uat looks) until the flush lands. The watch does not sleep: on Linux the
/// staging window is a few ms, and a polling interval would step over it.
///
/// Runs on macOS, where uat saw it: `file:sync/1` is `F_FULLFSYNC` there,
/// which widens the window. Elsewhere it is `#[ignore]`d with the other
/// live-workspace tests; it fails on Linux too without the fix
/// (`cargo test -p beamtalk-cli --test cli bt_5648 -- --ignored`).
#[cfg(unix)]
#[test]
#[cfg_attr(
    not(target_os = "macos"),
    ignore = "requires beamtalk binaries and erlang runtime (boots a live workspace, slow)"
)]
fn mcp_client_killed_during_flush_leaves_no_staging_file_in_src_bt_5648() {
    let project = cli_common::fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let src = project.path().join("src");
    let file = src.join("big.bt");
    std::fs::write(&file, BIG).expect("write big.bt");

    let mut report = Vec::new();
    for (trial, delay_ms) in [2u64, 5, 10].into_iter().enumerate() {
        let before = std::fs::read_to_string(&file).expect("read big.bt");
        let mut mcp = McpClient::start(project.path());
        mcp.initialize("bt-5648");
        mcp.evaluate("1 + 1"); // the workspace is there

        for i in 0..SAVED {
            let id = 10 + i as u64;
            let call = serde_json::json!({
                "jsonrpc": "2.0", "id": id, "method": "tools/call",
                "params": {"name": "save_method", "arguments": {
                    "class": "Big", "selector": format!("t{trial}m{i}"), "body": format!("{i} + 1")
                }}
            });
            mcp.send(&call.to_string());
            let r = mcp.reply(id, Duration::from_mins(1));
            assert_eq!(
                r["result"]["isError"],
                serde_json::Value::Bool(false),
                "save_method {i}: {r}"
            );
        }
        assert_eq!(
            std::fs::read_to_string(&file).expect("read big.bt"),
            before,
            "save_method wrote the file before flush"
        );

        mcp.send(
            r#"{"jsonrpc":"2.0","id":9,"method":"tools/call","params":{"name":"flush","arguments":{}}}"#,
        );
        std::thread::sleep(Duration::from_millis(delay_ms)); // sleep: land the kill inside the flush
        let pid = libc::pid_t::try_from(mcp.child.id()).expect("pid fits");
        // SAFETY: kill(2) takes plain integers and touches no memory; `pid`
        // is our own child, which has not been waited on yet.
        let sent = unsafe { libc::kill(pid, libc::SIGTERM) };
        assert_eq!(sent, 0, "SIGTERM the server");
        // The call is cut off when the server's output closes. uat checks
        // `src/` then; the node may still be flushing, so keep watching `src/`
        // until the flush has landed (or plainly never ran).
        let deadline = Instant::now() + Duration::from_secs(30);
        while let Ok(Some(_)) = mcp
            .lines
            .recv_timeout(deadline.saturating_duration_since(Instant::now()))
        {}
        let cutoff = Instant::now();
        let at_cutoff = non_source_files(&src);
        let mut seen: Vec<String> = at_cutoff.clone();
        let mut text = std::fs::read_to_string(&file).expect("read big.bt");
        let landed = |t: &str| t.contains(&format!("t{trial}m{}", SAVED - 1));
        while !landed(&text) && cutoff.elapsed() < Duration::from_secs(5) {
            for f in non_source_files(&src) {
                if !seen.contains(&f) {
                    seen.push(f);
                }
            }
            text = std::fs::read_to_string(&file).expect("read big.bt");
        }
        let _ = mcp.child.wait();

        let present = text
            .lines()
            .filter(|l| l.trim_start().starts_with(&format!("t{trial}m")))
            .count();
        assert!(
            present == 0 && text == before || present == SAVED && text.contains("base => 0"),
            "trial {trial} ({delay_ms} ms): a partial flush, {present} of {SAVED} methods:\n{text}"
        );
        report.push(format!(
            "trial {trial} ({delay_ms} ms): flushed {present}/{SAVED} ({:?} after the cutoff); \
             in src/ at the cutoff {at_cutoff:?}; seen in src/ during the flush {seen:?}",
            cutoff.elapsed()
        ));
    }
    // Not vacuous: at least one kill must have landed after the flush began.
    assert!(
        report
            .iter()
            .any(|r| r.contains(&format!("flushed {SAVED}/"))),
        "no trial's flush ran, so nothing was checked:\n{}",
        report.join("\n")
    );
    assert!(
        report.iter().all(|r| r.ends_with("during the flush []")),
        "temporary files of the flush in src/ after its client was gone:\n{}",
        report.join("\n")
    );
}

/// BT-6040: `beamtalk workspace start --format json` is what `beamtalk-mcp
/// --start` reads. Its stdout is exactly one `{port, workspace_id}` line
/// (the package compile summary and "started"/"already running" go to stderr),
/// and a second run reuses the running workspace: same port, same id.
#[test]
#[ignore = "requires beamtalk binaries and erlang runtime (boots a live workspace, slow)"]
fn workspace_start_json_starts_then_reuses_the_workspace_bt_6040() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    let _guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    let run = || {
        cli_common::beamtalk_std()
            .current_dir(project.path())
            .args(["workspace", "start", "--format", "json"])
            .stdin(Stdio::null())
            .output()
            .expect("run beamtalk workspace start")
    };

    let first = run();
    let first_err = String::from_utf8_lossy(&first.stderr);
    assert!(first.status.success(), "first start failed:\n{first_err}");
    let first_out = String::from_utf8_lossy(&first.stdout);
    assert_eq!(
        first_out.trim().lines().count(),
        1,
        "stdout must be only the JSON document:\n{first_out}"
    );
    let started = beamtalk_workspace::WorkspaceStart::parse(&first_out).expect("document");
    assert!(first_err.contains("started"), "stderr: {first_err}");

    let second = run();
    let second_err = String::from_utf8_lossy(&second.stderr);
    assert!(
        second.status.success(),
        "second start failed:\n{second_err}"
    );
    assert_eq!(
        beamtalk_workspace::WorkspaceStart::parse(&String::from_utf8_lossy(&second.stdout)),
        Ok(started),
        "a second start must reuse the running workspace"
    );
    assert!(
        second_err.contains("already running"),
        "stderr: {second_err}"
    );
}
