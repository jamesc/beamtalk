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

/// A newline-delimited JSON-RPC client of a `beamtalk-mcp` child, whose every
/// wait is bounded.
struct McpClient {
    child: Child,
    stdin: Option<ChildStdin>,
    /// Lines from stdout; `None` once it reaches end of output.
    lines: mpsc::Receiver<Option<String>>,
    stderr_eof: mpsc::Receiver<()>,
    stderr: Arc<Mutex<String>>,
}

impl McpClient {
    /// `beamtalk-mcp --start` in `project`, with this build's `beamtalk`
    /// first on PATH (`--start` runs `beamtalk repl`) and the usual
    /// subprocess-test environment (runtime dir, compiler port, caches).
    fn start(project: &Path) -> Self {
        let beamtalk = cli_common::beamtalk_binary();
        let bin_dir = beamtalk.parent().expect("beamtalk has a parent dir");
        let path = std::env::join_paths(std::iter::once(bin_dir.to_path_buf()).chain(
            std::env::split_paths(&std::env::var_os("PATH").unwrap_or_default()),
        ))
        .expect("join PATH");
        let env: Vec<_> = cli_common::beamtalk_std()
            .get_envs()
            .filter_map(|(k, v)| v.map(|v| (k.to_owned(), v.to_owned())))
            .collect();
        let mut child = Command::new(
            beamtalk_workspace::resolve_sibling_binary("beamtalk-mcp")
                .expect("beamtalk-mcp binary not found; run `cargo build` first"),
        )
        .arg("--start")
        .envs(env)
        .env_remove("RUST_LOG")
        .env("PATH", path)
        .current_dir(project)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("spawn beamtalk-mcp");

        let (line_tx, lines) = mpsc::channel();
        let stdout = child.stdout.take().expect("piped stdout");
        std::thread::spawn(move || {
            for line in BufReader::new(stdout).lines().map_while(Result::ok) {
                if line_tx.send(Some(line)).is_err() {
                    return;
                }
            }
            let _ = line_tx.send(None);
        });
        // Drain stderr so the server never blocks on it; keep it for failures.
        let stderr = Arc::new(Mutex::new(String::new()));
        let (sink, (eof_tx, stderr_eof)) = (Arc::clone(&stderr), mpsc::channel());
        let pipe = child.stderr.take().expect("piped stderr");
        std::thread::spawn(move || {
            for line in BufReader::new(pipe).lines().map_while(Result::ok) {
                let mut s = sink.lock().unwrap();
                s.push_str(&line);
                s.push('\n');
            }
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

    fn send(&mut self, body: &str) {
        let stdin = self.stdin.as_mut().expect("stdin open");
        writeln!(stdin, "{body}").expect("write request");
        stdin.flush().expect("flush request");
    }

    /// The reply with `id` (skipping notifications), within `limit`.
    fn reply(&mut self, id: u64, limit: Duration) -> serde_json::Value {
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

    /// Close stdin (ending the session) and require end of output on stdout
    /// and stderr within `limit`: nothing the server started may keep the
    /// client's pipes open.
    fn close_and_expect_eof(&mut self, limit: Duration) {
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

/// BT-5376: `beamtalk-mcp --start` boots the project's workspace, answers
/// `initialize` and a tool call, and once its client closes stdin it exits
/// and both its output pipes reach end of output. On Windows the workspace
/// node (via `beamtalk repl`) used to inherit copies of the server's stdio,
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
    };
    let mut mcp = McpClient::start(project.path());

    mcp.send(
        r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2024-11-05","capabilities":{},"clientInfo":{"name":"bt-5376","version":"0"}}}"#,
    );
    let init = mcp.reply(1, Duration::from_secs(150));
    assert!(init.get("error").is_none(), "initialize failed: {init}");

    mcp.send(r#"{"jsonrpc":"2.0","method":"notifications/initialized"}"#);
    mcp.send(
        r#"{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"evaluate","arguments":{"code":"1 + 1"}}}"#,
    );
    let eval = mcp.reply(2, Duration::from_mins(1));
    assert!(eval.get("error").is_none(), "evaluate failed: {eval}");
    let text = eval["result"]["content"][0]["text"]
        .as_str()
        .unwrap_or_default();
    assert!(text.contains('2'), "unexpected evaluate result: {eval}");

    mcp.close_and_expect_eof(Duration::from_secs(30));
}
