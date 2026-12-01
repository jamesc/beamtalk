// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared helpers for tests that drive the `beamtalk-lsp` binary over
//! stdio: message framing, a reader thread, and waiting for a reply.

#![allow(dead_code, reason = "each test binary uses a subset")]

use std::io::{BufRead, BufReader, Read, Write};
use std::process::{Child, ChildStdin, Command, ExitStatus, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// Write one framed JSON-RPC message.
pub fn send(stdin: &mut ChildStdin, body: &serde_json::Value) {
    let body = body.to_string();
    write!(stdin, "Content-Length: {}\r\n\r\n{body}", body.len()).expect("write message");
    stdin.flush().expect("flush message");
}

/// Read framed messages from `stdout` and send each on `tx`.
pub fn read_messages(stdout: impl Read, tx: &mpsc::Sender<serde_json::Value>) {
    let mut reader = BufReader::new(stdout);
    loop {
        let mut len = None;
        loop {
            let mut line = String::new();
            if reader.read_line(&mut line).unwrap_or(0) == 0 {
                return;
            }
            let line = line.trim_end();
            if line.is_empty() {
                break;
            }
            if let Some(v) = line.strip_prefix("Content-Length: ") {
                len = v.parse::<usize>().ok();
            }
        }
        let Some(len) = len else { return };
        let mut buf = vec![0; len];
        if reader.read_exact(&mut buf).is_err() {
            return;
        }
        let Ok(msg) = serde_json::from_slice(&buf) else {
            return;
        };
        if tx.send(msg).is_err() {
            return;
        }
    }
}

/// The reply with `id`, skipping server notifications and requests.
pub fn reply(rx: &mpsc::Receiver<serde_json::Value>, id: u64) -> serde_json::Value {
    let deadline = Instant::now() + Duration::from_secs(30);
    loop {
        let msg = rx
            .recv_timeout(deadline.saturating_duration_since(Instant::now()))
            .unwrap_or_else(|_| panic!("no reply {id} within 30s"));
        if msg.get("id").and_then(serde_json::Value::as_u64) == Some(id)
            && msg.get("method").is_none()
        {
            return msg;
        }
    }
}

/// Spawn `beamtalk-lsp` with piped stdio, a reader thread on its stdout,
/// and run `initialize` (with `root`, `None` for no workspace) plus
/// `initialized`.
pub fn start_initialized(
    mut cmd: Command,
    root: Option<&std::path::Path>,
) -> (Child, ChildStdin, mpsc::Receiver<serde_json::Value>) {
    let mut child = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn beamtalk-lsp");
    let mut stdin = child.stdin.take().expect("piped stdin");
    let stdout = child.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || read_messages(stdout, &tx));
    let root = root.map(|p| format!("file://{}", p.to_string_lossy().replace('\\', "/")));
    send(
        &mut stdin,
        &serde_json::json!({"jsonrpc": "2.0", "id": 1, "method": "initialize",
            "params": {"processId": null, "rootUri": root, "capabilities": {}}}),
    );
    let init = reply(&rx, 1);
    assert!(init.get("error").is_none(), "initialize failed: {init}");
    send(
        &mut stdin,
        &serde_json::json!({"jsonrpc": "2.0", "method": "initialized", "params": {}}),
    );
    (child, stdin, rx)
}

/// Send `shutdown` (id 2), check it succeeded, then send `exit`.
pub fn shutdown_and_exit(stdin: &mut ChildStdin, rx: &mpsc::Receiver<serde_json::Value>) {
    send(
        stdin,
        &serde_json::json!({"jsonrpc": "2.0", "id": 2, "method": "shutdown"}),
    );
    let shutdown = reply(rx, 2);
    assert!(
        shutdown.get("error").is_none(),
        "shutdown failed: {shutdown}"
    );
    send(
        stdin,
        &serde_json::json!({"jsonrpc": "2.0", "method": "exit"}),
    );
}

/// Wait up to `within` for `child` to exit; kill it and panic if it does not.
pub fn wait_exit(child: &mut Child, within: Duration) -> ExitStatus {
    let deadline = Instant::now() + within;
    loop {
        if let Some(status) = child.try_wait().expect("try_wait") {
            return status;
        }
        if Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("beamtalk-lsp still running {within:?} after `exit` (stdin left open)");
        }
        // sleep: polling the LSP process for exit.
        std::thread::sleep(Duration::from_millis(50));
    }
}
