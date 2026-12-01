// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5413: `beamtalk-lsp` exits on the `exit` notification after
//! `shutdown`, with code 0, while its stdin is still open. The steps are
//! beamtalk-uat's J6 "the LSP exits on the exit notification after shutdown,
//! as the protocol says". Before the fix the process ran until the client
//! closed stdin.

use std::io::{BufRead, BufReader, Read, Write};
use std::process::{ChildStdin, Command, Stdio};
use std::sync::mpsc;
use std::time::{Duration, Instant};

fn send(stdin: &mut ChildStdin, body: &serde_json::Value) {
    let body = body.to_string();
    write!(stdin, "Content-Length: {}\r\n\r\n{body}", body.len()).expect("write message");
    stdin.flush().expect("flush message");
}

/// Read framed messages from `stdout` and send each on `tx`.
fn read_messages(stdout: impl Read, tx: &mpsc::Sender<serde_json::Value>) {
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
fn reply(rx: &mpsc::Receiver<serde_json::Value>, id: u64) -> serde_json::Value {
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

#[test]
fn exits_with_code_0_on_exit_after_shutdown_with_stdin_open_bt_5413() {
    let project = tempfile::tempdir().expect("tempdir");
    let mut child = Command::new(env!("CARGO_BIN_EXE_beamtalk-lsp"))
        .current_dir(project.path())
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn beamtalk-lsp");
    let mut stdin = child.stdin.take().expect("piped stdin");
    let stdout = child.stdout.take().expect("piped stdout");
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || read_messages(stdout, &tx));

    let root = format!(
        "file://{}",
        project.path().to_string_lossy().replace('\\', "/")
    );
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
    send(
        &mut stdin,
        &serde_json::json!({"jsonrpc": "2.0", "id": 2, "method": "shutdown"}),
    );
    let shutdown = reply(&rx, 2);
    assert!(
        shutdown.get("error").is_none(),
        "shutdown failed: {shutdown}"
    );
    send(
        &mut stdin,
        &serde_json::json!({"jsonrpc": "2.0", "method": "exit"}),
    );

    // stdin stays open (held in `stdin`) while we wait for the process.
    let deadline = Instant::now() + Duration::from_secs(10);
    let status = loop {
        if let Some(status) = child.try_wait().expect("try_wait") {
            break Some(status);
        }
        if Instant::now() >= deadline {
            break None;
        }
        std::thread::sleep(Duration::from_millis(50));
    };
    let Some(status) = status else {
        let _ = child.kill();
        let _ = child.wait();
        panic!("beamtalk-lsp still running 10s after `exit` (stdin left open)");
    };
    drop(stdin);
    assert_eq!(status.code(), Some(0), "exit status after shutdown + exit");
}
