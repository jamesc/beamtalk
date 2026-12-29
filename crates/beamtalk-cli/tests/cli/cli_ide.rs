// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk ide` (BT-7276) on a real workspace, with a stand-in for the IDE:
//! a `bin/server` that reports the port of a small HTTP server in this test.
//! What the real IDE does with a port and a workspace is tested with the IDE.

// The stand-in and the browser are shell scripts, and Ctrl+C is a signal.
#![cfg(unix)]

use crate::cli_common;
use std::io::{Read, Write};
use std::net::TcpListener;
use std::path::{Path, PathBuf};
use std::process::{Child, Command};
use std::time::{Duration, Instant};

use beamtalk_workspace::pid_liveness::is_process_alive;

/// Answer as an IDE that reaches its workspace does, until the test ends.
pub(crate) fn serve_as_ide() -> u16 {
    let listener = TcpListener::bind("127.0.0.1:0").unwrap();
    let port = listener.local_addr().unwrap().port();
    std::thread::spawn(move || {
        let body = format!(
            r#"{{"status":"ok","version":{{"protocol_version":"{}"}}}}"#,
            beamtalk_repl_protocol::handshake::PROTOCOL_VERSION
        );
        for stream in listener.incoming().flatten() {
            let mut stream = stream;
            let _ = stream.read(&mut [0u8; 1024]);
            let _ = write!(
                stream,
                "HTTP/1.1 200 OK\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
                body.len()
            );
        }
    });
    port
}

pub(crate) fn write_script(path: &Path, body: &str) {
    use std::os::unix::fs::PermissionsExt;
    std::fs::create_dir_all(path.parent().unwrap()).unwrap();
    std::fs::write(path, format!("#!/bin/sh\n{body}\n")).unwrap();
    std::fs::set_permissions(path, std::fs::Permissions::from_mode(0o755)).unwrap();
}

/// Wait until `path` holds `text`, and return all it holds.
pub(crate) fn wait_for(path: &Path, text: &str) -> String {
    let deadline = Instant::now() + Duration::from_mins(1);
    loop {
        let content = std::fs::read_to_string(path).unwrap_or_default();
        if content.contains(text) {
            return content;
        }
        assert!(
            Instant::now() < deadline,
            "no {text:?} in {}:\n{content}",
            path.display()
        );
        std::thread::sleep(Duration::from_millis(100)); // sleep: poll another process's output
    }
}

struct Setup {
    tmp: tempfile::TempDir,
    project: tempfile::TempDir,
}

impl Setup {
    fn new() -> Self {
        Self {
            tmp: tempfile::TempDir::new().unwrap(),
            project: cli_common::fixture_project(),
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.tmp.path().join(name)
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut path = self.path("bin").into_os_string();
        path.push(":");
        path.push(std::env::var_os("PATH").unwrap_or_default());
        let mut cmd = cli_common::beamtalk_std();
        cmd.current_dir(self.project.path())
            .args(args)
            .env("BEAMTALK_HOME", self.path("home"))
            .env("BT_IDE_CONFIG", self.path("no-ide.toml"))
            .env("PATH", path)
            .env("DISPLAY", ":0");
        cmd
    }

    fn output(&self, args: &[&str]) -> (bool, String) {
        let out = cli_common::output_within(self.command(args), Duration::from_mins(1)).unwrap();
        let text = [out.stdout, out.stderr].concat();
        (
            out.status.success(),
            String::from_utf8_lossy(&text).into_owned(),
        )
    }
}

impl Drop for Setup {
    fn drop(&mut self) {
        let _ = cli_common::output_within(
            self.command(&["workspace", "stop", "--force"]),
            Duration::from_mins(1),
        );
    }
}

/// The first `beamtalk ide`; killed if the test fails before it is stopped.
struct Running(Child);

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

#[test]
fn ide_starts_once_opens_the_browser_and_leaves_the_workspace_running() {
    cli_common::require_built_stdlib();
    let setup = Setup::new();
    let port = serve_as_ide();
    let ide_dir = setup.path("ide");
    let (started, opened) = (setup.path("started"), setup.path("opened"));
    write_script(
        &ide_dir.join("bin/server"),
        &format!(
            "echo \"pid=$$ args=$* port=$PORT ip=$BT_ATTACH_BIND_IP \
             key=<$SECRET_KEY_BASE> cli=$BEAMTALK_CLI_PATH\" >> '{}'\n\
             echo {port} > \"$BT_ATTACH_PORT_FILE.new\"\n\
             mv \"$BT_ATTACH_PORT_FILE.new\" \"$BT_ATTACH_PORT_FILE\"\n\
             exec sleep 100",
            started.display()
        ),
    );
    for program in ["xdg-open", "open"] {
        let script = format!("echo \"$*\" >> '{}'", opened.display());
        write_script(&setup.path("bin").join(program), &script);
    }
    let address = format!("http://localhost:{port}/next");

    // The wanted port has a listener (this test's), so the IDE gets any (0).
    let output = setup.path("output");
    let file = std::fs::File::create(&output).unwrap();
    let mut first = Running(
        setup
            .command(&["ide", "--port", &port.to_string(), "--ide-dir"])
            .arg(&ide_dir)
            .env("SECRET_KEY_BASE", "too short")
            .env_remove("BEAMTALK_CLI_PATH")
            .stderr(file.try_clone().unwrap())
            .stdout(file)
            .spawn()
            .unwrap(),
    );
    wait_for(&output, "Press Ctrl+C");
    wait_for(&opened, &address);
    let start = std::fs::read_to_string(&started).unwrap();
    assert!(start.contains(" port=0 ip=127.0.0.1"), "{start}");
    // It makes a key of its own, and takes its programs from this installation.
    let this = setup.command(&[]).get_program().to_owned();
    let (_, named) = start.trim_end().split_once(" key=<> cli=").unwrap();
    // CI runs a link to the binary, which Linux resolves.
    assert_eq!(
        std::fs::canonicalize(named).unwrap(),
        std::fs::canonicalize(this).unwrap()
    );
    let ide_pid: u32 = start["pid=".len()..]
        .split(' ')
        .next()
        .unwrap()
        .parse()
        .unwrap();

    // A second call opens the same one.
    let (ok, second) = setup.output(&["ide", "--no-browser"]);
    assert!(ok && second.contains("runs already"), "{second}");
    assert!(second.contains(&address), "{second}");
    assert_eq!(std::fs::read_to_string(&started).unwrap(), start);

    let interrupt = Command::new("kill")
        .args(["-INT", &first.0.id().to_string()])
        .status()
        .unwrap();
    assert!(interrupt.success());
    let status = first.0.wait().unwrap();
    let text = std::fs::read_to_string(&output).unwrap();
    assert!(status.success(), "{status}: {text}");
    assert!(text.contains(&address), "{text}");
    assert!(!is_process_alive(ide_pid), "the IDE still runs");

    let (_, workspaces) = setup.output(&["workspace", "list", "--format", "json"]);
    let workspaces: serde_json::Value = serde_json::from_str(&workspaces).unwrap();
    assert!(
        workspaces.to_string().contains("\"running\""),
        "{workspaces}"
    );

    // The secret of the workspace is neither shown nor passed on.
    let cookie = std::fs::read_dir(setup.path("home/workspaces"))
        .unwrap()
        .find_map(|entry| std::fs::read_to_string(entry.unwrap().path().join("cookie")).ok())
        .expect("the workspace has a cookie file");
    let cookie = cookie.trim();
    assert!(!cookie.is_empty());
    for shown in [&text, &second, &start] {
        assert!(!shown.contains(cookie), "the cookie is shown");
    }
}

#[test]
fn ide_without_an_ide_starts_nothing() {
    let setup = Setup::new();
    let (ok, text) = setup.output(&["ide", "--ide-dir", "nowhere"]);
    assert!(!ok && text.contains("no built IDE"), "{text}");
    assert!(!setup.path("home/workspaces").exists(), "{text}");
}
