// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A real workspace and a command of another build with the same protocol
//! (BT-7416): the command uses the workspace, names both versions, and leaves
//! the workspace and the code it loads from as they are.
//!
//! The other build is a copy of the binary with another version text of the same
//! length in it.

#![cfg(target_os = "linux")] // macOS doesn't run a binary that was changed

use crate::cli_common;
use crate::cli_ide::{serve_as_ide, wait_for, write_script};
use crate::cli_mcp_start::McpClient;

use std::ffi::OsString;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};
use std::time::Duration;

use beamtalk_repl_protocol::handshake::beamtalk_version;

/// This version with its numbers changed: `9.12.0-dev+abc` or `0.00.0-dev+abc`.
fn other_version(newer: bool) -> String {
    let (numbers, rest) = beamtalk_version().split_at(
        beamtalk_version()
            .find('-')
            .unwrap_or(beamtalk_version().len()),
    );
    let numbers = if newer {
        format!("9{}", &numbers[1..])
    } else {
        numbers.replace(|c: char| c.is_ascii_digit(), "0")
    };
    numbers + rest
}

/// A copy of the program `name` in `dir` that says it is `version`.
fn binary_of_version(dir: &Path, name: &str, version: &str) -> PathBuf {
    let original = beamtalk_workspace::resolve_sibling_binary(name).expect("run `cargo build`");
    let mut bytes = std::fs::read(&original).unwrap();
    let own = beamtalk_version().as_bytes();
    assert_eq!(own.len(), version.len());
    let found: Vec<usize> = memchr_all(&bytes, own);
    assert!(
        !found.is_empty(),
        "{name} is of another build: run `cargo build`"
    );
    for at in found {
        bytes[at..at + own.len()].copy_from_slice(version.as_bytes());
    }
    let path = dir.join(format!("{name}-{version}"));
    std::fs::write(&path, bytes).unwrap();
    let mode = std::fs::metadata(&original).unwrap().permissions();
    std::fs::set_permissions(&path, mode).unwrap();
    path
}

fn memchr_all(bytes: &[u8], text: &[u8]) -> Vec<usize> {
    let first = text[0];
    (0..=bytes.len() - text.len())
        .filter(|&at| bytes[at] == first && &bytes[at..at + text.len()] == text)
        .collect()
}

struct Setup {
    dir: tempfile::TempDir,
    /// The id of the project's workspace.
    workspace: String,
}

impl Setup {
    /// A project with a service, whose workspace runs without it.
    fn new() -> Self {
        cli_common::require_built_stdlib();
        let mut setup = Self {
            dir: tempfile::tempdir().unwrap(),
            workspace: String::new(),
        };
        cli_common::write_files(
            &setup.project(),
            &[
                (
                    "beamtalk.toml",
                    &cli_common::manifest("probe", "[application]\nsupervisor = \"ProbeSup\"\n"),
                ),
                (
                    "src/ProbeSup.bt",
                    "Supervisor subclass: ProbeSup\n\n  childSpecs => #()\n",
                ),
                (
                    "src/Hello.bt",
                    "Object subclass: Hello\n\n  class run => Console printLine: \"from the workspace\"\n",
                ),
            ],
        );
        let started = setup.run(
            &cli_common::beamtalk_binary(),
            &["workspace", "start", "--no-application", "--format", "json"],
            "",
        );
        assert!(started.status.success(), "{started:?}");
        let started: serde_json::Value = serde_json::from_slice(&started.stdout).unwrap();
        setup.workspace = started["workspace_id"].as_str().unwrap().into();
        setup
    }

    fn project(&self) -> PathBuf {
        self.dir.path().join("probe")
    }

    /// Where the workspaces are, and the runtime that the copies don't find beside them.
    fn env(&self) -> [(&'static str, OsString); 2] {
        let runtime = cli_common::project_root().join("runtime");
        [
            ("BEAMTALK_HOME", self.dir.path().join("home").into()),
            ("BEAMTALK_RUNTIME_DIR", runtime.into()),
        ]
    }

    fn command(&self, exe: &Path, args: &[&str]) -> Command {
        let mut cmd = Command::new(exe);
        cmd.envs(cli_common::test_env())
            .env_remove("RUST_LOG")
            .envs(self.env())
            .current_dir(self.project())
            .args(args);
        cmd
    }

    fn run(&self, exe: &Path, args: &[&str], stdin: &str) -> Output {
        assert_cmd::Command::from_std(self.command(exe, args))
            .write_stdin(stdin)
            .timeout(Duration::from_mins(1))
            .output()
            .unwrap()
    }

    /// The first line that `workspace transcript` writes to stderr. It goes on
    /// until it is ended.
    fn first_line_of_transcript(&self, exe: &Path) -> String {
        let mut child = self
            .command(exe, &["workspace", "transcript"])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut line = String::new();
        let read = BufReader::new(child.stderr.take().unwrap()).read_line(&mut line);
        let _ = child.kill();
        let _ = child.wait();
        read.unwrap();
        line
    }

    /// What `beamtalk ide` writes until the IDE, a stand-in, is there.
    fn output_of_ide(&self, exe: &Path) -> String {
        let ide = self.dir.path().join("ide");
        let port = serve_as_ide();
        write_script(
            &ide.join("bin/server"),
            &format!(
                "echo {port} > \"$BT_ATTACH_PORT_FILE.new\"\n\
                 mv \"$BT_ATTACH_PORT_FILE.new\" \"$BT_ATTACH_PORT_FILE\"\n\
                 exec sleep 100"
            ),
        );
        let output = self.dir.path().join("ide-output");
        let file = std::fs::File::create(&output).unwrap();
        let mut child = self
            .command(exe, &["ide", "--no-browser", "--ide-dir"])
            .arg(&ide)
            .stdin(Stdio::null())
            .stderr(file.try_clone().unwrap())
            .stdout(file)
            .spawn()
            .unwrap();
        let said = wait_for(&output, "Press Ctrl+C");
        let interrupt = Command::new("kill")
            .args(["-INT", &child.id().to_string()])
            .status()
            .unwrap();
        assert!(interrupt.success());
        child.wait().unwrap();
        said
    }

    fn status(&self) -> String {
        let out = self.run(
            &cli_common::beamtalk_binary(),
            &["workspace", "status", &self.workspace],
            "",
        );
        let text = String::from_utf8(out.stdout).unwrap();
        text.lines()
            .filter(|line| line.starts_with("PID:") || line.starts_with("Status:"))
            .collect()
    }
}

impl Drop for Setup {
    fn drop(&mut self) {
        self.run(
            &cli_common::beamtalk_binary(),
            &["workspace", "stop", "--force", &self.workspace],
            "",
        );
    }
}

fn text(bytes: &[u8]) -> String {
    // An error report wraps its lines.
    String::from_utf8_lossy(bytes)
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

#[test]
fn a_command_of_another_build_uses_the_running_workspace_and_changes_nothing() {
    let setup = Setup::new();
    let running = setup.status();
    assert!(running.contains("running"), "{running}");
    let built = cli_common::tree_snapshot(&setup.project().join("_build"), &[]);
    for version in [other_version(true), other_version(false)] {
        let other = binary_of_version(setup.dir.path(), "beamtalk", &version);
        // A build would compile this. `:sync` has the workspace compile it.
        let later = format!("Object subclass: Later\n\n  class seenBy => \"{version}\"\n");
        cli_common::write_files(&setup.project(), &[("src/Later.bt", &later)]);
        let synced = setup.run(
            &other,
            &["repl"],
            ":sync\nLater seenBy size + 333000\nLater seenBy\n",
        );
        let said = text(&synced.stdout);
        assert!(said.contains(&format!("\"{version}\"")), "{synced:?}");
        assert!(
            said.contains(&(333_000 + version.len()).to_string()),
            "{synced:?}"
        );

        let note = |program| {
            let own = beamtalk_version();
            format!(
                "Workspace runs Beamtalk {own}, {program} is {version}. \
                 Your code is compiled and run with {own}."
            )
        };
        // The arguments, and what goes to stdout if it holds the note too.
        for (args, program, answer) in [
            (&["repl"][..], "this REPL", Some("333333")),
            (&["workspace", "attach"], "this REPL", Some("333333")),
            (
                &["workspace", "start", "--no-application"],
                "this command",
                Some("already running"),
            ),
            (&["run", "Hello", "run", "--connect"], "this command", None),
        ] {
            let note = note(program);
            let out = setup.run(&other, args, "111111 * 3\n");
            let (stdout, stderr) = (text(&out.stdout), text(&out.stderr));
            let said = format!("{args:?}\n{stdout}\n{stderr}");
            assert!(out.status.success(), "{said}");
            assert_eq!(said.matches(&note).count(), 1, "{said}");
            match answer {
                Some(answer) => assert!(stdout.contains(answer), "{said}"),
                None => assert!(stderr.contains(&note), "stdout is the program's: {said}"),
            }
            if args[0] == "run" {
                assert_eq!(stdout, "from the workspace");
            }
        }

        let line = setup.first_line_of_transcript(&other);
        assert!(line.starts_with(&note("this command")), "{line}");

        let ide = setup.output_of_ide(&other);
        assert!(
            text(ide.as_bytes()).contains(&note("this command")),
            "{ide}"
        );

        // It would replace the files that the workspace loads its code from.
        for (args, why) in [
            (&["run", "."][..], "probe was not built or started:"),
            (&["repl", "--foreground"], "was not compiled"),
        ] {
            let refused = setup.run(&other, args, "");
            let said = text(&refused.stderr);
            assert!(!refused.status.success(), "{args:?} {said}");
            assert!(said.contains(why), "{args:?} {said}");
            assert!(said.contains(&version), "{args:?} {said}");
            assert!(!said.contains("Your code"), "{args:?} {said}");
        }
    }

    // A second workspace loads its code from the same files.
    let second = setup.run(
        &cli_common::beamtalk_binary(),
        &["workspace", "create", "scratch"],
        "",
    );
    assert!(second.status.success(), "{second:?}");
    let other = setup
        .dir
        .path()
        .join(format!("beamtalk-{}", other_version(true)));
    let refused = setup.run(&other, &["repl", "--workspace", "scratch"], "");
    let said = text(&refused.stderr);
    assert!(!refused.status.success(), "{said}");
    assert!(
        said.contains("was not compiled") && said.contains(&setup.workspace),
        "{said}"
    );

    let now = cli_common::tree_snapshot(&setup.project().join("_build"), &[]);
    assert!(now == built, "the workspace's code was replaced");
    assert_eq!(setup.status(), running, "it is the same node");
}

/// A service goes on while the command beside it is of another build (BT-7416).
#[test]
fn a_command_that_compiles_for_itself_leaves_the_code_of_the_workspace_alone() {
    let setup = Setup::new();
    let build_dir = setup.project().join("_build");
    let compiled = || cli_common::tree_snapshot(&build_dir, &["separate", ".build.lock"]);
    let built = compiled();
    let hello = "Object subclass: Hello\n\n  class run => Console printLine: \"from disk\"\n";
    let test = "TestCase subclass: HelloTest\n\n  testOne => self assert: 1 equals: 1\n";
    cli_common::write_files(
        &setup.project(),
        &[
            ("src/Hello.bt", hello),
            // The workspace has no such class.
            ("src/Later.bt", &hello.replace("Hello", "Later")),
            ("test/HelloTest.bt", test),
        ],
    );

    let version = other_version(true);
    let other = binary_of_version(setup.dir.path(), "beamtalk", &version);
    for (args, answer) in [
        (&["test"][..], "1 passed"),
        (&["build"], ""),
        (&["check"], ""),
        (&["lint"], ""),
        (&["type-coverage"], ""),
        (&["run", "Hello", "run"], "from disk"),
        (&["run", "Later", "run"], "from disk"),
    ] {
        let out = setup.run(&other, args, "");
        let (stdout, stderr) = (text(&out.stdout), text(&out.stderr));
        let said = format!("{args:?}\n{stdout}\n{stderr}");
        assert!(out.status.success(), "{said}");
        assert!(stdout.contains(answer), "{said}");
        assert!(
            stderr.contains("this command writes to `_build/separate`"),
            "{said}"
        );
        assert!(
            stderr.contains(&version) && stderr.contains(&setup.workspace),
            "{said}"
        );
        assert!(
            compiled() == built,
            "the workspace's code was replaced: {said}"
        );
    }
    assert!(build_dir.join("separate/dev/ebin").is_dir());

    // What a workspace runs for a `:sync`: this one after `beamtalk` was replaced, and one
    // of the other build beside it.
    let refusal: serde_json::Value = serde_json::from_str(include_str!(
        "../../../../runtime/apps/beamtalk_runtime/test/fixtures/dependency_build_refused.json"
    ))
    .unwrap();
    for (for_version, advice) in [
        (beamtalk_version(), "stop the workspace and start it again"),
        (version.as_str(), "Stop it with `beamtalk workspace stop"),
    ] {
        let refused = setup
            .command(&other, &["deps", "build"])
            .env("BEAMTALK_BUILD_FOR_VERSION", for_version)
            .output()
            .unwrap();
        let said = text(&refused.stderr);
        let status = refused.status.code().map(i64::from);
        assert_eq!(status, refusal["exit_status"].as_i64(), "{said}");
        assert!(said.contains(advice), "{said}");
        assert!(
            said.contains(beamtalk_version()) && said.contains(&version),
            "{said}"
        );
    }

    let connected = setup.run(&other, &["run", "Hello", "run", "--connect"], "");
    assert_eq!(text(&connected.stdout), "from the workspace");

    let own = setup.run(&cli_common::beamtalk_binary(), &["build"], "");
    assert!(
        own.status.success() && !text(&own.stderr).contains("separate"),
        "{own:?}"
    );
    assert!(
        compiled() != built,
        "the workspace's own build goes to its folder"
    );
}

#[test]
fn the_mcp_server_of_another_build_says_which_answers_are_its_own() {
    let setup = Setup::new();
    for version in [other_version(true), other_version(false)] {
        let mcp = binary_of_version(setup.dir.path(), "beamtalk-mcp", &version);
        let note = format!(
            "Workspace runs Beamtalk {}, beamtalk-mcp is {version}.",
            beamtalk_version()
        );
        let project = setup.project();
        let mut client =
            McpClient::spawn_binary(&mcp, &project, setup.dir.path(), &[], &setup.env());
        client.initialize("another build");
        let first = client.evaluate("3 + 4");
        assert!(first.starts_with('7') && first.contains(&note), "{first}");
        assert_eq!(client.evaluate("3 + 5"), "8");

        client.send(
            r#"{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"lint","arguments":{}}}"#,
        );
        let lint = client.reply(2, Duration::from_mins(1))["result"].take();
        let said = lint["structuredContent"]["note"].as_str().unwrap_or("");
        assert!(said.contains("This answer is from beamtalk-mcp"), "{lint}");
        assert!(said.contains(&note), "{lint}");
        client.close_and_expect_eof(Duration::from_secs(30));
    }
}

/// One message of the language server protocol.
fn lsp_message(body: &serde_json::Value) -> String {
    let body = body.to_string();
    format!("Content-Length: {}\r\n\r\n{body}", body.len())
}

/// The next message that a language server writes.
fn read_lsp_message(from: &mut impl BufRead) -> serde_json::Value {
    let mut length = 0;
    loop {
        let mut line = String::new();
        assert!(from.read_line(&mut line).unwrap() > 0, "the server ended");
        match line.trim().strip_prefix("Content-Length: ") {
            Some(bytes) => length = bytes.parse().unwrap(),
            None if line.trim().is_empty() => break,
            None => {}
        }
    }
    let mut body = vec![0; length];
    from.read_exact(&mut body).unwrap();
    serde_json::from_slice(&body).unwrap()
}

#[test]
fn the_language_server_of_another_build_works_and_says_so_once() {
    let setup = Setup::new();
    let version = other_version(true);
    let exe = binary_of_version(setup.dir.path(), "beamtalk-lsp", &version);
    let mut server = setup
        .command(&exe, &[])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .unwrap();
    let root = format!("file://{}", setup.project().display());
    let initialize = serde_json::json!({"processId": null, "rootUri": root, "capabilities": {},
        "workspaceFolders": [{"uri": root, "name": "probe"}]});
    let recheck = serde_json::json!({"command": "beamtalk.recheckImage", "arguments": []});
    let note = format!(
        "Workspace runs Beamtalk {}, the editor's language server is {version}.",
        beamtalk_version()
    );
    let mut to = server.stdin.take().unwrap();
    let mut from = BufReader::new(server.stdout.take().unwrap());
    let mut shown = 0;
    for (id, method, params) in [
        (1, "initialize", initialize),
        (2, "workspace/executeCommand", recheck.clone()),
        (3, "workspace/executeCommand", recheck),
    ] {
        let request =
            serde_json::json!({"jsonrpc": "2.0", "id": id, "method": method, "params": params});
        to.write_all(lsp_message(&request).as_bytes()).unwrap();
        loop {
            let message = read_lsp_message(&mut from);
            if message["method"] == "window/showMessage" {
                assert!(message.to_string().contains(&note), "{message}");
                shown += 1;
            } else if message["id"] == id && message.get("method").is_none() {
                assert!(message.get("error").is_none(), "{message}");
                break;
            }
        }
        if id == 1 {
            let ready =
                serde_json::json!({"jsonrpc": "2.0", "method": "initialized", "params": {}});
            to.write_all(lsp_message(&ready).as_bytes()).unwrap();
        }
    }
    assert_eq!(shown, 1);
    server.kill().unwrap();
    server.wait().unwrap();
}
