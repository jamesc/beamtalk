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

use std::io::{BufRead, BufReader};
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

/// A copy of `beamtalk` in `dir` that says it is `version`.
fn binary_of_version(dir: &Path, version: &str) -> PathBuf {
    let mut bytes = std::fs::read(cli_common::beamtalk_binary()).unwrap();
    let own = beamtalk_version().as_bytes();
    assert_eq!(own.len(), version.len());
    let found: Vec<usize> = memchr_all(&bytes, own);
    assert!(!found.is_empty(), "the binary holds its version");
    for at in found {
        bytes[at..at + own.len()].copy_from_slice(version.as_bytes());
    }
    let path = dir.join(format!("beamtalk-{version}"));
    std::fs::write(&path, bytes).unwrap();
    let mode = std::fs::metadata(cli_common::beamtalk_binary())
        .unwrap()
        .permissions();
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

    fn command(&self, exe: &Path, args: &[&str]) -> Command {
        let runtime = cli_common::project_root().join("runtime");
        let mut cmd = Command::new(exe);
        cmd.envs(cli_common::test_env())
            .env_remove("RUST_LOG")
            .env("BEAMTALK_HOME", self.dir.path().join("home"))
            .env("BEAMTALK_RUNTIME_DIR", runtime)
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
        let other = binary_of_version(setup.dir.path(), &version);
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
    let other = binary_of_version(setup.dir.path(), &version);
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

    // What the workspace runs for a `:sync`, after `beamtalk` was replaced.
    let refused = setup
        .command(&other, &["deps", "build"])
        .env("BEAMTALK_BUILD_FOR_VERSION", beamtalk_version())
        .output()
        .unwrap();
    let said = text(&refused.stderr);
    assert!(!refused.status.success(), "{said}");
    assert!(
        said.contains(beamtalk_version()) && said.contains(&version),
        "{said}"
    );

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
