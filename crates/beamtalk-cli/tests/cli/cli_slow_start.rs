// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A workspace whose start takes long (BT-7375): a person at a terminal is told
//! what it waits for, a program that reads stderr gets nothing but errors.

#![cfg(unix)] // the slow `erl` is a shell script

use crate::cli_common;

use portable_pty::{CommandBuilder, PtySize, native_pty_system};
use std::ffi::OsString;
use std::io::Read as _;
use std::os::unix::fs::{PermissionsExt as _, symlink};
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::Duration;

const SAID: &str = "Still starting after ";

/// A project whose workspaces start with an `erl` that takes six seconds more,
/// and a home of its own for them.
struct SlowProject {
    project: tempfile::TempDir,
    dir: tempfile::TempDir,
    name: String,
}

impl SlowProject {
    fn new(name: &str) -> Self {
        cli_common::require_built_stdlib();
        let dir = tempfile::tempdir().unwrap();
        // The layout of an installation, so that `erl` is not taken for a shim.
        let real = cli_common::erlang_bin();
        let bin = dir.path().join("erlang/bin");
        std::fs::create_dir_all(&bin).unwrap();
        let releases = dir.path().join("erlang/releases");
        symlink(real.with_file_name("releases"), releases).unwrap();
        let erl = bin.join("erl");
        let script = format!(
            "#!/bin/sh\ncase \" $* \" in *' -detached '*) /bin/sleep 6 ;; esac\nexec '{}' \"$@\"\n",
            real.join("erl").display()
        );
        std::fs::write(&erl, script).unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        Self {
            project: cli_common::fixture_project(),
            dir,
            name: format!("{name}-{}", std::process::id()),
        }
    }

    fn env(&self) -> Vec<(&'static str, OsString)> {
        let path = std::env::var_os("PATH").unwrap_or_default();
        let bin = self.dir.path().join("erlang/bin");
        let dirs = std::iter::once(bin).chain(std::env::split_paths(&path));
        let mut env = cli_common::test_env();
        env.push(("PATH", std::env::join_paths(dirs).unwrap()));
        env.push(("BEAMTALK_HOME", self.home().into()));
        env
    }

    fn home(&self) -> PathBuf {
        self.dir.path().join("home")
    }

    fn project(&self) -> &Path {
        self.project.path()
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = cli_common::beamtalk_std();
        command
            .envs(self.env())
            .current_dir(self.project())
            .args(args);
        command
    }
}

impl Drop for SlowProject {
    fn drop(&mut self) {
        let stop = self.command(&["workspace", "stop", "--force", &self.name]);
        let _ = cli_common::output_within(stop, Duration::from_mins(1));
    }
}

#[test]
fn a_slow_start_writes_nothing_to_a_stderr_that_is_no_terminal() {
    let slow = SlowProject::new("piped");
    let create = slow.command(&["workspace", "create", &slow.name, "--background"]);
    let out = cli_common::output_within(create, Duration::from_mins(2)).expect("it ends");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(out.status.success(), "{out:?}");
    assert!(stdout.contains("' started"), "{stdout}");
    assert_eq!(String::from_utf8_lossy(&out.stderr), "");
}

#[test]
fn a_slow_start_logs_what_it_waits_for_with_v() {
    let slow = SlowProject::new("verbose");
    let create = slow.command(&["workspace", "create", &slow.name, "--background", "-v"]);
    let out = cli_common::output_within(create, Duration::from_mins(2)).expect("it ends");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{out:?}");
    assert!(stderr.contains(SAID), "{stderr}");
}

#[test]
fn a_slow_start_says_what_it_waits_for_at_a_terminal() {
    let slow = SlowProject::new("terminal");
    let pair = native_pty_system()
        .openpty(PtySize::default())
        .expect("open a pseudo terminal");
    let mut create = CommandBuilder::new(cli_common::beamtalk_binary());
    create.args(["workspace", "create", &slow.name, "--background"]);
    create.cwd(slow.project());
    for (key, value) in std::env::vars_os().filter(|(key, _)| key != "RUST_LOG") {
        create.env(key, value);
    }
    for (key, value) in slow.env() {
        create.env(key, value);
    }
    create.env_remove("RUST_LOG");
    let mut child = pair.slave.spawn_command(create).expect("start beamtalk");
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().expect("terminal reader");
    let shown = std::thread::spawn(move || {
        let (mut shown, mut buf) = (Vec::new(), [0u8; 4096]);
        // Linux ends a terminal that nobody holds any more with an error.
        while let Ok(n @ 1..) = reader.read(&mut buf) {
            shown.extend_from_slice(&buf[..n]);
        }
        shown
    });
    let status = child.wait().expect("wait for beamtalk");
    drop(pair.master);
    let shown = shown.join().expect("read the terminal");
    let shown = String::from_utf8_lossy(&shown);
    assert!(status.success(), "{status:?}: {shown}");
    assert!(shown.contains(SAID), "{shown}");
}
