// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A command that is killed leaves no program running that it started (BT-7026).
//!
//! The kill is `SIGKILL`: the command can do nothing about it, and the operating
//! system releases its project build lock. Whatever ran on would write into the
//! next build, or run for good.
//!
//! Unix-only: the programs that block are shell scripts. On Windows the same call
//! (`beamtalk_process::tether`) uses a kill-on-close job, tested in `winjob`.

#![cfg(unix)]

use crate::cli_common::{self, manifest, write_files};

use beamtalk_process::descendants::process_tree;
use beamtalk_workspace::pid_liveness::is_process_alive;
use std::os::unix::fs::PermissionsExt;
use std::path::Path;
use std::process::Stdio;
use std::time::{Duration, Instant};

/// Generous: a loaded machine boots a node in seconds.
const LIMIT: Duration = Duration::from_secs(60);

fn wait_until(what: &str, mut done: impl FnMut() -> bool) {
    let deadline = Instant::now() + LIMIT;
    while !done() {
        assert!(Instant::now() < deadline, "{what}");
        // sleep: polling another process, which cannot signal this one.
        std::thread::sleep(Duration::from_millis(20));
    }
}

/// Run `beamtalk <args>` in `project` until `started` exists, kill it, and expect
/// everything it had started to end. `bin` comes first on `PATH`.
fn assert_nothing_survives(project: &Path, bin: &Path, args: &[&str], started: &Path) {
    let path = std::env::var_os("PATH").unwrap_or_default();
    let dirs = std::iter::once(bin.to_path_buf()).chain(std::env::split_paths(&path));
    let mut command = cli_common::beamtalk_std()
        .current_dir(project)
        .args(args)
        .env("PATH", std::env::join_paths(dirs).expect("join PATH"))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
        .expect("spawn beamtalk");
    wait_until("the program did not start", || {
        assert!(
            command.try_wait().expect("try_wait").is_none(),
            "beamtalk ended before it was killed"
        );
        started.exists()
    });
    let tree = process_tree(command.id());

    command.kill().expect("kill");
    command.wait().expect("wait");

    assert!(tree.len() > 1, "beamtalk ran nothing: {tree:?}");
    for pid in tree {
        wait_until(&format!("{pid} runs on"), || !is_process_alive(pid));
    }
}

/// A program `name` in `bin` that reports its start and then never ends, when its
/// arguments contain `when`. Otherwise it is the real one.
fn blocking_program(bin: &Path, name: &str, when: &str, started: &Path) {
    std::fs::create_dir_all(bin).expect("create bin");
    let script = format!(
        "#!/bin/sh\ncase \"$*\" in\n  *{when}*) : > '{}'; sleep 600; exit 1;;\nesac\n\
         PATH=${{PATH#*:}}\nexec {name} \"$@\"\n",
        started.display()
    );
    let file = bin.join(name);
    std::fs::write(&file, script).expect("write program");
    std::fs::set_permissions(&file, std::fs::Permissions::from_mode(0o755)).expect("chmod");
}

#[test]
fn a_killed_build_ends_rebar3_and_its_git_bt_7026() {
    let project = tempfile::tempdir().expect("tempdir");
    let dir = project.path();
    let started = dir.join("started");
    write_files(
        dir,
        &[(
            "beamtalk.toml",
            &manifest(
                "app",
                "[native.dependencies]\nfoo = { git = \"https://example.invalid/foo\", branch = \"main\" }\n",
            ),
        )],
    );
    write_files(dir, &[("src/App.bt", "Object subclass: App\n")]);
    blocking_program(&dir.join("bin"), "git", "clone", &started);

    assert_nothing_survives(dir, &dir.join("bin"), &["build"], &started);
}

#[test]
fn a_killed_build_ends_erlc_bt_7026() {
    let project = tempfile::tempdir().expect("tempdir");
    let dir = project.path();
    let started = dir.join("started");
    write_files(
        dir,
        &[
            ("beamtalk.toml", &manifest("app", "")),
            ("src/App.bt", "Object subclass: App\n"),
            ("native/app_native.erl", "-module(app_native).\n"),
        ],
    );
    blocking_program(&dir.join("bin"), "erlc", "app_native.erl", &started);

    assert_nothing_survives(dir, &dir.join("bin"), &["build"], &started);
}

/// The `git` that fetches a dependency writes to `_build/deps/`.
#[test]
fn a_killed_build_ends_the_git_of_a_dependency_bt_7026() {
    let project = tempfile::tempdir().expect("tempdir");
    let dir = project.path();
    let started = dir.join("started");
    write_files(
        dir,
        &[
            (
                "beamtalk.toml",
                &manifest(
                    "app",
                    "[dependencies]\nlib = { git = \"https://example.invalid/lib\", branch = \"main\" }\n",
                ),
            ),
            ("src/App.bt", "Object subclass: App\n"),
        ],
    );
    blocking_program(&dir.join("bin"), "git", "clone", &started);

    assert_nothing_survives(dir, &dir.join("bin"), &["build"], &started);
}

#[test]
fn a_killed_test_docs_ends_its_node_bt_7026() {
    let project = cli_common::fixture_project();
    let dir = project.path();
    let started = dir.join("started");
    write_files(
        dir,
        &[(
            "docs_in/guide.md",
            &format!(
                "# Page\n\n```beamtalk\n(File writeAll: \"{}\" contents: \"x\") isOk\n// => true\n\
                 Timer sleep: 50000\n// => nil\n```\n",
                started.display()
            ),
        )],
    );

    assert_nothing_survives(dir, dir, &["test-docs", "docs_in"], &started);
}
