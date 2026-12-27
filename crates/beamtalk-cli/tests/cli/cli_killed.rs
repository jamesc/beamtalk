// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A command that is killed leaves no program running that it started (BT-7026,
//! BT-7038).
//!
//! The kill is `SIGKILL` (`TerminateProcess` on Windows): the command can do nothing
//! about it, and the operating system releases its project build lock. Whatever ran
//! on would write into the next build, or run for good. A workspace and a service are
//! the exception: they are started to run on.

use crate::cli_common::{self, manifest, write_files};

use beamtalk_workspace::pid_liveness::is_process_alive;
use std::io::Write;
use std::path::Path;
use std::process::{Child, Stdio};
use std::time::{Duration, Instant};

/// Generous: a loaded machine boots a node in seconds.
const LIMIT: Duration = Duration::from_mins(1);

/// For what a killed command had started to end. Shorter than the 30 s after which
/// `beamtalk test` ends a test itself, and with it the node.
const END_LIMIT: Duration = Duration::from_secs(20);

/// Wait until `done` answers something.
fn wait_for<T>(what: &str, limit: Duration, mut done: impl FnMut() -> Option<T>) -> T {
    let deadline = Instant::now() + limit;
    loop {
        if let Some(value) = done() {
            return value;
        }
        assert!(Instant::now() < deadline, "{what}");
        // sleep: polling another process, which cannot signal this one.
        std::thread::sleep(Duration::from_millis(20));
    }
}

/// A started `beamtalk`, killed with the test if the test fails.
struct Started(Child);

impl Drop for Started {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

impl Started {
    fn new(project: &Path, args: &[&str]) -> Self {
        Self::with(project, args, |_| {})
    }

    fn with(project: &Path, args: &[&str], set: impl FnOnce(&mut std::process::Command)) -> Self {
        let mut cmd = cli_common::beamtalk_std();
        cmd.current_dir(project)
            .args(args)
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        // A process group of its own. When a killed command's orphan exits, macOS can take
        // the group for one that lost its job control, if `launchd` is in the same session
        // (a CI runner, a launch agent), and hangs up the whole group when a member is
        // stopped. The watchdog stops what it is about to kill; its order makes this rare,
        // not impossible (`deepest_first` in `beamtalk_process::descendants`, BT-7246).
        #[cfg(target_os = "macos")]
        std::os::unix::process::CommandExt::process_group(&mut cmd, 0);
        set(&mut cmd);
        Self(cmd.spawn().expect("spawn beamtalk"))
    }

    /// Wait for what the running command is to bring about.
    fn wait_for<T>(&mut self, what: &str, mut done: impl FnMut() -> Option<T>) -> T {
        wait_for(what, LIMIT, || {
            let ended = self.0.try_wait().expect("try_wait");
            assert!(ended.is_none(), "beamtalk ended by itself: {ended:?}");
            done()
        })
    }

    fn kill(mut self) {
        self.0.kill().expect("kill");
        self.0.wait().expect("wait");
    }
}

/// An expression with which a node writes its own pid to `file`.
fn write_pid(file: &Path) -> String {
    let file = file.display().to_string().replace('\\', "/");
    format!("(File writeAll: \"{file}\" contents: \"{{Erlang os getpid}}.\") isOk")
}

/// The pid in `file`, once all of it is written.
fn pid_in(file: &Path) -> Option<u32> {
    let text = std::fs::read_to_string(file).ok()?;
    Some(text.strip_suffix('.')?.parse().expect("a pid"))
}

/// Run `beamtalk <args>` until its node has written its pid to `file`, kill the
/// command, and expect the node to end.
fn assert_node_ends(mut command: Started, file: &Path) {
    let node = command.wait_for("the node did not start", || pid_in(file));
    assert!(is_process_alive(node), "the node runs");
    command.kill();
    wait_for(&format!("node {node} runs on"), END_LIMIT, || {
        (!is_process_alive(node)).then_some(())
    });
}

#[test]
fn a_killed_test_docs_ends_its_node_bt_7026() {
    let project = cli_common::fixture_project();
    let dir = project.path();
    let pid = dir.join("pid");
    let page = format!(
        "# Page\n\n```beamtalk\n{}\n// => true\nTimer sleep: 50000\n// => nil\n```\n",
        write_pid(&pid)
    );
    write_files(dir, &[("docs_in/guide.md", &page)]);

    assert_node_ends(Started::new(dir, &["test-docs", "docs_in"]), &pid);
}

#[test]
fn a_killed_run_ends_its_node_bt_7038() {
    let project = tempfile::tempdir().expect("tempdir");
    let dir = project.path();
    let pid = dir.join("pid");
    let main = format!(
        "Object subclass: Main\n\n  class go =>\n    {}\n    Timer sleep: 600000\n",
        write_pid(&pid)
    );
    write_files(
        dir,
        &[
            ("beamtalk.toml", &manifest("app", "")),
            ("src/Main.bt", &main),
        ],
    );

    assert_node_ends(Started::new(dir, &["run", "Main", "go"]), &pid);
}

#[test]
fn a_killed_test_ends_its_node_bt_7038() {
    let project = tempfile::tempdir().expect("tempdir");
    let dir = project.path();
    let pid = dir.join("pid");
    let test = format!(
        "TestCase subclass: SlowTest\n\n  testSlow =>\n    {}\n    Timer sleep: 600000\n",
        write_pid(&pid)
    );
    write_files(
        dir,
        &[
            ("beamtalk.toml", &manifest("app", "")),
            ("src/App.bt", "Object subclass: App\n"),
            ("test/SlowTest.bt", &test),
        ],
    );

    assert_node_ends(Started::new(dir, &["test"]), &pid);
}

/// Type `line` into a REPL and leave its input open.
fn enter(repl: &mut Started, line: &str) {
    let stdin = repl.0.stdin.as_mut().expect("stdin");
    writeln!(stdin, "{line}").expect("type a line");
    stdin.flush().expect("flush");
}

#[test]
fn a_killed_foreground_repl_ends_its_node_bt_7038() {
    let project = cli_common::fixture_project();
    let pid = project.path().join("pid");
    let mut repl = Started::new(project.path(), &["repl", "--foreground"]);
    enter(&mut repl, &write_pid(&pid));

    assert_node_ends(repl, &pid);
}

/// The node of a service runs on when the `beamtalk run .` that started it has ended,
/// and when a REPL on it is killed: a second REPL finds the same node.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn a_service_outlives_its_command_and_a_killed_repl_bt_7038() {
    cli_common::require_built_stdlib();
    let project = crate::cli_run::application_fixture_project();
    let dir = project.path();
    let _guard = cli_common::WorkspaceStopGuard {
        project_dir: dir.to_path_buf(),
        name: None,
    };
    let mut run = cli_common::beamtalk_run_std();
    run.current_dir(dir).arg(".");
    let out = cli_common::output_within(run, Duration::from_mins(2)).expect("`run .` returns");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );

    let nodes = ["first", "second"].map(|name| {
        let pid = dir.join(name);
        let mut repl = Started::new(dir, &["repl"]);
        enter(&mut repl, &write_pid(&pid));
        let node = repl.wait_for("the workspace did not answer", || pid_in(&pid));
        repl.kill();
        node
    });

    assert_eq!(nodes[0], nodes[1], "the workspace node was replaced");
}

/// A workspace whose `beamtalk` is killed while the node still starts can be stopped.
#[test]
#[cfg_attr(
    not(windows),
    ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"
)]
fn a_node_whose_start_was_killed_can_be_stopped_bt_6908() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    let dir = project.path();
    let home = tempfile::tempdir().expect("home");
    let name = format!("bt6908_{}", std::process::id());
    let pid_file = home.path().join("workspaces").join(&name).join("pid");
    let args = ["workspace", "create", &name, "--background"];
    let mut create = Started::with(dir, &args, |cmd| {
        cmd.env("BEAMTALK_HOME", home.path());
    });
    let node = create.wait_for("the node did not start", || {
        std::fs::read_to_string(&pid_file)
            .ok()?
            .trim()
            .parse::<u32>()
            .ok()
    });
    create.kill();

    let mut stop = cli_common::beamtalk_std();
    stop.current_dir(dir)
        .env("BEAMTALK_HOME", home.path())
        .args(["workspace", "stop", &name, "--force"]);
    let out = cli_common::output_within(stop, LIMIT).expect("stop");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(!is_process_alive(node), "the node was ended");
}

/// The build tools. Unix-only: the programs that block are shell scripts. On Windows
/// the same call (`beamtalk_process::tether`) uses a kill-on-close job, tested in
/// `winjob`.
#[cfg(unix)]
mod build_tools {
    use super::*;
    use beamtalk_process::descendants::process_tree;
    use std::os::unix::fs::PermissionsExt;

    /// Run `beamtalk <args>` in `project` until `started` exists, kill it, and expect
    /// everything it had started to end. `bin` comes first on `PATH`.
    fn assert_nothing_survives(project: &Path, bin: &Path, args: &[&str], started: &Path) {
        let path = std::env::var_os("PATH").unwrap_or_default();
        let dirs = std::iter::once(bin.to_path_buf()).chain(std::env::split_paths(&path));
        let mut command = Started::with(project, args, |cmd| {
            cmd.env("PATH", std::env::join_paths(dirs).expect("join PATH"));
        });
        command.wait_for("the program did not start", || {
            started.exists().then_some(())
        });
        let tree = process_tree(command.0.id());
        command.kill();

        assert!(tree.len() > 1, "beamtalk ran nothing: {tree:?}");
        for pid in tree {
            wait_for(&format!("{pid} runs on"), END_LIMIT, || {
                (!is_process_alive(pid)).then_some(())
            });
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
}
