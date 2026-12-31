// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A start of a workspace can be seen and stopped from its beginning, long before
//! there is a node (BT-7373). Most of these tests hold the project build lock, so that
//! the start stays where it compiles the project.

use crate::cli_common;
use crate::cli_mcp_start::McpClient;

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_process::file_lock::{LockedFile, open_and_lock};
#[cfg(unix)]
use std::io::{BufRead as _, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::time::{Duration, Instant};

const LIMIT: Duration = Duration::from_mins(1);

/// A project, and a home of its own for its workspace.
struct Project {
    dir: tempfile::TempDir,
    home: tempfile::TempDir,
    /// `PATH` for its commands, if not that of the tests.
    path: Option<std::ffi::OsString>,
}

impl Project {
    fn new() -> Self {
        cli_common::require_built_stdlib();
        Self {
            dir: cli_common::fixture_project(),
            home: tempfile::tempdir().unwrap(),
            path: None,
        }
    }

    fn path(&self) -> &Path {
        self.dir.path()
    }

    /// Lets no build of the project go on until it is dropped.
    fn hold_build(&self) -> LockedFile {
        let root = camino::Utf8Path::from_path(self.path()).unwrap();
        let lock = BuildLayout::new(root).build_root().join(".build.lock");
        std::fs::create_dir_all(lock.parent().unwrap()).unwrap();
        open_and_lock(lock.as_std_path(), "build", || {}).expect("lock the build")
    }

    fn command(&self, args: &[&str]) -> Command {
        let mut command = cli_common::beamtalk_std();
        command
            .env("BEAMTALK_HOME", self.home.path())
            .current_dir(self.path())
            .args(args);
        if let Some(path) = &self.path {
            command.env("PATH", path);
        }
        command
    }

    fn run(&self, args: &[&str]) -> Output {
        cli_common::output_within(self.command(args), LIMIT).expect("it ends")
    }

    fn start(&self) -> Child {
        self.command(&["workspace", "start"])
            .stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null())
            .spawn()
            .expect("start beamtalk")
    }

    /// The status of each workspace of the project.
    fn statuses(&self) -> Vec<String> {
        let out = self.run(&["workspace", "list", "--format", "json", "--project", "."]);
        assert!(out.status.success(), "{out:?}");
        let list: serde_json::Value = serde_json::from_slice(&out.stdout).expect("JSON");
        list.as_array()
            .expect("a list")
            .iter()
            .map(|workspace| workspace["status"].as_str().unwrap().to_string())
            .collect()
    }

    fn wait_for_status(&self, status: &str) {
        let deadline = Instant::now() + LIMIT;
        while self.statuses() != [status] {
            assert!(Instant::now() < deadline, "never {status}");
        }
    }

    /// `workspace stop` succeeds, and nothing runs or starts after it.
    fn stop(&self) {
        let out = self.run(&["workspace", "stop"]);
        assert!(out.status.success(), "{out:?}");
        assert_eq!(self.statuses(), ["stopped"]);
    }

    /// Whether some workspace has the file `name`.
    fn has_file(&self, name: &str) -> bool {
        std::fs::read_dir(self.home.path().join("workspaces"))
            .into_iter()
            .flatten()
            .flatten()
            .any(|workspace| workspace.path().join(name).exists())
    }

    /// The records of starts, as files.
    fn records(&self) -> Vec<PathBuf> {
        let workspaces = std::fs::read_dir(self.home.path().join("workspaces"));
        workspaces
            .into_iter()
            .flatten()
            .flatten()
            .filter_map(|workspace| std::fs::read_dir(workspace.path().join("starts")).ok())
            .flatten()
            .flatten()
            .map(|record| record.path())
            .collect()
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = cli_common::output_within(self.command(&["workspace", "stop", "--force"]), LIMIT);
    }
}

/// The report: the client got its answer and left, and `stop` found no workspace.
#[test]
fn stop_ends_the_start_of_an_mcp_client_that_left_at_once() {
    let project = Project::new();
    let build = project.hold_build();
    let beamtalk = cli_common::beamtalk_binary();
    let mut mcp = McpClient::spawn(
        project.path(),
        beamtalk.parent().unwrap(),
        &["--start"],
        &[("BEAMTALK_HOME", project.home.path().into())],
    );
    mcp.initialize("leaves-at-once");
    assert_eq!(project.statuses(), ["starting"]);
    mcp.close_stdin();
    project.stop();
    // The server's output ends only when the start is gone too.
    mcp.close_and_expect_eof(LIMIT);
    drop(build);
    assert_eq!(project.statuses(), ["stopped"]);
}

#[test]
fn stop_ends_every_start_that_has_no_node_yet() {
    let project = Project::new();
    let _build = project.hold_build();
    let mut starts = [project.start(), project.start()];
    let deadline = Instant::now() + LIMIT;
    while project.records().len() < starts.len() {
        assert!(Instant::now() < deadline, "the starts are not recorded");
        std::thread::sleep(Duration::from_millis(10)); // sleep: poll
    }
    project.stop();
    for start in &mut starts {
        let status = start.wait().unwrap();
        assert!(!status.success(), "it was ended: {status}");
    }
}

#[test]
fn a_start_that_was_killed_is_not_starting_and_the_next_one_works() {
    let project = Project::new();
    let build = project.hold_build();
    let mut killed = project.start();
    project.wait_for_status("starting");
    killed.kill().unwrap();
    killed.wait().unwrap();
    assert_eq!(project.statuses(), ["stopped"]);
    let out = project.run(&["workspace", "stop"]);
    assert!(!out.status.success(), "there is nothing to stop: {out:?}");
    drop(build);

    let out = project.run(&["workspace", "start"]);
    assert!(out.status.success(), "{out:?}");
    assert_eq!(project.statuses(), ["running"]);
    assert_eq!(project.records(), Vec::<PathBuf>::new());
    project.stop();
}

#[test]
fn stop_waits_for_a_start_that_has_begun_its_node_and_stops_that() {
    let project = Project::new();
    let mut start = project.start();
    let deadline = Instant::now() + LIMIT;
    let begun = |path: &PathBuf| path.extension().is_some_and(|ext| ext == "node");
    while !project.records().iter().any(begun) {
        assert!(Instant::now() < deadline, "the start never got to its node");
        std::thread::sleep(Duration::from_millis(2)); // sleep: poll
    }
    project.stop();
    assert!(start.wait().unwrap().success(), "it was not killed");
}

/// A start that is killed when it has just begun its node.
fn kill_a_start_at_its_node(project: &Project, after: u64) {
    let mut killed = project.start();
    let deadline = Instant::now() + LIMIT;
    while !project.has_file("startup.log") {
        assert!(Instant::now() < deadline, "the start never got to its node");
        std::thread::sleep(Duration::from_millis(2)); // sleep: poll
    }
    std::thread::sleep(Duration::from_millis(after)); // sleep: how far the node gets
    killed.kill().unwrap();
    killed.wait().unwrap();
}

/// The node of the killed start holds its name until it ends itself. The next node waits
/// for that, after a `stop` and without one (BT-7408).
#[test]
fn a_start_right_after_one_that_was_killed_at_its_node_works() {
    for stop in [true, false, true, false] {
        let project = Project::new();
        kill_a_start_at_its_node(&project, 0);
        if stop {
            project.stop();
        }
        let out = project.run(&["workspace", "start"]);
        assert!(out.status.success(), "stopped before: {stop}: {out:?}");
        assert_eq!(project.statuses(), ["running"]);
    }
}

/// An `erl` for which the node of a workspace gets stuck where a test wants it, as on a
/// machine that is busy enough, for as long as the file `hold` is there.
#[cfg(unix)]
struct SlowErl {
    dir: tempfile::TempDir,
}

#[cfg(unix)]
impl SlowErl {
    /// Before the node looks for its permit, but with its name.
    const BEFORE_ITS_PERMIT: &str = "Wait()";
    /// When it has written its PID and starts its applications.
    const WHILE_IT_BOOTS: &str = "sys:suspend(application_controller), \
         spawn(fun() -> Wait(), sys:resume(application_controller) end)";

    fn new(project: &mut Project, stuck: &str) -> Self {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = tempfile::tempdir().unwrap();
        let slow = Self { dir };
        let (hold, reached) = (slow.hold(), slow.reached());
        std::fs::write(&hold, "").unwrap();
        // As in an installation, or the CLI looks for the `erl` behind it.
        let bin = slow.dir.path().join("bin");
        std::fs::create_dir_all(&bin).unwrap();
        std::fs::create_dir_all(slow.dir.path().join("releases")).unwrap();
        let real = beamtalk_process::erl::erl_program(&beamtalk_env::Env::from_process());
        let erl = bin.join("erl");
        let script = format!(
            "#!/bin/sh\n\
             case \"$*\" in *take_permit*) if [ -e '{hold}' ]; then exec '{real}' -eval '\
             Wait = fun Wait() -> case filelib:is_file(\"{hold}\") of \
             true -> timer:sleep(20), Wait(); false -> ok end end, \
             file:write_file(\"{reached}\", os:getpid()), {stuck}.' \"$@\"; fi;; esac\n\
             exec '{real}' \"$@\"\n",
            hold = hold.display(),
            reached = reached.display(),
            real = real.display(),
        );
        std::fs::write(&erl, script).unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = std::env::var_os("PATH").unwrap_or_default();
        let dirs = std::iter::once(bin).chain(std::env::split_paths(&path));
        project.path = Some(std::env::join_paths(dirs).unwrap());
        slow
    }

    fn hold(&self) -> PathBuf {
        self.dir.path().join("hold")
    }

    fn reached(&self) -> PathBuf {
        self.dir.path().join("reached")
    }

    /// Start the workspace, and kill that when its node is stuck and `there`. Returns the
    /// node's PID.
    fn kill_a_start(&self, project: &Project, there: impl Fn() -> bool) -> u32 {
        let mut killed = project.start();
        let deadline = Instant::now() + LIMIT;
        let node = loop {
            assert!(Instant::now() < deadline, "the node never got there");
            let pid = std::fs::read_to_string(self.reached()).unwrap_or_default();
            if let Ok(pid) = pid.parse()
                && there()
            {
                break pid;
            }
            std::thread::sleep(Duration::from_millis(10)); // sleep: poll
        };
        killed.kill().unwrap();
        killed.wait().unwrap();
        node
    }

    /// The next node isn't slow, nor is the one that is stuck from now on.
    fn let_go(&self) {
        std::fs::remove_file(self.hold()).unwrap();
    }
}

/// However long the node of the killed start would take to look for its permit: it is
/// ended, and doesn't come up when it can go on (BT-7478).
#[cfg(unix)]
#[test]
fn a_start_after_a_killed_one_does_not_wait_for_a_slow_node() {
    for stop in [true, false] {
        let mut project = Project::new();
        let slow = SlowErl::new(&mut project, SlowErl::BEFORE_ITS_PERMIT);
        let node = slow.kill_a_start(&project, || true);
        assert!(!project.has_file("pid"));
        assert!(beamtalk_workspace::pid_liveness::is_process_alive(node));
        if stop {
            project.stop();
            assert!(!beamtalk_workspace::pid_liveness::is_process_alive(node));
        }
        // So that only the next node isn't stuck.
        let path = project.path.take();
        let out = project.run(&["workspace", "start"]);
        assert!(out.status.success(), "stopped before: {stop}: {out:?}");
        assert_eq!(project.statuses(), ["running"]);
        assert!(!beamtalk_workspace::pid_liveness::is_process_alive(node));
        project.path = path;
        slow.let_go();
    }
}

/// The same for a command that compiles the project without using the workspace: the node
/// would load what this command writes, whatever build it is of (BT-7512).
#[cfg(unix)]
#[test]
fn a_command_that_compiles_ends_the_node_of_a_killed_start() {
    for args in [
        &["workspace", "start", "--workspace", "second"][..],
        &["test"],
        &["build"],
    ] {
        let mut project = Project::new();
        if args[0] == "workspace" {
            let out = project.run(&["workspace", "create", "second"]);
            assert!(out.status.success(), "{out:?}");
        }
        let slow = SlowErl::new(&mut project, SlowErl::BEFORE_ITS_PERMIT);
        let node = slow.kill_a_start(&project, || true);
        // So that only this node is stuck.
        let path = project.path.take();
        let out = project.run(args);
        assert!(out.status.success(), "{args:?}: {out:?}");
        assert!(
            !beamtalk_workspace::pid_liveness::is_process_alive(node),
            "{args:?}: {out:?}"
        );
        project.path = path;
        slow.let_go();
        if args[0] == "workspace" {
            let out = project.run(&["workspace", "stop", "second"]);
            assert!(out.status.success(), "{out:?}");
        }
    }
}

/// The node of the killed start has its PID on record and goes on. The next start waits
/// for it and uses it (BT-7478).
#[cfg(unix)]
#[test]
fn a_start_after_a_killed_one_waits_for_its_node_that_boots() {
    let mut project = Project::new();
    let slow = SlowErl::new(&mut project, SlowErl::WHILE_IT_BOOTS);
    let node = slow.kill_a_start(&project, || project.has_file("pid"));
    assert_eq!(project.statuses(), ["starting"]);

    let mut command = project.command(&["workspace", "start"]);
    let mut next = command
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    // The node is stuck until the start has met it. A start that doesn't wait ends.
    let mut said = String::new();
    for line in BufReader::new(next.stderr.take().unwrap()).lines() {
        said.push_str(&line.unwrap());
        if said.contains("Waiting until it has started") && slow.hold().exists() {
            slow.let_go();
        }
    }
    assert!(next.wait().unwrap().success(), "{said}");
    assert!(!slow.hold().exists(), "it did not wait: {said}");
    assert_eq!(project.statuses(), ["running"]);
    assert!(beamtalk_workspace::pid_liveness::is_process_alive(node));
    project.stop();
}

/// The CLI is killed between the spawn of the node and the moment the node writes its PID,
/// about half a second later: earlier and later kills are right, too (BT-7408).
#[test]
fn stop_after_a_start_that_was_killed_while_its_node_boots_leaves_nothing() {
    for after in [0, 150, 300, 600] {
        let project = Project::new();
        kill_a_start_at_its_node(&project, after);
        project.stop();
        // sleep: a node that nobody stopped is up by then
        std::thread::sleep(Duration::from_secs(2));
        assert_eq!(project.statuses(), ["stopped"], "killed after {after} ms");
        assert!(!project.has_file("pid"), "killed after {after} ms");
    }
}

/// As after Ctrl-C while the project compiles for the first time.
#[test]
fn stop_finds_the_running_workspace_and_not_one_that_was_never_used() {
    let project = Project::new();
    let build = project.hold_build();
    let mut killed = project.start();
    project.wait_for_status("starting");
    killed.kill().unwrap();
    killed.wait().unwrap();
    drop(build);

    let name = format!("used-{}", std::process::id());
    let out = project.run(&["workspace", "create", &name, "--background"]);
    assert!(out.status.success(), "{out:?}");
    let out = project.run(&["workspace", "stop"]);
    assert!(out.status.success(), "{out:?}");
    assert_eq!(project.statuses(), ["stopped", "stopped"]);
}

/// `workspace stop` would find it instead of the project's running one (BT-7352).
#[test]
fn a_service_that_does_not_compile_leaves_no_workspace() {
    let project = Project::new();
    let manifest = project.path().join("beamtalk.toml");
    let mut text = std::fs::read_to_string(&manifest).unwrap();
    text.push_str("\n[application]\nsupervisor = \"Missing\"\n");
    std::fs::write(&manifest, text).unwrap();
    std::fs::write(project.path().join("src/broken.bt"), "Object subclass: ]\n").unwrap();
    let out = project.run(&["run", "."]);
    let said = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success() && said.contains("Building"), "{said}");
    assert_eq!(project.statuses(), Vec::<String>::new(), "{out:?}");

    // Of two at once, the one that ends last removes it.
    let runs = [(); 2].map(|()| {
        let mut run = project.command(&["run", "."]);
        run.stdin(Stdio::null())
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        run.spawn().expect("run beamtalk")
    });
    for mut run in runs {
        assert!(!run.wait().unwrap().success());
    }
    assert_eq!(project.statuses(), Vec::<String>::new());
}
