// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A start of a workspace can be seen and stopped from its beginning, long before
//! there is a node (BT-7373). Most of these tests hold the project build lock, so that
//! the start stays where it compiles the project.

use crate::cli_common;
use crate::cli_mcp_start::McpClient;

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_process::file_lock::{LockedFile, open_and_lock};
use std::path::{Path, PathBuf};
use std::process::{Child, Command, Output, Stdio};
use std::time::{Duration, Instant};

const LIMIT: Duration = Duration::from_mins(1);

/// A project, and a home of its own for its workspace.
struct Project {
    dir: tempfile::TempDir,
    home: tempfile::TempDir,
}

impl Project {
    fn new() -> Self {
        cli_common::require_built_stdlib();
        Self {
            dir: cli_common::fixture_project(),
            home: tempfile::tempdir().unwrap(),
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
