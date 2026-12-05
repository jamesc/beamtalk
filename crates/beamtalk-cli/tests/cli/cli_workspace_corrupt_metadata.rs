// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `workspace list` and `prune` with a workspace whose `metadata.json` is
//! corrupt (BT-5787).
//!
//! Both used to skip such a workspace silently: `list` printed "No
//! workspaces found." while one existed, and `prune` never removed it. Now
//! `list` keeps listing the readable workspaces, exits 0 and warns on stderr,
//! naming the file, with the `help:` hint `workspace status` gives (BT-5416);
//! `prune` removes a stopped corrupt workspace like any other, and warns
//! about one it leaves in place.
//!
//! Every test runs under its own hermetic `BEAMTALK_HOME`; `workspace create`
//! (no `--background`) only writes metadata, so no node is ever started.

use crate::cli_common;

/// A hermetic `BEAMTALK_HOME` with stopped workspaces `names`, the ones in
/// `torn` with `metadata.json` cut to a third of its length, as a write that
/// never finished would leave it. Answers the home and the project.
fn home_with(names: &[&str], torn: &[&str]) -> (tempfile::TempDir, tempfile::TempDir) {
    let project = cli_common::fixture_project();
    let home = tempfile::tempdir().expect("home tempdir");
    for name in names {
        cli_common::beamtalk()
            .current_dir(project.path())
            .env("BEAMTALK_HOME", home.path())
            .args(["workspace", "create", name])
            .assert()
            .success();
    }
    for name in torn {
        let meta = metadata_path(home.path(), name);
        let bytes = std::fs::read(&meta).expect("read metadata.json");
        std::fs::write(&meta, &bytes[..bytes.len() / 3]).expect("truncate metadata.json");
    }
    (home, project)
}

fn metadata_path(home: &std::path::Path, name: &str) -> std::path::PathBuf {
    home.join("workspaces").join(name).join("metadata.json")
}

/// Run `beamtalk <args>` under `home`: (exit success, stdout, stderr).
fn run(home: &std::path::Path, project: &std::path::Path, args: &[&str]) -> (bool, String, String) {
    let out = cli_common::beamtalk_std()
        .current_dir(project)
        .env("BEAMTALK_HOME", home)
        .args(args)
        .output()
        .expect("run beamtalk");
    (
        out.status.success(),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// The warning names the corrupt file and carries the corrupt-metadata hint.
fn assert_warns_about(stderr: &str, home: &std::path::Path, name: &str, context: &str) {
    let meta = metadata_path(home, name);
    assert!(
        stderr.contains(&meta.display().to_string()),
        "{context}: stderr must name {}\n{stderr}",
        meta.display()
    );
    assert!(
        stderr.lines().any(|l| l
            .trim_start()
            .starts_with("help: delete the workspace directory")),
        "{context}: stderr must carry the help: hint\n{stderr}"
    );
}

#[test]
fn list_warns_about_a_corrupt_workspace_and_lists_the_rest() {
    let (home, project) = home_with(&["good", "torn"], &["torn"]);
    let (ok, stdout, stderr) = run(home.path(), project.path(), &["workspace", "list"]);
    let context = format!("stdout:\n{stdout}\nstderr:\n{stderr}");

    assert!(ok, "list must exit 0\n{context}");
    assert!(
        stdout.contains("good"),
        "the readable workspace is listed\n{context}"
    );
    assert!(!stdout.contains("No workspaces found."), "{context}");
    assert_warns_about(&stderr, home.path(), "torn", &context);
}

#[test]
fn list_never_says_no_workspaces_found_while_a_corrupt_one_exists() {
    let (home, project) = home_with(&["torn"], &["torn"]);
    for args in [
        &["workspace", "list"][..],
        &["workspace", "list", "--format", "json"][..],
    ] {
        let (ok, stdout, stderr) = run(home.path(), project.path(), args);
        let context = format!("{args:?}\nstdout:\n{stdout}\nstderr:\n{stderr}");
        assert!(ok, "list must exit 0\n{context}");
        assert!(!stdout.contains("No workspaces found."), "{context}");
        assert_warns_about(&stderr, home.path(), "torn", &context);
    }
}

#[test]
fn prune_removes_a_stopped_corrupt_workspace() {
    let (home, project) = home_with(&["good", "torn"], &["torn"]);
    let dir = home.path().join("workspaces").join("torn");

    let (ok, stdout, stderr) = run(
        home.path(),
        project.path(),
        &["workspace", "prune", "--dry-run"],
    );
    let context = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(ok, "{context}");
    assert!(stdout.contains("would remove torn"), "{context}");
    assert!(dir.exists(), "--dry-run deletes nothing\n{context}");

    let (ok, stdout, stderr) = run(home.path(), project.path(), &["workspace", "prune"]);
    let context = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(ok, "{context}");
    assert!(stdout.contains("removed torn"), "{context}");
    assert!(stdout.contains("removed good"), "{context}");
    assert!(
        !dir.exists(),
        "the corrupt workspace's directory is gone\n{context}"
    );
}

#[test]
fn prune_outside_the_filter_keeps_a_corrupt_workspace_and_warns() {
    let (home, project) = home_with(&["good", "torn"], &["torn"]);

    let (ok, stdout, stderr) = run(
        home.path(),
        project.path(),
        &["workspace", "prune", "--project", "good"],
    );
    let context = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(ok, "{context}");
    assert!(stdout.contains("removed good"), "{context}");
    assert!(!stdout.contains("torn"), "{context}");
    assert!(metadata_path(home.path(), "torn").exists(), "{context}");
    assert_warns_about(&stderr, home.path(), "torn", &context);
}

/// Whatever corrupted `metadata.json` may have made `node.info` unreadable
/// too, and then nobody can tell whether the workspace's node is alive:
/// prune must spare it rather than read the failure as "stopped".
#[test]
fn prune_spares_a_corrupt_workspace_whose_node_info_is_unreadable() {
    let (home, project) = home_with(&["torn"], &["torn"]);
    let dir = home.path().join("workspaces").join("torn");
    // A directory where the file should be: every platform fails to read it.
    std::fs::create_dir(dir.join("node.info")).expect("node.info dir");

    let (ok, stdout, stderr) = run(home.path(), project.path(), &["workspace", "prune"]);
    let context = format!("stdout:\n{stdout}\nstderr:\n{stderr}");
    assert!(ok, "{context}");
    assert!(!stdout.contains("removed torn"), "{context}");
    assert!(metadata_path(home.path(), "torn").exists(), "{context}");
    assert_warns_about(&stderr, home.path(), "torn", &context);
}
