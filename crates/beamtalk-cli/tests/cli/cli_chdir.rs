// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk -C <dir>` (ADR 0165, BT-6550): run as if started in `<dir>`.
//!
//! Each test starts the child in a directory that is *not* the project, so a
//! command that finds the project proves the chdir happened before the
//! command read the current directory.

use crate::cli_common;

use predicates::str::contains;

/// `-C <project> build` from an unrelated directory builds the project.
#[test]
fn dash_c_builds_the_project_in_that_directory() {
    let project = cli_common::fixture_project();
    let elsewhere = tempfile::tempdir().expect("tempdir");

    cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .arg("-C")
        .arg(project.path())
        .arg("build")
        .assert()
        .success();

    assert!(
        project.path().join("_build").exists(),
        "`-C` did not build in the project directory"
    );
    assert!(
        !elsewhere.path().join("_build").exists(),
        "`build` ran in the original directory"
    );
}

/// A leading `~/` is expanded by the tool: no shell is involved here, so the
/// literal `~/proj` reaches the process, as it does over `ssh host 'cmd'`.
#[test]
fn dash_c_expands_a_leading_tilde_slash() {
    let home = tempfile::tempdir().expect("tempdir");
    let project = home.path().join("proj");
    std::fs::create_dir(&project).expect("mkdir proj");
    cli_common::write_fixture_project(&project);
    let elsewhere = tempfile::tempdir().expect("tempdir");

    cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .env("HOME", home.path())
        .env("USERPROFILE", home.path())
        .envs(cli_common::mise_dirs_of_real_home())
        .env_remove("BEAMTALK_HOME")
        .args(["-C", "~/proj", "build"])
        .assert()
        .success();

    assert!(
        project.join("_build").exists(),
        "`-C ~/proj` did not build in $HOME/proj"
    );
}

/// A missing directory is a clear error naming it, and a non-zero exit.
#[test]
fn dash_c_missing_directory_names_it_and_fails() {
    let elsewhere = tempfile::tempdir().expect("tempdir");
    let missing = elsewhere.path().join("no-such-dir");

    cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .arg("-C")
        .arg(&missing)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("-C: cannot change directory"))
        .stderr(contains("no-such-dir"));
}

/// A file is not a directory.
#[test]
fn dash_c_a_file_is_refused() {
    let elsewhere = tempfile::tempdir().expect("tempdir");
    let file = elsewhere.path().join("a-file");
    std::fs::write(&file, "x").expect("write");

    cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .arg("-C")
        .arg(&file)
        .arg("build")
        .assert()
        .failure()
        .stderr(contains("a-file"));
}

/// `~user` is not expanded; it is rejected, not treated as a relative path.
#[test]
fn dash_c_tilde_user_is_rejected() {
    let elsewhere = tempfile::tempdir().expect("tempdir");
    std::fs::create_dir(elsewhere.path().join("~bob")).expect("mkdir ~bob");

    cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .args(["-C", "~bob", "build"])
        .assert()
        .failure()
        .stderr(contains("'~user'"));
}

/// `-C` with `repl --foreground` resolves the project (the node finds
/// `beamtalk.toml` by its relative path) from a directory that is not it.
#[test]
#[ignore = "requires beamtalk binary and erlang runtime (boots a live workspace, slow)"]
fn dash_c_with_repl_foreground_resolves_the_project() {
    let project = cli_common::fixture_project();
    let elsewhere = tempfile::tempdir().expect("tempdir");
    let epmd = cli_common::PrivateEpmd::new();

    let out = cli_common::beamtalk()
        .current_dir(elsewhere.path())
        .env("ERL_EPMD_PORT", epmd.0.to_string())
        .arg("-C")
        .arg(project.path())
        .args(["repl", "--foreground"])
        .write_stdin("File exists: \"beamtalk.toml\"\r")
        .timeout(std::time::Duration::from_mins(4))
        .output()
        .expect("run beamtalk -C repl --foreground");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        out.status.success() && stdout.lines().any(|l| l.trim() == "true"),
        "`-C <project> repl --foreground` did not resolve the project:\n{stdout}\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
}
