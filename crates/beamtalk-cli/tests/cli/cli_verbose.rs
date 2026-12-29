// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `-v` shows the log events of the command's own modules (BT-7375), with one
//! line for a file that is compiled, and no credentials.

use crate::cli_common;

/// The stderr of `beamtalk args` in `project`.
fn stderr(project: &std::path::Path, args: &[&str]) -> String {
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(project).args(args);
    let out = cli_common::output_within(cmd, std::time::Duration::from_mins(1)).expect("it ends");
    String::from_utf8_lossy(&out.stderr).into_owned()
}

#[test]
fn v_shows_the_events_of_the_commands_own_modules() {
    cli_common::require_built_stdlib();
    let project = cli_common::fixture_project();
    let quiet = stderr(project.path(), &["build"]);
    assert!(!quiet.contains("beamtalk::commands"), "{quiet}");

    let verbose = stderr(project.path(), &["build", "--force", "-v"]);
    assert!(
        verbose.contains("beamtalk::commands::build: Starting build"),
        "{verbose}"
    );
    let per_file = |said: &str| said.lines().filter(|line| line.contains(".bt")).count();
    let files = std::fs::read_dir(project.path().join("src")).unwrap();
    let sources = files
        .filter(|file| file.as_ref().unwrap().path().extension() == Some("bt".as_ref()))
        .count();
    assert_eq!(per_file(&verbose), sources, "{verbose}");

    let more = stderr(project.path(), &["build", "--force", "-vv"]);
    assert!(per_file(&more) > sources, "{more}");
}

#[test]
fn v_hides_the_credentials_of_a_registry() {
    let dir = tempfile::tempdir().unwrap();
    // Refused before anything is fetched, but the events name the index earlier.
    let index = "https://me:s3cret@127.0.0.1:1/index.git";
    let args = [
        "registry", "site", "--index", index, "--output", "site", "-v",
    ];
    let said = stderr(dir.path(), &args);
    assert!(said.contains("Generating registry site"), "{said}");
    assert!(said.contains("https://***@127.0.0.1:1/index.git"), "{said}");
    assert!(!said.contains("s3cret"), "{said}");
}
