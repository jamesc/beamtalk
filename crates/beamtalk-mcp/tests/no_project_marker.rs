// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5893: `beamtalk-mcp --start` in a directory with no project marker (the
//! user's home) must refuse *before* it starts a workspace, and leave the
//! directory exactly as it found it.

use std::process::Command;

#[test]
fn start_in_home_without_project_marker_refuses_and_leaves_it_unchanged() {
    let home = tempfile::tempdir().expect("tempdir");
    let home_path = home.path().canonicalize().expect("canonicalize");
    let sibling = home_path.join("notes.bt");
    std::fs::write(&sibling, "Object subclass: Notes\n").expect("write sibling");

    let out = Command::new(env!("CARGO_BIN_EXE_beamtalk-mcp"))
        .arg("--start")
        .current_dir(&home_path)
        // `dirs::home_dir` reads HOME on Unix and the profile folder on Windows.
        .env("HOME", &home_path)
        .env("USERPROFILE", &home_path)
        .env_remove("BEAMTALK_HOME")
        .stdin(std::process::Stdio::null())
        .output()
        .expect("run beamtalk-mcp");

    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !out.status.success(),
        "server came up with no project marker:\n{stderr}"
    );
    assert!(
        stderr.contains("no beamtalk project found"),
        "expected the confinement refusal, got:\n{stderr}"
    );

    let mut entries: Vec<String> = std::fs::read_dir(&home_path)
        .expect("read home")
        .map(|e| e.expect("entry").file_name().to_string_lossy().into_owned())
        .collect();
    entries.sort();
    assert_eq!(
        entries,
        vec!["notes.bt".to_string()],
        "the refusal left state in the home directory"
    );
}

/// BT-6550: `-C <project>` makes the server serve that project, even when
/// started elsewhere; `-C ~` is refused like the home directory itself.
fn run_with_c(cwd: &std::path::Path, home: &std::path::Path, c: &str) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_beamtalk-mcp"))
        .args(["-C", c, "--start"])
        .current_dir(cwd)
        .env("HOME", home)
        .env("USERPROFILE", home)
        .env_remove("BEAMTALK_HOME")
        .stdin(std::process::Stdio::null())
        .output()
        .expect("run beamtalk-mcp")
}

#[test]
fn dash_c_tilde_is_refused_like_the_home_directory() {
    let home = tempfile::tempdir().expect("tempdir");
    let home_path = home.path().canonicalize().expect("canonicalize");
    let elsewhere = tempfile::tempdir().expect("tempdir");

    let out = run_with_c(elsewhere.path(), &home_path, "~");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "`-C ~` was served:\n{stderr}");
    assert!(
        stderr.contains("no beamtalk project found"),
        "expected the home-directory refusal, got:\n{stderr}"
    );
    assert_eq!(
        std::fs::read_dir(&home_path).expect("read home").count(),
        0,
        "the refusal left state in the home directory"
    );
}

#[test]
fn dash_c_into_a_project_passes_the_marker_check() {
    let home = tempfile::tempdir().expect("tempdir");
    let home_path = home.path().canonicalize().expect("canonicalize");
    let project = home_path.join("proj");
    std::fs::create_dir(&project).expect("mkdir");
    std::fs::write(project.join("beamtalk.toml"), "[package]\nname = \"p\"\n").expect("manifest");
    let elsewhere = tempfile::tempdir().expect("tempdir");

    // No workspace is running and `--start` would boot one, so ask for a
    // port that cannot answer: the run must get past the confinement
    // refusal, and fail only later, at the connection.
    let out = Command::new(env!("CARGO_BIN_EXE_beamtalk-mcp"))
        .args(["-C", "~/proj", "--port", "1"])
        .current_dir(elsewhere.path())
        .env("HOME", &home_path)
        .env("USERPROFILE", &home_path)
        .env_remove("BEAMTALK_HOME")
        .stdin(std::process::Stdio::null())
        .output()
        .expect("run beamtalk-mcp");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(
        !stderr.contains("no beamtalk project found"),
        "`-C ~/proj` was refused as a non-project:\n{stderr}"
    );
}

#[test]
fn dash_c_missing_directory_names_it() {
    let elsewhere = tempfile::tempdir().expect("tempdir");
    let missing = elsewhere.path().join("nope");
    let out = run_with_c(
        elsewhere.path(),
        elsewhere.path(),
        missing.to_str().expect("utf8"),
    );
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success());
    assert!(
        stderr.contains("-C: cannot change directory") && stderr.contains("nope"),
        "got:\n{stderr}"
    );
}
