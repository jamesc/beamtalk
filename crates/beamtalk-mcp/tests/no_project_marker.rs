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
