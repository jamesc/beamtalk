// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5133: `build` takes the project lock before it reads the manifest, so a
//! build that waited on another beamtalk process sees that process's edits.

use super::*;
use beamtalk_core::build_layout::BuildLayout;
use std::sync::mpsc;
use std::time::Duration;

#[test]
fn build_reads_the_manifest_only_after_the_project_lock_is_free() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"before\"\nversion = \"0.1.0\"\n",
    );
    write_test_file(&project.join("src/main.bt"), "main := [1].");

    let held = crate::commands::dir_lock::lock_project_build(env, &project).unwrap();
    let (tx, rx) = mpsc::channel();
    let builder = std::thread::spawn({
        let project = project.clone();
        move || {
            let env = beamtalk_cli::env::Env::from_process();
            let r = build(&env, project.as_str(), &default_options(), false);
            tx.send(()).unwrap();
            r
        }
    });
    // sleep: prove the build is blocked on the lock, not merely slow to start
    assert!(rx.recv_timeout(Duration::from_millis(500)).is_err());

    // The lock holder edits the manifest (what `deps add` does) and releases.
    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"after\"\nversion = \"0.1.0\"\n",
    );
    drop(held);
    rx.recv_timeout(Duration::from_mins(2))
        .expect("build proceeds once the lock is free");
    let _ = builder.join().unwrap();

    let built = BuildLayout::new(&project).ebin_dir();
    let app = fs::read_dir(&built)
        .unwrap()
        .filter_map(Result::ok)
        .map(|e| e.file_name().to_string_lossy().into_owned())
        .find(|n| {
            std::path::Path::new(n)
                .extension()
                .is_some_and(|e| e == "app")
        })
        .expect("an .app file is written");
    assert_eq!(
        app, "after.app",
        "build used the manifest left by the holder"
    );
}

/// BT-5815: outside a package `check` takes the project lock, and runs the
/// native step, exactly when that step would write `_build/` (a `native/`
/// directory to compile, or a `_build/dev/native/ebin` to prune). A plain
/// manifest-less directory gets neither, and no `_build/`. In a package it
/// always locks and runs the step.
#[test]
fn check_locks_and_runs_native_step_only_when_it_writes_build_dir() {
    let env = &beamtalk_cli::env::Env::from_process();
    let temp = TempDir::new().unwrap();
    let project = create_test_project(&temp);
    write_test_file(&project.join("src/main.bt"), "main := [1].");
    let layout = BuildLayout::new(&project);
    let state = |p: &camino::Utf8Path| {
        let lock = lock_check_build(env, p.as_str()).unwrap();
        (lock.is_locked(), lock.run_native_step())
    };

    assert_eq!(state(&project), (false, false));
    assert!(!layout.build_root().exists(), "no _build/ for a plain dir");

    // An unrelated `_build/` (another tool's) is not a reason to lock.
    fs::create_dir_all(layout.build_root()).unwrap();
    assert_eq!(state(&project), (false, false));

    fs::create_dir_all(project.join("native")).unwrap();
    assert_eq!(state(&project), (true, true));
    fs::remove_dir(project.join("native")).unwrap();

    fs::create_dir_all(layout.native_ebin_dir()).unwrap();
    assert_eq!(state(&project), (true, true));
    // A single file's project is its parent, `src/`, which has neither.
    assert_eq!(state(&project.join("src/main.bt")), (false, false));
    fs::remove_dir_all(layout.build_root()).unwrap();

    write_test_file(
        &project.join("beamtalk.toml"),
        "[package]\nname = \"p\"\nversion = \"0.1.0\"\n",
    );
    assert_eq!(state(&project), (true, true));
}
