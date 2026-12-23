// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk deps build` (BT-6888), which a workspace runs when
//! a sync finds a changed dependency.

use crate::cli_common;

use std::path::Path;

fn write(root: &Path, file: &str, text: &str) {
    let path = root.join(file);
    std::fs::create_dir_all(path.parent().expect("parent")).expect("create directory");
    std::fs::write(path, text).expect("write");
}

/// `app` with the path dependency `lib`, each with a class and a `native/` module.
fn projects() -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    for (name, dependencies) in [
        ("lib", ""),
        ("app", "\n[dependencies]\nlib = { path = \"../lib\" }\n"),
    ] {
        write(
            root,
            &format!("{name}/beamtalk.toml"),
            &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n{dependencies}"),
        );
        write(
            root,
            &format!("{name}/native/{name}_native.erl"),
            &format!("-module({name}_native).\n-export([v/0]).\nv() -> 1.\n"),
        );
    }
    write(
        root,
        "lib/src/lib_thing.bt",
        "Object subclass: LibThing\n  class v -> Integer => 1\n",
    );
    write(
        root,
        "app/src/app_main.bt",
        "Object subclass: AppMain\n  class v -> Integer => 1\n",
    );
    dir
}

fn run(root: &Path, args: &[&str]) -> std::process::Output {
    cli_common::beamtalk()
        .current_dir(root.join("app"))
        .args(args)
        .output()
        .expect("run beamtalk")
}

fn assert_ok(output: &std::process::Output) {
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The project's own code is broken: its dependencies are built nevertheless, and
/// nothing of the project is.
#[test]
fn builds_the_dependencies_of_a_project_that_does_not_compile() {
    let dir = projects();
    let root = dir.path();
    write(
        root,
        "app/src/app_main.bt",
        "Object subclass: AppMain\n  v => ((\n",
    );
    write(
        root,
        "app/native/app_native.erl",
        "-module(app_native).\nv( ->\n",
    );
    assert_ok(&run(root, &["deps", "build"]));
    let build = root.join("app/_build");
    assert!(build.join("deps/lib/ebin/bt@lib@lib_thing.beam").is_file());
    assert!(build.join("dev/native/ebin/lib_native.beam").is_file());
    assert!(!build.join("dev/native/ebin/app_native.beam").exists());
}

/// The `native/` modules of the project and its dependencies share a directory.
#[test]
fn leaves_the_projects_native_modules_and_removes_a_dependencys_deleted_ones() {
    let dir = projects();
    let root = dir.path();
    assert_ok(&run(root, &["build"]));
    let ebin = root.join("app/_build/dev/native/ebin");
    assert!(ebin.join("lib_native.beam").is_file());
    std::fs::remove_file(root.join("lib/native/lib_native.erl")).expect("remove");
    assert_ok(&run(root, &["deps", "build"]));
    assert!(ebin.join("app_native.beam").is_file());
    assert!(!ebin.join("lib_native.beam").exists());
}

#[test]
fn an_error_names_the_dependency() {
    for (file, text) in [
        (
            "lib/src/lib_thing.bt",
            "Object subclass: LibThing\n  v => ((\n",
        ),
        ("lib/native/lib_native.erl", "-module(lib_native).\nv( ->\n"),
    ] {
        let dir = projects();
        let root = dir.path();
        assert_ok(&run(root, &["build"]));
        write(root, file, text);
        let output = run(root, &["deps", "build"]);
        assert!(!output.status.success(), "{file}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("Failed to compile dependency 'lib'"),
            "{file}: {stderr}"
        );
    }
}
