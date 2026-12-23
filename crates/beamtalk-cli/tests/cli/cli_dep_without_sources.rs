// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A dependency whose last `.bt` file is removed (BT-6988): its old modules
//! must not load, run or go into a release, and it still is an OTP application
//! a release can stage. The build used to skip such a dependency altogether.
//!
//! A dependency without `src/` (BT-7027): its sources lie in the package root,
//! and its tests stay out of the build and the release.

use crate::cli_common::{self, git};
use crate::cli_escript::{manifest, write_files};

use std::path::Path;
use std::process::Output;
use std::time::Duration;

/// `app` with the dependency `lib`, declared as `source`. `Main lib` prints
/// where the module of `lib`'s only class is, and `LibTest` expects it nowhere.
fn write_project(root: &Path, source: &str) {
    write_files(
        root,
        &[
            ("lib/beamtalk.toml", &manifest("lib", "")),
            (
                "lib/src/lib.bt",
                "Object subclass: Lib\n\n  class v -> Integer => 1\n",
            ),
            (
                "app/beamtalk.toml",
                &manifest(
                    "app",
                    &format!(
                        "[application]\nsupervisor = \"AppSup\"\n\n[dependencies]\nlib = {source}\n"
                    ),
                ),
            ),
            (
                "app/src/app_sup.bt",
                "Supervisor subclass: AppSup\n\n  childSpecs => #()\n",
            ),
            (
                "app/src/main.bt",
                "Object subclass: Main\n\n  \
                 class lib =>\n    \
                 Console printLine: ((Erlang code) which: #'bt@lib@lib') printString\n",
            ),
            (
                "app/test/lib_test.bt",
                "TestCase subclass: LibTest\n\n  \
                 testLibIsGone =>\n    \
                 self assert: ((Erlang code) which: #'bt@lib@lib') equals: #'non_existing'\n",
            ),
        ],
    );
}

fn beamtalk(root: &Path, args: &[&str]) -> Output {
    cli_common::require_built_stdlib();
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(root.join("app")).args(args);
    cmd.env_remove("RUST_LOG");
    let out = cli_common::output_within(cmd, Duration::from_secs(100)).expect("run beamtalk");
    assert!(out.status.success(), "{args:?}: {out:?}");
    out
}

fn main_lib(root: &Path) -> String {
    let out = beamtalk(root, &["run", "Main", "lib"]);
    String::from_utf8_lossy(&out.stdout).into_owned()
}

fn files_in(dir: &Path) -> Vec<String> {
    let mut names: Vec<String> = std::fs::read_dir(dir)
        .expect("read directory")
        .map(|e| e.expect("entry").file_name().to_string_lossy().into_owned())
        .collect();
    names.sort();
    names
}

fn assert_lib_is_gone(root: &Path) {
    beamtalk(root, &["build"]);
    let ebin = files_in(&root.join("app/_build/deps/lib/ebin"));
    assert_eq!(ebin, [".beamtalk-source-root", "lib.app"]);
    assert_eq!(main_lib(root).trim(), "#non_existing");
    beamtalk(root, &["test"]);
    beamtalk(
        root,
        &["release", "--no-include-erts", "--output", "../dist"],
    );
    assert_eq!(files_in(&root.join("dist/lib/lib-0.1.0/ebin")), ["lib.app"]);
    assert_build_reuses_lib(root);
}

/// BT-7027: a build without changes leaves the compiled dependency alone.
fn assert_build_reuses_lib(root: &Path) {
    let stamp = root.join("app/_build/deps/lib/.beamtalk-stamp.json");
    beamtalk(root, &["build"]);
    let before = std::fs::read(&stamp).expect("read stamp");
    let written = std::fs::metadata(&stamp).unwrap().modified().unwrap();
    beamtalk(root, &["build"]);
    assert_eq!(std::fs::read(&stamp).expect("read stamp"), before);
    assert_eq!(
        std::fs::metadata(&stamp).unwrap().modified().unwrap(),
        written,
        "the dependency was compiled again"
    );
}

#[test]
fn a_dependency_without_src_keeps_its_tests_to_itself_bt_7027() {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    write_project(root, "{ path = \"../lib\" }");
    std::fs::rename(root.join("lib/src/lib.bt"), root.join("lib/lib.bt")).expect("move");
    std::fs::remove_dir(root.join("lib/src")).expect("remove src/");
    write_files(
        root,
        &[(
            "lib/test/own_test.bt",
            "TestCase subclass: OwnTest\n\n  testIt => self assert: true\n",
        )],
    );

    beamtalk(root, &["build"]);
    assert_eq!(
        modules_in(&root.join("app/_build/deps/lib/ebin")),
        ["bt@lib@lib.beam"]
    );
    beamtalk(
        root,
        &["release", "--no-include-erts", "--output", "../dist"],
    );
    assert_eq!(
        modules_in(&root.join("dist/lib/lib-0.1.0/ebin")),
        ["bt@lib@lib.beam"]
    );
    assert_build_reuses_lib(root);
}

#[test]
fn a_package_with_only_tests_can_be_tested_bt_7027() {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    write_files(
        root,
        &[
            ("app/beamtalk.toml", &manifest("app", "")),
            (
                "app/test/own_test.bt",
                "TestCase subclass: OwnTest\n\n  testIt => self assert: true\n",
            ),
        ],
    );

    let out = beamtalk(root, &["test"]);

    let text = String::from_utf8_lossy(&out.stdout);
    assert!(text.contains("1 passed"), "{text}");
    let app = root.join("app/_build/dev/ebin");
    assert_eq!(modules_in(&app), Vec::<String>::new());
}

fn modules_in(ebin: &Path) -> Vec<String> {
    let mut files = files_in(ebin);
    files.retain(|f| Path::new(f).extension().is_some_and(|ext| ext == "beam"));
    files
}

#[test]
fn a_path_dependency_without_its_last_source_leaves_no_module_bt_6988() {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    write_project(root, "{ path = \"../lib\" }");
    beamtalk(root, &["build"]);
    assert!(main_lib(root).contains("bt@lib@lib.beam"));

    std::fs::remove_file(root.join("lib/src/lib.bt")).expect("remove the source");

    assert_lib_is_gone(root);
}

#[test]
fn a_git_dependency_without_its_last_source_leaves_no_module_bt_6988() {
    let dir = tempfile::tempdir().expect("tempdir");
    let root = dir.path();
    let lib = root.join("lib");
    let url = cli_common::file_url(&lib);
    write_project(root, &format!("{{ git = \"{url}\", branch = \"main\" }}"));
    git(&lib, &["init", "-q", "-b", "main"]);
    git(&lib, &["add", "-A"]);
    git(&lib, &["commit", "-q", "-m", "one"]);
    beamtalk(root, &["build"]);
    assert!(main_lib(root).contains("bt@lib@lib.beam"));

    git(&lib, &["rm", "-q", "src/lib.bt"]);
    git(&lib, &["commit", "-q", "-m", "two"]);
    beamtalk(root, &["deps", "update"]);

    assert_lib_is_gone(root);
}
