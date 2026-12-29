// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7337: a `beamtalk` program and a runtime from different builds. The build
//! worker of the runtime then speaks another form of the line protocol, and every
//! command that needs it stops with one message, before anything is written.

use crate::cli_common;

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

/// The answer of a worker from before the protocol had a version: it refuses the
/// request.
const OLDER: &str = "beamtalk-compile-result-error";
/// The answer of a worker from a later build.
const NEWER: &str = "beamtalk-worker-protocol:999999";

/// A runtime whose build worker answers a request with `answer`, and then waits for
/// stdin to close, as a real one does.
fn runtime_answering(answer: &str) -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("tempdir");
    std::fs::write(dir.path().join("rebar.config"), "{deps, []}.\n").expect("rebar.config");
    let ebin = dir.path().join("_build/default/lib/beamtalk_compiler/ebin");
    std::fs::create_dir_all(&ebin).expect("mkdir ebin");
    let source = dir.path().join("beamtalk_build_worker.erl");
    std::fs::write(
        &source,
        format!(
            "-module(beamtalk_build_worker).\n-export([main/0]).\n\
             main() ->\n    _ = io:get_line(\"\"),\n    io:put_chars(\"{answer}\\n\"),\n    \
             eof = io:get_line(\"\"),\n    halt(0).\n"
        ),
    )
    .expect("write the stand-in");
    let erlc = Command::new(cli_common::erlang_bin().join("erlc"))
        .arg("-o")
        .args([&ebin, &source])
        .output()
        .expect("run erlc");
    assert!(erlc.status.success(), "{erlc:?}");
    dir
}

fn run(project: &Path, runtime: &Path, args: &[&str]) -> Output {
    cli_common::beamtalk_std()
        .current_dir(project)
        .env("BEAMTALK_RUNTIME_DIR", runtime)
        .args(args)
        .output()
        .expect("run beamtalk")
}

/// The command failed, and said once what is wrong, where, and what to do.
fn assert_mismatch(output: &Output, runtime: &Path, what: &str) {
    let text = format!(
        "{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(output.status.code(), Some(1), "{what}:\n{text}");
    assert_eq!(
        text.matches("are from different builds").count(),
        1,
        "{what}:\n{text}"
    );
    // Tests from a nextest archive start the program through a symlink. The program
    // knows itself by that name on macOS, and by the file's own name on Linux.
    let program = cli_common::beamtalk_binary();
    let real = std::fs::canonicalize(&program).expect("the program");
    let names = [program, real].map(|path| path.display().to_string());
    assert!(
        names.iter().any(|name| text.contains(name)),
        "{what} lacks one of {names:?}:\n{text}"
    );
    for part in [&runtime.display().to_string(), "just build"] {
        assert!(text.contains(part), "{what} lacks {part:?}:\n{text}");
    }
}

/// The compiled modules under `dir`, also staged ones, with their bytes.
fn beams(dir: &Path) -> Vec<(PathBuf, Vec<u8>)> {
    let mut found = Vec::new();
    let Ok(entries) = std::fs::read_dir(dir) else {
        return found;
    };
    for path in entries.map(|e| e.expect("entry").path()) {
        let name = path.to_string_lossy();
        if path.is_dir() {
            found.extend(beams(&path));
        } else if name.ends_with(".beam") || name.contains(".beam.tmp-") {
            let bytes = std::fs::read(&path).expect("read beam");
            found.push((path, bytes));
        }
    }
    found.sort();
    found
}

/// A project with a dependency, whose compile comes first.
fn project_with_dependency() -> (tempfile::TempDir, PathBuf) {
    let dir = tempfile::tempdir().expect("tempdir");
    let app = dir.path().join("app");
    let dep = dir.path().join("dep");
    cli_common::write_fixture_project(&app);
    std::fs::create_dir_all(dep.join("src")).expect("mkdir dep");
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"dep\"\nversion = \"0.1.0\"\n",
    )
    .expect("write dep manifest");
    std::fs::write(dep.join("src/Helper.bt"), "Object subclass: Helper\n").expect("write dep");
    let manifest = app.join("beamtalk.toml");
    let text = std::fs::read_to_string(&manifest).expect("read manifest");
    std::fs::write(&manifest, format!("{text}dep = {{ path = \"../dep\" }}\n"))
        .expect("write manifest");
    (dir, app)
}

#[test]
fn a_runtime_of_another_build_stops_every_command_that_compiles_bt_7337() {
    for answer in [OLDER, NEWER] {
        let runtime = runtime_answering(answer);
        let plain = cli_common::fixture_project();
        let (_dir, with_dependency) = project_with_dependency();
        for project in [plain.path(), &with_dependency] {
            for command in ["build", "check", "lint", "test"] {
                let output = run(project, runtime.path(), &[command]);
                let what = format!("{command} in {} with {answer}", project.display());
                assert_mismatch(&output, runtime.path(), &what);
                assert_eq!(beams(&project.join("_build")), [], "{what}");
            }
        }
    }
}

/// With the types already in the cache, the compile is the first to need the worker.
#[test]
fn a_runtime_of_another_build_leaves_the_beams_of_a_matching_one_bt_7337() {
    let (_dir, project) = project_with_dependency();
    let build = run(
        &project,
        &cli_common::project_root().join("runtime"),
        &["build"],
    );
    assert!(build.status.success(), "{build:?}");
    let before = beams(&project.join("_build"));
    assert!(!before.is_empty());

    for answer in [OLDER, NEWER] {
        let runtime = runtime_answering(answer);
        let output = run(&project, runtime.path(), &["build", "--force"]);
        assert_mismatch(&output, runtime.path(), answer);
        assert!(beams(&project.join("_build")) == before, "{answer}");
    }
}
