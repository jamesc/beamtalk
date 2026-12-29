// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A command and a runtime of two versions (BT-7352): nothing is started, and
//! the message names both and what puts it right. A node that was started would
//! refuse the command, as it did for over a minute.

#![cfg(unix)] // the other runtime is made of symbolic links

use crate::cli_common;

use std::os::unix::fs::symlink;
use std::path::Path;
use std::time::Duration;

const OTHER_VERSION: &str = "0.0.1-dev+0ther";

/// The runtime of this checkout, but of another version, in `<dir>/runtime`.
fn runtime_of_another_version(dir: &Path) {
    let real = cli_common::project_root().join("runtime");
    let link_all = |from: &Path, to: &Path, except: &str| {
        std::fs::create_dir_all(to).unwrap();
        for entry in std::fs::read_dir(from).unwrap() {
            let entry = entry.unwrap();
            if entry.file_name() != except {
                symlink(entry.path(), to.join(entry.file_name())).unwrap();
            }
        }
    };
    let runtime = dir.join("runtime");
    link_all(&real, &runtime, "_build");
    let lib = Path::new("_build/default/lib");
    link_all(&real.join(lib), &runtime.join(lib), "beamtalk_workspace");
    let ebin = lib.join("beamtalk_workspace/ebin");
    let app = "beamtalk_workspace.app";
    link_all(&real.join(&ebin), &runtime.join(&ebin), app);

    let text = std::fs::read_to_string(real.join(&ebin).join(app)).unwrap();
    let start = text.find("{vsn,").expect("a version") + "{vsn,".len();
    let end = start + text[start..].find('}').unwrap();
    let text = format!("{}\"{OTHER_VERSION}\"{}", &text[..start], &text[end..]);
    std::fs::write(runtime.join(&ebin).join(app), text).unwrap();
}

/// A project with a service, and what `beamtalk args` says in it.
fn refused(args: &[&str]) {
    cli_common::require_built_stdlib();
    let dir = tempfile::tempdir().unwrap();
    runtime_of_another_version(dir.path());
    let project = dir.path().join("probe");
    cli_common::write_files(
        &project,
        &[
            (
                "beamtalk.toml",
                "[package]\nname = \"probe\"\nversion = \"0.1.0\"\n\n\
                 [application]\nsupervisor = \"ProbeSup\"\n",
            ),
            (
                "src/ProbeSup.bt",
                "Supervisor subclass: ProbeSup\n\n  childSpecs => #()\n",
            ),
        ],
    );
    let home = dir.path().join("home");
    let mut cmd = cli_common::beamtalk_std();
    cmd.current_dir(&project)
        .env("BEAMTALK_HOME", &home)
        .env("BEAMTALK_RUNTIME_DIR", dir.path().join("runtime"))
        .stdin(std::process::Stdio::null())
        .args(args);
    let out = cli_common::output_within(cmd, Duration::from_mins(1)).expect("it ends");
    // The error report wraps its lines.
    let said = String::from_utf8_lossy(&out.stderr);
    let said = said.split_whitespace().collect::<Vec<_>>().join(" ");

    assert!(!out.status.success(), "{args:?}: {said}");
    let versions = said.find("Version mismatch: this command is beamtalk ");
    assert!(versions.is_some(), "{args:?}: {said}");
    assert!(said.contains(OTHER_VERSION), "{args:?}: {said}");
    assert!(said.contains("No node was started"), "{args:?}: {said}");
    assert!(said.contains("BEAMTALK_RUNTIME_DIR"), "{args:?}: {said}");
    assert!(said.contains("`just build`"), "{args:?}: {said}");
    // Neither a node nor a workspace, which `workspace stop` would find.
    let workspaces = std::fs::read_dir(home.join("workspaces"));
    let left: Vec<_> = workspaces
        .into_iter()
        .flatten()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.is_dir())
        .collect();
    assert_eq!(left, Vec::<std::path::PathBuf>::new(), "{args:?}");
}

#[test]
fn run_service_refuses_a_runtime_of_another_version() {
    refused(&["run", "."]);
}

#[test]
fn repl_refuses_a_runtime_of_another_version() {
    refused(&["repl"]);
}

#[test]
fn foreground_repl_refuses_a_runtime_of_another_version() {
    refused(&["repl", "--foreground"]);
}

#[test]
fn workspace_create_refuses_a_runtime_of_another_version() {
    refused(&["workspace", "create", "probe", "--background"]);
}
