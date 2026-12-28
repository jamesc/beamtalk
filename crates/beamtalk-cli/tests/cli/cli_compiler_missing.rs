// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A workspace whose compiler can't start (BT-6928) ends at the start and says
//! so in the terminal: what is wrong, which binary, and how to name another.
//! It used to report ready, and every evaluation then failed without the cause.

use crate::cli_common::{self, WorkspaceStopGuard, write_run_fixture};

use std::path::Path;
use std::time::Duration;

/// `PATH` without the directories that hold a compiler, where a node looks last. One of
/// them may be where `erl` is found, so Erlang's own directory comes first.
fn path_without_compiler() -> std::ffi::OsString {
    let name = format!("beamtalk-compiler-port{}", std::env::consts::EXE_SUFFIX);
    let path = std::env::var_os("PATH").unwrap_or_default();
    let others = std::env::split_paths(&path).filter(|dir| !dir.join(&name).exists());
    std::env::join_paths(std::iter::once(cli_common::erlang_bin()).chain(others))
        .expect("join PATH")
}

/// Run `beamtalk <args>` in `project` with `compiler` as the compiler binary.
fn beamtalk(project: &Path, compiler: &Path, args: &[&str]) -> (bool, String, String) {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .env("BEAMTALK_COMPILER_PORT_BIN", compiler)
        .env("PATH", path_without_compiler())
        .args(args)
        .write_stdin("1 + 1\n")
        .timeout(Duration::from_secs(100))
        .output()
        .expect("run beamtalk");
    (
        out.status.success(),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

fn assert_start_fails(project: &Path, compiler: &Path, args: &[&str], reason: &str) {
    let (ok, stdout, stderr) = beamtalk(project, compiler, args);
    assert!(!ok, "{args:?} succeeded:\n{stdout}\n{stderr}");
    // A long line may be wrapped for the terminal.
    let shown = stderr.split_whitespace().collect::<Vec<_>>().join(" ");
    for part in [reason, "BEAMTALK_COMPILER_PORT_BIN"] {
        assert!(shown.contains(part), "{args:?} lacks {part:?}:\n{stderr}");
    }
    for noise in ["erl_eval", "badmatch"] {
        assert!(!stderr.contains(noise), "{args:?} shows {noise}:\n{stderr}");
    }
}

fn project_with_service() -> (tempfile::TempDir, WorkspaceStopGuard) {
    let project = cli_common::fixture_project();
    let manifest = project.path().join("beamtalk.toml");
    let text = std::fs::read_to_string(&manifest).expect("read manifest");
    std::fs::write(
        &manifest,
        format!("{text}\n[application]\nsupervisor = \"AppSup\"\n"),
    )
    .expect("write manifest");
    write_run_fixture(
        project.path(),
        "AppSup",
        "Supervisor subclass: AppSup\n\n  childSpecs => #()\n",
    );
    write_run_fixture(
        project.path(),
        "Hello",
        "Object subclass: Hello\n\n  class say => Console printLine: \"hello\"\n",
    );
    let guard = WorkspaceStopGuard {
        project_dir: project.path().to_path_buf(),
        name: None,
    };
    (project, guard)
}

/// `beamtalk-mcp` starts its workspace with `workspace start --format json` and
/// passes that command's stderr on.
#[test]
fn every_way_to_start_a_workspace_names_the_missing_compiler_bt_6928() {
    let (project, _guard) = project_with_service();
    let missing = project.path().join("no-such-compiler");
    let page = "```beamtalk\n1 + 1 // => 2\n```\n";
    std::fs::write(project.path().join("page.md"), page).expect("write page");
    for args in [
        &["workspace", "start", "--format", "json"][..],
        &["run", "."],
        &["repl"],
        &["repl", "--foreground"],
        &["test-docs", "page.md"],
    ] {
        assert_start_fails(project.path(), &missing, args, "was not found");
    }
}

/// As installed in a directory that is not on `PATH`.
#[test]
fn test_docs_uses_the_compiler_beside_the_command() {
    let project = tempfile::tempdir().expect("tempdir");
    let page = "```beamtalk\n1 + 1 // => 2\n```\n";
    std::fs::write(project.path().join("page.md"), page).expect("write page");
    let out = cli_common::beamtalk_std()
        .current_dir(project.path())
        .env_remove("BEAMTALK_COMPILER_PORT_BIN")
        .env("PATH", path_without_compiler())
        .args(["test-docs", "page.md"])
        .output()
        .expect("run beamtalk");
    assert!(out.status.success(), "{out:?}");
}

/// Write a file named as the compiler that is none.
fn write_broken_compiler(dir: &Path) -> std::path::PathBuf {
    let name = format!("beamtalk-compiler-port{}", std::env::consts::EXE_SUFFIX);
    let compiler = dir.join(name);
    std::fs::create_dir_all(dir).expect("create dir");
    std::fs::write(&compiler, "not a compiler").expect("write compiler");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&compiler, std::fs::Permissions::from_mode(0o755)).expect("chmod");
    }
    compiler
}

/// BT-7333: code that compiles inside a test gets the compiler beside the command,
/// also when another toolchain's is first on `PATH`, and the one that the user named
/// when there is one.
#[test]
fn a_test_node_uses_the_compiler_of_its_command_bt_7333() {
    let project = cli_common::fixture_project();
    let started = "(Erlang application ensure_all_started: #beamtalk_compiler) isOk";
    std::fs::write(
        project.path().join("test/CompilesTest.bt"),
        format!(
            "TestCase subclass: CompilesTest\n\n  \
             testCompilerStarts => self assert: {started}\n"
        ),
    )
    .expect("write test");
    std::fs::write(
        project.path().join("compiles.btscript"),
        format!("{started}\n// => true\n"),
    )
    .expect("write script");
    let other = project.path().join("other-toolchain");
    let other_compiler = write_broken_compiler(&other);
    let path = std::env::join_paths(
        std::iter::once(other).chain(std::env::split_paths(&path_without_compiler())),
    )
    .expect("join PATH");

    for args in [
        &["test", "test/CompilesTest.bt"][..],
        &["test-script", "compiles.btscript"],
    ] {
        for named in [None, Some(&other_compiler)] {
            let mut cmd = cli_common::beamtalk_std();
            cmd.current_dir(project.path())
                .env_remove("BEAMTALK_COMPILER_PORT_BIN")
                .env("PATH", &path)
                .args(args);
            if let Some(compiler) = named {
                cmd.env("BEAMTALK_COMPILER_PORT_BIN", compiler);
            }
            let out = cmd.output().expect("run beamtalk");
            assert_eq!(
                out.status.success(),
                named.is_none(),
                "{args:?} with {named:?} named:\n{}\n{}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            );
        }
    }
}

/// A program may never compile anything, so it runs, and says what it lacks.
#[test]
fn a_program_runs_without_its_compiler_bt_6928() {
    let (project, _guard) = project_with_service();
    let missing = project.path().join("no-such-compiler");

    let (ok, stdout, stderr) = beamtalk(project.path(), &missing, &["run", "Hello", "say"]);

    assert!(ok, "{stderr}");
    assert!(stdout.contains("hello"), "{stdout}");
    assert!(stderr.contains("Running without a compiler"), "{stderr}");
    assert!(stderr.contains("was not found"), "{stderr}");
}

#[cfg(unix)]
#[test]
fn a_workspace_names_a_compiler_that_does_not_run_bt_6928() {
    use std::os::unix::fs::PermissionsExt;
    let (project, _guard) = project_with_service();
    let compiler = project.path().join("broken-compiler");
    std::fs::write(&compiler, "#!/bin/sh\nexit 3\n").expect("write script");
    for (mode, reason) in [
        (0o644, "can't be run: permission denied"),
        (0o755, "ended at once"),
    ] {
        std::fs::set_permissions(&compiler, std::fs::Permissions::from_mode(mode)).expect("chmod");
        let args = ["workspace", "start", "--format", "json"];
        assert_start_fails(project.path(), &compiler, &args, reason);
    }
}
