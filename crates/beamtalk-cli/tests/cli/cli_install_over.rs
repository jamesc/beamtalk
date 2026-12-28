// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A release unpacked over an older one (BT-5877): the installed `beamtalk`
//! removes the older version's modules, or stops and says how to repair the
//! install. The layout here holds the real binary and stand-in modules; `just
//! test-install` boots a node from a complete install in the same state.

use crate::cli_common;

use predicates::prelude::*;
use predicates::str::contains;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// The version the binary was built as, without the display-only parts.
fn version() -> String {
    let out = cli_common::beamtalk().arg("--version").output().unwrap();
    let text = String::from_utf8(out.stdout).unwrap();
    let word = text.split_whitespace().nth(1).unwrap();
    word.trim_end_matches(".dirty").to_string()
}

/// `<dir>/bin/beamtalk` with a runtime that ships `moved` in `beamtalk_runtime`.
fn install(listed_version: &str) -> TempDir {
    let dir = tempfile::tempdir().unwrap();
    install_into(dir.path(), listed_version);
    dir
}

/// [`install`] with `prefix` as the folder.
fn install_into(prefix: &Path, listed_version: &str) {
    let bin = installed_binary(prefix);
    std::fs::create_dir_all(bin.parent().unwrap()).unwrap();
    std::fs::copy(cli_common::beamtalk_binary(), &bin).unwrap();
    let modules = [
        "beamtalk_compiler/ebin/a.beam",
        "beamtalk_runtime/ebin/moved.beam",
        "beamtalk_stdlib/ebin/b.beam",
        "beamtalk_workspace/ebin/c.beam",
    ];
    for module in modules {
        let path = prefix.join("lib/beamtalk/lib").join(module);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, "").unwrap();
    }
    let list = format!(
        "version {listed_version}\nmodules {}\n{}\n",
        modules.len(),
        modules.join("\n")
    );
    std::fs::write(prefix.join("lib/beamtalk/modules.txt"), list).unwrap();
}

fn installed_binary(install: &Path) -> PathBuf {
    install
        .join("bin")
        .join(format!("beamtalk{}", std::env::consts::EXE_SUFFIX))
}

/// The older version's copy of `moved`, which would load before the new one.
fn old_copy(install: &Path) -> PathBuf {
    install.join("lib/beamtalk/lib/beamtalk_stdlib/ebin/moved.beam")
}

/// The installed binary, finding its runtime as a user's does, not the one
/// the test environment names.
fn installed(install: &Path, args: &[&str]) -> assert_cmd::assert::Assert {
    let mut cmd = assert_cmd::Command::new(installed_binary(install));
    cmd.envs(cli_common::test_env())
        .env_remove("RUST_LOG")
        .env_remove("BEAMTALK_RUNTIME_DIR")
        .env_remove("CARGO_MANIFEST_DIR")
        .current_dir(install)
        .args(args)
        .assert()
}

#[test]
fn old_modules_are_removed_and_named_once() {
    let dir = install(&version());
    let old = old_copy(dir.path());
    std::fs::write(&old, "").unwrap();
    installed(dir.path(), &["doctor"])
        .success()
        .stderr(contains("installed over an older version"))
        .stderr(contains("moved.beam"));
    assert!(!old.exists());
    let again = installed(dir.path(), &["doctor"]).success();
    assert_eq!(String::from_utf8_lossy(&again.get_output().stderr), "");
}

#[test]
fn an_old_module_that_cannot_be_removed_stops_with_the_repair() {
    let dir = install(&version());
    // `remove_file` fails on a directory for every user, root included.
    std::fs::create_dir(old_copy(dir.path())).unwrap();
    installed(dir.path(), &["doctor"])
        .failure()
        .stdout(contains("old modules from an earlier version"))
        .stdout(contains("moved.beam"))
        .stdout(contains("delete the whole folder"));

    let manifest = "[package]\nname = \"hello\"\nversion = \"0.1.0\"\n";
    std::fs::write(dir.path().join("beamtalk.toml"), manifest).unwrap();
    std::fs::create_dir(dir.path().join("src")).unwrap();
    let source = "Object subclass: Hello\n  class run => 42\n";
    std::fs::write(dir.path().join("src/hello.bt"), source).unwrap();
    // Compiled before anything of Beamtalk's, and needs only the include path.
    std::fs::create_dir(dir.path().join("native")).unwrap();
    let native = "-module(hello_native).\n\
                  -include_lib(\"beamtalk_runtime/include/beamtalk.hrl\").\n";
    std::fs::write(dir.path().join("native/hello_native.erl"), native).unwrap();
    for args in [&["build"][..], &["run", "Hello", "run"]] {
        installed(dir.path(), args)
            .failure()
            .stderr(contains("old modules from an earlier version"))
            .stderr(contains("delete the whole folder"))
            .stderr(contains("is missing").not());
    }
}

#[test]
fn modules_of_another_version_are_kept_and_doctor_says_so() {
    let dir = install("0.0.1");
    let old = old_copy(dir.path());
    std::fs::write(&old, "").unwrap();
    installed(dir.path(), &["doctor"])
        .success()
        .stdout(contains("are from 0.0.1"));
    assert!(old.exists());
}

/// BT-7352: `just dist` puts the command into the checkout, where a later `just
/// build` makes another runtime. That one was used, although a node of another
/// version refuses the command.
#[test]
fn a_command_in_dist_uses_its_own_runtime_not_the_checkouts() {
    let checkout = tempfile::tempdir().unwrap();
    let dist = checkout.path().join("dist");
    install_into(&dist, &version());
    std::fs::create_dir(checkout.path().join("runtime")).unwrap();
    std::fs::write(checkout.path().join("runtime/rebar.config"), "").unwrap();
    // In the checkout itself as well, where `runtime` is in the current folder.
    for folder in [checkout.path(), dist.as_path()] {
        let mut cmd = assert_cmd::Command::new(installed_binary(&dist));
        cmd.envs(cli_common::test_env())
            .env_remove("RUST_LOG")
            .env_remove("BEAMTALK_RUNTIME_DIR")
            .env_remove("CARGO_MANIFEST_DIR")
            .current_dir(folder)
            .arg("doctor")
            .assert()
            .stdout(contains("installed"))
            .stdout(contains("checkout").not());
    }
}
