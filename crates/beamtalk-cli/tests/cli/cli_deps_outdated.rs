// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk deps outdated` (BT-6217): the report, the
//! JSON shape on stdout, and the `--check` exit status. The registry is a local
//! directory index, so nothing touches the network.

use crate::cli_common;

use serde_json::Value;
use std::fmt::Write as _;
use std::path::Path;

/// Exit status of `--check` when something is outdated (docs/cli-json-output.md).
const OUTDATED: i32 = 3;

/// Write a local registry index: one entry per `(name, versions)`. The packages'
/// repositories do not exist, so which releases fit together stays unknown;
/// `cli_deps_upgrade.rs` tests that with real ones.
fn write_index(root: &Path, entries: &[(&str, &[&str])]) {
    std::fs::create_dir_all(root.join("packages")).unwrap();
    for (name, versions) in entries {
        let mut toml = format!("name = \"{name}\"\n");
        for v in *versions {
            let _ = write!(
                toml,
                "\n[[versions]]\nversion = \"{v}\"\ngit = \"{}\"\n",
                cli_common::file_url(&root.join("no-such-repository"))
            );
        }
        std::fs::write(root.join("packages").join(format!("{name}.toml")), toml).unwrap();
    }
}

/// A project depending on `deps` (raw `[dependencies]` lines) with `registry`
/// as its index.
fn project(deps: &str, registry: &Path) -> tempfile::TempDir {
    let dir = cli_common::fixture_project();
    let manifest = format!(
        "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}\n\n\
         [registry]\nurl = '{}'\n",
        registry.display()
    );
    std::fs::write(dir.path().join("beamtalk.toml"), manifest).unwrap();
    dir
}

fn outdated(dir: &Path, args: &[&str]) -> (i32, String, String) {
    let out = cli_common::beamtalk()
        .current_dir(dir)
        .args(["deps", "outdated"])
        .args(args)
        .output()
        .expect("run beamtalk");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

#[test]
fn up_to_date_exits_zero_even_with_check() {
    let index = tempfile::tempdir().unwrap();
    write_index(index.path(), &[("yaml", &["0.1.0", "0.2.0"])]);
    let p = project("yaml = \"0.2.0\"", index.path());
    for args in [&[][..], &["--check"][..]] {
        let (code, stdout, stderr) = outdated(p.path(), args);
        assert_eq!(code, 0, "{stderr}");
        assert!(stdout.contains("0.2.0  (up to date)"), "{stdout}");
    }
}

#[test]
fn outdated_lists_pinned_and_latest_and_only_check_fails() {
    let index = tempfile::tempdir().unwrap();
    write_index(index.path(), &[("yaml", &["0.2.0", "0.10.0"])]);
    let p = project("yaml = \"0.2.0\"", index.path());

    let (code, stdout, stderr) = outdated(p.path(), &[]);
    assert_eq!(code, 0, "without --check the exit is 0: {stderr}");
    assert!(stdout.contains("yaml"), "{stdout}");
    assert!(stdout.contains("0.2.0 -> 0.10.0  (outdated)"), "{stdout}");
    assert!(
        stderr.contains("could not check which newer versions fit together"),
        "{stderr}"
    );

    let (code, stdout, _) = outdated(p.path(), &["--check"]);
    assert_eq!(code, OUTDATED);
    assert!(
        stdout.contains("0.2.0 -> 0.10.0"),
        "report still printed: {stdout}"
    );
    // `deps outdated` never edits the manifest or writes a lock.
    let manifest = std::fs::read_to_string(p.path().join("beamtalk.toml")).unwrap();
    assert!(manifest.contains("yaml = \"0.2.0\""), "{manifest}");
    assert!(!p.path().join("beamtalk.lock").exists());
}

#[test]
fn git_dependency_is_listed_as_not_checked() {
    let index = tempfile::tempdir().unwrap();
    write_index(index.path(), &[]);
    let p = project(
        "g = { git = \"https://example.invalid/g.git\", tag = \"v1.0.0\" }",
        index.path(),
    );
    let (code, stdout, stderr) = outdated(p.path(), &["--check"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(stdout.contains("not checked (git dependency)"), "{stdout}");
}

#[test]
fn json_is_one_array_on_stdout_with_a_fixed_shape() {
    let index = tempfile::tempdir().unwrap();
    write_index(index.path(), &[("yaml", &["0.2.0", "0.3.0"])]);
    let p = project(
        "g = { git = \"https://example.invalid/g.git\", tag = \"v1.0.0\" }\nyaml = \"0.2.0\"",
        index.path(),
    );
    for args in [
        &["--format", "json"][..],
        &["--format", "json", "--check"][..],
    ] {
        let (code, stdout, _) = outdated(p.path(), args);
        assert_eq!(
            code,
            if args.contains(&"--check") {
                OUTDATED
            } else {
                0
            }
        );
        let json: Value = serde_json::from_str(&stdout)
            .unwrap_or_else(|e| panic!("stdout is not one JSON value ({e}): {stdout}"));
        let rows = json.as_array().expect("array");
        assert_eq!(rows.len(), 2, "{json}");
        assert_eq!(rows[0]["name"], "g");
        assert_eq!(rows[0]["status"], "not_checked");
        assert!(rows[0]["pinned"].is_null() && rows[0]["latest"].is_null());
        assert_eq!(rows[1]["name"], "yaml");
        assert_eq!(rows[1]["source"], "registry");
        assert_eq!(rows[1]["pinned"], "0.2.0");
        assert_eq!(rows[1]["latest"], "0.3.0");
        assert_eq!(rows[1]["status"], "outdated");
        for key in ["available", "held_by", "held_reason"] {
            assert_eq!(rows[1].get(key), Some(&Value::Null), "{key}: {json}");
        }
    }
}

#[test]
fn unreachable_index_is_a_clear_error_with_exit_one() {
    let missing = tempfile::tempdir().unwrap();
    let p = project("yaml = \"0.2.0\"", &missing.path().join("no-such-registry"));
    for args in [&[][..], &["--check"][..], &["--format", "json"][..]] {
        let (code, stdout, stderr) = outdated(p.path(), args);
        assert_eq!(code, 1, "{stderr}");
        assert!(stdout.is_empty(), "nothing on stdout: {stdout}");
        assert!(
            stderr.contains("Cannot check for outdated dependencies"),
            "{stderr}"
        );
    }
}

#[test]
fn invalid_format_is_a_usage_error() {
    let index = tempfile::tempdir().unwrap();
    write_index(index.path(), &[]);
    let p = project("", index.path());
    let (code, stdout, _) = outdated(p.path(), &["--format", "xml"]);
    assert_eq!(code, 2);
    assert!(stdout.is_empty());
}
