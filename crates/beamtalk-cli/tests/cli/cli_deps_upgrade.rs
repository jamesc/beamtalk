// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk deps upgrade` (BT-7220), and for what
//! `deps outdated` says about a release that does not fit yet. Index and
//! packages are local `file://` repositories. The search itself is tested in
//! `deps/upgrade_tests.rs`.

use crate::cli_common::{self, registry::Registry};
use crate::cli_deps_add::STALE;

use serde_json::Value;
use std::path::Path;

const PINS: &str = "http = \"0.3.6\"  # the client\nlinear = \"0.1.3\"";

/// The registry of the example in BT-7220: `linear` 0.1.5 needs `http` 0.4.0
/// while 0.5.0 is out.
fn registry() -> Registry {
    let mut registry = Registry::with_releases(&[]);
    for version in ["0.3.6", "0.4.0", "0.5.0"] {
        registry.publish_package("http", version, "");
    }
    registry.publish_package("linear", "0.1.3", "http = \"0.3.6\"");
    registry.publish_package("linear", "0.1.5", "http = \"0.4.0\"");
    registry
}

pub fn deps(project: &Path, args: &[&str]) -> (i32, String, String) {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .arg("deps")
        .args(args)
        .output()
        .expect("run beamtalk");
    (
        out.status.code().unwrap_or(-1),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

pub fn read(project: &Path, file: &str) -> String {
    std::fs::read_to_string(project.join(file)).unwrap()
}

#[test]
fn upgrade_reports_and_writes_the_newest_versions_that_fit() {
    let registry = registry();
    let project = registry.project(PINS);
    let before = read(project.path(), "beamtalk.toml");

    let (code, dry, stderr) = deps(project.path(), &["upgrade", "--dry-run"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(dry.contains("nothing was written"), "{dry}");
    assert_eq!(read(project.path(), "beamtalk.toml"), before);
    assert!(!project.path().join("beamtalk.lock").exists());

    let (code, stdout, stderr) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 0, "{stderr}");
    let table = "  http    0.3.6 -> 0.4.0  new series  (0.5.0 is out; linear 0.1.5 needs 0.4.0)\n  \
                 linear  0.1.3 -> 0.1.5\n";
    assert!(stdout.starts_with(table), "{stdout}");
    assert!(dry.starts_with(table), "{dry}");
    assert_eq!(
        read(project.path(), "beamtalk.toml"),
        before.replace("0.3.6", "0.4.0").replace("0.1.3", "0.1.5")
    );
    let lock = read(project.path(), "beamtalk.lock");
    assert!(
        lock.contains("tag:v0.4.0") && lock.contains("tag:v0.1.5"),
        "{lock}"
    );

    let (code, stdout, _) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 0);
    assert!(stdout.contains("Nothing to upgrade."), "{stdout}");
}

/// With `safe.bareRepository=explicit` git refuses a bare repository that it
/// finds by itself, as the ones are that hold the fetched releases.
#[test]
fn upgrade_works_where_git_wants_bare_repositories_named() {
    let registry = registry();
    let project = registry.project(PINS);

    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .env("GIT_CONFIG_COUNT", "1")
        .env("GIT_CONFIG_KEY_0", "safe.bareRepository")
        .env("GIT_CONFIG_VALUE_0", "explicit")
        .args(["deps", "upgrade", "--dry-run"])
        .output()
        .expect("run beamtalk");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{stderr}");
    assert!(stdout.contains("0.3.6 -> 0.4.0"), "{stdout}");
}

/// Run `deps args` as a hook of the repository in `project` does: git gives a
/// hook the `GIT_DIR` of that repository.
fn deps_in_a_git_hook(project: &Path, args: &[&str]) {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .env("GIT_DIR", project.join(".git"))
        .arg("deps")
        .args(args)
        .output()
        .expect("run beamtalk");
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{stderr}");
    assert!(!stderr.contains(".kept-"), "{stderr}");
}

#[test]
fn upgrade_in_a_git_hook_leaves_the_repository_alone() {
    let registry = registry();
    let project = registry.project(PINS);
    cli_common::git(project.path(), &["init", "--quiet"]);

    // The second run refreshes the clone of the index that the first one made.
    for _ in 0..2 {
        deps_in_a_git_hook(project.path(), &["upgrade", "--dry-run"]);
    }
    let bare = cli_common::git(project.path(), &["config", "core.bare"]);
    assert_eq!(bare, "false");
    assert_eq!(cli_common::git(project.path(), &["tag"]), "");
}

/// The project's repository has a branch of the same name as the dependency's.
#[test]
fn update_in_a_git_hook_checks_out_and_locks_the_dependency() {
    let dep = tempfile::tempdir().unwrap();
    let project = tempfile::tempdir().unwrap();
    let url = cli_common::file_url(dep.path());
    let on_dep = format!("[dependencies]\nhttp = {{ git = \"{url}\", branch = \"main\" }}\n");
    for (dir, manifest) in [
        (dep.path(), cli_common::manifest("http", "")),
        (project.path(), cli_common::manifest("app", &on_dep)),
    ] {
        cli_common::write_files(dir, &[("beamtalk.toml", &manifest)]);
        cli_common::git(dir, &["init", "--quiet", "-b", "main"]);
        cli_common::git(dir, &["add", "."]);
        cli_common::git(dir, &["commit", "--quiet", "-m", "first"]);
    }
    cli_common::git(
        project.path(),
        &["update-ref", "refs/remotes/origin/main", "HEAD"],
    );

    deps_in_a_git_hook(project.path(), &["update"]);

    let head = cli_common::git(project.path(), &["symbolic-ref", "HEAD"]);
    assert_eq!(head, "refs/heads/main");
    let locked = cli_common::git(dep.path(), &["rev-parse", "HEAD"]);
    let lock = read(project.path(), "beamtalk.lock");
    assert!(lock.contains(&locked), "{lock}");
}

#[test]
fn json_is_one_array_on_stdout_with_a_fixed_shape() {
    let registry = registry();
    let project = registry.project(&format!("{PINS}\nlocal = {{ path = \"local\" }}"));
    cli_common::write_files(
        project.path(),
        &[("local/beamtalk.toml", &cli_common::manifest("local", ""))],
    );
    let args = ["upgrade", "--dry-run", "--format", "json"];
    let (code, stdout, stderr) = deps(project.path(), &args);
    assert_eq!(code, 0, "{stderr}");
    let json: Value = serde_json::from_str(&stdout)
        .unwrap_or_else(|e| panic!("stdout is not one JSON value ({e}): {stdout}"));
    assert_eq!(
        json,
        serde_json::json!([
            { "name": "http", "source": "registry", "from": "0.3.6", "to": "0.4.0",
              "latest": "0.5.0", "status": "upgraded", "overridden": false, "new_series": true,
              "held_by": "linear", "held_reason": "linear 0.1.5 needs 0.4.0" },
            { "name": "linear", "source": "registry", "from": "0.1.3", "to": "0.1.5",
              "latest": "0.1.5", "status": "upgraded", "overridden": false, "new_series": false,
              "held_by": null, "held_reason": null },
            { "name": "local", "source": "path", "from": null, "to": null,
              "latest": null, "status": "not_checked", "overridden": false, "new_series": false,
              "held_by": null, "held_reason": null },
        ])
    );
}

#[test]
fn outdated_says_which_newer_release_cannot_be_taken_yet() {
    let registry = registry();
    let project = registry.project(PINS);
    let (code, stdout, stderr) = deps(project.path(), &["outdated"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(
        stdout.contains(
            "0.3.6 -> 0.5.0  (outdated)  0.4.0 can be taken, 0.5.0 not yet: linear 0.1.5 needs 0.4.0"
        ),
        "{stdout}"
    );
    assert!(stdout.contains("beamtalk deps upgrade"), "{stdout}");

    let (_, stdout, _) = deps(project.path(), &["outdated", "--format", "json"]);
    let json: Value = serde_json::from_str(&stdout).unwrap();
    assert_eq!(json[0]["available"], "0.4.0", "{json}");
    assert_eq!(json[0]["held_by"], "linear", "{json}");
    assert_eq!(json[1]["available"], "0.1.5", "{json}");
    assert!(json[1]["held_reason"].is_null(), "{json}");
}

#[test]
fn a_name_that_cannot_be_upgraded_is_refused_and_nothing_is_written() {
    let registry = registry();
    let project = registry.project(&format!(
        "{PINS}\nlocal = {{ path = \"local\" }}\n\
         pinned = {{ git = \"https://example.invalid/p.git\", tag = \"v1\" }}\n\n\
         [native.dependencies]\ngun = \"~> 2.1\""
    ));
    let before = read(project.path(), "beamtalk.toml");
    for (name, says) in [
        ("nosuch", "not found in beamtalk.toml"),
        ("local", "path dependency"),
        ("pinned", "Edit its tag or rev"),
        ("gun", "native dependency"),
    ] {
        let (code, stdout, stderr) = deps(project.path(), &["upgrade", "linear", name]);
        assert_eq!(code, 1, "{name}: {stderr}");
        assert!(stdout.is_empty(), "{name}: {stdout}");
        let stderr = stderr.split_whitespace().collect::<Vec<_>>().join(" ");
        assert!(stderr.contains(says), "{name}: {stderr}");
    }
    assert_eq!(read(project.path(), "beamtalk.toml"), before);

    let (code, _, _) = deps(project.path(), &["upgrade", "--format", "xml"]);
    assert_eq!(code, 2, "a usage error");
}

#[test]
fn without_the_registry_the_cached_index_is_used_and_said_so() {
    let registry = registry();
    let project = registry.project(PINS);
    let (code, _, stderr) = deps(project.path(), &["outdated"]);
    assert_eq!(code, 0, "{stderr}");
    registry.go_offline();
    let (code, stdout, stderr) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(stderr.contains(STALE), "{stderr}");
    assert!(stdout.contains("0.3.6 -> 0.4.0"), "{stdout}");
}

#[test]
fn an_unreachable_package_repository_changes_nothing() {
    let registry = registry();
    let project = registry.project(PINS);
    let before = read(project.path(), "beamtalk.toml");
    let http = registry.index().with_file_name("http");
    std::fs::rename(&http, http.with_extension("gone")).unwrap();
    let (code, stdout, stderr) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 1, "{stdout}");
    assert!(stdout.is_empty(), "{stdout}");
    assert!(
        stderr.contains("Failed to read the releases in"),
        "{stderr}"
    );
    assert_eq!(read(project.path(), "beamtalk.toml"), before);
    assert!(!project.path().join("beamtalk.lock").exists());
}
