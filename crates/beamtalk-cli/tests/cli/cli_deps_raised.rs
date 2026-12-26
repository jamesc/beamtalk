// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for what the user sees when a package needs a higher
//! version than `beamtalk.toml` or another package names (ADR 0171). Which
//! version that is, is tested in `deps/choice_tests.rs`.

use crate::cli_common::registry::Registry;
use crate::cli_deps_upgrade::{deps, read};

use serde_json::Value;

/// `linear` needs newer patches of `http` and `catalina` than `web` does.
fn registry() -> Registry {
    let mut registry = Registry::with_releases(&[]);
    for (name, version) in [
        ("catalina", "0.2.11"),
        ("catalina", "0.2.12"),
        ("http", "0.4.0"),
        ("http", "0.4.1"),
    ] {
        registry.publish_package(name, version, "");
    }
    registry.publish_package("linear", "0.1.6", "catalina = \"0.2.12\"\nhttp = \"0.4.1\"");
    registry.publish_package("web", "0.1.0", "catalina = \"0.2.11\"");
    registry
}

const RAISED_HTTP: &str = "http 0.4.0 -> 0.4.1 (linear 0.1.6 needs 0.4.1)";

#[test]
fn a_build_says_once_what_it_raised() {
    let registry = registry();
    let project = registry.project("http = \"0.4.0\"\nlinear = \"0.1.6\"\nweb = \"0.1.0\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");
    // At the end, where a workspace that cuts the output still finds it.
    let last = stderr.trim_end().lines().next_back().unwrap_or_default();
    assert_eq!(last.trim_start(), RAISED_HTTP, "{stderr}");

    // The lockfile has it now, whether anything is built again or not.
    let locked = read(project.path(), "beamtalk.lock");
    for rebuild in [false, true] {
        if rebuild {
            std::fs::remove_dir_all(project.path().join("_build")).unwrap();
        }
        let (code, _, stderr) = deps(project.path(), &["build"]);
        assert_eq!(code, 0, "{stderr}");
        assert!(!stderr.contains("0.4.1"), "{stderr}");
        assert_eq!(read(project.path(), "beamtalk.lock"), locked);
    }
}

#[test]
fn list_shows_what_was_raised_and_by_whom() {
    let registry = registry();
    let project = registry.project("http = \"0.4.0\"\nlinear = \"0.1.6\"\nweb = \"0.1.0\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");

    let (code, stdout, stderr) = deps(project.path(), &["list"]);
    assert_eq!(code, 0, "{stderr}");
    let line = |name: &str| {
        stdout
            .lines()
            .find(|line| line.trim_start().starts_with(name))
            .unwrap_or_else(|| panic!("no {name} in {stdout}"))
    };
    assert!(line("http").contains("  0.4.1   "), "{stdout}");
    assert!(
        line("http").ends_with("(beamtalk.toml says 0.4.0; raised by linear 0.1.6)"),
        "{stdout}"
    );
    // The project does not name this one.
    assert!(
        line("catalina").ends_with("(web 0.1.0 says 0.2.11; raised by linear 0.1.6)"),
        "{stdout}"
    );
    assert!(!line("web").contains("raised"), "{stdout}");

    let (_, stdout, _) = deps(project.path(), &["list", "--format", "json"]);
    let json: Value = serde_json::from_str(&stdout).unwrap();
    let shown: Vec<_> = json
        .as_array()
        .unwrap()
        .iter()
        .map(|row| {
            let text = |key: &str| row[key].as_str().unwrap_or("-").to_string();
            format!(
                "{} {} {} {} {}",
                text("name"),
                text("version"),
                text("requested_version"),
                text("raised_by"),
                row["direct"]
            )
        })
        .collect();
    assert_eq!(
        shown,
        [
            "http 0.4.1 0.4.0 linear true",
            "linear 0.1.6 0.1.6 - true",
            "web 0.1.0 0.1.0 - true",
            "catalina 0.2.12 0.2.11 linear false",
        ]
    );
}

#[test]
fn list_marks_a_line_that_changes_nothing() {
    let registry = registry();
    let project = registry.project("http = \"0.4.1\"\nlinear = \"0.1.6\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");
    let (_, stdout, _) = deps(project.path(), &["list"]);
    let http = stdout.lines().next().unwrap();
    assert!(http.ends_with("(also needed by linear 0.1.6)"), "{stdout}");
    let (_, stdout, _) = deps(project.path(), &["list", "--format", "json"]);
    let json: Value = serde_json::from_str(&stdout).unwrap();
    assert_eq!(json[0]["also_needed_by"], "linear", "{json}");
    assert!(json[0]["raised_by"].is_null(), "{json}");
    assert!(json[1]["also_needed_by"].is_null(), "{json}");
}

#[test]
fn outdated_compares_with_the_version_in_use() {
    let mut registry = registry();
    let project = registry.project("http = \"0.4.0\"\nlinear = \"0.1.6\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");
    let (code, stdout, stderr) = deps(project.path(), &["outdated", "--check"]);
    assert_eq!(code, 0, "{stdout}{stderr}");
    assert!(
        stdout.contains("0.4.1  (up to date; beamtalk.toml says 0.4.0)"),
        "{stdout}"
    );

    registry.publish_package("http", "0.4.2", "");
    let (code, stdout, stderr) = deps(project.path(), &["outdated", "--check"]);
    assert_eq!(code, 3, "{stdout}{stderr}");
    assert!(stdout.contains("0.4.1 -> 0.4.2  (outdated)"), "{stdout}");
    let (_, stdout, _) = deps(project.path(), &["outdated", "--format", "json"]);
    let json: Value = serde_json::from_str(&stdout).unwrap();
    assert_eq!(json[0]["pinned"], "0.4.0", "{json}");
    assert_eq!(json[0]["in_use"], "0.4.1", "{json}");
}

#[test]
fn outdated_does_not_offer_the_version_in_use() {
    let mut registry = registry();
    let project = registry.project("http = \"0.4.0\"\nlinear = \"0.1.6\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");
    // `linear` holds it at 0.4.1, which it has.
    registry.publish_package("http", "0.5.0", "");
    let (_, stdout, _) = deps(project.path(), &["outdated"]);
    assert!(stdout.contains("0.5.0 can't be taken yet"), "{stdout}");
    let (_, stdout, _) = deps(project.path(), &["outdated", "--format", "json"]);
    let json: Value = serde_json::from_str(&stdout).unwrap();
    assert!(json[0]["available"].is_null(), "{json}");
}

#[test]
fn outdated_does_not_count_a_locked_version_that_nobody_names() {
    let registry = registry();
    let project = registry.project("http = \"0.4.1\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");
    let manifest = read(project.path(), "beamtalk.toml").replace("0.4.1", "0.4.0");
    std::fs::write(project.path().join("beamtalk.toml"), manifest).unwrap();
    let (code, stdout, stderr) = deps(project.path(), &["outdated", "--check"]);
    assert_eq!(code, 3, "{stdout}{stderr}");
    assert!(stdout.contains("0.4.0 -> 0.4.1  (outdated)"), "{stdout}");
}

#[test]
fn outdated_trusts_a_lockfile_newer_than_the_checkouts() {
    let mut registry = registry();
    registry.publish_package("linear", "0.1.7", "http = \"0.4.0\"");
    let old = registry.project("http = \"0.4.0\"\nlinear = \"0.1.7\"");
    let new = registry.project("http = \"0.4.0\"\nlinear = \"0.1.6\"");
    for project in [&old, &new] {
        let (code, _, stderr) = deps(project.path(), &["build"]);
        assert_eq!(code, 0, "{stderr}");
    }
    // As a `git pull` does.
    for file in ["beamtalk.toml", "beamtalk.lock"] {
        std::fs::copy(new.path().join(file), old.path().join(file)).unwrap();
    }
    let (_, stdout, stderr) = deps(old.path(), &["outdated"]);
    assert!(
        stdout.contains("http    0.4.1  (up to date"),
        "{stdout}{stderr}"
    );
}

#[test]
fn add_and_update_say_what_they_raised() {
    let registry = registry();
    let project = registry.project("web = \"0.1.0\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 0, "{stderr}");

    // A package that the project does not name.
    let (code, stdout, stderr) = deps(project.path(), &["add", "linear"]);
    assert_eq!(code, 0, "{stderr}");
    let raised = "catalina 0.2.11 -> 0.2.12 (linear 0.1.6 needs 0.2.12)";
    assert!(stdout.contains(raised), "{stdout}");

    // The version that was asked for, when another package needs a higher one.
    let (code, stdout, stderr) = deps(project.path(), &["add", "http", "--version", "0.4.0"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(stdout.contains(RAISED_HTTP), "{stdout}");
    let lock = read(project.path(), "beamtalk.lock");
    assert!(
        lock.contains("tag:v0.4.1") && !lock.contains("tag:v0.4.0"),
        "{lock}"
    );

    std::fs::remove_file(project.path().join("beamtalk.lock")).unwrap();
    let (code, stdout, stderr) = deps(project.path(), &["update"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(stdout.contains(RAISED_HTTP), "{stdout}");
}
