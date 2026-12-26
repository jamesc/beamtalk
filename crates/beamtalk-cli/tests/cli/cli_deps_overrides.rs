// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests of `[overrides]` (ADR 0171).

use crate::cli_common::registry::Registry;
use crate::cli_common::{manifest, write_files};
use crate::cli_deps_upgrade::{deps, read};

use serde_json::Value;
use std::path::Path;
use tempfile::TempDir;

/// `linear` and `web` need `http`, of different series.
fn registry() -> Registry {
    let mut registry = Registry::with_releases(&[]);
    for version in ["0.3.11", "0.4.0", "0.4.1"] {
        registry.publish_package("http", version, "");
    }
    registry.publish_package("linear", "0.1.6", "http = \"0.4.1\"");
    registry.publish_package("web", "0.1.0", "http = \"0.3.11\"");
    registry
}

fn set_overrides(project: &Path, overrides: &str) {
    let text = read(project, "beamtalk.toml");
    let text = text.split("\n[overrides]").next().unwrap();
    std::fs::write(
        project.join("beamtalk.toml"),
        format!("{text}\n[overrides]\n{overrides}\n"),
    )
    .unwrap();
}

fn project(registry: &Registry, dependencies: &str, overrides: &str) -> TempDir {
    let project = registry.project(dependencies);
    set_overrides(project.path(), overrides);
    project
}

fn builds(project: &Path) -> String {
    let (code, _, stderr) = deps(project, &["build"]);
    assert_eq!(code, 0, "{stderr}");
    stderr
}

fn json(project: &Path, args: &[&str]) -> Value {
    let (_, stdout, stderr) = deps(project, args);
    serde_json::from_str(&stdout).unwrap_or_else(|e| panic!("{e}: {stdout}{stderr}"))
}

#[test]
fn an_override_gets_past_a_version_and_a_series() {
    let registry = registry();
    let project = project(&registry, "linear = \"0.1.6\"", "http = \"0.4.0\"");
    let said = builds(project.path());
    assert!(
        said.contains("http 0.4.0 (override; linear 0.1.6 needs 0.4.1)"),
        "{said}"
    );
    assert!(read(project.path(), "beamtalk.lock").contains("tag:v0.4.0"));
    // Not again when nothing is resolved.
    assert!(!builds(project.path()).contains("override"));

    set_overrides(project.path(), "http = \"0.3.11\"");
    let said = builds(project.path());
    assert!(
        said.contains("http 0.3.11 (override; linear 0.1.6 needs 0.4.1)"),
        "{said}"
    );
    assert!(read(project.path(), "beamtalk.lock").contains("tag:v0.3.11"));

    // Without it, the graph decides again.
    set_overrides(project.path(), "");
    builds(project.path());
    assert!(read(project.path(), "beamtalk.lock").contains("tag:v0.4.1"));
}

#[test]
fn the_series_error_names_the_way_out() {
    let registry = registry();
    let project = registry.project("linear = \"0.1.6\"\nweb = \"0.1.0\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 1, "{stderr}");
    assert!(stderr.contains("[overrides]"), "{stderr}");
    set_overrides(project.path(), "http = \"0.4.1\"");
    let said = builds(project.path());
    assert!(
        said.contains("http 0.4.1 (override; web 0.1.0 needs 0.3.11)"),
        "{said}"
    );
}

#[test]
fn a_path_starts_at_the_project_whoever_depends_on_the_package() {
    let registry = registry();
    let dir = tempfile::tempdir().unwrap();
    let app = dir.path().join("app");
    let dependencies = "linear = \"0.1.6\"\nweb = \"0.1.0\"";
    std::fs::rename(registry.project(dependencies).keep(), &app).unwrap();
    set_overrides(&app, "http = { path = \"../http\" }");
    let copy = dir.path().join("http");
    std::fs::create_dir_all(copy.join("src")).unwrap();
    write_files(
        &copy,
        &[
            ("beamtalk.toml", &manifest("http", "")),
            ("src/Http.bt", "Object subclass: Http\n"),
        ],
    );
    let said = builds(&app);
    assert!(!said.contains("tag:"), "{said}");
    let lock = read(&app, "beamtalk.lock");
    assert!(!lock.contains("\"http\""), "{lock}");

    // A change in the copy counts, also for those who depend on it.
    std::fs::write(copy.join("src/Extra.bt"), "Object subclass: Extra\n").unwrap();
    builds(&app);
    let built: Vec<_> = std::fs::read_dir(app.join("_build/deps/http/ebin"))
        .unwrap()
        .map(|file| file.unwrap().file_name().into_string().unwrap())
        .collect();
    assert!(built.iter().any(|name| name.contains("extra")), "{built:?}");
}

#[test]
fn an_unused_override_is_an_error() {
    let registry = registry();
    let project = project(&registry, "linear = \"0.1.6\"", "htttp = \"0.4.0\"");
    for _ in 0..2 {
        let (code, _, stderr) = deps(project.path(), &["build"]);
        assert_eq!(code, 1, "{stderr}");
        assert!(
            stderr.contains("[overrides] in beamtalk.toml has 'htttp'"),
            "{stderr}"
        );
    }
    // Also when it is added to a project that is built.
    set_overrides(project.path(), "");
    builds(project.path());
    set_overrides(project.path(), "htttp = \"0.4.0\"");
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 1, "{stderr}");
}

#[test]
fn min_beamtalk_of_an_override_is_checked() {
    let registry = registry();
    let project = registry.project("linear = \"0.1.6\"");
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir_all(dir.path().join("src")).unwrap();
    let text =
        manifest("http", "").replace("[package]\n", "[package]\nmin-beamtalk = \"99.0.0\"\n");
    write_files(
        dir.path(),
        &[
            ("beamtalk.toml", &text),
            ("src/Http.bt", "Object subclass: Http\n"),
        ],
    );
    set_overrides(
        project.path(),
        &format!("http = {{ path = '{}' }}", dir.path().display()),
    );
    let (code, _, stderr) = deps(project.path(), &["build"]);
    assert_eq!(code, 1, "{stderr}");
    assert!(stderr.contains("needs Beamtalk 99.0.0"), "{stderr}");
    assert!(stderr.contains("(required by app)"), "{stderr}");
}

#[test]
fn the_overrides_of_a_dependency_have_no_effect() {
    let mut registry = registry();
    registry.publish_package(
        "bossy",
        "0.1.0",
        "http = \"0.4.1\"\n\n[overrides]\nhttp = \"0.4.0\"\nnothing = 7",
    );
    let project = registry.project("bossy = \"0.1.0\"");
    let said = builds(project.path());
    assert!(!said.contains("overrides"), "{said}");
    assert!(read(project.path(), "beamtalk.lock").contains("tag:v0.4.1"));
}

#[test]
fn the_listings_mark_an_overridden_package() {
    let registry = registry();
    let project = project(
        &registry,
        "http = \"0.4.1\"\nlinear = \"0.1.6\"",
        "http = \"0.4.0\"",
    );
    builds(project.path());
    let (_, stdout, _) = deps(project.path(), &["list"]);
    let http = stdout.lines().next().unwrap();
    assert!(
        http.ends_with("(override; linear 0.1.6 needs 0.4.1)"),
        "{stdout}"
    );
    let rows = json(project.path(), &["list", "--format", "json"]);
    assert_eq!(rows[0]["overridden"], true, "{rows}");
    assert_eq!(rows[0]["version"], "0.4.0", "{rows}");
    assert_eq!(rows[1]["overridden"], false, "{rows}");

    let (code, stdout, stderr) = deps(project.path(), &["outdated", "--check"]);
    assert_eq!(code, 0, "{stdout}{stderr}");
    assert!(
        stdout.contains("http    not checked (override)"),
        "{stdout}"
    );
    let rows = json(project.path(), &["outdated", "--format", "json"]);
    assert_eq!(rows[0]["overridden"], true, "{rows}");

    // `deps upgrade` leaves its line alone, and takes the override into account.
    let before = read(project.path(), "beamtalk.toml");
    let (code, stdout, stderr) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 0, "{stdout}{stderr}");
    assert!(stdout.contains("not touched (override)"), "{stdout}");
    assert_eq!(read(project.path(), "beamtalk.toml"), before);
    let (code, _, stderr) = deps(project.path(), &["upgrade", "http"]);
    assert_eq!(code, 1, "{stderr}");
    assert!(stderr.contains("[overrides]"), "{stderr}");
}
