// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests of `[overrides]` (ADR 0171).

use crate::cli_common::registry::{Registry, commit};
use crate::cli_common::{file_url, git, manifest, write_files};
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

/// A copy of `http` in version `version`.
fn local_http(version: &str) -> TempDir {
    let dir = tempfile::tempdir().unwrap();
    let text = format!("[package]\nname = \"http\"\nversion = \"{version}\"\n");
    write_files(
        dir.path(),
        &[
            ("beamtalk.toml", &text),
            ("src/Http.bt", "Object subclass: Http\n"),
        ],
    );
    dir
}

#[test]
fn update_moves_an_overridden_branch() {
    let registry = registry();
    let copy = local_http("0.4.2");
    git(copy.path(), &["init", "--quiet", "-b", "work"]);
    commit(copy.path(), "first");
    let source = format!(
        "http = {{ git = \"{}\", branch = \"work\" }}",
        file_url(copy.path())
    );
    // The project names it as a path, or does not name it.
    let by_path = format!("http = {{ path = '{}' }}", copy.path().display());
    for (dependencies, args) in [
        (by_path.as_str(), &["update"][..]),
        (by_path.as_str(), &["update", "http"][..]),
        ("linear = \"0.1.6\"", &["update", "http"][..]),
    ] {
        let project = project(&registry, dependencies, &source);
        builds(project.path());
        std::fs::write(copy.path().join("more"), args.len().to_string()).unwrap();
        git(copy.path(), &["add", "."]);
        git(
            copy.path(),
            &["commit", "--quiet", "--allow-empty", "-m", "more"],
        );
        let head = git(copy.path(), &["rev-parse", "HEAD"]);
        let (code, stdout, stderr) = deps(project.path(), args);
        assert_eq!(code, 0, "{stdout}{stderr}");
        let lock = read(project.path(), "beamtalk.lock");
        assert!(lock.contains(&head), "{args:?}: {stdout}{lock}");
    }
}

#[test]
fn a_package_that_only_a_path_dependency_names_is_not_direct() {
    let registry = registry();
    let (http, utils) = (local_http("0.4.2"), tempfile::tempdir().unwrap());
    let path = format!("http = {{ path = '{}' }}", http.path().display());
    let text = manifest("utils", &format!("[dependencies]\n{path}\n"));
    write_files(utils.path(), &[("beamtalk.toml", &text)]);
    let dependency = format!("utils = {{ path = '{}' }}", utils.path().display());
    let project = project(&registry, &dependency, &path);
    let rows = json(project.path(), &["list", "--format", "json"]);
    assert_eq!(rows[1]["name"], "http", "{rows}");
    assert_eq!(rows[1]["direct"], false, "{rows}");
}

#[test]
fn a_local_copy_under_development_meets_its_release() {
    let registry = registry();
    for (version, met) in [("0.4.1-dev", true), ("0.4.0-dev", false)] {
        let copy = local_http(version);
        let path = format!("http = {{ path = '{}' }}", copy.path().display());
        let project = project(&registry, "linear = \"0.1.6\"", &path);
        let said = builds(project.path());
        assert_eq!(said.contains("needs 0.4.1"), !met, "{version}: {said}");
    }
}

#[test]
fn a_leftover_lock_entry_does_not_make_outdated_trust_the_lockfile() {
    let mut registry = registry();
    registry.publish_package("yaml", "0.1.0", "");
    registry.publish_package("yaml", "0.1.1", "");
    let project = registry.project("http = \"0.4.1\"\nyaml = \"0.1.1\"");
    builds(project.path());
    let copy = local_http("0.4.2");
    set_overrides(
        project.path(),
        &format!("http = {{ path = '{}' }}", copy.path().display()),
    );
    // Nobody names the locked version of yaml any more.
    let text = read(project.path(), "beamtalk.toml").replace("0.1.1", "0.1.0");
    std::fs::write(project.path().join("beamtalk.toml"), text).unwrap();
    let rows = json(project.path(), &["outdated", "--format", "json"]);
    assert_eq!(rows[1]["in_use"], "0.1.0", "{rows}");
}

/// The how-to in docs/beamtalk-packages.md, "When Two Packages Have a Class of the
/// Same Name" (BT-7398).
#[test]
fn a_copy_with_a_renamed_class_settles_a_clash() {
    let root = TempDir::new().unwrap();
    let package = |dir: &str, name: &str, file: &str, class: &str| {
        write_files(
            &root.path().join(dir),
            &[
                (
                    "beamtalk.toml",
                    &format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n"),
                ),
                (
                    file,
                    &format!("Value subclass: {class}\n\n  kind -> String => \"{name}\"\n"),
                ),
            ],
        );
    };
    package("json", "json", "src/parser.bt", "Parser");
    package("utils", "utils", "src/parser.bt", "Parser");
    package("json-renamed", "json", "src/json_parser.bt", "JsonParser");
    let app = root.path().join("app");
    write_files(
        &app,
        &[
            (
                "beamtalk.toml",
                "[package]\nname = \"app\"\nversion = \"0.1.0\"\n\n[dependencies]\n\
                 json = { path = \"../json\" }\nutils = { path = \"../utils\" }\n",
            ),
            (
                "src/app.bt",
                "Value subclass: App\n\n  class kinds -> List(String) => #(JsonParser new kind, Parser new kind)\n",
            ),
            (
                "test/app_test.bt",
                "TestCase subclass: AppTest\n\n  testKinds => self assert: App kinds equals: #(\"json\", \"utils\")\n",
            ),
        ],
    );

    let (code, _, stderr) = deps(&app, &["build"]);
    assert_ne!(code, 0, "{stderr}");
    assert!(
        stderr.contains("put the copy in its place under [overrides]"),
        "{stderr}"
    );

    set_overrides(&app, "json = { path = \"../json-renamed\" }");
    crate::cli_common::beamtalk()
        .current_dir(&app)
        .arg("test")
        .assert()
        .success()
        .stdout(predicates::str::contains("1 passed"));
}
