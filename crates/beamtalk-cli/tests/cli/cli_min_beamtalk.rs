// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for the `min-beamtalk` check (BT-6837): a project or a
//! dependency that needs a newer Beamtalk is refused with one message, from
//! every source and with or without the network. Packages are `file://` git
//! repositories and a local registry index, so nothing touches the network.

use crate::cli_common;

use std::path::{Path, PathBuf};

/// Newer than any Beamtalk these tests run on.
const TOO_NEW: &str = "999.0.0";
const ALLOW: &str = "BEAMTALK_ALLOW_OLDER_TOOLCHAIN";

/// The release (`major.minor.patch`) of the `beamtalk` under test, a
/// development build.
fn running_release() -> String {
    include_str!("../../../../VERSION").trim().to_string()
}

/// Write package `name` 1.0.0 with one class into `dir`.
fn write_package(dir: &Path, name: &str, min: Option<&str>, rest: &str) {
    std::fs::create_dir_all(dir.join("test")).unwrap();
    std::fs::create_dir_all(dir.join("src")).unwrap();
    let min = min.map_or_else(String::new, |m| format!("min-beamtalk = \"{m}\"\n"));
    std::fs::write(
        dir.join("beamtalk.toml"),
        format!("[package]\nname = \"{name}\"\nversion = \"1.0.0\"\n{min}{rest}"),
    )
    .unwrap();
    let class = format!("{}{}Thing", name[..1].to_uppercase(), &name[1..]);
    std::fs::write(
        dir.join(format!("src/{class}.bt")),
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n\
             /// A thing.\nValue subclass: {class}\n  answer -> Integer => 42\n"
        ),
    )
    .unwrap();
    // Without a test to run, `beamtalk test` stops before it resolves anything.
    std::fs::write(
        dir.join(format!("test/{class}Test.bt")),
        format!(
            "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n\
             /// Tests {class}.\nTestCase subclass: {class}Test\n  \
             testAnswer => self assert: {class} new answer equals: 42\n"
        ),
    )
    .unwrap();
}

/// A directory with the app in `app/`, packages next to it, and a registry
/// index in `index/`.
struct World {
    temp: tempfile::TempDir,
}

impl World {
    fn new() -> Self {
        let temp = tempfile::tempdir().unwrap();
        std::fs::create_dir_all(temp.path().join("index/packages")).unwrap();
        Self { temp }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.temp.path().join(name)
    }

    fn app(&self, min: Option<&str>, deps: &str) {
        let index = self.path("index");
        write_package(
            &self.path("app"),
            "app",
            min,
            &format!(
                "\n[dependencies]\n{deps}\n[registry]\nurl = '{}'\n",
                index.display()
            ),
        );
    }

    /// Package `name` as a git repository tagged `v1.0.0`; returns its URL.
    fn git_package(&self, name: &str, min: Option<&str>, rest: &str) -> String {
        let dir = self.path(name);
        write_package(&dir, name, min, rest);
        cli_common::git(&dir, &["init", "-q"]);
        cli_common::git(&dir, &["add", "."]);
        cli_common::git(
            &dir,
            &[
                "-c",
                "user.name=t",
                "-c",
                "user.email=t@example.com",
                "-c",
                "commit.gpgsign=false",
                "commit",
                "-qm",
                "v1",
            ],
        );
        cli_common::git(&dir, &["-c", "tag.gpgsign=false", "tag", "v1.0.0"]);
        let path = dir.display().to_string().replace('\\', "/");
        format!("file:///{}", path.trim_start_matches('/'))
    }

    /// [`Self::git_package`], published to the index after an older 0.9.0.
    fn registry_package(&self, name: &str, min: &str) {
        let url = self.git_package(name, Some(min), "");
        std::fs::write(
            self.path(&format!("index/packages/{name}.toml")),
            format!(
                "name = \"{name}\"\n\n[[versions]]\nversion = \"0.9.0\"\ngit = \"{url}\"\n\
                 min-beamtalk = \"0.1.0\"\n\n[[versions]]\nversion = \"1.0.0\"\n\
                 git = \"{url}\"\nmin-beamtalk = \"{min}\"\n"
            ),
        )
        .unwrap();
    }

    /// Run `beamtalk args` in the app: whether it passed, stdout and stderr.
    fn run(&self, args: &[&str], allow: bool) -> (bool, String, String) {
        let mut cmd = cli_common::beamtalk();
        cmd.current_dir(self.path("app")).args(args);
        if allow {
            cmd.env(ALLOW, "1");
        } else {
            cmd.env_remove(ALLOW);
        }
        let out = cmd.output().expect("run beamtalk");
        (
            out.status.success(),
            unwrapped(&out.stdout),
            unwrapped(&out.stderr),
        )
    }
}

/// `text` with every run of white space, and the bars the error report wraps
/// lines with, as one space.
fn unwrapped(text: &[u8]) -> String {
    String::from_utf8_lossy(text)
        .replace('│', " ")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

fn assert_refused(world: &World, args: &[&str], expected: &[&str]) {
    let (ok, _, stderr) = world.run(args, false);
    assert!(!ok, "{args:?} passed: {stderr}");
    for text in expected {
        assert!(stderr.contains(text), "{args:?} misses {text:?}: {stderr}");
    }
}

#[test]
fn one_error_names_every_package_from_every_source() {
    let world = World::new();
    world.registry_package("registered", TOO_NEW);
    let deep = world.git_package("deep", Some(TOO_NEW), "");
    write_package(
        &world.path("local"),
        "local",
        None,
        &format!("\n[dependencies]\ndeep = {{ git = \"{deep}\", tag = \"v1.0.0\" }}\n"),
    );
    world.app(
        Some(TOO_NEW),
        "local = { path = \"../local\" }\nregistered = \"1.0.0\"\n",
    );

    for command in [
        &["build"][..],
        &["test"],
        &["run", "AppThing", "answer"],
        &["deps", "update"],
    ] {
        assert_refused(
            &world,
            command,
            &[
                "This project needs a newer Beamtalk than the one running (",
                "app 1.0.0 (this project) needs Beamtalk 999.0.0 or newer",
                "deep 1.0.0 (required by local) needs Beamtalk 999.0.0 or newer",
                "registered 1.0.0 (required by app) needs Beamtalk 999.0.0 or newer",
                "the newest version that supports Beamtalk",
                "is 0.9.0",
                "set BEAMTALK_ALLOW_OLDER_TOOLCHAIN=1",
            ],
        );
    }
    assert!(!world.path("app/beamtalk.lock").exists(), "nothing locked");
}

#[test]
fn a_path_dependency_and_a_project_without_dependencies_are_checked() {
    let world = World::new();
    write_package(&world.path("local"), "local", Some(TOO_NEW), "");
    world.app(None, "local = { path = \"../local\" }\n");
    assert_refused(&world, &["build"], &["local 1.0.0 (required by app) needs"]);

    let alone = World::new();
    alone.app(Some(TOO_NEW), "");
    assert_refused(&alone, &["build"], &["app 1.0.0 (this project) needs"]);
}

#[test]
fn a_development_build_supports_its_own_release() {
    let world = World::new();
    let min = running_release();
    let fetched = world.git_package("fetched", Some(&min), "");
    world.app(
        Some(&min),
        &format!("fetched = {{ git = \"{fetched}\", tag = \"v1.0.0\" }}\n"),
    );
    let (ok, _, stderr) = world.run(&["build"], false);
    assert!(ok, "{stderr}");
    assert!(!stderr.contains("newer Beamtalk"), "{stderr}");
}

#[test]
fn an_offline_build_is_checked_and_the_escape_only_warns() {
    let world = World::new();
    world.registry_package("registered", TOO_NEW);
    world.app(None, "registered = \"1.0.0\"\n");

    // The escape: one warning with the same text, and the build passes.
    let (ok, _, stderr) = world.run(&["build"], true);
    assert!(ok, "{stderr}");
    let warning = "warning: This project needs a newer Beamtalk";
    assert_eq!(stderr.matches(warning).count(), 1, "{stderr}");
    assert!(stderr.contains("registered 1.0.0 (required by app)"));

    // Offline from here: the checkout and the lock are all there is.
    std::fs::remove_dir_all(world.path("registered")).unwrap();
    std::fs::remove_dir_all(world.path("index")).unwrap();
    let expected = ["registered 1.0.0 (required by app) needs Beamtalk 999.0.0 or newer"];
    assert_refused(&world, &["build"], &expected);
    // Also when the dependency has to be compiled again from its checkout.
    std::fs::remove_dir_all(world.path("app/_build/deps/registered/ebin")).unwrap();
    assert_refused(&world, &["build"], &expected);
    let (ok, _, stderr) = world.run(&["build"], true);
    assert!(ok, "{stderr}");
}

#[test]
fn deps_add_refuses_and_leaves_the_project_as_it_was() {
    let world = World::new();
    world.registry_package("registered", TOO_NEW);
    world.app(None, "");
    let manifest = world.path("app/beamtalk.toml");
    let before = std::fs::read_to_string(&manifest).unwrap();

    assert_refused(
        &world,
        &["deps", "add", "registered"],
        &["registered 1.0.0 (required by app) needs Beamtalk 999.0.0 or newer"],
    );
    assert_eq!(std::fs::read_to_string(&manifest).unwrap(), before);
    assert!(!world.path("app/beamtalk.lock").exists());

    let (ok, _, stderr) = world.run(&["deps", "add", "registered"], true);
    assert!(ok, "{stderr}");
}

#[test]
fn a_manifest_only_a_newer_beamtalk_can_read_names_the_version() {
    let world = World::new();
    write_package(
        &world.path("local"),
        "local",
        Some(TOO_NEW),
        "\n[dependencies]\nx = { oci = \"registry.example/x\" }\n",
    );
    world.app(None, "local = { path = \"../local\" }\n");
    assert_refused(
        &world,
        &["build"],
        &["local 1.0.0 (required by app) needs", "oci"],
    );

    let own = World::new();
    write_package(&own.path("app"), "app", Some(TOO_NEW), "later-key = true\n");
    for command in [&["build"][..], &["test"], &["run", "."]] {
        assert_refused(
            &own,
            command,
            &["app 1.0.0 (this project) needs", "later-key"],
        );
    }
}

#[test]
fn doctor_gives_the_same_message() {
    let world = World::new();
    write_package(&world.path("local"), "local", Some(TOO_NEW), "");
    world.app(None, "local = { path = \"../local\" }\n");

    let (ok, stdout, _) = world.run(&["doctor"], false);
    assert!(!ok, "{stdout}");
    assert!(
        stdout.contains("local 1.0.0 (required by app) needs Beamtalk 999.0.0 or newer"),
        "{stdout}"
    );
    let (ok, stdout, stderr) = world.run(&["doctor"], true);
    assert!(ok, "{stdout}{stderr}");
    assert!(stdout.contains("local 1.0.0 (required by app)"), "{stdout}");
}
