// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for what `beamtalk publish` warns about (ADR 0171), with
//! `--dry-run`.

use crate::cli_common::registry::{Registry, commit};
use crate::cli_common::{beamtalk, file_url, git, write_files};

use std::path::{Path, PathBuf};

const MOVED: &str = "http moved from 0.3.11 to 0.4.0, a new series, since 0.1.4";

/// `linear` 0.1.4 needs `http` 0.3.11. Returns its author's clone too.
fn linear() -> (Registry, PathBuf) {
    let mut registry = Registry::with_releases(&[]);
    registry.publish_package("linear", "0.1.3", "http = \"0.4.0\"");
    registry.publish_package("linear", "0.1.4", "http = \"0.3.11\"");
    let clone = registry.repository("linear");
    git(&clone, &["remote", "add", "origin", &file_url(&clone)]);
    git(&clone, &["config", "user.name", "test"]);
    git(&clone, &["config", "user.email", "test@example.com"]);
    (registry, clone)
}

/// The warnings for `version` of `linear`, with `rest` in its manifest.
fn warnings(registry: &Registry, clone: &Path, version: &str, rest: &str) -> String {
    let manifest = format!(
        "[package]\nname = \"linear\"\nversion = \"{version}\"\n{rest}\n\n[registry]\nurl = \"{}\"\n",
        file_url(&registry.index())
    );
    write_files(clone, &[("beamtalk.toml", &manifest)]);
    commit(clone, version);
    let out = beamtalk()
        .current_dir(clone)
        .args(["publish", "--dry-run"])
        .output()
        .expect("run beamtalk");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(out.status.success(), "{stderr}");
    stderr
}

const MIN: &str = "min-beamtalk = \"0.11.0\"\n";

#[test]
fn a_patch_that_moves_a_dependency_to_a_new_series_is_warned_about() {
    let (registry, clone) = linear();
    let publish = |version: &str, dependencies: &str| {
        let rest = format!("{MIN}\n[dependencies]\n{dependencies}");
        warnings(&registry, &clone, version, &rest)
    };
    let said = publish("0.1.5", "http = \"0.4.0\"");
    assert!(said.contains(MOVED), "{said}");
    // A patch of the dependency, a dependency that is new, or a new series of
    // the package itself.
    for (version, dependencies) in [
        ("0.1.6", "http = \"0.3.12\"\nyaml = \"0.3.0\""),
        ("0.2.0", "http = \"0.4.0\""),
    ] {
        let said = publish(version, dependencies);
        assert!(!said.contains("warning"), "{version}: {said}");
    }
    // Without the tag there is nothing to compare with.
    git(&clone, &["tag", "-d", "v0.1.4"]);
    let said = publish("0.1.7", "http = \"0.4.0\"");
    assert!(said.contains("`git fetch --tags` gets it"), "{said}");
    // The tag is there, but its manifest is of no use: the reason, no such advice.
    git(&clone, &["rm", "--quiet", "beamtalk.toml"]);
    commit(&clone, "no manifest");
    git(&clone, &["tag", "v0.1.4"]);
    let said = publish("0.1.8", "http = \"0.4.0\"");
    assert!(
        said.contains("could not read beamtalk.toml of 0.1.4") && said.contains("fatal: "),
        "{said}"
    );
    assert!(!said.contains("fetch --tags"), "{said}");
}

#[test]
fn a_missing_min_beamtalk_is_warned_about() {
    let (registry, clone) = linear();
    let said = warnings(&registry, &clone, "0.1.5", "");
    assert!(said.contains("has no min-beamtalk"), "{said}");
    let said = warnings(&registry, &clone, "0.1.6", MIN);
    assert!(!said.contains("min-beamtalk"), "{said}");
}

/// BT-7249: what `beamtalk new` makes can be published as it is.
#[test]
fn a_new_package_has_no_warnings() {
    let (registry, _) = linear();
    for args in [vec!["new", "fresh_lib"], vec!["new", "fresh_app", "--app"]] {
        let dir = tempfile::tempdir().expect("temp dir");
        beamtalk()
            .current_dir(dir.path())
            .args(&args)
            .assert()
            .success();
        let project = dir.path().join(args[1]);
        let manifest = std::fs::read_to_string(project.join("beamtalk.toml")).expect("manifest");
        // A development build writes the release it counts as.
        let min = concat!("\nmin-beamtalk = \"", env!("CARGO_PKG_VERSION"), "\"\n");
        assert!(manifest.contains(min), "{manifest}");
        git(&project, &["init", "--quiet"]);
        git(&project, &["config", "user.name", "test"]);
        git(&project, &["config", "user.email", "test@example.com"]);
        git(&project, &["remote", "add", "origin", &file_url(&project)]);
        commit(&project, "new");
        beamtalk()
            .current_dir(&project)
            .env("BEAMTALK_REGISTRY", file_url(&registry.index()))
            .args(["publish", "--dry-run"])
            .assert()
            .success()
            .stderr("");
    }
}

/// BT-7367: the address that people see should be the one that is fetched.
#[test]
fn a_repository_that_the_release_does_not_come_from_is_warned_about() {
    let (registry, clone) = linear();
    let rest = format!("{MIN}repository = \"https://github.com/me/linear\"\n");
    let said = warnings(&registry, &clone, "0.1.5", &rest);
    let expected = format!(
        "repository in beamtalk.toml is https://github.com/me/linear, but this release comes \
         from {}",
        file_url(&clone)
    );
    assert!(said.contains(&expected), "{said}");
}

#[test]
fn the_overrides_of_the_package_are_mentioned() {
    let (registry, clone) = linear();
    let rest =
        format!("{MIN}\n[dependencies]\nhttp = \"0.3.11\"\n\n[overrides]\nhttp = \"0.3.12\"");
    let said = warnings(&registry, &clone, "0.1.5", &rest);
    assert!(said.contains("do not get its entries for: http."), "{said}");
}

/// BT-7384: the tag is there and the registry doesn't have the version.
#[test]
fn resume_shows_the_entry_of_a_release_that_is_already_tagged() {
    let (registry, clone) = linear();
    warnings(&registry, &clone, "0.1.5", MIN);
    git(&clone, &["tag", "v0.1.5"]);
    let publish = |args: &[&str]| {
        let mut command = beamtalk();
        command.current_dir(&clone).arg("publish").args(args);
        command.output().expect("run beamtalk")
    };
    let out = publish(&[]);
    let said = String::from_utf8_lossy(&out.stderr);
    assert!(!out.status.success(), "{said}");
    assert!(said.contains("beamtalk publish --resume"), "{said}");
    assert!(!said.contains("partial failure"), "{said}");
    let out = publish(&["--resume", "--dry-run"]);
    let shown = String::from_utf8_lossy(&out.stdout);
    assert!(out.status.success(), "{out:?}");
    assert!(shown.contains("no tag would be made"), "{shown}");
    assert!(shown.contains("version = \"0.1.5\""), "{shown}");
}
