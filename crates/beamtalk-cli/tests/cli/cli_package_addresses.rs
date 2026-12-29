// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests of `[package] repository` and `documentation` (BT-7367).

use crate::cli_common::registry::{Registry, commit};
use crate::cli_common::{beamtalk, file_url, manifest, write_files};
use crate::cli_deps_upgrade::{deps, read};

const ELSEWHERE: &str = "https://elsewhere.invalid/http";

/// Publish `version` of `http`, whose manifest and index entry say that its
/// source is at `repository`.
fn publish(registry: &mut Registry, version: &str, repository: &str) {
    let package = manifest(
        "http",
        &format!("description = \"Köln\"\nlicenses = [\"MIT\"]\nrepository = \"{repository}\"\n"),
    );
    registry.publish_files(
        "http",
        version,
        "",
        &[
            ("beamtalk.toml", &package),
            ("src/Http.bt", "Object subclass: Http\n"),
        ],
    );
    let entry = read(&registry.index(), "packages/http.toml");
    let entry = format!("{entry}repository = \"{repository}\"\n");
    write_files(&registry.index(), &[("packages/http.toml", &entry)]);
    commit(&registry.index(), "repository");
}

/// The address is for people: neither the one in the package's manifest nor
/// the one in the index has a say in what is fetched, and code can read it.
#[test]
fn a_changed_repository_fetches_nothing_else() {
    let mut registry = Registry::with_releases(&[]);
    publish(&mut registry, "0.1.0", "https://example.test/http");
    let project = registry.project("http = \"0.1.0\"");
    let from = file_url(&registry.repository("http"));

    let build = || {
        let (code, _, stderr) = deps(project.path(), &["build"]);
        assert_eq!(code, 0, "{stderr}");
        let lock = read(project.path(), "beamtalk.lock");
        assert!(lock.contains(&from), "{lock}");
        assert!(!lock.contains("elsewhere.invalid"), "{lock}");
        lock
    };
    assert!(build().contains("tag:v0.1.0"));

    publish(&mut registry, "0.1.1", ELSEWHERE);
    let (code, _, stderr) = deps(project.path(), &["upgrade"]);
    assert_eq!(code, 0, "{stderr}");
    assert!(build().contains("tag:v0.1.1"));

    // `beamtalk test` puts a dependency on the code path without loading its
    // application, which a workspace and a release do.
    let test = format!(
        "TestCase subclass: AddressTest\n\n  \
         testDependency =>\n    \
         (Erlang application) load: #http\n    \
         http := Package named: \"http\"\n    \
         self assert: http repository equals: \"{ELSEWHERE}\"\n    \
         self assert: http description equals: \"Köln\"\n    \
         self assert: http licenses equals: #(\"MIT\")\n    \
         self assert: http documentation equals: nil\n"
    );
    write_files(
        project.path(),
        &[
            ("src/Main.bt", "Object subclass: Main\n"),
            ("test/AddressTest.bt", &test),
        ],
    );
    let out = beamtalk()
        .current_dir(project.path())
        .arg("test")
        .output()
        .expect("run beamtalk");
    let said = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(out.status.success(), "{said}");
    assert!(said.contains("1 passed"), "{said}");
}
