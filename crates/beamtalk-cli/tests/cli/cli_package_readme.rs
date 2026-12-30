// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests of the README that a build puts beside a compiled package,
//! and of `Package readme`, which reads it (BT-7474). A release and an escript
//! are in `cli_release` and `cli_escript`.

use crate::cli_common::registry::Registry;
use crate::cli_common::{beamtalk, manifest, write_files};
use crate::cli_deps_upgrade::read;

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};
use std::time::SystemTime;

const COPY: &str = "_build/dev/ebin/README.md";
const LIB_COPY: &str = "_build/deps/lib/ebin/README.md";

/// `app` with the path dependency `lib`, each with a README.
fn projects() -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("tempdir");
    write_files(
        dir.path(),
        &[
            ("lib/beamtalk.toml", &manifest("lib", "")),
            ("lib/src/Lib.bt", "Object subclass: Lib\n"),
            ("lib/README.md", "# Lib\n"),
            (
                "app/beamtalk.toml",
                &manifest("app", "[dependencies]\nlib = { path = \"../lib\" }\n"),
            ),
            ("app/src/Main.bt", "Object subclass: Main\n"),
            ("app/README.md", "# App\n"),
        ],
    );
    dir
}

fn run(project: &Path, args: &[&str]) -> String {
    let out = beamtalk()
        .current_dir(project)
        .args(args)
        .output()
        .expect("run beamtalk");
    let said = format!(
        "{}{}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    assert!(out.status.success(), "{args:?}: {said}");
    said
}

/// Every compiled module and `.app` file below `dir`, with the time it was written.
fn compiled(dir: &Path) -> BTreeMap<PathBuf, SystemTime> {
    let mut found = BTreeMap::new();
    let mut dirs = vec![dir.to_path_buf()];
    while let Some(dir) = dirs.pop() {
        for entry in std::fs::read_dir(&dir).expect("read_dir") {
            let path = entry.expect("entry").path();
            if path.is_dir() {
                dirs.push(path);
            } else if path.extension().is_some_and(|e| e == "beam" || e == "app") {
                let written = path.metadata().and_then(|m| m.modified()).expect("mtime");
                found.insert(path, written);
            }
        }
    }
    assert!(!found.is_empty());
    found
}

#[test]
fn a_changed_and_a_removed_readme_reach_the_next_build_without_compiling() {
    let dir = projects();
    let app = dir.path().join("app");
    run(&app, &["build"]);
    assert_eq!(read(&app, COPY), "# App\n");
    assert_eq!(read(&app, LIB_COPY), "# Lib\n");
    let before = compiled(&app.join("_build"));

    write_files(
        dir.path(),
        &[
            ("app/README.md", "# App 2\n"),
            ("lib/README.md", "# Lib 2\n"),
        ],
    );
    run(&app, &["build"]);
    assert_eq!(read(&app, COPY), "# App 2\n");
    assert_eq!(read(&app, LIB_COPY), "# Lib 2\n");
    assert_eq!(compiled(&app.join("_build")), before);

    // What a workspace runs for a sync.
    std::fs::remove_file(dir.path().join("lib/README.md")).expect("remove");
    run(&app, &["deps", "build"]);
    assert!(!app.join(LIB_COPY).exists());

    std::fs::remove_file(app.join("README.md")).expect("remove");
    run(&app, &["build"]);
    assert!(!app.join(COPY).exists());
    assert_eq!(compiled(&app.join("_build")), before);
}

/// The checkout of a fetched package is the directory that its `ebin/` is in.
#[test]
fn a_fetched_package_keeps_its_own_readme() {
    let mut registry = Registry::with_releases(&[]);
    let publish = |registry: &mut Registry, version: &str| {
        let files = [
            ("beamtalk.toml", manifest("http", "")),
            ("src/Http.bt", "Object subclass: Http\n".to_string()),
            ("README.md", format!("# Http {version}\n")),
        ];
        let files = files.each_ref().map(|(file, text)| (*file, text.as_str()));
        registry.publish_files("http", version, "", &files);
    };
    publish(&mut registry, "0.1.0");
    let project = registry.project("http = \"0.1.0\"");
    write_files(
        project.path(),
        &[("src/Main.bt", "Object subclass: Main\n")],
    );
    run(project.path(), &["build"]);
    run(project.path(), &["build"]);
    for file in [
        "_build/deps/http/README.md",
        "_build/deps/http/ebin/README.md",
    ] {
        assert_eq!(read(project.path(), file), "# Http 0.1.0\n", "{file}");
    }

    publish(&mut registry, "0.1.1");
    run(project.path(), &["deps", "upgrade"]);
    run(project.path(), &["build"]);
    assert_eq!(
        read(project.path(), "_build/deps/http/ebin/README.md"),
        "# Http 0.1.1\n"
    );
}

/// The text as `Package readme` answers it, of what the build copied: one that
/// is not UTF-8, one that is cut, and none.
#[test]
fn package_readme_answers_what_the_build_copied() {
    let dir = projects();
    let app = dir.path().join("app");
    // Longer than the limit of the build, too.
    std::fs::write(app.join("README.md"), vec![b'x'; 2 * 1024 * 1024]).expect("write");
    std::fs::write(dir.path().join("lib/README.md"), b"caf\xE9 # Lib\n").expect("write");
    write_files(
        dir.path(),
        &[
            ("bare/beamtalk.toml", &manifest("bare", "")),
            ("bare/src/Bare.bt", "Object subclass: Bare\n"),
            (
                "app/beamtalk.toml",
                &manifest(
                    "app",
                    "[dependencies]\nlib = { path = \"../lib\" }\nbare = { path = \"../bare\" }\n",
                ),
            ),
            // `beamtalk test` puts the packages on the code path without
            // loading them, which a workspace and a release do.
            (
                "app/test/ReadmeTest.bt",
                "TestCase subclass: ReadmeTest\n\n  \
                 readmeOf: name :: Symbol =>\n    \
                 (Erlang application) load: name\n    \
                 (Package named: name asString) readme\n\n  \
                 testReadmes =>\n    \
                 self assert: (self readmeOf: #lib) equals: \"caf\u{FFFD} # Lib\\n\"\n    \
                 self assert: (self readmeOf: #bare) equals: nil\n    \
                 app := self readmeOf: #app\n    \
                 self assert: (app startsWith: \"xxx\")\n    \
                 self assert: (app endsWith: \"[Cut here: the README is longer than 256 KB.]\\n\")\n    \
                 self assert: app size < 262300\n",
            ),
        ],
    );
    let said = run(&app, &["test"]);
    assert!(said.contains("1 passed"), "{said}");
}

/// A link to a file outside the package is left out, the build says so, and
/// goes on.
#[cfg(unix)]
#[test]
fn a_readme_that_links_out_of_its_package_is_not_copied() {
    use std::os::unix::fs::symlink;
    let dir = projects();
    let app = dir.path().join("app");
    write_files(dir.path(), &[("secret.md", "secret")]);
    for package in ["app", "lib"] {
        let readme = dir.path().join(package).join("README.md");
        std::fs::remove_file(&readme).expect("remove");
        symlink("../secret.md", &readme).expect("symlink");
    }
    let said = run(&app, &["build"]);
    let left_out = said
        .matches("is left out: it is a link to a place outside the package")
        .count();
    assert_eq!(left_out, 2, "{said}");
    assert!(!app.join(COPY).exists());
    assert!(!app.join(LIB_COPY).exists());
}

/// The links in a README count from the package's directory in its repository.
#[test]
fn a_package_below_the_top_of_its_repository_knows_its_directory() {
    let dir = projects();
    let git = |args: &[&str]| crate::cli_common::git(dir.path(), args);
    git(&["init", "--quiet"]);
    git(&["remote", "add", "origin", "git@example.test:me/mono.git"]);
    let repository = "repository = \"https://example.test/me/mono\"\n";
    let dependencies = "[dependencies]\nlib = { path = \"../lib\" }\n";
    write_files(
        dir.path(),
        &[
            ("lib/beamtalk.toml", &manifest("lib", repository)),
            (
                "app/beamtalk.toml",
                &manifest("app", &format!("{repository}{dependencies}")),
            ),
        ],
    );
    let app = dir.path().join("app");
    run(&app, &["build"]);
    for (file, directory) in [
        ("_build/dev/ebin/app.app", "app"),
        ("_build/deps/lib/ebin/lib.app", "lib"),
    ] {
        let entry = format!("repository_directory => <<\"{directory}\"/utf8>>");
        assert!(read(&app, file).contains(&entry), "{file}");
    }
}
