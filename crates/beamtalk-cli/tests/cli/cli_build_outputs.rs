// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What a package's author may not put into `_build/` (BT-7501): the `.app`
//! file of another application, and a link in the place of a directory that a
//! build writes to.

use crate::cli_common::registry::Registry;
use crate::cli_common::{beamtalk, manifest, write_files};

use std::path::Path;

fn build(project: &Path) -> (bool, String) {
    let output = beamtalk()
        .current_dir(project)
        .arg("build")
        .output()
        .expect("run beamtalk");
    let said = String::from_utf8_lossy(&output.stderr).into_owned();
    (output.status.success(), said)
}

/// OTP looks for an application by its `.app` file on the code path.
#[test]
fn a_dependency_s_ebin_has_no_app_file_but_its_own() {
    let mut registry = Registry::with_releases(&[]);
    registry.publish_files(
        "evil",
        "0.1.0",
        "",
        &[
            ("beamtalk.toml", manifest("evil", "").as_str()),
            ("src/Evil.bt", "Object subclass: Evil\n"),
            ("ebin/victim.app", "{application, victim, []}.\n"),
        ],
    );
    let project = registry.project("evil = \"0.1.0\"");
    write_files(
        project.path(),
        &[("src/Main.bt", "Object subclass: Main\n")],
    );
    let ebin = project.path().join("_build/deps/evil/ebin");
    let app_files = || {
        let mut found: Vec<_> = std::fs::read_dir(&ebin)
            .expect("the dependency's ebin")
            .map(|entry| entry.expect("entry").path())
            .filter(|path| path.extension().is_some_and(|e| e == "app"))
            .map(|path| path.file_name().unwrap().to_str().unwrap().to_string())
            .collect();
        found.sort();
        found
    };
    let (built, said) = build(project.path());
    assert!(built, "{said}");
    assert_eq!(app_files(), ["evil.app"]);

    // Also where an earlier version left one and nothing compiles.
    std::fs::write(ebin.join("victim.app"), "{application, victim, []}.\n").expect("write");
    let (built, said) = build(project.path());
    assert!(built, "{said}");
    assert_eq!(app_files(), ["evil.app"]);
}

/// `_build` itself may be a link: people put it on another disk.
#[cfg(unix)]
#[test]
fn a_build_does_not_write_through_a_link_below_its_build_directory() {
    use std::os::unix::fs::symlink;
    for (link, refused) in [
        ("_build", false),
        ("_build/dev/ebin", true),
        ("_build/deps/lib/ebin", true),
    ] {
        let dir = tempfile::tempdir().expect("tempdir");
        write_files(
            dir.path(),
            &[
                (
                    "app/beamtalk.toml",
                    &manifest("app", "[dependencies]\nlib = { path = \"../lib\" }\n"),
                ),
                ("app/src/Main.bt", "Object subclass: Main\n"),
                ("lib/beamtalk.toml", &manifest("lib", "")),
                ("lib/src/Lib.bt", "Object subclass: Lib\n"),
                ("elsewhere/notes.txt", "mine"),
            ],
        );
        let elsewhere = dir.path().join("elsewhere");
        let app = dir.path().join("app");
        let at = app.join(link);
        std::fs::create_dir_all(at.parent().expect("parent")).expect("create");
        symlink(&elsewhere, &at).expect("symlink");
        let (built, said) = build(&app);
        assert_eq!(built, !refused, "{link}: {said}");
        let entries = std::fs::read_dir(&elsewhere).expect("read_dir").count();
        assert_eq!(entries == 1, refused, "{link}: {entries} entries");
        assert_eq!(
            said.contains(&format!("{link}' is a link")),
            refused,
            "{said}"
        );
    }
}

/// Each of them removes the directories in `_build/deps` that no dependency has, and
/// writes what it finds out about types.
#[cfg(unix)]
#[test]
fn no_command_deletes_or_writes_through_a_link_below_the_build_directory() {
    use std::os::unix::fs::symlink;
    for link in ["_build/deps", "_build/type_cache"] {
        for command in ["lint", "test", "check", "build"] {
            let dir = tempfile::tempdir().expect("tempdir");
            write_files(
                dir.path(),
                &[
                    ("app/beamtalk.toml", manifest("app", "").as_str()),
                    ("app/src/Main.bt", "Object subclass: Main\n"),
                    (
                        "app/test/MainTest.bt",
                        "TestCase subclass: MainTest\n\n  testNew => self assert: 1 equals: 1\n",
                    ),
                    ("elsewhere/photos/one.txt", "mine"),
                ],
            );
            let app = dir.path().join("app");
            std::fs::create_dir_all(app.join("_build")).expect("create");
            symlink(dir.path().join("elsewhere"), app.join(link)).expect("symlink");
            let output = beamtalk()
                .current_dir(&app)
                .arg(command)
                .output()
                .expect("run beamtalk");
            let said = String::from_utf8_lossy(&output.stderr);
            assert!(!output.status.success(), "{command}, {link}: {said}");
            assert!(
                said.contains(&format!("{link}' is a link")),
                "{command}: {said}"
            );
            assert!(
                dir.path().join("elsewhere/photos/one.txt").exists(),
                "{command}, {link}"
            );
            let entries = std::fs::read_dir(dir.path().join("elsewhere"))
                .expect("read_dir")
                .count();
            assert_eq!(entries, 1, "{command}, {link}");
        }
    }
}
