// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7014: a project file's unknown class names. A load compiles the project
//! file by file while the workspace's classes fill up, so the request's
//! `class_hierarchy` cannot say which names the project has. Its files can.

use super::*;
use eetf::FixInteger;
use std::fs;
use std::path::Path;

const NAMES_GONE: &str = "Value subclass: A\n  go => Gone new\n";
const DECLARES_GONE: &str = "Value subclass: Gone\n";

/// A project with `src/a.bt` ([`NAMES_GONE`]) and `files` (path and text).
fn project(files: &[(&str, &str)]) -> tempfile::TempDir {
    let dir = tempfile::tempdir().expect("tempdir");
    let own = [
        (
            "beamtalk.toml",
            "[package]\nname = \"p\"\nversion = \"0.1.0\"\n",
        ),
        ("src/a.bt", NAMES_GONE),
    ];
    for (path, text) in own.iter().chain(files) {
        let path = dir.path().join(path);
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(path, text).expect("write");
    }
    dir
}

/// The warnings about `Gone` from compiling `src/a.bt`, as the first file of the
/// load (no class in the workspace yet) and after an unrelated class.
fn about_gone(root: &Path) -> [Vec<String>; 2] {
    let class = Map::from([
        (atom("class"), atom("Other")),
        (atom("superclass"), atom("Object")),
        (atom("meta_version"), Term::from(FixInteger::from(2))),
    ]);
    [
        Map::from([]),
        Map::from([(atom("Other"), Term::from(class))]),
    ]
    .map(|loaded| {
        let response = handle_compile(&Map::from([
            (atom("command"), atom("compile")),
            (atom("source"), binary(NAMES_GONE)),
            (
                atom("source_path"),
                binary(root.join("src/a.bt").to_string_lossy().as_ref()),
            ),
            (atom("class_hierarchy"), Term::from(loaded)),
        ]));
        response_warning_messages(&response)
            .into_iter()
            .filter(|message| message.contains("`Gone`"))
            .collect()
    })
}

#[test]
fn an_unknown_class_is_reported_from_the_first_file_on() {
    for found in about_gone(project(&[]).path()) {
        assert_eq!(found, ["Unresolved class `Gone`"]);
    }
}

#[test]
fn a_class_that_loads_later_is_not_unknown() {
    let path_dependency = "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n\
                           [dependencies]\nd = { path = \"d\" }\n";
    let dependency = "[package]\nname = \"d\"\nversion = \"0.1.0\"\n";
    for files in [
        &[("src/z.bt", DECLARES_GONE)][..],
        &[("src/z.bt", "Protocol define: Gone\n  size -> Integer\n")],
        &[("test/z.bt", DECLARES_GONE)],
        &[
            ("beamtalk.toml", path_dependency),
            ("d/beamtalk.toml", dependency),
            ("d/src/z.bt", DECLARES_GONE),
        ],
    ] {
        for found in about_gone(project(files).path()) {
            assert!(found.is_empty(), "{files:?}: {found:?}");
        }
    }
}

/// `Gone` may be in what could not be read.
#[test]
fn a_project_with_a_missing_part_reports_no_unknown_class() {
    let missing_dependency = "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n\
                              [dependencies]\nd = { path = \"d\" }\n";
    for files in [
        &[("beamtalk.toml", missing_dependency)][..],
        &[("beamtalk.toml", "[package\n")],
        &[("src/z.bt", "Value subclass: Z\n  broken => (\n")],
    ] {
        for found in about_gone(project(files).path()) {
            assert!(found.is_empty(), "{files:?}: {found:?}");
        }
    }
}
