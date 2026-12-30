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

/// The warnings about `Gone` from compiling `src/a.bt` ([`NAMES_GONE`]), as the first file of the
/// load (no class in the workspace yet) and after an unrelated class.
fn about_gone(root: &Path) -> [Vec<String>; 2] {
    about_gone_in(root, "src/a.bt", NAMES_GONE)
}

/// [`about_gone`] for the file `path` with the text `source`.
fn about_gone_in(root: &Path, path: &str, source: &str) -> [Vec<String>; 2] {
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
            (atom("source"), binary(source)),
            (
                atom("source_path"),
                binary(root.join(path).to_string_lossy().as_ref()),
            ),
            (atom("class_hierarchy"), Term::from(loaded)),
        ]));
        response_warning_messages(&response)
            .into_iter()
            .filter(|message| message.contains("`Gone`") || message.contains("called Gone"))
            .collect()
    })
}

#[test]
fn an_unknown_class_is_reported_from_the_first_file_on() {
    for found in about_gone(project(&[]).path()) {
        assert_eq!(found, ["No class is called `Gone`."]);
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

/// A load with tests compiles `test/a_test.bt` before the file that declares
/// the alias it uses.
#[test]
fn an_alias_of_a_test_file_that_loads_later_is_not_unknown() {
    let source = "Value subclass: ATest\n  field: x :: Gone = 1\n";
    let own = ("test/a_test.bt", source);
    for (files, expected) in [
        (&[own][..], 1),
        (&[own, ("test/z.bt", "type Gone = Integer\n")], 0),
        (&[own, ("src/z.bt", "type Gone = Integer\n")], 0),
    ] {
        for found in about_gone_in(project(files).path(), own.0, source) {
            assert_eq!(found.len(), expected, "{files:?}: {found:?}");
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

/// BT-7434: with its package, the name of no class is an error, also when a
/// workspace loads the file. A class that is declared but not loaded yet is fine.
#[test]
fn an_unknown_class_of_a_package_is_an_error() {
    let source = "Value subclass: A\n  go => p@Gone new\n";
    let compile = |files: &[(&str, &str)]| {
        let project = project(files);
        let path = project.path().join("src/a.bt");
        fs::write(&path, source).expect("write");
        handle_compile(&Map::from([
            (atom("command"), atom("compile")),
            (atom("source"), binary(source)),
            (atom("source_path"), binary(path.to_string_lossy().as_ref())),
            (atom("class_hierarchy"), Term::from(Map::from([]))),
        ]))
    };
    assert_eq!(
        diagnostic_messages(&compile(&[])),
        ["No class is called `p@Gone`."]
    );
    let declared = compile(&[("src/gone.bt", DECLARES_GONE)]);
    assert!(response_warning_messages(&declared).is_empty());
}

/// BT-7127: a superclass is needed at once, so a file that declares it doesn't
/// help until it is loaded.
#[test]
fn a_superclass_that_is_declared_but_not_loaded_is_reported() {
    let source = "Gone subclass: Kid\n  a => 1\n";
    // BT-7434: also when it is written with its package.
    for source in [source, "p@Gone subclass: Kid\n  a => 1\n"] {
        let project = project(&[("src/kid.bt", source), ("src/gone.bt", DECLARES_GONE)]);
        for found in about_gone_in(project.path(), "src/kid.bt", source) {
            assert_eq!(
                found,
                ["Superclass `Gone` is not loaded, so `Kid` is compiled as an actor"],
                "{source}"
            );
        }
    }
    let response = handle_compile(&Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(source)),
        (
            atom("class_superclass_index"),
            Term::from(Map::from([(binary("Gone"), binary("Value"))])),
        ),
    ]));
    assert!(response_warning_messages(&response).is_empty());
}
