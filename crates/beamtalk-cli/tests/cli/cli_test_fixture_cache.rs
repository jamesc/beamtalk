// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk test` keeps compiled fixtures between runs (BT-6869): a run
//! compiles what changed, and never tests an old fixture.

use crate::cli_common::{beamtalk, beamtalk_std, manifest, write_files};

use predicates::prelude::*;
use predicates::str::contains;
use std::collections::BTreeMap;
use std::io::{BufRead, BufReader};
use std::path::Path;
use std::process::Stdio;
use std::time::SystemTime;

/// `test/fixtures`: a base, a class that extends it, and two that stand alone.
/// The test finds its class by name at run time, so a run loads all of them.
const FIXTURES: &[(&str, &str)] = &[
    (
        "test/fixtures/base.bt",
        "Value subclass: Base\n\n  label -> String => \"base\"\n",
    ),
    (
        "test/fixtures/child.bt",
        "Base subclass: Child\n\n  shout -> String => self label ++ \"!\"\n",
    ),
    (
        "test/fixtures/lone.bt",
        "Value subclass: Lone\n\n  label -> String => \"lone\"\n",
    ),
    (
        "test/fixtures/other.bt",
        "Value subclass: Other\n\n  label -> String => \"other\"\n",
    ),
];

/// A test of the class called `class`, found by its name when the test runs.
fn by_name_test(class: &str, selector: &str, expected: &str) -> String {
    format!(
        "TestCase subclass: ByNameTest\n\n  \
         testLabel =>\n    \
         found := Beamtalk classNamed: \"{class}\"\n    \
         self deny: found isNil\n    \
         self assert: (found new perform: #{selector}) equals: \"{expected}\"\n"
    )
}

fn write_by_name_test(root: &Path, class: &str, selector: &str, expected: &str) {
    let test = by_name_test(class, selector, expected);
    write_files(root, &[("test/by_name_test.bt", &test)]);
}

/// A directory with fixtures and one test, and no package: what
/// `stdlib/test` is.
fn loose_project() -> tempfile::TempDir {
    let project = tempfile::tempdir().expect("create tempdir");
    write_files(project.path(), FIXTURES);
    write_by_name_test(project.path(), "Child", "shout", "base!");
    project
}

fn run(root: &Path) -> assert_cmd::assert::Assert {
    beamtalk()
        .current_dir(root)
        .args(["test", "test/by_name_test.bt"])
        .assert()
}

fn passes(root: &Path) {
    run(root).success().stdout(contains("1 passed, 0 failed"));
}

/// Fixture class to the time its `.beam` in `cache_dir` was written.
type Compiled = BTreeMap<String, SystemTime>;

fn compiled(cache_owner: &Path) -> Compiled {
    let dir = cache_owner.join("_build/dev/test_fixtures/ebin");
    std::fs::read_dir(&dir)
        .unwrap_or_else(|e| panic!("no compiled fixtures in {}: {e}", dir.display()))
        .map(|entry| entry.expect("read the directory").path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "beam"))
        .map(|path| {
            let stem = path.file_stem().unwrap().to_string_lossy().into_owned();
            let written = path.metadata().and_then(|m| m.modified());
            (
                stem.trim_start_matches("bt@").to_string(),
                written.expect("time of the last write"),
            )
        })
        .collect()
}

/// The fixtures of `after` that `before` does not hold as they are.
fn newly_compiled(before: &Compiled, after: &Compiled) -> Vec<String> {
    after
        .iter()
        .filter(|(name, written)| before.get(*name) != Some(written))
        .map(|(name, _)| name.clone())
        .collect()
}

#[test]
fn a_second_run_compiles_no_fixture_and_a_changed_one_compiles_alone() {
    let project = loose_project();
    let root = project.path();
    passes(root);
    let first = compiled(&root.join("test"));
    assert_eq!(first.len(), 4, "every fixture is compiled: {first:?}");

    // From another directory the files have other names; they are the same.
    beamtalk()
        .current_dir(root.join("test"))
        .args(["test", "by_name_test.bt"])
        .assert()
        .success()
        .stdout(contains("1 passed"));
    let second = compiled(&root.join("test"));
    assert_eq!(newly_compiled(&first, &second), Vec::<String>::new());

    write_files(
        root,
        &[(
            "test/fixtures/lone.bt",
            "Value subclass: Lone\n\n  label -> String => \"changed\"\n",
        )],
    );
    write_by_name_test(root, "Lone", "label", "changed");
    passes(root);
    let third = compiled(&root.join("test"));
    assert_eq!(newly_compiled(&second, &third), ["lone"]);
}

#[test]
fn an_added_a_renamed_and_a_removed_fixture_are_seen() {
    let project = loose_project();
    let root = project.path();
    passes(root);

    // Added, and another one renamed, file and class.
    write_files(
        root,
        &[
            (
                "test/fixtures/added.bt",
                "Value subclass: Added\n\n  label -> String => \"added\"\n",
            ),
            (
                "test/fixtures/renamed.bt",
                "Value subclass: Renamed\n\n  label -> String => \"renamed\"\n",
            ),
            (
                "test/by_name_test.bt",
                "TestCase subclass: ByNameTest\n\n  \
                 testNames =>\n    \
                 self assert: (Beamtalk classNamed: \"Added\") new label equals: \"added\"\n    \
                 self assert: (Beamtalk classNamed: \"Renamed\") new label equals: \"renamed\"\n    \
                 self assert: (Beamtalk classNamed: \"Lone\") isNil\n    \
                 self assert: (Beamtalk classNamed: \"Other\") isNil\n",
            ),
        ],
    );
    std::fs::remove_file(root.join("test/fixtures/lone.bt")).unwrap();
    std::fs::remove_file(root.join("test/fixtures/other.bt")).unwrap();
    passes(root);
    let names: Vec<String> = compiled(&root.join("test")).into_keys().collect();
    assert_eq!(names, ["added", "base", "child", "renamed"]);
}

/// The test of a package: a fixture extends a class of `src/`. What the
/// fixture reads of that class decides whether it is compiled again.
#[test]
fn a_changed_class_of_the_package_recompiles_the_fixtures_that_use_it() {
    let project = tempfile::tempdir().expect("create tempdir");
    let root = project.path();
    let shape = |result: &str, body: &str| {
        format!("Value subclass: Shape\n\n  size -> {result} => {body}\n")
    };
    write_files(
        root,
        &[
            ("beamtalk.toml", &manifest("cached_fixtures", "")),
            ("src/shape.bt", &shape("String", "\"one\"")),
            (
                "test/fixtures/square.bt",
                "Shape subclass: Square\n\n  label -> String => self size\n",
            ),
            (
                "test/fixtures/lone.bt",
                "Value subclass: Lone\n\n  label -> String => \"lone\"\n",
            ),
        ],
    );
    write_by_name_test(root, "Square", "label", "one");
    passes(root);
    let first = compiled(root);

    // `size` no longer answers what `label` promises: only a fixture that is
    // compiled again can say so.
    write_files(root, &[("src/shape.bt", &shape("Integer", "1"))]);
    run(root).stderr(contains("square.bt").and(contains("Integer")));
    assert_eq!(newly_compiled(&first, &compiled(root)), ["square"]);
}

/// A warning is part of a fixture's result, also when it was compiled by an
/// earlier run, and `--warnings-as-errors` rejects it then too.
#[test]
fn a_warning_of_an_unchanged_fixture_is_reported_again() {
    let project = loose_project();
    let root = project.path();
    write_files(
        root,
        &[(
            "test/fixtures/lone.bt",
            "Value subclass: Lone\n\n  label -> String => 1 noSuchMessage\n",
        )],
    );
    // Not wanting to see it now does not lose it for the next run.
    beamtalk()
        .current_dir(root)
        .args(["test", "--no-warnings", "test/by_name_test.bt"])
        .assert()
        .success()
        .stderr(contains("noSuchMessage").not());
    let first = compiled(&root.join("test"));
    run(root).success().stderr(contains("noSuchMessage"));
    assert_eq!(
        newly_compiled(&first, &compiled(&root.join("test"))),
        Vec::<String>::new()
    );
    beamtalk()
        .current_dir(root)
        .args(["test", "--warnings-as-errors", "test/by_name_test.bt"])
        .assert()
        .failure()
        .stderr(contains("noSuchMessage"));
}

/// Another compiler, an uncommitted edit of the same one (which is also how a
/// changed standard library class arrives, as its signatures are part of the
/// compiler) and another Erlang/OTP each make every compiled fixture old.
#[test]
fn another_compiler_or_erlang_recompiles_every_fixture() {
    let project = loose_project();
    let root = project.path();
    passes(root);
    let stamp = root.join("test/_build/dev/test_fixtures/.beamtalk-stamp.json");
    let mut before = compiled(&root.join("test"));
    for field in ["beamtalk_version", "compiler_dirty", "otp_release"] {
        let mut record: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&stamp).unwrap()).unwrap();
        record[field] = "another".into();
        std::fs::write(&stamp, record.to_string()).unwrap();
        passes(root);
        let after = compiled(&root.join("test"));
        assert_eq!(newly_compiled(&before, &after).len(), 4, "{field}");
        before = after;
    }
}

/// A `.beam` that is not what the compiler wrote is compiled again.
#[test]
fn a_damaged_compiled_fixture_is_compiled_again() {
    let project = loose_project();
    let root = project.path();
    passes(root);
    let ebin = root.join("test/_build/dev/test_fixtures/ebin");
    std::fs::copy(ebin.join("bt@lone.beam"), ebin.join("bt@base.beam")).unwrap();
    passes(root);
}

/// Two runs in one checkout, started together with nothing compiled, each
/// wanting its own version of the compiled fixtures.
#[test]
fn two_runs_at_the_same_time_do_not_disturb_each_other() {
    let project = loose_project();
    let root = project.path();
    std::thread::scope(|scope| {
        let plain = scope.spawn(|| passes(root));
        beamtalk()
            .current_dir(root)
            .args(["test", "--optimize", "test/by_name_test.bt"])
            .assert()
            .success()
            .stdout(contains("1 passed, 0 failed"));
        plain.join().expect("the other run");
    });
}

/// Where nothing can be kept, the tests still run.
#[test]
fn tests_run_where_no_build_directory_can_be_made() {
    let project = loose_project();
    let root = project.path();
    std::fs::write(root.join("test/_build"), "a file").unwrap();
    run(root)
        .success()
        .stdout(contains("1 passed"))
        .stderr(contains("cannot keep the compiled fixtures"));
}

/// Without locks another run could replace a fixture while this one copies it,
/// so nothing is kept.
#[test]
fn nothing_is_kept_without_the_build_lock() {
    let project = loose_project();
    let root = project.path();
    beamtalk()
        .current_dir(root)
        .env("BEAMTALK_NO_BUILD_LOCK", "1")
        .args(["test", "test/by_name_test.bt"])
        .assert()
        .success()
        .stdout(contains("1 passed, 0 failed"));
    assert!(!root.join("test/_build").exists());
}

/// A directory that exists but cannot be written, for any user: `/proc`.
#[cfg(target_os = "linux")]
#[test]
fn tests_run_where_the_existing_directory_cannot_be_written() {
    let project = loose_project();
    let root = project.path();
    let kept = root.join("test/_build/dev/test_fixtures");
    std::fs::create_dir_all(&kept).unwrap();
    std::os::unix::fs::symlink("/proc", kept.join("ebin")).unwrap();
    run(root)
        .success()
        .stdout(contains("1 passed"))
        .stderr(contains("cannot keep the compiled fixtures"));
}

/// The message names the directory, also when it is the current one.
#[test]
fn a_run_that_waits_for_another_says_where() {
    let project = loose_project();
    let test_dir = project.path().canonicalize().unwrap().join("test");
    std::fs::create_dir_all(test_dir.join("_build")).unwrap();
    let held = std::fs::File::create(test_dir.join("_build/.build.lock")).unwrap();
    held.lock().unwrap();
    let mut child = beamtalk_std()
        .current_dir(&test_dir)
        .args(["test", "by_name_test.bt"])
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut lines = BufReader::new(child.stderr.take().unwrap()).lines();
    // Ends with the process at the latest, if it does not wait.
    let waiting = lines
        .by_ref()
        .map_while(Result::ok)
        .find(|line| line.contains("waiting for another beamtalk process"));
    held.unlock().unwrap();
    lines.for_each(drop);
    assert!(child.wait().unwrap().success());
    let waiting = waiting.expect("the run waits for the lock");
    let name = project.path().file_name().unwrap().to_str().unwrap();
    assert!(waiting.contains(name), "{waiting}");
}

/// The fixtures a run of `target` loads, as the list for its node says.
fn loaded_fixtures(root: &Path, target: &str) -> Vec<String> {
    let kept = tempfile::tempdir().expect("create tempdir");
    beamtalk()
        .current_dir(root)
        .env("BEAMTALK_CORE_SNAPSHOT_DIR", kept.path())
        .args(["test", target])
        .assert()
        .success()
        .stdout(contains("1 passed, 0 failed"));
    let list = std::fs::read_to_string(kept.path().join("bunit_load_modules.terms")).unwrap();
    let mut loaded: Vec<String> = list
        .lines()
        .map(|line| line.trim_matches(['\'', '.']).replace("bt@", ""))
        .filter(|module| {
            FIXTURES
                .iter()
                .any(|(file, _)| file.contains(&format!("/{module}.bt")))
        })
        .collect();
    loaded.sort();
    loaded
}

/// BT-7209: a run of one file loads the fixtures the file needs. A run of the
/// directory loads all, and so does one of a package, whose code could look
/// for any class.
#[test]
fn a_run_of_one_file_loads_the_fixtures_it_needs() {
    const ALL: [&str; 4] = ["base", "child", "lone", "other"];
    let project = tempfile::tempdir().expect("create tempdir");
    let root = project.path();
    write_files(root, FIXTURES);
    write_files(
        root,
        &[(
            "test/child_test.bt",
            "TestCase subclass: ChildTest\n\n  \
             testShout => self assert: Child new shout equals: \"base!\"\n",
        )],
    );
    assert_eq!(
        loaded_fixtures(root, "test/child_test.bt"),
        ["base", "child"]
    );
    assert_eq!(loaded_fixtures(root, "test"), ALL);

    write_files(root, &[("beamtalk.toml", &manifest("one_file", ""))]);
    assert_eq!(loaded_fixtures(root, "test/child_test.bt"), ALL);
}
