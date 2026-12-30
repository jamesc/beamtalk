// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess regression tests for `--format json` on `test`, `build` and
//! `deps list` (BT-5386, BT-5387, BT-5388). The schemas are documented in
//! `docs/cli-json-output.md`; stdout must hold the JSON and nothing else,
//! even with `-v`.

use crate::cli_common;

use serde_json::Value;

/// Run `beamtalk <args>` in `dir`; return (exit code, parsed stdout, stderr).
fn run_json(dir: &std::path::Path, args: &[&str]) -> (i32, Value, String) {
    let out = cli_common::beamtalk()
        .current_dir(dir)
        .args(args)
        .output()
        .expect("run beamtalk");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let json = serde_json::from_str(&stdout).unwrap_or_else(|e| {
        panic!(
            "`beamtalk {args:?}` stdout is not one JSON value ({e}): {stdout}\nstderr: {}",
            String::from_utf8_lossy(&out.stderr)
        )
    });
    (
        out.status.code().unwrap_or(-1),
        json,
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

fn has_keys(v: &Value, keys: &[&str]) {
    for k in keys {
        assert!(v.get(k).is_some(), "missing key `{k}` in {v}");
    }
}

#[test]
fn deps_list_json_empty_is_empty_array() {
    let project = cli_common::fixture_project();
    for flags in [
        &["deps", "list", "--format", "json"][..],
        &["-v", "deps", "list", "--format", "json"][..],
    ] {
        let (code, json, _) = run_json(project.path(), flags);
        assert_eq!(code, 0);
        assert_eq!(json, serde_json::json!([]));
    }
}

#[test]
fn deps_list_json_path_dependency() {
    let project = cli_common::fixture_project();
    let dep = project.path().join("dep1");
    std::fs::create_dir_all(&dep).unwrap();
    std::fs::write(
        dep.join("beamtalk.toml"),
        "[package]\nname = \"dep1\"\nversion = \"0.3.0\"\n",
    )
    .unwrap();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["deps", "add", "dep1", "--path", "dep1"])
        .assert()
        .success();

    for flags in [
        &["deps", "list", "--format", "json"][..],
        &["-vv", "deps", "list", "--format", "json"][..],
    ] {
        let (code, json, _) = run_json(project.path(), flags);
        assert_eq!(code, 0);
        let deps = json.as_array().expect("array");
        assert_eq!(deps.len(), 1, "{json}");
        has_keys(
            &deps[0],
            &[
                "name",
                "version",
                "source",
                "path",
                "url",
                "tag",
                "branch",
                "rev",
                "requested_version",
                "locked_sha",
                "direct",
                "raised_by",
                "also_needed_by",
                "overridden",
            ],
        );
        assert_eq!(deps[0]["name"], "dep1");
        assert_eq!(deps[0]["version"], "0.3.0");
        assert_eq!(deps[0]["source"], "path");
        assert_eq!(deps[0]["path"], "dep1");
        assert!(deps[0]["locked_sha"].is_null());
    }
}

#[test]
fn deps_list_rejects_unknown_format() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["deps", "list", "--format", "xml"])
        .assert()
        .failure()
        .code(2)
        .stdout("");
}

#[test]
fn build_json_success_has_summary_and_clean_stdout() {
    let project = cli_common::fixture_project();
    for flags in [
        &["build", "--format", "json"][..],
        &["-v", "build", "--format", "json"][..],
    ] {
        let (code, json, _) = run_json(project.path(), flags);
        assert_eq!(code, 0, "{json}");
        has_keys(&json, &["success", "error", "diagnostics", "summary"]);
        assert_eq!(json["success"], true);
        assert!(json["error"].is_null());
        assert!(json["diagnostics"].is_array());
        has_keys(
            &json["summary"],
            &[
                "files_compiled",
                "files_unchanged",
                "errors",
                "warnings",
                "hints",
                "output_dir",
            ],
        );
        assert_eq!(json["summary"]["errors"], 0);
        assert!(json["summary"]["output_dir"].is_string());
    }
}

#[test]
fn build_json_reports_compile_error_with_location_and_exit_1() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Bad.bt"),
        "Object subclass: Bad\n  foo => 1 +\n",
    )
    .unwrap();
    for flags in [
        &["build", "--format", "json"][..],
        &["-v", "build", "--format", "json"][..],
    ] {
        let (code, json, stderr) = run_json(project.path(), flags);
        assert_eq!(code, 1);
        assert_eq!(json["success"], false);
        assert!(json["error"].is_string());
        assert!(json["summary"]["errors"].as_u64().unwrap() >= 1);
        let diag = json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .find(|d| d["file"].as_str().is_some_and(|f| f.ends_with("Bad.bt")))
            .unwrap_or_else(|| panic!("no diagnostic for Bad.bt in {json}"));
        has_keys(
            diag,
            &[
                "file", "line", "column", "severity", "code", "message", "hint",
            ],
        );
        assert_eq!(diag["severity"], "error");
        assert!(diag["line"].as_u64().unwrap() >= 1);
        assert!(diag["column"].as_u64().unwrap() >= 1);
        assert!(!stderr.is_empty(), "human diagnostics stay on stderr");
    }
}

#[test]
fn build_json_rejects_escript() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["build", "--escript", "--format", "json"])
        .assert()
        .failure()
        .stdout("");
}

#[test]
fn test_json_reports_per_test_results_and_summary() {
    let project = cli_common::fixture_project();
    for flags in [
        &["test", "--format", "json"][..],
        &["-v", "test", "--format", "json"][..],
    ] {
        let (code, json, stderr) = run_json(project.path(), flags);
        assert_eq!(code, 0, "{json}");
        has_keys(&json, &["success", "classes", "native_output", "summary"]);
        assert_eq!(json["success"], true);
        let class = json["classes"]
            .as_array()
            .unwrap()
            .iter()
            .find(|c| c["name"] == "GreeterTest")
            .unwrap_or_else(|| panic!("no GreeterTest in {json}"));
        has_keys(
            class,
            &["kind", "total", "passed", "failed", "skipped", "tests"],
        );
        let test = &class["tests"][0];
        assert_eq!(test["name"], "testHello");
        assert_eq!(test["status"], "passed");
        assert!(test["message"].is_null());
        assert_eq!(test["frames"], serde_json::json!([]));
        has_keys(
            &json["summary"],
            &[
                "files",
                "total",
                "passed",
                "failed",
                "skipped",
                "duration_secs",
            ],
        );
        assert_eq!(json["summary"]["failed"], 0);
        assert!(json["summary"]["total"].as_u64().unwrap() >= 1);
        assert!(
            stderr.contains("GreeterTest"),
            "human report moves to stderr: {stderr}"
        );
    }
}

/// BT-6061: `--profile` adds the runtime's report as the document's `profile`;
/// the human table moves to stderr with the rest of the human report.
#[test]
fn test_json_profile_reports_the_methods_of_the_run() {
    let project = cli_common::fixture_project();
    cli_common::add_actor_test(project.path());
    let (code, json, stderr) = run_json(project.path(), &["test", "--profile", "--format", "json"]);
    assert_eq!(code, 0, "{json}");
    let profile = &json["profile"];
    has_keys(profile, &["wall_ms", "methods"]);
    assert!(profile["wall_ms"].as_f64().unwrap() >= 0.0);
    let ping = profile["methods"]
        .as_array()
        .unwrap()
        .iter()
        .find(|m| m["class"] == "Pinger" && m["selector"] == "ping")
        .unwrap_or_else(|| panic!("no Pinger>>ping in {profile}"));
    has_keys(ping, &["calls", "total_us", "mean_us", "errors"]);
    assert!(ping["calls"].as_u64().unwrap() >= 3, "{ping}");
    assert_eq!(ping["errors"], 0);
    assert!(
        stderr.contains("Pinger>>ping"),
        "the human table moves to stderr: {stderr}"
    );
}

/// Without `--profile` the document has no `profile`.
#[test]
fn test_json_has_no_profile_unless_asked() {
    let project = cli_common::fixture_project();
    let (code, json, _) = run_json(project.path(), &["test", "--format", "json"]);
    assert_eq!(code, 0, "{json}");
    assert!(json.get("profile").is_none(), "{json}");
}

#[test]
fn test_json_failure_exits_1_with_message() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("test/FailTest.bt"),
        "TestCase subclass: FailTest\n\n  testBad => self assert: 1 equals: 2\n",
    )
    .unwrap();
    let (code, json, _) = run_json(project.path(), &["test", "--format", "json"]);
    assert_eq!(code, 1);
    assert_eq!(json["success"], false);
    assert_eq!(json["summary"]["failed"], 1);
    let class = json["classes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["name"] == "FailTest")
        .unwrap_or_else(|| panic!("no FailTest in {json}"));
    assert_eq!(class["tests"][0]["name"], "testBad");
    assert_eq!(class["tests"][0]["status"], "failed");
    assert!(class["tests"][0]["message"].is_string());
    assert!(class["tests"][0]["frames"].is_array());
}

/// A project with one property test that fails from 10 upward, and one that
/// always fails (to read the case count out of its message).
fn add_property_tests(dir: &std::path::Path) {
    std::fs::write(
        dir.join("test/PropTest.bt"),
        "TestCase subclass: PropTest\n\n  \
         testBelowTen => self forAll: Arbitrary integer check: [:n | n < 10]\n",
    )
    .unwrap();
}

/// The `property` object of the one failing test of `PropTest`.
fn property_of_failure(json: &Value) -> Value {
    let class = json["classes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["name"] == "PropTest")
        .unwrap_or_else(|| panic!("no PropTest in {json}"));
    let test = &class["tests"][0];
    assert_eq!(test["status"], "failed", "{json}");
    test["property"].clone()
}

/// The document with the only run-to-run difference taken out.
fn without_durations(mut json: Value) -> Value {
    json["summary"]["duration_secs"] = Value::Null;
    json
}

/// ADR 0163 decision 3 (BT-6454): a failing property has a `property` object
/// (not only one that timed out), and its token reproduces the failure from
/// `--property-replay`, which runs that one test and no other.
#[test]
fn test_json_property_replay_reproduces_a_failure() {
    let project = cli_common::fixture_project();
    add_property_tests(project.path());
    let (code, json, _) = run_json(project.path(), &["test", "--format", "json"]);
    assert_eq!(code, 1, "{json}");
    let property = property_of_failure(&json);
    has_keys(
        &property,
        &["name", "case", "shrunk", "token", "shrinkSteps", "baseSeed"],
    );
    assert_eq!(property["name"], "PropTest>>testBelowTen#1");
    assert_eq!(property["baseSeed"], 0);
    assert_eq!(property["shrunk"], true);
    assert_eq!(json["property_seed"], 0);
    let token = property["token"].as_str().expect("a token").to_string();

    let (code, replayed, _) = run_json(
        project.path(),
        &["test", "--format", "json", "--property-replay", &token],
    );
    assert_eq!(code, 1, "{replayed}");
    assert_eq!(
        replayed["summary"]["total"], 1,
        "only the one test: {replayed}"
    );
    let replayed_class = replayed["classes"]
        .as_array()
        .unwrap()
        .iter()
        .find(|c| c["name"] == "PropTest")
        .unwrap_or_else(|| panic!("no PropTest in {replayed}"));
    let replayed_test = &replayed_class["tests"][0];
    assert_eq!(replayed_test["property"]["token"], token.as_str());
    let message = replayed_test["message"]
        .as_str()
        .unwrap_or_else(|| panic!("no message in {replayed}"));
    assert!(
        message.contains("property replayed: the case fails again"),
        "{message}"
    );
    assert!(
        message.contains("\n    10\n"),
        "the shrunk value: {message}"
    );
}

/// The same flags give the same JSON, durations aside.
#[test]
fn test_json_property_flags_are_deterministic() {
    let project = cli_common::fixture_project();
    add_property_tests(project.path());
    let flags = [
        "test",
        "--format",
        "json",
        "--property-seed",
        "5",
        "--property-cases",
        "40",
    ];
    let (code_a, a, _) = run_json(project.path(), &flags);
    let (code_b, b, _) = run_json(project.path(), &flags);
    assert_eq!((code_a, code_b), (1, 1));
    assert_eq!(a["property_seed"], 5);
    assert_eq!(property_of_failure(&a)["baseSeed"], 5);
    assert_eq!(without_durations(a), without_durations(b));
}

/// `--property-cases` and `BEAMTALK_PROPERTY_CASES` override every property's
/// count; the flag beats the variable.
#[test]
fn test_property_cases_flag_and_variable_override_the_count() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("test/PropTest.bt"),
        "TestCase subclass: PropTest\n\n  \
         testAlwaysFalse => self forAll: Arbitrary integer check: [:n | false]\n",
    )
    .unwrap();
    let run = |args: &[&str], cases_var: Option<&str>| -> String {
        let mut cmd = cli_common::beamtalk();
        cmd.current_dir(project.path())
            .args(["test", "--format", "json"])
            .args(args);
        if let Some(v) = cases_var {
            cmd.env("BEAMTALK_PROPERTY_CASES", v);
        }
        let out = cmd.output().expect("run beamtalk");
        let json: Value = serde_json::from_slice(&out.stdout).expect("one JSON value");
        let property_test = json["classes"]
            .as_array()
            .unwrap()
            .iter()
            .find(|c| c["name"] == "PropTest")
            .unwrap();
        property_test["tests"][0]["message"]
            .as_str()
            .unwrap()
            .to_string()
    };
    assert!(run(&["--property-cases", "7"], None).contains("at case 1 of 7"));
    assert!(run(&[], Some("9")).contains("at case 1 of 9"));
    assert!(run(&["--property-cases", "7"], Some("9")).contains("at case 1 of 7"));
    assert!(run(&[], None).contains("at case 1 of 100"));
}

/// `--property-seed random` draws a seed, prints it first (stderr under
/// `--format json`) and reports it in the document.
#[test]
fn test_property_seed_random_is_printed_and_reported() {
    let project = cli_common::fixture_project();
    add_property_tests(project.path());
    let (code, json, stderr) = run_json(
        project.path(),
        &["test", "--format", "json", "--property-seed", "random"],
    );
    assert_eq!(code, 1, "{json}");
    let first = stderr.lines().next().unwrap_or_default();
    let seed = first
        .strip_prefix("property base seed: ")
        .unwrap_or_else(|| panic!("the seed is printed first, got: {stderr}"));
    let seed: u64 = seed.trim().parse().expect("a number");
    assert_eq!(json["property_seed"], seed);
    assert_eq!(property_of_failure(&json)["baseSeed"], seed);
}

/// A replay token for a class that is not loaded says so on stderr.
#[test]
fn test_property_replay_of_an_unknown_class_names_the_problem() {
    let project = cli_common::fixture_project();
    let out = cli_common::beamtalk()
        .current_dir(project.path())
        .args([
            "test",
            "--format",
            "json",
            "--property-replay",
            "NoSuchTestBt6454>>testX#1=p1.AA",
        ])
        .output()
        .expect("run beamtalk");
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("not a loaded test class"), "{stderr}");
}

#[test]
fn test_property_flags_reject_bad_values() {
    let project = cli_common::fixture_project();
    for args in [
        &["--property-seed", "soon"][..],
        &["--property-cases", "0"][..],
        &["--property-timeout-cap", "0"][..],
        &["--property-replay", "T>>t#1=p1.AA", "--property-seed", "3"][..],
    ] {
        let out = cli_common::beamtalk()
            .current_dir(project.path())
            .args(["test", "--format", "json"])
            .args(args)
            .output()
            .expect("run beamtalk");
        assert!(!out.status.success(), "{args:?} must fail");
        assert!(out.stdout.is_empty(), "{args:?}: nothing on stdout");
    }
}

#[test]
fn check_json_success_has_summary_and_clean_stdout() {
    let project = cli_common::fixture_project();
    for flags in [
        &["check", "--format", "json"][..],
        &["-v", "check", "--format", "json"][..],
    ] {
        let (code, json, _) = run_json(project.path(), flags);
        assert_eq!(code, 0, "{json}");
        has_keys(&json, &["success", "error", "diagnostics", "summary"]);
        assert_eq!(json["success"], true);
        assert!(json["error"].is_null());
        assert!(json["diagnostics"].is_array());
        has_keys(
            &json["summary"],
            &["files_checked", "errors", "warnings", "hints"],
        );
        assert_eq!(json["summary"]["errors"], 0);
        assert!(json["summary"]["files_checked"].as_u64().unwrap() >= 1);
    }
}

#[test]
fn check_json_reports_compile_error_with_location_and_exit_1() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Bad.bt"),
        "Object subclass: Bad\n  foo => 1 +\n",
    )
    .unwrap();
    for flags in [
        &["check", "--format", "json"][..],
        &["-v", "check", "--format", "json"][..],
    ] {
        let (code, json, stderr) = run_json(project.path(), flags);
        assert_eq!(code, 1);
        assert_eq!(json["success"], false);
        assert!(json["error"].is_string());
        assert!(json["summary"]["errors"].as_u64().unwrap() >= 1);
        let diag = json["diagnostics"]
            .as_array()
            .unwrap()
            .iter()
            .find(|d| d["file"].as_str().is_some_and(|f| f.ends_with("Bad.bt")))
            .unwrap_or_else(|| panic!("no diagnostic for Bad.bt in {json}"));
        has_keys(
            diag,
            &[
                "file", "line", "column", "severity", "code", "message", "hint", "notes",
            ],
        );
        assert_eq!(diag["severity"], "error");
        assert!(diag["line"].as_u64().unwrap() >= 1);
        assert!(!stderr.is_empty(), "human diagnostics stay on stderr");
    }
}

/// BT-6135: two files declare `type Shared` differently and four more files
/// declare no `Shared`. The collision is a fact about the package, so `check`
/// reports it once — not once per file that lacks `Shared` — and against the
/// file that declares the colliding alias, at that alias's own line.
#[test]
fn check_json_reports_an_alias_collision_once_in_the_declaring_file() {
    let project = cli_common::fixture_project();
    let src = project.path().join("src");
    std::fs::write(src.join("AliasA.bt"), "type Shared = Integer\n").unwrap();
    // The colliding declaration sits on line 3, so a diagnostic attributed to
    // `AliasA.bt` (whose only line is line 1) would be at the wrong place.
    std::fs::write(
        src.join("AliasB.bt"),
        "// the second Shared\n\ntype Shared = String\n",
    )
    .unwrap();
    for i in 0..4 {
        std::fs::write(
            src.join(format!("Plain{i}.bt")),
            format!("Object subclass: Plain{i}\n  foo => {i}\n"),
        )
        .unwrap();
    }
    let (code, json, _) = run_json(project.path(), &["check", "--format", "json"]);
    assert_eq!(code, 1, "{json}");
    let collisions: Vec<&Value> = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| {
            d["message"]
                .as_str()
                .is_some_and(|m| m.contains("collides with another type alias"))
        })
        .collect();
    assert_eq!(collisions.len(), 1, "reported once: {json}");
    let file = collisions[0]["file"].as_str().unwrap();
    let line = collisions[0]["line"].as_u64().unwrap();
    assert!(
        (file.ends_with("AliasA.bt") && line == 1) || (file.ends_with("AliasB.bt") && line == 3),
        "the file named is the one declaring the alias the span points at: {file}:{line}"
    );
}

/// BT-7404: a cycle among a package's aliases is reported once, at the
/// declaration, not in every file at a line of another one.
#[test]
fn check_json_reports_an_alias_cycle_once_in_the_declaring_file() {
    let project = cli_common::fixture_project();
    let src = project.path().join("src");
    std::fs::write(
        src.join("Aliases.bt"),
        "// a cycle\n\ntype Loop = Loop | Integer\n",
    )
    .unwrap();
    std::fs::write(src.join("Mine.bt"), "type Mine = Integer\n").unwrap();
    std::fs::write(src.join("Plain.bt"), "Object subclass: Plain\n  foo => 1\n").unwrap();
    let (code, json, _) = run_json(project.path(), &["check", "--format", "json"]);
    assert_eq!(code, 1, "{json}");
    let cycles: Vec<(&str, u64)> = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|d| {
            d["message"]
                .as_str()
                .is_some_and(|m| m.contains("type alias cycle"))
        })
        .map(|d| (d["file"].as_str().unwrap(), d["line"].as_u64().unwrap()))
        .collect();
    assert_eq!(cycles.len(), 1, "reported once: {json}");
    assert!(cycles[0].0.ends_with("Aliases.bt"), "{cycles:?}");
    assert_eq!(cycles[0].1, 3, "{cycles:?}");
}

#[test]
fn check_rejects_unknown_format() {
    let project = cli_common::fixture_project();
    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["check", "--format", "xml"])
        .assert()
        .failure()
        .code(2)
        .stdout("");
}

/// BT-5512: a flattened-provision diagnostic is recorded from the merged
/// diagnostic, so it keeps its real `code` and carries the "while flattening"
/// note in `notes` instead of folded into `message`.
#[test]
fn build_json_provision_diagnostic_has_code_and_separate_notes() {
    let project = cli_common::fixture_project();
    std::fs::write(
        project.path().join("src/Broken.bt"),
        "Protocol define: Broken\n  name -> String\n\n  probe -> Integer => 3 bogus\n",
    )
    .unwrap();
    std::fs::write(
        project.path().join("src/Alpha.bt"),
        "Object subclass: Alpha\n  uses: Broken\n  name -> String => \"alpha\"\n",
    )
    .unwrap();
    let (_, json, _) = run_json(project.path(), &["build", "--format", "json"]);
    let diag = json["diagnostics"]
        .as_array()
        .unwrap()
        .iter()
        .find(|d| d["file"].as_str().is_some_and(|f| f.ends_with("Broken.bt")))
        .unwrap_or_else(|| panic!("no provision diagnostic for Broken.bt in {json}"));
    assert!(diag["code"].is_string(), "code must not be null: {diag}");
    let message = diag["message"].as_str().unwrap();
    assert!(
        !message.contains("while flattening"),
        "note folded into message: {message}"
    );
    let notes = diag["notes"].as_array().expect("notes array");
    assert!(
        notes.iter().any(|n| n["message"]
            .as_str()
            .is_some_and(|m| m.contains("while flattening into Alpha"))),
        "notes: {notes:?}"
    );
}
