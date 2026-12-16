// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6330: `beamtalk check` reports the error a type alias change causes in a
//! module that uses the alias only as a field type, a method return type or a
//! generic superclass argument.
//!
//! `check` analyses every file afresh, so unlike the live workspace it has no
//! dependency index to miss; this pins that the whole-project path reports the
//! same error the workspace's re-check must (the live-workspace half is
//! `beamtalk_repl_alias_change_recheck_tests`, over the same sources).

use crate::cli_common;

use serde_json::Value;

/// Source of the module that must report the error, by scenario.
struct Scenario {
    name: &'static str,
    /// `(file name, source)` of the modules that stay unchanged.
    files: &'static [(&'static str, &'static str)],
    /// The file whose diagnostics are asserted.
    dependent: &'static str,
}

const SCENARIOS: &[Scenario] = &[
    Scenario {
        name: "field type only",
        files: &[(
            "Bt6330FieldUser.bt",
            "Value subclass: Bt6330FieldUser\n  field: n :: Bt6330Num\n  total => self.n abs\n",
        )],
        dependent: "Bt6330FieldUser.bt",
    },
    Scenario {
        name: "return type only",
        files: &[
            (
                "Bt6330Maker.bt",
                "Value subclass: Bt6330Maker\n  make -> Bt6330Num => self subclassResponsibility\n",
            ),
            (
                "Bt6330Caller.bt",
                "Value subclass: Bt6330Caller\n  run: m :: Bt6330Maker => m make abs\n",
            ),
        ],
        dependent: "Bt6330Caller.bt",
    },
    Scenario {
        name: "generic superclass argument only",
        files: &[(
            "Bt6330SuperUser.bt",
            "Bag(Bt6330Num) subclass: Bt6330SuperUser\n  total -> Object => super anyOne abs\n",
        )],
        dependent: "Bt6330SuperUser.bt",
    },
];

/// Run `beamtalk check --format json` in `dir`; the diagnostics reported for
/// files whose path ends with `file`.
fn check_diagnostics_for(dir: &std::path::Path, file: &str) -> Vec<Value> {
    let out = cli_common::beamtalk()
        .current_dir(dir)
        .args(["check", "--format", "json"])
        .output()
        .expect("run beamtalk check");
    let stdout = String::from_utf8_lossy(&out.stdout);
    let json: Value = serde_json::from_str(&stdout).unwrap_or_else(|e| {
        panic!(
            "check stdout is not JSON ({e}): {stdout}\nstderr: {}",
            String::from_utf8_lossy(&out.stderr)
        )
    });
    json["diagnostics"]
        .as_array()
        .expect("diagnostics array")
        .iter()
        .filter(|d| d["file"].as_str().is_some_and(|f| f.ends_with(file)))
        .cloned()
        .collect()
}

#[test]
fn check_reports_the_error_an_alias_change_causes_in_a_dependent() {
    for scenario in SCENARIOS {
        let project = cli_common::fixture_project();
        let src = project.path().join("src");
        for (name, source) in scenario.files {
            std::fs::write(src.join(name), source).unwrap();
        }
        // The alias is its own module, as it is when one package depends on
        // another module's alias.
        let alias_file = src.join("Bt6330Num.bt");

        std::fs::write(&alias_file, "type Bt6330Num = Integer\n").unwrap();
        let before = check_diagnostics_for(project.path(), scenario.dependent);
        assert!(
            before.is_empty(),
            "{}: `{}` is clean while the alias is Integer, got {before:?}",
            scenario.name,
            scenario.dependent
        );

        std::fs::write(&alias_file, "type Bt6330Num = String\n").unwrap();
        let after = check_diagnostics_for(project.path(), scenario.dependent);
        assert!(
            after
                .iter()
                .any(|d| d["message"].as_str().is_some_and(|m| m.contains("abs"))),
            "{}: `{}` must report `abs` is not understood once the alias is String, got {after:?}",
            scenario.name,
            scenario.dependent
        );
    }
}
