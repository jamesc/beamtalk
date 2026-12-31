// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Structured output types: the `structuredContent` a tool returns, and the
//! `outputSchema` it declares (derived from the same type, so the two cannot
//! drift).
//!
//! The counterpart of `params.rs` for results. A tool with an output type
//! here decodes the workspace's reply into it, so what it returns is checked
//! against its schema on the way out: a reply of another shape is a tool
//! error, never `structuredContent` that fails the client's validation.

use rmcp::schemars;
use serde::{Deserialize, Serialize};

/// The `test` tool's result: counts, and one entry per test that ran
/// (BT-5410). Decoded from the `results` of the workspace's `test` /
/// `test-all` reply (`beamtalk_repl_protocol:encode_test_results/2`).
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct TestRun {
    /// Wall-clock seconds the run took.
    pub duration: f64,
    /// Number of tests that have ended.
    pub total: u64,
    /// Number of tests that passed.
    pub passed: u64,
    /// Number of tests that failed.
    pub failed: u64,
    /// Number of tests skipped.
    pub skipped: u64,
    /// One entry per test, in run order. `tools/test_runs.rs` says which are left out.
    pub tests: Vec<TestOutcome>,
    /// What the run cost, when it was started with `profile: true` (BT-6061).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub profile: Option<Profile>,
    /// The number under which the workspace keeps the run (BT-7497).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub run: Option<u64>,
    /// Whether the run is over, and how it ended.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub state: Option<TestRunState>,
    /// Number of tests that the run was started for.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub planned: Option<u64>,
    /// Where the tests run (BT-7485). None from an older workspace, which runs them in itself.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub program: Option<TestProgram>,
}

/// The program that a [`TestRun`] runs in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum TestProgram {
    /// One of its own, without the project's application.
    Own,
    /// The running one, the workspace.
    Running,
}

/// How far a [`TestRun`] is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum TestRunState {
    /// It goes on.
    Running,
    /// All its tests have ended.
    Finished,
    /// Someone stopped it, or the client that started it is gone.
    Stopped,
    /// It broke.
    Failed,
}

impl TestRunState {
    /// The state as a word to read.
    pub fn title(self) -> &'static str {
        match self {
            Self::Running => "Running",
            Self::Finished => "Finished",
            Self::Stopped => "Stopped",
            Self::Failed => "Failed",
        }
    }
}

/// A profile report (BT-6061): the wall time of what ran and the methods that
/// cost the most. The `profile` of a profiled [`TestRun`]; the `profile` tool's
/// [`ProfileRun`] adds the evaluated value.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct Profile {
    /// Wall time in milliseconds.
    pub wall_ms: f64,
    /// The most expensive `{class, selector}` pairs, by total time then call
    /// count, at most `top` of them.
    pub methods: Vec<MethodProfile>,
}

/// One `{class, selector}` of a [`Profile`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct MethodProfile {
    /// The class the method ran in.
    pub class: String,
    /// The method's selector.
    pub selector: String,
    /// How often it ran.
    pub calls: u64,
    /// Total time in microseconds.
    pub total_us: u64,
    /// Mean time per call in microseconds.
    pub mean_us: f64,
    /// Calls that raised or timed out.
    pub errors: u64,
}

/// The `profile` tool's result (BT-6061): the value of the expression, how long
/// it took, and the methods that cost the most while it ran.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct ProfileRun {
    /// What the expression answered, as the `evaluate` tool would show it.
    pub value: serde_json::Value,
    /// Wall time in milliseconds.
    pub wall_ms: f64,
    /// The most expensive `{class, selector}` pairs, by total time then call
    /// count.
    pub methods: Vec<MethodProfile>,
}

/// One test of a [`TestRun`].
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize, schemars::JsonSchema)]
pub struct TestOutcome {
    /// The `TestCase` subclass the test belongs to.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class: Option<String>,
    /// The test method's selector.
    pub name: String,
    /// How the test ended.
    pub status: TestStatus,
    /// The failure, for a test with status `fail`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,
    /// Why the test was skipped, for a test with status `skip`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<String>,
    /// Where a failed property test's property got to (ADR 0163 decision 3),
    /// as `beamtalk test --format json` reports it.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub property: Option<PropertyFailure>,
}

/// The `property` object of a failed property test: the same fields as the
/// `property` of `beamtalk test --format json` (`docs/cli-json-output.md`).
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, schemars::JsonSchema)]
#[serde(rename_all = "camelCase")]
pub struct PropertyFailure {
    /// `Class>>selector#k`: the test's k-th property.
    pub name: String,
    /// The case that failed, when known.
    pub case: Option<u64>,
    /// Whether shrinking accepted at least one smaller case.
    pub shrunk: bool,
    /// The replay token of the failing case, when there is one: pass it as
    /// `propertyReplay` to run that case again.
    pub token: Option<String>,
    /// How many shrink steps were accepted.
    pub shrink_steps: u64,
    /// The run's base seed.
    pub base_seed: u64,
}

/// How a test ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
pub enum TestStatus {
    /// The test passed.
    Pass,
    /// The test failed (see `error`).
    Fail,
    /// The test was skipped (see `reason`).
    Skip,
    /// The runtime reported a test of an unexpected shape.
    Unknown,
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A failed property test's `property` object decodes into a
    /// [`TestOutcome`] and goes out unchanged: the shared fixture that the
    /// CLI's `--format json` and the `test` op's wire entries are checked
    /// against too (`tests/conformance/property_object_conformance.json`).
    #[test]
    fn property_object_matches_the_shared_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/property_object_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(&path).expect("read the fixture"))
                .expect("the fixture is JSON");
        let cases = fixture["cases"].as_array().expect("cases");
        assert!(!cases.is_empty());
        for case in cases {
            let wire = serde_json::json!({
                "class": "PropTest",
                "name": "testProp",
                "status": "fail",
                "error": "property falsified",
                "property": case["property"],
            });
            let outcome: TestOutcome =
                serde_json::from_value(wire.clone()).unwrap_or_else(|e| panic!("{case}: {e}"));
            assert!(outcome.property.is_some(), "{}", case["name"]);
            assert_eq!(
                serde_json::to_value(&outcome).unwrap(),
                wire,
                "{}",
                case["name"]
            );
        }
    }
}
