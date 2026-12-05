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
    /// Number of tests run (`tests.len()`).
    pub total: u64,
    /// Number of tests that passed.
    pub passed: u64,
    /// Number of tests that failed.
    pub failed: u64,
    /// Number of tests skipped.
    pub skipped: u64,
    /// One entry per test, in run order.
    pub tests: Vec<TestOutcome>,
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
