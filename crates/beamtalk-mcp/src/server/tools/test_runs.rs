// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `test` and `test_result` tools (BT-7497).
//!
//! The workspace runs the tests and keeps what they found (`start-tests` and `test-runs` in
//! `docs/repl-protocol.md`). A tool call waits for the end of a run, but no longer than
//! `BEAMTALK_MCP_TEST_TIMEOUT`: then it tells what is known until now, and the agent asks again.

use std::collections::BTreeMap;
use std::sync::{Arc, Mutex, PoisonError};

use rmcp::{
    handler::server::wrapper::Parameters,
    model::{CallToolResult, ContentBlock},
    tool, tool_router,
};
use serde::Deserialize;

use super::super::params::{TestParams, TestResultParams};
use super::super::{
    BeamtalkMcp, InternalErr, MCP_OUTPUT_MODE, ToolTimer, check_response, error_result, fmt,
};
use crate::client::{ReplClient, test_request};
use crate::server::outputs::{Profile, TestOutcome, TestRun, TestRunState, TestStatus};

/// From this many tests on, those that passed are only counted.
const LIST_ALL_UP_TO: usize = 200;

/// The most tests that an answer lists of a run with more than [`LIST_ALL_UP_TO`].
const LIST_AT_MOST: usize = 100;

/// The runs that this server started and that end with it: their number, and the name under
/// which they are stopped.
#[derive(Clone, Default)]
pub(crate) struct OwnRuns(Arc<Mutex<BTreeMap<u64, String>>>);

impl OwnRuns {
    fn with<T>(&self, change: impl FnOnce(&mut BTreeMap<u64, String>) -> T) -> T {
        change(&mut self.0.lock().unwrap_or_else(PoisonError::into_inner))
    }
}

/// Stops a run when the tool call that waits for it is cancelled: that drops the call.
struct StopWhenCancelled {
    client: Arc<ReplClient>,
    /// `None` when nothing is to be stopped.
    run: Option<String>,
}

impl Drop for StopWhenCancelled {
    fn drop(&mut self) {
        if let Some(run) = self.run.take() {
            let client = Arc::clone(&self.client);
            tokio::spawn(async move {
                if let Err(e) = client.cancel_tests(&run).await {
                    tracing::warn!("couldn't stop the test run of a cancelled call: {e}");
                }
            });
        }
    }
}

/// A run as `start-tests` and `test-runs` tell it.
#[derive(Debug, Deserialize)]
struct KeptRun {
    number: u64,
    /// The name under which it is stopped.
    run: String,
    /// Its classes; `None` for all tests.
    of: Option<Vec<String>>,
    state: TestRunState,
    planned: u64,
    /// Why a failed run has no result.
    error: Option<String>,
    total: u64,
    failed: u64,
    duration: f64,
    /// The tests that have ended, as `test` answers them. A listed run has none.
    #[serde(default)]
    tests: Vec<TestOutcome>,
    #[serde(default)]
    passed: u64,
    #[serde(default)]
    skipped: u64,
    #[serde(default)]
    profile: Option<Profile>,
}

impl KeptRun {
    /// `412 of 812 tests ended, 3 failed, 120 s`
    fn progress(&self) -> String {
        format!(
            "{} of {} tests ended, {} failed, {:.0} s",
            self.total, self.planned, self.failed, self.duration
        )
    }
}

/// The `field` of a reply's `value`.
fn told<T: serde::de::DeserializeOwned>(
    response: &beamtalk_repl_protocol::ReplResponse,
    field: &str,
) -> Result<T, String> {
    let value = response
        .value
        .as_ref()
        .and_then(|value| value.get(field))
        .ok_or_else(|| "ERROR: the workspace returned no test results".to_string())?;
    T::deserialize(value)
        .map_err(|e| format!("ERROR: unexpected test results from the workspace ({e}): {value}"))
}

#[tool_router(router = test_runs_tool_router, vis = "pub(crate)")]
impl BeamtalkMcp {
    /// Run `BUnit` tests.
    #[tool(
        description = "Run BUnit tests of a class, of a file, or all. This runs the project's code. \
                       A long run goes on after the answer: then call test_result.",
        annotations(read_only_hint = false, destructive_hint = false),
        output_schema = rmcp::handler::server::common::schema_for_output::<TestRun>()
    )]
    pub(crate) async fn test(
        &self,
        Parameters(params): Parameters<TestParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let timer = ToolTimer::start_quiet("test");
        tracing::debug!(tool = "test", class = ?params.class, file = ?params.file, "tool invoked");
        if params.class.is_some() && params.file.is_some() {
            return Ok(error_result(
                "ERROR: 'class' and 'file' parameters are mutually exclusive".to_string(),
            ));
        }
        let file = match params.file.as_deref().map(|f| self.confine_path(f)) {
            Some(Err(e)) => return Ok(e),
            Some(Ok(f)) => Some(f),
            None => None,
        };
        let property = beamtalk_repl_protocol::PropertyOptions {
            seed: params.property_seed,
            cases: params.property_cases,
            replay: params.property_replay.clone(),
        };
        if property.replay.is_some() && (params.class.is_some() || file.is_some()) {
            return Ok(error_result(
                "ERROR: 'propertyReplay' runs the one test its token names: give no 'class' or 'file'"
                    .to_string(),
            ));
        }
        let request = test_request(
            params.class.as_deref(),
            file.as_deref(),
            params.profile,
            &property,
        );
        let run = format!("mcp-{}", beamtalk_repl_protocol::next_msg_id());
        let mut stop = StopWhenCancelled {
            client: Arc::clone(&self.client),
            run: (!params.keep_running).then(|| run.clone()),
        };
        let response = self
            .client
            .start_tests(&run, &request, params.keep_running)
            .await
            .internal_err()?;
        // An older workspace, and a release, keep no runs.
        if matches!(
            response.error_kind(),
            Some("unknown_op" | "release_mode_no_workspace")
        ) {
            stop.run = None;
            return self.test_in_one_request(&request, timer).await;
        }
        if response.is_error() {
            stop.run = None;
        }
        check_response!(response, "Test execution failed");
        let started: KeptRun = match told(&response, "test_run") {
            Ok(started) => started,
            Err(e) => return Ok(error_result(e)),
        };
        let already = started.run != run;
        if already {
            // Another call's run: it isn't this one's to stop.
            stop.run = None;
        } else if !params.keep_running {
            self.own_runs.with(|own| own.insert(started.number, run));
        }
        let mut result = self.wait_for_run(started.number, None, timer).await?;
        stop.run = None;
        if already {
            let note = format!(
                "These tests were running already, as run {}. No other run was started.",
                started.number
            );
            result.content.insert(0, ContentBlock::text(note));
        }
        Ok(result)
    }

    /// Wait for a test run that `test` started, or read what an ended one found.
    #[tool(
        description = "Wait for a test run that goes on, or read an ended one. Without run, list the \
                       last ones.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn test_result(
        &self,
        Parameters(params): Parameters<TestResultParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("test_result");
        if let Some(number) = params.run {
            // Cancelled, it stops the run if this server started it, as a cancelled `test` does.
            let mut stop = StopWhenCancelled {
                client: Arc::clone(&self.client),
                run: self.own_runs.with(|own| own.get(&number).cloned()),
            };
            let result = self
                .wait_for_run(number, params.tests_of.as_deref(), timer)
                .await;
            stop.run = None;
            return result;
        }
        if params.tests_of.is_some() {
            return Ok(error_result("ERROR: 'tests_of' needs the 'run'."));
        }
        let response = self.client.kept_test_runs().await.internal_err()?;
        check_response!(response, "Failed to list the test runs");
        let runs: Vec<KeptRun> = match told(&response, "test_runs") {
            Ok(runs) => runs,
            Err(e) => return Ok(error_result(e)),
        };
        if runs.is_empty() {
            return timer.ok_text("The workspace has run no tests yet.");
        }
        let lines: Vec<String> = runs
            .iter()
            .map(|run| {
                let of = match &run.of {
                    None => "all tests".to_string(),
                    Some(classes) => classes.join(", "),
                };
                format!(
                    "Run {}: {of}. {}, {}",
                    run.number,
                    run.state.title(),
                    run.progress()
                )
            })
            .collect();
        timer.ok_text(lines.join("\n"))
    }
}

impl BeamtalkMcp {
    /// The answer once the run `number` is over, or once the time to wait is.
    async fn wait_for_run(
        &self,
        number: u64,
        class: Option<&str>,
        mut timer: ToolTimer,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let response = self.client.wait_for_test_run(number).await.internal_err()?;
        check_response!(response, "Failed to read the test run");
        let run: KeptRun = match told(&response, "test_run") {
            Ok(run) => run,
            Err(e) => return Ok(error_result(e)),
        };
        if run.state != TestRunState::Running {
            self.own_runs.with(|own| own.remove(&number));
        }
        let why = run.error.as_deref().unwrap_or("Test execution failed");
        let why = fmt::format_diagnostic(&super::super::FmtDiagnostic::new(why), MCP_OUTPUT_MODE);
        if run.state == TestRunState::Failed && run.total == 0 {
            return Ok(error_result(why));
        }
        let heading = match run.state {
            TestRunState::Running => Some(format!(
                "Run {number} goes on: {}.\nCall 'test_result' with run {number} to wait for more, \
                 'interrupt' with run {number} to stop it.",
                run.progress()
            )),
            TestRunState::Stopped => Some(format!("Run {number} was stopped: {}.", run.progress())),
            TestRunState::Failed => Some(format!(
                "{why}\nRun {number} broke off: {}.",
                run.progress()
            )),
            TestRunState::Finished => None,
        };
        let mut results = TestRun {
            duration: run.duration,
            total: run.total,
            passed: run.passed,
            failed: run.failed,
            skipped: run.skipped,
            tests: run.tests,
            profile: run.profile,
            run: Some(number),
            state: Some(run.state),
            planned: Some(run.planned),
        };
        if let Some(class) = class
            && !results
                .tests
                .iter()
                .any(|test| test.class.as_deref() == Some(class))
        {
            return Ok(error_result(format!(
                "ERROR: Of {class}, no test has ended in run {number}."
            )));
        }
        let left_out = shorten(&mut results.tests, run.state, class);
        let mut result = test_answer(&results, run.state == TestRunState::Finished, &mut timer)?;
        if run.state == TestRunState::Failed {
            result.is_error = Some(true);
        }
        let notes = heading.into_iter().chain(left_out);
        for (at, note) in notes.enumerate() {
            result.content.insert(at, ContentBlock::text(note));
        }
        Ok(result)
    }

    /// Stop the run `number`, whoever started it.
    pub(in crate::server) async fn stop_test_run(
        &self,
        number: u64,
        mut timer: ToolTimer,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let response = self.client.kept_test_run(number).await.internal_err()?;
        check_response!(response, "Failed to read the test run");
        let run: KeptRun = match told(&response, "test_run") {
            Ok(run) => run,
            Err(e) => return Ok(error_result(e)),
        };
        if run.state != TestRunState::Running {
            return timer.ok_text(format!("Run {number} is over: {}.", run.progress()));
        }
        let response = self.client.cancel_tests(&run.run).await.internal_err()?;
        check_response!(response, "Failed to stop the test run");
        timer.ok_text(format!("Run {number} stopped: {}.", run.progress()))
    }

    /// Stop the runs that this server started and that may still go on. Whether one did.
    ///
    /// # Errors
    ///
    /// A run couldn't be stopped. The others are, and this one is tried again the next time.
    pub(crate) async fn stop_own_test_runs(&self) -> Result<bool, String> {
        let mut stopped = false;
        let mut problems = Vec::new();
        for (number, run) in self.own_runs.with(|own| own.clone()) {
            match self.stop_own_test_run(number, &run).await {
                Ok(ran) => {
                    self.own_runs.with(|own| own.remove(&number));
                    stopped = stopped || ran;
                }
                Err(e) => problems.push(format!("Run {number} couldn't be stopped: {e}")),
            }
        }
        if problems.is_empty() {
            Ok(stopped)
        } else {
            Err(problems.join("\n"))
        }
    }

    /// Stop one run. Whether it still went on.
    async fn stop_own_test_run(&self, number: u64, run: &str) -> Result<bool, String> {
        let read = self.client.kept_test_run(number).await;
        let response = read?;
        // A workspace that was started again doesn't know it.
        if response.is_error() {
            return Ok(false);
        }
        let kept: KeptRun = told(&response, "test_run")?;
        if kept.state != TestRunState::Running {
            return Ok(false);
        }
        let stop = self.client.cancel_tests(run).await;
        let response = stop?;
        if response.is_error() {
            return Err(response
                .error_message()
                .unwrap_or("Failed to stop the test run")
                .to_string());
        }
        Ok(true)
    }

    /// Run the tests of `request` on a workspace that keeps no runs.
    async fn test_in_one_request(
        &self,
        request: &serde_json::Value,
        mut timer: ToolTimer,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let response = self.client.run_tests(request).await.internal_err()?;
        check_response!(response, "Test execution failed");
        let Some(results) = response.results else {
            return Ok(error_result(
                "ERROR: the workspace returned no test results".to_string(),
            ));
        };
        match TestRun::deserialize(&results) {
            Ok(run) => test_answer(&run, true, &mut timer),
            Err(e) => Ok(error_result(format!(
                "ERROR: unexpected test results from the workspace ({e}): {results}"
            ))),
        }
    }
}

/// The run as the tool's `structuredContent` (its declared output schema) and, as the same JSON
/// document, its text (BT-5410). `over` says that it ran to its end: only then are failures an error.
fn test_answer(
    run: &TestRun,
    over: bool,
    timer: &mut ToolTimer,
) -> Result<CallToolResult, rmcp::ErrorData> {
    let structured = serde_json::to_value(run).internal_err()?;
    let text = fmt::format_test_result(&structured, MCP_OUTPUT_MODE);
    let mut result = if over && run.failed > 0 {
        error_result(format!("TEST FAILURES:\n{text}"))
    } else {
        timer.ok_text(text)?
    };
    result.structured_content = Some(structured);
    Ok(result)
}

/// Leave out of `tests` what makes an answer long and tells little. Says what is missing.
///
/// `class` asks for the tests of one class. Until a run is over, the tests that passed are only
/// counted.
fn shorten(
    tests: &mut Vec<TestOutcome>,
    state: TestRunState,
    class: Option<&str>,
) -> Option<String> {
    if let Some(class) = class {
        tests.retain(|test| test.class.as_deref() == Some(class));
        return None;
    }
    if state == TestRunState::Finished && tests.len() <= LIST_ALL_UP_TO {
        return None;
    }
    let all = tests.len();
    tests.retain(|test| test.status != TestStatus::Pass);
    let passed = all - tests.len();
    let others = tests.len();
    tests.truncate(LIST_AT_MOST);
    let mut notes = Vec::new();
    if passed > 0 {
        let tests = if passed == 1 { "test" } else { "tests" };
        notes.push(format!(
            "Counted, not listed: {passed} {tests} that passed."
        ));
    }
    if others > tests.len() {
        notes.push(format!(
            "Only the first {LIST_AT_MOST} of {others} other tests are listed."
        ));
    }
    if notes.is_empty() {
        return None;
    }
    notes
        .push("Call 'test_result' with 'run' and 'tests_of' for all tests of a class.".to_string());
    Some(notes.join(" "))
}
