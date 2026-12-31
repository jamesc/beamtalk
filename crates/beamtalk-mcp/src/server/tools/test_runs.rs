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
use crate::server::outputs::{
    Profile, TestOutcome, TestProgram, TestRun, TestRunState, TestStatus,
};

/// From this many tests on, those that passed are only counted.
const LIST_ALL_UP_TO: usize = 200;

/// The most tests that an answer lists of a run with more than [`LIST_ALL_UP_TO`].
const LIST_AT_MOST: usize = 100;

/// The runs that this server asked for and that end with it, unless another client wants them too,
/// by their number.
///
/// They ended with the connection when the client had to connect again, and a workspace that was
/// started again gives their numbers to other runs. So the entries are only those of the last
/// connection ([`Kept::connection`]).
#[derive(Clone)]
pub(crate) struct OwnRuns {
    client: Arc<ReplClient>,
    kept: Arc<Mutex<Kept>>,
}

#[derive(Default)]
struct Kept {
    /// Which connection the runs were asked for on ([`ReplClient::reconnects`]).
    connection: u64,
    runs: BTreeMap<u64, OwnRun>,
}

#[derive(Default)]
struct OwnRun {
    /// The names under which this server asked for it and hasn't left it yet, one for each `test`.
    /// The run ends with the last of them. It doesn't matter which name goes for which call.
    asked: Vec<String>,
    /// The tool calls that wait for it now.
    waiting: usize,
}

impl OwnRuns {
    pub(crate) fn new(client: Arc<ReplClient>) -> Self {
        Self {
            client,
            kept: Arc::default(),
        }
    }

    fn kept<T>(&self, change: impl FnOnce(&mut Kept) -> T) -> T {
        let mut kept = self.kept.lock().unwrap_or_else(PoisonError::into_inner);
        let connection = self.client.reconnects();
        if kept.connection != connection {
            *kept = Kept {
                connection,
                runs: BTreeMap::new(),
            };
        }
        change(&mut kept)
    }

    fn with<T>(&self, change: impl FnOnce(&mut BTreeMap<u64, OwnRun>) -> T) -> T {
        self.kept(|kept| change(&mut kept.runs))
    }

    /// One call less waits for `run`. `None` if that is of an earlier connection.
    fn waits_no_more<T>(
        &self,
        run: WaitedFor,
        then: impl FnOnce(&mut OwnRun) -> Option<T>,
    ) -> Option<T> {
        self.kept(|kept| {
            if kept.connection != run.connection {
                return None;
            }
            let entry = kept.runs.get_mut(&run.number)?;
            entry.waiting = entry.waiting.saturating_sub(1);
            let answer = then(entry);
            if entry.is_unused() {
                kept.runs.remove(&run.number);
            }
            answer
        })
    }

    fn asked(&self, number: u64, run: String) {
        self.with(|own| own.entry(number).or_default().asked.push(run));
    }

    /// `run` has left the run `number`.
    fn left(&self, number: u64, run: &str) {
        self.with(|own| {
            if let Some(entry) = own.get_mut(&number) {
                entry.asked.retain(|name| name != run);
                if entry.is_unused() {
                    own.remove(&number);
                }
            }
        });
    }
}

impl OwnRun {
    /// A call that waits still counts when it ends, so its entry stays until then.
    fn is_unused(&self) -> bool {
        self.asked.is_empty() && self.waiting == 0
    }
}

/// The run that a call waits for.
#[derive(Clone, Copy)]
struct WaitedFor {
    connection: u64,
    number: u64,
}

/// Leaves a run when the tool call that waits for it is cancelled: that drops the call.
struct StopWhenCancelled {
    own_runs: OwnRuns,
    /// The name under which the call asks for a run, while it doesn't know its number.
    asked: Option<String>,
    /// The run that the call waits for.
    waited_for: Option<WaitedFor>,
}

impl StopWhenCancelled {
    /// The call waits for the run `number` now. That does nothing if it isn't this server's.
    fn waits_for(&mut self, number: u64) {
        self.asked = None;
        self.own_runs.kept(|kept| {
            if let Some(own) = kept.runs.get_mut(&number) {
                own.waiting += 1;
                self.waited_for = Some(WaitedFor {
                    connection: kept.connection,
                    number,
                });
            }
        });
    }

    /// The call was answered: the agent still wants a run that goes on.
    fn answered(&mut self) {
        self.asked = None;
        if let Some(run) = self.waited_for.take() {
            self.own_runs.waits_no_more(run, |_| None::<()>);
        }
    }

    /// The call was cancelled. The name to leave its run under, unless the calls that still wait
    /// need all that are there.
    fn cancelled(&mut self) -> Option<(Option<u64>, String)> {
        if let Some(run) = self.asked.take() {
            return Some((None, run));
        }
        let waited_for = self.waited_for.take()?;
        self.own_runs.waits_no_more(waited_for, |entry| {
            if entry.asked.len() <= entry.waiting {
                return None;
            }
            Some((Some(waited_for.number), entry.asked.pop()?))
        })
    }
}

impl Drop for StopWhenCancelled {
    fn drop(&mut self) {
        let Some((number, run)) = self.cancelled() else {
            return;
        };
        let own_runs = self.own_runs.clone();
        tokio::spawn(async move {
            let problem = match own_runs.client.leave_tests(&run).await {
                Ok(response) if response.is_error() => response.error_message().map(str::to_string),
                Ok(_) => return,
                Err(e) => Some(e),
            };
            let problem = problem.unwrap_or_default();
            tracing::warn!("couldn't stop the test run of a cancelled call: {problem}");
            // `interrupt` tries again.
            if let Some(number) = number {
                own_runs.asked(number, run);
            }
        });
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
    #[serde(default)]
    program: Option<TestProgram>,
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
        description = "Run BUnit tests of a class, a file, or all. This runs the project's code. \
                       A long run goes on: then call test_result.",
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
        let mut request = test_request(
            params.class.as_deref(),
            file.as_deref(),
            params.profile,
            &property,
        );
        if let Some(program) = params.program {
            request["program"] = serde_json::to_value(program).internal_err()?;
        }
        let run = format!("mcp-{}", beamtalk_repl_protocol::next_msg_id());
        let mut stop = StopWhenCancelled {
            own_runs: self.own_runs.clone(),
            asked: (!params.keep_running).then(|| run.clone()),
            waited_for: None,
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
            stop.asked = None;
            return self.test_in_one_request(&request, timer).await;
        }
        if response.is_error() {
            stop.asked = None;
        }
        check_response!(response, "Test execution failed");
        let started: KeptRun = match told(&response, "test_run") {
            Ok(started) => started,
            Err(e) => return Ok(error_result(e)),
        };
        let already = started.run != run;
        // One that was running already ends with this server as well if nobody else wants it.
        if !params.keep_running {
            self.own_runs.asked(started.number, run);
            stop.waits_for(started.number);
        }
        let result = self.wait_for_run(started.number, None, timer).await;
        stop.answered();
        let mut result = result?;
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
        description = "Wait for a test run, or read an ended one. Without run, list the \
                       last ones.",
        annotations(read_only_hint = true)
    )]
    pub(crate) async fn test_result(
        &self,
        Parameters(params): Parameters<TestResultParams>,
    ) -> Result<CallToolResult, rmcp::ErrorData> {
        let mut timer = ToolTimer::start("test_result");
        if let Some(number) = params.run {
            // Cancelled, it leaves the run if this server asked for it, as a cancelled `test` does.
            let mut stop = StopWhenCancelled {
                own_runs: self.own_runs.clone(),
                asked: None,
                waited_for: None,
            };
            stop.waits_for(number);
            let result = self
                .wait_for_run(number, params.tests_of.as_deref(), timer)
                .await;
            stop.answered();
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
            program: run.program,
        };
        if let Some(class) = class
            && !results
                .tests
                .iter()
                .any(|test| test.class.as_deref() == Some(class))
        {
            let mut message = format!("ERROR: Of {class}, no test has ended in run {number}.");
            if run.state == TestRunState::Failed {
                message = format!("{message}\n{why}");
            }
            return Ok(error_result(message));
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

    /// Leave the runs that this server asked for and that may still go on. Says what became of
    /// those that weren't over.
    ///
    /// # Errors
    ///
    /// A run couldn't be stopped. The others are, and this one is tried again the next time.
    pub(crate) async fn stop_own_test_runs(&self) -> Result<Vec<String>, String> {
        let mut told_of = Vec::new();
        let mut problems = Vec::new();
        let own: Vec<_> = self
            .own_runs
            .with(|own| own.iter().map(|(n, own)| (*n, own.asked.clone())).collect());
        for (number, asked) in own {
            match self.leave_run(number, &asked).await {
                Ok(true) => told_of.push(format!("Run {number} stopped.")),
                Ok(false) if self.goes_on(number).await => told_of.push(format!(
                    "Run {number} goes on: another client wants it. 'interrupt' with run \
                     {number} stops it for all."
                )),
                Ok(false) => {}
                Err(problem) => {
                    problems.push(format!("Run {number} couldn't be stopped: {problem}"));
                }
            }
        }
        if problems.is_empty() {
            Ok(told_of)
        } else {
            told_of.append(&mut problems);
            Err(told_of.join("\n"))
        }
    }

    /// Leave the run `number` under all the names in `asked`. Whether that stopped it.
    async fn leave_run(&self, number: u64, asked: &[String]) -> Result<bool, String> {
        let mut stopped = false;
        for run in asked {
            let response = self.client.leave_tests(run).await?;
            if response.is_error() {
                let problem = response.error_message();
                return Err(problem.unwrap_or("Failed to stop the test run").to_string());
            }
            self.own_runs.left(number, run);
            stopped = stopped || told(&response, "stopped").is_ok_and(|n: u64| n > 0);
        }
        Ok(stopped)
    }

    async fn goes_on(&self, number: u64) -> bool {
        let Ok(response) = self.client.kept_test_run(number).await else {
            return false;
        };
        told(&response, "test_run").is_ok_and(|run: KeptRun| run.state == TestRunState::Running)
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
