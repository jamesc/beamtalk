// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `test`, `test_result` and `interrupt` with a run that takes longer than an answer (BT-7497).

use std::sync::{Arc, Mutex};
use std::time::Duration;

use beamtalk_repl_protocol::test_support::Responder;
use rmcp::model::CallToolRequestParams;

use super::*;

/// The results of a run in which `passed` tests passed and then `failed` failed.
fn results(passed: u64, failed: u64) -> serde_json::Value {
    let test = |name: String, status: &str| serde_json::json!({"class": "CounterTest", "name": name, "status": status});
    let tests: Vec<_> = (0..passed)
        .map(|i| test(format!("testPass{i}"), "pass"))
        .chain((0..failed).map(|i| test(format!("testFail{i}"), "fail")))
        .collect();
    serde_json::json!({
        "duration": 120.4, "total": passed + failed, "passed": passed, "failed": failed,
        "skipped": 0, "tests": tests
    })
}

/// A workspace with one run, number 7, and what it was asked.
struct Workspace {
    /// It serves as long as this lives.
    _node: FakeRepl,
    mcp: BeamtalkMcp,
    run: Arc<Mutex<serde_json::Value>>,
    asked: Arc<Mutex<Vec<serde_json::Value>>>,
}

impl Workspace {
    /// The run is in `state` whenever the workspace is asked. One who waits for a run in the
    /// state `silent` gets no answer.
    async fn with(state: &'static str, results: serde_json::Value) -> Self {
        let run = Arc::new(Mutex::new(kept_run(
            7,
            &"theirs".into(),
            state,
            812,
            &results,
        )));
        let asked = Arc::new(Mutex::new(Vec::new()));
        let (row, log) = (Arc::clone(&run), Arc::clone(&asked));
        let (node, mcp) = fake_mcp_with_jobs(Box::new(move |req| {
            log.lock().unwrap().push(req.clone());
            let mut row = row.lock().unwrap();
            match req["op"].as_str().unwrap() {
                "start-tests" if row["slow_start"] == true => serde_json::json!({"id": "nobody"}),
                "start-tests" => {
                    let already = row["already"] == true;
                    if !already {
                        row["run"] = req["run"].clone();
                    }
                    serde_json::json!({"value": {"test_run": *row, "already": already}})
                }
                "test-runs" if req.get("number").is_none() => {
                    let mut listed = row.clone();
                    listed.as_object_mut().unwrap().remove("tests");
                    serde_json::json!({"value": {"test_runs": [listed]}})
                }
                "test-runs" if row["silent"] == true && req["wait"] != 0 => {
                    serde_json::json!({"id": "nobody"})
                }
                "test-runs" => serde_json::json!({"value": {"test_run": *row}}),
                "cancel-tests" if row["refuse_stop"] == true => serde_json::json!({
                    "status": ["done", "error"], "error": "not recorded",
                    "error_kind": "stop_not_recorded"
                }),
                "cancel-tests" if req["leave"] == true && row["wanted"] == true => {
                    serde_json::json!({"value": {"stopped": 0}})
                }
                "cancel-tests" => serde_json::json!({"value": {"stopped": 1}}),
                "interrupt" => serde_json::json!({}),
                op => panic!("unexpected op {op}"),
            }
        }))
        .await;
        Self {
            _node: node,
            mcp,
            run,
            asked,
        }
    }

    fn set(&self, field: &str, value: impl Into<serde_json::Value>) {
        self.run.lock().unwrap()[field] = value.into();
    }

    /// The names under which runs were stopped, or left.
    fn cancelled(&self) -> Vec<serde_json::Value> {
        let asked = self.asked.lock().unwrap();
        asked
            .iter()
            .filter(|req| req["op"] == "cancel-tests")
            .map(|req| req["run"].clone())
            .collect()
    }

    /// The name that `test` gave its run.
    fn started(&self) -> serde_json::Value {
        let asked = self.asked.lock().unwrap();
        let start = asked.iter().find(|req| req["op"] == "start-tests");
        start.expect("start-tests")["run"].clone()
    }

    async fn test(&self, keep_running: bool) -> CallToolResult {
        let params = TestParams {
            keep_running,
            ..TestParams::default()
        };
        self.mcp.test(Parameters(params)).await.unwrap()
    }

    async fn result(&self, run: Option<u64>, class: Option<&str>) -> CallToolResult {
        let tests_of = class.map(str::to_string);
        let params = TestResultParams { run, tests_of };
        self.mcp.test_result(Parameters(params)).await.unwrap()
    }

    async fn interrupt(&self, run: Option<u64>) -> CallToolResult {
        let params = InterruptParams { run };
        self.mcp.interrupt(Parameters(params)).await.unwrap()
    }
}

fn names(result: &CallToolResult) -> Vec<&str> {
    let tests = &result.structured_content.as_ref().unwrap()["tests"];
    let tests = tests.as_array().unwrap();
    tests.iter().map(|t| t["name"].as_str().unwrap()).collect()
}

#[tokio::test]
async fn a_long_run_tells_how_far_it_is_and_is_asked_again() {
    let workspace = Workspace::with("running", results(410, 2)).await;
    let early = workspace.test(false).await;
    assert_eq!(early.is_error, Some(false), "it is not over");
    let text = call_text(&early);
    assert!(
        text.starts_with(
            "Run 7 goes on: 412 of 812 tests ended, 2 failed, 120 s.\n\
             Call 'test_result' with run 7 to wait for more, 'interrupt' with run 7 to stop it.\n\
             Counted, not listed: 410 tests that passed."
        ),
        "{text}"
    );
    assert_eq!(names(&early), ["testFail0", "testFail1"]);
    let run = early.structured_content.as_ref().unwrap();
    assert_eq!(run["state"], "running");
    assert_eq!((&run["run"], &run["planned"]), (&7.into(), &812.into()));

    *workspace.run.lock().unwrap() =
        kept_run(7, &workspace.started(), "finished", 3, &results(2, 1));
    let end = workspace.result(Some(7), None).await;
    assert_eq!(end.is_error, Some(true));
    assert!(call_text(&end).starts_with("TEST FAILURES:\n"));
    assert_eq!(names(&end), ["testPass0", "testPass1", "testFail0"]);
    assert!(workspace.cancelled().is_empty());
}

#[tokio::test]
async fn a_big_run_lists_what_did_not_pass() {
    let workspace = Workspace::with("finished", results(300, 150)).await;
    let all = workspace.test(false).await;
    assert_eq!(names(&all).len(), 100);
    assert_eq!(names(&all)[0], "testFail0");
    let text = call_text(&all);
    assert!(
        text.starts_with(
            "Counted, not listed: 300 tests that passed. Only the first 100 of 150 other \
             tests are listed. Call 'test_result' with 'run' and 'tests_of' for all tests of a class."
        ),
        "{text}"
    );
    assert_eq!(all.structured_content.as_ref().unwrap()["failed"], 150);
    let class = workspace.result(Some(7), Some("CounterTest")).await;
    assert_eq!(names(&class).len(), 450);
    let other = workspace.result(Some(7), Some("OtherTest")).await;
    assert_eq!(other.is_error, Some(true));
    assert_eq!(
        call_text(&other),
        "ERROR: Of OtherTest, no test has ended in run 7."
    );
    let no_run = workspace.result(None, Some("CounterTest")).await;
    assert_eq!(no_run.is_error, Some(true));
}

#[tokio::test]
async fn tests_that_run_already_are_not_started_again() {
    let workspace = Workspace::with("running", results(1, 0)).await;
    workspace.set("already", true);
    let text = call_text(&workspace.test(false).await);
    assert!(
        text.starts_with("These tests were running already, as run 7. No other run was started.\n"),
        "{text}"
    );
    // Another client wants it too: this one only leaves it, under its own name.
    workspace.set("wanted", true);
    assert_eq!(
        call_text(&workspace.interrupt(None).await),
        "Run 7 goes on: another client wants it. 'interrupt' with run 7 stops it for all."
    );
    assert_eq!(workspace.cancelled(), [workspace.started()]);
    // Its number stops it for all.
    workspace.interrupt(Some(7)).await;
    assert_eq!(workspace.cancelled()[1..], ["theirs"]);
    let asked = workspace.asked.lock().unwrap();
    let leaves = asked.iter().filter(|req| req["op"] == "cancel-tests");
    let leaves: Vec<_> = leaves.map(|req| req["leave"] == true).collect();
    assert_eq!(leaves, [true, false]);
}

#[tokio::test]
async fn a_run_ends_with_the_connection_unless_the_agent_says_otherwise() {
    for keep_running in [false, true] {
        let workspace = Workspace::with("running", results(1, 0)).await;
        workspace.test(keep_running).await;
        let start = workspace.asked.lock().unwrap()[0].clone();
        assert_eq!(start["stop_with_connection"], !keep_running);
        // `interrupt` without a number stops what would end with the connection.
        workspace.interrupt(None).await;
        assert_eq!(workspace.cancelled().len(), usize::from(!keep_running));
    }
}

#[tokio::test]
async fn a_run_that_could_not_be_stopped_is_stopped_by_the_next_interrupt() {
    let workspace = Workspace::with("running", results(1, 0)).await;
    workspace.test(false).await;
    workspace.set("refuse_stop", true);
    let refused = workspace.interrupt(None).await;
    assert_eq!(refused.is_error, Some(true));
    assert_eq!(
        call_text(&refused),
        "ERROR: Run 7 couldn't be stopped: not recorded"
    );
    workspace.set("refuse_stop", false);
    assert_eq!(
        call_text(&workspace.interrupt(None).await),
        "Run 7 stopped."
    );
    assert_eq!(workspace.cancelled().len(), 2);
}

#[tokio::test]
async fn interrupt_says_when_a_run_is_over() {
    let workspace = Workspace::with("finished", results(1, 0)).await;
    let text = call_text(&workspace.interrupt(Some(7)).await);
    assert_eq!(
        text,
        "Run 7 is over: 1 of 812 tests ended, 0 failed, 120 s."
    );
    assert!(workspace.cancelled().is_empty());
}

#[tokio::test]
async fn a_stopped_and_a_failed_run_say_so() {
    let workspace = Workspace::with("stopped", results(1, 1)).await;
    let stopped = workspace.result(Some(7), None).await;
    assert_eq!(stopped.is_error, Some(false));
    let text = call_text(&stopped);
    assert!(
        text.starts_with("Run 7 was stopped: 2 of 812 tests ended, 1 failed, 120 s.\n"),
        "{text}"
    );
    workspace.set("state", "failed");
    workspace.set("error", "Test run failed: broken");
    let failed = workspace.result(Some(7), None).await;
    assert_eq!(failed.is_error, Some(true));
    let text = call_text(&failed);
    assert!(text.contains("Test run failed: broken"), "{text}");
    assert!(
        text.contains("\nRun 7 broke off: 2 of 812 tests ended, 1 failed, 120 s.\n"),
        "{text}"
    );
    assert_eq!(names(&failed), ["testFail0"]);
    let class = workspace.result(Some(7), Some("OtherTest")).await;
    assert!(call_text(&class).contains("Test run failed: broken"));

    // One that didn't begin has only its error.
    let none = Workspace::with("failed", results(0, 0)).await;
    none.set("error", "Test file not found: a.bt");
    let failed = none.result(Some(7), None).await;
    assert_eq!(failed.is_error, Some(true));
    assert!(call_text(&failed).contains("Test file not found: a.bt"));
    assert!(failed.structured_content.is_none());
}

#[tokio::test]
async fn the_last_runs_are_listed() {
    let workspace = Workspace::with("running", results(1, 1)).await;
    assert_eq!(
        call_text(&workspace.result(None, None).await),
        "Run 7: CounterTest. Running, 2 of 812 tests ended, 1 failed, 120 s"
    );
    workspace.set("of", serde_json::Value::Null);
    assert!(
        call_text(&workspace.result(None, None).await).starts_with("Run 7: all tests. Running")
    );
    let (_fake, mcp) = fake_mcp(respond_value(serde_json::json!({"test_runs": []}))).await;
    let none = mcp.test_result(Parameters(TestResultParams::default()));
    assert_eq!(
        call_text(&none.await.unwrap()),
        "The workspace has run no tests yet."
    );
}

/// Several agents can share one server. One that is stopped doesn't stop the run of another.
#[tokio::test]
async fn the_last_cancelled_call_stops_the_run() {
    let workspace = Workspace::with("running", results(1, 0)).await;
    workspace.set("silent", true);
    let waiting = |calls: usize| {
        let seen = workspace.asked.lock().unwrap();
        let waits = |req: &&serde_json::Value| req["op"] == "test-runs" && req["wait"] != 0;
        seen.iter().filter(waits).count() == calls
    };
    let call = |tool: &'static str| {
        let mcp = workspace.mcp.clone();
        tokio::spawn(async move {
            if tool == "test" {
                mcp.test(Parameters(TestParams::default())).await
            } else {
                let run = Some(7);
                let params = TestResultParams {
                    run,
                    tests_of: None,
                };
                mcp.test_result(Parameters(params)).await
            }
        })
    };
    let first = call("test");
    until(|| waiting(1)).await;
    workspace.set("already", true);
    let second = call("test");
    until(|| waiting(2)).await;
    let third = call("test_result");
    until(|| waiting(3)).await;
    // Two still wait, as many as asked for it.
    second.abort();
    assert!(second.await.is_err());
    // The next call is answered after a stop would have been sent.
    workspace.set("silent", false);
    workspace.result(None, None).await;
    assert!(workspace.cancelled().is_empty());
    first.abort();
    until(|| workspace.cancelled().len() == 1).await;
    third.abort();
    until(|| workspace.cancelled().len() == 2).await;
    assert_eq!(sorted(workspace.cancelled()), workspace.names_asked());
    // It isn't this server's any more, even if it goes on for another client.
    assert_eq!(
        call_text(&workspace.interrupt(None).await),
        "Interrupt sent"
    );
}

/// A run that `interrupt` left while calls wait for it is counted right when somebody asks for it
/// again: the calls that waited are still there.
#[tokio::test]
async fn a_run_that_is_left_knows_the_calls_that_wait() {
    let workspace = Workspace::with("running", results(1, 0)).await;
    workspace.set("silent", true);
    workspace.set("wanted", true);
    let call = || {
        let mcp = workspace.mcp.clone();
        tokio::spawn(async move { mcp.test(Parameters(TestParams::default())).await })
    };
    let waiting = |calls: usize| {
        let asked = workspace.asked.lock().unwrap();
        let waits = |req: &&serde_json::Value| req["op"] == "test-runs" && req["wait"] != 0;
        asked.iter().filter(waits).count() == calls
    };
    let first = call();
    until(|| waiting(1)).await;
    workspace.interrupt(None).await;
    assert_eq!(workspace.cancelled().len(), 1);
    workspace.set("already", true);
    let second = call();
    until(|| waiting(2)).await;
    // Two calls wait, and one name is left: that of the call that goes on.
    first.abort();
    assert!(first.await.is_err());
    workspace.set("silent", false);
    workspace.result(None, None).await;
    assert_eq!(workspace.cancelled().len(), 1);
    second.abort();
    until(|| workspace.cancelled().len() == 2).await;
    assert_eq!(sorted(workspace.cancelled()), workspace.names_asked());
}

/// A workspace that was started again numbers its runs from 1, and the runs of the connection
/// before are gone.
#[tokio::test]
async fn runs_of_an_earlier_connection_are_forgotten() {
    let before = fake_responder(Box::new(|req| match req["op"].as_str().unwrap() {
        op @ ("start-tests" | "test-runs") => {
            let run = kept_run(7, &"theirs".into(), "running", 812, &results(1, 0));
            let run = serde_json::json!({"test_run": run, "already": false});
            assert!(op == "start-tests" || req.get("number").is_some());
            serde_json::json!({"value": run})
        }
        op => panic!("unexpected op {op}"),
    }));
    let before: Responder = Box::new(move |req| {
        if req["op"] == "test-runs" && req.get("number").is_none() {
            vec![tokio_tungstenite::tungstenite::Message::Close(None)]
        } else {
            before(req)
        }
    });
    let after = fake_responder(Box::new(|req| match req["op"].as_str().unwrap() {
        "test-runs" => serde_json::json!({"value": {"test_runs": []}}),
        "interrupt" => serde_json::json!({}),
        op => panic!("unexpected op {op}"),
    }));
    let mode = || HandshakeMode::OkWithRequestJobs;
    let node = spawn_sequence("fake-session", vec![(mode(), before), (mode(), after)]).await;
    let client = ReplClient::connect(node.port, "test-cookie", None).await;
    let mcp = BeamtalkMcp::new(Arc::new(client.unwrap()), PathPolicy::Unconfined);

    mcp.test(Parameters(TestParams::default())).await.unwrap();
    let list = mcp.test_result(Parameters(TestResultParams::default()));
    let empty = "The workspace has run no tests yet.";
    assert_eq!(call_text(&list.await.unwrap()), empty);
    let interrupt = mcp.interrupt(Parameters(InterruptParams { run: None }));
    assert_eq!(call_text(&interrupt.await.unwrap()), "Interrupt sent");
}

#[tokio::test]
async fn the_agent_can_say_where_the_tests_run_and_is_told() {
    let workspace = Workspace::with("finished", results(1, 0)).await;
    workspace.set("program", "own");
    let result = workspace.test(false).await;
    assert_eq!(result.structured_content.unwrap()["program"], "own");
    let params: TestParams =
        serde_json::from_value(serde_json::json!({"program": "running"})).unwrap();
    workspace.mcp.test(Parameters(params)).await.unwrap();
    let asked = workspace.asked.lock().unwrap();
    let starts = asked.iter().filter(|req| req["op"] == "start-tests");
    let programs: Vec<_> = starts.map(|req| req.get("program").cloned()).collect();
    assert_eq!(programs, [None, Some("running".into())]);
}

/// A call leaves a run only for itself: not for an agent that asks again later, and not when it
/// doesn't know yet which run it gets.
#[tokio::test]
async fn a_cancelled_call_leaves_the_run_to_the_others() {
    let workspace = Workspace::with("running", results(1, 0)).await;
    workspace.test(false).await;
    let first = workspace.started();
    workspace.set("already", true);
    for (state, op, left) in [("slow_start", "start-tests", 1), ("silent", "test-runs", 2)] {
        workspace.set(state, true);
        let before = workspace.asked.lock().unwrap().len();
        let mcp = workspace.mcp.clone();
        let call = tokio::spawn(async move { mcp.test(Parameters(TestParams::default())).await });
        until(|| {
            let asked = workspace.asked.lock().unwrap();
            asked[before..].iter().any(|req| req["op"] == op)
        })
        .await;
        call.abort();
        until(|| workspace.cancelled().len() == left).await;
        workspace.set(state, false);
        if state == "slow_start" {
            assert!(!workspace.cancelled().contains(&first));
        }
    }
    // One name is left for the first agent, and `interrupt` leaves that too.
    assert_eq!(workspace.names_asked().len(), 3);
    workspace.interrupt(None).await;
    assert_eq!(sorted(workspace.cancelled()), workspace.names_asked());
}

fn sorted(mut names: Vec<serde_json::Value>) -> Vec<serde_json::Value> {
    names.sort_by_key(ToString::to_string);
    names
}

/// A client that is stopped cancels its call. That stops the run, whether `test` waits for it
/// or `test_result` does.
#[tokio::test]
async fn a_cancelled_call_stops_the_run_it_started() {
    use rmcp::model::{ClientRequest, Request};
    use rmcp::service::PeerRequestOptions;

    for keep_running in [false, true] {
        let workspace = Workspace::with("running", results(1, 0)).await;
        let (client, server) = serve(workspace.mcp.clone()).await;
        let mut calls = vec![("test", serde_json::json!({"keep_running": keep_running}))];
        if !keep_running {
            workspace.test(false).await;
            calls.push(("test_result", serde_json::json!({"run": 7})));
        }
        workspace.set("silent", true);
        for (tool, arguments) in calls {
            let before = workspace.cancelled().len();
            let asked = workspace.asked.lock().unwrap().len();
            let call = CallToolRequestParams::new(tool)
                .with_arguments(arguments.as_object().unwrap().clone());
            let call = client
                .send_cancellable_request(
                    ClientRequest::CallToolRequest(Request::new(call)),
                    PeerRequestOptions::no_options(),
                )
                .await
                .unwrap();
            until(|| {
                let seen = workspace.asked.lock().unwrap();
                seen[asked..]
                    .iter()
                    .any(|req| req["op"] == "test-runs" && req["wait"] != 0)
            })
            .await;
            call.cancel(None).await.unwrap();
            if keep_running {
                // The next call is answered after a stop would have been sent.
                workspace.set("silent", false);
                workspace.result(Some(7), None).await;
                assert!(workspace.cancelled().is_empty());
            } else {
                until(|| workspace.cancelled().len() > before).await;
            }
        }
        if !keep_running {
            assert_eq!(sorted(workspace.cancelled()), workspace.names_asked());
        }
        server.abort();
    }
}

impl Workspace {
    /// The names under which `test` asked for a run.
    fn names_asked(&self) -> Vec<serde_json::Value> {
        let asked = self.asked.lock().unwrap();
        let starts = asked.iter().filter(|req| req["op"] == "start-tests");
        sorted(starts.map(|req| req["run"].clone()).collect())
    }
}

async fn until(done: impl Fn() -> bool) {
    tokio::time::timeout(Duration::from_secs(10), async {
        while !done() {
            tokio::time::sleep(Duration::from_millis(5)).await;
        }
    })
    .await
    .expect("in time");
}

/// A workspace of an older version runs the tests in one request.
#[tokio::test]
async fn a_workspace_that_keeps_no_runs_still_runs_tests() {
    let (_fake, mcp) = fake_mcp(Box::new(|req| match req["op"].as_str() {
        Some("test") => {
            assert_eq!(req["class"], "CounterTest");
            serde_json::json!({"results": results(1, 0)})
        }
        op => serde_json::json!({
            "status": ["done", "error"], "error": format!("Unknown op {op:?}"),
            "error_kind": "unknown_op"
        }),
    }))
    .await;
    let class = Some("CounterTest".to_string());
    let params = TestParams {
        class,
        ..TestParams::default()
    };
    let run = mcp.test(Parameters(params)).await.unwrap();
    assert_eq!(names(&run), ["testPass0"]);
}
