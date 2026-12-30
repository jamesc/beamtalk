// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The server an MCP client talks to, also before there is a workspace (BT-7373).
//!
//! **DDD Context:** Language Service / Interactive Development
//!
//! The first start of a project compiles it, which can take minutes. A client
//! waits for `initialize` for less than that and then has no Beamtalk tools at
//! all. So [`StartingMcp`] answers `initialize` and `tools/list` at once and
//! connects behind that. A tool call waits for the connection, and says so if it
//! takes long, or why there is none. Only the tools that need no workspace
//! ([`OfflineTools`]) answer without one.

use std::pin::Pin;
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::Duration;

use beamtalk_workspace::application::{Application, ApplicationState};
use rmcp::handler::server::tool::ToolCallContext;
use rmcp::model::{CallToolRequestParams, CallToolResponse, ContentBlock, ServerConfig};
use rmcp::service::RequestContext;
use rmcp::{RoleServer, ServerHandler, tool_handler};
use tokio::sync::{Mutex, OwnedMutexGuard};

use super::{BeamtalkMcp, OfflineTools, PathPolicy, error_result, server_config};
use crate::client::ReplClient;

/// How long a tool call waits for the workspace. Clients give a call about a
/// minute, and an answer is better than none.
const PATIENCE: Duration = Duration::from_secs(45);

type Connecting = Pin<Box<dyn Future<Output = Result<Arc<ReplClient>, String>> + Send>>;

/// Whether there is a connection. While one is being made, the lock around it is held.
enum Slot {
    Idle,
    /// Why there is none, for the next call to tell.
    Failed(String),
    Ready(BeamtalkMcp),
}

/// [`BeamtalkMcp`], connected or not yet.
#[derive(Clone)]
pub struct StartingMcp {
    connect: Arc<dyn Fn() -> Connecting + Send + Sync>,
    offline: OfflineTools,
    patience: Duration,
    slot: Arc<Mutex<Slot>>,
    /// Whether a call has said that the project's application doesn't run.
    told: Arc<AtomicBool>,
}

impl StartingMcp {
    /// A server that begins to `connect` now, and again with the call after one
    /// that told of a failure.
    pub fn new(
        path_policy: PathPolicy,
        connect: impl Fn() -> Connecting + Send + Sync + 'static,
    ) -> Self {
        let server = Self {
            connect: Arc::new(connect),
            offline: OfflineTools {
                path_policy,
                client: None,
            },
            patience: PATIENCE,
            slot: Arc::new(Mutex::new(Slot::Idle)),
            told: Arc::default(),
        };
        if let Ok(slot) = Arc::clone(&server.slot).try_lock_owned() {
            server.begin(slot);
        }
        server
    }

    fn begin(&self, mut slot: OwnedMutexGuard<Slot>) {
        // Stays if the task panics, so that a waiting call doesn't begin again and again.
        *slot = Slot::Failed("the start ended unexpectedly.".to_string());
        let connecting = (self.connect)();
        let path_policy = self.offline.path_policy.clone();
        tokio::spawn(async move {
            *slot = match connecting.await {
                Ok(client) => Slot::Ready(BeamtalkMcp::new(client, path_policy)),
                Err(why) => {
                    tracing::error!("{why}");
                    Slot::Failed(why)
                }
            };
        });
    }

    async fn ready(&self) -> Result<BeamtalkMcp, String> {
        let deadline = tokio::time::Instant::now() + self.patience;
        loop {
            let Ok(mut slot) =
                tokio::time::timeout_at(deadline, Arc::clone(&self.slot).lock_owned()).await
            else {
                return Err(
                    "The workspace is still starting. The first start compiles the project, \
                     which can take minutes. Call again in a moment."
                        .to_string(),
                );
            };
            match std::mem::replace(&mut *slot, Slot::Idle) {
                Slot::Ready(server) => {
                    *slot = Slot::Ready(server.clone());
                    return Ok(server);
                }
                Slot::Failed(why) => {
                    return Err(format!(
                        "There is no workspace for this project: {why}\nOnce that is fixed, the \
                         next call tries again."
                    ));
                }
                Slot::Idle => self.begin(slot),
            }
        }
    }

    /// End the connection's session, if there is one (BT-5884).
    pub async fn close_session(&self) {
        let client = match self.slot.try_lock().as_deref() {
            Ok(Slot::Ready(server)) => Arc::clone(&server.client),
            _ => return,
        };
        client.close_session().await;
    }

    /// What to say beside the answer of `tool`: `describe` always tells how the
    /// application is, and otherwise the first call does.
    fn note(&self, server: &BeamtalkMcp, tool: &str) -> Option<String> {
        if self.told.load(Ordering::Relaxed) && tool != "describe" {
            return None;
        }
        let dir = beamtalk_workspace::workspace_dir(server.client.workspace_id()?).ok()?;
        let note = application_note(&Application::read(&dir)?)?;
        self.told.store(true, Ordering::Relaxed);
        Some(note)
    }
}

/// Whether a call of an offline tool wants what only the workspace has: `lint` with `unsaved`.
fn asks_the_workspace(request: &CallToolRequestParams) -> bool {
    let arguments = request.arguments.as_ref();
    arguments.and_then(|a| a.get("unsaved")) == Some(&serde_json::Value::Bool(true))
}

/// Why the project's application doesn't run, and what one can do; `None` if it
/// does, or is about to.
fn application_note(application: &Application) -> Option<String> {
    let why = match (application.state, &application.reason) {
        (ApplicationState::Running | ApplicationState::Starting, _) => return None,
        (ApplicationState::Failed, Some(reason)) => format!(": {reason}"),
        (ApplicationState::NotStarted, _) => ", as the project was opened without it.".to_string(),
        _ => ".".to_string(),
    };
    let next = if application.missing.is_empty() {
        "To start it, run in the project's folder: beamtalk run .".to_string()
    } else {
        format!(
            "To pass {} on, set it in a shell and run in the project's folder: beamtalk \
             workspace start --env {}",
            application.missing.join(", "),
            application.missing.join(" --env ")
        )
    };
    Some(format!(
        "Note: the project's application isn't running{why}\nIts code, tests and changes work \
         without it. {next}"
    ))
}

#[tool_handler(router = BeamtalkMcp::tool_router())]
impl ServerHandler for StartingMcp {
    fn get_info(&self) -> ServerConfig {
        server_config()
    }

    async fn call_tool(
        &self,
        request: CallToolRequestParams,
        context: RequestContext<RoleServer>,
    ) -> Result<CallToolResponse, rmcp::ErrorData> {
        // The call begins before it waits for the workspace (BT-7372).
        crate::client::in_tool_call(self.answer(request, context)).await
    }
}

impl StartingMcp {
    async fn answer(
        &self,
        request: CallToolRequestParams,
        context: RequestContext<RoleServer>,
    ) -> Result<CallToolResponse, rmcp::ErrorData> {
        let offline = OfflineTools::tool_router();
        if offline.has_route(&request.name) && !asks_the_workspace(&request) {
            let tool = request.name.to_string();
            let call = ToolCallContext::new(&self.offline, request, context);
            let mut response = offline.call(call).await?;
            if let CallToolResponse::Complete(result) = &mut response
                && let Ok(Slot::Ready(server)) = self.slot.try_lock().as_deref()
            {
                server.note_other_build(&tool, result);
            }
            return Ok(response);
        }
        let server = match self.ready().await {
            Ok(server) => server,
            Err(why) => return Ok(error_result(why).into()),
        };
        let tool = request.name.to_string();
        let mut response = server.call_tool(request, context).await?;
        if let CallToolResponse::Complete(result) = &mut response
            && let Some(note) = self.note(&server, &tool)
        {
            result.content.push(ContentBlock::text(note));
        }
        Ok(response)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::server::tests::{FakeRepl, call_text, respond_value, spawn_fake_repl};
    use rmcp::ServiceExt;
    use rmcp::service::RunningService;
    use std::sync::Mutex as StdMutex;

    /// Serves `server` in memory to an MCP client.
    async fn serve(server: StartingMcp) -> RunningService<rmcp::RoleClient, ()> {
        let (server_io, client_io) = tokio::io::duplex(1 << 20);
        tokio::spawn(async move {
            let _ = server.serve(server_io).await.unwrap().waiting().await;
        });
        ().serve(client_io).await.expect("MCP handshake")
    }

    async fn evaluate(client: &RunningService<rmcp::RoleClient, ()>) -> (Option<bool>, String) {
        let arguments = serde_json::json!({"code": "3 + 4"});
        let call = CallToolRequestParams::new("evaluate")
            .with_arguments(arguments.as_object().unwrap().clone());
        let result = client.call_tool(call).await.unwrap();
        (result.is_error, call_text(&result))
    }

    async fn repl() -> (FakeRepl, Arc<ReplClient>) {
        let fake = spawn_fake_repl(respond_value(7.into())).await;
        let client = ReplClient::connect(fake.port, "test-cookie", None)
            .await
            .unwrap();
        (fake, Arc::new(client))
    }

    #[tokio::test]
    async fn answers_the_client_before_there_is_a_workspace() {
        let (_fake, repl) = repl().await;
        let (started, wait) = tokio::sync::oneshot::channel::<()>();
        let wait = StdMutex::new(Some(wait));
        let mut server = StartingMcp::new(PathPolicy::Unconfined, move || {
            let wait = wait.lock().unwrap().take().expect("connects once");
            let repl = Arc::clone(&repl);
            Box::pin(async move {
                let _ = wait.await;
                Ok(repl)
            })
        });
        server.patience = Duration::from_millis(50);
        let client = serve(server).await;

        assert!(client.list_all_tools().await.unwrap().len() > 40);
        let (is_error, text) = evaluate(&client).await;
        assert_eq!(is_error, Some(true));
        assert!(text.contains("still starting"), "{text}");

        started.send(()).unwrap();
        let (is_error, text) = loop {
            let answer = evaluate(&client).await;
            if !answer.1.contains("still starting") {
                break answer;
            }
        };
        assert_eq!((is_error, text.as_str()), (Some(false), "7"));
    }

    #[tokio::test]
    async fn a_call_tells_why_there_is_no_workspace_and_the_next_one_tries_again() {
        let (_fake, repl) = repl().await;
        let outcomes = StdMutex::new(vec![Ok(repl), Err("src/shop.bt: no".to_string())]);
        let server = StartingMcp::new(PathPolicy::Unconfined, move || {
            let outcome = outcomes.lock().unwrap().pop().expect("connects twice");
            Box::pin(std::future::ready(outcome))
        });
        let client = serve(server).await;

        let (is_error, text) = evaluate(&client).await;
        assert_eq!(is_error, Some(true));
        assert!(
            text.contains("no workspace for this project: src/shop.bt: no"),
            "{text}"
        );
        assert_eq!(evaluate(&client).await, (Some(false), "7".to_string()));
    }

    /// The tools that need no workspace answer while it starts and when it can't, and
    /// refuse the same paths as with one.
    #[tokio::test]
    async fn some_tools_need_no_workspace() {
        let outside = tempfile::tempdir().unwrap();
        let project = tempfile::tempdir().unwrap();
        let file = project.path().join("shop.bt");
        std::fs::write(&file, "Object subclass: Shop\n  open => 1\n").unwrap();
        let root = beamtalk_core::paths::canonicalize(project.path()).unwrap();
        let policy = || PathPolicy::Confined(root.clone());

        let starting = StartingMcp::new(policy(), || Box::pin(std::future::pending()));
        let failed = StartingMcp::new(policy(), || {
            Box::pin(std::future::ready(Err("src/shop.bt: no".to_string())))
        });
        let (_fake, repl) = repl().await;
        let ready = StartingMcp::new(policy(), move || {
            Box::pin(std::future::ready(Ok(Arc::clone(&repl))))
        });

        for (state, server) in [("starting", starting), ("failed", failed), ("ready", ready)] {
            let client = serve(server).await;
            let call = async |tool: &'static str, arguments: serde_json::Value| {
                let call = CallToolRequestParams::new(tool)
                    .with_arguments(arguments.as_object().unwrap().clone());
                let answer = tokio::time::timeout(Duration::from_secs(20), client.call_tool(call));
                let result = answer.await.expect("answers without a workspace").unwrap();
                (result.is_error == Some(true), call_text(&result))
            };
            // With `unsaved`, `lint` needs one: it says so, and leaves no edit out unsaid.
            if state == "failed" {
                let unsaved = serde_json::json!({"path": file, "unsaved": true});
                let (is_error, text) = call("lint", unsaved).await;
                assert!(is_error && text.contains("no workspace"), "{text}");
            }
            for tool in ["lint", "diagnostic_summary"] {
                let (is_error, text) = call(tool, serde_json::json!({"path": file})).await;
                assert!(!is_error, "{state}: {tool}: {text}");
                for path in [outside.path().to_path_buf(), root.join("../")] {
                    let (is_error, text) = call(tool, serde_json::json!({"path": path})).await;
                    assert!(is_error, "{state}: {tool}: {text}");
                    assert!(text.contains("outside the project root"), "{text}");
                }
            }
            for tool in ["search_classes", "search_examples"] {
                let (is_error, text) = call(tool, serde_json::json!({"query": "actor"})).await;
                assert!(!is_error, "{state}: {tool}: {text}");
            }
        }
    }

    #[tokio::test]
    async fn a_start_that_panics_is_told_like_one_that_fails() {
        let server = StartingMcp::new(PathPolicy::Unconfined, || {
            Box::pin(async { panic!("a bug") })
        });
        let (is_error, text) = evaluate(&serve(server).await).await;
        assert_eq!(is_error, Some(true));
        assert!(text.contains("the start ended unexpectedly"), "{text}");
    }

    #[tokio::test]
    async fn a_call_began_when_the_client_made_it() {
        crate::client::in_tool_call(async {
            let made = crate::client::call_began();
            tokio::time::sleep(Duration::from_millis(5)).await; // sleep: a later clock
            crate::client::in_tool_call(async {
                assert_eq!(crate::client::call_began(), made);
            })
            .await;
        })
        .await;
    }

    #[test]
    fn the_note_says_what_is_missing_and_how_to_pass_it_on() {
        let mut application = Application {
            state: ApplicationState::Failed,
            reason: Some("SHOP_DB is not set".to_string()),
            has_report: true,
            unset: vec!["SHOP_DB".to_string(), "HTTP".to_string()],
            missing: vec!["SHOP_DB".to_string(), "SHOP_KEY".to_string()],
        };
        let note = application_note(&application).unwrap();
        assert!(
            note.contains("isn't running: SHOP_DB is not set\n"),
            "{note}"
        );
        assert!(
            note.contains("workspace start --env SHOP_DB --env SHOP_KEY"),
            "{note}"
        );
        assert!(!note.contains("HTTP"), "{note}");

        application.missing.clear();
        let note = application_note(&application).unwrap();
        assert!(note.ends_with("beamtalk run ."), "{note}");

        application.state = ApplicationState::Running;
        assert_eq!(application_note(&application), None);
    }
}
