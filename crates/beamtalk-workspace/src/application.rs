// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! How the project's application is in its workspace (BT-7373).
//!
//! **DDD Context:** CLI (shared leaf)
//!
//! A workspace goes on when the application of its project doesn't start.
//! `beamtalk_workspace_application` (Erlang) says how it went in
//! `application.json` in the workspace's directory. This reads the file only
//! and never talks to the node. An application that ended by itself after a
//! good start is still `Running` here; the node knows better (the `info`
//! operation).

use std::path::Path;

use serde_json::Value;

/// The file the node writes into its workspace directory.
pub const APPLICATION_FILE: &str = "application.json";

/// How the application is.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ApplicationState {
    /// Its start has begun and not ended.
    Starting,
    /// It runs.
    Running,
    /// It ran and has ended.
    Stopped,
    /// It did not start.
    Failed,
    /// Somebody asked for the workspace without it.
    NotStarted,
}

/// What the node says about the application of its project.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Application {
    /// How it is.
    pub state: ApplicationState,
    /// Why it doesn't run, in one line.
    pub reason: Option<String>,
    /// Whether it reported anything. The report is in `startup.log`, too.
    pub has_report: bool,
    /// The words of its report that could name an environment variable the
    /// node doesn't have. `HTTP` is one, too.
    pub unset: Vec<String>,
    /// Those of them the report says are missing.
    pub missing: Vec<String>,
}

impl Application {
    /// The application as `document` has it: the file, or `application` in the
    /// reply to `info`. `None` if the project has none.
    #[must_use]
    pub fn from_json(document: &Value) -> Option<Self> {
        let state = match document.get("state")?.as_str()? {
            "starting" => ApplicationState::Starting,
            "running" => ApplicationState::Running,
            "stopped" => ApplicationState::Stopped,
            "failed" => ApplicationState::Failed,
            "not_started" => ApplicationState::NotStarted,
            _ => return None,
        };
        let names = |key: &str| {
            let names = document.get(key).and_then(Value::as_array);
            names
                .into_iter()
                .flatten()
                .filter_map(|name| Some(name.as_str()?.to_string()))
                .collect()
        };
        Some(Self {
            state,
            reason: document
                .get("reason")
                .and_then(Value::as_str)
                .map(str::to_string),
            has_report: document.get("report").is_some_and(Value::is_string),
            unset: names("unset"),
            missing: names("missing"),
        })
    }

    /// The application in the workspace whose directory is `workspace_dir`, as
    /// its last run wrote it. `None` if the project has none, or that run said
    /// nothing.
    #[must_use]
    pub fn read(workspace_dir: &Path) -> Option<Self> {
        let content = std::fs::read(workspace_dir.join(APPLICATION_FILE)).ok()?;
        let document: Value = serde_json::from_slice(&content).ok()?;
        let pid = std::fs::read_to_string(workspace_dir.join("pid")).ok()?;
        let wrote = document.get("pid")?.as_u64()?;
        (pid.trim().parse() == Ok(wrote))
            .then(|| Self::from_json(&document))
            .flatten()
    }

    /// Whether it is known not to run.
    #[must_use]
    pub fn is_down(&self) -> bool {
        matches!(
            self.state,
            ApplicationState::Stopped | ApplicationState::Failed | ApplicationState::NotStarted
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn read(application: &str, pid: &str) -> Option<Application> {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join(APPLICATION_FILE), application).unwrap();
        std::fs::write(dir.path().join("pid"), pid).unwrap();
        Application::read(dir.path())
    }

    #[test]
    fn a_failed_application_has_its_reason() {
        let found = read(
            r#"{"state":"failed","name":"shop","reason":"SHOP_DB is not set","report":"…",
                "unset":["HTTP","SHOP_DB"],"missing":["SHOP_DB"],"pid":7}"#,
            "7\n",
        )
        .unwrap();
        assert!(found.is_down());
        assert!(found.has_report);
        assert_eq!(found.reason.as_deref(), Some("SHOP_DB is not set"));
        assert_eq!(found.unset, ["HTTP", "SHOP_DB"]);
        assert_eq!(found.missing, ["SHOP_DB"]);
    }

    #[test]
    fn what_an_earlier_run_wrote_says_nothing() {
        assert_eq!(read(r#"{"state":"failed","pid":7}"#, "8"), None);
    }

    #[test]
    fn a_project_without_an_application_has_none() {
        let none = r#"{"state":"none","name":null,"reason":null,"unset":[],"pid":7}"#;
        assert_eq!(read(none, "7"), None);
        assert_eq!(read("half a fi", "7"), None);
    }

    #[test]
    fn one_that_starts_or_runs_is_not_down() {
        for state in ["starting", "running"] {
            let found = read(&format!(r#"{{"state":"{state}","pid":7}}"#), "7").unwrap();
            assert!(!found.is_down(), "{state}");
        }
    }
}
