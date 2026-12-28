// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! JSON view models sent to the picker's frontend over Tauri's `invoke`/
//! event bridge. Kept separate from `beamtalk-desktop-broker`'s own types
//! (which deliberately don't derive `Serialize` — that crate has no reason
//! to know about JSON wire shapes for a UI it doesn't build) — this module
//! is the one place that translation happens.

use std::ffi::OsStr;
use std::path::Path;

use serde::Serialize;

use beamtalk_desktop_broker::discovery::WorkspaceSummary;
use beamtalk_desktop_broker::monitor::ConnectionState;
use beamtalk_desktop_broker::readiness::FailureReason;
use beamtalk_desktop_broker::search_path;
use beamtalk_desktop_shell::empty_state::PickerEmptyState;

#[derive(Debug, Clone, Serialize)]
pub struct WorkspaceView {
    pub id: String,
    pub name: String,
    pub project_path: Option<String>,
    pub alive: bool,
    pub attached: bool,
    /// Whether the id tells a person something the name doesn't.
    pub shows_id: bool,
    pub note: Option<String>,
}

/// The rows of the list, by name.
pub fn workspace_views(
    summaries: &[WorkspaceSummary],
    home: Option<&Path>,
    attached: impl Fn(&str) -> bool,
    note: impl Fn(&str) -> Option<String>,
) -> Vec<WorkspaceView> {
    let mut views: Vec<_> = summaries
        .iter()
        .map(|summary| {
            let name = summary.name();
            let same_name = summaries
                .iter()
                .filter(|other| other.name() == name)
                .count()
                > 1;
            WorkspaceView {
                shows_id: name != summary.id && (same_name || !is_generated_id(&summary.id)),
                project_path: summary
                    .project_path
                    .as_deref()
                    .map(|path| short(path, home)),
                alive: summary.alive,
                attached: attached(&summary.id),
                note: note(&summary.id),
                id: summary.id.clone(),
                name,
            }
        })
        .collect();
    views.sort_by_cached_key(|view| (view.name.to_lowercase(), view.id.clone()));
    views
}

/// Whether `id` looks like one that Beamtalk made up from the project's path
/// (`beamtalk_workspace::generate_workspace_id`), not a person.
fn is_generated_id(id: &str) -> bool {
    id.len() == 12 && id.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f'))
}

/// `path` with `~` for the person's home.
fn short(path: &Path, home: Option<&Path>) -> String {
    match home.and_then(|home| path.strip_prefix(home).ok()) {
        Some(below) => Path::new("~").join(below).display().to_string(),
        None => path.display().to_string(),
    }
}

#[derive(Debug, Clone, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum EmptyStateView {
    NotEmpty,
    CliFound { cli_path: String },
    CliMissing,
}

impl From<&PickerEmptyState> for EmptyStateView {
    fn from(state: &PickerEmptyState) -> Self {
        match state {
            PickerEmptyState::NotEmpty => Self::NotEmpty,
            PickerEmptyState::NoWorkspacesCliFound { cli_path } => Self::CliFound {
                cli_path: cli_path.display().to_string(),
            },
            PickerEmptyState::NoWorkspacesCliMissing => Self::CliMissing,
        }
    }
}

#[derive(Debug, Clone, Serialize)]
pub struct PickerView {
    pub workspaces: Vec<WorkspaceView>,
    pub empty_state: EmptyStateView,
    /// What to tell about programs that were not found.
    pub missing: Option<String>,
}

/// The sentence about programs that are not on `path`. The coding agent is not
/// among them: it is optional, and its panel says where it looked for it.
pub fn missing_programs(path: &OsStr, beamtalk_found: bool) -> Option<String> {
    let beamtalk = (!beamtalk_found).then_some("`beamtalk`");
    let erl = (!search_path::has_program(path, "erl")).then_some("`erl`");
    let names: Vec<_> = beamtalk.into_iter().chain(erl).collect();
    (!names.is_empty()).then(|| {
        format!(
            "{} not found: new workspaces and the coding agent need it. The app looks on your \
             login shell's PATH and in the usual places, once when it starts.",
            names.join(" and ")
        )
    })
}

/// JSON-friendly failure taxonomy, mirroring
/// `beamtalk_desktop_broker::readiness::FailureReason` (which doesn't derive
/// `Serialize` itself — see module docs above).
#[must_use]
pub fn failure_reason_str(reason: &FailureReason) -> String {
    match reason {
        FailureReason::EpmdAbsent => "epmd_absent".to_string(),
        FailureReason::BadCookie => "bad_cookie".to_string(),
        FailureReason::DeadWorkspace => "dead_workspace".to_string(),
        FailureReason::CookieUnreadable => "cookie_unreadable".to_string(),
        FailureReason::WorkspaceTooOld => "workspace_too_old".to_string(),
        FailureReason::LongNameTarget => "long_name_target".to_string(),
        FailureReason::ProtocolMismatch { .. } => "protocol_mismatch".to_string(),
        FailureReason::Unknown(s) => s.clone(),
    }
}

#[derive(Debug, Clone, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ConnectionStateView {
    Connected,
    Disconnected { reason: String },
    FrontUnreachable,
}

impl From<&ConnectionState> for ConnectionStateView {
    fn from(state: &ConnectionState) -> Self {
        match state {
            ConnectionState::Connected(_) => Self::Connected,
            ConnectionState::Disconnected(reason) => Self::Disconnected {
                reason: failure_reason_str(reason),
            },
            ConnectionState::FrontUnreachable => Self::FrontUnreachable,
        }
    }
}

#[derive(Debug, Clone, Serialize)]
pub struct ConnectionStateChangedEvent {
    pub workspace_id: String,
    pub state: ConnectionStateView,
}

#[derive(Debug, Clone, Serialize)]
pub struct AttachProgressEvent {
    pub workspace_id: String,
    pub stage: String,
}

#[derive(Debug, Clone, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum AttachOutcome {
    Opened,
    Focused,
    /// A concurrent attach for the same workspace was already in flight
    /// (`beamtalk_desktop_shell::attach::AttachDecision::AlreadyInFlight`) —
    /// nothing new happened; the frontend should keep showing a
    /// loading/probing state and let the next `list_workspaces` poll pick up
    /// the result once the in-flight attach resolves.
    AlreadyAttaching,
}

#[cfg(test)]
mod failure_reason_tests {
    use super::*;

    /// BT-5206: the readiness taxonomy reaches the shell's JSON by name, so a
    /// too-old workspace is not shown as an unknown reason.
    #[test]
    fn workspace_too_old_has_its_own_reason_string() {
        assert_eq!(
            failure_reason_str(&FailureReason::WorkspaceTooOld),
            "workspace_too_old"
        );
        assert_eq!(
            failure_reason_str(&FailureReason::DeadWorkspace),
            "dead_workspace"
        );
    }

    /// BT-5729: a long-named (TLS release) target keeps its own reason string.
    #[test]
    fn long_name_target_has_its_own_reason_string() {
        assert_eq!(
            failure_reason_str(&FailureReason::LongNameTarget),
            "long_name_target"
        );
    }
}

#[cfg(test)]
mod list_tests {
    use super::*;
    use std::path::PathBuf;

    fn rows(workspaces: &[(&str, &str)]) -> Vec<(String, bool, String)> {
        let summaries: Vec<_> = workspaces
            .iter()
            .map(|(id, path)| WorkspaceSummary {
                id: (*id).to_string(),
                project_path: Some(PathBuf::from(path)),
                node_name: String::new(),
                alive: true,
            })
            .collect();
        let home = Path::new("/Users/ada");
        workspace_views(&summaries, Some(home), |_| false, |_| None)
            .into_iter()
            .map(|view| (view.name, view.shows_id, view.project_path.unwrap()))
            .collect()
    }

    fn row(name: &str, shows_id: bool, path: &str) -> (String, bool, String) {
        (name.to_string(), shows_id, path.to_string())
    }

    #[test]
    fn an_id_is_shown_only_when_it_tells_something() {
        assert_eq!(
            rows(&[
                ("22df94a2ed03", "/Users/ada/src/shop"),
                ("staging", "/Users/ada/src/factory"),
                ("api", "/srv/api"),
            ]),
            [
                row("api", false, "/srv/api"),
                row("factory", true, "~/src/factory"),
                row("shop", false, "~/src/shop"),
            ]
        );
        assert_eq!(
            rows(&[("22df94a2ed03", "/a/shop"), ("b700c9da4da8", "/b/shop")]),
            [row("shop", true, "/a/shop"), row("shop", true, "/b/shop")]
        );
    }

    #[test]
    fn an_id_made_from_a_path_is_recognised() {
        let id = beamtalk_workspace::generate_workspace_id(&std::env::temp_dir()).unwrap();
        assert!(is_generated_id(&id), "{id}");
        assert!(!is_generated_id("staging"));
    }

    #[test]
    fn missing_programs_are_named() {
        let empty = tempfile::TempDir::new().unwrap();
        let path = empty.path().as_os_str();
        let both = missing_programs(path, false).unwrap();
        assert!(both.starts_with("`beamtalk` and `erl` not found"), "{both}");
        let erl = empty
            .path()
            .join(format!("erl{}", std::env::consts::EXE_SUFFIX));
        std::fs::write(erl, "").unwrap();
        assert_eq!(missing_programs(path, true), None);
    }
}
