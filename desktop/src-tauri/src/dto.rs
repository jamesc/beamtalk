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
use beamtalk_desktop_broker::ide_release::same_build;
use beamtalk_desktop_broker::monitor::ConnectionState;
use beamtalk_desktop_broker::readiness::FailureReason;
use beamtalk_desktop_broker::search_path;

/// A row of the list. `ui/list.js` draws it, and says what it needs of it.
#[expect(
    clippy::struct_excessive_bools,
    reason = "each is a fact of its own that the page reads by name"
)]
#[derive(Debug, Clone, Serialize)]
pub struct WorkspaceView {
    pub id: String,
    pub name: String,
    pub path: Option<String>,
    pub running: bool,
    /// Whether it is open in a window of this app.
    pub open: bool,
    /// Whether the id tells a person something the name doesn't.
    pub shows_id: bool,
    /// The version it runs, if it runs and says so.
    pub version: Option<VersionView>,
    /// When it was last open, in seconds since 1970.
    pub last_open: Option<u64>,
    /// While it runs: since when, in seconds since 1970.
    pub started: Option<u64>,
    /// Whether it stopped because nobody used it.
    pub stopped_idle: bool,
    /// While it runs, but the project's application doesn't: why, as far as known.
    pub no_application: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct VersionView {
    /// `0.12.0-dev`, or all of it where only the rest tells it from the app's.
    pub short: String,
    pub full: String,
    /// Whether it is another one than the app's IDE.
    pub differs: bool,
}

impl VersionView {
    /// The version `runs` of a workspace, seen from the app's IDE of version
    /// `ide`. An IDE that doesn't say its version differs from none.
    pub fn new(runs: &str, ide: Option<&str>) -> Self {
        let differs = ide.is_some_and(|ide| !same_build(ide, runs));
        let short = if differs && ide.is_some_and(|ide| release(ide) == release(runs)) {
            runs
        } else {
            release(runs)
        };
        Self {
            short: short.to_string(),
            full: runs.to_string(),
            differs,
        }
    }
}

/// A version without its commit: `0.12.0-dev` of `0.12.0-dev+abc1234`.
fn release(version: &str) -> &str {
    version
        .split_once('+')
        .map_or(version, |(before, _)| before)
}

/// Why a workspace of another version did not open.
pub fn refusal(runs: Option<&str>, ide: Option<&str>) -> String {
    let runs = runs.map_or_else(
        || "an older Beamtalk".to_string(),
        |runs| format!("Beamtalk {}", VersionView::new(runs, ide).short),
    );
    let needs = ide.map_or("another one", release);
    format!("Did not open: it runs {runs}, this app needs {needs}.")
}

/// What the list can offer in a row when something failed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Help {
    /// Open it again, and start only what doesn't run.
    Retry,
    Browser,
    Restart,
    Log,
}

/// What the list asks before a project stops.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct StopQuestion {
    pub title: String,
    pub message: String,
}

/// What failed in a row: a sentence, and what may help.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct Failure {
    pub message: String,
    pub helps: Vec<Help>,
}

impl Failure {
    pub fn new(message: String, helps: &[Help]) -> Self {
        Self {
            message,
            helps: helps.to_vec(),
        }
    }
}

/// The rows of the list, by name.
pub fn workspace_views(
    summaries: &[WorkspaceSummary],
    home: Option<&Path>,
    open: impl Fn(&str) -> bool,
    version: impl Fn(&WorkspaceSummary) -> Option<VersionView>,
    last_open: impl Fn(&WorkspaceSummary) -> Option<u64>,
) -> Vec<WorkspaceView> {
    let mut views: Vec<_> = summaries
        .iter()
        .map(|summary| {
            // Two copies of a project have one name, but the path beside it tells
            // them apart, unless their folders are called the same too.
            let folder = summary.folder();
            let same_folder = summaries
                .iter()
                .filter(|other| other.folder() == folder)
                .count()
                > 1;
            WorkspaceView {
                shows_id: folder != summary.id && (same_folder || !is_generated_id(&summary.id)),
                path: summary
                    .project_path
                    .as_deref()
                    .map(|path| short(path, home)),
                running: summary.alive,
                open: open(&summary.id),
                version: version(summary).filter(|_| summary.alive),
                last_open: last_open(summary),
                started: summary.started.filter(|_| summary.alive),
                stopped_idle: summary.stopped_idle,
                no_application: summary.no_application.clone().filter(|_| summary.alive),
                id: summary.id.clone(),
                name: summary.name(),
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
pub fn short(path: &Path, home: Option<&Path>) -> String {
    match home.and_then(|home| path.strip_prefix(home).ok()) {
        Some(below) => Path::new("~").join(below).display().to_string(),
        None => path.display().to_string(),
    }
}

#[derive(Debug, Clone, Serialize)]
pub struct PickerView {
    pub workspaces: Vec<WorkspaceView>,
    /// What to tell about programs that were not found.
    pub missing: Option<String>,
    /// The id of a project to open now, told once.
    pub wanted: Option<String>,
    /// The id of a project to put first in the list instead of opening it, because
    /// the person stopped it by hand; told once too.
    pub offered: Option<String>,
}

/// The sentence about programs that are not on `path`. The coding agent is not
/// among them: it is optional, and its panel says where it looked for it.
pub fn missing_programs(path: &OsStr, beamtalk_found: bool) -> Option<String> {
    let beamtalk = (!beamtalk_found).then_some("`beamtalk`");
    let erl = search_path::program(path, "erl")
        .is_none()
        .then_some("`erl`");
    let names: Vec<_> = beamtalk.into_iter().chain(erl).collect();
    (!names.is_empty()).then(|| {
        format!(
            "{} not found: starting a project and the coding agent need it. The app looks on your \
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
                version: None,
                last_active: None,
                started: None,
                stopped_idle: false,
                no_application: None,
            })
            .collect();
        let home = Path::new("/Users/ada");
        workspace_views(&summaries, Some(home), |_| false, |_| None, |_| None)
            .into_iter()
            .map(|view| {
                // Windows joins with its own separator.
                let path = view.path.unwrap().replace('\\', "/");
                (view.name, view.shows_id, path)
            })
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
    fn a_version_is_short_unless_that_hides_the_difference() {
        let view = |runs, ide| {
            let view = VersionView::new(runs, ide);
            (view.short, view.differs)
        };
        let ide = Some("0.12.0");
        assert_eq!(view("0.12.0", ide), ("0.12.0".into(), false));
        assert_eq!(
            view("0.12.0-dev+abc1234", ide),
            ("0.12.0-dev".into(), false)
        );
        assert_eq!(view("0.11.0", ide), ("0.11.0".into(), true));
        assert_eq!(view("0.11.0", None), ("0.11.0".into(), false));
        assert_eq!(
            view("0.12.0-dev+abc1234", Some("0.12.0-dev+def5678")),
            ("0.12.0-dev+abc1234".into(), true)
        );
    }

    #[test]
    fn a_refusal_names_both_versions() {
        assert_eq!(
            refusal(Some("0.11.0"), Some("0.12.0")),
            "Did not open: it runs Beamtalk 0.11.0, this app needs 0.12.0."
        );
        assert_eq!(
            refusal(None, Some("0.12.0")),
            "Did not open: it runs an older Beamtalk, this app needs 0.12.0."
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
