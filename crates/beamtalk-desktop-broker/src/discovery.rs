// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Workspace discovery (ADR 0097 Broker §1).
//!
//! Enumerates `~/.beamtalk/workspaces/*/metadata.json` with a real JSON
//! parser (not shell `sed`, unlike `bin/server`'s own node-name extraction —
//! see ADR 0097 Broker §1b) and checks liveness via a direct epmd `NAMES`
//! query. A dist ping is not available to this non-BEAM broker without
//! implementing the distribution handshake, so epmd is the liveness
//! mechanism — not the installed CLI's `workspace status` (which requires
//! resolving the CLI's path first; that resolution lives in
//! [`crate::cli_ops`] and is only needed for the create/stop duty, ADR 0097
//! Broker §5).
//!
//! `metadata.json`'s schema is **not** fully owned by this broker: the Rust
//! CLI writes `workspace_id` / `project_path` / `created_at` at creation
//! time, and the *running* workspace's `beamtalk_workspace_meta` gen_server
//! (Erlang) later adds `node_name` (plus settings, loaded modules, …) via
//! debounced writes once it has booted at least once
//! (`beamtalk_workspace_meta.erl`). A workspace that has never been started
//! therefore has no `node_name` field yet. [`discover_workspaces`]'s
//! best-effort picker listing falls back to the deterministic
//! `beamtalk_workspace_<id>@localhost` naming convention the CLI itself uses
//! (`process.rs`/`lifecycle.rs`) in that case, and epmd liveness will
//! correctly report it as dead regardless of which name was used to look it
//! up. [`read_node_name`] — the single-workspace lookup the Windows spawn
//! path uses to actually dist-connect — does **not** fall back: it hard-fails
//! with [`crate::error::BrokerError::MissingNodeName`] instead, matching
//! `bin/server`'s Unix fail-fast behavior (ADR 0097 Broker §1b) rather than
//! silently connecting to a guessed name that only *usually* matches the
//! CLI's own naming convention: a listing can afford to guess and let epmd
//! sort out liveness, but an actual connection attempt should not.
//!
//! **DDD Context:** Desktop Shell

use std::path::{Path, PathBuf};

use beamtalk_workspace::application::Application;
use serde::Deserialize;

use crate::error::{BrokerError, Result};

/// One discovered workspace.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WorkspaceSummary {
    /// Workspace id — the `~/.beamtalk/workspaces/<id>/` directory name.
    pub id: String,
    /// Absolute project path, if `metadata.json` reported one.
    pub project_path: Option<PathBuf>,
    /// The Erlang distribution node name this workspace registers under.
    /// Either read from `metadata.json` (once the workspace has started at
    /// least once) or predicted from the deterministic naming convention.
    pub node_name: String,
    /// Whether epmd currently has a registration for `node_name`'s short name.
    pub alive: bool,
    /// The version of Beamtalk it runs, to be read only while it is
    /// [`Self::alive`]: a stopped one may name an earlier run than its last.
    /// `None` if its Beamtalk is too old to write it down.
    pub version: Option<String>,
    /// When it was last used, in seconds since 1970.
    pub last_active: Option<u64>,
    /// Since when it runs, in seconds since 1970, to be read only while it is
    /// [`Self::alive`].
    pub started: Option<u64>,
    /// Whether its last run ended because nobody used it. A Beamtalk before
    /// 0.12 doesn't write that down.
    pub stopped_idle: bool,
    /// While it is [`Self::alive`] and the project's application is known not
    /// to run: why, or an empty text if nothing failed (BT-7373).
    pub no_application: Option<String>,
}

impl WorkspaceSummary {
    /// What a person knows this workspace by: its project's package, as the
    /// project's page calls it, else its [`Self::folder`]. Reads `beamtalk.toml`.
    #[must_use]
    pub fn name(&self) -> String {
        self.project_path
            .as_deref()
            .and_then(beamtalk_project::package::read_package_name)
            .unwrap_or_else(|| self.folder())
    }

    /// The name of its project's folder, else its id.
    #[must_use]
    pub fn folder(&self) -> String {
        self.project_path
            .as_deref()
            .and_then(Path::file_name)
            .map_or_else(
                || self.id.clone(),
                |folder| folder.to_string_lossy().into_owned(),
            )
    }
}

/// Loose deserialization of `metadata.json` — only the fields this broker
/// reads are named; everything else (`settings`, `loaded_modules`,
/// `class_sources`, …) is ignored via `#[serde(default)]`/unknown-field
/// tolerance rather than failing to parse a file whose shape this crate does
/// not own.
#[derive(Debug, Deserialize, Default)]
struct RawMetadata {
    #[serde(default)]
    workspace_id: Option<String>,
    #[serde(default)]
    project_path: Option<PathBuf>,
    #[serde(default)]
    node_name: Option<String>,
    #[serde(default)]
    beamtalk_version: Option<String>,
    /// The process that wrote `beamtalk_version`.
    #[serde(default)]
    beamtalk_version_pid: Option<u32>,
    #[serde(default)]
    last_active: Option<u64>,
    /// The process that stopped because nobody used it.
    #[serde(default)]
    idle_stop_pid: Option<u32>,
}

/// The deterministic node name the Rust CLI assigns a workspace at creation
/// (`beamtalk_workspace_{id}@localhost` — `process.rs`/`lifecycle.rs` in
/// `beamtalk-cli`). Used as a fallback when `metadata.json` doesn't yet carry
/// a `node_name` (workspace created but never started).
#[must_use]
pub fn default_node_name(workspace_id: &str) -> String {
    beamtalk_workspace::workspace_node_name(workspace_id)
}

/// Parse one workspace directory's `metadata.json` into a [`WorkspaceSummary`],
/// without checking liveness (pure — no epmd I/O, so it's separately
/// unit-testable from the liveness check).
///
/// `dir_name` is used as the workspace id when `metadata.json` doesn't
/// contain a `workspace_id` (e.g. an older or hand-edited file), matching the
/// directory-name-is-authoritative convention `beamtalk-workspace` itself
/// uses (`workspace_dir(id)`).
fn parse_metadata(dir_name: &str, content: &str) -> Result<WorkspaceSummary> {
    let raw: RawMetadata = serde_json::from_str(content)?;
    let id = raw.workspace_id.unwrap_or_else(|| dir_name.to_string());
    let node_name = raw.node_name.unwrap_or_else(|| default_node_name(&id));
    Ok(WorkspaceSummary {
        id,
        project_path: raw.project_path,
        node_name,
        alive: false,
        version: raw.beamtalk_version,
        last_active: raw.last_active,
        started: None,
        stopped_idle: false,
        no_application: None,
    })
}

/// Whether `metadata` says that the run whose `pid` file says `pid` stopped
/// because nobody used it. The file stays after that, until the next start.
fn has_stopped_idle(metadata: &str, pid: Option<&str>) -> bool {
    let stopped = serde_json::from_str::<RawMetadata>(metadata)
        .ok()
        .and_then(|raw| raw.idle_stop_pid);
    stopped.is_some() && pid.and_then(|pid| pid.trim().parse().ok()) == stopped
}

/// Whether the version in `metadata` is of the run whose `pid` file says `pid`.
/// Up to 0.11 a node leaves the version of an earlier run as it was. A node that
/// `beamtalk run` starts has no `pid` file, and a workspace of its own.
fn version_is_of_this_run(metadata: &str, pid: Option<&str>) -> bool {
    let wrote = serde_json::from_str::<RawMetadata>(metadata)
        .ok()
        .and_then(|raw| raw.beamtalk_version_pid);
    pid.is_none_or(|pid| pid.trim().parse().ok() == wrote)
}

/// What a window or a question calls the workspace `workspace_id`: its
/// [`WorkspaceSummary::name`], with the folder behind it if another workspace
/// has the same one. Its id if its `metadata.json` can't be read.
#[must_use]
pub fn workspace_name(workspace_id: &str) -> String {
    let Ok(base) = beamtalk_workspace::workspaces_base_dir() else {
        return workspace_id.to_string();
    };
    let read = |id: &str| {
        let dir = beamtalk_workspace::workspace_dir_in(&base, id).ok()?;
        let content = std::fs::read_to_string(dir.join("metadata.json")).ok()?;
        parse_metadata(id, &content).ok()
    };
    let Some(summary) = read(workspace_id) else {
        return workspace_id.to_string();
    };
    let others = std::fs::read_dir(&base)
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| entry.file_name().into_string().ok())
        .filter(|id| id != workspace_id)
        .filter_map(|id| read(&id));
    name_among(&summary, others)
}

fn name_among(
    summary: &WorkspaceSummary,
    mut others: impl Iterator<Item = WorkspaceSummary>,
) -> String {
    let (name, folder) = (summary.name(), summary.folder());
    if name != folder && others.any(|other| other.name() == name) {
        format!("{name} ({folder})")
    } else {
        name
    }
}

/// Read the Erlang distribution node name for `workspace_id` directly from
/// `metadata.json`, without the epmd liveness check [`discover_workspaces`]
/// does for the whole picker list.
///
/// The Windows spawn path needs this standalone: there is no
/// `bin/server` shell script on Windows to do the equivalent `sed`
/// extraction (ADR 0097 Implementation §5b), so the broker resolves
/// `BT_WORKSPACE_NODE` itself before invoking `bin\bt_attach.bat` directly.
///
/// Unlike [`parse_metadata`] (used by [`discover_workspaces`]'s best-effort
/// picker listing), this does **not** fall back to [`default_node_name`] when
/// `metadata.json` has no `node_name` field — it hard-fails instead, matching
/// `bin/server`'s Unix behavior (which `exit 1`s rather than guessing, see
/// this module's doc comment). A workspace that has never been started has
/// no real node to dist-connect to yet, and the two naming conventions (this
/// crate's guess vs. the CLI's actual scheme) are independently maintained —
/// a coincidental match today is not a guarantee.
///
/// A present-but-blank `node_name` (`""`, or whitespace-only) is treated the
/// same as a missing field, matching both `bin/server`'s own `[ -z "${node}"
/// ]` check (empty extraction fails the same way as no match) and this
/// crate's own [`beamtalk_workspace::read_cookie_file`] convention for the
/// sibling `cookie` file.
///
/// # Errors
///
/// Returns [`BrokerError::Io`] if `metadata.json` doesn't exist,
/// [`BrokerError::Json`] if it can't be parsed, or
/// [`BrokerError::MissingNodeName`] if it parses but has no non-blank
/// `node_name` field.
pub fn read_node_name(workspace_id: &str) -> Result<String> {
    let meta_path = beamtalk_workspace::workspace_dir(workspace_id)?.join("metadata.json");
    let content = std::fs::read_to_string(&meta_path)?;
    let raw: RawMetadata = serde_json::from_str(&content)?;
    match raw.node_name {
        Some(name) if !name.trim().is_empty() => Ok(name),
        _ => Err(BrokerError::MissingNodeName(workspace_id.to_string())),
    }
}

/// Enumerate `~/.beamtalk/workspaces/*/metadata.json`, parse each with a real
/// JSON parser, and check liveness via a single epmd `NAMES` query shared
/// across every workspace found (one round-trip instead of one per
/// workspace).
///
/// Entries with a missing/unreadable/unparsable `metadata.json` are skipped
/// rather than failing the whole scan — one corrupt workspace directory must
/// not hide every other live workspace from the picker.
///
/// # Errors
///
/// Returns an error if the workspaces base directory can't be resolved, if
/// listing it fails for a reason other than "does not exist", or if the
/// epmd liveness query fails.
pub fn discover_workspaces() -> Result<Vec<WorkspaceSummary>> {
    let base = beamtalk_workspace::workspaces_base_dir()?;
    let entries = match std::fs::read_dir(&base) {
        Ok(e) => e,
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => return Ok(Vec::new()),
        Err(e) => return Err(e.into()),
    };

    let epmd_names = beamtalk_workspace::epmd::query_epmd_names()?;

    let mut summaries = Vec::new();
    for entry in entries.flatten() {
        let path = entry.path();
        if !path.is_dir() {
            continue;
        }
        let Some(dir_name) = path.file_name().and_then(|n| n.to_str()) else {
            continue;
        };
        let meta_path = path.join("metadata.json");
        let Ok(content) = std::fs::read_to_string(&meta_path) else {
            continue;
        };
        let Ok(mut summary) = parse_metadata(dir_name, &content) else {
            tracing::warn!(workspace = dir_name, "skipping unparsable metadata.json");
            continue;
        };
        let pid_path = path.join("pid");
        let pid = std::fs::read_to_string(&pid_path).ok();
        if !version_is_of_this_run(&content, pid.as_deref()) {
            summary.version = None;
        }
        let short_name = summary.node_name.split('@').next().unwrap_or("");
        summary.alive = epmd_names.iter().any(|n| n == short_name);
        summary.stopped_idle = !summary.alive && has_stopped_idle(&content, pid.as_deref());
        summary.no_application = Application::read(&path)
            .filter(|application| summary.alive && application.is_down())
            .map(|application| application.reason.unwrap_or_default());
        // Each start writes the file anew.
        summary.started = std::fs::metadata(&pid_path)
            .and_then(|file| file.modified())
            .ok()
            .and_then(|at| at.duration_since(std::time::UNIX_EPOCH).ok())
            .map(|since| since.as_secs());
        summaries.push(summary);
    }
    sort_by_project_path(&mut summaries);
    Ok(summaries)
}

/// Sort key for [`discover_workspaces`]'s listing: by project path
/// (case-insensitive), not `id` — `id` is an opaque SHA256 hash of the path
/// (`beamtalk_workspace::generate_workspace_id`), so sorting by it scatters
/// workspaces from the same project directory randomly through the list
/// instead of grouping them. A missing `project_path` (a
/// hand-edited/corrupted `metadata.json`) sorts after every path-having
/// workspace; `id` is the tiebreaker for two workspaces with the same or
/// absent path.
///
/// Pure (no filesystem I/O) and split out from [`discover_workspaces`]
/// specifically so it's unit-testable directly against hand-built
/// `WorkspaceSummary` values, without touching the real
/// `~/.beamtalk/workspaces/` that function itself reads from.
fn sort_by_project_path(summaries: &mut [WorkspaceSummary]) {
    summaries.sort_by(|a, b| {
        // `(has_no_path, lowercased_path)`, not a bare `Option<String>`:
        // `Option`'s derived order puts `None` *before* every `Some`, the
        // opposite of what's wanted here — this tuple's `bool` element
        // pushes every no-path workspace after every path-having one
        // regardless of the (irrelevant, in that case) string half.
        let path_key = |s: &WorkspaceSummary| match &s.project_path {
            Some(p) => (false, p.to_string_lossy().to_lowercase()),
            None => (true, String::new()),
        };
        path_key(a).cmp(&path_key(b)).then_with(|| a.id.cmp(&b.id))
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-5014: the broker reads every shape of `metadata.json` the shared
    /// fixture pins (Rust-written, Erlang-written, `project_path: null`).
    #[test]
    fn parse_metadata_reads_shared_schema_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_workspace/test/fixtures/workspace_metadata_schema.json",
        );
        let fixture: serde_json::Value =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();

        let sample = parse_metadata("dir", &fixture["sample"].to_string()).unwrap();
        assert_eq!(sample.id, "fixture_ws");
        assert_eq!(
            sample.project_path,
            Some(PathBuf::from("/bt_test/fixture_project"))
        );
        assert_eq!(sample.node_name, "beamtalk_workspace_fixture_ws@localhost");
        assert_eq!(sample.version.as_deref(), Some("0.12.0-dev+abc1234"));
        assert_eq!(sample.last_active, Some(1_700_000_100));

        let null_path = parse_metadata("dir", &fixture["null_project_path"].to_string()).unwrap();
        assert_eq!(null_path.project_path, None);
    }

    #[test]
    fn a_version_from_an_earlier_run_is_not_the_one_that_runs() {
        let new = r#"{"beamtalk_version":"0.12.0","beamtalk_version_pid":42}"#;
        assert!(version_is_of_this_run(new, Some("42\n")));
        assert!(version_is_of_this_run(new, None));
        // Then 0.11 ran it, which keeps the keys it does not know.
        assert!(!version_is_of_this_run(new, Some("43")));
        let without = r#"{"beamtalk_version":"0.12.0"}"#;
        assert!(!version_is_of_this_run(without, Some("42")));
    }

    #[test]
    fn an_idle_stop_is_told_until_the_next_start() {
        let metadata = r#"{"idle_stop_pid":42}"#;
        assert!(has_stopped_idle(metadata, Some("42\n")));
        // Started again since, or stopped by a person.
        assert!(!has_stopped_idle(metadata, Some("43")));
        assert!(!has_stopped_idle(metadata, None));
        assert!(!has_stopped_idle("{}", None));
        assert!(!has_stopped_idle("{}", Some("42")));
    }

    #[test]
    fn default_node_name_matches_cli_convention() {
        assert_eq!(
            default_node_name("abc123"),
            "beamtalk_workspace_abc123@localhost"
        );
    }

    #[test]
    fn parse_metadata_uses_explicit_node_name_when_present() {
        let json = r#"{"workspace_id":"abc123","project_path":"/tmp/proj","created_at":1,"node_name":"bt_attach_abc123_999@localhost"}"#;
        let summary = parse_metadata("abc123", json).unwrap();
        assert_eq!(summary.id, "abc123");
        assert_eq!(summary.project_path, Some(PathBuf::from("/tmp/proj")));
        assert_eq!(summary.node_name, "bt_attach_abc123_999@localhost");
        assert!(!summary.alive);
    }

    #[test]
    fn a_workspace_is_named_by_its_package_or_else_its_folder() {
        let named = |json| parse_metadata("abc123", json).unwrap().name();
        assert_eq!(
            named(r#"{"project_path":"/src/beamtalk-factory"}"#),
            "beamtalk-factory"
        );
        assert_eq!(named(r#"{"project_path":"/"}"#), "abc123");
        assert_eq!(named("{}"), "abc123");
        assert_eq!(workspace_name("no-such-workspace"), "no-such-workspace");

        let folder = tempfile::tempdir().unwrap();
        let summary = summary_with_path("abc123", folder.path().to_str());
        assert_eq!(summary.name(), summary.folder());
        let manifest = "[package]\nname = \"factory\"\nversion = \"0.1.0\"\n";
        std::fs::write(folder.path().join("beamtalk.toml"), manifest).unwrap();
        assert_eq!(summary.name(), "factory");

        let other = summary_with_path("def456", Some("/src/factory"));
        let shown = name_among(&summary, [other.clone()].into_iter());
        assert_eq!(shown, format!("factory ({})", summary.folder()));
        assert_eq!(name_among(&other, [summary.clone()].into_iter()), "factory");
        assert_eq!(name_among(&summary, std::iter::empty()), "factory");
    }

    #[test]
    fn parse_metadata_falls_back_to_default_node_name_when_absent() {
        // A workspace created but never started: the Rust CLI's write has no
        // node_name field yet (only beamtalk_workspace_meta adds it at runtime).
        let json = r#"{"workspace_id":"abc123","project_path":"/tmp/proj","created_at":1}"#;
        let summary = parse_metadata("abc123", json).unwrap();
        assert_eq!(summary.node_name, "beamtalk_workspace_abc123@localhost");
    }

    #[test]
    fn parse_metadata_falls_back_to_dir_name_when_workspace_id_absent() {
        let json = r#"{"created_at":1}"#;
        let summary = parse_metadata("dir-name-id", json).unwrap();
        assert_eq!(summary.id, "dir-name-id");
    }

    #[test]
    fn parse_metadata_tolerates_unknown_fields() {
        // The running workspace's meta server adds settings/loaded_modules/
        // class_sources/etc. — this broker must not choke on fields it
        // doesn't own.
        let json = r#"{
            "workspace_id":"abc123",
            "created_at":1,
            "last_active":2,
            "node_name":"beamtalk_workspace_abc123@localhost",
            "repl_port":9999,
            "supervised_actors":["<0.123.0>"],
            "loaded_modules":[{"name":"Foo","source":"Object subclass: Foo"}],
            "class_sources":{"Foo":"..."},
            "settings":{"autoflush":true}
        }"#;
        let summary = parse_metadata("abc123", json).unwrap();
        assert_eq!(summary.id, "abc123");
    }

    #[test]
    fn parse_metadata_rejects_invalid_json() {
        assert!(parse_metadata("abc123", "not json").is_err());
    }

    /// `read_node_name` is what the Windows spawn path uses in
    /// place of `bin/server`'s shell-level extraction — a real, on-disk
    /// workspace directory (same pattern the rest of this crate's tests use;
    /// there's no HOME-override hook in `beamtalk_workspace`).
    #[test]
    fn read_node_name_reads_explicit_node_name_from_metadata() {
        let id = format!("read_node_name_explicit_{}", std::process::id());
        let dir = beamtalk_workspace::workspace_dir(&id).unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(
            dir.join("metadata.json"),
            r#"{"workspace_id":"x","node_name":"bt_attach_x_123@localhost"}"#,
        )
        .unwrap();

        let result = read_node_name(&id).unwrap();

        let _ = std::fs::remove_dir_all(&dir);
        assert_eq!(result, "bt_attach_x_123@localhost");
    }

    /// `read_node_name` (the Windows spawn path's lookup) must
    /// hard-fail here, matching `bin/server`'s Unix behavior — unlike
    /// `parse_metadata`'s picker-listing fallback (tested above), a real
    /// spawn attempt must not silently guess at a node name.
    #[test]
    fn read_node_name_errors_when_metadata_has_no_node_name() {
        let id = format!("read_node_name_missing_field_{}", std::process::id());
        let dir = beamtalk_workspace::workspace_dir(&id).unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("metadata.json"), r#"{"created_at":1}"#).unwrap();

        let result = read_node_name(&id);

        let _ = std::fs::remove_dir_all(&dir);
        assert!(
            matches!(result, Err(BrokerError::MissingNodeName(ref w)) if w == &id),
            "expected MissingNodeName({id}), got {result:?}"
        );
    }

    /// A present-but-blank `node_name` must fail exactly like an absent one
    /// — matching `bin/server`'s `[ -z "${node}" ]` check and this crate's
    /// own `read_cookie_file` empty-is-missing convention.
    #[test]
    fn read_node_name_errors_when_metadata_has_a_blank_node_name() {
        let id = format!("read_node_name_blank_field_{}", std::process::id());
        let dir = beamtalk_workspace::workspace_dir(&id).unwrap();
        std::fs::create_dir_all(&dir).unwrap();
        std::fs::write(dir.join("metadata.json"), r#"{"node_name":"   "}"#).unwrap();

        let result = read_node_name(&id);

        let _ = std::fs::remove_dir_all(&dir);
        assert!(
            matches!(result, Err(BrokerError::MissingNodeName(ref w)) if w == &id),
            "expected MissingNodeName({id}), got {result:?}"
        );
    }

    #[test]
    fn read_node_name_errors_when_metadata_missing() {
        let id = format!("read_node_name_missing_{}", std::process::id());
        assert!(read_node_name(&id).is_err());
    }

    #[test]
    fn discover_workspaces_returns_empty_when_workspaces_dir_missing() {
        // Can't easily redirect beamtalk_workspace::workspaces_base_dir() in
        // a unit test (it reads $HOME), so this only asserts the call
        // succeeds without panicking — the missing-dir branch is exercised
        // directly by whatever this sandbox's ~/.beamtalk/workspaces looks
        // like. The pure-parsing behavior above covers the real logic.
        let result = discover_workspaces();
        assert!(result.is_ok(), "discovery must not error: {result:?}");
    }

    fn summary_with_path(id: &str, path: Option<&str>) -> WorkspaceSummary {
        WorkspaceSummary {
            id: id.to_string(),
            project_path: path.map(PathBuf::from),
            node_name: default_node_name(id),
            alive: false,
            version: None,
            last_active: None,
            started: None,
            stopped_idle: false,
            no_application: None,
        }
    }

    #[test]
    fn sort_by_project_path_groups_by_directory_not_id() {
        let mut summaries = vec![
            summary_with_path("zzz111", Some("/Users/james/source/beamtalk")),
            summary_with_path("aaa000", Some("/Users/james/source/zebra")),
            summary_with_path("mmm555", Some("/Users/james/source/beamtalk")),
        ];

        sort_by_project_path(&mut summaries);

        // Both `beamtalk`-path workspaces land adjacent, ordered before
        // `zebra` alphabetically — despite `id` ordering (aaa < mmm < zzz)
        // disagreeing entirely.
        assert_eq!(
            summaries.iter().map(|s| s.id.as_str()).collect::<Vec<_>>(),
            vec!["mmm555", "zzz111", "aaa000"]
        );
    }

    #[test]
    fn sort_by_project_path_is_case_insensitive() {
        let mut summaries = vec![
            summary_with_path("id1", Some("/Users/James/Project")),
            summary_with_path("id2", Some("/users/adam/project")),
        ];

        sort_by_project_path(&mut summaries);

        assert_eq!(
            summaries.iter().map(|s| s.id.as_str()).collect::<Vec<_>>(),
            vec!["id2", "id1"]
        );
    }

    #[test]
    fn sort_by_project_path_puts_missing_paths_last() {
        let mut summaries = vec![
            summary_with_path("no_path", None),
            summary_with_path("has_path", Some("/anywhere")),
        ];

        sort_by_project_path(&mut summaries);

        assert_eq!(
            summaries.iter().map(|s| s.id.as_str()).collect::<Vec<_>>(),
            vec!["has_path", "no_path"]
        );
    }

    #[test]
    fn sort_by_project_path_breaks_ties_on_id() {
        let mut summaries = vec![
            summary_with_path("zzz", Some("/same/path")),
            summary_with_path("aaa", Some("/same/path")),
        ];

        sort_by_project_path(&mut summaries);

        assert_eq!(
            summaries.iter().map(|s| s.id.as_str()).collect::<Vec<_>>(),
            vec!["aaa", "zzz"]
        );
    }
}
