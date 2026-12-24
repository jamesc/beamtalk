// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The edits of a running workspace that no `Workspace flush` has written to
//! a file yet, read from the change log on disk (BT-7095).
//!
//! **DDD Context:** CLI (shared leaf)
//!
//! Reads the files only and never talks to the node, so it works for a node of
//! another beamtalk version, which refuses this client, and for one whose
//! install was replaced under it.
//!
//! Which entries count is the node's rule
//! (`beamtalk_workspace_changelog:is_durable_pending/1`), pinned with it to
//! `tests/conformance/unsaved_edits_conformance.json`.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::{fs, io};

use serde_json::Value;

/// How many edits a message lists before it only counts the rest.
const MAX_LISTED: usize = 10;

/// One edit that is not in a file yet.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnsavedEdit {
    /// What was edited: `Cart >> total`, `Cart class >> new`, `Cart`.
    pub target: String,
    /// The file name of the edit's text in [`UnsavedEdits::sources`]; `None`
    /// for an edit without a text, such as a removed method.
    pub source: Option<String>,
}

/// The unsaved edits of a workspace's current run, oldest first.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnsavedEdits {
    /// The edits. Two edits of the same method are two entries.
    pub edits: Vec<UnsavedEdit>,
    /// The directory with the edits' texts.
    pub sources: PathBuf,
}

impl UnsavedEdits {
    /// What to tell the user before the node with these edits is stopped, or
    /// `None` when there are none.
    #[must_use]
    pub fn describe(&self) -> Option<String> {
        let count = self.edits.len();
        if count == 0 {
            return None;
        }
        let mut text = format!(
            "This workspace has {count} unsaved {}:\n",
            if count == 1 { "edit" } else { "edits" }
        );
        for edit in self.edits.iter().take(MAX_LISTED) {
            let source = edit.source.as_deref().unwrap_or("no text");
            let _ = writeln!(text, "  {}  ({source})", edit.target);
        }
        if count > MAX_LISTED {
            let _ = writeln!(text, "  and {} more", count - MAX_LISTED);
        }
        let _ = write!(
            text,
            "Once it stops, `Workspace changes` no longer lists them and `Workspace flush` no \
             longer writes them to your files. Their text stays in {}",
            self.sources.display()
        );
        Some(text)
    }
}

/// What to tell the user about the unsaved edits of the workspace in
/// `workspace_dir` before it stops. `None` when there are none; a change log
/// that cannot be read is said, not taken for an empty one.
#[must_use]
pub fn unsaved_edits_notice(workspace_dir: &Path) -> Option<String> {
    match unsaved_edits_in(workspace_dir) {
        Ok(unsaved) => unsaved.describe(),
        Err(e) => Some(format!(
            "This workspace may have unsaved edits: its change log cannot be read ({e}). The \
             text of its edits is in {}",
            changes_dir(workspace_dir).join("sources").display()
        )),
    }
}

/// The unsaved edits of the current run of the workspace in `workspace_dir`.
///
/// # Errors
///
/// The change log exists but cannot be read.
pub fn unsaved_edits_in(workspace_dir: &Path) -> io::Result<UnsavedEdits> {
    let mut entries = read_log(workspace_dir)?;
    if log_is_from_an_earlier_run(workspace_dir) {
        entries.clear();
    }
    // Every run of the node is an epoch of its own, the newest the highest.
    let epoch = entries.iter().filter_map(epoch_of).max();
    entries.retain(|e| epoch_of(e) == epoch);
    Ok(unsaved_among(&entries, workspace_dir))
}

/// The unsaved edits of every run of the workspace in `workspace_dir` that its
/// log still has: what is lost when the directory is deleted.
///
/// # Errors
///
/// The change log exists but cannot be read.
pub fn unsaved_edits_of_every_run_in(workspace_dir: &Path) -> io::Result<UnsavedEdits> {
    Ok(unsaved_among(&read_log(workspace_dir)?, workspace_dir))
}

/// The entries of the change log, oldest first; none without a log.
fn read_log(workspace_dir: &Path) -> io::Result<Vec<Value>> {
    let log_path = log_path(workspace_dir);
    let log = match fs::read(&log_path) {
        Ok(log) => log,
        Err(e) if e.kind() == io::ErrorKind::NotFound => Vec::new(),
        Err(e) => {
            return Err(io::Error::new(
                e.kind(),
                format!("{}: {e}", log_path.display()),
            ));
        }
    };
    // The node skips a line it cannot decode, and so does this. The last one
    // may be half written.
    Ok(log
        .split(|b| *b == b'\n')
        .filter_map(|line| serde_json::from_slice(line).ok())
        .collect())
}

fn unsaved_among(entries: &[Value], workspace_dir: &Path) -> UnsavedEdits {
    UnsavedEdits {
        edits: entries
            .iter()
            .filter(|e| is_durable_pending(e))
            .map(|e| UnsavedEdit {
                target: target_of(e),
                source: text_of(e, "source_ref").map(str::to_string),
            })
            .collect(),
        sources: changes_dir(workspace_dir).join("sources"),
    }
}

fn changes_dir(workspace_dir: &Path) -> PathBuf {
    workspace_dir.join("changes")
}

fn log_path(workspace_dir: &Path) -> PathBuf {
    changes_dir(workspace_dir).join("changes.jsonl")
}

/// Whether the log was last written before the node started: then its newest
/// epoch is an earlier run's, whose edits this node does not have. A node
/// writes its `pid` file first of all. Compares two modification times of one
/// file system, never this machine's clock with another's.
///
/// A node that repairs or rotates the log as it starts makes it newer than its
/// `pid`, and the earlier run's edits are listed again until this run has some.
/// That is the safe side: they are unsaved, and their text is where it says. The
/// entries' own times could tell, but a clock set back would then hide edits.
fn log_is_from_an_earlier_run(workspace_dir: &Path) -> bool {
    let modified = |path: &Path| fs::metadata(path).and_then(|m| m.modified());
    matches!(
        (modified(&log_path(workspace_dir)), modified(&workspace_dir.join("pid"))),
        (Ok(log), Ok(started)) if log < started
    )
}

fn epoch_of(entry: &Value) -> Option<u64> {
    entry.get("epoch").and_then(Value::as_u64)
}

fn text_of<'a>(entry: &'a Value, key: &str) -> Option<&'a str> {
    entry.get(key).and_then(Value::as_str)
}

/// Whether an entry of the current run belongs in a file and is not there yet.
fn is_durable_pending(entry: &Value) -> bool {
    text_of(entry, "intent") == Some("durable")
        && entry.get("flushed").and_then(Value::as_bool) != Some(true)
}

fn target_of(entry: &Value) -> String {
    let class = text_of(entry, "class").unwrap_or("?");
    let class_side = [text_of(entry, "kind"), text_of(entry, "side")].contains(&Some("class"));
    match text_of(entry, "selector") {
        Some(selector) if class_side => format!("{class} class >> {selector}"),
        Some(selector) => format!("{class} >> {selector}"),
        None => class.to_string(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::{Duration, SystemTime};
    use tempfile::TempDir;

    /// Two entries as the 0.9.0 node writes them.
    const V0_9_0: &str = concat!(
        r#"{"author":"repl","author_kind":"human","cancelled":false,"candidate_sites":null,"class":"Cart","epoch":1,"flushable":true,"flushed":false,"intent":"durable","kind":"class","new_path":null,"not_flushable_reason":null,"old_class":null,"old_path":null,"old_selector":null,"prev_source_ref":"000000-prev.bt","selector":"total","seq":0,"side":null,"sites":null,"sourceFile":"/shop/src/Cart.bt","source_ref":"000000-source.bt","span":{"end":42,"start":23},"ts":1798124642503}"#,
        "\n",
        r#"{"author":"repl","author_kind":"human","cancelled":false,"candidate_sites":null,"class":"Cart","epoch":1,"flushable":true,"flushed":false,"intent":"durable","kind":"instance","new_path":null,"not_flushable_reason":null,"old_class":null,"old_path":null,"old_selector":null,"prev_source_ref":null,"selector":"extra","seq":1,"side":null,"sites":null,"sourceFile":"/shop/src/Cart.bt","source_ref":"000001-source.bt","span":null,"ts":1798124642559}"#,
        "\n"
    );

    fn workspace(log: &str) -> TempDir {
        let dir = TempDir::new().unwrap();
        fs::create_dir(dir.path().join("changes")).unwrap();
        fs::write(dir.path().join("changes/changes.jsonl"), log).unwrap();
        dir
    }

    fn set_modified(path: &Path, at: SystemTime) {
        fs::File::options()
            .write(true)
            .open(path)
            .unwrap()
            .set_modified(at)
            .unwrap();
    }

    #[test]
    fn a_workspace_without_a_change_log_has_no_unsaved_edits() {
        let dir = TempDir::new().unwrap();
        assert_eq!(unsaved_edits_in(dir.path()).unwrap().edits, []);
        assert_eq!(unsaved_edits_notice(dir.path()), None);
    }

    #[test]
    fn the_edits_of_a_0_9_0_node_are_listed_with_the_place_of_their_text() {
        let dir = workspace(V0_9_0);
        let notice = unsaved_edits_notice(dir.path()).expect("two unsaved edits");
        assert!(notice.contains("2 unsaved edits:"), "{notice}");
        assert!(notice.contains("Cart class >> total  (000000-source.bt)"));
        assert!(notice.contains("Cart >> extra  (000001-source.bt)"));
        let sources = dir.path().join("changes").join("sources");
        assert!(notice.contains(&sources.display().to_string()), "{notice}");
    }

    #[test]
    fn only_the_newest_run_counts_and_a_half_written_line_is_skipped() {
        let newer = V0_9_0
            .lines()
            .next()
            .unwrap()
            .replace("\"epoch\":1", "\"epoch\":2");
        let dir = workspace(&format!("{V0_9_0}{newer}\n{{\"epoch\":3,\"intent\":\"dur"));
        assert_eq!(unsaved_edits_in(dir.path()).unwrap().edits.len(), 1);
        let all = unsaved_edits_of_every_run_in(dir.path()).unwrap();
        assert_eq!(all.edits.len(), 3);
    }

    #[test]
    fn edits_of_a_run_before_the_node_started_are_not_its_own() {
        let dir = workspace(V0_9_0);
        let pid = dir.path().join("pid");
        fs::write(&pid, "1").unwrap();
        let logged = SystemTime::UNIX_EPOCH + Duration::from_secs(1_000_000);
        set_modified(&dir.path().join("changes/changes.jsonl"), logged);
        set_modified(&pid, logged + Duration::from_secs(1));
        assert_eq!(unsaved_edits_in(dir.path()).unwrap().edits, []);
        set_modified(&pid, logged - Duration::from_secs(1));
        assert_eq!(unsaved_edits_in(dir.path()).unwrap().edits.len(), 2);
    }

    /// A directory in the log's place fails to read for any user, root too.
    #[test]
    fn a_change_log_that_cannot_be_read_is_said() {
        let dir = TempDir::new().unwrap();
        fs::create_dir_all(dir.path().join("changes/changes.jsonl")).unwrap();
        assert!(unsaved_edits_in(dir.path()).is_err());
        let notice = unsaved_edits_notice(dir.path()).expect("said");
        assert!(notice.contains("may have unsaved edits"), "{notice}");
        assert!(notice.contains("sources"), "{notice}");
    }

    #[test]
    fn a_long_list_is_cut_but_counted() {
        let line = V0_9_0.lines().next().unwrap();
        let dir = workspace(&format!("{line}\n").repeat(MAX_LISTED + 3));
        let notice = unsaved_edits_notice(dir.path()).unwrap();
        assert!(notice.contains("13 unsaved edits"), "{notice}");
        assert!(notice.contains("and 3 more"), "{notice}");
    }

    /// The node's rule, `beamtalk_workspace_changelog:is_durable_pending/1`,
    /// is tested against the same file.
    #[test]
    fn unsaved_edits_match_the_shared_conformance_fixture() {
        let path =
            crate::cargo_workspace_root!().join("tests/conformance/unsaved_edits_conformance.json");
        let fixture: Value = serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            assert_eq!(
                Some(is_durable_pending(&case["entry"])),
                case["unsaved"].as_bool(),
                "{}",
                case["name"]
            );
        }
    }
}
