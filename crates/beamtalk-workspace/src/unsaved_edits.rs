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
use std::io::Read as _;
use std::path::{Path, PathBuf};
use std::{fs, io};

use serde_json::Value;

/// How many edits a message lists before it only counts the rest.
const MAX_LISTED: usize = 10;

/// One edit that is not in a file yet.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UnsavedEdit {
    /// What was edited or done: `Cart >> total`, `Cart class >> new removed`,
    /// `Cart >> size renamed to itemCount`.
    pub target: String,
    /// The file name of the edit's text in [`UnsavedEdits::sources`]; `None`
    /// for an edit without a text, such as a rename.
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
        let (changes, they, their) = match count {
            0 => return None,
            1 => ("change isn't", "it", "its"),
            _ => ("changes aren't", "they", "their"),
        };
        let mut text = format!("{count} {changes} in your files yet:\n");
        for edit in self.edits.iter().take(MAX_LISTED) {
            let _ = writeln!(text, "  {}", edit.target);
        }
        if count > MAX_LISTED {
            let _ = writeln!(text, "  and {} more", count - MAX_LISTED);
        }
        let _ = write!(text, "If you stop now, {they} won't be written to them.");
        // A rename or a removal has no text.
        let copies = self.edits.iter().filter(|e| e.source.is_some()).count();
        let of = if copies == count {
            format!("{their} text")
        } else {
            format!("the text of {copies} of them")
        };
        if copies > 0 {
            let _ = write!(text, " A copy of {of} stays in {}", self.sources.display());
        }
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
            "There may be changes that aren't in your files yet: the list of them can't be read \
             ({e}). A copy of their text is in {}",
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

/// The unsaved edits of every run of the workspace in `workspace_dir`: what is
/// lost when the directory is deleted. That includes those the node has moved
/// from a full log to `archive/`; the texts of these are in there too, so
/// [`UnsavedEdits::sources`] is the directory above both.
///
/// # Errors
///
/// The change log or an archived part of it exists but cannot be read.
pub fn unsaved_edits_of_every_run_in(workspace_dir: &Path) -> io::Result<UnsavedEdits> {
    let mut entries = read_archive(workspace_dir)?;
    entries.extend(read_log(workspace_dir)?);
    Ok(UnsavedEdits {
        sources: changes_dir(workspace_dir),
        ..unsaved_among(&entries, workspace_dir)
    })
}

/// The entries of the change log, oldest first; none without a log.
fn read_log(workspace_dir: &Path) -> io::Result<Vec<Value>> {
    let path = log_path(workspace_dir);
    match fs::read(&path) {
        Ok(log) => Ok(entries_in(&log)),
        Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(Vec::new()),
        Err(e) => Err(at_path(&path, &e)),
    }
}

/// The entries of every archived part of the log (`changes-*.jsonl.gz`).
fn read_archive(workspace_dir: &Path) -> io::Result<Vec<Value>> {
    let dir = changes_dir(workspace_dir).join("archive");
    let listing = match fs::read_dir(&dir) {
        Ok(listing) => listing,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
        Err(e) => return Err(at_path(&dir, &e)),
    };
    let mut parts = Vec::new();
    for file in listing {
        let path = file.map_err(|e| at_path(&dir, &e))?.path();
        let name = path.file_name().unwrap_or_default().to_string_lossy();
        if name.starts_with("changes-") && name.ends_with(".jsonl.gz") {
            parts.push(path);
        }
    }
    parts.sort();
    let mut entries = Vec::new();
    for path in parts {
        let mut part = Vec::new();
        fs::File::open(&path)
            .and_then(|file| flate2::read::GzDecoder::new(file).read_to_end(&mut part))
            .map_err(|e| at_path(&path, &e))?;
        entries.extend(entries_in(&part));
    }
    Ok(entries)
}

/// The entries of `log`, one per line. The node skips a line it cannot decode,
/// and so does this. The last one may be half written.
fn entries_in(log: &[u8]) -> Vec<Value> {
    log.split(|b| *b == b'\n')
        .filter_map(|line| serde_json::from_slice(line).ok())
        .collect()
}

fn at_path(path: &Path, e: &io::Error) -> io::Error {
    io::Error::new(e.kind(), format!("{}: {e}", path.display()))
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

/// What `entry` edited, and what was done to it when that is not a new text.
fn target_of(entry: &Value) -> String {
    let class = text_of(entry, "class").unwrap_or("?");
    let kind = text_of(entry, "kind").unwrap_or_default();
    if kind == "file" {
        return text_of(entry, "sourceFile").unwrap_or("?").to_string();
    }
    let class_side = [kind, text_of(entry, "side").unwrap_or_default()].contains(&"class");
    let named = |class: &str, selector: Option<&str>| match selector {
        Some(selector) if class_side => format!("{class} class >> {selector}"),
        Some(selector) => format!("{class} >> {selector}"),
        None => class.to_string(),
    };
    let selector = text_of(entry, "selector");
    // A rename has the new name in `class` or `selector`.
    match (
        kind,
        text_of(entry, "old_class"),
        text_of(entry, "old_selector"),
    ) {
        ("rename-class", Some(old), _) => format!("{old} renamed to {class}"),
        ("rename-method", _, Some(old)) => format!(
            "{} renamed to {}",
            named(class, Some(old)),
            selector.unwrap_or("?")
        ),
        ("remove-class" | "remove-method", ..) => format!("{} removed", named(class, selector)),
        _ => named(class, selector),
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
        assert!(
            notice.contains("2 changes aren't in your files yet:"),
            "{notice}"
        );
        assert!(notice.contains("  Cart class >> total\n"));
        assert!(notice.contains("  Cart >> extra\n"));
        let sources = dir.path().join("changes").join("sources");
        assert!(notice.contains(&sources.display().to_string()), "{notice}");
    }

    #[test]
    fn a_copy_is_promised_only_for_what_has_a_text() {
        let one = V0_9_0.replacen("\"000000-source.bt\"", "null", 1);
        let notice = unsaved_edits_notice(workspace(&one).path()).unwrap();
        assert!(notice.contains("text of 1 of them stays"), "{notice}");
        let notice = unsaved_edits_notice(workspace(V0_9_0).path()).unwrap();
        assert!(notice.contains("copy of their text stays"), "{notice}");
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

    /// A 0.9.0 entry with `fields` in place of its own.
    fn entry(fields: &Value) -> Value {
        let mut entry: Value = serde_json::from_str(V0_9_0.lines().nth(1).unwrap()).unwrap();
        for (key, value) in fields.as_object().unwrap() {
            entry[key] = value.clone();
        }
        entry
    }

    #[test]
    fn a_rename_and_a_removal_say_what_was_done() {
        use serde_json::json;
        let of = |fields: Value| target_of(&entry(&fields));
        assert_eq!(
            of(json!({"kind": "rename-method", "old_selector": "size", "selector": "count"})),
            "Cart >> size renamed to count"
        );
        assert_eq!(
            of(json!({"kind": "rename-class", "old_class": "Basket", "selector": null})),
            "Basket renamed to Cart"
        );
        assert_eq!(
            of(json!({"kind": "remove-method", "side": "class", "selector": "count"})),
            "Cart class >> count removed"
        );
        assert_eq!(
            of(json!({"kind": "file", "class": null, "sourceFile": "/shop/README.md"})),
            "/shop/README.md"
        );
        assert_eq!(
            of(json!({"kind": "remove-class", "selector": null})),
            "Cart removed"
        );

        // Without a text there is none to point at.
        let removal = entry(&json!({"kind": "remove-method", "source_ref": null}));
        let dir = workspace(&format!("{removal}\n"));
        let notice = unsaved_edits_notice(dir.path()).unwrap();
        assert!(notice.contains("  Cart >> extra removed\n"), "{notice}");
        assert!(!notice.contains("sources"), "{notice}");
    }

    #[test]
    fn edits_moved_to_the_archive_are_among_those_of_every_run() {
        use std::io::Write as _;
        let dir = workspace("");
        let archive = dir.path().join("changes/archive");
        fs::create_dir(&archive).unwrap();
        fs::write(archive.join("sources-1-1.tar.gz"), "not a log").unwrap();
        let part = fs::File::create(archive.join("changes-1-1.jsonl.gz")).unwrap();
        let mut gz = flate2::write::GzEncoder::new(part, flate2::Compression::fast());
        gz.write_all(V0_9_0.as_bytes()).unwrap();
        gz.finish().unwrap();
        let all = unsaved_edits_of_every_run_in(dir.path()).unwrap();
        assert_eq!(all.edits.len(), 2);
        assert_eq!(all.sources, dir.path().join("changes"));
        assert_eq!(unsaved_edits_in(dir.path()).unwrap().edits, []);

        fs::write(archive.join("changes-2-1.jsonl.gz"), "cut off").unwrap();
        assert!(unsaved_edits_of_every_run_in(dir.path()).is_err());
    }

    /// A directory in the log's place fails to read for any user, root too.
    #[test]
    fn a_change_log_that_cannot_be_read_is_said() {
        let dir = TempDir::new().unwrap();
        fs::create_dir_all(dir.path().join("changes/changes.jsonl")).unwrap();
        assert!(unsaved_edits_in(dir.path()).is_err());
        let notice = unsaved_edits_notice(dir.path()).expect("said");
        assert!(notice.contains("may be changes"), "{notice}");
        assert!(notice.contains("sources"), "{notice}");
    }

    #[test]
    fn a_long_list_is_cut_but_counted() {
        let line = V0_9_0.lines().next().unwrap();
        let dir = workspace(&format!("{line}\n").repeat(MAX_LISTED + 3));
        let notice = unsaved_edits_notice(dir.path()).unwrap();
        assert!(notice.contains("13 changes"), "{notice}");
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
