// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Changing `beamtalk.toml` and `beamtalk.lock` together or not at all (BT-7220).
//!
//! **DDD Context:** Build System
//!
//! Each file is replaced by a rename, but a process killed between the two
//! renames would leave a new manifest beside an old lockfile. So both edits are
//! written to a record in `_build/` first. Once the record is in place the edit
//! counts as made: whoever next takes the project build lock finishes it.

use beamtalk_core::build_layout::BuildLayout;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr};
use serde::{Deserialize, Serialize};

use super::lockfile::LOCKFILE_NAME;
use crate::commands::util::write_atomic;

const RECORD_NAME: &str = ".deps-upgrade.json";

/// One file's content before and after the edit; `before` is `None` when the
/// file did not exist.
#[derive(Debug, Serialize, Deserialize)]
struct Edit {
    before: Option<String>,
    after: String,
}

#[derive(Debug, Serialize, Deserialize)]
struct Record {
    manifest: Edit,
    lock: Edit,
}

impl Record {
    /// The manifest first: a build reads it before it takes the lock, and a new
    /// manifest with an old lockfile resolves to the new versions, while an old
    /// manifest with a new lockfile would undo the edit.
    fn files<'a>(&'a self, project_root: &Utf8Path) -> [(Utf8PathBuf, &'a Edit); 2] {
        [
            (project_root.join("beamtalk.toml"), &self.manifest),
            (project_root.join(LOCKFILE_NAME), &self.lock),
        ]
    }
}

fn record_path(project_root: &Utf8Path) -> Utf8PathBuf {
    BuildLayout::new(project_root)
        .build_root()
        .join(RECORD_NAME)
}

/// The file's content, or `None` when there is no such file.
fn read_optional(path: &Utf8Path) -> Result<Option<String>> {
    match std::fs::read_to_string(path) {
        Ok(content) => Ok(Some(content)),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(e) => Err(e)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read '{path}'")),
    }
}

fn write(path: &Utf8Path, content: &str) -> Result<()> {
    write_atomic(path, content, ".beamtalk-manifest.")
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write '{path}'"))
}

/// Replace the manifest and the lockfile of the project at `project_root`. The
/// caller holds the project build lock.
///
/// `manifest_before` is the manifest the new one was made from: if the file
/// holds something else by now, the user has edited it, and nothing is written.
///
/// # Errors
///
/// If a file cannot be written; both are then as they were, unless putting
/// them back failed too, which the error says.
pub(crate) fn replace_both(
    project_root: &Utf8Path,
    manifest_before: &str,
    manifest: String,
    lock: String,
) -> Result<()> {
    let current = read_optional(&project_root.join("beamtalk.toml"))?;
    if current.as_deref() != Some(manifest_before) {
        miette::bail!(
            "beamtalk.toml was changed while its dependencies were being resolved. \
             Nothing was written; run the command again."
        );
    }
    let record = Record {
        manifest: Edit {
            before: current,
            after: manifest,
        },
        lock: Edit {
            before: read_optional(&project_root.join(LOCKFILE_NAME))?,
            after: lock,
        },
    };
    let path = record_path(project_root);
    let json = serde_json::to_string(&record).into_diagnostic()?;
    write(&path, &json)?;
    if let Err(error) = apply(project_root, &record) {
        return Err(match undo(project_root, &record) {
            Ok(()) => match remove_record(&path) {
                Ok(()) => error.wrap_err("beamtalk.toml and beamtalk.lock were left unchanged"),
                // Left there, the record would make the next command try again.
                Err(remove_error) => error.wrap_err(format!(
                    "beamtalk.toml and beamtalk.lock are as they were, but the next build or \
                     `deps` command will try to finish the upgrade ({remove_error}). To prevent \
                     that, delete '{path}'"
                )),
            },
            Err(undo_error) => error.wrap_err(format!(
                "Putting the files back failed too ({undo_error}); the next build or \
                 `deps` command finishes the upgrade"
            )),
        });
    }
    remove_record(&path)
}

fn apply(project_root: &Utf8Path, record: &Record) -> Result<()> {
    for (path, edit) in record.files(project_root) {
        if read_optional(&path)?.as_ref() != Some(&edit.after) {
            write(&path, &edit.after)?;
        }
    }
    Ok(())
}

fn undo(project_root: &Utf8Path, record: &Record) -> Result<()> {
    for (path, edit) in record.files(project_root) {
        let current = read_optional(&path)?;
        if current == edit.before {
            continue;
        }
        match &edit.before {
            Some(before) => write(&path, before)?,
            None => std::fs::remove_file(&path)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to remove '{path}'"))?,
        }
    }
    Ok(())
}

fn remove_record(path: &Utf8Path) -> Result<()> {
    match std::fs::remove_file(path) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove '{path}'")),
        _ => Ok(()),
    }
}

/// Finish an edit whose process was killed. If either file has been changed
/// since, it is the user's, and the record is dropped instead. The caller holds
/// the project build lock.
///
/// # Errors
///
/// If the record or a file cannot be read or written.
pub(crate) fn finish_interrupted(project_root: &Utf8Path) -> Result<()> {
    let path = record_path(project_root);
    let Some(json) = read_optional(&path)? else {
        return Ok(());
    };
    if let Ok(record) = serde_json::from_str::<Record>(&json) {
        let mut untouched = true;
        for (file, edit) in record.files(project_root) {
            let current = read_optional(&file)?;
            untouched &= current == edit.before || current.as_ref() == Some(&edit.after);
        }
        if untouched {
            apply(project_root, &record).wrap_err("Failed to finish an interrupted upgrade")?;
        }
    }
    remove_record(&path)
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::TempDir;

    const OLD: &str = "old manifest";

    fn project(lock: Option<&str>) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        std::fs::write(root.join("beamtalk.toml"), OLD).unwrap();
        if let Some(lock) = lock {
            std::fs::write(root.join(LOCKFILE_NAME), lock).unwrap();
        }
        (dir, root)
    }

    fn files(root: &Utf8Path) -> (String, Option<String>) {
        (
            std::fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
            read_optional(&root.join(LOCKFILE_NAME)).unwrap(),
        )
    }

    /// Leave the state a kill between the two renames leaves.
    fn interrupt(root: &Utf8Path, manifest_written: bool) {
        let record = Record {
            manifest: Edit {
                before: Some(OLD.into()),
                after: "new manifest".into(),
            },
            lock: Edit {
                before: Some("old lock".into()),
                after: "new lock".into(),
            },
        };
        write(&record_path(root), &serde_json::to_string(&record).unwrap()).unwrap();
        if manifest_written {
            std::fs::write(root.join("beamtalk.toml"), "new manifest").unwrap();
        }
    }

    #[test]
    fn replaces_both_and_leaves_no_record() {
        for lock in [None, Some("old lock")] {
            let (_dir, root) = project(lock);
            replace_both(&root, OLD, "new manifest".into(), "new lock".into()).unwrap();
            assert_eq!(
                files(&root),
                ("new manifest".into(), Some("new lock".into()))
            );
            assert!(!record_path(&root).exists());
        }
    }

    #[test]
    fn a_manifest_edited_meanwhile_is_not_overwritten() {
        let (_dir, root) = project(None);
        let err = replace_both(&root, "something else", "new".into(), "lock".into()).unwrap_err();
        assert!(err.to_string().contains("was changed"), "{err}");
        assert_eq!(files(&root), (OLD.into(), None));
    }

    #[test]
    fn undo_puts_the_manifest_back_and_removes_a_new_lockfile() {
        let (_dir, root) = project(None);
        let record = Record {
            manifest: Edit {
                before: Some(OLD.into()),
                after: "new manifest".into(),
            },
            lock: Edit {
                before: None,
                after: "new lock".into(),
            },
        };
        apply(&root, &record).unwrap();
        undo(&root, &record).unwrap();
        assert_eq!(files(&root), (OLD.into(), None));
    }

    #[test]
    fn taking_the_build_lock_finishes_an_interrupted_edit() {
        for manifest_written in [false, true] {
            let (_dir, root) = project(Some("old lock"));
            interrupt(&root, manifest_written);
            let env = beamtalk_cli::env::Env::from_process();
            drop(crate::commands::dir_lock::lock_project_build(&env, &root).unwrap());
            assert_eq!(
                files(&root),
                ("new manifest".into(), Some("new lock".into()))
            );
            assert!(!record_path(&root).exists());
        }
    }

    #[test]
    fn an_edit_made_after_the_interruption_wins() {
        let (_dir, root) = project(Some("old lock"));
        interrupt(&root, true);
        std::fs::write(root.join("beamtalk.toml"), "by hand").unwrap();
        finish_interrupted(&root).unwrap();
        assert_eq!(files(&root), ("by hand".into(), Some("old lock".into())));
        assert!(!record_path(&root).exists());
    }
}
