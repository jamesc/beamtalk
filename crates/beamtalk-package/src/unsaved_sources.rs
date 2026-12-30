// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The files that a running workspace has changed but not written (BT-7491), for a check of
//! the code as it is there. [`crate::lint_pipeline`] reads through them.

use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

use beamtalk_project::package::try_canonicalize;
use camino::{Utf8Path, Utf8PathBuf};

/// The texts of unsaved files. The default has none: every file is as on disk.
#[derive(Debug, Default, Clone)]
pub struct UnsavedSources {
    /// By canonical path; `None` for a file that is to be deleted.
    texts: BTreeMap<PathBuf, Option<String>>,
}

impl UnsavedSources {
    /// Notes that `path` has `text`, or that it is to be deleted.
    pub fn insert(&mut self, path: &Path, text: Option<String>) {
        self.texts.insert(canonical(path), text);
    }

    /// The text of `file`, as the workspace has it or from the disk.
    ///
    /// # Errors
    ///
    /// When the file isn't one of these and can't be read.
    pub fn read(&self, file: &Utf8Path) -> std::io::Result<String> {
        match self.texts.get(&canonical(file.as_std_path())) {
            Some(Some(text)) => Ok(text.clone()),
            _ => std::fs::read_to_string(file),
        }
    }

    /// Whether `file` is to be deleted.
    #[must_use]
    pub fn is_deleted(&self, file: &Utf8Path) -> bool {
        self.texts.get(&canonical(file.as_std_path())) == Some(&None)
    }

    /// Whether `file` is not on disk yet.
    #[must_use]
    pub fn is_new(&self, file: &Utf8Path) -> bool {
        !file.exists()
            && matches!(
                self.texts.get(&canonical(file.as_std_path())),
                Some(Some(_))
            )
    }

    /// The files below `dir` that are not on disk yet.
    #[must_use]
    pub fn new_below(&self, dir: &Utf8Path) -> Vec<Utf8PathBuf> {
        let root = canonical(dir.as_std_path());
        self.texts
            .iter()
            .filter(|(path, text)| text.is_some() && !path.exists())
            .filter_map(|(path, _)| path.strip_prefix(&root).ok())
            // Spelled as the files that a walk of `dir` finds.
            .filter_map(|below| Some(dir.join(Utf8Path::from_path(below)?)))
            .collect()
    }
}

/// The canonical form of `path`, also when its last parts don't exist.
pub(crate) fn canonical(path: &Path) -> PathBuf {
    match (path.exists(), path.parent(), path.file_name()) {
        (false, Some(parent), Some(name)) if parent != Path::new("") => {
            canonical(parent).join(name)
        }
        _ => try_canonicalize(path),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_of_the_workspace_replaces_that_of_the_disk() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        for name in ["changed.bt", "deleted.bt", "same.bt"] {
            std::fs::write(root.join(name), "disk").unwrap();
        }
        let mut unsaved = UnsavedSources::default();
        unsaved.insert(root.join("changed.bt").as_std_path(), Some("new".into()));
        unsaved.insert(root.join("deleted.bt").as_std_path(), None);
        unsaved.insert(root.join("sub/new.bt").as_std_path(), Some("new".into()));

        assert_eq!(unsaved.read(&root.join("changed.bt")).unwrap(), "new");
        assert_eq!(unsaved.read(&root.join("same.bt")).unwrap(), "disk");
        assert_eq!(unsaved.read(&root.join("sub/new.bt")).unwrap(), "new");
        assert!(unsaved.read(&root.join("none.bt")).is_err());
        assert!(unsaved.is_deleted(&root.join("deleted.bt")));
        assert!(!unsaved.is_deleted(&root.join("same.bt")));
        assert!(unsaved.is_new(&root.join("sub/new.bt")));
        assert!(!unsaved.is_new(&root.join("changed.bt")));
        assert_eq!(unsaved.new_below(&root), [root.join("sub/new.bt")]);
        assert!(unsaved.new_below(&root.join("other")).is_empty());
    }
}
