// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the list of projects remembers by itself (BT-7347): when a project was
//! last opened, and which ones the person took off the list.
//!
//! It never touches a workspace: one that was taken off the list keeps its
//! edits and drafts, and is back as soon as it is used again.
//!
//! **DDD Context:** Desktop Shell

use std::collections::BTreeMap;
use std::io;
use std::path::{Path, PathBuf};
use std::time::{SystemTime, UNIX_EPOCH};

use serde::{Deserialize, Serialize};

use crate::discovery::WorkspaceSummary;
use crate::error::Result;

/// The file with the list's memory. In a folder of its own below the broker's
/// state: every `.json` right in there is the record of a front.
///
/// # Errors
///
/// Returns an error if the home directory cannot be determined.
pub fn default_file() -> Result<PathBuf> {
    Ok(crate::reap::state_dir()?.join("list").join("projects.json"))
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
struct Times {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    opened: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    hidden: Option<u64>,
}

/// The times by workspace id, in seconds since 1970.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(transparent)]
pub struct Projects(BTreeMap<String, Times>);

impl Projects {
    /// Read `file`. One that is not there or can't be read remembers nothing:
    /// the list works without it.
    #[must_use]
    pub fn load(file: &Path) -> Self {
        let Ok(content) = std::fs::read_to_string(file) else {
            return Self::default();
        };
        serde_json::from_str(&content).unwrap_or_else(|e| {
            tracing::warn!(file = %file.display(), error = %e, "the list's memory can't be read");
            Self::default()
        })
    }

    /// Write `file`, whole or not at all.
    ///
    /// # Errors
    ///
    /// If the file can't be written.
    pub fn save(&self, file: &Path) -> io::Result<()> {
        if let Some(dir) = file.parent() {
            std::fs::create_dir_all(dir)?;
        }
        let part = file.with_extension("part");
        std::fs::write(&part, serde_json::to_vec_pretty(self)?)?;
        beamtalk_process::replace::replace(&part, file)
    }

    /// The workspace `id` was opened now; it is on the list again.
    pub fn opened(&mut self, id: &str) {
        self.0.insert(
            id.to_string(),
            Times {
                opened: Some(now()),
                hidden: None,
            },
        );
    }

    /// Take the workspace `id` off the list, until it is used again.
    pub fn hide(&mut self, id: &str) {
        self.0.entry(id.to_string()).or_default().hidden = Some(now());
    }

    /// When the project was last open: here, or by its last use elsewhere.
    #[must_use]
    pub fn last_open(&self, workspace: &WorkspaceSummary) -> Option<u64> {
        self.times(&workspace.id).opened.max(workspace.last_active)
    }

    /// Whether the person took it off the list and it was not used since.
    #[must_use]
    pub fn is_hidden(&self, workspace: &WorkspaceSummary) -> bool {
        !workspace.alive
            && self
                .times(&workspace.id)
                .hidden
                .is_some_and(|hidden| self.last_open(workspace).is_none_or(|last| last <= hidden))
    }

    fn times(&self, id: &str) -> Times {
        self.0.get(id).copied().unwrap_or_default()
    }
}

fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |since| since.as_secs())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn workspace(alive: bool, last_active: Option<u64>) -> WorkspaceSummary {
        WorkspaceSummary {
            id: "w1".to_string(),
            project_path: None,
            node_name: String::new(),
            alive,
            version: None,
            last_active,
            started: None,
            stopped_idle: false,
        }
    }

    #[test]
    fn the_later_of_opened_and_used_counts() {
        let mut projects = Projects::default();
        assert_eq!(projects.last_open(&workspace(false, None)), None);
        assert_eq!(projects.last_open(&workspace(false, Some(5))), Some(5));
        projects.opened("w1");
        assert!(projects.last_open(&workspace(false, Some(5))) > Some(5));
        assert_eq!(
            projects.last_open(&workspace(false, Some(u64::MAX))),
            Some(u64::MAX)
        );
    }

    #[test]
    fn a_project_off_the_list_is_back_when_it_is_used() {
        let mut projects = Projects::default();
        assert!(!projects.is_hidden(&workspace(false, Some(5))));
        projects.hide("w1");
        assert!(projects.is_hidden(&workspace(false, Some(5))));
        assert!(projects.is_hidden(&workspace(false, None)));
        assert!(!projects.is_hidden(&workspace(true, Some(5))));
        assert!(!projects.is_hidden(&workspace(false, Some(u64::MAX))));
        projects.opened("w1");
        assert!(!projects.is_hidden(&workspace(false, Some(5))));
    }

    #[test]
    fn the_memory_is_kept_in_a_file() {
        let dir = tempfile::TempDir::new().unwrap();
        let file = dir.path().join("list").join("projects.json");
        assert_eq!(Projects::load(&file), Projects::default());
        let mut projects = Projects::default();
        projects.opened("w1");
        projects.hide("w2");
        projects.save(&file).unwrap();
        assert_eq!(Projects::load(&file), projects);
        std::fs::write(&file, "{").unwrap();
        assert_eq!(Projects::load(&file), Projects::default());
    }
}
