// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The starts of a workspace that are under way, before it has a node (BT-7373).
//!
//! A start compiles the project first, which can take minutes. Until the node is
//! there, these records are all that says so: one file per start in the workspace's
//! `starts` directory, with the process that does it. A record of a process that has
//! ended counts for nothing, so a killed start needs no cleaning up.
//!
//! The name of a record says how far the start is. Until it [`claim`](StartRecord::claim)s
//! its node, `workspace stop` can [`cancel`](Start::cancel) it. Claiming renames the
//! record and cancelling removes it, so only one of the two succeeds. After that the
//! start holds the workspace's lock, and a stop waits for the node to stop it.

use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU32, Ordering};

use crate::pid_liveness::{is_process_alive, proc_start_time, still_same_process};

/// The directory of the records in a workspace's directory.
const STARTS_DIR: &str = "starts";
/// Extension of a start that has no node yet and can be cancelled.
const PREPARING: &str = "preparing";
/// Extension of a start that has claimed the node.
const NODE: &str = "node";

/// This process's own start of a workspace. Dropping it removes the record.
#[derive(Debug)]
pub struct StartRecord {
    path: PathBuf,
}

impl StartRecord {
    /// Record in the workspace directory `workspace_dir` that this process starts it.
    ///
    /// # Errors
    ///
    /// The record can't be written.
    pub fn write(workspace_dir: &Path) -> io::Result<Self> {
        static COUNT: AtomicU32 = AtomicU32::new(0);

        let dir = workspace_dir.join(STARTS_DIR);
        fs::create_dir_all(&dir)?;
        for start in all_in(workspace_dir) {
            if !start.is_alive() {
                let _ = fs::remove_file(&start.path);
            }
        }
        let pid = std::process::id();
        let name = format!("{pid}-{}", COUNT.fetch_add(1, Ordering::Relaxed));
        let started = proc_start_time(pid).map_or_else(String::new, |time| time.to_string());
        // Renamed into place, so that nobody reads half of it.
        let staged = dir.join(format!("{name}.tmp"));
        fs::write(&staged, started)?;
        let path = dir.join(format!("{name}.{PREPARING}"));
        fs::rename(&staged, &path)?;
        Ok(Self { path })
    }

    /// Go on to start the node. Call it with the workspace's lock held. `false` when
    /// the start has been cancelled.
    ///
    /// # Errors
    ///
    /// The record can't be renamed, for another reason than that it is gone.
    pub fn claim(&mut self) -> io::Result<bool> {
        let claimed = self.path.with_extension(NODE);
        match fs::rename(&self.path, &claimed) {
            Ok(()) => {
                self.path = claimed;
                Ok(true)
            }
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(false),
            Err(e) => Err(e),
        }
    }
}

impl Drop for StartRecord {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.path);
    }
}

/// A recorded start of some process.
#[derive(Debug)]
pub struct Start {
    path: PathBuf,
    /// The process that starts the workspace.
    pub pid: u32,
    /// When that process started, to tell it from a later one with its PID.
    pub start_time: Option<u64>,
}

impl Start {
    fn read(path: PathBuf) -> Option<Self> {
        let known = matches!(path.extension()?.to_str()?, PREPARING | NODE);
        let pid = path
            .file_stem()?
            .to_str()?
            .split('-')
            .next()?
            .parse()
            .ok()?;
        let start_time = fs::read_to_string(&path).ok()?.trim().parse().ok();
        known.then_some(Self {
            path,
            pid,
            start_time,
        })
    }

    fn is_alive(&self) -> bool {
        self.start_time.is_some()
            && is_process_alive(self.pid)
            && still_same_process(self.pid, self.start_time)
    }

    /// Keep this start from starting a node. `false` when it is too late for that, or
    /// the start is over. The process goes on until it notices or is killed.
    #[must_use]
    pub fn cancel(&self) -> bool {
        self.path.extension().is_some_and(|ext| ext == PREPARING)
            && fs::remove_file(&self.path).is_ok()
    }
}

/// The starts under way of the workspace in `workspace_dir`.
#[must_use]
pub fn under_way(workspace_dir: &Path) -> Vec<Start> {
    all_in(workspace_dir).filter(Start::is_alive).collect()
}

fn all_in(workspace_dir: &Path) -> impl Iterator<Item = Start> {
    fs::read_dir(workspace_dir.join(STARTS_DIR))
        .into_iter()
        .flatten()
        .flatten()
        .filter_map(|entry| Start::read(entry.path()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_start_is_under_way_until_it_is_over() {
        let dir = tempfile::tempdir().unwrap();
        assert!(under_way(dir.path()).is_empty());

        let mut first = StartRecord::write(dir.path()).unwrap();
        let second = StartRecord::write(dir.path()).unwrap();
        assert_eq!(under_way(dir.path()).len(), 2);
        assert_eq!(under_way(dir.path())[0].pid, std::process::id());

        assert!(first.claim().unwrap());
        assert_eq!(under_way(dir.path()).len(), 2);
        drop((first, second));
        assert!(under_way(dir.path()).is_empty());
    }

    #[test]
    fn a_start_is_cancelled_or_claimed_but_not_both() {
        let dir = tempfile::tempdir().unwrap();
        let mut cancelled = StartRecord::write(dir.path()).unwrap();
        let seen = under_way(dir.path());
        assert!(seen[0].cancel());
        assert!(!seen[0].cancel(), "it is cancelled already");
        assert!(!cancelled.claim().unwrap());

        let mut claimed = StartRecord::write(dir.path()).unwrap();
        let before = under_way(dir.path());
        assert!(claimed.claim().unwrap());
        assert!(!before[0].cancel());
        assert!(!under_way(dir.path())[0].cancel());
        assert_eq!(under_way(dir.path()).len(), 1);
    }

    #[test]
    fn the_record_of_a_process_that_ended_counts_for_nothing_and_goes() {
        let dir = tempfile::tempdir().unwrap();
        let starts = dir.path().join(STARTS_DIR);
        fs::create_dir_all(&starts).unwrap();
        // Another process that had this PID, and one whose start time is unknown.
        let own = std::process::id();
        let stale = [
            starts.join(format!("{own}-90.{PREPARING}")),
            starts.join(format!("{own}-91.{NODE}")),
        ];
        fs::write(&stale[0], "1").unwrap();
        fs::write(&stale[1], "").unwrap();
        assert!(under_way(dir.path()).is_empty());

        let _own = StartRecord::write(dir.path()).unwrap();
        assert_eq!(under_way(dir.path()).len(), 1);
        assert!(stale.iter().all(|path| !path.exists()));
    }
}
