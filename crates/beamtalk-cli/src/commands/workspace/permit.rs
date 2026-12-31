// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The permit of a node that boots (BT-7408).
//!
//! Between its spawn and the moment it writes its PID, nothing says that a node is
//! there. If the CLI that started it is killed in that time, a `workspace stop` can't
//! find the node. So the node needs a permit to go on: a file with a name of its own,
//! written before the node is spawned.
//!
//! The node takes the permit by renaming it, writes its PID into it, and makes it the PID
//! file (`beamtalk_boot_report:take_permit/3`). As long as a permit is there, its node has
//! no PID on record. But its command line has the permit's name, whatever the node has got
//! to: that finds it, and [`revoke`] ends it (BT-7478). A node without a permit ends itself.
//!
//! **DDD Context:** CLI

use std::fs;
use std::io;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use beamtalk_process::command_line;
use beamtalk_workspace::pid_liveness::{
    kill_process, proc_start_time, still_same_process, wait_until_ended,
};

use crate::commands::cookie_env;

/// Extension of a permit that no node has taken.
const FREE: &str = "permit";
/// Extension of a permit that a node has taken, until that is its PID file.
const TAKEN: &str = "taken";

/// How long a killed process may take to be gone.
const END_LIMIT: Duration = Duration::from_secs(10);

/// The permit of one node: where it is, and where the node puts it when it takes it. Its
/// start keeps it until the node is there. Dropping it leaves a node that has not taken it
/// to end itself.
#[derive(Debug)]
pub(super) struct Permit {
    pub free: PathBuf,
    pub taken: PathBuf,
}

impl Permit {
    /// Note the private directory `cookie_home` that the node boots with, and removes once
    /// it is up: [`revoke`] removes it for a node that doesn't get there.
    pub(super) fn note_cookie_home(&self, cookie_home: &Path) -> io::Result<()> {
        fs::write(&self.free, cookie_home.as_os_str().as_encoded_bytes())
    }
}

impl Drop for Permit {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.free);
    }
}

/// Permit one node to boot in the workspace directory `dir`.
///
/// # Errors
///
/// The file can't be written.
pub(super) fn grant(dir: &Path) -> io::Result<Permit> {
    let file = tempfile::Builder::new()
        .prefix("node-")
        .suffix(&format!(".{FREE}"))
        .tempfile_in(dir)?;
    let (_, free) = file.keep().map_err(|e| e.error)?;
    let taken = free.with_extension(TAKEN);
    Ok(Permit { free, taken })
}

/// End the nodes that have no PID on record yet, and take back their permits. `false` if
/// there was no permit. Call it with the workspace's lock held: a start that goes on holds
/// that, and so does one that is killed until its node has the command line of a node.
///
/// # Errors
///
/// A node is still there. Then its permit is too, for the next one who looks.
pub(super) fn revoke(dir: &Path) -> io::Result<bool> {
    let permits = permits(dir)?;
    for permit in &permits {
        end_node_of(&permit.with_extension(FREE))?;
    }
    for permit in &permits {
        if let Ok(cookie_home) = fs::read_to_string(permit) {
            cookie_env::remove_left_behind(Path::new(&cookie_home));
        }
        for file in [permit.clone(), permit.with_extension(TAKEN)] {
            match fs::remove_file(file) {
                Err(e) if e.kind() != io::ErrorKind::NotFound => return Err(e),
                _ => {}
            }
        }
    }
    Ok(!permits.is_empty())
}

/// Whether a node has a permit and no PID on record yet.
///
/// # Errors
///
/// `dir` can't be read.
pub(super) fn is_granted(dir: &Path) -> io::Result<bool> {
    Ok(!permits(dir)?.is_empty())
}

/// End every process that was started with the permit `free`, until there is none.
fn end_node_of(free: &Path) -> io::Result<()> {
    let name = free.file_name().unwrap_or_default().to_string_lossy();
    let deadline = Instant::now() + END_LIMIT;
    // A process can be missed while it is forked, so one look that finds none isn't enough.
    let mut looks_without = 0;
    while looks_without < 2 {
        let found = command_line::running_with(&name)?;
        if found.is_empty() {
            looks_without += 1;
            continue;
        }
        looks_without = 0;
        for pid in found {
            let started = proc_start_time(pid);
            kill_process(pid, None, || still_same_process(pid, started))
                .map_err(|e| io::Error::other(format!("process {pid} can't be ended: {e}")))?;
            let left = deadline.saturating_duration_since(Instant::now());
            if !wait_until_ended(pid, started, left) {
                return Err(io::Error::other(format!(
                    "process {pid} was killed but is still there after {} s",
                    END_LIMIT.as_secs()
                )));
            }
        }
    }
    Ok(())
}

/// The permits in `dir`, free or taken; none if there is no such directory.
fn permits(dir: &Path) -> io::Result<Vec<PathBuf>> {
    let mut found = Vec::new();
    // One after the other: a permit that is taken meanwhile is found as a taken one.
    for extension in [FREE, TAKEN] {
        let entries = match fs::read_dir(dir) {
            Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
            entries => entries?,
        };
        for entry in entries {
            let path = entry?.path();
            if path.extension().is_some_and(|ext| ext == extension) {
                found.push(path);
            }
        }
    }
    Ok(found)
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_workspace::pid_liveness::is_process_alive;

    /// A process with the permit in its command line that never gets to take it: it waits
    /// for input that never comes.
    fn stuck_node(permit: &Permit) -> std::process::Child {
        let search = if cfg!(windows) { "findstr" } else { "grep" };
        std::process::Command::new(search)
            .arg(&permit.free)
            .stdin(std::process::Stdio::piped())
            .spawn()
            .unwrap()
    }

    #[test]
    fn a_node_without_a_pid_on_record_is_ended_however_slow_it_is() {
        let dir = tempfile::tempdir().unwrap();
        assert!(!revoke(dir.path()).unwrap(), "there is no permit");

        for taken in [false, true] {
            let permit = grant(dir.path()).unwrap();
            let other = grant(tempfile::tempdir().unwrap().path()).unwrap();
            let (mut node, mut others) = (stuck_node(&permit), stuck_node(&other));
            if taken {
                fs::rename(&permit.free, &permit.taken).unwrap();
            }
            assert!(revoke(dir.path()).unwrap());
            assert!(!is_process_alive(node.id()), "taken: {taken}");
            assert!(is_process_alive(others.id()), "it has another permit");
            assert!(permits(dir.path()).unwrap().is_empty());
            node.wait().unwrap();
            others.kill().unwrap();
            others.wait().unwrap();
        }
    }

    /// The start was killed before it spawned its node. No time is spent waiting for one.
    #[test]
    fn a_permit_without_a_node_is_taken_back_with_its_cookie() {
        let dir = tempfile::tempdir().unwrap();
        let cookie_home = cookie_env::CookieHome::new("secret").unwrap();
        let permit = grant(dir.path()).unwrap();
        permit.note_cookie_home(cookie_home.path()).unwrap();
        assert!(revoke(dir.path()).unwrap());
        assert!(!permit.free.exists());
        assert!(!cookie_home.path().exists());
        assert!(!revoke(dir.path()).unwrap());
    }

    #[test]
    fn a_directory_that_cannot_be_read_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        assert!(!revoke(&dir.path().join("gone")).unwrap());
        let file = dir.path().join("file");
        fs::write(&file, "").unwrap();
        assert!(revoke(&file).is_err());
    }
}
