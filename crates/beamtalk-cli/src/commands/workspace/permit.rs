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
//! file (`beamtalk_boot_report:take_permit/4`). [`withdraw`] removes it. Only one of the
//! two succeeds: the node ends itself, or its PID file is about to be there. A node that
//! ends itself says so first, in a file too ([`has_ended`]).
//!
//! **DDD Context:** CLI

use std::fs;
use std::io;
use std::path::{Path, PathBuf};

/// Extension of a permit that no node has taken.
const FREE: &str = "permit";
/// Extension of a permit that a node has taken, until that is its PID file.
const TAKEN: &str = "taken";
/// Extension of what a node leaves that found no permit and ends itself.
const ENDED: &str = "ended";

/// The permit of one node: where it is, where the node puts it when it takes it, and the
/// file by which a node without it says that it ends. Its
/// start keeps it until the node is there. Dropping it ends a node that has not taken it.
#[derive(Debug)]
pub(super) struct Permit {
    pub free: PathBuf,
    pub taken: PathBuf,
    pub ended: PathBuf,
}

impl Drop for Permit {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.free);
    }
}

/// What became of the permits of a workspace.
#[derive(Debug, PartialEq, Eq)]
pub(super) enum Withdrawn {
    /// There was none: no node boots.
    None,
    /// The node of a start ends itself, if there is one.
    InTime,
    /// A node has taken it, and is about to write its PID.
    TooLate,
}

/// Permit one node to boot in the workspace directory `dir`.
///
/// # Errors
///
/// The file can't be written.
pub(super) fn grant(dir: &Path) -> io::Result<Permit> {
    // Of a node that nobody waited for.
    forget(dir, ENDED);
    let file = tempfile::Builder::new()
        .prefix("node-")
        .suffix(&format!(".{FREE}"))
        .tempfile_in(dir)?;
    let (_, free) = file.keep().map_err(|e| e.error)?;
    let taken = free.with_extension(TAKEN);
    let ended = free.with_extension(ENDED);
    Ok(Permit { free, taken, ended })
}

/// Take back the permits in `dir`. Call it with the workspace's lock held: a start that
/// goes on holds that, and needs its permit.
///
/// # Errors
///
/// The directory can't be read, or a permit can't be removed for another reason than that
/// a node has taken it.
pub(super) fn withdraw(dir: &Path) -> io::Result<Withdrawn> {
    let mut withdrawn = Withdrawn::None;
    for path in with_extension(dir, FREE)? {
        match fs::remove_file(&path) {
            Ok(()) => withdrawn = Withdrawn::InTime,
            Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(Withdrawn::TooLate),
            Err(e) => return Err(e),
        }
    }
    if !with_extension(dir, TAKEN)?.is_empty() {
        withdrawn = Withdrawn::TooLate;
    }
    Ok(withdrawn)
}

/// Remove what a node left that ended after it had taken its permit.
pub(super) fn forget_taken(dir: &Path) {
    forget(dir, TAKEN);
}

/// Whether a node whose permit was withdrawn has said that it ends itself.
pub(super) fn has_ended(dir: &Path) -> bool {
    with_extension(dir, ENDED).is_ok_and(|found| !found.is_empty())
}

fn forget(dir: &Path, extension: &str) {
    for path in with_extension(dir, extension).unwrap_or_default() {
        let _ = fs::remove_file(path);
    }
}

/// The files in `dir` with `extension`; none if there is no such directory.
fn with_extension(dir: &Path, extension: &str) -> io::Result<Vec<PathBuf>> {
    let entries = match fs::read_dir(dir) {
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok(Vec::new()),
        entries => entries?,
    };
    let mut found = Vec::new();
    for entry in entries {
        let path = entry?.path();
        if path.extension().is_some_and(|ext| ext == extension) {
            found.push(path);
        }
    }
    Ok(found)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_permit_is_taken_or_withdrawn_but_not_both() {
        let dir = tempfile::tempdir().unwrap();
        assert_eq!(withdraw(dir.path()).unwrap(), Withdrawn::None);

        let permit = grant(dir.path()).unwrap();
        assert_eq!(withdraw(dir.path()).unwrap(), Withdrawn::InTime);
        assert!(fs::rename(&permit.free, &permit.taken).is_err());
        assert_eq!(withdraw(dir.path()).unwrap(), Withdrawn::None);

        // The permit of the next node is another one.
        let next = grant(dir.path()).unwrap();
        assert_ne!(next.free, permit.free);
        fs::rename(&next.free, &next.taken).unwrap();
        assert_eq!(withdraw(dir.path()).unwrap(), Withdrawn::TooLate);
        forget_taken(dir.path());
        assert_eq!(withdraw(dir.path()).unwrap(), Withdrawn::None);
    }

    #[test]
    fn a_node_without_a_permit_says_that_it_ends_until_the_next_one_starts() {
        let dir = tempfile::tempdir().unwrap();
        let permit = grant(dir.path()).unwrap();
        assert!(!has_ended(dir.path()));
        fs::write(&permit.ended, "").unwrap();
        assert!(has_ended(dir.path()));
        let _next = grant(dir.path()).unwrap();
        assert!(!has_ended(dir.path()));
    }

    #[test]
    fn a_directory_that_cannot_be_read_is_an_error() {
        let dir = tempfile::tempdir().unwrap();
        assert_eq!(withdraw(&dir.path().join("gone")).unwrap(), Withdrawn::None);
        let file = dir.path().join("file");
        fs::write(&file, "").unwrap();
        assert!(withdraw(&file).is_err());
    }
}
