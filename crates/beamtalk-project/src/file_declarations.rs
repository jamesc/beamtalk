// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What each source file of a project declares, remembered per file (BT-7321).
//!
//! **DDD Context:** Build System
//!
//! Several checks need the names that all files of a project declare: the compiler port's project
//! scope, and the clash check of [`crate::package_class_names`]. Each of them notices that some
//! file changed, and has to look at all of them again. Parsing a project of a few hundred files
//! takes much longer than compiling the one that changed, so a file is parsed again only when its
//! [`Stamp`] is another one, and once for all who ask.

use std::collections::HashMap;
use std::path::Path;
use std::sync::{Arc, LazyLock, Mutex, PoisonError};
use std::time::{Duration, SystemTime};

use beamtalk_core::semantic_analysis::alias_registry::{AliasInfo, AliasRegistry};
use beamtalk_core::source_analysis::Severity;
use camino::{Utf8Path, Utf8PathBuf};

/// What tells one state of a file from another without reading it.
///
/// The modification time is not enough. Two writes can be within its resolution (BT-4365), and
/// `mv`, `cp -p` or `rsync -t` put another file in the place, with a time from before. So the
/// length is in it, and which file it is.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct Stamp {
    modified: SystemTime,
    length: u64,
    identity: Identity,
}

/// The inode, and the time of its last change, which no program can set: a write, a rename and a
/// change of the modification time all give a new one. As `git` does.
#[cfg(unix)]
type Identity = (u64, SystemTime);
/// The time when the file was created, which it keeps when it is renamed. That is less: a file that
/// takes the place of another one within seconds can get the time of that one.
#[cfg(not(unix))]
type Identity = Option<SystemTime>;

#[cfg(unix)]
fn identity(metadata: &std::fs::Metadata) -> Identity {
    use std::os::unix::fs::MetadataExt;
    let since = Duration::new(
        u64::try_from(metadata.ctime()).unwrap_or(0),
        u32::try_from(metadata.ctime_nsec()).unwrap_or(0),
    );
    (metadata.ino(), SystemTime::UNIX_EPOCH + since)
}

#[cfg(not(unix))]
fn identity(metadata: &std::fs::Metadata) -> Identity {
    metadata.created().ok()
}

impl Stamp {
    /// Whether the file can be written again and keep this stamp, as it was changed so shortly
    /// before `now` that the clock of the file system may not have moved on.
    fn is_fresh(&self, now: SystemTime) -> bool {
        #[cfg(unix)]
        let changed = self.identity.1;
        #[cfg(not(unix))]
        let changed = self.modified.max(self.identity.unwrap_or(self.modified));
        // A time in the future says nothing.
        now.duration_since(changed)
            .map_or(true, |age| age <= SETTLED_AFTER)
    }
}

/// The stamp of the file at `path`, or `None` when it has none.
#[must_use]
pub fn stamp(path: &Path) -> Option<Stamp> {
    metadata_stamp(&std::fs::metadata(path).ok()?)
}

/// The stamp in the result of a stat.
#[must_use]
pub fn metadata_stamp(metadata: &std::fs::Metadata) -> Option<Stamp> {
    Some(Stamp {
        modified: metadata.modified().ok()?,
        length: metadata.len(),
        identity: identity(metadata),
    })
}

/// What one source file declares.
#[derive(Debug)]
pub struct FileDeclarations {
    /// The names of its classes.
    pub classes: Vec<String>,
    /// The names of its protocols.
    pub protocols: Vec<String>,
    /// Its `type` aliases, without a package and a file ([`AliasRegistry::in_package`]).
    pub type_aliases: Vec<AliasInfo>,
    /// Whether it was parsed without an error. The parser may have dropped a declaration that it
    /// could not read.
    pub complete: bool,
}

/// What changed more shortly ago is not remembered. Some file systems count in steps of two seconds.
const SETTLED_AFTER: Duration = Duration::from_secs(3);

/// Upper bound on the files that are remembered. More than that evicts everything.
const MOST_FILES: usize = 20_000;

type Remembered = HashMap<Utf8PathBuf, (Stamp, Arc<FileDeclarations>)>;

fn remembered() -> std::sync::MutexGuard<'static, Remembered> {
    static FILES: LazyLock<Mutex<Remembered>> = LazyLock::new(Mutex::default);
    FILES.lock().unwrap_or_else(PoisonError::into_inner)
}

/// What the file at `path` declares, or `None` when it cannot be read. That is the file on disk:
/// the text of an editor that is not saved is never in here.
#[must_use]
pub fn of_file(path: &Utf8Path) -> Option<Arc<FileDeclarations>> {
    of_file_at(path, SystemTime::now())
}

fn of_file_at(path: &Utf8Path, now: SystemTime) -> Option<Arc<FileDeclarations>> {
    // Before the read: a write in between gives the file another stamp than this one.
    let stamp = stamp(path.as_std_path());
    if let Some(stamp) = stamp
        && let Some((of, declarations)) = remembered().get(path)
        && *of == stamp
    {
        return Some(Arc::clone(declarations));
    }
    let found = std::fs::read_to_string(path)
        .ok()
        .map(|source| Arc::new(of_source(&source)));
    let mut files = remembered();
    match (stamp, &found) {
        (Some(stamp), Some(declarations)) if !stamp.is_fresh(now) => {
            if files.len() >= MOST_FILES {
                files.clear();
            }
            files.insert(path.to_path_buf(), (stamp, Arc::clone(declarations)));
        }
        _ => {
            files.remove(path);
        }
    }
    found
}

/// What a file with the text `source` declares.
#[must_use]
pub fn of_source(source: &str) -> FileDeclarations {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    let name = |name: &beamtalk_core::ast::Identifier| name.name.to_string();
    FileDeclarations {
        classes: module.classes.iter().map(|c| name(&c.name)).collect(),
        protocols: module.protocols.iter().map(|p| name(&p.name)).collect(),
        type_aliases: AliasRegistry::extract_alias_infos(&module),
        complete: !diagnostics.iter().any(|d| d.severity == Severity::Error),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const MINUTE: Duration = Duration::from_mins(1);

    fn temp() -> (tempfile::TempDir, Utf8PathBuf) {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).expect("utf-8 path");
        (dir, path)
    }

    /// Write a file whose modification time is `age` ago.
    fn write(path: &Utf8Path, source: &str, age: Duration) -> SystemTime {
        std::fs::write(path, source).expect("write");
        let time = SystemTime::now() - age;
        set_time(path, time);
        time
    }

    fn set_time(path: &Utf8Path, time: SystemTime) {
        let file = std::fs::File::options().write(true).open(path);
        file.expect("open").set_modified(time).expect("set time");
    }

    /// What is found a minute from now, when the files of the test have settled.
    fn later(path: &Utf8Path) -> Option<Arc<FileDeclarations>> {
        of_file_at(path, SystemTime::now() + MINUTE)
    }

    fn classes(path: &Utf8Path) -> Vec<String> {
        later(path).expect("readable").classes.clone()
    }

    #[test]
    fn says_what_the_file_declares() {
        let (_dir, root) = temp();
        let path = root.join("a.bt");
        write(
            &path,
            "type Size = Integer\n\nProtocol define: Sized\n  size -> Integer\n\n\
             Object subclass: A\n  one => 1\n",
            MINUTE,
        );
        let found = later(&path).expect("readable");
        assert_eq!(found.classes, ["A"]);
        assert_eq!(found.protocols, ["Sized"]);
        assert_eq!(found.type_aliases.len(), 1);
        assert_eq!(found.type_aliases[0].name, "Size");
        assert!(found.complete);
        write(&path, "Object subclass: A\n  one => (\n", MINUTE);
        assert!(!later(&path).expect("readable").complete);
    }

    #[test]
    fn an_unchanged_file_is_parsed_once() {
        let (_dir, root) = temp();
        let path = root.join("a.bt");
        write(&path, "Object subclass: A\n", MINUTE);
        let first = later(&path).expect("readable");
        assert!(Arc::ptr_eq(&first, &later(&path).expect("readable")));
    }

    #[test]
    fn a_change_of_the_time_or_of_the_length_is_seen() {
        let (_dir, root) = temp();
        let path = root.join("a.bt");
        let time = write(&path, "Object subclass: A\n", MINUTE);
        assert_eq!(classes(&path), ["A"]);
        std::fs::write(&path, "Object subclass: Longer\n").expect("write");
        set_time(&path, time);
        assert_eq!(classes(&path), ["Longer"]);
        // An older time, as another checkout can give it.
        std::fs::write(&path, "Object subclass: Lunger\n").expect("write");
        set_time(&path, time - MINUTE);
        assert_eq!(classes(&path), ["Lunger"]);
    }

    /// The new file has the time and the length of the one that was there. Windows can give it the
    /// creation time of that one as well, for some seconds.
    #[cfg(unix)]
    #[test]
    fn a_file_in_the_place_of_another_one_is_seen() {
        let (_dir, root) = temp();
        let (path, other) = (root.join("a.bt"), root.join("b.bt"));
        let time = write(&path, "Object subclass: A\n", MINUTE);
        write(&other, "Object subclass: B\n", MINUTE);
        set_time(&other, time);
        assert_eq!(
            (classes(&path), classes(&other)),
            (vec!["A".to_string()], vec!["B".to_string()])
        );
        std::fs::rename(&other, &path).expect("rename");
        assert_eq!(classes(&path), ["B"]);
        assert!(later(&other).is_none());
        assert!(!remembered().contains_key(&other));
    }

    #[test]
    fn a_file_that_is_gone_is_forgotten() {
        let (_dir, root) = temp();
        let path = root.join("a.bt");
        write(&path, "Object subclass: A\n", MINUTE);
        assert_eq!(classes(&path), ["A"]);
        std::fs::remove_file(&path).expect("remove");
        assert!(later(&path).is_none());
        assert!(!remembered().contains_key(&path));
    }

    /// It can be written again within the same step of the clock.
    #[test]
    fn a_file_that_was_just_written_is_not_remembered() {
        let (_dir, root) = temp();
        let path = root.join("a.bt");
        write(&path, "Object subclass: A\n", Duration::ZERO);
        assert!(of_file(&path).is_some());
        assert!(!remembered().contains_key(&path));
        assert!(later(&path).is_some());
        assert!(remembered().contains_key(&path));
        // Also when its own time says that it is old.
        #[cfg(unix)]
        {
            write(&path, "Object subclass: B\n", MINUTE);
            assert_eq!(of_file(&path).expect("readable").classes, ["B"]);
            assert!(!remembered().contains_key(&path));
        }
    }
}
