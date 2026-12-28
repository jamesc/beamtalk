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

/// The modification time and the length of a file. The length too, since a file can be written
/// twice within the resolution of the time (BT-4365).
pub type Stamp = (SystemTime, u64);

/// The stamp of the file at `path`, or `None` when it has none.
#[must_use]
pub fn stamp(path: &Path) -> Option<Stamp> {
    metadata_stamp(&std::fs::metadata(path).ok()?)
}

/// The stamp in the result of a stat.
#[must_use]
pub fn metadata_stamp(metadata: &std::fs::Metadata) -> Option<Stamp> {
    Some((metadata.modified().ok()?, metadata.len()))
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

/// A file whose time is not older than this is not remembered: it can be written again with the
/// same time and the same length. Some file systems count in steps of two seconds.
const SETTLED_AFTER: Duration = Duration::from_secs(3);

/// Upper bound on the files that are remembered. More than that evicts everything.
const MOST_FILES: usize = 20_000;

type Remembered = HashMap<Utf8PathBuf, (Stamp, Arc<FileDeclarations>)>;

fn remembered() -> std::sync::MutexGuard<'static, Remembered> {
    static FILES: LazyLock<Mutex<Remembered>> = LazyLock::new(Mutex::default);
    FILES.lock().unwrap_or_else(PoisonError::into_inner)
}

/// What the file at `path` declares, or `None` when it cannot be read.
#[must_use]
pub fn of_file(path: &Utf8Path) -> Option<Arc<FileDeclarations>> {
    // Before the read: a write in between gives the file another stamp than this one.
    let stamp = stamp(path.as_std_path());
    if let Some(stamp) = stamp
        && let Some((of, declarations)) = remembered().get(path)
        && *of == stamp
    {
        return Some(Arc::clone(declarations));
    }
    let now = SystemTime::now();
    let source = std::fs::read_to_string(path).ok()?;
    let declarations = Arc::new(parse(&source));
    let mut files = remembered();
    match stamp {
        Some(stamp)
            if now
                .duration_since(stamp.0)
                .is_ok_and(|age| age > SETTLED_AFTER) =>
        {
            if files.len() >= MOST_FILES {
                files.clear();
            }
            files.insert(path.to_path_buf(), (stamp, Arc::clone(&declarations)));
        }
        _ => {
            files.remove(path);
        }
    }
    Some(declarations)
}

fn parse(source: &str) -> FileDeclarations {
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

    fn file(dir: &tempfile::TempDir) -> Utf8PathBuf {
        Utf8PathBuf::from_path_buf(dir.path().join("a.bt")).expect("utf-8 path")
    }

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

    fn classes(path: &Utf8Path) -> Vec<String> {
        of_file(path).expect("readable").classes.clone()
    }

    const OLD: Duration = Duration::from_mins(1);

    #[test]
    fn says_what_the_file_declares() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = file(&dir);
        write(
            &path,
            "type Size = Integer\n\nProtocol define: Sized\n  size -> Integer\n\n\
             Object subclass: A\n  one => 1\n",
            OLD,
        );
        let found = of_file(&path).expect("readable");
        assert_eq!(found.classes, ["A"]);
        assert_eq!(found.protocols, ["Sized"]);
        assert_eq!(found.type_aliases.len(), 1);
        assert_eq!(found.type_aliases[0].name, "Size");
        assert!(found.complete);
        write(&path, "Object subclass: A\n  one => (\n", OLD);
        assert!(!of_file(&path).expect("readable").complete);
    }

    #[test]
    fn an_unchanged_file_is_parsed_once() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = file(&dir);
        write(&path, "Object subclass: A\n", OLD);
        let first = of_file(&path).expect("readable");
        assert!(Arc::ptr_eq(&first, &of_file(&path).expect("readable")));
    }

    #[test]
    fn a_change_of_the_time_or_of_the_length_is_seen() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = file(&dir);
        let time = write(&path, "Object subclass: A\n", OLD);
        assert_eq!(classes(&path), ["A"]);
        std::fs::write(&path, "Object subclass: Longer\n").expect("write");
        set_time(&path, time);
        assert_eq!(classes(&path), ["Longer"]);
        std::fs::write(&path, "Object subclass: Lunger\n").expect("write");
        set_time(&path, time - OLD);
        assert_eq!(classes(&path), ["Lunger"]);
        std::fs::remove_file(&path).expect("remove");
        assert!(of_file(&path).is_none());
    }

    /// It can be written again within the same step of the clock.
    #[test]
    fn a_file_that_was_just_written_is_read_again() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = file(&dir);
        let time = write(&path, "Object subclass: A\n", Duration::ZERO);
        assert_eq!(classes(&path), ["A"]);
        std::fs::write(&path, "Object subclass: B\n").expect("write");
        set_time(&path, time);
        assert_eq!(classes(&path), ["B"]);
    }
}
