// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The modules an installed Beamtalk ships, and the ones an older version
//! left beside them (BT-5877).
//!
//! **DDD Context:** Infrastructure (shared leaf of runtime discovery)
//!
//! Unpacking a release over an older one keeps every file the newer release
//! no longer has. A module that moved to another OTP application is then
//! there twice, and the code path decides which copy loads: 0.10.0 over
//! 0.9.0 ran 0.9.0's `beamtalk_native_text` and crashed at startup. No order
//! of the `-pa` directories is right for every move.
//!
//! So an install carries a list of the `.beam` files it ships
//! ([`MODULE_LIST_FILE`], written by `install_layout` in
//! `scripts/ci/just_recipes.py`), and runtime discovery
//! ([`crate::ffi_type_specs::find_runtime_dir_with_layout`]), which everything
//! that builds a code path goes through, removes the others once per process.
//! This is what `install.sh` does by replacing the whole directory. It lists
//! the application directories and opens no module.
//!
//! Files are removed only when the list is complete and of the running
//! binary's own version ([`set_toolchain_version`]), so a half-unpacked
//! archive or a mixed install loses nothing.

use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::OnceLock;

/// The list's path under the installed runtime directory (`lib/beamtalk`):
/// `version <version>`, `modules <count>`, then one `<app>/ebin/<module>.beam`
/// per line, relative to its `lib/` directory.
pub const MODULE_LIST_FILE: &str = "modules.txt";

static TOOLCHAIN_VERSION: OnceLock<&'static str> = OnceLock::new();

/// Tell runtime discovery which version this binary is. A binary that does
/// not say is never the one to clean up an install.
pub fn set_toolchain_version(version: &'static str) {
    let _ = TOOLCHAIN_VERSION.set(version);
}

/// What the module list says about an install.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum InstalledModules {
    /// No list, or one that is cut short: nothing is known.
    Unlisted,
    /// The list is of another version than the binary: files of two versions
    /// are mixed, or an archive is still being unpacked.
    OtherVersion(String),
    /// The `.beam` files the list does not name; none in a good install.
    Listed(Vec<Leftover>),
}

/// A `.beam` file in an application directory that this version does not ship.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Leftover {
    pub path: PathBuf,
    /// This version ships the module in another application, so this copy may
    /// load in its place.
    pub shadows: bool,
}

/// Older copies of current modules are in the install and cannot be removed.
/// The repair is part of the message, not a miette `help`: several callers
/// show only an error's text. One that replaces a "runtime not found" error
/// with its own advice passes this one on unchanged.
#[derive(Debug, thiserror::Error, miette::Diagnostic)]
#[error(
    "This Beamtalk install has old modules from an earlier version, which would be used \
     instead of the new ones, and they could not be removed ({cause}):\n{}\n\
     Delete these files, or delete the whole folder {} and install Beamtalk again.",
    display_paths(.files), .install.display()
)]
pub struct ShadowingModules {
    pub install: PathBuf,
    pub files: Vec<PathBuf>,
    pub cause: String,
}

fn display_paths(files: &[PathBuf]) -> String {
    files
        .iter()
        .map(|f| format!("  {}", f.display()))
        .collect::<Vec<_>>()
        .join("\n")
}

/// Compare the installed runtime directory with its module list. Changes nothing.
#[must_use]
pub fn inspect(runtime_dir: &Path, version: &str) -> InstalledModules {
    let list = std::fs::read_to_string(runtime_dir.join(MODULE_LIST_FILE)).unwrap_or_default();
    let Some((listed_version, apps)) = parse_list(&list) else {
        return InstalledModules::Unlisted;
    };
    if listed_version != version {
        return InstalledModules::OtherVersion(listed_version);
    }
    let mut leftovers = Vec::new();
    for (ebin, own) in &apps {
        let Ok(entries) = std::fs::read_dir(runtime_dir.join("lib").join(ebin)) else {
            continue;
        };
        for entry in entries.flatten() {
            let Ok(name) = entry.file_name().into_string() else {
                continue;
            };
            // Unpacking over a file on a case-insensitive disk keeps the old
            // spelling, so a name that differs only in case is the listed file.
            let name = name.to_lowercase();
            let is_beam = Path::new(&name).extension().is_some_and(|e| e == "beam");
            if is_beam && !own.contains(&name) {
                leftovers.push(Leftover {
                    path: entry.path(),
                    shadows: apps.values().any(|modules| modules.contains(&name)),
                });
            }
        }
    }
    leftovers.sort_by(|a, b| a.path.cmp(&b.path));
    InstalledModules::Listed(leftovers)
}

/// `(version, {"<app>/ebin" -> module file names in lower case})`, or `None`
/// for a list that is not whole.
fn parse_list(text: &str) -> Option<(String, HashMap<&str, HashSet<String>>)> {
    let mut lines = text.strip_suffix('\n')?.lines();
    let version = lines.next()?.strip_prefix("version ")?;
    let count: usize = lines.next()?.strip_prefix("modules ")?.parse().ok()?;
    let mut apps: HashMap<&str, HashSet<String>> = HashMap::new();
    let mut read = 0;
    for line in lines {
        let (ebin, file) = line.rsplit_once('/')?;
        apps.entry(ebin).or_default().insert(file.to_lowercase());
        read += 1;
    }
    (read == count && count > 0).then(|| (version.to_string(), apps))
}

/// Remove what an older version left in the installed `runtime_dir`, and say
/// so on stderr. A file that cannot be removed is an error only if it can load
/// in place of a current module; `beamtalk doctor` reports the others.
fn remove_leftovers(runtime_dir: &Path, version: &str) -> Result<(), ShadowingModules> {
    let InstalledModules::Listed(leftovers) = inspect(runtime_dir, version) else {
        return Ok(());
    };
    let mut removed = Vec::new();
    let mut shadowing = Vec::new();
    let mut cause = String::new();
    for Leftover { path, shadows } in leftovers {
        match std::fs::remove_file(&path) {
            Ok(()) => removed.push(path),
            // Another process that started at the same time was faster.
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
            Err(e) if shadows => {
                cause = e.to_string();
                shadowing.push(path);
            }
            Err(e) => tracing::warn!("could not remove the old module {}: {e}", path.display()),
        }
    }
    if !removed.is_empty() {
        beamtalk_process::errln!(
            "note: Beamtalk {version} was installed over an older version. Removed {} old \
             module file(s) that it does not use:\n{}",
            removed.len(),
            display_paths(&removed)
        );
    }
    if shadowing.is_empty() {
        return Ok(());
    }
    Err(ShadowingModules {
        install: runtime_dir.to_path_buf(),
        files: shadowing,
        cause,
    })
}

/// [`remove_leftovers`] for runtime discovery: once per process, and only in a
/// binary that called [`set_toolchain_version`]. A failure is repeated on
/// every call, so no later step runs on the old modules.
pub(crate) fn ensure_no_leftovers(runtime_dir: &Path) -> miette::Result<()> {
    static CLEAN: OnceLock<()> = OnceLock::new();
    let Some(version) = TOOLCHAIN_VERSION.get() else {
        return Ok(());
    };
    if CLEAN.get().is_none() {
        remove_leftovers(runtime_dir, version)?;
        let _ = CLEAN.set(());
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    const VERSION: &str = "0.10.0";

    fn write(dir: &Path, rel: &str) -> PathBuf {
        let path = dir.join(rel);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(&path, "beam").unwrap();
        path
    }

    /// An install of `VERSION` that ships `native_text` in the runtime app.
    fn install() -> tempfile::TempDir {
        let dir = tempfile::TempDir::new().unwrap();
        let modules = [
            "beamtalk_runtime/ebin/native_text.beam",
            "beamtalk_stdlib/ebin/bt@stdlib@set.beam",
        ];
        for m in modules {
            write(dir.path(), &format!("lib/{m}"));
        }
        write_list(dir.path(), VERSION, 2, &modules);
        dir
    }

    fn write_list(dir: &Path, version: &str, count: usize, modules: &[&str]) {
        std::fs::write(
            dir.join(MODULE_LIST_FILE),
            format!(
                "version {version}\nmodules {count}\n{}\n",
                modules.join("\n")
            ),
        )
        .unwrap();
    }

    #[test]
    fn a_clean_install_has_no_leftovers() {
        let dir = install();
        write(dir.path(), "lib/beamtalk_stdlib/ebin/beamtalk_stdlib.app");
        assert_eq!(
            inspect(dir.path(), VERSION),
            InstalledModules::Listed(vec![])
        );
    }

    /// The bug: the module moved from the stdlib to the runtime app.
    #[test]
    fn the_old_copy_of_a_moved_module_and_a_dropped_module_are_removed() {
        let dir = install();
        let moved = write(dir.path(), "lib/beamtalk_stdlib/ebin/native_text.beam");
        let dropped = write(dir.path(), "lib/beamtalk_runtime/ebin/gone.beam");
        assert_eq!(
            inspect(dir.path(), VERSION),
            InstalledModules::Listed(vec![
                Leftover {
                    path: dropped.clone(),
                    shadows: false
                },
                Leftover {
                    path: moved.clone(),
                    shadows: true
                },
            ])
        );
        remove_leftovers(dir.path(), VERSION).unwrap();
        assert!(!moved.exists() && !dropped.exists());
        assert!(
            dir.path()
                .join("lib/beamtalk_runtime/ebin/native_text.beam")
                .exists()
        );
        assert_eq!(
            inspect(dir.path(), VERSION),
            InstalledModules::Listed(vec![])
        );
    }

    /// A list that is absent, cut short or of another version removes nothing.
    #[test]
    fn an_unusable_list_removes_nothing() {
        let dir = install();
        let old = write(dir.path(), "lib/beamtalk_stdlib/ebin/native_text.beam");
        let list = dir.path().join(MODULE_LIST_FILE);
        let whole = std::fs::read_to_string(&list).unwrap();

        assert_eq!(
            inspect(dir.path(), "0.11.0"),
            InstalledModules::OtherVersion(VERSION.into())
        );
        remove_leftovers(dir.path(), "0.11.0").unwrap();

        // Every proper prefix, as an archive that is still being unpacked has.
        for end in 0..whole.len() {
            std::fs::write(&list, &whole[..end]).unwrap();
            assert_eq!(
                inspect(dir.path(), VERSION),
                InstalledModules::Unlisted,
                "{end}"
            );
        }
        std::fs::remove_file(&list).unwrap();
        remove_leftovers(dir.path(), VERSION).unwrap();
        assert!(old.exists());
    }

    #[test]
    fn a_name_that_differs_only_in_case_is_the_listed_file() {
        let dir = install();
        write_list(
            dir.path(),
            VERSION,
            1,
            &["beamtalk_runtime/ebin/Native_Text.beam"],
        );
        assert_eq!(
            inspect(dir.path(), VERSION),
            InstalledModules::Listed(vec![])
        );
    }

    /// A directory stands in for a file that cannot be removed: `remove_file`
    /// fails on it for every user, root included.
    #[test]
    fn a_leftover_that_cannot_be_removed_is_an_error_only_if_it_shadows() {
        let dir = install();
        let ebin = dir.path().join("lib/beamtalk_stdlib/ebin");
        std::fs::create_dir(ebin.join("gone.beam")).unwrap();
        remove_leftovers(dir.path(), VERSION).unwrap();

        std::fs::create_dir(ebin.join("native_text.beam")).unwrap();
        let err = remove_leftovers(dir.path(), VERSION).unwrap_err();
        assert_eq!(err.files, [ebin.join("native_text.beam")]);
        let repair = format!("delete the whole folder {}", dir.path().display());
        assert!(err.to_string().contains("native_text.beam"), "{err}");
        assert!(err.to_string().contains(&repair), "{err}");
    }
}
