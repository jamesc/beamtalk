// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `README.md` that a build puts beside a package's compiled files
//! (BT-7474), where `Package readme` finds it: in `ebin/`, next to the `.app`
//! file.
//!
//! Not one directory up: `_build/deps/<name>/` is also the Git checkout of a
//! fetched dependency, so the copy would be the source itself there.

use std::io::Read;

use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};

/// The name of the file, in a package's root and in its `ebin/`.
pub(crate) const README: &str = "README.md";

/// How much of a README is copied. It is more than `Package readme` answers
/// (`MAX_BYTES` in `beamtalk_text_file.erl`), so the reader can tell that there
/// is more.
const MAX_COPIED_BYTES: u64 = 1024 * 1024;

/// Make `ebin/README.md` what the package's `README.md` is now: written if it
/// differs, removed if the package has none. Every build calls it, also one
/// that compiles nothing.
///
/// A README that can't be copied is left out with a warning and does not fail
/// the build.
///
/// `project_root` is the project that is built, with `ebin` in its `_build/`.
/// If a directory between the two is a link, nothing is written or removed: a
/// project can come with one, and nearly every directory it could lead to has
/// a `README.md` of its own.
///
/// # Errors
///
/// Returns an error if the copy in `ebin/` cannot be written or removed: it
/// would be the text of another version.
pub(crate) fn update_package_readme(
    project_root: &Utf8Path,
    package_root: &Utf8Path,
    ebin: &Utf8Path,
) -> Result<()> {
    if !ebin.is_dir() {
        return Ok(());
    }
    if leads_elsewhere(project_root, ebin)? {
        if package_root.join(README).symlink_metadata().is_ok() {
            errln!(
                "warning: '{}' is left out: '{ebin}' is a link, or is inside of one",
                package_root.join(README)
            );
        }
        return Ok(());
    }
    let copy = ebin.join(README);
    let text = match read_readme(package_root) {
        Ok(text) => text,
        Err(reason) => {
            errln!(
                "warning: '{}' is left out: {reason}",
                package_root.join(README)
            );
            None
        }
    };
    // A fetched package can bring an `ebin/` with a link in it, and writing
    // goes through a link.
    if text.is_none() || copy.is_symlink() {
        remove(&copy)?;
    }
    if let Some(text) = text {
        crate::commands::util::write_atomic_if_changed(&copy, text, ".beamtalk-readme.")
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to write '{copy}'"))?;
    }
    Ok(())
}

/// Whether `ebin` is not really where its path says, inside the project.
fn leads_elsewhere(project_root: &Utf8Path, ebin: &Utf8Path) -> Result<bool> {
    let Ok(inside) = ebin.strip_prefix(project_root) else {
        return Ok(true);
    };
    // The project's own directory may be a link: the user chose it.
    let mut path = project_root.to_owned();
    for name in inside {
        path.push(name);
        if beamtalk_cli::path_util::is_symlink(&path)? {
            return Ok(true);
        }
    }
    Ok(false)
}

fn remove(copy: &Utf8Path) -> Result<()> {
    match std::fs::remove_file(copy) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove '{copy}'")),
        _ => Ok(()),
    }
}

/// The start of the package's `README.md`, `None` if it has none, or why it is
/// not to be copied.
fn read_readme(package_root: &Utf8Path) -> std::result::Result<Option<Vec<u8>>, String> {
    let readme = package_root.join(README);
    let Ok(meta) = readme.symlink_metadata() else {
        return Ok(None);
    };
    let source = if meta.is_symlink() {
        link_target(package_root, &readme)?
    } else {
        readme
    };
    // Anything else could block or never end, such as a FIFO.
    if !source.is_file() {
        return Err("it is not a file".to_string());
    }
    let mut text = Vec::new();
    std::fs::File::open(&source)
        .and_then(|file| file.take(MAX_COPIED_BYTES).read_to_end(&mut text))
        .map_err(|e| e.to_string())?;
    Ok(Some(text))
}

/// Where the link `readme` leads: only to another Markdown file of the same
/// package. A project can come from anywhere, with a link to a file that is
/// nobody else's business, such as `.env`, and a release takes the copy along.
fn link_target(
    package_root: &Utf8Path,
    readme: &Utf8Path,
) -> std::result::Result<Utf8PathBuf, String> {
    let resolve = |path: &Utf8Path| path.canonicalize_utf8().map_err(|e| e.to_string());
    let root = resolve(package_root)?;
    let target = resolve(readme).map_err(|_| "it is a link that leads nowhere".to_string())?;
    if !target.starts_with(&root) {
        return Err("it is a link to a place outside the package".to_string());
    }
    if target.extension() != Some("md") {
        return Err("it is a link to a file that is not a .md file".to_string());
    }
    Ok(target)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    struct Package {
        _dir: tempfile::TempDir,
        root: Utf8PathBuf,
        ebin: Utf8PathBuf,
    }

    impl Package {
        fn new() -> Self {
            let dir = tempfile::tempdir().unwrap();
            let root = Utf8PathBuf::from_path_buf(dir.path().join("package")).unwrap();
            let ebin = root.join("_build/dev/ebin");
            fs::create_dir_all(&ebin).unwrap();
            Self {
                _dir: dir,
                root,
                ebin,
            }
        }

        fn write(&self, file: &str, text: impl AsRef<[u8]>) {
            fs::write(self.root.join(file), text).unwrap();
        }

        /// The copy after another build.
        fn built(&self) -> Option<Vec<u8>> {
            update_package_readme(&self.root, &self.root, &self.ebin).unwrap();
            fs::read(self.ebin.join(README)).ok()
        }
    }

    #[test]
    fn the_copy_follows_the_readme() {
        let package = Package::new();
        assert_eq!(package.built(), None);
        package.write(README, "# One\n");
        assert_eq!(package.built().unwrap(), b"# One\n");
        package.write(README, "# Two\n");
        assert_eq!(package.built().unwrap(), b"# Two\n");
        fs::remove_file(package.root.join(README)).unwrap();
        assert_eq!(package.built(), None);
    }

    #[test]
    fn an_unchanged_readme_is_not_written_again() {
        let package = Package::new();
        package.write(README, "# One\n");
        package.built();
        let copy = package.ebin.join(README);
        let long_ago = std::time::SystemTime::UNIX_EPOCH + std::time::Duration::from_secs(1);
        let file = fs::File::options().write(true).open(&copy).unwrap();
        file.set_modified(long_ago).unwrap();
        drop(file);
        package.built();
        assert_eq!(copy.metadata().unwrap().modified().unwrap(), long_ago);
    }

    #[test]
    fn bytes_that_are_not_utf_8_are_copied_as_they_are() {
        let package = Package::new();
        package.write(README, b"caf\xE9");
        assert_eq!(package.built().unwrap(), b"caf\xE9");
    }

    #[test]
    fn a_long_readme_is_cut() {
        let package = Package::new();
        let max = usize::try_from(MAX_COPIED_BYTES).unwrap();
        package.write(README, vec![b'x'; max + 1]);
        assert_eq!(package.built().unwrap().len(), max);
    }

    /// The runtime reads one byte more than it answers, to know if there is more.
    #[test]
    fn more_is_copied_than_the_runtime_answers() {
        let source = include_str!(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../runtime/apps/beamtalk_runtime/src/beamtalk_text_file.erl"
        ));
        let limit = source
            .split_once("-define(MAX_BYTES, ")
            .and_then(|(_, rest)| rest.split_once(')'))
            .expect("the limit of beamtalk_text_file.erl")
            .0;
        let limit: u64 = limit.replace('_', "").parse().unwrap();
        assert!(MAX_COPIED_BYTES > limit);
    }

    #[test]
    fn a_directory_is_not_copied() {
        let package = Package::new();
        fs::create_dir(package.root.join(README)).unwrap();
        assert_eq!(package.built(), None);
    }

    #[cfg(unix)]
    mod links {
        use super::*;
        use std::os::unix::fs::symlink;

        #[test]
        fn a_link_is_followed_to_a_markdown_file_of_the_package_only() {
            let package = Package::new();
            fs::create_dir(package.root.join("docs")).unwrap();
            package.write("docs/start.md", "start");
            package.write(".env", "secret");
            package.write("../outside.md", "secret");
            let readme = package.root.join(README);
            for (target, copied) in [
                ("docs/start.md", Some(b"start".to_vec())),
                ("../outside.md", None),
                (".env", None),
                ("nowhere.md", None),
                ("README.md", None),
                ("docs", None),
            ] {
                let _ = fs::remove_file(&readme);
                symlink(target, &readme).unwrap();
                // What an earlier build copied does not stay either.
                fs::write(package.ebin.join(README), "old").unwrap();
                assert_eq!(package.built(), copied, "{target}");
            }
        }

        #[test]
        fn a_link_through_a_directory_out_of_the_package_is_not_followed() {
            let package = Package::new();
            let outside = package.root.join("../outside");
            fs::create_dir(&outside).unwrap();
            fs::write(outside.join("secret.md"), "secret").unwrap();
            symlink("../outside", package.root.join("docs")).unwrap();
            symlink("docs/secret.md", package.root.join(README)).unwrap();
            assert_eq!(package.built(), None);
        }

        #[test]
        fn a_link_in_the_place_of_the_copy_is_replaced() {
            let package = Package::new();
            package.write("source.bt", "code");
            package.write(README, "text");
            symlink(package.root.join("source.bt"), package.ebin.join(README)).unwrap();
            assert_eq!(package.built().unwrap(), b"text");
            assert_eq!(fs::read(package.root.join("source.bt")).unwrap(), b"code");
        }

        /// The project came with a link in the place of one of its directories.
        #[test]
        fn a_readme_behind_a_linked_directory_is_neither_written_nor_removed() {
            for linked in ["_build", "_build/dev", "_build/dev/ebin"] {
                let package = Package::new();
                let other = package.root.join("../other");
                fs::create_dir_all(other.join("dev/ebin")).unwrap();
                fs::create_dir_all(other.join("ebin")).unwrap();
                fs::remove_dir_all(package.root.join(linked)).unwrap();
                symlink(&other, package.root.join(linked)).unwrap();
                fs::write(package.ebin.join(README), "theirs").unwrap();
                assert_eq!(package.built().unwrap(), b"theirs", "{linked}");
                package.write(README, "text");
                assert_eq!(package.built().unwrap(), b"theirs", "{linked}");
            }
        }

        #[test]
        fn the_project_itself_may_be_behind_a_link() {
            let package = Package::new();
            package.write(README, "text");
            let link = package.root.join("../link");
            symlink(&package.root, &link).unwrap();
            let ebin = link.join("_build/dev/ebin");
            update_package_readme(&link, &link, &ebin).unwrap();
            assert_eq!(fs::read(ebin.join(README)).unwrap(), b"text");
        }

        #[test]
        fn a_fifo_is_not_copied() {
            let package = Package::new();
            let fifo = package.root.join(README);
            let made = std::process::Command::new("mkfifo").arg(&fifo).status();
            assert!(made.unwrap().success());
            assert_eq!(package.built(), None);
        }
    }
}
