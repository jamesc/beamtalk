// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Links in `_build/`, which a project or a fetched package can come with.
//!
//! A build writes through a link, so a directory below `_build/` that is one
//! makes the build write beams and `.app` files wherever it leads. Such a build
//! is refused. A link in the place of a file is removed, as `write_atomic` writes
//! through one. `_build` itself may be a link: people put it on another disk.

use beamtalk_core::build_layout::{BUILD_DIR_NAME, BuildLayout};
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use tracing::debug;

use super::build::{CLASS_CORPUS_FILE, EXAMPLE_CORPUS_FILE};
use beamtalk_cli::path_util::is_symlink;

/// Refuse a link in the place of a directory that a command writes to in the
/// project's `_build/`.
pub(crate) fn refuse_project_links(layout: &BuildLayout) -> Result<()> {
    for dir in dirs_with_files(layout) {
        refuse_link_to(&dir)?;
    }
    refuse_link_to(&layout.release_root())?;
    for dir in rebar_dirs(layout)? {
        refuse_link_to(&dir)?;
    }
    Ok(())
}

/// [`refuse_project_links`], and remove a link in the place of a file.
pub(crate) fn check_project_dirs(layout: &BuildLayout) -> Result<()> {
    refuse_project_links(layout)?;
    for dir in dirs_with_files(layout) {
        remove_foreign_files(&dir, None)?;
    }
    for dir in rebar_dirs(layout)? {
        remove_foreign_files(&dir, None)?;
    }
    Ok(())
}

/// Where rebar3 puts packages (`lib/`, `plugins/` and whatever else it has next to
/// them) and the `ebin/` of each package there. Links next to that `ebin/` are the
/// package's own, as in its repository.
fn rebar_dirs(layout: &BuildLayout) -> Result<Vec<Utf8PathBuf>> {
    let mut dirs = Vec::new();
    for packages in subdirs(&layout.rebar_profile_dir())? {
        for package in subdirs(&packages)? {
            dirs.push(package.join("ebin"));
        }
        dirs.push(packages);
    }
    Ok(dirs)
}

/// The directories in `dir`, links to one too.
fn subdirs(dir: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    Ok(entries(dir)?
        .into_iter()
        .map(camino::Utf8DirEntry::into_path)
        .filter(|path| path.is_dir())
        .collect())
}

fn dirs_with_files(layout: &BuildLayout) -> Vec<Utf8PathBuf> {
    let mut dirs = vec![
        layout.profile_dir(),
        layout.ebin_dir(),
        layout.native_dir(),
        layout.native_ebin_dir(),
        layout.native_include_dir(),
        layout.rebar_profile_dir(),
        layout.registry_dir(),
        layout.type_cache_dir(),
        layout.deps_dir(),
    ];
    // Next to these is what says whether they are fresh.
    for ebin in [
        layout.native_test_ebin_dir(),
        layout.test_fixtures_ebin_dir(),
    ] {
        dirs.extend(ebin.parent().map(Utf8Path::to_owned));
        dirs.push(ebin);
    }
    dirs
}

/// The same for the `ebin/` of the dependency `name` and what a build writes next to
/// it. Other links there are the package's own. The `ebin/` also loses each `.app` file but the dependency's own. In the checkout of a
/// fetched package it can be the package that put one there, and OTP would find
/// another application by it.
pub(crate) fn check_dependency_ebin(layout: &BuildLayout, name: &str) -> Result<()> {
    let ebin = layout.dep_ebin_dir(name);
    refuse_link_to(&ebin)?;
    let dir = layout.dep_checkout_dir(name);
    for file in [
        layout.dep_stamp_path(name),
        dir.join(CLASS_CORPUS_FILE),
        dir.join(EXAMPLE_CORPUS_FILE),
    ] {
        if is_symlink(&file)? {
            remove(&file)?;
        }
    }
    remove_foreign_files(&ebin, Some(&format!("{name}.app")))
}

/// Refuse `dir` if it, or a directory between `_build` and it, is a link.
pub(crate) fn refuse_link_to(dir: &Utf8Path) -> Result<()> {
    for part in dir
        .ancestors()
        .take_while(|part| part.file_name() != Some(BUILD_DIR_NAME))
    {
        if is_symlink(part)? {
            miette::bail!(
                "'{part}' is a link. A build writes only into directories inside of \
                 '{BUILD_DIR_NAME}', so that it can't change files elsewhere.\n\n  \
                 Remove the link and try again. '{BUILD_DIR_NAME}' itself may be a link, \
                 for example to another disk."
            );
        }
    }
    Ok(())
}

/// Remove the links in `dir`, but refuse one to a directory. With `own_app`, every
/// other `.app` file goes too.
fn remove_foreign_files(dir: &Utf8Path, own_app: Option<&str>) -> Result<()> {
    for entry in entries(dir)? {
        let path = entry.path();
        let kind = entry.file_type().into_diagnostic()?;
        if kind.is_symlink() && path.is_dir() {
            refuse_link_to(path)?;
        }
        let is_foreign_app = !kind.is_dir()
            && path.extension() == Some("app")
            && own_app.is_some_and(|own| entry.file_name() != own);
        if kind.is_symlink() || is_foreign_app {
            remove(path)?;
        }
    }
    Ok(())
}

/// What is in `dir`; nothing if there is no such directory.
fn entries(dir: &Utf8Path) -> Result<Vec<camino::Utf8DirEntry>> {
    match dir.read_dir_utf8() {
        Ok(entries) => entries.collect(),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(Vec::new()),
        Err(e) => Err(e),
    }
    .into_diagnostic()
    .wrap_err_with(|| format!("Failed to read build directory '{dir}'"))
}

fn remove(path: &Utf8Path) -> Result<()> {
    debug!(file = %path, "Removing a file that is not of this build");
    std::fs::remove_file(path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to remove '{path}'"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    fn project() -> (tempfile::TempDir, BuildLayout) {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().join("app")).unwrap();
        fs::create_dir_all(BuildLayout::new(&root).dep_ebin_dir("lib")).unwrap();
        (dir, BuildLayout::new(root))
    }

    #[test]
    fn only_the_dependency_s_own_app_file_stays() {
        let (_dir, layout) = project();
        let ebin = layout.dep_ebin_dir("lib");
        for file in ["lib.app", "victim.app", "bt@lib@a.beam", "README.md"] {
            fs::write(ebin.join(file), "").unwrap();
        }
        check_dependency_ebin(&layout, "lib").unwrap();
        let mut left: Vec<_> = fs::read_dir(&ebin)
            .unwrap()
            .map(|entry| entry.unwrap().file_name().into_string().unwrap())
            .collect();
        left.sort();
        assert_eq!(left, ["README.md", "bt@lib@a.beam", "lib.app"]);
    }

    #[test]
    fn a_dependency_that_was_never_built_is_fine() {
        let (_dir, layout) = project();
        check_dependency_ebin(&layout, "new").unwrap();
        check_project_dirs(&layout).unwrap();
        // A file that a file manager leaves isn't a package.
        fs::create_dir_all(layout.rebar_lib_dir()).unwrap();
        fs::write(layout.rebar_lib_dir().join(".DS_Store"), "").unwrap();
        check_project_dirs(&layout).unwrap();
    }

    #[cfg(unix)]
    #[test]
    fn the_links_in_a_native_package_s_repository_stay() {
        let (_dir, layout) = project();
        let package = layout.rebar_lib_dir().join("cowboy");
        fs::create_dir_all(package.join("docs")).unwrap();
        fs::write(package.join("docs/README.md"), "").unwrap();
        for (target, link) in [("docs/README.md", "README.md"), ("docs", "doc")] {
            std::os::unix::fs::symlink(target, package.join(link)).unwrap();
        }
        check_project_dirs(&layout).unwrap();
        assert!(is_symlink(&package.join("README.md")).unwrap());
        assert!(is_symlink(&package.join("doc")).unwrap());
    }

    #[cfg(unix)]
    #[test]
    fn a_link_below_the_build_directory_is_refused_and_itself_may_be_one() {
        use std::os::unix::fs::symlink;
        for (linked, refused) in [
            ("_build", false),
            ("_build/dev", true),
            ("_build/dev/ebin", true),
            ("_build/dev/native", true),
            ("_build/dev/native/default", true),
            ("_build/dev/native/default/lib", true),
            ("_build/dev/native/default/plugins", true),
            ("_build/dev/native/default/lib/cowboy", true),
            ("_build/dev/native/default/lib/cowboy/ebin", true),
            ("_build/dev/native/default/plugins/foo", true),
            ("_build/dev/native/default/plugins/foo/ebin", true),
            ("_build/release", true),
            ("_build/registry", true),
            ("_build/registry/index", true),
            ("_build/type_cache", true),
            ("_build/deps", true),
        ] {
            let (_dir, layout) = project();
            let link = layout.project_root().join(linked);
            let other = layout.project_root().join("../other");
            fs::create_dir_all(&other).unwrap();
            if link.exists() {
                fs::remove_dir_all(&link).unwrap();
            }
            fs::create_dir_all(link.parent().unwrap()).unwrap();
            symlink(&other, &link).unwrap();
            let checked = check_project_dirs(&layout);
            assert_eq!(checked.is_err(), refused, "{linked}: {checked:?}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn a_link_in_the_place_of_a_file_is_removed_and_its_target_stays() {
        let (_dir, layout) = project();
        let target = layout.project_root().join("notes.txt");
        fs::write(&target, "mine").unwrap();
        let links = [
            layout.dep_ebin_dir("lib").join("lib.app"),
            layout.dep_stamp_path("lib"),
            layout.dep_checkout_dir("lib").join(CLASS_CORPUS_FILE),
            layout.dep_checkout_dir("lib").join(EXAMPLE_CORPUS_FILE),
            layout
                .profile_dir()
                .join("native_test/.beamtalk-native-beams.json"),
            layout.profile_dir().join("test_fixtures/.beamtalk-stamp"),
            layout.ebin_dir().join("app.app"),
            layout.stamp_path(),
            layout.native_dir().join("rebar.config"),
            layout.native_dir().join("rebar.lock"),
            layout.native_include_dir().join("beamtalk_classes.hrl"),
            layout.rebar_lib_dir().join("cowboy/ebin/cowboy.beam"),
            layout.type_cache_dir().join("lists.json"),
            layout.dep_graph_path(),
        ];
        for link in &links {
            fs::create_dir_all(link.parent().unwrap()).unwrap();
            std::os::unix::fs::symlink(&target, link).unwrap();
        }
        // It would create the file that it leads to.
        let dangling = layout.ebin_dir().join("new.beam");
        std::os::unix::fs::symlink("nowhere", &dangling).unwrap();

        check_project_dirs(&layout).unwrap();
        check_dependency_ebin(&layout, "lib").unwrap();
        for link in links.iter().chain([&dangling]) {
            assert!(!is_symlink(link).unwrap(), "{link}");
        }
        assert_eq!(fs::read(&target).unwrap(), b"mine");
    }
}
