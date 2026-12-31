// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where the source of a package is, for the links in its README: a build
//! writes it into the `{package_metadata, #{...}}` of the `.app` file.
//!
//! **DDD Context:** Build System

use beamtalk_package::manifest::is_page_of_remote;
use camino::Utf8Path;

use super::git_exec;

/// Where `beamtalk.lock` says that a dependency came from: for a reader who
/// wants to see the source of a package without a `repository`, and for the
/// links in a README, which lead to the files of this commit.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct FetchedFrom {
    /// The page of the Git repository.
    pub(crate) page: String,
    pub(crate) commit: String,
}

/// What a build knows of where a package's source is, beyond what the package
/// says itself.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct PackageOrigin {
    pub(crate) fetched_from: Option<FetchedFrom>,
    /// See [`repository_directory`].
    pub(crate) directory: Option<String>,
}

impl PackageOrigin {
    /// The origin of the package at `root`, which names `repository` as its own.
    pub(crate) fn of(
        root: &Utf8Path,
        repository: Option<&str>,
        fetched_from: Option<&FetchedFrom>,
    ) -> Self {
        Self {
            fetched_from: fetched_from.cloned(),
            directory: repository.and_then(|repository| repository_directory(root, repository)),
        }
    }
}

/// The directory of the package at `root` within its `repository`, with `/`
/// between the names: `libs/http`.
///
/// `None` for one at the top, and where it isn't known: outside a Git checkout,
/// and in the checkout of another repository, such as a copy of the package that
/// somebody keeps in their own project. The place of the copy says nothing about
/// the place in `repository`.
fn repository_directory(root: &Utf8Path, repository: &str) -> Option<String> {
    let root = root.canonicalize_utf8().ok()?;
    // A directory, or a file in a worktree and in a submodule.
    let top = root.ancestors().find(|dir| dir.join(".git").exists())?;
    let names: Vec<&str> = root.strip_prefix(top).ok()?.iter().collect();
    if names.is_empty() {
        return None;
    }
    // Every remote: a fork often has the original one as a second.
    let remotes = git_exec::run_local_unchecked(
        &[
            "config",
            "--local",
            "-z",
            "--get-regexp",
            r"^remote\..*\.url$",
        ],
        top,
    )
    .ok()?;
    remotes
        .stdout
        .split('\0')
        .filter_map(|entry| entry.split_once('\n'))
        .any(|(_name, url)| is_page_of_remote(repository, url))
        .then(|| names.join("/"))
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;

    const REPOSITORY: &str = "https://github.com/me/mono";

    fn checkout(at: &Utf8Path, remotes: &[(&str, &str)]) {
        std::fs::create_dir_all(at).unwrap();
        let git = |args: &[&str]| {
            let out = git_exec::run_local_unchecked(args, at).unwrap();
            assert!(out.success, "git {args:?}: {}", out.stderr);
        };
        git(&["init", "--quiet"]);
        for (name, url) in remotes {
            git(&["remote", "add", name, url]);
        }
    }

    fn package(at: &Utf8Path) -> Option<String> {
        std::fs::create_dir_all(at).unwrap();
        repository_directory(at, REPOSITORY)
    }

    fn temp() -> (tempfile::TempDir, Utf8PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        let path = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        (dir, path)
    }

    #[test]
    fn a_package_below_the_top_has_its_directory() {
        let (_dir, mono) = temp();
        checkout(&mono, &[("origin", "git@github.com:Me/mono.git")]);
        assert_eq!(package(&mono), None);
        assert_eq!(package(&mono.join("libs/http")).unwrap(), "libs/http");
        // As a path dependency names it.
        assert_eq!(
            package(&mono.join("libs/http/../json")).unwrap(),
            "libs/json"
        );
    }

    #[test]
    fn a_path_dependency_within_a_fetched_checkout_counts_from_that_checkout() {
        let (_dir, app) = temp();
        checkout(&app, &[("origin", "https://github.com/me/app")]);
        let fetched = app.join("_build/deps/mono");
        checkout(&fetched, &[("origin", "https://github.com/me/mono.git")]);
        assert_eq!(package(&fetched), None);
        assert_eq!(package(&fetched.join("libs/http")).unwrap(), "libs/http");
    }

    #[test]
    fn a_copy_in_another_repository_has_none() {
        let (_dir, app) = temp();
        let copy = app.join("vendor/http");
        // Not in a Git checkout. A temporary directory is in none.
        assert_eq!(package(&copy), None);
        checkout(&app, &[]);
        assert_eq!(package(&copy), None);
        checkout(&app, &[("origin", "https://github.com/me/app")]);
        assert_eq!(package(&copy), None);
    }

    #[test]
    fn a_fork_with_the_original_as_a_second_remote_has_it() {
        let (_dir, fork) = temp();
        let remotes = [
            ("origin", "https://github.com/you/mono"),
            ("upstream", REPOSITORY),
        ];
        checkout(&fork, &remotes);
        assert_eq!(package(&fork.join("http")).unwrap(), "http");
    }
}
