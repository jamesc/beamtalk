// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which package a file belongs to (BT-7258).
//!
//! **DDD Context:** Build System
//!
//! The one answer for a walk up from a file to its `beamtalk.toml`
//! ([`nearest_package_root`]) and for a walk down from a package that collects
//! its files ([`is_in_other_repository`]).
//!
//! A git clone or worktree below a package is a project of its own, unless it
//! lies in one of the package's [`SOURCE_DIRS`]: the package is built from
//! everything there. A submodule is part of the repository that holds it.
//! The same exception keeps `beamtalk test` and `beamtalk doc` walking a
//! package with its own `beamtalk.toml` inside those directories
//! ([`is_in_source_dir`], BT-7268).
//!
//! The runtime has the same walk up (`beamtalk_source_path:find_package_root/1`);
//! both are pinned to
//! `runtime/apps/beamtalk_runtime/test/fixtures/package_root_conformance.json`.

use std::path::Path;

/// The directories of a package that hold what it is built from.
const SOURCE_DIRS: [&str; 4] = ["src", "test", "native", "stubs"];

/// `dir` or its nearest ancestor with a `beamtalk.toml`, as `dir` is spelled.
/// `None` when there is none, or when `dir` lies in a repository of its own
/// below it ([`is_in_other_repository`]).
#[must_use]
pub fn nearest_package_root(dir: &Path) -> Option<&Path> {
    let root = dir
        .ancestors()
        // The last ancestor of a relative path is `""`, and
        // `"".join("beamtalk.toml")` would name a file in the current directory.
        .take_while(|dir| !dir.as_os_str().is_empty())
        .find(|dir| dir.join("beamtalk.toml").exists())?;
    (!is_in_other_repository(root, dir)).then_some(root)
}

/// Whether `dir`, at or below `package_root` and spelled like it, is in a
/// repository of its own that is not part of the package.
#[must_use]
pub fn is_in_other_repository(package_root: &Path, dir: &Path) -> bool {
    dir.starts_with(package_root)
        && !is_in_source_dir(package_root, dir)
        && dir
            .ancestors()
            .take_while(|dir| *dir != package_root)
            .any(is_repository_root)
}

/// Whether `path`, spelled like `package_root`, lies in one of the package's
/// source directories (`src`, `test`, `native`, `stubs`): everything there is
/// the package's own, whatever else it holds (a `.git`, a `beamtalk.toml`).
#[must_use]
pub fn is_in_source_dir(package_root: &Path, path: &Path) -> bool {
    path.strip_prefix(package_root).is_ok_and(|relative| {
        relative
            .components()
            .next()
            .is_some_and(|first| SOURCE_DIRS.iter().any(|name| first.as_os_str() == *name))
    })
}

/// Whether `dir` is the root of a git repository of its own: a clone (`.git` is
/// a directory) or a worktree (`.git` is a file that names a git directory
/// directly in a `worktrees/`).
///
/// A submodule's root is not one, nor is a directory whose `.git` file can't be
/// read or understood. A submodule's git directory can lie in a `worktrees/` too,
/// after the submodule's path, but only a worktree's holds a `commondir` file.
#[must_use]
pub fn is_repository_root(dir: &Path) -> bool {
    let dot_git = dir.join(".git");
    if dot_git.is_dir() {
        return true;
    }
    let Ok(content) = std::fs::read(&dot_git) else {
        return false;
    };
    let content = String::from_utf8_lossy(&content);
    let Some(git_dir) = content.trim().strip_prefix("gitdir:").map(str::trim) else {
        return false;
    };
    if git_dir.rsplit(['/', '\\']).nth(1) != Some("worktrees") {
        return false;
    }
    // The git directory can be out of reach, as in a container.
    let git_dir = dir.join(git_dir);
    !git_dir.is_dir() || git_dir.join("commondir").exists()
}
