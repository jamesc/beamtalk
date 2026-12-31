// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Centralised build path construction.
//!
//! All `_build/dev/*` paths are constructed through [`BuildLayout`] to ensure
//! consistency across commands (build, test, run, repl, deps).
//!
//! This module lives in `beamtalk-core` (below `beamtalk-project`,
//! `beamtalk-package` and the lint pipeline) so every consumer — the CLI, the
//! compiler port, the LSP and MCP — reaches the one `_build/` convention
//! without depending on the lint pipeline (BT-4884). It is also the only
//! place that spells the `_build`, `dev`, `deps` and `type_cache` names.

use camino::{Utf8Path, Utf8PathBuf};
use std::path::Path;
use std::sync::OnceLock;

/// `_build` — the build-output directory name under a project root.
pub const BUILD_DIR_NAME: &str = "_build";
/// `dev` — the profile directory name under `_build/`.
pub const PROFILE_DIR_NAME: &str = "dev";
/// `deps` — the dependency-checkout directory name under `_build/`.
pub const DEPS_DIR_NAME: &str = "deps";
/// `separate` — under `_build/`, for the compiled files of a command beside a
/// running workspace of another build ([`use_separate_dir`]).
pub const SEPARATE_DIR_NAME: &str = "separate";
/// `type_cache` — the FFI type-cache directory name under `_build/`.
pub const TYPE_CACHE_DIR_NAME: &str = "type_cache";
/// `.beamtalk-stamp.json` — the build provenance stamp's file name (ADR 0098).
pub const STAMP_FILE_NAME: &str = ".beamtalk-stamp.json";

/// Writes a generated file, unless `path` already holds exactly `content`.
/// Returns whether it wrote.
///
/// Rewriting the same bytes changes the file's time, and Cargo then recompiles
/// every crate that includes the file.
///
/// # Errors
///
/// Returns the error of the write.
pub fn write_if_changed(path: &Path, content: &str) -> std::io::Result<bool> {
    if std::fs::read(path).is_ok_and(|existing| existing == content.as_bytes()) {
        return Ok(false);
    }
    std::fs::write(path, content)?;
    Ok(true)
}

/// The provenance stamp (ADR 0098) of the build scope rooted at `dir`.
/// [`BuildLayout::stamp_path`] and [`BuildLayout::dep_stamp_path`] place it
/// for a package and a dependency; a manifest-less build, whose scope is its
/// `build/` output directory, keeps it there (BT-5794).
#[must_use]
pub fn stamp_path_in(dir: &Utf8Path) -> Utf8PathBuf {
    dir.join(STAMP_FILE_NAME)
}

static SEPARATE: OnceLock<()> = OnceLock::new();

/// From now on each new [`BuildLayout`] of this process puts what it compiles under
/// `_build/separate/`. The CLI calls this once at the start, if a workspace of
/// another build runs and loads its code from `_build/dev/` and `_build/deps/`
/// (BT-7416).
pub fn use_separate_dir() {
    let _ = SEPARATE.set(());
}

/// The folder in `_build/` that this process compiles to, if [`use_separate_dir`] was
/// called: a node that loads the result has to know it.
#[must_use]
pub fn separate_dir_in_use() -> Option<&'static str> {
    SEPARATE.get().map(|()| SEPARATE_DIR_NAME)
}

/// `Some(<project>)` when `dir` is a fetched dependency checkout
/// `<project>/_build/deps/<name>` — the inverse of
/// [`BuildLayout::dep_checkout_dir`] for a directory path.
#[must_use]
pub fn project_root_of_dep_checkout(dir: &Path) -> Option<&Path> {
    let deps = dir.parent()?;
    let mut build = deps.parent()?;
    if build.file_name()? == SEPARATE_DIR_NAME {
        build = build.parent()?;
    }
    (deps.file_name()? == DEPS_DIR_NAME && build.file_name()? == BUILD_DIR_NAME)
        .then(|| build.parent())
        .flatten()
}

/// Provides all build-output paths relative to a project root.
///
/// # Layout
///
/// ```text
/// <project_root>/
///   _build/
///     dev/
///       ebin/                    — compiled .beam files
///       native/
///         ebin/                  — native Erlang .beam files
///         default/lib/           — rebar3 hex dep libs (ERL_LIBS)
///         rebar.config           — generated rebar3 config
///       test_fixtures/
///         ebin/                  — compiled test fixtures, kept by `beamtalk test`
///     deps/
///       <name>/                  — git dep checkout
///         ebin/                  — compiled dep .beam files
/// ```
#[derive(Debug, Clone)]
pub struct BuildLayout {
    project_root: Utf8PathBuf,
    separate: bool,
}

impl BuildLayout {
    /// Create a new `BuildLayout` rooted at the given project directory.
    pub fn new(project_root: impl Into<Utf8PathBuf>) -> Self {
        Self {
            project_root: project_root.into(),
            separate: SEPARATE.get().is_some(),
        }
    }

    /// The same project's layout for [`use_separate_dir`].
    #[must_use]
    pub fn separate(&self) -> Self {
        Self {
            separate: true,
            ..self.clone()
        }
    }

    /// The project root directory this layout is rooted at.
    pub fn project_root(&self) -> &Utf8Path {
        &self.project_root
    }

    // ── Roots ────────────────────────────────────────────────────────

    /// `_build/` — the top-level build-output root for this project.
    ///
    /// Everything `clean` may remove lives under this directory. Nothing
    /// outside it (source, `native/` source, `beamtalk.toml`, …) is ever a
    /// build artifact.
    pub fn build_root(&self) -> Utf8PathBuf {
        self.project_root.join(BUILD_DIR_NAME)
    }

    /// `_build/`, or `_build/separate/` ([`use_separate_dir`]) — holds what a build
    /// compiles. The project's lock, releases and the registry are always in
    /// [`build_root`](Self::build_root).
    pub fn compiled_dir(&self) -> Utf8PathBuf {
        if self.separate {
            self.build_root().join(SEPARATE_DIR_NAME)
        } else {
            self.build_root()
        }
    }

    /// `_build/dev/` — the build output for the `dev` profile.
    pub fn profile_dir(&self) -> Utf8PathBuf {
        self.compiled_dir().join(PROFILE_DIR_NAME)
    }

    // ── Package output ───────────────────────────────────────────────

    /// `_build/dev/ebin/` — compiled Beamtalk `.beam` files.
    pub fn ebin_dir(&self) -> Utf8PathBuf {
        self.profile_dir().join("ebin")
    }

    /// `_build/dev/.beamtalk-stamp.json` — the project's build provenance stamp
    /// (ADR 0098). Records the toolchain that produced this scope so stale
    /// artifacts from a different toolchain are rebuilt rather than reused.
    pub fn stamp_path(&self) -> Utf8PathBuf {
        stamp_path_in(&self.profile_dir())
    }

    // ── Native Erlang ────────────────────────────────────────────────

    /// Whether `dir` is a project's own compiled native Erlang output — its
    /// `native/` ebin (`…/_build/dev/native/ebin`) or its `native/test/`
    /// helper ebin (`…/_build/dev/native_test/ebin`) — whatever the project
    /// root. The single recogniser matching
    /// [`native_ebin_dir`](Self::native_ebin_dir) and
    /// [`native_test_ebin_dir`](Self::native_test_ebin_dir) (BT-4626, BT-5186).
    pub fn is_native_ebin_dir(dir: &Utf8Path) -> bool {
        let any = Self::new("");
        dir.ends_with(any.native_ebin_dir()) || dir.ends_with(any.native_test_ebin_dir())
    }

    /// `_build/dev/native/` — base directory for native Erlang builds.
    pub fn native_dir(&self) -> Utf8PathBuf {
        self.profile_dir().join("native")
    }

    /// `_build/dev/native/ebin/` — compiled native `.erl` → `.beam` files.
    pub fn native_ebin_dir(&self) -> Utf8PathBuf {
        self.native_dir().join("ebin")
    }

    /// `_build/dev/native_test/ebin/` — the package's `native/test/*.erl`
    /// helpers, compiled by `beamtalk test` (BT-5186). Kept apart from
    /// [`native_ebin_dir`](Self::native_ebin_dir), whose stale-beam pruning
    /// in `beamtalk build` would otherwise delete them under a running test,
    /// and outside [`native_dir`](Self::native_dir), which rebar3 owns.
    pub fn native_test_ebin_dir(&self) -> Utf8PathBuf {
        self.profile_dir().join("native_test").join("ebin")
    }

    /// `_build/dev/test_fixtures/ebin/` — the compiled `test/fixtures/*.bt`
    /// classes, kept between runs by `beamtalk test` (BT-6869). Apart from
    /// [`ebin_dir`](Self::ebin_dir), so a fixture is never part of the package.
    pub fn test_fixtures_ebin_dir(&self) -> Utf8PathBuf {
        self.profile_dir().join("test_fixtures").join("ebin")
    }

    /// `_build/dev/native/include/` — generated headers (e.g. `beamtalk_classes.hrl`).
    pub fn native_include_dir(&self) -> Utf8PathBuf {
        self.native_dir().join("include")
    }

    /// `_build/dev/native/default/` — what rebar3 fetches and builds, plugins too.
    pub fn rebar_profile_dir(&self) -> Utf8PathBuf {
        self.native_dir().join("default")
    }

    /// `_build/dev/native/default/lib/` — rebar3 hex dep libs (`ERL_LIBS`).
    pub fn rebar_lib_dir(&self) -> Utf8PathBuf {
        self.rebar_profile_dir().join("lib")
    }

    // ── Type cache (ADR 0075) ─────────────────────────────────────────

    /// `_build/type_cache/` — cached Erlang FFI type specs.
    pub fn type_cache_dir(&self) -> Utf8PathBuf {
        self.compiled_dir().join(TYPE_CACHE_DIR_NAME)
    }

    // ── Dependencies ─────────────────────────────────────────────────

    /// `_build/deps/` — top-level dependency directory. The convention is
    /// shared with the offline dependency-graph walk (MCP lint, the LSP), which
    /// reaches it through `beamtalk_project::dependency_graph::dependency_checkouts_dir`.
    pub fn deps_dir(&self) -> Utf8PathBuf {
        self.compiled_dir().join(DEPS_DIR_NAME)
    }

    /// `_build/deps/.dep-graph.json` — snapshot of the effective dependency
    /// graph recorded after the last successful resolve.
    ///
    /// Compared against the currently declared graph so a *structural* change
    /// — most importantly a dependency's source type swapping between git and
    /// path in an intermediate manifest — is detected as stale, which no
    /// mtime, lockfile, or ebin-presence check catches.
    ///
    /// Sharing `_build/deps/` with the per-dependency directories is safe
    /// because every consumer filters to directories: `clean_stale_deps`
    /// skips non-directory entries outright, and `collect_dep_ebin_paths`
    /// only accepts `<entry>/ebin`. The leading dot is convention, not what
    /// makes it safe — a dotless name would be equally well protected.
    pub fn dep_graph_path(&self) -> Utf8PathBuf {
        self.deps_dir()
            .join(crate::compilation::dep_graph::DEP_GRAPH_SNAPSHOT_FILE)
    }

    /// `_build/deps/.dep-inputs.json` — the files the compiled dependencies
    /// were built from (`beamtalk_project::dependency_inputs`), which a running
    /// workspace compares with what is on disk (BT-6888). A file like
    /// [`dep_graph_path`](Self::dep_graph_path), and safe there for the same
    /// reason.
    pub fn dep_inputs_path(&self) -> Utf8PathBuf {
        self.deps_dir().join(".dep-inputs.json")
    }

    /// `_build/deps/<name>/` — checkout directory for a single dependency.
    pub fn dep_checkout_dir(&self, name: &str) -> Utf8PathBuf {
        self.deps_dir().join(name)
    }

    /// `_build/deps/<name>/ebin/` — compiled `.beam` files for a dependency.
    pub fn dep_ebin_dir(&self, name: &str) -> Utf8PathBuf {
        self.dep_checkout_dir(name).join("ebin")
    }

    /// `_build/deps/<name>/.beamtalk-stamp.json` — a dependency's build
    /// provenance stamp (ADR 0098 Phase 2). Sits alongside the dep's `ebin/` so
    /// a dep compiled by a different toolchain is rebuilt rather than reused
    /// (the beamtalk-http stale-`_build` fix).
    pub fn dep_stamp_path(&self, name: &str) -> Utf8PathBuf {
        stamp_path_in(&self.dep_checkout_dir(name))
    }

    // ── Registry ─────────────────────────────────────────────────────

    /// `_build/registry/` — legacy/override registry storage root.
    ///
    /// A git-backed registry index is cached in a shared, user-level
    /// directory by default (`~/.beamtalk/registry/<hash>/`, see
    /// `commands::deps::registry`'s "Cache location" docs), so
    /// this path is only used as the fallback when the home directory can't
    /// be determined, or when a project explicitly overrides the cache
    /// location (`BEAMTALK_REGISTRY_CACHE_DIR`) back to a project-local
    /// path. `beamtalk clean --deps` still clears it either way.
    pub fn registry_dir(&self) -> Utf8PathBuf {
        self.build_root().join("registry")
    }

    /// `_build/registry/index/` — the cloned registry index checkout, when
    /// [`registry_dir`](Self::registry_dir) is the active cache location.
    ///
    /// Only used when the registry resolves to a git URL; a registry that
    /// points at a local directory is read in place.
    pub fn registry_index_dir(&self) -> Utf8PathBuf {
        self.registry_dir().join("index")
    }

    // ── Release (ADR 0125) ──────────────────────────────────────────────

    /// `_build/release/` — top-level release output root.
    pub fn release_root(&self) -> Utf8PathBuf {
        self.build_root().join("release")
    }

    /// `_build/release/<name>-<vsn>/` — the staged, versioned release tree
    /// for a single `beamtalk release` build (ADR 0125 §1.3).
    pub fn release_dir(&self, name: &str, vsn: &str) -> Utf8PathBuf {
        self.release_root().join(format!("{name}-{vsn}"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// What a running workspace loads is not under it; the lock is shared.
    #[test]
    fn a_separate_layout_moves_only_what_is_compiled() {
        let usual = BuildLayout::new("/p");
        let separate = usual.separate();
        assert_eq!(separate.ebin_dir(), "/p/_build/separate/dev/ebin");
        assert_eq!(
            separate.native_ebin_dir(),
            "/p/_build/separate/dev/native/ebin"
        );
        assert_eq!(separate.type_cache_dir(), "/p/_build/separate/type_cache");
        assert_eq!(
            separate.dep_ebin_dir("json"),
            "/p/_build/separate/deps/json/ebin"
        );
        assert_eq!(separate.build_root(), usual.build_root());
        assert_eq!(separate.release_root(), usual.release_root());
        assert_eq!(usual.ebin_dir(), "/p/_build/dev/ebin");
        for layout in [usual, separate] {
            let checkout = layout.dep_checkout_dir("json");
            let owner = project_root_of_dep_checkout(checkout.as_std_path());
            assert_eq!(owner, Some(Path::new("/p")));
        }
    }

    #[test]
    fn write_if_changed_writes_only_new_content() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("generated.json");
        assert!(write_if_changed(&path, "one").unwrap());
        assert!(!write_if_changed(&path, "one").unwrap());
        assert!(write_if_changed(&path, "two").unwrap());
        assert_eq!(std::fs::read_to_string(&path).unwrap(), "two");
    }

    #[test]
    fn project_root_of_dep_checkout_inverts_dep_checkout_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        let checkout = layout.dep_checkout_dir("utils");
        assert_eq!(
            project_root_of_dep_checkout(checkout.as_std_path()),
            Some(Path::new("/home/user/my_app"))
        );
        assert_eq!(
            project_root_of_dep_checkout(Path::new("/home/user/my_app")),
            None
        );
        assert_eq!(
            project_root_of_dep_checkout(Path::new("/p/deps/utils")),
            None,
            "`deps` must sit directly under `_build`"
        );
    }

    #[test]
    fn test_build_root() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.build_root(), "/home/user/my_app/_build");
    }

    #[test]
    fn test_profile_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.profile_dir(), "/home/user/my_app/_build/dev");
    }

    #[test]
    fn test_ebin_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.ebin_dir(), "/home/user/my_app/_build/dev/ebin");
    }

    #[test]
    fn test_stamp_path() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.stamp_path(),
            "/home/user/my_app/_build/dev/.beamtalk-stamp.json"
        );
    }

    #[test]
    fn test_native_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.native_dir(), "/home/user/my_app/_build/dev/native");
    }

    #[test]
    fn test_native_test_ebin_dir_is_outside_the_pruned_native_ebin() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.native_test_ebin_dir(),
            "/home/user/my_app/_build/dev/native_test/ebin"
        );
        assert!(
            !layout
                .native_test_ebin_dir()
                .starts_with(layout.native_dir())
        );
        assert!(BuildLayout::is_native_ebin_dir(
            &layout.native_test_ebin_dir()
        ));
        assert!(BuildLayout::is_native_ebin_dir(&layout.native_ebin_dir()));
        assert!(!BuildLayout::is_native_ebin_dir(&layout.dep_ebin_dir("x")));
    }

    #[test]
    fn test_native_ebin_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.native_ebin_dir(),
            "/home/user/my_app/_build/dev/native/ebin"
        );
    }

    #[test]
    fn test_native_include_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.native_include_dir(),
            "/home/user/my_app/_build/dev/native/include"
        );
    }

    #[test]
    fn test_rebar_lib_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.rebar_lib_dir(),
            "/home/user/my_app/_build/dev/native/default/lib"
        );
    }

    #[test]
    fn test_type_cache_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.type_cache_dir(),
            "/home/user/my_app/_build/type_cache"
        );
    }

    #[test]
    fn test_deps_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.deps_dir(), "/home/user/my_app/_build/deps");
    }

    #[test]
    fn test_dep_checkout_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.dep_checkout_dir("utils"),
            "/home/user/my_app/_build/deps/utils"
        );
    }

    #[test]
    fn test_dep_ebin_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.dep_ebin_dir("utils"),
            "/home/user/my_app/_build/deps/utils/ebin"
        );
    }

    #[test]
    fn test_dep_stamp_path() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.dep_stamp_path("utils"),
            "/home/user/my_app/_build/deps/utils/.beamtalk-stamp.json"
        );
    }

    #[test]
    fn test_registry_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(layout.registry_dir(), "/home/user/my_app/_build/registry");
    }

    #[test]
    fn test_registry_index_dir() {
        let layout = BuildLayout::new("/home/user/my_app");
        assert_eq!(
            layout.registry_index_dir(),
            "/home/user/my_app/_build/registry/index"
        );
    }
}
