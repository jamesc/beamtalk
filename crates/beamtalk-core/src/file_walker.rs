// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Configurable file-system walker for collecting source files.
//!
//! **DDD Context:** Compilation (shared infrastructure)
//!
//! Replaces the 7+ separate file-collection implementations that were scattered
//! across the codebase with a single, builder-pattern `FileWalker`.

use crate::build_layout::BUILD_DIR_NAME;
use crate::package_owner::{is_in_other_repository, is_in_source_dir, nearest_package_root};
use camino::{Utf8Path, Utf8PathBuf};
use ignore::Match;
use ignore::gitignore::{Gitignore, GitignoreBuilder};
use miette::{IntoDiagnostic, WrapErr};
use std::collections::HashSet;
use std::fs;
use std::path::Path;
use tracing::warn;

/// Configurable file walker that recursively collects files matching a set of
/// criteria.
///
/// # Example
///
/// ```no_run
/// use beamtalk_core::file_walker::FileWalker;
///
/// let files = FileWalker::source_files()
///     .walk("src")
///     .unwrap();
/// ```
#[derive(Debug, Clone)]
#[allow(clippy::struct_excessive_bools)] // Builder pattern with independent config flags
pub struct FileWalker {
    /// File extensions to match (without the leading dot).
    extensions: Vec<String>,
    /// Whether to skip symlinks (default: false — symlinks to files are
    /// followed, like `erlc` and most build tools; symlinked directories
    /// are never traversed).
    skip_symlinks: bool,
    /// Directory names to exclude from traversal.
    excluded_dirs: HashSet<String>,
    /// Maximum number of files to collect (`None` = unlimited).
    max_files: Option<usize>,
    /// Whether read errors are fatal (default: true).
    ///
    /// When false, unreadable directories are silently skipped.
    strict_errors: bool,
    /// Whether to sort results after collection (default: true).
    sort: bool,
    /// Whether to recurse into subdirectories (default: true).
    recursive: bool,
    /// Whether to skip paths ignored by `.gitignore` files (default: false).
    /// See [`FileWalker::respect_gitignore`] for the exact rules.
    respect_gitignore: bool,
    /// Whether a walk that starts inside a package skips a directory below
    /// it that holds another package (default: false). See
    /// [`FileWalker::skip_nested_packages`].
    skip_nested_packages: bool,
}

impl Default for FileWalker {
    fn default() -> Self {
        Self {
            extensions: Vec::new(),
            skip_symlinks: false,
            excluded_dirs: HashSet::new(),
            max_files: None,
            strict_errors: true,
            sort: true,
            recursive: true,
            respect_gitignore: false,
            skip_nested_packages: false,
        }
    }
}

/// Directories every source walk skips: VCS metadata, other toolchains'
/// build output, and `_build` (which holds dependency checkouts; see
/// [`FileWalker::source_files`]). The one list the presets below and the
/// LSP's created-directory walk (BT-5188) share.
pub const SKIPPED_SOURCE_DIRS: [&str; 4] = [".git", "target", "node_modules", BUILD_DIR_NAME];

/// The directory name `beamtalk test` treats as holding fixtures: skipped when
/// collecting test files ([`FileWalker::test_files`]) and named by stem rather
/// than by path (`module_name_for_path`, BT-4868). The one spelling both use.
pub const FIXTURES_DIR_NAME: &str = "fixtures";

impl FileWalker {
    /// Create a new walker with default settings.
    pub fn new() -> Self {
        Self::default()
    }

    // ── Builder methods ─────────────────────────────────────────────────

    /// Set the file extensions to match (without the leading dot).
    #[must_use]
    pub fn extensions(mut self, exts: &[&str]) -> Self {
        self.extensions = exts.iter().map(|s| (*s).to_string()).collect();
        self
    }

    /// Whether to skip symlinks. Default: `false`, meaning symlinks to
    /// files are followed (collected under the link's own path when the
    /// link's name matches the extension filter). Symlinked directories
    /// are never traversed either way. Pass `true` to ignore all symlinks.
    #[must_use]
    pub fn skip_symlinks(mut self, skip: bool) -> Self {
        self.skip_symlinks = skip;
        self
    }

    /// Set directory names to exclude from traversal.
    #[must_use]
    pub fn exclude_dirs(mut self, dirs: &[&str]) -> Self {
        self.excluded_dirs = dirs.iter().map(|s| (*s).to_string()).collect();
        self
    }

    /// Limit the maximum number of files collected.
    #[must_use]
    pub fn max_files(mut self, limit: usize) -> Self {
        self.max_files = Some(limit);
        self
    }

    /// Whether read errors are fatal. Default: `true`.
    #[must_use]
    pub fn strict_errors(mut self, strict: bool) -> Self {
        self.strict_errors = strict;
        self
    }

    /// Whether to sort results. Default: `true`.
    #[must_use]
    pub fn sort(mut self, sort: bool) -> Self {
        self.sort = sort;
        self
    }

    /// Whether to recurse into subdirectories. Default: `true`.
    #[must_use]
    pub fn recursive(mut self, recursive: bool) -> Self {
        self.recursive = recursive;
        self
    }

    /// Whether to skip paths ignored by `.gitignore` files. Default: `false`.
    ///
    /// The [`lint_files`](Self::lint_files) and
    /// [`format_files`](Self::format_files) presets turn it on (BT-4135), so
    /// `beamtalk lint`, `beamtalk fmt` and MCP lint skip ignored trees such as
    /// a `.worktrees/` directory holding nested checkouts, instead of
    /// reporting each nested copy's files as duplicates of the main tree's.
    /// Build, test, doc, dependency collection and LSP preload
    /// (`source_files`, `test_files`, `preload_files`,
    /// [`collect_project_source_files`]) leave it off: what gets compiled must
    /// not depend on `.gitignore`, so a generated, uncommitted `.bt` source
    /// under `src/` still builds, and the LSP indexes exactly what builds.
    /// Test and doc keep a project in a folder below out another way, with
    /// [`skip_nested_packages`](Self::skip_nested_packages).
    ///
    /// Rules, following git's (and ripgrep's) semantics:
    /// - Every `.gitignore` in the walk root and the directories below it
    ///   applies to its own subtree, deeper files taking precedence (`!`
    ///   negations included).
    /// - When the walk root lies inside a git repository (the root itself or
    ///   an ancestor contains `.git`), the `.gitignore` files of the
    ///   directories from the repository root down to the walk root apply
    ///   too. Without a repository, only the walk root's own and nested
    ///   `.gitignore` files apply.
    /// - A directory below the walk root that contains `.git` (a directory,
    ///   or a file as for submodules and `git worktree` checkouts) is a
    ///   nested repository: whether it is walked at all is decided by the
    ///   outer rules, but inside it only its own `.gitignore` files apply,
    ///   never the outer repository's (BT-4386). Likewise, a walk rooted
    ///   inside a nested repository takes ancestor rules from that nearest
    ///   enclosing repository only.
    /// - Rules are matched against each entry the walk visits, never against
    ///   the walk root itself: an explicitly requested directory is always
    ///   walked even if an ancestor rule ignores it (e.g. a dependency
    ///   checkout under a gitignored `_build/`). In that case the rules from
    ///   above the ignored ancestor do not apply inside the walk root at all;
    ///   `.gitignore` files between the ignored ancestor and the walk root
    ///   still do.
    /// - Only committed-style `.gitignore` files are read: neither the
    ///   per-clone `.git/info/exclude` nor the user's global excludes file
    ///   (`core.excludesFile`) is consulted, since which project files a
    ///   command sees must not differ between clones or machines.
    #[must_use]
    pub fn respect_gitignore(mut self, respect: bool) -> Self {
        self.respect_gitignore = respect;
        self
    }

    /// Whether a walk that starts inside a package skips a directory below
    /// the start that holds another package (its own `beamtalk.toml`).
    /// Default: `false`.
    ///
    /// `beamtalk test <dir>` and `beamtalk doc <dir>` turn it on (BT-7268), so
    /// in a project `beamtalk test .` doesn't run, and `beamtalk doc .`
    /// doesn't document, a project kept in a folder below it, such as a clone
    /// under `.factory/`. `lint` and `fmt` leave it off: they check a nested
    /// package on purpose (BT-7096).
    ///
    /// Rules:
    /// - The walk starts inside a package when the walk root or an ancestor
    ///   holds a `beamtalk.toml` ([`nearest_package_root`]). A walk from a
    ///   folder with no package above it walks every package below it.
    /// - The walk root itself is always walked, so naming a nested package
    ///   covers it.
    /// - A package inside one of the enclosing package's own source
    ///   directories (`src`, `test`, `native`, `stubs`) is walked: everything
    ///   there is the package's own ([`is_in_source_dir`]).
    /// - `.gitignore` plays no part.
    #[must_use]
    pub fn skip_nested_packages(mut self, skip: bool) -> Self {
        self.skip_nested_packages = skip;
        self
    }

    // ── Preset constructors ─────────────────────────────────────────────

    /// Preset for collecting `.bt` source files.
    ///
    /// Recursive, sorted, strict errors. Follows symlinks to files
    /// (BT-4105) but never traverses into symlinked directories. Excludes
    /// `.git`/`target`/`node_modules`/`_build` — `_build/deps/`
    /// holds full source checkouts for git/registry dependencies (a path
    /// dependency's source stays wherever the path points, outside
    /// `_build`, but a git/registry dependency is cloned straight into
    /// `_build/deps/<name>/`, `.bt` sources included), so any caller that
    /// walks a project root or bare directory — `beamtalk lint`,
    /// `beamtalk build` on a manifest-less directory, dependency-source
    /// collection when a dependency has no `src/` — would otherwise treat a
    /// dependency's own vendored sources as first-party project files: lint
    /// diagnostics against code the user doesn't own, and (for a name that
    /// also appears in the project's own dependency-exported alias/protocol
    /// info, seeded independently via the proper dependency-resolution
    /// path) a spurious duplicate declaration under a different `package`
    /// stamp, which `AliasRegistry::add_pre_loaded`'s identity check cannot
    /// recognise as the same physical declaration.
    pub fn source_files() -> Self {
        Self::new()
            .extensions(&["bt"])
            .exclude_dirs(&SKIPPED_SOURCE_DIRS)
    }

    /// Preset for collecting `.bt` test files.
    ///
    /// Same as `source_files()` but also excludes `fixtures/`. `exclude_dirs`
    /// replaces rather than extends the excluded-dir set, so this repeats
    /// `source_files()`'s list explicitly rather than building on top of it.
    pub fn test_files() -> Self {
        let mut skipped = SKIPPED_SOURCE_DIRS.to_vec();
        skipped.push(FIXTURES_DIR_NAME);
        Self::new().extensions(&["bt"]).exclude_dirs(&skipped)
    }

    /// Preset for collecting formattable files (`.bt` and `.btscript`),
    /// skipping gitignored paths (see [`FileWalker::respect_gitignore`]).
    pub fn format_files() -> Self {
        Self::new()
            .extensions(&["bt", "btscript"])
            .respect_gitignore(true)
    }

    /// Preset for collecting `.btscript` test files.
    #[cfg(test)]
    pub fn btscript_files() -> Self {
        Self::new().extensions(&["btscript"])
    }

    /// Preset for collecting native `.erl` files.
    ///
    /// Recursive (covers both `native/*.erl` and `native/test/*.erl`),
    /// excludes `include/` (header files are not linted/formatted).
    pub fn native_erl_files() -> Self {
        Self::new().extensions(&["erl"]).exclude_dirs(&["include"])
    }

    /// Preset for LSP/IDE preloading with a file budget.
    ///
    /// Skips common non-source directories (`.git`, `target`, `node_modules`,
    /// `_build`), silently ignores errors, and caps the number of files.
    /// Like the build, it does not consult `.gitignore`, so the LSP indexes
    /// exactly the sources that build.
    pub fn preload_files(budget: usize) -> Self {
        Self::new()
            .extensions(&["bt"])
            .exclude_dirs(&SKIPPED_SOURCE_DIRS)
            .max_files(budget)
            .strict_errors(false)
    }

    /// Preset for linting `.bt` files.
    ///
    /// `source_files()` — recursive, sorted, strict errors, excluding
    /// `.git`/`target`/`node_modules`/`_build` — plus skipping gitignored
    /// paths (see [`FileWalker::respect_gitignore`]).
    pub fn lint_files() -> Self {
        Self::source_files().respect_gitignore(true)
    }

    /// Preset for finding the native `.erl` files of packages in a source tree:
    /// what [`FileWalker::lint_files`] skips, and `include/` as
    /// [`FileWalker::native_erl_files`] does.
    pub fn lint_erl_files() -> Self {
        let mut walker = Self::lint_files().extensions(&["erl"]);
        walker.excluded_dirs.insert("include".to_string());
        walker
    }

    // ── Walking ─────────────────────────────────────────────────────────

    /// Walk from `path`, returning matching files.
    ///
    /// If `path` is a file, validates it matches the configured extensions and
    /// returns it as a single-element vector.
    ///
    /// If `path` is a directory, recursively (or non-recursively, per config)
    /// collects matching files.
    ///
    /// # Errors
    ///
    /// Returns an error if the path does not exist, if the file has the wrong
    /// extension, or if a directory cannot be read (when `strict_errors` is true).
    pub fn walk(&self, path: impl AsRef<Utf8Path>) -> miette::Result<Vec<Utf8PathBuf>> {
        let path = path.as_ref();

        if path.is_file() {
            return self.validate_single_file(path);
        }

        if !path.exists() {
            miette::bail!("Path '{}' does not exist", path);
        }

        let mut files = Vec::new();
        // `None` (neither gitignore handling nor the nested-package stop on,
        // or a root that cannot be canonicalised) means nothing is ignored
        // and no package is skipped.
        let canonical_root = if self.respect_gitignore || self.skip_nested_packages {
            crate::paths::canonicalize(path).ok()
        } else {
            None
        };
        let mut ignores = match &canonical_root {
            Some(root) if self.respect_gitignore => IgnoreStack::above_walk_root(root),
            _ => IgnoreStack::default(),
        };
        // The package the walk starts in, when nested packages are skipped.
        let package_root = canonical_root
            .as_deref()
            .filter(|_| self.skip_nested_packages)
            .and_then(nearest_package_root);
        self.walk_dir(
            path,
            canonical_root.as_deref(),
            package_root,
            &mut ignores,
            &mut files,
        )?;

        if self.sort {
            files.sort();
        }

        Ok(files)
    }

    /// Walk from `path`, returning `std::path::PathBuf` results.
    ///
    /// Used by consumers that don't require UTF-8 paths (LSP, MCP, build-corpus).
    /// Delegates to [`walk`][FileWalker::walk] after converting to a UTF-8 path.
    /// All beamtalk source files must be valid UTF-8, so non-UTF-8 paths produce
    /// an early error.
    ///
    /// # Errors
    ///
    /// Returns an error if the path is not valid UTF-8, does not exist, has the
    /// wrong extension, or if a directory cannot be read (when `strict_errors` is true).
    pub fn walk_pathbuf(&self, path: &std::path::Path) -> miette::Result<Vec<std::path::PathBuf>> {
        let utf8 = camino::Utf8Path::from_path(path)
            .ok_or_else(|| miette::miette!(beamtalk_process::utf8_path::not_utf8(path)))?;
        Ok(self
            .walk(utf8)?
            .into_iter()
            .map(camino::Utf8PathBuf::into_std_path_buf)
            .collect())
    }

    // ── Internal helpers ────────────────────────────────────────────────

    fn validate_single_file(&self, path: &Utf8Path) -> miette::Result<Vec<Utf8PathBuf>> {
        if self.extensions.is_empty() || self.matches_extension_utf8(path) {
            Ok(vec![path.to_path_buf()])
        } else {
            let ext_list = self
                .extensions
                .iter()
                .map(|e| format!(".{e}"))
                .collect::<Vec<_>>()
                .join(", ");
            miette::bail!("Expected a {ext_list} file, got '{path}'");
        }
    }

    fn budget_exhausted(&self, files: &[impl Sized]) -> bool {
        self.max_files.is_some_and(|max| files.len() >= max)
    }

    /// Walk `dir`, whose canonical path is `canonical_dir` when gitignore
    /// handling or the nested-package stop is active, applying its own
    /// `.gitignore` (if any, and when gitignore handling is on) — and, at a
    /// nested repository, dropping the outer rules — for the duration of its
    /// subtree (see [`IgnoreStack::enter_dir`]). `package_root` is the
    /// canonical root of the package the walk started in, when nested
    /// packages are skipped.
    fn walk_dir(
        &self,
        dir: &Utf8Path,
        canonical_dir: Option<&Path>,
        package_root: Option<&Path>,
        ignores: &mut IgnoreStack,
        files: &mut Vec<Utf8PathBuf>,
    ) -> miette::Result<()> {
        if self.budget_exhausted(files) {
            return Ok(());
        }
        let entered = canonical_dir
            .filter(|_| self.respect_gitignore)
            .map(|canonical| ignores.enter_dir(canonical));
        let result = self.walk_dir_entries(dir, canonical_dir, package_root, ignores, files);
        if let Some(entered) = entered {
            ignores.leave_dir(entered);
        }
        result
    }

    fn walk_dir_entries(
        &self,
        dir: &Utf8Path,
        canonical_dir: Option<&Path>,
        package_root: Option<&Path>,
        ignores: &mut IgnoreStack,
        files: &mut Vec<Utf8PathBuf>,
    ) -> miette::Result<()> {
        let entries = if self.strict_errors {
            fs::read_dir(dir)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to read directory '{dir}'"))?
        } else {
            match fs::read_dir(dir) {
                Ok(entries) => entries,
                Err(_) => return Ok(()),
            }
        };

        for entry in entries {
            if self.budget_exhausted(files) {
                return Ok(());
            }

            let entry: fs::DirEntry = if self.strict_errors {
                entry.into_diagnostic()?
            } else {
                match entry {
                    Ok(e) => e,
                    Err(_) => continue,
                }
            };

            let file_type = if self.strict_errors {
                entry.file_type().into_diagnostic()?
            } else {
                match entry.file_type() {
                    Ok(ft) => ft,
                    Err(_) => continue,
                }
            };

            let entry_path = Utf8PathBuf::from_path_buf(entry.path())
                .map_err(|p| miette::miette!(beamtalk_process::utf8_path::not_utf8(&p)))?;

            let canonical_entry = canonical_dir.map(|dir| dir.join(entry.file_name()));
            let is_ignored = |is_dir: bool| {
                canonical_entry
                    .as_deref()
                    .is_some_and(|path| ignores.is_ignored(path, is_dir))
            };

            if file_type.is_symlink() {
                if !is_ignored(false) {
                    self.collect_symlink_target(&entry_path, files)?;
                }
                continue;
            }

            if file_type.is_dir() {
                if self.is_excluded_dir(&entry_path)
                    || is_ignored(true)
                    || is_other_package(package_root, canonical_entry.as_deref())
                {
                    continue;
                }
                if self.recursive {
                    self.walk_dir(
                        &entry_path,
                        canonical_entry.as_deref(),
                        package_root,
                        ignores,
                        files,
                    )?;
                }
            } else if file_type.is_file()
                && self.matches_extension_utf8(&entry_path)
                && !is_ignored(false)
            {
                files.push(entry_path);
            }
        }

        Ok(())
    }

    /// Resolve a symlink entry discovered during a directory walk (BT-4105).
    ///
    /// When `skip_symlinks` is set, symlinks are ignored entirely. Otherwise
    /// symlinks to files are followed — like `erlc` and most build tools —
    /// and collected under the link's own path when the link's name matches
    /// the extension filter, so module-name derivation and diagnostics keep
    /// referring to the path the user sees. Symlinks to directories are
    /// never traversed (recursing into them risks infinite cycles), and
    /// other non-file targets are ignored. A dangling symlink whose name
    /// matches the filter is a read error: fatal under `strict_errors`,
    /// silently skipped otherwise.
    fn collect_symlink_target(
        &self,
        link_path: &Utf8Path,
        files: &mut Vec<Utf8PathBuf>,
    ) -> miette::Result<()> {
        if self.skip_symlinks || !self.matches_extension_utf8(link_path) {
            return Ok(());
        }
        match fs::metadata(link_path) {
            Ok(target) if target.is_file() => {
                files.push(link_path.to_path_buf());
                Ok(())
            }
            Ok(_) => Ok(()),
            Err(err) => {
                if self.strict_errors {
                    miette::bail!("'{link_path}' is a dangling symlink: {err}");
                }
                Ok(())
            }
        }
    }

    fn matches_extension_utf8(&self, path: &Utf8Path) -> bool {
        if self.extensions.is_empty() {
            return true;
        }
        path.extension()
            .is_some_and(|ext| self.extensions.iter().any(|e| e == ext))
    }

    fn is_excluded_dir(&self, path: &Utf8Path) -> bool {
        if self.excluded_dirs.is_empty() {
            return false;
        }
        path.file_name()
            .is_some_and(|name| self.excluded_dirs.contains(name))
    }
}

/// Whether `dir`, below `package_root` and spelled like it, holds a package
/// other than the one at `package_root` (see
/// [`FileWalker::skip_nested_packages`] and [`is_project_source`]). Always
/// `false` without a `package_root`.
fn is_other_package(package_root: Option<&Path>, dir: Option<&Path>) -> bool {
    let (Some(package_root), Some(dir)) = (package_root, dir) else {
        return false;
    };
    dir.join("beamtalk.toml").is_file() && !is_in_source_dir(package_root, dir)
}

/// Whether `file`, found under a project's source directory, is source that
/// the project is built from. In a project with no `src/`, that directory is
/// `project_root` itself, which also holds:
///
/// - `stubs/`, which the native-stub pipeline scans separately and never
///   compiles as ordinary source (a `declare native:` block there is a hard
///   error everywhere else);
/// - a package's `test/`, which only `beamtalk test` compiles. As source, a
///   dependency's tests would end up in the builds and releases that use it
///   (BT-7027);
/// - clones and worktrees of other projects ([`is_in_other_repository`]);
/// - other projects with a `beamtalk.toml` of their own, the same ones
///   [`FileWalker::skip_nested_packages`] keeps `beamtalk test <dir>` and
///   `beamtalk doc <dir>` out of (BT-7268).
///
/// A directory without a `beamtalk.toml` has no such tests or other projects.
#[must_use]
pub fn is_project_source(project_root: &Utf8Path, file: &Utf8Path) -> bool {
    let is_stub = file.starts_with(project_root.join("stubs"));
    let is_package = || project_root.join("beamtalk.toml").is_file();
    let is_test = file.starts_with(project_root.join("test")) && is_package();
    let is_other = || {
        file.parent().is_some_and(|dir| {
            let (root, dir) = (project_root.as_std_path(), dir.as_std_path());
            let is_in_nested_package = || {
                dir.starts_with(root)
                    && dir
                        .ancestors()
                        .take_while(|dir| *dir != root)
                        .any(|dir| is_other_package(Some(root), Some(dir)))
            };
            (is_in_other_repository(root, dir) || is_in_nested_package()) && is_package()
        })
    };
    !is_stub && !is_test && !is_other()
}

/// Finds a project's `.bt` source files: those in `src/` if it exists, else in
/// `project_root` itself, that [`is_project_source`] accepts.
///
/// Shared by `beamtalk build`/`lint`/`test` source discovery, dependency
/// source indexing, and the compiler port's project-scope alias scan
/// (BT-4322) — one rule, one implementation, so a change here (a new
/// excluded dir, a new layout) applies to every surface at once.
///
/// # Errors
///
/// Returns an error if the search directory does not exist or cannot be read.
pub fn collect_project_source_files(project_root: &Utf8Path) -> miette::Result<Vec<Utf8PathBuf>> {
    let src_dir = project_root.join("src");
    let search_dir = if src_dir.exists() {
        src_dir
    } else {
        project_root.to_path_buf()
    };

    let files = FileWalker::source_files().walk(&search_dir)?;
    Ok(files
        .into_iter()
        .filter(|f| is_project_source(project_root, f))
        .collect())
}

/// The `.gitignore` matchers in effect at the current point of a walk
/// (BT-4135), outermost first. Matchers are rooted at canonical directory
/// paths, so entries are matched by their canonical path rather than the
/// walk's own (possibly relative) spelling of it.
#[derive(Debug, Default)]
struct IgnoreStack {
    matchers: Vec<Gitignore>,
}

/// What [`IgnoreStack::enter_dir`] changed, for
/// [`IgnoreStack::leave_dir`] to undo.
#[derive(Debug)]
struct EnteredDir {
    /// Whether the directory's own `.gitignore` was pushed.
    pushed: bool,
    /// The outer matchers set aside at a nested repository root.
    outer: Option<Vec<Gitignore>>,
}

impl IgnoreStack {
    /// Seed the stack with the rules that apply from above a walk rooted at
    /// `canonical_root`: the `.gitignore` files of the directories from the
    /// enclosing repository root down to, but not including, the walk root
    /// (whose own `.gitignore` `walk_dir` pushes).
    ///
    /// An explicitly walked directory is always walked: when those rules
    /// ignore the walk root or a directory on the way down to it (e.g.
    /// `_build/` or `_build/**` above a walk of `_build/deps/<dep>/src`),
    /// every rule from above that ignored directory is dropped, since a glob
    /// like `_build/**` would otherwise still match every entry inside the
    /// root. `.gitignore` files below the ignored directory (a dependency's
    /// own) still apply.
    fn above_walk_root(canonical_root: &Path) -> Self {
        let mut stack = Self::default();
        let Some(repo_root) = canonical_root
            .ancestors()
            .find(|dir| dir.join(".git").exists())
        else {
            return stack;
        };
        let mut ancestors: Vec<&Path> = canonical_root
            .ancestors()
            .skip(1)
            .take_while(|dir| dir.starts_with(repo_root))
            .collect();
        ancestors.reverse();
        for (i, dir) in ancestors.iter().enumerate() {
            // `dir` is checked against the rules from above it before its
            // own `.gitignore` is pushed; the repository root (`i == 0`) is
            // never itself ignored.
            if i > 0 && stack.is_ignored(dir, true) {
                stack = Self::default();
            }
            stack.push_dir(dir);
        }
        if stack.is_ignored(canonical_root, true) {
            stack = Self::default();
        }
        stack
    }

    /// Push `dir`'s `.gitignore`, returning whether one was pushed.
    fn push_dir(&mut self, dir: &Path) -> bool {
        self.push_file(dir, &dir.join(".gitignore"))
    }

    /// Push a matcher rooted at `root` built from the ignore file `file`.
    /// Returns `false` (pushing nothing) when the file is absent, has no
    /// rules, or cannot be parsed (logged).
    fn push_file(&mut self, root: &Path, file: &Path) -> bool {
        if !file.is_file() {
            return false;
        }
        let mut builder = GitignoreBuilder::new(root);
        if let Some(err) = builder.add(file) {
            warn!("ignoring malformed rules in '{}': {err}", file.display());
        }
        match builder.build() {
            Ok(matcher) if !matcher.is_empty() => {
                self.matchers.push(matcher);
                true
            }
            Ok(_) => false,
            Err(err) => {
                warn!("failed to load '{}': {err}", file.display());
                false
            }
        }
    }

    /// Enter `dir` during the walk: push its `.gitignore`, and when `dir`
    /// is the root of a nested repository (it contains `.git`, a directory
    /// or — for submodules and worktrees — a file), first set aside every
    /// outer matcher, since git applies only the nested repository's own
    /// rules inside it (BT-4386). Whether `dir` itself is ignored was
    /// already decided by the outer rules before the walk entered it.
    ///
    /// At the walk root the reset is a no-op: [`above_walk_root`] seeds
    /// nothing from above a root that contains `.git`.
    ///
    /// [`above_walk_root`]: Self::above_walk_root
    fn enter_dir(&mut self, dir: &Path) -> EnteredDir {
        let outer = dir
            .join(".git")
            .exists()
            .then(|| std::mem::take(&mut self.matchers));
        let pushed = self.push_dir(dir);
        EnteredDir { pushed, outer }
    }

    /// Undo the matching [`enter_dir`](Self::enter_dir).
    fn leave_dir(&mut self, entered: EnteredDir) {
        if entered.pushed {
            self.matchers.pop();
        }
        if let Some(outer) = entered.outer {
            self.matchers = outer;
        }
    }

    /// Whether the entry at canonical `path` is ignored. The innermost
    /// matcher with an opinion wins, so a nested `!pattern` re-includes what
    /// an outer file ignored.
    fn is_ignored(&self, path: &Path, is_dir: bool) -> bool {
        for matcher in self.matchers.iter().rev() {
            match matcher.matched(path, is_dir) {
                Match::Ignore(_) => return true,
                Match::Whitelist(_) => return false,
                Match::None => {}
            }
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Linux only: other file systems refuse such a name.
    #[cfg(target_os = "linux")]
    #[test]
    fn names_a_file_that_is_not_utf8() {
        use std::os::unix::ffi::OsStrExt;
        let temp = tempfile::tempdir().unwrap();
        let name = std::ffi::OsStr::from_bytes(b"na\xEFve.bt");
        std::fs::write(temp.path().join(name), "").unwrap();

        let err = FileWalker::source_files()
            .walk_pathbuf(temp.path())
            .unwrap_err()
            .to_string();
        assert!(err.contains(r#"na\xEFve.bt" is not valid UTF-8"#), "{err}");
    }

    #[test]
    fn test_source_files_preset() {
        let walker = FileWalker::source_files();
        assert_eq!(walker.extensions, vec!["bt"]);
        assert!(!walker.skip_symlinks);
        assert!(walker.strict_errors);
        assert!(walker.sort);
        assert!(walker.recursive);
        assert!(walker.excluded_dirs.contains(".git"));
        assert!(walker.excluded_dirs.contains("target"));
        assert!(walker.excluded_dirs.contains("node_modules"));
        assert!(walker.excluded_dirs.contains("_build"));
        assert!(walker.max_files.is_none());
    }

    /// A directory walk over a project root must never treat a
    /// git/registry dependency's vendored checkout under `_build/deps/` as
    /// first-party source — see `source_files()`'s doc for the false
    /// alias-collision/spurious-lint-diagnostic consequences when it does.
    #[test]
    fn test_source_files_excludes_build_dir() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir_all(dir_path.join("_build").join("deps").join("somedep")).unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(
            dir_path
                .join("_build")
                .join("deps")
                .join("somedep")
                .join("vendored.bt"),
            "",
        )
        .unwrap();

        let files = FileWalker::source_files().walk(dir_path).unwrap();
        assert_eq!(files.len(), 1);
        assert!(files[0].as_str().ends_with("a.bt"));
    }

    #[test]
    fn test_test_files_preset() {
        let walker = FileWalker::test_files();
        assert_eq!(walker.extensions, vec!["bt"]);
        assert!(walker.excluded_dirs.contains("fixtures"));
    }

    #[test]
    fn test_preload_files_preset() {
        let walker = FileWalker::preload_files(100);
        assert_eq!(walker.max_files, Some(100));
        assert!(!walker.strict_errors);
        assert!(walker.excluded_dirs.contains(".git"));
        assert!(walker.excluded_dirs.contains("target"));
        assert!(walker.excluded_dirs.contains("node_modules"));
        assert!(walker.excluded_dirs.contains("_build"));
    }

    #[test]
    fn test_walk_single_file() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("test.bt");
        fs::write(&file, "").unwrap();

        let walker = FileWalker::source_files();
        let files = walker.walk(&file).unwrap();
        assert_eq!(files, vec![file]);
    }

    #[test]
    fn test_walk_single_file_wrong_extension() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("test.txt");
        fs::write(&file, "").unwrap();

        let walker = FileWalker::source_files();
        let result = walker.walk(&file);
        assert!(result.is_err());
    }

    #[test]
    fn test_walk_directory_sorted() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::write(dir_path.join("b.bt"), "").unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(dir_path.join("c.txt"), "").unwrap();

        let walker = FileWalker::source_files();
        let files = walker.walk(dir_path).unwrap();
        assert_eq!(files.len(), 2);
        assert!(files[0].as_str().ends_with("a.bt"));
        assert!(files[1].as_str().ends_with("b.bt"));
    }

    #[test]
    fn test_walk_recursive() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(dir_path.join("sub")).unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(dir_path.join("sub").join("b.bt"), "").unwrap();

        let walker = FileWalker::source_files();
        let files = walker.walk(dir_path).unwrap();
        assert_eq!(files.len(), 2);
    }

    #[test]
    fn test_walk_non_recursive() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(dir_path.join("sub")).unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(dir_path.join("sub").join("b.bt"), "").unwrap();

        let walker = FileWalker::source_files().recursive(false);
        let files = walker.walk(dir_path).unwrap();
        assert_eq!(files.len(), 1);
    }

    #[test]
    fn test_walk_excludes_dirs() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(dir_path.join("fixtures")).unwrap();
        fs::create_dir(dir_path.join("keep")).unwrap();
        fs::write(dir_path.join("fixtures").join("a.bt"), "").unwrap();
        fs::write(dir_path.join("keep").join("b.bt"), "").unwrap();

        let walker = FileWalker::test_files();
        let files = walker.walk(dir_path).unwrap();
        assert_eq!(files.len(), 1);
        assert!(files[0].as_str().ends_with("b.bt"));
    }

    #[test]
    fn test_walk_max_files() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        for i in 0..10 {
            fs::write(dir_path.join(format!("{i:02}.bt")), "").unwrap();
        }

        let walker = FileWalker::source_files().max_files(3);
        let files = walker.walk(dir_path).unwrap();
        // max_files caps collection; sort happens after, so we get some 3 files
        assert!(files.len() <= 3);
    }

    #[test]
    fn test_walk_nonexistent_path() {
        let walker = FileWalker::source_files();
        let result = walker.walk("/nonexistent/path");
        assert!(result.is_err());
    }

    #[test]
    fn test_walk_pathbuf() {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("test.bt"), "").unwrap();

        let walker = FileWalker::source_files();
        let files = walker.walk_pathbuf(dir.path()).unwrap();
        assert_eq!(files.len(), 1);
    }

    #[test]
    fn test_format_files_preset() {
        let walker = FileWalker::format_files();
        assert_eq!(walker.extensions, vec!["bt", "btscript"]);
    }

    #[test]
    fn test_btscript_files_preset() {
        let walker = FileWalker::btscript_files();
        assert_eq!(walker.extensions, vec!["btscript"]);
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_follows_symlink_to_file() {
        // BT-4105: a symlinked `.bt` file must be collected, not silently
        // skipped. The link's own path is reported so module-name
        // derivation keeps working as if it were a regular file.
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let real_file = dir_path.join("real.bt");
        fs::write(&real_file, "").unwrap();
        let link = dir_path.join("link.bt");
        std::os::unix::fs::symlink(&real_file, &link).unwrap();

        let files = FileWalker::source_files().walk(dir_path).unwrap();
        assert_eq!(files.len(), 2);
        assert_eq!(files[0].as_str(), link.as_str());
        assert!(files[1].as_str().ends_with("real.bt"));
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_symlink_outside_tree_is_followed_under_link_name() {
        // BT-4105 repro shape: the link lives in the walked tree while its
        // target lives elsewhere; the extension filter applies to the
        // link's name, not the target's.
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let outside = dir_path.join("elsewhere");
        fs::create_dir(&outside).unwrap();
        fs::write(outside.join("spike_handler.txt"), "").unwrap();
        let link = dir_path.join("spike_handler.bt");
        std::os::unix::fs::symlink(outside.join("spike_handler.txt"), &link).unwrap();
        // A non-matching link name is not collected even when its target
        // has a matching extension.
        fs::write(outside.join("other.bt"), "").unwrap();
        std::os::unix::fs::symlink(outside.join("other.bt"), dir_path.join("other.txt")).unwrap();

        let files = FileWalker::source_files().walk(dir_path).unwrap();
        assert_eq!(files, vec![outside.join("other.bt"), link]);
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_skip_symlinks_opt_out() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let real_file = dir_path.join("real.bt");
        fs::write(&real_file, "").unwrap();
        std::os::unix::fs::symlink(&real_file, dir_path.join("link.bt")).unwrap();

        let files = FileWalker::source_files()
            .skip_symlinks(true)
            .walk(dir_path)
            .unwrap();
        assert_eq!(files.len(), 1);
        assert!(files[0].as_str().ends_with("real.bt"));
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_never_traverses_symlinked_dir() {
        // Symlinked directories are never descended into, so a cycle
        // (link back to an ancestor) cannot cause infinite recursion.
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let sub = dir_path.join("sub");
        fs::create_dir(&sub).unwrap();
        fs::write(sub.join("inner.bt"), "").unwrap();
        // Extension-matching names so the resolve-then-skip-dir branch is
        // exercised, not just the name filter: `cycle.bt` links back to an
        // ancestor, which naive traversal would follow forever.
        std::os::unix::fs::symlink(dir_path, sub.join("cycle.bt")).unwrap();
        std::os::unix::fs::symlink(&sub, dir_path.join("linked_sub.bt")).unwrap();

        let files = FileWalker::source_files().walk(dir_path).unwrap();
        assert_eq!(files.len(), 1);
        assert!(files[0].as_str().ends_with("inner.bt"));
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_dangling_symlink_strict_errors() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        std::os::unix::fs::symlink(dir_path.join("missing.bt"), dir_path.join("dangling.bt"))
            .unwrap();

        let result = FileWalker::source_files().walk(dir_path);
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("dangling symlink"), "unexpected error: {err}");
    }

    #[cfg(unix)]
    #[test]
    fn test_walk_dangling_symlink_lenient_skips() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::write(dir_path.join("real.bt"), "").unwrap();
        std::os::unix::fs::symlink(dir_path.join("missing.bt"), dir_path.join("dangling.bt"))
            .unwrap();
        // A self-referential link (ELOOP) resolves the same way.
        std::os::unix::fs::symlink(dir_path.join("loop.bt"), dir_path.join("loop.bt")).unwrap();

        let files = FileWalker::source_files()
            .strict_errors(false)
            .walk(dir_path)
            .unwrap();
        assert_eq!(files.len(), 1);
        assert!(files[0].as_str().ends_with("real.bt"));
    }

    // ── .gitignore handling (BT-4135) ───────────────────────────────────

    fn write_file(path: &Utf8Path, content: &str) {
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, content).unwrap();
    }

    /// Relative paths (`/`-separated) of `files` under `root`, sorted.
    fn relative_names(root: &Utf8Path, files: &[Utf8PathBuf]) -> Vec<String> {
        let mut names: Vec<String> = files
            .iter()
            .map(|f| {
                f.strip_prefix(root)
                    .unwrap()
                    .components()
                    .map(|c| c.as_str())
                    .collect::<Vec<_>>()
                    .join("/")
            })
            .collect();
        names.sort();
        names
    }

    /// The reported bug: a gitignored `.worktrees/` holding a nested
    /// checkout must not be walked, or every project command reports each
    /// file twice.
    #[test]
    fn test_walk_skips_gitignored_nested_checkout() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(root.join(".git")).unwrap();
        write_file(&root.join(".gitignore"), ".worktrees/\n*.gen.bt\n");
        write_file(&root.join("src/main.bt"), "");
        write_file(&root.join("src/skip.gen.bt"), "");
        // A nested checkout: its `.git` is a file, as for `git worktree`.
        write_file(&root.join(".worktrees/feature/.git"), "gitdir: elsewhere\n");
        write_file(&root.join(".worktrees/feature/src/main.bt"), "");

        let files = FileWalker::lint_files().walk(root).unwrap();
        assert_eq!(relative_names(root, &files), vec!["src/main.bt"]);
    }

    /// Only lint and fmt honour `.gitignore`: build, test, doc and LSP
    /// preload walk everything they find, so a generated, uncommitted
    /// source still builds and is indexed.
    #[test]
    fn test_walk_respect_gitignore_opt_out() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(root.join(".git")).unwrap();
        write_file(&root.join(".gitignore"), "ignored/\n*.gen.bt\n");
        write_file(&root.join("a.bt"), "");
        write_file(&root.join("b.gen.bt"), "");
        write_file(&root.join("ignored/c.bt"), "");
        let all = vec!["a.bt", "b.gen.bt", "ignored/c.bt"];

        for walker in [
            FileWalker::source_files(),
            FileWalker::test_files(),
            FileWalker::preload_files(100),
            FileWalker::lint_files().respect_gitignore(false),
        ] {
            let files = walker.walk(root).unwrap();
            assert_eq!(relative_names(root, &files), all);
        }
        let files = FileWalker::lint_files().walk(root).unwrap();
        assert_eq!(relative_names(root, &files), vec!["a.bt"]);
        let files = FileWalker::format_files().walk(root).unwrap();
        assert_eq!(relative_names(root, &files), vec!["a.bt"]);
    }

    /// A nested `.gitignore` applies to its own subtree only, and a deeper
    /// `!` negation re-includes what an outer file ignored.
    #[test]
    fn test_walk_nested_gitignore_and_negation() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        write_file(&root.join(".gitignore"), "*.gen.bt\n");
        write_file(&root.join("lib/.gitignore"), "!keep.gen.bt\nlocal/\n");
        write_file(&root.join("top.gen.bt"), "");
        write_file(&root.join("local/a.bt"), "");
        write_file(&root.join("lib/keep.gen.bt"), "");
        write_file(&root.join("lib/drop.gen.bt"), "");
        write_file(&root.join("lib/local/b.bt"), "");

        let files = FileWalker::lint_files().walk(root).unwrap();
        assert_eq!(
            relative_names(root, &files),
            vec!["lib/keep.gen.bt", "local/a.bt"]
        );
    }

    /// Inside a repository, `.gitignore` files above the walk root (up to
    /// the repository root) apply too — but the walk root itself is always
    /// walked, even when an ancestor rule ignores it. The per-clone
    /// `.git/info/exclude` never applies.
    #[test]
    fn test_walk_applies_ancestor_rules_inside_repo_but_not_to_root() {
        let dir = tempfile::tempdir().unwrap();
        let repo = Utf8Path::from_path(dir.path()).unwrap();
        write_file(&repo.join(".git/info/exclude"), "excluded.bt\n");
        write_file(&repo.join(".gitignore"), "scratch/\n_vendor/\n");
        write_file(&repo.join("pkg/a.bt"), "");
        write_file(&repo.join("pkg/excluded.bt"), "");
        write_file(&repo.join("pkg/scratch/b.bt"), "");
        write_file(&repo.join("_vendor/dep/c.bt"), "");

        let pkg = repo.join("pkg");
        let files = FileWalker::lint_files().walk(&pkg).unwrap();
        assert_eq!(relative_names(&pkg, &files), vec!["a.bt", "excluded.bt"]);

        let vendor = repo.join("_vendor");
        let files = FileWalker::lint_files().walk(&vendor).unwrap();
        assert_eq!(relative_names(&vendor, &files), vec!["dep/c.bt"]);
    }

    /// A glob ancestor rule (`_build/**`) matches entries *inside* the walk
    /// root, not just the root itself; an explicitly walked directory under
    /// it must still yield its files (dependency sources under
    /// `_build/deps/<dep>/src`).
    #[test]
    fn test_walk_root_under_glob_ignored_ancestor_is_walked() {
        let dir = tempfile::tempdir().unwrap();
        let repo = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(repo.join(".git")).unwrap();
        write_file(&repo.join(".gitignore"), "_build/**\n");
        write_file(&repo.join("_build/deps/dep/src/c.bt"), "");
        write_file(&repo.join("src/a.bt"), "");

        let dep_src = repo.join("_build/deps/dep/src");
        let files = FileWalker::lint_files().walk(&dep_src).unwrap();
        assert_eq!(relative_names(&dep_src, &files), vec!["c.bt"]);

        // A dependency's own `.gitignore` below the ignored ancestor still
        // applies.
        write_file(&repo.join("_build/deps/dep/.gitignore"), "src/scratch/\n");
        write_file(&repo.join("_build/deps/dep/src/scratch/d.bt"), "");
        let files = FileWalker::lint_files().walk(&dep_src).unwrap();
        assert_eq!(relative_names(&dep_src, &files), vec!["c.bt"]);

        // The rule still applies to a walk from the repository root.
        let files = FileWalker::lint_files().walk(repo).unwrap();
        assert_eq!(relative_names(repo, &files), vec!["src/a.bt"]);
    }

    /// A nested repository (`sub/.git`, here a file as for a submodule) is
    /// governed by its own `.gitignore` files only: the outer `*.gen.bt`
    /// rule stops applying inside it, `sub/.gitignore` still does, and the
    /// outer rules apply again once the walk leaves it (BT-4386).
    #[test]
    fn test_walk_nested_repository_resets_outer_rules() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        fs::create_dir(root.join(".git")).unwrap();
        write_file(&root.join(".gitignore"), "*.gen.bt\n");
        write_file(&root.join("a.gen.bt"), "");
        write_file(&root.join("sub/.git"), "gitdir: ../.git/modules/sub\n");
        write_file(&root.join("sub/.gitignore"), "*.tmp.bt\n");
        write_file(&root.join("sub/x.gen.bt"), "");
        write_file(&root.join("sub/y.tmp.bt"), "");
        write_file(&root.join("sub/deep/z.gen.bt"), "");
        write_file(&root.join("sub/deep/w.tmp.bt"), "");
        write_file(&root.join("z/after.gen.bt"), "");
        write_file(&root.join("z/after.tmp.bt"), "");

        let expected = vec!["sub/deep/z.gen.bt", "sub/x.gen.bt", "z/after.tmp.bt"];
        let files = FileWalker::lint_files().walk(root).unwrap();
        assert_eq!(relative_names(root, &files), expected);

        // A `.git` directory marks a nested repository too, and a walk
        // rooted inside the nested repository sees only its rules.
        fs::remove_file(root.join("sub/.git")).unwrap();
        fs::create_dir(root.join("sub/.git")).unwrap();
        let files = FileWalker::lint_files().walk(root).unwrap();
        assert_eq!(relative_names(root, &files), expected);
        let deep = root.join("sub/deep");
        let files = FileWalker::lint_files().walk(&deep).unwrap();
        assert_eq!(relative_names(&deep, &files), vec!["z.gen.bt"]);
    }

    /// Outside any repository, `.gitignore` files above the walk root do
    /// not apply.
    #[test]
    fn test_walk_ignores_ancestor_gitignore_outside_repo() {
        let dir = tempfile::tempdir().unwrap();
        let outer = Utf8Path::from_path(dir.path()).unwrap();
        write_file(&outer.join(".gitignore"), "*.bt\n");
        write_file(&outer.join("proj/a.bt"), "");

        let proj = outer.join("proj");
        let files = FileWalker::lint_files().walk(&proj).unwrap();
        assert_eq!(relative_names(&proj, &files), vec!["a.bt"]);
    }

    // ── Nested packages (BT-7268) ───────────────────────────────────────

    /// A package `outer` holding another package in `.factory/other`, and a
    /// package of its own tests in `test/sub`.
    fn outer_with_a_nested_package(root: &Utf8Path) -> Utf8PathBuf {
        let outer = root.join("outer");
        for file in [
            "beamtalk.toml",
            "src/a.bt",
            "test/a_test.bt",
            ".factory/other/beamtalk.toml",
            ".factory/other/src/b.bt",
            ".factory/other/test/b_test.bt",
            "test/sub/beamtalk.toml",
            "test/sub/c.bt",
        ] {
            write_file(&outer.join(file), "");
        }
        outer
    }

    #[test]
    fn skip_nested_packages_stops_at_another_project_bt_7268() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        let outer = outer_with_a_nested_package(root);
        let walk = |path: &Utf8Path| {
            let files = FileWalker::test_files()
                .skip_nested_packages(true)
                .walk(path)
                .unwrap();
            relative_names(path, &files)
        };
        let own = vec!["src/a.bt", "test/a_test.bt", "test/sub/c.bt"];

        assert_eq!(walk(&outer), own);
        // `.gitignore` plays no part, in a repository or not.
        fs::create_dir(outer.join(".git")).unwrap();
        assert_eq!(walk(&outer), own);
        write_file(&outer.join(".gitignore"), ".factory/\n");
        assert_eq!(walk(&outer), own);

        // Named, the nested package is walked; so is the one in `test/`.
        assert_eq!(
            walk(&outer.join(".factory/other")),
            vec!["src/b.bt", "test/b_test.bt"]
        );
        assert_eq!(walk(&outer.join("test")), vec!["a_test.bt", "sub/c.bt"]);
        // A folder inside `outer` with no manifest of its own is in `outer`.
        assert!(walk(&outer.join(".factory")).is_empty());
    }

    #[test]
    fn skip_nested_packages_walks_every_package_below_a_bare_folder_bt_7268() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        let bare = root.join("bare");
        for file in ["p/beamtalk.toml", "p/p.bt", "q/beamtalk.toml", "q/q.bt"] {
            write_file(&bare.join(file), "");
        }

        let files = FileWalker::test_files()
            .skip_nested_packages(true)
            .walk(&bare)
            .unwrap();
        assert_eq!(relative_names(&bare, &files), vec!["p/p.bt", "q/q.bt"]);
    }

    /// Only `test` and `doc` stop at a nested package: `lint` and `fmt` check
    /// it on purpose (BT-7096), and build and LSP preload are unchanged.
    #[test]
    fn skip_nested_packages_is_opt_in_bt_7268() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8Path::from_path(dir.path()).unwrap();
        let outer = outer_with_a_nested_package(root);
        let all = vec![
            ".factory/other/src/b.bt",
            ".factory/other/test/b_test.bt",
            "src/a.bt",
            "test/a_test.bt",
            "test/sub/c.bt",
        ];

        for walker in [
            FileWalker::source_files(),
            FileWalker::test_files(),
            FileWalker::preload_files(100),
            FileWalker::lint_files(),
            FileWalker::format_files(),
        ] {
            assert!(!walker.skip_nested_packages);
            let files = walker.walk(&outer).unwrap();
            assert_eq!(relative_names(&outer, &files), all);
        }
    }

    #[test]
    fn a_package_without_src_keeps_tests_and_stubs_out_of_its_sources_bt_7027() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8Path::from_path(temp.path()).unwrap();
        for file in [
            "a.bt",
            "util/b.bt",
            "util/test/c.bt",
            "test/t.bt",
            "stubs/s.bt",
        ] {
            let path = root.join(file);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(path, "").unwrap();
        }
        let sources = || {
            let files = collect_project_source_files(root).unwrap();
            let mut names: Vec<String> = files
                .iter()
                .map(|f| f.strip_prefix(root).unwrap().as_str().replace('\\', "/"))
                .collect();
            names.sort();
            names
        };

        // Not a package: a directory named `test` means nothing special.
        assert_eq!(
            sources(),
            ["a.bt", "test/t.bt", "util/b.bt", "util/test/c.bt"]
        );

        std::fs::write(root.join("beamtalk.toml"), "").unwrap();
        assert_eq!(sources(), ["a.bt", "util/b.bt", "util/test/c.bt"]);
    }

    /// BT-7268: a package without `src/` is not built from a project kept in
    /// a folder below it, with its own `beamtalk.toml`, unless that folder is
    /// in one of the package's source directories.
    #[test]
    fn a_package_without_src_leaves_out_a_nested_project_bt_7268() {
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8Path::from_path(temp.path()).unwrap();
        for file in [
            "a.bt",
            "util/b.bt",
            ".factory/other/beamtalk.toml",
            ".factory/other/src/c.bt",
            ".factory/other/d.bt",
            "native/sub/beamtalk.toml",
            "native/sub/e.bt",
        ] {
            write_file(&root.join(file), "");
        }
        let sources = || relative_names(root, &collect_project_source_files(root).unwrap());

        // Not a package: nothing below it is another project.
        assert_eq!(
            sources(),
            [
                ".factory/other/d.bt",
                ".factory/other/src/c.bt",
                "a.bt",
                "native/sub/e.bt",
                "util/b.bt"
            ]
        );

        write_file(&root.join("beamtalk.toml"), "");
        assert_eq!(sources(), ["a.bt", "native/sub/e.bt", "util/b.bt"]);
        assert!(!is_project_source(
            root,
            &root.join(".factory/other/src/c.bt")
        ));
        assert!(is_project_source(root, &root.join("util/b.bt")));
    }
}
