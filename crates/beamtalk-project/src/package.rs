// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Package-root discovery and source-file collection.
//!
//! **DDD Context:** Build System
//!
//! Shared helpers for tooling that needs to locate a Beamtalk package
//! (identified by `beamtalk.toml`) and enumerate its conventional source
//! directories (`src/` and `test/`).
//!
//! Both the CLI (`beamtalk lint` / `beamtalk fmt`) and the MCP server
//! (`run_lint_structured`, `compute_diagnostic_summary`) use these helpers so
//! lint diagnostics stay consistent between the two entry points.

use std::collections::HashSet;
use std::path::{Path, PathBuf};

use beamtalk_core::build_layout::{BUILD_DIR_NAME, DEPS_DIR_NAME};
use beamtalk_core::file_walker::FileWalker;

/// Canonicalize `path`, falling back to the original path on any I/O error.
///
/// This is a best-effort helper: on success it returns the resolved absolute
/// path; on failure (e.g. the path does not yet exist on disk) it returns a
/// clone of the input unchanged.  Callers that need the error should call
/// `std::fs::canonicalize` directly.
///
/// Both the CLI and the MCP server use this helper to produce consistent
/// normalized keys for path-based deduplication in their lint pipelines.
pub fn try_canonicalize(path: &Path) -> PathBuf {
    beamtalk_core::paths::canonicalize(path).unwrap_or_else(|_| path.to_path_buf())
}

/// Walk ancestors from `start` to find the package root — the first ancestor
/// directory containing a `beamtalk.toml` manifest, in the repository `start`
/// is in ([`nearest_package_root`]).
///
/// `start` is canonicalized before the ancestor walk so that single-component
/// relative paths (e.g. `test/` invoked from the package root) still reach the
/// real package root instead of running out of parents.
///
/// Returns `None` if no `beamtalk.toml` is found.
#[must_use]
pub fn find_package_root(start: &Path) -> Option<PathBuf> {
    let canonical = try_canonicalize(start);
    let start_dir = if canonical.is_file() {
        canonical.parent()?
    } else {
        canonical.as_path()
    };
    nearest_package_root(start_dir).map(Path::to_path_buf)
}

/// The walk of [`find_package_root`], on `dir` as it is spelled: `dir` or its
/// nearest ancestor with a `beamtalk.toml`.
///
/// It ends at a directory that is a repository of its own
/// ([`is_repository_root`]): a `beamtalk.toml` above a clone belongs to another
/// project (BT-7258). A manifest in the repository's root is still found.
///
/// The runtime has the same walk (`beamtalk_source_path:find_package_root/1`);
/// both are pinned to
/// `runtime/apps/beamtalk_runtime/test/fixtures/package_root_conformance.json`.
#[must_use]
pub fn nearest_package_root(dir: &Path) -> Option<&Path> {
    let mut dir = dir;
    loop {
        // Guard against empty paths produced when walking up from a
        // single-component relative path — `"".join("beamtalk.toml")` would
        // otherwise resolve relative to the CWD and report a spurious hit.
        if dir.as_os_str().is_empty() {
            return None;
        }
        if dir.join("beamtalk.toml").exists() {
            return Some(dir);
        }
        if is_repository_root(dir) {
            return None;
        }
        dir = dir.parent()?;
    }
}

/// Whether `dir` is the root of a git repository of its own: a clone (`.git` is
/// a directory) or a worktree (`.git` is a file that names its git directory).
///
/// A submodule's root is not one. Its files are part of the repository that
/// holds it, and a package builds the sources in a submodule below its `src/`
/// as its own. Git keeps a submodule's git directory below the `modules/` of
/// the outer repository's, and a worktree's directly in a `worktrees/`.
#[must_use]
pub fn is_repository_root(dir: &Path) -> bool {
    let dot_git = dir.join(".git");
    if !dot_git.is_file() {
        return dot_git.exists();
    }
    // A `.git` file that can't be read or understood still marks a repository.
    let Ok(content) = std::fs::read(&dot_git) else {
        return true;
    };
    let content = String::from_utf8_lossy(&content);
    let Some(git_dir) = content.trim().strip_prefix("gitdir:") else {
        return true;
    };
    let mut outer = git_dir.trim().split(['/', '\\']).rev().skip(1).peekable();
    let is_worktree = outer.peek() == Some(&"worktrees");
    is_worktree || !outer.any(|segment| segment == "modules")
}

/// The path a compiled module embeds as its source location (the
/// `beamtalk_source` attribute and the BEAM `Line` chunk file name), so that
/// the same project built in two directories gives byte-identical `.beam`
/// files and no build-machine path leaks into shipped modules (BT-4940).
///
/// * Inside a package: the path relative to the package root (the directory
///   holding `beamtalk.toml`), always with `/` separators. A dependency is
///   compiled from its own package root, so its path is relative to *that*
///   package, not to the consuming project.
/// * Outside any package (a single file, stdlib, REPL input): the file name
///   alone. Never an absolute path.
///
/// The Windows verbatim prefix (`\\?\`, BT-4914) only ever appears in the
/// absolute form; it is stripped here with the package root, so it cannot
/// reach the embedded string.
#[must_use]
pub fn embedded_source_path(source: &Path) -> String {
    embedded_source_path_in_package(source).unwrap_or_else(|| {
        let canonical = try_canonicalize(source);
        canonical.file_name().map_or_else(
            || join_slash(&canonical),
            |n| n.to_string_lossy().into_owned(),
        )
    })
}

/// [`embedded_source_path`] for a file inside a package; `None` when no
/// package holds it ([`find_package_root`]). One canonicalize and one walk, for callers
/// that pick their own fallback (the compiler port keeps the absolute path).
#[must_use]
pub fn embedded_source_path_in_package(source: &Path) -> Option<String> {
    let canonical = try_canonicalize(source);
    let root = find_package_root(&canonical)?;
    canonical.strip_prefix(&root).ok().map(join_slash)
}

fn join_slash(path: &Path) -> String {
    path.components()
        .map(|c| c.as_os_str().to_string_lossy())
        .collect::<Vec<_>>()
        .join("/")
}

/// The package name declared by the `beamtalk.toml` directly inside `root`.
///
/// The one reader of a manifest's `[package] name` for callers that do not
/// need a fully validated manifest (the compiler port, the LSP, `load-project`
/// clients). Returns `None` for a missing/unreadable manifest, invalid TOML,
/// or a missing/non-string `name` — "no known package name for this root",
/// never a hard error. Parsing is
/// [`beamtalk_core::compilation::parse_package_name_from_manifest_toml`].
#[must_use]
pub fn read_package_name(root: &Path) -> Option<String> {
    let content = std::fs::read_to_string(root.join("beamtalk.toml")).ok()?;
    beamtalk_core::compilation::parse_package_name_from_manifest_toml(&content)
}

/// Returns `true` if `file` lives under `root`'s `stubs/` directory (ADR
/// 0075) — `declare native:` is only legal there, see
/// `beamtalk_core::semantic_analysis::validators::check_native_declaration_location`'s
/// doc.
///
/// Both `root` and `file` are canonicalized before the containment check
/// (mirroring [`resolve_extraction_files`]'s own `try_canonicalize` use for
/// its `target_set`), so a caller may pass either a relative or an
/// already-canonical path for `file` and still get a correct answer — in
/// particular `root` need not have been canonicalized by the caller first,
/// even though [`find_package_root`] already returns a canonical path.
///
/// Shared by the `beamtalk lint`/MCP `lint` pipeline (`beamtalk_package::lint_pipeline`, which derives
/// `root` from [`find_package_root`] once per call, since it has no
/// long-lived workspace-root registry) so it doesn't reimplement this
/// root-containment check independently of
/// `beamtalk_language_service::ProjectIndex::is_stub_file` (the LSP's
/// equivalent, built instead on a registry of workspace roots pushed in by
/// `beamtalk-lsp` — a genuinely different derivation strategy, not a literal
/// duplicate of this one, since the MCP server has no persistent workspace
/// state to register roots into).
#[must_use]
pub fn is_under_stubs_dir(root: &Path, file: &Path) -> bool {
    try_canonicalize(file).starts_with(try_canonicalize(root).join("stubs"))
}

/// Returns `true` if `file` lives under a `stdlib/src` directory anywhere in
/// its ancestry — the same convention `beamtalk build-stdlib` hardcodes via
/// its `STDLIB_SOURCE_DIR` constant to locate stdlib sources.
///
/// Unlike [`is_under_stubs_dir`], this takes no `root`: the stdlib source
/// tree has no `beamtalk.toml` (it isn't a real package), so
/// [`find_package_root`] never resolves a root for it and callers have
/// nothing else to anchor a containment check on. `file` is canonicalized
/// first so the check is correct regardless of the relative path a caller
/// passes in (e.g. running from inside `stdlib/src` itself).
///
/// `beamtalk lint` uses this to set `CompilerOptions::stdlib_mode` per file
/// — without it, every stdlib class that legitimately overrides a sealed
/// method (e.g. `Uuid class new:`, which raises a pointed error instead of
/// constructing) is reported as a "Cannot override sealed method" error
/// that `beamtalk build-stdlib` never emits.
#[must_use]
pub fn is_under_stdlib_src_dir(file: &Path) -> bool {
    let canonical = try_canonicalize(file);
    let components: Vec<&str> = canonical
        .components()
        .filter_map(|c| c.as_os_str().to_str())
        .collect();
    components.windows(2).any(|pair| pair == ["stdlib", "src"])
}

/// Returns `true` if `file` lives anywhere under a directory literally named
/// `stdlib` — the monorepo's whole stdlib tree (`src/`, `test/`,
/// `bootstrap-test/`, ...), not just [`is_under_stdlib_src_dir`]'s narrower
/// `stdlib/src` check.
///
/// Used to gate the same `extract_stdlib_type_specs()` FFI-typing fallback
/// for `stdlib/test/*.bt` that `beamtalk lint`/`build-stdlib` already apply
/// to `stdlib/src` — a file under `stdlib/test` has no sibling `beamtalk.toml`
/// either, so (like `is_under_stdlib_src_dir`'s doc explains) there is
/// nothing else to anchor a containment check on.
#[must_use]
pub fn is_under_stdlib_dir(file: &Path) -> bool {
    let canonical = try_canonicalize(file);
    canonical
        .components()
        .filter_map(|c| c.as_os_str().to_str())
        .any(|c| c == "stdlib")
}

/// Extracts the fetched-dependency package name from `file`'s path.
///
/// Returns `Some(name)` when `file` lives anywhere under a `_build/deps/<name>/`
/// directory — the conventional layout the build system writes for fetched
/// dependencies. Returns `None` for a file with no such path segment (a
/// same-project or stdlib file).
///
/// Path components are matched structurally (not as raw strings) so the check
/// is correct on Windows too, where [`Path::components`] yields `\`-separated
/// components rather than `/`-separated ones.
///
/// This is the authoritative encoding of the `_build/deps` path convention;
/// `dependency_src_dirs` in `beamtalk-lsp` enumerates the same layout from
/// the filesystem side.
#[must_use]
pub fn dep_name_for_path(path: &Path) -> Option<String> {
    let components: Vec<&str> = path
        .components()
        .filter_map(|c| c.as_os_str().to_str())
        .collect();
    components
        .windows(2)
        .position(|w| w == [BUILD_DIR_NAME, DEPS_DIR_NAME])
        .and_then(|i| components.get(i + 2))
        .map(|name| (*name).to_owned())
}

/// Collect all `.bt` files from a package's conventional source directories
/// (`src/` and `test/`) for cross-file class resolution.
///
/// Duplicates are removed by canonical path, so a file reached via both
/// directories (or via an explicit target and a walked directory) appears only
/// once.
///
/// Walk failures on individual directories are returned via `walk_errors` so
/// the caller can surface them through whatever logging stack it uses. The
/// remaining directory is still scanned — one missing subdir should not
/// silently drop the other.
#[must_use]
pub fn collect_package_source_files(package_root: &Path) -> Vec<PathBuf> {
    collect_package_source_files_with_errors(package_root).0
}

/// Same as [`collect_package_source_files`] but also returns any per-directory
/// walk errors encountered. Callers that want to log walk failures use this
/// variant; callers that prefer silent best-effort behaviour use the plain
/// `collect_package_source_files`.
#[must_use]
pub fn collect_package_source_files_with_errors(
    package_root: &Path,
) -> (Vec<PathBuf>, Vec<(PathBuf, miette::Report)>) {
    let mut seen: HashSet<PathBuf> = HashSet::new();
    let mut out: Vec<PathBuf> = Vec::new();
    let mut errors: Vec<(PathBuf, miette::Report)> = Vec::new();

    for subdir in ["src", "test"] {
        let dir = package_root.join(subdir);
        if dir.is_dir() {
            match FileWalker::source_files().walk_pathbuf(&dir) {
                Ok(files) => {
                    for f in files {
                        let key = try_canonicalize(&f);
                        if seen.insert(key) {
                            out.push(f);
                        }
                    }
                }
                Err(e) => {
                    errors.push((dir, e));
                }
            }
        }
    }

    (out, errors)
}

/// Determine the full set of files to parse for cross-file class extraction,
/// and build a canonical set of target files for matching.
///
/// When `source_path` lives inside a package (`beamtalk.toml` is reachable via
/// ancestor walk), extraction covers the whole package source set (`src/` +
/// `test/`) so cross-file class references resolve correctly even when the
/// lint target is a subset (e.g. `test/` or a single file). Target files that
/// live outside the conventional directories are always appended so they are
/// never dropped.
///
/// Returns `(extraction_files, target_set)` where `target_set` contains the
/// canonical paths of the original `source_files` for filtering parsed results
/// back down to the user-requested targets.
#[must_use]
pub fn resolve_extraction_files(
    source_path: &Path,
    source_files: &[PathBuf],
) -> (Vec<PathBuf>, HashSet<PathBuf>) {
    let (extraction_files, target_set, _) =
        resolve_extraction_files_with_errors(source_path, source_files);
    (extraction_files, target_set)
}

/// [`resolve_extraction_files`], also returning the package source
/// directories that could not be walked (see
/// [`collect_package_source_files_with_errors`]) — a non-empty list means
/// the extraction set may be missing files.
#[must_use]
#[allow(clippy::type_complexity)] // the two-tuple above plus its walk errors
pub fn resolve_extraction_files_with_errors(
    source_path: &Path,
    source_files: &[PathBuf],
) -> (
    Vec<PathBuf>,
    HashSet<PathBuf>,
    Vec<(PathBuf, miette::Report)>,
) {
    let package_root = find_package_root(source_path);

    let target_set: HashSet<PathBuf> = source_files.iter().map(|f| try_canonicalize(f)).collect();

    let mut walk_errors = Vec::new();
    let extraction_files = match &package_root {
        Some(root) => {
            let (mut pkg_files, errors) = collect_package_source_files_with_errors(root);
            walk_errors = errors;
            // Build a canonical set of already-included package files so the
            // dedup lookup is O(1) per target rather than O(n) linear.
            let mut pkg_canonical: HashSet<PathBuf> =
                pkg_files.iter().map(|p| try_canonicalize(p)).collect();
            // Ensure explicitly-targeted files are always included even when
            // they live outside the conventional src/ and test/ directories.
            for f in source_files {
                let key = try_canonicalize(f);
                if pkg_canonical.insert(key) {
                    pkg_files.push(f.clone());
                }
            }
            pkg_files
        }
        None => source_files.to_vec(),
    };

    (extraction_files, target_set, walk_errors)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    fn write_manifest(dir: &Path) {
        fs::write(
            dir.join("beamtalk.toml"),
            "[package]\nname = \"t\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
    }

    #[test]
    fn embedded_source_path_is_package_relative_with_forward_slashes() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("beamtalk.toml"), "[package]\nname=\"p\"\n").unwrap();
        std::fs::create_dir_all(dir.path().join("src/sub")).unwrap();
        let file = dir.path().join("src/sub/foo.bt");
        std::fs::write(&file, "").unwrap();
        assert_eq!(embedded_source_path(&file), "src/sub/foo.bt");
    }

    #[test]
    fn embedded_source_path_outside_a_package_is_the_file_name() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("loose.bt");
        std::fs::write(&file, "").unwrap();
        assert_eq!(embedded_source_path(&file), "loose.bt");
    }

    #[test]
    fn embedded_source_path_is_the_same_in_two_directories() {
        let make = || {
            let dir = tempfile::tempdir().unwrap();
            std::fs::write(dir.path().join("beamtalk.toml"), "[package]\nname=\"p\"\n").unwrap();
            std::fs::create_dir_all(dir.path().join("src")).unwrap();
            std::fs::write(dir.path().join("src/a.bt"), "").unwrap();
            dir
        };
        let (a, b) = (make(), make());
        assert_eq!(
            embedded_source_path(&a.path().join("src/a.bt")),
            embedded_source_path(&b.path().join("src/a.bt"))
        );
    }

    #[test]
    fn find_package_root_finds_manifest_from_subdir() {
        let tmp = TempDir::new().unwrap();
        let dir = tmp.path();
        let subdir = dir.join("src");
        fs::create_dir_all(&subdir).unwrap();
        write_manifest(dir);

        let found = find_package_root(&subdir);
        let expected = beamtalk_core::paths::canonicalize(dir).unwrap();
        assert_eq!(found.as_deref(), Some(expected.as_path()));
    }

    #[test]
    fn find_package_root_returns_none_without_manifest() {
        let tmp = TempDir::new().unwrap();
        let found = find_package_root(tmp.path());
        assert!(found.is_none(), "expected None, got {found:?}");
    }

    #[test]
    fn find_package_root_from_file() {
        let tmp = TempDir::new().unwrap();
        let dir = tmp.path();
        let src = dir.join("src");
        fs::create_dir_all(&src).unwrap();
        write_manifest(dir);
        let file = src.join("foo.bt");
        fs::write(&file, "Object subclass: Foo\n").unwrap();

        let found = find_package_root(&file);
        let expected = beamtalk_core::paths::canonicalize(dir).unwrap();
        assert_eq!(found.as_deref(), Some(expected.as_path()));
    }

    /// Where the walk ends, over the corpus the runtime's walk reads too
    /// (`beamtalk_source_path_tests:package_root_conformance_test/0`).
    #[test]
    fn find_package_root_matches_shared_corpus() {
        let corpus = Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_runtime/test/fixtures/package_root_conformance.json",
        );
        let raw = fs::read_to_string(corpus).expect("read corpus");
        let cases: Vec<serde_json::Value> = serde_json::from_str(&raw).expect("a JSON array");
        assert!(!cases.is_empty());
        for case in &cases {
            let tmp = TempDir::new().unwrap();
            let base = beamtalk_core::paths::canonicalize(tmp.path()).unwrap();
            for (path, content) in case["files"].as_object().expect("case.files") {
                let file = base.join(path);
                fs::create_dir_all(file.parent().unwrap()).unwrap();
                fs::write(file, content.as_str().expect("file content")).unwrap();
            }
            let start = base.join(case["start"].as_str().expect("case.start"));
            let expected = case["root"].as_str().map(|root| base.join(root));
            assert_eq!(find_package_root(&start), expected, "{}", case["name"]);
        }
    }

    /// Mirrors
    /// `beamtalk_language_service::project_index::tests::is_stub_file_true_for_file_under_a_root_stubs_dir`
    /// — the MCP server's single-root derivation should agree with the LSP's
    /// multi-root registry check on the same fixture shape.
    #[test]
    fn is_under_stubs_dir_true_for_file_under_root_stubs_dir() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let stubs_dir = root.join("stubs");
        fs::create_dir_all(&stubs_dir).unwrap();
        let stub_file = stubs_dir.join("lists.bt");
        fs::write(&stub_file, "declare native: lists\n").unwrap();

        assert!(is_under_stubs_dir(root, &stub_file));
    }

    #[test]
    fn is_under_stubs_dir_false_for_file_under_src() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path();
        let src_dir = root.join("src");
        fs::create_dir_all(&src_dir).unwrap();
        let src_file = src_dir.join("foo.bt");
        fs::write(&src_file, "Object subclass: Foo\n").unwrap();

        assert!(!is_under_stubs_dir(root, &src_file));
    }

    /// A file that merely has "stubs" somewhere in its path, but outside the
    /// given root's own `stubs/` directory, must not be misidentified —
    /// mirrors `is_stub_file_false_for_unrooted_file`'s same guard against a
    /// path-substring false positive.
    #[test]
    fn is_under_stubs_dir_false_for_unrelated_root() {
        let tmp = TempDir::new().unwrap();
        let root = tmp.path().join("a");
        fs::create_dir_all(&root).unwrap();
        let other_stubs_file = tmp.path().join("elsewhere").join("stubs").join("lists.bt");
        fs::create_dir_all(other_stubs_file.parent().unwrap()).unwrap();
        fs::write(&other_stubs_file, "declare native: lists\n").unwrap();

        assert!(!is_under_stubs_dir(&root, &other_stubs_file));
    }

    #[test]
    fn is_under_stdlib_src_dir_true_for_file_under_stdlib_src() {
        let tmp = TempDir::new().unwrap();
        let stdlib_src = tmp.path().join("stdlib").join("src");
        fs::create_dir_all(&stdlib_src).unwrap();
        let file = stdlib_src.join("uuid.bt");
        fs::write(&file, "Value subclass: Uuid\n").unwrap();

        assert!(is_under_stdlib_src_dir(&file));
    }

    #[test]
    fn is_under_stdlib_src_dir_false_for_stdlib_test() {
        let tmp = TempDir::new().unwrap();
        let stdlib_test = tmp.path().join("stdlib").join("test");
        fs::create_dir_all(&stdlib_test).unwrap();
        let file = stdlib_test.join("uuid_test.bt");
        fs::write(&file, "TestCase subclass: UuidTest\n").unwrap();

        assert!(!is_under_stdlib_src_dir(&file));
    }

    #[test]
    fn is_under_stdlib_src_dir_false_for_unrelated_project() {
        let tmp = TempDir::new().unwrap();
        let src = tmp.path().join("src");
        fs::create_dir_all(&src).unwrap();
        let file = src.join("foo.bt");
        fs::write(&file, "Object subclass: Foo\n").unwrap();

        assert!(!is_under_stdlib_src_dir(&file));
    }

    #[test]
    fn is_under_stdlib_dir_true_for_stdlib_test_file() {
        let tmp = TempDir::new().unwrap();
        let stdlib_test = tmp.path().join("stdlib").join("test");
        fs::create_dir_all(&stdlib_test).unwrap();
        let file = stdlib_test.join("uuid_test.bt");
        fs::write(&file, "TestCase subclass: UuidTest\n").unwrap();

        assert!(is_under_stdlib_dir(&file));
    }

    #[test]
    fn is_under_stdlib_dir_true_for_stdlib_src_file() {
        let tmp = TempDir::new().unwrap();
        let stdlib_src = tmp.path().join("stdlib").join("src");
        fs::create_dir_all(&stdlib_src).unwrap();
        let file = stdlib_src.join("uuid.bt");
        fs::write(&file, "Value subclass: Uuid\n").unwrap();

        assert!(is_under_stdlib_dir(&file));
    }

    #[test]
    fn is_under_stdlib_dir_false_for_unrelated_project() {
        let tmp = TempDir::new().unwrap();
        let test_dir = tmp.path().join("test");
        fs::create_dir_all(&test_dir).unwrap();
        let file = test_dir.join("foo_test.bt");
        fs::write(&file, "TestCase subclass: FooTest\n").unwrap();

        assert!(!is_under_stdlib_dir(&file));
    }

    #[test]
    fn collect_package_source_files_covers_src_and_test() {
        let tmp = TempDir::new().unwrap();
        let dir = tmp.path();
        let src = dir.join("src");
        let test = dir.join("test");
        fs::create_dir_all(&src).unwrap();
        fs::create_dir_all(&test).unwrap();
        fs::write(src.join("a.bt"), "Object subclass: A\n").unwrap();
        fs::write(test.join("b.bt"), "Object subclass: B\n").unwrap();

        let files = collect_package_source_files(dir);
        assert_eq!(files.len(), 2, "expected 2 files, got {files:?}");
    }

    #[test]
    fn resolve_extraction_files_adds_target_outside_conventional_dirs() {
        let tmp = TempDir::new().unwrap();
        let dir = tmp.path();
        let src = dir.join("src");
        fs::create_dir_all(&src).unwrap();
        write_manifest(dir);
        fs::write(src.join("a.bt"), "Object subclass: A\n").unwrap();

        // A target outside src/ and test/ must be appended to extraction files.
        let outside = dir.join("root_only.bt");
        fs::write(&outside, "Object subclass: RootOnly\n").unwrap();

        let (extraction, target_set) =
            resolve_extraction_files(&outside, std::slice::from_ref(&outside));
        assert!(
            extraction
                .iter()
                .any(|f| beamtalk_core::paths::canonicalize(f).unwrap()
                    == beamtalk_core::paths::canonicalize(&outside).unwrap()),
            "target file must appear in extraction set, got {extraction:?}"
        );
        assert!(
            extraction
                .iter()
                .any(|f| f.file_name().is_some_and(|n| n == "a.bt")),
            "sibling src/a.bt must appear in extraction set, got {extraction:?}"
        );
        assert_eq!(target_set.len(), 1);
    }

    #[test]
    fn resolve_extraction_files_without_manifest_returns_source_files() {
        let tmp = TempDir::new().unwrap();
        let file = tmp.path().join("loose.bt");
        fs::write(&file, "Object subclass: Loose\n").unwrap();

        let (extraction, target_set) = resolve_extraction_files(&file, std::slice::from_ref(&file));
        assert_eq!(extraction.len(), 1);
        assert_eq!(target_set.len(), 1);
    }

    #[test]
    fn dep_name_for_path_returns_name_for_dep_src_file() {
        let path = Path::new("_build/deps/http/src/Types.bt");
        assert_eq!(dep_name_for_path(path), Some("http".to_owned()));
    }

    #[test]
    fn dep_name_for_path_returns_none_for_project_src_file() {
        let path = Path::new("src/Foo.bt");
        assert_eq!(dep_name_for_path(path), None);
    }

    #[test]
    fn dep_name_for_path_returns_none_for_stdlib_file() {
        let path = Path::new("stdlib/src/Integer.bt");
        assert_eq!(dep_name_for_path(path), None);
    }

    #[test]
    fn dep_name_for_path_returns_name_for_nested_dep_file() {
        let path = Path::new("/abs/project/_build/deps/my_lib/src/sub/Module.bt");
        assert_eq!(dep_name_for_path(path), Some("my_lib".to_owned()));
    }
}
