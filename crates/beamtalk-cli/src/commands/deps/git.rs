// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Git dependency resolution (ADR 0070 Phase 1).
//!
//! **DDD Context:** Build System
//!
//! Clones git repositories to `_build/deps/{name}/` and checks out the
//! requested reference (tag, branch, or rev). Resolves each checkout to an
//! exact commit SHA for lockfile pinning.

use beamtalk_core::compilation::GitReference;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::process::Command;
use tracing::{debug, info};

use super::lockfile::LockEntry;

// The URL screen lives in `beamtalk-package` so the manifest parser applies the
// same rules (BT-5068); re-exported so existing `git::validate_git_url` call
// sites are unchanged.
pub use beamtalk_package::manifest::{
    check_git_transport, insecure_git_allowed, redact_url_credentials, validate_git_reference,
    validate_git_url,
};

/// Refuse a plaintext git URL (`http://`, `git://`) unless
/// `BEAMTALK_ALLOW_INSECURE_GIT=1` is set, on first resolve and locked builds
/// alike (BT-5107, BT-5135).
fn check_url_transport(name: &str, url: &str, allow: bool) -> Result<()> {
    check_git_transport(&format!("Dependency '{name}'"), url, allow)
}

/// Result of resolving a single git dependency.
#[derive(Debug, Clone)]
pub struct ResolvedGitDep {
    /// The dependency name.
    pub name: String,
    /// The git repository URL.
    pub url: String,
    /// The requested reference (tag/branch/rev).
    pub reference: GitReference,
    /// The exact commit SHA that the reference resolved to.
    pub resolved_sha: String,
    /// The path where the dependency was cloned.
    pub checkout_path: Utf8PathBuf,
}

/// Clone a git dependency into `_build/deps/{name}/` and check out the requested reference.
///
/// If a lockfile entry is provided and its SHA matches the current clone, the clone is
/// skipped. Otherwise, a fresh clone is performed.
///
/// When `lock_entry` is provided and its `(url, reference)` matches this request,
/// the lock is enforced against the freshly resolved SHA as well as the skip-clone
/// checkout — a fresh clone whose reference resolves to a different commit than the
/// lock records (a moved tag, or a branch that has advanced) fails rather than
/// silently adopting the new commit and rewriting `beamtalk.lock`. This applies
/// uniformly to tags, branches, and revs. Callers that intend to move the pin
/// (`deps add`, `deps update`) pass `lock_entry: None` and are unaffected.
///
/// Returns the resolved dependency with the exact commit SHA.
///
/// # Errors
///
/// Returns an error if:
/// - The git URL is unreachable or invalid
/// - The requested tag/branch/rev does not exist
/// - Git commands fail
/// - A matching lock entry's SHA differs from the freshly resolved SHA
/// - The URL is plaintext (`http://`, `git://`) and
///   `BEAMTALK_ALLOW_INSECURE_GIT=1` is not set
pub fn resolve_git_dep(
    name: &str,
    url: &str,
    reference: &GitReference,
    project_root: &Utf8Path,
    lock_entry: Option<&LockEntry>,
) -> Result<ResolvedGitDep> {
    let deps_dir = beamtalk_core::build_layout::BuildLayout::new(project_root).deps_dir();
    let checkout_path = deps_dir.join(name);

    // Screen the URL and the reference before touching the disk: both can come
    // from a registry index (third-party data), and a refusal must leave no
    // checkout behind (BT-5405, BT-5425).
    validate_git_url(name, url)?;
    validate_git_reference(name, reference)?;
    check_url_transport(name, url, insecure_git_allowed())?;

    // Check if we can skip re-clone based on lockfile.
    //
    // A lock entry pins a SHA for one specific (url, reference) request, so it
    // only licenses skipping the clone while the manifest still asks for that
    // same request. Once `beamtalk.toml` names a different tag/branch/rev — or
    // a different repository — the pin no longer describes what was asked for,
    // and reusing it would silently keep building the previously locked commit.
    // (A *matching* reference still reuses the pinned SHA: that is what makes
    // a locked branch dependency reproducible until `deps update`.)
    if let Some(entry) = lock_entry.filter(|e| e.url == url && e.reference == *reference)
        && checkout_path.exists()
        && verify_checkout(name, &checkout_path, &entry.resolved_sha)
    {
        info!(name, sha = %entry.resolved_sha, "Git dependency up-to-date, skipping clone");
        return Ok(ResolvedGitDep {
            name: name.to_string(),
            url: url.to_string(),
            reference: reference.clone(),
            resolved_sha: entry.resolved_sha.clone(),
            checkout_path,
        });
    }

    // Ensure the deps directory exists
    std::fs::create_dir_all(&deps_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create deps directory '{deps_dir}'"))?;

    // Remove any existing checkout for a clean clone
    if checkout_path.exists() {
        debug!(name, "Removing stale checkout for re-clone");
        std::fs::remove_dir_all(&checkout_path)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove existing checkout at '{checkout_path}'"))?;
    }

    // Clone the repository
    info!(name, url = %redact_url_credentials(url), "Cloning git dependency");
    clone_repo(name, url, &checkout_path)?;

    // Check out the requested reference
    checkout_ref(name, reference, &checkout_path)?;

    // A fetched package is third-party code: a symlink it commits must not
    // reach outside its checkout, or building it would compile (or read) a
    // directory elsewhere on the user's machine (BT-5402).
    if let Some(link) =
        beamtalk_project::dependency_graph::escaping_symlink_in_checkout(&checkout_path)
    {
        if let Err(err) = std::fs::remove_dir_all(&checkout_path) {
            debug!(name, error = %err, "Could not remove refused checkout");
        }
        miette::bail!(
            "Dependency '{name}' contains a symbolic link '{link}' that points outside \
             its own checkout.\n\n  \
             A package fetched from git or a registry may only link within itself; \
             building it would read a directory elsewhere on this machine, so it was \
             refused. Report this to the package's maintainer."
        );
    }

    // Resolve to exact commit SHA
    let resolved_sha = resolve_head_sha(name, &checkout_path)?;

    // Enforce the lock on a fresh clone too, not just when reusing an existing
    // checkout (the `verify_checkout` branch above). Git references are
    // mutable — a tag can be repointed at will, and a branch moves by
    // definition — so the lockfile is the only thing that pins reproducibility
    // once a checkout is gone. Every fresh CI runner and every `beamtalk
    // clean` takes this path with no warm checkout to compare against, so
    // without this check a moved tag would silently resolve to the new
    // commit and `resolve_dependency_graph` would rewrite `beamtalk.lock` to
    // match it — no error, no warning, just a lockfile diff nobody reviews.
    //
    // This applies uniformly to tags, branches, and revs: a branch dependency
    // is reproducible up to the next `beamtalk deps update`, exactly like a
    // tag dependency, rather than silently following the branch tip. Callers
    // that want to intentionally advance the pin (`deps add`, `deps update`)
    // already pass `lock_entry: None`, so this check never fires for them.
    if let Some(entry) = lock_entry.filter(|e| e.url == url && e.reference == *reference)
        && entry.resolved_sha != resolved_sha
    {
        let ref_desc = describe_reference(reference);
        miette::bail!(
            "Dependency '{name}' has moved since it was locked.\n\n  \
                 {ref_desc} now resolves to a different commit than the one \
                 recorded in beamtalk.lock:\n\n    \
                 locked:   {locked_sha}\n    \
                 resolved: {resolved_sha}\n\n\
                 This can happen when a git tag is moved (or, for a branch \
                 dependency, when the branch simply advances) after it was \
                 locked. Beamtalk enforces the lock rather than silently \
                 rebuilding against a different commit.\n\n\
                 If this is expected, run `beamtalk deps update {name}` to \
                 accept the new commit and update the lock.",
            locked_sha = entry.resolved_sha,
        );
    }

    info!(name, sha = %resolved_sha, "Resolved git dependency");

    Ok(ResolvedGitDep {
        name: name.to_string(),
        url: url.to_string(),
        reference: reference.clone(),
        resolved_sha,
        checkout_path,
    })
}

/// Clone a git repository to the given path.
///
/// The URL is passed after `--` and screened by [`validate_git_url`] so it can
/// never be read as a git option, and the `ext::` transport — which executes an
/// arbitrary shell command — is disabled for the duration of the clone. Both
/// matter because a registry dependency's URL comes from the registry index
/// rather than from the user's own `beamtalk.toml`.
fn clone_repo(name: &str, url: &str, target: &Utf8Path) -> Result<()> {
    validate_git_url(name, url)?;

    let Some(mut cmd) = clone_command(url, target) else {
        miette::bail!("Invalid checkout path '{target}' for dependency '{name}'");
    };
    let output = cmd
        .output()
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to execute 'git clone' for dependency '{name}'"))?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        miette::bail!(
            "Failed to clone git dependency '{name}' from '{url}'\n\n\
             git clone failed:\n{stderr}\n\n\
             Check that the URL is correct and accessible."
        );
    }

    Ok(())
}

/// Build the `git clone` command for [`clone_repo`], or `None` if `target`
/// has no final path component to clone into.
///
/// The command runs with an explicit `current_dir` (`target`'s parent, which
/// the caller has already created) instead of inheriting the process cwd. The
/// cwd is process-global and a child captures it at spawn time: if another
/// thread has temporarily moved the cwd into a directory that it then deletes
/// (as the `#[serial(cwd)]` unit tests do — `serial` only orders them among
/// themselves, not against this code), the child starts in a vanished
/// directory and git fails with "Unable to read current working directory"
/// (BT-4016). The destination is passed relative to that `current_dir`, so it
/// lands in the same place whether `target` is absolute or relative.
fn clone_command(url: &str, target: &Utf8Path) -> Option<Command> {
    let dest = target.file_name()?;
    // An empty parent means `target` is a bare relative name, which can only
    // be relative to the process cwd.
    let parent = target
        .parent()
        .filter(|p| !p.as_str().is_empty())
        .unwrap_or(Utf8Path::new("."));

    let mut cmd = Command::new("git");
    cmd.args([
        "-c",
        "protocol.ext.allow=never",
        "clone",
        "--quiet",
        "--",
        url,
        dest,
    ])
    .current_dir(parent);
    Some(cmd)
}

/// Describe a git reference for use in an error message, e.g. `tag 'v1.0.0'`.
fn describe_reference(reference: &GitReference) -> String {
    let (kind, value) = reference.kind_and_value();
    format!("{kind} '{value}'")
}

/// Check out the requested reference (tag, branch, or rev).
fn checkout_ref(name: &str, reference: &GitReference, repo_path: &Utf8Path) -> Result<()> {
    let (ref_type, ref_value) = reference.kind_and_value();

    debug!(name, ref_type, ref_value, "Checking out git reference");

    // `git checkout` has no end-of-options marker that works with `--detach`
    // (`--` marks pathspecs, not a commit-ish), so option-looking references
    // are refused outright — tags and branches as well as revs, whatever
    // prefix is added below (BT-5405).
    validate_git_reference(name, reference)?;

    let checkout_target = match reference {
        // For tags, use the full refs/tags/ path to avoid ambiguity
        GitReference::Tag(tag) => format!("refs/tags/{tag}"),
        GitReference::Branch(branch) => format!("origin/{branch}"),
        GitReference::Rev(rev) => rev.clone(),
    };

    let output = Command::new("git")
        .args(["checkout", "--quiet", "--detach", &checkout_target])
        .current_dir(repo_path)
        .output()
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to execute 'git checkout' for dependency '{name}'"))?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        miette::bail!(
            "Failed to check out {ref_type} '{ref_value}' for dependency '{name}'\n\n\
             git checkout failed:\n{stderr}\n\n\
             Check that the {ref_type} exists in the repository."
        );
    }

    Ok(())
}

/// Resolve the current HEAD to an exact commit SHA.
fn resolve_head_sha(name: &str, repo_path: &Utf8Path) -> Result<String> {
    let output = Command::new("git")
        .args(["rev-parse", "HEAD"])
        .current_dir(repo_path)
        .output()
        .into_diagnostic()
        .wrap_err_with(|| {
            format!("Failed to execute 'git rev-parse HEAD' for dependency '{name}'")
        })?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        miette::bail!(
            "Failed to resolve commit SHA for dependency '{name}'\n\n\
             git rev-parse failed:\n{stderr}"
        );
    }

    let sha = String::from_utf8_lossy(&output.stdout).trim().to_string();
    if sha.is_empty() {
        miette::bail!("git rev-parse HEAD returned empty SHA for dependency '{name}'");
    }

    Ok(sha)
}

/// Verify that an existing checkout matches the expected SHA.
///
/// Returns `true` if the checkout's HEAD matches the expected SHA.
/// Returns `false` if the SHA cannot be resolved (stale/corrupt checkout).
pub(super) fn verify_checkout(name: &str, repo_path: &Utf8Path, expected_sha: &str) -> bool {
    if let Ok(sha) = resolve_head_sha(name, repo_path) {
        sha == expected_sha
    } else {
        debug!(
            name,
            "Could not resolve HEAD in existing checkout, will re-clone"
        );
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::util::to_forward_slash;
    use tempfile::TempDir;

    /// BT-5107/BT-5135: plaintext fails on first resolve and locked builds
    /// unless opted in; secure URLs are unaffected.
    #[test]
    fn plaintext_url_is_refused_without_opt_in() {
        for url in ["http://example.test/r.git", "git://example.test/r.git"] {
            let err = check_url_transport("dep", url, false).unwrap_err();
            assert!(
                err.to_string()
                    .contains(beamtalk_package::manifest::ALLOW_INSECURE_GIT_ENV),
                "{err}"
            );
            check_url_transport("dep", url, true).unwrap();
        }
        for url in ["https://example.test/r.git", "ssh://git@example.test/r.git"] {
            check_url_transport("dep", url, false).unwrap();
        }
    }

    /// Regression (BT-4016): `git clone` must not inherit the process cwd,
    /// which a concurrently running `#[serial(cwd)]` test may have pointed at
    /// a tempdir it is about to delete.
    #[test]
    fn test_clone_command_pins_cwd_to_target_parent() {
        let cmd =
            clone_command("file:///repo", Utf8Path::new("/project/_build/deps/my_dep")).unwrap();
        assert_eq!(
            cmd.get_current_dir(),
            Some(std::path::Path::new("/project/_build/deps"))
        );
        let args: Vec<_> = cmd.get_args().collect();
        assert_eq!(args.last().unwrap(), &"my_dep");
    }

    #[test]
    fn test_clone_command_bare_relative_target_clones_into_cwd() {
        let cmd = clone_command("file:///repo", Utf8Path::new("my_dep")).unwrap();
        assert_eq!(cmd.get_current_dir(), Some(std::path::Path::new(".")));
        assert!(clone_command("file:///repo", Utf8Path::new("/")).is_none());
    }

    /// Create a bare git repo with a single commit, a tag, and a branch.
    /// Returns (`repo_dir_tempdir`, `repo_url`, `commit_sha`).
    fn create_test_repo() -> (TempDir, String, String) {
        let repo_dir = TempDir::new().unwrap();
        let repo_path = repo_dir.path();

        // Init a bare-ish repo (we'll use it as a local remote)
        run_git(repo_path, &["init"]);
        run_git(repo_path, &["config", "user.email", "test@test.com"]);
        run_git(repo_path, &["config", "user.name", "Test"]);
        run_git(repo_path, &["config", "commit.gpgsign", "false"]);

        // Create a beamtalk.toml so it looks like a valid package
        std::fs::write(
            repo_path.join("beamtalk.toml"),
            "[package]\nname = \"test_dep\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        run_git(repo_path, &["add", "."]);
        run_git(repo_path, &["commit", "-m", "initial"]);

        // Create a lightweight tag
        run_git(repo_path, &["tag", "-m", "v1.0.0", "v1.0.0"]);

        // Create a branch
        run_git(repo_path, &["branch", "develop"]);

        // Get the commit SHA
        let sha = get_git_sha(repo_path);

        // file:// URLs need forward slashes. On Windows, paths don't start with
        // `/`, so we prepend one to get `file:///C:/...`. On Unix, `display()`
        // already starts with `/`, giving `file:///tmp/...`.
        let mut path_str = to_forward_slash(&repo_path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        let url = format!("file://{path_str}");
        (repo_dir, url, sha)
    }

    fn run_git(dir: &std::path::Path, args: &[&str]) {
        let output = Command::new("git")
            .args(args)
            .current_dir(dir)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "git {:?} failed: {}",
            args,
            String::from_utf8_lossy(&output.stderr)
        );
    }

    fn get_git_sha(dir: &std::path::Path) -> String {
        let output = Command::new("git")
            .args(["rev-parse", "HEAD"])
            .current_dir(dir)
            .output()
            .unwrap();
        String::from_utf8_lossy(&output.stdout).trim().to_string()
    }

    #[test]
    fn test_resolve_git_dep_with_tag() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        assert_eq!(result.name, "test_dep");
        assert_eq!(result.resolved_sha, expected_sha);
        assert!(result.checkout_path.exists());
        // Verify beamtalk.toml exists in the checkout
        assert!(result.checkout_path.join("beamtalk.toml").exists());
    }

    #[test]
    fn test_resolve_git_dep_with_branch() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Branch("develop".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        assert_eq!(result.resolved_sha, expected_sha);
    }

    #[test]
    fn test_resolve_git_dep_with_rev() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Rev(expected_sha.clone()),
            &project_root,
            None,
        )
        .unwrap();

        assert_eq!(result.resolved_sha, expected_sha);
    }

    #[test]
    fn test_rev_starting_with_dash_is_rejected() {
        let (_repo, url, _sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let err = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Rev("--exec=touch owned".to_string()),
            &project_root,
            None,
        )
        .unwrap_err()
        .to_string();

        assert!(
            err.contains("must not start with '-'"),
            "unexpected error: {err}"
        );
    }

    /// BT-5405: a tag or branch starting with '-' (from `deps add --tag/--branch`
    /// or a registry index entry) is refused with the same message as a rev,
    /// before git runs and without leaving a checkout behind.
    #[test]
    fn test_tag_or_branch_starting_with_dash_is_rejected_before_clone() {
        let (_repo, url, _sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        for reference in [
            GitReference::Tag("--upload-pack=touch owned".to_string()),
            GitReference::Branch("--upload-pack=touch owned".to_string()),
        ] {
            let err = resolve_git_dep("test_dep", &url, &reference, &project_root, None)
                .unwrap_err()
                .to_string();
            assert!(
                err.contains("must not start with '-'"),
                "{reference:?}: unexpected error: {err}"
            );
            assert!(
                !beamtalk_core::build_layout::BuildLayout::new(&project_root)
                    .deps_dir()
                    .join("test_dep")
                    .exists(),
                "{reference:?}: a refused reference left a checkout behind"
            );
        }
    }

    /// BT-5402: a fetched package that commits a symlink pointing outside its
    /// checkout (here `src` to a directory elsewhere) is refused and removed.
    #[cfg(unix)]
    #[test]
    fn test_symlink_out_of_the_checkout_is_rejected() {
        let (repo, url, _sha) = create_test_repo();
        let outside = TempDir::new().unwrap();
        std::os::unix::fs::symlink(outside.path(), repo.path().join("src")).unwrap();
        run_git(repo.path(), &["add", "."]);
        run_git(repo.path(), &["commit", "-m", "link"]);
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let head = get_git_sha(repo.path());

        let err = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Rev(head),
            &project_root,
            None,
        )
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("symbolic link 'src'"),
            "unexpected error: {err}"
        );
        assert!(
            !beamtalk_core::build_layout::BuildLayout::new(&project_root)
                .dep_checkout_dir("test_dep")
                .exists()
        );
    }

    /// BT-5425: an option-looking ssh host is refused by beamtalk, not by git.
    #[test]
    fn test_option_like_ssh_host_is_rejected_before_git() {
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();
        let err = resolve_git_dep(
            "sshpkg",
            "ssh://-oProxyCommand=touch${IFS}owned/x",
            &GitReference::Tag("v0.1.0".to_string()),
            &project_root,
            None,
        )
        .unwrap_err()
        .to_string();
        assert!(
            err.contains("would be read as a git option"),
            "unexpected error: {err}"
        );
        assert!(!err.contains("strange hostname"), "git ran: {err}");
    }

    #[test]
    fn test_skip_reclone_when_lockfile_matches() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        // First clone
        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        // Write a marker file so we can verify the directory wasn't re-created
        let marker = result.checkout_path.join(".test_marker");
        std::fs::write(&marker, "present").unwrap();

        // Second resolve with matching lock entry should skip
        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: url.clone(),
            reference: GitReference::Tag("v1.0.0".to_string()),
            resolved_sha: expected_sha.clone(),
            registry_version: None,
        };

        let result2 = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap();

        assert_eq!(result2.resolved_sha, expected_sha);
        // Marker file should still be there (directory wasn't deleted)
        assert!(marker.exists(), "Should have skipped re-clone");
    }

    /// A checkout that doesn't match the lock forces a re-clone (the
    /// skip-clone `verify_checkout` guard), but the fresh clone is then held
    /// to the same lock as any other fresh clone: if the freshly
    /// resolved SHA still doesn't match a lock entry that names this exact
    /// `(url, reference)`, resolution fails instead of silently adopting
    /// whatever commit the reference resolves to now.
    #[test]
    fn test_reclone_then_lock_mismatch_fails() {
        let (_repo, url, _expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        // First clone
        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        // Write a marker file
        let marker = result.checkout_path.join(".test_marker");
        std::fs::write(&marker, "present").unwrap();

        // The lock names a SHA that matches neither the stale checkout nor
        // what the repository's tag actually resolves to (an impossible SHA,
        // standing in for "the tag moved after this was locked").
        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: url.clone(),
            reference: GitReference::Tag("v1.0.0".to_string()),
            resolved_sha: "deadbeefdeadbeefdeadbeefdeadbeefdeadbeef".to_string(),
            registry_version: None,
        };

        let err = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap_err()
        .to_string();

        // The stale checkout was still removed and re-cloned (the mismatch
        // is only caught after the fresh clone resolves its SHA).
        assert!(!marker.exists(), "Should have re-cloned before checking");
        assert!(err.contains("test_dep"), "unexpected error: {err}");
        assert!(err.contains("deadbeef"), "unexpected error: {err}");
        assert!(
            err.contains("beamtalk deps update"),
            "unexpected error: {err}"
        );
    }

    /// The primary regression this guards against: a fresh clone —
    /// no local checkout at all, the state of every CI runner and every
    /// `beamtalk clean` — must enforce the lock too, not just the skip-clone
    /// path. Simulates a moved tag by retagging a local `file://` repo onto a
    /// second commit while the lock still pins the first.
    #[test]
    fn test_fresh_clone_fails_when_tag_has_moved_since_locking() {
        let (repo, url, first_sha) = create_test_repo();

        // Move the tag onto a second commit, as if the upstream maintainer
        // repointed it after the dependency was locked.
        std::fs::write(repo.path().join("second.txt"), "content").unwrap();
        run_git(repo.path(), &["add", "."]);
        run_git(repo.path(), &["commit", "-m", "second commit"]);
        run_git(repo.path(), &["tag", "-d", "v1.0.0"]);
        run_git(repo.path(), &["tag", "-m", "v1.0.0 moved", "v1.0.0"]);
        let second_sha = get_git_sha(repo.path());
        assert_ne!(first_sha, second_sha);

        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        // No prior checkout exists under `_build/deps` — this is a fresh
        // resolve, exactly like a CI runner or post-`beamtalk clean` build.
        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: url.clone(),
            reference: GitReference::Tag("v1.0.0".to_string()),
            resolved_sha: first_sha.clone(),
            registry_version: None,
        };

        let err = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap_err()
        .to_string();

        assert!(err.contains("test_dep"), "unexpected error: {err}");
        assert!(err.contains(&first_sha), "unexpected error: {err}");
        assert!(err.contains(&second_sha), "unexpected error: {err}");
        assert!(
            err.contains("beamtalk deps update"),
            "unexpected error: {err}"
        );
    }

    /// The same enforcement applies to branch dependencies: a locked branch
    /// dependency is reproducible up to the next `beamtalk deps update`,
    /// rather than silently following the branch tip on every fresh clone.
    #[test]
    fn test_fresh_clone_fails_when_branch_has_advanced_since_locking() {
        let (repo, url, first_sha) = create_test_repo();

        // Advance the tracked branch past the commit that was locked.
        run_git(repo.path(), &["checkout", "develop"]);
        std::fs::write(repo.path().join("second.txt"), "content").unwrap();
        run_git(repo.path(), &["add", "."]);
        run_git(repo.path(), &["commit", "-m", "advance develop"]);
        let second_sha = get_git_sha(repo.path());
        assert_ne!(first_sha, second_sha);

        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: url.clone(),
            reference: GitReference::Branch("develop".to_string()),
            resolved_sha: first_sha.clone(),
            registry_version: None,
        };

        let err = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Branch("develop".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap_err()
        .to_string();

        assert!(err.contains("test_dep"), "unexpected error: {err}");
        assert!(err.contains("branch"), "unexpected error: {err}");
        assert!(err.contains(&first_sha), "unexpected error: {err}");
        assert!(err.contains(&second_sha), "unexpected error: {err}");
        assert!(
            err.contains("beamtalk deps update"),
            "unexpected error: {err}"
        );
    }

    /// `deps update`'s call pattern (`lock_entry: None`) must keep moving the
    /// pin without error, even when a previous lock entry (not passed in
    /// here) would have mismatched.
    #[test]
    fn test_update_style_call_with_no_lock_entry_succeeds_despite_moved_tag() {
        let (repo, url, first_sha) = create_test_repo();

        std::fs::write(repo.path().join("second.txt"), "content").unwrap();
        run_git(repo.path(), &["add", "."]);
        run_git(repo.path(), &["commit", "-m", "second commit"]);
        run_git(repo.path(), &["tag", "-d", "v1.0.0"]);
        run_git(repo.path(), &["tag", "-m", "v1.0.0 moved", "v1.0.0"]);
        let second_sha = get_git_sha(repo.path());

        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None, // `deps update` / `deps add` always pass None
        )
        .unwrap();

        assert_eq!(result.resolved_sha, second_sha);
        assert_ne!(result.resolved_sha, first_sha);
    }

    /// Changing the requested ref in `beamtalk.toml` must refetch, even though
    /// the old checkout still matches the old lockfile SHA.
    ///
    /// Regression: the skip-clone check only compared the recorded SHA against
    /// the checkout's HEAD, never the *requested* reference — so bumping a tag
    /// silently kept building the previously locked commit.
    #[test]
    fn test_reclone_when_requested_ref_differs_from_lock() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        let marker = result.checkout_path.join(".test_marker");
        std::fs::write(&marker, "present").unwrap();

        // The lock still pins the tag, but the manifest now asks for a branch.
        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: url.clone(),
            reference: GitReference::Tag("v1.0.0".to_string()),
            resolved_sha: expected_sha.clone(),
            registry_version: None,
        };

        let result2 = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Branch("develop".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap();

        assert_eq!(result2.resolved_sha, expected_sha);
        assert!(
            !marker.exists(),
            "A changed reference must force a re-clone"
        );
    }

    /// The same applies to the repository URL: a lock entry for a different
    /// remote must not license reusing the checkout.
    #[test]
    fn test_reclone_when_requested_url_differs_from_lock() {
        let (_repo, url, expected_sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        )
        .unwrap();

        let marker = result.checkout_path.join(".test_marker");
        std::fs::write(&marker, "present").unwrap();

        let lock_entry = LockEntry {
            name: "test_dep".to_string(),
            url: "file:///some/other/repo".to_string(),
            reference: GitReference::Tag("v1.0.0".to_string()),
            resolved_sha: expected_sha.clone(),
            registry_version: None,
        };

        let result2 = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            Some(&lock_entry),
        )
        .unwrap();

        assert_eq!(result2.resolved_sha, expected_sha);
        assert!(!marker.exists(), "A changed URL must force a re-clone");
    }

    #[test]
    fn test_resolve_git_dep_rejects_dangerous_url() {
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "evil",
            "ext::sh -c 'touch /tmp/beamtalk_pwned'",
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        );

        assert!(result.is_err(), "dangerous URL must not reach git clone");
    }

    #[test]
    fn test_error_on_unreachable_url() {
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "bad_dep",
            "https://example.invalid/nonexistent/repo.git",
            &GitReference::Tag("v1.0.0".to_string()),
            &project_root,
            None,
        );

        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("Failed to clone") || err.contains("bad_dep"),
            "Error should mention the dependency: {err}"
        );
    }

    #[test]
    fn test_error_on_nonexistent_tag() {
        let (_repo, url, _sha) = create_test_repo();
        let project_dir = TempDir::new().unwrap();
        let project_root = Utf8PathBuf::from_path_buf(project_dir.path().to_path_buf()).unwrap();

        let result = resolve_git_dep(
            "test_dep",
            &url,
            &GitReference::Tag("v99.99.99".to_string()),
            &project_root,
            None,
        );

        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("tag") || err.contains("v99.99.99"),
            "Error should mention the tag: {err}"
        );
    }
}
