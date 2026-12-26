// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Subprocess tests for `beamtalk deps add` against a git registry index
//! (BT-7173): the cached clone of the index must not decide which release is
//! the latest one. Index and packages are local `file://` repositories, so
//! nothing touches the network.

use crate::cli_common;

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// The warning printed when the cached index could not be refreshed.
pub(crate) const STALE: &str = "warning: could not refresh the registry index";

/// A git registry index and one repository per package, whose tags are its
/// releases. Most tests need one package, `yaml`.
pub(crate) struct Registry {
    dir: TempDir,
    versions: BTreeMap<String, Vec<String>>,
}

impl Registry {
    pub(crate) fn with_releases(versions: &[&'static str]) -> Self {
        let dir = tempfile::tempdir().unwrap();
        let mut registry = Self {
            dir,
            versions: BTreeMap::new(),
        };
        registry.init_repository("index");
        registry.init_repository("yaml");
        for version in versions {
            registry.publish(version);
        }
        registry
    }

    fn init_repository(&self, name: &str) {
        let repository = self.dir.path().join(name);
        std::fs::create_dir_all(&repository).unwrap();
        cli_common::git(&repository, &["init", "--quiet"]);
    }

    pub(crate) fn index(&self) -> PathBuf {
        self.dir.path().join("index")
    }

    fn publish(&mut self, version: &str) {
        self.publish_package("yaml", version, "");
    }

    /// Tag `version` in the repository of `name` and add it to the index.
    /// `deps` are its `[dependencies]` lines.
    pub(crate) fn publish_package(&mut self, name: &str, version: &str, deps: &str) {
        let package = self.dir.path().join(name);
        if !package.exists() {
            self.init_repository(name);
        }
        let class = format!("{}{}", name[..1].to_uppercase(), &name[1..]);
        cli_common::write_files(
            &package,
            &[
                (
                    "beamtalk.toml",
                    &cli_common::manifest(name, &format!("[dependencies]\n{deps}\n")),
                ),
                (
                    &format!("src/{class}.bt"),
                    &format!("Object subclass: {class}\n"),
                ),
            ],
        );
        set_version(&package, version);
        commit(&package, version);
        cli_common::git(&package, &["tag", &format!("v{version}")]);

        let versions = self.versions.entry(name.to_string()).or_default();
        versions.push(version.to_string());
        let mut entry = format!("name = \"{name}\"\n");
        for v in versions {
            let _ = write!(
                entry,
                "\n[[versions]]\nversion = \"{v}\"\ngit = \"{}\"\n",
                cli_common::file_url(&package)
            );
        }
        cli_common::write_files(&self.index(), &[(&format!("packages/{name}.toml"), &entry)]);
        commit(&self.index(), version);
    }

    /// Make the index unreachable, as it is to a machine with no network.
    pub(crate) fn go_offline(&self) {
        std::fs::rename(self.index(), self.dir.path().join("index.gone")).unwrap();
    }

    /// A new project using this registry, with `deps` as its dependencies.
    pub(crate) fn project(&self, deps: &str) -> TempDir {
        let dir = tempfile::tempdir().unwrap();
        let rest = format!(
            "\n[dependencies]\n{deps}\n\n[registry]\nurl = \"{}\"\n",
            cli_common::file_url(&self.index())
        );
        cli_common::write_files(
            dir.path(),
            &[("beamtalk.toml", &cli_common::manifest("app", &rest))],
        );
        dir
    }
}

fn set_version(package: &Path, version: &str) {
    let path = package.join("beamtalk.toml");
    let manifest = std::fs::read_to_string(&path).unwrap();
    let manifest = manifest
        .lines()
        .map(|line| {
            if line.starts_with("version") {
                format!("version = \"{version}\"")
            } else {
                line.to_string()
            }
        })
        .collect::<Vec<_>>()
        .join("\n");
    std::fs::write(path, manifest).unwrap();
}

fn commit(repo: &Path, message: &str) {
    cli_common::git(repo, &["add", "."]);
    cli_common::git(
        repo,
        &[
            "-c",
            "commit.gpgsign=false",
            "commit",
            "--quiet",
            "-m",
            message,
        ],
    );
}

fn deps(project: &Path, args: &[&str]) -> (bool, String, String) {
    let out = cli_common::beamtalk()
        .current_dir(project)
        .arg("deps")
        .args(args)
        .output()
        .expect("run beamtalk");
    (
        out.status.success(),
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

/// `deps add yaml` in a new project, returning its manifest and stderr.
fn add_latest(registry: &Registry) -> (String, String) {
    let project = registry.project("");
    let (ok, _, stderr) = deps(project.path(), &["add", "yaml"]);
    assert!(ok, "{stderr}");
    let manifest = std::fs::read_to_string(project.path().join("beamtalk.toml")).unwrap();
    (manifest, stderr)
}

#[test]
fn add_takes_a_release_published_after_the_index_was_cached() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    let (manifest, _) = add_latest(&registry);
    assert!(manifest.contains("yaml = \"0.1.0\""), "{manifest}");

    registry.publish("0.2.0");
    let (manifest, stderr) = add_latest(&registry);
    assert!(
        manifest.contains("yaml = \"0.2.0\""),
        "{manifest}\n{stderr}"
    );
    assert!(!stderr.contains(STALE), "{stderr}");
}

#[test]
fn add_offline_uses_the_cached_index_and_says_how_old_it_is() {
    let registry = Registry::with_releases(&["0.1.0"]);
    add_latest(&registry);
    registry.go_offline();

    let (manifest, stderr) = add_latest(&registry);
    assert!(manifest.contains("yaml = \"0.1.0\""), "{manifest}");
    let warnings: Vec<&str> = stderr.lines().filter(|l| l.contains(STALE)).collect();
    assert_eq!(warnings.len(), 1, "{stderr}");
    let date = warnings[0]
        .rsplit_once("using the cached copy dated ")
        .unwrap_or_else(|| panic!("no date in: {}", warnings[0]))
        .1;
    assert_eq!(date.len(), "2026-01-01".len(), "{date}");
    assert!(
        date.chars().all(|c| c.is_ascii_digit() || c == '-'),
        "{date}"
    );
}

#[test]
fn unknown_version_is_refused_after_a_refresh() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    add_latest(&registry);
    registry.publish("0.2.0");

    // Published since the copy was cached: found.
    let project = registry.project("");
    let (ok, _, stderr) = deps(project.path(), &["add", "yaml", "--version", "0.2.0"]);
    assert!(ok, "{stderr}");

    // Never published: refused, naming what there is.
    let project = registry.project("");
    let (ok, _, stderr) = deps(project.path(), &["add", "yaml", "--version", "9.9.9"]);
    assert!(!ok);
    assert!(stderr.contains("9.9.9"), "{stderr}");
    assert!(stderr.contains("0.2.0, 0.1.0"), "{stderr}");
    assert!(!stderr.contains(STALE), "{stderr}");

    // Offline, the refusal comes with the reason it may be wrong.
    registry.go_offline();
    let (ok, _, stderr) = deps(project.path(), &["add", "yaml", "--version", "9.9.9"]);
    assert!(!ok);
    assert!(stderr.contains(STALE), "{stderr}");
    assert!(stderr.contains("9.9.9"), "{stderr}");
}

#[test]
fn a_pin_newer_than_the_cache_resolves_and_a_locked_one_needs_no_index() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    add_latest(&registry);
    registry.publish("0.2.0");

    // A fresh checkout whose manifest pins a release the cache does not have.
    let project = registry.project("yaml = \"0.2.0\"");
    let (ok, _, stderr) = deps(project.path(), &["build"]);
    assert!(ok, "{stderr}");

    // With the lockfile written, a build does not look at the index at all.
    registry.go_offline();
    let (ok, _, stderr) = deps(project.path(), &["build"]);
    assert!(ok, "{stderr}");
    assert!(!stderr.contains(STALE), "{stderr}");
}

#[test]
fn registry_site_lists_a_release_published_after_the_index_was_cached() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    add_latest(&registry);
    registry.publish("0.2.0");

    let dir = tempfile::tempdir().unwrap();
    let out = cli_common::beamtalk()
        .current_dir(dir.path())
        .args(["registry", "site", "--output", "site", "--index"])
        .arg(cli_common::file_url(&registry.index()))
        .output()
        .expect("run beamtalk");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    let page = std::fs::read_to_string(dir.path().join("site/index.html")).unwrap();
    assert!(page.contains("0.2.0"), "{page}");
}

/// A cached clone that lost its `.git` inside another repository: refreshing it
/// must not update that repository and call the index fresh.
#[test]
fn a_damaged_cached_clone_is_not_refreshed_through_an_enclosing_repository() {
    let mut registry = Registry::with_releases(&["0.1.0"]);

    // A project that is a clone, so a `git pull` anywhere under it succeeds.
    let origin = tempfile::tempdir().unwrap();
    cli_common::git(origin.path(), &["init", "--quiet"]);
    cli_common::write_files(origin.path(), &[("README", "app\n")]);
    commit(origin.path(), "app");
    let checkout = tempfile::tempdir().unwrap();
    cli_common::git(
        checkout.path(),
        &[
            "clone",
            "--quiet",
            &cli_common::file_url(origin.path()),
            "app",
        ],
    );
    let project = checkout.path().join("app");
    let manifest = cli_common::manifest(
        "app",
        &format!(
            "\n[registry]\nurl = \"{}\"\n",
            cli_common::file_url(&registry.index())
        ),
    );
    let add = || {
        std::fs::write(project.join("beamtalk.toml"), &manifest).unwrap();
        let _ = std::fs::remove_file(project.join("beamtalk.lock"));
        let out = cli_common::beamtalk()
            .current_dir(&project)
            .env("BEAMTALK_REGISTRY_CACHE_DIR", "_build/registry")
            .args(["deps", "add", "yaml"])
            .output()
            .expect("run beamtalk");
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
        std::fs::read_to_string(project.join("beamtalk.toml")).unwrap()
    };
    assert!(add().contains("yaml = \"0.1.0\""));

    let cache = std::fs::read_dir(project.join("_build/registry"))
        .unwrap()
        .next()
        .unwrap()
        .unwrap()
        .path();
    // Git's object files are read-only, so move `.git` away rather than delete it.
    std::fs::rename(cache.join("index/.git"), checkout.path().join("index.git")).unwrap();
    registry.publish("0.2.0");

    let manifest = add();
    assert!(manifest.contains("yaml = \"0.2.0\""), "{manifest}");
}

/// `registry site` against `registry`, returning its stderr and index page.
fn site(registry: &Registry, envs: &[(&str, &str)]) -> (String, String) {
    let dir = tempfile::tempdir().unwrap();
    let out = cli_common::beamtalk()
        .current_dir(dir.path())
        .envs(envs.iter().copied())
        .args(["registry", "site", "--output", "site", "--index"])
        .arg(cli_common::file_url(&registry.index()))
        .output()
        .expect("run beamtalk");
    let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(out.status.success(), "{stderr}");
    let page = std::fs::read_to_string(dir.path().join("site/index.html")).unwrap();
    (stderr, page)
}

/// The cached clone under `cache`, a `BEAMTALK_REGISTRY_CACHE_DIR`.
fn cached_clone(cache: &Path) -> PathBuf {
    let entry = std::fs::read_dir(cache).unwrap().next().unwrap().unwrap();
    entry.path().join("index")
}

/// A clone on a shared cache mount may be another user's: git's ownership check
/// must still keep its configuration and hooks from running.
#[cfg(unix)]
#[test]
fn a_cached_clone_owned_by_another_user_runs_no_hooks() {
    use std::os::unix::fs::PermissionsExt as _;

    let mut registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let cache_dir = cache.path().to_str().unwrap();
    site(&registry, &[("BEAMTALK_REGISTRY_CACHE_DIR", cache_dir)]);

    let marker = cache.path().join("hook-ran");
    let hook = cached_clone(cache.path()).join(".git/hooks/post-merge");
    std::fs::create_dir_all(hook.parent().unwrap()).unwrap();
    std::fs::write(&hook, format!("#!/bin/sh\ntouch '{}'\n", marker.display())).unwrap();
    std::fs::set_permissions(&hook, std::fs::Permissions::from_mode(0o755)).unwrap();
    registry.publish("0.2.0");

    // The registry itself is trusted, so that only the clone is in question.
    let config = cache.path().join("gitconfig");
    let source = registry.index().display().to_string();
    std::fs::write(
        &config,
        format!("[safe]\n\tdirectory = {source}\n\tdirectory = {source}/.git\n"),
    )
    .unwrap();
    let (stderr, page) = site(
        &registry,
        &[
            ("BEAMTALK_REGISTRY_CACHE_DIR", cache_dir),
            // git's own switch for testing the ownership check, with no
            // `safe.directory` of the machine's to lift it.
            ("GIT_TEST_ASSUME_DIFFERENT_OWNER", "1"),
            ("GIT_CONFIG_GLOBAL", config.to_str().unwrap()),
            ("GIT_CONFIG_NOSYSTEM", "1"),
        ],
    );
    assert!(!marker.exists(), "the clone's hook ran");
    // The refused clone was replaced by a fresh one, not just left alone.
    assert!(page.contains("0.2.0"), "{stderr}\n{page}");
}

/// A remote that never answers costs one deadline: the cached copy is used, not
/// followed by a second wait for a fresh clone.
#[test]
fn a_refresh_that_times_out_uses_the_cached_copy_without_cloning_again() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let cache_dir = cache.path().to_str().unwrap();
    site(&registry, &[("BEAMTALK_REGISTRY_CACHE_DIR", cache_dir)]);
    registry.publish("0.2.0");

    // Accepts connections (the backlog does) and never says anything.
    let silent = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
    let url = format!("https://{}/index", silent.local_addr().unwrap());
    cli_common::git(
        &cached_clone(cache.path()),
        &["remote", "set-url", "origin", &url],
    );

    let (stderr, page) = site(
        &registry,
        &[
            ("BEAMTALK_REGISTRY_CACHE_DIR", cache_dir),
            ("BEAMTALK_GIT_TIMEOUT_SECS", "3"),
            ("NO_PROXY", "127.0.0.1"),
            ("no_proxy", "127.0.0.1"),
        ],
    );
    assert!(stderr.contains(STALE), "{stderr}");
    assert!(stderr.contains("BEAMTALK_GIT_TIMEOUT_SECS"), "{stderr}");
    // A clone from the registry's real address would have found 0.2.0.
    assert!(!page.contains("0.2.0"), "{page}");
}

/// A commit in the cached clone that never reached the registry (a `publish`
/// whose push was rejected) survives the clone being replaced (BT-7185).
#[test]
fn an_unpushed_commit_is_kept_when_the_clone_is_replaced() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let envs = [(
        "BEAMTALK_REGISTRY_CACHE_DIR",
        cache.path().to_str().unwrap(),
    )];
    site(&registry, &envs);
    let clone = cached_clone(cache.path());
    cli_common::write_files(&clone, &[("unpushed.txt", "mine\n")]);
    commit(&clone, "unpushed");
    // The registry moves on, so the clone can't be fast-forwarded.
    registry.publish("0.2.0");

    let (stderr, page) = site(&registry, &envs);

    assert!(page.contains("0.2.0"), "{page}");
    let kept = clone.with_file_name("index.kept-1");
    assert!(stderr.contains("index.kept-1"), "{stderr}");
    assert!(kept.join("unpushed.txt").is_file(), "{stderr}");
}

/// A clone with nothing of its own is replaced without keeping a copy.
#[test]
fn a_rewritten_registry_keeps_no_copy_of_an_untouched_clone() {
    let registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let envs = [(
        "BEAMTALK_REGISTRY_CACHE_DIR",
        cache.path().to_str().unwrap(),
    )];
    site(&registry, &envs);
    cli_common::git(
        &registry.index(),
        &[
            "-c",
            "commit.gpgsign=false",
            "commit",
            "--quiet",
            "--amend",
            "-m",
            "rewritten",
        ],
    );

    let (stderr, _) = site(&registry, &envs);

    assert!(!stderr.contains("kept"), "{stderr}");
    assert!(
        !cached_clone(cache.path())
            .with_file_name("index.kept-1")
            .exists()
    );
}

/// Replace the cached clone under a fresh cache, after `leave` has put local
/// work in it, and return what `leave` left in `index.kept-1`.
fn replace_clone_with(leave: impl FnOnce(&Registry, &Path)) -> (tempfile::TempDir, PathBuf) {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let envs = [(
        "BEAMTALK_REGISTRY_CACHE_DIR",
        cache.path().to_str().unwrap(),
    )];
    site(&registry, &envs);
    let clone = cached_clone(cache.path());
    leave(&registry, &clone);
    // The registry moves on, so the clone can't be fast-forwarded.
    registry.publish("0.2.0");

    let (stderr, page) = site(&registry, &envs);

    assert!(page.contains("0.2.0"), "{page}");
    let kept = clone.with_file_name("index.kept-1");
    assert!(stderr.contains("index.kept-1"), "{stderr}");
    (cache, kept)
}

/// The commit a rejected push left behind, halfway through `git pull --rebase`:
/// only the branch holds it then.
#[test]
fn an_unpushed_commit_is_kept_in_the_middle_of_a_rebase() {
    let (_cache, kept) = replace_clone_with(|registry, clone| {
        cli_common::write_files(clone, &[("conflict.txt", "mine\n")]);
        commit(clone, "unpushed");
        cli_common::write_files(&registry.index(), &[("conflict.txt", "theirs\n")]);
        commit(&registry.index(), "theirs");
        let rebase = std::process::Command::new("git")
            .current_dir(clone)
            .args([
                "-c",
                "user.name=t",
                "-c",
                "user.email=t@t",
                "pull",
                "--rebase",
            ])
            .output()
            .unwrap();
        assert!(!rebase.status.success(), "expected a conflict");
    });

    let branches = std::process::Command::new("git")
        .current_dir(&kept)
        .args(["log", "--branches", "--format=%s"])
        .output()
        .unwrap();
    let subjects = String::from_utf8_lossy(&branches.stdout);
    assert!(subjects.contains("unpushed"), "{subjects}");
}

/// What `publish` leaves when its commit fails: an entry staged, not committed.
#[test]
fn a_staged_entry_is_kept_when_the_clone_is_replaced() {
    let (_cache, kept) = replace_clone_with(|_, clone| {
        cli_common::write_files(clone, &[("packages/mine.toml", "name = \"mine\"\n")]);
        cli_common::git(clone, &["add", "packages/mine.toml"]);
        // Changed upstream too, so the fast-forward refuses.
        cli_common::write_files(clone, &[("packages/yaml.toml", "local edit\n")]);
    });

    assert!(kept.join("packages/mine.toml").is_file());
}

/// A swap interrupted before the old clone was retired leaves it in
/// `index.previous`; the next one must not delete it.
#[test]
fn an_unpushed_commit_left_in_index_previous_is_kept() {
    let (_cache, kept) = replace_clone_with(|registry, clone| {
        let previous = clone.with_file_name("index.previous");
        cli_common::git(
            clone.parent().unwrap(),
            &[
                "clone",
                "--quiet",
                &cli_common::file_url(&registry.index()),
                "index.previous",
            ],
        );
        cli_common::write_files(&previous, &[("unpushed.txt", "mine\n")]);
        commit(&previous, "unpushed");
        // Make this run re-clone, so that it swaps.
        cli_common::write_files(clone, &[("packages/yaml.toml", "local edit\n")]);
    });

    assert!(kept.join("unpushed.txt").is_file());
}

/// What `publish` leaves when `git add` fails: an entry written, not staged.
/// Here a package's first release, so git does not track the file.
#[test]
fn an_unstaged_new_entry_is_kept_when_the_clone_is_replaced() {
    let (_cache, kept) = replace_clone_with(|registry, clone| {
        cli_common::write_files(clone, &[("packages/mine.toml", "name = \"mine\"\n")]);
        // Someone else takes the name, so the fast-forward refuses.
        cli_common::write_files(
            &registry.index(),
            &[("packages/mine.toml", "name = \"mine\"\n# theirs\n")],
        );
        commit(&registry.index(), "theirs");
    });

    assert!(kept.join("packages/mine.toml").is_file());
}

/// The same for a later release: a tracked entry, changed and still valid.
#[test]
fn an_unstaged_appended_release_is_kept_when_the_clone_is_replaced() {
    let (_cache, kept) = replace_clone_with(|_, clone| {
        let entry = clone.join("packages/yaml.toml");
        let mut content = std::fs::read_to_string(&entry).unwrap();
        content
            .push_str("\n[[versions]]\nversion = \"9.9.9\"\ngit = \"https://example.com/yaml\"\n");
        std::fs::write(entry, content).unwrap();
    });

    let entry = std::fs::read_to_string(kept.join("packages/yaml.toml")).unwrap();
    assert!(entry.contains("9.9.9"), "{entry}");
}

/// An entry `git add` refused because an ignore rule matches it.
#[test]
fn an_ignored_new_entry_is_kept_when_the_clone_is_replaced() {
    let (_cache, kept) = replace_clone_with(|_, clone| {
        cli_common::write_files(clone, &[(".git/info/exclude", "packages/mine.toml\n")]);
        cli_common::write_files(clone, &[("packages/mine.toml", "name = \"mine\"\n")]);
        // A damaged entry, so that the clone can't be fast-forwarded.
        cli_common::write_files(clone, &[("packages/yaml.toml", "local edit\n")]);
    });

    assert!(kept.join("packages/mine.toml").is_file());
}

/// An editor's or the desktop's stray file is not work to keep.
#[test]
fn a_stray_file_keeps_no_copy() {
    let mut registry = Registry::with_releases(&["0.1.0"]);
    let cache = tempfile::tempdir().unwrap();
    let envs = [(
        "BEAMTALK_REGISTRY_CACHE_DIR",
        cache.path().to_str().unwrap(),
    )];
    site(&registry, &envs);
    let clone = cached_clone(cache.path());
    cli_common::write_files(&clone, &[("packages/.DS_Store", "junk")]);
    // A damaged entry, so that the clone can't be fast-forwarded.
    cli_common::write_files(&clone, &[("packages/yaml.toml", "local edit\n")]);
    registry.publish("0.2.0");

    let (stderr, _) = site(&registry, &envs);

    assert!(!clone.with_file_name("index.kept-1").exists(), "{stderr}");
}
