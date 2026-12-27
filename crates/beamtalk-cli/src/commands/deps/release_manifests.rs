// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Reading the manifests of packages without checking them out (BT-7220).
//!
//! **DDD Context:** Build System
//!
//! The registry index does not say what a release depends on; its
//! `beamtalk.toml` does. One shallow fetch gets the tags of a package's
//! repository, so all its releases can then be read locally. The repositories
//! of one round are fetched at the same time, into a temporary directory that
//! goes away with the command. `_build/` is not written.

use beamtalk_cli::env::Env;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::GitReference;
use beamtalk_package::manifest::{self, ParsedManifest};
use camino::{Utf8Path, Utf8PathBuf};
use miette::{IntoDiagnostic, Result, WrapErr};
use std::collections::{BTreeMap, BTreeSet};
use std::path::Path;
use std::time::Duration;
use tempfile::TempDir;

use super::fit::{Facts, Location, Manifests};
use super::git;
use super::lockfile::{LockEntry, Lockfile};
use super::registry::{self, RegistryEntry, RegistryLocation, RegistryRelease};
use crate::commands::git_exec;

/// Names the bare repository git runs in. With `safe.bareRepository=explicit`
/// git refuses one that it finds by itself.
const IN_BARE_REPOSITORY: &str = "--git-dir=.";

/// How many repositories are fetched at once.
const PARALLEL_FETCHES: usize = 8;

/// What to fetch of a repository.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
enum Fetch {
    /// The tip of every tag, for a package of the registry.
    Tags(String),
    /// Everything, for a git dependency: it can name any commit.
    All(String),
}

impl Fetch {
    fn url(&self) -> &str {
        match self {
            Self::Tags(url) | Self::All(url) => url,
        }
    }
}

/// A package's `beamtalk.toml` in a fetched repository.
struct InRepository {
    fetch: Fetch,
    revision: String,
}

/// The registry of a project.
pub(super) struct Registry<'a> {
    pub location: &'a RegistryLocation,
    /// As the lockfile records it.
    pub identity: String,
    /// The index to use.
    pub index_root: Utf8PathBuf,
    /// Whether the index was just refreshed. Otherwise it is once a version is
    /// not in it.
    pub fresh: bool,
}

/// [`Manifests`] read from the packages' repositories.
pub(super) struct ReleaseManifests<'a> {
    env: &'a Env,
    project_root: &'a Utf8Path,
    registry: Registry<'a>,
    lockfile: Lockfile,
    timeout: Duration,
    directory: TempDir,
    repositories: BTreeMap<Fetch, usize>,
    entries: BTreeMap<String, Option<RegistryEntry>>,
    facts: BTreeMap<(String, Location), Result<Facts, String>>,
}

impl<'a> ReleaseManifests<'a> {
    /// `timeout` limits each fetch.
    pub(super) fn new(
        env: &'a Env,
        project_root: &'a Utf8Path,
        registry: Registry<'a>,
        lockfile: Lockfile,
        timeout: Duration,
    ) -> Result<Self> {
        Ok(Self {
            env,
            project_root,
            registry,
            lockfile,
            timeout,
            directory: tempfile::Builder::new()
                .prefix("beamtalk-releases-")
                .tempdir()
                .into_diagnostic()
                .wrap_err("Failed to create a temporary directory")?,
            repositories: BTreeMap::new(),
            entries: BTreeMap::new(),
            facts: BTreeMap::new(),
        })
    }

    /// `name`'s entry in the registry index.
    pub(super) fn entry(&mut self, name: &str) -> Result<Option<&RegistryEntry>> {
        if !self.entries.contains_key(name) {
            let (index_root, entry) = registry::read_entry_recovering(
                self.env,
                self.registry.location,
                self.project_root,
                self.registry.index_root.clone(),
                name,
            )?;
            self.registry.index_root = index_root;
            self.entries.insert(name.to_string(), entry);
        }
        Ok(self.entries[name].as_ref())
    }

    /// The lock entry a build uses for `name@version` instead of the index.
    fn locked_release(&self, name: &str, version: &str) -> Option<&LockEntry> {
        self.lockfile.get(name).filter(|entry| {
            entry.registry_version.as_ref().is_some_and(|locked| {
                locked.version == version
                    && locked.registry.as_deref() == Some(self.registry.identity.as_str())
            })
        })
    }

    /// The published release `name@version`.
    fn release(&mut self, name: &str, version: &str) -> Result<Option<RegistryRelease>> {
        let find =
            |entry: Option<&RegistryEntry>| entry.and_then(|e| e.find_version(version)).cloned();
        let release = find(self.entry(name)?);
        if release.is_some() || self.registry.fresh {
            return Ok(release);
        }
        self.registry.index_root =
            registry::ensure_index(self.env, self.registry.location, self.project_root, true)?;
        self.registry.fresh = true;
        self.entries.clear();
        Ok(find(self.entry(name)?))
    }

    /// Whether the locked commit of `name` is checked out in `_build/deps/`.
    fn is_checked_out(&self, name: &str, entry: &LockEntry) -> bool {
        git::verify_checkout(name, &self.checkout(name), &entry.resolved_sha)
    }

    /// Where the manifest of the fetched package at `location` is, or why it
    /// cannot be used. `None` when its locked checkout is on disk.
    fn locate(
        &mut self,
        name: &str,
        location: &Location,
    ) -> Result<Result<Option<InRepository>, String>> {
        let (fetch, reference, revision) = match location {
            // As a build does it: from the lock entry, not the index. The locked
            // commit if it is checked out, and otherwise the locked tag.
            Location::Registry { version }
                if let Some(entry) = self.locked_release(name, version)
                    && let GitReference::Tag(tag) = &entry.reference =>
            {
                if self.is_checked_out(name, entry) {
                    return Ok(Ok(None));
                }
                (
                    Fetch::Tags(entry.url.clone()),
                    entry.reference.clone(),
                    format!("refs/tags/{tag}"),
                )
            }
            Location::Registry { version } => {
                let Some(release) = self.release(name, version)? else {
                    return Ok(Err(format!("{version} is not in the registry")));
                };
                if let Err(e) = registry::check_release_url(self.registry.location, name, &release)
                {
                    return Ok(Err(e.to_string()));
                }
                let revision = format!("refs/tags/{}", release.tag);
                (
                    Fetch::Tags(release.git),
                    GitReference::Tag(release.tag),
                    revision,
                )
            }
            Location::Git {
                url,
                kind,
                reference,
            } => {
                let git_reference = match kind.as_str() {
                    "tag" => GitReference::Tag(reference.clone()),
                    "branch" => GitReference::Branch(reference.clone()),
                    _ => GitReference::Rev(reference.clone()),
                };
                let locked = self
                    .lockfile
                    .get(name)
                    .filter(|e| e.url == *url && e.reference == git_reference);
                if let Some(entry) = locked
                    && self.is_checked_out(name, entry)
                {
                    return Ok(Ok(None));
                }
                let revision = match (locked, &git_reference) {
                    (Some(entry), _) => entry.resolved_sha.clone(),
                    (None, GitReference::Tag(tag)) => format!("refs/tags/{tag}"),
                    (None, GitReference::Branch(branch)) => format!("refs/heads/{branch}"),
                    (None, GitReference::Rev(rev)) => rev.clone(),
                };
                (Fetch::All(url.clone()), git_reference, revision)
            }
            Location::Directory(_) | Location::Inside { .. } => {
                unreachable!("only a fetched package has a repository")
            }
        };
        // The rules a build applies to a URL and a reference before it fetches.
        let screened = manifest::validate_git_url(name, fetch.url())
            .and_then(|()| manifest::validate_git_reference(name, &reference))
            .and_then(|()| {
                git::check_url_transport(name, fetch.url(), git_exec::insecure_git_allowed())
            });
        Ok(match screened {
            Ok(()) => Ok(Some(InRepository { fetch, revision })),
            Err(e) => Err(e.to_string()),
        })
    }

    fn checkout(&self, name: &str) -> Utf8PathBuf {
        BuildLayout::new(self.project_root).dep_checkout_dir(name)
    }

    /// Fetch the repositories of `wanted` that are not here yet.
    fn fetch(&mut self, wanted: BTreeSet<Fetch>) -> Result<()> {
        let new: Vec<Fetch> = wanted
            .into_iter()
            .filter(|fetch| !self.repositories.contains_key(fetch))
            .collect();
        for batch in new.chunks(PARALLEL_FETCHES) {
            let first = self.repositories.len();
            let directory = self.directory.path();
            let timeout = self.timeout;
            let results: Vec<_> = std::thread::scope(|scope| {
                let running: Vec<_> = batch
                    .iter()
                    .enumerate()
                    .map(|(i, fetch)| {
                        let target = directory.join((first + i).to_string());
                        scope.spawn(move || fetch_repository(fetch, &target, timeout))
                    })
                    .collect();
                running
                    .into_iter()
                    .map(|thread| thread.join().expect("a fetch does not panic"))
                    .collect()
            });
            for (i, (fetch, result)) in batch.iter().zip(results).enumerate() {
                result.map_err(|e| {
                    miette::miette!(
                        "Failed to read the releases in '{}'\n\n{e}",
                        git_exec::redact_url_credentials(fetch.url())
                    )
                })?;
                self.repositories.insert(fetch.clone(), first + i);
            }
        }
        Ok(())
    }

    /// The manifest in `directory` of the fetched package at `location`.
    fn read_fetched(
        &self,
        name: &str,
        located: Option<&InRepository>,
        directory: &Utf8Path,
    ) -> Result<ParsedManifest, String> {
        let file = directory.join("beamtalk.toml");
        let Some(InRepository { fetch, revision }) = located else {
            return read_directory(&self.checkout(name).join(directory));
        };
        let repository = self
            .directory
            .path()
            .join(self.repositories[fetch].to_string());
        let object = format!("{revision}:{}", file.as_str().replace('\\', "/"));
        let shown = git_exec::run_local_unchecked(
            &[
                IN_BARE_REPOSITORY,
                "show",
                "--end-of-options",
                object.as_str(),
            ],
            &repository,
        )
        .map_err(|e| e.to_string())?;
        if !shown.success {
            return Err(format!("its repository has no {file} at {revision}"));
        }
        parse(&shown.stdout, &file)
    }
}

/// Shallow, bare and without a checkout: nothing of the package is run.
fn fetch_repository(
    fetch: &Fetch,
    target: &Path,
    timeout: Duration,
) -> Result<(), git_exec::GitError> {
    std::fs::create_dir_all(target).map_err(|source| git_exec::GitError::Spawn {
        command: "git init".to_string(),
        source,
    })?;
    git_exec::run(
        // Without the `.`, an inherited `GIT_DIR` (a git hook's) names the
        // repository, and `init` makes the user's own one bare.
        &["init", "--quiet", "--bare", "."],
        target,
        git_exec::LOCAL_TIMEOUT,
    )?;
    let mut args = vec![
        IN_BARE_REPOSITORY,
        "-c",
        "protocol.ext.allow=never",
        "fetch",
        "--quiet",
    ];
    match fetch {
        Fetch::Tags(url) => {
            args.extend(["--depth=1", "--", url, "+refs/tags/*:refs/tags/*"]);
        }
        Fetch::All(url) => args.extend([
            "--",
            url,
            "+refs/tags/*:refs/tags/*",
            "+refs/heads/*:refs/heads/*",
        ]),
    }
    git_exec::run(&args, target, timeout).map(|_| ())
}

fn parse(content: &str, file: &Utf8Path) -> Result<ParsedManifest, String> {
    manifest::parse_dependency_manifest_text(content, file).map_err(|e| one_line(&e))
}

fn read_directory(directory: &Utf8Path) -> Result<ParsedManifest, String> {
    let file = directory.join("beamtalk.toml");
    let content =
        std::fs::read_to_string(&file).map_err(|e| format!("cannot read '{file}': {e}"))?;
    parse(&content, &file)
}

/// An error and its causes on one line, for the reason in a table row.
fn one_line(error: &miette::Report) -> String {
    let causes: Vec<String> = error
        .chain()
        .map(|cause| cause.to_string().lines().next().unwrap_or_default().into())
        .collect();
    causes.join(": ")
}

impl Manifests for ReleaseManifests<'_> {
    fn get(&self, name: &str, location: &Location) -> Option<Result<&Facts, &str>> {
        self.facts
            .get(&(name.to_string(), location.clone()))
            .map(|facts| facts.as_ref().map_err(String::as_str))
    }

    fn load(&mut self, wanted: &[(String, Location)]) -> Result<()> {
        // The fetched package each manifest is in, and the directory there.
        let mut located = Vec::new();
        for (name, location) in wanted {
            let (package, fetched, directory) = match location {
                Location::Directory(path) => {
                    let read = read_directory(path);
                    self.record(name, location, read);
                    continue;
                }
                Location::Inside {
                    package,
                    fetched,
                    directory,
                } => (package, &**fetched, directory.clone()),
                fetched => (name, fetched, Utf8PathBuf::new()),
            };
            match self.locate(package, fetched)? {
                Ok(place) => located.push((name, location, package.clone(), place, directory)),
                Err(why) => self.record(name, location, Err(why)),
            }
        }
        self.fetch(
            located
                .iter()
                .filter_map(|(_, _, _, place, _)| Some(place.as_ref()?.fetch.clone()))
                .collect(),
        )?;
        for (name, location, package, place, directory) in located {
            let read = self.read_fetched(&package, place.as_ref(), &directory);
            self.record(name, location, read);
        }
        Ok(())
    }
}

impl ReleaseManifests<'_> {
    /// Keep what was read, after the checks a build makes on a fetched package.
    fn record(&mut self, name: &str, location: &Location, read: Result<ParsedManifest, String>) {
        let facts = read.and_then(|manifest| {
            let package = manifest.package;
            if package.name != name {
                return Err(format!("its manifest calls it '{}'", package.name));
            }
            if let Location::Registry { version } = location
                && package.version != *version
            {
                return Err(format!(
                    "the registry's tag for {version} holds version {}",
                    package.version
                ));
            }
            Ok(Facts {
                version: package.version,
                min_beamtalk: package.min_beamtalk,
                dependencies: manifest.dependencies,
            })
        });
        self.facts
            .insert((name.to_string(), location.clone()), facts);
    }
}
