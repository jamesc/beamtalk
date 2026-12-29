// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Package registry index resolution.
//!
//! **DDD Context:** Build System
//!
//! A registry dependency (`yaml = "0.2.1"` in `beamtalk.toml`) is resolved
//! through a *registry index* into a `(git url, tag)` pair, which then flows
//! through the existing git-dependency machinery unchanged.
//!
//! ## Index layout
//!
//! The index is a directory (typically a git repository) containing one TOML
//! file per package under `packages/`:
//!
//! ```toml
//! # packages/yaml.toml
//! name = "yaml"
//! description = "YAML parsing for Beamtalk"
//!
//! [[versions]]
//! version = "0.2.1"
//! git = "https://github.com/jamesc/beamtalk-yaml"
//! tag = "v0.2.1"   # optional — defaults to "v{version}"
//! min-beamtalk = "0.7.0"   # optional — minimum toolchain
//! ```
//!
//! ## Index location
//!
//! Resolved in priority order:
//! 1. the `BEAMTALK_REGISTRY` environment variable
//! 2. `[registry] url` in the project's `beamtalk.toml`
//! 3. [`DEFAULT_REGISTRY_URL`]
//!
//! A value naming an existing local directory is read in place — no git, no
//! network; a relative path is taken relative to the project root. Anything
//! else is treated as a git URL and cloned into a shared, user-level cache
//! (see "Cache location" below). The clone is refreshed where its age matters:
//! when the question is what has been published lately (`deps add NAME` with
//! no `--version`, `deps update`, `deps outdated`, `publish`, `registry site`),
//! and once on a lookup miss for an exact version. An exact version already in the clone
//! needs no network, and neither does a build with a complete lockfile. A
//! refresh that fails leaves the clone in use and warns with its date.
//!
//! ## Cache location
//!
//! A git-backed index is cloned once per *registry*, not once per *project*:
//! every project pointing at the same registry URL shares one clone under
//! `~/.beamtalk/registry/<hash of the URL>/`, the same way Cargo and Gleam
//! share their registry caches. [`REGISTRY_CACHE_DIR_ENV_VAR`] overrides the
//! cache root — a hash of the URL is still appended underneath it, so two
//! different registry URLs pointed at the same override never clobber each
//! other's clone. A relative override (e.g. `_build/registry`, for a
//! per-project cache close to an older per-project layout) is resolved against the
//! project root, not the process's working directory, so the CLI, LSP and
//! MCP server — which do not necessarily share a cwd — still agree on one
//! absolute cache directory and one advisory lock file for the same project;
//! an absolute path (e.g. a team-wide mount, to share a
//! pre-warmed clone across machines) is used as-is. A stale or corrupt cache
//! is cleared by deleting its directory (or `~/.beamtalk/registry/`
//! entirely) — it is rebuilt from a fresh clone on the next lookup.
//!
//! Every clone/refresh/swap of a git-backed index takes an exclusive
//! advisory file lock (`fs2`) scoped to that registry's cache directory, so
//! two beamtalk processes racing on the same cache — a CLI `build` alongside
//! the LSP server, an MCP `lint` mid-refresh, parallel test invocations —
//! serialise instead of interleaving and observing a partially-swapped
//! index.

use beamtalk_cli::env::{BeamtalkPaths, Env};
use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use serde::Deserialize;
use std::cmp::Ordering;
use std::path::{Path, PathBuf};
use tracing::{debug, info, warn};

use crate::commands::fs_retry::{remove_dir_all_retrying, rename_retrying};
use crate::commands::git_exec;
use crate::diagnostic::with_help;
use beamtalk_core::build_layout::BuildLayout;
use beamtalk_package::manifest::RegistryConfig;

/// The environment variable overriding the registry index location.
pub const REGISTRY_ENV_VAR: &str = "BEAMTALK_REGISTRY";

/// The environment variable overriding where a git-backed registry index is
/// cached on disk. See the "Cache location" section above.
pub const REGISTRY_CACHE_DIR_ENV_VAR: &str = "BEAMTALK_REGISTRY_CACHE_DIR";

/// The registry index used when neither the environment nor the manifest
/// selects one.
pub const DEFAULT_REGISTRY_URL: &str = "https://github.com/jamesc/beamtalk-registry";

/// Maximum number of names listed in a "not found" error before truncating.
const MAX_LISTED: usize = 20;

/// Where the registry index lives.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RegistryLocation {
    /// An existing local directory, read in place (no git, no network).
    LocalDir(Utf8PathBuf),
    /// A git URL, cloned/refreshed into `_build/registry/index/`.
    Git(String),
}

impl std::fmt::Display for RegistryLocation {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::LocalDir(path) => write!(f, "{path}"),
            Self::Git(url) => write!(f, "{url}"),
        }
    }
}

/// A single published release of a package, as recorded in the index.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RegistryRelease {
    /// The exact version (`major.minor.patch`).
    pub version: String,
    /// The git repository URL hosting this release.
    pub git: String,
    /// The git tag for this release (defaults to `v{version}` in the index).
    pub tag: String,
    /// Minimum `beamtalk` toolchain this release declares (`min-beamtalk`,
    /// ADR 0154 § 10), if any. The resolver enforces the value in the
    /// package's own manifest and reads this one to suggest a version the
    /// toolchain supports ([`super::toolchain`]); the J9 canaries read it to
    /// skip a tag newer than the candidate.
    pub min_beamtalk: Option<String>,
    /// The page of the package's source that this release names (BT-7367).
    /// Only shown on the registry site: `git` is what is fetched. Third-party
    /// data that nobody has checked.
    pub repository: Option<String>,
    /// The page of its documentation, likewise.
    pub documentation: Option<String>,
}

/// A parsed index entry — one package and all of its published releases.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RegistryEntry {
    /// The package name.
    pub name: String,
    /// The package's human-readable description, if the index records one.
    pub description: Option<String>,
    /// All published releases, in the order the index lists them.
    pub versions: Vec<RegistryRelease>,
}

impl RegistryEntry {
    /// Find the release matching an exact version.
    pub fn find_version(&self, version: &str) -> Option<&RegistryRelease> {
        self.versions.iter().find(|r| r.version == version)
    }

    /// The highest published version, by numeric segment comparison.
    ///
    /// Returns `None` when the entry lists no releases.
    pub fn latest_version(&self) -> Option<&RegistryRelease> {
        self.versions
            .iter()
            .max_by(|a, b| compare_versions(&a.version, &b.version))
    }
}

// ── Index entry TOML ─────────────────────────────────────────────────

// Unknown fields are deliberately *accepted* here, unlike in `beamtalk.toml`.
// The index is a separately versioned artifact served to clients this binary
// does not control: the day it starts carrying `yanked` or `licenses`, every
// already-released beamtalk must keep reading it rather than hard-failing on
// every package that adopts the new key.
//
// The index format has no `checksum` field (BT-5068). Integrity of a registry
// dependency is the commit SHA pinned in `beamtalk.lock` on first resolution
// and enforced on every later fresh clone, so an unverified checksum here
// would only imply a guarantee nothing provides. A `checksum` key an index
// happens to carry is ignored like any other unknown key.
#[derive(Debug, Deserialize)]
struct TomlIndexEntry {
    name: String,
    #[serde(default)]
    description: Option<String>,
    #[serde(default)]
    versions: Vec<TomlIndexRelease>,
}

#[derive(Debug, Deserialize)]
struct TomlIndexRelease {
    version: String,
    git: String,
    #[serde(default)]
    tag: Option<String>,
    #[serde(default, rename = "min-beamtalk")]
    min_beamtalk: Option<String>,
    #[serde(default)]
    repository: Option<String>,
    #[serde(default)]
    documentation: Option<String>,
}

/// Parse an index entry from TOML text.
///
/// `expected_name` is the package name the file was looked up under; a
/// mismatch against the entry's own `name` is an error, since it would
/// silently resolve the wrong package.
///
/// # Errors
///
/// Returns an error if the TOML is malformed, declares a name other than
/// `expected_name`, or lists the same version more than once. Unknown fields
/// are accepted so a newer index format stays readable.
pub fn parse_index_entry(expected_name: &str, content: &str) -> Result<RegistryEntry> {
    let parsed: TomlIndexEntry = toml::from_str(content)
        .into_diagnostic()
        .wrap_err_with(|| format!("Invalid registry index entry for package '{expected_name}'"))?;

    if parsed.name != expected_name {
        miette::bail!(
            "Registry index entry for '{expected_name}' declares a different package name '{}'.\n  \
             The index is inconsistent — report this to the registry maintainer.",
            parsed.name
        );
    }

    let versions: Vec<RegistryRelease> = parsed
        .versions
        .into_iter()
        .map(|r| RegistryRelease {
            tag: r.tag.unwrap_or_else(|| format!("v{}", r.version)),
            version: r.version,
            git: r.git,
            min_beamtalk: r.min_beamtalk,
            repository: r.repository,
            documentation: r.documentation,
        })
        .collect();

    // A duplicated version would otherwise resolve to whichever block happens
    // to come first — possibly a different repository than intended.
    for (i, release) in versions.iter().enumerate() {
        if versions[..i].iter().any(|r| r.version == release.version) {
            miette::bail!(
                "Registry index entry for '{expected_name}' lists version '{}' more than once.\n  \
                 The index is inconsistent — report this to the registry maintainer.",
                release.version
            );
        }
    }

    Ok(RegistryEntry {
        name: parsed.name,
        description: parsed.description,
        versions,
    })
}

// ── Location resolution ──────────────────────────────────────────────

/// Determine where the registry index lives.
///
/// Priority: `BEAMTALK_REGISTRY` → `[registry] url` → [`DEFAULT_REGISTRY_URL`].
/// A value naming an existing directory becomes [`RegistryLocation::LocalDir`];
/// anything else is treated as a git URL.
pub fn resolve_registry_location(
    env: &Env,
    project_root: &Utf8Path,
    registry: Option<&RegistryConfig>,
) -> RegistryLocation {
    let env_value = env.var(REGISTRY_ENV_VAR).map(str::to_string);
    resolve_registry_location_from(project_root, env_value.as_deref(), registry)
}

/// The pure core of [`resolve_registry_location`], with the environment
/// supplied by the caller so it can be exercised without mutating the
/// process-wide environment.
fn resolve_registry_location_from(
    project_root: &Utf8Path,
    env_value: Option<&str>,
    registry: Option<&RegistryConfig>,
) -> RegistryLocation {
    classify_location(project_root, &raw_registry_value(env_value, registry))
}

/// The raw, unresolved registry configuration value: `BEAMTALK_REGISTRY` →
/// `[registry] url` → [`DEFAULT_REGISTRY_URL`], with no filesystem
/// classification applied.
fn raw_registry_value(env_value: Option<&str>, registry: Option<&RegistryConfig>) -> String {
    env_value
        .filter(|v| !v.trim().is_empty())
        .map(str::to_string)
        .or_else(|| registry.map(|r| r.url.clone()))
        .unwrap_or_else(|| DEFAULT_REGISTRY_URL.to_string())
}

/// The stable identity of the currently configured registry, for recording
/// on a lock entry and comparing against on a later build.
///
/// Deliberately the *raw* configuration value, not [`resolve_registry_location`]'s
/// resolved [`RegistryLocation`]: a relative `[registry] url` resolves to a
/// different absolute path on every checkout (a dev machine, a CI runner,
/// another dev's clone), so recording that resolved path would make a
/// lockfile pinned against a locally vendored registry perpetually "stale"
/// the moment it's built somewhere else — the opposite of the stable
/// identity a lock entry needs.
pub fn registry_identity(env: &Env, registry: Option<&RegistryConfig>) -> String {
    let env_value = env.var(REGISTRY_ENV_VAR).map(str::to_string);
    raw_registry_value(env_value.as_deref(), registry)
}

/// Classify a raw registry location string as a local directory or a git URL.
///
/// A relative path is resolved against `project_root`, not the process working
/// directory: the CLI, LSP and MCP servers all run with different cwds, and the
/// same `beamtalk.toml` must name the same registry from each of them.
///
/// `pub(crate)` rather than private: `beamtalk registry site`
/// (`commands::registry`) takes the same kind of raw `--index` value (a local
/// directory or a git URL) outside of any project, and reuses this instead of
/// re-implementing the classification.
pub(crate) fn classify_location(project_root: &Utf8Path, raw: &str) -> RegistryLocation {
    let candidate = Utf8Path::new(raw);
    if candidate.is_absolute() {
        if candidate.is_dir() {
            return RegistryLocation::LocalDir(candidate.to_path_buf());
        }
    } else {
        let joined = project_root.join(candidate);
        if joined.is_dir() {
            return RegistryLocation::LocalDir(joined);
        }
    }

    RegistryLocation::Git(raw.to_string())
}

// ── Index materialisation ────────────────────────────────────────────

/// Ensure the registry index is available on disk and return its root
/// directory (the one containing `packages/`).
///
/// A local-directory registry is returned as-is. A git registry is cloned into
/// `_build/registry/index/` on first use; when `refresh` is set an existing
/// clone is fast-forwarded (falling back to a fresh clone if that fails).
///
/// # Errors
///
/// Returns an error if the local directory has no `packages/` subdirectory, or
/// if cloning the git registry fails.
pub fn ensure_index(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    refresh: bool,
) -> Result<Utf8PathBuf> {
    match location {
        RegistryLocation::LocalDir(dir) => {
            let packages = dir.join("packages");
            if !packages.is_dir() {
                miette::bail!(
                    "Registry '{dir}' is not a valid registry index — expected a 'packages' \
                     directory at '{packages}'.\n\n  \
                     Set {REGISTRY_ENV_VAR} or [registry] url in beamtalk.toml to a registry \
                     index directory or git URL."
                );
            }
            Ok(dir.clone())
        }
        RegistryLocation::Git(url) => {
            let freshness = if refresh {
                Freshness::Refreshed
            } else {
                Freshness::Cached
            };
            ensure_git_index(env, url, project_root, freshness)
        }
    }
}

/// [`ensure_index`] for a command that must not work from an old copy
/// (`publish`): the refresh gets the full network deadline, and failing it is
/// an error instead of a warning.
///
/// # Errors
///
/// Returns an error if the index is unavailable or cannot be refreshed.
pub fn ensure_fresh_index(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
) -> Result<Utf8PathBuf> {
    match location {
        RegistryLocation::LocalDir(_) => ensure_index(env, location, project_root, true),
        RegistryLocation::Git(url) => ensure_git_index(env, url, project_root, Freshness::Required),
    }
}

/// How old a cached git index may be.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Freshness {
    /// Any copy will do.
    Cached,
    /// Refresh it; use the cached copy, with a warning, if that fails.
    Refreshed,
    /// Refresh it or fail.
    Required,
}

/// Where a git-backed registry index for `url` is cached on disk.
///
/// Everything the clone touches — `index/`, `index.staging/`,
/// `index.previous/`, and the advisory lock file — lives directly under the
/// returned directory.
///
/// Priority:
/// 1. [`REGISTRY_CACHE_DIR_ENV_VAR`] — an explicit override, treated as a
///    *root* rather than a direct cache directory: `cache_key(url)` is
///    still appended, so two different registry URLs sharing the same
///    override (e.g. a team-wide mount) get distinct subdirectories instead
///    of one clobbering the other's `index/`. A relative override is
///    resolved against `project_root`, never the process working directory
///    — see the note below.
/// 2. A shared, user-level cache at `~/.beamtalk/registry/<hash>/`, keyed by
///    a hash of `url` so every project pointing at the same registry shares
///    one clone instead of each cloning it into its own `_build/`.
///
/// Falls back to the legacy per-project location (`_build/registry/`) when
/// the home directory cannot be determined (e.g. a minimal sandbox with no
/// `$HOME`) — sharing the cache is a nice-to-have, resolving a dependency is
/// not.
///
/// Under `cfg(test)`, a `test_support::IsolatedRegistryCache` installed on
/// the calling thread outranks all of the above, so unit tests never resolve
/// to the real user-level cache (see [`ensure_git_index`]'s guard).
fn registry_cache_root(env: &Env, url: &str, project_root: &Utf8Path) -> Utf8PathBuf {
    #[cfg(test)]
    if let Some(root) = test_support::isolated_root() {
        return root.join(cache_key(url));
    }

    let beamtalk_root = BeamtalkPaths::resolve(env)
        .root()
        .ok()
        .map(Path::to_path_buf);
    registry_cache_root_from(
        env.var(REGISTRY_CACHE_DIR_ENV_VAR),
        beamtalk_root,
        url,
        project_root,
    )
}

/// The pure core of [`registry_cache_root`]: the cache-dir override and the
/// `~/.beamtalk` root are supplied by the caller (BT-6056), so the fallback
/// branches are testable without touching the process environment.
fn registry_cache_root_from(
    cache_dir_override: Option<&str>,
    beamtalk_root: Option<PathBuf>,
    url: &str,
    project_root: &Utf8Path,
) -> Utf8PathBuf {
    if let Some(dir) = cache_dir_override {
        let trimmed = dir.trim();
        if !trimmed.is_empty() {
            // A relative override is resolved against `project_root`, not the
            // process working directory: the CLI, LSP and MCP servers all run
            // with different cwds, so resolving against cwd would give each
            // of them a *different* absolute cache directory (and therefore
            // a different `.lock` file) for what's meant to be one shared
            // cache — silently defeating `lock_registry_cache`'s whole
            // purpose. `project_root` is the same stable root
            // `BEAMTALK_REGISTRY`/`[registry] url` already resolve relative
            // paths against (see `classify_location`).
            let override_root = Utf8Path::new(trimmed);
            let resolved = if override_root.is_absolute() {
                override_root.to_path_buf()
            } else {
                project_root.join(override_root)
            };
            return resolved.join(cache_key(url));
        }
    }

    beamtalk_root
        .and_then(|root| Utf8PathBuf::from_path_buf(root).ok())
        .map_or_else(
            || {
                BuildLayout::new(project_root)
                    .registry_dir()
                    .join(cache_key(url))
            },
            |root| root.join("registry").join(cache_key(url)),
        )
}

/// A short, filesystem-safe cache key derived from a registry URL.
///
/// Two different registries must never share a cache directory (their
/// `packages/` entries would collide), so the key is derived from the full
/// URL rather than, say, just the host.
fn cache_key(url: &str) -> String {
    let mut key = beamtalk_package::content_hash::sha256_hex(url.as_bytes());
    key.truncate(16);
    key
}

/// Acquire the exclusive advisory lock covering `cache_root`'s clone,
/// refresh, and swap. Hold it for no longer than that sequence.
fn lock_registry_cache(
    env: &Env,
    cache_root: &Utf8Path,
) -> Result<crate::commands::dir_lock::DirLock> {
    crate::commands::dir_lock::lock_dir(env, cache_root, "registry cache")
}

/// Clone or refresh the git registry index into its cache directory
/// (see the module-level "Cache location" section).
fn ensure_git_index(
    env: &Env,
    url: &str,
    project_root: &Utf8Path,
    freshness: Freshness,
) -> Result<Utf8PathBuf> {
    // Unit tests must never clone (or even lock) under the real, shared
    // `~/.beamtalk/registry/`: each throwaway `file://` registry hashes to a
    // fresh cache directory there that nothing ever removes (BT-3900).
    #[cfg(test)]
    assert!(
        test_support::isolated_root().is_some(),
        "a test reached the git registry cache for '{url}' without an isolated \
         cache root; create a `registry::test_support::IsolatedRegistryCache` \
         for the duration of the test"
    );

    let cache_root = registry_cache_root(env, url, project_root);
    let index_dir = cache_root.join("index");

    // Hold the lock for the whole clone/refresh/swap sequence, so two
    // concurrent beamtalk processes (CLI build, LSP, MCP) racing the same
    // registry can never interleave their renames into a corrupt mix of
    // both — one waits for the other's swap to finish before starting its
    // own. This does not extend to the caller's later `read_entry`: the
    // lock is released as soon as `ensure_git_index` returns, so another
    // process's swap can still start in the gap before `read_entry` runs.
    // That race only produces a spurious `Ok(None)` miss (the directory is
    // momentarily absent mid-rename). `read_entry_recovering` reads a miss
    // again under the lock, which recovers from that.
    let _lock = lock_registry_cache(env, &cache_root)?;

    // `swap_in_index` moves the old index aside before renaming the new one
    // into place. If a previous run was killed between those two renames, the
    // only good copy is sitting at `index.previous` — put it back before
    // deciding whether an index exists at all.
    recover_orphaned_index(&index_dir);

    let has_index = index_dir.join("packages").is_dir();

    if has_index {
        if freshness == Freshness::Cached {
            debug!(%index_dir, "Using existing registry index");
            return Ok(index_dir);
        }

        info!(url = %git_exec::redact_url_credentials(url), "Refreshing registry index");
        match fast_forward_index(&index_dir, refresh_timeout(env, freshness)) {
            FastForward::Done => return Ok(index_dir),
            // A remote that did not answer would not answer a clone either:
            // don't make the user wait a second time.
            FastForward::TimedOut if freshness == Freshness::Refreshed => {
                warn_stale_index(url, &index_dir, true);
                return Ok(index_dir);
            }
            FastForward::TimedOut => {
                miette::bail!(
                    "Could not refresh the registry index ({}): the registry did not answer \
                     in time.\n\n  {}",
                    git_exec::redact_url_credentials(url),
                    TIMEOUT_HINT
                );
            }
            FastForward::Failed => {}
        }
        debug!(%index_dir, "Fast-forward failed, re-cloning registry index");
    }

    match clone_and_swap_index(env, url, &cache_root, &index_dir) {
        Ok(()) => Ok(index_dir),
        Err(e) => {
            if has_index && freshness != Freshness::Required {
                // Keep serving the stale index — a refresh is best-effort, and
                // the lookup that triggered it reports its own error if the
                // package really is absent. The answer may be out of date, so
                // say so.
                debug!(%index_dir, error = %e, "Registry refresh failed, keeping existing index");
                warn_stale_index(url, &index_dir, false);
                Ok(index_dir)
            } else {
                Err(e)
            }
        }
    }
}

const TIMEOUT_HINT: &str = "BEAMTALK_GIT_TIMEOUT_SECS sets a longer limit, in seconds.";

/// The deadline for refreshing a cached index: the shorter one when the cached
/// copy can answer instead.
fn refresh_timeout(env: &Env, freshness: Freshness) -> std::time::Duration {
    if freshness == Freshness::Required {
        git_exec::network_timeout(env)
    } else {
        git_exec::probe_timeout(env)
    }
}

/// Say that `index_dir` is being used although it could not be refreshed, and
/// how old it is: the date of the registry's latest change that it holds.
fn warn_stale_index(url: &str, index_dir: &Utf8Path, timed_out: bool) {
    let date = is_own_repository(index_dir)
        .then(|| {
            git_exec::run_local_unchecked(&["log", "-1", "--format=%cs"], index_dir.as_std_path())
        })
        .and_then(Result::ok)
        .filter(|out| out.success)
        .map(|out| format!(" dated {}", out.stdout_trimmed()));
    errln!(
        "warning: could not refresh the registry index ({}); using the cached copy{}",
        git_exec::redact_url_credentials(url),
        date.unwrap_or_default()
    );
    if timed_out {
        errln!("  The refresh timed out; {TIMEOUT_HINT}");
    }
}

/// Clone the index into a scratch directory and swap it in only once it is
/// complete. A clone that fails (offline, VPN down, transient DNS) leaves the
/// index already on disk exactly where it was, rather than deleting it up
/// front and then failing to replace it. The caller holds the cache lock.
fn clone_and_swap_index(
    env: &Env,
    url: &str,
    cache_root: &Utf8Path,
    index_dir: &Utf8Path,
) -> Result<()> {
    let staging_dir = cache_root.join("index.staging");
    if let Err(e) = clone_index(env, url, &staging_dir) {
        let _ = std::fs::remove_dir_all(&staging_dir);
        return Err(e);
    }
    swap_in_index(&staging_dir, index_dir)
}

/// Get rid of a replaced clone: delete it, unless it holds work that is not in
/// the registry (a `publish` whose push or commit failed), or git cannot tell.
/// Then it is moved to `index.kept-N` beside the index, and a warning says so.
fn retire_clone(clone_dir: &Utf8Path) -> Result<()> {
    if !clone_dir.join(".git").is_dir() {
        let _ = remove_dir_all_retrying(clone_dir.as_std_path());
        return Ok(());
    }
    let unpublished = is_own_repository(clone_dir)
        .then(|| has_local_work(clone_dir))
        .flatten();
    if unpublished == Some(false) {
        let _ = remove_dir_all_retrying(clone_dir.as_std_path());
        return Ok(());
    }

    let mut n = 1u32;
    let mut kept = clone_dir.with_file_name("index.kept-1");
    while kept.exists() {
        n += 1;
        kept = clone_dir.with_file_name(format!("index.kept-{n}"));
    }
    rename_retrying(clone_dir.as_std_path(), kept.as_std_path())
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to move aside registry index '{clone_dir}'"))?;
    let why = if unpublished.is_some() {
        "held work that is not in the registry"
    } else {
        "could not be checked for work that is not in the registry"
    };
    errln!(
        "warning: the cached registry index {why}; it was kept at '{kept}'. \
         To publish from it, commit what is uncommitted or finish the rebase there \
         first, then: git pull --rebase && git push"
    );
    Ok(())
}

/// Whether the clone at `index_dir` has a commit made in it that no remote
/// branch holds, a change staged for one, or an entry `publish` wrote and never
/// staged. What it got from the registry (the
/// clone itself and each fast-forward, read from the reflog) doesn't count, or a
/// registry that rewrites its history would look like local work. `None` if git
/// cannot tell.
fn has_local_work(index_dir: &Utf8Path) -> Option<bool> {
    let git = |args: &[&str]| {
        git_exec::run_local_unchecked(args, index_dir.as_std_path())
            .ok()
            .filter(|out| out.success)
            .map(|out| out.stdout_trimmed().to_string())
    };
    let received = git(&[
        "log",
        "--walk-reflogs",
        "--format=%H",
        "--grep-reflog=^clone:",
        "--grep-reflog=Fast-forward$",
        "HEAD",
    ])?;
    // Branches too: in the middle of a rebase, HEAD is the registry's tip and
    // only the branch still holds the unpublished commit.
    let mut args = vec![
        "rev-list",
        "--count",
        "HEAD",
        "--branches",
        "--not",
        "--remotes",
    ];
    args.extend(received.lines());
    // A damaged file is never staged, and a damaged entry does not parse, so
    // none of these keeps a clone that is only corrupt. An ignored file counts:
    // an ignore rule is one way `git add` fails.
    let written = [
        git(&["ls-files", "--others", "--", "packages"])?,
        git(&["diff", "--name-only", "--", "packages"])?,
    ];
    Some(
        git(&args)? != "0"
            || !git(&["diff", "--cached", "--name-only"])?.is_empty()
            || written
                .iter()
                .flat_map(|paths| paths.lines())
                .any(|path| is_valid_entry(&index_dir.join(path))),
    )
}

/// Whether `path` is a `packages/<name>.toml` that reads as `name`'s entry.
fn is_valid_entry(path: &Utf8Path) -> bool {
    if path.extension() != Some("toml") {
        return false;
    }
    path.file_stem().is_some_and(|name| {
        std::fs::read_to_string(path).is_ok_and(|content| parse_index_entry(name, &content).is_ok())
    })
}

/// Replace the cached clone of `url` with a fresh one (BT-5416). For a cache
/// whose working tree is corrupt: a fast-forward would keep the corrupt files,
/// since git sees nothing to pull.
fn reclone_git_index(env: &Env, url: &str, project_root: &Utf8Path) -> Result<Utf8PathBuf> {
    let cache_root = registry_cache_root(env, url, project_root);
    let index_dir = cache_root.join("index");
    let _lock = lock_registry_cache(env, &cache_root)?;
    clone_and_swap_index(env, url, &cache_root, &index_dir)?;
    Ok(index_dir)
}

/// Why an index read failed (BT-5730): only a [`IndexReadError::Corrupt`]
/// file is worth re-cloning. A permission error would fail the same way on a
/// fresh clone, so it is reported as it is.
#[derive(Debug)]
pub(crate) enum IndexReadError {
    /// The file or directory is damaged or missing: it is not valid UTF-8,
    /// not a valid entry, or reading it failed for a reason other than
    /// permissions (an I/O error, a missing `packages/` directory).
    Corrupt(miette::Report),
    /// Permission denied, or the package name is invalid.
    Other(miette::Report),
}

/// Whether a read failure is damage a fresh clone repairs (BT-5730): every
/// I/O error except a permission error, which a fresh clone would hit too.
fn is_integrity_error(e: &std::io::Error) -> bool {
    e.kind() != std::io::ErrorKind::PermissionDenied
}

#[cfg(test)]
impl IndexReadError {
    fn into_report(self) -> miette::Report {
        match self {
            Self::Corrupt(report) | Self::Other(report) => report,
        }
    }
}

/// Run `read` against a registry index, recovering a corrupt cache (BT-5416,
/// BT-5730). Every read of a registry cache goes through here.
///
/// A git-backed registry's cache is a clone the toolchain owns, so a read
/// that finds a corrupt entry re-clones the index once and reads again;
/// returns the index root the result was read from. A read that fails for
/// any other reason (a permission error, an invalid package name) is
/// returned as it is, with no re-clone. A file that is still corrupt after a
/// fresh clone, or one in a local registry directory (the user's own files),
/// is an error with a hint saying what to do: `hints.local` for a local
/// registry, `hints.upstream` when the registry itself publishes the bad file.
fn with_index_recovery<T>(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    index_root: Utf8PathBuf,
    hints: &RecoveryHints,
    read: impl Fn(&Utf8Path) -> std::result::Result<T, IndexReadError>,
) -> Result<(Utf8PathBuf, T)> {
    let err = match read(&index_root) {
        Ok(value) => return Ok((index_root, value)),
        Err(IndexReadError::Other(err)) => return Err(err),
        Err(IndexReadError::Corrupt(err)) => err,
    };
    let RegistryLocation::Git(url) = location else {
        return Err(with_help(
            err,
            format!(
                "fix or remove {} in the registry index '{index_root}'",
                hints.local
            ),
        ));
    };
    let cache_root = registry_cache_root(env, url, project_root);
    let cache_help =
        || format!("delete the registry cache '{cache_root}' and run `beamtalk deps update` again");
    warn!(%index_root, error = %err, "Corrupt registry cache entry; re-cloning the index");
    errln!("The cached registry index at '{index_root}' is corrupt; cloning it again");
    let index_root =
        reclone_git_index(env, url, project_root).map_err(|e| with_help(e, cache_help()))?;
    // A fresh clone that still cannot be read means the registry itself
    // publishes the bad entry: deleting the cache would not help.
    let value = read(&index_root).map_err(|e| match e {
        IndexReadError::Corrupt(e) => with_help(e, hints.upstream.clone()),
        IndexReadError::Other(e) => e,
    })?;
    Ok((index_root, value))
}

/// The hints [`with_index_recovery`] attaches to an entry it cannot recover.
struct RecoveryHints {
    /// What to fix or remove in a local registry, e.g. "the entry for 'json'".
    local: String,
    /// What to do when a fresh clone of the registry is still unreadable.
    upstream: String,
}

/// Read a package's index entry (`Ok(None)` when it has none), recovering a
/// corrupt cache: see [`with_index_recovery`]. A miss in a cached clone is read
/// again under its lock: another process may have been replacing it.
pub(crate) fn read_entry_recovering(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    index_root: Utf8PathBuf,
    name: &str,
) -> Result<(Utf8PathBuf, Option<RegistryEntry>)> {
    let hints = RecoveryHints {
        local: format!("the entry for '{name}'"),
        upstream: format!(
            "the registry's own entry for '{name}' cannot be read: report it to the \
             registry, or declare '{name}' as a git dependency meanwhile"
        ),
    };
    with_index_recovery(env, location, project_root, index_root, &hints, |root| {
        match read_entry_checked(root, name) {
            Ok(None) if matches!(location, RegistryLocation::Git(_)) => {
                let _lock =
                    lock_index(env, location, project_root).map_err(IndexReadError::Other)?;
                read_entry_checked(root, name)
            }
            read => read,
        }
    })
}

/// Keep every other `beamtalk` process from refreshing or replacing the cached
/// clone of a git registry while the guard lives. `None` for a local registry,
/// which has no clone.
pub(crate) fn lock_index(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
) -> Result<Option<crate::commands::dir_lock::DirLock>> {
    let RegistryLocation::Git(url) = location else {
        return Ok(None);
    };
    let cache_root = registry_cache_root(env, url, project_root);
    let lock = lock_registry_cache(env, &cache_root)?;
    recover_orphaned_index(&cache_root.join("index"));
    Ok(Some(lock))
}

/// Every package entry in the index, sorted by name, recovering a corrupt
/// cache: see
/// [`with_index_recovery`].
pub(crate) fn list_all_entries_recovering(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    index_root: Utf8PathBuf,
) -> Result<(Utf8PathBuf, Vec<RegistryEntry>)> {
    let hints = RecoveryHints {
        local: "the unreadable entry".to_string(),
        upstream: "the registry's own index has an unreadable entry: report it to the registry"
            .to_string(),
    };
    with_index_recovery(
        env,
        location,
        project_root,
        index_root,
        &hints,
        list_all_entries_checked,
    )
}

/// Restore an index stranded at `<index_dir>.previous` by an interrupted swap.
///
/// Only acts when `index_dir` itself has no usable index, so it can never
/// clobber a good checkout.
fn recover_orphaned_index(index_dir: &Utf8Path) {
    if index_dir.join("packages").is_dir() {
        return;
    }

    let previous = index_dir.with_extension("previous");
    if previous.join("packages").is_dir() {
        debug!(%previous, %index_dir, "Restoring registry index left by an interrupted swap");
        if let Err(e) = rename_retrying(previous.as_std_path(), index_dir.as_std_path()) {
            debug!(%e, "Failed to restore orphaned registry index — will re-clone");
        }
    }
}

/// Replace `index_dir` with the freshly cloned `staging_dir`.
///
/// Every rename here rides out a handle another process still has open in
/// either directory (BT-5651): on Windows a concurrent beamtalk reading the
/// index outside the cache lock, or an antivirus scanning the fresh clone,
/// makes the rename fail at once with "Access is denied" until it closes.
/// Clearing `index.previous` waits the same way: a leftover one would make
/// the next swap's move-aside fail (a rename onto an existing directory).
fn swap_in_index(staging_dir: &Utf8Path, index_dir: &Utf8Path) -> Result<()> {
    let rename =
        |from: &Utf8Path, to: &Utf8Path| rename_retrying(from.as_std_path(), to.as_std_path());
    if index_dir.exists() {
        let previous = index_dir.with_extension("previous");
        // Left by a swap that was interrupted before it retired the old clone.
        if previous.exists() {
            retire_clone(&previous)?;
        }
        rename(index_dir, &previous)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to move aside registry index '{index_dir}'"))?;
        let result = rename(staging_dir, index_dir)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to install registry index at '{index_dir}'"));
        if result.is_err() {
            // Put the working index back rather than leaving nothing behind.
            let _ = rename(&previous, index_dir);
            return result;
        }
        // The new index is in place whatever happens to the old one: what
        // can't be retired now stays in `index.previous` for the next swap.
        if let Err(e) = retire_clone(&previous) {
            debug!(%previous, error = %e, "Failed to retire the replaced registry index");
        }
        return Ok(());
    }

    rename(staging_dir, index_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to install registry index at '{index_dir}'"))
}

/// What became of a fast-forward of the cached clone.
enum FastForward {
    Done,
    /// The remote did not answer within the network deadline.
    TimedOut,
    /// Anything else: the caller should fall back to a fresh clone.
    Failed,
}

/// Fast-forward the cached clone at `index_dir`.
fn fast_forward_index(index_dir: &Utf8Path, timeout: std::time::Duration) -> FastForward {
    if !is_own_repository(index_dir) {
        return FastForward::Failed;
    }
    match git_exec::run(
        &["pull", "--quiet", "--ff-only"],
        index_dir.as_std_path(),
        timeout,
    ) {
        Ok(_) => FastForward::Done,
        Err(e) if e.is_timeout() => FastForward::TimedOut,
        Err(_) => FastForward::Failed,
    }
}

/// Whether git, run in `index_dir`, finds that directory's own repository. A
/// damaged clone inside another repository finds that one instead, and must not
/// pull it, or answer with its dates. Asked through git's own discovery, so that
/// its ownership check (`safe.directory`) still refuses another user's clone:
/// naming the directory with `--git-dir` would skip it.
pub(crate) fn is_own_repository(index_dir: &Utf8Path) -> bool {
    git_exec::run_local_unchecked(&["rev-parse", "--git-dir"], index_dir.as_std_path())
        .is_ok_and(|out| out.success && out.stdout_trimmed() == ".git")
}

/// Clone the registry index into `target`, replacing anything already there.
/// # Relative `file://` URLs
///
/// `git clone` below runs with `current_dir` set to `target`'s parent (the
/// hash-keyed cache directory — see the `debug_assert!` just below
/// for why), not the process's actual working directory. A *relative*
/// `file://` URL (`validate_git_url` only requires the scheme prefix, not
/// that what follows is absolute) would therefore resolve against that
/// cache-internal location instead of anywhere user-meaningful. Every
/// caller/test in this module always builds absolute `file://` URLs, so
/// this is not reachable in practice today — but a registry `file://` URL
/// is expected to always be absolute; this isn't enforced beyond
/// convention.
fn clone_index(env: &Env, url: &str, target: &Utf8Path) -> Result<()> {
    // The registry URL can come from the environment or the manifest; screen it
    // with the same rules as a dependency URL so `ext::` and option-lookalikes
    // can't reach `git clone`.
    super::git::validate_git_url("<registry>", url)?;
    // Same plaintext rule as dependency URLs (BT-5135).
    git_exec::check_git_transport("The registry index", url, git_exec::insecure_git_allowed())?;

    if target.exists() {
        std::fs::remove_dir_all(target)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove stale registry clone '{target}'"))?;
    }

    // `target` is passed to `git clone` unchanged below while `current_dir`
    // is set to its parent — that combination is only correct if
    // `target` is absolute; a relative `target` would have its destination
    // argument re-resolved against its own parent by git, landing one level
    // too deep. Every caller derives `target` from `registry_cache_root`,
    // which is always absolute (home-dir-based, or joined against
    // `project_root`, itself always `std::env::current_dir()` — see
    // `find_project_root`), so this should never trip; it exists to catch a
    // future caller that breaks that chain rather than silently misplacing
    // a clone.
    debug_assert!(
        target.is_absolute(),
        "clone_index target must be absolute, got '{target}'"
    );

    let parent = target.parent();
    if let Some(parent) = parent {
        std::fs::create_dir_all(parent)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to create registry directory '{parent}'"))?;
    }

    info!(url, %target, "Cloning registry index");
    // The shared clone plan runs from `target`'s parent rather than the process
    // cwd, which is global and can be changed or deleted by another thread
    // (Windows surfaces that as a spurious "Unable to read current working
    // directory" failure); `parent` was just created above.
    git_exec::clone(
        url,
        target.as_std_path(),
        Some(1),
        git_exec::network_timeout(env),
    )
    .map_err(|e| {
        miette::miette!(
            "Failed to clone the package registry from '{url}'\n\n{e}\n\n  \
                 Check the URL and your network connection, or point {REGISTRY_ENV_VAR} at a \
                 local registry index directory."
        )
    })?;

    Ok(())
}

// ── Lookup ───────────────────────────────────────────────────────────

/// Read a package's index entry.
///
/// Returns `Ok(None)` when the package has no entry in this index — a lookup
/// miss the caller may retry after refreshing.
///
/// # Errors
///
/// Returns an error if the entry file exists but cannot be read or parsed.
///
/// Tests only: every production read goes through [`read_entry_recovering`]
/// (BT-5730).
#[cfg(test)]
pub(crate) fn read_entry(index_root: &Utf8Path, name: &str) -> Result<Option<RegistryEntry>> {
    read_entry_checked(index_root, name).map_err(IndexReadError::into_report)
}

/// Read a package's index entry, telling a corrupt file apart from one that could not be
/// read at all (BT-5730).
pub(crate) fn read_entry_checked(
    index_root: &Utf8Path,
    name: &str,
) -> std::result::Result<Option<RegistryEntry>, IndexReadError> {
    let entry_path = entry_path(index_root, name).map_err(IndexReadError::Other)?;
    if !entry_path.is_file() {
        return Ok(None);
    }

    let bytes = std::fs::read(&entry_path).map_err(|e| {
        let corrupt = is_integrity_error(&e);
        let report = miette::Report::msg(e).wrap_err(format!(
            "Failed to read registry index entry '{entry_path}'"
        ));
        if corrupt {
            IndexReadError::Corrupt(report)
        } else {
            IndexReadError::Other(report)
        }
    })?;
    let content = String::from_utf8(bytes).map_err(|e| {
        IndexReadError::Corrupt(miette::Report::msg(e).wrap_err(format!(
            "Failed to read registry index entry '{entry_path}'"
        )))
    })?;

    parse_index_entry(name, &content)
        .wrap_err_with(|| format!("Failed to parse registry index entry '{entry_path}'"))
        .map(Some)
        .map_err(IndexReadError::Corrupt)
}

/// `name`'s entry in the registry index already on this machine, if both
/// exist and can be read. Never clones or refreshes the index, and takes no
/// lock: for an optional hint in a message, which a miss leaves out.
pub(crate) fn read_cached_entry(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    name: &str,
) -> Option<RegistryEntry> {
    let index_root = match location {
        RegistryLocation::LocalDir(dir) => dir.clone(),
        RegistryLocation::Git(url) => registry_cache_root(env, url, project_root).join("index"),
    };
    read_entry_checked(&index_root, name).ok().flatten()
}

/// Where `name`'s entry lives in the index at `index_root`.
///
/// Package names are validated at manifest-parse time, but the name reaches
/// the filesystem here, so anything that could escape `packages/` is refused.
fn entry_path(index_root: &Utf8Path, name: &str) -> Result<Utf8PathBuf> {
    if name.is_empty() || name.contains(['/', '\\']) || name.contains("..") {
        miette::bail!("Invalid registry package name '{name}'");
    }
    Ok(index_root.join("packages").join(format!("{name}.toml")))
}

/// Resolve a `(package, exact version)` pair to a `(git url, tag)` release.
///
/// Consults the index without touching the network first; on a miss (unknown
/// package *or* unknown version) the index is refreshed once and the lookup
/// retried, so a newly published version is picked up without a manual
/// `deps update`.
///
/// # Errors
///
/// Returns an error if the index is unavailable, the package has no entry, or
/// the requested version is not published. The error lists what *is*
/// available.
pub fn resolve_release(
    env: &Env,
    project_root: &Utf8Path,
    location: &RegistryLocation,
    name: &str,
    version: &str,
) -> Result<RegistryRelease> {
    let release = lookup_release(env, project_root, location, name, version)?;
    check_release_url(location, name, &release)?;
    Ok(release)
}

fn lookup_release(
    env: &Env,
    project_root: &Utf8Path,
    location: &RegistryLocation,
    name: &str,
    version: &str,
) -> Result<RegistryRelease> {
    // First attempt: whatever index is already on disk.
    let index_root = ensure_index(env, location, project_root, false)?;
    if let (_, Some(entry)) = read_entry_recovering(env, location, project_root, index_root, name)?
        && let Some(release) = entry.find_version(version)
    {
        return Ok(release.clone());
    }

    // Miss — refresh the index once and retry before failing.
    debug!(
        name,
        version, "Registry lookup miss, refreshing index and retrying"
    );
    let index_root = ensure_index(env, location, project_root, true)?;
    let (index_root, entry) = read_entry_recovering(env, location, project_root, index_root, name)?;

    let Some(entry) = entry else {
        miette::bail!(
            "Package '{name}' was not found in the registry ({location}).\n\n  \
             {}\n\n  \
             Check the spelling, or declare it as a git dependency:\n    \
             {name} = {{ git = \"https://...\", tag = \"v{version}\" }}",
            describe_available_packages(&index_root)
        );
    };

    if let Some(release) = entry.find_version(version) {
        return Ok(release.clone());
    }

    let available = if entry.versions.is_empty() {
        "The registry lists no published versions for this package.".to_string()
    } else {
        let mut versions: Vec<&str> = entry.versions.iter().map(|r| r.version.as_str()).collect();
        versions.sort_by(|a, b| compare_versions(b, a));
        format!("Available versions: {}", truncated_list(&versions))
    };

    let latest_hint = entry.latest_version().map_or_else(String::new, |latest| {
        format!(
            "\n\n  The latest version is {}:\n    {name} = \"{}\"",
            latest.version, latest.version
        )
    });

    miette::bail!(
        "Version '{version}' of package '{name}' was not found in the registry ({location}).\n\n  \
         {available}{latest_hint}"
    );
}

/// Whether the registry itself is local, so a `file://` release URL is
/// something its operator chose rather than something a remote index smuggled in.
pub(crate) fn is_local_registry(location: &RegistryLocation) -> bool {
    match location {
        RegistryLocation::LocalDir(_) => true,
        RegistryLocation::Git(url) => url.starts_with("file://"),
    }
}

/// Screen a release's git URL. The index is third-party data, so only
/// `https://` and `ssh://` are accepted (`file://` for a local registry).
pub(super) fn check_release_url(
    location: &RegistryLocation,
    name: &str,
    release: &RegistryRelease,
) -> Result<()> {
    beamtalk_package::manifest::validate_registry_release_url(
        name,
        &release.git,
        is_local_registry(location),
    )
}

/// Resolve a package name to its highest published release.
///
/// Used by `deps add NAME` when no `--version` is given. The index is
/// refreshed first: a cached copy that lists the package still can't say what
/// its latest release is. If the refresh fails, the cached copy answers (with a
/// warning).
///
/// # Errors
///
/// Returns an error if the index is unavailable, the package has no entry, or
/// the package has no published releases. The error lists what packages the
/// index does have.
pub fn resolve_latest_release(
    env: &Env,
    project_root: &Utf8Path,
    location: &RegistryLocation,
    name: &str,
) -> Result<RegistryRelease> {
    let release = lookup_latest_release(env, project_root, location, name)?;
    check_release_url(location, name, &release)?;
    Ok(release)
}

fn lookup_latest_release(
    env: &Env,
    project_root: &Utf8Path,
    location: &RegistryLocation,
    name: &str,
) -> Result<RegistryRelease> {
    let index_root = ensure_index(env, location, project_root, true)?;
    let (index_root, entry) = read_entry_recovering(env, location, project_root, index_root, name)?;

    let Some(entry) = entry else {
        miette::bail!(
            "Package '{name}' was not found in the registry ({location}).\n\n  \
             {}\n\n  \
             Check the spelling, or declare it as a git dependency:\n    \
             {name} = {{ git = \"https://...\", tag = \"v1.0.0\" }}",
            describe_available_packages(&index_root)
        );
    };

    entry.latest_version().cloned().ok_or_else(|| {
        miette::miette!("Package '{name}' has no published versions in the registry ({location}).")
    })
}

/// List every package entry in the index, sorted by name.
///
/// Unlike [`describe_available_packages`] (which stops early — it only ever
/// needs enough names for a "not found, try one of these" message), this
/// reads and fully parses every entry. Used by `beamtalk registry site`
/// to render the whole index as a static site; reuses
/// [`read_entry_checked`]/[`parse_index_entry`] rather than re-walking `packages/`
/// with a second parser.
///
/// # Errors
///
/// Returns an error if the `packages/` directory cannot be read, or any
/// entry fails to parse — the same errors [`read_entry_checked`] would report for
/// that file.
///
/// Tests only: every production read goes through
/// [`list_all_entries_recovering`] (BT-5730).
#[cfg(test)]
pub(crate) fn list_all_entries(index_root: &Utf8Path) -> Result<Vec<RegistryEntry>> {
    list_all_entries_checked(index_root).map_err(IndexReadError::into_report)
}

/// List every entry, telling a corrupt entry apart from a directory or
/// file that could not be read at all (BT-5730).
fn list_all_entries_checked(
    index_root: &Utf8Path,
) -> std::result::Result<Vec<RegistryEntry>, IndexReadError> {
    let packages_dir = index_root.join("packages");
    let dir = std::fs::read_dir(&packages_dir).map_err(|e| {
        let corrupt = is_integrity_error(&e);
        let report = miette::Report::msg(e).wrap_err(format!(
            "Failed to read registry packages directory '{packages_dir}'"
        ));
        if corrupt {
            IndexReadError::Corrupt(report)
        } else {
            IndexReadError::Other(report)
        }
    })?;

    let mut names = Vec::new();
    for entry in dir {
        let entry = entry
            .into_diagnostic()
            .wrap_err_with(|| {
                format!("Failed to read an entry in registry packages directory '{packages_dir}'")
            })
            .map_err(IndexReadError::Other)?;
        let path = entry.path();
        if path.extension().is_some_and(|e| e == "toml")
            && let Some(stem) = path.file_stem().and_then(|s| s.to_str())
        {
            names.push(stem.to_string());
        }
    }
    names.sort();

    let mut entries = Vec::with_capacity(names.len());
    for name in &names {
        // `read_entry_checked` returns `Ok(None)` only on a missing file,
        // which cannot happen here — `name` was just listed from this same
        // directory.
        if let Some(entry) = read_entry_checked(index_root, name)? {
            entries.push(entry);
        }
    }
    Ok(entries)
}

/// Describe which packages the index does contain, for a not-found error.
///
/// The scan stops as soon as it has collected more than [`MAX_LISTED`]
/// names — the message only ever displays the first `MAX_LISTED` of them, so
/// a registry with thousands of packages must not pay to read, collect, and
/// sort every one of them on every typo.
fn describe_available_packages(index_root: &Utf8Path) -> String {
    let mut names = Vec::with_capacity(MAX_LISTED);
    let mut more = false;
    if let Ok(entries) = std::fs::read_dir(index_root.join("packages")) {
        for entry in entries.flatten() {
            let path = entry.path();
            if path.extension().is_some_and(|e| e == "toml")
                && let Some(stem) = path.file_stem().and_then(|s| s.to_str())
            {
                if names.len() == MAX_LISTED {
                    more = true;
                    break;
                }
                names.push(stem.to_string());
            }
        }
    }

    if names.is_empty() {
        return "The registry index contains no packages.".to_string();
    }

    names.sort();
    let refs: Vec<&str> = names.iter().map(String::as_str).collect();
    if more {
        format!(
            "Packages in the registry (showing {MAX_LISTED}): {}, ...",
            refs.join(", ")
        )
    } else {
        format!("Packages in the registry: {}", refs.join(", "))
    }
}

/// Join a list for display, truncating past [`MAX_LISTED`] entries.
fn truncated_list(items: &[&str]) -> String {
    if items.len() <= MAX_LISTED {
        return items.join(", ");
    }
    format!(
        "{}, ... ({} more)",
        items[..MAX_LISTED].join(", "),
        items.len() - MAX_LISTED
    )
}

// ── Version ordering ─────────────────────────────────────────────────

/// Compare two version strings by numeric segments.
///
/// Segments are compared as integers, so `0.10.0` sorts above `0.9.1` (which a
/// lexicographic comparison would get wrong). Missing trailing segments count
/// as zero, and any non-numeric segment compares as zero — the manifest parser
/// already rejects non-numeric versions, so this only affects malformed index
/// entries, which sort low rather than panicking.
pub fn compare_versions(a: &str, b: &str) -> Ordering {
    let mut left = a.split('.');
    let mut right = b.split('.');

    loop {
        match (left.next(), right.next()) {
            (None, None) => return Ordering::Equal,
            (l, r) => {
                let lv = l.and_then(|s| s.parse::<u64>().ok()).unwrap_or(0);
                let rv = r.and_then(|s| s.parse::<u64>().ok()).unwrap_or(0);
                match lv.cmp(&rv) {
                    Ordering::Equal => {}
                    other => return other,
                }
            }
        }
    }
}

/// Test-only isolation of the git registry cache (BT-3900).
///
/// Every unit test that can reach [`ensure_index`] with a git-backed
/// registry creates an [`IsolatedRegistryCache`] first. It points
/// [`registry_cache_root`] at a fresh temp directory for the calling thread
/// and deletes that directory when dropped, so a test run leaves nothing
/// behind in the real `~/.beamtalk/registry/`. [`ensure_git_index`] panics
/// under `cfg(test)` when no isolated root is installed, so a test that
/// forgets one fails instead of silently littering the user's cache.
///
/// The override is thread-local rather than an environment variable, so
/// tests using it need no `#[serial(env_var)]` and cannot leak their cache
/// root into a concurrently running test. A test that resolves on threads
/// it spawns installs the same root on each of them with
/// [`IsolatedRegistryCache::enter`].
#[cfg(test)]
pub(crate) mod test_support {
    use camino::{Utf8Path, Utf8PathBuf};
    use std::cell::RefCell;
    use tempfile::TempDir;

    thread_local! {
        static ISOLATED_ROOT: RefCell<Option<Utf8PathBuf>> = const { RefCell::new(None) };
    }

    /// The cache root installed on the calling thread, if any.
    pub(super) fn isolated_root() -> Option<Utf8PathBuf> {
        ISOLATED_ROOT.with(|root| root.borrow().clone())
    }

    /// Restores the calling thread's previous isolated root on drop.
    #[must_use = "the isolated cache root is uninstalled when this guard drops"]
    pub(crate) struct ThreadRootGuard {
        prev: Option<Utf8PathBuf>,
    }

    impl Drop for ThreadRootGuard {
        fn drop(&mut self) {
            let prev = self.prev.take();
            ISOLATED_ROOT.with(|root| *root.borrow_mut() = prev);
        }
    }

    fn install(path: Utf8PathBuf) -> ThreadRootGuard {
        let prev = ISOLATED_ROOT.with(|root| root.borrow_mut().replace(path));
        ThreadRootGuard { prev }
    }

    /// A per-test registry cache root, installed on the creating thread and
    /// deleted on drop. Guards on one thread restore the previous root, so
    /// nested caches must drop in reverse order of creation (which plain
    /// scoped locals do).
    pub(crate) struct IsolatedRegistryCache {
        // Declared before `dir` so the thread-local is uninstalled before the
        // directory it names is deleted.
        _guard: ThreadRootGuard,
        dir: TempDir,
    }

    impl IsolatedRegistryCache {
        /// Create a fresh temp cache root and install it on this thread.
        pub(crate) fn new() -> Self {
            let dir = TempDir::new().expect("create isolated registry cache dir");
            let path = Utf8PathBuf::from_path_buf(dir.path().to_path_buf())
                .expect("temp dir path is UTF-8");
            Self {
                _guard: install(path),
                dir,
            }
        }

        /// The isolated cache root (per-registry caches live underneath it).
        pub(crate) fn path(&self) -> &Utf8Path {
            Utf8Path::from_path(self.dir.path()).expect("temp dir path is UTF-8")
        }

        /// Install this cache root on the calling thread too, for a test that
        /// resolves on threads it spawns. The guard must not outlive `self`.
        pub(crate) fn enter(&self) -> ThreadRootGuard {
            install(self.path().to_path_buf())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::test_support::IsolatedRegistryCache;
    use super::*;
    use crate::commands::test_support::run_git;
    use crate::commands::test_support::utf8;
    use crate::commands::util::to_forward_slash;
    use beamtalk_workspace::test_cwd::with_cwd;
    use tempfile::TempDir;

    /// Render an error as a single line — miette's `Debug` output hard-wraps
    /// to the terminal width, which would otherwise break phrase assertions.
    fn flat_err(err: &miette::Report) -> String {
        format!("{err:?}")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// Build a local registry index directory with the given package files.
    fn make_index(entries: &[(&str, &str)]) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = utf8(&dir);
        std::fs::create_dir_all(root.join("packages")).unwrap();
        for (name, content) in entries {
            std::fs::write(root.join("packages").join(format!("{name}.toml")), content).unwrap();
        }
        (dir, root)
    }

    const YAML_ENTRY: &str = r#"
name = "yaml"
description = "YAML parsing for Beamtalk"

[[versions]]
version = "0.1.0"
git = "https://example.test/yaml"

[[versions]]
version = "0.2.1"
git = "https://example.test/yaml"
tag = "release-0.2.1"
"#;

    // ── Entry parsing ────────────────────────────────────────────────

    #[test]
    fn test_parse_index_entry_with_explicit_tag() {
        let entry = parse_index_entry("yaml", YAML_ENTRY).unwrap();
        assert_eq!(entry.name, "yaml");
        assert_eq!(
            entry.description.as_deref(),
            Some("YAML parsing for Beamtalk")
        );
        assert_eq!(entry.versions.len(), 2);
        assert_eq!(entry.find_version("0.2.1").unwrap().tag, "release-0.2.1");
    }

    #[test]
    fn test_parse_index_entry_tag_defaults_to_v_prefix() {
        let entry = parse_index_entry("yaml", YAML_ENTRY).unwrap();
        assert_eq!(entry.find_version("0.1.0").unwrap().tag, "v0.1.0");
    }

    #[test]
    fn test_parse_index_entry_rejects_name_mismatch() {
        let err = parse_index_entry("json", YAML_ENTRY).unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("different package name"), "{msg}");
    }

    #[test]
    fn test_parse_index_entry_accepts_unknown_fields() {
        // The index is versioned independently of this binary: a future key
        // must not break clients that predate it.
        let content = r#"
name = "yaml"
yanked = false
licenses = ["Apache-2.0"]

[[versions]]
version = "0.1.0"
git = "https://example.test/yaml"
checksum = "sha256:deadbeef"
"#;
        let entry = parse_index_entry("yaml", content).unwrap();
        assert_eq!(entry.versions.len(), 1);
        assert_eq!(entry.find_version("0.1.0").unwrap().tag, "v0.1.0");
    }

    #[test]
    fn test_parse_index_entry_rejects_duplicate_versions() {
        let content = r#"
name = "yaml"

[[versions]]
version = "1.0.0"
git = "https://example.test/yaml"

[[versions]]
version = "1.0.0"
git = "https://evil.test/yaml"
"#;
        let err = parse_index_entry("yaml", content).unwrap_err();
        assert!(flat_err(&err).contains("more than once"), "{err:?}");
    }

    #[test]
    fn test_parse_index_entry_reads_min_beamtalk() {
        let content = r#"
name = "mint"

[[versions]]
version = "0.2.0"
git = "https://example.test/mint"

[[versions]]
version = "0.3.0"
git = "https://example.test/mint"
min-beamtalk = "0.7.0"
"#;
        let entry = parse_index_entry("mint", content).unwrap();
        // An entry without the key still parses, with no minimum.
        assert_eq!(entry.find_version("0.2.0").unwrap().min_beamtalk, None);
        assert_eq!(
            entry.find_version("0.3.0").unwrap().min_beamtalk.as_deref(),
            Some("0.7.0")
        );
    }

    /// An "old reader" is any parser that predates the key. The index format
    /// tolerates unknown keys (see the comment above `TomlIndexEntry`), so
    /// mirror that reader strictly: it only knows `version`/`git`/`tag`, yet
    /// must still accept an entry carrying `min-beamtalk`.
    #[test]
    fn test_old_reader_tolerates_min_beamtalk() {
        #[derive(Deserialize)]
        struct OldRelease {
            version: String,
            git: String,
            tag: Option<String>,
        }
        #[derive(Deserialize)]
        struct OldEntry {
            name: String,
            versions: Vec<OldRelease>,
        }
        let content = r#"
name = "mint"

[[versions]]
version = "0.3.0"
git = "https://example.test/mint"
tag = "v0.3.0"
min-beamtalk = "0.7.0"
"#;
        // The real parser must keep ignoring keys it does not know alongside
        // `min-beamtalk` (guards against `deny_unknown_fields` creeping in).
        let future = format!("{content}future-key = 1\n");
        let parsed = parse_index_entry("mint", &future).unwrap();
        assert_eq!(parsed.versions.len(), 1);

        let old: OldEntry = toml::from_str(content).unwrap();
        assert_eq!(old.name, "mint");
        assert_eq!(old.versions[0].version, "0.3.0");
        assert_eq!(old.versions[0].git, "https://example.test/mint");
        assert_eq!(old.versions[0].tag.as_deref(), Some("v0.3.0"));
    }

    #[test]
    fn test_parse_index_entry_with_no_versions() {
        let entry = parse_index_entry("yaml", "name = \"yaml\"\n").unwrap();
        assert!(entry.versions.is_empty());
        assert!(entry.latest_version().is_none());
    }

    // ── Version ordering ─────────────────────────────────────────────

    #[test]
    fn test_compare_versions_numeric_not_lexicographic() {
        assert_eq!(compare_versions("0.10.0", "0.9.1"), Ordering::Greater);
        assert_eq!(compare_versions("0.9.1", "0.10.0"), Ordering::Less);
        assert_eq!(compare_versions("1.0.0", "1.0.0"), Ordering::Equal);
        assert_eq!(compare_versions("2.0.0", "1.99.99"), Ordering::Greater);
    }

    #[test]
    fn test_compare_versions_missing_segments_are_zero() {
        assert_eq!(compare_versions("1.0", "1.0.0"), Ordering::Equal);
        assert_eq!(compare_versions("1.0", "1.0.1"), Ordering::Less);
    }

    #[test]
    fn test_latest_version_picks_highest_numeric() {
        let content = r#"
name = "p"
[[versions]]
version = "0.9.1"
git = "g"
[[versions]]
version = "0.10.0"
git = "g"
[[versions]]
version = "0.2.0"
git = "g"
"#;
        let entry = parse_index_entry("p", content).unwrap();
        assert_eq!(entry.latest_version().unwrap().version, "0.10.0");
    }

    // ── Location resolution ──────────────────────────────────────────

    /// A project root that exists but contains no registry directory.
    fn empty_root(dir: &TempDir) -> Utf8PathBuf {
        utf8(dir)
    }

    #[test]
    fn test_classify_location_existing_dir_is_local() {
        let dir = TempDir::new().unwrap();
        let root = utf8(&dir);
        let project = TempDir::new().unwrap();
        assert_eq!(
            classify_location(&empty_root(&project), root.as_str()),
            RegistryLocation::LocalDir(root)
        );
    }

    #[test]
    fn test_classify_location_url_is_git() {
        let project = TempDir::new().unwrap();
        assert_eq!(
            classify_location(&empty_root(&project), "https://example.test/registry"),
            RegistryLocation::Git("https://example.test/registry".to_string())
        );
    }

    #[test]
    fn test_classify_location_relative_path_resolves_against_project_root() {
        // Not the process cwd — the CLI, LSP and MCP servers all run with
        // different working directories.
        let project = TempDir::new().unwrap();
        let root = utf8(&project);
        std::fs::create_dir_all(root.join("vendor/registry/packages")).unwrap();

        assert_eq!(
            classify_location(&root, "vendor/registry"),
            RegistryLocation::LocalDir(root.join("vendor/registry"))
        );
    }

    #[test]
    fn test_location_falls_back_to_default() {
        let project = TempDir::new().unwrap();
        assert_eq!(
            resolve_registry_location_from(&empty_root(&project), None, None),
            RegistryLocation::Git(DEFAULT_REGISTRY_URL.to_string())
        );
    }

    #[test]
    fn test_location_prefers_manifest_over_default() {
        let project = TempDir::new().unwrap();
        let cfg = RegistryConfig {
            url: "https://example.test/custom".to_string(),
        };
        assert_eq!(
            resolve_registry_location_from(&empty_root(&project), None, Some(&cfg)),
            RegistryLocation::Git("https://example.test/custom".to_string())
        );
    }

    #[test]
    fn test_location_prefers_env_over_manifest() {
        let project = TempDir::new().unwrap();
        let cfg = RegistryConfig {
            url: "https://example.test/from-manifest".to_string(),
        };
        assert_eq!(
            resolve_registry_location_from(
                &empty_root(&project),
                Some("https://example.test/from-env"),
                Some(&cfg)
            ),
            RegistryLocation::Git("https://example.test/from-env".to_string())
        );
    }

    #[test]
    fn test_location_ignores_blank_env() {
        let project = TempDir::new().unwrap();
        let cfg = RegistryConfig {
            url: "https://example.test/from-manifest".to_string(),
        };
        assert_eq!(
            resolve_registry_location_from(&empty_root(&project), Some("   "), Some(&cfg)),
            RegistryLocation::Git("https://example.test/from-manifest".to_string())
        );
    }

    // ── Registry identity ───────────────────────────────────────────────

    /// The identity recorded on a lock entry must be the raw configured
    /// value, not the resolved (and machine-specific) `LocalDir` path — a
    /// relative `[registry] url` resolves to a different absolute path on
    /// every checkout, but the identity must stay comparable across all of
    /// them.
    #[test]
    fn test_registry_identity_is_raw_not_resolved_path() {
        let project = TempDir::new().unwrap();
        let root = utf8(&project);
        std::fs::create_dir_all(root.join("vendor/registry/packages")).unwrap();

        let cfg = RegistryConfig {
            url: "vendor/registry".to_string(),
        };

        let resolved = resolve_registry_location_from(&root, None, Some(&cfg));
        assert_eq!(
            resolved,
            RegistryLocation::LocalDir(root.join("vendor/registry"))
        );

        let identity = raw_registry_value(None, Some(&cfg));
        assert_eq!(identity, "vendor/registry");
        assert_ne!(
            identity,
            resolved.to_string(),
            "identity must not be the resolved, checkout-specific path"
        );
    }

    #[test]
    fn test_raw_registry_value_prefers_env_over_manifest() {
        let cfg = RegistryConfig {
            url: "https://example.test/from-manifest".to_string(),
        };
        assert_eq!(
            raw_registry_value(Some("https://example.test/from-env"), Some(&cfg)),
            "https://example.test/from-env"
        );
    }

    #[test]
    fn test_raw_registry_value_falls_back_to_default() {
        assert_eq!(raw_registry_value(None, None), DEFAULT_REGISTRY_URL);
    }

    // ── ensure_index ─────────────────────────────────────────────────

    #[test]
    fn test_ensure_index_local_dir_passthrough() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let resolved = ensure_index(
            env,
            &RegistryLocation::LocalDir(root.clone()),
            &utf8(&project),
            false,
        )
        .unwrap();
        assert_eq!(resolved, root);
    }

    // ── Git-backed index ─────────────────────────────────────────────
    //
    // Exercised through a local `file://` repository, so still network-free.

    /// A git repository serving as a registry index. Returns the repo dir and
    /// a `file://` URL for it.
    fn make_git_index(entries: &[(&str, &str)]) -> (TempDir, String) {
        let (dir, root) = make_index(entries);
        let path = dir.path();
        run_git(path, &["init"]);
        run_git(path, &["config", "user.email", "t@t.com"]);
        run_git(path, &["config", "user.name", "T"]);
        run_git(path, &["config", "commit.gpgsign", "false"]);
        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "index"]);

        let mut s = to_forward_slash(root.as_str());
        if !s.starts_with('/') {
            s.insert(0, '/');
        }
        (dir, format!("file://{s}"))
    }

    // Every git-backed test below creates an `IsolatedRegistryCache` first:
    // it routes the clone into a per-test temp root (removed on drop) instead
    // of the real `~/.beamtalk/registry/`, and `ensure_git_index` panics
    // without one (BT-3900). The override is thread-local, so these tests
    // need no `#[serial(env_var)]` against the env-var override tests below.

    /// BT-7185: a read in the middle of another process's swap is not a miss.
    #[test]
    fn test_a_read_during_a_swap_is_not_a_miss() {
        let cache = test_support::IsolatedRegistryCache::new();
        let _guard = cache.enter();
        let (_src, url) = make_git_index(&[(
            "json",
            "name = \"json\"\n[[versions]]\nversion = \"0.1.0\"\ngit = \"https://example.com/json\"\n",
        )]);
        let env = Env::from_pairs(Vec::<(String, String)>::new());
        let location = RegistryLocation::Git(url);
        let project = TempDir::new().unwrap();
        let project = Utf8PathBuf::from_path_buf(project.path().to_path_buf()).unwrap();
        let index = ensure_index(&env, &location, &project, false).unwrap();
        // Where `swap_in_index` leaves the clone between its two renames.
        std::fs::rename(&index, index.with_extension("previous")).unwrap();

        let (_, entry) = read_entry_recovering(&env, &location, &project, index, "json").unwrap();

        assert!(entry.is_some());
    }

    /// BT-7185: `publish` waits for its refresh as long as a clone would.
    #[test]
    fn test_required_refresh_gets_the_network_deadline() {
        let env = Env::from_pairs(Vec::<(String, String)>::new());
        assert_eq!(
            refresh_timeout(&env, Freshness::Required),
            git_exec::network_timeout(&env)
        );
        assert_eq!(
            refresh_timeout(&env, Freshness::Refreshed),
            git_exec::probe_timeout(&env)
        );
    }

    #[test]
    fn test_ensure_index_clones_git_registry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);

        let index_root = ensure_index(
            env,
            &RegistryLocation::Git(url.clone()),
            &project_root,
            false,
        )
        .unwrap();

        // The clone lands in the cache root keyed by the registry URL —
        // never inside the project's `_build/` — so N projects pointing at
        // the same registry URL share one clone instead of each cloning it
        // separately.
        let cache_root = registry_cache_root(env, &url, &project_root);
        assert_eq!(cache_root, cache.path().join(cache_key(&url)));
        assert_eq!(index_root, cache_root.join("index"));
        assert!(
            !index_root.starts_with(&project_root),
            "expected the index outside the project, got {index_root}"
        );
        assert!(index_root.join("packages/yaml.toml").is_file());
        assert_eq!(
            read_entry(&index_root, "yaml").unwrap().unwrap().name,
            "yaml"
        );
    }

    #[test]
    fn test_isolated_registry_cache_is_removed_on_drop() {
        let env = &beamtalk_cli::env::Env::from_process();
        // `test_ensure_index_clones_git_registry` proves clones land under
        // `cache.path()`; this checks that the root itself goes away. A
        // plain file stands in for the clone, whose read-only git objects
        // would make this assertion OS-dependent.
        let cache = IsolatedRegistryCache::new();
        let root = cache.path().to_path_buf();
        let project = TempDir::new().unwrap();
        let cache_root = registry_cache_root(env, "https://example.test/registry", &utf8(&project));
        assert!(cache_root.starts_with(&root), "{cache_root}");
        std::fs::create_dir_all(&cache_root).unwrap();
        std::fs::write(cache_root.join("marker"), "x").unwrap();

        drop(cache);
        assert!(!root.exists(), "the isolated cache root must be deleted");
        assert!(
            test_support::isolated_root().is_none(),
            "dropping the cache must uninstall its thread-local root"
        );
    }

    #[test]
    #[should_panic(expected = "without an isolated cache root")]
    fn test_ensure_index_git_without_isolated_cache_panics_in_tests() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The BT-3900 guard: a test that forgets `IsolatedRegistryCache`
        // fails loudly rather than cloning into the real user-level cache.
        // It fires before any lock file or clone is created.
        let project = TempDir::new().unwrap();
        let _ = ensure_index(
            env,
            &RegistryLocation::Git("https://example.test/registry".to_string()),
            &utf8(&project),
            false,
        );
    }

    #[test]
    fn test_resolve_release_through_git_registry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::Git(url);

        let release = resolve_release(env, &utf8(&project), &location, "yaml", "0.2.1").unwrap();
        assert_eq!(release.tag, "release-0.2.1");
    }

    /// BT-5416: a garbage entry in the cached clone of a git registry (the
    /// uat case) is re-cloned and read again, not trusted every time. A
    /// fast-forward would not do: git sees nothing to pull.
    #[test]
    fn test_resolve_release_recovers_a_corrupt_cached_entry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url);

        let index_root = ensure_index(env, &location, &project_root, false).unwrap();
        let entry = index_root.join("packages/yaml.toml");
        std::fs::write(&entry, "garbage\n\u{0}\u{ff}").unwrap();

        let release = resolve_release(env, &project_root, &location, "yaml", "0.2.1").unwrap();
        assert_eq!(release.tag, "release-0.2.1");
        let latest = resolve_latest_release(env, &project_root, &location, "yaml").unwrap();
        assert_eq!(latest.version, "0.2.1");
        assert!(
            std::fs::read_to_string(&entry)
                .unwrap()
                .contains("name = \"yaml\""),
            "the cache holds the real entry again"
        );
    }

    /// BT-5416: an entry the registry itself publishes broken is still broken
    /// after a fresh clone; the hint says so, rather than "delete the cache".
    #[test]
    fn test_resolve_release_bad_upstream_entry_says_the_registry_is_at_fault() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", "garbage =")]);
        let project = TempDir::new().unwrap();
        let err = resolve_release(
            env,
            &utf8(&project),
            &RegistryLocation::Git(url),
            "yaml",
            "0.2.1",
        )
        .unwrap_err();
        let help = err.help().map(|h| h.to_string()).unwrap_or_default();
        assert!(
            help.starts_with("the registry's own entry for 'yaml'"),
            "{help}"
        );
    }

    /// BT-5416: a corrupt entry in a local registry directory (the user's own
    /// files, not a cache) is an error naming it, with a hint.
    #[test]
    fn test_resolve_release_corrupt_local_entry_has_a_hint() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", "garbage =")]);
        let project = TempDir::new().unwrap();
        let err = resolve_release(
            env,
            &utf8(&project),
            &RegistryLocation::LocalDir(root),
            "yaml",
            "0.2.1",
        )
        .unwrap_err();
        assert!(format!("{err:?}").contains("yaml.toml"), "{err:?}");
        let help = err.help().map(|h| h.to_string()).unwrap_or_default();
        assert!(
            help.starts_with("fix or remove the entry for 'yaml'"),
            "{help}"
        );
    }

    /// BT-5730: listing every entry (what `registry site` reads) recovers a
    /// corrupt cached entry the same way a single lookup does.
    #[test]
    fn test_list_all_entries_recovering_recovers_a_corrupt_cached_entry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url);

        let index_root = ensure_index(env, &location, &project_root, false).unwrap();
        let entry = index_root.join("packages/yaml.toml");
        std::fs::write(&entry, "garbage\n\u{0}\u{ff}").unwrap();

        let (_, entries) =
            list_all_entries_recovering(env, &location, &project_root, index_root).unwrap();
        assert_eq!(entries.len(), 1);
        assert_eq!(entries[0].name, "yaml");
        assert!(
            std::fs::read_to_string(&entry)
                .unwrap()
                .contains("name = \"yaml\""),
            "the cache holds the real entry again"
        );
    }

    /// BT-5730: `beamtalk registry site` reads every cached entry, and a
    /// corrupt one is re-cloned there too, as `deps` does for one entry.
    #[test]
    fn test_registry_site_recovers_a_corrupt_cached_entry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let index_root = ensure_index(
            env,
            &RegistryLocation::Git(url.clone()),
            &utf8(&project),
            false,
        )
        .unwrap();
        std::fs::write(
            index_root.join("packages/yaml.toml"),
            "garbage\n\u{0}\u{ff}",
        )
        .unwrap();

        let out = TempDir::new().unwrap();
        let out_dir = utf8(&out).join("site");
        crate::commands::registry::run_site(env, &url, out_dir.as_str()).unwrap();
        assert!(out_dir.join("index.html").is_file());
    }

    /// BT-5730: a cached index that lost its `packages/` directory (a partial
    /// clone, say) is re-cloned by a listing too.
    #[test]
    fn test_list_all_entries_recovering_recovers_a_missing_packages_dir() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url);

        let index_root = ensure_index(env, &location, &project_root, false).unwrap();
        std::fs::remove_dir_all(index_root.join("packages")).unwrap();

        let (_, entries) =
            list_all_entries_recovering(env, &location, &project_root, index_root).unwrap();
        assert_eq!(entries.len(), 1);
    }

    /// BT-5730: only a permission error is kept from recovery.
    #[test]
    fn test_is_integrity_error_excludes_only_permission_errors() {
        use std::io::{Error, ErrorKind};
        assert!(!is_integrity_error(&Error::from(
            ErrorKind::PermissionDenied
        )));
        for kind in [
            ErrorKind::InvalidData,
            ErrorKind::NotFound,
            ErrorKind::Other,
        ] {
            assert!(is_integrity_error(&Error::from(kind)), "{kind:?}");
        }
    }

    /// BT-5730: a local registry's corrupt entry gets the same hint from the
    /// listing as from a lookup.
    #[test]
    fn test_list_all_entries_recovering_corrupt_local_entry_has_a_hint() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", "garbage =")]);
        let project = TempDir::new().unwrap();
        let err = list_all_entries_recovering(
            env,
            &RegistryLocation::LocalDir(root.clone()),
            &utf8(&project),
            root,
        )
        .unwrap_err();
        assert!(format!("{err:?}").contains("yaml.toml"), "{err:?}");
        let help = err.help().map(|h| h.to_string()).unwrap_or_default();
        assert!(help.starts_with("fix or remove"), "{help}");
    }

    /// BT-5730: only a file that was read and found corrupt is re-cloned. One
    /// that cannot be read at all (here: permission denied) would fail the
    /// same way in a fresh clone, so it is reported as it is and the cache
    /// is left alone.
    #[cfg(unix)]
    #[test]
    fn test_unreadable_cached_entry_is_not_recloned() {
        use std::os::unix::fs::PermissionsExt as _;

        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url);

        let index_root = ensure_index(env, &location, &project_root, false).unwrap();
        let entry = index_root.join("packages/yaml.toml");
        std::fs::set_permissions(&entry, std::fs::Permissions::from_mode(0o000)).unwrap();
        if std::fs::read(&entry).is_ok() {
            // Running as root: permissions do not stop the read.
            return;
        }
        // Marks the clone: a re-clone would replace the whole index directory.
        let marker = index_root.join("marker");
        std::fs::write(&marker, "").unwrap();

        let err = read_entry_recovering(env, &location, &project_root, index_root.clone(), "yaml")
            .unwrap_err();
        std::fs::set_permissions(&entry, std::fs::Permissions::from_mode(0o644)).unwrap();
        assert!(format!("{err:?}").contains("yaml.toml"), "{err:?}");
        assert!(marker.exists(), "the cache must not be re-cloned");
        assert!(
            err.help().is_none(),
            "no corruption hint: {:?}",
            err.help().map(|h| h.to_string())
        );
    }

    /// BT-5730: the read classifies a parse failure and invalid UTF-8 as
    /// corruption, and an unreadable path as not.
    #[test]
    fn test_read_entry_checked_classifies_failures() {
        let (_dir, root) = make_index(&[("bad", "garbage ="), ("yaml", YAML_ENTRY)]);
        std::fs::write(root.join("packages/binary.toml"), [0xff, 0xfe, 0x00]).unwrap();
        assert!(matches!(
            read_entry_checked(&root, "bad"),
            Err(IndexReadError::Corrupt(_))
        ));
        assert!(matches!(
            read_entry_checked(&root, "binary"),
            Err(IndexReadError::Corrupt(_))
        ));
        assert!(matches!(
            read_entry_checked(&root, "../x"),
            Err(IndexReadError::Other(_))
        ));
    }

    /// A newly published version is picked up by the miss-then-refresh retry.
    #[test]
    fn test_resolve_release_refresh_picks_up_new_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url);

        // Populate the local clone at the current index state.
        resolve_release(env, &project_root, &location, "yaml", "0.2.1").unwrap();

        // Publish 0.3.0 upstream.
        let mut updated = YAML_ENTRY.to_string();
        updated
            .push_str("\n[[versions]]\nversion = \"0.3.0\"\ngit = \"https://example.test/yaml\"\n");
        std::fs::write(repo.path().join("packages/yaml.toml"), updated).unwrap();
        run_git(repo.path(), &["add", "."]);
        run_git(repo.path(), &["commit", "-m", "publish 0.3.0"]);

        let release = resolve_release(env, &project_root, &location, "yaml", "0.3.0").unwrap();
        assert_eq!(release.version, "0.3.0");
        assert_eq!(release.tag, "v0.3.0");
    }

    /// A refresh that cannot reach the remote must leave the working index
    /// intact rather than deleting it and failing.
    #[test]
    fn test_failed_refresh_keeps_existing_index() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let location = RegistryLocation::Git(url.clone());

        resolve_release(env, &project_root, &location, "yaml", "0.2.1").unwrap();
        let cache_root = registry_cache_root(env, &url, &project_root);
        let index_dir = cache_root.join("index");
        assert!(index_dir.join("packages/yaml.toml").is_file());

        // Destroy the remote, then force a refresh via a lookup miss.
        repo.close().unwrap();
        let err = resolve_release(env, &project_root, &location, "yaml", "9.9.9").unwrap_err();

        // The failure is about the missing version, not a broken registry, and
        // the cached index survives for the next build.
        assert!(flat_err(&err).contains("Available versions"), "{err:?}");
        assert!(
            index_dir.join("packages/yaml.toml").is_file(),
            "a failed refresh must not delete the usable index"
        );
    }

    #[test]
    fn test_ensure_index_rejects_dangerous_registry_url() {
        let env = &beamtalk_cli::env::Env::from_process();
        // `ensure_git_index` takes the cache lock before validating the URL,
        // so even this rejected URL needs an isolated cache root.
        let _cache = IsolatedRegistryCache::new();
        let project = TempDir::new().unwrap();
        let err = ensure_index(
            env,
            &RegistryLocation::Git("ext::sh -c 'touch /tmp/pwned'".to_string()),
            &utf8(&project),
            false,
        )
        .unwrap_err();
        assert!(flat_err(&err).contains("unsupported git URL"), "{err:?}");
    }

    #[test]
    fn test_ensure_index_local_dir_without_packages_errors() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        let project = TempDir::new().unwrap();
        let err = ensure_index(
            env,
            &RegistryLocation::LocalDir(utf8(&dir)),
            &utf8(&project),
            false,
        )
        .unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("packages"), "{msg}");
    }

    // ── Cache location & locking ────────────────────────────────────────

    #[test]
    fn test_cache_key_is_stable_and_differs_by_url() {
        assert_eq!(
            cache_key("https://example.test/a"),
            cache_key("https://example.test/a")
        );
        assert_ne!(
            cache_key("https://example.test/a"),
            cache_key("https://example.test/b")
        );
    }

    #[test]
    fn test_cache_key_is_pinned_16_hex_chars_of_sha256() {
        // The key names an on-disk cache directory: changing it orphans
        // every existing cache, so pin the exact value.
        assert_eq!(cache_key("https://example.test/a"), "37f58c3315be7800");
    }

    /// An environment holding only the cache-dir override (and a private
    /// `BEAMTALK_HOME`, so the shared-cache fallback never touches the real
    /// user cache).
    fn cache_env(cache_dir: Option<&str>, home: &Path) -> Env {
        let env = Env::from_pairs([("BEAMTALK_HOME", home.as_os_str())]);
        match cache_dir {
            Some(dir) => env.with(REGISTRY_CACHE_DIR_ENV_VAR, dir),
            None => env,
        }
    }

    #[test]
    fn test_registry_cache_root_env_var_override() {
        let project = TempDir::new().unwrap();
        let override_dir = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(override_dir.path().to_str(), home.path());

        let url = "https://example.test/registry";
        let cache_root = registry_cache_root(&env, url, &utf8(&project));
        assert_eq!(cache_root, utf8(&override_dir).join(cache_key(url)));
    }

    #[test]
    fn test_registry_cache_root_env_var_override_keys_by_url() {
        // Two different registries pointing at the same override root (e.g.
        // a team-wide mount) must not clobber each other's `index/`.
        let project = TempDir::new().unwrap();
        let override_dir = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(override_dir.path().to_str(), home.path());

        let project_root = utf8(&project);
        let root_a = registry_cache_root(&env, "https://example.test/registry-a", &project_root);
        let root_b = registry_cache_root(&env, "https://example.test/registry-b", &project_root);
        assert_ne!(root_a, root_b);
        assert!(root_a.starts_with(utf8(&override_dir)));
        assert!(root_b.starts_with(utf8(&override_dir)));
    }

    #[test]
    fn test_registry_cache_root_relative_env_var_override_resolves_against_project_root() {
        // A relative override must resolve against `project_root`,
        // not the process cwd — matching how a relative `BEAMTALK_REGISTRY`/
        // `[registry] url` already resolves (see `classify_location`).
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let home = TempDir::new().unwrap();
        let env = cache_env(Some("_build/registry"), home.path());

        let url = "https://example.test/registry";
        let cache_root = registry_cache_root(&env, url, &project_root);
        assert_eq!(
            cache_root,
            project_root.join("_build/registry").join(cache_key(url))
        );
    }

    #[test]
    // serial: with_cwd changes the process-wide working directory
    #[serial_test::serial(cwd)]
    fn test_registry_cache_root_relative_env_var_override_ignores_process_cwd() {
        // Regression: the CLI and the LSP server can run with
        // different working directories. If a relative override resolved
        // against the process cwd instead of `project_root`, they would
        // compute different absolute cache directories — and therefore
        // different `.lock` files — for the very same project, silently
        // defeating the advisory lock's whole purpose. Resolving the same
        // `project_root` from two different cwds must give the same answer.
        let project = TempDir::new().unwrap();
        let project_root = utf8(&project);
        let elsewhere = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(Some("_build/registry"), home.path());
        let url = "https://example.test/registry";

        let from_project_root_cwd = with_cwd(&project_root, || {
            registry_cache_root(&env, url, &project_root)
        });
        let from_elsewhere_cwd = with_cwd(elsewhere.path(), || {
            registry_cache_root(&env, url, &project_root)
        });

        assert_eq!(from_project_root_cwd, from_elsewhere_cwd);
    }

    #[test]
    fn test_registry_cache_root_blank_env_var_falls_back_to_shared_cache() {
        let project = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(Some("   "), home.path());

        let url = "https://example.test/registry";
        let project_root = utf8(&project);
        let cache_root = registry_cache_root(&env, url, &project_root);
        assert!(
            !cache_root.starts_with(project_root),
            "a blank override must not be treated as a project-local path: {cache_root}"
        );
        assert!(cache_root.ends_with(cache_key(url)));
    }

    #[test]
    fn test_registry_cache_root_shared_across_projects() {
        // Two different projects pointing at the same registry URL must
        // resolve to the *same* cache directory — that sharing is the whole
        // point of the shared cache.
        let project_a = TempDir::new().unwrap();
        let project_b = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(None, home.path());
        let url = "https://example.test/shared-registry";

        assert_eq!(
            registry_cache_root(&env, url, &utf8(&project_a)),
            registry_cache_root(&env, url, &utf8(&project_b))
        );
    }

    #[test]
    fn test_registry_cache_root_differs_by_url() {
        let project = TempDir::new().unwrap();
        let home = TempDir::new().unwrap();
        let env = cache_env(None, home.path());
        assert_ne!(
            registry_cache_root(&env, "https://example.test/one", &utf8(&project)),
            registry_cache_root(&env, "https://example.test/two", &utf8(&project))
        );
    }

    #[test]
    fn test_registry_cache_root_no_home_dir_still_keys_by_url() {
        // When the home directory can't be determined (e.g. a minimal
        // sandbox with no $HOME), `registry_cache_root` falls back to a
        // per-project `_build/registry/` root — but that fallback must
        // still key by URL, or switching registries in that environment
        // makes the second registry's clone silently overwrite the first's.
        let project = TempDir::new().unwrap();
        let root_a =
            registry_cache_root_from(None, None, "https://example.test/one", &utf8(&project));
        let root_b =
            registry_cache_root_from(None, None, "https://example.test/two", &utf8(&project));
        assert_ne!(root_a, root_b);
    }

    /// Two "processes" (threads, standing in for a CLI build racing an LSP
    /// or MCP lookup) resolving against the same git registry at once must
    /// both succeed, and must never see a half-swapped index.
    #[test]
    fn test_concurrent_resolutions_against_same_registry_both_succeed() {
        let env = &beamtalk_cli::env::Env::from_process();
        let cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let location = RegistryLocation::Git(url);

        std::thread::scope(|scope| {
            let handles: Vec<_> = (0..8)
                .map(|_| {
                    let location = location.clone();
                    let cache = &cache;
                    scope.spawn(move || {
                        // The isolated cache root is thread-local; install
                        // the test's one on this worker so every thread
                        // races on the same cache directory.
                        let _entered = cache.enter();
                        // Each thread gets its own project root — sharing is
                        // across *projects*, so the interesting race is
                        // threads with different project_root values
                        // converging on the same cache directory.
                        let project = TempDir::new().unwrap();
                        let release =
                            resolve_release(env, &utf8(&project), &location, "yaml", "0.2.1")
                                .unwrap();
                        assert_eq!(release.tag, "release-0.2.1");
                    })
                })
                .collect();

            for handle in handles {
                handle.join().expect("thread panicked");
            }
        });
    }

    // ── Lookup ───────────────────────────────────────────────────────

    #[test]
    fn test_read_entry_hit() {
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let entry = read_entry(&root, "yaml").unwrap().unwrap();
        assert_eq!(entry.name, "yaml");
    }

    #[test]
    fn test_read_entry_miss_returns_none() {
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        assert!(read_entry(&root, "nope").unwrap().is_none());
    }

    #[test]
    fn test_read_entry_rejects_path_traversal() {
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        assert!(read_entry(&root, "../secrets").is_err());
        assert!(read_entry(&root, "a/b").is_err());
    }

    #[test]
    fn test_resolve_release_hit() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let release = resolve_release(env, &utf8(&project), &location, "yaml", "0.2.1").unwrap();
        assert_eq!(release.version, "0.2.1");
        assert_eq!(release.git, "https://example.test/yaml");
        assert_eq!(release.tag, "release-0.2.1");
    }

    #[test]
    fn test_resolve_release_rejects_insecure_and_local_urls_from_index() {
        let env = &beamtalk_cli::env::Env::from_process();
        let project = TempDir::new().unwrap();
        for (url, why) in [
            ("http://example.test/yaml", "http"),
            ("git://example.test/yaml", "git"),
            ("file:///etc/some-repo", "file"),
        ] {
            let entry =
                format!("name = \"yaml\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"{url}\"\n");
            let (_dir, root) = make_index(&[("yaml", &entry)]);
            // A local-dir registry may use file://; a remote one may not.
            let local = RegistryLocation::LocalDir(root.clone());
            let remote_like = RegistryLocation::Git("https://example.test/index".to_string());
            assert!(is_local_registry(&local));
            assert!(!is_local_registry(&remote_like));

            let err = resolve_release(env, &utf8(&project), &local, "yaml", "0.1.0");
            assert_eq!(err.is_ok(), why == "file", "{url}: {err:?}");
            let err = resolve_latest_release(env, &utf8(&project), &local, "yaml");
            assert_eq!(err.is_ok(), why == "file", "{url}: {err:?}");
        }
    }

    #[test]
    fn test_resolve_release_defaults_tag_from_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let release = resolve_release(env, &utf8(&project), &location, "yaml", "0.1.0").unwrap();
        assert_eq!(release.tag, "v0.1.0");
    }

    #[test]
    fn test_resolve_release_unknown_package_lists_available() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let err = resolve_release(env, &utf8(&project), &location, "json", "1.0.0").unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("not found in the registry"), "{msg}");
        assert!(
            msg.contains("yaml"),
            "should list available packages: {msg}"
        );
    }

    /// A not-found error against a huge index must not materialise
    /// every package name — the scan stops once it has enough to display.
    #[test]
    fn test_describe_available_packages_caps_the_scan() {
        let entries: Vec<(String, &str)> = (0..(MAX_LISTED * 3))
            .map(|i| (format!("pkg{i:03}"), "name = \"placeholder\"\n"))
            .collect();
        let entry_refs: Vec<(&str, &str)> = entries
            .iter()
            .map(|(name, content)| (name.as_str(), *content))
            .collect();
        let (_dir, root) = make_index(&entry_refs);

        let description = describe_available_packages(&root);
        assert!(
            description.contains("..."),
            "a registry with far more than MAX_LISTED packages should be shown as truncated: {description}"
        );
        assert_eq!(
            description.matches(", pkg").count() + 1,
            MAX_LISTED,
            "should list exactly MAX_LISTED names: {description}"
        );
    }

    #[test]
    fn test_resolve_release_unknown_version_lists_versions() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let err = resolve_release(env, &utf8(&project), &location, "yaml", "9.9.9").unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("Available versions"), "{msg}");
        assert!(msg.contains("0.2.1"), "{msg}");
        assert!(msg.contains("0.1.0"), "{msg}");
        assert!(
            msg.contains("The latest version is 0.2.1"),
            "should suggest the latest: {msg}"
        );
    }

    // ── list_all_entries ─────────────────────────────────────────────────

    #[test]
    fn test_list_all_entries_sorted_by_name() {
        let (_dir, root) = make_index(&[
            ("yaml", YAML_ENTRY),
            (
                "json",
                "name = \"json\"\n[[versions]]\nversion = \"1.0.0\"\ngit = \"g\"\n",
            ),
        ]);
        let entries = list_all_entries(&root).unwrap();
        assert_eq!(entries.len(), 2);
        assert_eq!(entries[0].name, "json");
        assert_eq!(entries[1].name, "yaml");
    }

    #[test]
    fn test_list_all_entries_empty_registry() {
        let (_dir, root) = make_index(&[]);
        let entries = list_all_entries(&root).unwrap();
        assert!(entries.is_empty());
    }

    #[test]
    fn test_list_all_entries_missing_packages_dir_errors() {
        let dir = TempDir::new().unwrap();
        let root = utf8(&dir);
        let err = list_all_entries(&root).unwrap_err();
        assert!(
            flat_err(&err).contains("Failed to read registry packages directory"),
            "{err:?}"
        );
    }

    // ── resolve_latest_release ─────────────────────────────────────────

    #[test]
    fn test_resolve_latest_release_hit() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let release = resolve_latest_release(env, &utf8(&project), &location, "yaml").unwrap();
        assert_eq!(release.version, "0.2.1");
        assert_eq!(release.tag, "release-0.2.1");
    }

    #[test]
    fn test_resolve_latest_release_unknown_package_lists_available() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let err = resolve_latest_release(env, &utf8(&project), &location, "json").unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("not found in the registry"), "{msg}");
        assert!(
            msg.contains("yaml"),
            "should list available packages: {msg}"
        );
    }

    #[test]
    fn test_resolve_latest_release_no_published_versions() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = make_index(&[("empty", "name = \"empty\"\n")]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::LocalDir(root);

        let err = resolve_latest_release(env, &utf8(&project), &location, "empty").unwrap_err();
        assert!(flat_err(&err).contains("no published versions"), "{err:?}");
    }

    #[test]
    fn test_resolve_latest_release_through_git_registry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let _cache = IsolatedRegistryCache::new();
        let (_repo, url) = make_git_index(&[("yaml", YAML_ENTRY)]);
        let project = TempDir::new().unwrap();
        let location = RegistryLocation::Git(url);

        let release = resolve_latest_release(env, &utf8(&project), &location, "yaml").unwrap();
        assert_eq!(release.version, "0.2.1");
    }

    /// A registry index with one entry, `name`, under `dir`.
    #[cfg(windows)]
    fn index_with(dir: &Utf8Path, name: &str) {
        std::fs::create_dir_all(dir.join("packages")).unwrap();
        std::fs::write(
            dir.join("packages").join(format!("{name}.toml")),
            format!("name = \"{name}\"\n"),
        )
        .unwrap();
    }

    /// Hold `file` open with no sharing for `ms`, on another thread, as
    /// another process reading the cache (or an antivirus scanning a fresh
    /// clone) does on Windows; a directory holding it cannot be renamed
    /// meanwhile.
    #[cfg(windows)]
    fn hold_open(file: &Utf8Path, ms: u64) -> std::thread::JoinHandle<()> {
        use std::os::windows::fs::OpenOptionsExt as _;
        let handle = std::fs::OpenOptions::new()
            .read(true)
            .share_mode(0)
            .open(file)
            .unwrap();
        std::thread::spawn(move || {
            // sleep: keep the handle open while the swap runs
            std::thread::sleep(std::time::Duration::from_millis(ms));
            drop(handle);
        })
    }

    /// BT-5651: with the CLI, the LSP and MCP on one cache, a process
    /// installing a fresh clone found a file in it still open (another
    /// process's read, an antivirus scan), the rename failed at once with
    /// "Access is denied", and the lookup failed: `beamtalk-mcp --start`
    /// exited before answering `initialize`. The install waits it out.
    #[cfg(windows)]
    #[test]
    fn swap_in_index_waits_for_a_handle_open_in_the_new_clone() {
        let dir = TempDir::new().unwrap();
        let root = utf8(&dir);
        let staging = root.join("index.staging");
        let index = root.join("index");
        index_with(&staging, "fresh");
        let holder = hold_open(&staging.join("packages").join("fresh.toml"), 500);
        swap_in_index(&staging, &index).expect("the swap waits for the handle to close");
        holder.join().unwrap();
        assert!(index.join("packages").join("fresh.toml").is_file());
        assert!(!staging.exists());
    }

    /// BT-5651: the same, for the index being replaced: a process still
    /// reading the old index must not make the swap fail.
    #[cfg(windows)]
    #[test]
    fn swap_in_index_waits_for_a_handle_open_in_the_old_index() {
        let dir = TempDir::new().unwrap();
        let root = utf8(&dir);
        let staging = root.join("index.staging");
        let index = root.join("index");
        index_with(&staging, "fresh");
        index_with(&index, "stale");
        let holder = hold_open(&index.join("packages").join("stale.toml"), 500);
        swap_in_index(&staging, &index).expect("the swap waits for the handle to close");
        holder.join().unwrap();
        assert!(index.join("packages").join("fresh.toml").is_file());
        assert!(!index.join("packages").join("stale.toml").exists());
    }
}
