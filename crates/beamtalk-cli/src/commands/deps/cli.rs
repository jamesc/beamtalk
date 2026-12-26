// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! CLI interface for dependency management commands (ADR 0070 Phase 1).
//!
//! **DDD Context:** Build System
//!
//! Provides `beamtalk deps {add, build, list, update, outdated, upgrade}` subcommands for managing
//! package dependencies declared in `beamtalk.toml`.

use beamtalk_cli::env::Env;
use beamtalk_core::compilation::{DependencySource, GitReference};
use beamtalk_process::outln;
use camino::Utf8Path;
use clap::Subcommand;
use miette::{Context, IntoDiagnostic, Result};
use std::collections::BTreeMap;
use tracing::info;

use crate::commands::toml_utils::{
    escape_toml_string, is_any_header, line_ending, table_header_name,
};
use crate::commands::util::find_project_root;
use beamtalk_package::manifest::{self, format_name_error, validate_package_name};

use super::git;
use super::graph;
use super::lockfile::{LockEntry, Lockfile};
use super::registry;

/// Dependency management subcommands.
#[derive(Debug, Subcommand)]
pub enum DepsCommand {
    /// Add a dependency to beamtalk.toml
    ///
    /// Writes the dependency entry to `beamtalk.toml` and resolves it
    /// (cloning git repos, validating path deps, or resolving a registry
    /// version). With none of `--path`/`--git` given, NAME is resolved
    /// through the package registry — pinned to `--version` if given, else
    /// the latest published version.
    Add {
        /// Dependency package name (e.g. `json`, `utils`)
        name: String,

        /// Local filesystem path to the dependency
        #[arg(long, group = "source")]
        path: Option<String>,

        /// Git repository URL
        #[arg(long, group = "source", requires = "git_ref")]
        git: Option<String>,

        /// Exact registry version to pin (default: latest in the index).
        /// Only valid without `--path`/`--git`.
        #[arg(long, conflicts_with_all = ["path", "git", "tag", "branch", "rev"])]
        version: Option<String>,

        /// Git tag to check out (e.g. `v1.0.0`)
        #[arg(long, group = "git_ref", requires = "git")]
        tag: Option<String>,

        /// Git branch to track (e.g. `main`)
        #[arg(long, group = "git_ref", requires = "git")]
        branch: Option<String>,

        /// Exact git commit SHA
        #[arg(long, group = "git_ref", requires = "git")]
        rev: Option<String>,
    },

    /// Resolve and compile the dependencies, but not the project itself
    ///
    /// Does nothing when they are up to date. A running workspace does the same
    /// on `:sync` when a dependency has changed, and then loads the result.
    /// `beamtalk build` includes this step.
    Build,

    /// List resolved dependencies with sources and pinned versions
    ///
    /// `--format json` prints one JSON array on stdout (`[]` when there are no
    /// dependencies); see docs/cli-json-output.md for the schema.
    List {
        /// Output format (text or json)
        #[arg(long, default_value = "text")]
        format: crate::commands::OutputFormat,
    },

    /// Update lockfile — advance git deps to latest matching their spec, and
    /// re-resolve registry deps to a fresh SHA
    ///
    /// Refreshing a registry dep picks up a moved tag or a corrected index
    /// entry; the pinned version itself never changes here — bumping it is a
    /// manifest edit.
    ///
    /// With no arguments, updates all git and registry dependencies.
    /// With a name, updates only that dependency.
    Update {
        /// Name of a single dependency to update (default: all)
        name: Option<String>,
    },

    /// List direct registry dependencies that have a newer published release
    ///
    /// Compares each exact registry pin in `beamtalk.toml` with the highest
    /// version in the (refreshed) registry index. Git and path dependencies are
    /// listed as "not checked". A release that does not fit the other
    /// dependencies yet is marked, with the package that holds it back;
    /// `beamtalk deps upgrade` takes the ones that fit. Nothing is written.
    /// `--format json` prints one JSON array on stdout; see
    /// docs/cli-json-output.md for the schema.
    ///
    /// Exit status: 0 normally; with `--check`, 3 when something is outdated.
    /// 1 is a failure (an unreachable index) and 2 a usage error.
    Outdated {
        /// Output format (text or json)
        #[arg(long, default_value = "text")]
        format: crate::commands::OutputFormat,

        /// Exit with status 3 when any registry dependency is outdated
        #[arg(long)]
        check: bool,
    },

    /// Move the registry pins in beamtalk.toml to the newest versions that fit
    /// together
    ///
    /// Takes the newest release of each direct registry dependency that the
    /// other dependencies and this Beamtalk allow, writes the exact versions to
    /// `beamtalk.toml` and updates `beamtalk.lock`. A version held back is
    /// listed with the package that holds it. A pin is never lowered. Git, path
    /// and native dependencies are not touched.
    ///
    /// A release of a new series (0.3 to 0.4, or 1 to 2) may break your code.
    /// It is taken, and marked "new series": read its release notes.
    ///
    /// Exit status: 0 also when there was nothing to upgrade, 1 on a failure
    /// (nothing is changed then) and 2 for a usage error.
    Upgrade {
        /// Dependencies to upgrade (default: all registry dependencies)
        names: Vec<String>,

        /// Show what would change, and write nothing
        #[arg(long)]
        dry_run: bool,

        /// Output format (text or json)
        #[arg(long, default_value = "text")]
        format: crate::commands::OutputFormat,
    },
}

/// Run the given deps subcommand.
pub fn run(env: &Env, command: DepsCommand) -> Result<()> {
    let project_root = find_project_root()?;
    // `build` writes `_build/`. `add` and `update` read-modify-write `beamtalk.toml`/`beamtalk.lock` and
    // clone into `_build/deps/` (BT-5075); `list` only reads, and every write
    // is an atomic rename, so it needs no lock. `outdated` and a dry run of
    // `upgrade` only read the index and the manifests.
    let _project_lock = if matches!(
        command,
        DepsCommand::List { .. }
            | DepsCommand::Outdated { .. }
            | DepsCommand::Upgrade { dry_run: true, .. }
    ) {
        None
    } else {
        Some(crate::commands::dir_lock::lock_project_build(
            env,
            &project_root,
        )?)
    };
    match command {
        DepsCommand::Add {
            name,
            path,
            git,
            version,
            tag,
            branch,
            rev,
        } => run_add(
            env,
            &project_root,
            &name,
            path.as_deref(),
            git.as_deref(),
            version.as_deref(),
            tag,
            branch,
            rev,
        ),
        DepsCommand::Build => crate::commands::build::build_dependencies(
            env,
            &project_root,
            &beamtalk_core::CompilerOptions::default(),
        ),
        DepsCommand::List { format } => run_list(&project_root, format),
        DepsCommand::Update { name } => run_update(env, &project_root, name.as_deref()),
        DepsCommand::Outdated { format, check } => {
            let code = super::outdated::run(env, &project_root, format, check)?;
            if code != 0 {
                // A documented exit status, not an error: nothing more to print.
                use std::io::Write as _;
                let _ = std::io::stdout().flush();
                beamtalk_process::console::exit(code);
            }
            Ok(())
        }
        DepsCommand::Upgrade {
            names,
            dry_run,
            format,
        } => super::upgrade::run(env, &project_root, &names, dry_run, format),
    }
}

// ---------------------------------------------------------------------------
// deps add
// ---------------------------------------------------------------------------

/// Add a dependency to `beamtalk.toml` and resolve it.
#[allow(clippy::too_many_arguments)] // one field per clap flag on `DepsCommand::Add`
fn run_add(
    env: &Env,
    project_root: &Utf8Path,
    name: &str,
    path: Option<&str>,
    git_url: Option<&str>,
    version: Option<&str>,
    tag: Option<String>,
    branch: Option<String>,
    rev: Option<String>,
) -> Result<()> {
    // Validate the dependency name
    if let Err(e) = validate_package_name(name) {
        miette::bail!("Invalid dependency name: {}", format_name_error(name, &e));
    }

    let manifest_path = project_root.join("beamtalk.toml");

    // Parse the existing manifest to check for self-dependency and duplicates
    let manifest = manifest::parse_manifest_full(&manifest_path)?;
    if manifest.package.name == name {
        miette::bail!("Cannot add '{name}' as a dependency — it is this package itself");
    }
    if manifest.dependencies.contains_key(name) {
        miette::bail!(
            "Dependency '{name}' already exists in beamtalk.toml. \
             Remove it first or edit beamtalk.toml directly."
        );
    }

    // Build the TOML fragment and validate. Every user-supplied string is
    // escaped: a Windows path (`..\lib\foo`) or a ref with a quote must not
    // produce invalid TOML or inject keys.
    let (toml_fragment, source_display, lock_entry) = if let Some(path_str) = path {
        let (fragment, display) =
            add_path_dependency(project_root, name, &manifest.package.name, path_str)?;
        (fragment, display, None)
    } else if let Some(url) = git_url {
        let (ref_key, ref_value, ref_display) = if let Some(t) = &tag {
            ("tag", t.as_str(), format!("tag: {t}"))
        } else if let Some(b) = &branch {
            ("branch", b.as_str(), format!("branch: {b}"))
        } else if let Some(r) = &rev {
            ("rev", r.as_str(), format!("rev: {r}"))
        } else {
            miette::bail!(
                "Git dependency '{name}' requires a ref — specify --tag, --branch, or --rev"
            );
        };

        let fragment = format!(
            "{name} = {{ git = \"{}\", {ref_key} = \"{}\" }}",
            escape_toml_string(url),
            escape_toml_string(ref_value)
        );

        // Resolve the git dep to validate URL and ref, and get the SHA
        let reference = build_git_reference(tag, branch, rev)?;
        let resolved = git::resolve_git_dep(env, name, url, &reference, project_root, None)?;
        // The fetched package must be the one `name` says, or every later
        // command refuses the manifest this would write (BT-5399).
        discard_checkout_on_error(&resolved.checkout_path, || {
            check_added_package_name(name, &manifest.package.name, &resolved.checkout_path)
        })?;
        info!(
            name,
            sha = %resolved.resolved_sha,
            "Resolved git dependency"
        );

        let lock_entry = LockEntry {
            name: name.to_string(),
            url: url.to_string(),
            reference,
            resolved_sha: resolved.resolved_sha.clone(),
            registry_version: None,
        };

        let display = format!(
            "git: {url} ({ref_display} @ {})",
            &resolved.resolved_sha[..7.min(resolved.resolved_sha.len())]
        );
        (fragment, display, Some(lock_entry))
    } else {
        // No --path or --git — resolve the dependency through the package
        // registry: pin to --version if given, else the latest published
        // release.
        let (fragment, display, entry) = add_registry_dependency(
            env,
            project_root,
            name,
            &manifest.package.name,
            version,
            manifest.registry.as_ref(),
        )?;
        (fragment, display, Some(entry))
    };

    edit_manifest_and_lock(
        env,
        project_root,
        &manifest_path,
        name,
        &toml_fragment,
        lock_entry,
    )?;

    outln!("Added dependency '{name}' ({source_display})");
    Ok(())
}

/// Append `toml_fragment` to `beamtalk.toml`, then lock the new dependency
/// and its closure ([`lock_added_dependency`]); on a failure, put both files
/// back as they were.
fn edit_manifest_and_lock(
    env: &Env,
    project_root: &Utf8Path,
    manifest_path: &Utf8Path,
    name: &str,
    toml_fragment: &str,
    lock_entry: Option<LockEntry>,
) -> Result<()> {
    // Edit the manifest first, then record the lock. The other order left an
    // orphan lock entry (and a checkout) whenever the manifest edit failed; if
    // the lock cannot be written now, both files are put back.
    let original_manifest = std::fs::read_to_string(manifest_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{manifest_path}'"))?;
    let lock_path = project_root.join(super::lockfile::LOCKFILE_NAME);
    // `None` only when there is no lockfile: a lock that cannot be read must
    // never be "restored" by deleting it.
    let original_lock = match std::fs::read_to_string(&lock_path) {
        Ok(content) => Some(content),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
        Err(e) => {
            return Err(e)
                .into_diagnostic()
                .wrap_err_with(|| format!("Failed to read '{lock_path}'"));
        }
    };
    append_dependency_to_manifest(manifest_path, toml_fragment)?;
    if let Err(err) = lock_added_dependency(env, project_root, lock_entry) {
        let restored = restore_after_failed_add(
            manifest_path,
            &original_manifest,
            &lock_path,
            original_lock.as_deref(),
        );
        // Only claim the files are unchanged when the restore worked.
        return Err(match restored {
            Ok(()) => err.wrap_err(format!(
                "Failed to lock '{name}' and its dependencies; \
             beamtalk.toml and beamtalk.lock were left unchanged"
            )),
            Err((file, restore_err)) => err.wrap_err(format!(
                "Failed to lock '{name}' and its dependencies, and restoring {file} \
             failed ({restore_err}); {file} still holds this `deps add`'s change"
            )),
        });
    }
    Ok(())
}

/// Record `entry` (the dependency just added, if it is pinned at all) in
/// `beamtalk.lock`, then pin the rest of its closure: every git or registry
/// package it pulls in that the lock does not pin yet (BT-5390). Resolution is
/// the one `beamtalk build` and `deps update` run, with nothing unlocked, so
/// existing pins stay put and a project committed straight after `deps add` is
/// reproducible.
fn lock_added_dependency(
    env: &Env,
    project_root: &Utf8Path,
    entry: Option<LockEntry>,
) -> Result<()> {
    if let Some(entry) = entry {
        let mut lockfile = Lockfile::read(project_root)?.unwrap_or_default();
        lockfile.insert(entry);
        lockfile.write(project_root)?;
    }
    let manifest = manifest::parse_manifest_full(&project_root.join("beamtalk.toml"))?;
    let relocked =
        graph::relock_dependency_graph(env, project_root, &manifest, &graph::Unlock::Nothing)?;
    // A path dependency with no git or registry packages below it needs no
    // lockfile; don't create an empty one.
    if relocked.lockfile.is_empty() && Lockfile::read(project_root)?.is_none() {
        return Ok(());
    }
    relocked.lockfile.write(project_root)?;
    for line in relocked.notes.lines() {
        outln!("{line}");
    }
    Ok(())
}

/// Put `beamtalk.toml` and `beamtalk.lock` back as they were before a failed
/// `deps add`: `original_lock` is `None` when there was no lockfile. On
/// failure, names the file that could not be restored.
fn restore_after_failed_add(
    manifest_path: &Utf8Path,
    original_manifest: &str,
    lock_path: &Utf8Path,
    original_lock: Option<&str>,
) -> Result<(), (&'static str, std::io::Error)> {
    crate::commands::util::write_atomic(manifest_path, original_manifest, ".beamtalk-manifest.")
        .map_err(|e| ("beamtalk.toml", e))?;
    let restored = match original_lock {
        Some(content) => crate::commands::util::write_atomic(lock_path, content, ".beamtalk-lock."),
        None => match std::fs::remove_file(lock_path) {
            Err(e) if e.kind() != std::io::ErrorKind::NotFound => Err(e),
            _ => Ok(()),
        },
    };
    restored.map_err(|e| ("beamtalk.lock", e))
}

/// Validate a `deps add --path` directory and build its manifest fragment.
///
/// Returns the `beamtalk.toml` fragment and the "Added dependency" display.
fn add_path_dependency(
    project_root: &Utf8Path,
    name: &str,
    root_name: &str,
    path_str: &str,
) -> Result<(String, String)> {
    let fragment = format!("{name} = {{ path = \"{}\" }}", escape_toml_string(path_str));

    // Validate the path exists
    let resolved = project_root.join(path_str);
    if !resolved.exists() {
        miette::bail!(
            "Path dependency '{name}' directory does not exist: {resolved}\n  \
             (resolved from '{path_str}' relative to '{project_root}')"
        );
    }

    // Validate it contains a beamtalk.toml
    let dep_manifest = resolved.join("beamtalk.toml");
    if !dep_manifest.exists() {
        miette::bail!(
            "Path dependency '{name}' directory does not contain a beamtalk.toml: {resolved}"
        );
    }
    // ...naming the package it is added as, or the next build refuses
    // the manifest this would write (BT-5403).
    check_added_package_name(name, root_name, &resolved)?;

    Ok((fragment, format!("path: {path_str}")))
}

/// Resolve `name` (optionally pinned to `version`, else the latest published
/// release) through the package registry, fetch it via the ordinary git
/// machinery, and record it in the lockfile.
///
/// Returns the `beamtalk.toml` fragment (`name = "X.Y.Z"`) and a
/// human-readable display string for the "Added dependency" message.
fn add_registry_dependency(
    env: &Env,
    project_root: &Utf8Path,
    name: &str,
    root_name: &str,
    version: Option<&str>,
    registry_config: Option<&manifest::RegistryConfig>,
) -> Result<(String, String, LockEntry)> {
    let registry_location = registry::resolve_registry_location(env, project_root, registry_config);

    let release = if let Some(v) = version {
        // Validate the exact-version format up front, with the same message a
        // manual beamtalk.toml edit would get, before touching the registry
        // index. Only the error side of `validate_registry_dependency` is
        // wanted here — the `DependencySpec` it also builds is unused.
        manifest::validate_registry_dependency(name, v).map(|_| ())?;
        registry::resolve_release(env, project_root, &registry_location, name, v)?
    } else {
        registry::resolve_latest_release(env, project_root, &registry_location, name)?
    };

    // The index is third-party data (same threat model as the git URLs it
    // hands out — see `validate_git_url`), so validate whatever
    // version it reports before writing it into the user's manifest. On the
    // `Some(v)` path above this re-validates the same already-valid `v`
    // (`resolve_release` can only return a release whose version equals it)
    // — redundant but harmless. It's load-bearing on the `--version`-omitted
    // path: there, `release.version` comes straight from untrusted index
    // TOML and this is the only check it gets before being written out.
    manifest::validate_registry_dependency(name, &release.version).map(|_| ())?;

    let fragment = format!("{name} = \"{}\"", release.version);

    // Resolve the release's (git url, tag) through the ordinary git machinery
    // to validate it and pin an exact SHA.
    let reference = GitReference::Tag(release.tag.clone());
    let resolved = git::resolve_git_dep(env, name, &release.git, &reference, project_root, None)?;

    // Catch a registry index that points this version at the wrong tag (or a
    // package whose tag and beamtalk.toml have drifted apart) right now,
    // rather than leaving it to surface on the next `beamtalk build` — the
    // same check `graph.rs` runs on every resolve.
    discard_checkout_on_error(&resolved.checkout_path, || {
        super::graph::validate_checkout_version(
            name,
            &release.version,
            &resolved.checkout_path,
            &release.git,
            &reference,
        )?;
        check_added_package_name(name, root_name, &resolved.checkout_path)
    })?;

    info!(
        name,
        version = %release.version,
        sha = %resolved.resolved_sha,
        "Resolved registry dependency"
    );

    let lock_entry = LockEntry {
        name: name.to_string(),
        url: release.git.clone(),
        reference,
        resolved_sha: resolved.resolved_sha.clone(),
        registry_version: Some(super::lockfile::RegistryVersion {
            version: release.version.clone(),
            registry: Some(registry::registry_identity(env, registry_config)),
        }),
    };

    let display = format!(
        "registry: {} (tag: {} @ {})",
        shorten_git_url(&release.git),
        release.tag,
        &resolved.resolved_sha[..7.min(resolved.resolved_sha.len())]
    );
    Ok((fragment, display, lock_entry))
}

/// Refuse a package in `dep_root` whose own name is not `name`, with the
/// message `build` gives for the same manifest (BT-5399, BT-5403).
fn check_added_package_name(name: &str, root_name: &str, dep_root: &Utf8Path) -> Result<()> {
    let dep_manifest_path = dep_root.join("beamtalk.toml");
    let dep_manifest = manifest::parse_dependency_manifest_full(&dep_manifest_path)
        .wrap_err_with(|| format!("Failed to parse manifest for dependency '{name}'"))?;
    super::graph::check_package_name(
        name,
        root_name,
        &dep_manifest.package.name,
        &dep_manifest_path,
    )
}

/// Run `check` on a checkout `deps add` has just fetched, removing the
/// checkout if it fails: nothing refers to it, so a refused add leaves no
/// `_build/deps/<name>` behind.
fn discard_checkout_on_error(
    checkout: &Utf8Path,
    check: impl FnOnce() -> Result<()>,
) -> Result<()> {
    let result = check();
    if result.is_err()
        && let Err(err) = std::fs::remove_dir_all(checkout)
    {
        tracing::debug!(%checkout, error = %err, "Could not remove refused checkout");
    }
    result
}

/// Build a `GitReference` from optional tag/branch/rev flags.
fn build_git_reference(
    tag: Option<String>,
    branch: Option<String>,
    rev: Option<String>,
) -> Result<GitReference> {
    if let Some(t) = tag {
        Ok(GitReference::Tag(t))
    } else if let Some(b) = branch {
        Ok(GitReference::Branch(b))
    } else if let Some(r) = rev {
        Ok(GitReference::Rev(r))
    } else {
        miette::bail!("Git dependency requires --tag, --branch, or --rev")
    }
}

/// Append a dependency line to the `[dependencies]` section of `beamtalk.toml`.
///
/// If the `[dependencies]` section doesn't exist, it is created.
fn append_dependency_to_manifest(manifest_path: &Utf8Path, toml_fragment: &str) -> Result<()> {
    let content = std::fs::read_to_string(manifest_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{manifest_path}'"))?;

    let eol = line_ending(&content);
    // `split_inclusive` keeps each line's own terminator, so untouched lines
    // are written back byte-for-byte (CRLF stays CRLF).
    let mut lines: Vec<String> = content.split_inclusive('\n').map(str::to_string).collect();
    let with_eol = |text: &str| format!("{text}{eol}");

    let new_content = if let Some(deps_idx) = lines
        .iter()
        .position(|l| table_header_name(l) == Some("dependencies"))
    {
        // Insert before the next section header, backing up past blank lines.
        let mut insert_idx = lines
            .iter()
            .enumerate()
            .skip(deps_idx + 1)
            .find(|(_, l)| is_any_header(l) && !l.trim_start().starts_with("[["))
            .map_or(lines.len(), |(i, _)| i);
        while insert_idx > deps_idx + 1 && lines[insert_idx - 1].trim().is_empty() {
            insert_idx -= 1;
        }
        // The line before the insertion point may be an unterminated last line.
        if insert_idx > 0 && !lines[insert_idx - 1].ends_with('\n') {
            lines[insert_idx - 1].push_str(eol);
        }
        lines.insert(insert_idx, with_eol(toml_fragment));
        lines.concat()
    } else {
        // No [dependencies] section — append one
        let mut result = content.clone();
        if !result.ends_with('\n') {
            result.push_str(eol);
        }
        result.push_str(eol);
        result.push_str(&with_eol("[dependencies]"));
        result.push_str(&with_eol(toml_fragment));
        result
    };

    crate::commands::toml_utils::write_validated_manifest(manifest_path, &new_content)
}

// ---------------------------------------------------------------------------
// deps list
// ---------------------------------------------------------------------------

/// A package in `deps list`.
struct Listed {
    name: String,
    source: DependencySource,
    /// The version in `_build/deps/` or at the path, `"?"` when not there.
    version: String,
    /// The version that `beamtalk.toml` names, or for a package that it does not
    /// name the lowest one that another package names.
    named: Option<String>,
    /// The package that names `named`, unless it is `beamtalk.toml`.
    named_in: Option<Needs>,
    /// Who needs a higher version than `named`.
    raised_by: Option<Needs>,
    /// Another package that needs the version that `beamtalk.toml` names, so
    /// that the line there changes nothing.
    also_needed_by: Option<Needs>,
    /// Set when `[overrides]` says where the package comes from: who needs a
    /// version that it does not get.
    overridden: Option<Vec<super::graph::Needs>>,
}

/// A package that needs another one, and its version.
#[derive(Clone)]
struct Needs {
    package: String,
    version: String,
}

impl std::fmt::Display for Needs {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} {}", self.package, self.version)
    }
}

impl Listed {
    /// Whether the version in use is not the one that `beamtalk.toml` names.
    fn note(&self) -> Option<String> {
        if let Some(needs) = &self.overridden {
            return Some(format!("({})", super::graph::override_note(needs)));
        }
        let named_in = match &self.named_in {
            Some(by) => by.to_string(),
            None => "beamtalk.toml".to_string(),
        };
        match (&self.raised_by, &self.also_needed_by, &self.named) {
            (Some(by), _, Some(named)) => {
                Some(format!("({named_in} says {named}; raised by {by})"))
            }
            (None, Some(by), _) => Some(format!("(also needed by {by})")),
            _ => None,
        }
    }
}

/// The project's dependencies, and after them the packages it does not name
/// that are overridden, or used in a higher version than another package asked
/// for.
fn listed(project_root: &Utf8Path, manifest: &manifest::ParsedManifest) -> Result<Vec<Listed>> {
    let graph = super::discover_all_dep_roots(project_root, manifest)?;
    let mut rows = Vec::new();
    let direct = manifest.dependencies.keys().map(String::as_str);
    let others = graph
        .iter()
        .filter(|dep| !dep.is_direct)
        .map(|dep| dep.name.as_str());
    for name in direct.chain(others) {
        let Some(dep) = graph.iter().find(|dep| dep.name == name) else {
            continue;
        };
        let version = dep_version(&dep.root);
        let own = manifest.dependencies.get(name).map(|spec| &spec.source);
        // Each registry version named by another package.
        let mut needs: Vec<(&str, Needs)> = dep
            .named_by
            .iter()
            .filter_map(|by| match (&by.package, &by.source) {
                (Some(package), DependencySource::Registry { version }) => {
                    let root = &graph.iter().find(|dep| dep.name == *package)?.root;
                    let needs = Needs {
                        package: package.clone(),
                        version: dep_version(root),
                    };
                    Some((version.as_str(), needs))
                }
                _ => None,
            })
            .collect();
        needs.sort_by(|a, b| registry::compare_versions(a.0, b.0));
        let (named, named_in) = match own {
            Some(DependencySource::Registry { version }) => (Some(version.clone()), None),
            Some(_) => (None, None),
            None => needs.first().map_or((None, None), |(version, by)| {
                (Some((*version).to_string()), Some(by.clone()))
            }),
        };
        // Only what is in use counts: the manifests may have changed since.
        let needs_used = needs
            .iter()
            .find(|(needed, _)| *needed == version)
            .map(|(_, by)| by.clone());
        let raised = named
            .as_ref()
            .is_some_and(|n| registry::compare_versions(n, &version).is_lt());
        let raised_by = needs_used.clone().filter(|_| raised && !dep.overridden);
        let overridden = dep.overridden.then(|| {
            needs
                .iter()
                .filter_map(|(asked, by)| {
                    super::graph::Needs::unmet((&by.package, &by.version), asked, &version)
                })
                .collect()
        });
        if own.is_none() && raised_by.is_none() && overridden.is_none() {
            continue;
        }
        rows.push(Listed {
            name: name.to_string(),
            source: dep.source.clone(),
            also_needed_by: needs_used
                .filter(|_| own.is_some() && named.as_ref() == Some(&version) && !dep.overridden),
            overridden,
            version,
            named,
            named_in,
            raised_by,
        });
    }
    Ok(rows)
}

/// List all resolved dependencies with sources and pinned versions.
fn run_list(project_root: &Utf8Path, format: crate::commands::OutputFormat) -> Result<()> {
    let manifest_path = project_root.join("beamtalk.toml");
    let manifest = manifest::parse_manifest_full(&manifest_path)?;

    // Read the lockfile to get pinned SHAs for git deps
    let lockfile = Lockfile::read(project_root)?.unwrap_or_default();
    let rows = listed(project_root, &manifest)?;

    if format == crate::commands::OutputFormat::Json {
        let rows = rows
            .iter()
            .map(|row| dep_to_json(row, lockfile.get(&row.name)))
            .collect();
        outln!("{}", serde_json::Value::Array(rows));
        return Ok(());
    }

    if rows.is_empty() {
        outln!("No dependencies declared in beamtalk.toml");
        return Ok(());
    }

    let max_name = rows.iter().map(|row| row.name.len()).max().unwrap_or(0);
    let max_version = rows.iter().map(|row| row.version.len()).max().unwrap_or(0);
    for row in &rows {
        let source = source_info(&row.source, lockfile.get(&row.name));
        let note = row
            .note()
            .map_or_else(String::new, |note| format!("  {note}"));
        outln!(
            "  {:<max_name$}  {:<max_version$}  {source}{note}",
            row.name,
            row.version
        );
    }

    Ok(())
}

/// Where a dependency comes from, for the text of `deps list`.
fn source_info(source: &DependencySource, lock_entry: Option<&LockEntry>) -> String {
    match source {
        DependencySource::Path { path } => {
            format!("(path: {})", path.display())
        }
        DependencySource::Git { url, reference } => {
            let short_url = shorten_git_url(url);
            let ref_str = match reference {
                GitReference::Tag(t) => format!("tag: {t}"),
                GitReference::Branch(b) => format!("branch: {b}"),
                GitReference::Rev(r) => format!("rev: {}", &r[..7.min(r.len())]),
            };
            if let Some(entry) = lock_entry {
                let short_sha = &entry.resolved_sha[..7.min(entry.resolved_sha.len())];
                format!("(git: {short_url} {ref_str} @ {short_sha})")
            } else {
                format!("(git: {short_url} {ref_str})")
            }
        }
        DependencySource::Registry { version } => format_registry_source_info(version, lock_entry),
    }
}

/// One dependency as the `deps list --format json` object.
///
/// Every key is always present (`null` when it does not apply to the source
/// kind), so consumers can rely on a fixed shape. `version` is `null` when the
/// dependency's own manifest cannot be read (not yet fetched).
fn dep_to_json(row: &Listed, lock_entry: Option<&LockEntry>) -> serde_json::Value {
    let Listed {
        name,
        version,
        source,
        ..
    } = row;
    // A path dependency is never locked; ignore a stale entry for its name.
    let lock_entry = match source {
        DependencySource::Path { .. } => None,
        _ => lock_entry,
    };
    let (kind, path, url, reference, requested) = match source {
        DependencySource::Path { path } => (
            "path",
            Some(path.to_string_lossy().to_string()),
            None,
            None,
            None,
        ),
        DependencySource::Git { url, reference } => (
            "git",
            None,
            Some(url.clone()),
            Some(reference.clone()),
            None,
        ),
        DependencySource::Registry { .. } => (
            "registry",
            None,
            lock_entry.map(|e| e.url.clone()),
            lock_entry.map(|e| e.reference.clone()),
            row.named.clone(),
        ),
    };
    let ref_of = |want: &str| -> Option<String> {
        match (&reference, want) {
            (Some(GitReference::Tag(v)), "tag")
            | (Some(GitReference::Branch(v)), "branch")
            | (Some(GitReference::Rev(v)), "rev") => Some(v.clone()),
            _ => None,
        }
    };
    serde_json::json!({
        "name": name,
        "version": if version == "?" { None } else { Some(version) },
        "source": kind,
        "path": path,
        "url": url,
        "tag": ref_of("tag"),
        "branch": ref_of("branch"),
        "rev": ref_of("rev"),
        "requested_version": requested,
        "locked_sha": lock_entry.map(|e| e.resolved_sha.as_str()),
        "direct": row.named_in.is_none(),
        "raised_by": row.raised_by.as_ref().map(|by| &by.package),
        "also_needed_by": row.also_needed_by.as_ref().map(|by| &by.package),
        "overridden": row.overridden.is_some(),
    })
}

/// Try to read the version of the dependency in `dep_root` from its
/// `beamtalk.toml`.
fn dep_version(dep_root: &Utf8Path) -> String {
    let manifest_path = dep_root.join("beamtalk.toml");
    if let Ok(m) = manifest::parse_dependency_manifest_full(&manifest_path) {
        m.package.version
    } else {
        "?".to_string()
    }
}

/// Format a registry dependency's provenance for `deps list` display, e.g.
/// `(registry: github.com/jamesc/beamtalk-yaml tag: v0.2.1 @ abc1234)`.
///
/// Falls back to just the requested version when there is no lockfile entry
/// yet (e.g. a manifest edited by hand before the next resolve).
fn format_registry_source_info(version: &str, lock_entry: Option<&LockEntry>) -> String {
    let Some(entry) = lock_entry else {
        return format!("(registry: {version})");
    };

    let short_url = shorten_git_url(&entry.url);
    let ref_str = match &entry.reference {
        GitReference::Tag(t) => format!("tag: {t}"),
        GitReference::Branch(b) => format!("branch: {b}"),
        GitReference::Rev(r) => format!("rev: {}", &r[..7.min(r.len())]),
    };
    let short_sha = &entry.resolved_sha[..7.min(entry.resolved_sha.len())];
    format!("(registry: {short_url} {ref_str} @ {short_sha})")
}

/// Shorten a git URL for display (strip scheme and trailing `.git`).
fn shorten_git_url(url: &str) -> String {
    let s = url
        .strip_prefix("https://")
        .or_else(|| url.strip_prefix("http://"))
        .or_else(|| url.strip_prefix("git://"))
        .unwrap_or(url);
    s.strip_suffix(".git").unwrap_or(s).to_string()
}

// ---------------------------------------------------------------------------
// deps update
// ---------------------------------------------------------------------------

/// Update dependencies to the latest matching their spec.
///
/// For git and registry deps: re-resolves the dependency **and everything it
/// pulls in** (BT-4920) — `deps update <name>` re-resolves `<name>` and its
/// whole subtree, a bare `deps update` re-resolves every lock entry. A
/// registry dep refreshes the index and re-resolves its pinned version to a
/// fresh SHA (picks up a moved tag or a corrected index entry); the pinned
/// version itself never changes here — bumping it is a manifest edit, and
/// `deps update` then brings in the transitive versions the new one declares.
/// Lock entries the new versions no longer require are removed; a transitive
/// another direct dependency also needs stays pinned on `deps update <name>`.
/// For native deps (hex.pm and git, ADR 0072 Phase 2): clears the locked
/// versions so the next build re-resolves via rebar3 — all of them, or just
/// the named one (direct or transitive). Native locks are cleared whenever
/// `beamtalk.lock` has any, including ones only a dependency declares.
pub(super) fn run_update(env: &Env, project_root: &Utf8Path, name: Option<&str>) -> Result<()> {
    let manifest_path = project_root.join("beamtalk.toml");
    let manifest = manifest::parse_manifest_full(&manifest_path)?;

    // Determine which deps to update
    let git_deps: BTreeMap<&str, (&str, &GitReference)> = manifest
        .dependencies
        .iter()
        .filter_map(|(dep_name, spec)| {
            if let DependencySource::Git { url, reference } = &spec.source {
                Some((dep_name.as_str(), (url.as_str(), reference)))
            } else {
                None
            }
        })
        .collect();

    let registry_deps: BTreeMap<&str, &str> = manifest
        .dependencies
        .iter()
        .filter_map(|(dep_name, spec)| {
            if let DependencySource::Registry { version } = &spec.source {
                Some((dep_name.as_str(), version.as_str()))
            } else {
                None
            }
        })
        .collect();

    let old_lock = Lockfile::read(project_root)?;
    let has_native_locks = old_lock.as_ref().is_some_and(Lockfile::has_native_packages);

    if let Some(target_name) = name {
        // Update a single dep — check existence before emptiness
        if !manifest.dependencies.contains_key(target_name) {
            if unlock_native_package(env, project_root, target_name)? {
                return Ok(());
            }
            miette::bail!("Dependency '{target_name}' not found in beamtalk.toml");
        }
        if !registry_deps.contains_key(target_name) && !git_deps.contains_key(target_name) {
            miette::bail!(
                "Dependency '{target_name}' is a path dependency — \
                 only git and registry dependencies can be updated"
            );
        }
        relock(
            env,
            project_root,
            &manifest,
            old_lock.as_ref(),
            &graph::Unlock::Subtree(target_name),
            false,
        )?;
    } else {
        // Update all git and registry deps
        if git_deps.is_empty() && registry_deps.is_empty() && !has_native_locks {
            outln!("No git, registry, or native dependencies to update");
            return Ok(());
        }
        // Native locks are cleared in the same write, so the next build
        // re-resolves them via rebar3.
        relock(
            env,
            project_root,
            &manifest,
            old_lock.as_ref(),
            &graph::Unlock::All,
            has_native_locks,
        )?;
        if has_native_locks {
            outln!("Cleared native package locks — next build will re-resolve via rebar3");
        }
    }

    Ok(())
}

/// Re-resolve the part of the dependency graph `unlock` selects (BT-4920),
/// write `beamtalk.lock`, and report what moved.
///
/// The lock is written once, after the whole graph resolved: a conflict or
/// fetch failure anywhere leaves it exactly as it was.
fn relock(
    env: &Env,
    project_root: &Utf8Path,
    manifest: &manifest::ParsedManifest,
    old_lock: Option<&Lockfile>,
    unlock: &graph::Unlock<'_>,
    clear_native_locks: bool,
) -> Result<()> {
    let has_registry_locks =
        old_lock.is_some_and(|l| l.packages.values().any(|e| e.registry_version.is_some()));
    let has_registry_deps = manifest
        .dependencies
        .values()
        .any(|spec| matches!(spec.source, DependencySource::Registry { .. }));
    if has_registry_deps || has_registry_locks {
        let registry_location =
            registry::resolve_registry_location(env, project_root, manifest.registry.as_ref());
        // Refresh once for the whole batch rather than once per dependency —
        // a moved tag or corrected index entry must be picked up before
        // resolving, without N redundant index clones/pulls.
        registry::ensure_index(env, &registry_location, project_root, true)?;
    }

    let mut relocked = graph::relock_dependency_graph(env, project_root, manifest, unlock)?;
    if clear_native_locks {
        relocked.lockfile.clear_native_packages();
    }
    relocked.lockfile.write(project_root)?;

    let old_packages = old_lock.map(|l| &l.packages);
    for (dep_name, entry) in &relocked.lockfile.packages {
        if !relocked.reachable.contains(dep_name) {
            continue;
        }
        let short_sha = &entry.resolved_sha[..7.min(entry.resolved_sha.len())];
        match old_packages.and_then(|p| p.get(dep_name)) {
            Some(old) if old.resolved_sha == entry.resolved_sha && old == entry => {
                outln!("  {dep_name}: already up-to-date ({short_sha})");
            }
            Some(old) => {
                let old_short = &old.resolved_sha[..7.min(old.resolved_sha.len())];
                outln!("  {dep_name}: {old_short} -> {short_sha}");
            }
            None => outln!("  {dep_name}: resolved to {short_sha}"),
        }
    }
    if let Some(old) = old_packages {
        for dep_name in old.keys() {
            if !relocked.lockfile.packages.contains_key(dep_name) {
                outln!("  {dep_name}: removed (no longer required)");
            }
        }
    }
    for line in relocked.notes.lines() {
        outln!("{line}");
    }
    Ok(())
}

/// Unlock one native package (direct or transitive) so the next build
/// re-resolves it: drop its `beamtalk.lock` entry and its rebar3 checkout —
/// rebar3 keeps an existing checkout that no `rebar.lock` entry moves.
/// Returns `false` if no native package of that name is locked.
fn unlock_native_package(env: &Env, project_root: &Utf8Path, name: &str) -> Result<bool> {
    let is_locked = |lockfile: &Option<Lockfile>| {
        lockfile
            .as_ref()
            .is_some_and(|l| l.get_native(name).is_some())
    };
    // Cheap check first, so an unknown name never creates `_build/`.
    if !is_locked(&Lockfile::read(project_root)?) {
        return Ok(false);
    }

    let layout = beamtalk_core::build_layout::BuildLayout::new(project_root);
    // Same lock a build's native step holds while it rewrites `beamtalk.lock`
    // and touches the checkouts; read the lockfile again under it.
    let _native_build_lock =
        crate::commands::dir_lock::lock_dir(env, &layout.native_dir(), "native build")?;
    let Some(mut lockfile) = Lockfile::read(project_root)? else {
        return Ok(false);
    };
    if lockfile.native_packages.remove(name).is_none() {
        return Ok(false);
    }

    let checkout = layout.rebar_lib_dir().join(name);
    if checkout.exists() {
        std::fs::remove_dir_all(&checkout)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to remove native checkout '{checkout}'"))?;
    }
    lockfile.write(project_root)?;
    outln!("Unlocked native package '{name}' — next build will re-resolve it via rebar3");
    Ok(true)
}

#[cfg(test)]
mod tests {
    fn listed(name: &str, version: &str, source: DependencySource) -> Listed {
        Listed {
            name: name.into(),
            source,
            version: version.into(),
            named: None,
            named_in: None,
            raised_by: None,
            also_needed_by: None,
            overridden: None,
        }
    }

    #[test]
    fn dep_to_json_has_fixed_shape_for_every_source_kind() {
        let by_path = DependencySource::Path {
            path: "../p".into(),
        };
        let path = dep_to_json(&listed("p", "0.1.0", by_path.clone()), None);
        assert_eq!(path["source"], "path");
        assert_eq!(path["path"], "../p");
        assert!(path["url"].is_null() && path["locked_sha"].is_null());

        let git = dep_to_json(
            &listed(
                "g",
                "?",
                DependencySource::Git {
                    url: "https://example.com/g.git".into(),
                    reference: GitReference::Branch("main".into()),
                },
            ),
            None,
        );
        assert_eq!(git["source"], "git");
        assert_eq!(git["branch"], "main");
        assert!(git["tag"].is_null() && git["version"].is_null());

        // A stale lock entry never pins a path dependency.
        let stale = LockEntry {
            name: "p".into(),
            url: "https://example.com/p.git".into(),
            reference: GitReference::Tag("v1".into()),
            resolved_sha: "abc".into(),
            registry_version: None,
        };
        let pinned = dep_to_json(&listed("p", "0.1.0", by_path), Some(&stale));
        assert!(pinned["locked_sha"].is_null() && pinned["url"].is_null());

        let keys: Vec<_> = path.as_object().unwrap().keys().collect();
        assert_eq!(keys, git.as_object().unwrap().keys().collect::<Vec<_>>());
    }

    use super::*;
    use crate::commands::deps::lockfile::LOCKFILE_NAME;
    use crate::commands::deps::test_support::get_git_sha;
    use crate::commands::test_support::run_git;
    use crate::commands::util::to_forward_slash;
    use camino::Utf8PathBuf;
    use clap::Parser;
    use tempfile::TempDir;

    /// Create a minimal beamtalk.toml in a temp dir.
    fn create_project(name: &str) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        let content = format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();
        (dir, root)
    }

    /// Create a path dependency directory with its own beamtalk.toml.
    fn create_path_dep(parent: &Utf8Path, name: &str) -> Utf8PathBuf {
        let dep_dir = parent.join(name);
        std::fs::create_dir_all(&dep_dir).unwrap();
        let content = format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
        std::fs::write(dep_dir.join("beamtalk.toml"), content).unwrap();
        dep_dir
    }

    /// Create a local git repo with beamtalk.toml, a tag, and a branch.
    /// Returns (`TempDir`, url, `commit_sha`).
    fn create_git_dep(pkg_name: &str, version: &str) -> (TempDir, String, String) {
        create_git_dep_with_manifest_tail(pkg_name, version, "")
    }

    /// [`create_git_dep`] with `tail` (e.g. a `[dependencies]` table)
    /// appended to the package's `beamtalk.toml`.
    fn create_git_dep_with_manifest_tail(
        pkg_name: &str,
        version: &str,
        tail: &str,
    ) -> (TempDir, String, String) {
        let dir = TempDir::new().unwrap();
        let path = dir.path();

        run_git(path, &["init"]);
        run_git(path, &["config", "user.email", "test@test.com"]);
        run_git(path, &["config", "user.name", "Test"]);
        run_git(path, &["config", "commit.gpgsign", "false"]);

        let content = format!("[package]\nname = \"{pkg_name}\"\nversion = \"{version}\"\n{tail}");
        std::fs::write(path.join("beamtalk.toml"), content).unwrap();

        run_git(path, &["add", "."]);
        run_git(path, &["commit", "-m", "initial"]);
        run_git(path, &["tag", "-m", "v1.0.0", "v1.0.0"]);
        run_git(path, &["branch", "develop"]);

        let sha = get_git_sha(path);
        // file:// URLs need forward slashes. On Windows, paths don't start with
        // `/`, so we prepend one to get `file:///C:/...`. On Unix, `display()`
        // already starts with `/`, giving `file:///tmp/...`.
        let mut path_str = to_forward_slash(&path.display().to_string());
        if !path_str.starts_with('/') {
            path_str.insert(0, '/');
        }
        let url = format!("file://{path_str}");
        (dir, url, sha)
    }

    // -----------------------------------------------------------------------
    // append_dependency_to_manifest tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_append_dependency_to_manifest_new_section() {
        let (_dir, root) = create_project("my_app");
        let manifest_path = root.join("beamtalk.toml");

        append_dependency_to_manifest(&manifest_path, "utils = { path = \"../utils\" }").unwrap();

        let content = std::fs::read_to_string(&manifest_path).unwrap();
        assert!(content.contains("[dependencies]"));
        assert!(content.contains("utils = { path = \"../utils\" }"));
        let _: toml::Value = toml::from_str(&content).unwrap();
    }

    #[test]
    fn test_append_dependency_to_existing_section() {
        let (_dir, root) = create_project("my_app");
        let manifest_path = root.join("beamtalk.toml");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"../utils\" }
";
        std::fs::write(&manifest_path, content).unwrap();

        append_dependency_to_manifest(
            &manifest_path,
            "json = { git = \"https://example.com/json\", tag = \"v1.0\" }",
        )
        .unwrap();

        let new_content = std::fs::read_to_string(&manifest_path).unwrap();
        assert!(new_content.contains("utils = { path = \"../utils\" }"));
        assert!(new_content.contains("json = { git = \"https://example.com/json\""));
        let _: toml::Value = toml::from_str(&new_content).unwrap();
    }

    #[test]
    fn test_append_dependency_before_next_section() {
        let (_dir, root) = create_project("my_app");
        let manifest_path = root.join("beamtalk.toml");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"../utils\" }

[application]
supervisor = \"AppSup\"
";
        std::fs::write(&manifest_path, content).unwrap();

        append_dependency_to_manifest(&manifest_path, "http = { path = \"../http\" }").unwrap();

        let new_content = std::fs::read_to_string(&manifest_path).unwrap();
        assert!(new_content.contains("utils = { path = \"../utils\" }"));
        assert!(new_content.contains("http = { path = \"../http\" }"));
        assert!(new_content.contains("[application]"));
        let _: toml::Value = toml::from_str(&new_content).unwrap();
    }

    // -----------------------------------------------------------------------
    // Helper function tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_shorten_git_url() {
        assert_eq!(
            shorten_git_url("https://github.com/jamesc/beamtalk-json.git"),
            "github.com/jamesc/beamtalk-json"
        );
        assert_eq!(
            shorten_git_url("https://github.com/jamesc/beamtalk-json"),
            "github.com/jamesc/beamtalk-json"
        );
        assert_eq!(
            shorten_git_url("git://example.com/repo.git"),
            "example.com/repo"
        );
    }

    #[test]
    fn test_build_git_reference_tag() {
        let r = build_git_reference(Some("v1.0".to_string()), None, None).unwrap();
        assert_eq!(r, GitReference::Tag("v1.0".to_string()));
    }

    #[test]
    fn test_build_git_reference_branch() {
        let r = build_git_reference(None, Some("main".to_string()), None).unwrap();
        assert_eq!(r, GitReference::Branch("main".to_string()));
    }

    #[test]
    fn test_build_git_reference_rev() {
        let r = build_git_reference(None, None, Some("abc123".to_string())).unwrap();
        assert_eq!(r, GitReference::Rev("abc123".to_string()));
    }

    #[test]
    fn test_build_git_reference_none_errors() {
        assert!(build_git_reference(None, None, None).is_err());
    }

    // -----------------------------------------------------------------------
    // deps add tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_add_path_dep_validates_existence() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let result = run_add(
            env,
            &root,
            "missing_dep",
            Some("../nonexistent"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("does not exist"), "Error: {err}");
    }

    #[test]
    fn test_add_path_dep_validates_manifest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");

        // Create a dep directory without beamtalk.toml
        std::fs::create_dir_all(root.join("nodeps")).unwrap();

        let result = run_add(
            env,
            &root,
            "nodeps",
            Some("nodeps"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("beamtalk.toml"),
            "Should mention missing manifest: {err}"
        );
    }

    #[test]
    fn test_add_path_dep_success() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        create_path_dep(&root, "utils");

        let result = run_add(
            env,
            &root,
            "utils",
            Some("utils"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(content.contains("[dependencies]"));
        assert!(content.contains("utils = { path = \"utils\" }"));
    }

    /// BT-5076: a backslash in the path (a Windows `..\\lib\\foo`) used to produce
    /// an invalid TOML escape and fail with "this is a bug".
    #[cfg(unix)] // a literal backslash is a legal directory-name character on Unix
    #[test]
    fn test_add_path_dep_with_backslash_is_escaped() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        // The directory is `lib\foo`; the package in it is `foo`, as the
        // dependency key says (`deps add` reads its manifest, BT-5390).
        let dep_dir = root.join("lib\\foo");
        std::fs::create_dir_all(&dep_dir).unwrap();
        std::fs::write(
            dep_dir.join("beamtalk.toml"),
            "[package]\nname = \"foo\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();

        run_add(
            env,
            &root,
            "foo",
            Some("lib\\foo"),
            None,
            None,
            None,
            None,
            None,
        )
        .unwrap();

        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(
            content.contains(r#"foo = { path = "lib\\foo" }"#),
            "{content}"
        );
        let parsed: toml::Value = toml::from_str(&content).unwrap();
        assert_eq!(
            parsed["dependencies"]["foo"]["path"].as_str(),
            Some("lib\\foo")
        );
    }

    #[test]
    fn test_append_dependency_preserves_crlf() {
        let (_dir, root) = create_project("my_app");
        let manifest_path = root.join("beamtalk.toml");
        let content = "[package]\r\nname = \"my_app\"\r\nversion = \"0.1.0\"\r\n\r\n[dependencies]\r\nutils = { path = \"../utils\" }\r\n\r\n[stubs]\r\npath = \"stubs/\"\r\n";
        std::fs::write(&manifest_path, content).unwrap();

        append_dependency_to_manifest(&manifest_path, "json = { path = \"../json\" }").unwrap();

        let new_content = std::fs::read_to_string(&manifest_path).unwrap();
        assert!(
            !new_content.replace("\r\n", "").contains('\n'),
            "bare LF: {new_content:?}"
        );
        assert!(new_content.contains("json = { path = \"../json\" }\r\n\r\n[stubs]"));
        let _: toml::Value = toml::from_str(&new_content).unwrap();

        // No [dependencies] section, no trailing newline.
        std::fs::write(
            &manifest_path,
            "[package]\r\nname = \"my_app\"\r\nversion = \"0.1.0\"",
        )
        .unwrap();
        append_dependency_to_manifest(&manifest_path, "json = { path = \"../json\" }").unwrap();
        let new_content = std::fs::read_to_string(&manifest_path).unwrap();
        assert!(
            !new_content.replace("\r\n", "").contains('\n'),
            "bare LF: {new_content:?}"
        );
    }

    #[test]
    fn test_append_dependency_to_header_with_trailing_comment() {
        let (_dir, root) = create_project("my_app");
        let manifest_path = root.join("beamtalk.toml");
        let content = "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n\n[dependencies] # runtime deps\nutils = { path = \"../utils\" }\n";
        std::fs::write(&manifest_path, content).unwrap();

        append_dependency_to_manifest(&manifest_path, "json = { path = \"../json\" }").unwrap();

        let new_content = std::fs::read_to_string(&manifest_path).unwrap();
        assert_eq!(
            new_content.matches("[dependencies]").count(),
            1,
            "{new_content}"
        );
        let parsed: toml::Value = toml::from_str(&new_content).unwrap();
        assert!(parsed["dependencies"]["json"].is_table());
        assert!(parsed["dependencies"]["utils"].is_table());
    }

    /// BT-5076: the lock entry is written after the manifest edit, so a failed
    /// manifest edit leaves no orphan lock entry.
    #[test]
    fn test_add_git_dep_failed_manifest_edit_leaves_no_lock_entry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_git_dir, url, _sha) = create_git_dep("jsonlib", "1.0.0");
        // `[dependencies]` as a non-table makes the edited manifest invalid.
        std::fs::write(
            root.join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n\n[dependencies]\n[dependencies.jsonlib]\nbroken = true\n",
        )
        .unwrap();
        let before = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();

        let result = run_add(
            env,
            &root,
            "jsonlib",
            None,
            Some(&url),
            None,
            Some("v1.0.0".into()),
            None,
            None,
        );

        assert!(result.is_err());
        assert!(!root.join("beamtalk.lock").exists(), "orphan lock entry");
        assert_eq!(
            std::fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
            before
        );
    }

    #[test]
    fn test_add_rejects_duplicate() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        create_path_dep(&root, "utils");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"utils\" }
";
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_add(
            env,
            &root,
            "utils",
            Some("utils"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("already exists"), "Error: {err}");
    }

    #[test]
    fn test_add_rejects_invalid_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let result = run_add(
            env,
            &root,
            "BadName",
            Some("whatever"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("Invalid dependency name"), "Error: {err}");
    }

    #[test]
    fn test_add_rejects_self_dependency() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let result = run_add(
            env,
            &root,
            "my_app",
            Some("somewhere"),
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("this package itself"), "Error: {err}");
    }

    #[test]
    fn test_add_git_dep_with_tag() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_git_dir, url, _sha) = create_git_dep("json_lib", "1.0.0");

        let result = run_add(
            env,
            &root,
            "json_lib",
            None,
            Some(&url),
            None,
            Some("v1.0.0".to_string()),
            None,
            None,
        );
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        // Verify manifest was updated
        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(content.contains("json_lib"));
        assert!(content.contains(&url));
        assert!(content.contains("v1.0.0"));

        // Verify lockfile was created
        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("json_lib"));
        assert!(lock_content.contains("tag:v1.0.0"));
    }

    /// BT-5399: `deps add NAME --git` refuses a package whose own name is not
    /// NAME, before writing anything, and leaves no checkout behind.
    #[test]
    fn test_add_git_dep_rejects_mismatched_package_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("consumer");
        let before = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        let (_git_dir, url, _sha) = create_git_dep("libdep", "1.0.0");

        let err = run_add(
            env,
            &root,
            "wrongname",
            None,
            Some(&url),
            None,
            Some("v1.0.0".to_string()),
            None,
            None,
        )
        .unwrap_err();
        let msg = err.to_string();
        assert!(msg.contains("mismatched package name"), "{msg}");
        assert!(msg.contains("libdep"), "{msg}");
        assert_eq!(
            std::fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
            before
        );
        assert!(!root.join(LOCKFILE_NAME).exists());
        assert!(
            !beamtalk_core::build_layout::BuildLayout::new(&root)
                .dep_checkout_dir("wrongname")
                .exists(),
            "a refused add left its checkout behind"
        );
    }

    /// BT-5403: `deps add NAME --path DIR` refuses a directory whose package
    /// is not NAME (including the project itself under another name).
    #[test]
    fn test_add_path_dep_rejects_mismatched_package_name() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("selfdep");
        create_path_dep(&root, "utils");
        let before = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();

        for (name, path, found) in [("other", ".", "selfdep"), ("helpers", "utils", "utils")] {
            let err =
                run_add(env, &root, name, Some(path), None, None, None, None, None).unwrap_err();
            let msg = err.to_string();
            assert!(msg.contains("mismatched package name"), "{name}: {msg}");
            assert!(msg.contains(name) && msg.contains(found), "{name}: {msg}");
            assert_eq!(
                std::fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
                before
            );
        }
    }

    // -----------------------------------------------------------------------
    // deps add — registry dependencies
    // -----------------------------------------------------------------------
    //
    // These use a local-directory registry index and `file://` git repos —
    // no network access, mirroring `deps/graph.rs`'s registry test pattern.

    /// Create a local registry index directory holding one package entry.
    fn create_registry_index(pkg_name: &str, entry_toml: &str) -> (TempDir, Utf8PathBuf) {
        let dir = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        std::fs::create_dir_all(root.join("packages")).unwrap();
        std::fs::write(
            root.join("packages").join(format!("{pkg_name}.toml")),
            entry_toml,
        )
        .unwrap();
        (dir, root)
    }

    /// Point a project's `beamtalk.toml` at a local registry index directory.
    fn set_registry_url(root: &Utf8Path, index_root: &Utf8Path) {
        let manifest_path = root.join("beamtalk.toml");
        let content = std::fs::read_to_string(&manifest_path).unwrap();
        let updated = format!("{content}\n[registry]\nurl = '{index_root}'\n");
        std::fs::write(&manifest_path, updated).unwrap();
    }

    /// Build a single-release registry index entry pointing at a real
    /// `file://` git repo tagged `v1.0.0` (matching `create_git_dep`'s fixed
    /// tag), and point `root`'s manifest at that index.
    fn setup_registry_dep(
        root: &Utf8Path,
        pkg_name: &str,
    ) -> (TempDir, Utf8PathBuf, TempDir, String) {
        let (git_dir, url, _sha) = create_git_dep(pkg_name, "1.0.0");
        let entry = format!(
            "name = \"{pkg_name}\"\n\n[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"
        );
        let (index_dir, index_root) = create_registry_index(pkg_name, &entry);
        set_registry_url(root, &index_root);
        (index_dir, index_root, git_dir, url)
    }

    #[test]
    fn test_add_registry_dep_with_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, url) = setup_registry_dep(&root, "yaml");

        let result = run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        );
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(
            content.contains("yaml = \"1.0.0\""),
            "manifest should have the bare-string fragment: {content}"
        );

        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("yaml"));
        assert!(lock_content.contains(&url));
        assert!(
            lock_content.contains("version = \"1.0.0\""),
            "lock entry should record the registry version: {lock_content}"
        );
    }

    #[test]
    fn test_add_registry_dep_without_version_uses_latest() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        let result = run_add(env, &root, "yaml", None, None, None, None, None, None);
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(
            content.contains("yaml = \"1.0.0\""),
            "should pin the latest (only) published version: {content}"
        );
    }

    /// BT-5390 (uat J3): `deps add` pins the dependency's whole closure, not
    /// only the dependency itself. `web` (like buccaneer) declares a registry
    /// dependency of its own, `http` (like catalina); both must be locked
    /// straight after `deps add`, before any build.
    #[test]
    fn test_add_registry_dep_locks_its_transitive_closure() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_http_git, http_url, http_sha) = create_git_dep("http", "1.0.0");
        let (_web_git, web_url, _web_sha) = create_git_dep_with_manifest_tail(
            "web",
            "1.0.0",
            "\n[dependencies]\nhttp = \"1.0.0\"\n",
        );
        let index = TempDir::new().unwrap();
        let index_root = Utf8PathBuf::from_path_buf(index.path().to_path_buf()).unwrap();
        std::fs::create_dir_all(index_root.join("packages")).unwrap();
        for (pkg, url) in [("web", &web_url), ("http", &http_url)] {
            std::fs::write(
                index_root.join("packages").join(format!("{pkg}.toml")),
                format!("name = \"{pkg}\"\n\n[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n"),
            )
            .unwrap();
        }
        set_registry_url(&root, &index_root);

        let result = run_add(env, &root, "web", None, None, None, None, None, None);
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let lock = Lockfile::read(&root)
            .unwrap()
            .expect("beamtalk.lock written");
        let locked: Vec<&str> = lock.packages.keys().map(String::as_str).collect();
        assert_eq!(locked, ["http", "web"], "the closure is pinned");
        let http = lock.get("http").unwrap();
        assert_eq!(http.resolved_sha, http_sha);
        assert_eq!(
            http.registry_version.as_ref().map(|v| v.version.as_str()),
            Some("1.0.0")
        );
    }

    /// BT-5390: when the closure cannot be resolved, `deps add` changes
    /// neither `beamtalk.toml` nor `beamtalk.lock`.
    #[test]
    fn test_add_dep_with_unresolvable_transitive_changes_nothing() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_web_git, web_url, _web_sha) = create_git_dep_with_manifest_tail(
            "web",
            "1.0.0",
            "\n[dependencies]\nmissing = { git = \"file:///nonexistent/missing\", tag = \"v1\" }\n",
        );
        let manifest_before = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();

        let result = run_add(
            env,
            &root,
            "web",
            None,
            Some(&web_url),
            None,
            Some("v1.0.0".into()),
            None,
            None,
        );

        assert!(
            result.is_err(),
            "an unresolvable transitive must fail the add"
        );
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("left unchanged"), "Error: {err}");
        assert_eq!(
            std::fs::read_to_string(root.join("beamtalk.toml")).unwrap(),
            manifest_before
        );
        assert!(
            !root.join(LOCKFILE_NAME).exists(),
            "no lockfile left behind"
        );
    }

    /// Minimal parser wrapping `DepsCommand`, for exercising clap's own
    /// argument-group constraints (`requires`/`conflicts_with`) directly,
    /// independent of `run_add`'s runtime logic.
    #[derive(Debug, clap::Parser)]
    struct DepsCli {
        #[command(subcommand)]
        cmd: DepsCommand,
    }

    #[test]
    fn test_add_tag_without_git_is_rejected_by_clap() {
        // `--tag`/`--branch`/`--rev` only make sense alongside `--git`; without
        // it, `run_add` falls into the registry-resolution arm and would
        // otherwise silently discard the ref instead of erroring.
        let err = DepsCli::try_parse_from(["deps", "add", "yaml", "--tag", "v1.0.0"])
            .expect_err("clap should reject --tag without --git");
        let msg = err.to_string();
        assert!(
            msg.contains("--git") || msg.contains("required arguments"),
            "expected a missing-requirement error: {msg}"
        );
    }

    #[test]
    fn test_add_registry_dep_latest_rejects_malformed_index_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        // The index is third-party data (the same threat model for the git
        // URLs it hands out applies equally to the version string): a
        // malformed `version` in the index must not reach the manifest
        // unvalidated just because `--version` was omitted. The bad version
        // must be caught before any git clone is attempted, so a bogus `git`
        // field here is fine — it's never touched.
        let (_dir, root) = create_project("my_app");
        let entry =
            "name = \"yaml\"\n\n[[versions]]\nversion = \"1.0\"\ngit = \"file:///nonexistent\"\n";
        let (_index_dir, index_root) = create_registry_index("yaml", entry);
        set_registry_url(&root, &index_root);

        let result = run_add(env, &root, "yaml", None, None, None, None, None, None);
        assert!(result.is_err(), "malformed index version must be rejected");
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("exact version"), "Error: {err}");

        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(
            !content.contains("yaml"),
            "manifest must not gain a fragment for a rejected version: {content}"
        );
    }

    #[test]
    fn test_add_registry_dep_unknown_package() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, index_root) = create_registry_index("yaml", "name = \"yaml\"\n");
        set_registry_url(&root, &index_root);

        let result = run_add(
            env,
            &root,
            "does_not_exist",
            None,
            None,
            None,
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("not found in the registry"), "Error: {err}");
    }

    #[test]
    fn test_add_registry_dep_unknown_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        let result = run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("9.9.9"),
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("Available versions"), "Error: {err}");
    }

    #[test]
    fn test_add_registry_dep_rejects_malformed_version() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        let result = run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0"),
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(
            err.contains("exact version"),
            "should reject a non major.minor.patch version: {err}"
        );
    }

    #[test]
    fn test_add_registry_dep_version_mismatch_is_an_error() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        // The index claims "1.0.0", but the tag it points at (defaulting to
        // "v1.0.0", matching `create_git_dep`'s fixed tag) actually declares
        // "2.0.0" — a packaging error the index alone can't catch.
        let (_git_dir, url, _sha) = create_git_dep("yaml", "2.0.0");
        let entry =
            format!("name = \"yaml\"\n\n[[versions]]\nversion = \"1.0.0\"\ngit = \"{url}\"\n");
        let (_index_dir, index_root) = create_registry_index("yaml", &entry);
        set_registry_url(&root, &index_root);

        let result = run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        );
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("version mismatch"), "Error: {err}");

        // A failed add must not leave a dangling manifest entry.
        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        assert!(!content.contains("yaml"), "manifest: {content}");
    }

    // -----------------------------------------------------------------------
    // deps list tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_list_no_deps() {
        let (_dir, root) = create_project("my_app");
        let result = run_list(&root, crate::commands::OutputFormat::Text);
        assert!(result.is_ok());
    }

    #[test]
    fn test_list_with_path_dep() {
        let (_dir, root) = create_project("my_app");
        create_path_dep(&root, "utils");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"utils\" }
";
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_list(&root, crate::commands::OutputFormat::Text);
        assert!(result.is_ok());
    }

    #[test]
    fn test_list_with_registry_dep() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        )
        .unwrap();

        let result = run_list(&root, crate::commands::OutputFormat::Text);
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());
    }

    // -----------------------------------------------------------------------
    // format_registry_source_info tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_format_registry_source_info_with_lock_entry() {
        let entry = LockEntry {
            name: "yaml".to_string(),
            url: "https://github.com/jamesc/beamtalk-yaml".to_string(),
            reference: GitReference::Tag("v0.2.1".to_string()),
            resolved_sha: "abc1234def5678".to_string(),
            registry_version: Some(super::super::lockfile::RegistryVersion {
                version: "0.2.1".to_string(),
                registry: Some("https://github.com/jamesc/beamtalk-registry".to_string()),
            }),
        };
        assert_eq!(
            format_registry_source_info("0.2.1", Some(&entry)),
            "(registry: github.com/jamesc/beamtalk-yaml tag: v0.2.1 @ abc1234)"
        );
    }

    #[test]
    fn test_format_registry_source_info_without_lock_entry() {
        assert_eq!(
            format_registry_source_info("0.2.1", None),
            "(registry: 0.2.1)"
        );
    }

    // -----------------------------------------------------------------------
    // deps update tests
    // -----------------------------------------------------------------------

    #[test]
    fn test_update_no_git_deps() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        create_path_dep(&root, "utils");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"utils\" }
";
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_update(env, &root, None);
        assert!(result.is_ok());
    }

    #[test]
    fn test_update_unlocks_single_native_package() {
        use super::super::lockfile::NativePackageLock;

        let env = &beamtalk_cli::env::Env::from_process();

        let (_dir, root) = create_project("my_app");
        let mut lockfile = Lockfile::new();
        lockfile.insert_native(NativePackageLock::hex("gun", "2.1.0", "A").at_level(0));
        lockfile.insert_native(NativePackageLock::hex("cowlib", "2.13.0", "B").at_level(1));
        lockfile.write(&root).unwrap();
        let checkout = beamtalk_core::build_layout::BuildLayout::new(&root)
            .rebar_lib_dir()
            .join("cowlib");
        std::fs::create_dir_all(&checkout).unwrap();

        // `cowlib` is transitive — not in beamtalk.toml — but can be unlocked.
        run_update(env, &root, Some("cowlib")).unwrap();

        let lockfile = Lockfile::read(&root).unwrap().unwrap();
        assert!(lockfile.get_native("cowlib").is_none());
        assert!(lockfile.get_native("gun").is_some());
        assert!(!checkout.exists(), "the stale checkout must be removed");
    }

    /// Native locks are cleared even when only a dependency (not the root
    /// manifest) declares native dependencies.
    #[test]
    fn test_update_clears_native_locks_without_root_native_deps() {
        use super::super::lockfile::NativePackageLock;

        let env = &beamtalk_cli::env::Env::from_process();

        let (_dir, root) = create_project("my_app");
        let mut lockfile = Lockfile::new();
        lockfile.insert_native(NativePackageLock::hex("gun", "2.1.0", "A").at_level(0));
        lockfile.write(&root).unwrap();

        run_update(env, &root, None).unwrap();

        assert!(
            Lockfile::read(&root)
                .unwrap()
                .is_none_or(|l| !l.has_native_packages())
        );
    }

    #[test]
    fn test_update_rejects_unknown_dep() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let result = run_update(env, &root, Some("nonexistent"));
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("not found"), "Error: {err}");
    }

    #[test]
    fn test_update_rejects_path_dep() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        create_path_dep(&root, "utils");

        let content = "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
utils = { path = \"utils\" }
";
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_update(env, &root, Some("utils"));
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("path dependency"), "Error: {err}");
    }

    #[test]
    fn test_update_git_dep() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_git_dir, url, _sha) = create_git_dep("json_lib", "1.0.0");

        let content = format!(
            "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
json_lib = {{ git = \"{url}\", branch = \"develop\" }}
"
        );
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_update(env, &root, Some("json_lib"));
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        // Verify lockfile was created/updated
        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("json_lib"));
    }

    #[test]
    fn test_update_all_git_deps() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_git_dir1, url1, _sha1) = create_git_dep("dep_a", "1.0.0");
        let (_git_dir2, url2, _sha2) = create_git_dep("dep_b", "2.0.0");

        let content = format!(
            "\
[package]
name = \"my_app\"
version = \"0.1.0\"

[dependencies]
dep_a = {{ git = \"{url1}\", branch = \"develop\" }}
dep_b = {{ git = \"{url2}\", tag = \"v1.0.0\" }}
"
        );
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_update(env, &root, None);
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("dep_a"));
        assert!(lock_content.contains("dep_b"));
    }

    // -----------------------------------------------------------------------
    // deps update — registry dependencies
    // -----------------------------------------------------------------------

    #[test]
    fn test_update_registry_dep_reresolves_sha() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, url) = setup_registry_dep(&root, "yaml");

        run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        )
        .unwrap();

        let result = run_update(env, &root, Some("yaml"));
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        // The pinned version is untouched — only the resolved SHA may move.
        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("yaml"));
        assert!(lock_content.contains(&url));
        assert!(lock_content.contains("version = \"1.0.0\""));
    }

    #[test]
    fn test_update_all_includes_registry_deps() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");
        let (_git_dir2, url2, _sha2) = create_git_dep("dep_b", "2.0.0");

        run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        )
        .unwrap();
        run_add(
            env,
            &root,
            "dep_b",
            None,
            Some(&url2),
            None,
            Some("v1.0.0".to_string()),
            None,
            None,
        )
        .unwrap();

        let result = run_update(env, &root, None);
        assert!(result.is_ok(), "Error: {:?}", result.unwrap_err());

        let lock_content = std::fs::read_to_string(root.join(LOCKFILE_NAME)).unwrap();
        assert!(lock_content.contains("yaml"));
        assert!(lock_content.contains("dep_b"));
    }

    #[test]
    fn test_update_registry_dep_unknown_version_is_an_error() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, _index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        )
        .unwrap();

        // Simulate the version having been removed from the index after it
        // was pinned — a real scenario `deps update` should surface clearly.
        let content = std::fs::read_to_string(root.join("beamtalk.toml")).unwrap();
        let content = content.replace("yaml = \"1.0.0\"", "yaml = \"9.9.9\"");
        std::fs::write(root.join("beamtalk.toml"), content).unwrap();

        let result = run_update(env, &root, Some("yaml"));
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("Available versions"), "Error: {err}");
    }

    #[test]
    fn test_update_registry_dep_version_mismatch_is_an_error() {
        let env = &beamtalk_cli::env::Env::from_process();
        let (_dir, root) = create_project("my_app");
        let (_index_dir, index_root, _git_dir, _url) = setup_registry_dep(&root, "yaml");

        run_add(
            env,
            &root,
            "yaml",
            None,
            None,
            Some("1.0.0"),
            None,
            None,
            None,
        )
        .unwrap();

        // Simulate the index later being repointed at a repo that still
        // tags "v1.0.0" (the default `deps update` re-resolves to) but whose
        // beamtalk.toml declares a different version — a packaging error
        // `deps update`'s re-resolve should catch, not silently relock.
        let (_bad_git_dir, bad_url, _sha) = create_git_dep("yaml", "2.0.0");
        let bad_entry =
            format!("name = \"yaml\"\n\n[[versions]]\nversion = \"1.0.0\"\ngit = \"{bad_url}\"\n");
        std::fs::write(index_root.join("packages").join("yaml.toml"), bad_entry).unwrap();

        let result = run_update(env, &root, Some("yaml"));
        assert!(result.is_err());
        let err = format!("{:?}", result.unwrap_err());
        assert!(err.contains("version mismatch"), "Error: {err}");
    }
}
