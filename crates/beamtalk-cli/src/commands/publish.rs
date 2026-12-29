// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk publish` — tag and publish a release to the package registry.
//!
//! **DDD Context:** Build System
//!
//! ```bash
//! beamtalk version bump minor
//! git commit -am "release 0.3.0"
//! beamtalk publish
//! ```
//!
//! Publishing a version `X.Y.Z` of package `name`:
//! 1. Preflights: clean working tree, an `origin` remote, tag `vX.Y.Z`
//!    absent both locally and on `origin`, and the version not already
//!    recorded in the registry index (the index is refreshed first).
//! 2. Creates an annotated tag `vX.Y.Z` and pushes it to `origin`.
//! 3. Updates the registry index — creating `packages/{name}.toml` for a
//!    first release, or appending a `[[versions]]` entry for a subsequent
//!    one — and commits/pushes the index (when it is git-backed).
//!
//! The registry the release publishes to is resolved through the same
//! priority chain dependency resolution uses (`BEAMTALK_REGISTRY` →
//! `[registry] url` in the library's own manifest → the default registry —
//! see `deps::registry::resolve_registry_location`), so publishing and
//! consuming a package always agree on which index is authoritative.

use crate::commands::dir_lock::DirLock;
use beamtalk_cli::env::Env;
use beamtalk_process::{errln, out, outln};
use camino::Utf8Path;
use miette::{IntoDiagnostic, Result, WrapErr};

use crate::commands::deps::registry::{self, RegistryEntry, RegistryLocation};
use crate::commands::git_exec;
use crate::commands::publish_checks;
use crate::commands::toml_utils::escape_toml_string;
use crate::commands::util::find_project_root;
use beamtalk_package::manifest::{self, PackageManifest, validate_exact_version};

/// Run `beamtalk publish`.
///
/// # Errors
///
/// Returns an error if any preflight fails (dirty working tree, missing
/// `origin` remote, the tag or version already exists), or if creating the
/// tag, pushing it, or updating the registry index fails.
pub fn run(env: &Env, dry_run: bool) -> Result<()> {
    let project_root = find_project_root()?;
    let manifest_path = project_root.join("beamtalk.toml");
    let manifest = manifest::parse_manifest_full(&manifest_path)?;

    let name = &manifest.package.name;
    let version = &manifest.package.version;

    ensure_publishable_version(name, version)?;
    let tag = format!("v{version}");

    // Preflight 1: clean working tree.
    ensure_clean_working_tree(&project_root)?;

    // Preflight 2: an `origin` remote exists — its URL becomes the index
    // entry's `git` field, so it must be resolved before the tag-absence
    // check below (which queries `origin` over `git ls-remote`).
    let origin_url = get_origin_remote_url(&project_root)?;

    // Preflight 3: resolve the registry index and check whether `version` is
    // already recorded there. Refresh the index first so this always sees
    // the latest state, not a stale local clone from an earlier `deps`
    // resolution.
    //
    // This must run *before* the tag-absence check below: a tag that already
    // exists on `origin` is ambiguous by itself — it means either "this
    // version is already published" (it's in the index — bump the version)
    // or "a previous `publish` pushed the tag but died before updating the
    // index" (it's *not* in the index — that's a partial failure, recover it
    // manually, see docs/beamtalk-packages.md, "If step 3 fails"). Knowing
    // the index state up front is what lets the tag-absence check tell those
    // two cases apart instead of always blaming the version.
    let location =
        registry::resolve_registry_location(env, &project_root, manifest.registry.as_ref());
    // The index entry's `git` URL is read back by every consumer under the
    // registry rules (https/ssh; file:// only for a local registry): refuse to
    // publish an entry nobody could resolve.
    manifest::validate_registry_release_url(
        name,
        &origin_url,
        registry::is_local_registry(&location),
    )?;
    let index_root = registry::ensure_fresh_index(env, &location, &project_root)?;
    // A corrupt cached entry is re-cloned like any other registry read
    // (BT-5730); the entry is then written into the fresh clone.
    let (index_root, existing_entry) =
        registry::read_entry_recovering(env, &location, &project_root, index_root, name)?;
    let version_recorded = existing_entry
        .as_ref()
        .is_some_and(|entry| entry.find_version(version).is_some());
    // A version recorded in the on-disk entry only really counts as
    // *published* once it's committed to the index repository — otherwise
    // this is reading back a previous `publish`'s partial failure:
    // `write_index_entry` succeeded but `git add`/`git commit`
    // (`commit_and_push_index`) never landed, so the file sits in the index
    // clone staged or untracked. Without this check, that leftover file
    // would make a retry falsely report "already published" and tell the
    // user to bump the version — permanently orphaning the tagged release.
    let version_published = version_recorded && is_entry_committed(&index_root, name, &location)?;

    // Preflight 4: the release tag doesn't already exist, locally or on
    // origin — unless the tag is on origin and `version_published` is
    // false, which is the partial-failure case described above.
    ensure_tag_absent(
        env,
        &project_root,
        &tag,
        name,
        version,
        version_published,
        &location,
        &index_root,
    )?;

    // Preflight 5: guards the (unusual) case where the tag doesn't exist at
    // all — locally or on `origin` — yet the version is already recorded in
    // the index, e.g. because the tag was deleted by hand after a successful
    // publish.
    if version_published {
        miette::bail!(
            "Version '{version}' of package '{name}' is already published in the \
             registry ({location}).\n\n  \
             Bump the version first: beamtalk version bump patch"
        );
    }

    // Preflight 6: for a git-backed registry, resolve the identity that will
    // author the index commit *before* anything is mutated. The index lives
    // in a separate clone from the project (typically
    // `_build/registry/index/`), so it does not inherit an identity the user
    // configured only locally in their project repo — checking this only at
    // commit time would mean failing after the release tag is already live
    // on `origin` and `beamtalk publish` refuses to re-run (the tag-absence
    // preflight above would then block a retry).
    let git_identity = match &location {
        RegistryLocation::Git(_) => Some(get_git_identity(&project_root)?),
        RegistryLocation::LocalDir(_) => None,
    };

    let entry_path = index_root.join("packages").join(format!("{name}.toml"));
    let release = Release::of(&manifest.package, &origin_url, &tag);
    let render = |existing: Option<&RegistryEntry>| {
        render_index_entry_content(
            name,
            manifest.package.description.as_deref(),
            manifest.package.licenses.as_deref().unwrap_or_default(),
            &release,
            existing,
            &entry_path,
        )
    };
    let new_entry_content = render(existing_entry.as_ref())?;

    for warning in publish_checks::warnings(
        &project_root,
        &manifest,
        &origin_url,
        existing_entry.as_ref(),
    ) {
        errln!("warning: {warning}");
    }

    if dry_run {
        print_dry_run(
            &tag,
            &origin_url,
            existing_entry.is_some(),
            &entry_path,
            &new_entry_content,
        );
        return Ok(());
    }

    create_and_push_tag(env, &project_root, &tag, version)?;

    // The lock is held until the entry is pushed.
    let _lock = write_entry_from_current(env, &location, &project_root, name, &entry_path, render)
        .wrap_err_with(|| {
            // A first release needs the whole file: a lone `[[versions]]` block
            // has no `name`.
            let addition = if existing_entry.is_none() {
                new_entry_content.clone()
            } else {
                render_version_block(&release)
            };
            let first_release = existing_entry.is_none();
            unwritten_entry_help(&tag, &location, &entry_path, first_release, &addition)
        })?;
    record_entry(
        env,
        &location,
        &index_root,
        name,
        version,
        git_identity,
        &entry_path,
    )?;

    outln!("Published {name} v{version}");
    Ok(())
}

// ---------------------------------------------------------------------------
// Preflight checks
// ---------------------------------------------------------------------------

/// Ensure `version` is one that a project can depend on.
///
/// The tag and the index entry are permanent and consumers can only depend
/// on `major.minor.patch`, so a version like `1.0` or `1.0.0-rc1` would be
/// published and then be unusable. Check before anything is mutated.
fn ensure_publishable_version(name: &str, version: &str) -> Result<()> {
    if let Err(reason) = validate_exact_version(version) {
        miette::bail!(
            "Cannot publish '{name}': version '{version}' is not publishable — {reason}.\n\n  \
             Registry versions must be exactly major.minor.patch, e.g.: beamtalk version 1.0.0"
        );
    }
    Ok(())
}

/// Ensure the git working tree has no uncommitted changes (staged or unstaged).
fn ensure_clean_working_tree(project_root: &Utf8Path) -> Result<()> {
    let output =
        git_exec::run_local_unchecked(&["status", "--porcelain"], project_root.as_std_path())
            .into_diagnostic()
            .wrap_err("Failed to run 'git status'")?;

    if !output.success {
        let stderr = &output.stderr;
        miette::bail!(
            "Failed to check git status in '{project_root}':\n{stderr}\n\n  \
             Is this a git repository?"
        );
    }

    if !output.stdout.is_empty() {
        miette::bail!(
            "The git working tree has uncommitted changes — commit or stash them before \
             publishing:\n\n{}",
            output.stdout
        );
    }

    Ok(())
}

/// Read the `origin` remote's URL — it becomes the registry index entry's
/// `git` field.
fn get_origin_remote_url(project_root: &Utf8Path) -> Result<String> {
    let output =
        git_exec::run_local_unchecked(&["remote", "get-url", "origin"], project_root.as_std_path())
            .into_diagnostic()
            .wrap_err("Failed to run 'git remote get-url origin'")?;

    if !output.success {
        miette::bail!(
            "No 'origin' remote is configured for this repository.\n\n  \
             'beamtalk publish' needs a git remote named 'origin' — its URL becomes the \
             registry index entry. Add one with:\n    git remote add origin <url>"
        );
    }

    let url = output.stdout_trimmed().to_string();
    if url.is_empty() {
        miette::bail!("The 'origin' remote has an empty URL");
    }
    let url = strip_url_credentials(&url);
    manifest::validate_git_url("origin", &url)?;
    Ok(url)
}

/// Remove credentials from a remote URL before it is written to the public
/// index. A CI-style `https://user:token@host/repo` remote would otherwise be
/// committed verbatim.
///
/// `http(s)://` and `git://` lose their whole userinfo. For `ssh://` the
/// username (typically `git`) is kept, since the URL is unusable without it,
/// but a password is dropped. scp-style `user@host:path` carries no secret and
/// is returned unchanged.
fn strip_url_credentials(url: &str) -> String {
    let Some((scheme, rest)) = url.split_once("://") else {
        return url.to_string();
    };
    let (authority, path) = match rest.find(['/', '?', '#']) {
        Some(i) => rest.split_at(i),
        None => (rest, ""),
    };
    let Some((userinfo, host)) = authority.rsplit_once('@') else {
        return url.to_string();
    };
    let kept = if scheme == "ssh" {
        userinfo.split_once(':').map_or(userinfo, |(user, _)| user)
    } else {
        ""
    };
    if kept.is_empty() {
        format!("{scheme}://{host}{path}")
    } else {
        format!("{scheme}://{kept}@{host}{path}")
    }
}

/// Resolve the git identity (`user.name`, `user.email`) that authored the
/// release, from the project repo's own config (local, falling back to
/// global — the normal git resolution order).
///
/// The registry index is a *separate* clone (typically
/// `_build/registry/index/`), so it does not inherit an identity the user
/// configured only locally in their project repo. That identity is resolved
/// here and passed through explicitly when committing to the index, rather
/// than depending on whatever the index clone's own local/global config
/// happens to be.
fn get_git_identity(project_root: &Utf8Path) -> Result<(String, String)> {
    let read = |key: &str| -> Result<String> {
        let output = git_exec::run_local_unchecked(&["config", key], project_root.as_std_path())
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to run 'git config {key}'"))?;
        if !output.success {
            miette::bail!(
                "git has no '{key}' configured for this repository.\n\n  \
                 'beamtalk publish' commits the registry index update using your git \
                 identity. Set it with:\n    git config user.name \"Your Name\"\n    \
                 git config user.email you@example.com"
            );
        }
        let value = output.stdout_trimmed().to_string();
        if value.is_empty() {
            miette::bail!(
                "git's '{key}' is configured but empty.\n\n  \
                 'beamtalk publish' commits the registry index update using your git \
                 identity. Set it with:\n    git config user.name \"Your Name\"\n    \
                 git config user.email you@example.com"
            );
        }
        Ok(value)
    };

    Ok((read("user.name")?, read("user.email")?))
}

/// Whether the registry index's on-disk entry for `name` is actually
/// committed at `HEAD` in the index repository — as opposed to merely
/// present on disk (staged or untracked) from a previous `publish` that
/// wrote the file but never got as far as `commit_and_push_index`.
///
/// Only meaningful for a git-backed index: `RegistryLocation::LocalDir`
/// registries aren't necessarily git checkouts at all (a CI fixture, a
/// hand-maintained directory), so "committed" has no meaning there and
/// filesystem presence — what [`registry::read_entry_recovering`] already reports — is
/// authoritative, the same as it is for normal dependency resolution
/// (`resolve_release`/`resolve_latest_release`) against such a registry.
///
/// Deliberately checks membership in the `HEAD` tree (`git cat-file -e
/// HEAD:<path>`) rather than `git ls-files` or `git status`: the git index
/// (staging area) is not the commit history, so a file that's been `git
/// add`-ed but not yet committed would still satisfy `git ls-files` — this
/// must return `false` for that case too, not just for a fully untracked
/// file.
///
/// # Errors
///
/// Returns an error if the underlying `git` command cannot be run at all
/// (e.g. `git` itself is missing). A `HEAD` that doesn't exist yet, or a path
/// absent from it, is reported as `Ok(false)` — both are "not committed",
/// not failures.
fn is_entry_committed(
    index_root: &Utf8Path,
    name: &str,
    location: &RegistryLocation,
) -> Result<bool> {
    match location {
        RegistryLocation::LocalDir(_) => Ok(true),
        RegistryLocation::Git(_) => {
            let rel_path = format!("packages/{name}.toml");
            let output = git_exec::run_local_unchecked(
                &["cat-file", "-e", &format!("HEAD:{rel_path}")],
                index_root.as_std_path(),
            )
            .into_diagnostic()
            .wrap_err_with(|| {
                format!(
                    "Failed to check whether '{rel_path}' is committed in the registry \
                         index at '{index_root}'"
                )
            })?;
            Ok(output.success)
        }
    }
}

/// Ensure the release tag doesn't already exist locally or on `origin` —
/// unless it exists on `origin` but `version` is genuinely not yet published
/// (`version_published` is `false`), which means a *previous* `publish` run
/// pushed the tag (step 2) and then died before updating the registry index
/// (step 3), rather than this being a real republish attempt.
///
/// The remote check's result takes priority over the local one when both the
/// tag and its remote counterpart exist: a partial failure of the kind above
/// leaves the tag both on `origin` *and* locally (it was created before
/// being pushed), so treating the local tag as the controlling signal would
/// always report the true-republish message even when the index disagrees.
/// `version_published` is resolved by the caller from the same index read
/// used for the "already published" preflight, so both checks agree on the
/// index's state.
///
/// The remote check needs network access to `origin`; the local one doesn't.
/// If it fails (offline, VPN down) and a local tag already gives an
/// actionable answer, this falls back to the local-only verdict rather than
/// turning what used to be an instant, network-free local conflict into a
/// network error.
///
/// # Errors
///
/// Returns an error if the tag already exists (locally, or on `origin` when
/// `version_published` is `true`), if `origin` has the tag but the version
/// isn't published yet (the partial-failure case — the error names the
/// manual recovery steps instead of suggesting a version bump), or if the
/// underlying `git` commands fail and there's no local tag to fall back to
/// reporting instead.
#[expect(
    clippy::too_many_arguments,
    reason = "the resolved environment plus the preflight inputs; a struct would only rename them"
)]
fn ensure_tag_absent(
    env: &Env,
    project_root: &Utf8Path,
    tag: &str,
    name: &str,
    version: &str,
    version_published: bool,
    location: &RegistryLocation,
    index_root: &Utf8Path,
) -> Result<()> {
    let local = git_exec::run_local_unchecked(&["tag", "--list", tag], project_root.as_std_path())
        .into_diagnostic()
        .wrap_err("Failed to list local git tags")?;
    if !local.success {
        let stderr = &local.stderr;
        miette::bail!("Failed to check local tags:\n{stderr}");
    }
    let local_exists = !local.stdout_trimmed().is_empty();

    // Checking `origin` needs network access; a tag already known to exist
    // locally does not. When the remote check itself fails (offline, VPN
    // down) and there's a local tag to report instead, fall back to the
    // local-only verdict rather than turning what used to be an instant,
    // network-free local conflict into a network error.
    // A short deadline: this is a preflight probe with a local fallback, so an
    // unreachable `origin` should not stall it for the full network timeout.
    let remote_exists = match git_exec::run_unchecked(
        &["ls-remote", "--tags", "origin", tag],
        project_root.as_std_path(),
        git_exec::probe_timeout(env),
    ) {
        Ok(output) if output.success => !output.stdout_trimmed().is_empty(),
        Ok(output) if !local_exists => {
            miette::bail!(
                "Failed to check remote tags on 'origin':\n{}",
                git_exec::failed(&["ls-remote", "--tags", "origin", tag], &output)
            );
        }
        Err(e) if !local_exists => {
            return Err(e)
                .into_diagnostic()
                .wrap_err("Failed to list remote git tags on 'origin'");
        }
        Ok(_) | Err(_) => false,
    };

    if remote_exists {
        if version_published {
            miette::bail!(
                "Tag '{tag}' already exists on 'origin'.\n\n  \
                 This version has already been published — bump the version first."
            );
        }

        let recovery = match location {
            RegistryLocation::Git(_) => format!(
                "1. Check '{index_root}' for an uncommitted or unpushed change.\n  \
                 2. If it's uncommitted: (cd {index_root} && git add packages/<name>.toml && git commit -m \
                 \"registry: {name} v{version}\")\n  \
                 3. Push it: (cd {index_root} && git push)\n  \
                 If the push fails (another author pushed to the registry concurrently): \
                 (cd {index_root} && git pull --rebase && git push)\n  \
                 If an earlier warning says the clone was kept at index.kept-N, the commit \
                 is there: run these steps in that directory."
            ),
            RegistryLocation::LocalDir(_) => format!(
                "Check '{index_root}/packages/{name}.toml' for a '{version}' entry and add it \
                 by hand if it's missing."
            ),
        };

        miette::bail!(
            "Tag '{tag}' already exists on 'origin', but version '{version}' of package \
             '{name}' is not yet in the registry index ({location}).\n\n  \
             A previous 'beamtalk publish' pushed the release tag but failed before the \
             registry index was updated — this is a partial failure, not a republish. Do \
             NOT bump the version and do NOT re-run 'beamtalk publish': the tag already \
             exists, so a retry only reports this same error, and bumping the version would \
             permanently abandon the release you already tagged.\n\n  \
             Finish the index update manually instead:\n  {recovery}\n\n  \
             See docs/beamtalk-packages.md, \"If step 3 fails\", for details."
        );
    }

    if local_exists {
        miette::bail!(
            "Tag '{tag}' already exists locally.\n\n  \
             This version may already have been published — bump the version first, or \
             delete the stale tag with `git tag -d {tag}` if the previous publish failed \
             partway through."
        );
    }

    Ok(())
}

// ---------------------------------------------------------------------------
// Tag creation
// ---------------------------------------------------------------------------

/// Create an annotated tag `tag` and push it to `origin`.
fn create_and_push_tag(env: &Env, project_root: &Utf8Path, tag: &str, version: &str) -> Result<()> {
    let create = git_exec::run_local_unchecked(
        &["tag", "-a", tag, "-m", &format!("Release {version}")],
        project_root.as_std_path(),
    )
    .into_diagnostic()
    .wrap_err_with(|| format!("Failed to create tag '{tag}'"))?;
    if !create.success {
        let stderr = &create.stderr;
        miette::bail!("Failed to create annotated tag '{tag}':\n{stderr}");
    }

    let push_args = ["push", "origin", tag];
    // A timeout or a failure to start git leaves the tag in the same state as a
    // rejected push, so all three get the same recovery guidance.
    let failure = match git_exec::run_network_unchecked(env, &push_args, project_root.as_std_path())
    {
        Ok(push) if push.success => return Ok(()),
        Ok(push) => git_exec::failed(&push_args, &push),
        Err(e) => e,
    };
    miette::bail!(
        "Failed to push tag '{tag}' to origin:\n{failure}\n\n  \
         The tag was created locally — push it manually with `git push origin {tag}` \
         once the issue is resolved, or delete it with `git tag -d {tag}` to retry \
         `beamtalk publish` from scratch."
    )
}

// ---------------------------------------------------------------------------
// Registry index update
// ---------------------------------------------------------------------------

/// What the `[[versions]]` block of a release says.
///
/// The two addresses stand here rather than at the top of the entry, so that
/// publishing only ever adds a block and an older series keeps its own.
#[derive(Clone, Copy)]
struct Release<'a> {
    version: &'a str,
    git: &'a str,
    tag: &'a str,
    min_beamtalk: Option<&'a str>,
    repository: Option<&'a str>,
    documentation: Option<&'a str>,
}

impl<'a> Release<'a> {
    fn of(package: &'a PackageManifest, git: &'a str, tag: &'a str) -> Self {
        Self {
            version: &package.version,
            git,
            tag,
            min_beamtalk: package.min_beamtalk.as_deref(),
            repository: package.repository.as_deref(),
            documentation: package.documentation.as_deref(),
        }
    }
}

/// Render the full new content of a package's `packages/{name}.toml` index
/// entry — either a brand-new file, or the existing file with a
/// `[[versions]]` block appended.
fn render_index_entry_content(
    name: &str,
    description: Option<&str>,
    licenses: &[String],
    release: &Release<'_>,
    existing_entry: Option<&RegistryEntry>,
    entry_path: &Utf8Path,
) -> Result<String> {
    let content = if existing_entry.is_some() {
        let existing_content = std::fs::read_to_string(entry_path)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to read existing index entry '{entry_path}'"))?;
        append_version_block(&existing_content, release)
    } else {
        render_new_index_entry_with_licenses(name, description, licenses, release)
    };

    // Validate it round-trips through the same parser dependency resolution
    // uses, so a malformed write is caught here rather than by the next
    // person who tries to depend on this package.
    registry::parse_index_entry(name, &content)
        .wrap_err("Generated registry index entry is invalid — this is a bug")?;

    Ok(content)
}

/// A release that says nothing but where it is.
#[cfg(test)]
fn plain_release<'a>(version: &'a str, git: &'a str, tag: &'a str) -> Release<'a> {
    Release {
        version,
        git,
        tag,
        min_beamtalk: None,
        repository: None,
        documentation: None,
    }
}

#[cfg(test)]
fn render_new_index_entry(
    name: &str,
    description: Option<&str>,
    version: &str,
    git_url: &str,
    tag: &str,
) -> String {
    let release = plain_release(version, git_url, tag);
    render_new_index_entry_with_licenses(name, description, &[], &release)
}

fn render_new_index_entry_with_licenses(
    name: &str,
    description: Option<&str>,
    licenses: &[String],
    release: &Release<'_>,
) -> String {
    use std::fmt::Write as _;

    let mut out = format!("name = \"{}\"\n", escape_toml_string(name));
    if let Some(desc) = description {
        let _ = writeln!(out, "description = \"{}\"", escape_toml_string(desc));
    }
    if !licenses.is_empty() {
        let items: Vec<String> = licenses
            .iter()
            .map(|l| format!("\"{}\"", escape_toml_string(l)))
            .collect();
        let _ = writeln!(out, "licenses = [{}]", items.join(", "));
    }
    out.push('\n');
    out.push_str(&render_version_block(release));
    out
}

fn append_version_block(existing_content: &str, release: &Release<'_>) -> String {
    let mut out = existing_content.trim_end().to_string();
    out.push_str("\n\n");
    out.push_str(&render_version_block(release));
    out
}

fn render_version_block(release: &Release<'_>) -> String {
    use std::fmt::Write as _;

    let mut block = format!(
        "[[versions]]\nversion = \"{}\"\ngit = \"{}\"\ntag = \"{}\"\n",
        escape_toml_string(release.version),
        escape_toml_string(release.git),
        escape_toml_string(release.tag)
    );
    for (key, value) in [
        ("min-beamtalk", release.min_beamtalk),
        ("repository", release.repository),
        ("documentation", release.documentation),
    ] {
        if let Some(value) = value {
            let _ = writeln!(block, "{key} = \"{}\"", escape_toml_string(value));
        }
    }
    block
}

/// Say what `publish` would do, without doing it.
fn print_dry_run(tag: &str, origin_url: &str, appends: bool, entry_path: &Utf8Path, content: &str) {
    outln!("Would create tag: {tag}");
    outln!("Would push tag '{tag}' to origin ({origin_url})");
    outln!();
    if appends {
        outln!("Would append to registry index entry '{entry_path}':");
    } else {
        outln!("Would create registry index entry '{entry_path}':");
    }
    outln!("---");
    out!("{content}");
    outln!("---");
}

/// What to do by hand when the tag is pushed and the entry was not written.
fn unwritten_entry_help(
    tag: &str,
    location: &RegistryLocation,
    entry_path: &Utf8Path,
    first_release: bool,
    addition: &str,
) -> String {
    let finish = if first_release {
        format!(
            "Create '{entry_path}' with this (if it exists by now, add only the [[versions]] \
             block):"
        )
    } else {
        format!("Add this to '{entry_path}':")
    };
    let commit = match location {
        RegistryLocation::Git(_) => "Edit the index entry as below, then commit and push it. ",
        RegistryLocation::LocalDir(_) => "",
    };
    format!(
        "The release tag '{tag}' was already pushed, but no index entry was written. Finish \
         by hand and do not re-run 'beamtalk publish'. {commit}{finish}\n\n{addition}"
    )
}

/// Commit and push the written entry. A local-directory registry is not a git
/// checkout, so there the file is all there is.
fn record_entry(
    env: &Env,
    location: &RegistryLocation,
    index_root: &Utf8Path,
    name: &str,
    version: &str,
    git_identity: Option<(String, String)>,
    entry_path: &Utf8Path,
) -> Result<()> {
    match location {
        RegistryLocation::Git(_) => {
            let (author_name, author_email) =
                git_identity.expect("resolved for RegistryLocation::Git in preflight above");
            commit_and_push_index(env, index_root, name, version, &author_name, &author_email)
        }
        RegistryLocation::LocalDir(dir) => {
            outln!(
                "Updated local registry index file at '{entry_path}' (no git commit — \
                 '{dir}' is a plain directory, not a git checkout)"
            );
            Ok(())
        }
    }
}

/// Write the index entry, rendered from what the clone holds now: the tag push
/// took a while, and another process may have refreshed the shared clone
/// meanwhile, so an entry rendered earlier could lose a release. Returns the
/// lock that keeps the clone still.
fn write_entry_from_current(
    env: &Env,
    location: &RegistryLocation,
    project_root: &Utf8Path,
    name: &str,
    entry_path: &Utf8Path,
    render: impl Fn(Option<&RegistryEntry>) -> Result<String>,
) -> Result<Option<DirLock>> {
    let lock = registry::lock_index(env, location, project_root)?;
    // `entry_path` is `<index>/packages/<name>.toml`.
    let index_root = entry_path
        .parent()
        .and_then(Utf8Path::parent)
        .ok_or_else(|| miette::miette!("No index directory above '{entry_path}'"))?;
    let current = registry::read_entry_checked(index_root, name).map_err(|e| {
        let (registry::IndexReadError::Corrupt(e) | registry::IndexReadError::Other(e)) = e;
        e
    })?;
    write_index_entry(entry_path, &render(current.as_ref())?)?;
    Ok(lock)
}

fn write_index_entry(entry_path: &Utf8Path, content: &str) -> Result<()> {
    if let Some(parent) = entry_path.parent() {
        std::fs::create_dir_all(parent)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to create directory '{parent}'"))?;
    }

    std::fs::write(entry_path, content)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write registry index entry '{entry_path}'"))
}

/// Commit this package's index entry (only that file) and push it upstream.
fn commit_and_push_index(
    env: &Env,
    index_root: &Utf8Path,
    name: &str,
    version: &str,
    author_name: &str,
    author_email: &str,
) -> Result<()> {
    // Stage only this package's entry: the index clone is a shared cache and
    // may hold unrelated files that must not be published.
    let entry_rel = format!("packages/{name}.toml");
    let add = git_exec::run_local_unchecked(&["add", "--", &entry_rel], index_root.as_std_path())
        .into_diagnostic()
        .wrap_err("Failed to stage registry index changes")?;
    if !add.success {
        let stderr = &add.stderr;
        miette::bail!("Failed to stage registry index changes:\n{stderr}");
    }

    let commit_message = format!("Publish {name} v{version}");
    let commit = git_exec::run_local_unchecked(
        &[
            "-c",
            &format!("user.name={author_name}"),
            "-c",
            &format!("user.email={author_email}"),
            "commit",
            "-m",
            &commit_message,
            "--",
            &entry_rel,
        ],
        index_root.as_std_path(),
    )
    .into_diagnostic()
    .wrap_err("Failed to commit registry index changes")?;
    if !commit.success {
        let stderr = &commit.stderr;
        miette::bail!(
            "Failed to commit registry index changes:\n{stderr}\n\n  \
             The release tag was already pushed, but no commit was created — 'git commit' \
             itself failed, so there is nothing to push yet. Resolve the issue and stage and \
             commit the change at '{index_root}' manually (`cd {index_root} && git add {entry_rel} && \
             git commit -m \"registry: {name} v{version}\"`), then push it, or contact the \
             registry maintainer."
        );
    }

    // As for the tag push: a timeout leaves the same state as a rejected push.
    let failure = match git_exec::run_network_unchecked(env, &["push"], index_root.as_std_path()) {
        Ok(push) if push.success => return Ok(()),
        Ok(push) => git_exec::failed(&["push"], &push),
        Err(e) => e,
    };
    miette::bail!(
        "Failed to push registry index changes:\n{failure}\n\n  \
         The release tag was already pushed and the index commit exists locally at \
         '{index_root}' — push it manually with `git push` once the issue is resolved."
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::deps::registry::test_support::IsolatedRegistryCache;
    use crate::commands::test_support::{run_git, utf8};
    use crate::commands::util::to_forward_slash;
    use beamtalk_workspace::test_cwd::with_cwd;
    use camino::Utf8PathBuf;
    use serial_test::serial;
    use std::process::Command;
    use tempfile::TempDir;

    /// Flatten a diagnostic's message to single-spaced text for substring
    /// assertions.
    ///
    /// Uses `Display` (the raw message), not `Debug` (miette's graphical
    /// renderer): the graphical renderer word-wraps at a fixed column width
    /// and injects a `│` continuation marker at each wrap point, which
    /// silently splits any substring — e.g. a temp-dir path — that happens
    /// to straddle the wrap column. Whether a given path straddles it
    /// depends on the OS's temp-dir prefix length (`/tmp/...` on Linux vs.
    /// the much longer `/var/folders/.../T/...` on macOS or
    /// `C:\Users\RUNNER~1\AppData\Local\Temp\...` on Windows), so a
    /// `Debug`-based flatten can pass on Linux CI and fail on macOS/Windows
    /// CI for the exact same diagnostic.
    fn flat_err(err: &miette::Report) -> String {
        format!("{err}")
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
    }

    /// Set up a "publishable" library: a bare repo standing in for `origin`,
    /// a working clone of it with `beamtalk.toml` committed, and a second
    /// bare repo standing in for the registry index, referenced from the
    /// library's manifest via `[registry] url` (so tests never touch process
    /// environment variables).
    ///
    /// The fixture also owns an [`IsolatedRegistryCache`], so `run()` clones
    /// the index into a per-test temp root (removed with the fixture)
    /// instead of the real `~/.beamtalk/registry/` (BT-3900). It is
    /// thread-local, so `run()` and `index_dir()` must be called on the
    /// thread that created the fixture.
    struct TestFixture {
        _registry_cache: IsolatedRegistryCache,
        // Kept alive for the duration of the test — dropping deletes the tempdir.
        // Only the tests that install a hook in it read it, and those are Unix-only.
        #[cfg_attr(not(unix), allow(dead_code))]
        origin_bare: TempDir,
        // Read back by `index_dir()` — not just kept alive, hence no
        // leading underscore.
        index_bare: TempDir,
        library: TempDir,
    }

    impl TestFixture {
        /// Where `run()` cached this fixture's registry index clone.
        ///
        /// The cache lives outside the project (not a fixed
        /// `_build/registry/index/`) in a directory keyed by the registry
        /// URL, so tests resolve it the same way production code does — via
        /// `ensure_index` — rather than hardcoding a path. `refresh: false`
        /// is safe here: every caller only inspects this after a `run()`
        /// that already cloned it.
        fn index_dir(&self) -> Utf8PathBuf {
            let env = &beamtalk_cli::env::Env::from_process();
            let location = RegistryLocation::Git(file_url(self.index_bare.path()));
            registry::ensure_index(env, &location, &utf8(&self.library), false).unwrap()
        }
    }

    fn setup(pkg_name: &str, version: &str, description: Option<&str>) -> TestFixture {
        let registry_cache = IsolatedRegistryCache::new();

        // Bare repo standing in for the library's `origin`.
        let origin_bare = TempDir::new().unwrap();
        run_git(origin_bare.path(), &["init", "--bare"]);

        // Bare repo standing in for the registry index's `origin`. Seed it
        // with an empty `packages/` directory via a throwaway clone.
        let index_bare = TempDir::new().unwrap();
        run_git(index_bare.path(), &["init", "--bare"]);
        let index_seed = TempDir::new().unwrap();
        run_git(index_seed.path(), &["init"]);
        configure_git_identity(index_seed.path());
        std::fs::create_dir_all(index_seed.path().join("packages")).unwrap();
        std::fs::write(index_seed.path().join("packages/.gitkeep"), "").unwrap();
        run_git(index_seed.path(), &["add", "."]);
        run_git(index_seed.path(), &["commit", "-m", "seed index"]);
        run_git(
            index_seed.path(),
            &["remote", "add", "origin", &file_url(index_bare.path())],
        );
        run_git(index_seed.path(), &["push", "origin", "HEAD:main"]);
        run_git(
            index_bare.path(),
            &["--git-dir=.", "symbolic-ref", "HEAD", "refs/heads/main"],
        );

        // The library's working clone.
        let library = TempDir::new().unwrap();
        run_git(library.path(), &["init"]);
        configure_git_identity(library.path());

        let description_line = description
            .map(|d| format!("description = \"{d}\"\n"))
            .unwrap_or_default();
        let manifest = format!(
            "[package]\nname = \"{pkg_name}\"\nversion = \"{version}\"\n{description_line}\n\
             [registry]\nurl = \"{}\"\n",
            file_url(index_bare.path())
        );
        std::fs::write(library.path().join("beamtalk.toml"), manifest).unwrap();
        // Real projects scaffolded by `beamtalk new` ignore `_build/` — keep
        // that convention here too so the working tree never looks dirty on
        // a re-publish, regardless of where the registry index is cached
        // (normally a shared, user-level cache outside the project
        // entirely, but `BEAMTALK_REGISTRY_CACHE_DIR` can still point it at
        // `_build/registry`).
        std::fs::write(library.path().join(".gitignore"), "/_build/\n").unwrap();
        run_git(library.path(), &["add", "."]);
        run_git(library.path(), &["commit", "-m", "initial"]);
        run_git(
            library.path(),
            &["remote", "add", "origin", &file_url(origin_bare.path())],
        );
        run_git(library.path(), &["push", "origin", "HEAD:main"]);

        TestFixture {
            _registry_cache: registry_cache,
            origin_bare,
            index_bare,
            library,
        }
    }

    fn configure_git_identity(dir: &std::path::Path) {
        run_git(dir, &["config", "user.email", "test@test.com"]);
        run_git(dir, &["config", "user.name", "Test"]);
        run_git(dir, &["config", "commit.gpgsign", "false"]);
        run_git(dir, &["config", "tag.gpgsign", "false"]);
    }

    fn file_url(path: &std::path::Path) -> String {
        let mut s = to_forward_slash(&path.display().to_string());
        if !s.starts_with('/') {
            s.insert(0, '/');
        }
        format!("file://{s}")
    }

    // -----------------------------------------------------------------------
    // Preflight checks
    // -----------------------------------------------------------------------

    #[test]
    fn test_ensure_clean_working_tree_rejects_dirty_tree() {
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("dirty.txt"), "uncommitted").unwrap();

        let err = ensure_clean_working_tree(&utf8(&dir)).unwrap_err();
        assert!(flat_err(&err).contains("uncommitted changes"), "{err:?}");
    }

    #[test]
    fn test_ensure_clean_working_tree_accepts_clean_tree() {
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("a.txt"), "content").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "initial"]);

        assert!(ensure_clean_working_tree(&utf8(&dir)).is_ok());
    }

    #[test]
    fn test_get_origin_remote_url_errors_when_missing() {
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());

        let err = get_origin_remote_url(&utf8(&dir)).unwrap_err();
        assert!(flat_err(&err).contains("No 'origin' remote"), "{err:?}");
    }

    #[test]
    fn test_get_origin_remote_url_returns_url() {
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        run_git(
            dir.path(),
            &["remote", "add", "origin", "https://example.test/repo"],
        );

        let url = get_origin_remote_url(&utf8(&dir)).unwrap();
        assert_eq!(url, "https://example.test/repo");
    }

    #[test]
    fn test_ensure_tag_absent_rejects_local_tag() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("a.txt"), "x").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "initial"]);
        run_git(dir.path(), &["tag", "-a", "v1.0.0", "-m", "v1.0.0"]);

        // A real `origin` that does *not* have the tag — a self-referencing
        // "remote" would see the just-created tag too (it's the same repo),
        // which would exercise the remote branch below instead of this one.
        let origin_bare = TempDir::new().unwrap();
        run_git(origin_bare.path(), &["init", "--bare"]);
        run_git(
            dir.path(),
            &["remote", "add", "origin", &file_url(origin_bare.path())],
        );

        let err = ensure_tag_absent(
            env,
            &utf8(&dir),
            "v1.0.0",
            "pkg",
            "1.0.0",
            false,
            &RegistryLocation::Git("https://example.test/registry".to_string()),
            Utf8Path::new("unused-index-root"),
        )
        .unwrap_err();
        assert!(flat_err(&err).contains("already exists locally"), "{err:?}");
    }

    /// A local-only tag conflict must stay reportable without network
    /// access: if `origin` can't be reached (offline, VPN down), fall back
    /// to the local verdict instead of surfacing the remote check's own
    /// network failure — the local answer is already actionable on its own.
    #[test]
    fn test_ensure_tag_absent_local_tag_survives_unreachable_origin() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("a.txt"), "x").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "initial"]);
        run_git(dir.path(), &["tag", "-a", "v1.0.0", "-m", "v1.0.0"]);

        // A directory that isn't a git repository at all — `git ls-remote`
        // against it fails the way it would offline against a real host.
        let unreachable = TempDir::new().unwrap();
        run_git(
            dir.path(),
            &[
                "remote",
                "add",
                "origin",
                unreachable.path().to_str().unwrap(),
            ],
        );

        let err = ensure_tag_absent(
            env,
            &utf8(&dir),
            "v1.0.0",
            "pkg",
            "1.0.0",
            false,
            &RegistryLocation::Git("https://example.test/registry".to_string()),
            Utf8Path::new("unused-index-root"),
        )
        .unwrap_err();
        assert!(flat_err(&err).contains("already exists locally"), "{err:?}");
    }

    #[test]
    fn test_ensure_tag_absent_rejects_remote_tag_when_version_published() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("a.txt"), "x").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "initial"]);

        let origin_bare = TempDir::new().unwrap();
        run_git(origin_bare.path(), &["init", "--bare"]);
        run_git(
            dir.path(),
            &["remote", "add", "origin", &file_url(origin_bare.path())],
        );
        run_git(dir.path(), &["tag", "-a", "v1.0.0", "-m", "v1.0.0"]);
        run_git(dir.path(), &["push", "origin", "v1.0.0"]);

        // A true republish attempt: the tag is on origin *and* the version
        // is already recorded in the index — the original message is
        // correct here.
        let err = ensure_tag_absent(
            env,
            &utf8(&dir),
            "v1.0.0",
            "pkg",
            "1.0.0",
            true,
            &RegistryLocation::Git("https://example.test/registry".to_string()),
            Utf8Path::new("unused-index-root"),
        )
        .unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("already exists on 'origin'"), "{msg}");
        assert!(msg.contains("bump the version first"), "{msg}");
    }

    #[test]
    fn test_ensure_tag_absent_reports_partial_failure_when_version_not_published() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        std::fs::write(dir.path().join("a.txt"), "x").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "initial"]);

        let origin_bare = TempDir::new().unwrap();
        run_git(origin_bare.path(), &["init", "--bare"]);
        run_git(
            dir.path(),
            &["remote", "add", "origin", &file_url(origin_bare.path())],
        );
        run_git(dir.path(), &["tag", "-a", "v1.0.0", "-m", "v1.0.0"]);
        run_git(dir.path(), &["push", "origin", "v1.0.0"]);

        // The tag is on origin (step 2 succeeded) but the version is *not*
        // in the index (step 3 never happened) — a partial failure, not a
        // republish. The old unconditional "bump the version" message would
        // be actively harmful here: it abandons the release just tagged.
        let index_root = utf8(&dir).join("_build/registry/index");
        let err = ensure_tag_absent(
            env,
            &utf8(&dir),
            "v1.0.0",
            "pkg",
            "1.0.0",
            false,
            &RegistryLocation::Git("https://example.test/registry".to_string()),
            &index_root,
        )
        .unwrap_err();
        let msg = flat_err(&err);
        assert!(
            !msg.contains("bump the version first"),
            "must not suggest bumping the version on a partial failure: {msg}"
        );
        assert!(msg.contains("Do NOT bump the version"), "{msg}");
        assert!(msg.contains("partial failure"), "{msg}");
        assert!(msg.contains(index_root.as_str()), "{msg}");
        assert!(msg.contains("git push"), "{msg}");
    }

    // -----------------------------------------------------------------------
    // Index rendering
    // -----------------------------------------------------------------------

    #[test]
    fn test_render_new_index_entry_includes_licenses() {
        let content = render_new_index_entry_with_licenses(
            "yaml",
            None,
            &["Apache-2.0".to_string(), "MIT".to_string()],
            &plain_release("0.1.0", "https://example.test/yaml", "v0.1.0"),
        );
        let parsed: toml::Value = toml::from_str(&content).unwrap();
        assert_eq!(parsed["licenses"].as_array().unwrap().len(), 2, "{content}");
        registry::parse_index_entry("yaml", &content).unwrap();
    }

    #[test]
    fn test_render_version_block_writes_min_beamtalk_when_declared() {
        let git = "https://example.test/mint";
        let release = Release {
            min_beamtalk: Some("0.7.0"),
            ..plain_release("0.3.0", git, "v0.3.0")
        };
        let block = render_version_block(&release);
        assert!(block.contains("min-beamtalk = \"0.7.0\"\n"), "{block}");
        let new_entry = render_new_index_entry_with_licenses("mint", None, &[], &release);
        let appended = append_version_block(
            &new_entry,
            &Release {
                min_beamtalk: Some("0.8.0"),
                ..plain_release("0.4.0", git, "v0.4.0")
            },
        );
        let parsed = registry::parse_index_entry("mint", &appended).unwrap();
        assert_eq!(
            parsed
                .find_version("0.3.0")
                .unwrap()
                .min_beamtalk
                .as_deref(),
            Some("0.7.0")
        );
        assert_eq!(
            parsed
                .find_version("0.4.0")
                .unwrap()
                .min_beamtalk
                .as_deref(),
            Some("0.8.0")
        );
        let without = render_version_block(&plain_release("0.3.0", git, "v0.3.0"));
        assert!(!without.contains("min-beamtalk"), "{without}");
    }

    #[test]
    fn test_render_new_index_entry_includes_description() {
        let content = render_new_index_entry(
            "yaml",
            Some("YAML parsing"),
            "0.1.0",
            "https://example.test/yaml",
            "v0.1.0",
        );
        assert!(content.contains("name = \"yaml\""));
        assert!(content.contains("description = \"YAML parsing\""));
        assert!(content.contains("[[versions]]"));
        assert!(content.contains("version = \"0.1.0\""));
        assert!(content.contains("git = \"https://example.test/yaml\""));
        assert!(content.contains("tag = \"v0.1.0\""));

        let parsed = registry::parse_index_entry("yaml", &content).unwrap();
        assert_eq!(parsed.versions.len(), 1);
    }

    #[test]
    fn test_render_new_index_entry_omits_absent_description() {
        let content =
            render_new_index_entry("yaml", None, "0.1.0", "https://example.test/yaml", "v0.1.0");
        assert!(!content.contains("description"));
    }

    #[test]
    fn test_append_version_block_preserves_existing_content() {
        let existing = "name = \"yaml\"\ndescription = \"YAML parsing\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"https://example.test/yaml\"\ntag = \"v0.1.0\"\n";
        let updated = append_version_block(
            existing,
            &plain_release("0.2.0", "https://example.test/yaml", "v0.2.0"),
        );

        assert!(updated.contains("description = \"YAML parsing\""));
        assert!(updated.contains("version = \"0.1.0\""));
        assert!(updated.contains("version = \"0.2.0\""));

        let parsed = registry::parse_index_entry("yaml", &updated).unwrap();
        assert_eq!(parsed.versions.len(), 2);
        assert!(parsed.find_version("0.1.0").is_some());
        assert!(parsed.find_version("0.2.0").is_some());
    }

    /// BT-6218: `scripts/ci/package_release.py` writes the same index entries
    /// from a package repo's CI. Both sides render the cases in this fixture,
    /// so the byte-for-byte match is enforced here and in
    /// `scripts/ci/test_package_release.py`, not by a comment.
    #[test]
    fn test_index_entry_matches_package_release_fixture() {
        let fixture = include_str!(
            "../../../../scripts/ci/fixtures/package-release/registry-entry-cases.json"
        );
        let fixture: serde_json::Value = serde_json::from_str(fixture).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let str_field = |k: &str| case.get(k).and_then(|v| v.as_str());
            let release = Release {
                version: str_field("version").unwrap(),
                git: str_field("git").unwrap(),
                tag: str_field("tag").unwrap(),
                min_beamtalk: str_field("min_beamtalk"),
                repository: str_field("repository"),
                documentation: str_field("documentation"),
            };
            let rendered = if let Some(existing) = str_field("existing") {
                append_version_block(existing, &release)
            } else {
                let licenses: Vec<String> = case
                    .get("licenses")
                    .and_then(|v| v.as_array())
                    .map(|a| a.iter().map(|l| l.as_str().unwrap().to_string()).collect())
                    .unwrap_or_default();
                render_new_index_entry_with_licenses(
                    str_field("package").unwrap(),
                    str_field("description"),
                    &licenses,
                    &release,
                )
            };
            assert_eq!(
                rendered,
                str_field("expected").unwrap(),
                "fixture case {:?}",
                str_field("name")
            );
        }
    }

    #[test]
    fn test_render_new_index_entry_with_multiline_description_produces_valid_toml() {
        // A `description` containing a raw newline (reachable via a TOML
        // multi-line basic string in beamtalk.toml) must not corrupt the
        // generated single-line index entry. Also covers a `\uXXXX`-escaped
        // control character (VT, U+000B) — the named escapes (`\n`, `\t`)
        // above don't exercise that fallback arm of `escape_toml_string`.
        let content = render_new_index_entry(
            "yaml",
            Some("Line one\nLine two\twith a tab\u{b}VT"),
            "0.1.0",
            "https://example.test/yaml",
            "v0.1.0",
        );

        let parsed = registry::parse_index_entry("yaml", &content).unwrap_or_else(|e| {
            panic!("generated index entry failed to re-parse: {e}\n\ncontent:\n{content}")
        });
        assert_eq!(
            parsed.description.as_deref(),
            Some("Line one\nLine two\twith a tab\u{b}VT")
        );
    }

    // -----------------------------------------------------------------------
    // End-to-end `run()` against local bare repos
    // -----------------------------------------------------------------------

    #[test]
    #[serial(cwd)]
    fn test_publish_pushes_tag_and_index_entry() {
        let fixture = setup("yaml", "0.1.0", Some("YAML parsing for Beamtalk"));

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_ok(), "{:?}", result.err());

        // The tag was pushed to origin.
        let tags = Command::new("git")
            .args(["tag", "--list"])
            .current_dir(fixture.library.path())
            .output()
            .unwrap();
        assert!(String::from_utf8_lossy(&tags.stdout).contains("v0.1.0"));

        let remote_tags = Command::new("git")
            .args(["ls-remote", "--tags", "origin"])
            .current_dir(fixture.library.path())
            .output()
            .unwrap();
        assert!(String::from_utf8_lossy(&remote_tags.stdout).contains("refs/tags/v0.1.0"));

        // The index entry landed in the registry index cache and was pushed.
        let index_dir = fixture.index_dir();
        let entry_path = index_dir.join("packages/yaml.toml");
        assert!(entry_path.is_file());
        let entry_content = std::fs::read_to_string(&entry_path).unwrap();
        assert!(entry_content.contains("version = \"0.1.0\""));

        let log = Command::new("git")
            .args(["log", "--oneline", "-1"])
            .current_dir(&index_dir)
            .output()
            .unwrap();
        assert!(String::from_utf8_lossy(&log.stdout).contains("Publish yaml v0.1.0"));
    }

    /// Rewrite the fixture's manifest with `extra` appended to `[package]`,
    /// and commit it so the working tree stays clean for `run()`.
    fn add_package_key(fixture: &TestFixture, extra: &str) {
        let path = fixture.library.path().join("beamtalk.toml");
        let manifest = std::fs::read_to_string(&path).unwrap();
        let updated = manifest.replacen("\n[registry]", &format!("{extra}\n\n[registry]"), 1);
        assert_ne!(
            updated, manifest,
            "fixture manifest has no [registry] table"
        );
        let manifest = updated;
        std::fs::write(&path, manifest).unwrap();
        run_git(fixture.library.path(), &["commit", "-am", "declare key"]);
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_writes_min_beamtalk_to_git_registry_entry() {
        let fixture = setup("yaml", "0.1.0", None);
        add_package_key(&fixture, "min-beamtalk = \"0.7.0\"");

        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap();

        let content =
            std::fs::read_to_string(fixture.index_dir().join("packages/yaml.toml")).unwrap();
        assert!(content.contains("min-beamtalk = \"0.7.0\""), "{content}");
        let entry = registry::parse_index_entry("yaml", &content).unwrap();
        assert_eq!(
            entry.find_version("0.1.0").unwrap().min_beamtalk.as_deref(),
            Some("0.7.0")
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_writes_min_beamtalk_to_local_dir_registry() {
        let fixture = setup("yaml", "0.1.0", None);
        let local_registry = TempDir::new().unwrap();
        std::fs::create_dir_all(local_registry.path().join("packages")).unwrap();
        // Point the manifest at a plain-directory registry instead of the
        // git index, and declare the minimum toolchain.
        let path = fixture.library.path().join("beamtalk.toml");
        let manifest = format!(
            "[package]\nname = \"yaml\"\nversion = \"0.1.0\"\nmin-beamtalk = \"0.7.0\"\n\n\
             [registry]\nurl = \"{}\"\n",
            to_forward_slash(local_registry.path().to_str().unwrap())
        );
        std::fs::write(&path, manifest).unwrap();
        run_git(fixture.library.path(), &["commit", "-am", "local registry"]);

        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap();

        let content =
            std::fs::read_to_string(local_registry.path().join("packages/yaml.toml")).unwrap();
        assert!(content.contains("min-beamtalk = \"0.7.0\""), "{content}");
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_without_min_beamtalk_omits_key() {
        let fixture = setup("yaml", "0.1.0", None);
        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap();
        let content =
            std::fs::read_to_string(fixture.index_dir().join("packages/yaml.toml")).unwrap();
        assert!(!content.contains("min-beamtalk"), "{content}");
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_rejects_malformed_min_beamtalk_before_tagging() {
        let fixture = setup("yaml", "0.1.0", None);
        add_package_key(&fixture, "min-beamtalk = \">=0.7\"");

        let err =
            with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap_err();
        let msg = flat_err(&err);
        assert!(msg.contains("min-beamtalk"), "{msg}");
        assert!(msg.contains(">=0.7"), "{msg}");

        let tags = Command::new("git")
            .args(["tag", "--list"])
            .current_dir(fixture.library.path())
            .output()
            .unwrap();
        assert!(String::from_utf8_lossy(&tags.stdout).trim().is_empty());
    }

    /// BT-7185: a cached index is not good enough to publish from.
    #[test]
    #[serial(cwd)]
    fn test_publish_fails_when_the_index_cannot_be_refreshed() {
        let fixture = setup("greeting", "0.1.0", None);
        // Cache the index, then make the registry unreachable.
        fixture.index_dir();
        let registry = fixture.index_bare.path();
        std::fs::rename(registry, registry.with_extension("gone")).unwrap();

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        std::fs::rename(registry.with_extension("gone"), registry).unwrap();

        let msg = flat_err(&result.unwrap_err());
        assert!(msg.contains("Failed to clone"), "{msg}");
    }

    /// Publish `greeting` while another process puts `entry` in the registry and
    /// refreshes the shared clone during the tag push (the `origin` hook).
    #[cfg(unix)]
    fn publish_as_an_entry_arrives(entry: &str) -> (TestFixture, Result<()>) {
        use std::os::unix::fs::PermissionsExt as _;

        let fixture = setup("greeting", "0.1.0", None);
        let index = fixture.index_dir();
        let other = TempDir::new().unwrap();
        run_git(
            other.path(),
            &["clone", &file_url(fixture.index_bare.path()), "."],
        );
        configure_git_identity(other.path());
        std::fs::write(other.path().join("packages/greeting.toml"), entry).unwrap();
        run_git(other.path(), &["add", "."]);
        run_git(other.path(), &["commit", "-m", "greeting from elsewhere"]);
        run_git(other.path(), &["push", "origin", "HEAD:incoming"]);

        let hook = fixture.origin_bare.path().join("hooks/post-receive");
        std::fs::create_dir_all(hook.parent().unwrap()).unwrap();
        std::fs::write(
            &hook,
            format!(
                "#!/bin/sh\nunset GIT_DIR GIT_QUARANTINE_PATH\n\
                 git --git-dir='{}' update-ref refs/heads/main refs/heads/incoming\n\
                 git -C '{index}' pull --quiet --ff-only\n",
                fixture.index_bare.path().display(),
            ),
        )
        .unwrap();
        std::fs::set_permissions(&hook, std::fs::Permissions::from_mode(0o755)).unwrap();

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        (fixture, result)
    }

    /// BT-7185: a release that reaches the cached clone while `publish` is
    /// running is kept, not overwritten.
    #[cfg(unix)]
    #[test]
    #[serial(cwd)]
    fn test_publish_keeps_a_release_that_arrives_while_it_runs() {
        let (fixture, result) = publish_as_an_entry_arrives(
            "name = \"greeting\"\n\n[[versions]]\nversion = \"0.0.9\"\n\
             git = \"https://example.com/greeting\"\n",
        );
        result.unwrap();

        let path = fixture.index_dir().join("packages/greeting.toml");
        let entry = std::fs::read_to_string(path).unwrap();
        assert!(entry.contains("0.0.9"), "{entry}");
        assert!(entry.contains("0.1.0"), "{entry}");
    }

    /// A failure after the tag push says that the tag is live and what to add.
    #[cfg(unix)]
    #[test]
    #[serial(cwd)]
    fn test_publish_failing_after_the_tag_push_says_what_is_left() {
        let (_fixture, result) = publish_as_an_entry_arrives("not an entry\n");

        let msg = flat_err(&result.unwrap_err());
        assert!(msg.contains("'v0.1.0' was already pushed"), "{msg}");
        // A first release: the whole file, or the entry would have no name.
        assert!(msg.contains("name = \"greeting\""), "{msg}");
        assert!(msg.contains("commit and push"), "{msg}");
    }

    /// The same with a plain directory as the registry: there is nothing to
    /// commit, and an existing entry only needs the new block.
    #[cfg(unix)]
    #[test]
    #[serial(cwd)]
    fn test_publish_failing_after_the_tag_push_to_a_local_registry() {
        use std::os::unix::fs::PermissionsExt as _;

        let fixture = setup("greeting", "0.1.0", None);
        let registry = TempDir::new().unwrap();
        let entry = registry.path().join("packages/greeting.toml");
        std::fs::create_dir_all(entry.parent().unwrap()).unwrap();
        std::fs::write(
            &entry,
            "name = \"greeting\"\n\n[[versions]]\nversion = \"0.0.9\"\n\
             git = \"https://example.com/greeting\"\n",
        )
        .unwrap();
        let manifest = fixture.library.path().join("beamtalk.toml");
        let text = std::fs::read_to_string(&manifest).unwrap();
        std::fs::write(
            &manifest,
            text.replace(
                &file_url(fixture.index_bare.path()),
                &to_forward_slash(&registry.path().display().to_string()),
            ),
        )
        .unwrap();
        run_git(fixture.library.path(), &["commit", "-am", "local registry"]);
        let hook = fixture.origin_bare.path().join("hooks/post-receive");
        std::fs::create_dir_all(hook.parent().unwrap()).unwrap();
        std::fs::write(
            &hook,
            format!("#!/bin/sh\necho broken > '{}'\n", entry.display()),
        )
        .unwrap();
        std::fs::set_permissions(&hook, std::fs::Permissions::from_mode(0o755)).unwrap();

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));

        let msg = flat_err(&result.unwrap_err());
        assert!(msg.contains("[[versions]]"), "{msg}");
        assert!(!msg.contains("name = "), "{msg}");
        assert!(!msg.contains("commit and push"), "{msg}");
    }

    #[test]
    #[serial(cwd)]
    fn test_republish_same_version_errors() {
        let fixture = setup("yaml", "0.1.0", None);
        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap();

        // Re-running against the same (already-tagged, already-published)
        // version must fail — a real republish attempt, so the original
        // "bump the version" message is correct. The tag exists on `origin`
        // (a successful first publish pushes it there), which the
        // remote-tag check reports in preference to the local one — it's
        // the stronger signal that this version really was published, not
        // just tagged locally and abandoned mid-publish.
        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        let msg = flat_err(&result.unwrap_err());
        assert!(
            msg.contains("already exists on 'origin'"),
            "expected a tag-exists error: {msg}"
        );
        assert!(msg.contains("bump the version first"), "{msg}");
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_rejects_empty_git_identity() {
        // A local config entry set to an empty string (as opposed to unset,
        // which would fall back to global config) shadows global config
        // regardless of what identity the environment running this test
        // happens to have configured — so this stays hermetic.
        let fixture = setup("yaml", "0.1.0", None);
        run_git(fixture.library.path(), &["config", "user.name", ""]);

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        assert!(flat_err(&result.unwrap_err()).contains("configured but empty"));

        // The identity preflight runs before create_and_push_tag, not after
        // — a missing/empty identity must not leave a tag already pushed to
        // origin with no way to retry (beamtalk publish would then refuse to
        // re-run: "Tag already exists").
        let tags = Command::new("git")
            .args(["tag", "--list"])
            .current_dir(fixture.library.path())
            .output()
            .unwrap();
        assert!(
            String::from_utf8_lossy(&tags.stdout).trim().is_empty(),
            "no tag should have been created when the identity preflight fails"
        );
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_dirty_tree_errors() {
        let fixture = setup("yaml", "0.1.0", None);
        std::fs::write(fixture.library.path().join("dirty.txt"), "oops").unwrap();

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        assert!(flat_err(&result.unwrap_err()).contains("uncommitted changes"));
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_dry_run_changes_nothing() {
        let fixture = setup("yaml", "0.1.0", None);

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), true));
        assert!(result.is_ok(), "{:?}", result.err());

        // No local tag was created.
        let tags = Command::new("git")
            .args(["tag", "--list"])
            .current_dir(fixture.library.path())
            .output()
            .unwrap();
        assert!(String::from_utf8_lossy(&tags.stdout).trim().is_empty());

        // No index clone was pushed to / left with new content beyond the
        // read-only clone `ensure_index` makes for the preflight check.
        let index_dir = fixture.index_dir();
        assert!(!index_dir.join("packages/yaml.toml").is_file());
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_second_release_appends_to_existing_entry() {
        let fixture = setup("yaml", "0.1.0", Some("YAML parsing"));
        with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false)).unwrap();

        // Bump and republish.
        let manifest_path = fixture.library.path().join("beamtalk.toml");
        let content = std::fs::read_to_string(&manifest_path).unwrap();
        let bumped = content.replace("version = \"0.1.0\"", "version = \"0.2.0\"");
        std::fs::write(&manifest_path, bumped).unwrap();
        run_git(fixture.library.path(), &["commit", "-am", "release 0.2.0"]);

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_ok(), "{:?}", result.err());

        let index_dir = fixture.index_dir();
        let entry = registry::read_entry(&index_dir, "yaml").unwrap().unwrap();
        assert_eq!(entry.versions.len(), 2);
        assert!(entry.find_version("0.1.0").is_some());
        assert!(entry.find_version("0.2.0").is_some());
        // The description from the first publish survives the second.
        assert_eq!(entry.description.as_deref(), Some("YAML parsing"));
    }

    /// A `publish` that pushes the release tag (step 2) and then
    /// dies before the registry index is updated (step 3) — e.g. the index
    /// remote went unreachable — must not tell a retrying user to bump the
    /// version. That advice, correct for a *true* republish, is actively
    /// harmful for a partial failure: it abandons the release already live
    /// on `origin` with no way to add it to the index later. See
    /// `docs/beamtalk-packages.md`, "If step 3 fails".
    #[test]
    #[serial(cwd)]
    fn test_publish_after_tag_pushed_but_index_not_updated_reports_manual_recovery() {
        let fixture = setup("yaml", "0.1.0", None);

        // Simulate the partial failure directly: push the release tag
        // exactly as `create_and_push_tag` would, without ever touching the
        // registry index (as if the process died right after step 2).
        run_git(
            fixture.library.path(),
            &["tag", "-a", "v0.1.0", "-m", "Release 0.1.0"],
        );
        run_git(fixture.library.path(), &["push", "origin", "v0.1.0"]);

        // A retry (`beamtalk publish` run again) must recognize the version
        // is not actually published yet and report the partial-failure
        // recovery, not the "already published" message.
        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        let msg = flat_err(&result.unwrap_err());

        assert!(
            !msg.contains("bump the version first"),
            "must not tell the user to bump the version — that would abandon \
             the release already tagged on origin: {msg}"
        );
        assert!(
            msg.contains("partial failure"),
            "should explain this is a partial failure, not a republish: {msg}"
        );
        assert!(
            msg.contains("re-run 'beamtalk publish'"),
            "should tell the user not to just retry publish: {msg}"
        );

        let index_dir = fixture.index_dir();
        assert!(
            msg.contains(index_dir.as_str()),
            "should point at the registry index checkout for manual recovery: {msg}"
        );
        assert!(msg.contains("git push"), "{msg}");

        // And indeed: the index was never updated with the 0.1.0 entry.
        assert!(registry::read_entry(&index_dir, "yaml").unwrap().is_none());
    }

    #[test]
    #[serial(cwd)]
    fn test_publish_no_origin_errors() {
        let temp = TempDir::new().unwrap();
        run_git(temp.path(), &["init"]);
        configure_git_identity(temp.path());
        std::fs::write(
            temp.path().join("beamtalk.toml"),
            "[package]\nname = \"my_app\"\nversion = \"0.1.0\"\n",
        )
        .unwrap();
        run_git(temp.path(), &["add", "."]);
        run_git(temp.path(), &["commit", "-m", "initial"]);

        let result = with_cwd(utf8(&temp), || run(&Env::from_process(), false));
        assert!(result.is_err());
        assert!(flat_err(&result.unwrap_err()).contains("No 'origin' remote"));
    }

    // -----------------------------------------------------------------------
    // Uncommitted index entry
    // -----------------------------------------------------------------------

    /// A previous `publish` can push the release tag (step 2), have
    /// `write_index_entry` write `packages/{name}.toml` into the index
    /// clone, `git add` it (step 3)... and then have `git commit` itself
    /// fail or never run. The entry file is then present in the index
    /// clone's working tree but not committed. A retry must not read that
    /// filesystem presence as "already published" — `read_entry` alone
    /// can't tell staged-but-uncommitted from truly published, so
    /// `is_entry_committed` must gate `version_published` on `HEAD`, not
    /// just the working tree.
    #[test]
    #[serial(cwd)]
    fn test_republish_after_staged_uncommitted_index_entry_is_not_already_published() {
        let fixture = setup("yaml", "0.1.0", None);

        // Simulate the tag half of a partial failure: push the release tag
        // exactly as `create_and_push_tag` would (step 2 succeeded).
        run_git(
            fixture.library.path(),
            &["tag", "-a", "v0.1.0", "-m", "Release 0.1.0"],
        );
        run_git(fixture.library.path(), &["push", "origin", "v0.1.0"]);

        // Simulate the index half: `write_index_entry` wrote the file and it
        // was `git add`-ed, but `git commit` never landed.
        let index_dir = fixture.index_dir();
        let entry_path = index_dir.join("packages/yaml.toml");
        let origin_url = "https://example.test/yaml";
        std::fs::write(
            &entry_path,
            format!(
                "name = \"yaml\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"{origin_url}\"\n\
                 tag = \"v0.1.0\"\n"
            ),
        )
        .unwrap();
        run_git(index_dir.as_std_path(), &["add", "."]);

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        let msg = flat_err(&result.unwrap_err());

        assert!(
            !msg.contains("bump the version first"),
            "a staged-but-uncommitted index entry must not read as 'already published': {msg}"
        );
        assert!(
            msg.contains("partial failure"),
            "should report the partial-failure recovery, not a republish: {msg}"
        );
    }

    /// As above, but the entry file was written and never staged at all
    /// (fully untracked) — e.g. `write_index_entry` succeeded but `git add`
    /// itself never ran before the process died.
    #[test]
    #[serial(cwd)]
    fn test_republish_after_untracked_index_entry_is_not_already_published() {
        let fixture = setup("yaml", "0.1.0", None);

        run_git(
            fixture.library.path(),
            &["tag", "-a", "v0.1.0", "-m", "Release 0.1.0"],
        );
        run_git(fixture.library.path(), &["push", "origin", "v0.1.0"]);

        let index_dir = fixture.index_dir();
        let entry_path = index_dir.join("packages/yaml.toml");
        let origin_url = "https://example.test/yaml";
        std::fs::write(
            &entry_path,
            format!(
                "name = \"yaml\"\n\n[[versions]]\nversion = \"0.1.0\"\ngit = \"{origin_url}\"\n\
                 tag = \"v0.1.0\"\n"
            ),
        )
        .unwrap();
        // Deliberately no `git add` — the file is fully untracked.

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_err());
        let msg = flat_err(&result.unwrap_err());

        assert!(
            !msg.contains("bump the version first"),
            "an untracked index entry must not read as 'already published': {msg}"
        );
        assert!(
            msg.contains("partial failure"),
            "should report the partial-failure recovery, not a republish: {msg}"
        );
    }

    /// A package's `description` containing a newline (reachable via a TOML
    /// multi-line basic string in `beamtalk.toml`) must round-trip through
    /// a real `publish` run, not just through `render_new_index_entry`
    /// directly — covering the full path including the round-trip
    /// validation in `render_index_entry_content`.
    #[test]
    #[serial(cwd)]
    fn test_publish_description_with_newline_roundtrips() {
        let fixture = setup("yaml", "0.1.0", None);

        // `setup()`'s naive `description = "{d}"` interpolation can't carry a
        // raw newline (that's invalid TOML), so write a multi-line basic
        // string directly, the way a real `beamtalk.toml` author would.
        let manifest_path = fixture.library.path().join("beamtalk.toml");
        let manifest = format!(
            "[package]\nname = \"yaml\"\nversion = \"0.1.0\"\ndescription = \"\"\"\nLine one\n\
             Line two\twith a tab\"\"\"\n\n[registry]\nurl = \"{}\"\n",
            file_url(fixture.index_bare.path())
        );
        std::fs::write(&manifest_path, manifest).unwrap();
        run_git(
            fixture.library.path(),
            &["commit", "-am", "add description"],
        );

        let result = with_cwd(utf8(&fixture.library), || run(&Env::from_process(), false));
        assert!(result.is_ok(), "{:?}", result.err());

        let index_dir = fixture.index_dir();
        let entry = registry::read_entry(&index_dir, "yaml").unwrap().unwrap();
        assert_eq!(
            entry.description.as_deref(),
            Some("Line one\nLine two\twith a tab")
        );
    }

    // -----------------------------------------------------------------------
    // Commit-failure error message
    // -----------------------------------------------------------------------

    /// If `git commit` itself fails, no local commit exists yet — the user
    /// needs to stage and commit first, not push. An empty repository
    /// reproduces this deterministically: `git add .` is a no-op (nothing to
    /// add) and the subsequent `git commit` fails with "nothing to commit",
    /// exercising the commit-failure branch without a contrived hook
    /// rejection.
    #[test]
    fn test_commit_and_push_index_commit_failure_says_stage_and_commit_not_push() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());

        // The entry is already committed, so staging it is a no-op and the
        // commit that follows has nothing to commit.
        std::fs::create_dir_all(dir.path().join("packages")).unwrap();
        std::fs::write(dir.path().join("packages/yaml.toml"), "name = \"yaml\"\n").unwrap();
        run_git(dir.path(), &["add", "."]);
        run_git(dir.path(), &["commit", "-m", "seed"]);

        let index_root = utf8(&dir);
        let err = commit_and_push_index(env, &index_root, "yaml", "0.1.0", "Test", "test@test.com")
            .unwrap_err();
        let msg = flat_err(&err);

        assert!(msg.contains("git add"), "{msg}");
        assert!(msg.contains("git commit"), "{msg}");
        assert!(
            !msg.contains("push the commit"),
            "must not tell the user to push a commit that was never created: {msg}"
        );
        assert!(
            !msg.contains("commit exists locally"),
            "must not claim a commit already exists when 'git commit' itself failed: {msg}"
        );
    }

    // -----------------------------------------------------------------------
    // BT-5068: version validation, credential stripping, entry-only staging
    // -----------------------------------------------------------------------

    #[test]
    #[serial(cwd)]
    fn test_publish_rejects_non_exact_version_before_tagging() {
        // `1.0` is no version at all: the manifest parser rejects it (BT-5076).
        // `1.0.0-rc1` is valid SemVer, so it parses and publish itself refuses
        // it, since registry versions must be exactly major.minor.patch.
        for (version, expected) in [
            ("1.0", "not a valid version"),
            ("1.0.0-rc1", "not publishable"),
        ] {
            let fixture = setup("yaml", version, None);
            let err =
                with_cwd(utf8(&fixture.library), || run(&Env::from_process(), true)).unwrap_err();
            assert!(flat_err(&err).contains(expected), "{version}: {err:?}");
        }
    }

    #[test]
    fn test_strip_url_credentials() {
        for (input, expected) in [
            (
                "https://user:token@host.test/o/r.git",
                "https://host.test/o/r.git",
            ),
            (
                "https://token@host.test/o/r.git",
                "https://host.test/o/r.git",
            ),
            (
                "ssh://git:secret@host.test/o/r.git",
                "ssh://git@host.test/o/r.git",
            ),
            ("ssh://git@host.test/o/r.git", "ssh://git@host.test/o/r.git"),
            ("git@host.test:o/r.git", "git@host.test:o/r.git"),
            ("https://host.test/o/r@v1", "https://host.test/o/r@v1"),
        ] {
            assert_eq!(strip_url_credentials(input), expected, "{input}");
        }
    }

    #[test]
    fn test_get_origin_remote_url_strips_credentials() {
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        run_git(
            dir.path(),
            &[
                "remote",
                "add",
                "origin",
                "https://ci:s3cr3t@example.test/repo",
            ],
        );
        let url = get_origin_remote_url(&utf8(&dir)).unwrap();
        assert_eq!(url, "https://example.test/repo");
        assert!(!url.contains("s3cr3t"));
    }

    #[test]
    fn test_commit_and_push_index_stages_only_the_entry() {
        let env = &beamtalk_cli::env::Env::from_process();
        let dir = TempDir::new().unwrap();
        run_git(dir.path(), &["init"]);
        configure_git_identity(dir.path());
        let bare = TempDir::new().unwrap();
        run_git(bare.path(), &["init", "--bare"]);
        run_git(
            dir.path(),
            &["remote", "add", "origin", &file_url(bare.path())],
        );

        std::fs::create_dir_all(dir.path().join("packages")).unwrap();
        std::fs::write(dir.path().join("packages/yaml.toml"), "name = \"yaml\"\n").unwrap();
        std::fs::write(dir.path().join("stray.txt"), "must not be published").unwrap();

        let index_root = utf8(&dir);
        // The push may fail (no upstream branch); only the commit contents matter.
        let _ = commit_and_push_index(env, &index_root, "yaml", "0.1.0", "Test", "test@test.com");

        let shown = Command::new("git")
            .args(["show", "--name-only", "--format=", "HEAD"])
            .current_dir(dir.path())
            .output()
            .unwrap();
        let files = String::from_utf8_lossy(&shown.stdout);
        assert!(files.contains("packages/yaml.toml"), "{files}");
        assert!(!files.contains("stray.txt"), "{files}");
    }
}
