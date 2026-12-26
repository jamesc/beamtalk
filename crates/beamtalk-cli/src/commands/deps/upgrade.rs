// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk deps upgrade` (BT-7220): move the registry pins in
//! `beamtalk.toml` to the newest versions that fit together.
//!
//! **DDD Context:** Build System
//!
//! Finding them needs no solver. Every pin starts at its newest version. While
//! the graph has a clash, the direct dependency behind the side that asks for
//! the *higher* version goes one release down: the lower side is already as new
//! as it can be, so no answer has the higher one. That ends after at most as
//! many steps as there are releases, and as long as a newer release never asks
//! for an older dependency than the one before it, the result is the one set
//! in which every pin is as new as in any set that fits.
//!
//! Where a package breaks that habit the steps may go too far down. A second
//! pass therefore tries to move each pin up on its own, so that whatever is
//! reported as held back really is.

use beamtalk_cli::env::Env;
use beamtalk_core::compilation::{DependencyMap, DependencySource};
use beamtalk_package::manifest::{self, ParsedManifest};
use beamtalk_process::{errln, outln};
use beamtalk_project::min_beamtalk;
use camino::Utf8Path;
use miette::{IntoDiagnostic, Result, WrapErr};
use serde::Deserialize;
use serde_json::json;
use std::cmp::Ordering;
use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use super::fit::{self, Clash, ClashKind, Manifests, Project, Requirer, SourceId, way_round};
use super::graph::{self, Unlock};
use super::lockfile::Lockfile;
use super::registry::{self, compare_versions};
use super::release_manifests::{Registry, ReleaseManifests};
use super::{pending_edit, toolchain};
use crate::commands::OutputFormat;
use crate::commands::build_stamp::current_beamtalk_version;
use crate::commands::git_exec;

type Pins = fit::Versions;

/// A direct registry dependency and the version found for it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Step {
    pub from: String,
    pub to: String,
    /// The highest published version.
    pub latest: String,
    /// Why `to` is not `latest`.
    pub held: Option<Held>,
}

/// Why a newer version is not taken.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Held {
    /// The version that cannot be taken.
    pub version: String,
    /// The package that holds it, unless the reason is the version itself.
    pub by: Option<String>,
    pub reason: String,
}

/// The versions a pin may move to, newest first. The pin itself is the last,
/// so that the search can never lower it.
type Candidates = BTreeMap<String, Vec<String>>;

/// The newest of `candidates` that fit together, with the other registry pins
/// of the project as they are. `Err` is the clash when none do.
fn newest_fitting(
    project: &Project<'_>,
    pins: &Pins,
    candidates: &Candidates,
    manifests: &mut dyn Manifests,
) -> Result<Result<Pins, Clash>> {
    let mut chosen = pins.clone();
    for (name, versions) in candidates {
        chosen.insert(name.clone(), versions[0].clone());
    }
    while let Some(clash) = first_clash(project, &chosen, manifests)? {
        if !lower(&clash, candidates, &mut chosen) {
            // Nothing below: start from the project's own pins instead.
            if let Some(clash) = first_clash(project, pins, manifests)? {
                return Ok(Err(clash));
            }
            chosen.clone_from(pins);
            break;
        }
    }

    let mut moved = true;
    while std::mem::take(&mut moved) {
        for (name, versions) in candidates {
            for version in versions {
                if *version == chosen[name] {
                    break;
                }
                let mut higher = chosen.clone();
                higher.insert(name.clone(), version.clone());
                if first_clash(project, &higher, manifests)?.is_none() {
                    chosen = higher;
                    moved = true;
                    break;
                }
            }
        }
    }
    Ok(Ok(chosen))
}

fn first_clash(
    project: &Project<'_>,
    pins: &Pins,
    manifests: &mut dyn Manifests,
) -> Result<Option<Clash>> {
    Ok(fit::resolve(project, pins, manifests)?
        .clashes
        .into_iter()
        .next())
}

/// Take the pin behind `clash` one release down. `false` if it cannot go lower.
fn lower(clash: &Clash, candidates: &Candidates, chosen: &mut Pins) -> bool {
    let first = clash.first.direct(&clash.package);
    let to_try = match &clash.kind {
        ClashKind::With(second) => {
            let other = second.direct(&clash.package);
            match (&clash.first.names, &second.names) {
                (SourceId::Registry(a), SourceId::Registry(b)) => {
                    if compare_versions(a, b) == Ordering::Greater {
                        vec![first]
                    } else {
                        vec![other]
                    }
                }
                // Neither source is higher: whichever can move.
                _ => vec![other, first],
            }
        }
        ClashKind::NeedsBeamtalk(_) | ClashKind::Unusable(_) => vec![first],
        ClashKind::Circle(around) => std::iter::once(first)
            .chain(around.iter().map(|at| at.package.as_str()))
            .collect(),
    };
    for name in to_try {
        let Some(versions) = candidates.get(name) else {
            continue;
        };
        let next = versions
            .iter()
            .skip_while(|version| **version != chosen[name])
            .nth(1);
        if let Some(next) = next {
            chosen.insert(name.to_string(), next.clone());
            return true;
        }
    }
    false
}

/// Why `name` cannot be at `version` while the rest is at `chosen`.
fn held_by(
    project: &Project<'_>,
    name: &str,
    version: &str,
    chosen: &Pins,
    manifests: &mut dyn Manifests,
) -> Result<Option<Held>> {
    let mut higher = chosen.clone();
    higher.insert(name.to_string(), version.to_string());
    let clashes = fit::resolve(project, &higher, manifests)?.clashes;
    // Someone who names another version of `name` says more than what `name`
    // would drag along: moving that along would not help.
    let clash = clashes
        .iter()
        .find(|clash| clash.package == name)
        .or(clashes.first());
    Ok(clash.map(|clash| explain(clash, name, version)))
}

fn explain(clash: &Clash, name: &str, version: &str) -> Held {
    let package = &clash.package;
    let held = |by: Option<&str>, reason| Held {
        version: version.to_string(),
        by: by.map(str::to_string),
        reason,
    };
    match &clash.kind {
        ClashKind::With(second) => {
            // The side that is not `name`'s own doing.
            let own = |r: &Requirer| r.direct(package) == name;
            let (mine, other) = if own(&clash.first) && !own(second) {
                (&clash.first, second)
            } else {
                (second, &clash.first)
            };
            let holder = other.chain.last().map(|(by, _)| by.as_str());
            let other_needs = requirement(other, if package == name { "" } else { package });
            if package == name && mine.chain.is_empty() {
                held(holder, other_needs)
            } else {
                held(
                    holder.or(Some(package)),
                    format!("it needs {package} {}, {other_needs}", shown(&mine.names)),
                )
            }
        }
        ClashKind::NeedsBeamtalk(min) if package == name => {
            held(None, format!("it needs Beamtalk {min}"))
        }
        ClashKind::NeedsBeamtalk(min) => held(
            Some(package),
            format!("it uses {package}, which needs Beamtalk {min}"),
        ),
        ClashKind::Circle(around) => held(
            around
                .iter()
                .map(|at| at.package.as_str())
                .find(|package| *package != name),
            format!("it would depend on itself: {}", way_round(around)),
        ),
        ClashKind::Unusable(why) if package == name => held(None, why.clone()),
        ClashKind::Unusable(why) => held(Some(package), format!("it uses {package}: {why}")),
    }
}

/// `linear 0.1.5 needs 0.4.0`, or with `package` = `http`,
/// `linear 0.1.5 needs http 0.4.0`.
fn requirement(requirer: &Requirer, package: &str) -> String {
    let what = if package.is_empty() {
        shown(&requirer.names)
    } else {
        format!("{package} {}", shown(&requirer.names))
    };
    match requirer.chain.as_slice() {
        [] => format!("beamtalk.toml names {what}"),
        [(by, version)] => format!("{by} {version} needs {what}"),
        [(direct, _), .., (by, version)] => {
            format!("{by} {version} (used by {direct}) needs {what}")
        }
    }
}

fn shown(source: &SourceId) -> String {
    match source {
        SourceId::Registry(version) => version.clone(),
        SourceId::Git(url, kind, reference) => format!(
            "from git ({} {kind} {reference})",
            git_exec::redact_url_credentials(url)
        ),
        SourceId::Path(path) => format!("from the path {path}"),
    }
}

/// The error when even the current pins do not fit and nothing newer does.
fn nothing_fits(clash: &Clash) -> miette::Report {
    let package = &clash.package;
    let why = match &clash.kind {
        ClashKind::With(second) => format!(
            "{}\n  {}",
            requirement(&clash.first, package),
            requirement(second, package)
        ),
        ClashKind::NeedsBeamtalk(min) => format!(
            "{}, which needs Beamtalk {min}; this is {}",
            requirement(&clash.first, package),
            current_beamtalk_version()
        ),
        ClashKind::Circle(around) => format!(
            "packages depend on each other in a circle: {}",
            way_round(around)
        ),
        ClashKind::Unusable(why) => {
            format!("{}, but {why}", requirement(&clash.first, package))
        }
    };
    miette::miette!(
        "The versions in beamtalk.toml do not fit together, and no newer ones do:\n  {why}\n\n\
         `deps upgrade` never lowers a version. Edit beamtalk.toml so that they agree."
    )
}

fn registry_pins(dependencies: &DependencyMap) -> Pins {
    dependencies
        .iter()
        .filter_map(|(name, spec)| match &spec.source {
            DependencySource::Registry { version } => Some((name.clone(), version.clone())),
            _ => None,
        })
        .collect()
}

/// The newest versions that fit together for the registry dependencies in
/// `selected`, without writing anything. `timeout` limits each network
/// operation on a package's repository; `refresh` refreshes the index first.
///
/// # Errors
///
/// If the index or a package's repository cannot be read, or the project's
/// versions do not fit and no newer ones do.
pub(super) fn plan(
    env: &Env,
    project_root: &Utf8Path,
    root: &ParsedManifest,
    selected: &BTreeSet<String>,
    timeout: Duration,
    refresh: bool,
) -> Result<BTreeMap<String, Step>> {
    let pins = registry_pins(&root.dependencies);
    if selected.is_empty() {
        return Ok(BTreeMap::new());
    }
    let location = registry::resolve_registry_location(env, project_root, root.registry.as_ref());
    let index_root = registry::ensure_index(env, &location, project_root, refresh)?;
    let lockfile = Lockfile::read(project_root)?.unwrap_or_default();
    let resolved = pins.iter().all(|(name, version)| {
        // The lockfile has the override.
        if root.overrides.get(name).is_some() {
            return true;
        }
        lockfile
            .get(name)
            .and_then(|entry| entry.registry_version.as_ref())
            .is_some_and(|locked| locked.version == *version)
    });
    let registry = Registry {
        location: &location,
        identity: registry::registry_identity(env, root.registry.as_ref()),
        index_root,
        fresh: refresh,
    };
    let mut manifests = ReleaseManifests::new(env, project_root, registry, lockfile, timeout)?;

    let running = (!toolchain::is_allowed(env)).then(current_beamtalk_version);
    let mut latest = BTreeMap::new();
    let mut too_new = BTreeMap::new();
    let mut candidates = Candidates::new();
    for name in selected {
        let pin = &pins[name];
        let entry = manifests.entry(name)?.ok_or_else(|| {
            miette::miette!("Package '{name}' was not found in the registry ({location}).")
        })?;
        let mut newer: Vec<_> = entry
            .versions
            .iter()
            .filter(|r| compare_versions(&r.version, pin) == Ordering::Greater)
            // The index is third-party data, and this ends up in a manifest.
            .filter(|r| manifest::validate_registry_dependency(name, &r.version).is_ok())
            .collect();
        newer.sort_by(|a, b| compare_versions(&b.version, &a.version));
        let newest = newer.first().map_or(pin, |r| &r.version);
        latest.insert(name.clone(), newest.clone());
        // Skipped here rather than by the search only to say so in few words.
        let usable = |min: Option<&str>| {
            running
                .zip(min)
                .is_none_or(|(running, min)| min_beamtalk::supports(running, min))
        };
        if let Some(release) = newer.first()
            && let Some(min) = release.min_beamtalk.as_deref()
            && !usable(Some(min))
        {
            too_new.insert(
                name.clone(),
                Held {
                    version: release.version.clone(),
                    by: None,
                    reason: format!("it needs Beamtalk {min}"),
                },
            );
        }
        let mut versions: Vec<String> = newer
            .iter()
            .filter(|r| usable(r.min_beamtalk.as_deref()))
            .map(|r| r.version.clone())
            .collect();
        versions.push(pin.clone());
        candidates.insert(name.clone(), versions);
    }

    let project = Project {
        name: &root.package.name,
        root: project_root,
        dependencies: &root.dependencies,
        overrides: &root.overrides,
        beamtalk: running,
    };
    // Nothing newer, and the lockfile shows that the pins fit: no need to read
    // a package, so this works without a network.
    let nothing_newer = candidates.values().all(|versions| versions.len() == 1);
    let chosen = if nothing_newer && resolved {
        pins.clone()
    } else {
        newest_fitting(&project, &pins, &candidates, &mut manifests)?
            .map_err(|clash| nothing_fits(&clash))?
    };

    let mut steps = BTreeMap::new();
    for (name, versions) in &candidates {
        let to = &chosen[name];
        let held = if *to == versions[0] {
            too_new.remove(name)
        } else {
            held_by(&project, name, &versions[0], &chosen, &mut manifests)?
        };
        steps.insert(
            name.clone(),
            Step {
                from: pins[name].clone(),
                to: to.clone(),
                latest: latest[name].clone(),
                held,
            },
        );
    }
    Ok(steps)
}

// ---------------------------------------------------------------------------
// Editing the manifest
// ---------------------------------------------------------------------------

/// `content` with the registry versions in `versions` replaced, and every other
/// byte as it was.
fn set_versions(content: &str, versions: &Pins) -> Result<String> {
    #[derive(Deserialize)]
    struct Dependencies {
        dependencies: BTreeMap<String, toml::Spanned<toml::Value>>,
    }
    let parsed: Dependencies = toml::from_str(content)
        .into_diagnostic()
        .wrap_err("Failed to parse beamtalk.toml")?;
    let mut spans: Vec<_> = versions
        .iter()
        .filter_map(|(name, version)| Some((parsed.dependencies.get(name)?.span(), version)))
        .collect();
    spans.sort_by_key(|(span, _)| std::cmp::Reverse(span.start));
    let mut edited = content.to_string();
    for (span, version) in spans {
        let quote = if content[span.clone()].starts_with('\'') {
            '\''
        } else {
            '"'
        };
        edited.replace_range(span, &format!("{quote}{version}{quote}"));
    }
    Ok(edited)
}

// ---------------------------------------------------------------------------
// The command
// ---------------------------------------------------------------------------

/// One dependency's line in the report.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Row {
    name: String,
    source: &'static str,
    /// Whether `[overrides]` says where it comes from, so that moving the line
    /// in `[dependencies]` would change nothing.
    overridden: bool,
    /// `None` for a git, path or overridden dependency.
    step: Option<Step>,
}

impl Row {
    fn status(&self) -> &'static str {
        match &self.step {
            None => "not_checked",
            Some(step) if step.from != step.to => "upgraded",
            Some(step) if step.held.is_some() => "held_back",
            Some(_) => "up_to_date",
        }
    }
}

pub(super) fn source_kind(source: &DependencySource) -> &'static str {
    match source {
        DependencySource::Registry { .. } => "registry",
        DependencySource::Git { .. } => "git",
        DependencySource::Path { .. } => "path",
    }
}

/// The names to upgrade, or an error that says what to do with one that is not
/// a registry dependency.
fn select(root: &ParsedManifest, lock: &Lockfile, names: &[String]) -> Result<BTreeSet<String>> {
    if names.is_empty() {
        return Ok(registry_pins(&root.dependencies)
            .into_keys()
            .filter(|name| root.overrides.get(name).is_none())
            .collect());
    }
    for name in names {
        if root.overrides.get(name).is_some() && root.dependencies.contains_key(name) {
            miette::bail!(
                "Dependency '{name}' is overridden, so its line in [dependencies] has no effect. \
                 Change or remove its entry in [overrides] first."
            );
        }
        match root.dependencies.get(name).map(|spec| &spec.source) {
            Some(DependencySource::Registry { .. }) => {}
            Some(DependencySource::Git { .. }) => miette::bail!(
                "Dependency '{name}' is a git dependency, and `deps upgrade` only moves registry \
                 versions. Edit its tag or rev in beamtalk.toml; `beamtalk deps update {name}` \
                 takes a branch's latest commit."
            ),
            Some(DependencySource::Path { .. }) => miette::bail!(
                "Dependency '{name}' is a path dependency — it has no version to upgrade"
            ),
            None if root.native_dependencies.contains_key(name)
                || lock.get_native(name).is_some() =>
            {
                miette::bail!(
                    "'{name}' is a native dependency, and `deps upgrade` only moves registry \
                     versions. `beamtalk deps update {name}` re-resolves it."
                )
            }
            None => miette::bail!("Dependency '{name}' not found in beamtalk.toml"),
        }
    }
    Ok(names.iter().cloned().collect())
}

/// Run `deps upgrade`. The caller holds the project build lock unless
/// `dry_run`.
///
/// # Errors
///
/// See [`plan`]; also when the new versions cannot be resolved or a file cannot
/// be written. `beamtalk.toml` and `beamtalk.lock` are then as they were.
pub fn run(
    env: &Env,
    project_root: &Utf8Path,
    names: &[String],
    dry_run: bool,
    format: OutputFormat,
) -> Result<()> {
    let manifest_path = project_root.join("beamtalk.toml");
    let content = std::fs::read_to_string(&manifest_path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read '{manifest_path}'"))?;
    let root = manifest::parse_manifest_text(&content, &manifest_path)?;
    let lock = Lockfile::read(project_root)?.unwrap_or_default();
    let selected = select(&root, &lock, names)?;
    let mut steps = plan(
        env,
        project_root,
        &root,
        &selected,
        git_exec::network_timeout(env),
        true,
    )?;
    let moved: Pins = steps
        .iter()
        .filter(|(_, step)| step.from != step.to)
        .map(|(name, step)| (name.clone(), step.to.clone()))
        .collect();
    let rows: Vec<Row> = root
        .dependencies
        .iter()
        .filter(|(name, _)| names.is_empty() || selected.contains(*name))
        .map(|(name, spec)| Row {
            name: name.clone(),
            source: source_kind(root.overrides.get(name).unwrap_or(&spec.source)),
            overridden: root.overrides.get(name).is_some(),
            step: steps.remove(name),
        })
        .collect();

    let resolved = if dry_run || moved.is_empty() {
        graph::Notes::default()
    } else {
        write_upgrade(env, project_root, &content, &moved)?
    };

    match format {
        OutputFormat::Json => outln!("{}", to_json(&rows)),
        OutputFormat::Text => outln!("{}", to_text(&rows)),
    }
    let lines: Vec<String> = resolved.lines().collect();
    if !lines.is_empty() {
        let text = format!("\nIn the rest of the graph:\n{}", lines.join("\n"));
        match format {
            OutputFormat::Json => errln!("{text}"),
            OutputFormat::Text => outln!("{text}"),
        }
    }
    let native = !root.native_dependencies.is_empty() && names.is_empty();
    for note in notes(&rows, dry_run, native) {
        match format {
            OutputFormat::Json => errln!("{note}"),
            OutputFormat::Text => outln!("\n{note}"),
        }
    }
    Ok(())
}

/// Resolve the graph with the new versions as a build would, then replace both
/// files. Until the last step nothing but `_build/deps/` has changed, which a
/// build puts right by itself. Returns what else there is to say about the versions.
fn write_upgrade(
    env: &Env,
    project_root: &Utf8Path,
    content: &str,
    moved: &Pins,
) -> Result<graph::Notes> {
    let manifest_path = project_root.join("beamtalk.toml");
    let edited = set_versions(content, moved)?;
    let root = manifest::parse_manifest_text(&edited, &manifest_path)
        .wrap_err("The edited beamtalk.toml is invalid — this is a bug; nothing was written")?;
    let mut expected =
        registry_pins(&manifest::parse_manifest_text(content, &manifest_path)?.dependencies);
    expected.extend(moved.clone());
    if registry_pins(&root.dependencies) != expected {
        miette::bail!("Could not edit the versions in '{manifest_path}'; nothing was written");
    }
    let relocked = graph::relock_dependency_graph(env, project_root, &root, &Unlock::Prune)
        .wrap_err("The new versions could not be resolved; beamtalk.toml and beamtalk.lock were left unchanged")?;
    pending_edit::replace_both(project_root, content, edited, relocked.lockfile.serialize())?;
    Ok(relocked.notes)
}

/// The `--format json` document: one array, one object per dependency. Schema:
/// `docs/cli-json-output.md`.
fn to_json(rows: &[Row]) -> serde_json::Value {
    rows.iter()
        .map(|row| {
            let step = row.step.as_ref();
            let held = step.and_then(|s| s.held.as_ref());
            json!({
                "name": row.name,
                "source": row.source,
                "from": step.map(|s| &s.from),
                "to": step.map(|s| &s.to),
                "latest": step.map(|s| &s.latest),
                "status": row.status(),
                "overridden": row.overridden,
                "new_series": step.is_some_and(|s| fit::is_new_series(&s.from, &s.to)),
                "held_by": held.and_then(|h| h.by.as_ref()),
                "held_reason": held.map(|h| &h.reason),
            })
        })
        .collect()
}

fn to_text(rows: &[Row]) -> String {
    if rows.is_empty() {
        return "No dependencies declared in beamtalk.toml".to_string();
    }
    let versions = |row: &Row| match &row.step {
        Some(step) if step.from != step.to => format!("{} -> {}", step.from, step.to),
        Some(step) => step.from.clone(),
        None if row.overridden => "not touched (override)".to_string(),
        None => format!("not touched ({} dependency)", row.source),
    };
    let name_width = rows.iter().map(|r| r.name.len()).max().unwrap_or(0);
    let version_width = rows
        .iter()
        .filter(|r| r.step.is_some())
        .map(|r| versions(r).len())
        .max()
        .unwrap_or(0);
    rows.iter()
        .map(|row| {
            let mut remarks = Vec::new();
            if let Some(step) = &row.step {
                if fit::is_new_series(&step.from, &step.to) {
                    remarks.push("new series".to_string());
                }
                if let Some(held) = &step.held {
                    remarks.push(format!("({} is out; {})", held.version, held.reason));
                } else if step.from == step.to {
                    remarks.push("(up to date)".to_string());
                }
            }
            let line = format!(
                "  {:<name_width$}  {:<version_width$}  {}",
                row.name,
                versions(row),
                remarks.join("  ")
            );
            line.trim_end().to_string()
        })
        .collect::<Vec<_>>()
        .join("\n")
}

/// What to say below the table.
fn notes(rows: &[Row], dry_run: bool, native: bool) -> Vec<String> {
    let mut notes = Vec::new();
    let new_series: Vec<&str> = rows
        .iter()
        .filter(|row| {
            row.step
                .as_ref()
                .is_some_and(|s| fit::is_new_series(&s.from, &s.to))
        })
        .map(|row| row.name.as_str())
        .collect();
    if !new_series.is_empty() {
        notes.push(format!(
            "A new series may break your code. Read the release notes of: {}.",
            new_series.join(", ")
        ));
    }
    if native {
        notes.push(
            "Native dependencies are not touched; `beamtalk deps update` re-resolves them."
                .to_string(),
        );
    }
    let changed = rows.iter().any(|row| row.status() == "upgraded");
    notes.push(
        match (changed, dry_run) {
            (true, false) => "Updated beamtalk.toml and beamtalk.lock.",
            (true, true) => "Dry run: nothing was written.",
            (false, _) => "Nothing to upgrade.",
        }
        .to_string(),
    );
    notes
}

#[cfg(test)]
#[path = "upgrade_tests.rs"]
mod tests;
