// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What `beamtalk publish` warns about before it publishes (ADR 0171).
//!
//! **DDD Context:** Build System
//!
//! None of these stops a release: only the author knows whether a change breaks
//! somebody, and a release cannot be taken back, so `publish --dry-run` shows
//! them too.

use beamtalk_core::compilation::{DependencyMap, DependencySource};
use beamtalk_package::manifest::ParsedManifest;
use beamtalk_project::dependencies::parse_manifest_dependencies;
use camino::Utf8Path;

use crate::commands::deps::is_new_series;
use crate::commands::deps::registry::{RegistryEntry, compare_versions};
use crate::commands::git_exec;

/// What the author of the package in `project_root` should know before it is
/// published. `entry` is what the registry has of the package.
pub(super) fn warnings(
    project_root: &Utf8Path,
    manifest: &ParsedManifest,
    entry: Option<&RegistryEntry>,
) -> Vec<String> {
    let mut found = moved_dependencies(project_root, manifest, entry);
    if manifest.package.min_beamtalk.is_none() {
        found.push(
            "beamtalk.toml has no min-beamtalk. With it, somebody with an older Beamtalk is told \
             to update; without it, the package may fail to compile or crash there."
                .to_string(),
        );
    }
    let overridden: Vec<&str> = manifest.overrides.iter().map(|(name, _)| name).collect();
    if !overridden.is_empty() {
        found.push(format!(
            "[overrides] counts only in this project. Those who use the package do not get its \
             entries for: {}.",
            overridden.join(", ")
        ));
    }
    found
}

/// The dependencies that moved to a new series since the last release of the
/// series that `manifest` continues.
fn moved_dependencies(
    project_root: &Utf8Path,
    manifest: &ParsedManifest,
    entry: Option<&RegistryEntry>,
) -> Vec<String> {
    let version = &manifest.package.version;
    let Some(previous) = entry.and_then(|entry| {
        entry
            .versions
            .iter()
            .filter(|release| {
                !is_new_series(&release.version, version)
                    && compare_versions(&release.version, version).is_lt()
            })
            .max_by(|a, b| compare_versions(&a.version, &b.version))
    }) else {
        return Vec::new();
    };
    let Some(before) = dependencies_at(project_root, &previous.tag) else {
        return vec![format!(
            "could not read beamtalk.toml of {}, so it was not checked whether a dependency moved \
             to a new series since. `git fetch --tags` gets its tag '{}'.",
            previous.version, previous.tag
        )];
    };
    let registry_version = |dependencies: &DependencyMap, name: &str| {
        dependencies.get(name).and_then(|spec| match &spec.source {
            DependencySource::Registry { version } => Some(version.clone()),
            _ => None,
        })
    };
    manifest
        .dependencies
        .keys()
        .filter_map(|name| {
            let from = registry_version(&before, name)?;
            let to = registry_version(&manifest.dependencies, name)?;
            is_new_series(&from, &to).then(|| {
                format!(
                    "{name} moved from {from} to {to}, a new series, since {}. A project that \
                     also uses a package with the old one can then not take {version}, although \
                     it is in the same series as {}. Publish it as a new series instead.",
                    previous.version, previous.version
                )
            })
        })
        .collect()
}

/// `[dependencies]` of the package in `project_root` at `tag`.
fn dependencies_at(project_root: &Utf8Path, tag: &str) -> Option<DependencyMap> {
    let file = format!("refs/tags/{tag}:./beamtalk.toml");
    let shown = git_exec::run_local_unchecked(&["show", &file], project_root.as_std_path()).ok()?;
    if !shown.success {
        return None;
    }
    parse_manifest_dependencies(&shown.stdout, Utf8Path::new("beamtalk.toml")).ok()
}
