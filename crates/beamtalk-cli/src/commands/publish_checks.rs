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
use beamtalk_package::manifest::{ParsedManifest, is_page_of_remote};
use beamtalk_project::dependencies::parse_manifest_dependencies;
use camino::Utf8Path;

use crate::commands::deps::is_new_series;
use crate::commands::deps::registry::{RegistryEntry, compare_versions};
use crate::commands::git_exec;

/// What the author of the package in `project_root` should know before it is
/// published. `origin_url` is where the release comes from, `entry` what the
/// registry has of the package.
pub(super) fn warnings(
    project_root: &Utf8Path,
    manifest: &ParsedManifest,
    origin_url: &str,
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
    if let Some(repository) = &manifest.package.repository
        && !is_page_of_remote(repository, origin_url)
    {
        found.push(format!(
            "repository in beamtalk.toml is {repository}, but this release comes from \
             {origin_url}. The key is only shown to people; the package is fetched from the \
             second address."
        ));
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
    let before = match dependencies_at(project_root, &previous.tag) {
        Ok(before) => before,
        Err(why) => {
            return vec![format!(
                "could not read beamtalk.toml of {}, so it was not checked whether a dependency \
                 moved to a new series since: {why}",
                previous.version
            )];
        }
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

/// `[dependencies]` of the package in `project_root` at `tag`, or on one line
/// why it cannot be read.
fn dependencies_at(project_root: &Utf8Path, tag: &str) -> Result<DependencyMap, String> {
    let git = |args: &[&str]| {
        git_exec::run_local_unchecked(args, project_root.as_std_path())
            .map_err(|error| format!("git failed: {error}"))
    };
    let tag_ref = format!("refs/tags/{tag}");
    if !git(&["rev-parse", "--verify", "--quiet", &tag_ref])?.success {
        return Err(format!(
            "this clone does not have its tag '{tag}'. `git fetch --tags` gets it."
        ));
    }
    let shown = git(&["show", &format!("{tag_ref}:./beamtalk.toml")])?;
    if !shown.success {
        return Err(one_line(&shown.stderr));
    }
    parse_manifest_dependencies(&shown.stdout, Utf8Path::new("beamtalk.toml"))
        .map_err(|error| one_line(&format!("{error:#}")))
}

fn one_line(text: &str) -> String {
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_package::manifest::parse_manifest_text;

    #[test]
    fn a_repository_is_compared_with_the_origin() {
        let said = |repository: &str| {
            let text = format!(
                "[package]\nname = \"p\"\nversion = \"0.1.0\"\nmin-beamtalk = \"0.12.0\"\n{repository}"
            );
            let manifest = parse_manifest_text(&text, Utf8Path::new("beamtalk.toml")).unwrap();
            warnings(
                Utf8Path::new("."),
                &manifest,
                "git@github.com:me/p.git",
                None,
            )
        };
        assert_eq!(said(""), Vec::<String>::new());
        assert_eq!(
            said("repository = \"https://github.com/me/p\"\n"),
            Vec::<String>::new()
        );
        let other = said("repository = \"https://github.com/me/q\"\n");
        assert_eq!(other.len(), 1, "{other:?}");
        assert!(
            other[0].contains("https://github.com/me/q")
                && other[0].contains("git@github.com:me/p.git"),
            "{other:?}"
        );
    }
}
