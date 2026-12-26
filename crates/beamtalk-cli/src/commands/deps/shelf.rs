// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Releases held in memory, for the tests of `fit.rs` and `upgrade.rs`.

use beamtalk_core::compilation::DependencyMap;
use beamtalk_package::manifest;
use camino::Utf8Path;
use miette::Result;
use std::cmp::Ordering;
use std::collections::BTreeMap;

use super::fit::{Facts, Location, Manifests};
use super::registry::compare_versions;

/// Releases held in memory. What is not there is a release that cannot be used.
#[derive(Default)]
pub(super) struct Shelf {
    releases: BTreeMap<(String, String), Facts>,
    loaded: BTreeMap<(String, Location), Result<Facts, String>>,
}

impl Shelf {
    /// Add `release` (`"http 0.4.0"`) with what it needs (`"yaml 0.3.0"`).
    pub(super) fn with(mut self, release: &str, needs: &[&str]) -> Self {
        let (name, version) = release.split_once(' ').unwrap();
        let facts = Facts {
            version: version.to_string(),
            min_beamtalk: None,
            dependencies: dependencies(needs),
        };
        self.releases
            .insert((name.to_string(), version.to_string()), facts);
        self
    }

    pub(super) fn needing_beamtalk(mut self, release: &str, min: &str) -> Self {
        let (name, version) = release.split_once(' ').unwrap();
        self.releases
            .get_mut(&(name.to_string(), version.to_string()))
            .unwrap()
            .min_beamtalk = Some(min.to_string());
        self
    }

    /// The versions of `name`, newest first, down to `pin`.
    pub(super) fn candidates(&self, name: &str, pin: &str) -> Vec<String> {
        let mut versions: Vec<String> = self
            .releases
            .keys()
            .filter(|(n, v)| n == name && compare_versions(v, pin) != Ordering::Less)
            .map(|(_, v)| v.clone())
            .collect();
        versions.sort_by(|a, b| compare_versions(b, a));
        versions
    }
}

impl Manifests for Shelf {
    fn get(&self, name: &str, location: &Location) -> Option<Result<&Facts, &str>> {
        self.loaded
            .get(&(name.to_string(), location.clone()))
            .map(|facts| facts.as_ref().map_err(String::as_str))
    }

    fn load(&mut self, wanted: &[(String, Location)]) -> Result<()> {
        for (name, location) in wanted {
            let facts = match location {
                Location::Registry { version } => self
                    .releases
                    .get(&(name.clone(), version.clone()))
                    .cloned()
                    .ok_or_else(|| "it is broken".to_string()),
                _ => Ok(Facts::default()),
            };
            self.loaded.insert((name.clone(), location.clone()), facts);
        }
        Ok(())
    }
}

/// `"http 0.4.0"` as a registry dependency, any other text as a line of
/// `[dependencies]`.
pub(super) fn dependencies(needs: &[&str]) -> DependencyMap {
    let lines: Vec<String> = needs
        .iter()
        .map(|need| match need.split_once(' ') {
            Some((name, version)) if !need.contains('=') => format!("{name} = \"{version}\""),
            _ => (*need).to_string(),
        })
        .collect();
    let text = format!(
        "[package]\nname = \"p\"\nversion = \"0.1.0\"\n\n[dependencies]\n{}\n",
        lines.join("\n")
    );
    manifest::parse_manifest_text(&text, Utf8Path::new("beamtalk.toml"))
        .unwrap()
        .dependencies
}
