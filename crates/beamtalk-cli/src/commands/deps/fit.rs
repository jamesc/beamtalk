// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Whether the versions in a dependency graph fit together (ADR 0070's
//! single-version policy), and what is in the way when they do not.
//!
//! **DDD Context:** Build System
//!
//! [`judge`] is the one place for the rule. The resolver (`graph.rs`) asks it
//! while it fetches packages, and `deps upgrade` asks it through [`walk`],
//! which goes over the same graph in memory without fetching or building.

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::{DependencyMap, DependencySource, GitReference};
use beamtalk_project::dependency_graph::path_dep_within_checkout;
use beamtalk_project::min_beamtalk;
use camino::{Utf8Path, Utf8PathBuf};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

use super::path::canonicalize_dep_path;

/// Where one resolved package name came from. Two requirers asking for the
/// same name from different sources would both land in
/// `_build/deps/<name>`, so the single-version policy compares this, not just
/// the declared `package.version`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum SourceId {
    Path(Utf8PathBuf),
    Git(String, String, String),
    Registry(String),
}

impl SourceId {
    pub(super) fn git(url: &str, reference: &GitReference) -> Self {
        let (kind, value) = reference.kind_and_value();
        Self::Git(url.to_string(), kind.to_string(), value.to_string())
    }
}

/// What two packages that name the same dependency mean for the graph.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Fit {
    /// One copy serves both.
    Same,
    /// Two registry versions that cannot both be met.
    DifferentVersions,
    /// Two places to get the package from.
    DifferentSources,
}

/// The rule: a package appears once in the graph, so everyone who names it has
/// to name the same source, and for the registry the same exact version.
pub(super) fn judge(first: &SourceId, second: &SourceId) -> Fit {
    match (first, second) {
        _ if first == second => Fit::Same,
        (SourceId::Registry(_), SourceId::Registry(_)) => Fit::DifferentVersions,
        _ => Fit::DifferentSources,
    }
}

/// Whether going from `from` to `to` starts a new series, which may break its
/// users: another first number, or before 1.0 another second one.
pub(super) fn is_new_series(from: &str, to: &str) -> bool {
    fn series(version: &str) -> (&str, Option<&str>) {
        let mut parts = version.split('.');
        let major = parts.next().unwrap_or_default();
        (major, (major == "0").then(|| parts.next()).flatten())
    }
    series(from) != series(to)
}

/// Where to read a package's manifest without checking the package out.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub(super) enum Location {
    Registry {
        version: String,
    },
    Git {
        url: String,
        /// As in `beamtalk.toml`: `"tag"`, `"branch"` or `"rev"`.
        kind: String,
        reference: String,
    },
    /// A directory on this machine.
    Directory(Utf8PathBuf),
    /// A directory inside a fetched package.
    Inside {
        package: String,
        fetched: Box<Location>,
        directory: Utf8PathBuf,
    },
}

/// What [`walk`] needs to know of a package's manifest.
#[derive(Debug, Clone, Default)]
pub(super) struct Facts {
    pub version: String,
    pub min_beamtalk: Option<String>,
    pub dependencies: DependencyMap,
}

/// The manifests read so far.
pub(super) trait Manifests {
    /// `None` when not read yet; `Err` says why the package cannot be used.
    fn get(&self, name: &str, location: &Location) -> Option<Result<&Facts, &str>>;
    /// Read the manifests of `wanted`. An error here (no network) ends the
    /// command; a release that is broken is an `Err` from [`Self::get`].
    fn load(&mut self, wanted: &[(String, Location)]) -> miette::Result<()>;
}

/// The project whose graph is walked.
pub(super) struct Project<'a> {
    pub name: &'a str,
    pub root: &'a Utf8Path,
    pub dependencies: &'a DependencyMap,
    /// The running Beamtalk, or `None` to not check `min-beamtalk`.
    pub beamtalk: Option<&'a str>,
}

/// Someone who names a dependency.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Requirer {
    /// From the project's direct dependency down to the package that names it,
    /// each with its version; empty for the project itself.
    pub chain: Vec<(String, String)>,
    pub names: SourceId,
}

impl Requirer {
    /// The direct dependency behind this requirement; `package` itself when the
    /// project names it.
    pub(super) fn direct<'a>(&'a self, package: &'a str) -> &'a str {
        self.chain.first().map_or(package, |(name, _)| name)
    }
}

/// Why a graph does not work.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct Clash {
    pub package: String,
    pub first: Requirer,
    pub kind: ClashKind,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum ClashKind {
    /// Another requirer names something that does not fit.
    With(Requirer),
    /// The package needs a newer Beamtalk.
    NeedsBeamtalk(String),
    /// The package cannot be used, and why.
    Unusable(String),
    /// Packages that depend on each other: the way round, from the package
    /// back to itself.
    Circle(Vec<String>),
}

/// The directory a fetched package's path dependencies must stay in.
#[derive(Clone)]
struct Fetched {
    package: String,
    location: Location,
    checkout: Utf8PathBuf,
}

/// Walk the project's graph breadth first, with the project's registry pins
/// replaced by `pins`. `Ok` is every clash found, in that order; none means that
/// the versions fit.
///
/// # Errors
///
/// Only what [`Manifests::load`] fails with.
pub(super) fn walk(
    project: &Project<'_>,
    pins: &BTreeMap<String, String>,
    manifests: &mut dyn Manifests,
) -> miette::Result<Vec<Clash>> {
    loop {
        match walk_loaded(project, pins, manifests) {
            Walked::Done(clashes) => return Ok(clashes),
            Walked::Missing(wanted) => manifests.load(&wanted)?,
        }
    }
}

enum Walked {
    Done(Vec<Clash>),
    Missing(Vec<(String, Location)>),
}

fn walk_loaded(
    project: &Project<'_>,
    pins: &BTreeMap<String, String>,
    manifests: &dyn Manifests,
) -> Walked {
    let layout = BuildLayout::new(project.root);
    let mut seen: BTreeMap<String, Requirer> = BTreeMap::new();
    let mut missing = Vec::new();
    let mut needs = Needs::new();
    let mut clashes = Vec::new();
    let mut queue = VecDeque::from([(
        project.root.to_path_buf(),
        project.dependencies.clone(),
        Vec::<(String, String)>::new(),
        None::<Fetched>,
    )]);

    while let Some((declaring_root, dependencies, chain, scope)) = queue.pop_front() {
        let mut named = Vec::new();
        for (name, spec) in &dependencies {
            let source = match pins.get(name) {
                Some(version) if chain.is_empty() => &DependencySource::Registry {
                    version: version.clone(),
                },
                _ => &spec.source,
            };
            let Place {
                names,
                location,
                root,
                scope: child_scope,
            } = place(&layout, name, source, &declaring_root, scope.as_ref());
            let requirer = Requirer {
                chain: chain.clone(),
                names,
            };
            named.push((name.clone(), requirer.names.clone()));
            let mut found = |kind| {
                clashes.push(Clash {
                    package: name.clone(),
                    first: requirer.clone(),
                    kind,
                });
            };

            if let Some(first) = seen.get(name) {
                if judge(&first.names, &requirer.names) != Fit::Same {
                    clashes.push(Clash {
                        package: name.clone(),
                        first: first.clone(),
                        kind: ClashKind::With(requirer),
                    });
                }
                continue;
            }
            if let (DependencySource::Path { .. }, Some(scope)) = (source, &scope)
                && !path_dep_within_checkout(&scope.checkout, &root)
            {
                found(ClashKind::Unusable(
                    "it is a path outside the package that names it".to_string(),
                ));
                continue;
            }
            seen.insert(name.clone(), requirer.clone());
            match manifests.get(name, &location) {
                None => missing.push((name.clone(), location)),
                Some(Err(why)) => found(ClashKind::Unusable(why.to_string())),
                Some(Ok(facts)) => {
                    if let (Some(running), Some(min)) = (project.beamtalk, &facts.min_beamtalk)
                        && !min_beamtalk::supports(running, min)
                    {
                        found(ClashKind::NeedsBeamtalk(min.clone()));
                    }
                    let mut child_chain = chain.clone();
                    child_chain.push((name.clone(), facts.version.clone()));
                    queue.push_back((root, facts.dependencies.clone(), child_chain, child_scope));
                }
            }
        }
        let declaring = chain
            .last()
            .map_or(project.name, |(name, _)| name.as_str())
            .to_string();
        // The first one stays: a dependency may have the project's own name.
        needs.entry(declaring).or_insert((chain, named));
    }
    if clashes.is_empty() && missing.is_empty() {
        clashes.extend(circle(project.name, &needs));
    }
    // A clash found before everything is read may not be the first one, and
    // the answer must not depend on what happened to be read already.
    if missing.is_empty() {
        Walked::Done(clashes)
    } else {
        Walked::Missing(missing)
    }
}

/// What each package names, by the package's name: how it was reached, and its
/// dependencies.
type Needs = BTreeMap<String, (Vec<(String, String)>, Vec<(String, SourceId)>)>;

/// A circle in the graph of the project called `root`, if there is one. The
/// resolver refuses it (`check_not_circular` in `graph.rs`).
fn circle(root: &str, needs: &Needs) -> Option<Clash> {
    fn follow(
        name: &str,
        needs: &Needs,
        path: &mut Vec<String>,
        done: &mut BTreeSet<String>,
    ) -> Option<Clash> {
        path.push(name.to_string());
        if let Some((chain, dependencies)) = needs.get(name) {
            for (dependency, names) in dependencies {
                if let Some(start) = path.iter().position(|p| p == dependency) {
                    let mut around = path[start..].to_vec();
                    around.push(dependency.clone());
                    return Some(Clash {
                        package: dependency.clone(),
                        first: Requirer {
                            chain: chain.clone(),
                            names: names.clone(),
                        },
                        kind: ClashKind::Circle(around),
                    });
                }
                if !done.contains(dependency)
                    && let Some(found) = follow(dependency, needs, path, done)
                {
                    return Some(found);
                }
            }
        }
        path.pop();
        done.insert(name.to_string());
        None
    }
    follow(root, needs, &mut Vec::new(), &mut BTreeSet::new())
}

/// Where a dependency is, and where its own path dependencies start.
struct Place {
    names: SourceId,
    location: Location,
    root: Utf8PathBuf,
    scope: Option<Fetched>,
}

/// The place of dependency `name`, declared with `source` by the package in
/// `declaring_root`, which belongs to the fetched package `scope`, if any.
fn place(
    layout: &BuildLayout,
    name: &str,
    source: &DependencySource,
    declaring_root: &Utf8Path,
    scope: Option<&Fetched>,
) -> Place {
    let (names, location) = match source {
        DependencySource::Registry { version } => (
            SourceId::Registry(version.clone()),
            Location::Registry {
                version: version.clone(),
            },
        ),
        DependencySource::Git { url, reference } => {
            let (kind, value) = reference.kind_and_value();
            (
                SourceId::git(url, reference),
                Location::Git {
                    url: url.clone(),
                    kind: kind.to_string(),
                    reference: value.to_string(),
                },
            )
        }
        DependencySource::Path { path } => {
            let root = canonicalize_dep_path(
                declaring_root,
                &Utf8PathBuf::from(path.to_string_lossy().into_owned()),
            );
            let location = match scope {
                None => Location::Directory(root.clone()),
                Some(scope) => Location::Inside {
                    package: scope.package.clone(),
                    fetched: Box::new(scope.location.clone()),
                    directory: root
                        .strip_prefix(&scope.checkout)
                        .map_or_else(|_| root.clone(), Utf8Path::to_path_buf),
                },
            };
            return Place {
                names: SourceId::Path(root.clone()),
                location,
                root,
                scope: scope.cloned(),
            };
        }
    };
    let checkout = layout.dep_checkout_dir(name);
    Place {
        names,
        location: location.clone(),
        root: checkout.clone(),
        scope: Some(Fetched {
            package: name.to_string(),
            location,
            checkout,
        }),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_series_is_the_first_number_or_before_one_the_first_two() {
        for (from, to, new) in [
            ("0.3.6", "0.3.11", false),
            ("0.3.6", "0.4.0", true),
            ("0.9.0", "1.0.0", true),
            ("1.2.0", "1.10.3", false),
            ("1.2.0", "2.0.0", true),
        ] {
            assert_eq!(is_new_series(from, to), new, "{from} -> {to}");
        }
    }

    #[test]
    fn only_the_same_exact_version_fits_today() {
        let registry = |v: &str| SourceId::Registry(v.to_string());
        assert_eq!(judge(&registry("0.4.0"), &registry("0.4.0")), Fit::Same);
        assert_eq!(
            judge(&registry("0.4.0"), &registry("0.4.1")),
            Fit::DifferentVersions
        );
        let path = SourceId::Path("/x".into());
        assert_eq!(judge(&registry("0.4.0"), &path), Fit::DifferentSources);
    }
}
