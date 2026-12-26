// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which versions a dependency graph uses, and what is in the way when they do
//! not fit together (ADR 0171).
//!
//! **DDD Context:** Build System
//!
//! A package names the lowest version it accepts. The graph uses the highest
//! one named, if all of them are in one compatible series. [`judge`] and
//! [`highest`] are the one place for that rule. The resolver (`graph.rs`), the
//! freshness check (`mod.rs`) and `deps upgrade` ask them, the last one through
//! [`resolve`], which works out all versions of a graph in memory, without
//! checking a package out.

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::{DependencyMap, DependencySource, GitReference};
use beamtalk_project::dependencies::Overrides;
use beamtalk_project::dependency_graph::path_dep_within_checkout;
use beamtalk_project::min_beamtalk;
use camino::{Utf8Path, Utf8PathBuf};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

use super::path::canonicalize_dep_path;
use super::registry::compare_versions;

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
    /// Two registry versions from series that are not compatible.
    DifferentSeries,
    /// Two places to get the package from.
    DifferentSources,
}

/// The rule: a package appears once in the graph, so everyone who names it has
/// to name the same source, and for the registry versions of one series. Then
/// [`highest`] says which one is used.
pub(super) fn judge(first: &SourceId, second: &SourceId) -> Fit {
    match (first, second) {
        _ if first == second => Fit::Same,
        (SourceId::Registry(a), SourceId::Registry(b)) if is_new_series(a, b) => {
            Fit::DifferentSeries
        }
        (SourceId::Registry(_), SourceId::Registry(_)) => Fit::Same,
        _ => Fit::DifferentSources,
    }
}

/// The version to use when `versions` are named: the highest.
pub(super) fn highest<'a>(versions: impl IntoIterator<Item = &'a str>) -> Option<&'a str> {
    versions.into_iter().max_by(|a, b| compare_versions(a, b))
}

/// Whether going from `from` to `to` starts a new series, which may break its
/// users: another first number, or before 1.0 another second one.
pub(crate) fn is_new_series(from: &str, to: &str) -> bool {
    series(from) != series(to)
}

/// The compatible series of `version`: `0.4` for 0.4.1, `1` for 1.2.0.
pub(super) fn series(version: &str) -> &str {
    let mut dots = version.match_indices('.').map(|(at, _)| at);
    let end = if version.starts_with("0.") {
        dots.nth(1)
    } else {
        dots.next()
    };
    &version[..end.unwrap_or(version.len())]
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

/// What [`resolve`] needs to know of a package's manifest.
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
    pub overrides: &'a Overrides,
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
    /// The package that names it and its version; `None` for the project.
    pub(super) fn by(&self) -> Option<(&str, &str)> {
        self.chain
            .last()
            .map(|(name, version)| (name.as_str(), version.as_str()))
    }

    /// The registry version it names.
    pub(super) fn version(&self) -> Option<&str> {
        match &self.names {
            SourceId::Registry(version) => Some(version),
            _ => None,
        }
    }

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
    /// Packages that depend on each other.
    Circle(Vec<InCircle>),
}

/// A package on the way round a circle; it depends on the next one, and the
/// last one on the first.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct InCircle {
    pub package: String,
    /// `None` for the project itself.
    pub version: Option<String>,
    /// Whether the graph uses this version, or a higher one that is named too.
    pub used: bool,
}

/// `a 1.1.0 -> b 1.0.0 -> a`
pub(super) fn way_round(circle: &[InCircle]) -> String {
    let mut steps: Vec<String> = circle
        .iter()
        .map(|at| match &at.version {
            Some(version) => format!("{} {version}", at.package),
            None => at.package.clone(),
        })
        .collect();
    steps.extend(circle.first().map(|at| at.package.clone()));
    steps.join(" -> ")
}

/// The directory a fetched package's path dependencies must stay in.
#[derive(Clone)]
struct Fetched {
    package: String,
    location: Location,
    checkout: Utf8PathBuf,
}

/// The version of each registry package, by its name.
pub(super) type Versions = BTreeMap<String, String>;

/// The versions of a graph.
#[derive(Debug, Default)]
pub(super) struct Resolution {
    /// The registry versions it uses.
    pub versions: Versions,
    /// Everything in the way, in the order found; none means that they fit.
    pub clashes: Vec<Clash>,
}

/// Work out the versions of the project's graph, with the project's registry
/// pins replaced by `pins`.
///
/// Each round walks the graph with the versions chosen so far, and chooses the
/// highest version named on that walk for the next one, from scratch: a version
/// that lost has no say. It ends when a round gives the versions it started
/// with. Without a circle among the packages read, each round settles at least
/// the next package in the order of who names whom, so there is one answer.
/// With one there may be several or none, so a circle ends it, also when a
/// version in it lost.
///
/// # Errors
///
/// Only what [`Manifests::load`] fails with.
pub(super) fn resolve(
    project: &Project<'_>,
    pins: &Versions,
    manifests: &mut dyn Manifests,
) -> miette::Result<Resolution> {
    let mut chosen = Versions::new();
    let mut read = Needs::new();
    loop {
        let round = loop {
            match walk(project, pins, &chosen, manifests) {
                Walked::Done(round) => break round,
                Walked::Missing(wanted) => manifests.load(&wanted)?,
            }
        };
        let next: Versions = round
            .named
            .iter()
            .filter(|(name, _)| round.used.contains_key(*name))
            .filter_map(|(name, by)| {
                let version = highest(by.iter().filter_map(Requirer::version))?;
                Some((name.clone(), version.to_string()))
            })
            .collect();
        read.extend(round.needs);
        if let Some(circle) = circle(project.name, &read, &next) {
            return Ok(Resolution {
                versions: round.used,
                clashes: vec![circle],
            });
        }
        if next == round.used {
            return Ok(Resolution {
                versions: round.used,
                clashes: round.clashes,
            });
        }
        chosen = next;
    }
}

enum Walked {
    Done(Round),
    Missing(Vec<(String, Location)>),
}

/// One walk of the graph.
struct Round {
    used: Versions,
    /// Everyone who names a package, in the order of the walk.
    named: BTreeMap<String, Vec<Requirer>>,
    needs: Needs,
    clashes: Vec<Clash>,
}

impl Round {
    fn note_need(&mut self, release: &(String, Option<String>), name: &str, by: &Requirer) {
        let needs = self.needs.entry(release.clone()).or_default();
        needs.insert(name.to_string(), by.clone());
    }

    /// A version that does not work is the doing of whoever names that version.
    fn blame_who_named_the_version(&mut self) {
        for clash in &mut self.clashes {
            if !matches!(clash.kind, ClashKind::With(_))
                && let Some(version) = self.used.get(&clash.package)
                && let Some(by) = self.named[&clash.package]
                    .iter()
                    .find(|by| by.version() == Some(version.as_str()))
            {
                clash.first = by.clone();
            }
        }
    }
}

/// Walk the graph breadth first with the versions in `chosen`. A package that
/// is not in it is used in the version named first.
fn walk(
    project: &Project<'_>,
    pins: &Versions,
    chosen: &Versions,
    manifests: &dyn Manifests,
) -> Walked {
    let layout = BuildLayout::new(project.root);
    let mut missing = Vec::new();
    let mut round = Round {
        used: Versions::new(),
        named: BTreeMap::new(),
        needs: Needs::new(),
        clashes: Vec::new(),
    };
    let mut queue = VecDeque::from([(
        project.root.to_path_buf(),
        project.dependencies.clone(),
        Vec::<(String, String)>::new(),
        None::<Fetched>,
    )]);

    while let Some((declaring_root, dependencies, chain, scope)) = queue.pop_front() {
        let release = match chain.last() {
            Some((name, version)) => (name.clone(), Some(version.clone())),
            None => (project.name.to_string(), None),
        };
        for (name, spec) in &dependencies {
            let overridden = project.overrides.get(name);
            let (declaring_root, scope) = match overridden {
                Some(_) => (project.root, None),
                None => (declaring_root.as_path(), scope.as_ref()),
            };
            let pin = pins.get(name).filter(|_| chain.is_empty());
            let mut source = match (overridden, pin) {
                (Some(source), _) => source.clone(),
                (None, Some(version)) => DependencySource::Registry {
                    version: version.clone(),
                },
                (None, None) => spec.source.clone(),
            };
            let names = source_id(declaring_root, &source);
            if let (DependencySource::Registry { version }, Some(better)) =
                (&mut source, chosen.get(name))
            {
                version.clone_from(better);
            }
            let requirer = Requirer {
                chain: chain.clone(),
                names,
            };
            round.note_need(&release, name, &requirer);
            let requirers = round.named.entry(name.clone()).or_default();
            requirers.push(requirer.clone());
            if requirers.len() > 1 {
                if judge(&requirers[0].names, &requirer.names) != Fit::Same {
                    round.clashes.push(Clash {
                        package: name.clone(),
                        first: requirers[0].clone(),
                        kind: ClashKind::With(requirer),
                    });
                }
                continue;
            }
            let Place {
                location,
                root,
                scope: child_scope,
            } = place(&layout, name, &source, declaring_root, scope);
            let mut found = |kind| {
                round.clashes.push(Clash {
                    package: name.clone(),
                    first: requirer.clone(),
                    kind,
                });
            };
            if let (DependencySource::Path { .. }, Some(scope)) = (&source, scope)
                && !path_dep_within_checkout(&scope.checkout, &root)
            {
                found(ClashKind::Unusable(
                    "it is a path outside the package that names it".to_string(),
                ));
                continue;
            }
            if let DependencySource::Registry { version } = source {
                round.used.insert(name.clone(), version);
            }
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
    }
    // A clash found before everything is read may not be the first one, and
    // the answer must not depend on what happened to be read already.
    if !missing.is_empty() {
        return Walked::Missing(missing);
    }
    round.blame_who_named_the_version();
    Walked::Done(round)
}

/// What each version of a package that was read names. The version is `None`
/// for the project.
type Needs = BTreeMap<(String, Option<String>), BTreeMap<String, Requirer>>;

/// A circle in everything that was read, if there is one.
fn circle(root: &str, needs: &Needs, used: &Versions) -> Option<Clash> {
    type Edges<'a> = BTreeMap<&'a str, Vec<(&'a Option<String>, &'a str, &'a Requirer)>>;

    fn follow<'a>(
        name: &'a str,
        edges: &Edges<'a>,
        path: &mut Vec<(&'a str, &'a Option<String>)>,
        done: &mut BTreeSet<&'a str>,
        used: &Versions,
    ) -> Option<Clash> {
        for (version, dependency, requirer) in edges.get(name).into_iter().flatten() {
            path.push((name, version));
            if let Some(start) = path.iter().position(|(on_path, _)| on_path == dependency) {
                let around = path[start..].iter().map(|(package, version)| InCircle {
                    package: (*package).to_string(),
                    version: (*version).clone(),
                    used: match (version, used.get(*package)) {
                        (Some(version), Some(used)) => version == used,
                        _ => true,
                    },
                });
                return Some(Clash {
                    package: (*dependency).to_string(),
                    first: (*requirer).clone(),
                    kind: ClashKind::Circle(around.collect()),
                });
            }
            if !done.contains(dependency)
                && let Some(found) = follow(dependency, edges, path, done, used)
            {
                return Some(found);
            }
            path.pop();
        }
        done.insert(name);
        None
    }

    let mut edges = Edges::new();
    for ((package, version), names) in needs {
        for (dependency, requirer) in names {
            edges.entry(package.as_str()).or_default().push((
                version,
                dependency.as_str(),
                requirer,
            ));
        }
    }
    follow(root, &edges, &mut Vec::new(), &mut BTreeSet::new(), used)
}

/// Where a dependency is, and where its own path dependencies start.
struct Place {
    location: Location,
    root: Utf8PathBuf,
    scope: Option<Fetched>,
}

fn path_root(declaring_root: &Utf8Path, path: &std::path::Path) -> Utf8PathBuf {
    let path = Utf8PathBuf::from(path.to_string_lossy().into_owned());
    canonicalize_dep_path(declaring_root, &path)
}

/// The source that a package in `declaring_root` names.
fn source_id(declaring_root: &Utf8Path, source: &DependencySource) -> SourceId {
    match source {
        DependencySource::Registry { version } => SourceId::Registry(version.clone()),
        DependencySource::Git { url, reference } => SourceId::git(url, reference),
        DependencySource::Path { path } => SourceId::Path(path_root(declaring_root, path)),
    }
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
    let location = match source {
        DependencySource::Registry { version } => Location::Registry {
            version: version.clone(),
        },
        DependencySource::Git { url, reference } => {
            let (kind, value) = reference.kind_and_value();
            Location::Git {
                url: url.clone(),
                kind: kind.to_string(),
                reference: value.to_string(),
            }
        }
        DependencySource::Path { path } => {
            let root = path_root(declaring_root, path);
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
                location,
                root,
                scope: scope.cloned(),
            };
        }
    };
    let checkout = layout.dep_checkout_dir(name);
    Place {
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
    fn versions_of_one_series_fit_and_the_highest_is_used() {
        let registry = |v: &str| SourceId::Registry(v.to_string());
        assert_eq!(judge(&registry("0.4.0"), &registry("0.4.1")), Fit::Same);
        assert_eq!(
            judge(&registry("0.3.11"), &registry("0.4.0")),
            Fit::DifferentSeries
        );
        let path = SourceId::Path("/x".into());
        assert_eq!(judge(&registry("0.4.0"), &path), Fit::DifferentSources);
        assert_eq!(highest(["0.4.2", "0.4.10", "0.4.9"]), Some("0.4.10"));
    }
}
