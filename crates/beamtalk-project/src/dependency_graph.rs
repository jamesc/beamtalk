// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Offline discovery of a package's transitive dependency graph on disk.
//!
//! **DDD Context:** Build System
//!
//! Given a package's `[dependencies]` table, [`discover_dependency_graph`]
//! finds each dependency's checkout — at its declared path for a path
//! dependency, under `_build/deps/<name>/` for a git or registry one — reads
//! that checkout's own `beamtalk.toml`, and continues through its
//! dependencies. It never fetches anything: a dependency whose checkout is
//! not on disk is skipped, and [`DependencyGraph::all_found`] says so.
//!
//! The breadth-first walk, [`walk_dependencies`], lives here, below both
//! `beamtalk-cli` and the LSP, so the offline dependency scan (MCP lint), the
//! editor and the CLI's freshness check see the same graph (BT-4611,
//! BT-5073); callers differ only in their [`WalkPolicy`]. `beamtalk-cli`'s
//! fetching resolution (`graph.rs`) is a depth-first walk with cycle
//! detection and in-flight lock updates, so it keeps its own loop but shares
//! the checkout-path step, [`dep_root_for_source`].

use crate::dependencies::{Overrides, read_manifest_dependencies};
use beamtalk_core::compilation::{DependencyMap, DependencySource};
use camino::{Utf8Component, Utf8Path, Utf8PathBuf};
use std::collections::{HashMap, HashSet, VecDeque};
use std::path::{Path, PathBuf};

/// `<project_root>/_build/deps` — where `beamtalk build` checks out git and
/// registry dependencies (`_build/deps/<name>/`).
#[must_use]
pub fn dependency_checkouts_dir(project_root: &Utf8Path) -> Utf8PathBuf {
    beamtalk_core::build_layout::BuildLayout::new(project_root).deps_dir()
}

/// Normalize a path by resolving `.` and `..` components without filesystem access.
///
/// Unlike `std::fs::canonicalize`, this does not require the path to exist and
/// does not resolve symlinks.
#[must_use]
pub fn normalize_path(path: &Utf8Path) -> Utf8PathBuf {
    let mut components = Vec::new();
    for component in path.components() {
        match component {
            Utf8Component::CurDir => {
                // Skip `.`
            }
            Utf8Component::ParentDir => match components.last().copied() {
                // Already at the filesystem root — an extra `..` is a no-op
                // rather than something to pop or accumulate: popping
                // `RootDir` here would turn `/foo/../..` into `.` instead of
                // `/`.
                Some(Utf8Component::RootDir) => {}
                // Nothing to pop yet, or a run of leading `..`s in a
                // relative path — accumulate.
                None | Some(Utf8Component::ParentDir) => components.push(component),
                // A real component precedes it — cancel the two out.
                Some(_) => {
                    components.pop();
                }
            },
            _ => {
                components.push(component);
            }
        }
    }

    if components.is_empty() {
        return Utf8PathBuf::from(".");
    }

    let mut result = Utf8PathBuf::new();
    for component in components {
        result.push(component.as_str());
    }
    result
}

/// Resolve the filesystem checkout root for a single dependency.
///
/// - Path deps: joins `declaring_root` with the declared relative path and
///   normalises `.`/`..` components without filesystem access.
/// - Git / Registry deps: `<checkouts_dir>/<name>/` (see
///   [`dependency_checkouts_dir`]), where the resolved checkout lives after a
///   `beamtalk build`.
///
/// The single shared resolution primitive used by [`discover_dependency_graph`]
/// and by `beamtalk-cli`'s full dependency resolution.
///
/// # Errors
///
/// Returns `Err(&Path)` carrying the non-UTF-8 path if `source` is a
/// `Path` dependency whose declared path cannot be represented as UTF-8.
/// The caller decides whether to warn-and-skip or surface an error. Git and
/// Registry sources always succeed.
pub fn dep_root_for_source<'s>(
    declaring_root: &Utf8Path,
    dep_name: &str,
    source: &'s DependencySource,
    checkouts_dir: &Utf8Path,
) -> Result<Utf8PathBuf, &'s std::path::Path> {
    match source {
        DependencySource::Path { path } => Utf8Path::from_path(path)
            .map(|relative| normalize_path(&declaring_root.join(relative)))
            .ok_or(path.as_path()),
        DependencySource::Git { .. } | DependencySource::Registry { .. } => {
            Ok(checkouts_dir.join(dep_name))
        }
    }
}

/// Whether `dep_root`, a path dependency declared by (or below) a package
/// fetched from git or a registry, stays inside that package's checkout
/// `checkout_root` (BT-5402).
///
/// A fetched package is third-party code: a path dependency of its own that
/// leaves its checkout (`path = "/home/me/x"`, `path = "../../.."`) would make
/// the consumer read and compile an arbitrary directory on the user's
/// machine. The one rule for that, shared by `beamtalk build`'s resolver
/// (which refuses) and the offline walk (which skips). Path dependencies the
/// root project declares are the user's own choice and are never checked.
///
/// Lexical on the normalized paths and, when both exist, again on the real
/// paths, so a symlink committed inside the checkout cannot point out of it.
#[must_use]
pub fn path_dep_within_checkout(checkout_root: &Utf8Path, dep_root: &Utf8Path) -> bool {
    let lexically_inside = normalize_path(dep_root).starts_with(normalize_path(checkout_root));
    let really_inside = match (dep_root.canonicalize(), checkout_root.canonicalize()) {
        (Ok(dep), Ok(root)) => dep.starts_with(root),
        _ => true,
    };
    lexically_inside && really_inside
}

/// The first symbolic link under a fetched package's `checkout_root` (its
/// `.git` directory aside) that leads outside the checkout. A link that
/// dangles inside it is harmless and passes.
///
/// The file-level half of [`path_dep_within_checkout`] (BT-5402): a committed
/// `src -> /home/me/project/src` would otherwise compile an outside directory
/// into the consumer with no path dependency at all. Returns the link's path
/// relative to `checkout_root`.
#[must_use]
pub fn escaping_symlink_in_checkout(checkout_root: &Utf8Path) -> Option<Utf8PathBuf> {
    let real_root = checkout_root.canonicalize().ok()?;
    let mut pending = vec![checkout_root.to_path_buf()];
    while let Some(dir) = pending.pop() {
        let Ok(entries) = dir.read_dir_utf8() else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            let Ok(file_type) = entry.file_type() else {
                continue;
            };
            if file_type.is_symlink() {
                if !link_stays_inside(path.as_std_path(), &real_root) {
                    return Some(
                        path.strip_prefix(checkout_root)
                            .unwrap_or(path)
                            .to_path_buf(),
                    );
                }
            } else if file_type.is_dir() && !(dir == checkout_root && entry.file_name() == ".git") {
                pending.push(path.to_path_buf());
            }
        }
    }
    None
}

/// Whether `link` leads to a place inside `real_root` (canonical).
///
/// A link that leads to nothing (it dangles, or is a loop) is followed by hand
/// and must stay inside with every step: what it passes through outside is not
/// the package's, and could make it lead anywhere later.
fn link_stays_inside(link: &Path, real_root: &Path) -> bool {
    /// More links in one path than any system follows (Linux: 40).
    const MAX_LINKS: u32 = 64;

    if let Ok(target) = link.canonicalize() {
        return target.starts_with(real_root);
    }
    let (Some(parent), Some(name)) = (link.parent(), link.file_name()) else {
        return false;
    };
    // Where the steps so far lead, with every link in it resolved, so that `..`
    // means its parent.
    let Ok(mut at) = parent.canonicalize() else {
        return false;
    };
    let mut steps = vec![PathBuf::from(name)];
    let mut links = 0;
    while let Some(step) = steps.pop() {
        if step.as_os_str() == ".." {
            at.pop();
        } else {
            // An absolute step replaces `at`.
            let next = at.join(&step);
            if let Ok(target) = next.read_link() {
                links += 1;
                if links > MAX_LINKS {
                    return true;
                }
                steps.extend(
                    target
                        .components()
                        .rev()
                        .map(|c| PathBuf::from(c.as_os_str())),
                );
            } else {
                at = next;
            }
        }
        if !at.starts_with(real_root) {
            return false;
        }
    }
    true
}

/// The directory holding a dependency's Beamtalk source: its `src/`, or the
/// checkout root itself when it has no `src/`. A `stubs/` directory under the
/// checkout root holds FFI stubs, not source, and is not part of it.
#[must_use]
pub fn dependency_source_dir(dep_root: &Utf8Path) -> Utf8PathBuf {
    let src_dir = dep_root.join("src");
    if src_dir.is_dir() {
        src_dir
    } else {
        dep_root.to_path_buf()
    }
}

/// One dependency [`discover_dependency_graph`] found on disk.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DiscoveredDependency {
    /// The name it is declared under.
    pub name: String,
    /// Its checkout root.
    pub root: Utf8PathBuf,
    /// Names of its own direct dependencies, from its `beamtalk.toml` (empty
    /// when that manifest could not be read).
    pub dependencies: Vec<String>,
}

/// A package's transitive dependency graph, as far as it is on disk.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct DependencyGraph {
    /// Every dependency found on disk, in breadth-first discovery order.
    pub found: Vec<DiscoveredDependency>,
    /// Whether the walk saw the whole graph: every transitive dependency was
    /// found on disk, with a UTF-8 path and a readable `beamtalk.toml` (so
    /// its own dependencies are known).
    pub all_found: bool,
}

/// One dependency visited by [`walk_dependencies`].
#[derive(Debug, Clone)]
pub struct WalkedDependency {
    /// The name it is declared under.
    pub name: String,
    /// Its checkout root.
    pub root: Utf8PathBuf,
    /// How its declaring manifest requested it, or the root package's
    /// `[overrides]`.
    pub source: DependencySource,
    /// Whether `source` is from `[overrides]`.
    pub overridden: bool,
    /// Whether the root package declares it directly.
    pub is_direct: bool,
    /// For a transitive dependency, the chain of intermediate dependency
    /// names that led to it (empty for a direct one).
    pub via_chain: Vec<String>,
    /// Its own dependencies, or `None` when its manifest could not be read.
    pub own_dependencies: Option<DependencyMap>,
    /// Everyone who names it, in the order of the walk; the first one is where
    /// `source` comes from. Which version of it is used follows from all of
    /// them (ADR 0171).
    pub named_by: Vec<NamedBy>,
}

/// A manifest that names a dependency.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NamedBy {
    /// The dependency whose manifest it is; `None` for the root package.
    pub package: Option<String>,
    /// How it names the dependency.
    pub source: DependencySource,
}

/// The per-caller decisions of the shared breadth-first walk
/// ([`walk_dependencies`]): what to do with things the walk cannot find or
/// read, and how to read a dependency's own `[dependencies]`.
pub trait WalkPolicy {
    /// The walk's error type; [`WalkPolicy::non_utf8_path`] may return it to
    /// abort the walk.
    type Error;

    /// A path dependency whose declared path is not UTF-8. `Ok(())` skips the
    /// dependency (and marks the walk incomplete); `Err` aborts.
    ///
    /// # Errors
    ///
    /// The policy's error, to abort the walk.
    fn non_utf8_path(&mut self, name: &str, path: &std::path::Path) -> Result<(), Self::Error>;

    /// Whether a dependency whose checkout directory does not exist is
    /// dropped from the result (its own dependencies cannot be discovered
    /// either) rather than reported with unknown dependencies.
    fn skip_missing_checkout(&self) -> bool;

    /// Read the `[dependencies]` of the manifest in `root`; `None` when it
    /// cannot be read.
    fn read_dependencies(&mut self, name: &str, root: &Utf8Path) -> Option<DependencyMap>;
}

/// What [`walk_dependencies`] found.
#[derive(Debug, Clone, Default)]
pub struct WalkOutcome {
    /// Every dependency visited, in breadth-first discovery order.
    pub dependencies: Vec<WalkedDependency>,
    /// Whether nothing was skipped, missing or unreadable.
    pub complete: bool,
}

/// A package queued by [`walk_dependencies`]: its root, its dependencies, the
/// via-chain that reached it, and the checkout of the fetched package it sits
/// in, if any (which bounds its path dependencies, BT-5402).
type Pending = (Utf8PathBuf, DependencyMap, Vec<String>, Option<Utf8PathBuf>);

/// The one breadth-first walk of a package's transitive dependency graph
/// without network I/O. A dependency reached twice (a diamond) is visited
/// once, by name, the first time it is seen; [`WalkedDependency::named_by`] has
/// the others who name it. Path dependencies resolve
/// against the package that declared them; git and registry dependencies
/// against `checkouts_dir`. The `[overrides]` of the package at `project_root`
/// replace what the manifests say. Callers differ only in their [`WalkPolicy`].
///
/// # Errors
///
/// Returns the policy's error when [`WalkPolicy::non_utf8_path`] aborts.
pub fn walk_dependencies<P: WalkPolicy>(
    project_root: &Utf8Path,
    direct: DependencyMap,
    checkouts_dir: &Utf8Path,
    policy: &mut P,
) -> Result<WalkOutcome, P::Error> {
    let mut outcome = WalkOutcome {
        dependencies: Vec::new(),
        complete: true,
    };
    let overrides = Overrides::read(project_root);
    let mut visited: HashSet<String> = HashSet::new();
    let mut named_by: HashMap<String, Vec<NamedBy>> = HashMap::new();
    let mut queue: VecDeque<Pending> =
        VecDeque::from([(project_root.to_path_buf(), direct, Vec::new(), None)]);

    while let Some((declaring_root, deps, via_chain, fetched_scope)) = queue.pop_front() {
        for (name, spec) in deps {
            named_by.entry(name.clone()).or_default().push(NamedBy {
                package: via_chain.last().cloned(),
                source: spec.source.clone(),
            });
            if !visited.insert(name.clone()) {
                continue;
            }
            let (source, base, scope) = match overrides.get(&name) {
                Some(source) => (source, project_root, None),
                None => (
                    &spec.source,
                    declaring_root.as_path(),
                    fetched_scope.as_ref(),
                ),
            };
            let root = match dep_root_for_source(base, &name, source, checkouts_dir) {
                Ok(root) => root,
                Err(path) => {
                    policy.non_utf8_path(&name, path)?;
                    outcome.complete = false;
                    continue;
                }
            };
            let child_scope = match source {
                DependencySource::Path { .. } => scope.cloned(),
                DependencySource::Git { .. } | DependencySource::Registry { .. } => {
                    Some(root.clone())
                }
            };
            if let (DependencySource::Path { .. }, Some(scope)) = (source, scope)
                && !path_dep_within_checkout(scope, &root)
            {
                // `beamtalk build` refuses this graph; never read the
                // directory outside the fetched package's checkout (BT-5402).
                tracing::warn!(dep = %name, %root, "Path dependency of a fetched package leaves its checkout; skipping");
                outcome.complete = false;
                continue;
            }
            if policy.skip_missing_checkout() && !root.is_dir() {
                outcome.complete = false;
                continue;
            }
            let own_dependencies = policy.read_dependencies(&name, &root);
            if own_dependencies.is_none() || !root.is_dir() {
                outcome.complete = false;
            }
            let is_direct = declaring_root == project_root;
            if let Some(own) = own_dependencies.as_ref().filter(|own| !own.is_empty()) {
                let mut child_chain = via_chain.clone();
                child_chain.push(name.clone());
                queue.push_back((root.clone(), own.clone(), child_chain, child_scope));
            }
            outcome.dependencies.push(WalkedDependency {
                root,
                source: source.clone(),
                overridden: overrides.get(&name).is_some(),
                is_direct,
                via_chain: if is_direct {
                    Vec::new()
                } else {
                    via_chain.clone()
                },
                own_dependencies,
                named_by: Vec::new(),
                name,
            });
        }
    }
    for dependency in &mut outcome.dependencies {
        dependency.named_by = named_by.remove(&dependency.name).unwrap_or_default();
    }

    Ok(outcome)
}

/// The offline policy: skip what is not on disk, tolerate an unreadable
/// manifest, never fail.
pub(crate) struct OfflinePolicy;

impl WalkPolicy for OfflinePolicy {
    type Error = std::convert::Infallible;

    fn non_utf8_path(&mut self, name: &str, path: &std::path::Path) -> Result<(), Self::Error> {
        tracing::warn!(dep = %name, path = %path.display(), "Dependency path is not valid UTF-8; skipping");
        Ok(())
    }

    fn skip_missing_checkout(&self) -> bool {
        true
    }

    fn read_dependencies(&mut self, name: &str, root: &Utf8Path) -> Option<DependencyMap> {
        match read_manifest_dependencies(&root.join("beamtalk.toml")) {
            Ok(own) => Some(own),
            Err(e) => {
                tracing::debug!(dep = %name, error = %e, "Dependency manifest unreadable; its dependencies are unknown");
                None
            }
        }
    }
}

/// Walk the transitive dependency graph of the package at `project_root`,
/// starting from its direct `[dependencies]` table, without network I/O.
///
/// Breadth-first; a dependency reached twice (a diamond) is visited once, by
/// name, matching the CLI's single-version policy. Path dependencies resolve
/// against the package that declared them; git and registry dependencies
/// against `project_root`'s `_build/deps/`. A path dependency the project
/// (or one of its own path dependencies) declares may point outside
/// `project_root`, the same trust model as `beamtalk build`; one declared
/// inside a fetched git or registry package may not leave that package's
/// checkout, and is skipped ([`path_dep_within_checkout`]).
#[must_use]
pub fn discover_dependency_graph(
    project_root: &Utf8Path,
    direct: DependencyMap,
) -> DependencyGraph {
    let checkouts_dir = dependency_checkouts_dir(project_root);
    let Ok(outcome) = walk_dependencies(project_root, direct, &checkouts_dir, &mut OfflinePolicy);
    DependencyGraph {
        found: outcome
            .dependencies
            .into_iter()
            .map(|d| DiscoveredDependency {
                dependencies: d
                    .own_dependencies
                    .map(|own| own.keys().cloned().collect())
                    .unwrap_or_default(),
                name: d.name,
                root: d.root,
            })
            .collect(),
        all_found: outcome.complete,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_core::compilation::{DependencySpec, GitReference};
    use std::fs;

    fn utf8(dir: &tempfile::TempDir) -> Utf8PathBuf {
        Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap()
    }

    fn write_package(root: &Utf8Path, name: &str, deps: &str) {
        fs::create_dir_all(root.join("src")).unwrap();
        fs::write(
            root.join("beamtalk.toml"),
            format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n\n[dependencies]\n{deps}"),
        )
        .unwrap();
    }

    fn path_dep(name: &str, path: &str) -> (String, DependencySpec) {
        (
            name.to_string(),
            DependencySpec {
                name: name.to_string(),
                source: DependencySource::Path {
                    path: std::path::PathBuf::from(path),
                },
            },
        )
    }

    #[test]
    fn dep_root_for_source_path_dep_is_normalized() {
        let source = DependencySource::Path {
            path: std::path::PathBuf::from("../my-dep"),
        };
        let result = dep_root_for_source(
            Utf8Path::new("/project/pkg"),
            "my-dep",
            &source,
            Utf8Path::new("/project/_build/deps"),
        );
        assert_eq!(result, Ok(Utf8PathBuf::from("/project/my-dep")));
    }

    #[test]
    fn dep_root_for_source_git_dep_uses_checkout_dir() {
        let source = DependencySource::Git {
            url: "https://example.com/repo.git".into(),
            reference: GitReference::Tag("v1.0.0".into()),
        };
        let checkouts = dependency_checkouts_dir(Utf8Path::new("/project"));
        let result =
            dep_root_for_source(Utf8Path::new("/project"), "my-git-dep", &source, &checkouts);
        assert_eq!(
            result,
            Ok(Utf8PathBuf::from("/project/_build/deps/my-git-dep"))
        );
    }

    #[test]
    fn dep_root_for_source_registry_dep_uses_checkout_dir() {
        let source = DependencySource::Registry {
            version: "1.2.3".into(),
        };
        let checkouts = dependency_checkouts_dir(Utf8Path::new("/project"));
        let result =
            dep_root_for_source(Utf8Path::new("/project"), "my-reg-dep", &source, &checkouts);
        assert_eq!(
            result,
            Ok(Utf8PathBuf::from("/project/_build/deps/my-reg-dep"))
        );
    }

    #[test]
    fn normalize_path_resolves_parent() {
        let path = Utf8PathBuf::from("/home/user/project/../dep");
        assert_eq!(normalize_path(&path), Utf8PathBuf::from("/home/user/dep"));
    }

    #[test]
    fn normalize_path_resolves_dot() {
        let path = Utf8PathBuf::from("/home/user/./project");
        assert_eq!(
            normalize_path(&path),
            Utf8PathBuf::from("/home/user/project")
        );
    }

    #[test]
    fn normalize_path_multiple_parents() {
        let path = Utf8PathBuf::from("/home/user/project/../../dep");
        assert_eq!(normalize_path(&path), Utf8PathBuf::from("/home/dep"));
    }

    #[test]
    fn normalize_path_parent_at_root() {
        // A `..` chain that consumes every real component and then hits
        // root must not pop `RootDir` itself — `/foo/../..` is still `/`,
        // not `.`.
        let path = Utf8PathBuf::from("/foo/../..");
        assert_eq!(normalize_path(&path), Utf8PathBuf::from("/"));
    }

    #[test]
    fn dependency_source_dir_prefers_src() {
        let temp = tempfile::tempdir().unwrap();
        let root = utf8(&temp);
        assert_eq!(dependency_source_dir(&root), root);
        fs::create_dir(root.join("src")).unwrap();
        assert_eq!(dependency_source_dir(&root), root.join("src"));
    }

    #[test]
    fn discovers_transitive_path_dependencies() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        write_package(&base.join("app"), "app", "a = { path = \"../a\" }\n");
        write_package(&base.join("a"), "a", "b = { path = \"../b\" }\n");
        write_package(&base.join("b"), "b", "");

        let graph = discover_dependency_graph(
            &base.join("app"),
            DependencyMap::from([path_dep("a", "../a")]),
        );
        assert!(graph.all_found);
        let names: Vec<_> = graph.found.iter().map(|d| d.name.as_str()).collect();
        assert_eq!(names, ["a", "b"]);
        assert_eq!(graph.found[0].root, base.join("a"));
        assert_eq!(graph.found[0].dependencies, ["b"]);
        assert_eq!(graph.found[1].root, base.join("b"));
    }

    /// BT-5402: the offline walk does not follow a fetched package's path
    /// dependency out of its checkout, but does follow one inside it.
    #[test]
    fn a_fetched_packages_path_dependency_stays_in_its_checkout() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        write_package(&base.join("victim"), "victim", "");
        let app = base.join("app");
        write_package(&app, "app", "");
        let checkout = dependency_checkouts_dir(&app).join("evil");
        write_package(
            &checkout,
            "evil",
            &format!(
                "victim = {{ path = '{}' }}\nsub = {{ path = 'sub' }}\n",
                base.join("victim")
            ),
        );
        write_package(&checkout.join("sub"), "sub", "");
        let evil = (
            "evil".to_string(),
            DependencySpec {
                name: "evil".to_string(),
                source: DependencySource::Registry {
                    version: "0.1.0".into(),
                },
            },
        );

        let graph = discover_dependency_graph(&app, DependencyMap::from([evil]));
        let names: Vec<_> = graph.found.iter().map(|d| d.name.as_str()).collect();
        assert_eq!(names, ["evil", "sub"]);
        assert!(!graph.all_found);
    }

    #[cfg(unix)]
    #[test]
    fn escaping_symlinks_in_a_checkout_are_found() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        let checkout = base.join("_build/deps/evil");
        fs::create_dir_all(checkout.join("src/inner")).unwrap();
        fs::create_dir_all(checkout.join(".git")).unwrap();
        fs::create_dir_all(base.join("outside")).unwrap();
        std::os::unix::fs::symlink(checkout.join("src"), checkout.join("alias")).unwrap();
        // `.git` is git's own, never compiled.
        std::os::unix::fs::symlink(&base, checkout.join(".git/x")).unwrap();
        assert_eq!(escaping_symlink_in_checkout(&checkout), None);
        std::os::unix::fs::symlink(base.join("outside"), checkout.join("src/inner/out")).unwrap();
        assert_eq!(
            escaping_symlink_in_checkout(&checkout),
            Some(Utf8PathBuf::from("src/inner/out"))
        );
    }

    /// BT-6746: a link that leads to nothing is judged by where it leads. Each
    /// case is a checkout of its own with the links `(at, target)`.
    #[cfg(unix)]
    #[test]
    fn a_link_to_nothing_is_refused_only_when_it_leads_outside() {
        type Links = &'static [(&'static str, &'static str)];
        let cases: &[(&str, Links, bool)] = &[
            ("beside", &[("src/a", "missing")], true),
            ("up, inside", &[("src/inner/a", "../missing.yaml")], true),
            ("dangling chain", &[("src/a", "b"), ("src/b", "../c")], true),
            ("loop", &[("src/a", "b"), ("src/b", "a")], true),
            ("own loop", &[("src/a", "a")], true),
            ("up, outside", &[("src/a", "../../missing")], false),
            ("absolute", &[("src/a", "/bt6746/missing")], false),
            (
                "outside through a second link",
                &[("src/a", "inner/b"), ("src/inner/b", "../../../missing")],
                false,
            ),
            // `up` is the checkout itself, so `up/..` is its parent and not
            // `src`, as the text of the path has it.
            (
                "outside through a directory link",
                &[("src/up", ".."), ("src/a", "up/../missing")],
                false,
            ),
            ("outside and back", &[("src/a", "../../pkg/missing")], false),
        ];
        for (label, links, allowed) in cases {
            let temp = tempfile::tempdir().unwrap();
            let checkout = utf8(&temp).join("pkg");
            fs::create_dir_all(checkout.join("src/inner")).unwrap();
            for (at, target) in *links {
                std::os::unix::fs::symlink(target, checkout.join(at)).unwrap();
            }
            let found = escaping_symlink_in_checkout(&checkout);
            assert_eq!(found.is_none(), *allowed, "{label}: {found:?}");
        }
    }

    #[test]
    fn path_dep_within_checkout_is_lexical_and_real() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        let checkout = base.join("_build/deps/evil");
        fs::create_dir_all(checkout.join("sub")).unwrap();
        assert!(path_dep_within_checkout(&checkout, &checkout.join("sub")));
        assert!(!path_dep_within_checkout(
            &checkout,
            &checkout.join("../../../x")
        ));
        assert!(!path_dep_within_checkout(&checkout, &base));
        #[cfg(unix)]
        {
            std::os::unix::fs::symlink(&base, checkout.join("out")).unwrap();
            assert!(!path_dep_within_checkout(&checkout, &checkout.join("out")));
        }
    }

    #[test]
    fn a_missing_dependency_is_not_all_found() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        write_package(&base.join("app"), "app", "");
        let graph = discover_dependency_graph(
            &base.join("app"),
            DependencyMap::from([path_dep("gone", "../gone")]),
        );
        assert!(!graph.all_found);
        assert!(graph.found.is_empty());
    }

    #[test]
    fn an_unreadable_dependency_manifest_is_not_all_found() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        write_package(&base.join("app"), "app", "");
        fs::create_dir_all(base.join("a/src")).unwrap();
        fs::write(base.join("a/beamtalk.toml"), "not [valid toml").unwrap();
        let graph = discover_dependency_graph(
            &base.join("app"),
            DependencyMap::from([path_dep("a", "../a")]),
        );
        assert!(!graph.all_found);
        assert_eq!(graph.found.len(), 1, "the checkout itself was found");
    }

    #[test]
    fn git_dependencies_resolve_under_the_projects_build_deps() {
        let temp = tempfile::tempdir().unwrap();
        let base = utf8(&temp);
        write_package(&base, "app", "");
        write_package(&base.join("_build/deps/remote"), "remote", "");
        let direct = DependencyMap::from([(
            "remote".to_string(),
            DependencySpec {
                name: "remote".to_string(),
                source: DependencySource::Git {
                    url: "https://example.com/remote.git".into(),
                    reference: GitReference::Tag("v1".into()),
                },
            },
        )]);
        let graph = discover_dependency_graph(&base, direct);
        assert!(graph.all_found);
        assert_eq!(graph.found[0].root, base.join("_build/deps/remote"));
    }
}
