// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the compiled dependencies of a project were built from, and whether
//! that is still what is on disk (BT-6888).
//!
//! **DDD Context:** Build System
//!
//! `beamtalk build` and `beamtalk deps build` record the files that decide what
//! a project's dependencies compile to: the project's manifest and lockfile,
//! and each dependency's manifest, `.bt` sources, `native/` and `priv/`. A
//! running workspace asks the compiler port on every `:sync` whether that
//! record still holds, and runs `beamtalk deps build` only when it does not.
//! The question must be cheap, so a file is compared by size and modification
//! time, never read: an unchanged project costs one `stat` per file, no process
//! and no network.
//!
//! A command that is about to compile dependencies marks the record incomplete
//! first ([`mark_incomplete`]). Until a build completes it, the answer is
//! "changed", so a workspace never takes up half-written artifacts: it runs the
//! build itself, which waits for the other one's project lock.

use std::collections::BTreeMap;
use std::time::UNIX_EPOCH;

use beamtalk_core::build_layout::BuildLayout;
use beamtalk_core::compilation::DependencyMap;
use beamtalk_core::compilation::dep_order::topological_order;
use beamtalk_core::file_walker::{FileWalker, collect_project_source_files};
use camino::{Utf8Path, Utf8PathBuf};
use serde::{Deserialize, Serialize};

use crate::dependencies::read_manifest_dependencies;
use crate::dependency_graph::{
    DependencyGraph, dependency_checkouts_dir, discover_dependency_graph, normalize_path,
};

/// Schema of the record. A record with another one counts as missing.
const SCHEMA: u32 = 1;

/// The owner under which the project's own manifest and lockfile are listed;
/// no package can have this name.
const PROJECT: &str = ".";

/// The files of a project that decide its dependencies.
const PROJECT_FILES: [&str; 2] = ["beamtalk.toml", LOCKFILE];
const LOCKFILE: &str = "beamtalk.lock";

/// A file's size and modification time.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
struct FileStamp {
    size: u64,
    secs: u64,
    nanos: u32,
}

impl FileStamp {
    fn of(path: &Utf8Path) -> Option<Self> {
        let meta = std::fs::metadata(path).ok()?;
        let modified = meta.modified().ok()?.duration_since(UNIX_EPOCH).ok()?;
        Some(Self {
            size: meta.len(),
            secs: modified.as_secs(),
            nanos: modified.subsec_nanos(),
        })
    }
}

/// The files of one package, by path relative to its root.
type PackageFiles = BTreeMap<String, FileStamp>;

/// The record on disk.
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
struct Record {
    schema: u32,
    /// Whether the dependencies were built from `packages`; `false` from the
    /// moment a command starts to compile them until a build has finished.
    complete: bool,
    /// Each package's files, by package name.
    packages: BTreeMap<String, PackageFiles>,
}

/// One dependency of a project, as it is on disk now.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Dependency {
    /// The name it is declared under.
    pub name: String,
    /// The directory of its `beamtalk.toml`.
    pub root: Utf8PathBuf,
    /// The Erlang modules of its `native/` directory, sorted.
    pub native_modules: Vec<String>,
}

/// The dependencies of a project and the files they are built from, now.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DependencyInputs {
    /// Every dependency on disk, each one after those it depends on.
    pub dependencies: Vec<Dependency>,
    /// The rebar3 packages the lockfile pins, sorted: each an OTP application.
    pub native_packages: Vec<String>,
    packages: BTreeMap<String, PackageFiles>,
    /// Whether the project's manifest declares any dependency, rebar3 packages included.
    declared: bool,
    /// Whether every dependency of the graph is on disk.
    all_found: bool,
}

/// Look at the dependencies of the project at `project_root`, without network
/// access. A manifest that cannot be read declares nothing here; the build
/// reports it.
#[must_use]
pub fn scan(project_root: &Utf8Path) -> DependencyInputs {
    let direct: DependencyMap =
        read_manifest_dependencies(&project_root.join("beamtalk.toml")).unwrap_or_default();
    let declared = !direct.is_empty() || declares_native_packages(project_root);
    let graph = discover_dependency_graph(project_root, direct);
    let mut packages = BTreeMap::from([(
        PROJECT.to_string(),
        stamps(
            project_root,
            PROJECT_FILES.iter().map(|name| project_root.join(name)),
        ),
    )]);
    for dependency in &graph.found {
        packages.insert(dependency.name.clone(), package_files(&dependency.root));
    }
    DependencyInputs {
        all_found: graph.all_found,
        dependencies: in_build_order(graph),
        native_packages: locked_native_packages(project_root),
        packages,
        declared,
    }
}

/// Whether the compiled dependencies of `project_root` were built from `now`
/// and are all there.
#[must_use]
pub fn is_current(project_root: &Utf8Path, now: &DependencyInputs) -> bool {
    let layout = BuildLayout::new(project_root);
    if !now.declared {
        // Nothing to build, and nothing recorded. What an earlier manifest
        // declared may still be there; a build removes it.
        return !has_directories(&layout.deps_dir());
    }
    let native_ebin = layout.native_ebin_dir();
    now.all_found
        && read_record(project_root)
            .is_some_and(|record| record.complete && record.packages == now.packages)
        && now.dependencies.iter().all(|dependency| {
            layout.dep_ebin_dir(&dependency.name).is_dir()
                && dependency
                    .native_modules
                    .iter()
                    .all(|module| native_ebin.join(format!("{module}.beam")).is_file())
        })
}

/// Whether a source file or the manifest of dependency `name` was added,
/// removed or changed since the last recorded build. `false` when there is
/// nothing to compare with.
///
/// Its modification time alone cannot answer this: a removed file has none, and
/// a file can be replaced by an older one.
#[must_use]
pub fn sources_changed(project_root: &Utf8Path, now: &DependencyInputs, name: &str) -> bool {
    let sources = |files: Option<&PackageFiles>| -> Option<PackageFiles> {
        let mut files = files?.clone();
        files.retain(|path, _| !in_dir(path, "native") && !in_dir(path, "priv"));
        Some(files)
    };
    let Some(record) = read_record(project_root) else {
        return false;
    };
    let before = sources(record.packages.get(name));
    before.is_some() && before != sources(now.packages.get(name))
}

/// Say that the dependencies are about to be compiled: from now on
/// [`is_current`] is false, until [`record_built`].
///
/// # Errors
///
/// Returns the I/O error if an existing record cannot be rewritten. The caller
/// must not go on then: a reader would take what it writes for complete.
pub fn mark_incomplete(project_root: &Utf8Path) -> std::io::Result<()> {
    match read_record(project_root) {
        Some(record) if record.complete => write_record(
            project_root,
            &Record {
                complete: false,
                ..record
            },
        ),
        _ => Ok(()),
    }
}

/// Record that the dependencies were built, `before` being what [`scan`] saw
/// when the build started.
///
/// A file the build itself writes (a checkout, the lockfile) is recorded as it
/// is now, every other one as it was before: one that was edited meanwhile may
/// or may not be in the build, so it must count as changed.
///
/// # Errors
///
/// Returns the I/O error if the record cannot be written.
pub fn record_built(project_root: &Utf8Path, before: &DependencyInputs) -> std::io::Result<()> {
    let now = scan(project_root);
    if !now.declared {
        return Ok(());
    }
    let checkouts = normalize_path(&dependency_checkouts_dir(project_root));
    let mut packages = before.packages.clone();
    for dependency in &now.dependencies {
        if normalize_path(&dependency.root).starts_with(&checkouts) {
            let files = now.packages[&dependency.name].clone();
            packages.insert(dependency.name.clone(), files);
        }
    }
    packages.retain(|name, _| now.packages.contains_key(name));
    let project = packages.entry(PROJECT.to_string()).or_default();
    match now.packages[PROJECT].get(LOCKFILE) {
        Some(stamp) => project.insert(LOCKFILE.to_string(), *stamp),
        None => project.remove(LOCKFILE),
    };
    let record = Record {
        schema: SCHEMA,
        complete: true,
        packages,
    };
    if read_record(project_root).as_ref() == Some(&record) {
        return Ok(());
    }
    write_record(project_root, &record)
}

/// Whether the manifest has a `[native.dependencies]` entry. A build of those
/// writes to `_build/` too, also in a project without `[dependencies]`.
fn declares_native_packages(project_root: &Utf8Path) -> bool {
    std::fs::read_to_string(project_root.join("beamtalk.toml"))
        .ok()
        .and_then(|text| text.parse::<toml::Table>().ok())
        .and_then(|manifest| {
            manifest
                .get("native")?
                .get("dependencies")?
                .as_table()
                .cloned()
        })
        .is_some_and(|packages| !packages.is_empty())
}

/// The names in the lockfile's `[[native_package]]` entries. The whole lockfile is
/// `beamtalk-cli`'s (`deps::lockfile`), whose tests hold the two readers together.
fn locked_native_packages(project_root: &Utf8Path) -> Vec<String> {
    #[derive(Default, Deserialize)]
    struct Lock {
        #[serde(default)]
        native_package: Vec<Entry>,
    }
    #[derive(Deserialize)]
    struct Entry {
        name: String,
    }
    let lock: Lock = std::fs::read_to_string(project_root.join(LOCKFILE))
        .ok()
        .and_then(|text| toml::from_str(&text).ok())
        .unwrap_or_default();
    let mut names: Vec<String> = lock.native_package.into_iter().map(|p| p.name).collect();
    names.sort();
    names
}

fn read_record(project_root: &Utf8Path) -> Option<Record> {
    let path = BuildLayout::new(project_root).dep_inputs_path();
    let record: Record = serde_json::from_str(&std::fs::read_to_string(path).ok()?).ok()?;
    (record.schema == SCHEMA).then_some(record)
}

/// Written next to its final place and renamed, so a reader sees a whole record.
fn write_record(project_root: &Utf8Path, record: &Record) -> std::io::Result<()> {
    let path = BuildLayout::new(project_root).dep_inputs_path();
    if let Some(dir) = path.parent() {
        std::fs::create_dir_all(dir)?;
    }
    // One writer at a time: every caller holds the project build lock.
    let staged = path.with_extension("tmp");
    std::fs::write(&staged, serde_json::to_string(record)?)?;
    std::fs::rename(&staged, &path)
}

fn has_directories(dir: &Utf8Path) -> bool {
    std::fs::read_dir(dir)
        .into_iter()
        .flatten()
        .flatten()
        .any(|entry| entry.path().is_dir())
}

fn in_dir(path: &str, dir: &str) -> bool {
    Utf8Path::new(path).starts_with(dir)
}

fn package_files(root: &Utf8Path) -> PackageFiles {
    let mut files = vec![root.join("beamtalk.toml")];
    files.extend(collect_project_source_files(root).unwrap_or_default());
    for dir in ["native", "priv"] {
        let dir = root.join(dir);
        if dir.is_dir() {
            files.extend(all_files(&dir));
        }
    }
    stamps(root, files.into_iter())
}

/// Every file below `dir`, whatever its extension and whether git ignores it.
fn all_files(dir: &Utf8Path) -> Vec<Utf8PathBuf> {
    let mut files = Vec::new();
    let mut pending = vec![dir.to_path_buf()];
    while let Some(dir) = pending.pop() {
        for entry in dir.read_dir_utf8().into_iter().flatten().flatten() {
            let path = entry.path().to_path_buf();
            // Not through a symlinked directory: it could lead back here.
            match entry.file_type() {
                Ok(kind) if kind.is_dir() => pending.push(path),
                _ => files.push(path),
            }
        }
    }
    files
}

fn stamps(root: &Utf8Path, files: impl Iterator<Item = Utf8PathBuf>) -> PackageFiles {
    files
        .filter_map(|file| {
            let relative = file.strip_prefix(root).unwrap_or(&file).to_string();
            Some((relative, FileStamp::of(&file)?))
        })
        .collect()
}

/// The dependencies in the order they are compiled. A graph with a cycle has
/// none; the build refuses it, so any order will do here.
fn in_build_order(graph: DependencyGraph) -> Vec<Dependency> {
    let edges = graph
        .found
        .iter()
        .map(|d| (d.name.clone(), d.dependencies.clone()))
        .collect();
    let order = topological_order(&edges, PROJECT).unwrap_or_default();
    let place = |name: &str| order.iter().position(|n| n == name);
    let mut found = graph.found;
    found.sort_by_key(|dependency| place(&dependency.name));
    found
        .into_iter()
        .map(|dependency| Dependency {
            native_modules: native_modules(&dependency.root),
            name: dependency.name,
            root: dependency.root,
        })
        .collect()
}

fn native_modules(root: &Utf8Path) -> Vec<String> {
    let dir = root.join("native");
    if !dir.is_dir() {
        return Vec::new();
    }
    let mut modules: Vec<String> = FileWalker::new()
        .extensions(&["erl"])
        .recursive(false)
        .walk(&dir)
        .unwrap_or_default()
        .iter()
        .filter_map(|file| file.file_stem().map(str::to_owned))
        .collect();
    modules.sort();
    modules
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use std::time::{Duration, SystemTime};

    /// A project `app` that depends on `lib` by path; `lib` on `base`.
    struct Fixture {
        _temp: tempfile::TempDir,
        top: Utf8PathBuf,
    }

    impl Fixture {
        fn new() -> Self {
            let temp = tempfile::tempdir().unwrap();
            let top = Utf8PathBuf::from_path_buf(temp.path().canonicalize().unwrap()).unwrap();
            let fixture = Self { _temp: temp, top };
            fixture.manifest("app", "lib = { path = \"../lib\" }");
            fixture.manifest("lib", "base = { path = \"../base\" }");
            fixture.manifest("base", "");
            fixture.write("lib/src/A.bt", "Object subclass: A\n");
            fixture.write("lib/native/lib_native.erl", "-module(lib_native).\n");
            fixture.write("base/src/B.bt", "Object subclass: B\n");
            fixture
        }

        fn write(&self, path: &str, text: &str) {
            let path = self.top.join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, text).unwrap();
        }

        fn manifest(&self, package: &str, dependencies: &str) {
            self.write(
                &format!("{package}/beamtalk.toml"),
                &format!(
                    "[package]\nname = \"{package}\"\nversion = \"0.1.0\"\n\n\
                     [dependencies]\n{dependencies}\n"
                ),
            );
        }

        fn app(&self) -> Utf8PathBuf {
            self.top.join("app")
        }

        /// What a build does: compile, then record.
        fn build(&self) {
            let before = scan(&self.app());
            self.write("app/_build/deps/lib/ebin/lib.app", "");
            self.write("app/_build/deps/base/ebin/base.app", "");
            self.write("app/_build/dev/native/ebin/lib_native.beam", "");
            record_built(&self.app(), &before).unwrap();
        }

        fn current(&self) -> bool {
            is_current(&self.app(), &scan(&self.app()))
        }
    }

    #[test]
    fn a_build_is_current_until_an_input_changes() {
        type Change = fn(&Fixture);
        let changes: [(&str, Change); 7] = [
            ("nothing", |_| {}),
            ("a source is edited", |f| f.write("lib/src/A.bt", "edited")),
            ("a source is added", |f| f.write("base/src/C.bt", "")),
            ("a source is removed", |f| {
                fs::remove_file(f.top.join("lib/src/A.bt")).unwrap();
            }),
            ("a native header is added", |f| {
                f.write("lib/native/include/x.hrl", "");
            }),
            ("a lockfile appears", |f| f.write("app/beamtalk.lock", "")),
            ("a compiled dependency is gone", |f| {
                fs::remove_dir_all(f.top.join("app/_build/deps/base")).unwrap();
            }),
        ];
        for (what, change) in changes {
            let fixture = Fixture::new();
            assert!(!fixture.current(), "never built");
            fixture.build();
            assert!(fixture.current(), "just built");
            change(&fixture);
            assert_eq!(fixture.current(), what == "nothing", "{what}");
        }
    }

    #[test]
    fn a_source_replaced_by_an_older_one_counts_as_changed() {
        let fixture = Fixture::new();
        fixture.build();
        let source = fs::File::options()
            .write(true)
            .open(fixture.top.join("lib/src/A.bt"))
            .unwrap();
        source
            .set_modified(SystemTime::now() - Duration::from_hours(1))
            .unwrap();
        assert!(!fixture.current());
        let now = scan(&fixture.app());
        assert!(sources_changed(&fixture.app(), &now, "lib"));
        assert!(!sources_changed(&fixture.app(), &now, "base"));
    }

    #[test]
    fn native_files_are_inputs_but_not_sources() {
        let fixture = Fixture::new();
        fixture.build();
        fixture.write("lib/native/lib_native.erl", "edited");
        assert!(!fixture.current());
        assert!(!sources_changed(
            &fixture.app(),
            &scan(&fixture.app()),
            "lib"
        ));
    }

    #[test]
    fn a_file_edited_during_the_build_counts_as_changed() {
        let fixture = Fixture::new();
        fixture.build();
        let before = scan(&fixture.app());
        fixture.write("lib/src/A.bt", "edited meanwhile");
        // The build writes the lockfile, so that change is its own.
        fixture.write("app/beamtalk.lock", "");
        record_built(&fixture.app(), &before).unwrap();
        assert!(!fixture.current());
        fixture.build();
        assert!(fixture.current());
    }

    #[test]
    fn a_started_build_is_not_current_until_it_is_recorded() {
        let fixture = Fixture::new();
        fixture.build();
        mark_incomplete(&fixture.app()).unwrap();
        assert!(!fixture.current());
        // It still knows what the last build saw.
        fs::remove_file(fixture.top.join("lib/src/A.bt")).unwrap();
        assert!(sources_changed(
            &fixture.app(),
            &scan(&fixture.app()),
            "lib"
        ));
        fixture.build();
        assert!(fixture.current());
    }

    #[test]
    fn dependencies_come_after_those_they_depend_on() {
        let fixture = Fixture::new();
        let names: Vec<(String, Vec<String>)> = scan(&fixture.app())
            .dependencies
            .into_iter()
            .map(|d| (d.name, d.native_modules))
            .collect();
        assert_eq!(
            names,
            [
                ("base".to_string(), vec![]),
                ("lib".to_string(), vec!["lib_native".to_string()]),
            ]
        );
    }

    #[test]
    fn a_changed_rebar3_package_counts_without_other_dependencies() {
        let fixture = Fixture::new();
        let native = |version: &str| {
            fixture.manifest(
                "app",
                &format!("\n[native.dependencies]\ncowboy = \"{version}\""),
            );
        };
        native("2.0.0");
        assert!(!fixture.current(), "never built");
        record_built(&fixture.app(), &scan(&fixture.app())).unwrap();
        assert!(fixture.current());
        native("2.1.00");
        assert!(!fixture.current());
    }

    #[test]
    fn a_project_without_dependencies_is_current_unless_an_old_one_is_left() {
        let fixture = Fixture::new();
        assert!(is_current(
            &fixture.top.join("base"),
            &scan(&fixture.top.join("base"))
        ));
        fixture.build();
        fixture.manifest("app", "");
        assert!(!fixture.current());
        fs::remove_dir_all(fixture.top.join("app/_build/deps/lib")).unwrap();
        fs::remove_dir_all(fixture.top.join("app/_build/deps/base")).unwrap();
        assert!(fixture.current());
    }
}
