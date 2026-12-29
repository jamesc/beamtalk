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

use std::collections::{BTreeMap, BTreeSet};
use std::path::{Path, PathBuf};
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
const SCHEMA: u32 = 2;

/// The owner under which the project's own manifest and lockfile are listed;
/// no package can have this name.
const PROJECT: &str = ".";

/// The files of a project that decide its dependencies.
const PROJECT_FILES: [&str; 2] = ["beamtalk.toml", LOCKFILE];
const LOCKFILE: &str = "beamtalk.lock";

/// Upper bound on the files and directories read of a `priv/` (BT-5187): a
/// directory symlink such as `priv/big -> /` must fail fast, not walk a
/// filesystem. A copy fails there; this module stops looking.
pub const MAX_PRIV_ENTRIES: u64 = 100_000;

/// What tells one state of a file from another without reading it. Behind a
/// symbolic link it is the file the link leads to.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
struct FileStamp {
    size: u64,
    secs: u64,
    nanos: u32,
    /// The Unix permission bits; elsewhere 1 for a read-only file. A copy of
    /// `priv/` keeps them.
    #[serde(default, skip_serializing_if = "is_zero")]
    mode: u32,
    /// What a symbolic link says it points to.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    link: Option<String>,
}

#[allow(clippy::trivially_copy_pass_by_ref)] // the signature serde asks for
fn is_zero(mode: &u32) -> bool {
    *mode == 0
}

impl FileStamp {
    /// `None` when there is nothing at `path`, not even a dangling link.
    fn of(path: &Path) -> Option<Self> {
        let link = std::fs::read_link(path).ok().map(|target| text_of(&target));
        let meta = match std::fs::metadata(path) {
            Ok(meta) if meta.is_file() => meta,
            // A directory is listed for its name: its files have their own entries.
            Ok(_) => {
                return Some(Self {
                    link,
                    ..Self::default()
                });
            }
            Err(_) => {
                link.as_ref()?;
                return Some(Self {
                    link,
                    ..Self::default()
                });
            }
        };
        let modified = meta.modified().ok()?.duration_since(UNIX_EPOCH);
        let modified = modified.unwrap_or_default();
        Some(Self {
            size: meta.len(),
            secs: modified.as_secs(),
            nanos: modified.subsec_nanos(),
            mode: mode_of(&meta),
            link,
        })
    }
}

#[cfg(unix)]
fn mode_of(meta: &std::fs::Metadata) -> u32 {
    use std::os::unix::fs::PermissionsExt;
    meta.permissions().mode() & 0o7777
}

#[cfg(not(unix))]
fn mode_of(meta: &std::fs::Metadata) -> u32 {
    u32::from(meta.permissions().readonly())
}

/// `path` as text; one that is not UTF-8 with its odd bytes escaped, so that
/// two such names stay apart.
#[allow(clippy::unnecessary_debug_formatting)] // it escapes, `display()` would not
fn text_of(path: &Path) -> String {
    path.to_str()
        .map_or_else(|| format!("{path:?}"), str::to_string)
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

/// Whether dependency `name` must be compiled again: a source file, the
/// manifest or anything in `priv/`, which is copied when it is compiled, was
/// added, removed or changed since then. `false` when nothing was recorded.
///
/// `native/` does not count. Its modules are compiled on their own, and that
/// step finds their changes itself.
///
/// The modification time alone cannot answer this: a removed file has none, and
/// a file can be replaced by an older one.
#[must_use]
pub fn sources_changed(project_root: &Utf8Path, now: &DependencyInputs, name: &str) -> bool {
    read_record(project_root).is_some_and(|record| {
        without_native(record.packages.get(name)) != without_native(now.packages.get(name))
    })
}

/// The dependencies whose files, `native/` included, are all those that were
/// recorded when they were last compiled (BT-7365). None without a record.
#[must_use]
pub fn with_recorded_files(project_root: &Utf8Path, now: &DependencyInputs) -> BTreeSet<String> {
    let Some(record) = read_record(project_root) else {
        return BTreeSet::new();
    };
    now.dependencies
        .iter()
        .map(|dependency| &dependency.name)
        .filter(|name| {
            record
                .packages
                .get(*name)
                .is_some_and(|files| now.packages.get(*name) == Some(files))
        })
        .cloned()
        .collect()
}

/// The files of a package that its compiled `ebin/` and copied `priv/` come from.
fn without_native(files: Option<&PackageFiles>) -> Option<PackageFiles> {
    let mut files = files?.clone();
    files.retain(|path, _| !in_dir(path, "native"));
    Some(files)
}

/// Say that the dependencies are about to be compiled: from now on
/// [`is_current`] is false, until [`record_built`].
///
/// A dependency that differs in `now` from its last build is dropped from the
/// record: if the command fails, it may have compiled that one or not.
///
/// # Errors
///
/// Returns the I/O error if an existing record cannot be rewritten. The caller
/// must not go on then: a reader would take what it writes for complete.
pub fn mark_incomplete(project_root: &Utf8Path, now: &DependencyInputs) -> std::io::Result<()> {
    let Some(before) = read_record(project_root) else {
        return Ok(());
    };
    let mut record = Record {
        complete: false,
        ..before.clone()
    };
    record.packages.retain(|name, files| {
        name == PROJECT || without_native(Some(files)) == without_native(now.packages.get(name))
    });
    if record == before {
        return Ok(());
    }
    write_record(project_root, &record)
}

/// Record what the dependencies were compiled from, as [`record_built`] does,
/// while the build is not finished: [`is_current`] stays false, but
/// [`sources_changed`] can tell a later change, also when the build fails.
///
/// # Errors
///
/// Returns the I/O error if the record cannot be written.
pub fn record_resolved(project_root: &Utf8Path, before: &DependencyInputs) -> std::io::Result<()> {
    record(project_root, before, false)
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
    record(project_root, before, true)
}

fn record(
    project_root: &Utf8Path,
    before: &DependencyInputs,
    complete: bool,
) -> std::io::Result<()> {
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
        Some(stamp) => project.insert(LOCKFILE.to_string(), stamp.clone()),
        None => project.remove(LOCKFILE),
    };
    let record = Record {
        schema: SCHEMA,
        complete,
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
    let mut files = stamps(root, files.into_iter());
    for dir in ["native", "priv"] {
        files.extend(all_files(root, dir));
    }
    files
}

/// Everything in the directory `name` of the package at `root`, whatever its
/// extension and whether git ignores it, directories too. A symbolic link that
/// stays in the package is followed, as a build that copies `priv/` does, and
/// one that leads back is only listed. One that leaves the package is followed
/// in `native/`, which is compiled through it, and only listed in `priv/`,
/// where the copy refuses it.
fn all_files(root: &Utf8Path, name: &str) -> PackageFiles {
    let mut walk = Walk {
        package: root.as_std_path().canonicalize().ok(),
        files: PackageFiles::new(),
        follow_out: name == "native",
        // One more than a copy reads: the directory itself is listed too.
        entries: MAX_PRIV_ENTRIES + 1,
    };
    walk.visit(&root.as_std_path().join(name), name, &[]);
    walk.files
}

struct Walk {
    /// The canonical root of the package.
    package: Option<PathBuf>,
    files: PackageFiles,
    /// Whether to follow a link that leaves the package.
    follow_out: bool,
    /// How many more entries to read: links to one directory multiply.
    entries: u64,
}

impl Walk {
    /// List `path` as `name`, and what is in it. `above` are the canonical
    /// directories it was reached through.
    fn visit(&mut self, path: &Path, name: &str, above: &[PathBuf]) {
        let Some(stamp) = FileStamp::of(path) else {
            return;
        };
        let Some(entries) = self.entries.checked_sub(1) else {
            return;
        };
        self.entries = entries;
        let is_link = stamp.link.is_some();
        self.files.insert(name.to_string(), stamp);
        if !path.is_dir() {
            return;
        }
        let here = match above.last() {
            Some(parent) if !is_link => path.file_name().map(|file_name| parent.join(file_name)),
            _ => path.canonicalize().ok(),
        };
        let Some(here) = here else { return };
        let follow = self.follow_out
            || self
                .package
                .as_ref()
                .is_some_and(|package| here.starts_with(package));
        if !follow || above.iter().any(|dir| dir.starts_with(&here)) {
            return;
        }
        let above = [above, &[here]].concat();
        for entry in path.read_dir().into_iter().flatten().flatten() {
            let file_name = text_of(Path::new(&entry.file_name()));
            self.visit(&entry.path(), &format!("{name}/{file_name}"), &above);
        }
    }
}

fn stamps(root: &Utf8Path, files: impl Iterator<Item = Utf8PathBuf>) -> PackageFiles {
    files
        .filter_map(|file| {
            let relative = file.strip_prefix(root).unwrap_or(&file).to_string();
            Some((relative, FileStamp::of(file.as_std_path())?))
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
            fixture.write("lib/priv/a.txt", "a");
            fixture.write("lib/assets/in.txt", "in");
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
        let changes: [(&str, Change); 8] = [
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
            ("a priv/ file is edited", |f| {
                f.write("lib/priv/a.txt", "edited");
            }),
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

    /// Whether the compiled `lib` is out of date.
    fn lib_changed(fixture: &Fixture) -> bool {
        sources_changed(&fixture.app(), &scan(&fixture.app()), "lib")
    }

    /// A build copies `priv/`, so whatever changes the copy is a change.
    #[test]
    fn a_change_in_priv_counts_as_changed() {
        type Change = fn(&Fixture);
        let changes: [(&str, Change); 7] = [
            ("nothing", |_| {}),
            ("a file is edited", |f| f.write("lib/priv/a.txt", "edited")),
            ("a file is added", |f| f.write("lib/priv/sub/b.txt", "")),
            ("an empty directory is added", |f| {
                fs::create_dir(f.top.join("lib/priv/empty")).unwrap();
            }),
            ("a file is removed", |f| {
                fs::remove_file(f.top.join("lib/priv/a.txt")).unwrap();
            }),
            ("a file is renamed", |f| {
                fs::rename(f.top.join("lib/priv/a.txt"), f.top.join("lib/priv/b.txt")).unwrap();
            }),
            ("priv/ is gone", |f| {
                fs::remove_dir_all(f.top.join("lib/priv")).unwrap();
            }),
        ];
        for (what, change) in changes {
            let fixture = Fixture::new();
            fixture.build();
            change(&fixture);
            assert_eq!(lib_changed(&fixture), what != "nothing", "{what}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn a_changed_mode_or_link_in_priv_counts_as_changed() {
        use std::os::unix::fs::{PermissionsExt, symlink};
        fn relink(f: &Fixture, link: &str, target: &str) {
            fs::remove_file(f.top.join(link)).unwrap();
            symlink(target, f.top.join(link)).unwrap();
        }
        type Change = fn(&Fixture);
        let changes: [(&str, Change); 6] = [
            ("nothing", |_| {}),
            ("the mode of a file", |f| {
                fs::set_permissions(
                    f.top.join("lib/priv/a.txt"),
                    fs::Permissions::from_mode(0o755),
                )
                .unwrap();
            }),
            ("a file behind a directory link", |f| {
                f.write("lib/assets/in.txt", "edited");
            }),
            ("a file behind a file link", |f| {
                f.write("lib/assets/one.txt", "edited");
            }),
            ("the target of a file link", |f| {
                relink(f, "lib/priv/one", "../assets/two.txt");
            }),
            ("the target of a directory link", |f| {
                relink(f, "lib/priv/dir", "../other");
            }),
        ];
        for (what, change) in changes {
            let fixture = Fixture::new();
            fixture.write("lib/assets/one.txt", "1");
            fixture.write("lib/assets/two.txt", "2");
            fixture.write("lib/other/in.txt", "in");
            for (target, link) in [
                ("../assets/one.txt", "one"),
                ("../assets", "dir"),
                (".", "loop"),
            ] {
                symlink(target, fixture.top.join("lib/priv").join(link)).unwrap();
            }
            fixture.build();
            assert!(!lib_changed(&fixture), "{what}: just built");
            change(&fixture);
            assert_eq!(lib_changed(&fixture), what != "nothing", "{what}");
        }
    }

    /// The compiler reads `native/` through a link out of the package, so an
    /// edit behind one has to count.
    #[cfg(unix)]
    #[test]
    fn an_edit_behind_a_native_link_out_of_the_package_is_noticed() {
        use std::os::unix::fs::symlink;
        for (link, target, edited) in [
            ("lib/native", "../shared", "shared/lib_native.erl"),
            ("lib/native/include", "../../shared", "shared/x.hrl"),
        ] {
            let fixture = Fixture::new();
            fixture.write("shared/lib_native.erl", "-module(lib_native).\n");
            fixture.write("shared/x.hrl", "");
            if link == "lib/native" {
                fs::remove_dir_all(fixture.top.join(link)).unwrap();
            }
            symlink(target, fixture.top.join(link)).unwrap();
            fixture.build();
            assert!(fixture.current(), "{link}: just built");
            fixture.write(edited, "edited");
            assert!(!fixture.current(), "{link}");
        }
    }

    /// The error for a link out of the package comes from the copy. Here it is
    /// only noted, whatever is behind it.
    #[cfg(unix)]
    #[test]
    fn a_link_out_of_the_package_is_not_followed() {
        let fixture = Fixture::new();
        fixture.write("outside/x.txt", "x");
        std::os::unix::fs::symlink("../../outside", fixture.top.join("lib/priv/out")).unwrap();
        let files = &scan(&fixture.app()).packages["lib"];
        assert!(files.contains_key("priv/out"));
        assert!(!files.keys().any(|path| path.contains("x.txt")));
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn a_priv_file_name_that_is_not_utf8_counts() {
        use std::os::unix::ffi::OsStrExt;
        let fixture = Fixture::new();
        let file = fixture
            .top
            .as_std_path()
            .join("lib/priv")
            .join(std::ffi::OsStr::from_bytes(b"\xe9.txt"));
        fs::write(&file, "1").unwrap();
        fixture.build();
        assert!(!lib_changed(&fixture));
        fs::write(&file, "two").unwrap();
        assert!(lib_changed(&fixture));
    }

    /// A build can compile the dependencies and then fail. What they were
    /// compiled from is known all the same, but they are not complete.
    #[test]
    fn resolved_dependencies_are_compared_though_no_build_has_finished() {
        let fixture = Fixture::new();
        let before = scan(&fixture.app());
        record_resolved(&fixture.app(), &before).unwrap();
        assert!(!fixture.current());
        assert!(!lib_changed(&fixture));
        fixture.write("lib/priv/a.txt", "edited");
        assert!(lib_changed(&fixture));
    }

    /// A command that compiled a changed dependency and failed elsewhere may
    /// have left the new one, so putting the old files back is a change too.
    #[test]
    fn a_change_that_is_undone_after_a_failed_build_counts_as_changed() {
        let fixture = Fixture::new();
        fixture.build();
        let priv_dir = fixture.top.join("lib/priv");
        let aside = fixture.top.join("aside");
        fs::rename(&priv_dir, &aside).unwrap();
        mark_incomplete(&fixture.app(), &scan(&fixture.app())).unwrap();
        fs::rename(&aside, &priv_dir).unwrap();
        assert!(lib_changed(&fixture));
        assert!(!sources_changed(
            &fixture.app(),
            &scan(&fixture.app()),
            "base"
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
        mark_incomplete(&fixture.app(), &scan(&fixture.app())).unwrap();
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
