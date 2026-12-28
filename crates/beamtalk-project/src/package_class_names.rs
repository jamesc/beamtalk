// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Package class-name clashes for the editor and REPL surfaces (BT-5800,
//! ADR 0070 §3).
//!
//! `beamtalk build` rejects a package graph in which two packages define one
//! class name, a project class is named like a dependency's, or a dependency
//! uses a stdlib-reserved name. The runtime class registry is keyed by bare
//! name, so each is a silent replacement at runtime. This module gives the
//! LSP and the REPL's `load_project` the same verdict, with the same text, by
//! running the one core check
//! ([`beamtalk_core::semantic_analysis::check_package_class_names`]) over the
//! project's resolved dependency graph read from disk.
//!
//! Files are shown the way `build` shows them: a project file relative to the
//! project root, a dependency's as `<package>/<path in the package>`.
//!
//! The scan needs what every project and dependency source declares
//! ([`crate::file_declarations`]), so the verdict is
//! memoized per root on the files' stamps; a
//! `project_batch` token (REPL `load_project`) lets later requests of the same
//! batch skip even the re-stat, as the compiler port's project scope does.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::PathBuf;
use std::sync::{Arc, Mutex};

use beamtalk_core::file_walker::collect_project_source_files;
use beamtalk_core::semantic_analysis::{
    DeclaredClass, DependencyRegistry, check_dependency_collisions,
    check_project_dependency_collisions, check_stdlib_reservation,
};
use beamtalk_core::source_analysis::Diagnostic;
use camino::{Utf8Path, Utf8PathBuf};

use crate::dependencies::parse_manifest_dependencies;
use crate::dependency_graph::discover_dependency_graph;
use crate::file_declarations::{self, Stamp, stamp};

/// The class-name diagnostics of one project.
#[derive(Debug, Clone, Default)]
pub struct PackageClassDiagnostics {
    /// Errors about the dependency graph as a whole — stdlib reservation and
    /// two dependencies defining one class name. They belong to no project
    /// file, so a surface reports them on every file of the project.
    pub graph_level: Vec<Diagnostic>,
    /// Errors about a project class sharing a name with a dependency's, keyed
    /// by each project file (relative to the project root, `/`-separated)
    /// that declares the class: `(class name, error)`.
    pub by_file: BTreeMap<String, Vec<(String, Diagnostic)>>,
}

impl PackageClassDiagnostics {
    /// Whether the project has no class-name error.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.graph_level.is_empty() && self.by_file.is_empty()
    }

    /// The errors a surface reports for the project file at `relative_path`
    /// (relative to the project root, `/`-separated): the graph-level ones,
    /// then those about a class this file declares, with the class's name.
    pub fn for_file<'a>(
        &'a self,
        relative_path: &str,
    ) -> impl Iterator<Item = (Option<&'a str>, &'a Diagnostic)> {
        self.graph_level.iter().map(|d| (None, d)).chain(
            self.by_file
                .get(relative_path)
                .into_iter()
                .flatten()
                .map(|(class, d)| (Some(class.as_str()), d)),
        )
    }
}

/// Computes the class-name diagnostics of the package rooted at `root`, from
/// its manifest, its sources and its dependency graph on disk. Empty for a
/// root with no `[package] name`.
///
/// Memoized; `batch` is the REPL `load_project` token (see the module doc).
#[must_use]
pub fn package_class_diagnostics(
    root: &Utf8Path,
    batch: Option<&str>,
) -> Arc<PackageClassDiagnostics> {
    let key = root.as_std_path().to_path_buf();
    if let Some(entry) = cache_lock().get(&key)
        && (batch.is_some_and(|batch| entry.verified_batch.as_deref() == Some(batch))
            // The keystroke path (no batch): a verdict re-verified a moment
            // ago stands, so typing does not re-walk the project each time.
            || (batch.is_none() && entry.verified_at.elapsed() < REVERIFY_AFTER))
    {
        return Arc::clone(&entry.diagnostics);
    }
    let scan = ProjectScan::read(root);
    let fingerprint = scan.fingerprint();
    {
        let mut cache = cache_lock();
        if let Some(entry) = cache.get_mut(&key)
            && entry.fingerprint == fingerprint
        {
            entry.verified_batch = batch.map(str::to_string);
            entry.verified_at = std::time::Instant::now();
            return Arc::clone(&entry.diagnostics);
        }
    }
    let diagnostics = Arc::new(scan.check());
    let mut cache = cache_lock();
    if !cache.contains_key(&key) && cache.len() >= MAX_CACHED_PROJECTS {
        cache.clear();
    }
    cache.insert(
        key,
        CacheEntry {
            fingerprint,
            diagnostics: Arc::clone(&diagnostics),
            verified_batch: batch.map(str::to_string),
            verified_at: std::time::Instant::now(),
        },
    );
    diagnostics
}

/// The class-name errors to report for `file`, a source file of the package
/// rooted at `root` whose parsed contents are `module`: the graph-level ones,
/// and those about a class `file` declares, placed on that class's name.
///
/// The one place the REPL's `load_project` and the LSP turn
/// [`package_class_diagnostics`] into a file's diagnostics, so both report the
/// same errors with the same text as `beamtalk build`.
#[must_use]
pub fn diagnostics_for_file(
    root: &Utf8Path,
    file: &Utf8Path,
    module: &beamtalk_core::ast::Module,
    batch: Option<&str>,
) -> Vec<Diagnostic> {
    let Some(relative) = relative_to_root(root, file) else {
        return Vec::new();
    };
    let all = package_class_diagnostics(root, batch);
    all.for_file(&relative)
        .filter_map(|(class, diagnostic)| {
            let mut diagnostic = diagnostic.clone();
            if let Some(class) = class {
                // The verdict reads the saved files. A buffer that no longer
                // declares the class (renamed, unsaved) drops its error
                // rather than leaving it at offset 0; a newly typed clashing
                // class is reported once saved.
                let declaration = module.classes.iter().find(|c| c.name.name == class)?;
                diagnostic.span = declaration.name.span;
            }
            Some(diagnostic)
        })
        .collect()
}

/// `file` relative to `root`, `/`-separated; both are canonicalized when they
/// do not already share a prefix (a symlinked checkout, a relative spelling).
fn relative_to_root(root: &Utf8Path, file: &Utf8Path) -> Option<String> {
    let relative = if let Ok(relative) = file.strip_prefix(root) {
        relative.to_path_buf()
    } else {
        let root = Utf8PathBuf::from_path_buf(std::fs::canonicalize(root).ok()?).ok()?;
        let file = Utf8PathBuf::from_path_buf(std::fs::canonicalize(file).ok()?).ok()?;
        file.strip_prefix(&root).ok()?.to_path_buf()
    };
    Some(relative.as_str().replace('\\', "/"))
}

/// Upper bound on memoized projects; overflow evicts everything (the cost is a
/// rescan).
const MAX_CACHED_PROJECTS: usize = 64;

type Fingerprint = Vec<(PathBuf, Option<Stamp>)>;

struct CacheEntry {
    fingerprint: Fingerprint,
    diagnostics: Arc<PackageClassDiagnostics>,
    verified_batch: Option<String>,
    verified_at: std::time::Instant,
}

/// How long a verified verdict answers requests that carry no batch token.
const REVERIFY_AFTER: std::time::Duration = std::time::Duration::from_secs(2);

fn cache_lock() -> std::sync::MutexGuard<'static, HashMap<PathBuf, CacheEntry>> {
    static CACHE: std::sync::LazyLock<Mutex<HashMap<PathBuf, CacheEntry>>> =
        std::sync::LazyLock::new(|| Mutex::new(HashMap::new()));
    CACHE
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

/// One package of the graph and the files it compiles.
struct PackageSources {
    name: String,
    root: Utf8PathBuf,
    files: Vec<Utf8PathBuf>,
    is_direct: bool,
    via_chain: Vec<String>,
}

/// The project's package and its resolved dependencies, with their sources.
struct ProjectScan {
    root: Utf8PathBuf,
    package: Option<String>,
    manifests: Vec<PathBuf>,
    /// The project's `src/` files (what `beamtalk build` checks).
    src_files: Vec<Utf8PathBuf>,
    /// The project's `test/` files (what `beamtalk test` checks).
    test_files: Vec<Utf8PathBuf>,
    dependencies: Vec<PackageSources>,
}

impl ProjectScan {
    fn read(root: &Utf8Path) -> Self {
        let manifest_path = root.join("beamtalk.toml");
        let manifest = std::fs::read_to_string(&manifest_path).unwrap_or_default();
        let package = crate::package::read_package_name(root.as_std_path());
        let direct = parse_manifest_dependencies(&manifest, &manifest_path).unwrap_or_default();
        let direct_names: HashSet<String> = direct.keys().cloned().collect();
        let graph = discover_dependency_graph(root, direct);

        // First chain wins, as in the build's graph walk: a direct dependency
        // has an empty chain; another is reached through the dependencies,
        // outermost first, that lead to it.
        let edges: HashMap<&str, &[String]> = graph
            .found
            .iter()
            .map(|dep| (dep.name.as_str(), dep.dependencies.as_slice()))
            .collect();
        let mut chains: HashMap<String, Vec<String>> = HashMap::new();
        let mut queue: std::collections::VecDeque<String> = {
            let mut direct_sorted: Vec<String> = direct_names.iter().cloned().collect();
            direct_sorted.sort();
            direct_sorted.into()
        };
        for name in &queue {
            chains.insert(name.clone(), Vec::new());
        }
        while let Some(name) = queue.pop_front() {
            let chain = chains.get(&name).cloned().unwrap_or_default();
            for child in edges.get(name.as_str()).copied().unwrap_or_default() {
                if !chains.contains_key(child) {
                    let mut child_chain = chain.clone();
                    child_chain.push(name.clone());
                    chains.insert(child.clone(), child_chain);
                    queue.push_back(child.clone());
                }
            }
        }

        let dependencies = graph
            .found
            .iter()
            // A checkout the manifests no longer reach is not in the graph.
            .filter(|dep| chains.contains_key(&dep.name))
            .map(|dep| PackageSources {
                name: dep.name.clone(),
                root: dep.root.clone(),
                files: collect_project_source_files(&dep.root).unwrap_or_default(),
                is_direct: direct_names.contains(&dep.name),
                via_chain: chains.get(&dep.name).cloned().unwrap_or_default(),
            })
            .collect();

        // `build` checks `src/` and `beamtalk test` checks `test/`, each as its
        // own set, so each is reported here with the text its command prints.
        let test_dir = root.join("test");
        let mut src_files: Vec<Utf8PathBuf> = collect_project_source_files(root)
            .unwrap_or_default()
            .into_iter()
            .filter(|file| !file.starts_with(&test_dir))
            .collect();
        src_files.sort();
        let mut test_files = Vec::new();
        if test_dir.is_dir()
            && let Ok(files) =
                beamtalk_core::file_walker::FileWalker::source_files().walk(&test_dir)
        {
            test_files = files;
        }
        test_files.sort();

        let mut manifests = vec![manifest_path.into_std_path_buf()];
        manifests.extend(
            graph
                .found
                .iter()
                .map(|dep| dep.root.join("beamtalk.toml").into_std_path_buf()),
        );
        Self {
            root: root.to_path_buf(),
            package,
            manifests,
            src_files,
            test_files,
            dependencies,
        }
    }

    fn fingerprint(&self) -> Fingerprint {
        let mut paths: Vec<PathBuf> = self.manifests.clone();
        paths.extend(
            self.src_files
                .iter()
                .chain(&self.test_files)
                .map(|f| f.as_std_path().to_path_buf()),
        );
        for dep in &self.dependencies {
            paths.extend(dep.files.iter().map(|f| f.as_std_path().to_path_buf()));
        }
        paths.sort();
        paths.dedup();
        paths
            .into_iter()
            .map(|path| {
                let stamp = stamp(&path);
                (path, stamp)
            })
            .collect()
    }

    fn check(&self) -> PackageClassDiagnostics {
        if self.package.is_none() {
            return PackageClassDiagnostics::default();
        }
        let mut registry = DependencyRegistry::new();
        for dep in &self.dependencies {
            for file in &dep.files {
                let shown = shown_in_dependency(dep, file);
                for class in declared_class_names(file) {
                    registry.register_with_transitivity(
                        &class,
                        &dep.name,
                        &shown,
                        dep.is_direct,
                        dep.via_chain.clone(),
                    );
                }
            }
        }
        if registry.is_empty() {
            return PackageClassDiagnostics::default();
        }
        // The registry's module name *is* the file to show.
        let export_file = |export: &beamtalk_core::semantic_analysis::ClassExport, _: &str| {
            Some(export.module_name.clone())
        };

        let mut graph_level = Vec::new();
        check_stdlib_reservation(&registry, &mut graph_level);
        check_dependency_collisions(&registry, &export_file, &mut graph_level);

        let mut by_file: BTreeMap<String, Vec<(String, Diagnostic)>> = BTreeMap::new();
        for group in [&self.src_files, &self.test_files] {
            let mut declaring: BTreeMap<String, Vec<String>> = BTreeMap::new();
            for file in group {
                let shown = file.strip_prefix(&self.root).unwrap_or(file).to_string();
                let shown = shown.replace('\\', "/");
                for class in declared_class_names(file) {
                    if registry.lookup(&class).is_some() {
                        let files = declaring.entry(class).or_default();
                        if !files.contains(&shown) {
                            files.push(shown.clone());
                        }
                    }
                }
            }
            for (class, files) in declaring {
                let mut diagnostics = Vec::new();
                let own: [DeclaredClass; 1] = [(class.clone(), files.clone())];
                check_project_dependency_collisions(
                    &own,
                    &registry,
                    &export_file,
                    &mut diagnostics,
                );
                for file in &files {
                    for diagnostic in &diagnostics {
                        by_file
                            .entry(file.clone())
                            .or_default()
                            .push((class.clone(), diagnostic.clone()));
                    }
                }
            }
        }
        PackageClassDiagnostics {
            graph_level,
            by_file,
        }
    }
}

/// `<package>/<path relative to the dependency's root>`, `/`-separated.
fn shown_in_dependency(dep: &PackageSources, file: &Utf8Path) -> String {
    let relative = file.strip_prefix(&dep.root).unwrap_or(file);
    format!("{}/{}", dep.name, relative).replace('\\', "/")
}

/// The class names `file` declares; empty when it cannot be read.
fn declared_class_names(file: &Utf8Path) -> Vec<String> {
    file_declarations::of_file(file).map_or_else(Vec::new, |found| found.classes.clone())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write(path: &Utf8Path, body: &str) {
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, body).unwrap();
    }

    /// A path package `name` under `root` depending on `deps`, with `files`
    /// under `src/` (and `test_files` under `test/`).
    fn package(
        root: &Utf8Path,
        name: &str,
        deps: &[&str],
        files: &[(&str, &str)],
        test_files: &[(&str, &str)],
    ) -> Utf8PathBuf {
        let dir = root.join(name);
        let mut manifest = format!("[package]\nname = \"{name}\"\nversion = \"0.1.0\"\n");
        if !deps.is_empty() {
            manifest.push_str("\n[dependencies]\n");
            manifest.extend(
                deps.iter()
                    .map(|dep| format!("{dep} = {{ path = \"../{dep}\" }}\n")),
            );
        }
        write(&dir.join("beamtalk.toml"), &manifest);
        for (file, body) in files {
            write(&dir.join("src").join(file), body);
        }
        for (file, body) in test_files {
            write(&dir.join("test").join(file), body);
        }
        dir
    }

    fn temp_root() -> (tempfile::TempDir, Utf8PathBuf) {
        let temp = tempfile::TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().canonicalize().unwrap()).unwrap();
        (temp, root)
    }

    const PARSER: &str = "Object subclass: Parser\n  class who => 1\n";

    fn graph_messages(diagnostics: &PackageClassDiagnostics) -> Vec<String> {
        diagnostics
            .graph_level
            .iter()
            .map(|d| d.message.to_string())
            .collect()
    }

    #[test]
    fn two_dependencies_defining_one_class_are_a_graph_level_error() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        package(&root, "utils", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json", "utils"],
            &[("main.bt", "Object subclass: Main\n")],
            &[],
        );

        let diagnostics = package_class_diagnostics(&app, None);
        assert_eq!(
            graph_messages(&diagnostics),
            [
                "Class 'Parser' is defined by more than one package in the dependency graph: \
              'json' (json@Parser, declared in json/src/parser.bt); \
              'utils' (utils@Parser, declared in utils/src/parser.bt)"
            ]
        );
        assert!(diagnostics.by_file.is_empty());
    }

    #[test]
    fn a_dependency_clashing_with_its_own_dependency_names_the_via_chain() {
        let (_temp, root) = temp_root();
        package(&root, "utils", &[], &[("parser.bt", PARSER)], &[]);
        package(&root, "json", &["utils"], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json"],
            &[("main.bt", "Object subclass: Main\n")],
            &[],
        );

        let messages = graph_messages(&package_class_diagnostics(&app, None));
        assert_eq!(messages.len(), 1, "{messages:?}");
        assert!(
            messages[0]
                .contains("'utils' (utils@Parser, via 'json', declared in utils/src/parser.bt)"),
            "{}",
            messages[0]
        );
    }

    #[test]
    fn project_class_named_like_a_dependency_class_is_reported_on_each_declaring_file() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json"],
            &[("a.bt", PARSER), ("b.bt", PARSER)],
            &[],
        );

        let diagnostics = package_class_diagnostics(&app, None);
        assert!(diagnostics.graph_level.is_empty());
        for file in ["src/a.bt", "src/b.bt"] {
            let reported: Vec<&str> = diagnostics.by_file[file]
                .iter()
                .map(|(_, d)| d.message.as_str())
                .collect();
            assert_eq!(
                reported,
                [
                    "Class 'Parser' in src/a.bt and src/b.bt is also defined by dependency 'json' \
                  (json@Parser, declared in json/src/parser.bt)"
                ],
                "{file}"
            );
        }
    }

    /// The unsaved text of an editor decides where an error is shown, not what the file declares.
    #[test]
    fn an_unsaved_buffer_does_not_change_what_the_file_declares() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(&root, "app", &["json"], &[("a.bt", PARSER)], &[]);
        let file = app.join("src/a.bt");
        let shown = |text: &str| {
            let tokens = beamtalk_core::source_analysis::lex_with_eof(text);
            let (module, _) = beamtalk_core::source_analysis::parse(tokens);
            diagnostics_for_file(&app, &file, &module, None).len()
        };
        assert_eq!(shown("Object subclass: Renamed\n"), 0);
        let on_disk = file_declarations::of_file(&file).expect("readable");
        assert_eq!(on_disk.classes, ["Parser"]);
        assert_eq!(shown(PARSER), 1);
    }

    /// BT-5800 point 2: a `test/` class counts too.
    #[test]
    fn a_test_class_named_like_a_dependency_class_is_reported() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json"],
            &[("main.bt", "Object subclass: Main\n")],
            &[("parser_test.bt", PARSER)],
        );
        let diagnostics = package_class_diagnostics(&app, None);
        assert_eq!(
            diagnostics.by_file.keys().collect::<Vec<_>>(),
            ["test/parser_test.bt"]
        );
    }

    /// BT-5800 point 3: reservation and clash errors are collected together.
    #[test]
    fn reservation_and_clash_errors_are_collected_together() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        package(
            &root,
            "math_ext",
            &[],
            &[("integer.bt", "Object subclass: Integer\n  class who => 1\n")],
            &[],
        );
        let app = package(
            &root,
            "app",
            &["json", "math_ext"],
            &[("parser.bt", PARSER)],
            &[],
        );
        let diagnostics = package_class_diagnostics(&app, None);
        assert!(
            graph_messages(&diagnostics)
                .iter()
                .any(|m| m.contains("exports class `Integer` which conflicts with a stdlib")),
            "{:?}",
            diagnostics.graph_level
        );
        assert_eq!(diagnostics.by_file["src/parser.bt"].len(), 1);
    }

    /// Only the root package's own `test/` counts: a dependency's `test/`
    /// classes are never loaded with it (the registry's buccaneer/catalina
    /// fixtures share names).
    #[test]
    fn a_dependencys_test_classes_never_count() {
        let (_temp, root) = temp_root();
        package(
            &root,
            "catalina",
            &[],
            &[("main.bt", "Object subclass: Catalina\n")],
            &[("fixture.bt", PARSER)],
        );
        let app = package(
            &root,
            "buccaneer",
            &["catalina"],
            &[("main.bt", "Object subclass: Buccaneer\n")],
            &[("fixture.bt", PARSER)],
        );
        assert!(package_class_diagnostics(&app, None).is_empty());
    }

    /// `build` checks `src/` and `beamtalk test` checks `test/`, each as its own
    /// set, so a class declared in both gets one error per set.
    #[test]
    fn src_and_test_declarations_are_reported_as_separate_sets() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json"],
            &[("a.bt", PARSER)],
            &[("b.bt", PARSER)],
        );
        let diagnostics = package_class_diagnostics(&app, None);
        let text = |file: &str| diagnostics.by_file[file][0].1.message.to_string();
        assert!(text("src/a.bt").starts_with("Class 'Parser' in src/a.bt is also defined"));
        assert!(text("test/b.bt").starts_with("Class 'Parser' in test/b.bt is also defined"));
    }

    /// An unsaved buffer that no longer declares the class drops its error
    /// instead of leaving it at offset 0.
    #[test]
    fn a_buffer_that_no_longer_declares_the_class_drops_its_error() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(&root, "app", &["json"], &[("parser.bt", PARSER)], &[]);
        let (renamed, _) = beamtalk_core::source_analysis::parse(
            beamtalk_core::source_analysis::lex_with_eof("Object subclass: Renamed\n"),
        );
        assert!(diagnostics_for_file(&app, &app.join("src/parser.bt"), &renamed, None).is_empty());
    }

    #[test]
    fn a_project_without_clashes_has_no_diagnostics() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(
            &root,
            "app",
            &["json"],
            &[("main.bt", "Object subclass: Main\n")],
            &[],
        );
        assert!(package_class_diagnostics(&app, None).is_empty());
    }

    #[test]
    fn diagnostics_for_file_places_a_clash_on_the_class_name() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(&root, "app", &["json"], &[("parser.bt", PARSER)], &[]);
        let source = std::fs::read_to_string(app.join("src/parser.bt")).unwrap();
        let (module, _) = beamtalk_core::source_analysis::parse(
            beamtalk_core::source_analysis::lex_with_eof(&source),
        );
        let diagnostics = diagnostics_for_file(&app, &app.join("src/parser.bt"), &module, None);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].span, module.classes[0].name.span);

        // A file that declares no clashing class gets nothing.
        write(&app.join("src/other.bt"), "Object subclass: Other\n");
        let (other, _) = beamtalk_core::source_analysis::parse(
            beamtalk_core::source_analysis::lex_with_eof("Object subclass: Other\n"),
        );
        assert!(diagnostics_for_file(&app, &app.join("src/other.bt"), &other, None).is_empty());
    }

    #[test]
    fn a_batch_token_reuses_the_verdict_without_rescanning() {
        let (_temp, root) = temp_root();
        package(&root, "json", &[], &[("parser.bt", PARSER)], &[]);
        let app = package(&root, "app", &["json"], &[("parser.bt", PARSER)], &[]);
        let first = package_class_diagnostics(&app, Some("batch-1"));
        // Fixing the clash on disk does not change the batch's verdict...
        write(&app.join("src/parser.bt"), "Object subclass: Mine\n");
        let same_batch = package_class_diagnostics(&app, Some("batch-1"));
        assert!(Arc::ptr_eq(&first, &same_batch));
        // ...but the next batch re-verifies and sees the fix.
        let next_batch = package_class_diagnostics(&app, Some("batch-2"));
        assert!(next_batch.is_empty());
    }
}
