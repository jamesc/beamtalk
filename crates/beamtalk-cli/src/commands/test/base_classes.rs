// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared test base classes that live in other test files.
//!
//! **DDD Context:** CLI / Test System
//!
//! `BaseTest` (a `TestCase` subclass) may sit in one file under `test/` and
//! `FooTest` (a `BaseTest` subclass) in another. To discover and compile
//! `FooTest` — also when it is the only file asked for — the run needs to know
//! which test files declare its ancestors. This module finds those files; the
//! pipeline indexes them like fixtures and compiles the ones it does not run.

use super::{canonical_package_root, canonical_path, discover_test_classes, find_test_files};
use beamtalk_core::semantic_analysis::ClassHierarchy;
use camino::{Utf8Path, Utf8PathBuf};
use miette::Result;
use std::collections::{BTreeMap, HashMap};

/// A class declared in a test file that another test class inherits from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct BaseClass {
    pub(super) class_name: String,
    pub(super) file: Utf8PathBuf,
}

/// The classes the test files of one directory declare.
#[derive(Default)]
struct Scope {
    /// Class name → every `(file, superclass)` that declares it.
    classes: HashMap<String, Vec<(Utf8PathBuf, String)>>,
    /// Files with parse errors, whose classes may be missing from `classes`.
    broken: Vec<Utf8PathBuf>,
}

/// Where the base classes of `test_file` may be declared: its package's whole
/// `test/` directory, so a single-file or sub-directory run sees the same bases
/// as a full run. A file outside any package's `test/` sees the requested
/// directory, or its own directory's files when one file was requested.
///
/// Returns the directory and whether to search it recursively.
fn scope_dir(test_file: &Utf8Path, test_path: &Utf8Path) -> (Utf8PathBuf, bool) {
    let file = canonical_path(test_file);
    if let Some(root) = canonical_package_root(&file) {
        let test_dir = root.join("test");
        if file.starts_with(&test_dir) {
            return (test_dir, true);
        }
    }
    if test_path.is_dir() {
        return (canonical_path(test_path), true);
    }
    let parent = file.parent().map(Utf8Path::to_path_buf).unwrap_or_default();
    (parent, false)
}

/// Index the classes declared in `dir`, leaving out fixtures (they are already
/// indexed and compiled).
fn scan(dir: &Utf8Path, recursive: bool, fixtures_dir: &Utf8Path) -> Result<Scope> {
    let fixtures_dir = canonical_path(fixtures_dir);
    let mut scope = Scope::default();
    for file in find_test_files(dir)? {
        let file = canonical_path(&file);
        if file.starts_with(&fixtures_dir)
            || file.starts_with(dir.join("fixtures"))
            || (!recursive && file.parent() != Some(dir))
        {
            continue;
        }
        // An unreadable or broken file is only an error if a base is missing.
        let Ok(source) = std::fs::read_to_string(&file) else {
            scope.broken.push(file);
            continue;
        };
        let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
        let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        if diagnostics
            .iter()
            .any(|d| d.severity == beamtalk_core::source_analysis::Severity::Error)
        {
            scope.broken.push(file.clone());
        }
        for class in &module.classes {
            scope
                .classes
                .entry(class.name.name.to_string())
                .or_default()
                .push((file.clone(), class.superclass_name().to_string()));
        }
    }
    Ok(scope)
}

/// The classes declared in test files that the test classes in `test_files`
/// inherit from, directly or indirectly, on the way to `TestCase`. Sorted by
/// class name.
///
/// `known` is class → superclass for everything the run already compiles
/// against (package sources, dependencies, fixtures); it wins over a test
/// file's declaration.
///
/// Errors when a needed base is declared by two files, or when a chain stops at
/// an unknown class while a test file that might declare it does not parse.
pub(super) fn find_base_classes(
    test_files: &[Utf8PathBuf],
    test_path: &Utf8Path,
    fixtures_dir: &Utf8Path,
    known: &HashMap<String, String>,
) -> Result<Vec<BaseClass>> {
    let mut scopes: HashMap<(Utf8PathBuf, bool), Scope> = HashMap::new();
    let mut bases: BTreeMap<String, Utf8PathBuf> = BTreeMap::new();

    for test_file in test_files {
        let key = scope_dir(test_file, test_path);
        if !scopes.contains_key(&key) {
            let scope = scan(&key.0, key.1, fixtures_dir)?;
            scopes.insert(key.clone(), scope);
        }
        let scope = &scopes[&key];
        let file = canonical_path(test_file);
        let superclasses = scope.classes.values().flat_map(|decls| {
            decls
                .iter()
                .filter(|(declared_in, _)| *declared_in == file)
                .map(|(_, superclass)| superclass.as_str())
        });

        for superclass in superclasses {
            let mut current = superclass;
            let mut chain: Vec<(&str, &Utf8PathBuf)> = Vec::new();
            // Bounded so a cyclic declaration cannot loop forever.
            for _ in 0..=(known.len() + scope.classes.len()) {
                if current == "TestCase" {
                    for (name, declared_in) in chain.drain(..) {
                        if let Some(existing) = bases.insert(name.to_string(), declared_in.clone())
                            && existing != *declared_in
                        {
                            miette::bail!(
                                "Duplicate test base class '{name}': defined in '{existing}' and \
                                 '{declared_in}'. Rename one of them."
                            );
                        }
                    }
                    break;
                }
                if let Some(next) = known.get(current) {
                    current = next;
                } else if let Some(decls) = scope.classes.get(current) {
                    if let [(first, _), (second, _), ..] = decls.as_slice() {
                        miette::bail!(
                            "Duplicate test base class '{current}': defined in '{first}' and \
                             '{second}'. Rename one of them."
                        );
                    }
                    chain.push((current, &decls[0].0));
                    current = &decls[0].1;
                } else {
                    if !ClassHierarchy::is_builtin_class(current)
                        && let Some(broken) = scope.broken.first()
                    {
                        // Report the broken file's diagnostics rather than
                        // silently running without the class it may declare.
                        discover_test_classes(broken)?;
                    }
                    break;
                }
            }
        }
    }

    Ok(bases
        .into_iter()
        .map(|(class_name, file)| BaseClass { class_name, file })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;
    use tempfile::TempDir;

    fn dir_with(files: &[(&str, &str)]) -> (TempDir, Utf8PathBuf, Vec<Utf8PathBuf>) {
        let temp = TempDir::new().unwrap();
        let dir = canonical_path(Utf8Path::from_path(temp.path()).unwrap());
        let paths = files
            .iter()
            .map(|(name, source)| {
                let path = dir.join(name);
                fs::write(&path, source).unwrap();
                path
            })
            .collect();
        (temp, dir, paths)
    }

    fn find(test_files: &[Utf8PathBuf], dir: &Utf8Path) -> Result<Vec<String>> {
        let bases = find_base_classes(test_files, dir, &dir.join("fixtures"), &HashMap::new())?;
        Ok(bases.into_iter().map(|b| b.class_name).collect())
    }

    #[test]
    fn finds_every_ancestor_of_a_single_requested_file() {
        let (_temp, dir, paths) = dir_with(&[
            ("leaf.bt", "Mid subclass: Leaf\n  testIt => 1\n"),
            ("mid.bt", "Base subclass: Mid\n"),
            ("base.bt", "TestCase subclass: Base\n"),
            ("other.bt", "TestCase subclass: Other\n"),
        ]);
        assert_eq!(find(&paths[..1], &paths[0]).unwrap(), ["Base", "Mid"]);
        assert!(find(&paths[3..], &dir).unwrap().is_empty());
    }

    #[test]
    fn ignores_chains_that_do_not_reach_test_case() {
        let (_temp, dir, paths) = dir_with(&[
            ("leaf.bt", "Helper subclass: Leaf\n"),
            ("helper.bt", "Object subclass: Helper\n"),
            ("a.bt", "B subclass: A\n"),
            ("b.bt", "A subclass: B\n"),
        ]);
        assert!(find(&paths, &dir).unwrap().is_empty());
    }

    #[test]
    fn rejects_a_base_declared_twice() {
        let (_temp, dir, paths) = dir_with(&[
            ("leaf.bt", "Base subclass: Leaf\n"),
            ("base_a.bt", "TestCase subclass: Base\n"),
            ("base_b.bt", "TestCase subclass: Base\n"),
        ]);
        let err = find(&paths[..1], &dir).unwrap_err().to_string();
        assert!(err.contains("Duplicate test base class 'Base'"), "{err}");
    }

    #[test]
    fn an_unparsable_file_fails_the_run_only_when_a_base_is_missing() {
        let (_temp, dir, paths) = dir_with(&[
            ("leaf.bt", "Base subclass: Leaf\n"),
            ("ok.bt", "TestCase subclass: Ok\n"),
            (
                "broken.bt",
                "TestCase subclass: Broken\n  testIt => (1 + )\n",
            ),
        ]);
        assert!(find(&paths[1..2], &dir).unwrap().is_empty());
        let err = find(&paths[..1], &dir).unwrap_err().to_string();
        assert!(err.contains("broken.bt"), "{err}");
    }
}
