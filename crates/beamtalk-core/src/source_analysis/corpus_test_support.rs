// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared corpus-walking helpers for `.bt` corpus tests.
//!
//! Multiple corpus test suites need "every `.bt` file under `stdlib/src` and
//! `examples/`" — the byte-span round-trip proof
//! ([`super::method_span_corpus_tests`], ADR 0082 Phase 0) and the
//! method-category divider validation
//! ([`super::method_category_corpus_tests`]) both walk the same
//! corpus. This module is the single place that knows where the corpus lives
//! and how to walk it, so the two suites can't drift on what "the corpus"
//! means (see `docs/development/architecture-principles.md` § Duplication &
//! the Shared-Leaf-Module Pattern).
//!
//! [`MethodTarget`]/[`enumerate_methods`] are `pub(crate)` (rather than
//! `pub(super)` like the rest of this module) because `crate::unparse`'s
//! corpus conformance tests also need "every method in `module`,
//! identified by class/selector/side" to drive [`super::method_span`]
//! resolution — the same shared-leaf reasoning, just crossing the
//! `source_analysis`/`unparse` boundary instead of staying within
//! `source_analysis`.

use std::path::{Path, PathBuf};

use crate::ast::Module;
use crate::file_walker::{FileWalker, SKIPPED_SOURCE_DIRS};
use crate::source_analysis::Span;
use crate::source_analysis::method_span::MethodSide;

/// Returns the repository root (`CARGO_MANIFEST_DIR/../..`).
///
/// `pub(crate)` (rather than `pub(super)` like most of this module) because
/// `semantic_analysis::type_checker::sendability`'s BT-3542 conformance test
/// also needs the repo root to locate a corpus fixture, crossing the
/// `source_analysis`/`semantic_analysis` boundary the same way
/// `enumerate_methods` above already does for `unparse` — see this module's
/// doc for why a second copy of this computation is not the fix.
pub(crate) fn repo_root() -> PathBuf {
    beamtalk_workspace::cargo_workspace_root!()
}

/// The corpus directories: every `.bt` file lives under one of these.
pub(super) fn corpus_dirs() -> [PathBuf; 2] {
    let root = repo_root();
    [root.join("stdlib/src"), root.join("examples")]
}

/// Whether the corpus directories are present in this checkout.
///
/// They are absent when the crate is built from a source distribution or a
/// partial checkout that omits the workspace `stdlib/` and `examples/` trees. In
/// that case the corpus tests skip rather than hard-fail (a present-but-
/// unreadable *file*, by contrast, is always a hard failure).
pub(crate) fn corpus_present() -> bool {
    corpus_dirs().iter().any(|dir| dir.is_dir())
}

/// The walker every corpus suite uses: `.bt` files, symlinked `.bt` files
/// included (symlinked directories are not traversed). `strict` makes an
/// unreadable subdirectory or a dangling `.bt` symlink an error instead of
/// skipping it. Dependency checkouts and build output (`_build`, `target`, …;
/// [`SKIPPED_SOURCE_DIRS`]) are never corpus: a fetched dependency under
/// `examples/*/_build/deps` is someone else's code (BT-6587).
pub(crate) fn bt_file_walker(strict: bool) -> FileWalker {
    FileWalker::new()
        .extensions(&["bt"])
        .exclude_dirs(&SKIPPED_SOURCE_DIRS)
        .skip_symlinks(false)
        .strict_errors(strict)
}

/// Gathers the whole corpus: every `.bt` file under `stdlib/src` and `examples`.
pub(crate) fn corpus_files() -> Vec<PathBuf> {
    let walker = bt_file_walker(false);
    corpus_dirs()
        .iter()
        .filter(|dir| dir.is_dir())
        .flat_map(|dir| walker.walk_pathbuf(dir).unwrap_or_default())
        .collect()
}

/// Reads a corpus file, hard-failing (with the path + error) if it is present
/// but cannot be read. Unlike skipping an absent *directory*, an unreadable file
/// that the walk already discovered must never be silently ignored — that would
/// let a corpus proof go false-green.
pub(crate) fn read_corpus_file(path: &Path) -> String {
    std::fs::read_to_string(path)
        .unwrap_or_else(|e| panic!("could not read corpus file {}: {e}", path.display()))
}

/// One method to resolve, identified the way a caller would: by class name,
/// canonical selector string, and side.
#[derive(Debug, Clone)]
pub(crate) struct MethodTarget {
    pub(crate) class: String,
    pub(crate) selector: String,
    pub(crate) side: MethodSide,
    /// AST span of the definition, for structural overlap/ordering checks.
    pub(crate) ast_span: Span,
}

/// Enumerates every resolvable method definition in `module`.
///
/// This mirrors what [`super::method_span::resolve_in_module`] searches:
/// instance and class methods in class bodies, plus standalone
/// `Class >> selector` extension definitions.
pub(crate) fn enumerate_methods(module: &Module) -> Vec<MethodTarget> {
    let mut targets = Vec::new();
    for class_def in &module.classes {
        for m in &class_def.methods {
            targets.push(MethodTarget {
                class: class_def.name.name.to_string(),
                selector: m.selector.name().to_string(),
                side: MethodSide::Instance,
                ast_span: m.span,
            });
        }
        for m in &class_def.class_methods {
            targets.push(MethodTarget {
                class: class_def.name.name.to_string(),
                selector: m.selector.name().to_string(),
                side: MethodSide::Class,
                ast_span: m.span,
            });
        }
    }
    for standalone in &module.method_definitions {
        targets.push(MethodTarget {
            class: standalone.class_name.name.to_string(),
            selector: standalone.method.selector.name().to_string(),
            side: if standalone.is_class_method {
                MethodSide::Class
            } else {
                MethodSide::Instance
            },
            ast_span: standalone.span,
        });
    }
    targets
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn walker_skips_build_dirs_and_dependency_checkouts() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path();
        for rel in [
            "app/src/a.bt",
            "app/_build/deps/dep/src/b.bt",
            "app/target/c.bt",
        ] {
            let path = root.join(rel);
            std::fs::create_dir_all(path.parent().unwrap()).unwrap();
            std::fs::write(&path, "x").unwrap();
        }
        let found = bt_file_walker(true).walk_pathbuf(root).unwrap();
        assert_eq!(found, vec![root.join("app/src/a.bt")]);
    }
}
