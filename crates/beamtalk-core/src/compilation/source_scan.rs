// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What one source file gives to the files that are compiled with it (BT-7240).
//!
//! **DDD Context:** Compilation
//!
//! A file is checked against the classes of the other files, so every caller that compiles or
//! checks several files reads them all first: `beamtalk build` and `beamtalk lint` for a package
//! and its dependencies, and the compiler port for the changed files of a project load.
//! [`scan_source`] is that one reading. A caller then flattens the `uses:` lines
//! ([`TraitUserCollector`](crate::semantic_analysis::trait_expansion::TraitUserCollector)), once
//! it has the protocols of every file.

use super::{fold_same_file_extensions, reject_cross_file_extensions};
use crate::ast::Module;
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::source_analysis::{Diagnostic, Severity, lex_with_eof, parse};

/// A parsed file, and its classes as other files see them.
#[derive(Debug, Clone)]
pub struct ScannedSource {
    /// The file, with its same-file extensions folded into its classes.
    pub module: Module,
    /// What the parser reported, then what the extensions gave.
    pub diagnostics: Vec<Diagnostic>,
    /// Whether the parser reported an error, and so may have dropped a declaration.
    pub has_parse_errors: bool,
    /// The classes, without what they get from the protocols they use.
    pub class_infos: Vec<ClassInfo>,
}

/// Reads `source`, a file of `package`.
#[must_use]
pub fn scan_source(source: &str, package: Option<&str>) -> ScannedSource {
    let (mut module, mut diagnostics) = parse(lex_with_eof(source));
    // Decided from the parse diagnostics only: a fold error is a real diagnostic about complete
    // source, not an under-recovered parse.
    let has_parse_errors = diagnostics.iter().any(|d| d.severity == Severity::Error);
    // A file is one compilation unit for its class (BT-4721): its `>>` methods are methods of the
    // class for every other file too.
    diagnostics.extend(fold_same_file_extensions(&mut module));
    // ADR 0152: a `>>` whose target this file does not define is an error.
    diagnostics.extend(reject_cross_file_extensions(&module));

    let mut class_infos = ClassHierarchy::extract_class_infos(&module);
    // Error recovery can drop method definitions, so a receiver of such a class is `Open`: no
    // hints against a surface that was never fully seen.
    if has_parse_errors {
        for info in &mut class_infos {
            info.surface_incomplete = true;
        }
    }
    // Stamped while the file's classes are still isolated: a file's own analysis only stamps the
    // classes of its own AST, and E0401/E0402 would not see a sibling's class as one of the package.
    if let Some(package) = package {
        ClassHierarchy::stamp_package_on_infos(&mut class_infos, package);
    }
    ScannedSource {
        module,
        diagnostics,
        has_parse_errors,
        class_infos,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_class_has_its_same_file_extensions_and_its_package() {
        let scanned = scan_source(
            "Object subclass: Walk\n  go => 1\n\nWalk >> stop => 2\n",
            Some("app"),
        );
        assert!(scanned.diagnostics.is_empty(), "{:?}", scanned.diagnostics);
        let [walk] = scanned.class_infos.as_slice() else {
            panic!("one class, got {:?}", scanned.class_infos);
        };
        assert_eq!(walk.package.as_deref(), Some("app"));
        assert!(!walk.surface_incomplete);
        let selectors: Vec<&str> = walk.methods.iter().map(|m| m.selector.as_str()).collect();
        assert_eq!(selectors, ["go", "stop"]);
    }

    #[test]
    fn a_class_of_a_file_with_parse_errors_is_incomplete() {
        let scanned = scan_source("Object subclass: Walk\n  go => (1 +\n", None);
        assert!(scanned.has_parse_errors);
        assert!(scanned.class_infos.iter().all(|c| c.surface_incomplete));
    }

    #[test]
    fn an_extension_of_another_files_class_is_an_error_but_not_of_the_parse() {
        let scanned = scan_source("Object subclass: Walk\n  go => 1\n\nRun >> go => 2\n", None);
        assert!(!scanned.has_parse_errors);
        assert_eq!(scanned.diagnostics.len(), 1);
    }
}
