// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6523: a type annotation naming an unknown class warns, end to end.
//! Position coverage lives in the validator's own unit tests
//! (`structural_validators.rs`); these pin the `analyse_full` wiring: the
//! cross-file gate, a class from another file (or a dependency) resolving,
//! and `@expect unresolved_class` suppression.

use super::*;
use crate::compilation::diagnostics_policy::apply_expect_directives;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

/// Analyses `src` with `Elsewhere` supplied as a class from another file of
/// the package (as `beamtalk build` and a dependency load do), then applies
/// `@expect` directives.
fn unknown_types(src: &str, cross_file: bool) -> Vec<Diagnostic> {
    let module = parse_bt(src);
    let options = crate::CompilerOptions::default();
    let classes = if cross_file {
        vec![ClassInfo::test("Elsewhere", Some("Object"))]
    } else {
        vec![]
    };
    let package = crate::semantic_analysis::PackageContext::new().with_classes(classes);
    let mut diags = analyse_full(
        &module,
        AnalysisContext::default()
            .with_options(&options)
            .with_package(&package),
    )
    .result
    .diagnostics;
    apply_expect_directives(&module, &mut diags);
    diags
        .into_iter()
        .filter(|d| d.category == Some(DiagnosticCategory::UnresolvedClass))
        .collect()
}

#[test]
fn typo_in_typed_class_annotation_warns() {
    let d = unknown_types(
        "typed Value subclass: Bar\n  m: x :: NoSuchClass2 -> Integer => x size\n",
        true,
    );
    assert_eq!(d.len(), 1, "{d:?}");
    assert_eq!(d[0].message, "unknown type `NoSuchClass2`");
}

#[test]
fn class_from_another_file_resolves() {
    let d = unknown_types(
        "typed Value subclass: Bar\n  m: x :: Elsewhere -> Elsewhere => x\n",
        true,
    );
    assert!(d.is_empty(), "{d:?}");
}

#[test]
fn check_is_gated_on_cross_file_metadata() {
    // Without cross-file metadata any name could be a class not loaded yet.
    let d = unknown_types(
        "typed Value subclass: Bar\n  m: x :: NoSuchClass2 -> Integer => x size\n",
        false,
    );
    assert!(d.is_empty(), "{d:?}");
}

#[test]
fn expect_unresolved_class_suppresses_the_warning() {
    let d = unknown_types(
        "typed Value subclass: Bar\n  @expect unresolved_class\n  \
         m: x :: NoSuchClass2 -> Integer => x size\n",
        true,
    );
    assert!(d.is_empty(), "{d:?}");
}
