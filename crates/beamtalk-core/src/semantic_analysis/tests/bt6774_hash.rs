// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6774: defining `hash` is a compile error, however the method gets into a
//! class.

use super::*;
use crate::semantic_analysis::PackageContext;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, Severity};

fn parsed(src: &str) -> Module {
    let (module, diagnostics) =
        crate::source_analysis::parse(crate::source_analysis::lex_with_eof(src));
    assert!(diagnostics.is_empty(), "{src}: {diagnostics:?}");
    module
}

/// The errors of `src`, built beside `other_file`, a file of the same package.
fn errors(src: &str, other_file: &str) -> Vec<Diagnostic> {
    let others = ClassHierarchy::extract_class_infos(&parsed(other_file));
    let package = PackageContext::new().with_classes(others);
    analyse_full(
        &parsed(src),
        AnalysisContext::default().with_package(&package),
    )
    .diagnostics
    .iter()
    .filter(|d| d.severity == Severity::Error)
    .cloned()
    .collect()
}

#[track_caller]
fn assert_refused(src: &str) {
    assert_refused_beside(src, "");
}

#[track_caller]
fn assert_refused_beside(src: &str, other_file: &str) {
    let errors = errors(src, other_file);
    let [error] = errors.as_slice() else {
        panic!("{src}: one error expected: {errors:?}");
    };
    assert!(
        error.message.starts_with("`hash` cannot be defined"),
        "{}",
        error.message
    );
    let hint = error.hint.as_deref().unwrap_or_default();
    assert!(hint.contains("cacheKey"), "{hint}");
}

#[test]
fn a_hash_in_a_class_body_is_refused() {
    for class in [
        "Object subclass: Tag",
        "Value subclass: Tag",
        "Actor subclass: Tag",
    ] {
        assert_refused(&format!("{class}\n  hash -> Integer => 1\n"));
        assert_refused(&format!("{class}\n  class hash -> Integer => 1\n"));
    }
    assert_refused("ProtoObject subclass: Tag\n  hash => 1\n");
}

#[test]
fn a_hash_in_a_subclass_of_a_class_from_another_file_is_refused_once() {
    assert_refused_beside(
        "Base subclass: Sub\n  hash => 1\n",
        "Object subclass: Base\n",
    );
}

#[test]
fn a_standalone_method_or_extension_is_refused() {
    assert_refused("Object subclass: Tag\n\nTag >> hash => 1\n");
    assert_refused("Object subclass: Tag\n\nTag class >> hash => 1\n");
    // An extension of a class this file does not declare.
    assert_refused("Integer >> hash => 1\n");
    assert_refused_beside("Tag >> hash => 1\n", "Object subclass: Tag\n");
}

const HASHED: &str = "Protocol define: Hashed\n  hash -> Integer => 1\n";

#[test]
fn a_protocol_that_provides_hash_is_refused() {
    assert_refused(HASHED);
    let message = &errors(HASHED, "")[0].message;
    assert!(message.contains("`Hashed >> hash`"), "{message}");
}

#[test]
fn a_protocol_that_only_requires_hash_is_valid() {
    // `Object` provides it.
    let protocol = "Protocol define: Keyed\n  hash -> Integer\n";
    assert!(
        errors(protocol, "").is_empty(),
        "{:?}",
        errors(protocol, "")
    );
    let defs = parsed(protocol).protocols;
    let package = PackageContext::new().with_protocol_defs(defs);
    let result = analyse_full(
        &parsed("Object subclass: Tag\n  uses: Keyed\n"),
        AnalysisContext::default().with_package(&package),
    );
    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.severity == Severity::Error),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn a_class_that_takes_hash_from_another_file_s_protocol_is_refused_at_uses() {
    let defs = parsed(HASHED).protocols;
    let package = PackageContext::new().with_protocol_defs(defs);
    for uses in ["uses: Hashed", "uses: Hashed overriding: #(#hash)"] {
        let src = format!("Object subclass: Tag\n  {uses}\n");
        let found: Vec<Diagnostic> = analyse_full(
            &parsed(&src),
            AnalysisContext::default().with_package(&package),
        )
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .cloned()
        .collect();
        let [error] = found.as_slice() else {
            panic!("{src}: one error expected: {found:?}");
        };
        assert!(
            error.message.starts_with("`hash` cannot be defined"),
            "{}",
            error.message
        );
        assert!(
            error.message.contains("`Hashed >> hash`"),
            "{}",
            error.message
        );
        assert_eq!(
            error.span.start() as usize,
            src.find("uses:").unwrap(),
            "{error:?}"
        );
    }
    // A class that leaves it out takes no `hash`.
    let src = "Object subclass: Tag\n  uses: Hashed excluding: #(#hash)\n";
    let result = analyse_full(
        &parsed(src),
        AnalysisContext::default().with_package(&package),
    );
    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.severity == Severity::Error),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn a_protocol_that_provides_only_equals_is_not_told_to_add_hash() {
    let result = analyse_full(
        &parsed("Protocol define: Same\n  equals: other -> Boolean => true\n"),
        AnalysisContext::default(),
    );
    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("hash")),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn another_selector_is_allowed() {
    let src = "Object subclass: Tag\n  cacheKey => self hash\n  hash: x => x\n";
    assert!(errors(src, "").is_empty(), "{:?}", errors(src, ""));
}
