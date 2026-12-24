// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6769: a sealed class or method of an ancestor defined in another file is
//! enforced like one in the same file.

use super::*;
use crate::semantic_analysis::PackageContext;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, ClassInfo};

fn parsed(src: &str) -> Module {
    let (module, diagnostics) =
        crate::source_analysis::parse(crate::source_analysis::lex_with_eof(src));
    assert!(diagnostics.is_empty(), "{src}: {diagnostics:?}");
    module
}

/// The classes `src` declares, as another file of `package` sees them.
fn classes_of(src: &str, package: &str) -> Vec<ClassInfo> {
    let mut infos = ClassHierarchy::extract_class_infos(&parsed(src));
    for info in &mut infos {
        info.package = Some(package.into());
    }
    infos
}

fn sealed_errors_with(
    src: &str,
    others: Vec<ClassInfo>,
    stdlib_mode: bool,
) -> Vec<(String, String)> {
    let package = PackageContext::new().with_classes(others);
    let context = AnalysisContext {
        stdlib_mode,
        current_package: Some("app"),
        ..AnalysisContext::default()
    };
    analyse_full(&parsed(src), context.with_package(&package))
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("sealed"))
        .map(|d| {
            assert_eq!(d.severity, crate::source_analysis::Severity::Error);
            (
                d.message.to_string(),
                d.hint.as_deref().unwrap_or_default().to_string(),
            )
        })
        .collect()
}

fn sealed_errors(src: &str, other_files: &[&str]) -> Vec<(String, String)> {
    let others = other_files.iter().flat_map(|f| classes_of(f, "app"));
    sealed_errors_with(src, others.collect(), false)
}

fn messages(src: &str, other_files: &[&str]) -> Vec<String> {
    let errors = sealed_errors(src, other_files);
    errors.into_iter().map(|(message, _)| message).collect()
}

const BASE: &str =
    "Object subclass: Base\n  sealed foo => 1\n  class sealed make => 1\n  bar => 1\n";
const MID: &str = "Base subclass: Mid\n";

#[test]
fn an_override_of_a_method_sealed_in_another_file_is_an_error() {
    let instance = vec!["Cannot override sealed method `foo` from class `Base`".to_string()];
    let class_side = vec!["Cannot override sealed method `make` from class `Base`".to_string()];
    // One level and two levels up.
    assert_eq!(
        messages("Base subclass: Sub\n  foo => 2\n", &[BASE]),
        instance
    );
    assert_eq!(
        messages("Mid subclass: Sub\n  foo => 2\n", &[BASE, MID]),
        instance
    );
    assert_eq!(
        messages("Mid subclass: Sub\n  class make => 2\n", &[BASE, MID]),
        class_side
    );
}

#[test]
fn what_is_not_sealed_can_be_overridden() {
    let src = "Mid subclass: Sub\n  bar => 2\n  make => 2\n  class foo => 2\n";
    assert_eq!(messages(src, &[BASE, MID]), Vec::<String>::new());
}

#[test]
fn an_override_of_objects_sealed_method_is_reported_once() {
    // Reported while `Base` is unknown, and true again once it is known.
    let src = "Base subclass: Sub\n  fieldNames => 2\n";
    let once = messages(src, &[]);
    assert_eq!(once.len(), 1, "{once:?}");
    assert_eq!(messages(src, &[BASE]), once);
}

#[test]
fn a_class_sealed_in_another_file_cannot_be_subclassed() {
    // One error, not one more for each method. `yourself` is sealed in `Object`,
    // so the check that sees only this file reports it.
    for method in ["foo", "yourself"] {
        assert_eq!(
            messages(
                &format!("Closed subclass: Sub\n  {method} => 2\n"),
                &["sealed Object subclass: Closed\n  foo => 1\n"]
            ),
            vec!["Cannot subclass sealed class `Closed`".to_string()]
        );
    }
}

#[test]
fn an_override_of_this_file_s_own_sealed_method_is_reported_once() {
    // Both checks report it. Only the later one knows the package of `Mid`.
    let errors = sealed_errors(
        "Base subclass: Mid\n  sealed foo => 1\n\nMid subclass: Sub\n  foo => 2\n",
        &["Object subclass: Base\n  bar => 1\n"],
    );
    let [(message, hint)] = errors.as_slice() else {
        panic!("one error expected: {errors:?}");
    };
    assert_eq!(
        message,
        "Cannot override sealed method `foo` from class `Mid`"
    );
    assert!(hint.contains("`Mid` (package `app`)"), "{hint}");
}

#[test]
fn an_indirect_value_cannot_override_new() {
    for (selector, source) in [("new", "class new => 2"), ("new:", "class new: _x => 2")] {
        let errors = sealed_errors(
            &format!("Pt subclass: Sub\n  field: g = 1\n  {source}\n"),
            &["Value subclass: Pt\n  field: a = 1\n"],
        );
        let [(message, hint)] = errors.as_slice() else {
            panic!("one error expected: {errors:?}");
        };
        assert_eq!(
            *message,
            format!("Cannot override sealed method `{selector}` from class `Value`")
        );
        assert!(hint.contains("`class withDefaults => self new:"), "{hint}");
    }
}

#[test]
fn the_error_names_the_package_that_seals_the_method() {
    let errors = sealed_errors_with(
        "Base subclass: Sub\n  foo => 2\n",
        classes_of(BASE, "shapes"),
        false,
    );
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert!(
        errors[0].1.contains("sealed in `Base` (package `shapes`)"),
        "{errors:?}"
    );
}

#[test]
fn an_unknown_or_ambiguous_ancestor_is_no_error() {
    // Nothing known, and a chain that breaks above a known class.
    assert_eq!(
        messages("Gone subclass: Sub\n  foo => 2\n", &[]),
        Vec::<String>::new()
    );
    assert_eq!(
        messages("Mid subclass: Sub\n  foo => 2\n", &[MID]),
        Vec::<String>::new()
    );
    // Two packages declare `Base`: which one is loaded is decided at run time.
    let mut both = classes_of(BASE, "one");
    both.extend(classes_of("Object subclass: Base\n  foo => 1\n", "two"));
    assert_eq!(
        sealed_errors_with("Base subclass: Sub\n  foo => 2\n", both, false),
        Vec::new()
    );
}

#[test]
fn a_stdlib_class_is_still_exempt_in_stdlib_mode() {
    let others = classes_of("Value subclass: Pt\n", "app");
    let src = "Pt subclass: Uuid\n  class new => 2\n";
    assert_eq!(sealed_errors_with(src, others.clone(), true), Vec::new());
    assert_eq!(sealed_errors_with(src, others, false).len(), 1);
}
