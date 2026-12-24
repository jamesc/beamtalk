// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7096: a send of a method that a release removed says so and what to do,
//! instead of guessing a similar name, and is a warning when the receiver's
//! class is certain. A String method sent to a `Binary` names the conversion.

use super::common::*;
use crate::semantic_analysis::removed_names::{BINARY_IS_NOT_A_STRING, removed_method};
use crate::source_analysis::Severity;

/// The severity and help of the only diagnostic for `body`.
fn only(body: &str) -> (Severity, String) {
    let module = parse_source(&format!("Object subclass: Probe\n  class run: {body}\n"));
    let hierarchy = ClassHierarchy::build(&module).0;
    let diags = run_with_expect(&module, &hierarchy);
    let [diag] = diags.as_slice() else {
        panic!("one diagnostic for {body}: {diags:#?}")
    };
    assert_eq!(diag.category, Some(DiagnosticCategory::Dnu));
    (diag.severity, diag.hint.clone().unwrap_or_default().into())
}

fn hint_of(class: &str, selector: &str) -> String {
    removed_method(class, selector).unwrap().hint()
}

#[test]
fn a_removed_method_warns_when_the_class_is_certain() {
    for (body, selector) in [
        ("x :: Float => x isNaN", "isNaN"),
        ("x :: Float => x isInfinite", "isInfinite"),
        ("x => 1.5 isNaN", "isNaN"),
        ("x => Float infinity", "infinity"),
    ] {
        assert_eq!(
            only(body),
            (Severity::Warning, hint_of("Float", selector)),
            "{body}"
        );
    }
}

#[test]
fn a_union_with_the_class_keeps_its_severity_and_gets_the_help() {
    let help = hint_of("Float", "isNaN");
    // Every other member misses it too, or only the Float does.
    assert_eq!(only("x :: Float | String => x isNaN").1, help);
    let source = "Object subclass: Own\n  isNaN -> Boolean => true\n\
                  Object subclass: Probe\n  class run: x :: Float | Own => x isNaN\n";
    let module = parse_source(source);
    let hierarchy = ClassHierarchy::build(&module).0;
    let diags = run_with_expect(&module, &hierarchy);
    assert_eq!(diags.len(), 1, "{diags:#?}");
    assert_eq!(diags[0].severity, Severity::Hint);
    assert_eq!(diags[0].hint.as_deref(), Some(help.as_str()));
}

/// A type read from an Erlang `-spec` is a claim nothing checks.
#[test]
fn a_class_known_only_from_a_spec_stays_a_hint() {
    let float = InferredType::Known {
        class_name: "Float".into(),
        type_args: vec![],
        provenance: TypeProvenance::Extracted,
    };
    let mut checker = TypeChecker::new();
    let hierarchy = ClassHierarchy::with_builtins();
    checker.check_instance_selector(
        &float,
        &"Float".into(),
        "isNaN",
        Span::new(0, 5),
        &hierarchy,
    );
    let [diag] = checker.diagnostics() else {
        panic!("one diagnostic: {:#?}", checker.diagnostics())
    };
    assert_eq!(diag.severity, Severity::Hint);
    assert_eq!(
        diag.hint.as_deref(),
        Some(hint_of("Float", "isNaN").as_str())
    );
}

#[test]
fn a_users_own_method_with_a_removed_name_is_silent() {
    let source = "Object subclass: Reading\n  isNaN -> Boolean => true\n\
                  Object subclass: Probe\n  class run: x :: Reading => x isNaN\n";
    let module = parse_source(source);
    let hierarchy = ClassHierarchy::build(&module).0;
    let diags = run_with_expect(&module, &hierarchy);
    assert!(diags.is_empty(), "{diags:#?}");
}

#[test]
fn a_string_method_sent_to_a_binary_names_the_conversion() {
    assert_eq!(
        only("x :: Binary => x uppercase"),
        (Severity::Hint, BINARY_IS_NOT_A_STRING.to_string())
    );
    let (_, help) = only("x :: Binary => x noSuchMethodAnywhere");
    assert_ne!(help, BINARY_IS_NOT_A_STRING);
}
