// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5362: an ordering `when:` guard warns when an operand's static type is
//! one no guard can order (BT-5355: a guard orders only two numbers, two
//! `String`s or two `Symbol`s, so the arm never matches).

use super::common::*;
use crate::source_analysis::Diagnostic;

/// `go:` takes `x :: ty`, and matches it against one arm guarded by `guard`.
fn source(ty: &str, guard: &str) -> String {
    format!(
        r"
Value subclass: Money
  field: cents :: Integer = 0
  < other :: Money -> Boolean => self cents < other cents

typed Object subclass: Repro
  class go: x :: {ty} other: y :: {ty} -> Integer =>
    x match: [
      n when: [{guard}] -> 1;
      _ -> 0
    ]
"
    )
}

fn warnings(ty: &str, guard: &str) -> Vec<Diagnostic> {
    diags(&source(ty, guard))
        .into_iter()
        .filter(|d| d.message.contains("guard never matches"))
        .collect()
}

#[test]
fn value_type_with_own_less_than_warns() {
    let w = warnings("Money", "x < y");
    assert_eq!(w.len(), 1, "got {w:#?}");
    assert!(w[0].message.contains("Money"), "{}", w[0].message);
    assert!(
        w[0].hint.as_deref().is_some_and(|h| h.contains("arm body")),
        "hint should suggest comparing in the arm body: {:?}",
        w[0].hint
    );
}

#[test]
fn nil_and_boolean_warn() {
    assert_eq!(warnings("Nil", "x > y").len(), 1);
    assert_eq!(warnings("Boolean", "x >= y").len(), 1);
}

#[test]
fn warning_spans_the_operand() {
    let src = source("Money", "x <= 5");
    let w = warnings("Money", "x <= 5");
    assert_eq!(w.len(), 1, "got {w:#?}");
    let span = w[0].span;
    assert_eq!(&src[span.start() as usize..span.end() as usize], "x");
}

#[test]
fn number_string_symbol_do_not_warn() {
    for (ty, guard) in [
        ("Integer", "x < y"),
        ("Float", "x < y"),
        ("Integer", "x < 5"),
        ("Character", "x < y"),
        ("String", "x < y"),
        ("Symbol", "x < y"),
        ("Number", "x >= y"),
    ] {
        assert!(warnings(ty, guard).is_empty(), "{ty}: {guard}");
    }
}

#[test]
fn dynamic_and_untyped_operands_stay_silent() {
    assert!(warnings("Dynamic", "x < y").is_empty());
    let w = diags(
        r"
typed Object subclass: Repro
  class go: x -> Integer =>
    x match: [
      n when: [n < 5] -> 1;
      _ -> 0
    ]
",
    );
    assert!(
        !w.iter().any(|d| d.message.contains("guard never matches")),
        "{w:#?}"
    );
}

#[test]
fn object_operand_may_hold_a_number_and_stays_silent() {
    assert!(warnings("Object", "x < y").is_empty());
}

#[test]
fn union_warns_only_when_no_member_is_orderable() {
    assert!(warnings("Integer | Nil", "x < 5").is_empty());
    assert_eq!(warnings("Nil | Boolean", "x < y").len(), 1);
}

#[test]
fn equality_guards_never_warn() {
    assert!(warnings("Money", "x =:= y").is_empty());
}

#[test]
fn singleton_symbols_protocols_and_type_variables_stay_silent() {
    assert!(warnings("Symbol", "x < #b").is_empty());
    assert!(warnings("#a | #b", "x < y").is_empty());
    assert!(warnings("Comparable", "x < y").is_empty());
    assert!(warnings("Magnitude", "x < y").is_empty());
}

#[test]
fn mixed_orderable_kinds_warn() {
    let w = warnings("Integer", "x < \"a\"");
    assert_eq!(w.len(), 1, "got {w:#?}");
    assert_eq!(warnings("Symbol", "x < 5").len(), 1);
    assert!(warnings("Integer", "x < 2.5").is_empty());
}

#[test]
fn protocol_defined_in_the_same_source_stays_silent() {
    let src = r"
Protocol define: MyOrd
  < other :: Object -> Boolean

typed Object subclass: Repro
  class go: x :: MyOrd other: y :: MyOrd -> Integer =>
    x match: [
      n when: [x < y] -> 1;
      _ -> 0
    ]
";
    // The language service registers a module's protocols as synthetic
    // classes after `build()`, so `has_class("MyOrd")` holds.
    let module = parse_source(src);
    let mut hierarchy = crate::semantic_analysis::class_hierarchy::ClassHierarchy::build(&module).0;
    hierarchy.register_protocol_classes(&module);
    assert!(hierarchy.has_class("MyOrd") && hierarchy.is_protocol_class("MyOrd"));
    let mut checker = crate::semantic_analysis::TypeChecker::new();
    checker.check_module(&module, &hierarchy);
    let w: Vec<_> = checker
        .take_diagnostics()
        .into_iter()
        .filter(|d| d.message.contains("guard never matches"))
        .collect();
    assert!(w.is_empty(), "got {w:#?}");
}
