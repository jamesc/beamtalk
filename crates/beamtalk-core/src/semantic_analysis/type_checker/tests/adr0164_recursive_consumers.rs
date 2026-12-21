// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 phase 5 (§4, §8): the checker's consumers of a recursive alias
//! reference — narrowing, exhaustiveness, sends, value-side judgements —
//! work on its head-normal form, as they would on the spelled-out union, and
//! name the alias in what they report.

use super::common::*;

const TREE: &str = "type Tree = Nil | Integer | String | List(Tree)";

/// `source` is a class body appended after the `Tree` alias.
fn tree_messages(body: &str) -> Vec<String> {
    messages(&format!("{TREE}\n\nObject subclass: Probe\n{body}\n"))
}

// ---- Sends ----

#[test]
fn a_send_to_a_reference_is_checked_against_every_member_of_its_unfolding() {
    let msgs = tree_messages("  run: v :: Tree => v size");
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(
        msgs[0].contains("Integer") && msgs[0].contains("size"),
        "{msgs:?}"
    );
    // The report names the alias.
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn a_send_every_member_understands_is_silent() {
    assert_eq!(
        tree_messages("  run: v :: Tree => v printString"),
        Vec::<String>::new()
    );
}

#[test]
fn a_send_answering_the_element_of_a_list_of_references_answers_the_reference_by_name() {
    let msgs = tree_messages("  run: l :: List(Tree) =>\n    x :: Symbol := l first.\n    x");
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(
        msgs[0].contains("got Tree"),
        "the element type is `Tree`, by name: {msgs:?}"
    );
}

// ---- Narrowing ----

#[test]
fn the_non_nil_residual_keeps_the_inner_reference() {
    let msgs =
        tree_messages("  run: v :: Tree =>\n    v isNil ifFalse: [x :: Symbol := v. x].\n    v");
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(
        msgs[0].contains("got Integer | String | List(Tree)"),
        "{msgs:?}"
    );
}

#[test]
fn a_class_test_narrows_a_reference() {
    let msgs = tree_messages(
        "  run: v :: Tree =>\n    (v isKindOf: Integer) ifTrue: [x :: Symbol := v. x].\n    v",
    );
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("got Integer"), "{msgs:?}");
}

#[test]
fn a_type_pattern_binds_the_member_of_the_unfolding() {
    let msgs = tree_messages(
        "  takeSymbol: s :: Symbol => s\n  run: v :: Tree =>\n    v match: [\n      l :: List -> self takeSymbol: l first;\n      _ -> nil\n    ]",
    );
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("got Tree"), "{msgs:?}");
}

// ---- Exhaustiveness ----

#[test]
fn match_exhaustive_over_a_reference_covered_by_every_member_is_accepted() {
    let source = format!(
        "{TREE}\n\nObject subclass: Probe\n  run: v :: Tree -> Integer =>\n    v matchExhaustive: [\n      nil -> 0;\n      i :: Integer -> i;\n      s :: String -> s size;\n      l :: List -> l size\n    ]\n"
    );
    let errs: Vec<String> = analyse_diags(&source)
        .into_iter()
        .filter(|d| d.severity == crate::source_analysis::Severity::Error)
        .map(|d| d.message.to_string())
        .collect();
    assert_eq!(errs, Vec::<String>::new());
}

#[test]
fn match_exhaustive_over_a_reference_names_the_missing_members() {
    let source = format!(
        "{TREE}\n\nObject subclass: Probe\n  run: v :: Tree -> Integer =>\n    v matchExhaustive: [\n      nil -> 0;\n      i :: Integer -> i\n    ]\n"
    );
    let errs: Vec<String> = analyse_diags(&source)
        .into_iter()
        .filter(|d| d.severity == crate::source_analysis::Severity::Error)
        .map(|d| d.message.to_string())
        .collect();
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(
        errs[0].starts_with("non-exhaustive matchExhaustive:"),
        "{errs:?}"
    );
    assert!(
        errs[0].contains("`String`")
            && errs[0].contains("`List`")
            && errs[0].contains("String | List(Tree)"),
        "{errs:?}"
    );
}

#[test]
fn an_advisory_match_over_a_reference_warns_on_the_missing_members() {
    let msgs = tree_messages(
        "  run: v :: Tree -> Integer =>\n    v match: [\n      nil -> 0;\n      i :: Integer -> i\n    ]",
    );
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].starts_with("non-exhaustive match:"), "{msgs:?}");
}

#[test]
fn match_exhaustive_over_a_spelled_out_generic_member_is_accepted() {
    // The gate the reference relies on, on its own: a `List(Integer)`
    // member is covered by an `l :: List` arm.
    let source = "Object subclass: Probe\n  run: v :: Integer | List(Integer) -> Integer =>\n    v matchExhaustive: [\n      i :: Integer -> i;\n      l :: List -> l size\n    ]\n";
    let errs: Vec<String> = analyse_diags(source)
        .into_iter()
        .filter(|d| d.severity == crate::source_analysis::Severity::Error)
        .map(|d| d.message.to_string())
        .collect();
    assert_eq!(errs, Vec::<String>::new());
}

// ---- Value-side judgements ----

#[test]
fn a_reference_passed_where_a_narrower_type_is_declared_warns_naming_the_alias() {
    let msgs = tree_messages("  take: s :: Symbol => s\n  run: v :: Tree => self take: v");
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn a_reference_passed_where_a_wider_type_is_declared_is_silent() {
    assert_eq!(
        tree_messages("  take: s :: Object => s\n  run: v :: Tree => self take: v"),
        Vec::<String>::new()
    );
}

#[test]
fn a_reference_returned_where_a_narrower_type_is_declared_warns() {
    // The union-body return check runs in a `typed` class.
    let msgs = messages(&format!(
        "{TREE}\n\ntyped Object subclass: Probe\n  run: v :: Tree -> Symbol => v\n"
    ));
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn a_reference_assigned_to_a_narrower_field_warns() {
    let source = format!(
        "{TREE}\n\nActor subclass: Holder\n  state: s :: Symbol = #a\n  put: v :: Tree => self.s := v\n"
    );
    let msgs = messages(&source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn a_reference_passed_to_a_narrower_field_constructor_warns() {
    let source = format!(
        "{TREE}\n\nValue subclass: Holder\n  field: s :: Symbol = #a\n\nObject subclass: Probe\n  run: v :: Tree => Holder s: v\n"
    );
    let msgs = messages(&source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

#[test]
fn a_reference_conforms_to_a_protocol_its_every_member_conforms_to() {
    let source = format!(
        "{TREE}\n\nProtocol define: Shown\n  printString -> String\n\nObject subclass: Probe\n  take: s :: Shown => s\n  run: v :: Tree => self take: v\n"
    );
    assert_eq!(messages(&source), Vec::<String>::new());
}

#[test]
fn a_reference_does_not_conform_to_a_protocol_a_member_lacks() {
    let source = format!(
        "{TREE}\n\nProtocol define: Sized\n  size -> Integer\n\nObject subclass: Probe\n  take: s :: Sized => s\n  run: v :: Tree => self take: v\n"
    );
    let msgs = messages(&source);
    assert_eq!(msgs.len(), 1, "{msgs:?}");
    assert!(msgs[0].contains("Tree"), "{msgs:?}");
}

// ---- Type coverage ----

#[test]
fn type_coverage_counts_a_reference_as_typed() {
    use crate::semantic_analysis::type_checker::{
        CoverageReport, InferredType, infer_types_and_returns_with_registries,
    };
    let source = format!("{TREE}\n\nObject subclass: Probe\n  run: v :: Tree => v\n");
    let module = parse_ok(&source);
    let analysed = crate::semantic_analysis::analyse(&module).result;
    let (type_map, _) = infer_types_and_returns_with_registries(
        &module,
        &analysed.class_hierarchy,
        None,
        None,
        Some(std::sync::Arc::new(analysed.alias_registry)),
    );
    // The body `v` is a reference, and it is counted as typed.
    assert!(
        type_map
            .iter()
            .any(|(_, ty)| matches!(ty, InferredType::AliasRef { .. })),
        "the body should infer as a reference"
    );
    let report = CoverageReport::from_module(
        &module,
        &type_map,
        &analysed.class_hierarchy,
        "probe.bt",
        true,
    );
    assert_eq!(report.typed_expressions, report.total_expressions);
    assert!(report.dynamic_entries.is_empty());
}
