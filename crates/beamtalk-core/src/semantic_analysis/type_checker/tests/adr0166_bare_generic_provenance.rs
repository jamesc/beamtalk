// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0166 §3a: the type checker records which bare-generic declaration an
//! element came from (`TypeMap::bare_generic_element`), for the
//! `untyped-element-send` lint.

use super::common::*;

/// The span of the `nth` (0-based) occurrence of `needle` in `source`.
fn span_of(source: &str, needle: &str, nth: usize) -> Span {
    let start = source
        .match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of {needle:?}"))
        .0;
    Span::new(
        u32::try_from(start).unwrap(),
        u32::try_from(start + needle.len()).unwrap(),
    )
}

/// The label of the declaration the expression at `span` is an element of.
fn element_of(source: &str, span: Span) -> Option<String> {
    let (module, hierarchy) = parse_and_build(source);
    let checker = check(&module, &hierarchy);
    checker
        .type_map()
        .bare_generic_element(span)
        .map(|decl| decl.label.to_string())
}

#[test]
fn block_parameter_of_a_bare_list_is_an_element() {
    let source = "Object subclass: S\n  m: xs :: List => xs do: [:elem | elem foo]\n";
    assert_eq!(
        element_of(source, span_of(source, "elem", 1)).as_deref(),
        Some("xs :: List")
    );
}

#[test]
fn first_and_a_local_assigned_from_it_are_elements() {
    let source = "Object subclass: S\n  m: xs :: List =>\n    got := xs first\n    got foo\n";
    assert_eq!(
        element_of(source, span_of(source, "xs first", 0)).as_deref(),
        Some("xs :: List")
    );
    assert_eq!(
        element_of(source, span_of(source, "got", 1)).as_deref(),
        Some("xs :: List")
    );
}

#[test]
fn explicit_dynamic_element_type_is_never_bare() {
    let source = "Object subclass: S\n  m: xs :: List(Dynamic) => xs do: [:elem | elem foo]\n";
    assert_eq!(element_of(source, span_of(source, "elem", 1)), None);
}

#[test]
fn typed_element_is_not_recorded() {
    let source = "Object subclass: S\n  m: xs :: List(Integer) => xs do: [:elem | elem abs]\n";
    assert_eq!(element_of(source, span_of(source, "elem", 1)), None);
}

#[test]
fn rebinding_an_element_local_clears_its_provenance() {
    let source =
        "Object subclass: S\n  m: xs :: List =>\n    got := xs first\n    got := 3\n    got abs\n";
    assert_eq!(element_of(source, span_of(source, "got", 2)), None);
}

#[test]
fn bare_non_collection_generic_is_not_tracked() {
    let source = "Object subclass: S\n  m: r :: Result => r value foo\n";
    assert_eq!(element_of(source, span_of(source, "r value", 0)), None);
}
