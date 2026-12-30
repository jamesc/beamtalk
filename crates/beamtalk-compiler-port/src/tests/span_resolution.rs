// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Source-span resolution commands (ADR 0082 Phase 1): `resolve_method_span`, `find_selector_send_spans`, `find_definition_selector_spans`, and `resolve_class_span`.

use super::*;

// --- resolve_method_span tests (ADR 0082 Phase 1) ---

#[test]
fn resolve_method_span_instance_method() {
    let request = Map::from([
        (atom("command"), atom("resolve_method_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("selector"), binary("increment")),
    ]);
    let response = handle_resolve_method_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    // prev_source must be exactly the bytes occupying the span — splicing it
    // back is a no-op, the load-bearing property of the splice strategy.
    let prev = map_get(m, "prev_source")
        .and_then(term_to_string)
        .expect("prev_source present");
    // The span is a verbatim full-line slice, so it carries the method's
    // leading indentation (and its doc comment, when present).
    assert!(prev.starts_with("  increment =>"), "got: {prev:?}");
    assert!(
        prev.ends_with('\n'),
        "span includes trailing newline: {prev:?}"
    );
    let Some(Term::Map(span)) = map_get(m, "span") else {
        panic!("span should be a map: {response:?}");
    };
    let start = map_get(span, "start").and_then(term_to_usize).unwrap();
    let end = map_get(span, "end").and_then(term_to_usize).unwrap();
    assert_eq!(
        &SPAN_FIXTURE[start..end],
        prev,
        "span must bound prev_source"
    );
}

#[test]
fn resolve_method_span_class_side() {
    let request = Map::from([
        (atom("command"), atom("resolve_method_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("selector"), binary("new")),
        (atom("side"), atom("class")),
    ]);
    let response = handle_resolve_method_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let prev = map_get(m, "prev_source")
        .and_then(term_to_string)
        .expect("prev_source present");
    assert!(prev.starts_with("  class new =>"), "got: {prev:?}");
}

#[test]
fn resolve_method_span_selector_not_found_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("resolve_method_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("selector"), binary("nope")),
    ]);
    let response = handle_resolve_method_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(map_get(m, "reason"), Some(&atom("selector_not_found")));
}

#[test]
fn resolve_method_span_class_not_found_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("resolve_method_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("NoSuchClass")),
        (atom("selector"), binary("increment")),
    ]);
    let response = handle_resolve_method_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

// --- find_selector_send_spans tests (ADR 0114) ---

#[test]
fn find_selector_send_spans_finds_unary_self_send() {
    let request = Map::from([
        (atom("command"), atom("find_selector_send_spans")),
        (atom("in_actor"), atom("false")),
        (atom("method_source"), binary("self basicNew")),
        (atom("old_selector"), binary("basicNew")),
        (atom("new_selector"), binary("newBasic")),
    ]);
    let response = handle_find_selector_send_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(occurrences)) = map_get(m, "occurrences") else {
        panic!("occurrences should be a list: {response:?}");
    };
    assert_eq!(occurrences.elements.len(), 1, "got {occurrences:?}");
    let Term::List(ref spans) = occurrences.elements[0] else {
        panic!("occurrence should be a list: {occurrences:?}");
    };
    assert_eq!(spans.elements.len(), 1);
    let Term::Map(ref span) = spans.elements[0] else {
        panic!("span should be a map: {spans:?}");
    };
    assert_eq!(
        map_get(span, "new_text"),
        Some(&binary("newBasic")),
        "{span:?}"
    );
    let start = map_get(span, "start").and_then(term_to_usize).unwrap();
    let end = map_get(span, "end").and_then(term_to_usize).unwrap();
    assert_eq!(&"self basicNew"[start..end], "basicNew");
}

#[test]
fn find_selector_send_spans_no_match_is_empty_not_error() {
    let request = Map::from([
        (atom("command"), atom("find_selector_send_spans")),
        (atom("in_actor"), atom("false")),
        (atom("method_source"), binary("anObject increment")),
        (atom("old_selector"), binary("increment")),
        (atom("new_selector"), binary("bump")),
    ]);
    let response = handle_find_selector_send_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(occurrences)) = map_get(m, "occurrences") else {
        panic!("occurrences should be a list: {response:?}");
    };
    assert!(occurrences.elements.is_empty(), "got {occurrences:?}");
}

#[test]
fn find_selector_send_spans_keyword_selector_produces_one_span_per_part() {
    let request = Map::from([
        (atom("command"), atom("find_selector_send_spans")),
        (atom("in_actor"), atom("false")),
        (atom("method_source"), binary("self at: k put: v")),
        (atom("old_selector"), binary("at:put:")),
        (atom("new_selector"), binary("setAt:to:")),
    ]);
    let response = handle_find_selector_send_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    let Some(Term::List(occurrences)) = map_get(m, "occurrences") else {
        panic!("occurrences should be a list: {response:?}");
    };
    assert_eq!(occurrences.elements.len(), 1, "got {occurrences:?}");
    let Term::List(ref spans) = occurrences.elements[0] else {
        panic!("occurrence should be a list: {occurrences:?}");
    };
    assert_eq!(spans.elements.len(), 2, "got {spans:?}");
}

// --- find_definition_selector_spans tests (ADR 0114) ---

#[test]
fn find_definition_selector_spans_finds_unary_selector() {
    let request = Map::from([
        (atom("command"), atom("find_definition_selector_spans")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("old_selector"), binary("increment")),
        (atom("new_selector"), binary("bump")),
    ]);
    let response = handle_find_definition_selector_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(spans)) = map_get(m, "spans") else {
        panic!("spans should be a list: {response:?}");
    };
    assert_eq!(spans.elements.len(), 1, "got {spans:?}");
    let Term::Map(ref span) = spans.elements[0] else {
        panic!("span should be a map: {spans:?}");
    };
    let start = map_get(span, "start").and_then(term_to_usize).unwrap();
    let end = map_get(span, "end").and_then(term_to_usize).unwrap();
    assert_eq!(&SPAN_FIXTURE[start..end], "increment");
    assert_eq!(map_get(span, "new_text"), Some(&binary("bump")));
}

#[test]
fn find_definition_selector_spans_class_side() {
    let request = Map::from([
        (atom("command"), atom("find_definition_selector_spans")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("old_selector"), binary("new")),
        (atom("new_selector"), binary("make")),
        (atom("side"), atom("class")),
    ]);
    let response = handle_find_definition_selector_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let Some(Term::List(spans)) = map_get(m, "spans") else {
        panic!("spans should be a list: {response:?}");
    };
    assert_eq!(spans.elements.len(), 1, "got {spans:?}");
    let Term::Map(ref span) = spans.elements[0] else {
        panic!("span should be a map: {spans:?}");
    };
    let start = map_get(span, "start").and_then(term_to_usize).unwrap();
    let end = map_get(span, "end").and_then(term_to_usize).unwrap();
    assert_eq!(&SPAN_FIXTURE[start..end], "new");
}

#[test]
fn find_definition_selector_spans_selector_not_found_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("find_definition_selector_spans")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("old_selector"), binary("nope")),
        (atom("new_selector"), binary("stillNope")),
    ]);
    let response = handle_find_definition_selector_spans(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(map_get(m, "reason"), Some(&atom("selector_not_found")));
}

// --- BT-5728: rename replacement names are never source ---

/// The `reason` of an error response.
fn error_reason(response: &Term) -> Option<Term> {
    let Term::Map(m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    map_get(m, "reason").cloned()
}

#[test]
fn find_definition_selector_spans_refuses_an_injected_new_selector() {
    let request = Map::from([
        (atom("command"), atom("find_definition_selector_spans")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
        (atom("old_selector"), binary("increment")),
        (
            atom("new_selector"),
            binary("hi => 1.\n  evil => 2\n  greet2"),
        ),
    ]);
    let response = handle_find_definition_selector_spans(&request);
    assert_eq!(error_reason(&response), Some(atom("invalid_selector")));
}

#[test]
fn find_selector_send_spans_refuses_an_injected_new_selector() {
    let request = Map::from([
        (atom("command"), atom("find_selector_send_spans")),
        (atom("in_actor"), atom("false")),
        (atom("method_source"), binary("bump\n  ^self increment")),
        (atom("old_selector"), binary("increment")),
        (atom("new_selector"), binary("x. evil")),
    ]);
    let response = handle_find_selector_send_spans(&request);
    assert_eq!(error_reason(&response), Some(atom("invalid_selector")));
}

// --- resolve_class_span tests (ADR 0082 extension) ---

#[test]
fn resolve_class_span_header_only_excludes_methods() {
    let request = Map::from([
        (atom("command"), atom("resolve_class_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("Counter")),
    ]);
    let response = handle_resolve_class_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("ok")), "{response:?}");
    let prev = map_get(m, "prev_source")
        .and_then(term_to_string)
        .expect("prev_source present");
    // SPAN_FIXTURE's `Counter` has no state declarations, so the span is
    // just its (single-line) header — deliberately excluding every
    // method (a class-span flush must never be able to delete a
    // method's source — see class_span.rs's module doc).
    assert_eq!(prev, "Object subclass: Counter\n", "got: {prev:?}");
    assert!(!prev.contains("increment"), "got: {prev:?}");
    assert!(!prev.contains("class new"), "got: {prev:?}");
    let Some(Term::Map(span)) = map_get(m, "span") else {
        panic!("span should be a map: {response:?}");
    };
    let start = map_get(span, "start").and_then(term_to_usize).unwrap();
    let end = map_get(span, "end").and_then(term_to_usize).unwrap();
    assert_eq!(
        &SPAN_FIXTURE[start..end],
        prev,
        "span must bound prev_source"
    );
}

#[test]
fn resolve_class_span_class_not_found_is_structured_error() {
    let request = Map::from([
        (atom("command"), atom("resolve_class_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
        (atom("class_name"), binary("NoSuchClass")),
    ]);
    let response = handle_resolve_class_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

#[test]
fn resolve_class_span_missing_class_name_field_is_error() {
    let request = Map::from([
        (atom("command"), atom("resolve_class_span")),
        (atom("source"), binary(SPAN_FIXTURE)),
    ]);
    let response = handle_resolve_class_span(&request);
    let Term::Map(ref m) = response else {
        panic!("Expected map response, got: {response:?}");
    };
    assert_eq!(map_get(m, "status"), Some(&atom("error")), "{response:?}");
}

// --- Writing a new method into a file (BT-6940) ---

#[test]
fn resolve_method_insertion_answers_an_offset() {
    let source = "Value subclass: A\n\n  one => 1\n\ntype S = #plus\n";
    let request = |class: &str| {
        Map::from([
            (atom("command"), atom("resolve_method_insertion")),
            (atom("source"), binary(source)),
            (atom("class_name"), binary(class)),
        ])
    };
    let Term::Map(ref m) = handle_resolve_method_insertion(&request("A")) else {
        panic!("Expected map response");
    };
    let offset = map_get(m, "offset").and_then(term_to_usize);
    assert_eq!(offset, source.find("\ntype"));

    let Term::Map(ref m) = handle_resolve_method_insertion(&request("B")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

#[test]
fn class_definition_source_answers_the_text_and_the_defaults() {
    let request = |class: &str| {
        Map::from([
            (atom("command"), atom("class_definition_source")),
            (
                atom("source"),
                binary("/// Doc.\nValue subclass: A\n  field: x = #()\n  field: y\n\n  one => 1\n"),
            ),
            (atom("class_name"), binary(class)),
        ])
    };
    let Term::Map(ref m) = handle_class_definition_source(&request("A")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "comment"), Some(&binary("Doc.")));
    assert_eq!(
        map_get(m, "definition").and_then(term_to_string).as_deref(),
        Some("Value subclass: A\n  field: x = #()\n  field: y")
    );
    let field = |name: &str, default| Term::from(eetf::Tuple::from(vec![binary(name), default]));
    assert_eq!(
        map_get(m, "fields"),
        Some(&Term::from(eetf::List::from(vec![
            field("x", binary("#()")),
            field("y", atom("none")),
        ])))
    );
    let Term::Map(ref m) = handle_class_definition_source(&request("B")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

#[test]
fn replace_class_definition_answers_the_merged_source() {
    let request = |class: &str| {
        Map::from([
            (
                atom("source"),
                binary("internal Value subclass: A\n  field: x = 1\n\n  one => 1\n"),
            ),
            (atom("class_name"), binary(class)),
            (atom("definition"), binary("Value subclass: A\n  field: x")),
        ])
    };
    let Term::Map(ref m) = handle_replace_class_definition(&request("A")) else {
        panic!("Expected map response");
    };
    let text = |key: &str| map_get(m, key).and_then(term_to_string);
    assert_eq!(
        text("merged").as_deref(),
        Some("Value subclass: A\n  field: x\n\n  one => 1\n")
    );
    assert_eq!(
        text("prev_source").as_deref(),
        Some("internal Value subclass: A\n  field: x = 1\n")
    );
    assert_eq!(
        text("replacement").as_deref(),
        Some("Value subclass: A\n  field: x\n")
    );
    assert_eq!(map_get(m, "state_below_a_method"), Some(&atom("false")));
    assert_eq!(
        map_get(m, "missing").and_then(term_to_string_list),
        Some(vec![
            "internal".to_string(),
            "default value of x".to_string()
        ])
    );
    let Term::Map(ref m) = handle_replace_class_definition(&request("B")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "reason"), Some(&atom("class_not_found")));
}

#[test]
fn is_method_of_source_answers_a_boolean() {
    let request = |selector: &str, text: &str| {
        Map::from([
            (atom("command"), atom("is_method_of_source")),
            (
                atom("source"),
                binary("Value subclass: A\n  one =>\n    1\n"),
            ),
            (atom("class_name"), binary("A")),
            (atom("selector"), binary(selector)),
            (atom("method_source"), binary(text)),
        ])
    };
    let Term::Map(ref m) = handle_is_method_of_source(&request("one", "one => 1")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "same"), Some(&atom("true")));
    let Term::Map(ref m) = handle_is_method_of_source(&request("one", "one => 2")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "same"), Some(&atom("false")));
    let Term::Map(ref m) = handle_is_method_of_source(&request("two", "two => 2")) else {
        panic!("Expected map response");
    };
    assert_eq!(map_get(m, "reason"), Some(&atom("selector_not_found")));
}

#[test]
fn parse_errors_finds_a_method_outside_its_class() {
    let errors = |source: &str| {
        let request = Map::from([
            (atom("command"), atom("parse_errors")),
            (atom("source"), binary(source)),
        ]);
        let Term::Map(ref m) = handle_parse_errors(&request) else {
            panic!("Expected map response");
        };
        let Some(Term::List(errors)) = map_get(m, "errors") else {
            panic!("Expected errors");
        };
        errors
            .elements
            .iter()
            .filter_map(term_to_string)
            .collect::<Vec<_>>()
    };
    let class = "Value subclass: A\n\n  one => 1\n";
    assert_eq!(errors(class), Vec::<String>::new());
    for tail in ["type Sign = #plus\n", "A >> two => 2\n"] {
        for method in ["  three => 3\n", "class three => 3\n"] {
            let found = errors(&format!("{class}\n{tail}\n{method}"));
            assert!(
                found.first().is_some_and(|e| e.starts_with("Line 7: ")),
                "{tail:?} {method:?}: {found:?}"
            );
        }
    }
}
