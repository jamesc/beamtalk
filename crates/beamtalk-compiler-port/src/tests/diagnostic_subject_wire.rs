// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6062: a diagnostic's typed subject crosses the port as structured data.
//!
//! `beamtalk_recheck` attributes diagnostics from the `subject` key of each
//! entry in a `diagnostics` reply, never from `message`. These tests pin the
//! wire shape (`#{kind := Atom, ...}` with binary-valued fields, `undefined`
//! when the diagnostic has none) that `beamtalk_recheck:relevant_*` match on.

use super::*;

/// The `subject` term of every diagnostic in a `diagnostics` reply, paired
/// with its message.
fn subjects(source: &str) -> Vec<(String, Term)> {
    let request = Map::from([
        (atom("command"), atom("diagnostics")),
        (atom("source"), binary(source)),
    ]);
    let response = handle_diagnostics(&request);
    let Term::Map(m) = response else {
        panic!("Expected map response: {response:?}");
    };
    let Some(Term::List(diagnostics)) = map_get(&m, "diagnostics") else {
        panic!("Expected diagnostics list: {m:?}");
    };
    diagnostics
        .elements
        .iter()
        .map(|diag| {
            let Term::Map(dm) = diag else {
                panic!("Expected diagnostic map, got {diag:?}");
            };
            let message = map_get(dm, "message")
                .and_then(term_to_string)
                .unwrap_or_default();
            let subject = map_get(dm, "subject")
                .unwrap_or_else(|| panic!("diagnostic `{message}` has no `subject` key"))
                .clone();
            (message, subject)
        })
        .collect()
}

fn field<'a>(subject: &'a Term, key: &str) -> &'a Term {
    let Term::Map(m) = subject else {
        panic!("Expected subject map, got {subject:?}");
    };
    map_get(m, key).unwrap_or_else(|| panic!("subject has no `{key}`: {subject:?}"))
}

#[test]
fn unknown_selector_subject_is_a_structured_map() {
    let all = subjects("Object subclass: D\n  m: n :: Integer => n frobnicate\n");
    let dnu: Vec<_> = all
        .iter()
        .filter(|(_, s)| matches!(s, Term::Map(_)))
        .collect();
    assert_eq!(dnu.len(), 1, "{all:?}");
    let subject = &dnu[0].1;
    assert_eq!(field(subject, "kind"), &atom("unknown_selector"));
    assert_eq!(field(subject, "selector"), &binary("frobnicate"));
}

#[test]
fn state_key_subject_carries_class_and_key() {
    let all = subjects(
        "Actor subclass: Counter\n  state: count :: Integer = 0\n\nObject subclass: D\n  m => Counter spawnWith: #{#cnt => 1}\n",
    );
    let keyed: Vec<_> = all
        .iter()
        .filter(|(_, s)| matches!(s, Term::Map(_)))
        .collect();
    assert_eq!(keyed.len(), 1, "{all:?}");
    let subject = &keyed[0].1;
    assert_eq!(field(subject, "kind"), &atom("state_key"));
    assert_eq!(field(subject, "class"), &binary("Counter"));
    assert_eq!(field(subject, "key"), &binary("cnt"));
}

#[test]
fn match_scrutinee_subject_lists_the_classes() {
    let all = subjects(
        "Object subclass: D\n  m: s :: String | Nil =>\n    s matchExhaustive: [\n      t :: String -> 1\n    ]\n",
    );
    let matched: Vec<_> = all
        .iter()
        .filter(|(_, s)| matches!(s, Term::Map(_)))
        .collect();
    assert_eq!(matched.len(), 1, "{all:?}");
    let subject = &matched[0].1;
    assert_eq!(field(subject, "kind"), &atom("match_scrutinee"));
    let Term::List(classes) = field(subject, "classes") else {
        panic!("classes is not a list: {subject:?}");
    };
    assert_eq!(
        classes.elements,
        vec![binary("Nil"), binary("String")],
        "sorted, whole class names"
    );
}

#[test]
fn diagnostic_without_a_subject_encodes_undefined() {
    let all = subjects("Object subclass: D\n  m =>\n");
    assert!(
        all.iter().all(|(_, s)| s == &atom("undefined")),
        "a parse diagnostic has no subject: {all:?}"
    );
}
