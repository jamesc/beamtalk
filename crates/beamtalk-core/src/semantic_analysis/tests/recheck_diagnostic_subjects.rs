// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6062: every diagnostic the workspace's live-edit recheck
//! (`beamtalk_recheck.erl`) depends on carries a typed [`DiagnosticSubject`].
//!
//! Recheck decides which diagnostics a reload caused from the subject, never
//! from `message`. A diagnostic of one of these kinds emitted without its
//! subject is silently invisible to recheck — no compile error, no failing
//! test on the Erlang side — so this module is the guard: each source below
//! provokes one kind through the real analysis pipeline, and the tests fail
//! if the diagnostic comes out without the subject recheck reads.
//!
//! The kinds, and who reads them:
//!
//! | Diagnostic                                   | Subject                         | Recheck reader                      |
//! |----------------------------------------------|---------------------------------|-------------------------------------|
//! | `Dnu` (no receiver understands a selector)   | `UnknownSelector`               | `relevant_diagnostic/4`, `_shape/3` |
//! | `spawnWith:` unknown key / value mismatch    | `StateKey`                      | `relevant_diagnostic_shape/3`       |
//! | `new:` unknown key / value mismatch          | `StateKey`                      | `relevant_diagnostic_shape/3`       |
//! | match exhaustiveness over a scrutinee type   | `MatchScrutinee`                | `relevant_diagnostic_leaf_change/2` |

use super::*;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject};
use crate::test_helpers::test_support::parse_clean;

fn diagnostics_for(source: &str) -> Vec<Diagnostic> {
    analyse(&parse_clean(source)).diagnostics.clone()
}

fn dnu_selectors(diags: &[Diagnostic]) -> Vec<&str> {
    diags
        .iter()
        .filter(|d| d.category == Some(DiagnosticCategory::Dnu))
        .map(|d| match &d.subject {
            Some(DiagnosticSubject::UnknownSelector { selector }) => selector.as_str(),
            other => panic!(
                "a Dnu diagnostic reached recheck without an UnknownSelector subject \
                 (got {other:?}): {}",
                d.message
            ),
        })
        .collect()
}

fn state_keys(diags: &[Diagnostic]) -> Vec<(&str, &str)> {
    diags
        .iter()
        .filter_map(|d| match &d.subject {
            Some(DiagnosticSubject::StateKey { class, key }) => {
                Some((class.as_str(), key.as_str()))
            }
            _ => None,
        })
        .collect()
}

fn scrutinee_classes(diags: &[Diagnostic]) -> Vec<Vec<&str>> {
    diags
        .iter()
        .filter_map(|d| match &d.subject {
            Some(DiagnosticSubject::MatchScrutinee { classes }) => {
                Some(classes.iter().map(ecow::EcoString::as_str).collect())
            }
            _ => None,
        })
        .collect()
}

// --- Dnu -> UnknownSelector ------------------------------------------------

#[test]
fn bare_receiver_dnu_carries_the_selector() {
    let diags = diagnostics_for("Object subclass: D\n  m: n :: Integer => n frobnicate\n");
    assert_eq!(dnu_selectors(&diags), ["frobnicate"], "{diags:?}");
}

#[test]
fn class_side_dnu_carries_the_selector() {
    let diags = diagnostics_for("Object subclass: D\n  m => Integer frobnicate: 1\n");
    assert_eq!(dnu_selectors(&diags), ["frobnicate:"], "{diags:?}");
}

#[test]
fn single_culprit_union_dnu_carries_the_selector() {
    // `String` understands `size`, `Integer` does not: one culprit.
    let diags = diagnostics_for("Object subclass: D\n  m: x :: Integer | String => x size\n");
    assert_eq!(dnu_selectors(&diags), ["size"], "{diags:?}");
}

#[test]
fn multi_culprit_union_dnu_carries_the_selector() {
    // Neither member understands `size`: the combined-message construction.
    let diags = diagnostics_for("Object subclass: D\n  m: x :: Integer | #infinity => x size\n");
    assert_eq!(dnu_selectors(&diags), ["size"], "{diags:?}");
}

// --- spawnWith: -> StateKey --------------------------------------------------

const COUNTER: &str = "Actor subclass: Counter
  state: count :: Integer = 0
";

#[test]
fn spawn_with_unknown_key_carries_class_and_key() {
    let diags = diagnostics_for(&format!(
        "{COUNTER}\nObject subclass: D\n  m => Counter spawnWith: #{{#cnt => 1}}\n"
    ));
    assert_eq!(state_keys(&diags), [("Counter", "cnt")], "{diags:?}");
}

#[test]
fn spawn_with_value_mismatch_carries_class_and_key() {
    let diags = diagnostics_for(&format!(
        "{COUNTER}\nObject subclass: D\n  m => Counter spawnWith: #{{#count => \"x\"}}\n"
    ));
    assert_eq!(state_keys(&diags), [("Counter", "count")], "{diags:?}");
}

#[test]
fn spawn_with_union_value_mismatch_carries_class_and_key() {
    let diags = diagnostics_for(&format!(
        "{COUNTER}\nObject subclass: D\n  m: v :: String | Symbol => Counter spawnWith: #{{#count => v}}\n"
    ));
    assert_eq!(state_keys(&diags), [("Counter", "count")], "{diags:?}");
}

#[test]
fn new_value_mismatch_carries_class_and_key() {
    let diags = diagnostics_for(
        "Value subclass: Mouse\n  field: name :: String\n\n\
         Object subclass: D\n  m => Mouse new: #{#name => 5}\n",
    );
    assert_eq!(state_keys(&diags), [("Mouse", "name")], "{diags:?}");
}

#[test]
fn new_unknown_key_carries_class_and_key() {
    let diags = diagnostics_for(
        "Value subclass: Mouse\n  field: name :: String = \"\"\n\n\
         Object subclass: D\n  m => Mouse new: #{#nam => \"x\"}\n",
    );
    assert_eq!(state_keys(&diags), [("Mouse", "nam")], "{diags:?}");
}

// --- exhaustiveness -> MatchScrutinee --------------------------------------

#[test]
fn advisory_singleton_match_carries_scrutinee_classes() {
    let diags = diagnostics_for(
        "Object subclass: D\n  m: s :: #a | #b =>\n    s match: [\n      #a -> 1\n    ]\n",
    );
    assert_eq!(scrutinee_classes(&diags).len(), 1, "{diags:?}");
}

#[test]
fn asserted_singleton_match_carries_scrutinee_classes() {
    let diags = diagnostics_for(
        "Object subclass: D\n  m: s :: #a | #b =>\n    s matchExhaustive: [\n      #a -> 1\n    ]\n",
    );
    assert_eq!(scrutinee_classes(&diags).len(), 1, "{diags:?}");
}

#[test]
fn nil_or_type_match_names_every_scrutinee_class() {
    // `String | Nil` covered only by a `String` arm: the residual diagnostic
    // depends on `String` and `Nil` being leaves.
    let diags = diagnostics_for(
        "Object subclass: D\n  m: s :: String | Nil =>\n    s matchExhaustive: [\n      t :: String -> 1\n    ]\n",
    );
    let classes = scrutinee_classes(&diags);
    assert_eq!(classes.len(), 1, "{diags:?}");
    assert!(
        classes[0].contains(&"String") && classes[0].contains(&"Nil"),
        "the subject must list every scrutinee class, got {classes:?}"
    );
}

#[test]
fn unverifiable_asserted_match_carries_scrutinee_classes() {
    let diags = diagnostics_for(
        "Object subclass: D\n  m: s :: Integer =>\n    s matchExhaustive: [\n      _ -> 1\n    ]\n",
    );
    let classes = scrutinee_classes(&diags);
    assert_eq!(classes, [vec!["Integer"]], "{diags:?}");
}
