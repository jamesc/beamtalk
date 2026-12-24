// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Keeping the pairs judged `true` for as long as their assumptions stand
//! (ADR 0164 §4, amendment of BT-7109) never changes an answer: over random
//! groups of recursive aliases, every pair is judged as by the plain
//! algorithm, which forgets each `true` when it leaves the pair.

use std::cell::Cell;

use proptest::prelude::*;
use proptest::test_runner::TestRunner;

use super::super::assignability::{Mode, assignable_in};
use super::super::type_resolver::{SubstitutionMap, resolve_declared_type_in_with_alias_deps};
use super::super::{TypeChecker, TypeCx, TypeStringContext};
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::test_helpers::test_support::proptest_config_default;

const NAMES: [&str; 3] = ["A0", "A1", "A2"];

/// What a constructor holds: a class, an alias, or a union of two of them.
fn operand() -> impl Strategy<Value = String> {
    let leaf = prop_oneof![
        1 => prop::sample::select(vec!["Integer", "String", "Number"]),
        4 => prop::sample::select(NAMES.to_vec()),
    ];
    prop_oneof![
        3 => leaf.clone().prop_map(str::to_string),
        1 => (leaf.clone(), leaf).prop_map(|(a, b)| format!("{a} | {b}")),
    ]
}

/// One member of an alias's union. An alias is named only inside a
/// constructor, so every group is guarded (ADR 0164 §3a).
fn member() -> impl Strategy<Value = String> {
    prop_oneof![
        2 => prop::sample::select(vec!["Integer", "String", "Nil", "Number"])
            .prop_map(str::to_string),
        3 => operand().prop_map(|a| format!("List({a})")),
        2 => (operand(), operand()).prop_map(|(a, b)| format!("Tuple({a}, {b})")),
        1 => (operand(), operand()).prop_map(|(a, b)| format!("Block({a}, {b})")),
        1 => (operand(), operand()).prop_map(|(a, b)| format!("#{{#k => {a}, #l => {b}}}")),
    ]
}

/// The declarations of a group: one right-hand side for each of [`NAMES`].
fn group() -> impl Strategy<Value = Vec<String>> {
    let body = prop::collection::vec(member(), 1..=3).prop_map(|members| members.join(" | "));
    prop::collection::vec(body, NAMES.len())
}

/// The verdict of each judgement on each ordered pair of the group's aliases,
/// each in a query of its own.
fn verdicts(registry: &AliasRegistry, hierarchy: &ClassHierarchy, path_only: bool) -> Vec<bool> {
    let cx = TypeCx::new(hierarchy, None).with_aliases(Some(registry));
    if path_only {
        cx.unfold_memo().set_path_only();
    }
    let types = NAMES.map(|name| {
        resolve_declared_type_in_with_alias_deps(
            &DeclaredType::simple(name),
            &SubstitutionMap::new(),
            None,
            Some(registry),
            TypeStringContext::Declared,
            Some(hierarchy),
        )
        .0
    });
    let mut verdicts = Vec::new();
    for actual in &types {
        for expected in &types {
            for mode in [Mode::Lenient, Mode::Strict] {
                verdicts.push(assignable_in(actual, expected, &cx, mode));
            }
            verdicts.push(TypeChecker::shape_assignable(actual, expected, &cx).is_ok());
        }
    }
    assert!(!cx.unfold_memo().exceeded());
    verdicts
}

#[test]
fn a_kept_true_answers_as_the_plain_algorithm_does() {
    let hierarchy = ClassHierarchy::with_builtins();
    // The verdicts seen between different aliases, so that the test cannot
    // pass by judging only one kind of pair.
    let (fits, misfits) = (Cell::new(0_usize), Cell::new(0_usize));
    let config = proptest_config_default();
    let cases = config.cases as usize;
    TestRunner::new(config)
        .run(&group(), |bodies| {
            let mut registry = AliasRegistry::new();
            for (name, body) in NAMES.iter().zip(&bodies) {
                registry.register_test_alias(
                    AliasRegistry::from_source_text(&format!("type {name} = {body}"))
                        .expect("an alias"),
                );
            }
            let kept = verdicts(&registry, &hierarchy, false);
            prop_assert_eq!(&kept, &verdicts(&registry, &hierarchy, true));
            let fitting = kept.iter().filter(|fit| **fit).count();
            // An alias always fits itself: three judgements for each.
            fits.set(fits.get() + fitting - 3 * NAMES.len());
            misfits.set(misfits.get() + kept.len() - fitting);
            Ok(())
        })
        .unwrap_or_else(|failure| panic!("{failure}"));
    assert!(fits.get() > cases / 4, "{} fitting pairs", fits.get());
    assert!(misfits.get() > cases, "{} misfits", misfits.get());
}
