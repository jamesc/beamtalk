// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The walks over declared aliases enter each alias a bounded number of times,
//! however many paths lead to it.
//!
//! The aliases of every test form a chain in which each level names both
//! aliases of the level below, so there are `2^level` paths to the bottom and
//! only two aliases per level. The limits count steps, not time
//! ([`walk_steps::within`]).

use super::super::type_resolver::{SubstitutionMap, resolve_declared_type_in_with_alias_deps};
use super::super::{TypeChecker, TypeCx, TypeStringContext};
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::walk_steps::within;

const LEVELS: usize = 40;

/// `A0` and `B0` as given, then `A1`, `B1`, …, each `A{i-1} <op> B{i-1}`, and
/// `Top` for the last level.
fn chain(a0: &str, b0: &str, op: &str, levels: usize) -> AliasRegistry {
    let mut registry = AliasRegistry::new();
    let mut declare = |name: &str, body: &str| {
        registry.register_test_alias(
            AliasRegistry::from_source_text(&format!("type {name} = {body}")).expect("an alias"),
        );
    };
    declare("A0", a0);
    declare("B0", b0);
    for i in 1..levels {
        let below = format!("A{0} {op} B{0}", i - 1);
        declare(&format!("A{i}"), &below);
        declare(&format!("B{i}"), &below);
    }
    declare("Top", &format!("A{0} {op} B{0}", levels - 1));
    registry
}

fn checker(registry: AliasRegistry) -> TypeChecker {
    let mut checker = TypeChecker::new();
    checker.set_alias_registry(std::sync::Arc::new(registry));
    checker
}

#[test]
fn spelled_operator_expands_each_alias_once() {
    let top = DeclaredType::simple("Top");
    let mut plain = checker(chain("Integer", "String", "|", LEVELS));
    assert_eq!(
        within(2 * LEVELS + 1, || plain.spelled_operator(&top)),
        None
    );

    // The expansion is flat, so it doesn't double in size per level either.
    let mut operators = checker(chain(r"Symbol \ #a", "String", "|", LEVELS));
    let operator = within(2 * LEVELS + 1, || operators.spelled_operator(&top));
    let Some(DeclaredType::Union(members)) = operator else {
        panic!("{operator:?}");
    };
    let members: Vec<String> = members.iter().map(ToString::to_string).collect();
    assert_eq!(members, [r"Symbol \ #a", "B0"]);
}

#[test]
fn union_operand_of_an_intersection_is_looked_for_once_per_alias() {
    let top = DeclaredType::simple("Top");
    // Each alias is asked about as a parameter's type and as an operand.
    let limit = 2 * (2 * LEVELS + 1);
    let mut none = checker(chain("Printable", "Comparable", "&", LEVELS));
    assert!(!within(limit, || none.intersection_has_union_operand(&top)));
    let mut last = checker(chain("Printable", "Integer | String", "&", LEVELS));
    assert!(within(limit, || last.intersection_has_union_operand(&top)));
}

#[test]
fn protocol_operands_are_collected_once_per_alias() {
    let hierarchy = ClassHierarchy::with_builtins();
    let mut checker = checker(chain("Printable", "Comparable", "&", LEVELS));
    let operands = within(2 * LEVELS + 1, || {
        checker.protocol_operands(
            &DeclaredType::simple("Top"),
            &hierarchy,
            &ProtocolRegistry::new(),
        )
    });
    // No protocol is registered: only the number of steps is of interest.
    assert!(operands.is_empty(), "{operands:?}");
}

#[test]
fn structural_expansion_expands_each_alias_once_per_depth() {
    // Every level names ten aliases of the level below, so the depth bound
    // alone would let ten million expansions through.
    let mut registry = AliasRegistry::new();
    let mut declare = |name: String, body: &str| {
        registry.register_test_alias(
            AliasRegistry::from_source_text(&format!("type {name} = {body}")).expect("an alias"),
        );
    };
    for level in 0..7_usize {
        let below: Vec<String> = (0..10)
            .map(|i| format!("L{}N{i}", level.saturating_sub(1)))
            .collect();
        for i in 0..10 {
            let body = if level == 0 {
                format!("C{i}")
            } else {
                below.join(" | ")
            };
            declare(format!("L{level}N{i}"), &body);
        }
    }
    let expanded = within(70, || {
        registry.expand_structural(&DeclaredType::simple("L6N0"), &|_| false, &mut |_| {})
    });
    let classes: Vec<String> = (0..10).map(|i| format!("C{i}")).collect();
    assert_eq!(expanded.to_string(), classes.join(" | "));
}

#[test]
fn head_normal_unfolds_each_reference_once() {
    // A recursive group: the bottom of the chain leads back to its top.
    let registry = chain("Integer", "List(Top)", "|", LEVELS);
    let hierarchy = ClassHierarchy::with_builtins();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(&registry));
    let (top, _) = resolve_declared_type_in_with_alias_deps(
        &DeclaredType::simple("Top"),
        &SubstitutionMap::new(),
        None,
        Some(&registry),
        TypeStringContext::Declared,
        Some(&hierarchy),
    );
    assert!(matches!(top, InferredType::AliasRef { .. }), "{top:?}");
    let normal = within(2 * LEVELS + 1, || cx.head_normal(&top));
    assert_eq!(normal.display_name(), "Integer | List(Top)");
    assert!(!cx.unfold_memo().exceeded());
}
