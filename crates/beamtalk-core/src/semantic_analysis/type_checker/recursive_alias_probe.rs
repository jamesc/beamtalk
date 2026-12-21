// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A test-only probe for the ADR 0164 phase-3 property test (§4): runs every
//! judgement that reads an alias reference over the aliases of a generated
//! graph, so the test can check that each ends and stays within its computed
//! bound.

use ecow::EcoString;

use super::assignability::{Mode, assignable_in};
use super::sendability::tier_of_recording;
use super::type_resolver::{AliasDeps, SubstitutionMap, resolve_declared_type_in_with_alias_deps};
use super::{InferredType, TypeCx, TypeProvenance, TypeStringContext};
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::source_analysis::Span;

/// What [`probe`] saw.
#[derive(Debug)]
pub(crate) struct Probe {
    /// How many of the named aliases resolved to a lazy reference.
    pub(crate) references: usize,
    /// Whether some query ran past its computed bound (ADR 0164 §4).
    pub(crate) exceeded: bool,
}

/// Resolves each alias of `names` known to `registry`, then runs
/// `head_normal`, `assignable` (both modes, both ways, between every pair and
/// against a few classes), `intersect`, `difference`, display and sendability
/// over the results.
pub(crate) fn probe(registry: &AliasRegistry, names: &[&str]) -> Probe {
    let hierarchy = ClassHierarchy::with_builtins();
    let cx = TypeCx::new(&hierarchy, None).with_aliases(Some(registry));
    let mut types: Vec<InferredType> = names
        .iter()
        .filter(|name| registry.has_alias(name))
        .map(|name| {
            resolve_declared_type_in_with_alias_deps(
                &DeclaredType::simple(*name),
                &SubstitutionMap::new(),
                None,
                Some(registry),
                TypeStringContext::Declared,
                Some(&hierarchy),
            )
            .0
        })
        .collect();
    let references = types
        .iter()
        .filter(|t| matches!(t, InferredType::AliasRef { .. }))
        .count();
    let wrapped: Vec<InferredType> = types
        .iter()
        .flat_map(|t| {
            [
                InferredType::Known {
                    class_name: EcoString::from("List"),
                    type_args: vec![t.clone()],
                    provenance: TypeProvenance::Inferred(Span::default()),
                },
                InferredType::union_of(&[t.clone(), InferredType::known("UndefinedObject")]),
            ]
        })
        .collect();
    types.extend(wrapped);
    types.extend([
        InferredType::known("Integer"),
        InferredType::known("String"),
        InferredType::Known {
            class_name: EcoString::from("List"),
            type_args: vec![InferredType::known("Integer")],
            provenance: TypeProvenance::Inferred(Span::default()),
        },
    ]);
    let deps = AliasDeps::default();
    for a in &types {
        let _ = cx.head_normal(a);
        let _ = a.display_name();
        let _ = a.display_for_diagnostic();
        let _ = tier_of_recording(a, &hierarchy, Some(registry), &deps);
        for b in &types {
            for mode in [Mode::Lenient, Mode::Strict] {
                let _ = assignable_in(a, b, &cx, mode);
            }
            let provenance = TypeProvenance::Inferred(Span::default());
            let _ = InferredType::intersect(a, b, provenance.clone(), &cx);
            let _ = InferredType::difference(a, b, provenance, &cx);
        }
    }
    Probe {
        references,
        exceeded: cx.unfold_memo().exceeded(),
    }
}
