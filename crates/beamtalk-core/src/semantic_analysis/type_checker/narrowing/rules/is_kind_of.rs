// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `x isKindOf: ClassName` narrowing.

use crate::ast::{Expression, WellKnownSelector};
use crate::semantic_analysis::type_checker::{DynamicReason, InferredType};

use super::super::extract::extract_variable_name;
use super::super::info::{ClassTestInfo, ClassTestKind, NarrowingInfo};
use super::NarrowingRule;

pub(super) const RULE: NarrowingRule = NarrowingRule { detect };

fn detect(receiver: &Expression) -> Option<NarrowingInfo> {
    let Expression::MessageSend {
        receiver: inner_recv,
        selector,
        arguments,
        ..
    } = receiver
    else {
        return None;
    };
    if selector.well_known() != Some(WellKnownSelector::IsKindOf) {
        return None;
    }
    let var_name = extract_variable_name(inner_recv)?;
    let Some(Expression::ClassReference { name, package, .. }) = arguments.first() else {
        return None;
    };
    Some(NarrowingInfo {
        // Subclass-inclusive — the false branch narrows via nominal-class
        // `difference` (see `ClassTestKind`).
        class_test: Some(ClassTestInfo {
            class_name: name.name.clone(),
            package: package.as_ref().map(|p| p.name.clone()),
            kind: ClassTestKind::KindOf,
        }),
        // Provisional — `refine_class_narrowing` overwrites `true_type` with
        // `intersect(current, name)` once the variable's current type is
        // known (ADR 0102 §2 group 2).
        ..NarrowingInfo::new(var_name, InferredType::Dynamic(DynamicReason::Unknown))
    })
}
