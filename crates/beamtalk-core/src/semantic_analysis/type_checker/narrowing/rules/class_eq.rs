// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `x class =:= ClassName` narrowing.
//!
//! Also handles `(x class) =:= ClassName` via a parenthesized-unwrap.

use crate::ast::{Expression, MessageSelector, WellKnownSelector};
use crate::semantic_analysis::type_checker::{DynamicReason, InferredType};

use super::super::extract::extract_variable_name;
use super::super::info::{ClassTestInfo, ClassTestKind, NarrowingInfo};
use super::NarrowingRule;

pub(super) const RULE: NarrowingRule = NarrowingRule { detect };

fn detect(receiver: &Expression) -> Option<NarrowingInfo> {
    let Expression::MessageSend {
        receiver: inner_recv,
        selector: MessageSelector::Binary(op),
        arguments,
        ..
    } = receiver
    else {
        return None;
    };
    // Deliberately narrower than the shared four-operator equality
    // set (`crate::source_analysis::is_equality_operator`) — class identity
    // narrowing only recognises strict `=:=`, not the loose `==` spelling
    // `singleton_eq.rs` also accepts, so this stays a literal
    // comparison rather than routing through that broader predicate.
    if op.as_str() != "=:=" {
        return None;
    }
    // The inner receiver should be `x class` or `(x class)`
    let class_send = match inner_recv.as_ref() {
        Expression::Parenthesized { expression, .. } => expression.as_ref(),
        other => other,
    };
    let Expression::MessageSend {
        receiver: var_expr,
        selector,
        ..
    } = class_send
    else {
        return None;
    };
    if selector.well_known() != Some(WellKnownSelector::Class) {
        return None;
    }
    let var_name = extract_variable_name(var_expr)?;
    let Some(Expression::ClassReference { name, package, .. }) = arguments.first() else {
        return None;
    };
    Some(NarrowingInfo {
        // Exact runtime-class equality — the false branch cannot be narrowed
        // via nominal-class `difference` (see `ClassTestKind`).
        class_test: Some(ClassTestInfo {
            class_name: name.name.clone(),
            package: package.as_ref().map(|p| p.name.clone()),
            kind: ClassTestKind::Exact,
        }),
        // Provisional — `refine_class_narrowing` overwrites `true_type` with
        // `intersect(current, name)` once the variable's current type is
        // known (ADR 0102 §2 group 2).
        ..NarrowingInfo::new(var_name, InferredType::Dynamic(DynamicReason::Unknown))
    })
}
