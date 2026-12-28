// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Utilities for extracting narrowable variable names from expressions.
//!
//! Narrowing rules need to lift a stable key out of the expression under the
//! type test so that the refinement can be stored in `TypeEnv` keyed by that
//! key, using a
//! typed [`EnvKey`] — the shape of the refinement is visible in the type
//! system rather than buried in a `"self.field"` string prefix.
//!
//! Extracted from `inference.rs`.
//!
//! These helpers deliberately do **not** use
//! [`crate::ast::visitor`]. They are shape destructors — "peel parens, then
//! match one specific shape and return" — not structural walkers; feeding
//! them through a recursive visitor would obscure their intent and change
//! their soundness story (both callers want to reject anything that isn't
//! exactly `Identifier` or `self.<field>`, not "contains an identifier
//! somewhere").

use crate::ast::Expression;
use crate::semantic_analysis::type_checker::EnvKey;

/// Extract a [`EnvKey`] naming the variable under a type test.
///
/// Supports identifiers, parenthesized identifiers, and `self.<field>`
/// access. Returns `None` for any other shape — narrowing only
/// applies to bindings the env can key.
pub(crate) fn extract_variable_name(expr: &Expression) -> Option<EnvKey> {
    match expr {
        Expression::Identifier(ident) => Some(EnvKey::local(ident.name.clone())),
        Expression::Parenthesized { expression, .. } => extract_variable_name(expression),
        // `self.<field>` — the binding lives in the narrowing
        // overlay, not on the class hierarchy.
        Expression::FieldAccess {
            receiver, field, ..
        } => {
            if receiver.is_self() {
                return Some(EnvKey::self_field(field.name.clone()));
            }
            None
        }
        _ => None,
    }
}

/// The variable whose value a type test reads: [`extract_variable_name`], or
/// the target of an assignment that is itself the tested expression
/// (`(line := self next) notNil`, BT-7336). An assignment answers what it
/// just stored, so the test is one of the variable too. Every narrowing rule
/// reads its operand through this. `expr` must be a send operand, whose
/// parentheses `ast::normalize` has already peeled.
pub(crate) fn tested_variable(expr: &Expression) -> Option<EnvKey> {
    match expr {
        Expression::Assignment { target, .. } => extract_variable_name(target),
        other => extract_variable_name(other),
    }
}
