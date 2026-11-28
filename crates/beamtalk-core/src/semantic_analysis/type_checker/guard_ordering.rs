// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `match:` guard-ordering warning (BT-5362).
//!
//! **DDD Context:** Semantic Analysis
//!
//! An ordering `when:` guard (`<`, `>`, `<=`, `>=`) orders only two numbers,
//! two `String`s or two `Symbol`s (BT-5355, `kind_checked_ordering` in the
//! code generator). A guard cannot send a message, so any other operand makes
//! the arm fall through: a type with its own `<` (`Duration`, `DateTime`, a
//! user `Value`) is never asked, and `nil` / `Boolean` never order at all.
//! The arm silently never matches, so the checker says so.
//!
//! The warning fires when an operand's static type is known and **no value of
//! that type can be a number, `String` or `Symbol`**: a class that is neither
//! one of those, a subclass of one (`Character` and `Float` are `Number`s),
//! nor one of their ancestors (an `Object` or `Magnitude` operand may hold a
//! number). A union fires only when every member is such a class. `Dynamic`,
//! `Never` and every other shape stay silent (ADR 0100 Rule 1).

use ecow::EcoString;

use crate::ast::{Expression, MessageSelector};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

use super::{InferredType, TypeChecker};

/// The classes whose instances an ordering guard can order (BT-5355). A
/// `Character` is an `Integer` codepoint, so `Number` covers it.
const ORDERABLE_ROOTS: [&str; 3] = ["Number", "String", "Symbol"];

/// Whether `op` is an ordering comparison.
fn is_ordering_op(op: &str) -> bool {
    matches!(op, "<" | ">" | "<=" | ">=")
}

/// Whether some value of class `name` may be a number, `String` or `Symbol`.
fn class_may_be_orderable(name: &str, hierarchy: &ClassHierarchy) -> bool {
    ORDERABLE_ROOTS
        .iter()
        .any(|root| hierarchy.is_subclass_of(name, root) || hierarchy.is_subclass_of(root, name))
}

/// The display name of `ty` when no value of it can be ordered by a guard,
/// else `None` (the operand is orderable, partly orderable or unknown).
fn unorderable_display(ty: &InferredType, hierarchy: &ClassHierarchy) -> Option<EcoString> {
    match ty {
        InferredType::Known { class_name, .. } => {
            (!class_may_be_orderable(class_name, hierarchy)).then(|| ty.display_for_diagnostic())?
        }
        InferredType::Union { members, .. } => members
            .iter()
            .all(|m| {
                matches!(m, InferredType::Known { class_name, .. }
                    if !class_may_be_orderable(class_name, hierarchy))
            })
            .then(|| ty.display_for_diagnostic())?,
        _ => None,
    }
}

impl TypeChecker {
    /// BT-5362: warn on each ordering comparison in an arm `guard` whose
    /// operand type no ordering guard can order. Reads the operand types the
    /// guard's inference just recorded, so it runs after `infer_expr(guard)`.
    pub(super) fn check_guard_ordering(&mut self, guard: &Expression, hierarchy: &ClassHierarchy) {
        match guard {
            Expression::Parenthesized { expression, .. } => {
                self.check_guard_ordering(expression, hierarchy);
            }
            Expression::MessageSend {
                receiver,
                selector: MessageSelector::Binary(op),
                arguments,
                ..
            } => {
                self.check_guard_ordering(receiver, hierarchy);
                for arg in arguments {
                    self.check_guard_ordering(arg, hierarchy);
                }
                if !is_ordering_op(op) {
                    return;
                }
                for operand in std::iter::once(receiver.as_ref()).chain(arguments) {
                    let Some(ty) = self.type_map.get(operand.span()) else {
                        continue;
                    };
                    let Some(display) = unorderable_display(ty, hierarchy) else {
                        continue;
                    };
                    self.diagnostics.push(
                        Diagnostic::warning(
                            format!(
                                "this `{op}` guard never matches: a `when:` guard orders only \
                                 two numbers, two Strings or two Symbols, and this operand is \
                                 `{display}`"
                            ),
                            operand.span(),
                        )
                        .with_hint(
                            "A guard cannot send a message, so the arm falls through. \
                             Compare in the arm body instead."
                                .to_string(),
                        )
                        .with_category(DiagnosticCategory::Type),
                    );
                    // One warning per comparison is enough.
                    break;
                }
            }
            _ => {}
        }
    }
}
