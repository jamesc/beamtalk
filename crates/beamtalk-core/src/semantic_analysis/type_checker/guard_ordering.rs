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
//! number). A name that is not a nominal class (a singleton `#sym`, a
//! protocol, a type variable) is never flagged. A union fires only when every member is such a class. `Dynamic`,
//! `Never` and every other shape stay silent (ADR 0100 Rule 1).

use ecow::EcoString;

use crate::ast::{Expression, MessageSelector};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};

use super::{InferredType, TypeChecker};

/// The classes whose instances an ordering guard can order (BT-5355). A
/// `Character` is an `Integer` codepoint, so `Number` covers it.
///
/// Kept in step with the code generator's `OrderingKind` by
/// `guard_orderable_roots_match_ordering_kind` in `beamtalk-codegen`.
pub const GUARD_ORDERABLE_ROOTS: [&str; 3] = ["Number", "String", "Symbol"];

/// Whether `op` is an ordering comparison.
fn is_ordering_op(op: &str) -> bool {
    matches!(op, "<" | ">" | "<=" | ">=")
}

/// Whether some value of class `name` may be a number, `String` or `Symbol`.
fn class_may_be_orderable(name: &str, hierarchy: &ClassHierarchy) -> bool {
    // Not a nominal class: a singleton Symbol type (`#b`), a protocol
    // (`Comparable`) or a type variable. Any of them may hold an orderable
    // value, so stay silent.
    if !hierarchy.has_class(name) || hierarchy.is_protocol_class(name) {
        return true;
    }
    GUARD_ORDERABLE_ROOTS
        .iter()
        .any(|root| hierarchy.is_subclass_of(name, root) || hierarchy.is_subclass_of(root, name))
}

/// The display name of `ty` when no value of it can be ordered by a guard,
/// else `None` (the operand is orderable, partly orderable or unknown).
fn unorderable_display(ty: &InferredType, hierarchy: &ClassHierarchy) -> Option<EcoString> {
    match ty.without_exclusion() {
        InferredType::Known { class_name, .. } => {
            (!class_may_be_orderable(class_name, hierarchy)).then(|| ty.display_for_diagnostic())?
        }
        InferredType::Union { members, .. } => members
            .iter()
            .all(|m| {
                matches!(m.without_exclusion(), InferredType::Known { class_name, .. }
                    if !class_may_be_orderable(class_name, hierarchy))
            })
            .then(|| ty.display_for_diagnostic())?,
        _ => None,
    }
}

/// The orderable root a single known class belongs to (`Number`, `String` or
/// `Symbol`), or `None` for any other type (a union, an ancestor like
/// `Object`, a non-class name).
fn definite_kind(ty: &InferredType, hierarchy: &ClassHierarchy) -> Option<&'static str> {
    let InferredType::Known { class_name, .. } = ty.without_exclusion() else {
        return None;
    };
    GUARD_ORDERABLE_ROOTS
        .into_iter()
        .find(|root| hierarchy.is_subclass_of(class_name, root))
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
                    return;
                }
                // Both operands are orderable but of different kinds
                // (`Integer < String`): codegen lowers that to `false`.
                let kinds: Vec<_> = std::iter::once(receiver.as_ref())
                    .chain(arguments)
                    .filter_map(|e| self.type_map.get(e.span()))
                    .map(|ty| definite_kind(ty, hierarchy))
                    .collect();
                if let [Some(l), Some(r)] = kinds[..]
                    && l != r
                {
                    self.diagnostics.push(
                        Diagnostic::warning(
                            format!(
                                "this `{op}` guard never matches: a `when:` guard orders a {l} \
                                 only against a {l}, and the other operand is a {r}"
                            ),
                            guard.span(),
                        )
                        .with_hint(
                            "A guard cannot send a message, so the arm falls through. \
                             Compare in the arm body instead."
                                .to_string(),
                        )
                        .with_category(DiagnosticCategory::Type),
                    );
                }
            }
            _ => {}
        }
    }
}
