// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0116: the one operator → reflected-selector table, and the one rule
//! for the result type of a message between two numbers ([`NumberResult`]).
//!
//! **DDD Context:** Semantic Analysis
//!
//! A number-on-the-left send `n <op> x` whose right operand is not a number
//! falls back to the reflected method `x <name>FromNumber: n`, sent to the
//! *right* operand with the *left* operand as its argument (ADR 0116
//! § Reflected method protocol). Codegen emits that fallback and the type
//! checker reasons about it, so the map lives here, below both
//! (`docs/development/architecture-principles.md` § Duplication & the
//! Shared-Leaf-Module Pattern). Callers read the operator sets and
//! selectors from here rather than spelling them out.

/// Which family a reflected operator is in. Callers pick the runtime entry
/// point from it: arithmetic falls back through
/// `beamtalk_message_dispatch:send_number_coercion/4`, ordering through
/// `send_number_comparison/4` (ADR 0116 § Addendum).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OperatorFamily {
    /// `+ - * /`.
    Arithmetic,
    /// `< <= > >=`.
    Ordering,
}

impl OperatorFamily {
    /// The family of `op`, or `None` when `op` has no reflected selector.
    #[must_use]
    pub fn of(op: &str) -> Option<Self> {
        reflected_operator(op).map(|r| r.family)
    }
}

/// An operator's number-on-the-left fallback: its family and the reflected
/// selector sent to the right operand.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ReflectedOperator {
    /// Arithmetic or ordering.
    pub family: OperatorFamily,
    /// The reflected keyword selector, e.g. `plusFromNumber:`.
    pub selector: &'static str,
}

/// The table: every operator with a number-on-the-left reflected selector.
const REFLECTED_OPERATORS: [(&str, ReflectedOperator); 8] = [
    ("+", arithmetic("plusFromNumber:")),
    ("-", arithmetic("minusFromNumber:")),
    ("*", arithmetic("timesFromNumber:")),
    ("/", arithmetic("divFromNumber:")),
    ("<", ordering("lessThanFromNumber:")),
    ("<=", ordering("lessOrEqualFromNumber:")),
    (">", ordering("greaterThanFromNumber:")),
    (">=", ordering("greaterOrEqualFromNumber:")),
];

const fn arithmetic(selector: &'static str) -> ReflectedOperator {
    ReflectedOperator {
        family: OperatorFamily::Arithmetic,
        selector,
    }
}

const fn ordering(selector: &'static str) -> ReflectedOperator {
    ReflectedOperator {
        family: OperatorFamily::Ordering,
        selector,
    }
}

/// The reflected selector and family for `op`, or `None` for any operator
/// outside `+ - * / < <= > >=` (`%`, `**`, `=:=`, keyword selectors, …).
#[must_use]
pub fn reflected_operator(op: &str) -> Option<ReflectedOperator> {
    REFLECTED_OPERATORS
        .iter()
        .find(|(name, _)| *name == op)
        .map(|(_, reflected)| *reflected)
}

/// How the result of a message between two numbers follows from the operands.
///
/// A declared return type cannot depend on the argument, so `Integer>>+` says
/// `Integer` and `Number>>max:` says `Number` for every argument. This is the
/// rule the type checker applies on top of those declarations (BT-6847).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NumberResult {
    /// The result is computed from both operands (`+ - * /`): the declared
    /// type, widened by the argument's. A `Float` operand makes it a `Float`,
    /// and it is an `Integer` only when both are.
    Widened,
    /// The result *is* one of the operands (`min:`, `max:`): either's type.
    OneOfOperands,
}

/// The messages `Number` builds on an ordering operator that answer one of
/// their operands, next to the operator that decides which.
const SELECTIONS: [(&str, &str); 2] = [("min:", "<"), ("max:", ">")];

/// Whether a number may run an operator of its argument's class to answer
/// `selector`: a reflected operator, or `min:`/`max:`, which are built on one.
/// `%` and `**` never do.
#[must_use]
pub fn may_run_argument_operator(selector: &str) -> bool {
    OperatorFamily::of(selector).is_some() || SELECTIONS.iter().any(|(name, _)| *name == selector)
}

impl NumberResult {
    /// The rule for `selector`, or `None` when its declared type stands.
    #[must_use]
    pub fn of(selector: &str) -> Option<Self> {
        if OperatorFamily::of(selector) == Some(OperatorFamily::Arithmetic) {
            Some(Self::Widened)
        } else if SELECTIONS.iter().any(|(name, _)| *name == selector) {
            Some(Self::OneOfOperands)
        } else {
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_entry_maps_to_its_selector_and_family() {
        use OperatorFamily::{Arithmetic, Ordering};
        for (op, selector, family) in [
            ("+", "plusFromNumber:", Arithmetic),
            ("-", "minusFromNumber:", Arithmetic),
            ("*", "timesFromNumber:", Arithmetic),
            ("/", "divFromNumber:", Arithmetic),
            ("<", "lessThanFromNumber:", Ordering),
            ("<=", "lessOrEqualFromNumber:", Ordering),
            (">", "greaterThanFromNumber:", Ordering),
            (">=", "greaterOrEqualFromNumber:", Ordering),
        ] {
            assert_eq!(
                reflected_operator(op),
                Some(ReflectedOperator { family, selector }),
                "operator {op}"
            );
            assert_eq!(OperatorFamily::of(op), Some(family), "operator {op}");
        }
    }

    #[test]
    fn other_operators_have_no_entry() {
        for op in ["%", "**", "=:=", "==", "~=", ",", "at:", ""] {
            assert_eq!(reflected_operator(op), None, "operator {op:?}");
            assert_eq!(OperatorFamily::of(op), None, "operator {op:?}");
        }
    }

    #[test]
    fn only_reflected_operators_and_selections_reach_the_argument() {
        for selector in ["+", "-", "*", "/", "<", "<=", ">", ">=", "min:", "max:"] {
            assert!(may_run_argument_operator(selector), "{selector}");
        }
        for selector in ["%", "**", "=:=", "raisedTo:", "abs"] {
            assert!(!may_run_argument_operator(selector), "{selector}");
        }
    }

    #[test]
    fn number_result_covers_arithmetic_and_selections_only() {
        for op in ["+", "-", "*", "/"] {
            assert_eq!(NumberResult::of(op), Some(NumberResult::Widened), "{op}");
        }
        for (selector, decided_by) in SELECTIONS {
            assert_eq!(
                NumberResult::of(selector),
                Some(NumberResult::OneOfOperands),
                "{selector}"
            );
            assert_eq!(
                OperatorFamily::of(decided_by),
                Some(OperatorFamily::Ordering),
                "{selector}"
            );
        }
        for selector in ["<", "%", "**", "raisedTo:", "=:=", "abs", ""] {
            assert_eq!(NumberResult::of(selector), None, "{selector}");
        }
    }
}
