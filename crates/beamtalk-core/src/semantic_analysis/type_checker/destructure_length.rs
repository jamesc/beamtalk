// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The compile-time length check of a destructuring assignment (BT-5831).
//!
//! **DDD Context:** Semantic Analysis
//!
//! A destructuring pattern matches by exact length, the same as a `match:`
//! arm: `{a, b} := t`, `#[a, b] := xs` and `#(a, b) := xs` need exactly two
//! elements, `#(a, b, ...rest) := xs` and `#(a, b | t) := xs` at least two,
//! and `#() := xs` none. At runtime a wrong length raises
//! `#pattern_mismatch`. When the length of the right-hand side is known here,
//! a mismatch is a compile error instead:
//!
//! - a tuple, list or array literal without a spread or a cons tail;
//! - a `Tuple(A, B, ...)` type, or a union whose every member is a `Tuple`
//!   of one arity (a tuple pattern only).
//!
//! The source must be of the kind the pattern reads: a tuple pattern is
//! checked only against a tuple, a positional `#[...]`/`#(...)` pattern only
//! against a list or an array, and a cons or empty `#(...)` pattern only
//! against a list. Any other right-hand side is left to the runtime check.

use crate::ast::{Expression, Literal, Pattern};
use crate::source_analysis::{Diagnostic, Span};

use super::{InferredType, TypeChecker};

/// What the right-hand side is statically known to be, with its length.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum KnownSource {
    Tuple(usize),
    List(usize),
    Array(usize),
}

/// The length a destructuring pattern needs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Needed {
    Exactly(usize),
    AtLeast(usize),
}

impl Needed {
    fn accepts(self, len: usize) -> bool {
        match self {
            Self::Exactly(n) => len == n,
            Self::AtLeast(n) => len >= n,
        }
    }
}

/// A statically detected length mismatch (pure data; see
/// [`TypeChecker::check_destructure_length`] for the diagnostic).
#[derive(Debug, Clone, PartialEq, Eq)]
struct DestructureLengthMismatch {
    needed: Needed,
    actual: usize,
    /// The pattern is a positional `#[...]` / `#(...)` without a rest
    /// element, so a `..._` rest keeps a prefix.
    suggest_rest: bool,
}

/// The kind and length of `value` when it is a literal without a spread or
/// a cons tail, looking through parentheses.
fn literal_source(value: &Expression) -> Option<KnownSource> {
    let no_spread = |elements: &[Expression]| {
        !elements
            .iter()
            .any(|e| matches!(e, Expression::Spread { .. }))
    };
    match value {
        Expression::Parenthesized { expression, .. } => literal_source(expression),
        Expression::TupleLiteral { elements, .. } if no_spread(elements) => {
            Some(KnownSource::Tuple(elements.len()))
        }
        Expression::ArrayLiteral { elements, .. } if no_spread(elements) => {
            Some(KnownSource::Array(elements.len()))
        }
        Expression::ListLiteral {
            elements,
            tail: None,
            ..
        } if no_spread(elements) => Some(KnownSource::List(elements.len())),
        Expression::Literal(Literal::List(items), _) => Some(KnownSource::List(items.len())),
        _ => None,
    }
}

/// The arity of a `Tuple(A, B, ...)` type, or of a union whose every member
/// is a `Tuple` of that one arity.
fn tuple_type_arity(ty: &InferredType) -> Option<usize> {
    match ty {
        InferredType::Known {
            class_name,
            type_args,
            ..
        } if class_name == "Tuple" && !type_args.is_empty() => Some(type_args.len()),
        InferredType::Union { members, .. } => {
            let mut arities = members.iter().map(tuple_type_arity);
            let first = arities.next()??;
            arities.all(|a| a == Some(first)).then_some(first)
        }
        _ => None,
    }
}

/// Detect a length mismatch between a destructuring `pattern` and a
/// right-hand side `value` of type `value_ty`.
fn detect_destructure_length_mismatch(
    pattern: &Pattern,
    value: &Expression,
    value_ty: &InferredType,
) -> Option<DestructureLengthMismatch> {
    let source = literal_source(value).or_else(|| {
        tuple_type_arity(&TypeChecker::non_nil_type(value_ty)).map(KnownSource::Tuple)
    })?;
    let (needed, actual, suggest_rest) = match (pattern, source) {
        (Pattern::Tuple { elements, .. }, KnownSource::Tuple(len)) => {
            (Needed::Exactly(elements.len()), len, false)
        }
        (
            Pattern::Array { elements, rest, .. },
            KnownSource::List(len) | KnownSource::Array(len),
        ) => {
            let needed = if rest.is_some() {
                Needed::AtLeast(elements.len())
            } else {
                Needed::Exactly(elements.len())
            };
            (needed, len, rest.is_none())
        }
        (Pattern::List { elements, tail, .. }, KnownSource::List(len)) => {
            let needed = if tail.is_some() {
                Needed::AtLeast(elements.len())
            } else {
                Needed::Exactly(elements.len())
            };
            (needed, len, false)
        }
        _ => return None,
    };
    (!needed.accepts(actual)).then_some(DestructureLengthMismatch {
        needed,
        actual,
        suggest_rest,
    })
}

fn elements(n: usize) -> String {
    if n == 1 {
        "1 element".to_string()
    } else {
        format!("{n} elements")
    }
}

impl TypeChecker {
    /// Report a destructuring assignment whose pattern length cannot match
    /// its statically known right-hand side (BT-5831). A hard error: the
    /// assignment would always raise `#pattern_mismatch`.
    pub(super) fn check_destructure_length(
        &mut self,
        pattern: &Pattern,
        value: &Expression,
        value_ty: &InferredType,
        span: Span,
    ) {
        let Some(mismatch) = detect_destructure_length_mismatch(pattern, value, value_ty) else {
            return;
        };
        let needed = match mismatch.needed {
            Needed::Exactly(n) => format!("exactly {}", elements(n)),
            Needed::AtLeast(n) => format!("at least {}", elements(n)),
        };
        let mut diagnostic = Diagnostic::error(
            format!(
                "Destructuring pattern needs {needed}, but the value has {}",
                mismatch.actual
            ),
            span,
        );
        if mismatch.suggest_rest {
            diagnostic = diagnostic.with_hint(
                "A destructuring pattern matches by exact length, like a `match:` arm. \
                 End the pattern with `..._` to ignore the remaining elements, or \
                 `...rest` to bind them",
            );
        }
        self.diagnostics.push(diagnostic);
    }
}
