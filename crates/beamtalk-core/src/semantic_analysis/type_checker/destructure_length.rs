// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The compile-time shape check of a destructuring assignment (BT-5831,
//! BT-5843).
//!
//! **DDD Context:** Semantic Analysis
//!
//! A destructuring pattern matches by kind and exact length, the same as a
//! `match:` arm. A tuple pattern (`{a, b} := t`) reads a Tuple; a positional
//! pattern (`#[a, b] := xs`, `#(a, b) := xs`) reads a List or an Array; a
//! cons or empty pattern (`#(h | t) := xs`, `#() := xs`) reads a List. A
//! pattern needs exactly as many elements as it names; one that ends in
//! `...rest` or a `| tail` needs at least that many. At runtime a mismatch
//! raises `#pattern_mismatch`. When the right-hand side is known here, a
//! mismatch is a compile error instead.
//!
//! What is known:
//!
//! - a tuple, list or array literal without a spread or a cons tail: its
//!   kind and length;
//! - a `Tuple(A, B, ...)` type, or a union whose every member is a `Tuple`
//!   of one arity: kind and length;
//! - a `Tuple`, `List` or `Array` type, or a union whose every member is of
//!   one of those kinds: the kind only (BT-5843).
//!
//! The kind is checked first: a value of a kind the pattern does not read
//! is reported whatever its length. Any other right-hand side (`Object`,
//! `Dynamic`, a union of kinds, an unrelated class) is left to the runtime
//! check.

use crate::ast::{Expression, Literal, Pattern};
use crate::source_analysis::{Diagnostic, Span};

use super::{InferredType, TypeChecker};

/// The kind of a sequence-like value a destructuring pattern can read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    Tuple,
    List,
    Array,
}

impl Kind {
    fn of_class(class_name: &str) -> Option<Self> {
        match class_name {
            "Tuple" => Some(Self::Tuple),
            "List" => Some(Self::List),
            "Array" => Some(Self::Array),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Tuple => "a Tuple",
            Self::List => "a List",
            Self::Array => "an Array",
        }
    }
}

/// What the right-hand side is statically known to be: its kind, and its
/// length when that is known too.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct KnownSource {
    kind: Kind,
    len: Option<usize>,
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

/// What a destructuring pattern reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct PatternShape {
    /// The kinds it accepts.
    kinds: &'static [Kind],
    /// How it is described in a kind mismatch.
    reads: &'static str,
    needed: Needed,
    /// A positional pattern without a rest element: `..._` keeps a prefix.
    positional_without_rest: bool,
}

fn pattern_shape(pattern: &Pattern) -> Option<PatternShape> {
    let needed = |count: usize, open: bool| {
        if open {
            Needed::AtLeast(count)
        } else {
            Needed::Exactly(count)
        }
    };
    match pattern {
        Pattern::Tuple { elements, .. } => Some(PatternShape {
            kinds: &[Kind::Tuple],
            reads: "a Tuple",
            needed: Needed::Exactly(elements.len()),
            positional_without_rest: false,
        }),
        Pattern::Array { elements, rest, .. } => Some(PatternShape {
            kinds: &[Kind::List, Kind::Array],
            reads: "a List or an Array",
            needed: needed(elements.len(), rest.is_some()),
            positional_without_rest: rest.is_none(),
        }),
        Pattern::List { elements, tail, .. } => Some(PatternShape {
            kinds: &[Kind::List],
            reads: "a List",
            needed: needed(elements.len(), tail.is_some()),
            positional_without_rest: false,
        }),
        _ => None,
    }
}

/// A statically detected mismatch (pure data; see
/// [`TypeChecker::check_destructure_length`] for the diagnostic).
#[derive(Debug, Clone, PartialEq, Eq)]
enum DestructureMismatch {
    /// The value is of a kind the pattern does not read (BT-5843).
    Kind {
        reads: &'static str,
        pattern_kinds: &'static [Kind],
        actual: Kind,
    },
    /// The value has the wrong number of elements (BT-5831).
    Length {
        needed: Needed,
        actual: usize,
        /// The pattern is a positional `#[...]` / `#(...)` without a rest
        /// element and the value is longer, so a `..._` rest keeps a prefix.
        suggest_rest: bool,
    },
}

/// The kind and length of `value` when it is a literal without a spread or
/// a cons tail, looking through parentheses.
fn literal_source(value: &Expression) -> Option<KnownSource> {
    let no_spread = |elements: &[Expression]| {
        !elements
            .iter()
            .any(|e| matches!(e, Expression::Spread { .. }))
    };
    let known = |kind, len| {
        Some(KnownSource {
            kind,
            len: Some(len),
        })
    };
    match value {
        Expression::Parenthesized { expression, .. } => literal_source(expression),
        Expression::TupleLiteral { elements, .. } if no_spread(elements) => {
            known(Kind::Tuple, elements.len())
        }
        Expression::ArrayLiteral { elements, .. } if no_spread(elements) => {
            known(Kind::Array, elements.len())
        }
        Expression::ListLiteral {
            elements,
            tail: None,
            ..
        } if no_spread(elements) => known(Kind::List, elements.len()),
        Expression::Literal(Literal::List(items), _) => known(Kind::List, items.len()),
        _ => None,
    }
}

/// The kind of a `Tuple`, `List` or `Array` type, or of a union whose
/// every member is of that one kind.
fn type_kind(ty: &InferredType) -> Option<Kind> {
    match ty {
        InferredType::Known { class_name, .. } => Kind::of_class(class_name),
        InferredType::Union { members, .. } => {
            let mut kinds = members.iter().map(type_kind);
            let first = kinds.next()??;
            kinds.all(|k| k == Some(first)).then_some(first)
        }
        _ => None,
    }
}

/// What is statically known about a right-hand side `value` of type
/// `value_ty`: a literal first, then its type.
fn known_source(value: &Expression, value_ty: &InferredType) -> Option<KnownSource> {
    literal_source(value).or_else(|| {
        let ty = TypeChecker::non_nil_type(value_ty);
        let kind = type_kind(&ty)?;
        let len = match kind {
            Kind::Tuple => TypeChecker::tuple_arity(&ty),
            Kind::List | Kind::Array => None,
        };
        Some(KnownSource { kind, len })
    })
}

/// Detect a kind or length mismatch between a destructuring `pattern` and a
/// right-hand side `value` of type `value_ty`.
fn detect_destructure_mismatch(
    pattern: &Pattern,
    value: &Expression,
    value_ty: &InferredType,
) -> Option<DestructureMismatch> {
    let shape = pattern_shape(pattern)?;
    let source = known_source(value, value_ty)?;
    if !shape.kinds.contains(&source.kind) {
        return Some(DestructureMismatch::Kind {
            reads: shape.reads,
            pattern_kinds: shape.kinds,
            actual: source.kind,
        });
    }
    let actual = source.len?;
    (!shape.needed.accepts(actual)).then_some(DestructureMismatch::Length {
        needed: shape.needed,
        actual,
        // `..._` helps only when the value is too long.
        suggest_rest: shape.positional_without_rest
            && matches!(shape.needed, Needed::Exactly(n) if actual > n),
    })
}

fn elements(n: usize) -> String {
    if n == 1 {
        "1 element".to_string()
    } else {
        format!("{n} elements")
    }
}

/// The hint for a kind mismatch: the pattern that reads the value's kind.
fn kind_hint(pattern_kinds: &[Kind], actual: Kind) -> &'static str {
    match actual {
        Kind::Tuple => {
            "A Tuple is destructured with a tuple pattern, `{a, b} := t`; \
             or read its elements with `t at: 1`"
        }
        Kind::List | Kind::Array if pattern_kinds == [Kind::Tuple] => {
            "A List or an Array is destructured with a positional pattern, \
             `#(a, b) := xs`"
        }
        Kind::Array => {
            "A cons pattern `#(h | t)` reads only a List. Use a positional \
             pattern, `#(h, ...t) := xs`, which reads an Array too"
        }
        Kind::List => "Use a pattern that reads a List",
    }
}

impl TypeChecker {
    /// Report a destructuring assignment whose pattern cannot match its
    /// statically known right-hand side: a value of a kind the pattern does
    /// not read (BT-5843), or of the wrong length (BT-5831). A hard error:
    /// the assignment would always raise `#pattern_mismatch`.
    pub(super) fn check_destructure_length(
        &mut self,
        pattern: &Pattern,
        value: &Expression,
        value_ty: &InferredType,
        span: Span,
    ) {
        let Some(mismatch) = detect_destructure_mismatch(pattern, value, value_ty) else {
            return;
        };
        let diagnostic = match mismatch {
            DestructureMismatch::Kind {
                reads,
                pattern_kinds,
                actual,
            } => Diagnostic::error(
                format!(
                    "Destructuring pattern reads {reads}, but the value is {}",
                    actual.name()
                ),
                span,
            )
            .with_hint(kind_hint(pattern_kinds, actual)),
            DestructureMismatch::Length {
                needed,
                actual,
                suggest_rest,
            } => {
                let needed = match needed {
                    Needed::Exactly(n) => format!("exactly {}", elements(n)),
                    Needed::AtLeast(n) => format!("at least {}", elements(n)),
                };
                let diagnostic = Diagnostic::error(
                    format!("Destructuring pattern needs {needed}, but the value has {actual}"),
                    span,
                );
                if suggest_rest {
                    diagnostic.with_hint(
                        "A destructuring pattern matches by exact length, like a `match:` arm. \
                         End the pattern with `..._` to ignore the remaining elements, or \
                         `...rest` to bind them",
                    )
                } else {
                    diagnostic
                }
            }
        };
        self.diagnostics.push(diagnostic);
    }
}
