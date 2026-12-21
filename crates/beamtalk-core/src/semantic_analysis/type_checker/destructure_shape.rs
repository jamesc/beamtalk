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
//! raises `#pattern_mismatch` (`beamtalk_array:destructure_fits/3`, the
//! `tuple_size` guard and the native list match in codegen
//! `patterns/destructure.rs`).
//!
//! When the right-hand side is known here, a mismatch is reported at
//! compile time instead. How it is reported depends on how it is known:
//!
//! - **A literal** (a tuple, list or array literal without a spread or a
//!   cons tail) is certain, so a wrong kind or length is an **error**.
//! - **A type.** A `Tuple(A, B, ...)` type (or a union of one arity) gives a
//!   length, and a length mismatch is an **error** (BT-5831). A `Tuple`,
//!   `List` or `Array` type (or a union of one kind, `Nil` dropped) gives a
//!   kind, and a kind mismatch is a **warning** (category `type`, BT-5843):
//!   a declared type is trusted, not tested, so a caller that passes another
//!   kind gets only a warning at the call, and the destructure may still
//!   match at runtime.
//!
//! The kind is checked first. Any other right-hand side (`Object`,
//! `Dynamic`, a union of kinds, an unrelated class) is left to the runtime
//! check.

use crate::ast::{Expression, Literal, Pattern};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};

use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker};
use crate::semantic_analysis::type_checker::TypeCx;

/// The kind of a sequence-like value a destructuring pattern can read.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    Tuple,
    List,
    Array,
}

impl Kind {
    fn of_class(class_name: &str) -> Option<Self> {
        match WellKnownClass::from_str(class_name)? {
            WellKnownClass::Tuple => Some(Self::Tuple),
            WellKnownClass::List => Some(Self::List),
            WellKnownClass::Array => Some(Self::Array),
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

/// How a right-hand side's kind is known.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Certainty {
    /// A literal: certain.
    Literal,
    /// A declared or inferred type: trusted, not tested at runtime.
    Type,
}

/// What the right-hand side is statically known to be: its kind, its length
/// when that is known too, and how it is known.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct KnownSource {
    kind: Kind,
    len: Option<usize>,
    certainty: Certainty,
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

/// Which destructuring pattern it is, for the kind it reads and the hint.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PatternForm {
    /// `{a, b}`: reads a Tuple.
    Tuple,
    /// `#[a, b]`, `#(a, b)`, optionally ending in `...rest`: reads a List or
    /// an Array.
    Positional { has_rest: bool },
    /// `#(h | t)`: reads a List.
    Cons,
    /// `#()`: reads a List.
    Empty,
}

impl PatternForm {
    fn of(pattern: &Pattern) -> Option<(Self, Needed)> {
        match pattern {
            Pattern::Tuple { elements, .. } => Some((Self::Tuple, Needed::Exactly(elements.len()))),
            Pattern::Array { elements, rest, .. } => Some(if rest.is_some() {
                (
                    Self::Positional { has_rest: true },
                    Needed::AtLeast(elements.len()),
                )
            } else {
                (
                    Self::Positional { has_rest: false },
                    Needed::Exactly(elements.len()),
                )
            }),
            Pattern::List {
                elements,
                tail: Some(_),
                ..
            } => Some((Self::Cons, Needed::AtLeast(elements.len()))),
            Pattern::List { elements, .. } => Some((Self::Empty, Needed::Exactly(elements.len()))),
            _ => None,
        }
    }

    fn kinds(self) -> &'static [Kind] {
        match self {
            Self::Tuple => &[Kind::Tuple],
            Self::Positional { .. } => &[Kind::List, Kind::Array],
            Self::Cons | Self::Empty => &[Kind::List],
        }
    }

    /// "a Tuple", "a List or an Array", "a List".
    fn reads(self) -> String {
        self.kinds()
            .iter()
            .map(|k| k.name())
            .collect::<Vec<_>>()
            .join(" or ")
    }

    /// The pattern that reads `actual` instead.
    fn kind_hint(self, actual: Kind) -> &'static str {
        match (self, actual) {
            (_, Kind::Tuple) => {
                "A Tuple is destructured with a tuple pattern, `{a, b} := t`; \
                 or read its elements with `t at: 1`"
            }
            (Self::Tuple, _) => {
                "A List or an Array is destructured with a positional pattern, \
                 `#(a, b) := xs`"
            }
            (Self::Empty, _) => "`#()` matches only an empty List. Test an Array with `xs isEmpty`",
            // A cons pattern over an Array (a List is never a mismatch for
            // a positional, cons or empty pattern).
            _ => {
                "A cons pattern `#(h | t)` reads only a List. A positional \
                 pattern, `#(h, ...t) := xs`, reads an Array too"
            }
        }
    }
}

/// A statically detected mismatch (pure data; see
/// [`TypeChecker::check_destructure_shape`] for the diagnostic).
#[derive(Debug, Clone, PartialEq, Eq)]
enum DestructureMismatch {
    /// The value is of a kind the pattern does not read (BT-5843).
    Kind {
        form: PatternForm,
        actual: Kind,
        certainty: Certainty,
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
            certainty: Certainty::Literal,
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
fn known_source(
    value: &Expression,
    value_ty: &InferredType,
    cx: &TypeCx<'_>,
) -> Option<KnownSource> {
    literal_source(value).or_else(|| {
        let ty = TypeChecker::non_nil_type(value_ty, cx);
        let kind = type_kind(&ty)?;
        let len = match kind {
            Kind::Tuple => TypeChecker::tuple_arity(&ty),
            Kind::List | Kind::Array => None,
        };
        Some(KnownSource {
            kind,
            len,
            certainty: Certainty::Type,
        })
    })
}

/// Detect a kind or length mismatch between a destructuring `pattern` and a
/// right-hand side `value` of type `value_ty`.
fn detect_destructure_mismatch(
    pattern: &Pattern,
    value: &Expression,
    value_ty: &InferredType,
    cx: &TypeCx<'_>,
) -> Option<DestructureMismatch> {
    let (form, needed) = PatternForm::of(pattern)?;
    let source = known_source(value, value_ty, cx)?;
    if !form.kinds().contains(&source.kind) {
        return Some(DestructureMismatch::Kind {
            form,
            actual: source.kind,
            certainty: source.certainty,
        });
    }
    let actual = source.len?;
    (!needed.accepts(actual)).then_some(DestructureMismatch::Length {
        needed,
        actual,
        // `..._` helps only when the value is too long.
        suggest_rest: form == PatternForm::Positional { has_rest: false }
            && matches!(needed, Needed::Exactly(n) if actual > n),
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
    /// Report a destructuring assignment whose pattern cannot match its
    /// statically known right-hand side: a value of a kind the pattern does
    /// not read (BT-5843), or of the wrong length (BT-5831). An error when
    /// the assignment would always raise `#pattern_mismatch`; a `type`
    /// warning when only a trusted type says the kind is wrong.
    pub(super) fn check_destructure_shape(
        &mut self,
        pattern: &Pattern,
        value: &Expression,
        value_ty: &InferredType,
        span: Span,
    ) {
        let Some(mismatch) =
            detect_destructure_mismatch(pattern, value, value_ty, &self.structural_cx())
        else {
            return;
        };
        let diagnostic = match mismatch {
            DestructureMismatch::Kind {
                form,
                actual,
                certainty,
            } => {
                let message = format!(
                    "Destructuring pattern reads {}, but the value is {}",
                    form.reads(),
                    actual.name()
                );
                let diagnostic = match certainty {
                    Certainty::Literal => Diagnostic::error(message, span),
                    Certainty::Type => {
                        Diagnostic::warning(message, span).with_category(DiagnosticCategory::Type)
                    }
                };
                diagnostic.with_hint(form.kind_hint(actual))
            }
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
