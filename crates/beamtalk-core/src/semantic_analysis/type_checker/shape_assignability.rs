// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0147 (BT-4730): assignability for map shapes (`#{#a => Integer, ...}`).
//!
//! The string-level compatibility helpers in `validation/` know no `#{...}`
//! class, so every check that can see a shape — on either side, at any depth —
//! is routed through [`TypeChecker::shape_assignable`] instead. It works on
//! structured [`InferredType`]s and, when the answer is "no", says *why* as a
//! [`ShapeMismatch`] naming the offending key.
//!
//! The rules (ADR 0147 § Subtyping; dictionaries are immutable, so shapes are
//! covariant in their value types):
//!
//! - **Shape to shape** — `S <: T` iff every required key of `T` is required
//!   in `S` with an assignable value; every optional key of `T` that `S` has
//!   has an assignable value (and if `S` lacks it, `S` is closed); every key
//!   of `S` that `T` does not name needs `T` open; an open `S` needs `T` open.
//! - **Shape to `Dictionary(K, V)`** — the shape's
//!   [`dictionary_view`](InferredType::dictionary_view) must be assignable
//!   (closed: its key/value unions; open: `Object`/`Object`). Bare
//!   `Dictionary` accepts any shape.
//! - **`Block(P1, ..., R)`** — a shape-bearing parameter slot is
//!   contravariant (the expected parameter must be assignable to the actual
//!   one); only the result is covariant.
//! - **`Dictionary` to shape** — the gradual generics rule: bare
//!   `Dictionary`, or one with a `Dynamic` argument, is accepted silently; a
//!   fully typed `Dictionary(K, V)` is not.

use ecow::{EcoString, eco_format};

use crate::ast::{Expression, Literal};
use crate::source_analysis::Span;

use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType};
use crate::semantic_analysis::string_utils::edit_distance;

use super::assignability::{
    Mode, argument_slot_assignable, assignable_in, boolean_values, class_slot_assignable,
};
use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker, TypeStringContext, type_resolver};
use crate::semantic_analysis::alias_registry::AliasDecl;
use crate::semantic_analysis::type_checker::TypeCx;
use crate::semantic_analysis::type_checker::type_context::{Assumed, Judgement};

/// Why a value is not assignable to a shape-bearing type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum ShapeMismatch {
    /// The expected shape requires `key`; the actual type does not (always)
    /// provide it. `misspelt_as` is the key the actual shape names instead
    /// when the expected shape is closed and that key looks like a typo of
    /// `key` (BT-4737).
    MissingKey {
        key: EcoString,
        misspelt_as: Option<EcoString>,
    },
    /// The expected shape is optional in `key` and the actual shape is open,
    /// so it may hold `key` with any type.
    OpenMayHoldKey { key: EcoString },
    /// The actual shape names `key`, which the closed expected shape does not.
    UnexpectedKey {
        key: EcoString,
        suggestion: Option<EcoString>,
    },
    /// The actual shape is open, the expected one is closed.
    OpenIntoClosed,
    /// The value type of `key` is not assignable; `inner` says why when it is
    /// itself a shape mismatch.
    ValueType {
        key: EcoString,
        actual: EcoString,
        expected: EcoString,
        inner: Option<Box<ShapeMismatch>>,
    },
    /// A fully typed `Dictionary(K, V)` is not assignable to a shape.
    TypedDictionary { actual: EcoString },
    /// Anything else (a non-`Dictionary` against a shape, or a shape against
    /// an unrelated class, or inside a union/generic).
    Incompatible,
}

impl ShapeMismatch {
    /// The span of the offending key where `value` is a map literal written
    /// at the site and `expected` the shape it was judged against (BT-4735):
    ///
    /// - the key a closed shape does not name ([`UnexpectedKey`](Self::UnexpectedKey));
    /// - the key whose value has the wrong type ([`ValueType`](Self::ValueType)),
    ///   descending into a nested literal to the innermost key;
    /// - for a [`MissingKey`](Self::MissingKey) against a closed shape, the
    ///   first key written that the shape does not name, since a required
    ///   key that is absent next to an unnamed one is usually a typo.
    ///
    /// `None` when there is nothing to point at (a missing key is written
    /// nowhere) or `value` is not a literal; the caller keeps its
    /// whole-expression span.
    pub(super) fn key_span_in(&self, value: &Expression, expected: &InferredType) -> Option<Span> {
        // An assignment or `^` value (and a nested pair value) may still be
        // parenthesised: the operand-normalisation pass only peels send
        // operands.
        let Expression::MapLiteral { pairs, .. } = value.unwrap_parens() else {
            return None;
        };
        let symbol_key = |pair: &crate::ast::MapPair| match &pair.key {
            Expression::Literal(Literal::Symbol(k), _) => Some(k.clone()),
            _ => None,
        };
        let InferredType::Shape {
            fields: expected_fields,
            open: expected_open,
            ..
        } = expected
        else {
            // A nullable or other union annotation: the first shape member
            // that locates a key.
            if let InferredType::Union { members, .. } = expected {
                return members
                    .iter()
                    .find_map(|member| self.key_span_in(value, member));
            }
            return None;
        };
        match self {
            Self::UnexpectedKey { key, .. } => pairs
                .iter()
                .find(|pair| symbol_key(pair).as_ref() == Some(key))
                .map(|pair| pair.key.span()),
            Self::ValueType { key, inner, .. } => {
                let pair = pairs
                    .iter()
                    .find(|pair| symbol_key(pair).as_ref() == Some(key))?;
                let field = expected_fields.iter().find(|f| f.key == *key);
                inner
                    .as_deref()
                    .zip(field)
                    .and_then(|(inner, field)| inner.key_span_in(&pair.value, &field.value))
                    .or_else(|| Some(pair.key.span()))
            }
            Self::MissingKey { misspelt_as, .. } if !expected_open => pairs
                .iter()
                .find(|pair| match misspelt_as {
                    Some(m) => symbol_key(pair).as_ref() == Some(m),
                    None => symbol_key(pair)
                        .is_some_and(|k| !expected_fields.iter().any(|f| f.key == k)),
                })
                .map(|pair| pair.key.span()),
            _ => None,
        }
    }

    /// A one-line explanation naming the offending key, for a diagnostic hint.
    pub(super) fn describe(&self) -> EcoString {
        match self {
            Self::MissingKey { key, misspelt_as } => {
                if let Some(m) = misspelt_as {
                    eco_format!("missing required key `#{key}` — did you misspell it as `#{m}`?")
                } else {
                    eco_format!("missing required key `#{key}`")
                }
            }
            Self::OpenMayHoldKey { key } => eco_format!(
                "an open shape may hold `#{key}` with any type, but the expected shape types it"
            ),
            Self::UnexpectedKey { key, suggestion } => {
                if let Some(s) = suggestion {
                    eco_format!(
                        "key `#{key}` is not named by the closed expected shape — did you mean `#{s}`?"
                    )
                } else {
                    eco_format!("key `#{key}` is not named by the closed expected shape")
                }
            }
            Self::OpenIntoClosed => {
                EcoString::from("an open shape (`...`) is not assignable to a closed shape")
            }
            Self::ValueType {
                key,
                actual,
                expected,
                inner,
            } => {
                if let Some(inner) = inner {
                    eco_format!("in key `#{key}`: {}", inner.describe())
                } else {
                    eco_format!("key `#{key}` expects {expected}, got {actual}")
                }
            }
            Self::TypedDictionary { actual } => eco_format!(
                "{actual} is not assignable to a shape (only bare `Dictionary` or a `Dynamic` \
                 argument is); annotate a local to assert it"
            ),
            Self::Incompatible => EcoString::from("the types are not compatible"),
        }
    }
}

impl InferredType {
    /// `true` when a map shape (ADR 0147) appears anywhere in this type.
    ///
    /// Takes the judgement's context (ADR 0164 §4): whether a shape hides
    /// inside a recursive alias is decided by its body, which only the alias
    /// table can unfold.
    pub(super) fn contains_shape(&self, cx: &TypeCx<'_>) -> bool {
        self.contains_shape_seen(cx, &mut Vec::new())
    }

    /// [`Self::contains_shape`], with the alias references whose bodies this
    /// walk has entered: each body is walked once (ADR 0164 §4).
    fn contains_shape_seen(&self, cx: &TypeCx<'_>, seen: &mut Vec<AliasDecl>) -> bool {
        match self {
            Self::Shape { .. } => true,
            Self::Known { type_args, .. } => {
                type_args.iter().any(|a| a.contains_shape_seen(cx, seen))
            }
            Self::Union { members, .. } | Self::Intersection { members, .. } => {
                members.iter().any(|m| m.contains_shape_seen(cx, seen))
            }
            Self::Negation { base, excluded, .. } => {
                base.contains_shape_seen(cx, seen) || excluded.contains_shape_seen(cx, seen)
            }
            Self::AliasRef { args, decl, .. } => {
                if args.iter().any(|a| a.contains_shape_seen(cx, seen)) {
                    return true;
                }
                if seen.contains(decl) {
                    return false;
                }
                seen.push(decl.clone());
                cx.unfold(self)
                    .is_some_and(|body| body.contains_shape_seen(cx, seen))
            }
            Self::TypeVar { .. }
            | Self::Singleton { .. }
            | Self::Meta { .. }
            | Self::ProtocolMeta { .. }
            | Self::Dynamic(_)
            | Self::Never => false,
        }
    }
}

fn is_dictionary(name: &str) -> bool {
    name == "Dictionary"
}

impl TypeChecker {
    /// The coinductive step of [`Self::shape_assignable`] for a pair with an
    /// alias reference on either side (ADR 0164 §4): the same assumptions
    /// `assignable_in` uses, under its own key.
    fn shape_alias_arm(
        actual: &InferredType,
        expected: &InferredType,
        cx: &TypeCx<'_>,
    ) -> Result<(), ShapeMismatch> {
        if actual == expected {
            return Ok(());
        }
        match cx.assume(actual, expected, Judgement::Shape) {
            Assumed::Holds => Ok(()),
            Assumed::Refuted => Err(ShapeMismatch::Incompatible),
            Assumed::Pushed => {
                let verdict =
                    Self::shape_assignable(&cx.head_normal(actual), &cx.head_normal(expected), cx);
                cx.discharge(verdict.is_ok());
                verdict
            }
        }
    }

    /// Is `actual` assignable to `expected`, where a shape appears in either?
    ///
    /// `Ok(())` when it is — also (conservatively) for anything this function
    /// cannot judge, such as `Dynamic` or a class object.
    pub(super) fn shape_assignable(
        actual: &InferredType,
        expected: &InferredType,
        cx: &TypeCx<'_>,
    ) -> Result<(), ShapeMismatch> {
        match (actual, expected) {
            (InferredType::Dynamic(_) | InferredType::Never, _) | (_, InferredType::Dynamic(_)) => {
                Ok(())
            }
            // ADR 0164 §4: a recursive alias reference is judged by its
            // head-normal form, under the assumptions of the derivation path,
            // as `assignable_in` judges it.
            (InferredType::AliasRef { .. }, _) | (_, InferredType::AliasRef { .. }) => {
                Self::shape_alias_arm(actual, expected, cx)
            }
            (_, InferredType::Never) => Err(ShapeMismatch::Incompatible),
            // Every member of a union actual must fit.
            (InferredType::Union { members, .. }, _) => members
                .iter()
                .try_for_each(|m| Self::shape_assignable(m, expected, cx)),
            // Some member of a union expected must accept it. A single
            // candidate shape explains itself; otherwise there is nothing
            // better to say than "incompatible".
            (_, InferredType::Union { members, .. }) => {
                // Keep the shape member's error, whatever the member order,
                // so `Nil | Options` explains itself as `Options | Nil` does.
                let mut shape_err = None;
                let mut shape_members = 0;
                for member in members {
                    match Self::shape_assignable(actual, member, cx) {
                        Ok(()) => return Ok(()),
                        Err(e) => {
                            if matches!(member, InferredType::Shape { .. }) {
                                shape_members += 1;
                                shape_err.get_or_insert(e);
                            }
                        }
                    }
                }
                // `Boolean` fits where each of its two values does.
                if boolean_values(actual).is_some_and(|values| {
                    values
                        .iter()
                        .all(|value| Self::shape_assignable(value, expected, cx).is_ok())
                }) {
                    return Ok(());
                }
                match (shape_members, shape_err) {
                    (1, Some(e)) if matches!(actual, InferredType::Shape { .. }) => Err(e),
                    _ => Err(ShapeMismatch::Incompatible),
                }
            }
            // A type variable is gradual on either side.
            (InferredType::TypeVar { .. }, _) | (_, InferredType::TypeVar { .. }) => Ok(()),
            // A symbol singleton is a `Symbol`; only the same singleton is
            // below a singleton.
            (InferredType::Singleton { name: a, .. }, InferredType::Singleton { name: e, .. }) => {
                if a == e {
                    Ok(())
                } else {
                    Err(ShapeMismatch::Incompatible)
                }
            }
            (InferredType::Singleton { .. }, InferredType::Known { .. }) => {
                Self::known_assignable(&InferredType::known("Symbol"), expected, cx)
            }
            (
                InferredType::Shape {
                    fields: afields,
                    open: aopen,
                    ..
                },
                InferredType::Shape {
                    fields: efields,
                    open: eopen,
                    ..
                },
            ) => Self::shape_to_shape(afields, *aopen, efields, *eopen, cx),
            // Shape to a class: the shape behaves as its `Dictionary(K, V)`.
            (InferredType::Shape { .. }, InferredType::Known { .. }) => {
                let view = actual
                    .dictionary_view()
                    .ok_or(ShapeMismatch::Incompatible)?;
                Self::known_assignable(&view, expected, cx)
            }
            (
                InferredType::Known { .. },
                InferredType::Shape { .. } | InferredType::Known { .. },
            ) => Self::known_assignable(actual, expected, cx),
            // A set operator (`P1 & P2`, `Symbol \ #a`) is judged by its
            // operands, whatever the other side is (BT-7114).
            (InferredType::Intersection { .. } | InferredType::Negation { .. }, _)
            | (_, InferredType::Intersection { .. } | InferredType::Negation { .. }) => {
                if assignable_in(actual, expected, cx, Mode::Lenient) {
                    Ok(())
                } else {
                    Err(ShapeMismatch::Incompatible)
                }
            }
            // A shape against a class object / protocol metatype is a
            // mismatch; the reverse is judged by the callers' metatype paths.
            (InferredType::Shape { .. }, _)
            | (_, InferredType::Shape { .. })
            | (InferredType::Known { .. }, InferredType::Singleton { .. }) => {
                Err(ShapeMismatch::Incompatible)
            }
            // Metatypes: not judged here.
            _ => Ok(()),
        }
    }

    fn shape_to_shape(
        afields: &[super::ShapeFieldType],
        aopen: bool,
        efields: &[super::ShapeFieldType],
        eopen: bool,
        cx: &TypeCx<'_>,
    ) -> Result<(), ShapeMismatch> {
        Self::shape_to_shape_by(afields, aopen, efields, eopen, &|a, e| {
            Self::shape_assignable(a, e, cx)
        })
    }

    /// The key rules of shape-to-shape assignability, with the judgement of a
    /// shared key's value type left to `value_fits`. [`Self::shape_assignable`]
    /// passes itself; `assignability::assignable` (ADR 0161) passes the
    /// structured rule, so the key rules have one home.
    pub(super) fn shape_to_shape_by(
        afields: &[super::ShapeFieldType],
        aopen: bool,
        efields: &[super::ShapeFieldType],
        eopen: bool,
        value_fits: &dyn Fn(&InferredType, &InferredType) -> Result<(), ShapeMismatch>,
    ) -> Result<(), ShapeMismatch> {
        for ef in efields {
            match afields.iter().find(|f| f.key == ef.key) {
                Some(af) => {
                    if af.optional && !ef.optional {
                        return Err(ShapeMismatch::MissingKey {
                            key: ef.key.clone(),
                            misspelt_as: None,
                        });
                    }
                    if let Err(inner) = value_fits(&af.value, &ef.value) {
                        return Err(ShapeMismatch::ValueType {
                            key: ef.key.clone(),
                            actual: af.value.display_name(),
                            expected: ef.value.display_name(),
                            inner: (!matches!(inner, ShapeMismatch::Incompatible))
                                .then(|| Box::new(inner)),
                        });
                    }
                }
                None if !ef.optional => {
                    // Against a closed expected shape, a key the actual
                    // shape names that the expected one does not, and that
                    // is a near miss for this key, is almost surely a typo.
                    let misspelt_as = (!eopen)
                        .then(|| {
                            let stray: Vec<EcoString> = afields
                                .iter()
                                .filter(|af| !efields.iter().any(|e| e.key == af.key))
                                .map(|af| af.key.clone())
                                .collect();
                            Self::closest_key(&ef.key, &stray)
                        })
                        .flatten();
                    return Err(ShapeMismatch::MissingKey {
                        key: ef.key.clone(),
                        misspelt_as,
                    });
                }
                None if aopen => {
                    return Err(ShapeMismatch::OpenMayHoldKey {
                        key: ef.key.clone(),
                    });
                }
                None => {}
            }
        }
        if !eopen {
            if let Some(extra) = afields
                .iter()
                .find(|af| !efields.iter().any(|ef| ef.key == af.key))
            {
                let names: Vec<EcoString> = efields.iter().map(|f| f.key.clone()).collect();
                return Err(ShapeMismatch::UnexpectedKey {
                    key: extra.key.clone(),
                    suggestion: Self::closest_key(&extra.key, &names),
                });
            }
            if aopen {
                return Err(ShapeMismatch::OpenIntoClosed);
            }
        }
        Ok(())
    }

    /// Nearest of `keys` to `target` by edit distance (a "did you mean").
    pub(super) fn closest_key(target: &str, keys: &[EcoString]) -> Option<EcoString> {
        keys.iter()
            .map(|k| (k, edit_distance(target, k.as_str())))
            .filter(|(_, d)| *d > 0 && *d <= 3 && *d < target.len() / 2 + 1)
            .min_by_key(|(_, d)| *d)
            .map(|(k, _)| k.clone())
    }

    /// `Known` vs `Known` with a shape somewhere inside (a type argument), or
    /// `Dictionary` against a shape.
    fn known_assignable(
        actual: &InferredType,
        expected: &InferredType,
        cx: &TypeCx<'_>,
    ) -> Result<(), ShapeMismatch> {
        let (
            InferredType::Known {
                class_name: aname,
                type_args: aargs,
                ..
            },
            expected_known,
        ) = (actual, expected)
        else {
            return Ok(());
        };
        // Against a shape: only a `Dictionary` (gradually) can stand in.
        if matches!(expected, InferredType::Shape { .. }) {
            if !class_slot_assignable(aname, "Dictionary", cx)
                || (!is_dictionary(aname) && cx.hierarchy().has_class(aname))
                    && !cx.hierarchy().is_subclass_of(aname, "Dictionary")
            {
                return Err(ShapeMismatch::Incompatible);
            }
            let gradual = aargs.is_empty()
                || aargs
                    .iter()
                    .any(|a| matches!(a, InferredType::Dynamic(_) | InferredType::TypeVar { .. }));
            return if gradual {
                Ok(())
            } else {
                Err(ShapeMismatch::TypedDictionary {
                    actual: actual.display_name(),
                })
            };
        }
        let InferredType::Known {
            class_name: ename,
            type_args: eargs,
            ..
        } = expected_known
        else {
            return Ok(());
        };
        if !class_slot_assignable(aname, ename, cx) {
            return Err(ShapeMismatch::Incompatible);
        }
        // A union slot of a typed `Dictionary` is left unjudged (BT-6355);
        // any other generic still judges every slot.
        let typed_dictionary = is_dictionary(ename);
        // Same arity on both sides: judge each argument (covariantly — the
        // shape's `dictionary_view` and immutable collections). A bare side is
        // gradual.
        if aargs.is_empty() || eargs.is_empty() || aargs.len() != eargs.len() {
            return Ok(());
        }
        // `Block(P1, ..., R)`: parameters are contravariant, only the result
        // is covariant.
        let last = aargs.len() - 1;
        let is_block = WellKnownClass::from_str(aname) == Some(WellKnownClass::Block)
            && WellKnownClass::from_str(ename) == Some(WellKnownClass::Block);
        aargs
            .iter()
            .zip(eargs.iter())
            .enumerate()
            .try_for_each(|(i, (a, e))| {
                // Only shape-bearing slots: a non-shape slot keeps the
                // pre-existing (covariant) rule exactly as before.
                if is_block && i < last && (a.contains_shape(cx) || e.contains_shape(cx)) {
                    // The mismatch is about the *actual* block needing more
                    // than callers supply, so the detail would point the
                    // wrong way.
                    Self::arg_assignable(e, a, cx, false).map_err(|_| ShapeMismatch::Incompatible)
                } else {
                    Self::arg_assignable(a, e, cx, typed_dictionary)
                }
            })
    }

    /// One type-argument slot. Without a shape on either side this defers to
    /// the existing nominal rule so non-shape behaviour is unchanged.
    fn arg_assignable(
        actual: &InferredType,
        expected: &InferredType,
        cx: &TypeCx<'_>,
        skip_union_slot: bool,
    ) -> Result<(), ShapeMismatch> {
        if actual.contains_shape(cx) || expected.contains_shape(cx) {
            return Self::shape_assignable(actual, expected, cx);
        }
        // A union in an expected slot is not judged where a shape is being
        // compared with a typed `Dictionary` (`Dictionary(Symbol, A | B)` is
        // usually inferred from a map literal): ADR 0147's rule, kept through
        // ADR 0161 (BT-6355).
        if skip_union_slot && matches!(expected, InferredType::Union { .. }) {
            return Ok(());
        }
        if argument_slot_assignable(actual, expected, cx) {
            Ok(())
        } else {
            Err(ShapeMismatch::Incompatible)
        }
    }

    /// Resolve a declared type (aliases expanded, `subst` applied) to a
    /// structured [`InferredType`], recording the aliases it names for
    /// hot-reload re-checking.
    pub(super) fn resolve_declared_recording_aliases(
        &mut self,
        declared: &crate::semantic_analysis::class_hierarchy::DeclaredType,
        subst: &type_resolver::SubstitutionMap,
    ) -> InferredType {
        let (resolved, deps) = type_resolver::resolve_declared_type_with_alias_deps(
            declared,
            subst,
            self.protocol_registry.as_deref(),
            self.alias_registry.as_deref(),
            TypeStringContext::Substitution,
        );
        self.referenced_aliases.extend(deps);
        resolved
    }

    /// The warning for a value of type `actual` flowing into a slot of type
    /// `expected` where `mismatch` says why not. `subject` completes
    /// "`subject` expects X, got Y" for the caller's context.
    pub(super) fn shape_mismatch_diagnostic(
        headline: String,
        mismatch: &ShapeMismatch,
        expected: &InferredType,
        span: crate::source_analysis::Span,
    ) -> crate::source_analysis::Diagnostic {
        use crate::source_analysis::{Diagnostic, DiagnosticCategory};
        let expected_display = expected
            .display_for_diagnostic()
            .unwrap_or_else(|| EcoString::from("Dynamic"));
        let hint = match mismatch {
            ShapeMismatch::Incompatible => format!("Expected {expected_display}"),
            other => format!("{} (expected {expected_display})", other.describe()),
        };
        Diagnostic::warning(headline, span)
            .with_hint(hint)
            .with_category(DiagnosticCategory::Type)
    }

    /// The shared slot check for field defaults, field assignments and
    /// `spawnWith:` values. When a shape appears on either side, judges
    /// `actual` against `expected` structurally, pushes the warning
    /// (`headline` gets the two display strings) and returns `true`; returns
    /// `false` — nothing judged — when no shape is involved.
    pub(super) fn check_shape_slot(
        &mut self,
        actual: &InferredType,
        expected: &InferredType,
        hierarchy: &ClassHierarchy,
        span: crate::source_analysis::Span,
        value_expr: Option<&Expression>,
        headline: impl FnOnce(&str, &str) -> String,
    ) -> bool {
        let parts = self.cx_parts();
        let cx = parts.cx(hierarchy);
        if !(expected.contains_shape(&cx) || actual.contains_shape(&cx)) {
            return false;
        }
        if let Err(mismatch) = Self::shape_assignable(actual, expected, &cx) {
            let show = |t: &InferredType| {
                t.display_for_diagnostic()
                    .unwrap_or_else(|| EcoString::from("Dynamic"))
            };
            let diag = Self::shape_mismatch_diagnostic(
                headline(&show(actual), &show(expected)),
                &mismatch,
                expected,
                value_expr
                    .and_then(|expr| mismatch.key_span_in(expr, expected))
                    .unwrap_or(span),
            );
            self.diagnostics
                .push(self.with_missing_protocol_methods(diag, actual, expected, hierarchy));
        }
        true
    }

    /// Cheap pre-check: can `declared` be, or contain, a shape? True for a
    /// syntactic shape or any name that is a registered alias (which may
    /// expand to one).
    pub(super) fn declared_may_be_shape(&self, declared: &DeclaredType) -> bool {
        declared_type_any_shape(declared, &|name| {
            self.alias_registry
                .as_ref()
                .is_some_and(|r| r.get(name).is_some())
        })
    }
}

/// The one walker over a [`DeclaredType`] looking for a shape; `bare_name`
/// decides whether a bare `Simple` name counts as one (e.g. an alias).
fn declared_type_any_shape(ty: &DeclaredType, bare_name: &dyn Fn(&str) -> bool) -> bool {
    let rec = |t: &DeclaredType| declared_type_any_shape(t, bare_name);
    match ty {
        DeclaredType::Shape { .. } => true,
        DeclaredType::Simple(name) => bare_name(name),
        DeclaredType::Generic { parameters, .. } => parameters.iter().any(rec),
        DeclaredType::Union(members) | DeclaredType::SelfApplied(members) => {
            members.iter().any(rec)
        }
        DeclaredType::Difference { base, excluded } => rec(base) || rec(excluded),
        DeclaredType::Intersection { left, right } => rec(left) || rec(right),
        DeclaredType::Singleton(_)
        | DeclaredType::SelfType
        | DeclaredType::SelfClass
        | DeclaredType::ClassOf(_) => false,
    }
}
