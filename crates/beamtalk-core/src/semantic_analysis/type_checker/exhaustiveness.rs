// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Match exhaustiveness and impossible-comparison diagnostics.
//!
//! Pure validation per ADR 0106/0107: these methods consult an already
//! *inferred* type (never perform inference themselves) and emit
//! `Diagnostic::error()`/`warning()`/`hint()` when a `class = C` /
//! `isKindOf: C` / singleton-equality comparison is statically decidable,
//! or when a `match:`/`matchExhaustive:` over a closed union leaves a
//! residual uncovered.
//!
//! Split out of `inference.rs`: narrowing *refinement* (computing
//! branch types once a shape is detected) stays in
//! [`super::narrowing::refine`] — this module is the diagnostic-only half.

use crate::ast::{Literal, MatchArm, Pattern};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::near_names::nearest_name;
use crate::semantic_analysis::validators::is_concrete_leaf_class;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Span};
use ecow::{EcoString, eco_format};

use super::well_known::WellKnownClass;
use super::{InferredType, TypeChecker, narrowing};
use crate::semantic_analysis::type_checker::TypeCx;

impl TypeChecker {
    /// ADR 0102 §2 group 2: emits the "comparison can never be
    /// true" hint when a `class = C` / `isKindOf: C` test is statically
    /// decidable impossible — `C` is hierarchy-unrelated to `current_ty`, so
    /// `intersect(current_ty, C)` is `Never`.
    ///
    /// Parallels `check_impossible_singleton_comparison`'s gating (silent on
    /// `Dynamic` and `Never` receivers, silent whenever the intersect result
    /// is not `Never`) with one deliberate extra gate: **provenance**. The
    /// hint fires only when the receiver's type was *inferred* from actual
    /// value flow (`x := 42. x isKindOf: String`). A *declared* annotation
    /// (`aClass :: Behaviour`) is an unverified promise under gradual typing,
    /// and `isKindOf:` is precisely how code verifies it at runtime — stdlib
    /// defensive guards like `SystemNavigation referencesTo:`'s
    /// `(aClass isKindOf: Symbol)` check are legitimate and must stay silent.
    /// Conservative rule: only provably-`Inferred` provenance fires;
    /// `Declared`, `Substituted`, `Extracted`, or absent provenance is
    /// silent. (The true-branch narrowing to `Never` is *not* gated — sends
    /// in the unreachable branch are silent per the `Never`-receiver policy,
    /// so it stays harmless.) Unlike the singleton case, there is no "always
    /// true" counterpart — `isKindOf:`/`class =` have no negated form to
    /// swap the message for.
    pub(super) fn check_impossible_class_comparison(
        &mut self,
        current_ty: &InferredType,
        class_name: &EcoString,
        refined_ty: &InferredType,
        test_span: Span,
    ) {
        if matches!(current_ty, InferredType::Dynamic(_) | InferredType::Never)
            || !matches!(refined_ty, InferredType::Never)
        {
            return;
        }
        // Provenance gate (see doc comment): declared annotations are
        // runtime-unverified promises — a defensive `isKindOf:` guard against
        // them is legitimate, so only value-flow-inferred types fire.
        if !matches!(
            current_ty.provenance(),
            Some(super::TypeProvenance::Inferred(_))
        ) {
            return;
        }
        let ty_display = current_ty.display_for_diagnostic().unwrap_or_default();
        let message =
            format!("comparison can never be true: `{ty_display}` is never a `{class_name}`");
        self.diagnostics.push(
            Diagnostic::hint(message, test_span)
                .with_category(crate::source_analysis::DiagnosticCategory::Type),
        );
    }

    /// Emits the "comparison can never be true" / "always
    /// true" hint when a singleton (in)equality test (`var =:= #foo`) is
    /// statically decidable — the singleton can never be a value of `current_ty`.
    ///
    /// Called from `infer_message_send_with_receiver_ty`, which is the single
    /// emitter for both the guarded path (`(unionVar = #foo) ifTrue: [...]`,
    /// where the inner `=` send is inferred through that method) and the bare
    /// standalone path (`unionVar = #foo` outside a guard), so the membership
    /// rule (`type_admits_singleton`) and the diagnostic wording live in one
    /// place. Stays conservative: silent on `Dynamic` (unknown) and `Never`
    /// (already-unreachable) receivers, and silent when any member admits the
    /// singleton (it *is* the singleton, or `Symbol`/one of its supertypes).
    pub(super) fn check_impossible_singleton_comparison(
        &mut self,
        current_ty: &InferredType,
        singleton: &narrowing::SingletonName,
        negated: bool,
        test_span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        if matches!(current_ty, InferredType::Dynamic(_) | InferredType::Never)
            || Self::type_admits_singleton(current_ty, singleton, &self.cx(hierarchy))
        {
            return;
        }
        // ADR 0108: `display_for_diagnostic` already prefixes an
        // alias name here when `current_ty` is the eager expansion of a
        // registered alias (`TypeProvenance::Aliased`) — see that method's
        // doc — so this membership diagnostic names the alias with no
        // bespoke code beyond the display layer, e.g. `RestartStrategy
        // (#temporary | #transient | #permanent)`.
        let ty_display = current_ty.display_for_diagnostic().unwrap_or_default();
        let mut message = if negated {
            format!("comparison is always true: `{singleton}` is never a value of `{ty_display}`")
        } else {
            format!("comparison can never be true: `{singleton}` is not a value of `{ty_display}`")
        };
        // "Did you mean" suggestion (ADR 0108 Error examples): only for the
        // non-negated ("can never be true") case — a mistyped singleton
        // literal is the concrete membership-violation shape the ADR gives
        // (`#premanent` vs `#permanent`), and only when the receiver is a
        // *closed* singleton union, so the suggestion pool is the finite,
        // known member set rather than an open-ended guess.
        if !negated
            && let Some(suggestion) = Self::closest_singleton_member(singleton.name(), current_ty)
        {
            use std::fmt::Write;
            let _ = write!(message, " — did you mean `{suggestion}`?");
        }
        self.diagnostics.push(
            Diagnostic::hint(message, test_span)
                .with_category(crate::source_analysis::DiagnosticCategory::Type),
        );
    }

    /// Finds the closest singleton member of `ty` (a closed singleton union)
    /// to `target` (`near_names`), for the "did you mean" suggestion in
    /// [`check_impossible_singleton_comparison`]. Returns `None` for
    /// anything other than a closed singleton union (including `Symbol`
    /// itself, `Negation`, and every other shape `type_admits_singleton`
    /// already lets through unchanged).
    fn closest_singleton_member(target: &EcoString, ty: &InferredType) -> Option<EcoString> {
        let InferredType::Union { members, .. } = ty else {
            return None;
        };
        let names = members.iter().filter_map(|member| match member {
            InferredType::Singleton { name, .. } => Some(name),
            _ => None,
        });
        nearest_name(target, names).map(|name| eco_format!("#{name}"))
    }

    /// ADR 0102 §2: whether the singleton `singleton` (`#foo`) could
    /// be a runtime value of `ty` — defined as
    /// `intersect(ty, #foo, hierarchy) != Never`.
    ///
    /// Intersection already models singleton membership (`Symbol ∩ #foo = #foo`,
    /// `Object ∩ #foo = #foo`, `Integer ∩ #foo = Never`, and it distributes over
    /// unions), so this is the single source of truth for "the test could hold".
    /// `Dynamic` intersects to the singleton (non-`Never`), so callers stay
    /// conservative when the type is unknown.
    ///
    /// The [`narrowing::SingletonName`] parameter guarantees at the type level
    /// that the pattern is a bare `#foo` singleton, never a nominal
    /// class name — singletons are not hierarchy entries, so a nominal name
    /// here would silently mis-answer membership.
    ///
    /// The hierarchy is threaded through so *supertypes* of `Symbol` other
    /// than `Object` (e.g. an abstract `ProtoObject`-typed receiver) also
    /// admit singletons: `intersect`'s symbol-singleton arms consult
    /// the hierarchy to reduce `ProtoObject ∩ #foo` to `#foo` rather than
    /// falling through to `Never`, matching the pre-ADR-0102 hierarchy walk.
    fn type_admits_singleton(
        ty: &InferredType,
        singleton: &narrowing::SingletonName,
        cx: &TypeCx<'_>,
    ) -> bool {
        let matched = singleton.to_type();
        let provenance = super::TypeProvenance::Inferred(Span::default());
        !matches!(
            // `ty` may name a protocol: it admits the singleton if symbols
            // conform to it.
            InferredType::intersect(ty, &matched, provenance, cx),
            InferredType::Never
        )
    }

    /// ADR 0102 §4: `true` when `ty` is a *known-closed* singleton
    /// union — an `InferredType::Union` whose every member is a bare
    /// `#symbol` singleton (`Known` with a `#`-prefixed name and no type
    /// args).
    ///
    /// This single structural condition is the entire gate for
    /// [`check_singleton_match_exhaustiveness`](Self::check_singleton_match_exhaustiveness),
    /// and it is what keeps the check silent under every open-world case
    /// ADR 0100 requires (mirroring `check_impossible_singleton_comparison`'s
    /// conservatism):
    /// - `Dynamic` is not a `Union` at all — silent.
    /// - A bare/open `Symbol` (`Known("Symbol")`) is not a `Union` — silent.
    /// - `Negation` (`Symbol \ #foo`, a co-finite set) is not a `Union` — silent.
    /// - A `perform:`-typed or DNU-overriding receiver types as `Dynamic`
    ///   upstream, so it never reaches here as a singleton union — silent.
    /// - A union with *any* non-singleton member — including a single
    ///   `Dynamic` arm — fails the `all()` check, so the *whole* union stays
    ///   silent, matching ADR 0100 Rule 1's "any `Dynamic` in a union
    ///   downgrades the whole union to `Open`".
    fn is_closed_singleton_union(ty: &InferredType) -> bool {
        matches!(ty, InferredType::Union { members, .. }
        if !members.is_empty() && members.iter().all(|m| matches!(m, InferredType::Singleton { .. })))
    }

    /// ADR 0107 Phase A: `true` when `ty` is a closed union eligible
    /// for `Nil`/`Type`-pattern exhaustiveness — a closed `Known | Nil` union,
    /// or (more generally) a small closed union whose every member is either
    /// the `nil` class (`UndefinedObject`) or a concrete leaf class in the
    /// exact sense a `Type` pattern arm is already restricted to
    /// ([`is_concrete_leaf_class`](crate::semantic_analysis::validators::is_concrete_leaf_class) —
    /// the same check `validate_type_pattern_class`'s "has subclasses"
    /// compile error enforces, factored out so every class treated as
    /// "closed" here is one a `Type` arm may legally test; the sealed
    /// `Binary` hierarchy is a legal arm but deliberately not a closed leaf,
    /// BT-4228). When every arm is a `nil`, `Type`, wildcard or variable
    /// pattern (`arms_are_by_class`), a member's type arguments do not
    /// matter: a `Type` arm names a bare class and covers every
    /// instantiation of it (`l :: List` covers `List(Tree)`), which is what
    /// lets a recursive alias, whose recursion always sits under a
    /// constructor, be matched exhaustively (ADR 0164 §4). Otherwise a
    /// generic member is left to the checks that read its arms' structure
    /// (`#(h | t)` list patterns, `Result ok:` / `Result error:`), as before.
    ///
    /// Disjoint from [`is_closed_singleton_union`](Self::is_closed_singleton_union)
    /// by construction: `is_concrete_leaf_class` never accepts a `#`-prefixed
    /// name, so a bare-symbol union is never also recognised here (and vice
    /// versa) — call sites check the singleton gate first, this one second.
    fn is_closed_leaf_type_union(
        ty: &InferredType,
        arms: &[MatchArm],
        hierarchy: &ClassHierarchy,
    ) -> bool {
        let by_class = Self::arms_are_by_class(arms);
        matches!(ty, InferredType::Union { members, .. }
        if !members.is_empty() && members.iter().all(|m| matches!(
            m,
            InferredType::Known { class_name, type_args, .. }
                if (by_class || type_args.is_empty())
                    && (class_name.as_str() == WellKnownClass::UndefinedObject.as_str()
                        || is_concrete_leaf_class(class_name, hierarchy))
        )))
    }

    /// Whether every arm matches by class alone: a `nil`, `Type`, wildcard
    /// or variable pattern, none that destructures (ADR 0164 §4, see
    /// [`is_closed_leaf_type_union`](Self::is_closed_leaf_type_union)).
    fn arms_are_by_class(arms: &[MatchArm]) -> bool {
        arms.iter().all(|arm| {
            matches!(
                arm.pattern,
                Pattern::Nil(_)
                    | Pattern::Type { .. }
                    | Pattern::Wildcard(_)
                    | Pattern::Variable(_)
            )
        })
    }

    /// ADR 0107 Phase A: `true` when at least one arm is an
    /// (guarded or unguarded) `nil` or `Type` pattern.
    ///
    /// This is the second half of the gate alongside
    /// [`is_closed_leaf_type_union`](Self::is_closed_leaf_type_union) —
    /// required so a `match:`/`matchExhaustive:` that merely *happens* to
    /// have a closed-leaf-class-union scrutinee, but whose arms are ordinary
    /// symbol/literal patterns unrelated to that union (a match that could
    /// never be exhaustive in the first place, and was never gated by this
    /// mechanism before it existed), does not newly start warning/erroring.
    /// Without this second gate, e.g. `x :: Integer | String; x match:
    /// [#north -> ...]` would flip from silent (nothing here has ever been
    /// closed-union-checkable) to "non-exhaustive: `Integer`, `String` are
    /// not handled" — technically true, but out of this feature's scope
    /// (ADR-0106's existing symbol-union/`Result` behaviour must stay
    /// unaffected) and not something the programmer asked this `match:` to
    /// prove.
    ///
    /// The gate is arm-*shape*-based, not arm-*relevance*-based (PR #2965
    /// review): a `nil` arm on a scrutinee whose union does not include
    /// `Nil` (e.g. `x :: Integer | String; x match: [nil -> 0]`) still
    /// engages the mechanism, and the advisory warning names the uncovered
    /// residual (`Integer`, `String`) rather than the impossible `nil` arm
    /// itself. Deliberate: the arm asserts a nil-ness the annotation says
    /// cannot happen, so the match is genuinely suspect, and the
    /// advisory-only warning is the cheapest honest signal — requiring the
    /// covered arms to intersect the scrutinee before engaging would
    /// silence a technically-correct warning exactly where the code most
    /// likely has a bug.
    fn arms_use_nil_or_type_pattern(arms: &[MatchArm]) -> bool {
        arms.iter()
            .any(|arm| matches!(arm.pattern, Pattern::Nil(_) | Pattern::Type { .. }))
    }

    /// ADR 0102 §4: advisory `match:` exhaustiveness for
    /// singleton-union scrutinees.
    ///
    /// **Distinct from the sealed-constructor-pattern check.** `validators::match_validators::check_match_exhaustiveness`
    /// is *pattern-based* — it keys on `Result ok:`/`Result error:` constructor
    /// patterns in the arms and emits a hard `Diagnostic::error()`, because
    /// (per its own doc comment) "there is no resolved scrutinee type available
    /// at compile time" for sealed constructor types. This check is the
    /// opposite: it is *type-based*, consulting the scrutinee's **inferred**
    /// type and computing the residual via `difference` (ADR 0102 §1) —
    /// `difference(scrutinee_type, covered)`. The two checks run independently,
    /// side by side, and neither suppresses the other.
    ///
    /// **Severity is `Warning`, never `Error`** (ADR 0102 §4 / ADR 0100):
    /// gradual-typing annotations are not runtime-enforced, so a "provably
    /// exhaustive" static claim can never be a soundness guarantee — an FFI
    /// call typed `#north | #south` can still return `#west` at runtime.
    ///
    /// **Gating:** see [`is_closed_singleton_union`](Self::is_closed_singleton_union).
    ///
    /// **Known discoverability cliff** (ADR 0102 §4, documented here rather
    /// than fixed): this warning silently disappears the moment inference
    /// *widens* the scrutinee — one `Dynamic`-returning arm upstream, a
    /// reassignment to a wider type, or annotating the variable as bare
    /// `Symbol` — and the user has no way to distinguish "provably exhaustive"
    /// from "the checker gave up". An opt-in `match:` assertion (analogous to
    /// TypeScript's `satisfies never` idiom) is the natural follow-up; it is
    /// deliberately out of scope for this ADR so the check stays advisory-only.
    pub(super) fn check_singleton_match_exhaustiveness(
        &mut self,
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        match_span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        let residual = if Self::is_closed_singleton_union(scrutinee_ty) {
            Self::singleton_match_residual(scrutinee_ty, arms, &self.structural_cx())
        } else if Self::is_closed_leaf_type_union(scrutinee_ty, arms, hierarchy)
            && Self::arms_use_nil_or_type_pattern(arms)
        {
            Self::nil_or_type_match_residual(scrutinee_ty, arms, &self.cx(hierarchy))
        } else {
            return;
        };
        let Some((residual_display, missing)) = residual else {
            return;
        };
        let missing_str = Self::format_missing_members(&missing);
        let verb = if missing.len() == 1 { "is" } else { "are" };

        self.diagnostics.push(
            Diagnostic::warning(
                format!(
                    "non-exhaustive match: {missing_str} {verb} not handled \
                     (residual type: `{residual_display}`)"
                ),
                match_span,
            )
            .with_hint(
                "Add an arm for the remaining case(s), or a `_ ->` wildcard \
                 to handle them."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type)
            .with_subject(Self::match_scrutinee_subject(scrutinee_ty)),
        );
    }

    /// ADR 0106: `matchExhaustive:` — an opt-in **assertion** that a
    /// `match:` is provably exhaustive, at asserted `Error` severity (the user
    /// opted in by writing `matchExhaustive:` instead of `match:`, so ADR
    /// 0100's "escalation to a build-failing error is always opt-in" rule is
    /// satisfied here, not violated).
    ///
    /// **Distinct from, and does not replace,**
    /// [`check_singleton_match_exhaustiveness`](Self::check_singleton_match_exhaustiveness)
    /// (the advisory `Warning` path for plain `match:`), which is
    /// unchanged and still runs whenever `exhaustive` is `false` — see the
    /// call site in `infer_expr`'s `Expression::Match` arm.
    ///
    /// Two failure modes, both `Error`:
    /// - **Residual non-empty on a closed singleton union**: same residual
    ///   computation as the advisory check, naming the uncovered members.
    /// - **Scrutinee is not a *known-closed* singleton union at all**
    ///   (`Dynamic`, an open/bare `Symbol`, a `Negation` co-finite set, a
    ///   union with any non-singleton member, or an ordinary nominal type) —
    ///   the assertion cannot be verified, so it fails loudly rather than
    ///   silently downgrading to advisory. This is the behaviour
    ///   ADR 0102 §4 leaves as a "known discoverability cliff": once the
    ///   scrutinee widens, `matchExhaustive:` stops being provable and must
    ///   say so, not go quiet.
    pub(super) fn check_asserted_match_exhaustiveness(
        &mut self,
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        match_span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        let residual = if Self::is_closed_singleton_union(scrutinee_ty) {
            Self::singleton_match_residual(scrutinee_ty, arms, &self.structural_cx())
        } else if Self::is_closed_leaf_type_union(scrutinee_ty, arms, hierarchy)
            && Self::arms_use_nil_or_type_pattern(arms)
        {
            Self::nil_or_type_match_residual(scrutinee_ty, arms, &self.cx(hierarchy))
        } else if Self::is_list_pattern_match(scrutinee_ty, arms) {
            // BT-5301: a `List` is `#()` or `#(h | t)`.
            self.check_list_asserted(arms, match_span);
            return;
        } else if Self::is_result_constructor_match(scrutinee_ty, arms) {
            // BT-5278: `Result(T, E)` is a closed pair (`ok:` / `error:`).
            self.check_result_asserted(scrutinee_ty, arms, match_span, hierarchy);
            return;
        } else {
            let ty_display = scrutinee_ty.display_for_diagnostic().unwrap_or_default();
            self.diagnostics.push(
                Diagnostic::error(
                    format!(
                        "cannot verify `matchExhaustive:` is exhaustive — scrutinee type \
                         `{ty_display}` is not a closed union of symbol singletons, \
                         `nil`, or concrete leaf classes, nor a `List` or `Result`"
                    ),
                    match_span,
                )
                .with_hint(
                    "matchExhaustive: only proves exhaustiveness over a closed union of \
                     `#symbol` singletons (e.g. `x :: #north | #south`), a closed \
                     `Known | Nil` union covered by `nil`/`Type` patterns (e.g. \
                     `x :: String | Nil`), a `List` covered by `#()` / `#(h | t)` patterns, \
                     or a `Result` covered by `Result ok:` / `Result error:` patterns. \
                     Annotate the scrutinee with such a type, or use `match:` if \
                     exhaustiveness cannot be guaranteed statically."
                        .to_string(),
                )
                .with_category(DiagnosticCategory::Type)
                .with_subject(Self::match_scrutinee_subject(scrutinee_ty)),
            );
            return;
        };

        let Some((residual_display, missing)) = residual else {
            return;
        };
        let missing_str = Self::format_missing_members(&missing);
        let verb = if missing.len() == 1 { "is" } else { "are" };

        self.diagnostics.push(
            Diagnostic::error(
                format!(
                    "non-exhaustive matchExhaustive: {missing_str} {verb} not handled \
                     (residual type: `{residual_display}`)"
                ),
                match_span,
            )
            .with_hint(
                "Add an arm for the remaining case(s), or a `_ ->` wildcard \
                 to handle them."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type)
            .with_subject(Self::match_scrutinee_subject(scrutinee_ty)),
        );
    }

    /// BT-5301: scrutinee is a `List` (any element type) and every arm is a
    /// list pattern, a wildcard, or a variable binding.
    fn is_list_pattern_match(scrutinee_ty: &InferredType, arms: &[MatchArm]) -> bool {
        matches!(scrutinee_ty, InferredType::Known { class_name, .. }
            if WellKnownClass::List.is(class_name))
            && arms
                .iter()
                .any(|a| matches!(a.pattern, Pattern::List { .. }))
            && arms.iter().all(|a| {
                matches!(
                    a.pattern,
                    Pattern::List { .. } | Pattern::Wildcard(_) | Pattern::Variable(_)
                )
            })
    }

    /// BT-5301: the list lengths an unguarded arm pattern matches whatever
    /// the elements are, or `None` when the arm is refutable for some list
    /// of its length (a literal, tuple or type element, a guard). A nested
    /// tail list (`#(a | #(b | t))`) counts as its flattened form
    /// (`#(a, b | t)`).
    fn list_arm_coverage(pattern: &Pattern) -> Option<ListCoverage> {
        let irrefutable = |p: &Pattern| matches!(p, Pattern::Wildcard(_) | Pattern::Variable(_));
        match pattern {
            Pattern::Wildcard(_) | Pattern::Variable(_) => Some(ListCoverage::AtLeast(0)),
            Pattern::List { elements, tail, .. } => {
                if !elements.iter().all(irrefutable) {
                    return None;
                }
                let n = elements.len();
                match tail.as_deref() {
                    None => Some(ListCoverage::Exactly(n)),
                    Some(t) => Self::list_arm_coverage(t).map(|inner| inner.shifted(n)),
                }
            }
            _ => None,
        }
    }

    /// BT-5301: `matchExhaustive:` over a `List`.
    ///
    /// Each unguarded arm covers either exactly `n` elements (`#()`,
    /// `#(a, b)`) or at least `n` (`#(h | t)`, `_`). The match is exhaustive
    /// when every length below the smallest open arm's `n` has an exact arm,
    /// so `#()` plus `#(h | t)` is exhaustive. An arm seen after full coverage
    /// is flagged unreachable. The missing shapes are named in the error.
    fn check_list_asserted(&mut self, arms: &[MatchArm], match_span: Span) {
        let mut lengths = ListLengths::default();
        for arm in arms {
            if lengths.are_all() {
                self.diagnostics.push(
                    Diagnostic::warning(
                        "unreachable arm: the arms above already cover every `List`",
                        arm.pattern.span(),
                    )
                    .with_category(DiagnosticCategory::Type),
                );
                continue;
            }
            lengths.add(arm);
        }
        if lengths.are_all() {
            return;
        }
        let ListLengths { exact, open } = lengths;
        let bound = open.unwrap_or_else(|| exact.iter().max().map_or(0, |m| m + 1));
        let mut missing: Vec<String> = (0..bound)
            .filter(|k| !exact.contains(k))
            .map(|k| ListCoverage::Exactly(k).display())
            .collect();
        if open.is_none() {
            missing.push(ListCoverage::AtLeast(bound).display());
        }
        let missing_str = missing
            .iter()
            .map(|m| format!("`{m}`"))
            .collect::<Vec<_>>()
            .join(", ");
        self.diagnostics.push(
            Diagnostic::error(
                format!("non-exhaustive matchExhaustive: `List` shape {missing_str} not handled"),
                match_span,
            )
            .with_hint(
                "Add an arm for each missing shape, e.g. `#() -> ...` and `#(h | t) -> ...`, \
                 or a `_ ->` wildcard."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type),
        );
    }

    /// BT-5278: scrutinee is a `Result` and every arm is a `Result`
    /// constructor pattern, a wildcard, or a variable binding.
    fn is_result_constructor_match(scrutinee_ty: &InferredType, arms: &[MatchArm]) -> bool {
        matches!(scrutinee_ty, InferredType::Known { class_name, .. }
            if class_name.as_str() == WellKnownClass::Result.as_str())
            && arms
                .iter()
                .any(|a| matches!(a.pattern, Pattern::Constructor { .. }))
            && arms.iter().all(|a| match &a.pattern {
                Pattern::Constructor { class, .. } => {
                    class.name.as_str() == WellKnownClass::Result.as_str()
                }
                Pattern::Wildcard(_) | Pattern::Variable(_) => true,
                _ => false,
            })
    }

    /// BT-5278: `matchExhaustive:` over a closed `Result` pair.
    ///
    /// Walks the arms in order tracking which of `ok:` / `error:` are covered
    /// by an *unguarded* arm that matches every value of the variant (a
    /// variable or `_` sub-pattern), or whether an unguarded catch-all already
    /// covers everything. An arm seen after full coverage is flagged
    /// unreachable. Coverage gaps are reported by the pattern-based
    /// `check_match_exhaustiveness` validator (no arm, or only refutable nested
    /// patterns) and by [`Self::check_result_type_pattern_coverage`] (only type
    /// patterns the scrutinee's type does not guarantee), which runs for plain
    /// `match:` too, so the user does not see the same error twice.
    fn check_result_asserted(
        &mut self,
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        match_span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        let all = crate::semantic_analysis::validators::sealed_type_all_constructors("Result")
            .unwrap_or(&[]);
        let mut covered: Vec<&str> = Vec::new();
        let mut full = false;
        for arm in arms {
            if full {
                self.diagnostics.push(
                    Diagnostic::warning(
                        "unreachable arm: `ok:` and `error:` already cover every `Result`",
                        arm.pattern.span(),
                    )
                    .with_category(DiagnosticCategory::Type),
                );
                continue;
            }
            if arm.guard.is_some() {
                continue;
            }
            match &arm.pattern {
                Pattern::Wildcard(_) | Pattern::Variable(_) => full = true,
                // Only an arm that matches every value counts here: a type
                // pattern is a runtime class test and an annotation is not
                // enforced at runtime, so a later fallback arm is still live.
                Pattern::Constructor { keywords, .. }
                    if keywords.len() == 1
                        && crate::semantic_analysis::validators::constructor_arm_coverage(
                            keywords,
                        ) == crate::semantic_analysis::validators::ConstructorArmCoverage::Total =>
                {
                    let sel = keywords[0].0.name.as_str();
                    if !covered.contains(&sel) {
                        covered.push(sel);
                    }
                    full = all.iter().all(|s| covered.contains(s));
                }
                _ => {}
            }
        }
        self.check_result_type_pattern_coverage(scrutinee_ty, arms, match_span, hierarchy);
    }

    /// The sub-patterns of the unguarded arms for one `Result` variant
    /// (`selector` is `ok:` or `error:`).
    fn result_variant_arms<'a>(
        arms: &'a [MatchArm],
        selector: &str,
    ) -> Vec<&'a [(crate::ast::Identifier, Pattern)]> {
        arms.iter()
            .filter(|a| a.guard.is_none())
            .filter_map(|a| match &a.pattern {
                Pattern::Constructor {
                    class, keywords, ..
                } if class.name.as_str() == WellKnownClass::Result.as_str()
                    && keywords.len() == 1
                    && keywords[0].0.name.as_str() == selector =>
                {
                    Some(keywords.as_slice())
                }
                _ => None,
            })
            .collect()
    }

    /// BT-7435: whether the unguarded `arms` match every value of the
    /// scrutinee, given the type `unmatched` that is left of it after each
    /// arm took off its own class or value ([`Self::left_by_pattern`]). A
    /// `List` and a `Result` are matched by several arms together, which that
    /// type can't show.
    pub(super) fn arms_cover(unmatched: &InferredType, arms: &[MatchArm], cx: &TypeCx<'_>) -> bool {
        match unmatched {
            InferredType::Never => true,
            InferredType::Union { members, .. } => members
                .iter()
                .all(|member| Self::arms_cover(member, arms, cx)),
            InferredType::Known { class_name, .. } if WellKnownClass::List.is(class_name) => {
                let mut lengths = ListLengths::default();
                for arm in arms {
                    lengths.add(arm);
                }
                lengths.are_all()
            }
            InferredType::Known { class_name, .. } if WellKnownClass::Result.is(class_name) => {
                crate::semantic_analysis::validators::sealed_type_all_constructors(
                    WellKnownClass::Result.as_str(),
                )
                .unwrap_or(&[])
                .iter()
                .all(|selector| {
                    let variant_arms = Self::result_variant_arms(arms, selector);
                    Self::result_variant_covered(unmatched, selector, &variant_arms, cx)
                })
            }
            _ => false,
        }
    }

    /// BT-5725: whether the unguarded arms for one `Result` variant
    /// (`selector` is `ok:` or `error:`) together match every value of it.
    ///
    /// An arm whose sub-pattern is a variable or `_` always does. Otherwise
    /// the classes of the variant's type-pattern and `nil` sub-patterns are
    /// subtracted from the payload type (`T` for `ok:`, `E` for `error:`) of
    /// every `Result` member of the scrutinee type, with the same
    /// [`InferredType::difference`] the `nil`/`Type` arm check uses (so a
    /// subclass, a union split across several arms, and a symbol singleton
    /// under `s :: Symbol` are all covered). An unknown scrutinee or payload
    /// type proves nothing.
    fn result_variant_covered(
        scrutinee_ty: &InferredType,
        selector: &str,
        variant_arms: &[&[(crate::ast::Identifier, Pattern)]],
        cx: &TypeCx<'_>,
    ) -> bool {
        use crate::semantic_analysis::validators::{
            ConstructorArmCoverage, constructor_arm_coverage,
        };
        let mut covered: Vec<InferredType> = Vec::new();
        for keywords in variant_arms {
            match constructor_arm_coverage(keywords) {
                ConstructorArmCoverage::Total => return true,
                // `x :: Object` is an unchecked pattern: it matches anything.
                ConstructorArmCoverage::IfTypeGuarantees(class)
                    if class == WellKnownClass::Object.as_str() =>
                {
                    return true;
                }
                ConstructorArmCoverage::IfTypeGuarantees(class) => {
                    covered.push(InferredType::known(class));
                }
                ConstructorArmCoverage::Refutable => {
                    if matches!(keywords[0].1, Pattern::Nil(_)) {
                        covered.push(InferredType::known(
                            WellKnownClass::UndefinedObject.as_str(),
                        ));
                    }
                }
            }
        }
        let index = match selector {
            "ok:" => 0,
            "error:" => 1,
            _ => return false,
        };
        let is_result = |ty: &&InferredType| {
            matches!(ty, InferredType::Known { class_name, .. }
                if class_name.as_str() == WellKnownClass::Result.as_str())
        };
        // A `Result(T, E) | Nil` scrutinee: the `Result` members are the ones a
        // `Result` constructor arm can see; other members are other arms' job.
        let result_members: Vec<&InferredType> = match scrutinee_ty {
            InferredType::Union { members, .. } => members.iter().filter(is_result).collect(),
            ty => std::iter::once(ty).filter(is_result).collect(),
        };
        if result_members.is_empty() || covered.is_empty() {
            return false;
        }
        let covered_ty = InferredType::union_of(&covered);
        result_members.iter().all(|member| {
            let InferredType::Known { type_args, .. } = member else {
                return false;
            };
            let Some(payload) = type_args.get(index) else {
                return false;
            };
            // A `#sym` singleton is a `Symbol` instance, so a `Symbol` type
            // pattern matches it; `difference` treats singletons as values,
            // so widen each singleton member to `Symbol` first.
            let widen = |t: &InferredType| match t {
                InferredType::Singleton { .. } => InferredType::known("Symbol"),
                other => other.clone(),
            };
            let payload = match payload {
                InferredType::Union { members, .. } => {
                    InferredType::union_of(&members.iter().map(widen).collect::<Vec<_>>())
                }
                other => widen(other),
            };
            let residual = InferredType::difference(
                &payload,
                &covered_ty,
                super::TypeProvenance::Inferred(Span::default()),
                cx,
            );
            matches!(residual, InferredType::Never)
        })
    }

    /// BT-5725: `match:` / `matchExhaustive:` over `Result` where a variant is
    /// matched by type-pattern arms (`Result ok: n :: Integer`) and no arm
    /// that matches every value.
    ///
    /// The pattern-based validator cannot see types, so it counts such an arm
    /// as covering and leaves the proof here. The arms cover the variant only
    /// when the scrutinee's type guarantees it (see
    /// [`Self::result_variant_covered`]); otherwise other values of the
    /// variant fall through at runtime, and this reports the same
    /// "non-exhaustive" error the validator reports for other refutable nested
    /// patterns.
    pub(super) fn check_result_type_pattern_coverage(
        &mut self,
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        match_span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        use crate::semantic_analysis::validators::{
            ConstructorArmCoverage, constructor_arm_coverage, has_unguarded_catch_all,
            sealed_type_all_constructors,
        };
        if has_unguarded_catch_all(arms) {
            return;
        }
        let all = sealed_type_all_constructors(WellKnownClass::Result.as_str()).unwrap_or(&[]);
        let unproven: Vec<&str> = all
            .iter()
            .copied()
            .filter(|sel| {
                let variant_arms = Self::result_variant_arms(arms, sel);
                let has_type_arm = variant_arms.iter().any(|kws| {
                    matches!(
                        constructor_arm_coverage(kws),
                        ConstructorArmCoverage::IfTypeGuarantees(_)
                    )
                });
                has_type_arm
                    && !Self::result_variant_covered(
                        scrutinee_ty,
                        sel,
                        &variant_arms,
                        &self.cx(hierarchy),
                    )
            })
            .collect();
        if unproven.is_empty() {
            return;
        }
        let ty_display = scrutinee_ty
            .display_for_diagnostic()
            .unwrap_or_else(|| "unknown".into());
        self.diagnostics.push(
            Diagnostic::error(
                format!(
                    "Non-exhaustive match: on sealed type `Result` — {} {} only matched by a \
                     type pattern that the scrutinee type `{ty_display}` does not guarantee.",
                    unproven.join(", "),
                    if unproven.len() == 1 { "is" } else { "are" },
                ),
                match_span,
            )
            .with_hint(
                "Add an arm that binds the whole value (e.g. `Result ok: v`) or a wildcard \
                 `_ ->` arm, or annotate the scrutinee so its type guarantees the class \
                 (e.g. `r :: Result(Integer, Error)`)."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type)
            .with_subject(Self::match_scrutinee_subject(scrutinee_ty)),
        );
    }

    /// Shared residual computation for both the advisory and
    /// asserted singleton-union `match:` exhaustiveness checks.
    ///
    /// Callers must already have checked
    /// [`is_closed_singleton_union`](Self::is_closed_singleton_union) —
    /// this function assumes `scrutinee_ty` is one.
    ///
    /// Returns `None` when the match is exhaustive (an unguarded
    /// wildcard/variable-binding arm, or a `Never` residual after subtracting
    /// covered singleton arms). Otherwise returns `(residual_display,
    /// missing_members)`.
    fn singleton_match_residual(
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        cx: &TypeCx<'_>,
    ) -> Option<(EcoString, Vec<EcoString>)> {
        // An unguarded wildcard arm is full coverage — mirrors the
        // sealed-constructor-pattern check's suppression rule. An unguarded variable-binding arm (`x -> ...`)
        // always matches too, so it counts the same. A *guarded* catch-all
        // (`_ when: [cond] -> ...`) does NOT guarantee coverage of the
        // remaining cases.
        if arms.iter().any(MatchArm::matches_every_value) {
            return None;
        }

        // Collect covered singletons from unguarded symbol-literal arms only —
        // a guarded arm (`#north when: [cond] -> ...`) does not guarantee
        // coverage of that variant, same rule as the sealed-constructor
        // check's constructor-arm coverage.
        let mut covered: Vec<InferredType> = Vec::new();
        for arm in arms {
            if arm.guard.is_some() {
                continue;
            }
            if let Pattern::Literal(Literal::Symbol(name), _) = &arm.pattern {
                covered.push(InferredType::singleton(name.clone()));
            }
        }

        let provenance = super::TypeProvenance::Inferred(Span::default());
        let covered_ty = InferredType::union_of(&covered);
        // Singleton scrutinees only (guaranteed by `is_closed_singleton_union`
        // callers) — singletons are never hierarchy entries, so no hierarchy
        // is needed here.
        let residual = InferredType::difference(scrutinee_ty, &covered_ty, provenance, cx);

        // `Never` residual ⇒ every member is covered ⇒ exhaustive.
        if matches!(residual, InferredType::Never) {
            return None;
        }
        Some(Self::residual_missing(&residual))
    }

    /// ADR 0107 Phase A: shared residual computation for `nil`/
    /// `Type`-pattern coverage over a closed `Known | Nil` union or a small
    /// closed union of concrete leaf classes (see
    /// [`is_closed_leaf_type_union`](Self::is_closed_leaf_type_union), which
    /// callers must already have checked). Structurally mirrors
    /// [`singleton_match_residual`](Self::singleton_match_residual) — same
    /// unguarded-wildcard/variable-binding full-coverage rule, same
    /// guarded-arm-does-not-count rule — but collects covered members from
    /// unguarded `Pattern::Nil` and `Pattern::Type` arms instead of `#symbol`
    /// literal arms, and passes `hierarchy` into `difference` since the
    /// covered members are nominal classes (subclass relationships matter),
    /// unlike bare singletons.
    ///
    /// Returns `None` when the match is exhaustive, otherwise
    /// `(residual_display, missing_members)` — identical shape to
    /// `singleton_match_residual`'s result, so both share one caller-side
    /// diagnostic-emission path.
    fn nil_or_type_match_residual(
        scrutinee_ty: &InferredType,
        arms: &[MatchArm],
        cx: &TypeCx<'_>,
    ) -> Option<(EcoString, Vec<EcoString>)> {
        // Same full-coverage rule as `singleton_match_residual`: an unguarded
        // wildcard or variable-binding arm always matches.
        if crate::semantic_analysis::validators::has_unguarded_catch_all(arms) {
            return None;
        }

        // Collect covered members from unguarded `nil`/`Type` arms only — a
        // guarded arm (`nil when: [cond] -> ...`, `s :: String when: [...] ->
        // ...`) does not guarantee coverage, same rule as every other
        // exhaustiveness check in this file.
        let mut covered: Vec<InferredType> = Vec::new();
        for arm in arms {
            if arm.guard.is_some() {
                continue;
            }
            match &arm.pattern {
                Pattern::Nil(_) => {
                    covered.push(InferredType::known(
                        WellKnownClass::UndefinedObject.as_str(),
                    ));
                }
                Pattern::Type { class, .. } => {
                    covered.push(InferredType::known(class.name.clone()));
                }
                _ => {}
            }
        }

        let provenance = super::TypeProvenance::Inferred(Span::default());
        let covered_ty = InferredType::union_of(&covered);
        // Unlike bare singletons, covered members here are nominal classes —
        // pass `hierarchy` so `difference` can reason about subclass
        // relationships: a `b :: Binary` arm covers a `String` member
        // (BT-4228, `String <: Binary`).
        let residual = InferredType::difference(scrutinee_ty, &covered_ty, provenance, cx);

        // `Never` residual ⇒ every member is covered ⇒ exhaustive.
        if matches!(residual, InferredType::Never) {
            return None;
        }
        Some(Self::residual_missing(&residual))
    }

    /// Shared "what's left over" extraction for both
    /// [`singleton_match_residual`](Self::singleton_match_residual) and
    /// [`nil_or_type_match_residual`](Self::nil_or_type_match_residual):
    /// renders `residual` for the diagnostic message, and lists its member
    /// class names — through
    /// [`InferredType::class_name_for_diagnostic`], so a residual `Nil`
    /// member (internally `UndefinedObject`) always renders as `Nil` in the
    /// missing-members list, matching `residual_display`'s own rendering.
    fn residual_missing(residual: &InferredType) -> (EcoString, Vec<EcoString>) {
        let residual_display = residual.display_for_diagnostic().unwrap_or_default();
        let missing: Vec<EcoString> = match residual {
            InferredType::Union { members, .. } => members
                .iter()
                .filter_map(InferredType::source_name)
                .map(|name| InferredType::class_name_for_diagnostic(&name))
                .collect(),
            InferredType::Known { .. } | InferredType::Singleton { .. } => residual
                .source_name()
                .map(|name| InferredType::class_name_for_diagnostic(&name))
                .into_iter()
                .collect(),
            // Not reachable in practice: `difference` over a union of bare
            // singletons or concrete classes only ever normalises to `Never`,
            // a single `Known`, or a `Union` of `Known`s — but stay
            // conservative rather than panicking if the algebra's normal form
            // ever changes.
            _ => vec![],
        };
        (residual_display, missing)
    }

    /// The [`DiagnosticSubject::MatchScrutinee`] of an exhaustiveness
    /// diagnostic: every class the scrutinee type names, union members and
    /// type arguments included, spelled as the diagnostic spells it.
    fn match_scrutinee_subject(scrutinee_ty: &InferredType) -> DiagnosticSubject {
        fn collect(ty: &InferredType, out: &mut Vec<EcoString>) {
            match ty {
                InferredType::Known {
                    class_name,
                    type_args,
                    ..
                } => {
                    out.push(InferredType::class_name_for_diagnostic(class_name.as_str()));
                    for arg in type_args {
                        collect(arg, out);
                    }
                }
                InferredType::Union { members, .. } => {
                    for member in members {
                        collect(member, out);
                    }
                }
                InferredType::Meta { class_name, .. } => {
                    out.push(InferredType::class_name_for_diagnostic(class_name.as_str()));
                }
                _ => {}
            }
        }
        let mut classes = Vec::new();
        collect(scrutinee_ty, &mut classes);
        classes.sort();
        classes.dedup();
        DiagnosticSubject::MatchScrutinee { classes }
    }

    /// Formats a list of missing singleton member names as a
    /// backtick-quoted, comma-separated list for a diagnostic message.
    fn format_missing_members(missing: &[EcoString]) -> String {
        missing
            .iter()
            .map(|m| format!("`{m}`"))
            .collect::<Vec<_>>()
            .join(", ")
    }
}

/// BT-5301: the list lengths one `matchExhaustive:` arm covers.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ListCoverage {
    /// A list of exactly this many elements (`#()`, `#(a, b)`).
    Exactly(usize),
    /// A list of at least this many elements (`#(h | t)`, `_`).
    AtLeast(usize),
}

/// The list lengths a run of `match:` arms covers together.
#[derive(Debug, Default)]
struct ListLengths {
    /// The lengths an arm matches exactly.
    exact: Vec<usize>,
    /// The smallest length from which on an arm matches every list.
    open: Option<usize>,
}

impl ListLengths {
    /// Add what `arm` covers: nothing if it has a guard or tests an element.
    fn add(&mut self, arm: &MatchArm) {
        if arm.guard.is_some() {
            return;
        }
        match TypeChecker::list_arm_coverage(&arm.pattern) {
            Some(ListCoverage::Exactly(n)) => self.exact.push(n),
            Some(ListCoverage::AtLeast(n)) => {
                self.open = Some(self.open.map_or(n, |m| m.min(n)));
            }
            None => {}
        }
    }

    /// Whether every list is covered.
    fn are_all(&self) -> bool {
        self.open
            .is_some_and(|m| (0..m).all(|k| self.exact.contains(&k)))
    }
}

impl ListCoverage {
    /// The coverage of a pattern behind `n` more leading elements.
    fn shifted(self, n: usize) -> Self {
        match self {
            Self::Exactly(k) => Self::Exactly(k + n),
            Self::AtLeast(k) => Self::AtLeast(k + n),
        }
    }

    /// The list pattern that covers exactly this shape: `#()`,
    /// `#(_, _)`, `#(_ | _)`.
    fn display(self) -> String {
        match self {
            Self::Exactly(n) => format!("#({})", vec!["_"; n].join(", ")),
            Self::AtLeast(0) => "_".to_string(),
            Self::AtLeast(n) => format!("#({} | _)", vec!["_"; n].join(", ")),
        }
    }
}
