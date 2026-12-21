// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0106: opt-in **asserted** `matchExhaustive:` exhaustiveness.
//!
//! Covers the two `Error`-severity failure modes — a non-empty residual on a
//! closed singleton union, and a non-closed scrutinee (the "cannot verify"
//! loud failure) — plus the regression pin that the advisory `match:`
//! (`Warning`, never `Error`) is completely unaffected by this change.
//!
//! Mirrors the fixture/helper shape of `singleton_match_exhaustiveness.rs`
//! (the advisory test file this one sits beside) so the two suites read as a
//! matched pair.

use super::super::*;
use super::common::*;

use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::type_checker::TypeCx;
use crate::source_analysis::Severity;
use crate::test_helpers::test_support::wildcard_arm;

// ── Fixtures ────────────────────────────────────────────────────────────

/// An unguarded `#name -> body` match arm.
fn sym_arm(name: &str, body: Expression) -> MatchArm {
    MatchArm::new(
        Pattern::Literal(Literal::Symbol(name.into()), span()),
        body,
        span(),
    )
}

fn asserted_match_expr(value: Expression, arms: Vec<MatchArm>) -> Expression {
    Expression::Match {
        value: Box::new(value),
        arms,
        exhaustive: true,
        span: span(),
    }
}

fn plain_match_expr(value: Expression, arms: Vec<MatchArm>) -> Expression {
    Expression::Match {
        value: Box::new(value),
        arms,
        exhaustive: false,
        span: span(),
    }
}

fn compass_type() -> InferredType {
    InferredType::simple_union(&["#north", "#south", "#east", "#west"])
}

/// Runs inference over an *asserted* `matchExhaustive:` and returns every
/// diagnostic produced (there is at most one: exhaustiveness either passes
/// silently or reports exactly one `Error`).
fn asserted_diagnostics(scrutinee_ty: InferredType, arms: Vec<MatchArm>) -> Vec<Diagnostic> {
    let hierarchy = ClassHierarchy::with_builtins();

    let expr = asserted_match_expr(var("compass"), arms);

    let (_, diags) = infer_with_diags(&expr, &hierarchy, &[("compass", scrutinee_ty)]);
    diags
}

/// Runs inference over the equivalent *advisory* `match:` (same scrutinee
/// and arms, `exhaustive: false`) and returns every "non-exhaustive"
/// warning — used to pin that the advisory path is untouched.
fn advisory_warnings(scrutinee_ty: InferredType, arms: Vec<MatchArm>) -> Vec<Diagnostic> {
    let hierarchy = ClassHierarchy::with_builtins();
    let mut session = InferSession::new();
    session.env.set_local("compass", scrutinee_ty);
    let expr = plain_match_expr(var("compass"), arms);

    let _ = session.infer(&expr, &hierarchy);
    session
        .checker
        .diagnostics()
        .iter()
        .filter(|d| d.message.contains("non-exhaustive"))
        .cloned()
        .collect()
}

// ── Residual computation / firing (Error, not Warning) ──────────────────

/// The asserted counterpart of the ADR 0102 §4 headline example: three of
/// four compass directions covered — `#west` is missing, so `matchExhaustive:`
/// fails at `Error` severity (not `Warning`).
#[test]
fn missing_one_member_of_four_errors_naming_it() {
    let diags = asserted_diagnostics(
        compass_type(),
        vec![
            sym_arm("north", str_lit("up")),
            sym_arm("south", str_lit("down")),
            sym_arm("east", str_lit("right")),
        ],
    );
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic, got: {diags:?}"
    );
    assert_eq!(
        diags[0].severity,
        Severity::Error,
        "matchExhaustive: must be Error, not Warning: {diags:?}"
    );
    assert!(
        diags[0].message.contains("#west"),
        "message should name the missing member #west: {}",
        diags[0].message
    );
    assert!(
        diags[0].message.contains("residual type"),
        "message should report the residual type: {}",
        diags[0].message
    );
    assert!(
        diags[0].message.contains("matchExhaustive:"),
        "message should name the matchExhaustive: keyword: {}",
        diags[0].message
    );
}

/// All four members covered — the residual is `Never`, so `matchExhaustive:`
/// is silently confirmed (no diagnostic at all — success is quiet).
#[test]
fn full_coverage_no_diagnostic() {
    let diags = asserted_diagnostics(
        compass_type(),
        vec![
            sym_arm("north", str_lit("up")),
            sym_arm("south", str_lit("down")),
            sym_arm("east", str_lit("right")),
            sym_arm("west", str_lit("left")),
        ],
    );
    assert!(
        diags.is_empty(),
        "expected no diagnostic with full coverage, got: {diags:?}"
    );
}

/// An unguarded `_ ->` wildcard arm is full coverage under `matchExhaustive:`
/// too — a wildcard *does* handle every remaining case, so the assertion
/// legitimately passes.
#[test]
fn unguarded_wildcard_satisfies_assertion() {
    let diags = asserted_diagnostics(
        compass_type(),
        vec![
            sym_arm("north", str_lit("up")),
            wildcard_arm(str_lit("other")),
        ],
    );
    assert!(
        diags.is_empty(),
        "expected no diagnostic: unguarded wildcard satisfies the assertion, got: {diags:?}"
    );
}

// ── Non-closed scrutinee: the "cannot verify" loud failure ──────────────

/// `Dynamic` scrutinee — the assertion cannot be verified, so it fails
/// loudly at `Error` severity (the opposite of the advisory path's silence).
#[test]
fn dynamic_scrutinee_errors_loudly() {
    let diags = asserted_diagnostics(
        InferredType::Dynamic(DynamicReason::Unknown),
        vec![sym_arm("north", str_lit("up"))],
    );
    assert_eq!(
        diags.len(),
        1,
        "Dynamic scrutinee under matchExhaustive: must error, got: {diags:?}"
    );
    assert_eq!(diags[0].severity, Severity::Error);
    assert!(
        diags[0].message.contains("cannot verify"),
        "message should explain the assertion could not be verified: {}",
        diags[0].message
    );
}

/// A bare, open `Symbol` (not a closed union of specific singletons) cannot
/// be proven exhaustive either — `Error`, not silence.
#[test]
fn bare_open_symbol_scrutinee_errors_loudly() {
    let diags = asserted_diagnostics(
        InferredType::known("Symbol"),
        vec![sym_arm("north", str_lit("up"))],
    );
    assert_eq!(diags.len(), 1, "expected one error, got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Error);
    assert!(diags[0].message.contains("Symbol"));
}

/// A `Negation` scrutinee (`Symbol \ #foo`) is open-ended — cannot verify,
/// `Error`.
#[test]
fn negation_scrutinee_errors_loudly() {
    let negation = InferredType::difference(
        &InferredType::known("Symbol"),
        &InferredType::singleton("foo"),
        TypeProvenance::Inferred(Span::default()),
        &TypeCx::structural(),
    );
    assert!(
        matches!(negation, InferredType::Negation { .. }),
        "fixture sanity check: expected a Negation, got: {negation:?}"
    );
    let diags = asserted_diagnostics(negation, vec![sym_arm("bar", str_lit("x"))]);
    assert_eq!(diags.len(), 1, "expected one error, got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Error);
}

/// A union containing any non-singleton member (e.g. a `Dynamic` arm) is not
/// a closed singleton union — cannot verify, `Error`.
#[test]
fn union_with_non_singleton_member_errors_loudly() {
    let mixed = InferredType::Union {
        members: vec![
            InferredType::singleton("north"),
            InferredType::Dynamic(DynamicReason::Unknown),
        ],
        provenance: TypeProvenance::Inferred(Span::default()),
    };
    let diags = asserted_diagnostics(mixed, vec![sym_arm("north", str_lit("up"))]);
    assert_eq!(diags.len(), 1, "expected one error, got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Error);
}

/// A union of ordinary classes (no singletons) cannot be proven exhaustive
/// by this checker — `Error`, naming the actual inferred type so the user
/// knows why.
#[test]
fn union_of_ordinary_classes_errors_loudly() {
    let diags = asserted_diagnostics(
        InferredType::simple_union(&["Integer", "String"]),
        vec![sym_arm("north", str_lit("up"))],
    );
    assert_eq!(diags.len(), 1, "expected one error, got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Error);
    assert!(diags[0].message.contains("Integer"));
}

// ── Regression: advisory `match:` path is completely unchanged ──────────

/// The same scrutinee/arms that make `matchExhaustive:` fail at `Error`
/// severity still produce only a `Warning` under plain `match:` — its
/// advisory path is untouched by this feature.
#[test]
fn advisory_match_still_warns_not_errors_for_same_gap() {
    let arms = vec![
        sym_arm("north", str_lit("up")),
        sym_arm("south", str_lit("down")),
        sym_arm("east", str_lit("right")),
    ];
    let warnings = advisory_warnings(compass_type(), arms);
    assert_eq!(warnings.len(), 1, "expected one warning, got: {warnings:?}");
    assert_eq!(
        warnings[0].severity,
        Severity::Warning,
        "advisory match: must stay Warning, got: {warnings:?}"
    );
    assert!(warnings[0].message.contains("#west"));
    // The advisory message must not be confused with the asserted one.
    assert!(!warnings[0].message.contains("matchExhaustive:"));
}

/// A `Dynamic` scrutinee stays completely silent under plain `match:` — the
/// advisory check's ADR 0100 conservatism is unaffected by adding the
/// asserted path.
#[test]
fn advisory_match_still_silent_on_dynamic_scrutinee() {
    let warnings = advisory_warnings(
        InferredType::Dynamic(DynamicReason::Unknown),
        vec![sym_arm("north", str_lit("up"))],
    );
    assert!(
        warnings.is_empty(),
        "Dynamic scrutinee under plain match: must stay silent, got: {warnings:?}"
    );
}

// ── `Result` as a closed `ok:` / `error:` pair (BT-5278) ────────────────

fn result_type() -> InferredType {
    InferredType::known_with_args(
        "Result",
        vec![
            InferredType::known("Integer"),
            InferredType::known("String"),
        ],
    )
}

fn result_arm(selector: &str, binding: Pattern, body: Expression) -> MatchArm {
    MatchArm::new(
        Pattern::Constructor {
            class: Identifier::new("Result", span()),
            keywords: vec![(Identifier::new(selector, span()), binding)],
            span: span(),
        },
        body,
        span(),
    )
}

#[test]
fn result_scrutinee_with_ok_and_error_arms_is_accepted() {
    let diags = asserted_diagnostics(
        result_type(),
        vec![
            result_arm(
                "ok:",
                Pattern::Variable(Identifier::new("v", span())),
                str_lit("a"),
            ),
            result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
        ],
    );
    assert!(diags.is_empty(), "expected no diagnostics, got: {diags:?}");
}

#[test]
fn result_scrutinee_with_redundant_wildcard_warns_unreachable() {
    let diags = asserted_diagnostics(
        result_type(),
        vec![
            result_arm(
                "ok:",
                Pattern::Variable(Identifier::new("v", span())),
                str_lit("a"),
            ),
            result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
            wildcard_arm(str_lit("c")),
        ],
    );
    assert_eq!(diags.len(), 1, "got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Warning);
    assert!(diags[0].message.contains("unreachable"), "{diags:?}");
}

#[test]
fn result_refutable_ok_arm_is_left_to_the_pattern_validator() {
    // `Result ok: {a, b}` cannot be proven total (BT-5278 review). Since
    // BT-5725 the pattern-based `check_match_exhaustiveness` validator reports
    // it for `match:` and `matchExhaustive:` alike, so the type checker must
    // not report it a second time.
    let tuple = Pattern::Tuple {
        elements: vec![
            Pattern::Variable(Identifier::new("a", span())),
            Pattern::Variable(Identifier::new("b", span())),
        ],
        span: span(),
    };
    let diags = asserted_diagnostics(
        result_type(),
        vec![
            result_arm("ok:", tuple, str_lit("a")),
            result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
        ],
    );
    assert!(diags.is_empty(), "got: {diags:?}");
}

// ── BT-5725: type patterns nested in `Result` arms ──────────────────────

fn type_pat(binding: &str, class: &str) -> Pattern {
    Pattern::Type {
        binding: Identifier::new(binding, span()),
        class: Identifier::new(class, span()),
        span: span(),
    }
}

fn typed_ok_arms() -> Vec<MatchArm> {
    vec![
        result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
        result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
    ]
}

/// Every diagnostic of a plain `match:` over `compass`.
fn plain_diagnostics(scrutinee_ty: InferredType, arms: Vec<MatchArm>) -> Vec<Diagnostic> {
    let hierarchy = ClassHierarchy::with_builtins();
    let expr = plain_match_expr(var("compass"), arms);
    let (_, diags) = infer_with_diags(&expr, &hierarchy, &[("compass", scrutinee_ty)]);
    diags
}

#[test]
fn result_type_pattern_guaranteed_by_scrutinee_type_covers() {
    // `r :: Result(Integer, String)`: `ok: n :: Integer` matches every `ok:`.
    for diags in [
        plain_diagnostics(result_type(), typed_ok_arms()),
        asserted_diagnostics(result_type(), typed_ok_arms()),
    ] {
        assert!(diags.is_empty(), "got: {diags:?}");
    }
}

/// A type pattern has `isKindOf:` semantics (BT-4319): `n :: Number`
/// covers an `ok:` payload typed `Integer`, or `Integer | Float`.
#[test]
fn result_type_pattern_covers_subclasses_and_unions_of_them() {
    for ok_ty in [
        InferredType::known("Integer"),
        InferredType::simple_union(&["Integer", "Float"]),
    ] {
        let scrutinee =
            InferredType::known_with_args("Result", vec![ok_ty, InferredType::known("String")]);
        let arms = vec![
            result_arm("ok:", type_pat("n", "Number"), str_lit("a")),
            result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
        ];
        let diags = plain_diagnostics(scrutinee, arms);
        assert!(diags.is_empty(), "got: {diags:?}");
    }
}

fn result_of(ok: InferredType) -> InferredType {
    InferredType::known_with_args("Result", vec![ok, InferredType::known("String")])
}

/// Type arms cover a variant together: a union payload split across arms, a
/// type arm plus a `nil` arm, and a symbol-singleton payload under `Symbol`.
#[test]
fn result_type_patterns_cover_a_variant_together() {
    let error_arm = || result_arm("error:", Pattern::Wildcard(span()), str_lit("e"));
    let cases = vec![
        (
            result_of(InferredType::simple_union(&["Integer", "String"])),
            vec![
                result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
                result_arm("ok:", type_pat("s", "String"), str_lit("b")),
                error_arm(),
            ],
        ),
        (
            result_of(InferredType::simple_union(&["Integer", "UndefinedObject"])),
            vec![
                result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
                result_arm("ok:", Pattern::Nil(span()), str_lit("b")),
                error_arm(),
            ],
        ),
        (
            result_of(InferredType::simple_union(&["#ok", "#retry"])),
            vec![
                result_arm("ok:", type_pat("s", "Symbol"), str_lit("a")),
                error_arm(),
            ],
        ),
    ];
    for (scrutinee, arms) in cases {
        for diags in [
            plain_diagnostics(scrutinee.clone(), arms.clone()),
            asserted_diagnostics(scrutinee.clone(), arms.clone()),
        ] {
            assert!(diags.is_empty(), "{scrutinee:?}: {diags:?}");
        }
    }
}

/// `Result(Integer, String) | Nil` with a `nil` arm: the `Result` member
/// decides the `ok:` coverage.
#[test]
fn result_or_nil_scrutinee_type_pattern_covers() {
    let scrutinee =
        InferredType::union_of(&[result_type(), InferredType::known("UndefinedObject")]);
    let arms = vec![
        MatchArm::new(Pattern::Nil(span()), str_lit("n"), span()),
        result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
        result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
    ];
    let diags = plain_diagnostics(scrutinee, arms);
    assert!(diags.is_empty(), "got: {diags:?}");
}

/// A type arm proven by the annotation does not make a later `Result ok: _`
/// unreachable under `matchExhaustive:`: the annotation is not enforced at
/// runtime, so the fallback is still live.
#[test]
fn result_type_pattern_does_not_mark_fallback_unreachable() {
    let arms = vec![
        result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
        result_arm("ok:", Pattern::Wildcard(span()), str_lit("c")),
        result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
    ];
    let diags = asserted_diagnostics(result_type(), arms);
    assert!(diags.is_empty(), "got: {diags:?}");
}

#[test]
fn result_type_pattern_not_guaranteed_errors_under_match() {
    let other_ok = InferredType::known_with_args(
        "Result",
        vec![
            InferredType::simple_union(&["Integer", "String"]),
            InferredType::known("String"),
        ],
    );
    for scrutinee in [
        InferredType::Dynamic(DynamicReason::Unknown),
        other_ok,
        InferredType::known_with_args(
            "Result",
            vec![InferredType::known("String"), InferredType::known("String")],
        ),
    ] {
        for diags in [
            plain_diagnostics(scrutinee.clone(), typed_ok_arms()),
            asserted_diagnostics(scrutinee.clone(), typed_ok_arms()),
        ] {
            let errors: Vec<_> = diags
                .iter()
                .filter(|d| d.severity == Severity::Error)
                .collect();
            assert_eq!(errors.len(), 1, "{scrutinee:?}: {diags:?}");
            assert!(
                errors[0].message.contains("cannot verify")
                    || (errors[0].message.contains("ok:")
                        && errors[0].message.contains("type pattern")),
                "{scrutinee:?}: {diags:?}"
            );
        }
    }
}

#[test]
fn result_type_pattern_followed_by_irrefutable_arm_is_covered() {
    let arms = vec![
        result_arm("ok:", type_pat("n", "Integer"), str_lit("a")),
        result_arm("ok:", Pattern::Wildcard(span()), str_lit("c")),
        result_arm("error:", Pattern::Wildcard(span()), str_lit("b")),
    ];
    let diags = plain_diagnostics(InferredType::Dynamic(DynamicReason::Unknown), arms);
    assert!(diags.is_empty(), "got: {diags:?}");
}

#[test]
fn result_leading_wildcard_marks_later_arms_unreachable() {
    let diags = asserted_diagnostics(
        result_type(),
        vec![
            wildcard_arm(str_lit("c")),
            result_arm("ok:", Pattern::Wildcard(span()), str_lit("a")),
        ],
    );
    assert_eq!(diags.len(), 1, "got: {diags:?}");
    assert_eq!(diags[0].severity, Severity::Warning);
}

#[test]
fn result_variable_catch_all_after_ok_is_accepted() {
    let diags = asserted_diagnostics(
        result_type(),
        vec![
            result_arm("ok:", Pattern::Wildcard(span()), str_lit("a")),
            MatchArm::new(
                Pattern::Variable(Identifier::new("other", span())),
                str_lit("b"),
                span(),
            ),
        ],
    );
    assert!(diags.is_empty(), "got: {diags:?}");
}
