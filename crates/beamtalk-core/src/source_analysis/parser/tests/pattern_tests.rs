// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tests for match-arm patterns and `match:` parsing (moved out of
//! `expressions.rs`; the guard-bypass tests stay beside the private methods
//! they call).

use super::*;
use crate::ast::Pattern;
use crate::test_helpers::test_support::parse_with_diagnostics;

// ========================================================================
// Bare-word map key error tests
// ========================================================================

#[test]
fn bare_word_map_key_produces_error() {
    use crate::source_analysis::Severity;
    let (_module, diags) = parse_with_diagnostics("#{foo => 1}");
    let errors: Vec<_> = diags
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert_eq!(errors.len(), 1, "expected one error, got: {errors:?}");
    assert!(
        errors[0].message.contains("bare word 'foo'"),
        "message: {}",
        errors[0].message
    );
    assert!(
        errors[0].message.contains("'#foo'"),
        "message should suggest #foo: {}",
        errors[0].message
    );
}

#[test]
fn explicit_symbol_map_key_no_error() {
    use crate::source_analysis::Severity;
    let (_module, diags) = parse_with_diagnostics("#{#foo => 1}");
    let errors: Vec<_> = diags
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert!(
        errors.is_empty(),
        "explicit #foo key should produce no errors, got: {errors:?}"
    );
}

#[test]
fn parenthesized_dynamic_map_key_no_error() {
    use crate::source_analysis::Severity;
    // `#{(k) => 1}` is the escape hatch for variable keys — must not error
    let (_module, diags) = parse_with_diagnostics("#{(k) => 1}");
    let errors: Vec<_> = diags
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert!(
        errors.is_empty(),
        "parenthesized dynamic key should produce no errors, got: {errors:?}"
    );
}

#[test]
fn bare_word_map_pattern_key_produces_error() {
    use crate::source_analysis::Severity;
    let (_module, diags) =
        parse_with_diagnostics("Object subclass: Foo\n  m: x => x match: [#{foo => v} -> v]");
    let errors: Vec<_> = diags
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert_eq!(errors.len(), 1, "expected one error, got: {errors:?}");
    assert!(
        errors[0].message.contains("bare word 'foo'"),
        "message: {}",
        errors[0].message
    );
}

// ── ADR 0106: `matchExhaustive:` parsing ─────────────────────

#[test]
fn plain_match_sets_exhaustive_false() {
    let (module, diags) = parse_with_diagnostics("x match: [#a -> 1; _ -> 0]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let expr = &module.expressions[0].expression;
    match expr {
        crate::ast::Expression::Match { exhaustive, .. } => {
            assert!(!exhaustive, "plain `match:` must set exhaustive: false");
        }
        other => panic!("expected Expression::Match, got: {other:?}"),
    }
}

#[test]
fn match_exhaustive_keyword_sets_exhaustive_true() {
    let (module, diags) = parse_with_diagnostics("x matchExhaustive: [#a -> 1; #b -> 0]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let expr = &module.expressions[0].expression;
    match expr {
        crate::ast::Expression::Match {
            exhaustive, arms, ..
        } => {
            assert!(exhaustive, "`matchExhaustive:` must set exhaustive: true");
            assert_eq!(arms.len(), 2);
        }
        other => panic!("expected Expression::Match, got: {other:?}"),
    }
}

#[test]
fn match_exhaustive_parses_same_arm_syntax_as_match() {
    // Guards, wildcards, and destructuring all parse identically under
    // `matchExhaustive:` — only the keyword and the resulting flag differ.
    let (module, diags) =
        parse_with_diagnostics("x matchExhaustive: [#a when: [true] -> 1; #b -> 2; _ -> 0]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let expr = &module.expressions[0].expression;
    match expr {
        crate::ast::Expression::Match { arms, .. } => {
            assert_eq!(arms.len(), 3);
        }
        other => panic!("expected Expression::Match, got: {other:?}"),
    }
}

// `match_exhaustive_unparse_round_trips_keyword` and
// `plain_match_unparse_does_not_gain_exhaustive_keyword` moved to
// `crate::unparse`'s own test tree (ADR 0117 Phase 4) — both
// exercise `unparse::format_source`, which `source_analysis`'s test tree
// no longer references.

// ── ADR 0107 Phase A: `Pattern::Nil` and `Pattern::Type` ──────

#[test]
fn parse_nil_pattern() {
    let (module, diags) = parse_with_diagnostics("x match: [nil -> 0; _ -> 1]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    assert!(
        matches!(arms[0].pattern, Pattern::Nil(_)),
        "expected Pattern::Nil, got: {:?}",
        arms[0].pattern
    );
}

#[test]
fn parse_type_pattern() {
    let (module, diags) = parse_with_diagnostics("x match: [path :: String -> path; _ -> 1]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    match &arms[0].pattern {
        Pattern::Type { binding, class, .. } => {
            assert_eq!(binding.name, "path");
            assert_eq!(class.name, "String");
        }
        other => panic!("expected Pattern::Type, got: {other:?}"),
    }
}

#[test]
fn parse_type_pattern_missing_class_name_recovers() {
    let (_module, diags) = parse_with_diagnostics("x match: [path :: -> path; _ -> 1]");
    assert!(
        diags.iter().any(|d| d.message.contains("class name")),
        "expected a diagnostic about the missing class name, got: {diags:?}"
    );
}

#[test]
fn parse_nil_variable_and_type_patterns_together() {
    // Combining all three pattern kinds in one match: (ADR 0107 example shape).
    let (module, diags) =
        parse_with_diagnostics("x match: [nil -> 0; path :: String -> 1; other -> 2]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    assert!(matches!(arms[0].pattern, Pattern::Nil(_)));
    assert!(matches!(arms[1].pattern, Pattern::Type { .. }));
    assert!(matches!(arms[2].pattern, Pattern::Variable(_)));
}

// ── Bare `true`/`false` pattern rejection ──────────────────────

#[test]
fn parse_bare_true_pattern_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [true -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'") && diags[0].message.contains("x :: True"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_bare_false_pattern_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [false -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'false'") && diags[0].message.contains("x :: False"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_bare_true_false_pattern_does_not_bind_as_variable() {
    let (module, diags) = parse_with_diagnostics("x match: [true -> 0; false -> 1]");
    assert_eq!(diags.len(), 2, "expected one diagnostic per arm: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    assert!(
        matches!(arms[0].pattern, Pattern::Wildcard(_)),
        "expected bare 'true' to recover as Pattern::Wildcard, not Pattern::Variable, got: {:?}",
        arms[0].pattern
    );
    assert!(
        matches!(arms[1].pattern, Pattern::Wildcard(_)),
        "expected bare 'false' to recover as Pattern::Wildcard, not Pattern::Variable, got: {:?}",
        arms[1].pattern
    );
}

#[test]
fn parse_true_false_type_pattern_still_works() {
    // `x :: True` / `x :: False` (ADR 0107 Phase A `Pattern::Type`) is
    // the correct, already-working idiom this diagnostic points users
    // at — confirm it's unaffected by the bare-identifier rejection.
    let (module, diags) =
        parse_with_diagnostics("x match: [b :: True -> 0; b :: False -> 1; _ -> 2]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    match &arms[0].pattern {
        Pattern::Type { class, .. } => assert_eq!(class.name, "True"),
        other => panic!("expected Pattern::Type, got: {other:?}"),
    }
    match &arms[1].pattern {
        Pattern::Type { class, .. } => assert_eq!(class.name, "False"),
        other => panic!("expected Pattern::Type, got: {other:?}"),
    }
}

#[test]
fn parse_bare_true_pattern_nested_in_tuple_rejected() {
    // parse_pattern recurses into tuple/array/map elements, so the
    // bare true/false rejection must apply there too, not just at the
    // top level of a match arm.
    let (_module, diags) = parse_with_diagnostics("x match: [{true, y} -> y; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_bare_true_with_type_annotation_rejected_with_single_diagnostic() {
    // A plausible typo before discovering the `b :: Boolean` idiom —
    // the trailing `:: ClassName` must be consumed along with `true`,
    // not left dangling to cascade into a second "Expected '->'" error
    // (mirroring the `nil :: ClassName` case above).
    let (_module, diags) = parse_with_diagnostics("x match: [true :: Boolean -> 1; _ -> 0]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_bare_false_with_type_annotation_rejected_with_single_diagnostic() {
    // Symmetric coverage of `parse_bare_true_with_type_annotation_rejected_with_single_diagnostic`
    // for the `false` arm of the branch.
    let (_module, diags) = parse_with_diagnostics("x match: [false :: Boolean -> 1; _ -> 0]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'false'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

// ── Constructor pattern keyword bindings — nil/true/false ──────

#[test]
fn parse_constructor_binding_nil_is_nil_pattern() {
    let (module, diags) = parse_with_diagnostics("x match: [Result ok: nil -> 0; _ -> 1]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    let Pattern::Constructor { keywords, .. } = &arms[0].pattern else {
        panic!("expected Pattern::Constructor, got: {:?}", arms[0].pattern);
    };
    assert!(
        matches!(keywords[0].1, Pattern::Nil(_)),
        "expected 'nil' binding to parse as Pattern::Nil, not Pattern::Variable, got: {:?}",
        keywords[0].1
    );
}

#[test]
fn parse_constructor_binding_nil_type_annotation_rejected_with_single_diagnostic() {
    // The `nil` arm has the
    // same "trailing `:: ClassName` cascades" bug as the `true`/`false`
    // and generic-identifier arms — `nil :: SomeClass` must consume the
    // tail rather than leaving it to cascade into a second diagnostic.
    let (_module, diags) =
        parse_with_diagnostics("x match: [Result ok: nil :: SomeClass -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0]
            .message
            .contains("a 'nil' pattern cannot have a type annotation"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_constructor_binding_nil_bare_double_colon_rejected_with_single_diagnostic() {
    // Edge case: `consume_type_pattern_tail` returns `None` when `::`
    // isn't followed by a class name, so the recovered span must fall
    // back to the `::` token itself rather than panicking or leaving
    // `->` unconsumed.
    let src = "x match: [Result ok: nil :: -> 0; _ -> 1]";
    let (_module, diags) = parse_with_diagnostics(src);
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0]
            .message
            .contains("a 'nil' pattern cannot have a type annotation"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
    let double_colon_end = u32::try_from(src.find("::").unwrap()).unwrap() + 2;
    assert!(
        diags[0].span.end() >= double_colon_end,
        "expected diagnostic span to cover '::' (end >= {double_colon_end}), got: {:?}",
        diags[0].span
    );
}

#[test]
fn parse_constructor_binding_bare_true_bare_double_colon_rejected_with_single_diagnostic() {
    // Same bare-`::` edge case as the `nil` arm above, for the
    // `true`/`false` arm.
    let src = "x match: [Result ok: true :: -> 0; _ -> 1]";
    let (_module, diags) = parse_with_diagnostics(src);
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
    let double_colon_end = u32::try_from(src.find("::").unwrap()).unwrap() + 2;
    assert!(
        diags[0].span.end() >= double_colon_end,
        "expected diagnostic span to cover '::' (end >= {double_colon_end}), got: {:?}",
        diags[0].span
    );
}

#[test]
fn parse_constructor_binding_type_annotation_bare_double_colon_rejected_with_single_diagnostic() {
    // Same bare-`::` edge case as the `nil` arm above, for the generic
    // variable-binding arm.
    let src = "r match: [Result ok: x :: -> x; Result error: _ -> 0]";
    let (_module, diags) = parse_with_diagnostics(src);
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0]
            .message
            .contains("Expected a class name after '::'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
    let double_colon_end = u32::try_from(src.find("::").unwrap()).unwrap() + 2;
    assert!(
        diags[0].span.end() >= double_colon_end,
        "expected diagnostic span to cover '::' (end >= {double_colon_end}), got: {:?}",
        diags[0].span
    );
}

#[test]
fn parse_constructor_binding_bare_true_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [Result ok: true -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'") && diags[0].message.contains("when:"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_constructor_binding_bare_false_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [Result ok: false -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'false'") && diags[0].message.contains("when:"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_constructor_binding_bare_true_false_recovers_as_wildcard() {
    let (module, diags) =
        parse_with_diagnostics("x match: [Result ok: true -> 0; Result error: false -> 1; _ -> 2]");
    assert_eq!(diags.len(), 2, "expected one diagnostic per arm: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    let Pattern::Constructor {
        keywords: ok_kw, ..
    } = &arms[0].pattern
    else {
        panic!("expected Pattern::Constructor, got: {:?}", arms[0].pattern);
    };
    assert!(
        matches!(ok_kw[0].1, Pattern::Wildcard(_)),
        "expected bare 'true' binding to recover as Pattern::Wildcard, got: {:?}",
        ok_kw[0].1
    );
    let Pattern::Constructor {
        keywords: error_kw, ..
    } = &arms[1].pattern
    else {
        panic!("expected Pattern::Constructor, got: {:?}", arms[1].pattern);
    };
    assert!(
        matches!(error_kw[0].1, Pattern::Wildcard(_)),
        "expected bare 'false' binding to recover as Pattern::Wildcard, got: {:?}",
        error_kw[0].1
    );
}

// ── Constructor binding `x :: ClassName` tail ──────────────────

#[test]
fn parse_constructor_binding_type_annotation_is_a_type_pattern() {
    // BT-5294: `Result ok: x :: Integer` is a type pattern, not an error.
    let (module, diags) = parse_with_diagnostics(
        "r match: [Result ok: x :: Integer -> x; Result error: _ :: Error -> 0]",
    );
    assert!(diags.is_empty(), "expected no diagnostics, got: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    let Pattern::Constructor {
        keywords: ok_kw, ..
    } = &arms[0].pattern
    else {
        panic!("expected Pattern::Constructor, got: {:?}", arms[0].pattern);
    };
    assert!(
        matches!(&ok_kw[0].1, Pattern::Type { binding, class, .. }
            if binding.name == "x" && class.name == "Integer"),
        "got: {:?}",
        ok_kw[0].1
    );
    let Pattern::Constructor {
        keywords: err_kw, ..
    } = &arms[1].pattern
    else {
        panic!("expected Pattern::Constructor");
    };
    assert!(
        matches!(&err_kw[0].1, Pattern::Type { binding, class, .. }
            if binding.name == "_" && class.name == "Error"),
        "got: {:?}",
        err_kw[0].1
    );
}

#[test]
fn parse_wildcard_type_pattern_in_tuple_and_top_level() {
    // BT-5294: `_ :: T` parses at the top level and nested in a tuple.
    let (module, diags) = parse_with_diagnostics(
        "e match: [_ :: ExitError -> 1; {_, port :: Integer} -> port; _ -> 0]",
    );
    assert!(diags.is_empty(), "expected no diagnostics, got: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    assert!(
        matches!(&arms[0].pattern, Pattern::Type { binding, class, .. }
            if binding.name == "_" && class.name == "ExitError"),
        "got: {:?}",
        arms[0].pattern
    );
    let Pattern::Tuple { elements, .. } = &arms[1].pattern else {
        panic!("expected tuple");
    };
    assert!(matches!(&elements[1], Pattern::Type { .. }));
    assert!(matches!(&arms[2].pattern, Pattern::Wildcard(_)));
}

#[test]
fn parse_constructor_binding_bare_true_type_annotation_rejected_with_single_diagnostic() {
    // The `true`/`false` arm
    // has the same "trailing `:: ClassName` cascades" bug as the plain
    // identifier arm above — `true :: Boolean` must consume the tail
    // rather than leaving it to cascade into a second diagnostic.
    let (_module, diags) =
        parse_with_diagnostics("x match: [Result ok: true :: Boolean -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'true'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_constructor_binding_bare_false_type_annotation_rejected_with_single_diagnostic() {
    // Symmetric coverage for the `false` path through the same branch as
    // `parse_constructor_binding_bare_true_type_annotation_rejected_with_single_diagnostic`.
    let (_module, diags) =
        parse_with_diagnostics("x match: [Result ok: false :: Boolean -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("bare 'false'"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

// ── Pattern::Type parser polish ────────────────────────────────

#[test]
fn parse_type_pattern_generic_args_rejected_with_single_diagnostic() {
    let (_module, diags) =
        parse_with_diagnostics("x match: [items :: List(Printable) -> items; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0]
            .message
            .contains("generic type arguments are not supported in a type pattern yet"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_type_pattern_generic_args_multi_param_rejected() {
    // Multi-parameter and nested generics should still be consumed as a
    // single balanced group rather than desyncing the parser.
    let (_module, diags) = parse_with_diagnostics(
        "x match: [items :: Result(Integer, List(String)) -> items; _ -> 1]",
    );
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0]
            .message
            .contains("generic type arguments are not supported in a type pattern yet"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_nil_pattern_with_type_annotation_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [nil :: String -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("'nil' pattern"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_nil_pattern_double_colon_with_no_consumable_tail_span_covers_double_colon() {
    // When nothing follows `::` that `consume_type_pattern_tail` can
    // consume (e.g. the arrow comes right after), the diagnostic span
    // must still cover the `::` token itself, not just `nil`.
    let src = "x match: [nil :: -> 0; _ -> 1]";
    let (_module, diags) = parse_with_diagnostics(src);
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    let double_colon_end = u32::try_from(src.find("::").unwrap()).unwrap() + 2;
    assert!(
        diags[0].span.end() >= double_colon_end,
        "expected diagnostic span to cover '::' (end >= {double_colon_end}), got span {:?}",
        diags[0].span
    );
}

#[test]
fn parse_bare_true_double_colon_with_no_consumable_tail_span_covers_double_colon() {
    let src = "x match: [true :: -> 0; _ -> 1]";
    let (_module, diags) = parse_with_diagnostics(src);
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    let double_colon_end = u32::try_from(src.find("::").unwrap()).unwrap() + 2;
    assert!(
        diags[0].span.end() >= double_colon_end,
        "expected diagnostic span to cover '::' (end >= {double_colon_end}), got span {:?}",
        diags[0].span
    );
}

#[test]
fn parse_type_pattern_non_identifier_class_name_rejected_with_single_diagnostic() {
    let (_module, diags) = parse_with_diagnostics("x match: [y :: 5 -> y; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("class name"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_type_pattern_missing_class_name_nested_in_tuple_does_not_corrupt_recovery() {
    // Regression: a malformed type pattern's error-recovery must
    // not consume a token that the *enclosing* pattern parser needs —
    // specifically, when a `::` with no class name sits directly before
    // the `,` element separator of an enclosing tuple pattern, that `,`
    // must be left alone so the tuple (and the rest of the match arm)
    // still parses. A blacklist-based recovery (a few "boundary" tokens —
    // arrow, `]`, `;`, `when:` — with everything else consumed) would
    // eat the `,` here and cascade into 7 diagnostics instead of 1.
    let (module, diags) = parse_with_diagnostics("x match: [{y ::, z} -> y; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("class name"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
    // The tuple, comma, and second element must still have parsed.
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    match &arms[0].pattern {
        Pattern::Tuple { elements, .. } => {
            assert_eq!(elements.len(), 2, "expected both tuple elements to parse");
            assert!(matches!(elements[1], Pattern::Variable(_)));
        }
        other => panic!("expected Pattern::Tuple, got: {other:?}"),
    }
}

#[test]
fn parse_nil_pattern_with_generic_type_annotation_rejected_with_single_diagnostic() {
    // `nil :: List(Printable)` combines both malformed shapes (a type
    // annotation on `nil`, and one with generic args) — must still
    // collapse to exactly one diagnostic, exercising the
    // `consume_type_pattern_tail` -> `skip_parenthesized_for_recovery`
    // path (previously untested).
    let (_module, diags) = parse_with_diagnostics("x match: [nil :: List(Printable) -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("'nil' pattern"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_nil_pattern_with_literal_type_annotation_rejected_with_single_diagnostic() {
    // Exercises `consume_type_pattern_tail`'s literal-whitelist branch
    // (previously untested) — `nil :: 5` rather than `nil :: String`.
    let (_module, diags) = parse_with_diagnostics("x match: [nil :: 5 -> 0; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    assert!(
        diags[0].message.contains("'nil' pattern"),
        "unexpected diagnostic message: {:?}",
        diags[0].message
    );
}

#[test]
fn parse_type_pattern_literal_class_name_in_tuple_consumes_literal_not_comma() {
    // Positive counterpart to
    // `parse_type_pattern_missing_class_name_nested_in_tuple_does_not_corrupt_recovery`:
    // proves the literal (`5`) *is* consumed by the whitelist while the
    // following `,` is correctly left for the tuple parser.
    let (module, diags) = parse_with_diagnostics("x match: [{y :: 5, z} -> y; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    match &arms[0].pattern {
        Pattern::Tuple { elements, .. } => {
            assert_eq!(elements.len(), 2, "expected both tuple elements to parse");
            assert!(matches!(elements[1], Pattern::Variable(_)));
        }
        other => panic!("expected Pattern::Tuple, got: {other:?}"),
    }
}

#[test]
fn parse_type_pattern_missing_class_name_nested_in_array_does_not_corrupt_recovery() {
    // Array-pattern counterpart of the tuple-nesting regression test —
    // the array path was previously unexercised.
    let (module, diags) = parse_with_diagnostics("x match: [#[y ::, z] -> y; _ -> 1]");
    assert_eq!(
        diags.len(),
        1,
        "expected exactly one diagnostic (no cascade), got: {diags:?}"
    );
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    match &arms[0].pattern {
        Pattern::Array { elements, .. } => {
            assert_eq!(elements.len(), 2, "expected both array elements to parse");
            assert!(matches!(elements[1], Pattern::Variable(_)));
        }
        other => panic!("expected Pattern::Array, got: {other:?}"),
    }
}

#[test]
fn parse_type_pattern_unterminated_generic_args_does_not_swallow_rest_of_match() {
    // Regression: a single missing `)` in a
    // generic-args group must not consume every remaining match arm as
    // "part of the generic args" — `skip_parenthesized_for_recovery`
    // stops at `;`/`]` even with parens still unbalanced, since a real
    // generic-args group can never legitimately contain either.
    let source = "x match: [a :: List(Foo -> 1; b -> 2; _ -> 3]";
    let (_module, diags) = parse_with_diagnostics(source);
    let generics_diag = diags
        .iter()
        .find(|d| {
            d.message
                .contains("generic type arguments are not supported in a type pattern yet")
        })
        .unwrap_or_else(|| panic!("expected the generic-args diagnostic, got: {diags:?}"));
    // The diagnostic's span must be bounded well short of EOF — proving
    // `skip_parenthesized_for_recovery` stopped at the `;` instead of
    // treating the rest of the file (including the `b -> 2` and
    // `_ -> 3` arms) as "part of the generic args" under one span.
    assert!(
        usize::try_from(generics_diag.span.end()).unwrap() < source.len() - 10,
        "diagnostic span {:?} swallowed too much of the input (len {}), got: {diags:?}",
        generics_diag.span,
        source.len()
    );
}

// ── Nested destructuring patterns after a constructor keyword (BT-5277) ──

#[test]
fn parse_constructor_binding_nested_tuple_pattern() {
    let (module, diags) =
        parse_with_diagnostics("r match: [Result ok: {a, b} -> a + b; Result error: _ -> 0]");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    assert_eq!(arms.len(), 2);
    let Pattern::Constructor { keywords, .. } = &arms[0].pattern else {
        panic!("expected Pattern::Constructor, got: {:?}", arms[0].pattern);
    };
    assert!(
        matches!(&keywords[0].1, Pattern::Tuple { elements, .. } if elements.len() == 2),
        "expected nested tuple, got: {:?}",
        keywords[0].1
    );
}

#[test]
fn parse_constructor_binding_nested_map_and_guard() {
    for src in [
        "r match: [Result ok: #{#k => v} -> v; _ -> 0]",
        "r match: [Result ok: {a, {b, c}} when: [a > 0] -> b; _ -> 0]",
    ] {
        let (_module, diags) = parse_with_diagnostics(src);
        assert!(diags.is_empty(), "{src}: unexpected diagnostics: {diags:?}");
    }
}

#[test]
fn parse_constructor_binding_nested_array_still_rejected() {
    let (_module, diags) = parse_with_diagnostics("r match: [Result ok: #[x, y] -> x; _ -> 0]");
    assert!(
        !diags.is_empty(),
        "array sub-pattern has no codegen; must be a parse error"
    );
}

#[test]
fn parse_constructor_binding_array_nested_in_tuple_rejected() {
    let (_module, diags) =
        parse_with_diagnostics("r match: [Result ok: {#[x, y], z} -> x; _ -> 0]");
    assert!(
        diags.iter().any(|d| d.message.contains("cannot be nested")),
        "got: {diags:?}"
    );
}

// ── List patterns: `#()`, `#(a, b)`, `#(h | t)` (BT-5301) ─────────────

/// The pattern of each arm of the single `match:` in `src`, which must parse
/// with no diagnostics.
fn arm_patterns(src: &str) -> Vec<Pattern> {
    let (module, diags) = parse_with_diagnostics(src);
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!(
            "expected Expression::Match, got {:?}",
            module.expressions[0]
        );
    };
    arms.iter().map(|a| a.pattern.clone()).collect()
}

/// `(element count, tail)` of a `Pattern::List`, panicking otherwise.
fn list_shape(pattern: &Pattern) -> (usize, Option<&Pattern>) {
    match pattern {
        Pattern::List { elements, tail, .. } => (elements.len(), tail.as_deref()),
        other => panic!("expected Pattern::List, got {other:?}"),
    }
}

#[test]
fn parse_list_patterns_in_match_arms() {
    let arms = arm_patterns(
        "xs match: [#() -> 0; #(a) -> a; #(a, b) -> b; #(h | t) -> h; #(a, b | rest) -> a]",
    );
    assert_eq!(list_shape(&arms[0]), (0, None));
    assert_eq!(list_shape(&arms[1]), (1, None));
    assert_eq!(list_shape(&arms[2]), (2, None));
    let (n, tail) = list_shape(&arms[3]);
    assert_eq!(n, 1);
    assert!(matches!(tail, Some(Pattern::Variable(id)) if id.name == "t"));
    let (n, tail) = list_shape(&arms[4]);
    assert_eq!(n, 2);
    assert!(matches!(tail, Some(Pattern::Variable(id)) if id.name == "rest"));
}

#[test]
fn parse_nested_list_pattern_tail_and_elements() {
    let arms =
        arm_patterns("xs match: [#(a | #(b | t)) -> a; #(#(x, y) | _) -> x; #({#ok, v} | _) -> v]");
    let (n, tail) = list_shape(&arms[0]);
    assert_eq!(n, 1);
    let (inner_n, inner_tail) = list_shape(tail.expect("a tail"));
    assert_eq!(inner_n, 1);
    assert!(matches!(inner_tail, Some(Pattern::Variable(id)) if id.name == "t"));
    let Pattern::List { elements, .. } = &arms[1] else {
        unreachable!()
    };
    assert_eq!(list_shape(&elements[0]), (2, None));
    let Pattern::List { elements, .. } = &arms[2] else {
        unreachable!()
    };
    assert!(matches!(elements[0], Pattern::Tuple { .. }));
}

#[test]
fn parse_list_pattern_with_nested_type_patterns() {
    // BT-5294: `x :: T` is a sub-pattern of a list pattern, element or tail.
    let arms = arm_patterns(
        "xs match: [#(n :: Integer | t) -> n; #(_ :: String, s :: String) -> s; #(h | t :: List) -> h]",
    );
    let Pattern::List { elements, .. } = &arms[0] else {
        unreachable!()
    };
    assert!(matches!(&elements[0], Pattern::Type { binding, class, .. }
        if binding.name == "n" && class.name == "Integer"));
    let Pattern::List { elements, .. } = &arms[1] else {
        unreachable!()
    };
    assert!(matches!(&elements[0], Pattern::Type { binding, .. } if binding.name == "_"));
    let (_, tail) = list_shape(&arms[2]);
    assert!(matches!(tail, Some(Pattern::Type { class, .. }) if class.name == "List"));
}

#[test]
fn parse_list_pattern_trailing_comma() {
    let arms = arm_patterns("xs match: [#(a, b,) -> a; _ -> 0]");
    assert_eq!(list_shape(&arms[0]), (2, None));
}

#[test]
fn parse_list_pattern_ellipsis_rest_is_one_targeted_error() {
    let (_module, diags) = parse_with_diagnostics("xs match: [#(a, ...rest) -> a; _ -> 0]");
    assert_eq!(diags.len(), 1, "expected one diagnostic, got: {diags:?}");
    assert!(diags[0].message.contains("tail with `|`"), "got: {diags:?}");
}

#[test]
fn parse_list_pattern_pipe_without_head_is_one_targeted_error() {
    let (_module, diags) = parse_with_diagnostics("xs match: [#(| t) -> t; _ -> 0]");
    assert_eq!(diags.len(), 1, "expected one diagnostic, got: {diags:?}");
    assert!(
        diags[0].message.contains("at least one element"),
        "got: {diags:?}"
    );
}

/// The pattern of the destructuring assignment `src`, which must parse with
/// no diagnostics.
fn destructure_pattern(src: &str) -> Pattern {
    let (module, diags) = parse_with_diagnostics(src);
    assert!(
        diags.is_empty(),
        "unexpected diagnostics for {src}: {diags:?}"
    );
    let Expression::DestructureAssignment { pattern, .. } = &module.expressions[0].expression
    else {
        panic!(
            "expected a destructuring assignment, got {:?}",
            module.expressions[0]
        );
    };
    pattern.clone()
}

#[test]
fn parse_cons_destructure_is_a_list_pattern() {
    let cons = destructure_pattern("#(h | t) := xs");
    let (n, tail) = list_shape(&cons);
    assert_eq!(n, 1);
    assert!(matches!(tail, Some(Pattern::Variable(id)) if id.name == "t"));
    let two = destructure_pattern("#(a, b | rest) := xs");
    assert_eq!(list_shape(&two).0, 2);
    let nested = destructure_pattern("#(a | #(b | t)) := xs");
    let (_, tail) = list_shape(&nested);
    assert_eq!(list_shape(tail.expect("a tail")).0, 1);
    let empty = destructure_pattern("#() := xs");
    assert_eq!(list_shape(&empty), (0, None));
    let typed = destructure_pattern("#(h :: Integer | t) := xs");
    assert!(list_shape(&typed).1.is_some());
}

#[test]
fn parse_fixed_list_destructure_keeps_positional_array_form() {
    // A fixed-length `#(a, b) := xs` stays the positional array form,
    // annotated (now through the pattern parser) or not: it reads a List or
    // an Array of exactly that length (BT-5831).
    for src in ["#(a, b) := xs", "#(a :: Integer, b) := xs"] {
        assert!(
            matches!(
                destructure_pattern(src),
                Pattern::Array {
                    list_syntax: true,
                    rest: None,
                    ..
                }
            ),
            "{src}"
        );
    }
}

#[test]
fn parse_list_pattern_comma_before_pipe_names_the_comma() {
    let (_module, diags) = parse_with_diagnostics("xs match: [#(a, | t) -> t; _ -> 0]");
    assert_eq!(diags.len(), 1, "expected one diagnostic, got: {diags:?}");
    assert!(
        diags[0].message.contains("unexpected `,` before `|`"),
        "got: {diags:?}"
    );
}

#[test]
fn parse_annotated_fixed_list_destructure_keeps_rest_element() {
    // `#(a :: Integer, ...rest) := xs` is the annotated form of the
    // positional `#(a, ...rest) := xs`, so it keeps the rest element.
    let annotated = destructure_pattern("#(a :: Integer, ...rest) := xs");
    let plain = destructure_pattern("#(a, ...rest) := xs");
    for pattern in [&annotated, &plain] {
        assert!(
            matches!(
                pattern,
                Pattern::Array {
                    list_syntax: true,
                    rest: Some(_),
                    ..
                }
            ),
            "{pattern:?}"
        );
    }
}

#[test]
fn parse_cons_literal_is_still_an_expression() {
    let (module, diags) = parse_with_diagnostics("#(0 | tail) size");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    assert!(matches!(
        module.expressions[0].expression,
        Expression::MessageSend { .. }
    ));
}

// ── ADR 0155 / BT-5344: optional map-pattern keys ─────────────

fn messages(src: &str, severity: crate::source_analysis::Severity) -> Vec<String> {
    let (_module, diags) = parse_with_diagnostics(src);
    diags
        .iter()
        .filter(|d| d.severity == severity)
        .map(|d| d.message.to_string())
        .collect()
}

fn in_method(body: &str) -> String {
    format!("Object subclass: Foo\n  m: x =>\n    {body}\n")
}

#[test]
fn optional_map_keys_parse_for_string_and_symbol_keys() {
    use crate::source_analysis::Severity;
    for body in [
        "#{?\"id\" => id, ?#port => port = 80} := x",
        "#{#a => a,?#b => b} := x",
        "#{?#n => n = -1, ?#m => m =-2} := x",
        "#{?#t => t = #(), ?#d => d = #{}, ?#b => b = true, ?#c => c = false, ?#e => e = nil} := x",
        "#{?\"s\" => s = \"x\", ?#y => y = #sym, ?#ch => ch = $a, ?#f => f = 1.5} := x",
        "x match: [#{#id => id, ?\"p\" => p :: Integer = 3} -> p; _ -> 0]",
        "x match: [#{?#k => _ :: String} -> 1; _ -> 0]",
        "x match: [#{#k => _ :: String} -> 1; _ -> 0]",
    ] {
        let errors = messages(&in_method(body), Severity::Error);
        assert!(errors.is_empty(), "`{body}` should parse, got: {errors:?}");
    }
}

#[test]
fn optional_map_key_pair_records_marker_and_default() {
    let (module, diags) = parse_with_diagnostics("#{?#port => port = 80} := x");
    assert!(diags.is_empty(), "unexpected diagnostics: {diags:?}");
    let crate::ast::Expression::DestructureAssignment { pattern, .. } =
        &module.expressions[0].expression
    else {
        panic!("expected a destructure");
    };
    let Pattern::Map { pairs, .. } = pattern else {
        panic!("expected a map pattern, got {pattern:?}");
    };
    assert!(pairs[0].is_optional());
    assert!(matches!(
        pairs[0].default,
        Some((
            crate::ast::MapPatternDefault::Literal(crate::ast::Literal::Integer(80)),
            _
        ))
    ));
}

#[test]
fn optional_map_key_misuse_is_reported() {
    use crate::source_analysis::Severity;
    for (body, expected) in [
        (
            "#{?#type => \"blocks\"} := x",
            "an optional key must bind a variable or a type pattern, not a literal",
        ),
        (
            "#{?\"t\" => t = defaults timeout} := x",
            "the default of an optional key must be a literal",
        ),
        (
            "#{?#t => t = #(1)} := x",
            "the default of an optional key must be a literal",
        ),
        (
            "#{#id => id = 0} := x",
            "only an optional key can have a default",
        ),
        (
            "#{?#k => _ :: String = \"a\"} := x",
            "a default needs a name to bind",
        ),
        (
            "#{#k => a, ?#k => b} := x",
            "a key cannot be both required and optional in one map pattern",
        ),
        (
            "{#ok, #{?#k => v}} := x",
            "optional keys are supported only in a top-level map pattern",
        ),
        (
            "x match: [Result ok: #{?#k => v} -> v; _ -> 0]",
            "optional keys are supported only in a top-level map pattern",
        ),
    ] {
        let errors = messages(&in_method(body), Severity::Error);
        assert!(
            errors.iter().any(|m| m.contains(expected)),
            "`{body}` should report `{expected}`, got: {errors:?}"
        );
    }
}

#[test]
fn optional_map_key_bound_to_wildcard_warns() {
    use crate::source_analysis::Severity;
    let warnings = messages(&in_method("#{?#k => _} := x"), Severity::Warning);
    assert!(
        warnings
            .iter()
            .any(|m| m.contains("an optional key bound to `_` has no effect")),
        "got: {warnings:?}"
    );
}

// ── `nil`/`true`/`false` inside a pattern (BT-7319) ────────────

/// The value of the first map entry of the first arm's pattern.
fn first_map_value(module: &Module) -> &Pattern {
    let Expression::Match { arms, .. } = &module.expressions[0].expression else {
        panic!("expected Expression::Match");
    };
    let Pattern::Map { pairs, .. } = &arms[0].pattern else {
        panic!("expected Pattern::Map, got: {:?}", arms[0].pattern);
    };
    &pairs[0].value
}

#[test]
fn map_value_nil_in_arm_is_a_nil_test() {
    let module = parse_ok("m match: [#{\"h\" => nil} -> 1; _ -> 0]");
    assert!(matches!(first_map_value(&module), Pattern::Nil(_)));
}

#[test]
fn map_value_bare_boolean_in_arm_is_the_whole_arm_error() {
    for word in ["true", "false"] {
        let (_, whole) = parse_with_diagnostics(&format!("m match: [{word} -> 1; _ -> 0]"));
        for key in ["#h", "\"h\"", "?#h", "?\"h\""] {
            let source = format!("m match: [#{{{key} => {word}}} -> 1; _ -> 0]");
            let (module, diags) = parse_with_diagnostics(&source);
            assert_eq!(diags.len(), 1, "{source}: {diags:?}");
            assert_eq!(diags[0].message, whole[0].message, "{source}");
            assert!(
                matches!(first_map_value(&module), Pattern::Wildcard(_)),
                "{source}"
            );
        }
    }
}

#[test]
fn map_value_boolean_type_pattern_in_arm_parses() {
    // The form the error for a bare `true` / `false` names. That it matches
    // only the boolean is run by `stdlib/test/map_value_word_pattern_test.bt`.
    for value in ["_ :: True", "x :: True", "_ :: False", "x :: False"] {
        let module = parse_ok(&format!("m match: [#{{\"h\" => {value}}} -> 1; _ -> 0]"));
        assert!(matches!(first_map_value(&module), Pattern::Type { .. }));
    }
}

#[test]
fn optional_map_value_nil_is_refused_like_a_literal() {
    for source in [
        "m match: [#{?#h => nil} -> 1; _ -> 0]",
        "#{?#h => nil} := m",
    ] {
        let (_, diags) = parse_with_diagnostics(source);
        assert_eq!(diags.len(), 1, "{source}: {diags:?}");
        assert!(
            diags[0].message.contains("not a literal"),
            "{source}: {diags:?}"
        );
    }
}

#[test]
fn nil_true_false_in_a_destructuring_target_are_one_error() {
    // Each shape is parsed as a literal and converted, or (with an annotation,
    // an optional key or a list tail) by the pattern grammar.
    let targets = [
        "#{#h => W}",
        "#{#h => W, #x => x :: Integer}",
        "#{#h => W, ?#x => x}",
        "#{?#x => x, #h => W}",
        "{W, b}",
        "{W, b :: Integer}",
        "{a, {W, b}}",
        "#[W, b]",
        "#[W, b :: Integer]",
        "#(W, b)",
        "#(W, b :: Integer)",
        "#[a, ...W]",
        "#(a, ...W)",
        "#(a :: Integer, ...W)",
        "#{#h => W :: Integer}",
        "{W :: Integer, b}",
    ];
    for word in ["nil", "true", "false"] {
        for target in targets {
            let source = format!("{} := v", target.replace('W', word));
            let (_, diags) = parse_with_diagnostics(&source);
            assert_eq!(diags.len(), 1, "{source}: {diags:?}");
            assert_eq!(
                diags[0].message,
                format!("'{word}' cannot be a variable in a destructuring assignment"),
                "{source}"
            );
            // `x :: True` is a trusted annotation in a `:=`, not a test, so
            // the hint may name it only as the form for an arm.
            // No arm takes a `...rest`, so its hint names none.
            let hint = diags[0].hint.as_deref().unwrap_or_default();
            assert_eq!(
                hint.contains("`match:` arm"),
                !target.contains("..."),
                "{source}: {hint}"
            );
        }
    }
}

#[test]
fn repeated_value_word_in_a_destructuring_target_is_not_a_duplicate_binding() {
    for word in ["nil", "true"] {
        for target in ["#{#h => W, #k => W}", "#[W, W]", "#(W, W)", "{W, W}"] {
            let source = format!("{} := v", target.replace('W', word));
            let (module, diags) = parse_with_diagnostics(&source);
            assert_eq!(diags.len(), 2, "{source}: {diags:?}");
            let Expression::DestructureAssignment { pattern, .. } =
                &module.expressions[0].expression
            else {
                panic!("{source}: expected Expression::DestructureAssignment");
            };
            let values: Vec<&Pattern> = match pattern {
                Pattern::Map { pairs, .. } => pairs.iter().map(|p| &p.value).collect(),
                Pattern::Array { elements, .. } | Pattern::Tuple { elements, .. } => {
                    elements.iter().collect()
                }
                other => panic!("{source}: unexpected {other:?}"),
            };
            assert!(
                values.iter().all(|v| matches!(v, Pattern::Wildcard(_))),
                "{source}: {values:?}"
            );
        }
    }
}

#[test]
fn nil_in_a_list_tail_destructuring_target_stays_a_test() {
    let module = parse_ok("#(nil | t) := v");
    let Expression::DestructureAssignment { pattern, .. } = &module.expressions[0].expression
    else {
        panic!("expected Expression::DestructureAssignment");
    };
    let Pattern::List { elements, .. } = pattern else {
        panic!("expected Pattern::List, got: {pattern:?}");
    };
    assert!(matches!(elements[0], Pattern::Nil(_)));
}

#[test]
fn boolean_in_an_arm_after_a_destructure_keeps_the_arm_message() {
    // The `:=` context must not outlive the target, nor reach an arm in a
    // binary segment's size inside it.
    for source in [
        "{a, b} := x match: [true -> 1; _ -> 0]",
        "{<<n:(v match: [true -> 8; _ -> 16])>>, c} := x",
    ] {
        let (_, diags) = parse_with_diagnostics(source);
        let words: Vec<_> = diags
            .iter()
            .filter(|d| d.message.contains("'true'"))
            .collect();
        assert_eq!(words.len(), 1, "{source}: {diags:?}");
        assert!(
            words[0].message.contains("bare 'true'"),
            "{source}: {diags:?}"
        );
    }
}

#[test]
fn nil_true_false_as_a_binary_segment_are_rejected() {
    for word in ["nil", "true", "false"] {
        for segment in ["W", "W:8", "W/binary"] {
            let segment = segment.replace('W', word);
            let source = format!("b match: [<<{segment}>> -> 1; _ -> 0]");
            let (_, diags) = parse_with_diagnostics(&source);
            assert_eq!(diags.len(), 1, "{source}: {diags:?}");
            assert_eq!(
                diags[0].message,
                format!("'{word}' cannot be a variable in a binary pattern"),
                "{source}"
            );
        }
    }
}

// ── A map pattern inside a map pattern (ADR 0173, BT-7324) ─────

#[test]
fn map_pattern_as_a_required_value_in_an_arm_parses() {
    for source in [
        "m match: [#{\"h\" => #{\"s\" => s}} -> s; _ -> 0]",
        "m match: [#{#h => #{#r => #{#n => n :: String}, #s => nil}} -> n; _ -> 0]",
        "m match: [#{\"h\" => #{\"s\" => s}, ?\"d\" => d = false} -> d; _ -> 0]",
        "m match: [#{\"h\" => #{}} -> 1; _ -> 0]",
    ] {
        let module = parse_ok(source);
        assert!(
            matches!(first_map_value(&module), Pattern::Map { .. }),
            "{source}"
        );
    }
    parse_ok("m match: [{#ok, #{\"h\" => #{\"s\" => s}}} -> s; _ -> 0]");
    parse_ok("m match: [Result ok: #{\"h\" => #{\"s\" => s}} -> s; _ -> 0]");
}

/// The one error `source` gives, and its hint.
#[track_caller]
fn only_error(source: &str) -> (String, String) {
    let (_, diags) = parse_with_diagnostics(source);
    assert_eq!(diags.len(), 1, "{source}: {diags:?}");
    let hint = diags[0].hint.as_deref().unwrap_or_default();
    (diags[0].message.to_string(), hint.to_string())
}

#[test]
fn optional_key_in_or_around_a_nested_map_is_one_error() {
    let (message, hint) = only_error("m match: [#{\"h\" => #{?\"s\" => s}} -> s; _ -> 0]");
    assert_eq!(
        message,
        "optional keys are supported only in a top-level map pattern"
    );
    assert!(hint.contains("`match:` of its own"), "{hint}");

    let (message, hint) = only_error("m match: [#{?\"h\" => #{\"s\" => s}} -> s; _ -> 0]");
    assert_eq!(
        message,
        "an optional key must bind a variable or a type pattern, not a map pattern"
    );
    assert!(hint.contains("make the key required"), "{hint}");
}

#[test]
fn other_patterns_as_a_map_value_are_one_error_in_an_arm() {
    for value in [
        "#(first | _)",
        "#(a, b)",
        "#[a, b]",
        "{a, b}",
        "Result ok: v",
        "<<n:8>>",
        "<<a:8, b:8>>",
        "[a]",
    ] {
        for rest in ["", ", \"b\" => b"] {
            let source = format!("m match: [#{{\"h\" => {value}{rest}}} -> 1; _ -> 0]");
            let (message, hint) = only_error(&source);
            assert_eq!(
                message, "Map pattern value must be a variable, '_', a literal or a map pattern",
                "{source}"
            );
            assert!(hint.contains("the arm's body"), "{source}: {hint}");
        }
    }
}

#[test]
fn nested_map_in_a_destructuring_target_is_one_error() {
    // As a literal that is converted, and (with an annotation, an optional
    // key, a tuple or a list tail) by the pattern grammar.
    for target in [
        "#{\"h\" => #{\"s\" => s}}",
        "#{#h => #{#s => #{#t => t}}, #b => b}",
        "#{\"h\" => #{\"s\" => nil}}",
        "#{\"h\" => #{\"s\" => s :: String}}",
        "#{\"h\" => #{\"s\" => s}, \"b\" => b :: Integer}",
        "#{\"h\" => #{?\"s\" => s}}",
        "#{?\"h\" => #{\"s\" => s}}",
        "{#ok, #{\"h\" => #{\"s\" => s}}}",
        "#(#{\"h\" => #{\"s\" => s}} | t)",
    ] {
        let source = format!("{target} := v");
        let (message, hint) = only_error(&source);
        assert_eq!(
            message, "a map pattern inside a map pattern is supported only in a `match:` arm",
            "{source}"
        );
        assert!(hint.contains("second `:=`"), "{source}: {hint}");
    }
}

#[test]
fn other_patterns_as_a_map_value_in_a_destructuring_target_name_its_forms() {
    let (message, _) = only_error("#{\"h\" => {a, b}, \"c\" => c :: Integer} := v");
    assert_eq!(
        message,
        "Map pattern value must be a variable, '_' or 'x :: T'"
    );
}

#[test]
fn a_mistake_in_a_nested_map_is_reported_at_its_place() {
    let source = "m match: [#{\"h\" => #{s => s}} -> s; _ -> 0]";
    let (_, diags) = parse_with_diagnostics(source);
    assert!(
        diags[0].message.contains("did you mean '#s'"),
        "got: {diags:?}"
    );
    assert_eq!(
        diags[0].span.start() as usize,
        source.find("s => s").unwrap()
    );
}

#[test]
fn deeply_nested_map_patterns_hit_the_nesting_limit_without_overflow() {
    let depth = 5_000;
    let source = format!(
        "m match: [{}x{} -> 1; _ -> 0]",
        "#{#k => ".repeat(depth),
        "}".repeat(depth)
    );
    let (_, diags) = parse_with_diagnostics(&source);
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("nesting is too deep")),
        "got: {diags:?}"
    );
}

#[test]
fn a_half_typed_map_value_does_not_swallow_what_follows() {
    for value in [
        "(a", "#(a, b", "[a", "((a", "^", "", "(a]", "#[(a, b]", "{a; b", "<<n",
    ] {
        for (open, close) in [("#{\"h\" => ", "}"), ("#{?\"h\" => h = ", "}")] {
            // `(a}` ends at the `}`: the errors are on the line of the value,
            // and the later arm and method are still there.
            let source = format!(
                "Object subclass: K\n\n  a: m =>\n    m match: [\n      {open}{value}{close} -> 1;\n      _ -> 0\n    ]\n\n  b => 7\n\n  c => 8\n"
            );
            let (module, diags) = parse_with_diagnostics(&source);
            assert!(!diags.is_empty(), "{source}");
            // A `]` left over may be the one of the `match:`, so the arm after
            // it can be lost, but not the next method.
            if !value.contains(']') {
                let line_end = source.find(" -> 1;").unwrap() + " -> 1;".len();
                for diag in &diags {
                    assert!(
                        (diag.span.start() as usize) < line_end,
                        "{source}: {diag:?}"
                    );
                }
            }
            assert_eq!(module.classes[0].methods.len(), 3, "{source}");
        }
    }
}

#[test]
fn default_on_a_nested_map_is_told_to_go() {
    let (message, hint) = only_error("m match: [#{\"h\" => #{\"s\" => s} = 1} -> s; _ -> 0]");
    assert_eq!(message, "only an optional key can have a default");
    assert!(hint.contains("remove the default"), "{hint}");
}

#[test]
fn a_missing_brace_before_a_guard_is_reported_as_that() {
    // `x when:` is a variable and the arm's guard, not a constructor pattern.
    let (module, diags) = parse_with_diagnostics("m match: [#{#a => x when: [x > 0] -> x; _ -> 0]");
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].message, "Expected '}' to close map pattern");
    assert!(matches!(first_map_value(&module), Pattern::Variable(_)));
}

#[test]
fn a_type_pattern_can_name_the_package_of_its_class() {
    let source = "m match: [s :: liq@Scope -> s; {_, t :: liq@Scope} -> t; _ -> 0]";
    let module = parse_ok(source);
    let mut names = Vec::new();
    crate::ast_walker::for_each_class_name_in_types(&module, |name| {
        names.push((name.qualified_name().to_string(), name.name.to_string()));
    });
    let scope = ("liq@Scope".to_string(), "Scope".to_string());
    assert_eq!(names, [scope.clone(), scope]);
}
