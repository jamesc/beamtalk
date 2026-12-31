// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tests for expression-level Core Erlang code generation.
//!
//! Covers literal codegen (integers, floats, symbols, strings, maps), binary
//! operators, variable naming, string interpolation, type erasure, and
//! state-variable field access patterns.

use super::*;

// BT-4908: the tests that build `Literal` / `Identifier` / `Span` values by hand call
// generator internals directly (`literal_doc`, scope and state helpers) or feed
// free-standing AST that no source snippet can produce, so they stay hand-built.

#[test]
fn test_generate_literal_integer() {
    let lit = Literal::Integer(42);
    let doc = CoreErlangGenerator::literal_doc(&lit);
    assert_eq!(doc.to_pretty_string(), "42");
}

#[test]
fn test_generate_literal_float() {
    let lit = Literal::Float(2.5);
    let doc = CoreErlangGenerator::literal_doc(&lit);
    assert_eq!(doc.to_pretty_string(), "2.5");
}

#[test]
fn test_generate_literal_float_whole_number() {
    // Whole-number floats must retain decimal point in Core Erlang
    // so that Erlang distinguishes them from integers (5.0 ≠ 5).
    let lit = Literal::Float(5.0);
    let doc = CoreErlangGenerator::literal_doc(&lit);
    assert_eq!(doc.to_pretty_string(), "5.0");
}

#[test]
fn test_generate_literal_symbol() {
    let lit = Literal::Symbol("ok".into());
    let doc = CoreErlangGenerator::literal_doc(&lit);
    assert_eq!(doc.to_pretty_string(), "'ok'");
}

#[test]
fn test_generate_literal_string() {
    let lit = Literal::String("hello".into());
    let doc = CoreErlangGenerator::literal_doc(&lit);
    // BT-4170: tagged `{'beamtalk_string', #{segment, ...}#}` — each
    // segment is #<charcode>(8,1,'integer',['unsigned'|['big']])
    assert_eq!(
        doc.to_pretty_string(),
        "{'beamtalk_string', #\
{#<104>(8,1,'integer',['unsigned'|['big']]),\
#<101>(8,1,'integer',['unsigned'|['big']]),\
#<108>(8,1,'integer',['unsigned'|['big']]),\
#<108>(8,1,'integer',['unsigned'|['big']]),\
#<111>(8,1,'integer',['unsigned'|['big']])}#}",
        "String 'hello' should generate a tagged String literal"
    );
}

#[test]
fn test_generate_binary_op_addition() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(3), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(4), Span::new(4, 5))];
    let doc = generator.generate_binary_op("+", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    // Binary op codegen emits plain operands with no maybe_await wrapping (ADR-0043).
    assert_eq!(output, "call 'erlang':'+'(3, 4)");
}

#[test]
fn test_generate_binary_op_no_wrap_for_literals() {
    // Binary op codegen never wraps operands with maybe_await (ADR-0043).
    let mut generator = CoreErlangGenerator::new("test");
    for (op, l, r) in [
        (
            "+",
            Expression::Literal(Literal::Integer(1), Span::new(0, 1)),
            Expression::Literal(Literal::Integer(2), Span::new(2, 3)),
        ),
        (
            "<",
            Expression::Literal(Literal::Integer(0), Span::new(0, 1)),
            Expression::Literal(Literal::Float(1.0), Span::new(2, 4)),
        ),
    ] {
        let doc = generator.generate_binary_op(op, &l, &[r]).unwrap();
        let output = doc.to_pretty_string();
        assert_lacks(
            "literal operands should not be wrapped in maybe_await",
            &output,
            &["maybe_await"],
        );
    }
}

#[test]
fn test_generate_binary_op_no_wrap_for_identifiers() {
    use beamtalk_core::ast::Identifier;
    // Since ADR-0043 all actor sends are sync — no expression produces a future.
    // Binary op codegen must NOT wrap any operand with maybe_await.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let right = vec![Expression::Literal(Literal::Integer(1), Span::new(4, 5))];
    let doc = generator.generate_binary_op("+", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_lacks(
        "no operand should be wrapped in maybe_await",
        &output,
        &["maybe_await"],
    );
    assert_has(
        "should still generate erlang:'+' call",
        &output,
        &["call 'erlang':'+'("],
    );
}

// arithmetic operators are dispatchable messages. The bare-BIF fast
// path must hold for statically-numeric receivers (literals, `self` in
// Integer/Float, `:: Number`-family params); everything else gets a runtime
// `is_number` guard that falls back to message dispatch.

#[test]
fn test_arith_bare_bif_for_numeric_literal_receiver() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(3), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(4), Span::new(4, 5))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_eq!(output, "call 'erlang':'+'(3, 4)");
    assert_lacks(
        "numeric literal receiver must skip the guard",
        &output,
        &["is_number"],
    );
}

#[test]
fn test_arith_bare_bif_for_self_in_numeric_class() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116: `self <op> other` in Integer/Float stays a bare BIF
    // with no `try` only when the right operand is ALSO statically numeric —
    // here `other :: Number`, so `receiver_is_statically_numeric(right)` is
    // `true` and the always-bare path never engages the coercion mechanism.
    for class in ["Integer", "Float"] {
        let mut generator = CoreErlangGenerator::new("test");
        generator.set_class_identity(Some(util::ClassIdentity::new(class)));
        generator
            .current_method_param_types
            .insert("other".to_string(), "Number".to_string());
        let left = Expression::Identifier(Identifier::new("self", Span::new(0, 4)));
        let right = vec![Expression::Identifier(Identifier::new(
            "other",
            Span::new(7, 12),
        ))];
        let output = generator
            .generate_binary_op("*", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("`self * other` in {class} with other :: Number must be a bare BIF"),
            &output,
            &["call 'erlang':'*'("],
        );
        assert_lacks(
            &format!("`self * other` in {class} with other :: Number must be a bare BIF"),
            &output,
            &["is_number", "try "],
        );
    }
}

#[test]
fn test_arith_coercion_try_for_self_in_numeric_class_unknown_right() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116: `self * x` in a numeric class with an UNTYPED right
    // operand must wrap the bare BIF in the number-on-the-left coercion
    // try/catch — a statically-numeric left operand no longer means "skip all
    // guards" once the right operand's type is genuinely unknown (`5 *
    // aVector`).
    let mut generator = CoreErlangGenerator::new("test");
    generator.set_class_identity(Some(util::ClassIdentity::new("Integer")));
    let left = Expression::Identifier(Identifier::new("self", Span::new(0, 4)));
    let right = vec![Expression::Identifier(Identifier::new(
        "Other",
        Span::new(7, 12),
    ))];
    let output = generator
        .generate_binary_op("*", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "unknown right operand must wrap the bare BIF in try/catch",
        &output,
        &["try call 'erlang':'*'("],
    );
    assert_has(
        "coercion try must re-check is_number on the right operand",
        &output,
        &["call 'erlang':'is_number'("],
    );
    assert_has(
        "non-numeric right operand must dispatch to timesFromNumber:",
        &output,
        &[
            "call 'beamtalk_message_dispatch':'send_number_coercion'(",
            "'timesFromNumber:'",
        ],
    );
}

#[test]
fn test_arith_bare_bif_for_numeric_param() {
    use beamtalk_core::ast::Identifier;
    for ty in ["Integer", "Float", "Number"] {
        let mut generator = CoreErlangGenerator::new("test");
        generator
            .current_method_param_types
            .insert("other".to_string(), ty.to_string());
        let left = Expression::Identifier(Identifier::new("other", Span::new(0, 5)));
        let right = vec![Expression::Literal(Literal::Integer(1), Span::new(8, 9))];
        let output = generator
            .generate_binary_op("-", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("`other - 1` with other :: {ty} must be a bare BIF"),
            &output,
            &["call 'erlang':'-'("],
        );
        assert_lacks(
            &format!("`other - 1` with other :: {ty} must be a bare BIF"),
            &output,
            &["is_number"],
        );
    }
}

#[test]
fn test_arith_guard_for_unknown_receiver_numeric_right_no_try() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116: the right operand is statically numeric (`:: Number`)
    // here, so the guard's is_number-true branch stays a bare BIF — the
    // coercion try/catch never engages because the right operand's type is
    // already known at compile time.
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .current_method_param_types
        .insert("y".to_string(), "Number".to_string());
    let left = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let right = vec![Expression::Identifier(Identifier::new(
        "y",
        Span::new(4, 5),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    // Runtime guard: is_number → BIF, else dispatch (no try/catch, no bare BIF).
    assert_has(
        "unknown receiver must emit an is_number guard",
        &output,
        &["call 'erlang':'is_number'("],
    );
    assert_has(
        "guard must dispatch '+' as a message on the false arm",
        &output,
        &["call 'beamtalk_message_dispatch':'send'(", "'+'"],
    );
    assert_lacks(
        "statically-numeric right operand must not enter the coercion try",
        &output,
        &["try "],
    );
}

#[test]
fn test_arith_guard_for_unknown_receiver_and_unknown_right_uses_coercion_try() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116: both operands are genuinely unknown here, so the
    // guard's is_number-true (bare BIF) branch must itself become the
    // number-on-the-left coercion try/catch — a numeric-at-runtime `x` could
    // still meet a non-numeric `y`.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let right = vec![Expression::Identifier(Identifier::new(
        "y",
        Span::new(4, 5),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "unknown receiver must emit an is_number guard",
        &output,
        &["call 'erlang':'is_number'("],
    );
    assert_has(
        "guard must dispatch '+' as a message on the false arm",
        &output,
        &["call 'beamtalk_message_dispatch':'send'(", "'+'"],
    );
    assert_has(
        "unknown right operand must wrap the guard's bare-BIF branch in try/catch",
        &output,
        &["try call 'erlang':'+'("],
    );
    assert_has(
        "coercion try must dispatch to plusFromNumber: when right isn't a number",
        &output,
        &[
            "call 'beamtalk_message_dispatch':'send_number_coercion'(",
            "'plusFromNumber:'",
        ],
    );
}

#[test]
fn test_arith_guard_for_self_in_non_numeric_class() {
    use beamtalk_core::ast::Identifier;
    // A user value-type overloading `+`: `self + other` must NOT be a bare BIF.
    let mut generator = CoreErlangGenerator::new("test");
    generator.set_class_identity(Some(util::ClassIdentity::new("Money")));
    let left = Expression::Identifier(Identifier::new("self", Span::new(0, 4)));
    let right = vec![Expression::Identifier(Identifier::new(
        "Other",
        Span::new(7, 12),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "`self + x` in a non-numeric class must be guarded",
        &output,
        &["call 'erlang':'is_number'("],
    );
}

// ADR 0116: number-on-the-left coercion. `5 + aVector` — a
// statically-numeric left operand and a right operand whose type is
// genuinely unknown — must wrap the bare arithmetic BIF in a badarith-
// catching try/catch that dispatches to the right operand's
// `<verb>FromNumber:` reflected method instead of crashing.

#[test]
fn test_number_coercion_try_for_literal_left_unknown_right() {
    use beamtalk_core::ast::Identifier;
    // The always-bare path: left is a numeric literal (no guard at all today),
    // right is an untyped identifier — genuinely unknown at compile time.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
    let right = vec![Expression::Identifier(Identifier::new(
        "aVector",
        Span::new(4, 11),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "numeric literal left with unknown right must wrap in try/catch",
        &output,
        &["try call 'erlang':'+'("],
    );
    assert_has(
        "try must use the mandatory `of <Var> -> Var` clause",
        &output,
        &["of <", "> -> "],
    );
    assert_has(
        "catch must bind Type/Error/Stack; the badarith `is_number` case ends in a \
         `<_>` catch-all (BT-3163 explicit wildcard, BT-5420 no unreachable clause)",
        &output,
        &[
            "catch <",
            "<_> when 'true' -> call 'beamtalk_message_dispatch':'send_number_coercion'(",
        ],
    );
    assert_has(
        "badarith arm must re-check is_number on the right operand",
        &output,
        &["call 'erlang':'is_number'("],
    );
    assert_has(
        "a genuinely numeric badarith (e.g. div-by-zero) must re-raise unchanged",
        &output,
        &["primop 'raw_raise'("],
    );
    assert_has(
        "non-numeric right must dispatch via send_number_coercion/4 with the '+' op symbol",
        &output,
        &[
            "call 'beamtalk_message_dispatch':'send_number_coercion'(",
            "'plusFromNumber:'",
            ", '+')",
        ],
    );
}

#[test]
fn test_number_coercion_bare_bif_unaffected_for_total_plus_delta() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116 § Consequences, Positive: `total + delta`-shaped call sites —
    // numeric literal left, `:: Number`-typed right — must emit byte-for-byte
    // the same bare BIF as before this ADR, with no try at all.
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .current_method_param_types
        .insert("delta".to_string(), "Integer".to_string());
    let left = Expression::Literal(Literal::Integer(3), Span::new(0, 1));
    let right = vec![Expression::Identifier(Identifier::new(
        "delta",
        Span::new(4, 9),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_lacks(
        "a statically-numeric right operand must never enter the coercion try",
        &output,
        &["try "],
    );
    assert!(
        output.starts_with("call 'erlang':'+'("),
        "must be the exact bare-BIF shape with no wrapping; got: {output}"
    );
}

#[test]
fn test_number_coercion_selector_per_operator() {
    use beamtalk_core::ast::Identifier;
    // New helper mapping `+ - * /` -> `plusFromNumber:` / `minusFromNumber:` /
    // `timesFromNumber:` / `divFromNumber:`.
    for (op, selector) in [
        ("+", "plusFromNumber:"),
        ("-", "minusFromNumber:"),
        ("*", "timesFromNumber:"),
        ("/", "divFromNumber:"),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
        let right = vec![Expression::Identifier(Identifier::new(
            "aVector",
            Span::new(4, 11),
        ))];
        let output = generator
            .generate_binary_op(op, &left, &right)
            .unwrap()
            .to_pretty_string();
        let expected_selector_atom = format!("'{selector}'");
        assert_has(
            &format!("operator {op} must dispatch to {selector}"),
            &output,
            &[
                "call 'beamtalk_message_dispatch':'send_number_coercion'(",
                expected_selector_atom.as_str(),
            ],
        );
    }
}

#[test]
fn test_number_coercion_does_not_double_evaluate_right_operand() {
    use beamtalk_core::ast::Identifier;
    // A non-trivial right operand (a message send) must be evaluated exactly
    // once — referencing it a second time inside the catch handler would
    // silently duplicate a side effect.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
    let right_expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new(
            "factory",
            Span::new(4, 11),
        ))),
        selector: MessageSelector::Unary("makeVector".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(4, 24),
    };
    let output = generator
        .generate_binary_op("+", &left, &[right_expr])
        .unwrap()
        .to_pretty_string();
    let dispatch_call_count = output.matches("'makeVector'").count();
    assert_eq!(
        dispatch_call_count, 1,
        "the right operand's message send must be evaluated exactly once; got: {output}"
    );
}

#[test]
fn test_number_coercion_try_catch_compiles_through_erlc() {
    use beamtalk_core::ast::Identifier;
    // ADR 0116 § Implementation de-risking spike: the exact try/catch shape
    // must round-trip through `erlc`, not just look right as a string —
    // Core Erlang's mandatory `of <Var> -> Var` clause and mandatory `when`
    // guard on every case clause are both syntax errors if omitted, and
    // `erlc` is the only real check for that.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
    let right = vec![Expression::Identifier(Identifier::new(
        "aVector",
        Span::new(4, 11),
    ))];
    let body = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    // The generated expression reads `aVector` via `maps:get('aVector',
    // State)` (identifiers resolve through the workspace `State` map in this
    // generator context) — bind a `State` so the module is self-contained.
    let core_erlang = format!(
        "module 'coercion_try' ['f'/0]\n    attributes []\n'f'/0 =\n    ( fun () ->\n\t  let State = ~{{}}~ in\n\t  {body}\n      -| [] )\nend\n"
    );
    assert_compiles_through_erlc("coercion_try", &core_erlang);
}

/// BT-7507: the VM doesn't name the operands of a failed `/`, so the generated code does,
/// unless the divisor is a literal that isn't zero.
#[test]
fn division_by_what_may_be_zero_names_its_operands() {
    let divide = |left: &Expression, right: Literal| {
        let right = vec![Expression::Literal(right, Span::new(4, 5))];
        CoreErlangGenerator::new("test")
            .generate_binary_op("/", left, &right)
            .unwrap()
            .to_pretty_string()
    };
    let number = Expression::Literal(Literal::Integer(1), Span::new(0, 1));
    // Of an unknown type: `x / 0` divides behind the test whether `x` is a number.
    let unknown = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    for (left, zero) in [
        (&number, Literal::Integer(0)),
        (&number, Literal::Float(0.0)),
        (&unknown, Literal::Integer(0)),
    ] {
        let body = divide(left, zero);
        assert_has(
            "a division that can fail is raised with its operands",
            &body,
            &[
                "try call 'erlang':'/'(",
                "call 'beamtalk_message_dispatch':'raise_division'(",
            ],
        );
        let core_erlang = format!(
            "module 'division' ['f'/1]\n    attributes []\n'f'/1 =\n    ( fun (State) ->\n\t  {body}\n      -| [] )\nend\n"
        );
        assert_compiles_through_erlc("division", &core_erlang);
    }
    for (left, divisor) in [
        (&number, Literal::Integer(2)),
        (&number, Literal::Float(0.5)),
        (&unknown, Literal::Integer(2)),
    ] {
        assert_lacks(
            "a division that can't fail stays bare",
            &divide(left, divisor),
            &["try "],
        );
    }
}

#[test]
fn test_number_coercion_untyped_self_field_right_operand_is_guarded() {
    // BT-3892 (fixes the BT-3266 pin): the right-operand gate reuses
    // `receiver_is_statically_numeric`, which never trusts an untyped
    // `self.field` — so `5 + self.extra` reaches the
    // ADR 0116 try/catch and a non-numeric `extra` dispatches to
    // `plusFromNumber:` instead of raw-crashing on badarith.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
    let right = self_field_access("extra");
    let output = generator
        .generate_binary_op("+", &left, &[right])
        .unwrap()
        .to_pretty_string();
    assert_has(
        "an untyped self.field right operand must take \
         the coercion try/catch",
        &output,
        &["try ", "send_number_coercion"],
    );
}

#[test]
fn test_number_coercion_untyped_self_fields_both_sides_are_guarded() {
    // BT-3892: `self.total + self.extra` with both fields untyped is
    // guarded on the left (`is_number`) and takes the
    // coercion try/catch for the right.
    let mut generator = CoreErlangGenerator::new("test");
    let left = self_field_access("total");
    let right = self_field_access("extra");
    let output = generator
        .generate_binary_op("+", &left, &[right])
        .unwrap()
        .to_pretty_string();
    assert_has(
        "untyped fields must be guarded",
        &output,
        &["call 'erlang':'is_number'(", "send_number_coercion"],
    );
}

#[test]
fn test_number_coercion_numeric_typed_self_fields_both_sides_stay_bare() {
    // BT-3925: numeric-annotated fields keep the zero-cost bare BIF on both
    // operands (an untyped field is guarded whatever its default).
    let mut generator = CoreErlangGenerator::new("test");
    for f in ["total", "extra"] {
        generator
            .current_class_field_types
            .insert(f.to_string(), declared_field("Integer"));
    }
    let left = self_field_access("total");
    let right = self_field_access("extra");
    let output = generator
        .generate_binary_op("+", &left, &[right])
        .unwrap()
        .to_pretty_string();
    assert_has(
        "numeric-typed fields must stay bare",
        &output,
        &["call 'erlang':'+'("],
    );
    assert_lacks(
        "numeric-typed fields must stay bare",
        &output,
        &["try ", "is_number"],
    );
}

#[test]
fn test_union_typed_field_operators_follow_non_nil_members() {
    // BT-3892: `:: Point | Nil` is guarded for both arithmetic and comparison;
    // `:: Integer | Nil` stays bare for arithmetic (the BIF `badarith`s on nil)
    // but is guarded for comparison, so `nil < 1` raises a DNU instead of
    // silently answering `false` (BT-3924).
    use crate::core_erlang::field_types::FieldTypeFact;
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;
    let union = |m: &str| {
        FieldTypeFact::Declared(DeclaredType::union(vec![
            DeclaredType::simple(m),
            DeclaredType::simple("Nil"),
        ]))
    };
    for member in ["Point", "Integer"] {
        for (op, guard) in [
            ("+", "is_number"),
            ("<", "'beamtalk_message_dispatch':'send'("),
        ] {
            let guarded = member == "Point" || op == "<";
            let mut generator = CoreErlangGenerator::new("test");
            generator
                .current_class_field_types
                .insert("tp".to_string(), union(member));
            let left = self_field_access("tp");
            let right = vec![Expression::Literal(Literal::Integer(1), Span::new(10, 11))];
            let output = generator
                .generate_binary_op(op, &left, &right)
                .unwrap()
                .to_pretty_string();
            assert_eq!(
                output.contains(guard),
                guarded,
                "{member} | Nil field with {op}: guarded={guarded}; got: {output}"
            );
        }
    }
}

/// Whether the compiled body of `selector` in `core` contains `needle`.
/// Method bodies are emitted as `'__method_<selector>'/<arity> = fun ...` up to the
/// next top-level definition.
fn method_body_contains(core: &str, selector: &str, needle: &str) -> bool {
    let head = format!("'{}'/", super::method_function(selector));
    let start = core
        .find(&format!("\n{head}"))
        .unwrap_or_else(|| panic!("no method {selector} in:\n{core}"));
    let rest = &core[start + 1..];
    let end = rest[1..].find("\n'").map_or(rest.len(), |e| e + 1);
    rest[..end].contains(needle)
}

#[test]
fn test_bt3892_untyped_and_union_fields_with_object_values_are_guarded() {
    // The issue's repro: `self.p + q` (untyped, default nil) and `self.tp + q`
    // (`:: Point | Nil`) must dispatch, like `self.ok + q` (`:: Point`). A
    // Value's untyped `count = 0` is guarded too: its keyword constructor may
    // have set it to anything.
    let core = crate::core_erlang::tests::codegen(
        "Value subclass: Holder\n  field: p = nil\n  field: tp :: Point | Nil = nil\n  \
         field: ok :: Point = nil\n  field: count = 0\n  \
         addUntyped: q => self.p + q\n  addUnion: q => self.tp + q\n  \
         addOk: q => self.ok + q\n  ltUntyped: q => self.p < q\n  \
         ltUnion: q => self.tp < q\n  next => self.count + 1\n",
    );
    for sel in ["addUntyped:", "addUnion:", "addOk:"] {
        assert!(
            method_body_contains(&core, sel, "call 'erlang':'is_number'("),
            "{sel} must guard its self.<field> receiver:\n{core}"
        );
    }
    for sel in ["ltUntyped:", "ltUnion:"] {
        assert!(
            method_body_contains(&core, sel, "call 'erlang':'is_number'(_BinLeft"),
            "{sel} must guard its self.<field> receiver:\n{core}"
        );
    }
    assert!(
        method_body_contains(&core, "next", "call 'erlang':'is_number'("),
        "a Value's untyped numeric-default field must be guarded:\n{core}"
    );
}

#[test]
fn test_bt3924_nilable_primitive_field_comparison_is_guarded() {
    // BT-3924: `:: Integer | Nil` / `:: String | Nil` comparisons route through
    // the runtime guard (so a nil value dispatches to a DNU), while the same
    // field's arithmetic and a non-nilable `:: Integer` field stay bare.
    let core = crate::core_erlang::tests::codegen(
        "Value subclass: Holder\n  field: n :: Integer | Nil = nil\n  \
         field: s :: String | Nil = nil\n  field: c :: Integer = 0\n  \
         ltN: q => self.n < q\n  geS: q => self.s >= q\n  \
         addN: q :: Integer => self.n + q\n  ltC: q => self.c < q\n",
    );
    for sel in ["ltN:", "geS:"] {
        assert!(
            method_body_contains(&core, sel, "call 'erlang':'is_number'(_BinLeft")
                && method_body_contains(&core, sel, "'beamtalk_message_dispatch':'send'("),
            "{sel} on a nilable primitive field must be guarded:\n{core}"
        );
    }
    assert!(
        !method_body_contains(&core, "addN:", "is_number"),
        "arithmetic on an `Integer | Nil` field stays bare:\n{core}"
    );
    // BT-4823: a declared `Integer` field is kind-tested, not bare.
    assert!(
        method_body_contains(&core, "ltC:", "call 'erlang':'is_number'(")
            && !method_body_contains(&core, "ltC:", "is_record"),
        "comparison on an `Integer` field tests only its declared kind:\n{core}"
    );
}

#[test]
fn test_bt3925_untyped_actor_counter_is_guarded_and_typed_counter_is_bare() {
    // Actor methods are inlined into `dispatch/4`, so each shape gets its own
    // minimal class and the assertion is over the whole module. An untyped
    // counter is guarded even when every in-class write is numeric (and the
    // actor is sealed): `spawnWith:` may have stored an object in it.
    for src in [
        "Actor subclass: Ctr\n  state: count = 0\n  \
         increment => self.count := self.count + 1\n  \
         reset => self.count := 0\n  \
         below: n => self.count < n\n",
        "sealed Actor subclass: Ctr\n  state: count = 0\n  \
         increment => self.count := self.count + 1\n  \
         below: n => self.count < n\n",
    ] {
        let untyped = crate::core_erlang::tests::codegen(src);
        assert_has(
            "an untyped counter must be guarded",
            &untyped,
            &[
                "call 'erlang':'is_number'(_BinLeft",
                "'beamtalk_message_dispatch':'send'(",
            ],
        );
    }
    let typed = crate::core_erlang::tests::codegen(
        "Actor subclass: Ctr\n  state: count :: Integer = 0\n  \
         increment => self.count := self.count + 1\n  \
         below: n => self.count < n\n",
    );
    // Arithmetic on the `:: Integer` counter stays bare; its comparison keeps
    // a single `is_number` kind test (BT-4823), never the general guard.
    assert_has(
        "an `:: Integer` counter's arithmetic stays bare and its comparison tests only `is_number`",
        &typed,
        &["is_number"],
    );
    assert_lacks(
        "an `:: Integer` counter's arithmetic stays bare and its comparison tests only `is_number`",
        &typed,
        &["'is_record'(_BinLeft"],
    );
}

#[test]
fn test_bt3921_rebound_typed_param_name_is_guarded() {
    // A typed parameter's name is trusted only where it still means the
    // parameter: a block parameter, local or destructuring pattern variable
    // of the same name may hold an object (a `Point` element), so its
    // operators keep the runtime guard and dispatch.
    let core = crate::core_erlang::tests::codegen(
        "Value subclass: H\n  \
         blockAdd: n :: Integer in: xs => xs collect: [:n | n + 1]\n  \
         blockLt: n :: Integer in: xs => xs collect: [:n | n < 1]\n  \
         localAdd: n :: Integer with: p => n := p. n + 1\n  \
         localLt: n :: Integer with: p => n := p. n < 1\n  \
         patternAdd: n :: Integer from: t => {n, _} := t. n + 1\n  \
         patternLt: n :: Integer from: t => {n, _} := t. n < 1\n  \
         rightAdd: n :: Integer in: xs => xs collect: [:n | 1 + n]\n  \
         plainAdd: n :: Integer => n + 1\n  \
         plainLt: n :: Integer => n < 1\n  \
         plainRight: n :: Integer => 1 + n\n",
    );
    for sel in ["blockAdd:in:", "localAdd:with:", "patternAdd:from:"] {
        assert!(
            method_body_contains(&core, sel, "call 'erlang':'is_number'("),
            "{sel}: a rebound typed-param name must be guarded:\n{core}"
        );
    }
    for sel in ["blockLt:in:", "localLt:with:", "patternLt:from:"] {
        assert!(
            method_body_contains(&core, sel, "'beamtalk_message_dispatch':'send'("),
            "{sel}: a rebound typed-param name must be guarded:\n{core}"
        );
    }
    // ADR 0116: the right operand shares the predicate, so a shadowed name on
    // the right reaches the number-on-the-left coercion `try`.
    assert!(
        method_body_contains(&core, "rightAdd:in:", "try call 'erlang':'+'("),
        "a rebound typed-param name on the right must take the coercion path:\n{core}"
    );
    // A typed parameter the body never rebinds keeps arithmetic on the bare
    // BIF; its comparison tests only the declared kind (BT-4823).
    for sel in ["plainAdd:", "plainRight:"] {
        assert!(
            !method_body_contains(&core, sel, "is_number")
                && !method_body_contains(&core, sel, "'is_record'(")
                && !method_body_contains(&core, sel, "try call"),
            "{sel}: an unshadowed typed param must stay bare:\n{core}"
        );
    }
    assert!(
        method_body_contains(&core, "plainLt:", "call 'erlang':'is_number'(")
            && !method_body_contains(&core, "plainLt:", "'is_record'("),
        "a trusted typed param's comparison tests only its declared kind:\n{core}"
    );
}

// comparison operators (`< > <= >=`) are dispatchable messages. The
// bare-BIF fast path holds for *proven* receivers (numeric / char / string
// literals, `self` in Integer/Float/Character/String); declared params and
// fields get a kind test (BT-4823); everything else gets a runtime
// `is_number` guard that keeps the bare comparison BIF for numbers/characters
// and dispatches everything else — objects, but also `nil`, symbols, lists,
// tuples, raw binaries and `String`s (BT-3924, BT-5261).

#[test]
fn test_comparison_bare_bif_for_literal_receivers() {
    // Numeric, character, and string literals all keep the bare comparison BIF.
    for (left, erl) in [
        (
            Expression::Literal(Literal::Integer(3), Span::new(0, 1)),
            "<",
        ),
        (
            Expression::Literal(Literal::Character('a'), Span::new(0, 2)),
            "<",
        ),
        (
            Expression::Literal(Literal::String("x".into()), Span::new(0, 3)),
            "<",
        ),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        let right = vec![Expression::Literal(Literal::Integer(4), Span::new(5, 6))];
        let output = generator
            .generate_binary_op("<", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            "literal receiver must skip the comparison guard",
            &output,
            &[format!("call 'erlang':'{erl}'(").as_str()],
        );
        assert_lacks(
            "literal receiver must skip the comparison guard",
            &output,
            &["'beamtalk_message_dispatch':'send'("],
        );
    }
}

#[test]
fn test_comparison_op_maps_to_erlang_le() {
    // `<=` maps to Erlang `=<` on the bare fast path.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(3), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(4), Span::new(5, 6))];
    let output = generator
        .generate_binary_op("<=", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_eq!(output, "call 'erlang':'=<'(3, 4)");
}

#[test]
fn test_comparison_bare_bif_for_self_in_comparable_class() {
    use beamtalk_core::ast::Identifier;
    for class in ["Integer", "Float", "Character", "String"] {
        let mut generator = CoreErlangGenerator::new("test");
        generator.set_class_identity(Some(util::ClassIdentity::new(class)));
        let left = Expression::Identifier(Identifier::new("self", Span::new(0, 4)));
        let right = vec![Expression::Identifier(Identifier::new(
            "Other",
            Span::new(7, 12),
        ))];
        let output = generator
            .generate_binary_op(">", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("`self > x` in {class} must be a bare BIF"),
            &output,
            &["call 'erlang':'>'("],
        );
        assert_lacks(
            &format!("`self > x` in {class} must be a bare BIF"),
            &output,
            &["'beamtalk_message_dispatch':'send'("],
        );
    }
}

#[test]
fn test_comparison_declared_param_gets_a_kind_test() {
    // BT-4823: a declared parameter type is not proof, so the comparison is
    // guarded by a test for exactly the declared kind, and dispatches
    // otherwise. Only a proven receiver stays bare.
    use beamtalk_core::ast::Identifier;
    for (ty, test, absent) in [
        ("Integer", "'is_number'(", "is_record"),
        ("Float", "'is_number'(", "is_record"),
        ("Number", "'is_number'(", "is_record"),
        ("Character", "'is_integer'(", "is_record"),
        ("String", "'is_record'(_BinLeft", "is_number'(_BinLeft"),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        generator
            .current_method_param_types
            .insert("other".to_string(), ty.to_string());
        let left = Expression::Identifier(Identifier::new("other", Span::new(0, 5)));
        let right = vec![Expression::Literal(Literal::Integer(1), Span::new(8, 9))];
        let output = generator
            .generate_binary_op(">=", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("`other >= 1` with other :: {ty} must test only its declared kind"),
            &output,
            &[
                format!("case call 'erlang':{test}").as_str(),
                "call 'erlang':'>='(",
                "call 'beamtalk_message_dispatch':'send'(",
            ],
        );
        assert_lacks(
            &format!("`other >= 1` with other :: {ty} must test only its declared kind"),
            &output,
            &[absent, "'or'("],
        );
    }
}

#[test]
fn test_comparison_declared_union_field_gets_an_or_of_its_kind_tests() {
    // BT-4823: a `Nil`-free union of comparable types is tested for exactly
    // its members, never the general guard's pair. ADR 0116 § Addendum
    // (BT-5176): split by kind like the unknown receiver, so only the number
    // arm gains the right-operand test.
    let core = crate::core_erlang::tests::codegen(
        "Value subclass: Holder\n  field: a :: Integer | String = 0\n  \
         field: b :: Character | String = \"\"\n  field: c :: Integer | Float = 0\n  \
         ltA: q => self.a < q\n  ltB: q => self.b < q\n  ltC: q => self.c < q\n",
    );
    let has = |m: &str, s: &str| method_body_contains(&core, m, s);
    assert!(
        has("ltA:", "case call 'erlang':'is_number'(_BinLeft")
            && has("ltA:", "case call 'erlang':'is_record'(_BinLeft")
            && has("ltA:", "case call 'erlang':'is_number'(_BinRight"),
        "Integer | String tests is_number then the String tag, the number arm the right operand:\n{core}"
    );
    assert!(
        has("ltB:", "case call 'erlang':'is_integer'(_BinLeft")
            && has("ltB:", "case call 'erlang':'is_record'(_BinLeft")
            && !has("ltB:", "is_number'(_BinLeft"),
        "Character | String tests is_integer then the String tag, never is_number on the receiver:\n{core}"
    );
    assert!(
        has("ltC:", "case call 'erlang':'is_number'(_BinLeft")
            && !has("ltC:", "'or'(")
            && !has("ltC:", "is_record"),
        "Integer | Float collapses to one is_number:\n{core}"
    );
}

#[test]
fn test_comparison_guard_for_unknown_receiver() {
    use beamtalk_core::ast::Identifier;
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let right = vec![Expression::Identifier(Identifier::new(
        "y",
        Span::new(4, 5),
    ))];
    let output = generator
        .generate_binary_op("<", &left, &right)
        .unwrap()
        .to_pretty_string();
    // BT-3924: primitive-comparable test → bare BIF, everything else → send.
    // ADR 0116 § Addendum (BT-5176): split by kind; the number arm tests the
    // right operand and sends a non-number its reflected hook. Every other
    // receiver, a raw binary or a `String` included, dispatches (BT-5261).
    // The tests are inline `erlang` type-test BIFs.
    let flat: String = output.split_whitespace().collect::<Vec<_>>().join(" ");
    assert_has(
        "unknown comparison receiver must split by kind",
        &flat,
        &[
            "case call 'erlang':'is_number'(_BinLeft@1) of <'true'> when 'true' -> \
             case call 'erlang':'is_number'(_BinRight@2) of \
             <'true'> when 'true' -> call 'erlang':'<'(_BinLeft@1, _BinRight@2) \
             <_> when 'true' -> call 'beamtalk_message_dispatch':'send_number_comparison'(\
             _BinRight@2, 'lessThanFromNumber:', [_BinLeft@1], '<')",
            "<_> when 'true' -> call 'beamtalk_message_dispatch':'send'(_BinLeft@1, '<', [_BinRight@2])",
        ],
    );
    assert_lacks(
        "comparison guard must not call into the runtime's type tests, \
         nor take a raw binary for a String (BT-5261)",
        &output,
        &["beamtalk_primitive", "is_binary"],
    );
    assert_lacks("guard must not use try/catch", &output, &["try "]);
}

#[test]
fn test_comparison_guard_for_self_in_non_comparable_class() {
    use beamtalk_core::ast::Identifier;
    // A user value-type overloading `<`: `self < other` must NOT be a bare BIF.
    let mut generator = CoreErlangGenerator::new("test");
    generator.set_class_identity(Some(util::ClassIdentity::new("Money")));
    let left = Expression::Identifier(Identifier::new("self", Span::new(0, 4)));
    let right = vec![Expression::Identifier(Identifier::new(
        "Other",
        Span::new(7, 12),
    ))];
    let output = generator
        .generate_binary_op("<", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "`self < x` in a non-comparable class must be guarded",
        &output,
        &["'beamtalk_message_dispatch':'send'("],
    );
}

// `self.<field>` operator fast path is type-aware. A field
// with an explicit non-primitive (object) declared type routes through the
// runtime guard so it dispatches (silent-wrong-result fix for comparison;
// badarith fix for arithmetic); numeric/primitive and untyped fields stay bare.

/// Builds a `self.<field>` access expression for the field fast-path tests.
fn self_field_access(field: &str) -> Expression {
    use beamtalk_core::ast::Identifier;
    let end = 5 + u32::try_from(field.len()).expect("short field name");
    Expression::FieldAccess {
        receiver: Box::new(Expression::Identifier(Identifier::new(
            "self",
            Span::new(0, 4),
        ))),
        field: Identifier::new(field, Span::new(5, end)),
        span: Span::new(0, end),
    }
}

#[test]
fn test_comparison_object_typed_field_is_guarded() {
    use beamtalk_core::ast::Identifier;
    // `self.lo < y` where `lo :: Money` must dispatch (runtime guard), not
    // silently term-order the tagged map.
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .current_class_field_types
        .insert("lo".to_string(), declared_field("Money"));
    let left = self_field_access("lo");
    let right = vec![Expression::Identifier(Identifier::new(
        "y",
        Span::new(10, 11),
    ))];
    let output = generator
        .generate_binary_op("<", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "object-typed self.<field> comparison must be guarded",
        &output,
        &["'beamtalk_message_dispatch':'send'("],
    );
}

/// A declared simple field type, as `set_class_field_types` records it.
fn declared_field(ty: &str) -> crate::core_erlang::field_types::FieldTypeFact {
    crate::core_erlang::field_types::FieldTypeFact::Declared(
        beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType::simple(ty),
    )
}

#[test]
fn test_comparison_numeric_typed_field_stays_bare() {
    // Numeric-typed fields keep the bare comparison BIF (the counter /
    // accumulator fast path).
    for (field_name, fact) in [
        ("count", declared_field("Integer")),
        ("x", declared_field("Float")),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        generator
            .current_class_field_types
            .insert(field_name.to_string(), fact.clone());
        let left = self_field_access(field_name);
        let right = vec![Expression::Literal(Literal::Integer(0), Span::new(10, 11))];
        let output = generator
            .generate_binary_op("<", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("field {field_name} ({fact:?}) comparison must stay bare"),
            &output,
            &["call 'erlang':'<'("],
        );
        assert_lacks(
            &format!("field {field_name} ({fact:?}) comparison must stay bare"),
            &output,
            &["is_record"],
        );
    }
}

#[test]
fn test_arith_object_typed_field_is_guarded() {
    use beamtalk_core::ast::Identifier;
    // Arithmetic analog: `self.lo + y` where `lo :: Money` routes through the
    // is_number guard so it dispatches instead of badarith-ing.
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .current_class_field_types
        .insert("lo".to_string(), declared_field("Money"));
    let left = self_field_access("lo");
    let right = vec![Expression::Identifier(Identifier::new(
        "y",
        Span::new(10, 11),
    ))];
    let output = generator
        .generate_binary_op("+", &left, &right)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "object-typed self.<field> arithmetic must be guarded",
        &output,
        &["call 'erlang':'is_number'("],
    );
}

#[test]
fn test_untyped_field_is_guarded_for_arith_and_comparison() {
    // BT-3925: an untyped field is guarded even when it is an Actor's
    // numeric-default counter — `spawnWith:` (or a subclass, an extension, a
    // keyword constructor) may have stored an object in it.
    use crate::core_erlang::field_types::FieldTypeFact;
    let mut generator = CoreErlangGenerator::new("test");
    generator
        .current_class_field_types
        .insert("count".to_string(), FieldTypeFact::Untyped);
    let left = self_field_access("count");
    let one = vec![Expression::Literal(Literal::Integer(1), Span::new(10, 11))];
    let arith = generator
        .generate_binary_op("+", &left, &one)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "untyped field arithmetic must be guarded",
        &arith,
        &["call 'erlang':'is_number'("],
    );
    let compare = generator
        .generate_binary_op("<", &left, &one)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "untyped field comparison must be guarded",
        &compare,
        &["'beamtalk_message_dispatch':'send'("],
    );
}

#[test]
fn test_arith_numeric_typed_field_stays_bare() {
    // Numeric-typed fields keep the bare arithmetic BIF — the
    // `self.count := self.count + 1` counter fast path.
    for (field_name, fact) in [
        ("count", declared_field("Integer")),
        ("x", declared_field("Number")),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        generator
            .current_class_field_types
            .insert(field_name.to_string(), fact.clone());
        let left = self_field_access(field_name);
        let right = vec![Expression::Literal(Literal::Integer(1), Span::new(10, 11))];
        let output = generator
            .generate_binary_op("+", &left, &right)
            .unwrap()
            .to_pretty_string();
        assert_has(
            &format!("field {field_name} ({fact:?}) arithmetic must stay bare"),
            &output,
            &["call 'erlang':'+'("],
        );
        assert_lacks(
            &format!("field {field_name} ({fact:?}) arithmetic must stay bare"),
            &output,
            &["is_number"],
        );
    }
}

#[test]
fn test_generate_power_op_no_wrap() {
    use beamtalk_core::ast::Identifier;
    let mut generator = CoreErlangGenerator::new("test");
    // Literal operands: no maybe_await wrapping.
    let left = Expression::Literal(Literal::Integer(2), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(8), Span::new(4, 5))];
    let doc = generator.generate_binary_op("**", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_lacks(
        "literal operands in ** should not be wrapped",
        &output,
        &["maybe_await"],
    );

    // Non-literal operands: also no maybe_await (ADR-0043: all sends are sync).
    let left_var = Expression::Identifier(Identifier::new("base", Span::new(0, 4)));
    let right_lit = vec![Expression::Literal(Literal::Integer(2), Span::new(7, 8))];
    let doc2 = generator
        .generate_binary_op("**", &left_var, &right_lit)
        .unwrap();
    let output2 = doc2.to_pretty_string();
    assert_lacks(
        "no operand in ** should be wrapped with maybe_await",
        &output2,
        &["maybe_await"],
    );
}

#[test]
fn test_generate_concat_op_no_wrap() {
    use beamtalk_core::ast::Identifier;
    let mut generator = CoreErlangGenerator::new("test");
    // String literal ++ string literal: no maybe_await wrapping.
    let left = Expression::Literal(Literal::String("hello".into()), Span::new(0, 7));
    let right = vec![Expression::Literal(
        Literal::String(" world".into()),
        Span::new(11, 19),
    )];
    let doc = generator.generate_binary_op("++", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_lacks(
        "literal string operands in ++ should not be wrapped",
        &output,
        &["maybe_await"],
    );

    // Non-literal right operand: also no maybe_await (ADR-0043: all sends are sync).
    let left_lit = Expression::Literal(Literal::String("hi".into()), Span::new(0, 4));
    let right_var = vec![Expression::Identifier(Identifier::new(
        "suffix",
        Span::new(8, 14),
    ))];
    let doc2 = generator
        .generate_binary_op("++", &left_lit, &right_var)
        .unwrap();
    let output2 = doc2.to_pretty_string();
    assert_lacks(
        "no operand in ++ should be wrapped with maybe_await",
        &output2,
        &["maybe_await"],
    );
}

#[test]
fn test_generate_string_concatenation_operator() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::String("Hello".into()), Span::new(0, 7));
    let right = vec![Expression::Literal(
        Literal::String(" World".into()),
        Span::new(11, 19),
    )];
    let doc = generator.generate_binary_op("++", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    // BT-6580: a binary construction, which the BEAM can append to in place;
    // `iolist_to_binary` copied the accumulator on every append.
    assert_has(
        "Should build the result with one binary construction",
        &output,
        &["#{#<_ConcatBin", ">('all',8,'binary',['unsigned'|['big']])"],
    );
    assert_lacks(
        "Should not copy through iolist_to_binary",
        &output,
        &["iolist_to_binary", "binary_to_list"],
    );
    // BT-4173: tagged operands unwrap to bytes; the result re-tags.
    assert_has(
        "Should unwrap tagged operands",
        &output,
        &["string_to_binary"],
    );
    assert_has(
        "Should tag the concatenated result as a String",
        &output,
        &["{'beamtalk_string', #{"],
    );
}

fn concat_ident(name: &str, at: u32) -> Expression {
    Expression::Identifier(Identifier::new(
        name,
        Span::new(at, at + u32::try_from(name.len()).unwrap()),
    ))
}

fn concat_send(left: Expression, right: Expression, span: Span) -> Expression {
    Expression::MessageSend {
        receiver: Box::new(left),
        selector: MessageSelector::Binary("++".into()),
        arguments: vec![right],
        is_cast: false,
        span,
    }
}

/// The number of segments in each binary construction of `output`.
fn construction_segment_counts(output: &str) -> Vec<usize> {
    output
        .split("#{")
        .skip(1)
        .map(|rest| {
            let body = &rest[..rest.find("}#").expect("closed construction")];
            body.matches("('all',8,'binary'").count()
        })
        .filter(|&n| n > 0)
        .collect()
}

#[test]
fn test_concat_chain_with_inert_operands_is_one_construction() {
    // BT-6580: `text ++ line ++ "\n"` parses as `(text ++ line) ++ "\n"`; it
    // builds ONE three-part binary, not a two-part one appended to again.
    let mut generator = CoreErlangGenerator::new("test");
    let inner = concat_send(
        concat_ident("text", 0),
        concat_ident("line", 8),
        Span::new(0, 12),
    );
    let nl = vec![Expression::Literal(
        Literal::String("\n".into()),
        Span::new(16, 20),
    )];
    let output = generator
        .generate_binary_op("++", &inner, &nl)
        .unwrap()
        .to_pretty_string();
    assert_eq!(construction_segment_counts(&output), vec![3], "{output}");
    assert_eq!(
        output.matches("call 'erlang':'is_list'").count(),
        1,
        "{output}"
    );
    assert_lacks("no iolist_to_binary", &output, &["iolist_to_binary"]);
}

#[test]
fn test_concat_chain_stops_at_a_super_send() {
    // `super ++ x ++ "!"`: the inner `++` is a super send, not the operator, so
    // the chain must not absorb it (a bare `super` operand does not compile).
    let src = "Object subclass: Sub\n  shout: x => super ++ x ++ \"!\"\n";
    let code = codegen_error(src).map_or_else(|| codegen(src), |e| panic!("{e:?}"));
    let shout = &code[code
        .find("'__method_shout:'/2 = fun")
        .expect("shout: compiled")..];
    let shout = &shout[..shout.find("\n\n").unwrap_or(shout.len())];
    assert_has("super send of ++", shout, &["'++'"]);
    assert_eq!(construction_segment_counts(shout), vec![2], "{shout}");
}

#[test]
fn test_concat_chain_with_a_class_reference_or_free_name_stays_nested() {
    // A class reference (at the REPL prompt) can raise `class_not_found` and a free name
    // `undefined_variable`, so neither may be evaluated ahead of an earlier
    // step's check: `"a" ++ x ++ Missing` stays nested.
    for third in [
        Expression::ClassReference {
            name: Identifier::new("Missing", Span::new(10, 17)),
            package: None,
            span: Span::new(10, 17),
        },
        concat_ident("unbound", 10),
    ] {
        let mut generator = CoreErlangGenerator::new("test");
        let lit = Expression::Literal(Literal::String("a".into()), Span::new(0, 3));
        let inner = concat_send(lit, concat_ident("x", 7), Span::new(0, 8));
        let output = generator
            .generate_binary_op("++", &inner, &[third])
            .unwrap()
            .to_pretty_string();
        assert_eq!(construction_segment_counts(&output), vec![2, 2], "{output}");
    }
}

#[test]
fn test_concat_chain_with_a_send_after_the_second_operand_stays_nested() {
    // BT-6580: `a ++ b ++ c size printString` must check `b` before it
    // evaluates the third operand, so the chain is not flattened.
    let mut generator = CoreErlangGenerator::new("test");
    let inner = concat_send(concat_ident("a", 0), concat_ident("b", 5), Span::new(0, 6));
    let third = vec![Expression::MessageSend {
        receiver: Box::new(concat_ident("c", 10)),
        selector: MessageSelector::Unary("printString".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(10, 23),
    }];
    let output = generator
        .generate_binary_op("++", &inner, &third)
        .unwrap()
        .to_pretty_string();
    assert_eq!(construction_segment_counts(&output), vec![2, 2], "{output}");
}

#[test]
fn test_concat_chain_with_a_send_as_second_operand_is_one_construction() {
    // The second operand is evaluated before any step's check in nested form
    // too, so it may run code: `"x" ++ n printString ++ "y"` is one construction.
    let mut generator = CoreErlangGenerator::new("test");
    let lit =
        |s: &str, at: u32| Expression::Literal(Literal::String(s.into()), Span::new(at, at + 3));
    let second = Expression::MessageSend {
        receiver: Box::new(concat_ident("n", 7)),
        selector: MessageSelector::Unary("printString".into()),
        arguments: vec![],
        is_cast: false,
        span: Span::new(7, 20),
    };
    let inner = concat_send(lit("x", 0), second, Span::new(0, 20));
    let output = generator
        .generate_binary_op("++", &inner, &[lit("y", 24)])
        .unwrap()
        .to_pretty_string();
    assert_eq!(construction_segment_counts(&output), vec![3], "{output}");
    assert_lacks(
        "a string-literal head proves String: no is_list test",
        &output,
        &["is_list"],
    );
}

#[test]
fn test_concat_of_an_unknown_receiver_sends_the_message_in_its_last_arm() {
    // BT-6919: a first operand that is neither a List nor a String may have a
    // `++` of its own. Its answer decides the next step, so that arm is one
    // send per step.
    let mut generator = CoreErlangGenerator::new("test");
    let inner = concat_send(concat_ident("a", 0), concat_ident("b", 5), Span::new(0, 6));
    let output = generator
        .generate_binary_op(
            "++",
            &inner,
            &[Expression::Literal(
                Literal::String("c".into()),
                Span::new(10, 13),
            )],
        )
        .unwrap()
        .to_pretty_string();
    assert_eq!(construction_segment_counts(&output), vec![3], "{output}");
    assert_eq!(output.matches("'++', [").count(), 2, "{output}");
    assert_has(
        "tests for a List, then for a String",
        &output,
        &["call 'erlang':'is_list'", "'beamtalk_string', 2)"],
    );
}

#[test]
fn test_concat_starting_with_a_proven_kind_has_one_arm() {
    // BT-6919: no run-time test and no message send where the syntax proves
    // the first operand, also through an inner `++` left nested.
    for src in [
        "\"a\" ++ x printString ++ x size printString ++ \"!\"",
        "\"a{x}\" ++ y",
        "(\"a\" ++ x) ++ y printString",
        "#(1) ++ x asList ++ y asList",
    ] {
        let code = codegen(&format!(
            "Object subclass: Sub\n  shout: x with: y => {src}\n"
        ));
        let shout = &code[code
            .find("'__method_shout:with:'/3 = fun")
            .expect("compiled")..];
        let shout = &shout[..shout.find("\n\n").unwrap_or(shout.len())];
        assert_lacks(
            src,
            shout,
            &["'beamtalk_message_dispatch':'send'(_ConcatArg"],
        );
    }
}

#[test]
fn test_generate_strict_equality_operator() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(42), Span::new(0, 2));
    let right = vec![Expression::Literal(Literal::Integer(42), Span::new(6, 8))];
    let doc = generator.generate_binary_op("=:=", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Should use strict equality =:=",
        &output,
        &["call 'erlang':'=:='"],
    );
}

#[test]
fn test_generate_loose_inequality_operator() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(42), Span::new(0, 2));
    let right = vec![Expression::Literal(Literal::Integer(99), Span::new(7, 9))];
    let doc = generator.generate_binary_op("/=", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Should use loose inequality /= (negation of ==)",
        &output,
        &["call 'erlang':'/='"],
    );
}

#[test]
fn test_generate_loose_equality_operator() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(5), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(5), Span::new(6, 7))];
    let doc = generator.generate_binary_op("==", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Should use loose equality ==",
        &output,
        &["call 'erlang':'=='"],
    );
    assert_eq!(output, "call 'erlang':'=='(5, 5)");
}

// ── Binary-operator error paths ────────────────────────────────────────────

#[test]
fn test_binary_op_wrong_argument_count_returns_error() {
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(1), Span::new(0, 1));
    let result = generator.generate_binary_op("+", &left, &[]);
    assert!(
        result.is_err(),
        "generate_binary_op with 0 arguments must return an error"
    );
}

#[test]
fn test_binary_op_without_a_lowering_is_sent() {
    // BT-6946: an operator no built-in class defines is a class's own message.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(Literal::Integer(1), Span::new(0, 1));
    let right = vec![Expression::Literal(Literal::Integer(2), Span::new(5, 6))];
    let doc = generator.generate_binary_op("->", &left, &right).unwrap();
    assert_eq!(
        doc.to_pretty_string(),
        "call 'beamtalk_message_dispatch':'send'(1, '->', [2])"
    );
}

// ── Concat-op dispatch branches ────────────────────────────────────────────

#[test]
fn test_concat_op_list_literal_uses_list_append() {
    // Left operand is a list literal → is_list = true → should emit erlang:'++'.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Literal(
        Literal::List(vec![Literal::Integer(1), Literal::Integer(2)]),
        Span::new(0, 6),
    );
    let right = vec![Expression::Literal(
        Literal::List(vec![Literal::Integer(3)]),
        Span::new(10, 13),
    )];
    let doc = generator.generate_binary_op("++", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "List ++ should use 'erlang':'++'",
        &output,
        &["'erlang':'++'"],
    );
    assert_lacks(
        "List ++ must not use iolist_to_binary",
        &output,
        &["iolist_to_binary"],
    );
}

#[test]
fn test_concat_op_identifier_left_uses_runtime_dispatch() {
    // Left operand is an identifier (type unknown at compile time) →
    // should emit a runtime is_list check that dispatches to either
    // erlang:'++' or a binary construction depending on the runtime value.
    let mut generator = CoreErlangGenerator::new("test");
    let left = Expression::Identifier(Identifier::new("xs", Span::new(0, 2)));
    let right = vec![Expression::Identifier(Identifier::new(
        "ys",
        Span::new(6, 8),
    ))];
    let doc = generator.generate_binary_op("++", &left, &right).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Non-literal ++ should emit a runtime is_list type check",
        &output,
        &["is_list"],
    );
    assert_has(
        "Runtime dispatch must include the list path 'erlang':'++'",
        &output,
        &["'erlang':'++'"],
    );
    assert_has(
        "Runtime dispatch must include the String path, a binary construction",
        &output,
        &["{'beamtalk_string', #{"],
    );
}

#[test]
fn test_fresh_var_generation() {
    let mut generator = CoreErlangGenerator::new("test");
    let var1 = generator.fresh_var("temp");
    let var2 = generator.fresh_var("temp");
    assert_ne!(var1, var2);
    assert!(var1.starts_with("_temp"));
    assert!(var2.starts_with("_temp"));
}

#[test]
fn test_class_name_derived_from_module() {
    let generator = CoreErlangGenerator::new("my_counter_actor");
    assert_eq!(generator.class_name(), "MyCounterActor");

    let generator = CoreErlangGenerator::new("simple");
    assert_eq!(generator.class_name(), "Simple");
}

#[test]
fn test_class_name_from_identity_overrides_module() {
    let mut generator = CoreErlangGenerator::new("bt@stdlib@string");
    generator.set_class_identity(Some(util::ClassIdentity::new("String")));
    assert_eq!(generator.class_name(), "String");
}

#[test]
fn test_class_name_to_module_name() {
    // Single word
    assert_eq!(beamtalk_core::ast::to_module_name("Counter"), "counter");

    // Multi-word CamelCase
    assert_eq!(
        beamtalk_core::ast::to_module_name("MyCounterActor"),
        "my_counter_actor"
    );

    // With acronyms
    assert_eq!(
        beamtalk_core::ast::to_module_name("HTTPRouter"),
        "httprouter"
    );

    // Mixed case
    assert_eq!(
        beamtalk_core::ast::to_module_name("HTTPSConnection"),
        "httpsconnection"
    );
}

#[test]
fn test_generated_core_erlang_compiles() {
    // Test a self-contained Core Erlang module to verify syntax is valid
    // This specifically tests that:
    // 1. Empty map syntax ~{}~ compiles correctly
    // 2. The overall Core Erlang structure is valid
    // Full gen_server integration is tested in integration tests
    let core_erlang = r"module 'test_module' ['get_methods'/0, 'simple_fun'/0]
  attributes []

'get_methods'/0 = fun () ->
    ~{}~

'simple_fun'/0 = fun () ->
    42

end
";

    assert_compiles_through_erlc("test_module", core_erlang);
}

#[test]
fn test_string_literal_core_erlang_compiles() {
    // Test that string literals compile correctly through the full pipeline
    // This tests the new binary syntax: #{#<value>(8,1,'integer',['unsigned'|['big']]),...}#
    let core_erlang = r"module 'test_string' ['get_greeting'/0]
  attributes []

'get_greeting'/0 = fun () ->
    #{#<104>(8,1,'integer',['unsigned'|['big']]),#<105>(8,1,'integer',['unsigned'|['big']])}#

end
";

    assert_compiles_through_erlc("test_string", core_erlang);
}

#[test]
fn test_temp_vars_dont_shadow_user_identifiers() {
    let mut generator = CoreErlangGenerator::new("test");

    // First, generate a whileTrue: which creates internal _Loop, _Cond, _Body temps
    let condition_block = Block::new(
        vec![],
        vec![bare(Expression::Identifier(Identifier::new(
            "false",
            Span::new(1, 6),
        )))],
        Span::new(0, 7),
    );
    let body_block = Block::new(vec![], vec![], Span::new(8, 10));

    let receiver = Expression::Block(condition_block);
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("whileTrue:", Span::new(7, 17))]);
    let arguments = vec![Expression::Block(body_block)];

    let _doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();

    // generate_message_send registers temp vars as a side effect;
    // the document output is discarded since we only need the scope state.

    // Now push a scope with a user variable named "Loop"
    generator.push_scope();
    let user_loop_var = generator.fresh_var("Loop");

    // Access the "Loop" identifier - it should resolve to the user's binding
    let loop_id = Identifier::new("Loop", Span::new(0, 4));
    let doc = generator.generate_identifier(&loop_id).unwrap();
    let output = doc.to_pretty_string();

    // The identifier should resolve to the user's variable, not an internal temp
    assert_has(
        &format!("User identifier 'Loop' should resolve to user's binding {user_loop_var}"),
        &output,
        &[user_loop_var.as_str()],
    );

    generator.pop_scope();
}

#[test]
fn test_generate_empty_map_literal() {
    let mut generator = CoreErlangGenerator::new("test");
    let pairs = vec![];
    let doc = generator.generate_map_literal(&pairs).unwrap();
    assert_eq!(doc.to_pretty_string().trim(), "~{}~");
}

#[test]
fn test_generate_map_literal_with_atoms() {
    let mut generator = CoreErlangGenerator::new("test");

    let pairs = vec![
        MapPair::new(
            Expression::Literal(Literal::Symbol("name".into()), Span::new(2, 7)),
            Expression::Literal(Literal::String("Alice".into()), Span::new(11, 18)),
            Span::new(2, 18),
        ),
        MapPair::new(
            Expression::Literal(Literal::Symbol("age".into()), Span::new(20, 24)),
            Expression::Literal(Literal::Integer(30), Span::new(28, 30)),
            Span::new(20, 30),
        ),
    ];

    let doc = generator.generate_map_literal(&pairs).unwrap();
    let output = doc.to_pretty_string();
    // Symbols become atoms in Core Erlang
    assert_has("Output should contain 'name'", &output, &["'name'"]);
    assert_has(
        "Output should contain the String",
        &output,
        &["{'beamtalk_string', call 'erlang':'list_to_binary'(\"Alice\")}"],
    );
    assert_has("Output should contain 'age'", &output, &["'age'"]);
    assert_has("Output should contain 30", &output, &["30"]);
}

#[test]
fn test_generate_tuple_literal_is_direct_tuple() {
    // BT-3969 / ADR 0136: `{#ok, 1}` lowers to a Core Erlang tuple, not a
    // `Tuple withAll:` send.
    let mut generator = CoreErlangGenerator::new("test");
    let elements = vec![
        Expression::Literal(Literal::Symbol("ok".into()), Span::new(1, 4)),
        Expression::Literal(Literal::Integer(1), Span::new(6, 7)),
    ];
    let doc = generator.generate_tuple_literal(&elements).unwrap();
    assert_eq!(doc.to_pretty_string(), "{'ok', 1}");
    let doc = generator.generate_tuple_literal(&[]).unwrap();
    assert_eq!(doc.to_pretty_string(), "{}");
}

#[test]
fn test_generate_tuple_literal_compiles() {
    let code = codegen(
        "Object subclass: T\n  m => #(#binary, {#active, false}, {#backlog, 1024}, {}, {#ok})",
    );
    assert_has(
        "expected a direct Core Erlang tuple",
        &code,
        &["{'active', 'false'}"],
    );
    assert_lacks(
        "tuple literal must not desugar to a withAll: send",
        &code,
        &["withAll:"],
    );
    assert_compiles_through_erlc("test", &code);
}

#[test]
fn test_generate_map_literal_compiles() {
    // uses the shared `codegen()` class-method helper (workspace
    // mode) rather than `generate_repl_expression` — map-literal Core
    // Erlang representation doesn't depend on REPL vs class-method context,
    // and this keeps the test (which needs the `#[cfg(test)]`-only
    // `assert_compiles_through_erlc`, a dev-dependency-gated helper not
    // reachable from the standalone `beamtalk-repl` crate) inside
    // `beamtalk-core` rather than needing a crate boundary crossing.
    let code = codegen("Object subclass: T\n  m => #{#key => \"value\"}");

    // Verify the generated Core Erlang contains the map literal syntax
    assert_has("Should contain Core Erlang map syntax ~{", &code, &["~{"]);
    // Symbols become atoms in Core Erlang
    assert_has("test_generate_map_literal_compiles", &code, &["'key'"]);
    // Strings are represented as binaries with character codes
    assert_has("String should be represented as binary", &code, &["#<"]);

    // Verify the generated code compiles through erlc. Module name must
    // match `codegen()`'s hardcoded module name ("test"), not an arbitrary
    // label — `erlc` rejects a mismatch between the `-module` attribute and
    // the source file name it derives from this argument.
    assert_compiles_through_erlc("test", &code);
}

#[test]
fn test_dictionary_at_on_identifier() {
    // Dictionary methods now go through runtime dispatch
    // person at: #name -> beamtalk_message_dispatch:send(person, 'at:', ['name'])
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();
    generator.bind_var("person", "Person");

    let receiver = Expression::Identifier(Identifier::new("person", Span::new(0, 6)));
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("at:", Span::new(7, 10))]);
    let arguments = vec![Expression::Literal(
        Literal::Symbol("name".into()),
        Span::new(11, 16),
    )];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    // Unified dispatch
    assert_has(
        "Should generate unified dispatch for at:",
        &output,
        &["beamtalk_message_dispatch", "'at:'"],
    );
}

#[test]
fn test_dictionary_at_put_on_identifier() {
    // Dictionary methods now go through runtime dispatch
    // person at: #age put: 31 -> beamtalk_message_dispatch:send(person, 'at:put:', ['age', 31])
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();
    generator.bind_var("person", "Person");

    let receiver = Expression::Identifier(Identifier::new("person", Span::new(0, 6)));
    let selector = MessageSelector::Keyword(vec![
        KeywordPart::new("at:", Span::new(7, 10)),
        KeywordPart::new("put:", Span::new(14, 18)),
    ]);
    let arguments = vec![
        Expression::Literal(Literal::Symbol("age".into()), Span::new(11, 14)),
        Expression::Literal(Literal::Integer(31), Span::new(19, 21)),
    ];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Should generate unified dispatch for at:put:",
        &output,
        &["beamtalk_message_dispatch", "'at:put:'"],
    );
}

#[test]
fn test_dictionary_size_on_identifier() {
    // Dictionary methods now go through runtime dispatch
    // person size -> beamtalk_message_dispatch:send(person, 'size', [])
    let mut generator = CoreErlangGenerator::new("test");
    generator.push_scope();
    generator.bind_var("person", "Person");

    let receiver = Expression::Identifier(Identifier::new("person", Span::new(0, 6)));
    let selector = MessageSelector::Unary("size".into());

    let doc = generator
        .generate_message_send(&receiver, &selector, &[])
        .unwrap();
    let output = doc.to_pretty_string();

    assert_has(
        "Should generate unified dispatch for size",
        &output,
        &["beamtalk_message_dispatch", "'size'"],
    );
}

#[test]
fn test_as_type_erasure() {
    // `x asType: Integer` should erase to just the receiver `x`
    let mut generator = CoreErlangGenerator::new("test");
    let receiver = Expression::Identifier(Identifier::new("x", Span::new(0, 1)));
    let selector = MessageSelector::Keyword(vec![KeywordPart::new("asType:", Span::new(2, 9))]);
    let arguments = vec![Expression::ClassReference {
        name: Identifier::new("Integer", Span::new(10, 17)),
        span: Span::new(10, 17),
        package: None,
    }];

    let doc = generator
        .generate_message_send(&receiver, &selector, &arguments)
        .unwrap();
    let output = doc.to_pretty_string();
    // asType: should be erased — no dispatch, no beamtalk_message_dispatch
    assert_lacks(
        "asType: should be erased, not dispatched",
        &output,
        &["beamtalk_message_dispatch"],
    );
    assert_lacks(
        "asType: should not appear in generated code",
        &output,
        &["asType"],
    );
    // The output should just be the variable reference
    assert!(
        output.contains('x') || output.contains("_x"),
        "asType: should generate only the receiver expression. Got: {output}"
    );
}

#[test]
fn test_binary_pattern_integer_segment() {
    // <<version:8>> — single integer segment, default signedness/endianness
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("version", Span::new(0, 7))),
        size: Some(Box::new(Expression::Literal(
            Literal::Integer(8),
            Span::new(8, 9),
        ))),
        segment_type: Some(BinarySegmentType::Integer),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 9),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    // Must contain: #<Version>(8,1,'integer',['unsigned'|['big']])
    assert_has("Expected #< in binary segment", &output, &["#<"]);
    assert_has("Expected 'integer' type", &output, &["'integer'"]);
    assert_has("Expected 'unsigned' signedness", &output, &["'unsigned'"]);
    assert_has("Expected 'big' endianness", &output, &["'big'"]);
}

#[test]
fn test_binary_pattern_binary_segment() {
    // <<rest/binary>> — binary/rest segment with 'all' size and unit 8
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("rest", Span::new(0, 4))),
        size: None,
        segment_type: Some(BinarySegmentType::Binary),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 4),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has("Expected 'all' size", &output, &["'all'"]);
    assert_has("Expected 'binary' type", &output, &["'binary'"]);
}

#[test]
fn test_binary_pattern_bitstring_segment() {
    // BT-4097: <<rest/bits>> — Core patterns have no `bitstring` type;
    // like `erlc`, emit `binary` with unit 1.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("rest", Span::new(0, 4))),
        size: None,
        segment_type: Some(BinarySegmentType::Bitstring),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 4),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has("Expected 'all' size", &output, &["'all'"]);
    assert_has("Expected 'binary' type (unit 1)", &output, &["'binary'"]);
    assert_lacks(
        "Core patterns have no 'bitstring' type",
        &output,
        &["'bitstring'"],
    );
}

#[test]
fn test_binary_pattern_utf8_segment() {
    // <<codepoint/utf8>> — UTF-8 segment with 'undefined' size and unit
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("cp", Span::new(0, 2))),
        size: None,
        segment_type: Some(BinarySegmentType::Utf8),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 2),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "UTF-8 segment should have 'undefined' size",
        &output,
        &["'undefined'"],
    );
    assert_has("Expected 'utf8' type", &output, &["'utf8'"]);
}

#[test]
fn test_binary_pattern_utf16_utf32_segments() {
    // BT-4143: <<c/utf16, d/utf32>> — like `erlc`, 'undefined' size and
    // unit with the utf16/utf32 type atoms.
    let mut generator = CoreErlangGenerator::new("test");
    for (name, ty) in [
        ("c", BinarySegmentType::Utf16),
        ("d", BinarySegmentType::Utf32),
    ] {
        let seg = BinarySegment {
            value: Pattern::Variable(Identifier::new(name, Span::new(0, 1))),
            size: None,
            segment_type: Some(ty),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 1),
        };
        let doc = generator.generate_binary_segment(&seg).unwrap();
        let output = doc.to_pretty_string();
        let expected = match ty {
            BinarySegmentType::Utf16 => "'utf16'",
            _ => "'utf32'",
        };
        assert_has(&format!("Expected {expected} type"), &output, &[expected]);
        assert_has(
            "UTF segment should have 'undefined' size and unit",
            &output,
            &["'undefined'"],
        );
    }
}

#[test]
fn test_binary_pattern_explicit_unit_segment() {
    // BT-4143: <<v:2/unit:8>> — the explicit unit overrides the default.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("v", Span::new(0, 1))),
        size: Some(Box::new(Expression::Literal(
            Literal::Integer(2),
            Span::new(2, 3),
        ))),
        segment_type: None,
        signedness: None,
        endianness: None,
        unit: Some(8),
        span: Span::new(0, 1),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    // erlc: #<V>(2,8,'integer',['unsigned'|['big']])
    assert_has(
        "Expected (2,8,'integer' size/unit/type",
        &output,
        &["(2,8,'integer'"],
    );
}

#[test]
fn test_binary_pattern_float_literal_value() {
    // BT-4143: <<1.5/float>> — the float literal is the segment value.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Literal(Literal::Float(1.5), Span::new(0, 3)),
        size: None,
        segment_type: Some(BinarySegmentType::Float),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 3),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    // erlc: #<1.5...e+00>(64,1,'float',['unsigned'|['big']])
    assert_has("Expected float literal value", &output, &["1.5"]);
    assert_has(
        "Expected (64,1,'float' size/unit/type",
        &output,
        &["(64,1,'float'"],
    );
}

#[test]
fn test_binary_pattern_integer_and_char_in_float_segment_lower_as_floats() {
    // BT-4376: erlc rewrites <<1/float>> to #<1.0e0>(64,1,'float',…); an
    // integer value in a float segment would be a never-matching clause.
    let cases = [
        (Literal::Integer(1), "#<1.0>(64,1,'float'"),
        (Literal::Integer(-3), "#<-3.0>(64,1,'float'"),
        (Literal::Character('A'), "#<65.0>(64,1,'float'"),
    ];
    for (lit, expected) in cases {
        let mut generator = CoreErlangGenerator::new("test");
        let seg = BinarySegment {
            value: Pattern::Literal(lit.clone(), Span::new(0, 1)),
            size: None,
            segment_type: Some(BinarySegmentType::Float),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 1),
        };
        let output = generator
            .generate_binary_segment(&seg)
            .unwrap()
            .to_pretty_string();
        assert!(
            output.starts_with(expected),
            "{lit:?}: expected {expected}…, got: {output}"
        );
    }
}

#[test]
fn test_binary_pattern_sizeless_binary_with_unit() {
    // BT-4376: erlc accepts <<X/binary-unit:16>> — size 'all', unit 16.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("x", Span::new(0, 1))),
        size: None,
        segment_type: Some(BinarySegmentType::Binary),
        signedness: None,
        endianness: None,
        unit: Some(16),
        span: Span::new(0, 1),
    };
    let output = generator
        .generate_binary_segment(&seg)
        .unwrap()
        .to_pretty_string();
    assert_has(
        "Expected ('all',16,'binary' size/unit/type",
        &output,
        &[">('all',16,'binary'"],
    );
}

#[test]
fn test_binary_pattern_string_literal_value_folds() {
    // BT-4143: <<"hi">> — the bytes fold to one big-endian integer, like
    // `erlc` (#<26729>(16,1,'integer',...)); a 12-byte string exercises the
    // bignum path past the u64 ceiling.
    let mut generator = CoreErlangGenerator::new("test");
    for (text, folded, bits) in [
        ("hi", "26729", 16),
        ("hello world!", "32309054545037006034346730529", 96),
        // Non-ASCII folds UTF-8 bytes (Beamtalk source is UTF-8): "hé" is
        // 68 C3 A9, a deliberate divergence from `erlc`'s file encoding.
        ("hé", "6865833", 24),
        // Degenerate: the empty string folds to zero with a zero size.
        ("", "0", 0),
    ] {
        let seg = BinarySegment {
            value: Pattern::Literal(Literal::String(text.into()), Span::new(0, 2)),
            size: None,
            segment_type: None,
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 2),
        };
        let doc = generator.generate_binary_segment(&seg).unwrap();
        let output = doc.to_pretty_string();
        assert_has(
            &format!("Expected folded string value for {text:?}"),
            &output,
            &[format!("#<{folded}>({bits},1,'integer'").as_str()],
        );
    }
}

#[test]
fn test_binary_pattern_integer_literal_with_utf16() {
    // BT-4143: <<65/utf16>> — like `erlc`, an integer literal keeps the
    // 'undefined' size/unit of its utf16 type.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Literal(Literal::Integer(65), Span::new(0, 2)),
        size: None,
        segment_type: Some(BinarySegmentType::Utf16),
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 2),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Expected utf16 integer segment",
        &output,
        &["#<65>('undefined','undefined','utf16'"],
    );
}

#[test]
fn test_binary_pattern_utf_string_expands_per_character() {
    // BT-4143: <<"hi"/utf16>> lowers to one segment per character, exactly
    // like `erlc` — endianness rides along on each expanded segment.
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Literal(Literal::String("hi".into()), Span::new(0, 4)),
        size: None,
        segment_type: Some(BinarySegmentType::Utf16),
        signedness: None,
        endianness: Some(BinaryEndianness::Little),
        unit: None,
        span: Span::new(0, 4),
    };
    let doc = generator
        .generate_binary_pattern(std::slice::from_ref(&seg))
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Expected first character segment",
        &output,
        &["#<104>('undefined','undefined','utf16',['unsigned'|['little']])"],
    );
    assert_has(
        "Expected second character segment",
        &output,
        &["#<105>('undefined','undefined','utf16',['unsigned'|['little']])"],
    );
}

#[test]
fn test_binary_pattern_character_literal_value() {
    // BT-4143: <<$A>> — the codepoint is the segment value, like `erlc`
    // (#<65>(8,1,'integer',...)).
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Literal(Literal::Character('A'), Span::new(0, 2)),
        size: None,
        segment_type: None,
        signedness: None,
        endianness: None,
        unit: None,
        span: Span::new(0, 2),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Expected codepoint segment value",
        &output,
        &["#<65>(8,1,'integer'"],
    );
}

#[test]
fn test_binary_pattern_signed_little_segment() {
    // <<val:16/signed-little>> — signed little-endian integer
    let mut generator = CoreErlangGenerator::new("test");
    let seg = BinarySegment {
        value: Pattern::Variable(Identifier::new("val", Span::new(0, 3))),
        size: Some(Box::new(Expression::Literal(
            Literal::Integer(16),
            Span::new(4, 6),
        ))),
        segment_type: Some(BinarySegmentType::Integer),
        signedness: Some(BinarySignedness::Signed),
        endianness: Some(BinaryEndianness::Little),
        unit: None,
        span: Span::new(0, 6),
    };
    let doc = generator.generate_binary_segment(&seg).unwrap();
    let output = doc.to_pretty_string();
    assert_has("Expected 'signed'", &output, &["'signed'"]);
    assert_has("Expected 'little'", &output, &["'little'"]);
}

#[test]
fn test_binary_pattern_whole_pattern() {
    // <<version:8, rest/binary>> — full binary pattern
    let mut generator = CoreErlangGenerator::new("test");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("version", Span::new(0, 7))),
                size: Some(Box::new(Expression::Literal(
                    Literal::Integer(8),
                    Span::new(8, 9),
                ))),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 9),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("rest", Span::new(11, 15))),
                size: None,
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(11, 15),
            },
        ],
        span: Span::new(0, 17),
    };
    let doc = generator.generate_pattern(&pattern).unwrap();
    let output = doc.to_pretty_string();
    // Should wrap in #{...}#
    assert!(
        output.starts_with("#{"),
        "Expected #{{ prefix, got: {output}"
    );
    assert!(output.ends_with("}#"), "Expected }}# suffix, got: {output}");
    // Should contain both segments
    assert_has("Expected integer segment", &output, &["'integer'"]);
    assert_has("Expected binary segment", &output, &["'binary'"]);
}

#[test]
fn test_binary_pattern_size_bound_by_earlier_segment_needs_split() {
    // BT-4096: Core Erlang requires segment sizes bound *before* the
    // pattern, so `generate_pattern` alone cannot emit
    // `<<n:8, payload:n/binary, ...>>` — only the segmented arm path (see
    // `test_segmented_binary_arm_splits`) handles it. Direct lowering is a
    // clean error, never invalid Core Erlang.
    let mut generator = CoreErlangGenerator::new("test");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("n", Span::new(0, 1))),
                size: Some(Box::new(Expression::Literal(
                    Literal::Integer(8),
                    Span::new(2, 3),
                ))),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 3),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("payload", Span::new(5, 12))),
                size: Some(Box::new(Expression::Identifier(Identifier::new(
                    "n",
                    Span::new(13, 14),
                )))),
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(5, 14),
            },
        ],
        span: Span::new(0, 14),
    };
    let err = generator
        .generate_pattern(&pattern)
        .expect_err("dependent sizes need the segmented arm path");
    assert!(
        err.to_string().contains('n'),
        "Error should name the unbound variable, got: {err}"
    );
}

#[test]
fn test_binary_pattern_outer_size_stays_inline() {
    // BT-4096: a size bound outside the pattern (parameter/local) emits
    // inline — no split needed. Mirrors `take:from:` in binary_patterns_test.
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("n", "N");
    let pattern = Pattern::Binary {
        segments: vec![BinarySegment {
            value: Pattern::Variable(Identifier::new("payload", Span::new(0, 7))),
            size: Some(Box::new(Expression::Identifier(Identifier::new(
                "n",
                Span::new(8, 9),
            )))),
            segment_type: Some(BinarySegmentType::Binary),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 9),
        }],
        span: Span::new(0, 9),
    };
    let doc = generator.generate_pattern(&pattern).unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Expected size to reference outer variable N",
        &output,
        &["#<Payload@>(N,"],
    );
    assert_lacks(
        "Size must not compile to a field read",
        &output,
        &["maps:get"],
    );
}

#[test]
fn test_plan_binary_split_chunks() {
    // BT-4096: split planning over `<<n:8, payload:n/binary, rest/binary>>`.
    use crate::core_erlang::patterns::binary_patterns::plan_binary_split;
    let segments = vec![
        BinarySegment {
            value: Pattern::Variable(Identifier::new("n", Span::new(0, 1))),
            size: Some(Box::new(Expression::Literal(
                Literal::Integer(8),
                Span::new(2, 3),
            ))),
            segment_type: Some(BinarySegmentType::Integer),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 3),
        },
        BinarySegment {
            value: Pattern::Variable(Identifier::new("payload", Span::new(5, 12))),
            size: Some(Box::new(Expression::Identifier(Identifier::new(
                "n",
                Span::new(13, 14),
            )))),
            segment_type: Some(BinarySegmentType::Binary),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(5, 14),
        },
        BinarySegment {
            value: Pattern::Variable(Identifier::new("rest", Span::new(16, 20))),
            size: None,
            segment_type: Some(BinarySegmentType::Binary),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(16, 20),
        },
    ];
    let plan = plan_binary_split(&segments);
    assert_eq!(plan.len(), 2, "expected a split before payload");
    assert_eq!((plan[0].start, plan[0].end), (0, 1));
    assert_eq!((plan[1].start, plan[1].end), (1, 3));
    assert!(plan[0].hoists.is_empty() && plan[1].hoists.is_empty());
}

#[test]
fn test_plan_binary_split_hoists_size_expressions() {
    // BT-4097: `<<a:(4 - q), b:(4 + q), rest/binary>>` stays one chunk —
    // outer-var expressions hoist without splitting.
    use crate::core_erlang::patterns::binary_patterns::plan_binary_split;
    use beamtalk_core::ast::MessageSelector;
    let size_expr = |op: &str| {
        Box::new(Expression::Parenthesized {
            expression: Box::new(Expression::MessageSend {
                receiver: Box::new(Expression::Literal(Literal::Integer(4), Span::new(0, 1))),
                selector: MessageSelector::Binary(op.into()),
                arguments: vec![Expression::Identifier(Identifier::new(
                    "q",
                    Span::new(0, 1),
                ))],
                span: Span::new(0, 1),
                is_cast: false,
            }),
            span: Span::new(0, 1),
        })
    };
    let segments = vec![
        BinarySegment {
            value: Pattern::Variable(Identifier::new("a", Span::new(0, 1))),
            size: Some(size_expr("-")),
            segment_type: Some(BinarySegmentType::Integer),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 1),
        },
        BinarySegment {
            value: Pattern::Variable(Identifier::new("b", Span::new(0, 1))),
            size: Some(size_expr("+")),
            segment_type: Some(BinarySegmentType::Integer),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 1),
        },
        BinarySegment {
            value: Pattern::Variable(Identifier::new("rest", Span::new(0, 1))),
            size: None,
            segment_type: Some(BinarySegmentType::Binary),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 1),
        },
    ];
    let plan = plan_binary_split(&segments);
    assert_eq!(
        plan.len(),
        1,
        "outer-var expressions hoist without splitting"
    );
    assert_eq!(plan[0].hoists, vec![0, 1]);
}

#[test]
fn test_segmented_binary_arm_splits() {
    // BT-4096 end to end at codegen level: a top-level
    // `<<n:8, payload:n/binary, rest/binary>>` arm becomes nested matches
    // over an `('all',1,'binary')` rest tail, like `erlc` emits.
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("bin", "Bin");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("n", Span::new(0, 1))),
                size: Some(Box::new(Expression::Literal(
                    Literal::Integer(8),
                    Span::new(2, 3),
                ))),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 3),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("payload", Span::new(5, 12))),
                size: Some(Box::new(Expression::Identifier(Identifier::new(
                    "n",
                    Span::new(13, 14),
                )))),
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(5, 14),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("rest", Span::new(16, 20))),
                size: None,
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(16, 20),
            },
        ],
        span: Span::new(0, 20),
    };
    let arms = vec![
        MatchArm::new(
            pattern,
            Expression::Identifier(Identifier::new("payload", Span::new(0, 7))),
            Span::new(0, 20),
        ),
        MatchArm::new(
            Pattern::Wildcard(Span::new(0, 1)),
            Expression::Literal(Literal::Integer(0), Span::new(0, 1)),
            Span::new(0, 1),
        ),
    ];
    let scrutinee = Expression::Identifier(Identifier::new("bin", Span::new(0, 3)));
    let doc = generator
        .generate_match(&scrutinee, &arms)
        .unwrap()
        .into_value("generate_match")
        .unwrap();
    let output = doc.to_pretty_string();
    assert!(
        output.matches("case ").count() >= 3,
        "Expected nested cases for the split arm, got: {output}"
    );
    assert_has(
        "Expected an ('all',1,'binary') split tail",
        &output,
        &["'all',1,'binary'"],
    );
    assert_has(
        "Expected the inner chunk to use N bound by the outer match",
        &output,
        &["#<Payload@>(N@,"],
    );
}

#[test]
fn test_segmented_binary_arm_hoists_size_expression_under_try() {
    // Review finding 1: `<<a:(4 - q), rest/binary>>` evaluates the size
    // under `try`/`catch` (catch answers the later arms), so a raising
    // size fails the arm instead of crashing the match.
    use beamtalk_core::ast::MessageSelector;
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("bin", "Bin");
    generator.bind_var("q", "Q");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("a", Span::new(0, 1))),
                size: Some(Box::new(Expression::Parenthesized {
                    expression: Box::new(Expression::MessageSend {
                        receiver: Box::new(Expression::Literal(
                            Literal::Integer(4),
                            Span::new(0, 1),
                        )),
                        selector: MessageSelector::Binary("-".into()),
                        arguments: vec![Expression::Identifier(Identifier::new(
                            "q",
                            Span::new(0, 1),
                        ))],
                        span: Span::new(0, 1),
                        is_cast: false,
                    }),
                    span: Span::new(0, 1),
                })),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 1),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("rest", Span::new(0, 1))),
                size: None,
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 1),
            },
        ],
        span: Span::new(0, 1),
    };
    let arms = vec![
        MatchArm::new(
            pattern,
            Expression::Identifier(Identifier::new("a", Span::new(0, 1))),
            Span::new(0, 1),
        ),
        MatchArm::new(
            Pattern::Wildcard(Span::new(0, 1)),
            Expression::Literal(Literal::Integer(0), Span::new(0, 1)),
            Span::new(0, 1),
        ),
    ];
    let scrutinee = Expression::Identifier(Identifier::new("bin", Span::new(0, 3)));
    let doc = generator
        .generate_match(&scrutinee, &arms)
        .unwrap()
        .into_value("generate_match")
        .unwrap();
    let output = doc.to_pretty_string();
    assert_has(
        "Expected the hoisted size under try/catch",
        &output,
        &["try ", "catch <"],
    );
    assert_lacks(
        "Hoists must not use bare lets (a raise would crash)",
        &output,
        &["let _Size"],
    );
}

#[test]
fn test_trivial_parenthesized_size_stays_inline() {
    // Review finding 6: `<<a:(8), rest/binary>>` emits no hoist and no
    // split tail. BT-4173: binary arms route through the chain (per-arm
    // String-unwrapping needs it), so one native case becomes the
    // unwrap case plus the arm case.
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("bin", "Bin");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("a", Span::new(0, 1))),
                size: Some(Box::new(Expression::Parenthesized {
                    expression: Box::new(Expression::Literal(Literal::Integer(8), Span::new(0, 1))),
                    span: Span::new(0, 1),
                })),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 1),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("rest", Span::new(0, 1))),
                size: None,
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 1),
            },
        ],
        span: Span::new(0, 1),
    };
    let arms = vec![
        MatchArm::new(
            pattern,
            Expression::Identifier(Identifier::new("a", Span::new(0, 1))),
            Span::new(0, 1),
        ),
        MatchArm::new(
            Pattern::Wildcard(Span::new(0, 1)),
            Expression::Literal(Literal::Integer(0), Span::new(0, 1)),
            Span::new(0, 1),
        ),
    ];
    let scrutinee = Expression::Identifier(Identifier::new("bin", Span::new(0, 3)));
    let doc = generator
        .generate_match(&scrutinee, &arms)
        .unwrap()
        .into_value("generate_match")
        .unwrap();
    let output = doc.to_pretty_string();
    assert_lacks(
        "Trivial parenthesized sizes must not hoist",
        &output,
        &["_Size"],
    );
    assert_has(
        "Binary arm should unwrap a String scrutinee",
        &output,
        &["'beamtalk_string'"],
    );
}

#[test]
fn test_binary_pattern_forward_reference_is_clean_error() {
    // Review finding 8: `<<payload:n/binary, n:8>>` names `n` before it is
    // bound — a clean error, never invalid Core Erlang.
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("bin", "Bin");
    let pattern = Pattern::Binary {
        segments: vec![
            BinarySegment {
                value: Pattern::Variable(Identifier::new("payload", Span::new(0, 7))),
                size: Some(Box::new(Expression::Identifier(Identifier::new(
                    "n",
                    Span::new(8, 9),
                )))),
                segment_type: Some(BinarySegmentType::Binary),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(0, 9),
            },
            BinarySegment {
                value: Pattern::Variable(Identifier::new("n", Span::new(11, 12))),
                size: Some(Box::new(Expression::Literal(
                    Literal::Integer(8),
                    Span::new(13, 14),
                ))),
                segment_type: Some(BinarySegmentType::Integer),
                signedness: None,
                endianness: None,
                unit: None,
                span: Span::new(11, 14),
            },
        ],
        span: Span::new(0, 14),
    };
    let arms = vec![MatchArm::new(
        pattern,
        Expression::Identifier(Identifier::new("payload", Span::new(0, 7))),
        Span::new(0, 14),
    )];
    let scrutinee = Expression::Identifier(Identifier::new("bin", Span::new(0, 3)));
    let err = generator
        .generate_match(&scrutinee, &arms)
        .expect_err("forward size reference must fail codegen");
    assert!(
        err.to_string().contains('n'),
        "Error should name the unbound variable, got: {err}"
    );
}

#[test]
fn test_nested_split_requiring_binary_is_clean_error() {
    // Review finding 8: a split-needing binary nested in a tuple is a clean
    // error directing the user to match in two steps.
    let mut generator = CoreErlangGenerator::new("test");
    generator.bind_var("pair", "Pair");
    let pattern = Pattern::Tuple {
        elements: vec![
            Pattern::Literal(Literal::Symbol("ok".into()), Span::new(1, 4)),
            Pattern::Binary {
                segments: vec![
                    BinarySegment {
                        value: Pattern::Variable(Identifier::new("n", Span::new(0, 1))),
                        size: Some(Box::new(Expression::Literal(
                            Literal::Integer(8),
                            Span::new(2, 3),
                        ))),
                        segment_type: Some(BinarySegmentType::Integer),
                        signedness: None,
                        endianness: None,
                        unit: None,
                        span: Span::new(0, 3),
                    },
                    BinarySegment {
                        value: Pattern::Variable(Identifier::new("p", Span::new(5, 6))),
                        size: Some(Box::new(Expression::Identifier(Identifier::new(
                            "n",
                            Span::new(7, 8),
                        )))),
                        segment_type: Some(BinarySegmentType::Binary),
                        signedness: None,
                        endianness: None,
                        unit: None,
                        span: Span::new(5, 8),
                    },
                ],
                span: Span::new(0, 8),
            },
        ],
        span: Span::new(0, 9),
    };
    let arms = vec![MatchArm::new(
        pattern,
        Expression::Literal(Literal::Integer(1), Span::new(0, 1)),
        Span::new(0, 9),
    )];
    let scrutinee = Expression::Identifier(Identifier::new("pair", Span::new(0, 4)));
    let err = generator
        .generate_match(&scrutinee, &arms)
        .expect_err("nested split-needing binary must fail codegen");
    assert!(
        err.to_string().contains("whole match-arm pattern"),
        "Error should direct two-step matching, got: {err}"
    );
}

#[test]
fn test_binary_pattern_unbound_size_is_clean_error() {
    // BT-4096: a size naming nothing bound (forward reference, field, or
    // typo) must be a clean compile error, not invalid Core Erlang.
    let mut generator = CoreErlangGenerator::new("test");
    let pattern = Pattern::Binary {
        segments: vec![BinarySegment {
            value: Pattern::Variable(Identifier::new("payload", Span::new(0, 7))),
            size: Some(Box::new(Expression::Identifier(Identifier::new(
                "n",
                Span::new(8, 9),
            )))),
            segment_type: Some(BinarySegmentType::Binary),
            signedness: None,
            endianness: None,
            unit: None,
            span: Span::new(0, 9),
        }],
        span: Span::new(0, 9),
    };
    let err = generator
        .generate_pattern(&pattern)
        .expect_err("unbound size variable must fail codegen");
    let message = err.to_string();
    assert_has("Error should name the unbound variable", &message, &["n"]);
}

#[test]
fn test_multiple_wildcards_in_tuple_pattern() {
    // BT-4098: {#a, _, x, _} — each _ is a fresh anonymous variable.
    let mut generator = CoreErlangGenerator::new("test");
    let pattern = Pattern::Tuple {
        elements: vec![
            Pattern::Literal(Literal::Symbol("a".into()), Span::new(1, 3)),
            Pattern::Wildcard(Span::new(5, 6)),
            Pattern::Variable(Identifier::new("x", Span::new(8, 9))),
            Pattern::Wildcard(Span::new(11, 12)),
        ],
        span: Span::new(0, 13),
    };
    let doc = generator.generate_pattern(&pattern).unwrap();
    let output = doc.to_pretty_string();
    assert_lacks("Wildcards must be freshened", &output, &[", _, "]);
    assert_has(
        "Expected freshened wildcard variables",
        &output,
        &["_Wildcard"],
    );
}

#[test]
fn test_multiple_wildcards_nested_pattern() {
    // BT-4098: {#ok, {#a, _, x, _}, r} — freshening applies at every depth.
    let mut generator = CoreErlangGenerator::new("test");
    let pattern = Pattern::Tuple {
        elements: vec![
            Pattern::Literal(Literal::Symbol("ok".into()), Span::new(1, 4)),
            Pattern::Tuple {
                elements: vec![
                    Pattern::Literal(Literal::Symbol("a".into()), Span::new(7, 9)),
                    Pattern::Wildcard(Span::new(11, 12)),
                    Pattern::Variable(Identifier::new("x", Span::new(14, 15))),
                    Pattern::Wildcard(Span::new(17, 18)),
                ],
                span: Span::new(6, 19),
            },
            Pattern::Variable(Identifier::new("r", Span::new(21, 22))),
        ],
        span: Span::new(0, 23),
    };
    let doc = generator.generate_pattern(&pattern).unwrap();
    let output = doc.to_pretty_string();
    assert_lacks(
        "All wildcards must be freshened",
        &output,
        &[", _, ", "{_, ", ", _}"],
    );
    assert_eq!(
        output.matches("_Wildcard").count(),
        2,
        "Expected two distinct freshened wildcards, got: {output}"
    );
}

#[test]
fn test_nested_reservable_tuple_pattern_is_aliased_and_guarded() {
    // BT-5855: `{_, {_, _}}` nests a size-2 tuple, the size of a `String`
    // (`{beamtalk_string, Bytes}`), so it is aliased and its guard collected.
    // The unguarded `generate_pattern` refuses it rather than drop the guard.
    let pair = || Pattern::Tuple {
        elements: vec![
            Pattern::Wildcard(Span::new(0, 1)),
            Pattern::Wildcard(Span::new(3, 4)),
        ],
        span: Span::new(0, 5),
    };
    let pattern = Pattern::Tuple {
        elements: vec![Pattern::Wildcard(Span::new(0, 1)), pair()],
        span: Span::new(0, 9),
    };
    let mut generator = CoreErlangGenerator::new("test");
    let mut guards = Vec::new();
    let doc = generator
        .generate_pattern_guarded(&pattern, &mut guards)
        .unwrap();
    let output = doc.to_pretty_string();
    assert!(
        output.contains(" = {"),
        "nested tuple should be aliased, got: {output}"
    );
    assert_eq!(guards.len(), 1, "one nested tuple, one guard");
    let guard = guards[0].to_pretty_string();
    assert!(
        guard.contains("beamtalk_string"),
        "guard should reject the String tag, got: {guard}"
    );

    let err = CoreErlangGenerator::new("test")
        .generate_pattern(&pattern)
        .expect_err("the unguarded entry point must not drop the nested guard");
    assert!(err.to_string().contains("clause guard"), "got: {err}");
}
