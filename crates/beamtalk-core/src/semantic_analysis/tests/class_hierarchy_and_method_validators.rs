// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `ClassHierarchy` integration (user classes, sealed-class
//! diagnostics) and method-validator integration (`respondsTo:`,
//! `class name`, `instVarAt:`, cascades).

use super::*;

// --- ClassHierarchy integration tests ---

#[test]
fn test_analyse_populates_class_hierarchy() {
    let module = Module::new(vec![], Span::default());
    let result = analyse(&module);

    // Hierarchy should be populated with built-in classes
    assert!(result.class_hierarchy.has_class("ProtoObject"));
    assert!(result.class_hierarchy.has_class("Object"));
    assert!(result.class_hierarchy.has_class("Actor"));
    assert!(result.class_hierarchy.has_class("Integer"));
}

#[test]
fn test_analyse_hierarchy_includes_user_classes() {
    use crate::ast::{ClassDefinition, ClassKind, MethodDefinition, StateDeclaration};

    let class = ClassDefinition {
        state: vec![StateDeclaration::test("count")],
        methods: vec![MethodDefinition::test("increment")],
        ..ClassDefinition::test("Counter", Some("Actor"), ClassKind::Actor)
    };

    let module = module_with_classes(vec![class]);
    let result = analyse(&module);

    assert!(result.class_hierarchy.has_class("Counter"));
    assert!(
        result
            .class_hierarchy
            .resolves_selector("Counter", "increment")
    );
    // spawn is class-side on Actor — verify via all_class_methods
    assert!(
        result
            .class_hierarchy
            .all_class_methods("Counter")
            .iter()
            .any(|m| m.selector.as_str() == "spawn"),
        "Counter should inherit class-side spawn from Actor"
    );
}

#[test]
fn test_analyse_reports_sealed_class_diagnostic() {
    use crate::ast::{ClassDefinition, ClassKind};

    let class = ClassDefinition::test("MyInt", Some("Integer"), ClassKind::Object);

    let module = module_with_classes(vec![class]);
    let result = analyse(&module);

    // Should have sealed class diagnostic
    assert!(
        result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("sealed") && d.message.contains("Integer")),
        "Expected sealed class diagnostic, got: {:?}",
        result.diagnostics
    );
}

// --- Method Validator Integration Tests ---

#[test]
fn test_responds_to_with_symbol_no_diagnostic() {
    // counter respondsTo: #increment — should be fine
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new(
            "counter",
            test_span(),
        ))),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "respondsTo:",
            test_span(),
        )]),
        arguments: vec![Expression::Literal(
            Literal::Symbol("increment".into()),
            test_span(),
        )],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let known_vars = ["counter"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    // No symbol-related diagnostics
    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("expects a symbol literal")),
        "Should not report error for symbol literal, got: {:?}",
        result.diagnostics
    );
}

#[test]
fn test_responds_to_with_identifier_no_error() {
    // counter respondsTo: sel — identifier arg is allowed
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new(
            "counter",
            test_span(),
        ))),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "respondsTo:",
            test_span(),
        )]),
        arguments: vec![Expression::Identifier(Identifier::new(
            "sel",
            Span::new(20, 23),
        ))],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let known_vars = ["counter", "sel"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    let symbol_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects a symbol literal"))
        .collect();

    assert_eq!(
        symbol_errors.len(),
        0,
        "identifier arg to respondsTo: should not produce symbol literal error, got: {:?}",
        result.diagnostics
    );
}

#[test]
fn test_class_named_with_identifier_no_error() {
    // BT-3622: Beamtalk classNamed: aVariable — identifier arg is allowed
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Beamtalk", test_span()),
            span: test_span(),
            package: None,
        }),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "classNamed:",
            test_span(),
        )]),
        arguments: vec![Expression::Identifier(Identifier::new(
            "aVariable",
            Span::new(22, 31),
        ))],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let known_vars = ["aVariable"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    let symbol_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects a symbol literal"))
        .collect();

    assert_eq!(
        symbol_errors.len(),
        0,
        "identifier arg to classNamed: should not produce symbol literal error, got: {:?}",
        result.diagnostics
    );
}

#[test]
fn test_class_named_with_class_reference_emits_error() {
    // Beamtalk classNamed: Counter — should error
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Beamtalk", test_span()),
            span: test_span(),
            package: None,
        }),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "classNamed:",
            test_span(),
        )]),
        arguments: vec![Expression::ClassReference {
            name: Identifier::new("Counter", Span::new(22, 29)),
            span: Span::new(22, 29),
            package: None,
        }],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let result = analyse(&module);

    let symbol_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects a symbol literal"))
        .collect();

    assert_eq!(
        symbol_errors.len(),
        1,
        "Expected 1 symbol literal error, got: {:?}",
        result.diagnostics
    );
    let hint = symbol_errors[0].hint.as_ref().unwrap();
    assert!(hint.contains("#Counter"));
    assert!(
        symbol_errors[0]
            .message
            .contains("looks up a class by name")
    );
}

#[test]
fn test_inst_var_at_with_integer_emits_error() {
    // obj fieldAt: 42 — should error
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new("obj", test_span()))),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "fieldAt:",
            test_span(),
        )]),
        arguments: vec![Expression::Literal(Literal::Integer(42), Span::new(15, 17))],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let known_vars = ["obj"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    let symbol_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects a symbol literal"))
        .collect();

    assert_eq!(
        symbol_errors.len(),
        1,
        "Expected 1 symbol literal error, got: {:?}",
        result.diagnostics
    );
    assert!(
        symbol_errors[0]
            .message
            .contains("accesses a field by name")
    );
}

#[test]
fn test_non_reflection_method_no_validation() {
    // obj someMethod: increment — should NOT trigger validator
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new("obj", test_span()))),
        selector: MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "someMethod:",
            test_span(),
        )]),
        arguments: vec![Expression::Identifier(Identifier::new(
            "increment",
            test_span(),
        ))],
        is_cast: false,
        span: test_span(),
    };

    let module = Module::new(vec![bare(expr)], test_span());
    let known_vars = ["obj"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("expects a symbol literal")),
        "Non-reflection methods should not trigger symbol validation, got: {:?}",
        result.diagnostics
    );
}

#[test]
fn test_cascade_responds_to_with_identifier_no_error() {
    // counter respondsTo: sel; size — identifier arg is allowed in cascade
    let cascade = Expression::Cascade {
        receiver: Box::new(Expression::Identifier(Identifier::new(
            "counter",
            test_span(),
        ))),
        messages: vec![
            crate::ast::CascadeMessage::new(
                MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
                    "respondsTo:",
                    test_span(),
                )]),
                vec![Expression::Identifier(Identifier::new(
                    "sel",
                    Span::new(20, 23),
                ))],
                test_span(),
            ),
            crate::ast::CascadeMessage::new(
                MessageSelector::Unary("size".into()),
                vec![],
                test_span(),
            ),
        ],
        span: test_span(),
    };

    let module = Module::new(vec![bare(cascade)], test_span());
    let known_vars = ["counter", "sel"];
    let result = analyse_full(
        &module,
        AnalysisContext::default().with_known_vars(&known_vars),
    );

    let symbol_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects a symbol literal"))
        .collect();

    assert_eq!(
        symbol_errors.len(),
        0,
        "identifier arg to respondsTo: in cascade should not produce symbol literal error, got: {:?}",
        result.diagnostics
    );
}

#[test]
fn test_abstract_class_instantiation_error() {
    use crate::ast::{ClassDefinition, ClassKind, MethodDefinition};

    // abstract class cannot be instantiated
    let class = ClassDefinition {
        is_abstract: true,
        methods: vec![MethodDefinition {
            body: vec![bare(Expression::Literal(Literal::Integer(42), test_span()))],
            ..MethodDefinition::test("area")
        }],
        ..ClassDefinition::test("Shape", Some("Actor"), ClassKind::Actor)
    };

    // Top-level expression: Shape spawn
    let spawn_expr = Expression::MessageSend {
        receiver: Box::new(Expression::ClassReference {
            name: Identifier::new("Shape", test_span()),
            span: test_span(),
            package: None,
        }),
        selector: MessageSelector::Unary("spawn".into()),
        arguments: vec![],
        is_cast: false,
        span: test_span(),
    };

    let module = Module {
        classes: vec![class],
        expressions: vec![bare(spawn_expr)],
        ..empty_module()
    };

    let result = analyse(&module);

    let abstract_errors: Vec<_> = result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("Cannot instantiate abstract class"))
        .collect();

    assert_eq!(
        abstract_errors.len(),
        1,
        "Should detect abstract class instantiation, got: {:?}",
        result.diagnostics
    );
    assert!(abstract_errors[0].message.contains("Shape"));
}

/// The receiver-arity errors in `src`, which defines one method.
fn while_receiver_arity_errors(body: &str) -> usize {
    let src = format!("Object subclass: W\n  run =>\n    x := 0.\n    {body}.\n    x\n");
    let result = analyse(&crate::test_helpers::test_support::parse_bt(&src));
    result
        .diagnostics
        .iter()
        .filter(|d| d.message.contains("expects its receiver to be a block"))
        .count()
}

#[test]
fn test_while_condition_arity_in_cascade_reported_once() {
    // BT-4617: the parser folds a cascade's first send into its receiver, so
    // the block every message is sent to is that send's receiver. A bad
    // condition is reported once, whichever message is the loop.
    assert_eq!(
        while_receiver_arity_errors(
            "[:y | x < 3] whileTrue: [x := x + 1]; whileFalse: [x := x - 1]"
        ),
        1
    );
    // The block reaches `whileTrue:` only through the cascade.
    assert_eq!(
        while_receiver_arity_errors("[:y | x < 3] value: 1; whileTrue: [x := x + 1]"),
        1
    );
    assert_eq!(
        while_receiver_arity_errors(
            "[:y | x < 3] value: 1; whileTrue: [x := x + 1]; whileFalse: [x := x - 1]"
        ),
        1
    );
}

#[test]
fn test_cascade_receiver_checks_see_the_cascade_target() {
    // The parser folds a cascade's first send into its receiver; the
    // receiver-based checks look at that send's receiver, the object each
    // cascaded message is sent to.
    let count = |body: &str, needle: &str| {
        let src = format!("Object subclass: W\n  run =>\n    {body}\n");
        analyse(&crate::test_helpers::test_support::parse_bt(&src))
            .diagnostics
            .iter()
            .filter(|d| d.message.contains(needle))
            .count()
    };
    assert_eq!(
        count(
            "Integer printString; new",
            "Cannot instantiate primitive class"
        ),
        1
    );
    assert_eq!(
        count(
            "42 printString; fieldAt: #x put: 1",
            "Cannot mutate immutable value"
        ),
        1
    );
    // The `at:` argument check (the type checker's, since BT-6328) uses the cascade target's type, not the
    // first send's result: `at:` on the String is checked, and `at:` on the
    // Dictionary is not, even though its first `at:` answers a String.
    assert_eq!(count("\"abc\" size; at: #k", "Argument 1 of 'at:'"), 1);
    assert_eq!(
        count("#{#a => \"x\"} at: #a; at: #b", "Argument 1 of 'at:'"),
        0
    );
}

#[test]
fn test_method_validators_run_on_class_side_methods() {
    // BT-4645: the analyser walks class-side methods too, so a class method
    // gets the same method-validator diagnostics as an instance method.
    let diags = |side: &str, body: &str, needle: &str| {
        let src = format!("Object subclass: W\n  {side}run =>\n    {body}\n");
        analyse(&crate::test_helpers::test_support::parse_bt(&src))
            .diagnostics
            .iter()
            .filter(|d| d.message.contains(needle))
            .map(|d| d.span)
            .collect::<Vec<_>>()
    };
    let cases = [
        ("#(1, 2) collect: [:a :b | a]", "expects a block with 1"),
        (
            "[:y | true] whileTrue: [nil]",
            "expects its receiver to be a block",
        ),
        // The type checker's `at:` argument check (BT-6328), run on class-side methods.
        ("\"abc\" at: #k", "Argument 1 of 'at:'"),
        ("Integer new", "Cannot instantiate primitive class"),
    ];
    for (body, needle) in cases {
        let instance = diags("", body, needle);
        assert_eq!(instance.len(), 1, "instance side: {body}");
        // `class ` shifts every span by its own length.
        let class_side = diags("class ", body, needle);
        assert_eq!(class_side.len(), 1, "class side: {body}");
        assert_eq!(
            class_side[0].start(),
            instance[0].start() + 6,
            "class side span: {body}"
        );
    }
}

#[test]
fn test_extension_methods_get_resolution_and_validators() {
    // BT-4658: standalone `Foo >> sel =>` / `Foo class >> sel =>` bodies are
    // analysed like in-class methods. BT-4721: a same-file extension is folded
    // into its class, so it also sees the class's fields exactly like a body
    // method does (the analysis here folds on its own clone).
    let src = "Object subclass: W\n  state: x :: Integer = 0\n  run => 1\n\n\
               W >> foo => zzz + 1\n\
               W class >> baz => qqq\n\
               W >> fld => x\n\
               W >> bar => #(1, 2) collect: [:a :b | a]\n\
               W >> ok: p => super printString\n";
    let result = analyse(&crate::test_helpers::test_support::parse_bt(src));
    let count = |needle: &str| {
        result
            .diagnostics
            .iter()
            .filter(|d| d.message.contains(needle))
            .count()
    };
    assert_eq!(count("Undefined variable: zzz"), 1);
    assert_eq!(count("Undefined variable: qqq"), 1);
    assert_eq!(
        count("Undefined variable: x"),
        0,
        "a folded same-file extension sees the class's fields like a body method"
    );
    assert_eq!(count("expects a block with 1"), 1);
    assert_eq!(count("super can only be used"), 0);
    assert_eq!(
        count("Unused parameter `p`"),
        1,
        "unused-param lint now covers extensions"
    );
}

#[test]
fn test_well_formed_extension_method_has_no_undefined_variable() {
    // BT-4658: guard the new path against false positives.
    let src = "Object subclass: W\n  state: x :: Integer = 0\n  run => 1\n\n\
               W >> good => self.x + 1\n\
               W class >> make => self new\n";
    let result = analyse(&crate::test_helpers::test_support::parse_bt(src));
    assert!(
        !result
            .diagnostics
            .iter()
            .any(|d| d.message.contains("Undefined variable")),
        "{:?}",
        result.diagnostics
    );
}

#[test]
fn test_method_bodies_do_not_see_top_level_bindings() {
    // BT-4665: instance, class-side and extension method bodies see only
    // `self`, parameters, locals and `true`/`false`/`nil` — never top-level
    // bindings, whether assigned before or after the definitions.
    let src = "x := 3.\n\
               Object subclass: W\n  inst => x\n  class cls => x\n\n\
               W >> ext => x\n\
               W class >> extCls => x\n\
               y := 4.\n\
               W >> later => y\n\
               W >> builtins: p =>\n  l := p\n  l == nil\n  self == true\n  false == nil\n";
    let result = analyse(&crate::test_helpers::test_support::parse_bt(src));
    let count = |needle: &str| {
        result
            .diagnostics
            .iter()
            .filter(|d| d.message.contains(needle))
            .count()
    };
    assert_eq!(
        count("Undefined variable: x"),
        4,
        "{:?}",
        result.diagnostics
    );
    assert_eq!(
        count("Undefined variable: y"),
        1,
        "{:?}",
        result.diagnostics
    );
    // Top-level code still sees its own bindings.
    let top = analyse(&crate::test_helpers::test_support::parse_bt(
        "x := 3.\nx + 1\n",
    ));
    assert!(
        !top.diagnostics
            .iter()
            .any(|d| d.message.contains("Undefined variable")),
        "{:?}",
        top.diagnostics
    );
}

#[test]
fn test_literal_argument_mismatch_is_reported_once_by_the_type_checker() {
    // BT-6328: the literal-argument validators are gone, so one mistake gives
    // one diagnostic, from the type checker, at its severity (a warning).
    for body in [
        "\"abc\" startsWith: 42",
        "\"abc\" repeat: \"z\"",
        "#(1, 2, 3) take: \"x\"",
        "#(1, 2, 3) at: \"k\"",
    ] {
        let src = format!("Object subclass: Lit\n  run => {body}\n");
        let analysed = analyse(&crate::test_helpers::test_support::parse_bt(&src));
        let diags = &analysed.diagnostics;
        assert_eq!(diags.len(), 1, "{body}: {diags:#?}");
        assert!(
            diags[0].message.starts_with("Argument 1 of"),
            "{body}: {}",
            diags[0].message
        );
        assert_eq!(
            diags[0].severity,
            crate::source_analysis::Severity::Warning,
            "{body}"
        );
    }
}
