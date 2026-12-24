// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tests for standalone method definitions, cast (!) terminators, period separator
//! warnings, and comment attachment.
use super::*;

// ========================================================================
// Standalone Method Definition Tests
// ========================================================================

#[test]
fn standalone_method_definition_unary() {
    let module = parse_ok("Counter >> increment => self.value := self.value + 1");
    assert!(module.classes.is_empty());
    assert!(module.expressions.is_empty());
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Counter");
    assert!(!method_def.is_class_method);
    assert_eq!(method_def.method.selector.name().as_str(), "increment");
}

#[test]
fn standalone_method_definition_keyword() {
    let module = parse_ok("Counter >> setValue: v => self.value := v");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Counter");
    assert_eq!(method_def.method.selector.name().as_str(), "setValue:");
    assert_eq!(method_def.method.parameters.len(), 1);
}

#[test]
fn standalone_method_definition_binary() {
    let module = parse_ok("Point >> + other => self x + (other x)");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Point");
    assert_eq!(method_def.method.selector.name().as_str(), "+");
}

#[test]
fn standalone_method_definition_class_side() {
    let module = parse_ok("Counter class >> withInitial: n => self spawnWith: #{#value => n}");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Counter");
    assert!(method_def.is_class_method);
    assert_eq!(method_def.method.selector.name().as_str(), "withInitial:");
}

#[test]
fn standalone_method_definition_with_class_def() {
    let source = "Actor subclass: Counter\n  state: value = 0\n\nCounter >> increment => self.value := self.value + 1";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    assert_eq!(module.method_definitions.len(), 1);
    assert_eq!(module.classes[0].name.name.as_str(), "Counter");
    assert_eq!(
        module.method_definitions[0].class_name.name.as_str(),
        "Counter"
    );
}

#[test]
fn multiple_standalone_method_definitions() {
    let source =
        "Counter >> increment => self.value := self.value + 1\nCounter >> getValue => ^self.value";
    let module = parse_ok(source);
    assert_eq!(module.method_definitions.len(), 2);
    assert_eq!(
        module.method_definitions[0].method.selector.name().as_str(),
        "increment"
    );
    assert_eq!(
        module.method_definitions[1].method.selector.name().as_str(),
        "getValue"
    );
}

#[test]
fn standalone_method_definition_keyword_typed_param() {
    // Regression: is_keyword_method_selector_at must handle typed params
    // just like is_keyword_method_at; without the shared helper this was missed.
    let module = parse_ok("Counter >> setValue: v :: Integer => self.value := v");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Counter");
    assert_eq!(method_def.method.selector.name().as_str(), "setValue:");
    assert_eq!(method_def.method.parameters.len(), 1);
}

#[test]
fn standalone_method_definition_keyword_union_typed_param_lookahead() {
    // The lookahead (is_keyword_method_params_at) must not return false for
    // `deposit: amount: Integer | Nil =>` — it should recognise this as a method
    // definition even though the parser does not yet fully parse union-typed params.
    // This test verifies the lookahead produces a method_definition node (with
    // possible parse errors) rather than silently treating it as an expression.
    let source = "Counter >> deposit: amount: Integer | Nil => self.value := 0";
    let tokens = crate::source_analysis::lex_with_eof(source);
    let (module, _diagnostics) = crate::source_analysis::parser::parse(tokens);
    // The lookahead must identify this as a standalone method, not an expression
    assert_eq!(module.method_definitions.len(), 1);
    assert_eq!(
        module.method_definitions[0].class_name.name.as_str(),
        "Counter"
    );
}

// --- Extension type annotation syntax (:: -> ReturnType) ---

#[test]
fn standalone_method_unary_return_type_arrow() {
    // Standard syntax: `Integer >> factorial -> Integer =>` already works
    let module = parse_ok("Integer >> factorial -> Integer => 1");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Integer");
    assert_eq!(method_def.method.selector.name().as_str(), "factorial");
    assert!(
        method_def.method.return_type.is_some(),
        "should have return type"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Simple(ident) => assert_eq!(ident.name.as_str(), "Integer"),
        other => panic!("expected Simple type annotation, got: {other:?}"),
    }
}

#[test]
fn standalone_method_unary_return_type_double_colon_arrow() {
    // Extension-style: `Integer >> factorial :: -> Integer =>`
    let module = parse_ok("Integer >> factorial :: -> Integer => 1");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "Integer");
    assert_eq!(method_def.method.selector.name().as_str(), "factorial");
    assert!(
        method_def.method.return_type.is_some(),
        "should have return type with :: -> syntax"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Simple(ident) => assert_eq!(ident.name.as_str(), "Integer"),
        other => panic!("expected Simple type annotation, got: {other:?}"),
    }
}

#[test]
fn standalone_method_keyword_return_type_double_colon_arrow() {
    // `String >> split: sep :: String :: -> Array =>`
    // The first `:: String` is the param type, the second `:: -> Array` is the return type.
    let module = parse_ok("String >> split: sep :: String :: -> Array => self");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.method.selector.name().as_str(), "split:");
    assert_eq!(method_def.method.parameters.len(), 1);
    assert!(method_def.method.parameters[0].type_annotation.is_some());
    assert!(
        method_def.method.return_type.is_some(),
        "should have return type with :: -> syntax on keyword method"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Simple(ident) => assert_eq!(ident.name.as_str(), "Array"),
        other => panic!("expected Simple type annotation, got: {other:?}"),
    }
}

#[test]
fn standalone_method_binary_return_type_double_colon_arrow() {
    // `Point >> + other :: Point :: -> Point =>`
    let module = parse_ok("Point >> + other :: Point :: -> Point => self");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.method.selector.name().as_str(), "+");
    assert_eq!(method_def.method.parameters.len(), 1);
    assert!(method_def.method.parameters[0].type_annotation.is_some());
    assert!(
        method_def.method.return_type.is_some(),
        "should have return type with :: -> syntax on binary method"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Simple(ident) => assert_eq!(ident.name.as_str(), "Point"),
        other => panic!("expected Simple type annotation, got: {other:?}"),
    }
}

#[test]
fn standalone_method_class_side_return_type_double_colon_arrow() {
    // `String class >> fromJson :: -> String =>`
    let module = parse_ok("String class >> fromJson :: -> String => self");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(method_def.class_name.name.as_str(), "String");
    assert!(method_def.is_class_method);
    assert_eq!(method_def.method.selector.name().as_str(), "fromJson");
    assert!(
        method_def.method.return_type.is_some(),
        "class-side extension should have return type with :: -> syntax"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Simple(ident) => assert_eq!(ident.name.as_str(), "String"),
        other => panic!("expected Simple type annotation, got: {other:?}"),
    }
}

#[test]
fn standalone_method_return_type_union_double_colon_arrow() {
    // `Array >> first :: -> Integer | Nil =>`
    let module = parse_ok("Array >> first :: -> Integer | Nil => self");
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert!(
        method_def.method.return_type.is_some(),
        "should have union return type with :: -> syntax"
    );
    match method_def.method.return_type.as_ref().unwrap() {
        crate::ast::TypeAnnotation::Union { types, .. } => {
            assert_eq!(types.len(), 2);
        }
        other => panic!("expected Union type annotation, got: {other:?}"),
    }
}

#[test]
fn deeply_nested_parens_does_not_stack_overflow() {
    // 300 levels of nesting exceeds MAX_NESTING_DEPTH (64)
    let source = "(".repeat(300) + "1" + &")".repeat(300);
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn deeply_chained_assignments_does_not_stack_overflow() {
    // 300 chained assignments: a := a := a := ... := 1
    let source = "a := ".repeat(300) + "1";
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn deeply_nested_blocks_does_not_stack_overflow() {
    // 300 nested blocks: [[[...1...]]]
    let source = "[".repeat(300) + "1" + &"]".repeat(300);
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn deeply_nested_match_patterns_does_not_stack_overflow() {
    // Nested tuple patterns in match: x match: [{{{...}}} => 1]
    let source = "x match: [".to_string() + &"{".repeat(300) + "a" + &"}".repeat(300) + " => 1]";
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn deeply_nested_string_interpolation_does_not_stack_overflow() {
    // Each nesting level needs a real string-in-interpolation: "x {"y {"z {1} z"} y"} x"
    // The lexer only produces StringStart inside {..."..."...} sequences.
    // Build: "{"{"{ ... 1 ... "}"}"}"
    let mut source = String::new();
    for _ in 0..300 {
        source.push_str("\"a{");
    }
    source.push('1');
    for _ in 0..300 {
        source.push_str("}a\"");
    }
    // This input may or may not trigger the nesting guard depending on
    // lexer behavior, but it must never stack overflow.
    let tokens = crate::source_analysis::lex_with_eof(&source);
    let (_module, _diagnostics) = crate::source_analysis::parse(tokens);
    // Success = no panic/stack overflow
}

#[test]
fn unclosed_deeply_nested_blocks_does_not_oom() {
    // Fuzz regression: 158 unclosed '[' caused OOM because the
    // nesting guard returned Error without consuming tokens and the
    // parse_block body loop spun infinitely.
    let source = "[".repeat(158);
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn hash_newline_brace_does_not_stack_overflow() {
    // Fuzz regression: "#\n{" caused infinite mutual recursion
    // between parse_primary (Hash+LeftBrace lookahead) and
    // parse_map_literal (expected MapOpen, got Hash).
    let diagnostics = parse_err("#\n{");
    assert!(
        diagnostics
            .iter()
            .any(|d| d.message.contains("Unexpected '#'")),
        "Expected unexpected '#' error, got: {diagnostics:?}"
    );
}

#[test]
fn unclosed_nested_blocks_in_method_body_does_not_oom() {
    // Fuzz regression: deeply nested unclosed '[' inside a method
    // body could spin the parse_method_body loop infinitely because
    // synchronize() can return without advancing when in_method_body.
    let source = format!("Object subclass: Foo\n  bar => {}", "[".repeat(100));
    let diagnostics = parse_err(&source);
    assert!(
        diagnostics.iter().any(|d| d.message.contains("nesting")),
        "Expected nesting depth error, got: {diagnostics:?}"
    );
}

#[test]
fn parse_typed_class() {
    let module = parse_ok(
        "typed Actor subclass: StrictCounter
  state: value :: Integer = 0

  increment -> Integer => self.value := self.value + 1",
    );

    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];

    assert!(!class.is_abstract);
    assert!(!class.is_sealed);
    assert!(class.is_typed);
    assert_eq!(class.name.name, "StrictCounter");
    assert_eq!(class.state.len(), 1);
    assert_eq!(class.methods.len(), 1);
}

#[test]
fn parse_typed_sealed_class() {
    let module = parse_ok(
        "typed sealed Actor subclass: ImmutablePoint
  state: x :: Integer = 0
  state: y :: Integer = 0",
    );

    let class = &module.classes[0];
    assert!(class.is_typed);
    assert!(class.is_sealed);
    assert_eq!(class.name.name, "ImmutablePoint");
}

#[test]
fn parse_abstract_typed_class() {
    let module = parse_ok(
        "abstract typed Actor subclass: Shape
  area -> Float => ^0.0",
    );

    let class = &module.classes[0];
    assert!(class.is_abstract);
    assert!(class.is_typed);
    assert_eq!(class.name.name, "Shape");
}

#[test]
fn parse_non_typed_class_defaults_false() {
    let module = parse_ok(
        "Actor subclass: Counter
  state: value = 0",
    );

    let class = &module.classes[0];
    assert!(!class.is_typed);
}

// ========================================================================
// Cast (!) statement terminator tests
// ========================================================================

#[test]
fn parse_bang_marks_message_send_as_cast() {
    // `foo bar!` should parse as a MessageSend with is_cast = true
    let module = parse_ok("foo bar!");
    assert_eq!(module.expressions.len(), 1);
    match &module.expressions[0].expression {
        Expression::MessageSend {
            is_cast,
            selector: MessageSelector::Unary(name),
            ..
        } => {
            assert_eq!(name.as_str(), "bar");
            assert!(
                is_cast,
                "Expected is_cast = true for bang-terminated message"
            );
        }
        other => panic!("Expected MessageSend, got: {other:?}"),
    }
}

#[test]
fn parse_period_keeps_message_send_as_call() {
    // `foo bar.` should parse as a MessageSend with is_cast = false
    let module = parse_ok("foo bar.");
    assert_eq!(module.expressions.len(), 1);
    match &module.expressions[0].expression {
        Expression::MessageSend { is_cast, .. } => {
            assert!(
                !is_cast,
                "Expected is_cast = false for period-terminated message"
            );
        }
        other => panic!("Expected MessageSend, got: {other:?}"),
    }
}

#[test]
fn parse_bang_keyword_message_is_cast() {
    // `obj doSomething: 42!` should mark the keyword send as cast
    let module = parse_ok("obj doSomething: 42!");
    assert_eq!(module.expressions.len(), 1);
    match &module.expressions[0].expression {
        Expression::MessageSend {
            is_cast,
            selector: MessageSelector::Keyword(_),
            ..
        } => {
            assert!(is_cast, "Expected keyword message with ! to be a cast");
        }
        other => panic!("Expected keyword MessageSend, got: {other:?}"),
    }
}

#[test]
fn parse_bang_in_expression_context_is_error() {
    // `x := foo bar!` — cast has no return value, can't be used in an expression
    let diagnostics = parse_err("x := foo bar!");
    assert!(
        !diagnostics.is_empty(),
        "Expected error for cast in expression context"
    );
    assert!(
        diagnostics[0]
            .message
            .contains("Cast (!) has no return value"),
        "Expected cast-in-expression error, got: {}",
        diagnostics[0].message
    );
}

#[test]
fn parse_multiple_statements_with_bang() {
    // `foo bar! baz qux.` — two statements: first cast, second call
    let module = parse_ok("foo bar!\nbaz qux.");
    assert_eq!(module.expressions.len(), 2);
    match &module.expressions[0].expression {
        Expression::MessageSend { is_cast, .. } => assert!(is_cast),
        other => panic!("Expected cast MessageSend, got: {other:?}"),
    }
    match &module.expressions[1].expression {
        Expression::MessageSend { is_cast, .. } => assert!(!is_cast),
        other => panic!("Expected call MessageSend, got: {other:?}"),
    }
}

#[test]
fn parse_bang_binary_message_is_cast() {
    // `3 + 4!` — binary message send with cast
    let module = parse_ok("3 + 4!");
    assert_eq!(module.expressions.len(), 1);
    match &module.expressions[0].expression {
        Expression::MessageSend {
            is_cast,
            selector: MessageSelector::Binary(op),
            ..
        } => {
            assert_eq!(op.as_str(), "+");
            assert!(is_cast, "Expected binary message with ! to be a cast");
        }
        other => panic!("Expected binary MessageSend, got: {other:?}"),
    }
}

#[test]
fn parse_bang_in_block_body() {
    // `[foo bar!]` — cast inside a block body
    let module = parse_ok("[foo bar!]");
    assert_eq!(module.expressions.len(), 1);
    if let Expression::Block(block) = &module.expressions[0].expression {
        assert_eq!(block.body.len(), 1);
        match &block.body[0].expression {
            Expression::MessageSend { is_cast, .. } => {
                assert!(is_cast, "Expected cast inside block body");
            }
            other => panic!("Expected MessageSend in block, got: {other:?}"),
        }
    } else {
        panic!("Expected Block expression");
    }
}

#[test]
fn parse_return_with_bang_is_error() {
    // `^foo bar!` — can't return a cast (no return value)
    let diagnostics = parse_err("^foo bar!");
    assert!(!diagnostics.is_empty(), "Expected error for return of cast");
    assert!(
        diagnostics[0]
            .message
            .contains("Cast (!) has no return value"),
        "Expected cast error for return, got: {}",
        diagnostics[0].message
    );
}

#[test]
fn parse_cascade_with_bang_is_error() {
    // `obj msg1; msg2!` — cascade is not a MessageSend, so ! produces error
    // (Cascade + cast semantics are deferred to a future issue)
    let diagnostics = parse_err("obj msg1; msg2!");
    assert!(
        !diagnostics.is_empty(),
        "Expected error for cascade with bang"
    );
}

// BT-6186: a cast is a statement, not an expression. Each position that would
// use a cast's value is the one "cast in expression" error; each position that
// is a statement parses clean.

const CAST_IN_EXPRESSION: &str = "Cast (!) has no return value and cannot be used in an expression. Use . for a synchronous call.";

fn assert_cast_in_expression(source: &str) {
    let diagnostics = parse_err(source);
    assert!(
        diagnostics.iter().any(|d| d.message == CAST_IN_EXPRESSION),
        "`{source}` should be a cast-in-expression error, got: {:?}",
        diagnostics.iter().map(|d| &d.message).collect::<Vec<_>>()
    );
}

#[test]
fn cast_as_assignment_rhs_is_error() {
    assert_cast_in_expression("x := foo bar!");
}

#[test]
fn cast_as_keyword_argument_is_error() {
    // `!` ends the statement, so this casts the whole `a foo: (...)` send,
    // and the parenthesised cast inside it is a cast in an expression.
    assert_cast_in_expression("a foo: (b bar!)");
}

#[test]
fn cast_in_parentheses_is_error() {
    assert_cast_in_expression("(foo bar!)");
}

#[test]
fn cast_in_cascade_is_error() {
    assert_cast_in_expression("obj msg1; msg2!");
}

#[test]
fn cast_as_return_value_is_error() {
    assert_cast_in_expression("^foo bar!");
}

#[test]
fn cast_in_method_body_assignment_is_error() {
    assert_cast_in_expression("Object subclass: Foo\n  bar => x := self baz!. x");
}

#[test]
fn cast_as_plain_statement_is_clean() {
    for source in [
        "foo bar!",
        "foo bar: 1!",
        "foo bar!\nbaz qux.",
        "[foo bar!]",
        "[:x | x bar!]",
        "Object subclass: Foo\n  bar => self baz!",
        "Object subclass: Foo\n  bar =>\n    self baz!\n    7",
    ] {
        let module = parse_ok(source);
        assert!(!module.expressions.is_empty() || !module.classes.is_empty());
    }
}

// =========================================================================
// Unnecessary period separator warnings
// =========================================================================

/// Helper to extract only lint diagnostics from a parse.
fn parse_lints(source: &str) -> Vec<Diagnostic> {
    let tokens = lex_with_eof(source);
    let (_module, diagnostics) = parse(tokens);
    diagnostics
        .into_iter()
        .filter(|d| d.severity == Severity::Lint)
        .collect()
}

#[test]
fn trailing_period_before_bracket_in_block_emits_lint() {
    // `[ foo bar. ]` — trailing period before `]` is redundant
    let lints = parse_lints("x := [ foo bar. ]");
    assert_eq!(lints.len(), 1, "expected one lint, got: {lints:?}");
    assert!(
        lints[0].message.contains("trailing"),
        "message: {}",
        lints[0].message
    );
    assert_eq!(lints[0].severity, Severity::Lint);
    assert!(lints[0].hint.is_some());
}

#[test]
fn period_before_newline_in_block_emits_lint() {
    // `[ foo bar.\n  baz ]` — period before newline is redundant
    let lints = parse_lints("x := [\n  foo bar.\n  baz\n]");
    assert_eq!(lints.len(), 1, "expected one lint, got: {lints:?}");
    assert!(
        lints[0].message.contains("newline"),
        "message: {}",
        lints[0].message
    );
    assert_eq!(lints[0].severity, Severity::Lint);
    assert!(lints[0].hint.is_some());
}

#[test]
fn period_between_statements_same_line_in_block_no_lint() {
    // `[ foo bar. baz quux ]` — period on same line is the separator, no lint
    let lints = parse_lints("x := [ foo bar. baz quux ]");
    assert!(lints.is_empty(), "expected no lints, got: {lints:?}");
}

#[test]
fn trailing_period_at_end_of_method_emits_lint() {
    // `increment => self.n := self.n + 1.` — trailing period after last statement
    let lints = parse_lints(
        "Object subclass: Counter\n  state: n = 0\n  increment => self.n := self.n + 1.\n",
    );
    assert_eq!(lints.len(), 1, "expected one lint, got: {lints:?}");
    assert!(
        lints[0].message.contains("end of method"),
        "message: {}",
        lints[0].message
    );
    assert_eq!(lints[0].severity, Severity::Lint);
}

#[test]
fn period_before_newline_in_method_body_emits_lint() {
    // Two statements in a method body with an explicit period before newline
    let lints = parse_lints("Object subclass: Foo\n  go =>\n    x := 1.\n    x + 2\n");
    assert_eq!(lints.len(), 1, "expected one lint, got: {lints:?}");
    assert!(
        lints[0].message.contains("newline"),
        "message: {}",
        lints[0].message
    );
}

#[test]
fn period_between_same_line_statements_in_method_no_lint() {
    // `go => foo bar. baz quux` — same-line separator, needed
    let lints = parse_lints("Object subclass: Foo\n  go => foo bar. baz quux\n");
    assert!(lints.is_empty(), "expected no lints, got: {lints:?}");
}

#[test]
fn module_level_period_does_not_lint() {
    // At module level, periods are optional statement terminators — no lint
    let lints = parse_lints("foo bar.\nbaz quux.");
    assert!(
        lints.is_empty(),
        "expected no lints at module level, got: {lints:?}"
    );
}

// ========================================================================
// Comment attachment tests
// ========================================================================

#[test]
fn class_line_comment_attached_to_leading() {
    // A `//` comment immediately before a class definition should appear in
    // `ClassDefinition.comments.leading`.
    let module = parse_ok("// A useful class\nObject subclass: Foo\n");
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(
        class.comments.leading.len(),
        1,
        "expected one leading comment"
    );
    assert_eq!(class.comments.leading[0].kind, CommentKind::Line);
    assert!(
        class.comments.leading[0].content.contains("A useful class"),
        "content: {}",
        class.comments.leading[0].content
    );
}

#[test]
fn class_doc_comment_not_duplicated_in_attachment() {
    // A `///` doc comment must NOT appear in `comments.leading`; it goes to
    // `doc_comment` only.
    let module = parse_ok("/// Doc text\nObject subclass: Foo\n");
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert!(
        class.doc_comment.is_some(),
        "expected doc_comment to be populated"
    );
    assert!(
        class.comments.leading.is_empty(),
        "doc comment must not be duplicated into leading comments"
    );
}

#[test]
fn method_mixed_doc_and_line_comment_separated() {
    // `//` goes to `comments.leading`, `///` goes to `doc_comment`.
    // The `//` must appear BEFORE `///` so the doc comment collection is
    // not reset (a `//` after `///` would reset the doc-comment buffer).
    let source = "Object subclass: Foo\n  // Line comment\n  /// Doc comment\n  go => 42\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let method = &module.classes[0].methods[0];
    assert!(
        method.doc_comment.is_some(),
        "expected doc_comment on method"
    );
    assert_eq!(
        method.comments.leading.len(),
        1,
        "expected one leading comment on method"
    );
    assert_eq!(method.comments.leading[0].kind, CommentKind::Line);
}

#[test]
fn state_declaration_doc_comment_populated() {
    // A `///` doc comment before a state declaration is captured in `doc_comment`.
    let source = "Object subclass: Foo\n  /// The count\n  state: count = 0\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let state = &module.classes[0].state[0];
    assert!(
        state.doc_comment.is_some(),
        "expected doc_comment on state declaration"
    );
    assert!(
        state
            .doc_comment
            .as_deref()
            .unwrap_or("")
            .contains("The count"),
        "doc_comment: {:?}",
        state.doc_comment
    );
}

#[test]
fn state_declaration_line_comment_attached() {
    // A `//` comment before `state:` is attached to `comments.leading`.
    let source = "Object subclass: Foo\n  // The x field\n  state: x = 1\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let state = &module.classes[0].state[0];
    assert_eq!(
        state.comments.leading.len(),
        1,
        "expected one leading comment on state declaration"
    );
    assert!(
        state.comments.leading[0].content.contains("The x field"),
        "content: {}",
        state.comments.leading[0].content
    );
}

// ========================================================================
// ExpressionStatement comment attachment tests
// ========================================================================

#[test]
fn expression_statement_leading_comment_in_method_body() {
    // A `//` comment between two statements in a method body must appear as a
    // leading comment on the second ExpressionStatement.
    let source = "Object subclass: Foo\n  go =>\n    x := 1.\n    // Step two\n    y := 2\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let body = &module.classes[0].methods[0].body;
    assert_eq!(body.len(), 2, "expected 2 statements");
    // First statement has no leading comment
    assert!(
        body[0].comments.leading.is_empty(),
        "first statement should have no leading comment"
    );
    // Second statement has the `// Step two` comment as leading
    assert_eq!(
        body[1].comments.leading.len(),
        1,
        "expected one leading comment on second statement"
    );
    assert!(
        body[1].comments.leading[0].content.contains("Step two"),
        "content: {}",
        body[1].comments.leading[0].content
    );
}

#[test]
fn expression_statement_trailing_comment() {
    // A `// comment` on the same line as a statement must appear as `trailing`
    // on that ExpressionStatement.
    let source = "Object subclass: Foo\n  go => x := 1 // inline note\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let body = &module.classes[0].methods[0].body;
    assert_eq!(body.len(), 1, "expected 1 statement");
    assert!(
        body[0].comments.trailing.is_some(),
        "expected a trailing comment"
    );
    assert!(
        body[0]
            .comments
            .trailing
            .as_ref()
            .unwrap()
            .content
            .contains("inline note"),
        "trailing content: {:?}",
        body[0].comments.trailing
    );
}

#[test]
fn empty_module_file_leading_comments_populated() {
    // A `.bt` file containing only comments and no items must populate
    // `Module.file_leading_comments`.
    let source = "// First comment\n// Second comment\n";
    let (module, diagnostics) = parse(lex_with_eof(source));
    assert!(diagnostics.is_empty(), "expected no diagnostics");
    assert!(module.classes.is_empty());
    assert!(module.expressions.is_empty());
    assert_eq!(
        module.file_leading_comments.len(),
        2,
        "expected 2 file-level comments"
    );
    assert!(
        module.file_leading_comments[0].content.contains("First"),
        "content: {}",
        module.file_leading_comments[0].content
    );
    assert!(
        module.file_leading_comments[1].content.contains("Second"),
        "content: {}",
        module.file_leading_comments[1].content
    );
}

#[test]
fn non_empty_module_file_leading_comments_empty() {
    // In a non-empty module, file-level leading comments attach to the first
    // item — `file_leading_comments` must remain empty.
    let source = "// File comment\nx := 42\n";
    let (module, diagnostics) = parse(lex_with_eof(source));
    assert!(diagnostics.is_empty(), "expected no diagnostics");
    assert!(
        module.file_leading_comments.is_empty(),
        "file_leading_comments should be empty for non-empty module"
    );
    assert_eq!(module.expressions.len(), 1);
    // The comment attaches to the first expression's ExpressionStatement
    assert_eq!(
        module.expressions[0].comments.leading.len(),
        1,
        "expected leading comment on first expression"
    );
    assert!(
        module.expressions[0].comments.leading[0]
            .content
            .contains("File comment"),
        "content: {}",
        module.expressions[0].comments.leading[0].content
    );
}

#[test]
fn block_body_expression_statement_leading_comment() {
    // A `//` comment between statements in a block body attaches as leading
    // on the following ExpressionStatement in the block.
    let source = "Object subclass: Foo\n  go =>\n    [:each |\n      // Transform\n      each asUppercase]\n";
    let module = parse_ok(source);
    assert_eq!(module.classes.len(), 1);
    let body = &module.classes[0].methods[0].body;
    assert_eq!(body.len(), 1, "expected 1 statement in method body");
    // The statement is a block expression
    let Expression::Block(block) = &body[0].expression else {
        panic!("expected Block expression, got {:?}", body[0].expression);
    };
    assert_eq!(block.body.len(), 1, "expected 1 statement in block");
    assert_eq!(
        block.body[0].comments.leading.len(),
        1,
        "expected leading comment on block statement"
    );
    assert!(
        block.body[0].comments.leading[0]
            .content
            .contains("Transform"),
        "content: {}",
        block.body[0].comments.leading[0].content
    );
}

#[test]
fn standalone_method_leading_comment_attached() {
    // A `//` comment before a standalone method definition (`ClassName >> ...`)
    // must appear as a leading comment on the MethodDefinition.
    // Regression test: previously parse_standalone_method_definition() dropped
    // comments from the class-name token's leading trivia.
    let source = "// Note about Counter\nCounter >> increment => self.n := self.n + 1\n";
    let (module, diagnostics) = parse(lex_with_eof(source));
    assert!(
        diagnostics.is_empty(),
        "expected no diagnostics: {diagnostics:?}"
    );
    assert_eq!(module.method_definitions.len(), 1);
    let method = &module.method_definitions[0].method;
    assert_eq!(
        method.comments.leading.len(),
        1,
        "expected one leading comment on standalone method"
    );
    assert!(
        method.comments.leading[0]
            .content
            .contains("Note about Counter"),
        "content: {}",
        method.comments.leading[0].content
    );
    assert!(module.file_leading_comments.is_empty());
}

// ========================================================================
// Structured single-method compile: parse_method (bare body, NO `Class >>`)
//
// The live-image "compile one method" idiom (IDE save / compile:source: /
// REPL `>>`) must parse the method source DIRECTLY — no synthetic `Class >>`
// wrap, no header-sniffing. These tests pin that the bare-method parser keeps
// the source intact (comments and all) and round-trips idempotently, which is
// what makes a save not erode the stored source.
// ========================================================================

use crate::source_analysis::parse_method;

fn parse_method_ok(source: &str) -> crate::ast::MethodDefinition {
    let tokens = lex_with_eof(source);
    let (method, diagnostics) = parse_method(tokens);
    let errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert!(errors.is_empty(), "unexpected parse errors: {errors:?}");
    method.expect("expected a single method definition")
}

#[test]
fn parse_method_bare_unary() {
    let m = parse_method_ok("increment => self.value := self.value + 1");
    assert_eq!(m.selector.name().as_str(), "increment");
    assert!(m.parameters.is_empty());
}

#[test]
fn parse_method_bare_keyword() {
    let m = parse_method_ok("setValue: v => self.value := v");
    assert_eq!(m.selector.name().as_str(), "setValue:");
    assert_eq!(m.parameters.len(), 1);
}

#[test]
fn parse_method_bare_keyword_with_types() {
    let m = parse_method_ok("createExecution: execution :: Object -> Object =>\n  execution");
    assert_eq!(m.selector.name().as_str(), "createExecution:");
    assert_eq!(m.parameters.len(), 1);
    assert!(m.return_type.is_some());
}

#[test]
fn parse_method_bare_binary() {
    let m = parse_method_ok("+ other => self x + (other x)");
    assert_eq!(m.selector.name().as_str(), "+");
    assert_eq!(m.parameters.len(), 1);
}

#[test]
fn parse_method_bare_return_type() {
    let m = parse_method_ok("ensureDirectories -> Nil =>\n  self doStuff");
    assert_eq!(m.selector.name().as_str(), "ensureDirectories");
    assert!(m.return_type.is_some());
}

#[test]
fn parse_method_preserves_doc_comment() {
    let m = parse_method_ok("/// Increase the counter by one.\nincrement => self.value + 1");
    assert!(
        m.doc_comment
            .as_deref()
            .is_some_and(|d| d.contains("Increase the counter by one.")),
        "doc_comment: {:?}",
        m.doc_comment
    );
}

#[test]
fn parse_method_preserves_leading_section_banner() {
    // The exact shape that the `Class >> ` wrap used to corrupt: a `// --- … ---`
    // section banner above a `///` doc block above the header. Parsed bare, the
    // banner attaches cleanly to the selector — nothing is on a `>>` line.
    let src = "// --- Execution CRUD ---\n\
               \n\
               /// Store a new workflow execution.\n\
               createExecution: execution :: Object -> Object =>\n\
               \x20\x20execution";
    let m = parse_method_ok(src);
    let leading_text: String = m
        .comments
        .leading
        .iter()
        .map(|c| c.content.clone())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        leading_text.contains("--- Execution CRUD ---"),
        "section banner lost; leading = {leading_text:?}"
    );
    assert!(
        m.doc_comment
            .as_deref()
            .is_some_and(|d| d.contains("Store a new workflow execution.")),
        "doc_comment: {:?}",
        m.doc_comment
    );
}

// `parse_method_unparse_drops_banner_keeps_doc` and
// `parse_method_roundtrip_is_idempotent` moved to `crate::unparse`'s own test
// tree (ADR 0117 Phase 4) — both round-trip through `unparse_method`,
// which `source_analysis`'s test tree no longer references.

#[test]
fn parse_method_rejects_non_method() {
    // A bare expression is not a method definition.
    let tokens = lex_with_eof("1 + 1");
    let (method, _diags) = parse_method(tokens);
    assert!(
        method.is_none(),
        "a bare expression must not parse as a method"
    );
}

#[test]
fn parse_method_rejects_trailing_tokens() {
    // Two methods in one source must be rejected (single-method contract).
    let tokens = lex_with_eof("inc => self.v + 1\ndec => self.v - 1");
    let (method, diagnostics) = parse_method(tokens);
    // Pins the documented contract: trailing tokens yield None, not Some, so the
    // Option alone is a reliable success signal.
    assert!(method.is_none(), "trailing second method must yield None");
    assert!(
        diagnostics.iter().any(|d| d.severity == Severity::Error),
        "trailing second method should be an error"
    );
}

// ========================================================================
// Declaration-level `@expect` after a preceding method
// ========================================================================

#[test]
fn declaration_level_expect_after_prior_method_attaches_to_next_method() {
    // Regression:
    // `parse_method_body`'s statement loop didn't stop at a leading `@expect`
    // (col <= 2, the same boundary a fresh method/state declaration sits at),
    // so it swallowed the directive as a trailing statement of the *preceding*
    // method's body instead of leaving it for `parse_class_body` to attach to
    // the *following* method via `pending_expect`.
    let module = parse_ok(
        "typed Object subclass: Foo\n\
         \x20\x20first => 1\n\
         \x20\x20@expect type\n\
         \x20\x20second -> String => 2",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 2);

    let first = &class.methods[0];
    assert_eq!(first.selector.name(), "first");
    assert!(
        first.expect.is_none(),
        "the `@expect` must not attach to the preceding method"
    );
    assert!(
        !first
            .body
            .iter()
            .any(|stmt| matches!(stmt.expression, Expression::ExpectDirective { .. })),
        "the `@expect` must not be swallowed into the preceding method's body, got body: {:?}",
        first.body
    );

    let second = &class.methods[1];
    assert_eq!(second.selector.name(), "second");
    assert!(
        second.expect.is_some(),
        "the `@expect` must attach to the following method declaration"
    );
}

/// Only an `@expect` with its line to itself, indented no deeper than the method below it,
/// belongs to that method. Any other is part of the body above, also as its last line.
#[test]
fn an_expect_in_a_body_stays_in_the_method_above() {
    for line in [
        "@expect type. self foo",
        "@expect type \"why\". self foo",
        "@expect type, unused. x := self foo",
        "@expect type.\n  self foo",
        // A line of its own, but indented as the body is.
        "self foo\n  @expect type",
    ] {
        let source = format!("C >> one =>\n  {line}\n\n@expect unused\nC >> two => 2\n");
        let module = parse_ok(&source);
        let [one, two] = module.method_definitions.as_slice() else {
            panic!("two methods in {source:?}");
        };
        assert_eq!(one.method.body.len(), 2, "{source:?}");
        assert!(one.method.expect.is_none(), "{source:?}");
        assert!(two.method.expect.is_some(), "{source:?}");

        let source = format!("C >> one =>\n  {line}\nC >> two => 2\n");
        let module = parse_ok(&source);
        assert_eq!(module.method_definitions.len(), 2, "{source:?}");
        assert_eq!(module.method_definitions[0].method.body.len(), 2);
        assert!(module.method_definitions[1].method.expect.is_none());
    }

    // On the header's own line, where `fmt` puts a body that is only the directive.
    let module = parse_ok("C >> one => @expect type\nC >> two => 2\n");
    assert_eq!(module.method_definitions[0].method.body.len(), 1);
    assert!(module.method_definitions[1].method.expect.is_none());
}

#[test]
fn standalone_method_statement_level_expect_inside_body_still_works() {
    // Regression guard for `is_at_declaration_level_expect`'s boundary check:
    // for a Tonel-style standalone method (`Class >> selector => body`),
    // `in_class_body` is false while its body is parsed, so the boundary's
    // `!self.in_class_body` branch is unconditionally true regardless of
    // indentation. It must not treat every `@expect` inside a standalone
    // method's body as a boundary — module-level `@expect` before a method
    // is not a supported declaration-level directive at all (only
    // `parse_class_body` captures `pending_expect`), so nothing should ever
    // stop the body early here.
    let module = parse_ok(
        "Counter >> doIt =>\n\
         \x20\x20@expect type\n\
         \x20\x20self bar",
    );
    assert_eq!(module.method_definitions.len(), 1);
    let method_def = &module.method_definitions[0];
    assert_eq!(
        method_def.method.body.len(),
        2,
        "expected @expect + `self bar` in the same body: {:?}",
        method_def.method.body
    );
    assert!(matches!(
        method_def.method.body[0].expression,
        Expression::ExpectDirective { .. }
    ));
}

#[test]
fn synthetic_wrap_shape_body_level_expect_is_not_declaration_level() {
    // Regression: `method_source_walker::find_all_sends_in_source`
    // (and `find_all_references_in_source`) reparse a method's bare,
    // unparsed source through a synthetic wrapper —
    // `Object subclass: __SyntheticAllSendsScope\n<method text>` — where the
    // method header sits at col 0 instead of the canonical col 2, so its
    // entire body (including any `@expect`) sits at col 2: the same column
    // `is_at_declaration_level_expect`'s old hardcoded `col <= 2` check used
    // to treat as "declaration-level", causing it to end the body early and
    // silently drop every statement after the `@expect` from the syntactic
    // send/reference walk — a real completeness gap in the xref index and
    // any LSP query riding the same source channel, not a cosmetic
    // diagnostic. Mirrors the issue's minimal repro exactly.
    let module = parse_ok(
        "Object subclass: __SyntheticAllSendsScope\n\
         bar: x =>\n\
         \x20\x20x isNil ifTrue: [^false]\n\
         \x20\x20// comment\n\
         \x20\x20@expect dnu\n\
         \x20\x20x superclassChain includes: x",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 1);
    let method = &class.methods[0];
    assert_eq!(
        method.body.len(),
        3,
        "expected all 3 statements (ifTrue:, @expect, superclassChain includes:) \
         retained in the body, got: {:?}",
        method.body
    );
    assert!(
        matches!(
            method.body[1].expression,
            Expression::ExpectDirective { .. }
        ),
        "expected the @expect to be swallowed as a body-level statement, not \
         treated as a declaration boundary: {:?}",
        method.body[1]
    );
    assert!(
        matches!(method.body[2].expression, Expression::MessageSend { .. }),
        "expected the final statement (`x superclassChain includes: x`) to \
         survive, not be dropped/misattached as trailing class-body content: {:?}",
        method.body[2]
    );
}

#[test]
fn declaration_level_expect_does_not_strand_preceding_doc_comment() {
    // Companion regression to the swallowing bug above: a `/// ...` doc
    // comment written directly above a declaration-level `@expect` sits in
    // the `@expect` token's own leading trivia, not the following method's —
    // `collect_doc_comment()` only ever inspects the *current* token. Before
    // threading the doc comment through `pending_doc_comment`, this doc
    // comment was stranded: `parse_method_definition`'s own
    // `collect_doc_comment()` call (now on the method's own first token, past
    // `@expect`) found nothing, so the doc comment was never removed from
    // `unattached_doc_comment_indices` and the post-parse sweep reported it
    // as a "doc comment not attached" warning — even though it visually sits
    // right above a real method declaration.
    let module = parse_ok(
        "typed Object subclass: Foo\n\
         \x20\x20/// Docs for second.\n\
         \x20\x20@expect type\n\
         \x20\x20second -> String => \"x\"",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 1);
    let second = &class.methods[0];
    assert_eq!(second.selector.name(), "second");
    assert_eq!(
        second.doc_comment.as_deref(),
        Some("Docs for second."),
        "the doc comment above `@expect` must attach to the method it precedes"
    );
}

#[test]
fn declaration_level_expect_does_not_strand_preceding_plain_comment() {
    // Companion to the doc-comment regression above, for plain `//` comments:
    // unlike doc comments, plain leading comments have no
    // `unattached_doc_comment_indices`-style tracking or "not attached"
    // warning, so a comment stranded on the `@expect` token's own leading
    // trivia doesn't just misattach — it silently vanishes from the AST
    // entirely (and so from `unparse` output) with no diagnostic at all.
    let module = parse_ok(
        "typed Object subclass: Foo\n\
         \x20\x20// A plain banner comment.\n\
         \x20\x20@expect type\n\
         \x20\x20second -> String => \"x\"",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 1);
    let second = &class.methods[0];
    assert_eq!(second.selector.name(), "second");
    assert_eq!(
        second.comments.leading.len(),
        1,
        "the plain comment above `@expect` must attach to the method it precedes, not vanish: {:?}",
        second.comments
    );
    assert_eq!(
        second.comments.leading[0].content.as_str(),
        "A plain banner comment."
    );
}

#[test]
fn declaration_level_expect_preserves_leading_blank_line_with_own_comment() {
    // Regression test for `PendingDeclarationExpect::apply_to`.
    // When the destination declaration has its *own* leading comment
    // sandwiched between `@expect` and itself, `comments.is_empty()` is
    // `false`, so `apply_to` keeps the destination's own `CommentAttachment`
    // instead of replacing it wholesale with the `@expect` token's. Without
    // this, the blank line preceding `@expect` (i.e.
    // separating the whole `@expect`-annotated method from the previous
    // one) would be silently discarded along with the rest of `self.comments`.
    //
    // No unparser reads `leading_blank_line` on a class-member
    // `CommentAttachment` yet (only top-level class/protocol/type-alias
    // declarations), so this asserts directly on the parsed
    // AST rather than through a format round-trip.
    let module = parse_ok(
        "typed Object subclass: Foo\n\
         \x20\x20first => 1\n\
         \n\
         \x20\x20@expect type\n\
         \x20\x20// trailing note\n\
         \x20\x20second -> String => 2",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 2);

    let second = &class.methods[1];
    assert_eq!(second.selector.name(), "second");
    assert_eq!(
        second.comments.leading.len(),
        1,
        "the comment between `@expect` and `second` must still attach: {:?}",
        second.comments
    );
    assert!(
        second.comments.leading_blank_line,
        "the blank line before `@expect` must survive the merge even when \
         the destination keeps its own (otherwise non-empty) leading \
         comments: {:?}",
        second.comments
    );
}

#[test]
fn statement_level_expect_inside_body_still_works() {
    // Companion case: `@expect` as the first statement *inside* a method body
    // (deeper than col 2) must keep working exactly as before — it is not a
    // declaration-level directive and must not be treated as a class-body
    // boundary.
    let module = parse_ok(
        "typed Object subclass: Foo\n\
         \x20\x20doIt =>\n\
         \x20\x20\x20\x20@expect type\n\
         \x20\x20\x20\x20self bar",
    );
    assert_eq!(module.classes.len(), 1);
    let class = &module.classes[0];
    assert_eq!(class.methods.len(), 1);
    let method = &class.methods[0];
    assert!(
        method.expect.is_none(),
        "statement-level @expect must not be captured as a declaration-level directive"
    );
    assert_eq!(method.body.len(), 2, "expected @expect + `self bar`");
    assert!(matches!(
        method.body[0].expression,
        Expression::ExpectDirective { .. }
    ));
}

// ========================================================================
// `@unchecked(param)` marker (ADR 0160 section 9, BT-6206)
// ========================================================================

use crate::ast::{Expression, MethodDefinition, Module};
use crate::source_analysis::Severity;
use crate::test_helpers::test_support::parse_with_diagnostics;

fn first_method(module: &Module) -> &MethodDefinition {
    &module.classes[0].methods[0]
}

fn unchecked_names(method: &MethodDefinition) -> Vec<&str> {
    method
        .unchecked_params
        .iter()
        .map(|p| p.name.as_str())
        .collect()
}

#[test]
fn unchecked_marker_on_a_primitive_body() {
    let module = parse_ok(
        "Object subclass: Num\n  + other :: Number -> Number @unchecked(other) => @primitive\n",
    );
    let method = first_method(&module);
    assert_eq!(unchecked_names(method), ["other"]);
    assert_eq!(method.selector.name().as_str(), "+");
    assert!(method.return_type.is_some(), "the declared type is kept");
    assert!(
        method.parameters[0].type_annotation.is_some(),
        "the declared parameter type stays for the checker"
    );
    assert!(matches!(
        method.body[0].expression,
        Expression::Primitive { .. }
    ));
}

#[test]
fn unchecked_marker_on_a_beamtalk_body() {
    let module = parse_ok(
        "Object subclass: Flag\n  and: aBlock :: Block -> Boolean @unchecked(aBlock) =>\n    aBlock value\n",
    );
    let method = first_method(&module);
    assert_eq!(unchecked_names(method), ["aBlock"]);
    assert!(!matches!(
        method.body[0].expression,
        Expression::Primitive { .. }
    ));
}

#[test]
fn unchecked_marker_without_a_return_type() {
    let module =
        parse_ok("Object subclass: Flag\n  run: aBlock @unchecked(aBlock) => aBlock value\n");
    assert_eq!(unchecked_names(first_method(&module)), ["aBlock"]);
}

#[test]
fn unchecked_marker_repeats_for_several_parameters() {
    let module = parse_ok(
        "Object subclass: Flag\n  at: i put: v -> Object @unchecked(i) @unchecked(v) => v\n",
    );
    assert_eq!(unchecked_names(first_method(&module)), ["i", "v"]);
}

#[test]
fn a_method_without_the_marker_has_no_unchecked_parameters() {
    let module = parse_ok("Object subclass: Flag\n  at: i -> Object => i\n");
    assert!(first_method(&module).unchecked_params.is_empty());
}

#[test]
fn unchecked_marker_naming_no_parameter_is_a_compile_error() {
    let (module, diagnostics) = parse_with_diagnostics(
        "Object subclass: Flag\n  and: aBlock -> Boolean @unchecked(other) => aBlock value\n",
    );
    let errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    assert_eq!(errors.len(), 1, "{diagnostics:?}");
    assert!(
        errors[0]
            .message
            .contains("'@unchecked(other)' names no parameter of this method"),
        "{}",
        errors[0].message
    );
    // The method still parses, with the bad name dropped.
    assert!(first_method(&module).unchecked_params.is_empty());
}

#[test]
fn unchecked_marker_on_a_unary_method_is_a_compile_error() {
    let (_, diagnostics) =
        parse_with_diagnostics("Object subclass: Flag\n  size @unchecked(x) => 1\n");
    assert!(
        diagnostics
            .iter()
            .any(|d| d.severity == Severity::Error && d.message.contains("names no parameter")),
        "{diagnostics:?}"
    );
}

#[test]
fn unchecked_marker_listing_a_parameter_twice_is_a_compile_error() {
    let (module, diagnostics) = parse_with_diagnostics(
        "Object subclass: Flag\n  run: a @unchecked(a) @unchecked(a) => a\n",
    );
    assert!(
        diagnostics
            .iter()
            .any(|d| d.severity == Severity::Error && d.message.contains("listed twice")),
        "{diagnostics:?}"
    );
    assert_eq!(unchecked_names(first_method(&module)), ["a"]);
}

#[test]
fn a_malformed_unchecked_marker_is_a_compile_error() {
    for source in [
        "Object subclass: Flag\n  run: a @unchecked => a\n",
        "Object subclass: Flag\n  run: a @unchecked() => a\n",
        "Object subclass: Flag\n  run: a @unchecked(a => a\n",
    ] {
        let (_, diagnostics) = parse_with_diagnostics(source);
        assert!(
            diagnostics.iter().any(|d| d.severity == Severity::Error),
            "{source:?} must be rejected: {diagnostics:?}"
        );
    }
}

// BT-6288: the formatter's `next` layout wraps a keyword method header one
// part per line. The parser reads it as the same program as the one-line form.
#[test]
fn a_wrapped_keyword_method_header_parses_like_the_one_line_header() {
    use crate::test_helpers::test_support::without_spans;

    let cases = [
        (
            "Object subclass: Foo\n  fetch: aKey from: aSource timeout: aTimeout => aKey\n",
            "Object subclass: Foo\n  fetch: aKey\n    from: aSource\n    timeout: aTimeout =>\n    aKey\n",
        ),
        (
            "Object subclass: Foo\n  class sealed fetch: aKey :: String from: aSource :: Dictionary -> Result(Dictionary, String) @unchecked(aKey) => aKey\n",
            "Object subclass: Foo\n  class sealed fetch: aKey :: String\n    from: aSource :: Dictionary -> Result(Dictionary, String) @unchecked(aKey) =>\n    aKey\n",
        ),
        (
            "Object subclass: Foo\n  internal fetch: aKey from: aSource => aKey\n  other => 1\n",
            "Object subclass: Foo\n  internal fetch: aKey\n    from: aSource =>\n    aKey\n  other => 1\n",
        ),
        (
            "Foo >> fetch: aKey from: aSource => aKey\n",
            "Foo >> fetch: aKey\n  from: aSource =>\n  aKey\n",
        ),
    ];
    for (one_line, wrapped) in cases {
        assert_eq!(
            without_spans(&parse_ok(one_line)),
            without_spans(&parse_ok(wrapped)),
            "{wrapped}"
        );
    }
}

// ========================================================================
// Single-colon parameter type (BT-6327)
// ========================================================================

fn single_colon_errors(source: &str) -> Vec<Diagnostic> {
    parse_err(source)
}

#[test]
fn single_colon_param_type_gives_one_error_at_the_colon() {
    let src = "Object subclass: Acct\n  deposit: amount: Integer => nil\n";
    let diags = single_colon_errors(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].message, "Use `::` for type annotations, not `:`");
    assert_eq!(diags[0].hint.as_deref(), Some("Write `amount :: Integer`"));
    let colon = src.find("amount:").unwrap() + "amount".len();
    assert_eq!(diags[0].span.start() as usize, colon);
    assert_eq!(diags[0].span.end() as usize, colon + 1);
}

#[test]
fn single_colon_param_type_multi_keyword() {
    let src = "Object subclass: Acct\n  at: i: Integer put: v: String => nil\n";
    let diags = single_colon_errors(src);
    assert_eq!(diags.len(), 2, "one error per bad colon: {diags:?}");
    assert!(diags.iter().all(|d| d.message.contains("Use `::`")));
}

#[test]
fn single_colon_param_type_class_side() {
    let src = "Object subclass: Acct\n  class deposit: amount: Integer => nil\n";
    let diags = single_colon_errors(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(diags[0].hint.as_deref(), Some("Write `amount :: Integer`"));
}

#[test]
fn single_colon_param_type_is_the_only_full_pipeline_diagnostic() {
    let src = "Object subclass: Acct\n  deposit: amount: Integer => nil\n";
    let (module, parse_diags) = parse(lex_with_eof(src));
    let all = crate::compilation::diagnostics_policy::compute_diagnostics(&module, parse_diags);
    let msgs: Vec<_> = all.iter().map(|d| d.message.as_str()).collect();
    assert_eq!(msgs, ["Use `::` for type annotations, not `:`"], "{all:?}");
}

#[test]
fn single_colon_hint_keeps_the_whole_type() {
    let src = "Object subclass: Acct\n  deposit: amount: List(Integer) => nil\n";
    let diags = parse_err(src);
    assert_eq!(diags.len(), 1, "{diags:?}");
    assert_eq!(
        diags[0].hint.as_deref(),
        Some("Write `amount :: List(Integer)`")
    );
}

#[test]
fn missing_param_name_is_not_read_as_single_colon_type() {
    let diags = parse_err("Object subclass: Acct\n  at: put: value => nil\n");
    assert!(
        diags.iter().all(|d| !d.message.contains("Use `::`")),
        "{diags:?}"
    );
    assert!(
        diags
            .iter()
            .any(|d| d.message.contains("Expected parameter name after keyword")),
        "{diags:?}"
    );
}
