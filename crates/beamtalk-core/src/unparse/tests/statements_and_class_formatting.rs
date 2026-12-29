// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Assignment/return/message-send unparsing, synthesized methods, blank-line
//! preservation, method-body comment indentation, class-side method
//! prefix placement, file trailing comments, match-expression formatting, and
//! map-literal formatting.

use super::common::*;

// --- Assignment ---

#[test]
fn assignment_expression() {
    let expr = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new("x", span()))),
        value: Box::new(Expression::Literal(Literal::Integer(5), span())),
        type_annotation: None,
        span: span(),
    };
    assert_eq!(unparse_expression(&expr).to_pretty_string(), "x := 5");
}

#[test]
fn annotated_assignment_expression() {
    let expr = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new("x", span()))),
        value: Box::new(Expression::Literal(Literal::Integer(5), span())),
        type_annotation: Some(TypeAnnotation::simple("Integer", span())),
        span: span(),
    };
    assert_eq!(
        unparse_expression(&expr).to_pretty_string(),
        "x :: Integer := 5"
    );
}

#[test]
fn annotated_assignment_union_type() {
    let expr = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new("name", span()))),
        value: Box::new(Expression::Identifier(Identifier::new("val", span()))),
        type_annotation: Some(TypeAnnotation::union(
            vec![
                TypeAnnotation::simple("String", span()),
                TypeAnnotation::simple("nil", span()),
            ],
            span(),
        )),
        span: span(),
    };
    assert_eq!(
        unparse_expression(&expr).to_pretty_string(),
        "name :: String | nil := val"
    );
}

#[test]
fn annotated_assignment_generic_type() {
    let expr = Expression::Assignment {
        target: Box::new(Expression::Identifier(Identifier::new("r", span()))),
        value: Box::new(Expression::Identifier(Identifier::new("compute", span()))),
        type_annotation: Some(TypeAnnotation::generic(
            Identifier::new("Result", span()),
            vec![
                TypeAnnotation::simple("Integer", span()),
                TypeAnnotation::simple("Error", span()),
            ],
            span(),
        )),
        span: span(),
    };
    assert_eq!(
        unparse_expression(&expr).to_pretty_string(),
        "r :: Result(Integer, Error) := compute"
    );
}

// --- Return ---

#[test]
fn return_expression() {
    let expr = Expression::Return {
        value: Box::new(Expression::Identifier(Identifier::new("x", span()))),
        span: span(),
    };
    assert_eq!(unparse_expression(&expr).to_pretty_string(), "^x");
}

// --- Message send ---

#[test]
fn unary_message_send() {
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new("coll", span()))),
        selector: MessageSelector::Unary("size".into()),
        arguments: Vec::new(),
        is_cast: false,
        span: span(),
    };
    assert_eq!(unparse_expression(&expr).to_pretty_string(), "coll size");
}

#[test]
fn binary_message_send() {
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Literal(Literal::Integer(3), span())),
        selector: MessageSelector::Binary("+".into()),
        arguments: vec![Expression::Literal(Literal::Integer(4), span())],
        is_cast: false,
        span: span(),
    };
    assert_eq!(unparse_expression(&expr).to_pretty_string(), "3 + 4");
}

#[test]
fn keyword_message_send() {
    use crate::ast::KeywordPart;
    let expr = Expression::MessageSend {
        receiver: Box::new(Expression::Identifier(Identifier::new("arr", span()))),
        selector: MessageSelector::Keyword(vec![
            KeywordPart::new("at:", span()),
            KeywordPart::new("put:", span()),
        ]),
        arguments: vec![
            Expression::Literal(Literal::Integer(1), span()),
            Expression::Literal(Literal::String("x".into()), span()),
        ],
        is_cast: false,
        span: span(),
    };
    assert_eq!(
        unparse_expression(&expr).to_pretty_string(),
        "arr at: 1 put: \"x\""
    );
}

// --- Synthesized method (no source text) ---

#[test]
fn synthesized_method_produces_valid_source() {
    // Synthesized method — built from data with no source text, Span::default()
    let method = MethodDefinition::new(
        MessageSelector::Keyword(vec![crate::ast::KeywordPart::new(
            "withValue:",
            Span::default(),
        )]),
        vec![ParameterDefinition::new(Identifier::new(
            "v",
            Span::default(),
        ))],
        vec![ExpressionStatement::bare(Expression::Identifier(
            Identifier::new("v", Span::default()),
        ))],
        Span::default(),
    );
    let source = unparse_method(&method);
    // Single-expr body is inline; must be valid-looking source
    assert_eq!(source, "withValue: v => v");
}

#[test]
fn method_with_leading_comment_in_body() {
    // Method where a body expression has a leading comment — forces multi-line output
    let body_stmt = ExpressionStatement {
        comments: CommentAttachment {
            leading: vec![Comment::line("the result", span())],
            trailing: None,
            leading_blank_line: false,
            blank_line_after_comments: false,
        },
        expression: Expression::Identifier(Identifier::new("x", span())),
        preceding_blank_line: false,
    };
    let method = MethodDefinition::new(
        MessageSelector::Unary("compute".into()),
        Vec::new(),
        vec![body_stmt],
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    // Leading comment in body forces multi-line, comment indented with body
    assert_eq!(output, "compute =>\n  // the result\n  x");
}

// --- Blank line preservation ---

#[test]
fn method_body_blank_line_preserved() {
    let body = vec![
        ExpressionStatement::bare(Expression::Literal(Literal::Integer(1), span())),
        ExpressionStatement {
            comments: CommentAttachment::default(),
            expression: Expression::Literal(Literal::Integer(2), span()),
            preceding_blank_line: true,
        },
        ExpressionStatement::bare(Expression::Literal(Literal::Integer(3), span())),
    ];
    let method = MethodDefinition::new(
        MessageSelector::Unary("doStuff".into()),
        Vec::new(),
        body,
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    // Blank line before `2` but not before `3`
    assert_eq!(output, "doStuff =>\n  1\n\n  2\n  3");
}

#[test]
fn method_body_no_blank_lines() {
    let body = vec![
        ExpressionStatement::bare(Expression::Literal(Literal::Integer(1), span())),
        ExpressionStatement::bare(Expression::Literal(Literal::Integer(2), span())),
    ];
    let method = MethodDefinition::new(
        MessageSelector::Unary("doStuff".into()),
        Vec::new(),
        body,
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    assert_eq!(output, "doStuff =>\n  1\n  2");
}

// --- Method body comment indentation ---

#[test]
fn method_body_leading_comment_indented_with_body() {
    // A single expression with a leading comment forces multi-line.
    // The comment must be indented at the same level as the expression.
    let body_stmt = ExpressionStatement {
        comments: CommentAttachment {
            leading: vec![Comment::line("do the thing", span())],
            trailing: None,
            leading_blank_line: false,
            blank_line_after_comments: false,
        },
        expression: Expression::Identifier(Identifier::new("x", span())),
        preceding_blank_line: false,
    };
    let method = MethodDefinition::new(
        MessageSelector::Unary("compute".into()),
        Vec::new(),
        vec![body_stmt],
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    assert_eq!(output, "compute =>\n  // do the thing\n  x");
}

#[test]
fn method_body_multiple_leading_comments_indented() {
    let body_stmt = ExpressionStatement {
        comments: CommentAttachment {
            leading: vec![
                Comment::line("first comment", span()),
                Comment::line("second comment", span()),
            ],
            trailing: None,
            leading_blank_line: false,
            blank_line_after_comments: false,
        },
        expression: Expression::Literal(Literal::Integer(42), span()),
        preceding_blank_line: false,
    };
    let method = MethodDefinition::new(
        MessageSelector::Unary("run".into()),
        Vec::new(),
        vec![body_stmt],
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    assert_eq!(
        output,
        "run =>\n  // first comment\n  // second comment\n  42"
    );
}

#[test]
fn method_body_blank_line_has_no_trailing_whitespace() {
    let body = vec![
        ExpressionStatement::bare(Expression::Literal(Literal::Integer(1), span())),
        ExpressionStatement {
            comments: CommentAttachment::default(),
            expression: Expression::Literal(Literal::Integer(2), span()),
            preceding_blank_line: true,
        },
    ];
    let method = MethodDefinition::new(
        MessageSelector::Unary("doStuff".into()),
        Vec::new(),
        body,
        span(),
    );
    let output = unparse_method_definition(&method).to_pretty_string();
    // The blank line between 1 and 2 must be truly empty (no trailing spaces).
    for (i, line_text) in output.lines().enumerate() {
        assert_eq!(
            line_text,
            line_text.trim_end(),
            "line {i} has trailing whitespace: {line_text:?}"
        );
    }
}

// --- Class-side method prefix placement ---

#[test]
fn class_method_doc_comment_before_class_keyword() {
    // The `class` keyword must appear on the signature line, not before the doc comment.
    let source = "Object subclass: Foo\n  /// Doc for bar\n  class bar => 1\n";
    let module = parse_source(source);
    let output = unparse_module(&module);
    // Doc comment should come first, then "class bar =>"
    assert!(
        output.contains("/// Doc for bar\n  class bar => 1"),
        "expected doc comment before 'class' keyword in: {output}"
    );
}

#[test]
fn state_declaration_doc_comment_round_trips() {
    // A `///` doc comment before `state:` must survive a parse → unparse round-trip.
    let source = "Object subclass: Foo\n  /// The current count.\n  state: count = 0\n";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("  /// The current count.\n  state: count = 0"),
        "expected indented doc comment before state: in: {output}"
    );
}

// --- File trailing comments ---

#[test]
fn file_trailing_comments_preserved() {
    let source =
        "Object subclass: Foo\n  bar => 1\n\n// trailing comment 1\n// trailing comment 2\n";
    let module = parse_source(source);
    assert_eq!(
        module.file_trailing_comments.len(),
        2,
        "expected 2 trailing comments, got: {:?}",
        module.file_trailing_comments
    );
    let output = unparse_module(&module);
    assert!(
        output.contains("// trailing comment 1"),
        "missing trailing comment 1 in: {output}"
    );
    assert!(
        output.contains("// trailing comment 2"),
        "missing trailing comment 2 in: {output}"
    );
}

/// BT-4790: a `//` comment on the line after a trailing comment stays on its
/// own line, and the unparse is a fixed point.
#[test]
fn trailing_comment_after_last_expression_keeps_its_line() {
    let source = "x := 1\ny := 2  // note\n// tail\n";
    let out1 = unparse_module(&parse_source(source));
    assert!(
        out1.ends_with("y := 2  // note\n// tail\n"),
        "comment layout changed: {out1:?}"
    );
    let out2 = unparse_module(&parse_source(&out1));
    assert_eq!(out1, out2, "unparse is not a fixed point");
}

// --- Match expression formatting ---

#[test]
fn match_single_arm_inline() {
    let source = "Actor subclass: A\n  m => x match: [1 -> \"one\"]";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("x match: [1 -> \"one\"]"),
        "single arm should be inline: {output}"
    );
}

#[test]
fn match_multi_arm_one_per_line() {
    let source = "Actor subclass: A\n  m => x match: [1 -> \"one\"; 2 -> \"two\"; _ -> \"other\"]";
    let module = parse_source(source);
    let output = unparse_module(&module);
    // Each arm should be on its own line, indented inside the brackets
    assert!(
        output.contains("x match: [\n"),
        "multi-arm match should break after opening bracket: {output}"
    );
    assert!(
        output.contains("1 -> \"one\";\n"),
        "first arm should end with semicolon: {output}"
    );
    assert!(
        output.contains("_ -> \"other\"\n"),
        "last arm should not have semicolon: {output}"
    );
}

#[test]
fn match_nil_pattern_round_trips() {
    // ADR 0107 Phase A: `nil` pattern round-trips through parse + unparse.
    let source = "Actor subclass: A\n  m => x match: [nil -> \"none\"; _ -> \"other\"]";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("nil -> \"none\""),
        "nil pattern should round-trip: {output}"
    );
}

#[test]
fn package_qualified_types_round_trip() {
    // BT-7398: the formatter keeps `pkg@` wherever a type can be written.
    let source = "\
type Scopes = List(liq@Scope)

Object subclass: A
  field: s :: liq@Scope | Nil = nil

  class kind: k :: liq@Scope class -> liq@Box(liq@Scope) => k new

  m: x :: Object -> liq@Scope =>
    y :: liq@Scope := self.s
    f := [:z :: liq@Scope | z]
    x match: [
      t :: liq@Scope -> f value: t;
      _ -> y
    ]
";
    assert_eq!(unparse_module(&parse_source(source)), source);
}

#[test]
fn match_type_pattern_round_trips() {
    // ADR 0107 Phase A: `binding :: ClassName` type pattern round-trips
    // through parse + unparse.
    let source = "Actor subclass: A\n  m => x match: [path :: String -> path; _ -> \"other\"]";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("path :: String -> path"),
        "type pattern should round-trip: {output}"
    );
}

#[test]
fn list_patterns_round_trip() {
    // BT-5301: list patterns print as `#( ... )`, in a `match:` arm and on
    // the left of a destructure, cons tails and nesting included.
    let source = "Actor subclass: A\n  m: xs =>\n    #(h | t) := xs\n    #() := t\n    xs match: [#() -> 0; #(a, b) -> a; #(a | #(b | rest)) -> b; _ -> 1]";
    let module = parse_source(source);
    let output = unparse_module(&module);
    for expected in [
        "#(h | t) := xs",
        "#() := t",
        "#() -> 0",
        "#(a, b) -> a",
        "#(a | #(b | rest)) -> b",
    ] {
        assert!(output.contains(expected), "missing `{expected}`: {output}");
    }
    assert_eq!(
        unparse_module(&parse_source(&output)),
        output,
        "list patterns must format idempotently"
    );
}

#[test]
fn cascade_short_stays_inline() {
    let source = "Actor subclass: A\n  m => self foo; bar; baz";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("self foo; bar; baz"),
        "short cascade should stay inline: {output}"
    );
}

#[test]
fn cascade_multi_message_one_per_line() {
    let source = "Actor subclass: A\n  m =>\n    self assert: txn amount equals: 500; assert: txn from equals: \"Alice\"; assert: txn to equals: \"Bob\"";
    let module = parse_source(source);
    let output = unparse_module(&module);
    // Each cascade message should be on its own line
    assert!(
        output.contains("assert: txn amount equals: 500;\n"),
        "first cascade message should end with semicolon+newline: {output}"
    );
    assert!(
        output.contains("assert: txn from equals: \"Alice\";\n"),
        "middle cascade message should end with semicolon+newline: {output}"
    );
    assert!(
        output.contains("assert: txn to equals: \"Bob\""),
        "last cascade message should not have trailing semicolon: {output}"
    );
}

// --- Map literal formatting ---

#[test]
fn map_literal_short_stays_inline() {
    let source = "Actor subclass: A\n  m => #{#a => 1, #b => 2}";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("#{#a => 1, #b => 2}"),
        "short map should stay inline: {output}"
    );
}

#[test]
fn map_literal_long_breaks() {
    let source = "Actor subclass: A\n  m => #{#name => \"Alice\", #age => 30, #city => \"Wonderland\", #country => \"Fantasy\", #occupation => \"Adventurer\", #hobby => \"Chess\"}";
    let module = parse_source(source);
    let output = unparse_module(&module);
    assert!(
        output.contains("#{\n"),
        "long map should break to multi-line: {output}"
    );
}

// --- BT-5299: map destructuring pattern wraps like the literal ---

const LONG_MAP_PATTERN: &str = "Object subclass: Probe\n\n  class a: m :: Dictionary -> Object =>\n    #{\n      #access_token => accessToken,\n      #token_type => tokenType,\n      #expires_in => expiresIn,\n      #refresh_token => refreshToken,\n      #scope => scope\n    } := m\n";

#[test]
fn map_pattern_long_breaks_one_entry_per_line() {
    let formatted = format_source(LONG_MAP_PATTERN).expect("source must parse");
    assert!(
        formatted.contains("#{\n      #access_token => accessToken,\n"),
        "long map pattern should wrap one entry per line: {formatted}"
    );
    assert!(
        formatted.lines().all(|l| l.len() <= 100),
        "no line should exceed the width: {formatted}"
    );
    assert_identity(LONG_MAP_PATTERN);
}

#[test]
fn map_pattern_short_stays_inline() {
    let source = "Object subclass: Probe\n  class a: m :: Dictionary -> Object =>\n    #{#x => x, #y => y} := m\n";
    let formatted = format_source(source).expect("source must parse");
    assert!(
        formatted.contains("#{#x => x, #y => y} := m"),
        "short map pattern should stay inline: {formatted}"
    );
}

#[test]
fn map_pattern_long_in_match_arm_and_nested_round_trips() {
    let long = "#{#access_token => accessToken, #token_type => tokenType, #expires_in => expiresIn, #refresh_token => refreshToken}";
    for source in [
        format!("Object subclass: Probe\n\n  a: m => m match: [{long} -> 1; _ -> 2]\n"),
        format!(
            "Object subclass: Probe\n\n  a: m => m match: [{long} when: [true] -> 1; _ -> 2]\n"
        ),
        format!("Object subclass: Probe\n\n  a: r =>\n    {{#ok, {long}}} := r\n"),
        format!(
            "Object subclass: Probe\n\n  a: m => m match: [#{{\"h\" => {long}}} -> 1; _ -> 2]\n"
        ),
    ] {
        let once = format_source(&source).expect("source must parse");
        let twice = format_source(&once).expect("formatted output must re-parse");
        assert_eq!(once, twice, "not idempotent:\n{once}");
    }
}

#[test]
fn map_pattern_comment_between_entries_is_rejected_not_dropped() {
    let source = "Object subclass: Probe\n\n  a: m =>\n    #{\n      #a => a, // note\n      #b => b\n    } := m\n";
    // Map patterns carry no comment slots; the fidelity check must refuse
    // the source rather than silently drop the comment.
    match format_source(source) {
        Err(_) => {}
        Ok(out) => assert!(out.contains("// note"), "comment dropped:\n{out}"),
    }
}

// --- ADR 0155 / BT-5344: optional map-pattern keys and defaults ---

#[test]
fn optional_map_pattern_keys_round_trip_both_key_kinds() {
    for source in [
        "Object subclass: Probe\n  class a: m :: Dictionary -> Object =>\n    #{?\"id\" => id, ?#port => port = 80} := m\n",
        "Object subclass: Probe\n  class a: m :: Dictionary -> Object =>\n    #{#host => h, ?\"retries\" => n = -1, ?#tags => t = #(), ?#extra => e = #{}} := m\n",
        "Object subclass: Probe\n  class a: m :: Dictionary -> Object =>\n    #{?#on => on = true, ?#off => off = false, ?#v => v = nil, ?#s => s = #auto} := m\n",
        "Object subclass: Probe\n\n  a: m => m match: [#{?\"p\" => p :: Integer = 3, ?#k => _ :: String} -> p; _ -> 0]\n",
    ] {
        let once = format_source(source).expect("source must parse");
        let pattern = source[source.find("#{").expect("a map pattern")..]
            .split(" := ")
            .next()
            .and_then(|p| p.split(" -> ").next())
            .expect("pattern text");
        // A long pattern wraps one pair per line; compare it unwrapped.
        let flat = once
            .split_whitespace()
            .collect::<Vec<_>>()
            .join(" ")
            .replace("#{ ", "#{")
            .replace(" }", "}");
        assert!(flat.contains(pattern), "pattern changed: {once}");
        let twice = format_source(&once).expect("formatted output must re-parse");
        assert_eq!(once, twice, "not idempotent:\n{once}");
    }
}

#[test]
fn optional_map_pattern_comma_question_and_tight_default_normalise() {
    // `,?` and `=-` each lex as one token; fmt prints `, ?` and ` = -`.
    let source = "Object subclass: Probe\n  class a: m :: Dictionary -> Object =>\n    #{#a => a,?#b => b =-1} := m\n";
    let formatted = format_source(source).expect("source must parse");
    assert!(
        formatted.contains("#{#a => a, ?#b => b = -1} := m"),
        "optional pair should normalise: {formatted}"
    );
}

#[test]
fn optional_map_pattern_long_wraps_one_pair_per_line() {
    let source = "Object subclass: Probe\n\n  class a: m :: Dictionary -> Object =>\n    #{\n      ?\"command\" => command = \"claude\",\n      ?\"permissionMode\" => permissionMode = \"acceptEdits\",\n      ?\"readTimeoutMs\" => readTimeoutMs = 5000,\n      ?\"resumeSessionId\" => resumeSessionId\n    } := m\n";
    assert_identity(source);
}

// --- BT-5024: package-qualified superclass keeps its `package@` prefix ---

#[test]
fn package_qualified_superclass_round_trips() {
    for source in [
        "json@Parser subclass: LenientParser\n",
        "json@Parser subclass: LenientParser\n\n  parse => 1\n",
        "abstract json@Parser subclass: LenientParser\n",
        "json@Collection(Integer) subclass: IntBag\n",
    ] {
        let formatted = format_source(source).expect("source must parse");
        assert!(
            formatted.contains("json@"),
            "formatter dropped the package qualifier:\n{formatted}"
        );
        assert_identity(source);
    }
}

#[test]
fn package_qualified_superclass_survives_reparse() {
    let module = parse_source("json@Parser subclass: LenientParser\n");
    let reparsed = parse_source(&unparse_module(&module));
    assert_eq!(
        module.classes[0]
            .superclass_package
            .as_ref()
            .map(|p| p.name.clone()),
        reparsed.classes[0]
            .superclass_package
            .as_ref()
            .map(|p| p.name.clone()),
    );
    assert!(reparsed.classes[0].superclass_package.is_some());
}
