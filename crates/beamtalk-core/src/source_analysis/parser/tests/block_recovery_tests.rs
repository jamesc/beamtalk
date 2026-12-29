// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Recovery after a broken block or statement in a method body, and the error
//! for a block parameter's type that needs parentheses (BT-7098).
//!
//! Each broken method stands between the class header and two sound methods. It
//! must be reported on its own lines, and the methods after it must be parsed
//! as if it were whole.

use super::*;
use crate::ast::Expression;

/// The methods after the broken one: a cascade-like `;`, brackets and a
/// `class` modifier are what a parser that lost its place trips over.
const REST: &str = "
  class b: x :: Integer -> Integer => x match: [1 -> 2; _ -> 3]

  c -> Integer => 3
";

/// Parses `method` between a class header and [`REST`]. Answers the text each
/// error points at and its message, after checking that nothing of the error
/// got into the rest of the class.
fn errors_in(method: &str) -> Vec<(String, String)> {
    let source = format!("typed Object subclass: U\n  {method}\n{REST}");
    let (module, diagnostics) = parse(lex_with_eof(&source));
    let errors: Vec<_> = diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .collect();
    let rest_at = source.len() - REST.len();
    for error in &errors {
        assert!(
            (error.span.start() as usize) < rest_at,
            "{method}: an error after the broken method: {error:?}"
        );
    }
    assert!(
        module.expressions.is_empty(),
        "{method}: part of the class was read as expressions: {:?}",
        module.expressions
    );
    let class = &module.classes[0];
    let selectors = |methods: &[crate::ast::MethodDefinition]| {
        methods
            .iter()
            .map(|m| m.selector.name().to_string())
            .collect::<Vec<_>>()
    };
    assert_eq!(selectors(&class.methods), ["a:", "c"], "{method}");
    assert_eq!(selectors(&class.class_methods), ["b:"], "{method}");
    errors
        .iter()
        .map(|d| {
            let text = &source[d.span.start() as usize..d.span.end() as usize];
            (text.to_string(), d.message.to_string())
        })
        .collect()
}

fn assert_one_error(method: &str, at: &str, message: &str) {
    let errors = errors_in(method);
    assert_eq!(errors, [(at.to_string(), message.to_string())], "{method}");
}

#[test]
fn a_type_that_needs_parentheses_is_reported_at_the_type() {
    for (ty, written, kind) in [
        ("Integer | String", "Integer | String", "union"),
        ("Integer | String | Nil", "Integer | String | Nil", "union"),
        (
            "List(Integer) | Symbol \\ #foo",
            "List(Integer) | Symbol \\ #foo",
            "union",
        ),
        ("String | nil", "String | nil", "union"),
        ("Integer | String | nil", "Integer | String | nil", "union"),
        ("Tuple | false", "Tuple | false", "union"),
        ("nil | true", "nil | true", "union"),
        ("Symbol \\ #foo", "Symbol \\ #foo", "difference"),
        (
            "Printable & Comparable",
            "Printable & Comparable",
            "intersection",
        ),
    ] {
        let method = format!("a: xs => xs collect: [:c :: {ty} | c printString]");
        assert_one_error(
            &method,
            ty,
            &format!("The {kind} type of a block parameter must be in parentheses"),
        );
        let (_, diagnostics) = parse(lex_with_eof(&method));
        let hints: Vec<_> = diagnostics.iter().filter_map(|d| d.hint.clone()).collect();
        assert!(
            hints
                .iter()
                .any(|h| h.contains(&format!("`:c :: ({written})`"))),
            "{hints:?}"
        );
    }
}

#[test]
fn a_union_before_another_parameter_is_reported_too() {
    assert_one_error(
        "a: xs => xs inject: 0 into: [:c :: Integer | Float :d :: Integer | c + d]",
        "Integer | Float",
        "The union type of a block parameter must be in parentheses",
    );
}

#[test]
fn a_block_parameter_type_ends_at_the_separator() {
    for block in [
        "[:c :: Integer | c]",
        "[:c :: Integer | String]",
        "[:c :: Integer | String new]",
        "[:c :: Integer | nil]",
        "[:c :: (Integer | String) | c]",
        "[:c :: (Integer | String) | String]",
        "[:c :: Integer :d :: String | c]",
        "[:c :: Integer :d | c]",
        "[:c :: List(Integer) | [:d :: Integer | d]]",
        "[:c :: Integer | #{#a => c}]",
    ] {
        assert_eq!(
            errors_in(&format!("a: xs => xs do: {block}")),
            [],
            "{block}"
        );
    }
}

#[test]
fn the_union_is_kept_as_the_type_of_the_parameter() {
    let (module, _) = parse(lex_with_eof("[:c :: Integer | String | c foo]"));
    let Expression::Block(block) = &module.expressions[0].expression else {
        panic!("not a block: {:?}", module.expressions[0]);
    };
    let ty = block.parameters[0].type_annotation.as_ref();
    assert_eq!(
        ty.map(|t| t.type_name().to_string()).as_deref(),
        Some("Integer | String")
    );
    assert_eq!(block.body.len(), 1);
}

#[test]
fn a_block_that_goes_on_after_a_statement_is_skipped_to_its_bracket() {
    let close = "Expected ']' to close block";
    assert_one_error("a: xs => xs collect: [:c | c | 1]", "|", close);
    assert_one_error("a: xs => xs collect: [:c | c ) foo: [2]]", ")", close);
    // The statement after the outer block, and the rest of the outer block
    // after the inner one, are there.
    assert_one_error(
        "a: xs =>\n    xs do: [:c |\n      c | 1.\n      c]\n    xs",
        "|",
        close,
    );
    assert_one_error("a: xs => xs do: [:c | xs do: [:d | d | 2]. c]", "|", close);
}

#[test]
fn an_expression_missing_before_the_bracket_leaves_the_bracket() {
    let message = "Unexpected token: expected expression, found ]";
    assert_one_error("a: xs => xs do: [:c | c foo: ]", "]", message);
    assert_one_error("a: xs => xs do: [:c | c + ]", "]", message);
    assert_one_error("a: xs => xs match: [1 -> ]", "]", message);
}

#[test]
fn an_open_block_ends_before_the_next_method() {
    let close = "Expected ']' to close block";
    assert_one_error("a: xs => xs do: [:c | c foo", "[", close);
    assert_one_error(
        "a: xs =>\n    xs do: [:c |\n      c foo\n    xs",
        "[",
        close,
    );
    assert_one_error(
        "a: xs => xs match: [1 -> 2; _ -> 3",
        "[",
        "Expected ']' to close match",
    );
}

#[test]
fn an_operand_missing_at_the_end_of_a_method_leaves_the_next_method() {
    assert_one_error("a: xs => xs foo:", "foo:", "`foo:` needs a value after it");
    assert_one_error("a: xs => xs +", "+", "`+` needs a value after it");
}

#[test]
fn code_that_ends_too_early_says_what_is_missing() {
    let cases = [
        ("Package classes:", "classes:", "a value"),
        ("a at: 1 put:", "put:", "a value"),
        ("123 +", "+", "a value"),
        ("a >>", ">>", "a value"),
        ("a ->", "->", "a value"),
        ("x :=", ":=", "a value"),
        ("^", "^", "a value"),
        ("a foo;", ";", "a message"),
        ("a foo: // none\n\n", "foo:", "a value"),
        ("Object subclass: U\n  a => 1 foo:\n", "foo:", "a value"),
        (
            "Object subclass: U\n  a: x => x +\n\n  b => 1\n",
            "+",
            "a value",
        ),
    ];
    for (source, token, what) in cases {
        // The REPL waits for what the message says is missing (BT-7358).
        if source.trim_end().ends_with(token) {
            assert!(!is_input_complete(source), "{source:?}");
        }
        let (_, diagnostics) = parse(lex_with_eof(source));
        let [error] = diagnostics.as_slice() else {
            panic!("{source:?}: {diagnostics:?}");
        };
        assert_eq!(
            error.message,
            format!("`{token}` needs {what} after it"),
            "{source:?}"
        );
        assert_eq!(&source[error.span.as_range()], token, "{source:?}");
    }
}

#[test]
fn no_error_names_the_end_as_a_token() {
    for source in [
        "a foo: (",
        "#{",
        "#{1",
        "#{1 =>",
        "#(1,",
        "#(1",
        "#[1",
        "{1, 2",
        "{1,",
        "x match: [",
        "x match: [1 ->",
        "x match: [{1",
        "x match: [1",
        "[:a |",
        "[:a",
        "<<1:",
        "x ::",
        "a |>",
        "@primitive",
        "Object subclass:",
        "Object subclass: U\n  a: x ->",
        "Object subclass: U\n  state: x =",
        "Object subclass: U\n  state: x ::",
        "type A =",
    ] {
        let (_, diagnostics) = parse(lex_with_eof(source));
        assert!(!diagnostics.is_empty(), "{source:?}");
        for error in &diagnostics {
            assert!(!error.message.contains("<eof>"), "{source:?}: {error:?}");
            assert!(
                !(error.message.starts_with("Unexpected token")
                    && error.message.contains("the end of the code")),
                "{source:?}: {error:?}"
            );
        }
    }
}

#[test]
fn what_is_left_on_a_line_is_reported_there() {
    let expected =
        |found: &str| format!("Unexpected token: expected end of statement, found {found}");
    assert_one_error("a: xs => 1 2", "2", &expected("2"));
    assert_one_error("a: xs => xs do: [:c | c]]", "]", &expected("]"));
    assert_one_error(
        "a: xs =>\n    xs foo) bar: [1\n    ]\n    xs",
        ")",
        &expected(")"),
    );
}

#[test]
fn an_equals_sign_gets_its_hint_wherever_it_is_reported() {
    for body in ["x = 1", "[x = 1]", "x match: [1 -> x = 1]", "= 1"] {
        let source = format!("Object subclass: U\n  a: x => {body}\n  b => 1\n");
        let (module, diagnostics) = parse(lex_with_eof(&source));
        assert_eq!(diagnostics.len(), 1, "{body}: {diagnostics:?}");
        let hint = diagnostics[0].hint.as_deref().unwrap_or_default();
        assert!(hint.contains("use '=:='"), "{body}: {diagnostics:?}");
        assert_eq!(module.classes[0].methods.len(), 2, "{body}");
    }
}

#[test]
fn the_body_goes_on_after_a_broken_line() {
    let (module, diagnostics) = parse(lex_with_eof(
        "Object subclass: U\n  a =>\n    1 2\n    x := 3 )\n    x\n",
    ));
    assert_eq!(diagnostics.len(), 2, "{diagnostics:?}");
    assert_eq!(module.classes[0].methods[0].body.len(), 3);
}

/// Expressions with a space around every token. Each has something between its
/// brackets that looks like a member of a class or a definition when it starts
/// a line.
const VALID_BODIES: &[&str] = &[
    "#{ Integer => 1 , String => 2 }",
    "#{ Integer class => 1 , nil size => 2 , #a => Integer }",
    "#{ Integer => #{ String => #{ List => n } } }",
    "#( #{ Integer => 1 } , #{ String => 2 } )",
    "{ #{ Integer => 1 } , Integer }",
    "#[ #{ Integer => 1 } ]",
    "( #{ Integer => 1 } ) size",
    "[ #{ Integer => 1 } ] value",
    "[ :c :: ( Integer | String ) | x := #{ Integer => c } . Integer foo: x ] value: 1",
    "n match: [ 1 -> #{ Integer => 1 } ; _ -> Integer foo: #{ String => 2 } ]",
    "self at: #{ Integer => 1 } put: ( Integer foo: #{ String => 2 } bar: String )",
    "( Object subclass: Foo )",
    "#( Object subclass: Foo , typed subclass: n , Protocol define: Foo )",
    "#{ Integer => Object subclass: Foo , String => 2 }",
    "[ Object subclass: Foo . late state: 1 . declare native: n ] value",
    "[ Object subclass: ( Actor subclass: Foo ) . Protocol define: Foo ] value",
    "( n foo: ( n >> Foo ) ) + ( Foo class >> n )",
    "[ type := 1 . x := type . type foo ] value",
];

/// Between brackets, a line may start with any token but a selector and have
/// any indentation: what helps with a broken method must not reject a valid one.
#[test]
fn a_line_break_between_brackets_never_ends_a_valid_method() {
    const UNARY: &[&str] = &["class", "size", "foo"];
    let errors = |source: &str| {
        let (module, mut diagnostics) = parse(lex_with_eof(source));
        diagnostics.retain(|d| d.severity == Severity::Error);
        let methods = module
            .classes
            .iter()
            .map(|c| c.methods.len() + c.class_methods.len());
        (
            diagnostics,
            methods.sum::<usize>() + module.method_definitions.len(),
        )
    };
    for body in VALID_BODIES {
        let tokens: Vec<&str> = body.split(' ').collect();
        let mut depth = 0;
        for at in 1..tokens.len() {
            match tokens[at - 1] {
                "#{" | "#(" | "#[" | "(" | "[" | "{" => depth += 1,
                "}" | ")" | "]" => depth -= 1,
                _ => {}
            }
            let next = tokens[at];
            let is_keyword = next.ends_with(':') && next.len() > 1;
            if depth == 0 || is_keyword || UNARY.contains(&next) {
                continue;
            }
            let (before, after) = (tokens[..at].join(" "), tokens[at..].join(" "));
            for (head, tail) in [
                ("Object subclass: U\n  a: n => ", "\n\n  b => 3\n"),
                ("Object subclass: U\n  b => 3\n\n  a: n => ", "\n"),
                (
                    "Object subclass: U\n  class a: n => ",
                    "\n\n  class b => 3\n",
                ),
                ("U >> a: n => ", "\n\nU >> b => 3\n"),
            ] {
                let with = |indent: &str| format!("{head}{before}\n{indent}{after}{tail}");
                for indent in ["", "  ", "        "] {
                    let source = with(indent);
                    let (diagnostics, methods) = errors(&source);
                    assert!(diagnostics.is_empty(), "{source}\n{diagnostics:?}");
                    assert_eq!(methods, 2, "{source}");
                }
            }
        }
        let (diagnostics, _) = errors(&format!("U >> a: n => {body}\n"));
        assert!(diagnostics.is_empty(), "{body}: {diagnostics:?}");
    }
}

#[test]
fn a_map_entry_after_a_send_of_subclass_is_not_the_body_of_a_class() {
    for source in [
        "U >> a => #{ #a =>\n  Object subclass: Foo\n  , String => 2 }\n",
        "U >> a => #{ #a =>\n  Object subclass: Foo ,\n  String => 2 }\n",
    ] {
        let (_, diagnostics) = parse(lex_with_eof(source));
        assert!(diagnostics.is_empty(), "{source}: {diagnostics:?}");
    }
}

#[test]
fn a_lost_bracket_ends_at_the_next_class_with_a_body() {
    for class in [
        "Object subclass: W\n  b => 3\n",
        "typed Object subclass: W\n  state: x :: Integer = 0\n",
        "Object subclass: W(T)\n  field: x = 0\n",
        "Object subclass: W\n",
    ] {
        let source = format!("Object subclass: U\n  a => [1\n\n{class}");
        let (module, diagnostics) = parse(lex_with_eof(&source));
        assert_eq!(diagnostics.len(), 1, "{source}: {diagnostics:?}");
        assert_eq!(module.classes.len(), 2, "{source}");
    }
}

#[test]
fn a_cast_after_what_is_left_on_a_line_is_not_a_second_error() {
    let (_, diagnostics) = parse(lex_with_eof("U >> a => 1 2!\n"));
    assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
}

#[test]
fn a_line_at_column_0_is_not_part_of_a_broken_standalone_method() {
    for broken in ["1 2", ")", "x := [1 ))", "[1] ] foo"] {
        let source = format!("U >> a => {broken}\nTranscript show: 1\n");
        let (module, diagnostics) = parse(lex_with_eof(&source));
        assert!(!diagnostics.is_empty(), "{broken}");
        assert_eq!(module.method_definitions.len(), 1, "{broken}");
        assert_eq!(
            module.method_definitions[0].method.body.len(),
            1,
            "{broken}"
        );
        assert_eq!(module.expressions.len(), 1, "{broken}");
    }
}

#[test]
fn a_bracket_at_member_indentation_still_closes_the_block() {
    let source = "Object subclass: U\n  a: xs => xs do: [:c |\n    c foo\n  ]\n\n  b => 1\n";
    let (module, diagnostics) = parse(lex_with_eof(source));
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    assert_eq!(module.classes[0].methods.len(), 2);
}

#[test]
fn a_comment_that_was_meant_as_a_division_is_explained() {
    let hinted = |source: &str| {
        let (_, diagnostics) = parse(lex_with_eof(source));
        diagnostics
            .iter()
            .filter(|d| d.hint.as_ref().is_some_and(|h| h.contains("div:")))
            .count()
    };
    for source in [
        "#(7 // 2)",
        "#(1, 7 // 2, 3)",
        "(7 // 2)",
        "x := [7 // 2]",
        "{(3 + 4) // 2}",
        "xs collect: [:x | x // 2]\nxs size",
        "Object subclass: A\n  half: n => (n // 2) + 1\n\n  other => 1",
    ] {
        assert_eq!(hinted(source), 1, "{source}");
    }
    for source in [
        "7 // 2",
        "#(1, // one)",
        "#(1 // the first (of two)\n",
        "(3 // a number that we need :)",
        "#(1 // one\n, 2)",
        "(7 // two\n)",
        "count := 0 // 1) start here\nx := 1\nfoo := #(1, 2",
        "xs do: [:x |\n  total := 0 // 1) reset\n  total foo]\nfoo := #(1, 2\n",
    ] {
        assert_eq!(hinted(source), 0, "{source}");
    }
}
