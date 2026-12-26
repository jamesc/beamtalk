// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Layouts that were refused although the program is valid (BT-7145).

use super::super::{FormatError, format_source};
use crate::ast::Module;
use crate::source_analysis::{Severity, lex_with_eof, parse};

/// Parses `source`, which must have no errors, and checks that `fmt` accepts
/// it and is stable.
fn accepted(source: &str) -> Module {
    let (module, diagnostics) = parse(lex_with_eof(source));
    assert!(
        diagnostics.iter().all(|d| d.severity != Severity::Error),
        "{diagnostics:?}\n{source}"
    );
    let once = format_source(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
    let twice = format_source(&once).unwrap_or_else(|e| panic!("{e}\n{once}"));
    assert_eq!(once, twice, "not stable for\n{source}");
    module
}

const BODIES: [&str; 2] = [
    "Object subclass: A\n  b => 2\n",
    "Protocol define: R\n  two -> Integer\n",
];

#[test]
fn expect_below_a_body_belongs_to_the_definition_that_follows() {
    for body in BODIES {
        for definition in [
            "Object subclass: D\n",
            "Protocol define: S\n  one -> Integer\n",
            "type Num = Integer\n",
            "Foo >> c => 3\n",
        ] {
            accepted(&format!("{body}\n@expect type, dnu \"why\"\n{definition}"));
        }
    }
}

#[test]
fn expect_below_a_class_covers_the_statement_that_follows() {
    let module = accepted("Object subclass: A\n  b => 2\n\n@expect type\nx := 1\n");
    assert_eq!(module.classes[0].methods.len(), 1);
    assert_eq!(module.classes[0].methods[0].body.len(), 1);
    assert_eq!(module.expressions.len(), 2);
}

/// Only an `@expect` moves: the body goes on where the next line is its own.
#[test]
fn expect_in_a_body_is_still_the_members() {
    for source in [
        "Object subclass: A\n@expect type\nb => 2\n",
        "Object subclass: A\n  b => 1\n@expect type\n  c => 2\n",
    ] {
        assert!(
            accepted(source).classes[0]
                .methods
                .last()
                .unwrap()
                .expect
                .is_some()
        );
    }
}

#[test]
fn expect_on_a_method_header_line_covers_its_statement() {
    for body in [
        "@expect type. 1",
        "1. @expect type\n    2",
        "@expect type. 1. 2",
    ] {
        for source in [
            format!("Object subclass: A\n  a => {body}\n"),
            format!("Foo >> a => {body}\n"),
        ] {
            accepted(&source);
        }
    }
}

#[test]
fn a_paren_at_column_0_is_not_type_parameters() {
    for header in [
        "type Num = Integer | String",
        "type Num = Integer",
        "Object subclass: A",
        "Object subclass: A\n  uses: P",
    ] {
        let module = accepted(&format!("{header}\n\n// c\n\n(1 + 2) printString\n"));
        assert_eq!(module.expressions.len(), 1, "{header}");
    }
    for body in [
        "Object subclass: A\n  field: x :: Integer",
        "Object subclass: A\n  state: x :: List(Integer)\n  state: y :: Integer",
        "Protocol define: R\n  two -> Integer",
        "Protocol define: R\n  at: i :: Integer",
        "Protocol define: R\n  copy -> Self",
        "Protocol define: R\n  or: o :: Integer | Self",
        "Object subclass: A\n  field: x :: Self",
    ] {
        let module = accepted(&format!("{body}\n\n(1 + 2) printString\n"));
        assert_eq!(module.expressions.len(), 1, "{body}");
    }
    accepted("Collection\n(E) subclass: Foo\n");
    accepted("type Num = (List\n(Integer))\nx := 1\n");
    accepted("type Num = #{#a => List\n(Integer)}\nx := 1\n");
    accepted("type Num = List(\nInteger)\nx := 1\n");
    accepted("Foo >> a => [:y :: List\n(Integer) | y]\n");
}

#[test]
fn a_comment_inside_an_expression_is_refused_with_what_to_do() {
    let error = format_source("s := \"a{x // c\n}b\"\n").expect_err("no place for it");
    assert!(
        matches!(error, FormatError::CommentInsideExpression { .. }),
        "{error:?}"
    );
    assert_eq!(
        error.to_string(),
        "cannot keep a comment written inside an expression (// c on line 1): \
         move it to a line above the statement; the file was left unchanged"
    );
}

#[test]
fn a_refused_comment_names_every_line_it_may_be_on() {
    let error = FormatError::CommentInsideExpression {
        comment: "// c".into(),
        lines: vec![1, 2],
    };
    assert!(
        error.to_string().contains("(// c on one of lines 1 or 2)"),
        "{error}"
    );
}

#[test]
fn a_comment_that_may_be_outside_an_expression_gets_no_advice_to_move_it() {
    let source = "Object // c\n  subclass: Foo\ns := \"a{x // c\n}b\"\n";
    let error = format_source(source).expect_err("no place for either");
    assert!(
        matches!(error, FormatError::CommentsChanged { .. }),
        "{error:?}"
    );
}
