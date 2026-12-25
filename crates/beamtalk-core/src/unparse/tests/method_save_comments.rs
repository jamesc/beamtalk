// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7059: saving one method keeps the comments of its header and those after
//! its last statement.

use super::super::{format_source, unparse_method, unparse_module, unwritten_comments};
use crate::source_analysis::{lex_with_eof, parse, parse_method};

/// Saving `source` unchanged writes it back.
fn assert_unchanged(source: &str) {
    let (method, diagnostics) = parse_method(lex_with_eof(source));
    assert_eq!(diagnostics, [], "{source}");
    let method = method.expect("a method");
    assert_eq!(unparse_method(&method), source);
}

#[test]
fn comments_after_the_last_statement_are_saved() {
    assert_unchanged("run =>\n  self go\n  // done");
    assert_unchanged("run =>\n  self go\n\n  // done\n  // and dusted");
    assert_unchanged("run =>\n  // nothing to do");
    // A method saved on its own has no sibling to give a shallow comment to.
    let (method, _) = parse_method(lex_with_eof("run => 1\n// done"));
    assert_eq!(
        unparse_method(&method.expect("a method")),
        "run =>\n  1\n  // done"
    );
}

#[test]
fn comments_in_a_header_are_saved() {
    assert_unchanged("at: key  // where\n    put: value =>\n  key -> value");
    assert_unchanged("at: key\n    // what\n    put: value =>\n  key -> value");
    assert_unchanged("at: key\n    put: value  // the new value\n    =>\n  key -> value");
    assert_unchanged("at: key\n    put: value\n    // what\n    =>\n  key -> value");
    assert_unchanged("at: key  // a\n    put: value  // b\n    =>\n  key -> value");
    assert_unchanged("at: a\n    put: b  // b\n    // and then\n    if: c  // c\n    =>\n  a");
    assert_unchanged("run  // why\n    =>\n  1");
    assert_unchanged("run\n    // why\n    =>\n  1");
}

#[test]
fn formatting_leaves_a_comment_with_the_method_it_is_indented_under() {
    for source in [
        "Object subclass: C\n\n  a =>\n    1\n    // about a\n\n  b => 2\n",
        "Object subclass: C\n\n  a => 1\n\n  // about b\n  b => 2\n",
        "Object subclass: C\n\n  a =>\n    1\n    // about a\n",
    ] {
        assert_eq!(format_source(source).as_deref(), Ok(source));
    }
}

/// A header that does not start its line (`@expect` before it, a second method
/// after a `.`, a class header ahead of it) takes no comment of the next method.
#[test]
fn a_comment_of_the_next_method_is_left_to_it() {
    for source in [
        "Object subclass: C\n  @expect type a => 1\n  // about b\n  b => 2\n",
        "Object subclass: C\n  z => 0. a => 1\n  // about b\n  b => 2\n",
        "Object subclass: C a => 1\n  // about b\n  b => 2\n",
    ] {
        let (module, _) = parse(lex_with_eof(source));
        let methods = &module.classes[0].methods;
        let (a, b) = (&methods[methods.len() - 2], &methods[methods.len() - 1]);
        assert_eq!(a.end_comments, [], "{source}");
        assert_eq!(
            &source[a.span.end() as usize - 1..a.span.end() as usize],
            "1"
        );
        assert_eq!(b.comments.leading.len(), 1, "{source}");
    }
}

/// The comments around an `@expect` stay with the declaration below it, in order. A `///`
/// at the end of its line documents nothing, so it becomes a `//`.
#[test]
fn comments_around_an_expect_are_kept() {
    for (declaration, marker) in ["one => 1", "class one => 1", "state: one = 1"]
        .into_iter()
        .flat_map(|declaration| [(declaration, "//"), (declaration, "///")])
    {
        let source = format!(
            "Actor subclass: C\n\n  // a\n  @expect type {marker} b\n  // c\n  {declaration}\n"
        );
        let (module, _) = parse(lex_with_eof(&source));
        assert_eq!(
            unparse_module(&module).trim_end().replace("C\n\n", "C\n"),
            format!("Actor subclass: C\n  // a\n  // b\n  // c\n  @expect type\n  {declaration}"),
        );
        let formatted = format_source(&source).unwrap_or_else(|error| panic!("{source}{error}"));
        assert!(formatted.contains("  // b\n"), "{formatted}");
    }
}

/// A `///` at the end of an `@expect` line, with or without a `.`, is no reason to refuse.
#[test]
fn a_doc_comment_behind_an_expect_is_formatted() {
    for expect in [
        "@expect type",
        "@expect type.",
        "@expect type, unused \"why\".",
    ] {
        for (before, after) in [("", "x := 1\n"), ("C >> one =>\n  ", "  self foo\n")] {
            let source = format!("{before}{expect} /// note\n{after}");
            let formatted = format_source(&source).unwrap_or_else(|e| panic!("{source}{e}"));
            assert!(formatted.contains("/// note"), "{formatted}");
        }
    }
}

/// A `///` behind code stays a `///`, also where it is printed on a line of its own.
#[test]
fn a_doc_comment_behind_other_code_is_formatted_as_it_is() {
    for source in [
        "x := 1 /// note\n",
        "x := #(1, 2) |> /// note\n  size\n",
        "m := #{#a => /// note\n  1}\n",
        "m := #{#a /// note\n  => 1}\n",
        "x := #(1 | /// note\n  y)\n",
        "x := [:a | /// note\n  a]\n",
        "@expect type\nx := 1 /// note\n",
        "@expect type. x := 1 /// note\n",
    ] {
        let formatted = format_source(source).unwrap_or_else(|error| panic!("{source}{error}"));
        assert!(formatted.contains("/// note"), "{formatted}");
        assert_eq!(unwritten_comments(source, &formatted), []);
    }
}

/// `format_source` checks that what it prints is the same program, so an `@expect` that
/// ends a body stays in that body when it is printed behind the header.
#[test]
fn an_expect_that_ends_a_body_is_formatted_as_part_of_it() {
    for source in [
        "C >> one =>\n  @expect type\n\nC >> two => 2\n",
        "C >> one => @expect type.\nC >> two => 2\n",
        "Object subclass: C\n\n  one =>\n    self two\n    @expect type\n\nC >> two => 2\n",
        "@expect type /// why\nC >> two => 2\n",
    ] {
        let formatted = format_source(source).unwrap_or_else(|error| panic!("{source}{error}"));
        let (module, _) = parse(lex_with_eof(&formatted));
        let two = module.method_definitions.last().unwrap();
        assert_eq!(
            two.method.expect.is_some(),
            source.starts_with('@'),
            "{formatted}"
        );
    }
}

/// An `@expect` above `C >> one` belongs to that method, wherever it stands in the file.
#[test]
fn an_expect_above_a_method_outside_its_class_belongs_to_it() {
    for before in [
        "",
        "Object subclass: C\n\n  two => 2\n\n",
        "Object subclass: C\n\n",
        "Object subclass: C\n\nC >> two => 2\n\n",
    ] {
        for header in ["C >> one", "C class >> one"] {
            let source =
                format!("{before}// a\n\n/// Doc.\n@expect type, unused \"why\"\n{header} => 1\n");
            let (module, diagnostics) = parse(lex_with_eof(&source));
            assert!(diagnostics.is_empty(), "{source}{diagnostics:?}");
            assert!(module.expressions.is_empty(), "{source}");
            let one = &module.method_definitions.last().unwrap();
            assert!(one.method.expect.is_some(), "{source}");
            assert_eq!(one.method.doc_comment.as_deref(), Some("Doc."), "{source}");
            assert_eq!(unparse_module(&module).trim_end(), source.trim_end());
        }
    }
}
