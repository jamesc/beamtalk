// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `fmt` keeps an `@expect` where it is written (BT-7123).

use super::super::format_source;
use crate::source_analysis::{Severity, lex_with_eof, parse};

/// Formats `source`, and checks that the result keeps the program and is stable.
fn formatted(source: &str) -> String {
    let once = format_source(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
    let twice = format_source(&once).unwrap_or_else(|e| panic!("{e}\n{once}"));
    assert_eq!(once, twice, "not stable for\n{source}");
    once
}

#[test]
fn expect_above_a_top_level_definition_stays_above_it() {
    for definition in [
        "Object subclass: D\n\n  b => 2\n",
        "sealed Object subclass: D\n",
        "Protocol define: R\n  two -> Integer\n",
        "type Num = Integer\n",
    ] {
        for above in ["", "type Id = Integer\n\n", "x := 1\n\n"] {
            let source = format!("{above}@expect type\n{definition}");
            assert_eq!(formatted(&source), source);
        }
    }
}

/// Behind a `.`, or indented deeper than the method, the directive is a
/// statement: it must not become the method's own.
#[test]
fn statement_expect_above_a_standalone_method_stays_a_statement() {
    for source in [
        "@expect type. // c\nFoo >> b => 1\n",
        "x := 1\n@expect type.\nFoo >> b => 1\n",
        "x := 1\n  @expect type\nFoo >> b => 1\n",
    ] {
        let (module, _) = parse(lex_with_eof(&formatted(source)));
        assert_eq!(module.method_definitions[0].method.expect, None, "{source}");
    }
}

#[test]
fn expect_above_a_uses_line_is_kept() {
    for above in ["", "  // c\n", "  /// d\n"] {
        let source = format!("Object subclass: A\n{above}  @expect type\n  uses: P\n  a => 1\n");
        let out = formatted(&source);
        assert!(out.contains("  @expect type\n  uses: P\n"), "{out}");
        let (module, diagnostics) = parse(lex_with_eof(&out));
        assert!(
            diagnostics.iter().all(|d| d.severity != Severity::Error),
            "{diagnostics:?}"
        );
        assert!(module.classes[0].uses[0].expect.is_some());
    }
}

#[test]
fn doc_block_above_an_expect_is_kept_beside_the_declarations_own() {
    for member in ["b => 2", "state: x = 1"] {
        let source = format!("Object subclass: A\n  /// a\n  @expect type\n  /// b\n  {member}\n");
        let out = formatted(&source);
        assert!(out.contains("/// a\n\n  /// b\n  @expect type\n"), "{out}");
    }
    formatted("/// a\n@expect type\n/// b\nFoo >> c => 2\n");
}

#[test]
fn a_method_named_uses_under_an_expect_keeps_its_doc_comment() {
    let source = "Object subclass: A\n  /// d\n  @expect type\n  uses: x => 1\n";
    let out = formatted(source);
    let (module, _) = parse(lex_with_eof(&out));
    assert_eq!(
        module.classes[0].methods[0].doc_comment.as_deref(),
        Some("d")
    );
}

#[test]
fn a_blank_last_line_of_a_doc_block_is_kept() {
    for source in [
        // Above an `@expect`, beside the declaration's own block.
        "Object subclass: A\n  /// a\n  ///\n  @expect type\n  /// b\n  b => 2\n",
        // The declaration's own block.
        "Object subclass: A\n  /// a\n  ///\n  @expect type\n  b => 2\n",
        "Object subclass: A\n  /// a\n  ///\n  b => 2\n",
        "Object subclass: A\n  ///\n  state: x = 1\n",
        "/// a\n///\nObject subclass: A\n  b => 2\n",
        "/// a\n///\nProtocol define: P\n  b -> Integer\n",
        "/// a\n///\ntype Num = Integer\n",
        "/// a\n///\nFoo >> b => 2\n",
    ] {
        let out = formatted(source);
        assert!(out.contains("///\n"), "{out}");
    }
}
