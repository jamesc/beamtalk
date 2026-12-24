// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Splits a text typed to be run into the statements it is made of, for a
//! surface that runs them one after the other and shows what each answered.

use crate::ast::{Expression, Module};
use crate::semantic_analysis::block_facts::first_repl_eval_return_statement;
use crate::source_analysis::{Severity, lex_with_eof, parse};

/// The parts of `source` to evaluate one after the other, in order.
///
/// Evaluating them in one session does what evaluating `source` does, except
/// that what comes before a failing part has run. A part keeps the comments
/// written before it and those on its last line. These stay in one part:
///
/// - a text that does not parse, so that nothing of it runs;
/// - a class with the definitions before it, and any other text with a definition
///   that is not only followed by what runs after it;
/// - `@expect` and the statement it is about;
/// - everything from a statement with a `^` that ends the evaluation, which
///   skips what follows it.
///
/// Leaving out nothing but blank space between them, the parts are `source`.
#[must_use]
pub fn statement_texts(source: &str) -> Vec<&str> {
    let (module, diagnostics) = parse(lex_with_eof(source));
    let has_mistake = diagnostics.iter().any(|d| d.severity == Severity::Error);
    let definitions_end = match definitions(&module) {
        Definitions::None if !has_mistake => None,
        Definitions::ClassFirst(end) if !has_mistake => Some(end),
        _ => return vec![source.trim()],
    };

    // As the evaluation itself sees them, where a `^` belongs to a statement.
    let expressions: Vec<Expression> = crate::ast::normalize::normalised(&module)
        .expressions
        .iter()
        .map(|statement| statement.expression.clone())
        .collect();
    let last = first_repl_eval_return_statement(&expressions).unwrap_or(expressions.len());

    // Between two parts: the rest of the first one's last line, its period and a
    // comment, goes with it.
    let cut = |end: usize, start: usize| {
        let between = source.get(end..start).unwrap_or("");
        between.find('\n').map_or(start, |line_end| end + line_end)
    };
    let start_of = |expression: &Expression| expression.span().start() as usize;

    let mut parts = Vec::new();
    let mut from = 0;
    if let (Some(end), Some(first)) = (definitions_end, module.expressions.first()) {
        let at = cut(end, start_of(&first.expression));
        parts.push(source[from..at].trim());
        from = at;
    }
    for (index, pair) in module.expressions.windows(2).enumerate() {
        let [statement, next] = pair else { continue };
        let is_expect = matches!(statement.expression, Expression::ExpectDirective { .. });
        if is_expect || index >= last {
            continue;
        }
        let at = cut(
            statement.expression.span().end() as usize,
            start_of(&next.expression),
        );
        parts.push(source[from..at].trim());
        from = at;
    }
    parts.push(source[from..].trim());
    parts
}

/// What a text defines, as far as splitting it goes.
enum Definitions {
    None,
    /// At least one class, and every definition ends before the first expression,
    /// at this offset: the expressions run after it.
    ClassFirst(usize),
    Other,
}

fn definitions(module: &Module) -> Definitions {
    if module.classes.is_empty()
        && module.method_definitions.is_empty()
        && module.protocols.is_empty()
        && module.type_aliases.is_empty()
        && module.native_declarations.is_empty()
    {
        return Definitions::None;
    }
    if module.classes.is_empty()
        || !module.type_aliases.is_empty()
        || !module.native_declarations.is_empty()
    {
        return Definitions::Other;
    }
    let methods = module
        .classes
        .iter()
        .flat_map(|class| class.methods.iter().chain(&class.class_methods));
    let end = (module.classes.iter().map(|class| class.span))
        .chain(methods.map(|method| method.span))
        .chain(module.method_definitions.iter().map(|method| method.span))
        .chain(module.protocols.iter().map(|protocol| protocol.span))
        .map(|span| span.end())
        .max()
        .unwrap_or(0);
    match module.expressions.first() {
        Some(first) if first.expression.span().start() >= end => {
            Definitions::ClassFirst(end as usize)
        }
        _ => Definitions::Other,
    }
}

#[cfg(test)]
mod tests {
    use super::statement_texts;

    #[test]
    fn each_statement_is_a_part_with_its_comments() {
        let source = "// An account\nacct := Account spawn\nacct deposit: 500 // => 500\n\n\
                      // Too much\nacct\n  withdraw: 9999\n";
        assert_eq!(
            statement_texts(source),
            [
                "// An account\nacct := Account spawn",
                "acct deposit: 500 // => 500",
                "// Too much\nacct\n  withdraw: 9999",
            ]
        );
    }

    #[test]
    fn statements_on_one_line_are_parts_too() {
        assert_eq!(
            statement_texts("a := 1. (a + 2) * 3. \"é. b\" size"),
            ["a := 1.", "(a + 2) * 3.", "\"é. b\" size"]
        );
    }

    #[test]
    fn what_is_inside_a_statement_does_not_split_it() {
        for source in [
            "#(1, 2) do: [:x |\n  Transcript show: x\n  x + 1\n]",
            "Set new\n  add: 1;\n  add: 2;\n  yourself",
            "",
            "// nothing",
        ] {
            assert_eq!(statement_texts(source), [source]);
        }
    }

    #[test]
    fn a_text_with_a_mistake_or_a_definition_stays_whole() {
        for source in [
            "a := 1\nb := (a +",
            "Object subclass: Foo\n  bar => 1",
            "1\nObject subclass: Foo\n  bar => 1",
            "type Name = String\nObject subclass: Foo\n  bar => 1\n\nFoo new",
            "Foo >> bar => 1",
        ] {
            assert_eq!(statement_texts(source), [source]);
        }
    }

    #[test]
    fn a_class_and_what_follows_it_are_parts() {
        assert_eq!(
            statement_texts(
                "/// A foo.\nObject subclass: Foo\n  bar => 1\n\n  baz =>\n    self bar // one\n\n\
                 // Try it\nf := Foo new\nf baz"
            ),
            [
                "/// A foo.\nObject subclass: Foo\n  bar => 1\n\n  baz =>\n    self bar // one",
                "// Try it\nf := Foo new",
                "f baz"
            ]
        );
    }

    #[test]
    fn expect_stays_with_its_statement() {
        assert_eq!(
            statement_texts("a := 1\n@expect dnu\na foo\na"),
            ["a := 1", "@expect dnu\na foo", "a"]
        );
    }

    #[test]
    fn what_a_return_may_skip_stays_with_it() {
        assert_eq!(
            statement_texts("a := 1\na > 0 ifTrue: [^a]\nb := 2\nb"),
            ["a := 1", "a > 0 ifTrue: [^a]\nb := 2\nb"]
        );
        assert_eq!(statement_texts("^1\n2"), ["^1\n2"]);
    }
}
