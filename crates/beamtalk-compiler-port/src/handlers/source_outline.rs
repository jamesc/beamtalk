// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `outline_source` request handler.

use std::collections::BTreeSet;

use beamtalk_core::ast::{ClassDefinition, MethodDefinition};
use beamtalk_core::method_source_walker::{
    find_all_references_in_source, find_all_sends_in_source,
};
use beamtalk_core::source_analysis::{Severity, definition_span, lex_with_eof, parse};
use beamtalk_etf::{atom, binary_from_str as binary, int_term, map_get, term_to_string};
use eetf::{List, Map, Term};

use crate::respond::error_response;

/// Handle an `outline_source` request (BT-7374): what a file has, for the pages of an IDE about
/// classes that are not loaded. Nothing is compiled.
///
/// Request fields:
/// - `source` (binary): the text of a `.bt` file
///
/// Response: `#{status => ok, complete => Boolean, classes => [Class]}`. `complete` is false when
/// the file has an error, so that something may be missing. A class is `#{name, line, abstract,
/// definition, comment, methods, references}`, with `superclass` when it has one of this package or
/// the standard library (as `scan_source_dependencies`). `definition` is its text without the
/// methods, `comment` is empty without a doc comment, and `references` has the classes that its
/// methods name, sorted. A method is `#{selector, class_side, line, source, sends}`, where `source`
/// begins with its doc comment and `sends` are `#{selector, line}` as `find_all_sends_in_source`
/// counts them. Every line is one of the file.
pub(crate) fn handle_outline_source(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let (module, diagnostics) = parse(lex_with_eof(&source));
    let broken = diagnostics.iter().any(|d| d.severity == Severity::Error);
    let classes: Vec<Term> = module
        .classes
        .iter()
        .map(|class| class_term(class, &source))
        .collect();
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (
            atom("complete"),
            atom(if broken { "false" } else { "true" }),
        ),
        (atom("classes"), Term::from(List::from(classes))),
    ]))
}

fn class_term(class: &ClassDefinition, source: &str) -> Term {
    let mut references = BTreeSet::new();
    let methods: Vec<Term> = class
        .methods
        .iter()
        .map(|method| (method, false))
        .chain(class.class_methods.iter().map(|method| (method, true)))
        .map(|(method, class_side)| method_term(method, class_side, source, &mut references))
        .collect();
    let references: Vec<Term> = references.iter().map(|name| binary(name)).collect();
    let mut entries = vec![
        (atom("name"), binary(&class.name.name)),
        (atom("line"), line_term(class.span.line_number(source))),
        (
            atom("abstract"),
            atom(if class.is_abstract { "true" } else { "false" }),
        ),
        (atom("definition"), binary(header(class, source))),
        (
            atom("comment"),
            binary(class.doc_comment.as_deref().unwrap_or("")),
        ),
        (atom("methods"), Term::from(List::from(methods))),
        (atom("references"), Term::from(List::from(references))),
    ];
    if let (Some(superclass), None) = (&class.superclass, &class.superclass_package) {
        entries.push((atom("superclass"), binary(&superclass.name)));
    }
    Term::from(Map::from(
        entries
            .into_iter()
            .collect::<std::collections::HashMap<Term, Term>>(),
    ))
}

/// The class from its first line to its first method, or to its end.
fn header<'a>(class: &ClassDefinition, source: &'a str) -> &'a str {
    let start = class.span.start();
    let end = class
        .methods
        .iter()
        .chain(&class.class_methods)
        .map(|method| definition_span(source, method.span).start())
        .min()
        .unwrap_or_else(|| class.span.end());
    source
        .get(start as usize..end.max(start) as usize)
        .unwrap_or_default()
        .trim_end()
}

fn method_term(
    method: &MethodDefinition,
    class_side: bool,
    source: &str,
    references: &mut BTreeSet<String>,
) -> Term {
    let span = definition_span(source, method.span);
    let text = source
        .get(span.start() as usize..span.end() as usize)
        .unwrap_or_default();
    references.extend(
        find_all_references_in_source(text)
            .into_iter()
            .map(|hit| hit.class),
    );
    let first = span.line_number(source);
    let sends: Vec<Term> = find_all_sends_in_source(text)
        .iter()
        .map(|hit| {
            Term::from(Map::from([
                (atom("selector"), binary(&hit.selector)),
                (atom("line"), line_term(first + hit.line - 1)),
            ]))
        })
        .collect();
    Term::from(Map::from([
        (atom("selector"), binary(&method.selector.name())),
        (
            atom("class_side"),
            atom(if class_side { "true" } else { "false" }),
        ),
        (atom("line"), line_term(method.span.line_number(source))),
        (atom("source"), binary(text)),
        (atom("sends"), Term::from(List::from(sends))),
    ]))
}

fn line_term(line: u32) -> Term {
    int_term(i32::try_from(line).unwrap_or(i32::MAX))
}
