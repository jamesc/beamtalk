// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6318 (ADR 0161 step 4j): every class-reference expression infers the
//! metatype `Meta{C}`, so the `Class` shortcut (any known class is an instance
//! of `Class`) has nothing left to excuse. Proven over the stdlib and
//! `examples/` corpus before the shortcut is deleted.

use super::common::*;
use crate::ast::Expression;
use crate::ast_walker::{for_each_root_expr, walk_expression};
use crate::source_analysis::corpus_test_support::{corpus_files, corpus_present, read_corpus_file};
use crate::source_analysis::{lex_with_eof, parse};

/// A class reference is `Meta{C}`, or `Dynamic` for a package-qualified
/// reference to a class the hierarchy cannot describe (ADR 0127 §3). Anything
/// else (a `Known` instance type) would need the shortcut. A reference the
/// checker never infers as an expression (the receiver of a `state:` default
/// such as `Set new`, a protocol-provided method body) has no type to be
/// wrong: no rule reads one.
#[test]
fn every_class_reference_in_the_corpus_infers_meta() {
    if !corpus_present() {
        return;
    }
    let mut seen = 0usize;
    let mut offenders = Vec::new();
    for path in corpus_files() {
        let source = read_corpus_file(&path);
        let (module, _) = parse(lex_with_eof(&source));
        let result = crate::semantic_analysis::analyse(&module).result;
        for_each_root_expr(&module, |root| {
            walk_expression(root, &mut |expr| {
                if let Expression::ClassReference { name, .. } = expr {
                    seen += 1;
                    match result.type_map.get(expr.span()) {
                        None | Some(InferredType::Meta { .. } | InferredType::Dynamic(_)) => {}
                        Some(other) => offenders.push(format!(
                            "{}: `{}` inferred {other:?}",
                            path.display(),
                            name.name
                        )),
                    }
                }
            });
        });
    }
    assert!(
        seen > 500,
        "the corpus walk found only {seen} class references"
    );
    assert!(
        offenders.is_empty(),
        "{} class reference(s) do not infer Meta:\n{}",
        offenders.len(),
        offenders
            .iter()
            .take(20)
            .cloned()
            .collect::<Vec<_>>()
            .join("\n")
    );
}

fn type_messages(source: &str) -> Vec<String> {
    let module = super::common::parse_ok(source);
    crate::semantic_analysis::analyse(&module)
        .result
        .diagnostics
        .into_iter()
        .filter(|d| {
            matches!(
                d.category,
                Some(crate::source_analysis::DiagnosticCategory::Type)
            )
        })
        .map(|d| d.message.to_string())
        .collect()
}

/// A bare `self` in a class method is the class object, so it is a `Class`
/// wherever one is declared: a return, a union return, a typed local and an
/// argument (BT-6318 review: the Class shortcut used to accept the instance).
#[test]
fn class_method_self_is_a_class() {
    let msgs = type_messages(
        "Object subclass: Foo\n  \
           class current -> Class => self\n  \
           class maybe: flag :: Boolean -> Class | Nil => flag ifTrue: [self] ifFalse: [nil]\n  \
           class held -> Class =>\n    \
             k :: Class := self\n    \
             k\n  \
           class take: c :: Class => c\n  \
           class pass => self take: self\n",
    );
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

/// An instance `self` in an instance method is still not a `Class`.
#[test]
fn instance_method_self_is_not_a_class() {
    let msgs = type_messages(
        "Object subclass: Foo\n  \
           me -> Class => self\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
}

/// The same holds in a generic class, whose `self` is seeded with its type
/// parameters, and for a `Self`-returning send on `self` (BT-6318 review).
#[test]
fn class_method_self_is_a_class_in_a_generic_class_and_through_yourself() {
    let msgs = type_messages(
        "Object subclass: Box(T)\n  \
           class current -> Class => self\n  \
           class held -> Class =>\n    \
             k :: Class := self\n    \
             k\n  \
           class same -> Class => self yourself\n  \
           class sameLocal -> Class =>\n    \
             k :: Class := self yourself\n    \
             k\n",
    );
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}
