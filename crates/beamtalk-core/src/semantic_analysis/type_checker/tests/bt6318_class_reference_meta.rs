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

fn type_at_marker<'a>(
    source: &str,
    result: &'a crate::semantic_analysis::AnalysisResult,
    marker: &str,
    nth: usize,
) -> &'a InferredType {
    let start = source
        .match_indices(marker)
        .nth(nth)
        .unwrap_or_else(|| panic!("no {nth}th {marker:?}"))
        .0;
    let span = crate::source_analysis::Span::new(
        u32::try_from(start).unwrap(),
        u32::try_from(start + marker.len()).unwrap(),
    );
    result
        .type_map
        .get(span)
        .unwrap_or_else(|| panic!("no recorded type at {marker:?} #{nth}"))
}

/// The type recorded for a class-method `self` depends on its use: `Meta` as a
/// value, the instance type (with the class's type parameters) as a send
/// receiver, because codegen, xref and the LSP read the receiver span
/// (BT-6318 review).
#[test]
fn class_method_self_records_meta_as_a_value_and_the_instance_as_a_receiver() {
    let source =
        "Object subclass: Box(T)\n  class current -> Class => self\n  class make => self new\n";
    let module = super::common::parse_ok(source);
    let result = crate::semantic_analysis::analyse(&module).result;
    // `self` of `class current` is the value; `self` of `self new` the receiver.
    assert!(
        matches!(
            type_at_marker(source, &result, "self", 0),
            InferredType::Meta { class_name, .. } if class_name == "Box"
        ),
        "value self: {:?}",
        type_at_marker(source, &result, "self", 0)
    );
    assert!(
        matches!(
            type_at_marker(source, &result, "self", 1),
            InferredType::Known { class_name, type_args, .. }
                if class_name == "Box" && type_args.len() == 1
        ),
        "receiver self: {:?}",
        type_at_marker(source, &result, "self", 1)
    );
}

/// A class-side send through a local bound to `self` resolves like the send on
/// `self` itself (no `does not understand`, no type warning).
#[test]
fn a_send_through_a_local_bound_to_class_method_self_is_accepted() {
    let msgs = type_messages(
        "Object subclass: Foo\n  \
           class helper -> Integer => 1\n  \
           class direct -> Integer => self helper\n  \
           class viaLocal -> Integer =>\n    \
             k := self\n    \
             k helper\n",
    );
    assert!(msgs.is_empty(), "got: {msgs:#?}");
}

/// A class whose superclass is in another file cannot be shown to miss a
/// class-object parameter, but an instance parameter (`Integer`) can never take a
/// class object, whatever the unknown parent is (phase 6 review nit).
#[test]
fn an_unknown_parent_excuses_a_class_object_parameter_only() {
    let msgs = type_messages(
        "Protocol define: Pingable\n  ping -> Integer\n\n\
         OtherFile subclass: Child\n  \
           ping => 1\n\
         OtherFile subclass: Silent\n  \
           other => 1\n\
         Object subclass: Probe\n  \
           takeProto: p :: Pingable | Nil => p\n  \
           okProto => self takeProto: Silent\n  \
           takeBare: p :: Pingable => p\n  \
           okBare => self takeBare: Silent\n  \
           okViaLocal =>\n    \
             k := Silent\n    \
             self takeBare: k\n  \
           takeClass: c :: Class => c\n  \
           takeMeta: c :: Child class => c\n  \
           takeInt: i :: Integer => i\n  \
           okClass => self takeClass: Child\n  \
           okMeta => self takeMeta: Child\n  \
           bad => self takeInt: Child\n",
    );
    assert_eq!(msgs.len(), 1, "got: {msgs:#?}");
    assert!(msgs[0].contains("takeInt:"), "got: {msgs:#?}");
}

/// The negative control: a class whose chain is fully known and lacks the
/// protocol's selector still warns, so the excuse comes from the unknown parent,
/// not from the protocol alone.
#[test]
fn a_protocol_alone_does_not_excuse_a_class_with_a_known_chain() {
    let msgs = type_messages(
        "Protocol define: Pingable\n  ping -> Integer\n\n\
         Object subclass: Silent\n  \
           other => 1\n\
         Object subclass: Probe\n  \
           takeBare: p :: Pingable => p\n  \
           bad => self takeBare: Silent\n",
    );
    assert!(
        msgs.iter()
            .any(|m| m.contains("takeBare:") || m.contains("conform")),
        "got: {msgs:#?}"
    );
}
