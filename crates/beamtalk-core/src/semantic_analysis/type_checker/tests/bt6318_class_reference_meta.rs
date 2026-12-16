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
