// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6640: marks sends of a Block-intrinsic selector whose receiver is
//! statically known not to be a `Block`.
//!
//! `on:do:`, `ensure:`, `whileTrue:` and `whileFalse:` are the Block
//! exception and loop intrinsics, but a user class may define a method with
//! the same selector (`Registry>>on:do:`). The classifiers that decide how a
//! statement is threaded (`classify_dispatch`, `local_threading_construct`,
//! the block-mutation analysis, the local-threading validator) are type-free
//! and go by selector, so the decision is made **once**, here, after type
//! checking, and recorded on the send's selector
//! ([`KeywordPart::receiver_not_block`](crate::ast::KeywordPart)). Every
//! reader asks [`MessageSelector::is_ordinary_send`] and treats the send as
//! the plain message send it is; none re-derives it from a type.
//!
//! Untyped receivers are deliberately left alone (BT-6664): the intrinsic
//! still applies to them, as before.

use super::class_hierarchy::ClassHierarchy;
use super::protocol_registry::ProtocolRegistry;
use super::type_checker::{TypeMap, TypeProvenance};
use crate::ast::normalize::for_each_root_mut;
use crate::ast::{Expression, MessageSelector, Module, WellKnownSelector};
use crate::ast_walker::walk_expression_mut;

/// Sets [`MessageSelector::is_ordinary_send`] on every Block-intrinsic send
/// in `module` whose receiver's trusted static class can never be a `Block`.
pub(crate) fn mark_ordinary_block_sends(
    module: &mut Module,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
) {
    for_each_root_mut(module, &mut |_scope, root| {
        walk_expression_mut(root, &mut |expr| {
            let Expression::MessageSend {
                receiver, selector, ..
            } = expr
            else {
                return;
            };
            if !is_block_intrinsic_selector(selector)
                || !receiver_is_never_a_block(receiver, type_map, hierarchy, protocols)
            {
                return;
            }
            if let MessageSelector::Keyword(parts) = selector
                && let Some(first) = parts.first_mut()
            {
                first.receiver_not_block = true;
            }
        });
    });
}

/// Copies the marks [`mark_ordinary_block_sends`] made on `analysed`'s
/// top-level expressions onto `expressions`, the same statements as written,
/// matching sends by span.
///
/// For the REPL, which compiles the written statements (so the record of
/// removed operand parentheses it builds, and the method source it reflects,
/// stay as written) yet must lower a send the way a compiled file does.
pub fn copy_marks_to(analysed: &Module, expressions: &mut [Expression]) {
    let mut marked = std::collections::HashSet::new();
    for stmt in &analysed.expressions {
        crate::ast_walker::walk_expression(&stmt.expression, &mut |e| {
            if let Expression::MessageSend { selector, span, .. } = e
                && selector.is_ordinary_send()
            {
                marked.insert(*span);
            }
        });
    }
    if marked.is_empty() {
        return;
    }
    for expression in expressions {
        walk_expression_mut(expression, &mut |e| {
            if let Expression::MessageSend { selector, span, .. } = e
                && marked.contains(span)
                && let MessageSelector::Keyword(parts) = selector
                && let Some(first) = parts.first_mut()
            {
                first.receiver_not_block = true;
            }
        });
    }
}

fn is_block_intrinsic_selector(selector: &MessageSelector) -> bool {
    matches!(
        selector.well_known(),
        Some(
            WellKnownSelector::OnDo
                | WellKnownSelector::Ensure
                | WellKnownSelector::WhileTrue
                | WellKnownSelector::WhileFalse
        )
    )
}

/// Whether `receiver`'s trusted static class is a known, non-protocol class
/// that is neither `Block` nor an ancestor of it (`Object` may hold a block).
/// A block literal is a block; an untyped or untrusted type stays unknown.
fn receiver_is_never_a_block(
    receiver: &Expression,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
) -> bool {
    if matches!(receiver, Expression::Block(_)) {
        return false;
    }
    let Some((class, provenance)) = type_map
        .get(receiver.span())
        .and_then(|ty| ty.instance_class())
    else {
        return false;
    };
    // Same trust rule as the typed-send path: `Extracted` (-spec derived)
    // types are not trusted.
    if !matches!(
        provenance,
        TypeProvenance::Declared(_)
            | TypeProvenance::Inferred(_)
            | TypeProvenance::Substituted(_)
            | TypeProvenance::Aliased { .. }
    ) {
        return false;
    }
    let class = class.as_str();
    hierarchy.has_class(class)
        && !protocols.has_protocol(class)
        && !hierarchy.is_protocol_class(class)
        && !hierarchy.is_subclass_of("Block", class)
}

#[cfg(test)]
mod tests {
    use crate::ast::{Expression, Module};
    use crate::ast_walker::walk_expression;
    use crate::semantic_analysis::{AnalysisContext, analyse_full};
    use crate::test_helpers::test_support::parse_ok;

    /// `is_ordinary_send` of every send of `selector` in the analysed module.
    fn flags(src: &str, selector: &str) -> Vec<bool> {
        let analysed = analyse_full(&parse_ok(src), AnalysisContext::default());
        let module: &Module = &analysed.module;
        let mut found = Vec::new();
        for class in &module.classes {
            for method in class.methods.iter().chain(&class.class_methods) {
                for stmt in &method.body {
                    walk_expression(&stmt.expression, &mut |e| {
                        if let Expression::MessageSend { selector: s, .. } = e
                            && s.name() == selector
                        {
                            found.push(s.is_ordinary_send());
                        }
                    });
                }
            }
        }
        found
    }

    const REG: &str = "Actor subclass: Reg\n  on: k :: Integer do: b :: Block(Integer, Integer) -> Integer => b value: k\n  ensure: b :: Block(Integer) -> Integer => b value\n  whileTrue: b :: Block(Integer) -> Integer => b value\n  whileFalse: b :: Block(Integer) -> Integer => b value\n";

    fn probe(body: &str) -> String {
        format!("{REG}  probe: r :: Reg -> Integer =>\n{body}\n")
    }

    #[test]
    fn a_user_class_receiver_marks_every_block_intrinsic_selector() {
        for (call, sel) in [
            ("r on: 1 do: [:k | k]", "on:do:"),
            ("r ensure: [1]", "ensure:"),
            ("r whileTrue: [1]", "whileTrue:"),
            ("r whileFalse: [1]", "whileFalse:"),
        ] {
            assert_eq!(flags(&probe(&format!("    {call}")), sel), [true], "{call}");
        }
    }

    #[test]
    fn a_block_literal_receiver_is_never_marked() {
        let src = probe("    [1] ensure: [2]");
        assert_eq!(flags(&src, "ensure:"), [false]);
        let src = probe("    [1 / 0] on: Error do: [:e | 0]");
        assert_eq!(flags(&src, "on:do:"), [false]);
    }

    #[test]
    fn a_block_typed_receiver_is_never_marked() {
        let src = probe("    b := [1]\n    b ensure: [2]");
        assert_eq!(flags(&src, "ensure:"), [false]);
    }

    #[test]
    fn an_ancestor_of_block_typed_receiver_is_not_marked() {
        // `Object` may hold a block.
        let src = format!("{REG}  probe: r :: Object =>\n    r ensure: [1]\n");
        assert_eq!(flags(&src, "ensure:"), [false]);
    }

    #[test]
    fn an_untyped_receiver_is_not_marked() {
        // BT-6664: untyped receivers keep the intrinsic.
        let src = format!("{REG}  probe: r =>\n    r ensure: [1]\n");
        assert_eq!(flags(&src, "ensure:"), [false]);
    }

    #[test]
    fn copy_marks_to_marks_the_written_statements_by_span() {
        let src = format!("{REG}\nr := Reg spawn\nr ensure: [1]\n");
        let written = parse_ok(&src);
        let analysed = analyse_full(&written, AnalysisContext::default());
        let mut target: Vec<Expression> = written
            .expressions
            .iter()
            .map(|s| s.expression.clone())
            .collect();
        assert!(
            !is_marked(target.last().expect("a statement")),
            "the written tree is unmarked"
        );
        super::copy_marks_to(&analysed.module, &mut target);
        assert!(is_marked(target.last().expect("a statement")));
    }

    fn is_marked(expr: &Expression) -> bool {
        matches!(
            expr,
            Expression::MessageSend { selector, .. } if selector.is_ordinary_send()
        )
    }

    #[test]
    fn self_in_the_defining_class_is_marked() {
        let src = format!("{REG}  viaSelf -> Integer => self ensure: [1]\n");
        assert_eq!(flags(&src, "ensure:"), [true]);
    }
}
