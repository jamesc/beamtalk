// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6640, BT-6664: marks sends of a Block-intrinsic selector whose receiver
//! is not statically known to be a `Block`.
//!
//! `on:do:`, `ensure:`, `whileTrue:` and `whileFalse:` are the Block
//! exception and loop intrinsics, but a user class may define a method with
//! the same selector (`Registry>>on:do:`). The classifiers that decide how a
//! statement is threaded (`classify_dispatch`, `local_threading_construct`,
//! the block-mutation analysis, the local-threading validator) are type-free
//! and go by selector, so the decision is made **once**, here, after type
//! checking, and recorded on the send's selector
//! ([`BlockReceiver`]). No reader re-derives it from a type:
//!
//! - A receiver that can **never** be a Block: every reader asks
//!   [`MessageSelector::is_ordinary_send`] and treats the send as the plain
//!   message send it is.
//! - A receiver that **may or may not** be a Block (untyped, `Object`): the
//!   classifiers treat the send as the intrinsic, and codegen asks
//!   [`MessageSelector::needs_block_guard`] and tests the receiver at run
//!   time, sending the ordinary message to one that is not a Block.
//! - A block literal or a `Block`-typed receiver is left unmarked.

use super::class_hierarchy::ClassHierarchy;
use super::protocol_registry::ProtocolRegistry;
use super::type_checker::{InferredType, TypeMap, TypeProvenance};
use crate::ast::normalize::for_each_root_mut;
use crate::ast::{BlockReceiver, Expression, MessageSelector, Module, WellKnownSelector};
use crate::ast_walker::walk_expression_mut;

/// Records on every Block-intrinsic send in `module` whether its receiver is
/// a `Block`, can never be one, or may be either ([`BlockReceiver`]).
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
            if is_block_intrinsic_selector(selector) {
                selector.set_block_receiver(classify_receiver(
                    receiver, type_map, hierarchy, protocols,
                ));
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
    let mut marked = std::collections::HashMap::new();
    for stmt in &analysed.expressions {
        crate::ast_walker::walk_expression(&stmt.expression, &mut |e| {
            if let Expression::MessageSend { selector, span, .. } = e
                && selector.block_receiver() != BlockReceiver::Assumed
            {
                marked.insert(*span, selector.block_receiver());
            }
        });
    }
    if marked.is_empty() {
        return;
    }
    for expression in expressions {
        walk_expression_mut(expression, &mut |e| {
            if let Expression::MessageSend { selector, span, .. } = e
                && is_block_intrinsic_selector(selector)
                && let Some(fact) = marked.get(span)
            {
                selector.set_block_receiver(*fact);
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

/// What `receiver`'s static type says of it. A block literal, and a trusted
/// static class `Block`, is a block. A class object, and a trusted, known,
/// non-protocol class that is neither `Block` nor an ancestor of it, is never
/// one. Anything else (untyped or untrusted, `Object`, a protocol, a union)
/// may be either.
fn classify_receiver(
    receiver: &Expression,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
    protocols: &ProtocolRegistry,
) -> BlockReceiver {
    if matches!(receiver, Expression::Block(_)) {
        return BlockReceiver::Assumed;
    }
    let ty = type_map.get(receiver.span());
    if matches!(ty, Some(InferredType::Meta { provenance, .. }) if is_trusted(provenance)) {
        return BlockReceiver::Never;
    }
    let Some((class, _)) = ty
        .and_then(InferredType::instance_class)
        .filter(|(_, provenance)| is_trusted(provenance))
    else {
        return BlockReceiver::Unknown;
    };
    let class = class.as_str();
    if class == "Block" {
        BlockReceiver::Assumed
    } else if hierarchy.has_class(class)
        && !protocols.has_protocol(class)
        && !hierarchy.is_protocol_class(class)
        && !hierarchy.is_subclass_of("Block", class)
    {
        BlockReceiver::Never
    } else {
        BlockReceiver::Unknown
    }
}

/// Same trust rule as the typed-send path: `Extracted` (-spec derived) types
/// are not trusted.
fn is_trusted(provenance: &TypeProvenance) -> bool {
    matches!(
        provenance,
        TypeProvenance::Declared(_)
            | TypeProvenance::Inferred(_)
            | TypeProvenance::Substituted(_)
            | TypeProvenance::Aliased { .. }
    )
}

#[cfg(test)]
mod tests {
    use crate::ast::{BlockReceiver, Expression, Module};
    use crate::ast_walker::walk_expression;
    use crate::semantic_analysis::{AnalysisContext, analyse_full};
    use crate::test_helpers::test_support::parse_ok;

    /// `is_ordinary_send` of every send of `selector` in the analysed module.
    fn flags(src: &str, selector: &str) -> Vec<bool> {
        facts(src, selector)
            .into_iter()
            .map(|fact| fact == BlockReceiver::Never)
            .collect()
    }

    /// The receiver fact of every send of `selector` in the analysed module.
    fn facts(src: &str, selector: &str) -> Vec<BlockReceiver> {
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
                            found.push(s.block_receiver());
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
    fn a_receiver_that_may_or_may_not_be_a_block_needs_the_guard() {
        // `Object` may hold a block; an untyped receiver may hold anything.
        for param in ["r", "r :: Object", "r :: Block(Integer) | Integer"] {
            for (call, sel) in [
                ("r on: 1 do: [:k | k]", "on:do:"),
                ("r ensure: [1]", "ensure:"),
                ("r whileTrue: [1]", "whileTrue:"),
                ("r whileFalse: [1]", "whileFalse:"),
            ] {
                let src = format!("{REG}  probe: {param} =>\n    {call}\n");
                assert_eq!(
                    facts(&src, sel),
                    [BlockReceiver::Unknown],
                    "{param}: {call}"
                );
            }
        }
    }

    #[test]
    fn a_receiver_known_to_be_a_block_needs_no_guard() {
        for (param, call) in [
            ("r", "[1] ensure: [2]"),
            ("r :: Block(Integer)", "r ensure: [2]"),
        ] {
            let src = format!("{REG}  probe: {param} =>\n    {call}\n");
            assert_eq!(facts(&src, "ensure:"), [BlockReceiver::Assumed], "{call}");
        }
    }

    #[test]
    fn a_class_object_is_never_a_block() {
        let src = probe("    Reg ensure: [1]");
        assert_eq!(facts(&src, "ensure:"), [BlockReceiver::Never]);
        let src = format!("{REG}  class viaSelf => self ensure: [1]\n");
        assert_eq!(facts(&src, "ensure:"), [BlockReceiver::Never]);
    }

    #[test]
    fn copy_marks_to_copies_the_guard_mark() {
        let written = parse_ok("r := nil\ns ensure: [1]\n");
        let analysed = analyse_full(&written, AnalysisContext::default());
        let mut target: Vec<Expression> = written
            .expressions
            .iter()
            .map(|s| s.expression.clone())
            .collect();
        super::copy_marks_to(&analysed.module, &mut target);
        assert!(matches!(
            target.last(),
            Some(Expression::MessageSend { selector, .. }) if selector.needs_block_guard()
        ));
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
