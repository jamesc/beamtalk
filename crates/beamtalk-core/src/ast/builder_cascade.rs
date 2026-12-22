// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Recognition of `ClassBuilder` construction cascades (ADR 0084).
//!
//! **DDD Context:** Compilation — AST
//!
//! Code generation lowers the method blocks of
//! `Object classBuilder name: #X; …; register` specially, and the type checker
//! must judge them by the same rule, so the rule lives here.

use super::{Block, CascadeMessage, Expression, KeywordPart, Literal, MessageSelector};
use crate::source_analysis::{Span, is_binary_selector};

impl MessageSelector {
    /// Parses a selector symbol's text into a [`MessageSelector`].
    ///
    /// Returns `None` for malformed selectors (e.g. `at:put` — an interior
    /// colon without a trailing one).
    #[must_use]
    pub fn from_symbol(sym: &str) -> Option<Self> {
        if sym.is_empty() {
            return None;
        }
        if sym.contains(':') {
            if !sym.ends_with(':') {
                return None;
            }
            let parts: Vec<KeywordPart> = sym
                .split_inclusive(':')
                .map(|part| KeywordPart::new(part, Span::new(0, 0)))
                .collect();
            Some(Self::Keyword(parts))
        } else if is_binary_selector(sym) {
            Some(Self::Binary(sym.into()))
        } else {
            Some(Self::Unary(sym.into()))
        }
    }
}

/// What a `ClassBuilder` construction cascade ending in `register` says about
/// the class it builds.
#[derive(Debug)]
pub struct BuilderCascade<'a> {
    /// From the effective `name:` setter, when that is a symbol literal.
    pub class_name: Option<String>,
    /// Whether it has a `classMethods:` or `addClassMethod:body:` setter.
    pub has_class_methods: bool,
    /// The block literals of its `methods:` maps and `addMethod:body:` setters
    /// whose parameter count fits their selector (the receiver plus one per
    /// argument).
    pub instance_method_blocks: Vec<&'a Block>,
    /// The block literals of its `classMethods:` maps and
    /// `addClassMethod:body:` setters that fit their selector, as
    /// `instance_method_blocks` do.
    pub class_method_blocks: Vec<&'a Block>,
}

impl<'a> BuilderCascade<'a> {
    /// Reads the cascade `receiver; messages…`; `None` unless it starts at a
    /// `ClassBuilder` construction and ends in `register`.
    #[must_use]
    pub fn read(receiver: &'a Expression, messages: &'a [CascadeMessage]) -> Option<Self> {
        let (underlying, first_msg) = match receiver {
            Expression::MessageSend {
                receiver: inner,
                selector,
                arguments,
                ..
            } => (inner.as_ref(), Some((selector, arguments.as_slice()))),
            other => (other, None),
        };

        if !underlying.is_class_builder_construction() {
            return None;
        }

        let mut cascade = Self {
            class_name: None,
            has_class_methods: false,
            instance_method_blocks: Vec::new(),
            class_method_blocks: Vec::new(),
        };
        let mut last_is_register = false;

        let all = first_msg.into_iter().chain(
            messages
                .iter()
                .map(|m| (&m.selector, m.arguments.as_slice())),
        );
        for (selector, args) in all {
            let name = selector.name();
            last_is_register = name.as_str() == "register";
            match name.as_str() {
                // Later setters win in a cascade — keep the last value, and a
                // later non-literal setter clears an earlier literal one (the
                // effective setter is non-literal, so it must not enable
                // lowering with a stale class name).
                "name:" => {
                    cascade.class_name = match args {
                        [Expression::Literal(Literal::Symbol(sym), _)] => Some(sym.to_string()),
                        _ => None,
                    };
                }
                "classMethods:" => {
                    cascade.has_class_methods = true;
                    if let [Expression::MapLiteral { pairs, .. }] = args {
                        cascade.class_method_blocks.extend(
                            pairs
                                .iter()
                                .filter_map(|pair| method_block(&pair.key, &pair.value)),
                        );
                    }
                }
                "addClassMethod:body:" => {
                    cascade.has_class_methods = true;
                    if let [key, value] = args {
                        cascade.class_method_blocks.extend(method_block(key, value));
                    }
                }
                "methods:" => {
                    if let [Expression::MapLiteral { pairs, .. }] = args {
                        for pair in pairs {
                            cascade
                                .instance_method_blocks
                                .extend(method_block(&pair.key, &pair.value));
                        }
                    }
                }
                "addMethod:body:" => {
                    if let [key, value] = args {
                        cascade
                            .instance_method_blocks
                            .extend(method_block(key, value));
                    }
                }
                _ => {}
            }
        }

        last_is_register.then_some(cascade)
    }
}

/// `value` when it is a block literal codegen and the runtime take as the method
/// for `key`: a literal selector symbol and the receiver plus one parameter per
/// argument. Anything else is an ordinary expression of the enclosing method.
fn method_block<'a>(key: &Expression, value: &'a Expression) -> Option<&'a Block> {
    if let Expression::Literal(Literal::Symbol(sym), _) = key
        && let Some(selector) = MessageSelector::from_symbol(sym)
        && let Expression::Block(block) = value
        && block.parameters.len() == selector.arity() + 1
    {
        Some(block)
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn from_symbol_classifies_each_kind() {
        assert!(matches!(
            MessageSelector::from_symbol("inc"),
            Some(MessageSelector::Unary(_))
        ));
        assert!(matches!(
            MessageSelector::from_symbol("+"),
            Some(MessageSelector::Binary(_))
        ));
        match MessageSelector::from_symbol("at:put:") {
            Some(MessageSelector::Keyword(parts)) => assert_eq!(parts.len(), 2),
            other => panic!("expected keyword, got {other:?}"),
        }
        assert!(MessageSelector::from_symbol("at:put").is_none());
        assert!(MessageSelector::from_symbol("").is_none());
    }
}
