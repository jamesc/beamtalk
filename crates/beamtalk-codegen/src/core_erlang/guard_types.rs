// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the type checker knows about a guard's condition (BT-7107).
//!
//! **DDD Context:** Code Generation
//!
//! [`guard_returns`](super::guard_returns) compiles `c ifTrue: [^self again:
//! m]. rest` without a non-local-return frame when `c` is typed `Boolean`,
//! because only a value that breaks a *declared* type can then be anything
//! else. An *inferred* return type is no declaration: in
//!
//! ```beamtalk
//! ready => true
//! go =>
//!   self ready ifTrue: [^self run]
//!   nil
//! ```
//!
//! the checker types `self ready` as `Boolean`, but a subclass may override
//! `ready` with a method that answers anything, and breaks nothing. The type
//! map does not say which types rest on such a method, and a type spreads from
//! it through locals and block parameters. So the types of a method are used
//! only when none of the sends its conditions could depend on is typed by an
//! undeclared return type ([`GuardTypes::of_method`]).

use std::collections::HashMap;

use beamtalk_core::ast::{Expression, ExpressionStatement, MessageSelector, MethodDefinition};
use beamtalk_core::ast_walker::{for_each_child, later_cascade_sends};
use beamtalk_core::semantic_analysis::facts::body_has_block_nlr;
use beamtalk_core::semantic_analysis::{ClassHierarchy, InferredType, MethodReturnKey, TypeMap};
use beamtalk_core::state_threading_selectors::{is_inlined_conditional_send, structural_binary};

/// The type checker's results for the module being rewritten.
#[derive(Clone, Copy)]
pub(in crate::core_erlang) struct GuardTypes<'t> {
    pub(in crate::core_erlang) type_map: &'t TypeMap,
    pub(in crate::core_erlang) hierarchy: &'t ClassHierarchy,
    /// The module's methods whose return type was inferred, not declared.
    pub(in crate::core_erlang) inferred_returns: &'t HashMap<MethodReturnKey, InferredType>,
}

impl<'t> GuardTypes<'t> {
    /// The types of the expressions of `class`'s `method`, or `None` when they
    /// cannot be used:
    ///
    /// - the method is a protocol provision flattened into `class` (ADR 0127).
    ///   Its spans are offsets into the protocol's file, so an entry found by
    ///   span may be another expression's;
    /// - a send that could decide a condition is typed by an undeclared return
    ///   type (see the module doc).
    pub(in crate::core_erlang) fn of_method(
        self,
        class: &str,
        method: &MethodDefinition,
    ) -> Option<&'t TypeMap> {
        if !body_has_block_nlr(&method.body) {
            return None;
        }
        let provision = !method.is_class_method
            && self
                .hierarchy
                .provision_of(class, &method.selector.name())
                .is_some();
        let scope = MethodTypes {
            types: self,
            class,
            is_class_method: method.is_class_method,
        };
        (!provision && scope.body_is_declared(&method.body, false)).then_some(self.type_map)
    }
}

/// The check of one method's sends.
struct MethodTypes<'a, 't> {
    types: GuardTypes<'t>,
    class: &'a str,
    is_class_method: bool,
}

impl MethodTypes<'_, '_> {
    /// Whether no send in `body` that a later condition could depend on is
    /// typed by an undeclared return type. `used`: whether the value of its
    /// last statement goes anywhere but out of the method.
    fn body_is_declared(&self, body: &[ExpressionStatement], used: bool) -> bool {
        body.iter()
            .enumerate()
            .all(|(i, stmt)| self.is_declared(&stmt.expression, used && i + 1 == body.len()))
    }

    fn is_declared(&self, expr: &Expression, used: bool) -> bool {
        match expr {
            // Nothing in the method runs after it.
            Expression::Return { .. } => true,
            Expression::Block(block) => self.body_is_declared(&block.body, true),
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                ..
            } => {
                let conditional = is_inlined_conditional_send(&selector.name(), arguments);
                // A block argument's parameters are typed by the send, so its
                // type matters even when its value does not.
                let matters = used
                    || (!conditional
                        && arguments.iter().any(|a| matches!(a, Expression::Block(_))));
                (!matters || self.send_is_declared(expr, receiver, selector))
                    && self.is_declared(receiver, true)
                    && arguments.iter().all(|arg| match arg {
                        Expression::Block(block) if conditional => {
                            self.body_is_declared(&block.body, used)
                        }
                        _ => self.is_declared(arg, true),
                    })
            }
            _ => {
                let mut declared = later_cascade_sends(expr)
                    .all(|send| self.target_is_declared(send.receiver, send.selector));
                for_each_child(expr, &mut |child| {
                    declared = declared && self.is_declared(child, true);
                });
                declared
            }
        }
    }

    /// Whether `send` is untyped (then nothing is typed by it), never sent, or
    /// answered by a method with a declared return type.
    fn send_is_declared(
        &self,
        send: &Expression,
        receiver: &Expression,
        selector: &MessageSelector,
    ) -> bool {
        matches!(
            self.types.type_map.get(send.span()),
            None | Some(InferredType::Dynamic(_))
        ) || matches!(selector, MessageSelector::Binary(op) if structural_binary(op).is_some())
            || self.target_is_declared(receiver, selector)
    }

    fn target_is_declared(&self, receiver: &Expression, selector: &MessageSelector) -> bool {
        let selector = selector.name();
        if receiver.is_self() {
            return self.method_is_declared(self.class, &selector, self.is_class_method);
        }
        match self.types.type_map.get(receiver.span()) {
            None => self.method_is_declared("Object", &selector, false),
            Some(ty) => self.answered_by_declared_method(ty, &selector),
        }
    }

    /// Whether every class a receiver of type `ty` may have answers `selector`
    /// with a declared return type. `false` for a type with no known class.
    fn answered_by_declared_method(&self, ty: &InferredType, selector: &str) -> bool {
        match ty {
            InferredType::Dynamic(_) => self.method_is_declared("Object", selector, false),
            InferredType::Union { members, .. } => members
                .iter()
                .all(|member| self.answered_by_declared_method(member, selector)),
            InferredType::Meta { class_name, .. } => {
                self.method_is_declared(class_name, selector, true)
            }
            // `#a` is a value of its own type, and a `Symbol` (BT-7117).
            InferredType::Singleton { .. } => ty
                .selector_class()
                .is_some_and(|class| self.method_is_declared(class, selector, false)),
            _ => ty
                .instance_class()
                .is_some_and(|(class, _)| self.method_is_declared(class, selector, false)),
        }
    }

    /// Whether the method `class` answers `selector` with has a declared return
    /// type, as far as this file can tell. A class of another file may carry an
    /// inferred return type in its metadata like a declared one, so only a
    /// stdlib class and a `typed` class, whose methods must declare theirs,
    /// count.
    fn method_is_declared(&self, class: &str, selector: &str, class_side: bool) -> bool {
        let hierarchy = self.types.hierarchy;
        let method = if class_side {
            hierarchy.find_class_method(class, selector)
        } else {
            hierarchy.find_method(class, selector)
        };
        let Some(method) = method else {
            return false;
        };
        let definer = &method.defined_in;
        let key = (definer.clone(), method.selector.clone(), class_side);
        if self.types.inferred_returns.contains_key(&key) {
            return false;
        }
        definer == self.class
            || ClassHierarchy::is_builtin_class(definer)
            || hierarchy.get_class(definer).is_some_and(|c| c.is_typed)
    }
}
