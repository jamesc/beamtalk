// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Message-send type inference.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Entry points for `Expression::MessageSend` inference and the small
//! syntactic-receiver-shape helpers shared across the `send` submodule tree.
//! Receiver-typed dispatch (`Known`/`Meta`/`ClassReference`/`Union` lookup)
//! lives in [`receiver`]; FFI call inference lives in [`ffi`].

pub(in crate::semantic_analysis::type_checker) mod ffi;
pub(in crate::semantic_analysis::type_checker) mod receiver;

use ecow::EcoString;

use crate::ast::{Expression, Literal, MessageSelector};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{InferredType, TypeChecker, TypeEnv};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, Span};

impl TypeChecker {
    /// Infer the type of a message send and validate the selector.
    #[allow(clippy::too_many_arguments)] // hierarchy + env + flag needed for recursive checking
    pub(in crate::semantic_analysis::type_checker) fn infer_message_send(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        // BT-7062: a send whose operands normalisation put in hidden
        // temporaries is judged as written.
        let written = crate::ast::normalize::written_block_pair_send(receiver, arguments);
        let (receiver, selector, arguments) = match &written {
            Some(written) => (
                written.receiver.as_ref().unwrap_or(receiver),
                &written.selector,
                written.arguments.as_slice(),
            ),
            None => (receiver, selector, arguments),
        };
        Self::forget_error_variants_written_by_send_blocks(
            Some(receiver),
            selector,
            arguments,
            env,
        );
        self.mark_run_once_blocks(Some(receiver), selector, arguments);
        self.note_loop_condition(receiver, selector, arguments);
        let receiver_ty = self.infer_send_receiver(receiver, hierarchy, env, in_abstract_method);
        let ty = self.infer_message_send_with_receiver_ty(
            receiver,
            receiver_ty.clone(),
            selector,
            arguments,
            span,
            hierarchy,
            env,
            in_abstract_method,
        );
        let ty = self.type_of_form(
            receiver,
            &receiver_ty,
            selector,
            arguments,
            ty,
            hierarchy,
            env,
        );
        self.note_bare_generic_send(
            receiver,
            &receiver_ty,
            &selector.name(),
            span,
            &ty,
            env,
            hierarchy,
        );
        ty
    }

    /// Check `receiver selector!` as the send without `!`, and answer `Nil`: the
    /// method's own answer goes nowhere.
    ///
    /// A `Pid` is the exception (ADR 0172 §6). It takes no cast at all, not even
    /// of a method that `Pid` has, so it gets a hint of its own.
    #[allow(clippy::too_many_arguments)] // mirrors infer_message_send
    pub(in crate::semantic_analysis::type_checker) fn infer_cast(
        &mut self,
        receiver: &Expression,
        selector: &MessageSelector,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        let checked_before = self.diagnostics.len();
        self.infer_message_send(
            receiver,
            selector,
            arguments,
            span,
            hierarchy,
            env,
            in_abstract_method,
        );
        let to_a_pid = self
            .type_map
            .get(receiver.span())
            .and_then(InferredType::as_known)
            .is_some_and(|class| class == WellKnownClass::Pid.as_str());
        if to_a_pid {
            // What `Pid` understands doesn't matter here, also not by name.
            let name = crate::actor_send_forms::message_name_argument(&selector.name())
                .and_then(|index| arguments.get(index))
                .map(Expression::span);
            let mut index = 0;
            self.diagnostics.retain(|diagnostic| {
                index += 1;
                let about_the_message = diagnostic.span == span
                    || (diagnostic.category == Some(DiagnosticCategory::Dnu)
                        && Some(diagnostic.span) == name);
                index <= checked_before || !about_the_message
            });
            self.diagnostics.push(
                Diagnostic::hint(
                    "A message with `!` to a Pid has no effect: a Pid is not an actor reference",
                    span,
                )
                .with_category(DiagnosticCategory::Dnu)
                .with_hint("Send it to the actor itself, or use `send:` for an Erlang process"),
            );
        }
        InferredType::known(WellKnownClass::UndefinedObject.as_str())
    }

    /// A message named by a literal, as in `x perform: #look` or
    /// `self continueWith: #look`, gets the hint of `x look` when the receiver
    /// doesn't know it (ADR 0172 §2).
    ///
    /// Only the name is checked, not the number of arguments, and not whether
    /// the method is internal to another package. The arguments of the method in
    /// `watch:then:` and `ask:then:` are known, so [`Self::check_watch_method`] and
    /// [`Self::check_answer_method`] check them.
    pub(in crate::semantic_analysis::type_checker) fn check_named_message(
        &mut self,
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector: &MessageSelector,
        arguments: &[Expression],
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) {
        let Some(index) = crate::actor_send_forms::message_name_argument(&selector.name()) else {
            return;
        };
        if Self::is_class_method_self_or_super(receiver, env) {
            return;
        }
        let Some(Expression::Literal(Literal::Symbol(name), span)) = arguments.get(index) else {
            return;
        };
        // A value typed `Class` or `Metaclass` stands for some class, whose own
        // class methods the type doesn't tell.
        if let Some(class) = receiver_ty.as_known()
            && !hierarchy.is_subclass_of(class, "Behaviour")
            && !hierarchy.resolves_selector(class, name)
        {
            self.check_instance_selector(receiver_ty, class, name, *span, hierarchy);
        }
    }

    /// The method that `self watch: job then: #ended:reason:` names gets the
    /// actor and an `ExitReason` (ADR 0172 §3), so its parameters are checked as
    /// for a send of `self ended: job reason: anExitReason`.
    ///
    /// Runs after the arguments are inferred. An unknown name has its hint from
    /// [`Self::check_named_message`].
    pub(in crate::semantic_analysis::type_checker) fn check_watch_method(
        &mut self,
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector: &MessageSelector,
        arguments: &[Expression],
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) {
        if selector.name() != crate::actor_send_forms::WATCH_SELECTOR {
            return;
        }
        let (Some((name, span)), Some(class), false) = (
            crate::actor_send_forms::message_named_to_self(receiver, selector, arguments),
            receiver_ty.as_known(),
            env.in_class_method,
        ) else {
            return;
        };
        if !hierarchy.is_actor_subclass(class) || !hierarchy.resolves_selector(class, name) {
            return;
        }
        let what = "the actor that ended and an ExitReason";
        if self.check_argument_count(name, span, 2, what, "#ended:reason:") {
            let watched = self.type_of_actor_argument(arguments.first(), hierarchy);
            let reason = InferredType::known(WellKnownClass::ExitReason.as_str());
            self.check_named_method_arguments(class, name, span, &[watched, reason], hierarchy);
        }
    }

    /// The class of the actor whose instance method `env` is in, when `receiver`
    /// is its `self` ([`crate::actor_send_forms`]).
    fn actor_class_of_self(
        &self,
        receiver: &Expression,
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) -> Option<EcoString> {
        if env.in_class_method || !receiver.is_self() {
            return None;
        }
        let class = self.type_map.get(receiver.span())?.as_known()?;
        hierarchy.is_actor_subclass(class).then(|| class.clone())
    }

    /// The type of a send that is part of a form of ADR 0172, or `ty` for any
    /// other send.
    ///
    /// `(self after: ms) look` is checked as the send to `self` it stands for, but
    /// answers the handle of what it scheduled (§2). `self ask: agent then: …`
    /// stands for `agent`, so the message that follows is checked as one to
    /// `agent`, and answers the handle of the question (§4).
    ///
    /// A message that the receiver doesn't know keeps the type any unknown send
    /// has, so completion half-way through a word sees no `Timer`.
    #[allow(clippy::too_many_arguments)] // mirrors infer_message_send
    fn type_of_form(
        &mut self,
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector: &MessageSelector,
        arguments: &[Expression],
        ty: InferredType,
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) -> InferredType {
        use crate::actor_send_forms::{ASK_SELECTORS, delay_of_self_after, question_of_self};
        let known = |class: &EcoString| hierarchy.resolves_selector(class, &selector.name());
        if delay_of_self_after(receiver).is_some() {
            let to_an_actor = !env.in_class_method
                && receiver_ty
                    .as_known()
                    .is_some_and(|class| hierarchy.is_actor_subclass(class) && known(class));
            return if to_an_actor {
                InferredType::known(WellKnownClass::Timer.as_str())
            } else {
                ty
            };
        }
        if ASK_SELECTORS.contains(&selector.name().as_str())
            && self.actor_class_of_self(receiver, hierarchy, env).is_some()
        {
            return self.type_of_actor_argument(arguments.first(), hierarchy);
        }
        let Expression::MessageSend { receiver: me, .. } = receiver else {
            return ty;
        };
        if let Some(question) = question_of_self(receiver)
            && let Some(class) = self.actor_class_of_self(me, hierarchy, env)
        {
            let understood = receiver_ty.as_known().is_none_or(known);
            let value = if understood {
                ty.clone()
            } else {
                InferredType::Dynamic(super::super::DynamicReason::Unknown)
            };
            self.check_answer_method(&class, &question, value, hierarchy);
            if understood {
                return InferredType::known(WellKnownClass::PendingCall.as_str());
            }
        }
        ty
    }

    /// The type of the actor that `watch:then:` or `ask:then:` is given. What isn't
    /// an actor, `nil` too, has its hint from that parameter, so it gets no second
    /// one here.
    fn type_of_actor_argument(
        &self,
        actor: Option<&Expression>,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        actor
            .and_then(|actor| self.type_map.get(actor.span()))
            .map(|ty| Self::non_nil_type(ty, &self.cx(hierarchy)))
            .filter(|ty| {
                ty.as_known()
                    .is_none_or(|class| hierarchy.is_actor_subclass(class))
            })
            .unwrap_or(InferredType::Dynamic(super::super::DynamicReason::Unknown))
    }

    /// The method that `(self ask: agent then: #answered:) run: prompt` names gets
    /// a `Result` with what `run:` returns, and then the `withArguments:` (ADR 0172
    /// §2). `value` is the type of that send.
    fn check_answer_method(
        &mut self,
        class: &EcoString,
        question: &crate::actor_send_forms::Question<'_>,
        value: InferredType,
        hierarchy: &ClassHierarchy,
    ) {
        let Expression::Literal(Literal::Symbol(name), span) = question.answer else {
            return;
        };
        if !hierarchy.resolves_selector(class, name) {
            return;
        }
        let mut given = vec![InferredType::known_with_args(
            WellKnownClass::Result.as_str(),
            vec![value, InferredType::known("Exception")],
        )];
        match question.arguments {
            None => {}
            Some(Expression::ListLiteral {
                elements,
                tail: None,
                ..
            }) => given.extend(elements.iter().map(|element| {
                self.type_map
                    .get(element.span())
                    .cloned()
                    .unwrap_or(InferredType::Dynamic(super::super::DynamicReason::Unknown))
            })),
            // How many there are shows only when it runs.
            Some(_) => return,
        }
        let what = if given.len() == 1 {
            "the answer, a Result"
        } else {
            "the answer, a Result, and those of `withArguments:`"
        };
        let example = if given.len() == 1 {
            "#answered:"
        } else {
            "#answered:for:"
        };
        if self.check_argument_count(name, *span, given.len(), what, example) {
            self.check_named_method_arguments(class, name, *span, &given, hierarchy);
        }
    }

    /// Whether the method `name` takes the `comes` arguments that its message
    /// comes with, `what`; a warning if it doesn't.
    fn check_argument_count(
        &mut self,
        name: &str,
        span: Span,
        comes: usize,
        what: &str,
        example: &str,
    ) -> bool {
        let takes = name.matches(':').count();
        if takes == comes {
            return true;
        }
        self.diagnostics.push(
            Diagnostic::warning(
                format!(
                    "`{name}` takes {takes} argument{}, but the message comes with {comes}: {what}",
                    if takes == 1 { "" } else { "s" }
                ),
                span,
            )
            .with_category(DiagnosticCategory::Type)
            .with_hint(if comes == 1 {
                format!("Name a method that takes it, such as `{example}`")
            } else if comes == 2 {
                format!("Name a method that takes both, such as `{example}`")
            } else {
                "Name a method that takes them all".to_string()
            }),
        );
        false
    }

    /// Checks the arguments of a message to `self` that a symbol names.
    fn check_named_method_arguments(
        &mut self,
        class: &EcoString,
        name: &str,
        span: Span,
        given: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) {
        self.check_argument_types_with_known_remote(
            class,
            name,
            given,
            span,
            hierarchy,
            false,
            None,
            None,
            &[],
            None,
            true,
        );
    }

    /// Infer a send's receiver expression (shared by plain sends and cascades).
    ///
    /// BT-4650: the receiver is evaluated before the send's arguments, so a
    /// block in it (`[i := "x". 1] value`) writes through to `env` at once
    /// rather than joining an enclosing send's deferred arms.
    pub(in crate::semantic_analysis::type_checker) fn infer_send_receiver(
        &mut self,
        receiver: &Expression,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        let outer_defer = std::mem::take(&mut self.defer_block_widening);
        let ty = self.infer_expr(receiver, hierarchy, env, in_abstract_method);
        self.defer_block_widening = outer_defer;
        // A bare `self` in a class method is `Meta` as a value, but a send to
        // it resolves against the class-side methods of the instance type
        // (`Self::is_class_method_self_or_super`), as before. The receiver's
        // recorded type (LSP, xref, codegen) stays the instance type too.
        if env.in_class_method
            && receiver.is_self()
            && matches!(ty, InferredType::Meta { .. })
            && let Some(instance) = env.get_local("self")
        {
            self.type_map.insert(receiver.span(), instance.clone());
            return instance;
        }
        ty
    }

    /// Infer argument types via the generic block-context path (class-side
    /// detection + [`Self::infer_args_with_block_context`]).
    ///
    /// This is the fallback used by [`Self::infer_message_send_with_receiver_ty`]
    /// for any selector that doesn't get bespoke narrowing/block-parameter
    /// treatment above it (`ifTrue:`/`ifFalse:`/`ifTrue:ifFalse:`, `on:do:`,
    /// `ifNil:`/`ifNotNil:` variants, and `notNil and:`). Factored
    /// out so both the plain "no special case matched" branch and the
    /// `notNil and:` branch's own fallback (when the narrowing match
    /// unexpectedly has no argument to narrow) share one implementation.
    #[allow(clippy::too_many_arguments)] // mirrors infer_args_with_block_context's shape
    pub(in crate::semantic_analysis::type_checker) fn infer_generic_send_args(
        &mut self,
        arguments: &[Expression],
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector_name: &str,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> Vec<InferredType> {
        // Detect class-side sends so block-param propagation
        // uses `find_class_method` instead of `find_method`. Shares the
        // helper with the downstream `is_class_side_receiver` check below.
        // ADR 0083: a metatype-typed receiver (`Meta{C}`) is also class-side
        // — its block params should resolve against `C`'s class methods —
        // and so is a protocol metatype (`ProtocolMeta{P}`, ADR 0144), whose
        // block params resolve against `P`'s `class` requirements.
        let is_class_side = Self::is_class_side_receiver(receiver, env)
            || matches!(
                receiver_ty,
                InferredType::Meta { .. } | InferredType::ProtocolMeta { .. }
            );
        // ADR 0166 §3a: a block passed to a bare collection gets element
        // parameters.
        let bare_receiver = match self.type_map.bare_generic(receiver.span()) {
            Some(super::super::bare_generic::BareGenericFact::Collection(decl)) => {
                Some(decl.clone())
            }
            _ => None,
        };
        self.infer_args_with_block_context(
            arguments,
            receiver_ty,
            selector_name,
            hierarchy,
            env,
            in_abstract_method,
            is_class_side,
            bare_receiver.as_ref(),
        )
    }

    /// Returns true if `expr` is `self` or `super` inside a class method — a
    /// send to it resolves against class-side methods (BT-4001: a class-side
    /// `super` walks the superclass's class methods, so its receiver type is
    /// the superclass and the same class-side check applies). A send
    /// receiver is already peeled of parentheses by `ast::normalize`
    /// (BT-4059), so `(self) foo:` arrives as `self foo:`.
    pub(in crate::semantic_analysis::type_checker) fn is_class_method_self_or_super(
        expr: &Expression,
        env: &TypeEnv,
    ) -> bool {
        env.in_class_method && expr.is_self_or_super()
    }

    /// Returns true if `expr` resolves to a class-side receiver — either a
    /// direct `ClassReference` or `self`/`super` inside a class method.
    /// Unwraps parentheses so `(HTTPRouter) foo:` and `(self) foo:` are
    /// treated identically to the un-parenthesised forms.
    pub(in crate::semantic_analysis::type_checker) fn is_class_side_receiver(
        expr: &Expression,
        env: &TypeEnv,
    ) -> bool {
        let unwrapped = expr.unwrap_parens();
        matches!(unwrapped, Expression::ClassReference { .. })
            || Self::is_class_method_self_or_super(unwrapped, env)
    }
}
/// Class-protocol selectors that must NOT be intercepted as FFI module lookups.
///
/// These are handled by `beamtalk_object_class:class_send/3` at runtime.
/// Delegates to the single shared recognizer in
/// [`crate::ffi_receiver`], which codegen and the semantic-analysis validators
/// also use, to keep this behaviour consistent everywhere.
pub(in crate::semantic_analysis::type_checker) fn is_class_protocol_selector(
    selector: &str,
) -> bool {
    crate::ffi_receiver::is_class_protocol_selector(selector)
}
