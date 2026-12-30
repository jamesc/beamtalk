// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Receiver-typed message-send dispatch.
//!
//! **DDD Context:** Semantic Analysis
//!
//! The core of message-send type resolution: given a receiver expression
//! and its already-inferred type, validates the selector and resolves the
//! send's result type. Covers every receiver shape — a syntactic
//! `ClassReference`, a type-driven `Meta{C}` (ADR 0083), a concrete `Known`
//! receiver's instance-side method lookup, and a `Union`-typed receiver's
//! per-member resolution.

use crate::ast::{Expression, MessageSelector, WellKnownSelector};
use crate::construct_descriptors::Construct;
use crate::semantic_analysis::class_hierarchy::{ClassHierarchy, DeclaredType, MethodInfo};
use crate::semantic_analysis::near_names::no_method_message;
use crate::semantic_analysis::number_coercion::NumberResult;
use crate::semantic_analysis::protocol_registry::ProtocolMethodRequirement;
use crate::semantic_analysis::receiver_knowledge;
use crate::semantic_analysis::removed_names::{RemovedMethod, removed_method};
use crate::semantic_analysis::type_checker::inference::generics::SelfAppliedTarget;
use crate::semantic_analysis::type_checker::known_remote;
use crate::semantic_analysis::type_checker::narrowing::extract::extract_variable_name;
use crate::semantic_analysis::type_checker::narrowing::facts::{CondFacts, Facts, FactsCtx};
use crate::semantic_analysis::type_checker::narrowing::visitors::expr_contains_returning_self_send;
use crate::semantic_analysis::type_checker::type_resolver;
use crate::semantic_analysis::type_checker::validation::ProtocolSendResolution;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{
    DynamicReason, EnvKey, InferredType, TypeChecker, TypeEnv, TypeStringContext, narrowing,
};
use crate::source_analysis::{Diagnostic, Severity, Span, is_equality_operator};
use ecow::{EcoString, eco_format};
use std::ops::ControlFlow;

/// What identifies the send being inferred, handed to
/// [`TypeChecker::infer_message_send_with_receiver_ty_inner`].
#[derive(Clone, Copy)]
struct SendSite<'a> {
    receiver: &'a Expression,
    selector: &'a MessageSelector,
    arguments: &'a [Expression],
    span: Span,
    hierarchy: &'a ClassHierarchy,
    in_abstract_method: bool,
}

/// The send being inferred, as every receiver-kind phase sees it: the
/// [`SendSite`] plus the receiver type after `Negation` unwrapping and the
/// `Dictionary` view (ADR 0102 §5, ADR 0147), the selector name, and the
/// un-viewed shape receiver the keyed operations need.
#[derive(Clone, Copy)]
pub(in crate::semantic_analysis::type_checker::inference) struct SendCtx<'a> {
    pub(in crate::semantic_analysis::type_checker::inference) receiver: &'a Expression,
    pub(in crate::semantic_analysis::type_checker::inference) receiver_ty: &'a InferredType,
    /// The receiver before the `Dictionary` view, when it is a map shape.
    shape_receiver_ty: Option<&'a InferredType>,
    pub(in crate::semantic_analysis::type_checker::inference) selector: &'a MessageSelector,
    pub(in crate::semantic_analysis::type_checker::inference) selector_name: &'a EcoString,
    pub(in crate::semantic_analysis::type_checker::inference) arguments: &'a [Expression],
    span: Span,
    pub(in crate::semantic_analysis::type_checker::inference) hierarchy: &'a ClassHierarchy,
    in_abstract_method: bool,
}

/// A `Known` receiver being resolved: its class and type arguments, the
/// class its method set is looked up through, and whether that is `Object`
/// by way of a protocol receiver.
#[derive(Clone, Copy)]
struct KnownRecv<'a> {
    class_name: &'a EcoString,
    type_args: &'a [InferredType],
    resolve_class: &'a EcoString,
    via_object: bool,
}

/// What a declared return type is resolved against: what `Self` and
/// `Self class` denote for the receiver, and the class (with type args)
/// generic substitution is built through. See
/// [`Self::resolve_declared_return`].
struct ReturnSite<'a> {
    /// A top-level `-> Self`.
    self_ty: InferredType,
    /// A `Self` nested in a generic or union (`Result(Self, Error)`).
    nested_self: &'a InferredType,
    /// `-> Self class`.
    self_class: InferredType,
    subst_class: &'a str,
    type_args: &'a [InferredType],
    /// The generic substitution to use instead of the one built through
    /// `subst_class`'s inheritance chain: a protocol receiver's type
    /// parameters live in the protocol registry, not the hierarchy
    /// (BT-6526).
    class_subst: Option<&'a type_resolver::SubstitutionMap>,
}

/// The signature a send to a protocol-typed (`:: P`) receiver resolves
/// against when the selector is one of `P`'s own (required or provided)
/// selectors (BT-6526): the protocol's entry as a [`MethodInfo`] defined in
/// `P`, and the substitution of `P`'s type parameters by the receiver's type
/// arguments. A parameter type naming a type parameter the receiver does not
/// bind is erased (unchecked); a return type naming one is `Dynamic`.
pub(in crate::semantic_analysis::type_checker) struct ProtocolSignature {
    pub(in crate::semantic_analysis::type_checker) method: MethodInfo,
    pub(in crate::semantic_analysis::type_checker) subst: type_resolver::SubstitutionMap,
    unbound: Vec<EcoString>,
}

/// What a send's receiver proves about its block arguments.
struct BlockFacts {
    /// `ifTrue:` / `ifFalse:` / `ifTrue:ifFalse:`: facts for the arms.
    branch: Option<CondFacts>,
    /// `and:` / `or:`: facts the lazy block runs under.
    connective: Option<Facts>,
}

impl TypeChecker {
    /// Variant of [`Self::infer_message_send`] that takes a pre-computed receiver
    /// type, avoiding a second walk of the receiver subtree.
    ///
    /// Used by the `Expression::Cascade` arm: the cascade's first send
    /// is itself a `MessageSend`, whose inner receiver type is needed both to
    /// resolve the first send and to dispatch the cascaded messages. Re-inferring
    /// the inner subtree via `infer_expr` would re-emit any DNU / type warnings
    /// it produces. By threading the receiver type through, we walk the inner
    /// subtree exactly once.
    ///
    /// BT-4715: this is where a send's effect on field narrowings is
    /// *recorded*. A send to `self`/`super` runs a method that may assign any
    /// state field of an actor (`reset => self.f := nil`), so it bumps
    /// `self_send_epoch`; [`TypeChecker::infer_expr`] compares the epoch
    /// around every expression and drops the `self.<field>` refinements of
    /// its own env when it changed. Doing the comparison there rather than
    /// here also covers a self-send buried in a block argument or a `match:`
    /// arm, whose child env is discarded. A send that diverges (`-> Never`)
    /// leaves no later code to mislead, so it does not count. In a value-type
    /// body the callee's `self.f :=` rebinds only the callee's own `self`
    /// (functional update), so the caller's fields cannot change.
    ///
    /// Known gaps (the check is warning-level): only a literal `self`/`super`
    /// receiver counts, so a self alias (`me := self. me reset`) and a block
    /// built earlier and run later (`r := [self reset]. … r value`) are not
    /// seen, and neither is a block that runs repeatedly (`to:do:`, `do:`,
    /// `[cond] whileTrue: […]`, `[…] repeat`): a self-send late in its body
    /// can reassign a field before an earlier statement of the next
    /// iteration reads it. (A direct write there is seen, see
    /// [`TypeChecker::without_fields_written_before`].)
    /// Likewise a diverging block passed to a user method
    /// that catches internally (`self try: [self reset. self error: "x"]`,
    /// where `try:` wraps `on:do:`) is still rewound.
    #[allow(clippy::too_many_arguments)] // split from infer_message_send to share body
    pub(in crate::semantic_analysis::type_checker) fn infer_message_send_with_receiver_ty(
        &mut self,
        receiver: &Expression,
        receiver_ty: InferredType,
        selector: &MessageSelector,
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
        in_abstract_method: bool,
    ) -> InferredType {
        // ADR 0164 §4: a send to a recursive alias reference resolves against
        // its head-normal form, as a send to the spelled-out union would; the
        // members keep their inner references (`List(Tree) first` answers
        // `Tree`, by name).
        let receiver_ty = self
            .cx(hierarchy)
            .head_normal_if_alias(&receiver_ty)
            .unwrap_or(receiver_ty);
        // BT-4991: normalisation rewrote `c ifFalse: [a] ifTrue: [b]` to
        // `ifTrue:ifFalse:`. A receiver that is not a Boolean is sent
        // `ifFalse:ifTrue:` as written (codegen's fallback does), so resolve
        // it under that selector: its DNU names what was written, and its
        // return type comes from the method that runs. A Boolean-only
        // receiver keeps the canonical form (and its narrowing). A block value
        // normalisation wrapped in a literal is always judged as written
        // (BT-7062): the added block holds a send no one wrote.
        let written = if has_non_boolean_member(&receiver_ty)
            || crate::ast::normalize::has_added_block(arguments)
        {
            crate::ast::normalize::send_as_written(selector, arguments)
        } else {
            None
        };
        let (selector, arguments) = match &written {
            Some(written) => (&written.selector, written.arguments.as_slice()),
            None => (selector, arguments),
        };
        self.check_named_message(receiver, &receiver_ty, selector, arguments, hierarchy, env);
        let ty = self.infer_message_send_with_receiver_ty_inner(
            SendSite {
                receiver,
                selector,
                arguments,
                span,
                hierarchy,
                in_abstract_method,
            },
            receiver_ty.clone(),
            env,
        );
        self.check_watch_method(receiver, &receiver_ty, selector, arguments, hierarchy, env);
        // Inferred as any loop first, for its blocks' facts and diagnostics.
        let ty = if is_endless_loop(receiver, selector) {
            InferredType::Never
        } else {
            ty
        };
        if receiver.is_self_or_super()
            && !self.in_value_type_body
            && !matches!(ty, InferredType::Never)
        {
            self.self_send_epoch += 1;
        }
        // A protected block that ends in `self error:` diverges, but under
        // `on:do:` the exception is caught and control continues after the
        // send, so a returning self-send before the divergence still counts
        // (the block's own rewind in `forget_diverging_block_self_sends`
        // assumed it did not). Only the receiver is scanned: a handler that
        // falls through has already bumped the epoch, and one that diverges
        // never reaches the next statement. `ensure:` does not catch.
        if !self.in_value_type_body
            && matches!(selector.well_known(), Some(WellKnownSelector::OnDo))
            && expr_contains_returning_self_send(receiver, &self.type_map)
        {
            self.self_send_epoch += 1;
        }
        ty
    }

    fn infer_message_send_with_receiver_ty_inner(
        &mut self,
        site: SendSite<'_>,
        receiver_ty: InferredType,
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendSite {
            receiver,
            selector,
            arguments,
            span,
            hierarchy,
            in_abstract_method,
        } = site;
        let (receiver_ty, shape_receiver_ty) =
            Self::normalise_send_receiver_ty(receiver_ty, selector);
        let selector_name = selector.name();
        let ctx = SendCtx {
            receiver,
            receiver_ty: &receiver_ty,
            shape_receiver_ty: shape_receiver_ty.as_ref(),
            selector,
            selector_name: &selector_name,
            arguments,
            span,
            hierarchy,
            in_abstract_method,
        };

        let (arg_types, is_object_then) = self.infer_send_arg_types(&ctx, env);
        if let Some(ty) = self.infer_special_selector_send(&ctx, &arg_types, is_object_then, env) {
            return ty;
        }
        let binary_operand_check_ran = self.check_send_operands(&ctx, &arg_types, env);

        // If receiver is a class reference, check class-side methods.
        // Unwrap parens so `(HTTPRouter) foo:` dispatches class-side
        // — matches the block-param inference normalisation above.
        if let Expression::ClassReference { name, package, .. } = receiver.unwrap_parens() {
            return self.infer_class_reference_send(&ctx, name, package.as_ref(), &arg_types, env);
        }

        // ADR 0083: type-driven class-side dispatch for a `Meta{C}` receiver.
        if let InferredType::Meta {
            class_name: meta_class,
            ..
        } = &receiver_ty
        {
            return self.infer_meta_receiver_send(&ctx, meta_class, &arg_types, env);
        }

        // ADR 0144: a `P class` receiver.
        if let InferredType::ProtocolMeta { protocol_name, .. } = &receiver_ty {
            return self.infer_protocol_meta_receiver_send(&ctx, protocol_name, &arg_types, env);
        }

        // Set when a `Known`-receiver's solo `ifTrue:`/`ifFalse:`
        // resolves to a method with no declared return type by design (e.g.
        // `Boolean>>ifTrue:` — see `stdlib/src/boolean.bt`). Distinguishes
        // the terminal Dynamic fallback below from a genuinely
        // Dynamic/unresolved receiver so the reported reason is honest
        // instead of always `DynamicReceiver`. Deliberately narrow to this
        // selector family — see the comment where this is set.
        let mut known_method_unannotated_return = false;

        // For instance-side sends on known types. A symbol singleton sends as
        // the type the user wrote (`#ok`): the send machinery below takes the
        // receiver's name as text and resolves it through `Symbol`
        // (`selector_class`).
        if let Some((class_name, type_args)) = Self::instance_receiver(&receiver_ty) {
            match self.infer_known_receiver_send(
                &ctx,
                &class_name,
                type_args,
                &arg_types,
                binary_operand_check_ran,
                env,
            ) {
                ControlFlow::Break(ty) => return ty,
                ControlFlow::Continue(unannotated) => known_method_unannotated_return = unannotated,
            }
        }

        // ADR 0102 / ADR 0068: an intersection-typed receiver (BT-5360).
        if let Some(ty) =
            self.infer_intersection_receiver_send(&ctx, &arg_types, binary_operand_check_ran, env)
        {
            return ty;
        }

        // A standalone singleton (in)equality send (`flag := unionVar
        // =:= #west`) is statically decidable when `#west` can never be a member
        // of the union — but `infer_union_message_send` short-circuits equality
        // ops to `Boolean` before any membership check. Emit the same hint as the
        // guard-scoped path here (and only here): an `ifTrue:`-guarded comparison
        // is itself a `MessageSend` whose receiver is inferred through this path,
        // so this is the single emitter for both guarded and bare comparisons —
        // `refine_singleton_narrowing` deliberately no longer emits, avoiding a
        // double hint. The union operand may be either side (`unionVar = #west`
        // or `#west = unionVar`), so consult both operand types.
        if let MessageSelector::Binary(op) = selector
            && let Some(eq) = narrowing::detect_singleton_eq(receiver, op, arguments)
        {
            let arg_ty = arg_types.first();
            let union_ty = [Some(&receiver_ty), arg_ty]
                .into_iter()
                .flatten()
                .find(|t| matches!(t, InferredType::Union { .. }));
            if let Some(union_ty) = union_ty {
                self.check_impossible_singleton_comparison(
                    union_ty,
                    &eq.info.singleton,
                    eq.info.negated,
                    span,
                    hierarchy,
                );
            }
        }

        // Union-typed receiver: check selector on ALL members, warn if any lacks it.
        // Return type is the union of member return types.
        if let InferredType::Union { ref members, .. } = receiver_ty {
            return self.infer_union_message_send(
                members,
                receiver_ty.alias_display_name(),
                &selector_name,
                arguments,
                &arg_types,
                span,
                hierarchy,
            );
        }

        // Honest reason for the terminal Dynamic fallback — a solo
        // `ifTrue:`/`ifFalse:` on a `Known` receiver whose method exists but
        // declares no return type by design reports `UnannotatedReturn`, not
        // `DynamicReceiver` (the receiver here is perfectly well-typed).
        // Every other unresolved shape (genuinely Dynamic receiver,
        // unresolvable selector, other deliberately-unannotated methods like
        // `Block>>on:do:`, …) keeps the original `DynamicReceiver` reason.
        InferredType::Dynamic(if known_method_unannotated_return {
            DynamicReason::UnannotatedReturn
        } else {
            DynamicReason::DynamicReceiver
        })
    }

    /// The name and type arguments an instance-side send to `ty` dispatches
    /// on: a `Known` class, or a symbol singleton under the name the user
    /// wrote (`#ok`), which `selector_class` resolves through `Symbol`.
    fn instance_receiver(ty: &InferredType) -> Option<(EcoString, &[InferredType])> {
        match ty {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => Some((class_name.clone(), type_args)),
            InferredType::Singleton { name, .. } => Some((eco_format!("#{name}"), &[])),
            _ => None,
        }
    }

    /// A send to an intersection-typed receiver (ADR 0102 §1, ADR 0068 §
    /// Protocol Composition), judged as a send to the member that answers
    /// the selector: a class member first (its signature gives the better
    /// result type), then a protocol member. When no member answers, the
    /// send is judged against the first class member, whose ordinary path
    /// reports the DNU (and keeps that path's open-world downgrades). `None`
    /// when the receiver is not an intersection or no member has a name to
    /// dispatch on. A value of an intersection is a value of every member,
    /// so it understands a selector when any member does.
    fn infer_intersection_receiver_send(
        &mut self,
        ctx: &SendCtx<'_>,
        arg_types: &[InferredType],
        binary_operand_check_ran: bool,
        env: &mut TypeEnv,
    ) -> Option<InferredType> {
        let InferredType::Intersection { members, .. } = ctx.receiver_ty else {
            return None;
        };
        let hierarchy = ctx.hierarchy;
        let selector = ctx.selector_name.as_str();
        let named = |m: &&InferredType| {
            matches!(
                m,
                InferredType::Known { .. } | InferredType::Singleton { .. }
            )
        };
        let protocol_registry = self.protocol_registry.as_deref();
        let is_protocol = |m: &InferredType| {
            m.as_known()
                .is_some_and(|n| Self::names_protocol(n, hierarchy, protocol_registry))
        };
        let answers = |this: &Self, m: &InferredType| {
            let Some(name) = m.selector_class() else {
                return false;
            };
            match this.protocol_send_resolution(name, selector, hierarchy) {
                Some(ProtocolSendResolution::Protocol | ProtocolSendResolution::Object) => true,
                Some(ProtocolSendResolution::Unknown) => false,
                None => hierarchy.resolves_selector(name, selector),
            }
        };
        let target = members
            .iter()
            .filter(named)
            .filter(|m| !is_protocol(m))
            .chain(members.iter().filter(named).filter(|m| is_protocol(m)))
            .find(|m| answers(self, m))
            .or_else(|| {
                members
                    .iter()
                    .filter(named)
                    .find(|m| !is_protocol(m))
                    .or_else(|| members.iter().find(named))
            })?;
        let class_name = target.source_name()?;
        let type_args: &[InferredType] = match target {
            InferredType::Known { type_args, .. } => type_args,
            _ => &[],
        };
        let member_ctx = SendCtx {
            receiver_ty: target,
            ..*ctx
        };
        Some(
            match self.infer_known_receiver_send(
                &member_ctx,
                &class_name,
                type_args,
                arg_types,
                binary_operand_check_ran,
                env,
            ) {
                ControlFlow::Break(ty) => ty,
                ControlFlow::Continue(unannotated) => InferredType::Dynamic(if unannotated {
                    DynamicReason::UnannotatedReturn
                } else {
                    DynamicReason::DynamicReceiver
                }),
            },
        )
    }

    /// ADR 0102 §5 and ADR 0147: the receiver type a send is judged under.
    /// A `Negation` receiver dispatches as its base, and a map shape (other
    /// than for the keyed operations, which keep the shape) as the
    /// `Dictionary` view. Answers `(receiver_ty, shape_receiver_ty)`.
    fn normalise_send_receiver_ty(
        receiver_ty: InferredType,
        selector: &MessageSelector,
    ) -> (InferredType, Option<InferredType>) {
        // ADR 0102 §5: a `Negation{base, excluded}`-typed receiver's
        // method lookup / conformance resolves through `base` — "identically
        // to a bare `base`-typed receiver" (every class admitted by the
        // negation is, by construction, a subclass of `base`, so it declares
        // no capability beyond `base`'s). The simplest faithful
        // implementation dispatches the *entire* send as if the receiver
        // were typed `base`, which also gives Q4 (ADR 0100 receiver-knowledge
        // classification) for free — DNU/argument checks below fall through
        // to exactly the same `hierarchy`/`check_instance_selector` path a
        // bare `base`-typed receiver would take. One deliberate
        // simplification: a `Self`-returning method's result widens back to
        // `base` rather than re-wrapping the exclusion — the ADR specifies
        // conformance/lookup parity with `base`, not flow-preservation of the
        // exclusion through `Self`.
        let receiver_ty = if let InferredType::Negation { base, .. } = receiver_ty {
            *base
        } else {
            receiver_ty
        };
        // ADR 0147 "Dictionary view": every message a map shape does not
        // handle specially is sent to the `Dictionary(K, V)` it behaves as
        // (`K` the join of the key types, `V` of the value types; `Object`
        // for both when open). The shape-aware keyed operations (`at:`,
        // `at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:`,
        // `at:put:`) and `atPath:ifAbsent:` read the per-key types, so they
        // keep the un-viewed receiver; everything else sees the `Dictionary`
        // view.
        let selector_name = selector.name();
        let reads_keys = selector_name == "atPath:ifAbsent:"
            || crate::semantic_analysis::type_checker::shape_keyed::KeyedOp::from_selector(
                &selector_name,
            )
            .is_some();
        let shape_receiver_ty = reads_keys.then(|| receiver_ty.clone());
        let receiver_ty = receiver_ty.dictionary_view().unwrap_or(receiver_ty);
        (receiver_ty, shape_receiver_ty)
    }

    /// What the receiver proves for the send's lazy block arguments:
    /// `ifTrue:`-family branch facts (ADR 0068 Phase 1g, BT-4710) and the
    /// facts an `and:` / `or:` block runs under. A `whileTrue:` /
    /// `whileFalse:` body gets its facts in its entry environment, where the
    /// loop-head join is made ([`Self::apply_loop_condition`], BT-7336).
    fn send_block_facts(&mut self, ctx: &SendCtx<'_>, env: &mut TypeEnv) -> BlockFacts {
        let SendCtx {
            receiver,
            selector,
            selector_name,
            span,
            hierarchy,
            ..
        } = *ctx;
        // Control-flow narrowing (ADR 0068 Phase 1g):
        // When the selector is ifTrue:, ifFalse:, or ifTrue:ifFalse:, detect
        // type-testing patterns in the receiver and narrow variable types inside
        // block arguments.
        let is_branching = matches!(
            selector.well_known(),
            Some(
                WellKnownSelector::IfTrue
                    | WellKnownSelector::IfFalse
                    | WellKnownSelector::IfTrueIfFalse
            )
        );
        // BT-4710: one recursive function answers what the receiver proves
        // when true and when false — single tests, `and:` / `or:` chains of
        // them (mixed with conditions it cannot read), all alike.
        let branch_facts = if is_branching {
            let facts = self.condition_facts(receiver, env, hierarchy, FactsCtx::arm(span));
            // A bare recognised test keeps the narrowing dispatch even for an
            // arm with nothing to narrow (a solo `ifFalse:` over
            // `respondsTo:` still types its block's return); a chain narrows
            // only when this send's arm gains a fact.
            let narrows = match selector.well_known() {
                Some(WellKnownSelector::IfTrue) => !facts.when_true.is_empty(),
                Some(WellKnownSelector::IfFalse) => !facts.when_false.is_empty(),
                _ => !facts.when_true.is_empty() || !facts.when_false.is_empty(),
            };
            (narrows || Self::detect_narrowing(receiver).is_some()).then_some(facts)
        } else {
            None
        };
        // The lazy block of `<cond> and: [...]` runs only when `<cond>`
        // answered true; of `<cond> or: [...]`, only when it answered false.
        let connective_facts = match selector_name.as_str() {
            s if s == Construct::And.selector() || s == Construct::Or.selector() => {
                let facts = self.condition_facts(receiver, env, hierarchy, FactsCtx::arm(span));
                let assumed = if selector_name == Construct::And.selector() {
                    facts.when_true
                } else {
                    facts.when_false
                };
                (!assumed.is_empty()).then_some(assumed)
            }
            _ => None,
        };

        BlockFacts {
            branch: branch_facts,
            connective: connective_facts,
        }
    }

    /// Infers the argument types of a send, narrowing block arguments by the
    /// control-flow facts the receiver proves (`ifTrue:`, `and:`, `whileTrue:`
    /// and friends) and giving handler / `ifNotNil:` / `then:` blocks their
    /// parameter types. Block-argument writes to outer locals are collected
    /// and joined into `env` once, afterwards (BT-4636). Answers the argument
    /// types and whether this is an `Object >> then:` send.
    fn infer_send_arg_types(
        &mut self,
        ctx: &SendCtx<'_>,
        env: &mut TypeEnv,
    ) -> (Vec<InferredType>, bool) {
        let SendCtx {
            receiver,
            receiver_ty,
            shape_receiver_ty,
            selector,
            selector_name,
            arguments,
            hierarchy,
            in_abstract_method,
            ..
        } = *ctx;
        // Taken here, so that the sends inside the arguments start without it.
        let one_condition = !std::mem::take(&mut self.later_cascade_message);
        let BlockFacts {
            branch: branch_facts,
            connective: connective_facts,
        } = self.send_block_facts(ctx, env);
        Self::forget_error_variants_written_by_send_blocks(None, selector, arguments, env);
        self.mark_run_once_blocks(None, selector, arguments);
        self.note_loop_condition(receiver, selector, arguments);

        // `Object >> then:` (ADR 0145 § 2, BT-4515): types a literal block's
        // parameter as the receiver and answers the block's result type. Only
        // for an instance-side receiver whose every class answers `then:`
        // with `Object`'s method — a class's own `then:` (a promise, say)
        // and class-side receivers keep the generic path, as for `ifNil:`.
        let is_object_then = selector_name == super::super::blocks::THEN_SELECTOR
            && !Self::is_class_side_receiver(receiver, env)
            && Self::then_resolves_to_object(receiver_ty, hierarchy);

        // BT-4636: collect the block arguments' writes to outer locals and join
        // them into `env` once all arguments are inferred (see
        // `TypeChecker::defer_block_widening`).
        let outer_defer = std::mem::replace(&mut self.defer_block_widening, true);
        let outer_deferred = std::mem::take(&mut self.deferred_block_widenings);

        // Infer argument types, applying narrowing to block arguments when detected.
        let arg_types: Vec<InferredType> = if let Some(ref facts) = branch_facts {
            self.infer_args_with_facts(
                arguments,
                selector_name,
                facts,
                hierarchy,
                env,
                in_abstract_method,
            )
        } else if self.is_exception_on_do(selector.well_known(), receiver_ty) {
            // `[...] on: SomeException do: [:e | ...]`: `e :: SomeException`.
            // A user class's own `on:do:` takes the generic path (BT-6554).
            self.infer_args_for_on_do(arguments, receiver_ty, hierarchy, env, in_abstract_method)
        } else if matches!(
            selector.well_known(),
            Some(
                WellKnownSelector::IfNil
                    | WellKnownSelector::IfNotNil
                    | WellKnownSelector::IfNilIfNotNil
                    | WellKnownSelector::IfNotNilIfNil
            )
        ) {
            // Narrow block parameter of `ifNotNil: [:x | ...]` to the
            // non-nil branch of the receiver's type. Dual of the receiver-side
            // `isNil ifFalse:` narrowing.
            // Solo `ifNil:` is routed through here too, purely so its
            // niladic block's `Block(..., R)` return type is preserved — the
            // generic `infer_args_with_block_context` path requires a `Known`
            // receiver to resolve block param types from a method signature,
            // which a `T | Nil` union receiver never is.
            self.infer_args_for_if_not_nil(
                selector_name,
                arguments,
                receiver_ty,
                hierarchy,
                env,
                in_abstract_method,
            )
        } else if let Some(types) = shape_receiver_ty.and_then(|shape_ty| {
            self.infer_args_for_shape_if_present(
                selector_name,
                arguments,
                shape_ty,
                hierarchy,
                env,
                in_abstract_method,
            )
        }) {
            types
        } else if is_object_then {
            self.infer_args_for_then(arguments, receiver_ty, hierarchy, env, in_abstract_method)
        } else if let (Some(assumed), Some(arg)) = (connective_facts.as_ref(), arguments.first()) {
            // `X notNil and: [...]`, `<cond> or: [...]`, any chain of tests:
            // the block sees the facts its receiver proves. Because
            // `TypeEnv::child()` clones the whole binding map instead of
            // layering scopes, nested sends inside the block — including
            // further `and:` chains and binary-message argument positions
            // like `5 >= local` in `local > 0 and: [5 >= local]` — see the
            // narrowed type too.
            let narrowings: Vec<(&EnvKey, &InferredType)> = assumed.iter().collect();
            vec![self.infer_block_with_narrowings(
                arg,
                &narrowings,
                hierarchy,
                env,
                in_abstract_method,
            )]
        } else if let Some(types) = self.infer_args_for_result_branches(ctx, env) {
            // BT-5290: the error block of `x ifError:` / `x ifOk:ifError:`.
            types
        } else {
            self.infer_generic_send_args(
                arguments,
                receiver,
                receiver_ty,
                selector_name,
                hierarchy,
                env,
                in_abstract_method,
            )
        };

        self.defer_block_widening = outer_defer;
        let deferred = std::mem::replace(&mut self.deferred_block_widenings, outer_deferred);
        self.apply_send_block_widenings(&deferred, ctx, one_condition, env);

        (arg_types, is_object_then)
    }

    /// BT-5290: infer the block arguments of `x ifError:` and
    /// `x ifOk:ifError:` when `x` is a variable typed `Result(T, E)`.
    ///
    /// The `ifOk:` block's parameter is `T` and the `ifError:` block's is
    /// `E`, exactly as the generic signature path types them; in addition the
    /// error block runs only for the error variant, so `x` is narrowed there
    /// to [`Self::result_error_variant`] (`Result(Never, E)`), the same
    /// narrowing as `x isError ifTrue:`. `^x` inside it then fits any
    /// declared `Result(U, E')`.
    ///
    /// Answers `None` (the caller keeps the generic path) for any other
    /// selector, a receiver that is not a local (a `self.<field>` is not
    /// narrowed, as for `isError`), or a receiver type that is not a
    /// two-argument `Result`.
    fn infer_args_for_result_branches(
        &mut self,
        ctx: &SendCtx<'_>,
        env: &mut TypeEnv,
    ) -> Option<Vec<InferredType>> {
        let SendCtx {
            receiver,
            receiver_ty,
            selector_name,
            arguments,
            hierarchy,
            in_abstract_method,
            ..
        } = *ctx;
        // Index of the error block in the argument list.
        let error_index =
            crate::state_threading_selectors::result_error_block_index(selector_name.as_str())?;
        let var_key = extract_variable_name(receiver)?;
        if !matches!(var_key, EnvKey::Local(_)) {
            return None;
        }
        let (success_ty, error_ty) = Self::result_type_args(receiver_ty)?;
        let (success_ty, error_ty) = (success_ty.clone(), error_ty.clone());
        let error_variant = Self::result_error_variant(receiver_ty);
        let types = arguments
            .iter()
            .enumerate()
            .map(|(i, arg)| {
                let Expression::Block(block) = arg else {
                    return self.infer_expr(arg, hierarchy, env, in_abstract_method);
                };
                if i == error_index {
                    self.infer_block_with_typed_params_narrowed(
                        block,
                        arg.span(),
                        std::slice::from_ref(&error_ty),
                        &[(&var_key, &error_variant)],
                        hierarchy,
                        env,
                        in_abstract_method,
                    )
                } else {
                    self.infer_block_with_typed_params(
                        block,
                        arg.span(),
                        std::slice::from_ref(&success_ty),
                        hierarchy,
                        env,
                        in_abstract_method,
                    )
                }
            })
            .collect();
        Some(types)
    }

    /// Selectors whose result is decided before any receiver-kind dispatch:
    /// shape-keyed operations, `asType:`, `Object >> then:` and the
    /// `ifNil:` family. `None` falls through to the general path.
    fn infer_special_selector_send(
        &mut self,
        ctx: &SendCtx<'_>,
        arg_types: &[InferredType],
        is_object_then: bool,
        env: &mut TypeEnv,
    ) -> Option<InferredType> {
        let SendCtx {
            receiver,
            receiver_ty,
            shape_receiver_ty,
            selector,
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        // BT-4444: `[:x :: T | ...] value: arg` — check each argument
        // against the literal's annotated parameter types.
        self.check_block_literal_value_args(
            receiver,
            receiver_ty,
            selector,
            arguments,
            arg_types,
            hierarchy,
        );

        // ADR 0147: shape-aware keyed operations on a shape (or a union with
        // a shape member) receiver.
        if let Some(shape_ty) = shape_receiver_ty
            && let Some(ty) = self.infer_shape_keyed_send(
                shape_ty,
                selector_name,
                arguments,
                arg_types,
                span,
                hierarchy,
            )
        {
            return Some(ty);
        }

        // BT-7323: `atPath:ifAbsent:` with a literal path.
        if selector_name == "atPath:ifAbsent:"
            && let Some(ty) = self.infer_path_read_send(
                shape_receiver_ty.unwrap_or(receiver_ty),
                arguments,
                arg_types,
                hierarchy,
            )
        {
            return Some(ty);
        }

        // Handle asType: compile-time type assertion (ADR 0025 Phase 2b)
        // `expr asType: SomeClass` asserts expr is SomeClass, returns Known(SomeClass)
        //
        // Stays a string comparison rather than a `WellKnownSelector`
        // variant — `beamtalk-codegen`'s `expr_shape::selector_dispatches_via_self`
        // already documents `asType:` (alongside `yourself`) as a
        // "class-specific or compile-time-only construct that does not
        // warrant universal selector classification".
        if selector_name == "asType:" {
            if let Some(Expression::ClassReference { name, package, .. }) = arguments.first() {
                let package = package.as_ref().map(|p| p.name.as_str());
                return Some(if hierarchy.describes_reference(&name.name, package) {
                    InferredType::known(name.name.clone())
                } else {
                    InferredType::Dynamic(DynamicReason::Unknown)
                });
            }
            return Some(receiver_ty.clone());
        }

        // `Object >> then:` (BT-4515) answers its block's result type.
        if is_object_then
            && let (Some(arg), Some(ty)) = (arguments.first(), arg_types.first())
            && Self::then_block_has_one_param(arg)
            && let Some(ty) = Self::block_arg_result_ty(arg, ty)
        {
            return Some(ty);
        }

        // `ifNil:ifNotNil:` / `ifNotNil:ifNil:` return the union of
        // both branch bodies' return types. `infer_args_for_if_not_nil`
        // already inferred both branches as `Block(..., R)` with
        // narrowed params, so we read back R from each arg and union them.
        // Blocks with a non-local return (`^`) exit the enclosing method —
        // their branch contributes `Never`, and `union_of` skips Never, so
        // the expression's type comes from the surviving branch.
        //
        // Restricted to non-class-side receivers: `ClassName ifNil: ... ifNotNil: ...`
        // and `self ifNil: ... ifNotNil: ...` inside a class method must
        // flow through `check_class_side_send` so an invalid metaclass send
        // still emits DNU. The helper unwraps parens so `(ClassName) ifNil: ...`
        // and `(self) ifNil: ...` aren't accidentally treated as non-class-side.
        let is_class_side_receiver = Self::is_class_side_receiver(receiver, env);
        if !is_class_side_receiver {
            if matches!(
                selector.well_known(),
                Some(WellKnownSelector::IfNilIfNotNil | WellKnownSelector::IfNotNilIfNil)
            ) {
                if let Some(ty) = Self::if_nil_branch_union_ret_ty(arguments, arg_types) {
                    return Some(ty);
                }
            } else if matches!(
                selector.well_known(),
                Some(WellKnownSelector::IfNil | WellKnownSelector::IfNotNil)
            ) {
                // Solo `ifNil:` / `ifNotNil:` on a `T | Nil` union
                // receiver infer as `T | R` / `R | Nil` — the union of the
                // "self" branch (executed when the nil-check doesn't match)
                // and the block branch's inferred return type.
                if let Some(ty) = Self::if_nil_solo_union_ret_ty(
                    selector_name,
                    receiver_ty,
                    arguments,
                    arg_types,
                    hierarchy,
                    &self.structural_cx(),
                ) {
                    return Some(ty);
                }
            }
        }

        None
    }

    /// Validates the operands of a binary send (arithmetic, comparison,
    /// concatenation, exception-symbol and Binary/String comparisons).
    /// Answers whether `check_binary_operand_types` validated the argument,
    /// so the generic argument check can be skipped for it.
    fn check_send_operands(
        &mut self,
        ctx: &SendCtx<'_>,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> bool {
        let SendCtx {
            receiver,
            receiver_ty,
            selector,
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        // Validate binary operand types when both sides are known
        // Only check if the receiver type actually defines the operator (avoids
        // duplicate warnings when the selector is already unknown).
        //
        // `binary_operand_check_ran` tracks whether
        // `check_binary_operand_types` actually validated this argument —
        // not merely whether it was called. `check_binary_operand_types`
        // returns `false` for Known/Known shapes it has no bespoke logic for
        // (e.g. `String>>,`, `Integer>>**` — any binary selector outside
        // +-*/ arithmetic, </>/<=/>= comparison, or `++` concat on String),
        // so those must still fall through to the generic
        // `check_argument_types` below, exactly like a `Union` argument
        // that fails the Known/Known destructure entirely.
        let mut binary_operand_check_ran = false;
        if let MessageSelector::Binary(op) = selector {
            if let (
                Some(recv_class),
                Some(
                    arg @ (InferredType::Known { .. }
                    | InferredType::Singleton { .. }
                    | InferredType::Negation { .. }
                    | InferredType::TypeVar { .. }),
                ),
            ) = (receiver_ty.selector_class(), arg_types.first())
            {
                // A symbol-literal receiver is typed as the singleton `#name`;
                // its operators resolve on `Symbol` (BT-3928).
                if hierarchy.resolves_selector(recv_class, selector_name) {
                    // Collect origin info for the argument expression
                    let arg_origin = arguments.first().and_then(|arg_expr| {
                        if let Expression::Identifier(ident) = arg_expr {
                            env.get_local_origin(&ident.name)
                                .map(|o| (o.description.clone(), Some(o.span)))
                        } else {
                            None
                        }
                    });
                    binary_operand_check_ran = self.check_binary_operand_types(
                        receiver_ty,
                        op,
                        arg,
                        span,
                        hierarchy,
                        arg_origin.as_ref(),
                    );
                }
            }
            // BT-4023: `anException =:= #sym` (either order) is always false.
            if let Some(arg) = arguments.first() {
                self.check_exception_symbol_comparison(
                    op,
                    receiver,
                    receiver_ty,
                    arg,
                    arg_types.first(),
                    span,
                    hierarchy,
                );
            }
        }

        // BT-4257: a provably raw Binary compared with, or looked up
        // against, a String never matches.
        self.check_binary_string_compare(
            receiver,
            receiver_ty,
            selector,
            arguments,
            arg_types,
            span,
            env,
        );

        binary_operand_check_ran
    }

    /// A send to a class reference (`Foo bar`, `Erlang lists`): class-side
    /// argument and construction-site checks, then class-side dispatch.
    fn infer_class_reference_send(
        &mut self,
        ctx: &SendCtx<'_>,
        name: &crate::ast::Identifier,
        package: Option<&crate::ast::Identifier>,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendCtx {
            selector,
            span,
            hierarchy,
            ..
        } = *ctx;
        let class_name = &name.name;

        // ADR 0127 §3 "Name resolution": `json@Parser` where this hierarchy
        // only describes another package's `Parser` — nothing to check
        // against, and the user's same-named class must not capture it.
        if !hierarchy.describes_reference(class_name, package.map(|p| p.name.as_str())) {
            return InferredType::Dynamic(DynamicReason::Unknown);
        }

        // ADR 0075: `Erlang <module>` — return ErlangModule<module_name> type
        // to enable FFI call type inference on the outer message send.
        // Class protocol selectors (class, new, superclass, etc.)
        // must NOT be intercepted as module lookups — they are handled by
        // normal class-side dispatch. Package-qualified references
        // (`json@Erlang lists`) are excluded too — they name a package-scoped
        // class, not the compiler's built-in FFI bridge. Both rules are
        // centralized in `crate::ffi_receiver` (mirrored here via
        // `is_class_protocol_selector` since this call site splits the
        // receiver/selector apart rather than holding the combined send).
        if class_name == "Erlang"
            && package.is_none()
            && let MessageSelector::Unary(module_name) = selector
            && !super::is_class_protocol_selector(module_name)
        {
            // Static module name: `Erlang lists` → ErlangModule<lists>
            return InferredType::Known {
                class_name: EcoString::from(WellKnownClass::ErlangModule.as_str()),
                type_args: vec![InferredType::Known {
                    class_name: module_name.clone(),
                    type_args: vec![],
                    provenance: crate::semantic_analysis::type_checker::TypeProvenance::Inferred(
                        span,
                    ),
                }],
                provenance: crate::semantic_analysis::type_checker::TypeProvenance::Inferred(span),
            };
        }
        // Class protocol selector or dynamic module: fall through to
        // normal class-side dispatch.

        self.check_class_side_call(ctx, class_name, arg_types, env)
    }

    /// The checks a class-side send to `class_name` runs, once its receiver is
    /// resolved: the argument types, the ADR 0104 `spawnWith: #{...}` literal-map
    /// keys, the ADR 0124 Value (`new`, `new: #{...}`) and Actor (`spawn`,
    /// `spawnWith: #{...}`) construction-site definite-assignment checks, then
    /// the class-side lookup that types the send. Shared by a class reference,
    /// a `Meta{C}`-typed receiver and a class-method `self`.
    fn check_class_side_call(
        &mut self,
        ctx: &SendCtx<'_>,
        class_name: &EcoString,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendCtx {
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        self.check_argument_types(
            class_name,
            selector_name,
            arg_types,
            span,
            hierarchy,
            true,
            Some(arguments),
            Some(env),
            &[],
        );
        self.check_construction_names_internal_field(
            class_name,
            selector_name,
            arguments,
            hierarchy,
        );
        self.check_spawn_with_map_keys(class_name, selector_name, arguments, hierarchy);
        self.check_new_map_values(class_name, selector_name, arguments, hierarchy, env);
        self.check_value_construction_definite_assignment(
            class_name,
            selector_name,
            arguments,
            span,
            hierarchy,
        );
        self.check_actor_construction_definite_assignment(
            class_name,
            selector_name,
            arguments,
            span,
            hierarchy,
        );
        // `super` runs with the live receiver: the method is looked up on the
        // superclass (`class_name`), but `Self` is still the sending class.
        let self_class =
            Self::super_sender(ctx.receiver, env).map_or_else(|| class_name.clone(), |me| me.0);
        self.check_class_side_send(
            class_name,
            &self_class,
            selector_name,
            span,
            hierarchy,
            arg_types,
        )
    }

    /// For a `super` send, the class and type arguments of the `self` that
    /// sends it — what `Self` denotes in the answer of the inherited method.
    fn super_sender(
        receiver: &Expression,
        env: &TypeEnv,
    ) -> Option<(EcoString, Vec<InferredType>)> {
        if !receiver.is_super() {
            return None;
        }
        match env.get_local("self") {
            Some(InferredType::Known {
                class_name,
                type_args,
                ..
            }) => Some((class_name, type_args)),
            _ => None,
        }
    }

    /// ADR 0083: a send to a receiver whose inferred type is the metatype
    /// `Meta{C}` routes to class-side lookup on `C`, then falls back to the
    /// metaclass-tower instance protocol.
    fn infer_meta_receiver_send(
        &mut self,
        ctx: &SendCtx<'_>,
        meta_class: &EcoString,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendCtx {
            selector,
            selector_name,
            hierarchy,
            ..
        } = *ctx;
        // The equality/identity comparison operators (`==`, `=:=`,
        // `/=`, `=/=`) are value/identity comparisons every object —
        // including a class object — supports at runtime via the universal
        // `Object`/`ProtoObject` protocol, but they are not modelled as
        // hierarchy methods. Routing them through class-side DNU lookup
        // would emit a false `C class does not understand '=:='` (it broke
        // `x class =:= Foo` narrowing). Treat ONLY these comparison
        // selectors as Boolean-returning without a class-side check —
        // matching the pre-0083 behaviour where `Self class` was Dynamic.
        // Other binary selectors (e.g. `+`) must fall through to normal
        // class-side / tower lookup (and DNU if unresolved); typing
        // `SomeClass + 1` as Boolean would be wrong and suppress the DNU.
        if let MessageSelector::Binary(op) = selector
            && is_equality_operator(op)
        {
            return InferredType::known("Boolean");
        }
        // `aClass class` is the metaclass of the class object. The static
        // hierarchy doesn't track per-class metaclasses precisely, so fall
        // back to the `Metaclass` tower class.
        if selector.well_known() == Some(WellKnownSelector::Class) {
            return InferredType::known("Metaclass");
        }
        let class_side = self.check_class_side_call(ctx, meta_class, arg_types, env);
        // ADR 0083: when no class-side method on `C` defined the result, a
        // class object still responds to its metaclass-tower *instance*
        // protocol (`Metaclass → Class → Behaviour → Object → ProtoObject`)
        // at runtime — e.g. `Behaviour>>name -> Symbol`,
        // `Behaviour>>superclass`. `check_class_side_send` only propagates
        // `-> Never` from that chain (to avoid false DNUs on class
        // *literals*); for a metatype-typed receiver we know the value is a
        // class object, so apply the tower instance method's declared
        // return type. Only overrides a Dynamic result, never a concrete
        // class-side answer.
        if matches!(class_side, InferredType::Dynamic(_))
            && let Some(ty) = Self::class_object_tower_return(
                selector_name,
                hierarchy,
                &InferredType::meta(meta_class.clone()),
            )
        {
            return ty;
        }
        class_side
    }

    /// ADR 0144: a send to a `P class` receiver resolves against `P`'s
    /// `class` requirements, then the class-object protocol every class
    /// answers.
    fn infer_protocol_meta_receiver_send(
        &mut self,
        ctx: &SendCtx<'_>,
        protocol_name: &EcoString,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendCtx {
            selector,
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        if let MessageSelector::Binary(op) = selector
            && is_equality_operator(op)
        {
            return InferredType::known("Boolean");
        }
        if selector.well_known() == Some(WellKnownSelector::Class) {
            return InferredType::known("Metaclass");
        }
        self.infer_protocol_meta_send(
            protocol_name,
            selector_name,
            arg_types,
            arguments,
            span,
            hierarchy,
            env,
        )
    }

    /// A send to `self` / `super` inside a class method checks class-side
    /// methods (against the superclass for `super`, BT-4001).
    fn infer_class_method_self_send(
        &mut self,
        ctx: &SendCtx<'_>,
        class_name: &EcoString,
        arg_types: &[InferredType],
        env: &mut TypeEnv,
    ) -> InferredType {
        let SendCtx {
            in_abstract_method, ..
        } = *ctx;
        if !in_abstract_method {
            return self.check_class_side_call(ctx, class_name, arg_types, env);
        }
        InferredType::Dynamic(DynamicReason::DynamicReceiver)
    }

    /// An instance-side send on a `Known` receiver. `Break` carries the
    /// inferred type once resolved; `Continue(unannotated)` falls through to
    /// the general tail, `unannotated` recording that a solo
    /// `ifTrue:`/`ifFalse:` found a method with no declared return type.
    fn infer_known_receiver_send(
        &mut self,
        ctx: &SendCtx<'_>,
        class_name: &EcoString,
        type_args: &[InferredType],
        arg_types: &[InferredType],
        binary_operand_check_ran: bool,
        env: &mut TypeEnv,
    ) -> ControlFlow<InferredType, bool> {
        let SendCtx {
            receiver,
            selector,
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        // In class methods, self sends should check class-side methods,
        // and so should `super` sends — against the superclass, which is
        // `receiver_ty` for `super` (BT-4001).
        if Self::is_class_method_self_or_super(receiver, env) {
            return ControlFlow::Break(
                self.infer_class_method_self_send(ctx, class_name, arg_types, env),
            );
        }

        // ADR 0075: FFI call type inference for ErlangModule<module_name>.
        // When the receiver is typed as ErlangModule with a known module name
        // (from `Erlang lists` or a variable assigned from one), extract the
        // Erlang function name and arity, then look up in NativeTypeRegistry.
        // Class protocol selectors (class, new, printString, etc.)
        // and binary selectors (==, etc.) on ErlangModule instances must use
        // normal dispatch, not FFI lookup.
        if WellKnownClass::from_str(class_name) == Some(WellKnownClass::ErlangModule)
            && !super::is_class_protocol_selector(selector_name)
            && !matches!(selector, MessageSelector::Binary(_))
        {
            return ControlFlow::Break(
                self.infer_ffi_call(type_args, selector, arguments, arg_types, span, hierarchy),
            );
        }

        // ADR 0075 amendment: literal-index tuple access.
        // `aTuple at: <literal int>` on a `Tuple(T1, …, Tn)` with known
        // positional element types infers the element type at that 1-based
        // index. A non-literal index, an out-of-range literal, or a bare
        // `Tuple` (no type_args) falls through to normal dispatch (Dynamic),
        // so this never produces a false positive.
        if let Some(elem_ty) =
            Self::infer_literal_index_tuple_at(class_name, selector_name, type_args, arguments)
        {
            self.check_instance_selector(
                ctx.receiver_ty,
                class_name,
                selector_name,
                span,
                hierarchy,
            );
            return ControlFlow::Break(elem_ty);
        }

        let (resolve_class, via_object, protocol_signature) = self.check_known_send_args(
            ctx,
            class_name,
            type_args,
            arg_types,
            binary_operand_check_ran,
            env,
        );
        // BT-6526: one of a protocol receiver's own selectors answers the
        // return type the protocol declares for it.
        if let Some(signature) = protocol_signature {
            return ControlFlow::Break(self.protocol_send_return_type(
                &signature,
                ctx.receiver_ty,
                class_name,
                type_args,
                arg_types,
                hierarchy,
            ));
        }
        self.known_receiver_return_type(
            ctx,
            &KnownRecv {
                class_name,
                type_args,
                resolve_class: &resolve_class,
                via_object,
            },
            Self::super_sender(receiver, env).as_ref(),
            arg_types,
        )
    }

    /// Validates a `Known` receiver's selector and argument types and
    /// answers the class its method set is looked up through (`Object` for a
    /// protocol receiver's universal selector, `Symbol` for a singleton) and
    /// whether the send resolves via `Object`, plus the protocol signature
    /// a protocol receiver's own selector resolves against (BT-6526).
    fn check_known_send_args(
        &mut self,
        ctx: &SendCtx<'_>,
        class_name: &EcoString,
        type_args: &[InferredType],
        arg_types: &[InferredType],
        binary_operand_check_ran: bool,
        env: &mut TypeEnv,
    ) -> (EcoString, bool, Option<ProtocolSignature>) {
        let SendCtx {
            receiver,
            selector,
            selector_name,
            arguments,
            span,
            hierarchy,
            ..
        } = *ctx;
        // Validation routes ALL singleton receivers (including binary sends)
        // through `Symbol` — that is fine: `Symbol` understands `=:=`/`=`, so
        // no spurious DNU, and the impossible-comparison hint fires
        // via the Dynamic fall-through below, not via validation. Only the
        // *inference* redirect (`resolve_class`) excludes binary sends.
        self.check_instance_selector(ctx.receiver_ty, class_name, selector_name, span, hierarchy);
        // A singleton receiver (`#text`) is a subtype of
        // `Symbol` but not itself in the hierarchy, so method lookup and
        // argument/return-type inference would otherwise fall through to
        // Dynamic — losing the inference it had when typed `Symbol`. Resolve
        // its protocol through `Symbol`, mirroring the singleton-union member
        // handling. `class_name` (`#text`) is still used for
        // `Self` returns and user-facing messages.
        //
        // Binary sends are excluded: an equality op on a singleton receiver
        // (`#west =:= unionVar`) must fall through to the
        // statically-decidable-comparison hint below rather than
        // short-circuiting on `Symbol`'s `=:=`.
        //
        // A protocol receiver's non-protocol selector that every object
        // answers (`printString`, `respondsTo:`) resolves through
        // `Object`'s method table for its argument and return types
        // (BT-4594). This includes binary sends: `p = x` on a protocol
        // receiver infers `Object`'s `Boolean` rather than `Dynamic` —
        // the singleton exclusion above does not apply.
        let via_object = self.protocol_send_resolution(class_name, selector_name, hierarchy)
            == Some(ProtocolSendResolution::Object);
        let protocol_signature =
            self.protocol_instance_signature(class_name, selector_name, type_args, hierarchy);
        let resolve_class: EcoString = if via_object {
            EcoString::from(WellKnownClass::Object.as_str())
        } else if !matches!(selector, MessageSelector::Binary(_))
            && matches!(ctx.receiver_ty, InferredType::Singleton { .. })
        {
            EcoString::from("Symbol")
        } else {
            class_name.clone()
        };
        // Skip argument type check for binary messages only when
        // `check_binary_operand_types` already ran above (the Known/Known
        // case) — it provides more specific warnings for
        // arithmetic/comparison/concat. When the argument's
        // inferred type didn't match that Known/Known pattern (e.g. a
        // `Union` like `String | Nil`), fall back to the generic
        // `check_argument_types` so the argument still gets *some*
        // coverage instead of none.
        if !matches!(selector, MessageSelector::Binary(_)) || !binary_operand_check_ran {
            // ADR 0126 §6: known-remote provenance of the receiver —
            // the only `check_argument_types` call site with the raw
            // receiver expression on hand (every other call site sends
            // `self`, a class reference, or a metatype, none of which
            // is ever known-remote).
            let receiver_known_remote = known_remote::classify(receiver, &|id| {
                env.known_remote(&EnvKey::local(id.name.clone()))
            });
            self.check_argument_types_with_known_remote(
                &resolve_class,
                selector_name,
                arg_types,
                span,
                hierarchy,
                false,
                Some(arguments),
                Some(env),
                type_args,
                receiver_known_remote.as_ref(),
                receiver.is_self_or_super(),
            );
            // A protocol receiver's own selector: the protocol's parameter
            // types, as a class's method's are checked above (BT-6526).
            if let Some(signature) = &protocol_signature {
                let subst: std::collections::HashMap<EcoString, InferredType> = signature
                    .subst
                    .iter()
                    .map(|(param, ty)| (param.clone(), Self::widen_singleton_type_arg(ty)))
                    .collect();
                self.check_args_against_param_types(
                    class_name,
                    selector_name,
                    arg_types,
                    &signature.method.param_types,
                    &subst,
                    span,
                    hierarchy,
                    Some(arguments),
                    Some(env),
                );
            }
        }

        (resolve_class, via_object, protocol_signature)
    }

    /// The return type of a `Known` receiver's send, from the method found
    /// on `recv.resolve_class`, the block-value convention or the return
    /// types inferred earlier in this pass. `Continue(unannotated)` when none
    /// resolves it.
    fn known_receiver_return_type(
        &self,
        ctx: &SendCtx<'_>,
        recv: &KnownRecv<'_>,
        super_sender: Option<&(EcoString, Vec<InferredType>)>,
        arg_types: &[InferredType],
    ) -> ControlFlow<InferredType, bool> {
        let SendCtx {
            selector,
            selector_name,
            arguments,
            hierarchy,
            ..
        } = *ctx;
        let KnownRecv {
            class_name,
            type_args,
            resolve_class,
            ..
        } = *recv;
        let mut known_method_unannotated_return = false;
        if let Some(method) = hierarchy.find_method(resolve_class, selector_name) {
            if let Some(ref ret_ty) = method.return_type {
                return ControlFlow::Break(self.declared_return_type(
                    ctx,
                    recv,
                    super_sender,
                    method,
                    ret_ty,
                    arg_types,
                ));
            }

            // `ret_ty` is None — the method exists but declares
            // no return type. For `Boolean>>ifTrue:`/`ifFalse:` this is
            // by design (see `boolean.bt`): a solo `ifTrue:`/`ifFalse:`
            // on an unnarrowed `Boolean` receiver can't soundly promise
            // `R` (the sibling branch — e.g. `False>>ifTrue:` — returns
            // `self` without invoking the block), but collapsing all the
            // way to `Dynamic` is more conservative than necessary: the
            // sound type is the union of that `Boolean` self-branch and
            // the block's own return type. Mirrors
            // `if_nil_solo_union_ret_ty`'s fix for `ifNil:`/`ifNotNil:`.
            if let Some(ty) = Self::if_true_false_solo_boolean_ret_ty(
                selector_name,
                resolve_class,
                arguments,
                arg_types,
                hierarchy,
            ) {
                return ControlFlow::Break(ty);
            }

            // Only reclassify the terminal Dynamic fallback's reason for
            // the `ifTrue:`/`ifFalse:` family this issue targets — other
            // deliberately-unannotated methods (e.g. `Block>>on:do:`,
            // whose return type is a separate, unresolved soundness gap
            // predating this fix) keep the pre-existing `DynamicReceiver`
            // reason so they don't newly start firing the "Dynamic in
            // typed class" warning as a side effect of this narrower fix.
            if matches!(
                selector.well_known(),
                Some(WellKnownSelector::IfTrue | WellKnownSelector::IfFalse)
            ) {
                known_method_unannotated_return = true;
            }
        }

        if WellKnownClass::Block.is(class_name)
            && let Some(result) = Self::block_send_result(
                type_args,
                selector.well_known(),
                arg_types,
                &self.cx(hierarchy),
            )
        {
            return ControlFlow::Break(result);
        }

        // Fall back to return types inferred earlier in this same pass.
        // Method bodies are processed before top-level expressions, so inferred
        // return types are available for chain resolution without a second pass.
        // Return the full InferredType from the cache, preserving
        // type_args so callers see e.g. List(String) instead of bare List.
        let key = (class_name.clone(), selector_name.clone(), false);
        if let Some(ret_ty) = self.inferred_return_for_callers(&key) {
            return ControlFlow::Break(ret_ty.clone());
        }

        ControlFlow::Continue(known_method_unannotated_return)
    }

    /// The result type of a `Known` receiver's send when the method found
    /// declares a return type: `Self`, `Self class`, `X class`, `Never`,
    /// generic substitution or the plain resolved type.
    ///
    /// `super_sender` is set for a `super` send. The method is found, and its
    /// generic types resolved, on the superclass (`recv`), but it runs on the
    /// sender's `self`, which is what `Self` denotes.
    fn declared_return_type(
        &self,
        ctx: &SendCtx<'_>,
        recv: &KnownRecv<'_>,
        super_sender: Option<&(EcoString, Vec<InferredType>)>,
        method: &MethodInfo,
        ret_ty: &DeclaredType,
        arg_types: &[InferredType],
    ) -> InferredType {
        let SendCtx {
            receiver_ty,
            selector,
            hierarchy,
            ..
        } = *ctx;
        let KnownRecv {
            class_name,
            type_args,
            resolve_class,
            via_object,
        } = *recv;
        let sender_ty = super_sender.map(|(sender, sender_args)| InferredType::Known {
            class_name: sender.clone(),
            type_args: sender_args.clone(),
            provenance: crate::semantic_analysis::type_checker::TypeProvenance::Inferred(ctx.span),
        });
        // ADR 0104 Phase 3: `withTimeout:` return-type
        // transparency. The generated-builtins table records the
        // static return type `TimeoutProxy`, but the proxy is
        // transparent — it forwards every message to the wrapped
        // actor and a timed-out call *raises* rather than returning,
        // so method return types are unchanged. Typing the result as
        // the opaque `TimeoutProxy` would make every forwarded
        // selector (`slowDb query: sql`) `Dynamic`. Instead, a
        // `withTimeout:` send on a receiver of static type `C` is
        // typed as `C` (with its type args preserved), so forwarded
        // calls resolve the wrapped class's real return types. The
        // table can only hold a static string, so the transparency
        // rule is applied here. Restricted to `Actor` and its
        // subclasses (`is_actor_subclass` returns true for the base
        // `Actor` itself too) so the rule's correctness is an explicit
        // constraint, not an implicit consequence of `TimeoutProxy`
        // being inaccessible from user code (a user
        // `withTimeout: -> TimeoutProxy` on a non-Actor class would
        // otherwise be silently retyped).
        if selector.well_known() == Some(WellKnownSelector::WithTimeout)
            && matches!(ret_ty, DeclaredType::Simple(n) if n == "TimeoutProxy")
            && hierarchy.is_actor_subclass(resolve_class)
        {
            return sender_ty.unwrap_or_else(|| receiver_ty.clone());
        }

        // `Self` resolves to the static receiver class (with type args).
        // A symbol singleton is not a class, so its `Self` is the receiver
        // type itself (`InferredType::known` refuses a `#name`).
        let self_ty = if matches!(receiver_ty, InferredType::Singleton { .. }) {
            receiver_ty.clone()
        } else if type_args.is_empty() {
            InferredType::known(class_name.clone())
        } else {
            InferredType::Known {
                class_name: class_name.clone(),
                type_args: type_args.to_vec(),
                provenance: crate::semantic_analysis::type_checker::TypeProvenance::Substituted(
                    crate::source_analysis::Span::default(),
                ),
            }
        };
        // ADR 0083: `Self class` is the receiver's class object. A protocol
        // receiver's class is some class conforming to it: the protocol
        // metatype (ADR 0144), not the `Object class` its signature came
        // from. For a singleton receiver `resolve_class` is `Symbol`, so
        // `#text class` is `Symbol class`, not a phantom `Meta("#text")`.
        let self_class = if via_object {
            InferredType::protocol_meta(class_name.clone())
        } else {
            InferredType::meta(resolve_class.clone())
        };
        let mut site = ReturnSite {
            self_ty,
            nested_self: receiver_ty,
            self_class,
            subst_class: resolve_class,
            type_args,
            class_subst: None,
        };
        if let (Some(sender_ty), Some((sender, sender_args))) = (&sender_ty, super_sender) {
            site.self_ty = sender_ty.clone();
            site.nested_self = sender_ty;
            site.self_class = InferredType::meta(sender.clone());
            // `Self(T1, …)` rebuilds the receiver's own type arguments, so it
            // is positioned against the sender's parameters.
            if matches!(ret_ty, DeclaredType::SelfApplied(_)) {
                site.subst_class = sender;
                site.type_args = sender_args;
            }
        }
        self.resolve_declared_return(method, ret_ty, &site, arg_types, hierarchy)
    }

    /// The result type of a message between two numbers, which depends on the
    /// argument as no declared return type can (BT-6847):
    ///
    /// * an argument that is not a number is sent the reflected hook
    ///   (ADR 0116), so the send has the hook's declared type;
    /// * otherwise the operands decide, by [`NumberResult`];
    /// * a union argument answers the union over its members.
    ///
    /// `None` leaves the declared type: for a method that is not `Number`'s,
    /// `Integer`'s or `Float`'s own (an override keeps what it declares), one
    /// the rule does not cover, and an argument it says nothing about
    /// (`Dynamic`, or a class with no hook, which is reported elsewhere).
    fn number_send_return(
        &self,
        method: &MethodInfo,
        ret_ty: &DeclaredType,
        site: &ReturnSite<'_>,
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> Option<InferredType> {
        let [arg_ty] = arg_types else {
            return None;
        };
        // Instance side only: no number class has a class-side operator, `min:` or `max:`.
        NumberKind::builtin(&method.defined_in)?;
        if let InferredType::Union { members, .. } = arg_ty {
            // `nil` answers nothing (the send raises), as for a union receiver.
            let answers: Vec<Option<InferredType>> = members
                .iter()
                .filter(|member| {
                    !member
                        .as_known()
                        .and_then(|name| WellKnownClass::from_str(name))
                        .is_some_and(WellKnownClass::is_nil_class)
                })
                .map(|member| {
                    let arg = std::slice::from_ref(member);
                    self.number_send_return(method, ret_ty, site, arg, hierarchy)
                })
                .collect();
            if answers.iter().all(Option::is_none) {
                return None;
            }
            // A member the rule says nothing about answers the declared type.
            let DeclaredType::Simple(declared) = ret_ty else {
                return None;
            };
            let answers: Vec<InferredType> = answers
                .into_iter()
                .map(|ty| ty.unwrap_or_else(|| InferredType::known(declared.clone())))
                .collect();
            return Some(join_numbers(&answers));
        }

        let arg_class = arg_ty.selector_class()?;
        if let Some(hook) =
            Self::reflected_hook(hierarchy, site.subst_class, &method.selector, arg_class)
        {
            let name = EcoString::from(arg_class);
            // A hook with no declared type answers Dynamic, never the numeric
            // operator's own type.
            return Some(self.union_member_return_type(
                &UnionMember {
                    member: arg_ty,
                    name: &name,
                    resolve_name: arg_class,
                    is_protocol_object: false,
                },
                &hook.selector,
                &[],
                &[InferredType::known(site.subst_class)],
                hierarchy,
            ));
        }

        let result = NumberResult::of(&method.selector)?;
        let arg_kind = NumberKind::of(arg_class, hierarchy)?;
        match result {
            NumberResult::Widened => {
                let DeclaredType::Simple(declared) = ret_ty else {
                    return None;
                };
                let declared = NumberKind::builtin(declared)?;
                let widened = declared.widened_by(arg_kind);
                (widened != declared).then(|| InferredType::known(widened.class_name()))
            }
            NumberResult::OneOfOperands => {
                Some(join_numbers(&[site.self_ty.clone(), arg_ty.clone()]))
            }
        }
    }

    /// The one resolution of a method's declared return type to an
    /// [`InferredType`] for a receiver described by `site`: `Self`,
    /// `Self class`, `X class`, `Never`, generic and method-local
    /// substitution, unresolved type-variable placeholders, and the plain
    /// resolved type. Bare, union-member and `nil` receivers all go through
    /// here, so they cannot drift (BT-6331).
    fn resolve_declared_return(
        &self,
        method: &MethodInfo,
        ret_ty: &DeclaredType,
        site: &ReturnSite<'_>,
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        if let Some(ty) = self.number_send_return(method, ret_ty, site, arg_types, hierarchy) {
            return ty;
        }
        match ret_ty {
            DeclaredType::SelfType => return site.self_ty.clone(),
            DeclaredType::SelfClass => return site.self_class.clone(),
            // ADR 0083: `X class` is the metatype of the named class. An
            // unregistered `X` falls through to the resolver below, so the
            // member still contributes a type.
            DeclaredType::ClassOf(meta_class) if hierarchy.has_class(meta_class) => {
                return InferredType::meta(meta_class.clone());
            }
            // `Never` is the bottom type (divergent methods).
            DeclaredType::Simple(n)
                if WellKnownClass::from_str(n) == Some(WellKnownClass::Never) =>
            {
                return InferredType::Never;
            }
            _ => {}
        }

        // Compose the substitution through the inheritance chain (ADR 0068
        // Phase 1b), then bind method-local type params from the arguments
        // (any parametric param type: Block, Result, Array, ...).
        let subst = site.class_subst.cloned().unwrap_or_else(|| {
            Self::build_inherited_substitution_map(
                &self.resolution_context(hierarchy),
                hierarchy,
                site.subst_class,
                site.type_args,
                &method.defined_in,
            )
        });
        let method_subst = Self::infer_method_local_params(
            method,
            arg_types,
            &subst,
            hierarchy,
            &method.defined_in,
            self.alias_registry.as_deref(),
        );

        if let DeclaredType::SelfApplied(arguments) = ret_ty {
            let merged =
                type_resolver::merge_substitutions(&subst, &method_subst, Some(site.nested_self));
            let resolved: Vec<InferredType> = arguments
                .iter()
                .map(|arg| {
                    // A method-local parameter an argument bound keeps what
                    // it was bound to, the caller's own type variable
                    // included, as in an ordinary generic return.
                    let bound = matches!(arg, DeclaredType::Simple(n) if merged.contains_key(n));
                    match self.resolution_context(hierarchy).resolve_declared_type(
                        arg,
                        &merged,
                        self.protocol_registry.as_deref(),
                        TypeStringContext::Substitution,
                    ) {
                        // A method-local parameter no argument bound (an
                        // untyped block): unknown, so `Foo(Dynamic)`.
                        InferredType::TypeVar { .. } if !bound => {
                            InferredType::Dynamic(DynamicReason::Unknown)
                        }
                        other => other,
                    }
                })
                .collect();
            return Self::self_applied_return(hierarchy, site, &method.defined_in, resolved);
        }

        // Substitute when there are type args, method-local params, or a
        // `Self` nested inside a generic/union that must become the receiver
        // type (with its type args, via the reserved `Self` key).
        if !subst.is_empty()
            || !method_subst.is_empty()
            || Self::declared_type_contains_self(ret_ty)
        {
            return self.resolution_context(hierarchy).resolve_declared_type(
                ret_ty,
                &type_resolver::merge_substitutions(&subst, &method_subst, Some(site.nested_self)),
                self.protocol_registry.as_deref(),
                TypeStringContext::Substitution,
            );
        }

        // An unresolved type param (`E`, `T`, `V`) falls back to Dynamic so
        // downstream sends get no false DNU warnings.
        if let DeclaredType::Simple(n) = ret_ty
            && matches!(
                type_resolver::resolve_bare_declared_name(n, hierarchy),
                InferredType::TypeVar { .. }
            )
        {
            return InferredType::Dynamic(DynamicReason::Unknown);
        }

        // The centralised structured resolver preserves parameterised types
        // (`List(String)` keeps its element type), unions, nested generics
        // and cross-file aliases.
        self.resolution_context(hierarchy).resolve_declared_type(
            ret_ty,
            &type_resolver::SubstitutionMap::new(),
            self.protocol_registry.as_deref(),
            TypeStringContext::Declared,
        )
    }

    /// The type a `-> Self(T1, …, Tn)` declared on `declaring_class` gives
    /// for the receiver `site`, the `Ti` already resolved to `arguments`:
    /// the receiver's class with the declaring class's parameters replaced
    /// where they land, the bare receiver for an unparameterised one, or the
    /// declaring class re-parameterised (see [`SelfAppliedTarget`]).
    fn self_applied_return(
        hierarchy: &ClassHierarchy,
        site: &ReturnSite<'_>,
        declaring_class: &EcoString,
        arguments: Vec<InferredType>,
    ) -> InferredType {
        let provenance = crate::semantic_analysis::type_checker::TypeProvenance::Substituted(
            crate::source_analysis::Span::default(),
        );
        match Self::self_applied_target(hierarchy, site.subst_class, declaring_class) {
            SelfAppliedTarget::Receiver(positions) => {
                let class_name = match &site.self_ty {
                    InferredType::Known { class_name, .. } => class_name.clone(),
                    _ => EcoString::from(site.subst_class),
                };
                let arity = hierarchy
                    .get_class(site.subst_class)
                    .map_or(0, |info| info.type_params.len());
                let mut type_args: Vec<InferredType> = (0..arity)
                    .map(|i| {
                        site.type_args
                            .get(i)
                            .cloned()
                            .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown))
                    })
                    .collect();
                for (j, position) in positions.into_iter().enumerate() {
                    if let Some(slot) = type_args.get_mut(position) {
                        *slot = arguments
                            .get(j)
                            .cloned()
                            .unwrap_or(InferredType::Dynamic(DynamicReason::Unknown));
                    }
                }
                InferredType::Known {
                    class_name,
                    type_args,
                    provenance,
                }
            }
            SelfAppliedTarget::Raw => site.self_ty.clone(),
            SelfAppliedTarget::Declaring => InferredType::Known {
                class_name: declaring_class.clone(),
                type_args: arguments,
                provenance,
            },
        }
    }

    /// A protocol `class` requirement's declared parameter types, with any
    /// type naming one of the protocol's `type_params` erased to `None`
    /// (unchecked: there is no substitution context for a `P class`
    /// receiver).
    fn class_requirement_param_types(
        requirement: &ProtocolMethodRequirement,
        type_params: &[EcoString],
    ) -> Vec<Option<DeclaredType>> {
        requirement
            .param_types
            .iter()
            .map(|ty| ty.clone().filter(|ty| !ty.mentions_any(type_params)))
            .collect()
    }

    /// The signature a send of `selector` to a `P class` receiver
    /// (`ProtocolMeta{P}`, ADR 0144) resolves against — `P`'s own or
    /// inherited `class` requirement — as a [`MethodInfo`] defined in `P`,
    /// so block-argument parameter push-down
    /// ([`Self::infer_args_with_block_context`]) treats it like a class-side
    /// method. Parameter types are those [`Self::infer_protocol_meta_send`]
    /// checks the arguments against. `None` when `P` has no such requirement
    /// (or no registry is threaded).
    pub(in crate::semantic_analysis::type_checker) fn protocol_class_requirement_method(
        &self,
        protocol_name: &EcoString,
        selector: &str,
    ) -> Option<MethodInfo> {
        let registry = self.protocol_registry.as_deref()?;
        let info = registry.get(protocol_name)?;
        let requirement = info.find_class_requirement(selector)?;
        let type_params = info.type_params.clone();
        Some(MethodInfo {
            arity: requirement.arity,
            ..MethodInfo::synthesized(
                requirement.selector.clone(),
                protocol_name.clone(),
                requirement.judged_return_type(&type_params),
                Self::class_requirement_param_types(requirement, &type_params),
                None,
            )
        })
    }

    /// The signature a send of `selector` to a `P`-typed receiver with
    /// `type_args` resolves against, when `selector` is one of `P`'s own
    /// (required or provided) selectors — the same gate DNU validation uses
    /// ([`Self::protocol_send_resolution`]). `None` for any other receiver or
    /// selector (BT-6526).
    pub(in crate::semantic_analysis::type_checker) fn protocol_instance_signature(
        &self,
        protocol_name: &str,
        selector: &str,
        type_args: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> Option<ProtocolSignature> {
        if self.protocol_send_resolution(protocol_name, selector, hierarchy)
            != Some(ProtocolSendResolution::Protocol)
        {
            return None;
        }
        let info = self.protocol_registry.as_deref()?.get(protocol_name)?;
        let entry = info.find_instance_entry(selector)?;
        let (subst, unbound): (type_resolver::SubstitutionMap, Vec<EcoString>) =
            if !info.type_params.is_empty() && type_args.len() == info.type_params.len() {
                (
                    info.type_params
                        .iter()
                        .cloned()
                        .zip(type_args.iter().cloned())
                        .collect(),
                    Vec::new(),
                )
            } else {
                (
                    type_resolver::SubstitutionMap::new(),
                    info.type_params.clone(),
                )
            };
        let param_types = entry
            .param_types
            .iter()
            .map(|ty| ty.clone().filter(|ty| !ty.mentions_any(&unbound)))
            .collect();
        Some(ProtocolSignature {
            method: MethodInfo {
                arity: entry.arity,
                ..MethodInfo::synthesized(
                    entry.selector.clone(),
                    protocol_name,
                    entry.return_type.clone(),
                    param_types,
                    None,
                )
            },
            subst,
            unbound,
        })
    }

    /// The result type of a send resolved against a protocol `signature`:
    /// its declared return type, with `Self` the receiver (`receiver_ty`),
    /// `Self class` the protocol metatype (ADR 0144), and the protocol's
    /// type parameters bound from `type_args` (BT-6526).
    fn protocol_send_return_type(
        &self,
        signature: &ProtocolSignature,
        receiver_ty: &InferredType,
        protocol_name: &EcoString,
        type_args: &[InferredType],
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        let Some(ret_ty) = signature.method.return_type.as_ref() else {
            return InferredType::Dynamic(DynamicReason::UnannotatedReturn);
        };
        if ret_ty.mentions_any(&signature.unbound) {
            return InferredType::Dynamic(DynamicReason::Unknown);
        }
        self.resolve_declared_return(
            &signature.method,
            ret_ty,
            &ReturnSite {
                self_ty: receiver_ty.clone(),
                nested_self: receiver_ty,
                self_class: InferredType::protocol_meta(protocol_name.clone()),
                subst_class: protocol_name,
                type_args,
                class_subst: Some(&signature.subst),
            },
            arg_types,
            hierarchy,
        )
    }

    /// ADR 0144: type a send to a `P class` receiver — the class object of
    /// some class conforming to protocol `P`. Resolution order:
    ///
    /// 1. `P`'s `class` requirements, including those of protocols `P`
    ///    extends ([`ProtocolInfo::find_class_requirement`]): arguments are
    ///    checked against the requirement's declared parameter types and the
    ///    result is its declared return type (`Self` is an instance of some
    ///    conformer, i.e. `P`; `Self class` is `P class`). A signature naming
    ///    one of the protocol's type parameters is unchecked (`Dynamic`).
    /// 2. `new` with no such requirement: an instance of some
    ///    conformer, `P`.
    /// 3. The class-object protocol every class object answers
    ///    (`Metaclass` → `Class` → `Behaviour` → `Object`), as for a `Meta`
    ///    receiver (ADR 0083).
    ///
    /// A selector found in none of these is reported as not understood, at
    /// the hint severity a `:: P` instance receiver uses.
    ///
    /// [`ProtocolInfo::find_class_requirement`]: crate::semantic_analysis::protocol_registry::ProtocolInfo::find_class_requirement
    #[allow(clippy::too_many_arguments)]
    fn infer_protocol_meta_send(
        &mut self,
        protocol_name: &EcoString,
        selector: &str,
        arg_types: &[InferredType],
        arguments: &[Expression],
        span: Span,
        hierarchy: &ClassHierarchy,
        env: &TypeEnv,
    ) -> InferredType {
        let Some((requirement, type_params)) = self.protocol_registry.as_deref().and_then(|r| {
            r.get(protocol_name).map(|info| {
                (
                    info.find_class_requirement(selector).cloned(),
                    info.type_params.clone(),
                )
            })
        }) else {
            // Not a registered protocol (no registry threaded): unknown.
            return InferredType::Dynamic(DynamicReason::Unknown);
        };
        let receiver_display: EcoString = format!("{protocol_name} class").into();
        let instance_ty = InferredType::known(protocol_name.clone());

        if let Some(requirement) = requirement {
            let param_types = Self::class_requirement_param_types(&requirement, &type_params);
            self.check_args_against_param_types(
                &receiver_display,
                selector,
                arg_types,
                &param_types,
                &std::collections::HashMap::new(),
                span,
                hierarchy,
                Some(arguments),
                Some(env),
            );
            let Some(ref ret) = requirement.return_type else {
                return InferredType::Dynamic(DynamicReason::UnannotatedReturn);
            };
            let ret_ty = ret.clone();
            if ret_ty.mentions_any(&type_params) {
                return InferredType::Dynamic(DynamicReason::Unknown);
            }
            return match ret_ty {
                DeclaredType::SelfType => instance_ty,
                DeclaredType::SelfClass => InferredType::protocol_meta(protocol_name.clone()),
                _ => self.resolution_context(hierarchy).resolve_declared_type(
                    &ret_ty,
                    &type_resolver::merge_substitutions(
                        &type_resolver::SubstitutionMap::new(),
                        &type_resolver::SubstitutionMap::new(),
                        Some(&instance_ty),
                    ),
                    self.protocol_registry.as_deref(),
                    TypeStringContext::Declared,
                ),
            };
        }

        if selector == "new" {
            return instance_ty;
        }

        if hierarchy.resolves_selector("Metaclass", selector) {
            let metaclass: EcoString = "Metaclass".into();
            self.check_argument_types(
                &metaclass,
                selector,
                arg_types,
                span,
                hierarchy,
                false,
                Some(arguments),
                Some(env),
                &[],
            );
            return Self::class_object_tower_return(
                selector,
                hierarchy,
                &InferredType::protocol_meta(protocol_name.clone()),
            )
            .unwrap_or(InferredType::Dynamic(DynamicReason::UnannotatedReturn));
        }

        self.emit_unknown_selector_warning(
            protocol_name,
            protocol_name,
            selector,
            span,
            hierarchy,
            true,
            Severity::Hint,
            None,
            None,
        );
        InferredType::Dynamic(DynamicReason::DynamicReceiver)
    }

    /// ADR 0083: resolve a selector against the metaclass *tower* (the instance
    /// protocol a class object inherits: `Metaclass → Class → Behaviour →
    /// Object → ProtoObject`) and return its declared return type as an
    /// `InferredType`.
    ///
    /// Used to type sends on a metatype-typed receiver (`Meta{C}`) for
    /// selectors that aren't class methods of `C` but ARE understood by every
    /// class object — e.g. `name -> Symbol` (Behaviour), `superclass`,
    /// `printString -> String`. Returns `None` when the selector is not on the
    /// tower or carries no return annotation (the caller keeps the Dynamic
    /// fallback). Resolution starts at `Metaclass` so the whole chain is walked.
    ///
    /// `receiver_class_object` is the type of the receiver class object
    /// (`Meta{C}`, or `ProtocolMeta{P}` for ADR 0144). When the tower method
    /// returns `Self` / `Self class` — e.g. the identity method
    /// `Object>>yourself -> Self` — the receiver *is* the class object, so the
    /// result stays that type (this keeps
    /// `aClass yourself new` resolving class-side rather than collapsing to
    /// Dynamic).
    pub(in crate::semantic_analysis::type_checker) fn class_object_tower_return(
        selector: &str,
        hierarchy: &ClassHierarchy,
        receiver_class_object: &InferredType,
    ) -> Option<InferredType> {
        let method = hierarchy.find_method("Metaclass", selector)?;
        let ret_ty = method.return_type.as_ref()?;
        // `Self` / `Self class` on the tower refer to the class object itself.
        // For a metatype-typed receiver we know that object is `Meta{C}`, so
        // preserve the concrete metatype rather than dropping to Dynamic — this
        // keeps tower identity methods (`yourself`) chainable class-side.
        if matches!(ret_ty, DeclaredType::SelfType | DeclaredType::SelfClass) {
            return Some(receiver_class_object.clone());
        }
        if matches!(ret_ty, DeclaredType::Simple(n) if WellKnownClass::from_str(n) == Some(WellKnownClass::Never))
        {
            return Some(InferredType::Never);
        }
        if let DeclaredType::Simple(n) = ret_ty
            && matches!(
                type_resolver::resolve_bare_declared_name(n, hierarchy),
                InferredType::TypeVar { .. }
            )
        {
            return None;
        }
        // No alias registry threaded here: `ret_ty` comes from the built-in
        // Metaclass/Class/Behaviour/Object/ProtoObject tower, which never
        // declares an alias-typed return. A general follow-up that threaded
        // `alias_registry` through the other deferred call sites revisited
        // this one specifically and confirmed it stays
        // out of scope: the tower's method table is fixed, built-in, and
        // has no alias-typed entries to expand, so there is nothing for a
        // registry to do here.
        Some(type_resolver::resolve_declared_type_without_aliases(
            ret_ty,
            &type_resolver::SubstitutionMap::new(),
            None,
            TypeStringContext::Declared,
            Some(hierarchy),
        ))
    }

    /// Resolve a message send on a union-typed receiver.
    ///
    /// For each member type in the union:
    /// - **Nil (`UndefinedObject`)**: skipped for method resolution. The common
    ///   pattern `x :: T | Nil` means the user is expected to nil-check before
    ///   sending, matching `isNil` narrowing semantics.
    /// - **Dynamic**: handled conservatively (no warning, returns Dynamic).
    /// - **Known types with DNU override or unknown to hierarchy**: Dynamic.
    /// - **Known types**: resolved normally; return type collected.
    ///
    /// Warnings:
    /// - ALL non-nil members respond → no warning, return union of return types.
    /// - SOME non-nil members respond → DNU hint naming the non-responding members.
    /// - NO non-nil members respond → existing DNU warning.
    ///
    /// Note: the equality / identity comparison operators (`==`, `=:=`,
    /// `/=`, `=/=`) short-circuit to `Boolean` without per-member resolution
    /// (see the inline note). A member class that overrides `=:=` to return
    /// something other than `Boolean` would therefore still infer `Boolean`
    /// here — an intentional tradeoff matching the non-union `Meta` path, since
    /// these operators are part of the universal `Object`/`ProtoObject`
    /// protocol and are not modelled as per-class hierarchy methods.
    ///
    /// `union_alias` is the alias the union is the expansion of, if any; the
    /// DNU names it (ADR 0108, ADR 0164 §8).
    #[allow(clippy::too_many_lines)] // one block per kind of union member
    #[allow(clippy::too_many_arguments)] // the union's members and its alias name travel together
    pub(in crate::semantic_analysis::type_checker) fn infer_union_message_send(
        &mut self,
        members: &[InferredType],
        union_alias: Option<&EcoString>,
        selector: &str,
        arguments: &[Expression],
        arg_types: &[InferredType],
        span: Span,
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        // ADR 0147: a shape member answers every message as the
        // `Dictionary(K, V)` view it behaves as — resolved here, so it is
        // judged like any other `Known` member instead of falling into the
        // "no single class name" Dynamic arm below. What is left of a class
        // (`Symbol \ #a`) answers as the class (ADR 0102 §5), as it does when
        // it is the whole receiver (`normalise_send_receiver_ty`).
        let viewed_members: Vec<InferredType>;
        let members = if members.iter().any(|m| {
            matches!(
                m,
                InferredType::Shape { .. } | InferredType::Negation { .. }
            )
        }) {
            viewed_members = members
                .iter()
                .map(|m| {
                    let m = m.without_exclusion();
                    m.dictionary_view().unwrap_or_else(|| m.clone())
                })
                .collect();
            &viewed_members[..]
        } else {
            members
        };
        self.check_union_internal_access(members, selector, arguments, span, hierarchy);
        let mut missing_members: Vec<&InferredType> = Vec::new();
        let mut return_types: Vec<InferredType> = Vec::new();
        let mut responding_count: usize = 0;
        let mut uncertain_member_count: usize = 0;
        let has_nil = members.iter().any(|m| {
            m.as_known().is_some_and(|n| {
                WellKnownClass::from_str(n).is_some_and(WellKnownClass::is_nil_class)
            })
        });
        let has_dynamic = members
            .iter()
            .any(|m| matches!(m, InferredType::Dynamic(_)));
        if has_dynamic {
            return InferredType::Dynamic(DynamicReason::DynamicReceiver);
        }

        // The equality / identity comparison operators (`==`,
        // `=:=`, `/=`, `=/=`) are universal value/identity comparisons every
        // object supports at runtime via the `Object`/`ProtoObject` protocol,
        // but they are not modelled as per-class hierarchy methods. The
        // non-union `Meta` receiver path already special-cases them for
        // exactly this reason — mirror it here so a union receiver does not
        // spuriously report that a concrete member (e.g. `Integer does not
        // understand '=:='`) or a singleton member fails to understand the
        // operator. This also keeps the idiomatic `unionVar =:= #singleton`
        // narrowing guard warning-free. These selectors always
        // return `Boolean`.
        if is_equality_operator(selector) {
            return InferredType::known("Boolean");
        }

        for member in members {
            // An unbound type variable names no class, so it is an uncertain
            // member, like a class the hierarchy does not know.
            if matches!(member, InferredType::TypeVar { .. }) {
                uncertain_member_count += 1;
                return_types.push(InferredType::Dynamic(DynamicReason::DynamicReceiver));
                continue;
            }
            // Dynamic members: no warning, contribute Dynamic to return type.
            // A symbol singleton member is judged as the type the user wrote
            // (`#foo`), resolved through `Symbol` below.
            let Some(member_name) = &member.source_name() else {
                // Dynamic member — handled above, but nested unions could
                // still reach here; treat conservatively.
                return_types.push(InferredType::Dynamic(DynamicReason::DynamicReceiver));
                continue;
            };
            // Skip Nil (UndefinedObject) for method resolution.
            // Nil is expected to be guarded by `isNil` checks; emitting a DNU
            // warning for every `T | Nil` union is noisy and unhelpful.
            if WellKnownClass::from_str(member_name).is_some_and(WellKnownClass::is_nil_class) {
                continue;
            }
            // A singleton member (`#foo`) is a subtype of `Symbol` (see
            // the singleton-as-Symbol convention in `type_resolver`). Resolve its
            // method set through `Symbol` so inherited methods (`asString`,
            // `printString`, `=:=`, …) are visible. Without this, `#foo` looks
            // like an unknown class and is treated as an *uncertain* member,
            // which both poisons the union's return type with `Dynamic` (a
            // genuine responder like `=:=` then infers `Dynamic` instead of
            // `Boolean`) and downgrades genuine non-responder warnings to hints.
            // The original `member_name` (`#foo`) is still used for the
            // user-facing missing-selector message and for `Self`-typed returns.
            //
            // A protocol member follows the same rule as a bare protocol
            // receiver (BT-4594), rather than counting as an uncertain
            // unknown class: one of its own selectors responds with the
            // return type the protocol declares (as the bare `Known` path
            // infers it, BT-6526), a method every
            // object answers resolves through `Object`, and anything else is
            // a missing member, exactly as DNU validation reports it.
            let protocol_resolution =
                self.protocol_send_resolution(member_name, selector, hierarchy);
            let resolve_name: &str = match protocol_resolution {
                Some(ProtocolSendResolution::Protocol) => {
                    responding_count += 1;
                    let type_args: &[InferredType] = match member {
                        InferredType::Known { type_args, .. } => type_args,
                        _ => &[],
                    };
                    return_types.push(
                        match self.protocol_instance_signature(
                            member_name,
                            selector,
                            type_args,
                            hierarchy,
                        ) {
                            Some(signature) => self.protocol_send_return_type(
                                &signature,
                                member,
                                member_name,
                                type_args,
                                arg_types,
                                hierarchy,
                            ),
                            None => InferredType::Dynamic(DynamicReason::DynamicReceiver),
                        },
                    );
                    continue;
                }
                Some(ProtocolSendResolution::Unknown) => {
                    // Reported missing, but a conformer may override
                    // `doesNotUnderstand:`, so — like a bare protocol
                    // receiver — this member caps the union DNU at `Hint`
                    // and, like every other uncertain member, widens the
                    // send's type with `Dynamic`.
                    uncertain_member_count += 1;
                    missing_members.push(member);
                    return_types.push(InferredType::Dynamic(DynamicReason::DynamicReceiver));
                    continue;
                }
                Some(ProtocolSendResolution::Object) => WellKnownClass::Object.as_str(),
                None => member.selector_class().unwrap_or(member_name),
            };
            // ADR 0100 Rule 1: route this member's completeness
            // classification through the shared classifier instead of
            // re-deriving it — the two checks this replaced (unknown class,
            // instance-side DNU override) are a strict subset of what
            // `classify_receiver` folds in; a cross-file parent, a
            // parse-error-tainted surface, or the pre-WS3 dependency guard
            // now also downgrade a member to "uncertain" here, exactly as
            // they already do for a bare (non-union) receiver.
            if !receiver_knowledge::classify_receiver(resolve_name, hierarchy, false)
                .is_closed_complete()
                || Self::some_class_may_answer(resolve_name, selector, hierarchy)
            {
                uncertain_member_count += 1;
                return_types.push(InferredType::Dynamic(DynamicReason::DynamicReceiver));
                continue;
            }
            if hierarchy.resolves_selector(resolve_name, selector) {
                responding_count += 1;
                return_types.push(self.union_member_return_type(
                    &UnionMember {
                        member,
                        name: member_name,
                        resolve_name,
                        is_protocol_object: protocol_resolution
                            == Some(ProtocolSendResolution::Object),
                    },
                    selector,
                    arguments,
                    arg_types,
                    hierarchy,
                ));
            } else {
                missing_members.push(member);
                // Do NOT push Dynamic here — a non-responding member
                // should not widen the return type.  If *no* members respond,
                // `union_of(&[])` returns Dynamic as a fallback.
            }
        }

        // If nil was in the union and at least one
        // non-nil member responds, include nil's contribution to the return
        // type union.  If UndefinedObject responds to the selector (e.g.,
        // notNil, isNil, class), use its actual return type — this avoids
        // false `T | Nil` widening for methods that always return a definite
        // type.  If UndefinedObject does NOT respond, skip it: the nil case
        // is expected to be guarded by `isNil`/`notNil` checks, and adding
        // UndefinedObject here would create noisy false-positive type
        // warnings on every `T | Nil` union send.
        //
        // CodeRabbit on PR #2060: normalise the special return keywords
        // (`Self`, `Self class`, `Never`) the same way other union members are
        // normalised above, so an inherited `-> Self` selector resolves to
        // `UndefinedObject` instead of leaking `Known("Self")` into the union.
        if has_nil
            && responding_count > 0
            && let Some(method) =
                hierarchy.find_method(WellKnownClass::UndefinedObject.as_str(), selector)
        {
            return_types.push(self.nil_member_return_type(method, arg_types, hierarchy));
        }
        // If UndefinedObject doesn't respond: no return-type widening.

        // Suppress DNU warnings when Dynamic is in the union —
        // Dynamic accepts any message, so we can't know the full method set.
        if !missing_members.is_empty() && !has_dynamic {
            // ADR 0100 Rule 1: severity falls straight out of the
            // classify_receiver-derived counts above — "every non-nil member
            // is ClosedComplete and none responds" is the ADR's "provably
            // failing union" row (`Warning`); anything else (some member
            // responds, or a member was classified `Open`/`Dynamic` and
            // downgraded to "uncertain") stays a `Hint`, matching the
            // single-receiver ceiling. This `if` is the only place a
            // severity is chosen — `responding_count` and
            // `uncertain_member_count` are just tallies of what
            // `classify_receiver` already decided per member above.
            let severity = if responding_count == 0 && uncertain_member_count == 0 {
                Severity::Warning
            } else {
                Severity::Hint
            };
            self.report_union_dnu(
                &Self::union_dnu_display(members, union_alias),
                &missing_members,
                severity,
                selector,
                span,
                hierarchy,
            );
        }

        // If the union had Nil but all non-Nil members responded,
        // the return type is just the union of the non-Nil return types
        // (Nil was skipped, so it's not in return_types).
        InferredType::union_of(&return_types)
    }

    /// The return type contributed by a union member that responds to the
    /// selector (`hierarchy.resolves_selector`), resolved from the method it
    /// finds on `m.resolve_name`. One member of
    /// [`Self::infer_union_message_send`].
    fn union_member_return_type(
        &self,
        m: &UnionMember<'_>,
        selector: &str,
        arguments: &[Expression],
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        if let Some(method) = hierarchy.find_method(m.resolve_name, selector) {
            if let Some(ref ret_ty) = method.return_type {
                let type_args: &[InferredType] = match m.member {
                    InferredType::Known { type_args, .. } => type_args,
                    _ => &[],
                };
                // `Self` is the concrete member (with type args). `Self
                // class` is its metatype: `resolve_name` so a singleton
                // yields `Symbol class`, and a protocol member's class is
                // its protocol metatype (ADR 0144).
                let self_class = if m.is_protocol_object {
                    InferredType::protocol_meta(m.name.clone())
                } else {
                    InferredType::meta(EcoString::from(m.resolve_name))
                };
                self.resolve_declared_return(
                    method,
                    ret_ty,
                    &ReturnSite {
                        self_ty: m.member.clone(),
                        nested_self: m.member,
                        self_class,
                        subst_class: m.name,
                        type_args,
                        class_subst: None,
                    },
                    arg_types,
                    hierarchy,
                )
            } else if let Some(ty) = Self::if_true_false_solo_boolean_ret_ty(
                selector,
                m.resolve_name,
                arguments,
                arg_types,
                hierarchy,
            ) {
                // A `Boolean` union member responding to a
                // solo `ifTrue:`/`ifFalse:` with no declared return
                // type (by design) contributes `Boolean | R` instead
                // of poisoning the whole union to `Dynamic` — mirrors
                // the non-union `Known` receiver fix above.
                ty
            } else if let InferredType::Known { type_args, .. } = m.member
                && WellKnownClass::Block.is(m.resolve_name)
                && let Some(ty) = Self::block_send_result(
                    type_args,
                    WellKnownSelector::from_name(selector),
                    arg_types,
                    &self.cx(hierarchy),
                )
            {
                ty
            } else {
                InferredType::Dynamic(DynamicReason::UnannotatedReturn)
            }
        } else {
            InferredType::Dynamic(DynamicReason::DynamicReceiver)
        }
    }

    /// The return type `nil` contributes to a union send when it responds to
    /// the selector with `method`: the shared resolution with `Self` as
    /// `UndefinedObject` (PR #2060).
    fn nil_member_return_type(
        &self,
        method: &MethodInfo,
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> InferredType {
        let Some(ret_ty) = method.return_type.as_ref() else {
            return InferredType::Dynamic(DynamicReason::UnannotatedReturn);
        };
        let nil = InferredType::known(WellKnownClass::UndefinedObject.as_str());
        self.resolve_declared_return(
            method,
            ret_ty,
            &ReturnSite {
                self_class: InferredType::meta(WellKnownClass::UndefinedObject.as_str()),
                self_ty: nil.clone(),
                nested_self: &nil,
                subst_class: WellKnownClass::UndefinedObject.as_str(),
                type_args: &[],
                class_subst: None,
            },
            arg_types,
            hierarchy,
        )
    }

    /// The union a DNU names: every member, `UndefinedObject` rendered as
    /// `Nil`, and, for a union that is an alias's expansion (a recursive
    /// alias's unfolding, ADR 0164 §8, or a non-recursive alias, ADR 0108),
    /// the alias's name: `Tree (Nil | Integer | List(Tree))`. Every union
    /// DNU, single- or multi-culprit, names the full union it was sent to,
    /// not just the non-responding member(s).
    fn union_dnu_display(members: &[InferredType], union_alias: Option<&EcoString>) -> String {
        let members_display = members
            .iter()
            .filter_map(|m| m.display_for_diagnostic().map(|n| n.to_string()))
            .collect::<Vec<_>>()
            .join(" | ");
        match union_alias {
            Some(name) => format!("{name} ({members_display})"),
            None => members_display,
        }
    }

    /// Reports the union DNU for `missing_members`: the one-culprit shape
    /// reuses the bare receiver's diagnostic, several culprits a combined
    /// message. `severity` comes from the per-member classification counts.
    fn report_union_dnu(
        &mut self,
        union_display: &str,
        missing_members: &[&InferredType],
        severity: Severity,
        selector: &str,
        span: Span,
        hierarchy: &ClassHierarchy,
    ) {
        if let [only_missing] = missing_members {
            // The common one-culprit shape reuses the same
            // diagnostic builder a bare receiver's DNU uses
            // (`emit_unknown_selector_warning`) — identical message
            // shape (plus the `(in union ...)` suffix every union DNU
            // carries, via `context_suffix`), and, new for unions, the
            // same "did you mean" suggestion lookup. A singleton member
            // (`#foo`) resolves its suggestions through `Symbol` — the
            // same singleton-as-Symbol convention `resolve_name` above
            // (and `resolve_class` elsewhere in this file) applies.
            let suggestion_class =
                EcoString::from(only_missing.selector_class().unwrap_or_default());
            let display_name = InferredType::class_name_for_diagnostic(
                only_missing.source_name().unwrap_or_default().as_str(),
            );
            // Every DNU shape carries actionable advice, so pass the
            // same generic hint the multi-culprit branch below always
            // attaches — it's used only when no "did you mean"
            // suggestion is found.
            self.emit_unknown_selector_warning(
                &display_name,
                &suggestion_class,
                selector,
                span,
                hierarchy,
                false,
                severity,
                Some(&format!(" (in union {union_display})")),
                Some("Use `respondsTo:` to check before sending, or `@expect type` to suppress"),
            );
        } else {
            // Multiple non-responding members: `emit_unknown_selector_warning`
            // has no multi-subject mode — a per-member "did you mean"
            // can't compose into that diagnostic's single hint field —
            // so this stays its own combined-message construction.
            // Map the missing list through the same diagnostic
            // rewriter as the union display above.
            let missing_display: Vec<EcoString> = missing_members
                .iter()
                .map(|m| {
                    InferredType::class_name_for_diagnostic(
                        m.source_name().unwrap_or_default().as_str(),
                    )
                })
                .collect();
            let message = no_method_message(
                &missing_display.join(", "),
                false,
                selector,
                &format!(" (in union {union_display})"),
            );
            let diag = match severity {
                Severity::Warning => Diagnostic::warning(message, span),
                Severity::Hint | Severity::Error | Severity::Lint => {
                    Diagnostic::hint(message, span)
                }
            }
            .with_hint(
                missing_members
                    .iter()
                    .find_map(|m| removed_method(m.selector_class()?, selector))
                    .map_or_else(
                        || {
                            "Use `respondsTo:` to check before sending, or `@expect type` to \
                             suppress"
                                .to_string()
                        },
                        RemovedMethod::hint,
                    ),
            )
            .with_category(crate::source_analysis::DiagnosticCategory::Dnu)
            .with_subject(crate::source_analysis::DiagnosticSubject::UnknownSelector {
                selector: selector.into(),
            });
            self.diagnostics.push(diag);
        }
    }
}

/// One non-nil member of a union receiver, as
/// [`TypeChecker::infer_union_message_send`] resolves it.
struct UnionMember<'a> {
    member: &'a InferredType,
    /// The member's class name (a singleton keeps its `#foo` name).
    name: &'a EcoString,
    /// The class its method set is looked up through (`Symbol` for a
    /// singleton, `Object` for a protocol member).
    resolve_name: &'a str,
    /// Whether the member is a protocol answering through `Object`.
    is_protocol_object: bool,
}

/// `[true] whileTrue: body` and `[false] whileFalse: body` never answer: the
/// loop ends only by a `^` or an exception (BT-6660). The first is what
/// normalisation writes `[body] repeat` as (BT-4589), so the declared
/// `Block>>repeat -> Never` alone would not reach a literal block.
fn is_endless_loop(receiver: &Expression, selector: &MessageSelector) -> bool {
    let condition = match selector.well_known() {
        Some(WellKnownSelector::WhileTrue) => "true",
        Some(WellKnownSelector::WhileFalse) => "false",
        _ => return false,
    };
    crate::ast::normalize::is_constant_condition_block(receiver, condition)
}

/// What the checker knows of a number's representation.
#[derive(Clone, Copy, PartialEq, Eq)]
enum NumberKind {
    Integer,
    Float,
    /// Only that it is a `Number`.
    Number,
}

impl NumberKind {
    /// The kind of the built-in number class `name` itself.
    fn builtin(name: &str) -> Option<Self> {
        [Self::Integer, Self::Float, Self::Number]
            .into_iter()
            .find(|kind| kind.class_name() == name)
    }

    /// The kind an instance of `class` has: `Character` is an `Integer`, a
    /// user subclass of `Number` only a `Number`. `None` for a non-number.
    fn of(class: &str, hierarchy: &ClassHierarchy) -> Option<Self> {
        [Self::Integer, Self::Float, Self::Number]
            .into_iter()
            .find(|kind| hierarchy.is_subclass_of(class, kind.class_name()))
    }

    fn class_name(self) -> &'static str {
        match self {
            Self::Integer => "Integer",
            Self::Float => "Float",
            Self::Number => "Number",
        }
    }

    /// The kind arithmetic answers for a value of this kind and one of `other`.
    fn widened_by(self, other: Self) -> Self {
        match (self, other) {
            (Self::Float, _) | (_, Self::Float) => Self::Float,
            (Self::Integer, Self::Integer) => Self::Integer,
            _ => Self::Number,
        }
    }
}

/// The union of `types`, with `Number` absorbing `Integer` and `Float`: a
/// value known only as a `Number` may already be either.
fn join_numbers(types: &[InferredType]) -> InferredType {
    let is = |ty: &InferredType, name: &str| ty.as_known().is_some_and(|n| n == name);
    let mut joined = types.to_vec();
    if types.iter().any(|ty| is(ty, "Number")) {
        joined.retain(|ty| !is(ty, "Integer") && !is(ty, "Float"));
    }
    InferredType::union_of(&joined)
}

/// Whether `ty` names a class other than `Boolean`/`True`/`False`, directly or
/// as a union member. `Dynamic` and the other non-class types name none, so a
/// send to them keeps the canonical selector.
fn has_non_boolean_member(ty: &InferredType) -> bool {
    match ty {
        InferredType::Known { class_name, .. } => {
            !matches!(class_name.as_str(), "Boolean" | "True" | "False")
        }
        InferredType::Union { members, .. } => members.iter().any(has_non_boolean_member),
        _ => false,
    }
}
