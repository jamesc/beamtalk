// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Narrowing bookkeeping for blocks that diverge or write outer locals, plus
//! block-literal parameter typing and `value:`-argument checks (split from
//! `blocks.rs`).
//!
//! **DDD Context:** Semantic Analysis

use crate::ast::{Expression, MatchArm, WellKnownSelector};
use crate::semantic_analysis::block_facts::{
    OuterLocalWrite, WriteKind, arm_outer_writes, lasting_state_writes, outer_local_writes,
};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::type_checker::assignability::{Mode, assignable_in};
use crate::semantic_analysis::type_checker::inference::send::receiver::SendCtx;
use crate::semantic_analysis::type_checker::narrowing::extract::tested_variable;
use crate::semantic_analysis::type_checker::narrowing::facts::{Facts, FactsCtx};
use crate::semantic_analysis::type_checker::narrowing::visitors::{block_has_return, expr_writes};
use crate::semantic_analysis::type_checker::type_resolver;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::semantic_analysis::type_checker::{
    DynamicReason, EnvKey, InferredType, TypeChecker, TypeCx, TypeEnv,
};

/// BT-4636: one outer local a block writes — the type the block leaves it
/// with and its known-remote fact (ADR 0126 §6) — queued until every arm of
/// the enclosing send is inferred.
#[derive(Debug, Clone)]
pub(in crate::semantic_analysis::type_checker) struct BlockWriteWidening {
    pub(in crate::semantic_analysis::type_checker) name: ecow::EcoString,
    pub(in crate::semantic_analysis::type_checker) ty: InferredType,
    pub(in crate::semantic_analysis::type_checker) remote:
        Option<crate::semantic_analysis::type_checker::known_remote::KnownRemote>,
}

/// A write of a block, queued until every arm of the enclosing send is
/// inferred.
#[derive(Debug, Clone)]
pub(in crate::semantic_analysis::type_checker) enum DeferredBlockWrite {
    /// An outer local: joined into its type.
    Local(BlockWriteWidening),
    /// A field of `self`: any narrowing of it ends (BT-7336).
    Field(ecow::EcoString),
}

/// One of the paths through a conditional send, of which exactly one is taken
/// (BT-7433): the arm that runs on it (`None`: the send has no arm for this
/// answer) and what the condition proves there.
struct ConditionalPath<'a> {
    arm: Option<&'a Expression>,
    facts: Facts,
}

/// An arm of a `match:` that can be reached, after its body was inferred
/// (BT-7435).
pub(in crate::semantic_analysis::type_checker::inference) struct MatchArmPath<'a> {
    pub(in crate::semantic_analysis::type_checker::inference) arm: &'a MatchArm,
    /// What the arm knows at its end, its tests of the scrutinee included.
    pub(in crate::semantic_analysis::type_checker::inference) env: TypeEnv,
    /// Whether the code after the `match:` runs after this arm.
    pub(in crate::semantic_analysis::type_checker::inference) comes_back: bool,
}

impl DeferredBlockWrite {
    /// What `write` (of a block or a `match:` arm that finished with
    /// `after`) means for the enclosing scope.
    pub(in crate::semantic_analysis::type_checker) fn of(
        write: OuterLocalWrite,
        after: &TypeEnv,
    ) -> Option<Self> {
        match write.kind {
            WriteKind::ObjectState => Some(Self::Field(write.name)),
            WriteKind::Local => Some(Self::Local(BlockWriteWidening {
                ty: after.get_local(&write.name)?,
                remote: after.known_remote(&EnvKey::local(write.name.clone())),
                name: write.name,
            })),
        }
    }

    /// Whether this is a write of the local `name`.
    pub(in crate::semantic_analysis::type_checker) fn is_local(&self, name: &str) -> bool {
        matches!(self, Self::Local(w) if w.name == name)
    }
}

impl TypeChecker {
    /// BT-4715: a block that diverges (`^` or a `-> Never` tail) never hands
    /// control back to the code after its enclosing send, so a self-send in
    /// it (`[self log. ^0]`) cannot have reassigned a field that code reads.
    /// Rewind `self_send_epoch` so the enclosing expression keeps its other
    /// fields' narrowings.
    pub(super) fn forget_diverging_block_self_sends(
        &mut self,
        epoch_before: u64,
        block: &crate::ast::Block,
        body_ty: &InferredType,
    ) {
        if block_has_return(block) || matches!(body_ty, InferredType::Never) {
            self.self_send_epoch = epoch_before;
        }
    }

    /// BT-4636: a block's writes to an outer local are threaded back to the
    /// enclosing scope at runtime, but the block body is inferred in a child
    /// environment that is then dropped, so `found := nil. xs do: [:e | found
    /// := e]` left `found` typed `UndefinedObject` afterwards. Widen each outer
    /// local the block writes to the join of its type before the block and the
    /// type the block leaves it with (`String | Nil`), using the same
    /// [`Self::join_branch_arms`] the arms' result types use. The block may run
    /// zero times, so the prior type always stays a member. Nested blocks apply
    /// the same rule to their own parent, so a write under `ifFalse: [...]`
    /// inside a `do:` block reaches the method scope one level at a time.
    ///
    /// A field of `self` the block writes has no type to join: it reads back
    /// as declared, so only a narrowing of it is dropped (BT-7336).
    ///
    /// While `deferring` (the block is an argument of a send) the pair is
    /// queued instead, and [`Self::apply_deferred_block_widenings`] joins all
    /// of the send's arms at once. A block stored in a local is widened where
    /// it is defined, which is approximate: it does not track a later
    /// reassignment before the block runs.
    pub(super) fn widen_outer_locals_written_by_block(
        &mut self,
        block: &crate::ast::Block,
        block_env: &TypeEnv,
        env: &mut TypeEnv,
        deferring: bool,
    ) {
        // A block ending in a top-level `^` never returns to the code after
        // the send, so its writes cannot be seen there (the same rule that
        // gives it a `Never` body type).
        if block_has_return(block) {
            return;
        }
        let writes = outer_local_writes(block, &|name| env.get_local(name).is_some())
            .into_iter()
            .chain(lasting_state_writes(block))
            .filter_map(|write| DeferredBlockWrite::of(write, block_env));
        if deferring {
            self.deferred_block_widenings.extend(writes);
        } else {
            let writes: Vec<DeferredBlockWrite> = writes.collect();
            Self::apply_deferred_block_widenings(&writes, env);
        }
    }

    /// The environment a block literal's body is inferred in: a child of
    /// `env` that, for BT-5290, forgets the `Result` error-variant fact of
    /// every outer local the block may write. A block can run more than once
    /// (a `do:` body), so a `^x` before the write in its text can still see
    /// a value an earlier run rebound — the fact cannot hold anywhere in it.
    /// The block's own narrowings are pushed after this, so the one-shot arm
    /// of `x isError ifTrue: [^x. x := …]` keeps its fact.
    pub(super) fn block_child_env(block: &crate::ast::Block, env: &TypeEnv) -> TypeEnv {
        let mut block_env = env.child();
        Self::forget_error_variants_written_by(block, &mut block_env);
        block_env
    }

    /// BT-5290: forget the `Result` error-variant fact of every outer local
    /// `block` may write.
    fn forget_error_variants_written_by(block: &crate::ast::Block, env: &mut TypeEnv) {
        if !env.has_result_error_variants() {
            return;
        }
        let writes = crate::semantic_analysis::block_facts::outer_local_writes(block, &|name| {
            env.get_local(name).is_some()
        });
        for write in writes {
            if matches!(
                write.kind,
                crate::semantic_analysis::block_facts::WriteKind::Local
            ) {
                env.clear_result_error_variant(&EnvKey::local(write.name));
            }
        }
    }

    /// BT-5290: before a send's receiver and arguments are inferred, forget
    /// the `Result` error-variant fact of every local any of its block
    /// literals — the receiver or an argument — may write, when it has two
    /// or more. One block can run between runs of another
    /// (`do:separatedBy:`, `[...] whileTrue: [...]`, an `on:do:` handler
    /// that retries), and argument-block writes are joined into `env` only
    /// after every argument is inferred (BT-4636), so a `^x` in one may
    /// return a value the other rebound. The two-armed conditionals run
    /// exactly one arm, so their arms keep the fact.
    ///
    /// `receiver` is `None` where the receiver was already inferred (the
    /// argument-only pass in `infer_send_arg_types`, which every message of
    /// a cascade also runs; `infer_cascade` covers the cascade's target and
    /// all its messages together beforehand). Clearing twice is harmless.
    pub(in crate::semantic_analysis::type_checker) fn forget_error_variants_written_by_send_blocks(
        receiver: Option<&Expression>,
        selector: &crate::ast::MessageSelector,
        arguments: &[Expression],
        env: &mut TypeEnv,
    ) {
        if !env.has_result_error_variants()
            || matches!(
                selector.well_known(),
                Some(
                    WellKnownSelector::IfTrueIfFalse
                        | WellKnownSelector::IfNilIfNotNil
                        | WellKnownSelector::IfNotNilIfNil
                )
            )
            // Not a `WellKnownSelector`; the Result arms come from the shared table.
            || selector.name().as_str() == "ifFalse:ifTrue:"
            || crate::state_threading_selectors::is_result_exclusive_arms_selector(
                selector.name().as_str(),
            )
        {
            return;
        }
        Self::forget_error_variants_written_by_sibling_blocks(
            receiver.into_iter().chain(arguments),
            env,
        );
    }

    /// BT-5290: when `exprs` hold two or more block literals that may run
    /// interleaved, forget the error-variant fact of every local any of them
    /// writes. Shared by a send's pre-pass above and by a cascade, whose
    /// target block and every message's block arguments run against one
    /// another (`[...] whileTrue: [...]; yourself`).
    pub(in crate::semantic_analysis::type_checker) fn forget_error_variants_written_by_sibling_blocks<
        'a,
    >(
        exprs: impl Iterator<Item = &'a Expression>,
        env: &mut TypeEnv,
    ) {
        if !env.has_result_error_variants() {
            return;
        }
        let blocks: Vec<&crate::ast::Block> = exprs
            .filter_map(|e| match e {
                Expression::Block(block) => Some(block),
                _ => None,
            })
            .collect();
        if blocks.len() < 2 {
            return;
        }
        for block in blocks {
            Self::forget_error_variants_written_by(block, env);
        }
    }

    /// The possible paths through a send that runs exactly one of its arms, or none
    /// (`ifTrue:`, `ifNil:` and their two-armed forms, and `ifOk:ifError:`);
    /// `None` for any other. A path that a fact rules out, such as the one
    /// around the block of `t ifNil: [t := "a"]` where `t` is exactly `nil`, is
    /// left out (BT-7435).
    /// The facts are those that hold after a guard
    /// ([`Self::apply_early_return_narrowing`]), so `x isNil ifTrue: [x := …]`
    /// proves of the path around the block what `x isNil ifTrue: [^…]` does.
    fn conditional_paths<'a>(
        &mut self,
        ctx: &SendCtx<'a>,
        env: &TypeEnv,
    ) -> Option<Vec<ConditionalPath<'a>>> {
        let SendCtx {
            receiver,
            receiver_ty,
            selector,
            selector_name,
            arguments,
            hierarchy,
            ..
        } = *ctx;
        // `ifOk:ifError:` of a `Result` (a sealed class) runs exactly one of
        // its blocks, and proves nothing of a local.
        if crate::state_threading_selectors::is_result_exclusive_arms_selector(selector_name)
            && matches!(receiver_ty, InferredType::Known { class_name, .. }
                if WellKnownClass::from_str(class_name) == Some(WellKnownClass::Result))
        {
            return Some(
                arguments
                    .iter()
                    .map(|arm| ConditionalPath {
                        arm: Some(arm),
                        facts: Facts::default(),
                    })
                    .collect(),
            );
        }
        let selector = selector.well_known()?;
        // What holds when the condition is true (the receiver is nil), and
        // when it is not.
        let (holds, fails) = match selector {
            WellKnownSelector::IfTrue
            | WellKnownSelector::IfFalse
            | WellKnownSelector::IfTrueIfFalse => {
                let facts = self.condition_facts(receiver, env, hierarchy, FactsCtx::path());
                (facts.when_true, facts.when_false)
            }
            WellKnownSelector::IfNil
            | WellKnownSelector::IfNotNil
            | WellKnownSelector::IfNilIfNotNil
            | WellKnownSelector::IfNotNilIfNil => {
                match tested_variable(receiver).and_then(|key| env.get(&key).map(|ty| (key, ty))) {
                    Some((key, ty)) => {
                        let cx = self.cx(hierarchy);
                        let not_nil = if Self::is_exactly_nil(&ty, &cx) {
                            InferredType::Never
                        } else {
                            Self::non_nil_type(&ty, &cx)
                        };
                        (
                            Facts::one(
                                key.clone(),
                                InferredType::known(WellKnownClass::UndefinedObject.as_str()),
                            ),
                            Facts::one(key, not_nil),
                        )
                    }
                    None => (Facts::default(), Facts::default()),
                }
            }
            _ => return None,
        };
        let (first, second) = (arguments.first(), arguments.get(1));
        let (on_holds, on_fails) = match selector {
            WellKnownSelector::IfFalse | WellKnownSelector::IfNotNil => (None, first),
            WellKnownSelector::IfNotNilIfNil => (second, first),
            _ => (first, second),
        };
        Some(
            [(on_holds, holds), (on_fails, fails)]
                .into_iter()
                .filter(|(_, facts)| !facts.are_impossible())
                .map(|(arm, facts)| ConditionalPath { arm, facts })
                .collect(),
        )
    }

    /// The type a local that was a `before` has at the end of a path that
    /// doesn't write it and on which it is known to be a `fact`.
    ///
    /// A fact that isn't a part of the old type tells less than it does (`x
    /// notNil` is false for no `String`), and there is nothing to take off a
    /// `Dynamic`.
    fn unwritten_on_path(
        fact: Option<&InferredType>,
        before: &InferredType,
        cx: &TypeCx<'_>,
    ) -> InferredType {
        fact.filter(|ty| {
            !matches!(ty, InferredType::Dynamic(_))
                && !matches!(before, InferredType::Dynamic(_))
                && assignable_in(ty, before, cx, Mode::Strict)
        })
        .unwrap_or(before)
        .clone()
    }

    /// Whether the code after the send, reached on `path`, may still see the
    /// value the outer local `name` had before it. Not if the arm writes the
    /// local (its write is queued with the type it leaves), and not if the arm
    /// never comes back: it answers the method with `^`, or its last statement
    /// is a `Never` (`self error: "…"`).
    fn path_keeps(&self, path: &ConditionalPath<'_>, name: &str) -> bool {
        let Some(Expression::Block(block)) = path.arm else {
            return true;
        };
        let comes_back = !block_has_return(block)
            && !block.body.last().is_some_and(|last| {
                matches!(
                    self.type_map.get(last.expression.span()),
                    Some(InferredType::Never)
                )
            });
        comes_back
            && !outer_local_writes(block, &|bound| bound == name)
                .iter()
                .any(|write| matches!(write.kind, WriteKind::Local))
    }

    /// Join what the blocks of a send wrote into `env`
    /// ([`Self::apply_deferred_block_widenings`]). After a conditional a local
    /// has its old type only on the paths that don't write it, narrowed by
    /// what the condition proves there (BT-7433).
    ///
    /// `one_condition` is false for a later message of a cascade: the
    /// condition was tested before the earlier messages ran, and those may
    /// have written the variable it tested.
    pub(in crate::semantic_analysis::type_checker::inference) fn apply_send_block_widenings(
        &mut self,
        deferred: &[DeferredBlockWrite],
        ctx: &SendCtx<'_>,
        one_condition: bool,
        env: &mut TypeEnv,
    ) {
        let writes_a_local = deferred
            .iter()
            .any(|write| matches!(write, DeferredBlockWrite::Local(_)));
        let paths = if one_condition && writes_a_local {
            self.conditional_paths(ctx, env)
        } else {
            None
        };
        let Some(paths) = paths else {
            Self::apply_deferred_block_widenings(deferred, env);
            return;
        };
        let cx = self.cx(ctx.hierarchy);
        Self::join_block_writes(deferred, env, &|name, before| {
            let key = EnvKey::local(name.clone());
            paths
                .iter()
                .filter(|path| self.path_keeps(path, name))
                .map(|path| Self::unwritten_on_path(path.facts.get(&key), before, &cx))
                .collect()
        });
    }

    /// Join what the arms of a `match:` wrote into `env` (BT-7435). When the
    /// arms `cover` the scrutinee exactly one of them ran, so a local has its
    /// old type only through the arms that come back without writing it.
    /// Otherwise the old type always counts.
    pub(in crate::semantic_analysis::type_checker::inference) fn apply_match_arm_writes(
        &self,
        writes: &[DeferredBlockWrite],
        arms: &[MatchArmPath<'_>],
        cover: bool,
        hierarchy: &ClassHierarchy,
        env: &mut TypeEnv,
    ) {
        if !cover {
            Self::apply_deferred_block_widenings(writes, env);
            return;
        }
        let cx = self.cx(hierarchy);
        Self::join_block_writes(writes, env, &|name, before| {
            let key = EnvKey::local(name.clone());
            // A guard that wrote the local may have failed after that.
            if arms.iter().any(|path| match &path.arm.guard {
                Some(guard) => expr_writes(guard).may_write(&key),
                None => false,
            }) {
                return vec![before.clone()];
            }
            arms.iter()
                .filter(|path| {
                    path.comes_back
                        && !arm_outer_writes(path.arm, &|bound| bound == name)
                            .iter()
                            .any(|write| matches!(write.kind, WriteKind::Local))
                })
                .map(|path| {
                    // The arm's own variable of that name is another one.
                    let (own, _) =
                        crate::semantic_analysis::extract_match_arm_bindings(&path.arm.pattern);
                    let fact = if own.iter().any(|id| id.name == *name) {
                        None
                    } else {
                        path.env.get_local(name)
                    };
                    Self::unwritten_on_path(fact.as_ref(), before, &cx)
                })
                .collect()
        });
    }

    /// Join each deferred block write into `env`: the local's current type
    /// joined with every type the send's arms left it with. A written field
    /// loses its narrowing.
    pub(in crate::semantic_analysis::type_checker) fn apply_deferred_block_widenings(
        deferred: &[DeferredBlockWrite],
        env: &mut TypeEnv,
    ) {
        Self::join_block_writes(deferred, env, &|_, before| vec![before.clone()]);
    }

    /// [`Self::apply_deferred_block_widenings`], with `unwritten` answering the
    /// types a local with the given type before the send has on the paths that
    /// don't write it.
    fn join_block_writes(
        deferred: &[DeferredBlockWrite],
        env: &mut TypeEnv,
        unwritten: &dyn Fn(&ecow::EcoString, &InferredType) -> Vec<InferredType>,
    ) {
        let mut locals: Vec<&BlockWriteWidening> = Vec::new();
        for write in deferred {
            match write {
                DeferredBlockWrite::Local(widening) => locals.push(widening),
                DeferredBlockWrite::Field(name) => env.remove(&EnvKey::self_field(name.clone())),
            }
        }
        let mut names: Vec<&ecow::EcoString> = Vec::new();
        for w in &locals {
            if !names.contains(&&w.name) {
                names.push(&w.name);
            }
        }
        for name in names {
            let Some(before) = env.get_local(name) else {
                continue;
            };
            let key = EnvKey::local(name.clone());
            let writes: Vec<&BlockWriteWidening> =
                locals.iter().copied().filter(|w| w.name == *name).collect();
            // ADR 0126 §6: see `KnownRemote::join`.
            let remote = crate::semantic_analysis::type_checker::known_remote::KnownRemote::join(
                env.known_remote(&key),
                writes.iter().map(|w| w.remote.as_ref()),
            );
            let mut arms = unwritten(name, &before);
            arms.extend(writes.iter().map(|w| w.ty.clone()));
            if arms.iter().all(|ty| *ty == before) {
                // BT-5290: the block may have rebound the local, so it is no
                // longer known to be a `Result`'s error variant, even though
                // its type is unchanged.
                env.clear_result_error_variant(&key);
                // BT-7336: nor is it the value a held condition tested.
                env.invalidate_cond_aliases(&key);
                match remote {
                    Some(remote) => env.mark_known_remote(key, remote),
                    None => env.clear_known_remote(&key),
                }
                continue;
            }
            let joined = Self::join_branch_arms(&arms);
            // The old origin note and flow facts (raw-Binary) described the
            // earlier binding, not this union: drop them.
            env.remove(&key);
            env.set_local(name.clone(), joined);
            if let Some(remote) = remote {
                env.mark_known_remote(key, remote);
            }
        }
    }

    /// Resolve each parameter's type for a block literal (BT-4102 Decision A):
    /// an explicit `:: T` annotation wins over the `pushed` type (from a
    /// callee signature, declared return type or annotated local), which wins
    /// over `Dynamic(UnannotatedParam)`.
    ///
    /// Annotations are resolved exactly like method parameters in
    /// [`Self::set_param_types`]: alias and protocol registries, and the
    /// enclosing method's substitution, which inside a method body is the
    /// identity (BT-4210). An annotation naming a method-local or class-level
    /// type variable (`[:x :: E | ...]`) therefore resolves to the same rigid
    /// `Known("E")` placeholder as a method parameter or `-> E` return typed
    /// `E`. It is never `Dynamic`, and it is never the *callee's* binding for
    /// a same-named variable: the pushed types come from the callee's
    /// substitution, and the callee's `E` is a different variable.
    ///
    /// When an annotation and a non-Dynamic pushed type are unrelated, a
    /// mismatch warning is emitted at the parameter. A type-variable
    /// placeholder on either side is compatible with anything (see
    /// [`Self::detect_assignment_type_mismatch`]).
    pub(in crate::semantic_analysis::type_checker) fn resolve_block_param_types(
        &mut self,
        block: &crate::ast::Block,
        pushed: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) -> Vec<InferredType> {
        let subst = type_resolver::SubstitutionMap::new();
        let mut out = Vec::with_capacity(block.parameters.len());
        for (i, param) in block.parameters.iter().enumerate() {
            let pushed_ty = pushed
                .get(i)
                .cloned()
                .unwrap_or(InferredType::Dynamic(DynamicReason::UnannotatedParam));
            let ty = match &param.type_annotation {
                Some(ann) => {
                    // Inline (not `resolution_context()`) so the disjoint
                    // `protocol_registry` borrow composes.
                    let declared = type_resolver::ResolutionContext::new(
                        self.alias_registry.as_deref(),
                        &self.referenced_aliases,
                        Some(hierarchy),
                    )
                    .resolve_type_annotation(
                        ann,
                        &subst,
                        self.protocol_registry.as_deref(),
                    );
                    if let Some(mismatch) = Self::detect_assignment_type_mismatch(
                        &pushed_ty,
                        &declared,
                        &self.cx(hierarchy),
                    ) {
                        self.emit_assignment_type_mismatch(
                            &mismatch, &pushed_ty, &declared, hierarchy, param.span,
                        );
                    }
                    declared
                }
                None => pushed_ty,
            };
            out.push(ty);
        }
        out
    }

    /// BT-4444: a `value`-family send (`value:`, `value:value:`, …) directly
    /// to a block literal checks each argument against the matching
    /// parameter's `:: T` annotation, by the same rule as an annotated local
    /// ([`Self::detect_assignment_type_mismatch`]) — so `C class` / `P class`
    /// metatype parameters judge a class-object argument by conformance.
    ///
    /// Unannotated parameters are not checked (their type is the pushed or
    /// `Dynamic` type, never a declaration), and an arity mismatch is left
    /// to the runtime, as elsewhere for block arity.
    pub(in crate::semantic_analysis::type_checker) fn check_block_literal_value_args(
        &mut self,
        receiver: &Expression,
        receiver_ty: &InferredType,
        selector: &crate::ast::MessageSelector,
        arguments: &[Expression],
        arg_types: &[InferredType],
        hierarchy: &ClassHierarchy,
    ) {
        // `ast::normalize` (BT-4059) already peeled parens off a send receiver.
        let Expression::Block(block) = receiver else {
            return;
        };
        if arguments.is_empty()
            || arguments.len() != block.parameters.len()
            || !selector
                .well_known()
                .is_some_and(WellKnownSelector::is_block_value)
        {
            return;
        }
        // The literal's own inferred `Block(P…, R)` carries each annotation
        // already resolved (aliases, protocols, metatypes).
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = receiver_ty
        else {
            return;
        };
        if !WellKnownClass::Block.is(class_name) {
            return;
        }
        for (i, param) in block.parameters.iter().enumerate() {
            if param.type_annotation.is_none() {
                continue;
            }
            let (Some(declared), Some(arg_ty), Some(arg)) =
                (type_args.get(i), arg_types.get(i), arguments.get(i))
            else {
                continue;
            };
            if let Some(mismatch) =
                Self::detect_assignment_type_mismatch(arg_ty, declared, &self.cx(hierarchy))
            {
                self.emit_assignment_type_mismatch(
                    &mismatch,
                    arg_ty,
                    declared,
                    hierarchy,
                    arg.span(),
                );
            }
        }
    }
}
