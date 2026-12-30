// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Condition facts: what a Boolean condition proves about variables (BT-4710).
//!
//! [`TypeChecker::condition_facts`] is the one recursive function behind every
//! consumer of control-flow narrowing: the arms of `ifTrue:` / `ifFalse:` /
//! `ifTrue:ifFalse:`, the lazy block of `and:` / `or:`, the body of
//! `[cond] whileTrue:` / `whileFalse:` and the statement after such a loop
//! ([`TypeChecker::loop_condition_facts`], BT-4713, BT-7336), and post-guard
//! (early-return) narrowing. For a condition it answers a [`CondFacts`]: the
//! [`Facts`] (variable → narrowed type) that hold when the condition is true,
//! and those that hold when it is false.
//!
//! * A single test (`isNil`, `notNil`, `isKindOf:`, …) is one entry of the
//!   [`super::rules::RULES`] table, refined against the live type.
//! * `a and: [b]` — true: both sides' true facts, with `b` checked under
//!   `a`'s true facts. False: the *join* of the two sides' false facts (one of
//!   them held, so only a variable both sides narrow stays narrowed, to the
//!   union of its types).
//! * `a or: [b]` — the dual.
//! * `c not` — `c`'s two fact sets, swapped.
//! * Anything else contributes no facts but never stops the rest of a chain
//!   from narrowing.
//!
//! * A local assigned a condition (`c := x notNil`) stands for that
//!   condition's facts until it, or a variable in them, is written (BT-4714).
//!
//! New connectives extend `condition_facts` with one more case
//! that builds a [`CondFacts`]; a new consumer calls it as
//! `loop_condition_facts` does.

use crate::ast::{Block, Expression, MessageSelector, WellKnownSelector, sole_body_expr};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::Span;

use super::super::{EnvKey, InferredType, TypeChecker, TypeEnv};
use super::info::NarrowingInfo;
use super::refinement::RefinementLayer;
use super::visitors::{Writes, expr_may_write_fields, expr_writes};

/// A set of `variable -> narrowed type` facts, one entry per variable.
#[derive(Debug, Clone, Default)]
pub(crate) struct Facts(Vec<(EnvKey, InferredType)>);

impl Facts {
    /// The single fact that `key` is a `ty`.
    pub(crate) fn one(key: EnvKey, ty: InferredType) -> Self {
        Self(vec![(key, ty)])
    }

    /// The narrowed type of `key`, if it has one.
    pub(crate) fn get(&self, key: &EnvKey) -> Option<&InferredType> {
        self.0.iter().find(|(k, _)| k == key).map(|(_, ty)| ty)
    }

    /// Whether a variable is narrowed to `Never`: no value of it reaches the
    /// place these facts are about, so the place isn't reached at all.
    pub(crate) fn are_impossible(&self) -> bool {
        self.0
            .iter()
            .any(|(_, ty)| matches!(ty, InferredType::Never))
    }

    /// Whether no variable is narrowed.
    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// The facts as `(key, type)` references, in insertion order.
    pub(crate) fn iter(&self) -> impl Iterator<Item = (&EnvKey, &InferredType)> {
        self.0.iter().map(|(key, ty)| (key, ty))
    }

    /// The narrowed variables.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &EnvKey> {
        self.0.iter().map(|(key, _)| key)
    }

    /// Both sides hold: every fact of `self` and of `other`; `other` wins on a
    /// shared key (it was computed under `self`'s facts). A rule whose branch
    /// type ignores the live type (`isNil`, an unupgraded `respondsTo:`) can
    /// make that less precise than `self`'s, never unsound.
    fn merge(mut self, other: Self) -> Self {
        for (key, ty) in other.0 {
            if let Some(slot) = self.0.iter_mut().find(|(k, _)| *k == key) {
                slot.1 = ty;
            } else {
                self.0.push((key, ty));
            }
        }
        self
    }

    /// One side holds: only a variable narrowed by *both* stays narrowed, to
    /// the union of its two types. A variable missing on either side keeps its
    /// un-narrowed type, so it drops out.
    fn join(&self, other: &Self) -> Self {
        Self(
            self.0
                .iter()
                .filter_map(|(key, ty)| {
                    let (_, other_ty) = other.0.iter().find(|(k, _)| k == key)?;
                    Some((
                        key.clone(),
                        InferredType::union_of(&[ty.clone(), other_ty.clone()]),
                    ))
                })
                .collect(),
        )
    }

    /// Forget the facts about `keys` (`Writes::Unknown`: all of them).
    fn forget_written(&mut self, writes: &Writes) {
        match writes {
            Writes::Keys(keys) => self.0.retain(|(key, _)| !keys.contains(key)),
            Writes::Unknown => self.0.clear(),
        }
    }

    /// Narrow `env` by every fact. How long the narrowing lasts is the
    /// caller's choice of environment (see [`RefinementLayer`]).
    pub(crate) fn push_onto(&self, env: &mut TypeEnv) {
        for (key, ty) in self.iter() {
            env.push_refinement(RefinementLayer::new(key.clone(), ty.clone()));
        }
    }

    /// Forget the facts about locals that `env` does not know: they are
    /// local to the condition block that was read.
    pub(crate) fn drop_unbound_locals(&mut self, env: &TypeEnv) {
        self.0
            .retain(|(key, _)| !matches!(key, EnvKey::Local(_)) || env.get(key).is_some());
    }

    /// Whether `key` is one of the narrowed variables.
    fn contains(&self, key: &EnvKey) -> bool {
        self.0.iter().any(|(k, _)| k == key)
    }

    /// Forget every `self.<field>` fact (BT-4715: a self-send may reassign
    /// any field, so a fact about one cannot outlive it).
    pub(crate) fn drop_fields(&mut self) {
        self.0
            .retain(|(key, _)| !matches!(key, EnvKey::SelfField(_)));
    }
}

/// What a condition proves when it is true and when it is false.
#[derive(Debug, Clone, Default)]
pub(crate) struct CondFacts {
    /// Facts that hold when the condition answered `true`.
    pub(crate) when_true: Facts,
    /// Facts that hold when the condition answered `false`.
    pub(crate) when_false: Facts,
}

impl CondFacts {
    /// Whether either side narrows `key`.
    pub(crate) fn mentions(&self, key: &EnvKey) -> bool {
        self.when_true.contains(key) || self.when_false.contains(key)
    }

    /// The narrowed variables on either side.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &EnvKey> {
        self.when_true.keys().chain(self.when_false.keys())
    }

    /// Drop `self.<field>` facts from both sides (see [`Facts::drop_fields`]).
    pub(crate) fn drop_fields(&mut self) {
        self.when_true.drop_fields();
        self.when_false.drop_fields();
    }
}

/// What a local holding a condition proves, for each kind of consumer
/// (BT-4714): `arm` for branches and loops, `post_guard` for the statements
/// after a diverging guard, `path` for each way through a conditional send
/// ([`FactsCtx::path`]) — filtered exactly as the direct test would be, so
/// an alias never proves more than spelling the test inline.
#[derive(Debug, Clone, Default)]
pub(crate) struct AliasFacts {
    arm: CondFacts,
    post_guard: CondFacts,
    path: CondFacts,
}

impl AliasFacts {
    /// The facts for the consumer `ctx` stands for.
    fn for_consumer(&self, ctx: FactsCtx) -> &CondFacts {
        if ctx.exact_nil {
            &self.path
        } else if ctx.post_guard {
            &self.post_guard
        } else {
            &self.arm
        }
    }

    /// Whether the alias proves nothing for any consumer.
    pub(crate) fn is_empty(&self) -> bool {
        [&self.arm, &self.post_guard, &self.path]
            .iter()
            .all(|c| c.when_true.is_empty() && c.when_false.is_empty())
    }

    /// Whether the alias narrows anything for branch arms and loop bodies.
    #[cfg(test)]
    pub(crate) fn proves_in_arm(&self) -> bool {
        !self.arm.when_true.is_empty() || !self.arm.when_false.is_empty()
    }

    /// Whether the alias narrows anything after a diverging guard.
    #[cfg(test)]
    pub(crate) fn proves_post_guard(&self) -> bool {
        !self.post_guard.when_true.is_empty() || !self.post_guard.when_false.is_empty()
    }

    /// Whether any set of facts narrows `key`.
    pub(crate) fn mentions(&self, key: &EnvKey) -> bool {
        self.arm.mentions(key) || self.post_guard.mentions(key) || self.path.mentions(key)
    }

    /// The variables any set of facts narrows.
    pub(crate) fn keys(&self) -> impl Iterator<Item = &EnvKey> {
        self.arm
            .keys()
            .chain(self.post_guard.keys())
            .chain(self.path.keys())
    }

    /// Drop `self.<field>` facts.
    fn drop_fields(&mut self) {
        self.arm.drop_fields();
        self.post_guard.drop_fields();
        self.path.drop_fields();
    }
}

/// Which consumer is asking for facts.
#[derive(Debug, Clone, Copy)]
pub(crate) struct FactsCtx {
    /// Post-guard narrowing (`x isNil ifTrue: [^…]` narrows the *rest of the
    /// method*): Result `isOk` / `isError` tests are skipped, since their
    /// "narrowing" only keeps the variable's type for the arm dispatch.
    post_guard: bool,
    /// Where to report "comparison can never be true" for a class test.
    /// `Some` only at the root of a receiver being type-checked for the first
    /// time; `None` when the condition was already checked (post-guard) or is
    /// nested inside a chain. A chain's left operand is reported by its own
    /// `and:` / `or:` send; a test inside a right-hand block is not reported
    /// at all (that shape was never narrowed before BT-4710).
    hint_span: Option<Span>,
    /// Whether a nil test of a variable that is exactly `nil` proves `Never`
    /// where it says "not nil" (BT-7435). Every other consumer keeps the
    /// type, so that code after such a test is still checked.
    exact_nil: bool,
}

impl FactsCtx {
    /// Facts for the arms of the send whose receiver is the condition.
    pub(crate) fn arm(hint_span: Span) -> Self {
        Self {
            post_guard: false,
            hint_span: Some(hint_span),
            exact_nil: false,
        }
    }

    /// Facts for the statements after a diverging guard.
    pub(crate) fn post_guard() -> Self {
        Self {
            post_guard: true,
            hint_span: None,
            exact_nil: false,
        }
    }

    /// Facts for each way through a conditional send: those after a guard, and
    /// `Never` for a way that can't be taken ([`Facts::are_impossible`]).
    pub(crate) fn path() -> Self {
        Self {
            exact_nil: true,
            ..Self::post_guard()
        }
    }

    /// Facts for the body of a loop. A `whileTrue:` condition has never
    /// reported the "can never be true" hint.
    pub(crate) fn loop_body() -> Self {
        Self {
            post_guard: false,
            hint_span: None,
            exact_nil: false,
        }
    }

    /// The context for a sub-condition of a chain.
    fn nested(self) -> Self {
        Self {
            hint_span: None,
            ..self
        }
    }
}

/// Whether a send is a lazy Boolean connective: `Some(true)` for `and:`,
/// `Some(false)` for `or:`. `and:` / `or:` stay string comparisons rather than
/// `WellKnownSelector` variants — they are ordinary self-hosted `Boolean`
/// methods (`boolean.bt`), not type-checker intrinsics.
fn connective_kind(selector_name: &str) -> Option<bool> {
    use crate::construct_descriptors::Construct;
    match Construct::from_selector(selector_name) {
        Some(Construct::And) => Some(true),
        Some(Construct::Or) => Some(false),
        _ => None,
    }
}

/// `expr`, a block statement's expression, parentheses peeled. Statement positions are
/// not touched by `ast::normalize`, so the one peel lives here.
fn statement_expression(expr: &Expression) -> &Expression {
    expr.unwrap_parens()
}

/// The sole expression of a parameterless block literal; `None` for anything
/// else (a multi-statement block, a block with parameters, a non-block).
fn single_expression_block_body(arg: &Expression) -> Option<&Expression> {
    let Expression::Block(block) = arg else {
        return None;
    };
    if !block.parameters.is_empty() {
        return None;
    }
    sole_body_expr(&block.body).map(statement_expression)
}

impl TypeChecker {
    /// BT-4714: what `value` (the right-hand side of `local := value`) proves
    /// when it is a Boolean condition, for each kind of consumer. Computed
    /// before the write, against the pre-assignment env. `self.<field>` facts
    /// are not kept: a later self-send may reassign the field.
    pub(in crate::semantic_analysis::type_checker) fn alias_facts(
        &mut self,
        value: &Expression,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) -> AliasFacts {
        let no_span = FactsCtx {
            post_guard: false,
            hint_span: None,
            exact_nil: false,
        };
        let mut facts = AliasFacts {
            arm: self.condition_facts(value, env, hierarchy, no_span),
            post_guard: self.condition_facts(value, env, hierarchy, FactsCtx::post_guard()),
            path: self.condition_facts(value, env, hierarchy, FactsCtx::path()),
        };
        facts.drop_fields();
        facts
    }

    /// A nil test of a variable that is exactly `nil` has one answer: the other
    /// one proves `Never` ([`FactsCtx::path`]).
    fn rule_out_exact_nil(
        &self,
        mut info: NarrowingInfo,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) -> NarrowingInfo {
        if info.is_nil_check
            && Self::is_exactly_nil(
                &self.narrowing_variable_type(&info.variable, env, hierarchy),
                &self.cx(hierarchy),
            )
        {
            if info.nil_test_negated {
                info.true_type = InferredType::Never;
            } else {
                info.false_type = Some(InferredType::Never);
            }
        }
        info
    }

    /// The facts `cond` proves when true and when false — see the module docs.
    pub(in crate::semantic_analysis::type_checker) fn condition_facts(
        &mut self,
        cond: &Expression,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
        ctx: FactsCtx,
    ) -> CondFacts {
        // A send's receiver is already peeled by `ast::normalize`; a block's
        // statement (below) is not.
        if let Some(info) = self.detect_refined_narrowing(cond, env, hierarchy, ctx.hint_span) {
            let info = if ctx.exact_nil {
                self.rule_out_exact_nil(info, env, hierarchy)
            } else {
                info
            };
            // Post-guard narrowing has always been limited to nil, class,
            // singleton and `respondsTo:` tests.
            if ctx.post_guard
                && !info.is_nil_check
                && info.class_test.is_none()
                && info.singleton_eq.is_none()
                && info.responded_selector.is_none()
            {
                return CondFacts::default();
            }
            let when_false = Self::early_return_false_branch_type(
                &info,
                env,
                hierarchy,
                &self.resolution_context(hierarchy),
                self.protocol_registry.as_deref(),
            )
            .map(|ty| Facts(vec![(info.variable.clone(), ty)]))
            .unwrap_or_default();
            return CondFacts {
                when_true: Facts(vec![(info.variable, info.true_type)]),
                when_false,
            };
        }

        // BT-4714: a local holding a condition stands for what it proved.
        if let Expression::Identifier(ident) = cond {
            return env
                .cond_alias(&EnvKey::local(ident.name.clone()))
                .map(|alias| alias.for_consumer(ctx).clone())
                .unwrap_or_default();
        }
        let Expression::MessageSend {
            receiver: lhs,
            selector,
            arguments,
            ..
        } = cond
        else {
            return CondFacts::default();
        };
        // `c not`: the same facts, swapped. The receiver is already peeled.
        if arguments.is_empty() && selector.name() == "not" {
            let CondFacts {
                when_true,
                when_false,
            } = self.condition_facts(lhs, env, hierarchy, ctx.nested());
            return CondFacts {
                when_true: when_false,
                when_false: when_true,
            };
        }
        let (Some(is_and), [rhs]) = (connective_kind(&selector.name()), arguments.as_slice())
        else {
            return CondFacts::default();
        };

        let mut left = self.condition_facts(lhs, env, hierarchy, ctx.nested());
        // The block runs only when `lhs` answered true (`and:`) / false
        // (`or:`): check it under those facts.
        let assumed = if is_and {
            &left.when_true
        } else {
            &left.when_false
        };
        // Only a block holding exactly one expression is understood: any
        // other statement (notably an assignment to a tested variable) would
        // invalidate the proof.
        let mut right = match single_expression_block_body(rhs) {
            Some(body) => {
                let mut rhs_env = env.child();
                assumed.push_onto(&mut rhs_env);
                self.condition_facts(body, &rhs_env, hierarchy, ctx.nested())
            }
            None => CondFacts::default(),
        };

        // Whatever the right-hand argument may assign, or a field a self-send
        // in it may reassign, is no longer what either side proved — whether
        // or not the argument was understood. Conservatively applied to both
        // sides' facts (an `or:` skips the argument when the left side held,
        // but we cannot tell which path reached the result).
        let writes = expr_writes(rhs);
        // A block *value* (a local holding a block, a parameter, a send's
        // answer) can write actor fields live wherever it runs (ADR 0137), so
        // only a block literal's own body can be ruled out by reading it.
        let self_send = !matches!(rhs, Expression::Block(_))
            || expr_may_write_fields(rhs, &self.type_map, self.protocol_registry.as_deref());
        for side in [&mut left, &mut right] {
            for facts in [&mut side.when_true, &mut side.when_false] {
                facts.forget_written(&writes);
                if self_send {
                    facts.drop_fields();
                }
            }
        }

        if is_and {
            CondFacts {
                when_true: left.when_true.merge(right.when_true),
                when_false: left.when_false.join(&right.when_false),
            }
        } else {
            CondFacts {
                when_true: left.when_true.join(&right.when_true),
                when_false: left.when_false.merge(right.when_false),
            }
        }
    }

    /// What the condition of a loop proves when it `answered` true or false
    /// (BT-4713, BT-7336): the body starts with one answer, the statement
    /// after the loop with the other. `env` must hold the types the condition
    /// was evaluated with; for the body that is the loop-head join, which is
    /// why a variable the loop writes may be narrowed too.
    ///
    /// `self.<field>` facts are kept (BT-4788): the condition's last
    /// expression ran immediately before, and `condition_facts` drops them
    /// itself when that expression may write a field after the test.
    pub(in crate::semantic_analysis::type_checker) fn loop_condition_facts(
        &mut self,
        condition: &Expression,
        answered: bool,
        ctx: FactsCtx,
        env: &TypeEnv,
        hierarchy: &ClassHierarchy,
    ) -> Facts {
        let facts = self.condition_facts(condition, env, hierarchy, ctx);
        if answered {
            facts.when_true
        } else {
            facts.when_false
        }
    }
}

/// The condition of `[…. condition] whileTrue: [body]` / `whileFalse:`, and
/// the answer under which the body runs (BT-7336).
///
/// The condition block's last expression is evaluated right before every run
/// of the body, and right before the statement after the loop: nothing but a
/// `^` or an error ends a loop otherwise, and neither reaches that statement.
#[derive(Debug, Clone, Copy)]
pub(crate) struct LoopCondition<'a> {
    /// The condition block's last expression.
    pub(crate) expression: &'a Expression,
    /// The loop's body.
    pub(crate) body: &'a Block,
    /// The answer the body runs under: `true` for `whileTrue:`.
    pub(crate) runs_on: bool,
}

impl<'a> LoopCondition<'a> {
    /// The condition of the send, when it is such a loop over two block
    /// literals; anything else is not read.
    pub(crate) fn of(
        receiver: &'a Expression,
        selector: &MessageSelector,
        arguments: &'a [Expression],
    ) -> Option<Self> {
        let runs_on = match selector.well_known() {
            Some(WellKnownSelector::WhileTrue) => true,
            Some(WellKnownSelector::WhileFalse) => false,
            _ => return None,
        };
        let (Expression::Block(condition), [Expression::Block(body)]) = (receiver, arguments)
        else {
            return None;
        };
        if !condition.parameters.is_empty() {
            return None;
        }
        Some(Self {
            expression: statement_expression(&condition.body.last()?.expression),
            body,
            runs_on,
        })
    }
}
