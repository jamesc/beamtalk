// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0160 §2a: the call-site argument checks of lowered stdlib sends. The
//! allowlist that switches them on is `argument_guard.rs`'s
//! `class_is_guarded`.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A send that is lowered inline (`list collect: x` to `lists:map`) never
//! reaches the callee, so a callee guard cannot see its argument. Each such
//! emitter wraps the branch that has **proven** the receiver's class in the
//! same type test, from the same table ([`argument_check_for_param`]), and
//! raises through the same `beamtalk_error:raise_arg_type/6` as the callee
//! prologue. (`ensure:`, `on:do:` and `whileTrue:` are lowered for any
//! receiver expression, with no class test: the class they key on is the one
//! the construct declares, `Block`, and a non-block receiver given a bad
//! argument reports the argument error naming `class_of(receiver)`, not
//! `Block`.) Rule 3 (one wording) is
//! therefore a property of construction:
//! both paths take their facts (parameter type, name, `unchecked`) from the
//! one `MethodInfo`, and the one function here builds the raise.
//!
//! The emitters run in **every** compilation, user code included: the code
//! that calls `list collect: 5` is user code, compiled with `stdlib_mode`
//! false. They are active only when the proven class is on the allowlist
//! ([`class_is_guarded`]); with it empty no emitter changes the `.core`.

use super::CoreErlangGenerator;
use super::argument_guard::{class_guards_param_type, class_is_guarded};
use super::patterns::argument_guard_test;
use super::routing::{argument_check_for_class, argument_check_for_param};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;

/// The class name a declared type is checked as: the head of a generic.
fn declared_type_head(ty: &DeclaredType) -> Option<&str> {
    match ty {
        DeclaredType::Simple(name) => Some(name),
        DeclaredType::Generic { base, .. } => Some(base),
        _ => None,
    }
}

/// The number of arguments a block of the declared type takes: `Block(A, B, R)`
/// takes two, as the last type argument is the result. `None` for a plain
/// `Block`, which says nothing about it, and for any other type.
fn declared_block_arity(ty: &DeclaredType) -> Option<usize> {
    match ty {
        DeclaredType::Generic { base, parameters } if base == "Block" => {
            parameters.len().checked_sub(1)
        }
        _ => None,
    }
}

/// The checks of one lowered send: `(test, raise)` per checked parameter, in
/// parameter order. Empty when nothing is checked.
type CheckPlan = Vec<(Document<'static>, Document<'static>)>;

/// A class a lowered operator's branch can prove for its receiver. With
/// `static_proof` false, the proof is the class's own table guard on the bound
/// left operand ([`argument_check_for_class`]); with it true, the AST proves
/// the class (a list or string literal receiver) and no test is emitted.
pub(in crate::core_erlang) struct ProvenArm {
    pub(in crate::core_erlang) class: &'static str,
    pub(in crate::core_erlang) static_proof: bool,
}

impl CoreErlangGenerator {
    /// The checks ADR 0160 §2a calls for at a lowered send of `selector` in a
    /// branch that has proven the receiver is an instance of `proven_class`.
    ///
    /// `receiver` is `None` when the branch proves the receiver's *exact*
    /// class (`List` in an `is_list` arm), which the error then names. For a
    /// check keyed on a class the receiver only inherits from (`Object`,
    /// `ProtoObject`), it is the variable the receiver is bound to: the error
    /// names `class_of(receiver)`, as the callee prologue's `class_of(Self)`
    /// does (ADR 0160 decision 4).
    ///
    /// `args` lists the `(zero-based parameter index, bound variable)` of each
    /// argument that is a run-time value (a literal block is statically a
    /// `Block`, so its caller leaves it out). The plan is empty unless
    /// `proven_class` is on the allowlist and a listed parameter is checked:
    /// not `unchecked`, not `_`-prefixed (Rule A), and of a type the table
    /// guards. Both the facts and the table are the callee's own, from
    /// `MethodInfo`.
    fn call_site_check_plan(
        &self,
        proven_class: &str,
        selector: &str,
        receiver: Option<&str>,
        args: &[(usize, &str)],
    ) -> CheckPlan {
        if !class_is_guarded(proven_class) || self.is_shadowed_class(proven_class) {
            return Vec::new();
        }
        let Some(method) = self
            .pattern_class_hierarchy()
            .and_then(|hierarchy| hierarchy.find_method(proven_class, selector))
        else {
            return Vec::new();
        };
        let mut plan = Vec::new();
        for &(index, var) in args {
            let (Some(Some(ty)), Some(name)) =
                (method.param_types.get(index), method.param_names.get(index))
            else {
                continue;
            };
            if !class_guards_param_type(proven_class, ty) {
                continue;
            }
            let unchecked = method.unchecked_params.contains(name);
            let (Ok(check), Some(expected)) = (
                argument_check_for_param(Some(ty), name, unchecked),
                declared_type_head(ty),
            ) else {
                continue;
            };
            let subject = leaf::var(var.to_string());
            plan.push((
                argument_guard_test(check, &subject),
                self.annotate_current_send_call(raise_arg_type_doc(
                    receiver.map_or_else(
                        || leaf::atom(proven_class.to_string()),
                        |recv| {
                            form::call(
                                "beamtalk_primitive",
                                "class_of",
                                [leaf::var(recv.to_string())],
                            )
                        },
                    ),
                    selector,
                    index,
                    name,
                    expected,
                    subject,
                )),
            ));
        }
        plan
    }

    /// Whether any of the listed parameters of `selector` would be checked in
    /// a branch proving `proven_class` (so a caller can bind an operand to a
    /// variable only then, leaving every other `.core` unchanged).
    pub(in crate::core_erlang) fn call_site_checks_active(
        &self,
        proven_class: &str,
        selector: &str,
        params: &[usize],
    ) -> bool {
        let probe: Vec<(usize, &str)> = params.iter().map(|&i| (i, "_")).collect();
        !self
            .call_site_check_plan(proven_class, selector, Some("_"), &probe)
            .is_empty()
    }

    /// Wraps `arm` in `plan`: each test in turn, then `arm`; a failing test
    /// raises.
    fn apply_check_plan(plan: CheckPlan, arm: Document<'static>) -> Document<'static> {
        plan.into_iter().rev().fold(arm, |inner, (test, raise)| {
            form::case_of(
                test,
                [
                    form::clause([leaf::atom("true")], None, inner, Layout::Flat),
                    form::clause([leaf::atom("false")], None, raise, Layout::Flat),
                ],
                Layout::Flat,
            )
        })
    }

    /// Wraps `arm` in the argument checks of a lowered send of `selector`, in a
    /// branch that has proven the receiver is a `proven_class` (see
    /// [`Self::call_site_check_plan`]). Returns `arm` unchanged when nothing
    /// is checked, so an empty allowlist leaves the `.core` untouched.
    pub(in crate::core_erlang) fn with_call_site_arg_checks(
        &self,
        proven_class: &str,
        selector: &str,
        receiver: Option<&str>,
        args: &[(usize, &str)],
        arm: Document<'static>,
    ) -> Document<'static> {
        Self::apply_check_plan(
            self.call_site_check_plan(proven_class, selector, receiver, args),
            arm,
        )
    }

    /// Makes each of the listed block arguments of a primitive take the number
    /// of arguments its parameter declares (`Block(E, Boolean)` takes one), for
    /// `body`, which passes them to an Erlang function
    /// (BT-7068). `args` lists the `(zero-based parameter index, bound
    /// variable)` of each.
    ///
    /// Erlang functions that take a fun guard its arity, so a block of another
    /// arity would fail there with a `function_clause`, which says nothing about
    /// the block. `beamtalk_collection:block_of_arity/2` wraps such a block in a
    /// fun that applies it when it is called, which raises the ordinary arity
    /// error. A block that is never run raises nothing, as in a method written
    /// in Beamtalk.
    ///
    /// ```text
    /// let Block = case call 'erlang':'is_function'(Block, 1) of
    ///               <'true'> when 'true' -> Block
    ///               <'false'> when 'true' ->
    ///                 call 'beamtalk_collection':'block_of_arity'(Block, 1)
    ///             end in <body>
    /// ```
    pub(in crate::core_erlang) fn with_blocks_of_declared_arity(
        &self,
        class: &str,
        selector: &str,
        args: &[(usize, &str)],
        body: Document<'static>,
    ) -> Document<'static> {
        if self.is_shadowed_class(class) {
            return body;
        }
        let Some(method) = self
            .pattern_class_hierarchy()
            .and_then(|hierarchy| hierarchy.find_method(class, selector))
        else {
            return body;
        };
        args.iter().rev().fold(body, |body, &(index, var)| {
            let Some(arity) = method
                .param_types
                .get(index)
                .and_then(Option::as_ref)
                .and_then(declared_block_arity)
            else {
                return body;
            };
            let arity = leaf::int_lit(i64::try_from(arity).unwrap_or(i64::MAX));
            let block = || leaf::var(var.to_string());
            let block_of_arity = form::case_of(
                form::call("erlang", "is_function", [block(), arity.clone()]),
                [
                    form::clause([leaf::atom("true")], None, block(), Layout::Flat),
                    form::clause(
                        [leaf::atom("false")],
                        None,
                        form::call("beamtalk_collection", "block_of_arity", [block(), arity]),
                        Layout::Flat,
                    ),
                ],
                Layout::Flat,
            );
            form::let_in(block(), block_of_arity, body, Layout::Flat)
        })
    }

    /// A lowered send whose operands are expression documents (`[receiver,
    /// args...]`, in evaluation order) and whose class is the *declaring*
    /// class of an intrinsic that every receiver answers (`Object`,
    /// `ProtoObject`, `Block`): `perform:`, `valueWithArguments:`, ….
    ///
    /// `checked` lists the parameter indexes to test (the caller leaves out an
    /// argument that is statically of its type, like a symbol literal).
    /// With nothing checked, answers `build(operands)` unchanged. Otherwise
    /// binds every operand to a variable in order, runs the checks, then
    /// `build(vars)`; the error names `class_of(receiver)`.
    pub(in crate::core_erlang) fn with_bound_operand_checks(
        &mut self,
        declaring_class: &str,
        selector: &str,
        operands: Vec<Document<'static>>,
        checked: &[usize],
        build: impl FnOnce(Vec<Document<'static>>) -> Document<'static>,
    ) -> Document<'static> {
        let probe: Vec<(usize, &str)> = checked.iter().map(|&i| (i, "_")).collect();
        if self
            .call_site_check_plan(declaring_class, selector, Some("_"), &probe)
            .is_empty()
        {
            return build(operands);
        }
        let vars: Vec<String> = operands
            .iter()
            .map(|_| self.fresh_temp_var("OpArg"))
            .collect();
        let args: Vec<(usize, &str)> = checked.iter().map(|&i| (i, vars[i + 1].as_str())).collect();
        let plan = self.call_site_check_plan(declaring_class, selector, Some(&vars[0]), &args);
        // The checks nest the send in a `case` inside the `let`s below, out of
        // reach of the send's whole-document annotation, so it carries the
        // send's line itself (BT-4366), as `close_prelude` does for its call.
        let send =
            self.annotate_current_send_call(build(vars.iter().cloned().map(leaf::var).collect()));
        let call = Self::apply_check_plan(plan, send);
        vars.into_iter()
            .zip(operands)
            .rev()
            .fold(call, |body, (var, doc)| {
                form::let_in(leaf::var(var), doc, body, Layout::Flat)
            })
    }

    /// A lowered binary operator whose right operand (parameter 0) is checked
    /// in whichever arm proves the left operand's class.
    ///
    /// With nothing checked, answers `build(left, right)` unchanged. Otherwise
    /// binds both operands, in order, and tests the left operand against each
    /// arm in turn: the first arm that matches runs its checks, then
    /// `build(left_var, right_var)`; a left operand no arm proves runs
    /// `build` unchecked, as before (the callee's own guard covers a receiver
    /// that reaches it by dispatch). An arm with `static_proof` is proven by the
    /// AST and replaces the chain built from the arms after it, so it must be
    /// the last arm (or the only one).
    pub(in crate::core_erlang) fn with_operand_arm_checks(
        &mut self,
        selector: &str,
        arms: Vec<ProvenArm>,
        left: Document<'static>,
        right: Document<'static>,
        build: impl Fn(&mut Self, Document<'static>, Document<'static>) -> Document<'static>,
    ) -> Document<'static> {
        debug_assert!(
            arms.split_last()
                .is_none_or(|(_, rest)| rest.iter().all(|arm| !arm.static_proof)),
            "a `static_proof` arm replaces the chain after it, so it must be last"
        );
        // A probe plan decides whether anything is checked; it allocates no
        // names, so a disabled check leaves every gensym unchanged.
        let active = arms.iter().any(|arm| {
            !self
                .call_site_check_plan(arm.class, selector, None, &[(0, "_")])
                .is_empty()
        });
        if !active {
            return build(self, left, right);
        }
        let left_var = self.fresh_temp_var("OpLeft");
        let right_var = self.fresh_temp_var("OpRight");
        let call = build(
            self,
            leaf::var(left_var.clone()),
            leaf::var(right_var.clone()),
        );
        let mut chain = call.clone();
        for arm in arms.into_iter().rev() {
            let plan = self.call_site_check_plan(arm.class, selector, None, &[(0, &right_var)]);
            if plan.is_empty() {
                continue;
            }
            let checked = Self::apply_check_plan(plan, call.clone());
            chain = if arm.static_proof {
                checked
            } else {
                let Ok(proof) = argument_check_for_class(arm.class) else {
                    continue;
                };
                form::case_of(
                    argument_guard_test(proof, &leaf::var(left_var.clone())),
                    [
                        form::clause([leaf::atom("true")], None, checked, Layout::Flat),
                        form::clause([leaf::atom("false")], None, chain, Layout::Flat),
                    ],
                    Layout::Flat,
                )
            };
        }
        docvec![
            form::let_prefix(leaf::var(left_var), left),
            form::let_prefix(leaf::var(right_var), right),
            chain
        ]
    }
}

/// `call 'beamtalk_error':'raise_arg_type'(Class, Selector, N, Param, Expected, Value)`:
/// the one raise both the callee prologue and every call-site emitter use
/// (ADR 0160 Rule 3). `index` is zero-based; the error counts from one.
pub(in crate::core_erlang) fn raise_arg_type_doc(
    class: Document<'static>,
    selector: &str,
    index: usize,
    param_name: &str,
    expected: &str,
    value: Document<'static>,
) -> Document<'static> {
    form::call(
        "beamtalk_error",
        "raise_arg_type",
        [
            class,
            leaf::atom(selector.to_string()),
            leaf::int_lit(i64::try_from(index + 1).unwrap_or(i64::MAX)),
            leaf::atom(param_name.to_string()),
            leaf::atom(expected.to_string()),
            value,
        ],
    )
}

#[cfg(test)]
mod tests;
