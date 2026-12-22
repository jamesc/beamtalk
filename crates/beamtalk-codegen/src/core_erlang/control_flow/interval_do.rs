// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `(a to: b) do: [...]` and `(a to: b by: s) do: [...]` as counted loops.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! A writing block over an Interval written in place (BT-6689) compiles to the
//! counted loop `a to: b do: [...]` compiles to (`counted_loops.rs`), without
//! building the Interval, listing it and folding a closure over the list.
//! [`CoreErlangGenerator::interval_do`] is the one recognizer: the generator and
//! every predicate that must know whether a `do:` is a loop or a fold read it.

use super::super::sequencing::PrecompiledScope;
use super::super::threaded_ir;
use super::super::{CodeGenContext, CoreErlangGenerator, Result};
use super::counted_loops::CountedLoopFrame;
use super::list_ops::list_recv_to_safe_list_doc;
use super::plan::ThreadingPlan;
use crate::core_erlang::carrier::ThreadedCarrier;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression, Literal, MessageSelector};
use beamtalk_core::construct_descriptors::Construct;
use beamtalk_core::semantic_analysis::block_facts::producer_body_block;

/// The inlined-method family of this lowering: the methods it stands in for are
/// listed in `beamtalk_inlined_method.erl`.
pub(in crate::core_erlang) const INTERVAL_DO_FAMILY: &str = "interval_do";

/// A `do:` whose receiver is an Interval written in place: `(a to: b) do: [...]`
/// or `(a to: b by: s) do: [...]` with a literal one-argument block.
pub(in crate::core_erlang) struct IntervalDo<'a> {
    /// The `to:` / `to:by:` send.
    receiver: &'a Expression,
    /// `a`, `b` and, for `to:by:`, `s`, in evaluation order.
    bounds: Vec<&'a Expression>,
    /// The iterated block.
    pub(in crate::core_erlang) body: &'a Block,
}

/// The value of an Integer literal (a small one: a big literal is only tested
/// at run time, like any other expression).
fn integer_literal(expr: &Expression) -> Option<i64> {
    match expr {
        Expression::Literal(Literal::Integer(n), _) => Some(*n),
        _ => None,
    }
}

impl CoreErlangGenerator {
    /// Recognises `expr` (parentheses peeled) as an [`IntervalDo`] that lowers
    /// as a counted loop when its block threads something.
    ///
    /// Purely syntactic: whether the bounds are Integers is a run-time test
    /// (an annotation is not proof). `None` for a value-type body that writes a
    /// field: that `do:` stays a fold, whose `Self` slot is unpacked in
    /// positions (a conditional's arm) where a loop's is refused.
    pub(in crate::core_erlang) fn interval_do<'a>(
        &self,
        expr: &'a Expression,
    ) -> Option<IntervalDo<'a>> {
        let (selector, body) = producer_body_block(expr)?;
        if selector != Construct::Do.selector() || body.parameters.len() != 1 {
            return None;
        }
        let Expression::MessageSend { receiver, .. } = expr.unwrap_parens() else {
            return None;
        };
        self.interval_do_over(receiver, body)
    }

    /// [`Self::interval_do`] for a `do:` already taken apart into its receiver
    /// and its literal block.
    pub(super) fn interval_do_over<'a>(
        &self,
        receiver: &'a Expression,
        body: &'a Block,
    ) -> Option<IntervalDo<'a>> {
        let Expression::MessageSend {
            receiver: start,
            selector: selector @ MessageSelector::Keyword(_),
            arguments,
            is_cast: false,
            ..
        } = receiver
        else {
            return None;
        };
        if !matches!(
            (selector.name().as_str(), arguments.len()),
            ("to:", 1) | ("to:by:", 2)
        ) || matches!(
            // Operand parentheses are already peeled, except around `(super)`.
            start.as_ref(),
            Expression::Super(_)
                | Expression::Parenthesized { .. }
                | Expression::ClassReference { .. }
        ) || beamtalk_core::ffi_receiver::erlang_module_of_receiver(start).is_some()
        {
            return None;
        }
        if self.context == CodeGenContext::ValueType
            && !self.in_class_method()
            && self.loop_body_threads_value_self(body)
        {
            return None;
        }
        Some(IntervalDo {
            receiver,
            bounds: std::iter::once(start.as_ref()).chain(arguments).collect(),
            body,
        })
    }

    /// Generates a writing `(a to: b) do: [...]` / `(a to: b by: s) do: [...]`
    /// ([`IntervalDo`]) as the counted loop `a to: b do: [...]` compiles to,
    /// without building the `Interval` (BT-6689).
    ///
    /// The bounds are evaluated once, in source order, and one test then picks
    /// between two loops over the same body and [`ThreadingPlan`], so both
    /// answer the same carrier:
    ///
    /// - the *counted* loop over the integers `a`, `a + s`, …, when every bound
    ///   is an Integer, the step is not 0 and no method the loop stands in for
    ///   has been replaced since the stdlib was loaded
    ///   ([`Self::inlined_method_replaced_doc`], read on every entry, so a later
    ///   hot load takes effect at the next entry);
    /// - otherwise the *listed* loop: the `to:` / `to:by:` send runs as written
    ///   and `beamtalk_collection:to_list/1` lists its answer, what the `do:`
    ///   fold over any other receiver does. The errors for a non-Integer bound
    ///   or a zero step, a receiver class with its own `to:`, and a replaced
    ///   `Interval>>do:` all come from there.
    ///
    /// The body is lowered twice because one loop over either kind of element
    /// would hide from the BEAM compiler that the element is an integer, which
    /// costs a `try` per arithmetic operation (5x on a summing loop). Inside a
    /// listed loop a nested interval is listed too
    /// ([`Self::with_listed_intervals`]), so *n* nested intervals emit the
    /// innermost body *n* + 1 times, not 2^*n*.
    pub(super) fn generate_interval_do_with_mutations(
        &mut self,
        interval: &IntervalDo<'_>,
    ) -> Result<ThreadedCarrier> {
        let IntervalDo {
            receiver,
            bounds,
            body,
        } = interval;
        let plan = ThreadingPlan::new_for_letrec(self, body, None);
        self.emit_loop_convention_diagnostic(&plan, body.span);

        // A bound that needs a prelude, or a receiver an enclosing sequencing
        // pass already evaluated, leaves only the receiver's value to walk.
        let countable = !self.listed_intervals
            && !self.precompiled_subexprs_contains(receiver)
            && bounds
                .iter()
                .all(|b| !self.precompiled_subexprs_contains(b) && !self.subexpr_needs_prelude(b));
        if !countable {
            let value = self
                .lower_expression(receiver)?
                .into_value("Interval receiver")?;
            return self
                .listed_interval_loop(value, body, &plan)
                .map(ThreadedCarrier::new);
        }

        let mut bindings: Vec<Document<'static>> = Vec::with_capacity(bounds.len());
        let mut vars = Vec::with_capacity(bounds.len());
        for bound in bounds {
            let code = self.expression_doc(bound)?;
            let var = self.fresh_temp_var("temp");
            bindings.push(form::let_prefix(leaf::var(var.clone()), code));
            vars.push(var);
        }

        let counter = self.fresh_temp_var("loopidx");
        let step = vars
            .get(2)
            .map_or_else(|| leaf::int_lit(1), |v| leaf::var(v.clone()));
        let frame = CountedLoopFrame {
            preamble: Document::Nil,
            fn_name: threaded_ir::COUNTED_LOOP_FN.to_string(),
            condition_prelude: Document::Nil,
            condition_value: Self::interval_in_range_doc(&counter, bounds, &vars),
            next_counter: form::call("erlang", "+", [leaf::var(counter.clone()), step]),
            initial_counter: leaf::var(vars[0].clone()),
            body_param: body.parameters.first().map(|p| p.name.to_string()),
            counter,
            element: None,
        };
        let entry_version = self.state_version();
        let integer_loop = self.generate_counted_stateful_loop(&frame, body, &plan)?;
        let after_integer_loop = self.state_version();

        let value = self.interval_send_doc(receiver, bounds, &vars)?;
        let warnings = self.codegen_warnings.len();
        let list_loop =
            self.with_listed_intervals(|this| this.listed_interval_loop(value, body, &plan))?;
        let errors = threaded_ir::verify_alternative_loops(
            entry_version,
            &[after_integer_loop, self.state_version()],
            body.span,
        );
        self.report_threaded_ir_verify_errors(&errors, "interval loop alternatives", body.span);
        // The second lowering of the body reports what the first one did; only a
        // finding of its own (a verifier error in the listed loop) is new.
        for warning in self.codegen_warnings.split_off(warnings) {
            if !self.codegen_warnings.contains(&warning) {
                self.codegen_warnings.push(warning);
            }
        }

        bindings.push(form::case_of(
            Self::inlined_method_replaced_doc(INTERVAL_DO_FAMILY),
            [
                form::clause(
                    [leaf::atom("false")],
                    Self::integer_bounds_guard(bounds, &vars),
                    integer_loop,
                    Layout::Flat,
                ),
                form::clause([leaf::var("_")], None, list_loop, Layout::Flat),
            ],
            Layout::Flat,
        ));
        Ok(ThreadedCarrier::new(Document::Vec(bindings)))
    }

    /// Runs `f` with every interval `do:` inside it lowered as a listed loop
    /// only.
    fn with_listed_intervals<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let outer = std::mem::replace(&mut self.listed_intervals, true);
        let result = f(self);
        self.listed_intervals = outer;
        result
    }

    /// The loop of `body` over the elements of the evaluated receiver `value`:
    /// its counter is the list of the elements still to visit.
    fn listed_interval_loop(
        &mut self,
        value: Document<'static>,
        body: &Block,
        plan: &ThreadingPlan,
    ) -> Result<Document<'static>> {
        let list_var = self.fresh_temp_var("temp");
        let elements = self.fresh_temp_var("Elems");
        let counter = self.fresh_temp_var("loopidx");
        let rest = || leaf::var(counter.clone());
        let frame = CountedLoopFrame {
            preamble: list_recv_to_safe_list_doc(value, None, list_var, elements.clone()),
            fn_name: threaded_ir::COUNTED_LOOP_FN.to_string(),
            condition_prelude: Document::Nil,
            condition_value: form::call("erlang", "=/=", [rest(), Document::Str("[]")]),
            next_counter: form::call("erlang", "tl", [rest()]),
            initial_counter: leaf::var(elements),
            body_param: body.parameters.first().map(|p| p.name.to_string()),
            element: Some((
                self.fresh_temp_var("Elem"),
                form::call("erlang", "hd", [rest()]),
            )),
            counter,
        };
        self.generate_counted_stateful_loop(&frame, body, plan)
    }

    /// The Interval send `receiver`, compiled as anywhere else, with its `bounds`
    /// already evaluated into `vars`: it reads them back instead of evaluating
    /// them again.
    fn interval_send_doc(
        &mut self,
        receiver: &Expression,
        bounds: &[&Expression],
        vars: &[String],
    ) -> Result<Document<'static>> {
        let mut scope = PrecompiledScope::new();
        for (bound, var) in bounds.iter().zip(vars) {
            // A literal or variable is read again in place: it has no effect
            // to repeat, and a send may match a literal operand structurally.
            if !Self::is_trivial_subexpr(bound) {
                self.register_precompiled_subexpr(
                    &mut scope,
                    bound,
                    leaf::var(var.clone()),
                    false,
                )?;
            }
        }
        let value = self
            .lower_expression(receiver)?
            .into_value("Interval receiver")?;
        self.finish_precompiled_scope(scope)?;
        Ok(value)
    }

    /// The guard of the counted loop: every bound is an Integer and the step is
    /// not 0. An Integer literal needs no test; `None` when nothing does.
    fn integer_bounds_guard(bounds: &[&Expression], vars: &[String]) -> Option<Document<'static>> {
        let mut tests: Vec<Document<'static>> = Vec::new();
        for (i, (bound, var)) in bounds.iter().zip(vars).enumerate() {
            let literal = integer_literal(bound);
            if literal.is_none() {
                tests.push(form::call("erlang", "is_integer", [leaf::var(var.clone())]));
            }
            // The step: `to:by:` raises on 0.
            if i == 2 && literal.is_none_or(|n| n == 0) {
                tests.push(form::call(
                    "erlang",
                    "=/=",
                    [leaf::var(var.clone()), leaf::int_lit(0)],
                ));
            }
        }
        tests
            .into_iter()
            .reduce(|a, b| form::call("erlang", "and", [a, b]))
    }

    /// Whether the integer `counter` is still in range: `=<` the end for an
    /// upward step, `>=` for a downward one. A literal step decides at compile
    /// time.
    fn interval_in_range_doc(
        counter: &str,
        bounds: &[&Expression],
        vars: &[String],
    ) -> Document<'static> {
        let compare = |op: &str| {
            form::call(
                "erlang",
                op,
                [leaf::var(counter.to_string()), leaf::var(vars[1].clone())],
            )
        };
        let step = bounds.get(2).map_or(Some(1), |step| integer_literal(step));
        match step {
            Some(n) if n > 0 => compare("=<"),
            Some(_) => compare(">="),
            None => form::case_of(
                form::call(
                    "erlang",
                    ">",
                    [leaf::var(vars[2].clone()), leaf::int_lit(0)],
                ),
                [
                    form::clause([leaf::atom("true")], None, compare("=<"), Layout::Flat),
                    form::clause([leaf::atom("false")], None, compare(">="), Layout::Flat),
                ],
                Layout::Flat,
            ),
        }
    }
}
