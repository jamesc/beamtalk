// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Transform/aggregate list operations: `inject:into:`, `flatMap:`, `count:`,
//! `takeWhile:`, `dropWhile:`, `partition:`, `groupBy:`, and `sort:`.

use super::super::super::intrinsics::validate_block_arity_exact;
use super::super::super::{CodeGenError, CoreErlangGenerator, Result};
use super::fold_driver::FoldOp;
use crate::core_erlang::carrier::{Lowered, ThreadedCarrier};
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, leaf};
use beamtalk_core::ast::{Block, Expression};
use beamtalk_core::construct_descriptors::Construct;

impl CoreErlangGenerator {
    /// The unthreaded form of a list selector: bind the receiver and the
    /// callable, then `case is_list(L)` picks `list_branch` for a list and a
    /// runtime send of `selector` for anything else.
    #[allow(clippy::too_many_arguments)] // the pieces of one list-op footer
    fn list_selector_case_doc(
        &self,
        list_var: String,
        recv_code: Document<'static>,
        body_var: String,
        body_code: Document<'static>,
        selector: &str,
        list_branch: Document<'static>,
        checked: bool,
    ) -> Document<'static> {
        // ADR 0160 §2a: the `is_list`-true arm proves `List`.
        let list_branch = self.list_arm_arg_checks(selector, &body_var, checked, list_branch);
        docvec![
            form::let_prefix(leaf::var(list_var.clone()), recv_code),
            form::let_prefix(leaf::var(body_var.clone()), body_code),
            form::case_of(
                form::call("erlang", "is_list", [leaf::var(list_var.clone())]),
                [
                    form::clause([leaf::atom("true")], None, list_branch, Layout::Flat),
                    form::clause(
                        [leaf::atom("false")],
                        None,
                        // BT-4366: the fallback send is nested in the list-type `case`, so the
                        // call node carries the send's line itself.
                        self.runtime_send_call(
                            leaf::var(list_var),
                            selector,
                            vec![leaf::var(body_var)],
                        ),
                        Layout::Flat,
                    ),
                ],
                Layout::Flat,
            ),
        ]
    }

    /// Generates code for `list count:` with mutation analysis.
    ///
    /// Without mutations: falls through to `lists:filter` + `erlang:length`.
    /// With mutations: uses `lists:foldl` with a count accumulator, processing
    /// all elements for state threading.
    pub(in crate::core_erlang) fn generate_list_count(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::Count.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list count: [:item | item > 0]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_count_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }
        // No mutations: use lists:filter + erlang:length
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::Count.selector(), 1)?;
        let filtered_var = self.fresh_temp_var("temp");

        let list_branch = docvec![
            form::let_prefix(
                leaf::var(filtered_var.clone()),
                form::call(
                    "lists",
                    "filter",
                    [leaf::var(body_var.clone()), leaf::var(list_var.clone())],
                ),
            ),
            form::call("erlang", "length", [leaf::var(filtered_var)]),
        ];
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::Count.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `count:` using `lists:foldl` with state threading
    /// and a count accumulator.
    ///
    /// All elements are processed. Accumulator is `{Count, StateVars...}`.
    pub(in crate::core_erlang) fn generate_list_count_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::Count)
    }

    /// Generates code for `list flatMap:` with mutation analysis.
    ///
    /// Without mutations: falls through to `lists:flatmap/2`.
    /// With mutations: uses `lists:foldl` like `collect:` (accumulates reversed
    /// sub-lists), then `lists:append(lists:reverse(...))` to flatten.
    pub(in crate::core_erlang) fn generate_list_flat_map(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::FlatMap.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list flatMap: [:item | #(item, item * 2)]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_flat_map_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // No mutations: use lists:flatmap
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::FlatMap.selector(), 1)?;

        let list_branch = form::call(
            "lists",
            "flatmap",
            [leaf::var(body_var.clone()), leaf::var(list_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::FlatMap.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `flatMap:` using `lists:foldl` with state threading.
    ///
    /// Uses `FoldlCollect` body kind to build a reversed list of sub-lists, then
    /// reverses and appends (flattens) the result.
    ///
    /// Accumulator is `{ResultList, StateVars...}` (tuple) or `{ResultList, StateAcc}` (map).
    pub(in crate::core_erlang) fn generate_list_flat_map_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::FlatMap)
    }

    pub(in crate::core_erlang) fn generate_list_inject(
        &mut self,
        receiver: &Expression,
        initial: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        self.generate_list_inject_for(receiver, initial, body, Construct::InjectInto.selector())
    }

    /// [`Self::generate_list_inject`] for a fold that stands in for
    /// `guard_selector` (BT-3916): `inject:into:` for the message itself, or
    /// the user's `eachWithIndex:` / `do:separatedBy:` that
    /// `enumeration_ops.rs` lowers through a synthetic `inject:into:`. The
    /// receiver guard of a writing fold checks that selector.
    pub(in crate::core_erlang) fn generate_list_inject_for(
        &mut self,
        receiver: &Expression,
        initial: &Expression,
        body: &Expression,
        guard_selector: &str,
    ) -> Result<Lowered> {
        // Validate body block arity (must be 2-arg: accumulator and element)
        validate_block_arity_exact(
            body,
            2,
            Construct::InjectInto.selector(),
            "Fix: The body block must take two arguments (accumulator and element):\n\
             \x20 list inject: 0 into: [:sum :each | sum + each]",
        )?;

        // Check if body is a literal block (enables mutation analysis)
        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_inject_with_mutations(receiver, initial, body_block, guard_selector)
                .map(Lowered::Carrier);
        }
        // Pure-block fast path for a list: inline `lists:foldl`. Any other
        // receiver is sent the message, like every other list op (BT-6946), so
        // a class's own `inject:into:` runs and the rest reach `Collection`'s.
        //
        // lists:foldl calls Fun(Elem, Acc) but Beamtalk convention is Block(Acc, Elem).
        // For literal blocks, we compile the body directly with swapped parameter order
        // (Elem, Acc) to avoid any wrapper overhead. A non-literal callable is wrapped
        // to swap its arguments, in the list arm only.
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let init_var = self.fresh_temp_var("temp");
        let init_code = self.expression_doc(initial)?;
        // The callable as bound ahead of the receiver test: a literal block in
        // foldl's parameter order, anything else as it is.
        let callable_var = self.fresh_temp_var("temp");

        // Generate the foldl fun: for literal blocks, compile body with swapped
        // parameter order; for non-literal, use runtime arg-swap wrapper.
        let (callable_doc, foldl_fun, send_fun) = if let Expression::Block(body_block) = body {
            // Literal block: compile directly with foldl parameter order (Elem, Acc).
            // Block params: [0] = acc, [1] = elem (Beamtalk convention)
            // Foldl fun params: (Elem, Acc) (Erlang convention)
            let acc_param = body_block
                .parameters
                .first()
                .map_or("_", |p| p.name.as_str());
            let elem_param = body_block
                .parameters
                .get(1)
                .map_or("_", |p| p.name.as_str());
            let acc_var = Self::to_core_erlang_var(acc_param);
            let elem_var = Self::to_core_erlang_var(elem_param);

            // A closed `fun`: its body's state-version bumps (BT-3737: a
            // conditional with a block-local write) must not leak out. It is an
            // actor closure (ADR 0137 §3): it reads the cell, and the call to
            // `lists:foldl` is the bracket.
            let fun = self.with_actor_closure(|this| {
                let body_doc = this.with_closed_fun_scope(|this| {
                    // Bind in swapped order: foldl's first param is Elem, second is Acc
                    if let Some(param) = body_block.parameters.get(1) {
                        this.bind_var(&param.name, &elem_var);
                    }
                    if let Some(param) = body_block.parameters.first() {
                        this.bind_var(&param.name, &acc_var);
                    }
                    this.generate_block_body(body_block)
                })?;

                // fun (Elem, Acc) -> <body>
                Ok(form::fun_of(
                    [leaf::var(elem_var.clone()), leaf::var(acc_var.clone())],
                    body_doc,
                    Layout::Flat,
                ))
            })?;
            let as_sent = self.swapped_fold_callable_doc(&callable_var);
            (fun, leaf::var(callable_var.clone()), as_sent)
        } else {
            let callable =
                self.non_literal_callable_doc(body, Construct::InjectInto.selector(), 2)?;
            // ADR 0160 §2a: the inlined fold never reaches the callee's own
            // guard, so its callable is checked in the list arm. The check is
            // keyed on the declaring class (`Collection`) and names
            // `class_of(receiver)`, as the callee prologue does.
            let swapped = self.swapped_fold_callable_doc(&callable_var);
            let checked = self.with_call_site_arg_checks(
                "Collection",
                Construct::InjectInto.selector(),
                Some(&list_var),
                &[(1, &callable_var)],
                swapped,
            );
            (callable, checked, leaf::var(callable_var.clone()))
        };
        let fold = form::call(
            "lists",
            "foldl",
            [
                foldl_fun,
                leaf::var(init_var.clone()),
                leaf::var(list_var.clone()),
            ],
        );
        let send = self.runtime_send_call(
            leaf::var(list_var.clone()),
            Construct::InjectInto.selector(),
            vec![leaf::var(init_var.clone()), send_fun],
        );

        Ok(Lowered::Value(docvec![
            form::let_prefix(leaf::var(list_var.clone()), recv_code),
            form::let_prefix(leaf::var(init_var), init_code),
            form::let_prefix(leaf::var(callable_var), callable_doc),
            Self::type_test_case(
                form::call("erlang", "is_list", [leaf::var(list_var)]),
                fold,
                send
            ),
        ]))
    }

    /// `fun (Acc, Elem) -> apply Callable (Elem, Acc)`: the two-argument
    /// callable bound to `callable_var` with its parameters swapped, between
    /// `inject:into:`'s order and `lists:foldl/3`'s.
    fn swapped_fold_callable_doc(&mut self, callable_var: &str) -> Document<'static> {
        let first = self.fresh_temp_var("FoldArg");
        let second = self.fresh_temp_var("FoldArg");
        form::fun_of(
            [leaf::var(first.clone()), leaf::var(second.clone())],
            self.annotate_current_send_call(docvec![
                "apply ",
                leaf::var(callable_var.to_string()),
                " (",
                leaf::var(second),
                ", ",
                leaf::var(first),
                ")"
            ]),
            Layout::Flat,
        )
    }

    pub(in crate::core_erlang) fn generate_list_inject_with_mutations(
        &mut self,
        receiver: &Expression,
        initial: &Expression,
        body: &Block,
        guard_selector: &str,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(
            receiver,
            body,
            FoldOp::Inject {
                initial,
                guard: guard_selector,
            },
        )
    }

    // ── takeWhile:/dropWhile:/groupBy:/partition:/sort: ─────────

    /// Generates code for `list takeWhile:` with mutation analysis.
    ///
    /// Without mutations: falls through to `lists:takewhile/2`.
    /// With mutations: uses `lists:foldl`, tracking a `StillTaking` flag that
    /// flips to false on first predicate failure. In a cell frame the lambda
    /// skips the block once the flag is false (BT-5997); elsewhere it still
    /// evaluates every element.
    pub(in crate::core_erlang) fn generate_list_take_while(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::TakeWhile.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list takeWhile: [:item | item < 10]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_take_while_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // No mutations: use lists:takewhile
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::TakeWhile.selector(), 1)?;

        let list_branch = form::call(
            "lists",
            "takewhile",
            [leaf::var(body_var.clone()), leaf::var(list_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::TakeWhile.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `takeWhile:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{ResultList, StillTaking, StateVars...}`.
    /// Once predicate returns false, `StillTaking` flips to false and all
    /// subsequent elements are excluded and, in every frame, not evaluated.
    pub(in crate::core_erlang) fn generate_list_take_while_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::TakeWhile)
    }

    /// Generates code for `list dropWhile:` with mutation analysis.
    ///
    /// Without mutations: falls through to `lists:dropwhile/2`.
    /// With mutations: uses `lists:foldl`, tracking a `StillDropping` flag that
    /// flips to false on first predicate failure; from then on the block is
    /// skipped and each item is kept (BT-5997, BT-6008).
    pub(in crate::core_erlang) fn generate_list_drop_while(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::DropWhile.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list dropWhile: [:item | item < 10]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_drop_while_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // No mutations: use lists:dropwhile
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::DropWhile.selector(), 1)?;

        let list_branch = form::call(
            "lists",
            "dropwhile",
            [leaf::var(body_var.clone()), leaf::var(list_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::DropWhile.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `dropWhile:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{ResultList, StillDropping, StateVars...}`.
    pub(in crate::core_erlang) fn generate_list_drop_while_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::DropWhile)
    }

    /// Generates code for `list partition:` with mutation analysis.
    ///
    /// Without mutations: falls through to `beamtalk_list:partition/2`.
    /// With mutations: uses `lists:foldl` routing each element to one of two lists.
    pub(in crate::core_erlang) fn generate_list_partition(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::Partition.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list partition: [:item | item > 0]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_partition_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // No mutations: use beamtalk_list:partition
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::Partition.selector(), 1)?;

        let list_branch = form::call(
            "beamtalk_list",
            "partition",
            [leaf::var(list_var.clone()), leaf::var(body_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::Partition.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `partition:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{MatchList, NoMatchList, StateVars...}`.
    /// Result is `beamtalk_list:partition_result(Match, NoMatch)`: the `Dictionary`
    /// `partition:` answers when the block writes nothing (BT-5997, BT-6008).
    pub(in crate::core_erlang) fn generate_list_partition_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::Partition)
    }

    /// Generates code for `list groupBy:` with mutation analysis.
    ///
    /// Without mutations: falls through to `beamtalk_list:group_by/2`.
    /// With mutations: uses `lists:foldl` building a map where each key
    /// maps to the list of elements that produced that key.
    pub(in crate::core_erlang) fn generate_list_group_by(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            1,
            Construct::GroupBy.selector(),
            "Fix: The body block must take one argument (each element):\n\
             \x20 list groupBy: [:item | item isEven]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            return self
                .generate_list_group_by_with_mutations(receiver, body_block)
                .map(Lowered::Carrier);
        }

        // No mutations: use beamtalk_list:group_by
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::GroupBy.selector(), 1)?;

        let list_branch = form::call(
            "beamtalk_list",
            "group_by",
            [leaf::var(list_var.clone()), leaf::var(body_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::GroupBy.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }

    /// Generates stateful `groupBy:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{GroupMap, StateVars...}`.
    /// The key block result is used to group elements into a map.
    pub(in crate::core_erlang) fn generate_list_group_by_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        self.generate_fold_with_mutations(receiver, body, FoldOp::GroupBy)
    }

    /// Generates code for `list sort:`: `beamtalk_list:sort_with/2`.
    ///
    /// A comparator that writes an outer local is a compile error (BT-6034,
    /// `Escape::SortComparator`): `lists:sort/2` controls the comparison order
    /// and needs a plain boolean back, so the write cannot be threaded and
    /// would depend on an unspecified call order. Semantic analysis rejects it
    /// before codegen; reaching here with one is refused rather than dropping
    /// the write.
    pub(in crate::core_erlang) fn generate_list_sort(
        &mut self,
        receiver: &Expression,
        body: &Expression,
    ) -> Result<Lowered> {
        validate_block_arity_exact(
            body,
            2,
            Construct::Sort.selector(),
            "Fix: The body block must take two arguments (elements to compare):\n\
             \x20 list sort: [:a :b | a < b]",
        )?;

        if let Some(body_block) = self.block_needs_mutation_threading(body) {
            // A value-type `self.field :=` in the comparator keeps the
            // structured field-assignment rejection every fold body gives it
            // (a comparator threads no `Self`).
            for expr in super::super::super::util::collect_body_exprs(&body_block.body) {
                self.reject_unthreadable_value_self_field_write(expr, false)?;
            }
            // Only a write to a variable bound outside the comparator is the
            // refused shape (the validator's rule). `block_needs_mutation_threading`
            // is the wider threading gate: in the REPL it also holds for a
            // comparator that only assigns its own block locals, which stays a
            // plain `sort_with`. (Names are judged against the codegen scope, not
            // `binds_threadable_local`, which counts every REPL name as a binding;
            // a REPL-binding write is semantic analysis' error, with the session's
            // known variables.)
            let writes_outer_local =
                !beamtalk_core::semantic_analysis::block_facts::threaded_block_writes(
                    &[body_block],
                    &|name| self.lookup_var(name).is_some(),
                )
                .is_empty();
            if writes_outer_local {
                return Err(CodeGenError::UnsupportedFeature {
                    feature: "a `sort:` comparator that assigns a captured variable (the sort \
                              decides the comparison order, so the write would be order-dependent)"
                        .into(),
                    span: Some(body_block.span),
                });
            }
        }

        // No mutations: use beamtalk_list:sort_with
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let body_var = self.fresh_temp_var("temp");
        let body_code = self.list_op_callable_doc(body, Construct::Sort.selector(), 2)?;

        let list_branch = form::call(
            "beamtalk_list",
            "sort_with",
            [leaf::var(list_var.clone()), leaf::var(body_var.clone())],
        );
        Ok(Lowered::Value(self.list_selector_case_doc(
            list_var,
            recv_code,
            body_var,
            body_code,
            Construct::Sort.selector(),
            list_branch,
            Self::extract_block_literal(body).is_none(),
        )))
    }
}
