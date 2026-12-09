// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Transform/aggregate list operations: `inject:into:`, `flatMap:`, `count:`,
//! `takeWhile:`, `dropWhile:`, `partition:`, `groupBy:`, and `sort:`.

use super::super::super::intrinsics::validate_block_arity_exact;
use super::super::super::{CoreErlangGenerator, Result};
use super::super::{BodyKind, ThreadingPlan};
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
    fn list_selector_case_doc(
        &self,
        list_var: String,
        recv_code: Document<'static>,
        body_var: String,
        body_code: Document<'static>,
        selector: &str,
        list_branch: Document<'static>,
    ) -> Document<'static> {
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
        }
        // Pure-block fast path — emit inline lists:foldl instead of
        // calling beamtalk_collection:inject_into at runtime.
        // This eliminates: (1) the runtime function call overhead, (2) the to_list
        // indirection when receiver is already a list.
        //
        // lists:foldl calls Fun(Elem, Acc) but Beamtalk convention is Block(Acc, Elem).
        // For literal blocks, we compile the body directly with swapped parameter order
        // (Elem, Acc) to avoid any wrapper overhead. For non-literal callables, we fall
        // back to beamtalk_collection:inject_into which handles arg swapping at runtime.
        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let safe_list_var = self.fresh_temp_var("temp");
        let init_var = self.fresh_temp_var("temp");
        let init_code = self.expression_doc(initial)?;
        let lambda_var = self.fresh_temp_var("temp");

        // Generate the foldl fun: for literal blocks, compile body with swapped
        // parameter order; for non-literal, use runtime arg-swap wrapper.
        let foldl_fun_doc = if let Expression::Block(body_block) = body {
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
            self.with_actor_closure(body_block.span, |this| {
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
            })?
        } else {
            // Non-literal callable: wrap to swap args at runtime.
            let body_var = self.fresh_temp_var("temp");
            let body_code =
                self.non_literal_callable_doc(body, Construct::InjectInto.selector(), 2)?;
            docvec![
                form::let_prefix(leaf::var(body_var.clone()), body_code),
                form::fun_of(
                    [leaf::var("Elem"), leaf::var("Acc")],
                    self.annotate_current_send_call(docvec![
                        "apply ",
                        leaf::var(body_var),
                        " (Acc, Elem)"
                    ]),
                    Layout::Flat,
                ),
            ]
        };

        Ok(Lowered::Value(docvec![
            super::list_recv_to_safe_list_doc(recv_code, None, list_var, safe_list_var.clone()),
            form::let_prefix(leaf::var(init_var.clone()), init_code),
            form::let_prefix(leaf::var(lambda_var.clone()), foldl_fun_doc),
            ThreadingPlan::foldl_expr_doc(&lambda_var, leaf::var(init_var), &safe_list_var),
        ]))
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
    /// With mutations: uses `lists:foldl` processing ALL elements, tracking
    /// a `StillTaking` flag that flips to false on first predicate failure.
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
        )))
    }

    /// Generates stateful `takeWhile:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{ResultList, StillTaking, StateVars...}`.
    /// All elements are processed. Once predicate returns false, `StillTaking` flips
    /// to false and all subsequent elements are excluded regardless of predicate.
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
    /// With mutations: uses `lists:foldl` processing ALL elements, tracking
    /// a `StillDropping` flag that flips to false on first predicate failure.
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
        )))
    }

    /// Generates stateful `partition:` using `lists:foldl` with state threading.
    ///
    /// Accumulator is `{MatchList, NoMatchList, StateVars...}`.
    /// Result is `{lists:reverse(MatchList), lists:reverse(NoMatchList)}` (a 2-tuple, converted to
    /// `#(matches, nonMatches)` by the runtime).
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
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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

    /// Generates code for `list sort:` with mutation analysis.
    ///
    /// Without mutations: falls through to `beamtalk_list:sort_with/2`.
    /// With mutations: uses process dictionary to thread state through the
    /// sort comparator, since `lists:sort/2` controls comparison order and
    /// the comparator must return a plain boolean.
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
            return self
                .generate_list_sort_with_mutations(receiver, body_block)
                .map(ThreadedCarrier::into_doc)
                .map(Lowered::Value);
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
        )))
    }

    /// Generates stateful `sort:` using process dictionary for state threading.
    ///
    /// Strategy:
    /// 1. Pack current state into a process dictionary key unique to this invocation
    ///    (a fresh `erlang:make_ref/0`, not a fixed atom — nested/recursive
    ///    calls to the same call site each get their own key, so they can't stomp
    ///    each other's state).
    /// 2. Build a wrapper comparator that reads state, runs the block body
    ///    (a [`BodyKind::FoldlSort`] fold body), writes updated state back,
    ///    returns boolean result
    /// 3. Call `lists:sort/2` with the wrapper, inside a `try` whose catch arm
    ///    erases the key before re-raising (BT-3779: a comparator `^` or
    ///    exception must not leak the per-call key)
    /// 4. Read final state from process dictionary and erase the key
    ///    (`erlang:erase/1` does both)
    ///
    /// This approach is necessary because `lists:sort` controls comparison order
    /// and the comparator must return a plain boolean — we can't use foldl.
    ///
    /// Always uses the map-accumulator path (the plan is built without a
    /// tuple accumulator): the state crossing the process dictionary is the
    /// `StateAcc` map.
    pub(in crate::core_erlang) fn generate_list_sort_with_mutations(
        &mut self,
        receiver: &Expression,
        body: &Block,
    ) -> Result<ThreadedCarrier> {
        let plan = ThreadingPlan::new(self, body, None);
        self.emit_loop_convention_diagnostic(&plan, body.span);

        let list_var = self.fresh_temp_var("temp");
        let recv_code = self.expression_doc(receiver)?;
        let safe_list_var = self.fresh_temp_var("temp");
        let wrapper_var = self.fresh_temp_var("temp");

        let param_a = body.parameters.first().map_or("_A", |p| p.name.as_str());
        let param_b = body.parameters.get(1).map_or("_B", |p| p.name.as_str());
        let var_a = Self::to_core_erlang_var(param_a);
        let var_b = Self::to_core_erlang_var(param_b);

        // `state_key_var` names the Core Erlang variable bound to the
        // `make_ref()` key at runtime; `state_key_doc` is a Document
        // referencing that variable (not an atom literal).
        let state_key_var = self.fresh_temp_var("SortStateKey");
        let state_key_doc = leaf::var(state_key_var.clone());

        // Map-accumulator path (always used for sort — see doc comment above).
        let (pack_doc, init_state) = plan.generate_pack_prefix(self);

        let mut docs: Vec<Document<'static>> = Vec::new();
        docs.push(pack_doc);
        docs.push(super::list_recv_to_safe_list_doc(
            recv_code,
            Some(Construct::Sort.selector()),
            list_var,
            safe_list_var.clone(),
        ));
        // `let W = fun (A, B) -> let StateAcc = get(K) in ` stays open: the
        // comparator body and the `in` that closes `W` are pushed below, so the
        // `let` for `W` is written out and only its `fun` is a constructor.
        docs.push(docvec![
            form::let_prefix(
                leaf::var(state_key_var.clone()),
                form::call("erlang", "make_ref", []),
            ),
            form::let_discard(form::call(
                "erlang",
                "put",
                [state_key_doc.clone(), leaf::var(init_state)],
            )),
            "let ",
            leaf::var(wrapper_var.clone()),
            " = ",
            form::fun_of(
                [leaf::var(var_a.clone()), leaf::var(var_b.clone())],
                form::let_prefix(
                    leaf::var("StateAcc"),
                    form::call("erlang", "get", [state_key_doc.clone()]),
                ),
                Layout::Flat,
            ),
        ]);

        // BT-3771: the comparator is a closed `fun` whose own entry state is
        // the `StateAcc` it just read from the process dictionary, so its
        // body lowers like every other fold body: through
        // `generate_foldl_loop_body` (one verified `Threaded` node, inside
        // `with_branch_context`, so the body starts from `StateAcc` and the
        // enclosing scope's `State`/`StateAcc` version is restored on exit).
        // Hand-lowered against the enclosing version instead, a write here
        // read the enclosing `State{N}` rather than `StateAcc` (dropping the
        // previous comparisons' writes), and a nested loop's `StateAcc{N}`
        // references were left unbound.
        self.push_scope();
        if let Some(param) = body.parameters.first() {
            self.bind_var(&param.name, &var_a);
        }
        if let Some(param) = body.parameters.get(1) {
            self.bind_var(&param.name, &var_b);
        }
        let (body_doc, _) = self.generate_foldl_loop_body(
            body,
            &plan,
            &BodyKind::FoldlSort { state_key_var },
            "StateAcc",
            0,
        )?;
        docs.push(body_doc);
        self.pop_scope();

        let sorted_var = self.fresh_temp_var("SortedList");
        let sort_result_var = self.fresh_temp_var("SortResult");
        let type_var = self.fresh_temp_var("SortType");
        let error_var = self.fresh_temp_var("SortError");
        let stack_var = self.fresh_temp_var("SortStack");
        let state_out = self.fresh_temp_var("StOut");

        // BT-3779: the per-call key must be erased on every exit path out of
        // `lists:sort`. A `^` in the comparator throws `$bt_nlr` (and any
        // other exception propagates) straight through `lists:sort`, so the
        // key is erased in a catch-all arm that then re-raises the original
        // class/reason/stacktrace unchanged via `raw_raise` — the NLR term
        // (which already carries the comparator's state) is untouched. On the
        // normal path `erlang:erase/1` both reads the final state and removes
        // the key.
        docs.push(docvec![
            " in ",
            form::let_in(
                leaf::var(sorted_var.clone()),
                form::try_of_catch(
                    form::call(
                        "lists",
                        "sort",
                        [leaf::var(wrapper_var), leaf::var(safe_list_var)],
                    ),
                    [leaf::var(sort_result_var.clone())],
                    leaf::var(sort_result_var),
                    [
                        leaf::var(type_var.clone()),
                        leaf::var(error_var.clone()),
                        leaf::var(stack_var.clone()),
                    ],
                    docvec![
                        form::let_discard(form::call("erlang", "erase", [state_key_doc.clone()])),
                        Self::emit_raw_raise(type_var, error_var, stack_var),
                    ],
                    Layout::Flat,
                ),
                docvec![
                    form::let_prefix(
                        leaf::var(state_out.clone()),
                        form::call("erlang", "erase", [state_key_doc]),
                    ),
                    plan.generate_extract_suffix_doc(&state_out, self),
                    form::tuple([leaf::var(sorted_var), leaf::var(state_out)]),
                ],
                Layout::Flat,
            ),
        ]);

        Ok(ThreadedCarrier::new(Document::Vec(docs)))
    }
}
