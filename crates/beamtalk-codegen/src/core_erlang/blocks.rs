// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Block (closure) code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! This module handles code generation for Beamtalk blocks (closures):
//! - Block (plain fun) compilation, and the Erlang-interop wrapper for a block
//!   crossing into plain Erlang code
//! - Block-body statement sequencing (classification and per-statement
//!   dispatch: destructure, field/local assignment, threaded control flow)
//! - The captured-mutation / unsafe-self-send analysis
//!
//! Note: pattern matching (`match:`) and destructuring extraction live in
//! [`super::patterns`]; other expression code generation stays in
//! [`super::expressions`].
//!
//! # A block that writes a captured local is never a closure that runs
//!
//! The construct that runs such a block lowers it in place (a loop, a
//! conditional, `value`, `on:do:` ...). ADR 0133 makes every other position a
//! compile error: a stored, returned or passed block may read a captured local
//! but not assign it. The stateful (`StateAcc`-threading) closure that once
//! served those positions is gone (BT-5914, BT-5919).
//!
//! What still reaches [`CoreErlangGenerator::generate_block`] with a write is a
//! block literal that is only *answered*, never run: the arm of a `match:`
//! (`#a -> [t := t + 1]` answers the block, it does not run it), a conditional's
//! arm, a loop body or a handler whose value is dropped.
//! `generate_unrun_writing_block` lowers it in place, as a closed `fun` of the
//! block's arity that raises `stateful_block_dispatch` if it is ever applied.
//! `tests/tier2_dead_corpus.rs` compiles a generated corpus (host kind x position
//! x holder x what the block writes) through the full pipeline to show that
//! every validated source takes one of those two routes.

use super::generator::BuilderInstanceSuper;
use super::{CodeGenError, CoreErlangGenerator, Result};
use crate::core_erlang::threading_analysis::ThreadedLocals;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression};
use beamtalk_core::ast_walker::{WalkNode, walk_expression_and_patterns};
use std::collections::BTreeSet;

/// Classification of how a block body expression should be handled.
/// Produced by [`CoreErlangGenerator::classify_block_expr`] and consumed
/// by [`CoreErlangGenerator::generate_block_expr`]. `pub(super)`: both are
/// also called from `while_loops.rs` (ADR 0118 phase 3) — see
/// their own doc comments.
pub(super) enum BlockExprKind {
    /// `{a, b} := expr` or `#[a, b] := expr` — destructure assignment.
    /// Carries `is_last` so the handler can answer the right-hand side (the
    /// destructure's value, BT-3889) when it is the final expression in the block.
    Destructure { is_last: bool },
    /// Last expression (general case) — its value is the block's result.
    LastExpr,
    /// `self.field := value` — direct field assignment (non-last).
    FieldAssignment,
    /// `var := expr` — local variable assignment (non-last).
    LocalAssignment,
    /// A construct that threads outer locals (non-last) but is not a
    /// local-threading producer in this frame: no lowering rebinds what it
    /// threads, so it is a compile error rather than a dropped write. The Phase
    /// 0 check rejects every such shape before codegen (an agreement test pins
    /// the two rules); BT-3912 deleted the single-local unpack that used to
    /// handle it.
    ThreadedConstructNotAProducer,
    /// Expression evaluated for side effects only — result discarded.
    SideEffect,
}

impl CoreErlangGenerator {
    /// Extracts a block literal from an expression, unwrapping parentheses.
    ///
    /// Returns `Some(&Block)` for `Expression::Block` and for
    /// `Expression::Parenthesized` wrappers around a block (recursively).
    /// Returns `None` for all other expression kinds (identifiers, message sends, etc.).
    ///
    /// Used by Erlang interop sites to detect block arguments regardless of whether
    /// the caller wrote `[:x | x + 1]` or `([:x | x + 1])`.
    pub(super) fn extract_block_literal(expr: &Expression) -> Option<&Block> {
        match expr {
            Expression::Block(block) => Some(block),
            Expression::Parenthesized { expression, .. } => Self::extract_block_literal(expression),
            _ => None,
        }
    }

    /// The variable a call-site argument check names its receiver by (ADR 0160
    /// decision 4): `None` for a literal block, which is exactly a `Block`,
    /// otherwise the variable the receiver is bound to, so the error reads
    /// `class_of(receiver)`.
    pub(super) fn receiver_name_for_check<'a>(
        receiver: &Expression,
        bound: &'a str,
    ) -> Option<&'a str> {
        Self::extract_block_literal(receiver)
            .is_none()
            .then_some(bound)
    }

    /// The captured locals `block` writes (empty for a block that only reads
    /// its captures). Centralised here so `generate_block`,
    /// `generate_erlang_interop_block` and the inline-block sites use identical
    /// logic and cannot drift independently.
    pub(super) fn captured_mutations_for_block(block: &Block) -> Vec<String> {
        use crate::core_erlang::block_analysis::analyze_block;
        Self::captured_mutations_from_analysis(&analyze_block(block))
    }

    /// Same check as [`Self::captured_mutations_for_block`], but from an already-computed
    /// analysis — lets callers that need more than one fact off a single `analyze_block`
    /// pass (e.g. [`Self::generate_block`], which also checks `field_writes`) avoid
    /// re-walking the block's AST.
    pub(super) fn captured_mutations_from_analysis(
        analysis: &crate::core_erlang::block_analysis::BlockMutationAnalysis,
    ) -> Vec<String> {
        beamtalk_core::semantic_analysis::block_facts::captured_local_mutations_from_analysis(
            analysis,
        )
    }

    /// Returns captured mutation variable names if `expr` is a
    /// `[block] value`/`value:`/etc. with a literal block that mutates outer locals,
    /// sent a selector of the block's own arity (BT-3881: a block of another
    /// arity is applied, never inlined, `block_literal_of_other_arity`).
    pub(super) fn inline_block_captured_mutations(expr: &Expression) -> Option<Vec<String>> {
        if let Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } = expr
        {
            let is_value_selector = selector
                .well_known()
                .is_some_and(beamtalk_core::ast::well_known::WellKnownSelector::is_block_value);
            if is_value_selector
                && beamtalk_core::semantic_analysis::block_facts::block_literal_of_other_arity(
                    receiver,
                    selector,
                    arguments.len(),
                )
                .is_none()
                && let Expression::Block(block) = receiver.as_ref()
            {
                let mutations = Self::captured_mutations_for_block(block);
                if !mutations.is_empty() {
                    return Some(mutations);
                }
            }
        }
        None
    }

    /// Generates code for a block (closure).
    ///
    /// - **Plain fun:** a block with no captured local mutations emits
    ///   `fun(Params...) -> Result`.
    /// - **Unrun closure:** a block that writes a captured local is never run
    ///   as a closure (ADR 0133), only answered; it emits a `fun` of its arity
    ///   that raises `stateful_block_dispatch` (`generate_unrun_writing_block`).
    ///
    /// Captured mutations = variables written inside the block that were also
    /// read from the outer scope (i.e. `local_writes ∩ captured_reads`).
    /// Field writes (`self.x := ...`) in an actor closure go through the
    /// actor-state cell (ADR 0137); self-sends in one are ordinary messages.
    pub(super) fn generate_block(&mut self, block: &Block) -> Result<Document<'static>> {
        let (capture, fun) = self.generate_block_parts(block)?;
        Ok(docvec![capture, fun])
    }

    /// [`Self::generate_block`] with the closure's capture binding apart from
    /// the `fun` ([`Self::with_actor_closure_parts`], and at the prompt
    /// [`Self::repl_block_capture`]).
    pub(in crate::core_erlang) fn generate_block_parts(
        &mut self,
        block: &Block,
    ) -> Result<(Document<'static>, Document<'static>)> {
        let bindings = self.repl_block_capture(block);
        let (capture, fun) =
            self.with_actor_closure_parts(|this| this.generate_block_fun(block))?;
        Ok((docvec![bindings, capture], fun))
    }

    /// At the prompt, binds the bindings map `block` reads to the part of it the
    /// block names, `let State = call 'maps':'with'(['x'], State) in `, so the
    /// `fun` that follows closes over that part (BT-7153). Empty elsewhere.
    /// A block that names nothing gets an empty map: a loop or fold in it reads
    /// `State` even when it only touches the block's own variables.
    ///
    /// A `fun` that closes over the whole map also keeps every block stored
    /// before it. Storing it copies the map between processes, which loses the
    /// sharing, so the session doubled in size with each stored block.
    ///
    /// The names are those the block mentions anywhere: a read of one that is
    /// not in the map falls through to `resolve_name`, as with the whole map.
    /// A block holding a `^` of the input runs in place, and the `^` hands on
    /// the bindings, so that block keeps them all.
    fn repl_block_capture(&self, block: &Block) -> Document<'static> {
        if !self.is_repl_mode() || fault!(ReplBlockKeepsAllBindings) {
            return Document::Nil;
        }
        let mut names = BTreeSet::new();
        let mut ends_input = false;
        for statement in &block.body {
            walk_expression_and_patterns(&statement.expression, &mut |node| {
                let WalkNode::Expr(expr) = node else {
                    return;
                };
                match expr {
                    Expression::Identifier(id) => {
                        names.insert(id.name.clone());
                    }
                    Expression::ClassReference { name, .. } => {
                        names.insert(name.name.clone());
                    }
                    Expression::FieldAccess { field, .. } => {
                        names.insert(field.name.clone());
                    }
                    Expression::Return { span, .. } => {
                        ends_input |= self.repl_return_statement(*span).is_some();
                    }
                    _ => {}
                }
            });
        }
        // A parameter is bound in the whole body, so its name is never read from the map.
        for parameter in &block.parameters {
            names.remove(&parameter.name);
        }
        names.retain(|name| Self::pseudo_variable_doc(name).is_none());
        if ends_input {
            return Document::Nil;
        }
        let names: Vec<String> = names.iter().map(ToString::to_string).collect();
        let state = self.actor_state_read_var();
        let part = form::call(
            "maps",
            "with",
            [Self::meta_atom_list(&names), leaf::var(state.clone())],
        );
        form::let_prefix(leaf::var(state), part)
    }

    /// BT-6094: lowers `expr`, the condition or body of a loop the method runs
    /// in place (`whileTrue:`, `repeat`, ...). Such a block never leaves the
    /// method, so in a cell-mode method body it is not an actor closure: its
    /// field accesses use the inline cell form of straight-line method code
    /// (ADR 0156), with no creation-time capture and no per-iteration
    /// `get/3` / `put/3` through the runtime API. Anywhere else (a closure in
    /// a method, a class method, a non-literal block) it lowers as
    /// [`Self::expression_doc`] does. The in-place path calls `generate_block_fun`
    /// directly, so it skips `lower_expression`'s `current_send_span` swap
    /// (BT-4366) and precompiled-subexpression lookup: a block literal is never
    /// precompiled and each statement sets its own span, so only the
    /// annotations at the block-fun level carry the loop send's line.
    ///
    /// `construct` and `block` name the loop and the slot (`"condition"` or
    /// `"body"`) for the verifier: a block that is lowered here in a cell-mode
    /// method body and still carries a closure capture is reported as
    /// [`VerifyError::InlinedLoopBlockOnApiPath`].
    pub(in crate::core_erlang) fn inlined_block_doc(
        &mut self,
        expr: &Expression,
        construct: &'static str,
        block_slot: &'static str,
    ) -> Result<Document<'static>> {
        let Expression::Block(block) = expr else {
            return self.expression_doc(expr);
        };
        if !self.in_method_cell_mode() {
            return self.expression_doc(expr);
        }
        let doc = if fault!(InlinedLoopBlockAsClosure) {
            self.generate_block(block)?
        } else {
            self.generate_block_fun(block)?
        };
        let errors: Vec<_> = crate::core_erlang::threaded_ir::verify_inlined_loop_block(
            &doc, construct, block_slot, block.span,
        )
        .into_iter()
        .collect();
        self.report_threaded_ir_verify_errors(
            &errors,
            "inlined loop block lowered on the actor-closure API path",
            block.span,
        );
        Ok(doc)
    }

    /// BT-6136: the condition or body of a plain loop as a bare expression
    /// (the block's body, no `fun () ->` wrapper), for the loop's own function
    /// to bind with `let`. `Some` only for a parameterless block literal in a
    /// cell-mode method body that writes no captured local; everything else
    /// keeps the [`Self::inlined_block_doc`] fun. Core Erlang cannot `apply`
    /// a literal `fun`, so the caller binds the expression
    /// (`let _C = <expr> in case _C of ...`). A per-iteration fun that erlc
    /// keeps as a local function (a condition with two exits) cost a call per
    /// iteration. Scope, `state_version` and block depth are handled as for
    /// the fun, so a `^` inside still lowers as a non-local return.
    pub(in crate::core_erlang) fn inlined_block_expr_doc(
        &mut self,
        expr: &Expression,
    ) -> Result<Option<Document<'static>>> {
        use crate::core_erlang::block_analysis::analyze_block;
        let Expression::Block(block) = expr else {
            return Ok(None);
        };
        // The pre-BT-6094 fault lowers the block as a closure: take the fun path.
        if !self.in_method_cell_mode()
            || !block.parameters.is_empty()
            || fault!(InlinedLoopBlockAsClosure)
        {
            return Ok(None);
        }
        let analysis = analyze_block(block);
        self.check_closure_field_writes(block, &analysis)?;
        if !Self::captured_mutations_from_analysis(&analysis).is_empty() {
            return Ok(None);
        }
        let body = self.with_closed_fun_scope(|this| {
            this.block_depth += 1;
            let body = this.generate_block_body(block);
            this.block_depth -= 1;
            body
        });
        self.loop_mode.direct_params_do_open_chain = false;
        body.map(Some)
    }

    /// The `fun` of [`Self::generate_block`], a plain `fun` or the unrun closure of a writing block.
    fn generate_block_fun(&mut self, block: &Block) -> Result<Document<'static>> {
        use crate::core_erlang::block_analysis::analyze_block;
        let analysis = analyze_block(block);

        self.check_closure_field_writes(block, &analysis)?;

        let captured_mutations = Self::captured_mutations_from_analysis(&analysis);

        // A block that writes a captured local is lowered in place by the construct
        // that runs it (a loop, conditional, `value`, `on:do:` ...), never as a
        // closure value: semantic analysis rejects every position that would run
        // one (ADR 0133, `Escape::*`). What is left reaching here is a block
        // literal that is only *answered*: the arm of a `match:` or conditional,
        // the body of a loop, a handler's value (BT-5919).
        if !captured_mutations.is_empty() {
            return Ok(self.generate_unrun_writing_block(block));
        }

        // Pure block: plain fun (no captured mutations)
        //
        // `with_closed_fun_scope` saves and restores `state_version` (BT-3737
        // made this the one shared discipline for every closed `fun`). A pure
        // block's body can still
        // contain a conditional/field-mutation whose own state threading
        // bumps `state_version` (deliberately visible to later statements
        // *within this same block* — see `generate_block_body_slice`'s doc
        // comment), but the closure is a separate Core Erlang `fun`: any
        // `StateN` it binds is scoped to that `fun` and unreachable once it
        // returns. Without restoring here, the bumped counter leaked into
        // the enclosing method, which went on referencing a `StateN` that
        // was never bound in its own scope — an unbound-variable `core_lint`
        // failure at a call site with two sibling block arguments (e.g.
        // `ifOk:ifError:`), where the second block, or the code following
        // the whole call, read the leaked version.
        let body_result = self.with_closed_fun_scope(|this| {
            // Track block nesting so self-cast sends route through the mailbox
            this.block_depth += 1;

            let mut param_parts: Vec<Document<'static>> = Vec::new();
            let mut first_param = None;
            for (i, param) in block.parameters.iter().enumerate() {
                if i > 0 {
                    param_parts.push(Document::Str(", "));
                }
                let var_name = this.fresh_var(&param.name);
                first_param.get_or_insert_with(|| var_name.clone());
                param_parts.push(leaf::var(var_name));
            }
            let header = docvec!["fun (", Document::Vec(param_parts), ") -> "];

            // A `ClassBuilder` instance-method block: `super` in its body
            // (nested blocks included) starts above the built class.
            let outer_super = this.builder_instance_super.clone();
            if let (Some(class), Some(receiver)) =
                (this.builder_instance_blocks.get(&block.span), first_param)
            {
                this.builder_instance_super = Some(BuilderInstanceSuper {
                    class: class.clone(),
                    receiver,
                });
            }
            // Generate block body as Document; restore block_depth even on error.
            let body = this.generate_block_body(block);
            this.builder_instance_super = outer_super;
            this.block_depth -= 1;
            body.map(|body| (header, body))
        });
        // The block is a closed `fun () -> ... end` expression. Any
        // open let-chain produced inside the body is closed by the body
        // handlers and scoped inside the fun, so the block as a whole MUST
        // NOT propagate an open scope to its outer context. Clear the
        // side-channel in case the body's last statement left it set.
        self.loop_mode.direct_params_do_open_chain = false;
        let (header, body) = body_result?;
        Ok(docvec![header, body])
    }

    /// A block literal that writes a captured local and is only answered as a
    /// value, never run (BT-5919): `1 match: [1 -> [count := count + 1]; _ -> 0]`
    /// answers the block without running it, so its write never happens, and the
    /// validator accepts the shape wherever the answered value is dropped
    /// (a statement, a loop body, a handler's value).
    ///
    /// Lowered in place, with no threading of the local: a closed `fun` of the
    /// block's own arity that raises `stateful_block_dispatch` when applied. A
    /// write has nowhere to go from a closure (ADR 0133), so applying one
    /// raises the structured error that a stateful block reached by a
    /// structural fallback raises, instead of dropping the write.
    fn generate_unrun_writing_block(&mut self, block: &Block) -> Document<'static> {
        crate::core_erlang::reach::hit("unrun_writing_block");
        let selector = match block.parameters.len() {
            0 => "value".to_string(),
            n => "value:".repeat(n),
        };
        let (header, body) = self.with_closed_fun_scope(|this| {
            let mut param_parts: Vec<Document<'static>> = Vec::new();
            for (i, param) in block.parameters.iter().enumerate() {
                if i > 0 {
                    param_parts.push(Document::Str(", "));
                }
                let var_name = this.fresh_var(&param.name);
                param_parts.push(leaf::var(var_name));
            }
            let header = docvec!["fun (", Document::Vec(param_parts), ") -> "];
            let body = this.generate_stateful_block_dispatch_error(
                &selector,
                "Block",
                super::intrinsics::STATEFUL_BLOCK_DISPATCH_HINT,
            );
            (header, body)
        });
        docvec![header, body]
    }

    /// The rejection [`Self::generate_block`] applies to a block that writes a
    /// field it cannot write as a closure value, as an `Err` and with no side
    /// effects, so a caller that may compile the block as a closure can ask
    /// first (BT-4244: a boolean conditional's non-Boolean fallback,
    /// [`Self::boolean_fallback_send`]).
    pub(in crate::core_erlang) fn check_closure_field_writes(
        &self,
        block: &Block,
        analysis: &super::block_analysis::BlockMutationAnalysis,
    ) -> Result<()> {
        // `self.field :=` inside a block that reaches this generic
        // fallback can't correctly thread state — see `validate_stored_closure`
        // for why. Checked (by `generate_block_fun`) *before* the
        // captured-local-mutation lowering: a block with both a field write and
        // a captured-local mutation (e.g. `[:x | outerCount := outerCount + x.
        // self.total := self.total + outerCount]`) must report the field write,
        // which has no lowering as a closure.
        // Location is a lazy thunk: format!/span_to_line only run on the
        // (rare) error path, not on every block that reaches this line.
        //
        // Guarded on field_writes specifically (not a bare call to
        // validate_stored_closure) so a block with *only* captured-local
        // mutations, which lowers as the unrun closure, doesn't spuriously trip
        // validate_stored_closure's separate local-mutation branch.
        //
        // Not in a class method, where `self.x :=` is a compile error (a class
        // has no slots, ADR 0153), so there is no field write to thread.
        // ADR 0137: not in an actor instance method either, where the block
        // writes the actor's state through the cell.
        if !analysis.field_writes.is_empty() && !self.in_class_method() {
            if self.cell_closures_apply() {
                // The field write is legal; a captured local the block also
                // mutates is not (ADR 0133: nothing hands it back).
                let mut locals_only = analysis.clone();
                locals_only.field_writes.clear();
                Self::validate_stored_closure(&locals_only, block.span, || {
                    self.location_label(block.span)
                })?;
            } else {
                Self::validate_stored_closure(analysis, block.span, || {
                    self.location_label(block.span)
                })?;
            }
        }
        Ok(())
    }

    /// Generates a block literal handed to an Erlang call site (an FFI
    /// argument, or the callable of `lists:foreach/map/filter`).
    ///
    /// Erlang calls the block as a plain fun and cannot thread a captured
    /// local back, so only a block that writes none may cross. A block
    /// literal that writes a captured local is rejected at compile time by
    /// semantic analysis (ADR 0133 `Escape::Ffi`, BT-3917) and the list ops
    /// route a mutating block down their `_with_mutations` path first, so a
    /// block that reaches here with captured mutations is a compiler bug:
    /// it raises an internal error instead of emitting a wrapper that would
    /// silently drop the writes (BT-3986 removed that wrapper).
    pub(super) fn generate_erlang_interop_block(
        &mut self,
        block: &Block,
    ) -> Result<Document<'static>> {
        let captured_mutations = Self::captured_mutations_for_block(block);
        if !captured_mutations.is_empty() {
            return Err(CodeGenError::Internal(format!(
                "a block literal that writes the captured local(s) {} reached an Erlang call \
                 site; semantic analysis rejects it (ADR 0133 `Escape::Ffi`, BT-3917)",
                captured_mutations.join(", ")
            )));
        }
        self.generate_block(block)
    }

    /// Generates the body of a block with proper state threading.
    ///
    /// Handles field assignments specially to keep State{n} variables in scope
    /// for subsequent expressions. See inline comments for threading details.
    pub(super) fn generate_block_body(&mut self, block: &Block) -> Result<Document<'static>> {
        if block.body.is_empty() {
            return Ok(Document::Str("'nil'"));
        }

        // Filter out @expect directives — they are compile-time only and generate no code.
        let body = super::util::collect_body_exprs(&block.body);

        // BT-3912: a plain closure's body (a pure block, a fold lambda, a
        // loop-condition closure that threads nothing) is a frame of its own, so
        // a loop, fold, conditional or exception construct in it is a producer
        // that rebinds the closure's locals with plain `let`s.
        let doc = self.with_closure_body_frame(&body, |this| this.generate_block_body_slice(&body));
        CodeGenError::refusing(doc, self.reject_field_write_in_closed_body(&body))
    }

    /// BT-6639: [`Self::generate_block_body`] for an arm whose value nobody
    /// reads (an arm of a discarded `ifTrue:`/`ifFalse:` statement). Every
    /// statement, the last included, is lowered as a statement and the arm
    /// answers `'nil'`, so a literal tail (`self.k := 0` yields `0`) never
    /// sits in an ignored position.
    pub(super) fn generate_block_body_discarded(
        &mut self,
        block: &Block,
    ) -> Result<Document<'static>> {
        let body = super::util::collect_body_exprs(&block.body);
        if body.is_empty() {
            return Ok(Document::Str("'nil'"));
        }
        let doc = self.with_closure_body_frame(&body, |this| {
            let docs = this.generate_block_body_statements(&body, false)?;
            Ok(docvec![docs, "'nil'"])
        });
        CodeGenError::refusing(doc, self.reject_field_write_in_closed_body(&body))
    }

    /// Refuses a body that writes a field of a value-type object and is lowered
    /// closed, as one expression that answers the last value (BT-7162): the new
    /// `Self` is bound inside it and nothing after the block can read it. A body
    /// whose write reaches the method has another lowering
    /// (`vt_inline_block_value_producer`, the loop, fold and conditional frames).
    pub(super) fn reject_field_write_in_closed_body(&self, body: &[&Expression]) -> Result<()> {
        if fault!(FieldWriteDroppedWithState) {
            return Ok(());
        }
        body.iter()
            .try_for_each(|stmt| self.reject_unthreadable_value_self_field_write(stmt, false))
    }

    /// Generates a slice of block body expressions with proper state threading.
    ///
    /// Handles field assignments specially to keep State{n} variables in scope
    /// for subsequent expressions. Called recursively for tuple destructuring.
    ///
    /// # State threading
    ///
    /// For a block like: `[self.value := self.value + 1. ^self.value]`
    /// We need:
    ///   `let _Val1 = ... in let State1 = ... in <return expression>`
    /// NOT:
    ///   `let _seq1 = (let _Val1 = ... in let State1 = ... in _Val1) in <return expression>`
    ///
    /// The difference is crucial: in the first form, `State1` is visible in `<return expression>`.
    ///
    /// For local variable assignments like: `[count := 0. count + 1]`
    /// We need:
    ///   `let Count = 0 in Count + 1`
    pub(super) fn generate_block_body_slice(
        &mut self,
        body: &[&Expression],
    ) -> Result<Document<'static>> {
        if body.is_empty() {
            return Ok(Document::Str("'nil'"));
        }
        self.generate_block_body_statements(body, true)
    }

    /// The statement loop of [`Self::generate_block_body_slice`]. With
    /// `last_is_value` false every statement is lowered as a discarded one.
    fn generate_block_body_statements(
        &mut self,
        body: &[&Expression],
        last_is_value: bool,
    ) -> Result<Document<'static>> {
        let mut docs: Vec<Document<'static>> = Vec::with_capacity(body.len());

        for (i, expr) in body.iter().enumerate() {
            let is_last = last_is_value && i == body.len() - 1;
            // BT-5031: INVARIANT - classification and emission see the same node.
            // `classify_block_expr` and `generate_block_expr` key on the raw node
            // (`is_local_var_assignment`, `is_field_assignment`), so a parenthesised
            // `(x := x + 1)` was a `SideEffect` whose value (and rebind) was discarded
            // as `let _Unit = ...`. A NON-last statement's value is discarded, so
            // `(s)` is exactly `s`: unwrap it once here. The last statement is the
            // block's value and `threaded_expression` unwraps it itself.
            let expr = if is_last { *expr } else { expr.unwrap_parens() };
            let kind = Self::classify_block_expr(self, expr, is_last);
            // BT-7135: at the prompt each construct of a kept block must hand
            // the block's own locals back (`closure_prelude_doc` checks it).
            let outer_sites = if self.repl_closure_frame.is_some() {
                let sites = self.repl_closure_producer_sites(expr);
                Some(std::mem::replace(&mut self.repl_closure_sites, sites))
            } else {
                None
            };
            let doc = self.generate_block_expr(expr, &kind)?;
            if let Some(outer) = outer_sites {
                let unchecked = std::mem::replace(&mut self.repl_closure_sites, outer);
                self.check_repl_frame_producer_sites(&[], &unchecked, expr.span());
            }
            docs.push(doc);
        }

        Ok(Document::Vec(docs))
    }

    /// Classify a block body expression for dispatch.
    ///
    /// The order of checks matters: more specific patterns (e.g. destructuring,
    /// field assignment) must come before general ones (e.g. pure expression).
    ///
    /// `pub(super)` (ADR 0118 phase 3): `while_loops.rs`'s stateful
    /// while-condition compile reuses this dispatch for a condition block's
    /// own NON-TAIL statements (its local writes thread exactly as this
    /// already gives every other block body) rather than re-deriving the
    /// same classification — see `generate_stateful_while_condition`.
    // Deliberately a separate classifier from `classify_body_expr` and `classify_vt_body_expr`: each classifies
    // for a different frame (actor method body, value-type `Self` body, plain
    // closure body), with different kind enums and predicates (loop-threading
    // `is_*_with_vt_local_threading` vs `control_flow_has_mutations`;
    // `is_last`-driven). Only the leading shapes (`^`, field assignment, local
    // assignment, destructure) coincide.
    pub(super) fn classify_block_expr(&self, expr: &Expression, is_last: bool) -> BlockExprKind {
        if matches!(expr, Expression::DestructureAssignment { .. }) {
            return BlockExprKind::Destructure { is_last };
        }

        if is_last {
            return BlockExprKind::LastExpr;
        }

        if self.is_field_assignment(expr) {
            return BlockExprKind::FieldAssignment;
        }

        if Self::is_local_var_assignment(expr) {
            return BlockExprKind::LocalAssignment;
        }

        // BT-3912: a construct that is a local-threading producer in this frame
        // (a plain closure body is one) is lowered by `threaded_expression`,
        // which splices its construct tuple and rebinds every local it
        // threads; the single-local unpack below is for what is not.
        if self.local_producer_locals(expr).is_some() {
            return BlockExprKind::SideEffect;
        }

        if self
            .threaded_locals_of(expr)
            .and_then(ThreadedLocals::into_lowered)
            .is_some()
        {
            return BlockExprKind::ThreadedConstructNotAProducer;
        }

        BlockExprKind::SideEffect
    }

    /// Generate code for a single block body expression, dispatching by kind.
    ///
    /// `pub(super)` (ADR 0118 phase 3): see
    /// [`Self::classify_block_expr`]'s doc comment.
    pub(super) fn generate_block_expr(
        &mut self,
        expr: &Expression,
        kind: &BlockExprKind,
    ) -> Result<Document<'static>> {
        match *kind {
            BlockExprKind::Destructure { is_last } => {
                self.generate_block_destructure(expr, is_last)
            }
            BlockExprKind::LastExpr => {
                // Last expression: its value is the block's result. ADR 0118
                // phase 5b: `threaded_expression` closes any prelude (e.g. one
                // nested in a message's receiver/args) into a self-contained
                // `Document` so the block body is a complete closed
                // expression.
                let frame = self.current_frame();
                let tv = self.threaded_expression(expr, frame)?;
                let prelude_doc = self.closure_prelude_doc(&tv.prelude, expr.span());
                let value_doc = self.threaded_value_doc(&tv.value);
                Ok(docvec![prelude_doc, value_doc])
            }
            BlockExprKind::FieldAssignment => {
                // Field assignment not at end: generate WITHOUT closing the value.
                // This leaves the let bindings open for subsequent expressions.
                let (doc, _val_var) = self.generate_field_assignment_open(expr)?;
                Ok(doc)
            }
            BlockExprKind::LocalAssignment => self.generate_block_local_assignment(expr),
            BlockExprKind::ThreadedConstructNotAProducer => {
                // Its own lowering may refuse it with a message that names the
                // construct (a `sort:` comparator that assigns a variable).
                let _ = self.lower_expression(expr)?;
                Err(CodeGenError::Internal(
                    "ADR 0133: a construct in a block body threads outer locals but is not a \
                     local-threading producer in its frame (the Phase 0 check rejects this)"
                        .to_string(),
                ))
            }
            BlockExprKind::SideEffect => {
                // Not an assignment or loop — generate and discard the
                // result. ADR 0118 phase 5b: `threaded_expression`
                // threads a producer (or one nested in a message's
                // receiver/args) as a real prelude, closed here
                // into a self-contained `Document` since a Tier 1 block body
                // is a flat statement sequence with no `ThreadedIr` frame of
                // its own to splice into.
                let frame = self.current_frame();
                let marked = self.discarded_spans.len();
                self.mark_discarded_value_spans(expr);
                let tv = self.threaded_expression(expr, frame);
                self.discarded_spans.truncate(marked);
                let tv = tv?;
                let prelude_doc = self.closure_prelude_doc(&tv.prelude, expr.span());
                // BT-6639: a pure value (a construct's `element(1, Carrier)`)
                // that is discarded is not emitted: erlc warns "the result of
                // calling element/2 is ignored" for the dead `let _Unit`.
                if tv.value.is_pure() {
                    return Ok(prelude_doc);
                }
                let value_doc = self.threaded_value_doc(&tv.value);
                Ok(docvec![prelude_doc, "let _Unit = ", value_doc, " in "])
            }
        }
    }

    /// BT-6639: registers the spans a discarded statement's value would be read through: the
    /// literal blocks of a boolean conditional (`generate_pure_boolean_case`)
    /// or a field write's value (`generate_field_assignment`).
    fn mark_discarded_value_spans(&mut self, expr: &Expression) {
        if let Expression::Assignment { value, .. } = expr
            && super::expr_shape::field_assignment_name(expr).is_some()
        {
            self.discarded_spans.push(value.span());
        }
        // Every literal block argument of a non-cast send is marked; only
        // `generate_pure_boolean_case` looks the spans up, so a block that no
        // boolean conditional lowers is never affected and there is no second
        // selector list to keep in step with it.
        if let Expression::MessageSend {
            arguments,
            is_cast: false,
            ..
        } = expr
        {
            for arg in arguments {
                if let Expression::Block(block) = arg {
                    self.discarded_spans.push(block.span);
                }
            }
        }
    }

    /// Handle destructure assignment expressions in block bodies, through
    /// the shared destructuring extraction. When `is_last` is true the block
    /// answers the right-hand side: a destructuring assignment evaluates to it
    /// (BT-3889).
    fn generate_block_destructure(
        &mut self,
        expr: &Expression,
        is_last: bool,
    ) -> Result<Document<'static>> {
        let Expression::DestructureAssignment { pattern, value, .. } = expr else {
            unreachable!("caller guarantees DestructureAssignment");
        };
        let frame = self.current_frame();
        let mut prelude = Vec::new();
        let (extraction, rhs_var) =
            self.lower_plain_destructure(pattern, value, frame, &mut prelude)?;
        let mut docs = vec![self.closure_prelude_doc(&prelude, expr.span())];
        docs.extend(extraction);
        if is_last {
            docs.push(leaf::var(rhs_var));
        }
        Ok(Document::Vec(docs))
    }

    /// Handle local variable assignment in a block body (non-last position).
    fn generate_block_local_assignment(&mut self, expr: &Expression) -> Result<Document<'static>> {
        let Expression::Assignment { target, value, .. } = expr else {
            return Ok(Document::Nil);
        };
        let Expression::Identifier(id) = target.as_ref() else {
            return Ok(Document::Nil);
        };

        // A stored block that writes a captured local is rejected by semantic
        // analysis (ADR 0133 `Escape::Stored`); nothing to validate here.

        let var_name = &id.name;
        // Determine the Core Erlang variable name:
        // - If the variable is already bound (e.g. block parameter), reuse that Core var.
        // - Otherwise, create a new Core Erlang variable name.
        let core_var = self.resolve_local_core_var(var_name);
        // Capture the value expression (preserves side effects)
        // Important: capture BEFORE updating the mapping,
        // so that any uses of the variable in the RHS see the previous binding.
        if fault!(KeptBlockAssignedValueClosed)
            && self.threads_no_actor_state()
            && !self.in_method_cell_mode()
            && self.local_producer_locals(value).is_none()
        {
            let val_doc = self.operand_doc(value)?;
            self.bind_var(var_name, &core_var);
            return Ok(docvec!["let ", leaf::var(core_var), " = ", val_doc, " in "]);
        }
        // Every kind of method lowers `value` through `threaded_expression`: a
        // write inside it (BT-7135: `m := n := 5`) or a producer (BT-5980) is a
        // prelude of this statement, in scope for the ones after it.
        let frame = self.current_frame();
        let tv = self.threaded_expression(value, frame)?;
        let prelude_doc = self.closure_prelude_doc(&tv.prelude, expr.span());
        let value_doc = self.threaded_value_doc(&tv.value);
        // Now update the mapping so subsequent expressions see this binding.
        self.bind_var(var_name, &core_var);
        Ok(docvec![
            prelude_doc,
            "let ",
            leaf::var(core_var),
            " = ",
            value_doc,
            " in "
        ])
    }
}

mod tier2_value_calls;

#[cfg(test)]
mod tests;
