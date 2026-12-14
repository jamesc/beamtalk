// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor method body code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Generates method dispatch case clauses, method body with state threading
//! and reply tuples for actor (`gen_server`) methods.

use super::super::method_frame::{MethodBoundary, MethodFrame};
use super::super::{CodeGenError, CoreErlangGenerator, Result, threaded_ir};
use crate::core_erlang::carrier::Lowered;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form::{self, Layout};
use beamtalk_cerl_doc::{Document, INDENT, join, leaf, nest};
use beamtalk_core::ast::{
    Block, ClassDefinition, Expression, ExpressionStatement, MethodDefinition,
};
use beamtalk_core::source_analysis::Span;
use ecow::EcoString;

/// Extracts the package name from a BEAM module name following the
/// `bt@{package}@{class}` convention (ADR 0016/0070).
///
/// Returns `None` for module names that don't follow this convention
/// (e.g., stdlib modules like `beamtalk_integer` or REPL workspace modules).
///
/// # Examples
/// - `"bt@my_counter@counter"` → `Some("my_counter")`
/// - `"bt@stdlib@integer"` → `Some("stdlib")`
/// - `"beamtalk_integer"` → `None`
/// - `"bt@@x"` → `None` (empty package segment, as Erlang `package_of`)
pub(crate) fn extract_package_from_module_name(module_name: &str) -> Option<String> {
    let parts: Vec<&str> = module_name.splitn(3, '@').collect();
    if parts.len() >= 3 && parts[0] == "bt" && !parts[1].is_empty() {
        Some(parts[1].to_string())
    } else {
        None
    }
}

/// Classification of how a conditional / `match:` / handler arm statement is
/// lowered. Produced by [`CoreErlangGenerator::classify_body_expr`] and consumed
/// only by [`CoreErlangGenerator::generate_conditional_arm_statements`]: an
/// actor method body lowers in cell mode (ADR 0156) and does not classify.
pub(in crate::core_erlang) enum BodyExprKind {
    /// `^ value` — early return.
    EarlyReturn,
    /// `self.field := value` — direct field assignment.
    FieldAssignment,
    /// `self.field := expr` where the RHS is control flow with mutations.
    FieldAssignmentControlFlow,
    /// `var := expr` where the RHS is a Tier 2 `value:` call.
    LocalAssignTier2,
    /// `var := expr` where the RHS is control flow with field mutations.
    LocalAssignControlFlow,
    /// `var := self method` — local assignment where RHS is a dispatching self-send.
    LocalAssignSelfSend,
    /// `var := expr` — simple local assignment.
    LocalAssignPure,
    /// `{a, b} := expr` — destructure assignment.
    DestructureAssignment,
    /// Control flow with field mutations.
    ControlFlowWithMutations,
    /// Regular expression with no special state-threading needs.
    Pure,
}

impl CoreErlangGenerator {
    /// Generates dispatch case clauses for all methods in a class definition.
    pub(in crate::core_erlang) fn generate_class_method_dispatches(
        &mut self,
        class: &ClassDefinition,
        indent_level: isize,
    ) -> Result<Document<'static>> {
        let mut docs = Vec::new();
        for method in &class.methods {
            docs.push(self.generate_method_dispatch_in(Some(class), method, indent_level)?);
        }
        Ok(Document::Vec(docs))
    }

    /// Generates a single method dispatch case clause, of `class` when there
    /// is one. An allowlisted stdlib class (ADR 0160) gets its argument prologue inside
    /// the arity clause, ahead of the body and so before any state access.
    pub(in crate::core_erlang) fn generate_method_dispatch_in(
        &mut self,
        class: Option<&ClassDefinition>,
        method: &MethodDefinition,
        indent_level: isize,
    ) -> Result<Document<'static>> {
        let selector_name = method.selector.name();
        let (mut frame, param_vars) = MethodFrame::enter(self, method, MethodBoundary::Actor);

        // Detect whether any block argument in this method body contains ^.
        // If so, set up a non-local return token so ^ inside blocks can throw to escape
        // the closure and return from the enclosing actor method.
        let needs_nlr = frame
            .semantic_facts
            .has_block_nlr_or_walk(&method.span, &method.body);

        // `frame`'s `Drop` pops the scope and restores the selector on both
        // the success and the `?` error path here, reproducing the cleanup
        // the old hand-rolled `match { Err(e) => { pop_scope(); ...; } }`
        // ran explicitly.
        let method_body_doc = frame.generate_actor_method_body_with_nlr(method, needs_nlr)?;
        let method_body_doc =
            match class.and_then(|c| frame.argument_guards_for(c, method, &param_vars, false)) {
                Some(guards) => guards.wrap(method_body_doc),
                None => method_body_doc,
            };

        // Build method clause as Document tree
        let has_params = !param_vars.is_empty();
        let body_doc: Document = if has_params {
            let arity_case = form::case_of(
                leaf::var("Args"),
                [
                    form::clause(
                        [docvec![
                            "[",
                            join(
                                param_vars.iter().map(|p| leaf::var(p.clone())),
                                &Document::Str(", ")
                            ),
                            "]"
                        ]],
                        None,
                        method_body_doc,
                        Layout::Block,
                    ),
                    form::clause(
                        [leaf::var("_")],
                        None,
                        form::tuple([
                            leaf::atom("reply"),
                            form::tuple([leaf::atom("error"), leaf::atom("bad_arity")]),
                            leaf::var("State"),
                        ]),
                        Layout::Flat,
                    ),
                ],
                Layout::Block,
            );
            docvec![
                form::clause(
                    [leaf::atom(selector_name.to_string())],
                    None,
                    arity_case,
                    Layout::Block,
                ),
                "\n",
            ]
        } else {
            docvec![
                form::clause(
                    [leaf::atom(selector_name.to_string())],
                    None,
                    method_body_doc,
                    Layout::Block,
                ),
                "\n",
            ]
        };

        // Render at correct indent level
        let indent_spaces = indent_level * INDENT;
        #[allow(clippy::cast_sign_loss)] // indent_spaces is always non-negative
        let indent_width = indent_spaces as usize;
        let result_doc = docvec![
            leaf::whitespace(indent_width),
            nest(indent_spaces, body_doc)
        ];

        // `frame` drops here, popping the scope and restoring the selector.
        Ok(result_doc)
    }

    /// (ADR 0111 Addendum 4 task 2): lowering-only counterpart of the
    /// old `generate_method_definition_body_with_reply` (deleted once
    /// its last caller migrated off it), returning the raw `Vec<ThreadedStmt>`
    /// instead of rendering it. Used by [`Self::generate_method_dispatch_in`]
    /// and the other Actor-boundary NLR call sites (sealed
    /// methods), all of which need the IR itself so
    /// they can prepend a real `NlrCatch` stmt (token already minted, in
    /// production's real mint position) before the single `verify()` +
    /// `render()` pass — rather than rendering the body first and wrapping
    /// the resulting `Document` afterward.
    pub(in crate::core_erlang) fn lower_method_definition_body_with_reply(
        &mut self,
        method: &MethodDefinition,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        // ADR 0156: every actor method body lowers in cell mode, with no
        // `State` threaded.
        self.in_method_cell_scope(|g| g.lower_cell_actor_method_body(method))
    }

    /// ADR 0156 Phase 1 (BT-5948): the body of an actor instance method in cell
    /// mode. It threads no `State`: the cell is the one home of the actor's
    /// fields, so the body lowers exactly as a closure's does in cell mode (the
    /// shared block-body lowering, which every loop, conditional and
    /// exception shape already supports there), and the method answers
    /// `{reply, Value, take()}`, the cell as it stands at the exit.
    ///
    /// The method opens by storing its entry `State` (a caller that is not in
    /// cell mode may hold a newer state than the cell). A root `^` ends the
    /// body: its value is the method's value.
    fn lower_cell_actor_method_body(
        &mut self,
        method: &MethodDefinition,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        self.lower_cell_actor_body(&method.body, method.span)
    }

    /// The cell-mode actor body for a statement list: a method's body, or the
    /// body of a legacy top-level `name := [block]` clause (BT-6023), which
    /// lowers exactly as an instance method does.
    fn lower_cell_actor_body(
        &mut self,
        statements: &[ExpressionStatement],
        span: Span,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        use threaded_ir::ThreadedStmt;
        let mut stmts = vec![ThreadedStmt::Statement(
            form::let_prefix(
                leaf::var("_EntryStore"),
                threaded_ir::cell_put_call(leaf::var("State")),
            ),
            span,
        )];
        // The entry store is the only cell store of the straight-line part and
        // every exit answers the cell.

        let mut body = super::super::util::collect_body_exprs(statements);
        // A root `^` is the method's last statement, whatever follows it.
        if let Some(at) = body
            .iter()
            .position(|e| matches!(e, Expression::Return { .. }))
        {
            body.truncate(at + 1);
            if let Some(Expression::Return { value, .. }) = body.pop() {
                // BT-6023: `^ local := expr` answers the assigned value, and the
                // assignment must bind. Lowered as the last statement the
                // assignment would compile to its value only (a dropped write,
                // `UnthreadedLocalAssignment`). So it lowers as a statement of
                // its own and the reply reads the local back. BT-6037: a
                // parenthesised `^ (t := e)` is looked through the same way (the
                // body loop below peels the parentheses of the statement it
                // pushes, as for every non-last statement).
                let assigned_local = match value.unwrap_parens() {
                    Expression::Assignment { target, .. } => match target.as_ref() {
                        Expression::Identifier(_) => Some(target.as_ref()),
                        _ => None,
                    },
                    _ => None,
                };
                if let Some(local) = assigned_local {
                    // A non-last statement, so the body loop peels it as it does
                    // every statement before the last.
                    body.push(value.as_ref());
                    body.push(local);
                } else {
                    body.push(value.as_ref());
                }
            }
        }
        if body.is_empty() {
            stmts.push(ThreadedStmt::Statement(
                Self::cell_reply_doc(leaf::var("Self")),
                span,
            ));
            return Ok(stmts);
        }
        let last = body.len() - 1;
        let lowered = self.with_local_producer_sites(&body, |outer| {
            outer.with_closure_body_frame(&body, |this| {
                let mut stmts: Vec<ThreadedStmt> = Vec::new();
                for (i, expr) in body.iter().enumerate() {
                    let is_last = i == last;
                    let expr = if is_last { *expr } else { expr.unwrap_parens() };
                    // A local-threading producer at a root site (the method-root
                    // rule, shared with class and value-type methods) rebinds its
                    // locals into the statements after it, in the closure body
                    // frame the rest of the body lowers in.
                    let mut producer: Vec<ThreadedStmt> = Vec::new();
                    let frame = this.current_frame();
                    if let Some(result_var) =
                        this.lower_root_statement_with_producer_in(expr, &mut producer, frame)?
                    {
                        let mut doc = this.closure_prelude_doc(&producer, expr.span());
                        if is_last {
                            doc = docvec![doc, Self::cell_reply_doc(leaf::var(result_var))];
                        }
                        stmts.push(ThreadedStmt::Statement(doc, expr.span()));
                        continue;
                    }
                    // Anything else lowers as a statement of a plain closure
                    // body does: the cell is the home of every field.
                    let kind = this.classify_block_expr(expr, is_last);
                    // A loop or fold that writes an outer local but is not a
                    // producer at its site: the validator reports it and the
                    // write is dropped. (`flatMap:`, `takeWhile:`, `dropWhile:`,
                    // `partition:` and `sort:` are producers here as statements,
                    // `is_list_op_statement`, BT-5980.)
                    let doc = if matches!(
                        kind,
                        super::super::blocks::BlockExprKind::ThreadedConstructNotAProducer
                    ) {
                        let value = this.lower_expression(expr).map(Lowered::into_doc)?;
                        if is_last {
                            value
                        } else {
                            docvec![form::let_prefix(
                                leaf::var(this.fresh_temp_var("seq")),
                                value
                            )]
                        }
                    } else {
                        this.generate_block_expr(expr, &kind)?
                    };
                    let doc = if is_last {
                        Self::cell_reply_doc(doc)
                    } else {
                        doc
                    };
                    stmts.push(ThreadedStmt::Statement(doc, expr.span()));
                }
                Ok(stmts)
            })
        })?;
        stmts.extend(lowered);
        Ok(stmts)
    }

    /// `{'reply', Value, take()}`: a cell-mode method's answer, the value
    /// computed first and the cell taken after it.
    fn cell_reply_doc(value: Document<'static>) -> Document<'static> {
        docvec![
            form::let_prefix(leaf::var("_CellReply"), value),
            form::tuple([
                leaf::atom("reply"),
                leaf::var("_CellReply"),
                threaded_ir::cell_take_call(),
            ]),
        ]
    }

    /// (ADR 0111 Addendum 4 task 2): mints the NLR token (if
    /// `needs_nlr`), lowers the method body, prepends a real `NlrCatch` stmt
    /// carrying that token, and verifies + renders the whole sequence —
    /// the token is minted BEFORE lowering, matching production's real mint
    /// order (§Gap 3); `with_nlr_scope` clears it on every path.
    fn generate_actor_method_body_with_nlr(
        &mut self,
        method: &MethodDefinition,
        needs_nlr: bool,
    ) -> Result<Document<'static>> {
        let span = method
            .body
            .first()
            .map_or_else(|| method.span, |s| s.expression.span());
        // The mark is scoped to one method body by the lowering wrappers
        // (`with_exit_store` takes it when the body is done).
        let (lowered, nlr_token_var) = self.with_nlr_scope(needs_nlr, |g| {
            g.lower_method_definition_body_with_reply(method)
        });
        let stmts = lowered?;

        // Case-arm context (dispatch clause): always needs the letrec frame
        // when NLR is present — see `prepend_nlr_catch_and_render`'s doc.
        Ok(self.prepend_nlr_catch_and_render(stmts, nlr_token_var.as_deref(), span, true))
    }

    /// (ADR 0111 Addendum 4/6): shared tail step for every
    /// Actor-boundary NLR call site — prepends a real `ThreadedStmt::NlrCatch`
    /// (when `nlr_token_var` is `Some`; the token is already minted, in
    /// production's real mint position, by the caller) to an already-lowered
    /// method body, then verifies and renders the whole sequence in one pass.
    /// Replaces the old two-step "render body, then
    /// `wrap_actor_body_with_nlr_catch` the rendered `Document`" shape.
    ///
    /// `needs_letrec` mirrors `wrap_actor_body_with_nlr_catch`'s own
    /// parameter of the same name: `true` when the try/catch would otherwise
    /// nest inside a `case` arm (dispatch clauses — BEAM validator
    /// `ambiguous_catch_try_state`), `false` for standalone functions (sealed
    /// methods) that don't need the extra function frame. No
    /// letrec is emitted when `nlr_token_var` is `None` regardless of
    /// `needs_letrec` — there is no try/catch to isolate.
    pub(in crate::core_erlang) fn prepend_nlr_catch_and_render(
        &mut self,
        mut stmts: Vec<threaded_ir::ThreadedStmt>,
        nlr_token_var: Option<&str>,
        span: Span,
        needs_letrec: bool,
    ) -> Document<'static> {
        if let Some(token_var) = nlr_token_var {
            stmts.insert(
                0,
                threaded_ir::ThreadedStmt::NlrCatch {
                    boundary: super::super::NlrBoundary::ActorReply,
                    token: threaded_ir::TokenId::new(token_var.to_string()),
                    frame: threaded_ir::FrameId::ROOT,
                    span,
                },
            );
        }
        let rendered_body = self.verify_and_render_body_stmts(&stmts, span);

        // If NLR was detected, wrap the rendered try/catch in a
        // letrec function — letrec creates a genuine separate function frame,
        // avoiding BEAM validator ambiguous_catch_try_state errors that arise
        // when try/catch is nested inside case arms. `render`'s `NlrCatch` arm
        // already produced the try/catch itself; the letrec is a Document-level
        // wrapper around that, unchanged from `wrap_actor_body_with_nlr_catch`'s
        // own `needs_letrec` shape.
        if needs_letrec && nlr_token_var.is_some() {
            docvec![
                "letrec '__nlr_body'/0 = fun () ->\n",
                rendered_body,
                "in apply '__nlr_body'/0 ()",
            ]
        } else {
            rendered_body
        }
    }

    /// (ADR 0111 Addendum 4/6): lowering-only counterpart of the old
    /// `generate_method_body_with_reply` (deleted once its last
    /// caller migrated off it), returning the raw `Vec<ThreadedStmt>` instead
    /// of rendering it — the Block-based sibling of
    /// [`Self::lower_method_definition_body_with_reply`]. Used by
    /// `generate_legacy_method_clause` (top-level `name := [block]`
    /// workspace bindings), which needs the IR itself so it can prepend a
    /// real `NlrCatch` stmt before the single verify+render pass.
    pub(in crate::core_erlang) fn lower_method_body_with_reply(
        &mut self,
        block: &Block,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        // BT-6023: a legacy clause lowers in cell mode like an instance method
        // (the caller has set the method selector).
        let span = block.span;
        // The body lowers in cell mode, so its nested blocks must too
        // (`cell_closures_apply` is the same predicate): refuse, rather than
        // mix a cell body with threaded closures, when the clause is not in an
        // actor method scope or is already inside a cell-mode body.
        if !self.synced_calls_scope() || self.actor_closure.is_some() {
            return Err(CodeGenError::Internal(format!(
                "a top-level block body lowers in cell mode only inside an actor instance \
                 method scope (span {span:?})"
            )));
        }
        self.in_method_cell_scope(|g| g.lower_cell_actor_body(&block.body, span))
    }

    /// Classify an arm statement for state-threading dispatch.
    ///
    /// The order of checks matters: more specific patterns (e.g. field assignment)
    /// must come before general ones (e.g. pure expression).
    // Deliberately a separate classifier from `classify_vt_body_expr` and `classify_block_expr`: each classifies
    // for a different frame (arm statement, value-type `Self` body, plain
    // closure body), with different kind enums and predicates (loop-threading
    // `is_*_with_vt_local_threading` vs `control_flow_has_mutations`;
    // `is_last`-driven). Only the leading shapes (`^`, field assignment, local
    // assignment, destructure) coincide.
    pub(in crate::core_erlang) fn classify_body_expr(&self, expr: &Expression) -> BodyExprKind {
        // Early return — `^ value`
        if matches!(expr, Expression::Return { .. }) {
            return BodyExprKind::EarlyReturn;
        }

        // self.field := value — sub-classify by RHS for control flow with mutations
        if self.is_field_assignment(expr) {
            if let Expression::Assignment { value, .. } = expr
                && self.control_flow_has_mutations(value)
            {
                return BodyExprKind::FieldAssignmentControlFlow;
            }
            return BodyExprKind::FieldAssignment;
        }

        // var := expr — sub-classify by RHS
        if Self::is_local_var_assignment(expr) {
            if let Expression::Assignment { value, .. } = expr {
                if self.is_tier2_value_call(value) {
                    return BodyExprKind::LocalAssignTier2;
                }
                if self.control_flow_has_mutations(value) {
                    return BodyExprKind::LocalAssignControlFlow;
                }
                // Var := self method — self-send as assignment RHS
                if self.is_dispatching_actor_self_send(value) {
                    return BodyExprKind::LocalAssignSelfSend;
                }
            }
            return BodyExprKind::LocalAssignPure;
        }

        // {a, b} := expr
        if matches!(expr, Expression::DestructureAssignment { .. }) {
            return BodyExprKind::DestructureAssignment;
        }

        // Control flow with field mutations
        if self.control_flow_has_mutations(expr) {
            return BodyExprKind::ControlFlowWithMutations;
        }

        BodyExprKind::Pure
    }

    /// Verifies a lowered method-body IR once (via
    /// [`threaded_ir::verify_body_with_opaque_version_gaps`] — see its doc
    /// comment for what the opaque-statement backfill does and does not
    /// check) and renders it through [`threaded_ir::render`], the same
    /// renderer every other emission-input `ThreadedIr` producer uses.
    pub(in crate::core_erlang) fn verify_and_render_body_stmts(
        &mut self,
        stmts: &[threaded_ir::ThreadedStmt],
        span: Span,
    ) -> Document<'static> {
        let errors =
            threaded_ir::verify_body_with_opaque_version_gaps(stmts, self.threaded_scope());
        self.report_threaded_ir_verify_errors(
            &errors,
            "gen_server method-body ThreadedIr must be well-formed",
            span,
        );
        let mut ctx = threaded_ir::RenderCtx::new(self);
        threaded_ir::render(stmts, &mut ctx)
    }

    /// Extracts source text for a method using the AST unparser.
    ///
    /// The unparser produces complete, comment-inclusive source for all methods,
    /// whether parsed from a `.bt` file or constructed programmatically by a live
    /// tool (synthesized methods have no source text but still produce valid output).
    ///
    /// Previously this used raw byte-range slicing (`source[span.start..span.end]`),
    /// which silently dropped leading comments (they appear before `method.span.start()`)
    /// and fell back to the selector name for synthesized methods. The unparser fixes
    /// both deficiencies — see ADR 0044 Phase 4.
    ///
    /// `class_name`/`is_class_method` identify `method` within
    /// `self.method_return_types_written_back` (keyed by
    /// `(class_name, selector, is_class_method)` — the caller's own
    /// knowledge of which method list `method` came from, rather than
    /// `method.is_class_method`, which a standalone method
    /// (`Target class >> sel`) does not reliably carry). When present, the
    /// return-type writeback pass — not the user — wrote `method.return_type`,
    /// so this unparses a throwaway clone with `return_type` reset to `None`
    /// instead of `method` itself. Without this, the image-resident
    /// `__source__` text this feeds (used by the System Browser / cockpit /
    /// `SystemNavigation` scanners) carries an inferred `-> Type` annotation
    /// the `ChangeLog`'s canonical `source_ref` (unparsed pre-writeback) never
    /// had — the divergence that produces a spurious revert-then-resave
    /// `ChangeLog` entry. `method`'s own `return_type` is never mutated:
    /// codegen elsewhere (specs, `method_return_types` metadata) still needs
    /// the inferred type.
    pub(in crate::core_erlang) fn extract_method_source(
        &self,
        class_name: &str,
        is_class_method: bool,
        method: &MethodDefinition,
    ) -> String {
        let key: beamtalk_core::semantic_analysis::MethodReturnKey = (
            EcoString::from(class_name),
            method.selector.name(),
            is_class_method,
        );
        if method.return_type.is_some() && self.method_return_types_written_back.contains_key(&key)
        {
            let mut stripped = method.clone();
            beamtalk_core::semantic_analysis::clear_return_type_writeback_for_key(
                &mut stripped,
                &key,
                &self.method_return_types_written_back,
            );
            self.as_written_method_source(&stripped)
        } else {
            self.as_written_method_source(method)
        }
    }
}

#[cfg(test)]
mod tests;
