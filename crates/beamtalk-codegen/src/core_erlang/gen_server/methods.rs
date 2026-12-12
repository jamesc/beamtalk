// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor method body code generation.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Generates method dispatch case clauses, method body with state threading
//! and reply tuples for actor (`gen_server`) methods.

use super::super::method_frame::{MethodBoundary, MethodFrame};
use super::super::statement_kinds::{StmtCx, StmtTail};
use super::super::threaded_rebind::{RebindLayout, RebindNaming};
use super::super::{CodeGenError, CoreErlangGenerator, Result, threaded_ir};
use crate::core_erlang::carrier::Lowered;
use crate::core_erlang::threading_analysis::ThreadedLocals;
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

/// Classification of how a method body expression should be handled for
/// state threading.  Produced by [`CoreErlangGenerator::classify_body_expr`]
/// and consumed by the unified [`CoreErlangGenerator::lower_body_exprs_with_reply`]
/// and [`CoreErlangGenerator::generate_conditional_branch_inline`].
pub(in crate::core_erlang) enum BodyExprKind {
    /// `^ value` — early return from method.
    EarlyReturn,
    /// `self fieldAt: name put: val` — reflective field mutation.
    SelfFieldAtPut,
    /// `self clearField: name` — reflective field un-assign (ADR 0124 §1/B4).
    SelfClearField,
    /// `self.field := value` — direct field assignment.
    FieldAssignment,
    /// `self.field := expr` where the RHS is control flow with mutations.
    FieldAssignmentControlFlow,
    /// `self fieldAt: name put: expr` where the RHS is control flow with field mutations.
    SelfFieldAtPutControlFlow,
    /// `{a, b} := expr` where the RHS is control flow with field mutations.
    DestructureAssignmentControlFlow,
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
    /// `super method` — super message send.
    SuperSend,
    /// `self error: "..."` in an instance method — never returns (BT-4075:
    /// only for a receiver known to be an instance).
    ErrorSend,
    /// Tier 2 `value:` call — returns `{Result, NewState}`.
    Tier2ValueCall,
    /// Control flow with field mutations — returns `{Result, State}`.
    ControlFlowWithMutations,
    /// `self userMethod` — dispatching self-send via `safe_dispatch`.
    DispatchingSelfSend,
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
            docs.push(self.generate_method_dispatch(method, indent_level)?);
        }
        Ok(Document::Vec(docs))
    }

    /// Generates a single method dispatch case clause.
    pub(in crate::core_erlang) fn generate_method_dispatch(
        &mut self,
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
    /// instead of rendering it. Used by [`Self::generate_method_dispatch`]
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
        // ADR 0156 Phase 1 (BT-5948): under the compile-wide flag the body
        // lowers in cell mode, with no `State` threaded.
        if self.actor_cell_mode_applies() {
            return self.in_method_cell_scope(|g| g.lower_cell_actor_method_body(method));
        }
        let body = super::super::util::collect_body_exprs(&method.body);
        self.lower_body_exprs_with_reply(&body, true)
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
                // its own and the reply reads the local back. A parenthesised
                // `^ (t := e)` is not looked through (a new `unwrap_parens` would
                // raise the paren-peel ceiling): it keeps the value-only lowering,
                // which answers the right value, and `Bt6023RootAssignTest
                // testActorParenthesisedRoot` pins that.
                let assigned_local = match value.as_ref() {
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
        // (the caller has set the method selector, so
        // `actor_cell_mode_applies` holds).
        let span = block.span;
        // The body lowers in cell mode, so its nested blocks must too
        // (`cell_closures_apply` is the same predicate): refuse, rather than mix
        // a cell body with threaded closures, when the clause is not in an actor
        // method scope.
        if !self.actor_cell_mode_applies() {
            return Err(Self::non_cell_threaded_lowering_error(
                "a top-level block body",
                span,
            ));
        }
        self.in_method_cell_scope(|g| g.lower_cell_actor_body(&block.body, span))
    }

    // ── Unified method body state-threading ──────────────────

    /// The error for a statement whose threaded (non-cell) actor lowering is
    /// gone (ADR 0156: an actor instance method lowers in cell mode, which
    /// threads no `State`). Since BT-6023 a top-level `name := [block]` lowers in
    /// cell mode too (`lower_method_body_with_reply`), so no compiled path
    /// reaches the non-cell body lowering that raises this; the call sites are
    /// kept as a refusal, never a silent miscompile, until BT-6014 deletes them.
    /// `lower_method_body_with_reply` itself raises it when the clause is not in
    /// an actor method scope.
    pub(in crate::core_erlang) fn non_cell_threaded_lowering_error(
        what: &str,
        span: Span,
    ) -> CodeGenError {
        CodeGenError::UnsupportedFeature {
            feature: format!(
                "{what} in a top-level block: it has no lowering outside an actor method \
                 (semantic analysis rejects `self` and `super` there before codegen)"
            ),
            span: Some(span),
        }
    }

    /// Classify a body expression for state-threading dispatch.
    ///
    /// The order of checks matters: more specific patterns (e.g. field assignment)
    /// must come before general ones (e.g. pure expression).
    // Deliberately a separate classifier from `classify_vt_body_expr` and `classify_block_expr`: each classifies
    // for a different frame (actor method body, value-type `Self` body, plain
    // closure body), with different kind enums and predicates (loop-threading
    // `is_*_with_vt_local_threading` vs `control_flow_has_mutations`;
    // `is_last`-driven). Only the leading shapes (`^`, field assignment, local
    // assignment, destructure) coincide.
    pub(in crate::core_erlang) fn classify_body_expr(&self, expr: &Expression) -> BodyExprKind {
        // Early return — `^ value`
        if matches!(expr, Expression::Return { .. }) {
            return BodyExprKind::EarlyReturn;
        }

        // self fieldAt: name put: val — sub-classify by RHS for control flow with mutations
        if self.is_self_field_at_put(expr) {
            if let Expression::MessageSend { arguments, .. } = expr {
                // BT-4310: a value holding a loop or fold that threads only
                // `State` at an operand is sequenced ahead of the put
                // (`thread_send_arguments`) by the `SelfFieldAtPut` lowering;
                // the control-flow one would read it as a raw tuple.
                if arguments.len() >= 2
                    && self.control_flow_has_mutations(&arguments[1])
                    && self.family_only_operand_site_exprs(expr).is_empty()
                {
                    return BodyExprKind::SelfFieldAtPutControlFlow;
                }
            }
            return BodyExprKind::SelfFieldAtPut;
        }

        // self clearField: name — a write (ADR 0124 §1/B4), but its one
        // argument is the field NAME, not a value expression that could
        // itself embed control flow with mutations (unlike `fieldAt:put:`'s
        // second argument), so there is no `...ControlFlow` sub-classification
        // needed here.
        if self.is_self_clear_field(expr) {
            return BodyExprKind::SelfClearField;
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

        // {a, b} := expr — sub-classify by RHS for control flow with mutations
        if let Expression::DestructureAssignment { value, .. } = expr {
            if self.control_flow_has_mutations(value) {
                return BodyExprKind::DestructureAssignmentControlFlow;
            }
            return BodyExprKind::DestructureAssignment;
        }

        // super send
        if Self::is_super_message_send(expr) {
            return BodyExprKind::SuperSend;
        }

        // self error: "..." — never returns. Only when the receiver is known to
        // be an instance (BT-4075): any other receiver may be a class object
        // whose class-side `error:` answers a value, so it is a `Pure` send
        // that replies with its result.
        if Self::is_error_message_send(expr)
            && matches!(
                expr,
                Expression::MessageSend { receiver, .. }
                    if self.error_signal_receiver_kind(receiver)
                        == crate::core_erlang::intrinsics::ErrorSignalReceiver::Instance
            )
        {
            return BodyExprKind::ErrorSend;
        }

        // Tier 2 value: call
        if self.is_tier2_value_call(expr) {
            return BodyExprKind::Tier2ValueCall;
        }

        // Control flow with field mutations
        if self.control_flow_has_mutations(expr) {
            return BodyExprKind::ControlFlowWithMutations;
        }

        // Dispatching self-send
        if self.is_dispatching_actor_self_send(expr) {
            return BodyExprKind::DispatchingSelfSend;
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

    /// Lowers a method body to one straight-line `Vec<ThreadedStmt>` (ADR
    /// 0111 Addendum 4 task 1): every `State`-version step this
    /// function itself emits is a real [`threaded_ir::ThreadedStmt::Bind`]
    /// (target/source versions read off the live counter); every ordinary
    /// AST-directed statement — dispatch, sends, Tier-2 calls, destructure
    /// bindings, reply epilogues — is an opaque
    /// [`threaded_ir::ThreadedStmt::Statement`] built by the SAME codegen
    /// call production ran before this migration (byte-identity: only the
    /// container changed, from `Vec<Document>` to `Vec<ThreadedStmt>`).
    /// Field writes are real `Bind`s (`lower_field_assignment_bind`,
    /// `lower_stmt_self_field_at_put`, `lower_stmt_self_clear_field`).
    ///
    /// Classification happens exactly once per statement (`classify_body_expr`),
    /// interleaved with lowering: just before a statement is lowered, so the
    /// locals bound by the statements before it are live in scope (a catch
    /// boundary in a loop body is judged against that scope, ADR 0131 Phase 4,
    /// BT-3840). The mutating control-flow arms consume that decision via
    /// `emit_actor_threaded_last_stmts`/`emit_actor_threaded_assign_rhs_stmts`,
    /// which never decline — the earlier `verify_routing_invariant`
    /// call sites (and `VerifyError::RoutingMismatch`) are deleted because
    /// there is no second computation left to disagree with the first.
    ///
    /// `supports_early_return` controls whether `^ value` expressions are handled.
    /// Method definitions support it; block bodies do not (NLR uses throw/catch).
    fn lower_body_exprs_with_reply(
        &mut self,
        body: &[&Expression],
        supports_early_return: bool,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        // ADR 0131 Phase 2: a method body's sequenced operand sites are
        // where a loop or fold is a local-threading producer. A legacy
        // workspace block body (`supports_early_return: false`) has none.
        if supports_early_return {
            // BT-4310: the loops and folds threading only `State` at the
            // statements' other operands (`family_only_operand_site_exprs`),
            // read by the rule `with_local_producer_sites` registers them by,
            // are checked against the lowered body: each one's
            // `ConstructTuple` is a statement of the method body, never a
            // carrier compiled in place inside an operand
            // (`ConstructCarrierInPlace`), as every frame body checks its own.
            let sites = self.family_only_operand_sites_of(body);
            let stmts = self.with_local_producer_sites(body, |this| {
                this.lower_body_exprs_with_reply_in_sites(body, supports_early_return)
            })?;
            self.check_family_only_operand_sites(
                &stmts,
                &sites,
                "actor method root",
                body.first().map_or_else(Span::default, |e| e.span()),
            );
            Ok(stmts)
        } else {
            // BT-3910: it still has value-position local assignments to lower.
            self.with_value_assign_sites(body, |this| {
                this.lower_body_exprs_with_reply_in_sites(body, supports_early_return)
            })
        }
    }

    /// [`Self::lower_body_exprs_with_reply`] once the local-producer sites
    /// are set.
    fn lower_body_exprs_with_reply_in_sites(
        &mut self,
        body: &[&Expression],
        supports_early_return: bool,
    ) -> Result<Vec<threaded_ir::ThreadedStmt>> {
        use threaded_ir::ThreadedStmt;

        if body.is_empty() {
            let state = self.current_state_var();
            return Ok(vec![ThreadedStmt::Statement(
                docvec!["{'reply', Self, ", leaf::var(state), "}"],
                Span::default(),
            )]);
        }

        // Classify and lower each expression to ThreadedStmts, in order.
        let mut stmts: Vec<ThreadedStmt> = Vec::with_capacity(body.len());
        let body_len = body.len();

        for (i, expr) in body.iter().enumerate() {
            // BT-3838: INVARIANT - classification and emission see the same node (the
            // value-type twin is BT-3830). `classify_body_expr` and most of its predicates
            // do not look through parentheses, so a parenthesised statement was classified
            // `Pure` while its bare form got a threading kind: `(t := t + 1)` dropped the
            // local write. A NON-last statement's value is discarded, so `(s)` is exactly
            // `s`: unwrap it once here, for every kind. The last statement is the method
            // value, so it is left as written. BT-5031: that asymmetry with the value-type
            // walker (which unwraps the last statement too) is safe, not a gap: a
            // parenthesised last statement is classified `Pure` (`classify_body_expr`
            // does not look through parens) and lowered by `lower_reply_pure` ->
            // `threaded_expression`, whose `threaded_expression_core` unwraps it.
            // `paren_statement_walkers_test.bt` pins the four shapes (local rebind,
            // field write, field-writing conditional, field-writing loop) in last
            // position here.
            let expr = if i == body.len() - 1 {
                expr
            } else {
                &expr.unwrap_parens()
            };
            // Classified here, just before the statement is lowered, so the
            // locals bound by the statements before it are live in scope: a
            // loop's threaded set (`threaded_locals_of`) is decided against
            // that scope, and an upfront pass would not see it (ADR 0131
            // Phase 4, BT-3840). Classification reads no state a lowering of
            // an earlier statement changes other than that scope.
            let kind = {
                let kind = self.classify_body_expr(expr);
                if matches!(&kind, BodyExprKind::EarlyReturn) && !supports_early_return {
                    BodyExprKind::Pure
                } else {
                    kind
                }
            };
            let is_last = i == body_len - 1;
            let span = expr.span();
            let cx = StmtCx::root(expr, span, is_last);

            match kind {
                BodyExprKind::FieldAssignment => {
                    self.lower_stmt_field_assignment(cx, &mut StmtTail::Reply, &mut stmts)
                }
                BodyExprKind::LocalAssignControlFlow => {
                    self.lower_reply_local_assign_control_flow(cx, &mut stmts)
                }
                BodyExprKind::LocalAssignPure => self.lower_reply_local_assign_pure(cx, &mut stmts),
                BodyExprKind::DestructureAssignment => {
                    self.lower_stmt_destructure_assignment(cx, &mut StmtTail::Reply, &mut stmts)
                }
                BodyExprKind::ControlFlowWithMutations => {
                    self.lower_reply_control_flow_with_mutations(cx, &mut stmts)
                }
                BodyExprKind::Pure => self.lower_reply_pure(cx, &mut stmts),
                // The rest threaded `State` through a producer that is gone.
                BodyExprKind::EarlyReturn => {
                    Err(Self::non_cell_threaded_lowering_error("a `^` return", span))
                }
                BodyExprKind::SelfFieldAtPut => Err(Self::non_cell_threaded_lowering_error(
                    "`self fieldAt:put:`",
                    span,
                )),
                BodyExprKind::SelfClearField => Err(Self::non_cell_threaded_lowering_error(
                    "`self clearField:`",
                    span,
                )),
                BodyExprKind::FieldAssignmentControlFlow
                | BodyExprKind::SelfFieldAtPutControlFlow
                | BodyExprKind::DestructureAssignmentControlFlow => {
                    Err(Self::non_cell_threaded_lowering_error(
                        "a field or destructuring write whose value is control flow with mutations",
                        span,
                    ))
                }
                BodyExprKind::LocalAssignTier2 | BodyExprKind::Tier2ValueCall => Err(
                    Self::non_cell_threaded_lowering_error("a stored-block `value` call", span),
                ),
                BodyExprKind::LocalAssignSelfSend | BodyExprKind::DispatchingSelfSend => Err(
                    Self::non_cell_threaded_lowering_error("a `self` send", span),
                ),
                BodyExprKind::SuperSend => Err(Self::non_cell_threaded_lowering_error(
                    "a `super` send",
                    span,
                )),
                BodyExprKind::ErrorSend => Err(Self::non_cell_threaded_lowering_error(
                    "`self error:`",
                    span,
                )),
            }?;
        }

        Ok(stmts)
    }

    // The top-level counterpart of `conditionals.rs`'s
    // C12 catch-all — `Array with: (self bump)`, `(self
    // recordOnce: x) and: [y]`, `"{self next}"` as a method-body
    // statement of its own. Every order-safe nested self-send
    // is threaded as a real `Bind` ahead of the compile, so the
    // `post_state` read after it (and the next statement) see
    // the dispatch's `NewState`. No-op when there is nothing to
    // hoist.
    //
    // ADR 0118 phase 1a: `threaded_expression` replaces the planner
    // here — the statement's state-effecting sub-expressions land
    // in this body's IR as real `Bind`s in source order (the
    // sequencing rule temp-binds whatever precedes them), and the
    // `post_state` read after them (and the next statement) see
    // the dispatch's `NewState`. A pure statement costs one
    // `generate_expression` call, as before.
    fn lower_reply_pure(
        &mut self,
        cx: StmtCx<'_>,
        stmts: &mut Vec<threaded_ir::ThreadedStmt>,
    ) -> Result<()> {
        use threaded_ir::ThreadedStmt;
        let StmtCx {
            expr,
            span,
            is_last,
            ..
        } = cx;
        if is_last {
            let tv = self.threaded_expression(expr, threaded_ir::FrameId::ROOT)?;
            stmts.extend(tv.prelude);
            let expr_str = self.threaded_value_doc(&tv.value);
            let post_state = self.current_state_var();
            stmts.push(ThreadedStmt::Statement(
                docvec![
                    form::let_prefix(leaf::var("_Result"), expr_str),
                    form::tuple([
                        leaf::atom("reply"),
                        leaf::var("_Result"),
                        leaf::var(post_state),
                    ]),
                ],
                span,
            ));
        } else {
            // Mint order: `seq` before the expression, as before.
            let tmp_var = self.fresh_temp_var("seq");
            let tv = self.threaded_expression(expr, threaded_ir::FrameId::ROOT)?;
            stmts.extend(tv.prelude);
            let expr_str = self.threaded_value_doc(&tv.value);
            stmts.push(ThreadedStmt::Statement(
                docvec![form::let_prefix(leaf::var(tmp_var), expr_str)],
                span,
            ));
        }
        Ok(())
    }

    // See `lower_reply_local_assign_pure`: not shared with the arm walker.
    fn lower_reply_local_assign_control_flow(
        &mut self,
        cx: StmtCx<'_>,
        stmts: &mut Vec<threaded_ir::ThreadedStmt>,
    ) -> Result<()> {
        use threaded_ir::ThreadedStmt;
        let StmtCx {
            expr,
            span,
            is_last,
            ..
        } = cx;
        // Route the actor `var := <control-flow-with-mutations>`
        // assign-RHS through the shared `ThreadedExpr` emitter. The Actor boundary
        // binds the target to element 1, advances the state version to element 2
        // (the threaded gen_server `State`, via a real Bind) and rebinds
        // `__local__`-threaded sibling outer-locals.
        //
        // ADR 0111 Addendum 4: `classify_body_expr` already decided this is
        // `LocalAssignControlFlow` (Phase 1) — `emit_actor_threaded_assign_rhs_stmts`
        // never declines, so there is no second computation left to disagree
        // with, and `verify_routing_invariant`/`RoutingMismatch` are deleted.
        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::Identifier(id) = target.as_ref()
        {
            // ADR 0131 Phase 2: a loop or fold is a
            // local-threading producer — its construct
            // tuple, `State` `Bind` and `LocalRebind`s land
            // in this body's IR, then the target is bound
            // to its logical value.
            let var_name = &id.name;
            let core_var = self.resolve_local_core_var(var_name);
            if let Some(tv) = self.threaded_construct_value(value, threaded_ir::FrameId::ROOT)? {
                stmts.extend(tv.prelude);
                let value_str = self.threaded_value_doc(&tv.value);
                self.bind_var(var_name, &core_var);
                stmts.push(ThreadedStmt::Statement(
                    docvec![form::let_prefix(leaf::var(core_var), value_str)],
                    span,
                ));
            } else {
                // ADR 0118 phase 1a: `x := 1 to: (self bump) do:
                // [..]` — the construct's own state-effecting
                // operands thread ahead of it.
                let rhs_scope = self.thread_ahead(value, stmts, threaded_ir::FrameId::ROOT)?;
                self.emit_actor_threaded_assign_rhs_stmts(var_name, value, stmts)?;
                self.finish_precompiled_scope(rhs_scope)?;
            }
        }
        if is_last {
            let reply = self.local_assign_reply_doc(expr)?;
            stmts.push(ThreadedStmt::Statement(reply, span));
        }
        Ok(())
    }

    // `LocalAssign*` is deliberately NOT shared with the conditional-arm walker
    // (`lower_arm_local_assign`, which routes every `LocalAssign*` kind through
    // `lower_local_var_assignment_bind`). The two bodies differ in how a local
    // lives, not only in their tail: a method body binds the local's OWN Core
    // var (`let Count = V in`) and, for a Tier 2 call, advances the `State`
    // version directly; an arm writes the local to its frame's scratch slot so
    // `StateAcc` carries it out of the conditional, through a `Val` temp and a
    // Gensym state. Unifying them renames the temps of every local assignment
    // in every method body and changes the `ThreadedIr` shape of the Tier 2 and
    // control-flow cases.
    fn lower_reply_local_assign_pure(
        &mut self,
        cx: StmtCx<'_>,
        stmts: &mut Vec<threaded_ir::ThreadedStmt>,
    ) -> Result<()> {
        use threaded_ir::ThreadedStmt;
        let StmtCx {
            expr,
            span,
            is_last,
            ..
        } = cx;
        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::Identifier(id) = target.as_ref()
        {
            // BT-3495: `r := (self.field := ...)` as a flat
            // top-level method-body statement — the RHS is
            // itself a field write, at any parenthesization
            // depth. `classify_body_expr` hands every
            // `LocalAssignPure` RHS here regardless of shape,
            // and the generic `threaded_expression` compile
            // below has no way to fold a NESTED field write's
            // own state mutation into this body's `State`
            // chain (it recompiles the whole `self.field :=
            // ...` expression via plain `generate_expression`,
            // producing an `erlc: unbound variable` crash).
            // Lower it through the SAME real-`Bind` producer
            // `FieldAssignment` (above) and the branch/loop
            // lowerings use — `lower_field_assignment_bind`
            // — then alias the local var to the identical
            // assigned value, exactly as `:=`'s "the whole
            // assignment evaluates to the assigned value"
            // semantics require (mirrors
            // `lower_local_var_assignment_bind`'s C2z fix,
            // BT-3493, one level up at this flat top-level
            // body instead of a branch/loop frame). Falls
            // through to this arm's own reply behavior below
            // (`local_assign_reply_doc`, the assigned value)
            // when this is the body's last statement — only
            // the RHS lowering differs.
            if let Some(field_write) = self.local_assign_field_write(value) {
                let field_val_var = self.lower_field_assignment_bind(
                    field_write,
                    threaded_ir::FrameId::ROOT,
                    span,
                    stmts,
                )?;
                self.bind_var(&id.name, &field_val_var);
            } else {
                let var_name = &id.name;
                let core_var = self.resolve_local_core_var(var_name);
                // ADR 0118 phase 1a: `ok := (self recordOnce: x)
                // and: [y]`, `total := items size + (self bump)` —
                // the RHS's state-effecting sub-expressions land
                // in this body's IR as real `Bind`s, in source
                // order, via the sequencing rule.
                let tv = self.threaded_expression(value, threaded_ir::FrameId::ROOT)?;
                stmts.extend(tv.prelude);
                let value_str = self.threaded_value_doc(&tv.value);
                self.bind_var(var_name, &core_var);
                stmts.push(ThreadedStmt::Statement(
                    docvec![form::let_prefix(leaf::var(core_var), value_str)],
                    span,
                ));
            }
        }
        if is_last {
            let reply = self.local_assign_reply_doc(expr)?;
            stmts.push(ThreadedStmt::Statement(reply, span));
        }
        Ok(())
    }

    // Not shared with the arm walker (`lower_arm_control_flow_with_mutations`); see `lower_reply_local_assign_pure`.
    fn lower_reply_control_flow_with_mutations(
        &mut self,
        cx: StmtCx<'_>,
        stmts: &mut Vec<threaded_ir::ThreadedStmt>,
    ) -> Result<()> {
        use threaded_ir::ThreadedStmt;
        let StmtCx {
            expr,
            span,
            is_last,
            ..
        } = cx;
        if is_last {
            // Route the last-position actor control-flow
            // construct through the shared `ThreadedExpr` emitter. The Actor
            // boundary binds element 1 (Reply) and element 2 (the threaded
            // gen_server `State`, via a real Bind) and returns
            // `{'reply', Reply, NewState}`.
            //
            // ADR 0111 Addendum 4: `classify_body_expr` already decided this
            // is `ControlFlowWithMutations` (Phase 1) —
            // `emit_actor_threaded_last_stmts` never declines, so
            // `verify_routing_invariant`/`RoutingMismatch` are deleted (no
            // second computation left to disagree with).
            //
            // ADR 0118 phase 1a: `1 to: (self bump) do: [..]`,
            // `(self bump) timesRepeat: [..]` — the construct's own
            // state-effecting operands (bounds, receiver) thread
            // ahead of it, so it starts from their post-dispatch
            // state.
            let scope = self.thread_ahead(expr, stmts, threaded_ir::FrameId::ROOT)?;
            self.emit_actor_threaded_last_stmts(expr, stmts)?;
            self.finish_precompiled_scope(scope)?;
        } else {
            // Real state Bind: element 2 of the construct's tuple IS the
            // next `State` version (a computed map — Direct, not Put).
            let scope = self.thread_ahead(expr, stmts, threaded_ir::FrameId::ROOT)?;
            // ADR 0118 phase 4: when `expr` is itself an
            // inline-threaded control-flow construct, the
            // `thread_ahead` call just above (now that
            // `subexpr_needs_prelude` recognizes this shape) already
            // spliced its real prelude into `stmts` and registered
            // its already-unwrapped value — see
            // `emit_actor_threaded_last_stmts`'s matching comment.
            // `expression_doc` below then returns that value
            // directly, so no further `element/2` unwrap runs.
            // Every other `ControlFlowWithMutations` shape (loops,
            // list-ops) still returns a raw tuple `Document` here,
            // unpacked by the manual `Tuple`/`Bind` pair below.
            //
            // ADR 0131 Phase 3: that conditional is a local-threading
            // producer, so its prelude also carries one
            // `LocalRebind` per threaded local; only the raw tuple
            // path below re-reads its locals from the new state.
            let inline_conditional = self.thread_ahead_unwraps(expr);
            if inline_conditional {
                let expr_str = self.expression_doc(expr)?;
                self.finish_precompiled_scope(scope)?;
                let seq_var = self.fresh_temp_var("seq");
                stmts.push(ThreadedStmt::Statement(
                    docvec![form::let_prefix(leaf::var(seq_var), expr_str)],
                    span,
                ));
            } else {
                let tuple_var = self.fresh_temp_var("Tuple");
                let expr_str = self.lower_expression(expr)?.into_doc();
                self.finish_precompiled_scope(scope)?;
                let source_version = self.state_version();
                stmts.push(ThreadedStmt::Statement(
                    docvec![form::let_prefix(leaf::var(tuple_var.clone()), expr_str)],
                    span,
                ));
                self.bind_tuple_state(
                    stmts,
                    threaded_ir::FrameId::ROOT,
                    source_version,
                    &tuple_var,
                    span,
                );
            }
            let new_state = self.current_state_var();

            // Extract threaded locals from the updated state
            let mut doc_parts: Vec<Document<'static>> = Vec::new();
            if let Some(threaded_vars) = self
                .threaded_locals_of(expr)
                .and_then(ThreadedLocals::into_lowered)
                .filter(|_| !inline_conditional)
            {
                doc_parts.extend(self.rebind_threaded_locals(
                    &threaded_vars,
                    |_, v| Self::local_state_key(v),
                    &new_state,
                    RebindNaming::ReuseBound,
                    RebindLayout::Inline,
                ));
            }
            if !doc_parts.is_empty() {
                stmts.push(ThreadedStmt::Statement(Document::Vec(doc_parts), span));
            }
        }
        Ok(())
    }

    /// Emit the `{'reply', Var, State}` close for a local assignment
    /// `x := expr` in last position, once its open let chain has bound `x`:
    /// an assignment evaluates to the assigned value, so the method answers
    /// it, as class and value-type methods do (BT-3882). Every caller has
    /// bound an identifier target, so an unbound one is an internal error
    /// rather than a silent `nil`.
    fn local_assign_reply_doc(&mut self, expr: &Expression) -> Result<Document<'static>> {
        let value = match expr {
            Expression::Assignment { target, .. } => match target.as_ref() {
                Expression::Identifier(id) => self.lookup_var(&id.name).cloned(),
                _ => None,
            },
            _ => None,
        };
        let var = value.ok_or_else(|| {
            CodeGenError::Internal(
                "local_assign_reply_doc: last-statement assignment target is not a bound local"
                    .to_string(),
            )
        })?;
        let post_state = self.current_state_var();
        Ok(docvec![
            "{'reply', ",
            leaf::var(var),
            ", ",
            leaf::var(post_state),
            "}"
        ])
    }

    /// Emit the `{'reply', Rhs, State}` close for a destructuring assignment
    /// `{a, b} := expr` in last position: it evaluates to its right-hand side,
    /// `rhs_value` the variable bound to it (BT-3889).
    pub(in crate::core_erlang) fn destructure_reply_doc(
        &mut self,
        rhs_value: Option<String>,
    ) -> Result<Document<'static>> {
        let rhs = rhs_value.ok_or_else(|| {
            CodeGenError::Internal(
                "destructure_reply_doc: a destructuring arm bound no right-hand side".to_string(),
            )
        })?;
        let post_state = self.current_state_var();
        Ok(docvec![
            "{'reply', ",
            leaf::var(rhs),
            ", ",
            leaf::var(post_state),
            "}"
        ])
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
