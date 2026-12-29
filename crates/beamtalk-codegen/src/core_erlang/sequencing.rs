// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Sub-expression sequencing primitives (ADR 0118).
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Shared leaf module (see `architecture-principles.md` § Duplication &
//! the Shared-Leaf-Module Pattern): the "compile a group of sub-expressions,
//! hoisting into a `let`-prelude whichever ones need to run ahead of a
//! not-yet-emitted call, then splice that prelude back around the finished
//! call `Document`" idiom used throughout dispatch, operator, and expression
//! codegen. None of it is dispatch-specific — it previously lived in
//! `dispatch_codegen.rs` and `mod.rs` only because those were the first
//! callers, which is exactly the "sits below in the dependency graph" case
//! `architecture-principles.md` says is not a reason to duplicate a rule
//! rather than extract it.
//!
//! Also holds the ADR 0118 phase 1a "precompiled sub-expression" substitution
//! mechanism ([`PrecompiledSubexpr`]/[`PrecompiledScope`]/
//! [`CoreErlangGenerator::precompiled_subexprs`]): the `HashMap` a sequencing
//! pass registers an already-compiled child's value into, so the enclosing
//! parent's ordinary AST-directed compile substitutes that value instead of
//! compiling (and, for a self-send, dispatching) the child a second time.

use super::threaded_ir::{CallSiteLine, ThreadedStmt, VerifyError};
use super::{CoreErlangGenerator, Result};
use crate::core_erlang::carrier::Lowered;
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::form;
use beamtalk_cerl_doc::leaf;
use beamtalk_core::ast::{Block, Expression, Identifier};
use beamtalk_core::source_analysis::Span;

/// One entry of [`CoreErlangGenerator::precompiled_subexprs`] — see that
/// field's doc comment.
pub(super) struct PrecompiledSubexpr {
    /// What the node was lowered to, substituted for it. A construct's carrier
    /// stays one (BT-7162): the reader learns the shape from the type, as from
    /// [`CoreErlangGenerator::lower_expression`].
    lowered: Lowered,
    /// Whether a hit should wrap the document in the source-line
    /// annotation `generate_expression` gives every closed message send —
    /// `true` only for a producer's own result reference (which never
    /// went through `generate_expression`), so a sequenced self-send
    /// renders byte-identically to the planner's substitution; `false` for
    /// a sequencing temp or a value `generate_expression` already built.
    ///
    /// INVARIANT: an `annotate: true` doc must be a *closed* expression —
    /// `( doc -| [line] )` around an open `let … in ` chain is invalid Core
    /// Erlang (the hazard the `MessageSend` arm's open-scope guard exists
    /// for). Today the only `true` registration is
    /// `CoreErlangGenerator::self_dispatch_result_value`'s fixed
    /// `call 'erlang':'element'(1, _SD)` shape; `take_precompiled_subexpr`
    /// additionally re-applies that arm's guard as defence in depth.
    annotate: bool,
    /// How many times the parent's compile read this entry back. INVARIANT
    /// (BT-3830): exactly once — a never-read entry is a hard error and a
    /// multiply-read one a `PrecompiledSubexprReadMoreThanOnce` verifier
    /// finding, both reported by `finish_precompiled_scope`: the child's
    /// prelude ran once, so a second read means the parent compiled (and so
    /// threaded) the child's value a second time.
    reads: u32,
}

/// The set of [`CoreErlangGenerator::precompiled_subexprs`] entries one
/// sequencing pass registered — returned by the pass, handed back to
/// [`CoreErlangGenerator::finish_precompiled_scope`] once the parent has
/// been compiled. `#[must_use]`: dropping it leaks entries into the next
/// statement and skips the consulted-exactly check.
#[must_use = "hand this back to finish_precompiled_scope once the parent is compiled"]
pub(super) struct PrecompiledScope(Vec<Span>);

impl PrecompiledScope {
    pub(super) fn new() -> Self {
        Self(Vec::new())
    }
}

/// Collapses the repeated `thread_subexprs` → `docs.remove(0)` →
/// `close_prelude` idiom into one owned value.
///
/// [`CoreErlangGenerator::sequence_call`] threads a list of sub-expressions
/// up front; [`Self::next`] hands back each threaded document in the same
/// left-to-right order the exprs were given in; [`Self::close`] splices the
/// accumulated prelude around the finished `call_doc`. The prelude/docs are
/// owned here rather than borrowed from the generator, so a caller is free
/// to make further `&mut self` calls on the generator between `next()` and
/// `close()` while it assembles `call_doc`.
#[must_use = "call .close() to splice the threaded prelude around the finished call_doc"]
pub(super) struct SequencedCall {
    prelude: Vec<ThreadedStmt>,
    docs: std::collections::VecDeque<Document<'static>>,
}

impl SequencedCall {
    /// Returns the next threaded document, in the same order the exprs were
    /// given to [`CoreErlangGenerator::sequence_call`].
    ///
    /// # Panics
    ///
    /// Panics if called more times than there were sequenced expressions —
    /// every call site knows exactly how many it threaded.
    pub(super) fn next(&mut self) -> Document<'static> {
        self.docs
            .pop_front()
            .expect("SequencedCall::next called more times than exprs were threaded")
    }

    /// Drains every remaining threaded document, in order — for a call site
    /// that names only its first few operands (e.g. the receiver) via
    /// [`Self::next`] and passes the rest through
    /// [`CoreErlangGenerator::join_docs_with_commas`] as a comma-separated
    /// argument list.
    pub(super) fn rest(&mut self) -> Vec<Document<'static>> {
        self.docs.drain(..).collect()
    }

    /// Splices the threaded prelude around `call_doc` — see
    /// [`CoreErlangGenerator::close_prelude`].
    pub(super) fn close(
        self,
        generator: &mut CoreErlangGenerator,
        call_doc: Document<'static>,
        result_prefix: &str,
    ) -> Document<'static> {
        generator.close_prelude(&self.prelude, call_doc, result_prefix)
    }

    /// Escape hatch for a caller that splices the prelude itself instead of
    /// closing it around one finished `call_doc` — e.g. appending it (via
    /// [`CoreErlangGenerator::threaded_prelude_doc`]) to a shared `parts`
    /// accumulator, or carrying it alongside the doc in a `(prelude, doc)`
    /// pair for a later all-or-nothing hoisting decision. Consumes `self`
    /// since the prelude is only meaningful together with the docs
    /// [`Self::next`]/[`Self::rest`] already handed out.
    pub(super) fn into_prelude(self) -> Vec<ThreadedStmt> {
        self.prelude
    }
}

impl CoreErlangGenerator {
    /// ADR 0118 phase 1a: records `expr`'s already-sequenced
    /// value so the enclosing parent's ordinary compile substitutes it —
    /// see [`Self::precompiled_subexprs`]. Keyed by the paren-unwrapped
    /// span: `generate_expression`'s `Parenthesized` arm recurses, and
    /// every `unwrap_parens()`-first path reaches the inner node, so the
    /// inner span is the one every route converges on.
    ///
    /// `annotate` may be `true` only for a closed expression document —
    /// see [`PrecompiledSubexpr::annotate`]'s invariant.
    ///
    /// # Errors
    ///
    /// Two live scopes registering the same node would let the inner
    /// `finish_precompiled_scope` remove the entry out from under the
    /// outer one, whose consulted-exactly check would then pass vacuously
    /// while the parent compiled the child afresh — a double dispatch with
    /// no error. A duplicate registration is therefore a hard
    /// [`CodeGenError::Internal`](super::CodeGenError::Internal) in every
    /// build profile (a diagnostic in `codegen_warnings` would be discarded
    /// by the CLI's build path).
    pub(super) fn register_precompiled_subexpr(
        &mut self,
        scope: &mut PrecompiledScope,
        expr: &Expression,
        lowered: impl Into<Lowered>,
        annotate: bool,
    ) -> Result<()> {
        let span = expr.unwrap_parens().span();
        if self.precompiled_subexprs.contains_key(&span) {
            return Err(super::CodeGenError::Internal(format!(
                "ADR 0118 sequencing: sub-expression at {span:?} registered twice"
            )));
        }
        self.precompiled_subexprs.insert(
            span,
            PrecompiledSubexpr {
                lowered: lowered.into(),
                annotate,
                reads: 0,
            },
        );
        scope.0.push(span);
        Ok(())
    }

    /// ADR 0118 phase 5b: `true` if `expr` (any nesting of
    /// parens) was already registered by an enclosing `sequence_children`
    /// call — a pure, non-consuming check for a caller deciding whether to
    /// re-thread `expr` itself (wrong: double-dispatch) or read the
    /// substitution back via the ordinary `expression_doc`/
    /// `take_precompiled_subexpr` path.
    pub(super) fn precompiled_subexprs_contains(&self, expr: &Expression) -> bool {
        self.precompiled_subexprs
            .contains_key(&expr.unwrap_parens().span())
    }

    /// The `generate_expression` entry hook for
    /// [`Self::precompiled_subexprs`]: `Some` if `expr` was
    /// pre-sequenced, marking the entry consulted.
    pub(super) fn take_precompiled_subexpr(&mut self, expr: &Expression) -> Option<Lowered> {
        if self.precompiled_subexprs.is_empty() {
            return None;
        }
        let span = expr.span();
        let (lowered, annotate) = {
            let entry = self.precompiled_subexprs.get_mut(&span)?;
            entry.reads += 1;
            (entry.lowered.clone(), entry.annotate)
        };
        // Never annotate while an open let-chain is in flight — an
        // annotated open chain is invalid Core Erlang. Defence in
        // depth over the closed-doc invariant on `PrecompiledSubexpr::annotate`.
        if annotate
            && self.can_annotate_closed_expression()
            && let Some(line_num) = self.span_to_line(span)
        {
            return Some(lowered.map(|doc| self.annotate_with_line(doc, line_num)));
        }
        Some(lowered)
    }

    /// Whether the expression just produced may be wrapped in a
    /// source-line annotation — only a CLOSED expression can be; an open
    /// let-chain (a class-method send, a
    /// direct-params list op) ends in a dangling `in ` that `( expr -|
    /// [annotation] )` would break. The single predicate behind
    /// `generate_expression`'s `MessageSend` arm and
    /// [`Self::take_precompiled_subexpr`], so a new open-scope side channel
    /// only has to be added here.
    pub(super) fn can_annotate_closed_expression(&self) -> bool {
        !self.loop_mode.direct_params_do_open_chain
    }

    /// Annotates a message send's `doc` with the source line of `span` for BEAM
    /// stacktraces, when the expression is closed
    /// ([`Self::can_annotate_closed_expression`]) and the line is known. The
    /// one place the `MessageSend` arm of `generate_expression` and the
    /// synthetic `inject:into:` of `eachWithIndex:` / `do:separatedBy:` share.
    pub(super) fn annotate_send_with_line(
        &self,
        doc: Document<'static>,
        span: Span,
    ) -> Document<'static> {
        if self.can_annotate_closed_expression()
            && let Some(line_num) = self.span_to_line(span)
        {
            return self.annotate_with_line(doc, line_num);
        }
        doc
    }

    /// BT-4356: annotates one `call`/`apply` node — the instruction that
    /// actually transfers control for a send — with the source line of the
    /// send's `span`.
    ///
    /// [`Self::annotate_send_with_line`] wraps a send's *whole* document, and
    /// the OTP compiler takes a call's stack-frame location from the
    /// annotation on the `call`/`apply` node itself: one on an enclosing
    /// `let`/`case` never reaches it. A send that lowers to `let _V = Recv
    /// in case is_function(_V) of ... -> apply _V () ...` (a block `value` on
    /// a non-literal receiver) therefore left its frame with no location, and
    /// a stack trace through it — `Integer>>timesRepeat:` evaluating its
    /// `block value` — rendered with no `file:line`. Emitters whose call is
    /// nested inside such a wrapper annotate the call node through this.
    ///
    /// A single call node is always a closed expression, so unlike
    /// [`Self::annotate_send_with_line`] this needs no open-chain check.
    pub(super) fn annotate_call_node_with_line(
        &self,
        call: Document<'static>,
        span: Span,
    ) -> Document<'static> {
        match self.span_to_line(span) {
            Some(line_num) => self.annotate_with_line(call, line_num),
            None => call,
        }
    }

    /// BT-4366: runs `lower` with [`CoreErlangGenerator::current_send_span`]
    /// set to `span`, restoring the enclosing span on every exit. For an
    /// entry point reached without passing through `generate_expression`
    /// (a statement-level or producer lowering of an expression).
    pub(super) fn with_current_span<T>(
        &mut self,
        span: Span,
        lower: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = self.current_send_span.replace(span);
        let result = lower(self);
        self.current_send_span = outer;
        result
    }

    /// BT-4366: [`Self::annotate_call_node_with_line`] for a lowering that has
    /// no `Span` of its own in scope — annotates the `call`/`apply` node with
    /// the line of the innermost send being lowered
    /// ([`CoreErlangGenerator::current_send_span`]), and leaves it bare when
    /// there is none (generated infrastructure outside any method).
    pub(super) fn annotate_current_send_call(&self, call: Document<'static>) -> Document<'static> {
        // BT-4405: the span -> line rule lives only in
        // `current_send_call_site_line`, so this and the `ThreadedIr` loop
        // entries cannot drift.
        match self.current_send_call_site_line() {
            Some(site) => Self::annotate_with_line_in(site.source_path.as_deref(), call, site.line),
            None => call,
        }
    }

    /// [`leaf::compiler_generated`] with the line of the innermost send, for a call that can
    /// raise (BT-7386).
    pub(super) fn compiler_generated_at_send(&self, call: Document<'static>) -> Document<'static> {
        match self.current_send_call_site_line() {
            Some(site) => leaf::compiler_generated_at(call, site.source_path.as_deref(), site.line),
            None => leaf::compiler_generated(call),
        }
    }

    /// BT-7386: the raise of the `#beamtalk_error{}` in `error_var`, with the line of
    /// the innermost send. The line has to be on the call itself: erlc doesn't take it
    /// from an annotation on a `let` or `case` around it.
    pub(super) fn raise_at_send(&self, error_var: &str) -> Document<'static> {
        self.annotate_current_send_call(form::call(
            "beamtalk_error",
            "raise",
            [leaf::var(error_var.to_string())],
        ))
    }

    /// BT-4401: the [`CallSiteLine`] of the innermost send being lowered,
    /// resolved now so a `ThreadedIr` node can carry it to the emitter (which
    /// has no access to `current_send_span`). The single owner of the
    /// send-span -> line rule; [`Self::annotate_current_send_call`] uses it.
    /// `None` where the call is left bare (generated infrastructure outside
    /// any method).
    pub(super) fn current_send_call_site_line(&self) -> Option<CallSiteLine> {
        // Outside any expression (a primitive-bodied method), the method's own
        // line is the best the frame can name.
        let span = self.current_send_span.or(self.current_method_span)?;
        Some(CallSiteLine {
            source_path: self.source_path.clone(),
            line: self.span_to_line(span)?,
        })
    }

    /// Removes every entry `scope` registered, once the parent compile
    /// that was meant to consult them is done. An entry that was never
    /// consulted means that compile bypassed `generate_expression` for the
    /// child — its prelude already ran (or its temp is already bound) but
    /// the parent compiled the child afresh, so a state-effecting child
    /// would dispatch twice: an internal error, never a silent drop.
    pub(super) fn finish_precompiled_scope(&mut self, scope: PrecompiledScope) -> Result<()> {
        let mut unused = Vec::new();
        let mut over_read = Vec::new();
        for span in scope.0 {
            if let Some(entry) = self.precompiled_subexprs.remove(&span) {
                match entry.reads {
                    0 => unused.push(span),
                    1 => {}
                    reads => over_read
                        .push(VerifyError::PrecompiledSubexprReadMoreThanOnce { at: span, reads }),
                }
            }
        }
        // BT-3838: the never-read entry is the ROOT cause (the parent bypassed
        // `generate_expression` for that child, so a sibling read can be a symptom of the
        // same bypass), and the over-read report is debug-fatal: report the unused entry
        // first so a debug run shows it instead of panicking on the secondary finding.
        if let Some(span) = unused.first() {
            return Err(super::CodeGenError::Internal(format!(
                "ADR 0118 sequencing: a pre-sequenced sub-expression at {span:?} was never \
                 substituted by its parent's compile (the parent's codegen path bypasses \
                 generate_expression for that child)"
            )));
        }
        if let Some(VerifyError::PrecompiledSubexprReadMoreThanOnce { at, .. }) = over_read.first()
        {
            let at = *at;
            self.report_threaded_ir_verify_errors(
                &over_read,
                "pre-sequenced sub-expression read back more than once",
                at,
            );
        }
        Ok(())
    }

    /// Generates a comma-separated argument list for function/message calls.
    ///
    /// This is a shared helper that eliminates the repeated pattern of iterating
    /// over arguments with comma separation found throughout dispatch codegen.
    /// Captures a comma-separated argument list as a `Document` (ADR 0018 bridge).
    ///
    /// ADR 0118 phase 5b: each argument is compiled via
    /// [`Self::threaded_expression_doc`], which closes any prelude inline
    /// (`close`-style rendering always produces a valid, self-contained
    /// `Document`). For class-method-context dispatch sites, use
    /// [`Self::thread_args`] instead and splice the returned prelude.
    ///
    /// BT-4591: the arguments are compiled in place, which is safe only because
    /// every caller's arguments are already sequenced (an actor-context send is
    /// sync-bracketed; a `super` send's are pre-sequenced by `sequence_children`).
    /// `operand_order_check` proves it for the shapes that pack the arguments
    /// into a `[..]` list (runtime dispatch and `super`): it fails any generated
    /// module (the stdlib / bootstrap corpus included, in debug builds) whose
    /// list holds two operands that run code. It does not scan a direct
    /// `call 'm':'f'(A, B)` argument list.
    pub(super) fn capture_argument_list_doc(
        &mut self,
        arguments: &[Expression],
    ) -> Result<Document<'static>> {
        let frame = self.current_frame();
        let mut parts: Vec<Document<'static>> = Vec::with_capacity(arguments.len());
        for (i, arg) in arguments.iter().enumerate() {
            if i > 0 {
                parts.push(Document::Str(", "));
            }
            // ADR 0118 phase 5b: see `subexpr_needs_prelude`'s doc
            // comment — an already-precompiled arg is read back via
            // `expression_doc`, never re-threaded.
            let doc = if self.precompiled_subexprs_contains(arg) {
                self.expression_doc(arg)?
            } else {
                // BT-3809: an argument that is a producer (`self take: (self
                // bump)`) must have been sequenced by the caller, which splices
                // its prelude into the statement sequence. Rendering that
                // prelude into the argument list scopes its `State` rebind
                // inside the list: the dispatch reads the pre-operand state
                // and a sibling operand reads an unbound version.
                let tv = self.threaded_expression(arg, frame)?;
                let escaped = super::threaded_ir::opaque_escapes(&tv.prelude, false);
                self.report_threaded_ir_verify_errors(
                    &escaped,
                    "argument state rebind trapped in a closed argument list",
                    arg.span(),
                );
                self.close_threaded_value_doc(tv)
            };
            parts.push(doc);
        }
        Ok(Document::Vec(parts))
    }

    /// ADR 0118 phase 5b: the `ThreadedValue`-based replacement
    /// for the deleted `capture_subexpr_sequence`/`hoist_subexpr_splits`/
    /// `split_subexpr_for_preamble` — same "decide once, hoist all or
    /// none" rule [`Self::sequence_children`] applies to a `MessageSend`'s
    /// own re-compiled children, adapted to a caller that builds its own
    /// `Document` directly rather than re-entering `generate_expression`.
    ///
    /// Returns `(prelude, docs)`: `docs` is one document per input
    /// expression, in order. `prelude` is empty in the common (no
    /// sub-expression needs one) case; otherwise every sub-expression up
    /// to and including the last one that needs a prelude is hoisted, in
    /// order, into `prelude` (a plain one via a fresh `let <prefix>N = ...
    /// in`), preserving left-to-right evaluation order exactly as
    /// `hoist_subexpr_splits` did.
    ///
    /// BT-4296: the docs are operands of one Core Erlang construct (a list
    /// cell, a tuple, a map, a call's arguments), whose operand evaluation
    /// order Core Erlang leaves unspecified — erlc evaluates a list cell's
    /// tail before its head, so `[E1, E2]` runs `E2` first. So when two or
    /// more operands are non-trivial (any of them may send a message), the
    /// hoisting point also extends to the last non-trivial operand: every
    /// non-trivial operand before it is bound to a temp in source order, and
    /// only that last one (followed by trivial operands alone) is left in
    /// place. A single non-trivial operand has nothing to race with and
    /// stays in place.
    pub(super) fn thread_subexprs(
        &mut self,
        exprs: &[&Expression],
        prefix: &str,
    ) -> Result<(Vec<ThreadedStmt>, Vec<Document<'static>>)> {
        let frame = self.current_frame();
        let mut prelude: Vec<ThreadedStmt> = Vec::new();
        let needs_prelude = exprs.iter().rposition(|e| self.subexpr_needs_prelude(e));
        let Some(k) = needs_prelude.max(self.last_racing_operand(exprs)) else {
            let mut docs = Vec::with_capacity(exprs.len());
            for e in exprs {
                docs.push(self.operand_doc(e)?);
            }
            return Ok((prelude, docs));
        };
        let mut docs: Vec<Document<'static>> = Vec::with_capacity(exprs.len());
        for (i, e) in exprs.iter().enumerate() {
            // ADR 0118 phase 5b: a child an ENCLOSING
            // `sequence_children` call already registered is read back via
            // the ordinary `expression_doc` (`take_precompiled_subexpr`)
            // instead of re-threading it — see `subexpr_needs_prelude`'s
            // doc comment for the double-dispatch this avoids.
            let inner = e.unwrap_parens();
            // BT-4296: a literal is a constant, so it stays in place after every
            // prelude (no temp for a map literal's `#key`). Not a variable: its
            // read may compile to a state-map or cell lookup that a later
            // operand's rebind would change, so it is threaded as before.
            if i > k || matches!(inner, Expression::Literal(..)) {
                docs.push(self.expression_doc(e)?);
                continue;
            }
            let trivial = Self::is_trivial_subexpr(inner);
            if self.precompiled_subexprs_contains(e) {
                // Already evaluated by the enclosing prelude; an operand
                // before `k` is still pinned to a temp so a later operand
                // left in place cannot run ahead of reading it (BT-4296).
                let doc = self.expression_doc(e)?;
                if i < k && !trivial {
                    let (binding, var) = self.bind_subexpr_to_temp(prefix, doc);
                    prelude.push(ThreadedStmt::Statement(binding, inner.span()));
                    docs.push(leaf::var(var));
                } else {
                    docs.push(doc);
                }
                continue;
            }
            let tv = self.threaded_expression(e, frame)?;
            let must_bind = i < k && !tv.value_is_trivial();
            prelude.extend(tv.prelude);
            let value_doc = self.threaded_value_doc(&tv.value);
            if must_bind {
                let (binding, var) = self.bind_subexpr_to_temp(prefix, value_doc);
                prelude.push(ThreadedStmt::Statement(binding, inner.span()));
                docs.push(leaf::var(var));
            } else {
                docs.push(value_doc);
            }
        }
        Ok((prelude, docs))
    }

    /// BT-4296: the index of the last operand of `exprs` that may run code
    /// or observe code a sibling runs (anything but a trivial operand or a
    /// stable field read) when two or more may — the operand a sequencer must
    /// hoist up to so the operands evaluate in source order whatever order
    /// the enclosing Core Erlang construct evaluates them in (a list cell or a
    /// map literal evaluates its last operand first). `None` when at most one
    /// operand may: it has nothing to race with.
    ///
    /// A field read is stable outside an actor closure: it reads a `State` or
    /// `Self` version, and a sibling that writes the field is a prelude
    /// producer `subexpr_needs_prelude` already sequences. Exempting it keeps
    /// `self.a + self.b` free of temps (the BT-4279 fast path needs an empty
    /// operand prelude). Inside an actor closure (ADR 0137 §3) a field read is
    /// a live cell lookup that a sibling `blk value` writing the field through
    /// the cell changes, so there it races like any send.
    ///
    /// BT-5339: a read of a `late` field is not stable: it raises
    /// `uninitialized_state_error` while the slot is unassigned, so it races
    /// like a send. `#(self.a, self.b)` with both unassigned must raise for
    /// `a`, the first operand, but in place erlc evaluated `self.b` first.
    pub(super) fn last_racing_operand(&self, exprs: &[&Expression]) -> Option<usize> {
        // BT-4591 fault: the in-place list builder BT-4296 removed.
        if fault!(OperandsInPlace) {
            return None;
        }
        let stable_field_reads = !self.in_cell_closure();
        // `runs`: may run code or observe code a sibling runs. `live`: a block
        // literal whose creation-time capture reads live state (BT-4722): two
        // such captures cannot disturb each other, so it races only alongside
        // an operand that runs code.
        let mut runs: Vec<usize> = Vec::new();
        let mut live: Vec<usize> = Vec::new();
        for (i, e) in exprs.iter().enumerate() {
            let inner = e.unwrap_parens();
            if Self::is_trivial_subexpr(inner) {
                if let Expression::Block(block) = inner
                    && self.block_capture_reads_live_state(block)
                {
                    live.push(i);
                }
                continue;
            }
            match inner {
                Expression::FieldAccess {
                    receiver, field, ..
                } if stable_field_reads && !self.field_read_may_raise(receiver, field) => {}
                _ => runs.push(i),
            }
        }
        if runs.is_empty() || runs.len() + live.len() < 2 {
            return None;
        }
        runs.last().into_iter().chain(live.last()).max().copied()
    }

    /// BT-5339: whether evaluating the field read `receiver.field` may raise:
    /// a read of a `late` field of `self` ([`Self::is_late_state_field`])
    /// raises `uninitialized_state_error` while the slot is unassigned
    /// (ADR 0124 §3). Any other field read answers a value, and so does one
    /// the method definitely assigned earlier (BT-5352, `late_assigned`).
    fn field_read_may_raise(&self, receiver: &Expression, field: &Identifier) -> bool {
        receiver.is_self()
            && self.is_late_state_field(&self.class_name(), field.name.as_str())
            && !self.definitely_assigned_reads.contains(&field.span)
    }

    /// BT-4722: whether creating `block` here reads live mutable state: a
    /// block nested in an actor closure binds `beamtalk_actor_state:capture`
    /// (a live cell read) when it touches the actor state or carries it out
    /// through a `^`. A sibling operand that runs code and writes that state
    /// must run before the capture, so the block is sequenced like a read,
    /// never treated as a constant.
    fn block_capture_reads_live_state(&self, block: &Block) -> bool {
        self.in_cell_closure()
            && (self.block_touches_actor_state(block)
                || beamtalk_core::semantic_analysis::facts::block_has_nlr(block))
    }

    /// Threads `exprs` via [`Self::thread_subexprs`] and returns
    /// the result as a [`SequencedCall`] — the builder that collapses the
    /// `thread_subexprs` → `docs.remove(0)` → `close_prelude` idiom into a
    /// single `next()`/`close()` pair at each call site.
    pub(super) fn sequence_call(
        &mut self,
        exprs: &[&Expression],
        prefix: &str,
    ) -> Result<SequencedCall> {
        let (prelude, docs) = self.thread_subexprs(exprs, prefix)?;
        Ok(SequencedCall {
            prelude,
            docs: docs.into(),
        })
    }

    /// BT-4887: the sequenced runtime call — `sequence_call(operands, tag)`,
    /// then one `call 'module':'function'(…)` over the threaded operand
    /// documents, then `close` with result prefix `<tag>Res`. `layout` maps the
    /// threaded operand documents (in `operands` order) to the call's argument
    /// documents, so each site keeps its own argument order, literals and
    /// list wrapping. `layout` mints no variables, so fresh-variable numbering
    /// is the same as the hand-written five-step form it replaces.
    pub(super) fn sequenced_runtime_call(
        &mut self,
        module: &str,
        function: &str,
        operands: &[&Expression],
        tag: &str,
        layout: impl FnOnce(Vec<Document<'static>>) -> Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        let mut seq = self.sequence_call(operands, tag)?;
        let docs = seq.rest();
        let call_doc = form::call(module, function, layout(docs));
        Ok(seq.close(self, call_doc, &[tag, "Res"].concat()))
    }

    /// The sequenced runtime `send`: [`Self::sequenced_runtime_call`] whose call
    /// is built by `runtime_send_doc`, the one construction of the
    /// `beamtalk_message_dispatch:send` call. `layout` maps the threaded operand
    /// documents to `[receiver, selector, args]`, plus an optional trailing
    /// timeout (the `send/4` shape) — the same argument layout as the call it
    /// replaces, so the emitted Core Erlang is unchanged.
    pub(super) fn sequenced_runtime_send(
        &mut self,
        operands: &[&Expression],
        tag: &str,
        layout: impl FnOnce(Vec<Document<'static>>) -> Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        let mut seq = self.sequence_call(operands, tag)?;
        let mut docs = layout(seq.rest()).into_iter();
        let (receiver, selector, args) = (
            docs.next().expect("send receiver"),
            docs.next().expect("send selector"),
            docs.next().expect("send argument list"),
        );
        let timeout = docs.next();
        debug_assert!(docs.next().is_none(), "send takes at most 4 arguments");
        let call_doc = super::dispatch_codegen::runtime_send_doc(receiver, selector, args, timeout);
        Ok(seq.close(self, call_doc, &[tag, "Res"].concat()))
    }

    /// [`Self::sequenced_runtime_send`] for an intrinsic whose parameters get
    /// the ADR 0160 §2a call-site check: `declaring_class` is the class that
    /// declares `selector` (`Object`, `ProtoObject`), `checked` the parameter
    /// indexes to test (an argument the AST proves, like a symbol literal,
    /// is left out). Unchanged when nothing is checked.
    pub(super) fn sequenced_checked_runtime_send(
        &mut self,
        operands: &[&Expression],
        tag: &str,
        (declaring_class, selector, checked): (&str, &str, &[usize]),
        layout: impl FnOnce(Vec<Document<'static>>) -> Vec<Document<'static>>,
    ) -> Result<Document<'static>> {
        let mut seq = self.sequence_call(operands, tag)?;
        let docs = seq.rest();
        let call_doc =
            self.with_bound_operand_checks(declaring_class, selector, docs, checked, |docs| {
                let mut docs = layout(docs).into_iter();
                let (receiver, selector, args) = (
                    docs.next().expect("send receiver"),
                    docs.next().expect("send selector"),
                    docs.next().expect("send argument list"),
                );
                let timeout = docs.next();
                debug_assert!(docs.next().is_none(), "send takes at most 4 arguments");
                super::dispatch_codegen::runtime_send_doc(receiver, selector, args, timeout)
            });
        Ok(seq.close(self, call_doc, &[tag, "Res"].concat()))
    }

    /// The one temp-binding step behind every "hoist an earlier
    /// sub-expression so a later one's effects can run ahead of it" rule:
    /// mints a fresh `<prefix>N` temp and returns the `let <temp> = <doc>
    /// in ` binding plus the temp's name. Shared by [`Self::thread_subexprs`]
    /// and `threaded_expression`'s sequencing rule (ADR 0118 §Decision 3)
    /// so the two cannot drift.
    pub(super) fn bind_subexpr_to_temp(
        &mut self,
        prefix: &str,
        doc: Document<'static>,
    ) -> (Document<'static>, String) {
        let var = self.fresh_temp_var(prefix);
        let binding = docvec!["let ", leaf::var(var.clone()), " = ", doc, " in "];
        (binding, var)
    }

    /// ADR 0118 phase 5b: the `ThreadedValue`-based replacement
    /// for the deleted `capture_args_with_preamble` — threads every
    /// argument via [`Self::thread_subexprs`] and joins the resulting docs
    /// with commas. Convenience wrapper for the common "no receiver, just
    /// args" pattern.
    ///
    /// Returns `(prelude, args_doc)` where `args_doc` is comma-separated.
    pub(super) fn thread_args(
        &mut self,
        arguments: &[Expression],
    ) -> Result<(Vec<ThreadedStmt>, Document<'static>)> {
        let exprs: Vec<&Expression> = arguments.iter().collect();
        let (prelude, var_docs) = self.thread_subexprs(&exprs, "Arg")?;
        Ok((prelude, Self::join_docs_with_commas(var_docs)))
    }

    /// ADR 0118 phase 5b: the `ThreadedValue`-based replacement
    /// for the deleted `bind_args_to_temps` — binds every argument
    /// expression to a fresh temp var via a prelude, returning `(prelude,
    /// arg_refs)`.
    ///
    /// Use this when an argument list is referenced multiple times in the
    /// generated code (e.g., both branches of an inline `case ... of`), to
    /// avoid double-evaluating side-effecting arguments.
    ///
    /// Unlike [`Self::thread_args`], this always emits let-bindings in the
    /// prelude (even in the fast path with no state effects) so the
    /// returned `arg_refs` are pure variable references with no side
    /// effects.
    pub(super) fn thread_args_bound(
        &mut self,
        arguments: &[Expression],
        prefix: &str,
    ) -> Result<(Vec<ThreadedStmt>, Vec<Document<'static>>)> {
        let frame = self.current_frame();
        let mut prelude: Vec<ThreadedStmt> = Vec::new();
        let mut arg_refs: Vec<Document<'static>> = Vec::with_capacity(arguments.len());
        for arg in arguments {
            let span = arg.span();
            // ADR 0118 phase 5b: see `subexpr_needs_prelude`'s doc
            // comment — an already-precompiled arg is read back via
            // `expression_doc`, never re-threaded.
            let value_doc = if self.precompiled_subexprs_contains(arg) {
                self.expression_doc(arg)?
            } else {
                let tv = self.threaded_expression(arg, frame)?;
                prelude.extend(tv.prelude);
                self.threaded_value_doc(&tv.value)
            };
            let (binding, var) = self.bind_subexpr_to_temp(prefix, value_doc);
            prelude.push(ThreadedStmt::Statement(binding, span));
            arg_refs.push(leaf::var(var));
        }
        Ok((prelude, arg_refs))
    }

    /// Joins a list of documents into a comma-separated `Document::Vec`.
    pub(super) fn join_docs_with_commas(docs: Vec<Document<'static>>) -> Document<'static> {
        let mut parts: Vec<Document<'static>> = Vec::with_capacity(docs.len() * 2);
        for (i, doc) in docs.into_iter().enumerate() {
            if i > 0 {
                parts.push(Document::Str(", "));
            }
            parts.push(doc);
        }
        Document::Vec(parts)
    }

    /// ADR 0118 phase 5b: the `ThreadedValue`-based replacement
    /// for the deleted `finalize_dispatch_with_preamble` — wraps a closed
    /// dispatch `call_doc` with an optional threaded `prelude` from
    /// [`Self::thread_args`]/[`Self::thread_subexprs`] or a receiver's own
    /// prelude.
    ///
    /// If `prelude` is empty, returns `call_doc` unchanged (the original
    /// closed-expression behavior). Otherwise renders `prelude` through the
    /// same [`render`](super::threaded_ir::render) every spliced prelude
    /// goes through, followed by `let _ResultVar = call_doc in _ResultVar`
    /// — always a self-contained, closed `Document` (no side channel: the
    /// caller's own caller cannot observe a version this prelude bound,
    /// matching every other `Document`-returning consumer this issue
    /// migrates).
    pub(super) fn close_prelude(
        &mut self,
        prelude: &[ThreadedStmt],
        call_doc: Document<'static>,
        result_prefix: &str,
    ) -> Document<'static> {
        if prelude.is_empty() {
            return call_doc;
        }
        let prelude_doc = self.threaded_prelude_doc(prelude);
        let result_var = self.fresh_temp_var(result_prefix);
        // BT-4366: with a prelude the call is no longer the send's outermost
        // node — it sits in the `let` below, out of reach of the send's
        // whole-document annotation — so it carries the send's line itself.
        let call_doc = self.annotate_current_send_call(call_doc);
        docvec![
            prelude_doc,
            "let ",
            leaf::var(result_var.clone()),
            " = ",
            call_doc,
            " in ",
            leaf::var(result_var),
        ]
    }
}
