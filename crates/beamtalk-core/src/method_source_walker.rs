// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Source-level AST walkers for per-method send and class-reference extraction.
//!
//! **DDD Context:** Compilation (shared leaf below both Language Service and
//! Code Generation)
//!
//! This module provides the pure source-analysis functions that walk a single
//! method's source text and collect every message send ([`find_all_sends_in_source`])
//! or every class reference ([`find_all_references_in_source`]). Both functions
//! are needed by two DDD contexts:
//!
//! - **Language Service** (`queries::all_sends_query`)
//!   for `SelectorAudit unimplementedSelectors` queries.
//! - **Code Generation** (`codegen::core_erlang::gen_server::methods`)
//!   to bake per-method xref data into `register_class/0` (ADR 0087 Phase 2).
//!
//! Placing both here (below both contexts) lets each import the shared leaf
//! without introducing a codegen→Language-Service dependency
//! (forbidden by `docs/development/architecture-principles.md` §1) or a
//! Language-Service→codegen dependency. See §6 (Shared-Leaf-Module Pattern)
//! of that document for the extraction rationale.
//!
//! ## Parsing strategy
//!
//! `CompiledMethod source` returns a bare method definition (signature + body,
//! no class header), which the parser does not accept at the top level. The
//! input is wrapped in a synthetic class definition before lexing/parsing
//! ([`ParsedMethodSource`], the one wrapper every per-method source query
//! shares), and line numbers are translated back to the input's coordinate
//! space by subtracting the prefix line count. These walkers treat parse errors as empty
//! results — any sub-trees that parsed successfully still contribute results.

use crate::ast::{
    CascadeMessage, ClassDefinition, Expression, Identifier, MessageSelector, MethodDefinition,
    Module, ParameterDefinition, Pattern, TypeAnnotation,
};
use crate::ast_walker::WalkNode;
use crate::method_source_parse::{METHOD_SCOPE_PREFIX_LINES, ParsedMethodSource};
use crate::source_analysis::{
    MethodSide, Span, SpanResolveError, TokenKind, lex_with_eof, parse, validate_selector_input,
};

// ---------------------------------------------------------------------------
// selector_span helper (previously in `queries/mod.rs`)
// ---------------------------------------------------------------------------

/// Returns the source span covering a keyword selector's keyword tokens, if any.
///
/// For a keyword selector with at least one part, merges the span of the first
/// and last keyword tokens. Returns `None` for unary and binary selectors.
///
/// Used by `beamtalk-language-service`'s `queries` siblings (`all_sends_query`, `announce_sites_query`, `ffi_sites_query`) and by the
/// send-walker in this module so the single implementation can be shared
/// without reaching upward into `queries`.
///
/// This is `pub`, not `pub(crate)`: `queries` lives in its own crate, so
/// `pub(crate)` visibility would not reach it.
pub fn selector_span(selector: &MessageSelector) -> Option<Span> {
    match selector {
        MessageSelector::Keyword(parts) => {
            let first = parts.first()?.span;
            let last = parts.last()?.span;
            Some(first.merge(last))
        }
        _ => None,
    }
}

// ---------------------------------------------------------------------------
// Send extraction
// ---------------------------------------------------------------------------

/// The syntactic kind of receiver a message send was directed at.
///
/// Used by the typo-finder's exclusions:
/// - `self` / `super` sends are suppressed in classes that define
///   `doesNotUnderstand:` (those classes interpret arbitrary selectors).
/// - `ErlangFfi` sends — `Erlang module …` and `(Erlang module) selector: …` —
///   are Erlang function invocations through the `ErlangModule` DNU bridge, not
///   Beamtalk message sends, so their "selectors" (module names and FFI
///   function names) must never be checked against the Beamtalk defined-set.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ReceiverKind {
    /// The receiver is the `self` pseudo-variable.
    SelfReceiver,
    /// The receiver is the `super` pseudo-variable.
    SuperReceiver,
    /// The receiver is `self after: ms` (ADR 0172 §2), or the message is named
    /// by the symbol of `self watch: job then: #ended:reason:` (§3). In an
    /// instance method of an actor the message goes to `self`; in any other class
    /// `after:` and `watch:then:` are methods like any other, and this is
    /// [`ReceiverKind::Other`]. A method's source doesn't tell which, so whoever
    /// knows the class decides.
    SelfAfterReceiver,
    /// The receiver is the `Erlang` FFI bridge (`Erlang foo` or
    /// `(Erlang foo) bar:`). These are Erlang calls, not Beamtalk sends.
    ErlangFfi,
    /// Any other receiver (a literal, identifier, class reference, send, …).
    Other,
}

/// A single message send discovered while walking a method's AST.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SendHit {
    /// The selector name (without a leading `#`). Keyword selectors are
    /// concatenated, e.g. `at:put:`.
    pub selector: String,
    /// 1-based line number within the input source where the send appears.
    pub line: u32,
    /// The syntactic kind of receiver the message was sent to.
    pub receiver: ReceiverKind,
    /// For [`ReceiverKind::ErlangFfi`] sends, the resolved native (Erlang)
    /// module name the call targets — the `M` in `(Erlang M) fun: …` or the
    /// module-name send `Erlang M`. `None` for every non-FFI send and for an
    /// FFI chain whose module receiver is not a static `Erlang <module>` form.
    /// Backs the reverse "callers of a native module" index.
    pub target_module: Option<String>,
}

/// Find every message send within `method_source`.
///
/// Walks the parsed AST for [`Expression::MessageSend`] and
/// [`Expression::Cascade`] nodes and emits one [`SendHit`] per send, recording
/// the selector name, the 1-based line number (relative to the input), and the
/// receiver kind. A method that sends the same selector multiple times produces
/// one entry per occurrence. Hits follow a stable pre-order walk — an outer
/// send is recorded before the sends in its receiver/argument subtrees, so the
/// order is not strictly left-to-right by source position.
///
/// The symbol of `self watch: job then: #ended:reason:` counts as a send too
/// ([`crate::actor_send_forms::message_named_to_self`]).
///
/// Redundant send-operand parentheses are transparent here as they are to
/// the compiler (BT-4059): the parsed method is peeled
/// ([`crate::ast::normalize`]) before it is walked, so `(self) foo` records a
/// [`ReceiverKind::SelfReceiver`] send exactly like `self foo`, while
/// `(super) foo` — not a super send — stays [`ReceiverKind::Other`]. Peeling
/// keeps every span, so line numbers are those of the source as written. The
/// unary loops the same pass canonicalises (`[c] whileTrue` to
/// `[c] whileTrue: []`, BT-4313) are put back, so a send is indexed under the
/// selector as written.
///
/// Returns an empty vector if the source contains no sends or cannot be parsed
/// at all.
#[must_use]
pub fn find_all_sends_in_source(method_source: &str) -> Vec<SendHit> {
    let ParsedMethodSource {
        wrapped,
        mut module,
        ..
    } = ParsedMethodSource::parse(method_source);
    crate::ast::normalize::peel_operand_parens(&mut module);
    crate::ast::normalize::restore_unary_loops_in_module(&mut module);

    let mut hits = Vec::new();

    crate::ast_walker::for_each_expr_seq(&module, |seq| {
        for stmt in seq {
            collect_sends(&stmt.expression, &wrapped, &mut hits);
        }
    });

    for hit in &mut hits {
        hit.line = ParsedMethodSource::input_line(hit.line);
    }
    hits
}

fn self_or_super_kind(receiver: &Expression) -> Option<ReceiverKind> {
    // `(super) foo` is deliberately not a super send (pinned by
    // `sends_are_paren_transparent`), so `super` is matched without
    // looking through parentheses.
    if matches!(receiver, Expression::Super(..)) {
        Some(ReceiverKind::SuperReceiver)
    } else if receiver.is_self() {
        Some(ReceiverKind::SelfReceiver)
    } else {
        None
    }
}

fn receiver_kind(receiver: &Expression, selector: &MessageSelector) -> ReceiverKind {
    if let Some(kind) = self_or_super_kind(receiver) {
        return kind;
    }
    if ffi_target_module(receiver, selector).is_some() {
        return ReceiverKind::ErlangFfi;
    }
    if crate::actor_send_forms::delay_of_self_after(receiver).is_some() {
        return ReceiverKind::SelfAfterReceiver;
    }
    ReceiverKind::Other
}

fn ffi_target_module(receiver: &Expression, selector: &MessageSelector) -> Option<String> {
    if crate::ffi_receiver::is_erlang_class_reference(receiver) {
        if let MessageSelector::Unary(module_name) = selector
            && !crate::ffi_receiver::is_class_protocol_selector(module_name)
        {
            return Some(module_name.to_string());
        }
        return None;
    }
    crate::ffi_receiver::erlang_module_of_receiver(receiver).map(ToString::to_string)
}

fn cascade_receiver_kind(receiver: &Expression) -> ReceiverKind {
    if let Expression::MessageSend {
        receiver: inner,
        selector,
        ..
    } = receiver
    {
        return receiver_kind(inner, selector);
    }
    if let Some(kind) = self_or_super_kind(receiver) {
        return kind;
    }
    if crate::ffi_receiver::erlang_module_of_receiver(receiver).is_some() {
        return ReceiverKind::ErlangFfi;
    }
    ReceiverKind::Other
}

fn cascade_shared_ffi_module(receiver: &Expression) -> Option<String> {
    match receiver {
        Expression::MessageSend {
            receiver: inner,
            selector,
            ..
        } => ffi_target_module(inner, selector),
        other => crate::ffi_receiver::erlang_module_of_receiver(other).map(ToString::to_string),
    }
}

fn receiver_rooted_in_error(receiver: &Expression) -> bool {
    match receiver {
        Expression::Error { .. } => true,
        Expression::MessageSend {
            receiver: inner, ..
        }
        | Expression::Cascade {
            receiver: inner, ..
        }
        | Expression::FieldAccess {
            receiver: inner, ..
        } => receiver_rooted_in_error(inner),
        Expression::Parenthesized { expression, .. } => receiver_rooted_in_error(expression),
        _ => false,
    }
}

fn push_send(
    selector: &MessageSelector,
    span: Span,
    receiver: ReceiverKind,
    target_module: Option<String>,
    source: &str,
    hits: &mut Vec<SendHit>,
) {
    hits.push(SendHit {
        selector: selector.name().to_string(),
        line: selector_line(selector, span, source),
        receiver,
        target_module,
    });
}

// ---------------------------------------------------------------------------
// Unified send walker (visitor pattern)
// ---------------------------------------------------------------------------

/// Visitor called at each send site during the unified AST walk.
///
/// Implement this trait to collect different kinds of per-send data without
/// duplicating the recursive traversal logic. Both [`collect_sends`] and
/// [`collect_receiver_spans`] (formerly separate 90-line mirrors) now
/// share the single walk in [`walk_expr`].
trait SendVisitor {
    /// Called for each `Expression::MessageSend` that is not rooted in an
    /// error node. `send_span` is the span of the whole send expression;
    /// `receiver` is the receiver sub-expression.
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        send_span: Span,
        receiver: &Expression,
        source: &str,
    );

    /// Called for each cascade message (after the shared receiver has been
    /// walked). `msg_span` is the span carried on [`crate::ast::CascadeMessage`];
    /// `cascade_receiver` is the unwrapped cascade receiver expression (the
    /// `receiver` field of the enclosing `Expression::Cascade`).
    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        msg_span: Span,
        cascade_receiver: &Expression,
        source: &str,
    );

    /// Called for the symbol that names a message to `self`
    /// ([`crate::actor_send_forms::message_named_to_self`]), after the send that
    /// it is an argument of. `span` is the symbol's, `receiver` that send's.
    fn visit_named_message(
        &mut self,
        _name: &str,
        _span: Span,
        _receiver: &Expression,
        _source: &str,
    ) {
    }
}

fn walk_expr<V: SendVisitor>(expr: &Expression, source: &str, visitor: &mut V) {
    match expr {
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            span,
            ..
        } => {
            if !receiver_rooted_in_error(receiver) {
                visitor.visit_send(selector, *span, receiver, source);
                visit_message_named_in(receiver, selector, arguments, source, visitor);
            }
            walk_children(expr, source, visitor);
        }
        Expression::Cascade {
            receiver, messages, ..
        } => walk_cascade(receiver, messages, source, visitor),
        Expression::Match { value, arms, .. } => {
            walk_expr(value, source, visitor);
            for arm in arms {
                walk_pattern(&arm.pattern, source, visitor);
                if let Some(guard) = &arm.guard {
                    walk_expr(guard, source, visitor);
                }
                walk_expr(&arm.body, source, visitor);
            }
        }
        Expression::DestructureAssignment { pattern, value, .. } => {
            walk_pattern(pattern, source, visitor);
            walk_expr(value, source, visitor);
        }
        _ => walk_children(expr, source, visitor),
    }
}

fn visit_message_named_in<V: SendVisitor>(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    source: &str,
    visitor: &mut V,
) {
    if let Some((name, span)) =
        crate::actor_send_forms::message_named_to_self(receiver, selector, arguments)
    {
        visitor.visit_named_message(name, span, receiver, source);
    }
}

/// Recurses into `expr`'s direct children via the shared
/// [`crate::ast_walker::for_each_child`].
fn walk_children<V: SendVisitor>(expr: &Expression, source: &str, visitor: &mut V) {
    crate::ast_walker::for_each_child(expr, &mut |child| walk_expr(child, source, visitor));
}

fn walk_cascade<V: SendVisitor>(
    cascade_receiver: &Expression,
    messages: &[CascadeMessage],
    source: &str,
    visitor: &mut V,
) {
    let error_rooted = receiver_rooted_in_error(cascade_receiver);
    walk_expr(cascade_receiver, source, visitor);
    for msg in messages {
        if !error_rooted {
            visitor.visit_cascade_message(&msg.selector, msg.span, cascade_receiver, source);
            let shared = crate::ast_walker::cascade_shared_receiver(cascade_receiver);
            visit_message_named_in(shared, &msg.selector, &msg.arguments, source, visitor);
        }
        for arg in &msg.arguments {
            walk_expr(arg, source, visitor);
        }
    }
}

fn walk_pattern<V: SendVisitor>(pattern: &Pattern, source: &str, visitor: &mut V) {
    crate::ast_walker::walk_pattern(pattern, &mut |size| walk_expr(size, source, visitor));
}

// ---------------------------------------------------------------------------
// Concrete visitor: SendHit collection
// ---------------------------------------------------------------------------

struct SendHitVisitor<'a> {
    hits: &'a mut Vec<SendHit>,
}

impl SendVisitor for SendHitVisitor<'_> {
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        send_span: Span,
        receiver: &Expression,
        source: &str,
    ) {
        let kind = receiver_kind(receiver, selector);
        let module = if kind == ReceiverKind::ErlangFfi {
            ffi_target_module(receiver, selector)
        } else {
            None
        };
        push_send(selector, send_span, kind, module, source, self.hits);
    }

    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        msg_span: Span,
        cascade_receiver: &Expression,
        source: &str,
    ) {
        let kind = cascade_receiver_kind(cascade_receiver);
        let module = if kind == ReceiverKind::ErlangFfi {
            cascade_shared_ffi_module(cascade_receiver)
        } else {
            None
        };
        push_send(selector, msg_span, kind, module, source, self.hits);
    }

    fn visit_named_message(
        &mut self,
        name: &str,
        span: Span,
        _receiver: &Expression,
        source: &str,
    ) {
        self.hits.push(SendHit {
            selector: name.to_string(),
            line: span.line_number(source),
            receiver: ReceiverKind::SelfAfterReceiver,
            target_module: None,
        });
    }
}

fn collect_sends(expr: &Expression, source: &str, hits: &mut Vec<SendHit>) {
    walk_expr(expr, source, &mut SendHitVisitor { hits });
}

pub fn selector_line(selector: &MessageSelector, fallback: Span, source: &str) -> u32 {
    selector_span(selector)
        .unwrap_or(fallback)
        .line_number(source)
}

// ---------------------------------------------------------------------------
// Selector-send span extraction (ADR 0114)
// ---------------------------------------------------------------------------

/// One rewrite target within a single matched self/super send of the target
/// selector: for a keyword selector, one entry per keyword part (each
/// keyword token can be renamed independently — the multi-site rewrite
/// mechanism in `beamtalk_repl_loader_rewrite:rewrite_sites/2` already handles
/// multiple spans per file); for unary/binary, one entry covering the bare
/// selector token.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SelectorSendSpan {
    /// The exact byte span to splice, in the caller's own coordinate space
    /// (the *unwrapped* `method_source`/definition `source` the caller
    /// passed in — synthetic-prefix/wrapper offsets are already corrected
    /// out before this is returned).
    pub span: Span,
    /// The exact replacement text for this span (a keyword token like
    /// `"at:"`, or the whole unary/binary selector).
    pub new_text: String,
}

/// Splits a plain selector string into its keyword parts, re-appending the
/// trailing colon to each (the inverse of [`MessageSelector::name`]'s
/// concatenation for the `Keyword` case). `"at:put:"` -> `["at:", "put:"]`;
/// a unary/binary selector (no `:`) yields a single-element vec containing
/// the selector unchanged — callers needing the *keyword* shape check
/// `parts.len()` against the matched selector's own `KeywordPart` count and
/// treat a mismatch as "not this shape" per both resolvers' documented
/// skip-don't-panic contract.
fn split_keyword_parts(selector: &str) -> Vec<String> {
    selector
        .split(':')
        .filter(|part| !part.is_empty())
        .map(|part| format!("{part}:"))
        .collect()
}

/// The span of the unary or binary selector of a send, looked for from `pos`
/// (the end of the receiver, or the start of a cascade message), in `source`'s
/// own absolute coordinates.
///
/// Re-lexes `source[pos..]` rather than scanning bytes for whitespace: a
/// `BeamTalk` `//` comment is lexer TRIVIA attached to the token that
/// follows it, not a token of its own (`Token::span()` excludes trivia by
/// construction — see `token.rs`), so this is exact regardless of how much
/// whitespace *or* how many comments sit between `pos` and the selector. The
/// `|>` of a piped send (`x |> foo`, ADR 0145) stands before its selector and
/// is stepped over.
///
/// Returns `None` only if there is no token there (e.g. `pos` is at/past EOF)
/// — not expected for a well-formed send, but never panics.
pub fn selector_token_span_after(source: &str, pos: u32) -> Option<Span> {
    let tail = source.get(pos as usize..)?;
    let tail_tokens = lex_with_eof(tail);
    let token = tail_tokens
        .iter()
        .find(|token| !matches!(token.kind(), TokenKind::PipeGt))?;
    let span = token.span();
    Some(Span::new(pos + span.start(), pos + span.end()))
}

/// Find every self/super-directed send of `old_selector` within
/// `method_source`, returning the splice spans needed to rewrite each
/// occurrence to `new_selector` (ADR 0114 § "`renameSelector:to:` auto-
/// rewrites only `self`/`super` sends").
///
/// `senders_of/1` (`beamtalk_xref.erl`) only carries a *line* number per
/// sending method, not a byte span — and a whole-method span
/// (`resolve_method_span`) is too coarse to splice a single send's selector
/// token(s) without corrupting the rest of the method body. This resolver
/// closes that gap with a small, precisely-scoped AST walk: it is NOT a
/// regex/text search, because a multi-keyword selector like `at:put:` can
/// have arbitrary nested expressions (including sends that coincidentally
/// reuse the same keyword text) between its keyword parts — only the AST
/// tells us where the token boundaries actually are.
///
/// Reuses `find_all_sends_in_source`'s wrap-in-synthetic-class / lex / parse
/// / `ast_walker::for_each_expr_seq` pattern so the same parser entry point
/// backs both resolvers. Unlike that function, no line-number correction is
/// needed (this returns byte spans, not lines) — but the synthetic prefix's
/// byte length must still be subtracted from every returned span so callers
/// see offsets in their own `method_source`'s coordinate space.
///
/// Both selectors MUST be the same [`MessageSelector`] shape (unary/binary/
/// keyword) and the same arity — callers are responsible for that invariant
/// (the Erlang caller only reaches this after confirming the rename target
/// selector already resolves against the class, so a shape/arity mismatch
/// is not expected in practice). A mismatched keyword arity for one matched
/// send yields no spans for *that* occurrence (skipped, not panicked) —
/// a selector rename that changes arity is out of scope for this resolver;
/// it surfaces upstream as "no confirmed site found" rather than a special
/// error.
///
/// Only a send whose receiver is written literally as `self` or `super`
/// counts, and one to `self after: ms` when `in_actor` says that the method is
/// an instance method of an actor (ADR 0172 §2). Every message of a cascade on such a receiver counts too: the
/// first (folded into the cascade's `receiver` by the parser) and each later
/// one (`self foo: 1; bar: 2`'s `bar: 2`), so a rename leaves no send of the
/// old selector behind (BT-6332).
///
/// Returns an empty vector if `method_source` contains no matching sends or
/// cannot be parsed at all (mirrors `find_all_sends_in_source`'s contract).
///
/// # Errors
///
/// [`SpanResolveError::InvalidSelector`] when `new_selector` is not a
/// selector ([`validate_rename_selector`]): it becomes replacement text
/// spliced into source, so anything else could add code (BT-5728).
pub fn find_selector_send_spans(
    method_source: &str,
    old_selector: &str,
    new_selector: &str,
    in_actor: bool,
) -> Result<Vec<Vec<SelectorSendSpan>>, SpanResolveError> {
    check_new_selector(new_selector)?;
    let ParsedMethodSource {
        wrapped, module, ..
    } = ParsedMethodSource::parse(method_source);

    let mut occurrences: Vec<Vec<SelectorSendSpan>> = Vec::new();

    crate::ast_walker::for_each_expr_seq(&module, |seq| {
        for stmt in seq {
            walk_expr(
                &stmt.expression,
                &wrapped,
                &mut SelectorSpanVisitor {
                    old_selector,
                    new_selector,
                    in_actor,
                    out: &mut occurrences,
                },
            );
        }
    });

    Ok(occurrences
        .into_iter()
        .map(|spans| {
            spans
                .into_iter()
                .map(|hit| SelectorSendSpan {
                    span: ParsedMethodSource::input_span(hit.span),
                    new_text: hit.new_text,
                })
                .collect()
        })
        .collect())
}

/// The one rule for a rename's replacement selector (BT-5728): it passes
/// [`validate_selector_input`], which since BT-5809 requires the text to lex
/// as exactly one selector. The
/// selector resolvers below return it as `new_text`, which a rewrite splices
/// into source verbatim, so anything else could add code. The runtime checks
/// a rename's new selector without the compiler
/// (`beamtalk_selector_refactor:is_valid_rename_selector/1`), pinned to this
/// function by `rename_selector_conformance.json` (BT-5803).
///
/// A well-formed selector of another shape (`greet` to `foo:`) passes: the
/// resolvers skip an arity mismatch, and the rewrite's compile check refuses
/// a definition whose parameters no longer match.
///
/// # Errors
///
/// A message saying why `new_selector` is not a selector.
pub fn validate_rename_selector(new_selector: &str) -> Result<(), String> {
    validate_selector_input(new_selector)
}

/// Refuse a rename's replacement selector that is not a selector
/// ([`validate_rename_selector`], the one rule).
fn check_new_selector(new_selector: &str) -> Result<(), SpanResolveError> {
    validate_rename_selector(new_selector).map_err(|reason| SpanResolveError::InvalidSelector {
        selector: new_selector.to_string(),
        reason,
    })
}

/// Collects one occurrence's worth of [`SelectorSendSpan`]s at every
/// self/super-receiver send of `old_selector` — plain sends and every
/// message of a cascade — walking with the shared [`walk_expr`] (the same
/// traversal as [`collect_sends`]).
struct SelectorSpanVisitor<'a> {
    old_selector: &'a str,
    new_selector: &'a str,
    in_actor: bool,
    out: &'a mut Vec<Vec<SelectorSendSpan>>,
}

impl SelectorSpanVisitor<'_> {
    fn is_self_or_super(&self, kind: ReceiverKind) -> bool {
        match kind {
            ReceiverKind::SelfReceiver | ReceiverKind::SuperReceiver => true,
            ReceiverKind::SelfAfterReceiver => self.in_actor,
            ReceiverKind::ErlangFfi | ReceiverKind::Other => false,
        }
    }
}

impl SendVisitor for SelectorSpanVisitor<'_> {
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        _send_span: Span,
        receiver: &Expression,
        source: &str,
    ) {
        if self.is_self_or_super(receiver_kind(receiver, selector))
            && selector.name() == self.old_selector
            && let Some(spans) = selector_send_spans_for_match(
                selector,
                receiver.span().end(),
                source,
                self.new_selector,
            )
        {
            self.out.push(spans);
        }
    }

    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        msg_span: Span,
        cascade_receiver: &Expression,
        source: &str,
    ) {
        // A cascade message's span starts at its selector token.
        if self.is_self_or_super(cascade_receiver_kind(cascade_receiver))
            && selector.name() == self.old_selector
            && let Some(spans) =
                selector_send_spans_for_match(selector, msg_span.start(), source, self.new_selector)
        {
            self.out.push(spans);
        }
    }

    fn visit_named_message(
        &mut self,
        name: &str,
        span: Span,
        _receiver: &Expression,
        source: &str,
    ) {
        if self.is_self_or_super(ReceiverKind::SelfAfterReceiver)
            && name == self.old_selector
            && let Some(site) = symbol_rename_span(name, span, source, self.new_selector)
        {
            self.out.push(vec![site]);
        }
    }
}

/// The rewrite of the symbol `#old_selector` at `span` to `#new_selector`.
/// `None` for a symbol that is spelled otherwise (quoted), which is never
/// spliced blindly, and for a selector of another arity.
#[must_use]
pub fn symbol_rename_span(
    old_selector: &str,
    span: Span,
    source: &str,
    new_selector: &str,
) -> Option<SelectorSendSpan> {
    let as_written = source.get(span.start() as usize..span.end() as usize)?;
    let same_shape = old_selector.matches(':').count() == new_selector.matches(':').count();
    (same_shape && as_written.strip_prefix('#') == Some(old_selector)).then(|| SelectorSendSpan {
        span,
        new_text: format!("#{new_selector}"),
    })
}

/// Builds the per-occurrence rewrite spans for one matched self/super send
/// (already confirmed to have `selector.name() == old_selector`), per this
/// module's shape-specific rules — see [`find_selector_send_spans`]'s doc.
fn selector_send_spans_for_match(
    selector: &MessageSelector,
    selector_search_start: u32,
    source: &str,
    new_selector: &str,
) -> Option<Vec<SelectorSendSpan>> {
    match selector {
        MessageSelector::Keyword(parts) => {
            let new_parts = split_keyword_parts(new_selector);
            if new_parts.len() != parts.len() {
                // Arity mismatch: skip this occurrence, never panic (see
                // this function's own doc and `find_selector_send_spans`'s).
                return None;
            }
            Some(
                parts
                    .iter()
                    .zip(new_parts)
                    .map(|(part, new_text)| SelectorSendSpan {
                        span: part.span,
                        new_text,
                    })
                    .collect(),
            )
        }
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => {
            // Neither shape carries its own selector span from the parser
            // (unlike `Keyword`'s per-part spans) — re-lex from just after
            // the receiver and take the selector token. This is exact
            // even when a `//` comment sits between the receiver
            // and the selector (review finding on PR #3529: a prior
            // whitespace-only byte scan swallowed such a comment into the
            // splice span, silently deleting it on rewrite) — see
            // `selector_token_span_after`'s own doc for why re-lexing rather
            // than scanning bytes is exact here regardless of trivia.
            let span = selector_token_span_after(source, selector_search_start)?;
            Some(vec![SelectorSendSpan {
                span,
                new_text: new_selector.to_string(),
            }])
        }
    }
}

/// Resolve `class`'s `(old_selector, side)` method DEFINITION's own bare
/// selector-token span(s) within `source`, paired with the replacement text
/// for a rename to `new_selector` (ADR 0114 § `ChangeLog` schema's `sites[0]`
/// note) — the narrow-rewrite counterpart to
/// [`find_selector_send_spans`] for the definition site itself.
///
/// A method's own signature is not a self/super *send* — `MethodDefinition`
/// has no receiver at all — so it needs its own resolver rather than reusing
/// the send-walker above. The definition site MUST be a narrow
/// selector-token splice, never the whole method body: `emit_rewrite_change_
/// entry`/`rewrite_sites` treat a rewrite site's `new_text` as replacing
/// exactly the bytes at `span`, so passing the method's full text here would
/// corrupt its own parameter names/body on rewrite.
///
/// For a keyword selector, returns one [`SelectorSendSpan`] per
/// `KeywordPart` — each keyword token already carries its own exact span
/// from the parser, no text-scanning needed (mirrors
/// [`find_selector_send_spans`]'s keyword case exactly).
///
/// For unary/binary, [`MessageSelector::Unary`]/[`MessageSelector::Binary`]
/// carry only the selector's name, not a span, so this walks forward from
/// the definition's own AST span start (`MethodDefinition::span`, which the
/// parser sets to start at the first modifier token — `class`/`internal`/
/// `sealed` — or the selector token itself when there are no modifiers),
/// skipping exactly as many leading modifier identifier tokens as the
/// resolved definition's own `is_sealed`/`is_internal`/`is_class_method`
/// flags say are present, via a small re-lex of that prefix. This is exact
/// and immune to a doc comment or method body coincidentally repeating the
/// selector's own name as a substring: the doc comment lives entirely
/// before `MethodDefinition::span` (per `resolve_method_span`'s module doc),
/// and the body lives entirely after the selector token this walk stops at
/// — so, unlike `renameTo:`'s `word_occurrence_spans` regex approach (safe
/// there only because a bare class name can't appear as a modifier), no
/// text search of ambiguous scope is needed here at all.
///
/// Returns `Ok(vec![])` — never a panic — when the matched definition's
/// selector and `new_selector` have different keyword arities (mirrors
/// [`find_selector_send_spans`]'s "skip, don't panic" contract for the same
/// case).
///
/// # Errors
///
/// Returns the same [`SpanResolveError`] variants `resolve_method_span`
/// does: `ClassNotFound` when `class` does not appear in `source` at all,
/// `SelectorNotFound` when `class` exists but has no `(old_selector, side)`
/// definition, and `Ambiguous` when more than one definition matches. Returns
/// `InvalidSelector`, before resolving anything, when `new_selector` is not a
/// selector: it is spliced into source as the replacement text (BT-5728).
pub fn find_definition_selector_spans(
    source: &str,
    class: &str,
    old_selector: &str,
    new_selector: &str,
    side: MethodSide,
) -> Result<Vec<SelectorSendSpan>, SpanResolveError> {
    check_new_selector(new_selector)?;
    let tokens = lex_with_eof(source);
    let (module, _diags) = parse(tokens);
    let (class_seen, matches) = crate::source_analysis::method_span::find_matching_definitions(
        &module,
        class,
        old_selector,
        side,
    );

    let method = match matches.len() {
        0 if !class_seen => {
            return Err(SpanResolveError::ClassNotFound {
                class: class.to_string(),
            });
        }
        0 => {
            return Err(SpanResolveError::SelectorNotFound {
                class: class.to_string(),
                selector: old_selector.to_string(),
                side,
            });
        }
        1 => matches[0].method,
        count => {
            return Err(SpanResolveError::Ambiguous {
                class: class.to_string(),
                selector: old_selector.to_string(),
                side,
                count,
            });
        }
    };

    match &method.selector {
        MessageSelector::Keyword(parts) => {
            let new_parts = split_keyword_parts(new_selector);
            if new_parts.len() != parts.len() {
                return Ok(Vec::new());
            }
            Ok(parts
                .iter()
                .zip(new_parts)
                .map(|(part, new_text)| SelectorSendSpan {
                    span: part.span,
                    new_text,
                })
                .collect())
        }
        MessageSelector::Unary(_) | MessageSelector::Binary(_) => {
            let modifier_count = usize::from(method.is_sealed)
                + usize::from(method.is_internal)
                + usize::from(method.is_class_method);
            let start = method.span.start();
            let tail = &source[start as usize..];
            let tail_tokens = lex_with_eof(tail);
            match tail_tokens.get(modifier_count) {
                Some(token) => {
                    let tok_span = token.span();
                    let span = Span::new(start + tok_span.start(), start + tok_span.end());
                    Ok(vec![SelectorSendSpan {
                        span,
                        new_text: new_selector.to_string(),
                    }])
                }
                None => Ok(Vec::new()),
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Receiver-span extraction (ADR 0115 Phase 2)
// ---------------------------------------------------------------------------

/// One send/cascade-message hit discovered by [`collect_receiver_spans`]: the
/// selector name (identical to what [`push_send`] would record in a
/// [`SendHit`] at the same pre-order position — used by the corpus
/// conformance test to assert selector-sequence identity between the two
/// walks) and the receiver's file-absolute [`Span`] (used by codegen's
/// `TypeMap` join).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReceiverSpanHit {
    /// The selector name, exactly as [`SendHit::selector`] would record it.
    pub selector: String,
    /// File-absolute span of the message's receiver expression.
    pub span: Span,
}

/// Walks the original, already-parsed `&MethodDefinition` in the exact same
/// pre-order as [`find_all_sends_in_source`]'s reparsed walk, collecting the
/// **receiver span** of each send/cascade-message hit — file-absolute
/// coordinates, since this walks the real AST directly rather than a
/// re-unparsed synthetic copy.
///
/// Codegen (`gen_server/methods.rs::build_method_xref_entry`) joins this
/// function's output against `find_all_sends_in_source`'s `SendHit` stream
/// **by pre-order ordinal** (index `i` here pairs with `SendHit`s\[i\]) to
/// recover each send's receiver type from the type checker's `TypeMap`
/// (keyed by file-absolute span) — the coordinate-space join the ADR 0115
/// Phase 1 spike (`docs/internal/adr-0115-phase1-spike-findings.md` §1c/§1d)
/// identified as the real blocker, since `find_all_sends_in_source`'s
/// `SendHit`s carry no span into a re-unparsed copy's source.
///
/// Structural identity with [`find_all_sends_in_source`]'s walk is enforced
/// by the shared [`walk_expr`] implementation — both surfaces use the same
/// traversal, differing only in what the [`SendVisitor`] pushes at each
/// send site. `source_analysis::method_span_corpus_tests` asserts hit-count
/// and selector-sequence identity over the full stdlib+examples corpus.
///
/// Unlike `find_all_sends_in_source`, this needs no synthetic-class
/// wrapping, re-lex/re-parse, or coordinate translation: the input
/// `MethodDefinition` already carries file-absolute spans. Depends only on
/// `crate::ast`/`crate::source_analysis` — no `semantic_analysis` dependency
/// (this module's leaf position, ADR 0115 Constraint 3, is unchanged).
#[must_use]
pub fn collect_receiver_spans(method: &MethodDefinition) -> Vec<ReceiverSpanHit> {
    let mut hits = Vec::new();
    let mut visitor = ReceiverSpanVisitor { hits: &mut hits };
    for stmt in &method.body {
        walk_expr(&stmt.expression, "", &mut visitor);
    }
    hits
}

// ---------------------------------------------------------------------------
// Concrete visitor: ReceiverSpanHit collection
// ---------------------------------------------------------------------------

struct ReceiverSpanVisitor<'a> {
    hits: &'a mut Vec<ReceiverSpanHit>,
}

impl SendVisitor for ReceiverSpanVisitor<'_> {
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        _send_span: Span,
        receiver: &Expression,
        _source: &str,
    ) {
        self.hits.push(ReceiverSpanHit {
            selector: selector.name().to_string(),
            span: receiver.span(),
        });
    }

    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        _msg_span: Span,
        cascade_receiver: &Expression,
        _source: &str,
    ) {
        self.hits.push(ReceiverSpanHit {
            selector: selector.name().to_string(),
            span: crate::ast_walker::cascade_shared_receiver(cascade_receiver).span(),
        });
    }

    fn visit_named_message(
        &mut self,
        name: &str,
        _span: Span,
        receiver: &Expression,
        _source: &str,
    ) {
        self.hits.push(ReceiverSpanHit {
            selector: name.to_string(),
            span: receiver.span(),
        });
    }
}

// ---------------------------------------------------------------------------
// Self-send extraction (ADR 0127 §5)
// ---------------------------------------------------------------------------

/// One self-directed send discovered by [`collect_self_sends`]: the selector
/// name and the span of the send (the whole message send, or a cascade
/// message) that named it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SelfSendHit {
    /// The selector name, exactly as [`SendHit::selector`] would record it.
    pub selector: String,
    /// Span of the send (or cascade message) itself, for diagnostics.
    pub span: Span,
}

/// Walks `method`'s already-parsed body collecting every send whose receiver
/// is literally `self` — a cascade's later messages count too, since
/// [`cascade_receiver_kind`] resolves them against the cascade's shared
/// receiver, not just its first message.
///
/// Backs the trait-provision self-send check (ADR 0127 §5, BT-3589): each
/// provided method is type-checked once, in its protocol, with `self`
/// bounded by the protocol's required ∪ provided ∪ `Object`'s selectors, so
/// the check needs exactly the set this returns — not `super`, not any other
/// receiver kind, and (like [`collect_receiver_spans`]) no source text, since
/// self/super detection never depends on FFI-module resolution.
#[must_use]
pub fn collect_self_sends(method: &MethodDefinition) -> Vec<SelfSendHit> {
    let mut hits = Vec::new();
    let mut visitor = SelfSendVisitor { hits: &mut hits };
    for stmt in &method.body {
        walk_expr(&stmt.expression, "", &mut visitor);
    }
    hits
}

// ---------------------------------------------------------------------------
// Concrete visitor: SelfSendHit collection
// ---------------------------------------------------------------------------

struct SelfSendVisitor<'a> {
    hits: &'a mut Vec<SelfSendHit>,
}

impl SendVisitor for SelfSendVisitor<'_> {
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        send_span: Span,
        receiver: &Expression,
        _source: &str,
    ) {
        if matches!(
            self_or_super_kind(receiver),
            Some(ReceiverKind::SelfReceiver)
        ) {
            self.hits.push(SelfSendHit {
                selector: selector.name().to_string(),
                span: send_span,
            });
        }
    }

    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        msg_span: Span,
        cascade_receiver: &Expression,
        _source: &str,
    ) {
        if cascade_receiver_kind(cascade_receiver) == ReceiverKind::SelfReceiver {
            self.hits.push(SelfSendHit {
                selector: selector.name().to_string(),
                span: msg_span,
            });
        }
    }
}

// ---------------------------------------------------------------------------
// Class-reference extraction
// ---------------------------------------------------------------------------

/// A single class reference discovered while walking a method's AST.
///
/// Used by the xref codegen (ADR 0087 Phase 2) to bake per-method
/// `references` rows into `register_class/0`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ReferenceHit {
    /// The referenced class name (as written in source).
    pub class: String,
    /// 1-based line number within the input source where the reference appears.
    pub line: u32,
}

/// Find every class reference within `method_source`.
///
/// Walks the parsed AST for [`Expression::ClassReference`] nodes and the
/// class names mentioned in parameter / return / state type annotations,
/// emitting one [`ReferenceHit`] per mention. A class referenced multiple
/// times produces one entry per occurrence.
///
/// The input is wrapped in a synthetic
/// class header, walked, and line numbers are translated back to input-source
/// space (dropping any match inside the wrapper header).
///
/// Returns an empty vector if the source contains no references or cannot be
/// parsed at all.
#[must_use]
pub fn find_all_references_in_source(method_source: &str) -> Vec<ReferenceHit> {
    let ParsedMethodSource {
        wrapped, module, ..
    } = ParsedMethodSource::parse(method_source);

    class_references(&module)
        .into_iter()
        .map(|(class, span)| (class, span.line_number(&wrapped)))
        .filter(|&(_, line)| line > METHOD_SCOPE_PREFIX_LINES)
        .map(|(class, line)| ReferenceHit {
            class,
            line: line - METHOD_SCOPE_PREFIX_LINES,
        })
        .collect()
}

/// Every class that `class` names outside of its methods: in the types and
/// default values of its fields, on either side, and in the type arguments of
/// its superclass and its `uses:`. [`find_all_references_in_source`] has those
/// of a method.
#[must_use]
pub fn declaration_references(class: &ClassDefinition) -> Vec<String> {
    let mut hits = Vec::new();
    let used = class.uses.iter().flat_map(|used| &used.type_args);
    for annotation in class.superclass_type_args.iter().chain(used) {
        collect_all_type_refs(annotation, &mut hits);
    }
    for field in &class.state {
        if let Some(annotation) = &field.type_annotation {
            collect_all_type_refs(annotation, &mut hits);
        }
        if let Some(value) = &field.default_value {
            collect_all_references(value, &mut hits);
        }
    }
    hits.into_iter().map(|(class, _)| class).collect()
}

/// Every class that the protocols and type aliases of `module` name, also in
/// the methods that a protocol provides.
#[must_use]
pub fn shared_references(module: &Module) -> Vec<String> {
    let mut hits = Vec::new();
    for protocol in &module.protocols {
        for signature in protocol
            .method_signatures
            .iter()
            .chain(&protocol.class_method_signatures)
        {
            collect_signature(
                &signature.parameters,
                signature.return_type.as_ref(),
                &mut hits,
            );
        }
        for method in &protocol.provided_methods {
            collect_method(method, &mut hits);
        }
    }
    for alias in &module.type_aliases {
        collect_all_type_refs(&alias.annotation, &mut hits);
    }
    hits.into_iter().map(|(class, _)| class).collect()
}

fn collect_signature(
    parameters: &[ParameterDefinition],
    return_type: Option<&TypeAnnotation>,
    hits: &mut Vec<(String, Span)>,
) {
    for annotation in parameters
        .iter()
        .filter_map(|param| param.type_annotation.as_ref())
        .chain(return_type)
    {
        collect_all_type_refs(annotation, hits);
    }
}

fn collect_method(method: &MethodDefinition, hits: &mut Vec<(String, Span)>) {
    collect_signature(&method.parameters, method.return_type.as_ref(), hits);
    for stmt in &method.body {
        collect_all_references(&stmt.expression, hits);
    }
}

/// Every class name written in the methods and expressions of `module`, with
/// its span.
fn class_references(module: &Module) -> Vec<(String, Span)> {
    let mut hits: Vec<(String, Span)> = Vec::new();

    // Hit order is part of the result: inline methods, then the module's own
    // expressions, then standalone definitions.
    for class in &module.classes {
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            collect_method(method, &mut hits);
        }
    }
    for stmt in &module.expressions {
        collect_all_references(&stmt.expression, &mut hits);
    }
    for smd in &module.method_definitions {
        collect_method(&smd.method, &mut hits);
    }
    hits
}

/// Collects every class reference in `expr` — expression-position
/// `ClassReference`s, the class names in `match:` arm and destructuring
/// patterns, and those in the types of locals and block parameters — walking
/// with the shared [`crate::ast_walker::walk_expression_and_patterns`]. Hits
/// within one call are left in source order.
fn collect_all_references(expr: &Expression, hits: &mut Vec<(String, Span)>) {
    let first_new = hits.len();
    crate::ast_walker::walk_expression_and_patterns(expr, &mut |node| match node {
        // The name alone: the span of `json@Parser` starts at its package.
        WalkNode::Expr(Expression::ClassReference { name, .. }) => {
            hits.push((name.name.to_string(), name.span));
        }
        WalkNode::Pattern(Pattern::Constructor { class, .. } | Pattern::Type { class, .. }) => {
            hits.push((class.name.to_string(), class.span));
        }
        WalkNode::Expr(expr) => {
            crate::ast_walker::for_each_expr_type_annotation(expr, &mut |ann| {
                collect_all_type_refs(ann, hits);
            });
        }
        WalkNode::Pattern(_) => {}
    });
    hits[first_new..].sort_by_key(|hit| hit.1.start());
}

/// Visits every class-reference [`Identifier`] in a [`TypeAnnotation`] tree,
/// calling `f` on each one in depth-first order.
///
/// Both [`collect_type_annotation_class_names`] and `collect_all_type_refs`
/// delegate here. `Singleton` / `Self` / `Self class` annotations carry no
/// class reference and are skipped.
pub(crate) fn for_each_type_annotation_class_ref<'a>(
    annotation: &'a TypeAnnotation,
    f: &mut impl FnMut(&'a Identifier),
) {
    match annotation {
        TypeAnnotation::Simple(id) => f(id),
        TypeAnnotation::Generic {
            base, parameters, ..
        } => {
            f(base);
            for param in parameters {
                for_each_type_annotation_class_ref(param, f);
            }
        }
        TypeAnnotation::Union { types, .. }
        | TypeAnnotation::SelfApplied {
            arguments: types, ..
        } => {
            for ty in types {
                for_each_type_annotation_class_ref(ty, f);
            }
        }
        TypeAnnotation::Difference { base, excluded, .. } => {
            for_each_type_annotation_class_ref(base, f);
            for_each_type_annotation_class_ref(excluded, f);
        }
        TypeAnnotation::Intersection { left, right, .. } => {
            for_each_type_annotation_class_ref(left, f);
            for_each_type_annotation_class_ref(right, f);
        }
        TypeAnnotation::ClassOf { class_name, .. } => f(class_name),
        TypeAnnotation::Shape { fields, .. } => {
            for field in fields {
                for_each_type_annotation_class_ref(&field.value, f);
            }
        }
        TypeAnnotation::Singleton { .. }
        | TypeAnnotation::SelfType { .. }
        | TypeAnnotation::SelfClass { .. } => {}
    }
}

/// Collects the class names referenced by a type annotation into `out`.
///
/// Used by `beamtalk-codegen`'s synthetic accessor emission (ADR 0087 Phase 6)
/// so it can report the same referenced class names a hand-written accessor
/// with the same type signature would, without needing the raw source text.
/// `Singleton` / `Self` / `Self class` annotations carry no class reference
/// and are skipped.
///
/// This is `pub`, not `pub(crate)`: `beamtalk-codegen` lives in its own crate.
pub fn collect_type_annotation_class_names(annotation: &TypeAnnotation, out: &mut Vec<String>) {
    for_each_type_annotation_class_ref(annotation, &mut |id| out.push(id.name.to_string()));
}

fn collect_all_type_refs(annotation: &TypeAnnotation, hits: &mut Vec<(String, Span)>) {
    for_each_type_annotation_class_ref(annotation, &mut |id| {
        hits.push((id.name.to_string(), id.span));
    });
}

// ---------------------------------------------------------------------------
// Names a reader can follow (ADR 0169 Decision 7)
// ---------------------------------------------------------------------------

/// What a [`NameHit`] names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NameKind {
    /// A class: in an expression, a pattern or a type annotation.
    Class,
    /// The selector of a message send.
    Selector,
}

/// A place in a method's source that names a class or a sent selector.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct NameHit {
    /// Where the name is written, as byte offsets into the source.
    pub span: Span,
    /// What it names.
    pub kind: NameKind,
    /// The class, or the whole selector: each part of a keyword send names
    /// the full selector (`at:put:`).
    pub name: String,
}

/// Every place in `method_source` that names a class or a sent selector, in
/// source order and without overlap.
///
/// What an editor shows as links. A call into Erlang is left out: what follows
/// `Erlang lists` is a function, not a selector. Returns what could be read when
/// the source does not parse as a whole.
#[must_use]
pub fn find_names_in_source(method_source: &str) -> Vec<NameHit> {
    let ParsedMethodSource {
        wrapped, module, ..
    } = ParsedMethodSource::parse(method_source);

    let mut hits: Vec<NameHit> = class_references(&module)
        .into_iter()
        .map(|(name, span)| NameHit {
            span,
            kind: NameKind::Class,
            name,
        })
        .collect();
    crate::ast_walker::for_each_expr_seq(&module, |seq| {
        for stmt in seq {
            walk_expr(
                &stmt.expression,
                &wrapped,
                &mut SentNameVisitor { hits: &mut hits },
            );
        }
    });

    // The wrapper's own names, and any span that is not the name's own text.
    hits.retain(|hit| {
        ParsedMethodSource::input_offset(hit.span.start()).is_some()
            && wrapped
                .get(hit.span.start() as usize..hit.span.end() as usize)
                .is_some_and(|text| match hit.kind {
                    NameKind::Class => text == hit.name,
                    NameKind::Selector => hit.name.contains(text),
                })
    });
    hits.sort_by_key(|hit| hit.span.start());
    hits.dedup_by_key(|hit| hit.span.start());
    for hit in &mut hits {
        hit.span = ParsedMethodSource::input_span(hit.span);
    }
    hits
}

struct SentNameVisitor<'a> {
    hits: &'a mut Vec<NameHit>,
}

impl SentNameVisitor<'_> {
    fn push(&mut self, selector: &MessageSelector, search_start: u32, source: &str) {
        let name = selector.name();
        for sent in
            selector_send_spans_for_match(selector, search_start, source, &name).unwrap_or_default()
        {
            self.hits.push(NameHit {
                span: sent.span,
                kind: NameKind::Selector,
                name: name.to_string(),
            });
        }
    }
}

impl SendVisitor for SentNameVisitor<'_> {
    fn visit_send(
        &mut self,
        selector: &MessageSelector,
        _send_span: Span,
        receiver: &Expression,
        source: &str,
    ) {
        if receiver_kind(receiver, selector) != ReceiverKind::ErlangFfi {
            self.push(selector, receiver.span().end(), source);
        }
    }

    fn visit_cascade_message(
        &mut self,
        selector: &MessageSelector,
        msg_span: Span,
        cascade_receiver: &Expression,
        source: &str,
    ) {
        if cascade_receiver_kind(cascade_receiver) != ReceiverKind::ErlangFfi {
            self.push(selector, msg_span.start(), source);
        }
    }
}

// ---------------------------------------------------------------------------
// Selector-send / definition span tests (ADR 0114)
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use crate::method_source_parse::METHOD_SCOPE_CLASS;

    fn slice(source: &str, span: Span) -> &str {
        &source[span.start() as usize..span.end() as usize]
    }

    /// A piped send's selector is the name after `|>`, not `|>` itself.
    #[test]
    fn a_piped_self_send_is_rewritten_at_its_selector() {
        let source = "go => self |> foo";
        let spans = find_selector_send_spans(source, "foo", "bar", false).unwrap();
        assert_eq!(slice(source, spans[0][0].span), "foo");
    }

    // ---- find_names_in_source ----

    fn names(source: &str) -> Vec<(&str, NameKind, String)> {
        find_names_in_source(source)
            .into_iter()
            .map(|hit| (slice(source, hit.span), hit.kind, hit.name))
            .collect()
    }

    #[test]
    fn names_are_classes_and_sent_selectors_in_source_order() {
        use NameKind::{Class, Selector};
        let owned = |list: &[(&'static str, NameKind, &str)]| {
            list.iter()
                .map(|&(text, kind, name)| (text, kind, name.to_string()))
                .collect::<Vec<_>>()
        };
        assert_eq!(
            names("add: n :: Integer -> Array(Point) => n + (Set new at: 1 put: self size)"),
            owned(&[
                ("Integer", Class, "Integer"),
                ("Array", Class, "Array"),
                ("Point", Class, "Point"),
                ("+", Selector, "+"),
                ("Set", Class, "Set"),
                ("new", Selector, "new"),
                ("at:", Selector, "at:put:"),
                ("put:", Selector, "at:put:"),
                ("size", Selector, "size"),
            ])
        );
    }

    #[test]
    fn names_inside_strings_cascades_and_pipelines_are_found() {
        let texts = |source: &'static str| {
            names(source)
                .into_iter()
                .map(|(text, ..)| text)
                .collect::<Vec<_>>()
        };
        assert_eq!(texts("m => \"é {self size} {x foo}\""), ["size", "foo"]);
        assert_eq!(texts("m => x foo; bar: 1; baz"), ["foo", "bar:", "baz"]);
        assert_eq!(texts("m => x |> foo |> bar: 1"), ["foo", "bar:"]);
    }

    #[test]
    fn a_class_named_with_its_package_is_found_by_its_own_name() {
        assert_eq!(
            names("m => json@Parser new"),
            [
                ("Parser", NameKind::Class, "Parser".to_string()),
                ("new", NameKind::Selector, "new".to_string()),
            ]
        );
    }

    #[test]
    fn names_leave_out_erlang_calls_and_the_methods_own_name() {
        assert_eq!(
            names("rev: xs => (Erlang lists) reverse: xs"),
            [("Erlang", NameKind::Class, "Erlang".to_string())]
        );
    }

    #[test]
    fn names_of_a_method_that_does_not_parse_are_still_in_range() {
        for source in ["", ")@!", "m => (x foo", "m => \"{x foo", "m => x foo: "] {
            for hit in find_names_in_source(source) {
                assert!(
                    source
                        .get(hit.span.start() as usize..hit.span.end() as usize)
                        .is_some()
                );
            }
        }
    }

    // ---- find_all_sends_in_source ----

    /// BT-4059: a redundant operand paren changes no send's receiver kind or
    /// line; `(super) foo` is an ordinary send to `super`'s value.
    #[test]
    fn sends_are_paren_transparent() {
        let kinds = |src: &str| {
            find_all_sends_in_source(src)
                .into_iter()
                .map(|hit| (hit.selector, hit.line, hit.receiver))
                .collect::<Vec<_>>()
        };
        assert_eq!(
            kinds("m =>\n  ((self)) foo: (1)\n  (Erlang lists) reverse: (#(1))"),
            kinds("m =>\n  self foo: 1\n  Erlang lists reverse: #(1)")
        );
        assert_eq!(kinds("m => (self) foo")[0].2, ReceiverKind::SelfReceiver);
        assert_eq!(kinds("m => (super) foo")[0].2, ReceiverKind::Other);
    }

    /// BT-4313: the unary loops the normalising pass canonicalises are indexed
    /// under the selector as written, not their keyword form.
    #[test]
    fn unary_loop_sends_keep_their_written_selector() {
        let selectors = |src: &str| {
            find_all_sends_in_source(src)
                .into_iter()
                .map(|hit| hit.selector)
                .collect::<Vec<_>>()
        };
        assert_eq!(
            selectors("m => [x foo] whileTrue. [y] whileFalse. [z] whileTrue: []"),
            ["whileTrue", "foo", "whileFalse", "whileTrue:"]
        );
    }

    /// ADR 0172 §2: a rename takes `(self after: ms) look` along in an actor only.
    #[test]
    fn a_send_to_self_after_counts_in_an_actor_only() {
        let src = "go => (self after: 5) look. self after: 5 |> look. (worker after: 5) look. \
                   (self other: 5) look. self ask: (self.agent look) then: #heard:";
        let spans = |in_actor| find_selector_send_spans(src, "look", "peek", in_actor).unwrap();
        assert_eq!(spans(false).len(), 0);
        assert_eq!(spans(true).len(), 2);
        for occurrence in spans(true) {
            let span = occurrence[0].span;
            assert_eq!(&src[span.start() as usize..span.end() as usize], "look");
        }
        let kinds: Vec<_> = find_all_sends_in_source(src)
            .into_iter()
            .filter(|hit| hit.selector == "look")
            .map(|hit| hit.receiver)
            .collect();
        assert_eq!(
            kinds,
            [
                ReceiverKind::SelfAfterReceiver,
                ReceiverKind::SelfAfterReceiver,
                ReceiverKind::Other,
                ReceiverKind::Other,
                ReceiverKind::Other,
            ]
        );
    }

    /// ADR 0172 §3: the symbol in `self watch: job then: #ended:reason:` is a send
    /// to `self` in an actor, also in a later message of a cascade.
    #[test]
    fn the_method_named_in_a_watch_counts_as_a_send() {
        let src = "go => self watch: a then: #ended:why:. self foo; watch: b then: (#ended:why:). \
                   other watch: a then: #ended:why:. self watch: a then: #'ended:why:'. \
                   self tell: #ended:why:";
        let named: Vec<_> = find_all_sends_in_source(src)
            .into_iter()
            .filter(|hit| hit.selector == "ended:why:")
            .map(|hit| hit.receiver)
            .collect();
        assert_eq!(named, [ReceiverKind::SelfAfterReceiver; 3]);
        let spans = |new, in_actor| {
            find_selector_send_spans(src, "ended:why:", new, in_actor)
                .unwrap()
                .into_iter()
                .flatten()
                .map(|site| {
                    (
                        &src[site.span.start() as usize..site.span.end() as usize],
                        site.new_text,
                    )
                })
                .collect::<Vec<_>>()
        };
        assert_eq!(spans("done:reason:", false), vec![]);
        // The quoted one is left alone, as any symbol that is spelled otherwise.
        assert_eq!(
            spans("done:reason:", true),
            vec![("#ended:why:", "#done:reason:".to_string()); 2]
        );
    }

    // ---- find_selector_send_spans ----

    /// BT-6332: a cascade's second and later messages are sends too; renaming
    /// the selector must rewrite every one, not just the folded first message.
    #[test]
    fn cascade_later_self_sends_are_found() {
        let src = "run => self oldSel; oldSel; oldSel";
        let occurrences =
            find_selector_send_spans(src, "oldSel", "newSel", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 3, "got {occurrences:?}");
        let starts: Vec<u32> = occurrences.iter().map(|o| o[0].span.start()).collect();
        let mut sorted = starts.clone();
        sorted.sort_unstable();
        sorted.dedup();
        assert_eq!(sorted.len(), 3, "three distinct sites: {starts:?}");
        for o in &occurrences {
            assert_eq!(slice(src, o[0].span), "oldSel");
            assert_eq!(o[0].new_text, "newSel");
        }
    }

    #[test]
    fn cascade_later_keyword_and_binary_self_sends_are_found() {
        let src = "run => self foo; at: 1 put: 2; at: 3 put: 4";
        let occurrences = find_selector_send_spans(src, "at:put:", "set:to:", false)
            .expect("a valid new selector");
        assert_eq!(occurrences.len(), 2, "got {occurrences:?}");
        for o in &occurrences {
            assert_eq!(o.len(), 2);
            assert_eq!(slice(src, o[0].span), "at:");
            assert_eq!(slice(src, o[1].span), "put:");
        }
        let src = "run => self foo; + 1";
        let occurrences =
            find_selector_send_spans(src, "+", "plus", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        assert_eq!(slice(src, occurrences[0][0].span), "+");
    }

    /// BT-6332: a cascade on a non-self receiver is not a self send.
    #[test]
    fn cascade_later_non_self_sends_are_not_renamed() {
        let src = "run => x foo; oldSel";
        let occurrences =
            find_selector_send_spans(src, "oldSel", "newSel", false).expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    /// BT-6332: a class named in a destructuring pattern is a reference.
    #[test]
    fn destructuring_pattern_class_is_a_reference() {
        let src = "run =>\n  {a :: Integer, _} := self pair\n  a";
        let hits = find_all_references_in_source(src);
        assert!(
            hits.iter().any(|h| h.class == "Integer" && h.line == 2),
            "got {hits:?}"
        );
    }

    #[test]
    fn unary_self_send_is_found() {
        let src = "increment => self bump";
        let occurrences =
            find_selector_send_spans(src, "bump", "increase", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        assert_eq!(occurrences[0].len(), 1);
        let hit = &occurrences[0][0];
        assert_eq!(slice(src, hit.span), "bump");
        assert_eq!(hit.new_text, "increase");
    }

    #[test]
    fn unary_super_send_is_found() {
        let src = "increment => super bump";
        let occurrences =
            find_selector_send_spans(src, "bump", "increase", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        let hit = &occurrences[0][0];
        assert_eq!(slice(src, hit.span), "bump");
        assert_eq!(hit.new_text, "increase");
    }

    #[test]
    fn binary_self_send_is_found() {
        let src = "combine: n => self + n";
        let occurrences =
            find_selector_send_spans(src, "+", "plus", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        let hit = &occurrences[0][0];
        assert_eq!(slice(src, hit.span), "+");
        assert_eq!(hit.new_text, "plus");
    }

    #[test]
    fn keyword_self_send_with_multiple_parts_is_found() {
        let src = "store: k value: v => self at: k put: v";
        let occurrences = find_selector_send_spans(src, "at:put:", "setAt:to:", false)
            .expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        let spans = &occurrences[0];
        assert_eq!(spans.len(), 2);
        assert_eq!(slice(src, spans[0].span), "at:");
        assert_eq!(spans[0].new_text, "setAt:");
        assert_eq!(slice(src, spans[1].span), "put:");
        assert_eq!(spans[1].new_text, "to:");
    }

    #[test]
    fn other_receiver_send_is_not_matched() {
        // `anObject increment` — same selector name, but not a self/super
        // send, so this resolver (deliberately) never finds it; the caller's
        // xref-driven cross-hierarchy check is what routes this to
        // `candidate_sites` instead.
        let src = "run: anObject => anObject increment";
        let occurrences = find_selector_send_spans(src, "increment", "bump", false)
            .expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn different_selector_on_self_is_not_matched() {
        let src = "run => self decrement";
        let occurrences = find_selector_send_spans(src, "increment", "bump", false)
            .expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn two_occurrences_of_same_self_send_are_both_found() {
        let src = "run => self bump. self bump";
        let occurrences =
            find_selector_send_spans(src, "bump", "increase", false).expect("a valid new selector");
        assert_eq!(occurrences.len(), 2, "got {occurrences:?}");
        for occurrence in &occurrences {
            assert_eq!(occurrence.len(), 1);
            assert_eq!(slice(src, occurrence[0].span), "bump");
            assert_eq!(occurrence[0].new_text, "increase");
        }
    }

    #[test]
    fn mismatched_keyword_arity_returns_no_spans_for_that_occurrence() {
        let src = "store: k value: v => self at: k put: v";
        // `setAt:` has one keyword part; `at:put:` has two — arity mismatch,
        // skipped rather than panicking.
        let occurrences = find_selector_send_spans(src, "at:put:", "setAt:", false)
            .expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn unparseable_source_returns_empty() {
        let occurrences =
            find_selector_send_spans(")@!", "foo", "bar", false).expect("a valid new selector");
        assert!(occurrences.is_empty());
    }

    // ---- BT-5728: the replacement selector is never source ----

    /// Text that, spliced as a unary definition's new selector, would close the
    /// method and add another one.
    const INJECTED_SELECTOR: &str = "hi => 1.\n  evil => 2\n  greet2";

    #[test]
    fn definition_spans_refuse_a_new_selector_that_is_not_a_selector() {
        let src = "Object subclass: Counter\n  greet => 1\n";
        for bad in [INJECTED_SELECTOR, "a b", "", "x.y", "+a"] {
            let err =
                find_definition_selector_spans(src, "Counter", "greet", bad, MethodSide::Instance)
                    .expect_err("an invalid new selector is refused");
            assert!(
                matches!(&err, SpanResolveError::InvalidSelector { selector, .. } if selector == bad),
                "{bad:?}: {err:?}"
            );
        }
    }

    #[test]
    fn definition_spans_refuse_an_injected_binary_rename() {
        let src = "Object subclass: Vec\n  + other => self\n";
        let err =
            find_definition_selector_spans(src, "Vec", "+", "- x. evil", MethodSide::Instance)
                .expect_err("refused");
        assert!(matches!(err, SpanResolveError::InvalidSelector { .. }));
    }

    #[test]
    fn definition_spans_refuse_a_new_selector_that_is_not_one_selector() {
        let src = "Object subclass: Counter\n  greet => 1\n  + other => self\n";
        for (old, new) in [
            ("greet", "a:b"),
            ("greet", "1abc"),
            ("greet", ":run"),
            ("+", "+a"),
        ] {
            let err =
                find_definition_selector_spans(src, "Counter", old, new, MethodSide::Instance)
                    .expect_err("not one selector is refused");
            assert!(
                matches!(err, SpanResolveError::InvalidSelector { .. }),
                "{old} -> {new}: {err:?}"
            );
        }
        // The lexer's own binary selectors are selectors.
        let spans =
            find_definition_selector_spans(src, "Counter", "+", "=:=", MethodSide::Instance)
                .expect("resolves");
        assert_eq!(spans.len(), 1);
        assert_eq!(spans[0].new_text, "=:=");
    }

    #[test]
    fn send_spans_refuse_a_new_selector_that_is_not_one_selector() {
        let src = "greet\n  ^self hello";
        let err = find_selector_send_spans(src, "hello", "a:b", false).expect_err("refused");
        assert!(matches!(err, SpanResolveError::InvalidSelector { .. }));
    }

    #[test]
    fn validate_rename_selector_is_the_resolvers_rule() {
        for good in ["greet", "at:put:", "+", "=:=", "value:", ">>", "->"] {
            assert!(validate_rename_selector(good).is_ok(), "{good}");
        }
        for bad in [
            INJECTED_SELECTOR,
            "",
            "a b",
            "x.y",
            "a:b",
            "1abc",
            ":run",
            "+a",
            "=>",
            "<<",
            "|>",
        ] {
            assert!(validate_rename_selector(bad).is_err(), "{bad:?}");
        }
    }

    #[test]
    fn send_spans_refuse_a_new_selector_that_is_not_a_selector() {
        let src = "greet\n  ^self hello";
        let err = find_selector_send_spans(src, "hello", INJECTED_SELECTOR, false)
            .expect_err("an invalid new selector is refused");
        assert!(matches!(err, SpanResolveError::InvalidSelector { .. }));
    }

    // ---- find_definition_selector_spans ----

    #[test]
    fn definition_unary_selector_span_is_found() {
        let src = "Object subclass: Counter\n  increment => self.value := self.value + 1\n";
        let spans = find_definition_selector_spans(
            src,
            "Counter",
            "increment",
            "bump",
            MethodSide::Instance,
        )
        .expect("resolves");
        assert_eq!(spans.len(), 1);
        assert_eq!(slice(src, spans[0].span), "increment");
        assert_eq!(spans[0].new_text, "bump");
    }

    #[test]
    fn definition_binary_selector_span_is_found() {
        let src = "Object subclass: Vec\n  + other => self\n";
        let spans = find_definition_selector_spans(src, "Vec", "+", "plus", MethodSide::Instance)
            .expect("resolves");
        assert_eq!(spans.len(), 1);
        assert_eq!(slice(src, spans[0].span), "+");
        assert_eq!(spans[0].new_text, "plus");
    }

    #[test]
    fn definition_keyword_selector_spans_are_found() {
        let src = "Object subclass: D\n  at: k put: v => self\n";
        let spans =
            find_definition_selector_spans(src, "D", "at:put:", "setAt:to:", MethodSide::Instance)
                .expect("resolves");
        assert_eq!(spans.len(), 2);
        assert_eq!(slice(src, spans[0].span), "at:");
        assert_eq!(spans[0].new_text, "setAt:");
        assert_eq!(slice(src, spans[1].span), "put:");
        assert_eq!(spans[1].new_text, "to:");
    }

    #[test]
    fn definition_keyword_selector_span_skips_class_sealed_modifiers() {
        let src = "Object subclass: Counter\n  class sealed new: name => self\n";
        let spans =
            find_definition_selector_spans(src, "Counter", "new:", "make:", MethodSide::Class)
                .expect("resolves");
        assert_eq!(spans.len(), 1);
        assert_eq!(slice(src, spans[0].span), "new:");
        assert_eq!(spans[0].new_text, "make:");
    }

    #[test]
    fn definition_unary_selector_span_skips_class_sealed_modifiers() {
        // Real stdlib shape (`actor.bt`'s `class sealed spawn`): the bare
        // selector token has no dedicated AST span, so this exercises the
        // modifier-skipping re-lex.
        let src = "Object subclass: Counter\n  class sealed reset => self\n";
        let spans =
            find_definition_selector_spans(src, "Counter", "reset", "clear", MethodSide::Class)
                .expect("resolves");
        assert_eq!(spans.len(), 1);
        assert_eq!(slice(src, spans[0].span), "reset");
        assert_eq!(spans[0].new_text, "clear");
    }

    #[test]
    fn definition_selector_not_found_is_structured_error() {
        let src = "Object subclass: Counter\n  increment => self\n";
        let err =
            find_definition_selector_spans(src, "Counter", "missing", "x", MethodSide::Instance)
                .expect_err("missing selector");
        assert!(matches!(err, SpanResolveError::SelectorNotFound { .. }));
    }

    #[test]
    fn definition_class_not_found_is_structured_error() {
        let src = "Object subclass: Counter\n  increment => self\n";
        let err =
            find_definition_selector_spans(src, "NoSuch", "increment", "x", MethodSide::Instance)
                .expect_err("missing class");
        assert!(matches!(err, SpanResolveError::ClassNotFound { .. }));
    }

    #[test]
    fn definition_mismatched_keyword_arity_returns_empty() {
        let src = "Object subclass: D\n  at: k put: v => self\n";
        let spans =
            find_definition_selector_spans(src, "D", "at:put:", "setAt:", MethodSide::Instance)
                .expect("resolves");
        assert!(spans.is_empty(), "got {spans:?}");
    }

    // ---- find_all_references_in_source ----
    //
    // Moved from the deleted `references_to_query` (BT-6396): the filtered
    // query is gone, but the walker it wrapped still bakes the xref `references`
    // rows, so its cases are pinned here through a class filter.

    /// Line numbers (sorted) of the references to `class` in `src`.
    fn refs_to(src: &str, class: &str) -> Vec<u32> {
        let mut lines: Vec<u32> = find_all_references_in_source(src)
            .into_iter()
            .filter(|h| h.class == class)
            .map(|h| h.line)
            .collect();
        lines.sort_unstable();
        lines
    }

    // BT-4908: one table for the `find_references_to_in_source` cases.
    // Rows are `(name, source, class, expected lines)`.
    const CASES: &[(&str, &str, &str, &[u32])] = &[
        // `Integer new` — the receiver is a ClassReference.
        (
            "finds_class_reference_in_send",
            "make => Integer new",
            "Integer",
            &[1],
        ),
        (
            "finds_class_reference_as_argument",
            "check: x => x isKindOf: Counter",
            "Counter",
            &[1],
        ),
        (
            "finds_multiple_references_in_one_method",
            "buildPair =>\n  a := Counter new\n  b := Counter new\n  Counter reset",
            "Counter",
            &[2, 3, 4],
        ),
        (
            "finds_reference_inside_block",
            "spawn =>\n  [:x | Counter new value: x] value: 42",
            "Counter",
            &[2],
        ),
        // Counter appears once on line 3 (the cascade's first show: argument).
        // Transcript on line 2 is a different class.
        (
            "finds_reference_in_cascade_argument",
            "log =>\n  Transcript\n    show: Counter new printString;\n    show: \"!\"",
            "Counter",
            &[3],
        ),
        (
            "finds_reference_in_list_literal",
            "classes => #(Integer, Float, String)",
            "Float",
            &[1],
        ),
        (
            "finds_reference_in_map_literal",
            "kinds => #{#int => Integer, #str => String}",
            "String",
            &[1],
        ),
        (
            "returns_empty_when_no_references",
            "greet => self name",
            "Counter",
            &[],
        ),
        (
            "handles_unparseable_source_without_panicking",
            ")@!",
            "Counter",
            &[],
        ),
        // A local variable named `counter` is parsed as an Identifier, not a
        // ClassReference, so it must not match a query for `Counter`.
        (
            "does_not_match_lowercase_identifier_of_same_name",
            "use => counter := 1\n  counter + 1",
            "counter",
            &[],
        ),
        // Counter appears twice on line 1: once in the return type, once in
        // the body. Both should be reported.
        (
            "finds_reference_in_return_type_annotation",
            "make -> Counter => Counter new",
            "Counter",
            &[1, 1],
        ),
        (
            "finds_reference_in_parameter_type_annotation",
            "use: x :: Counter -> Integer =>\n  x value",
            "Counter",
            &[1],
        ),
        (
            "finds_reference_in_generic_type_parameter",
            "items -> List(Counter) =>\n  List new",
            "Counter",
            &[1],
        ),
        // Querying for the synthetic wrapper class name must return nothing —
        // the wrapper is an implementation detail, not a real reference.
        (
            "does_not_match_synthetic_wrapper_class",
            "noop => self",
            METHOD_SCOPE_CLASS,
            &[],
        ),
        (
            "finds_reference_with_leading_doc_comment",
            "/// Builds an Integer.\nmake => Integer new",
            "Integer",
            &[2],
        ),
        // The only mention of `Result` is inside a match-arm constructor
        // pattern. Without walking patterns this would be missed.
        (
            "finds_reference_in_match_arm_pattern",
            "classify: x =>\n  x match: [\n    Result ok: v -> v;\n    _ -> nil]",
            "Result",
            &[3],
        ),
        // The synthetic wrapper begins with `Object subclass: __Synthetic...`.
        // `Object` is part of the class definition header (not a method body),
        // so it must not contribute a false-positive reference when the caller
        // queries for `Object`.
        (
            "does_not_match_object_in_synthetic_header",
            "noop => self",
            "Object",
            &[],
        ),
        (
            "finds_reference_in_destructure_assignment",
            "make =>\n  {a, b} := Counter new",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_early_return",
            "get: flag =>\n  flag ifTrue: [^ Counter new]\n  nil",
            "Counter",
            &[2],
        ),
        // The FieldAccess branch recurses into the receiver; Counter is found
        // in a later statement on the same method body walk.
        (
            "walks_through_field_access_to_find_reference",
            "get =>\n  x := self.count\n  Counter new",
            "Counter",
            &[3],
        ),
        (
            "finds_reference_in_match_arm_guard",
            "classify: x =>\n  x match: [\n    v when: [v isKindOf: Counter] -> true;\n    _ -> false]",
            "Counter",
            &[3],
        ),
        (
            "finds_reference_in_string_interpolation",
            "describe =>\n  \"count: {Counter new}\"",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_binary_construction",
            "encode =>\n  <<(Counter new):8>>",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_list_literal_tail",
            "cons =>\n  #(1 | Counter new)",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_array_literal",
            "arr =>\n  #[Counter new, 1]",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_tuple_literal",
            "tup =>\n  {Counter new, 1}",
            "Counter",
            &[2],
        ),
        // Pattern::Tuple containing a Constructor pattern referencing Result.
        (
            "finds_reference_in_match_pattern_tuple",
            "classify: x =>\n  x match: [\n    {Result ok: v, 1} -> v;\n    _ -> nil]",
            "Result",
            &[3],
        ),
        // Pattern::Array containing a Constructor pattern referencing Result.
        (
            "finds_reference_in_match_pattern_array",
            "classify: x =>\n  x match: [\n    #[Result ok: v] -> v;\n    _ -> nil]",
            "Result",
            &[3],
        ),
        // Pattern::Map branch is exercised; Counter is found in the match value.
        (
            "walks_through_map_pattern_finds_reference_in_value",
            "classify =>\n  (Counter new) match: [\n    #{#key => v} -> v;\n    _ -> nil]",
            "Counter",
            &[2],
        ),
        // Pattern::Binary branch is exercised; Counter is found in the match value.
        (
            "walks_through_binary_pattern_finds_reference_in_value",
            "classify =>\n  (Counter new) match: [\n    <<_:8>> -> nil;\n    _ -> nil]",
            "Counter",
            &[2],
        ),
        // Pattern::Type carries a class name and is reported when it matches.
        (
            "finds_reference_in_match_pattern_type",
            "classify: x =>\n  x match: [\n    v :: Counter -> v;\n    _ -> nil]",
            "Counter",
            &[3],
        ),
        // BT-5284: an annotated destructuring element names a class too.
        (
            "finds_reference_in_destructure_type_pattern",
            "classify: x =>\n  {_, v :: Counter} := x\n  v",
            "Counter",
            &[2],
        ),
        (
            "finds_reference_in_union_type_annotation",
            "use: x :: Counter | Integer -> Boolean =>\n  true",
            "Counter",
            &[1],
        ),
        // The existing generic-parameter test covers `List(Counter)`.
        // This test covers the base (`Counter`) in `Counter(Integer)`.
        (
            "finds_reference_in_generic_base_type_annotation",
            "use: x :: Counter(Integer) -> Boolean =>\n  true",
            "Counter",
            &[1],
        ),
        (
            "finds_reference_in_difference_type_annotation",
            "use: x :: Counter \\ Integer -> Boolean =>\n  true",
            "Counter",
            &[1],
        ),
        (
            "finds_reference_in_intersection_type_annotation",
            "use: x :: Counter & Integer -> Boolean =>\n  true",
            "Counter",
            &[1],
        ),
        (
            "finds_reference_in_class_of_type_annotation",
            "use: cls :: Counter class -> Boolean =>\n  true",
            "Counter",
            &[1],
        ),
        // `Counter >> selector` — the walker processes param types, return
        // type, and body; Counter appears in param type (line 1), return type
        // (line 1), and the body (line 2).
        (
            "finds_reference_in_standalone_method_definition",
            "Counter >> increment: x :: Counter -> Counter =>\n  Counter new",
            "Counter",
            &[1, 1, 2],
        ),
    ];

    #[test]
    fn references_to_cases() {
        for (name, src, class, expected) in CASES {
            assert_eq!(refs_to(src, class), *expected, "[{name}] {src:?}");
        }
    }

    #[test]
    fn finds_reference_in_nested_match_arm_pattern() {
        // Class appears only inside a nested constructor pattern.
        let src =
            "unwrap: x =>\n  x match: [\n    Result ok: (Wrapper value: v) -> v;\n    _ -> nil]";
        let lines = refs_to(src, "Wrapper");
        assert_eq!(lines, vec![3]);
    }

    /// Class-side method sources (as unparsed for `class_method_source`)
    /// carry the same shape as instance methods — no `class ` prefix is emitted
    /// by `unparse_method`. The references walker must still find class
    /// references in their bodies and signatures.
    #[test]
    fn bt2195_finds_reference_in_class_method_source() {
        let src = "/// doc\ndefault -> SystemNavigation =>\n  @expect dnu\n  self new";
        let lines = refs_to(src, "SystemNavigation");
        // The return-type annotation on line 2 references SystemNavigation.
        assert!(
            !lines.is_empty(),
            "expected at least one reference, got {lines:?}"
        );
    }

    // ADR 0087 Phase 2: find_all_references_in_source collects every
    // class reference in one pass for the xref codegen.

    #[test]
    fn all_refs_collects_multiple_distinct_classes() {
        let src = "build =>\n  a := Counter new\n  b := Integer new";
        let hits = find_all_references_in_source(src);
        let names: Vec<&str> = hits.iter().map(|h| h.class.as_str()).collect();
        assert!(names.contains(&"Counter"), "got {hits:?}");
        assert!(names.contains(&"Integer"), "got {hits:?}");
        let counter = hits.iter().find(|h| h.class == "Counter").unwrap();
        assert_eq!(counter.line, 2);
        let integer = hits.iter().find(|h| h.class == "Integer").unwrap();
        assert_eq!(integer.line, 3);
    }

    #[test]
    fn all_refs_collects_the_types_of_locals_and_block_parameters() {
        let src = "m =>\n  c :: Counter := Clock new\n  items collect: [:x :: List(Integer) | x]";
        let hits: Vec<(String, u32)> = find_all_references_in_source(src)
            .into_iter()
            .map(|hit| (hit.class, hit.line))
            .collect();
        let expected = [("Counter", 2), ("Clock", 2), ("List", 3), ("Integer", 3)];
        assert_eq!(
            hits,
            expected.map(|(class, line)| (class.to_string(), line))
        );
    }

    #[test]
    fn all_refs_collects_type_annotation_references() {
        let src = "use: x :: Counter -> Integer =>\n  x value";
        let hits = find_all_references_in_source(src);
        let names: Vec<&str> = hits.iter().map(|h| h.class.as_str()).collect();
        assert!(names.contains(&"Counter"), "got {hits:?}");
        assert!(names.contains(&"Integer"), "got {hits:?}");
    }

    #[test]
    fn all_refs_does_not_leak_synthetic_wrapper() {
        // The wrapper header `Object subclass: __SyntheticMethodScope` must
        // never appear in the all-references output.
        let hits = find_all_references_in_source("noop => self");
        let names: Vec<&str> = hits.iter().map(|h| h.class.as_str()).collect();
        assert!(
            !names.contains(&"Object"),
            "wrapper Object leaked: {hits:?}"
        );
        assert!(
            !names.contains(&METHOD_SCOPE_CLASS),
            "wrapper class leaked: {hits:?}"
        );
    }

    #[test]
    fn all_refs_empty_when_no_references() {
        let hits = find_all_references_in_source("greet => self name");
        assert!(hits.is_empty(), "got {hits:?}");
    }
}

/// The rename-selector corpus shared with the Erlang runtime (BT-5803):
/// `beamtalk_selector_refactor:is_valid_rename_selector/1` checks
/// `renameSelector:to:`'s new selector without the compiler port, so both
/// sides read `rename_selector_conformance.json` and a change to either rule
/// fails the other side's test.
#[cfg(test)]
mod rename_selector_conformance_tests {
    use super::validate_rename_selector;

    #[test]
    fn validate_rename_selector_matches_the_corpus() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_runtime/test/fixtures/rename_selector_conformance.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let corpus: serde_json::Value =
            serde_json::from_str(&raw).expect("rename_selector_conformance.json is JSON");
        let cases = corpus.as_array().expect("an array of cases");
        assert!(cases.len() > 10);
        for case in cases {
            let selector = case["selector"].as_str().expect("selector");
            let valid = case["valid"].as_bool().expect("valid");
            assert_eq!(
                validate_rename_selector(selector).is_ok(),
                valid,
                "{selector:?}"
            );
        }
    }
}
