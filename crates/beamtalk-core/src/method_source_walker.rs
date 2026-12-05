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
//! - **Language Service** (`queries::all_sends_query`, `queries::references_to_query`)
//!   for `SystemNavigation unimplementedSelectors` / `referencesTo:` queries.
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
//! input is wrapped in a synthetic class definition before lexing/parsing, and
//! line numbers are translated back to the input's coordinate space by
//! subtracting the prefix line count. Callers treat parse errors as empty
//! results — any sub-trees that parsed successfully still contribute results.

use crate::ast::{
    BinarySegment, CascadeMessage, Expression, Identifier, MessageSelector, MethodDefinition,
    Pattern, StringSegment, TypeAnnotation,
};
use crate::ast_walker::walk_expression;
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
/// Used by `beamtalk-language-service`'s `queries` siblings (`senders_query`,
/// `all_sends_query`, `announce_sites_query`, `ffi_sites_query`) and by the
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

const SENDS_PREFIX_LINES: u32 = 1;
const SENDS_SYNTHETIC_PREFIX: &str = "Object subclass: __SyntheticAllSendsScope\n";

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
    let wrapped = format!("{SENDS_SYNTHETIC_PREFIX}{method_source}");
    let tokens = lex_with_eof(&wrapped);
    let (mut module, _diags) = parse(tokens);
    crate::ast::normalize::peel_operand_parens(&mut module);
    crate::ast::normalize::restore_unary_loops_in_module(&mut module);

    let mut hits = Vec::new();

    crate::ast_walker::for_each_expr_seq(&module, |seq| {
        for stmt in seq {
            collect_sends(&stmt.expression, &wrapped, &mut hits);
        }
    });

    for hit in &mut hits {
        hit.line = hit.line.saturating_sub(SENDS_PREFIX_LINES).max(1);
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
            }
            walk_expr(receiver, source, visitor);
            for arg in arguments {
                walk_expr(arg, source, visitor);
            }
        }
        Expression::Cascade {
            receiver, messages, ..
        } => walk_cascade(receiver, messages, source, visitor),
        Expression::Assignment { target, value, .. } => {
            walk_expr(target, source, visitor);
            walk_expr(value, source, visitor);
        }
        Expression::DestructureAssignment { value, .. } | Expression::Return { value, .. } => {
            walk_expr(value, source, visitor);
        }
        Expression::Block(block) => {
            for stmt in &block.body {
                walk_expr(&stmt.expression, source, visitor);
            }
        }
        Expression::Parenthesized { expression, .. } => {
            walk_expr(expression, source, visitor);
        }
        Expression::FieldAccess { receiver, .. } => {
            walk_expr(receiver, source, visitor);
        }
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
        Expression::StringInterpolation { segments, .. } => {
            for segment in segments {
                if let StringSegment::Interpolation(inner) = segment {
                    walk_expr(inner, source, visitor);
                }
            }
        }
        Expression::BinaryConstruction { segments, .. } => {
            for inner in segments.iter().flat_map(BinarySegment::sub_expressions) {
                walk_expr(inner, source, visitor);
            }
        }
        Expression::ListLiteral { elements, tail, .. } => {
            for element in elements {
                walk_expr(element, source, visitor);
            }
            if let Some(tail_expr) = tail {
                walk_expr(tail_expr, source, visitor);
            }
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            for element in elements {
                walk_expr(element, source, visitor);
            }
        }
        Expression::MapLiteral { pairs, .. } => {
            for pair in pairs {
                walk_expr(&pair.key, source, visitor);
                walk_expr(&pair.value, source, visitor);
            }
        }
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. }
        | Expression::Super(..)
        | Expression::Primitive { .. }
        | Expression::ExpectDirective { .. }
        | Expression::Spread { .. }
        | Expression::Error { .. } => {}
    }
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
        }
        for arg in &msg.arguments {
            walk_expr(arg, source, visitor);
        }
    }
}

fn walk_pattern<V: SendVisitor>(pattern: &Pattern, source: &str, visitor: &mut V) {
    match pattern {
        Pattern::Binary { segments, .. } => {
            for segment in segments {
                walk_pattern(&segment.value, source, visitor);
                if let Some(size) = &segment.size {
                    walk_expr(size, source, visitor);
                }
            }
        }
        Pattern::Tuple { elements, .. } => {
            for element in elements {
                walk_pattern(element, source, visitor);
            }
        }
        Pattern::Array { elements, rest, .. } => {
            for element in elements {
                walk_pattern(element, source, visitor);
            }
            if let Some(rest_pattern) = rest {
                walk_pattern(rest_pattern, source, visitor);
            }
        }
        Pattern::List { elements, tail, .. } => {
            for element in elements {
                walk_pattern(element, source, visitor);
            }
            if let Some(tail_pattern) = tail {
                walk_pattern(tail_pattern, source, visitor);
            }
        }
        Pattern::Map { pairs, .. } => {
            for pair in pairs {
                walk_pattern(&pair.value, source, visitor);
            }
        }
        Pattern::Constructor { keywords, .. } => {
            for (_selector, inner) in keywords {
                walk_pattern(inner, source, visitor);
            }
        }
        Pattern::Wildcard(..)
        | Pattern::Literal(..)
        | Pattern::Variable(..)
        | Pattern::Nil(..)
        | Pattern::Type { .. } => {}
    }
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

/// The span of the first real (non-trivia) token starting at or after
/// `pos`, translated back into `source`'s own absolute coordinates.
///
/// Re-lexes `source[pos..]` rather than scanning bytes for whitespace: a
/// `BeamTalk` `//` comment is lexer TRIVIA attached to the token that
/// follows it, not a token of its own (`Token::span()` excludes trivia by
/// construction — see `token.rs`), so this is exact regardless of how much
/// whitespace *or* how many comments sit between `pos` and the real next
/// token. Mirrors `find_definition_selector_spans`'s own modifier-skipping
/// re-lex, generalized to "take the first token" (index 0) instead of
/// "skip N known modifier tokens".
///
/// Returns `None` only if `source[pos..]` has no token at all (e.g. `pos`
/// is at/past EOF) — not expected for a well-formed send (there is always
/// at least the selector token following the receiver), but never panics.
pub fn first_token_span_after(source: &str, pos: u32) -> Option<Span> {
    let tail = source.get(pos as usize..)?;
    let tail_tokens = lex_with_eof(tail);
    let tok_span = tail_tokens.first()?.span();
    Some(Span::new(pos + tok_span.start(), pos + tok_span.end()))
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
/// counts — a cascade's non-first cascaded message (`self foo: 1; bar: 2`'s
/// `bar: 2`) is not walked as its own `Expression::MessageSend` node and is
/// therefore NOT found by this resolver (only the cascade's first message,
/// folded into `receiver` by the parser, is an ordinary `MessageSend` and IS
/// found). This is a deliberate, documented scope limit — cascaded self/
/// super sends of a renamed selector are rare — rather than a correctness
/// bug: an unresolved occurrence is simply never added to the confirmed
/// rewrite set, the same "accepted completeness gap" category ADR 0114
/// already names for `renameTo:`'s live-patch/string-literal blind spots,
/// never a corruption risk.
///
/// Returns an empty vector if `method_source` contains no matching sends or
/// cannot be parsed at all (mirrors `find_all_sends_in_source`'s contract).
///
/// # Errors
///
/// [`SpanResolveError::InvalidSelector`] when `new_selector` is not a
/// selector ([`validate_rename_selector`]): it becomes replacement text
/// spliced into source, so anything else could add code (BT-5728).
#[expect(
    clippy::cast_possible_truncation,
    reason = "the synthetic prefix is a short fixed constant, never near u32::MAX"
)]
pub fn find_selector_send_spans(
    method_source: &str,
    old_selector: &str,
    new_selector: &str,
) -> Result<Vec<Vec<SelectorSendSpan>>, SpanResolveError> {
    check_new_selector(new_selector)?;
    let wrapped = format!("{SENDS_SYNTHETIC_PREFIX}{method_source}");
    let tokens = lex_with_eof(&wrapped);
    let (module, _diags) = parse(tokens);

    let mut occurrences: Vec<Vec<SelectorSendSpan>> = Vec::new();

    crate::ast_walker::for_each_expr_seq(&module, |seq| {
        for stmt in seq {
            collect_selector_send_spans(
                &stmt.expression,
                &wrapped,
                old_selector,
                new_selector,
                &mut occurrences,
            );
        }
    });

    let prefix_len = SENDS_SYNTHETIC_PREFIX.len() as u32;
    Ok(occurrences
        .into_iter()
        .map(|spans| {
            spans
                .into_iter()
                .map(|hit| SelectorSendSpan {
                    span: Span::new(hit.span.start() - prefix_len, hit.span.end() - prefix_len),
                    new_text: hit.new_text,
                })
                .collect()
        })
        .collect())
}

/// Whether `new_selector` lexes as one selector, by the lexer itself (not a
/// second copy of the selector grammar): exactly one identifier, exactly one
/// binary selector, or only keyword tokens, covering the whole text with
/// nothing between them. `validate_selector_input` lets through text such as
/// `a:b`, `1abc` or `:run`, which lexes as something else: spliced as a
/// method's selector, `a:b` would turn `greet => 1` into a keyword method with
/// a new parameter `b` (BT-5728).
///
/// A binary selector is any token the parser takes as a binary method's
/// selector (`declarations.rs`' method-start check): a `BinarySelector`, `->`
/// (`Arrow`, ADR 0047) or `>>` (`GtGt`), so `>>` and `->` methods can be
/// renamed to and from.
fn lexes_as_one_selector(new_selector: &str) -> bool {
    let tokens: Vec<_> = lex_with_eof(new_selector)
        .into_iter()
        .filter(|t| !t.kind().is_eof())
        .collect();
    let mut end = 0;
    for token in &tokens {
        if token.span().start() != end {
            return false;
        }
        end = token.span().end();
    }
    if end as usize != new_selector.len() {
        return false;
    }
    match tokens.as_slice() {
        [] => false,
        [t] if matches!(
            t.kind(),
            TokenKind::Identifier(_)
                | TokenKind::BinarySelector(_)
                | TokenKind::Arrow
                | TokenKind::GtGt
        ) =>
        {
            true
        }
        ts => ts.iter().all(|t| matches!(t.kind(), TokenKind::Keyword(_))),
    }
}

/// The one rule for a rename's replacement selector (BT-5728): it passes
/// [`validate_selector_input`] and lexes as exactly one selector. The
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
    validate_selector_input(new_selector)?;
    if lexes_as_one_selector(new_selector) {
        Ok(())
    } else {
        Err(format!(
            "'{new_selector}' is not one selector: use a unary (name), keyword (at:put:) \
             or binary (+) selector"
        ))
    }
}

/// Refuse a rename's replacement selector that is not a selector
/// ([`validate_rename_selector`], the one rule).
fn check_new_selector(new_selector: &str) -> Result<(), SpanResolveError> {
    validate_rename_selector(new_selector).map_err(|reason| SpanResolveError::InvalidSelector {
        selector: new_selector.to_string(),
        reason,
    })
}

/// Mirrors [`collect_sends`]'s recursive shape, but only records a match
/// (pushing one whole occurrence's worth of [`SelectorSendSpan`]s) at a
/// direct self/super-receiver `MessageSend` of `old_selector`; every other
/// node is walked purely for recursion, never itself pushed. Pattern-nested
/// expressions (a `Match` arm's constructor-pattern keyword defaults, a
/// binary-pattern segment's size expression) are not walked — self/super
/// sends there are vanishingly rare and, per this function's own doc,
/// missing one is a completeness gap, not a corruption risk.
#[expect(
    clippy::too_many_lines,
    reason = "exhaustive match over every Expression variant, kept as one function"
)]
fn collect_selector_send_spans(
    expr: &Expression,
    source: &str,
    old_selector: &str,
    new_selector: &str,
    out: &mut Vec<Vec<SelectorSendSpan>>,
) {
    match expr {
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            ..
        } => {
            if !receiver_rooted_in_error(receiver)
                && self_or_super_kind(receiver).is_some()
                && selector.name() == old_selector
                && let Some(spans) =
                    selector_send_spans_for_match(selector, receiver, source, new_selector)
            {
                out.push(spans);
            }
            collect_selector_send_spans(receiver, source, old_selector, new_selector, out);
            for arg in arguments {
                collect_selector_send_spans(arg, source, old_selector, new_selector, out);
            }
        }
        Expression::Cascade {
            receiver, messages, ..
        } => {
            collect_selector_send_spans(receiver, source, old_selector, new_selector, out);
            for msg in messages {
                for arg in &msg.arguments {
                    collect_selector_send_spans(arg, source, old_selector, new_selector, out);
                }
            }
        }
        Expression::Assignment { target, value, .. } => {
            collect_selector_send_spans(target, source, old_selector, new_selector, out);
            collect_selector_send_spans(value, source, old_selector, new_selector, out);
        }
        Expression::DestructureAssignment { value, .. } | Expression::Return { value, .. } => {
            collect_selector_send_spans(value, source, old_selector, new_selector, out);
        }
        Expression::Block(block) => {
            for stmt in &block.body {
                collect_selector_send_spans(
                    &stmt.expression,
                    source,
                    old_selector,
                    new_selector,
                    out,
                );
            }
        }
        Expression::Parenthesized { expression, .. } => {
            collect_selector_send_spans(expression, source, old_selector, new_selector, out);
        }
        Expression::FieldAccess { receiver, .. } => {
            collect_selector_send_spans(receiver, source, old_selector, new_selector, out);
        }
        Expression::Match { value, arms, .. } => {
            collect_selector_send_spans(value, source, old_selector, new_selector, out);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    collect_selector_send_spans(guard, source, old_selector, new_selector, out);
                }
                collect_selector_send_spans(&arm.body, source, old_selector, new_selector, out);
            }
        }
        Expression::StringInterpolation { segments, .. } => {
            for segment in segments {
                if let StringSegment::Interpolation(inner) = segment {
                    collect_selector_send_spans(inner, source, old_selector, new_selector, out);
                }
            }
        }
        Expression::BinaryConstruction { segments, .. } => {
            for inner in segments.iter().flat_map(BinarySegment::sub_expressions) {
                collect_selector_send_spans(inner, source, old_selector, new_selector, out);
            }
        }
        Expression::ListLiteral { elements, tail, .. } => {
            for element in elements {
                collect_selector_send_spans(element, source, old_selector, new_selector, out);
            }
            if let Some(tail_expr) = tail {
                collect_selector_send_spans(tail_expr, source, old_selector, new_selector, out);
            }
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            for element in elements {
                collect_selector_send_spans(element, source, old_selector, new_selector, out);
            }
        }
        Expression::MapLiteral { pairs, .. } => {
            for pair in pairs {
                collect_selector_send_spans(&pair.key, source, old_selector, new_selector, out);
                collect_selector_send_spans(&pair.value, source, old_selector, new_selector, out);
            }
        }
        Expression::Literal(..)
        | Expression::Identifier(..)
        | Expression::ClassReference { .. }
        | Expression::Super(..)
        | Expression::Primitive { .. }
        | Expression::ExpectDirective { .. }
        | Expression::Spread { .. }
        | Expression::Error { .. } => {}
    }
}

/// Builds the per-occurrence rewrite spans for one matched self/super send
/// (already confirmed to have `selector.name() == old_selector`), per this
/// module's shape-specific rules — see [`find_selector_send_spans`]'s doc.
fn selector_send_spans_for_match(
    selector: &MessageSelector,
    receiver: &Expression,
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
            // the receiver and take the first real token. This is exact
            // even when a `//` comment sits between the receiver
            // and the selector (review finding on PR #3529: a prior
            // whitespace-only byte scan swallowed such a comment into the
            // splice span, silently deleting it on rewrite) — see
            // `first_token_span_after`'s own doc for why re-lexing rather
            // than scanning bytes is exact here regardless of trivia.
            let span = first_token_span_after(source, receiver.span().end())?;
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
            span: cascade_receiver_span(cascade_receiver),
        });
    }
}

/// A cascade's `receiver` field holds the *first* cascaded message's full send
/// tree (the parser folds `a foo: 1; bar: 2` into
/// `Cascade { receiver: (a foo: 1), messages: [bar: 2] }`), so the span every
/// cascade message shares is the *inner* receiver of that send (`a`), not the
/// send tree itself.
fn cascade_receiver_span(receiver: &Expression) -> Span {
    if let Expression::MessageSend {
        receiver: inner, ..
    } = receiver
    {
        inner.span()
    } else {
        receiver.span()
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

const REFS_PREFIX_LINES: u32 = 1;
const REFS_SYNTHETIC_PREFIX: &str = "Object subclass: __SyntheticReferencesScope\n";

/// A single class reference discovered while walking a method's AST.
///
/// Used by the xref codegen (ADR 0087 Phase 2) to bake per-method
/// `references` rows into `register_class/0`, and re-exported by
/// `beamtalk-language-service`'s `queries::references_to_query` for Language
/// Service use.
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
/// Shares the parsing strategy and coordinate translation of
/// `find_references_to_in_source` — the input is wrapped in a synthetic
/// class header, walked, and line numbers are translated back to input-source
/// space (dropping any match inside the wrapper header).
///
/// Returns an empty vector if the source contains no references or cannot be
/// parsed at all.
#[must_use]
pub fn find_all_references_in_source(method_source: &str) -> Vec<ReferenceHit> {
    let wrapped = format!("{REFS_SYNTHETIC_PREFIX}{method_source}");
    let tokens = lex_with_eof(&wrapped);
    let (module, _diags) = parse(tokens);

    let mut hits: Vec<(String, u32)> = Vec::new();

    // Hit order is part of the result: inline methods, then the module's own
    // expressions, then standalone definitions.
    let collect_method = |method: &MethodDefinition, hits: &mut Vec<(String, u32)>| {
        for param in &method.parameters {
            if let Some(ann) = &param.type_annotation {
                collect_all_type_refs(ann, &wrapped, hits);
            }
        }
        if let Some(ret) = &method.return_type {
            collect_all_type_refs(ret, &wrapped, hits);
        }
        for stmt in &method.body {
            collect_all_references(&stmt.expression, &wrapped, hits);
        }
    };
    for class in &module.classes {
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            collect_method(method, &mut hits);
        }
    }
    for stmt in &module.expressions {
        collect_all_references(&stmt.expression, &wrapped, &mut hits);
    }
    for smd in &module.method_definitions {
        collect_method(&smd.method, &mut hits);
    }

    hits.into_iter()
        .filter(|&(_, line)| line > REFS_PREFIX_LINES)
        .map(|(class, line)| ReferenceHit {
            class,
            line: line - REFS_PREFIX_LINES,
        })
        .collect()
}

/// Collects every class reference in `expr` — expression-position
/// `ClassReference`s plus the class names in `match:` arm patterns — walking
/// with the shared [`walk_expression`]. Hits within one call are left in
/// source (line) order.
fn collect_all_references(expr: &Expression, source: &str, hits: &mut Vec<(String, u32)>) {
    let first_new = hits.len();
    walk_expression(expr, &mut |e| match e {
        Expression::ClassReference { name, span, .. } => {
            hits.push((name.name.to_string(), span.line_number(source)));
        }
        Expression::Match { arms, .. } => {
            for arm in arms {
                collect_all_pattern_refs(&arm.pattern, source, hits);
            }
        }
        _ => {}
    });
    hits[first_new..].sort_by_key(|hit| hit.1);
}

fn collect_all_pattern_refs(pattern: &Pattern, source: &str, hits: &mut Vec<(String, u32)>) {
    match pattern {
        Pattern::Constructor {
            class, keywords, ..
        } => {
            hits.push((class.name.to_string(), class.span.line_number(source)));
            for (_selector, inner) in keywords {
                collect_all_pattern_refs(inner, source, hits);
            }
        }
        Pattern::Tuple { elements, .. } => {
            for element in elements {
                collect_all_pattern_refs(element, source, hits);
            }
        }
        Pattern::Array { elements, rest, .. } => {
            for element in elements {
                collect_all_pattern_refs(element, source, hits);
            }
            if let Some(rest_pattern) = rest {
                collect_all_pattern_refs(rest_pattern, source, hits);
            }
        }
        Pattern::List { elements, tail, .. } => {
            for element in elements {
                collect_all_pattern_refs(element, source, hits);
            }
            if let Some(tail_pattern) = tail {
                collect_all_pattern_refs(tail_pattern, source, hits);
            }
        }
        Pattern::Map { pairs, .. } => {
            for pair in pairs {
                collect_all_pattern_refs(&pair.value, source, hits);
            }
        }
        Pattern::Binary { segments, .. } => {
            for segment in segments {
                collect_all_pattern_refs(&segment.value, source, hits);
                if let Some(size) = &segment.size {
                    collect_all_references(size, source, hits);
                }
            }
        }
        Pattern::Type { class, .. } => {
            hits.push((class.name.to_string(), class.span.line_number(source)));
        }
        Pattern::Wildcard(..) | Pattern::Literal(..) | Pattern::Variable(..) | Pattern::Nil(..) => {
        }
    }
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
        TypeAnnotation::Union { types, .. } => {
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

fn collect_all_type_refs(annotation: &TypeAnnotation, source: &str, hits: &mut Vec<(String, u32)>) {
    for_each_type_annotation_class_ref(annotation, &mut |id| {
        hits.push((id.name.to_string(), id.span.line_number(source)));
    });
}

// ---------------------------------------------------------------------------
// Selector-send / definition span tests (ADR 0114)
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;

    fn slice(source: &str, span: Span) -> &str {
        &source[span.start() as usize..span.end() as usize]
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

    // ---- find_selector_send_spans ----

    #[test]
    fn unary_self_send_is_found() {
        let src = "increment => self bump";
        let occurrences =
            find_selector_send_spans(src, "bump", "increase").expect("a valid new selector");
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
            find_selector_send_spans(src, "bump", "increase").expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        let hit = &occurrences[0][0];
        assert_eq!(slice(src, hit.span), "bump");
        assert_eq!(hit.new_text, "increase");
    }

    #[test]
    fn binary_self_send_is_found() {
        let src = "combine: n => self + n";
        let occurrences = find_selector_send_spans(src, "+", "plus").expect("a valid new selector");
        assert_eq!(occurrences.len(), 1, "got {occurrences:?}");
        let hit = &occurrences[0][0];
        assert_eq!(slice(src, hit.span), "+");
        assert_eq!(hit.new_text, "plus");
    }

    #[test]
    fn keyword_self_send_with_multiple_parts_is_found() {
        let src = "store: k value: v => self at: k put: v";
        let occurrences =
            find_selector_send_spans(src, "at:put:", "setAt:to:").expect("a valid new selector");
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
        let occurrences =
            find_selector_send_spans(src, "increment", "bump").expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn different_selector_on_self_is_not_matched() {
        let src = "run => self decrement";
        let occurrences =
            find_selector_send_spans(src, "increment", "bump").expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn two_occurrences_of_same_self_send_are_both_found() {
        let src = "run => self bump. self bump";
        let occurrences =
            find_selector_send_spans(src, "bump", "increase").expect("a valid new selector");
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
        let occurrences =
            find_selector_send_spans(src, "at:put:", "setAt:").expect("a valid new selector");
        assert!(occurrences.is_empty(), "got {occurrences:?}");
    }

    #[test]
    fn unparseable_source_returns_empty() {
        let occurrences =
            find_selector_send_spans(")@!", "foo", "bar").expect("a valid new selector");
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
        let err = find_selector_send_spans(src, "hello", "a:b").expect_err("refused");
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
        let err = find_selector_send_spans(src, "hello", INJECTED_SELECTOR)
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
