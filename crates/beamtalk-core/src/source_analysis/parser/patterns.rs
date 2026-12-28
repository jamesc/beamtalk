// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Pattern parsing for Beamtalk (match arms, destructuring).
//!
//! **DDD Context:** Compilation
//!
//! Parses the pattern grammar: wildcard, `nil`, variable and type patterns,
//! literals, tuple / array / map / constructor patterns and rest patterns.
//! Binary patterns (`<<...>>`) live in [`super::binary`].

use crate::ast::{
    Expression, Identifier, Literal, LiteralCommentSlots, MapPatternDefault, MapPatternKey,
    MapPatternPair, Pattern,
};
use crate::source_analysis::{Span, Token, TokenKind, is_value_word};

use super::{Diagnostic, Parser};

/// Where a pattern stands. The diagnostics differ, because `x :: True` tests
/// the value in an arm but is a trusted annotation in a `:=` (BT-5284).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PatternPosition {
    /// In a `match:` arm.
    Arm,
    /// In the target of a destructuring assignment.
    DestructureTarget,
}

impl Parser {
    /// Parses a pattern for match arms.
    ///
    /// Supported patterns:
    /// - `_` — wildcard
    /// - `nil` — nil pattern (ADR 0107 Phase A)
    /// - identifier — variable binding
    /// - `identifier :: ClassName` — type pattern (ADR 0107 Phase A)
    /// - integer, float, string, symbol, character — literal
    /// - `{p1, p2, ...}` — tuple
    ///
    /// Bare `true`/`false` are rejected with a diagnostic rather
    /// than parsed as a variable binding — use `x :: True`/`x :: False`/
    /// `x :: Boolean` instead.
    pub(super) fn parse_pattern(&mut self) -> Pattern {
        // Guard against stack overflow from deeply nested patterns. Past the
        // limit a bracketed pattern is skipped whole, so its contents are
        // not reparsed as the enclosing pattern's elements.
        let span = self.current_token().span();
        self.with_nesting(
            span,
            |p| Pattern::Wildcard(span.merge(p.skip_bracketed_group())),
            Self::parse_pattern_unguarded,
        )
    }

    /// `_`, or `_ :: ClassName` (BT-5294): a type test that binds nothing,
    /// carried as a `Pattern::Type` whose binding is the discard name `_`,
    /// which every consumer skips. Shared by the match-arm, constructor
    /// binding and map-value positions.
    fn parse_discard_pattern(&mut self) -> Pattern {
        let span = self.advance().span();
        if matches!(self.current_kind(), TokenKind::DoubleColon) {
            self.finish_variable_or_type_pattern(Identifier::new("_", span), span)
        } else {
            Pattern::Wildcard(span)
        }
    }

    /// A variable binding, or a type pattern if followed by `:: ClassName`
    /// (ADR 0107 Phase A, BT-5294), at the current identifier.
    fn parse_binding_pattern(&mut self) -> Pattern {
        let token = self.advance();
        let span = token.span();
        let TokenKind::Identifier(name) = token.into_kind() else {
            unreachable!()
        };
        self.finish_variable_or_type_pattern(Identifier::new(name, span), span)
    }

    /// `nil` (ADR 0107 Phase A) — a reserved identifier, not a variable name.
    ///
    /// A trailing `:: ClassName` is consumed and rejected with
    /// `annotation_error`, so it cannot cascade into a second diagnostic.
    fn parse_nil_pattern(&mut self, annotation_error: &str) -> Pattern {
        let nil_span = self.advance().span();
        if matches!(self.current_kind(), TokenKind::DoubleColon) {
            let double_colon_span = self.advance().span(); // consume '::'
            let tail_span = self.consume_type_pattern_tail();
            let full_span = nil_span.merge(tail_span.unwrap_or(double_colon_span));
            self.diagnostics.push(
                if self.pattern_position == PatternPosition::DestructureTarget {
                    Self::value_word_in_destructure("nil", full_span)
                } else {
                    Diagnostic::error(annotation_error, full_span)
                },
            );
            Pattern::Wildcard(full_span)
        } else {
            Pattern::Nil(nil_span)
        }
    }

    /// A bare `true`/`false`, which would otherwise bind a variable of that
    /// name and match anything. Rejected with the diagnostic `message` builds
    /// from the word; a trailing `:: ClassName` is consumed with it. In a `:=`
    /// target the message is [`Self::value_word_in_destructure`] instead.
    fn parse_bare_boolean_pattern(&mut self, message: impl FnOnce(&str) -> String) -> Pattern {
        let TokenKind::Identifier(name) = self.current_kind().clone() else {
            unreachable!()
        };
        let mut bad_span = self.advance().span();
        if matches!(self.current_kind(), TokenKind::DoubleColon) {
            let double_colon_span = self.advance().span(); // consume '::'
            let tail_span = self.consume_type_pattern_tail();
            bad_span = bad_span.merge(tail_span.unwrap_or(double_colon_span));
        }
        self.diagnostics.push(
            if self.pattern_position == PatternPosition::DestructureTarget {
                Self::value_word_in_destructure(&name, bad_span)
            } else {
                Diagnostic::error(message(&name), bad_span)
            },
        );
        Pattern::Wildcard(bad_span)
    }

    /// An integer, float, string, character or symbol literal pattern.
    fn parse_literal_pattern(&mut self) -> Pattern {
        let expr = self.parse_literal();
        let span = expr.span();
        if let Expression::Literal(lit, _) = expr {
            Pattern::Literal(lit, span)
        } else {
            // parse_literal returned an error
            Pattern::Wildcard(span)
        }
    }

    /// A negative number pattern `-1`, `-3.14`, at the `-`. `on_missing`
    /// reports a `-` not followed by a number (it gets the `-`'s span).
    fn parse_negative_number_pattern(
        &mut self,
        on_missing: impl FnOnce(&mut Self, Span),
    ) -> Pattern {
        let start = self.advance().span();
        match self.current_kind() {
            TokenKind::Integer(_) | TokenKind::Float(_) => {
                let expr = self.parse_literal();
                let span = start.merge(expr.span());
                if let Expression::Literal(lit, _) = expr {
                    // `parse_literal` already rejects non-finite floats, so
                    // negating `f` here cannot produce `inf`/`NaN`.
                    Pattern::Literal(lit.negated(), span)
                } else {
                    Pattern::Wildcard(span)
                }
            }
            _ => {
                on_missing(self, start);
                Pattern::Wildcard(start)
            }
        }
    }

    /// [`Self::parse_pattern`] without the nesting guard.
    #[allow(clippy::too_many_lines)] // one arm per pattern kind
    fn parse_pattern_unguarded(&mut self) -> Pattern {
        match self.current_kind() {
            // Wildcard: `_`
            TokenKind::Identifier(name) if name.as_str() == "_" => self.parse_discard_pattern(),

            // Constructor pattern: UpperCaseIdent followed by keyword(s)
            // e.g. `Result ok: v`, `Result error: _`
            TokenKind::Identifier(name)
                if name.chars().next().is_some_and(char::is_uppercase)
                    && matches!(self.peek_kind(), Some(TokenKind::Keyword(_))) =>
            {
                self.parse_constructor_pattern()
            }

            // Nil pattern: `nil` (ADR 0107 Phase A) — a reserved identifier,
            // recognized before the generic variable-binding case below.
            //
            // `nil` never carries a `:: ClassName` type annotation — `nil`
            // already fully determines the match, so an errant `nil ::
            // String` is rejected with a single targeted diagnostic
            // rather than the generic pattern-parse-error cascade (an
            // unconsumed `::`/class-name would otherwise surface as a
            // confusing second "Expected '->' after pattern" error).
            TokenKind::Identifier(name) if name.as_str() == "nil" => self.parse_nil_pattern(
                "a 'nil' pattern cannot have a type annotation ('nil :: ClassName' is not allowed; 'nil' already fully determines the match)",
            ),

            // Bare `true`/`false` pattern: unlike `nil`, `true` and
            // `false` are *not* reserved pattern keywords — falling through
            // to the generic "Variable binding" branch below would silently
            // parse them as `Pattern::Variable(Identifier{name: "true"})` /
            // `Pattern::Variable(Identifier{name: "false"})`, an
            // unconditional catch-all binding that matches any value, not a
            // boolean-literal test. Since arms are tried in source order, a
            // `true ->` arm listed first would always win regardless of the
            // scrutinee — a silent-wrong-behavior footgun with no
            // diagnostic. Rejected here with a single targeted diagnostic
            // (mirroring `nil`'s `nil :: ClassName` diagnostic above)
            // pointing at the existing, already-working idiom for boolean
            // literal/type tests: `x :: True` / `x :: False` (exact literal)
            // or `x :: Boolean` (either), both `Pattern::Type`
            // (ADR 0107 Phase A, `generate_type_pattern`'s
            // `wrap_single_atom_test` / the `is_boolean` BIF test).
            //
            // A trailing `:: ClassName` (e.g. a plausible `true :: Boolean`
            // typo before discovering the `b :: Boolean` idiom) is consumed
            // here too, exactly like the `nil` branch above — otherwise the
            // unconsumed `::`/class-name would surface as a second, spurious
            // "Expected '->' after pattern" diagnostic.
            TokenKind::Identifier(name) if name.as_str() == "true" || name.as_str() == "false" => {
                self.parse_bare_boolean_pattern(|name| {
                    format!(
                        "bare '{name}' in a match: pattern always matches — it binds any value to a variable named '{name}', it does not test for the boolean literal '{name}' (use 'x :: True' / 'x :: False' for an exact literal test, or 'x :: Boolean' to match either)"
                    )
                })
            }

            // Variable binding, or a type pattern if followed by `:: ClassName`
            // (ADR 0107 Phase A: `binding :: ClassName`, reusing the `::`
            // tokenization from ADR 0053's parameter-annotation parsing).
            TokenKind::Identifier(_) => self.parse_binding_pattern(),

            // Literal patterns: integer, float, string, character
            TokenKind::Integer(_)
            | TokenKind::Float(_)
            | TokenKind::String(_)
            | TokenKind::Character(_) => self.parse_literal_pattern(),

            // Symbol patterns: #ok, #error, etc.
            TokenKind::Symbol(_) => {
                let token = self.advance();
                let span = token.span();
                if let TokenKind::Symbol(s) = token.into_kind() {
                    Pattern::Literal(Literal::Symbol(s), span)
                } else {
                    unreachable!()
                }
            }

            // Negative number patterns: -1, -3.14
            TokenKind::BinarySelector(op) if op.as_str() == "-" => {
                self.parse_negative_number_pattern(|p, _| {
                    p.error("Expected number after '-' in pattern");
                })
            }

            // Tuple pattern: {p1, p2, ...}
            TokenKind::LeftBrace => self.parse_tuple_pattern(),

            // Array pattern: #[p1, p2, ...]
            TokenKind::ArrayOpen => self.parse_array_pattern(),

            // List pattern: #(), #(p1, p2), #(h | t), #(a, b | t) (BT-5301)
            TokenKind::ListOpen => self.parse_list_pattern(),

            // Map pattern: #{#key => var, "key" => var, ...}
            TokenKind::MapOpen => self.parse_map_pattern(),

            // Binary pattern: <<seg, seg, ...>>
            TokenKind::LtLt => self.parse_binary_pattern(),

            _ => {
                let bad_token = self.advance();
                let span = bad_token.span();
                self.diagnostics.push(Diagnostic::error(
                    format!(
                        "Unexpected token in pattern: expected identifier, literal, '_', or '{{', found {}",
                        bad_token.kind()
                    ),
                    span,
                ));
                Pattern::Wildcard(span)
            }
        }
    }

    /// Consumes the malformed token(s) following an errant `::` in a `nil`
    /// pattern or a bare `true`/`false` pattern, for
    /// error-recovery purposes only — the caller is responsible for
    /// emitting a single diagnostic covering the whole annotation. Mirrors
    /// the shape of a real type-pattern annotation
    /// (`Identifier` optionally followed by `(generic, args)`) so a class
    /// name with generics is consumed as one unit; a plausible mistyped
    /// literal type name (`nil :: 5`) is also consumed. Anything else is
    /// left alone — see [`Self::looks_like_malformed_type_pattern_token`]
    /// for why. Returns the span of the consumed tail, or `None` if nothing
    /// could be consumed.
    fn consume_type_pattern_tail(&mut self) -> Option<Span> {
        if matches!(self.current_kind(), TokenKind::Identifier(_)) {
            let mut span = self.advance().span();
            if matches!(self.current_kind(), TokenKind::LeftParen) {
                span = span.merge(self.skip_parenthesized_for_recovery());
            }
            Some(span)
        } else if Self::looks_like_malformed_type_pattern_token(self.current_kind()) {
            Some(self.advance().span())
        } else {
            None
        }
    }

    /// Skips a parenthesized group (e.g. `(Printable)`, `(A, B(C))`) for
    /// error recovery, honoring nesting. Assumes the current token is
    /// `LeftParen`. Returns the span covering the whole group.
    ///
    /// If the group is unterminated, stops at `Eof` *or* at the first
    /// `;`/`]` — a real generic-arguments group can never legitimately
    /// contain either (type annotations have no statement separators or
    /// array/block syntax), so seeing one while parens are still unbalanced
    /// means the `)` was simply omitted. Without this, a single missing `)`
    /// (e.g. `x :: List(Foo -> 1; b -> 2; _ -> 3]`) would otherwise consume
    /// every remaining match arm up to `Eof` as "part of the generic args",
    /// hiding unrelated errors in them behind one misleading span.
    fn skip_parenthesized_for_recovery(&mut self) -> Span {
        let mut depth: u32 = 0;
        let mut span = self.current_token().span();
        loop {
            match self.current_kind() {
                TokenKind::LeftParen => {
                    depth += 1;
                    span = span.merge(self.advance().span());
                }
                TokenKind::RightParen => {
                    span = span.merge(self.advance().span());
                    depth -= 1;
                    if depth == 0 {
                        break;
                    }
                }
                TokenKind::Eof | TokenKind::Semicolon | TokenKind::RightBracket => break,
                _ => {
                    span = span.merge(self.advance().span());
                }
            }
        }
        span
    }

    /// Returns `true` for tokens that plausibly represent a mistyped type
    /// name in a malformed type-pattern annotation (e.g. the `5` in `x :: 5`
    /// or `nil :: 5`) — a deliberately narrow whitelist of literal-ish
    /// tokens, safe to consume as part of a single error-recovery
    /// diagnostic because none of them can legitimately open the
    /// *next* construct in any pattern context. Anything not in this list
    /// (a `,` element separator in an enclosing tuple/array/map pattern, a
    /// closing delimiter, `when:`, the arrow itself, ...) is deliberately
    /// left uncontested so the enclosing pattern parser can still recover
    /// correctly, even at the cost of a second cascaded diagnostic — a
    /// blacklist of "boundary" tokens was tried first and consumed a `,`
    /// separator in `{x :: 5, y}`-shaped input, corrupting the rest of the
    /// tuple pattern into a much longer cascade.
    fn looks_like_malformed_type_pattern_token(kind: &TokenKind) -> bool {
        matches!(
            kind,
            TokenKind::Integer(_)
                | TokenKind::Float(_)
                | TokenKind::String(_)
                | TokenKind::Character(_)
                | TokenKind::Symbol(_)
        )
    }

    /// Finishes a pattern that began with the identifier `binding`: a plain
    /// variable, or a type pattern `binding :: ClassName` (ADR 0107 Phase A).
    /// Shared by [`Self::parse_pattern`] and map-pattern values (BT-5284) so
    /// every position gives the same diagnostics.
    fn finish_variable_or_type_pattern(&mut self, binding: Identifier, span: Span) -> Pattern {
        if matches!(self.current_kind(), TokenKind::DoubleColon) {
            self.advance(); // consume '::'
            if let TokenKind::Identifier(class_name) = self.current_kind() {
                let class_name = class_name.clone();
                let class_span = self.advance().span();

                // Generic type arguments in a type pattern, e.g.
                // `items :: List(Printable)`, are rejected with a
                // single explicit diagnostic (ADR 0107
                // Decision, 2026-07-13) rather than silently checking
                // only the base class. `Pattern::Type` intentionally
                // scopes `class` to a bare identifier, and
                // per ADR 0068 type erasure there is no reified
                // generic tag to verify at runtime regardless — so
                // silently discarding `(Printable)` would be the one
                // place in the language where a generic-looking
                // annotation silently means less than it appears to.
                if matches!(self.current_kind(), TokenKind::LeftParen) {
                    let args_span = self.skip_parenthesized_for_recovery();
                    let full_span = span.merge(args_span);
                    self.diagnostics.push(Diagnostic::error(
                        "generic type arguments are not supported in a type pattern yet",
                        full_span,
                    ));
                    Pattern::Wildcard(full_span)
                } else {
                    let full_span = span.merge(class_span);
                    Pattern::Type {
                        binding,
                        class: Identifier::new(class_name, class_span),
                        span: full_span,
                    }
                }
            } else {
                let bad_span = self.current_token().span();
                self.diagnostics.push(Diagnostic::error(
                    "Expected a class name after '::' in a type pattern",
                    bad_span,
                ));
                // Consume the offending token so this single
                // diagnostic doesn't cascade into a second "Expected
                // '->' after pattern in match arm" error —
                // but only when it plausibly stands alone as a
                // mistyped type name (a literal, e.g. `x :: 5`).
                // A type pattern can nest inside a tuple/array/map
                // pattern (`{x :: 5, y}`), so anything else — a `,`
                // element separator, a closing delimiter, `when:`,
                // the arrow itself, ... — is deliberately left alone
                // for the *enclosing* pattern parser to consume
                // correctly, even at the cost of a second cascaded
                // diagnostic.
                if Self::looks_like_malformed_type_pattern_token(self.current_kind()) {
                    self.advance();
                }
                Pattern::Wildcard(span.merge(bad_span))
            }
        } else {
            Pattern::Variable(binding)
        }
    }

    /// Parses a tuple pattern: `{p1, p2, ...}`
    ///
    /// Note: each element goes through [`Self::parse_pattern`],
    /// whose type-pattern (`x :: ClassName`) error recovery only ever
    /// consumes a token that could not open a `,`-separated element or a
    /// `}` — see [`Self::looks_like_malformed_type_pattern_token`]. If a
    /// future pattern kind reuses `,`/`}` (or any other token in that
    /// whitelist) as its own structural syntax, that invariant would need
    /// rechecking.
    pub(super) fn parse_tuple_pattern(&mut self) -> Pattern {
        let start = self
            .expect(&TokenKind::LeftBrace, "Expected '{'")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        let mut elements = Vec::new();
        // The comments between the elements, kept like a tuple literal's
        // (BT-6302).
        let mut slots = LiteralCommentSlots::default();
        let open_idx = self.current.saturating_sub(1);

        if !self.check(&TokenKind::RightBrace) {
            loop {
                let item_comments = self.collect_literal_item_leading(&slots, open_idx);
                elements.push(self.parse_pattern());
                let item_end = self.current - 1;
                slots.items.push(item_comments);
                let more = self.match_binary_selector(",");
                self.collect_literal_item_trailing(&mut slots, item_end);
                if !more || self.check(&TokenKind::RightBrace) {
                    break; // end of the list, or a trailing comma (ADR 0136)
                }
            }
        }
        if self.check(&TokenKind::RightBrace) {
            self.collect_literal_closing(&mut slots, open_idx);
        }

        let end = self
            .expect(&TokenKind::RightBrace, "Expected '}'")
            .map_or(start, |t: Token| t.span());

        let span = start.merge(end);
        self.record_literal_comments(span, slots);
        Pattern::Tuple { elements, span }
    }

    /// Parses an array destructuring pattern: `#[p1, p2, ...rest]`
    ///
    /// Note: see the same note on [`Self::parse_tuple_pattern`] —
    /// nested type-pattern error recovery relies on `,`/`]` never being
    /// consumed as a "malformed type name" token.
    fn parse_array_pattern(&mut self) -> Pattern {
        let start = self
            .expect(&TokenKind::ArrayOpen, "Expected '#['")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        let mut elements = Vec::new();
        let mut rest = None;

        if !self.check(&TokenKind::RightBracket) {
            if self.check(&TokenKind::Ellipsis) {
                rest = Some(Box::new(self.parse_rest_pattern()));
            } else {
                elements.push(self.parse_pattern());
            }
            while rest.is_none() && self.match_binary_selector(",") {
                if self.check(&TokenKind::RightBracket) {
                    break; // trailing comma
                }
                if self.check(&TokenKind::Ellipsis) {
                    rest = Some(Box::new(self.parse_rest_pattern()));
                    break;
                }
                elements.push(self.parse_pattern());
            }
        }

        let end = self
            .expect(&TokenKind::RightBracket, "Expected ']'")
            .map_or(start, |t: Token| t.span());

        Pattern::Array {
            elements,
            rest,
            list_syntax: false,
            span: start.merge(end),
        }
    }

    /// Parses a list pattern (BT-5301): `#()`, `#(p1, p2)`, `#(h | t)`,
    /// `#(a, b | t)`, the pattern form of the list literal and its cons form.
    ///
    /// Without a `|` tail the pattern matches a list of exactly that many
    /// elements; with one, a list of at least that many, the tail pattern
    /// matching the rest. Elements and the tail are full patterns, so lists
    /// nest (`#(a | #(b | t))`) and an element may be `x :: T`.
    ///
    /// Note: see the same note on [`Self::parse_tuple_pattern`] —
    /// nested type-pattern error recovery relies on `,`/`|`/`)` never being
    /// consumed as a "malformed type name" token.
    fn parse_list_pattern(&mut self) -> Pattern {
        self.parse_list_pattern_with(false)
    }

    /// [`Self::parse_list_pattern`] on the left of `:=`, where a fixed-length
    /// `#(a :: Integer, ...rest)` may also end in the array-destructuring
    /// rest element (BT-1251), exactly as the unannotated `#(a, ...rest)`
    /// may. That form is a positional [`Pattern::Array`] (`list_syntax`).
    pub(super) fn parse_list_destructure_pattern(&mut self) -> Pattern {
        self.parse_list_pattern_with(true)
    }

    fn parse_list_pattern_with(&mut self, allow_rest: bool) -> Pattern {
        let start = self
            .expect(&TokenKind::ListOpen, "Expected '#('")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        let mut elements = Vec::new();
        let mut tail = None;
        let mut rest = None;

        if !self.check(&TokenKind::RightParen) {
            loop {
                if self.check(&TokenKind::Ellipsis) {
                    let rest_pattern = self.parse_rest_pattern();
                    if allow_rest {
                        rest = Some(Box::new(rest_pattern));
                    } else {
                        // `...rest` is the array-destructuring rest form; a
                        // `match:` list pattern takes its tail with `|`.
                        self.diagnostics.push(Diagnostic::error(
                            "a `#( ... )` list pattern takes its tail with `|`, not `...`: write `#(a | rest)`",
                            rest_pattern.span(),
                        ));
                        tail = Some(Box::new(Pattern::Wildcard(rest_pattern.span())));
                    }
                    break;
                }
                if self.check(&TokenKind::Pipe) {
                    let span = self.current_token().span();
                    let message = if elements.is_empty() {
                        "a `#( ... | tail)` list pattern needs at least one element before `|`"
                    } else {
                        "unexpected `,` before `|` in a list pattern: write `#(a, b | tail)`"
                    };
                    self.diagnostics.push(Diagnostic::error(message, span));
                } else {
                    elements.push(self.parse_pattern());
                }
                if self.match_token(&TokenKind::Pipe) {
                    tail = Some(Box::new(self.parse_pattern()));
                    break;
                }
                if !self.match_binary_selector(",") || self.check(&TokenKind::RightParen) {
                    break; // end of elements, or a trailing comma
                }
            }
        }

        let end = self
            .expect(
                &TokenKind::RightParen,
                "Expected ')' to close the list pattern",
            )
            .map_or(start, |t: Token| t.span());
        let span = start.merge(end);

        if rest.is_some() {
            return Pattern::Array {
                elements,
                rest,
                list_syntax: true,
                span,
            };
        }
        Pattern::List {
            elements,
            tail,
            span,
        }
    }

    /// Parses a rest pattern: `...identifier` or `..._`
    fn parse_rest_pattern(&mut self) -> Pattern {
        let ellipsis_span = self
            .expect(&TokenKind::Ellipsis, "Expected '...'")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        match self.current_token().kind() {
            TokenKind::Identifier(name) if name.as_str() == "_" => {
                let span = self.current_token().span();
                self.advance();
                Pattern::Wildcard(ellipsis_span.merge(span))
            }
            TokenKind::Identifier(_) => {
                let id = self.parse_identifier("Expected identifier after '...'");
                Pattern::Variable(Identifier::new(&id.name, ellipsis_span.merge(id.span)))
            }
            _ => {
                self.error("Expected identifier after '...'");
                Pattern::Wildcard(ellipsis_span)
            }
        }
    }

    /// Parses the key in a map pattern pair.
    ///
    /// Accepts a symbol (`#key`) or a string literal (`"key"`).
    /// Bare lowercase identifiers (e.g. `foo`) are rejected with a diagnostic
    /// error suggesting `#foo`.
    /// Returns `None` on an invalid token (error is pushed; caller should skip the pair).
    fn parse_map_pattern_key(&mut self) -> Option<MapPatternKey> {
        match self.current_kind() {
            TokenKind::Symbol(s) => {
                let s = s.clone();
                self.advance();
                Some(MapPatternKey::Symbol(s))
            }
            TokenKind::String(s) => {
                let s = s.clone();
                self.advance();
                Some(MapPatternKey::StringLit(s))
            }
            TokenKind::Identifier(name)
                if name.chars().next().is_some_and(char::is_lowercase)
                    && matches!(self.peek_kind(), Some(TokenKind::FatArrow)) =>
            {
                let name = name.clone();
                let span = self.advance().span();
                self.diagnostics.push(Diagnostic::error(
                    format!("bare word '{name}' is not a valid map key; did you mean '#{name}'?"),
                    span,
                ));
                None
            }
            _ => {
                let bad = self.advance();
                self.diagnostics.push(Diagnostic::error(
                    "Map destructuring key must be a symbol or string (e.g. #key or \"key\")",
                    bad.span(),
                ));
                None
            }
        }
    }

    /// Parses the value in a map pattern pair.
    ///
    /// Accepts a variable identifier, `_` wildcard, a literal or `nil` (for
    /// equality matching) and, in a `match:` arm, a map pattern (ADR 0173).
    fn parse_map_pattern_value(&mut self) -> Pattern {
        let value_span = self.current_token().span();
        match self.current_kind() {
            TokenKind::Identifier(name) if name.as_str() == "_" => self.parse_discard_pattern(),
            // The same rule as for a whole arm: `nil` is a test, a bare
            // `true` / `false` an error (BT-7319).
            TokenKind::Identifier(name) if is_value_word(name) => self.parse_pattern(),
            // Not a constructor pattern such as `Result ok: v`.
            TokenKind::Identifier(name)
                if !(name.chars().next().is_some_and(char::is_uppercase)
                    && matches!(self.peek_kind(), Some(TokenKind::Keyword(_)))) =>
            {
                self.parse_binding_pattern()
            }
            TokenKind::MapOpen if self.pattern_position == PatternPosition::Arm => {
                self.parse_pattern()
            }
            TokenKind::MapOpen => {
                let span = value_span.merge(self.skip_bracketed_group());
                self.diagnostics.push(Self::nested_map_in_destructure(span));
                Pattern::Wildcard(span)
            }
            TokenKind::String(_)
            | TokenKind::Integer(_)
            | TokenKind::Float(_)
            | TokenKind::Character(_)
            | TokenKind::Symbol(_) => self.parse_literal_pattern(),
            // Negative numeric literals: `-1`, `-3.14`
            TokenKind::BinarySelector(op) if op.as_str() == "-" => self
                .parse_negative_number_pattern(|p, start| {
                    p.diagnostics.push(Diagnostic::error(
                        "Expected integer or float after '-' in map pattern value",
                        start,
                    ));
                }),
            _ => {
                let bad = self.skip_to_map_pattern_entry_end(value_span);
                self.diagnostics.push(
                    if self.pattern_position == PatternPosition::DestructureTarget {
                        Diagnostic::error(
                            "Map pattern value must be a variable, '_' or 'x :: T'",
                            bad,
                        )
                        .with_hint("bind the value, then take it apart in a second `:=`")
                    } else {
                        Diagnostic::error(
                            "Map pattern value must be a variable, '_', a literal or a map pattern",
                            bad,
                        )
                        .with_hint("bind the value and match it in the arm's body")
                    },
                );
                Pattern::Wildcard(bad)
            }
        }
    }

    /// The error for a map pattern as a value in a `:=` target (ADR 0173).
    pub(super) fn nested_map_in_destructure(span: Span) -> Diagnostic {
        Diagnostic::error(
            "a map pattern inside a map pattern is supported only in a `match:` arm",
            span,
        )
        .with_hint("bind the inner map first, then take it apart in a second `:=`")
    }

    /// Parses the target of a destructuring assignment with `parse`, and
    /// reports what a pattern allows in a `match:` arm but not here.
    pub(super) fn parse_destructure_target(
        &mut self,
        parse: impl FnOnce(&mut Self) -> Pattern,
    ) -> Pattern {
        let mut pattern = self.parse_pattern_at(PatternPosition::DestructureTarget, parse);
        self.reject_value_words_in_destructure(&mut pattern);
        pattern
    }

    /// Parses a whole pattern with `parse`, standing at `position`.
    pub(super) fn parse_pattern_at(
        &mut self,
        position: PatternPosition,
        parse: impl FnOnce(&mut Self) -> Pattern,
    ) -> Pattern {
        let enclosing = std::mem::replace(&mut self.pattern_position, position);
        let pattern = parse(self);
        self.pattern_position = enclosing;
        self.reject_nested_optional_keys(&pattern, position);
        pattern
    }

    /// Reports `nil`, `true` or `false` as an element, map value or rest name
    /// of a destructuring target (BT-7319), whether it was parsed as
    /// [`Pattern::Nil`] or converted from a literal's elements to a variable.
    /// Each is replaced by `_`, so no later check sees a variable of that name.
    ///
    /// A list pattern with a tail (`#(h | t) := xs`) is lowered as a `match:`
    /// arm is, so `nil` is a test anywhere in it and stays legal.
    pub(super) fn reject_value_words_in_destructure(&mut self, pattern: &mut Pattern) {
        let (name, span) = match pattern {
            Pattern::Nil(span) => ("nil".into(), *span),
            Pattern::Variable(id) if is_value_word(&id.name) => (id.name.clone(), id.span),
            Pattern::Tuple { elements, .. } => {
                for element in elements {
                    self.reject_value_words_in_destructure(element);
                }
                return;
            }
            Pattern::Array { elements, rest, .. } => {
                for element in elements {
                    self.reject_value_words_in_destructure(element);
                }
                if let Some(rest) = rest
                    && let Pattern::Variable(id) = rest.as_ref()
                    && is_value_word(&id.name)
                {
                    let span = id.span;
                    self.diagnostics.push(
                        Diagnostic::error(Self::value_word_message(&id.name), span)
                            .with_hint("bind the rest to another name"),
                    );
                    **rest = Pattern::Wildcard(span);
                }
                return;
            }
            Pattern::Map { pairs, .. } => {
                for pair in pairs {
                    // `check_optional_map_value` has reported `?k => nil`.
                    if !(pair.is_optional() && matches!(pair.value, Pattern::Nil(_))) {
                        self.reject_value_words_in_destructure(&mut pair.value);
                    }
                }
                return;
            }
            Pattern::List { .. }
            | Pattern::Constructor { .. }
            | Pattern::Binary { .. }
            | Pattern::Type { .. }
            | Pattern::Wildcard(_)
            | Pattern::Literal(..)
            | Pattern::Variable(_) => return,
        };
        self.diagnostics
            .push(Self::value_word_in_destructure(&name, span));
        *pattern = Pattern::Wildcard(span);
    }

    fn value_word_message(name: &str) -> String {
        format!("'{name}' cannot be a variable in a destructuring assignment")
    }

    /// The diagnostic for `nil`, `true` or `false` in a destructuring target.
    fn value_word_in_destructure(name: &str, span: Span) -> Diagnostic {
        let arm = match name {
            "true" => "_ :: True",
            "false" => "_ :: False",
            _ => "nil",
        };
        Diagnostic::error(Self::value_word_message(name), span).with_hint(format!(
            "to test for {name}, bind a variable and compare it, or use a `match:` arm with `{arm}` there"
        ))
    }

    /// Reports an optional map key (ADR 0155) anywhere below the top of a
    /// whole `match:` arm pattern or destructuring target: a nested map has
    /// no variable for the `maps:get/3` lowering to read.
    fn reject_nested_optional_keys(&mut self, pattern: &Pattern, position: PatternPosition) {
        fn nested(pattern: &Pattern, top: bool, out: &mut Vec<Span>) {
            let children: Vec<&Pattern> = match pattern {
                Pattern::Map { pairs, .. } => {
                    if !top {
                        out.extend(pairs.iter().filter_map(|p| p.optional));
                    }
                    pairs.iter().map(|p| &p.value).collect()
                }
                Pattern::Tuple { elements, .. } => elements.iter().collect(),
                Pattern::List { elements, tail, .. } => {
                    elements.iter().chain(tail.as_deref()).collect()
                }
                Pattern::Array { elements, rest, .. } => {
                    elements.iter().chain(rest.as_deref()).collect()
                }
                Pattern::Constructor { keywords, .. } => keywords.iter().map(|(_, b)| b).collect(),
                Pattern::Binary { .. }
                | Pattern::Type { .. }
                | Pattern::Wildcard(_)
                | Pattern::Literal(..)
                | Pattern::Nil(_)
                | Pattern::Variable(_) => Vec::new(),
            };
            for child in children {
                nested(child, false, out);
            }
        }
        let mut spans = Vec::new();
        nested(pattern, true, &mut spans);
        let hint = match position {
            PatternPosition::Arm => "read a part that may be missing in a `match:` of its own",
            PatternPosition::DestructureTarget => {
                "bind the map first, then take it apart in a second `:=`"
            }
        };
        for span in spans {
            self.diagnostics.push(
                Diagnostic::error(
                    "optional keys are supported only in a top-level map pattern",
                    span,
                )
                .with_hint(hint),
            );
        }
    }

    /// Parses a map destructuring pattern: `#{key => value, ...}`
    ///
    /// Keys must be symbol literals (`#key`) or string literals (`"key"`).
    /// Bare lowercase identifiers are a compile error; use `#key` instead.
    /// Values may be variable identifiers, `_` wildcards, type patterns,
    /// literals (for equality matching in `match:` arms), or, for a required
    /// key in a `match:` arm, map patterns (ADR 0173).
    ///
    /// A key may be marked optional with a leading `?` and given a constant
    /// default with a trailing `= literal` (ADR 0155):
    /// `#{#id => id, ?#port => port = 80}`.
    fn parse_map_pattern(&mut self) -> Pattern {
        let start = self
            .expect(&TokenKind::MapOpen, "Expected '#{'")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        let mut pairs: Vec<MapPatternPair> = Vec::new();
        // The `?` split off a `,?` separator, applied to the next pair.
        let mut pending_optional: Option<Span> = None;
        // The comments between the pairs, kept like a map literal's
        // (BT-6302).
        let mut slots = LiteralCommentSlots::default();
        let open_idx = self.current.saturating_sub(1);

        if !self.check(&TokenKind::RightBrace) {
            loop {
                if self.is_at_end() {
                    break;
                }
                let item_comments = self.collect_literal_item_leading(&slots, open_idx);
                let pair_start = self.current_token().span();
                let optional = pending_optional.take().or_else(|| {
                    matches!(self.current_kind(), TokenKind::BinarySelector(s) if s.as_str() == "?")
                        .then(|| self.advance().span())
                });
                let key_opt = self.parse_map_pattern_key();

                if !matches!(self.current_kind(), TokenKind::FatArrow) {
                    let bad = self.advance();
                    self.diagnostics.push(Diagnostic::error(
                        "Expected '=>' after map pattern key",
                        bad.span(),
                    ));
                    break;
                }
                self.advance(); // consume '=>'

                let diagnostics_before = self.diagnostics.len();
                let value = self.parse_map_pattern_value();
                let value_is_valid = self.diagnostics.len() == diagnostics_before;
                let default = self.parse_map_pattern_default();
                if let Some(question) = optional {
                    // A rejected value is recovered as `_`, which this check
                    // would report a second time.
                    if value_is_valid {
                        self.check_optional_map_value(&value, default.as_ref(), question);
                    }
                } else if let Some((_, default_span)) = &default {
                    // `?` would not help a nested map, which needs a required key.
                    let hint = if matches!(value, Pattern::Map { .. }) {
                        "remove the default, and let another arm handle a missing key"
                    } else {
                        "mark the key optional with `?`, e.g. `?#k => v = 0`"
                    };
                    self.diagnostics.push(
                        Diagnostic::error("only an optional key can have a default", *default_span)
                            .with_hint(hint),
                    );
                }
                // Only push the pair if the key was valid; skip error-recovery pairs
                // so downstream passes don't see a synthetic `#_` lookup key.
                if let Some(key) = key_opt {
                    let end = default.as_ref().map_or(value.span(), |(_, sp)| *sp);
                    let pair_span = optional.unwrap_or(pair_start).merge(end);
                    self.check_mixed_optional_duplicate(
                        &pairs,
                        &key,
                        optional.is_some(),
                        pair_span,
                    );
                    pairs.push(MapPatternPair {
                        key,
                        value,
                        optional,
                        default,
                        span: pair_span,
                    });
                    slots.items.push(item_comments);
                }
                let item_end = self.current - 1;

                match self.current_kind() {
                    TokenKind::BinarySelector(s) if s.as_str() == "," => {
                        self.advance();
                        self.collect_literal_item_trailing(&mut slots, item_end);
                        if self.check(&TokenKind::RightBrace) {
                            break; // trailing comma
                        }
                    }
                    // `,?` lexes as one binary selector: split off the `?`.
                    TokenKind::BinarySelector(s) if s.as_str() == ",?" => {
                        pending_optional = Some(self.advance().span());
                        self.collect_literal_item_trailing(&mut slots, item_end);
                    }
                    _ => {
                        self.collect_literal_item_trailing(&mut slots, item_end);
                        break;
                    }
                }
            }
        }

        if self.check(&TokenKind::RightBrace) {
            self.collect_literal_closing(&mut slots, open_idx);
        }

        let end = self
            .expect(&TokenKind::RightBrace, "Expected '}' to close map pattern")
            .map_or(start, |t: Token| t.span());

        let span = start.merge(end);
        self.record_literal_comments(span, slots);
        Pattern::Map { pairs, span }
    }

    /// Parses the `= default` after an optional map-pattern value (ADR 0155),
    /// if there is one. A default is a scalar constant: a number (negative
    /// too), string, symbol, character, `nil`, `true`, `false`, `#()` or
    /// `#{}`. Anything else is reported and skipped up to the next `,` / `}`.
    fn parse_map_pattern_default(&mut self) -> Option<(MapPatternDefault, Span)> {
        let negative = match self.current_kind() {
            TokenKind::BinarySelector(s) if s.as_str() == "=" => false,
            // `=-1` lexes `=-` as one binary selector: split off the `-`.
            TokenKind::BinarySelector(s) if s.as_str() == "=-" => true,
            _ => return None,
        };
        let eq_span = self.advance().span();
        let negative = negative
            || (matches!(self.current_kind(), TokenKind::BinarySelector(s) if s.as_str() == "-")
                && matches!(
                    self.peek_kind(),
                    Some(TokenKind::Integer(_) | TokenKind::Float(_))
                )
                && {
                    self.advance();
                    true
                });
        let value_span = self.current_token().span();
        let parsed = match self.current_kind() {
            TokenKind::Integer(_) | TokenKind::Float(_) => {
                let expr = self.parse_literal();
                match expr {
                    Expression::Literal(lit, span) => Some((
                        MapPatternDefault::Literal(if negative { lit.negated() } else { lit }),
                        span,
                    )),
                    _ => None,
                }
            }
            _ if negative => None,
            TokenKind::String(_) | TokenKind::Symbol(_) | TokenKind::Character(_) => {
                match self.parse_literal() {
                    Expression::Literal(lit, span) => Some((MapPatternDefault::Literal(lit), span)),
                    _ => None,
                }
            }
            TokenKind::Identifier(name)
                if is_value_word(name) && Self::ends_map_pattern_entry(self.peek_kind()) =>
            {
                let default = match name.as_str() {
                    "nil" => MapPatternDefault::Nil,
                    "true" => MapPatternDefault::True,
                    _ => MapPatternDefault::False,
                };
                Some((default, self.advance().span()))
            }
            TokenKind::ListOpen if matches!(self.peek_kind(), Some(TokenKind::RightParen)) => {
                self.advance();
                let end = self.advance().span();
                Some((
                    MapPatternDefault::Literal(Literal::List(Vec::new())),
                    value_span.merge(end),
                ))
            }
            TokenKind::MapOpen if matches!(self.peek_kind(), Some(TokenKind::RightBrace)) => {
                self.advance();
                let end = self.advance().span();
                Some((MapPatternDefault::EmptyMap, value_span.merge(end)))
            }
            _ => None,
        };
        let parsed = parsed.filter(|_| Self::ends_map_pattern_entry(Some(self.current_kind())));
        if let Some((default, span)) = parsed {
            return Some((default, if negative { eq_span.merge(span) } else { span }));
        }
        let bad = self.skip_to_map_pattern_entry_end(value_span);
        self.diagnostics.push(
            Diagnostic::error("the default of an optional key must be a literal", bad).with_hint(
                "use a number, string, symbol, character, nil, true, false, #() or #{}; \
                 for a computed default, bind the key without one and use `ifNil:`",
            ),
        );
        None
    }

    /// Whether `kind` can follow a complete map-pattern entry.
    fn ends_map_pattern_entry(kind: Option<&TokenKind>) -> bool {
        matches!(kind, None | Some(TokenKind::RightBrace | TokenKind::Eof))
            || matches!(kind, Some(TokenKind::BinarySelector(s)) if s.as_str() == "," || s.as_str() == ",?")
    }

    /// Skips a bad value up to the end of its entry in the enclosing map
    /// pattern, and answers the span skipped (at least `from`).
    ///
    /// A group with its closers in order is skipped whole. Of any other only
    /// the opener is, so a half-typed `(a}` ends at the `}`. The skip also ends
    /// at what no value has outside a group: the `->` or `;` of the arm, a
    /// closer, or the next member of the class.
    fn skip_to_map_pattern_entry_end(&mut self, from: Span) -> Span {
        let mut span = from;
        // After one broken group the later openers are not scanned for their
        // closers, which would take time quadratic in their number.
        let mut broken = false;
        loop {
            let kind = self.current_kind();
            if Self::ends_map_pattern_entry(Some(kind))
                || kind.is_closing_bracket()
                || matches!(kind, TokenKind::Arrow | TokenKind::Semicolon)
                || self.is_at_end()
                || self.is_at_next_member_line()
            {
                return span;
            }
            let opens_group = kind.is_opening_bracket() || *kind == TokenKind::LtLt;
            let group = if broken || !opens_group {
                None
            } else {
                let group = self.balanced_group_len();
                broken = group.is_none();
                group
            };
            for _ in 0..group.unwrap_or(1) {
                span = span.merge(self.advance().span());
            }
        }
    }

    /// Reports an optional key's value that is not a binding (ADR 0155): a
    /// literal or a map pattern is an error, a bare `_` tests nothing (warning), and a
    /// default needs a name to bind.
    fn check_optional_map_value(
        &mut self,
        value: &Pattern,
        default: Option<&(MapPatternDefault, Span)>,
        question: Span,
    ) {
        match value {
            Pattern::Variable(_) => {}
            Pattern::Type { binding, .. } if binding.name != "_" => {}
            Pattern::Type { .. } => {
                if let Some((_, span)) = default {
                    self.diagnostics.push(Diagnostic::error(
                        "a default needs a name to bind; `_ :: T` binds nothing",
                        *span,
                    ));
                }
            }
            Pattern::Wildcard(span) => {
                self.diagnostics.push(
                    Diagnostic::warning(
                        "an optional key bound to `_` has no effect",
                        question.merge(*span),
                    )
                    .with_hint("remove the entry"),
                );
            }
            // Only in an arm: a `:=` target reports any nested map.
            Pattern::Map { span, .. } => {
                self.diagnostics.push(
                    Diagnostic::error(
                        "an optional key must bind a variable or a type pattern, not a map pattern",
                        *span,
                    )
                    .with_hint("make the key required, and let another arm handle its absence"),
                );
            }
            other => {
                // A `:=` takes no literal for a required key either.
                let hint = if self.pattern_position == PatternPosition::DestructureTarget {
                    "bind it and compare, or use a `match:` arm with the key as required"
                } else {
                    "match the key as required, or bind it and compare"
                };
                self.diagnostics.push(
                    Diagnostic::error(
                        "an optional key must bind a variable or a type pattern, not a literal",
                        other.span(),
                    )
                    .with_hint(hint),
                );
            }
        }
    }

    /// Reports a key that is both required and optional in one map pattern.
    fn check_mixed_optional_duplicate(
        &mut self,
        pairs: &[MapPatternPair],
        key: &MapPatternKey,
        optional: bool,
        span: Span,
    ) {
        if pairs
            .iter()
            .any(|p| &p.key == key && p.is_optional() != optional)
        {
            self.diagnostics.push(Diagnostic::error(
                "a key cannot be both required and optional in one map pattern",
                span,
            ));
        }
    }

    /// Parses a constructor pattern: `UpperCaseIdent keyword: binding ...`
    ///
    /// Example: `Result ok: v`, `Result error: _`, `Result ok: 42`
    ///
    /// The class identifier must start with an uppercase letter. Each `keyword: binding`
    /// pair names one constructor argument. The binding is a variable, wildcard,
    /// literal, or a nested tuple / map pattern — not an
    /// arbitrary expression.
    fn parse_constructor_pattern(&mut self) -> Pattern {
        let class_token = self.advance(); // consume uppercase class identifier
        let start = class_token.span();
        let TokenKind::Identifier(class_name) = class_token.into_kind() else {
            unreachable!("parse_constructor_pattern called on non-identifier token")
        };
        let class = Identifier::new(class_name, start);

        let mut keywords: Vec<(Identifier, Pattern)> = Vec::new();
        let mut end_span = start;

        while let TokenKind::Keyword(kw) = self.current_kind() {
            // `when:` is the guard keyword for match arms — stop here so the
            // enclosing match arm parser can handle the guard clause.
            if kw.as_str() == "when:" {
                break;
            }
            let kw_name = kw.clone();
            let kw_span = self.current_token().span();
            self.advance(); // consume keyword
            let binding = self.parse_constructor_binding();
            if let Some(bad) = Self::unsupported_nested_pattern(&binding) {
                self.diagnostics.push(Diagnostic::error(
                    "array and binary patterns cannot be nested inside a constructor pattern \
                     (bind the value and destructure it in the arm body instead)"
                        .to_string(),
                    bad,
                ));
            }
            end_span = binding.span();
            keywords.push((Identifier::new(kw_name, kw_span), binding));
        }

        if keywords.is_empty() {
            // Shouldn't happen (we only enter this function when peek is Keyword),
            // but produce a sensible error rather than panicking.
            self.diagnostics.push(Diagnostic::error(
                "Constructor pattern requires at least one keyword argument (e.g. `Result ok: v`)"
                    .to_string(),
                start,
            ));
        }

        Pattern::Constructor {
            class,
            keywords,
            span: start.merge(end_span),
        }
    }

    /// Span of the first array/binary sub-pattern nested anywhere inside a
    /// constructor binding (codegen cannot lower these inside a composite
    /// native pattern), or `None`.
    fn unsupported_nested_pattern(pattern: &Pattern) -> Option<Span> {
        match pattern {
            Pattern::Array { span, .. } | Pattern::Binary { span, .. } => Some(*span),
            Pattern::Tuple { elements, .. } => {
                elements.iter().find_map(Self::unsupported_nested_pattern)
            }
            Pattern::Map { pairs, .. } => pairs
                .iter()
                .find_map(|p| Self::unsupported_nested_pattern(&p.value)),
            _ => None,
        }
    }

    /// Parses the binding position of a constructor pattern argument.
    ///
    /// Accepts: wildcard `_`, variable identifier, `nil` (the `Pattern::Nil`
    /// literal), a nested tuple `{...}` or map `#{...}` pattern (BT-5277), or a literal (integer, float, string, symbol, or
    /// negative number like `-1`). Bare `true`/`false` are rejected with a
    /// diagnostic rather than parsed as a variable binding — see
    /// the dedicated match arm below for why. A trailing `:: ClassName` on
    /// `nil`, `true`/`false`, or a plain variable binding is consumed and
    /// rejected with a single diagnostic rather than left to cascade.
    fn parse_constructor_binding(&mut self) -> Pattern {
        match self.current_kind() {
            TokenKind::Identifier(name) if name.as_str() == "_" => self.parse_discard_pattern(),
            // `nil` binding: mirrors `parse_pattern`'s top-level
            // `nil` handling — `nil` is a reserved identifier, not a plain
            // variable name, so `Result ok: nil` must test the wrapped value
            // *is* nil (`Pattern::Nil`), not bind a variable named `nil`
            // that matches unconditionally.
            //
            // A trailing `:: ClassName` (e.g. `nil :: SomeClass`) is
            // consumed and rejected here too — `nil` already fully
            // determines the match, and leaving `::
            // ClassName` unconsumed would desync the constructor-pattern
            // keyword loop and cascade into a second "Expected '->' after
            // pattern" diagnostic, exactly like the `true`/`false` and
            // generic-identifier arms below.
            TokenKind::Identifier(name) if name.as_str() == "nil" => self.parse_nil_pattern(
                "a 'nil' pattern cannot have a type annotation in a constructor binding position ('nil :: ClassName' is not allowed here)",
            ),
            // Bare `true`/`false` binding: falling through to the generic variable-binding
            // arm below would silently parse `Result ok: true` as
            // `Pattern::Variable(Identifier{name: "true"})` — an
            // unconditional catch-all that matches *any* wrapped value, not
            // a boolean-literal test. The diagnostic points at the
            // guard-clause idiom (`x :: True` also works, BT-5294), which is supported
            // (`Result ok: v when: [v =:= true]`) — spelled with the
            // explicit `=:=` (strict equality, per
            // `docs/beamtalk-language-features.md`'s Equality section)
            // rather than a bare `v`/`v not`, since a bare guard variable
            // reads as a truthiness check to anyone unfamiliar with Erlang's
            // guard semantics (a bare guard variable *does* require the
            // exact atom `true` — no other value passes — but `=:=` says so
            // without relying on that knowledge).
            //
            // A trailing `:: ClassName` (e.g. `true :: Boolean`) is consumed
            // here too — otherwise the unconsumed `::`/class-name
            // would surface as a second, spurious "Expected '->' after
            // pattern" diagnostic, exactly the cascade the generic-identifier
            // arm below was fixed to avoid.
            TokenKind::Identifier(name) if name.as_str() == "true" || name.as_str() == "false" => {
                self.parse_bare_boolean_pattern(|name| {
                    let guard_example = if name == "true" {
                        "v =:= true"
                    } else {
                        "v =:= false"
                    };
                    format!(
                        "bare '{name}' in a constructor pattern binding always matches — it binds any value to a variable named '{name}', it does not test for the boolean literal '{name}' (bind a variable and test it in a guard clause instead, e.g. 'Result ok: v when: [{guard_example}]')"
                    )
                })
            }
            // Variable binding, or a type pattern `Result ok: n :: Integer`
            // (BT-5294): a runtime class test of the wrapped value, lowered
            // after the constructor shape matches.
            TokenKind::Identifier(_) => self.parse_binding_pattern(),
            // Nested destructuring patterns (BT-5277): `Result ok: {a, b}`,
            // `Result ok: #{#k => v}`. These are self-delimiting, so they
            // cannot swallow the next constructor keyword or the arm's `->`.
            // Array (`#[...]`) and binary (`<<...>>`) sub-patterns are not
            // accepted: codegen cannot lower them inside a composite native
            // pattern (see `generate_pattern`), so reject them here.
            //
            // Literals and nested tuple/map patterns:
            TokenKind::Integer(_)
            | TokenKind::Float(_)
            | TokenKind::String(_)
            | TokenKind::Character(_)
            | TokenKind::Symbol(_)
            | TokenKind::LeftBrace
            | TokenKind::MapOpen => self.parse_pattern(),
            // Negative numeric literals: `-1`, `-3.14`
            TokenKind::BinarySelector(op) if op.as_str() == "-" => self.parse_pattern(),
            _ => {
                let span = self.current_token().span();
                self.diagnostics.push(Diagnostic::error(
                    "Expected variable, '_', literal, or '{...}' or '#{...}' pattern after constructor keyword".to_string(),
                    span,
                ));
                Pattern::Wildcard(span)
            }
        }
    }
}
