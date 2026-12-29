// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Expression parsing for Beamtalk.
//!
//! This module contains all expression parsing methods extracted from the main
//! `Parser` implementation. Expression parsing handles:
//!
//! - Return statements (`^`)
//! - Assignment (`:=`)
//! - Message sends (unary, binary, keyword)
//! - Cascade expressions (`;`)
//! - Literals (numbers, strings, symbols, characters)
//! - Blocks (`[...]`)
//! - Collection literals (map, list, array, tuple) live in `literals.rs`
//! - Parenthesized expressions
//! - Field access (`object.field`)

use crate::ast::{
    Block, BlockParameter, CascadeMessage, CommentAttachment, Expression, ExpressionStatement,
    GapComments, GapSlot, Identifier, KeywordPart, Literal, MapPair, MapPatternKey, MapPatternPair,
    MatchArm, MessageSelector, Pattern, StringSegment,
};
use crate::source_analysis::{Span, Token, TokenKind, fixed_word_error};
use ecow::EcoString;

use super::patterns::PatternPosition;
use super::{Diagnostic, MAX_EXPRESSION_DEPTH, Parser, binary_binding_power};

/// Helper function for parsing integers with radix notation.
pub(super) fn parse_integer(s: &str) -> Result<i64, String> {
    match parse_integer_literal(s)? {
        Literal::Integer(value) => Ok(value),
        _ => Err(format!("Integer literal out of range: {s}")),
    }
}

/// The longest integer literal, in characters, [`parse_integer_literal`]
/// accepts.
const MAX_INTEGER_LITERAL_DIGITS: usize = 10_000;

/// Parses an integer literal token's text into a [`Literal::Integer`] when
/// it fits `i64`, else a [`Literal::BigInteger`] (BT-5182): integer literals
/// have no size limit, as BEAM integers have none.
///
/// Accepts an optional leading `-` (the lexer folds a `-` written directly
/// before the digits into the token), decimal digits, or radix notation
/// `<radix>r<digits>` with a radix from 2 to 36 (`16rFF`, `-2r1010`).
pub(crate) fn parse_integer_literal(s: &str) -> Result<Literal, String> {
    // Converting digits to decimal is quadratic in their count; no real
    // literal comes near this, and a pasted megabyte of digits must not
    // stall the parser (and with it the language server).
    if s.len() > MAX_INTEGER_LITERAL_DIGITS {
        return Err(format!(
            "Integer literal is too long ({} characters, maximum {MAX_INTEGER_LITERAL_DIGITS})",
            s.len()
        ));
    }
    let (negative, unsigned) = match s.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, s),
    };
    let (radix, digits) = if let Some((radix_str, digits)) = unsigned.split_once('r') {
        let radix = radix_str
            .parse::<u32>()
            .map_err(|_| format!("Invalid radix: {radix_str}"))?;
        if !(2..=36).contains(&radix) {
            return Err(format!("Radix must be between 2 and 36, got {radix}"));
        }
        if digits.is_empty() || !digits.chars().all(|c| c.is_digit(radix)) {
            return Err(format!("Invalid digit for radix {radix}: {digits}"));
        }
        (radix, digits)
    } else {
        if unsigned.is_empty() || !unsigned.bytes().all(|b| b.is_ascii_digit()) {
            return Err(format!("Invalid integer: {s}"));
        }
        (10, unsigned)
    };
    let magnitude = digits_to_decimal(digits, radix);
    let decimal = if negative && magnitude != "0" {
        format!("-{magnitude}")
    } else {
        magnitude
    };
    Ok(Literal::integer_from_decimal(&decimal))
}

/// The canonical decimal spelling (no sign, no leading zeros) of `digits`
/// read in `radix`; every digit must already be valid for `radix`.
fn digits_to_decimal(digits: &str, radix: u32) -> String {
    use std::fmt::Write as _;

    // Little-endian base-10^9 limbs: multiply by `radix`, add each digit.
    const LIMB: u64 = 1_000_000_000;
    let mut limbs: Vec<u64> = vec![0];
    for digit in digits.chars().filter_map(|c| c.to_digit(radix)) {
        let mut carry = u64::from(digit);
        for limb in &mut limbs {
            let value = *limb * u64::from(radix) + carry;
            *limb = value % LIMB;
            carry = value / LIMB;
        }
        while carry > 0 {
            limbs.push(carry % LIMB);
            carry /= LIMB;
        }
    }
    let mut iter = limbs.iter().rev();
    let mut out = iter.next().map_or_else(String::new, u64::to_string);
    for limb in iter {
        // Writing to a `String` cannot fail.
        let _ = write!(out, "{limb:09}");
    }
    out
}

impl Parser {
    // ========================================================================
    // Expression Parsing
    // ========================================================================

    /// Parses any expression.
    ///
    /// Entry point for expression parsing. Handles all precedence levels.
    /// Runs one nesting level deeper ([`Self::with_expression_nesting`]),
    /// which also holds the result to the tree-depth limit, so no later pass
    /// receives a tree deep enough to overflow its stack (BT-5181).
    pub(super) fn parse_expression(&mut self) -> Expression {
        self.with_expression_nesting(self.current_token().span(), |p| {
            if p.match_token(&TokenKind::Caret) {
                p.parse_return()
            } else {
                p.parse_assignment()
            }
        })
    }

    /// Parses a return statement.
    fn parse_return(&mut self) -> Expression {
        let start = self.tokens[self.current - 1].span();
        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, Self::parse_assignment));
        let end = value.span();
        let span = start.merge(end);

        Expression::Return { value, span }
    }

    /// Parses, with `parse`, the value after a just-consumed `:=`, `^`, `=`
    /// or keyword, filing the comments written before it under `slot`
    /// (BT-5183).
    pub(super) fn parse_after_gap(
        &mut self,
        slot: GapSlot,
        parse: impl FnOnce(&mut Self) -> Expression,
    ) -> Expression {
        let gap = self.gap_before_current();
        self.parse_with_gap(gap, slot, parse)
    }

    /// Parses a value with `parse`, filing `gap` (the comments written just
    /// before it) under `slot`, anchored at the value's first token — but
    /// only when a value starting there was parsed. In broken code
    /// (`foo:` with its argument missing) the next token starts the next
    /// statement, and the comments before it are that statement's.
    fn parse_with_gap(
        &mut self,
        gap: GapComments,
        slot: GapSlot,
        parse: impl FnOnce(&mut Self) -> Expression,
    ) -> Expression {
        let anchor = self.current_token().span().start();
        let value = parse(self);
        if !value.is_error() && value.span().start() == anchor {
            self.record_gap(anchor, slot, gap);
        }
        value
    }

    /// Parses an assignment or regular expression.
    ///
    /// Supports optional type annotations: `x :: Type := expr`.
    fn parse_assignment(&mut self) -> Expression {
        // Tuple destructuring: `{a, b} := expr`. A leading `{` is either a
        // destructure pattern or a tuple-literal expression (`{a, b} size`);
        // bounded lookahead to the matching `}` decides (ADR 0136). The
        // pattern path keeps the full pattern grammar (`x :: T`, binaries,
        // nested maps), which an expression-then-convert approach would lose.
        if self.check(&TokenKind::LeftBrace) && self.leading_brace_is_destructure() {
            return self.parse_tuple_destructure();
        }

        // Annotated array/map destructure: `#[a :: Integer, b] := expr`,
        // `#{#k => v :: Integer} := expr` (BT-5284). The expression-then-
        // convert path below cannot carry `x :: T`, so a collection literal
        // that holds a `::` before its `:=` goes through the pattern parser.
        // List-pattern destructure (BT-5301): `#(h | t) := xs`, `#() := xs`
        // and `#(a :: Integer, b) := xs` also need the pattern grammar.
        if self.check(&TokenKind::ListOpen) && self.leading_list_is_pattern_destructure() {
            return self.parse_list_destructure();
        }

        if matches!(
            self.current_kind(),
            TokenKind::ArrayOpen | TokenKind::MapOpen
        ) && self.leading_collection_is_typed_destructure()
        {
            return self.parse_pattern_destructure();
        }

        let expr = self.parse_cascade();

        // Check for type-annotated assignment: `identifier :: Type := expr`
        if matches!(self.current_kind(), TokenKind::DoubleColon) {
            // Only identifiers may carry a local type annotation.
            // Destructuring (`{a, b} :: Type := ...`) is not supported yet.
            if matches!(expr, Expression::Identifier(_)) {
                return self.parse_annotated_assignment(expr);
            }
            // Non-identifier with `::` — consume the annotation to avoid token desync
            let span = self.current_token().span();
            if expr.is_super() {
                self.report_invalid_assignment_target(&expr);
            } else {
                let message = if matches!(
                    expr,
                    Expression::TupleLiteral { .. }
                        | Expression::ListLiteral { .. }
                        | Expression::ArrayLiteral { .. }
                        | Expression::MapLiteral { .. }
                ) {
                    "A type can't stand after the pattern. Put it after the names, as in `{a :: Integer, b} := …`"
                } else {
                    "Only a local variable can have a type here. The type of a field stands where the class declares it."
                };
                self.diagnostics.push(Diagnostic::error(message, span));
            }
            self.advance(); // consume `::`
            let _ = self.parse_type_annotation();
            if self.match_token(&TokenKind::Assign) {
                let value = self.parse_cascade();
                self.discard_expression(value, span);
            }
            return Expression::Error {
                message: "Type annotations on non-identifier assignments are not supported".into(),
                span,
            };
        }

        // Check for assignment operator
        if self.match_token(&TokenKind::Assign) {
            return self.parse_assign_rhs(expr);
        }

        expr
    }

    /// Parses a destructuring assignment whose pattern opens with `{`, `#[`
    /// or `#{`, through the pattern grammar (so elements may be `x :: T`).
    fn parse_pattern_destructure(&mut self) -> Expression {
        let start = self.current_token().span();
        let pattern = self.parse_destructure_target(Self::parse_pattern);
        self.expect(
            &TokenKind::Assign,
            "Expected ':=' after destructuring pattern",
        );
        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
            p.with_expression_nesting(start, Self::parse_assignment)
        }));
        let span = start.merge(value.span());
        Expression::DestructureAssignment {
            pattern,
            value,
            span,
        }
    }

    /// Parses a `#( ... ) := expr` destructure through the pattern grammar
    /// (BT-5301). Only reached when [`Self::leading_list_is_pattern_destructure`]
    /// has seen `:=` after the matching `)`.
    ///
    /// A cons pattern (`#(h | t)`) and the empty pattern `#()` stay list
    /// patterns: the value must be a list of that shape. A fixed-length
    /// pattern (`#(a :: Integer, b)`) is the positional array form, like
    /// unannotated `#(a, b) := xs`: it reads a List or an Array of exactly
    /// that length (BT-5831), so annotating an element never changes what
    /// matches. It may end in `...rest` like `#(a, ...rest) := xs` (BT-1251)
    /// to keep a prefix.
    fn parse_list_destructure(&mut self) -> Expression {
        let start = self.current_token().span();
        let pattern = self.parse_destructure_target(|parser| {
            // The nesting guard `parse_pattern` puts around every pattern.
            match parser.with_nesting(
                start,
                |p| Pattern::Wildcard(start.merge(p.skip_bracketed_group())),
                Self::parse_list_destructure_pattern,
            ) {
                Pattern::List {
                    elements,
                    tail: None,
                    span,
                } if !elements.is_empty() => Pattern::Array {
                    elements,
                    rest: None,
                    list_syntax: true,
                    span,
                },
                other => other,
            }
        });
        self.expect(
            &TokenKind::Assign,
            "Expected ':=' after destructuring pattern",
        );
        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
            p.with_expression_nesting(start, Self::parse_assignment)
        }));
        let span = start.merge(value.span());
        Expression::DestructureAssignment {
            pattern,
            value,
            span,
        }
    }

    /// Parses a tuple destructuring assignment (`{a, b} := expr`).
    ///
    /// Only reached when [`Self::leading_brace_is_destructure`] has seen `:=`
    /// after the matching `}`, so the `:=` is expected here.
    fn parse_tuple_destructure(&mut self) -> Expression {
        let start = self.current_token().span();
        let pattern = self.parse_destructure_target(Self::parse_tuple_pattern);
        self.expect(&TokenKind::Assign, "Expected ':=' after tuple pattern");
        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
            p.with_expression_nesting(start, Self::parse_assignment)
        }));
        let span = start.merge(value.span());
        Expression::DestructureAssignment {
            pattern,
            value,
            span,
        }
    }

    /// After `:=` has been consumed, parse the right-hand side of an assignment.
    ///
    /// Dispatches to collection destructuring, map destructuring, or simple
    /// assignment depending on the LHS expression form.
    fn parse_assign_rhs(&mut self, expr: Expression) -> Expression {
        // Array destructuring: `#[a, b] := expr`
        // List destructuring: `#(a, b) := expr`
        let list_syntax = matches!(&expr, Expression::ListLiteral { tail: None, .. });
        if let Expression::ArrayLiteral {
            elements,
            span: lhs_span,
        }
        | Expression::ListLiteral {
            elements,
            tail: None,
            span: lhs_span,
        } = &expr
        {
            return self.parse_collection_destructure(elements, *lhs_span, list_syntax);
        }

        // Map destructuring: `#{#key => var, ...} := expr`
        if let Expression::MapLiteral {
            pairs,
            span: lhs_span,
        } = &expr
        {
            return self.parse_map_destructure(pairs, *lhs_span);
        }

        // Simple assignment: `target := value`
        self.parse_simple_assignment(expr)
    }

    /// Parses a collection (array/list) destructuring assignment.
    fn parse_collection_destructure(
        &mut self,
        elements: &[Expression],
        lhs_span: Span,
        list_syntax: bool,
    ) -> Expression {
        match Self::collection_elements_to_pattern(elements, lhs_span, list_syntax) {
            Ok(mut pattern) => {
                self.reject_value_words_in_destructure(&mut pattern);
                let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
                    p.with_expression_nesting(lhs_span, Self::parse_assignment)
                }));
                let span = lhs_span.merge(value.span());
                Expression::DestructureAssignment {
                    pattern,
                    value,
                    span,
                }
            }
            Err(bad_span) => {
                self.diagnostics.push(Diagnostic::error(
                    "Destructuring patterns may only contain identifiers, '_', or literals",
                    bad_span,
                ));
                Expression::Error {
                    message: "Invalid destructuring pattern".into(),
                    span: lhs_span,
                }
            }
        }
    }

    /// Parses a map destructuring assignment.
    fn parse_map_destructure(&mut self, pairs: &[MapPair], lhs_span: Span) -> Expression {
        match self.map_pairs_to_pattern(pairs, lhs_span) {
            Ok(mut pattern) => {
                self.reject_value_words_in_destructure(&mut pattern);
                let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
                    p.with_expression_nesting(lhs_span, Self::parse_assignment)
                }));
                let span = lhs_span.merge(value.span());
                Expression::DestructureAssignment {
                    pattern,
                    value,
                    span,
                }
            }
            Err(bad_span) => {
                self.diagnostics.push(Diagnostic::error(
                    "Map destructuring: keys must be symbols or string literals, values must be identifiers, '_' or 'x :: T'",
                    bad_span,
                ));
                Expression::Error {
                    message: "Invalid map destructuring pattern".into(),
                    span: lhs_span,
                }
            }
        }
    }

    /// Reports an assignment to something that is neither a variable nor a
    /// field. `super` gets the message of the other fixed words (BT-7322).
    fn report_invalid_assignment_target(&mut self, target: &Expression) {
        let span = target.span();
        let super_error = matches!(target, Expression::Super(_))
            .then(|| fixed_word_error("super", "local variable", span))
            .flatten();
        self.diagnostics.push(super_error.unwrap_or_else(|| {
            Diagnostic::error(
                "Assignment target must be an identifier or field access",
                span,
            )
        }));
    }

    /// Parses a simple assignment (`identifier := value` or `field.access := value`).
    fn parse_simple_assignment(&mut self, expr: Expression) -> Expression {
        // Validate assignment target
        if !matches!(
            expr,
            Expression::Identifier(_) | Expression::FieldAccess { .. }
        ) {
            let span = expr.span();
            self.report_invalid_assignment_target(&expr);
            return Expression::Error {
                message: "Invalid assignment target".into(),
                span,
            };
        }

        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
            p.with_expression_nesting(expr.span(), Self::parse_assignment)
        }));
        let span = expr.span().merge(value.span());
        Expression::Assignment {
            target: Box::new(expr),
            value,
            type_annotation: None,
            span,
        }
    }

    /// Parses a type-annotated assignment: `identifier :: Type := expr`.
    ///
    /// Called when the current token is `::` and the LHS is an identifier.
    /// Consumes the `::`, parses the type annotation, expects `:=`, then
    /// parses the RHS value.
    fn parse_annotated_assignment(&mut self, target: Expression) -> Expression {
        let start = target.span();
        self.advance(); // consume `::`
        let annotation = self.parse_type_annotation();

        if !self.match_token(&TokenKind::Assign) {
            let span = self.current_token().span();
            self.diagnostics.push(Diagnostic::error(
                "Expected ':=' after type annotation in assignment",
                span,
            ));
            return Expression::Error {
                message: "Expected ':=' after type annotation".into(),
                span: start.merge(span),
            };
        }

        let value = Box::new(self.parse_after_gap(GapSlot::BeforeValue, |p| {
            p.with_expression_nesting(start, Self::parse_assignment)
        }));
        let span = start.merge(value.span());
        Expression::Assignment {
            target: Box::new(target),
            value,
            type_annotation: Some(annotation),
            span,
        }
    }

    /// Converts collection literal elements to a destructuring pattern.
    ///
    /// Returns `Ok(Pattern::Array)` if all elements are valid pattern positions
    /// (identifiers, `_`, or literals), or `Err(span)` pointing at the first
    /// invalid element. The `list_syntax` flag preserves whether the source
    /// used `#(...)` or `#[...]` delimiters.
    fn collection_elements_to_pattern(
        elements: &[Expression],
        span: Span,
        list_syntax: bool,
    ) -> Result<Pattern, Span> {
        let mut patterns = Vec::new();
        let mut rest = None;
        for elem in elements {
            if let Expression::Spread { name, span: s } = elem {
                let rest_pat = if name.name == "_" {
                    Pattern::Wildcard(*s)
                } else {
                    Pattern::Variable(name.clone())
                };
                rest = Some(Box::new(rest_pat));
                break; // rest is always last; ignore anything after
            }
            let pat = match elem {
                Expression::Identifier(id) if id.name == "_" => Pattern::Wildcard(id.span),
                Expression::Identifier(id) => Pattern::Variable(id.clone()),
                Expression::Literal(lit, s) => Pattern::Literal(lit.clone(), *s),
                _ => return Err(elem.span()),
            };
            patterns.push(pat);
        }
        Ok(Pattern::Array {
            elements: patterns,
            rest,
            list_syntax,
            span,
        })
    }

    /// Converts map literal pairs to a destructuring pattern.
    ///
    /// Returns `Ok(Pattern::Map)` if keys are symbol or string literals and values are
    /// identifiers or `_`, or `Err(span)` pointing at the first invalid element.
    /// A map as a value (ADR 0173) is reported here and read as `_`.
    fn map_pairs_to_pattern(&mut self, pairs: &[MapPair], span: Span) -> Result<Pattern, Span> {
        let mut pattern_pairs = Vec::new();
        for pair in pairs {
            // Key must be a symbol or string literal
            let key = match &pair.key {
                Expression::Literal(Literal::Symbol(s), _) => MapPatternKey::Symbol(s.clone()),
                Expression::Literal(Literal::String(s), _) => MapPatternKey::StringLit(s.clone()),
                _ => return Err(pair.key.span()),
            };
            // Value must be an identifier (variable or `_`)
            let value = match &pair.value {
                Expression::Identifier(id) if id.name == "_" => Pattern::Wildcard(id.span),
                Expression::Identifier(id) => Pattern::Variable(id.clone()),
                Expression::MapLiteral { span, .. } => {
                    self.diagnostics
                        .push(Self::nested_map_in_destructure(*span));
                    Pattern::Wildcard(*span)
                }
                _ => return Err(pair.value.span()),
            };
            pattern_pairs.push(MapPatternPair::required(key, value, pair.span));
        }
        Ok(Pattern::Map {
            pairs: pattern_pairs,
            span,
        })
    }

    /// Parses a cascade (multiple messages to the same receiver) or a
    /// pipeline (each stage sent to the previous stage's result).
    ///
    /// Syntax: `receiver message1; message2; message3` or
    /// `receiver message1 |> message2 |> message3` (ADR 0145).
    fn parse_cascade(&mut self) -> Expression {
        let head = self.parse_keyword_message();

        if self.check(&TokenKind::PipeGt) {
            let pipeline = self.parse_pipeline(head);
            if self.check(&TokenKind::Semicolon) {
                self.report_cascade_pipeline_mix();
                // Recover: parse the cascade onto the pipeline's last send
                // so its messages do not surface as stray statements.
                return self.parse_cascade_messages(pipeline);
            }
            return pipeline;
        }

        // Check if this is a cascade
        if !self.check(&TokenKind::Semicolon) {
            return head;
        }
        let cascade = self.parse_cascade_messages(head);
        if self.check(&TokenKind::PipeGt) {
            self.report_cascade_pipeline_mix();
            // Recover: consume the stages so they do not surface as a stray
            // statement; the program is in error, so the cascade is answered.
            let mark = self.pipeline_sends.len();
            let _ = self.parse_pipeline(cascade.clone());
            self.pipeline_sends.truncate(mark);
        }
        cascade
    }

    /// Reports `;` and `|>` used in one expression without parentheses
    /// (ADR 0145), at the current (offending) token.
    fn report_cascade_pipeline_mix(&mut self) {
        let span = self.current_token().span();
        self.diagnostics.push(
            Diagnostic::error(
                "cannot mix cascade `;` and pipeline `|>` in one expression; \
                 parenthesise the part you mean",
                span,
            )
            .with_hint("write `(a m1 |> m2) m3; m4`, or bind the pipeline to a local first"),
        );
    }

    /// Parses a full keyword expression: a keyword message, optionally
    /// followed by `|>` pipeline stages (ADR 0145 § Precedence and layout).
    ///
    /// This is the base for every site that must not read `;` as a cascade:
    /// string interpolation, `match:` arm bodies (where `;` ends the arm), map
    /// values and list, array and tuple elements. The `;`/`|>` mixing rule
    /// does not apply here, since `;` is not a cascade at these sites.
    pub(super) fn parse_keyword_expression(&mut self) -> Expression {
        let head = self.parse_keyword_message();
        self.parse_pipeline(head)
    }

    /// Parses `( '|>' stage )*` after `head`, building the left-nested sends
    /// it means: `recv m1 |> m2 |> m3` is `((recv m1) m2) m3` (ADR 0145).
    ///
    /// There is no pipeline node. Each stage is parsed as an ordinary keyword
    /// expression whose receiver is the previous stage's value, so the tree
    /// is the one the hand-nested form builds, with the same
    /// `receiver.span().merge(message end)` spans. The send each `|>`
    /// introduces is recorded, with the comments written before that `|>`,
    /// in `Parser::pipeline_sends`, so the unparser can print the `|>` back.
    fn parse_pipeline(&mut self, head: Expression) -> Expression {
        let mut value = head;
        let mut links = 0usize;
        let sends_mark = self.pipeline_sends.len();
        while self.check(&TokenKind::PipeGt) {
            if !self.chain_may_grow(&mut links, self.current_token().span()) {
                // Past the chain limit: consume the rest of the pipeline
                // without building it, onto an error receiver.
                self.advance(); // consume `|>`
                let mark = self.pipeline_sends.len();
                let receiver = Expression::Error {
                    message: "Expression chain too long".into(),
                    span: self.current_token().span(),
                };
                let stage = self.parse_pipeline_stage(receiver, CommentAttachment::default());
                let stage_span = stage.span();
                self.discard_expression(stage, stage_span);
                self.pipeline_sends.truncate(mark);
                continue;
            }
            // Comments between the previous stage and this `|>` attach to the
            // send this `|>` introduces (see `ast::pipeline`): an end-of-line
            // comment after the previous stage, and comments on their own
            // lines before the `|>`.
            let mut comments = self.collect_comment_attachment();
            comments.trailing = self.collect_trailing_comment();
            self.advance(); // consume `|>`
            // Comments between a trailing `|>` and the stage on a later line
            // (an end-of-line comment after the `|>`, then comments on their
            // own lines before the stage) belong to that stage too. They join
            // the leading comments, so they are kept, and the unparser prints
            // them before the `|>`.
            if let Some(after_pipe) = self.collect_trailing_comment() {
                comments.leading.push(after_pipe);
            }
            comments
                .leading
                .extend(self.collect_comment_attachment().leading);
            value = self.parse_pipeline_stage(value, comments);
        }
        if links > MAX_EXPRESSION_DEPTH {
            // The chain becomes one error node: its sends are gone.
            self.pipeline_sends.truncate(sends_mark);
        }
        self.finish_chain(value, links)
    }

    /// Parses one pipeline stage with `receiver` (the previous stage's value)
    /// supplied:
    ///
    /// ```text
    /// stage := unary-message+ binary-tail? keyword-message? | keyword-message
    /// ```
    ///
    /// So `|> keys sorted`, `|> foo at: 1` and `|> size + 1` are each one
    /// stage. This is the keyword-expression parser with the receiver
    /// supplied, not [`Self::parse_cascade_message`], which parses a single
    /// message. The keyword tail keeps `should_stop_keyword_continuation`, so
    /// a final keyword stage does not swallow the next method header.
    fn parse_pipeline_stage(
        &mut self,
        receiver: Expression,
        comments: CommentAttachment,
    ) -> Expression {
        let receiver_span = receiver.span();
        match self.current_kind() {
            TokenKind::Identifier(name) => {
                // The first unary message of a stage may sit on the line
                // after a trailing `|>`; later ones follow the usual rule.
                let selector = MessageSelector::Unary(name.clone());
                let tok = self.advance();
                let first = Expression::MessageSend {
                    receiver: Box::new(receiver),
                    selector,
                    arguments: Vec::new(),
                    is_cast: false,
                    span: receiver_span.merge(tok.span()),
                };
                self.pipeline_sends.push((first.span(), comments));
                let unary = self.parse_unary_tail(first);
                let binary = self.parse_binary_tail(unary, 0);
                self.parse_keyword_tail(binary)
            }
            TokenKind::Keyword(_) => {
                let send = self.parse_keyword_tail(receiver);
                if send.span() == receiver_span {
                    // The keyword starts the next class member, not a message.
                    self.report_missing_pipeline_stage();
                } else {
                    self.pipeline_sends.push((send.span(), comments));
                }
                send
            }
            TokenKind::BinarySelector(_) | TokenKind::Arrow | TokenKind::GtGt => {
                let token = self.current_token();
                let span = token.span();
                let operator = token.kind().to_string();
                self.diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "a pipeline stage cannot start with a binary message; \
                             write `(…) {operator} …`"
                        ),
                        span,
                    )
                    .with_hint(format!("parenthesise the left side: `(…) {operator} …`")),
                );
                // Recover: parse the binary tail so its operand does not
                // surface as a stray statement.
                let binary = self.parse_binary_tail(receiver, 0);
                self.parse_keyword_tail(binary)
            }
            _ => {
                self.report_missing_pipeline_stage();
                receiver
            }
        }
    }

    /// Reports a `|>` where an expression must start, then consumes the
    /// stages that follow so they do not surface as stray statements.
    fn parse_leading_pipe(&mut self) -> Expression {
        let span = self.current_token().span();
        let message: EcoString = "a statement cannot start with `|>`".into();
        self.diagnostics
            .push(Diagnostic::error(message.clone(), span).with_hint(
                "`|>` continues the expression before it. In a source file, a line \
             starting with `|>` continues the line above; in the REPL that line \
             was already run, so wrap the whole pipeline in `( … )` or end the \
             line above with `|>`",
            ));
        // Recover: parse the stages onto an error receiver, and drop their
        // re-sugaring entries, since the program is in error.
        let mark = self.pipeline_sends.len();
        let recovered = self.parse_pipeline(Expression::Error {
            message: message.clone(),
            span,
        });
        self.pipeline_sends.truncate(mark);
        Expression::Error {
            message,
            span: span.merge(recovered.span()),
        }
    }

    /// Reports a `|>` not followed by a message, at the current token.
    fn report_missing_pipeline_stage(&mut self) {
        let span = self.current_token().span();
        self.diagnostics.push(
            Diagnostic::error("expected a message after `|>`", span).with_hint(
                "`|>` sends a message to the previous result; it does not apply a function",
            ),
        );
    }

    /// Parses the `; message` parts of a cascade onto `receiver` (the
    /// cascade's first send); the current token is the first `;`.
    fn parse_cascade_messages(&mut self, receiver: Expression) -> Expression {
        let mut messages = Vec::new();

        // Each message follows a `;`. The comments on either side of the
        // `;` are filed against the message after it (BT-5183).
        while self.check(&TokenKind::Semicolon) {
            let gap = self.gaps_around_current();
            self.advance();
            let anchor = self.current_token().span().start();
            self.record_gap(anchor, GapSlot::BeforeCascadeMessage, gap);
            let message = self.parse_cascade_message();
            messages.push(message);
        }

        self.report_trailing_cascade_messages();

        let last_span = messages.last().map_or(receiver.span(), |m| m.span);
        let span = receiver.span().merge(last_span);

        Expression::Cascade {
            receiver: Box::new(receiver),
            messages,
            span,
        }
    }

    /// Reports message tokens left on the same line after the last cascade
    /// part (BT-4508).
    ///
    /// A cascade part is exactly one message, so in `x foo; size reversed`
    /// the `reversed` cannot continue the `size` part. Without this check it
    /// would silently start a new statement and the program would mean
    /// something else. A message token on a *new* line is left alone: it
    /// starts the next statement as usual.
    ///
    /// The trailing chain is consumed (unary, binary and keyword messages on
    /// the same line) so that it does not produce follow-up diagnostics as a
    /// stray statement.
    fn report_trailing_cascade_messages(&mut self) {
        let is_message_start = |kind: &TokenKind| {
            matches!(
                kind,
                TokenKind::Identifier(_)
                    | TokenKind::Keyword(_)
                    | TokenKind::BinarySelector(_)
                    | TokenKind::Arrow
                    | TokenKind::GtGt
            )
        };
        if self.current_token().has_leading_newline() || !is_message_start(self.current_kind()) {
            return;
        }

        let start = self.current_token().span();
        let mut end = start;
        while !self.current_token().has_leading_newline() {
            match self.current_kind() {
                TokenKind::Identifier(_) => end = self.advance().span(),
                TokenKind::BinarySelector(_) | TokenKind::Arrow | TokenKind::GtGt => {
                    self.advance();
                    end = self.parse_unary_message().span();
                }
                TokenKind::Keyword(_) => {
                    self.advance();
                    end = self.parse_binary_message().span();
                }
                _ => break,
            }
        }

        self.diagnostics.push(
            Diagnostic::error(
                "A cascade part is a single message; this message would not be sent to the \
                 result of the cascade part before it",
                start.merge(end),
            )
            .with_hint(
                "parenthesise the chain, as in `(x size) reversed`, or start a new statement \
                 on a new line",
            ),
        );
    }

    /// Parses a single message in a cascade.
    ///
    /// This can be a unary, binary, or keyword message.
    fn parse_cascade_message(&mut self) -> CascadeMessage {
        let start_span = self.current_token().span();

        // Try keyword message first
        if matches!(self.current_kind(), TokenKind::Keyword(_)) {
            let mut keywords = Vec::new();
            let mut arguments = Vec::new();
            // Mirrors parse_keyword_message's own continuation_indent —
            // without this, a keyword on a new line that actually starts the next
            // sibling class member (e.g. `nextMethod: x => ...` right after this
            // cascade message) gets silently swallowed as another keyword part of
            // THIS message instead of stopping here.
            let mut continuation_indent: Option<usize> = None;

            while let TokenKind::Keyword(keyword) = self.current_kind() {
                if self.should_stop_keyword_continuation(
                    &mut continuation_indent,
                    !keywords.is_empty(),
                ) {
                    break;
                }
                let keyword = keyword.clone();
                let span = self.current_token().span();
                // The gap before the first keyword is the cascade's own,
                // recorded around its `;` (BT-5183).
                if !keywords.is_empty() {
                    let gap = self.gap_before_current();
                    self.record_gap(span.start(), GapSlot::BeforeKeyword, gap);
                }
                keywords.push(KeywordPart::new(keyword, span));
                self.advance();

                // Parse argument (which is a binary message), after any
                // comments between the keyword and it (BT-5183).
                arguments
                    .push(self.parse_after_gap(GapSlot::AfterKeyword, Self::parse_binary_message));
            }

            if keywords.is_empty() {
                // The very first keyword token was itself a class-member boundary
                // (e.g. a stray trailing `;` in a cascade immediately followed by
                // the next sibling method) — there is no message here to parse.
                self.error("Expected message selector in cascade");
                return CascadeMessage::new(
                    MessageSelector::Unary("error".into()),
                    Vec::new(),
                    start_span,
                );
            }

            let end_span = arguments.last().map_or(start_span, Expression::span);
            let span = start_span.merge(end_span);

            return CascadeMessage::new(MessageSelector::Keyword(keywords), arguments, span);
        }

        // Try binary message (including Arrow `->` as binary selector, ADR 0047)
        // and GtGt (`>>`) as the method lookup binary operator.
        let binary_op = match self.current_kind() {
            TokenKind::BinarySelector(op) => Some(op.clone()),
            TokenKind::Arrow => Some("->".into()),
            TokenKind::GtGt => Some(">>".into()),
            _ => None,
        };
        if let Some(op) = binary_op {
            let selector = MessageSelector::Binary(op);
            // Only the comments after the operator: those before it (after
            // the `;`) are the cascade's own gap (BT-5183).
            let gap = self.gap_before(self.current + 1);
            self.advance();
            let arg = self.parse_with_gap(
                gap,
                GapSlot::AroundBinaryOperator,
                Self::parse_unary_message,
            );
            let span = start_span.merge(arg.span());
            return CascadeMessage::new(selector, vec![arg], span);
        }

        // Try unary message
        if let TokenKind::Identifier(name) = self.current_kind() {
            let selector = MessageSelector::Unary(name.clone());
            let tok = self.advance();
            let span = start_span.merge(tok.span());
            return CascadeMessage::new(selector, Vec::new(), span);
        }

        // Error - expected a message
        if self.is_at_end() {
            self.report_missing_at_end("a message");
        } else {
            self.error("Expected message selector in cascade");
        }
        CascadeMessage::new(
            MessageSelector::Unary("error".into()),
            Vec::new(),
            start_span,
        )
    }

    /// Returns true if the parser should stop consuming further
    /// keyword parts of the keyword message currently being parsed, because the
    /// current token — a `Keyword` with a leading newline — actually begins a new
    /// sibling class member (or, outside a class body, a new top-level construct)
    /// rather than continuing this message across multiple lines.
    ///
    /// Shared by `parse_keyword_message`'s own multi-keyword loop and
    /// `parse_cascade_message`'s keyword-message branch — both parse a sequence of
    /// `keyword: arg` parts and must stop at the same class-member boundary.
    /// Without this check, a keyword on a new line that is actually the start
    /// of the next sibling method (e.g. `nextMethod: x => ...` right after a
    /// cascade message) would be silently swallowed as another keyword part
    /// of the cascade message instead.
    ///
    /// `continuation_indent` must be a `&mut Option<usize>` local to the caller's
    /// own keyword-parsing loop (each loop tracks its own establishment of "how
    /// deep is a genuine continuation line for THIS message"). `has_prior_keywords`
    /// mirrors `parse_keyword_message`'s pre-existing `!keywords.is_empty()` guard
    /// for the outside-class-body lookahead path.
    fn should_stop_keyword_continuation(
        &self,
        continuation_indent: &mut Option<usize>,
        has_prior_keywords: bool,
    ) -> bool {
        if !self.current_token().has_leading_newline() {
            return false;
        }
        if self.in_class_body && self.in_method_body {
            // Inside a class method body: use indentation comparison. Relies on
            // the canonical ≤ 2 column invariant for class members.
            let current_indent = self.current_token().indentation_after_newline();
            match *continuation_indent {
                None => {
                    // First keyword on a new line for this message. Stop
                    // immediately if it is at the class-member level (col ≤ 2),
                    // otherwise record it as the continuation level.
                    let col = current_indent.unwrap_or(0);
                    if col <= 2 {
                        return true;
                    }
                    *continuation_indent = Some(col);
                    false
                }
                Some(ci) => {
                    // Treat None as col 0: a token with no indentation info (or a
                    // col-0 newline) is shallower than any continuation.
                    let ind = current_indent.unwrap_or(0);
                    ind < ci
                }
            }
        } else {
            // Outside a class method body: original lookahead-based check.
            //
            // Known asymmetry: unlike parse_keyword_message, which has an explicit
            // pre-loop guard for this same path, this helper alone can't stop on
            // the very *first* keyword when has_prior_keywords is false (a cascade
            // followed by a would-be method definition outside any class body).
            // Not believed reachable — a cascade directly followed by a top-level
            // method definition isn't a real construct — so left as-is rather than
            // adding an unreachable-in-practice pre-loop guard to this helper too.
            has_prior_keywords && self.is_at_method_definition()
        }
    }

    /// Parses a keyword message (lowest precedence).
    pub(super) fn parse_keyword_message(&mut self) -> Expression {
        let receiver = self.parse_binary_message();
        self.parse_keyword_tail(receiver)
    }

    /// Parses an optional keyword message sent to an already-parsed
    /// `receiver`, answering `receiver` itself when no keyword message
    /// follows (or the keyword starts the next class member).
    fn parse_keyword_tail(&mut self, receiver: Expression) -> Expression {
        // Check if this is a keyword message.
        // A keyword token can never validly start a new statement on its own
        // (it always requires a receiver), so a keyword on a new line is
        // unambiguously a continuation of the previous expression.
        // The one exception is a keyword that begins a method definition
        // (`keyword: param =>`), which must not be consumed as a continuation.
        //
        // Inside a class method body `is_at_method_definition()` produces
        // false positives: its lookahead scans all continuation keyword lines plus
        // the next method's `-> Type =>`, making the whole sequence look like a
        // single keyword method definition.  Method definitions cannot nest inside
        // method bodies, so for the class-body case we use indentation instead:
        // class body members are always indented 2 spaces, so any keyword at
        // col ≤ 2 signals a sibling method definition, not a continuation.
        if !matches!(self.current_kind(), TokenKind::Keyword(_)) {
            return receiver;
        }
        if self.current_token().has_leading_newline() {
            if self.in_class_body && self.in_method_body {
                // Inside a class method body: stop at the class member boundary.
                //
                // Beamtalk canonical formatting (enforced by `beamtalk fmt`) always
                // places class body members at column 0–2 and continuation keywords
                // deeper than that.  We rely on this invariant here rather than a
                // wide-lookahead `is_at_method_definition()` call, which can span
                // into the next sibling method's `-> Type =>` annotation and produce
                // false positives. Non-canonically-indented source (e.g.
                // members at col 4) should be formatted with `beamtalk fmt` first.
                let col = self
                    .current_token()
                    .indentation_after_newline()
                    .unwrap_or(0);
                if col <= 2 {
                    return receiver;
                }
            } else if !self.in_method_body && (self.is_at_method_definition() || self.in_class_body)
            {
                // Outside a method body: original lookahead-based check.
                return receiver;
            } else if self.in_method_body && !self.in_class_body && self.is_at_method_definition() {
                // Inside a standalone method body (not a class): original check.
                return receiver;
            }
        }

        // Special handling for `match:` / `matchExhaustive:` — both produce
        // Expression::Match; the latter sets `exhaustive: true`
        // (ADR 0106: opt-in asserted exhaustiveness).
        if matches!(self.current_kind(), TokenKind::Keyword(k)
            if k.as_str() == "match:" || k.as_str() == "matchExhaustive:")
            && self.peek_at(1) == Some(&TokenKind::LeftBracket)
        {
            let exhaustive = matches!(self.current_kind(), TokenKind::Keyword(k) if k.as_str() == "matchExhaustive:");
            // Comments between the receiver and `match:` (BT-5183).
            let gap = self.gap_before_current();
            self.record_gap(receiver.span().end(), GapSlot::BeforeMatch, gap);
            return self.parse_match_expression(receiver, exhaustive);
        }

        // Parse keyword message
        let mut keywords = Vec::new();
        let mut arguments = Vec::new();
        // When inside a class method body, track the indentation of the
        // first keyword that appears on a new line.  Any subsequent keyword at a
        // *lesser* indentation is at the class-member level (col ≤ 2) and signals
        // the start of a sibling method definition rather than a continuation.
        // Outside class method bodies the original `is_at_method_definition()`
        // lookahead is used (methods cannot nest anyway).
        let mut continuation_indent: Option<usize> = None;

        while let TokenKind::Keyword(keyword) = self.current_kind() {
            if self.should_stop_keyword_continuation(&mut continuation_indent, !keywords.is_empty())
            {
                break;
            }
            let span = self.current_token().span();
            keywords.push(KeywordPart::new(keyword.clone(), span));
            // Comments between the receiver or previous argument and this
            // keyword (BT-5183).
            let gap = self.gap_before_current();
            self.record_gap(span.start(), GapSlot::BeforeKeyword, gap);
            self.advance();

            // Parse argument (which is a binary message), after any
            // comments between the keyword and it (BT-5183).
            arguments.push(self.parse_after_gap(GapSlot::AfterKeyword, Self::parse_binary_message));
        }

        // Safety: the pre-loop guard above returns early for any leading-newline
        // boundary keyword, so the `TokenKind::Keyword` check at the top of this
        // function plus that guard together guarantee the while loop consumes at
        // least one keyword part, making `arguments` non-empty here.
        let span = receiver.span().merge(arguments.last().unwrap().span());

        Expression::MessageSend {
            receiver: Box::new(receiver),
            selector: MessageSelector::Keyword(keywords),
            arguments,
            is_cast: false,
            span,
        }
    }

    /// Parses a binary message with standard math precedence using Pratt parsing.
    ///
    /// Unlike traditional Smalltalk (which is strictly left-to-right),
    /// Beamtalk binary messages follow standard operator precedence:
    /// - Multiplicative: `* / %` (higher precedence)
    /// - Additive: `+ -` (lower precedence)
    /// - Comparison: `< > <= >= == /= =:= =/=` (lowest precedence)
    ///
    /// This implementation uses Pratt parsing (top-down operator precedence)
    /// which makes adding new operators a single-line change in the
    /// [`binary_binding_power`] function.
    pub(super) fn parse_binary_message(&mut self) -> Expression {
        self.parse_binary_with_pratt(0)
    }

    /// Pratt parsing for binary expressions.
    ///
    /// This function implements the core Pratt parsing algorithm using binding
    /// powers from [`binary_binding_power`]. The `min_bp` parameter controls the
    /// minimum binding power required to continue parsing, enabling correct
    /// precedence handling through recursion.
    ///
    /// # Arguments
    ///
    /// * `min_bp` - Minimum binding power to continue parsing (0 for top-level)
    fn parse_binary_with_pratt(&mut self, min_bp: u8) -> Expression {
        // Parse the left-hand side (unary expression)
        let left = self.parse_unary_message();
        self.parse_binary_tail(left, min_bp)
    }

    /// Parses the binary messages, binding at least `min_bp` tightly, sent to
    /// an already-parsed `left` operand.
    fn parse_binary_tail(&mut self, mut left: Expression, min_bp: u8) -> Expression {
        // `<<` is not a binary operator: only a leading `<<` (in operand
        // position) means anything, opening a binary construction (ADR
        // 0143). One right after an operand on the same line is reported
        // here rather than being read as a second statement that starts a
        // construction. On a new line it does start the next statement.
        if matches!(self.current_kind(), TokenKind::LtLt)
            && !self.current_token().has_leading_newline()
        {
            left = self.report_infix_ltlt(&left);
        }

        let mut links = 0usize;
        // Extract binary operator string from BinarySelector, Arrow (ADR 0047), or GtGt.
        // Arrow (`->`) is treated as the binary operator `"->"`.
        // GtGt (`>>`) is treated as the binary operator `">>"` (method lookup).
        while let Some(op) = match self.current_kind() {
            TokenKind::BinarySelector(op) => Some(op.clone()),
            TokenKind::Arrow => Some("->".into()),
            TokenKind::GtGt => Some(">>".into()),
            _ => None,
        } {
            // A binary selector on a new line that looks like a method definition
            // (e.g., `- other =>`) should not be consumed as a binary operator.
            // This mirrors the newline check in parse_unary_message.
            if self.current_token().has_leading_newline() && self.is_at_method_definition() {
                break;
            }

            // Get binding power; unknown operators end the expression
            let Some(bp) = binary_binding_power(&op) else {
                break;
            };

            // Stop if this operator binds less tightly than our minimum
            if bp.left < min_bp {
                break;
            }

            // Consume the operator, filing the comments on either side of
            // it against its argument (BT-5183).
            let gap = self.gaps_around_current();
            let op_span = self.advance().span();

            // Parse the right-hand side with the operator's right binding
            // power. A right-associative operator's right operand repeats
            // the operator, so its parse recurses once per operator
            // (`2 ** 2 ** ...`) and goes through the nesting guard; a
            // left-associative operator's recursion is bounded by the number
            // of precedence levels.
            let right = self.parse_with_gap(gap, GapSlot::AroundBinaryOperator, |p| {
                if bp.right < bp.left {
                    p.with_nesting(
                        op_span,
                        |p| {
                            let end = p.skip_binary_operands();
                            Self::nesting_error(op_span.merge(end))
                        },
                        |p| p.parse_binary_with_pratt(bp.right),
                    )
                } else {
                    p.parse_binary_with_pratt(bp.right)
                }
            });

            if !self.chain_may_grow(&mut links, op_span) {
                // Past the chain limit: consume the rest without building it.
                let right_span = right.span();
                self.discard_expression(right, right_span);
                continue;
            }

            // Build the message send expression
            let span = left.span().merge(right.span());
            left = Expression::MessageSend {
                receiver: Box::new(left),
                selector: MessageSelector::Binary(op),
                arguments: vec![right],
                is_cast: false,
                span,
            };
        }

        self.finish_chain(left, links)
    }

    /// Reports a `<<` that follows an operand (`a << b`) and consumes it with
    /// its right operand, answering an error node spanning both sides.
    fn report_infix_ltlt(&mut self, left: &Expression) -> Expression {
        let op_span = self.advance().span(); // consume `<<`
        let message: EcoString = "'<<' is not a binary operator".into();
        self.diagnostics.push(
            Diagnostic::error(message.clone(), op_span).with_hint(
                "a leading '<<' opens a binary construction, as in <<v:8, rest/binary>>; to combine binaries use ++",
            ),
        );
        let right = self.parse_unary_message();
        Expression::Error {
            message,
            span: left.span().merge(right.span()),
        }
    }

    /// Consumes the operands and binary operators that follow, for recovery
    /// once a right-associative chain is too deep, without recursing into
    /// the chain. Stops where the binary loop would: at a token that is not
    /// a binary operator, or a line that starts a method definition.
    /// Answers the span of the last token consumed.
    fn skip_binary_operands(&mut self) -> Span {
        loop {
            let operand = self.parse_unary_message();
            let end = operand.span();
            self.discard_expression(operand, end);
            let continues = match self.current_kind() {
                TokenKind::BinarySelector(op) => binary_binding_power(op).is_some(),
                TokenKind::Arrow | TokenKind::GtGt => true,
                _ => false,
            };
            if !continues
                || (self.current_token().has_leading_newline() && self.is_at_method_definition())
            {
                return end;
            }
            self.advance();
        }
    }

    /// Parses unary messages (highest message precedence).
    pub(super) fn parse_unary_message(&mut self) -> Expression {
        let receiver = self.parse_primary();
        self.parse_unary_tail(receiver)
    }

    /// Parses the unary messages on the current line sent to an
    /// already-parsed `receiver`.
    fn parse_unary_tail(&mut self, mut receiver: Expression) -> Expression {
        // Parse chain of unary messages
        // Stop if the identifier is on a new line (start of new statement)
        let mut links = 0usize;
        while let TokenKind::Identifier(name) = self.current_kind() {
            // A newline before the identifier indicates a new statement, not a message
            if self.current_token().has_leading_newline() {
                break;
            }

            let selector = MessageSelector::Unary(name.clone());
            let tok = self.advance();
            if !self.chain_may_grow(&mut links, tok.span()) {
                // Past the chain limit: consume the rest without building it.
                continue;
            }
            let span = receiver.span().merge(tok.span());

            receiver = Expression::MessageSend {
                receiver: Box::new(receiver),
                selector,
                arguments: Vec::new(),
                is_cast: false,
                span,
            };
        }

        self.finish_chain(receiver, links)
    }

    /// Parses a primary expression (literals, identifiers, blocks, parentheses).
    ///
    /// The collection literals and binary constructions parse their elements
    /// below the statement level (not through [`Self::parse_expression`]), so
    /// each runs one nesting level deeper itself (BT-5181). Blocks,
    /// parentheses and string interpolations reach the guard through their
    /// own bodies.
    pub(super) fn parse_primary(&mut self) -> Expression {
        // The line before ended without its last operand (`x foo:`). The next
        // member of the class is not that operand, and stays to be parsed
        // (BT-7098).
        if self.map_key_at != Some(self.current) && self.is_at_next_member_line() {
            let (message, span) = self.report_missing_at_end("a value");
            return Expression::Error { message, span };
        }
        match self.current_kind() {
            // Literals
            TokenKind::Integer(_)
            | TokenKind::Float(_)
            | TokenKind::String(_)
            | TokenKind::Symbol(_)
            | TokenKind::Character(_) => self.parse_literal(),

            // String interpolation: "text {expr} more text"
            TokenKind::StringStart(_) => self.parse_string_interpolation(),

            // Standalone '#' is not a valid primary expression.
            // (#( is already lexed as ListOpen, #{ as MapOpen, #[ as ArrayOpen, #name as Symbol)
            TokenKind::Hash => {
                let bad_token = self.advance();
                let span = bad_token.span();
                let message: EcoString =
                    "Unexpected '#': expected '#(' for a list, '#[' for an array, '#{' for a map, or '#name' / #'quoted' for a symbol"
                        .into();
                self.diagnostics
                    .push(Diagnostic::error(message.clone(), span));
                Expression::Error { message, span }
            }

            // Identifier or field access
            TokenKind::Identifier(_) => self.parse_identifier_or_field_access(),

            // Block
            TokenKind::LeftBracket => self.parse_block(),

            // Parenthesized expression
            TokenKind::LeftParen => self.parse_parenthesized(),

            // Map literal
            TokenKind::MapOpen => self.with_bracketed_nesting(Self::parse_map_literal),

            // List literal
            TokenKind::ListOpen => self.with_bracketed_nesting(Self::parse_list_literal),

            // Array literal
            TokenKind::ArrayOpen => self.with_bracketed_nesting(Self::parse_array_literal),

            // Tuple literal: `{a, b}` (ADR 0136)
            TokenKind::LeftBrace => self.with_bracketed_nesting(Self::parse_tuple_literal),

            // Binary construction: `<<16:8, payload/binary>>` (ADR 0143).
            // Only a leading `<<` reaches here: `parse_primary` runs where an
            // operand is expected, while an infix `<<` after an operand is
            // seen by the binary-operator loop, never by this dispatch.
            TokenKind::LtLt => self.with_bracketed_nesting(Self::parse_binary_construction),

            // Primitive pragma: @primitive/@intrinsic 'name' or @primitive/@intrinsic intrinsicName
            TokenKind::AtPrimitive | TokenKind::AtIntrinsic => self.parse_primitive(),

            // Diagnostic suppression directive: @expect category
            TokenKind::AtExpect => self.parse_expect_directive(),

            // Bare `=` is not a valid operator: equality is `=:=`
            // (value) or `==` (reference); give a targeted hint instead of
            // the generic "expected expression" fallback below.
            TokenKind::BinarySelector(s) if s == "=" => {
                let message: EcoString = "Unexpected token: expected expression, found =".into();
                self.error_at_token(message.clone());
                let span = self.advance().span();
                Expression::Error { message, span }
            }

            // `|>` continues the expression before it, so it cannot start
            // one (ADR 0145). In a source file a line starting with `|>`
            // continues the line above; in the REPL that line was already
            // submitted, which is the usual way to get here.
            TokenKind::PipeGt => self.parse_leading_pipe(),

            // A lexer error token: report the lexer's own message (an
            // unterminated string names the construct and where it starts),
            // not the token kind and its text (BT-5182).
            TokenKind::Error(_) => {
                let token = self.advance();
                let (message, span) = self.report_unexpected_token(token, "expression");
                Expression::Error { message, span }
            }

            TokenKind::Eof => {
                let (message, span) = self.report_missing_at_end("a value");
                Expression::Error { message, span }
            }

            // `d at: put: 3` or `d + at: 3`: the argument is what is missing, and the
            // keyword goes on with the message. A `,` stands between the elements of a
            // literal.
            TokenKind::Keyword(_)
                if self.waiting.as_ref().is_some_and(|(at, kind)| {
                    *at == self.current
                        && match kind {
                            TokenKind::BinarySelector(op) => op != ",",
                            TokenKind::Keyword(_) | TokenKind::GtGt => true,
                            _ => false,
                        }
                }) =>
            {
                let (message, span) = self.report_missing_at_end("a value");
                Expression::Error { message, span }
            }

            // Not `#{a: 1}`, nor the header of a method outside a class.
            TokenKind::Keyword(_)
                if self.map_key_at != Some(self.current)
                    && (self.in_method_body || !self.is_at_method_definition()) =>
            {
                self.parse_message_without_receiver()
            }

            // Unexpected token - consume it to avoid getting stuck, unless it
            // is the `]` of an open block, which its loop stops at (BT-7098).
            _ => {
                let span = self.current_token().span();
                let message: EcoString = format!(
                    "Unexpected token: expected expression, found {}",
                    self.current_kind()
                )
                .into();
                let closes_group =
                    self.open_bracket_groups > 0 && self.check(&TokenKind::RightBracket);
                if !closes_group {
                    self.advance();
                }
                self.diagnostics
                    .push(Diagnostic::error(message.clone(), span));
                Expression::Error { message, span }
            }
        }
    }

    /// A keyword message where an expression starts: `deposit: 3` for
    /// `self deposit: 3` (BT-7377). Takes the whole message, so it is one mistake.
    fn parse_message_without_receiver(&mut self) -> Expression {
        /// A longer message is suggested by its name alone.
        const SHOWN_CHARS: usize = 40;

        let start = self.current;
        let first = self.current_token().span();
        let at = self.diagnostics.len();
        // The code from here to the end of each token, as `advance` takes the tokens away.
        let mut code = String::new();
        let mut code_to = Vec::new();
        let mut last_end = first.start();
        for token in &self.tokens[start..] {
            let again = !code_to.is_empty();
            if matches!(token.kind(), TokenKind::Eof) || (again && token.has_leading_newline()) {
                break;
            }
            if token.span().start() > last_end {
                code.push(' ');
            }
            last_end = token.span().end();
            code.push_str(&token.kind().to_string());
            if code.chars().count() > SHOWN_CHARS {
                break;
            }
            code_to.push(code.len());
        }
        let mut selector = EcoString::new();
        while let TokenKind::Keyword(keyword) = self.current_kind() {
            if self.current != start && self.current_token().has_leading_newline() {
                break;
            }
            selector.push_str(keyword);
            self.advance();
            // Without its argument there is nothing more to take.
            if self.current_token().has_leading_newline()
                || matches!(
                    self.current_kind(),
                    TokenKind::Eof
                        | TokenKind::Keyword(_)
                        | TokenKind::Period
                        | TokenKind::Semicolon
                        | TokenKind::RightParen
                        | TokenKind::RightBracket
                        | TokenKind::RightBrace
                )
            {
                break;
            }
            self.parse_binary_message();
        }
        let span = first.merge(self.tokens[self.current - 1].span());

        let advice = if self.in_method_body {
            let sent = code_to
                .get(self.current - start - 1)
                .map_or(selector.as_str(), |&end| &code[..end]);
            format!("Did you mean `self {sent}`?")
        } else {
            "Put the object in front of it.".to_string()
        };
        let message: EcoString = format!("`{selector}` has no receiver. {advice}").into();
        self.diagnostics
            .insert(at, Diagnostic::error(message.clone(), first));
        Expression::Error { message, span }
    }

    /// Parses a literal value.
    pub(super) fn parse_literal(&mut self) -> Expression {
        let token = self.advance();
        let span = token.span();

        let literal = match token.into_kind() {
            TokenKind::Integer(s) => {
                // Parse integer (handle radix notation like 16rFF)
                match parse_integer_literal(&s) {
                    Ok(literal) => {
                        self.number_spellings.push((span, s));
                        literal
                    }
                    Err(e) => {
                        self.diagnostics.push(Diagnostic::error(e, span));
                        return Expression::Error {
                            message: "Invalid integer literal".into(),
                            span,
                        };
                    }
                }
            }
            TokenKind::Float(s) => {
                match s.parse::<f64>() {
                    // Reject values that overflow `f64` to `inf`/`-inf` (e.g. `1e309`)
                    // or that parse to `NaN`. A non-finite literal would otherwise reach
                    // codegen and emit `inf.0` / `NaN.0`, which Core Erlang cannot parse,
                    // surfacing as a confusing `erlc` failure instead of a diagnostic here.
                    Ok(val) if val.is_finite() => {
                        self.number_spellings.push((span, s));
                        Literal::Float(val)
                    }
                    Ok(_) => {
                        self.diagnostics.push(Diagnostic::error(
                            format!("Float literal out of range: {s}"),
                            span,
                        ));
                        return Expression::Error {
                            message: "Float literal out of range".into(),
                            span,
                        };
                    }
                    Err(_) => {
                        self.diagnostics.push(Diagnostic::error(
                            format!("Invalid float literal: {s}"),
                            span,
                        ));
                        return Expression::Error {
                            message: "Invalid float literal".into(),
                            span,
                        };
                    }
                }
            }
            TokenKind::String(s) => Literal::String(s),
            TokenKind::Symbol(s) => Literal::Symbol(s),
            TokenKind::Character(c) => Literal::Character(c),
            _ => unreachable!(),
        };

        Expression::Literal(literal, span)
    }

    /// Parses a string interpolation expression.
    ///
    /// Consumes `StringStart`, embedded expressions, `StringSegment`s,
    /// and `StringEnd` to produce an `Expression::StringInterpolation`.
    ///
    /// Token sequence example for `"Hello, {name}!"`:
    /// - `StringStart("Hello, ")` → expression tokens → `StringEnd("!")`
    fn parse_string_interpolation(&mut self) -> Expression {
        // Guard against stack overflow from deeply nested interpolations.
        // Past the limit the whole string is skipped, so its later
        // segments are not reparsed as stray tokens.
        let start = self.current_token().span();
        self.with_nesting(
            start,
            |p| {
                let end = p.skip_string_interpolation();
                Self::nesting_error(start.merge(end))
            },
            |p| p.bounded_expression_level(Self::parse_string_interpolation_body),
        )
    }

    /// Consumes the interpolated string starting at the current
    /// `StringStart`, up to its matching `StringEnd` or the end of input,
    /// without recursion. Answers the span of the last token consumed.
    fn skip_string_interpolation(&mut self) -> Span {
        let mut depth = 0usize;
        loop {
            if self.is_at_end() {
                return self.current_token().span();
            }
            let kind = self.current_kind().clone();
            let span = self.advance().span();
            match kind {
                TokenKind::StringStart(_) => depth += 1,
                TokenKind::StringEnd(_) => depth = depth.saturating_sub(1),
                _ => {}
            }
            if depth == 0 {
                return span;
            }
        }
    }

    fn parse_string_interpolation_body(&mut self) -> Expression {
        let start_token = self.advance();
        let start_span = start_token.span();
        let TokenKind::StringStart(first_text) = start_token.into_kind() else {
            unreachable!()
        };

        let mut segments = Vec::new();

        // Add the initial literal segment (may be empty)
        if !first_text.is_empty() {
            segments.push(StringSegment::Literal(first_text));
        }

        loop {
            // Parse the interpolated expression (keyword message level)
            if !matches!(
                self.current_kind(),
                TokenKind::StringSegment(_) | TokenKind::StringEnd(_) | TokenKind::Eof
            ) {
                let expr = self.parse_keyword_expression();
                segments.push(StringSegment::Interpolation(expr));
            }

            match self.current_kind().clone() {
                TokenKind::StringSegment(text) => {
                    self.advance();
                    if !text.is_empty() {
                        segments.push(StringSegment::Literal(text));
                    }
                }
                TokenKind::StringEnd(text) => {
                    let end_token = self.advance();
                    if !text.is_empty() {
                        segments.push(StringSegment::Literal(text));
                    }
                    let span = start_span.merge(end_token.span());
                    return Expression::StringInterpolation { segments, span };
                }
                _ => {
                    // Unexpected EOF or token — unterminated interpolation
                    self.diagnostics.push(Diagnostic::error(
                        "Unterminated string interpolation",
                        start_span,
                    ));
                    return Expression::Error {
                        message: "Unterminated string interpolation".into(),
                        span: start_span,
                    };
                }
            }
        }
    }

    /// Parses an identifier or field access.
    fn parse_identifier_or_field_access(&mut self) -> Expression {
        let name_token = self.advance();
        let TokenKind::Identifier(name) = name_token.kind() else {
            unreachable!()
        };
        let name = name.clone();
        let span = name_token.span();

        let mut expr = self.identifier_expression(name, span);

        // Check for field access: identifier.field (see
        // `at_attached_field_access`).
        let mut links = 0usize;
        while self.at_attached_field_access(false) {
            let period_span = self.advance().span(); // consume the period

            let field_token = self.advance();
            let TokenKind::Identifier(field_name) = field_token.kind() else {
                unreachable!()
            };
            let field_span = field_token.span();
            if !self.chain_may_grow(&mut links, period_span) {
                // Past the chain limit: consume the rest without building it.
                continue;
            }

            let full_span = expr.span().merge(field_span);
            expr = Expression::FieldAccess {
                receiver: Box::new(expr),
                field: Identifier::new(field_name.clone(), field_span),
                span: full_span,
            };
        }

        self.finish_chain(expr, links)
    }

    /// The expression a name stands for: `super`, a class reference
    /// (uppercase first letter), a package-qualified class reference
    /// (`json@Parser`, when an `@` follows), or a variable. Shared by the
    /// ordinary operand path and binary construction segment values, so a
    /// name means the same thing in both.
    pub(super) fn identifier_expression(&mut self, name: EcoString, span: Span) -> Expression {
        if name.as_str() == "super" {
            return Expression::Super(span);
        }
        // Distinguish class references (uppercase) from regular identifiers.
        // Uses Unicode-aware `char::is_uppercase()` to support international class names
        // like `Über`, `Ñandú`, etc., following Rust's Unicode support philosophy.
        // Class names: uppercase first letter (Counter, MyClass, Über)
        // Variables: lowercase first letter (counter, myVar, über)
        if name.chars().next().is_some_and(char::is_uppercase) {
            // Class reference (e.g., Counter, Array, MyClass)
            Expression::ClassReference {
                name: Identifier::new(name, span),
                package: None,
                span,
            }
        } else if self.check(&TokenKind::At) {
            // Package-qualified class reference: `json@Parser` (ADR 0070, Section 4)
            self.parse_package_qualified_class_reference(&name, span)
        } else {
            // Regular identifier (variable)
            Expression::Identifier(Identifier::new(name, span))
        }
    }

    /// Whether the current `.` starts a field access (`self.value`) rather
    /// than ending a statement: the next token is an identifier (or, with
    /// `keyword_field`, a keyword such as the `len:` of `<<self.len:8>>`)
    /// and there is no whitespace on either side of the period.
    ///
    /// This distinguishes `self.value` (field access) from `n. self`
    /// (statement separator followed by a new expression). The lexer puts
    /// trailing same-line whitespace (spaces/tabs) as trailing trivia on the
    /// period, and newlines + subsequent whitespace as leading trivia on the
    /// next token, so both are checked:
    /// - `n. self` → period has trailing space
    /// - `n.\n    self` → identifier has leading newline+spaces
    pub(super) fn at_attached_field_access(&self, keyword_field: bool) -> bool {
        self.check(&TokenKind::Period)
            && match self.peek_kind() {
                Some(TokenKind::Identifier(_)) => true,
                Some(TokenKind::Keyword(_)) => keyword_field,
                _ => false,
            }
            && self.current_token().trailing_trivia().is_empty()
            && self
                .peek()
                .is_some_and(|t: &Token| t.leading_trivia().is_empty())
    }

    /// Parses a package-qualified class reference: `json@Parser`.
    ///
    /// Called when we have already consumed the package identifier and the current
    /// token is `At` (`@`). Expects an uppercase identifier to follow.
    ///
    /// Error recovery: if `@` is not followed by a class name, emits an error
    /// and returns the package name as a plain identifier.
    fn parse_package_qualified_class_reference(
        &mut self,
        package_name: &EcoString,
        package_span: Span,
    ) -> Expression {
        self.advance(); // consume @

        // Expect an uppercase identifier (class name) after `@`
        if let TokenKind::Identifier(class_name) = self.current_kind() {
            let first_char = class_name.chars().next();
            if first_char.is_some_and(char::is_uppercase) {
                let class_name = class_name.clone();
                let class_span = self.current_token().span();
                self.advance(); // consume class name
                let full_span = Span::new(package_span.start(), class_span.end());
                return Expression::ClassReference {
                    name: Identifier::new(class_name, class_span),
                    package: Some(Identifier::new(package_name.clone(), package_span)),
                    span: full_span,
                };
            }
        }

        // Error: `@` not followed by a class name
        self.error("expected class name after '@' in qualified reference (e.g., json@Parser)");
        // Recover by treating the package name as a regular identifier
        Expression::Identifier(Identifier::new(package_name.clone(), package_span))
    }

    /// Parses a block: `[:x :y | x + y]`
    fn parse_block(&mut self) -> Expression {
        let start = self
            .expect(&TokenKind::LeftBracket, "Expected '['")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        // Where the diagnostics of the header, then of each statement, start.
        let mut errors_mark = self.diagnostics.len();
        let (parameters, bar_gap, mut open_gap) = self.parse_block_header();
        // The opener's same-line comments also lead the first statement
        // (below); keep a copy for the `AfterBlockOpen` gap (BT-6310).
        let opener_comments = open_gap.same_line.clone();

        // Parse block body — statements separated by periods or newlines
        let mut body = Vec::new();
        self.open_bracket_groups += 1;
        while !self.check(&TokenKind::RightBracket)
            && !self.is_at_end()
            && !self.is_at_next_member_line()
        {
            let pos_before = self.current;
            errors_mark = self.diagnostics.len();
            // Detect blank lines (2+ newlines) before this statement
            let has_blank_line =
                !body.is_empty() && self.current_token().has_blank_line_before_first_comment();
            let mut comments = self.collect_comment_attachment();
            if body.is_empty() && !open_gap.same_line.is_empty() {
                let mut leading = std::mem::take(&mut open_gap.same_line);
                leading.append(&mut comments.leading);
                comments.leading = leading;
            }
            let expr = if self.group_body_too_deep() {
                self.skip_too_deep_group_body(TokenKind::LeftBracket)
            } else {
                self.parse_expression()
            };
            // Only collect trailing comment if parse_expression consumed tokens;
            // otherwise collect_trailing_comment() reads the previous token's
            // trivia, which belongs to the prior statement.
            if self.current > pos_before {
                comments.trailing = self.collect_trailing_comment();
            }
            body.push(ExpressionStatement {
                comments,
                expression: expr,
                preceding_blank_line: has_blank_line,
            });

            // If parse_expression didn't consume any tokens (e.g. nesting
            // depth exceeded), break to avoid an infinite loop.
            if self.current == pos_before {
                break;
            }

            // Period, bang (!), or newline separates statements
            if self.match_token(&TokenKind::Period) {
                // Explicit period — check whether it is redundant
                let period_span = self.tokens[self.current - 1].span();
                self.take_terminator_comment(body.last_mut());
                if self.check(&TokenKind::RightBracket) {
                    // Trailing period before ']' — not needed
                    self.diagnostics.push(
                        Diagnostic::lint("unnecessary trailing `.` before `]`", period_span)
                            .with_hint("Remove the trailing `.`"),
                    );
                } else if !self.is_at_end() && self.current_token().has_leading_newline() {
                    // Period immediately before a newline — newline already separates statements
                    self.diagnostics.push(
                        Diagnostic::lint(
                            "unnecessary `.` — the following newline already separates statements",
                            period_span,
                        )
                        .with_hint("Remove the `.` and rely on the newline"),
                    );
                }
            } else if self.match_token(&TokenKind::Bang) {
                // Cast terminator — mark the last expression as a cast if it's a MessageSend.
                // If the expression is not a MessageSend (e.g. `x := foo bar!`), emit an error.
                self.apply_cast_terminator(body.last_mut().map(|s| &mut s.expression));
                self.take_terminator_comment(body.last_mut());
                // Continue (same as period)
            } else if !self.is_at_end()
                && !self.check(&TokenKind::RightBracket)
                && self.current_token().has_leading_newline()
            {
                // Newline acts as implicit separator
            } else {
                break;
            }
        }

        self.open_bracket_groups -= 1;

        // Own-line comments before the `]`, after the last statement
        // (BT-5183); for an empty block, also the opener's same-line ones.
        let mut close_gap = open_gap;
        if self.check(&TokenKind::RightBracket) {
            close_gap
                .own_line
                .extend(self.gap_before_current().own_line);
        }

        let reported = self.has_error_since(errors_mark);
        let end = self
            .close_bracket_group(start, "Expected ']' to close block", reported)
            .unwrap_or(start);

        let span = start.merge(end);
        self.record_gap(span.start(), GapSlot::BeforeBlockBar, bar_gap);
        self.record_gap(span.end(), GapSlot::BeforeBlockClose, close_gap);
        if !body.is_empty() {
            let open_gap = GapComments {
                same_line: opener_comments,
                ..GapComments::default()
            };
            self.record_gap(span.start(), GapSlot::AfterBlockOpen, open_gap);
        }
        // A parsed block is never zero-width (its span covers at least `[`):
        // `ast::normalize::written_unary_loop` reads a zero-width empty block as
        // the body it added to a unary `whileTrue`/`whileFalse` (BT-4313).
        let block = Block::new(parameters, body, span);
        Expression::Block(block)
    }

    /// Parses a block's parameters and `|` (after the `[`), answering the
    /// parameters, the comments between the last parameter and the `|`, and
    /// the comments on the line of the `[` or `|` before the body (BT-5183).
    fn parse_block_header(&mut self) -> (Vec<BlockParameter>, GapComments, GapComments) {
        let mut parameters = Vec::new();

        // Parse block parameters: [:x :y | ...] or [:x :: Type :y :: Type | ...]
        //
        // Optional `:: Type` annotations after each parameter are accepted
        // and stored on the parameter so `beamtalk fmt` round-trips them
        // (BT-4108). Block parameter types are still inferred by the type
        // checker from the message signature rather than from these
        // annotations; storing (rather than merely consuming, as was done
        // for BT-2042 / BT-2043 to avoid cascading parse errors and false
        // "Unused variable" warnings) loses no information.
        //
        // The type is a single one, because the `|` of a union would swallow
        // the block's `|` separator. A union goes in grouping parentheses, e.g.
        // `:x :: (Integer | String)`; `parse_block_parameter_type` says so.
        while self.check(&TokenKind::Colon) {
            // Comments before this parameter: after the `[` or the previous
            // parameter (BT-5183).
            let gap = self.gap_before_current();
            self.advance();
            if let TokenKind::Identifier(name) = self.current_kind() {
                let span = self.current_token().span();
                let name = name.clone();
                self.record_gap(span.start(), GapSlot::BeforeBlockParam, gap);
                self.advance();

                // Optional `:: Type` annotation.
                if self.match_token(&TokenKind::DoubleColon) {
                    let annotation = self.parse_block_parameter_type(&name);
                    parameters.push(BlockParameter::with_type(name, annotation, span));
                } else {
                    parameters.push(BlockParameter::new(name, span));
                }
            } else {
                self.error("Expected parameter name after ':'");
                break;
            }
        }

        // Expect pipe separator if there are parameters. Comments between
        // the last parameter and the `|` are the block's (BT-5183).
        let bar_gap = if parameters.is_empty() {
            GapComments::default()
        } else {
            let gap = if self.check(&TokenKind::Pipe) {
                self.gap_before_current()
            } else {
                GapComments::default()
            };
            self.expect(&TokenKind::Pipe, "Expected '|' after block parameters");
            gap
        };
        // A comment on the line of the `[` (or the `|`), before the body:
        // the opener's trailing trivia, which no statement collector reads
        // (BT-5183). It leads the first statement, or the `]` gap of an
        // empty block.
        let open_gap = self
            .current
            .checked_sub(1)
            .map(|i| {
                let mut gap = GapComments::default();
                let opener = &self.tokens[i];
                gap.same_line.extend(
                    opener
                        .trailing_trivia()
                        .iter()
                        .filter_map(|t| super::comment_from_trivia(t, opener.span())),
                );
                gap
            })
            .unwrap_or_default();

        (parameters, bar_gap, open_gap)
    }

    /// Parses a match expression: `receiver match: [pattern -> body ...]`
    /// or, when `exhaustive` is set, `receiver matchExhaustive: [pattern -> body ...]`
    /// (ADR 0106: opt-in asserted exhaustiveness).
    ///
    /// The receiver has already been parsed and the `match:`/`matchExhaustive:`
    /// keyword is the current token.
    fn parse_match_expression(&mut self, receiver: Expression, exhaustive: bool) -> Expression {
        self.advance(); // consume `match:` / `matchExhaustive:` keyword

        let bracket_start = self
            .expect(&TokenKind::LeftBracket, "Expected '[' after match:")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        // A comment on the line of the `[` (`x match: [ // c`) is the `[`
        // token's trailing trivia; the own-line comments before the first arm
        // are that arm's (BT-6302).
        let open_gap = GapComments {
            same_line: self.gap_before_current().same_line,
            ..GapComments::default()
        };
        self.record_gap(receiver.span().end(), GapSlot::AfterMatchOpen, open_gap);

        let mut arms = Vec::new();

        let mut errors_mark = self.diagnostics.len();
        self.open_bracket_groups += 1;
        while !self.check(&TokenKind::RightBracket)
            && !self.is_at_end()
            && !self.is_at_next_member_line()
        {
            errors_mark = self.diagnostics.len();
            let arm = self.parse_match_arm();
            // End-of-line comments after the arm's body or its `;`, and for
            // the last arm the own-line comments before the `]` (BT-5183).
            // The own-line comments before a later arm are that arm's.
            let anchor = arm.body.span().end();
            arms.push(arm);
            let mut gap = GapComments {
                same_line: self.gap_before_current().same_line,
                ..GapComments::default()
            };
            let at_semicolon = self.check(&TokenKind::Semicolon);
            if at_semicolon {
                self.advance();
                gap.same_line.extend(self.gap_before_current().same_line);
            }
            if self.check(&TokenKind::RightBracket) {
                gap.own_line = self.gap_before_current().own_line;
            }
            self.record_gap(anchor, GapSlot::AfterMatchArm, gap);

            // Semicolon or newline separates arms
            if at_semicolon {
                // Explicit semicolon — continue
            } else if !self.is_at_end()
                && !self.check(&TokenKind::RightBracket)
                && self.current_token().has_leading_newline()
            {
                // Newline acts as implicit separator
            } else {
                break;
            }
        }

        self.open_bracket_groups -= 1;

        let reported = self.has_error_since(errors_mark);
        let end = self
            .close_bracket_group(bracket_start, "Expected ']' to close match", reported)
            .unwrap_or(bracket_start);

        let span = receiver.span().merge(end);

        Expression::Match {
            value: Box::new(receiver),
            arms,
            exhaustive,
            span,
        }
    }

    /// Parses a single match arm: `pattern -> body` or `pattern when: [guard] -> body`
    fn parse_match_arm(&mut self) -> MatchArm {
        let comments = self.collect_comment_attachment();
        let pattern = self.parse_pattern_at(PatternPosition::Arm, Self::parse_pattern);
        let pat_span = pattern.span();

        // Comments between the pattern, `when:`, `->` and the body are filed
        // once the node they are anchored at has been parsed (BT-6739).
        let guard_gap = self.gap_before_current();
        // Check for optional guard: `when: [guard_expr]`
        let guard = if matches!(self.current_kind(), TokenKind::Keyword(k) if k.as_str() == "when:")
        {
            self.advance(); // consume `when:`
            // Guard must be in a block [expr]
            if self.check(&TokenKind::LeftBracket) {
                self.advance(); // consume [
                let anchor = self.current_token().span().start();
                let guard_expr = self.parse_expression();
                if guard_expr.span().start() == anchor {
                    self.record_gap(anchor, GapSlot::BeforeMatchGuard, guard_gap);
                }
                self.expect(
                    &TokenKind::RightBracket,
                    "Expected ']' to close guard expression",
                );
                Some(guard_expr)
            } else {
                self.error("Expected '[' after when:");
                None
            }
        } else {
            None
        };

        // Expect -> separator (Arrow token, ADR 0047)
        let before_arrow = self.gap_before_current();
        if !self.match_token(&TokenKind::Arrow) {
            self.error("Expected '->' after pattern in match arm");
        }
        let after_arrow = self.gap_before_current();
        let body_start = self.current_token().span().start();

        // Parse body expression.  We use keyword-message level as the base
        // because `parse_cascade` would consume `;` (the arm separator) as
        // cascade syntax.  We add explicit support for `^` (non-local return)
        // and `:=` (assignment) on top, since both are valid in arm bodies.
        let body = if self.match_token(&TokenKind::Caret) {
            // Build a Return node using keyword-message level for the value
            // (not parse_return which goes through parse_assignment/cascade).
            let start = self.tokens[self.current - 1].span();
            let value = Box::new(self.parse_keyword_expression());
            let end = value.span();
            Expression::Return {
                value,
                span: start.merge(end),
            }
        } else {
            let expr = self.parse_keyword_expression();
            if self.match_token(&TokenKind::Assign) {
                // Build assignment inline using keyword-message level for
                // the RHS — parse_assign_rhs would go through parse_cascade
                // which consumes `;` (arm separators).
                if matches!(
                    expr,
                    Expression::Identifier(_) | Expression::FieldAccess { .. }
                ) {
                    let value = Box::new(self.parse_keyword_expression());
                    let span = expr.span().merge(value.span());
                    Expression::Assignment {
                        target: Box::new(expr),
                        value,
                        type_annotation: None,
                        span,
                    }
                } else {
                    let span = expr.span();
                    self.report_invalid_assignment_target(&expr);
                    Expression::Error {
                        message: "Invalid assignment target".into(),
                        span,
                    }
                }
            } else {
                expr
            }
        };
        let span = pat_span.merge(body.span());
        if !body.is_error() && body.span().start() == body_start {
            self.record_gap(body_start, GapSlot::BeforeMatchArrow, before_arrow);
            self.record_gap(body_start, GapSlot::AfterMatchArrow, after_arrow);
        }

        let mut arm = if let Some(guard_expr) = guard {
            MatchArm::with_guard(pattern, guard_expr, body, span)
        } else {
            MatchArm::new(pattern, body, span)
        };
        arm.comments = comments;
        arm
    }

    /// Whether the current token is the `no_user_code` mark of a primitive pragma
    /// (ADR 0137 §4), written on the pragma's own line.
    fn at_no_user_code_flag(&self) -> bool {
        matches!(self.current_kind(), TokenKind::Identifier(name) if name.as_str() == "no_user_code")
            && !self.current_token().has_leading_newline()
    }

    /// Consumes the optional `no_user_code` mark that ends a primitive pragma;
    /// answers whether it was there and the pragma's span with it.
    fn parse_no_user_code_flag(&mut self, span: Span) -> (bool, Span) {
        if self.at_no_user_code_flag() {
            let flag = self.advance();
            (true, span.merge(flag.span()))
        } else {
            (false, span)
        }
    }

    /// Parses a `@primitive` or `@intrinsic` pragma: `@primitive "selector"` or `@intrinsic intrinsicName`.
    ///
    /// The `@primitive`/`@intrinsic` token has already been identified by `parse_primary`.
    /// This method consumes it and parses the primitive name that follows.
    fn parse_primitive(&mut self) -> Expression {
        let start_token = self.advance(); // consume AtPrimitive or AtIntrinsic
        let is_intrinsic = matches!(start_token.kind(), TokenKind::AtIntrinsic);
        let directive = start_token.kind().to_string();
        let start = start_token.span();

        // @primitive/@intrinsic is only valid inside method bodies (after =>)
        if !self.in_method_body {
            let message: EcoString =
                format!("{directive} can only appear inside a method body (after =>)").into();
            self.diagnostics
                .push(Diagnostic::error(message.clone(), start));
            // Still parse the name for error recovery
            if matches!(
                self.current_kind(),
                TokenKind::String(_) | TokenKind::Identifier(_)
            ) {
                self.advance();
            }
            return Expression::Error {
                message,
                span: start,
            };
        }

        // An explicit selector (quoted string or bare intrinsic identifier) is
        // only consumed when it appears on the *same* line as the directive.
        // A token on a following line is a separate statement (e.g. fallback
        // code), so a bare `@primitive` at end of line infers its selector
        // from the enclosing method.
        let has_explicit_name = matches!(
            self.current_kind(),
            TokenKind::String(_) | TokenKind::Identifier(_)
        ) && !self.current_token().has_leading_newline()
            && !self.at_no_user_code_flag();

        if has_explicit_name {
            match self.current_kind() {
                // Quoted selector: @primitive "+"
                TokenKind::String(name) => {
                    let name = name.clone();
                    let end_token = self.advance();
                    let (no_user_code, span) =
                        self.parse_no_user_code_flag(start.merge(end_token.span()));
                    Expression::Primitive {
                        name,
                        is_quoted: true,
                        is_intrinsic,
                        is_inferred: false,
                        no_user_code,
                        span,
                    }
                }
                // Bare identifier: @primitive basicNew
                TokenKind::Identifier(name) => {
                    let name = name.clone();
                    let end_token = self.advance();
                    let (no_user_code, span) =
                        self.parse_no_user_code_flag(start.merge(end_token.span()));
                    Expression::Primitive {
                        name,
                        is_quoted: false,
                        is_intrinsic,
                        is_inferred: false,
                        no_user_code,
                        span,
                    }
                }
                // Unreachable: `has_explicit_name` guarantees String/Identifier.
                _ => unreachable!("has_explicit_name implies String or Identifier"),
            }
        } else if let Some(selector) = self
            .current_method_selector
            .clone()
            // Only `@primitive` infers its selector. `@intrinsic` names a
            // structural intrinsic (`blockValue`, `basicNew`, …) that is never
            // the method's own selector, so a bare `@intrinsic` must still error
            // rather than silently infer the wrong intrinsic.
            .filter(|_| !is_intrinsic)
        {
            // Bare `@primitive` — infer the selector from the enclosing method.
            // This yields the same AST as the explicit quoted form
            // (`is_quoted: true`), so downstream codegen is identical; only
            // unparsing distinguishes it via `is_inferred`.
            let (no_user_code, span) = self.parse_no_user_code_flag(start);
            Expression::Primitive {
                name: selector,
                is_quoted: true,
                is_intrinsic,
                is_inferred: true,
                no_user_code,
                span,
            }
        } else {
            let span = start;
            let message: EcoString =
                format!("{directive} must be followed by a quoted selector or identifier").into();
            self.diagnostics
                .push(Diagnostic::error(message.clone(), span));
            Expression::Error { message, span }
        }
    }

    /// Parses an `@expect category` or `@expect category1, category2 "reason"`
    /// directive.
    ///
    /// The `@expect` token has already been identified by `parse_primary`.
    /// This method consumes it and delegates to
    /// [`Parser::parse_expect_tail`] (`declarations.rs`) for the shared
    /// category-list/reason grammar, which that helper shares with
    /// the declaration-level `@expect` form. If no valid category was found
    /// (unknown name, or nothing following `@expect` at all), this becomes
    /// an `Expression::Error` rather than an
    /// `ExpectDirective` that would silently suppress every diagnostic on
    /// the next expression.
    fn parse_expect_directive(&mut self) -> Expression {
        // An arm of `match:` may start with one, and so may a method body.
        let in_operand_position = self.waiting.as_ref().is_some_and(|(at, kind)| {
            *at == self.current
                && !matches!(
                    kind,
                    TokenKind::Arrow | TokenKind::GtGt | TokenKind::FatArrow
                )
        });
        let start_token = self.advance(); // consume AtExpect
        let (categories, reason, span, error_message) = self.parse_expect_tail(start_token.span());
        // A directive has no value (codegen emits nothing for it), so it must
        // be a whole statement: not an operand, and not the receiver of a
        // message written after it on the same line (BT-6839).
        let ends_statement = self.is_at_end()
            || self.current_token().has_leading_newline()
            || matches!(
                self.current_kind(),
                TokenKind::Period | TokenKind::RightBracket
            );
        if !categories.is_empty() && (in_operand_position || !ends_statement) {
            let message: EcoString = "`@expect` is a directive, not an expression: put it on a \
                                      line of its own, before the expression it applies to"
                .into();
            self.diagnostics
                .push(Diagnostic::error(message.clone(), span));
            return Expression::Error { message, span };
        }
        if categories.is_empty() {
            let message = error_message.unwrap_or_else(|| "invalid @expect directive".into());
            Expression::Error { message, span }
        } else {
            Expression::ExpectDirective {
                categories,
                reason,
                span,
            }
        }
    }
    /// Parses a parenthesized expression.
    pub(super) fn parse_parenthesized(&mut self) -> Expression {
        let start = self
            .expect(&TokenKind::LeftParen, "Expected '('")
            .map_or_else(|| self.current_token().span(), |t: Token| t.span());

        // Comments just inside the parentheses (BT-5183).
        let open_gap = self.gap_before_current();
        let inner = if self.group_body_too_deep() {
            self.skip_too_deep_group_body(TokenKind::LeftParen)
        } else {
            self.parse_expression()
        };
        // A cast is a statement, so `(foo bar!)` (and a cast as an argument,
        // `a foo: (b bar!)`) uses a value it does not have (BT-6186).
        if self.check(&TokenKind::Bang) {
            let span = inner.span();
            self.diagnostics
                .push(Self::cast_in_expression_diagnostic(span));
            self.advance();
        }
        let close_gap = if self.check(&TokenKind::RightParen) {
            self.gap_before_current()
        } else {
            GapComments::default()
        };

        let end = self
            .expect(&TokenKind::RightParen, "Expected ')' to close parentheses")
            .map_or(start, |t: Token| t.span());

        let span = start.merge(end);
        self.record_gap(span.start(), GapSlot::AfterOpenParen, open_gap);
        self.record_gap(span.end(), GapSlot::BeforeCloseParen, close_gap);

        Expression::Parenthesized {
            expression: Box::new(inner),
            span,
        }
    }
}

#[cfg(test)]
mod tests {
    //! Unit tests for expression parsing utilities.
    //!
    //! Primary focus: `parse_integer()` function which handles:
    //! - Standard decimal integers
    //! - Radix notation (e.g., `2r1010` for binary, `16rFF` for hex)
    //! - Validation of radix values (2-36)
    //! - Detection of invalid digits for a given radix
    //! - Overflow detection for values exceeding i64 range

    use super::*;

    // ========================================================================
    // parse_integer Tests
    // ========================================================================

    #[test]
    fn parse_integer_decimal() {
        assert_eq!(parse_integer("123").unwrap(), 123);
        assert_eq!(parse_integer("0").unwrap(), 0);
        assert_eq!(parse_integer("-42").unwrap(), -42);
    }

    #[test]
    fn parse_integer_binary() {
        assert_eq!(parse_integer("2r1010").unwrap(), 10);
        assert_eq!(parse_integer("2r0").unwrap(), 0);
        assert_eq!(parse_integer("2r1111").unwrap(), 15);
    }

    #[test]
    fn parse_integer_octal() {
        assert_eq!(parse_integer("8r777").unwrap(), 511);
        assert_eq!(parse_integer("8r100").unwrap(), 64);
    }

    #[test]
    fn parse_integer_hexadecimal() {
        assert_eq!(parse_integer("16rFF").unwrap(), 255);
        assert_eq!(parse_integer("16r10").unwrap(), 16);
        assert_eq!(parse_integer("16rABCD").unwrap(), 43981);
    }

    #[test]
    fn parse_integer_base_36() {
        assert_eq!(parse_integer("36rZ").unwrap(), 35);
        assert_eq!(parse_integer("36r10").unwrap(), 36);
    }

    #[test]
    fn parse_integer_invalid_radix() {
        assert!(parse_integer("1r0").is_err()); // radix too small
        assert!(parse_integer("37r0").is_err()); // radix too large
        assert!(parse_integer("0r0").is_err()); // radix < 2
    }

    #[test]
    fn parse_integer_invalid_digit_for_radix() {
        assert!(parse_integer("2r2").is_err()); // 2 is not a valid binary digit
        assert!(parse_integer("8r9").is_err()); // 9 is not a valid octal digit
        assert!(parse_integer("10rA").is_err()); // A is not a valid decimal digit
    }

    #[test]
    fn parse_integer_invalid_format() {
        assert!(parse_integer("not_a_number").is_err());
        assert!(parse_integer("12.34").is_err());
        assert!(parse_integer("").is_err());
    }

    #[test]
    fn parse_integer_overflow() {
        // i64::MAX is 9223372036854775807
        // Test values that exceed i64::MAX
        assert!(parse_integer("9223372036854775808").is_err()); // i64::MAX + 1
        assert!(parse_integer("99999999999999999999").is_err()); // Way over i64::MAX

        // Test hex overflow: i64::MAX is 0x7FFFFFFFFFFFFFFF
        assert!(parse_integer("16r8000000000000000").is_err()); // Just over i64::MAX
        assert!(parse_integer("16rFFFFFFFFFFFFFFFF").is_err()); // u64::MAX (overflows i64)

        // Test negative overflow: i64::MIN is -9223372036854775808
        assert!(parse_integer("-9223372036854775809").is_err()); // i64::MIN - 1
    }

    #[test]
    fn parse_integer_edge_cases() {
        // Valid radix specifier with no digits
        assert!(parse_integer("10r").is_err());

        // Malformed radix
        assert!(parse_integer("rABC").is_err());
    }

    #[test]
    fn parse_integer_max_valid_values() {
        // Test boundary values that should succeed
        assert_eq!(parse_integer("9223372036854775807").unwrap(), i64::MAX);
        assert_eq!(parse_integer("-9223372036854775808").unwrap(), i64::MIN);

        // Test i64::MAX in hex
        assert_eq!(parse_integer("16r7FFFFFFFFFFFFFFF").unwrap(), i64::MAX);
    }

    // ========================================================================
    // expect().unwrap() hardening — guard-bypass regression tests
    // ========================================================================
    //
    // parse_block, parse_tuple_pattern, and parse_parenthesized each start by
    // calling `expect()` for their opening delimiter and used to `.unwrap()`
    // the result directly, which would panic on a user-input parse error.
    // In normal operation this is unreachable: every call site dispatches on
    // the exact TokenKind before calling in (see `parse_primary` for '[' and
    // '(', `parse_pattern` for '{'), so `expect()` always succeeds today.
    //
    // These tests call the private parse_* methods directly on a token
    // stream that does NOT start with the expected delimiter, bypassing the
    // dispatch guard, to prove that a future dispatch bug (or a new,
    // unguarded caller) degrades to a diagnostic instead of a panic.

    fn parser_for(src: &str) -> Parser {
        Parser::new(crate::source_analysis::lex_with_eof(src))
    }

    #[test]
    fn parse_block_guard_bypass_does_not_panic() {
        let mut parser = parser_for("42"); // no leading '['
        let expr = parser.parse_block();
        assert!(matches!(expr, Expression::Block(_)));
        assert!(
            parser
                .diagnostics
                .iter()
                .any(|d| d.message.contains("Expected '['")),
            "expected a diagnostic instead of a panic, got: {:?}",
            parser.diagnostics
        );
    }

    #[test]
    fn parse_tuple_pattern_guard_bypass_does_not_panic() {
        let mut parser = parser_for("42"); // no leading '{'
        let pattern = parser.parse_tuple_pattern();
        assert!(matches!(pattern, Pattern::Tuple { .. }));
        assert!(
            parser
                .diagnostics
                .iter()
                .any(|d| d.message.contains("Expected '{'")),
            "expected a diagnostic instead of a panic, got: {:?}",
            parser.diagnostics
        );
    }

    #[test]
    fn parse_parenthesized_guard_bypass_does_not_panic() {
        let mut parser = parser_for("42"); // no leading '('
        let expr = parser.parse_parenthesized();
        assert!(matches!(expr, Expression::Parenthesized { .. }));
        assert!(
            parser
                .diagnostics
                .iter()
                .any(|d| d.message.contains("Expected '('")),
            "expected a diagnostic instead of a panic, got: {:?}",
            parser.diagnostics
        );
    }
}
