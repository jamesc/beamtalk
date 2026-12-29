// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Type-annotation parsing and the `skip_*` type lookahead (split from `declarations.rs`).

use crate::ast::{ConstantValue, Identifier, ShapeField, TypeAnnotation};
use crate::source_analysis::{Span, Token, TokenKind};

use super::bracket_table::BracketTable;
use super::declarations::is_comma;
use super::lookahead_memo::Lookahead;
use super::{Diagnostic, MAX_EXPRESSION_DEPTH, MAX_NESTING_DEPTH, Parser, TypeContext};

/// Tri-state result for `skip_double_colon_type` lookahead.
///
/// Distinguishes "no `::` present" from "malformed `::` annotation" so
/// callers can treat malformed typed selectors as method-start candidates
/// (allowing parse-time errors) rather than silently falling back to the
/// "untyped parameter" interpretation.
pub(super) enum DoubleColonSkip {
    /// No `::` token at the tested offset.
    NotPresent,
    /// Valid `:: Type (| Type)*` annotation; contains the offset after the annotation.
    Valid(usize),
    /// `::` was present but the type name (or union element) was missing or invalid.
    /// Contains the offset just after `::` for error-recovery lookahead.
    Malformed(usize),
}

/// Returns `true` if the optional token kind is a comma binary selector.
fn is_comma_opt(kind: Option<&TokenKind>) -> bool {
    kind.is_some_and(is_comma)
}

/// Returns `true` if the optional token kind can begin a type name in
/// lookahead — an identifier (`Integer`, `Self`) or a singleton symbol
/// (`#foo`, lexed as [`TokenKind::Symbol`]). Singleton type
/// annotations are subtypes of `Symbol` (ADR 0068).
fn is_type_name_token(kind: Option<&TokenKind>) -> bool {
    matches!(kind, Some(TokenKind::Identifier(_) | TokenKind::Symbol(_)))
}

/// Whether `token` is a name on the line of the token before it: the class name
/// after a package qualifier's `@`.
fn is_name_on_same_line(token: &Token) -> bool {
    matches!(token.kind(), TokenKind::Identifier(_)) && !token.has_leading_newline()
}

impl Parser {
    /// Advances past a `:: Type (| Type)*` annotation in lookahead context.
    ///
    /// Returns [`DoubleColonSkip`]:
    /// - `NotPresent` — no `::` at `offset`; caller should treat param as untyped.
    /// - `Valid(o)` — full annotation consumed; `o` is the offset after the annotation.
    /// - `Malformed(o)` — `::` was present but followed by an invalid token; `o` is
    ///   the offset just past `::`. Callers should use `o` for further lookahead so the
    ///   method is still detected and parse-time errors can be emitted.
    pub(super) fn skip_double_colon_type(&self, offset: usize) -> DoubleColonSkip {
        if !matches!(self.peek_at(offset), Some(TokenKind::DoubleColon)) {
            return DoubleColonSkip::NotPresent;
        }
        let mut o = offset + 1;
        let Some(after) = self.skip_type_operand(o) else {
            return DoubleColonSkip::Malformed(o);
        };
        o = after;
        // Skip the type-operator chain: `| Type`, `\ Type`, `& Type`
        while self.is_type_chain_operator(o) {
            o += 1;
            let Some(after) = self.skip_type_operand(o) else {
                return DoubleColonSkip::Malformed(o);
            };
            o = after;
        }
        DoubleColonSkip::Valid(o)
    }

    /// Skips a single type operand in lookahead context: a type name (with
    /// optional `class` metatype suffix and generic parameter list) or a
    /// parenthesised type group `( ... )`.
    ///
    /// Returns the offset after the operand, or `None` if no type operand
    /// starts at `offset`. A malformed generic parameter list after a valid
    /// type name is tolerated (the offset stops at the `(`) so the parser can
    /// emit the specific diagnostic — matching the pre-existing lookahead
    /// behaviour.
    ///
    /// Its recursion (generic arguments, grouping parentheses, and the
    /// method-header check a shape type makes on each later line) is bounded
    /// by [`MAX_NESTING_DEPTH`] through [`Self::bounded_type_lookahead`]
    /// (BT-5181).
    fn skip_type_operand(&self, offset: usize) -> Option<usize> {
        self.bounded_type_lookahead(offset, || self.skip_type_operand_unguarded(offset))
    }

    /// Runs one recursive type-lookahead step at `offset` one level deeper.
    /// Past [`MAX_NESTING_DEPTH`] levels the operand at `offset` is skipped
    /// by bracket counting instead ([`Self::skip_type_operand_flat`]), so a
    /// well-formed header is still recognised and the parse itself reports
    /// the nesting, without recursing further (BT-5181).
    fn bounded_type_lookahead(
        &self,
        offset: usize,
        step: impl FnOnce() -> Option<usize>,
    ) -> Option<usize> {
        let depth = self.lookahead_depth.get();
        if depth >= MAX_NESTING_DEPTH {
            return self.skip_type_operand_flat(offset);
        }
        self.lookahead_depth.set(depth + 1);
        let result = step();
        self.lookahead_depth.set(depth);
        result
    }

    /// Skips the type operand at `offset` — a bracketed group, or a type
    /// name with an optional bracketed argument list — by counting brackets,
    /// without recursion. Answers `None` if the group is not closed.
    ///
    /// The brackets are matched once for all tokens: this is asked at each of
    /// a run of nested groups, and unclosed ones reach to the end (BT-7257).
    fn skip_type_operand_flat(&self, offset: usize) -> Option<usize> {
        let mut o = offset;
        if is_type_name_token(self.peek_at(o)) {
            o = self.skip_type_name_with_metatype(o);
            if !matches!(self.peek_at(o), Some(TokenKind::LeftParen)) {
                return Some(o);
            }
        }
        let closer = self.brackets().closer(self.current + o)?;
        Some(closer + 1 - self.current)
    }

    /// [`Self::skip_type_operand`] without the depth bound.
    fn skip_type_operand_unguarded(&self, offset: usize) -> Option<usize> {
        if matches!(self.peek_at(offset), Some(TokenKind::LeftParen)) {
            return self.remembered(
                Lookahead::TypeGroup,
                offset,
                self.lookahead_depth.get(),
                || self.skip_grouped_type(offset),
            );
        }
        if matches!(self.peek_at(offset), Some(TokenKind::MapOpen)) {
            return self.remembered(Lookahead::Shape, offset, self.lookahead_depth.get(), || {
                self.skip_shape_type(offset)
            });
        }
        if !is_type_name_token(self.peek_at(offset)) {
            return None;
        }
        let mut o = self.skip_type_name_with_metatype(offset);
        // Skip generic type parameters: `Name(Type, Type, ...)`
        if matches!(self.peek_at(o), Some(TokenKind::LeftParen))
            && let Some(after) = self.skip_paren_type_params(o)
        {
            o = after;
        }
        Some(o)
    }

    /// Skips a map-shape type `#{ ... }` (ADR 0147) in lookahead context.
    ///
    /// Answers the offset after the `}` that closes the `#{` at `offset` by
    /// brace depth (a shape's contents contain `=>`, so the generic type-chain
    /// skippers cannot be reused), or `None` if the shape is unclosed.
    fn skip_shape_type(&self, offset: usize) -> Option<usize> {
        debug_assert!(matches!(self.peek_at(offset), Some(TokenKind::MapOpen)));
        let shape = self.brackets().shape(self.current + offset)?;
        // A line starting a method definition (unary, binary or keyword: the
        // same recogniser `recover_shape_field` uses) is never part of a
        // shape: the shape is unclosed. Only the lines directly inside it are
        // asked, so a method start inside a nested unclosed shape is not a
        // stop here, though recovery stops at any depth.
        if shape
            .lines
            .iter()
            .any(|line| self.is_method_definition_at(line - self.current))
        {
            return None;
        }
        Some(shape.closer + 1 - self.current)
    }

    /// Where the brackets of the tokens close.
    fn brackets(&self) -> &BracketTable {
        self.count_step();
        self.brackets
            .get_or_init(|| BracketTable::new(&self.tokens))
    }

    /// Skips a parenthesised type group `( Type (op Type)* )` in lookahead
    /// context, keeping lookahead in lock-step with
    /// `parse_single_type_annotation`'s grouping-paren branch.
    ///
    /// Starting at the `(` token, advances past the matching `)` and returns
    /// the offset after it. Returns `None` if the contents are not a type
    /// chain or the closing `)` is missing.
    fn skip_grouped_type(&self, offset: usize) -> Option<usize> {
        debug_assert!(matches!(self.peek_at(offset), Some(TokenKind::LeftParen)));
        let mut o = offset + 1; // past `(`
        o = self.skip_type_operand(o)?;
        while self.is_type_chain_operator(o) {
            o += 1;
            o = self.skip_type_operand(o)?;
        }
        if matches!(self.peek_at(o), Some(TokenKind::RightParen)) {
            Some(o + 1)
        } else {
            None
        }
    }

    /// Skips a parenthesized type parameter list in lookahead context.
    ///
    /// Starting at the `(` token, advances past `(Type, Type, ...)` and returns
    /// the offset after the closing `)`. Returns `None` if the sequence is
    /// malformed (e.g., missing closing paren or non-identifier content).
    ///
    /// Also tolerates the removed bounded form `(T :: Printable, E)` — skips the
    /// `:: Bound` portion, so the declaration still looks like a class header
    /// and the declaration parser reports the removal (BT-5347) instead of a
    /// confusing follow-on error. Also handles `class` metatype suffixes in
    /// type argument position: `List(Actor class)`.
    pub(super) fn skip_paren_type_params(&self, offset: usize) -> Option<usize> {
        // Recursive through `skip_type_param`'s tolerated-bound branch
        // (`T :: P(T :: P(...`), which does not pass `skip_type_operand`.
        self.bounded_type_lookahead(offset, || {
            self.remembered(
                Lookahead::TypeParams,
                offset,
                self.lookahead_depth.get(),
                || self.skip_paren_type_params_unguarded(offset),
            )
        })
    }

    /// [`Self::skip_paren_type_params`] without the depth bound.
    fn skip_paren_type_params_unguarded(&self, offset: usize) -> Option<usize> {
        debug_assert!(matches!(self.peek_at(offset), Some(TokenKind::LeftParen)));
        let mut o = offset + 1; // past `(`
        // Handle empty parens `()`
        if matches!(self.peek_at(o), Some(TokenKind::RightParen)) {
            return Some(o + 1);
        }
        // First type param
        o = self.skip_type_param(o)?;
        // Additional type params: `, Type`
        while is_comma_opt(self.peek_at(o)) {
            o += 1;
            o = self.skip_type_param(o)?;
        }
        if matches!(self.peek_at(o), Some(TokenKind::RightParen)) {
            Some(o + 1)
        } else {
            None
        }
    }

    /// Skips one type parameter/argument in lookahead context: a type
    /// operand (name with optional metatype/generics, or a parenthesised
    /// group — see [`skip_type_operand`](Self::skip_type_operand)), an
    /// tolerated `:: Bound` (removed, BT-5347), a nested generic parameter
    /// list after the bound, and any trailing `|`/`\`/`&` operator chain.
    ///
    /// Returns the offset after the parameter, or `None` if malformed.
    fn skip_type_param(&self, offset: usize) -> Option<usize> {
        let mut o = self.skip_type_operand(offset)?;
        // Skip a removed bound: `:: Protocol` (the declaration parser reports it)
        o = self.skip_removed_type_param_bound(o);
        // Nested generic after a bound: `T :: Printable(X)`
        if matches!(self.peek_at(o), Some(TokenKind::LeftParen)) {
            o = self.skip_paren_type_params(o)?;
        }
        // Operator chain in type param position: `Type | Type`, `Type \ #a`
        while self.is_type_chain_operator(o) {
            o += 1;
            o = self.skip_type_operand(o)?;
        }
        Some(o)
    }

    /// Skips a removed `:: Identifier` bound in lookahead context (BT-5347).
    ///
    /// If the token at `offset` is `::` (`TypeAnnotation`) followed by an identifier,
    /// returns the offset past both. Otherwise returns `offset` unchanged.
    ///
    /// Only an identifier is skipped, so a singleton `#foo` after `::` is not
    /// taken for a bound. Bounded type parameters are a parse error; lookahead
    /// tolerates the form so the declaration parser can say so.
    fn skip_removed_type_param_bound(&self, offset: usize) -> usize {
        if matches!(self.peek_at(offset), Some(TokenKind::DoubleColon))
            && matches!(self.peek_at(offset + 1), Some(TokenKind::Identifier(_)))
        {
            offset + 2
        } else {
            offset
        }
    }

    /// Checks if the token at `offset` starts a `=>` or `-> Type =>` pattern.
    ///
    /// Used to detect `class` as a method name (not a modifier) at three sites:
    /// `is_class_method` in `parse_class_body`, `is_at_method_definition`, and
    /// `parse_method_definition`.
    pub(super) fn is_fat_arrow_or_return_type(&self, offset: usize) -> bool {
        matches!(
            self.peek_at(self.skip_unchecked_markers(offset)),
            Some(TokenKind::FatArrow)
        )
            || self.is_return_type_then_fat_arrow(offset)
            // ADR 0066 Phase 4: `:: -> Type =>` extension type annotation syntax
            || self.is_double_colon_return_type_then_fat_arrow(offset)
    }

    /// Checks if there's a `:: -> Type =>` pattern at the given offset.
    ///
    /// This is the extension-style type annotation syntax (ADR 0066 Phase 4),
    /// used primarily on unary extension methods where there's no parameter to
    /// carry a `::` annotation: `Integer >> factorial :: -> Integer =>`.
    fn is_double_colon_return_type_then_fat_arrow(&self, offset: usize) -> bool {
        if !matches!(self.peek_at(offset), Some(TokenKind::DoubleColon)) {
            return false;
        }
        // After `::`, delegate to the standard `-> Type =>` check
        self.is_return_type_then_fat_arrow(offset + 1)
    }

    /// Checks if there's a `-> Type =>` or `-> Type | Type =>` pattern at the given offset.
    ///
    /// Also accepts `-> =>` (missing type) for error recovery — lets `parse_type_annotation`
    /// emit the specific error rather than failing to detect the method definition.
    pub(super) fn is_return_type_then_fat_arrow(&self, offset: usize) -> bool {
        if !matches!(self.peek_at(offset), Some(TokenKind::Arrow)) {
            return false;
        }
        // Skip -> Type (and possible | Type unions, generic params, groups)
        let mut o = offset + 1;
        // Allow `-> =>` (missing type) for error recovery
        if matches!(
            self.peek_at(self.skip_unchecked_markers(o)),
            Some(TokenKind::FatArrow)
        ) {
            return true;
        }
        // Must have at least one type operand: a type name (including a
        // trailing `class` metatype token, so `-> Self
        // class =>` and `-> Actor class | Nil =>` are recognized) or a
        // parenthesised group (`-> (A & B) \ #c =>`).
        let Some(after) = self.skip_type_operand(o) else {
            return false;
        };
        o = after;
        // Skip the type-operator chain: `| Type`, `\ Type`, `& Type`
        while self.is_type_chain_operator(o) {
            o += 1;
            let Some(after) = self.skip_type_operand(o) else {
                return false;
            };
            o = after;
        }
        matches!(
            self.peek_at(self.skip_unchecked_markers(o)),
            Some(TokenKind::FatArrow)
        )
    }

    /// Skips the method-level `@unchecked(param)` markers (ADR 0160 §9) that
    /// may sit between a method head and its `=>`, returning the offset after
    /// them (`offset` itself when there is none).
    ///
    /// Lenient on purpose: a malformed marker (`@unchecked`, `@unchecked()`,
    /// a missing `)`) is still skipped to its `)`, so the lookahead still
    /// recognises the method and [`Parser::parse_unchecked_marker`] reports
    /// the specific error instead of a "unexpected token in class body" cascade.
    pub(super) fn skip_unchecked_markers(&self, offset: usize) -> usize {
        let mut o = offset;
        while matches!(self.peek_at(o), Some(TokenKind::AtUnchecked)) {
            o += 1;
            if !matches!(self.peek_at(o), Some(TokenKind::LeftParen)) {
                continue;
            }
            // Bounded scan to the closing paren; never crosses the `=>`.
            for _ in 0..4 {
                o += 1;
                match self.peek_at(o) {
                    Some(TokenKind::RightParen) => {
                        o += 1;
                        break;
                    }
                    Some(TokenKind::FatArrow | TokenKind::AtUnchecked) | None => break,
                    _ => {}
                }
            }
        }
        o
    }

    /// Advance past a type-name token and an optional `class` metatype suffix.
    ///
    /// Given offset `o` pointing at an identifier (e.g. `Self`, `Actor`),
    /// returns the offset after it, plus a trailing `class` if the next token
    /// is the bare identifier `class` on the *same* line.
    /// A `class` token with a leading newline begins a new statement (e.g.
    /// the class-method definition on the following line) and is not consumed.
    ///
    /// Also called with a singleton `#foo` ([`TokenKind::Symbol`]) at
    /// `o`. A singleton is a single token with no metatype surface (`#foo class`
    /// is not a valid type), so it advances exactly one token — keeping this
    /// lookahead in lock-step with `parse_single_type_annotation`, which returns
    /// the `Singleton` immediately after the symbol.
    fn skip_type_name_with_metatype(&self, o: usize) -> usize {
        if matches!(self.peek_at(o), Some(TokenKind::Symbol(_))) {
            return o + 1;
        }
        // `package@Class` (ADR 0070 §4). A missing class name after the `@` is
        // tolerated, so that `parse_type_class_name` can report it.
        let o = if !matches!(self.peek_at(o + 1), Some(TokenKind::At)) {
            o
        } else if self.peek_token_at(o + 2).is_some_and(is_name_on_same_line) {
            o + 2
        } else {
            o + 1
        };
        if matches!(self.peek_at(o + 1), Some(TokenKind::Identifier(name)) if name == "class")
            && self
                .peek_token_at(o + 1)
                .is_some_and(|t| !t.has_leading_newline())
        {
            o + 2
        } else {
            o + 1
        }
    }

    /// Returns `true` if the token at `offset` continues a type annotation with
    /// a binary type operator: union `|`, difference `\`, intersection `&`, or
    /// the `\\` typo for `\` (ADR 0102 §3).
    ///
    /// Used by the lookahead helpers to skip over a type-operator chain when
    /// deciding whether a `-> Type =>` / `:: Type` sequence is a method header.
    /// The precedence distinction between `\`, `&`, and `|` is irrelevant here —
    /// these helpers only confirm the chain terminates at a `=>`/`)`; the parser
    /// enforces precedence in [`parse_difference_type`](Self::parse_difference_type).
    /// The `\\` typo is treated as a chain operator so the method is still
    /// recognised and the parser can emit the targeted "did you mean `\`?" error.
    pub(super) fn is_type_chain_operator(&self, offset: usize) -> bool {
        match self.peek_at(offset) {
            Some(TokenKind::Pipe) => true,
            Some(TokenKind::BinarySelector(s)) => {
                s.as_str() == "\\" || s.as_str() == "\\\\" || s.as_str() == "&"
            }
            _ => false,
        }
    }
    /// Parses a type annotation, including union types (`Integer | String`),
    /// difference types (`Symbol \ #foo`), and intersection types
    /// (`Collection(Object) & Comparable`).
    ///
    /// Precedence (ADR 0102 §3): `|` (union) is the loosest tier; `\`
    /// (difference) and `&` (intersection) bind tighter and share a tier, so
    /// `Integer | Symbol \ #foo` parses as `Integer | (Symbol \ #foo)`. The
    /// `\`/`&` tier is handled by
    /// [`parse_difference_type`](Self::parse_difference_type).
    pub(super) fn parse_type_annotation(&mut self) -> TypeAnnotation {
        // Generic arguments, grouping parentheses and shape fields all
        // recurse through here, so it runs one nesting level deeper
        // (BT-5181). Past the limit the rest of the type operand is skipped.
        let start = self.current_token().span();
        self.with_nesting(
            start,
            |p| {
                let end = p.skip_type_for_recovery();
                TypeAnnotation::Simple(Identifier::new("Error", start.merge(end)))
            },
            |p| p.bounded_type_level(Self::parse_type_annotation_unguarded),
        )
    }

    /// Consumes a type — operands joined by `|`, `&` or `\` — without
    /// recursion, for recovery once a type annotation is nested too deep.
    /// Answers the span of the last token consumed.
    fn skip_type_for_recovery(&mut self) -> Span {
        let mut end = self.skip_type_operand_for_recovery();
        while self.is_type_chain_operator(0) {
            self.advance();
            end = self.skip_type_operand_for_recovery();
        }
        end
    }

    /// Consumes one type operand — a name with its generic arguments, a
    /// parenthesised group or a shape — without recursion, for recovery
    /// once a type annotation is nested too deep. Answers the span of the
    /// last token consumed.
    fn skip_type_operand_for_recovery(&mut self) -> Span {
        let mut end = self.current_token().span();
        if is_type_name_token(Some(self.current_kind())) {
            end = self.advance().span();
            if matches!(self.current_kind(), TokenKind::At) {
                end = self.advance().span();
                if is_name_on_same_line(self.current_token()) {
                    end = self.advance().span();
                }
            }
            if !matches!(self.current_kind(), TokenKind::LeftParen) {
                return end;
            }
        }
        if self.current_kind().is_opening_bracket() {
            end = self.skip_bracketed_group();
        }
        end
    }

    /// Parses the type of a block parameter (`:x :: Integer`), one single
    /// type: a `|` after it is the block's separator, so a union, difference or
    /// intersection goes in parentheses. One written without them is reported
    /// at the type and parsed as it was meant (BT-7098).
    pub(super) fn parse_block_parameter_type(&mut self, parameter: &str) -> TypeAnnotation {
        let Some(length) = self.ungrouped_block_parameter_type() else {
            return self.parse_single_type_annotation();
        };
        let end = self.current + length;
        let ty = self.bounded_type_level(|p| p.parse_union_type_until(end));
        let kind = match &ty {
            TypeAnnotation::Union { .. } => "union",
            TypeAnnotation::Difference { .. } => "difference",
            TypeAnnotation::Intersection { .. } => "intersection",
            // Too long or too deep, which is reported already.
            _ => return ty,
        };
        self.diagnostics.push(
            Diagnostic::error(
                format!("The {kind} type of a block parameter must be in parentheses"),
                ty.span(),
            )
            .with_hint(format!(
                "Write `:{parameter} :: ({})`: without parentheses the first `|` ends the \
                 block's parameters",
                ty.type_name()
            )),
        );
        ty
    }

    /// The number of tokens of a block parameter's type that starts at the
    /// current token and needs parentheses but has none (`Integer | String` in
    /// `[:c :: Integer | String | …]`), or `None` when it is a single type.
    ///
    /// The type goes on over an operator when the header goes on after it, with
    /// another `|` or the next parameter: `|` is no operator of an expression,
    /// so no valid block body has one there. The body of `[:c :: Integer | c]`
    /// or `[:c :: Integer | A & b]` is not taken for a type.
    fn ungrouped_block_parameter_type(&self) -> Option<usize> {
        let mut end = self.skip_type_operand(0)?;
        let mut type_end = None;
        let mut operators = 0usize;
        while self.is_type_chain_operator(end) {
            if operators > 0 && matches!(self.peek_at(end), Some(TokenKind::Pipe)) {
                type_end = Some(end);
            }
            // The name of a type starts with a capital or is `nil`, `true` or
            // `false`; a variable's is neither: the last `|` before one is the
            // separator.
            if matches!(self.peek_at(end + 1), Some(TokenKind::Identifier(name))
                if name.starts_with(char::is_lowercase)
                    && ConstantValue::from_pseudo_variable(name).is_none())
            {
                return type_end;
            }
            let Some(next) = self.skip_type_operand(end + 1) else {
                return type_end;
            };
            operators += 1;
            end = next;
        }
        let at_next_parameter = matches!(self.peek_at(end), Some(TokenKind::Colon))
            && matches!(self.peek_at(end + 1), Some(TokenKind::Identifier(_)));
        if operators > 0 && at_next_parameter {
            Some(end)
        } else {
            type_end
        }
    }

    /// [`Self::parse_type_annotation`] without the nesting guard.
    fn parse_type_annotation_unguarded(&mut self) -> TypeAnnotation {
        self.parse_union_type_until(usize::MAX)
    }

    /// Parses a union type, `Type | Type | …`, or its only member. A `|` at or
    /// after the token index `end` is not part of it.
    fn parse_union_type_until(&mut self, end: usize) -> TypeAnnotation {
        // Unions are n-ary and associative, so a grouped union member —
        // `(A | B) | C`, only reachable via grouping parens — is
        // spliced into the enclosing union rather than nested. This keeps
        // the AST canonical: `(A | B) | C` and `A | B | C` are the same
        // annotation, and unparsing (`type_name`) round-trips.
        fn push_union_member(types: &mut Vec<TypeAnnotation>, ty: TypeAnnotation) {
            if let TypeAnnotation::Union { types: inner, .. } = ty {
                types.extend(inner);
            } else {
                types.push(ty);
            }
        }

        let first = self.parse_difference_type();

        // Check for union type: `Type | Type | ...`
        let at_member = |p: &Self| p.current < end && p.check(&TokenKind::Pipe);
        if !at_member(self) {
            return first;
        }

        let start_span = first.span();
        let mut types = Vec::new();
        push_union_member(&mut types, first);

        while at_member(self) {
            self.advance(); // consume `|`
            push_union_member(&mut types, self.parse_difference_type());
        }

        let end_span = types.last().map_or(start_span, TypeAnnotation::span);
        TypeAnnotation::Union {
            types,
            span: start_span.merge(end_span),
        }
    }

    /// Parses a difference/intersection type (`Type \ Type`, `Type & Type`),
    /// the shared precedence tier between unions (`|`) and single type atoms
    /// (ADR 0102 §3).
    ///
    /// `\` and `&` bind tighter than `|` and are each left-associative, so
    /// `A \ B \ C` parses as `(A \ B) \ C` and `A & B & C` parses as
    /// `(A & B) & C`. Per ADR 0102 §3, **mixing `&` and `\` in the same chain
    /// without explicit grouping is a deliberate parse error** — not a
    /// left-associative resolution, since `(A & B) \ C` and `A & (B \ C)`
    /// differ and neither reading is obviously dominant. Once the chain
    /// commits to one operator (whichever appears first), encountering the
    /// other emits a diagnostic; recovery keeps building the AST using the
    /// originally-committed operator so a single mismatch doesn't cascade
    /// into unrelated downstream errors.
    ///
    /// The `\`/`&` operators lex as ordinary `BinarySelector`s; they are
    /// special-cased *only* in type-annotation position — in a value
    /// expression they remain ordinary binary selectors, untouched. The
    /// modulo selector `\\` (two backslashes, which the lexer greedily
    /// merges) is almost certainly a typo for `\` here and gets a targeted
    /// diagnostic.
    fn parse_difference_type(&mut self) -> TypeAnnotation {
        let mut ty = self.parse_single_type_annotation();
        // Which operator this chain has committed to (`true` = `&`, `false` =
        // `\`) — `None` until the first `&`/`\` is seen. Used to reject a
        // same-tier operator switch without explicit grouping (ADR 0102 §3).
        let mut chain_is_and: Option<bool> = None;
        // `A & B & C ...` builds a left-deep tree, so the chain is capped
        // like a flat chain of sends (BT-5181).
        let mut links = 0usize;

        while let TokenKind::BinarySelector(op) = self.current_kind() {
            let op = op.clone();
            let is_chain_operator = matches!(op.as_str(), "\\" | "&" | "\\\\");
            if is_chain_operator && !self.chain_may_grow(&mut links, self.current_token().span()) {
                // Past the chain limit: consume the rest without building it.
                self.advance();
                let rest = self.parse_single_type_annotation();
                crate::ast_walker::dismantle_type_annotation(rest);
                continue;
            }
            match op.as_str() {
                // `\` — the difference operator, `&` — the intersection
                // operator. Both share this precedence tier.
                "\\" | "&" => {
                    let is_and = op.as_str() == "&";
                    match chain_is_and {
                        None => chain_is_and = Some(is_and),
                        Some(started) if started != is_and => {
                            self.error(
                                "Cannot mix `&` and `\\` in a type annotation without \
                                 parentheses; parenthesise to disambiguate",
                            );
                            // Recovery: keep building the AST using the
                            // originally-committed operator so this single
                            // diagnostic doesn't cascade into a confusing
                            // secondary error at the next token.
                        }
                        Some(_) => {}
                    }
                    self.advance(); // consume `\` or `&`
                    let rhs = self.parse_single_type_annotation();
                    let span = ty.span().merge(rhs.span());
                    ty = if chain_is_and == Some(true) {
                        TypeAnnotation::intersection(ty, rhs, span)
                    } else {
                        TypeAnnotation::difference(ty, rhs, span)
                    };
                }
                // `\\` — the modulo selector, greedily lexed from `\\`. In type
                // position this is a typo for the difference operator `\`.
                "\\\\" => {
                    self.error(
                        "Unexpected `\\\\` in type annotation; did you mean `\\` (type difference)?",
                    );
                    if chain_is_and.is_none() {
                        chain_is_and = Some(false);
                    }
                    self.advance(); // consume `\\` to recover
                    let excluded = self.parse_single_type_annotation();
                    let span = ty.span().merge(excluded.span());
                    ty = TypeAnnotation::difference(ty, excluded, span);
                }
                _ => break,
            }
        }

        if links > MAX_EXPRESSION_DEPTH {
            // A too-long chain becomes one error type, like a too-long chain
            // of sends (see `finish_chain`).
            let span = ty.span().merge(self.previous_token_span());
            crate::ast_walker::dismantle_type_annotation(ty);
            return TypeAnnotation::Simple(Identifier::new("Error", span));
        }
        ty
    }

    /// Whether the current token opens the type arguments of the name before it.
    fn is_at_type_arguments(&self) -> bool {
        matches!(self.current_kind(), TokenKind::LeftParen)
            && !(self.type_context == TypeContext::DeclarationEnd && self.is_at_column_0_paren())
    }

    /// Runs `parse` with `context` as the place its types are written.
    pub(super) fn in_type_context<T>(
        &mut self,
        context: TypeContext,
        parse: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = std::mem::replace(&mut self.type_context, context);
        let parsed = parse(self);
        self.type_context = outer;
        parsed
    }

    /// A type written inside brackets, where no statement can follow it.
    fn parse_bracketed_type(&mut self) -> TypeAnnotation {
        self.in_type_context(TypeContext::Annotation, Self::parse_type_annotation)
    }

    /// Parses a parenthesised, comma-separated type-argument list starting
    /// at the current `(`: `(T1, …, Tn)`. Answers the arguments and the span
    /// of the closing `)` (or of the token where it was expected).
    fn parse_generic_argument_list(&mut self) -> (Vec<TypeAnnotation>, Span) {
        self.advance(); // consume `(`
        let mut parameters = Vec::new();
        if !matches!(self.current_kind(), TokenKind::RightParen) {
            parameters.push(self.parse_bracketed_type());
            while is_comma(self.current_kind()) {
                self.advance(); // consume `,`
                parameters.push(self.parse_bracketed_type());
            }
        }
        let end_span = self.current_token().span();
        if matches!(self.current_kind(), TokenKind::RightParen) {
            self.advance(); // consume `)`
        } else {
            self.error("Expected ')' after generic type parameters");
        }
        (parameters, end_span)
    }

    /// Parses a single type annotation (no unions).
    ///
    /// Handles:
    /// - Simple types: `Integer`, `String`
    /// - Generic types: `Result(T, E)`, `Array(Integer)`, `Block(T, Result(R, E))`
    /// - Self type: `Self`
    /// - Self class metatype: `Self class`
    /// - Singleton types: `#foo` (a subtype of `Symbol`, ADR 0068)
    /// - Grouping parentheses: `(Type)` (see below)
    pub(super) fn parse_single_type_annotation(&mut self) -> TypeAnnotation {
        if matches!(self.current_kind(), TokenKind::LeftParen) {
            // Grouping parentheses in type-annotation position
            // (unblocking ADR 0102 §3's mixed `&`/`\` disambiguation). Parsed
            // *transparently*: the parenthesised annotation is returned with
            // its original shape — only the span widens to cover the parens
            // — rather than wrapping it in a new AST node. This is enough
            // because:
            // - the resolver (`type_resolver.rs`) matches on the existing
            //   variants and never needs to know grouping parens were there;
            // - `TypeAnnotation::type_name()` (the unparser) already
            //   re-derives parens where precedence demands them — the
            //   `Difference`/`Intersection` arms parenthesise a nested
            //   `Union`/opposite-operator operand — so a group that
            //   changed the parse (e.g. `(A & B) \ C`) round-trips, while a
            //   redundant group (e.g. `(Integer)`) collapses away, which is
            //   fine since it doesn't change the AST shape.
            // Recursing into `parse_type_annotation` (not
            // `parse_single_type_annotation`/`parse_difference_type`) allows
            // full unions and fresh `&`/`\` chains inside the group — the
            // mixed-operator diagnostic's `chain_is_and` state is local to
            // each `parse_difference_type` call, so a new chain started
            // inside the parens is independent of the chain outside it.
            let start = self.current_token().span();
            self.advance(); // consume `(`
            let inner = self.parse_bracketed_type();
            let end = if matches!(self.current_kind(), TokenKind::RightParen) {
                let end = self.current_token().span();
                self.advance(); // consume `)`
                end
            } else {
                self.error("Expected ')' to close grouping parentheses in type annotation");
                inner.span()
            };
            // The group's tree is the one the nested level measured, so its
            // recorded depth moves with the span (BT-5237).
            let span = start.merge(end);
            // A package-qualified name keeps its own spans: a rename replaces
            // the name's, and must not take the package with it.
            if matches!(&inner, TypeAnnotation::Simple(id) if id.package.is_some()) {
                return inner;
            }
            self.type_depths.respan_last(inner.span(), span);
            return inner.with_span(span);
        }
        if let TokenKind::Identifier(name) = self.current_kind() {
            let span = self.current_token().span();
            if name.as_str() == "Self" {
                self.advance();
                // Check for `Self class` metatype annotation on the same line.
                // A `class` token with a leading newline
                // starts a new statement — typically a class-method definition
                // on the next line — and must not be consumed as a metatype
                // suffix.
                if let TokenKind::Identifier(next) = self.current_kind()
                    && next.as_str() == "class"
                    && !self.current_token().has_leading_newline()
                {
                    let end_span = self.current_token().span();
                    self.advance();
                    return TypeAnnotation::SelfClass {
                        span: span.merge(end_span),
                    };
                }
                // `Self(T1, …, Tn)`: the receiver's class with new type
                // arguments. Where it may appear is the type checker's call.
                if self.is_at_type_arguments() {
                    let (arguments, end_span) = self.parse_generic_argument_list();
                    return TypeAnnotation::SelfApplied {
                        arguments,
                        span: span.merge(end_span),
                    };
                }
                TypeAnnotation::SelfType { span }
            } else {
                let ident = self.parse_type_class_name();
                let ident_span = ident.qualified_span();

                // Check for generic type parameters: `Name(Type, Type)`
                if self.is_at_type_arguments() {
                    let (parameters, end_span) = self.parse_generic_argument_list();
                    TypeAnnotation::Generic {
                        base: ident,
                        parameters,
                        span: ident_span.merge(end_span),
                    }
                } else if let TokenKind::Identifier(next) = self.current_kind() {
                    // Check for `<ClassName> class` metatype annotation.
                    // Require `class` to be on the same line as the class name so
                    // that `... -> Foo\nclass bar => ...` (a class-method
                    // definition on the next line) still parses correctly as a
                    // return type `Foo` followed by a new class method.
                    if next.as_str() == "class" && !self.current_token().has_leading_newline() {
                        let end_span = self.current_token().span();
                        self.advance();
                        TypeAnnotation::ClassOf {
                            class_name: ident,
                            span: ident_span.merge(end_span),
                        }
                    } else {
                        TypeAnnotation::Simple(ident)
                    }
                } else {
                    TypeAnnotation::Simple(ident)
                }
            }
        } else if matches!(self.current_kind(), TokenKind::MapOpen) {
            self.parse_shape_type()
        } else if let TokenKind::Symbol(name) = self.current_kind() {
            // Singleton type annotation `#foo` — a subtype of `Symbol`
            // (ADR 0068). `#name` is lexed as `TokenKind::Symbol(name)` (the `#`
            // is consumed by the lexer), so it surfaces in type position the
            // same way an identifier does. Composing with `parse_type_annotation`'s
            // `|` loop yields singleton unions (`#a | #b`, `Integer | #infinity`).
            let name = name.clone();
            let span = self.current_token().span();
            self.advance();
            TypeAnnotation::singleton(name, span)
        } else {
            let span = self.current_token().span();
            self.error("Expected type name");
            TypeAnnotation::Simple(Identifier::new("Error", span))
        }
    }

    /// Parses a class name in a type annotation or a type pattern, at the
    /// current identifier: `Parser`, or `json@Parser` with a package qualifier
    /// (ADR 0070 §4). Without a class name after the `@` it reports that and
    /// answers what stood before it.
    pub(super) fn parse_type_class_name(&mut self) -> Identifier {
        let first = self.parse_identifier("Expected type name");
        if !matches!(self.current_kind(), TokenKind::At) {
            return first;
        }
        self.advance(); // consume `@`
        let has_name = is_name_on_same_line(self.current_token());
        let is_class_name = matches!(
            self.current_kind(),
            TokenKind::Identifier(name) if name.chars().next().is_some_and(char::is_uppercase)
        );
        if !(has_name && is_class_name) {
            self.error("expected class name after '@' in qualified reference (e.g., json@Parser)");
            if has_name {
                self.advance();
            }
            return first;
        }
        let mut class = self.parse_identifier("Expected type name");
        class.package = Some(Box::new(first));
        class
    }

    /// Parses a map-shape type `#{ [?]#k => T, ..., ... }` (ADR 0147).
    ///
    /// The current token is `#{` ([`TokenKind::MapOpen`]). Fields are separated
    /// by `,`; because `,` and `?` are both binary-selector characters, a
    /// separator followed directly by an optional marker (`Integer,?#b`) lexes
    /// as one `,?` token, which is split here. A trailing `...` makes the shape
    /// open. Errors (non-symbol key, duplicate key, `...` not last, missing
    /// `=>`) are reported and parsing recovers to the next `,` or `}`.
    fn parse_shape_type(&mut self) -> TypeAnnotation {
        let start = self.current_token().span();
        self.advance(); // consume `#{`

        let mut fields: Vec<ShapeField> = Vec::new();
        let mut open = false;
        // An optional marker already consumed as part of a `,?` token.
        let mut pending_optional: Option<Span> = None;
        let mut need_separator = false;

        loop {
            if matches!(self.current_kind(), TokenKind::RightBrace | TokenKind::Eof) {
                break;
            }
            // Separator between fields.
            if need_separator {
                if !self.parse_shape_separator(&mut pending_optional) {
                    break;
                }
                need_separator = false;
                // Allow a trailing comma before `}`.
                if matches!(self.current_kind(), TokenKind::RightBrace)
                    && pending_optional.is_none()
                {
                    break;
                }
            }

            if matches!(self.current_kind(), TokenKind::Ellipsis) {
                open = true;
                if self.parse_shape_ellipsis(&mut pending_optional) {
                    continue;
                }
                break;
            }

            // Optional marker: `?` (separate token), or one split off `,?`.
            let mut optional = false;
            let mut field_start = self.current_token().span();
            if let Some(sp) = pending_optional.take() {
                optional = true;
                field_start = sp;
            } else if matches!(self.current_kind(), TokenKind::BinarySelector(s) if s.as_str() == "?")
            {
                optional = true;
                self.advance();
            }

            let (key, key_span) = if let TokenKind::Symbol(name) = self.current_kind() {
                let r = (name.clone(), self.current_token().span());
                self.advance();
                r
            } else {
                self.error("Shape type keys must be symbol literals (e.g. `#name => String`)");
                if !self.recover_shape_field() {
                    break;
                }
                need_separator = true;
                continue;
            };

            if !matches!(self.current_kind(), TokenKind::FatArrow) {
                self.error("Expected '=>' after shape type key");
                if !self.recover_shape_field() {
                    break;
                }
                need_separator = true;
                continue;
            }
            self.advance(); // consume `=>`

            let value = self.parse_bracketed_type();
            let span = field_start.merge(value.span());
            self.push_shape_field(
                &mut fields,
                ShapeField {
                    key,
                    key_span,
                    value,
                    optional,
                    span,
                },
            );
            need_separator = true;
        }

        let end = self.current_token().span();
        if matches!(self.current_kind(), TokenKind::RightBrace) {
            self.advance();
        } else {
            self.error("Expected '}' to close shape type");
        }
        TypeAnnotation::Shape {
            fields,
            open,
            span: start.merge(end),
        }
    }

    /// Consumes a shape's `...` marker. Returns `true` when more entries
    /// follow (an error: `...` must be last), so parsing should continue.
    fn parse_shape_ellipsis(&mut self, pending_optional: &mut Option<Span>) -> bool {
        let ellipsis_span = self.current_token().span();
        self.advance();
        if pending_optional.take().is_some() {
            self.diagnostics.push(Diagnostic::error(
                "`?` must precede a symbol key in a shape type",
                ellipsis_span,
            ));
        }
        // Allow a trailing comma after `...` before `}`.
        if is_comma(self.current_kind()) && matches!(self.peek_at(1), Some(TokenKind::RightBrace)) {
            self.advance();
        }
        if matches!(self.current_kind(), TokenKind::RightBrace | TokenKind::Eof) {
            return false;
        }
        self.diagnostics.push(Diagnostic::error(
            "`...` must be the last entry in a shape type",
            ellipsis_span,
        ));
        // Recovery: keep parsing the remaining fields.
        if is_comma(self.current_kind()) {
            self.advance();
        } else if matches!(self.current_kind(), TokenKind::BinarySelector(s) if s.as_str() == ",?")
        {
            *pending_optional = Some(self.current_token().span());
            self.advance();
        }
        true
    }

    /// Consumes the `,` / `,?` separator between shape fields. A `,?` token is
    /// split: its optional marker is returned through `pending_optional`. On a
    /// missing separator, reports an error and recovers to the next separator;
    /// returns `false` when none is found (the shape ends here).
    fn parse_shape_separator(&mut self, pending_optional: &mut Option<Span>) -> bool {
        let is_comma_question =
            |k: &TokenKind| matches!(k, TokenKind::BinarySelector(s) if s.as_str() == ",?");
        if !is_comma(self.current_kind()) && !is_comma_question(self.current_kind()) {
            self.error("Expected ',' or '}' in shape type");
            if !self.recover_shape_field() {
                return false;
            }
        }
        if is_comma_question(self.current_kind()) {
            *pending_optional = Some(self.current_token().span());
        }
        self.advance();
        true
    }

    /// Appends `field` to a shape's fields, reporting a duplicate key.
    fn push_shape_field(&mut self, fields: &mut Vec<ShapeField>, field: ShapeField) {
        if fields.iter().any(|f| f.key == field.key) {
            self.diagnostics.push(Diagnostic::error(
                format!("Duplicate key `#{}` in shape type", field.key),
                field.key_span,
            ));
        } else {
            fields.push(field);
        }
    }

    /// Skips tokens to the next top-level `,` / `,?` inside a shape type.
    ///
    /// Returns `true` when it stopped on a separator. It stops (returning
    /// `false`) at the shape's closing `}`, an unmatched `)` / `]`, EOF, or a
    /// new method definition starting a line, so an unclosed shape never
    /// swallows the declarations that follow it. Every bracket opener counts
    /// toward nesting, so a `,` inside a later literal is not mistaken for a
    /// field separator.
    fn recover_shape_field(&mut self) -> bool {
        let mut depth = 0usize;
        loop {
            if depth == 0
                && self.current_token().has_leading_newline()
                && self.is_at_method_definition()
            {
                return false;
            }
            match self.current_kind() {
                TokenKind::Eof => return false,
                TokenKind::LeftParen
                | TokenKind::LeftBracket
                | TokenKind::LeftBrace
                | TokenKind::MapOpen
                | TokenKind::ListOpen
                | TokenKind::ArrayOpen => depth += 1,
                TokenKind::RightParen | TokenKind::RightBracket | TokenKind::RightBrace => {
                    if depth == 0 {
                        return false;
                    }
                    depth -= 1;
                }
                TokenKind::BinarySelector(s) if depth == 0 && (s == "," || s == ",?") => {
                    return true;
                }
                _ => {}
            }
            self.advance();
        }
    }

    /// Parses an optional return type annotation before `=>`.
    ///
    /// Accepts two forms:
    /// - `-> ReturnType` (standard: `factorial -> Integer =>`)
    /// - `:: -> ReturnType` (extension-style: `Integer >> factorial :: -> Integer =>`)
    ///
    /// The `:: ->` form (ADR 0066 Phase 4) provides a clear visual separator
    /// between the selector and return type, especially useful on unary
    /// extension methods where there are no parameters to carry `::` annotations.
    pub(super) fn parse_optional_return_type(&mut self) -> Option<TypeAnnotation> {
        // Handle `:: -> Type` syntax (ADR 0066: extension type annotations)
        if matches!(self.current_kind(), TokenKind::DoubleColon)
            && matches!(self.peek_at(1), Some(TokenKind::Arrow))
        {
            self.advance(); // consume `::`
            self.advance(); // consume `->`
            return Some(self.parse_type_annotation());
        }
        if matches!(self.current_kind(), TokenKind::Arrow) {
            self.advance(); // consume `->`
            Some(self.parse_type_annotation())
        } else {
            None
        }
    }
}
