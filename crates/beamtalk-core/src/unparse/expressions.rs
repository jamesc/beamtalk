// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Expression unparsing: statements, literals, message sends, pipeline re-sugaring, blocks, cascades, match arms and collection literals.
//! Split from `mod.rs`; see the module docs there.

use super::layout::{render, render_flat};
use super::{
    BinaryEndianness, BinarySegment, BinarySegmentType, BinarySignedness, Block, BlockParameter,
    CascadeMessage, CommentAttachment, CommentKind, Document, Expression, ExpressionStatement,
    GapComments, GapSlot, Identifier, KeywordPart, Literal, LiteralCommentSlots, LiteralComments,
    MapPair, MapPatternDefault, MapPatternKey, MatchArm, MessageSelector, Pattern, PipelineSends,
    Span, StringSegment, TypeAnnotation, binary_binding_power, break_, concat, docvec, fill, fits,
    fits_after_break, fits_first_line, fits_first_line_after_break, group, if_broken, join_docs,
    leaf, line, nest, nest_if_broken, nil, shared, unparse_comment,
    unparse_comment_attachment_leading, unparse_expect_categories, unparse_keyword_part,
    unparse_type_annotation, unparse_type_annotation_wrapping,
};
use crate::source_analysis::{TokenKind, is_binary_selector, lex_with_eof, parse_integer_literal};

/// Builds a [`Document`] for an [`ExpressionStatement`].
///
/// Emits leading comments (one per line before the expression) and
/// trailing comment (end of line after the expression).
#[must_use]
pub(crate) fn unparse_expression_statement(stmt: &ExpressionStatement) -> Document<'static> {
    unparse_expression_statement_with(stmt, unparse_expression(&stmt.expression))
}

/// [`unparse_expression_statement`] with the statement's expression already
/// unparsed as `expression`.
pub(crate) fn unparse_expression_statement_with(
    stmt: &ExpressionStatement,
    expression: Document<'static>,
) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Leading comments — each on its own line before the expression
    docs.extend(unparse_comment_attachment_leading(&stmt.comments));

    // The expression
    docs.push(expression);

    // Trailing comment — end of the same line
    if let Some(trail) = &stmt.comments.trailing {
        docs.push(Document::Str("  "));
        docs.push(unparse_comment(trail));
    }

    concat(docs)
}

#[cfg(test)]
thread_local! {
    /// Counts [`unparse_expression`] calls on this thread, so tests can
    /// assert that unparse does work linear in the tree size (BT-4531).
    pub(crate) static UNPARSE_EXPRESSION_CALLS: std::cell::Cell<usize> =
        const { std::cell::Cell::new(0) };
}

/// Builds a [`Document`] for an [`Expression`].
#[must_use]
#[allow(clippy::too_many_lines)]
pub(crate) fn unparse_expression(expr: &Expression) -> Document<'static> {
    #[cfg(test)]
    UNPARSE_EXPRESSION_CALLS.with(|n| n.set(n.get() + 1));
    match expr {
        Expression::Literal(lit, span) => unparse_literal_at(lit, *span),
        Expression::Identifier(id) => unparse_identifier(id),
        Expression::ClassReference { name, package, .. } => {
            leaf::class_ref(package.as_ref().map(|pkg| pkg.name.as_str()), &name.name)
        }
        Expression::Super(_) => Document::Str("super"),
        Expression::FieldAccess {
            receiver, field, ..
        } => {
            docvec![unparse_expression(receiver), ".", leaf::ident(&field.name),]
        }
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            is_cast,
            ..
        } => {
            if let Some(pipeline) = Pipeline::of(expr) {
                return pipeline.unparse();
            }
            // Flatten ++ chains for width-aware line breaking
            if matches!(selector, MessageSelector::Binary(op) if op.as_str() == "++")
                && !*is_cast
                && let Some(doc) = unparse_concat_chain(expr)
            {
                return doc;
            }
            unparse_message_send(receiver, selector, arguments, *is_cast)
        }
        Expression::Block(block) => unparse_block(block),
        Expression::Assignment {
            target,
            value,
            type_annotation,
            ..
        } => {
            let target_doc = unparse_expression(target);
            let value_doc = docvec![" :=", value_with_separator(value, " ")];
            if let Some(ann) = type_annotation {
                let ann = group(unparse_type_annotation_wrapping(ann));
                docvec![target_doc, " :: ", ann, value_doc]
            } else {
                docvec![target_doc, value_doc]
            }
        }
        Expression::Return { value, .. } => {
            docvec!["^", value_with_separator(value, "")]
        }
        Expression::Cascade {
            receiver, messages, ..
        } => unparse_cascade(receiver, messages),
        Expression::Parenthesized { expression, span } => {
            // Comments just inside the parentheses (BT-5183).
            let open = gap_comments(span.start(), GapSlot::AfterOpenParen);
            let close = gap_comments(span.end(), GapSlot::BeforeCloseParen);
            if open.is_none() && close.is_none() {
                // BT-6375 rule 4: a parenthesised expression that does not
                // fit on a line closes with its `)` on a line of its own, at
                // the indent of the line the `(` opens on, so a message after
                // it (`) reversed`) is plain to see instead of hidden after
                // `]])`.
                let inner = unparse_expression(expression);
                let closer = if inner.contains_hard_line() {
                    line()
                } else {
                    break_("", "")
                };
                group(docvec!["(", inner, closer, ")"])
            } else {
                // The `)` after a close-gap comment starts its own line at
                // the enclosing indentation.
                docvec![
                    "(",
                    nest(
                        1,
                        docvec![
                            open.as_ref().map_or_else(nil, gap_break),
                            unparse_expression(expression),
                        ]
                    ),
                    close.as_ref().map_or_else(nil, gap_break),
                    ")"
                ]
            }
        }
        Expression::Match {
            value,
            arms,
            exhaustive,
            ..
        } => {
            // `x |> match: [...]`: the stage's keyword message is `match:`.
            if let Some(pipeline) = Pipeline::of(expr) {
                return pipeline.unparse();
            }
            let gap = gap_comments(value.span().end(), GapSlot::BeforeMatch);
            let open = gap_comments(value.span().end(), GapSlot::AfterMatchOpen);
            unparse_match(
                unparse_expression(value),
                gap.as_ref(),
                open.as_ref(),
                arms,
                *exhaustive,
            )
        }
        Expression::MapLiteral { pairs, span } => unparse_map_literal(pairs, *span),
        Expression::ListLiteral {
            elements,
            tail,
            span,
        } => unparse_list_literal(elements, tail.as_deref(), *span),
        Expression::ArrayLiteral { elements, span } => unparse_array_literal(elements, *span),
        Expression::TupleLiteral { elements, span } => unparse_tuple_literal(elements, *span),
        Expression::Primitive {
            name,
            is_quoted,
            is_intrinsic,
            is_inferred,
            no_user_code,
            ..
        } => {
            let directive = if *is_intrinsic {
                "@intrinsic"
            } else {
                "@primitive"
            };
            let pragma = if *is_inferred {
                // Bare `@primitive` — selector inferred from the method.
                docvec![directive]
            } else if *is_quoted {
                docvec![directive, " \"", leaf::string_content(name), "\""]
            } else {
                docvec![directive, " ", leaf::ident(name)]
            };
            if *no_user_code {
                docvec![pragma, " no_user_code"]
            } else {
                pragma
            }
        }
        Expression::StringInterpolation { segments, .. } => unparse_string_interpolation(segments),
        Expression::BinaryConstruction { segments, .. } => {
            unparse_binary_segments(segments, unparse_expression)
        }
        Expression::ExpectDirective {
            categories, reason, ..
        } => {
            let base = docvec!["@expect ", unparse_expect_categories(categories)];
            if let Some(reason) = reason {
                docvec![base, " \"", leaf::string_content(reason), "\""]
            } else {
                base
            }
        }
        Expression::Error { message, .. } => {
            // Emit a comment indicating the error rather than nothing.
            // Only reachable for a programmatically built AST: `format_source`
            // refuses any source with parse errors. A `//` comment ends at the
            // line break, so keep the message on one line and break after it
            // (block comments do not exist, BT-5229). The marker belongs in
            // statement position; mid-expression it is not valid source.
            let one_line = message.as_str().replace(['\r', '\n'], " ");
            docvec!["// error: ", leaf::raw_text(&one_line), line()]
        }
        Expression::DestructureAssignment { pattern, value, .. } => {
            docvec![
                unparse_pattern(pattern),
                " :=",
                value_with_separator(value, " ")
            ]
        }
        Expression::Spread { name, .. } => {
            docvec!["...", leaf::ident(&name.name)]
        }
    }
}

// --- Literal unparsing ---

pub(super) fn unparse_literal(lit: &Literal) -> Document<'static> {
    match lit {
        Literal::Integer(n) => leaf::int_lit(*n),
        Literal::BigInteger(digits) => leaf::big_int_lit(digits),
        Literal::Float(f) => leaf::float_lit(*f),
        Literal::String(s) => {
            // The lexer unescapes doubled delimiters ("" → ") in the AST.
            // We re-escape any bare " using the Beamtalk convention: double it ("").
            docvec!["\"", leaf::string_content(s), "\""]
        }
        Literal::Symbol(s) => {
            // Symbols: #name or #'name with spaces'
            if needs_symbol_quoting(s) {
                docvec!["#'", leaf::quoted_symbol_content(s), "'"]
            } else {
                docvec!["#", leaf::symbol_content(s)]
            }
        }
        Literal::List(items) => {
            // Literal list: #(1, 2, 3)
            if items.is_empty() {
                Document::Str("#()")
            } else {
                let item_docs: Vec<Document<'static>> = items.iter().map(unparse_literal).collect();
                unparse_collection("#(", ")", item_docs, None)
            }
        }
        // $a, $\n, $\t etc. — re-escape control characters (see `leaf::char_lit`)
        Literal::Character(c) => leaf::char_lit(*c),
    }
}

/// Whether symbol `s` must be printed quoted (`#'…'`).
///
/// A symbol is printed bare only when it is an identifier or keyword symbol
/// (`#foo`, `#at:put:`) **and** the lexer reads the bare spelling back as
/// that same single symbol token (BT-5183). Asking the lexer, rather than
/// restating its rules, keeps the two from drifting: the lexer's bare
/// symbols are ASCII-only, so `#'café'` must stay quoted. Binary-operator
/// symbols, which the lexer also accepts bare, print quoted (`#'+'`) when
/// there is no source spelling to keep; [`unparse_literal_at`] keeps a bare
/// `#+` bare (BT-5781).
fn needs_symbol_quoting(s: &str) -> bool {
    let starts_like_identifier = s
        .chars()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_');
    !starts_like_identifier || !reads_back_as_bare_symbol(s)
}

/// Whether `#s` lexes as the one symbol token `s`, with nothing around it.
fn reads_back_as_bare_symbol(s: &str) -> bool {
    let mut bare = String::with_capacity(s.len() + 1);
    bare.push('#');
    bare.push_str(s);
    let tokens = lex_with_eof(&bare);
    matches!(
        tokens.as_slice(),
        [symbol, eof]
            if matches!(symbol.kind(), TokenKind::Symbol(name) if name == s)
                && symbol.trailing_trivia().is_empty()
                && eof.leading_trivia().is_empty()
                && matches!(eof.kind(), TokenKind::Eof)
    )
}

/// Prints the literal at `span`, using its source spelling when it is a
/// number (BT-5183): `16rFF` stays `16rFF` rather than becoming `255`; or a
/// binary-selector symbol written bare (BT-5781): `#+` stays `#+`.
pub(super) fn unparse_literal_at(lit: &Literal, span: Span) -> Document<'static> {
    if matches!(
        lit,
        Literal::Integer(_) | Literal::BigInteger(_) | Literal::Float(_)
    ) && let Some(doc) = source_number_spelling(lit, span)
    {
        return doc;
    }
    if let Literal::Symbol(s) = lit
        && written_bare(s, span)
    {
        return leaf::bare_binary_symbol(s);
    }
    unparse_literal(lit)
}

/// Whether the binary-selector symbol `s`, whose token spans `span`, was
/// written bare (BT-5781). A bare symbol's token is `#` plus its name, one
/// byte longer than the name; a quoted one (`#'…'`) is at least three
/// longer. Only binary-selector symbols are the writer's choice: identifier
/// and keyword symbols always print bare, others always quoted
/// ([`needs_symbol_quoting`]). The bare spelling is checked by lexing it back.
/// A name ending in `\` always prints quoted: before a `}` in a string
/// interpolation, `#\}` would read as the escape `\}`.
fn written_bare(s: &str, span: Span) -> bool {
    is_binary_selector(s)
        && !s.ends_with('\\')
        && u32::try_from(s.len() + 1).is_ok_and(|bare_len| bare_len == span.len())
        && reads_back_as_bare_symbol(s)
}

/// A collection literal or pattern (BT-6308): one group, like a map: on one line when it fits where it stands, otherwise
/// one element per line, indented one level, with the closer on its own
/// line. A `tail` (`#(a, b | rest)`) goes on the last line, after a `|`. An
/// element with a newline of its own (a multi-statement block) forces the
/// one-per-line form, because a group measures only up to that newline.
fn unparse_collection(
    open: &'static str,
    close: &'static str,
    docs: Vec<Document<'static>>,
    tail: Option<Document<'static>>,
) -> Document<'static> {
    let forced = docs
        .iter()
        .chain(tail.iter())
        .any(Document::contains_hard_line);
    let separator = |flat: &'static str| if forced { line() } else { break_("", flat) };
    let last = docs.len().saturating_sub(1);
    let mut body: Vec<Document<'static>> = Vec::new();
    for (i, doc) in docs.into_iter().enumerate() {
        if i > 0 {
            body.push(Document::Str(","));
            body.push(separator(" "));
        } else {
            body.push(separator(""));
        }
        body.push(if i < last { before_comma(doc) } else { doc });
    }
    if let Some(tail) = tail {
        body.push(separator(" "));
        body.push(docvec!["| ", tail]);
    }
    let doc = docvec![open, nest(2, concat(body)), separator(""), close];
    if forced { doc } else { group(doc) }
}

/// `doc` with its last printed token quoted when that token is a bare
/// binary-selector symbol ([`leaf::bare_binary_symbol`]), so that a `,`
/// can follow it (BT-5781): `#+,` would lex as the one symbol `+,`.
/// Anything else is returned unchanged; a trailing line break or space ends
/// the search, since the symbol is then not the last token.
fn before_comma(doc: Document<'static>) -> Document<'static> {
    if let Some(name) = leaf::bare_binary_symbol_name(&doc) {
        return docvec!["#'", leaf::quoted_symbol_content(name), "'"];
    }
    match doc {
        Document::Vec(mut docs) => {
            if let Some(i) = docs.iter().rposition(|d| !matches!(d, Document::Nil)) {
                let last = std::mem::replace(&mut docs[i], Document::Nil);
                docs[i] = before_comma(last);
            }
            Document::Vec(docs)
        }
        Document::Nest(indent, inner) => Document::Nest(indent, Box::new(before_comma(*inner))),
        Document::Group(inner) => Document::Group(Box::new(before_comma(*inner))),
        Document::Fill(inner) => Document::Fill(Box::new(before_comma(*inner))),
        // A shared document is copied once here: this runs only when the last
        // token before a comma is checked.
        Document::Shared(inner) => before_comma((*inner).clone()),
        // A choice by fit prints one of two documents, each ending in the
        // token. Its probes only measure, and may be a few columns wide of
        // the printed text.
        Document::Fits {
            probes,
            restart,
            cap,
            first_line,
            yes,
            no,
        } => Document::Fits {
            probes,
            restart,
            cap,
            first_line,
            yes: Box::new(before_comma(*yes)),
            no: Box::new(before_comma(*no)),
        },
        other => other,
    }
}

/// The source spelling of the number `lit` at `span`, if one was recorded
/// and it reads back as exactly `lit`.
///
/// The spelling is keyed by the number token's span. A negated literal —
/// a match-arm pattern, binary segment or map-pattern default written
/// `- 5`, `<<- 16rFF:8>>` or `= -16r50`, the only places the parser negates
/// a number — holds the negated value, and its span may also cover the `-`
/// (a negated map-pattern default's span starts at its `=`), so the one spelling inside the span
/// is used with the sign moved onto it (`-5`), or, where that does not lex
/// back as one token (`-16rFF` reads as `-16 rFF`), kept as a separate `- `. Every candidate is checked by lexing
/// and parsing it back; when none reads back as `lit`, `None` is returned
/// and the value is printed canonically (and the round-trip check in
/// `format_source` then reports the lost spelling rather than writing it).
fn source_number_spelling(lit: &Literal, span: Span) -> Option<Document<'static>> {
    let recorded = LITERAL_COMMENTS.with(|current| {
        let table = current.borrow();
        table.spelling(span).cloned().or_else(|| {
            let mut inside = table.spellings_within(span);
            if inside.len() == 1 {
                inside.pop()
            } else {
                None
            }
        })
    })?;
    if number_reads_back_as(&recorded, lit) {
        return Some(leaf::number_spelling(recorded));
    }
    let negated = negate_literal(lit)?;
    if let Some(positive) = recorded.strip_prefix('-') {
        return number_reads_back_as(positive, lit).then(|| leaf::number_spelling(positive));
    }
    let mut joined = String::from("-");
    joined.push_str(&recorded);
    if number_reads_back_as(&joined, lit) {
        return Some(leaf::number_spelling(joined));
    }
    number_reads_back_as(&recorded, &negated)
        .then(|| docvec!["- ", leaf::number_spelling(recorded)])
}

/// A binary segment's `unit:` value, in its source spelling (`unit:16r8`)
/// when one was recorded (BT-5183). The AST keeps no span for the unit, but
/// it is the last number written in its segment (the value and size come
/// before the `/`), so the segment's last recorded spelling is the unit's
/// when it reads back as the unit.
fn unparse_unit(unit: usize, segment: Span) -> Document<'static> {
    let spelling =
        LITERAL_COMMENTS.with(|current| current.borrow().spellings_within(segment).pop());
    match (spelling, i64::try_from(unit)) {
        (Some(spelling), Ok(value))
            if number_reads_back_as(&spelling, &Literal::Integer(value)) =>
        {
            leaf::number_spelling(spelling)
        }
        _ => leaf::nat_lit(unit),
    }
}

/// `-lit` for a number literal, if it is representable.
fn negate_literal(lit: &Literal) -> Option<Literal> {
    match lit {
        Literal::Integer(_) | Literal::BigInteger(_) | Literal::Float(_) => {
            Some(lit.clone().negated())
        }
        _ => None,
    }
}

/// Whether `spelling` lexes as one number token whose value is exactly `lit`.
fn number_reads_back_as(spelling: &str, lit: &Literal) -> bool {
    let tokens = lex_with_eof(spelling);
    let [token, eof] = tokens.as_slice() else {
        return false;
    };
    if !matches!(eof.kind(), TokenKind::Eof)
        || !token.trailing_trivia().is_empty()
        || !eof.leading_trivia().is_empty()
    {
        return false;
    }
    match (token.kind(), lit) {
        (TokenKind::Integer(text), Literal::Integer(_) | Literal::BigInteger(_)) => {
            text == spelling && parse_integer_literal(text).is_ok_and(|v| v == *lit)
        }
        (TokenKind::Float(text), Literal::Float(value)) => {
            text == spelling
                && text
                    .parse::<f64>()
                    .is_ok_and(|v| v.to_bits() == value.to_bits())
        }
        _ => false,
    }
}

// --- Identifier unparsing ---

fn unparse_identifier(id: &Identifier) -> Document<'static> {
    leaf::ident(&id.name)
}

// --- Message send unparsing ---

/// The operand slot an expression is unparsed into (BT-4059).
#[derive(Debug, Clone, Copy)]
enum OperandSlot<'a> {
    /// The receiver of a unary send.
    UnaryReceiver,
    /// The receiver of a binary send with this operator.
    BinaryReceiver(&'a str),
    /// The argument of a binary send with this operator.
    BinaryArgument(&'a str),
    /// A keyword send's receiver.
    KeywordOperand,
    /// A keyword send's argument.
    KeywordArgument,
}

impl<'a> OperandSlot<'a> {
    fn receiver_of(selector: &'a MessageSelector) -> Self {
        match selector {
            MessageSelector::Unary(_) => Self::UnaryReceiver,
            MessageSelector::Binary(op) => Self::BinaryReceiver(op),
            MessageSelector::Keyword(_) => Self::KeywordOperand,
        }
    }

    fn argument_of(selector: &'a MessageSelector) -> Self {
        match selector {
            // A unary send has no arguments; keyword is the conservative answer.
            MessageSelector::Unary(_) | MessageSelector::Keyword(_) => Self::KeywordArgument,
            MessageSelector::Binary(op) => Self::BinaryArgument(op),
        }
    }

    /// Whether this slot is a send's argument (rather than its receiver).
    const fn is_argument(self) -> bool {
        matches!(self, Self::BinaryArgument(_) | Self::KeywordArgument)
    }

    /// Whether `expr` must be parenthesised to re-parse as this slot's
    /// operand: whether it binds looser than the slot.
    ///
    /// Binary sends follow the parser's own operator table
    /// ([`binary_binding_power`]): Beamtalk binary operators have math
    /// precedence, not Smalltalk's flat left-to-right order, so `(a + b) * c`
    /// keeps its parentheses while `(a * b) + c` and `a + (b * c)` do not.
    ///
    /// A pipeline (ADR 0145) prints as `head |> stage`, and `|>` binds looser
    /// than every message, so as an argument it must be parenthesised
    /// whatever its own shape: `x at: (a |> foo)`. As a receiver it needs
    /// nothing extra: a message after it extends its last stage, which is the
    /// same tree.
    fn needs_parens(self, expr: &Expression) -> bool {
        if self.is_argument() && starts_with_pipeline(expr) {
            return true;
        }
        match OperandShape::of(expr) {
            OperandShape::Tight => false,
            OperandShape::Loose => true,
            OperandShape::Binary(inner) => match self {
                Self::UnaryReceiver => true,
                Self::KeywordOperand | Self::KeywordArgument => false,
                // `inner`'s chain swallows `outer` when `outer` binds its
                // left operand at least as tightly as `inner` binds its right.
                Self::BinaryReceiver(outer) => {
                    match (binary_binding_power(outer), binary_binding_power(inner)) {
                        (Some(outer), Some(inner)) => outer.left >= inner.right,
                        _ => true,
                    }
                }
                // The argument is parsed at `outer`'s right binding power, so
                // it holds `inner` only if `inner` binds at least that tightly.
                Self::BinaryArgument(outer) => {
                    match (binary_binding_power(outer), binary_binding_power(inner)) {
                        (Some(outer), Some(inner)) => inner.left < outer.right,
                        _ => true,
                    }
                }
            },
        }
    }
}

/// How an expression binds as a send operand (BT-4059).
#[derive(Debug, Clone, Copy)]
enum OperandShape<'e> {
    /// Self-delimiting, or a unary send: fits every operand slot.
    Tight,
    /// A binary send with this operator: fits depending on the slot.
    Binary(&'e str),
    /// A keyword or cast send, cascade, assignment, return, match or other
    /// statement-shaped node: needs parentheses in every operand slot.
    Loose,
}

impl<'e> OperandShape<'e> {
    fn of(expr: &'e Expression) -> Self {
        match expr {
            Expression::MessageSend {
                selector: MessageSelector::Unary(_),
                is_cast: false,
                ..
            }
            | Expression::Literal(..)
            | Expression::Identifier(..)
            | Expression::ClassReference { .. }
            | Expression::Super(..)
            | Expression::FieldAccess { .. }
            | Expression::Block(..)
            | Expression::Parenthesized { .. }
            | Expression::MapLiteral { .. }
            | Expression::ListLiteral { .. }
            | Expression::ArrayLiteral { .. }
            | Expression::TupleLiteral { .. }
            | Expression::StringInterpolation { .. }
            | Expression::BinaryConstruction { .. }
            | Expression::Spread { .. }
            | Expression::Error { .. } => Self::Tight,
            Expression::MessageSend {
                selector: MessageSelector::Binary(op),
                is_cast: false,
                ..
            } => Self::Binary(op),
            Expression::MessageSend { .. }
            | Expression::Cascade { .. }
            | Expression::Assignment { .. }
            | Expression::DestructureAssignment { .. }
            | Expression::Return { .. }
            | Expression::Match { .. }
            | Expression::Primitive { .. }
            | Expression::ExpectDirective { .. } => Self::Loose,
        }
    }
}

/// Unparses `expr` into `slot`, adding the parentheses a looser node needs —
/// and no others (BT-4059).
///
/// A tree straight from the parser keeps its `Parenthesized` nodes, which are
/// self-delimiting, and its unparenthesised operands already bind tightly
/// enough, so this never adds parentheses to it: the formatter's output is
/// unchanged. A tree whose redundant operand parentheses were peeled
/// ([`crate::ast::normalize`]) gets back exactly the ones its meaning needs.
fn unparse_operand(expr: &Expression, slot: OperandSlot<'_>) -> Document<'static> {
    let doc = unparse_expression(expr);
    if slot.needs_parens(expr) {
        docvec!["(", doc, ")"]
    } else {
        doc
    }
}

fn unparse_message_send(
    receiver: &Expression,
    selector: &MessageSelector,
    arguments: &[Expression],
    is_cast: bool,
) -> Document<'static> {
    // The request to break every keyword (rule 9) is for this send, not for
    // one inside its receiver: take it before the receiver is unparsed and put
    // it back after.
    let run_breaks = RUN_BREAKS_KEYWORDS.with(|f| f.replace(false));
    let recv_doc = unparse_operand(receiver, OperandSlot::receiver_of(selector));
    RUN_BREAKS_KEYWORDS.with(|f| f.set(run_breaks));
    let doc = unparse_message(recv_doc, selector, arguments, is_cast);
    RUN_BREAKS_KEYWORDS.with(|f| f.set(false));
    doc
}

thread_local! {
    /// Set by [`unparse_run_member`] for the one send it is about to unparse,
    /// so that send offers both keyword layouts (BT-6375 rule 9).
    static RUN_BREAKS_KEYWORDS: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// `expr` unparsed as a member of a run: a multi-keyword send answers a
/// `Fits` choice between its two layouts, with no probes yet.
fn unparse_run_member(expr: &Expression) -> Document<'static> {
    RUN_BREAKS_KEYWORDS.with(|f| f.set(true));
    let doc = unparse_expression(expr);
    RUN_BREAKS_KEYWORDS.with(|f| f.set(false));
    doc
}

/// The `Fits` choice of a run member's document, if the member offers one.
fn run_choice<'a>(doc: &'a mut Document<'static>) -> Option<&'a mut Document<'static>> {
    match doc {
        Document::Fits { .. } => Some(doc),
        // The send's own choice comes after its receiver, so it is the last.
        Document::Vec(parts) => parts
            .iter_mut()
            .rfind(|part| matches!(part, Document::Fits { .. })),
        _ => None,
    }
}

/// The expression of each statement, unparsed (BT-6375 rule 9): in a run of
/// consecutive sends of one multi-keyword selector, when any of them does not
/// fit on its line, all of them break one keyword per line, so the run reads
/// alike. Whether they fit is decided while printing, at the column they
/// stand in.
pub(super) fn statement_expression_docs(stmts: &[ExpressionStatement]) -> Vec<Document<'static>> {
    let selector_of = |stmt: &ExpressionStatement| match &stmt.expression {
        Expression::MessageSend {
            selector: MessageSelector::Keyword(parts),
            is_cast: false,
            ..
        } if parts.len() > 1 && Pipeline::of(&stmt.expression).is_none() => {
            Some(parts.iter().map(|p| p.keyword.as_str()).collect::<String>())
        }
        _ => None,
    };
    let mut docs: Vec<Document<'static>> = Vec::with_capacity(stmts.len());
    let mut start = 0;
    while start < stmts.len() {
        let Some(name) = selector_of(&stmts[start]) else {
            docs.push(unparse_expression(&stmts[start].expression));
            start += 1;
            continue;
        };
        let mut end = start + 1;
        while end < stmts.len() && selector_of(&stmts[end]).as_deref() == Some(name.as_str()) {
            end += 1;
        }
        let run = &stmts[start..end];
        if run.len() == 1 {
            docs.push(unparse_expression(&run[0].expression));
        } else {
            // Each member is unparsed once and offers both layouts, built from
            // the same argument documents (BT-4531).
            let mut members: Vec<Document<'static>> = run
                .iter()
                .map(|s| unparse_run_member(&s.expression))
                .collect();
            // A member already forced to one keyword per line (a comment, a
            // multi-line argument) has no choice to offer: it breaks the run.
            let forced = members.iter_mut().any(|doc| run_choice(doc).is_none());
            if forced {
                for doc in &mut members {
                    if let Some(choice) = run_choice(doc) {
                        let Document::Fits { no, .. } = std::mem::replace(choice, nil()) else {
                            continue;
                        };
                        *choice = *no;
                    }
                }
            } else {
                // Every member is measured from the same column, so the
                // widest flat form decides for all of them: one probe each,
                // not a copy of every member's.
                let widest = members
                    .iter_mut()
                    .filter_map(|doc| match run_choice(doc) {
                        Some(Document::Fits { yes, .. }) => Some(render_flat(yes)),
                        _ => None,
                    })
                    .max_by_key(|text| text.chars().count());
                let probes: Vec<Document<'static>> =
                    widest.into_iter().map(leaf::raw_text).collect();
                for doc in &mut members {
                    if let Some(Document::Fits { probes: slot, .. }) = run_choice(doc) {
                        slot.clone_from(&probes);
                    }
                }
            }
            docs.extend(members);
        }
        start = end;
    }
    docs
}

/// Builds a send's document from its already-built receiver document: the
/// receiver, then the message (`recv_doc` must already carry any
/// parentheses its slot needs).
fn unparse_message(
    recv_doc: Document<'static>,
    selector: &MessageSelector,
    arguments: &[Expression],
    is_cast: bool,
) -> Document<'static> {
    unparse_message_laid_out(
        recv_doc,
        selector,
        arguments,
        is_cast,
        BrokenKeywords::UnderReceiver,
    )
}

/// Where a keyword message that breaks puts its keywords.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BrokenKeywords {
    /// Every keyword on its own line, indented under the receiver:
    /// `recv` / `  at: 1` / `  put: 2`.
    UnderReceiver,
    /// The first keyword on the receiver's line and the rest aligned under
    /// it, for a pipeline stage whose "receiver" is its `|>`:
    /// `|> at: 1` / `   put: 2`.
    AfterPipe,
}

/// A keyword send that is not forced to break, under `next` (BT-6306): one
/// group, so it stays on one line when it fits where it stands and otherwise
/// puts each keyword on its own line.
fn keyword_send_group(
    recv_doc: Document<'static>,
    parts: &[KeywordPart],
    arguments: &[Expression],
    arg_docs: std::vec::IntoIter<Document<'static>>,
    broken_keywords: BrokenKeywords,
) -> Document<'static> {
    let mut arg_docs = arg_docs;
    let mut kw_docs: Vec<Document<'static>> = Vec::new();
    for (i, part) in parts.iter().enumerate() {
        let part_doc = unparse_keyword_part(part);
        kw_docs.push(match arg_docs.next() {
            Some(arg) => docvec![part_doc, argument_separator(&arguments[i]), arg],
            None => part_doc,
        });
    }
    match broken_keywords {
        BrokenKeywords::UnderReceiver => {
            let mut body: Vec<Document<'static>> = Vec::new();
            for kw in kw_docs {
                body.push(break_("", " "));
                body.push(kw);
            }
            send_group(recv_doc, nest(2, concat(body)))
        }
        BrokenKeywords::AfterPipe => {
            let mut kw_docs = kw_docs.into_iter();
            let first = kw_docs.next().unwrap_or_else(nil);
            let mut rest: Vec<Document<'static>> = Vec::new();
            for kw in kw_docs {
                rest.push(break_("", " "));
                rest.push(kw);
            }
            docvec![recv_doc, " ", first, group(nest(3, concat(rest)))]
        }
    }
}

/// A one-keyword send laid out by where it stands (BT-6375 rule 3), or `None`
/// to leave it to the general layout.
///
/// - A collection literal argument hugs the keyword like a block does
///   (`acc add: #{` ... `}`), and a `++` chain argument keeps `self error:
///   "head"` together and breaks before its own `++`.
/// - Any other argument: the send stays on one line when it fits; else the
///   keyword goes under the receiver when `keyword: argument` fits there;
///   else it stays beside the receiver, since breaking would not help.
fn single_keyword_send(
    recv_doc: &Document<'static>,
    parts: &[KeywordPart],
    arguments: &[Expression],
    arg_docs: &[Document<'static>],
    gaps: &[Option<GapComments>],
    broken_keywords: BrokenKeywords,
) -> Option<Document<'static>> {
    let ([part], [argument], [arg_doc]) = (parts, arguments, arg_docs) else {
        return None;
    };
    if broken_keywords != BrokenKeywords::UnderReceiver
        || recv_doc.contains_hard_line()
        || gaps.iter().any(Option::is_some)
        || gap_comments(argument.span().start(), GapSlot::AfterKeyword).is_some()
    {
        return None;
    }
    let keyword_and_argument = docvec![
        unparse_keyword_part(part),
        argument_separator(argument),
        arg_doc.clone()
    ];
    let hugs = matches!(
        argument,
        Expression::MapLiteral { .. }
            | Expression::ListLiteral { .. }
            | Expression::ArrayLiteral { .. }
            | Expression::TupleLiteral { .. }
    ) || matches!(
        argument,
        Expression::MessageSend {
            selector: MessageSelector::Binary(op),
            ..
        } if op.as_str() == "++"
    );
    if hugs {
        return Some(docvec![recv_doc.clone(), " ", keyword_and_argument]);
    }
    if arg_doc.contains_hard_line() {
        return None;
    }
    // Each alternative below holds the same shared argument, so offering five
    // layouts does not copy it five times (BT-4531).
    let keyword_and_argument = shared(keyword_and_argument);
    let beside = shared(docvec![" ", keyword_and_argument.clone()]);
    let under = nest(2, docvec![line(), keyword_and_argument.clone()]);
    let flat = leaf::raw_text(render_flat(&keyword_and_argument));
    // In order: the send on one line; the keyword under the receiver when its
    // line fits flat there; the keyword beside the receiver when the first
    // line of that fits (the argument may break inside itself); the keyword
    // under the receiver when the first line of that fits; else beside the
    // receiver, since moving the keyword would not help.
    Some(docvec![
        recv_doc.clone(),
        fits(
            docvec![" ", flat.clone()],
            beside.clone(),
            fits_after_break(
                2,
                flat,
                under.clone(),
                fits_first_line(
                    beside.clone(),
                    beside.clone(),
                    fits_first_line_after_break(1, beside.clone(), under, beside)
                )
            )
        )
    ])
}

/// A receiver followed by its keywords, as one group.
///
/// The receiver sits inside the group so that, when the send does not fit,
/// the printer measures the receiver alone, up to the first keyword break
/// (BT-6307): `(a and: [b]) ifTrue: [c]` breaks before `ifTrue:` and leaves
/// the receiver's own block alone, instead of breaking that block because
/// the rest of the line follows it. A receiver with a newline of its own
/// keeps the group after it, so the keywords are measured from its last line.
fn send_group(recv_doc: Document<'static>, keywords: Document<'static>) -> Document<'static> {
    // BT-6375 rule 6: the keywords are their own group, measured from where the
    // receiver ends, so a receiver that spans lines keeps them on its closing
    // line (`]) ifTrue: [...]`) when they fit. The receiver's own groups
    // stop their measure at the first keyword break.
    docvec![recv_doc, group(keywords)]
}

/// `recv kw: [block]` with the block hugging the keyword (BT-6307): a send
/// of one keyword whose only argument is a block puts the keyword and the
/// block's opening on the receiver's line and the body below them, `]`
/// under the receiver. It breaks before the keyword only when the receiver
/// part itself, up to the `[`, does not fit; the body and `]` then sit one
/// level in under the keyword.
///
/// Gives `recv_doc` back (`Err`) when the send does not hug: more than one
/// keyword or argument, an argument that is not a block, a comment around
/// the keyword or block, a receiver with a newline of its own, or a block
/// that is empty or holds one token (an ordinary argument).
///
/// The block is unparsed once: unparsing it again would double the work at
/// every level of nested blocks (BT-4531).
fn hug_lone_block(
    recv_doc: Document<'static>,
    parts: &[KeywordPart],
    arguments: &[Expression],
) -> Result<Document<'static>, Document<'static>> {
    let ([part], [Expression::Block(block)]) = (parts, arguments) else {
        return Err(recv_doc);
    };
    if recv_doc.contains_hard_line()
        || gap_comments(part.span.start(), GapSlot::BeforeKeyword).is_some()
        || gap_comments(block.span.start(), GapSlot::AfterKeyword).is_some()
    {
        return Err(recv_doc);
    }
    // `recv`, then the keyword and the block's opening, on one line or the
    // keyword on the next line. This group is measured up to the first line
    // break of the block, so it asks only whether the receiver part fits.
    let receiver_part =
        |recv: Document<'static>, open: Document<'static>, rest: Document<'static>| {
            group(docvec![
                recv,
                nest(
                    2,
                    docvec![break_("", " "), unparse_keyword_part(part), " ", open]
                ),
                // When the keyword moved down a line, the block under it does too.
                nest_if_broken(2, rest),
            ])
        };
    match block_shape(block) {
        BlockShape::Inline(_) => Err(recv_doc),
        BlockShape::Forced { open, inner } => Ok(receiver_part(
            recv_doc,
            open,
            docvec![nest(2, inner), line(), "]"],
        )),
        BlockShape::Width { open, body } => {
            // Everything on one line when it fits (rendered to a string, so
            // the body is not written twice), else the block breaks as in
            // `Forced`.
            let flat = render_flat(&docvec![
                recv_doc.clone(),
                " ",
                unparse_keyword_part(part),
                " ",
                open.clone(),
                body.clone(),
                "]"
            ]);
            // BT-6375 rule 7: a block of one statement hugs the keyword only
            // when the two-line form, the keyword and block under the
            // receiver, does not fit where it would stand. The block stays
            // flat in that form.
            let under = leaf::raw_text(render_flat(&docvec![
                unparse_keyword_part(part),
                " ",
                open.clone(),
                body.clone(),
                "]"
            ]));
            let two_line = docvec![recv_doc.clone(), nest(2, docvec![line(), under.clone()])];
            let hugged = receiver_part(
                recv_doc,
                open,
                docvec![nest(2, docvec![line(), body]), line(), "]"],
            );
            let broken = fits_after_break(2, under, two_line, hugged);
            Ok(group(if_broken(broken, leaf::raw_text(flat))))
        }
    }
}

/// [`unparse_message`] with the layout of a keyword message that breaks.
fn unparse_message_laid_out(
    recv_doc: Document<'static>,
    selector: &MessageSelector,
    arguments: &[Expression],
    is_cast: bool,
    broken_keywords: BrokenKeywords,
) -> Document<'static> {
    let cast_suffix = if is_cast { Document::Str("!") } else { nil() };
    let arg_doc = |arg: &Expression| unparse_operand(arg, OperandSlot::argument_of(selector));

    let msg = match selector {
        MessageSelector::Unary(name) => {
            docvec![recv_doc, " ", leaf::ident(name)]
        }
        MessageSelector::Binary(op) => {
            let arg = arg_doc(&arguments[0]);
            // Comments around the operator (BT-5183) put it on its own line.
            match gap_comments(arguments[0].span().start(), GapSlot::AroundBinaryOperator) {
                Some(gap) => docvec![
                    recv_doc,
                    nest(2, docvec![gap_break(&gap), leaf::ident(op), " ", arg])
                ],
                None => docvec![recv_doc, " ", leaf::ident(op), " ", arg],
            }
        }
        MessageSelector::Keyword(parts) => {
            let run_member = RUN_BREAKS_KEYWORDS.with(|f| f.replace(false));
            let recv_doc = if broken_keywords == BrokenKeywords::UnderReceiver {
                match hug_lone_block(recv_doc, parts, arguments) {
                    Ok(hugged) => return docvec![hugged, cast_suffix],
                    Err(recv_doc) => recv_doc,
                }
            } else {
                recv_doc
            };
            // A send goes on one line when it fits where it stands, otherwise
            // one keyword per line, whatever the keyword count (BT-6306). It
            // breaks every keyword regardless when a comment sits around a
            // keyword or argument, or an argument holds a newline of its own
            // (a block with several statements, a trailing line comment or a
            // multi-line body, all of which `unparse_block` emits with a hard
            // `line()`).
            //
            // Each argument is unparsed exactly once and its document reused for
            // both the multi-line check and the output. Unparsing it again for
            // the check would double the work at every level of nested block
            // arguments, making unparse exponential in nesting depth (BT-4531).
            let arg_docs: Vec<Document<'static>> = arguments.iter().map(arg_doc).collect();
            // Comments written before a keyword (BT-5183) put it on its own line.
            let gaps: Vec<Option<GapComments>> = parts
                .iter()
                .map(|part| gap_comments(part.span.start(), GapSlot::BeforeKeyword))
                .collect();
            // Comments around a keyword or argument, or an argument that holds a
            // newline of its own, always put every keyword on its own line.
            let forced_break = gaps.iter().any(Option::is_some)
                || arguments
                    .iter()
                    .any(|a| gap_comments(a.span().start(), GapSlot::AfterKeyword).is_some())
                || arg_docs.iter().any(Document::contains_hard_line);
            // BT-6375 rule 3: a send of one keyword stays together unless
            // breaking before the keyword makes it fit.
            if let Some(single) = single_keyword_send(
                &recv_doc,
                parts,
                arguments,
                &arg_docs,
                &gaps,
                broken_keywords,
            ) {
                return docvec![single, cast_suffix];
            }
            if forced_break {
                forced_keyword_layout(recv_doc, parts, arguments, &gaps, broken_keywords, arg_docs)
            } else if run_member && parts.len() > 1 {
                // BT-6375 rule 9: a member of a run of sends of one selector
                // offers both layouts, built from the same argument documents
                // (so nothing is unparsed twice); the run fills in what must
                // fit for the first (`statement_expression_docs`).
                let together = keyword_send_group(
                    recv_doc.clone(),
                    parts,
                    arguments,
                    arg_docs.clone().into_iter(),
                    broken_keywords,
                );
                Document::Fits {
                    probes: Vec::new(),
                    restart: None,
                    cap: None,
                    first_line: false,
                    yes: Box::new(together),
                    no: Box::new(forced_keyword_layout(
                        recv_doc,
                        parts,
                        arguments,
                        &gaps,
                        broken_keywords,
                        arg_docs,
                    )),
                }
            } else {
                keyword_send_group(
                    recv_doc,
                    parts,
                    arguments,
                    arg_docs.into_iter(),
                    broken_keywords,
                )
            }
        }
    };

    docvec![msg, cast_suffix]
}

/// A keyword send with every keyword on its own line.
fn forced_keyword_layout(
    recv_doc: Document<'static>,
    parts: &[KeywordPart],
    arguments: &[Expression],
    gaps: &[Option<GapComments>],
    broken_keywords: BrokenKeywords,
    arg_docs: Vec<Document<'static>>,
) -> Document<'static> {
    let mut arg_docs = arg_docs.into_iter();
    let mut kw_docs: Vec<Document<'static>> = Vec::new();
    for (i, (part, gap)) in parts.iter().zip(gaps).enumerate() {
        kw_docs.push(gap.as_ref().map_or_else(line, gap_break));
        let part_doc = unparse_keyword_part(part);
        if let Some(arg) = arg_docs.next() {
            kw_docs.push(docvec![part_doc, argument_separator(&arguments[i]), arg]);
        } else {
            kw_docs.push(part_doc);
        }
    }
    match broken_keywords {
        BrokenKeywords::UnderReceiver => docvec![recv_doc, nest(2, concat(kw_docs))],
        // Drop the first keyword's line break and align the rest under it,
        // past the `|> `.
        BrokenKeywords::AfterPipe => {
            let mut kw_docs = kw_docs.into_iter().skip(1);
            let first = kw_docs.next().unwrap_or_else(nil);
            docvec![
                recv_doc,
                " ",
                first,
                nest(3, concat(kw_docs.collect::<Vec<_>>()))
            ]
        }
    }
}

// --- Pipeline re-sugaring (ADR 0145) ---
//
// The parser builds `recv m1 |> m2` as the plain send `(recv m1) m2` and
// records the send each `|>` introduced on the owning definition
// ([`PipelineSends`]). Printing `|>` back needs that record wherever a send is
// unparsed, which is many functions deep. Rather than thread it through every
// one, the definition that owns it installs it for the duration of its own
// unparse ([`PipelineScope`]): `unparse_module_doc` for code outside methods,
// `unparse_method_definition_inner` for a method body. The scope is restored
// on exit, so a method's record never leaks into the module-level code
// around it.

thread_local! {
    /// The `|>` record of the definition being unparsed on this thread.
    static PIPELINE_SENDS: std::cell::RefCell<PipelineSends> =
        std::cell::RefCell::new(PipelineSends::default());
}

/// Installs a definition's `|>` record for unparsing its code, restoring the
/// enclosing definition's record when dropped.
pub(super) struct PipelineScope {
    previous: PipelineSends,
}

impl PipelineScope {
    pub(super) fn enter(sends: &PipelineSends) -> Self {
        let previous = PIPELINE_SENDS.with(|current| current.replace(sends.clone()));
        Self { previous }
    }
}

impl Drop for PipelineScope {
    fn drop(&mut self) {
        let previous = std::mem::take(&mut self.previous);
        PIPELINE_SENDS.with(|current| *current.borrow_mut() = previous);
    }
}

/// Whether `expr` prints as a pipeline (see [`Pipeline::of`]).
fn starts_with_pipeline(expr: &Expression) -> bool {
    Pipeline::of(expr).is_some()
}

/// Whether `expr`, in the definition whose `|>` record is `sends`, prints as
/// a pipeline: `head |> stage …`, which parentheses around it delimit.
///
/// The same recogniser the unparser prints pipelines with
/// ([`Pipeline::recognise`]), for callers that hold the record rather than
/// unparsing: the `unnecessary_parens` lint, which must not report
/// parentheses a pipeline needs.
#[must_use]
pub fn prints_as_pipeline(expr: &Expression, sends: &PipelineSends) -> bool {
    Pipeline::recognise(expr, sends).is_some()
}

/// One message on a pipeline's receiver spine: a send, or a `match:` (whose
/// tree node is [`Expression::Match`], not a send).
#[derive(Clone, Copy)]
enum SpineMessage<'e> {
    Send {
        selector: &'e MessageSelector,
        arguments: &'e [Expression],
        is_cast: bool,
    },
    Match {
        arms: &'e [MatchArm],
        exhaustive: bool,
    },
}

impl<'e> SpineMessage<'e> {
    /// Splits `expr` into its receiver, its span and its message, if it is a
    /// send or a `match:`.
    fn of(expr: &'e Expression) -> Option<(&'e Expression, Span, Self)> {
        match expr {
            Expression::MessageSend {
                receiver,
                selector,
                arguments,
                is_cast,
                span,
            } => Some((
                receiver,
                *span,
                Self::Send {
                    selector,
                    arguments,
                    is_cast: *is_cast,
                },
            )),
            Expression::Match {
                value,
                arms,
                exhaustive,
                span,
            } => Some((
                value,
                *span,
                Self::Match {
                    arms,
                    exhaustive: *exhaustive,
                },
            )),
            _ => None,
        }
    }

    /// Whether `receiver`, printed bare before this message, would re-parse
    /// as something else: the parentheses it needs in this message's
    /// receiver slot.
    fn receiver_needs_parens(self, receiver: &Expression) -> bool {
        let slot = match self {
            Self::Send { selector, .. } => OperandSlot::receiver_of(selector),
            Self::Match { .. } => OperandSlot::KeywordOperand,
        };
        slot.needs_parens(receiver)
    }

    /// Appends this message to `receiver_doc`, breaking a keyword message
    /// per `layout`.
    fn unparse_onto(
        self,
        receiver_doc: Document<'static>,
        layout: BrokenKeywords,
    ) -> Document<'static> {
        match self {
            Self::Send {
                selector,
                arguments,
                is_cast,
            } => unparse_message_laid_out(receiver_doc, selector, arguments, is_cast, layout),
            Self::Match { arms, exhaustive } => {
                unparse_match(receiver_doc, None, None, arms, exhaustive)
            }
        }
    }
}

/// One pipeline stage: the comments written before its `|>`, then its
/// messages in send order (the first is the recorded send).
struct PipelineStage<'e> {
    comments: CommentAttachment,
    messages: Vec<SpineMessage<'e>>,
}

/// A send chain that prints as a pipeline (ADR 0145): a head expression and
/// the stages piped through it, `head |> stage |> stage`.
///
/// Recognised from the tree and a `|>` record by [`Self::recognise`], the one
/// place that decides where a pipeline starts and ends, so printing
/// ([`Self::unparse`]), the "does this need parentheses" checks and the
/// `unnecessary_parens` lint ([`prints_as_pipeline`]) agree.
struct Pipeline<'e> {
    head: &'e Expression,
    stages: Vec<PipelineStage<'e>>,
}

impl<'e> Pipeline<'e> {
    /// The pipeline `expr` prints as under the installed `|>` record (see
    /// [`PipelineScope`]), or `None` if it prints as plain sends.
    fn of(expr: &'e Expression) -> Option<Self> {
        PIPELINE_SENDS.with(|current| Self::recognise(expr, &current.borrow()))
    }

    /// The pipeline `expr` prints as in the definition whose `|>` record is
    /// `sends`, or `None` if it prints as plain sends.
    ///
    /// Walks `expr`'s receiver spine (the send, its receiver, that one's
    /// receiver, …) for as long as each receiver prints bare before its
    /// message, and ends the pipeline at the deepest send written with
    /// `|>`: that send's receiver is the head, and every recorded send
    /// above it starts a stage. The walk stops at a receiver that needs
    /// parentheses, so `(a |> foo: 1) bar` is a send to a parenthesised
    /// pipeline, not a pipeline: its `bar` does not extend the last stage.
    fn recognise(expr: &'e Expression, sends: &PipelineSends) -> Option<Self> {
        // Every send asks, so code without `|>` (nearly all of it) must not
        // pay for a spine walk.
        if sends.is_empty() {
            return None;
        }
        // The spine's messages, outermost first, each with its receiver and
        // whether it was written with `|>`.
        let mut spine: Vec<(&'e Expression, Span, SpineMessage<'e>, bool)> = Vec::new();
        let mut current = expr;
        while let Some((receiver, span, message)) = SpineMessage::of(current) {
            let piped = sends.contains(span);
            if !piped && message.receiver_needs_parens(receiver) {
                break;
            }
            spine.push((receiver, span, message, piped));
            if piped && needs_parens_as_pipeline_head(receiver) {
                break;
            }
            current = receiver;
        }
        let deepest = spine.iter().rposition(|&(.., piped)| piped)?;
        spine.truncate(deepest + 1);
        let head = spine[deepest].0;

        let mut stages: Vec<PipelineStage<'e>> = Vec::new();
        for &(_, span, message, piped) in spine.iter().rev() {
            match stages.last_mut() {
                Some(stage) if !piped => stage.messages.push(message),
                _ => stages.push(PipelineStage {
                    comments: sends.comments(span).cloned().unwrap_or_default(),
                    messages: vec![message],
                }),
            }
        }
        Some(Self { head, stages })
    }

    /// Prints the pipeline: on one line when it fits, otherwise one stage
    /// per line, each starting with `|>` and indented under the head.
    ///
    /// ```text
    /// orders select: [:o | o isPaid] |> collect: [:o | o amount] |> sum
    ///
    /// total := orders select: [:o | o isPaid]  // paid only
    ///   // sum the amounts
    ///   |> collect: [:o | o amount]
    ///   |> inject: 0 into: [:sum :each | sum + each]
    /// ```
    ///
    /// A comment between stages, or a head or stage that spans lines,
    /// always breaks it. A comment is printed before the `|>` it was written
    /// before: an end-of-line comment after the previous stage, then
    /// comments on their own lines.
    fn unparse(self) -> Document<'static> {
        let head_doc = unparse_expression(self.head);
        let head_doc = if needs_parens_as_pipeline_head(self.head) {
            docvec!["(", head_doc, ")"]
        } else {
            head_doc
        };
        let stage_docs: Vec<Document<'static>> = self
            .stages
            .iter()
            .map(|stage| {
                // Only the stage's first message follows the `|>` directly;
                // a later keyword message has a real receiver before it.
                let mut layout = BrokenKeywords::AfterPipe;
                stage
                    .messages
                    .iter()
                    .fold(Document::Str("|>"), |doc, message| {
                        let doc = message.unparse_onto(doc, layout);
                        layout = BrokenKeywords::UnderReceiver;
                        doc
                    })
            })
            .collect();
        let spans_lines = |doc: &Document<'static>| render(doc).contains('\n');
        let always_break = self.stages.iter().any(|stage| {
            !stage.comments.leading.is_empty()
                || stage.comments.trailing.is_some()
                || stage.comments.leading_blank_line
        }) || spans_lines(&head_doc)
            || stage_docs.iter().any(spans_lines);

        let mut rest: Vec<Document<'static>> = Vec::new();
        for (stage, stage_doc) in self.stages.iter().zip(stage_docs) {
            if let Some(trail) = &stage.comments.trailing {
                rest.push(docvec!["  ", unparse_comment(trail)]);
            }
            // A blank line before the stage (or before its leading comments)
            // stays (BT-6302).
            if stage.comments.leading_blank_line {
                rest.push(line());
            }
            rest.push(if always_break {
                line()
            } else {
                break_("", " ")
            });
            rest.extend(unparse_comment_attachment_leading(&stage.comments));
            rest.push(stage_doc);
        }
        group(docvec![head_doc, nest(2, concat(rest))])
    }
}

/// Whether a pipeline's head must be parenthesised before its first `|>`.
///
/// `|>` binds looser than every message, so a keyword send
/// (`a withX: 1 |> withY: 2`) or a `match:` prints bare. Only a
/// statement-shaped node, which the parser never builds as a head, or a cast
/// send needs them.
fn needs_parens_as_pipeline_head(head: &Expression) -> bool {
    matches!(
        head,
        Expression::Cascade { .. }
            | Expression::Assignment { .. }
            | Expression::DestructureAssignment { .. }
            | Expression::Return { .. }
            | Expression::Primitive { .. }
            | Expression::ExpectDirective { .. }
            | Expression::MessageSend { is_cast: true, .. }
    )
}

// --- String concatenation chain (++) ---

/// Flattens a `++` chain from the nested AST into a list of segments,
/// then formats as all-inline or all-broken (one segment per line).
///
/// ```text
/// // Inline (fits):
/// "hello " ++ name ++ "!"
///
/// // Broken (doesn't fit):
/// "Arity mismatch: expected "
///   ++ params size printString
///   ++ ", got "
///   ++ vals size printString
/// ```
fn unparse_concat_chain(expr: &Expression) -> Option<Document<'static>> {
    let mut segments = Vec::new();
    collect_concat_segments(expr, &mut segments);
    if segments.len() < 2 {
        return None;
    }

    // Build the inline version to measure width. The first segment is the
    // chain's leftmost receiver, every other one a `++` argument.
    let seg_docs: Vec<Document<'static>> = segments
        .iter()
        .enumerate()
        .map(|(i, s)| {
            let slot = if i == 0 {
                OperandSlot::BinaryReceiver("++")
            } else {
                OperandSlot::BinaryArgument("++")
            };
            unparse_operand(s, slot)
        })
        .collect();
    // Comments around a `++` (BT-5183) force one segment per line.
    let gaps: Vec<Option<GapComments>> = segments[1..]
        .iter()
        .map(|seg| gap_comments(seg.span().start(), GapSlot::AroundBinaryOperator))
        .collect();
    if gaps.iter().all(Option::is_none) {
        // BT-6305: one group, so the printer asks "does it fit?" at the
        // chain's real column and indentation, not at column 0.
        // BT-6375: the chain fills like prose. Each `++ operand` is its own
        // group with the break in front of it, so a line breaks before a
        // `++` only when that operand would overflow it.
        let mut rest: Vec<Document<'static>> = Vec::new();
        for seg_doc in &seg_docs[1..] {
            rest.push(fill(docvec![break_("", " "), "++ ", seg_doc.clone()]));
        }
        return Some(docvec![seg_docs[0].clone(), nest(2, concat(rest))]);
    }
    // One segment per line, continuation lines start with "++ "
    let first = seg_docs[0].clone();
    let mut continuation: Vec<Document<'static>> = Vec::new();
    for (seg_doc, gap) in seg_docs[1..].iter().zip(&gaps) {
        continuation.push(gap.as_ref().map_or_else(line, gap_break));
        continuation.push(docvec!["++ ", seg_doc.clone()]);
    }
    Some(docvec![first, nest(2, concat(continuation))])
}

/// Walks left-nested `++` binary sends and collects the leaf expressions.
fn collect_concat_segments<'a>(expr: &'a Expression, out: &mut Vec<&'a Expression>) {
    if let Expression::MessageSend {
        receiver,
        selector: MessageSelector::Binary(op),
        arguments,
        is_cast: false,
        ..
    } = expr
        && op.as_str() == "++"
        && arguments.len() == 1
    {
        collect_concat_segments(receiver, out);
        out.push(&arguments[0]);
        return;
    }
    out.push(expr);
}

// --- Block unparsing ---

fn unparse_block(block: &Block) -> Document<'static> {
    block_shape(block).into_doc()
}

/// How a block lays out, before it is put together. A keyword send that
/// hugs its lone block argument (BT-6307) needs the pieces: the opening
/// (`[:x |`) next to the receiver, the body and the `]` after it.
enum BlockShape {
    /// Never breaks: `[]`, or under `next` a body of one token (`[0]`).
    Inline(Document<'static>),
    /// Always broken: `open`, `inner` indented (it starts with its own
    /// line break), then `]` on its own line.
    Forced {
        open: Document<'static>,
        inner: Document<'static>,
    },
    /// One line when it fits where it stands, else broken like `Forced`.
    Width {
        open: Document<'static>,
        body: Document<'static>,
    },
}

impl BlockShape {
    fn into_doc(self) -> Document<'static> {
        match self {
            BlockShape::Inline(doc) => doc,
            BlockShape::Forced { open, inner } => {
                docvec![open, nest(2, inner), line(), "]"]
            }
            BlockShape::Width { open, body } => group(docvec![
                open,
                nest(2, docvec![break_("", ""), body]),
                break_("", ""),
                "]",
            ]),
        }
    }
}

/// Whether `expr` is a single token: a literal or a name. A block holding
/// only this never breaks under `next` (BT-6307); the send around it
/// breaks first.
fn is_one_token(expr: &Expression) -> bool {
    matches!(expr, Expression::Literal(..) | Expression::Identifier(..))
}

/// The parameter prefix of a block: `:x :y | ` (nothing without parameters).
/// With `opener_comment`, the `|` is not followed by a space: the comment
/// after it brings its own two-space gap (BT-6310).
fn block_params_doc(
    block: &Block,
    param_gaps: &[Option<GapComments>],
    bar_gap: Option<&GapComments>,
    opener_comment: bool,
) -> Document<'static> {
    if block.parameters.is_empty() {
        return nil();
    }
    let mut p: Vec<Document<'static>> = Vec::new();
    for (i, (param, gap)) in block.parameters.iter().zip(param_gaps).enumerate() {
        match gap {
            Some(gap) => p.push(nest(2, gap_break(gap))),
            None if i > 0 => p.push(Document::Str(" ")),
            None => {}
        }
        p.push(unparse_block_parameter(param));
    }
    match bar_gap {
        Some(gap) => {
            p.push(nest(2, gap_break(gap)));
            p.push(Document::Str("| "));
        }
        None if opener_comment => p.push(Document::Str(" |")),
        None => p.push(Document::Str(" | ")),
    }
    concat(p)
}

fn block_shape(block: &Block) -> BlockShape {
    // Comments between the parameters and the `|`, and before the `]`
    // (BT-5183). Either forces the block onto several lines.
    let bar_gap = gap_comments(block.span.start(), GapSlot::BeforeBlockBar);
    let close_gap = gap_comments(block.span.end(), GapSlot::BeforeBlockClose);
    let param_gaps: Vec<Option<GapComments>> = block
        .parameters
        .iter()
        .map(|param| gap_comments(param.span.start(), GapSlot::BeforeBlockParam))
        .collect();

    // BT-6310: a comment on the line of the `[` (or the `|`) stays there. The
    // AST also holds it as the first statement's leading comment, so that
    // statement is printed without those comments.
    let opener = gap_comments(block.span.start(), GapSlot::AfterBlockOpen);
    let trimmed_body: Vec<ExpressionStatement>;
    let body: &[ExpressionStatement] = match &opener {
        Some(gap) if !block.body.is_empty() => {
            let mut stmts = block.body.clone();
            // The parser puts a copy of the opener's comments first in the
            // statement's leading comments; clamp rather than assume it.
            let leading = &mut stmts[0].comments.leading;
            let kept = leading.split_off(gap.same_line.len().min(leading.len()));
            stmts[0].comments.leading = kept;
            trimmed_body = stmts;
            &trimmed_body
        }
        _ => &block.body,
    };

    let params_doc = block_params_doc(block, &param_gaps, bar_gap.as_ref(), opener.is_some());
    let mut open = docvec!["[", params_doc.clone()];
    if let Some(gap) = &opener {
        for comment in &gap.same_line {
            open = docvec![open, "  ", unparse_comment(comment)];
        }
    }

    if bar_gap.is_some()
        || close_gap.is_some()
        || param_gaps.iter().any(Option::is_some)
        || opener.is_some()
    {
        return BlockShape::Forced {
            open,
            inner: unparse_block_broken_inner(
                !block.parameters.is_empty(),
                body,
                close_gap.as_ref(),
            ),
        };
    }

    match body {
        // Empty block: `[]`
        [] => BlockShape::Inline(docvec!["[", params_doc, "]"]),

        // Multi-statement block: always break, statements separated by newlines.
        // Newlines act as statement separators — no `.` needed.
        // Closed bracket goes on its own line.
        stmts if stmts.len() > 1 => BlockShape::Forced {
            open,
            inner: unparse_block_broken_inner(false, stmts, None),
        },

        // Single-statement block with a trailing LINE comment must break:
        // rendering `[stmt // comment]` inline would put `]` inside the comment.
        [single]
            if matches!(
                single.comments.trailing.as_ref().map(|c| c.kind),
                Some(CommentKind::Line | CommentKind::Doc)
            ) =>
        {
            let body = unparse_expression_statement(single);
            BlockShape::Forced {
                open,
                inner: docvec![line(), body],
            }
        }

        // Single-statement block: width-aware via group().
        // Fits on one line → `[expr]`; too long → broken across lines.
        // Exception: if the formatted body spans multiple lines (e.g. a keyword
        // send with multiline block args), always use the break form so the
        // `[:param |` header stays on one line, the body is indented, and `]`
        // lands on its own line (preventing `]]` stacking with outer closers).
        [single] => {
            let body = unparse_expression_statement(single);
            // BT-6307: only a newline the body holds itself counts. A body that
            // wraps decides that at its real column.
            if body.contains_hard_line() {
                // Body renders multiline — always break so `]` gets its own line.
                BlockShape::Forced {
                    open,
                    inner: docvec![line(), body],
                }
            } else if single.comments.leading.is_empty()
                && single.comments.trailing.is_none()
                && is_one_token(&single.expression)
            {
                // BT-6307: never break a block around one token; the send
                // that holds it breaks first.
                BlockShape::Inline(docvec!["[", params_doc, body, "]"])
            } else {
                BlockShape::Width { open, body }
            }
        }

        // Unreachable: the slice patterns above are exhaustive.
        _ => unreachable!(),
    }
}

/// The body of a block that holds comments in its frame (BT-5183): each
/// statement on its own line, then the comments before the `]`.
fn unparse_block_broken_inner(
    has_params: bool,
    body: &[ExpressionStatement],
    close_gap: Option<&GapComments>,
) -> Document<'static> {
    let mut body_docs: Vec<Document<'static>> = Vec::new();
    let expressions = statement_expression_docs(body);
    for (i, (stmt, expression)) in body.iter().zip(expressions).enumerate() {
        if i > 0 && stmt.preceding_blank_line {
            body_docs.push(line());
        }
        body_docs.push(line());
        body_docs.push(unparse_expression_statement_with(stmt, expression));
    }
    if let Some(gap) = close_gap {
        for (i, comment) in gap.same_line.iter().enumerate() {
            // `params_doc` already ends in a space (`[:a | `).
            body_docs.push(Document::Str(if i == 0 && has_params && body.is_empty() {
                " "
            } else {
                "  "
            }));
            body_docs.push(unparse_comment(comment));
        }
        for comment in &gap.own_line {
            if comment.preceding_blank_line {
                body_docs.push(line());
            }
            body_docs.push(line());
            body_docs.push(unparse_comment(comment));
        }
    }
    concat(body_docs)
}

fn unparse_block_parameter(param: &BlockParameter) -> Document<'static> {
    docvec![
        ":",
        leaf::ident(&param.name),
        unparse_block_param_annotation_opt(param.type_annotation.as_ref()),
    ]
}

/// Renders a block parameter's optional `:: Type` annotation (`:x` alone
/// when absent, `:x :: Integer` when present).
///
/// A top-level `|`/`&`/`\` annotation keeps grouping parens (`:x ::
/// (Integer | String)`): the parser reads this position with
/// `parse_single_type_annotation`, so a bare union would swallow the
/// block's `|` separator (see
/// [`TypeAnnotation::needs_parens_in_block_param`]).
fn unparse_block_param_annotation_opt(ty: Option<&TypeAnnotation>) -> Document<'static> {
    match ty {
        None => nil(),
        Some(t) if t.needs_parens_in_block_param() => {
            docvec![" :: (", unparse_type_annotation(t), ")"]
        }
        Some(t) => docvec![" :: ", unparse_type_annotation(t)],
    }
}

// --- Cascade unparsing ---

fn unparse_cascade_message(msg: &CascadeMessage) -> Document<'static> {
    let arg_doc = |arg: &Expression| unparse_operand(arg, OperandSlot::argument_of(&msg.selector));
    match &msg.selector {
        MessageSelector::Unary(name) => leaf::ident(name),
        MessageSelector::Binary(op) => {
            let arg = arg_doc(&msg.arguments[0]);
            // Comments around the operator (BT-5183) put its argument on the
            // next line.
            match gap_comments(
                msg.arguments[0].span().start(),
                GapSlot::AroundBinaryOperator,
            ) {
                Some(gap) => docvec![leaf::ident(op), nest(2, docvec![gap_break(&gap), arg])],
                None => docvec![leaf::ident(op), " ", arg],
            }
        }
        MessageSelector::Keyword(parts) => {
            let mut kw_docs: Vec<Document<'static>> = Vec::new();
            for (i, part) in parts.iter().enumerate() {
                if i > 0 {
                    // A keyword written after a comment goes on its own line
                    // (BT-5183).
                    match gap_comments(part.span.start(), GapSlot::BeforeKeyword) {
                        Some(gap) => kw_docs.push(nest(2, gap_break(&gap))),
                        None => kw_docs.push(Document::Str(" ")),
                    }
                }
                kw_docs.push(unparse_keyword_part(part));
                if i < msg.arguments.len() {
                    kw_docs.push(argument_separator(&msg.arguments[i]));
                    kw_docs.push(arg_doc(&msg.arguments[i]));
                }
            }
            concat(kw_docs)
        }
    }
}

fn unparse_cascade(receiver: &Expression, messages: &[CascadeMessage]) -> Document<'static> {
    // The cascade's target is the folded first send's receiver. A pipeline
    // there must keep its parentheses: `(a |> foo) bar; baz` written without
    // them is `a |> foo bar; baz`, which mixes `|>` and `;` and does not
    // re-parse (ADR 0145). After the operand-paren peel nothing else puts
    // them back, because as a plain unary receiver a pipeline needs none.
    let receiver_doc = match receiver {
        Expression::MessageSend {
            receiver: target,
            selector,
            arguments,
            is_cast,
            ..
        } if starts_with_pipeline(target) => unparse_message(
            docvec!["(", unparse_expression(target), ")"],
            selector,
            arguments,
            *is_cast,
        ),
        _ => unparse_expression(receiver),
    };
    let msg_docs: Vec<Document<'static>> = messages.iter().map(unparse_cascade_message).collect();
    // Comments around a `;` (BT-5183) put the message after it on its own line.
    let gaps: Vec<Option<GapComments>> = messages
        .iter()
        .map(|m| gap_comments(m.span.start(), GapSlot::BeforeCascadeMessage))
        .collect();

    if gaps.iter().any(Option::is_some) {
        let mut continuation: Vec<Document<'static>> = Vec::new();
        for (i, (msg_doc, gap)) in msg_docs.into_iter().zip(&gaps).enumerate() {
            if i > 0 {
                continuation.push(Document::Str(";"));
            }
            continuation.push(gap.as_ref().map_or_else(line, gap_break));
            continuation.push(msg_doc);
        }
        docvec![receiver_doc, ";", nest(2, concat(continuation))]
    } else if messages.len() == 1 {
        // Single cascade message: always inline
        docvec![receiver_doc, "; ", msg_docs.into_iter().next().unwrap()]
    } else {
        // Multiple cascade messages: one group, decided at the cascade's real
        // column (BT-6305). The messages' breaks sit in the same group as the
        // receiver, so the receiver's own group (a keyword send, BT-6306) is
        // measured up to the first `;` and not through the whole cascade.
        let mut rest: Vec<Document<'static>> = Vec::new();
        for msg_doc in msg_docs {
            rest.push(break_(";", "; "));
            rest.push(msg_doc);
        }
        if receiver_doc.contains_hard_line() {
            // The group starts after the receiver's last line.
            docvec![receiver_doc, group(nest(2, concat(rest)))]
        } else {
            group(docvec![receiver_doc, nest(2, concat(rest))])
        }
    }
}

// --- Match unparsing ---

/// `value_doc match: [arms]`. Comments written between the receiver and
/// `match:` (`gap`, BT-5183) put the keyword and its arms on the next line,
/// indented. A comment on the `[` line (`open`, BT-6302) stays after the `[`
/// and puts the arms on their own lines.
fn unparse_match(
    value_doc: Document<'static>,
    gap: Option<&GapComments>,
    open: Option<&GapComments>,
    arms: &[MatchArm],
    exhaustive: bool,
) -> Document<'static> {
    // ADR 0106: `matchExhaustive:` round-trips through unparse just
    // like `match:` — only the keyword selector differs.
    let keyword = if exhaustive {
        "matchExhaustive: ["
    } else {
        "match: ["
    };
    let arm_docs: Vec<Document<'static>> = arms.iter().map(unparse_match_arm).collect();
    // Comments after an arm (BT-5183) force one arm per line.
    let arm_gaps: Vec<Option<GapComments>> = arms
        .iter()
        .map(|arm| gap_comments(arm.body.span().end(), GapSlot::AfterMatchArm))
        .collect();
    // BT-6309: a single arm is laid out like several when it does not fit on
    // the line or holds a newline of its own; a group decides the first,
    // `contains_hard_line` the second.
    let single_arm_inline = arm_docs.len() <= 1
        && gap.is_none()
        && open.is_none()
        && arm_gaps.iter().all(Option::is_none)
        && !arm_docs.iter().any(Document::contains_hard_line);
    let rest = if single_arm_inline {
        // Single arm: try inline, break if too wide
        let joined = join_docs(arm_docs, "; ");
        return docvec![
            value_doc,
            " ",
            group(docvec![
                keyword,
                nest(2, docvec![break_("", ""), joined]),
                break_("", ""),
                "]"
            ])
        ];
    } else {
        // Multiple arms: one per line
        let mut body: Vec<Document<'static>> = Vec::new();
        for (i, (arm, arm_doc)) in arms.iter().zip(arm_docs).enumerate() {
            // Preserve blank line before arms that had one in source
            // (skip for first arm — the opening bracket provides separation)
            let has_blank = i > 0
                && arm
                    .comments
                    .leading
                    .first()
                    .is_some_and(|c| c.preceding_blank_line);
            if has_blank {
                body.push(line());
            }
            body.push(line());
            body.push(arm_doc);
            if i < arms.len() - 1 {
                body.push(Document::Str(";"));
            }
            if let Some(arm_gap) = &arm_gaps[i] {
                for comment in &arm_gap.same_line {
                    body.push(Document::Str("  "));
                    body.push(unparse_comment(comment));
                }
                for comment in &arm_gap.own_line {
                    if comment.preceding_blank_line {
                        body.push(line());
                    }
                    body.push(line());
                    body.push(unparse_comment(comment));
                }
            }
        }
        let open_comments: Vec<Document<'static>> = open
            .iter()
            .flat_map(|g| &g.same_line)
            .flat_map(|comment| [Document::Str("  "), unparse_comment(comment)])
            .collect();
        docvec![
            keyword,
            concat(open_comments),
            nest(2, concat(body)),
            line(),
            "]"
        ]
    };
    match gap {
        Some(gap) => docvec![value_doc, nest(2, docvec![gap_break(gap), rest])],
        None => docvec![value_doc, " ", rest],
    }
}

fn unparse_match_arm(arm: &MatchArm) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();

    // Leading comments (e.g. `// (quote expr) — return unevaluated`)
    let leading = unparse_comment_attachment_leading(&arm.comments);
    if !leading.is_empty() {
        docs.extend(leading);
    }

    let pat = unparse_pattern(&arm.pattern);
    // Comments between the parts of the arm (BT-6739) stay where they were
    // written, the part after them on the next line, indented.
    let anchor = arm.body.span().start();
    let before_arrow = gap_comments(anchor, GapSlot::BeforeMatchArrow);
    let after_arrow = gap_comments(anchor, GapSlot::AfterMatchArrow);
    let mut before_guard = None;
    let guard = if let Some(g) = &arm.guard {
        before_guard = gap_comments(g.span().start(), GapSlot::BeforeMatchGuard);
        let clause = docvec!["when: [", unparse_expression(g), "]"];
        match &before_guard {
            Some(gap) => nest(2, docvec![gap_break(gap), clause]),
            None => docvec![" ", clause],
        }
    } else {
        nil()
    };
    let body = unparse_expression(&arm.body);
    let arrow = match &before_arrow {
        Some(gap) => nest(2, docvec![gap_break(gap), "->"]),
        None => Document::Str(" ->"),
    };
    if let Some(gap) = &after_arrow {
        docs.push(docvec![
            pat,
            guard,
            arrow,
            nest(2, docvec![gap_break(gap), body])
        ]);
        return concat(docs);
    }
    if before_guard.is_some() || before_arrow.is_some() {
        let below = if body.contains_hard_line() {
            docvec![" ", body]
        } else {
            group(docvec![break_("", " "), body])
        };
        docs.push(docvec![pat, guard, arrow, nest(2, below)]);
        return concat(docs);
    }
    // BT-6375 rule 2: an arm that does not fit moves its body under the
    // pattern, after the `->`; the pattern and guard stay whole when they fit
    // a line of their own. When they cannot, they break themselves and the
    // body follows the `->` as before. A body with a newline of its own (a
    // multi-line block) hugs the arrow.
    let head = docvec![pat, guard, arrow];
    let hugged = docvec![head.clone(), " ", body.clone()];
    if body.contains_hard_line() {
        docs.push(hugged);
    } else {
        let body_below = docvec![group(head.clone()), nest(2, docvec![line(), body])];
        docs.push(fits(
            hugged.clone(),
            hugged.clone(),
            fits(head, body_below, hugged),
        ));
    }
    concat(docs)
}

fn unparse_pattern(pattern: &Pattern) -> Document<'static> {
    match pattern {
        Pattern::Wildcard(_) => Document::Str("_"),
        Pattern::Literal(lit, span) => unparse_literal_at(lit, *span),
        Pattern::Nil(_) => Document::Str("nil"),
        Pattern::Variable(id) => unparse_identifier(id),
        Pattern::Type { binding, class, .. } => {
            docvec![
                unparse_identifier(binding),
                " :: ",
                super::types::unparse_type_class_name(class)
            ]
        }
        Pattern::Tuple { elements, span } => {
            let elem_docs: Vec<Document<'static>> = elements.iter().map(unparse_pattern).collect();
            if let Some(slots) = literal_comment_slots(*span) {
                return unparse_commented_literal("{", "}", elem_docs, None, &slots);
            }
            unparse_collection("{", "}", elem_docs, None)
        }
        Pattern::List { elements, tail, .. } => {
            let elem_docs: Vec<Document<'static>> = elements.iter().map(unparse_pattern).collect();
            unparse_collection(
                "#(",
                ")",
                elem_docs,
                tail.as_ref().map(|t| unparse_pattern(t)),
            )
        }
        Pattern::Binary { segments, .. } => unparse_binary_segments(segments, unparse_pattern),
        Pattern::Array {
            elements,
            rest,
            list_syntax,
            ..
        } => {
            let mut elem_docs: Vec<Document<'static>> =
                elements.iter().map(unparse_pattern).collect();
            if let Some(rest_pat) = rest {
                elem_docs.push(docvec!["...", unparse_pattern(rest_pat)]);
            }
            if *list_syntax {
                unparse_collection("#(", ")", elem_docs, None)
            } else {
                unparse_collection("#[", "]", elem_docs, None)
            }
        }
        Pattern::Map { pairs, span } => {
            let pair_docs: Vec<Document<'static>> = pairs
                .iter()
                .map(|p| {
                    let key_doc = match &p.key {
                        MapPatternKey::Symbol(s) => unparse_literal(&Literal::Symbol(s.clone())),
                        MapPatternKey::StringLit(s) => unparse_literal(&Literal::String(s.clone())),
                    };
                    // ADR 0155: `?` sits directly before the key, and a
                    // default follows the value with a space on each side.
                    let marker = if p.is_optional() { "?" } else { "" };
                    let default_doc = match &p.default {
                        Some((default, span)) => {
                            docvec![" = ", unparse_map_pattern_default(default, *span)]
                        }
                        None => Document::Nil,
                    };
                    docvec![
                        marker,
                        key_doc,
                        " => ",
                        unparse_pattern(&p.value),
                        default_doc
                    ]
                })
                .collect();
            if let Some(slots) = literal_comment_slots(*span) {
                return unparse_commented_literal("#{", "}", pair_docs, None, &slots);
            }
            unparse_wrapped_map(pair_docs)
        }
        Pattern::Constructor {
            class, keywords, ..
        } => {
            let mut parts: Vec<Document<'static>> = vec![leaf::ident(&class.name)];
            for (kw, binding) in keywords {
                parts.push(Document::Str(" "));
                parts.push(leaf::ident(&kw.name));
                parts.push(Document::Str(" "));
                parts.push(unparse_pattern(binding));
            }
            Document::Vec(parts)
        }
    }
}

/// The default of an optional map-pattern key (ADR 0155). A number keeps
/// its source spelling (`= 16r50` stays `16r50`, BT-5726), like a number in
/// any other literal position.
fn unparse_map_pattern_default(default: &MapPatternDefault, span: Span) -> Document<'static> {
    match default {
        MapPatternDefault::Literal(lit) => unparse_literal_at(lit, span),
        MapPatternDefault::Nil => Document::Str("nil"),
        MapPatternDefault::True => Document::Str("true"),
        MapPatternDefault::False => Document::Str("false"),
        MapPatternDefault::EmptyMap => Document::Str("#{}"),
    }
}

/// `<<seg, seg, ...>>` for both directions (ADR 0143): a match pattern
/// passes [`unparse_pattern`] for the segment values and a construction
/// passes [`unparse_expression`]; sizes and specifiers are spelled by the one
/// [`unparse_binary_segment`], so a segment reads the same either way.
fn unparse_binary_segments<V>(
    segments: &[BinarySegment<V>],
    unparse_value: fn(&V) -> Document<'static>,
) -> Document<'static> {
    let seg_docs: Vec<Document<'static>> = segments
        .iter()
        .map(|seg| unparse_binary_segment(seg, unparse_value))
        .collect();
    unparse_collection("<<", ">>", seg_docs, None)
}

fn unparse_binary_segment<V>(
    seg: &BinarySegment<V>,
    unparse_value: fn(&V) -> Document<'static>,
) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = vec![unparse_value(&seg.value)];
    if let Some(size) = &seg.size {
        docs.push(Document::Str(":"));
        docs.push(unparse_expression(size));
    }
    // `unit:N` rides in the `/`-specifier list, exactly as written
    // (BT-4143 mirrors `erlc`: `<<x:2/unit:8>>`), so a parsed segment
    // always unparses back to its own spelling.
    let mut specs: Vec<Document<'static>> = Vec::new();
    if let Some(t) = &seg.segment_type {
        specs.push(Document::Str(match t {
            BinarySegmentType::Integer => "integer",
            BinarySegmentType::Float => "float",
            BinarySegmentType::Binary => "binary",
            BinarySegmentType::Bitstring => "bitstring",
            BinarySegmentType::Utf8 => "utf8",
            BinarySegmentType::Utf16 => "utf16",
            BinarySegmentType::Utf32 => "utf32",
        }));
    }
    if let Some(s) = &seg.signedness {
        specs.push(Document::Str(match s {
            BinarySignedness::Signed => "signed",
            BinarySignedness::Unsigned => "unsigned",
        }));
    }
    if let Some(e) = &seg.endianness {
        specs.push(Document::Str(match e {
            BinaryEndianness::Big => "big",
            BinaryEndianness::Little => "little",
            BinaryEndianness::Native => "native",
        }));
    }
    if let Some(unit) = seg.unit {
        specs.push(docvec!["unit:", unparse_unit(unit, seg.span)]);
    }
    if !specs.is_empty() {
        docs.push(Document::Str("/"));
        docs.push(join_docs(specs, "-"));
    }
    concat(docs)
}

// --- Collection-literal comments (BT-3983) ---
//
// The parser records the comments inside each collection literal on the
// owning definition ([`LiteralComments`], keyed by the literal's span). Like
// the `|>` record, the definition installs it for the duration of its own
// unparse ([`LiteralCommentScope`]).

thread_local! {
    /// The literal-comment record of the definition being unparsed on this
    /// thread.
    static LITERAL_COMMENTS: std::cell::RefCell<LiteralComments> =
        std::cell::RefCell::new(LiteralComments::default());
}

/// Installs a definition's literal-comment record for unparsing its code,
/// restoring the enclosing definition's record when dropped.
pub(super) struct LiteralCommentScope {
    previous: LiteralComments,
}

impl LiteralCommentScope {
    pub(super) fn enter(comments: &LiteralComments) -> Self {
        let previous = LITERAL_COMMENTS.with(|current| current.replace(comments.clone()));
        Self { previous }
    }
}

impl Drop for LiteralCommentScope {
    fn drop(&mut self) {
        let previous = std::mem::take(&mut self.previous);
        LITERAL_COMMENTS.with(|current| *current.borrow_mut() = previous);
    }
}

/// The comments recorded in gap `slot` anchored at `anchor`, if any
/// (BT-5183).
fn gap_comments(anchor: u32, slot: GapSlot) -> Option<GapComments> {
    LITERAL_COMMENTS.with(|current| current.borrow().gap(anchor, slot).cloned())
}

/// The comments of a gap, laid out where they were written, followed by the
/// line break they force: same-line comments after the preceding token
/// (`foo: 1  // why`), then a line break, then each own-line comment on its
/// own line. The caller puts this inside the `nest` that indents what comes
/// after the gap, and the gap replaces the separator it would otherwise emit.
fn gap_break(gap: &GapComments) -> Document<'static> {
    let mut docs: Vec<Document<'static>> = Vec::new();
    for comment in &gap.same_line {
        docs.push(Document::Str("  "));
        docs.push(unparse_comment(comment));
    }
    docs.push(line());
    for comment in &gap.own_line {
        if comment.preceding_blank_line {
            docs.push(line());
        }
        docs.push(unparse_comment(comment));
        docs.push(line());
    }
    concat(docs)
}

/// The separator between a keyword and its `argument`: a space, or the
/// comments written there (BT-5183), which put the argument on the next line.
fn argument_separator(argument: &Expression) -> Document<'static> {
    match gap_comments(argument.span().start(), GapSlot::AfterKeyword) {
        Some(gap) => nest(2, gap_break(&gap)),
        None => Document::Str(" "),
    }
}

/// `value` as written after `:=`, `^` or `=`: `plain` then the
/// value, or the comments written before it (BT-5183) with the value on the
/// next line, indented — the whole value, so its own continuation lines
/// indent under it.
pub(super) fn value_with_separator(value: &Expression, plain: &'static str) -> Document<'static> {
    let slot = GapSlot::BeforeValue;
    match gap_comments(value.span().start(), slot) {
        Some(gap) => nest(2, docvec![gap_break(&gap), unparse_expression(value)]),
        None => docvec![plain, unparse_expression(value)],
    }
}

/// The comments recorded for the literal spanning `span`, if any.
fn literal_comment_slots(span: Span) -> Option<LiteralCommentSlots> {
    LITERAL_COMMENTS.with(|current| current.borrow().get(span).cloned())
}

/// Prints a collection literal that has comments: one item per line, with
/// leading comments above their item, an end-of-line comment after the item's
/// `,`, and the comments before the closing delimiter on their own lines.
///
/// `items` are the printed elements; `tail` is a cons tail (`#(a | t)`),
/// printed on its own `| t` line after the last element.
fn unparse_commented_literal(
    open: &'static str,
    close: &'static str,
    items: Vec<Document<'static>>,
    tail: Option<Document<'static>>,
    slots: &LiteralCommentSlots,
) -> Document<'static> {
    let has_tail = tail.is_some();
    let total = items.len() + usize::from(has_tail);
    let mut body: Vec<Document<'static>> = Vec::new();
    let all = items
        .into_iter()
        .map(|d| (false, d))
        .chain(tail.map(|d| (true, d)));
    for (i, (is_tail, doc)) in all.enumerate() {
        body.push(line());
        let slot = slots.items.get(i);
        if let Some(slot) = slot {
            body.extend(unparse_comment_attachment_leading(slot));
        }
        if is_tail {
            body.push(Document::Str("| "));
        }
        // A comma after every item but the last; the cons tail's `|` line
        // follows the last element with no comma.
        let tail_next = has_tail && i + 2 == total;
        if i + 1 < total && !tail_next {
            body.push(before_comma(doc));
            body.push(Document::Str(","));
        } else {
            body.push(doc);
        }
        if let Some(trailing) = slot.and_then(|s| s.trailing.as_ref()) {
            // One trailing-comment gap: two spaces (BT-6310).
            body.push(Document::Str("  "));
            body.push(unparse_comment(trailing));
        }
    }
    for comment in &slots.closing {
        body.push(line());
        body.push(unparse_comment(comment));
    }
    docvec![open, nest(2, concat(body)), line(), close]
}

// --- Map literal unparsing ---

fn unparse_map_literal(pairs: &[MapPair], span: Span) -> Document<'static> {
    if pairs.is_empty() {
        return match literal_comment_slots(span) {
            Some(slots) => unparse_commented_literal("#{", "}", Vec::new(), None, &slots),
            None => Document::Str("#{}"),
        };
    }
    let pair_docs: Vec<Document<'static>> = pairs.iter().map(unparse_map_pair).collect();
    if let Some(slots) = literal_comment_slots(span) {
        return unparse_commented_literal("#{", "}", pair_docs, None, &slots);
    }
    unparse_wrapped_map(pair_docs)
}

/// `#{a => 1, b => 2}` inline when it fits, one entry per line otherwise.
/// Shared by map literals and map patterns so both wrap identically.
fn unparse_wrapped_map(pair_docs: Vec<Document<'static>>) -> Document<'static> {
    unparse_collection("#{", "}", pair_docs, None)
}

fn unparse_map_pair(pair: &MapPair) -> Document<'static> {
    docvec![
        unparse_expression(&pair.key),
        " => ",
        unparse_expression(&pair.value),
    ]
}

// --- List literal unparsing ---

fn unparse_list_literal(
    elements: &[Expression],
    tail: Option<&Expression>,
    span: Span,
) -> Document<'static> {
    let slots = literal_comment_slots(span);
    if elements.is_empty() && tail.is_none() {
        return match slots {
            Some(slots) => unparse_commented_literal("#(", ")", Vec::new(), None, &slots),
            None => Document::Str("#()"),
        };
    }
    let elem_docs: Vec<Document<'static>> = elements.iter().map(unparse_expression).collect();
    if let Some(slots) = slots {
        return unparse_commented_literal(
            "#(",
            ")",
            elem_docs,
            tail.map(unparse_expression),
            &slots,
        );
    }
    if tail.is_none() && elements.iter().all(is_one_token) {
        return unparse_filled_collection("#(", ")", elem_docs);
    }
    unparse_collection("#(", ")", elem_docs, tail.map(unparse_expression))
}

/// A collection whose elements are all one token (BT-6375 rule 5): when it
/// does not fit, the opener and closer sit on lines of their own and the
/// elements fill the lines between them, instead of one per line.
fn unparse_filled_collection(
    open: &'static str,
    close: &'static str,
    docs: Vec<Document<'static>>,
) -> Document<'static> {
    let last = docs.len().saturating_sub(1);
    let mut body: Vec<Document<'static>> = vec![break_("", "")];
    for (i, doc) in docs.into_iter().enumerate() {
        let item = if i < last {
            docvec![before_comma(doc), ","]
        } else {
            doc
        };
        body.push(if i == 0 {
            item
        } else {
            fill(docvec![break_("", " "), item])
        });
    }
    group(docvec![open, nest(2, concat(body)), break_("", ""), close])
}

// --- Array literal unparsing ---

fn unparse_array_literal(elements: &[Expression], span: Span) -> Document<'static> {
    let slots = literal_comment_slots(span);
    if elements.is_empty() {
        return match slots {
            Some(slots) => unparse_commented_literal("#[", "]", Vec::new(), None, &slots),
            None => Document::Str("#[]"),
        };
    }
    let elem_docs: Vec<Document<'static>> = elements.iter().map(unparse_expression).collect();
    if let Some(slots) = slots {
        return unparse_commented_literal("#[", "]", elem_docs, None, &slots);
    }
    if elements.iter().all(is_one_token) {
        return unparse_filled_collection("#[", "]", elem_docs);
    }
    unparse_collection("#[", "]", elem_docs, None)
}

// --- Tuple literal unparsing ---

/// `{e1, e2}` (ADR 0136). A trailing comma in the source is normalised away.
fn unparse_tuple_literal(elements: &[Expression], span: Span) -> Document<'static> {
    let slots = literal_comment_slots(span);
    if elements.is_empty() {
        return match slots {
            Some(slots) => unparse_commented_literal("{", "}", Vec::new(), None, &slots),
            None => Document::Str("{}"),
        };
    }
    let elem_docs: Vec<Document<'static>> = elements.iter().map(unparse_expression).collect();
    if let Some(slots) = slots {
        return unparse_commented_literal("{", "}", elem_docs, None, &slots);
    }
    unparse_collection("{", "}", elem_docs, None)
}

/// Whether `expr` unparses to text that begins with a bare `{` — a tuple
/// literal (or tuple destructure pattern) in leftmost position.
///
/// Inside a string interpolation such an expression must be padded
/// (`"{ {a, b} }"`), because the lexer rejects an opening `"{{"` as a
/// mistaken literal-brace escape (ADR 0023, ADR 0136).
fn starts_with_open_brace(expr: &Expression) -> bool {
    match expr {
        Expression::TupleLiteral { .. } => true,
        Expression::MessageSend { receiver, .. }
        | Expression::Cascade { receiver, .. }
        | Expression::FieldAccess { receiver, .. } => starts_with_open_brace(receiver),
        Expression::Match { value, .. } => starts_with_open_brace(value),
        Expression::Assignment { target, .. } => starts_with_open_brace(target),
        Expression::DestructureAssignment { pattern, .. } => {
            matches!(pattern, Pattern::Tuple { .. })
        }
        _ => false,
    }
}

// --- String interpolation unparsing ---

fn unparse_string_interpolation(segments: &[StringSegment]) -> Document<'static> {
    let mut inner: Vec<Document<'static>> = Vec::new();
    for seg in segments {
        match seg {
            StringSegment::Literal(s) => {
                // Literal segments may contain bare " from doubled-delimiter unescaping.
                inner.push(leaf::string_content(s));
            }
            StringSegment::Interpolation(expr) => {
                // The expression is laid out flat and never broken (BT-6364):
                // a break would split the string literal across lines. A
                // too-long line is left alone (string literals are exempt
                // from the long-line lint, BT-6344). Only an expression with
                // a forced break (a multi-statement block, a comment) keeps
                // its layout, since it has no flat form.
                let doc = unparse_expression(expr);
                let flat = render_flat(&doc);
                let body = if flat.contains('\n') {
                    doc
                } else {
                    leaf::raw_text(flat)
                };
                if starts_with_open_brace(expr) {
                    inner.push(Document::Str("{ "));
                    inner.push(body);
                    inner.push(Document::Str(" }"));
                } else {
                    inner.push(Document::Str("{"));
                    inner.push(body);
                    inner.push(Document::Str("}"));
                }
            }
        }
    }
    docvec!["\"", concat(inner), "\""]
}
