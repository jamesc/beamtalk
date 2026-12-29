// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Recursive descent parser for Beamtalk source code.
//!
//! This parser builds an AST from a stream of tokens. It is designed
//! for IDE use with comprehensive error recovery and diagnostics.
//!
//! # Design Philosophy
//!
//! - **Error recovery is mandatory** - Parser MUST always produce an AST
//! - **Multiple errors** - Report all errors, don't stop at first
//! - **Precise spans** - Every diagnostic points to exact source location
//! - **Synchronization points** - Recover at statement boundaries
//!
//! # Message Precedence
//!
//! Beamtalk follows Smalltalk's three-tier message precedence:
//!
//! 1. **Unary messages**: `object message` (highest precedence)
//! 2. **Binary messages**: `3 + 4` with **standard math precedence**
//!    - `* / %` before `+ -`
//!    - NOT strictly left-to-right like traditional Smalltalk!
//! 3. **Keyword messages**: `array at: 1 put: 'x'` (lowest precedence)
//!
//! # Binary Operator Precedence (Pratt Parsing)
//!
//! Binary operator precedence is handled using Pratt parsing (top-down operator
//! precedence parsing). This approach uses a binding power table to determine
//! precedence declaratively, making it easy to add new operators.
//!
//! | Level | Operators | Associativity |
//! |-------|-----------|---------------|
//! | 10 | `==` `/=` `=:=` `=/=` | Left |
//! | 20 | `<` `>` `<=` `>=` | Left |
//! | 30 | `+` `-` | Left |
//! | 40 | `*` `/` `%` | Left |
//!
//! To add a new operator, simply add an entry to [`binary_binding_power`].
//!
//! # Usage
//!
//! ```
//! use beamtalk_core::source_analysis::{lex_with_eof, parse};
//!
//! let tokens = lex_with_eof("x := 3 + 4");
//! let (module, diagnostics) = parse(tokens);
//!
//! assert!(diagnostics.is_empty());
//! assert_eq!(module.expressions.len(), 1);
//! ```

use std::collections::HashSet;

use crate::ast::{
    Comment, CommentAttachment, Expression, ExpressionStatement, Module, TypeAnnotation,
};
#[cfg(test)]
use crate::ast::{CommentKind, Literal};
use crate::source_analysis::{Span, Token, TokenKind, Trivia, lex_with_eof};
use ecow::EcoString;

// Submodules with additional impl blocks for Parser
mod binary;
mod bracket_table;
mod declarations;
mod depth_ledger;
mod expressions;
mod literals;
mod lookahead_memo;
mod methods;
mod patterns;
mod protocols;
mod types;

use bracket_table::BracketTable;
use declarations::MethodHeaderMode;
use depth_ledger::DepthLedger;
use lookahead_memo::{Lookahead, LookaheadMemo, RunStep};
use types::DoubleColonSkip;

// Property-based tests (ADR 0011 Phase 2)
#[cfg(test)]
mod property_tests;

// Error recovery property tests (ADR 0011 Phase 2)
#[cfg(test)]
mod error_recovery_tests;

// Unit tests (extracted from mod.rs for maintainability)
#[cfg(test)]
mod tests;

// The integer-literal reader, shared with the formatter (BT-5183), which
// checks that a recorded number spelling reads back as the printed value.
#[cfg(test)]
use expressions::parse_integer;
pub(crate) use expressions::parse_integer_literal;

// ============================================================================
// Pratt Parsing for Binary Operator Precedence
// ============================================================================

/// Binding power for binary operators (Pratt parsing).
///
/// Higher values bind tighter. Left and right binding powers differ
/// for associativity:
/// - Left-associative: `left_bp == right_bp - 1` (e.g., `+`, `-`)
/// - Right-associative: `left_bp == right_bp + 1` (e.g., `**`)
///
/// `pub(crate)`: the unparser reads the same table to decide which binary
/// operands need parentheses (BT-4059), rather than keeping a second copy.
#[derive(Debug, Clone, Copy)]
pub(crate) struct BindingPower {
    /// Left binding power (how tightly this operator binds to its left operand).
    pub(crate) left: u8,
    /// Right binding power (how tightly this operator binds to its right operand).
    pub(crate) right: u8,
}

impl BindingPower {
    /// Creates a left-associative binding power.
    const fn left_assoc(precedence: u8) -> Self {
        Self {
            left: precedence,
            right: precedence + 1,
        }
    }

    /// Creates a right-associative binding power.
    const fn right_assoc(precedence: u8) -> Self {
        Self {
            left: precedence + 1,
            right: precedence,
        }
    }
}

/// Gets the binding power for a binary operator.
///
/// Returns `None` for unknown operators, allowing the parser to treat
/// them as end of expression (useful for error recovery).
///
/// # Precedence Levels (from lowest to highest)
///
/// | Level | Operators | Associativity |
/// |-------|-----------|---------------|
/// | 3  | `->`                | Left |
/// | 5  | `>>`                | Left |
/// | 10 | `==` `/=` `=:=` `=/=` | Left |
/// | 20 | `<` `>` `<=` `>=`   | Left |
/// | 30 | `+` `-`             | Left |
/// | 40 | `*` `/` `%`         | Left |
/// | 50 | `**`                | Right |
///
/// To add a new operator, just add an entry here. For example:
/// ```ignore
/// // Bitwise OR (between comparison and additive)
/// "|" => Some(BindingPower::left_assoc(25)),
/// ```
pub(crate) fn binary_binding_power(op: &str) -> Option<BindingPower> {
    // Equality (ADR 0002: Erlang comparison operators) routes through
    // `is_equality_operator` rather than its own match arm — see that
    // function's doc comment for why it's the single source for this set.
    if is_equality_operator(op) {
        return Some(BindingPower::left_assoc(10));
    }
    match op {
        // Association creation: `key -> value` (ADR 0047, lowest binary precedence)
        "->" => Some(BindingPower::left_assoc(3)),

        // Method lookup
        // `Counter >> #increment` returns CompiledMethod object
        ">>" => Some(BindingPower::left_assoc(5)),

        // Comparison
        "<" | ">" | "<=" | ">=" => Some(BindingPower::left_assoc(20)),

        // Additive (includes string concatenation ++)
        "+" | "-" | "++" => Some(BindingPower::left_assoc(30)),

        // Multiplicative
        "*" | "/" | "%" => Some(BindingPower::left_assoc(40)),

        // Exponentiation (right-associative, highest binary precedence)
        "**" => Some(BindingPower::right_assoc(50)),

        // Unknown operator - return None to stop binary expression parsing
        _ => None,
    }
}

/// The four equality / identity comparison binary-operator tokens (ADR 0002:
/// Erlang comparison operators) — `==` (loose eq), `/=` (loose ineq), `=:=`
/// (strict eq), `=/=` (strict ineq).
///
/// Single source for every place in the compiler that must recognise one of
/// these operators: this precedence table's own precedence-10 bucket above,
/// the type checker's universal `Object`/`ProtoObject` comparison handling
/// and class-equality / singleton-equality narrowing
/// (`semantic_analysis::type_checker::inference`,
/// `narrowing::rules::singleton_eq`), and the non-overridable-operator
/// validator (`semantic_analysis::validators::operator_validators`, which
/// documents the same ADR 0002 rationale for why these four bypass message
/// dispatch). This function plus [`equality_operator_is_negated`] is the
/// single definition of this set, rather than four independent hardcoded
/// copies.
#[must_use]
pub fn is_equality_operator(op: &str) -> bool {
    equality_operator_is_negated(op).is_some()
}

/// For one of the four equality/identity comparison operators above,
/// returns whether it is the *negated* form (`/=`, `=/=`) rather than the
/// *positive* form (`==`, `=:=`). Returns `None` for any other operator —
/// callers that only need membership should use [`is_equality_operator`].
///
/// Used by `narrowing::rules::singleton_eq::detect_binary` to recover whether
/// a detected `x =:= #foo` / `x /= #foo` comparison is a match or a mismatch
/// test, by `narrowing::rules::boolean_eq` to accept only the positive
/// spellings, by `narrowing::rules::nil_eq` to swap the branches of a `nil`
/// inequality, and by the type checker's `validation/`, without any of them
/// re-deriving the operator set itself.
#[must_use]
pub fn equality_operator_is_negated(op: &str) -> Option<bool> {
    match op {
        "==" | "=:=" => Some(false),
        "/=" | "=/=" => Some(true),
        _ => None,
    }
}

/// Parse a sequence of tokens into a module.
///
/// This is the main entry point for parsing. It always returns a [`Module`],
/// even if there are syntax errors. Check the returned diagnostics for errors.
///
/// # Examples
///
/// ```
/// use beamtalk_core::source_analysis::{lex_with_eof, parse};
///
/// let tokens = lex_with_eof("x := 42");
/// let (module, diagnostics) = parse(tokens);
///
/// assert!(diagnostics.is_empty());
/// assert_eq!(module.expressions.len(), 1);
/// ```
#[must_use]
pub fn parse(tokens: Vec<Token>) -> (Module, Vec<Diagnostic>) {
    // Scanned before parsing: `advance` moves each token's kind out.
    let mut string_warnings = Vec::new();
    warn_strings_holding_definition_lines(&tokens, &mut string_warnings);
    let divisions = comments_that_look_like_divisions(&tokens);
    let mut parser = Parser::new(tokens);
    let module = parser.parse_module();
    parser.diagnostics.extend(string_warnings);

    // Warn for any doc comments that appeared before non-declaration tokens:
    // collect_doc_comment() was never called for those tokens, so their indices
    // remain in `unattached_doc_comment_indices` after parsing.
    let mut remaining: Vec<usize> = parser.unattached_doc_comment_indices.into_iter().collect();
    remaining.sort_unstable(); // stable diagnostic order
    for idx in remaining {
        if let Some(token) = parser.tokens.get(idx) {
            parser.diagnostics.push(
                Diagnostic::warning(
                    "doc comment not attached to any declaration \
                     (/// only attaches to class, method, or state declarations)",
                    token.span(),
                )
                .with_category(DiagnosticCategory::Lint),
            );
        }
    }

    let mut diagnostics = drop_cascaded_errors(parser.diagnostics);
    explain_division_comments(&divisions, &mut diagnostics);
    (module, diagnostics)
}

/// Parses a single standalone method *body* — `selector params => body`, with
/// optional leading `//`/`///` comments — WITHOUT a `Class >>` prefix.
///
/// This is the first-class entry for the live-image "compile one method" idiom
/// (the workspace write-surface / IDE save). Because the method source is parsed
/// directly, its leading comments attach unambiguously to the selector token —
/// there is no `>>` for a same-line comment to mis-attach to, and no textual
/// class wrapper or header-sniffing heuristic is involved. The owning class and
/// method side (instance vs class) are supplied out-of-band by the caller, so
/// the source round-trips byte-for-byte.
///
/// Returns `None` (always with an error diagnostic) when the source is not a
/// method definition at all (e.g. a missing `=>`) OR when a valid method body
/// is followed by trailing tokens (a second method / stray expression), so a
/// fragment is never answered as `Some(method)`. `Some` alone does not mean
/// success: the method can come with errors (e.g. an `@expect` on the header's
/// `=>` line), so callers check the diagnostics too.
#[must_use]
pub fn parse_method(tokens: Vec<Token>) -> (Option<crate::ast::MethodDefinition>, Vec<Diagnostic>) {
    let divisions = comments_that_look_like_divisions(&tokens);
    let mut parser = Parser::new(tokens);
    parser.input = ParserInput::Method;
    // An `@expect` above the header is part of the method, as in a class body.
    let pending = parser.parse_pending_declaration_expect();
    let method = parser.parse_method_definition().map(|mut method| {
        pending.apply_to(
            &mut method.expect,
            &mut method.doc_comment,
            &mut method.comments,
        );
        method
    });

    // A well-formed method body consumes everything up to EOF. Anything left
    // over means the caller handed us more than one method — reject it loudly
    // and drop the partial parse so `None` consistently means "not exactly one
    // method".
    if method.is_some() && !parser.is_at_end() {
        let span = parser.current_token().span();
        parser.diagnostics.push(Diagnostic::error(
            "expected a single method definition, found trailing tokens after the method body",
            span,
        ));
        return (None, drop_cascaded_errors(parser.diagnostics));
    }

    let mut diagnostics = drop_cascaded_errors(parser.diagnostics);
    explain_division_comments(&divisions, &mut diagnostics);
    (method, diagnostics)
}

/// Drops an error that repeats an earlier one: the same message at the same
/// span.
///
/// A run of unclosed groups ends at one token, and every group in the run
/// expects its closer there, so without this the run is reported once per
/// group (twice per level for a list literal, whose two messages alternate).
/// Reporting each distinct message once keeps a hostile file's diagnostics
/// bounded and readable, since each one is rendered with its whole source
/// line (BT-5779). A different error at the same span is kept. Warnings and
/// other severities are kept as they are.
fn drop_cascaded_errors(diagnostics: Vec<Diagnostic>) -> Vec<Diagnostic> {
    let mut seen = std::collections::HashSet::new();
    diagnostics
        .into_iter()
        .filter(|d| d.severity != Severity::Error || seen.insert((d.span, d.message.clone())))
        .collect()
}

/// The tokens after which a `//` was most likely meant as a division, as in `#(7 // 2)`:
/// it stands after a value, and what follows is a value and the bracket that the code then
/// lacks. That must be the one that closes the innermost open bracket, so a numbered comment
/// like `[x := 0 // 1) start here` is none (BT-7407).
fn comments_that_look_like_divisions(tokens: &[Token]) -> Vec<Span> {
    let mut closers = Vec::new();
    tokens
        .windows(2)
        .filter(|pair| {
            match pair[0].kind() {
                TokenKind::LeftParen | TokenKind::ListOpen => closers.push(')'),
                TokenKind::LeftBracket | TokenKind::ArrayOpen => closers.push(']'),
                TokenKind::LeftBrace | TokenKind::MapOpen => closers.push('}'),
                TokenKind::RightParen | TokenKind::RightBracket | TokenKind::RightBrace => {
                    closers.pop();
                }
                _ => {}
            }
            let Some(&missing) = closers.last() else {
                return false;
            };
            pair[0]
                .trailing_trivia()
                .iter()
                .chain(pair[1].leading_trivia())
                .take_while(|trivia| !trivia.as_str().contains('\n'))
                .any(|trivia| {
                    matches!(trivia, super::Trivia::LineComment(text) if closer_after_a_value(text) == Some(missing))
                })
        })
        .filter(|pair| {
            matches!(
                pair[0].kind(),
                TokenKind::Integer(_) | TokenKind::Identifier(_) | TokenKind::RightParen
            )
        })
        .map(|pair| pair[0].span())
        .collect()
}

/// The bracket in the text of a comment that it doesn't open, when only a value stands before.
fn closer_after_a_value(comment: &str) -> Option<char> {
    let text = comment.trim_start_matches('/');
    let mut open = 0_usize;
    let (end, closer) = text.char_indices().find(|(_, c)| match c {
        '(' | '[' | '{' => {
            open += 1;
            false
        }
        ')' | ']' | '}' if open > 0 => {
            open -= 1;
            false
        }
        ')' | ']' | '}' => true,
        _ => false,
    })?;
    let value = text[..end].split(',').next().unwrap_or_default().trim();
    let is_value = value.starts_with(|c: char| c.is_alphanumeric() || c == '(' || c == '-')
        && value.split_whitespace().count() <= 3
        && value
            .chars()
            .all(|c| c.is_alphanumeric() || "_.-+*() ".contains(c));
    is_value.then_some(closer)
}

/// Gives the first error at or after each of these comments the hint that says what `//` is.
fn explain_division_comments(divisions: &[Span], diagnostics: &mut [Diagnostic]) {
    for division in divisions {
        let error = diagnostics
            .iter_mut()
            .filter(|d| d.severity == Severity::Error && d.span.end() >= division.start())
            .min_by_key(|d| d.span.start());
        if let Some(error) = error
            && error.hint.is_none()
        {
            error.hint =
                Some("`//` starts a comment. To divide whole numbers, write `a div: b`.".into());
        }
    }
}

/// Checks whether the given source text appears syntactically complete for REPL
/// evaluation.
///
/// This is a heuristic used by the REPL to decide whether to evaluate the
/// current input buffer or show a continuation prompt for multi-line input.
/// It returns `false` (incomplete) when:
///
/// - Delimiters are unclosed: `[`, `(`, `{`, `#{`, `#(`, `#[`
/// - A string is unterminated, including one the lexer stopped at a
///   column-1 definition line (`Object subclass: Foo`) because the input,
///   read as written, leaves a string open at its end: a later closing `"`
///   closes it (BT-5778)
/// - The last token is a keyword (`at:`), binary operator (`+`), assignment
///   (`:=`), cascade (`;`), return (`^`), or pipeline (`|>`) — all of which
///   expect a following expression
/// - The last token is the `=>` of a method, whose body may follow
/// - There is only a `///` comment or an `@expect`, which belong to the
///   definition after them
///
/// Extra closing delimiters (e.g., `]` alone) are treated as complete so
/// the evaluator can report the syntax error rather than waiting forever.
///
/// # Examples
///
/// ```
/// use beamtalk_core::source_analysis::is_input_complete;
///
/// assert!(is_input_complete("3 + 4"));
/// assert!(!is_input_complete("[:x | x * 2"));  // unclosed block
/// assert!(!is_input_complete("array at:"));     // keyword missing argument
/// ```
#[must_use]
pub fn is_input_complete(source: &str) -> bool {
    scan_input(source) == InputScan::Complete
}

/// What one token scan of REPL input decides; the one scan behind
/// [`is_input_complete`] and [`needs_blank_line_to_complete`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum InputScan {
    /// Nothing more is needed.
    Complete,
    /// A delimiter is open, a literal is unterminated, or the input ends
    /// mid-expression: only more input can finish it.
    Incomplete,
    /// Balanced and not mid-expression, but kept incomplete only by a class
    /// definition without methods, a protocol definition, or a `///` comment or
    /// `@expect` with nothing after it: a blank line submits it.
    IncompleteUntilBlankLine,
}

/// The number of tokens of the `@expect` that `tokens` start with, when it is whole and has
/// its line to itself. `None` for anything else on the line, as in `@expect type. self foo`.
pub(crate) fn expect_line_length(tokens: &[Token]) -> Option<usize> {
    let (first, rest) = tokens.split_first()?;
    if *first.kind() != TokenKind::AtExpect {
        return None;
    }
    let line = rest
        .iter()
        .take_while(|token| !token.has_leading_newline() && !token.kind().is_eof())
        .map(Token::kind);
    let mut length = 1;
    let mut category_expected = true;
    let mut reason_seen = false;
    for kind in line {
        category_expected = match kind {
            _ if reason_seen => return None,
            TokenKind::Identifier(_) if category_expected => false,
            _ if category_expected => return None,
            TokenKind::String(_) => {
                reason_seen = true;
                false
            }
            kind if declarations::is_comma(kind) => true,
            _ => return None,
        };
        length += 1;
    }
    (!category_expected).then_some(length)
}

fn scan_input(source: &str) -> InputScan {
    if source.trim().is_empty() {
        return InputScan::Complete;
    }

    let tokens = lex_with_eof(source);

    // Only a `///` comment or an `@expect` so far: both belong to what follows (BT-7103).
    let after_expect = &tokens[expect_line_length(&tokens).unwrap_or(0)..];
    if let [end] = after_expect
        && (after_expect.len() < tokens.len()
            || end
                .leading_trivia()
                .iter()
                .any(super::Trivia::is_doc_comment))
    {
        return InputScan::IncompleteUntilBlankLine;
    }

    let mut bracket_depth: i32 = 0; // [ ]
    let mut paren_depth: i32 = 0; // ( )
    let mut brace_depth: i32 = 0; // { }
    let mut binary_depth: i32 = 0; // << >>
    let mut last_meaningful_kind: Option<&TokenKind> = None;
    let mut has_subclass_keyword = false;
    let mut has_protocol_define = false;
    let mut has_method_arrow = false;

    for token in &tokens {
        let kind = token.kind();

        match kind {
            // Error tokens from unterminated literals (e.g., `"hello` without
            // closing quote) indicate incomplete input.  Diagnostic errors with
            // human-readable messages (e.g., "single-quoted strings are no longer
            // supported") are complete-but-invalid — let the compiler report them.
            TokenKind::Error(msg) if !is_diagnostic_error(msg) => {
                return InputScan::Incomplete;
            }

            // Opening delimiters
            TokenKind::LeftBracket | TokenKind::ArrayOpen => bracket_depth += 1,
            TokenKind::LeftParen | TokenKind::ListOpen => paren_depth += 1,
            TokenKind::LeftBrace | TokenKind::MapOpen => brace_depth += 1,
            TokenKind::LtLt => binary_depth += 1,

            // Closing delimiters
            TokenKind::RightBracket => bracket_depth -= 1,
            TokenKind::RightParen => paren_depth -= 1,
            TokenKind::RightBrace => brace_depth -= 1,
            TokenKind::GtGt if binary_depth > 0 => binary_depth -= 1,

            // Track class definition pattern
            TokenKind::Keyword(k) if k == "subclass:" => has_subclass_keyword = true,
            // Track protocol definition pattern (Protocol define: Name ...)
            TokenKind::Keyword(k) if k == "define:" => {
                if matches!(last_meaningful_kind, Some(TokenKind::Identifier(name)) if name == "Protocol")
                {
                    has_protocol_define = true;
                }
            }
            // Only count `=>` as a method arrow when not nested inside delimiters
            // (e.g., `#{key => value}` in state initializers should not count)
            TokenKind::FatArrow if bracket_depth == 0 && paren_depth == 0 && brace_depth == 0 => {
                has_method_arrow = true;
            }
            TokenKind::Eof => break,
            _ => {}
        }

        if !kind.is_eof() {
            last_meaningful_kind = Some(kind);
        }
    }

    // Unclosed delimiters
    if bracket_depth > 0 || paren_depth > 0 || brace_depth > 0 || binary_depth > 0 {
        return InputScan::Incomplete;
    }

    // A trailing token that expects a following expression (e.g. "array at:",
    // "1 +", "x :=", "x foo;", "^" or "x foo |>").
    if last_meaningful_kind.is_some_and(expects_following_expression) {
        return InputScan::Incomplete;
    }

    // `Cart >> total =>` is a method without a body, but one that is typed in lines
    // gets its body next. A blank line says that there is none.
    if last_meaningful_kind == Some(&TokenKind::FatArrow) {
        return InputScan::IncompleteUntilBlankLine;
    }

    // Class definition: incomplete until at least one method is defined.
    // "Actor subclass: Counter" alone is incomplete — waiting for state/methods.
    // "Actor subclass: Counter\n  state: n = 0" is still incomplete — no methods.
    // "Actor subclass: Counter\n  increment => self.n := self.n + 1" is complete.
    // In the REPL, the user submits with a blank line (see
    // `needs_blank_line_to_complete`); in E2E tests, the `// =>` assertion
    // or blank line terminates the continuation collection.
    if has_subclass_keyword && !has_method_arrow {
        return InputScan::IncompleteUntilBlankLine;
    }

    // Protocol definition: always incomplete — protocols can have multiple method
    // signatures, so we can't know when the definition ends from tokens alone.
    // In the REPL, the user submits with a blank line. In E2E tests, the
    // `// =>` assertion or blank line terminates the continuation collection.
    if has_protocol_define {
        return InputScan::IncompleteUntilBlankLine;
    }

    InputScan::Complete
}

/// `true` if input whose last token is `kind` is mid-expression: the token
/// expects an expression after it, so a line ending in it continues. These
/// are a keyword (`at:`), a binary operator (`+`, `->`, `>>`), an assignment
/// (`:=`), a cascade (`;`), a return (`^`) and a pipeline (`|>`, ADR 0145).
/// The one list [`is_input_complete`], [`needs_blank_line_to_complete`] and the
/// parser's message about a missing operand ([`Parser::waiting`]) read. `(` and
/// `=>` are not in it: [`scan_input`] counts brackets, and a method may be
/// without a body.
fn expects_following_expression(kind: &TokenKind) -> bool {
    matches!(
        kind,
        TokenKind::Keyword(_)
            | TokenKind::BinarySelector(_)
            | TokenKind::Arrow
            | TokenKind::GtGt
            | TokenKind::Assign
            | TokenKind::Semicolon
            | TokenKind::Caret
            | TokenKind::PipeGt
    )
}

/// Checks whether the given source text is only incomplete because it contains
/// a construct that requires a blank line to signal completion (protocol
/// definitions, class definitions without methods, and a method that ends
/// at its `=>`).
///
/// The REPL uses this to decide whether a blank line should force-submit
/// the accumulated buffer.  Returns `true` when the input has balanced
/// delimiters and no trailing operators, but is kept incomplete solely
/// because of such a definition.
///
/// # Examples
///
/// ```
/// use beamtalk_core::source_analysis::needs_blank_line_to_complete;
///
/// // Protocol definition — blank line should submit
/// assert!(needs_blank_line_to_complete("Protocol define: Greetable"));
///
/// // Class without methods — blank line should submit
/// assert!(needs_blank_line_to_complete(
///     "Actor subclass: Counter\n  state: n = 0"
/// ));
///
/// // Unclosed block — blank line should NOT submit
/// assert!(!needs_blank_line_to_complete("[:x | x * 2"));
///
/// // Already complete — not applicable
/// assert!(!needs_blank_line_to_complete("3 + 4"));
/// ```
#[must_use]
pub fn needs_blank_line_to_complete(source: &str) -> bool {
    scan_input(source) == InputScan::IncompleteUntilBlankLine
}

/// The text to evaluate when `source`, as typed so far, is finished, and `None`
/// while it needs another line (BT-7358).
///
/// It is finished when it [is complete](is_input_complete), or when it ends in
/// the blank line that submits a definition
/// ([`needs_blank_line_to_complete`]), which is then left out. The one rule for
/// the terminal's prompt and for a workspace's `input-finished` operation.
///
/// # Examples
///
/// ```
/// use beamtalk_core::source_analysis::finished_input;
///
/// assert_eq!(finished_input("3 + 4"), Some("3 + 4"));
/// assert_eq!(finished_input("array at:"), None);
/// assert_eq!(finished_input("Object subclass: Foo"), None);
/// assert_eq!(finished_input("Object subclass: Foo\n"), Some("Object subclass: Foo"));
/// ```
#[must_use]
pub fn finished_input(source: &str) -> Option<&str> {
    match source.rsplit_once('\n') {
        Some((before, last)) if last.trim().is_empty() && needs_blank_line_to_complete(before) => {
            Some(before)
        }
        _ => is_input_complete(source).then_some(source),
    }
}

/// Check if a lexer error message is a human-readable diagnostic (complete but
/// invalid syntax) rather than an input that more lines could complete.
///
/// Diagnostic errors are English sentences that start with a lowercase letter
/// (e.g., "single-quoted strings are no longer supported..."). An
/// unterminated string is also reported as a sentence
/// (`unterminated string literal starting at ...`, BT-5182) but more input
/// can close it, so it is not complete; nor is a string stopped at a
/// definition header (`string literal starting at ... is not closed before
/// the definition on line M`, BT-5778). Other incomplete-input errors carry
/// the raw source text (e.g., `$` at end of input), which starts with a
/// delimiter character.
fn is_diagnostic_error(msg: &str) -> bool {
    super::lexer::is_message_error(msg)
        && !super::lexer::is_unterminated_error(msg)
        && !super::lexer::is_header_stopped_string_error(msg)
}

/// Declares [`DiagnosticCategory`] and the tables derived from it from one list.
///
/// Per variant: `config` is its `[diagnostics]` table key (kebab-case), `None`
/// when the category is not user-configurable; `expect` is the `@expect`
/// category that names it, `None` when no `@expect` category does (only
/// `@expect all` covers it). The `@expect type` umbrella that also covers
/// `Dnu` and `TypeAnnotation` is the one rule not in this list: see
/// [`DiagnosticCategory::is_covered_by`].
macro_rules! diagnostic_categories {
    ($(
        $(#[$meta:meta])*
        $variant:ident, config: $config:expr, expect: $expect:expr;
    )+) => {
        /// The semantic category of a diagnostic, used by `@expect` for suppression.
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
        #[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
        pub enum DiagnosticCategory {
            $($(#[$meta])* $variant,)+
        }

        impl DiagnosticCategory {
            /// Every variant, in declaration order: the one list tests iterate
            /// when they must cover every `DiagnosticCategory`.
            pub const ALL: &'static [Self] = &[$(Self::$variant,)+];

            /// The variant's name, as used for JSON keys and text display.
            #[must_use]
            pub const fn label(self) -> &'static str {
                match self {
                    $(Self::$variant => stringify!($variant),)+
                }
            }

            /// The `[diagnostics]` table key of this category, or `None` when
            /// it is not user-configurable.
            #[must_use]
            pub const fn config_key(self) -> Option<&'static str> {
                match self {
                    $(Self::$variant => $config,)+
                }
            }

            /// The `@expect` category named after this diagnostic category, or
            /// `None` when only `@expect all` can suppress it.
            #[must_use]
            pub const fn own_expect_category(self) -> Option<crate::ast::ExpectCategory> {
                match self {
                    $(Self::$variant => $expect,)+
                }
            }
        }
    };
}

diagnostic_categories! {
    /// Does-not-understand (DNU) hint.
    Dnu, config: Some("dnu"), expect: Some(crate::ast::ExpectCategory::Dnu);
    /// Type-related warning or hint.
    Type, config: Some("type"), expect: Some(crate::ast::ExpectCategory::Type);
    /// Unused-variable warning.
    Unused, config: Some("unused"), expect: Some(crate::ast::ExpectCategory::Unused);
    /// Empty-method-body error.
    EmptyBody, config: Some("empty-body"), expect: None;
    /// Style/redundancy lint.
    Lint, config: Some("lint"), expect: Some(crate::ast::ExpectCategory::Lint);
    /// Dead assignment in block closure.
    DeadAssignment, config: Some("dead-assignment"), expect: Some(crate::ast::ExpectCategory::DeadAssignment);
    /// Actor-new error — using `new`/`new:` on an Actor subclass.
    ActorNew, config: Some("actor-new"), expect: Some(crate::ast::ExpectCategory::ActorNew);
    /// Visibility error/warning (ADR 0071) — cross-package access to internal methods.
    Visibility, config: Some("visibility"), expect: Some(crate::ast::ExpectCategory::Visibility);
    /// Unresolved class reference — class not found in hierarchy.
    UnresolvedClass, config: Some("unresolved-class"), expect: Some(crate::ast::ExpectCategory::UnresolvedClass);
    /// Unresolved FFI module — Erlang module not in known OTP set.
    UnresolvedFfi, config: Some("unresolved-ffi"), expect: Some(crate::ast::ExpectCategory::UnresolvedFfi);
    /// Arity mismatch — wrong argument count for known Erlang function.
    ArityMismatch, config: Some("arity-mismatch"), expect: Some(crate::ast::ExpectCategory::ArityMismatch);
    /// Missing type annotation in typed class.
    ///
    /// Separate from `Type` so that `@expect type_annotation` suppresses
    /// only missing-annotation warnings without hiding real type mismatches.
    TypeAnnotation, config: Some("type-annotation"), expect: Some(crate::ast::ExpectCategory::TypeAnnotation);
    /// Inheritance constraint violation — subclassing a sealed class
    /// or overriding a sealed method.
    Inheritance, config: Some("inheritance"), expect: Some(crate::ast::ExpectCategory::Inheritance);
    /// Sendability advisory (ADR 0103) — a scoped handle crossing a process
    /// boundary (actor message arg, `spawnWith:`, block capture, Announcement
    /// payload), or an FFI-wrapping class with no declared `handleScope:`.
    Sendability, config: Some("sendability"), expect: Some(crate::ast::ExpectCategory::Sendability);
    /// Misplaced `declare native:` block — an Erlang FFI type
    /// declaration outside a `stubs/` directory.
    NativeDeclarationLocation, config: Some("native-declaration-location"), expect: None;
    /// File name doesn't agree with its declared class name under Erlang
    /// module-name case-folding — breaks self-dispatch codegen.
    FileClassNameMismatch, config: Some("file-class-name-mismatch"), expect: None;
    /// Definite-assignment advisory (ADR 0124 §6, §7) — a construction site
    /// (`Cls new`, a literal-map `Cls new: #{...}`) leaves a declared,
    /// no-default, non-nilable, non-`late` field unassigned. No `@expect`
    /// category suppresses this one by design (ADR 0124 §6): the exemption
    /// is the language construct `late`, not an annotation.
    DefiniteAssignment, config: Some("definite-assignment"), expect: None;
    /// Unguarded `late`-slot read reachable from `terminate:`/`handleInfo:`
    /// (ADR 0124 §4d, Implementation B6) — `terminate/2` wraps its dispatch
    /// in `try … catch -> 'ok'`, so an unguarded read that raises
    /// `UninitializedStateError` there lets the callback "complete" while
    /// silently skipping whatever it was meant to do; in `handleInfo:` the
    /// error crashes the server (ADR 0134).
    ///
    /// A sibling to [`Self::DefiniteAssignment`] rather than reusing it
    /// (ADR 0124 §4d, BT-3555): the two check different things (a
    /// construction site leaving a slot unassigned, vs. a read reachable
    /// from a lifecycle hook whose failure is silent) for different
    /// audiences (the class author, vs. the operator debugging a shutdown
    /// that skipped cleanup), and giving this one its own category lets
    /// `[diagnostics]` escalate/mute it independently. Like
    /// `DefiniteAssignment`, no `@expect` category suppresses this one by
    /// design — the exemption is the `hasField:` guard, not an annotation.
    UnguardedLateRead, config: Some("unguarded-late-read"), expect: None;
    /// A `handleInfo:` whose body is a `match:` with no catch-all arm
    /// (ADR 0134, BT-3959): errors in `handleInfo:` crash the server, and a
    /// `match:` with no matching arm raises `#pattern_mismatch`, so any
    /// message the author did not anticipate crashes it. The fix is a
    /// `_ -> nil` arm. No `@expect` category suppresses this one by design
    /// (the catch-all arm is the fix); `@expect all` still covers it.
    HandleInfoNoCatchAll, config: Some("handleinfo-no-catch-all"), expect: None;
    /// A `PendingCall send:to:` in an actor that never sees the answer (ADR
    /// 0168 § 5): a plain `Actor`, or a `Server` with no `handleInfo:`. No
    /// `@expect` category of its own (a `handleInfo:` is the fix); `@expect
    /// all` still covers it.
    PendingCallUnanswered, config: Some("pending-call-unanswered"), expect: None;
    /// A raw message to an actor that never sees it (ADR 0172 § 6): `anActor pid
    /// send:`, or in the actor itself `Timer send:to:after:` to `self` and
    /// `monitor`. No `@expect` category of its own; `@expect all` covers it.
    RawMessageUnseen, config: Some("raw-message-unseen"), expect: None;
    /// A local annotation narrower than its right-hand side, such as
    /// `n :: Integer := opts at: #max` (BT-4719): nothing checks the claim at
    /// runtime, so it is an unchecked cast. Opt-in: dropped unless the
    /// package's `[diagnostics]` table sets `narrowing-cast` to something
    /// other than `"off"`. `beamtalk type-coverage` reports these regardless.
    /// No `@expect` category suppresses it (`@expect all` still does).
    NarrowingCast, config: Some("narrowing-cast"), expect: None;
    /// A line longer than the project's `[format] line-length` that the
    /// formatter cannot shorten (BT-6344): a comment, a string literal or an
    /// unbreakable token. On by default; `long-line = "off"` in
    /// `[diagnostics]` switches it off. No `@expect` category suppresses it
    /// (`@expect all` still does).
    LongLine, config: Some("long-line"), expect: None;
    /// A `match:` arm whose body is a bare block literal (BT-4028): the arm
    /// answers the Block as a value and never runs its statements. Skipped
    /// when every arm of the match is a block literal (an intentional
    /// block-valued match). Suppressible with `@expect match_arm_block`.
    MatchArmBlock, config: Some("match-arm-block"), expect: Some(crate::ast::ExpectCategory::MatchArmBlock);
    /// A class-side method, which runs in the caller's process (ADR 0142),
    /// directly calls an Erlang function that creates a resource tied to the
    /// calling process (ETS table, port, linked process, link, monitor,
    /// registered name, timer) or acts on the calling process itself
    /// (`self()`, the process dictionary, process flags) (BT-4302).
    /// Suppressible with `@expect class_method_process_resource`.
    ClassMethodProcessResource, config: Some("class-method-process-resource"), expect: Some(crate::ast::ExpectCategory::ClassMethodProcessResource);
    /// A block literal that reads or writes a `state:` field of its actor,
    /// probes with `hasField:`, or makes a synchronous `self` send, and is
    /// passed to `Timer`, to a send whose receiver is statically another
    /// actor, or to a class-side method that is not direct-called (ADR 0137):
    /// the write raises `actor_state_unreachable`, the read sees
    /// creation-time values, and the send can deadlock. A lint, not a
    /// guarantee.
    ActorStateAbroad, config: Some("actor-state-abroad"), expect: Some(crate::ast::ExpectCategory::ActorStateAbroad);
    /// A `String` nested inside a collection argument (`List(String)`,
    /// `Dictionary` keys or values, `Tuple(…, String, …)`, at
    /// any depth) of an inline `Erlang <mod> <fn>:` call or a `native:`
    /// `Object` `self delegate` to a stock (non-Beamtalk-owned) module
    /// (BT-4243). The FFI boundary unwraps only top-level `String`s, so the
    /// nested ones reach Erlang as tagged `{beamtalk_string, Bin}` terms and
    /// an Erlang comparison against raw binaries (`lists:member/2`,
    /// `maps:get/2`) silently misses. A hint, silent on `Dynamic` element
    /// types (ADR 0100 Rule 1). Suppressible with `@expect ffi_nested_string`.
    FfiNestedString, config: Some("ffi-nested-string"), expect: Some(crate::ast::ExpectCategory::FfiNestedString);
    /// A value that is provably a raw `Binary` (built by a Binary-only
    /// producer such as `Binary fromBytes:`) compared with `==`/`/=`/`=`
    /// against a statically-`String` value, or used as the key of a
    /// `Dictionary(String, V)` / element of a `Set(String)` (BT-4257). A
    /// String and a Binary with the same bytes are never equal, so the
    /// comparison is always false and the lookup always misses. A hint,
    /// silent on `Dynamic` types and on a declared `Binary` that may hold a
    /// String (ADR 0086). Suppressible with `@expect binary_string_compare`.
    BinaryStringCompare, config: Some("binary-string-compare"), expect: Some(crate::ast::ExpectCategory::BinaryStringCompare);
    /// A non-final cascade message on a value receiver answers an updated
    /// copy that the cascade discards (ADR 0145 § 3, BT-4512): `p withX: 5;
    /// withY: 10` sends `withY:` to `p`, not to the copy `withX:` answered.
    /// A warning, silent on `Dynamic` targets. Suppressible with
    /// `@expect cascade_drops_update`.
    CascadeDropsUpdate, config: Some("cascade-drops-update"), expect: Some(crate::ast::ExpectCategory::CascadeDropsUpdate);
    /// A non-final statement that is a plain send on a value receiver and
    /// answers an updated copy nothing uses (ADR 0145 § 3, BT-4522): the
    /// statement `p withX: 5.` leaves `p` unchanged. A warning, silent on
    /// `Dynamic` receivers. Suppressible with `@expect discarded_update`.
    DiscardedUpdate, config: Some("discarded-update"), expect: Some(crate::ast::ExpectCategory::DiscardedUpdate);
    /// ADR 0131 §6 (BT-3745): a Tier 2 block value — a block literal that
    /// writes an outer local, or a local bound to one — flows to a send that
    /// has no way to return the write (anything but a control-flow construct,
    /// an actor instance self-send or an Erlang FFI argument). An error.
    Tier2BlockNoReturnChannel, config: None, expect: None;
    /// ADR 0131 (BT-3745, BT-3913): a local-threading construct whose blocks
    /// write an outer local sits in a position that does not thread the
    /// write back (not a statement, and not an operand site a producer
    /// lowers). A permanent error for the shapes it still covers; it was
    /// named `UnmigratedLocalThreading` while the Phase 0 position check was
    /// a stopgap. Renamed in BT-4368.
    UnthreadedLocalWrite, config: None, expect: None;
    /// A codegen-internal invariant violation caught by the `ThreadedIr`
    /// verifier (ADR 0111 amendment, BT-3724). Always a *warning* whose
    /// message starts with `internal:`: it flags a compiler bug (the emitted
    /// code may be wrong), never a problem in the user's program, and never
    /// blocks a build. Not suppressible by `@expect`, not a `[diagnostics]`
    /// key — the user cannot act on it except by reporting it.
    InternalVerifier, config: None, expect: None;
    /// An opt-in codegen report hint, emitted only when
    /// `BEAMTALK_CODEGEN_DIAGNOSTICS=1` asked for it (the BT-4292
    /// dynamic-site report among them). Drivers surface exactly this
    /// category alongside `InternalVerifier`. Not a `[diagnostics]` key.
    CodegenReport, config: None, expect: None;
    /// A standalone `X >> m => ...` that cannot compile where it is written
    /// (ADR 0152, BT-5184): its target is not a class declared in this file
    /// (cross-file extension methods were removed), it names another
    /// package's class (`pkg@Foo >> m`), it targets a protocol, or it is an
    /// instance-side method on a same-file `native:` actor. An error.
    /// No `@expect` directive suppresses it, not even `@expect all` (it is
    /// an error, see [`Diagnostic::is_expect_suppressible`]), and it is not a
    /// `[diagnostics]` key: the method would otherwise silently not exist.
    MisplacedExtension, config: None, expect: None;
}

impl DiagnosticCategory {
    /// Whether the `@expect` category `expect` covers a diagnostic of this
    /// category: `@expect all` covers every one, a named category covers the
    /// category named after it ([`Self::own_expect_category`]), and
    /// `@expect type` also covers method-not-found (`Dnu`) hints and missing
    /// type-annotation (`TypeAnnotation`) warnings, so one annotation
    /// suppresses everything type-related.
    #[must_use]
    pub fn is_covered_by(self, expect: crate::ast::ExpectCategory) -> bool {
        use crate::ast::ExpectCategory;
        expect == ExpectCategory::All
            || self.own_expect_category() == Some(expect)
            || (expect == ExpectCategory::Type && matches!(self, Self::Dnu | Self::TypeAnnotation))
    }

    /// Whether an `@expect` directive (including `@expect all`) may suppress
    /// a non-error diagnostic of this category. Errors are never suppressible
    /// whatever their category; [`Diagnostic::is_expect_suppressible`] is the
    /// rule every `@expect` pass consults.
    #[must_use]
    pub fn is_expect_suppressible(self) -> bool {
        // `InternalVerifier` is emitted by codegen, after the `@expect` pass,
        // so it never meets a directive today; listing it keeps its own
        // "not suppressible by `@expect`" promise true if that ever changes.
        // (`MisplacedExtension`, BT-5184, needs no entry: it is always an
        // error, which the severity rule already covers, BT-5725.)
        !matches!(self, Self::InternalVerifier)
    }
}

/// A secondary note attached to a diagnostic.
///
/// Notes provide additional context like "variable has type V because it came
/// from `Dictionary at:ifAbsent:` at line 42". The optional span points to the
/// origin location in source code.
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct DiagnosticNote {
    /// The note message.
    pub message: EcoString,
    /// Optional source location the note refers to.
    pub span: Option<Span>,
}

/// A diagnostic message (error, warning, or hint).
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct Diagnostic {
    /// The severity of the diagnostic.
    pub severity: Severity,
    /// The error message.
    pub message: EcoString,
    /// The source location.
    pub span: Span,
    /// Optional hint for how to fix the issue.
    pub hint: Option<EcoString>,
    /// Optional semantic category for `@expect` suppression.
    pub category: Option<DiagnosticCategory>,
    /// Additional notes explaining the diagnostic (e.g., type origin tracing).
    ///
    /// Each note is a message with an optional source span pointing to the
    /// origin of the relevant type or value. Inspired by Rust's "type
    /// originated here" secondary labels.
    pub notes: Vec<DiagnosticNote>,
    /// Set when [`Self::span`] lies in a protocol's file rather than the
    /// file being compiled — see [`ProvisionOrigin`].
    #[cfg_attr(feature = "serde", serde(default))]
    pub provision: Option<ProvisionOrigin>,
    /// What the diagnostic is about, when a later pass needs to act on it
    /// without parsing [`Self::message`] — see [`DiagnosticSubject`].
    #[cfg_attr(feature = "serde", serde(default))]
    pub subject: Option<DiagnosticSubject>,
}

/// The typed subject of a diagnostic that a post-analysis pass acts on.
///
/// Passes that need to find a diagnostic (the dependency-hint enrichment, the
/// per-run alias-collision dedup) match on this instead of on message text, so
/// rewording a message cannot silently disable them.
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum DiagnosticSubject {
    /// A reference to a class that is not in scope; carries the class name.
    UnresolvedClass(EcoString),
    /// A collision between two pre-loaded (cross-file/package) type aliases.
    PreLoadedAliasCollision,
    /// A `DiagnosticCategory::Dnu` diagnostic: a receiver does not understand
    /// `selector`. The workspace's live-edit recheck (`beamtalk_recheck`)
    /// attributes a removed selector to the diagnostics it caused by this
    /// subject, never by the message text.
    UnknownSelector {
        /// The selector the receiver does not understand, as written at the
        /// send (`"foo"`, `"at:put:"`).
        selector: EcoString,
    },
    /// A `spawnWith:` or `new:` state-key diagnostic (`Type` category): an
    /// unknown key or a value that does not match the slot's declared type.
    /// Recheck attributes it to a changed field by this
    /// subject.
    StateKey {
        /// The class being spawned or made.
        class: EcoString,
        /// The state key (slot name) the diagnostic is about.
        key: EcoString,
    },
    /// A match-exhaustiveness diagnostic (`Type` category) whose verdict
    /// depends on the scrutinee's classes being leaves of the hierarchy.
    /// Recheck attributes it to a class that stopped being a leaf by this
    /// subject.
    MatchScrutinee {
        /// Every class named by the scrutinee type (union members and type
        /// arguments included), sorted and unique.
        classes: Vec<EcoString>,
    },
}

/// File identity for a diagnostic raised inside a flattened trait provision
/// (ADR 0127 §3, "Source locations").
///
/// A provision's spans are byte offsets into the *protocol's* file, but the
/// type checker sees it as part of every user class it was flattened into, so
/// the diagnostic would otherwise be reported once per user, against the
/// wrong file. Tagging it lets a reporter render it against the protocol's
/// source and collapse the per-user copies with
/// [`merge_provision_diagnostics`].
#[derive(Debug, Clone, PartialEq, Eq)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub struct ProvisionOrigin {
    /// The protocol whose file the diagnostic's span lies in.
    pub protocol: EcoString,
    /// The classes the provision was flattened into when the diagnostic
    /// arose (sorted, unique).
    pub users: Vec<EcoString>,
    /// The package `protocol` resolved in, when analysis knows it — `Some`
    /// for a `uses:` that resolved to the stdlib's own protocol (BT-3915) or
    /// to a dependency's (BT-3944); `None` for the package being compiled. A
    /// reporter renders it against that package's file rather than against a
    /// same-named protocol of another package.
    #[cfg_attr(
        feature = "serde",
        serde(default, skip_serializing_if = "Option::is_none")
    )]
    pub package: Option<EcoString>,
}

/// Prefix of the note [`Diagnostic::with_provision_origin`] attaches.
const FLATTENING_NOTE_PREFIX: &str = "while flattening into ";

/// Collapses provision diagnostics that are the same finding reached through
/// different users of one protocol (ADR 0127 §3): same protocol, span,
/// severity, message, hint and category. The first occurrence is kept and its
/// `users` (and "while flattening into A, B" note) become the union. Order of
/// first occurrence is preserved; diagnostics without a provision origin pass
/// through unchanged.
#[must_use]
pub fn merge_provision_diagnostics(
    diagnostics: impl IntoIterator<Item = Diagnostic>,
) -> Vec<Diagnostic> {
    let mut merged: Vec<Diagnostic> = Vec::new();
    for diagnostic in diagnostics {
        let Some(origin) = diagnostic.provision.as_ref() else {
            merged.push(diagnostic);
            continue;
        };
        let existing = merged.iter_mut().find(|d| {
            d.provision
                .as_ref()
                .is_some_and(|o| o.protocol == origin.protocol && o.package == origin.package)
                && d.span == diagnostic.span
                && d.severity == diagnostic.severity
                && d.message == diagnostic.message
                && d.hint == diagnostic.hint
                && d.category == diagnostic.category
        });
        match existing {
            Some(existing) => {
                let users = existing.provision.as_mut().map(|o| {
                    o.users.extend(origin.users.iter().cloned());
                    o.users.sort();
                    o.users.dedup();
                    o.users.clone()
                });
                if let Some(users) = users {
                    existing.set_flattening_note(&users);
                }
            }
            None => merged.push(diagnostic),
        }
    }
    merged
}

impl Diagnostic {
    /// Creates a new error diagnostic.
    #[must_use]
    pub fn error(message: impl Into<EcoString>, span: Span) -> Self {
        Self {
            severity: Severity::Error,
            message: message.into(),
            span,
            hint: None,
            category: None,
            notes: Vec::new(),
            provision: None,
            subject: None,
        }
    }

    /// Creates a new warning diagnostic.
    #[must_use]
    pub fn warning(message: impl Into<EcoString>, span: Span) -> Self {
        Self {
            severity: Severity::Warning,
            message: message.into(),
            span,
            hint: None,
            category: None,
            notes: Vec::new(),
            provision: None,
            subject: None,
        }
    }

    /// Creates a new hint diagnostic (informational, lower severity than warning).
    #[must_use]
    pub fn hint(message: impl Into<EcoString>, span: Span) -> Self {
        Self {
            severity: Severity::Hint,
            message: message.into(),
            span,
            hint: None,
            category: None,
            notes: Vec::new(),
            provision: None,
            subject: None,
        }
    }

    /// Creates a new lint diagnostic (style/redundancy check, suppressed during normal compile).
    #[must_use]
    pub fn lint(message: impl Into<EcoString>, span: Span) -> Self {
        Self {
            severity: Severity::Lint,
            message: message.into(),
            span,
            hint: None,
            category: Some(DiagnosticCategory::Lint),
            notes: Vec::new(),
            provision: None,
            subject: None,
        }
    }

    /// Attaches an optional hint for how to fix the issue.
    #[must_use]
    pub fn with_hint(mut self, hint: impl Into<EcoString>) -> Self {
        self.hint = Some(hint.into());
        self
    }

    /// Whether an `@expect` directive (including `@expect all`) may remove
    /// this diagnostic. The one place that rule lives: every `@expect` pass
    /// consults it.
    ///
    /// `@expect` removes warnings, hints and lints, never an error: an error
    /// stops compilation, and suppressing it would only move the failure to a
    /// codegen backstop (with a different message, on fewer surfaces) or let
    /// broken code through (BT-5725). A category can opt out further via
    /// [`DiagnosticCategory::is_expect_suppressible`].
    #[must_use]
    pub fn is_expect_suppressible(&self) -> bool {
        self.severity != Severity::Error
            && self
                .category
                .is_none_or(DiagnosticCategory::is_expect_suppressible)
    }

    /// Attaches the typed [`DiagnosticSubject`].
    #[must_use]
    pub fn with_subject(mut self, subject: DiagnosticSubject) -> Self {
        self.subject = Some(subject);
        self
    }

    /// Attaches a semantic category for `@expect` suppression.
    #[must_use]
    pub fn with_category(mut self, category: DiagnosticCategory) -> Self {
        self.category = Some(category);
        self
    }

    /// Marks this diagnostic as lying in `protocol`'s file, raised while
    /// flattening the provision into `user` (ADR 0127 §3), and attaches the
    /// "while flattening into `user`" note.
    #[must_use]
    pub fn with_provision_origin(
        mut self,
        protocol: impl Into<EcoString>,
        user: impl Into<EcoString>,
    ) -> Self {
        self.set_provision_origin(protocol, user);
        self
    }

    /// In-place form of [`Self::with_provision_origin`].
    pub fn set_provision_origin(
        &mut self,
        protocol: impl Into<EcoString>,
        user: impl Into<EcoString>,
    ) {
        let users = vec![user.into()];
        self.set_flattening_note(&users);
        self.provision = Some(ProvisionOrigin {
            protocol: protocol.into(),
            users,
            package: None,
        });
    }

    /// Replaces any existing "while flattening into …" note with one naming
    /// `users`.
    fn set_flattening_note(&mut self, users: &[EcoString]) {
        self.notes
            .retain(|n| !n.message.starts_with(FLATTENING_NOTE_PREFIX));
        self.notes.push(DiagnosticNote {
            message: format!("{FLATTENING_NOTE_PREFIX}{}", users.join(", ")).into(),
            span: None,
        });
    }

    /// Attaches a note explaining the diagnostic context.
    ///
    /// Notes provide secondary information like type origin tracing.
    #[must_use]
    pub fn with_note(mut self, message: impl Into<EcoString>, span: Option<Span>) -> Self {
        self.notes.push(DiagnosticNote {
            message: message.into(),
            span,
        });
        self
    }
}

/// Diagnostic severity level.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
pub enum Severity {
    /// An error that prevents compilation.
    Error,
    /// A warning that should be addressed.
    Warning,
    /// A style/redundancy lint check (suppressed during normal compile, shown by `beamtalk lint`).
    Lint,
    /// A hint or informational note (e.g. DNU that may be intentional).
    Hint,
}

impl Severity {
    /// Canonical lowercase string for this severity level.
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
            Severity::Lint => "lint",
            Severity::Hint => "hint",
        }
    }
}

/// Maximum nesting depth before the parser bails out.
///
/// Prevents stack overflow on deeply nested input (e.g., `(((((...)))))`,
/// `#(#(#(...)))`, `Foo(Foo(...))`, `2 ** 2 ** ...`). Each nesting level uses
/// multiple stack frames through the parser call chain, and ASAN-instrumented
/// builds (fuzzing) have larger frames. 64 is generous enough for any
/// realistic program while staying safe.
///
/// Every recursive parse path descends through [`Parser::with_nesting`],
/// which enforces this limit and, as a second line of defence, extends the
/// stack on the heap with `stacker::maybe_grow`. The lexer applies the same
/// limit to string interpolation, which it lexes recursively, and the
/// lookahead skippers for type annotations apply it to their own recursion.
pub(crate) const MAX_NESTING_DEPTH: usize = 64;

/// Maximum depth of an expression's syntax tree, and so also the maximum
/// length of one flat chain of sends (`a + b + c ...`, `a foo bar ...`,
/// `a |> f |> g ...`, `a.b.c ...`) or of a type operator chain
/// (`A & B & C ...`) (BT-5181).
///
/// A flat chain does not recurse while it is parsed, but it builds a
/// left-deep tree that every later pass (and `Drop`) walks recursively, so an
/// unbounded chain would overflow their stacks instead. A chain is capped as
/// it is built; an expression that is deep through nesting and chains
/// together is measured once complete and replaced by an error node.
///
/// 512 is far past any realistic program, and leaves the recursive passes
/// that run on the language server's 2 MiB worker threads a wide margin
/// even in debug builds (about 700 levels fit there; the
/// `deep_input_stack_safety` tests in `beamtalk-language-service` check it).
pub(crate) const MAX_EXPRESSION_DEPTH: usize = 512;

/// Stack the parser keeps free before descending one nesting level, and the
/// size of each heap segment `stacker` adds when less than that is left.
///
/// The red zone must hold one nesting level's whole frame chain (a dozen
/// frames between two guarded entry points, large in debug builds); the
/// segment is kept modest because `MAX_NESTING_DEPTH` caps how many are ever
/// needed and a large one would cause OOM under `AddressSanitizer`.
const STACK_RED_ZONE: usize = 128 * 1024;
const STACK_SEGMENT: usize = 1024 * 1024;

/// How far [`Parser::close_bracket_group`] and [`Parser::balanced_group_len`]
/// look for the closer of a broken group.
/// A scan that finds none is made again for the next broken group, so without a
/// limit a file full of them takes time quadratic in its length.
const MAX_CLOSER_SCAN_TOKENS: usize = 4096;

/// What [`Parser::scan_group`] found.
struct GroupScan {
    /// The number of tokens up to the end of the group, or of the scan.
    tokens: usize,
    /// Whether the end is the group's closer.
    closed: bool,
}

/// The tokens that close a group.
const CLOSERS: [TokenKind; 4] = [
    TokenKind::RightParen,
    TokenKind::RightBracket,
    TokenKind::RightBrace,
    TokenKind::GtGt,
];

/// The index in [`CLOSERS`] of the closer of a group that `opener` opens.
fn closer_index(opener: &TokenKind) -> usize {
    match opener {
        TokenKind::LeftParen | TokenKind::ListOpen => 0,
        TokenKind::LeftBracket | TokenKind::ArrayOpen => 1,
        TokenKind::LeftBrace | TokenKind::MapOpen => 2,
        _ => 3,
    }
}

/// Whether a token of `kind` can end an operand, so a `<<` after it
/// is infix rather than opening a construction.
fn ends_operand(kind: &TokenKind) -> bool {
    kind.is_closing_bracket()
        || matches!(
            kind,
            TokenKind::Identifier(_)
                | TokenKind::Integer(_)
                | TokenKind::Float(_)
                | TokenKind::String(_)
                | TokenKind::Symbol(_)
                | TokenKind::Character(_)
                | TokenKind::StringEnd(_)
                | TokenKind::GtGt
        )
}

/// What a [`Parser`]'s tokens hold.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ParserInput {
    /// Source file text.
    Module,
    /// One method definition ([`parse_method`]): no member follows it, so
    /// every comment after its body is its own.
    Method,
}

/// Where a type is written, which decides what may follow it.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum TypeContext {
    /// Where the text goes on after the type, or inside brackets.
    Annotation,
    /// Where the type may end a declaration (a type alias, a `state:` field, a
    /// protocol signature): a `(` in column 0 starts a statement.
    DeclarationEnd,
}

/// The parser state.
pub(super) struct Parser {
    /// The tokens being parsed.
    pub(super) tokens: Vec<Token>,
    /// Current token index.
    pub(super) current: usize,
    /// Accumulated diagnostics.
    pub(super) diagnostics: Vec<Diagnostic>,
    /// The last consumed token that waits for something after it (one of
    /// [`expects_following_expression`], `(` or `=>`), with the index of the token
    /// after it. [`Self::advance`] records it, because it takes the token's kind.
    pub(super) waiting: Option<(usize, TokenKind)>,
    /// How many blocks and `match:` groups are open around the current token.
    /// A `]` ends the innermost one, so an expression that is missing before it
    /// must not take it for itself (BT-7098).
    pub(super) open_bracket_groups: usize,
    /// The index of the token that starts the map key being parsed. `Integer =>`
    /// there is an entry of the map, not the header of the next method.
    pub(super) map_key_at: Option<usize>,
    /// Where the pattern being parsed stands (BT-7319).
    pattern_position: patterns::PatternPosition,
    /// Whether the parser is currently inside a method body.
    pub(super) in_method_body: bool,
    /// The selector of the method whose body is currently being parsed.
    ///
    /// Set while inside a method body so that a bare `@primitive` (no explicit
    /// selector string) can infer its selector from the enclosing method.
    /// `None` outside method bodies.
    pub(super) current_method_selector: Option<EcoString>,
    /// Whether the parser is currently inside a class body.
    /// Used to detect trailing expressions via indentation.
    pub(super) in_class_body: bool,
    /// What the type being parsed belongs to (BT-7145).
    pub(super) type_context: TypeContext,
    /// What the whole input is.
    input: ParserInput,
    /// Whether the parser is currently inside a `Protocol define:` body, where
    /// a declaration-level `@expect` (BT-3671) also ends the previous provided
    /// method's body. Distinct from `in_class_body`, which gates other
    /// class-member-only behaviour.
    pub(super) in_protocol_body: bool,
    /// The indentation column of the method definition currently being
    /// parsed's own header token (the selector, or a leading `sealed`/
    /// `internal`/`class` modifier) — `None` outside a method body.
    ///
    /// A class member declaration boundary (a fresh state/method/`@expect`
    /// terminating the current method's body) sits at *this* column, not a
    /// hardcoded `2`: a canonically-nested method has its header at col 2,
    /// but `ParsedMethodSource`'s synthetic-wrap strategy
    /// (`METHOD_SCOPE_PREFIX` followed by the bare method text)
    /// puts the header at col 0, so its body's own statements sit at col 2 —
    /// indistinguishable from a *canonical* declaration boundary if that
    /// were hardcoded. Set in `parse_method_definition` from the
    /// header's own first token, before any doc-comment/modifier tokens are
    /// consumed, and restored on return so nesting (a class body found
    /// inside a method body's own class definition) can't leak a stale
    /// value to the outer method.
    pub(super) current_method_header_indent: Option<usize>,
    /// The indentation of the line a protocol method signature starts on, while
    /// that signature is parsed (BT-6372). A keyword part on a later line that
    /// is indented deeper continues the signature (the form `fmt` writes for a
    /// signature over the line length); one at that indentation starts the next
    /// signature.
    pub(super) protocol_signature_indent: Option<usize>,
    /// Current expression nesting depth (guards against stack overflow).
    nesting_depth: usize,
    /// The depths of the expression trees answered by the nesting levels
    /// open around the parser, so each level's depth bound walks only the
    /// nodes it built itself ([`Self::bound_expression_depth`], BT-5237).
    expression_depths: DepthLedger<Expression>,
    /// [`Self::expression_depths`] for type annotations
    /// ([`Self::bound_type_depth`]).
    type_depths: DepthLedger<TypeAnnotation>,
    /// Current recursion depth of the type-annotation lookahead skippers,
    /// which take `&self` (see `skip_type_operand`).
    pub(super) lookahead_depth: std::cell::Cell<usize>,
    /// The answers of the lookaheads so far ([`Self::remembered`]).
    lookaheads: LookaheadMemo,
    /// Where the brackets of [`Self::tokens`] close, once a lookahead asked
    /// ([`Self::brackets`]).
    brackets: std::cell::OnceCell<BracketTable>,
    /// How many tokens the parser has looked at or consumed, so tests can hold
    /// it to a constant number per token (BT-7257).
    #[cfg(test)]
    steps: std::cell::Cell<usize>,
    /// Indices of tokens whose leading trivia contains at least one `DocComment`.
    ///
    /// Pre-scanned in `Parser::new`. Entries are removed as doc comments are
    /// successfully attached to declarations or warned about during
    /// `collect_doc_comment`. Any indices remaining after `parse_module`
    /// represent doc comments before non-declaration tokens, and a warning is
    /// emitted for each.
    unattached_doc_comment_indices: HashSet<usize>,
    /// Result of the most recent `collect_doc_comment()` call: the token
    /// index it ran on, paired with the positions (within *that* token's
    /// `leading_trivia()`) of the `///` lines that ended up in the returned
    /// doc comment (the last consecutive block immediately before the
    /// token).
    ///
    /// A single token's leading trivia can contain *more than one*
    /// blank-line-separated `///` block — e.g. a class's doc comment
    /// followed by a blank line, then a `type` alias's own doc comment,
    /// then the alias declaration itself. `collect_doc_comment()` only ever
    /// returns the last block; earlier blocks are discarded from `lines` but
    /// must not vanish from the source entirely. `collect_comment_attachment()`
    /// — always called immediately after, on the same token (see its own
    /// doc comment) — consults this to tell "already captured as the doc
    /// comment" apart from "an earlier orphaned block that must round-trip
    /// as a plain comment instead".
    ///
    /// `None`, or a stale entry for a different token index, means
    /// `collect_doc_comment()` was not just called for the current token
    /// (e.g. leading trivia before a non-declaration expression) — in that
    /// case every `///` line in the current token's leading trivia is
    /// treated as unattached and preserved as a plain comment, matching the
    /// pre-existing fallback behavior.
    attached_doc_comment_positions: Option<(usize, HashSet<usize>)>,
    /// The sends written after a `|>` so far, each with the comments written
    /// before its `|>` (ADR 0145). A method definition takes the entries its
    /// body added (`parse_method_definition`); the module takes the rest.
    pub(super) pipeline_sends: Vec<(Span, CommentAttachment)>,
    /// The comments inside collection literals so far, keyed by the literal's
    /// span (BT-3983). Taken by the owning definition like `pipeline_sends`.
    pub(super) literal_comments: Vec<(Span, crate::ast::LiteralCommentSlots)>,
    /// The source spelling of every number literal so far, keyed by its
    /// token's span (BT-5183), so the formatter can print `16rFF` rather
    /// than `255`. Taken by the owning definition like `literal_comments`.
    pub(super) number_spellings: Vec<(Span, EcoString)>,
    /// The comments written in the gaps between an expression's tokens so
    /// far (BT-5183), each with its anchor offset and slot. Taken by the
    /// owning definition like `literal_comments`.
    pub(super) gap_comments: Vec<(u32, crate::ast::GapSlot, crate::ast::GapComments)>,
}

/// Warns once on every string literal the lexer read over a source line
/// that starts a top-level definition ([`Token::spans_definition_line`]).
/// Such a string is valid (BT-5726), but it is also what a missing closing
/// `"` before a class looks like when later quotes happen to pair up, so it
/// is never silent. The message quotes the first such line of the
/// literal's text.
fn warn_strings_holding_definition_lines(tokens: &[Token], diagnostics: &mut Vec<Diagnostic>) {
    for token in tokens.iter().filter(|t| t.spans_definition_line()) {
        let line = match token.kind() {
            TokenKind::String(content) | TokenKind::StringStart(content) => content
                .split('\n')
                .skip(1)
                .find(|line| super::lexer::is_definition_header(line)),
            _ => continue,
        };
        let message = match line {
            Some(line) => format!(
                "string literal runs over a line that starts a definition \
                 (`{}`); if a closing \" is missing before it, add one",
                line.trim_end()
            ),
            None => "string literal runs over a line that starts a definition; \
                     if a closing \" is missing before it, add one"
                .to_string(),
        };
        diagnostics.push(Diagnostic::warning(message, token.span()));
    }
}

/// The [`Comment`] one trivia item holds, with its delimiters stripped
/// (`// `, `/// `), or `None` for whitespace. `span` is the span
/// recorded on the comment (its token's). A line comment whose text is glued
/// to its `//` ([`crate::ast::comment_body_is_glued`]: `//// banner`, `//!`)
/// keeps that text whole and is marked [`Comment::glued`] (BT-5726).
pub(super) fn comment_from_trivia(trivia: &Trivia, span: Span) -> Option<Comment> {
    match trivia {
        Trivia::Whitespace(_) => None,
        Trivia::LineComment(text) => {
            let s = text.as_str();
            let body = s.strip_prefix("//").unwrap_or(s);
            if crate::ast::comment_body_is_glued(body) {
                let mut comment = Comment::line(body, span);
                comment.glued = true;
                return Some(comment);
            }
            Some(Comment::line(body.strip_prefix(' ').unwrap_or(body), span))
        }
        Trivia::DocComment(text) => {
            let s = text.as_str();
            let content = s
                .strip_prefix("/// ")
                .unwrap_or_else(|| s.strip_prefix("///").unwrap_or(s));
            Some(Comment::doc(content, span))
        }
    }
}

impl Parser {
    /// Creates a new parser for the given tokens.
    fn new(tokens: Vec<Token>) -> Self {
        // Pre-scan: record indices of tokens that have DocComment trivia.
        // These are tracked so that doc comments never visited by
        // `collect_doc_comment` (e.g. before non-declaration expressions)
        // can still be warned about after parsing completes.
        let unattached_doc_comment_indices = tokens
            .iter()
            .enumerate()
            .filter(|(_, t)| t.leading_trivia().iter().any(Trivia::is_doc_comment))
            .map(|(i, _)| i)
            .collect();
        Self {
            tokens,
            current: 0,
            diagnostics: Vec::new(),
            waiting: None,
            open_bracket_groups: 0,
            map_key_at: None,
            pattern_position: patterns::PatternPosition::Arm,
            in_method_body: false,
            current_method_selector: None,
            in_class_body: false,
            type_context: TypeContext::Annotation,
            input: ParserInput::Module,
            in_protocol_body: false,
            current_method_header_indent: None,
            protocol_signature_indent: None,
            nesting_depth: 0,
            expression_depths: DepthLedger::default(),
            type_depths: DepthLedger::default(),
            lookahead_depth: std::cell::Cell::new(0),
            lookaheads: LookaheadMemo::default(),
            brackets: std::cell::OnceCell::new(),
            #[cfg(test)]
            steps: std::cell::Cell::new(0),
            unattached_doc_comment_indices,
            attached_doc_comment_positions: None,
            pipeline_sends: Vec::new(),
            literal_comments: Vec::new(),
            number_spellings: Vec::new(),
            gap_comments: Vec::new(),
        }
    }

    // ========================================================================
    // Token Management
    // ========================================================================

    /// Returns the current token.
    pub(super) fn current_token(&self) -> &Token {
        if self.current < self.tokens.len() {
            &self.tokens[self.current]
        } else {
            // If we've advanced past the end of the token stream, fall back to the last token
            // (which should be EOF in well-formed input) rather than panicking.
            self.tokens
                .last()
                .expect("Parser has no tokens; expected at least an EOF token")
        }
    }

    /// Returns the current token kind.
    pub(super) fn current_kind(&self) -> &TokenKind {
        self.current_token().kind()
    }

    /// Peeks at the next token without consuming.
    pub(super) fn peek(&self) -> Option<&Token> {
        self.tokens.get(self.current + 1)
    }

    /// Peeks at the next token kind.
    pub(super) fn peek_kind(&self) -> Option<&TokenKind> {
        self.peek().map(Token::kind)
    }

    /// Checks if we're at the end of input.
    pub(super) fn is_at_end(&self) -> bool {
        matches!(self.current_kind(), TokenKind::Eof)
    }

    /// Advances to the next token and returns the previous one.
    ///
    /// Uses [`Token::take_kind`] to move the kind out without cloning trivia
    /// vecs. The token remaining in the vec retains its span and trivia for
    /// post-advance lookups (e.g., `collect_trailing_comment`) but its kind
    /// becomes `Eof`.
    pub(super) fn advance(&mut self) -> Token {
        self.count_step();
        if self.is_at_end() {
            // At end of input — return the current Eof token.
            // We cannot look back at tokens[current-1] because take_kind()
            // already replaced its kind with Eof on the prior advance.
            let idx = self.current.min(self.tokens.len() - 1);
            Token::new(TokenKind::Eof, self.tokens[idx].span())
        } else {
            let idx = self.current;
            self.current += 1;
            let kind = self.tokens[idx].take_kind();
            if expects_following_expression(&kind)
                || matches!(kind, TokenKind::LeftParen | TokenKind::FatArrow)
            {
                self.waiting = Some((self.current, kind.clone()));
            }
            Token::new(kind, self.tokens[idx].span())
        }
    }

    /// Checks if the current token matches the given kind.
    pub(super) fn check(&self, kind: &TokenKind) -> bool {
        if self.is_at_end() {
            return false;
        }
        std::mem::discriminant(self.current_kind()) == std::mem::discriminant(kind)
    }

    /// Consumes the current token if it matches the given kind.
    pub(super) fn match_token(&mut self, kind: &TokenKind) -> bool {
        if self.check(kind) {
            self.advance();
            true
        } else {
            false
        }
    }

    /// Expects the current token to match the given kind, advancing if it does.
    ///
    /// If the token doesn't match, reports an error and returns `None`.
    pub(super) fn expect(&mut self, kind: &TokenKind, message: &str) -> Option<Token> {
        if self.check(kind) {
            Some(self.advance())
        } else {
            let span = self.current_token().span();
            self.diagnostics.push(Diagnostic::error(message, span));
            None
        }
    }

    // ========================================================================
    // Error Handling & Recovery
    // ========================================================================

    /// Extracts a doc comment from the current token's leading trivia.
    ///
    /// Collects consecutive `///` lines immediately preceding the token,
    /// strips the `/// ` or `///` prefix, and joins them with newlines.
    /// A regular comment (`//`) or blank line between doc lines resets
    /// the collection, so only the last consecutive block of `///` lines
    /// is returned.
    ///
    /// A single leading-trivia run can contain more than one blank-line- or
    /// comment-separated `///` block (e.g. a class's doc comment, a blank
    /// line, then a `type` alias's own doc comment immediately before the
    /// alias token). Only the *last* block ever attaches to this
    /// declaration; earlier blocks are not this declaration's doc comment.
    /// This method records (via `attached_doc_comment_positions`) exactly
    /// which trivia positions made it into the returned block, so
    /// [`Self::collect_comment_attachment`] — always called immediately
    /// after, on the same token — can preserve any earlier block as a plain
    /// comment instead of silently dropping it when the source is
    /// reformatted.
    ///
    /// A [`Severity::Warning`] diagnostic is emitted whenever an earlier
    /// block broke away (`had_unattached`), with wording that depends on
    /// whether *this* declaration's own doc comment still attached:
    ///
    /// * If this declaration itself ends up with no doc comment at all (the
    ///   returned block is empty) because its own directly-adjacent `///`
    ///   lines were the ones broken away, the warning says so directly.
    /// * If this declaration's own adjacent block still attaches cleanly,
    ///   the *earlier* block is the orphan: it didn't attach to anything and
    ///   [`Self::collect_comment_attachment`] preserves it only as an inert
    ///   plain comment, never documentation again. Left unflagged, this is a
    ///   silent-orphan trap — see BT-3503 — so it warns too, with different
    ///   wording that doesn't claim *this* declaration is undocumented.
    pub(super) fn collect_doc_comment(&mut self) -> Option<String> {
        // Clone leading trivia to release the shared borrow of `self` so we
        // can push to `self.diagnostics` inside the loop.
        let leading_trivia = self.current_token().leading_trivia().to_vec();
        let current_span = self.current_token().span();
        let current_idx = self.current;

        let mut lines: Vec<String> = Vec::new();
        let mut block_positions: Vec<usize> = Vec::new();
        let mut had_unattached = false;

        for (pos, trivia) in leading_trivia.iter().enumerate() {
            match trivia {
                super::Trivia::DocComment(text) => {
                    let text = text.as_str();
                    // Strip `/// ` (with space) or `///` prefix
                    let stripped = text
                        .strip_prefix("/// ")
                        .unwrap_or_else(|| text.strip_prefix("///").unwrap_or(text));
                    lines.push(stripped.to_string());
                    block_positions.push(pos);
                }
                super::Trivia::Whitespace(ws) => {
                    // A blank line (>1 newline) breaks consecutive doc comments
                    if ws.chars().filter(|&c| c == '\n').count() > 1 {
                        if !lines.is_empty() {
                            had_unattached = true;
                        }
                        lines.clear();
                        block_positions.clear();
                    }
                }
                super::Trivia::LineComment(_) => {
                    // A non-doc-comment (e.g. `//`) resets collection
                    if !lines.is_empty() {
                        had_unattached = true;
                    }
                    lines.clear();
                    block_positions.clear();
                }
            }
        }

        self.attached_doc_comment_positions =
            Some((current_idx, block_positions.into_iter().collect()));

        if had_unattached {
            if lines.is_empty() {
                self.diagnostics.push(
                    Diagnostic::warning(
                        "doc comment not attached to any declaration \
                         (blank line or // comment breaks attachment)",
                        current_span,
                    )
                    .with_category(DiagnosticCategory::Lint),
                );
            } else {
                // This declaration's own `///` block attached fine, but an
                // *earlier* block in the same leading trivia broke away (via
                // a blank line or a `// comment`) and attached to nothing.
                // `collect_comment_attachment` preserves it as an inert
                // plain comment rather than dropping it, so it doesn't
                // vanish from the source — but it also never becomes
                // documentation for anything again. This is the silent-orphan
                // case: a doc-comment-shaped block separated from its
                // probably-intended declaration only by another declaration
                // that has its own doc comment, with no blank line to make
                // the drop look deliberate. See BT-3503.
                self.diagnostics.push(
                    Diagnostic::warning(
                        "doc comment above this declaration's own doc comment \
                         is orphaned: it did not attach to any declaration \
                         (a blank line or // comment separates it from this \
                         declaration's own doc comment) and was likely \
                         intended to document a different declaration",
                        current_span,
                    )
                    .with_category(DiagnosticCategory::Lint),
                );
            }
        }

        if had_unattached || !lines.is_empty() {
            // This token's doc-comment trivia have been fully handled — either
            // warned about above, or successfully attached below — so remove
            // it from the pre-scan set to prevent the post-parse sweep from
            // emitting a second, differently-worded warning for it.
            self.unattached_doc_comment_indices.remove(&current_idx);
        }

        if lines.is_empty() {
            None
        } else {
            Some(lines.join("\n"))
        }
    }

    /// Extracts regular (non-doc) comments from the current token's leading trivia.
    ///
    /// Collects `//` line comments into
    /// [`CommentAttachment::leading`].  `///` doc comments are intentionally
    /// **skipped** — they are handled by [`collect_doc_comment`] and must not
    /// be duplicated here.  Call this *after* [`collect_doc_comment`] so both
    /// functions operate on the same trivia snapshot before any token is
    /// consumed.
    ///
    /// # Ordering dependency
    ///
    /// `collect_doc_comment()` must run first, then `collect_comment_attachment()`
    /// on the same leading trivia.  Neither method consumes any tokens, so the
    /// current token is the same for both calls.
    pub(super) fn collect_comment_attachment(&self) -> CommentAttachment {
        let token_span = self.current_token().span();
        // Blank line before the *entire* leading block (before any leading
        // comment, or before the node itself when it has none) — distinct
        // from `saw_blank_line` below, which tracks blank lines *between*
        // consecutive leading comments.
        let leading_blank_line = self.current_token().has_blank_line_before_first_comment();
        let mut leading = Vec::new();
        // Tracks blank lines *between* consecutive leading comments
        // as the loop below walks the trivia. Its value when the loop ends
        // additionally doubles as "is there a blank line after the very last
        // leading comment, before whatever follows" — see
        // `blank_line_after_comments` below, which reads it in that final
        // state. An already-attached `///` doc-comment trivia item (handled
        // in the `DocComment` arm) does not reset this flag, so a blank line
        // detected right after the last non-doc-comment leading comment
        // survives untouched through any attached doc-comment trivia that
        // follows, correctly describing the gap before that doc comment too.
        let mut saw_blank_line = false;
        // Positions (within this token's leading trivia) already captured by
        // the immediately-preceding `collect_doc_comment()` call, if any —
        // see `attached_doc_comment_positions` for why this is positional
        // rather than a single per-token flag.
        let attached_positions = self
            .attached_doc_comment_positions
            .as_ref()
            .filter(|(idx, _)| *idx == self.current)
            .map(|(_, positions)| positions);
        for (pos, trivia) in self.current_token().leading_trivia().iter().enumerate() {
            match trivia {
                super::Trivia::LineComment(_) => {
                    if let Some(mut comment) = comment_from_trivia(trivia, token_span) {
                        comment.preceding_blank_line = saw_blank_line;
                        leading.push(comment);
                    }
                    saw_blank_line = false;
                }
                super::Trivia::Whitespace(ws) => {
                    // Detect blank lines (2+ newlines) in whitespace between comments
                    if ws.chars().filter(|&c| c == '\n').count() > 1 {
                        saw_blank_line = true;
                    }
                }
                // DocComment is normally handled by collect_doc_comment for
                // declarations.  When a `///` line wasn't part of the block
                // collect_doc_comment() just attached to this declaration —
                // either because it wasn't consumed at all (e.g. before
                // module-level expressions) or because it belongs to an
                // earlier, blank-line-separated block in the same leading
                // trivia — preserve it as a `Comment::doc` leading
                // comment (renders back as `///`, not `//`) so the formatter
                // doesn't drop or mangle it.
                super::Trivia::DocComment(_) => {
                    let already_attached =
                        attached_positions.is_some_and(|positions| positions.contains(&pos));
                    if !already_attached
                        && let Some(mut comment) = comment_from_trivia(trivia, token_span)
                    {
                        comment.preceding_blank_line = saw_blank_line;
                        leading.push(comment);
                        saw_blank_line = false;
                    }
                }
            }
        }
        // A blank line after the *last* leading comment (before the
        // declaration's own doc comment, or the declaration itself when it
        // has none) — meaningless without a leading comment to have a gap
        // after, hence gated on `leading` being non-empty.
        let blank_line_after_comments = !leading.is_empty() && saw_blank_line;
        CommentAttachment {
            leading,
            trailing: None,
            leading_blank_line,
            blank_line_after_comments,
        }
    }

    /// The comments in the gap before the token at `idx` (BT-5183): the
    /// previous token's trailing trivia (comments on its line) and this
    /// token's leading trivia (comments on their own lines).
    ///
    /// Only for gaps inside an expression, which no statement- or
    /// declaration-level collector reads: each token's trailing trivia is
    /// read by whichever construct follows it, so a gap is collected once.
    fn gap_before(&self, idx: usize) -> crate::ast::GapComments {
        let mut gap = crate::ast::GapComments::default();
        if let Some(prev) = idx.checked_sub(1).and_then(|i| self.tokens.get(i)) {
            gap.same_line.extend(
                prev.trailing_trivia()
                    .iter()
                    .filter_map(|t| comment_from_trivia(t, prev.span())),
            );
        }
        if let Some(token) = self.tokens.get(idx) {
            // A blank line before an own-line comment is kept (as
            // `collect_comment_attachment` keeps it for statements).
            let mut saw_blank_line = false;
            for trivia in token.leading_trivia() {
                if let Trivia::Whitespace(ws) = trivia {
                    saw_blank_line |= ws.chars().filter(|&c| c == '\n').count() > 1;
                } else if let Some(mut comment) = comment_from_trivia(trivia, token.span()) {
                    comment.preceding_blank_line = saw_blank_line;
                    saw_blank_line = false;
                    gap.own_line.push(comment);
                }
            }
        }
        gap
    }

    /// The comments in the gap before the current token.
    pub(super) fn gap_before_current(&self) -> crate::ast::GapComments {
        self.gap_before(self.current)
    }

    /// The comments on both sides of the current token: the gap before it
    /// and the gap after it (for a `;` or a binary operator, whose comments
    /// are printed together before the token after it).
    pub(super) fn gaps_around_current(&self) -> crate::ast::GapComments {
        let mut gap = self.gap_before(self.current);
        gap.extend(self.gap_before(self.current + 1));
        gap
    }

    /// Files the comments of one gap on the parser; the owning definition
    /// takes them (BT-5183). An empty gap is skipped.
    pub(super) fn record_gap(
        &mut self,
        anchor: u32,
        slot: crate::ast::GapSlot,
        gap: crate::ast::GapComments,
    ) {
        if !gap.is_empty() {
            self.gap_comments.push((anchor, slot, gap));
        }
    }

    /// Collects a trailing end-of-line comment from the last consumed token's trailing trivia.
    ///
    /// After parsing a complete expression, call this to check whether there is a
    /// `// comment` on the same source line as the expression's last token.  The
    /// lexer places same-line trailing comments in [`Token::trailing_trivia`], so
    /// checking the previously-consumed token is sufficient — no look-ahead needed.
    ///
    /// `//` line comments and `///` comments are considered (a `///` after
    /// code on its line is an end-of-line comment, BT-5183).
    pub(super) fn collect_trailing_comment(&self) -> Option<Comment> {
        if self.current == 0 {
            return None;
        }
        self.collect_trailing_comment_at(self.current - 1)
    }

    /// Collects a trailing end-of-line comment from the trailing trivia of a
    /// specific, already-consumed token (`token_idx < self.current`).
    ///
    /// Use this instead of [`Self::collect_trailing_comment`] when one or more
    /// tokens have been consumed *after* the line whose trailing comment you
    /// want to check — e.g. a class header's `handleScope: #symbol` clause
    /// can follow the header on its own line, in which case
    /// `current - 1` would point at the `#symbol` token rather than the
    /// header line's last token.
    pub(super) fn collect_trailing_comment_at(&self, token_idx: usize) -> Option<Comment> {
        assert!(
            token_idx < self.current && token_idx < self.tokens.len(),
            "collect_trailing_comment_at: token_idx {token_idx} must be < current ({}) and < tokens.len() ({})",
            self.current,
            self.tokens.len()
        );
        let last_token = &self.tokens[token_idx];
        // `//` and `///` end-of-line comments (a trailing `///` after code is
        // an end-of-line comment, BT-5183).
        last_token
            .trailing_trivia()
            .iter()
            .find(|t| {
                matches!(
                    t,
                    super::Trivia::LineComment(_) | super::Trivia::DocComment(_)
                )
            })
            .and_then(|t| comment_from_trivia(t, last_token.span()))
    }

    /// Reports an error at the current token.
    pub(super) fn error(&mut self, message: impl Into<EcoString>) {
        let span = self.current_token().span();
        self.diagnostics.push(Diagnostic::error(message, span));
    }

    /// Gives `last`, the statement a just-consumed `.` or `!` ended, the
    /// end-of-line comment written after the terminator (`w bar!  // c`). The statement's own
    /// trailing comment was read before the terminator, from the token before
    /// it, so it holds no comment the terminator carries (BT-6302, BT-7059).
    pub(super) fn take_terminator_comment(&self, last: Option<&mut ExpressionStatement>) {
        if let Some(stmt) = last
            && stmt.comments.trailing.is_none()
        {
            stmt.comments.trailing = self.collect_trailing_comment();
        }
    }

    /// Applies a `!` statement terminator to the statement it ends, `last`
    /// (the one rule for every statement list: module, method body, block).
    ///
    /// The statement's send becomes a cast only when the statement is a
    /// plain `MessageSend`. Anything else, including a pipeline (ADR 0145:
    /// a pipeline cannot end in `!`, just as a cascade cannot), gets the
    /// "cast in expression" error.
    pub(super) fn apply_cast_terminator(&mut self, last: Option<&mut Expression>) {
        match last {
            Some(expr) if self.is_pipeline_send(expr) => {
                let span = expr.span();
                self.diagnostics
                    .push(Self::cast_in_expression_diagnostic(span).with_hint(
                        "bind the pipeline's result to a local, then cast to it on the next line",
                    ));
            }
            Some(Expression::MessageSend { is_cast, .. }) => *is_cast = true,
            Some(last) => {
                let span = last.span();
                self.diagnostics
                    .push(Self::cast_in_expression_diagnostic(span));
            }
            None => {}
        }
    }

    /// `true` if `expr` is a send written with `|>`, or one whose receiver
    /// chain (not looking inside parentheses) reaches such a send: the whole
    /// of `x |> foo bar` or `x |> size + 1` is a pipeline, while
    /// `(x |> foo) bar` is an ordinary send.
    fn is_pipeline_send(&self, expr: &Expression) -> bool {
        let mut current = expr;
        while let Expression::MessageSend { receiver, span, .. } = current {
            if self.pipeline_sends.iter().any(|(sent, _)| sent == span) {
                return true;
            }
            current = receiver;
        }
        false
    }

    /// The "cast in expression" error for `!` after a statement that is not a
    /// plain `MessageSend`.
    pub(super) fn cast_in_expression_diagnostic(span: Span) -> Diagnostic {
        Diagnostic::error(
            "Cast (!) has no return value and cannot be used in an expression. Use . for a synchronous call.",
            span,
        )
    }

    /// Runs `body` one nesting level deeper, or `too_deep` (after reporting
    /// the "nesting is too deep" diagnostic at `span`) once the level would
    /// exceed [`MAX_NESTING_DEPTH`].
    ///
    /// Every recursive parse path goes through here — expressions, collection
    /// literals, right-associative operators, type annotations and patterns —
    /// so no input can recurse more than [`MAX_NESTING_DEPTH`] levels, and the
    /// stack is extended on the heap when less than [`STACK_RED_ZONE`] is
    /// left (BT-5181).
    pub(super) fn with_nesting<T>(
        &mut self,
        span: Span,
        too_deep: impl FnOnce(&mut Self) -> T,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        stacker::maybe_grow(STACK_RED_ZONE, STACK_SEGMENT, || {
            if self.nesting_depth >= MAX_NESTING_DEPTH {
                self.report_too_deep(span);
                return too_deep(self);
            }
            self.nesting_depth += 1;
            let result = body(self);
            self.nesting_depth -= 1;
            result
        })
    }

    /// [`Self::with_nesting`] for a parse path that answers an
    /// [`Expression`]: past the limit it answers an error node, and the
    /// answer is held to [`MAX_EXPRESSION_DEPTH`] ([`Self::bounded_expression_level`]).
    pub(super) fn with_expression_nesting(
        &mut self,
        span: Span,
        body: impl FnOnce(&mut Self) -> Expression,
    ) -> Expression {
        self.with_nesting(
            span,
            |_| Self::nesting_error(span),
            |p| p.bounded_expression_level(body),
        )
    }

    /// [`Self::with_expression_nesting`] for a bracketed construct starting at
    /// the current token: past the limit the whole construct, up to its
    /// matching closer, is skipped, so its contents are not reparsed (and
    /// reported again) as the enclosing construct's elements.
    pub(super) fn with_bracketed_nesting(
        &mut self,
        body: impl FnOnce(&mut Self) -> Expression,
    ) -> Expression {
        let start = self.current_token().span();
        self.with_nesting(
            start,
            |p| {
                let end = p.skip_bracketed_group();
                Self::nesting_error(start.merge(end))
            },
            |p| p.bounded_expression_level(body),
        )
    }

    /// Reports the "nesting is too deep" diagnostic at `span`.
    fn report_too_deep(&mut self, span: Span) {
        self.diagnostics.push(Diagnostic::error(
            format!("Expression nesting is too deep (maximum {MAX_NESTING_DEPTH} levels)"),
            span,
        ));
    }

    /// Whether parsing the body of a group opened just now would exceed
    /// [`MAX_NESTING_DEPTH`]: the body's [`Self::parse_expression`] would
    /// report "nesting is too deep" without consuming anything.
    pub(super) fn group_body_too_deep(&self) -> bool {
        self.nesting_depth >= MAX_NESTING_DEPTH
    }

    /// The body of the parenthesised expression or block that `opener` (just
    /// consumed) opened, when it is too deep to parse
    /// ([`Self::group_body_too_deep`]): reports it once and skips it up to,
    /// not including, the group's own closer, which the caller then expects
    /// as usual. Answers an error node for the body.
    ///
    /// Without the skip every closer left over is reported again ("Expected
    /// ')'", "found )"): about one diagnostic per level, each rendered with
    /// the whole line, quadratic in the depth (BT-5779).
    pub(super) fn skip_too_deep_group_body(&mut self, opener: TokenKind) -> Expression {
        let start = self.current_token().span();
        self.report_too_deep(start);
        let end = self.skip_group_tokens(vec![opener], true);
        Self::nesting_error(start.merge(end))
    }

    fn nesting_error(span: Span) -> Expression {
        Expression::Error {
            message: "Expression nesting too deep".into(),
            span,
        }
    }

    /// Consumes the bracketed group opening at the current token (a
    /// [`TokenKind::is_opening_bracket`] token, or the `<<` of a binary
    /// construction), up to its matching closer, without recursion. Answers
    /// the span of the last token consumed. Consumes just the current token
    /// when it opens no group.
    ///
    /// Closers are matched against a stack of the openers seen: a closer
    /// that matches no open group is skipped over, and one that matches an
    /// outer group closes the inner ones left open. Inside the group `<<`
    /// opens a construction only in operand position and `>>` closes one
    /// only when a construction is open, so infix `<<` and `Foo >> #bar`
    /// do not unbalance the count. The scan stops early, leaving the token,
    /// at a line that starts a method definition, which no group spans.
    pub(super) fn skip_bracketed_group(&mut self) -> Span {
        self.skip_group_tokens(Vec::new(), false)
    }

    /// Consumes the tokens [`Self::scan_group`] answers. Answers the span of
    /// the last one (the current token's, when there is none).
    fn skip_group_tokens(&mut self, open: Vec<TokenKind>, stop_at_outer_closer: bool) -> Span {
        let mut last = self.current_token().span();
        for _ in 0..self
            .scan_group(open, stop_at_outer_closer, usize::MAX)
            .tokens
        {
            last = self.advance().span();
        }
        last
    }

    /// The scan behind [`Self::skip_bracketed_group`], from the current token
    /// and inside the groups already `open`: how many tokens there are up to the
    /// end of the outermost group, but no more than `limit`. With
    /// `stop_at_outer_closer` its closer is not one of them.
    fn scan_group(
        &self,
        mut open: Vec<TokenKind>,
        stop_at_outer_closer: bool,
        limit: usize,
    ) -> GroupScan {
        // How many groups in `open` each closer could close: one that closes
        // none is passed without searching the whole stack for it (BT-7257).
        let mut closable = [0usize; CLOSERS.len()];
        for opener in &open {
            closable[closer_index(opener)] += 1;
        }
        let mut previous_is_operand = false;
        let mut tokens = 0;
        loop {
            let unclosed = GroupScan {
                tokens,
                closed: false,
            };
            let kind = match self.peek_at(tokens) {
                None | Some(TokenKind::Eof) => return unclosed,
                Some(_) if tokens >= limit => return unclosed,
                Some(kind) => kind,
            };
            if !open.is_empty()
                && self
                    .peek_token_at(tokens)
                    .is_some_and(Token::has_leading_newline)
                && self.is_method_definition_at(tokens)
            {
                return unclosed;
            }
            if kind.is_opening_bracket() || (*kind == TokenKind::LtLt && !previous_is_operand) {
                closable[closer_index(kind)] += 1;
                open.push(kind.clone());
            } else if let Some(closer) = CLOSERS.iter().position(|closer| closer == kind)
                && closable[closer] > 0
                && let Some(at) = open.iter().rposition(|opener| {
                    self.count_step();
                    closer_index(opener) == closer
                })
            {
                if at == 0 && stop_at_outer_closer {
                    return GroupScan {
                        tokens,
                        closed: true,
                    };
                }
                for closed in open.drain(at..) {
                    closable[closer_index(&closed)] -= 1;
                }
            }
            tokens += 1;
            if open.is_empty() {
                return GroupScan {
                    tokens,
                    closed: true,
                };
            }
            previous_is_operand = ends_operand(kind);
        }
    }

    /// The number of tokens of the group that opens at the current token, if
    /// each closer in it closes the innermost open group. Unlike
    /// [`Self::scan_group`], which passes over a closer that fits nothing, this
    /// answers `None` for a group that is not whole.
    pub(super) fn balanced_group_len(&self) -> Option<usize> {
        let mut open: Vec<usize> = Vec::new();
        let mut previous_is_operand = false;
        for at in 0..MAX_CLOSER_SCAN_TOKENS {
            let kind = self.peek_at(at)?;
            if kind.is_opening_bracket() || (*kind == TokenKind::LtLt && !previous_is_operand) {
                open.push(closer_index(kind));
            } else if let Some(closer) = CLOSERS.iter().position(|closer| closer == kind) {
                if open.last() == Some(&closer) {
                    open.pop();
                } else if *kind != TokenKind::GtGt {
                    return None;
                }
            }
            if open.is_empty() {
                return Some(at + 1);
            }
            previous_is_operand = ends_operand(kind);
        }
        None
    }

    /// Consumes the `]` of the block or `match:` that `opener` opened. When
    /// something else is there, the rest of the group is skipped up to its `]`,
    /// so what comes after the group is parsed as if it were whole (BT-7098).
    /// That is reported with `message`, unless the statement before it was
    /// (`reported`). A group without a `]` is always reported, and ends where
    /// the parser is.
    pub(super) fn close_bracket_group(
        &mut self,
        opener: Span,
        message: &str,
        reported: bool,
    ) -> Option<Span> {
        if self.check(&TokenKind::RightBracket) {
            return Some(self.advance().span());
        }
        let rest = self.scan_group(vec![TokenKind::LeftBracket], true, MAX_CLOSER_SCAN_TOKENS);
        if !(reported && rest.closed) {
            if self.is_at_next_member_line() {
                // The next member of the class is not what is wrong.
                self.diagnostics.push(Diagnostic::error(message, opener));
            } else {
                self.error_at_token(message);
            }
        }
        if !rest.closed {
            return None;
        }
        for _ in 0..rest.tokens {
            self.advance();
        }
        Some(self.advance().span())
    }

    /// Whether an error was reported since `mark`, an earlier length of
    /// [`Self::diagnostics`].
    pub(super) fn has_error_since(&self, mark: usize) -> bool {
        self.diagnostics[mark..]
            .iter()
            .any(|d| d.severity == Severity::Error)
    }

    /// Counts one more link of a flat chain in `links` and answers whether
    /// the chain may take it (see [`MAX_EXPRESSION_DEPTH`]). Reports the
    /// "too long" diagnostic at `span` once, for the first link past the
    /// limit; the caller consumes that link and the rest of the chain
    /// without building them.
    pub(super) fn chain_may_grow(&mut self, links: &mut usize, span: Span) -> bool {
        *links = links.saturating_add(1);
        if *links <= MAX_EXPRESSION_DEPTH {
            return true;
        }
        if *links == MAX_EXPRESSION_DEPTH + 1 {
            self.diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Expression chain is too long (maximum {MAX_EXPRESSION_DEPTH} operators or messages in one chain)"
                    ),
                    span,
                )
                .with_hint("split the chain across statements with intermediate variables"),
            );
        }
        false
    }

    /// Answers the chain built so far or, once `links` has passed the limit
    /// ([`Self::chain_may_grow`]), an error node spanning the whole chain:
    /// a too-long chain leaves one diagnostic and no partial tree.
    pub(super) fn finish_chain(&mut self, built: Expression, links: usize) -> Expression {
        if links <= MAX_EXPRESSION_DEPTH {
            return built;
        }
        let span = built.span().merge(self.previous_token_span());
        self.discard_expression(built, span);
        Expression::Error {
            message: "Expression chain too long".into(),
            span,
        }
    }

    /// Drops a parsed expression the parser is not keeping, without
    /// recursion ([`crate::ast_walker::dismantle_expression`]), and forgets
    /// the pipeline sends recorded inside `span` (which covers it), since
    /// they are no longer in the tree.
    pub(super) fn discard_expression(&mut self, expr: Expression, span: Span) {
        crate::ast_walker::dismantle_expression(expr);
        self.pipeline_sends
            .retain(|(send, _)| send.start() < span.start() || send.end() > span.end());
    }

    /// The span of the token most recently consumed (the current token's
    /// before any is consumed).
    pub(super) fn previous_token_span(&self) -> Span {
        self.current
            .checked_sub(1)
            .and_then(|i| self.tokens.get(i))
            .map_or_else(|| self.current_token().span(), Token::span)
    }

    /// Runs `body` as one expression nesting level and holds its answer to
    /// [`MAX_EXPRESSION_DEPTH`] ([`Self::bound_expression_depth`]).
    pub(super) fn bounded_expression_level(
        &mut self,
        body: impl FnOnce(&mut Self) -> Expression,
    ) -> Expression {
        let mark = self.expression_depths.open();
        let expr = body(self);
        self.bound_expression_depth(expr, mark)
    }

    /// Replaces `expr` with an error node, reporting a diagnostic, when its
    /// syntax tree is deeper than [`MAX_EXPRESSION_DEPTH`]. Checked on the
    /// result of every nesting level ([`Self::bounded_expression_level`]):
    /// long chains nested inside each other can be deep together while each
    /// chain and each nesting level is within its own limit, so bounding
    /// each level keeps every tree the parser holds — and every tree a later
    /// pass walks — shallow enough to recurse over and drop (BT-5181).
    ///
    /// `mark` opened the level in [`Self::expression_depths`]: the trees of
    /// the levels inside it are not walked again, their recorded depths are
    /// taken instead, and this tree's depth is recorded in turn for the
    /// level around it. Each node is visited by the bound of the level that
    /// built it (and looked up once more as the root of a measured subtree),
    /// rather than once per level around it: O(n) visits over a parse, not
    /// O(n × depth) (BT-5237). Debug builds also check the result against a
    /// full walk.
    fn bound_expression_depth(&mut self, expr: Expression, mark: usize) -> Expression {
        let depth = self.expression_depths.frame(mark).measure(
            &expr,
            Expression::span,
            crate::ast_walker::expression_depth_with,
        );
        debug_assert_eq!(
            depth,
            crate::ast_walker::expression_depth(&expr),
            "recorded subtree depths disagree with a full walk of the expression at {:?}",
            expr.span()
        );
        if depth <= MAX_EXPRESSION_DEPTH {
            self.expression_depths
                .close(mark, expr.span(), std::mem::discriminant(&expr), depth);
            return expr;
        }
        let span = expr.span();
        self.diagnostics.push(
            Diagnostic::error(
                format!(
                    "Expression is too long or nested too deep (maximum syntax tree depth {MAX_EXPRESSION_DEPTH})"
                ),
                span,
            )
            .with_hint("split it across statements with intermediate variables"),
        );
        self.discard_expression(expr, span);
        let error = Expression::Error {
            message: "Expression too deep".into(),
            span,
        };
        self.expression_depths
            .close(mark, span, std::mem::discriminant(&error), 1);
        error
    }

    /// Runs `body` as one type-annotation nesting level and holds its answer
    /// to [`MAX_EXPRESSION_DEPTH`] ([`Self::bound_type_depth`]).
    pub(super) fn bounded_type_level(
        &mut self,
        body: impl FnOnce(&mut Self) -> TypeAnnotation,
    ) -> TypeAnnotation {
        let mark = self.type_depths.open();
        let ty = body(self);
        self.bound_type_depth(ty, mark)
    }

    /// The type-annotation counterpart of [`Self::bound_expression_depth`]:
    /// grouping parentheses let `&`/`\` chains nest inside each other, so a
    /// type tree can be deep while each chain and level is within its limit.
    /// Measured against [`Self::type_depths`] in the same way (BT-5237).
    ///
    /// A union's members are measured and recorded one by one as well: a
    /// grouped union, `(A | B) | C`, is spliced into the union around it,
    /// so the enclosing level finds the members rather than this union.
    fn bound_type_depth(&mut self, ty: TypeAnnotation, mark: usize) -> TypeAnnotation {
        let mut frame = self.type_depths.frame(mark);
        let mut measure = |node: &TypeAnnotation| {
            let depth = frame.measure(
                node,
                TypeAnnotation::span,
                crate::ast_walker::type_annotation_depth_with,
            );
            (node.span(), std::mem::discriminant(node), depth)
        };
        let (members, depth) = if let TypeAnnotation::Union { types, .. } = &ty {
            let members: Vec<_> = types.iter().map(&mut measure).collect();
            let depth = 1 + members
                .iter()
                .map(|&(_, _, depth)| depth)
                .max()
                .unwrap_or(0);
            (members, depth)
        } else {
            (Vec::new(), measure(&ty).2)
        };
        debug_assert_eq!(
            depth,
            crate::ast_walker::type_annotation_depth(&ty),
            "recorded subtree depths disagree with a full walk of the type annotation at {:?}",
            ty.span()
        );
        if depth <= MAX_EXPRESSION_DEPTH {
            self.type_depths.close_with(
                mark,
                members,
                ty.span(),
                std::mem::discriminant(&ty),
                depth,
            );
            return ty;
        }
        let span = ty.span();
        self.diagnostics.push(Diagnostic::error(
            format!(
                "Type annotation is too long or nested too deep (maximum depth {MAX_EXPRESSION_DEPTH})"
            ),
            span,
        ));
        crate::ast_walker::dismantle_type_annotation(ty);
        let error = TypeAnnotation::Simple(crate::ast::Identifier::new("Error", span));
        self.type_depths
            .close(mark, span, std::mem::discriminant(&error), 1);
        error
    }

    /// Reports `message` at the current token. A `=` there is most likely
    /// meant as a comparison, and gets the hint that says how to write one.
    pub(super) fn error_at_token(&mut self, message: impl Into<EcoString>) {
        let mut diagnostic = Diagnostic::error(message, self.current_token().span());
        if matches!(self.current_kind(), TokenKind::BinarySelector(s) if s == "=") {
            diagnostic = diagnostic.with_hint(
                "'=' is not an operator in Beamtalk; use '=:=' for strict equality or '==' for loose (numeric-coercing) equality",
            );
        }
        self.diagnostics.push(diagnostic);
    }

    /// Reports that the code (or the method) ends where the last token still
    /// waits for `what`, and names that token: nobody typed the end (BT-7357).
    /// The error is at the token. Returns the message and its span.
    pub(super) fn report_missing_at_end(&mut self, what: &str) -> (EcoString, Span) {
        let message: EcoString = match &self.waiting {
            Some((at, kind)) if *at == self.current => {
                format!("`{kind}` needs {what} after it").into()
            }
            _ => format!("Unexpected end: {what} is missing after this").into(),
        };
        let span = self.tokens[self.current.saturating_sub(1)].span();
        self.diagnostics
            .push(Diagnostic::error(message.clone(), span));
        (message, span)
    }

    /// Reports `token`, just consumed, as unexpected where `expected` was
    /// wanted. A lexer error token reports the lexer's own message (an
    /// unterminated string names the construct and where it starts,
    /// BT-5182); a raw source fragment (an unknown character, or `$` at end
    /// of input) or any other token is "Unexpected token: expected …".
    /// Returns the message and the token's span.
    pub(super) fn report_unexpected_token(
        &mut self,
        token: Token,
        expected: &str,
    ) -> (EcoString, Span) {
        let span = token.span();
        let message: EcoString = match token.into_kind() {
            TokenKind::Error(text) if super::lexer::is_message_error(&text) => text,
            TokenKind::Error(text) => {
                format!("Unexpected token: expected {expected}, found `{text}`").into()
            }
            kind => format!("Unexpected token: expected {expected}, found {kind}").into(),
        };
        self.diagnostics
            .push(Diagnostic::error(message.clone(), span));
        (message, span)
    }

    /// In a class or protocol body, reports a lexer error token between
    /// declarations (a `/*` line, BT-5229) and says whether the body goes
    /// on after it (BT-5782). The lexer resumes on the next line, so an
    /// indented line after it is still a member; a line at column 0 (or the
    /// end of input) ends the body, as before. Comments written above the
    /// error line (a `///` doc comment) move to the next token, so they
    /// still document the declaration they were written for.
    pub(super) fn skip_error_line_in_body(&mut self, expected: &str) -> bool {
        let error_idx = self.current;
        let carried = self.current_token().leading_trivia().to_vec();
        let token = self.advance();
        self.report_unexpected_token(token, expected);
        if self.is_at_end() || self.current_token().indentation_after_newline() == Some(0) {
            return false;
        }
        self.edit_current_trivia(|next| {
            let mut trivia = carried;
            trivia.extend_from_slice(next.leading_trivia());
            next.set_leading_trivia(trivia);
        });
        // A doc comment moved with the trivia is now the next token's to
        // attach (or to be warned about as unattached).
        if self.unattached_doc_comment_indices.remove(&error_idx) {
            self.unattached_doc_comment_indices.insert(self.current);
        }
        true
    }

    /// Synchronizes parser to a safe recovery point.
    ///
    /// Advances until we find a statement boundary or synchronization point:
    /// - Period (`.`) - statement terminator
    /// - Right bracket (`]`) - block end
    /// - Right paren (`)`) - expression end
    /// - Right brace (`}`) - tuple end
    /// - Semicolon (`;`) - cascade separator
    /// - Newline (when inside method body) - implicit statement separator
    /// - The start of a class, protocol, type alias, native declaration or
    ///   standalone method (at top level) - the next definition (BT-5182)
    pub(super) fn synchronize(&mut self) {
        // If we're already at a newline boundary in a method body, don't
        // advance past the first token of the next statement. parse_expression()
        // typically consumes the bad token via advance() in parse_primary, so
        // current may already point to the next statement's first token.
        if !self.is_at_end() && self.in_method_body && self.current_token().has_leading_newline() {
            return;
        }
        // Likewise at top level, never skip the definition right after the
        // bad token: a stray `)` line before `Object subclass: Foo` must not
        // swallow the class header.
        if self.is_at_top_level_definition() {
            return;
        }

        self.advance();

        while !self.is_at_end() {
            if self.at_recovery_point() {
                return;
            }

            self.advance();
        }
    }

    /// Returns true if the current token is at a recovery point.
    fn at_recovery_point(&self) -> bool {
        if matches!(
            self.current_kind(),
            TokenKind::Period
                | TokenKind::Bang
                | TokenKind::RightBracket
                | TokenKind::RightParen
                | TokenKind::RightBrace
                | TokenKind::Semicolon
        ) {
            return true;
        }

        if matches!(self.current_kind(), TokenKind::Caret) {
            return true;
        }

        if self.is_at_top_level_definition() {
            return true;
        }

        // In method bodies, newlines act as implicit statement separators
        // so we can recover at newline boundaries
        if self.in_method_body && self.current_token().has_leading_newline() {
            return true;
        }

        false
    }

    // ========================================================================
    // Module Parsing
    // ========================================================================

    /// Parses a complete module (top-level).
    fn parse_module(&mut self) -> Module {
        let start = self.current_token().span();
        let mut classes = Vec::new();
        let mut method_definitions = Vec::new();
        let mut protocols = Vec::new();
        let mut type_aliases = Vec::new();
        let mut native_declarations = Vec::new();
        let mut expressions = Vec::new();

        // Parse statements until EOF.
        // Leading comments on each expression are collected by collect_comment_attachment()
        // immediately before parse_expression().  Class and standalone-method definitions
        // collect their own comments inside parse_class_definition() /
        // parse_standalone_method_definition() via the same helper.
        while !self.is_at_end() {
            // Check if this looks like a type alias definition (ADR 0108, Phase 1)
            if self.is_at_type_alias_definition() {
                let type_alias = self.parse_type_alias_definition();
                type_aliases.push(type_alias);
            }
            // Check if this looks like a protocol definition
            else if self.is_at_protocol_definition() {
                let protocol = self.parse_protocol_definition();
                protocols.push(protocol);
            }
            // Check if this looks like a native (Erlang FFI) type declaration (ADR 0075)
            else if self.is_at_native_declaration() {
                let native_declaration = self.parse_native_declaration();
                native_declarations.push(native_declaration);
            }
            // Check if this looks like a class definition
            else if self.is_at_class_definition() {
                let class = self.parse_class_definition();
                classes.push(class);
            } else if self.is_at_standalone_method_definition() {
                let method_def = self.parse_standalone_method_definition();
                method_definitions.push(method_def);
            } else {
                let pos_before = self.current;
                // Detect blank lines (2+ newlines) before this statement.
                // This must also fire for the *first* expression when it
                // follows a class/protocol/type-alias declaration or a standalone
                // method — not only when it follows another expression — so the
                // blank line separating the expressions section from whatever
                // section precedes it round-trips through `beamtalk fmt`.
                let is_first_module_item = classes.is_empty()
                    && method_definitions.is_empty()
                    && protocols.is_empty()
                    && type_aliases.is_empty()
                    && native_declarations.is_empty()
                    && expressions.is_empty();
                let has_blank_line = !is_first_module_item
                    && self.current_token().has_blank_line_before_first_comment();
                let mut comments = self.collect_comment_attachment();
                let expr = self.parse_expression();
                // Only collect trailing comment if parse_expression consumed tokens;
                // otherwise collect_trailing_comment() reads the previous token's
                // trivia, which belongs to the prior statement.
                if self.current > pos_before {
                    comments.trailing = self.collect_trailing_comment();
                }
                let is_error = expr.is_error();
                expressions.push(ExpressionStatement {
                    comments,
                    expression: expr,
                    preceding_blank_line: has_blank_line,
                });

                // If we got an error, try to recover
                if is_error {
                    self.synchronize();
                } else {
                    // Optional statement terminator: `.` or `!` (cast)
                    if self.match_token(&TokenKind::Period) {
                        self.take_terminator_comment(expressions.last_mut());
                    } else if self.match_token(&TokenKind::Bang) {
                        // Cast terminator — annotate the last expression as a cast
                        self.apply_cast_terminator(
                            expressions.last_mut().map(|s| &mut s.expression),
                        );
                        self.take_terminator_comment(expressions.last_mut());
                    }
                }
            }
        }

        // Collect comments from the EOF token.
        // - Empty modules: all comments go to file_leading_comments.
        // - Non-empty modules: leading comments on the first item were already
        //   collected; any remaining comments on the EOF token are trailing comments
        //   that appear after the last item in the file.
        let eof_comments = self.collect_comment_attachment().leading;
        let (file_leading_comments, file_trailing_comments) = if classes.is_empty()
            && method_definitions.is_empty()
            && protocols.is_empty()
            && type_aliases.is_empty()
            && native_declarations.is_empty()
            && expressions.is_empty()
        {
            (eof_comments, Vec::new())
        } else {
            (Vec::new(), eof_comments)
        };

        // Get end span
        let end = if self.current > 0 {
            self.tokens[self.current - 1].span()
        } else {
            start
        };
        let span = start.merge(end);

        Module {
            classes,
            method_definitions,
            protocols,
            type_aliases,
            native_declarations,
            expressions,
            span,
            file_leading_comments,
            file_trailing_comments,
            pipeline_sends: std::mem::take(&mut self.pipeline_sends)
                .into_iter()
                .collect(),
            literal_comments: crate::ast::LiteralComments::from_records(
                std::mem::take(&mut self.literal_comments),
                std::mem::take(&mut self.number_spellings),
                std::mem::take(&mut self.gap_comments),
            ),
        }
    }

    /// Whether the parser is at top level (outside any class, protocol or
    /// method body) and the current token starts a definition `parse_module`
    /// dispatches on: a class, protocol, type alias, native declaration or
    /// standalone method. Such a token is a recovery point there (BT-5182).
    fn is_at_top_level_definition(&self) -> bool {
        !self.in_method_body
            && !self.in_class_body
            && !self.in_protocol_body
            && (self.is_at_class_definition()
                || self.is_at_protocol_definition()
                || self.is_at_type_alias_definition()
                || self.is_at_native_declaration()
                || self.is_at_standalone_method_definition())
    }

    /// Checks if the current position looks like the start of a class definition.
    ///
    /// Class definitions follow the pattern:
    /// - `(internal|abstract|sealed|typed)* <Superclass> subclass: <ClassName>`
    ///
    /// We look ahead to detect the `subclass:` keyword.
    pub(super) fn is_at_class_definition(&self) -> bool {
        let mut offset = 0;

        // Skip optional `abstract`, `sealed`, `typed`, or `internal` modifiers (ADR 0071)
        while let Some(kind) = self.peek_at(offset) {
            match kind {
                TokenKind::Identifier(name)
                    if name == "abstract"
                        || name == "sealed"
                        || name == "typed"
                        || name == "internal" =>
                {
                    offset += 1;
                }
                _ => break,
            }
        }

        // Expect superclass name (identifier), possibly package-qualified (ADR 0070).
        // Handles: `Object subclass:`, `json@Parser subclass:`
        if !matches!(self.peek_at(offset), Some(TokenKind::Identifier(_))) {
            return false;
        }
        offset += 1;

        // Check for optional package qualifier: `identifier @ Identifier`
        if matches!(self.peek_at(offset), Some(TokenKind::At)) {
            // Skip `@` and the class name identifier
            if matches!(self.peek_at(offset + 1), Some(TokenKind::Identifier(_))) {
                offset += 2;
            }
        }

        // Skip optional superclass type arguments: `Collection(E)`, `Mapping(K, V)`
        if matches!(self.peek_at(offset), Some(TokenKind::LeftParen))
            && let Some(after) = self.skip_paren_type_params(offset)
        {
            offset = after;
        }

        // Expect `subclass:` keyword
        matches!(self.peek_at(offset), Some(TokenKind::Keyword(k)) if k == "subclass:")
    }

    /// Checks if the current position looks like a protocol definition.
    ///
    /// Protocol definitions follow the pattern:
    /// - `Protocol define: <Name>` optionally followed by `(T, E)` type params
    ///
    /// We look ahead for `Identifier("Protocol")` followed by `Keyword("define:")`.
    pub(super) fn is_at_protocol_definition(&self) -> bool {
        matches!(self.peek_at(0), Some(TokenKind::Identifier(name)) if name == "Protocol")
            && matches!(self.peek_at(1), Some(TokenKind::Keyword(k)) if k == "define:")
    }

    /// Checks if the current position looks like a native (Erlang FFI) type
    /// declaration (ADR 0075, Phase 2).
    ///
    /// Native declarations follow the pattern:
    /// - `declare native: <module>`
    ///
    /// We look ahead for `Identifier("declare")` followed by `Keyword("native:")`.
    /// `declare` is a contextual keyword — anywhere else it parses as an
    /// ordinary identifier.
    pub(super) fn is_at_native_declaration(&self) -> bool {
        matches!(self.peek_at(0), Some(TokenKind::Identifier(name)) if name == "declare")
            && matches!(self.peek_at(1), Some(TokenKind::Keyword(k)) if k == "native:")
    }

    /// Checks if the current position looks like a type alias definition (ADR 0108, Phase 1).
    ///
    /// Type alias definitions follow the pattern:
    /// - `type <Name> = <TypeAnnotation>`
    /// - `internal type <Name> = <TypeAnnotation>` (ADR 0071, ADR 0108 Phase 5)
    /// - `type <Name>(<Param>, ...) = <TypeAnnotation>` (ADR 0164 §1)
    ///
    /// `type` is a *contextual* keyword: it only introduces a type alias when
    /// followed by an uppercase-leading identifier and then either a bare `=`
    /// (a `BinarySelector("=")` token, not `TokenKind::Assign` which is `:=`)
    /// or the `(` that opens a parameter list on the name's line. `type
    /// Foo(...)` on one line is no valid expression (an uppercase unary send
    /// followed by a parenthesised expression), so that `(` is enough to
    /// commit; a `(` that starts the next line begins a new statement.
    /// Anywhere else — `type := 5`, `foo type`, `type printString` — this
    /// predicate returns `false` and `type` parses as an ordinary identifier,
    /// exactly as it does today. An optional leading `internal` modifier
    /// (mirroring `is_at_class_definition`'s modifier skip) is likewise only
    /// consumed here when directly followed by the `type Name =` shape — a
    /// bare `internal` anywhere else remains an ordinary identifier.
    pub(super) fn is_at_type_alias_definition(&self) -> bool {
        let offset = usize::from(
            matches!(self.peek_at(0), Some(TokenKind::Identifier(name)) if name == "internal"),
        );
        matches!(self.peek_at(offset), Some(TokenKind::Identifier(name)) if name == "type")
            && matches!(
                self.peek_at(offset + 1),
                Some(TokenKind::Identifier(name)) if name.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
            )
            && match self.peek_at(offset + 2) {
                Some(TokenKind::BinarySelector(op)) => op == "=",
                // A parameter list opens on the name's line: a `(` that
                // starts the next line begins a new statement.
                Some(TokenKind::LeftParen) => self
                    .peek_token_at(offset + 2)
                    .is_some_and(|t| !t.has_leading_newline()),
                _ => false,
            }
    }

    /// Checks if the current position looks like a standalone method definition.
    ///
    /// Standalone method definitions follow the pattern:
    /// - `ClassName >> selector => body` (instance method)
    /// - `ClassName class >> selector => body` (class method)
    ///
    /// either with an `@expect` on a line of its own above it, indented no deeper.
    ///
    /// We look ahead to detect `Identifier >>` followed by a method selector and `=>`.
    pub(super) fn is_at_standalone_method_definition(&self) -> bool {
        let mut offset = 0;
        if matches!(self.current_kind(), TokenKind::AtExpect) {
            match expect_line_length(&self.tokens[self.current..]) {
                Some(length) => offset += length,
                None => return false,
            }
            // Behind other code, or deeper than the method below, it is the end of the body
            // above.
            let column = |token: &Token| token.indentation_after_newline();
            let expect_column = match column(self.current_token()) {
                None if self.current > 0 => return false,
                column => column,
            };
            if self
                .peek_token_at(offset)
                .is_none_or(|header| expect_column > column(header))
            {
                return false;
            }
        }

        // Must start with an uppercase identifier (class name) or a lowercase
        // identifier followed by `@` and an uppercase identifier (package-qualified,
        // ADR 0070). Examples: `Counter >>`, `json@Parser >>`.
        match self.peek_at(offset) {
            Some(TokenKind::Identifier(name)) => {
                if name.starts_with(|c: char| c.is_uppercase()) {
                    // Unqualified: `Counter >>` or `Counter class >>`
                    offset += 1;
                } else if matches!(self.peek_at(offset + 1), Some(TokenKind::At)) {
                    // Potential package qualifier: `json @ Parser >>`.
                    // Check that what follows `@` is an uppercase identifier.
                    if matches!(self.peek_at(offset + 2), Some(TokenKind::Identifier(cls)) if cls.starts_with(|c: char| c.is_uppercase()))
                    {
                        offset += 3; // skip `json`, `@`, `Parser`
                    } else {
                        return false;
                    }
                } else {
                    return false;
                }
            }
            _ => return false,
        }

        // Optional `class` modifier for class-side methods
        if matches!(self.peek_at(offset), Some(TokenKind::Identifier(name)) if name == "class") {
            offset += 1;
        }

        // Must have `>>` token (GtGt)
        if !matches!(self.peek_at(offset), Some(TokenKind::GtGt)) {
            return false;
        }
        offset += 1;

        // After `>>`, must have a method selector followed by `=>`
        self.is_method_header_at(offset, MethodHeaderMode::ExtensionSelector)
    }

    /// Shared lookahead helper for keyword method definitions.
    ///
    /// Handles all keyword param forms:
    /// - `keyword: param =>` (untyped)
    /// - `keyword: paramName: Type =>` (NOT valid: single colon. Still taken as a
    ///   method header so `parse_keyword_param_definition` reports the one
    ///   "use `::`" error instead of a cascade)
    /// - `keyword: param : Type =>` (typed via separate `Colon` token)
    /// - `keyword: param : Type | Type =>` (union type)
    /// - Any of the above followed by `-> ReturnType =>`
    ///
    /// Asked at each line of a run of keyword parts, so what follows a part is
    /// remembered, rather than read again from each line above it (BT-7257).
    pub(super) fn is_keyword_method_params_at(&self, offset: usize) -> bool {
        self.remembered_run(Lookahead::KeywordParams, offset, |part| {
            self.keyword_param_part_at(part)
        })
        .is_some()
    }

    /// One `keyword: param` part of [`Self::is_keyword_method_params_at`], at
    /// `offset`.
    fn keyword_param_part_at(&self, mut offset: usize) -> RunStep {
        const NOT_A_HEADER: RunStep = RunStep::End(None);
        // Expect keyword selector part
        if !matches!(self.peek_at(offset), Some(TokenKind::Keyword(_))) {
            return NOT_A_HEADER;
        }
        offset += 1;

        if let Some(TokenKind::Keyword(_)) = self.peek_at(offset) {
            // Typed parameter written as `paramName: Type`, where
            // `paramName:` is lexed as a Keyword token followed by an
            // Identifier (the type).
            match self.skip_type_name_at(offset + 1) {
                Some(after) => offset = after,
                None => return NOT_A_HEADER,
            }
        } else {
            // Expect parameter name (untyped or `param : Type` form)
            if !matches!(self.peek_at(offset), Some(TokenKind::Identifier(_))) {
                return NOT_A_HEADER;
            }
            offset += 1;
            // Optional `:: Type (| Type)*` annotation on this parameter
            if let DoubleColonSkip::Valid(after) | DoubleColonSkip::Malformed(after) =
                self.skip_double_colon_type(offset)
            {
                offset = after;
            }
            // Typed parameter: `paramName : Type`
            if matches!(self.peek_at(offset), Some(TokenKind::Colon)) {
                match self.skip_type_name_at(offset + 1) {
                    Some(after) => offset = after,
                    None => return NOT_A_HEADER,
                }
            }
        }

        match self.keyword_params_end_at(offset) {
            Some(is_header) => RunStep::End(is_header.then_some(offset)),
            None => RunStep::Next(offset),
        }
    }

    /// Skips a type written as a name, optional `(T, E)` arguments and a
    /// `| Type | Type ...` union tail, starting at `offset`. `None` when no
    /// type name sits there (or a `|` is not followed by one).
    fn skip_type_name_at(&self, mut offset: usize) -> Option<usize> {
        loop {
            if !matches!(self.peek_at(offset), Some(TokenKind::Identifier(_))) {
                return None;
            }
            offset += 1;
            // Skip generic type params: `Type(T, E)`
            if matches!(self.peek_at(offset), Some(TokenKind::LeftParen))
                && let Some(after) = self.skip_paren_type_params(offset)
            {
                offset = after;
            }
            if !self.is_type_chain_operator(offset) {
                return Some(offset);
            }
            offset += 1;
        }
    }

    /// What the token after a keyword parameter says about a method header:
    /// `Some(true)` it is one (`=>`, `@unchecked`, or a return type that
    /// reaches `=>`), `Some(false)` it is not, `None` another keyword part
    /// follows.
    fn keyword_params_end_at(&self, offset: usize) -> Option<bool> {
        match self.peek_at(offset) {
            Some(TokenKind::FatArrow | TokenKind::AtUnchecked) => Some(true),
            Some(TokenKind::Keyword(_)) => None,
            Some(TokenKind::Arrow) => Some(self.is_return_type_then_fat_arrow(offset)),
            // ADR 0066 Phase 4: `:: -> Type =>` extension type annotation
            Some(TokenKind::DoubleColon) => Some(self.is_return_type_then_fat_arrow(offset + 1)),
            _ => Some(false),
        }
    }

    /// Peeks at a token at the given offset from current position.
    pub(super) fn peek_at(&self, offset: usize) -> Option<&TokenKind> {
        self.count_step();
        self.tokens.get(self.current + offset).map(Token::kind)
    }

    /// Peeks at the full token at the given offset — including trivia — so
    /// lookahead helpers can query `has_leading_newline()` on a non-current
    /// token.
    pub(super) fn peek_token_at(&self, offset: usize) -> Option<&Token> {
        self.count_step();
        self.tokens.get(self.current + offset)
    }

    /// Counts one token looked at, compared or consumed, in tests ([`Self::steps`]).
    #[inline]
    #[cfg_attr(not(test), allow(clippy::unused_self))] // the counter is test-only
    fn count_step(&self) {
        #[cfg(test)]
        self.steps.set(self.steps.get() + 1);
    }

    /// ADR 0136: at a leading `{`, decides between a tuple destructure
    /// (`{a, b} := x`) and a tuple-literal expression (`{a, b} size`).
    ///
    /// Scans forward from the current `{` to its matching `}` — counting
    /// `{`/`#{` against `}` — and returns `true` only when the token right
    /// after that `}` is `:=`. An unbalanced `{` (no match before `Eof`)
    /// returns `false`, so the expression path reports the missing `}`.
    pub(super) fn leading_brace_is_destructure(&self) -> bool {
        let mut depth: usize = 0;
        let mut offset = 0;
        loop {
            match self.peek_at(offset) {
                None | Some(TokenKind::Eof) => return false,
                Some(TokenKind::LeftBrace | TokenKind::MapOpen) => depth += 1,
                Some(TokenKind::RightBrace) => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return matches!(self.peek_at(offset + 1), Some(TokenKind::Assign));
                    }
                }
                Some(_) => {}
            }
            offset += 1;
        }
    }

    /// Whether the `#[` / `#{` at the cursor opens an array or map pattern
    /// that only the pattern grammar can express and is followed by `:=`:
    /// one that carries a `::` annotation (BT-5284), an optional-key marker
    /// `?` / `,?`, or a default `=` / `=-` (ADR 0155).
    ///
    /// Scans to the matching close, counting every bracket kind. Only a
    /// literal that holds one of those tokens at some depth qualifies, so
    /// other array/map destructuring keeps its existing
    /// expression-then-convert path unchanged.
    pub(super) fn leading_collection_is_typed_destructure(&self) -> bool {
        let mut depth: usize = 0;
        let mut saw_annotation = false;
        let mut offset = 0;
        loop {
            match self.peek_at(offset) {
                None | Some(TokenKind::Eof) => return false,
                Some(TokenKind::DoubleColon) => saw_annotation = true,
                // An optional map key (`?`, or `,?`) or its default (`=`,
                // `=-`), ADR 0155: only the pattern grammar has them.
                Some(TokenKind::BinarySelector(s))
                    if matches!(s.as_str(), "?" | ",?" | "=" | "=-") =>
                {
                    saw_annotation = true;
                }
                Some(
                    TokenKind::LeftBrace
                    | TokenKind::MapOpen
                    | TokenKind::ArrayOpen
                    | TokenKind::LeftBracket
                    | TokenKind::LeftParen
                    | TokenKind::ListOpen,
                ) => depth += 1,
                Some(TokenKind::RightBrace | TokenKind::RightBracket | TokenKind::RightParen) => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return saw_annotation
                            && matches!(self.peek_at(offset + 1), Some(TokenKind::Assign));
                    }
                }
                Some(_) => {}
            }
            offset += 1;
        }
    }

    /// Whether the `#(` at the cursor opens a list pattern followed by `:=`
    /// that the expression-then-convert destructure path cannot express
    /// (BT-5301): a cons (`#(h | t)`, a `|` directly inside), the empty
    /// pattern `#()`, or one that carries a `::` annotation. A plain
    /// `#(a, b) := xs` keeps its existing path.
    pub(super) fn leading_list_is_pattern_destructure(&self) -> bool {
        let mut depth: usize = 0;
        let mut needs_pattern = matches!(self.peek_at(1), Some(TokenKind::RightParen));
        let mut offset = 0;
        loop {
            match self.peek_at(offset) {
                None | Some(TokenKind::Eof) => return false,
                Some(TokenKind::DoubleColon) => needs_pattern = true,
                Some(TokenKind::Pipe) if depth == 1 => needs_pattern = true,
                Some(
                    TokenKind::LeftBrace
                    | TokenKind::MapOpen
                    | TokenKind::ArrayOpen
                    | TokenKind::LeftBracket
                    | TokenKind::LeftParen
                    | TokenKind::ListOpen,
                ) => depth += 1,
                Some(TokenKind::RightBrace | TokenKind::RightBracket | TokenKind::RightParen) => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return needs_pattern
                            && matches!(self.peek_at(offset + 1), Some(TokenKind::Assign));
                    }
                }
                Some(_) => {}
            }
            offset += 1;
        }
    }

    /// Checks if the current token is a specific binary selector, and consumes it if so.
    pub(super) fn match_binary_selector(&mut self, expected: &str) -> bool {
        if let TokenKind::BinarySelector(s) = self.current_kind()
            && s.as_str() == expected
        {
            self.advance();
            return true;
        }
        false
    }
}
