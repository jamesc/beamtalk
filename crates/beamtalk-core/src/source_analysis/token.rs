// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Token types for Beamtalk lexical analysis.
//!
//! This module defines the token types produced by the lexer, including
//! support for trivia (whitespace and comments) to enable formatting tools.
//!
//! # Token Structure
//!
//! Each token consists of:
//! - A [`TokenKind`] indicating the type of token
//! - A [`Span`] indicating its location in source
//! - Leading and trailing [`Trivia`] for accurate source reconstruction
//!
//! # Smalltalk Syntax Coverage
//!
//! Beamtalk tokens cover the full Smalltalk message syntax:
//! - Unary messages: `object message`
//! - Binary messages: `3 + 4`
//! - Keyword messages: `array at: 1 put: value`
//! - Blocks: `[:x | x + 1]`
//! - Cascades: `stream nextPut: 'a'; nextPut: 'b'`

use ecow::EcoString;

use super::Span;

/// The kind of token, not including source location or trivia.
///
/// This enum represents all syntactic elements that can appear in Beamtalk
/// source code. Tokens are designed to be cheap to clone (using [`EcoString`]
/// for string data).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TokenKind {
    // === Literals ===
    /// An identifier: `foo`, `myVariable`, `Array`
    Identifier(EcoString),

    /// An integer literal: `42`, `-17`, `16rFF` (base 16)
    Integer(EcoString),

    /// A floating-point literal: `3.14`, `2.5e10`
    Float(EcoString),

    /// A double-quoted string: `"hello world"` (no interpolation)
    String(EcoString),

    /// Start of an interpolated string: `"Hello, ` in `"Hello, {name}!"`
    /// Contains the literal text from the opening `"` up to the first `{`.
    StringStart(EcoString),

    /// Middle segment of an interpolated string: ` and ` in `"a{x} and {y}b"`
    /// Contains the literal text between a `}` and the next `{`.
    StringSegment(EcoString),

    /// End of an interpolated string: `!` in `"Hello, {name}!"`
    /// Contains the literal text from the last `}` to the closing `"`.
    StringEnd(EcoString),

    /// A symbol literal: `#foo`, `#'hello world'`
    Symbol(EcoString),

    /// A character literal: `$a`, `$\n`
    Character(char),

    // === Message Selectors ===
    /// A keyword selector part (ends with colon): `at:`, `put:`, `ifTrue:`
    Keyword(EcoString),

    /// A binary selector: `+`, `-`, `*`, `/`, `<`, `>`, `=`, `~`, etc.
    BinarySelector(EcoString),

    // === Delimiters ===
    /// Left parenthesis: `(`
    LeftParen,

    /// Right parenthesis: `)`
    RightParen,

    /// Left bracket (block start): `[`
    LeftBracket,

    /// Right bracket (block end): `]`
    RightBracket,

    /// Left brace (tuple literal): `{`
    LeftBrace,

    /// Right brace: `}`
    RightBrace,

    /// Map open (map literal start): `#{`
    MapOpen,

    /// List open (list literal start): `#(`
    ListOpen,

    /// Array open (array literal start): `#[`
    ArrayOpen,

    // === Punctuation ===
    /// Assignment operator: `:=`
    Assign,

    /// Return operator: `^`
    Caret,

    /// Cascade separator: `;`
    Semicolon,

    /// Statement terminator: `.`
    Period,

    /// Cast statement terminator: `!`
    ///
    /// Used to mark a message send as a fire-and-forget cast (no return value).
    /// Syntax: `receiver message!` — equivalent to an async actor send.
    Bang,

    /// Block argument separator: `|`
    Pipe,

    /// Pipeline operator: `|>` (ADR 0145)
    ///
    /// One token only when `|` and `>` are adjacent; `| >` stays [`Pipe`]
    /// followed by the binary selector `>`. Not a binary selector: it cannot
    /// be defined as a method. `recv m1 |> m2` sends `m2` to the result of
    /// `recv m1`.
    ///
    /// [`Pipe`]: TokenKind::Pipe
    PipeGt,

    /// Colon for block argument declaration (not keyword selectors): `:`
    Colon,

    /// Double colon for type annotations: `::`
    DoubleColon,

    /// Arrow for return type annotations and binary `->` method: `->`
    ///
    /// Dedicated token (separate from [`BinarySelector`]) so that the parser can
    /// unambiguously distinguish the return-type separator `->` from a binary method
    /// selector named `->` (ADR 0047).
    Arrow,

    /// Standalone hash character: `#`
    ///
    /// Note: complete symbol literals are represented by [`TokenKind::Symbol`],
    /// which stores the symbol name without the leading `#`.
    Hash,

    /// Fat arrow for method definitions: `=>`
    FatArrow,

    /// Ellipsis (rest/spread operator): `...`
    Ellipsis,

    /// Binary pattern open: `<<`
    LtLt,

    /// Binary pattern close: `>>`
    GtGt,

    // === Pragmas ===
    /// The `@primitive` directive for primitive method injection (ADR 0007)
    AtPrimitive,
    /// The `@intrinsic` directive, synonym for `@primitive` (ADR 0007 Amendment)
    AtIntrinsic,
    /// The `@expect` directive for suppressing specific diagnostic categories
    AtExpect,
    /// `@unchecked` — per-parameter opt-out of a generated argument type check
    /// (ADR 0160 §9), written between a method's return type and `=>`.
    AtUnchecked,

    /// Package qualifier `@` in infix position (between two identifiers).
    ///
    /// Used for qualified class references: `json@Parser` — "Parser from json".
    /// Distinguished from directive `@` by context: infix `@` immediately follows
    /// an identifier with no whitespace, while directive `@` starts a token.
    /// See ADR 0070, Section 4.
    At,

    // === Special ===
    /// End of file
    Eof,

    /// Invalid/error token (preserves unparseable text for error recovery)
    Error(EcoString),
}

impl TokenKind {
    #[cfg(test)]
    /// Returns `true` if this token is a literal value.
    ///
    /// Note: identifiers are not considered literals as they are names
    /// that reference values, not direct value representations.
    #[must_use]
    pub const fn is_literal(&self) -> bool {
        matches!(
            self,
            Self::Integer(_)
                | Self::Float(_)
                | Self::String(_)
                | Self::StringStart(_)
                | Self::Symbol(_)
                | Self::Character(_)
        )
    }

    #[cfg(test)]
    /// Returns `true` if this token is an identifier.
    #[must_use]
    pub const fn is_identifier(&self) -> bool {
        matches!(self, Self::Identifier(_))
    }

    #[cfg(test)]
    /// Returns `true` if this token is a message selector component.
    #[must_use]
    pub const fn is_selector(&self) -> bool {
        matches!(
            self,
            Self::Keyword(_) | Self::BinarySelector(_) | Self::Arrow
        )
    }

    #[cfg(test)]
    /// Returns `true` if this token is a delimiter.
    #[must_use]
    pub const fn is_delimiter(&self) -> bool {
        matches!(
            self,
            Self::LeftParen
                | Self::RightParen
                | Self::LeftBracket
                | Self::RightBracket
                | Self::LeftBrace
                | Self::RightBrace
                | Self::MapOpen
                | Self::ListOpen
                | Self::ArrayOpen
                | Self::LtLt
                | Self::GtGt
        )
    }

    /// Returns `true` if this token opens a bracketed group closed by `)`,
    /// `]` or `}`: `(`, `#(`, `[`, `#[`, `{`, `#{`.
    ///
    /// Binary `<<`/`>>` are excluded because `>>` is also a binary selector.
    /// Used by depth-tracking parser lookahead and error recovery.
    #[must_use]
    pub const fn is_opening_bracket(&self) -> bool {
        matches!(
            self,
            Self::LeftParen
                | Self::ListOpen
                | Self::LeftBracket
                | Self::ArrayOpen
                | Self::LeftBrace
                | Self::MapOpen
        )
    }

    /// Returns `true` if this token closes a group opened by a token for
    /// which [`Self::is_opening_bracket`] holds: `)`, `]`, `}`.
    #[must_use]
    pub const fn is_closing_bracket(&self) -> bool {
        matches!(
            self,
            Self::RightParen | Self::RightBracket | Self::RightBrace
        )
    }

    /// Returns `true` if this is the end-of-file marker.
    #[must_use]
    pub const fn is_eof(&self) -> bool {
        matches!(self, Self::Eof)
    }

    /// Returns `true` if this is an error token.
    #[must_use]
    pub const fn is_error(&self) -> bool {
        matches!(self, Self::Error(_))
    }

    /// Returns the string content if this token carries one.
    #[must_use]
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Self::Identifier(s)
            | Self::Integer(s)
            | Self::Float(s)
            | Self::String(s)
            | Self::StringStart(s)
            | Self::StringSegment(s)
            | Self::StringEnd(s)
            | Self::Symbol(s)
            | Self::Keyword(s)
            | Self::BinarySelector(s)
            | Self::Error(s) => Some(s),
            Self::Character(_)
            | Self::LeftParen
            | Self::RightParen
            | Self::LeftBracket
            | Self::RightBracket
            | Self::LeftBrace
            | Self::RightBrace
            | Self::MapOpen
            | Self::ListOpen
            | Self::ArrayOpen
            | Self::Assign
            | Self::Caret
            | Self::Semicolon
            | Self::Period
            | Self::Bang
            | Self::Pipe
            | Self::PipeGt
            | Self::Colon
            | Self::DoubleColon
            | Self::Arrow
            | Self::Hash
            | Self::FatArrow
            | Self::Ellipsis
            | Self::AtPrimitive
            | Self::AtIntrinsic
            | Self::AtExpect
            | Self::AtUnchecked
            | Self::At
            | Self::LtLt
            | Self::GtGt
            | Self::Eof => None,
        }
    }
}

impl std::fmt::Display for TokenKind {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            // Tokens that display their string content directly
            Self::Identifier(s)
            | Self::Integer(s)
            | Self::Float(s)
            | Self::Keyword(s)
            | Self::BinarySelector(s) => write!(f, "{s}"),
            // Tokens with delimiters around content
            Self::String(s) => write!(f, "\"{s}\""),
            Self::StringStart(s) => write!(f, "\"{s}{{"),
            Self::StringSegment(s) => write!(f, "}}{s}{{"),
            Self::StringEnd(s) => write!(f, "}}{s}\""),
            Self::Symbol(s) => write!(f, "#{s}"),
            Self::Character(c) => write!(f, "${c}"),
            Self::Error(s) => write!(f, "<error: {s}>"),
            // Fixed-text tokens
            Self::LeftParen => write!(f, "("),
            Self::RightParen => write!(f, ")"),
            Self::LeftBracket => write!(f, "["),
            Self::RightBracket => write!(f, "]"),
            Self::LeftBrace => write!(f, "{{"),
            Self::RightBrace => write!(f, "}}"),
            Self::MapOpen => write!(f, "#{{"),
            Self::ListOpen => write!(f, "#("),
            Self::ArrayOpen => write!(f, "#["),
            Self::Assign => write!(f, ":="),
            Self::Caret => write!(f, "^"),
            Self::Semicolon => write!(f, ";"),
            Self::Period => write!(f, "."),
            Self::Bang => write!(f, "!"),
            Self::Pipe => write!(f, "|"),
            Self::PipeGt => write!(f, "|>"),
            Self::Colon => write!(f, ":"),
            Self::DoubleColon => write!(f, "::"),
            Self::Arrow => write!(f, "->"),
            Self::Hash => write!(f, "#"),
            Self::FatArrow => write!(f, "=>"),
            Self::Ellipsis => write!(f, "..."),
            Self::AtPrimitive => write!(f, "@primitive"),
            Self::AtIntrinsic => write!(f, "@intrinsic"),
            Self::AtExpect => write!(f, "@expect"),
            Self::AtUnchecked => write!(f, "@unchecked"),
            Self::At => write!(f, "@"),
            Self::LtLt => write!(f, "<<"),
            Self::GtGt => write!(f, ">>"),
            Self::Eof => write!(f, "the end of the code"),
        }
    }
}

/// Trivia represents non-semantic content like whitespace and comments.
///
/// Preserving trivia enables formatting tools to reconstruct source code
/// exactly, and allows comments to be associated with adjacent tokens.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Trivia {
    /// Whitespace (spaces, tabs, newlines)
    Whitespace(EcoString),

    /// A line comment: `// comment text`
    LineComment(EcoString),

    /// A doc comment: `/// doc text`
    DocComment(EcoString),
}

impl Trivia {
    /// Returns the text content of this trivia.
    #[must_use]
    pub fn as_str(&self) -> &str {
        match self {
            Self::Whitespace(s) | Self::LineComment(s) | Self::DocComment(s) => s,
        }
    }

    /// Returns `true` if this trivia contains a newline.
    #[must_use]
    pub fn contains_newline(&self) -> bool {
        self.as_str().contains('\n')
    }

    /// Returns `true` if this is whitespace.
    #[must_use]
    pub const fn is_whitespace(&self) -> bool {
        matches!(self, Self::Whitespace(_))
    }

    /// Returns `true` if this is a comment.
    #[must_use]
    pub const fn is_comment(&self) -> bool {
        matches!(self, Self::LineComment(_) | Self::DocComment(_))
    }

    /// Returns `true` if this is a doc comment.
    #[must_use]
    pub const fn is_doc_comment(&self) -> bool {
        matches!(self, Self::DocComment(_))
    }
}

/// A token with its source location and surrounding trivia.
///
/// Tokens carry their position in the source file ([`Span`]) and any
/// whitespace or comments that precede or follow them. This enables:
///
/// - Precise error reporting with source locations
/// - Code formatting that preserves comments
/// - IDE features like syntax highlighting
///
/// # Examples
///
/// ```
/// use beamtalk_core::source_analysis::{Token, TokenKind, Span};
///
/// let token = Token::new(TokenKind::Identifier("foo".into()), Span::new(0, 3));
/// assert!(matches!(token.kind(), TokenKind::Identifier(_)));
/// assert_eq!(token.span().len(), 3);
/// ```
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Token {
    kind: TokenKind,
    span: Span,
    leading_trivia: Vec<Trivia>,
    trailing_trivia: Vec<Trivia>,
    /// Set by the lexer on a string literal's first token when the literal
    /// runs over a source line that starts a definition (BT-5726); the
    /// parser warns on it.
    spans_definition_line: bool,
}

impl Token {
    /// Removes and returns the first `count` leading trivia: comments that
    /// belong to the construct before this token.
    pub(crate) fn take_leading_trivia(&mut self, count: usize) -> Vec<Trivia> {
        self.leading_trivia.drain(..count).collect()
    }
}

impl Token {
    /// Creates a new token with no trivia.
    #[must_use]
    pub fn new(kind: TokenKind, span: Span) -> Self {
        Self {
            kind,
            span,
            leading_trivia: Vec::new(),
            trailing_trivia: Vec::new(),
            spans_definition_line: false,
        }
    }

    /// Creates a new token with trivia.
    #[must_use]
    pub fn with_trivia(
        kind: TokenKind,
        span: Span,
        leading_trivia: Vec<Trivia>,
        trailing_trivia: Vec<Trivia>,
    ) -> Self {
        Self {
            kind,
            span,
            leading_trivia,
            trailing_trivia,
            spans_definition_line: false,
        }
    }

    /// `true` if this is the first token of a string literal that runs over
    /// a source line starting a top-level definition (`Object subclass: Foo`
    /// at column 1). Valid (BT-5726), but also what a missing closing quote
    /// looks like when later quotes happen to pair up.
    #[must_use]
    pub fn spans_definition_line(&self) -> bool {
        self.spans_definition_line
    }

    /// Marks this token as [`Self::spans_definition_line`] (the lexer).
    pub(crate) fn set_spans_definition_line(&mut self, spans: bool) {
        self.spans_definition_line = spans;
    }

    /// Returns the kind of this token.
    #[must_use]
    pub fn kind(&self) -> &TokenKind {
        &self.kind
    }

    /// Consumes the token and returns its kind.
    #[must_use]
    pub fn into_kind(self) -> TokenKind {
        self.kind
    }

    /// Takes the kind out of this token, replacing it with `TokenKind::Eof`.
    ///
    /// This allows moving the kind without cloning when the token's span and
    /// trivia still need to remain accessible in the token vec.
    pub(crate) fn take_kind(&mut self) -> TokenKind {
        std::mem::replace(&mut self.kind, TokenKind::Eof)
    }

    /// Returns the source span of this token (excluding trivia).
    #[must_use]
    pub fn span(&self) -> Span {
        self.span
    }

    /// Returns the trivia that precedes this token.
    #[must_use]
    pub fn leading_trivia(&self) -> &[Trivia] {
        &self.leading_trivia
    }

    /// Returns the trivia that follows this token.
    #[must_use]
    pub fn trailing_trivia(&self) -> &[Trivia] {
        &self.trailing_trivia
    }

    /// Sets the leading trivia for this token.
    pub(crate) fn set_leading_trivia(&mut self, trivia: Vec<Trivia>) {
        self.leading_trivia = trivia;
    }

    /// Sets the trailing trivia for this token.
    pub(crate) fn set_trailing_trivia(&mut self, trivia: Vec<Trivia>) {
        self.trailing_trivia = trivia;
    }

    #[cfg(test)]
    /// Returns `true` if this token has any leading comments.
    #[must_use]
    pub fn has_leading_comment(&self) -> bool {
        self.leading_trivia.iter().any(Trivia::is_comment)
    }

    #[cfg(test)]
    /// Returns `true` if this token has any trailing comments.
    #[must_use]
    pub fn has_trailing_comment(&self) -> bool {
        self.trailing_trivia.iter().any(Trivia::is_comment)
    }

    /// Returns `true` if there's a newline in the leading trivia.
    ///
    /// This is useful for determining statement boundaries.
    #[must_use]
    pub fn has_leading_newline(&self) -> bool {
        self.leading_trivia.iter().any(Trivia::contains_newline)
    }

    /// Returns `true` if the leading trivia contains a blank line (2+ newlines
    /// within a single whitespace trivia item).
    ///
    /// Only whitespace trivia is considered — newlines split across a comment
    /// boundary (e.g. `\n // comment \n`) do NOT count as a blank line.
    /// Used by the parser to preserve author-placed blank lines between
    /// statements in method and block bodies.
    #[cfg(test)]
    #[must_use]
    pub fn has_preceding_blank_line(&self) -> bool {
        for trivia in &self.leading_trivia {
            if let Trivia::Whitespace(s) = trivia {
                let mut newline_count = 0;
                for ch in s.as_str().chars() {
                    if ch == '\n' {
                        newline_count += 1;
                        if newline_count >= 2 {
                            return true;
                        }
                    }
                }
            }
        }
        false
    }

    /// Returns `true` if the whitespace trivia before the first comment
    /// contains two or more `\n` characters (a blank line) in the leading
    /// trivia.
    ///
    /// Unlike [`has_preceding_blank_line`] this stops as soon as it sees any
    /// non-whitespace trivia (i.e., the first comment), so a blank line that
    /// appears *between* two leading comments does **not** count.
    ///
    /// Used by the parser to distinguish a blank line that separates statements
    /// from a blank line that appears inside a block of assertion comments.
    #[must_use]
    pub fn has_blank_line_before_first_comment(&self) -> bool {
        for trivia in &self.leading_trivia {
            match trivia {
                Trivia::Whitespace(s) => {
                    let newline_count = s.chars().filter(|&c| c == '\n').count();
                    if newline_count >= 2 {
                        return true;
                    }
                }
                _ => {
                    // First non-whitespace trivia (a comment): stop looking.
                    return false;
                }
            }
        }
        false
    }

    /// Returns the indentation level (number of characters after the last
    /// newline in the leading trivia). Returns `None` if there is no leading newline.
    ///
    /// Used by the parser to detect class body boundaries: when a token
    /// starts at column 0 after a newline, it is outside the class body.
    ///
    /// All trivia (whitespace, comments, etc.) after the newline contributes to
    /// the column count, ensuring comments don't incorrectly reset indentation to 0.
    #[must_use]
    pub fn indentation_after_newline(&self) -> Option<usize> {
        // Find the last newline in leading trivia and compute the column offset
        // from that newline to the token start, counting all trivia (whitespace,
        // comments, etc.) that appears between the newline and the token.
        let mut found_newline = false;
        let mut column = 0;

        for trivia in &self.leading_trivia {
            let s = trivia.as_str();
            if let Some(pos) = s.rfind('\n') {
                // Reset — this newline is the most recent
                found_newline = true;
                column = s[pos + 1..].len();
            } else if found_newline {
                // All trivia after the last newline contributes to the column
                column += s.len();
            }
        }

        if found_newline { Some(column) } else { None }
    }

    /// Returns the number of characters after the last newline across all leading
    /// trivia. Returns `None` if there is no leading newline.
    ///
    /// This is useful for detecting tokens at column 0 (no indentation) to
    /// distinguish class body members from trailing top-level expressions.
    #[must_use]
    pub fn leading_indent(&self) -> Option<usize> {
        // Walk characters in reverse across all trivia to find the last newline.
        // The number of characters between that newline and the token is the indent.
        let mut indent = 0usize;

        for trivia in self.leading_trivia.iter().rev() {
            for ch in trivia.as_str().chars().rev() {
                if ch == '\n' {
                    return Some(indent);
                }
                indent += 1;
            }
        }

        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn token_kind_display() {
        assert_eq!(TokenKind::Identifier("foo".into()).to_string(), "foo");
        assert_eq!(TokenKind::Integer("42".into()).to_string(), "42");
        assert_eq!(TokenKind::String("hello".into()).to_string(), "\"hello\"");
        assert_eq!(TokenKind::Symbol("sym".into()).to_string(), "#sym");
        assert_eq!(TokenKind::Keyword("at:".into()).to_string(), "at:");
        assert_eq!(TokenKind::BinarySelector("+".into()).to_string(), "+");
        assert_eq!(TokenKind::Arrow.to_string(), "->"); // ADR 0047
        assert_eq!(TokenKind::FatArrow.to_string(), "=>");
        assert_eq!(TokenKind::Assign.to_string(), ":=");
        assert_eq!(TokenKind::Caret.to_string(), "^");
        assert_eq!(TokenKind::AtPrimitive.to_string(), "@primitive");
        assert_eq!(TokenKind::AtIntrinsic.to_string(), "@intrinsic");
    }

    #[test]
    fn token_kind_predicates() {
        // is_literal: excludes identifiers (they reference values, not literals)
        assert!(!TokenKind::Identifier("x".into()).is_literal());
        assert!(TokenKind::Integer("1".into()).is_literal());
        assert!(TokenKind::Float("3.14".into()).is_literal());
        assert!(TokenKind::String("hello".into()).is_literal());
        assert!(TokenKind::Symbol("sym".into()).is_literal());
        assert!(TokenKind::Character('a').is_literal());
        assert!(!TokenKind::Keyword("at:".into()).is_literal());

        // is_identifier
        assert!(TokenKind::Identifier("foo".into()).is_identifier());
        assert!(!TokenKind::Integer("1".into()).is_identifier());

        // is_selector
        assert!(TokenKind::Keyword("at:".into()).is_selector());
        assert!(TokenKind::BinarySelector("+".into()).is_selector());
        assert!(TokenKind::Arrow.is_selector()); // Arrow is a binary selector (ADR 0047)
        assert!(!TokenKind::Identifier("x".into()).is_selector());

        // is_delimiter
        assert!(TokenKind::LeftParen.is_delimiter());
        assert!(TokenKind::RightBracket.is_delimiter());
        assert!(!TokenKind::Semicolon.is_delimiter());

        // is_eof, is_error
        assert!(TokenKind::Eof.is_eof());
        assert!(TokenKind::Error("bad".into()).is_error());
    }

    #[test]
    fn token_creation_and_accessors() {
        let token = Token::new(TokenKind::Identifier("foo".into()), Span::new(0, 3));

        assert!(matches!(token.kind(), TokenKind::Identifier(s) if s == "foo"));
        assert_eq!(token.span().start(), 0);
        assert_eq!(token.span().end(), 3);
        assert!(token.leading_trivia().is_empty());
        assert!(token.trailing_trivia().is_empty());
    }

    #[test]
    fn token_with_trivia() {
        let leading = vec![Trivia::Whitespace("  ".into())];
        let trailing = vec![Trivia::LineComment("// comment".into())];

        let token = Token::with_trivia(
            TokenKind::Integer("42".into()),
            Span::new(2, 4),
            leading,
            trailing,
        );

        assert_eq!(token.leading_trivia().len(), 1);
        assert_eq!(token.trailing_trivia().len(), 1);
        assert!(!token.has_leading_comment());
        assert!(token.has_trailing_comment());
    }

    #[test]
    fn trivia_predicates() {
        let ws = Trivia::Whitespace("  \n  ".into());
        let comment = Trivia::LineComment("// note".into());

        assert!(ws.is_whitespace());
        assert!(!ws.is_comment());
        assert!(ws.contains_newline());

        assert!(!comment.is_whitespace());
        assert!(comment.is_comment());
        assert!(!comment.contains_newline());
    }

    #[test]
    fn token_indentation_after_newline() {
        // No newline → None
        let no_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(2, 3),
            vec![Trivia::Whitespace("  ".into())],
            vec![],
        );
        assert_eq!(no_newline.indentation_after_newline(), None);

        // Newline then column 0 → Some(0)
        let at_col_0 = Token::with_trivia(
            TokenKind::Identifier("Foo".into()),
            Span::new(10, 13),
            vec![Trivia::Whitespace("\n".into())],
            vec![],
        );
        assert_eq!(at_col_0.indentation_after_newline(), Some(0));

        // Newline then 2 spaces → Some(2)
        let indented = Token::with_trivia(
            TokenKind::Identifier("count".into()),
            Span::new(20, 25),
            vec![Trivia::Whitespace("\n  ".into())],
            vec![],
        );
        assert_eq!(indented.indentation_after_newline(), Some(2));

        // Multiple newlines — uses last one
        let multi_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![Trivia::Whitespace("\n\n    ".into())],
            vec![],
        );
        assert_eq!(multi_newline.indentation_after_newline(), Some(4));

        // Comment trivia after newline should NOT reset to column 0
        let with_comment = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![
                Trivia::Whitespace("\n  ".into()),
                Trivia::LineComment("// note".into()),
            ],
            vec![],
        );
        assert_ne!(with_comment.indentation_after_newline(), Some(0));
        assert_eq!(with_comment.indentation_after_newline(), Some(9)); // 2 spaces + 7 char comment
    }

    #[test]
    fn token_leading_newline_detection() {
        let no_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(2, 3),
            vec![Trivia::Whitespace("  ".into())],
            vec![],
        );
        assert!(!no_newline.has_leading_newline());

        let with_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(5, 6),
            vec![Trivia::Whitespace("\n  ".into())],
            vec![],
        );
        assert!(with_newline.has_leading_newline());
    }

    #[test]
    fn token_preceding_blank_line_detection() {
        // No newline → no blank line
        let no_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![Trivia::Whitespace("  ".into())],
            vec![],
        );
        assert!(!no_newline.has_preceding_blank_line());

        // Single newline → no blank line
        let one_newline = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![Trivia::Whitespace("\n  ".into())],
            vec![],
        );
        assert!(!one_newline.has_preceding_blank_line());

        // Two newlines → blank line
        let two_newlines = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![Trivia::Whitespace("\n\n  ".into())],
            vec![],
        );
        assert!(two_newlines.has_preceding_blank_line());

        // Three newlines → still just one blank line (detected as true)
        let three_newlines = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![Trivia::Whitespace("\n\n\n  ".into())],
            vec![],
        );
        assert!(three_newlines.has_preceding_blank_line());

        // Newlines across separate trivia items (split by comment) → NOT a blank line
        let split_trivia = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![
                Trivia::Whitespace("\n".into()),
                Trivia::LineComment("// comment".into()),
                Trivia::Whitespace("\n  ".into()),
            ],
            vec![],
        );
        assert!(!split_trivia.has_preceding_blank_line());

        // Blank line BEFORE a comment → IS a blank line
        let blank_then_comment = Token::with_trivia(
            TokenKind::Identifier("x".into()),
            Span::new(0, 1),
            vec![
                Trivia::Whitespace("\n\n".into()),
                Trivia::LineComment("// comment".into()),
                Trivia::Whitespace("\n  ".into()),
            ],
            vec![],
        );
        assert!(blank_then_comment.has_preceding_blank_line());
    }

    #[test]
    fn token_blank_line_before_first_comment() {
        let span = Span::new(0, 1);
        let kind = TokenKind::Identifier("x".into());

        // No trivia at all → false
        let empty = Token::with_trivia(kind.clone(), span, vec![], vec![]);
        assert!(!empty.has_blank_line_before_first_comment());

        // Single newline before a comment → not a blank line
        let one_newline_then_comment = Token::with_trivia(
            kind.clone(),
            span,
            vec![
                Trivia::Whitespace("\n".into()),
                Trivia::LineComment("// assertion".into()),
            ],
            vec![],
        );
        assert!(!one_newline_then_comment.has_blank_line_before_first_comment());

        // Two newlines before a comment → blank line (true)
        let two_newlines_then_comment = Token::with_trivia(
            kind.clone(),
            span,
            vec![
                Trivia::Whitespace("\n\n".into()),
                Trivia::LineComment("// description".into()),
            ],
            vec![],
        );
        assert!(two_newlines_then_comment.has_blank_line_before_first_comment());

        // Comment first, then blank line → false (blank line is after first comment)
        let comment_then_blank = Token::with_trivia(
            kind.clone(),
            span,
            vec![
                Trivia::LineComment("// assertion".into()),
                Trivia::Whitespace("\n\n".into()),
            ],
            vec![],
        );
        assert!(!comment_then_blank.has_blank_line_before_first_comment());

        // Blank line between two comments → false (stops at first comment)
        let blank_between_comments = Token::with_trivia(
            kind.clone(),
            span,
            vec![
                Trivia::Whitespace("\n".into()),
                Trivia::LineComment("// => 7".into()),
                Trivia::Whitespace("\n\n".into()),
                Trivia::LineComment("// description".into()),
                Trivia::Whitespace("\n".into()),
            ],
            vec![],
        );
        assert!(!blank_between_comments.has_blank_line_before_first_comment());

        // Two newlines with no comment → true (blank line before token itself)
        let two_newlines_no_comment = Token::with_trivia(
            kind.clone(),
            span,
            vec![Trivia::Whitespace("\n\n  ".into())],
            vec![],
        );
        assert!(two_newlines_no_comment.has_blank_line_before_first_comment());
    }

    #[test]
    fn token_kind_display_complete() {
        // Additional display tests for full coverage
        assert_eq!(TokenKind::Float("3.14".into()).to_string(), "3.14");
        assert_eq!(
            TokenKind::String("Hello, {name}!".into()).to_string(),
            "\"Hello, {name}!\""
        );
        assert_eq!(TokenKind::Character('a').to_string(), "$a");
        assert_eq!(
            TokenKind::Error("unexpected".into()).to_string(),
            "<error: unexpected>"
        );
        assert_eq!(TokenKind::LeftBrace.to_string(), "{");
        assert_eq!(TokenKind::RightBrace.to_string(), "}");
        assert_eq!(TokenKind::Pipe.to_string(), "|");
        assert_eq!(TokenKind::PipeGt.to_string(), "|>");
        assert_eq!(TokenKind::Colon.to_string(), ":");
        assert_eq!(TokenKind::Hash.to_string(), "#");
        assert_eq!(TokenKind::Eof.to_string(), "the end of the code");
    }

    #[test]
    fn token_kind_as_str() {
        // Tokens with string content
        assert_eq!(TokenKind::Identifier("foo".into()).as_str(), Some("foo"));
        assert_eq!(TokenKind::Integer("42".into()).as_str(), Some("42"));
        assert_eq!(TokenKind::Float("3.14".into()).as_str(), Some("3.14"));
        assert_eq!(TokenKind::String("hello".into()).as_str(), Some("hello"));
        assert_eq!(TokenKind::Symbol("sym".into()).as_str(), Some("sym"));
        assert_eq!(TokenKind::Keyword("at:".into()).as_str(), Some("at:"));
        assert_eq!(TokenKind::BinarySelector("+".into()).as_str(), Some("+"));
        assert_eq!(TokenKind::Error("bad".into()).as_str(), Some("bad"));

        // Tokens without string content
        assert_eq!(TokenKind::Character('x').as_str(), None);
        assert_eq!(TokenKind::LeftParen.as_str(), None);
        assert_eq!(TokenKind::Assign.as_str(), None);
        assert_eq!(TokenKind::Eof.as_str(), None);
    }

    #[test]
    fn token_into_kind() {
        let token = Token::new(TokenKind::Integer("42".into()), Span::new(0, 2));
        let kind = token.into_kind();
        assert!(matches!(kind, TokenKind::Integer(s) if s == "42"));
    }

    #[test]
    fn token_set_trivia() {
        let mut token = Token::new(TokenKind::Identifier("x".into()), Span::new(0, 1));
        assert!(token.leading_trivia().is_empty());
        assert!(token.trailing_trivia().is_empty());

        token.set_leading_trivia(vec![Trivia::Whitespace("  ".into())]);
        token.set_trailing_trivia(vec![Trivia::LineComment("// note".into())]);

        assert_eq!(token.leading_trivia().len(), 1);
        assert_eq!(token.trailing_trivia().len(), 1);
    }
}
