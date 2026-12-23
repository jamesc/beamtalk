// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Lexical analysis for Beamtalk source code.
//!
//! This module converts source text into a stream of [`Token`]s. The lexer
//! is hand-written for maximum control over error recovery and IDE features.
//!
//! # Design Principles
//!
//! - **Error recovery**: Never panic on malformed input; emit [`TokenKind::Error`]
//! - **Trivia preservation**: Track whitespace and comments for formatting tools
//! - **Precise spans**: Every token carries its exact source location
//!
//! # Example
//!
//! ```
//! use beamtalk_core::source_analysis::{Lexer, TokenKind};
//!
//! let tokens: Vec<_> = Lexer::new("x + 1").collect();
//! assert_eq!(tokens.len(), 3); // x, +, 1 (EOF excluded from iterator)
//! ```

use std::iter::Peekable;
use std::str::CharIndices;

use ecow::EcoString;

use super::parser::MAX_NESTING_DEPTH;
use super::{Span, Token, TokenKind, Trivia};

/// A lexer that tokenizes Beamtalk source code.
///
/// The lexer produces tokens with their source spans and attached trivia
/// (whitespace and comments). It implements [`Iterator`] for easy consumption.
///
/// # Error Recovery
///
/// The lexer never fails completely. Unknown characters and unterminated
/// strings produce [`TokenKind::Error`] tokens, allowing parsing to continue.
pub struct Lexer<'src> {
    /// The source text being lexed.
    source: &'src str,
    /// Character iterator with byte positions.
    chars: Peekable<CharIndices<'src>>,
    /// Current byte position in source.
    position: usize,
    /// Pending trivia to attach to the next token.
    pending_trivia: Vec<Trivia>,
    /// Buffered tokens from string interpolation (drained before lexing more).
    pending_tokens: Vec<Token>,
    /// Override span for the current token (used for `StringStart`).
    override_span: Option<Span>,
    /// See [`ShortSpan`].
    short_spans: Vec<ShortSpan>,
    /// How many string interpolations this lexer is nested inside: each
    /// interpolation body is lexed by a sub-lexer, so it is bounded by
    /// [`MAX_NESTING_DEPTH`] (BT-5181).
    interpolation_depth: usize,
    /// Byte offset the lexer may not read past: the source length, or while
    /// a string literal is open the start of the next definition-header line
    /// (see [`Self::lex_string`]). The peek and advance helpers stop here as
    /// if it were end of input.
    fence: usize,
    /// Byte offsets of the lines that start a top-level class or protocol
    /// definition (see [`is_definition_header`]), computed on first use.
    definition_headers: Option<Vec<usize>>,
    /// The open string literal's start and the lexer position just after its
    /// opening quote, so an unterminated string can rewind (BT-5182).
    open_string: Option<(u32, SavedPosition<'src>)>,
    /// Whether a string literal stops at a definition header (the recovery
    /// in [`Self::lex_string`]); [`HeaderMode::AsWritten`] for the probe of
    /// [`Self::file_closes_every_string`].
    header_mode: HeaderMode,
    /// Set when the last string literal was stopped by a definition header.
    string_stopped_at_header: bool,
    /// Set when the string literal just lexed was read over a definition
    /// header; [`Self::lex_token`] marks its token
    /// ([`Token::spans_definition_line`]).
    string_read_over_header: bool,
    /// Set when a top-level string literal (not one inside an interpolation
    /// body) reached end of input still open: the answer of the probe in
    /// [`Self::file_closes_every_string`].
    left_string_open: bool,
    /// Memo for [`Self::file_closes_every_string`]; a sub-lexer starts with
    /// its parent's answer.
    closes_every_string: Option<bool>,
    /// The whole file this lexer's source is a slice of, and the slice's
    /// offset in it: a sub-lexer for an interpolation body reports line and
    /// column numbers in the file, not in the body.
    origin: &'src str,
    origin_offset: usize,
    /// Memo for [`Self::line_col`]: a byte offset in `origin`, its 0-based
    /// line, and that line's start offset. Lookups usually move forward, so
    /// counting resumes from here instead of from the start of the file.
    line_memo: (usize, usize, usize),
}

/// How a string literal reads over a line that starts a top-level
/// definition (BT-5726). Mirrored by `header_mode()` in
/// `beamtalk_repl_editor_context.erl`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum HeaderMode {
    /// Stop there first: the recovery for a missing closing quote
    /// ([`Lexer::lex_string`]).
    Recover,
    /// Read on, as written: the probe of [`Lexer::file_closes_every_string`].
    AsWritten,
}

/// A saved lexer position: the byte offset and the character iterator.
type SavedPosition<'src> = (usize, Peekable<CharIndices<'src>>);

/// The message prefix of every lexer error for a literal or comment that is
/// still open where the input ends (BT-5182). The REPL reads such input as
/// incomplete and asks for another line; see [`is_unterminated_error`].
const UNTERMINATED_PREFIX: &str = "unterminated ";

/// The diagnostic for a `/*` in source: block comments were removed from the
/// language (BT-5229).
pub(crate) const BLOCK_COMMENT_MESSAGE: &str =
    "block comments are not supported; use `//` on each line";

/// `true` if a [`TokenKind::Error`] carries a human-readable message (an
/// English sentence starting with a lowercase letter, e.g. "single-quoted
/// strings are no longer supported...") rather than a raw source fragment
/// (an unknown character, or `$` at end of input).
#[must_use]
pub(crate) fn is_message_error(text: &str) -> bool {
    text.starts_with(|c: char| c.is_ascii_lowercase())
}

/// `true` if a [`TokenKind::Error`] message reports an unterminated string
/// literal, the one family of lexer errors that more input
/// can fix.
#[must_use]
pub(crate) fn is_unterminated_error(message: &str) -> bool {
    message.starts_with(UNTERMINATED_PREFIX)
}

/// The message prefix of the error for a string literal the header recovery
/// of [`Lexer::lex_string`] stopped at a definition line (BT-5726); see
/// [`is_header_stopped_string_error`].
const HEADER_STOPPED_PREFIX: &str = "string literal starting at line ";

/// `true` if a [`TokenKind::Error`] message reports a string literal stopped
/// at a definition header (`string literal starting at line L, column C is
/// not closed before the definition on line M`).
///
/// That recovery runs only when the input, read as written, leaves a string
/// open at its end ([`leaves_string_open`]), so a closing quote typed later
/// can still close the string: the REPL reads such input as incomplete and
/// asks for another line, as for an unterminated string (BT-5778).
#[must_use]
pub(crate) fn is_header_stopped_string_error(message: &str) -> bool {
    message.starts_with(HEADER_STOPPED_PREFIX)
}

/// `true` if `source`, read as written (a string literal reads over every
/// definition-header line, with no recovery), leaves a top-level string
/// literal open at its end: a later closing `"` would close it.
///
/// The REPL shows its open-string continuation prompt while this holds
/// (BT-5778); [`Lexer::file_closes_every_string`] is its negation for a whole
/// file.
#[must_use]
pub fn leaves_string_open(source: &str) -> bool {
    let mut probe = Lexer::new(source);
    probe.header_mode = HeaderMode::AsWritten;
    while !probe.lex_token().kind().is_eof() {}
    probe.left_string_open
}

/// `line` as the REPL adds it to an entry whose lines so far are
/// `entry_so_far` (empty for the first line), BT-5836.
///
/// Whitespace inside an open string literal is part of the string, so it is
/// kept: leading whitespace while `entry_so_far` leaves a string open, and
/// trailing whitespace while the entry with `line` added does. Everything
/// else is trimmed, as REPL input always was. Commands and blank lines are
/// still recognised on the trimmed line by the caller. Only `"` strings
/// count: whitespace inside an open quoted symbol (`#'...'`) is trimmed.
/// The whitespace character of a trailing space character literal (`$ `)
/// is kept too (BT-5846).
#[must_use]
pub fn entry_line<'a>(entry_so_far: &str, line: &'a str) -> &'a str {
    let in_string = !entry_so_far.is_empty() && leaves_string_open(entry_so_far);
    let line = if in_string { line } else { line.trim_start() };
    let entry = if entry_so_far.is_empty() {
        line.to_owned()
    } else {
        format!("{entry_so_far}\n{line}")
    };
    if leaves_string_open(&entry) {
        return line;
    }
    let trimmed = line.trim_end();
    // `$ ` is the space character literal: trimmed to a bare `$` it would
    // read the next line's newline as its character (BT-5846), so the one
    // whitespace character after a bare `$` is kept.
    if trimmed.ends_with('$') && trimmed.len() < line.len() {
        let entry = format!("{}{trimmed}", &entry[..entry.len() - line.len()]);
        if ends_with_bare_character_literal(&entry) {
            let literal_len = line[trimmed.len()..]
                .chars()
                .next()
                .map_or(0, char::len_utf8);
            return &line[..trimmed.len() + literal_len];
        }
    }
    trimmed
}

/// `true` if `source` ends in a `$` with no character after it (the lexer's
/// `$` error token at end of input).
fn ends_with_bare_character_literal(source: &str) -> bool {
    lex(source)
        .last()
        .is_some_and(|token| matches!(token.kind(), TokenKind::Error(text) if text == "$"))
}

/// The character the escape `\c` stands for in a string or character
/// literal: the one escape table both share (ADR 0138, BT-5182). `\r` (CR),
/// `\n` (LF), `\t` (TAB), `\\` (backslash), `\"` (quote), `\0` (exactly
/// NUL, no octal continuation), and `\{` / `\}` (literal braces, which in a
/// string keep a brace from opening an interpolation). `None` for any other
/// character: an unknown escape is a compile error in both literals.
fn escaped_char(c: char) -> Option<char> {
    match c {
        'r' => Some('\r'),
        'n' => Some('\n'),
        't' => Some('\t'),
        '\\' => Some('\\'),
        '"' => Some('"'),
        '0' => Some('\0'),
        '{' => Some('{'),
        '}' => Some('}'),
        _ => None,
    }
}

/// The byte-order mark a UTF-8 file may begin with; the lexer skips it.
pub(crate) const BYTE_ORDER_MARK: char = '\u{FEFF}';

/// `true` if `line` (the text of one source line, from column 1) starts a
/// top-level class or protocol definition: optional `abstract` / `sealed` /
/// `typed` / `internal` modifiers, a superclass name (optionally
/// package-qualified, `json@Parser`, and with type arguments, `Collection(E)`),
/// then `subclass:`; or `Protocol define:`. The textual twin of the parser's
/// `is_at_class_definition` / `is_at_protocol_definition`, used where no
/// tokens exist yet: a string missing its closing quote stops at such a
/// line so the definitions after it still parse (BT-5182, BT-5726). Only a header at
/// column 1 counts, which is where every definition in a file starts.
/// `parser::tests::lexer_recovery_tests::definition_header_agrees_with_parser`
/// holds the two predicates to the same verdict on a table of lines and on
/// every line of the stdlib and examples.
pub(super) fn is_definition_header(line: &str) -> bool {
    fn identifier(s: &str) -> Option<(&str, &str)> {
        let first = s.chars().next()?;
        if !(first.is_ascii_alphabetic() || first == '_') {
            return None;
        }
        let end = s
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
            .unwrap_or(s.len());
        Some((&s[..end], &s[end..]))
    }
    fn skip_blanks(s: &str) -> &str {
        s.trim_start_matches([' ', '\t'])
    }

    let mut rest = line;
    let Some((mut name, mut after)) = identifier(rest) else {
        return false;
    };
    if name == "Protocol" {
        return skip_blanks(after).starts_with("define:");
    }
    while matches!(name, "abstract" | "sealed" | "typed" | "internal") {
        rest = skip_blanks(after);
        let Some(next) = identifier(rest) else {
            return false;
        };
        (name, after) = next;
    }
    rest = after;
    // Package qualifier: `json@Parser`
    if let Some(qualified) = rest.strip_prefix('@') {
        let Some((_, after_class)) = identifier(qualified) else {
            return false;
        };
        rest = after_class;
    }
    // Superclass type arguments: `Collection(E)`, `Mapping(K, Seq(V))`
    if rest.starts_with('(') {
        let mut depth = 0usize;
        let mut end = None;
        for (i, c) in rest.char_indices() {
            match c {
                '(' => depth += 1,
                ')' => {
                    depth -= 1;
                    if depth == 0 {
                        end = Some(i + 1);
                        break;
                    }
                }
                '\n' => return false,
                _ => {}
            }
        }
        let Some(end) = end else {
            return false;
        };
        rest = &rest[end..];
    }
    skip_blanks(rest).starts_with("subclass:")
}

impl std::fmt::Debug for Lexer<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Lexer")
            .field("position", &self.position)
            .field("remaining", &self.source.get(self.position..).unwrap_or(""))
            .finish()
    }
}

impl<'src> Lexer<'src> {
    /// Creates a new lexer for the given source text.
    #[must_use]
    pub fn new(source: &'src str) -> Self {
        let mut lexer = Self {
            source,
            chars: source.char_indices().peekable(),
            position: 0,
            pending_trivia: Vec::new(),
            pending_tokens: Vec::new(),
            override_span: None,
            short_spans: Vec::new(),
            interpolation_depth: 0,
            fence: source.len(),
            definition_headers: None,
            open_string: None,
            header_mode: HeaderMode::Recover,
            string_stopped_at_header: false,
            string_read_over_header: false,
            left_string_open: false,
            closes_every_string: None,
            origin: source,
            origin_offset: 0,
            line_memo: (0, 0, 0),
        };
        // A byte-order mark is not part of the program (BT-5182). Spans stay
        // offsets into `source`, so the first token starts after it.
        if source.starts_with(BYTE_ORDER_MARK) {
            lexer.advance();
        }
        lexer
    }

    /// A lexer for an interpolation body: `source` is the slice of this
    /// lexer's source at `offset`, one nesting level deeper.
    fn sub_lexer(&self, source: &'src str, offset: u32) -> Self {
        let mut sub = Self::new(source);
        sub.interpolation_depth = self.interpolation_depth + 1;
        sub.header_mode = self.header_mode;
        sub.closes_every_string = self.closes_every_string;
        sub.origin = self.origin;
        sub.origin_offset = self.origin_offset + offset as usize;
        sub
    }

    /// Peeks at the next character without consuming it.
    fn peek_char(&mut self) -> Option<char> {
        let fence = self.fence;
        self.chars
            .peek()
            .filter(|&&(pos, _)| pos < fence)
            .map(|&(_, c)| c)
    }

    /// Peeks `n+1` characters ahead without consuming (n=0 is same as `peek_char`,
    /// n=1 returns the second character, n=2 the third, etc.).
    fn peek_char_n(&self, n: usize) -> Option<char> {
        let mut iter = self.chars.clone();
        for _ in 0..n {
            iter.next();
        }
        iter.next()
            .filter(|&(pos, _)| pos < self.fence)
            .map(|(_, c)| c)
    }

    /// Consumes the next character and returns it.
    fn advance(&mut self) -> Option<char> {
        self.peek_char()?;
        let (pos, c) = self.chars.next()?;
        self.position = pos + c.len_utf8();
        Some(c)
    }

    /// Saves the current lexer position (both byte offset and iterator state)
    /// so it can be restored later with `restore_position`.
    fn save_position(&self) -> SavedPosition<'src> {
        (self.position, self.chars.clone())
    }

    /// Restores a previously saved lexer position.
    fn restore_position(&mut self, saved: SavedPosition<'src>) {
        self.position = saved.0;
        self.chars = saved.1;
    }

    /// `true` if the next characters end the current line: `\n`, or the
    /// `\r\n` of a CRLF line ending.
    fn at_line_end(&self) -> bool {
        match self.peek_char_n(0) {
            Some('\n') => true,
            Some('\r') => self.peek_char_n(1) == Some('\n'),
            _ => false,
        }
    }

    /// Consumes the rest of the current line, stopping before its line
    /// ending (`\n` or `\r\n`), which is never part of the consumed text.
    fn advance_to_line_end(&mut self) {
        while self.peek_char().is_some() && !self.at_line_end() {
            self.advance();
        }
    }

    /// The start offset of the first definition-header line (see
    /// [`is_definition_header`]) that begins after byte `offset`.
    fn next_definition_header_after(&mut self, offset: usize) -> Option<usize> {
        let source = self.source;
        let headers = self.definition_headers.get_or_insert_with(|| {
            std::iter::once(0)
                .chain(source.match_indices('\n').map(|(i, _)| i + 1))
                .filter(|&start| is_definition_header(&source[start..]))
                .collect()
        });
        let index = headers.partition_point(|&start| start <= offset);
        headers.get(index).copied()
    }

    /// The 1-based line and column (in characters) of byte `offset` of this
    /// lexer's source, counted in the whole file.
    fn line_col(&mut self, offset: u32) -> (usize, usize) {
        let target = self.origin_offset + offset as usize;
        let (mut at, mut line, mut line_start) = self.line_memo;
        if target < at {
            (at, line, line_start) = (0, 0, 0);
        }
        for (i, b) in self.origin.as_bytes()[at..target].iter().enumerate() {
            if *b == b'\n' {
                line += 1;
                line_start = at + i + 1;
            }
        }
        at = target;
        self.line_memo = (at, line, line_start);
        // A leading byte-order mark is skipped, so it takes no column.
        let column_start = if line_start == 0 && self.origin.starts_with(BYTE_ORDER_MARK) {
            BYTE_ORDER_MARK.len_utf8()
        } else {
            line_start
        };
        let column = self.origin[column_start..target].chars().count();
        (line + 1, column + 1)
    }

    /// The error for a `construct` (e.g. "string literal") opened at `start`
    /// and never closed, which `closer` would close.
    fn unterminated_error(&mut self, construct: &str, start: u32, closer: &str) -> TokenKind {
        let (line, column) = self.line_col(start);
        TokenKind::Error(EcoString::from(format!(
            "{UNTERMINATED_PREFIX}{construct} starting at line {line}, column {column}: \
             add a closing {closer}"
        )))
    }

    /// Consumes characters while the predicate is true.
    fn advance_while(&mut self, predicate: impl Fn(char) -> bool) {
        while self.peek_char().is_some_and(&predicate) {
            self.advance();
        }
    }

    /// Returns the current byte position.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "source files over 4GB are not supported"
    )]
    fn current_position(&self) -> u32 {
        self.position as u32
    }

    /// Creates a span from start to current position.
    fn span_from(&self, start: u32) -> Span {
        Span::new(start, self.current_position())
    }

    /// Extracts source text for a span.
    fn text_for(&self, span: Span) -> &'src str {
        &self.source[span.as_range()]
    }

    /// Skips whitespace and comments, collecting them as trivia.
    fn skip_trivia(&mut self) {
        loop {
            match self.peek_char() {
                Some(' ' | '\t' | '\r' | '\n') => {
                    let start = self.current_position();
                    self.advance_while(|c| matches!(c, ' ' | '\t' | '\r' | '\n'));
                    let text = self.text_for(self.span_from(start));
                    self.pending_trivia
                        .push(Trivia::Whitespace(EcoString::from(text)));
                }
                Some('/')
                    if self.peek_char_n(1) == Some('/')
                        && self.peek_char_n(2) == Some('/')
                        && self.peek_char_n(3) != Some('/') =>
                {
                    self.lex_doc_comment();
                }
                Some('/') if self.peek_char_n(1) == Some('/') => {
                    self.lex_line_comment();
                }
                Some('/') if self.peek_char_n(1) == Some('*') => {
                    // Return to `lex_token` so the error token is emitted.
                    self.lex_block_comment_opener();
                    break;
                }
                _ => break,
            }
        }
    }

    /// Lexes a line comment: `// ...`, up to but not including the line
    /// ending, so a CRLF file's `\r` stays out of the comment text.
    fn lex_line_comment(&mut self) {
        let start = self.current_position();
        self.advance(); // /
        self.advance(); // /
        self.advance_to_line_end();
        let text = self.text_for(self.span_from(start));
        self.pending_trivia
            .push(Trivia::LineComment(EcoString::from(text)));
    }

    /// Lexes a doc comment: `/// ...`
    ///
    /// Only exactly three slashes count as a doc comment.
    /// Four or more slashes (`////...`) are regular line comments.
    fn lex_doc_comment(&mut self) {
        let start = self.current_position();
        self.advance(); // /
        self.advance(); // /
        self.advance(); // /
        self.advance_to_line_end();
        let text = self.text_for(self.span_from(start));
        self.pending_trivia
            .push(Trivia::DocComment(EcoString::from(text)));
    }

    /// Handles a stray `/*`: block comments are not part of the language
    /// (BT-5229). Emits one error token covering the `/*` to the end of its
    /// line and resumes on the next line, so one stray opener cannot swallow
    /// the definitions after it.
    fn lex_block_comment_opener(&mut self) {
        let start = self.current_position();
        self.advance_to_line_end();
        let span = self.span_from(start);
        let leading_trivia = std::mem::take(&mut self.pending_trivia);
        self.pending_tokens.push(Token::with_trivia(
            TokenKind::Error(EcoString::from(BLOCK_COMMENT_MESSAGE)),
            span,
            leading_trivia,
            Vec::new(),
        ));
    }

    /// Lexes the next token.
    fn lex_token(&mut self) -> Token {
        // Drain buffered tokens from string interpolation first
        if let Some(token) = self.pending_tokens.pop() {
            return token;
        }

        self.skip_trivia();

        // Check again after skip_trivia — a stray `/*` pushes an error token.
        if let Some(token) = self.pending_tokens.pop() {
            return token;
        }

        let leading_trivia = std::mem::take(&mut self.pending_trivia);

        let start = self.current_position();

        let kind = match self.peek_char() {
            None => TokenKind::Eof,
            Some(c) => self.lex_token_kind(c, start),
        };

        let whole = self.span_from(start);
        let span = self.override_span.take().unwrap_or(whole);
        if span != whole && matches!(kind, TokenKind::Error(_)) {
            self.short_spans.push(ShortSpan { span, whole });
        }

        // Collect trailing trivia (whitespace on same line, up to newline)
        self.collect_trailing_trivia();
        let mut trailing_trivia = std::mem::take(&mut self.pending_trivia);

        // An interpolated string was lexed into a run of tokens, `kind` the
        // first; the trivia just collected follows the *last* one (`StringEnd`),
        // which is where the parser reads an end-of-line comment (BT-6302).
        // The first token, whose own end is mid-string, keeps none.
        if let Some(last) = self.pending_tokens.first_mut() {
            last.set_trailing_trivia(std::mem::take(&mut trailing_trivia));
        }

        let mut token = Token::with_trivia(kind, span, leading_trivia, trailing_trivia);
        // Only a string literal's first token is marked: a re-read string
        // that comes back as an error already carries its diagnostic.
        let read_over_header = std::mem::take(&mut self.string_read_over_header);
        token.set_spans_definition_line(
            read_over_header
                && matches!(
                    token.kind(),
                    TokenKind::String(_) | TokenKind::StringStart(_)
                ),
        );
        token
    }

    /// Collects trailing trivia (same-line whitespace and comments).
    fn collect_trailing_trivia(&mut self) {
        loop {
            match self.peek_char() {
                Some(' ' | '\t') => {
                    let start = self.current_position();
                    self.advance_while(|c| matches!(c, ' ' | '\t'));
                    let text = self.text_for(self.span_from(start));
                    self.pending_trivia
                        .push(Trivia::Whitespace(EcoString::from(text)));
                }
                Some('/')
                    if self.peek_char_n(1) == Some('/')
                        && self.peek_char_n(2) == Some('/')
                        && self.peek_char_n(3) != Some('/') =>
                {
                    self.lex_doc_comment();
                    break; // Doc comment ends trailing trivia
                }
                Some('/') if self.peek_char_n(1) == Some('/') => {
                    self.lex_line_comment();
                    break; // Line comment ends trailing trivia
                }
                _ => break,
            }
        }
    }

    /// Lexes a token kind based on the first character.
    #[allow(clippy::too_many_lines)]
    fn lex_token_kind(&mut self, c: char, start: u32) -> TokenKind {
        match c {
            // Identifiers and keywords
            'a'..='z' | 'A'..='Z' | '_' => self.lex_identifier_or_keyword(),

            // Numbers
            '0'..='9' => self.lex_number(),

            // Strings
            '"' => self.lex_string(),

            // Character literals
            '$' => self.lex_character(),

            // Symbols
            '#' => self.lex_symbol_or_hash(),

            // Single-character tokens
            '(' => {
                self.advance();
                TokenKind::LeftParen
            }
            ')' => {
                self.advance();
                TokenKind::RightParen
            }
            '[' => {
                self.advance();
                TokenKind::LeftBracket
            }
            ']' => {
                self.advance();
                TokenKind::RightBracket
            }
            '{' => {
                self.advance();
                TokenKind::LeftBrace
            }
            '}' => {
                self.advance();
                TokenKind::RightBrace
            }
            '^' => {
                self.advance();
                TokenKind::Caret
            }
            ';' => {
                self.advance();
                TokenKind::Semicolon
            }
            '.' => {
                self.advance();
                if self.peek_char() == Some('.') && self.peek_char_n(1) == Some('.') {
                    self.advance(); // second dot
                    self.advance(); // third dot
                    TokenKind::Ellipsis
                } else {
                    TokenKind::Period
                }
            }
            '!' => {
                self.advance();
                TokenKind::Bang
            }
            '|' => {
                self.advance();
                // `|>` is the pipeline operator (ADR 0145) only when the two
                // characters are adjacent; `| >` stays `Pipe` then `>`.
                if self.peek_char() == Some('>') {
                    self.advance();
                    TokenKind::PipeGt
                } else {
                    TokenKind::Pipe
                }
            }

            // Colon or assignment
            ':' => self.lex_colon_or_assign(),

            // Fat arrow (=>) for method definitions, or Erlang comparison operators (ADR 0002)
            '=' => {
                if self.peek_char_n(1) == Some('>') {
                    // Check for `=>/=` — should this be `=> /=`? No, `=>` is only at
                    // method definitions where `/=` wouldn't follow. So `=>` is safe.
                    self.advance(); // =
                    self.advance(); // >
                    TokenKind::FatArrow
                } else if self.peek_char_n(1) == Some(':') && self.peek_char_n(2) == Some('=') {
                    // `=:=` — strict equality (ADR 0002)
                    self.advance(); // =
                    self.advance(); // :
                    self.advance(); // =
                    TokenKind::BinarySelector(EcoString::from(STRICT_EQUALITY_SELECTOR))
                } else if self.peek_char_n(1) == Some('/') && self.peek_char_n(2) == Some('=') {
                    // `=/=` — strict inequality (ADR 0002)
                    self.advance(); // =
                    self.advance(); // /
                    self.advance(); // =
                    TokenKind::BinarySelector(EcoString::from("=/="))
                } else {
                    self.lex_binary_selector()
                }
            }

            // Package qualifier `@` (infix, ADR 0070) or pragma directive `@` (prefix).
            //
            // Infix `@` immediately follows an identifier (no whitespace between
            // the previous token and `@`). The lexer detects this by checking whether
            // the character immediately before `start` in the source text is part of
            // an identifier. If so, `@` is a package qualifier; otherwise it's a
            // directive prefix.
            '@' => self.lex_at_or_directive(start),

            // Arrow: `->` return-type separator / binary method selector (ADR 0047)
            '-' if self.peek_char_n(1) == Some('>') => {
                self.advance(); // -
                self.advance(); // >
                TokenKind::Arrow
            }

            // Binary open: `<<`
            '<' if self.peek_char_n(1) == Some('<') => {
                self.advance(); // first <
                self.advance(); // second <
                TokenKind::LtLt
            }

            // Binary close: `>>`
            '>' if self.peek_char_n(1) == Some('>') => {
                self.advance(); // first >
                self.advance(); // second >
                TokenKind::GtGt
            }

            // Binary operators
            '+' | '-' | '*' | '/' | '<' | '>' | '~' | '%' | '&' | '?' | ',' | '\\' => {
                self.lex_binary_selector()
            }

            // Single quote — no longer valid string syntax (ADR 0023)
            '\'' => self.lex_single_quoted_string_error(),

            // Unknown character - error recovery
            _ => {
                self.advance();
                let text = self.text_for(self.span_from(start));
                TokenKind::Error(EcoString::from(text))
            }
        }
    }

    /// Lexes an identifier or keyword selector.
    fn lex_identifier_or_keyword(&mut self) -> TokenKind {
        let start = self.current_position();
        self.advance_while(|c| c.is_ascii_alphanumeric() || c == '_');

        // Check if followed by colon (keyword selector).
        // Guard against `:=` (assignment) and `::` (type annotation) — those are not keyword selectors.
        if self.peek_char() == Some(':')
            && self.peek_char_n(1) != Some('=')
            && self.peek_char_n(1) != Some(':')
        {
            self.advance(); // consume the colon
            let text = self.text_for(self.span_from(start));
            TokenKind::Keyword(EcoString::from(text))
        } else {
            let text = self.text_for(self.span_from(start));
            TokenKind::Identifier(EcoString::from(text))
        }
    }

    /// Lexes an integer or float literal starting at the current digit.
    fn lex_number(&mut self) -> TokenKind {
        let start = self.current_position();
        self.lex_number_from(start)
    }

    /// Lexes the rest of a number literal whose token starts at `start`: the
    /// first digit, or a `-` already consumed for a negative literal. One
    /// path for both, so a negative literal gets the same radix and exponent
    /// rules as a positive one (`-16rFF` is one literal, BT-5182).
    ///
    /// A radix with no digits (`16r`) or an exponent with no digits (`1e`,
    /// `2.5e+`) is an error token naming the problem, not a literal the parser
    /// rejects later with a generic message.
    fn lex_number_from(&mut self, start: u32) -> TokenKind {
        // Integer part
        self.advance_while(|c| c.is_ascii_digit());

        // Radix notation: 16rFF. The digits are validated against the radix
        // when the literal is parsed.
        if self.peek_char() == Some('r') {
            self.advance(); // consume 'r'
            let digits_start = self.current_position();
            self.advance_while(|c| c.is_ascii_alphanumeric());
            let text = self.text_for(self.span_from(start));
            if self.current_position() == digits_start {
                return TokenKind::Error(EcoString::from(format!(
                    "radix integer `{text}` has no digits after `r`, write e.g. `16rFF`"
                )));
            }
            return TokenKind::Integer(EcoString::from(text));
        }

        // Float: decimal point followed by digit
        let is_float = if self.peek_char() == Some('.')
            && self.peek_char_n(1).is_some_and(|c| c.is_ascii_digit())
        {
            self.advance(); // consume '.'
            self.advance_while(|c| c.is_ascii_digit());
            true
        } else {
            false
        };

        // Exponent: e or E, an optional sign, then at least one digit
        if matches!(self.peek_char(), Some('e' | 'E')) {
            self.advance(); // consume 'e' or 'E'
            if matches!(self.peek_char(), Some('+' | '-')) {
                self.advance(); // consume sign
            }
            let digits_start = self.current_position();
            self.advance_while(|c| c.is_ascii_digit());
            let text = self.text_for(self.span_from(start));
            if self.current_position() == digits_start {
                return TokenKind::Error(EcoString::from(format!(
                    "float exponent in `{text}` has no digits, write e.g. `1e10` or `2.5e-3`"
                )));
            }
            return TokenKind::Float(EcoString::from(text));
        }

        let text = self.text_for(self.span_from(start));
        if is_float {
            TokenKind::Float(EcoString::from(text))
        } else {
            TokenKind::Integer(EcoString::from(text))
        }
    }

    /// Lexes a double-quoted string literal, detecting `{expr}` interpolation segments.
    ///
    /// Plain strings without `{expr}` produce a single `TokenKind::String`.
    /// Interpolated strings produce `StringStart`, expression tokens, optional
    /// `StringSegment`s, and `StringEnd`.
    /// Literal braces are written as `\{` and `\}`, which produce `{` and `}` respectively.
    ///
    /// Escape sequences (ADR 0138): `\r` (CR), `\n` (LF), `\t` (TAB), `\\`
    /// (backslash), `\"` (alongside the existing `""` doubling), and `\0`
    /// (exactly NUL, no octal continuation). Any other `\x` is an
    /// unknown-escape compile error whose span covers the backslash.
    ///
    /// A string may span lines. A string still open at end of input is
    /// unterminated: its error token ends at the end of the line it opened
    /// on, and lexing resumes on the next line (BT-5182).
    ///
    /// So that one missing `"` cannot swallow the definitions after it, a
    /// string is first read no further than the next line that starts a
    /// top-level definition ([`is_definition_header`]); still open there, it
    /// is reported as not closed before that definition. That recovery
    /// applies only to a file that does not close every string
    /// ([`Self::file_closes_every_string`]); in a file that does, the string
    /// is read again as written, so a valid string may embed class source
    /// (BT-5726). The answer is one per file, so once recovery has shifted
    /// the pairing of later quotes no later string is read differently.
    fn lex_string(&mut self) -> TokenKind {
        let string_start = self.current_position();
        let before_quote = self.save_position();
        let header_fence = if self.header_mode == HeaderMode::Recover {
            self.next_definition_header_after(string_start as usize)
                .map_or(self.fence, |header| header.min(self.fence))
        } else {
            self.fence
        };
        let kind = self.lex_string_within(string_start, header_fence);
        if self.string_stopped_at_header && self.file_closes_every_string() {
            self.restore_position(before_quote);
            self.string_read_over_header = true;
            return self.lex_string_within(string_start, self.fence);
        }
        kind
    }

    /// [`Self::lex_string`] with the lexer reading no further than `fence`.
    fn lex_string_within(&mut self, string_start: u32, fence: usize) -> TokenKind {
        self.string_stopped_at_header = false;
        let outer_fence = std::mem::replace(&mut self.fence, fence);
        self.advance(); // opening quote
        self.open_string = Some((string_start, self.save_position()));
        let kind = self.lex_string_body(string_start);
        self.open_string = None;
        self.fence = outer_fence;
        kind
    }

    /// `true` if the whole file lexes, as written, with no top-level string
    /// literal left open at end of input (a string inside an interpolation
    /// body does not count): then no string is seen to be missing its
    /// closing quote, and the header recovery of [`Self::lex_string`] would
    /// only misread a valid string. Computed once per file, and only once a
    /// string has reached a definition header. Mirrored by
    /// `string_mode/1` in `beamtalk_repl_editor_context.erl`; the
    /// shared corpus `string_and_character_literal_span_corpus.json` holds
    /// both to it.
    fn file_closes_every_string(&mut self) -> bool {
        let origin = self.origin;
        *self
            .closes_every_string
            .get_or_insert_with(|| !leaves_string_open(origin))
    }

    /// The error for the open string literal left unclosed, after rewinding
    /// to the end of the line its opening quote is on. Unclosed at end of
    /// input it is unterminated (more input can close it); unclosed before
    /// a definition header it is a complete-but-invalid error naming that
    /// definition's line.
    fn unterminated_string(&mut self) -> TokenKind {
        let Some((string_start, after_quote)) = self.open_string.clone() else {
            // Unreachable: only called while `lex_string` has a string open.
            let at = self.current_position();
            return self.unterminated_error("string literal", at, "\"");
        };
        let stopped_at_definition = self.fence < self.source.len();
        let definition_at = self.fence;
        self.string_stopped_at_header = stopped_at_definition;
        self.left_string_open |= !stopped_at_definition && self.interpolation_depth == 0;
        self.restore_position(after_quote);
        self.advance_to_line_end();
        self.override_span = None;
        if !stopped_at_definition {
            return self.unterminated_error("string literal", string_start, "\"");
        }
        // Stopped by a definition header, not end of input. Recovery runs
        // only when the input read as written leaves a string open at its
        // end, so the REPL still reads this as incomplete input (BT-5778,
        // `is_header_stopped_string_error`); a whole file reports it.
        let (line, column) = self.line_col(string_start);
        #[expect(
            clippy::cast_possible_truncation,
            reason = "source files over 4GB are not supported"
        )]
        let (definition_line, _) = self.line_col(definition_at as u32);
        TokenKind::Error(EcoString::from(format!(
            "{HEADER_STOPPED_PREFIX}{line}, column {column} is not closed \
             before the definition on line {definition_line}: add a closing \""
        )))
    }

    /// [`Self::lex_string`] after the opening quote is consumed.
    fn lex_string_body(&mut self, string_start: u32) -> TokenKind {
        let mut seg_start = self.current_position();
        let mut content_buf = String::new();
        let mut segments: Vec<(EcoString, u32, u32)> = Vec::new();
        let mut interp_ranges: Vec<(u32, u32)> = Vec::new();
        let mut has_interpolation = false;

        loop {
            match self.peek_char() {
                None => return self.unterminated_string(),
                Some('"') if self.peek_char_n(1) == Some('"') => {
                    // Doubled delimiter: "" → literal "
                    self.advance(); // first "
                    self.advance(); // second "
                    content_buf.push('"');
                }
                Some('"') => {
                    // Closing delimiter
                    let seg_end = self.current_position();
                    segments.push((EcoString::from(content_buf.as_str()), seg_start, seg_end));
                    self.advance(); // closing quote
                    break;
                }
                Some('\\') => {
                    let escape_pos = self.current_position();
                    self.advance(); // backslash
                    match self.peek_char() {
                        // Trailing backslash at end of input: the string is
                        // unterminated, which the REPL reads as incomplete
                        // input and shows a continuation prompt.
                        None => return self.unterminated_string(),
                        // ADR 0138 escape table (a ceiling, not a starting
                        // bid), shared with character literals.
                        Some(c) if let Some(escaped) = escaped_char(c) => {
                            self.advance();
                            content_buf.push(escaped);
                        }
                        Some(c) => {
                            // Unknown escape — a compile error, never silent
                            // passthrough (ADR 0138). The message starts
                            // lowercase so the parser's `is_diagnostic_error`
                            // treats it as complete-but-invalid: the REPL
                            // prints the error instead of a continuation
                            // prompt. Skip to the end of the literal so lexing
                            // resumes cleanly after the closing quote; the
                            // span still covers just the offending backslash.
                            self.advance(); // consume the escaped char
                            let escape_end = self.current_position();
                            if let Some(unterminated) = self.skip_to_string_end() {
                                return unterminated;
                            }
                            self.override_span = Some(Span::new(escape_pos, escape_end));
                            return TokenKind::Error(EcoString::from(format!(
                                "unknown escape '\\{c}' in string literal — \
                                 use '\\\\' for a literal backslash"
                            )));
                        }
                    }
                }
                Some('{') => {
                    has_interpolation = true;
                    let seg_end = self.current_position();
                    segments.push((EcoString::from(content_buf.as_str()), seg_start, seg_end));
                    content_buf.clear();
                    self.advance(); // consume `{`

                    match self.lex_interpolation_body() {
                        Ok((interp_start, interp_end)) => {
                            interp_ranges.push((interp_start, interp_end));
                            seg_start = self.current_position();
                        }
                        Err(error_kind) => return error_kind,
                    }
                }
                Some(c) => {
                    self.advance();
                    content_buf.push(c);
                }
            }
        }

        if !has_interpolation {
            return TokenKind::String(segments[0].0.clone());
        }

        // Set the span override for StringStart to cover opening `"` through first `{`
        let first_seg = &segments[0];
        self.override_span = Some(Span::new(string_start, first_seg.2));

        self.build_interpolation_tokens(&segments, &interp_ranges);
        TokenKind::StringStart(first_seg.0.clone())
    }

    /// Skips to the end of the current string literal during error recovery
    /// (unknown escape), so lexing resumes cleanly after the closing quote.
    ///
    /// Mirrors the `lex_string` loop's extent rules: `""` is a doubled
    /// delimiter, `\` escapes the next char (so `\"` doesn't end the skip),
    /// and `{...}` interpolation bodies — which may contain nested strings
    /// with their own quotes — are skipped with the real nesting scan.
    /// Stops after the closing `"` and answers `None`. A string with none is
    /// unterminated: answers that error instead, with the lexer rewound to
    /// the end of the line the string opened on, which outranks the unknown
    /// escape (more input can still close the string).
    fn skip_to_string_end(&mut self) -> Option<TokenKind> {
        loop {
            match self.peek_char() {
                None => return Some(self.unterminated_string()),
                Some('"') if self.peek_char_n(1) == Some('"') => {
                    self.advance(); // first "
                    self.advance(); // second "
                }
                Some('"') => {
                    self.advance(); // closing quote
                    return None;
                }
                Some('\\') => {
                    self.advance(); // backslash
                    if self.peek_char().is_some() {
                        self.advance(); // escaped char
                    }
                }
                Some('{') => {
                    self.advance(); // consume `{`
                    // A `"` inside the interpolation must not end the skip;
                    // reuse the real nesting scan. An unterminated string
                    // comes back rewound and is answered; any other error
                    // (an unescaped `{`) leaves the lexer just past the
                    // closing quote, and the unknown escape stands.
                    match self.lex_interpolation_body() {
                        Ok(_) => {}
                        Err(TokenKind::Error(message)) if is_unterminated_error(&message) => {
                            return Some(TokenKind::Error(message));
                        }
                        Err(_) => return None,
                    }
                }
                Some(_) => {
                    self.advance();
                }
            }
        }
    }

    /// Scans the body of a `{...}` interpolation, tracking brace depth.
    /// Returns `Ok((start, end))` of the expression range, or `Err` on unterminated input.
    fn lex_interpolation_body(&mut self) -> Result<(u32, u32), TokenKind> {
        let interp_start = self.current_position();

        // Check for empty braces (only whitespace between { and })
        if self.is_empty_interpolation() {
            // Skip to closing `}`
            while self.peek_char() != Some('}') {
                self.advance();
            }
            self.advance(); // consume `}`
            let pos = self.current_position();
            return Ok((pos, pos)); // empty range signals error token
        }

        // Check for doubled opening brace `{{` — likely meant as a literal `{`
        // (ADR 0023). `{` *is* a valid expression start since ADR 0136 (tuple
        // literals), but `{{` is still rejected: the literal-brace mistake is
        // far more common, and a tuple can be interpolated with a space,
        // `{ {a, b} }`. Only an opening `{{` is special — a closing `}}` nests.
        if self.is_doubled_open_brace() {
            self.skip_doubled_braces();
            let pos = self.current_position();
            return Ok((pos, pos)); // empty range signals error token
        }

        let mut depth: u32 = 1;
        while depth > 0 {
            match self.peek_char() {
                // End of input with no closing `"`: the string is
                // unterminated, which the REPL reads as incomplete input.
                None => return Err(self.unterminated_string()),
                Some('"') => {
                    let saved = self.save_position();
                    if !self.skip_nested_string() {
                        // skip_nested_string hit EOF — the `"` was likely the
                        // outer string's closing quote, not a nested string start.
                        // Rewind to just after the `"` so the outer lexer can
                        // continue lexing from there. Stopped by a definition
                        // header rather than end of input, the string may
                        // still read as written (BT-5726, see `lex_string`).
                        self.string_stopped_at_header |= self.fence < self.source.len();
                        self.restore_position(saved);
                        self.advance(); // consume the `"` (the outer string's closing quote)
                        return Err(TokenKind::Error(EcoString::from(
                            "unescaped { in string literal — \
                             use \\{ for a literal brace, or close the interpolation with }",
                        )));
                    }
                }
                Some('{') => {
                    depth += 1;
                    self.advance();
                }
                Some('/') if self.peek_char_n(1) == Some('/') => {
                    // Line comment — skip to newline
                    while self.peek_char().is_some_and(|c| c != '\n') {
                        self.advance();
                    }
                }
                Some('$') => {
                    // Character literal — skip the $ and the next char
                    self.advance(); // $
                    if self.peek_char() == Some('\\') {
                        self.advance(); // backslash
                        if self.peek_char().is_some() {
                            self.advance(); // escaped char
                        }
                    } else if self.peek_char().is_some() {
                        self.advance(); // literal char
                    }
                }
                Some('}') => {
                    depth -= 1;
                    if depth == 0 {
                        let interp_end = self.current_position();
                        self.advance();
                        return Ok((interp_start, interp_end));
                    }
                    self.advance();
                }
                Some('\\') => {
                    self.advance();
                    if self.peek_char().is_some() {
                        self.advance();
                    }
                }
                _ => {
                    self.advance();
                }
            }
        }
        unreachable!()
    }

    /// Builds buffered tokens for an interpolated string's expression segments.
    fn build_interpolation_tokens(
        &mut self,
        segments: &[(EcoString, u32, u32)],
        interp_ranges: &[(u32, u32)],
    ) {
        let string_end = self.current_position();
        let mut tokens: Vec<Token> = Vec::new();

        for (i, interp) in interp_ranges.iter().enumerate() {
            if i > 0 {
                let seg = &segments[i];
                tokens.push(Token::new(
                    TokenKind::StringSegment(seg.0.clone()),
                    Span::new(seg.1, seg.2),
                ));
            }

            if interp.0 == interp.1 {
                // Empty or invalid interpolation — span covers the delimiters.
                // segments[i].2 is the position of `{`, interp.0 is after `}`.
                let brace_start = segments[i].2;
                // Check the source to determine the specific error.
                let brace_text = self.text_for(Span::new(brace_start, interp.0));
                let message = if brace_text.starts_with("{{") {
                    "doubled {{ }} in string literal is not interpolation — \
                     use \\{ and \\} for literal braces; \
                     to interpolate a tuple literal write { {a, b} }"
                } else {
                    "empty interpolation {} is not allowed, use \\{ for literal brace"
                };
                tokens.push(Token::new(
                    TokenKind::Error(EcoString::from(message)),
                    Span::new(brace_start, interp.0),
                ));
            } else if self.interpolation_depth >= MAX_NESTING_DEPTH {
                // Too deep to lex recursively: report the body as one error
                // token instead of sub-lexing it.
                tokens.push(Token::new(
                    TokenKind::Error(EcoString::from(format!(
                        "string interpolation nesting is too deep (maximum {MAX_NESTING_DEPTH} levels)"
                    ))),
                    Span::new(interp.0, interp.1),
                ));
            } else {
                let expr_source = self.text_for(Span::new(interp.0, interp.1));
                let mut sub_lexer = self.sub_lexer(expr_source, interp.0);
                for sub_token in sub_lexer.by_ref() {
                    let adjusted_span = Span::new(
                        sub_token.span().start() + interp.0,
                        sub_token.span().end() + interp.0,
                    );
                    let leading = sub_token.leading_trivia().to_vec();
                    let trailing = sub_token.trailing_trivia().to_vec();
                    tokens.push(Token::with_trivia(
                        sub_token.into_kind(),
                        adjusted_span,
                        leading,
                        trailing,
                    ));
                }
                let moved = |span: Span| Span::new(span.start() + interp.0, span.end() + interp.0);
                self.short_spans
                    .extend(sub_lexer.short_spans.iter().map(|short| ShortSpan {
                        span: moved(short.span),
                        whole: moved(short.whole),
                    }));
            }
        }

        let last_seg = segments.last().unwrap();
        tokens.push(Token::new(
            TokenKind::StringEnd(last_seg.0.clone()),
            Span::new(last_seg.1, string_end),
        ));

        tokens.reverse();
        self.pending_tokens = tokens;
    }

    /// Checks if the current interpolation is empty (only whitespace before `}`).
    /// Does not consume any characters.
    fn is_empty_interpolation(&self) -> bool {
        let mut offset = 0;
        loop {
            let ch = self.source[self.position + offset..self.fence]
                .chars()
                .next();
            match ch {
                Some(' ' | '\t' | '\r' | '\n') => offset += 1,
                Some('}') => return true,
                _ => return false,
            }
        }
    }

    /// Checks if the current position starts with `{` (meaning `{{` in the
    /// string since we've already consumed the first `{`).
    /// Does not consume any characters.
    fn is_doubled_open_brace(&self) -> bool {
        self.source[self.position..self.fence].starts_with('{')
    }

    /// Consumes everything up to the matching depth-0 `}` for a doubled-brace
    /// `{{...}}` inside a string interpolation.
    fn skip_doubled_braces(&mut self) {
        let mut depth: u32 = 1;
        while depth > 0 {
            match self.peek_char() {
                None => break,
                Some('{') => {
                    depth += 1;
                    self.advance();
                }
                Some('}') => {
                    depth -= 1;
                    self.advance();
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    /// Skips a nested string literal inside an interpolation expression.
    /// Returns `true` if the string was properly closed, `false` if EOF was hit
    /// (which likely means the `"` was actually the outer string's closing quote).
    fn skip_nested_string(&mut self) -> bool {
        self.advance(); // opening quote
        loop {
            match self.peek_char() {
                None => return false,
                Some('"') if self.peek_char_n(1) == Some('"') => {
                    // Doubled delimiter — skip both quotes
                    self.advance(); // first "
                    self.advance(); // second "
                }
                Some('"') => {
                    self.advance(); // closing quote
                    return true;
                }
                Some('\\') => {
                    self.advance();
                    if self.peek_char().is_some() {
                        self.advance();
                    }
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    /// Consumes a single-quoted string and produces a helpful error (ADR 0023).
    fn lex_single_quoted_string_error(&mut self) -> TokenKind {
        self.advance(); // opening quote
        loop {
            match self.peek_char() {
                None => break,
                Some('\'') => {
                    self.advance(); // closing quote
                    break;
                }
                Some('\\') => {
                    self.advance(); // backslash
                    if self.peek_char().is_some() {
                        self.advance(); // escaped char
                    }
                }
                _ => {
                    self.advance();
                }
            }
        }
        TokenKind::Error(EcoString::from(
            "single-quoted strings are no longer supported, use double quotes: \"...\"",
        ))
    }

    /// Lexes a character literal: `$a`, `$\n`
    ///
    /// An escape means what it means in a string ([`escaped_char`]):
    /// `$\0` is NUL as `"\0"` is, and an unknown escape such as `$\q` is
    /// an error, never a silent `q` (BT-5182).
    fn lex_character(&mut self) -> TokenKind {
        let start = self.current_position();
        self.advance(); // $

        match self.peek_char() {
            None => {
                let text = self.text_for(self.span_from(start));
                TokenKind::Error(EcoString::from(text))
            }
            Some('\\') => {
                self.advance(); // backslash
                match self.advance() {
                    Some(c) if let Some(escaped) = escaped_char(c) => TokenKind::Character(escaped),
                    Some(c) => TokenKind::Error(EcoString::from(format!(
                        "unknown escape '\\{c}' in character literal — \
                         write the character itself (${c}), or use $\\\\ for a backslash"
                    ))),
                    None => {
                        let text = self.text_for(self.span_from(start));
                        TokenKind::Error(EcoString::from(text))
                    }
                }
            }
            Some(c) => {
                self.advance();
                TokenKind::Character(c)
            }
        }
    }

    /// Lexes a symbol literal or standalone hash.
    fn lex_symbol_or_hash(&mut self) -> TokenKind {
        let start = self.current_position();
        self.advance(); // #

        match self.peek_char() {
            // Map literal: #{
            Some('{') => {
                self.advance(); // consume '{'
                TokenKind::MapOpen
            }
            // List literal: #(
            Some('(') => {
                self.advance(); // consume '('
                TokenKind::ListOpen
            }
            // Array literal: #[
            Some('[') => {
                self.advance(); // consume '['
                TokenKind::ArrayOpen
            }
            // Quoted symbol: #'hello world'
            Some('\'') => {
                self.advance(); // opening quote
                loop {
                    match self.peek_char() {
                        None => {
                            let text = self.text_for(self.span_from(start));
                            return TokenKind::Error(EcoString::from(text));
                        }
                        Some('\'') => {
                            if self.peek_char_n(1) == Some('\'') {
                                self.advance();
                                self.advance();
                            } else {
                                self.advance(); // closing quote
                                break;
                            }
                        }
                        _ => {
                            self.advance();
                        }
                    }
                }
                let full_text = self.text_for(self.span_from(start));
                // Extract symbol name: #'foo' -> foo
                let content = &full_text[2..full_text.len() - 1];
                let content = content.replace("''", "'");
                TokenKind::Symbol(EcoString::from(content))
            }
            // Identifier symbol: #foo or keyword symbol: #setValue: or #at:put:
            Some(c) if c.is_ascii_alphabetic() || c == '_' => {
                self.advance_while(|c| c.is_ascii_alphanumeric() || c == '_');
                // Check for trailing colon (keyword symbol like #setValue:)
                // Also handle multi-keyword symbols like #at:put:
                if self.peek_char() == Some(':') && self.peek_char_n(1) != Some('=') {
                    self.advance(); // consume first colon
                    // Continue consuming additional keyword parts (e.g., put: in #at:put:)
                    while self
                        .peek_char()
                        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
                    {
                        self.advance_while(|c| c.is_ascii_alphanumeric() || c == '_');
                        if self.peek_char() == Some(':') && self.peek_char_n(1) != Some('=') {
                            self.advance();
                        } else {
                            break;
                        }
                    }
                }
                let full_text = self.text_for(self.span_from(start));
                // Extract symbol name without #
                let name = &full_text[1..];
                TokenKind::Symbol(EcoString::from(name))
            }
            // Binary operator symbol: #+, #>=, #/=
            Some(c) if Self::is_binary_selector_char(c) => {
                self.advance_while(Self::is_binary_selector_char);
                let full_text = self.text_for(self.span_from(start));
                let name = &full_text[1..];
                TokenKind::Symbol(EcoString::from(name))
            }
            // Standalone hash
            _ => TokenKind::Hash,
        }
    }

    /// Lexes colon, double-colon, or assignment operator.
    fn lex_colon_or_assign(&mut self) -> TokenKind {
        self.advance(); // :
        if self.peek_char() == Some(':') {
            self.advance(); // second :
            TokenKind::DoubleColon
        } else if self.peek_char() == Some('=') {
            self.advance(); // =
            TokenKind::Assign
        } else {
            TokenKind::Colon
        }
    }

    /// Lexes an `@` directive: `@primitive` or error for unknown directives.
    /// Determines whether `@` is a package qualifier (infix) or a directive prefix,
    /// then dispatches accordingly.
    ///
    /// Infix `@` (package qualifier): the byte immediately before `start` is an
    /// identifier character (alphanumeric or `_`), meaning `@` appeared without
    /// whitespace after an identifier token — e.g. `json@Parser`.
    ///
    /// Prefix `@` (directive): `@` appears at the start of a token sequence
    /// (after whitespace/newline/BOF) — e.g. `@primitive`.
    fn lex_at_or_directive(&mut self, start: u32) -> TokenKind {
        // Check if the character immediately before this `@` is part of an identifier.
        // If so, this is an infix `@` (package qualifier).
        if start > 0 {
            let prev_byte = self.source.as_bytes()[(start as usize) - 1];
            if prev_byte.is_ascii_alphanumeric() || prev_byte == b'_' {
                self.advance(); // consume @
                return TokenKind::At;
            }
        }
        self.lex_at_directive(start)
    }

    fn lex_at_directive(&mut self, start: u32) -> TokenKind {
        self.advance(); // @

        // Check if followed by an identifier
        let ident_start = self.current_position();
        if self
            .peek_char()
            .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        {
            self.advance_while(|c| c.is_ascii_alphanumeric() || c == '_');
            let ident = self.text_for(self.span_from(ident_start));
            if ident == "primitive" {
                return TokenKind::AtPrimitive;
            }
            if ident == "intrinsic" {
                return TokenKind::AtIntrinsic;
            }
            if ident == "expect" {
                return TokenKind::AtExpect;
            }
            if ident == "unchecked" {
                return TokenKind::AtUnchecked;
            }
            // Check if this looks like a qualified class reference missing
            // the package name (e.g., `@Parser` instead of `json@Parser`).
            let first_char = ident.chars().next();
            if first_char.is_some_and(char::is_uppercase) {
                let text = self.text_for(self.span_from(start));
                return TokenKind::Error(EcoString::from(format!(
                    "missing package name before '@' in '{text}' — use 'package@{ident}' for qualified class references"
                )));
            }
            let text = self.text_for(self.span_from(start));
            return TokenKind::Error(EcoString::from(format!(
                "unknown directive '{text}', only '@primitive', '@intrinsic', '@expect', and '@unchecked' are supported"
            )));
        }

        TokenKind::Error(EcoString::from(
            "expected directive name after '@', only '@primitive', '@intrinsic', '@expect', and '@unchecked' are supported",
        ))
    }

    /// Delegates to the module-level [`super::is_binary_selector_char`].
    ///
    /// Kept as an associated function so the `Self::is_binary_selector_char`
    /// and `self.advance_while(Self::is_binary_selector_char)` call sites
    /// inside `lex_binary_selector` and `lex_symbol_or_hash` do not need
    /// touching — a single point of truth for the character table lives in
    /// the parent module where `is_valid_selector` can also reach it.
    fn is_binary_selector_char(c: char) -> bool {
        super::is_binary_selector_char(c)
    }

    /// Lexes a binary selector (one or more operator characters).
    fn lex_binary_selector(&mut self) -> TokenKind {
        let start = self.current_position();

        // Handle potential negative number: - followed by digit
        if self.peek_char() == Some('-') && self.peek_char_n(1).is_some_and(|c| c.is_ascii_digit())
        {
            self.advance(); // -
            return self.lex_number_from(start);
        }

        self.advance_while(Self::is_binary_selector_char);

        let text = self.text_for(self.span_from(start));
        TokenKind::BinarySelector(EcoString::from(text))
    }
}

impl Iterator for Lexer<'_> {
    type Item = Token;

    fn next(&mut self) -> Option<Self::Item> {
        let token = self.lex_token();
        if token.kind().is_eof() {
            None
        } else {
            Some(token)
        }
    }
}

/// Convenience function to lex source into a vector of tokens (excluding EOF).
///
/// For most use cases, prefer using the `Lexer` iterator directly.
#[must_use]
pub fn lex(source: &str) -> Vec<Token> {
    Lexer::new(source).collect()
}

/// `=:=`, the one binary selector the lexer builds from a character outside
/// the binary-selector set (`:`, ADR 0002). Shared with
/// [`super::is_valid_selector`] so the two agree.
pub(crate) const STRICT_EQUALITY_SELECTOR: &str = "=:=";

/// Convenience function to lex source into a vector of tokens including EOF.
#[must_use]
pub fn lex_with_eof(source: &str) -> Vec<Token> {
    lex_with_short_spans(source).0
}

/// An error token whose span is only the part at fault, the `\q` of `"a \q b"`,
/// and the whole text the lexer read for it.
#[derive(Debug, Clone, Copy)]
pub(super) struct ShortSpan {
    pub(super) span: Span,
    pub(super) whole: Span,
}

/// [`lex_with_eof`], with the error tokens that cover less than was read for them.
/// Only with these can the place of a token's trivia be told from its span.
pub(super) fn lex_with_short_spans(source: &str) -> (Vec<Token>, Vec<ShortSpan>) {
    let mut lexer = Lexer::new(source);
    let mut tokens = Vec::new();
    loop {
        let token = lexer.lex_token();
        let is_eof = token.kind().is_eof();
        tokens.push(token);
        if is_eof {
            break;
        }
    }
    (tokens, lexer.short_spans)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Helper to lex and extract just the token kinds.
    fn lex_kinds(source: &str) -> Vec<TokenKind> {
        lex(source).into_iter().map(Token::into_kind).collect()
    }

    #[test]
    fn lex_empty() {
        assert!(lex("").is_empty());
        assert!(lex("   ").is_empty());
        assert!(lex("// comment").is_empty());
    }

    #[test]
    fn lex_identifiers() {
        assert_eq!(
            lex_kinds("foo bar Baz _private x1"),
            vec![
                TokenKind::Identifier("foo".into()),
                TokenKind::Identifier("bar".into()),
                TokenKind::Identifier("Baz".into()),
                TokenKind::Identifier("_private".into()),
                TokenKind::Identifier("x1".into()),
            ]
        );
    }

    #[test]
    fn lex_keywords() {
        assert_eq!(
            lex_kinds("at: put: ifTrue:"),
            vec![
                TokenKind::Keyword("at:".into()),
                TokenKind::Keyword("put:".into()),
                TokenKind::Keyword("ifTrue:".into()),
            ]
        );
    }

    #[test]
    fn lex_integers() {
        assert_eq!(
            lex_kinds("42 0 123 16rFF 2r1010"),
            vec![
                TokenKind::Integer("42".into()),
                TokenKind::Integer("0".into()),
                TokenKind::Integer("123".into()),
                TokenKind::Integer("16rFF".into()),
                TokenKind::Integer("2r1010".into()),
            ]
        );
    }

    #[test]
    fn lex_floats() {
        assert_eq!(
            lex_kinds("3.14 0.5 1e10 2.5e-3"),
            vec![
                TokenKind::Float("3.14".into()),
                TokenKind::Float("0.5".into()),
                TokenKind::Float("1e10".into()),
                TokenKind::Float("2.5e-3".into()),
            ]
        );
    }

    #[test]
    fn lex_strings() {
        assert_eq!(
            lex_kinds(r#""hello" "world" """#),
            vec![
                TokenKind::String("hello".into()),
                TokenKind::String("world".into()),
                TokenKind::String("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_with_escaped_quote() {
        // ADR 0138: \" is a real escape (alongside "" doubling) — the
        // backslash is consumed, unlike the pre-0138 passthrough.
        assert_eq!(
            lex_kinds(r#""it\"s""#),
            vec![TokenKind::String("it\"s".into())]
        );
    }

    #[test]
    fn lex_string_escape_table() {
        // ADR 0138: \r \n \t \\ \" \0 lex to CR LF TAB backslash " NUL.
        assert_eq!(lex_kinds(r#""\r""#), vec![TokenKind::String("\r".into())]);
        assert_eq!(lex_kinds(r#""\n""#), vec![TokenKind::String("\n".into())]);
        assert_eq!(lex_kinds(r#""\t""#), vec![TokenKind::String("\t".into())]);
        assert_eq!(lex_kinds(r#""\\""#), vec![TokenKind::String("\\".into())]);
        assert_eq!(lex_kinds(r#""\"""#), vec![TokenKind::String("\"".into())]);
        assert_eq!(lex_kinds(r#""\0""#), vec![TokenKind::String("\0".into())]);
    }

    #[test]
    fn lex_string_escapes_combined() {
        assert_eq!(
            lex_kinds(r#""\r\n""#),
            vec![TokenKind::String("\r\n".into())]
        );
        assert_eq!(
            lex_kinds(r#""a\tb\\c""#),
            vec![TokenKind::String("a\tb\\c".into())]
        );
    }

    #[test]
    fn lex_string_nul_has_no_octal_continuation() {
        // \0 is exactly NUL — a following digit is literal content, not an
        // octal escape (unlike C).
        assert_eq!(
            lex_kinds(r#""\01""#),
            vec![TokenKind::String("\u{0}1".into())]
        );
    }

    #[test]
    fn lex_string_escaped_quote_and_doubling_agree() {
        // \" and "" are two spellings of one meaning (ADR 0138).
        assert_eq!(lex_kinds(r#""a\"b""#), lex_kinds(r#""a""b""#));
        assert_eq!(
            lex_kinds(r#""a\"b""#),
            vec![TokenKind::String("a\"b".into())]
        );
    }

    #[test]
    fn lex_string_escaped_quote_keeps_string_open() {
        // The string continues past \" to the real closing quote.
        assert_eq!(
            lex_kinds(r#""say \"hi\" loudly""#),
            vec![TokenKind::String("say \"hi\" loudly".into())]
        );
    }

    #[test]
    fn lex_string_escapes_in_interpolation_segments() {
        // Decoded values flow into StringStart/Segment/End contents too.
        assert_eq!(
            lex_kinds(r#""a\n{x}\t""#),
            vec![
                TokenKind::StringStart("a\n".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("\t".into()),
            ]
        );
    }

    #[test]
    fn lex_string_escaped_backslash_before_interpolation() {
        // \\ is a literal backslash; the {x} after it still interpolates.
        assert_eq!(
            lex_kinds(r#""\\{x}""#),
            vec![
                TokenKind::StringStart("\\".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_unknown_escape_is_error() {
        let tokens = lex(r#""\q""#);
        assert_eq!(tokens.len(), 1);
        match tokens[0].kind() {
            TokenKind::Error(msg) => {
                // Lowercase diagnostic (REPL completeness convention) that
                // suggests \\ for a literal backslash.
                assert!(
                    msg.starts_with(|c: char| c.is_ascii_lowercase()),
                    "message should start lowercase, got: {msg}"
                );
                assert!(
                    msg.contains("'\\q'"),
                    "message should name the escape, got: {msg}"
                );
                assert!(
                    msg.contains("'\\\\'"),
                    "message should suggest \\\\, got: {msg}"
                );
            }
            other => panic!("expected Error token, got: {other:?}"),
        }
        // Span covers the backslash: `"\q"` → bytes 1..3.
        assert_eq!(tokens[0].span().start(), 1);
        assert_eq!(tokens[0].span().end(), 3);
    }

    #[test]
    fn lex_string_unknown_escape_each() {
        // Every non-table escape fails loudly — the ADR 0138 ratchet.
        for c in [
            'd', 'b', 'e', 'x', 'u', 'a', 'f', 'v', 'z', '.', '/', ' ', '\'',
        ] {
            let source = format!("\"\\{c}\"");
            let kinds = lex_kinds(&source);
            assert_eq!(kinds.len(), 1, "for escape \\{c}");
            assert!(
                matches!(&kinds[0], TokenKind::Error(msg) if msg.contains("unknown escape")),
                "for escape \\{c}, got: {:?}",
                kinds[0],
            );
        }
    }

    #[test]
    fn lex_string_unknown_escape_resumes_after_string() {
        // Error recovery consumes through the closing quote so the rest of
        // the input lexes normally (no garbage cascade, no bogus
        // incomplete-input signal from a re-lexed string tail).
        assert_eq!(
            lex_kinds(r#""a\qb" + 1"#),
            vec![
                TokenKind::Error(
                    "unknown escape '\\q' in string literal — \
                     use '\\\\' for a literal backslash"
                        .into()
                ),
                TokenKind::BinarySelector("+".into()),
                TokenKind::Integer("1".into()),
            ]
        );
    }

    #[test]
    fn lex_string_unknown_escape_span_covers_multibyte_char() {
        // Span covers backslash + the full escaped char (`"\é"` → bytes 1..4).
        let tokens = lex("\"\\é\"");
        assert_eq!(tokens.len(), 1);
        assert!(matches!(tokens[0].kind(), TokenKind::Error(_)));
        assert_eq!(tokens[0].span().start(), 1);
        assert_eq!(tokens[0].span().end(), 4);
    }

    #[test]
    fn lex_non_ascii_identifier_chars_are_error_tokens() {
        // Ported from the removed `boundary_unicode_identifiers` lexer
        // snapshot: identifiers are ASCII-only, so each non-ASCII letter
        // outside a string lexes as its own `Error` token, while the same
        // characters inside a string literal stay a plain `String`.
        assert_eq!(
            lex_kinds("café := 42"),
            vec![
                TokenKind::Identifier("caf".into()),
                TokenKind::Error("é".into()),
                TokenKind::Assign,
                TokenKind::Integer("42".into()),
            ]
        );
        assert_eq!(
            lex_kinds("日本 x"),
            vec![
                TokenKind::Error("日".into()),
                TokenKind::Error("本".into()),
                TokenKind::Identifier("x".into()),
            ]
        );
        assert_eq!(
            lex_kinds("\"é 世界\""),
            vec![TokenKind::String("é 世界".into())]
        );
    }

    #[test]
    fn lex_string_unknown_escape_with_later_interpolation() {
        // An interpolation after the unknown escape is skipped, not lexed:
        // one error, then lexing resumes after the closing quote.
        let kinds = lex_kinds(r#""a\q{x}b" + 1"#);
        assert_eq!(kinds.len(), 3);
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
        assert_eq!(kinds[1], TokenKind::BinarySelector("+".into()));
        assert_eq!(kinds[2], TokenKind::Integer("1".into()));
    }

    #[test]
    fn lex_string_unknown_escape_with_nested_string_in_interpolation() {
        // A quote nested inside a later interpolation must not end error
        // recovery early: `"a\q{"b"}c" + 1` is one error + `+ 1`.
        let kinds = lex_kinds(r#""a\q{"b"}c" + 1"#);
        assert_eq!(kinds.len(), 3);
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
        assert_eq!(kinds[1], TokenKind::BinarySelector("+".into()));
        assert_eq!(kinds[2], TokenKind::Integer("1".into()));
    }

    #[test]
    fn lex_string_trailing_backslash_at_eof_is_incomplete() {
        // A backslash with no following char is genuinely incomplete input:
        // an unterminated-string error, so the REPL shows a continuation
        // prompt rather than an unknown-escape diagnostic.
        let kinds = lex_kinds("\"abc\\");
        assert_eq!(kinds.len(), 1);
        match &kinds[0] {
            TokenKind::Error(msg) => {
                assert!(
                    is_unterminated_error(msg),
                    "expected an unterminated-string error, got: {msg}"
                );
            }
            other => panic!("expected Error token, got: {other:?}"),
        }
    }

    #[test]
    fn lex_string_doubled_delimiter_double_quote() {
        // Beamtalk `""""` = opening-", doubled "" escape, closing-" → String containing `"`
        assert_eq!(lex_kinds("\"\"\"\""), vec![TokenKind::String("\"".into())]);
    }

    #[test]
    fn lex_string_doubled_delimiter_multiple() {
        // Beamtalk `"say ""hello"" please"` → String `say "hello" please`
        assert_eq!(
            lex_kinds("\"say \"\"hello\"\" please\""),
            vec![TokenKind::String("say \"hello\" please".into())]
        );
    }

    #[test]
    fn lex_string_doubled_delimiter_at_boundaries() {
        // Beamtalk `""" hi """` → String `" hi "`
        assert_eq!(
            lex_kinds("\"\"\" hi \"\"\""),
            vec![TokenKind::String("\" hi \"".into())]
        );
    }

    #[test]
    fn lex_string_doubled_delimiter_with_interpolation() {
        // Doubled delimiter combined with interpolation:
        // `"pre "" {x} "" post"` → StringStart(`pre " `), Identifier(x), StringEnd(` " post`)
        assert_eq!(
            lex_kinds("\"pre \"\" {x} \"\" post\""),
            vec![
                TokenKind::StringStart("pre \" ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd(" \" post".into()),
            ]
        );
    }

    #[test]
    fn lex_string_with_backslash_escapes() {
        // \{ and \} produce literal braces (backslash consumed), no interpolation triggered
        assert_eq!(
            lex_kinds(r#""hello" "Hello, \{name\}!""#),
            vec![
                TokenKind::String("hello".into()),
                TokenKind::String("Hello, {name}!".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_simple() {
        // Unescaped braces trigger interpolation
        assert_eq!(
            lex_kinds(r#""Hello, {name}!""#),
            vec![
                TokenKind::StringStart("Hello, ".into()),
                TokenKind::Identifier("name".into()),
                TokenKind::StringEnd("!".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_multiple_segments() {
        assert_eq!(
            lex_kinds(r#""{x} and {y}""#),
            vec![
                TokenKind::StringStart("".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringSegment(" and ".into()),
                TokenKind::Identifier("y".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_complex_expression() {
        assert_eq!(
            lex_kinds(r#""result: {x + 1}""#),
            vec![
                TokenKind::StringStart("result: ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector("+".into()),
                TokenKind::Integer("1".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_nested_braces() {
        // Nested braces (e.g., tuple literal inside interpolation)
        assert_eq!(
            lex_kinds(r#""value: {#{1 => 2}}""#),
            vec![
                TokenKind::StringStart("value: ".into()),
                TokenKind::MapOpen,
                TokenKind::Integer("1".into()),
                TokenKind::FatArrow,
                TokenKind::Integer("2".into()),
                TokenKind::RightBrace,
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_escaped_braces() {
        // \{ and \} produce literal { and } — no interpolation, backslash consumed
        assert_eq!(
            lex_kinds(r#""\{not interpolated\}""#),
            vec![TokenKind::String("{not interpolated}".into())]
        );
    }

    #[test]
    fn lex_string_interpolation_mixed_escaped_and_real() {
        // \{literal\} → literal braces; {x} → interpolation
        assert_eq!(
            lex_kinds(r#""\{literal\} {x}""#),
            vec![
                TokenKind::StringStart("{literal} ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_empty_braces_error() {
        let tokens = lex(r#""empty: {}""#);
        assert_eq!(tokens.len(), 3); // StringStart, Error, StringEnd
        assert!(matches!(tokens[0].kind(), TokenKind::StringStart(_)));
        assert!(matches!(tokens[1].kind(), TokenKind::Error(_)));
        // Error span covers the `{}` delimiters (positions 8-10)
        assert_eq!(tokens[1].span().start(), 8);
        assert_eq!(tokens[1].span().end(), 10);
        assert!(matches!(tokens[2].kind(), TokenKind::StringEnd(_)));
    }

    #[test]
    fn lex_string_interpolation_at_start() {
        assert_eq!(
            lex_kinds(r#""{x} world""#),
            vec![
                TokenKind::StringStart("".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd(" world".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_at_end() {
        assert_eq!(
            lex_kinds(r#""hello {x}""#),
            vec![
                TokenKind::StringStart("hello ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_only() {
        assert_eq!(
            lex_kinds(r#""{x}""#),
            vec![
                TokenKind::StringStart("".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_keyword_message() {
        assert_eq!(
            lex_kinds(r#""{x printString}""#),
            vec![
                TokenKind::StringStart("".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::Identifier("printString".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_no_interpolation_plain() {
        // Plain strings without braces are unchanged
        assert_eq!(
            lex_kinds(r#""hello world""#),
            vec![TokenKind::String("hello world".into())]
        );
    }

    #[test]
    fn lex_string_interpolation_multiline() {
        let source = "\"line1\n{x}\nline2\"";
        assert_eq!(
            lex_kinds(source),
            vec![
                TokenKind::StringStart("line1\n".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("\nline2".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_three_segments() {
        assert_eq!(
            lex_kinds(r#""{a} + {b} = {c}""#),
            vec![
                TokenKind::StringStart("".into()),
                TokenKind::Identifier("a".into()),
                TokenKind::StringSegment(" + ".into()),
                TokenKind::Identifier("b".into()),
                TokenKind::StringSegment(" = ".into()),
                TokenKind::Identifier("c".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_followed_by_more_code() {
        // Ensure lexer continues normally after interpolated string
        assert_eq!(
            lex_kinds(r#""hi {x}" printString"#),
            vec![
                TokenKind::StringStart("hi ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::StringEnd("".into()),
                TokenKind::Identifier("printString".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_nested_string() {
        // String literal inside interpolation expression
        assert_eq!(
            lex_kinds(r#""msg: {"hello"}""#),
            vec![
                TokenKind::StringStart("msg: ".into()),
                TokenKind::String("hello".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_nested_string_with_braces() {
        // String containing braces inside interpolation
        assert_eq!(
            lex_kinds(r#""msg: {"a{b}c"}""#),
            vec![
                TokenKind::StringStart("msg: ".into()),
                TokenKind::StringStart("a".into()),
                TokenKind::Identifier("b".into()),
                TokenKind::StringEnd("c".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_block_in_expr() {
        // Block expression inside interpolation
        assert_eq!(
            lex_kinds(r#""result: {[:x | x + 1] value: 5}""#),
            vec![
                TokenKind::StringStart("result: ".into()),
                TokenKind::LeftBracket,
                TokenKind::Colon,
                TokenKind::Identifier("x".into()),
                TokenKind::Pipe,
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector("+".into()),
                TokenKind::Integer("1".into()),
                TokenKind::RightBracket,
                TokenKind::Keyword("value:".into()),
                TokenKind::Integer("5".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_spans_are_correct() {
        // "Hello, {name}!" — verify each token has correct span
        let tokens = lex(r#""Hello, {name}!""#);
        assert_eq!(tokens.len(), 3);

        // StringStart: "Hello,  — spans from opening " to {
        assert!(matches!(tokens[0].kind(), TokenKind::StringStart(_)));
        assert_eq!(tokens[0].span().start(), 0);
        assert_eq!(tokens[0].span().end(), 8); // "Hello, {

        // Identifier: name — spans the variable name (inside {})
        assert!(matches!(tokens[1].kind(), TokenKind::Identifier(_)));
        assert_eq!(tokens[1].span().start(), 9); // 'n' of name
        assert_eq!(tokens[1].span().end(), 13); // after 'e'

        // StringEnd: ! — spans from after } to closing "
        assert!(matches!(tokens[2].kind(), TokenKind::StringEnd(_)));
        assert_eq!(tokens[2].span().start(), 14); // '!' after }
        assert_eq!(tokens[2].span().end(), 16); // after closing "
    }

    #[test]
    fn lex_string_interpolation_preserves_trivia() {
        // "{ x + y }" — whitespace around expression should be trivia
        let tokens = lex(r#""{ x + y }""#);
        assert_eq!(tokens.len(), 5);
        // StringStart, Identifier(x), BinarySelector(+), Identifier(y), StringEnd
        assert!(matches!(tokens[0].kind(), TokenKind::StringStart(_)));
        assert!(matches!(tokens[1].kind(), TokenKind::Identifier(_)));
        // x should have leading whitespace trivia from the space after {
        assert!(!tokens[1].leading_trivia().is_empty());
        assert!(matches!(tokens[2].kind(), TokenKind::BinarySelector(_)));
        assert!(matches!(tokens[3].kind(), TokenKind::Identifier(_)));
        assert!(matches!(tokens[4].kind(), TokenKind::StringEnd(_)));
    }

    #[test]
    fn lex_string_interpolation_comment_with_brace() {
        // Comment containing } should not close the interpolation
        let kinds = lex_kinds("\"result: {x // } comment\n+ y}\"");
        assert_eq!(
            kinds,
            vec![
                TokenKind::StringStart("result: ".into()),
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector("+".into()),
                TokenKind::Identifier("y".into()),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_block_comment_is_error() {
        // `/*` inside an interpolation is the same diagnostic as anywhere else
        // (BT-5229); the interpolation still closes.
        let kinds = lex_kinds("\"val: {x /* y}\"");
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Error(m) if m == BLOCK_COMMENT_MESSAGE)),
            "expected block-comment diagnostic, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_string_interpolation_char_literal_brace() {
        // Character literal $} should not close the interpolation
        let kinds = lex_kinds("\"char: {$}}\"");
        assert_eq!(
            kinds,
            vec![
                TokenKind::StringStart("char: ".into()),
                TokenKind::Character('}'),
                TokenKind::StringEnd("".into()),
            ]
        );
    }

    #[test]
    fn lex_string_interpolation_empty_with_newline() {
        // Empty braces with newline should still be an error
        let kinds = lex_kinds("\"empty: {\n}\"");
        assert_eq!(kinds.len(), 3);
        assert!(matches!(kinds[0], TokenKind::StringStart(_)));
        assert!(matches!(kinds[1], TokenKind::Error(_)));
        assert!(matches!(kinds[2], TokenKind::StringEnd(_)));
    }

    #[test]
    fn lex_single_quote_produces_helpful_error() {
        let tokens = lex_kinds("'hello'");
        assert_eq!(tokens.len(), 1); // single error token consuming entire literal
        assert_eq!(
            tokens[0],
            TokenKind::Error(
                "single-quoted strings are no longer supported, use double quotes: \"...\"".into()
            )
        );
    }

    #[test]
    fn lex_characters() {
        assert_eq!(
            lex_kinds("$a $Z $1 $\\n $\\t"),
            vec![
                TokenKind::Character('a'),
                TokenKind::Character('Z'),
                TokenKind::Character('1'),
                TokenKind::Character('\n'),
                TokenKind::Character('\t'),
            ]
        );
    }

    #[test]
    fn lex_symbols() {
        assert_eq!(
            lex_kinds("#foo #bar #'hello world'"),
            vec![
                TokenKind::Symbol("foo".into()),
                TokenKind::Symbol("bar".into()),
                TokenKind::Symbol("hello world".into()),
            ]
        );
    }

    /// BT-6247: the Erlang runtime prints a Symbol as `#foo` or `#'foo bar'`
    /// (`beamtalk_primitive:print_string/1`). This asserts the same fixture, so
    /// its spelling always lexes back as that one symbol, and a name is marked
    /// bare exactly when its bare spelling does.
    #[test]
    fn symbol_spelling_matches_runtime_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_runtime/test/fixtures/symbol_spelling_conformance.json",
        );
        let raw = std::fs::read_to_string(&path).expect("read fixture");
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("fixture is an array");
        assert!(!cases.is_empty());
        let reads_back = |src: &str, name: &str| {
            let kinds = lex_kinds(src);
            kinds == vec![TokenKind::Symbol(name.into())]
        };
        for case in &cases {
            let name = case["name"].as_str().expect("name");
            let spelling = case["spelling"].as_str().expect("spelling");
            let bare = case["bare"].as_bool().expect("bare");
            assert!(
                reads_back(spelling, name),
                "{spelling:?} must lex as the one symbol {name:?}"
            );
            assert_eq!(
                reads_back(&format!("#{name}"), name),
                bare,
                "bare spelling of {name:?}"
            );
        }
    }

    #[test]
    fn lex_keyword_symbols() {
        assert_eq!(
            lex_kinds("#setValue: #at:put:"),
            vec![
                TokenKind::Symbol("setValue:".into()),
                TokenKind::Symbol("at:put:".into()),
            ]
        );
    }

    #[test]
    fn lex_keyword_symbol_before_assignment() {
        // #foo:= should NOT consume the colon (it's part of :=)
        assert_eq!(
            lex_kinds("#foo:="),
            vec![TokenKind::Symbol("foo".into()), TokenKind::Assign,]
        );
    }

    #[test]
    fn lex_binary_operator_symbols() {
        assert_eq!(
            lex_kinds("#+ #- #>= #/="),
            vec![
                TokenKind::Symbol("+".into()),
                TokenKind::Symbol("-".into()),
                TokenKind::Symbol(">=".into()),
                TokenKind::Symbol("/=".into()),
            ]
        );
    }

    #[test]
    fn lex_map_open() {
        assert_eq!(lex_kinds("#{"), vec![TokenKind::MapOpen]);

        // Test that #{ is recognized as MapOpen, not Hash followed by LeftBrace
        let tokens = lex("#{");
        assert_eq!(tokens.len(), 1);
        assert!(matches!(tokens[0].kind(), TokenKind::MapOpen));
    }

    #[test]
    fn lex_delimiters() {
        assert_eq!(
            lex_kinds("()[]{}"),
            vec![
                TokenKind::LeftParen,
                TokenKind::RightParen,
                TokenKind::LeftBracket,
                TokenKind::RightBracket,
                TokenKind::LeftBrace,
                TokenKind::RightBrace,
            ]
        );
    }

    #[test]
    fn lex_punctuation() {
        assert_eq!(
            lex_kinds(":= ^ ; . ! | : #"),
            vec![
                TokenKind::Assign,
                TokenKind::Caret,
                TokenKind::Semicolon,
                TokenKind::Period,
                TokenKind::Bang,
                TokenKind::Pipe,
                TokenKind::Colon,
                TokenKind::Hash,
            ]
        );
    }

    #[test]
    fn lex_double_colon() {
        // `::` lexes as DoubleColon
        assert_eq!(lex_kinds("::"), vec![TokenKind::DoubleColon]);
    }

    #[test]
    fn lex_single_colon() {
        // `:` lexes as Colon
        assert_eq!(lex_kinds(":"), vec![TokenKind::Colon]);
    }

    #[test]
    fn lex_colon_assign() {
        // `:=` lexes as Assign
        assert_eq!(lex_kinds(":="), vec![TokenKind::Assign]);
    }

    #[test]
    fn lex_identifier_not_consumed_as_keyword_before_double_colon() {
        // `amount::Integer` — non-canonical but accepted (ADR 0053).
        // `::` must not be swallowed into a keyword: `amount` stays Identifier.
        assert_eq!(
            lex_kinds("amount::Integer"),
            vec![
                TokenKind::Identifier("amount".into()),
                TokenKind::DoubleColon,
                TokenKind::Identifier("Integer".into()),
            ]
        );
    }

    #[test]
    fn lex_double_colon_then_equals() {
        // `::=` is NOT a valid token — lexes as DoubleColon + BinarySelector("=")
        assert_eq!(
            lex_kinds("::="),
            vec![
                TokenKind::DoubleColon,
                TokenKind::BinarySelector("=".into()),
            ]
        );
    }

    #[test]
    fn lex_bang_as_cast_terminator() {
        // `!` is a cast (fire-and-forget) statement terminator
        assert_eq!(
            lex_kinds("foo bar!"),
            vec![
                TokenKind::Identifier("foo".into()),
                TokenKind::Identifier("bar".into()),
                TokenKind::Bang,
            ]
        );
    }

    #[test]
    fn lex_binary_selectors() {
        assert_eq!(
            lex_kinds("+ - * / < > = ~"),
            vec![
                TokenKind::BinarySelector("+".into()),
                TokenKind::BinarySelector("-".into()),
                TokenKind::BinarySelector("*".into()),
                TokenKind::BinarySelector("/".into()),
                TokenKind::BinarySelector("<".into()),
                TokenKind::BinarySelector(">".into()),
                TokenKind::BinarySelector("=".into()),
                TokenKind::BinarySelector("~".into()),
            ]
        );
    }

    #[test]
    fn lex_compound_binary_selectors() {
        assert_eq!(
            lex_kinds("<= >= == /= ** =:= =/="),
            vec![
                TokenKind::BinarySelector("<=".into()),
                TokenKind::BinarySelector(">=".into()),
                TokenKind::BinarySelector("==".into()),
                TokenKind::BinarySelector("/=".into()),
                TokenKind::BinarySelector("**".into()),
                TokenKind::BinarySelector("=:=".into()),
                TokenKind::BinarySelector("=/=".into()),
            ]
        );
    }

    #[test]
    fn lex_negative_numbers() {
        assert_eq!(
            lex_kinds("-42 -3.14"),
            vec![
                TokenKind::Integer("-42".into()),
                TokenKind::Float("-3.14".into()),
            ]
        );
    }

    #[test]
    fn lex_message_send() {
        assert_eq!(
            lex_kinds("array at: 1 put: value"),
            vec![
                TokenKind::Identifier("array".into()),
                TokenKind::Keyword("at:".into()),
                TokenKind::Integer("1".into()),
                TokenKind::Keyword("put:".into()),
                TokenKind::Identifier("value".into()),
            ]
        );
    }

    #[test]
    fn lex_block() {
        assert_eq!(
            lex_kinds("[:x | x + 1]"),
            vec![
                TokenKind::LeftBracket,
                TokenKind::Colon,
                TokenKind::Identifier("x".into()),
                TokenKind::Pipe,
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector("+".into()),
                TokenKind::Integer("1".into()),
                TokenKind::RightBracket,
            ]
        );
    }

    #[test]
    fn lex_pipe_gt_when_adjacent() {
        // ADR 0145: `|>` is one token only when `|` and `>` are adjacent.
        assert_eq!(
            lex_kinds("x foo |> bar"),
            vec![
                TokenKind::Identifier("x".into()),
                TokenKind::Identifier("foo".into()),
                TokenKind::PipeGt,
                TokenKind::Identifier("bar".into()),
            ]
        );
        assert_eq!(
            lex_kinds("x|>bar"),
            vec![
                TokenKind::Identifier("x".into()),
                TokenKind::PipeGt,
                TokenKind::Identifier("bar".into()),
            ]
        );
    }

    #[test]
    fn lex_pipe_space_gt_stays_pipe_then_binary() {
        assert_eq!(
            lex_kinds("| >"),
            vec![TokenKind::Pipe, TokenKind::BinarySelector(">".into())]
        );
    }

    #[test]
    fn lex_existing_pipe_uses_unchanged_by_pipe_gt() {
        // Block parameters, including a body that compares with `>`.
        assert_eq!(
            lex_kinds("[:x | x > 1]"),
            vec![
                TokenKind::LeftBracket,
                TokenKind::Colon,
                TokenKind::Identifier("x".into()),
                TokenKind::Pipe,
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector(">".into()),
                TokenKind::Integer("1".into()),
                TokenKind::RightBracket,
            ]
        );
        // Temporaries.
        assert_eq!(
            lex_kinds("| a b |"),
            vec![
                TokenKind::Pipe,
                TokenKind::Identifier("a".into()),
                TokenKind::Identifier("b".into()),
                TokenKind::Pipe,
            ]
        );
        // Union types (ADR 0102).
        assert_eq!(
            lex_kinds("x :: A | B"),
            vec![
                TokenKind::Identifier("x".into()),
                TokenKind::DoubleColon,
                TokenKind::Identifier("A".into()),
                TokenKind::Pipe,
                TokenKind::Identifier("B".into()),
            ]
        );
        // List cons.
        assert_eq!(
            lex_kinds("#(h | t)"),
            vec![
                TokenKind::ListOpen,
                TokenKind::Identifier("h".into()),
                TokenKind::Pipe,
                TokenKind::Identifier("t".into()),
                TokenKind::RightParen,
            ]
        );
    }

    #[test]
    fn lex_preserves_trivia() {
        let tokens = lex("  x  ");
        assert_eq!(tokens.len(), 1);
        let token = &tokens[0];
        assert!(matches!(token.kind(), TokenKind::Identifier(_)));
        assert_eq!(token.leading_trivia().len(), 1);
        assert_eq!(token.trailing_trivia().len(), 1);
    }

    #[test]
    fn lex_line_comment_as_trivia() {
        let tokens = lex("x // comment\ny");
        assert_eq!(tokens.len(), 2);
        assert!(tokens[0].has_trailing_comment());
    }

    #[test]
    fn lex_block_comment_opener_is_one_diagnostic() {
        // BT-5229: `/*` is an error token covering the rest of its line,
        // never trivia; lexing resumes on the next line.
        let kinds = lex_kinds("/* comment */ x\ny");
        assert_eq!(
            kinds,
            vec![
                TokenKind::Error(BLOCK_COMMENT_MESSAGE.into()),
                TokenKind::Identifier("y".into()),
            ]
        );
    }

    #[test]
    fn lex_unterminated_block_comment_is_error() {
        // A stray `/*` skips only its own line, never the rest of the file.
        let diag = TokenKind::Error(BLOCK_COMMENT_MESSAGE.into());
        assert_eq!(lex_kinds("/*"), vec![diag.clone()]);
        assert_eq!(lex_kinds("/* hello world"), vec![diag.clone()]);
        assert_eq!(
            lex_kinds("x /*\ny"),
            vec![
                TokenKind::Identifier("x".into()),
                diag,
                TokenKind::Identifier("y".into()),
            ]
        );
    }

    #[test]
    fn lex_spans_are_correct() {
        let tokens = lex("foo bar");
        assert_eq!(tokens[0].span().start(), 0);
        assert_eq!(tokens[0].span().end(), 3);
        assert_eq!(tokens[1].span().start(), 4);
        assert_eq!(tokens[1].span().end(), 7);
    }

    #[test]
    fn lex_error_recovery_unknown_char() {
        let kinds = lex_kinds("x § y");
        assert_eq!(kinds.len(), 3);
        assert!(matches!(kinds[0], TokenKind::Identifier(_)));
        assert!(matches!(kinds[1], TokenKind::Error(_)));
        assert!(matches!(kinds[2], TokenKind::Identifier(_)));
    }

    #[test]
    fn lex_error_recovery_unterminated_string() {
        let kinds = lex_kinds("\"unterminated");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_at_primitive() {
        assert_eq!(lex_kinds("@primitive"), vec![TokenKind::AtPrimitive]);
    }

    #[test]
    fn lex_at_primitive_followed_by_string() {
        assert_eq!(
            lex_kinds("@primitive \"add\""),
            vec![TokenKind::AtPrimitive, TokenKind::String("add".into())]
        );
    }

    #[test]
    fn lex_at_primitive_followed_by_identifier() {
        assert_eq!(
            lex_kinds("@primitive foo"),
            vec![TokenKind::AtPrimitive, TokenKind::Identifier("foo".into()),]
        );
    }

    #[test]
    fn lex_at_intrinsic() {
        assert_eq!(lex_kinds("@intrinsic"), vec![TokenKind::AtIntrinsic]);
    }

    #[test]
    fn lex_at_intrinsic_followed_by_identifier() {
        assert_eq!(
            lex_kinds("@intrinsic blockValue"),
            vec![
                TokenKind::AtIntrinsic,
                TokenKind::Identifier("blockValue".into()),
            ]
        );
    }

    #[test]
    fn lex_at_intrinsic_followed_by_string() {
        assert_eq!(
            lex_kinds("@intrinsic \"size\""),
            vec![TokenKind::AtIntrinsic, TokenKind::String("size".into())]
        );
    }

    #[test]
    fn lex_at_unchecked() {
        // ADR 0160 §9: the per-parameter opt-out marker is its own directive.
        assert_eq!(lex_kinds("@unchecked"), vec![TokenKind::AtUnchecked]);
        assert_eq!(
            lex_kinds("@unchecked(other)"),
            vec![
                TokenKind::AtUnchecked,
                TokenKind::LeftParen,
                TokenKind::Identifier("other".into()),
                TokenKind::RightParen
            ]
        );
    }

    #[test]
    fn lex_at_expect() {
        assert_eq!(lex_kinds("@expect"), vec![TokenKind::AtExpect]);
    }

    #[test]
    fn lex_at_expect_followed_by_identifier() {
        assert_eq!(
            lex_kinds("@expect dnu"),
            vec![TokenKind::AtExpect, TokenKind::Identifier("dnu".into())]
        );
    }

    #[test]
    fn lex_at_expect_followed_by_all_category() {
        assert_eq!(
            lex_kinds("@expect all"),
            vec![TokenKind::AtExpect, TokenKind::Identifier("all".into())]
        );
    }

    #[test]
    fn lex_at_unknown_directive_is_error() {
        let kinds = lex_kinds("@unknown");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_at_bare_is_error() {
        let kinds = lex_kinds("@ ");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_at_bare_at_eof_is_error() {
        let kinds = lex_kinds("@");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_at_followed_by_number_is_error() {
        let kinds = lex_kinds("@123");
        assert_eq!(kinds.len(), 2);
        assert!(matches!(kinds[0], TokenKind::Error(_)));
        assert!(matches!(kinds[1], TokenKind::Integer(_)));
    }

    #[test]
    fn lex_at_primitive_span_is_correct() {
        let tokens = lex("@primitive");
        assert_eq!(tokens.len(), 1);
        assert_eq!(tokens[0].span().start(), 0);
        assert_eq!(tokens[0].span().end(), 10);
    }

    #[test]
    fn lex_doc_comment_as_trivia() {
        let tokens = lex("/// doc comment\nx");
        assert_eq!(tokens.len(), 1);
        assert!(tokens[0].has_leading_comment());
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 1);
        assert_eq!(doc_trivia[0].as_str(), "/// doc comment");
    }

    #[test]
    fn lex_triple_slash_is_doc_comment() {
        let tokens = lex("/// this is a doc comment\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 1);
        assert_eq!(doc_trivia[0].as_str(), "/// this is a doc comment");
    }

    #[test]
    fn lex_four_slashes_is_line_comment() {
        let tokens = lex("//// not a doc comment\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 0);
        // Should be a regular line comment instead
        let line_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| matches!(t, Trivia::LineComment(_)))
            .collect();
        assert_eq!(line_trivia.len(), 1);
    }

    #[test]
    fn lex_double_slash_is_line_comment_not_doc() {
        let tokens = lex("// regular comment\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 0);
    }

    #[test]
    fn lex_consecutive_doc_comments() {
        let tokens = lex("/// line one\n/// line two\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 2);
        assert_eq!(doc_trivia[0].as_str(), "/// line one");
        assert_eq!(doc_trivia[1].as_str(), "/// line two");
    }

    #[test]
    fn lex_empty_doc_comment() {
        let tokens = lex("///\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 1);
        assert_eq!(doc_trivia[0].as_str(), "///");
    }

    #[test]
    fn lex_five_slashes_is_line_comment() {
        let tokens = lex("///// five slashes\nx");
        assert_eq!(tokens.len(), 1);
        let doc_trivia: Vec<_> = tokens[0]
            .leading_trivia()
            .iter()
            .filter(|t| t.is_doc_comment())
            .collect();
        assert_eq!(doc_trivia.len(), 0);
    }

    #[test]
    fn lex_arrow_token() {
        // `->` is a dedicated Arrow token, not BinarySelector (ADR 0047)
        assert_eq!(lex_kinds("->"), vec![TokenKind::Arrow]);
    }

    #[test]
    fn lex_arrow_in_return_type_annotation() {
        // The return type annotation `-> Integer` lexes as Arrow + Identifier
        assert_eq!(
            lex_kinds("-> Integer"),
            vec![TokenKind::Arrow, TokenKind::Identifier("Integer".into()),]
        );
    }

    #[test]
    fn lex_minus_not_arrow() {
        // Bare `-` (not followed by `>`) still lexes as BinarySelector
        assert_eq!(
            lex_kinds("x - y"),
            vec![
                TokenKind::Identifier("x".into()),
                TokenKind::BinarySelector("-".into()),
                TokenKind::Identifier("y".into()),
            ]
        );
    }

    #[test]
    fn lex_double_minus_is_binary_selector() {
        // `--` greedily lexes as a single BinarySelector("--"), not Arrow
        assert_eq!(
            lex_kinds("--"),
            vec![TokenKind::BinarySelector("--".into())]
        );
    }

    // --- Unescaped brace error messages ---

    #[test]
    fn lex_unescaped_open_brace_produces_helpful_error() {
        // `"hello { world"` — the `{` starts interpolation, the closing `"`
        // is consumed by skip_nested_string which hits EOF, producing a
        // clear error instead of a confusing unterminated-string message.
        let kinds = lex_kinds(r#""hello { world""#);
        assert_eq!(kinds.len(), 1);
        match &kinds[0] {
            TokenKind::Error(msg) => {
                assert!(
                    msg.contains("unescaped {"),
                    "expected 'unescaped {{' in error, got: {msg}"
                );
                assert!(
                    msg.contains("\\{"),
                    "expected suggestion to use \\{{ in error, got: {msg}"
                );
            }
            other => panic!("expected Error token, got: {other:?}"),
        }
    }

    #[test]
    fn lex_unterminated_interpolation_at_eof() {
        // `"hello {x` — no closing `}` or `"`, just EOF.
        // This is genuinely incomplete input, so the error contains the raw text
        // (starts with `"`) rather than a diagnostic message. This ensures the
        // REPL's `is_input_complete` heuristic shows a continuation prompt.
        let kinds = lex_kinds("\"hello {x");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_unescaped_brace_recovery_continues_lexing() {
        // After the error for `"hello { world"`, the lexer should still
        // be able to lex subsequent tokens.
        let kinds = lex_kinds(r#""hello { world" x"#);
        assert!(
            kinds.len() >= 2,
            "expected at least 2 tokens, got: {kinds:?}"
        );
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
        // The `x` after the string should be lexed as an identifier.
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Identifier(s) if s.as_str() == "x")),
            "expected identifier 'x' after error recovery, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_unescaped_brace_error_is_diagnostic() {
        // Error messages that start with a lowercase letter are treated as
        // "diagnostic" errors (complete-but-invalid) rather than "incomplete
        // input" errors. This ensures the REPL doesn't wait for more input.
        let kinds = lex_kinds(r#""hello { world""#);
        match &kinds[0] {
            TokenKind::Error(msg) => {
                assert!(
                    msg.starts_with(|c: char| c.is_ascii_lowercase()),
                    "error message should start with lowercase for diagnostic classification, got: {msg}"
                );
            }
            other => panic!("expected Error token, got: {other:?}"),
        }
    }

    #[test]
    fn lex_unterminated_interpolation_is_incomplete() {
        // `"hello {x` (EOF) — genuinely incomplete input. The error is an
        // unterminated-string error, so the REPL treats it as incomplete
        // and shows a continuation prompt.
        let kinds = lex_kinds("\"hello {x");
        match &kinds[0] {
            TokenKind::Error(msg) => {
                assert!(
                    is_unterminated_error(msg),
                    "unterminated interpolation at EOF should be an unterminated-string error, got: {msg}"
                );
            }
            other => panic!("expected Error token, got: {other:?}"),
        }
    }

    #[test]
    fn lex_unmatched_brace_with_newline_after() {
        // `"before { after"\nx` — error for the string, then recovery
        // allows lexing the identifier on the next line.
        let kinds = lex_kinds("\"before { after\"\nx");
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Identifier(s) if s.as_str() == "x")),
            "expected identifier 'x' after recovery, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_unterminated_block_comment_in_interpolation() {
        // `"hello {x /* unclosed` — block comment never closes inside interpolation.
        // This is genuinely incomplete (EOF), so it produces a raw-text error.
        let kinds = lex_kinds("\"hello {x /* unclosed");
        assert_eq!(kinds.len(), 1);
        assert!(matches!(&kinds[0], TokenKind::Error(_)));
    }

    #[test]
    fn lex_doubled_braces_produces_error() {
        // `"Hello {{ world }}"` — doubled braces are not valid interpolation.
        let tokens = lex(r#""Hello {{ world }}""#);
        let kinds: Vec<_> = tokens.iter().map(|t| t.kind().clone()).collect();
        // Should produce StringStart, Error (for {{...}}), StringEnd
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Error(msg) if msg.contains("doubled {{"))),
            "expected 'doubled {{{{' error, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_doubled_braces_error_is_diagnostic() {
        // The error message should start with lowercase so it's treated
        // as a diagnostic (complete-but-invalid), not incomplete input.
        let tokens = lex(r#""Hello {{ world }}""#);
        for token in &tokens {
            if let TokenKind::Error(msg) = token.kind() {
                assert!(
                    msg.starts_with(|c: char| c.is_ascii_lowercase()),
                    "doubled-brace error should be diagnostic, got: {msg}"
                );
                return;
            }
        }
        panic!("expected an Error token in the output");
    }

    #[test]
    fn lex_doubled_braces_recovery_preserves_surrounding_text() {
        // `"before {{ x }} after"` — the literal segments should be preserved.
        let tokens = lex(r#""before {{ x }} after""#);
        let kinds: Vec<_> = tokens.iter().map(|t| t.kind().clone()).collect();
        assert!(
            matches!(&kinds[0], TokenKind::StringStart(s) if s.as_str() == "before "),
            "expected StringStart('before '), got: {:?}",
            kinds[0]
        );
        assert!(
            kinds
                .last()
                .is_some_and(|k| matches!(k, TokenKind::StringEnd(s) if s.as_str() == " after")),
            "expected StringEnd(' after'), got: {kinds:?}"
        );
    }

    #[test]
    fn lex_empty_doubled_braces() {
        // `"{{}}"` — doubled braces with nothing inside.
        let tokens = lex(r#""{{}}""#);
        let kinds: Vec<_> = tokens.iter().map(|t| t.kind().clone()).collect();
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Error(msg) if msg.contains("doubled"))),
            "expected 'doubled' error, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_doubled_braces_error_mentions_tuple_interpolation() {
        // ADR 0136: `{{` stays an error, but the message points at the
        // spaced form for interpolating a tuple literal.
        let tokens = lex(r#""{{a}}""#);
        let kinds: Vec<_> = tokens.iter().map(|t| t.kind().clone()).collect();
        assert!(
            kinds
                .iter()
                .any(|k| matches!(k, TokenKind::Error(msg) if msg.contains("{ {a, b} }"))),
            "expected tuple-interpolation hint, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_spaced_tuple_interpolation_is_interpolation() {
        // `"{ {a, b} }"` — an interpolated tuple literal, not a doubled brace.
        let tokens = lex(r#""got { {a, b} }""#);
        let kinds: Vec<_> = tokens.iter().map(|t| t.kind().clone()).collect();
        assert!(
            !kinds.iter().any(|k| matches!(k, TokenKind::Error(_))),
            "unexpected error token: {kinds:?}"
        );
        assert!(
            matches!(kinds.first(), Some(TokenKind::StringStart(s)) if s.as_str() == "got "),
            "expected StringStart, got: {kinds:?}"
        );
        assert!(kinds.contains(&TokenKind::LeftBrace));
        assert!(kinds.contains(&TokenKind::RightBrace));
    }

    // === Package qualifier `@` (ADR 0070) ===

    #[test]
    fn lex_package_qualifier_infix() {
        // `json@Parser` — `@` immediately after identifier is a package qualifier
        assert_eq!(
            lex_kinds("json@Parser"),
            vec![
                TokenKind::Identifier("json".into()),
                TokenKind::At,
                TokenKind::Identifier("Parser".into()),
            ]
        );
    }

    #[test]
    fn lex_package_qualifier_in_expression() {
        // `json@Parser parse: x` — qualified class reference used as receiver
        assert_eq!(
            lex_kinds("json@Parser parse: x"),
            vec![
                TokenKind::Identifier("json".into()),
                TokenKind::At,
                TokenKind::Identifier("Parser".into()),
                TokenKind::Keyword("parse:".into()),
                TokenKind::Identifier("x".into()),
            ]
        );
    }

    #[test]
    fn lex_package_qualifier_not_confused_with_directive() {
        // `@primitive` should still be a directive
        assert_eq!(lex_kinds("@primitive"), vec![TokenKind::AtPrimitive]);
        // `@intrinsic` should still be a directive
        assert_eq!(lex_kinds("@intrinsic"), vec![TokenKind::AtIntrinsic]);
        // `@expect` should still be a directive
        assert_eq!(lex_kinds("@expect"), vec![TokenKind::AtExpect]);
    }

    #[test]
    fn lex_directive_then_package_qualifier() {
        // `@primitive` followed by `json@Parser` on next line
        assert_eq!(
            lex_kinds("@primitive\njson@Parser"),
            vec![
                TokenKind::AtPrimitive,
                TokenKind::Identifier("json".into()),
                TokenKind::At,
                TokenKind::Identifier("Parser".into()),
            ]
        );
    }

    #[test]
    fn lex_at_parser_no_package_gives_helpful_error() {
        // `@Parser` — starts with `@` (directive position) but uppercase identifier
        // should give a helpful error about missing package name
        let kinds = lex_kinds("@Parser");
        assert_eq!(kinds.len(), 1);
        assert!(
            matches!(&kinds[0], TokenKind::Error(msg) if msg.contains("missing package name")),
            "expected 'missing package name' error, got: {kinds:?}"
        );
    }

    #[test]
    fn lex_space_before_at_is_directive_not_qualifier() {
        // `json @Parser` — space before `@` means `json` is an identifier and
        // `@Parser` is a directive-position `@` (which should error)
        let kinds = lex_kinds("json @Parser");
        assert_eq!(kinds.len(), 2);
        assert_eq!(kinds[0], TokenKind::Identifier("json".into()));
        assert!(matches!(&kinds[1], TokenKind::Error(_)));
    }

    #[test]
    fn lex_package_qualifier_span_is_correct() {
        let tokens = lex("json@Parser");
        assert_eq!(tokens.len(), 3);
        // `json` at 0..4
        assert_eq!(tokens[0].span().start(), 0);
        assert_eq!(tokens[0].span().end(), 4);
        // `@` at 4..5
        assert_eq!(tokens[1].span().start(), 4);
        assert_eq!(tokens[1].span().end(), 5);
        // `Parser` at 5..11
        assert_eq!(tokens[2].span().start(), 5);
        assert_eq!(tokens[2].span().end(), 11);
    }

    #[test]
    fn lex_package_qualifier_with_underscore() {
        // `my_pkg@MyClass` — underscore in package name
        assert_eq!(
            lex_kinds("my_pkg@MyClass"),
            vec![
                TokenKind::Identifier("my_pkg".into()),
                TokenKind::At,
                TokenKind::Identifier("MyClass".into()),
            ]
        );
    }

    /// The REPL's `beamtalk_repl_editor_context` module
    /// (`runtime/apps/beamtalk_workspace/src/beamtalk_repl_editor_context.erl`) has a
    /// hand-rolled Erlang mirror of `lex_string`/`lex_character`'s span
    /// computation (`skip_string_literal/1`/`skip_character_literal/1`),
    /// needed because the workspace app cannot depend on this Rust crate. A
    /// shared corpus fixture
    /// (`runtime/apps/beamtalk_workspace/test/fixtures/
    /// string_and_character_literal_span_corpus.json`) pins both
    /// implementations to the same cases — string escapes (backslash and
    /// doubled-quote) and character-literal payloads — so the two can't
    /// silently drift apart. The Erlang side asserts the identical cases in
    /// `beamtalk_repl_editor_context_tests:string_and_character_literal_span_matches_shared_corpus_test/0`.
    #[test]
    fn string_and_character_literal_span_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!().join(
            "runtime/apps/beamtalk_workspace/test/fixtures/\
             string_and_character_literal_span_corpus.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let kind = case["kind"].as_str().expect("case.kind is a string");
            let source = case["source"].as_str().expect("case.source is a string");
            let expected_end = case["expected_end"]
                .as_u64()
                .expect("case.expected_end is a number");
            let why = case["why"].as_str().unwrap_or("");
            let tokens = lex(source);
            assert!(
                !tokens.is_empty(),
                "expected at least one token for {source:?} ({why})"
            );
            assert!(
                matches!(
                    (kind, tokens[0].kind()),
                    ("string", TokenKind::String(_) | TokenKind::StringStart(_))
                        | ("character", TokenKind::Character(_))
                ) || (kind == "unterminated_string"
                    && matches!(
                        tokens[0].kind(),
                        TokenKind::Error(m) if m.contains("string literal starting at")
                    )),
                "expected a {kind} token for {source:?}, got {:?} ({why})",
                tokens[0].kind()
            );
            // An interpolated string lexes as `StringStart … StringEnd`; the
            // literal's extent ends with the `StringEnd` token.
            let last = if matches!(tokens[0].kind(), TokenKind::StringStart(_)) {
                tokens
                    .iter()
                    .find(|t| matches!(t.kind(), TokenKind::StringEnd(_)))
                    .unwrap_or_else(|| panic!("no StringEnd for {source:?} ({why})"))
            } else {
                &tokens[0]
            };
            assert_eq!(
                u64::from(last.span().end()),
                expected_end,
                "span-end mismatch for {source:?} ({why})"
            );
        }
    }

    /// `beamtalk_repl_editor_context`'s hover scanner has a hand-rolled Erlang
    /// mirror of `lex_line_comment`'s span computation
    /// (`skip_line_comment/1`), for the same
    /// cross-crate-dependency reason as the string/character mirror above. A
    /// shared corpus fixture
    /// (`runtime/apps/beamtalk_workspace/test/fixtures/comment_span_corpus.json`)
    /// pins both implementations to the same cases. Every corpus source
    /// starts with the comment at offset 0 and has no leading trivia of its
    /// own, so the comment is always the first entry in whatever token's
    /// leading trivia collects it (the next real token's, or EOF's if the
    /// comment runs to end of input) — its text length is directly
    /// comparable to the Erlang side's consumed-character count. The Erlang
    /// side asserts the identical cases in
    /// `beamtalk_repl_editor_context_tests:comment_span_matches_shared_corpus_test/0`.
    #[test]
    fn comment_span_matches_shared_corpus() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_workspace/test/fixtures/comment_span_corpus.json");
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        for case in &cases {
            let kind = case["kind"].as_str().expect("case.kind is a string");
            let source = case["source"].as_str().expect("case.source is a string");
            let expected_end = case["expected_end"]
                .as_u64()
                .expect("case.expected_end is a number");
            let why = case["why"].as_str().unwrap_or("");
            let tokens = lex_with_eof(source);
            assert!(
                !tokens.is_empty(),
                "expected at least an EOF token for {source:?} ({why})"
            );
            if kind == "block_comment_opener" {
                // The opener is one error token to the end of its line (BT-5229).
                assert!(
                    matches!(tokens[0].kind(), TokenKind::Error(m) if m == BLOCK_COMMENT_MESSAGE),
                    "expected the block-comment diagnostic for {source:?}, got {:?} ({why})",
                    tokens[0].kind()
                );
                assert_eq!(
                    u64::from(tokens[0].span().end()),
                    expected_end,
                    "span-end mismatch for {source:?} ({why})"
                );
                continue;
            }
            let leading = tokens[0].leading_trivia();
            assert!(
                !leading.is_empty(),
                "expected leading trivia for {source:?} ({why})"
            );
            let comment = &leading[0];
            assert!(
                matches!((kind, comment), ("line_comment", Trivia::LineComment(_))),
                "expected a {kind} for {source:?}, got {comment:?} ({why})"
            );
            assert_eq!(
                comment.as_str().len() as u64,
                expected_end,
                "span-end mismatch for {source:?} ({why})"
            );
        }
    }

    /// Lexer-token category name used by the REPL completion corpora.
    fn corpus_category(kind: &TokenKind) -> &'static str {
        match kind {
            TokenKind::Identifier(_) => "identifier",
            TokenKind::Integer(_) => "integer",
            TokenKind::Float(_) => "float",
            TokenKind::String(_) => "string",
            TokenKind::StringStart(_) => "string_start",
            TokenKind::StringSegment(_) => "string_segment",
            TokenKind::StringEnd(_) => "string_end",
            TokenKind::Symbol(_) => "symbol",
            TokenKind::Character(_) => "character",
            TokenKind::Keyword(_) => "keyword",
            TokenKind::BinarySelector(_) => "binary_selector",
            TokenKind::LeftParen => "left_paren",
            TokenKind::RightParen => "right_paren",
            TokenKind::PipeGt => "pipe_gt",
            TokenKind::GtGt => "gt_gt",
            TokenKind::Error(_) => "error",
            _ => "other",
        }
    }

    fn read_corpus(name: &str) -> Vec<serde_json::Value> {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("runtime/apps/beamtalk_workspace/test/fixtures")
            .join(name);
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("corpus is a JSON array");
        assert!(!cases.is_empty(), "corpus must have cases");
        cases
    }

    fn corpus_tokens(source: &str) -> Vec<(&'static str, String)> {
        lex(source)
            .iter()
            .map(|t| {
                (
                    corpus_category(t.kind()),
                    source[t.span().start() as usize..t.span().end() as usize].to_string(),
                )
            })
            .collect()
    }

    /// Reference chain derivation from real lexer tokens: `a |> m1 m2` is
    /// the chain `a m1 m2` (ADR 0145). Returns `(receiver, hops)` where a hop
    /// is `("unary" | "binary", selector)`; `unary_only` rejects binary hops.
    fn lexer_chain(
        tokens: &[(&'static str, String)],
        unary_only: bool,
    ) -> Option<(String, Vec<(&'static str, String)>)> {
        let toks: Vec<_> = tokens.iter().filter(|(c, _)| *c != "pipe_gt").collect();
        if toks.len() < 2
            || toks
                .iter()
                .any(|(c, _)| matches!(*c, "left_paren" | "right_paren" | "gt_gt"))
        {
            return None;
        }
        let mut hops = Vec::new();
        let mut rest = toks[1..].iter();
        while let Some((cat, text)) = rest.next() {
            match *cat {
                "identifier" => hops.push(("unary", text.clone())),
                "binary_selector" if !unary_only => {
                    let (arg_cat, _) = rest.next()?;
                    if *arg_cat == "keyword" {
                        return None;
                    }
                    hops.push(("binary", text.clone()));
                }
                _ => return None,
            }
        }
        if hops.is_empty() {
            return None;
        }
        Some((toks[0].1.clone(), hops))
    }

    /// BT-4916: the Erlang send-chain tokenisers
    /// (`beamtalk_repl_editor_context:tokenise_send_chain/1`,
    /// `tokenise_binary_chain/1`) stay in Erlang because completion runs
    /// in-process on half-typed lines (ADR 0045). The shared corpus
    /// `completion_send_chain_corpus.json` pins them to this lexer: each case
    /// lists the lexer's token categories, and the chain derived from the real
    /// tokens must equal the case's `lexer_view` (when it records an intended
    /// `divergence` from the Erlang result) or else its `unary` / `binary`
    /// expectation. The Erlang side asserts the same expectations in
    /// `beamtalk_repl_editor_context_tests:send_chain_matches_shared_corpus_test/0`.
    #[test]
    fn completion_send_chain_matches_shared_corpus() {
        for case in &read_corpus("completion_send_chain_corpus.json") {
            let expr = case["expr"].as_str().expect("expr is a string");
            let why = case["why"].as_str().unwrap_or("");
            let tokens = corpus_tokens(expr);
            let categories: Vec<&str> = tokens.iter().map(|(c, _)| *c).collect();
            let expected_cats: Vec<&str> = case["tokens"]
                .as_array()
                .expect("tokens is an array")
                .iter()
                .map(|v| v.as_str().expect("category is a string"))
                .collect();
            assert_eq!(
                categories, expected_cats,
                "token categories for {expr:?} ({why})"
            );

            let view = case.get("lexer_view").unwrap_or(case);
            if case.get("divergence").is_some() {
                assert_ne!(
                    case.get("lexer_view"),
                    None,
                    "divergence without lexer_view for {expr:?}"
                );
            }
            let unary = lexer_chain(&tokens, true)
                .map(|(r, hops)| (r, hops.into_iter().map(|(_, s)| s).collect::<Vec<_>>()));
            let want_unary = view["unary"].as_object().map(|o| {
                (
                    o["receiver"].as_str().unwrap().to_string(),
                    o["selectors"]
                        .as_array()
                        .unwrap()
                        .iter()
                        .map(|s| s.as_str().unwrap().to_string())
                        .collect::<Vec<_>>(),
                )
            });
            assert_eq!(unary, want_unary, "unary chain for {expr:?} ({why})");

            let binary = lexer_chain(&tokens, false);
            let want_binary = view["binary"].as_object().map(|o| {
                (
                    o["receiver"].as_str().unwrap().to_string(),
                    o["hops"]
                        .as_array()
                        .unwrap()
                        .iter()
                        .map(|h| {
                            let kind = match h[0].as_str().unwrap() {
                                "unary" => "unary",
                                _ => "binary",
                            };
                            (kind, h[1].as_str().unwrap().to_string())
                        })
                        .collect::<Vec<_>>(),
                )
            });
            assert_eq!(binary, want_binary, "binary chain for {expr:?} ({why})");
        }
    }

    /// BT-4916: `beamtalk_repl_editor_context:receiver_literal_class/1` (the
    /// literal half of the completion receiver classifier) is pinned to this
    /// lexer by `completion_receiver_literal_corpus.json`. A receiver that
    /// lexes as exactly one Integer token, or as a string, completes as
    /// `Integer` / `String`; each case's `class` is the Erlang verdict and
    /// `lexer_class` (with a `divergence` note) the lexer's where they differ
    /// on purpose. The Erlang side asserts `class` in
    /// `beamtalk_repl_editor_context_tests:receiver_literal_class_matches_shared_corpus_test/0`.
    #[test]
    fn completion_receiver_literal_matches_shared_corpus() {
        for case in &read_corpus("completion_receiver_literal_corpus.json") {
            let receiver = case["receiver"].as_str().expect("receiver is a string");
            let why = case["why"].as_str().unwrap_or("");
            let tokens = corpus_tokens(receiver);
            let categories: Vec<&str> = tokens.iter().map(|(c, _)| *c).collect();
            let expected_cats: Vec<&str> = case["tokens"]
                .as_array()
                .expect("tokens is an array")
                .iter()
                .map(|v| v.as_str().expect("category is a string"))
                .collect();
            assert_eq!(
                categories, expected_cats,
                "token categories for {receiver:?} ({why})"
            );

            let lexer_class = match categories.as_slice() {
                ["integer"] => Some("Integer"),
                ["string"] | ["string_start", ..] => Some("String"),
                _ => None,
            };
            let want = if case.get("divergence").is_some() {
                case["lexer_class"].as_str()
            } else {
                case["class"].as_str()
            };
            assert_eq!(lexer_class, want, "lexer class for {receiver:?} ({why})");
            if case.get("divergence").is_some() {
                assert_ne!(
                    case["class"].as_str(),
                    want,
                    "a divergence note on {receiver:?} must actually differ ({why})"
                );
            }
        }
    }

    /// BT-4927: the receiver *token* that ends a line decides whether
    /// completion sees a negative literal (`-5`) or a binary send (`a - 5`).
    /// The lexer's rule is purely lexical: a `-` directly followed by a digit
    /// is part of the number token whatever precedes it; a spaced `- 5` is the
    /// binary selector. `completion_negative_literal_context_corpus.json`
    /// pins `beamtalk_repl_editor_context:receiver_literal_class/1` on the last
    /// whitespace-separated token of each source to the class of the lexer's
    /// last token. The Erlang side is
    /// `beamtalk_repl_editor_context_tests:negative_literal_context_matches_shared_corpus_test/0`.
    #[test]
    fn completion_negative_literal_context_matches_shared_corpus() {
        for case in &read_corpus("completion_negative_literal_context_corpus.json") {
            let source = case["source"].as_str().expect("source is a string");
            let why = case["why"].as_str().unwrap_or("");
            let tokens = corpus_tokens(source);
            let categories: Vec<&str> = tokens.iter().map(|(c, _)| *c).collect();
            let expected_cats: Vec<&str> = case["tokens"]
                .as_array()
                .expect("tokens is an array")
                .iter()
                .map(|v| v.as_str().expect("category is a string"))
                .collect();
            assert_eq!(
                categories, expected_cats,
                "token categories for {source:?} ({why})"
            );

            let (last_cat, last_text) = tokens.last().expect("source lexes to a token");
            let lexer_class = (*last_cat == "integer").then_some("Integer");
            if case.get("divergence").is_some() {
                assert_eq!(
                    lexer_class,
                    case["lexer_class"].as_str(),
                    "lexer class for {source:?} ({why})"
                );
                assert_ne!(
                    case["class"].as_str(),
                    lexer_class,
                    "a divergence note on {source:?} must actually differ ({why})"
                );
            } else {
                assert_eq!(
                    lexer_class,
                    case["class"].as_str(),
                    "lexer class for {source:?} ({why})"
                );
                assert_eq!(
                    Some(last_text.as_str()),
                    case["receiver_token"].as_str(),
                    "receiver token for {source:?} ({why})"
                );
            }
        }
    }
}
