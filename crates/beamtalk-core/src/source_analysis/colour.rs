// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What colour a piece of source has: the lexer's tokens as a small set of classes.
//!
//! **DDD Context:** Source Analysis
//!
//! The lexer is the authority on where a token starts and what it is (ADR 0169
//! Decision 7). Rust code that colours Beamtalk source calls [`colour_spans`].
//! The two colourers that cannot call it, the LiveView IDE's browser tokenizer
//! (`editors/liveview/assets/js/hooks/bt_tokenize.js`) and the `TextMate` grammar
//! (`editors/vscode/syntaxes/beamtalk.tmLanguage.json`), are held to it by the
//! fixture `tests/fixtures/colour_cases.json`, which `tests/colour_fixture.rs`
//! generates.

use super::{Span, Token, TokenKind, lex};

/// The colour of one [`ColourSpan`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ColourClass {
    /// `// …` and `/// …`
    Comment,
    /// A string's text with its quotes, or a character literal.
    String,
    /// The `{` and `}` around an interpolated expression. The expression itself
    /// is coloured as code.
    Interpolation,
    /// `#name`, `#'quoted name'`
    Symbol,
    /// An integer or a float, with its sign when it has one.
    Number,
    /// One part of a keyword message or method name: `at:`
    Keyword,
    /// `self`, `super`, `nil`, `true`, `false`
    Reserved,
    /// A capitalised name, which is a class.
    Class,
    /// Any other name: a variable, or a unary message.
    Name,
    /// A name directly after a `.`: the `count` of `self.count`
    Field,
    /// `+`, `<=`, `++` and the other binary selectors.
    Binary,
    /// `:=`
    Assign,
    /// `^`
    Return,
    /// `=>`
    MethodArrow,
    /// `->`
    Arrow,
    /// `!`
    Send,
    /// `;`
    Cascade,
    /// `|>`
    Pipeline,
    /// `@primitive` and the other directives.
    Directive,
    /// Brackets, `,`, `.`, `|`, `::` and what else holds the code together.
    Punctuation,
}

impl ColourClass {
    /// The class's name in the shared fixture, and in the browser tokenizer.
    #[must_use]
    pub fn name(self) -> &'static str {
        match self {
            Self::Comment => "comment",
            Self::String => "string",
            Self::Interpolation => "interp",
            Self::Symbol => "symbol",
            Self::Number => "number",
            Self::Keyword => "keyword",
            Self::Reserved => "reserved",
            Self::Class => "global",
            Self::Name => "var",
            Self::Field => "field",
            Self::Binary => "binary",
            Self::Assign => "assign",
            Self::Return => "return",
            Self::MethodArrow => "arrow",
            Self::Arrow => "match",
            Self::Send => "send",
            Self::Cascade => "cascade",
            Self::Pipeline => "pipe",
            Self::Directive => "directive",
            Self::Punctuation => "punct",
        }
    }
}

/// A stretch of source and its colour.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ColourSpan {
    /// Where it is, in bytes.
    pub span: Span,
    /// Its colour.
    pub class: ColourClass,
}

/// The coloured parts of `source`, in order and without overlap. What is between
/// them (whitespace, and text the lexer reports as an error) has no colour.
#[must_use]
pub fn colour_spans(source: &str) -> Vec<ColourSpan> {
    let mut spans = Vec::new();
    let mut end = 0;
    let mut previous: Option<Token> = None;
    for token in lex(source) {
        let span = token.span();
        // A string's error token can point inside a literal already passed.
        if span.start() >= end {
            colour_gap(source, end, span.start(), previous.as_ref(), &mut spans);
            if let Some(class) = class_of(&token, previous.as_ref()) {
                push(&mut spans, span.start(), span.end(), class);
            }
        }
        end = end.max(span.end());
        previous = Some(token);
    }
    let length = u32::try_from(source.len()).unwrap_or(u32::MAX);
    colour_gap(source, end, length, previous.as_ref(), &mut spans);
    spans
}

/// Between two tokens is only trivia, and the braces of an interpolation, which
/// no token covers. After an error there can also be the rest of what the lexer
/// gave up on (a string with an unknown escape), which has no colour.
fn colour_gap(
    source: &str,
    start: u32,
    end: u32,
    previous: Option<&Token>,
    spans: &mut Vec<ColourSpan>,
) {
    let Some(gap) = source.get(start as usize..end as usize) else {
        return;
    };
    let after_error = previous.is_some_and(|p| matches!(p.kind(), TokenKind::Error(_)));
    if after_error && !gap.trim_start().starts_with("//") {
        return;
    }
    let mut at = start;
    for line in gap.split_inclusive('\n') {
        let mut offset = at;
        for (i, c) in line.char_indices() {
            if line[i..].starts_with("//") {
                let text = line[i..].trim_end_matches(['\n', '\r']);
                push(spans, offset, offset + byte_len(text), ColourClass::Comment);
                break;
            }
            let after = offset + u32::try_from(c.len_utf8()).unwrap_or(1);
            if matches!(c, '{' | '}') {
                push(spans, offset, after, ColourClass::Interpolation);
            }
            offset = after;
        }
        at += byte_len(line);
    }
}

fn byte_len(text: &str) -> u32 {
    u32::try_from(text.len()).unwrap_or(u32::MAX)
}

fn push(spans: &mut Vec<ColourSpan>, start: u32, end: u32, class: ColourClass) {
    if end > start {
        spans.push(ColourSpan {
            span: Span::new(start, end),
            class,
        });
    }
}

fn class_of(token: &Token, previous: Option<&Token>) -> Option<ColourClass> {
    Some(match token.kind() {
        TokenKind::Identifier(name) => {
            let after_dot = previous.is_some_and(|p| {
                matches!(p.kind(), TokenKind::Period) && p.span().end() == token.span().start()
            });
            match name.as_str() {
                _ if after_dot => ColourClass::Field,
                "self" | "super" | "nil" | "true" | "false" => ColourClass::Reserved,
                name if name.starts_with(char::is_uppercase) => ColourClass::Class,
                _ => ColourClass::Name,
            }
        }
        TokenKind::Integer(_) | TokenKind::Float(_) => ColourClass::Number,
        TokenKind::String(_)
        | TokenKind::StringStart(_)
        | TokenKind::StringSegment(_)
        | TokenKind::StringEnd(_)
        | TokenKind::Character(_) => ColourClass::String,
        TokenKind::Symbol(_) => ColourClass::Symbol,
        TokenKind::Keyword(_) => ColourClass::Keyword,
        // The lexer has no token of its own for the separator.
        TokenKind::BinarySelector(selector) if selector == "," => ColourClass::Punctuation,
        TokenKind::BinarySelector(_) | TokenKind::LtLt | TokenKind::GtGt => ColourClass::Binary,
        TokenKind::Assign => ColourClass::Assign,
        TokenKind::Caret => ColourClass::Return,
        TokenKind::Semicolon => ColourClass::Cascade,
        TokenKind::Bang => ColourClass::Send,
        TokenKind::PipeGt => ColourClass::Pipeline,
        TokenKind::Arrow => ColourClass::Arrow,
        TokenKind::FatArrow => ColourClass::MethodArrow,
        TokenKind::AtPrimitive
        | TokenKind::AtIntrinsic
        | TokenKind::AtExpect
        | TokenKind::AtUnchecked => ColourClass::Directive,
        TokenKind::LeftParen
        | TokenKind::RightParen
        | TokenKind::LeftBracket
        | TokenKind::RightBracket
        | TokenKind::LeftBrace
        | TokenKind::RightBrace
        | TokenKind::MapOpen
        | TokenKind::ListOpen
        | TokenKind::ArrayOpen
        | TokenKind::Period
        | TokenKind::Pipe
        | TokenKind::Colon
        | TokenKind::DoubleColon
        | TokenKind::Hash
        | TokenKind::Ellipsis
        | TokenKind::At => ColourClass::Punctuation,
        TokenKind::Eof | TokenKind::Error(_) => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::{ColourClass, colour_spans};

    fn colours(source: &str) -> Vec<(&str, ColourClass)> {
        colour_spans(source)
            .into_iter()
            .map(|c| {
                (
                    &source[c.span.start() as usize..c.span.end() as usize],
                    c.class,
                )
            })
            .collect()
    }

    #[test]
    fn the_rest_of_a_string_the_lexer_gave_up_on_has_no_colour() {
        for source in [r#""a \q http://x" foo"#, r#""\q {y}" foo"#] {
            assert_eq!(colours(source), [("foo", ColourClass::Name)], "{source}");
        }
    }

    #[test]
    fn a_comment_after_an_error_is_still_a_comment() {
        let colours = colours("x § // why\ny");
        assert!(
            colours.contains(&("// why", ColourClass::Comment)),
            "{colours:?}"
        );
    }
}
