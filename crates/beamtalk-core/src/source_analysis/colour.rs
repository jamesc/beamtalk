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

use super::lexer::lex_with_short_spans;
use super::{Span, Token, TokenKind, Trivia};
use std::collections::HashMap;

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
    // The end of the file is a token too: the last comment belongs to it.
    let (tokens, short_spans) = lex_with_short_spans(source);
    let whole_of: HashMap<u32, Span> = short_spans
        .iter()
        .map(|short| (short.span.start(), short.whole))
        .collect();
    for token in tokens {
        let span = token.span();
        let whole = match token.kind() {
            TokenKind::Error(_) => whole_of.get(&span.start()).copied().unwrap_or(span),
            _ => span,
        };
        let trailing = previous.as_ref().map_or(&[][..], Token::trailing_trivia);
        let leading = token.leading_trivia();
        let leading_at = whole.start().saturating_sub(trivia_len(leading));
        colour_comments(trailing, end, &mut spans);
        colour_uncovered(source, end + trivia_len(trailing), leading_at, &mut spans);
        colour_comments(leading, leading_at, &mut spans);
        if let Some(class) = class_of(&token, previous.as_ref()) {
            push(&mut spans, span.start(), span.end(), class);
        }
        end = whole.end();
        previous = Some(token);
    }
    spans
}

/// What neither a token nor its trivia covers: the braces of an interpolation,
/// and what stands on lines of its own before the closing one.
fn colour_uncovered(source: &str, start: u32, end: u32, spans: &mut Vec<ColourSpan>) {
    let mut at = start;
    let mut rest = source.get(start as usize..end as usize).unwrap_or("");
    while let Some(first) = rest.chars().next() {
        let (length, class) = if rest.starts_with("//") {
            let line = rest.find('\n').unwrap_or(rest.len());
            (line, Some(ColourClass::Comment))
        } else if matches!(first, '{' | '}') {
            (1, Some(ColourClass::Interpolation))
        } else {
            (first.len_utf8(), None)
        };
        let (text, after) = rest.split_at(length);
        let next = at + byte_len(text);
        if let Some(class) = class {
            push(spans, at, next, class);
        }
        at = next;
        rest = after;
    }
}

fn colour_comments(trivia: &[Trivia], mut at: u32, spans: &mut Vec<ColourSpan>) {
    for part in trivia {
        let end = at + byte_len(part.as_str());
        if part.is_comment() {
            push(spans, at, end, ColourClass::Comment);
        }
        at = end;
    }
}

fn trivia_len(trivia: &[Trivia]) -> u32 {
    trivia.iter().map(|part| byte_len(part.as_str())).sum()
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
        for source in [
            r#""a \q http://x" foo"#,
            r#""a \q // b" foo"#,
            r#""\q {y}" foo"#,
        ] {
            assert_eq!(colours(source), [("foo", ColourClass::Name)], "{source}");
        }
    }

    #[test]
    fn a_comment_after_an_error_is_still_a_comment() {
        for source in [
            "x § // why\ny",
            "x := \"\\q\" // why\ny",
            "x := \"\\q\"\n// why",
        ] {
            let colours = colours(source);
            assert!(
                colours.contains(&("// why", ColourClass::Comment)),
                "{source}: {colours:?}"
            );
        }
    }

    #[test]
    fn an_error_inside_an_interpolation_leaves_its_braces_coloured() {
        for source in ["\"{x §}\"", "\"{x § }\"", "\"{§}{y}\""] {
            let colours = colours(source);
            for brace in ["{", "}"] {
                assert_eq!(
                    colours
                        .iter()
                        .filter(|c| **c == (brace, ColourClass::Interpolation))
                        .count(),
                    source.matches(brace).count(),
                    "{source}: {colours:?}"
                );
            }
        }
    }

    #[test]
    fn a_comment_around_an_unknown_escape_is_where_it_is_written() {
        for (source, comment) in [
            ("// note\n\"\\q\"", "// note"),
            ("// a\n\"é\\q\"", "// a"),
            ("\"{\"\\q\" // é\n}\"", "// é"),
            ("\"\\q\" // a\n// a\n\"é\\q // a\"", "// a"),
        ] {
            let spans = colour_spans(source);
            let comments: Vec<_> = spans
                .iter()
                .filter(|c| c.class == ColourClass::Comment)
                .map(|c| &source[c.span.start() as usize..c.span.end() as usize])
                .collect();
            assert!(!comments.is_empty(), "{source}");
            assert!(
                comments.iter().all(|c| *c == comment),
                "{source}: {comments:?}"
            );
        }
    }

    #[test]
    fn a_comment_on_the_last_line_of_an_interpolation_is_a_comment() {
        assert_eq!(
            colours("\"{x\n// {a}\n}\""),
            [
                ("\"", ColourClass::String),
                ("{", ColourClass::Interpolation),
                ("x", ColourClass::Name),
                ("// {a}", ColourClass::Comment),
                ("}", ColourClass::Interpolation),
                ("\"", ColourClass::String),
            ]
        );
    }

    /// Every way to put a few awkward pieces one after another.
    #[test]
    fn spans_are_in_order_and_whole_characters_whatever_the_source() {
        const PIECES: [&str; 10] = ["\"", "\\q", "{", "}", "// é", "\n", " ", "x", "é", "§"];
        for n in 0..PIECES.len().pow(5) {
            let source: String = (0..5)
                .map(|place| PIECES[n / PIECES.len().pow(place) % PIECES.len()])
                .collect();
            let mut end = 0;
            for c in colour_spans(&source) {
                let (from, to) = (c.span.start() as usize, c.span.end() as usize);
                assert!(from >= end, "{source:?}");
                let text = source.get(from..to).unwrap_or_else(|| panic!("{source:?}"));
                if c.class == ColourClass::Comment {
                    assert!(text.starts_with("//"), "{source:?}: {text:?}");
                }
                end = to;
            }
        }
    }
}
