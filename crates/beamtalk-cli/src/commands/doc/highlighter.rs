// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Syntax highlighting for Beamtalk source code.
//!
//! **DDD Context:** CLI / Documentation

use std::fmt::Write as _;

use beamtalk_core::source_analysis::{ColourClass, colour_spans};

use super::renderer::html_escape;

/// Syntax-highlight Beamtalk source code.
///
/// Wraps what the lexer finds ([`colour_spans`]) in HTML span tags; the text
/// itself is unchanged, apart from escaping.
pub(super) fn highlight_beamtalk(code: &str) -> String {
    let mut result = String::new();
    let mut end = 0;
    for colour in colour_spans(code) {
        let (start, stop) = (colour.span.start() as usize, colour.span.end() as usize);
        result.push_str(&html_escape(&code[end..start]));
        let text = &code[start..stop];
        let escaped = html_escape(text);
        match css_class(colour.class, text) {
            Some(class) => {
                let _ = write!(result, "<span class=\"{class}\">{escaped}</span>");
            }
            None => result.push_str(&escaped),
        }
        end = stop;
    }
    result.push_str(&html_escape(&code[end..]));
    result
}

/// The class of `assets.rs`'s stylesheet, or `None` for plain text.
fn css_class(class: ColourClass, text: &str) -> Option<&'static str> {
    match class {
        ColourClass::Comment => Some("hl-comment"),
        ColourClass::String => Some("hl-string"),
        ColourClass::Symbol => Some("hl-symbol"),
        ColourClass::Number => Some("hl-number"),
        ColourClass::Keyword => Some("hl-selector"),
        ColourClass::Class => Some("hl-class"),
        ColourClass::Reserved if text == "self" => Some("hl-self"),
        ColourClass::Reserved | ColourClass::Directive => Some("hl-keyword"),
        ColourClass::Interpolation
        | ColourClass::Name
        | ColourClass::Field
        | ColourClass::Binary
        | ColourClass::Assign
        | ColourClass::Return
        | ColourClass::MethodArrow
        | ColourClass::Arrow
        | ColourClass::Send
        | ColourClass::Cascade
        | ColourClass::Pipeline
        | ColourClass::Punctuation => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // What a token is, the lexer's own tests and `colour_fixture.rs` cover. These
    // cover the HTML.

    #[test]
    fn wraps_each_kind_the_stylesheet_colours() {
        for (code, class) in [
            ("// a comment", "hl-comment"),
            ("42", "hl-number"),
            ("-3.14", "hl-number"),
            ("#at:put:", "hl-symbol"),
            ("ifTrue:", "hl-selector"),
            ("Counter", "hl-class"),
            ("self", "hl-self"),
            ("nil", "hl-keyword"),
            ("super", "hl-keyword"),
            ("@primitive", "hl-keyword"),
        ] {
            assert_eq!(
                highlight_beamtalk(code),
                format!("<span class=\"{class}\">{code}</span>")
            );
        }
    }

    #[test]
    fn leaves_other_code_plain_and_keeps_its_spacing() {
        assert_eq!(highlight_beamtalk("total  := x\n"), "total  := x\n");
        assert_eq!(highlight_beamtalk(""), "");
    }

    #[test]
    fn colours_code_inside_a_string_as_code() {
        assert_eq!(
            highlight_beamtalk("\"n: {self}\""),
            "<span class=\"hl-string\">&quot;n: </span>{<span class=\"hl-self\">self</span>}\
             <span class=\"hl-string\">&quot;</span>"
        );
    }

    #[test]
    fn a_block_comment_opener_is_not_a_comment() {
        // BT-5229: `/* ... */` is not a comment in Beamtalk.
        assert!(!highlight_beamtalk("/* block */ x").contains("hl-comment"));
    }

    #[test]
    fn escapes_html_everywhere() {
        assert_eq!(
            highlight_beamtalk("a < b // <i>\n\"<b>\""),
            "a &lt; b <span class=\"hl-comment\">// &lt;i&gt;</span>\n\
             <span class=\"hl-string\">&quot;&lt;b&gt;&quot;</span>"
        );
    }

    #[test]
    fn keeps_text_the_lexer_rejects() {
        for code in [
            "'single'",
            "\"never closed",
            "é := 1",
            "\"bad \\q escape\"",
            "\"{}\"",
        ] {
            let html = highlight_beamtalk(code);
            let mut text = String::new();
            let mut in_tag = false;
            for c in html.chars() {
                match c {
                    '<' => in_tag = true,
                    '>' => in_tag = false,
                    c if !in_tag => text.push(c),
                    _ => {}
                }
            }
            assert_eq!(text, html_escape(code));
        }
    }
}
