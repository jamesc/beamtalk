// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Text that neither the user nor Beamtalk wrote, such as a package's README
//! (BT-7474), in a form that can't pass for anything else in a tool's answer.

/// Characters that don't show or that turn the text around them, as inclusive
/// ranges. The IDE has the same (`BtAttach.Agent.Quoted`), and
/// `tests/fixtures/hidden_characters.json` is compared with both.
const HIDDEN: [(char, char); 23] = [
    ('\0', '\u{8}'),
    ('\u{B}', '\u{1F}'),
    ('\u{7F}', '\u{9F}'),
    ('\u{AD}', '\u{AD}'),
    ('\u{34F}', '\u{34F}'),
    ('\u{61C}', '\u{61C}'),
    ('\u{115F}', '\u{1160}'),
    ('\u{17B4}', '\u{17B5}'),
    ('\u{180B}', '\u{180F}'),
    ('\u{200B}', '\u{200F}'),
    ('\u{2028}', '\u{202E}'),
    ('\u{2060}', '\u{206F}'),
    ('\u{2800}', '\u{2800}'),
    ('\u{3164}', '\u{3164}'),
    ('\u{FE00}', '\u{FE0F}'),
    ('\u{FEFF}', '\u{FEFF}'),
    ('\u{FFA0}', '\u{FFA0}'),
    ('\u{FFF0}', '\u{FFFB}'),
    ('\u{13430}', '\u{1345F}'),
    ('\u{1BCA0}', '\u{1BCA3}'),
    ('\u{1D159}', '\u{1D159}'),
    ('\u{1D173}', '\u{1D17A}'),
    ('\u{E0000}', '\u{E0FFF}'),
];

fn is_hidden(char: char) -> bool {
    HIDDEN
        .iter()
        .any(|(first, last)| (*first..=*last).contains(&char))
}

/// The text with `> ` before every line, so that no line of it can look like
/// the end of the quote, and with every hidden character spelled out
/// (`⟨U+200B⟩`). That leaves `\n` as the only end of a line.
///
/// The one that turns a sign into an emoji stays.
pub(crate) fn quoted(text: &str) -> String {
    let text = text.strip_prefix('\u{FEFF}').unwrap_or(text);
    let text = text.replace("\r\n", "\n");
    let mut quoted = String::with_capacity(text.len() + text.len() / 16);
    for line in text.strip_suffix('\n').unwrap_or(&text).split('\n') {
        quoted.push_str("> ");
        let mut before = ' ';
        for char in line.chars() {
            let emoji = char == '\u{FE0F}' && !before.is_ascii() && !is_hidden(before);
            if is_hidden(char) && !emoji {
                use std::fmt::Write;
                let _ = write!(quoted, "⟨U+{:04X}⟩", u32::from(char));
            } else {
                quoted.push(char);
            }
            before = char;
        }
        quoted.push('\n');
    }
    quoted
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_line_is_marked() {
        assert_eq!(quoted("# A\r\n\r\n> b\n"), "> # A\n> \n> > b\n");
        assert_eq!(quoted("\u{FEFF}a"), "> a\n");
        // Anything else that a reader could take for the end of a line.
        for end in ['\r', '\u{B}', '\u{C}', '\u{85}', '\u{2028}', '\u{2029}'] {
            let text = quoted(&format!("a{end}b"));
            assert_eq!(text, format!("> a⟨U+{:04X}⟩b\n", u32::from(end)));
        }
    }

    #[test]
    fn hidden_characters_are_spelled_out() {
        assert_eq!(
            quoted("a\u{200B}\u{E0041}\u{202E}b"),
            "> a⟨U+200B⟩⟨U+E0041⟩⟨U+202E⟩b\n"
        );
        assert_eq!(quoted("\u{26A0}\u{FE0F} é\tb"), "> \u{26A0}\u{FE0F} é\tb\n");
        assert_eq!(
            quoted("a\u{FE0F} \u{26A0}\u{FE0F}\u{FE0F}"),
            "> a⟨U+FE0F⟩ \u{26A0}\u{FE0F}⟨U+FE0F⟩\n"
        );
    }

    #[test]
    fn the_hidden_characters_are_those_of_the_ide() {
        let path = concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/tests/fixtures/hidden_characters.json"
        );
        let ranges: Vec<[u32; 2]> =
            serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap();
        for char in '\0'..=char::MAX {
            let code = u32::from(char);
            let hidden = ranges
                .iter()
                .any(|[first, last]| (*first..=*last).contains(&code));
            assert_eq!(is_hidden(char), hidden, "U+{code:04X}");
        }
    }
}
