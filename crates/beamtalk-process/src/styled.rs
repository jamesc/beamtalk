// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which control characters reach a terminal.
//!
//! What a command prints has names, paths and messages in it that somebody else chose:
//! the author of a package, of a dependency, of a value. A terminal acts on some
//! characters: it changes colours, moves the cursor over what is there, sets the
//! clipboard. So [`console`](crate::console) writes them as escapes ([`visible`]), and
//! only what the program marks as its own goes out as it is:
//!
//! - the colours of a [`Styled`] text;
//! - [`AsIs`], for what a user's program printed: it may use the terminal.
//!
//! The mark lasts as long as the value is printed itself. A [`Styled`] that `format!`
//! turned into a `String` is text like any other.

use std::cell::Cell;
use std::fmt::{self, Write as _};

/// Ends every colour and style.
pub const RESET: &str = "\x1b[0m";

thread_local! {
    /// Whether what is being formatted on this thread is the program's own.
    static OWN: Cell<bool> = const { Cell::new(false) };
}

/// Formats `text` marked as the program's own.
fn write_own(f: &mut fmt::Formatter<'_>, text: &str) -> fmt::Result {
    let before = OWN.replace(true);
    let result = f.write_str(text);
    OWN.set(before);
    result
}

/// The text of `args` with its control characters as escapes, except for line feeds,
/// tabs and what the program marked as its own.
///
/// `\r`, `\e`, and `\x{9B}` for the others; a CR LF is a line feed. The runtime writes
/// them in the same way in its logs (`beamtalk_text_formatter:escape/1`;
/// `tests/conformance/control_characters_conformance.json` holds both to it).
#[must_use]
pub fn visible(args: fmt::Arguments<'_>) -> String {
    let mut text = Visible::default();
    // Only a `Display` that fails by itself can fail here; what it wrote stays.
    let _ = text.write_fmt(args);
    text.end_cr();
    text.out
}

#[derive(Default)]
struct Visible {
    out: String,
    /// A CR came last: whether it belongs to a line's end shows in what follows.
    cr: bool,
}

impl Visible {
    fn end_cr(&mut self) {
        if std::mem::take(&mut self.cr) {
            self.out.push_str("\\r");
        }
    }
}

impl fmt::Write for Visible {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        if OWN.get() {
            self.end_cr();
            self.out.push_str(text);
            return Ok(());
        }
        for c in text.chars() {
            if c == '\n' {
                self.cr = false;
            } else {
                self.end_cr();
            }
            match c {
                '\n' | '\t' => self.out.push(c),
                '\r' => self.cr = true,
                '\x1b' => self.out.push_str("\\e"),
                c if c.is_control() => write!(self.out, "\\x{{{:X}}}", u32::from(c))?,
                c => self.out.push(c),
            }
        }
        Ok(())
    }
}

/// What a user's program printed, for the terminal it was meant for.
#[derive(Debug, Clone, Copy)]
pub struct AsIs<'a>(pub &'a str);

impl fmt::Display for AsIs<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write_own(f, self.0)
    }
}

/// Text with colours of the program's own.
///
/// ```
/// use beamtalk_process::styled::Styled;
/// let line = Styled::from("built ").paint("\x1b[1m", "vend/\x1b[31mx");
/// assert_eq!(
///     beamtalk_process::styled::visible(format_args!("{line}")),
///     "built \x1b[1mvend/\\e[31mx\x1b[0m"
/// );
/// ```
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Styled(Vec<Piece>);

#[derive(Debug, Clone, PartialEq, Eq)]
enum Piece {
    Code(&'static str),
    Text(String),
}

impl Styled {
    /// Adds `text`, which has no colour of its own unless it is a [`Styled`].
    #[must_use]
    pub fn then(mut self, text: impl Into<Self>) -> Self {
        self.push(text);
        self
    }

    /// Adds `text` in the colour that the escape sequence `code` starts.
    #[must_use]
    pub fn paint(mut self, code: &'static str, text: impl Into<Self>) -> Self {
        self.0.push(Piece::Code(code));
        self.push(text);
        self.0.push(Piece::Code(RESET));
        self
    }

    /// [`Self::then`] in place.
    pub fn push(&mut self, text: impl Into<Self>) {
        self.0.extend(text.into().0);
    }

    /// Whether there is no text, nor a colour.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    /// `items` with `separator` between two.
    #[must_use]
    pub fn join(items: impl IntoIterator<Item = Self>, separator: &str) -> Self {
        let mut joined = Self::default();
        for (i, item) in items.into_iter().enumerate() {
            if i > 0 {
                joined.push(separator);
            }
            joined.push(item);
        }
        joined
    }
}

impl From<&str> for Styled {
    fn from(text: &str) -> Self {
        Self::from(text.to_string())
    }
}

impl From<&String> for Styled {
    fn from(text: &String) -> Self {
        Self::from(text.clone())
    }
}

impl From<String> for Styled {
    fn from(text: String) -> Self {
        Self(if text.is_empty() {
            Vec::new()
        } else {
            vec![Piece::Text(text)]
        })
    }
}

impl From<Styled> for String {
    fn from(styled: Styled) -> Self {
        styled.to_string()
    }
}

impl fmt::Display for Styled {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for piece in &self.0 {
            match piece {
                Piece::Code(code) => write_own(f, code)?,
                Piece::Text(text) => f.write_str(text)?,
            }
        }
        Ok(())
    }
}

impl PartialEq<str> for Styled {
    fn eq(&self, other: &str) -> bool {
        let text = self.to_string();
        text == other
    }
}

impl PartialEq<&str> for Styled {
    fn eq(&self, other: &&str) -> bool {
        *self == **other
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn control_characters_are_written_as_the_runtime_writes_them() {
        let cases: serde_json::Value = serde_json::from_str(include_str!(
            "../../../tests/conformance/control_characters_conformance.json"
        ))
        .expect("the fixture is JSON");
        let cases = cases["cases"].as_array().expect("cases");
        assert!(!cases.is_empty());
        for case in cases {
            let text = |key: &str| case[key].as_str().expect("a string").to_string();
            assert_eq!(visible(format_args!("{}", text("text"))), text("shown"));
        }
    }

    #[test]
    fn a_line_end_in_two_pieces_is_one() {
        assert_eq!(visible(format_args!("a{}{}b", "\r", "\n")), "a\nb");
        assert_eq!(visible(format_args!("a{}{}", "\r", "b\r")), "a\\rb\\r");
    }

    #[test]
    fn only_what_is_marked_goes_through() {
        let red = Styled::default().paint("\x1b[31m", "x\x1b[8m");
        assert_eq!(
            visible(format_args!("\x1b[1m{red}{}\x1b", AsIs("\x1b[2J"))),
            "\\e[1m\x1b[31mx\\e[8m\x1b[0m\x1b[2J\\e"
        );
        // A `String` of it is text.
        let flat = red.to_string();
        assert_eq!(visible(format_args!("{flat}")), "\\e[31mx\\e[8m\\e[0m");
    }

    #[test]
    fn a_styled_text_can_be_in_another() {
        let inner = Styled::default().paint("\x1b[31m", "1 failed");
        let line = Styled::default().paint("\x1b[1m", Styled::from("of 2: ").then(inner));
        assert_eq!(line, "\x1b[1mof 2: \x1b[31m1 failed\x1b[0m\x1b[0m");
        assert_eq!(visible(format_args!("{line}")), line.to_string());
    }
}
