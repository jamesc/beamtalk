// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `@see` lines of a doc comment, which are shown as one list at its end.
//!
//! **DDD Context:** Developer Tooling
//!
//! The `LiveView` IDE (`BtAttach.DocFormat.See`) and `:help`
//! (`beamtalk_doc_see.erl`) have the same rules; `tests/fixtures/doc_see_cases.json`
//! has the cases all three are tested with.

/// What an `@see` line says.
#[derive(Debug, PartialEq, Eq)]
pub(super) struct See {
    /// The class or method it names, or `None` for any other text.
    pub target: Option<Target>,
    /// How that is written, or the whole text without a target.
    pub name: String,
    /// The text after it: that in brackets, or any other.
    pub after: After,
}

#[derive(Debug, PartialEq, Eq)]
pub(super) struct Target {
    pub class: String,
    /// The selector, and whether it is on the class side.
    pub method: Option<(String, bool)>,
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum After {
    Nothing,
    /// The text of `(…)`, without the brackets.
    About(String),
    Then(String),
}

/// The comment without its `@see` lines, and what they say.
///
/// Such a line starts with `@see` and goes on to a blank line, another `@see`
/// or the start of another block. One in a list, in code or in an HTML comment
/// is text like any other.
pub(super) fn split(doc: &str) -> (String, Vec<See>) {
    let mut body: Vec<&str> = Vec::new();
    let mut texts: Vec<Vec<&str>> = Vec::new();
    let mut in_see = false;
    let mut block = Block::None;

    for line in doc.lines() {
        let inside = block != Block::None;
        block = block.after(line);
        if inside {
            body.push(line);
        } else if let Some(text) = see_text(line) {
            texts.push(vec![text]);
            in_see = true;
        } else if in_see && block == Block::None && !line.trim().is_empty() && !starts_block(line) {
            if let Some(text) = texts.last_mut() {
                text.push(line.trim());
            }
        } else {
            let blank_twice = in_see
                && line.trim().is_empty()
                && body.last().is_none_or(|last| last.trim().is_empty());
            if !blank_twice {
                body.push(line);
            }
            in_see = false;
        }
    }

    let sees = texts.iter().map(|text| parse(&text.join(" "))).collect();
    (body.join("\n").trim_end().to_string(), sees)
}

/// The block that a line is in, when that is one whose text is not looked at.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Block {
    None,
    /// The character and the length of the fence.
    Fence(char, usize),
    Comment,
}

impl Block {
    fn after(self, line: &str) -> Self {
        match self {
            Self::None => {
                let text = line.trim_start();
                if let Some((mark, count)) = fence(text) {
                    Self::Fence(mark, count)
                } else if text.starts_with("<!--") && !text.contains("-->") {
                    Self::Comment
                } else {
                    Self::None
                }
            }
            Self::Fence(mark, count) => {
                let text = line.trim();
                if text.len() >= count && text.chars().all(|c| c == mark) {
                    Self::None
                } else {
                    self
                }
            }
            Self::Comment if line.contains("-->") => Self::None,
            Self::Comment => self,
        }
    }
}

/// The fence that `text` starts with. Code in backticks is no fence.
fn fence(text: &str) -> Option<(char, usize)> {
    let mark = text.chars().next().filter(|c| matches!(c, '`' | '~'))?;
    let rest = text.trim_start_matches(mark);
    let count = text.len() - rest.len();
    (count >= 3 && !(mark == '`' && rest.contains('`'))).then_some((mark, count))
}

/// The text of a line that starts with `@see`. Four columns make it code.
fn see_text(line: &str) -> Option<&str> {
    let text = unindented(line)?.strip_prefix("@see")?;
    let after = text.trim();
    (text.starts_with(char::is_whitespace) && !after.is_empty()).then_some(after)
}

fn unindented(line: &str) -> Option<&str> {
    let text = line.trim_start_matches(' ');
    (line.len() - text.len() < 4).then_some(text)
}

/// Whether the line starts a block, other than a fence, that ends a paragraph.
fn starts_block(line: &str) -> bool {
    let Some(text) = unindented(line) else {
        return false;
    };
    let digits = text.trim_start_matches(|c: char| c.is_ascii_digit());
    let hashes = text.trim_start_matches('#');
    text.starts_with('>')
        || text.starts_with("<!--")
        || text.starts_with(['-', '*', '+']) && text[1..].starts_with(' ')
        || (1..=9).contains(&(text.len() - digits.len()))
            && (digits.starts_with(". ") || digits.starts_with(") "))
        || (1..=6).contains(&(text.len() - hashes.len()))
            && (hashes.is_empty() || hashes.starts_with(' '))
}

fn parse(text: &str) -> See {
    let Some((target, rest)) = target(text) else {
        return See {
            target: None,
            name: text.to_string(),
            after: After::Nothing,
        };
    };
    let name = match &target.method {
        None => target.class.clone(),
        Some((selector, false)) => format!("{} » {selector}", target.class),
        Some((selector, true)) => format!("{} class » {selector}", target.class),
    };
    let rest = rest.trim();
    let after = if rest.is_empty() {
        After::Nothing
    } else if let Some(about) = in_brackets(rest) {
        After::About(about.trim().to_string())
    } else {
        After::Then(rest.to_string())
    };
    See {
        target: Some(target),
        name,
        after,
    }
}

fn is_name_char(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_'
}

/// The class or method that `text` starts with, and the text after it. A name
/// that goes on, such as `Actor.md` or `Actor/x`, is none.
fn target(text: &str) -> Option<(Target, &str)> {
    let name = |text: &str| text.find(|c| !is_name_char(c)).unwrap_or(text.len());
    if !text.starts_with(|c: char| c.is_ascii_uppercase()) {
        return None;
    }
    let (class, rest) = text.split_at(name(text));
    let on_class = rest.strip_prefix(" class#");
    let (method, rest) = match on_class.or_else(|| rest.strip_prefix('#')) {
        None => (None, rest),
        Some(text) => {
            let is_operator = |c: char| "-+*/\\~<>=%&|?,!@^".contains(c);
            let end = if text.starts_with(is_operator) {
                text.find(|c| !is_operator(c)).unwrap_or(text.len())
            } else {
                text.find(|c| !is_name_char(c) && c != ':')
                    .unwrap_or(text.len())
            };
            let (selector, rest) = text.split_at(end);
            let is_word = |part: &str| {
                part.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                    && part.chars().all(is_name_char)
            };
            let is_selector = selector.starts_with(is_operator)
                || is_word(selector)
                || selector
                    .strip_suffix(':')
                    .is_some_and(|words| words.split(':').all(is_word));
            if !is_selector {
                return None;
            }
            (Some((selector.to_string(), on_class.is_some())), rest)
        }
    };
    let goes_on = rest.starts_with(|c| is_name_char(c) || c == '/' || c == '#')
        || rest
            .strip_prefix(['.', ':'])
            .is_some_and(|after| after.starts_with(is_name_char));
    let class = class.to_string();
    (!goes_on).then_some((Target { class, method }, rest))
}

/// The text between the brackets, if one pair holds all of `text`.
fn in_brackets(text: &str) -> Option<&str> {
    let inside = text.strip_prefix('(')?.strip_suffix(')')?;
    let mut depth = 0_usize;
    for c in inside.chars() {
        match c {
            '(' => depth += 1,
            ')' => depth = depth.checked_sub(1)?,
            _ => {}
        }
    }
    (depth == 0).then_some(inside)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_line_of_a_file_with_windows_line_ends() {
        let (body, sees) = split("Text.\r\n\r\n@see Actor (a)\r\n");
        assert_eq!(body, "Text.");
        assert_eq!(sees[0].after, After::About("a".into()));
    }
}
