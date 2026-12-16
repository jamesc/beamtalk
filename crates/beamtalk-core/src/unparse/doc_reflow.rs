// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Doc-comment reflow (BT-6345).
//!
//! A `///` paragraph is re-filled only when one of its lines is over the
//! limit (the clang-format `ReflowComments` model): a paragraph that fits
//! stays exactly as written. Only the whitespace between words changes.
//!
//! - A **paragraph** is consecutive lines at the same indent, ended by a
//!   blank line or a line that is never touched.
//! - **Never touched**, and never joined into a neighbour: code fences and
//!   their contents, `// =>` example and expected-output lines, `@expect`
//!   directives, `<!-- btskip: ... -->` markers (the doc-test runner reads
//!   them), table rows (`|`) and headings (`#`).
//! - A line that starts `unchecked(param):` begins a paragraph of its own: the
//!   argument-guard lint (`lint-unchecked-params.py`) reads the reason from
//!   the start of a line.
//! - A **list item** (`-`, `*`, `1.`) is filled on its own, its continuation
//!   lines hanging under the item text.
//! - Lines break only at spaces, never inside a backtick span; a word or span
//!   that is too long stays on a line by itself.
//!
//! The text is the doc comment as the AST holds it: one entry per `///` line,
//! without the `///` marker and the one space after it.

/// The one rule for a line the reflow never touches. Also ends a paragraph.
fn is_never_touched(line: &str, in_fence: bool) -> bool {
    let trimmed = line.trim_start();
    in_fence
        || is_fence(trimmed)
        || line.contains("// =>")
        || trimmed.starts_with("@expect")
        || trimmed.starts_with("<!--")
        || trimmed.starts_with('|')
        || trimmed.starts_with('#')
}

/// Whether `text` is the reason line of an `@unchecked(param)` opt-out
/// (ADR 0160 section 9): `unchecked(<param>): <reason>`, spaces allowed inside
/// the parentheses and around the colon. The one fixture
/// `scripts/ci/unchecked-reason-spellings.txt` pins this against the lint's
/// `REASON` regex (`lint-unchecked-params.py`).
fn starts_unchecked_reason(text: &str) -> bool {
    let Some(rest) = text.trim_start().strip_prefix("unchecked(") else {
        return false;
    };
    let rest = rest.trim_start();
    let name_len = rest
        .chars()
        .take_while(|c| c.is_ascii_alphanumeric() || *c == '_')
        .count();
    if name_len == 0 || rest.starts_with(|c: char| c.is_ascii_digit()) {
        return false;
    }
    let Some(rest) = rest[name_len..].trim_start().strip_prefix(')') else {
        return false;
    };
    let Some(reason) = rest.trim_start().strip_prefix(':') else {
        return false;
    };
    !reason.trim().is_empty()
}

fn is_fence(trimmed: &str) -> bool {
    trimmed.starts_with("```") || trimmed.starts_with("~~~")
}

/// The width of a list marker (`- `, `* `, `12. `) at the start of `trimmed`,
/// if it starts a list item.
fn list_marker_width(trimmed: &str) -> Option<usize> {
    if trimmed.starts_with("- ") || trimmed.starts_with("* ") {
        return Some(2);
    }
    let digits = trimmed.chars().take_while(char::is_ascii_digit).count();
    if digits > 0 && trimmed[digits..].starts_with(". ") {
        return Some(digits + 2);
    }
    None
}

fn indent_of(line: &str) -> usize {
    line.len() - line.trim_start().len()
}

/// Splits `text` into words at spaces, keeping a backtick span, spaces
/// included, in one word.
fn words(text: &str) -> Vec<String> {
    let chars: Vec<char> = text.chars().collect();
    let mut words: Vec<String> = Vec::new();
    let mut current = String::new();
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        if c == '`' {
            // A span runs to the next backtick; an unmatched one is plain text.
            if let Some(close) = chars[i + 1..].iter().position(|&d| d == '`') {
                current.extend(&chars[i..=i + 1 + close]);
                i += close + 2;
                continue;
            }
        }
        if c.is_whitespace() {
            if !current.is_empty() {
                words.push(std::mem::take(&mut current));
            }
        } else {
            current.push(c);
        }
        i += 1;
    }
    if !current.is_empty() {
        words.push(current);
    }
    words
}

/// Whether `word`, placed first on a line, would make that line something
/// other than text: a list marker, a heading, a table row, a code fence, an
/// `@expect` or a `<!--` marker. Such a word is kept on the previous line
/// instead, so a wrap never changes what a line means, and a second pass
/// reads the same paragraph.
fn would_start_syntax(word: &str) -> bool {
    let list_marker = word == "-"
        || word == "*"
        || (word.len() > 1
            && word.ends_with('.')
            && word[..word.len() - 1].chars().all(|c| c.is_ascii_digit()));
    list_marker || word.starts_with("unchecked(") || is_never_touched(word, false)
}

/// Fills `words` greedily into lines of at most `width` columns, the first
/// line prefixed by `first` and every other by `rest`. A word longer than a
/// line stays on a line of its own. A word that would turn a continuation
/// line into syntax ([`would_start_syntax`]) stays on the line before it,
/// and a word that would put a `// =>` on a line waits for the next one.
fn fill(words: &[String], first: &str, rest: &str, width: usize) -> Vec<String> {
    let mut lines: Vec<String> = Vec::new();
    let mut current = String::new();
    let mut has_word = false;
    for word in words {
        let prefix = if lines.is_empty() { first } else { rest };
        if !has_word {
            current = format!("{prefix}{word}");
            has_word = true;
            continue;
        }
        let joined = format!("{current} {word}");
        // The word after `unchecked(x):` stays on its line: the lint wants
        // reason text there, however long the word is.
        // A spelling with spaces (`unchecked(end) :`) is several words: the
        // marker is unfinished while one more word would complete it.
        let after_marker = {
            let t = current.trim_start();
            t.starts_with("unchecked(")
                && (!t.contains(' ')
                    || (!starts_unchecked_reason(t) && starts_unchecked_reason(&format!("{t} x"))))
        };
        let fits = after_marker || joined.chars().count() <= width;
        let makes_example = joined.contains("// =>") && !current.contains("// =>");
        if (fits && !makes_example) || would_start_syntax(word) {
            current = joined;
        } else {
            lines.push(std::mem::take(&mut current));
            current = format!("{rest}{word}");
        }
    }
    if has_word {
        lines.push(current);
    }
    lines
}

fn too_long(lines: &[&str], width: usize) -> bool {
    lines.iter().any(|l| l.chars().count() > width)
}

/// Re-fills the doc comment `lines` so that no paragraph that was over
/// `width` columns (counted without the `/// ` marker) is. Paragraphs that
/// fit, and every line that is never touched, come back unchanged.
pub(super) fn reflow(lines: &[&str], width: usize) -> Vec<String> {
    let mut out: Vec<String> = Vec::with_capacity(lines.len());
    let mut in_fence = false;
    let mut i = 0;
    while i < lines.len() {
        let line = lines[i];
        let trimmed = line.trim_start();
        let fixed = is_never_touched(line, in_fence);
        if is_fence(trimmed) {
            in_fence = !in_fence;
        }
        if fixed || trimmed.is_empty() {
            out.push(line.to_string());
            i += 1;
            continue;
        }
        // A block: a paragraph (same indent) or one list item with its
        // continuation lines (indented deeper than the marker).
        let indent = indent_of(line);
        let marker = list_marker_width(trimmed);
        let mut end = i + 1;
        while end < lines.len() {
            let next = lines[end];
            let next_trimmed = next.trim_start();
            if next_trimmed.is_empty()
                || is_never_touched(next, false)
                || list_marker_width(next_trimmed).is_some()
                || starts_unchecked_reason(next_trimmed)
            {
                break;
            }
            let next_indent = indent_of(next);
            let joins = match marker {
                Some(_) => next_indent > indent,
                None => next_indent == indent,
            };
            if !joins {
                break;
            }
            end += 1;
        }
        let block = &lines[i..end];
        if too_long(block, width) {
            let all_words: Vec<String> = match marker {
                Some(w) => {
                    let mut words_of = words(&trimmed[w..]);
                    for l in &block[1..] {
                        words_of.extend(words(l));
                    }
                    words_of
                }
                None => block.iter().flat_map(|l| words(l)).collect(),
            };
            let pad = " ".repeat(indent);
            match marker {
                Some(w) => {
                    let first = format!("{pad}{}", &trimmed[..w]);
                    let rest = format!("{pad}{}", " ".repeat(w));
                    out.extend(fill(&all_words, &first, &rest, width));
                }
                None => out.extend(fill(&all_words, &pad, &pad, width)),
            }
        } else {
            out.extend(block.iter().map(|l| (*l).to_string()));
        }
        i = end;
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn run(text: &str, width: usize) -> String {
        let lines: Vec<&str> = text.lines().collect();
        reflow(&lines, width).join("\n")
    }

    /// The fixture shared with `lint-unchecked-params.py` (its `--self-test`).
    #[test]
    fn starts_unchecked_reason_agrees_with_the_shared_fixture() {
        let fixture = include_str!("../../../../scripts/ci/unchecked-reason-spellings.txt");
        let mut rows = 0;
        for row in fixture
            .lines()
            .filter(|l| !l.starts_with('#') && !l.is_empty())
        {
            let (verdict, text) = row.split_once('\t').expect("a TAB-separated row");
            assert_eq!(
                starts_unchecked_reason(text),
                verdict == "accept",
                "row `{row}`"
            );
            rows += 1;
        }
        assert!(rows >= 10);
    }

    #[test]
    fn an_unchecked_reason_starts_its_own_paragraph() {
        let text = "The start must be an Integer: only `Integer` defines `to:do:`, which is long.\nunchecked(end): the declared type is narrower than the contract.";
        assert_eq!(
            run(text, 40),
            "The start must be an Integer: only\n`Integer` defines `to:do:`, which is\nlong.\nunchecked(end): the declared type is\nnarrower than the contract."
        );
        // A second pass changes nothing.
        assert_eq!(run(&run(text, 40), 40), run(text, 40));
    }

    #[test]
    fn the_first_reason_word_stays_on_the_marker_line() {
        let text = "unchecked(x): `a_very_long_backtick_span_that_cannot_fit_on_the_line` and more";
        let out = run(text, 20);
        assert!(out.starts_with("unchecked(x): `a_very_long"), "got: {out}");
    }

    #[test]
    fn a_spaced_marker_keeps_its_first_reason_word_too() {
        for marker in ["unchecked(end) :", "unchecked( end ):"] {
            let text = format!(
                "{marker} `a_very_long_backtick_span_that_cannot_fit_on_the_line` and more"
            );
            let out = run(&text, 20);
            let first = out.lines().next().expect("a line");
            assert!(starts_unchecked_reason(first), "got: {out}");
        }
    }

    #[test]
    fn a_wrap_never_starts_a_line_with_an_unchecked_reason() {
        let text = "aaaa bbbb cccc unchecked(x): dddd";
        assert_eq!(run(text, 16), "aaaa bbbb cccc unchecked(x):\ndddd");
    }

    #[test]
    fn a_paragraph_that_fits_is_unchanged() {
        let text = "one two three\nfour five six";
        assert_eq!(run(text, 40), text);
    }

    #[test]
    fn a_paragraph_with_a_long_line_is_refilled_across_all_its_lines() {
        let text = "aaaa bbbb cccc dddd eeee ffff\ngggg hhhh\niiii";
        assert_eq!(
            run(text, 20),
            "aaaa bbbb cccc dddd\neeee ffff gggg hhhh\niiii"
        );
    }

    #[test]
    fn blank_lines_and_untouched_lines_end_a_paragraph() {
        let text = "aaaa bbbb cccc dddd eeee ffff\n\ngggg hhhh iiii jjjj kkkk llll";
        assert_eq!(
            run(text, 20),
            "aaaa bbbb cccc dddd\neeee ffff\n\ngggg hhhh iiii jjjj\nkkkk llll"
        );
    }

    #[test]
    fn fences_examples_expects_tables_and_headings_are_never_touched() {
        for untouched in [
            "```beamtalk",
            "x foo bar baz   // => 42 and more words here to be long",
            "@expect type reason words words words words words words",
            "<!-- btskip: illustrative: a placeholder class that is not defined in the example -->",
            "| a | b | c | d | d | d | d | d | d | d | d | d | d | d |",
            "# a heading that is far too long for the limit, but stays as it is",
        ] {
            let text = format!("aaaa bbbb cccc dddd eeee ffff\n{untouched}\ngggg hhhh");
            let out = run(&text, 20);
            assert!(out.lines().any(|l| l == untouched), "{untouched}: {out}");
            // And the paragraph above it is not joined to it.
            assert!(out.starts_with("aaaa bbbb cccc dddd\neeee ffff\n"), "{out}");
        }
    }

    #[test]
    fn the_contents_of_a_code_fence_are_never_touched() {
        let text = "```\nvery long code line that would be over the limit for sure\n```\nshort";
        assert_eq!(run(text, 20), text);
    }

    #[test]
    fn list_items_are_filled_one_at_a_time_with_hanging_continuations() {
        let text = "- aaaa bbbb cccc dddd eeee ffff\n- gggg\n1. hhhh iiii jjjj kkkk llll mmmm";
        assert_eq!(
            run(text, 20),
            "- aaaa bbbb cccc\n  dddd eeee ffff\n- gggg\n1. hhhh iiii jjjj\n   kkkk llll mmmm"
        );
    }

    #[test]
    fn a_list_item_continuation_is_joined_into_the_item() {
        let text = "- aaaa bbbb cccc dddd eeee\n  ffff gggg";
        assert_eq!(run(text, 20), "- aaaa bbbb cccc\n  dddd eeee ffff\n  gggg");
    }

    #[test]
    fn a_backtick_span_is_never_broken_and_a_long_word_stands_alone() {
        let text = "aaaa `Block(E, Object)` bbbb cccc";
        assert_eq!(run(text, 20), "aaaa\n`Block(E, Object)`\nbbbb cccc");
        let url = "see https://example.com/a/very/long/url/that/does/not/fit/anywhere ok";
        assert_eq!(
            run(url, 20),
            "see\nhttps://example.com/a/very/long/url/that/does/not/fit/anywhere\nok"
        );
    }

    #[test]
    fn indented_lines_keep_their_indent_and_paragraphs_at_other_indents_stay_apart() {
        let text = "  aaaa bbbb cccc dddd eeee ffff\n  gggg\nhhhh";
        assert_eq!(
            run(text, 22),
            "  aaaa bbbb cccc dddd\n  eeee ffff gggg\nhhhh"
        );
    }

    #[test]
    fn a_word_that_would_start_syntax_stays_on_the_previous_line() {
        for word in [
            "-", "*", "3.", "12.", "#", "#hash", "|", "```", "@expect", "<!--",
        ] {
            let text = format!("aaaa bbbb cccc dddd {word} eeee ffff gggg");
            let out = run(&text, 20);
            assert!(
                !out.lines()
                    .any(|l| l.starts_with(word) && l.len() == l.trim_start().len()),
                "{word}: {out}"
            );
            assert!(out.contains(&format!("dddd {word}")), "{word}: {out}");
            // Nothing the first pass produced is read differently by the second.
            assert_eq!(run(&out, 20), out, "{word}");
        }
    }

    #[test]
    fn a_wrap_never_makes_an_example_line() {
        let text = "aaaa bbbb cccc dddd eeee ffff //\n=> gggg";
        let out = run(text, 24);
        assert!(!out.contains("// =>"), "{out}");
        assert_eq!(run(&out, 24), out);
    }

    #[test]
    fn reflow_is_idempotent_and_keeps_the_words() {
        let text = "aaaa bbbb cccc dddd eeee ffff\ngggg `x y` hhhh\n- iiii jjjj kkkk llll mmmm nnnn\n\nshort";
        let once = run(text, 20);
        assert_eq!(run(&once, 20), once);
        let norm = |s: &str| s.split_whitespace().collect::<Vec<_>>().join(" ");
        assert_eq!(norm(&once), norm(text));
    }
}
