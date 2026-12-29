// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The words of a question, and how much each of them says about a corpus entry.

/// Words that say nothing about what is being looked for.
const STOP_WORDS: &[&str] = &[
    "a", "an", "and", "are", "as", "at", "be", "by", "can", "do", "does", "for", "from", "has",
    "have", "how", "i", "if", "in", "into", "is", "it", "its", "me", "my", "of", "on", "only",
    "or", "so", "that", "the", "then", "this", "to", "until", "want", "was", "what", "when",
    "where", "which", "while", "who", "why", "will", "with", "you", "your",
];

/// A shorter word than this has to match a whole word, not only the start of one.
const PREFIX_MIN: usize = 3;

/// Which of the terms a text contains, one bit for each.
pub(crate) type Hits = u64;

/// The words to look for. A term matches where a word of the text starts with it, also a
/// word inside a `camelCase` name.
pub(crate) struct Terms {
    /// Lowercase words, without their ending.
    words: Vec<Vec<char>>,
    /// Tokens without a letter or digit, such as `++`: looked for as they are.
    symbols: Vec<String>,
}

impl Terms {
    /// The terms of `query`. Words that say nothing are left out, unless there is no other.
    /// In a selector or a name every word says something, as the `while` in `whileTrue:`.
    pub(crate) fn new(query: &str) -> Self {
        // Each word, and whether it is of a name.
        let mut all: Vec<(String, bool)> = Vec::new();
        let mut symbols: Vec<String> = Vec::new();
        for token in query.split_whitespace() {
            if token.contains(char::is_alphanumeric) {
                let chars: Vec<char> = token.chars().collect();
                let of_name = is_name(&chars);
                let mut word = String::new();
                for (i, c) in chars.iter().enumerate() {
                    if starts_word(&chars, i) {
                        all.push((std::mem::take(&mut word), of_name));
                    }
                    if c.is_alphanumeric() {
                        word.extend(c.to_lowercase());
                    }
                }
                all.push((word, of_name));
            } else {
                symbols.push(token.to_string());
            }
        }
        all.retain(|(word, _)| !word.is_empty());
        let telling =
            |(word, of_name): &(String, bool)| *of_name || !STOP_WORDS.contains(&word.as_str());
        if all.iter().any(telling) || !symbols.is_empty() {
            all.retain(telling);
        }
        let mut words: Vec<Vec<char>> = Vec::new();
        for (word, _) in &all {
            let word: Vec<char> = without_ending(word).chars().collect();
            if !words.contains(&word) {
                words.push(word);
            }
        }
        symbols.dedup();
        words.truncate(Hits::BITS as usize);
        symbols.truncate(Hits::BITS as usize - words.len());
        Self { words, symbols }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.words.is_empty() && self.symbols.is_empty()
    }

    /// The terms that `text` contains.
    pub(crate) fn hits(&self, text: &str) -> Hits {
        let mut hits = 0;
        for (i, symbol) in self.symbols.iter().enumerate() {
            if text.contains(symbol.as_str()) {
                hits |= 1 << (self.words.len() + i);
            }
        }
        if self.words.is_empty() {
            return hits;
        }
        let chars: Vec<char> = text.chars().collect();
        for start in (0..chars.len()).filter(|&i| starts_word(&chars, i)) {
            for (i, word) in self.words.iter().enumerate() {
                let end = start + word.len();
                if hits & (1 << i) == 0
                    && end <= chars.len()
                    && chars[start..end]
                        .iter()
                        .zip(word)
                        .all(|(c, w)| c.to_lowercase().eq([*w]))
                    && (word.len() >= PREFIX_MIN || ends_word(&chars, end))
                {
                    hits |= 1 << i;
                }
            }
        }
        hits
    }

    /// The term that is the whole of `name`, if there is one.
    pub(crate) fn hits_whole(&self, name: &str) -> Hits {
        let name = without_ending(&name.to_lowercase()).to_string();
        self.words
            .iter()
            .position(|word| name.chars().eq(word.iter().copied()))
            .map_or(0, |i| 1 << i)
    }

    /// One score for each entry, from the terms that its fields contain and the weight of
    /// each field. A term that few entries contain counts for more.
    pub(crate) fn scores<const N: usize>(
        &self,
        entries: &[[Hits; N]],
        weights: [f64; N],
    ) -> Vec<f64> {
        let value: Vec<f64> = (0..self.words.len() + self.symbols.len())
            .map(|term| {
                let having = entries
                    .iter()
                    .filter(|fields| fields.iter().any(|hits| hits & (1 << term) != 0))
                    .count();
                (1.0 + as_f64(entries.len()) / as_f64(having.max(1))).ln()
            })
            .collect();
        entries
            .iter()
            .map(|fields| {
                let mut score = 0.0;
                for (hits, weight) in fields.iter().zip(weights) {
                    for (term, value) in value.iter().enumerate() {
                        if hits & (1 << term) != 0 {
                            score += weight * value;
                        }
                    }
                }
                score
            })
            .collect()
    }
}

fn as_f64(count: usize) -> f64 {
    f64::from(u32::try_from(count).unwrap_or(u32::MAX))
}

/// The number shown as an entry's score: at least 1 for an entry that matches at all.
#[expect(
    clippy::cast_possible_truncation,
    clippy::cast_sign_loss,
    reason = "a score is a small positive number"
)]
pub(crate) fn shown(score: f64) -> u32 {
    if score > 0.0 {
        (score.round() as u32).max(1)
    } else {
        0
    }
}

/// Whether a word starts at `i`: after a character that is in no word, or at a capital
/// letter in a name, as the `C` in `asCamel` and in `HTTPClient`.
fn starts_word(chars: &[char], i: usize) -> bool {
    if !chars[i].is_alphanumeric() {
        return false;
    }
    let Some(before) = i.checked_sub(1).map(|j| chars[j]) else {
        return true;
    };
    !before.is_alphanumeric()
        || (chars[i].is_uppercase()
            && (!before.is_uppercase() || chars.get(i + 1).is_some_and(|c| c.is_lowercase())))
}

/// Whether a token is a keyword selector or a `camelCase` name, not a plain word.
fn is_name(token: &[char]) -> bool {
    token.contains(&':')
        || (1..token.len()).any(|i| token[i - 1].is_alphanumeric() && starts_word(token, i))
}

fn ends_word(chars: &[char], end: usize) -> bool {
    end == chars.len() || !chars[end].is_alphanumeric() || starts_word(chars, end)
}

/// `word` without an English ending, so that `strings` finds `string`, `running` `run` and
/// `calling` `call`.
fn without_ending(word: &str) -> &str {
    for (ending, rest_min) in [("ing", 4), ("ed", 4), ("es", 4), ("s", 3)] {
        if let Some(rest) = word.strip_suffix(ending)
            && rest.chars().count() >= rest_min
        {
            let mut last = rest.chars().rev();
            let end = last.next();
            let doubled = end.is_some() && end == last.next();
            // `call`, but not `cancell`.
            let its_own =
                matches!(end, Some('s' | 'z')) || (end == Some('l') && rest.chars().count() <= 5);
            if ending != "s" && doubled && !its_own {
                return &rest[..rest.len() - end.map_or(0, char::len_utf8)];
            }
            return rest;
        }
    }
    word
}

#[cfg(test)]
mod tests {
    use super::*;

    fn found(query: &str, text: &str) -> bool {
        Terms::new(query).hits(text) != 0
    }

    #[test]
    fn a_term_matches_the_start_of_a_word_or_of_a_part_of_a_name() {
        for (query, text) in [
            ("strings", "a String"),
            ("running", "run it"),
            ("duplicates", "withoutDuplicatesBy:"),
            ("calling", "call it"),
            ("cancelled", "cancel it"),
            ("installed", "install it"),
            ("client", "HTTPClient"),
            ("http", "HTTPClient"),
            ("withoutDuplicates", "without them"),
            ("++", "#++ => 1"),
            ("os", "OS run"),
        ] {
            assert!(found(query, text), "{query} in {text}");
        }
        for (query, text) in [
            ("string", "a Stream"),
            ("ring", "a String"),
            ("calling", "a calendar"),
            ("filled", "a file"),
            ("os", "osmosis"),
            ("++", "a + b"),
        ] {
            assert!(!found(query, text), "{query} in {text}");
        }
    }

    #[test]
    fn words_that_say_nothing_count_only_alone() {
        assert!(!found("how do I join", "How do I split?"));
        assert!(found("do", "how to do it"));
        assert!(Terms::new(" . ").hits("a b") == 0);
        assert!(Terms::new("  ").is_empty());
    }

    #[test]
    fn every_word_of_a_name_counts() {
        let terms = Terms::new("whileTrue:");
        assert_eq!(terms.hits("whileTrue: [").count_ones(), 2);
        assert_eq!(terms.hits("ifTrue: [").count_ones(), 1);
        assert_eq!(
            Terms::new("while true").hits("whileTrue: [").count_ones(),
            1
        );
    }

    #[test]
    fn a_rare_term_counts_for_more() {
        let terms = Terms::new("common rare");
        let entries = ["common", "common", "rare"].map(|text| [terms.hits(text)]);
        let scores = terms.scores(&entries, [1.0]);
        assert!(scores[2] > scores[0]);
    }
}
