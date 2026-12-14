// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `// =>` wildcard matching shared by the REPL-protocol test harness and
//! `beamtalk test-docs`.
//!
//! A `_` in an expected value is a wildcard unless it is flanked on both sides
//! by alphanumerics, so identifiers such as `does_not_understand` stay literal.
//! `#Actor<Counter,_>` matches `#Actor<Counter,0.173.0>`; a bare `_` matches
//! anything.

/// Match `actual` against a `// =>` pattern (see the module docs).
#[must_use]
pub fn matches_pattern(pattern: &str, actual: &str) -> bool {
    if pattern == "_" {
        return true;
    }
    if !has_wildcard_underscore(pattern) {
        return actual == pattern;
    }

    let segments = split_on_wildcard_underscores(pattern);
    let mut pos = 0;

    for (i, segment) in segments.iter().enumerate() {
        if segment.is_empty() {
            // Leading, trailing, or consecutive `_` — matches any characters.
            continue;
        }
        if let Some(found) = actual[pos..].find(segment) {
            // The first segment must match at the start.
            if i == 0 && found != 0 {
                return false;
            }
            pos += found + segment.len();
        } else {
            return false;
        }
    }

    // The last segment must match at the end (unless the pattern ends with `_`).
    if let Some(last) = segments.last()
        && !last.is_empty()
    {
        return actual.ends_with(last);
    }

    true
}

/// `true` if `s` contains a `_` that is a wildcard: one that is NOT flanked on
/// both sides by alphanumeric characters.
///
/// - `Counter,_>` → wildcard (`,` before, `>` after)
/// - `does_not` → literal (`s` before, `n` after)
#[must_use]
pub fn has_wildcard_underscore(s: &str) -> bool {
    let bytes = s.as_bytes();
    bytes
        .iter()
        .enumerate()
        .any(|(i, &b)| b == b'_' && is_wildcard_at(bytes, i))
}

fn is_wildcard_at(bytes: &[u8], i: usize) -> bool {
    let before_alnum = i > 0 && bytes[i - 1].is_ascii_alphanumeric();
    let after_alnum = i + 1 < bytes.len() && bytes[i + 1].is_ascii_alphanumeric();
    !before_alnum || !after_alnum
}

/// Split a pattern on wildcard `_` characters only, keeping literal underscores.
fn split_on_wildcard_underscores(pattern: &str) -> Vec<&str> {
    let bytes = pattern.as_bytes();
    let mut segments = Vec::new();
    let mut start = 0;
    for (i, &b) in bytes.iter().enumerate() {
        if b == b'_' && is_wildcard_at(bytes, i) {
            segments.push(&pattern[start..i]);
            start = i + 1;
        }
    }
    segments.push(&pattern[start..]);
    segments
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bare_wildcard_matches_anything() {
        assert!(matches_pattern("_", "anything"));
    }

    #[test]
    fn exact_match_without_wildcards() {
        assert!(matches_pattern("Alice", "Alice"));
        assert!(!matches_pattern("Alice", "Alicia"));
    }

    #[test]
    fn literal_underscores_are_not_wildcards() {
        assert!(matches_pattern(
            "does_not_understand",
            "does_not_understand"
        ));
        assert!(!matches_pattern(
            "does_not_understand",
            "does_xxx_understand"
        ));
    }

    #[test]
    fn actor_pid_pattern() {
        assert!(matches_pattern(
            "#Actor<Counter,_>",
            "#Actor<Counter,0.173.0>"
        ));
        assert!(!matches_pattern(
            "#Actor<Counter,_>",
            "#Actor<Other,0.173.0>"
        ));
    }

    #[test]
    fn multiple_and_leading_wildcards() {
        assert!(matches_pattern("a _ b _ c", "a 1 b 2 c"));
        assert!(matches_pattern("_ world", "hello world"));
        assert!(!matches_pattern("_ world", "hello there"));
    }
}
