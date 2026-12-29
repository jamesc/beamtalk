// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The names near a misspelt one, and the words of the messages that give them.
//!
//! **DDD Context:** Semantic Analysis (Shared Kernel)
//!
//! Every "did you mean" of the compiler asks [`near_names`]. The runtime has the
//! same rule and the same words in `beamtalk_near_names.erl` and
//! `beamtalk_error.erl`, for a mistake that only shows when the code runs.
//! `near_names_conformance.json` holds both sides to them (BT-7377).

use ecow::EcoString;

/// A message gives at most this many names.
const MAX_NAMES: usize = 3;

/// The names of `candidates` that `target` is probably a slip of: those with the
/// fewest typing mistakes between them, at most three, in alphabetical order.
/// Empty when none is really near.
///
/// A mistake is a letter too many, missing or wrong, or two letters swapped. A
/// name of 3 to 5 characters may have one, one of 6 to 8 two, and a longer one
/// three. A forgotten or extra `:` counts as one mistake in a name of any length.
pub(crate) fn near_names<S: AsRef<str>>(
    target: &str,
    candidates: impl IntoIterator<Item = S>,
) -> Vec<EcoString> {
    if !target.starts_with(char::is_alphabetic) {
        return Vec::new();
    }
    let target_chars: Vec<char> = target.chars().collect();
    let allowed = allowed_mistakes(target_chars.len());
    let mut fewest = usize::MAX;
    let mut names: Vec<EcoString> = Vec::new();
    for candidate in candidates {
        let candidate = candidate.as_ref();
        if candidate == target || !candidate.starts_with(char::is_alphabetic) {
            continue;
        }
        let distance = if differs_by_colons(target, candidate) {
            1
        } else {
            let chars: Vec<char> = candidate.chars().collect();
            if chars.len().abs_diff(target_chars.len()) > allowed {
                continue;
            }
            match mistakes(&target_chars, &chars) {
                distance if distance <= allowed => distance,
                _ => continue,
            }
        };
        if distance < fewest {
            fewest = distance;
            names.clear();
        }
        if distance == fewest {
            names.push(candidate.into());
        }
    }
    names.sort_unstable();
    names.dedup();
    names.truncate(MAX_NAMES);
    names
}

/// The one nearest name, for a message with room for one.
pub(crate) fn nearest_name<S: AsRef<str>>(
    target: &str,
    candidates: impl IntoIterator<Item = S>,
) -> Option<EcoString> {
    near_names(target, candidates).into_iter().next()
}

fn allowed_mistakes(length: usize) -> usize {
    match length {
        0..=2 => 0,
        3..=5 => 1,
        6..=8 => 2,
        _ => 3,
    }
}

fn differs_by_colons(a: &str, b: &str) -> bool {
    a.chars()
        .filter(|c| *c != ':')
        .eq(b.chars().filter(|c| *c != ':'))
}

/// The optimal string alignment distance: insertions, deletions, substitutions and
/// swaps of neighbours.
fn mistakes(a: &[char], b: &[char]) -> usize {
    let mut before: Vec<usize> = Vec::new();
    let mut previous: Vec<usize> = (0..=b.len()).collect();
    for i in 1..=a.len() {
        let mut row = vec![i];
        for j in 1..=b.len() {
            let cost = usize::from(a[i - 1] != b[j - 1]);
            let mut least = (previous[j] + 1)
                .min(row[j - 1] + 1)
                .min(previous[j - 1] + cost);
            if i > 1 && j > 1 && a[i - 1] == b[j - 2] && a[i - 2] == b[j - 1] {
                least = least.min(before[j - 2] + 1);
            }
            row.push(least);
        }
        before = std::mem::replace(&mut previous, row);
    }
    previous[b.len()]
}

/// `message`, with the question that gives the near `names` when there are any.
pub(crate) fn with_near_names(message: &str, names: &[EcoString]) -> EcoString {
    let Some((last, others)) = names.split_last() else {
        return message.into();
    };
    if others.is_empty() {
        ecow::eco_format!("{message} Did you mean `{last}`?")
    } else {
        ecow::eco_format!(
            "{message} Did you mean `{}` or `{last}`?",
            others.join("`, `")
        )
    }
}

/// What a class name that no class has is answered with.
pub(crate) fn no_class_message(name: &str) -> EcoString {
    ecow::eco_format!("No class is called `{name}`.")
}

/// What a send that nothing answers is answered with. `receiver` is the class of the
/// receiver, or several joined with `, `; `class_side` when the class itself is it.
/// `context` goes before the full stop.
pub(crate) fn no_method_message(
    receiver: &str,
    class_side: bool,
    selector: &str,
    context: &str,
) -> EcoString {
    // What a `nil` in the source says about itself; `Nil` is how a union shows it.
    let names: Vec<&str> = receiver
        .split(", ")
        .map(|name| match name {
            "UndefinedObject" | "Nil" if !class_side => "nil",
            other => other,
        })
        .collect();
    let receiver = names.join(", ");
    let side = if class_side { " class" } else { "" };
    let verb = if names.len() > 1 { "have" } else { "has" };
    ecow::eco_format!("{receiver}{side} {verb} no `{selector}`{context}.")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn nil_is_written_as_in_the_source_in_a_union_too() {
        let said = |receiver| no_method_message(receiver, false, "size", " (in union A | Nil)");
        assert_eq!(said("Nil"), "nil has no `size` (in union A | Nil).");
        assert_eq!(said("A, Nil"), "A, nil have no `size` (in union A | Nil).");
    }

    fn corpus() -> serde_json::Value {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../runtime/apps/beamtalk_runtime/test/fixtures/near_names_conformance.json");
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read corpus {}: {e}", path.display()));
        serde_json::from_str(&raw).expect("near_names_conformance.json is JSON")
    }

    fn strings(value: &serde_json::Value) -> Vec<EcoString> {
        let values = value.as_array().expect("a list");
        values
            .iter()
            .map(|v| v.as_str().expect("a string").into())
            .collect()
    }

    #[test]
    fn near_names_match_the_corpus() {
        let corpus = corpus();
        let cases = corpus["near"].as_array().expect("near");
        assert!(!cases.is_empty());
        for case in cases {
            let target = case["target"].as_str().expect("target");
            let mut candidates = strings(&case["candidates"]);
            let expected = strings(&case["near"]);
            assert_eq!(near_names(target, &candidates), expected, "{target}");
            // The candidates come from hash maps: the order must not matter.
            candidates.reverse();
            assert_eq!(near_names(target, &candidates), expected, "{target}");
        }
    }

    #[test]
    fn messages_match_the_corpus() {
        let corpus = corpus();
        let cases = corpus["messages"].as_array().expect("messages");
        assert!(!cases.is_empty());
        for case in cases {
            let near = strings(&case["near"]);
            let class = case["class"].as_str().expect("class");
            let message = match case["selector"].as_str() {
                None => no_class_message(class),
                Some(selector) => {
                    let class_side = case["class_side"].as_bool().expect("class_side");
                    no_method_message(class, class_side, selector, "")
                }
            };
            assert_eq!(
                with_near_names(&message, &near),
                case["text"].as_str().expect("text")
            );
        }
    }
}
