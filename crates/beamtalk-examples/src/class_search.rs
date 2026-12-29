// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use crate::class_corpus::{CLASS_CORPUS, ClassCorpus, ClassEntry};
use crate::terms::{Terms, shown};

/// Maximum number of results that can be returned.
const MAX_LIMIT: usize = 20;

/// The most methods named for one class.
const MAX_METHODS: usize = 5;

/// A class search result with its relevance score.
#[derive(Debug, Clone)]
pub struct ClassSearchResult<'a> {
    pub entry: &'a ClassEntry,
    pub score: u32,
    /// The methods that match, the best first (at most five).
    pub methods: Vec<MethodMatch<'a>>,
}

/// A method that matches a class search.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MethodMatch<'a> {
    pub selector: &'a str,
    pub signature: &'a str,
    /// The method's comment, empty if it has none.
    pub doc: &'a str,
    pub class_side: bool,
}

impl MethodMatch<'_> {
    /// The first line of the method's comment.
    #[must_use]
    pub fn summary(&self) -> &str {
        self.doc.lines().next().unwrap_or_default()
    }
}

/// Search the embedded class corpus for classes matching the given query.
///
/// Delegates to [`search_classes_in`] using the global `CLASS_CORPUS` singleton.
pub fn search_classes(query: &str, limit: Option<usize>) -> Vec<ClassSearchResult<'_>> {
    search_classes_in(&CLASS_CORPUS, query, limit)
}

/// How much a term counts as the whole class name, in the class name, in the superclass
/// name and in the class comment.
const CLASS_WEIGHTS: [f64; 4] = [10.0, 10.0, 2.0, 3.0];

/// How much a term counts in a method's selector, in the first line of its comment, in the
/// whole comment and in the name of its class.
const METHOD_WEIGHTS: [f64; 4] = [5.0, 3.0, 2.0, 2.0];

/// Search a given class corpus for classes matching the given query.
///
/// The words of the query that say something ([`Terms`]) are looked for in each class and
/// in each method, and count by the field and by how few have them. The score of a class is
/// its own plus the one of its best method.
///
/// Results are sorted by score descending and truncated to `limit` (max 20).
pub fn search_classes_in<'a>(
    corpus: &'a ClassCorpus,
    query: &str,
    limit: Option<usize>,
) -> Vec<ClassSearchResult<'a>> {
    let limit = limit.unwrap_or(5).min(MAX_LIMIT);
    let terms = Terms::new(query);
    if terms.is_empty() {
        return Vec::new();
    }

    let class_hits: Vec<_> = corpus
        .entries
        .iter()
        .map(|entry| {
            [
                terms.hits_whole(&entry.name),
                terms.hits(&entry.name),
                terms.hits(&entry.superclass),
                terms.hits(entry.doc.as_deref().unwrap_or_default()),
            ]
        })
        .collect();
    let methods: Vec<Vec<MethodMatch<'a>>> = corpus.entries.iter().map(methods_of).collect();
    let method_hits: Vec<_> = corpus
        .entries
        .iter()
        .zip(&methods)
        .flat_map(|(entry, methods)| methods.iter().map(move |method| (entry, method)))
        .map(|(entry, method)| {
            [
                terms.hits(method.selector),
                terms.hits(method.summary()),
                terms.hits(method.doc),
                terms.hits(&entry.name),
            ]
        })
        .collect();
    let mut method_scores = terms.scores(&method_hits, METHOD_WEIGHTS).into_iter();
    // A method that matches only by the name of its class is not worth naming.
    let mut method_matches = method_hits
        .iter()
        .map(|[selector, _, doc, _]| selector | doc != 0);

    let mut results: Vec<ClassSearchResult<'a>> = corpus
        .entries
        .iter()
        .zip(terms.scores(&class_hits, CLASS_WEIGHTS))
        .zip(methods)
        .filter_map(|((entry, own), methods)| {
            let mut found: Vec<(f64, MethodMatch<'a>)> = methods
                .into_iter()
                .map(|method| {
                    let score = method_scores.next().unwrap_or(0.0);
                    let matches = method_matches.next().unwrap_or(false);
                    (if matches { score } else { 0.0 }, method)
                })
                .filter(|(score, _)| *score > 0.0)
                .collect();
            // Stable: methods that match equally stay in the order of the class.
            found.sort_by(|a, b| b.0.total_cmp(&a.0));
            let score = own + found.first().map_or(0.0, |(score, _)| *score);
            found.truncate(MAX_METHODS);
            (score > 0.0).then(|| ClassSearchResult {
                entry,
                score: shown(score),
                methods: found.into_iter().map(|(_, method)| method).collect(),
            })
        })
        .collect();

    results.sort_by(|a, b| {
        b.score
            .cmp(&a.score)
            .then_with(|| a.entry.name.cmp(&b.entry.name))
    });
    results.truncate(limit);
    results
}

/// The methods of a class. A package's corpus has only their selectors.
fn methods_of(entry: &ClassEntry) -> Vec<MethodMatch<'_>> {
    if entry.method_details.is_empty() {
        return entry
            .methods
            .iter()
            .map(|selector| MethodMatch {
                selector,
                signature: selector,
                doc: "",
                class_side: false,
            })
            .collect();
    }
    entry
        .method_details
        .iter()
        .map(|method| MethodMatch {
            selector: &method.selector,
            signature: &method.signature,
            doc: method.doc.as_deref().unwrap_or_default().trim(),
            class_side: method.class_side,
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    fn test_corpus() -> ClassCorpus {
        ClassCorpus {
            entries: vec![
                ClassEntry {
                    name: "String".to_string(),
                    superclass: "Collection".to_string(),
                    doc: Some("UTF-8 text operations.".to_string()),
                    methods: vec![
                        "size".to_string(),
                        "isEmpty".to_string(),
                        "++".to_string(),
                        "trim".to_string(),
                        "uppercase".to_string(),
                        "split:".to_string(),
                    ],
                    method_details: vec![],
                    is_sealed: true,
                    is_abstract: false,
                },
                ClassEntry {
                    name: "Actor".to_string(),
                    superclass: "Object".to_string(),
                    doc: Some("Base class for process-based objects.".to_string()),
                    methods: vec!["spawn".to_string(), "stop".to_string(), "kill".to_string()],
                    method_details: vec![],
                    is_sealed: false,
                    is_abstract: false,
                },
                ClassEntry {
                    name: "HTTPClient".to_string(),
                    superclass: "Actor".to_string(),
                    doc: Some(
                        "Actor-based HTTP client for one-shot and persistent requests.".to_string(),
                    ),
                    methods: vec![
                        "get:".to_string(),
                        "post:body:".to_string(),
                        "put:body:".to_string(),
                    ],
                    method_details: vec![],
                    is_sealed: false,
                    is_abstract: false,
                },
            ],
        }
    }

    #[test]
    fn empty_query_returns_no_results() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "", None);
        assert!(results.is_empty());
    }

    #[test]
    fn whitespace_only_query_returns_no_results() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "   ", None);
        assert!(results.is_empty());
    }

    #[test]
    fn limit_capped_at_max() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "a", Some(100));
        assert!(results.len() <= MAX_LIMIT);
    }

    #[test]
    fn default_limit_is_five() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "a", None);
        assert!(results.len() <= 5);
    }

    #[test]
    fn results_sorted_by_score_descending() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "actor process", Some(20));
        for window in results.windows(2) {
            assert!(
                window[0].score >= window[1].score,
                "results should be sorted by score descending"
            );
        }
    }

    #[test]
    fn case_insensitive_search() {
        let corpus = test_corpus();
        let upper = search_classes_in(&corpus, "STRING", Some(20));
        let lower = search_classes_in(&corpus, "string", Some(20));
        assert_eq!(
            upper.len(),
            lower.len(),
            "case should not affect result count"
        );
    }

    #[test]
    fn no_matches_returns_empty() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "zzzznonexistenttermzzzz", None);
        assert!(results.is_empty());
    }

    #[test]
    fn exact_class_name_scores_highest() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "actor", Some(20));
        assert!(!results.is_empty());
        assert_eq!(results[0].entry.name, "Actor");
    }

    #[test]
    fn method_selector_match() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "trim", Some(20));
        assert!(!results.is_empty());
        assert_eq!(results[0].entry.name, "String");
    }

    #[test]
    fn doc_match() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "process", Some(20));
        assert!(!results.is_empty());
        // Actor has "process-based" in doc.
        assert_eq!(results[0].entry.name, "Actor");
    }

    #[test]
    fn superclass_match() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "collection", Some(20));
        assert!(!results.is_empty());
        // String's superclass is Collection.
        assert!(results.iter().any(|r| r.entry.name == "String"));
    }

    #[test]
    fn partial_name_match() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "http", Some(20));
        assert!(!results.is_empty());
        assert_eq!(results[0].entry.name, "HTTPClient");
    }

    /// Questions from a trial of the search (BT-7408), and a method that answers each.
    #[test]
    fn a_question_finds_the_method_that_answers_it() {
        let missing: Vec<_> = [
            ("run code only when a value is not nil", "ifNotNil:"),
            ("read fields from decoded JSON", "mapField:"),
            ("wait in a test until something is true", "waitUntil:"),
            ("send a message to myself every second", "send:to:every:"),
            ("result early return", "andThen:"),
            (
                "remove duplicates from a list but keep the order",
                "withoutDuplicatesBy:",
            ),
            ("join strings with a separator", "join:"),
        ]
        .into_iter()
        .filter(|(question, selector)| {
            !search_classes(question, None)
                .iter()
                .any(|class| class.methods.iter().any(|m| m.selector == *selector))
        })
        .collect();
        assert!(missing.is_empty(), "not found: {missing:?}");
    }

    #[test]
    fn a_match_names_the_methods_that_match() {
        let corpus = test_corpus();
        let results = search_classes_in(&corpus, "how do I split it", None);
        let selectors: Vec<_> = results[0].methods.iter().map(|m| m.selector).collect();
        assert_eq!(selectors, ["split:"]);
    }

    #[test]
    fn operator_selector_search() {
        let corpus = test_corpus();
        // The ++ operator method on String should be searchable.
        let results = search_classes_in(&corpus, "++", Some(20));
        assert!(
            !results.is_empty(),
            "operator selectors should be searchable"
        );
        assert_eq!(results[0].entry.name, "String");
    }

    #[test]
    fn tie_breaking_uses_name() {
        let corpus = ClassCorpus {
            entries: vec![
                ClassEntry {
                    name: "Beta".to_string(),
                    superclass: "Object".to_string(),
                    doc: Some("Test".to_string()),
                    methods: vec![],
                    method_details: vec![],
                    is_sealed: false,
                    is_abstract: false,
                },
                ClassEntry {
                    name: "Alpha".to_string(),
                    superclass: "Object".to_string(),
                    doc: Some("Test".to_string()),
                    methods: vec![],
                    method_details: vec![],
                    is_sealed: false,
                    is_abstract: false,
                },
            ],
        };
        let results = search_classes_in(&corpus, "test", Some(20));
        assert_eq!(results.len(), 2);
        assert_eq!(results[0].entry.name, "Alpha");
        assert_eq!(results[1].entry.name, "Beta");
    }
}
