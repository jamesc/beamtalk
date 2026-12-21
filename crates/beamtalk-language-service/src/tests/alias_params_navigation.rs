// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ADR 0164 §8: navigation over a type alias's own parameters and over a
//! recursive alias's self-reference, through `SimpleLanguageService`.

use super::common::*;

/// `type Table(K, V) = Dictionary(K, List(V))`.
const TABLE: &str = "type Table(K, V) = Dictionary(K, List(V))\n";

fn service_with(file: &Utf8PathBuf, source: &str) -> SimpleLanguageService {
    let mut service = SimpleLanguageService::new();
    service.update_file(file.clone(), source.to_string());
    service
}

fn col(source: &str, needle: &str, nth: usize) -> u32 {
    let at = source
        .match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("no occurrence {nth} of {needle}"))
        .0;
    u32::try_from(at).expect("a short test line")
}

#[test]
fn goto_definition_on_a_parameter_use_reaches_its_declaration() {
    let file = Utf8PathBuf::from("table.bt");
    let service = service_with(&file, TABLE);
    // The `V` inside `List(V)`: the second `V` on the line.
    let def = service
        .goto_definition(&file, Position::new(0, col(TABLE, "V", 1)))
        .expect("goto-def on an alias parameter");
    assert_eq!(def.file, file);
    assert_eq!(def.span.start(), col(TABLE, "V", 0));
}

#[test]
fn find_references_on_a_parameter_lists_its_declaration_and_uses() {
    let file = Utf8PathBuf::from("table.bt");
    let service = service_with(&file, TABLE);
    let refs = service.find_references(&file, Position::new(0, col(TABLE, "K", 0)));
    let starts: Vec<u32> = refs.iter().map(|r| r.span.start()).collect();
    assert_eq!(starts, vec![col(TABLE, "K", 0), col(TABLE, "K", 1)]);
    assert!(
        !service.has_incomplete_reference_coverage_at(&file, Position::new(0, col(TABLE, "K", 1))),
        "a parameter's references are always complete"
    );
    assert_eq!(
        service
            .alias_param_declaration_at(&file, Position::new(0, col(TABLE, "K", 1)))
            .map(|l| l.span.start()),
        Some(col(TABLE, "K", 0))
    );
}

#[test]
fn a_parameter_named_like_one_of_another_alias_is_not_confused() {
    // `T` belongs to `Maybe`; inside `Pair` it is `Pair`'s own `T`.
    let source = "type Maybe(T) = T | Nil\ntype Pair(T) = Tuple(T, T)\n";
    let file = Utf8PathBuf::from("pair.bt");
    let service = service_with(&file, source);
    let pair_line_start = col(source, "type Pair", 0);
    let use_in_pair = col(source, "T", 4) - pair_line_start;
    let refs = service.find_references(&file, Position::new(1, use_in_pair));
    assert_eq!(
        refs.len(),
        3,
        "Pair's T: declaration and two uses, got {refs:?}"
    );
    assert!(refs.iter().all(|r| r.span.start() >= pair_line_start));
}

#[test]
fn goto_definition_on_a_recursive_self_reference_reaches_the_declaration() {
    let source = "type Tree = Integer | List(Tree)\n";
    let file = Utf8PathBuf::from("tree.bt");
    let service = service_with(&file, source);
    let def = service
        .goto_definition(&file, Position::new(0, col(source, "Tree", 1)))
        .expect("goto-def on a recursive self-reference");
    assert_eq!(def.span.start(), col(source, "Tree", 0));
}

#[test]
fn find_references_on_a_recursive_alias_includes_its_self_reference() {
    let source = "type Tree = Integer | List(Tree)\n";
    let file = Utf8PathBuf::from("tree.bt");
    let service = service_with(&file, source);
    let refs = service.find_references(&file, Position::new(0, col(source, "Tree", 0)));
    let starts: Vec<u32> = refs.iter().map(|r| r.span.start()).collect();
    assert_eq!(starts, vec![col(source, "Tree", 0), col(source, "Tree", 1)]);
}

#[test]
fn completion_in_a_right_hand_side_offers_the_alias_parameters() {
    let source = "type Table(K, V) = Dictionary(K, )\n";
    let file = Utf8PathBuf::from("table.bt");
    let service = service_with(&file, source);
    let at = col(source, ", )", 0) + 2;
    let labels: Vec<String> = service
        .completions(&file, Position::new(0, at))
        .into_iter()
        .map(|c| c.label.to_string())
        .collect();
    assert!(labels.contains(&"K".to_string()), "{labels:?}");
    assert!(labels.contains(&"V".to_string()), "{labels:?}");
}

#[test]
fn completion_outside_a_declaration_does_not_offer_alias_parameters() {
    let source = "type Table(K, V) = Dictionary(K, V)\n\nObject subclass: A\n  run: x :: \n";
    let file = Utf8PathBuf::from("table.bt");
    let service = service_with(&file, source);
    let labels: Vec<String> = service
        .completions(&file, Position::new(3, 12))
        .into_iter()
        .map(|c| c.label.to_string())
        .collect();
    assert!(!labels.contains(&"K".to_string()), "{labels:?}");
}
