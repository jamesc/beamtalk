// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

use super::*;

// ─── captured_local_mutations_from_analysis ────────────────────────────────

#[test]
fn clma_returns_sorted_intersection_of_local_writes_and_captured_reads() {
    let analysis = BlockMutationAnalysis {
        local_writes: ["x", "y", "z"].iter().map(ToString::to_string).collect(),
        captured_reads: ["y", "z", "w"].iter().map(ToString::to_string).collect(),
        ..Default::default()
    };
    assert_eq!(
        captured_local_mutations_from_analysis(&analysis),
        vec!["y", "z"]
    );
}

#[test]
fn clma_returns_empty_when_no_intersection() {
    let analysis = BlockMutationAnalysis {
        local_writes: ["x"].iter().map(ToString::to_string).collect(),
        captured_reads: ["y"].iter().map(ToString::to_string).collect(),
        ..Default::default()
    };
    assert!(captured_local_mutations_from_analysis(&analysis).is_empty());
}

#[test]
fn clma_returns_empty_for_default_analysis() {
    assert!(captured_local_mutations_from_analysis(&BlockMutationAnalysis::default()).is_empty());
}

// ─── is_safe_value_family_selector ─────────────────────────────────────────

#[test]
fn safe_value_selectors_are_recognised() {
    for src in [
        "blk value",
        "blk value: 1",
        "blk value: 1 value: 2",
        "blk value: 1 value: 2 value: 3",
    ] {
        let expr = parse_first_expr(src);
        let Expression::MessageSend { selector, .. } = &expr else {
            panic!("expected MessageSend for {src:?}");
        };
        assert!(is_safe_value_family_selector(selector), "{src}");
    }
}

#[test]
fn non_value_selectors_are_not_safe() {
    for src in ["blk printString", "blk + 1", "blk do: [:e | e]"] {
        let expr = parse_first_expr(src);
        let Expression::MessageSend { selector, .. } = &expr else {
            panic!("expected MessageSend for {src:?}");
        };
        assert!(!is_safe_value_family_selector(selector), "{src}");
    }
}
