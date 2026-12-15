// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6313 (ADR 0161 step 2): [`assignable`] against the string rules, over a
//! **fixed, checked-in universe**, with the disagreement group counts pinned.
//!
//! The BT-6064 differential (`bt6064_compat_differential.rs`, `#[ignore]`d)
//! measures the live corpus, so a stdlib edit moves its numbers. This test
//! runs the same comparison over `bt6313_universe.txt` (the builtin signature
//! types plus the seed list, written down once) and a hierarchy built from
//! fixed sources, so a stdlib edit cannot break it. A caller-migration PR
//! (ADR 0161 steps 4a–4j) re-baselines [`EXPECTED`] on purpose, naming the
//! decision (D1–D10) whose groups it removes; step 5 turns it into a
//! reference-versus-oracle-table test once the string rules are gone.
//!
//! Two checks:
//!
//! * [`assignable_agrees_with_the_reference`]: `assignable` and the BT-6064
//!   reference (`ref_assignable` and friends, kept test-local) give the same
//!   answer on every pair the reference can judge. They differ only where the
//!   reference had no arm (documented per group below).
//! * [`string_rules_vs_assignable_group_counts`]: the string rules against
//!   `assignable`, grouped by cause, counted.
//!
//! To re-baseline after a deliberate change:
//!
//! ```text
//! BT6313_PRINT=1 cargo test -p beamtalk-core --lib bt6313_string_rules -- --nocapture
//! ```
//!
//! and paste the printed table into [`EXPECTED`]. To regenerate the universe
//! file from the builtins and seeds (only when a builtin signature or the seed
//! list changes on purpose):
//!
//! ```text
//! cargo test -p beamtalk-core --lib bt6313_regenerate_universe -- --ignored
//! ```

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;

use super::super::assignability::{
    Mode, assignable, assignable_with_variance, resolve_declared_boundary, return_refinement,
};
use super::bt6064_compat_differential::{
    SEEDS, cause, collect_builtin_types, kind, ref_assignable, ref_refinement, ref_variance,
    to_structured,
};
use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;

/// `B` = a builtin signature type, `S` = a seed, `BS` = both; a tab, then the
/// type text. Lines starting `//` are comments.
const UNIVERSE: &str = include_str!("bt6313_universe.txt");

/// One universe entry: the text and whether a real program can hand the
/// checker it (a builtin signature type).
struct Entry {
    text: String,
    production: bool,
}

fn universe() -> Vec<Entry> {
    UNIVERSE
        .lines()
        .filter(|l| !l.starts_with("//") && !l.is_empty())
        .map(|l| {
            let (tag, text) = l.split_once('\t').expect("`<tag>\\t<type text>`");
            Entry {
                text: text.to_string(),
                production: tag.contains('B'),
            }
        })
        .collect()
}

fn hierarchy() -> ClassHierarchy {
    ClassHierarchy::with_builtins()
}

/// A type text the structured side can take: `DeclaredType::parse` reads
/// neither `\` nor `&`, and a bare `#(` is an array literal, not a type.
fn is_boundary_text(text: &str) -> bool {
    !text.is_empty() && !text.contains('\\') && !text.contains('&') && !text.starts_with("#(")
}

#[test]
#[ignore = "regenerates bt6313_universe.txt from the builtins and seeds; run on purpose"]
fn bt6313_regenerate_universe() {
    let h = hierarchy();
    let mut builtin = BTreeSet::new();
    collect_builtin_types(&h, &mut builtin);
    let mut by_text: BTreeMap<String, (bool, bool)> = BTreeMap::new();
    for t in builtin {
        by_text.entry(t).or_default().0 = true;
    }
    for t in SEEDS {
        by_text.entry((*t).to_string()).or_default().1 = true;
    }
    let mut out = String::from(
        "// BT-6313: the fixed type universe of bt6313_assignable_snapshot.rs.\n\
         // `B` builtin signature type, `S` seed, `BS` both; tab; type text.\n\
         // Regenerate: cargo test -p beamtalk-core --lib bt6313_regenerate_universe -- --ignored\n",
    );
    for (text, (b, s)) in by_text {
        if !is_boundary_text(&text)
            || (text.starts_with("#{") && !to_structured(&text, &h).contains_shape())
        {
            continue;
        }
        let tag = match (b, s) {
            (true, true) => "BS",
            (true, false) => "B",
            _ => "S",
        };
        let _ = writeln!(out, "{tag}\t{text}");
    }
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("src/semantic_analysis/type_checker/tests/bt6313_universe.txt");
    std::fs::write(path, out).unwrap();
}

#[test]
fn assignable_agrees_with_the_reference() {
    let h = hierarchy();
    let types: Vec<InferredType> = universe()
        .iter()
        .map(|e| to_structured(&e.text, &h))
        .collect();
    let declared: Vec<DeclaredType> = universe()
        .iter()
        .map(|e| DeclaredType::parse(&e.text))
        .collect();
    let mut disagreements = Vec::new();
    for (i, a) in types.iter().enumerate() {
        for (j, e) in types.iter().enumerate() {
            let checks = [
                (
                    "lenient",
                    assignable(a, e, &h, Mode::Lenient),
                    ref_assignable(a, e, &h, true),
                ),
                (
                    "strict",
                    assignable(a, e, &h, Mode::Strict),
                    ref_assignable(a, e, &h, false),
                ),
                (
                    "variance",
                    assignable_with_variance(a, e, &h),
                    ref_variance(a, e, &h),
                ),
                (
                    "refinement",
                    return_refinement(a, e, &h),
                    ref_refinement(a, e, &h),
                ),
            ];
            for (mode, ours, reference) in checks {
                if ours != reference {
                    disagreements.push(format!(
                        "[{mode}] {} -> {}: assignable={ours} reference={reference}",
                        declared[i], declared[j]
                    ));
                }
            }
        }
    }
    assert!(
        disagreements.is_empty(),
        "{} disagreements with the reference, first: {:#?}",
        disagreements.len(),
        &disagreements[..disagreements.len().min(10)]
    );
}

/// (group key, pairs, production pairs): see [`bt6313_string_rules_vs_assignable_group_counts`].
type Table = BTreeMap<String, (usize, usize)>;

fn tally(table: &mut Table, key: String, production: bool) {
    let entry = table.entry(key).or_default();
    entry.0 += 1;
    entry.1 += usize::from(production);
}

/// Every group of disagreeing pairs between a string rule and `assignable`.
fn string_rule_groups() -> (usize, Table) {
    let h = hierarchy();
    let entries = universe();
    let types: Vec<InferredType> = entries.iter().map(|e| to_structured(&e.text, &h)).collect();
    let declared: Vec<DeclaredType> = entries
        .iter()
        .map(|e| DeclaredType::parse(&e.text))
        .collect();
    let registry = ProtocolRegistry::new();
    let mut table = Table::new();
    let mut pairs = 0;
    for (i, a) in entries.iter().enumerate() {
        let a_eco: ecow::EcoString = a.text.as_str().into();
        for (j, e) in entries.iter().enumerate() {
            pairs += 1;
            let e_eco: ecow::EcoString = e.text.as_str().into();
            let production = a.production && e.production;
            let (sa, se) = (&types[i], &types[j]);
            let entry_points = [
                (
                    "is_type_compatible",
                    TypeChecker::is_type_compatible(&a_eco, &e_eco, &h),
                    assignable(sa, se, &h, Mode::Lenient),
                ),
                (
                    "is_assignable_to",
                    TypeChecker::is_assignable_to(&a_eco, &e_eco, &h),
                    assignable(sa, se, &h, Mode::Strict),
                ),
                (
                    "is_assignable_to_with_variance",
                    TypeChecker::is_assignable_to_with_variance(&a_eco, &e_eco, &h, &registry),
                    assignable_with_variance(sa, se, &h),
                ),
            ];
            for (mode, string_says, ours) in entry_points {
                if string_says != ours {
                    let why = cause(mode != "is_type_compatible", &a.text, &e.text, sa, se, &h);
                    // The decision id (`D4`, `D10`, ...): the first word of the cause.
                    let id = why.split(' ').next().unwrap_or(why);
                    let key = format!("[{mode}] {id} | string={string_says} assignable={ours}");
                    tally(&mut table, key, production);
                }
            }
            let refinement = TypeChecker::is_return_type_refinement(&declared[i], &declared[j], &h);
            let ours = return_refinement(sa, se, &h);
            if refinement != ours {
                let key = format!(
                    "[is_return_type_refinement] {}->{} | rule={refinement} assignable={ours}",
                    kind(sa, &h),
                    kind(se, &h)
                );
                tally(&mut table, key, production);
            }
            // `type_args_compatible` is defined for a `Known` expected slot and a
            // `Known` (or all-`Known` union) actual; anything else it skips by design.
            let args_defined = matches!(se, InferredType::Known { .. })
                && match sa {
                    InferredType::Known { .. } => true,
                    InferredType::Union { members, .. } => members
                        .iter()
                        .all(|m| matches!(m, InferredType::Known { .. })),
                    _ => false,
                };
            if args_defined {
                let rule = TypeChecker::type_args_compatible(se, sa, &h);
                let ours = assignable(sa, se, &h, Mode::Lenient);
                if rule != ours {
                    let key = format!(
                        "[type_args_compatible] {}->{} | rule={rule} assignable={ours}",
                        kind(sa, &h),
                        kind(se, &h)
                    );
                    tally(&mut table, key, production);
                }
            }
        }
    }
    (pairs, table)
}

fn render(table: &Table) -> String {
    let mut out = String::new();
    for (k, (n, p)) in table {
        let _ = writeln!(out, "    ({k:?}, {n}, {p}),");
    }
    out
}

/// Group counts pinned: `(group, disagreeing pairs, of which production)`.
const EXPECTED: &[(&str, usize, usize)] = &[
    (
        "[is_assignable_to] D1 | string=false assignable=true",
        163,
        0,
    ),
    (
        "[is_assignable_to] D1 | string=true assignable=false",
        658,
        0,
    ),
    (
        "[is_assignable_to] D10 | string=false assignable=true",
        622,
        580,
    ),
    (
        "[is_assignable_to] D2 | string=false assignable=true",
        72,
        12,
    ),
    (
        "[is_assignable_to] D2 | string=true assignable=false",
        421,
        257,
    ),
    (
        "[is_assignable_to] D3 | string=false assignable=true",
        1270,
        1154,
    ),
    ("[is_assignable_to] D3 | string=true assignable=false", 3, 3),
    (
        "[is_assignable_to] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "[is_assignable_to] D4 | string=true assignable=false",
        111,
        2,
    ),
    (
        "[is_assignable_to] D5 | string=false assignable=true",
        4035,
        3707,
    ),
    (
        "[is_assignable_to] D5 | string=true assignable=false",
        22,
        20,
    ),
    ("[is_assignable_to] D6 | string=false assignable=true", 4, 2),
    (
        "[is_assignable_to] D6 | string=true assignable=false",
        107,
        65,
    ),
    (
        "[is_assignable_to] D7 | string=false assignable=true",
        44,
        35,
    ),
    (
        "[is_assignable_to] D7 | string=true assignable=false",
        203,
        164,
    ),
    (
        "[is_assignable_to] D8 | string=true assignable=false",
        1165,
        962,
    ),
    ("[is_assignable_to] D9 | string=false assignable=true", 5, 5),
    (
        "[is_assignable_to_with_variance] D1 | string=false assignable=true",
        163,
        0,
    ),
    (
        "[is_assignable_to_with_variance] D1 | string=true assignable=false",
        658,
        0,
    ),
    (
        "[is_assignable_to_with_variance] D10 | string=false assignable=true",
        622,
        580,
    ),
    (
        "[is_assignable_to_with_variance] D2 | string=false assignable=true",
        72,
        12,
    ),
    (
        "[is_assignable_to_with_variance] D2 | string=true assignable=false",
        421,
        257,
    ),
    (
        "[is_assignable_to_with_variance] D3 | string=false assignable=true",
        1270,
        1154,
    ),
    (
        "[is_assignable_to_with_variance] D3 | string=true assignable=false",
        3,
        3,
    ),
    (
        "[is_assignable_to_with_variance] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "[is_assignable_to_with_variance] D4 | string=true assignable=false",
        111,
        2,
    ),
    (
        "[is_assignable_to_with_variance] D5 | string=false assignable=true",
        4035,
        3707,
    ),
    (
        "[is_assignable_to_with_variance] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "[is_assignable_to_with_variance] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "[is_assignable_to_with_variance] D6 | string=true assignable=false",
        107,
        65,
    ),
    (
        "[is_assignable_to_with_variance] D7 | string=false assignable=true",
        44,
        35,
    ),
    (
        "[is_assignable_to_with_variance] D7 | string=true assignable=false",
        203,
        164,
    ),
    (
        "[is_assignable_to_with_variance] D8 | string=true assignable=false",
        1165,
        962,
    ),
    (
        "[is_assignable_to_with_variance] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "[is_return_type_refinement] class->class | rule=true assignable=false",
        383,
        0,
    ),
    (
        "[is_return_type_refinement] class->generic | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] class->metatype | rule=true assignable=false",
        207,
        0,
    ),
    (
        "[is_return_type_refinement] class->union | rule=true assignable=false",
        158,
        64,
    ),
    (
        "[is_return_type_refinement] generic->class | rule=false assignable=true",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] generic->class | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] generic->generic | rule=false assignable=true",
        1,
        1,
    ),
    (
        "[is_return_type_refinement] generic->generic | rule=true assignable=false",
        27,
        23,
    ),
    (
        "[is_return_type_refinement] generic->metatype | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] generic->union | rule=false assignable=true",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] generic->union | rule=true assignable=false",
        84,
        73,
    ),
    (
        "[is_return_type_refinement] metatype->class | rule=true assignable=false",
        195,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->generic | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->metatype | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->never | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->shape | rule=true assignable=false",
        9,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->singleton | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->union | rule=true assignable=false",
        129,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->unknown-class | rule=true assignable=false",
        36,
        0,
    ),
    (
        "[is_return_type_refinement] shape->metatype | rule=true assignable=false",
        9,
        0,
    ),
    (
        "[is_return_type_refinement] shape->union | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->class | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->metatype | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->union | rule=true assignable=false",
        2,
        0,
    ),
    (
        "[is_return_type_refinement] union->class | rule=false assignable=true",
        4,
        1,
    ),
    (
        "[is_return_type_refinement] union->class | rule=true assignable=false",
        200,
        62,
    ),
    (
        "[is_return_type_refinement] union->generic | rule=true assignable=false",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] union->metatype | rule=true assignable=false",
        141,
        0,
    ),
    (
        "[is_return_type_refinement] union->never | rule=true assignable=false",
        1,
        1,
    ),
    (
        "[is_return_type_refinement] union->shape | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] union->singleton | rule=true assignable=false",
        2,
        0,
    ),
    (
        "[is_return_type_refinement] union->union | rule=false assignable=true",
        4,
        1,
    ),
    (
        "[is_return_type_refinement] union->union | rule=true assignable=false",
        88,
        66,
    ),
    (
        "[is_return_type_refinement] union->unknown-class | rule=true assignable=false",
        12,
        10,
    ),
    (
        "[is_return_type_refinement] unknown-class->metatype | rule=true assignable=false",
        36,
        0,
    ),
    (
        "[is_type_compatible] D1 | string=true assignable=false",
        1973,
        0,
    ),
    (
        "[is_type_compatible] D10 | string=false assignable=true",
        1,
        1,
    ),
    (
        "[is_type_compatible] D2 | string=true assignable=false",
        2094,
        452,
    ),
    (
        "[is_type_compatible] D3 | string=false assignable=true",
        14,
        5,
    ),
    (
        "[is_type_compatible] D3 | string=true assignable=false",
        56,
        40,
    ),
    (
        "[is_type_compatible] D4 | string=true assignable=false",
        1423,
        0,
    ),
    (
        "[is_type_compatible] D5 | string=false assignable=true",
        9,
        0,
    ),
    (
        "[is_type_compatible] D5 | string=true assignable=false",
        1551,
        1238,
    ),
    (
        "[is_type_compatible] D6 | string=false assignable=true",
        8,
        4,
    ),
    (
        "[is_type_compatible] D6 | string=true assignable=false",
        219,
        107,
    ),
    (
        "[is_type_compatible] D7 | string=false assignable=true",
        6,
        2,
    ),
    (
        "[is_type_compatible] D7 | string=true assignable=false",
        9426,
        7169,
    ),
    (
        "[is_type_compatible] D8 | string=false assignable=true",
        129,
        120,
    ),
    (
        "[is_type_compatible] D9 | string=false assignable=true",
        130,
        121,
    ),
    (
        "[type_args_compatible] generic->generic | rule=true assignable=false",
        23,
        21,
    ),
    (
        "[is_assignable_to] D1 | string=false assignable=true",
        163,
        0,
    ),
    (
        "[is_assignable_to] D1 | string=true assignable=false",
        658,
        0,
    ),
    (
        "[is_assignable_to] D10 | string=false assignable=true",
        622,
        580,
    ),
    (
        "[is_assignable_to] D2 | string=false assignable=true",
        72,
        12,
    ),
    (
        "[is_assignable_to] D2 | string=true assignable=false",
        421,
        257,
    ),
    (
        "[is_assignable_to] D3 | string=false assignable=true",
        1270,
        1154,
    ),
    ("[is_assignable_to] D3 | string=true assignable=false", 3, 3),
    (
        "[is_assignable_to] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "[is_assignable_to] D4 | string=true assignable=false",
        111,
        2,
    ),
    (
        "[is_assignable_to] D5 | string=false assignable=true",
        4035,
        3707,
    ),
    (
        "[is_assignable_to] D5 | string=true assignable=false",
        22,
        20,
    ),
    ("[is_assignable_to] D6 | string=false assignable=true", 4, 2),
    (
        "[is_assignable_to] D6 | string=true assignable=false",
        107,
        65,
    ),
    (
        "[is_assignable_to] D7 | string=false assignable=true",
        44,
        35,
    ),
    (
        "[is_assignable_to] D7 | string=true assignable=false",
        203,
        164,
    ),
    (
        "[is_assignable_to] D8 | string=true assignable=false",
        1165,
        962,
    ),
    ("[is_assignable_to] D9 | string=false assignable=true", 5, 5),
    (
        "[is_assignable_to_with_variance] D1 | string=false assignable=true",
        163,
        0,
    ),
    (
        "[is_assignable_to_with_variance] D1 | string=true assignable=false",
        658,
        0,
    ),
    (
        "[is_assignable_to_with_variance] D10 | string=false assignable=true",
        622,
        580,
    ),
    (
        "[is_assignable_to_with_variance] D2 | string=false assignable=true",
        72,
        12,
    ),
    (
        "[is_assignable_to_with_variance] D2 | string=true assignable=false",
        421,
        257,
    ),
    (
        "[is_assignable_to_with_variance] D3 | string=false assignable=true",
        1270,
        1154,
    ),
    (
        "[is_assignable_to_with_variance] D3 | string=true assignable=false",
        3,
        3,
    ),
    (
        "[is_assignable_to_with_variance] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "[is_assignable_to_with_variance] D4 | string=true assignable=false",
        111,
        2,
    ),
    (
        "[is_assignable_to_with_variance] D5 | string=false assignable=true",
        4035,
        3707,
    ),
    (
        "[is_assignable_to_with_variance] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "[is_assignable_to_with_variance] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "[is_assignable_to_with_variance] D6 | string=true assignable=false",
        107,
        65,
    ),
    (
        "[is_assignable_to_with_variance] D7 | string=false assignable=true",
        44,
        35,
    ),
    (
        "[is_assignable_to_with_variance] D7 | string=true assignable=false",
        203,
        164,
    ),
    (
        "[is_assignable_to_with_variance] D8 | string=true assignable=false",
        1165,
        962,
    ),
    (
        "[is_assignable_to_with_variance] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "[is_return_type_refinement] class->class | rule=true assignable=false",
        383,
        0,
    ),
    (
        "[is_return_type_refinement] class->generic | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] class->metatype | rule=true assignable=false",
        207,
        0,
    ),
    (
        "[is_return_type_refinement] class->union | rule=true assignable=false",
        158,
        64,
    ),
    (
        "[is_return_type_refinement] generic->class | rule=false assignable=true",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] generic->class | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] generic->generic | rule=false assignable=true",
        1,
        1,
    ),
    (
        "[is_return_type_refinement] generic->generic | rule=true assignable=false",
        27,
        23,
    ),
    (
        "[is_return_type_refinement] generic->metatype | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] generic->union | rule=false assignable=true",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] generic->union | rule=true assignable=false",
        84,
        73,
    ),
    (
        "[is_return_type_refinement] metatype->class | rule=true assignable=false",
        195,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->generic | rule=true assignable=false",
        246,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->metatype | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->never | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->shape | rule=true assignable=false",
        9,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->singleton | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->union | rule=true assignable=false",
        129,
        0,
    ),
    (
        "[is_return_type_refinement] metatype->unknown-class | rule=true assignable=false",
        36,
        0,
    ),
    (
        "[is_return_type_refinement] shape->metatype | rule=true assignable=false",
        9,
        0,
    ),
    (
        "[is_return_type_refinement] shape->union | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->class | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->metatype | rule=true assignable=false",
        6,
        0,
    ),
    (
        "[is_return_type_refinement] singleton->union | rule=true assignable=false",
        2,
        0,
    ),
    (
        "[is_return_type_refinement] union->class | rule=false assignable=true",
        4,
        1,
    ),
    (
        "[is_return_type_refinement] union->class | rule=true assignable=false",
        200,
        62,
    ),
    (
        "[is_return_type_refinement] union->generic | rule=true assignable=false",
        82,
        73,
    ),
    (
        "[is_return_type_refinement] union->metatype | rule=true assignable=false",
        141,
        0,
    ),
    (
        "[is_return_type_refinement] union->never | rule=true assignable=false",
        1,
        1,
    ),
    (
        "[is_return_type_refinement] union->shape | rule=true assignable=false",
        3,
        0,
    ),
    (
        "[is_return_type_refinement] union->singleton | rule=true assignable=false",
        2,
        0,
    ),
    (
        "[is_return_type_refinement] union->union | rule=false assignable=true",
        4,
        1,
    ),
    (
        "[is_return_type_refinement] union->union | rule=true assignable=false",
        88,
        66,
    ),
    (
        "[is_return_type_refinement] union->unknown-class | rule=true assignable=false",
        12,
        10,
    ),
    (
        "[is_return_type_refinement] unknown-class->metatype | rule=true assignable=false",
        36,
        0,
    ),
    (
        "[is_type_compatible] D1 | string=true assignable=false",
        1973,
        0,
    ),
    (
        "[is_type_compatible] D10 | string=false assignable=true",
        1,
        1,
    ),
    (
        "[is_type_compatible] D2 | string=true assignable=false",
        2094,
        452,
    ),
    (
        "[is_type_compatible] D3 | string=false assignable=true",
        14,
        5,
    ),
    (
        "[is_type_compatible] D3 | string=true assignable=false",
        56,
        40,
    ),
    (
        "[is_type_compatible] D4 | string=true assignable=false",
        1423,
        0,
    ),
    (
        "[is_type_compatible] D5 | string=false assignable=true",
        9,
        0,
    ),
    (
        "[is_type_compatible] D5 | string=true assignable=false",
        1551,
        1238,
    ),
    (
        "[is_type_compatible] D6 | string=false assignable=true",
        8,
        4,
    ),
    (
        "[is_type_compatible] D6 | string=true assignable=false",
        219,
        107,
    ),
    (
        "[is_type_compatible] D7 | string=false assignable=true",
        6,
        2,
    ),
    (
        "[is_type_compatible] D7 | string=true assignable=false",
        9426,
        7169,
    ),
    (
        "[is_type_compatible] D8 | string=false assignable=true",
        129,
        120,
    ),
    (
        "[is_type_compatible] D9 | string=false assignable=true",
        130,
        121,
    ),
    (
        "[type_args_compatible] generic->generic | rule=true assignable=false",
        23,
        21,
    ),
];

#[test]
fn bt6313_string_rules_vs_assignable_group_counts() {
    let (pairs, table) = string_rule_groups();
    if std::env::var_os("BT6313_PRINT").is_some() {
        println!("pairs per rule: {pairs}\n{}", render(&table));
    }
    let expected: Table = EXPECTED
        .iter()
        .map(|(k, n, p)| ((*k).to_string(), (*n, *p)))
        .collect();
    assert_eq!(
        table,
        expected,
        "group counts moved: re-baseline EXPECTED on purpose (see the module doc); actual table:\n{}",
        render(&table)
    );
}

#[test]
fn the_boundary_resolves_text_once() {
    let h = hierarchy();
    let (ty, deps) =
        resolve_declared_boundary(&DeclaredType::parse("Integer | Nil"), &h, None, None);
    assert_eq!(ty.display_name(), "Integer | UndefinedObject");
    assert!(deps.is_empty());
}
