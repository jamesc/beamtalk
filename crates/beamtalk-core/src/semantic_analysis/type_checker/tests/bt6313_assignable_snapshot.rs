// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6313 (ADR 0161 step 2): [`assignable`] against the string rules and the
//! other rules it replaces, over a **fixed, checked-in universe**, with the
//! disagreement group counts pinned.
//!
//! The BT-6064 differential (`bt6064_compat_differential.rs`, `#[ignore]`d)
//! measures the live corpus, so a stdlib edit moves its numbers. This test
//! runs the same comparison over `bt6313_universe.txt` (the builtin signature
//! types plus the seed list, written down once) in a world built from fixed
//! sources ([`FIXTURE`]: user classes, three protocols, three aliases), so a
//! stdlib edit cannot break it. A caller-migration PR (ADR 0161 steps 4a–4j)
//! re-baselines [`EXPECTED`] on purpose, naming the decision (D1–D10) whose
//! groups it removes; step 5 turns it into a reference-versus-oracle-table test
//! once the string rules are gone.
//!
//! # The two passes
//!
//! * **A**: the universe as written, aliases unexpanded (an alias name is an
//!   unknown class to the string rules).
//! * **B**: every alias expanded first, the way production expands it before it
//!   calls a rule. The string rules get the expanded text; `assignable` gets
//!   the original type resolved *through the alias registry*, which is the
//!   boundary function's alias path.
//!
//! # The rules compared
//!
//! `is_type_compatible`, `is_assignable_to`, `is_assignable_to_with_variance`,
//! `is_return_type_refinement`, `type_args_compatible`, `shape_assignable`,
//! `known_type_compatible_with_expected`, `classify_union_arg_compat`; and,
//! with the protocol registry, `metatype_assignable_to`, protocol conformance
//! (`conforms_structurally`), `set_operator_accepts` and `union_accepts` (which
//! cover `fits_union_member`, `fits_class_member`, `conforms_to_protocol` and
//! `fits_any_slot`). The set-operator types are built structurally (the text
//! grammar reads neither `\` nor `&` yet, ADR 0161 step 3e).
//!
//! # Checks
//!
//! * [`assignable_agrees_with_the_reference`]: `assignable` and the BT-6064
//!   reference give the same answer on every pair the reference could judge
//!   (neither side mentions a metatype, set operator or shape).
//! * [`assignable_vs_the_reference_arms`]: where the reference had an arm for a
//!   class object or a set operator, the counts of the disagreements.
//! * [`string_rules_vs_assignable_group_counts`]: every string rule against
//!   `assignable`, grouped by cause, counted.
//!
//! To re-baseline after a deliberate change:
//!
//! ```text
//! BT6313_PRINT=1 cargo test -p beamtalk-core --lib bt6313_string_rules -- --nocapture
//! ```
//!
//! and paste the printed table into [`EXPECTED`]. To regenerate the universe
//! file from the builtins and seeds (only when a builtin signature or a seed
//! changes on purpose):
//!
//! ```text
//! cargo test -p beamtalk-core --lib bt6313_regenerate_universe -- --ignored
//! ```

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;

use super::super::assignability::{
    Judge, Mode, assignable, assignable_in, assignable_with_variance,
    classify_union_arg_assignable, resolve_declared_boundary, return_refinement,
};
use super::super::diagnostic_facts::ClassObjectType;
use super::super::validation::UnionArgCompat;
use super::bt6064_compat_differential::{
    CLASS_OBJECTS, SEEDS, cause, collect_builtin_types, kind, ref_assignable, ref_class_object,
    ref_refinement, ref_set_operator, ref_variance, set_operator_declared, to_structured,
};
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::type_checker::validation::compat::rule_class_name;
use crate::source_analysis::{lex_with_eof, parse};

/// `B` = a builtin signature type, `S` = a seed, `BS` = both; a tab, then the
/// type text. Lines starting `//` are comments.
const UNIVERSE: &str = include_str!("bt6313_universe.txt");

/// The fixed sources the hierarchy, protocol registry and alias registry are
/// built from: two user classes in an inheritance chain, one unrelated class,
/// three protocols (`Heavy` subsumes `Weighable`), three aliases.
const FIXTURE: &str = "\
Object subclass: Animal
  speak -> String => \"...\"

Animal subclass: Dog
  speak -> String => \"woof\"

Object subclass: Stone
  weight -> Integer => 1

Protocol define: Speaker
  speak -> String

Protocol define: Weighable
  weight -> Integer

Protocol define: Heavy
  weight -> Integer
  hardness -> Integer

type Pace = #slow | #fast
type Maybe = Integer | Nil
type Cargo = Dog | Stone
";

/// Type texts that name the fixture's classes, protocols and aliases, class
/// objects, and open, closed and optional-key shapes; written to the universe
/// file with the seeds.
const FIXTURE_SEEDS: &[&str] = &[
    "Animal",
    "Dog",
    "Stone",
    "Speaker",
    "Weighable",
    "Heavy",
    "Pace",
    "Maybe",
    "Cargo",
    "Dog | Stone",
    "Dog | Nil",
    "Animal | Nil",
    "Speaker | Nil",
    "Array(Dog)",
    "Array(Animal)",
    "Dog class",
    "Animal class",
    "Stone class",
    "Speaker class",
    "Weighable class",
    "Heavy class",
    "Dog class | Nil",
    "Speaker class | Dog class",
    "Integer class | Nil",
    "Class | Nil",
    "Protocol",
    "#{#name => String}",
    "#{#name => String, #age => Integer}",
    "#{#name => String, ...}",
    "#{?#name => String}",
    "#{#pace => Pace}",
    "#{#pet => Dog}",
    "#{#pet => Animal}",
    "#{#pet => Dog} | Nil",
    "Block(#{#name => String}, Integer)",
    "Dictionary(Symbol, String)",
];

/// The fixture compiled into the three registries every rule consults.
pub(super) struct World {
    pub(super) hierarchy: ClassHierarchy,
    pub(super) protocols: ProtocolRegistry,
    pub(super) aliases: AliasRegistry,
}

pub(super) fn world() -> World {
    let (module, _) = parse(lex_with_eof(FIXTURE));
    let (mut hierarchy, diagnostics) = ClassHierarchy::build(&module);
    assert!(diagnostics.is_empty(), "fixture hierarchy: {diagnostics:?}");
    hierarchy.register_protocol_classes(&module);
    let mut protocols = ProtocolRegistry::new();
    let diagnostics = protocols.register_module(&module, &hierarchy);
    assert!(diagnostics.is_empty(), "fixture protocols: {diagnostics:?}");
    let mut aliases = AliasRegistry::new();
    let diagnostics = aliases.add_pre_loaded(
        AliasRegistry::extract_alias_infos(&module),
        &hierarchy,
        &protocols,
        None,
    );
    assert!(diagnostics.is_empty(), "fixture aliases: {diagnostics:?}");
    World {
        hierarchy,
        protocols,
        aliases,
    }
}

/// One universe entry in one pass.
struct Item {
    /// The text the string rules are given.
    text: String,
    /// A real program can hand the checker it (a builtin signature type).
    production: bool,
    declared: DeclaredType,
    /// Resolved at the boundary, no protocol registry: protocols are classes.
    plain: InferredType,
    /// Resolved at the boundary with the protocol registry: `P class` is a
    /// protocol metatype.
    full: InferredType,
}

/// The universe in pass A (`expand` false) or B (every alias expanded first).
fn items(world: &World, expand: bool) -> Vec<Item> {
    let h = &world.hierarchy;
    let aliases = expand.then_some(&world.aliases);
    let mut by_text: BTreeMap<String, Item> = BTreeMap::new();
    for line in UNIVERSE
        .lines()
        .filter(|l| !l.starts_with("//") && !l.is_empty())
    {
        let (tag, text) = line.split_once('\t').expect("`<tag>\\t<type text>`");
        let original = DeclaredType::parse(text);
        let text = if expand {
            world
                .aliases
                .resolve_declared(&original)
                .display_annotation()
                .to_string()
        } else {
            text.to_string()
        };
        let production = tag.contains('B');
        if let Some(seen) = by_text.get_mut(&text) {
            seen.production |= production;
            continue;
        }
        let item = Item {
            declared: DeclaredType::parse(&text),
            plain: resolve_declared_boundary(&original, h, aliases, None, None).0,
            full: resolve_declared_boundary(&original, h, aliases, Some(&world.protocols), None).0,
            production,
            text: text.clone(),
        };
        by_text.insert(text, item);
    }
    by_text.into_values().collect()
}

/// A type text the structured side can take: `DeclaredType::parse` reads
/// neither `\` nor `&`, and a bare `#(` is an array literal, not a type.
fn is_boundary_text(text: &str) -> bool {
    !text.is_empty() && !text.contains('\\') && !text.contains('&') && !text.starts_with("#(")
}

#[test]
#[ignore = "regenerates bt6313_universe.txt from the builtins and seeds; run on purpose"]
fn bt6313_regenerate_universe() {
    let h = ClassHierarchy::with_builtins();
    let mut builtin = BTreeSet::new();
    collect_builtin_types(&h, &mut builtin);
    let mut by_text: BTreeMap<String, (bool, bool)> = BTreeMap::new();
    for t in builtin {
        by_text.entry(t).or_default().0 = true;
    }
    for t in SEEDS.iter().chain(FIXTURE_SEEDS) {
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

/// Whether `ty` mentions a metatype, a set operator or a shape anywhere: the
/// types the BT-6064 reference had no arm for.
fn has_arm_type(ty: &InferredType) -> bool {
    match ty {
        InferredType::Meta { .. }
        | InferredType::ProtocolMeta { .. }
        | InferredType::Negation { .. }
        | InferredType::Intersection { .. }
        | InferredType::Shape { .. } => true,
        InferredType::Known { type_args, .. } => type_args.iter().any(has_arm_type),
        InferredType::Union { members, .. } => members.iter().any(has_arm_type),
        InferredType::Dynamic(_)
        | InferredType::Never
        | InferredType::TypeVar { .. }
        | InferredType::Singleton { .. } => false,
    }
}

#[test]
fn assignable_agrees_with_the_reference() {
    let world = world();
    let h = &world.hierarchy;
    let plain = Judge::new(h, None);
    let entries = items(&world, false);
    let types: Vec<InferredType> = entries.iter().map(|e| to_structured(&e.text, h)).collect();
    let (mut compared, mut skipped) = (0, 0);
    let mut disagreements = Vec::new();
    for (i, a) in types.iter().enumerate() {
        for (j, e) in types.iter().enumerate() {
            if has_arm_type(a) || has_arm_type(e) {
                skipped += 1;
                continue;
            }
            compared += 1;
            let checks = [
                (
                    "lenient",
                    assignable(a, e, h, Mode::Lenient),
                    ref_assignable(a, e, h, true),
                ),
                (
                    "strict",
                    assignable(a, e, h, Mode::Strict),
                    ref_assignable(a, e, h, false),
                ),
                (
                    "variance",
                    assignable_with_variance(a, e, &plain),
                    ref_variance(a, e, h),
                ),
                (
                    "refinement",
                    return_refinement(a, e, &plain),
                    ref_refinement(a, e, h),
                ),
            ];
            for (mode, ours, reference) in checks {
                if ours != reference {
                    disagreements.push(format!(
                        "[{mode}] {} -> {}: assignable={ours} reference={reference}",
                        entries[i].text, entries[j].text
                    ));
                }
            }
        }
    }
    assert!(
        compared > skipped,
        "the reference covers most of the universe"
    );
    assert!(
        disagreements.is_empty(),
        "{} disagreements with the reference, first: {:#?}",
        disagreements.len(),
        &disagreements[..disagreements.len().min(10)]
    );
}

/// (group key, pairs, production pairs).
type Table = BTreeMap<String, (usize, usize)>;

thread_local! {
    /// The first pair of each group, kept only when re-baselining
    /// (`BT6313_PRINT`), so a group's cause can be read before it is pinned.
    static EXAMPLES: std::cell::RefCell<BTreeMap<String, String>> =
        const { std::cell::RefCell::new(BTreeMap::new()) };
}

fn tally(table: &mut Table, key: String, production: bool, example: (&str, &str)) {
    if std::env::var_os("BT6313_PRINT").is_some() {
        EXAMPLES.with(|e| {
            e.borrow_mut()
                .entry(key.clone())
                .or_insert_with(|| format!("{} => {}", example.0, example.1));
        });
    }
    let entry = table.entry(key).or_default();
    entry.0 += 1;
    entry.1 += usize::from(production);
}

fn render(table: &Table) -> String {
    let mut out = String::new();
    for (k, (n, p)) in table {
        let _ = writeln!(out, "    ({k:?}, {n}, {p}),");
    }
    out
}

/// [`render`] with each group's first pair, for reading a re-baseline.
fn render_with_examples(table: &Table) -> String {
    let mut out = String::new();
    for (k, (n, p)) in table {
        let example = EXAMPLES.with(|e| e.borrow().get(k).cloned().unwrap_or_default());
        let _ = writeln!(out, "    ({k:?}, {n}, {p}),  // {example}");
    }
    out
}

/// `AllCompatible`/`Unclassifiable`/`SomeIncompatible{compat}` as a comparable value.
fn summarize(compat: &UnionArgCompat) -> (u8, usize) {
    match compat {
        UnionArgCompat::AllCompatible => (0, 0),
        UnionArgCompat::Unclassifiable => (1, 0),
        UnionArgCompat::SomeIncompatible { compat, .. } => (2, *compat),
    }
}

/// Every group of disagreeing pairs between a rule and `assignable`, in pass
/// `pass` (`'A'` or `'B'`). Returns the pair count too.
#[allow(clippy::too_many_lines)] // one block per rule, kept flat so each reads against the spec
fn rule_groups(world: &World, pass: char, table: &mut Table) -> usize {
    let h = &world.hierarchy;
    let registry = &world.protocols;
    let plain = Judge::new(h, None);
    let full = Judge::new(h, Some(registry));
    let entries = items(world, pass == 'B');
    let mut pairs = 0;
    let note =
        |table: &mut Table, rule: &str, key: String, production: bool, example: (&str, &str)| {
            tally(table, format!("{pass} [{rule}] {key}"), production, example);
        };
    for a in &entries {
        let a_eco: ecow::EcoString = a.text.as_str().into();
        for e in &entries {
            pairs += 1;
            let e_eco: ecow::EcoString = e.text.as_str().into();
            let production = a.production && e.production;
            let (sa, se) = (&a.plain, &e.plain);
            let entry_points = [
                (
                    "is_type_compatible",
                    TypeChecker::is_type_compatible(&a_eco, &e_eco, h),
                    assignable_in(sa, se, &plain, Mode::Lenient),
                ),
                (
                    "is_assignable_to",
                    TypeChecker::is_assignable_to(&a_eco, &e_eco, h),
                    assignable_in(sa, se, &plain, Mode::Strict),
                ),
                (
                    "is_assignable_to_with_variance",
                    TypeChecker::is_assignable_to_with_variance(&a_eco, &e_eco, h, registry),
                    assignable_with_variance(sa, se, &Judge::new(h, Some(registry))),
                ),
            ];
            for (rule, string_says, ours) in entry_points {
                if string_says != ours {
                    let why = cause(rule != "is_type_compatible", &a.text, &e.text, sa, se, h);
                    // The decision id (`D4`, `D10`, ...): the first word of the cause.
                    let id = why.split(' ').next().unwrap_or(why);
                    note(
                        table,
                        rule,
                        format!("{id} | string={string_says} assignable={ours}"),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
            let kinds = || format!("{}->{}", kind(sa, h), kind(se, h));
            let refinement = TypeChecker::is_return_type_refinement(&a.declared, &e.declared, h);
            let ours = return_refinement(sa, se, &plain);
            if refinement != ours {
                note(
                    table,
                    "is_return_type_refinement",
                    format!("{} | rule={refinement} assignable={ours}", kinds()),
                    production,
                    (&a.text, &e.text),
                );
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
                let rule = TypeChecker::type_args_compatible(se, sa, h);
                let ours = assignable_in(sa, se, &plain, Mode::Lenient);
                if rule != ours {
                    note(
                        table,
                        "type_args_compatible",
                        format!("{} | rule={rule} assignable={ours}", kinds()),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
            if sa.contains_shape() || se.contains_shape() {
                let rule = TypeChecker::shape_assignable(sa, se, h).is_ok();
                let ours = assignable_in(sa, se, &plain, Mode::Lenient);
                if rule != ours {
                    note(
                        table,
                        "shape_assignable",
                        format!("{} | rule={rule} assignable={ours}", kinds()),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
            if let Some(class_name) = rule_class_name(sa) {
                let type_args: &[InferredType] = match sa {
                    InferredType::Known { type_args, .. } => type_args,
                    _ => &[],
                };
                let rule =
                    TypeChecker::known_type_compatible_with_expected(&class_name, type_args, se, h);
                let ours = assignable_in(sa, se, &plain, Mode::Lenient);
                if rule != ours {
                    note(
                        table,
                        "known_type_compatible_with_expected",
                        format!("{} | rule={rule} assignable={ours}", kinds()),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
            if let InferredType::Union { members, .. } = sa {
                let rule = summarize(&TypeChecker::classify_union_arg_compat(members, &e_eco, h));
                let ours = summarize(&classify_union_arg_assignable(members, se, &plain));
                if rule != ours {
                    note(
                        table,
                        "classify_union_arg_compat",
                        format!("{} | rule={rule:?} assignable={ours:?}", kinds()),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
            // Protocol conformance, with the registry: only a protocol expected.
            let (fa, fe) = (&a.full, &e.full);
            if let (
                InferredType::Known { .. },
                InferredType::Known {
                    class_name: protocol,
                    ..
                },
            ) = (fa, fe)
                && TypeChecker::names_protocol(protocol, h, Some(registry))
            {
                let rule = TypeChecker::conforms_structurally(fa, fe, false, h, registry);
                let ours = assignable_in(fa, fe, &full, Mode::Lenient);
                if rule != ours {
                    note(
                        table,
                        "conforms_structurally",
                        format!("{} | rule={rule} assignable={ours}", kind(fa, h)),
                        production,
                        (&a.text, &e.text),
                    );
                }
            }
        }
    }
    pairs += class_object_groups(world, &entries, pass, table);
    pairs += set_operator_groups(world, &entries, pass, table);
    pairs
}

/// The class objects `metatype_assignable_to` is asked about: the BT-6064 set
/// plus the fixture's classes, a protocol literal and two protocol metatypes.
fn class_objects(world: &World) -> Vec<(ClassObjectType<'static>, InferredType)> {
    // Leaked once per call: a handful of short names in a test.
    let leak =
        |s: &str| -> &'static ecow::EcoString { Box::leak(Box::new(ecow::EcoString::from(s))) };
    let mut out = Vec::new();
    let classes = CLASS_OBJECTS
        .iter()
        .copied()
        .chain(["Animal", "Dog", "Stone", "Speaker"])
        .filter(|c| world.hierarchy.has_class(c));
    for class in classes {
        out.push((
            ClassObjectType::Class(leak(class)),
            InferredType::Meta {
                class_name: class.into(),
                provenance: TypeProvenance::Inferred(Span::default()),
            },
        ));
    }
    for protocol in ["Speaker", "Heavy"] {
        out.push((
            ClassObjectType::Protocol(leak(protocol)),
            InferredType::ProtocolMeta {
                protocol_name: protocol.into(),
                provenance: TypeProvenance::Inferred(Span::default()),
            },
        ));
    }
    out
}

/// `metatype_assignable_to` (both towers) against the class-object arm.
fn class_object_groups(world: &World, entries: &[Item], pass: char, table: &mut Table) -> usize {
    let h = &world.hierarchy;
    let full = Judge::new(h, Some(&world.protocols));
    let mut pairs = 0;
    for (value, value_ty) in class_objects(world) {
        for e in entries {
            let text: ecow::EcoString = e.text.as_str().into();
            for (mode, tower) in [
                (
                    Mode::Lenient,
                    TypeChecker::is_type_compatible as fn(&_, &_, &_) -> bool,
                ),
                (Mode::Strict, TypeChecker::is_assignable_to),
            ] {
                pairs += 1;
                let rule = TypeChecker::metatype_assignable_to(
                    value,
                    &text,
                    h,
                    Some(&world.protocols),
                    tower,
                );
                let ours = assignable_in(&value_ty, &e.full, &full, mode);
                if rule != ours {
                    tally(
                        table,
                        format!(
                            "{pass} [metatype_assignable_to {mode:?}] {} -> {} | rule={rule} assignable={ours}",
                            kind(&value_ty, h),
                            kind(&e.full, h)
                        ),
                        e.production,
                        (&value.to_string(), &e.text),
                    );
                }
            }
        }
    }
    pairs
}

/// The `\` and `&` declared types, built structurally the way the resolver
/// builds them, with the fixture's classes and protocols added to the BT-6064
/// set.
fn set_operator_types(world: &World) -> Vec<(String, InferredType)> {
    let h = &world.hierarchy;
    let prov = || TypeProvenance::Inferred(Span::default());
    // A class, or a symbol singleton spelled `#name` (the text boundary).
    let k = |name: &str| match name.strip_prefix('#') {
        Some(symbol) => InferredType::singleton(symbol),
        None => InferredType::known(name),
    };
    let neg = |a: InferredType, b: InferredType| InferredType::difference(&a, &b, prov(), Some(h));
    let inter = |a: InferredType, b: InferredType| {
        InferredType::intersect(&a, &b, prov(), Some(h), Some(&world.protocols))
    };
    let mut out = set_operator_declared(h);
    out.extend([
        ("Animal \\ Dog".to_string(), neg(k("Animal"), k("Dog"))),
        ("Dog & Speaker".to_string(), inter(k("Dog"), k("Speaker"))),
        (
            "Integer & Comparable".to_string(),
            inter(k("Integer"), k("Comparable")),
        ),
        (
            "(Animal \\ Dog) | Nil".to_string(),
            InferredType::union_of(&[neg(k("Animal"), k("Dog")), k("UndefinedObject")]),
        ),
        (
            "Symbol \\ (#slow | #fast)".to_string(),
            neg(
                k("Symbol"),
                InferredType::union_of(&[k("#slow"), k("#fast")]),
            ),
        ),
    ]);
    out
}

/// `set_operator_accepts` and `union_accepts` against the set-operator arm.
fn set_operator_groups(world: &World, entries: &[Item], pass: char, table: &mut Table) -> usize {
    let h = &world.hierarchy;
    let full = Judge::new(h, Some(&world.protocols));
    let mut pairs = 0;
    for (name, declared) in set_operator_types(world) {
        for a in entries.iter().filter(|a| !a.full.contains_shape()) {
            pairs += 1;
            let rule =
                TypeChecker::set_operator_accepts(&a.full, &declared, h, Some(&world.protocols));
            let ours = assignable_in(&a.full, &declared, &full, Mode::Lenient);
            if let Some(rule) = rule
                && rule != ours
            {
                tally(
                    table,
                    format!(
                        "{pass} [set_operator_accepts] {} -> {} | rule={rule} assignable={ours}",
                        kind(&a.full, h),
                        name_kind(&name)
                    ),
                    a.production,
                    (&a.text, &name),
                );
            }
            if let InferredType::Union { members, .. } = &declared
                && let Some(rule) =
                    TypeChecker::union_accepts(&a.full, members, h, Some(&world.protocols))
                && rule != ours
            {
                tally(
                    table,
                    format!(
                        "{pass} [union_accepts] {} -> {} | rule={rule} assignable={ours}",
                        kind(&a.full, h),
                        name_kind(&name)
                    ),
                    a.production,
                    (&a.text, &name),
                );
            }
        }
    }
    pairs
}

/// The set-operator declared types by shape of the type, not by spelling.
fn name_kind(name: &str) -> &'static str {
    if name.starts_with('(') && name.ends_with("| Nil") {
        "negation-or-nil"
    } else if name.contains('&') {
        "intersection"
    } else {
        "negation"
    }
}

/// Group counts pinned: `(group, disagreeing pairs, of which production)`.
const EXPECTED: &[(&str, usize, usize)] = &[
    (
        "A [classify_union_arg_compat] union->class | rule=(0, 0) assignable=(2, 0)",
        108,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->class | rule=(0, 0) assignable=(2, 1)",
        56,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->class | rule=(2, 1) assignable=(0, 0)",
        4,
        1,
    ),
    (
        "A [classify_union_arg_compat] union->generic | rule=(2, 1) assignable=(2, 0)",
        6,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->metatype | rule=(0, 0) assignable=(2, 0)",
        414,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->metatype | rule=(0, 0) assignable=(2, 1)",
        90,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->shape | rule=(0, 0) assignable=(2, 0)",
        440,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->shape | rule=(0, 0) assignable=(2, 1)",
        120,
        0,
    ),
    (
        "A [classify_union_arg_compat] union->union | rule=(0, 0) assignable=(2, 0)",
        124,
        11,
    ),
    (
        "A [classify_union_arg_compat] union->union | rule=(0, 0) assignable=(2, 1)",
        190,
        27,
    ),
    (
        "A [classify_union_arg_compat] union->union | rule=(2, 1) assignable=(0, 0)",
        4,
        1,
    ),
    (
        "A [is_assignable_to] D1 | string=false assignable=true",
        717,
        0,
    ),
    (
        "A [is_assignable_to] D1 | string=true assignable=false",
        1410,
        0,
    ),
    (
        "A [is_assignable_to] D10 | string=false assignable=true",
        661,
        580,
    ),
    (
        "A [is_assignable_to] D2 | string=false assignable=true",
        322,
        12,
    ),
    (
        "A [is_assignable_to] D2 | string=true assignable=false",
        1726,
        257,
    ),
    (
        "A [is_assignable_to] D3 | string=false assignable=true",
        1344,
        1154,
    ),
    (
        "A [is_assignable_to] D3 | string=true assignable=false",
        3,
        3,
    ),
    (
        "A [is_assignable_to] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "A [is_assignable_to] D4 | string=true assignable=false",
        120,
        2,
    ),
    (
        "A [is_assignable_to] D5 | string=false assignable=true",
        4284,
        3707,
    ),
    (
        "A [is_assignable_to] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "A [is_assignable_to] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "A [is_assignable_to] D6 | string=true assignable=false",
        121,
        65,
    ),
    (
        "A [is_assignable_to] D7 | string=false assignable=true",
        48,
        35,
    ),
    (
        "A [is_assignable_to] D7 | string=true assignable=false",
        222,
        164,
    ),
    (
        "A [is_assignable_to] D8 | string=true assignable=false",
        1391,
        962,
    ),
    (
        "A [is_assignable_to] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "A [is_assignable_to_with_variance] D1 | string=false assignable=true",
        717,
        0,
    ),
    (
        "A [is_assignable_to_with_variance] D1 | string=true assignable=false",
        1410,
        0,
    ),
    (
        "A [is_assignable_to_with_variance] D10 | string=false assignable=true",
        661,
        580,
    ),
    (
        "A [is_assignable_to_with_variance] D13 | string=false assignable=true",
        58,
        0,
    ),
    (
        "A [is_assignable_to_with_variance] D13 | string=true assignable=false",
        3,
        0,
    ),
    (
        "A [is_assignable_to_with_variance] D2 | string=false assignable=true",
        320,
        12,
    ),
    (
        "A [is_assignable_to_with_variance] D2 | string=true assignable=false",
        1742,
        257,
    ),
    (
        "A [is_assignable_to_with_variance] D3 | string=false assignable=true",
        1344,
        1154,
    ),
    (
        "A [is_assignable_to_with_variance] D3 | string=true assignable=false",
        3,
        3,
    ),
    (
        "A [is_assignable_to_with_variance] D4 | string=false assignable=true",
        106,
        24,
    ),
    (
        "A [is_assignable_to_with_variance] D4 | string=true assignable=false",
        120,
        2,
    ),
    (
        "A [is_assignable_to_with_variance] D5 | string=false assignable=true",
        4284,
        3707,
    ),
    (
        "A [is_assignable_to_with_variance] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "A [is_assignable_to_with_variance] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "A [is_assignable_to_with_variance] D6 | string=true assignable=false",
        121,
        65,
    ),
    (
        "A [is_assignable_to_with_variance] D7 | string=false assignable=true",
        50,
        35,
    ),
    (
        "A [is_assignable_to_with_variance] D7 | string=true assignable=false",
        221,
        164,
    ),
    (
        "A [is_assignable_to_with_variance] D8 | string=false assignable=true",
        5,
        0,
    ),
    (
        "A [is_assignable_to_with_variance] D8 | string=true assignable=false",
        1376,
        962,
    ),
    (
        "A [is_assignable_to_with_variance] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "A [is_return_type_refinement] class->class | rule=true assignable=false",
        407,
        0,
    ),
    (
        "A [is_return_type_refinement] class->generic | rule=true assignable=false",
        255,
        0,
    ),
    (
        "A [is_return_type_refinement] class->union | rule=true assignable=false",
        101,
        0,
    ),
    (
        "A [is_return_type_refinement] generic->class | rule=false assignable=true",
        85,
        73,
    ),
    (
        "A [is_return_type_refinement] generic->class | rule=true assignable=false",
        255,
        0,
    ),
    (
        "A [is_return_type_refinement] generic->generic | rule=false assignable=true",
        1,
        1,
    ),
    (
        "A [is_return_type_refinement] generic->generic | rule=true assignable=false",
        29,
        23,
    ),
    (
        "A [is_return_type_refinement] generic->union | rule=false assignable=true",
        85,
        73,
    ),
    (
        "A [is_return_type_refinement] generic->union | rule=true assignable=false",
        2,
        0,
    ),
    (
        "A [is_return_type_refinement] singleton->class | rule=true assignable=false",
        6,
        0,
    ),
    (
        "A [is_return_type_refinement] union->class | rule=false assignable=true",
        4,
        1,
    ),
    (
        "A [is_return_type_refinement] union->class | rule=true assignable=false",
        143,
        0,
    ),
    (
        "A [is_return_type_refinement] union->union | rule=false assignable=true",
        4,
        1,
    ),
    (
        "A [is_type_compatible] D1 | string=false assignable=true",
        2,
        0,
    ),
    (
        "A [is_type_compatible] D1 | string=true assignable=false",
        6648,
        0,
    ),
    (
        "A [is_type_compatible] D10 | string=false assignable=true",
        1,
        1,
    ),
    (
        "A [is_type_compatible] D2 | string=true assignable=false",
        6873,
        439,
    ),
    (
        "A [is_type_compatible] D3 | string=false assignable=true",
        14,
        5,
    ),
    (
        "A [is_type_compatible] D3 | string=true assignable=false",
        60,
        40,
    ),
    (
        "A [is_type_compatible] D4 | string=true assignable=false",
        1504,
        0,
    ),
    (
        "A [is_type_compatible] D5 | string=false assignable=true",
        9,
        0,
    ),
    (
        "A [is_type_compatible] D5 | string=true assignable=false",
        1640,
        1238,
    ),
    (
        "A [is_type_compatible] D6 | string=false assignable=true",
        8,
        4,
    ),
    (
        "A [is_type_compatible] D6 | string=true assignable=false",
        239,
        107,
    ),
    (
        "A [is_type_compatible] D7 | string=false assignable=true",
        6,
        2,
    ),
    (
        "A [is_type_compatible] D7 | string=true assignable=false",
        10968,
        7169,
    ),
    (
        "A [is_type_compatible] D8 | string=false assignable=true",
        132,
        120,
    ),
    (
        "A [is_type_compatible] D9 | string=false assignable=true",
        133,
        121,
    ),
    (
        "A [known_type_compatible_with_expected] class->metatype | rule=true assignable=false",
        684,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] class->shape | rule=true assignable=false",
        750,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] class->union | rule=true assignable=false",
        439,
        64,
    ),
    (
        "A [known_type_compatible_with_expected] generic->generic | rule=true assignable=false",
        40,
        21,
    ),
    (
        "A [known_type_compatible_with_expected] generic->metatype | rule=true assignable=false",
        1233,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] generic->shape | rule=true assignable=false",
        1340,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] generic->union | rule=true assignable=false",
        820,
        123,
    ),
    (
        "A [known_type_compatible_with_expected] singleton->metatype | rule=true assignable=false",
        18,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] singleton->shape | rule=true assignable=false",
        20,
        0,
    ),
    (
        "A [known_type_compatible_with_expected] singleton->union | rule=true assignable=false",
        12,
        0,
    ),
    (
        "A [metatype_assignable_to Lenient] metatype -> class | rule=true assignable=false",
        42,
        0,
    ),
    (
        "A [metatype_assignable_to Lenient] metatype -> dynamic | rule=false assignable=true",
        14,
        14,
    ),
    (
        "A [metatype_assignable_to Lenient] metatype -> shape | rule=true assignable=false",
        140,
        0,
    ),
    (
        "A [metatype_assignable_to Lenient] metatype -> union | rule=true assignable=false",
        28,
        0,
    ),
    (
        "A [metatype_assignable_to Strict] metatype -> dynamic | rule=false assignable=true",
        56,
        56,
    ),
    (
        "A [metatype_assignable_to Strict] metatype -> shape | rule=true assignable=false",
        14,
        0,
    ),
    (
        "A [set_operator_accepts] class -> negation | rule=true assignable=false",
        4,
        1,
    ),
    (
        "A [set_operator_accepts] metatype -> intersection | rule=true assignable=false",
        9,
        0,
    ),
    (
        "A [set_operator_accepts] union -> intersection | rule=true assignable=false",
        11,
        9,
    ),
    (
        "A [set_operator_accepts] union -> negation | rule=true assignable=false",
        40,
        35,
    ),
    (
        "A [set_operator_accepts] union -> negation-or-nil | rule=true assignable=false",
        11,
        11,
    ),
    (
        "A [shape_assignable] generic->class | rule=true assignable=false",
        3,
        0,
    ),
    (
        "A [shape_assignable] generic->metatype | rule=true assignable=false",
        9,
        0,
    ),
    (
        "A [shape_assignable] generic->union | rule=true assignable=false",
        5,
        0,
    ),
    (
        "A [shape_assignable] metatype->generic | rule=true assignable=false",
        9,
        0,
    ),
    (
        "A [shape_assignable] metatype->union | rule=true assignable=false",
        18,
        0,
    ),
    (
        "A [shape_assignable] union->class | rule=true assignable=false",
        6,
        0,
    ),
    (
        "A [shape_assignable] union->generic | rule=true assignable=false",
        1,
        0,
    ),
    (
        "A [shape_assignable] union->union | rule=true assignable=false",
        8,
        0,
    ),
    (
        "A [type_args_compatible] generic->generic | rule=true assignable=false",
        40,
        21,
    ),
    (
        "A [union_accepts] union -> negation-or-nil | rule=true assignable=false",
        11,
        11,
    ),
    (
        "B [classify_union_arg_compat] union->class | rule=(2, 1) assignable=(0, 0)",
        4,
        1,
    ),
    (
        "B [classify_union_arg_compat] union->generic | rule=(2, 1) assignable=(2, 0)",
        6,
        0,
    ),
    (
        "B [classify_union_arg_compat] union->metatype | rule=(0, 0) assignable=(2, 0)",
        414,
        0,
    ),
    (
        "B [classify_union_arg_compat] union->metatype | rule=(0, 0) assignable=(2, 1)",
        90,
        0,
    ),
    (
        "B [classify_union_arg_compat] union->shape | rule=(0, 0) assignable=(2, 0)",
        440,
        0,
    ),
    (
        "B [classify_union_arg_compat] union->shape | rule=(0, 0) assignable=(2, 1)",
        120,
        0,
    ),
    (
        "B [classify_union_arg_compat] union->union | rule=(0, 0) assignable=(2, 0)",
        124,
        11,
    ),
    (
        "B [classify_union_arg_compat] union->union | rule=(0, 0) assignable=(2, 1)",
        190,
        27,
    ),
    (
        "B [classify_union_arg_compat] union->union | rule=(2, 1) assignable=(0, 0)",
        4,
        1,
    ),
    (
        "B [is_assignable_to] D1 | string=false assignable=true",
        572,
        0,
    ),
    (
        "B [is_assignable_to] D1 | string=true assignable=false",
        1679,
        0,
    ),
    (
        "B [is_assignable_to] D10 | string=false assignable=true",
        655,
        586,
    ),
    (
        "B [is_assignable_to] D2 | string=false assignable=true",
        269,
        10,
    ),
    (
        "B [is_assignable_to] D2 | string=true assignable=false",
        1694,
        257,
    ),
    (
        "B [is_assignable_to] D5 | string=false assignable=true",
        4250,
        3743,
    ),
    (
        "B [is_assignable_to] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "B [is_assignable_to] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "B [is_assignable_to] D6 | string=true assignable=false",
        109,
        65,
    ),
    (
        "B [is_assignable_to] D7 | string=false assignable=true",
        48,
        35,
    ),
    (
        "B [is_assignable_to] D7 | string=true assignable=false",
        222,
        164,
    ),
    (
        "B [is_assignable_to] D8 | string=true assignable=false",
        1241,
        967,
    ),
    (
        "B [is_assignable_to] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "B [is_assignable_to_with_variance] D1 | string=false assignable=true",
        572,
        0,
    ),
    (
        "B [is_assignable_to_with_variance] D1 | string=true assignable=false",
        1679,
        0,
    ),
    (
        "B [is_assignable_to_with_variance] D10 | string=false assignable=true",
        655,
        586,
    ),
    (
        "B [is_assignable_to_with_variance] D13 | string=false assignable=true",
        49,
        0,
    ),
    (
        "B [is_assignable_to_with_variance] D13 | string=true assignable=false",
        3,
        0,
    ),
    (
        "B [is_assignable_to_with_variance] D2 | string=false assignable=true",
        267,
        10,
    ),
    (
        "B [is_assignable_to_with_variance] D2 | string=true assignable=false",
        1710,
        257,
    ),
    (
        "B [is_assignable_to_with_variance] D5 | string=false assignable=true",
        4250,
        3743,
    ),
    (
        "B [is_assignable_to_with_variance] D5 | string=true assignable=false",
        22,
        20,
    ),
    (
        "B [is_assignable_to_with_variance] D6 | string=false assignable=true",
        4,
        2,
    ),
    (
        "B [is_assignable_to_with_variance] D6 | string=true assignable=false",
        109,
        65,
    ),
    (
        "B [is_assignable_to_with_variance] D7 | string=false assignable=true",
        50,
        35,
    ),
    (
        "B [is_assignable_to_with_variance] D7 | string=true assignable=false",
        221,
        164,
    ),
    (
        "B [is_assignable_to_with_variance] D8 | string=false assignable=true",
        5,
        0,
    ),
    (
        "B [is_assignable_to_with_variance] D8 | string=true assignable=false",
        1229,
        967,
    ),
    (
        "B [is_assignable_to_with_variance] D9 | string=false assignable=true",
        5,
        5,
    ),
    (
        "B [is_return_type_refinement] generic->class | rule=false assignable=true",
        85,
        73,
    ),
    (
        "B [is_return_type_refinement] generic->generic | rule=false assignable=true",
        1,
        1,
    ),
    (
        "B [is_return_type_refinement] generic->generic | rule=true assignable=false",
        29,
        23,
    ),
    (
        "B [is_return_type_refinement] generic->union | rule=false assignable=true",
        85,
        73,
    ),
    (
        "B [is_return_type_refinement] generic->union | rule=true assignable=false",
        2,
        0,
    ),
    (
        "B [is_return_type_refinement] union->class | rule=false assignable=true",
        4,
        1,
    ),
    (
        "B [is_return_type_refinement] union->union | rule=false assignable=true",
        4,
        1,
    ),
    (
        "B [is_type_compatible] D1 | string=false assignable=true",
        2,
        0,
    ),
    (
        "B [is_type_compatible] D1 | string=true assignable=false",
        6542,
        0,
    ),
    (
        "B [is_type_compatible] D10 | string=false assignable=true",
        1,
        1,
    ),
    (
        "B [is_type_compatible] D2 | string=true assignable=false",
        6762,
        439,
    ),
    (
        "B [is_type_compatible] D5 | string=false assignable=true",
        12,
        0,
    ),
    (
        "B [is_type_compatible] D5 | string=true assignable=false",
        1636,
        1244,
    ),
    (
        "B [is_type_compatible] D6 | string=false assignable=true",
        8,
        4,
    ),
    (
        "B [is_type_compatible] D6 | string=true assignable=false",
        239,
        107,
    ),
    (
        "B [is_type_compatible] D7 | string=false assignable=true",
        6,
        2,
    ),
    (
        "B [is_type_compatible] D7 | string=true assignable=false",
        10925,
        7203,
    ),
    (
        "B [is_type_compatible] D8 | string=false assignable=true",
        133,
        121,
    ),
    (
        "B [is_type_compatible] D9 | string=false assignable=true",
        134,
        122,
    ),
    (
        "B [known_type_compatible_with_expected] class->metatype | rule=true assignable=false",
        648,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] class->shape | rule=true assignable=false",
        710,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] class->union | rule=true assignable=false",
        425,
        64,
    ),
    (
        "B [known_type_compatible_with_expected] generic->generic | rule=true assignable=false",
        40,
        21,
    ),
    (
        "B [known_type_compatible_with_expected] generic->metatype | rule=true assignable=false",
        1233,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] generic->shape | rule=true assignable=false",
        1340,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] generic->union | rule=true assignable=false",
        820,
        123,
    ),
    (
        "B [known_type_compatible_with_expected] singleton->metatype | rule=true assignable=false",
        18,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] singleton->shape | rule=true assignable=false",
        20,
        0,
    ),
    (
        "B [known_type_compatible_with_expected] singleton->union | rule=true assignable=false",
        12,
        0,
    ),
    (
        "B [metatype_assignable_to Lenient] metatype -> shape | rule=true assignable=false",
        140,
        0,
    ),
    (
        "B [metatype_assignable_to Lenient] metatype -> union | rule=true assignable=false",
        28,
        0,
    ),
    (
        "B [metatype_assignable_to Strict] metatype -> dynamic | rule=false assignable=true",
        14,
        14,
    ),
    (
        "B [metatype_assignable_to Strict] metatype -> shape | rule=true assignable=false",
        28,
        0,
    ),
    (
        "B [set_operator_accepts] class -> negation | rule=true assignable=false",
        4,
        1,
    ),
    (
        "B [set_operator_accepts] metatype -> intersection | rule=true assignable=false",
        9,
        0,
    ),
    (
        "B [set_operator_accepts] union -> intersection | rule=true assignable=false",
        11,
        9,
    ),
    (
        "B [set_operator_accepts] union -> negation | rule=true assignable=false",
        40,
        35,
    ),
    (
        "B [set_operator_accepts] union -> negation-or-nil | rule=true assignable=false",
        11,
        11,
    ),
    (
        "B [shape_assignable] generic->class | rule=true assignable=false",
        3,
        0,
    ),
    (
        "B [shape_assignable] generic->metatype | rule=true assignable=false",
        9,
        0,
    ),
    (
        "B [shape_assignable] generic->union | rule=true assignable=false",
        5,
        0,
    ),
    (
        "B [shape_assignable] metatype->generic | rule=true assignable=false",
        9,
        0,
    ),
    (
        "B [shape_assignable] metatype->union | rule=true assignable=false",
        18,
        0,
    ),
    (
        "B [shape_assignable] union->class | rule=true assignable=false",
        6,
        0,
    ),
    (
        "B [shape_assignable] union->generic | rule=true assignable=false",
        1,
        0,
    ),
    (
        "B [shape_assignable] union->union | rule=true assignable=false",
        8,
        0,
    ),
    (
        "B [type_args_compatible] generic->generic | rule=true assignable=false",
        40,
        21,
    ),
    (
        "B [union_accepts] union -> negation-or-nil | rule=true assignable=false",
        11,
        11,
    ),
];

#[test]
fn bt6313_string_rules_vs_assignable_group_counts() {
    let world = world();
    let mut table = Table::new();
    let mut pairs = 0;
    for pass in ['A', 'B'] {
        pairs += rule_groups(&world, pass, &mut table);
    }
    if std::env::var_os("BT6313_PRINT").is_some() {
        println!("pairs: {pairs}\n{}", render_with_examples(&table));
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
fn assignable_vs_the_reference_arms() {
    // The BT-6064 reference had an arm for a class object and for a set
    // operator, written from the type-theoretic meaning. Count where the
    // promoted arms differ from it.
    let world = world();
    let h = &world.hierarchy;
    let plain = Judge::new(h, None);
    let entries = items(&world, false);
    let types: Vec<InferredType> = entries.iter().map(|e| to_structured(&e.text, h)).collect();
    let mut class_object = Table::new();
    for class in CLASS_OBJECTS.iter().filter(|c| h.has_class(c)) {
        let value = InferredType::Meta {
            class_name: (*class).into(),
            provenance: TypeProvenance::Inferred(Span::default()),
        };
        for (e, text) in types.iter().zip(&entries) {
            let ours = assignable_in(&value, e, &plain, Mode::Lenient);
            let reference = ref_class_object(class, e, h);
            if ours != reference {
                tally(
                    &mut class_object,
                    format!("{} | assignable={ours} reference={reference}", kind(e, h)),
                    text.production,
                    (&format!("{class} class"), &text.text),
                );
            }
        }
    }
    let mut set_operator = Table::new();
    for (name, declared) in set_operator_declared(h) {
        for (a, text) in types.iter().zip(&entries) {
            if has_arm_type(a) {
                continue;
            }
            let ours = assignable_in(a, &declared, &plain, Mode::Lenient);
            let reference = ref_set_operator(a, &declared, h);
            if ours != reference {
                tally(
                    &mut set_operator,
                    format!("{} | assignable={ours} reference={reference}", kind(a, h)),
                    text.production,
                    (&text.text, &name),
                );
            }
        }
    }
    let rendered = format!(
        "class objects:\n{}set operators:\n{}",
        render(&class_object),
        render(&set_operator)
    );
    if std::env::var_os("BT6313_PRINT").is_some() {
        println!("{}", {
            let mut r = String::new();
            for (title, t) in [
                ("class objects", &class_object),
                ("set operators", &set_operator),
            ] {
                let _ = writeln!(r, "{title}:\n{}", render_with_examples(t));
            }
            r
        });
    }
    assert_eq!(rendered, EXPECTED_VS_REFERENCE_ARMS, "{rendered}");
}

/// Where the promoted arms differ from the BT-6064 reference's own class-object
/// and set-operator arms: none for a class object; for a set operator a class
/// against a protocol the reference called disjoint (a protocol is structural,
/// never provably disjoint) and the union actual, which is D7 (every member must fit): the reference let a
/// union with one gradual member fit as a whole (`Behaviour | T` into
/// `Symbol \ #north`), and mis-judged a union against a union declared type
/// (`#ok | Nil` into `(Symbol \ #north) | Nil`).
const EXPECTED_VS_REFERENCE_ARMS: &str = "class objects:\nset operators:\n    (\"class | assignable=false reference=true\", 3, 0),\n    (\"union | assignable=false reference=true\", 26, 23),\n    (\"union | assignable=true reference=false\", 1, 0),\n";

#[test]
fn the_fixture_world_is_what_the_tests_assume() {
    let world = world();
    let r = &world.protocols;
    let h = &world.hierarchy;
    assert!(r.check_conformance("Dog", "Speaker", h).is_ok());
    assert!(r.check_conformance("Animal", "Speaker", h).is_ok());
    assert!(r.check_conformance("Stone", "Weighable", h).is_ok());
    assert!(r.check_conformance("Stone", "Speaker", h).is_err());
    assert!(r.check_conformance("Stone", "Heavy", h).is_err());
    assert!(h.is_subclass_of("Dog", "Animal"));
    assert!(!h.is_subclass_of("Stone", "Animal"));
    assert!(world.aliases.has_alias("Pace"));
}
