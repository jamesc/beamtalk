// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6064: differential test — the string compatibility rules versus a
//! structured reference, on every (actual, expected) pair of a type universe.
//!
//! Report-only and `#[ignore]`d: it changes no checker behaviour and asserts
//! nothing about disagreements; it *lists* them, grouped by cause, so the
//! owner can decide each group (see
//! `docs/development/type-compatibility-structured-spec.md`, § 4).
//!
//! Run:
//!
//! ```text
//! cargo test -p beamtalk-core --lib bt6064 -- --ignored --nocapture
//! ```
//!
//! # The universe
//!
//! Every distinct type text drawn from
//! - the builtin hierarchy (every method return/param type, every state field
//!   type of every stdlib class),
//! - every annotation in the `.bt` corpus (`stdlib/src`, `examples/`; the
//!   shared `corpus_test_support` walker),
//! - every type-shaped string literal in the type-checker and semantic-analysis
//!   Rust tests (so the cases the existing tests pin are included), and
//! - a hand-written seed list of the shapes past bugs came from.
//!
//! # The two sides
//!
//! * **String rules** — [`TypeChecker::is_type_compatible`],
//!   [`TypeChecker::is_assignable_to`] and
//!   [`TypeChecker::is_assignable_to_with_variance`], called with the text,
//!   exactly as the production call sites call them.
//! * **Structured reference** — [`ref_assignable`], below: the same documented
//!   rules written once over [`InferredType`], with the text parsed once at the
//!   boundary ([`DeclaredType::parse`] then `resolve_declared_type_in`). It is
//!   independent of the string code on purpose: `shape_assignable` falls back to
//!   `is_type_compatible` for class-vs-class pairs, so today there is *no*
//!   structured answer to compare against. Where the reference and the string
//!   rules agree the reference is a faithful port; where they disagree the
//!   disagreement is the finding.
//!
//! The prototype adapter used by the cost measurement (`bt6064_cost`) lives
//! here too: it routes `is_type_compatible` through parse-at-boundary + the
//! reference via a thread-local hook that is **not** committed to the checker
//! (see the spec § 6).

// A report-only dev tool: the reference spells each rule out arm by arm so it
// reads against the spec, and the timing arithmetic is on small counts.
#![allow(
    clippy::cast_precision_loss,
    clippy::match_same_arms,
    clippy::too_many_lines,
    clippy::unnested_or_patterns
)]

use std::collections::{BTreeMap, BTreeSet};
use std::time::Instant;

use super::common::*;
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::corpus_test_support::{
    corpus_files, corpus_present, read_corpus_file, repo_root,
};
use crate::source_analysis::{lex_with_eof, parse};

// ── the structured reference ────────────────────────────────────────────────

/// Mode of the reference: `lenient` mirrors `is_type_compatible` (a class
/// unknown to the hierarchy is waved through); strict mirrors
/// `is_assignable_to` (no unknown-class escape).
fn ref_assignable(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
    lenient: bool,
) -> bool {
    use InferredType::{Dynamic, Intersection, Known, Meta, Negation, Never, ProtocolMeta, Union};
    match (actual, expected) {
        (Dynamic(_), _) | (_, Dynamic(_)) | (Never, _) => true,
        (_, Never) => false,
        (Union { members, .. }, _) => members
            .iter()
            .all(|m| ref_assignable(m, expected, h, lenient)),
        (_, Union { members, .. }) => members
            .iter()
            .any(|m| ref_assignable(actual, m, h, lenient)),
        _ if actual.contains_shape() || expected.contains_shape() => {
            TypeChecker::shape_assignable(actual, expected, h).is_ok()
        }
        (Negation { .. } | Intersection { .. }, _) | (_, Negation { .. } | Intersection { .. }) => {
            true // judged by `set_operator_accepts`, not by name rules
        }
        (ProtocolMeta { .. }, _) | (_, ProtocolMeta { .. }) => true,
        (
            Meta {
                class_name: a_cls, ..
            },
            Meta {
                class_name: e_cls, ..
            },
        ) => ref_assignable(
            &InferredType::known(a_cls.clone()),
            &InferredType::known(e_cls.clone()),
            h,
            lenient,
        ),
        // A class object is an instance of the metaclass tower.
        (Meta { .. }, Known { class_name, .. }) => {
            is_type_var_placeholder(class_name, h) || h.is_subclass_of("Class", class_name)
        }
        (Known { .. }, Meta { .. }) => false,
        (
            Known {
                class_name: a_name,
                type_args: a_args,
                ..
            },
            Known {
                class_name: e_name,
                type_args: e_args,
                ..
            },
        ) => ref_known(a_name, a_args, e_name, e_args, h, lenient),
        // Unreachable: the shape guard above took every pair with a shape.
        (InferredType::Shape { .. }, _) | (_, InferredType::Shape { .. }) => false,
    }
}

fn is_singleton(name: &str) -> bool {
    name.starts_with('#') && !name.starts_with("#{")
}

fn ref_known(
    a: &str,
    a_args: &[InferredType],
    e: &str,
    e_args: &[InferredType],
    h: &ClassHierarchy,
    lenient: bool,
) -> bool {
    if is_type_var_placeholder(a, h) || is_type_var_placeholder(e, h) {
        return true;
    }
    if a == e && is_singleton(a) {
        return true;
    }
    if is_singleton(e) {
        return false; // `Symbol` is not assignable to `#ok`
    }
    if is_singleton(a) {
        // a singleton is a `Symbol`
        return ref_known("Symbol", &[], e, e_args, h, lenient);
    }
    if a == e {
        return ref_args(a, a_args, e_args, h);
    }
    if e == "Class" && h.has_class(a) && lenient {
        return true;
    }
    if !h.has_class(a) || !h.has_class(e) {
        return lenient;
    }
    h.is_subclass_of(a, e)
}

fn ref_args(
    base: &str,
    a_args: &[InferredType],
    e_args: &[InferredType],
    h: &ClassHierarchy,
) -> bool {
    let tuple = base == "Tuple";
    if tuple && !a_args.is_empty() && !e_args.is_empty() && a_args.len() != e_args.len() {
        return false;
    }
    if a_args.is_empty() || e_args.is_empty() || a_args.len() != e_args.len() {
        return true; // a bare side is gradual
    }
    a_args
        .iter()
        .zip(e_args)
        .all(|(a, e)| ref_assignable(a, e, h, true))
}

/// The variance-aware variant (`is_assignable_to_with_variance`): a covariant
/// class compares its arguments covariantly; anything else is `ref_assignable`
/// strict. Protocol-typed arguments are not modelled (the registry is empty).
fn ref_variance(actual: &InferredType, expected: &InferredType, h: &ClassHierarchy) -> bool {
    if let (
        InferredType::Known {
            class_name: a,
            type_args: a_args,
            ..
        },
        InferredType::Known {
            class_name: e,
            type_args: e_args,
            ..
        },
    ) = (actual, expected)
        && a == e
        && !a_args.is_empty()
        && !e_args.is_empty()
        && h.is_covariant_class(e)
    {
        if a == "Tuple" && a_args.len() != e_args.len() {
            return false;
        }
        return a_args
            .iter()
            .zip(e_args)
            .all(|(x, y)| ref_assignable(x, y, h, true));
    }
    ref_assignable(actual, expected, h, false)
}

fn to_structured(text: &str, h: &ClassHierarchy) -> InferredType {
    resolve_declared_type_in_test(&DeclaredType::parse(text), h)
}

fn resolve_declared_type_in_test(dt: &DeclaredType, h: &ClassHierarchy) -> InferredType {
    type_resolver::resolve_declared_type_in(
        dt,
        &type_resolver::SubstitutionMap::new(),
        None,
        None,
        TypeStringContext::Declared,
        Some(h),
    )
}

// ── the universe ────────────────────────────────────────────────────────────

fn annotation_text(ann: &TypeAnnotation) -> String {
    DeclaredType::from(ann).to_string()
}

fn collect_module_types(module: &Module, out: &mut BTreeSet<String>) {
    for class in &module.classes {
        for s in &class.state {
            if let Some(a) = &s.type_annotation {
                out.insert(annotation_text(a));
            }
        }
        for m in class.methods.iter().chain(&class.class_methods) {
            if let Some(a) = &m.return_type {
                out.insert(annotation_text(a));
            }
            for p in &m.parameters {
                if let Some(a) = &p.type_annotation {
                    out.insert(annotation_text(a));
                }
            }
        }
    }
}

fn collect_builtin_types(h: &ClassHierarchy, out: &mut BTreeSet<String>) {
    for (_, ci) in h.iter_classes() {
        for m in ci.methods.iter().chain(&ci.class_methods) {
            if let Some(r) = &m.return_type {
                out.insert(r.to_string());
            }
            for p in m.param_types.iter().flatten() {
                out.insert(p.to_string());
            }
        }
        for t in ci.state_types.values() {
            out.insert(t.to_string());
        }
    }
}

/// Every double-quoted Rust string literal in `text` (regular and raw).
fn string_literals(text: &str) -> Vec<String> {
    let bytes: Vec<char> = text.chars().collect();
    let mut out = Vec::new();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == '"' {
            let mut j = i + 1;
            let mut s = String::new();
            while j < bytes.len() && bytes[j] != '"' {
                if bytes[j] == '\\' && j + 1 < bytes.len() {
                    s.push(bytes[j + 1]);
                    j += 2;
                } else {
                    s.push(bytes[j]);
                    j += 1;
                }
            }
            out.push(s);
            i = j + 1;
        } else {
            i += 1;
        }
    }
    out
}

fn looks_like_type(s: &str, h: &ClassHierarchy) -> bool {
    let ok_chars = s
        .chars()
        .all(|c| c.is_ascii_alphanumeric() || " _|(),#{}=>?:".contains(c));
    let first = s.chars().next();
    if !ok_chars
        || DeclaredType::parse(s).to_string() != s
        || s.len() > 70
        || !first.is_some_and(|c| c.is_ascii_uppercase() || c == '#')
        || s.matches('(').count() != s.matches(')').count()
        || s.matches('{').count() != s.matches('}').count()
    {
        return false;
    }
    // Prose and pattern text pass the character test; the grammar's own
    // separators are the only places a space may sit.
    let stripped = s.replace(" | ", "").replace(", ", "").replace(" => ", "");
    if stripped.contains(' ') || (s.contains("#{") && !s.contains("=>") && !s.contains("#{}")) {
        return false;
    }
    // Every capitalised identifier must be a real class, a type variable or a
    // keyword: arbitrary capitalised words (and classes a test defines for
    // itself) are not types the builtin hierarchy can judge.
    s.split(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
        .filter(|w| w.chars().next().is_some_and(|c| c.is_ascii_uppercase()))
        .all(|w| {
            h.has_class(w)
                || (w.len() <= 2 && w.chars().all(|c| c.is_ascii_uppercase()))
                || matches!(w, "Self" | "Dynamic" | "Never" | "Nil")
        })
}

fn collect_test_literals(h: &ClassHierarchy, out: &mut BTreeSet<String>) {
    let root = repo_root().join("crates/beamtalk-core/src/semantic_analysis");
    for dir in [root.join("type_checker/tests"), root.join("tests")] {
        let Ok(entries) = std::fs::read_dir(dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.extension().is_some_and(|e| e == "rs")
                && path
                    .file_name()
                    .is_some_and(|n| n != "bt6064_compat_differential.rs")
            {
                let text = std::fs::read_to_string(&path).unwrap_or_default();
                for lit in string_literals(&text) {
                    let lit = lit.trim().to_string();
                    if looks_like_type(&lit, h) {
                        out.insert(lit);
                    }
                }
            }
        }
    }
}

/// The shapes the past bugs came from (BT-4042, BT-4220, BT-4175, ADR 0147…).
const SEEDS: &[&str] = &[
    "Nil",
    "nil",
    "UndefinedObject",
    "Integer | Nil",
    "Nil | Integer",
    "Array(Integer | String) | Nil",
    "Array(Integer | String)",
    "Array(Integer)",
    "Array(String)",
    "Array(Array(Integer))",
    "Array(Array(String))",
    "Array",
    "Tuple(Integer, String)",
    "Tuple(Integer, String, Symbol)",
    "Tuple",
    "#ok",
    "#error",
    "#ok | #error",
    "#ok | Nil",
    "Symbol",
    "Symbol | Nil",
    "Result(Integer, Error)",
    "Result(String, Error)",
    "Result(Integer, Error) | Nil",
    "Result(String, Error) | Nil",
    "#{#x => Integer}",
    "#{#x => Integer, #y => String}",
    "#{#x => Integer | Nil}",
    "#{#x => Integer} | Nil",
    "Dictionary(Symbol, Integer)",
    "Dictionary",
    "T",
    "E",
    "K",
    "V",
    "T | Nil",
    "List(T)",
    "List(E)",
    "Block(T, R)",
    "Block(Integer, String)",
    "Block",
    "Dynamic",
    "Never",
    "Self",
    "Self class",
    "Integer class",
    "Number class",
    "Object class",
    "Class",
    "Behaviour",
    "Integer | String",
    "String | Integer",
    "Integer | String | Nil",
    "Number",
    "Object",
    "Printable",
    "Comparable",
    "True",
    "False",
    "Boolean",
    "true",
    "false",
    "Integer  |  String",
];

/// Origin bits of a type text.
const FROM_BUILTIN: u8 = 1;
const FROM_CORPUS: u8 = 2;
const FROM_TESTS: u8 = 4;
const FROM_SEEDS: u8 = 8;
/// A type text a real program can hand the checker.
const PRODUCTION: u8 = FROM_BUILTIN | FROM_CORPUS;

fn universe(h: &ClassHierarchy) -> Vec<(String, u8)> {
    let mut by_text: BTreeMap<String, u8> = BTreeMap::new();
    let mut add = |set: BTreeSet<String>, bit: u8| {
        for t in set {
            *by_text.entry(t).or_default() |= bit;
        }
    };
    add(SEEDS.iter().map(ToString::to_string).collect(), FROM_SEEDS);
    let mut builtin = BTreeSet::new();
    collect_builtin_types(h, &mut builtin);
    add(builtin, FROM_BUILTIN);
    let mut tests = BTreeSet::new();
    collect_test_literals(h, &mut tests);
    add(tests, FROM_TESTS);
    if corpus_present() {
        let mut corpus = BTreeSet::new();
        for path in corpus_files() {
            let tokens = lex_with_eof(&read_corpus_file(&path));
            let (module, _) = parse(tokens);
            collect_module_types(&module, &mut corpus);
        }
        add(corpus, FROM_CORPUS);
    }
    // `\` and `&` types: `DeclaredType::parse` reads neither, so such a text is
    // not a boundary input the structured side can take (reported in the spec,
    // left out of the pairs). `#(...)` is an array literal, not a type.
    let unparseable = by_text
        .keys()
        .filter(|t| t.contains('\\') || t.contains('&'))
        .count();
    println!(
        "texts with `\\` or `&` (not readable by DeclaredType::parse, left out): {unparseable}"
    );
    by_text
        .into_iter()
        .filter(|(t, _)| {
            !t.contains('\\') && !t.contains('&') && !t.is_empty() && !t.starts_with("#(")
        })
        .collect()
}

// ── feature tags (the grouping key) ─────────────────────────────────────────

fn features(text: &str, ty: &InferredType, h: &ClassHierarchy) -> String {
    let mut tags = Vec::new();
    let top = crate::semantic_analysis::string_utils::union_members(text).len() > 1;
    match ty {
        InferredType::Union { .. } => tags.push("union"),
        InferredType::Dynamic(_) => tags.push("dynamic"),
        InferredType::Never => tags.push("never"),
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => tags.push("metatype"),
        InferredType::Shape { .. } => tags.push("shape"),
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => {
            if is_singleton(class_name) {
                tags.push("singleton");
            } else if is_type_var_placeholder(class_name, h) {
                tags.push("typevar");
            } else if h.is_protocol_class(class_name) {
                tags.push("protocol");
            } else if !h.has_class(class_name) {
                tags.push("unknown-class");
            } else if matches!(class_name.as_str(), "UndefinedObject") {
                tags.push("nil");
            } else if class_name == "Class" {
                tags.push("Class");
            } else if type_args.is_empty() {
                tags.push("class");
            }
            if !type_args.is_empty() {
                tags.push("generic");
            }
        }
        _ => tags.push("other"),
    }
    if top && !tags.contains(&"union") {
        tags.push("union-text-not-union-type"); // normalisation collapsed it
    }
    if !top && matches!(ty, InferredType::Union { .. }) {
        tags.push("union-type-not-union-text");
    }
    if matches!(ty, InferredType::Union { members, .. } if members.iter().any(|m| matches!(m, InferredType::Known{class_name,..} if class_name=="UndefinedObject")))
    {
        tags.push("has-nil");
    }
    tags.join("+")
}

/// The cause bucket of one disagreeing pair: the first rule below that
/// applies. Ordered from "callers never send this pair to the string rule"
/// (shapes, metatypes) through the representation-borne causes to a plain pair.
/// Each bucket is one decision for the owner (spec § 4).
fn cause(
    a: &str,
    e: &str,
    at: &InferredType,
    et: &InferredType,
    h: &ClassHierarchy,
) -> &'static str {
    let any_member = |t: &InferredType, f: &dyn Fn(&InferredType) -> bool| match t {
        InferredType::Union { members, .. } => members.iter().any(f),
        _ => f(t),
    };
    let shape = |t: &InferredType| t.contains_shape();
    let meta = |t: &InferredType| {
        matches!(
            t,
            InferredType::Meta { .. } | InferredType::ProtocolMeta { .. }
        )
    };
    if any_member(at, &shape) || any_member(et, &shape) {
        return "D1 map shape (string rule knows no `#{...}` class; callers route to shape_assignable)";
    }
    if any_member(at, &meta) || any_member(et, &meta) {
        return "D2 metatype `X class` (string rule sees an unknown class; callers route to metatype_assignable_to)";
    }
    let word = |t: &str, w: &str| {
        t.split(|c: char| !c.is_ascii_alphanumeric())
            .any(|x| x == w)
    };
    if word(a, "Self") || word(e, "Self") {
        return "D3 `Self` (resolves to Dynamic at the boundary; the string is an unknown class)";
    }
    if ["nil", "true", "false"]
        .iter()
        .any(|k| word(a, k) || word(e, k))
    {
        return "D4 lowercase keyword `nil`/`true`/`false` (only `Nil` is aliased by the string rule)";
    }
    let tv = |t: &InferredType| matches!(t, InferredType::Known { class_name, .. } if is_type_var_placeholder(class_name, h));
    if any_member(at, &tv) || any_member(et, &tv) {
        return "D5 type variable (string: unknown class; strict rule has no escape for it)";
    }
    let nested_union = |t: &str| {
        let mut depth = 0;
        t.chars().any(|c| match c {
            '(' => {
                depth += 1;
                false
            }
            ')' => {
                depth -= 1;
                false
            }
            '|' => depth > 0,
            _ => false,
        })
    };
    if nested_union(a) || nested_union(e) {
        return "D6 union inside a type argument (string slot-compare takes the union as one unknown name)";
    }
    if matches!(at, InferredType::Union { .. }) {
        return "D7 union on the actual side (string is_type_compatible does not split it)";
    }
    if matches!(et, InferredType::Union { .. }) {
        return "D8 union on the expected side (is_assignable_to's union arm falls back to the lenient rule)";
    }
    if e == "Class" || word(e, "Class") {
        return "D9 `Class` shortcut (tests `has_class` on the unstripped text, so `Array(Integer)` misses it)";
    }
    if matches!(at, InferredType::Dynamic(_) | InferredType::Never)
        || matches!(et, InferredType::Dynamic(_) | InferredType::Never)
    {
        return "D10 Dynamic/Never";
    }
    let single = |t: &InferredType| matches!(t, InferredType::Known { class_name, .. } if is_singleton(class_name));
    if single(at) || single(et) {
        return "D11 singleton";
    }
    let generic = |t: &InferredType| matches!(t, InferredType::Known { type_args, .. } if !type_args.is_empty());
    if generic(at) || generic(et) {
        return "D12 generic arguments";
    }
    "D13 plain class pair"
}

// ── the differential ────────────────────────────────────────────────────────

#[derive(Default)]
struct Group {
    count: usize,
    production: usize,
    production_example: Option<(String, String)>,
    example: Option<(String, String)>,
    sample: Vec<(String, String)>,
}

fn record(groups: &mut BTreeMap<String, Group>, key: String, a: &str, e: &str, production: bool) {
    let g = groups.entry(key).or_default();
    g.count += 1;
    if production {
        g.production += 1;
        let better = g
            .production_example
            .as_ref()
            .is_none_or(|(x, y)| x.len() + y.len() > a.len() + e.len());
        if better {
            g.production_example = Some((a.to_string(), e.to_string()));
        }
    }
    let better = g
        .example
        .as_ref()
        .is_none_or(|(x, y)| x.len() + y.len() > a.len() + e.len());
    if better {
        g.example = Some((a.to_string(), e.to_string()));
    }
    if g.sample.len() < 5 {
        g.sample.push((a.to_string(), e.to_string()));
    }
}

#[test]
#[ignore = "BT-6064 report-only differential; run with --ignored --nocapture"]
fn bt6064_string_vs_structured_differential() {
    let h = ClassHierarchy::with_builtins();
    let universe = universe(&h);
    let origins: Vec<u8> = universe.iter().map(|(_, o)| *o).collect();
    let (texts, origins): (Vec<String>, Vec<u8>) = universe
        .into_iter()
        .map(|(t, _)| t)
        .zip(origins)
        .filter(|(t, _)| !t.starts_with("#{") || to_structured(t, &h).contains_shape())
        .unzip();
    let cap: usize = std::env::var("BT6064_MAX_TYPES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(usize::MAX);
    let texts: Vec<String> = texts.into_iter().take(cap).collect();
    let structured: Vec<InferredType> = texts.iter().map(|t| to_structured(t, &h)).collect();
    let feats: Vec<String> = texts
        .iter()
        .zip(&structured)
        .map(|(t, s)| features(t, s, &h))
        .collect();
    let registry = ProtocolRegistry::new();

    let mut pairs = 0usize;
    let mut modes: BTreeMap<&str, (usize, BTreeMap<String, Group>)> = BTreeMap::new();
    let started = Instant::now();
    for (i, a) in texts.iter().enumerate() {
        let a_eco: ecow::EcoString = a.as_str().into();
        for (j, e) in texts.iter().enumerate() {
            pairs += 1;
            let e_eco: ecow::EcoString = e.as_str().into();
            let results = [
                (
                    "is_type_compatible",
                    TypeChecker::is_type_compatible(&a_eco, &e_eco, &h),
                    ref_assignable(&structured[i], &structured[j], &h, true),
                ),
                (
                    "is_assignable_to",
                    TypeChecker::is_assignable_to(&a_eco, &e_eco, &h),
                    ref_assignable(&structured[i], &structured[j], &h, false),
                ),
                (
                    "is_assignable_to_with_variance",
                    TypeChecker::is_assignable_to_with_variance(&a_eco, &e_eco, &h, &registry),
                    ref_variance(&structured[i], &structured[j], &h),
                ),
            ];
            for (mode, string_says, structured_says) in results {
                let entry = modes.entry(mode).or_default();
                if string_says != structured_says {
                    entry.0 += 1;
                    let key = format!(
                        "[{mode}] {} | string={} structured={}",
                        cause(a, e, &structured[i], &structured[j], &h),
                        string_says,
                        structured_says
                    );
                    let _ = (&feats[i], &feats[j]);
                    record(
                        &mut entry.1,
                        key,
                        a,
                        e,
                        origins[i] & PRODUCTION != 0 && origins[j] & PRODUCTION != 0,
                    );
                }
            }
        }
    }

    println!("\n=== BT-6064 differential ===");
    println!("types in the universe: {}", texts.len());
    for (name, bit) in [
        ("builtin hierarchy", FROM_BUILTIN),
        ("`.bt` corpus", FROM_CORPUS),
        ("test literals", FROM_TESTS),
        ("seeds", FROM_SEEDS),
    ] {
        println!(
            "  from {name}: {}",
            origins.iter().filter(|o| *o & bit != 0).count()
        );
    }
    println!("pairs per mode: {pairs}  ({:?})", started.elapsed());
    for (mode, (total, groups)) in &modes {
        println!(
            "\n--- {mode}: {total} disagreeing pairs in {} groups ---",
            groups.len()
        );
        let mut sorted: Vec<_> = groups.iter().collect();
        sorted.sort_by_key(|(_, g)| std::cmp::Reverse(g.count));
        for (key, g) in sorted {
            let (a, e) = g.example.clone().unwrap_or_default();
            println!(
                "{:>7} (production {:>6})  {key}\n         e.g. `{a}` → `{e}`",
                g.count, g.production
            );
            if let Some((pa, pe)) = &g.production_example {
                println!("         production e.g. `{pa}` → `{pe}`");
            }
            for (sa, se) in g.sample.iter().take(3) {
                println!("                `{sa}` → `{se}`");
            }
        }
    }
    assert!(pairs > 0);
}

// ── cost: parse-at-boundary vs today ────────────────────────────────────────

thread_local! {
    static PARSE_CACHE: std::cell::RefCell<std::collections::HashMap<String, InferredType>> =
        std::cell::RefCell::default();
}

fn median(mut v: Vec<f64>) -> f64 {
    v.sort_by(|a, b| a.partial_cmp(b).unwrap());
    v[v.len() / 2]
}

/// Microbenchmark: the cost of one decision, string rule vs structured
/// reference, with and without the parse at the boundary.
#[test]
#[ignore = "BT-6064 report-only cost measurement; run with --ignored --nocapture"]
fn bt6064_cost_per_decision() {
    let h = ClassHierarchy::with_builtins();
    let texts: Vec<String> = universe(&h).into_iter().map(|(t, _)| t).take(400).collect();
    let structured: Vec<InferredType> = texts.iter().map(|t| to_structured(t, &h)).collect();
    let ecos: Vec<ecow::EcoString> = texts.iter().map(|t| t.as_str().into()).collect();
    let n = (texts.len() * texts.len()) as f64;
    let mut string_ns = Vec::new();
    let mut parse_each_ns = Vec::new();
    let mut parsed_once_ns = Vec::new();
    for _ in 0..7 {
        let t = Instant::now();
        let mut sink = 0usize;
        for a in &ecos {
            for e in &ecos {
                sink += usize::from(TypeChecker::is_type_compatible(a, e, &h));
            }
        }
        string_ns.push(t.elapsed().as_nanos() as f64 / n);

        let t = Instant::now();
        for a in &texts {
            for e in &texts {
                let (sa, se) = (to_structured(a, &h), to_structured(e, &h));
                sink += usize::from(ref_assignable(&sa, &se, &h, true));
            }
        }
        parse_each_ns.push(t.elapsed().as_nanos() as f64 / n);

        let t = Instant::now();
        for a in &structured {
            for e in &structured {
                sink += usize::from(ref_assignable(a, e, &h, true));
            }
        }
        parsed_once_ns.push(t.elapsed().as_nanos() as f64 / n);
        std::hint::black_box(sink);
    }
    let spread = |v: &[f64]| {
        let (lo, hi) = v
            .iter()
            .fold((f64::MAX, 0f64), |(l, h), x| (l.min(*x), h.max(*x)));
        format!("{lo:.0}..{hi:.0}")
    };
    println!("\n=== BT-6064 per-decision cost (ns/decision, median of 7, min..max) ===");
    println!(
        "string rule (today):                  {:.0}  [{}]",
        median(string_ns.clone()),
        spread(&string_ns)
    );
    println!(
        "parse both sides each call + ref:     {:.0}  [{}]",
        median(parse_each_ns.clone()),
        spread(&parse_each_ns)
    );
    println!(
        "already-structured (parse at entry):  {:.0}  [{}]",
        median(parsed_once_ns.clone()),
        spread(&parsed_once_ns)
    );
    let _ = &PARSE_CACHE;
}

/// Macro benchmark: analysis time of the whole corpus. With the
/// `BT6064_PROTOTYPE` hook compiled in locally (an uncommitted patch to
/// `is_type_compatible`, see the spec § 6) this is run twice and compared; as
/// committed it measures only today's time and the number of modules.
#[test]
#[ignore = "BT-6064 report-only cost measurement; run with --ignored --nocapture"]
fn bt6064_cost_corpus_analysis() {
    if !corpus_present() {
        return;
    }
    let modules: Vec<Module> = corpus_files()
        .iter()
        .map(|p| parse(lex_with_eof(&read_corpus_file(p))).0)
        .collect();
    let mut runs = Vec::new();
    for _ in 0..7 {
        let t = Instant::now();
        for m in &modules {
            std::hint::black_box(crate::semantic_analysis::analyse(m));
        }
        runs.push(t.elapsed().as_secs_f64() * 1000.0);
    }
    let (lo, hi) = runs
        .iter()
        .fold((f64::MAX, 0f64), |(l, h), x| (l.min(*x), h.max(*x)));
    println!(
        "\n=== BT-6064 corpus analysis: {} modules, median {:.1} ms, min {lo:.1} max {hi:.1} (7 runs) ===",
        modules.len(),
        median(runs)
    );
}

/// Explains pairs by hand: `BT6064_PAIRS='Integer => Number; Foo | Nil => Foo'`
/// prints, for each, both sides' resolved structured type and the answer of
/// every string rule and of the reference.
#[test]
#[ignore = "BT-6064 dev helper; run with --ignored --nocapture and BT6064_PAIRS"]
fn bt6064_explain() {
    let Ok(spec) = std::env::var("BT6064_PAIRS") else {
        return;
    };
    let h = ClassHierarchy::with_builtins();
    let registry = ProtocolRegistry::new();
    for pair in spec.split(';') {
        let Some((a, e)) = pair.split_once("=>>") else {
            continue;
        };
        let (a, e) = (a.trim(), e.trim());
        let (at, et) = (to_structured(a, &h), to_structured(e, &h));
        let (ae, ee): (ecow::EcoString, ecow::EcoString) = (a.into(), e.into());
        println!("`{a}` → `{e}`");
        println!("   structured: {at:?}\n            →  {et:?}");
        println!(
            "   string  compat={} assignable={} variance={}",
            TypeChecker::is_type_compatible(&ae, &ee, &h),
            TypeChecker::is_assignable_to(&ae, &ee, &h),
            TypeChecker::is_assignable_to_with_variance(&ae, &ee, &h, &registry)
        );
        println!(
            "   reference compat={} assignable={} variance={}",
            ref_assignable(&at, &et, &h, true),
            ref_assignable(&at, &et, &h, false),
            ref_variance(&at, &et, &h)
        );
    }
}
