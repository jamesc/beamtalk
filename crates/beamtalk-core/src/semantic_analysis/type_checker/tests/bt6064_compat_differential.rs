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
//! The cost measurement (`bt6064_cost_*`) uses a `cfg(test)` hook in
//! `compat.rs` (`COMPAT_HOOK`) that answers `is_type_compatible` through
//! parse-at-boundary + [`ref_assignable`]; it is unset by default and changes
//! no rule (spec § 6).

// A report-only dev tool: the reference spells each rule out arm by arm so it
// reads against the spec, and the timing arithmetic is on small counts.
#![allow(
    clippy::cast_precision_loss,
    clippy::match_same_arms,
    clippy::too_many_lines,
    clippy::unnested_or_patterns,
    clippy::many_single_char_names
)]

use std::collections::{BTreeMap, BTreeSet};
use std::time::Instant;

use super::super::diagnostic_facts::ClassObjectType;
use super::common::*;
use crate::semantic_analysis::alias_registry::AliasRegistry;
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
pub(super) fn ref_assignable(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
    lenient: bool,
) -> bool {
    use InferredType::{
        Dynamic, Intersection, Known, Meta, Negation, Never, ProtocolMeta, Singleton, TypeVar,
        Union,
    };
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
        // A type variable is gradual on either side (D5).
        (TypeVar { .. }, _) | (_, TypeVar { .. }) => true,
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
        (Meta { .. }, Known { class_name, .. }) => h.is_subclass_of("Class", class_name),
        (Known { .. } | Singleton { .. }, Meta { .. }) | (Meta { .. }, Singleton { .. }) => false,
        // A singleton is judged by its source spelling, as the reference
        // has always judged one.
        (Singleton { name: a, .. }, Singleton { name: e, .. }) => {
            ref_known(&format!("#{a}"), &[], &format!("#{e}"), &[], h, lenient)
        }
        (
            Singleton { name: a, .. },
            Known {
                class_name: e_name,
                type_args: e_args,
                ..
            },
        ) => ref_known(&format!("#{a}"), &[], e_name, e_args, h, lenient),
        (
            Known {
                class_name: a_name,
                type_args: a_args,
                ..
            },
            Singleton { name: e, .. },
        ) => ref_known(a_name, a_args, &format!("#{e}"), &[], h, lenient),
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
pub(super) fn ref_variance(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
) -> bool {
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

pub(super) fn to_structured(text: &str, h: &ClassHierarchy) -> InferredType {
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

pub(super) fn collect_builtin_types(h: &ClassHierarchy, out: &mut BTreeSet<String>) {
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
pub(super) const SEEDS: &[&str] = &[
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

/// The cause bucket of one disagreeing pair: the first rule below that
/// applies. Ordered from "callers never send this pair to the string rule"
/// (shapes, metatypes) through the representation-borne causes to a plain pair.
/// Each bucket is one decision for the owner (spec § 4).
pub(super) fn cause(
    strict: bool,
    a: &str,
    e: &str,
    at: &InferredType,
    et: &InferredType,
    _h: &ClassHierarchy,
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
        // `is_type_compatible` aliases bare `Nil`; only the strict rule does not.
        || (strict && (a == "Nil" || e == "Nil"))
    {
        return "D4 `nil`/`true`/`false`, bare `Nil` (only `is_type_compatible` aliases `Nil`, and only that spelling)";
    }
    let tv = |t: &InferredType| matches!(t, InferredType::TypeVar { .. });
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
    let single = |t: &InferredType| matches!(t, InferredType::Singleton { .. });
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

type Modes = BTreeMap<&'static str, (usize, BTreeMap<String, Group>)>;

/// A coarse kind of a structured type, for the group keys of the modes whose
/// cause is not one of D1–D13 (rules the string entry points do not have).
pub(super) fn kind(t: &InferredType, h: &ClassHierarchy) -> &'static str {
    match t {
        InferredType::Singleton { .. } => "singleton",
        InferredType::Known {
            class_name,
            type_args,
            ..
        } => {
            if !type_args.is_empty() {
                "generic"
            } else if !h.has_class(class_name) {
                "unknown-class"
            } else {
                "class"
            }
        }
        InferredType::TypeVar { .. } => "typevar",
        InferredType::Union { .. } => "union",
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => "metatype",
        InferredType::Shape { .. } => "shape",
        InferredType::Dynamic(_) => "dynamic",
        InferredType::Never => "never",
        InferredType::Negation { .. } => "negation",
        InferredType::Intersection { .. } => "intersection",
    }
}

fn note(modes: &mut Modes, mode: &'static str, key: String, a: &str, e: &str, production: bool) {
    let entry = modes.entry(mode).or_default();
    entry.0 += 1;
    record(&mut entry.1, key, a, e, production);
}

/// The class a type's instances belong to: the class itself, `Dictionary` for
/// a map shape, `Class` for a class object.
fn nominal(t: &InferredType) -> Option<EcoString> {
    match t {
        InferredType::Known { class_name, .. } => Some(class_name.clone()),
        InferredType::Singleton { name, .. } => Some(format!("#{name}").into()),
        InferredType::Shape { .. } => Some("Dictionary".into()),
        InferredType::Meta { .. } | InferredType::ProtocolMeta { .. } => Some("Class".into()),
        _ => None,
    }
}

/// `true` when `a` and `b` share no instance: unrelated classes under single
/// inheritance, or two different singletons.
fn disjoint(a: &InferredType, b: &InferredType, h: &ClassHierarchy) -> bool {
    let (Some(x), Some(y)) = (nominal(a), nominal(b)) else {
        return false;
    };
    let (x, y) = (x.as_str(), y.as_str());
    match (is_singleton(x), is_singleton(y)) {
        (true, true) => x != y,
        (true, false) => !h.is_subclass_of("Symbol", y) && !h.is_subclass_of(y, "Symbol"),
        (false, true) => !h.is_subclass_of("Symbol", x) && !h.is_subclass_of(x, "Symbol"),
        (false, false) => {
            h.has_class(x) && h.has_class(y) && !h.is_subclass_of(x, y) && !h.is_subclass_of(y, x)
        }
    }
}

/// Gradual values (ADR 0100): `Dynamic`, `Never`, a type variable, a class the
/// hierarchy does not know, or a union with such a member always fit.
fn gradual(t: &InferredType, h: &ClassHierarchy) -> bool {
    match t {
        InferredType::Dynamic(_) | InferredType::Never => true,
        InferredType::TypeVar { .. } => true,
        InferredType::Known { class_name, .. } => !h.has_class(class_name),
        InferredType::Union { members, .. } => members.iter().any(|m| gradual(m, h)),
        _ => false,
    }
}

/// Reference arm for `Negation` / `Intersection` declared types (what
/// `set_operator_accepts` decides), written from the type-theoretic meaning:
/// `value <: base \ excluded` iff `value <: base` and `value` is disjoint from
/// `excluded`; `value <: A & B` iff it fits both. Protocol members are not
/// modelled (no registry in this universe).
pub(super) fn ref_set_operator(
    value: &InferredType,
    declared: &InferredType,
    h: &ClassHierarchy,
) -> bool {
    if gradual(value, h) {
        return true;
    }
    match declared {
        InferredType::Negation { base, excluded, .. } => match value {
            InferredType::Union { members, .. } => {
                members.iter().all(|m| ref_set_operator(m, declared, h))
            }
            InferredType::Dynamic(_) | InferredType::Never => true,
            _ => ref_assignable(value, base, h, true) && disjoint(value, excluded, h),
        },
        InferredType::Intersection { members, .. } => {
            members.iter().all(|m| ref_assignable(value, m, h, true))
        }
        InferredType::Union { members, .. } => members.iter().any(|m| {
            if matches!(
                m,
                InferredType::Negation { .. } | InferredType::Intersection { .. }
            ) {
                ref_set_operator(value, m, h)
            } else {
                ref_assignable(value, m, h, true)
            }
        }),
        _ => ref_assignable(value, declared, h, true),
    }
}

/// Reference arm for a class object `C class` flowing into `declared`
/// (`metatype_assignable_to`): some member of a union accepts it; `X class`
/// accepts it when `C` is `X` or a subclass; any other class models the class
/// object as `Class` (the metaclass tower); a type variable accepts it.
/// Protocol metatypes need the registry and are not modelled.
pub(super) fn ref_class_object(class: &str, declared: &InferredType, h: &ClassHierarchy) -> bool {
    match declared {
        InferredType::Union { members, .. } => {
            members.iter().any(|m| ref_class_object(class, m, h))
        }
        InferredType::Intersection { members, .. } => {
            members.iter().all(|m| ref_class_object(class, m, h))
        }
        InferredType::Meta { class_name, .. } => h.is_subclass_of(class, class_name),
        InferredType::TypeVar { .. } => true,
        InferredType::Known { class_name, .. } => {
            // the argument tower is lenient on an unknown class (a singleton is not one)
            !h.has_class(class_name) || h.is_subclass_of("Class", class_name)
        }
        InferredType::Dynamic(_) => true,
        _ => false,
    }
}

/// Reference for `is_return_type_refinement`: opaque shapes (type variable,
/// `Dynamic`, protocol) are `true`; a union actual needs every member, a union
/// expected needs some; everything else is the lenient reference rule.
pub(super) fn ref_refinement(
    actual: &InferredType,
    expected: &InferredType,
    h: &ClassHierarchy,
) -> bool {
    // Opaque anywhere inside (the rule documents: a generic type parameter,
    // `Self`, `Dynamic`, a protocol, a set operator).
    fn opaque(t: &InferredType, h: &ClassHierarchy) -> bool {
        match t {
            InferredType::Known {
                class_name,
                type_args,
                ..
            } => h.is_protocol_class(class_name) || type_args.iter().any(|a| opaque(a, h)),
            InferredType::TypeVar { .. } => true,
            InferredType::Union { members, .. } => members.iter().any(|m| opaque(m, h)),
            InferredType::Dynamic(_)
            | InferredType::Negation { .. }
            | InferredType::Intersection { .. } => true,
            _ => false,
        }
    }
    if opaque(actual, h) || opaque(expected, h) {
        return true;
    }
    match (actual, expected) {
        (InferredType::Union { members, .. }, _) => {
            members.iter().all(|m| ref_refinement(m, expected, h))
        }
        (_, InferredType::Union { members, .. }) => {
            members.iter().any(|m| ref_refinement(actual, m, h))
        }
        _ => ref_assignable(actual, expected, h, true),
    }
}

/// The declared types `set_operator_accepts` is asked about, built the way the
/// resolver builds them (`Symbol \ #north`, `Object \ Integer`, …) since
/// `DeclaredType::parse` cannot read `\` or `&`.
pub(super) fn set_operator_declared(h: &ClassHierarchy) -> Vec<(String, InferredType)> {
    let prov = || TypeProvenance::Inferred(Span::default());
    // A class, or a symbol singleton spelled `#name` (the text boundary).
    let k = |name: &str| match name.strip_prefix('#') {
        Some(symbol) => InferredType::singleton(symbol),
        None => InferredType::known(name),
    };
    let neg = |a: InferredType, b: InferredType| InferredType::difference(&a, &b, prov(), Some(h));
    let inter =
        |a: InferredType, b: InferredType| InferredType::intersect(&a, &b, prov(), Some(h), None);
    let mut out = vec![
        (
            "Symbol \\ #north".to_string(),
            neg(k("Symbol"), k("#north")),
        ),
        (
            "Object \\ Integer".to_string(),
            neg(k("Object"), k("Integer")),
        ),
        (
            "Number \\ Integer".to_string(),
            neg(k("Number"), k("Integer")),
        ),
        (
            "Integer & Number".to_string(),
            inter(k("Integer"), k("Number")),
        ),
    ];
    let nil = k("UndefinedObject");
    out.push((
        "(Symbol \\ #north) | Nil".to_string(),
        InferredType::union_of(&[neg(k("Symbol"), k("#north")), nil]),
    ));
    out.retain(|(_, t)| {
        matches!(
            t,
            InferredType::Negation { .. }
                | InferredType::Intersection { .. }
                | InferredType::Union { .. }
        )
    });
    out
}

/// A handful of class names the class-object rule is asked about.
pub(super) const CLASS_OBJECTS: &[&str] = &[
    "Integer",
    "Object",
    "Actor",
    "Supervisor",
    "Class",
    "Number",
    "String",
    "Symbol",
];

/// Runs every rule over every pair of `texts` in hierarchy `h`.
///
/// `mode`s: the three string entry points (`is_type_compatible`,
/// `is_assignable_to`, `is_assignable_to_with_variance`), and the other rules
/// that decide compatibility: `is_return_type_refinement`,
/// `type_args_compatible`, `metatype_assignable_to` (a class-object value) and
/// `set_operator_accepts`. `shape_assignable`,
/// `known_type_compatible_with_*` and `fits_*` are not callable from here
/// (private or needing a registry); the migration plan covers them.
fn run_pairs(h: &ClassHierarchy, texts: &[String], origins: &[u8], modes: &mut Modes) -> usize {
    let structured: Vec<InferredType> = texts.iter().map(|t| to_structured(t, h)).collect();
    let declared: Vec<DeclaredType> = texts.iter().map(|t| DeclaredType::parse(t)).collect();
    let registry = ProtocolRegistry::new();
    let mut pairs = 0usize;
    for (i, a) in texts.iter().enumerate() {
        let a_eco: ecow::EcoString = a.as_str().into();
        for (j, e) in texts.iter().enumerate() {
            pairs += 1;
            let e_eco: ecow::EcoString = e.as_str().into();
            let prod = origins[i] & PRODUCTION != 0 && origins[j] & PRODUCTION != 0;
            let (sa, se) = (&structured[i], &structured[j]);
            let results: [(&'static str, bool, bool); 3] = [
                (
                    "is_type_compatible",
                    TypeChecker::is_type_compatible(&a_eco, &e_eco, h),
                    ref_assignable(sa, se, h, true),
                ),
                (
                    "is_assignable_to",
                    TypeChecker::is_assignable_to(&a_eco, &e_eco, h),
                    ref_assignable(sa, se, h, false),
                ),
                (
                    "is_assignable_to_with_variance",
                    TypeChecker::is_assignable_to_with_variance(&a_eco, &e_eco, h, &registry),
                    ref_variance(sa, se, h),
                ),
            ];
            for (mode, string_says, structured_says) in results {
                if string_says != structured_says {
                    let key = format!(
                        "[{mode}] {} | string={string_says} structured={structured_says}",
                        cause(mode != "is_type_compatible", a, e, sa, se, h)
                    );
                    note(modes, mode, key, a, e, prod);
                }
            }
            let others: [(&'static str, bool, bool); 2] = [
                (
                    "is_return_type_refinement",
                    TypeChecker::is_return_type_refinement(&declared[i], &declared[j], h),
                    ref_refinement(sa, se, h),
                ),
                (
                    "type_args_compatible",
                    TypeChecker::type_args_compatible(se, sa, h),
                    ref_assignable(sa, se, h, true),
                ),
            ];
            // `type_args_compatible` is defined for a `Known` expected slot and
            // a `Known` (or all-`Known` union) actual; anything else it skips
            // by design ("Dynamic / Never on either side — skip").
            let args_defined = matches!(se, InferredType::Known { .. })
                && match sa {
                    InferredType::Known { .. } => true,
                    InferredType::Union { members, .. } => members
                        .iter()
                        .all(|m| matches!(m, InferredType::Known { .. })),
                    _ => false,
                };
            for (mode, string_says, structured_says) in others {
                if mode == "type_args_compatible" && !args_defined {
                    continue;
                }
                if string_says != structured_says {
                    let key = format!(
                        "[{mode}] {}→{} | rule={string_says} reference={structured_says}",
                        kind(sa, h),
                        kind(se, h)
                    );
                    note(modes, mode, key, a, e, prod);
                }
            }
        }
        // `metatype_assignable_to`: a class object against each declared text.
        for class in CLASS_OBJECTS.iter().filter(|c| h.has_class(c)) {
            let class_eco: ecow::EcoString = (*class).into();
            for (j, e) in texts.iter().enumerate() {
                let e_eco: ecow::EcoString = e.as_str().into();
                let rule = TypeChecker::metatype_assignable_to(
                    ClassObjectType::Class(&class_eco),
                    &e_eco,
                    h,
                    None,
                    TypeChecker::is_type_compatible,
                );
                let reference = ref_class_object(class, &structured[j], h);
                if rule != reference && i == 0 {
                    let key = format!(
                        "[metatype_assignable_to] class object → {} | rule={rule} reference={reference}",
                        kind(&structured[j], h)
                    );
                    note(
                        modes,
                        "metatype_assignable_to",
                        key,
                        class,
                        e,
                        origins[j] & PRODUCTION != 0,
                    );
                }
            }
        }
    }
    // `set_operator_accepts`: each universe type against the set-operator declared types.
    for (name, declared_ty) in set_operator_declared(h) {
        for (i, a) in texts.iter().enumerate() {
            let rule = TypeChecker::set_operator_accepts(&structured[i], &declared_ty, h, None);
            let reference = ref_set_operator(&structured[i], &declared_ty, h);
            if rule.is_some_and(|r| r != reference) {
                let key = format!(
                    "[set_operator_accepts] {} → {} | rule={} reference={reference}",
                    kind(&structured[i], h),
                    kind(&declared_ty, h),
                    rule.unwrap_or_default()
                );
                note(
                    modes,
                    "set_operator_accepts",
                    key,
                    a,
                    &name,
                    origins[i] & PRODUCTION != 0,
                );
            }
        }
    }
    pairs
}

fn print_modes(modes: &Modes, samples: bool) {
    for (mode, (total, groups)) in modes {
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
            if samples {
                for (sa, se) in g.sample.iter().take(3) {
                    println!("                `{sa}` → `{se}`");
                }
            }
        }
    }
}

/// The type universe with every alias name expanded the way production
/// expands it before it calls a rule (`resolve_alias_structural`), so a pair
/// is not a disagreement merely because `Timeout` is an unknown class.
fn alias_expanded(h: &ClassHierarchy, texts: &[String], origins: &[u8]) -> (Vec<String>, Vec<u8>) {
    let mut reg = AliasRegistry::new();
    for path in corpus_files() {
        let (module, _) = parse(lex_with_eof(&read_corpus_file(&path)));
        let infos = AliasRegistry::extract_alias_infos(&module);
        let _ = reg.add_pre_loaded(infos, h, &ProtocolRegistry::new(), None);
    }
    let mut out: BTreeMap<String, u8> = BTreeMap::new();
    for (t, o) in texts.iter().zip(origins) {
        let expanded = reg
            .resolve_declared(&DeclaredType::parse(t))
            .display_annotation()
            .to_string();
        *out.entry(expanded).or_default() |= *o;
    }
    out.into_iter().unzip()
}

fn capped(texts: Vec<String>, origins: Vec<u8>) -> (Vec<String>, Vec<u8>) {
    let cap: usize = std::env::var("BT6064_MAX_TYPES")
        .ok()
        .and_then(|v| v.parse().ok())
        .unwrap_or(usize::MAX);
    let texts: Vec<String> = texts.into_iter().take(cap).collect();
    let origins = origins.into_iter().take(texts.len()).collect();
    (texts, origins)
}

#[test]
#[ignore = "BT-6064 report-only differential; run with --ignored --nocapture"]
fn bt6064_string_vs_structured_differential() {
    let h = ClassHierarchy::with_builtins();
    let (texts, origins): (Vec<String>, Vec<u8>) = universe(&h)
        .into_iter()
        .filter(|(t, _)| !t.starts_with("#{") || to_structured(t, &h).contains_shape())
        .unzip();
    let (texts, origins) = capped(texts, origins);

    println!("\n=== BT-6064 differential: pass 1, builtin hierarchy, aliases as written ===");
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
    let started = Instant::now();
    let mut pass1 = Modes::new();
    let pairs = run_pairs(&h, &texts, &origins, &mut pass1);
    println!("pairs per mode: {pairs}  ({:?})", started.elapsed());
    print_modes(&pass1, true);

    if corpus_present() {
        println!("\n=== pass 2: aliases expanded first (as production's pre-pass does) ===");
        let (t2, o2) = alias_expanded(&h, &texts, &origins);
        println!("types in the universe: {}", t2.len());
        let mut pass2 = Modes::new();
        let pairs2 = run_pairs(&h, &t2, &o2, &mut pass2);
        println!("pairs per mode: {pairs2}");
        print_modes(&pass2, true);

        println!("\n=== pass 3: each `examples/` module's own hierarchy (user classes known) ===");
        let core: Vec<String> = SEEDS.iter().map(ToString::to_string).collect();
        let mut pass3 = Modes::new();
        let (mut files, mut pairs3) = (0usize, 0usize);
        let examples = repo_root().join("examples");
        for path in corpus_files()
            .into_iter()
            .filter(|p| p.starts_with(&examples))
        {
            let (module, _) = parse(lex_with_eof(&read_corpus_file(&path)));
            if module.classes.is_empty() {
                continue;
            }
            let (fh, _) = ClassHierarchy::build(&module);
            let mut own = BTreeSet::new();
            collect_module_types(&module, &mut own);
            let mut ts: Vec<String> = own.iter().cloned().collect();
            ts.extend(core.iter().filter(|c| !own.contains(*c)).cloned());
            ts.retain(|t| !t.contains('\\') && !t.contains('&') && !t.starts_with("#{"));
            let os: Vec<u8> = ts
                .iter()
                .map(|t| {
                    if own.contains(t) {
                        FROM_CORPUS
                    } else {
                        FROM_SEEDS
                    }
                })
                .collect();
            pairs3 += run_pairs(&fh, &ts, &os, &mut pass3);
            files += 1;
        }
        println!("modules: {files}; pairs per mode: {pairs3}");
        print_modes(&pass3, false);
    }
    assert!(pairs > 0);
}

// ── cost: parse-at-boundary vs today ────────────────────────────────────────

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
    for _ in 0..9 {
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
    println!("\n=== BT-6064 per-decision cost (ns/decision, median of 9, min..max) ===");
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
}

/// Macro benchmark: analysis time of the whole corpus with today's string
/// rules only. The comparison against parse-at-boundary + the reference (via
/// `COMPAT_HOOK`, spec § 6) is `bt6064_cost_corpus_prototype`.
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
    for _ in 0..9 {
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
        "\n=== BT-6064 corpus analysis: {} modules, median {:.1} ms, min {lo:.1} max {hi:.1} (9 runs) ===",
        modules.len(),
        median(runs)
    );
}

/// Explains pairs by hand: `BT6064_PAIRS='Integer =>> Number; Foo | Nil =>> Foo'`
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

// ── cost: the same corpus analysis through the structured prototype ─────────

fn proto_parse_each(a: &ecow::EcoString, e: &ecow::EcoString, h: &ClassHierarchy) -> bool {
    ref_assignable(&to_structured(a, h), &to_structured(e, h), h, true)
}

thread_local! {
    static PARSE_CACHE: std::cell::RefCell<std::collections::HashMap<String, InferredType>> =
        std::cell::RefCell::default();
    static CALLS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

fn proto_cached(a: &ecow::EcoString, e: &ecow::EcoString, h: &ClassHierarchy) -> bool {
    let get = |t: &ecow::EcoString| {
        PARSE_CACHE.with(|c| {
            if let Some(v) = c.borrow().get(t.as_str()) {
                return v.clone();
            }
            let v = to_structured(t, h);
            c.borrow_mut().insert(t.to_string(), v.clone());
            v
        })
    };
    ref_assignable(&get(a), &get(e), h, true)
}

fn proto_count(a: &ecow::EcoString, e: &ecow::EcoString, h: &ClassHierarchy) -> bool {
    CALLS.with(|c| c.set(c.get() + 1));
    proto_parse_each(a, e, h)
}

type Hook = Option<fn(&ecow::EcoString, &ecow::EcoString, &ClassHierarchy) -> bool>;

fn corpus_modules() -> Vec<Module> {
    corpus_files()
        .iter()
        .map(|p| parse(lex_with_eof(&read_corpus_file(p))).0)
        .collect()
}

/// Corpus analysis time: today versus parse-at-boundary, in one process,
/// "today" measured twice to expose drift. 9 runs each after one warm-up.
#[test]
#[ignore = "BT-6064 report-only cost measurement; run with --ignored --nocapture"]
fn bt6064_cost_corpus_prototype() {
    use crate::semantic_analysis::type_checker::validation::compat::COMPAT_HOOK;
    if !corpus_present() {
        return;
    }
    let modules = corpus_modules();
    let run = |label: &str, hook: Hook| {
        COMPAT_HOOK.with(|c| c.set(hook));
        // Each module has its own hierarchy, so the text→type cache is
        // cleared per module: a name must not resolve against another module's
        // classes (that would change the decisions being timed).
        let analyse_all = || {
            for m in &modules {
                PARSE_CACHE.with(|c| c.borrow_mut().clear());
                std::hint::black_box(crate::semantic_analysis::analyse(m));
            }
        };
        analyse_all();
        let mut runs = Vec::new();
        for _ in 0..9 {
            let t = Instant::now();
            analyse_all();
            runs.push(t.elapsed().as_secs_f64() * 1000.0);
        }
        let (lo, hi) = runs
            .iter()
            .fold((f64::MAX, 0f64), |(l, h), x| (l.min(*x), h.max(*x)));
        println!(
            "{label:<30} median {:.1} ms  min {lo:.1}  max {hi:.1}  (9 runs, {} modules)",
            median(runs),
            modules.len()
        );
    };
    println!();
    run("today (string rules)", None);
    run("parse each call + reference", Some(proto_parse_each));
    run("parse cached by text + ref", Some(proto_cached));
    run("today (string rules) again", None);
    COMPAT_HOOK.with(|c| c.set(None));
}

/// How many times `is_type_compatible` is called over one corpus analysis pass.
#[test]
#[ignore = "BT-6064 report-only cost measurement; run with --ignored --nocapture"]
fn bt6064_cost_call_count() {
    use crate::semantic_analysis::type_checker::validation::compat::COMPAT_HOOK;
    if !corpus_present() {
        return;
    }
    COMPAT_HOOK.with(|c| c.set(Some(proto_count)));
    for m in &corpus_modules() {
        std::hint::black_box(crate::semantic_analysis::analyse(m));
    }
    COMPAT_HOOK.with(|c| c.set(None));
    println!(
        "\nis_type_compatible calls over one corpus analysis pass: {}",
        CALLS.with(std::cell::Cell::get)
    );
}
