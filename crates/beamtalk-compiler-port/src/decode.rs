// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ETF term decoding for compiler-port requests.
//!
//! Converts wire-format `Term`/`Map` values into `beamtalk-core` domain
//! types (declared types, method/class/protocol info, class hierarchies)
//! and extracts structured fields (class hierarchy, protocol registry,
//! known type aliases) from request maps.

use std::cell::RefCell;

use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_etf::{
    map_get, term_to_atom, term_to_bool, term_to_string, term_to_string_list,
    term_to_string_map_checked, term_to_usize,
};
use eetf::{Map, Term};

use crate::respond::error_response;

// ────────────────────────────────────────────────────────────────
// Domain-specific ETF helpers (not shared via beamtalk-etf)

/// Extract a list of atom strings from a Term.
pub(crate) fn term_to_atom_list(term: &Term) -> Vec<ecow::EcoString> {
    match term {
        Term::List(list) => list
            .elements
            .iter()
            .filter_map(term_to_atom)
            .map(|s| ecow::EcoString::from(s.as_str()))
            .collect(),
        _ => vec![],
    }
}

/// Deserialize a single `method_info`/`class_method_info`
/// `return_type`/`param_types` entry, or a `field_types` value — the
/// `MetaTypeRepr` wire shape codegen
/// emits (`crate::codegen::core_erlang::gen_server::methods::MetaTypeRepr`'s
/// `meta_type_repr_doc`, beamtalk-core) — into a structured
/// [`DeclaredType`](beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType).
///
/// This is THE single place strings become types crossing the ETF boundary:
/// `term_to_atom` alone only matches a bare `Term::Atom`, so every
/// tagged tuple (`{type_param, ...}`, `{generic, ...}`, `{union, ...}`,
/// `{singleton, ...}`) needs this parser, or it silently degrades to `None`
/// — a generic return type crossing the compiler port would lose its
/// structure entirely (see `test_generic_return_type_survives_etf_meta`).
///
/// Wire shapes:
/// - `'none'` → `None` (the `Option` wrapper, not `DeclaredType::None` — no
///   such variant exists).
/// - A bare atom (e.g. `'Integer'`) → [`DeclaredType::parse`] — handles
///   legacy artifacts (older compiled modules emitted flat atoms, for
///   `field_types`, `&` and `\` as recently as BT-6772) and the old
///   return-type writeback union strings the same way
///   `resolve_type_string` used to. `parse` also recognises the flat
///   self-type renderings codegen still emits for method signatures
///   (`'Self'`, `'Self class'`, `'<Name> class'` — the `MetaTypeRepr::Atom`
///   fallback), so those round-trip structurally as
///   `SelfType`/`SelfClass`/`ClassOf` instead of decaying to `Simple` (see
///   `self_type_return_survives_etf_meta`).
/// - `{'type_param', Name, _Index}` → `DeclaredType::Simple(Name)` — the
///   codegen-internal `Index` (class-param position, or `-1` for
///   method-local) has no `DeclaredType` counterpart; a bare type-param name
///   round-trips as an ordinary `Simple`, exactly like a `TypeAnnotation::
///   Simple` naming a generic param does everywhere else in the checker.
/// - `{'generic', Base, [Params]}` → `DeclaredType::Generic { base, parameters }`,
///   recursively. Base `Self` is `-> Self(Params)`:
///   `DeclaredType::SelfApplied(parameters)`.
/// - `{'union', [Members]}` → `DeclaredType::Union(members)`, recursively.
/// - `{'singleton', Name}` → `DeclaredType::Singleton(Name)`.
/// - `{'intersection', Left, Right}` → `DeclaredType::Intersection`, and
///   `{'difference', Base, Excluded}` → `DeclaredType::Difference`,
///   recursively. An operand that does not decode drops the whole type.
/// - A binary → [`DeclaredType::parse`] of its text: a signature that is not
///   installed yet (`beamtalk_recheck:trigger_pending/5`), sent as text
///   because its names may have no atom.
/// - Anything else (malformed/unknown tag) → `None`, matching this parser's
///   existing graceful-degradation convention.
pub(crate) fn term_to_declared_type(
    term: &Term,
) -> Option<beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType> {
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;

    match term {
        Term::Atom(_) => {
            let name = term_to_atom(term)?;
            if name == "none" {
                None
            } else {
                Some(DeclaredType::parse(&name))
            }
        }
        Term::Binary(text) => std::str::from_utf8(&text.bytes)
            .ok()
            .map(DeclaredType::parse),
        Term::Tuple(t) => {
            let operand = |i: usize| {
                t.elements
                    .get(i)
                    .and_then(term_to_declared_type)
                    .map(Box::new)
            };
            let tag = t.elements.first().and_then(term_to_atom)?;
            match tag.as_str() {
                "type_param" => {
                    let name = t.elements.get(1).and_then(term_to_atom)?;
                    Some(DeclaredType::simple(name))
                }
                "generic" => {
                    let base = t.elements.get(1).and_then(term_to_atom)?;
                    let parameters = t
                        .elements
                        .get(2)
                        .map(term_to_declared_type_list)
                        .unwrap_or_default();
                    if base == "Self" {
                        Some(DeclaredType::SelfApplied(parameters))
                    } else {
                        Some(DeclaredType::generic(base, parameters))
                    }
                }
                "union" => {
                    let members = t
                        .elements
                        .get(1)
                        .map(term_to_declared_type_list)
                        .unwrap_or_default();
                    Some(DeclaredType::union(members))
                }
                "singleton" => {
                    let name = t.elements.get(1).and_then(term_to_atom)?;
                    Some(DeclaredType::singleton(name))
                }
                "intersection" => Some(DeclaredType::Intersection {
                    left: operand(1)?,
                    right: operand(2)?,
                }),
                "difference" => Some(DeclaredType::Difference {
                    base: operand(1)?,
                    excluded: operand(2)?,
                }),
                _ => None,
            }
        }
        _ => None,
    }
}

/// Deserializes `superclass_type_args` via
/// `SuperclassTypeArg::from_declared` (the AST builder's rule, BT-6368).
/// The list is positional (element *i* is the argument for the superclass's
/// *i*-th parameter), so if any element fails to decode the whole list is
/// dropped and the class decodes as having no superclass arguments, rather
/// than shifting the later ones.
fn term_to_superclass_type_args(
    term: &Term,
    own_params: &[ecow::EcoString],
) -> Vec<beamtalk_core::semantic_analysis::class_hierarchy::SuperclassTypeArg> {
    use beamtalk_core::semantic_analysis::class_hierarchy::SuperclassTypeArg;

    let Term::List(list) = term else {
        return vec![];
    };
    list.elements
        .iter()
        .map(|t| term_to_declared_type(t).map(|d| SuperclassTypeArg::from_declared(d, own_params)))
        .collect::<Option<Vec<_>>>()
        .unwrap_or_default()
}

/// Deserializes a `[MetaTypeRepr, ...]` ETF list — each element via
/// [`term_to_declared_type`] — for `Generic`/`Union`'s nested parameters.
/// Malformed elements are silently dropped (matches this file's existing
/// graceful-degradation convention throughout).
pub(crate) fn term_to_declared_type_list(
    term: &Term,
) -> Vec<beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType> {
    match term {
        Term::List(list) => list
            .elements
            .iter()
            .filter_map(term_to_declared_type)
            .collect(),
        _ => vec![],
    }
}

/// Deserialize an atom→`DeclaredType` map (for `field_types` /
/// `ClassInfo::state_types`).
///
/// Each value is a [`term_to_declared_type`] wire shape; a module compiled
/// before BT-6772 has the whole type as one flat atom, which that function
/// parses. The `'none'` sentinel of an untyped field is intentionally *not*
/// filtered out here — it round-trips as `DeclaredType::Simple("none")`,
/// preserving this map's original behaviour verbatim rather than fixing that
/// latent quirk as a drive-by change.
pub(crate) fn term_to_declared_type_atom_map(
    term: &Term,
) -> std::collections::HashMap<
    ecow::EcoString,
    beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType,
> {
    use beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType;

    match term {
        Term::Map(m) => m
            .map
            .iter()
            .filter_map(|(k, v)| {
                let key = term_to_atom(k)?;
                let ty = if term_to_atom(v).as_deref() == Some("none") {
                    DeclaredType::simple("none")
                } else {
                    term_to_declared_type(v)?
                };
                Some((ecow::EcoString::from(key.as_str()), ty))
            })
            .collect(),
        _ => std::collections::HashMap::new(),
    }
}

/// Extract an atom→bool map (for `field_has_default`).
pub(crate) fn term_to_atom_bool_map(
    term: &Term,
) -> std::collections::HashMap<ecow::EcoString, bool> {
    match term {
        Term::Map(m) => m
            .map
            .iter()
            .filter_map(|(k, v)| {
                let key = term_to_atom(k)?;
                let flag = term_to_bool(v)?;
                Some((ecow::EcoString::from(key.as_str()), flag))
            })
            .collect(),
        _ => std::collections::HashMap::new(),
    }
}

/// Deserialize an atom→`SlotKind` map (for `field_kinds`, ADR 0124 §1 —
/// `meta_field_kinds_map`, beamtalk-codegen).
///
/// An unrecognised value (anything but the atom `'late'`) degrades to
/// [`SlotKind::Eager`] — the pre-ADR-0124 default every slot had, and the same
/// "missing metadata means eager" convention `state_field_kind` (beamtalk-core)
/// falls back to when the map itself is absent (an older BEAM artifact
/// predating this key).
pub(crate) fn term_to_slot_kind_map(
    term: &Term,
) -> std::collections::HashMap<ecow::EcoString, beamtalk_core::ast::SlotKind> {
    use beamtalk_core::ast::SlotKind;

    match term {
        Term::Map(m) => m
            .map
            .iter()
            .filter_map(|(k, v)| {
                let key = term_to_atom(k)?;
                let kind = if term_to_atom(v).as_deref() == Some("late") {
                    SlotKind::Late
                } else {
                    SlotKind::Eager
                };
                Some((ecow::EcoString::from(key.as_str()), kind))
            })
            .collect(),
        _ => std::collections::HashMap::new(),
    }
}

/// The constant a `constant_class_methods` value is (BT-4363, BT-4504): the
/// runtime term a literal body compiles to, decoded back to a
/// [`ConstantValue`](beamtalk_core::ast::ConstantValue) that compiles to the
/// same term. The source kind is not always recoverable and need not be: a
/// `Character` arrives as its `Integer` code point and a `#nil` symbol as
/// `nil`, which lower to the identical term, so the fold and the runtime's
/// `=:=` certification agree. Anything else (a bignum, a non-UTF-8 string,
/// another term) decodes as `None`: no fold, never a wrong one.
fn term_to_constant_value(term: &Term) -> Option<beamtalk_core::ast::ConstantValue> {
    use beamtalk_core::ast::ConstantValue;
    match term {
        Term::FixInteger(n) => Some(ConstantValue::Integer(i64::from(n.value))),
        Term::Float(f) => Some(ConstantValue::Float(f.value)),
        Term::Atom(a) => Some(
            ConstantValue::from_pseudo_variable(&a.name)
                .unwrap_or_else(|| ConstantValue::Symbol(a.name.as_str().into())),
        ),
        Term::Tuple(t) => match t.elements.as_slice() {
            [Term::Atom(tag), Term::Binary(bin)] if tag.name == "beamtalk_string" => {
                std::str::from_utf8(&bin.bytes)
                    .ok()
                    .map(|s| ConstantValue::String(s.into()))
            }
            _ => None,
        },
        _ => None,
    }
}

/// Parse method infos from a `method_info` or `class_method_info` ETF map.
///
/// Each entry: `selector_atom => #{arity => int, param_types => [atom...], return_type => atom}`.
/// Returns empty Vec on missing key or malformed data (graceful degradation).
pub(crate) fn parse_method_infos_from_map(
    m: &Map,
    key: &str,
    class_name: &str,
) -> Vec<beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo> {
    use beamtalk_core::semantic_analysis::class_hierarchy::MethodInfo;

    let Some(Term::Map(method_map)) = map_get(m, key) else {
        return vec![];
    };
    // BT-4363, BT-4504: a class-side method certified as a literal body by
    // the module's own `constant_class_methods` (generated from its source),
    // so a workspace compile against a loaded class folds it as a batch
    // compile does. The fold stays behind the runtime's constant-value key.
    let constants = match (key, map_get(m, "constant_class_methods")) {
        ("class_method_info", Some(Term::Map(constants))) => Some(constants),
        _ => None,
    };
    // BT-7296: the selectors that are too long for an atom, by the atom that the
    // map has for them.
    let long_selectors = match map_get(m, "long_selectors") {
        Some(Term::Map(long)) => Some(long),
        _ => None,
    };
    method_map
        .map
        .iter()
        .filter_map(|(sel_term, info_term)| {
            let selector = long_selectors
                .and_then(|long| long.map.get(sel_term).and_then(term_to_string))
                .or_else(|| term_to_atom(sel_term))?;
            let Term::Map(info_map) = info_term else {
                return None;
            };
            let arity = map_get(info_map, "arity").and_then(term_to_usize)?;
            let constant_value =
                constants.and_then(|c| c.map.get(sel_term).and_then(term_to_constant_value));
            let return_type = map_get(info_map, "return_type").and_then(term_to_declared_type);
            let param_types = match map_get(info_map, "param_types") {
                Some(Term::List(list)) => list.elements.iter().map(term_to_declared_type).collect(),
                _ => vec![],
            };
            Some(MethodInfo {
                selector: ecow::EcoString::from(selector.as_str()),
                arity,
                defined_in: ecow::EcoString::from(class_name),
                is_sealed: map_get(info_map, "is_sealed")
                    .and_then(term_to_bool)
                    .unwrap_or(false),
                is_internal: map_get(info_map, "visibility")
                    .and_then(term_to_atom)
                    .is_some_and(|v| v == "internal"),
                spawns_block: false,
                return_type,
                param_types,
                doc: None,
                // `__beamtalk_meta` doesn't carry trait provenance over the
                // wire yet (ADR 0127 §10a is BT-3591); a class reloaded from
                // live BEAM metadata loses its flattened methods' `origin`
                // until then.
                origin: None,
                primitive: None,
                constant_value,
                // Method bodies are not part of `__beamtalk_meta`, so a
                // reloaded class cannot say whether a method answers its
                // receiver; `false` keeps `discarded-update` conservative.
                answers_receiver: false,
                is_abstract: false,
                // `__beamtalk_meta` carries neither parameter names nor the
                // `@unchecked` set (ADR 0160): a reloaded class has no
                // generated argument checks to key on them.
                param_names: Vec::new(),
                unchecked_params: std::collections::BTreeSet::new(),
            })
        })
        .collect()
}

/// Whether a meta map describes a module-less (`ClassBuilder`) class (BT-4069).
///
/// Only hot-patch meta maps carry `module` (a compiled `__beamtalk_meta/0`
/// is self-describing and omits it); a present `module` is judged by
/// `ClassInfo::registered_module_is_module_less`. Absent means compiled
/// (`false`).
fn meta_is_module_less(m: &Map, class_name: &str) -> bool {
    map_get(m, "module")
        .and_then(term_to_atom)
        .is_some_and(|s| ClassInfo::registered_module_is_module_less(s.as_str(), class_name))
}

/// Extracts the declaring package from BEAM metadata (ADR 0071).
fn meta_package(m: &Map) -> Option<ecow::EcoString> {
    map_get(m, "package").and_then(term_to_atom).and_then(|s| {
        if s == "none" {
            None
        } else {
            Some(ecow::EcoString::from(s.as_str()))
        }
    })
}

/// Deserialize a single `__beamtalk_meta/0` ETF map into a `ClassInfo`.
///
/// Returns `None` if `term` is not a map. Degrades gracefully on missing keys
/// (old-format modules without `method_info` etc.).
pub(crate) fn parse_class_info_from_meta_term(
    class_name: &str,
    term: &Term,
) -> Option<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo> {
    use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;

    let Term::Map(m) = term else { return None };

    let superclass = map_get(m, "superclass")
        .and_then(term_to_atom)
        .and_then(|s| {
            if s == "none" {
                None
            } else {
                Some(ecow::EcoString::from(s.as_str()))
            }
        });

    let is_sealed = map_get(m, "is_sealed")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let is_native = map_get(m, "native").and_then(term_to_bool).unwrap_or(false);
    let is_abstract = map_get(m, "is_abstract")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let is_value = map_get(m, "is_value")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let is_typed = map_get(m, "is_typed")
        .and_then(term_to_bool)
        .unwrap_or(false);
    let is_internal = map_get(m, "is_internal")
        .and_then(term_to_bool)
        .unwrap_or(false);

    // BT-6644: a real class metadata map (one carrying `meta_version`) with no
    // `fields` key is an older `.beam` artifact: its field set is unknown, not
    // empty. `ClassInfo::surface_incomplete` below keeps the undeclared-field
    // check from reading `[]` as "no fields". A bare runtime-seeded entry (a
    // protocol stub: no `meta_version`) is not that case and decodes as before.
    let fields_known = map_get(m, "fields").is_some() || map_get(m, "meta_version").is_none();
    let state = map_get(m, "fields")
        .map(term_to_atom_list)
        .unwrap_or_default();
    let state_types = map_get(m, "field_types")
        .map(term_to_declared_type_atom_map)
        .unwrap_or_default();
    // Read field_has_default map emitted by codegen. Missing key
    // (older BEAM artifacts) → empty map; AST-less cross-file validation
    // degrades gracefully (fields without entries are treated as "unknown",
    // which means the post-init check skips them as before).
    let state_has_default = map_get(m, "field_has_default")
        .map(term_to_atom_bool_map)
        .unwrap_or_default();
    // ADR 0124 §1/B5a: field_kinds — missing key (older BEAM artifact
    // predating `late`) degrades every field to SlotKind::Eager via
    // `term_to_slot_kind_map`'s own empty-map default.
    let state_kinds = map_get(m, "field_kinds")
        .map(term_to_slot_kind_map)
        .unwrap_or_default();
    // ADR 0124 A2a: initialize_assigns — this class's own `initialize`
    // definitely-assigned slot summary (`meta_initialize_assigns_list`,
    // beamtalk-codegen). Missing key (older BEAM artifact predating this
    // key) degrades to the empty set, same "AST-less metadata is best-effort"
    // contract every other meta-derived field on `ClassInfo` already has.
    let initialize_assigns: std::collections::BTreeSet<ecow::EcoString> =
        map_get(m, "initialize_assigns")
            .map(term_to_atom_list)
            .unwrap_or_default()
            .into_iter()
            .collect();

    // BT-6644: a real meta map (`meta_version`) from before this key existed
    // may well have a `fieldAt:put:` sender, so a missing key reads as "may
    // write", the safe direction for the undeclared-field check (and it only
    // demotes BT-1948's construction-site finding to a hint). A bare
    // runtime-seeded entry (no `meta_version`) decodes as `false`.
    let has_dynamic_field_writer = map_get(m, "has_dynamic_field_writer")
        .and_then(term_to_bool)
        .unwrap_or_else(|| map_get(m, "meta_version").is_some());

    let methods = parse_method_infos_from_map(m, "method_info", class_name);
    let class_methods = parse_method_infos_from_map(m, "class_method_info", class_name);

    // ADR 0071: Extract package from BEAM metadata (populated by codegen)
    let package = meta_package(m);

    let is_module_less = meta_is_module_less(m, class_name);

    // BT-6368: a user generic class's parameters and the type arguments it
    // applies to its superclass. Missing keys (older BEAM artifacts) decode
    // as non-generic, as before.
    let type_params: Vec<ecow::EcoString> = map_get(m, "type_params")
        .map(term_to_atom_list)
        .unwrap_or_default();
    let superclass_type_args = map_get(m, "superclass_type_args")
        .map(|t| term_to_superclass_type_args(t, &type_params))
        .unwrap_or_default();

    Some(ClassInfo {
        name: ecow::EcoString::from(class_name),
        superclass,
        is_sealed,
        is_abstract,
        is_internal,
        package,
        is_value,
        // BT-4930: the flag only (not the backing module name). Absent in
        // `.beam` files built before it was added, which decode as non-native.
        is_native,
        // the wire doesn't carry the constructor anchor either;
        // binary-only cross-package classes conservatively miss out on
        // direct constructor calls (safe `class_send` fallback).
        auto_ctors: None,
        // ADR 0103: handle scope is a declaration, not structurally re-derivable,
        // so read it back from the meta map — a binary-only dependency that
        // declares `handleScope:` must keep its tier across package boundaries.
        handle_scope: map_get(m, "handle_scope")
            .and_then(term_to_atom)
            .map(ecow::EcoString::from),
        // A compiled module's surface is complete; only its field set can be
        // unknown here, when its metadata predates `fields` (see above).
        surface_incomplete: !fields_known,
        // Not carried in BEAM metadata.
        resource_methods: Vec::new(),
        // BT-7120: from the module itself, so a REPL or workspace compile reads slots as a build does.
        slot_getters: map_get(m, "slot_getters")
            .map(term_to_atom_list)
            .unwrap_or_default(),
        is_module_less,
        is_typed,
        state,
        state_types,
        state_has_default,
        state_kinds,
        // ADR 0071: absent when the class has none, and in older artifacts.
        internal_state: map_get(m, "internal_fields")
            .map(term_to_atom_list)
            .unwrap_or_default()
            .into_iter()
            .collect(),
        initialize_assigns,
        has_dynamic_field_writer,
        methods,
        class_methods,
        type_params,
        superclass_type_args,
    })
}

/// Parse a `class_hierarchy` ETF term (`#{atom() => meta_map()}`) into `Vec<ClassInfo>`.
///
/// Skips stdlib builtins — the Rust `ClassHierarchy::with_builtins()` already has
/// richer data for them. Degrades gracefully on malformed entries (silently skipped).
pub(crate) fn parse_class_hierarchy_from_term(
    term: &Term,
) -> Vec<beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo> {
    let Term::Map(m) = term else { return vec![] };
    m.map
        .iter()
        .filter_map(|(name_term, meta_term)| {
            let class_name = term_to_atom(name_term)?;
            if beamtalk_core::semantic_analysis::ClassHierarchy::is_builtin_class(&class_name) {
                return None;
            }
            parse_class_info_from_meta_term(&class_name, meta_term)
        })
        .collect()
}

/// Parse a `required_methods`/`required_class_methods` ETF list
/// (`beamtalk_protocol_registry:register_protocol/1`'s wire shape —
/// `[#{selector => atom(), arity => integer()}, ...]`) into
/// `ProtocolMethodRequirement`s.
///
/// Selector/arity only: the live image's ambient protocol cache never carries
/// the original `::`-annotated parameter/return type text (that lives only in
/// the protocol's defining source file, which this port doesn't have access
/// to for a cross-file re-check), so `return_type`/`param_types` are always
/// `None`. Good enough for the escape hatches that key off protocol *names*
/// (`is_protocol_type`, DNU suppression via `ClassHierarchy::has_class`) —
/// see `parse_protocol_info_from_meta_term`'s doc.
pub(crate) fn parse_protocol_method_requirements(
    term: Option<&Term>,
) -> Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolMethodRequirement> {
    use beamtalk_core::semantic_analysis::protocol_registry::ProtocolMethodRequirement;

    let Some(Term::List(list)) = term else {
        return vec![];
    };
    list.elements
        .iter()
        .filter_map(|entry| {
            let Term::Map(m) = entry else { return None };
            let selector = map_get(m, "selector").and_then(term_to_atom)?;
            let arity = map_get(m, "arity").and_then(term_to_usize)?;
            Some(ProtocolMethodRequirement {
                selector: ecow::EcoString::from(selector.as_str()),
                arity,
                return_type: None,
                param_types: vec![None; arity],
            })
        })
        .collect()
}

/// Deserialize a single ambient protocol-registry entry —
/// `beamtalk_protocol_registry:register_protocol/1`'s `Info` map, threaded
/// through `beamtalk_compiler_server`'s `protocols` cache the same way
/// `class_hierarchy` threads `register_class/2`'s — into a `ProtocolInfo`.
///
/// Returns `None` if `term` is not a map.
pub(crate) fn parse_protocol_info_from_meta_term(
    protocol_name: &str,
    term: &Term,
) -> Option<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo> {
    use beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo;
    use beamtalk_core::source_analysis::Span;

    let Term::Map(m) = term else { return None };

    let type_params = map_get(m, "type_params")
        .map(term_to_atom_list)
        .unwrap_or_default();
    let methods = parse_protocol_method_requirements(map_get(m, "required_methods"));
    let class_methods = parse_protocol_method_requirements(map_get(m, "required_class_methods"));

    Some(ProtocolInfo {
        name: ecow::EcoString::from(protocol_name),
        type_params,
        methods,
        class_methods,
        // No wire representation for provided selectors on this channel yet
        // (ADR 0127 §10a is BT-3591) — a REPL-loaded protocol's provisions
        // are invisible to conformance checks until then, same gap as
        // `decode.rs`'s `parse_method_infos_from_map` for `MethodInfo::origin`.
        package: None,
        provided: vec![],
        // Synthetic entry — there is no source span in the live image to
        // point diagnostics at (mirrors ClassInfo's BEAM-metadata-derived
        // entries, which carry no span either).
        span: Span::new(0, 0),
    })
}

/// Parse a `protocol_registry` ETF term (`#{atom() => meta_map()}`,
/// `beamtalk_compiler_server`'s ambient `protocols` cache) into
/// `Vec<ProtocolInfo>`. Degrades gracefully on malformed entries
/// (silently skipped), mirroring `parse_class_hierarchy_from_term`.
pub(crate) fn parse_protocol_registry_from_term(
    term: &Term,
) -> Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo> {
    let Term::Map(m) = term else { return vec![] };
    m.map
        .iter()
        .filter_map(|(name_term, meta_term)| {
            let protocol_name = term_to_atom(name_term)?;
            parse_protocol_info_from_meta_term(&protocol_name, meta_term)
        })
        .collect()
}

/// Extract an optional `protocol_registry` field, returning `Vec<ProtocolInfo>`.
/// Mirrors `extract_class_hierarchy`.
pub(crate) fn extract_protocol_registry(
    request: &Map,
) -> Vec<beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo> {
    match map_get(request, "protocol_registry") {
        None => vec![],
        Some(term) => parse_protocol_registry_from_term(term),
    }
}

/// Merge a method into a method list, replacing any existing method with the
/// same selector, else appending it.
///
/// This is the REPL's *explicit redefinition* (`compile_method`: the user
/// re-typed a method on a live class), where replace is the point. It is not
/// how same-file extensions are resolved: those are folded, with duplicates
/// rejected, by `beamtalk_core::compilation::fold_same_file_extensions`
/// (BT-4721).
///
/// The instance/class **side** is encoded entirely by *which* list the caller
/// passes (`class.methods` vs `class.class_methods`) — `handle_compile_method`
/// selects it from the `is_class_method` flag, so a standalone-parsed body
/// lands in the right side purely by list choice. There is therefore no
/// class-side duplicate-push.
pub(crate) fn merge_method(
    methods: &mut Vec<beamtalk_core::ast::MethodDefinition>,
    method: beamtalk_core::ast::MethodDefinition,
) {
    let selector = method.selector.name();
    if let Some(existing) = methods.iter_mut().find(|m| m.selector.name() == selector) {
        *existing = method;
    } else {
        methods.push(method);
    }
}

// ---------------------------------------------------------------------------
// Request field extraction helpers
// ---------------------------------------------------------------------------

/// Extract an optional `String→String` map from a request field.
///
/// Returns an empty map when the key is absent, and an error response Term
/// when the key is present but malformed.
pub(crate) fn extract_optional_string_map(
    request: &Map,
    key: &str,
) -> Result<std::collections::HashMap<String, String>, Term> {
    match map_get(request, key) {
        None => Ok(std::collections::HashMap::new()),
        Some(term) => term_to_string_map_checked(term, key).map_err(|e| error_response(&[e])),
    }
}

/// One protocol of a request's `protocol_sources`: the text of its `.bt` file, and
/// the file's path unless it was defined in the REPL. `package` is there for a
/// dependency's: its directory can be another by now, or gone.
pub(crate) struct ProtocolSourceEntry {
    pub name: String,
    pub text: String,
    pub path: Option<String>,
    pub package: Option<String>,
}

/// Extract the optional `protocol_sources` field: a list of maps with `name`, `text`
/// and optionally `path` and `package`.
///
/// Returns an empty list when the key is absent, and an error response Term when the
/// key is present but malformed.
pub(crate) fn protocol_source_entries(request: &Map) -> Result<Vec<ProtocolSourceEntry>, Term> {
    let Some(term) = map_get(request, "protocol_sources") else {
        return Ok(Vec::new());
    };
    let malformed = || {
        error_response(&[
            "Invalid 'protocol_sources': expected a list of maps with name and text".to_string(),
        ])
    };
    let Term::List(list) = term else {
        return Err(malformed());
    };
    list.elements
        .iter()
        .map(|entry| {
            let Term::Map(entry) = entry else {
                return None;
            };
            let field = |key| map_get(entry, key).and_then(term_to_string);
            Some(ProtocolSourceEntry {
                name: field("name")?,
                text: field("text")?,
                path: field("path"),
                package: field("package"),
            })
        })
        .collect::<Option<Vec<_>>>()
        .ok_or_else(malformed)
}

thread_local! {
    /// The classes of the last request that gave some to keep, with their number.
    static KEPT_CLASSES: RefCell<Option<(usize, Vec<ClassInfo>)>> = const { RefCell::new(None) };
}

/// Resolve the request's `class_hierarchy` field when it is about kept classes: `{keep, Number,
/// Classes}` stores them, `{kept, Number}` needs them to be here. The classes of a big project take
/// longer to read than most files to compile (BT-7374), so the server sends them only when they
/// changed.
///
/// To be called for every request, whatever becomes of it: the server counts on each `keep`.
///
/// # Errors
///
/// When the classes of that number are not here. Compiling without them would give a wrong answer
/// that nobody could tell from a right one.
pub(crate) fn keep_class_hierarchy(request: &Map) -> Result<(), String> {
    let Some(Term::Tuple(tuple)) = map_get(request, "class_hierarchy") else {
        return Ok(());
    };
    match tuple.elements.as_slice() {
        [tag, number, classes] if term_to_atom(tag).as_deref() == Some("keep") => {
            let number = term_to_usize(number).ok_or("Invalid number of the kept classes")?;
            let classes = parse_class_hierarchy_from_term(classes);
            KEPT_CLASSES.set(Some((number, classes)));
            Ok(())
        }
        [tag, number] if term_to_atom(tag).as_deref() == Some("kept") => {
            let number = term_to_usize(number);
            let here = KEPT_CLASSES.with_borrow(|kept| kept.as_ref().map(|(number, _)| *number));
            if number.is_some() && number == here {
                Ok(())
            } else {
                Err("The compiler does not have the classes that the request refers to".into())
            }
        }
        _ => Err("Invalid 'class_hierarchy' field".into()),
    }
}

/// Extract an optional `class_hierarchy` field, returning `Vec<ClassInfo>`: a map of classes, or the
/// kept ones ([`keep_class_hierarchy`]).
pub(crate) fn extract_class_hierarchy(request: &Map) -> Vec<ClassInfo> {
    match map_get(request, "class_hierarchy") {
        None => vec![],
        Some(Term::Tuple(_)) => KEPT_CLASSES.with_borrow(|kept| {
            kept.as_ref()
                .map(|(_, classes)| classes.clone())
                .unwrap_or_default()
        }),
        Some(term) => parse_class_hierarchy_from_term(term),
    }
}

/// Extract an optional `known_type_aliases` field: a list of standalone
/// `type Name = <expansion>` source strings (ADR 0108 Phase 8),
/// re-parsing each into an `AliasInfo`.
///
/// Aliases erase to nothing at runtime, so — unlike `class_hierarchy`, which
/// the REPL session recovers from live BEAM class metadata every turn —
/// there is nothing to query on a later turn. The REPL layer is the source
/// of truth: it stores the exact `type Name = <expansion>` text this port
/// returned when the alias was first declared (see
/// `type_alias_definition_ok_response`'s `expansion` field) and resends the
/// full set on every subsequent `compile_expression` call. A malformed
/// entry (should not happen — the text round-trips through this port's own
/// unparse output) is skipped rather than failing the whole request, so a
/// corrupted session doesn't wedge the REPL.
pub(crate) fn extract_known_type_aliases(
    request: &Map,
) -> Vec<beamtalk_core::semantic_analysis::AliasInfo> {
    let Some(sources) = map_get(request, "known_type_aliases").and_then(term_to_string_list) else {
        return vec![];
    };
    sources
        .iter()
        .filter_map(|src| {
            let tokens = beamtalk_core::source_analysis::lex_with_eof(src);
            let (module, _diags) = beamtalk_core::source_analysis::parse(tokens);
            module
                .type_aliases
                .first()
                .map(beamtalk_core::semantic_analysis::AliasInfo::from_definition)
        })
        .collect()
}
