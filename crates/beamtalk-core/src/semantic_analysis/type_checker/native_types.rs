// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Erlang→Beamtalk type mapping and spec line parsing (ADR 0075 Phase 1).
//!
//! **DDD Context:** Semantic Analysis
//!
//! Converts the structured output from `beamtalk_build_worker` (the
//! `beamtalk-specs-module:` protocol lines) into Rust-side
//! [`NativeTypeRegistry`] entries.
//!
//! The Erlang side (`beamtalk_spec_reader.erl`) does the heavy lifting of
//! reading `-spec` attributes from `.beam` abstract code and mapping Erlang
//! types to Beamtalk type name strings. This module parses those string
//! representations into [`InferredType`] values and populates the registry.
//!
//! ## Protocol Format
//!
//! Each module's specs arrive as a single line:
//! ```text
//! beamtalk-specs-module:<module_name>:<erlang_term>
//! ```
//!
//! Where `<erlang_term>` is a printed Erlang list of maps:
//! ```erlang
//! [#{name => <<"reverse">>, arity => 1,
//!    params => [#{name => <<"list">>, type => <<"List">>}],
//!    return_type => <<"List">>}, ...]
//! ```

use super::native_type_registry::{
    DeclaredSignatureTypes, FunctionSignature, NativeTypeRegistry, ParamType,
};
use super::type_resolver;
use super::types::{DynamicReason, InferredType, TypeProvenance};
use crate::ast::{NativeDeclaration, ProtocolMethodSignature};
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::semantic_analysis::string_utils::split_top_level_maps;
use crate::semantic_analysis::validators::{erlang_arity, erlang_function_name};
use crate::source_analysis::Diagnostic;
use ecow::EcoString;
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, OnceLock};

/// Prefix for spec module lines in the build worker protocol.
const SPECS_MODULE_PREFIX: &str = "beamtalk-specs-module:";

/// Maps a Beamtalk type name string (as emitted by `beamtalk_spec_reader.erl`)
/// to an [`InferredType`].
///
/// The Erlang side already maps Erlang abstract types to Beamtalk type name
/// strings (e.g., `integer()` → `"Integer"`, `atom()` → `"Symbol"`). This
/// function parses that string into a [`DeclaredType`] (the same span-free
/// grammar every other stored type-name string in the checker parses
/// through) and resolves it via [`type_resolver::resolve_declared_type`] with
/// [`super::TypeStringContext::Extracted`] — the same canonical resolver
/// `resolve_type_annotation` uses, rather than a hand-rolled parallel
/// implementation.
///
/// Folding onto the canonical resolver means this also gets, for free:
/// - **Keyword normalisation**: `"Nil"` resolves to `UndefinedObject`
///   (not a `Known("Nil")` pseudo-class), so `isNil`/`ifNil:` narrowing —
///   which keys on `UndefinedObject` — recognises FFI-typed values too.
/// - Alias expansion and type-param substitution, if a future caller threads
///   an `alias_registry` / `SubstitutionMap` through (today's FFI spec
///   parsing has neither available, so those lookups are inert — see
///   `resolve_declared_type`'s doc for the `None`/empty contract).
///
/// ## Type Variable Handling
///
/// - Concrete type names (e.g., `"Integer"`, `"List"`) produce `Known` types
///   with `Extracted` provenance.
/// - `"Dynamic"` produces `InferredType::Dynamic(DynamicReason::DynamicSpec)`
///   — not `ExplicitDynamic`; see `Resolver::resolve`'s `Extracted`
///   arm for why the two `Dynamic` reasons must stay distinct here.
/// - Union types (e.g., `"Integer | String"`) are split and produce `Union` types.
/// - Parametric types (e.g., `"List(Integer)"`, `"Tuple(Symbol, Integer)"`,
///   `"Result(String, Symbol)"`) parse their element types into `type_args`
///   (ADR 0075 amendment). Parenthesis-aware splitting ensures unions
///   nested inside arguments (`"List(String | Binary)"`) are not split at the
///   top level.
///
/// ## Examples
///
/// ```ignore
/// map_type_name("Integer")           // => Known { class_name: "Integer", .. }
/// map_type_name("Dynamic")           // => Dynamic
/// map_type_name("Nil")               // => Known { class_name: "UndefinedObject", .. }
/// map_type_name("Integer | String")  // => Union { members: [Integer, String], .. }
/// map_type_name("List(Integer)")     // => Known { class_name: "List", type_args: [Integer] }
/// ```
#[must_use]
pub fn map_type_name(type_name: &str) -> InferredType {
    let declared = DeclaredType::parse(type_name.trim());
    type_resolver::resolve_declared_type_without_aliases(
        &declared,
        &type_resolver::SubstitutionMap::new(),
        None,
        super::TypeStringContext::Extracted,
        None,
    )
}

/// Converts one file's `declare native:` stub declarations (ADR 0075 Phase
/// 2) into [`NativeTypeRegistry`] entries and merges them into
/// `registry` via [`NativeTypeRegistry::upsert_functions`].
///
/// Call once per parsed stub file, threading the same `registry` across
/// every file in a project's `stubs/` directory — `upsert_functions`
/// accumulates at the function/arity level, so multiple `declare native:`
/// blocks for the same Erlang module (in the same file or across files)
/// combine rather than one wholesale-replacing another; a later block's
/// function/arity wins over an earlier one for the same module.
///
/// Returns one warning [`Diagnostic`] per skipped signature — only a
/// binary-selector signature is skipped, since Erlang function names are
/// never operators and [`erlang_function_name`] has no mapping for them.
pub fn load_native_declarations(
    declarations: &[NativeDeclaration],
    registry: &mut NativeTypeRegistry,
) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();
    let subst = type_resolver::SubstitutionMap::new();

    for decl in declarations {
        let module_name = decl.module.name.as_str();
        let mut functions = Vec::with_capacity(decl.method_signatures.len());
        for sig in &decl.method_signatures {
            match native_declaration_signature_to_function(sig, &subst) {
                Ok(func) => functions.push(func),
                Err(reason) => diagnostics.push(Diagnostic::warning(
                    format!("Skipping `declare native: {module_name}` signature — {reason}"),
                    sig.span,
                )),
            }
        }
        registry.upsert_functions(module_name, functions);
    }

    diagnostics
}

/// Converts one native-declaration method signature into a
/// [`FunctionSignature`], or `Err(reason)` if the signature can't become
/// one: either the selector shape has no corresponding Erlang function name
/// ([`crate::ast::MessageSelector::Binary`] — Erlang function names are
/// never operators), or its arity doesn't fit `u8` (already beyond BEAM's
/// own arity limit).
///
/// An unannotated parameter or return type resolves to
/// [`DynamicReason::UnannotatedParam`]/[`DynamicReason::UnannotatedReturn`]
/// — the same "no information written" reason a plain Beamtalk method
/// without `::`/`->` gets, not [`DynamicReason::UntypedFfi`] (reserved for
/// an FFI call with no spec *anywhere* in the registry) or
/// [`DynamicReason::DynamicSpec`] (reserved for an *explicit* `term()`/
/// `any()` Erlang spec).
fn native_declaration_signature_to_function(
    sig: &ProtocolMethodSignature,
    subst: &type_resolver::SubstitutionMap,
) -> Result<FunctionSignature, &'static str> {
    let name = erlang_function_name(&sig.selector)
        .ok_or("binary selectors don't name an Erlang function")?;
    let arity = u8::try_from(erlang_arity(&sig.selector, sig.parameters.len()))
        .map_err(|_| "arity exceeds 255, already beyond BEAM's own arity limit")?;

    let declared = DeclaredSignatureTypes {
        params: sig
            .parameters
            .iter()
            .map(|p| p.type_annotation.as_ref().map(DeclaredType::from))
            .collect(),
        return_type: sig.return_type.as_ref().map(DeclaredType::from),
    };
    let read = |declared: Option<&DeclaredType>, unannotated| {
        declared.map_or(InferredType::Dynamic(unannotated), |declared| {
            type_resolver::resolve_declared_type_without_aliases(
                declared,
                subst,
                None,
                super::TypeStringContext::Declared,
                None,
            )
        })
    };
    let params = sig
        .parameters
        .iter()
        .zip(&declared.params)
        .map(|(p, declared)| ParamType {
            keyword: Some(EcoString::from(p.name.name.as_str())),
            type_: read(declared.as_ref(), DynamicReason::UnannotatedParam),
        })
        .collect();
    let return_type = read(
        declared.return_type.as_ref(),
        DynamicReason::UnannotatedReturn,
    );

    Ok(FunctionSignature {
        name,
        arity,
        params,
        return_type,
        provenance: TypeProvenance::Declared(sig.span),
        line: None,
        declared: Some(Arc::new(declared)),
    })
}

/// The types of one module as `beamtalk_spec_reader.erl` printed them, read when
/// something first asks for them.
#[derive(Debug)]
pub(super) struct SpecTable {
    term: String,
    read: OnceLock<SpecTableContents>,
}

#[derive(Debug)]
struct SpecTableContents {
    signatures: Vec<FunctionSignature>,
    exports_without_signature: HashSet<(String, u8)>,
    process_calls: HashMap<(String, u8), Vec<String>>,
}

impl SpecTable {
    fn new(term: &str) -> Self {
        Self {
            term: term.to_string(),
            read: OnceLock::new(),
        }
    }

    fn read(&self) -> &SpecTableContents {
        self.read.get_or_init(|| {
            let (signatures, exports) = parse_erlang_spec_term(&self.term);
            SpecTableContents {
                signatures,
                exports_without_signature: exports.into_iter().collect(),
                process_calls: parse_process_calls(&self.term),
            }
        })
    }

    #[cfg(test)]
    pub(super) fn is_read(&self) -> bool {
        self.read.get().is_some()
    }

    pub(super) fn signatures(&self) -> &[FunctionSignature] {
        &self.read().signatures
    }

    pub(super) fn exports_without_signature(&self) -> &HashSet<(String, u8)> {
        &self.read().exports_without_signature
    }

    /// The process-tied calls (`ets:new/2`) that `function` reaches, by its name
    /// as the spec reader printed it.
    pub(super) fn process_calls(&self, function: &str, arity: u8) -> &[String] {
        self.read()
            .process_calls
            .get(&(function.to_string(), arity))
            .map_or(&[], Vec::as_slice)
    }

    /// Appends the printed types to `out`, each `line => N` of a function without
    /// its number. No type can hold that text: the reader prints an integer literal
    /// as `Integer`, and a map key as `#line`.
    pub(super) fn write_without_line_numbers(&self, out: &mut String) {
        const LINE: &str = "line => ";
        out.reserve(self.term.len());
        let mut is_key = false;
        for part in self.term.split_inclusive(LINE) {
            out.push_str(if is_key {
                part.trim_start_matches(|c: char| c.is_ascii_digit())
            } else {
                part
            });
            is_key = part
                .strip_suffix(LINE)
                .is_some_and(|before| before.ends_with([',', '{']));
        }
    }
}

/// Parses a `beamtalk-specs-module:` line and registers the specs in the registry.
/// The types themselves are read on the first use of the module.
///
/// Returns the module name on success, or `None` if the line is not a specs
/// module line or cannot be parsed.
///
/// ## Protocol Format
///
/// ```text
/// beamtalk-specs-module:lists:[#{name => <<"reverse">>, ...}]
/// ```
///
/// The Erlang term is a list of maps with keys: `name` (binary), `arity`
/// (integer), `params` (list of `#{name, type}` maps), `return_type` (binary).
///
/// Entries carrying `export_only => true` (and no type keys) name an exported
/// function that has no `-spec` (BT-4574). They are kept apart from the
/// signatures, as [`NativeTypeRegistry::register_module_exports`] does, so they
/// add no type information — only "this function is exported", which the
/// stub drift check needs.
pub fn parse_specs_line(line: &str, registry: &mut NativeTypeRegistry) -> Option<String> {
    let rest = line.strip_prefix(SPECS_MODULE_PREFIX)?;

    // Split on first ':' to get module_name and erlang_term
    let colon_pos = rest.find(':')?;
    let module_name = &rest[..colon_pos];
    let term_str = &rest[colon_pos + 1..];

    if module_name.is_empty() {
        return None;
    }

    registry.register_table(module_name, SpecTable::new(term_str));

    Some(module_name.to_string())
}

/// Checks whether a line is a specs module protocol line.
#[must_use]
pub fn is_specs_line(line: &str) -> bool {
    line.starts_with(SPECS_MODULE_PREFIX)
}

/// Checks whether a line signals specs result completion.
#[must_use]
pub fn is_specs_result_ok(line: &str) -> bool {
    line == "beamtalk-specs-result-ok"
}

/// Checks whether a line signals specs result failure.
#[must_use]
pub fn is_specs_result_error(line: &str) -> bool {
    line == "beamtalk-specs-result-error"
}

/// Parses a printed Erlang term (list of spec maps) into function signatures.
///
/// The Erlang term format (printed via `~0tp`):
/// ```erlang
/// [#{arity => 1,name => <<"reverse">>,
///    params => [#{name => <<"list">>,type => <<"List">>}],
///    return_type => <<"List">>}]
/// ```
///
/// This is a best-effort parser for the specific format emitted by
/// `beamtalk_spec_reader.erl`. It handles the structural patterns we emit
/// rather than implementing a full Erlang term parser.
///
/// Returns the spec'd signatures plus the canonical `(name, arity)` of every
/// `export_only` entry (an exported function with no `-spec`).
fn parse_erlang_spec_term(term: &str) -> (Vec<FunctionSignature>, Vec<(String, u8)>) {
    let trimmed = term.trim();

    // The term should be a list: [...]
    let inner = match trimmed.strip_prefix('[').and_then(|s| s.strip_suffix(']')) {
        Some(s) => s.trim(),
        None => return (vec![], vec![]),
    };

    if inner.is_empty() {
        return (vec![], vec![]);
    }

    // Split into individual map entries at top-level `#{` boundaries
    let maps = split_top_level_maps(inner);

    let mut parsed: Vec<(bool, FunctionSignature)> = Vec::with_capacity(maps.len());
    let mut exports: Vec<(String, u8)> = Vec::new();
    for map_str in &maps {
        if let Some(export) = parse_export_only_map(map_str) {
            exports.push(export);
        } else if let Some(entry) = parse_spec_map(map_str) {
            parsed.push(entry);
        }
    }

    // Deduplicate keyword aliases that normalize to the same (name, arity).
    // E.g., `terminateChild/2`, `'terminateChild:class:'/2`, and
    // `'terminateChild:child:'/2` all normalize to `terminateChild/2`.
    // Prefer the bare-name spec (no colons in raw name) over keyword aliases,
    // since the bare spec's parameter names are canonical.
    let mut seen: HashMap<(String, u8), (usize, bool)> = HashMap::new();
    let mut result: Vec<FunctionSignature> = Vec::with_capacity(parsed.len());

    for (is_bare, sig) in parsed {
        let key = (sig.name.clone(), sig.arity);
        if let Some(&(idx, was_bare)) = seen.get(&key) {
            // Already have one — replace only if the new one is bare and the old was not
            if is_bare && !was_bare {
                result[idx] = sig;
                seen.insert(key, (idx, true));
            }
            // Otherwise keep the existing entry
        } else {
            seen.insert(key, (result.len(), is_bare));
            result.push(sig);
        }
    }

    (result, exports)
}

/// The `process_calls => [<<"ets:new/2">>]` of every entry that has one, by
/// canonical `(name, arity)` (BT-7199).
fn parse_process_calls(term: &str) -> HashMap<(String, u8), Vec<String>> {
    const KEY: &str = "process_calls => [";
    if !term.contains(KEY) {
        return HashMap::new();
    }
    let inner = term.trim().trim_start_matches('[').trim_end_matches(']');
    split_top_level_maps(inner)
        .iter()
        .filter_map(|map| {
            let (_, rest) = map.split_once(KEY)?;
            let (list, _) = rest.split_once(']')?;
            let calls = list
                .split(',')
                .map(|call| {
                    call.trim()
                        .trim_start_matches("<<\"")
                        .trim_end_matches("\">>")
                })
                .map(str::to_string)
                .collect();
            let name = canonical_function_name(&extract_binary_value(map, "name")?);
            let arity = u8::try_from(extract_integer_value(map, "arity")?).ok()?;
            Some(((name, arity), calls))
        })
        .collect()
}

/// Parses an `export_only` entry — `#{arity => 1,name => <<"to_public">>,
/// export_only => true}`, keys in any order — into its canonical
/// `(name, arity)`. Returns `None` for any other map (a spec entry).
fn parse_export_only_map(map_str: &str) -> Option<(String, u8)> {
    let inner = map_str
        .trim()
        .strip_prefix("#{")
        .and_then(|s| s.strip_suffix('}'))?;
    if !inner.contains("export_only => true") {
        return None;
    }
    let name = canonical_function_name(&extract_binary_value(inner, "name")?);
    let arity = u8::try_from(extract_integer_value(inner, "arity")?).ok()?;
    Some((name, arity))
}

/// Parses a single Erlang map representing a spec entry.
///
/// Expected format:
/// ```erlang
/// #{arity => 1,name => <<"reverse">>,
///   params => [#{name => <<"list">>,type => <<"List">>}],
///   return_type => <<"List">>}
/// ```
/// Returns `(is_bare_name, signature)` where `is_bare_name` is true when
/// the raw Erlang function name has no colons (i.e., it's not a keyword alias).
fn parse_spec_map(map_str: &str) -> Option<(bool, FunctionSignature)> {
    let inner = map_str
        .trim()
        .strip_prefix("#{")
        .and_then(|s| s.strip_suffix('}'))?;

    let raw_name = extract_binary_value(inner, "name")?;
    let is_bare = !raw_name.contains(':');
    // Normalize the function name to match selector_to_function/1 in
    // beamtalk_erlang_proxy: strip everything from the first colon onward.
    // E.g., "readAll:" → "readAll", "new:type:" → "new".
    // Unary names without colons pass through unchanged.
    // We normalize here (not in the spec reader) so that Erlang-side
    // consumers like dedupe_keyword_aliases retain the original colon form.
    let name = canonical_function_name(&raw_name);
    let arity = extract_integer_value(inner, "arity")?;
    let return_type_str = extract_binary_value(inner, "return_type")?;
    let params = extract_params_list(inner)?;
    let line = extract_integer_value(inner, "line").and_then(|v| u32::try_from(v).ok());

    Some((
        is_bare,
        FunctionSignature {
            name,
            arity: u8::try_from(arity).ok()?,
            params,
            return_type: map_type_name(&return_type_str),
            provenance: TypeProvenance::Extracted,
            line,
            declared: None,
        },
    ))
}

/// Normalizes a function name from the spec reader to its canonical bare form.
///
/// Keyword selectors (`"readAll:"`, `"new:type:"`) → first keyword (`"readAll"`, `"new"`),
/// unary selectors (`"reverse"`) → unchanged.
/// Cross-language conformance with `selector_to_function/1` in `beamtalk_erlang_proxy`
/// is enforced by `canonical_function_name_conformance.json` (read by both test suites).
fn canonical_function_name(name: &str) -> String {
    match name.find(':') {
        Some(pos) => name[..pos].to_string(),
        None => name.to_string(),
    }
}

/// Extracts a binary value (`<<"value">>`) for a given key from a map string.
fn extract_binary_value(map_inner: &str, key: &str) -> Option<String> {
    // Look for pattern: key => <<"value">>
    let key_pattern = format!("{key} => <<\"");
    let start = map_inner.find(&key_pattern)?;
    let value_start = start + key_pattern.len();
    let value_end = map_inner[value_start..].find("\">>")? + value_start;
    Some(map_inner[value_start..value_end].to_string())
}

/// Extracts an integer value for a given key from a map string.
fn extract_integer_value(map_inner: &str, key: &str) -> Option<usize> {
    // Look for pattern: key => N (where N is followed by , or end of string)
    let key_pattern = format!("{key} => ");
    let start = map_inner.find(&key_pattern)?;
    let value_start = start + key_pattern.len();
    let remaining = &map_inner[value_start..];

    // The integer ends at the next comma or end of string
    let end = remaining
        .find(|c: char| !c.is_ascii_digit())
        .unwrap_or(remaining.len());
    remaining[..end].parse().ok()
}

/// Extracts the params list from a map string.
///
/// Params format: `params => [#{name => <<"list">>,type => <<"List">>}]`
fn extract_params_list(map_inner: &str) -> Option<Vec<ParamType>> {
    let key_pattern = "params => [";
    let start = map_inner.find(key_pattern)?;
    let list_start = start + key_pattern.len();

    // Find the matching closing bracket, accounting for nested brackets
    let remaining = &map_inner[list_start..];
    let mut depth = 1;
    let mut end = 0;
    for (i, c) in remaining.char_indices() {
        match c {
            '[' => depth += 1,
            ']' => {
                depth -= 1;
                if depth == 0 {
                    end = i;
                    break;
                }
            }
            _ => {}
        }
    }

    let list_content = &remaining[..end];

    if list_content.trim().is_empty() {
        return Some(vec![]);
    }

    let param_maps = split_top_level_maps(list_content);
    let params = param_maps
        .iter()
        .filter_map(|pm| parse_param_map(pm))
        .collect();
    Some(params)
}

/// Parses a single param map: `#{name => <<"list">>,type => <<"List">>}`
fn parse_param_map(map_str: &str) -> Option<ParamType> {
    let inner = map_str
        .trim()
        .strip_prefix("#{")
        .and_then(|s| s.strip_suffix('}'))?;

    let name = extract_binary_value(inner, "name")?;
    let type_name = extract_binary_value(inner, "type")?;

    Some(ParamType {
        keyword: Some(EcoString::from(name)),
        type_: map_type_name(&type_name),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-4734: the Rust half of the FFI map-shape conformance fixture. The
    /// Erlang half (`beamtalk_spec_reader_tests:ffi_map_shape_conformance_test_`)
    /// checks that the reader emits `emitted` for each Erlang type; this checks
    /// that the shared brace-aware parser reads `emitted` as `shape` (or not as
    /// a shape at all when `shape` is null), and that it resolves to a type.
    #[test]
    fn ffi_map_shape_conformance_matches_reader_fixture() {
        use crate::semantic_analysis::class_hierarchy::{DeclaredShapeField, DeclaredType};

        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join(
            "../../runtime/apps/beamtalk_compiler/test/fixtures/ffi_map_shape_conformance.json",
        );
        let raw = std::fs::read_to_string(&path)
            .unwrap_or_else(|e| panic!("read fixture {}: {e}", path.display()));
        let fixture: serde_json::Value = serde_json::from_str(&raw).expect("fixture is JSON");
        let cases = fixture["cases"].as_array().expect("cases array");
        assert!(cases.len() >= 15, "fixture shrank unexpectedly");

        for case in cases {
            let name = case["name"].as_str().expect("name");
            let emitted = case["emitted"].as_str().expect("emitted");
            let parsed = DeclaredType::parse(emitted);
            let resolved = map_type_name(emitted);
            if case["shape"].is_null() {
                assert!(
                    !matches!(parsed, DeclaredType::Shape { .. }),
                    "{name}: {emitted:?} must not parse as a shape, got {parsed:?}"
                );
                continue;
            }
            let expected_fields: Vec<DeclaredShapeField> = case["shape"]["fields"]
                .as_array()
                .expect("fields")
                .iter()
                .map(|f| DeclaredShapeField {
                    key: f["key"].as_str().expect("key").into(),
                    value: DeclaredType::parse(f["value"].as_str().expect("value")),
                    optional: f["optional"].as_bool().expect("optional"),
                })
                .collect();
            let expected = DeclaredType::Shape {
                fields: expected_fields,
                open: case["shape"]["open"].as_bool().expect("open"),
            };
            assert_eq!(parsed, expected, "{name}: {emitted:?}");
            assert!(
                matches!(resolved, InferredType::Shape { .. }),
                "{name}: {emitted:?} must resolve to a shape type, got {resolved:?}"
            );
        }
    }

    // -----------------------------------------------------------------------
    // map_type_name tests
    // -----------------------------------------------------------------------

    /// One row per case: `(case, spec type name, expected type)`. The case name
    /// is in the failure message.
    fn map_type_name_cases() -> Vec<(&'static str, &'static str, InferredType)> {
        vec![
            ("integer", "Integer", InferredType::known("Integer")),
            ("string", "String", InferredType::known("String")),
            ("boolean", "Boolean", InferredType::known("Boolean")),
            ("symbol", "Symbol", InferredType::known("Symbol")),
            ("list", "List", InferredType::known("List")),
            ("tuple", "Tuple", InferredType::known("Tuple")),
            (
                "dictionary",
                "Dictionary",
                InferredType::known("Dictionary"),
            ),
            ("pid", "Pid", InferredType::known("Pid")),
            ("block", "Block", InferredType::known("Block")),
            ("float", "Float", InferredType::known("Float")),
            ("number", "Number", InferredType::known("Number")),
            ("true", "True", InferredType::known("True")),
            ("false", "False", InferredType::known("False")),
            // `beamtalk_spec_reader.erl` emits `"Nil"` for the `nil`
            // atom type. `map_type_name` must not return a bare
            // `Known("Nil")` pseudo-class. Folding onto the canonical resolver's
            // `resolve_type_keyword` normalisation resolves it to the real nil
            // class, `UndefinedObject`, so `isNil`/`ifNil:` narrowing recognises
            // FFI-typed `Nil` members exactly like a source-written `Integer |
            // Nil` annotation.
            ("nil", "Nil", InferredType::known("UndefinedObject")),
            (
                "union",
                "Integer | String",
                InferredType::simple_union(&["Integer", "String"]),
            ),
            // A narrow atom-union spec is emitted by the spec reader as a
            // singleton union string (`#text | #json`). It must parse into a union
            // of `Known("#text")` / `Known("#json")` — the same representation the
            // source annotation `-> #text | #json` resolves to.
            (
                "singleton_union",
                "#text | #json",
                InferredType::simple_union(&["#text", "#json"]),
            ),
            // A lone singleton (no union) parses to a bare `Known("#text")`.
            ("single_singleton", "#text", InferredType::singleton("text")),
            ("trimmed", "  Integer  ", InferredType::known("Integer")),
        ]
    }

    #[test]
    fn map_type_name_maps_plain_names() {
        for (case, spec, expected) in map_type_name_cases() {
            assert_eq!(map_type_name(spec), expected, "case `{case}`: {spec:?}");
        }
    }

    #[test]
    fn map_type_name_dynamic() {
        let ty = map_type_name("Dynamic");
        match ty {
            InferredType::Dynamic(reason) => assert_eq!(reason, DynamicReason::DynamicSpec),
            other => panic!("expected Dynamic(DynamicSpec), got {other:?}"),
        }
    }

    // -----------------------------------------------------------------------
    // Parametric collection element types
    // -----------------------------------------------------------------------

    #[test]
    fn map_type_name_list_with_element() {
        // `[integer()]` → `List(Integer)`
        let ty = map_type_name("List(Integer)");
        assert_eq!(
            ty,
            InferredType::Known {
                class_name: EcoString::from("List"),
                type_args: vec![InferredType::known("Integer")],
                provenance: TypeProvenance::Extracted,
            }
        );
    }

    #[test]
    fn map_type_name_tuple_positional_elements() {
        // `{atom(), pos_integer(), atom()}` → `Tuple(Symbol, Integer, Symbol)`
        let ty = map_type_name("Tuple(Symbol, Integer, Symbol)");
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = ty
        else {
            panic!("expected Known Tuple, got {ty:?}");
        };
        assert_eq!(class_name, "Tuple");
        assert_eq!(
            type_args,
            vec![
                InferredType::known("Symbol"),
                InferredType::known("Integer"),
                InferredType::known("Symbol"),
            ]
        );
    }

    #[test]
    fn map_type_name_nested_parametric() {
        // `Result(List(String), Symbol)` keeps both layers.
        let ty = map_type_name("Result(List(String), Symbol)");
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = ty
        else {
            panic!("expected Known Result, got {ty:?}");
        };
        assert_eq!(class_name, "Result");
        assert_eq!(type_args.len(), 2);
        assert_eq!(
            type_args[0],
            InferredType::Known {
                class_name: EcoString::from("List"),
                type_args: vec![InferredType::known("String")],
                provenance: TypeProvenance::Extracted,
            }
        );
        assert_eq!(type_args[1], InferredType::known("Symbol"));
    }

    #[test]
    fn map_type_name_union_inside_element_not_split_at_top() {
        // `List(String | Binary)` must parse as a List whose single element
        // type is the union — not as a top-level union.
        let ty = map_type_name("List(String | Binary)");
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = ty
        else {
            panic!("expected Known List, got {ty:?}");
        };
        assert_eq!(class_name, "List");
        assert_eq!(type_args.len(), 1);
        assert_eq!(
            type_args[0],
            InferredType::simple_union(&["String", "Binary"])
        );
    }

    /// BT-7199: the process-tied calls of a function come with its entry, spec'd
    /// or not, and stay when a stub replaces the module's types.
    #[test]
    fn process_calls_are_read_from_both_kinds_of_entry() {
        let line = r#"beamtalk-specs-module:n:[#{arity => 1,line => 3,name => <<"open">>,params => [#{name => <<"x">>,type => <<"Dictionary">>}],process_calls => [<<"erlang:link/1">>,<<"ets:new/2">>],return_type => <<"Tuple">>},#{arity => 0,export_only => true,name => <<"bare">>,process_calls => [<<"ets:new/2">>]},#{arity => 0,export_only => true,name => <<"pure">>}]"#;
        let mut registry = NativeTypeRegistry::new();
        parse_specs_line(line, &mut registry).unwrap();
        let check = |registry: &NativeTypeRegistry| {
            assert_eq!(
                registry.process_calls("n", "open", 1),
                ["erlang:link/1", "ets:new/2"]
            );
            assert_eq!(registry.process_calls("n", "bare", 0), ["ets:new/2"]);
            assert!(registry.process_calls("n", "pure", 0).is_empty());
            assert!(registry.process_calls("n", "open", 2).is_empty());
            assert!(registry.process_calls("other", "open", 1).is_empty());
        };
        check(&registry);
        let before = registry.fingerprint();
        registry.upsert_functions("n", Vec::new());
        check(&registry);
        assert!(before.contains("ets:new/2") && registry.fingerprint().contains("ets:new/2"));
    }

    /// BT-4574: `export_only` entries (exported functions with no `-spec`)
    /// register as exports, never as signatures.
    #[test]
    fn parse_specs_line_export_only_entries() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:jose_jwk:[#{arity => 1,name => <<\"from_map\">>,params => [#{name => <<\"m\">>,type => <<\"Dictionary\">>}],return_type => <<\"Tuple\">>},#{arity => 1,name => <<\"to_public\">>,export_only => true},#{arity => 2,export_only => true,name => <<\"sign:with:\">>}]";
        assert_eq!(
            parse_specs_line(line, &mut reg).as_deref(),
            Some("jose_jwk")
        );

        assert_eq!(reg.module_functions("jose_jwk").unwrap().len(), 1);
        assert!(reg.lookup("jose_jwk", "to_public", 1).is_none());
        assert!(reg.exports_function("jose_jwk", "to_public", 1));
        assert!(reg.exports_function("jose_jwk", "from_map", 1));
        // Keyword-alias names are canonicalized like spec names.
        assert!(reg.exports_function("jose_jwk", "sign", 2));
        assert!(!reg.exports_function("jose_jwk", "to_public", 2));
    }

    /// A module with no specs at all is still registered, with its exports.
    #[test]
    fn parse_specs_line_only_export_only_entries() {
        let mut reg = NativeTypeRegistry::new();
        let line =
            "beamtalk-specs-module:nospecs:[#{arity => 0,name => <<\"f\">>,export_only => true}]";
        parse_specs_line(line, &mut reg);
        assert!(reg.has_module("nospecs"));
        assert!(reg.module_functions("nospecs").unwrap().is_empty());
        assert!(reg.exports_function("nospecs", "f", 0));
    }

    #[test]
    fn parse_specs_line_list_element_type() {
        // A spec emitting `List(Symbol)` parses element types into type_args.
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:mymod:[#{arity => 1,name => <<\"names\">>,params => [#{name => <<\"x\">>,type => <<\"Dynamic\">>}],return_type => <<\"List(Symbol)\">>}]";
        parse_specs_line(line, &mut reg);
        let sig = reg.lookup("mymod", "names", 1).unwrap();
        assert_eq!(
            sig.return_type,
            InferredType::Known {
                class_name: EcoString::from("List"),
                type_args: vec![InferredType::known("Symbol")],
                provenance: TypeProvenance::Extracted,
            }
        );
    }

    #[test]
    fn parse_specs_line_singleton_union_return_type() {
        // End-to-end: a spec line whose return_type is a singleton union
        // registers a union of singleton members (not bare Symbol).
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:beamtalk_logging_config:[#{arity => 0,name => <<\"logFormat\">>,params => [],return_type => <<\"#text | #json\">>}]";
        parse_specs_line(line, &mut reg);
        let sig = reg
            .lookup("beamtalk_logging_config", "logFormat", 0)
            .unwrap();
        assert_eq!(
            sig.return_type,
            InferredType::simple_union(&["#text", "#json"])
        );
    }

    #[test]
    fn map_type_name_union_with_dynamic() {
        // If any member is Dynamic, union_of returns Dynamic
        let ty = map_type_name("Integer | Dynamic");
        match ty {
            InferredType::Dynamic(reason) => assert_eq!(reason, DynamicReason::DynamicSpec),
            other => panic!("expected Dynamic(DynamicSpec), got {other:?}"),
        }
    }

    #[test]
    fn map_type_name_extracted_provenance() {
        let ty = map_type_name("Integer");
        match ty {
            InferredType::Known { provenance, .. } => {
                assert_eq!(provenance, TypeProvenance::Extracted);
            }
            _ => panic!("expected Known type"),
        }
    }

    // -----------------------------------------------------------------------
    // Protocol line detection
    // -----------------------------------------------------------------------

    #[test]
    fn is_specs_line_detects_prefix() {
        assert!(is_specs_line("beamtalk-specs-module:lists:[#{arity => 1}]"));
        assert!(!is_specs_line("beamtalk-compile-module:lists"));
        assert!(!is_specs_line("some random line"));
    }

    #[test]
    fn is_specs_result_ok_detects() {
        assert!(is_specs_result_ok("beamtalk-specs-result-ok"));
        assert!(!is_specs_result_ok("beamtalk-specs-result-error"));
    }

    #[test]
    fn is_specs_result_error_detects() {
        assert!(is_specs_result_error("beamtalk-specs-result-error"));
        assert!(!is_specs_result_error("beamtalk-specs-result-ok"));
    }

    // -----------------------------------------------------------------------
    // parse_specs_line integration tests
    // -----------------------------------------------------------------------

    fn registry_of(line: &str) -> NativeTypeRegistry {
        let mut registry = NativeTypeRegistry::new();
        parse_specs_line(line, &mut registry).expect("a specs line");
        registry
    }

    /// Nothing a build with nothing to compile asks for reads a module's types.
    #[test]
    fn types_are_read_when_their_module_is_first_asked_for() {
        let mut registry = registry_of(
            r#"beamtalk-specs-module:a:[#{arity => 0,name => <<"f">>,params => [],return_type => <<"Integer">>}]"#,
        );
        parse_specs_line(
            r#"beamtalk-specs-module:b:[#{arity => 0,name => <<"g">>,params => [],return_type => <<"String">>}]"#,
            &mut registry,
        );
        let mut all = NativeTypeRegistry::new();
        all.merge(registry);
        all.trust_all_modules();
        assert!(all.has_module("a") && all.has_module("b"));
        assert_eq!(all.module_count(), 2);
        assert!(!all.fingerprint().is_empty());
        assert_eq!(all.modules_read(), Vec::<&str>::new());

        let copy = all.clone();
        assert!(copy.proves_no_result_coercion("a", "f", 0));
        assert_eq!(all.modules_read(), ["a"], "clones share what one has read");
    }

    /// A stub changes one function of an extracted module; its other functions, its
    /// exports without a `-spec` and its trust stay.
    #[test]
    fn a_stub_over_an_extracted_module_keeps_the_rest_of_it() {
        let mut registry = registry_of(
            r#"beamtalk-specs-module:m:[#{arity => 0,name => <<"f">>,params => [],return_type => <<"Integer">>},#{arity => 0,name => <<"g">>,params => [],return_type => <<"Integer">>},#{arity => 2,export_only => true,name => <<"bare">>}]"#,
        );
        registry.trust_all_modules();
        let extracted = registry.fingerprint();
        let mut stub = registry.lookup("m", "g", 0).unwrap().clone();
        stub.return_type = InferredType::known("String");
        registry.upsert_functions("m", vec![stub]);

        let returns = |name: &str| registry.lookup("m", name, 0).unwrap().return_type.clone();
        assert_eq!(returns("f"), map_type_name("Integer"));
        assert_eq!(returns("g"), InferredType::known("String"));
        assert_eq!(registry.function_count(), 2);
        assert!(registry.exports_function("m", "bare", 2));
        assert!(registry.is_result_trusted("m"));
        assert_ne!(registry.fingerprint(), extracted);
    }

    /// The fingerprint changes with a type, an export and a parameter's name, and not
    /// when a function moves inside its file, wherever `line` stands in the entry. A
    /// map key named `line` is part of a type.
    #[test]
    fn the_fingerprint_of_extracted_types_leaves_out_line_numbers_only() {
        let of =
            |entry: &str| registry_of(&format!("beamtalk-specs-module:m:[{entry}]")).fingerprint();
        let entry = |line: &str, name: &str, returns: &str| {
            of(&format!(
                r#"#{{arity => 1,line => {line},name => <<"f">>,params => [#{{name => <<"{name}">>,type => <<"List">>}}],return_type => <<"{returns}">>}}"#
            ))
        };
        let base = entry("7", "xs", "Integer");
        assert_eq!(base, entry("4711", "xs", "Integer"));
        assert_ne!(base, entry("7", "ys", "Integer"));
        assert_ne!(base, entry("7", "xs", "String"));
        assert_ne!(
            entry("7", "xs", "#{#line => Integer}"),
            entry("7", "xs", "#{#line => String}")
        );
        let first = |line: &str| {
            of(&format!(
                r#"#{{line => {line},arity => 0,name => <<"f">>,params => [],return_type => <<"List">>}}"#
            ))
        };
        assert_eq!(first("7"), first("4711"));
        assert_ne!(
            of(r#"#{arity => 1,export_only => true,name => <<"f">>}"#),
            of(r#"#{arity => 2,export_only => true,name => <<"f">>}"#)
        );
    }

    #[test]
    fn parse_specs_line_single_function() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 1,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";

        let result = parse_specs_line(line, &mut reg);
        assert_eq!(result, Some("lists".to_string()));
        assert!(reg.has_module("lists"));

        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.return_type, InferredType::known("List"));
        assert_eq!(sig.params.len(), 1);
        assert_eq!(sig.params[0].keyword, Some(EcoString::from("list")));
        assert_eq!(sig.params[0].type_, InferredType::known("List"));
    }

    #[test]
    fn parse_specs_line_multiple_functions() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 1,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>},#{arity => 1,name => <<\"sort\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";

        let result = parse_specs_line(line, &mut reg);
        assert_eq!(result, Some("lists".to_string()));

        let fns = reg.module_functions("lists").unwrap();
        assert_eq!(fns.len(), 2);
        assert!(reg.lookup("lists", "reverse", 1).is_some());
        assert!(reg.lookup("lists", "sort", 1).is_some());
    }

    #[test]
    fn parse_specs_line_multi_param_function() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 2,name => <<\"seq\">>,params => [#{name => <<\"from\">>,type => <<\"Integer\">>},#{name => <<\"to\">>,type => <<\"Integer\">>}],return_type => <<\"List\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("lists", "seq", 2).unwrap();
        assert_eq!(sig.return_type, InferredType::known("List"));
        assert_eq!(sig.params.len(), 2);
        assert_eq!(sig.params[0].keyword, Some(EcoString::from("from")));
        assert_eq!(sig.params[0].type_, InferredType::known("Integer"));
        assert_eq!(sig.params[1].keyword, Some(EcoString::from("to")));
        assert_eq!(sig.params[1].type_, InferredType::known("Integer"));
    }

    #[test]
    fn parse_specs_line_union_return_type() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:maps:[#{arity => 2,name => <<\"find\">>,params => [#{name => <<\"key\">>,type => <<\"Dynamic\">>},#{name => <<\"map\">>,type => <<\"Dictionary\">>}],return_type => <<\"Tuple | Symbol\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("maps", "find", 2).unwrap();
        assert_eq!(
            sig.return_type,
            InferredType::simple_union(&["Tuple", "Symbol"])
        );
    }

    #[test]
    fn parse_specs_line_nullary_function() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:erlang:[#{arity => 0,name => <<\"node\">>,params => [],return_type => <<\"Symbol\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("erlang", "node", 0).unwrap();
        assert_eq!(sig.return_type, InferredType::known("Symbol"));
        assert!(sig.params.is_empty());
    }

    #[test]
    fn parse_specs_line_empty_list() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:empty_mod:[]";

        let result = parse_specs_line(line, &mut reg);
        assert_eq!(result, Some("empty_mod".to_string()));
        assert!(reg.has_module("empty_mod"));

        let fns = reg.module_functions("empty_mod").unwrap();
        assert!(fns.is_empty());
    }

    #[test]
    fn parse_specs_line_not_a_specs_line() {
        let mut reg = NativeTypeRegistry::new();
        let result = parse_specs_line("beamtalk-compile-module:lists", &mut reg);
        assert!(result.is_none());
    }

    #[test]
    fn parse_specs_line_empty_module_name() {
        let mut reg = NativeTypeRegistry::new();
        let result = parse_specs_line("beamtalk-specs-module::[]", &mut reg);
        assert!(result.is_none());
    }

    #[test]
    fn parse_specs_line_dynamic_return_type() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:erlang:[#{arity => 1,name => <<\"apply\">>,params => [#{name => <<\"fun\">>,type => <<\"Dynamic\">>}],return_type => <<\"Dynamic\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("erlang", "apply", 1).unwrap();
        assert_eq!(
            sig.return_type,
            InferredType::Dynamic(DynamicReason::DynamicSpec)
        );
    }

    #[test]
    fn parse_specs_line_extracted_provenance() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 1,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.provenance, TypeProvenance::Extracted);
    }

    #[test]
    fn parse_specs_line_with_line_number() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 1,line => 156,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.line, Some(156));
    }

    #[test]
    fn parse_specs_line_without_line_number() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:lists:[#{arity => 1,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";

        parse_specs_line(line, &mut reg);

        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.line, None);
    }

    // -----------------------------------------------------------------------
    // canonical_function_name tests
    // -----------------------------------------------------------------------

    #[test]
    fn canonical_name_unary_unchanged() {
        assert_eq!(canonical_function_name("reverse"), "reverse");
    }

    #[test]
    fn canonical_name_single_keyword_strips_colon() {
        assert_eq!(canonical_function_name("readAll:"), "readAll");
    }

    #[test]
    fn canonical_name_multi_keyword_takes_first() {
        assert_eq!(canonical_function_name("new:type:"), "new");
    }

    #[test]
    fn canonical_function_name_conformance_fixtures() {
        // Single source of truth: the shared JSON corpus also read by the
        // Erlang-side `selector_to_function_conformance_test_/0` in
        // `beamtalk_erlang_proxy_tests`. To add or change a case, edit the
        // JSON only — both sides pick it up automatically.
        let path = beamtalk_workspace::cargo_workspace_root!().join(
            "runtime/apps/beamtalk_runtime/test/fixtures/canonical_function_name_conformance.json",
        );
        let raw = std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("read {path:?}: {e}"));
        let cases: Vec<serde_json::Value> =
            serde_json::from_str(&raw).expect("canonical_function_name_conformance.json is valid");
        assert!(!cases.is_empty());
        for case in &cases {
            let selector = case["selector"].as_str().expect("case.selector");
            let expected = case["expected"].as_str().expect("case.expected");
            assert_eq!(
                canonical_function_name(selector),
                expected,
                "canonical_function_name({selector:?}) mismatch"
            );
        }
    }

    #[test]
    fn canonical_name_parsed_spec_has_bare_name() {
        // Verify that a spec with a colon-suffixed name gets normalized
        // when parsed into a FunctionSignature.
        let line = "beamtalk-specs-module:beamtalk_file:[#{arity => 1,name => <<\"readAll:\">>,params => [#{name => <<\"path\">>,type => <<\"String\">>}],return_type => <<\"Result\">>}]";
        let mut reg = NativeTypeRegistry::new();
        parse_specs_line(line, &mut reg);
        // Should find by bare name, not "readAll:"
        assert!(reg.lookup("beamtalk_file", "readAll", 1).is_some());
        assert!(reg.lookup("beamtalk_file", "readAll:", 1).is_none());
    }

    #[test]
    fn dedup_keyword_aliases_prefers_bare_spec() {
        // When 'terminateChild/2', 'terminateChild:class:/2', and
        // 'terminateChild:child:/2' all normalize to terminateChild/2,
        // the bare function's spec should win.
        let line = concat!(
            "beamtalk-specs-module:beamtalk_supervisor:[",
            "#{arity => 2,name => <<\"terminateChild:class:\">>,",
            "params => [#{name => <<\"arg\">>,type => <<\"Dynamic\">>},",
            "#{name => <<\"class\">>,type => <<\"Object\">>}],",
            "return_type => <<\"Nil\">>},",
            "#{arity => 2,name => <<\"terminateChild\">>,",
            "params => [#{name => <<\"arg\">>,type => <<\"Dynamic\">>},",
            "#{name => <<\"arg\">>,type => <<\"Dynamic\">>}],",
            "return_type => <<\"Nil\">>},",
            "#{arity => 2,name => <<\"terminateChild:child:\">>,",
            "params => [#{name => <<\"arg\">>,type => <<\"Dynamic\">>},",
            "#{name => <<\"child\">>,type => <<\"Dynamic\">>}],",
            "return_type => <<\"Nil\">>}]",
        );
        let mut reg = NativeTypeRegistry::new();
        parse_specs_line(line, &mut reg);

        // Should have exactly one entry for terminateChild/2
        let fns = reg.module_functions("beamtalk_supervisor").unwrap();
        let tc_fns: Vec<_> = fns
            .iter()
            .filter(|f| f.name == "terminateChild" && f.arity == 2)
            .collect();
        assert_eq!(tc_fns.len(), 1, "Should deduplicate to one entry");

        // The bare spec has unnamed "arg" params, not "class" from the alias
        let sig = tc_fns[0];
        assert_eq!(
            sig.params[1].keyword.as_deref(),
            Some("arg"),
            "Bare spec's unnamed param should win over keyword alias's 'class'"
        );
    }

    // -----------------------------------------------------------------------
    // Conformance with `beamtalk_spec_reader.erl`'s `map_type/1`
    // vocabulary — every string shape that function can emit
    // (runtime/apps/beamtalk_compiler/src/beamtalk_spec_reader.erl:849-948)
    // must parse *structurally*, not degrade to an opaque nominal class
    // whose name happens to be the whole string.
    // -----------------------------------------------------------------------

    /// (wire string, assertion) pair type for
    /// `map_type_name_conforms_to_spec_reader_vocabulary` below.
    type VocabCase = (&'static str, fn(&InferredType) -> bool);

    #[test]
    fn map_type_name_conforms_to_spec_reader_vocabulary() {
        // (wire string, assertion) pairs mirroring every `map_type/1` clause.
        // A `Known`/`Union`/`Dynamic`/`Never` result with a *shorter*
        // class-name than the input string is the structural-parse signal:
        // an unparsed shape would instead degrade to `Known(<whole string>)`.
        let cases: &[VocabCase] = &[
            ("Integer", |t| *t == InferredType::known("Integer")),
            ("Float", |t| *t == InferredType::known("Float")),
            ("Number", |t| *t == InferredType::known("Number")),
            ("String | Binary", |t| {
                *t == InferredType::simple_union(&["String", "Binary"])
            }),
            ("Boolean", |t| *t == InferredType::known("Boolean")),
            ("Symbol", |t| *t == InferredType::known("Symbol")),
            ("Pid", |t| *t == InferredType::known("Pid")),
            ("Block", |t| *t == InferredType::known("Block")),
            ("List", |t| *t == InferredType::known("List")),
            ("String | List", |t| {
                *t == InferredType::simple_union(&["String", "List"])
            }),
            ("List(Integer)", |t| {
                matches!(t, InferredType::Known { class_name, type_args, .. }
                    if class_name == "List" && type_args == &[InferredType::known("Integer")])
            }),
            ("Tuple", |t| *t == InferredType::known("Tuple")),
            ("Tuple(Symbol, Integer)", |t| {
                matches!(t, InferredType::Known { class_name, type_args, .. }
                    if class_name == "Tuple" && type_args.len() == 2)
            }),
            ("Dictionary", |t| *t == InferredType::known("Dictionary")),
            ("True", |t| *t == InferredType::known("True")),
            ("False", |t| *t == InferredType::known("False")),
            // The whole point — `Nil` must resolve to the
            // canonical nil class, not stay a `Known("Nil")` pseudo-class.
            ("Nil", |t| *t == InferredType::known("UndefinedObject")),
            ("Dynamic", |t| matches!(t, InferredType::Dynamic(_))),
            ("Result(Integer, Symbol)", |t| {
                matches!(t, InferredType::Known { class_name, type_args, .. }
                    if class_name == "Result" && type_args.len() == 2)
            }),
            ("#permanent | #temporary", |t| {
                *t == InferredType::simple_union(&["#permanent", "#temporary"])
            }),
        ];

        for (wire, check) in cases {
            let ty = map_type_name(wire);
            assert!(
                check(&ty),
                "wire string {wire:?} did not parse structurally: got {ty:?}"
            );
        }
    }

    // -----------------------------------------------------------------------
    // FFI Nil narrows correctly under `ifNil:`/`ifNotNil:`. Full checker-level
    // narrowing coverage (`ifNil:`, `isNil`) lives in `tests/ffi.rs`
    // (`bt3080_ffi_nil_union_narrows_under_if_nil_if_not_nil`); this is the
    // registry-level guarantee that test depends on: an FFI spec's `Integer |
    // Nil` return type resolves its `Nil` member to `UndefinedObject`.
    // -----------------------------------------------------------------------

    #[test]
    fn parse_specs_line_integer_or_nil_return_normalizes_nil_member() {
        let mut reg = NativeTypeRegistry::new();
        let line = "beamtalk-specs-module:mymod:[#{arity => 1,name => <<\"maybeInt\">>,\
            params => [#{name => <<\"x\">>,type => <<\"Dynamic\">>}],\
            return_type => <<\"Integer | Nil\">>}]";
        parse_specs_line(line, &mut reg);
        let sig = reg.lookup("mymod", "maybeInt", 1).unwrap();
        assert_eq!(
            sig.return_type,
            InferredType::simple_union(&["Integer", "UndefinedObject"]),
            "FFI `Nil` member must canonicalize to `UndefinedObject` so \
             isNil/ifNil: narrowing (which keys on UndefinedObject) \
             recognises it"
        );
    }

    // -----------------------------------------------------------------------
    // load_native_declarations tests (ADR 0075 Phase 2)
    // -----------------------------------------------------------------------

    fn parse_native_decls(source: &str) -> Vec<NativeDeclaration> {
        let tokens = crate::source_analysis::lex_with_eof(source);
        let (module, diagnostics) = crate::source_analysis::parse(tokens);
        let errors: Vec<_> = diagnostics
            .iter()
            .filter(|d| d.severity != crate::source_analysis::Severity::Lint)
            .collect();
        assert!(
            errors.is_empty(),
            "unexpected parse diagnostics: {errors:?}"
        );
        module.native_declarations
    }

    #[test]
    fn load_native_declarations_registers_typed_signature() {
        let decls = parse_native_decls("declare native: lists\n  reverse: list :: List -> List\n");
        let mut reg = NativeTypeRegistry::new();

        let diags = load_native_declarations(&decls, &mut reg);

        assert!(diags.is_empty());
        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.params.len(), 1);
        assert_eq!(sig.params[0].keyword.as_deref(), Some("list"));
        assert_eq!(sig.params[0].type_, InferredType::known("List"));
        assert_eq!(sig.return_type, InferredType::known("List"));
        assert!(matches!(sig.provenance, TypeProvenance::Declared(_)));
    }

    #[test]
    fn load_native_declarations_generic_type_param_is_not_resolved_at_load_time() {
        // ADR 0075: type parameters in native declarations (T, A, B, Acc) are
        // method-scoped, Hindley-Milner-style foralls — substituted per call
        // site during inference, not at spec-registration time. So `T` here
        // resolves to a bare `Known("T")` placeholder, not `Dynamic` or an
        // error.
        let decls =
            parse_native_decls("declare native: lists\n  reverse: list :: List(T) -> List(T)\n");
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&decls, &mut reg);

        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        let InferredType::Known {
            class_name,
            type_args,
            ..
        } = &sig.params[0].type_
        else {
            panic!("expected Known(List(T)), got {:?}", sig.params[0].type_);
        };
        assert_eq!(class_name.as_str(), "List");
        assert_eq!(type_args.len(), 1);
        assert!(matches!(
            &type_args[0],
            InferredType::TypeVar { name, .. } if name.as_str() == "T"
        ));
    }

    #[test]
    fn load_native_declarations_multi_keyword_signature() {
        let decls = parse_native_decls(
            "declare native: lists\n  seq: from :: Integer to: to :: Integer -> List(Integer)\n",
        );
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&decls, &mut reg);

        let sig = reg.lookup("lists", "seq", 2).unwrap();
        assert_eq!(sig.params.len(), 2);
        assert_eq!(sig.params[0].keyword.as_deref(), Some("from"));
        assert_eq!(sig.params[0].type_, InferredType::known("Integer"));
        assert_eq!(sig.params[1].keyword.as_deref(), Some("to"));
    }

    #[test]
    fn load_native_declarations_unary_signature() {
        let decls = parse_native_decls("declare native: erlang\n  node -> Symbol\n");
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&decls, &mut reg);

        let sig = reg.lookup("erlang", "node", 0).unwrap();
        assert!(sig.params.is_empty());
        assert_eq!(sig.return_type, InferredType::known("Symbol"));
    }

    #[test]
    fn load_native_declarations_untyped_param_and_return_are_unannotated_dynamic() {
        let decls = parse_native_decls("declare native: erlang\n  apply: fun with: args\n");
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&decls, &mut reg);

        let sig = reg.lookup("erlang", "apply", 2).unwrap();
        assert!(matches!(
            sig.params[0].type_,
            InferredType::Dynamic(DynamicReason::UnannotatedParam)
        ));
        assert!(matches!(
            sig.return_type,
            InferredType::Dynamic(DynamicReason::UnannotatedReturn)
        ));
    }

    #[test]
    fn load_native_declarations_accumulates_across_calls_for_same_module() {
        let first = parse_native_decls("declare native: lists\n  reverse: list -> List\n");
        let second = parse_native_decls("declare native: lists\n  sort: list -> List\n");
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&first, &mut reg);
        load_native_declarations(&second, &mut reg);

        assert_eq!(reg.module_functions("lists").unwrap().len(), 2);
        assert!(reg.lookup("lists", "reverse", 1).is_some());
        assert!(reg.lookup("lists", "sort", 1).is_some());
    }

    #[test]
    fn load_native_declarations_later_call_overrides_same_function_arity() {
        let first = parse_native_decls("declare native: lists\n  reverse: list -> Dynamic\n");
        let second = parse_native_decls("declare native: lists\n  reverse: list :: List -> List\n");
        let mut reg = NativeTypeRegistry::new();

        load_native_declarations(&first, &mut reg);
        load_native_declarations(&second, &mut reg);

        assert_eq!(reg.module_functions("lists").unwrap().len(), 1);
        let sig = reg.lookup("lists", "reverse", 1).unwrap();
        assert_eq!(sig.params[0].type_, InferredType::known("List"));
    }

    #[test]
    fn load_native_declarations_binary_selector_is_skipped_with_warning() {
        // `declare native:` bodies reuse the general protocol signature
        // parser, which accepts binary selectors — but Erlang function names
        // are never operators, so these can't become a FunctionSignature.
        let decls = parse_native_decls("declare native: lists\n  < other -> Boolean\n");
        let mut reg = NativeTypeRegistry::new();

        let diags = load_native_declarations(&decls, &mut reg);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("binary selectors"));
        assert!(!reg.has_module("lists") || reg.module_functions("lists").unwrap().is_empty());
    }

    #[test]
    fn native_declaration_signature_with_arity_over_u8_max_is_skipped_not_clamped() {
        // Regression: an out-of-range arity must be reported and skipped —
        // silently clamping to u8::MAX would register the signature under
        // the wrong (bogus) arity instead of rejecting it, the same way the
        // binary-selector case above is rejected rather than guessed at.
        use crate::ast::{CommentAttachment, Identifier, KeywordPart, MessageSelector};
        use crate::source_analysis::Span;

        let span = Span::new(0, 0);
        let keywords: Vec<KeywordPart> = (0..300)
            .map(|i| KeywordPart {
                keyword: format!("k{i}:").into(),
                span,
                block_receiver: crate::ast::BlockReceiver::default(),
            })
            .collect();
        let parameters = (0..300)
            .map(|i| {
                crate::ast::ParameterDefinition::new(Identifier {
                    name: format!("p{i}").into(),
                    span,
                })
            })
            .collect();
        let sig = ProtocolMethodSignature {
            selector: MessageSelector::Keyword(keywords),
            parameters,
            return_type: None,
            comments: CommentAttachment::default(),
            doc_comment: None,
            span,
        };

        let result =
            native_declaration_signature_to_function(&sig, &type_resolver::SubstitutionMap::new());

        assert!(
            matches!(result, Err(reason) if reason.contains("arity")),
            "expected an arity-related error, got {result:?}"
        );
    }
}
