// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Test suite for the compiler port (`beamtalk-compiler-port`'s ETF
//! request/response dispatch), including its ADR 0011 Phase 4
//! property-based tests.
//!
//! Tests are organized into feature-focused sub-modules:
//! - [`dispatch_and_hierarchy_meta`] — `handle_request` command-vocabulary
//!   dispatch, inline class definitions, REPL directive defaults, and
//!   class-hierarchy round-tripping through the ETF wire
//! - [`diagnostics_class_hierarchy`] — class-hierarchy / protocol-registry
//!   interplay in false-positive protocol-mismatch suppression
//! - [`type_aliases`] — `known_type_aliases` threading through
//!   `diagnostics/compile/compile_expression` and diagnostics-overrides
//!   loading
//! - [`completion_and_native_types`] — `resolve_completion_type`
//!   and `load_native_type_registry_from`
//! - [`span_resolution`] — ADR 0082 Phase 1 source-span commands
//! - [`class_module_index_and_categorization`] —
//!   `build_class_module_index_in_source`, `categorize_methods`
//! - [`module_naming_and_misc`] — `reindent_method_source`,
//!   `compile_expression_trace`, module-naming overrides, and standalone
//!   method-definition signature reporting
//! - [`compile_method`] — `compile_method` / method-mode diagnostics
//! - [`compile_roundtrip_proptest`] — `handle_compile()` /
//!   `handle_compile_expression()` never panic on near-valid input
//! - [`type_alias_declarations`] — ADR 0108 Phase 8 `type Name =
//!   ...` REPL declarations
//! - [`type_string_wire_fidelity`] — Type-annotation string
//!   fidelity across the compiler-port wire protocol
//! - [`protocol_sources_wire`] — `protocol_sources` (ADR 0127 §10a /
//!   BT-3593): a cross-file protocol's full source flattening a `uses:`
//!   line through the wire
//! - [`load_project_parity`] — BT-4322: `compile` typechecks a file with
//!   its own project's aliases, FFI specs, and `[diagnostics]` table,
//!   like `beamtalk build`
//! - [`same_file_extension_fold`] — BT-4721: same-file extensions fold into
//!   the host class; duplicates and native-actor instance extensions error
//! - [`lint_source`] — BT-7491: the findings that an edit of a class adds.
//! - [`format_source`] — BT-7486: a class file laid out like `beamtalk fmt`, unless the
//!   file it replaces was not
//! - [`warning_hints`] — BT-4449: each warning is a `#{message, hint?}`
//!   map, the diagnostic hint kept as its own field

use super::*;
// The compiler port's crate-root `main.rs` no longer imports the full ETF
// helper surface directly, nor the split-out `decode`/`respond`/`registry`/
// `handlers` internals it dispatches to (they moved with the code that
// needed them), so this test-support module re-exports what the test
// submodules reach for via their own `use super::*;`.
pub(crate) use beamtalk_etf::{
    atom, binary_from_str as binary, map_get, term_to_atom, term_to_string, term_to_string_list,
    term_to_usize,
};
pub(crate) use eetf::{List, Map, Term};
pub(crate) use proptest::prelude::*;

pub(crate) use crate::decode::parse_class_hierarchy_from_term;
pub(crate) use crate::handlers::completion::resolve_completion_type_response;
pub(crate) use crate::handlers::inline_definitions::derive_class_module_name;
pub(crate) use crate::registry::{load_diagnostics_overrides_from, load_native_type_registry_from};
pub(crate) use crate::respond::method_definition_ok_response;

/// Fixture source for the ADR 0082 Phase 1 span-resolution
/// commands, shared with the class-module-index and categorization tests
/// that exercise the same file.
pub(crate) const SPAN_FIXTURE: &str = "\
Object subclass: Counter

  increment => self.value := self.value + 1

  class new => self basicNew
";

/// Build an ETF Map for a `compile` request with the given source.
pub(crate) fn compile_request(source: &str) -> Map {
    Map::from([
        (atom("command"), atom("compile")),
        (atom("source"), binary(source)),
    ])
}

/// Build an ETF Map for a `compile_expression` request with the given source.
pub(crate) fn compile_expression_request(source: &str) -> Map {
    Map::from([
        (atom("command"), atom("compile_expression")),
        (atom("source"), binary(source)),
        (atom("module"), binary("bt@test_module")),
    ])
}

/// Extract the status atom from a response Term.
pub(crate) fn response_status(term: &Term) -> Option<String> {
    if let Term::Map(map) = term {
        map_get(map, "status").and_then(|t| {
            if let Term::Atom(a) = t {
                Some(a.name.clone())
            } else {
                None
            }
        })
    } else {
        None
    }
}

/// Extract the diagnostics list from a response Term.
pub(crate) fn response_diagnostics(term: &Term) -> Option<&List> {
    if let Term::Map(map) = term
        && let Some(Term::List(list)) = map_get(map, "diagnostics")
    {
        return Some(list);
    }
    None
}

/// Extract every diagnostic's `message` string from a `handle_diagnostics`
/// response.
pub(crate) fn diagnostic_messages(response: &Term) -> Vec<String> {
    let Term::Map(m) = response else {
        panic!("Expected map response: {response:?}");
    };
    let Some(Term::List(diagnostics)) = map_get(m, "diagnostics") else {
        panic!("Expected diagnostics list: {response:?}");
    };
    diagnostics
        .elements
        .iter()
        .map(|diag| {
            let Term::Map(dm) = diag else {
                panic!("Expected diagnostic map, got {diag:?}");
            };
            map_get(dm, "message")
                .and_then(term_to_string)
                .unwrap_or_default()
        })
        .collect()
}

/// Extract a string-valued (binary) field from a response Term.
pub(crate) fn response_field_str(term: &Term, key: &str) -> Option<String> {
    if let Term::Map(map) = term {
        map_get(map, key).and_then(term_to_string)
    } else {
        None
    }
}

/// Extract a list-of-binary-valued field from a response Term (e.g. `param_types`).
pub(crate) fn response_field_str_list(term: &Term, key: &str) -> Option<Vec<String>> {
    if let Term::Map(map) = term
        && let Some(Term::List(list)) = map_get(map, key)
    {
        return Some(list.elements.iter().filter_map(term_to_string).collect());
    }
    None
}

/// Decode a response's `warnings` field — one `#{message, hint?}` map per
/// warning (BT-4449) — back into [`crate::diagnostics::Warning`]s. Panics if
/// the response has no `warnings` list or an entry is not that shape.
pub(crate) fn response_warnings(term: &Term) -> Vec<crate::diagnostics::Warning> {
    let Term::Map(map) = term else {
        panic!("Expected map response: {term:?}");
    };
    let Some(Term::List(list)) = map_get(map, "warnings") else {
        panic!("Expected warnings list: {term:?}");
    };
    list.elements
        .iter()
        .map(|w| {
            let Term::Map(wm) = w else {
                panic!("Expected warning map, got: {w:?}");
            };
            crate::diagnostics::Warning {
                message: map_get(wm, "message")
                    .and_then(term_to_string)
                    .unwrap_or_else(|| panic!("warning without message: {w:?}")),
                hint: map_get(wm, "hint").and_then(term_to_string),
                line: match map_get(wm, "line") {
                    Some(Term::FixInteger(n)) => Some(u32::try_from(n.value).expect("a line")),
                    _ => None,
                },
                file: map_get(wm, "file").and_then(term_to_string),
                // A term, checked where it matters.
                subject: None,
            }
        })
        .collect()
}

/// The `message` of every warning in a response (see [`response_warnings`]).
pub(crate) fn response_warning_messages(term: &Term) -> Vec<String> {
    response_warnings(term)
        .into_iter()
        .map(|w| w.message)
        .collect()
}

mod batch_interfaces;
mod class_module_index_and_categorization;
mod compile_method;
mod compile_roundtrip_proptest;
mod completion_and_native_types;
mod constructor_check;
mod deep_input_stack_safety;
mod diagnostic_subject_wire;
mod diagnostics_class_hierarchy;
mod dispatch_and_hierarchy_meta;
mod expect_at_the_prompt;
mod expression_assignment;
mod format_source;
mod lint_source;
mod load_project_parity;
mod module_naming_and_misc;
mod protocol_sources_wire;
mod reply_atoms;
mod reserved_protocol_names;
mod same_file_extension_fold;
mod save_warnings;
mod source_queries;
mod span_resolution;
mod type_alias_declarations;
mod type_aliases;
mod type_string_wire_fidelity;
mod unknown_names_in_a_project;
mod verifier_warnings;
mod warning_hints;
