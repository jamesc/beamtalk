// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Query modules for language service operations.
//!
//! This module provides domain services (Providers) from the Language Service
//! context in the DDD model. Each provider implements a specific language
//! service capability:
//!
//! - [`completion_provider`] - Suggest completions at cursor position
//! - [`definition_provider`] - Go-to-definition (single-file and cross-file)
//! - [`diagnostic_provider`] - Collect errors and warnings
//! - [`document_symbols_provider`] - Return document outline symbols
//! - [`folding_range_provider`] - Return foldable ranges for section dividers
//! - [`hover_provider`] - Show information on hover
//! - [`implementors_provider`] - Find every class that defines a given selector
//! - [`references_provider`] - Find all references to a symbol across files
//! - [`return_value_fix_provider`] - The ADR 0133 "return the value instead" quick-fix
//! - [`signature_help_provider`] - Show parameter info for keyword messages
//!
//! **DDD Context:** Language Service
//!
//! These providers follow the DDD ubiquitous language where "Provider" is
//! the standard term for domain services that compute language service
//! responses. This aligns with LSP terminology (`CompletionProvider`,
//! `DiagnosticProvider`, `HoverProvider`) and makes the code self-documenting.
//!
//! ## References
//!
//! - DDD model: `docs/beamtalk-ddd-model.md` (Language Service Context)
//! - LSP specification: Language Server Protocol

pub mod all_sends_query;
pub mod announce_sites_query;
pub mod completion_provider;
pub(crate) mod cursor_context;
pub mod definition_provider;
pub mod diagnostic_provider;
pub mod document_symbols_provider;
mod erlang_modules;
pub mod ffi_sites_query;
pub mod field_accesses_query;
pub mod folding_range_provider;
pub mod hover_provider;
pub mod implementors_provider;
pub mod references_provider;
pub mod references_to_query;
pub mod return_value_fix_provider;
pub mod selector_rename_query;
pub mod senders_query;
pub(crate) mod shape_keys;
pub mod signature_help_provider;
pub(crate) mod signature_text;

use beamtalk_core::ast::{Expression, Module};
use beamtalk_core::semantic_analysis::type_checker::{NativeTypeRegistry, TypeMap};
use beamtalk_core::semantic_analysis::{
    AliasRegistry, ClassHierarchy, InferredType, ProtocolRegistry,
};
use std::sync::{Arc, OnceLock};

/// Re-exported from [`beamtalk_core::method_source_walker`] so sibling query modules
/// (`senders_query`, `all_sends_query`, `announce_sites_query`, `ffi_sites_query`)
/// can reach them via `super::selector_span` / `super::selector_line` without
/// importing across layers.
pub(crate) use beamtalk_core::method_source_walker::selector_line;
pub(crate) use beamtalk_core::method_source_walker::selector_span;

/// The type `type_map` gives `expr`, a node of the **parsed** module.
///
/// The providers walk the parsed tree (positions must land on the
/// parentheses as written), but the type checker builds its [`TypeMap`] from
/// the operand-normalised tree (BT-4237, `TypeChecker::check_module`), so a
/// removed send-operand wrapper has no entry of its own. A wrapper's type is
/// its inner expression's, so the lookup falls through every
/// `Parenthesized` layer to that node's span, which both trees share.
pub(crate) fn type_of_parsed<'t>(
    type_map: &'t TypeMap,
    expr: &Expression,
) -> Option<&'t InferredType> {
    type_map
        .get(expr.span())
        .or_else(|| type_map.get(expr.unwrap_parens().span()))
}

/// The protocol registry a hover/completion query types `module` against.
///
/// `project` is the caller's registry for the file — cross-file protocols
/// plus `module`'s own, built with
/// [`ProtocolRegistry::seed_and_register_module`] — and is passed through as
/// is. Without one (a caller with no project index), only `module`'s own
/// protocols are registered.
///
/// The registry is an `Arc` so the one built per request is shared with the
/// type pass's `TypeChecker` rather than deep-cloned into it (BT-4450).
pub(crate) fn protocols_for_module(
    project: Option<Arc<ProtocolRegistry>>,
    module: &Module,
    hierarchy: &ClassHierarchy,
) -> Arc<ProtocolRegistry> {
    if let Some(registry) = project {
        return registry;
    }
    let mut registry = ProtocolRegistry::new();
    // Collision/duplicate diagnostics belong to the diagnostics provider.
    let _ = registry.seed_and_register_module(module, Vec::new(), hierarchy, None);
    Arc::new(registry)
}

/// One type-checker pass over a file, and everything the hover, completion,
/// signature-help and definition providers read from it (BT-6041).
///
/// The pass depends only on the file's parsed module, the project hierarchy,
/// the native type registry and the file's protocol and alias registries, so
/// it is computed once per (file text version, project index generation) and
/// shared behind an `Arc` by [`SimpleLanguageService`](crate::SimpleLanguageService).
/// The providers' public entry points build one per call, as they always ran
/// the pass per call.
#[derive(Debug)]
pub(crate) struct FileAnalysis {
    type_map: TypeMap,
    /// The project hierarchy with the return types the pass inferred for
    /// unannotated methods overlaid, or `None` when nothing was inferred and
    /// the project hierarchy is used as is. Shares every untouched class with
    /// the project hierarchy.
    enriched: Option<ClassHierarchy>,
    /// The type map of the registry-blind pass go-to-definition runs
    /// ([`beamtalk_core::semantic_analysis::infer_types`]), computed when a
    /// definition request first needs it: hover and completion never do.
    bare_type_map: OnceLock<TypeMap>,
}

impl FileAnalysis {
    /// Runs the type pass over `module` against `hierarchy`.
    ///
    /// `native_type_registry`, when `Some`, lets expressions *downstream* of a
    /// typed FFI call (e.g. `x := (Erlang m) f:. x bar`) see `x`'s real type
    /// in the [`TypeMap`] too.
    ///
    /// `protocol_registry` is the file's protocol registry (see
    /// [`protocols_for_module`]), so a `P class` annotation resolves to the
    /// protocol metatype (ADR 0144) as it does in the compiler.
    /// `alias_registry` resolves type alias references (ADR 0108); `None`
    /// leaves them unresolved.
    pub(crate) fn compute(
        module: &Module,
        hierarchy: &ClassHierarchy,
        native_type_registry: Option<&Arc<NativeTypeRegistry>>,
        protocol_registry: &Arc<ProtocolRegistry>,
        alias_registry: Option<&Arc<AliasRegistry>>,
    ) -> Self {
        let (type_map, inferred_returns) =
            beamtalk_core::semantic_analysis::type_checker::infer_types_and_returns_with_registries(
                module,
                hierarchy,
                native_type_registry.map(Arc::clone),
                Some(Arc::clone(protocol_registry)),
                alias_registry.map(Arc::clone),
            );
        let enriched = (!inferred_returns.is_empty())
            .then(|| hierarchy.with_inferred_return_types(&inferred_returns));
        Self {
            type_map,
            enriched,
            bare_type_map: OnceLock::new(),
        }
    }

    /// The types the pass gave the file's expressions.
    pub(crate) fn type_map(&self) -> &TypeMap {
        &self.type_map
    }

    /// `project`, with this file's inferred return types overlaid. `project`
    /// must be the hierarchy the analysis was computed against.
    pub(crate) fn hierarchy<'a>(&'a self, project: &'a ClassHierarchy) -> &'a ClassHierarchy {
        self.enriched.as_ref().unwrap_or(project)
    }

    /// The type map of the registry-blind pass, run on first use.
    pub(crate) fn bare_type_map(
        &self,
        module: &Module,
        hierarchy: &ClassHierarchy,
        native_types: Option<&NativeTypeRegistry>,
    ) -> &TypeMap {
        self.bare_type_map.get_or_init(|| {
            beamtalk_core::semantic_analysis::infer_types(module, hierarchy, native_types)
        })
    }
}

#[cfg(test)]
pub(crate) use beamtalk_core::test_helpers::test_support::parse_source;

#[cfg(test)]
mod tests {
    use super::*;

    /// BT-4450: the caller's registry is passed through, not copied — one
    /// registry build per request, shared with the type pass.
    #[test]
    fn protocols_for_module_passes_the_project_registry_through() {
        let module = parse_source("x := 1");
        let hierarchy = ClassHierarchy::with_builtins();
        let project = Arc::new(ProtocolRegistry::new());
        let registry = protocols_for_module(Some(Arc::clone(&project)), &module, &hierarchy);
        assert!(Arc::ptr_eq(&registry, &project));
    }
}
