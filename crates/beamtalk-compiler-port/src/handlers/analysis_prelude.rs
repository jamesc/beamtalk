// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared prelude and tail of the compile-family handlers.
//!
//! `handle_compile`, `handle_compile_method` and `parse_and_check_expression`
//! each run the same two steps after parsing — semantic analysis with the
//! request's ambient context, then `@primitive` validation — and the two
//! class-producing handlers also read the same wire indexes and derive the same
//! `(class, superclass)` list for the response. Those steps live here so a
//! change to one (a new ambient input, a new validator) reaches every handler.
//!
//! The stdlib-shadowing check is whole-file only (`AmbientContext::stdlib_shadowing`,
//! set by `handle_compile`): a name that shadows a stdlib class is introduced by
//! the file that *declares* the class. A `compile_method` patch never declares a
//! new class, and the original declaration was already checked when the class
//! was first compiled, so repeating the check there would re-warn on every
//! method edit.

use std::collections::HashMap;

use std::sync::Arc;

use beamtalk_core::ast::Module;
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::semantic_analysis::{AliasInfo, AnalysedModule, PackageContext};
use beamtalk_core::source_analysis::Diagnostic;
use beamtalk_etf::{map_get, term_to_bool};
use eetf::{Map, Term};

use crate::decode::extract_optional_string_map;
use crate::project_context::RequestScope;

/// The ambient (request-supplied) inputs semantic analysis needs.
pub(super) struct AmbientContext<'a> {
    /// Variables already bound in the REPL session.
    pub(super) known_vars: &'a [&'a str],
    /// What the request carries about the world outside the module: classes,
    /// protocols, the full ASTs of cross-file protocols (for `uses:`
    /// flattening) and aliases.
    pub(super) package: &'a PackageContext,
    pub(super) scope: &'a RequestScope,
    /// Whether the module belongs to the stdlib (`@primitive` is allowed).
    pub(super) stdlib_mode: bool,
    /// Whole-file compiles of user code warn when a class or protocol name
    /// shadows the stdlib's.
    pub(super) stdlib_shadowing: bool,
    /// Errors the caller computed from the module (package class names),
    /// finalized with the rest so `@expect` and the `[diagnostics]` table
    /// apply to them.
    pub(super) extra: Vec<Diagnostic>,
    /// The source `module` was parsed from, when it is a whole file or class
    /// definition (`None` for a synthesised single-method module).
    pub(super) source: Option<&'a str>,
}

/// The request's classes, wrapped once so analysis and codegen share them
/// instead of each taking a copy.
pub(super) fn share_classes(classes: Vec<ClassInfo>) -> Vec<Arc<ClassInfo>> {
    classes.into_iter().map(Arc::new).collect()
}

/// The package view codegen takes for a request: the shared classes and the
/// aliases, plus the protocol sources when the caller has them.
pub(super) fn codegen_package(
    classes: &[Arc<ClassInfo>],
    aliases: Vec<AliasInfo>,
    protocol_sources: beamtalk_core::semantic_analysis::ProtocolSourceMap,
) -> Arc<PackageContext> {
    PackageContext::new()
        .with_shared_classes(classes.to_vec())
        .with_aliases(aliases)
        .with_protocol_sources(protocol_sources)
        .into_shared()
}

/// Run semantic analysis on `module` and finalize its diagnostics, with
/// `@primitive` validation among the pre-checks so `@expect` and the
/// `[diagnostics]` table apply to it like every other diagnostic. Returns
/// every diagnostic plus the full [`AnalysedModule`], which callers hand to
/// codegen via `generate_analysed_module_surfacing_verifier`.
pub(super) fn analyse_module(
    module: &Module,
    parse_diagnostics: Vec<Diagnostic>,
    ctx: AmbientContext<'_>,
) -> (Vec<Diagnostic>, AnalysedModule) {
    let options = beamtalk_core::CompilerOptions {
        stdlib_mode: ctx.stdlib_mode,
        allow_primitives: false,
        suppress_warnings: false,
        ..Default::default()
    };
    let mut extra = beamtalk_core::semantic_analysis::primitive_validator::validate_primitives(
        module, &options,
    );
    extra.extend(ctx.extra);
    beamtalk_language_service::queries::diagnostic_provider::compute_diagnostics_and_analysis(
        module,
        parse_diagnostics,
        ctx.known_vars,
        ctx.package,
        ctx.scope.diagnostics_table(),
        ctx.scope.analysis_project(),
        &options,
        beamtalk_core::compilation::diagnostics_policy::PreChecks {
            stdlib_shadowing: ctx.stdlib_shadowing,
            extra,
            ..Default::default()
        },
        ctx.source,
    )
}

/// `(class_module_index, class_superclass_index)` wire maps.
pub(super) type ClassIndexes = (HashMap<String, String>, HashMap<String, String>);

/// The `class_module_index` and `class_superclass_index` wire maps, in that
/// order, or the error response for a malformed one.
pub(super) fn extract_class_indexes(request: &Map) -> Result<ClassIndexes, Term> {
    let class_module_index = extract_optional_string_map(request, "class_module_index")?;
    let class_superclass_index = extract_optional_string_map(request, "class_superclass_index")?;
    Ok((class_module_index, class_superclass_index))
}

/// Whether the node wants the development check of the constructors that run in
/// the caller (`CodegenOptions::with_constructor_check`). Only a development
/// workspace asks for it; a release that ships a compiler does not.
pub(super) fn constructor_check_requested(request: &Map) -> bool {
    map_get(request, "constructor_check")
        .and_then(term_to_bool)
        .unwrap_or(false)
}

/// `(class name, superclass name)` for every class in `module`, for the
/// response's class list.
pub(super) fn class_name_pairs(module: &Module) -> Vec<(String, String)> {
    module
        .classes
        .iter()
        .map(|c| (c.name.name.to_string(), c.superclass_name().to_string()))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A request's classes are wrapped once; the codegen package points at the
    /// same allocations, so analysis and codegen never hold copies (BT-6044).
    #[test]
    fn codegen_package_shares_the_request_classes() {
        let classes = share_classes(vec![ClassInfo::test("Wired", Some("Object"))]);
        let package = codegen_package(
            &classes,
            Vec::new(),
            beamtalk_core::semantic_analysis::ProtocolSourceMap::default(),
        );
        assert!(Arc::ptr_eq(&classes[0], &package.classes()[0]));
        // And a second view of the same request shares them too.
        let analysis = PackageContext::new().with_shared_classes(classes.clone());
        assert!(Arc::ptr_eq(&classes[0], &analysis.classes()[0]));
    }
}
