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
//! The same goes for what the source is checked against: [`request_package`] is
//! the one place a request's classes, protocols (with their sources) and aliases
//! are read (BT-6924), for `handle_diagnostics` too.
//!
//! The stdlib-shadowing check is whole-file only (`AmbientContext::stdlib_shadowing`,
//! set by `handle_compile`): a name that shadows a stdlib class is introduced by
//! the file that *declares* the class. A `compile_method` patch never declares a
//! new class, and the original declaration was already checked when the class
//! was first compiled, so repeating the check there would re-warn on every
//! method edit.

use std::collections::HashMap;

use std::sync::Arc;

use beamtalk_core::ast::{Module, ProtocolDefinition};
use beamtalk_core::semantic_analysis::protocol_source::{
    ProtocolSource, ProtocolSourceMap, insert_protocol_source,
};
use beamtalk_core::semantic_analysis::{AnalysedModule, PackageContext};
use beamtalk_core::source_analysis::Diagnostic;
use beamtalk_etf::{map_get, term_to_bool};
use eetf::{Map, Term};

use crate::decode::{
    extract_class_hierarchy, extract_known_type_aliases, extract_optional_string_map,
    extract_protocol_registry,
};
use crate::project_context::RequestScope;

/// The ambient (request-supplied) inputs semantic analysis needs.
pub(super) struct AmbientContext<'a> {
    /// Variables already bound in the REPL session.
    pub(super) known_vars: &'a [&'a str],
    /// What the request carries about the world outside the module, from
    /// [`request_package`].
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

/// How much of its file a request's source is.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum SourceExtent {
    /// The whole file (or an editor buffer of it): it declares the file's own
    /// aliases itself, so the ones of the copy on disk are not in scope.
    WholeFile,
    /// A part of the file (one class of it), or text that belongs to no file:
    /// the aliases of the file on disk stay in scope.
    Part,
}

/// Everything a request carries about the world outside its source, for both
/// analysis and codegen:
///
/// - `class_hierarchy`: the classes of the live image.
/// - `protocol_registry`: the names and signatures of its protocols, which a type
///   annotation needs.
/// - `protocol_sources` (name -> the text of the `.bt` file) with
///   `protocol_source_paths` (name -> its path, absent for a protocol defined in
///   the REPL): the protocols with their method bodies, which `uses:` flattens
///   (ADR 0127 §10a) and codegen maps lines through (BT-4828). The stdlib's
///   protocols are baked into the compiler and need no entry.
/// - `known_type_aliases`: the session's aliases, with those of the file's
///   project (`scope`).
///
/// A protocol from another package than `scope`'s is stamped with its package, as
/// `beamtalk build` does, so `uses: dep@Name` finds it and its bodies resolve
/// their class names there.
pub(super) fn request_package(
    request: &Map,
    scope: &RequestScope,
    extent: SourceExtent,
) -> Result<Arc<PackageContext>, Term> {
    let texts = extract_optional_string_map(request, "protocol_sources")?;
    let paths = extract_optional_string_map(request, "protocol_source_paths")?;
    let mut packages: HashMap<Option<&std::path::Path>, Option<String>> = HashMap::new();
    let mut defs = Vec::new();
    let mut sources = ProtocolSourceMap::new();
    for (name, text) in &texts {
        let path = paths.get(name);
        // The protocols of a package are mostly in one directory: read its
        // manifest once.
        let package = path.and_then(|path| {
            packages
                .entry(std::path::Path::new(path).parent())
                .or_insert_with(|| scope.foreign_package(path))
                .clone()
        });
        defs.extend(parse_protocol_def(name, text, package.as_deref()));
        insert_protocol_source(
            &mut sources,
            &name.as_str().into(),
            ProtocolSource {
                path: path.map(|path| path.as_str().into()),
                text: text.as_str().into(),
                package: package.map(Into::into),
            },
        );
    }
    let session_aliases = extract_known_type_aliases(request);
    let aliases = match extent {
        SourceExtent::WholeFile => scope.whole_file_aliases(session_aliases),
        SourceExtent::Part => scope.aliases(session_aliases),
    };
    Ok(PackageContext::new()
        .with_classes(extract_class_hierarchy(request))
        .with_protocols(extract_protocol_registry(request))
        .with_protocol_defs(defs)
        .with_protocol_sources(sources)
        .with_aliases(aliases)
        .into_shared())
}

/// The protocol `name` declared in `source`, a file's text. `None` when the text
/// declares none by that name: a class that uses it then gets the "unknown
/// protocol" error, and every other class still compiles.
fn parse_protocol_def(
    name: &str,
    source: &str,
    package: Option<&str>,
) -> Option<ProtocolDefinition> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let (module, _parse_diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    beamtalk_core::semantic_analysis::trait_expansion::carried_protocols(&module, package)
        .into_iter()
        .find(|protocol| protocol.name.name == name)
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
    let (mut diagnostics, analysis) =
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
        );
    // An `@expect` in the body of a method that a protocol provides applies to
    // that method in every class that uses it, as in `beamtalk build`.
    beamtalk_core::compilation::diagnostics_policy::apply_protocol_expect_directives(
        ctx.package.protocol_defs(),
        &mut diagnostics,
    );
    (diagnostics, analysis)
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
