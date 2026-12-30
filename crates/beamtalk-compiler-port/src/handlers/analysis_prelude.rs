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

use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::Arc;

use beamtalk_codegen::core_erlang::CodegenOptions;
use beamtalk_core::ast::{Module, ProtocolDefinition};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo;
use beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo;
use beamtalk_core::semantic_analysis::protocol_source::{
    ProtocolSource, ProtocolSourceMap, insert_protocol_source,
};
use beamtalk_core::semantic_analysis::{AnalysedModule, PackageContext};
use beamtalk_core::source_analysis::Diagnostic;
use beamtalk_etf::{map_get, term_to_bool, term_to_string};
use beamtalk_project::package::find_package_root;
use eetf::{Map, Term};

use crate::decode::{
    extract_class_hierarchy, extract_known_type_aliases, extract_optional_string_map,
    extract_protocol_registry, protocol_source_entries,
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
    /// The request's `class_superclass_index`: every class the workspace has
    /// loaded, with its superclass. A superclass that is not among them is
    /// reported as not loaded (BT-7127).
    pub(super) loaded_superclasses: &'a HashMap<String, String>,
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
/// - `protocol_sources`: the protocols with their method bodies, which `uses:`
///   flattens (ADR 0127 §10a) and codegen maps lines through (BT-4828). A list of
///   maps with `name`, `text` (of the `.bt` file) and `path` (absent for a protocol
///   defined in the REPL); two packages can each have one of a name (BT-6949). The
///   stdlib's protocols are baked into the compiler and need no entry.
/// - `known_type_aliases`: the session's aliases, with those of the file's
///   project (`scope`), or for text that belongs to no file those of the project
///   the workspace runs.
///
/// A protocol from another package than `scope`'s is stamped with its package, as
/// `beamtalk build` does, so `uses: dep@Name` finds it and its bodies resolve
/// their class names there. A plain `uses: Name` takes the first, in the build's
/// order: the request's own package, then the dependencies.
pub(super) fn request_package(
    request: &Map,
    scope: &RequestScope,
    extent: SourceExtent,
) -> Result<Arc<PackageContext>, Term> {
    let ImageProtocols {
        infos,
        defs,
        sources,
    } = image_protocols(request, scope)?;
    Ok(package_context(request, scope, extent)
        .with_classes(image_classes(request))
        .with_protocols(infos)
        .with_protocol_defs(defs)
        .with_protocol_sources(sources)
        .into_shared())
}

/// What a file of a project load is compiled against, see [`request_package_of_file`].
pub(super) struct FilePackage {
    pub(super) context: Arc<PackageContext>,
    /// The modules of the classes that the load brings, which the request's
    /// `class_module_index` does not have or has as they were.
    pub(super) class_modules: HashMap<String, String>,
    /// See `CodegenOptions::with_unsettled_classes`.
    pub(super) unsettled: HashSet<String>,
    /// See `CodegenOptions::with_unpinned_classes`.
    pub(super) unpinned: HashSet<String>,
}

/// [`request_package`] for a whole file, parsed as `module`. When the request is one of a project
/// load, the classes and protocols of the load's files are the new ones, not those of the live
/// image (BT-7240, [`crate::batch`]). With `batch_ahead` in the request none of them is loaded yet,
/// and the two indexes become what they will be when the load gets to the file (BT-7297). That is
/// an error for a load, or a file, that is not known here. What the load takes out at its end is not
/// there for its files ([`Gone`]).
pub(super) fn request_package_of_file(
    request: &Map,
    scope: &RequestScope,
    module: &Module,
    class_module_index: &mut HashMap<String, String>,
    class_superclass_index: &mut HashMap<String, String>,
) -> Result<FilePackage, Term> {
    let extent = SourceExtent::WholeFile;
    let batch = map_get(request, "project_batch").and_then(term_to_string);
    let Some(token) = batch else {
        return Ok(FilePackage {
            context: request_package(request, scope, extent)?,
            class_modules: HashMap::new(),
            unsettled: HashSet::new(),
            unpinned: HashSet::new(),
        });
    };
    let gone = Gone::of(request);
    let ImageProtocols {
        infos,
        defs,
        sources,
    } = image_protocols_without(request, scope, &gone.files)?;
    let failed = texts(request, "batch_failed");
    let interfaces = crate::batch::interfaces(&token, failed, &defs).unwrap_or_default();
    let mut classes = image_classes(request);
    classes.retain(|class| !gone.classes.contains(class.name.as_str()));
    class_module_index.retain(|name, _| !gone.classes.contains(name));
    class_superclass_index.retain(|name, _| !gone.classes.contains(name));
    if map_get(request, "batch_ahead").and_then(term_to_bool) == Some(true) {
        let path = map_get(request, "source_path").and_then(term_to_string);
        let mut image = crate::batch::Image {
            classes: &mut classes,
            class_modules: class_module_index,
            superclasses: class_superclass_index,
        };
        // A port that was started again since the load began knows none of its files. The answer
        // would be for the image of now, and nobody could tell.
        if !path.is_some_and(|path| interfaces.arrive_before(&path, &mut image)) {
            return Err(crate::error_response(&[
                "The file is not one of the load that the compiler knows".to_string(),
            ]));
        }
    }
    let overlaid = crate::batch::overlay(
        &interfaces,
        module,
        classes,
        infos,
        defs,
        sources,
        class_module_index,
    );
    Ok(FilePackage {
        context: package_context(request, scope, extent)
            .with_shared_classes(overlaid.classes)
            .with_shared_protocols(overlaid.protocols)
            .with_protocol_defs(overlaid.protocol_defs)
            .with_protocol_sources(overlaid.protocol_sources)
            .into_shared(),
        class_modules: overlaid.class_modules,
        unsettled: overlaid.unsettled,
        unpinned: overlaid.unpinned,
    })
}

/// What a project load takes out once its files are loaded, and what the live image has until then
/// (BT-7464). The files are compiled for the time after that, as `beamtalk build` does.
struct Gone {
    /// The classes, by name.
    classes: BTreeSet<String>,
    /// The files whose protocols go: another package can have a protocol of the same name.
    files: BTreeSet<String>,
}

impl Gone {
    fn of(request: &Map) -> Self {
        Self {
            classes: texts(request, "batch_gone_classes"),
            files: texts(request, "batch_gone_files"),
        }
    }
}

/// The texts in the list `key` of the request, none if it has no such list.
fn texts(request: &Map, key: &str) -> BTreeSet<String> {
    match map_get(request, key) {
        Some(Term::List(texts)) => texts.elements.iter().filter_map(term_to_string).collect(),
        _ => BTreeSet::new(),
    }
}

/// The superclass that the live image gives the entry it has for each protocol
/// among its classes. `Protocol` is sealed, so nothing else has it.
const PROTOCOL_CLASS: &str = "Protocol";

/// The classes of the live image, without its protocols. `beamtalk build` has no
/// such entries, and analysis drops them (`inject_cross_file_classes`). To codegen
/// each one was a class that analysis did not know, so it dropped what analysis had
/// found out about types and worked it out again with less knowledge (BT-7296).
/// It goes by the superclass and not by the names of the request's protocols, which
/// don't have one that was defined at the prompt.
fn image_classes(request: &Map) -> Vec<ClassInfo> {
    let mut classes = extract_class_hierarchy(request);
    classes.retain(|class| class.superclass.as_deref() != Some(PROTOCOL_CLASS));
    classes
}

/// The request's `protocol_registry`, and its `protocol_sources`, parsed.
struct ImageProtocols {
    infos: Vec<ProtocolInfo>,
    defs: Vec<ProtocolDefinition>,
    sources: ProtocolSourceMap,
}

fn image_protocols(request: &Map, scope: &RequestScope) -> Result<ImageProtocols, Term> {
    image_protocols_without(request, scope, &BTreeSet::new())
}

/// [`image_protocols`] but for those that are declared in one of the files `gone`.
fn image_protocols_without(
    request: &Map,
    scope: &RequestScope,
    gone: &BTreeSet<String>,
) -> Result<ImageProtocols, Term> {
    let mut defs = Vec::new();
    let mut sources = ProtocolSourceMap::new();
    let (going, staying): (Vec<_>, Vec<_>) = carried_protocols(request, scope)?
        .into_iter()
        .partition(|protocol| {
            protocol
                .path
                .as_ref()
                .is_some_and(|path| gone.contains(path))
        });
    let stays = |name: &str| staying.iter().any(|protocol| protocol.name == name);
    let mut registered = extract_protocol_registry(request);
    registered.retain(|info| {
        stays(&info.name) || !going.iter().any(|protocol| info.name == protocol.name)
    });
    for protocol in staying {
        let package = protocol.package.as_deref();
        defs.extend(parse_protocol_def(&protocol.name, &protocol.text, package));
        insert_protocol_source(
            &mut sources,
            &protocol.name.as_str().into(),
            ProtocolSource {
                path: protocol.path.map(Into::into),
                text: protocol.text.into(),
                package: protocol.package.map(Into::into),
            },
        );
    }
    Ok(ImageProtocols {
        infos: protocol_infos(registered, &defs),
        defs,
        sources,
    })
}

/// The protocols of the live image, with their types where the request has the source: the
/// image knows only the selectors, so what a protocol's method answers was `Dynamic` to a
/// file that was compiled without the protocol's own (BT-7365).
fn protocol_infos(registered: Vec<ProtocolInfo>, defs: &[ProtocolDefinition]) -> Vec<ProtocolInfo> {
    registered
        .into_iter()
        .map(|info| {
            // The first of a name wins, as for `uses:`.
            defs.iter()
                .find(|def| def.name.name == info.name)
                .map_or(info, ProtocolInfo::from_definition)
        })
        .collect()
}

/// The names and aliases that are in scope for the request, with no classes or protocols yet.
fn package_context(request: &Map, scope: &RequestScope, extent: SourceExtent) -> PackageContext {
    let session_aliases = extract_known_type_aliases(request);
    let aliases = match extent {
        SourceExtent::WholeFile => scope.whole_file_aliases(session_aliases),
        SourceExtent::Part => scope.aliases(session_aliases),
    };
    let mut package = PackageContext::new();
    if scope.uses_workspace_aliases() {
        // A problem in a project file's aliases must not fail the typed line.
        package = package.with_alias_problems_left_to_the_build();
    }
    package
        .with_declared_names(scope.declared_names())
        .with_aliases(aliases)
}

/// One entry of a request's `protocol_sources`.
struct CarriedProtocol {
    name: String,
    text: String,
    path: Option<String>,
    /// The package that declares it, unless that is the request's own.
    package: Option<String>,
}

/// The request's `protocol_sources`, with the first definition of a name before the
/// others: the request's own package, then the dependencies in the build's order.
fn carried_protocols(request: &Map, scope: &RequestScope) -> Result<Vec<CarriedProtocol>, Term> {
    let own = scope.own_package();
    let mut packages: HashMap<Option<PathBuf>, Option<String>> = HashMap::new();
    let mut protocols = Vec::new();
    for entry in protocol_source_entries(request)? {
        // The protocols of a package are mostly in one directory: read its
        // manifest once.
        let declaring = entry.package.or_else(|| {
            let path = entry.path.as_deref()?;
            packages
                .entry(Path::new(path).parent().map(Path::to_path_buf))
                .or_insert_with(|| RequestScope::package_of_file(path))
                .clone()
        });
        // Without any project nothing says which package is the request's own, and a
        // protocol without a package answers any `uses:` qualifier.
        let package = declaring.filter(|package| own.as_ref().is_some_and(|own| own != package));
        protocols.push(CarriedProtocol {
            name: entry.name,
            text: entry.text,
            path: entry.path,
            package,
        });
    }
    let names: HashSet<&str> = protocols.iter().map(|p| p.name.as_str()).collect();
    if names.len() < protocols.len() {
        // Only a name that is there twice needs the order, and so the manifests of
        // the project's dependencies.
        let order = scope.dependency_order();
        protocols.sort_by_key(|protocol| {
            let place = |package| order.iter().position(|name| name == package);
            protocol
                .package
                .as_ref()
                .map(|package| (place(package).unwrap_or(order.len()), package.clone()))
        });
    }
    Ok(protocols)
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
        loaded_superclasses: Some(ctx.loaded_superclasses.clone()),
        is_test_source: ctx.scope.is_test_source(),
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

/// Whether the node wants the development check of constructors
/// (`CodegenOptions::with_constructor_check`). Only a development
/// workspace asks for it; a release that ships a compiler does not.
pub(super) fn constructor_check_requested(request: &Map) -> bool {
    map_get(request, "constructor_check")
        .and_then(term_to_bool)
        .unwrap_or(false)
}

/// What codegen gets for a class or a protocol, whichever handler compiles it: all
/// that `beamtalk build` gives it and a request can say (BT-7296).
///
/// The registry of the Erlang modules (`scope`) is what lets an FFI call that
/// needs no conversion go straight to its function. `source_path` is the file,
/// noted in the module relative to its package (BT-4940), `None` for text that
/// belongs to no file. The image
/// lists its protocols as classes in `class_superclass_index` too: those are left
/// out, see [`image_classes`].
pub(super) fn codegen_options(
    module_name: &str,
    source: &str,
    scope: &RequestScope,
    package: Arc<PackageContext>,
    (class_module_index, mut class_superclass_index): ClassIndexes,
    source_path: Option<&str>,
) -> CodegenOptions {
    class_superclass_index.retain(|_, superclass| superclass != PROTOCOL_CLASS);
    let embedded_path = source_path.map(crate::project_context::embedded_source_path);
    let package_root = source_path.and_then(|path| find_package_root(Path::new(path)));
    CodegenOptions::new(module_name)
        .with_source(source)
        .with_class_module_index(class_module_index)
        .with_class_superclass_index(class_superclass_index)
        .with_native_type_registry(scope.analysis_project().native_type_registry.clone())
        .with_package(package)
        .with_source_path_opt(embedded_path.as_deref())
        .with_package_root(package_root)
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
