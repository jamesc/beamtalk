// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `compile` request handler (file/class compilation).

use beamtalk_etf::{map_get, term_to_bool, term_to_string};
use eetf::{Map, Term};

use super::analysis_prelude::{
    AmbientContext, analyse_module, class_name_pairs, codegen_package, constructor_check_requested,
    extract_class_indexes, share_classes,
};
use crate::decode::{
    extract_class_hierarchy, extract_known_type_aliases, extract_optional_string_map,
    extract_protocol_registry,
};
use crate::diagnostics::{
    filter_error_diagnostics, partition_diagnostics, warnings_from_diag_infos,
};
use crate::respond::{
    compile_ok_response, diagnostic_error_response, error_response, format_codegen_error,
    with_verifier_warnings,
};
use beamtalk_core::semantic_analysis::{PackageContext, ProtocolSourceMap};

use super::inline_definitions::{derive_class_module_name, handle_inline_protocol_definition};

/// Handle a `compile` request (file/class compilation).
#[allow(clippy::too_many_lines)]
pub(crate) fn handle_compile(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };

    let stdlib_mode = map_get(request, "stdlib_mode")
        .and_then(term_to_bool)
        .unwrap_or(false);

    let pre_class_hierarchy = share_classes(extract_class_hierarchy(request));
    // A class/protocol-defining compile needs the ambient protocol
    // cache too, not just `diagnostics/3` — see `extract_protocol_registry`'s
    // doc. Without this, a live REPL `compile` of a class whose method
    // signature references a cross-file protocol hits the same nominal-
    // mismatch/Dnu false positive already fixed for `diagnostics/3`.
    let pre_loaded_protocols = extract_protocol_registry(request);
    // ADR 0108: a class/protocol-defining compile needs session
    // carried-over type aliases too, not just `compile_expression` — see
    // `extract_known_type_aliases`'s doc. Without this, a live REPL
    // redefinition of a class/protocol over an earlier turn's `type Foo =
    // ...` never sees the alias at all, so `AliasRegistry::add_pre_loaded`'s
    // existing collision check (alias name vs. `hierarchy`/
    // `protocol_registry`) never gets a chance to run.
    let session_aliases = extract_known_type_aliases(request);
    // BT-4322: resolve the compiled file's own project from `source_path`
    // (the real file path the workspace load path always sends) so the file
    // typechecks with the same package scope `beamtalk build` gives it —
    // project + dependency aliases, the project's FFI registry, and its own
    // `[diagnostics]` table. Files with no enclosing manifest keep the
    // legacy behaviour (port-process cwd table, no registry, session
    // aliases only); stdlib files do too (the stdlib has no manifest — the
    // build compiles it as one coherent package, not via manifest
    // walk-up). A session alias keeps its declaration over a same-named
    // project alias (REPL "current turn wins"); everything else appends
    // project-first, mirroring the build's merge order.
    // BT-4378: a `load_project` tags its compiles with one `project_batch`
    // token, so the project scope is verified once per batch, not per file.
    let scope_path = if stdlib_mode {
        None
    } else {
        map_get(request, "source_path").and_then(term_to_string)
    };
    let batch = map_get(request, "project_batch").and_then(term_to_string);
    let scope =
        crate::project_context::RequestScope::for_source(scope_path.as_deref(), batch.as_deref());
    // A file compile's source is its whole file: it declares the file's own
    // aliases, so the on-disk copy's are not pre-loaded on top (BT-4325).
    let pre_loaded_aliases = scope.whole_file_aliases(session_aliases);
    // ADR 0127 §10a / BT-3593: the live-reload fan-out recompiles a
    // protocol's users from their own files, one `compile` request per file
    // — each such request carries the just-edited protocol's full source
    // under `protocol_sources` (name -> raw `.bt` text) so `uses:` flattening
    // sees the NEW provisions rather than whatever this port process last
    // saw (or nothing, for a protocol it never compiled at all). See
    // `parse_protocol_defs`'s own doc for why this is a full-source channel
    // rather than a signature-only one like `protocol_registry` above.
    let protocol_source_texts = match extract_optional_string_map(request, "protocol_sources") {
        Ok(sources) => sources,
        Err(resp) => return resp,
    };
    // BT-4828: `protocol_source_paths` (name -> the protocol's `.bt` path)
    // rides beside `protocol_sources` so codegen can map a `uses:`-flattened
    // method's spans through its protocol's text and file. Optional: a
    // protocol without a path (REPL-defined) still gets its text mapped.
    let protocol_source_paths = match extract_optional_string_map(request, "protocol_source_paths")
    {
        Ok(paths) => paths,
        Err(resp) => return resp,
    };
    let codegen_protocol_sources =
        codegen_protocol_sources(&protocol_source_texts, &protocol_source_paths);
    let pre_loaded_protocol_defs = parse_protocol_defs(&protocol_source_texts);

    // Parse the source
    let tokens = beamtalk_core::source_analysis::lex_with_eof(&source);
    let (mut module, mut parse_diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    // One compilation unit per class (BT-4721): fold same-file extensions into
    // the host class before analysis, exactly as `beamtalk build` does. Only
    // cross-file (foreign) standalone methods remain afterwards.
    parse_diagnostics.extend(beamtalk_core::compilation::fold_same_file_extensions(
        &mut module,
    ));
    // ADR 0152: a `>>` whose target this file does not define is an error.
    parse_diagnostics.extend(beamtalk_core::compilation::reject_cross_file_extensions(
        &module,
    ));

    // Semantic analysis (also capturing `referenced_aliases`, shipped back in
    // the response so the Erlang side can populate `beamtalk_alias_xref`'s
    // alias-name -> dependent-class index at class install time) plus
    // `@primitive` validation. The full `AnalysedModule` is threaded into
    // codegen below so it doesn't re-derive the prepared tree, class
    // hierarchy, semantic facts and inferred return types.
    // BT-5800 (ADR 0070 §3): the same package class-name errors `beamtalk
    // build` reports, so `load_project` rejects what the build rejects.
    // Whole-file compiles of user code only; finalized with the other
    // diagnostics, as are stdlib-shadowing and `@primitive` validation.
    let package_errors = match scope_path.as_deref() {
        Some(path) if !stdlib_mode => {
            crate::project_context::package_class_errors(path, batch.as_deref(), &module)
        }
        _ => Vec::new(),
    };
    let analysis_package = PackageContext::new()
        .with_shared_classes(pre_class_hierarchy.clone())
        .with_protocols(pre_loaded_protocols)
        .with_protocol_defs(pre_loaded_protocol_defs)
        .with_aliases(pre_loaded_aliases.clone());
    let (all_diagnostics, analysis) = analyse_module(
        &module,
        parse_diagnostics,
        AmbientContext {
            known_vars: &[],
            package: &analysis_package,
            scope: &scope,
            stdlib_mode,
            stdlib_shadowing: !stdlib_mode,
            extra: package_errors,
            source: Some(&source),
        },
    );
    let referenced_aliases = analysis.referenced_aliases.clone();

    let error_diags = filter_error_diagnostics(&all_diagnostics);
    let (_, warnings) = partition_diagnostics(&all_diagnostics);

    if !error_diags.is_empty() {
        return diagnostic_error_response(&error_diags, &source);
    }

    // Same-file extensions were folded above, and a standalone method whose
    // target this file does not define was rejected with the other parse
    // diagnostics (ADR 0152), so none remain here.
    debug_assert!(module.method_definitions.is_empty());

    // Accept optional module_name override from caller.
    // When provided, use it directly instead of deriving from the class name.
    // This allows the REPL/MCP load path to produce package-qualified names
    // matching the build system (e.g., bt@my_app@scheme@symbol).
    // Uses the unified derive_class_module_name function.
    let module_name_override = map_get(request, "module_name").and_then(term_to_string);

    // Derive module name from the sole top-level definition, which enforces
    // a single top-level definition per file (one class OR one protocol).
    // BT-6524: `beamtalk build` accepts a file that declares only `type`
    // aliases, so this path does too. The caller's `module_name` override
    // (the build's own name for the file) is what normally names it; with no
    // override the first alias names the module.
    let primary_name = module
        .classes
        .first()
        .map(|c| c.name.name.as_str())
        .or_else(|| module.protocols.first().map(|p| p.name.name.as_str()))
        .or_else(|| module.type_aliases.first().map(|a| a.name.name.as_str()));

    let module_name = match primary_name {
        Some(name) => derive_class_module_name(name, module_name_override.as_deref(), stdlib_mode),
        None => {
            return error_response(&[
                "No class, protocol or type alias definition found in source".to_string(),
            ]);
        }
    };

    let (class_module_index, class_superclass_index) = match extract_class_indexes(request) {
        Ok(indexes) => indexes,
        Err(resp) => return resp,
    };

    // Protocol-only files need the same early-return path as
    // handle_compile_expression. generate_module assumes at least
    // one class exists and errors with "Value type module has no class" for
    // protocol-only files. Route through the protocol codegen instead.
    if !module.protocols.is_empty() && module.classes.is_empty() {
        let warning_msgs = warnings_from_diag_infos(&warnings);
        // `referenced_aliases` was already computed above
        // for this file-compile path — thread it through so a protocol-only
        // file's alias-typed method signatures get the same
        // `beamtalk_alias_xref` registration a class-defining compile gets.
        return handle_inline_protocol_definition(
            &module,
            &source,
            &warning_msgs,
            &class_superclass_index,
            class_module_index,
            codegen_package(
                &pre_class_hierarchy,
                pre_loaded_aliases,
                ProtocolSourceMap::new(),
            ),
            module_name_override.as_deref(),
            stdlib_mode,
            &referenced_aliases,
            Some(analysis),
        );
    }

    // Extract class info
    let classes = class_name_pairs(&module);

    // Extract optional source file path to embed as beamtalk_source attribute.
    let source_path = map_get(request, "source_path").and_then(term_to_string);
    // BT-4940: embed a package-relative path, not the wire's absolute one
    // (the absolute path is still what scopes this request above).
    let embedded_path = source_path
        .as_deref()
        .map(crate::project_context::embedded_source_path);

    // Generate Core Erlang
    let warning_msgs = warnings_from_diag_infos(&warnings);
    let codegen_options = beamtalk_codegen::core_erlang::CodegenOptions::new(&module_name)
        .with_source(&source)
        .with_constructor_check(constructor_check_requested(request))
        .with_class_module_index(class_module_index)
        .with_class_superclass_index(class_superclass_index)
        .with_package(codegen_package(
            &pre_class_hierarchy,
            pre_loaded_aliases,
            codegen_protocol_sources,
        ))
        .with_source_path_opt(embedded_path.as_deref());
    // Lower the analysed (prepared) tree at the driver boundary; codegen
    // compiles it as is.
    let mut analysis = analysis;
    beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysis);
    match beamtalk_codegen::core_erlang::generate_analysed_module_surfacing_verifier(
        analysis,
        codegen_options,
    ) {
        Ok((code, verifier_diagnostics)) => compile_ok_response(
            &code,
            &module_name,
            &classes,
            &with_verifier_warnings(&warning_msgs, &verifier_diagnostics),
            &referenced_aliases,
        ),
        Err(e) => error_response(&[format_codegen_error(&e, &source)]),
    }
}

/// Build codegen's [`ProtocolSourceMap`](beamtalk_core::semantic_analysis::ProtocolSourceMap)
/// from the wire's `protocol_sources` texts and optional `protocol_source_paths`
/// (BT-4828), so the per-file `'__beamtalk_method_lines'/0` table covers methods
/// a class gets from a protocol in another file. Keyed through
/// `insert_protocol_source` like every other compile path.
fn codegen_protocol_sources(
    texts: &std::collections::HashMap<String, String>,
    paths: &std::collections::HashMap<String, String>,
) -> beamtalk_core::semantic_analysis::ProtocolSourceMap {
    use beamtalk_core::semantic_analysis::ProtocolSource;
    use beamtalk_core::semantic_analysis::protocol_source::insert_protocol_source;
    let mut map = beamtalk_core::semantic_analysis::ProtocolSourceMap::new();
    for (name, text) in texts {
        let name = ecow::EcoString::from(name.as_str());
        insert_protocol_source(
            &mut map,
            &name,
            ProtocolSource {
                path: paths.get(name.as_str()).map(|p| p.as_str().into()),
                text: text.as_str().into(),
                package: None,
            },
        );
    }
    map
}

/// Parse `protocol_sources` (`{name => raw .bt source}`, see `handle_compile`'s
/// doc) into full `ProtocolDefinition` ASTs for `pre_loaded_protocol_defs`.
///
/// Each entry is lexed and parsed standalone, exactly like the file compile
/// this handler itself runs above — a source that fails to parse, or whose
/// module doesn't actually define a protocol named `name` (a caller bug: the
/// Erlang side always names the entry after the protocol whose source it
/// carries), silently contributes nothing, mirroring
/// `parse_protocol_registry_from_term`'s "degrade gracefully on a malformed
/// entry" convention rather than failing the whole request over one
/// unrelated user's stale value. A protocol whose provisions this omits
/// simply isn't visible for flattening on THIS compile — the caller
/// (`beamtalk_repl_loader`'s two-stage reload) treats a resulting "unknown
/// protocol"/missing-provision diagnostic on the user file as a compile
/// failure for that user, same as any other, so this never silently
/// installs a half-flattened class.
fn parse_protocol_defs(
    sources: &std::collections::HashMap<String, String>,
) -> Vec<beamtalk_core::ast::ProtocolDefinition> {
    sources
        .iter()
        .filter_map(|(name, source)| {
            let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
            let (module, _parse_diagnostics) = beamtalk_core::source_analysis::parse(tokens);
            module
                .protocols
                .into_iter()
                .find(|p| p.name.name.as_str() == name)
        })
        .collect()
}
