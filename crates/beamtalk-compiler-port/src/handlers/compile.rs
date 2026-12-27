// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `compile` request handler (file/class compilation).

use beamtalk_etf::{map_get, term_to_bool, term_to_string};
use eetf::{Map, Term};

use super::analysis_prelude::{
    AmbientContext, FilePackage, analyse_module, class_name_pairs, constructor_check_requested,
    extract_class_indexes, request_package_of_file,
};
use crate::diagnostics::{Warning, filter_error_diagnostics};
use crate::respond::{
    compile_ok_response, diagnostic_error_response, error_response, format_codegen_error,
    with_verifier_warnings,
};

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
        crate::project_context::RequestScope::for_source(scope_path.as_deref(), batch.as_deref())
            .in_workspace(request);
    let (mut class_module_index, class_superclass_index) = match extract_class_indexes(request) {
        Ok(indexes) => indexes,
        Err(resp) => return resp,
    };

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

    let FilePackage {
        context: package,
        class_modules,
        unsettled,
        unpinned,
    } = match request_package_of_file(request, &scope, &module, &class_module_index) {
        Ok(package) => package,
        Err(resp) => return resp,
    };
    class_module_index.extend(class_modules);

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
    let (all_diagnostics, analysis) = analyse_module(
        &module,
        parse_diagnostics,
        AmbientContext {
            known_vars: &[],
            package: &package,
            scope: &scope,
            stdlib_mode,
            stdlib_shadowing: !stdlib_mode,
            extra: package_errors,
            loaded_superclasses: &class_superclass_index,
            source: Some(&source),
        },
    );
    let referenced_aliases = analysis.referenced_aliases.clone();

    let error_diags = filter_error_diagnostics(&all_diagnostics);

    if !error_diags.is_empty() {
        return diagnostic_error_response(&error_diags, &source, package.protocol_sources());
    }
    let mut warning_msgs = Warning::of_file(&all_diagnostics, &source, package.protocol_sources());
    warning_msgs.extend(Warning::dividers_of_file(&source));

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

    // Protocol-only files need the same early-return path as
    // handle_compile_expression. generate_module assumes at least
    // one class exists and errors with "Value type module has no class" for
    // protocol-only files. Route through the protocol codegen instead.
    if !module.protocols.is_empty() && module.classes.is_empty() {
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
            package,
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
    let codegen_options = beamtalk_codegen::core_erlang::CodegenOptions::new(&module_name)
        .with_source(&source)
        .with_constructor_check(constructor_check_requested(request))
        .with_class_module_index(class_module_index)
        .with_class_superclass_index(class_superclass_index)
        .with_unsettled_classes(unsettled)
        .with_unpinned_classes(unpinned)
        .with_package(package)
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
