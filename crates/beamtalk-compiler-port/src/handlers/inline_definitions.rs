// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Helpers for turning a parsed inline class/protocol/type-alias
//! declaration (a REPL `compile_expression` turn) into its response —
//! shared by [`super::expression::handle_compile_expression`].

use eetf::Term;

use crate::diagnostics::Warning;
use beamtalk_core::semantic_analysis::ProtocolSourceMap;

use crate::respond::{
    class_definition_ok_response, diagnostic_error_response, error_response, format_codegen_error,
    protocol_definition_ok_response, type_alias_definition_ok_response, with_verifier_warnings,
};

/// Derive a BEAM module name for a class, using either an explicit
/// override (from package-mode callers) or the default `bt@{snake_case}`
/// convention.  All code paths that produce module names for `.bt` classes
/// should call this function so the derivation logic is unified.
///
/// ADR 0119: the no-override branch mints the name via
/// `ClassModuleRegistry::assign` — this is exactly that method's documented
/// use case (a hot-reloaded inline class definition with no `.bt` source
/// file to derive a path-based name from), exercising the registry primitive
/// `beamtalk-core` provides. `module_name_override` is left as a
/// direct pass-through: it is the exact, already-correct (subdirectory-aware)
/// module name a package-mode caller's own Pass 1 computed, not a name this
/// function should re-derive.
pub(crate) fn derive_class_module_name(
    class_name: &str,
    module_name_override: Option<&str>,
    stdlib_mode: bool,
) -> String {
    use beamtalk_core::semantic_analysis::{ClassModuleRegistry, ModuleNamingScheme, PackageId};

    if let Some(name) = module_name_override {
        return name.to_string();
    }
    let (pkg, naming) = if stdlib_mode {
        (PackageId::Stdlib, ModuleNamingScheme::Stdlib)
    } else {
        (PackageId::SingleFile, ModuleNamingScheme::SingleFile)
    };
    ClassModuleRegistry::new()
        .assign(&pkg, class_name, &naming)
        .as_str()
        .to_string()
}

/// Handle inline class definition in REPL expression context.
/// Merges any standalone method definitions into the class, generates code,
/// and returns a `class_definition` response.
/// Also compiles any trailing expressions and includes them in the response.
/// Accepts `class_superclass_index` to resolve cross-file inheritance chains.
/// Accepts `class_module_index` for package-qualified class references in trailing
/// expressions and the class body itself.
/// Accepts optional `module_name_override` so package-qualified names
/// are used consistently across all load paths.
/// Accepts `referenced_aliases` — the caller's already-computed
/// alias-dependency set (`parse_and_check_expression`'s
/// `compute_diagnostics_and_analysis` result), threaded into the
/// response so the Erlang side can register the same `beamtalk_alias_xref`
/// dependency edges a file-defining compile gets. Mirrors
/// `handle_inline_protocol_definition`'s identical parameter.
/// Accepts `analysis` — the caller's already-computed
/// [`AnalysedModule`](beamtalk_core::semantic_analysis::AnalysedModule),
/// threaded into codegen so it doesn't
/// re-derive the class hierarchy, semantic facts, and inferred method return
/// types from scratch. `None` when the caller has no analysis to hand off
/// (or, per `handle_compile_expression`'s call site, when a standalone
/// method merge between `analysis` and codegen would make it stale) —
/// codegen falls back to computing its own.
#[allow(clippy::too_many_arguments)]
pub(crate) fn handle_inline_class_definition(
    module: &beamtalk_core::ast::Module,
    source: &str,
    expr_module_name: &str,
    warnings: &[Warning],
    class_superclass_index: &std::collections::HashMap<String, String>,
    class_module_index: std::collections::HashMap<String, String>,
    package: std::sync::Arc<beamtalk_core::semantic_analysis::PackageContext>,
    module_name_override: Option<&str>,
    referenced_aliases: &[ecow::EcoString],
    analysis: Option<beamtalk_core::semantic_analysis::AnalysedModule>,
    constructor_check: bool,
    inject_verifier_violation: bool,
) -> Term {
    let warnings = warnings.to_vec();
    // Same-file extensions were folded before analysis (BT-4721) and a standalone
    // method whose target is not defined here was rejected with the parse
    // diagnostics (ADR 0152), so none remain.
    debug_assert!(module.method_definitions.is_empty());

    // Use unified module name derivation so inline class definitions
    // in package mode produce the same module name as file-based compilation.
    let class_module_name =
        derive_class_module_name(&module.classes[0].name.name, module_name_override, false);

    let classes: Vec<(String, String)> = module
        .classes
        .iter()
        .map(|c| (c.name.name.to_string(), c.superclass_name().to_string()))
        .collect();

    // The trailing statements' facts, as a plain expression compile reports
    // them (BT-5833, BT-5834): what each assigns and its value's class. Read
    // before `analysis` is handed to codegen; no classes when it is stale.
    let trailing_assignments: Vec<Option<String>> = module
        .expressions
        .iter()
        .map(|s| super::expression::assigned_variable(&s.expression).map(str::to_string))
        .collect();
    let trailing_assignments: Vec<Option<&str>> =
        trailing_assignments.iter().map(Option::as_deref).collect();
    let mut trailing_exprs: Vec<_> = module
        .expressions
        .iter()
        .map(|s| s.expression.clone())
        .collect();
    // BT-6640: the ordinary-send marks of the analysis, when there is one (see
    // `handle_compile_expression`).
    if let Some(a) = analysis.as_ref() {
        beamtalk_core::semantic_analysis::copy_ordinary_send_marks(&a.module, &mut trailing_exprs);
    }
    let trailing_classes = analysis.as_ref().map(|a| {
        super::expression::statement_classes_before_early_return(
            module,
            beamtalk_language_service::queries::completion_provider::statement_classes(
                module,
                &a.type_map,
            ),
        )
    });

    // Compile trailing expressions (after class body) so the Erlang side
    // can evaluate them and return their result instead of the class name.
    let mut trailing_verifier_diagnostics = Vec::new();
    let trailing_core_erlang = if module.expressions.is_empty() {
        None
    } else {
        // ADR 0129 §2: trailing sends must get the same direct-call
        // eligibility as a plain `compile_expression`, so a sealed stateless
        // facade defined in this same turn is direct-called. `analysis` is
        // `None` when a standalone method merge made it stale; that falls back
        // to `class_send` (correct, just not the direct-call fast path).
        let trailing_result = beamtalk_repl::codegen::generate_repl_expressions_surfacing_verifier(
            &trailing_exprs,
            &module.pipeline_sends,
            &module.literal_comments,
            expr_module_name,
            class_module_index.clone(),
            analysis.as_ref().map(|a| &a.class_hierarchy),
            inject_verifier_violation,
        );
        match trailing_result {
            Ok((code, diagnostics)) => {
                trailing_verifier_diagnostics = diagnostics;
                Some(code)
            }
            Err(e) => {
                return error_response(&[format_codegen_error(&e, source)]);
            }
        }
    };

    let codegen_options = beamtalk_codegen::core_erlang::CodegenOptions::new(&class_module_name)
        .with_source(source)
        .with_constructor_check(constructor_check)
        .with_class_superclass_index(class_superclass_index.clone())
        .with_class_module_index(class_module_index)
        .with_package(package);
    let generated = if let Some(mut analysis) = analysis {
        // Lower the analysed (prepared) tree at the driver boundary; codegen
        // compiles it as is.
        beamtalk_core::semantic_analysis::lower_analysed_module_for_codegen(&mut analysis);
        beamtalk_codegen::core_erlang::generate_analysed_module_surfacing_verifier(
            analysis,
            codegen_options,
        )
    } else {
        beamtalk_codegen::core_erlang::generate_module_surfacing_verifier(module, codegen_options)
    };
    match generated {
        Ok((code, verifier_diagnostics)) => {
            // Class-module findings first, then the trailing expressions'
            // (BT-3778).
            let verifier_diagnostics: Vec<_> = verifier_diagnostics
                .into_iter()
                .chain(trailing_verifier_diagnostics)
                .collect();
            class_definition_ok_response(
                &code,
                &class_module_name,
                &classes,
                trailing_core_erlang.as_deref().map(|core_erlang| {
                    crate::respond::TrailingStatements {
                        core_erlang,
                        assignments: &trailing_assignments,
                        classes: trailing_classes.as_deref(),
                    }
                }),
                &with_verifier_warnings(&warnings, &verifier_diagnostics),
                referenced_aliases,
            )
        }
        Err(e) => error_response(&[format_codegen_error(&e, source)]),
    }
}

/// Handle protocol definitions in the REPL.
///
/// Compiles protocol-only modules to Core Erlang (which generates `register_class/0`
/// with protocol registration), then returns a `protocol_definition`
/// response so the Erlang side can load and execute the module.
/// Accepts optional `module_name_override` for package-mode consistency.
/// Accepts `referenced_aliases` — the caller's already-computed
/// alias-dependency set, threaded straight into the response so the Erlang
/// side can register the same `beamtalk_alias_xref` dependency edges a
/// class-defining compile gets. Both callers (the REPL
/// `compile_expression` path and `handle_compile`'s file-compile path)
/// pass a genuinely-computed set, never a hardcoded empty one.
/// Accepts `package` — the request's classes and aliases, built by
/// `analysis_prelude::request_package` and handed to `CodegenOptions::with_package`
/// exactly as the other three call sites do (`handle_inline_class_definition`,
/// `handle_compile`'s class path, `handle_compile_method`) — so a protocol
/// method signature referencing a cross-module alias resolves to a `user_type`
/// reference in the generated `-type` attributes instead of silently dropping
/// the alias (empty registry).
/// Accepts `analysis` — mirrors `handle_inline_class_definition`'s
/// identical parameter; both callers pass their own already-computed
/// [`AnalysedModule`](beamtalk_core::semantic_analysis::AnalysedModule)
/// unconditionally since, unlike the class path, nothing mutates `module`
/// between computing it and this call.
#[allow(clippy::too_many_arguments)]
pub(crate) fn handle_inline_protocol_definition(
    module: &beamtalk_core::ast::Module,
    source: &str,
    warnings: &[Warning],
    class_superclass_index: &std::collections::HashMap<String, String>,
    class_module_index: std::collections::HashMap<String, String>,
    package: std::sync::Arc<beamtalk_core::semantic_analysis::PackageContext>,
    module_name_override: Option<&str>,
    stdlib_mode: bool,
    referenced_aliases: &[ecow::EcoString],
    analysis: Option<beamtalk_core::semantic_analysis::AnalysedModule>,
) -> Term {
    let first_protocol_name = &module.protocols[0].name.name;
    let protocol_module_name =
        derive_class_module_name(first_protocol_name, module_name_override, stdlib_mode);

    let protocol_names: Vec<String> = module
        .protocols
        .iter()
        .map(|p| p.name.name.to_string())
        .collect();

    let codegen_options = beamtalk_codegen::core_erlang::CodegenOptions::new(&protocol_module_name)
        .with_source(source)
        .with_class_superclass_index(class_superclass_index.clone())
        .with_class_module_index(class_module_index)
        .with_package(package);
    // No lowering needed here — both callers only reach this function once
    // `module.classes` is confirmed empty (a protocol-only compile), and the
    // writeback trio only ever touches `module.classes`, so it would be a
    // no-op.
    let generated = if let Some(analysis) = analysis {
        beamtalk_codegen::core_erlang::generate_analysed_module_surfacing_verifier(
            analysis,
            codegen_options,
        )
    } else {
        beamtalk_codegen::core_erlang::generate_module_surfacing_verifier(module, codegen_options)
    };
    match generated {
        Ok((code, verifier_diagnostics)) => protocol_definition_ok_response(
            &code,
            &protocol_module_name,
            &protocol_names,
            &with_verifier_warnings(warnings, &verifier_diagnostics),
            referenced_aliases,
        ),
        Err(e) => error_response(&[format_codegen_error(&e, source)]),
    }
}

/// Handle a single `type Name = ...` declaration typed directly at the REPL
/// (ADR 0108 Phase 8).
///
/// By the time this is called, `parse_and_check_expression` has already run
/// full semantic analysis (`AliasRegistry::register_module` — namespace
/// collision, duplicate, and unbound-type-variable checks) and returned no
/// error diagnostics, so the declaration is already known-valid; this just
/// shapes the response. Mirrors the standalone-method-definition precedent
/// of requiring exactly one declaration per turn — batch multi-alias
/// resolution (topological ordering across several declarations at once) is
/// a file-compile concern, not a single REPL turn's.
pub(crate) fn handle_inline_type_alias_definition(
    module: &beamtalk_core::ast::Module,
    source: &str,
    warnings: &[Warning],
    registry: &beamtalk_core::semantic_analysis::AliasRegistry,
) -> Term {
    if module.type_aliases.len() > 1 {
        return error_response(&[
            "Multiple type alias definitions in a single expression are not supported. \
             Define each `type Name = ...` alias separately."
                .to_string(),
        ]);
    }
    if !module.expressions.is_empty() {
        return error_response(&[
            "A type alias declaration cannot be combined with other expressions in the \
             same input; declare it on its own, then use it in a later expression."
                .to_string(),
        ]);
    }

    let alias = &module.type_aliases[0];
    // `register_module` compares only the aliases of one file; a live
    // declaration is compared with every alias the session loaded.
    if let Some(collision) = registry
        .get(&alias.name.name)
        .and_then(|info| registry.loaded_erlang_type_collision(info, alias.name.span))
    {
        return diagnostic_error_response(&[&collision], source, &ProtocolSourceMap::new());
    }
    let expansion = beamtalk_core::unparse::unparse_type_annotation_display(&alias.annotation);
    let params: Vec<&str> = alias.params.iter().map(|p| p.name.name.as_str()).collect();
    type_alias_definition_ok_response(
        &alias.name.name,
        &params,
        &expansion,
        alias.doc_comment.as_deref(),
        // ADR 0164: decided over the registry this turn's analysis built, which
        // carries the aliases of earlier turns, so a cycle through them counts.
        registry.is_recursive(&alias.name.name),
        warnings,
    )
}
