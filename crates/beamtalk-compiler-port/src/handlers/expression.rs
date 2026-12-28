// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `compile_expression` / `compile_expression_trace` request handlers.

use beamtalk_etf::{map_get, term_to_string, term_to_string_list};
use eetf::{Map, Term};

use super::analysis_prelude::{
    AmbientContext, SourceExtent, analyse_module, constructor_check_requested,
    extract_class_indexes, request_package,
};
use super::compile_method::unsaved_comment_warnings;
use crate::diagnostics::{
    Warning, collect_warnings, filter_error_diagnostics, near_miss_divider_warnings,
};
use crate::project_context::RequestScope;
use crate::respond::{
    diagnostic_error_response, error_response, expression_ok_response, format_codegen_error,
    method_definition_ok_response, method_signature_terms, trace_expression_ok_response,
    with_verifier_warnings,
};
use beamtalk_core::semantic_analysis::PackageContext;

use super::inline_definitions::{
    handle_inline_class_definition, handle_inline_protocol_definition,
    handle_inline_type_alias_definition,
};

/// Parse a Beamtalk expression source and run full diagnostics with primitive validation.
///
/// Returns `Ok((module, warnings, analysis))` on success, or
/// `Err(response_term)` containing a formatted `diagnostic_error_response`
/// that the caller should return directly. `analysis` is the full
/// [`AnalysedModule`](beamtalk_core::semantic_analysis::AnalysedModule) this
/// function's own semantic-analysis pass produced — callers that go
/// on to run codegen for the same module hand it to
/// `generate_analysed_module_surfacing_verifier` instead of letting codegen
/// re-derive the prepared tree, class hierarchy, semantic facts, and inferred
/// method return types from scratch. `analysis.referenced_aliases` is the alias-dependency set
/// (the ADR 0108 hot-reload re-check trigger) callers receive
/// as this tuple's third element directly.
///
/// `scope` and `package` are the request's ([`request_package`]): the live
/// image's classes and protocols, and the aliases of earlier turns.
///
/// Uses `compute_diagnostics_and_analysis` (the same analysis as
/// `compute_diagnostics_with_known_vars_classes_and_aliases`, additionally
/// returning the full `AnalysedModule`) so the REPL-inline
/// `compile_expression` path computes the same alias-dependency set
/// `handle_compile`'s file-compile path already does, giving
/// `handle_inline_class_definition` and `handle_inline_protocol_definition`
/// a real set to thread through rather than a hardcoded `&[]`.
pub(crate) fn parse_and_check_expression(
    source: &str,
    known_vars: &[String],
    scope: &RequestScope,
    package: &PackageContext,
    loaded_superclasses: &std::collections::HashMap<String, String>,
) -> Result<
    (
        beamtalk_core::ast::Module,
        Vec<Warning>,
        beamtalk_core::semantic_analysis::AnalysedModule,
    ),
    Term,
> {
    let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
    let (mut module, mut parse_diagnostics) = beamtalk_core::source_analysis::parse(tokens);
    // One compilation unit per class (BT-4721): the same fold the build uses.
    parse_diagnostics.extend(beamtalk_core::compilation::fold_same_file_extensions(
        &mut module,
    ));
    // ADR 0152: an inline class/protocol definition may not carry a `>>` for a
    // class it does not define. A lone `Foo >> sel => ...` (no class in the
    // input) is a live method definition and is routed to the recompile path
    // by `handle_compile_expression`, so it is deliberately not checked here.
    if !module.classes.is_empty() || !module.protocols.is_empty() {
        parse_diagnostics.extend(beamtalk_core::compilation::reject_cross_file_extensions(
            &module,
        ));
    }

    let known_var_refs: Vec<&str> = known_vars.iter().map(String::as_str).collect();
    let (all_diagnostics, analysis) = analyse_module(
        &module,
        parse_diagnostics,
        AmbientContext {
            known_vars: &known_var_refs,
            package,
            scope,
            stdlib_mode: false,
            stdlib_shadowing: false,
            extra: Vec::new(),
            loaded_superclasses,
            source: Some(source),
        },
    );
    let error_diags = filter_error_diagnostics(&all_diagnostics);
    let mut warnings = collect_warnings(&all_diagnostics);
    warnings.extend(near_miss_divider_warnings(source));

    if !error_diags.is_empty() {
        return Err(diagnostic_error_response(
            &error_diags,
            source,
            package.protocol_sources(),
        ));
    }

    Ok((module, warnings, analysis))
}

/// `classes` (one per top-level statement of the REPL input `module`) with every
/// class from the first statement holding a `^` that throws to the eval's
/// non-local-return boundary onward set to `None` (BT-5851). Such a `^` ends
/// the eval with its own value, so the value a plain eval answers, or a
/// statement after it, may not be the statement's own: its static class says
/// nothing about it, and the value is not Character-tagged. The `^` sites are
/// the codegen's own (`block_facts::first_repl_eval_return_statement`, over
/// `repl_eval_returns`), so the rule matches
/// what the eval module does; like analysis, they are read from the
/// normalised tree (`ast::normalize::normalised`), whose spans are the
/// parsed tree's. Statements before the first such `^` keep their class:
/// their values are their own in either mode.
pub(crate) fn statement_classes_before_early_return(
    module: &beamtalk_core::ast::Module,
    mut classes: Vec<Option<String>>,
) -> Vec<Option<String>> {
    let normalised = beamtalk_core::ast::normalize::normalised(module);
    let expressions: Vec<_> = normalised
        .expressions
        .iter()
        .map(|s| s.expression.clone())
        .collect();
    let first_returning =
        beamtalk_core::semantic_analysis::block_facts::first_repl_eval_return_statement(
            &expressions,
        );
    if let Some(first) = first_returning {
        for class in classes.iter_mut().skip(first) {
            *class = None;
        }
    }
    classes
}

/// The variable a top-level statement assigns: `Some(name)` for `name := …`
/// (including `name :: Type := …`), `None` for anything else — destructuring,
/// field assignment, or a non-assignment.
pub(crate) fn assigned_variable(expression: &beamtalk_core::ast::Expression) -> Option<&str> {
    match expression {
        beamtalk_core::ast::Expression::Assignment { target, .. } => match target.as_ref() {
            beamtalk_core::ast::Expression::Identifier(id) => Some(id.name.as_str()),
            _ => None,
        },
        _ => None,
    }
}

fn is_expect(expression: &beamtalk_core::ast::Expression) -> bool {
    matches!(
        expression,
        beamtalk_core::ast::Expression::ExpectDirective { .. }
    )
}

/// The error for the first top-level `@expect` of a typed text that has neither
/// an expression nor a definition below it.
fn dangling_expect(
    module: &beamtalk_core::ast::Module,
) -> Option<beamtalk_core::source_analysis::Diagnostic> {
    let last_target = module
        .expressions
        .iter()
        .filter(|statement| !is_expect(&statement.expression))
        .map(|statement| statement.expression.span())
        .chain(module.classes.iter().map(|class| class.span))
        .chain(module.protocols.iter().map(|protocol| protocol.span))
        .chain(module.method_definitions.iter().map(|method| method.span))
        .chain(module.type_aliases.iter().map(|alias| alias.span))
        .chain(module.native_declarations.iter().map(|native| native.span))
        .map(beamtalk_core::source_analysis::Span::start)
        .max();
    module
        .expressions
        .iter()
        .map(|statement| &statement.expression)
        .find(|expression| {
            is_expect(expression) && last_target.is_none_or(|at| at < expression.span().start())
        })
        .map(|directive| beamtalk_core::semantic_analysis::dangling_expect_error(directive.span()))
}

/// The error for a text whose expressions would run too late, or never. Every
/// definition of a text takes effect before any of its expressions runs, and only a
/// class definition has the expressions after it run.
fn misplaced_expression(
    module: &beamtalk_core::ast::Module,
) -> Option<beamtalk_core::source_analysis::Diagnostic> {
    // A `Foo >> bar` of a class in the same text is among the methods of the class.
    let methods = module
        .classes
        .iter()
        .flat_map(|class| class.methods.iter().chain(&class.class_methods));
    let last_definition = module
        .classes
        .iter()
        .map(|class| class.span)
        .chain(methods.map(|method| method.span))
        .chain(module.protocols.iter().map(|protocol| protocol.span))
        .chain(module.method_definitions.iter().map(|method| method.span))
        .max_by_key(|span| span.start())?;
    let first_expression = module.expressions.first()?.expression.span();
    let (message, hint) = if first_expression.start() < last_definition.start() {
        (
            "An expression cannot come before a definition in the same text. Nothing was run or \
             changed.",
            "Evaluate the expression on its own first, then the definition.",
        )
    } else if module.classes.is_empty() {
        (
            "An expression cannot follow a protocol or method definition in the same text. \
             Nothing was run or changed.",
            "Evaluate the definition on its own first, then the expression.",
        )
    } else {
        return None;
    };
    Some(
        beamtalk_core::source_analysis::Diagnostic::error(message, first_expression)
            .with_hint(hint),
    )
}

/// Handle a single `compile_expression` request.
pub(crate) fn handle_compile_expression(request: &Map) -> Term {
    handle_compile_expression_with_options(
        request,
        &beamtalk_codegen::core_erlang::CodegenOptions::new("repl_eval"),
    )
}

/// [`handle_compile_expression`] with a `CodegenOptions` seam: only its
/// `with_injected_verifier_violation` test hook is consumed (BT-3778) — the
/// REPL expression path builds its own generator, so no other option applies.
pub(crate) fn handle_compile_expression_with_options(
    request: &Map,
    options: &beamtalk_codegen::core_erlang::CodegenOptions,
) -> Term {
    compile_expression_request(request, options, ExpressionMode::Plain)
}

/// How a REPL expression's top-level statements are compiled. Definitions
/// (class, method, protocol, type alias) are handled identically in both
/// modes — only the code generated for plain statements differs (BT-5790).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ExpressionMode {
    /// `eval/1` returns `{Result, FinalState}`: the last statement's value.
    Plain,
    /// `eval/1` returns `{[{<<"src0">>, V0}, ...], FinalState}`: one step per
    /// top-level statement.
    Trace,
}

/// The one request body behind `compile_expression` and
/// `compile_expression_trace`. Sharing it is what keeps traced eval from
/// drifting from plain eval: the same fields are read, the same definitions
/// are recognised and answered with the same responses, and only the final
/// expression codegen depends on `mode` (BT-5790).
#[allow(clippy::too_many_lines)]
fn compile_expression_request(
    request: &Map,
    options: &beamtalk_codegen::core_erlang::CodegenOptions,
    mode: ExpressionMode,
) -> Term {
    let inject_verifier_violation = options.injects_verifier_violation();
    // Extract required fields
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };

    let Some(module_name) = map_get(request, "module").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'module' field".to_string()]);
    };

    let known_vars = map_get(request, "known_vars")
        .and_then(term_to_string_list)
        .unwrap_or_default();

    let (class_module_index, class_superclass_index) = match extract_class_indexes(request) {
        Ok(indexes) => indexes,
        Err(resp) => return resp,
    };
    // REPL input — a bare expression or an inline class/protocol typed at
    // the prompt — belongs to no file's project, so it always analyses under
    // the legacy scope, even if the request names a `source_path` (BT-4322,
    // BT-4325). Only file-backed requests (`compile`, `compile_method`,
    // `diagnostics` with a path) take a project scope. The workspace project's
    // `type` aliases and Erlang modules are known to it (BT-7053).
    let scope = RequestScope::for_source(None, None)
        .in_workspace(request)
        .of_typed_text();
    let package = match request_package(request, &scope, SourceExtent::Part) {
        Ok(package) => package,
        Err(resp) => return resp,
    };

    let (mut module, warnings, analysis) = match parse_and_check_expression(
        &source,
        &known_vars,
        &scope,
        &package,
        &class_superclass_index,
    ) {
        Ok(r) => r,
        Err(resp) => return resp,
    };
    if let Some(diagnostic) = dangling_expect(&module) {
        return diagnostic_error_response(&[&diagnostic], &source, package.protocol_sources());
    }
    // The analysis has applied them; they are no statements to run (BT-7133).
    module
        .expressions
        .retain(|statement| !is_expect(&statement.expression));

    if let Some(diagnostic) = misplaced_expression(&module) {
        return diagnostic_error_response(&[&diagnostic], &source, package.protocol_sources());
    }

    // Extract optional module_name override for inline class definitions
    // so they produce the same module name as file-based compilation in package mode.
    let module_name_override = map_get(request, "module_name").and_then(term_to_string);

    if !module.protocols.is_empty() {
        // BT-5890: stdlib protocol names are reserved here too, like in a
        // file compile (`handle_compile`). REPL expressions are never stdlib.
        let mut reservation = Vec::new();
        beamtalk_core::semantic_analysis::check_stdlib_protocol_reservation(
            &module,
            &mut reservation,
        );
        if !reservation.is_empty() {
            let refs: Vec<_> = reservation.iter().collect();
            return diagnostic_error_response(&refs, &source, package.protocol_sources());
        }
    }

    // If the parsed module contains class definitions, use compile path
    if !module.classes.is_empty() {
        let referenced_aliases = analysis.referenced_aliases.clone();
        // A standalone `>>` that survives the same-file fold in an inline
        // definition (class or protocol) is rejected in
        // `parse_and_check_expression` (ADR 0152), so `analysis` is never
        // stale here.
        let analysis = Some(analysis);
        return handle_inline_class_definition(
            &module,
            &source,
            &module_name,
            &warnings,
            &scope,
            (class_module_index, class_superclass_index),
            package,
            module_name_override.as_deref(),
            &referenced_aliases,
            analysis,
            constructor_check_requested(request),
            inject_verifier_violation,
        );
    }

    // If the parsed module contains standalone method definitions, return method info
    if !module.method_definitions.is_empty() {
        if module.method_definitions.len() > 1 {
            return error_response(&[
                "Multiple standalone method definitions in a single expression are not supported. \
                 Define each method separately, or use a class definition with inline methods."
                    .to_string(),
            ]);
        }
        let method_def = &module.method_definitions[0];
        let class_name = method_def.class_name.name.to_string();
        let selector = method_def.method.selector.name().to_string();
        // `method_source` must be the METHOD's source (`sel => body`), not the
        // full `Class >> sel => body` input — it is recorded verbatim in the
        // ChangeLog and written back on flush. Echoing the input would splice a
        // stray `Class >>` extension into the class body on flush.
        // `unparse_method` re-emits the parsed method, comments, operand
        // parentheses and all, so the recorded source round-trips cleanly and a
        // flush never drops parentheses the user wrote (BT-4059; reflected
        // `methodSource`, from codegen, keeps them too).
        let method_source = beamtalk_core::unparse::unparse_method(&method_def.method);
        let (return_type, param_types) = method_signature_terms(&method_def.method);
        // `method_source` leaves out what stands above the header. The install
        // that follows has the class's source, so it is given those comments
        // and names the ones that do not stand in the file (BT-7059). A
        // protocol's install does not judge them: `header_warnings` is for it.
        let commented_source =
            beamtalk_core::unparse::unparse_method_with_leading_comments(&method_def.method);
        let mut warnings = warnings.clone();
        // The install that follows reports the dividers of `method_source` only.
        let installed = near_miss_divider_warnings(&method_source);
        warnings.retain(|w| !installed.contains(w));
        warnings.extend(unsaved_comment_warnings(
            &selector,
            &source,
            &commented_source,
            &[],
        ));
        let header_warnings =
            unsaved_comment_warnings(&selector, &commented_source, &method_source, &[]);
        return method_definition_ok_response(
            &class_name,
            &selector,
            method_def.is_class_method,
            &method_source,
            &commented_source,
            &return_type,
            &param_types,
            &warnings,
            &header_warnings,
        );
    }

    // If the parsed module contains protocol definitions, compile and return them
    if !module.protocols.is_empty() {
        // `parse_and_check_expression` computes
        // `referenced_aliases` for this REPL-expression path too (mirroring
        // `handle_compile`'s file-compile path below), so this call site
        // passes a real set rather than a hardcoded `&[]`.
        let referenced_aliases = analysis.referenced_aliases.clone();
        return handle_inline_protocol_definition(
            &module,
            &source,
            &warnings,
            &scope,
            (class_module_index, class_superclass_index),
            package,
            module_name_override.as_deref(),
            None,
            false, // REPL expressions are never stdlib
            &referenced_aliases,
            Some(analysis),
        );
    }

    // ADR 0108 Phase 8: If the parsed module contains a `type
    // Name = ...` declaration, return alias metadata for the REPL session
    // to register — no Core Erlang / bytecode step, since aliases erase
    // entirely at resolution time (ADR 0108 Semantics) and have no runtime
    // representation to compile.
    if !module.type_aliases.is_empty() {
        return handle_inline_type_alias_definition(
            &module,
            &source,
            &warnings,
            &analysis.alias_registry,
        );
    }

    if module.expressions.is_empty() {
        return error_response(&["No expressions to compile".to_string()]);
    }

    // Generate Core Erlang for all expressions (multi-statement support)
    let mut expressions: Vec<_> = module
        .expressions
        .iter()
        .map(|s| s.expression.clone())
        .collect();
    // BT-6640: carry over the marks semantic analysis made on sends of a
    // Block-intrinsic selector to a receiver that can never be a Block;
    // otherwise the REPL would lower the intrinsic where a compiled file calls
    // the user's method. The statements stay as written, so the record of
    // removed operand parentheses is still built from them.
    beamtalk_core::semantic_analysis::copy_ordinary_send_marks(&analysis.module, &mut expressions);
    // What the workspace needs about each top-level statement, in order, the
    // same for both modes: the variable it assigns (BT-4911; announced as
    // `BindingChanged`, BT-5833) and the static class of its value (for
    // Character display, BT-5834), read from this compile's own analysis by
    // the completion resolver's rule.
    let step_assignments: Vec<Option<&str>> = expressions.iter().map(assigned_variable).collect();
    let step_classes = statement_classes_before_early_return(
        &module,
        beamtalk_language_service::queries::completion_provider::statement_classes(
            &module,
            &analysis.type_map,
        ),
    );
    if mode == ExpressionMode::Trace {
        return match beamtalk_repl::codegen::generate_repl_expressions_traced_surfacing_verifier(
            &expressions,
            &module.pipeline_sends,
            &module.literal_comments,
            &source,
            &module_name,
            class_module_index,
            Some(&analysis.class_hierarchy),
            inject_verifier_violation,
        ) {
            Ok((code, verifier_diagnostics)) => trace_expression_ok_response(
                &code,
                &with_verifier_warnings(&warnings, &verifier_diagnostics),
                &step_assignments,
                &step_classes,
            ),
            Err(e) => error_response(&[format_codegen_error(&e, &source)]),
        };
    }
    // The session variable to rebind to this eval's result: only when the whole
    // source is one `name := …` statement. With several statements the eval
    // module has already threaded each assignment through its own bindings,
    // and the call's single result belongs to the last statement only.
    let assigned_var = match step_assignments.as_slice() {
        [only] => *only,
        _ => None,
    };
    match beamtalk_repl::codegen::generate_repl_expressions_surfacing_verifier(
        &expressions,
        &module.pipeline_sends,
        &module.literal_comments,
        &module_name,
        class_module_index,
        Some(&analysis.class_hierarchy),
        inject_verifier_violation,
    ) {
        Ok((code, verifier_diagnostics)) => expression_ok_response(
            &code,
            &with_verifier_warnings(&warnings, &verifier_diagnostics),
            assigned_var,
            &step_assignments,
            &step_classes,
        ),
        Err(e) => error_response(&[format_codegen_error(&e, &source)]),
    }
}

/// Handle a `compile_expression_trace` request.
///
/// Same request fields, parsing, validation and definition handling as
/// `compile_expression` (one shared body, BT-5790): a class, method, protocol
/// or type alias definition gets exactly the response `compile_expression`
/// gives it. Plain statements compile to a trace module whose `eval/1`
/// returns `{[{<<"src0">>, V0}, ...], FinalState}` instead of
/// `{Result, FinalState}`, answered without `assigned_var`.
pub(crate) fn handle_compile_expression_trace(request: &Map) -> Term {
    handle_compile_expression_trace_with_options(
        request,
        &beamtalk_codegen::core_erlang::CodegenOptions::new("repl_eval"),
    )
}

/// [`handle_compile_expression_trace`] with the same `CodegenOptions` test-hook
/// seam as [`handle_compile_expression_with_options`].
pub(crate) fn handle_compile_expression_trace_with_options(
    request: &Map,
    options: &beamtalk_codegen::core_erlang::CodegenOptions,
) -> Term {
    compile_expression_request(request, options, ExpressionMode::Trace)
}
