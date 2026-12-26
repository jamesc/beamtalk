// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! REPL and test evaluation module assembly.
//!
//! **DDD Context:** REPL
//!
//! This module handles the assembly of REPL evaluation modules, creating
//! `eval/1` functions that evaluate expressions with workspace bindings.
//! Expression compilation is delegated to the core codegen generator;
//! this module owns the REPL-specific concerns:
//!
//! - Module structure (`module '...' ['eval'/1]`)
//! - Workspace binding threading (`State = Bindings`, `maps:put` updates)
//! - Trace mode wrapping (per-expression `{<<"source">>, Value}` pairs)
//! - Multi-expression sequencing with state threading
//! - Test module generation (no workspace bindings)

use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;
use beamtalk_cerl_doc::leaf::{atom, var};
use beamtalk_codegen::core_erlang::module_shell::core_module;
use beamtalk_codegen::core_erlang::{
    CodeGenContext, CodeGenError, CoreErlangGenerator, GeneratedModule, Result,
};
use beamtalk_core::ast::normalize::{
    PeeledParens, expr_needs_normalising, peel_operand_parens_expr_recording,
};
use beamtalk_core::ast::{Expression, LiteralComments, Pattern, PipelineSends};
use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
use beamtalk_core::source_analysis::Diagnostic;
use std::borrow::Cow;

// ── Public API ──────────────────────────────────────────────────────────

/// `expressions` with redundant send-operand parentheses stripped
/// (`ast::normalize`, BT-4059), borrowed when there are none, and a record of
/// the wrappers removed.
///
/// The REPL entries build a [`CoreErlangGenerator`] directly rather than
/// going through `generate_module_with_warnings`, so they normalise here:
/// every public entry below compiles the peeled form, so `(e) foo` evaluates
/// exactly like `e foo` in the REPL as it does in compiled modules. The record
/// goes to the generator ([`CoreErlangGenerator::set_peeled_parens`]) so a
/// method source it reflects (a `ClassBuilder` block method) keeps the
/// parentheses as written.
fn peeled(expressions: &[Expression]) -> (Cow<'_, [Expression]>, PeeledParens) {
    let mut record = PeeledParens::default();
    if expressions.iter().any(expr_needs_normalising) {
        let mut owned = expressions.to_vec();
        for expression in &mut owned {
            peel_operand_parens_expr_recording(expression, &mut record);
        }
        (Cow::Owned(owned), record)
    } else {
        (Cow::Borrowed(expressions), record)
    }
}

/// The one constructor every eval entry point builds its generator through
/// (BT-6221): the REPL expression, traced and test-expression paths, and the
/// convenience wrappers over them. A new entry point that builds its generator
/// here cannot miss the class hierarchy a `Pattern::Type` arm is lowered
/// against (BT-6213).
///
/// `session` is the REPL's class module index and the hierarchy of the
/// session's analysis, when the caller has one. With a hierarchy the
/// generator also gets direct-call eligibility and supervisor classes
/// (ADR 0142, ADR 0129). Without one (no analysis, a stale one, or a test
/// expression) type-pattern lowering still answers class queries from the
/// built-in hierarchy, so `n :: Number` matches an `Integer` on every path.
fn new_eval_generator(
    module_name: &str,
    peeled_parens: PeeledParens,
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    session: Option<(
        std::collections::HashMap<String, String>,
        Option<&ClassHierarchy>,
    )>,
) -> CoreErlangGenerator {
    let mut generator = CoreErlangGenerator::new(module_name);
    generator.set_peeled_parens(peeled_parens);
    generator.set_pipeline_sends(pipeline_sends.clone());
    generator.set_literal_comments(literal_comments.clone());
    let mut hierarchy = None;
    if let Some((class_module_index, session_hierarchy)) = session {
        generator.set_class_module_index(class_module_index);
        hierarchy = session_hierarchy;
    }
    match hierarchy {
        Some(hierarchy) => {
            generator.set_direct_call_eligible_from_hierarchy(hierarchy);
            generator.set_supervisor_classes_from_hierarchy(hierarchy);
            generator.set_pattern_class_hierarchy(hierarchy);
        }
        None => generator.set_pattern_class_hierarchy(&ClassHierarchy::with_builtins()),
    }
    generator
}

/// Generates Core Erlang for a REPL expression.
///
/// This creates a simple module that evaluates a single expression and
/// returns its value. Used by the REPL for interactive evaluation.
///
/// The generated module has an `eval/1` function that takes a bindings map
/// and returns the expression result.
///
/// # Arguments
///
/// * `expression` - The Beamtalk expression AST to evaluate
/// * `module_name` - Unique module name (e.g., `repl_eval_42`)
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
pub fn generate_repl_expression(expression: &Expression, module_name: &str) -> Result<String> {
    let (expression, peeled_parens) = peeled(std::slice::from_ref(expression));
    let mut generator = new_eval_generator(
        module_name,
        peeled_parens,
        &PipelineSends::default(),
        &LiteralComments::default(),
        None,
    );
    let mut assembler = ReplAssembler::new(&mut generator);
    let doc = assembler.generate_repl_module(&expression[0])?;
    Ok(doc.to_pretty_string())
}

/// Generates Core Erlang for multiple REPL expressions.
///
/// Like [`generate_repl_expression`] but accepts a slice of expressions,
/// generating a single `eval/1` that evaluates all of them in sequence
/// and threads the bindings State between identifier assignments.
///
/// For a single expression, delegates to [`generate_repl_expression`].
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
pub fn generate_repl_expressions(expressions: &[Expression], module_name: &str) -> Result<String> {
    generate_repl_expressions_with_index(expressions, module_name, std::collections::HashMap::new())
}

/// Generates Core Erlang for multiple REPL expressions with a class module index.
///
/// Like [`generate_repl_expressions`] but accepts a `class_module_index` that maps
/// class names to their compiled module names (e.g. `"Counter"` -> `"bt@getting_started@counter"`).
/// This is needed in workspace/package mode so that `compiled_module_name` resolves
/// class references correctly instead of falling back to the best-effort convention.
///
/// ADR 0119: `class_module_index` stays a plain `HashMap` here — it
/// is ADR 0050's stable, versioned compiler-port wire field (predating this
/// ADR), not a shape this crate should reinterpret. What changed is what
/// happens to it downstream: [`CoreErlangGenerator::set_class_module_index`]
/// converts it straight into the shared
/// [`ClassModuleRegistry`](beamtalk_core::semantic_analysis::ClassModuleRegistry)
/// that `compiled_module_name` queries, so the REPL no longer feeds a
/// resolution path independent from the CLI's own package-mode index —
/// both converge on the one registry authority.
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher)] // concrete HashMap matches internal generator field type
pub fn generate_repl_expressions_with_index(
    expressions: &[Expression],
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
) -> Result<String> {
    generate_repl_expressions_impl(
        expressions,
        &PipelineSends::default(),
        &LiteralComments::default(),
        module_name,
        class_module_index,
        None,
        false,
    )
    .map(|m| m.code)
}

/// Like [`generate_repl_expressions_with_index`] but also computes direct-call
/// eligibility from `hierarchy` (ADR 0142 §1-§2).
///
/// A send of a class method the class defines and may run in the caller
/// (`System osPlatform`) then emits the guarded direct call: one
/// `persistent_term` read of the call target's static call key (BT-4316),
/// whose value is the `ClassRef` passed to `call 'Module':'Fn'(ClassRef, ...)`,
/// with `beamtalk_object_class:class_send` as the fallback. The rule is the one
/// module codegen and the lints use (`ClassHierarchy::is_direct_call_eligible`,
/// through `CoreErlangGenerator::compute_direct_call_eligible`).
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher)]
pub fn generate_repl_expressions_with_hierarchy(
    expressions: &[Expression],
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: &ClassHierarchy,
) -> Result<String> {
    generate_repl_expressions_impl(
        expressions,
        &PipelineSends::default(),
        &LiteralComments::default(),
        module_name,
        class_module_index,
        Some(hierarchy),
        false,
    )
    .map(|m| m.code)
}

#[allow(clippy::implicit_hasher, clippy::too_many_arguments)]
fn generate_repl_expressions_impl(
    expressions: &[Expression],
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: Option<&ClassHierarchy>,
    inject_verifier_violation: bool,
) -> Result<GeneratedModule> {
    if expressions.is_empty() {
        return Err(CodeGenError::UnsupportedFeature {
            feature: "empty expression list".to_string(),
            span: None,
        });
    }
    let (expressions, peeled_parens) = peeled(expressions);
    let mut generator = new_eval_generator(
        module_name,
        peeled_parens,
        pipeline_sends,
        literal_comments,
        Some((class_module_index, hierarchy)),
    );
    let mut assembler = ReplAssembler::new(&mut generator);
    let doc = assembler.generate_repl_module_multi(&expressions)?;
    let code = doc.to_pretty_string();
    generator.inject_synthetic_verifier_violation(inject_verifier_violation, expressions[0].span());
    Ok(GeneratedModule {
        code,
        warnings: generator.take_codegen_warnings(),
    })
}

/// Like [`generate_repl_expressions_with_hierarchy`] /
/// [`generate_repl_expressions_with_index`] (`hierarchy` is `None` for the
/// latter) but also returns the `ThreadedIr` verifier diagnostics (ADR 0111
/// Addendum 17, BT-3778) and, when `BEAMTALK_CODEGEN_DIAGNOSTICS=1` asked for
/// them, the codegen report hints (BT-4292), through the same
/// [`GeneratedModule::into_code_and_verifier_diagnostics`] filter the module
/// compile path uses; every other codegen warning is dropped. The diagnostics
/// are warnings: generation still succeeds with the generator's output.
///
/// `literal_comments` is the module's collection-literal comment record
/// (BT-3983, `Module::literal_comments`), passed like `pipeline_sends` so a
/// `ClassBuilder` block method's reflected source keeps those comments
/// (BT-4708).
///
/// `pipeline_sends` is the `|>` record (ADR 0145) of the module the
/// expressions were parsed from (`Module::pipeline_sends`): expressions
/// outside any method record their `|>` sends there, so a `ClassBuilder`
/// block method's reflected source needs it to keep `|>` as written. The
/// convenience entries above pass an empty record.
///
/// `inject_verifier_violation` is the
/// `CodegenOptions::with_injected_verifier_violation` test hook.
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher, clippy::too_many_arguments)]
pub fn generate_repl_expressions_surfacing_verifier(
    expressions: &[Expression],
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: Option<&ClassHierarchy>,
    inject_verifier_violation: bool,
) -> Result<(String, Vec<Diagnostic>)> {
    generate_repl_expressions_impl(
        expressions,
        pipeline_sends,
        literal_comments,
        module_name,
        class_module_index,
        hierarchy,
        inject_verifier_violation,
    )
    .map(GeneratedModule::into_code_and_verifier_diagnostics)
}

/// Generates Core Erlang for trace mode eval.
///
/// Generates a single `eval/1` module that returns
/// `{[{<<"source0">>, Value0}, ...], FinalState}` instead of `{Result, FinalState}`,
/// giving the Erlang runtime a value for every top-level statement in one call.
/// Source texts are extracted from the input using expression spans.
///
/// Intended for the `eval` MCP tool's `trace: true` mode.
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher)]
pub fn generate_repl_expressions_traced(
    expressions: &[Expression],
    source: &str,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
) -> Result<String> {
    generate_repl_expressions_traced_impl(
        expressions,
        &PipelineSends::default(),
        &LiteralComments::default(),
        source,
        module_name,
        class_module_index,
        None,
        false,
    )
    .map(|m| m.code)
}

/// Like [`generate_repl_expressions_traced`] but also computes direct-call
/// eligibility from `hierarchy` (ADR 0129 §2, Phase 0a).
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher)]
pub fn generate_repl_expressions_traced_with_hierarchy(
    expressions: &[Expression],
    source: &str,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: &ClassHierarchy,
) -> Result<String> {
    generate_repl_expressions_traced_impl(
        expressions,
        &PipelineSends::default(),
        &LiteralComments::default(),
        source,
        module_name,
        class_module_index,
        Some(hierarchy),
        false,
    )
    .map(|m| m.code)
}

/// Trace-mode counterpart of [`generate_repl_expressions_surfacing_verifier`].
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
#[allow(clippy::implicit_hasher, clippy::too_many_arguments)]
pub fn generate_repl_expressions_traced_surfacing_verifier(
    expressions: &[Expression],
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    source: &str,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: Option<&ClassHierarchy>,
    inject_verifier_violation: bool,
) -> Result<(String, Vec<Diagnostic>)> {
    generate_repl_expressions_traced_impl(
        expressions,
        pipeline_sends,
        literal_comments,
        source,
        module_name,
        class_module_index,
        hierarchy,
        inject_verifier_violation,
    )
    .map(GeneratedModule::into_code_and_verifier_diagnostics)
}

#[allow(clippy::implicit_hasher, clippy::too_many_arguments)]
fn generate_repl_expressions_traced_impl(
    expressions: &[Expression],
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    source: &str,
    module_name: &str,
    class_module_index: std::collections::HashMap<String, String>,
    hierarchy: Option<&ClassHierarchy>,
    inject_verifier_violation: bool,
) -> Result<GeneratedModule> {
    if expressions.is_empty() {
        return Err(CodeGenError::UnsupportedFeature {
            feature: "empty expression list".to_string(),
            span: None,
        });
    }
    let source_texts: Vec<String> = expressions
        .iter()
        .map(|expr| {
            let span = expr.span();
            let start = span.start() as usize;
            let end = span.end() as usize;
            source.get(start..end).unwrap_or("").trim().to_string()
        })
        .collect();

    let (expressions, peeled_parens) = peeled(expressions);
    let mut generator = new_eval_generator(
        module_name,
        peeled_parens,
        pipeline_sends,
        literal_comments,
        Some((class_module_index, hierarchy)),
    );
    let mut assembler = ReplAssembler::new(&mut generator);
    let doc = assembler.generate_repl_module_multi_traced(&expressions, &source_texts)?;
    let code = doc.to_pretty_string();
    generator.inject_synthetic_verifier_violation(inject_verifier_violation, expressions[0].span());
    Ok(GeneratedModule {
        code,
        warnings: generator.take_codegen_warnings(),
    })
}

/// Generates Core Erlang for a test expression.
///
/// Equivalent to [`generate_repl_expression`] for a bare generator, kept as the
/// entry point for compiled tests.
/// Used by `beamtalk test-stdlib` (ADR 0014 Phase 1).
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
pub fn generate_test_expression(expression: &Expression, module_name: &str) -> Result<String> {
    generate_test_expression_surfacing_verifier(
        expression,
        &PipelineSends::default(),
        &LiteralComments::default(),
        module_name,
    )
    .map(|(code, _)| code)
}

/// Like [`generate_test_expression`] but also returns the `ThreadedIr`
/// verifier diagnostics (ADR 0111 Addendum 17, BT-3778) and any opt-in
/// codegen report hints (BT-4292), filtered by
/// [`GeneratedModule::into_code_and_verifier_diagnostics`].
///
/// `literal_comments` is the module's collection-literal comment record
/// (BT-3983, `Module::literal_comments`), passed like `pipeline_sends` so a
/// `ClassBuilder` block method's reflected source keeps those comments
/// (BT-4708).
///
/// `pipeline_sends` is the `|>` record (ADR 0145) of the module the
/// expression was parsed from, so a `ClassBuilder` block method's reflected
/// source keeps `|>` as written.
///
/// # Errors
///
/// Returns [`CodeGenError`] if code generation fails.
pub fn generate_test_expression_surfacing_verifier(
    expression: &Expression,
    pipeline_sends: &PipelineSends,
    literal_comments: &LiteralComments,
    module_name: &str,
) -> Result<(String, Vec<Diagnostic>)> {
    let (expression, peeled_parens) = peeled(std::slice::from_ref(expression));
    let mut generator = new_eval_generator(
        module_name,
        peeled_parens,
        pipeline_sends,
        literal_comments,
        None,
    );
    let mut assembler = ReplAssembler::new(&mut generator);
    let doc = assembler.generate_test_module(&expression[0])?;
    let code = doc.to_pretty_string();
    Ok(GeneratedModule {
        code,
        warnings: generator.take_codegen_warnings(),
    }
    .into_code_and_verifier_diagnostics())
}

// ── REPL Assembly ───────────────────────────────────────────────────────

/// Assembles REPL evaluation modules around a core codegen generator.
///
/// This struct owns the REPL-specific assembly concerns (module structure,
/// binding threading, trace wrapping) and delegates expression compilation
/// to the wrapped [`CoreErlangGenerator`].
pub(crate) struct ReplAssembler<'a> {
    generator: &'a mut CoreErlangGenerator,
    /// BT-4288 / BT-4312: the eval's non-local-return boundary, while an
    /// input that holds a `^` run in place (other than its whole last
    /// statement) is assembled: its token and, in
    /// trace mode, the input's source text.
    eval_boundary: Option<(String, Option<String>)>,
}

impl<'a> ReplAssembler<'a> {
    /// Creates a new REPL assembler wrapping the given generator.
    pub(crate) fn new(generator: &'a mut CoreErlangGenerator) -> Self {
        Self {
            generator,
            eval_boundary: None,
        }
    }

    /// Runs `assemble` for the REPL input `expressions` inside the eval's
    /// non-local-return boundary (BT-4288, `repl_nlr`): opened before any of
    /// the input is compiled, so a `^` run in place throws to it,
    /// and closed on every path. `trace_source` is the input's source text in
    /// trace mode.
    fn with_eval_boundary(
        &mut self,
        expressions: &[Expression],
        trace_source: Option<String>,
        assemble: impl FnOnce(&mut Self) -> Result<Document<'static>>,
    ) -> Result<Document<'static>> {
        let token = self.generator.enter_repl_eval_boundary(expressions);
        self.eval_boundary = token.map(|token| (token, trace_source));
        let result = assemble(self);
        self.eval_boundary = None;
        self.generator.exit_repl_eval_boundary();
        result
    }

    /// Wraps an `eval/1` body (everything after `let State = Bindings in`)
    /// in the shared module skeleton, which also exports and defines
    /// `module_info/0,1` (BT-4067). Inside an eval boundary (BT-4288) the
    /// body is wrapped in its catch first.
    fn eval_module(&mut self, eval_body: Document<'static>) -> Document<'static> {
        let eval_body = match self.eval_boundary.clone() {
            Some((token, trace_source)) => {
                self.generator
                    .wrap_repl_eval_body(eval_body, &token, trace_source.as_deref())
            }
            None => eval_body,
        };
        core_module(
            self.generator.module_name.clone(),
            leaf::fname("eval", 1),
            Document::Nil,
            docvec![
                "\n",
                "'eval'/1 = fun (Bindings) ->\n",
                "    let State = Bindings in\n",
                eval_body,
            ],
        )
    }

    /// BT-3910 (ADR 0131 §1): marks the value-position local assignments of the
    /// input `expressions` as producers, by the one rule
    /// (`value_position_assignment_spans`).
    /// Returns the previous set, for the caller to restore.
    fn set_value_assign_sites(
        &mut self,
        expressions: &[Expression],
    ) -> std::collections::HashSet<beamtalk_core::source_analysis::Span> {
        self.generator.set_value_assign_sites(
            beamtalk_core::semantic_analysis::block_facts::value_position_assignment_spans(
                expressions,
                None,
            ),
        )
    }

    /// Compiles `target`, an expression of the REPL input statement `stmt`
    /// (the statement itself, or an assignment's value), returning the
    /// producer prelude to emit before `let Result = <value> in` (ADR 0131
    /// Phase 2d, BT-3795: a loop or fold at an operand site of `stmt` is a
    /// local-threading producer), the value, and whether the value is itself
    /// a `{Value, Bindings}` tuple. A statement with no producer compiles
    /// exactly as before, with `Document::Nil` for a prelude.
    fn repl_expression_doc(
        &mut self,
        stmt: &Expression,
        target: &Expression,
    ) -> Result<(Document<'static>, Document<'static>, bool)> {
        self.repl_expression_parts(stmt, target)
            .map(|(prelude, value, mutated, _)| (prelude, value, mutated))
    }

    /// [`Self::repl_expression_doc`] plus whether a producer lowered `target`
    /// (so the prelude may have stepped `State`), as the last element.
    fn repl_expression_parts(
        &mut self,
        stmt: &Expression,
        target: &Expression,
    ) -> Result<(Document<'static>, Document<'static>, bool, bool)> {
        let target = self.generator.repl_answered_expr(target);
        if let Some(producer) = self.generator.repl_statement_with_producers(stmt, target)? {
            return Ok((
                docvec!["    ", producer.prelude, "\n"],
                producer.value,
                producer.mutated,
                true,
            ));
        }
        let (doc, mutated) = self
            .generator
            .expression_doc_with_repl_mutation_tracking(target)?;
        Ok((Document::Nil, doc, mutated, false))
    }

    /// [`Self::repl_expression_doc`] for the value of an identifier
    /// assignment `stmt` in a multi-statement input: the prelude, the `State`
    /// variable the binding is `put` into, and the value.
    ///
    /// The one place a multi-statement assignment's value is compiled, for the
    /// eval and trace assemblers alike, with or without a producer. When the
    /// value is itself a `{Value, Bindings}` tuple (a loop or fold that is the
    /// assignment's whole value, BT-3800), it is unpacked here: element 1 is
    /// the value and element 2 the `State` the binding is `put` into, as the
    /// single-statement path does. Otherwise the binding would be the raw
    /// tuple and the construct's writes lost.
    fn repl_assignment_value(
        &mut self,
        stmt: &Expression,
        value: &Expression,
    ) -> Result<(Document<'static>, String, Document<'static>)> {
        let state_before = self.generator.current_state_var();
        let (prelude, value_doc, mutated, has_producer) =
            self.repl_expression_parts(stmt, value)?;
        if !mutated {
            // With a producer, its prelude may have stepped `State` (read
            // after it); with none, it is the version before compiling.
            let state = if has_producer {
                self.generator.current_state_var()
            } else {
                state_before
            };
            return Ok((prelude, state, value_doc));
        }
        let tuple = self.generator.fresh_temp_var("AssignTuple");
        let value_var = self.generator.fresh_temp_var("AssignValue");
        let state = self.generator.next_state_var();
        let prelude = docvec![
            prelude,
            "    let ",
            leaf::var(tuple.clone()),
            " = ",
            value_doc,
            " in let ",
            leaf::var(value_var.clone()),
            " = call 'erlang':'element'(1, ",
            leaf::var(tuple.clone()),
            ") in let ",
            leaf::var(state.clone()),
            " = call 'erlang':'element'(2, ",
            leaf::var(tuple),
            ") in\n",
        ];
        Ok((prelude, state, var(value_var)))
    }

    /// Generates a REPL evaluation module (with workspace bindings).
    ///
    /// Creates a module with a single `eval/1` function that evaluates
    /// an expression with the provided bindings map.
    pub(crate) fn generate_repl_module(
        &mut self,
        expression: &Expression,
    ) -> Result<Document<'static>> {
        // BT-4232: codegen matches send operands without peeling them.
        #[cfg(test)]
        beamtalk_core::ast::normalize::assert_expr_operands_normalised(
            std::slice::from_ref(expression),
            "generate_repl_module",
        );
        let previous_is_repl_mode = self.generator.is_repl_mode();
        let previous_context = self.generator.context;
        self.generator.context = CodeGenContext::Repl;
        self.generator.set_is_repl_mode(true);
        let previous_sites = self.set_value_assign_sites(std::slice::from_ref(expression));

        // Restore generator state unconditionally, then propagate error.
        let result = self.with_eval_boundary(std::slice::from_ref(expression), None, |this| {
            this.generate_eval_module_body(expression)
        });

        self.generator.set_is_repl_mode(previous_is_repl_mode);
        self.generator.context = previous_context;
        self.generator.set_value_assign_sites(previous_sites);
        result
    }

    /// Generates a REPL evaluation module in trace mode.
    ///
    /// Returns `{[{<<"source">>, Value}, ...], FinalState}` instead of `{Result, FinalState}`,
    /// giving the caller a value for every top-level statement.
    /// `source_texts` must have the same length as `expressions`.
    pub(crate) fn generate_repl_module_multi_traced(
        &mut self,
        expressions: &[Expression],
        source_texts: &[String],
    ) -> Result<Document<'static>> {
        // BT-4232: codegen matches send operands without peeling them.
        #[cfg(test)]
        beamtalk_core::ast::normalize::assert_expr_operands_normalised(
            expressions,
            "generate_repl_module_multi_traced",
        );
        let previous_is_repl_mode = self.generator.is_repl_mode();
        let previous_context = self.generator.context;
        self.generator.context = CodeGenContext::Repl;
        self.generator.set_is_repl_mode(true);
        let previous_sites = self.set_value_assign_sites(expressions);

        // Restore generator state unconditionally, then propagate error.
        let result = self.with_eval_boundary(expressions, Some(source_texts.join("\n")), |this| {
            if expressions.len() == 1 {
                this.generate_repl_single_traced(&expressions[0], &source_texts[0])
            } else {
                this.generate_repl_multi_traced_body(expressions, source_texts)
            }
        });

        self.generator.set_is_repl_mode(previous_is_repl_mode);
        self.generator.context = previous_context;
        self.generator.set_value_assign_sites(previous_sites);
        result
    }

    /// Single-expression trace body.
    fn generate_repl_single_traced(
        &mut self,
        expression: &Expression,
        source_text: &str,
    ) -> Result<Document<'static>> {
        self.generator.push_scope();
        self.generator.bind_var("__bindings__", "Bindings");

        // Delegate to inner method so pop_scope() runs unconditionally.
        let result = self.generate_repl_single_traced_inner(expression, source_text);
        self.generator.pop_scope();
        result
    }

    /// Inner implementation for single-expression trace body.
    ///
    /// Separated from [`generate_repl_single_traced`] so that `pop_scope()`
    /// runs unconditionally regardless of whether this returns `Ok` or `Err`.
    fn generate_repl_single_traced_inner(
        &mut self,
        expression: &Expression,
        source_text: &str,
    ) -> Result<Document<'static>> {
        // DestructureAssignment: generate binding chain + state updates, then build module.
        if let Expression::DestructureAssignment { pattern, value, .. } = expression {
            let (binding_docs, rhs_var) =
                self.generate_repl_destructure(expression, pattern, value)?;
            let final_state = self.generator.current_state_var();
            let mut parts: Vec<Document<'static>> = binding_docs;
            parts.push(docvec!["    let Result = ", var(rhs_var), " in\n",]);
            parts.push(docvec![
                "    {[{",
                leaf::expression_binary_lit(source_text),
                ", Result}], ",
                var(final_state),
                "}\n",
            ]);
            return Ok(self.eval_module(Document::Vec(parts)));
        }

        let (prelude, expr_code, repl_mutated) =
            self.repl_expression_doc(expression, expression)?;
        let final_state = self.generator.current_state_var();

        let return_tuple: Document<'static> = if repl_mutated {
            docvec![
                "let _LoopResult = call 'erlang':'element'(1, Result) in \
                 let _LoopState = call 'erlang':'element'(2, Result) in \
                 {[{",
                leaf::expression_binary_lit(source_text),
                ", _LoopResult}], _LoopState}",
            ]
        } else if final_state != "State" {
            docvec![
                "{[{",
                leaf::expression_binary_lit(source_text),
                ", Result}], ",
                leaf::var(final_state),
                "}"
            ]
        } else {
            docvec![
                "{[{",
                leaf::expression_binary_lit(source_text),
                ", Result}], State}"
            ]
        };

        Ok(self.eval_module(docvec![
            prelude,
            "    let Result = ",
            expr_code,
            " in\n",
            "    ",
            return_tuple,
            "\n",
        ]))
    }

    /// Multi-expression trace body.
    fn generate_repl_multi_traced_body(
        &mut self,
        expressions: &[Expression],
        source_texts: &[String],
    ) -> Result<Document<'static>> {
        self.generator.push_scope();
        self.generator.bind_var("__bindings__", "Bindings");

        // Delegate to inner method so pop_scope() runs unconditionally.
        let result = self.generate_repl_multi_traced_body_inner(expressions, source_texts);
        self.generator.pop_scope();
        result
    }

    /// Inner implementation for multi-expression trace body.
    fn generate_repl_multi_traced_body_inner(
        &mut self,
        expressions: &[Expression],
        source_texts: &[String],
    ) -> Result<Document<'static>> {
        let n = expressions.len();
        let mut body_parts: Vec<Document<'static>> = Vec::new();
        let mut step_pairs: Vec<(String, Document<'static>)> = Vec::new();

        for (i, expr) in expressions[..n - 1].iter().enumerate() {
            let result_var = self.generator.fresh_temp_var("R");
            let (part, repl_mutated) = self.generate_repl_intermediate_expr(expr, &result_var)?;
            self.generator.note_repl_assigned_names(expr);
            body_parts.push(part);
            let step_val: Document<'static> = if repl_mutated {
                docvec!["call 'erlang':'element'(1, ", leaf::var(result_var), ")",]
            } else {
                var(result_var)
            };
            step_pairs.push((source_texts[i].clone(), step_val));
        }

        let last_expr = &expressions[n - 1];
        let (pre_bindings, last_val_doc, trace_return) =
            self.generate_trace_last_expr(last_expr, &source_texts[n - 1], step_pairs)?;

        let mut all_parts: Vec<Document<'static>> = body_parts;
        all_parts.extend(pre_bindings);
        all_parts.push(Document::Str("    let Result = "));
        all_parts.push(last_val_doc);
        all_parts.push(Document::Str(" in\n    "));
        all_parts.push(trace_return);
        all_parts.push(Document::Str("\n"));

        Ok(self.eval_module(Document::Vec(all_parts)))
    }

    /// Generates the value doc and trace return expression for the last statement.
    fn generate_trace_last_expr(
        &mut self,
        expr: &Expression,
        source_text: &str,
        prev_steps: Vec<(String, Document<'static>)>,
    ) -> Result<(Vec<Document<'static>>, Document<'static>, Document<'static>)> {
        // DestructureAssignment: generate binding chain + state updates.
        if let Expression::DestructureAssignment { pattern, value, .. } = expr {
            let (binding_docs, rhs_var) = self.generate_repl_destructure(expr, pattern, value)?;
            let final_state = self.generator.current_state_var();
            let mut all_steps = prev_steps;
            all_steps.push((source_text.to_string(), Document::Str("Result")));
            let steps_doc = Self::build_steps_list_doc(all_steps);
            let trace_return = docvec!["{", steps_doc, ", ", var(final_state), "}"];
            return Ok((binding_docs, var(rhs_var), trace_return));
        }

        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::Identifier(id) = target.as_ref()
        {
            let var_name = id.name.to_string();
            let (prelude, current_state, val_doc) = self.repl_assignment_value(expr, value)?;
            let new_state = self.generator.next_state_var();
            let mut all_steps = prev_steps;
            all_steps.push((source_text.to_string(), Document::Str("Result")));
            let steps_doc = Self::build_steps_list_doc(all_steps);
            let trace_return = docvec![
                "let ",
                leaf::var(new_state.clone()),
                " = call 'maps':'put'(",
                leaf::atom(var_name),
                ", Result, ",
                leaf::var(current_state),
                ") in {",
                steps_doc,
                ", ",
                leaf::var(new_state),
                "}",
            ];
            return Ok((vec![prelude], val_doc, trace_return));
        }

        let (prelude, val_doc, repl_mutated) = self.repl_expression_doc(expr, expr)?;
        let final_state = self.generator.current_state_var();

        let mut all_steps = prev_steps;
        let trace_return: Document<'static> = if repl_mutated {
            all_steps.push((source_text.to_string(), Document::Str("_LoopTraceResult")));
            let steps_doc = Self::build_steps_list_doc(all_steps);
            let new_state = self.generator.next_state_var();
            docvec![
                "let _LoopTraceResult = call 'erlang':'element'(1, Result) in \
                 let ",
                leaf::var(new_state.clone()),
                " = call 'erlang':'element'(2, Result) in \
                 {",
                steps_doc,
                ", ",
                leaf::var(new_state),
                "}",
            ]
        } else if final_state != "State" {
            all_steps.push((source_text.to_string(), Document::Str("Result")));
            let steps_doc = Self::build_steps_list_doc(all_steps);
            docvec!["{", steps_doc, ", ", leaf::var(final_state), "}"]
        } else {
            all_steps.push((source_text.to_string(), Document::Str("Result")));
            let steps_doc = Self::build_steps_list_doc(all_steps);
            docvec!["{", steps_doc, ", State}"]
        };

        Ok((vec![prelude], val_doc, trace_return))
    }

    /// Builds a Core Erlang list literal from (`source_text`, `value_doc`) pairs.
    ///
    /// Produces: `[{<<"src0">>, V0} | [{<<"src1">>, V1} | ... | []]]`
    fn build_steps_list_doc(step_pairs: Vec<(String, Document<'static>)>) -> Document<'static> {
        let mut result: Document<'static> = Document::Str("[]");
        for (src, val_doc) in step_pairs.into_iter().rev() {
            result = docvec![
                "[{",
                leaf::expression_binary_lit(&src),
                ", ",
                val_doc,
                "} | ",
                result,
                "]"
            ];
        }
        result
    }

    /// Generates a REPL evaluation module for multiple expressions.
    pub(crate) fn generate_repl_module_multi(
        &mut self,
        expressions: &[Expression],
    ) -> Result<Document<'static>> {
        if expressions.len() == 1 {
            return self.generate_repl_module(&expressions[0]);
        }
        // BT-4232: codegen matches send operands without peeling them.
        #[cfg(test)]
        beamtalk_core::ast::normalize::assert_expr_operands_normalised(
            expressions,
            "generate_repl_module_multi",
        );

        let previous_is_repl_mode = self.generator.is_repl_mode();
        let previous_context = self.generator.context;
        self.generator.context = CodeGenContext::Repl;
        self.generator.set_is_repl_mode(true);
        let previous_sites = self.set_value_assign_sites(expressions);

        // Restore generator state unconditionally, then propagate error.
        let result = self.with_eval_boundary(expressions, None, |this| {
            this.generate_repl_multi_module_body(expressions)
        });

        self.generator.set_is_repl_mode(previous_is_repl_mode);
        self.generator.context = previous_context;
        self.generator.set_value_assign_sites(previous_sites);
        result
    }

    /// Generates a test evaluation module.
    ///
    /// Class references and class-side sends resolve identically in tests and
    /// the REPL (ADR 0129 §10), so this is the same module shape as
    /// [`Self::generate_repl_module`]. Used by `beamtalk test-stdlib` (ADR 0014).
    pub(crate) fn generate_test_module(
        &mut self,
        expression: &Expression,
    ) -> Result<Document<'static>> {
        self.generate_repl_module(expression)
    }

    /// Common eval module body shared by REPL and test codegen.
    fn generate_eval_module_body(&mut self, expression: &Expression) -> Result<Document<'static>> {
        // Register Bindings in scope for variable lookups
        self.generator.push_scope();
        self.generator.bind_var("__bindings__", "Bindings");

        // Delegate to inner method so pop_scope() runs unconditionally.
        let result = self.generate_eval_module_body_inner(expression);
        self.generator.pop_scope();
        result
    }

    /// Inner implementation for eval module body.
    fn generate_eval_module_body_inner(
        &mut self,
        expression: &Expression,
    ) -> Result<Document<'static>> {
        // DestructureAssignment: generate binding chain + state updates, then build module.
        if let Expression::DestructureAssignment { pattern, value, .. } = expression {
            let (binding_docs, rhs_var) =
                self.generate_repl_destructure(expression, pattern, value)?;
            let final_state = self.generator.current_state_var();
            let mut parts: Vec<Document<'static>> = binding_docs;
            parts.push(docvec!["    let Result = ", var(rhs_var), " in\n",]);
            parts.push(docvec!["    {Result, ", var(final_state), "}\n",]);
            return Ok(self.eval_module(Document::Vec(parts)));
        }

        // Capture the expression output (ADR 0018 bridge)
        let (prelude, expr_code, repl_mutated) =
            self.repl_expression_doc(expression, expression)?;

        // Check if state was mutated (must happen after capture)
        let final_state = self.generator.current_state_var();

        let return_tuple: Document<'static> = if repl_mutated {
            // Mutation-threaded control flow returns {Result, State} tuple.
            // Extract display value and updated bindings using element/2.
            // repl_mutated catches mutations inside StateAcc-threaded loops
            // where current_state_var() is restored after the loop.
            Document::Str(
                "let _LoopResult = call 'erlang':'element'(1, Result) in \
                 let _LoopState = call 'erlang':'element'(2, Result) in \
                 {_LoopResult, _LoopState}",
            )
        } else if final_state != "State" {
            // Direct state mutation (field assignment) — Result is the value, use updated state
            docvec!["{Result, ", leaf::var(final_state), "}"]
        } else {
            // No mutation - Result is the value, State is unchanged bindings
            Document::Str("{Result, State}")
        };

        Ok(self.eval_module(docvec![
            prelude,
            "    let Result = ",
            expr_code,
            " in\n",
            "    ",
            return_tuple,
            "\n",
        ]))
    }

    /// Multi-expression eval module body.
    fn generate_repl_multi_module_body(
        &mut self,
        expressions: &[Expression],
    ) -> Result<Document<'static>> {
        self.generator.push_scope();
        self.generator.bind_var("__bindings__", "Bindings");

        // Delegate to inner method so pop_scope() runs unconditionally.
        let result = self.generate_repl_multi_module_body_inner(expressions);
        self.generator.pop_scope();
        result
    }

    /// Inner implementation for multi-expression eval module body.
    fn generate_repl_multi_module_body_inner(
        &mut self,
        expressions: &[Expression],
    ) -> Result<Document<'static>> {
        let n = expressions.len();
        let mut body_parts: Vec<Document<'static>> = Vec::new();

        // Process all but the last expression
        for expr in &expressions[..n - 1] {
            let result_var = self.generator.fresh_temp_var("R");
            let (part, _repl_mutated) = self.generate_repl_intermediate_expr(expr, &result_var)?;
            self.generator.note_repl_assigned_names(expr);
            body_parts.push(part);
        }

        let last_expr = &expressions[n - 1];
        let (pre_bindings, last_val_doc, return_tuple) = self.generate_repl_last_expr(last_expr)?;

        let mut all_parts: Vec<Document<'static>> = body_parts;
        all_parts.extend(pre_bindings);
        all_parts.push(Document::Str("    let Result = "));
        all_parts.push(last_val_doc);
        all_parts.push(Document::Str(" in\n    "));
        all_parts.push(return_tuple);
        all_parts.push(Document::Str("\n"));

        Ok(self.eval_module(Document::Vec(all_parts)))
    }

    /// Generates code for a non-last expression in a multi-statement REPL sequence.
    ///
    /// Returns `(doc, repl_mutated)` where `repl_mutated` indicates whether the
    /// expression was mutation-threaded (returned `{Result, StateAcc}`).
    fn generate_repl_intermediate_expr(
        &mut self,
        expr: &Expression,
        result_var: &str,
    ) -> Result<(Document<'static>, bool)> {
        if let Expression::DestructureAssignment { pattern, value, .. } = expr {
            let (binding_docs, rhs_var) = self.generate_repl_destructure(expr, pattern, value)?;
            let mut result: Vec<Document<'static>> = binding_docs;
            result.push(docvec![
                "    let ",
                leaf::var(result_var.to_string()),
                " = ",
                var(rhs_var),
                " in\n",
            ]);
            return Ok((Document::Vec(result), false));
        }

        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::Identifier(id) = target.as_ref()
        {
            let var_name = id.name.to_string();
            let (prelude, current_state, val_doc) = self.repl_assignment_value(expr, value)?;
            let new_state = self.generator.next_state_var();
            return Ok((
                docvec![
                    prelude,
                    "    let ",
                    leaf::var(result_var.to_string()),
                    " = ",
                    val_doc,
                    " in let ",
                    leaf::var(new_state),
                    " = call 'maps':'put'(",
                    leaf::atom(var_name),
                    ", ",
                    leaf::var(result_var.to_string()),
                    ", ",
                    leaf::var(current_state),
                    ") in\n",
                ],
                false,
            ));
        }
        // Non-assignment: evaluate for side effects, discard value.
        let (prelude, expr_doc, repl_mutated) = self.repl_expression_doc(expr, expr)?;
        if repl_mutated {
            // Loop with mutations returns {Result, StateAcc} — extract StateAcc and
            // thread it forward so subsequent expressions see the updated bindings.
            let new_state = self.generator.next_state_var();
            Ok((
                docvec![
                    prelude,
                    "    let ",
                    leaf::var(result_var.to_string()),
                    " = ",
                    expr_doc,
                    " in let ",
                    leaf::var(new_state),
                    " = call 'erlang':'element'(2, ",
                    leaf::var(result_var.to_string()),
                    ") in\n",
                ],
                true,
            ))
        } else {
            Ok((
                docvec![
                    prelude,
                    "    let ",
                    leaf::var(result_var.to_string()),
                    " = ",
                    expr_doc,
                    " in\n",
                ],
                false,
            ))
        }
    }

    /// Generates the value and return tuple for the last expression in a
    /// multi-statement REPL sequence.
    ///
    /// Returns `(pre_binding_docs, val_doc, return_tuple)`.
    fn generate_repl_last_expr(
        &mut self,
        expr: &Expression,
    ) -> Result<(Vec<Document<'static>>, Document<'static>, Document<'static>)> {
        if let Expression::DestructureAssignment { pattern, value, .. } = expr {
            let (binding_docs, rhs_var) = self.generate_repl_destructure(expr, pattern, value)?;
            let final_state = self.generator.current_state_var();
            let return_tuple = docvec!["{Result, ", var(final_state), "}"];
            return Ok((binding_docs, var(rhs_var), return_tuple));
        }

        if let Expression::Assignment { target, value, .. } = expr
            && let Expression::Identifier(id) = target.as_ref()
        {
            let var_name = id.name.to_string();
            let (prelude, current_state, val_doc) = self.repl_assignment_value(expr, value)?;
            let new_state = self.generator.next_state_var();
            let return_tuple = docvec![
                "let ",
                leaf::var(new_state.clone()),
                " = call 'maps':'put'(",
                leaf::atom(var_name),
                ", Result, ",
                leaf::var(current_state),
                ") in {Result, ",
                leaf::var(new_state),
                "}",
            ];
            return Ok((vec![prelude], val_doc, return_tuple));
        }
        // Non-assignment: same logic as single-expression path
        let (prelude, val_doc, repl_mutated) = self.repl_expression_doc(expr, expr)?;
        let final_state = self.generator.current_state_var();
        let return_tuple: Document<'static> = if repl_mutated {
            Document::Str(
                "let _LoopResult = call 'erlang':'element'(1, Result) in \
                 let _LoopState = call 'erlang':'element'(2, Result) in \
                 {_LoopResult, _LoopState}",
            )
        } else if final_state != "State" {
            docvec!["{Result, ", leaf::var(final_state), "}"]
        } else {
            Document::Str("{Result, State}")
        };
        Ok((vec![prelude], val_doc, return_tuple))
    }

    /// Generates REPL state-threading let-bindings for a destructuring assignment.
    ///
    /// Returns `(binding_docs, rhs_var)` where:
    /// - `binding_docs` is the flat chain of let-bindings for the RHS eval, optional
    ///   mutation unwrap, element extractions, and state updates
    /// - `rhs_var` is the temp variable holding the plain RHS value (used as display result)
    fn generate_repl_destructure(
        &mut self,
        stmt: &Expression,
        pattern: &Pattern,
        value: &Expression,
    ) -> Result<(Vec<Document<'static>>, String)> {
        let mut docs: Vec<Document<'static>> = Vec::new();

        // Pre-evaluate the RHS with mutation tracking so we can detect and unwrap
        // mutation-threaded results ({Result, StateAcc}) before extraction.
        let raw_var = self.generator.fresh_temp_var("Rhs");
        // BT-7135: a producer in the RHS (`{a, b} := {1, (x := 2)}`) puts its
        // bindings in its prelude, like any other statement's.
        let (prelude, val_doc, repl_mutated) = self.repl_expression_doc(stmt, value)?;
        docs.push(docvec![
            prelude,
            "    let ",
            var(raw_var.clone()),
            " = ",
            val_doc,
            " in\n",
        ]);

        // If the RHS was a mutation-threaded expression (e.g. a loop), it returned
        // {Result, StateAcc}. Hoist the unwrapped value and advance REPL state.
        let rhs_var = if repl_mutated {
            let value_var = self.generator.fresh_temp_var("RhsVal");
            let new_state = self.generator.next_state_var();
            docs.push(docvec![
                "    let ",
                var(value_var.clone()),
                " = call 'erlang':'element'(1, ",
                var(raw_var.clone()),
                ") in\n",
            ]);
            docs.push(docvec![
                "    let ",
                var(new_state),
                " = call 'erlang':'element'(2, ",
                var(raw_var),
                ") in\n",
            ]);
            value_var
        } else {
            raw_var
        };

        // Generate element extractions using the (possibly unwrapped) RHS value.
        // Wrap in push_scope/pop_scope so that the `bind_var` calls inside
        // `generate_pattern_extractions_from_var` don't leak into the persistent
        // REPL scope — otherwise later `lookup_var` would find the stale
        // destructured binding instead of reading from the REPL state map.
        self.generator.push_scope();
        let result = self
            .generator
            .generate_pattern_extractions_from_var(pattern, &rhs_var, "    let ", " in\n");
        self.generator.pop_scope();
        let (extraction_docs, bound_pairs) = result?;
        docs.extend(extraction_docs);

        // Persist each bound variable to the REPL State map.
        for (name, core_var) in bound_pairs {
            let current_state = self.generator.current_state_var();
            let new_state = self.generator.next_state_var();
            docs.push(docvec![
                "    let ",
                var(new_state),
                " = call 'maps':'put'(",
                atom(name),
                ", ",
                var(core_var),
                ", ",
                var(current_state),
                ") in\n",
            ]);
        }

        Ok((docs, rhs_var))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_codegen::core_erlang::CodeGenError;
    use beamtalk_core::ast::{Expression, Identifier, Literal};

    use ecow::EcoString;
    use std::collections::HashMap;

    // ── Helpers ────────────────────────────────────────────────────────

    // Dummy one-byte span for test AST nodes.
    use beamtalk_core::test_helpers::test_support::unit_span as span;

    /// Creates an integer literal expression.
    fn int_expr(value: i64) -> Expression {
        Expression::Literal(Literal::Integer(value), span())
    }

    /// Creates a string literal expression.
    fn str_expr(value: &str) -> Expression {
        Expression::Literal(Literal::String(EcoString::from(value)), span())
    }

    /// Creates a symbol literal expression.
    fn sym_expr(value: &str) -> Expression {
        Expression::Literal(Literal::Symbol(EcoString::from(value)), span())
    }

    /// Creates a float literal expression.
    fn float_expr(value: f64) -> Expression {
        Expression::Literal(Literal::Float(value), span())
    }

    /// Creates an identifier expression.
    fn ident_expr(name: &str) -> Expression {
        Expression::Identifier(Identifier::new(name, span()))
    }

    /// Creates a simple assignment expression (x := value).
    fn assign_expr(name: &str, value: Expression) -> Expression {
        Expression::Assignment {
            target: Box::new(ident_expr(name)),
            value: Box::new(value),
            type_annotation: None,
            span: span(),
        }
    }

    /// Creates a unary message send expression (receiver selector).
    fn unary_send(receiver: Expression, selector: &str) -> Expression {
        use beamtalk_core::ast::MessageSelector;
        Expression::MessageSend {
            receiver: Box::new(receiver),
            selector: MessageSelector::Unary(EcoString::from(selector)),
            arguments: vec![],
            is_cast: false,
            span: span(),
        }
    }

    // ── generate_repl_expression: single expression ───────────────────

    #[test]
    fn repl_integer_literal() {
        let result = generate_repl_expression(&int_expr(42), "repl_test_1").unwrap();
        assert!(
            result.contains("module 'repl_test_1'"),
            "missing module name"
        );
        assert!(
            result.contains("['eval'/1, 'module_info'/0, 'module_info'/1]"),
            "missing eval/1 export"
        );
        assert!(result.contains("fun (Bindings)"), "missing Bindings param");
        assert!(result.contains("42"), "missing integer value");
        assert!(result.contains("{Result, State}"), "missing return tuple");
    }

    #[test]
    fn repl_string_literal() {
        let result = generate_repl_expression(&str_expr("hello"), "repl_test_2").unwrap();
        assert!(result.contains("module 'repl_test_2'"));
        // String literals compile to Core Erlang binary byte sequences.
        // "hello" = bytes 104, 101, 108, 108, 111
        assert!(
            result.contains("#<104>"),
            "should contain binary encoding of string"
        );
    }

    #[test]
    fn repl_symbol_literal() {
        let result = generate_repl_expression(&sym_expr("ok"), "repl_test_3").unwrap();
        assert!(result.contains("module 'repl_test_3'"));
        assert!(result.contains("'ok'"), "symbol should compile to atom");
    }

    #[test]
    fn repl_float_literal() {
        let result = generate_repl_expression(&float_expr(1.5), "repl_test_4").unwrap();
        assert!(result.contains("module 'repl_test_4'"));
        assert!(result.contains("1.5"), "missing float value");
    }

    #[test]
    fn repl_self_miss_raises_undefined_variable_not_resolve_name() {
        // A top-level `self` resolves from the bindings map, but on a
        // miss it must raise `undefined_variable` directly — never route through
        // `resolve_name`, whose `bind:as:` tier would let a user binding named
        // `self` silently shadow the reserved word.
        let result = generate_repl_expression(&ident_expr("self"), "repl_self_test").unwrap();
        assert!(
            result.contains("'maps':'find'('self'"),
            "self should be resolved from the bindings map"
        );
        assert!(
            result.contains("'raise_undefined_variable'('self')"),
            "a self miss should raise undefined_variable directly"
        );
        assert!(
            !result.contains("'resolve_name'"),
            "self must not fall through to resolve_name (bind:as: shadow)"
        );
    }

    #[test]
    fn repl_module_structure() {
        let result = generate_repl_expression(&int_expr(1), "repl_mod_struct").unwrap();
        // Verify the essential Core Erlang module structure
        assert!(
            result
                .contains("module 'repl_mod_struct' ['eval'/1, 'module_info'/0, 'module_info'/1]")
        );
        assert!(result.contains("attributes []"));
        assert!(result.contains("'eval'/1 = fun (Bindings)"));
        assert!(result.contains("let State = Bindings"));
        assert!(result.contains("let Result ="));
        assert!(result.contains("end"));
    }

    #[test]
    fn repl_single_assignment_updates_state() {
        // Single assignment goes through generate_eval_module_body_inner
        let expr = assign_expr("x", int_expr(42));
        let result = generate_repl_expression(&expr, "repl_assign_single").unwrap();
        assert!(result.contains("module 'repl_assign_single'"));
        // Single assignment in REPL mode compiles the value expression and
        // updates state -- the exact mechanism depends on the codegen path,
        // but the output must contain the variable name and value.
        assert!(result.contains("42"), "should contain the assigned value");
    }

    #[test]
    fn repl_multi_assignment_threads_state() {
        // Multi-expression path threads state between assignments via maps:put
        let exprs = vec![assign_expr("x", int_expr(42)), ident_expr("x")];
        let result = generate_repl_expressions(&exprs, "repl_assign_multi").unwrap();
        assert!(
            result.contains("maps':'put'"),
            "assignment should use maps:put for state threading: {result}"
        );
        assert!(
            result.contains("'x'"),
            "should store variable name as atom key"
        );
    }

    // ── generate_repl_expressions: multi-expression ───────────────────

    #[test]
    fn repl_multi_non_assignment_intermediate() {
        // Non-assignment intermediate expression (side-effect only, value discarded)
        let exprs = vec![int_expr(1), int_expr(2)];
        let result = generate_repl_expressions(&exprs, "repl_multi_side").unwrap();
        assert!(result.contains("module 'repl_multi_side'"));
        // Both values should appear in the generated code
        assert!(result.contains('1'), "should contain first expression");
        assert!(result.contains('2'), "should contain second expression");
    }

    #[test]
    fn repl_multi_expressions_single_delegates() {
        // With a single expression, generate_repl_expressions should delegate
        // to the single-expression path and produce identical output.
        let single = generate_repl_expression(&int_expr(99), "repl_delegate").unwrap();
        let multi = generate_repl_expressions(&[int_expr(99)], "repl_delegate").unwrap();
        assert_eq!(
            single, multi,
            "single expression should delegate to same path"
        );
    }

    #[test]
    fn repl_multi_three_assignments() {
        let exprs = vec![
            assign_expr("a", int_expr(1)),
            assign_expr("b", int_expr(2)),
            assign_expr("c", int_expr(3)),
        ];
        let result = generate_repl_expressions(&exprs, "repl_multi_3").unwrap();
        assert!(result.contains("'a'"), "should bind variable a");
        assert!(result.contains("'b'"), "should bind variable b");
        assert!(result.contains("'c'"), "should bind variable c");
    }

    // ── generate_repl_expressions: empty input ────────────────────────

    #[test]
    fn repl_empty_expressions_returns_error() {
        let result = generate_repl_expressions(&[], "repl_empty");
        assert!(result.is_err(), "empty expressions should return error");
        match result.unwrap_err() {
            CodeGenError::UnsupportedFeature { feature, .. } => {
                assert!(
                    feature.contains("empty"),
                    "error should mention empty: {feature}"
                );
            }
            other => panic!("expected UnsupportedFeature, got: {other}"),
        }
    }

    // ── generate_repl_expressions_with_index ──────────────────────────

    /// BT-4059: every REPL entry compiles the peeled tree, so a redundant
    /// operand paren — around a block argument to an inlined construct, a
    /// receiver, an argument — generates exactly the unparenthesised code.
    #[test]
    fn repl_entries_compile_redundant_operand_parens_like_bare_ones() {
        let parse_exprs = |src: &str| -> Vec<Expression> {
            let (module, _) = beamtalk_core::source_analysis::parse(
                beamtalk_core::source_analysis::lex_with_eof(src),
            );
            module
                .expressions
                .into_iter()
                .map(|s| s.expression)
                .collect()
        };
        let wrapped = parse_exprs("t := 0\n#(1, 2) do: ([:k | t := t + (k)])\n(t) + (1)");
        let bare = parse_exprs("t := 0\n#(1, 2) do: [:k | t := t + k]\nt + 1");
        assert_eq!(
            generate_repl_expressions(&wrapped, "repl_paren").unwrap(),
            generate_repl_expressions(&bare, "repl_paren").unwrap()
        );
        let wrapped = parse_exprs("(3) max: ((4))");
        let bare = parse_exprs("3 max: 4");
        assert_eq!(
            generate_repl_expression(&wrapped[0], "repl_paren1").unwrap(),
            generate_repl_expression(&bare[0], "repl_paren1").unwrap()
        );
        assert_eq!(
            generate_test_expression(&wrapped[0], "test_paren").unwrap(),
            generate_test_expression(&bare[0], "test_paren").unwrap()
        );
        // Trace mode echoes each statement's own source text (a binary), so
        // only the code around it is compared.
        let without_binaries = |code: String| -> Vec<String> {
            code.lines()
                .filter(|line| !line.contains("#{"))
                .map(str::to_string)
                .collect()
        };
        let src = "t := 0\n#(1, 2) do: ([:k | t := t + (k)])\n(t) + (1)";
        let bare_src = "t := 0\n#(1, 2) do: [:k | t := t + k]\nt + 1";
        assert_eq!(
            without_binaries(
                generate_repl_expressions_traced(
                    &parse_exprs(src),
                    src,
                    "repl_trace",
                    HashMap::new()
                )
                .unwrap()
            ),
            without_binaries(
                generate_repl_expressions_traced(
                    &parse_exprs(bare_src),
                    bare_src,
                    "repl_trace",
                    HashMap::new()
                )
                .unwrap()
            )
        );
    }

    #[test]
    fn repl_with_empty_class_index() {
        let result =
            generate_repl_expressions_with_index(&[int_expr(42)], "repl_idx_empty", HashMap::new())
                .unwrap();
        assert!(result.contains("module 'repl_idx_empty'"));
        assert!(result.contains("42"));
    }

    #[test]
    fn repl_with_class_index_produces_valid_module() {
        let mut index = HashMap::new();
        index.insert("Counter".to_string(), "bt@app@counter".to_string());
        let result =
            generate_repl_expressions_with_index(&[int_expr(1)], "repl_idx_class", index).unwrap();
        // Should still produce a valid module — the class index only affects
        // class reference resolution, not literal expressions.
        assert!(result.contains("module 'repl_idx_class'"));
    }

    // ── generate_test_expression ──────────────────────────────────────

    #[test]
    fn test_expression_integer() {
        let result = generate_test_expression(&int_expr(7), "test_mod_1").unwrap();
        assert!(result.contains("module 'test_mod_1'"));
        assert!(result.contains('7'));
    }

    #[test]
    fn test_expression_no_workspace_bindings_in_return() {
        // Test mode still returns a {Result, State} tuple.
        let result = generate_test_expression(&int_expr(42), "test_mod_2").unwrap();
        assert!(
            result.contains("{Result, State}"),
            "should return result tuple"
        );
    }

    #[test]
    fn test_expression_module_structure() {
        let result = generate_test_expression(&str_expr("test"), "test_struct").unwrap();
        assert!(
            result.contains("module 'test_struct' ['eval'/1, 'module_info'/0, 'module_info'/1]")
        );
        assert!(result.contains("attributes []"));
        assert!(result.contains("'eval'/1 = fun (Bindings)"));
        assert!(result.contains("let State = Bindings"));
    }

    // ── generate_repl_expressions_traced ──────────────────────────────

    #[test]
    fn traced_single_expression() {
        let source = "42";
        let result = generate_repl_expressions_traced(
            &[int_expr(42)],
            source,
            "repl_trace_1",
            HashMap::new(),
        )
        .unwrap();
        assert!(result.contains("module 'repl_trace_1'"));
        // Trace mode wraps results in [{<<"source">>, Value}] list
        assert!(
            result.contains("42"),
            "should contain the source text as binary"
        );
    }

    #[test]
    fn traced_empty_returns_error() {
        let result = generate_repl_expressions_traced(&[], "", "repl_trace_empty", HashMap::new());
        assert!(result.is_err(), "empty traced expressions should error");
    }

    #[test]
    fn traced_multi_expressions() {
        let source = "x := 1\nx";
        let exprs = vec![assign_expr("x", int_expr(1)), ident_expr("x")];
        let result =
            generate_repl_expressions_traced(&exprs, source, "repl_trace_multi", HashMap::new())
                .unwrap();
        assert!(result.contains("module 'repl_trace_multi'"));
    }

    #[test]
    fn traced_assignment_includes_source_binary() {
        let source = "x := 42";
        let expr = assign_expr("x", int_expr(42));
        let result =
            generate_repl_expressions_traced(&[expr], source, "repl_trace_assign", HashMap::new())
                .unwrap();
        // Trace mode embeds source text as a Core Erlang binary literal.
        // "x := 42" starts with byte 120 ('x')
        assert!(
            result.contains("#<120>"),
            "trace output should contain source text as binary: {result}"
        );
    }

    // ── Message send expressions ──────────────────────────────────────

    #[test]
    fn repl_unary_message_send() {
        // A simple unary message like `42 asString`
        let expr = unary_send(int_expr(42), "asString");
        let result = generate_repl_expression(&expr, "repl_msg_send").unwrap();
        assert!(result.contains("module 'repl_msg_send'"));
        // The codegen should contain a dispatch/function call for the message
        assert!(result.contains("42"), "should contain the receiver literal");
    }

    // ── Module name variations ────────────────────────────────────────

    #[test]
    fn module_name_preserved_exactly() {
        let result = generate_repl_expression(&int_expr(1), "my_custom_module_42").unwrap();
        assert!(result.contains("module 'my_custom_module_42'"));
    }

    #[test]
    fn module_name_with_special_chars() {
        let result = generate_repl_expression(&int_expr(1), "repl_eval_999").unwrap();
        assert!(result.contains("module 'repl_eval_999'"));
    }

    // ── generate_repl_expressions_traced_with_hierarchy ───────────────

    #[test]
    fn traced_with_hierarchy_integer() {
        use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
        let hierarchy = ClassHierarchy::default();
        let result = generate_repl_expressions_traced_with_hierarchy(
            &[int_expr(42)],
            "42",
            "repl_trace_hier_1",
            HashMap::new(),
            &hierarchy,
        )
        .unwrap();
        assert!(
            result.contains("module 'repl_trace_hier_1'"),
            "missing module name"
        );
        assert!(result.contains("42"), "should contain the integer value");
    }

    #[test]
    fn traced_with_hierarchy_multi_assignment() {
        // Multi-expression traced with hierarchy: exercises generate_repl_expressions_traced_with_hierarchy
        // via the multi-expression code path so maps:put state threading is visible.
        use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
        let hierarchy = ClassHierarchy::default();
        let source = "1\nx := 42";
        let result = generate_repl_expressions_traced_with_hierarchy(
            &[int_expr(1), assign_expr("x", int_expr(42))],
            source,
            "repl_trace_hier_assign",
            HashMap::new(),
            &hierarchy,
        )
        .unwrap();
        assert!(result.contains("module 'repl_trace_hier_assign'"));
        assert!(
            result.contains("maps':'put'"),
            "should thread state via maps:put: {result}"
        );
        assert!(result.contains("'x'"), "variable key present");
    }

    // ── Traced single-expr DestructureAssignment path ─────────────────
    // (generate_repl_single_traced_inner lines 434-456)

    fn destructure_assign_expr(vars: &[&str], value: Expression) -> Expression {
        let patterns: Vec<Pattern> = vars
            .iter()
            .map(|name| Pattern::Variable(Identifier::new(*name, span())))
            .collect();
        Expression::DestructureAssignment {
            pattern: Pattern::Tuple {
                elements: patterns,
                span: span(),
            },
            value: Box::new(value),
            span: span(),
        }
    }

    #[test]
    fn traced_single_destructure_assignment() {
        // DestructureAssignment as the sole expression in traced mode.
        // Exercises the early-return branch in generate_repl_single_traced_inner.
        let expr = destructure_assign_expr(&["a", "b"], int_expr(99));
        let result = generate_repl_expressions_traced(
            &[expr],
            "99",
            "repl_trace_destr_single",
            HashMap::new(),
        )
        .unwrap();
        assert!(result.contains("module 'repl_trace_destr_single'"));
        // The result should contain a trace list with the source text as binary.
        assert!(
            result.contains("[{"),
            "should produce a trace list: {result}"
        );
    }

    // ── Traced multi-expr: Assignment as last expression ──────────────
    // (generate_trace_last_expr Assignment branch, lines 581-605)

    #[test]
    fn traced_multi_assignment_last() {
        // Assignment as the LAST expression in multi-expr trace mode.
        // Exercises the Assignment early-return branch in generate_trace_last_expr.
        let exprs = vec![int_expr(1), assign_expr("x", int_expr(42))];
        let source = "1\nx := 42";
        let result = generate_repl_expressions_traced(
            &exprs,
            source,
            "repl_trace_assign_last",
            HashMap::new(),
        )
        .unwrap();
        assert!(result.contains("module 'repl_trace_assign_last'"));
        assert!(
            result.contains("maps':'put'"),
            "last assignment should store into state: {result}"
        );
        assert!(
            result.contains("'x'"),
            "should bind variable name as atom key"
        );
    }

    #[test]
    fn traced_multi_assignment_last_threads_state() {
        // When assignment is last, the trace return should reference the updated state.
        let exprs = vec![int_expr(5), assign_expr("result_var", int_expr(99))];
        let source = "5\nresult_var := 99";
        let result = generate_repl_expressions_traced(
            &exprs,
            source,
            "repl_trace_assign_state",
            HashMap::new(),
        )
        .unwrap();
        // The state variable should be threaded in the final return tuple.
        assert!(
            result.contains("maps':'put'"),
            "state update via maps:put: {result}"
        );
        assert!(result.contains("'result_var'"), "variable key present");
    }

    // ── Traced multi-expr: DestructureAssignment as last expression ───
    // (generate_trace_last_expr DestructureAssignment branch, lines 571-578)

    #[test]
    fn traced_multi_destructure_last() {
        // DestructureAssignment as the LAST expression in multi-expr trace mode.
        // Exercises the DestructureAssignment early-return in generate_trace_last_expr.
        let destr = destructure_assign_expr(&["x", "y"], int_expr(7));
        let exprs = vec![int_expr(1), destr];
        let source = "1\n{x, y} := 7";
        let result = generate_repl_expressions_traced(
            &exprs,
            source,
            "repl_trace_destr_last",
            HashMap::new(),
        )
        .unwrap();
        assert!(result.contains("module 'repl_trace_destr_last'"));
        // The result should contain a trace list from prev_steps + current step.
        assert!(
            result.contains("[{"),
            "should produce a multi-step trace list: {result}"
        );
    }

    // ── BT-4067: every eval-module shape carries module_info/0,1 ──────

    #[test]
    fn every_eval_module_shape_defines_module_info() {
        let destr = || destructure_assign_expr(&["a", "b"], int_expr(9));
        let cases: Vec<(&str, String)> = vec![
            (
                "single",
                generate_repl_expression(&int_expr(1), "m_single").unwrap(),
            ),
            (
                "destructure",
                generate_repl_expression(&destr(), "m_destr").unwrap(),
            ),
            (
                "multi",
                generate_repl_expressions(&[int_expr(1), int_expr(2)], "m_multi").unwrap(),
            ),
            (
                "traced",
                generate_repl_expressions_traced(&[int_expr(1)], "1", "m_tr", HashMap::new())
                    .unwrap(),
            ),
            (
                "traced destructure",
                generate_repl_expressions_traced(&[destr()], "9", "m_tr_d", HashMap::new())
                    .unwrap(),
            ),
            (
                "traced multi",
                generate_repl_expressions_traced(
                    &[int_expr(1), int_expr(2)],
                    "1\n2",
                    "m_tr_multi",
                    HashMap::new(),
                )
                .unwrap(),
            ),
            (
                "test",
                generate_test_expression(&int_expr(1), "m_test").unwrap(),
            ),
        ];
        for (shape, code) in cases {
            assert!(
                code.contains("['eval'/1, 'module_info'/0, 'module_info'/1]"),
                "{shape}: module_info not exported:\n{code}"
            );
            assert_eq!(
                code.matches("'module_info'/1 = fun (Key) ->").count(),
                1,
                "{shape}: module_info/1 must be defined once:\n{code}"
            );
            assert_eq!(
                code.matches("'module_info'/0 = fun () ->").count(),
                1,
                "{shape}: module_info/0 must be defined once:\n{code}"
            );
            assert!(code.ends_with("end\n"), "{shape}:\n{code}");
        }
    }
}
