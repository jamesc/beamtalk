// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Code quality lint validators.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Validators that check for code quality issues:
//! - Redundant assignment `x := x`
//! - Literal boolean conditions
//! - Stored loop conditions that cannot see the body's writes
//! - Empty method bodies
//! - Effect-free statements

use crate::ast::{
    Block, Expression, Identifier, MessageSelector, Module, TypeAnnotation, WellKnownSelector,
};
use crate::ast_walker::{
    SendRef, cascade_sends, cascade_shared_receiver, for_each_child, for_each_expr_seq,
    later_cascade_sends, walk_expression, walk_module,
};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::block_facts::body_exprs;
use crate::semantic_analysis::block_facts::{outer_local_writes, while_body_block};
use crate::semantic_analysis::facts::block_has_nlr;
use crate::semantic_analysis::number_coercion::{OperatorFamily, may_run_argument_operator};
use crate::semantic_analysis::type_checker::{DynamicReason, InferredType, TypeMap};
use crate::source_analysis::{Diagnostic, DiagnosticCategory, MethodSide, Span};
use ecow::EcoString;
use std::collections::HashMap;

// ── Redundant assignment ──────────────────────────────────────────────────────

/// Warn when the RHS of an assignment is the same identifier as the LHS.
///
/// Detects `x := x` where both sides are the same plain identifier binding.
/// This has no effect at runtime and usually indicates a copy-paste error or
/// leftover code.
pub(crate) fn check_redundant_assignment(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    walk_module(module, &mut |expr| {
        if let Expression::Assignment {
            target,
            value,
            span,
            ..
        } = expr
            && let (
                Expression::Identifier(Identifier { name: lhs, .. }),
                Expression::Identifier(Identifier { name: rhs, .. }),
            ) = (target.as_ref(), value.as_ref())
            && lhs == rhs
        {
            diagnostics.push(
                Diagnostic::warning(
                    format!("Redundant assignment: `{lhs} := {lhs}` has no effect"),
                    *span,
                )
                .with_hint("Remove this assignment or assign a different value.")
                .with_category(DiagnosticCategory::Lint),
            );
        }
    });
}

// ── Stored loop condition ─────────────────────────────────────────────────────

/// Warn when a `whileTrue:`/`whileFalse:` condition held in a variable reads a
/// local that the loop body assigns (BT-6751). The condition may read other
/// things that do change, so the message does not claim the loop cannot end.
///
/// A block keeps the values its locals had when it was created, so in
/// `c := [x < 3]. c whileTrue: [x := x + 1]` the condition never sees the new
/// `x`; here it answers the same on every turn and the loop never ends.
///
/// Silent when the variable holds anything but one block literal in this method
/// (it is reassigned, or it is a parameter), when the condition is inline, when
/// the body leaves the loop with `^`, and when the condition assigns the local
/// itself.
pub(crate) fn check_stored_loop_condition(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    for_each_expr_seq(module, |seq| {
        // Every assignment to each name anywhere in the method: `Some` only
        // while there is a single one and its value is a block literal.
        let mut stored: HashMap<&str, Option<(&Block, Span)>> = HashMap::new();
        let mut loops = Vec::new();
        for stmt in seq {
            collect_stored_blocks_and_loops(
                &stmt.expression,
                &mut Vec::new(),
                &mut stored,
                &mut loops,
            );
        }
        for StoredLoop {
            condition,
            selector,
            body,
            span,
        } in loops
        {
            let Some(Some((block, defined))) = stored.get(condition) else {
                continue;
            };
            if defined.start() >= span.start() || block_has_nlr(body) {
                continue;
            }
            let assigned_by_condition = outer_local_writes(block, &|_| true);
            for write in outer_local_writes(body, &|_| true) {
                let name = write.name.as_str();
                if assigned_by_condition.iter().any(|w| w.name == write.name)
                    || !block.body.iter().any(|s| reads_free(&s.expression, name))
                {
                    continue;
                }
                diagnostics.push(
                    Diagnostic::warning(
                        format!(
                            "Loop condition `{condition}` never sees the new value of `{name}`: \
                             a stored block keeps the values it captured when it was created, \
                             so assigning `{name}` in the loop body does not change what the condition reads"
                        ),
                        span,
                    )
                    .with_hint(format!(
                        "Write the condition inline as the loop's receiver, so it reads \
                         `{name}` on every turn: `[...] {} [...]`.",
                        selector.name()
                    ))
                    .with_category(DiagnosticCategory::Lint),
                );
            }
        }
    });
}

/// A `whileTrue:`/`whileFalse:` whose receiver is a variable and whose body is
/// a block literal.
struct StoredLoop<'a> {
    condition: &'a str,
    selector: &'a MessageSelector,
    body: &'a Block,
    span: Span,
}

fn collect_stored_blocks_and_loops<'a>(
    expr: &'a Expression,
    block_params: &mut Vec<&'a str>,
    stored: &mut HashMap<&'a str, Option<(&'a Block, Span)>>,
    loops: &mut Vec<StoredLoop<'a>>,
) {
    match expr {
        Expression::Assignment {
            target,
            value,
            span,
            ..
        } => {
            if let Expression::Identifier(id) = target.as_ref() {
                let block = match value.as_ref() {
                    Expression::Block(block) => Some((block, *span)),
                    _ => None,
                };
                stored
                    .entry(id.name.as_str())
                    .and_modify(|entry| *entry = None)
                    .or_insert(block);
            }
        }
        Expression::MessageSend {
            receiver,
            selector,
            arguments,
            span,
            ..
        } => {
            if matches!(
                selector.well_known(),
                Some(WellKnownSelector::WhileTrue | WellKnownSelector::WhileFalse)
            ) && let Expression::Identifier(condition) = receiver.as_ref()
                && let [argument] = arguments.as_slice()
                && let Some(body) = while_body_block(argument)
                // A block parameter of that name is another variable.
                && !block_params.contains(&condition.name.as_str())
            {
                loops.push(StoredLoop {
                    condition: condition.name.as_str(),
                    selector,
                    body,
                    span: *span,
                });
            }
        }
        _ => {}
    }
    let outer = block_params.len();
    if let Expression::Block(block) = expr {
        block_params.extend(block.parameters.iter().map(|p| p.name.as_str()));
    }
    for_each_child(expr, &mut |child| {
        collect_stored_blocks_and_loops(child, block_params, stored, loops);
    });
    block_params.truncate(outer);
}

/// Whether `expr` reads the variable `name` from an enclosing scope: a nested
/// block with a parameter of that name reads its own.
fn reads_free(expr: &Expression, name: &str) -> bool {
    match expr {
        Expression::Identifier(id) => id.name == name,
        Expression::Block(block) if block.parameters.iter().any(|p| p.name == name) => false,
        _ => {
            let mut found = false;
            for_each_child(expr, &mut |child| found = found || reads_free(child, name));
            found
        }
    }
}

// ── Literal boolean condition ─────────────────────────────────────────────────

/// Warn when a boolean conditional message is sent to a literal boolean receiver.
///
/// When `ifTrue:`, `ifFalse:`, or `ifTrue:ifFalse:` is sent to a literal `true`
/// or `false`, one branch is statically unreachable or the conditional is
/// entirely redundant.
///
/// Examples:
/// - `true ifTrue: [42]`           → condition always true (branch always taken)
/// - `false ifFalse: [42]`         → condition always false (branch always taken)
/// - `true ifFalse: [42]`          → condition always true (`ifFalse:` unreachable)
/// - `false ifTrue: [42]`          → condition always false (`ifTrue:` unreachable)
/// - `true ifTrue: [1] ifFalse: [2]`  → `ifFalse:` branch is dead code
/// - `false ifTrue: [1] ifFalse: [2]` → `ifTrue:` branch is dead code
pub(crate) fn check_literal_boolean_condition(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    walk_module(module, &mut |expr| {
        check_literal_boolean_condition_at(expr, diagnostics);
    });
}

/// Classifies a selector as a boolean conditional message, returning the
/// matching [`WellKnownSelector`] variant or `None` if it isn't one.
fn boolean_conditional(selector: &MessageSelector) -> Option<WellKnownSelector> {
    match selector.well_known()? {
        sel @ (WellKnownSelector::IfTrue
        | WellKnownSelector::IfFalse
        | WellKnownSelector::IfTrueIfFalse) => Some(sel),
        _ => None,
    }
}

/// Returns a hint string describing the unreachable or redundant branch.
fn dead_branch_hint(is_true: bool, selector: WellKnownSelector) -> &'static str {
    use WellKnownSelector::{IfFalse, IfTrue, IfTrueIfFalse};
    match (is_true, selector) {
        (true, IfTrue) | (false, IfFalse) => {
            "The branch is always taken. Remove the conditional and use the branch body directly."
        }
        (true, IfFalse) | (false, IfTrue) => "This branch is never executed. Remove it.",
        (true, IfTrueIfFalse) => {
            "The `ifFalse:` branch is never executed. Simplify to the `ifTrue:` block."
        }
        (false, IfTrueIfFalse) => {
            "The `ifTrue:` branch is never executed. Simplify to the `ifFalse:` block."
        }
        _ => "Remove the unreachable branch.",
    }
}

/// Checks a single expression node for literal boolean conditional patterns.
///
/// Called by [`walk_module`] via [`check_literal_boolean_condition`]; the walker
/// handles recursive traversal, so this function only inspects the current node.
fn check_literal_boolean_condition_at(expr: &Expression, diagnostics: &mut Vec<Diagnostic>) {
    // BT-7062: the send in a block normalisation added has a literal receiver
    // that no one wrote.
    if crate::ast::normalize::is_added_conditional(expr) {
        return;
    }
    if let Expression::MessageSend {
        receiver,
        selector,
        span,
        ..
    } = expr
        && let Some(is_true) = receiver.as_literal_bool()
        && let Some(well_known) = boolean_conditional(selector)
    {
        let literal_name = if is_true { "true" } else { "false" };
        diagnostics.push(
            Diagnostic::warning(format!("Condition is always `{literal_name}`"), *span)
                .with_hint(dead_branch_hint(is_true, well_known))
                .with_category(DiagnosticCategory::Lint),
        );
    }
    // The folded first cascade message is the plain send above; the later
    // ones go to the same literal receiver (`true ifTrue: [1]; ifFalse: [2]`).
    for send in later_cascade_sends(expr) {
        if let Some(is_true) = send.receiver.as_literal_bool()
            && let Some(well_known) = boolean_conditional(send.selector)
        {
            let literal_name = if is_true { "true" } else { "false" };
            diagnostics.push(
                Diagnostic::warning(format!("Condition is always `{literal_name}`"), send.span)
                    .with_hint(dead_branch_hint(is_true, well_known))
                    .with_category(DiagnosticCategory::Lint),
            );
        }
    }
}

/// Error on empty method bodies.
///
/// Methods declared with `=>` but no body expressions are a compile error.
/// Use `self notImplemented` for work-in-progress stubs, or
/// `self subclassResponsibility` for abstract interface contracts.
/// Creates a diagnostic for a method with an empty body.
fn empty_body_error(selector: &str, span: Span) -> Diagnostic {
    Diagnostic::error(format!("Method `{selector}` has an empty body"), span)
        .with_category(DiagnosticCategory::EmptyBody)
        .with_hint(
            "Use `self notImplemented` for stubs, or `self subclassResponsibility` for abstract methods",
        )
}

/// The error for an `@expect` with nothing below it, where leaving it out
/// would leave no code at all, or at the prompt (BT-7133).
#[must_use]
pub fn dangling_expect_error(span: Span) -> Diagnostic {
    Diagnostic::error(
        "`@expect` needs an expression or a definition below it",
        span,
    )
    .with_hint("Write `@expect` on the line above what it applies to, or remove it")
}

/// A method needs a body that compiles to something: `@expect` directives do
/// not.
pub(crate) fn check_empty_method_bodies(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    for method in module.all_methods() {
        if body_exprs(&method.body).next().is_none() {
            diagnostics.push(match method.body.last() {
                Some(directive) => dangling_expect_error(directive.expression.span()),
                None => empty_body_error(&method.selector.name(), method.span),
            });
        }
    }
}

// ── Effect-free statement detection ───────────────────────────────────────────

/// Returns `true` if the expression is pure (no observable side effects).
///
/// Only a conservative subset is classified as pure: literals, variable reads,
/// class references, parenthesized pure expressions, and binary sends of an
/// operator that a built-in class computes ([`is_pure_operator`]) to pure
/// operands. `types` holds the operands' inferred types.
pub(crate) fn is_effect_free(expr: &Expression, types: &TypeMap) -> bool {
    let pure = |e: &Expression| is_effect_free(e, types);
    match expr {
        Expression::Literal(_, _)
        | Expression::Identifier(_)
        | Expression::ClassReference { .. } => true,
        Expression::MapLiteral { pairs, .. } => {
            pairs.iter().all(|p| pure(&p.key) && pure(&p.value))
        }
        Expression::ArrayLiteral { elements, .. } | Expression::TupleLiteral { elements, .. } => {
            elements.iter().all(pure)
        }
        Expression::ListLiteral { elements, tail, .. } => {
            elements.iter().all(pure) && tail.as_ref().is_none_or(|t| pure(t))
        }
        Expression::Parenthesized { expression, .. } => pure(expression),
        Expression::MessageSend {
            receiver,
            selector: MessageSelector::Binary(op),
            arguments,
            is_cast: false,
            ..
        } => {
            let [argument] = arguments.as_slice() else {
                return false;
            };
            pure(receiver) && pure(argument) && is_pure_operator(receiver, op, argument, types)
        }
        _ => false,
    }
}

/// The built-in classes whose operators only compute a value. They are sealed,
/// so no user method can answer an operator sent to one of their instances.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ComputingClass {
    Number,
    String,
    Symbol,
}

impl ComputingClass {
    /// The class that every value of type `ty` belongs to. `None` when some
    /// value may be of another class, or nothing says what it is. `Number`
    /// itself is open: a user class can extend it.
    fn of(ty: &InferredType) -> Option<Self> {
        if let InferredType::Union { members, .. } = ty {
            let mut classes = members.iter().map(Self::of);
            let first = classes.next()??;
            return classes.all(|class| class == Some(first)).then_some(first);
        }
        match ty.selector_class()? {
            "Integer" | "Float" | "Character" => Some(Self::Number),
            "String" => Some(Self::String),
            "Symbol" => Some(Self::Symbol),
            _ => None,
        }
    }

    /// Whether this class has the operator `op`.
    fn defines(self, op: &str) -> bool {
        match self {
            Self::Number => OperatorFamily::of(op).is_some() || op == "**",
            Self::String | Self::Symbol => OperatorFamily::of(op) == Some(OperatorFamily::Ordering),
        }
    }
}

/// Whether `receiver op argument` only computes a value: both operands are
/// known to be of one [`ComputingClass`] that defines `op`. Any other class can
/// have an operator of its own that does anything, and a number hands an operand
/// that is not a number over to that operand's class (ADR 0116).
fn is_pure_operator(
    receiver: &Expression,
    op: &str,
    argument: &Expression,
    types: &TypeMap,
) -> bool {
    let class_of = |e: &Expression| ComputingClass::of(types.get(e.span())?);
    let Some(class) = class_of(receiver) else {
        return false;
    };
    class.defines(op) && class_of(argument) == Some(class)
}

/// Whether `selector`, sent to a number with `argument`, may run an operator of a
/// user class, which can do anything: the receiver is a `Number` (a user class
/// can extend it), or the argument may be of a class that a built-in number
/// hands the operation over to (ADR 0116).
pub(crate) fn number_may_run_user_operator(
    receiver: &Expression,
    selector: &str,
    argument: &Expression,
    types: &TypeMap,
) -> bool {
    let is_built_in = |ty: &InferredType| ComputingClass::of(ty) == Some(ComputingClass::Number);
    let Some(receiver_ty) = types.get(receiver.span()) else {
        return false;
    };
    may_run_argument_operator(selector)
        && (receiver_ty.selector_class() == Some("Number")
            || (is_built_in(receiver_ty) && !types.get(argument.span()).is_some_and(is_built_in)))
}

/// Returns a short description of the expression kind for diagnostic messages.
fn effect_free_label(expr: &Expression) -> &'static str {
    match expr {
        Expression::Literal(_, _) => "literal",
        Expression::Identifier(_) => "variable reference",
        Expression::ClassReference { .. } => "class reference",
        Expression::MapLiteral { .. } => "map literal",
        Expression::ArrayLiteral { .. } => "array literal",
        Expression::TupleLiteral { .. } => "tuple literal",
        Expression::ListLiteral { .. } => "list literal",
        _ => "pure expression",
    }
}

/// Emit the effect-free warning for each non-last statement of `exprs`.
fn warn_effect_free_in_seq(
    exprs: &[crate::ast::ExpressionStatement],
    types: &TypeMap,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let len = exprs.len();
    for (i, stmt) in exprs.iter().enumerate() {
        let expr = &stmt.expression;
        let is_last = i == len - 1;
        if !is_last && is_effect_free(expr, types) {
            let label = effect_free_label(expr);
            diagnostics.push(
                Diagnostic::lint(format!("this {label} has no effect"), expr.span()).with_hint(
                    "Remove this expression, or assign its value to a variable if needed.",
                ),
            );
        }
    }
}

/// Check a sequence of expressions: warn on any non-last expression that is
/// effect-free, then on every nested block sequence (found with the shared
/// [`walk_expression`], which descends into blocks).
///
/// The warnings this call adds are put in source order, which is the order a
/// statement-by-statement recursion would have produced them in.
fn check_seq_for_effect_free(
    exprs: &[crate::ast::ExpressionStatement],
    types: &TypeMap,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let first_new = diagnostics.len();
    warn_effect_free_in_seq(exprs, types, diagnostics);
    for stmt in exprs {
        walk_expression(&stmt.expression, &mut |e| {
            if let Expression::Block(block) = e {
                warn_effect_free_in_seq(&block.body, types, diagnostics);
            }
        });
    }
    diagnostics[first_new..].sort_by_key(|d| d.span.start());
}

/// Warn (as a lint) when a statement is an effect-free expression
/// whose value is silently discarded.
///
/// Checks method bodies, standalone method bodies, and (by default)
/// module-level expressions (`module.expressions`). Pass
/// `skip_module_expression_lint = true` to suppress the module-level check —
/// bootstrap-test compilation uses this because those files intentionally use
/// top-level expressions as test assertions paired with `// =>` comments.
///
/// Effect-free expressions include literals, variable references, and arithmetic
/// and comparisons between built-in numbers, strings or symbols composed from pure
/// sub-expressions.
///
/// Uses `Severity::Lint` so the warning is suppressed during normal compilation
/// and only surfaces when running `beamtalk lint` or in the REPL.
pub(crate) fn check_effect_free_statements(
    module: &Module,
    types: &TypeMap,
    diagnostics: &mut Vec<Diagnostic>,
    skip_module_expression_lint: bool,
) {
    // Check module-level expressions unless the caller opts out.
    if !skip_module_expression_lint {
        check_seq_for_effect_free(&module.expressions, types, diagnostics);
    }
    for method in module.all_methods() {
        check_seq_for_effect_free(&method.body, types, diagnostics);
    }
}

// All control-flow selectors and Tier 2 blocks
// have state threading, so there is no dedicated validator here for
// dead block assignments. The dead_block_assignment lint (lint/) remains
// for `beamtalk lint` usage with @expect dead_assignment suppression.

// ── Redundant `super initialize` in Actor initialize methods ──────────────────

/// Warn when an `initialize` method on an Actor subclass contains
/// an explicit `super initialize` send.
///
/// ADR 0078 Phase 2: with auto-chained `initialize`, parent
/// `initialize` methods run automatically before the child's. An explicit
/// `super initialize` in the body causes the parent's `initialize` to run
/// twice — once from the auto-chain, once from the explicit send.
///
/// The warning fires only for:
/// - Methods whose selector is the unary `initialize`
/// - That are instance methods on an Actor subclass (auto-chain only happens
///   in `handle_continue` for actors; non-actor classes still need explicit
///   `super` calls if they want parent behavior).
///
/// The warning does NOT fire for:
/// - `super` sends to other selectors (e.g. `super foo`)
/// - `super initialize` outside of an `initialize` method
/// - Class-side `class initialize: ...` keyword methods (different selector)
pub(crate) fn check_redundant_super_initialize(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // Instance-side only (inline and standalone Tonel-style definitions):
    // class-side `initialize` is not auto-chained, so an explicit
    // `super initialize` there is not redundant.
    for (class_name, side, method) in module.methods_with_owner() {
        if side == MethodSide::Instance
            && hierarchy.is_actor_subclass(class_name)
            && is_unary_initialize(&method.selector)
        {
            check_method_body_for_super_initialize(&method.body, diagnostics);
        }
    }
}

/// Returns `true` if the selector is the unary `initialize` message.
fn is_unary_initialize(selector: &MessageSelector) -> bool {
    matches!(selector, MessageSelector::Unary(name) if name.as_str() == "initialize")
}

/// Walks every expression in the body of an `initialize` method and emits a
/// warning for each `super initialize` send found (including those nested
/// inside blocks, conditionals, etc.).
fn check_method_body_for_super_initialize(
    body: &[crate::ast::ExpressionStatement],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for stmt in body {
        walk_expression(&stmt.expression, &mut |expr| {
            match expr {
                Expression::MessageSend {
                    receiver,
                    selector,
                    span,
                    ..
                } if matches!(receiver.as_ref(), Expression::Super(_))
                    && is_unary_initialize(selector) =>
                {
                    diagnostics.push(redundant_super_initialize_diagnostic(*span));
                }
                // A cascade on `super` (`super initialize; foo`) is a
                // compile error from the name resolver (BT-4251), so there is
                // no cascade arm here.
                _ => {}
            }
        });
    }
}

/// Builds the diagnostic for a redundant `super initialize` send.
fn redundant_super_initialize_diagnostic(span: Span) -> Diagnostic {
    Diagnostic::warning(
        "explicit `super initialize` is unnecessary — \
         parent initializers run automatically"
            .to_string(),
        span,
    )
    .with_hint("Remove this line — Beamtalk auto-chains initialize up the hierarchy")
    .with_category(DiagnosticCategory::Lint)
}

// ── setUp drops field mutations unless it ends in self ───────────────────────

/// Warn when a `TestCase` subclass's `setUp` method mutates
/// a field — via `self.field := value` or a `with<Field>:` send — but its
/// last statement isn't itself self-producing.
///
/// `TestCase` is a `Value subclass:` (this exempts `self.field :=` there
/// from the general value-immutability error, pending a `with*:` migration).
/// Value-type method bodies return the value of their
/// *last* expression, with two special cases: a `self.field := value`
/// assignment in last position evaluates to the updated `self` rather than
/// the assigned value, and a `with<Field>:` send — the
/// auto-generated copy-setter naming convention for every `Value` field
/// (`crate::synthetic_selectors::with_star_selector`) — always returns a new,
/// fully updated self by construction. Either shape only carries the
/// mutation forward when it IS the last statement (a cascade of `with*:`
/// sends included, since a cascade's value is its last message's result).
/// Any other trailing statement (an unrelated local assignment, a `super
/// setUp` call, a log line, …) makes the method return *that* statement's own
/// value instead, silently discarding every field mutation made earlier in
/// the body — the test runner then threads the wrong `self` into every test
/// method, with no compile or runtime error.
///
/// Fires only for `setUp`: it is the one `TestCase` lifecycle method whose
/// return value the runner threads as the receiver of each test method (see
/// `stdlib/src/test_case.bt`'s class doc comment). `tearDown` returns `Nil`
/// and `setUpOnce`'s return is stored as a suite fixture, not threaded as
/// `self`, so neither is affected by this trap.
///
/// Does NOT fire when:
/// - `setUp` contains no `self.field := ...` assignment and no `self
///   with<Field>: ...` send at all — there's nothing to drop.
/// - The last statement is a bare `self`, another `self.field := value`
///   assignment, a `self with<Field>: value` send, or a cascade on `self`
///   whose *only* `with<Field>:` message is its last — all reliably yield the
///   fully updated self already.
/// - The last statement is a cascade on a self-producing receiver that ends
///   in a `with<Field>:` message but holds **more than one** of them (`self
///   withA: 1; withB: 2`), or a local bound once to such a cascade, AND the
///   type checker already reported `cascade-drops-update` inside that
///   cascade. Such a cascade is NOT self-producing — every message goes to
///   the *original* receiver, so each `with*:` returns its own copy and only
///   the last one survives (ADR 0145) — but `cascade-drops-update` already
///   names each dropped message with the nested-form fix, and a second,
///   `setUp`-specific warning would duplicate it (BT-4573). When the type
///   checker could not prove the drop (e.g. a hand-written `with*:` method
///   with no `-> Self` return annotation), the generic warning still fires.
///
/// `diagnostics` must already hold the type checker's diagnostics for
/// `module` (as `analyse_full` arranges): that is where this check looks for
/// `cascade-drops-update`.
pub(crate) fn check_testcase_setup_drops_field_assignments(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (class_name, side, method) in module.methods_with_owner() {
        if side == MethodSide::Instance
            && hierarchy.is_testcase_subclass(class_name)
            && is_unary_setup(&method.selector)
        {
            check_setup_body_returns_self(&method.body, diagnostics);
        }
    }
}

/// Returns `true` if the selector is the unary `setUp` message.
fn is_unary_setup(selector: &MessageSelector) -> bool {
    matches!(selector, MessageSelector::Unary(name) if name.as_str() == "setUp")
}

/// Returns `true` if `expr` is `self.field := value` (any field name).
fn is_self_field_assignment(expr: &Expression) -> bool {
    let Expression::Assignment { target, .. } = expr.unwrap_parens() else {
        return false;
    };
    let Expression::FieldAccess { receiver, .. } = target.as_ref() else {
        return false;
    };
    receiver.is_self()
}

/// Returns `true` if `selector` is a single-keyword-part send following the
/// `with<Field>:` copy-setter naming convention recognized by
/// [`crate::synthetic_selectors::is_with_star_selector`] — the shared
/// recognition counterpart to `with_star_selector`'s generation, also used
/// by `beamtalk-lint`'s `ValueLikeObjectPass` (`value_like_object.rs`) to
/// spot hand-written `withX:` setter methods. Structural, like
/// `is_self_field_assignment`: it recognizes the *shape* of the convention
/// rather than looking up whether `Field` is a real field on some class.
fn is_with_star_selector(selector: &MessageSelector) -> bool {
    let MessageSelector::Keyword(parts) = selector else {
        return false;
    };
    if parts.len() != 1 {
        return false;
    }
    crate::synthetic_selectors::is_with_star_selector(&selector.name())
}

/// Returns `true` if `expr` is a `with<Field>:` send whose receiver is
/// itself self-producing — either literal `self` (`self withA: x`) or
/// another self-producing expression, recursively, so an arbitrarily deep
/// `with*:` chain (`((self withA: x) withB: y) withC: z`) is recognized
/// throughout, not just its outermost send. See [`is_self_producing`].
fn is_self_with_field_send(expr: &Expression) -> bool {
    let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        ..
    } = expr.unwrap_parens()
    else {
        return false;
    };
    arguments.len() == 1 && is_with_star_selector(selector) && is_self_producing(receiver)
}

/// Returns `true` if `expr` reliably evaluates to the fully updated `self`
/// — a bare `self`, a `self.field := value` assignment, a `with<Field>:`
/// send (recursively, so a chain of them also qualifies), or a `with*:`
/// cascade whose *last* message is its only `with<Field>:` send. This is the
/// shared "self-producing" predicate: a `with<Field>:` send's receiver must
/// satisfy it (chaining), and so must the trailing statement
/// `check_setup_body_returns_self` requires — both need to know what the
/// expression actually *evaluates to*, so a cascade is judged by its value
/// (its last message, ADR 0067; any earlier `with*:` is dropped, ADR 0145),
/// unlike the presence-only
/// [`is_self_with_field_cascade`] used for detecting *that* a mutation
/// happened anywhere in the body.
fn is_self_producing(expr: &Expression) -> bool {
    expr.is_self()
        || is_self_field_assignment(expr)
        || is_self_with_field_send(expr)
        || cascade_value_is_self_producing(expr)
}

/// The `with<Field>:` shape of a cascade whose shared receiver is
/// self-producing — see [`self_with_star_cascade`].
struct SelfWithStarCascade {
    /// The `with<Field>:` selectors among *all* the cascade's messages
    /// (the folded first one included), in source order.
    with_star_selectors: Vec<EcoString>,
    /// Whether the cascade's *last* message is a `with<Field>:` send, i.e.
    /// whether the cascade's value is a `with<Field>:` result at all.
    ends_in_with_star: bool,
    /// The spans of the dropped `with<Field>:` messages, i.e. every one but
    /// the cascade's last message (see [`dropped_with_star_spans`]).
    dropped_with_star_spans: Vec<Span>,
}

/// Returns `true` if a send is a `with<Field>:` copy-setter send.
fn is_with_star_send(send: &SendRef<'_>) -> bool {
    send.arguments.len() == 1 && is_with_star_selector(send.selector)
}

/// For a cascade whose shared receiver is self-producing (literal `self`, or
/// itself a `with<Field>:` send/chain — recursively, via
/// [`is_self_producing`]), describes its `with<Field>:` messages. `None` when
/// `expr` is not such a cascade. Expands the cascade with the shared
/// [`cascade_sends`], so the first message — which the parser folds into
/// the `Cascade` node's own `receiver` — counts like every later one.
///
/// Every message of a cascade is sent to the same, original receiver, so on
/// a value type each `with<Field>:` returns its own independent copy: only
/// the cascade's *last* message's result is its value (ADR 0067, ADR 0145).
/// Two or more `with<Field>:` sends in one cascade therefore always drop
/// every one but the last.
fn self_with_star_cascade(expr: &Expression) -> Option<SelfWithStarCascade> {
    let cascade = expr.unwrap_parens();
    let Expression::Cascade { receiver, .. } = cascade else {
        return None;
    };
    let shared_receiver = cascade_shared_receiver(receiver);
    if !is_self_producing(shared_receiver) {
        return None;
    }
    let mut with_star_selectors = Vec::new();
    let mut ends_in_with_star = false;
    for send in cascade_sends(cascade) {
        ends_in_with_star = is_with_star_send(&send);
        if ends_in_with_star {
            with_star_selectors.push(send.selector.name());
        }
    }
    Some(SelfWithStarCascade {
        with_star_selectors,
        ends_in_with_star,
        dropped_with_star_spans: dropped_with_star_spans(cascade),
    })
}

/// Returns `true` if `expr` is a cascade whose shared receiver is
/// self-producing and *at least one* of its messages is a `with<Field>:`
/// send — e.g. `self withCounter: 1; withDb: 2`, or a cascade with an
/// unrelated message mixed in. Presence-only: this answers "did a field
/// mutation happen anywhere in this cascade", which is what
/// [`contains_self_reconstructing_send`] needs to decide whether `setUp` has
/// anything to drop at all. It does NOT tell you whether the cascade's own
/// *value* is self — for that, use [`cascade_value_is_self_producing`].
fn is_self_with_field_cascade(expr: &Expression) -> bool {
    self_with_star_cascade(expr).is_some_and(|c| !c.with_star_selectors.is_empty())
}

/// Returns `true` if `expr` is a cascade whose shared receiver is
/// self-producing, whose *last* message is a `with<Field>:` send, and which
/// contains no other `with<Field>:` send — the only shape of cascade that
/// actually evaluates to the fully updated self. A cascade's value is its
/// last message's result (ADR 0067), and every message goes to the original
/// receiver, so an earlier `with*:` in the same cascade is dropped (ADR 0145):
/// `self withA: 1; withB: 2` evaluates to `self withB: 2`, losing `a` (see
/// [`multi_with_star_self_cascade`]). Used by [`is_self_producing`]
/// wherever the code needs to know what an expression evaluates to (a
/// chained receiver, or `setUp`'s trailing statement) — never for mere
/// presence detection, where [`is_self_with_field_cascade`] applies instead.
fn cascade_value_is_self_producing(expr: &Expression) -> bool {
    self_with_star_cascade(expr)
        .is_some_and(|c| c.ends_in_with_star && c.with_star_selectors.len() == 1)
}

/// The cascade description when `expr` is a cascade on a self-producing
/// receiver that ends in a `with<Field>:` message but holds more than one of
/// them — `self withA: 1; withB: 2`, where every `with*:` but the last is
/// dropped. NOT self-producing (see [`cascade_value_is_self_producing`]).
/// `None` for every other expression.
fn multi_with_star_self_cascade(expr: &Expression) -> Option<SelfWithStarCascade> {
    self_with_star_cascade(expr).filter(|c| c.ends_in_with_star && c.with_star_selectors.len() > 1)
}

/// Returns `true` if `setUp`'s check has nothing of its own to report about
/// a trailing value `expr`: either it reliably evaluates to the fully
/// updated `self` ([`is_self_producing`]), or it is a multi-`with*:` cascade
/// ([`multi_with_star_self_cascade`]) whose **every** dropped `with*:`
/// message already carries a `cascade-drops-update` warning at its own span
/// in `reported` (the type checker's diagnostics). That warning names the
/// dropped message and the nested-form fix, so a second warning would
/// duplicate it (BT-4573).
///
/// Every dropped send must be covered, not just one somewhere inside the
/// cascade: if the type checker proved only some drops (say `withB:` is a
/// hand-written method with no `-> Self` annotation), or the only warning
/// belongs to a cascade nested in an argument, the `setUp` warning still
/// fires, so a lost field is never left unreported.
///
/// The check sees the warning before the `[diagnostics]` table is applied.
/// So with `cascade-drops-update = "off"` this case gets no diagnostic at
/// all: the project has opted into fan-out cascades on values.
fn is_setup_trailing_value_accounted_for(expr: &Expression, reported: &[Diagnostic]) -> bool {
    if is_self_producing(expr) {
        return true;
    }
    let Some(cascade) = multi_with_star_self_cascade(expr) else {
        return false;
    };
    !cascade.dropped_with_star_spans.is_empty()
        && cascade.dropped_with_star_spans.iter().all(|span| {
            reported.iter().any(|d| {
                d.category == Some(DiagnosticCategory::CascadeDropsUpdate) && d.span == *span
            })
        })
}

/// The spans at which the type checker reports `cascade-drops-update` for
/// the dropped `with<Field>:` messages of `cascade`: every `with*:` message
/// except the cascade's last message, each at its [`SendRef::span`]. That is
/// the same span definition `check_cascade_drops_update` reports at, so the
/// two cannot drift apart. Empty when `cascade` is not a cascade.
fn dropped_with_star_spans(cascade: &Expression) -> Vec<Span> {
    let sends: Vec<_> = cascade_sends(cascade).collect();
    let Some((_, non_final)) = sends.split_last() else {
        return Vec::new();
    };
    non_final
        .iter()
        .filter(|send| is_with_star_send(send))
        .map(|send| send.span)
        .collect()
}

/// Returns `true` if `expr` contains a self-reconstructing send anywhere in
/// its subtree (including itself) — a `self.field := value` assignment, a
/// `with<Field>:` send/chain, or a `with*:` cascade (see
/// [`is_self_producing`], minus the bare-`self` case, which mutates
/// nothing). Each of these shapes returns the fully updated `self`; when the
/// containing `setUp` doesn't return that value as its very last statement,
/// the mutation is silently dropped.
fn contains_self_reconstructing_send(expr: &Expression) -> bool {
    let mut found = false;
    walk_expression(expr, &mut |e| {
        if is_self_field_assignment(e)
            || is_self_with_field_send(e)
            || is_self_with_field_cascade(e)
        {
            found = true;
        }
    });
    found
}

/// Checks one `setUp` method body: warns when it mutates a field via
/// `self.field := value` or a `with<Field>:` send but the last statement
/// won't carry those mutations forward as the returned `self`.
fn check_setup_body_returns_self(
    body: &[crate::ast::ExpressionStatement],
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(last_stmt) = body.last() else {
        return;
    };
    // A non-final statement the type checker already flagged as
    // `discarded-update` (`self withA: 1.`) has its own, more precise warning
    // naming the dropped send (BT-4522); don't also report it here.
    let has_field_mutation = body.iter().any(|stmt| {
        let span = stmt.expression.unwrap_parens().span();
        let already_reported = diagnostics
            .iter()
            .any(|d| d.category == Some(DiagnosticCategory::DiscardedUpdate) && d.span == span);
        !already_reported && contains_self_reconstructing_send(&stmt.expression)
    });
    if !has_field_mutation {
        return;
    }
    let last_expr = last_stmt.expression.unwrap_parens();
    if is_setup_trailing_value_accounted_for(last_expr, diagnostics)
        || is_local_holding_accounted_for_value(body, last_expr, diagnostics)
    {
        return;
    }
    diagnostics.push(setup_drops_field_assignments_diagnostic(last_expr.span()));
}

/// Returns `true` if `last_expr` is a bare local identifier (e.g. `updated`)
/// whose *only* assignment anywhere in `body` is a top-level statement of the
/// form `name := <value>` where `value` satisfies
/// [`is_setup_trailing_value_accounted_for`] — so the local provably holds
/// the fully updated self, or a multi-`with*:` cascade that
/// `cascade-drops-update` already reported (`reported`). Any other
/// assignment to the same name (reassigned to a non-self value, or assigned
/// inside a nested block) makes the value unprovable, so this answers
/// `false` and the lint still fires.
fn is_local_holding_accounted_for_value(
    body: &[crate::ast::ExpressionStatement],
    last_expr: &Expression,
    reported: &[Diagnostic],
) -> bool {
    if last_expr.is_self() {
        return false;
    }
    let Expression::Identifier(id) = last_expr else {
        return false;
    };
    let name = id.name.as_str();
    let assigns_name = |e: &Expression| {
        matches!(
            e,
            Expression::Assignment { target, .. }
                if matches!(target.as_ref(), Expression::Identifier(t) if t.name.as_str() == name)
        )
    };
    let mut total = 0usize;
    for stmt in body {
        walk_expression(&stmt.expression, &mut |e| {
            if assigns_name(e) {
                total += 1;
            }
        });
    }
    if total != 1 {
        return false;
    }
    body.iter().any(|stmt| {
        matches!(
            stmt.expression.unwrap_parens(),
            Expression::Assignment { value, .. }
                if assigns_name(stmt.expression.unwrap_parens())
                    && is_setup_trailing_value_accounted_for(value, reported)
        )
    })
}

/// Builds the diagnostic for a `setUp` whose trailing statement
/// drops earlier `self.field :=` mutations.
fn setup_drops_field_assignments_diagnostic(span: Span) -> Diagnostic {
    Diagnostic::warning(
        "`setUp` mutates a field earlier in the method (via `self.field := \
         ...` or a `with<Field>:` send), but its last statement doesn't \
         return the updated self — every field mutation is silently dropped \
         for the test method"
            .to_string(),
        span,
    )
    .with_hint(
        "End `setUp` with a bare `self` — or make the last statement a \
         `self.field := value` assignment, a `self with<Field>: value` \
         send (chain several with a pipeline: `self withA: 1 |> withB: 2`) — or a local \
         bound once to such a send — so the updated fields carry forward",
    )
    .with_category(DiagnosticCategory::Lint)
}

// ── Redundant local-variable type annotation ──────────────────────────────────

/// Lint when a local-variable assignment carries a `:: T` annotation
/// whose resolved type exactly matches the inferred type of the right-hand
/// side.
///
/// Triggers on `name :: T := <expr>` when the static type of `<expr>` is
/// exactly `T` (not a subtype, not narrowed via union). Skips:
///
/// - Union and false-or annotations (`T | nil`, `T?`) — load-bearing for widening.
/// - RHS whose inferred type is `Dynamic`, `Never`, or `Union` — the annotation
///   is supplying real information the inferer could not derive.
/// - Field assignments (`self.x := ...`), destructuring assignments, and any
///   non-`Identifier` target — those don't carry user-written type annotations
///   in this lint's scope.
/// - Block parameters / state declarations / method params — those use their
///   own AST nodes, not [`Expression::Assignment`].
///
/// Suppressed by `@expect type_annotation` on the enclosing statement.
pub(crate) fn check_redundant_local_type_annotation(
    module: &Module,
    type_map: &TypeMap,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // A future refinement could thread the surrounding method's type-param
    // subst, but for the common cases (`Counter`, `List(Foo)`) the resolved
    // form matches the inferer's symbolic placeholders without a subst.
    // Hoisted out of the walker so we don't re-allocate per assignment.
    let empty_subst: HashMap<ecow::EcoString, InferredType> = HashMap::new();
    walk_module(module, &mut |expr| {
        let Expression::Assignment {
            target,
            value,
            type_annotation: Some(annotation),
            span,
        } = expr
        else {
            return;
        };
        // Only flag plain local-variable targets. `self.x :: T := ...` is not
        // valid Beamtalk syntax for fields, but guard defensively.
        if !matches!(target.as_ref(), Expression::Identifier(_)) {
            return;
        }
        // Widening annotations are load-bearing: keep them. A difference
        // (`Symbol \ #foo`) or intersection (`P1 & P2`) narrows/composes the
        // RHS type, so both are load-bearing too.
        if matches!(
            annotation,
            TypeAnnotation::Union { .. }
                | TypeAnnotation::Difference { .. }
                | TypeAnnotation::Intersection { .. }
                // A shape resolves to bare `Dictionary` until ADR 0147
                // phase 3, so the annotation would look redundant against
                // `Dictionary new` while being load-bearing later.
                | TypeAnnotation::Shape { .. }
        ) {
            return;
        }

        let Some(rhs_ty) = type_map.get(value.span()) else {
            return;
        };

        // Only flag when the RHS resolves to a single Known type. Dynamic,
        // Never, and Union RHS types mean the annotation is doing real work.
        let InferredType::Known {
            class_name: rhs_class,
            type_args: rhs_args,
            ..
        } = rhs_ty
        else {
            return;
        };

        // ADR 0108: no alias registry threaded here — this lint
        // only fires on an exact `Known` match between annotation and RHS,
        // so an alias-typed local (e.g. `heading :: Direction := ...`)
        // simply resolves as an opaque unknown class, never spuriously
        // matches the RHS, and the lint stays silent (no false positive).
        let resolved = crate::semantic_analysis::type_checker::resolve_type_annotation(
            annotation,
            &empty_subst,
            None,
            None,
        );
        let InferredType::Known {
            class_name: ann_class,
            type_args: ann_args,
            ..
        } = resolved
        else {
            return;
        };

        // Exact match — annotation adds no information.
        // Type-arg equality also catches narrowing cases like
        // `List(Foo) := List new`, where the RHS's `Dynamic` element type
        // doesn't equal the annotation's concrete `Foo`.
        if ann_class != *rhs_class || ann_args != *rhs_args {
            return;
        }

        let ann_str = InferredType::Known {
            class_name: ann_class.clone(),
            type_args: ann_args.clone(),
            provenance: crate::semantic_analysis::type_checker::TypeProvenance::Declared(*span),
        }
        .display_for_diagnostic()
        .unwrap_or_else(|| ann_class.clone());

        diagnostics.push(
            Diagnostic::lint(
                format!(
                    "Redundant type annotation: `:: {ann_str}` matches the inferred type of the right-hand side",
                ),
                annotation.span(),
            )
            .with_hint(format!(
                "Drop the `:: {ann_str}` annotation — the right-hand side already has this type. \
                 Suppress with `@expect type_annotation` if the explicit annotation is intentional.",
            ))
            .with_category(DiagnosticCategory::TypeAnnotation),
        );
    });
}

// ── Narrowing local-variable type annotation (unchecked cast) ─────────────────

/// A local annotation whose declared type is narrower than its right-hand
/// side, such as `n :: Integer := opts at: #max` (BT-4719).
///
/// Nothing checks the claim at runtime: it is an unchecked cast.
#[derive(Debug, Clone)]
pub struct NarrowingCast {
    /// Span of the whole assignment.
    pub span: Span,
    /// Span of the `:: T` annotation.
    pub annotation_span: Span,
    /// The declared type, as displayed in diagnostics.
    pub declared: EcoString,
    /// The right-hand side's inferred type: `Dynamic`, or a class name.
    pub rhs: EcoString,
}

/// Finds every [`NarrowingCast`] in `module`.
///
/// The single rule behind both the opt-in lint
/// ([`check_narrowing_local_type_annotation`]) and the `type-coverage`
/// category. An annotated local assignment is a narrowing cast when its
/// declared type resolves to a known class other than `Object` and the
/// right-hand side is either `Dynamic` or a known class that is a strict
/// superclass of the declared one.
///
/// Not casts, so not reported: redundant annotations (same type), widening
/// annotations (`T | Nil`, `T?`) and the other composed forms (written
/// directly or through a type alias that expands to one), an `Object`
/// declared type (it asserts nothing), declared classes the hierarchy does
/// not know (type parameters, protocols), and `Never`/`Union` right-hand
/// sides. A type alias is judged by what it stands for (BT-4796).
pub(crate) fn find_narrowing_casts(
    module: &Module,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
) -> Vec<NarrowingCast> {
    let mut found = Vec::new();
    let unknown = InferredType::Dynamic(DynamicReason::Unknown);
    walk_module(module, &mut |expr| {
        let Expression::Assignment {
            target,
            value,
            type_annotation: Some(annotation),
            span,
        } = expr
        else {
            return;
        };
        if !matches!(target.as_ref(), Expression::Identifier(_)) {
            return;
        }
        if matches!(
            annotation,
            TypeAnnotation::Union { .. }
                | TypeAnnotation::Difference { .. }
                | TypeAnnotation::Intersection { .. }
                | TypeAnnotation::Shape { .. }
        ) {
            return;
        }
        // The assignment's recorded type is its declared type, resolved by
        // inference with the file's alias registry (BT-4796): `n :: MyAlias`
        // is judged by what `MyAlias` stands for. Without an entry the body
        // was never inferred (or the declared type is `Dynamic`, which the
        // map omits), so there is no known class to narrow to.
        let Some(InferredType::Known {
            class_name: ann_class,
            type_args: ann_args,
            ..
        }) = type_map.get(*span)
        else {
            return;
        };
        // The type map omits `Dynamic(Unknown)` (it carries no provenance), so
        // an absent entry is a `Dynamic` right-hand side, the common cast.
        let rhs_ty = type_map.get(value.span()).unwrap_or(&unknown);
        if ann_class.as_str() == "Object" || !hierarchy.has_class(ann_class) {
            return;
        }
        let rhs_name: EcoString = match rhs_ty {
            InferredType::Dynamic(_) => EcoString::from("Dynamic"),
            InferredType::Known {
                class_name: rhs_class,
                ..
            } => {
                // Same class (any type-args difference is not a class
                // narrowing) or an unrelated/wider declared type: no cast.
                if rhs_class == ann_class
                    || !hierarchy.has_class(rhs_class)
                    || !hierarchy.is_subclass_of(ann_class, rhs_class)
                {
                    return;
                }
                rhs_class.clone()
            }
            _ => return,
        };
        let declared = InferredType::Known {
            class_name: ann_class.clone(),
            type_args: ann_args.clone(),
            provenance: crate::semantic_analysis::type_checker::TypeProvenance::Declared(*span),
        }
        .display_for_diagnostic()
        .unwrap_or_else(|| ann_class.clone());
        found.push(NarrowingCast {
            span: *span,
            annotation_span: annotation.span(),
            declared,
            rhs: rhs_name,
        });
    });
    found
}

/// Opt-in lint: flags each [`NarrowingCast`] (BT-4719).
///
/// Always emitted here; dropped unless the package's `[diagnostics]` table
/// enables `narrowing-cast` (see `diagnostics_policy::DEFAULT_OFF_CATEGORIES`).
pub(crate) fn check_narrowing_local_type_annotation(
    module: &Module,
    type_map: &TypeMap,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for cast in find_narrowing_casts(module, type_map, hierarchy) {
        diagnostics.push(
            Diagnostic::lint(
                format!(
                    "Narrowing type annotation: `:: {}` is an unchecked cast of a `{}` value",
                    cast.declared, cast.rhs
                ),
                cast.annotation_span,
            )
            .with_hint(
                "Nothing checks this at runtime; if the claim is wrong the failure shows up \
                 later and somewhere else. Enable or raise this lint with \
                 `narrowing-cast` in `[diagnostics]`."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::NarrowingCast),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::Severity;
    use crate::source_analysis::lex_with_eof;
    use crate::source_analysis::parse;
    use crate::test_helpers::test_support::parse_ok;

    // ── Effect-free statement tests ────────────────────────────────────────────

    /// A discarded map literal with pure keys/values is flagged, labelled "map literal".
    #[test]
    fn discarded_map_literal_emits_lint() {
        let module =
            parse_ok("Object subclass: Foo\n  bar =>\n    #{#x => 1}\n    self doSomething");
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(diagnostics.len(), 1, "got: {diagnostics:?}");
        assert!(diagnostics[0].message.contains("map literal"));
    }

    /// A map literal whose values send messages is not flagged: the sends still run.
    #[test]
    fn map_literal_with_side_effect_not_flagged() {
        let module =
            parse_ok("Object subclass: Foo\n  bar =>\n    #{#x => self baz}\n    self doSomething");
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// A discarded module-level map literal is flagged (REPL scenario).
    #[test]
    fn discarded_module_level_map_literal_emits_lint() {
        let module = parse_ok("#{#x => 1}\n#{#y => 2}");
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(diagnostics.len(), 1, "got: {diagnostics:?}");
        assert!(diagnostics[0].message.contains("map literal"));
    }

    /// A lone module-level expression is the REPL result, not discarded — no lint.
    #[test]
    fn single_module_level_expression_not_flagged() {
        let module = parse_ok("1 + 2");
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// A lone literal in a method body is its return value — no lint warning.
    #[test]
    fn single_literal_in_method_no_lint() {
        let src = "Object subclass: Foo\n  bar => 42";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert!(
            diagnostics.is_empty(),
            "Expected no lint for single literal return value, got: {diagnostics:?}"
        );
    }

    /// A literal appearing as a non-last statement should produce a lint.
    #[test]
    fn literal_non_last_statement_emits_lint() {
        let src = "Object subclass: Foo\n  bar =>\n    42\n    self doSomething";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 lint for discarded literal, got: {diagnostics:?}"
        );
        assert_eq!(
            diagnostics[0].severity,
            Severity::Lint,
            "Expected Lint severity"
        );
        assert!(
            diagnostics[0].message.contains("literal"),
            "Expected 'literal' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// A string literal as a non-last statement should produce a lint.
    #[test]
    fn string_literal_non_last_emits_lint() {
        let src = "Object subclass: Foo\n  bar =>\n    \"hello\"\n    self doSomething";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 lint for discarded string literal, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Lint);
    }

    const OWN_OPERATORS: [&str; 13] = [
        "+", "-", "*", "/", "%", "**", "<", ">", "<=", ">=", ">>", "->", "++",
    ];

    /// The "pure expression" and "result is discarded" findings for `statement` in a method whose parameters
    /// are `n :: Integer`, `s :: String`, `t :: Tracer` (it writes a field in every
    /// one of [`OWN_OPERATORS`]), `m :: Number` and an untyped `u`.
    fn pure_expression_lints(statement: &str) -> Vec<String> {
        let own_operators = OWN_OPERATORS
            .map(|op| format!("  {op} other => self.log := other\n"))
            .concat();
        let module = parse_ok(&format!(
            "Actor subclass: Tracer\n  state: log = nil\n{own_operators}  \
             run: n :: Integer s: s :: String t: t :: Tracer m: m :: Number u: u =>\n    \
             {statement}\n    1\n"
        ));
        crate::semantic_analysis::analyse(&module)
            .diagnostics
            .iter()
            .filter(|d| {
                d.message.contains("this pure expression has no effect")
                    || d.category == Some(DiagnosticCategory::DiscardedUpdate)
            })
            .map(|d| format!("{:?}", d.severity))
            .collect()
    }

    #[test]
    fn operator_of_a_built_in_class_emits_lint() {
        for statement in [
            "3 ** 4",
            "n + 1",
            "n - 1",
            "n * 2.5",
            "n / 2",
            "n < 1",
            "n >= 1",
            "s < \"b\"",
            "#a <= #b",
            "$a > 1",
            "(n + 1) * n",
        ] {
            assert_eq!(pure_expression_lints(statement), ["Lint"], "{statement}");
        }
    }

    /// BT-6966: the class's own operator runs, and may do anything.
    #[test]
    fn operator_of_a_class_that_may_be_the_users_emits_no_lint() {
        for op in OWN_OPERATORS {
            // `self`, a typed receiver, `Number` (a user class can extend it),
            // an untyped receiver, and a number that hands over to its operand.
            for (left, right) in [
                ("self", "n"),
                ("t", "n"),
                ("m", "n"),
                ("u", "n"),
                ("n", "t"),
                ("n", "u"),
                ("m", "u"),
                ("2.5", "u"),
            ] {
                // `%` and `**` are never handed over, so a number's unused
                // result is reported (below).
                if matches!(op, "%" | "**") && matches!(left, "m" | "n" | "2.5") {
                    continue;
                }
                let statement = format!("{left} {op} {right}");
                let lints = pure_expression_lints(&statement);
                assert!(lints.is_empty(), "{statement}: {lints:?}");
            }
        }
    }

    /// `min:` and `max:` run `<` and `>`; `%` and `**` stay with the number.
    #[test]
    fn discarded_number_result_is_reported_when_no_user_method_can_run() {
        for statement in ["n max: u", "n min: t", "2.5 max: u", "m max: n"] {
            let lints = pure_expression_lints(statement);
            assert!(lints.is_empty(), "{statement}: {lints:?}");
        }
        for statement in ["n max: 1", "2.5 min: n", "2.5 ** u", "n % u"] {
            assert_eq!(pure_expression_lints(statement), ["Warning"], "{statement}");
        }
    }

    /// A message send with side effects (keyword send) should NOT produce a lint.
    #[test]
    fn effectful_send_no_lint() {
        let src = "Object subclass: Foo\n  bar =>\n    self doSomething\n    self doOtherThing";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert!(
            diagnostics.is_empty(),
            "Expected no lint for effectful sends, got: {diagnostics:?}"
        );
    }

    /// A literal inside a block in non-last position should produce a lint.
    #[test]
    fn literal_in_block_non_last_emits_lint() {
        let src = "Object subclass: Foo\n  bar => [42. self doSomething] value";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 lint for discarded literal in block, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Lint);
    }

    /// Multiple effect-free statements produce one lint each.
    #[test]
    fn multiple_effect_free_stmts_emit_multiple_lints() {
        let src = "Object subclass: Foo\n  bar =>\n    42\n    \"hello\"\n    self doSomething";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            2,
            "Expected 2 lints for two discarded literals, got: {diagnostics:?}"
        );
    }

    /// Module-level expressions ARE linted by default.
    #[test]
    fn module_level_effect_free_linted_by_default() {
        let src = "42.\nself doSomething";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 lint for discarded module-level literal, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Lint);
    }

    /// Module-level expressions NOT linted when opt-out flag is set.
    #[test]
    fn module_level_effect_free_skipped_with_flag() {
        let src = "42.\nself doSomething";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, true);
        assert!(
            diagnostics.is_empty(),
            "Expected no lint when skip_module_expression_lint is true, got: {diagnostics:?}"
        );
    }

    /// Standalone method definition: non-last literal triggers lint.
    #[test]
    fn standalone_method_effect_free_emits_lint() {
        let src = "Object subclass: Foo\nFoo >> bar =>\n  42\n  self doSomething";
        let module = parse_ok(src);
        assert_eq!(
            module.method_definitions.len(),
            1,
            "Expected 1 standalone method"
        );
        let mut diagnostics = Vec::new();
        check_effect_free_statements(&module, &TypeMap::new(), &mut diagnostics, false);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 lint for discarded literal in standalone method, got: {diagnostics:?}"
        );
    }

    // ── Redundant assignment tests ─────────────────────────────────────────────

    /// `x := x` at the top level emits a warning.
    #[test]
    fn redundant_assignment_top_level_warns() {
        let src = "x := 1.\nx := x";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for redundant assignment, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("Redundant assignment"),
            "Expected 'Redundant assignment' in message, got: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0].message.contains("x := x"),
            "Expected 'x := x' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `x := y` (different names) does NOT warn.
    #[test]
    fn non_redundant_assignment_no_warn() {
        let src = "x := 1.\ny := 2.\nx := y";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for non-redundant assignment, got: {diagnostics:?}"
        );
    }

    /// `x := x` inside a method body (using a parameter) emits a warning.
    #[test]
    fn redundant_assignment_in_method_warns() {
        let src = "Object subclass: Foo\n  withX: x => x := x";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for redundant assignment in method, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    /// `x := x` nested inside a block emits a warning.
    #[test]
    fn redundant_assignment_in_block_warns() {
        let src = "Object subclass: Foo\n  withX: x => [x := x] value";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for redundant assignment inside block, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    /// `self.x := self.x` (field access, not plain identifiers) does NOT trigger
    /// the redundant-assignment check (that's a separate concern).
    #[test]
    fn field_access_assignment_not_flagged_as_redundant() {
        let src = "Object subclass: Foo\n  state: x = 0\n  noOp => self.x := self.x";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no redundant-assignment warning for field access, got: {diagnostics:?}"
        );
    }

    /// `x := x` inside a standalone method definition warns.
    #[test]
    fn redundant_assignment_in_standalone_method_warns() {
        let src = "Object subclass: Foo\n  value => 1\nFoo >> withX: x => x := x";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_redundant_assignment(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for redundant assignment in standalone method, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    // ── Literal boolean condition tests ────────────────────────────────────────

    /// `true ifTrue: [42]` — condition always true, branch always taken.
    #[test]
    fn literal_true_if_true_warns() {
        let src = "true ifTrue: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for true ifTrue:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `true`"),
            "Expected 'always `true`' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `false ifFalse: [42]` — condition always false, branch always taken.
    #[test]
    fn literal_false_if_false_warns() {
        let src = "false ifFalse: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for false ifFalse:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `false`"),
            "Expected 'always `false`' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `true ifFalse: [42]` — condition always true, `ifFalse:` branch unreachable.
    #[test]
    fn literal_true_if_false_warns() {
        let src = "true ifFalse: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for true ifFalse:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `true`"),
            "Expected 'always `true`' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `false ifTrue: [42]` — condition always false, `ifTrue:` branch unreachable.
    #[test]
    fn literal_false_if_true_warns() {
        let src = "false ifTrue: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for false ifTrue:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `false`"),
            "Expected 'always `false`' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `true ifTrue: [1] ifFalse: [2]` — `ifFalse:` branch is dead code.
    #[test]
    fn literal_true_if_true_if_false_warns() {
        let src = "true ifTrue: [1] ifFalse: [2]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for true ifTrue:ifFalse:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `true`"),
            "Expected 'always `true`' in message, got: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0]
                .hint
                .as_ref()
                .is_some_and(|h| h.contains(WellKnownSelector::IfFalse.as_str())),
            "Expected hint to mention `ifFalse:`, got: {:?}",
            diagnostics[0].hint
        );
    }

    /// `false ifTrue: [1] ifFalse: [2]` — `ifTrue:` branch is dead code.
    #[test]
    fn literal_false_if_true_if_false_warns() {
        let src = "false ifTrue: [1] ifFalse: [2]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for false ifTrue:ifFalse:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `false`"),
            "Expected 'always `false`' in message, got: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0]
                .hint
                .as_ref()
                .is_some_and(|h| h.contains(WellKnownSelector::IfTrue.as_str())),
            "Expected hint to mention `ifTrue:`, got: {:?}",
            diagnostics[0].hint
        );
    }

    /// `(true) ifTrue: [42]` — a parenthesized literal condition warns too
    /// (`as_literal_bool` sees through parens; BT-4161).
    #[test]
    fn parenthesized_literal_true_if_true_warns() {
        let src = "(true) ifTrue: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for (true) ifTrue:, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("always `true`"),
            "Expected 'always `true`' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// A non-literal receiver does NOT trigger the warning.
    #[test]
    fn non_literal_receiver_no_warn() {
        let src = "x := true.\nx ifTrue: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for non-literal receiver, got: {diagnostics:?}"
        );
    }

    /// A non-boolean conditional selector does NOT trigger the warning.
    #[test]
    fn non_conditional_selector_no_warn() {
        let src = "true printString";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for non-conditional selector, got: {diagnostics:?}"
        );
    }

    /// Warning fires inside a method body.
    #[test]
    fn literal_bool_condition_in_method_warns() {
        let src = "Object subclass: Foo\n  run => true ifFalse: [42]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning inside method body, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    /// Warning fires inside a nested block.
    #[test]
    fn literal_bool_condition_in_block_warns() {
        let src = "Object subclass: Foo\n  run => [false ifTrue: [1]] value";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning inside nested block, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    /// Each message of a cascade on a literal boolean warns (BT-5025): the first
    /// is the folded plain send, the later one is judged against the shared receiver.
    #[test]
    fn literal_bool_cascade_warns_for_each_message() {
        let src = "true ifTrue: [1]; ifFalse: [2]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_literal_boolean_condition(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            2,
            "Expected one warning per cascade message, got: {diagnostics:?}"
        );
        assert!(diagnostics.iter().all(|d| d.severity == Severity::Warning));
        assert!(
            diagnostics
                .iter()
                .all(|d| d.message.contains("always `true`")),
            "Expected all messages to say 'always `true`', got: {diagnostics:?}"
        );
    }

    // ── Redundant `super initialize` tests ─────────────────────────────────────

    /// Helper: build module + class hierarchy from source for these tests.
    fn build_module_and_hierarchy(src: &str) -> (crate::ast::Module, ClassHierarchy) {
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        // Only treat parser Errors as hard failures — Warnings and Lint
        // diagnostics (e.g. redundant `.`, unattached doc comments) don't
        // invalidate the AST we need for the test.
        let hard_errs: Vec<_> = parse_diags
            .iter()
            .filter(|d| d.severity == Severity::Error)
            .collect();
        assert!(hard_errs.is_empty(), "Parse failed: {hard_errs:?}");
        let (hierarchy, _diags) = ClassHierarchy::build(&module);
        (module, hierarchy)
    }

    /// `super initialize` inside an Actor subclass `initialize` method warns.
    #[test]
    fn super_initialize_in_actor_initialize_warns() {
        let src = "Actor subclass: MyActor\n  initialize =>\n    super initialize.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("super initialize"),
            "Expected 'super initialize' in message, got: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0]
                .hint
                .as_ref()
                .is_some_and(|h| h.contains("auto-chains")),
            "Expected hint about auto-chaining, got: {:?}",
            diagnostics[0].hint
        );
    }

    /// `super foo` (different selector) inside `initialize` does NOT warn.
    #[test]
    fn super_other_selector_in_initialize_no_warn() {
        let src = "Actor subclass: MyActor\n  initialize =>\n    super foo.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for `super foo`, got: {diagnostics:?}"
        );
    }

    /// `super initialize` outside an `initialize` method does NOT warn.
    #[test]
    fn super_initialize_outside_initialize_no_warn() {
        let src = "Actor subclass: MyActor\n  start =>\n    super initialize.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for `super initialize` in non-initialize method, got: {diagnostics:?}"
        );
    }

    /// `super initialize` inside a non-actor class does NOT warn (no auto-chain).
    #[test]
    fn super_initialize_in_non_actor_no_warn() {
        let src = "Object subclass: MyObj\n  initialize =>\n    super initialize.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for non-actor class, got: {diagnostics:?}"
        );
    }

    /// `super initialize` nested inside a block (e.g. `[super initialize] value`)
    /// inside an Actor `initialize` method also warns.
    #[test]
    fn super_initialize_nested_in_block_warns() {
        let src =
            "Actor subclass: MyActor\n  initialize =>\n    [super initialize] value.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for nested super initialize, got: {diagnostics:?}"
        );
    }

    /// Standalone (Tonel-style) method definitions are also checked.
    #[test]
    fn super_initialize_in_standalone_method_warns() {
        let src = "Actor subclass: MyActor\n  value => 1\nMyActor >> initialize =>\n    super initialize.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        assert_eq!(module.method_definitions.len(), 1);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning in standalone method, got: {diagnostics:?}"
        );
    }

    /// `super initialize; foo` (cascade) — the folded first send
    /// `super initialize` still warns. The cascade itself is a compile error
    /// from the name resolver (BT-4251); this lint does not double-report it.
    #[test]
    fn super_initialize_in_cascade_warns() {
        let src = "Actor subclass: MyActor\n  initialize =>\n    super initialize; foo";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for cascade starting with super initialize, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
    }

    /// Class-side `class initialize: ...` (keyword) does NOT trigger the warning,
    /// because the unary `initialize` selector is required.
    #[test]
    fn class_keyword_initialize_no_warn() {
        let src =
            "Actor subclass: MyActor\n  class initialize: x =>\n    super initialize.\n    self";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_redundant_super_initialize(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings for class-side keyword initialize, got: {diagnostics:?}"
        );
    }

    // ── setUp drops field assignments tests ────────────────────────────────────

    /// `setUp` field-drop lint cases whose only assertion is the warning count:
    /// `(case, source, expected warnings, what the case shows)`. The case name
    /// is in the failure message.
    const SETUP_DROP_COUNT_CASES: &[(&str, &str, usize, &str)] = &[
        // A single `self.field := value` statement, with nothing after it — the
        // documented-as-working idiom (the last position is special-cased).
        // No warning.
        (
            "setup_single_field_assignment_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1",
            0,
            "Expected no warnings for setUp ending in self.field :=",
        ),
        // A trailing `super setUp` call after a field assignment also warns —
        // a breaking case worth calling out explicitly.
        (
            "setup_field_assignment_then_super_setup_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1.\n    super setUp",
            1,
            "Expected 1 warning for trailing super setUp",
        ),
        // Ending with an explicit trailing `self` after the extra statement —
        // the documented fix. No warning.
        (
            "setup_field_assignment_then_extra_then_self_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1.\n    extra := 2.\n    self",
            0,
            "Expected no warnings when setUp ends in explicit self",
        ),
        // Two field assignments in a row, ending in the second — still safe
        // (each field-assignment-in-last-position threads the full self).
        (
            "setup_two_field_assignments_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: a = nil\n  field: b = nil\n  setUp =>\n    self.a := 1.\n    self.b := 2",
            0,
            "Expected no warnings for two field assignments ending in the last",
        ),
        // The documented `self withCounter: ...` idiom as `setUp`'s sole/trailing
        // statement — its own return value already threads the updated self.
        // No warning.
        (
            "setup_with_selector_idiom_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: CounterTest\n  field: counter = nil\n  setUp =>\n    self withCounter: 1",
            0,
            "Expected no warnings for with*: idiom as the trailing statement",
        ),
        // Ending with an explicit trailing `self` after the extra statement
        // fixes the `with<Field>:` variant too. No warning.
        (
            "setup_with_field_send_then_extra_then_self_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: DbTest\n  field: db = nil\n  setUp =>\n    self withDb: 1.\n    Transcript show: \"ready\".\n    self",
            0,
            "Expected no warnings when setUp ends in explicit self",
        ),
        // A multi-`with*:` cascade used as the receiver of a further `with*:`
        // send is not self-producing either (it already lost a field), so a
        // `setUp` ending in that chain still warns.
        (
            "setup_with_field_send_on_multi_with_cascade_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: AbcTest\n  field: a = 0\n  field: b = 0\n  field: c = 0\n\
                   \n  setUp =>\n    (self withA: 1; withB: 2) withC: 3",
            1,
            "",
        ),
        // A cascade on `self` with exactly one `with*:` message, and that
        // message last, still evaluates to the updated self — no warning.
        (
            "setup_single_with_field_cascade_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: DbTest\n  field: db = nil\n\
                   \n  setUp =>\n    self reset; withDb: 2",
            0,
            "Expected no warnings for a single-with*: cascade ending setUp",
        ),
        // The nested form the hint suggests — no warning.
        (
            "setup_nested_with_field_form_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: CounterDbTest\n  field: counter = 0\n  field: db = nil\n\
                   \n  setUp =>\n    (self withCounter: 1) withDb: 2",
            0,
            "",
        ),
        // A single-`with*:` cascade, but followed by an unrelated trailing
        // statement — warns, since the cascade's self-preserving value is
        // discarded once something follows it.
        (
            "setup_with_field_cascade_then_unrelated_statement_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: CounterDbTest\n  field: counter = nil\n  field: db = nil\n\
                   \n  setUp =>\n    self reset; withDb: 2.\n    Transcript show: \"ready\"",
            1,
            "Expected 1 warning for a with*: cascade followed by an unrelated \
             statement",
        ),
        // Mixed `self.field := value` and `self with<Field>: value` sends in the
        // same body, ending in an unrelated statement — warns; either form
        // mutating a field earlier is enough to trigger the check.
        (
            "setup_mixed_field_assignment_and_with_field_send_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: MixedTest\n  field: counter = nil\n  field: db = nil\n\
                   \n  setUp =>\n    self.counter := 1.\n    self withDb: 2.\n    Transcript show: \"ready\"",
            1,
            "Expected 1 warning for mixed self.field := and with<Field>: sends",
        ),
        // Mixed forms ending in a `with<Field>:` send — no warning, since the
        // trailing `with<Field>:` send itself carries every earlier mutation
        // (both the `self.field :=` and the earlier `with*:`) forward as self.
        (
            "setup_mixed_field_assignment_and_with_field_send_ending_in_with_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: MixedTest\n  field: counter = nil\n  field: db = nil\n\
                   \n  setUp =>\n    self.counter := 1.\n    Transcript show: \"ready\".\n    self withDb: 2",
            0,
            "Expected no warnings when setUp ends in a with<Field>: send",
        ),
        // A `with:` send whose keyword part isn't capitalized after `with`
        // (e.g. a hypothetical `self with: x`) does not match the `with*:`
        // naming convention — no false positive from an unrelated `with:`
        // method.
        (
            "setup_bare_with_colon_send_not_recognized_as_with_star",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n\
                   \n  setUp =>\n    self.dashboard := 1.\n    self with: 2",
            1,
            "Expected 1 warning: trailing `self with: 2` isn't a with<Field>: \
             send, so it doesn't carry the earlier self.dashboard := forward",
        ),
        // A chained `with*:` send — `(self withA: x) withB: y` — where the
        // outer send's receiver is itself a `with<Field>:` send rather than
        // literal `self`. The chain's
        // overall value is still the fully updated self (each `with*:` send
        // returns self with its own field set), so this must NOT warn as
        // `setUp`'s trailing statement.
        (
            "setup_with_field_chain_two_deep_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ChainedTest\n  field: a = nil\n  field: b = nil\n\
                   \n  setUp =>\n    (self withA: 1) withB: 2",
            0,
            "Expected no warnings for a 2-deep with*: chain as the trailing statement",
        ),
        // The `|>` pipeline the warning's help suggests (ADR 0145 § 2),
        // `self withA: 1 |> withB: 2 |> withC: 3`, is the same nested chain, so
        // following the help must not warn.
        (
            "setup_with_field_pipeline_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ChainedTest\n  field: a = nil\n  field: b = nil\n  field: c = nil\n\
                   \n  setUp =>\n    self withA: 1 |> withB: 2 |> withC: 3",
            0,
            "Expected no warnings for a with*: pipeline as the trailing statement",
        ),
        // The same chain, 3 levels deep — `((self withA: x) withB: y) withC:
        // z` — confirming the recursive receiver check isn't hardcoded to a
        // single level of nesting.
        (
            "setup_with_field_chain_three_deep_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ChainedTest\n  field: a = nil\n  field: b = nil\n  field: c = nil\n\
                   \n  setUp =>\n    ((self withA: 1) withB: 2) withC: 3",
            0,
            "Expected no warnings for a 3-deep with*: chain as the trailing statement",
        ),
        // A 2-deep `with*:` chain followed by an unrelated trailing statement
        // still warns — the chain's self-preserving value is discarded once
        // something follows it, same trap as the single-send and cascade
        // forms.
        (
            "setup_with_field_chain_then_unrelated_statement_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ChainedTest\n  field: a = nil\n  field: b = nil\n\
                   \n  setUp =>\n    (self withA: 1) withB: 2.\n    Transcript show: \"ready\"",
            1,
            "Expected 1 warning for a with*: chain followed by an unrelated statement",
        ),
        // A 3+-message cascade whose `with<Field>:` sends are NOT last —
        // `self withCounter: 1; withDb: 2; log: "ready"`. The cascade's actual
        // value is `log:`'s result, not self (ADR 0067: a cascade evaluates to
        // its *last* message), so both `counter` and `db` are genuinely
        // dropped. Must warn — a naive `.any()` check over the cascade's
        // messages would wrongly see the `with<Field>:` sends and call this
        // self-preserving.
        (
            "setup_with_field_cascade_with_trailing_non_with_message_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: CounterDbTest\n  field: counter = nil\n  field: db = nil\n\
                   \n  setUp =>\n    self withCounter: 1; withDb: 2; log: \"ready\"",
            1,
            "Expected 1 warning: the cascade's last message is `log:`, not a \
             with<Field>: send, so counter/db are genuinely dropped",
        ),
        // A non-TestCase Value subclass with the identical shape does NOT warn
        // — this lint is scoped to `TestCase`'s documented setUp/threading
        // contract, not a general value-type rule.
        (
            "non_testcase_setup_no_warn",
            "Value subclass: Point\n  field: x = 0\n  setUp =>\n    self.x := 1.\n    extra := 2",
            0,
            "Expected no warnings for non-TestCase class",
        ),
        // A method named `setUp` with a keyword selector part (e.g.
        // `setUp:` — not the case in practice, but guards the unary-only match)
        // does not trigger the check on unrelated methods.
        (
            "other_method_named_differently_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  helper =>\n    self.dashboard := 1.\n    extra := 2",
            0,
            "Expected no warnings for a non-setUp method",
        ),
        // BT-3931: a trailing local bound (once) to a `with<Field>:` send holds
        // the updated self, so nothing is dropped.
        (
            "setup_trailing_local_holding_updated_self_no_warn",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    updated := self withDashboard: 1.\n    updated dashboard.\n    updated",
            0,
            "Expected no warnings for aliased updated self",
        ),
        // BT-3931: a local reassigned to a non-self value still warns.
        (
            "setup_trailing_local_reassigned_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    updated := self withDashboard: 1.\n    updated := 5.\n    updated",
            1,
            "",
        ),
        // BT-3931: a trailing local bound to a non-self value still warns.
        (
            "setup_trailing_local_non_self_warns",
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1.\n    other := 5.\n    other",
            1,
            "",
        ),
    ];

    #[test]
    fn setup_field_drop_warning_counts() {
        for &(case, src, expected, why) in SETUP_DROP_COUNT_CASES {
            let (module, hierarchy) = build_module_and_hierarchy(src);
            let mut diagnostics = Vec::new();
            check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
            assert_eq!(
                diagnostics.len(),
                expected,
                "[{case}] {why}; got: {diagnostics:?}"
            );
        }
    }

    /// The exact repro: a field assignment followed by an unrelated
    /// trailing statement — warns.
    #[test]
    fn setup_field_assignment_then_unrelated_statement_warns() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1.\n    extra := 2";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("silently dropped"),
            "Expected 'silently dropped' in message, got: {}",
            diagnostics[0].message
        );
    }

    // ── with*: chain variant of the same trap ──────────────────────────────────

    /// A single `with<Field>:` send followed by an unrelated trailing
    /// statement — the exact repro. Warns, same as the
    /// `self.field :=` form.
    #[test]
    fn setup_with_field_send_then_unrelated_statement_warns() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: DbTest\n  field: db = nil\n  setUp =>\n    self withDb: 1.\n    Transcript show: \"ready\"";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning for with<Field>: send followed by an unrelated \
             statement, got: {diagnostics:?}"
        );
        assert!(
            diagnostics[0].message.contains("silently dropped"),
            "Expected 'silently dropped' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Runs the type checker over `src`, then the `setUp` check over its
    /// diagnostics, as `analyse_full` does. Returns the `setUp` check's own
    /// diagnostics and the type checker's `cascade-drops-update` warnings.
    fn setup_lint_after_type_check(src: &str) -> (Vec<Diagnostic>, Vec<Diagnostic>) {
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut checker = crate::semantic_analysis::TypeChecker::new();
        checker.check_module(&module, &hierarchy);
        let mut diagnostics = checker.take_diagnostics();
        let before = diagnostics.len();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        let lint = diagnostics.split_off(before);
        let drops = diagnostics
            .into_iter()
            .filter(|d| d.category == Some(DiagnosticCategory::CascadeDropsUpdate))
            .collect();
        (lint, drops)
    }

    /// Asserts the `setUp` check stays silent on `src` because the type
    /// checker already reported `cascade-drops-update` there (BT-4573).
    fn assert_left_to_cascade_drops_update(src: &str) {
        let (lint, drops) = setup_lint_after_type_check(src);
        assert!(!drops.is_empty(), "expected cascade-drops-update to fire");
        assert!(lint.is_empty(), "expected no setUp warning, got: {lint:?}");
    }

    /// The verified ADR 0145 case: a cascade of two `with*:` messages to
    /// `self` as the sole statement. Every cascade message goes to the
    /// original `self`, so the cascade's value is `self withDb: 2` alone and
    /// `counter` is dropped. BT-4573: the type checker's
    /// `cascade-drops-update` warning reports this at `withCounter:`, so the
    /// `setUp` check stays silent rather than duplicate it.
    #[test]
    fn setup_two_with_field_cascade_left_to_cascade_drops_update() {
        assert_left_to_cascade_drops_update(
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
             TestCase subclass: CounterDbTest\n  field: counter = 0\n  field: db = nil\n\
             \n  setUp =>\n    self withCounter: 1; withDb: 2",
        );
    }

    /// Three `with*:` messages in one cascade — likewise left to
    /// `cascade-drops-update`.
    #[test]
    fn setup_three_with_field_cascade_left_to_cascade_drops_update() {
        assert_left_to_cascade_drops_update(
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
             TestCase subclass: AbcTest\n  field: a = 0\n  field: b = 0\n  field: c = 0\n\
             \n  setUp =>\n    self withA: 1; withB: 2; withC: 3",
        );
    }

    /// Two `with*:` messages separated by an unrelated cascade message, the
    /// last being a `with*:` — the first is still dropped, and
    /// `cascade-drops-update` reports it.
    #[test]
    fn setup_with_field_cascade_with_interleaved_message_left_to_cascade_drops_update() {
        assert_left_to_cascade_drops_update(
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
             TestCase subclass: AbTest\n  field: a = 0\n  field: b = 0\n\
             \n  setUp =>\n    self withA: 1; yourself; withB: 2",
        );
    }

    /// A cascade on a `with*:` chain receiver: `(self withA: 1) withB: 2;
    /// withC: 3` sends `withB:` and `withC:` to `self withA: 1`, so `b` is
    /// dropped — reported by `cascade-drops-update`.
    #[test]
    fn setup_with_field_cascade_on_chain_receiver_left_to_cascade_drops_update() {
        assert_left_to_cascade_drops_update(
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
             TestCase subclass: AbcTest\n  field: a = 0\n  field: b = 0\n  field: c = 0\n\
             \n  setUp =>\n    (self withA: 1) withB: 2; withC: 3",
        );
    }

    /// BT-4573: a trailing local bound once to a multi-`with*:` cascade is
    /// also left to `cascade-drops-update` (previously it drew the generic
    /// "last statement doesn't return the updated self" warning).
    #[test]
    fn setup_trailing_local_holding_multi_with_cascade_left_to_cascade_drops_update() {
        assert_left_to_cascade_drops_update(
            "Value subclass: TestCase\n  field: name = \"\"\n\n\
             TestCase subclass: AbTest\n  field: a = 0\n  field: b = 0\n\
             \n  setUp =>\n    updated := self withA: 1; withB: 2\n    updated",
        );
    }

    /// When the type checker did NOT report `cascade-drops-update` for a
    /// trailing multi-`with*:` cascade (it could not prove the drop — e.g. a
    /// hand-written `with*:` method with no `-> Self` annotation), the
    /// cascade is still not self-producing, so the generic warning fires.
    #[test]
    fn setup_multi_with_field_cascade_unreported_by_type_checker_warns() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: AbTest\n  field: a = 0\n  field: b = 0\n\
                   \n  setUp =>\n    self withA: 1; withB: 2";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1, "got: {diagnostics:?}");
        assert!(
            diagnostics[0].message.contains("silently dropped"),
            "got: {}",
            diagnostics[0].message
        );
    }

    /// A `cascade-drops-update` warning elsewhere in the method does not
    /// silence the check for a trailing multi-`with*:` cascade it does not
    /// sit inside.
    #[test]
    fn setup_cascade_drops_update_outside_trailing_cascade_does_not_silence() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: AbTest\n  field: a = 0\n  field: b = 0\n\
                   \n  setUp =>\n    self withA: 1; withB: 2";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = vec![
            Diagnostic::warning("elsewhere", Span::new(0, 1))
                .with_category(DiagnosticCategory::CascadeDropsUpdate),
        ];
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(diagnostics.len(), 2, "got: {diagnostics:?}");
    }

    /// A multi-`with*:` cascade followed by an unrelated trailing statement
    /// still warns: the trailing statement is the check's own trap,
    /// independent of the cascade.
    #[test]
    fn setup_multi_with_field_cascade_then_unrelated_statement_warns() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: AbTest\n  field: a = 0\n  field: b = 0\n\
                   \n  setUp =>\n    self withA: 1; withB: 2\n    Transcript show: \"ready\"";
        let (lint, drops) = setup_lint_after_type_check(src);
        assert!(!drops.is_empty(), "expected cascade-drops-update to fire");
        assert_eq!(lint.len(), 1, "got: {lint:?}");
        assert!(
            lint[0].message.contains("silently dropped"),
            "got: {}",
            lint[0].message
        );
    }

    /// Standalone (Tonel-style) `setUp` method definitions are also checked.
    #[test]
    fn setup_in_standalone_method_warns() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n\
                   \nThingTest >> setUp =>\n    self.dashboard := 1.\n    extra := 2";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        assert_eq!(module.method_definitions.len(), 1);
        let mut diagnostics = Vec::new();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 warning in standalone setUp method, got: {diagnostics:?}"
        );
    }

    /// The diagnostic has the `Lint` category and a hint pointing at the fix.
    #[test]
    fn setup_drops_field_diagnostic_has_hint_and_category() {
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\n\
                   TestCase subclass: ThingTest\n  field: dashboard = nil\n  setUp =>\n    self.dashboard := 1.\n    extra := 2";
        let (module, hierarchy) = build_module_and_hierarchy(src);
        let mut diagnostics = Vec::new();
        check_testcase_setup_drops_field_assignments(&module, &hierarchy, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].category, Some(DiagnosticCategory::Lint));
        assert!(
            diagnostics[0]
                .hint
                .as_ref()
                .is_some_and(|h| h.contains("self")),
            "Expected hint mentioning self, got: {:?}",
            diagnostics[0].hint
        );
    }

    // ── Redundant local-variable type annotation tests ─────────────────────────

    /// Helper: parse, type-check, and run the redundant-annotation lint.
    fn redundant_local_type_lints(src: &str) -> Vec<Diagnostic> {
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        let hard_errs: Vec<_> = parse_diags
            .iter()
            .filter(|d| d.severity == Severity::Error)
            .collect();
        assert!(hard_errs.is_empty(), "Parse failed: {hard_errs:?}");
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let type_map = crate::semantic_analysis::infer_types(&module, &hierarchy, None);
        let mut diagnostics = Vec::new();
        check_redundant_local_type_annotation(&module, &type_map, &mut diagnostics);
        diagnostics
    }

    /// Top-level: `x :: Counter := Counter new` — annotation is redundant.
    #[test]
    fn redundant_simple_annotation_with_new_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nx :: Counter := Counter new";
        let diags = redundant_local_type_lints(src);
        assert_eq!(
            diags.len(),
            1,
            "Expected 1 redundant-annotation lint, got: {diags:?}"
        );
        assert_eq!(diags[0].severity, Severity::Lint);
        assert_eq!(diags[0].category, Some(DiagnosticCategory::TypeAnnotation));
        assert!(
            diags[0].message.contains("Redundant type annotation"),
            "Expected 'Redundant type annotation' in message, got: {}",
            diags[0].message
        );
        assert!(
            diags[0].message.contains("Counter"),
            "Expected 'Counter' in message, got: {}",
            diags[0].message
        );
    }

    /// Inside a method: `c :: Counter := Counter new` — flagged.
    #[test]
    fn redundant_annotation_inside_method_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nObject subclass: Foo\n  build =>\n    c :: Counter := Counter new.\n    c";
        let diags = redundant_local_type_lints(src);
        assert_eq!(
            diags.len(),
            1,
            "Expected 1 redundant-annotation lint inside method, got: {diags:?}"
        );
    }

    /// `cfg :: #{#port => Integer} := Dictionary new` — a shape is a
    /// structured `InferredType::Shape` (ADR 0147), never the inferred `Dictionary`: NOT flagged.
    #[test]
    fn shape_annotation_not_flagged_as_redundant() {
        let src = "cfg :: #{#port => Integer} := Dictionary new";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Shape annotation must never be flagged, got: {diags:?}"
        );
    }

    /// `x :: Counter | Nil := nil` — Union annotation is load-bearing, NOT flagged.
    #[test]
    fn union_annotation_with_nil_rhs_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nx :: Counter | Nil := nil";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Union annotation (T | Nil) must never be flagged, got: {diags:?}"
        );
    }

    /// `x :: SuperType := SubType new` — annotation widens, NOT flagged.
    #[test]
    fn widening_annotation_not_flagged() {
        let src = "Object subclass: Animal\n  name => \"animal\"\n\nAnimal subclass: Dog\n  bark => \"woof\"\n\nx :: Animal := Dog new";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Widening annotation (Super := Sub) must not be flagged, got: {diags:?}"
        );
    }

    /// `self.x := Counter new` — field assignment has no user-facing annotation
    /// in this lint's scope and must not be flagged.
    #[test]
    fn field_assignment_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nObject subclass: Foo\n  state: c = nil\n  build =>\n    self.c := Counter new.\n    self";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Field assignment must not be flagged, got: {diags:?}"
        );
    }

    /// `x := Counter new` (no annotation) — nothing to flag.
    #[test]
    fn no_annotation_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nx := Counter new";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Bare `x := ...` (no annotation) must never be flagged, got: {diags:?}"
        );
    }

    /// State declarations carry their own annotation form (`state: x :: T = ...`)
    /// and are not flagged by this local-variable lint.
    #[test]
    fn state_declaration_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nObject subclass: Foo\n  state: c :: Counter = nil\n  build => self";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "State declarations are not local-variable assignments, got: {diags:?}"
        );
    }

    /// Method/block parameters with annotations are not local-variable
    /// assignments — never flagged.
    #[test]
    fn method_parameter_annotation_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nObject subclass: Foo\n  with: c :: Counter => c";
        let diags = redundant_local_type_lints(src);
        assert!(
            diags.is_empty(),
            "Method parameter annotation must not be flagged, got: {diags:?}"
        );
    }

    /// Hint should be present and mention `@expect type_annotation` for suppression.
    #[test]
    fn redundant_annotation_has_suppressible_hint() {
        let src = "Object subclass: Counter\n  count => 0\n\nx :: Counter := Counter new";
        let diags = redundant_local_type_lints(src);
        assert_eq!(diags.len(), 1);
        let hint = diags[0]
            .hint
            .as_ref()
            .expect("expected hint on redundant-annotation lint");
        assert!(
            hint.contains("@expect type_annotation"),
            "hint should mention @expect type_annotation, got: {hint}"
        );
    }

    /// `x :: Integer := 42` — literal RHS already has the matching type, flagged.
    #[test]
    fn redundant_annotation_with_literal_rhs_flagged() {
        let src = "x :: Integer := 42";
        let diags = redundant_local_type_lints(src);
        assert_eq!(
            diags.len(),
            1,
            "Expected 1 lint for `x :: Integer := 42`, got: {diags:?}"
        );
    }

    /// Multiple redundant assignments in the same method each trigger their own lint.
    #[test]
    fn multiple_redundant_annotations_each_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nObject subclass: Foo\n  build =>\n    a :: Counter := Counter new.\n    b :: Counter := Counter new.\n    a";
        let diags = redundant_local_type_lints(src);
        assert_eq!(
            diags.len(),
            2,
            "Expected one lint per redundant annotation, got: {diags:?}"
        );
    }

    // ── Narrowing local-variable type annotation tests (BT-4719) ───────────────

    fn narrowing_lints(src: &str) -> Vec<Diagnostic> {
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        let hard_errs: Vec<_> = parse_diags
            .iter()
            .filter(|d| d.severity == Severity::Error)
            .collect();
        assert!(hard_errs.is_empty(), "Parse failed: {hard_errs:?}");
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let type_map = crate::semantic_analysis::infer_types(&module, &hierarchy, None);
        let mut diagnostics = Vec::new();
        check_narrowing_local_type_annotation(&module, &type_map, &hierarchy, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn narrowing_dynamic_rhs_flagged() {
        let src = "Object subclass: Reader\n  read: opts :: Dictionary =>\n    n :: Integer := opts at: #max\n    n";
        let diags = narrowing_lints(src);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(diags[0].severity, Severity::Lint);
        assert_eq!(diags[0].category, Some(DiagnosticCategory::NarrowingCast));
        assert!(diags[0].message.contains("Integer"), "{}", diags[0].message);
    }

    #[test]
    fn narrowing_strict_subtype_of_known_rhs_flagged() {
        let src = "Object subclass: Animal\n  me => self\n\nAnimal subclass: Dog\n  bark => 1\n\nObject subclass: Zoo\n  pick =>\n    d :: Dog := Animal new\n    d";
        let diags = narrowing_lints(src);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(diags[0].message.contains("Animal"), "{}", diags[0].message);
    }

    #[test]
    fn narrowing_redundant_annotation_not_flagged() {
        let src = "Object subclass: Counter\n  count => 0\n\nx :: Counter := Counter new";
        assert!(narrowing_lints(src).is_empty());
    }

    #[test]
    fn narrowing_widening_annotation_not_flagged() {
        let src = "Object subclass: Foo\n  bar =>\n    status :: Integer | Nil := nil\n    status";
        assert!(narrowing_lints(src).is_empty());
    }

    #[test]
    fn narrowing_to_object_not_flagged() {
        let src = "Object subclass: Reader\n  read: opts :: Dictionary =>\n    n :: Object := opts at: #max\n    n";
        assert!(narrowing_lints(src).is_empty());
    }

    /// [`narrowing_lints`] with the module's own type aliases registered, as
    /// the real pipeline does (BT-4796).
    fn narrowing_lints_with_aliases(src: &str) -> Vec<Diagnostic> {
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        let hard_errs: Vec<_> = parse_diags
            .iter()
            .filter(|d| d.severity == Severity::Error)
            .collect();
        assert!(hard_errs.is_empty(), "Parse failed: {hard_errs:?}");
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let aliases = std::sync::Arc::new(
            crate::semantic_analysis::AliasRegistry::from_module_declarations(&module),
        );
        let (type_map, _) =
            crate::semantic_analysis::type_checker::infer_types_and_returns_with_registries(
                &module,
                &hierarchy,
                None,
                None,
                Some(aliases),
            );
        let mut diagnostics = Vec::new();
        check_narrowing_local_type_annotation(&module, &type_map, &hierarchy, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn narrowing_through_alias_flagged() {
        let src = "type Count = Integer\n\nObject subclass: Reader\n  read: opts :: Dictionary =>\n    n :: Count := opts at: #max\n    n";
        let diags = narrowing_lints_with_aliases(src);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert_eq!(diags[0].category, Some(DiagnosticCategory::NarrowingCast));
        assert!(diags[0].message.contains("Integer"), "{}", diags[0].message);
    }

    #[test]
    fn narrowing_through_alias_of_alias_flagged() {
        let src = "type Count = Integer\ntype Total = Count\n\nObject subclass: Reader\n  read: opts :: Dictionary =>\n    n :: Total := opts at: #max\n    n";
        assert_eq!(narrowing_lints_with_aliases(src).len(), 1);
    }

    #[test]
    fn narrowing_alias_to_known_superclass_rhs_flagged() {
        let src = "type Pet = Dog\n\nObject subclass: Animal\n  me => self\n\nAnimal subclass: Dog\n  bark => 1\n\nObject subclass: Zoo\n  pick =>\n    d :: Pet := Animal new\n    d";
        assert_eq!(narrowing_lints_with_aliases(src).len(), 1);
    }

    #[test]
    fn redundant_through_alias_not_flagged() {
        let src =
            "type Count = Integer\n\nObject subclass: Foo\n  bar =>\n    n :: Count := 42\n    n";
        assert!(narrowing_lints_with_aliases(src).is_empty());
    }

    #[test]
    fn widening_through_alias_not_flagged() {
        let src = "type MaybeInt = Integer | Nil\n\nObject subclass: Foo\n  bar =>\n    status :: MaybeInt := nil\n    status";
        assert!(narrowing_lints_with_aliases(src).is_empty());
    }

    #[test]
    fn alias_to_object_not_flagged() {
        let src = "type Anything = Object\n\nObject subclass: Reader\n  read: opts :: Dictionary =>\n    n :: Anything := opts at: #max\n    n";
        assert!(narrowing_lints_with_aliases(src).is_empty());
    }

    #[test]
    fn narrowing_object_rhs_flagged() {
        let src = "Object subclass: Reader\n  read: o :: Object =>\n    n :: Integer := o\n    n";
        let diags = narrowing_lints(src);
        assert_eq!(diags.len(), 1, "{diags:?}");
        assert!(diags[0].message.contains("Object"), "{}", diags[0].message);
    }

    // ── Stored loop condition (BT-6751) ───────────────────────────────────────

    fn stored_condition_warnings(source: &str) -> Vec<String> {
        let module = parse_ok(source);
        let mut diagnostics = Vec::new();
        check_stored_loop_condition(&module, &mut diagnostics);
        diagnostics
            .into_iter()
            .map(|d| d.message.to_string())
            .collect()
    }

    fn in_method(body: &str) -> String {
        format!("Object subclass: Foo\n  run: flag =>\n{body}\n")
    }

    #[test]
    fn stored_condition_reading_a_local_the_body_assigns_warns() {
        for source in [
            in_method("    x := 0.\n    c := [x < 3].\n    c whileTrue: [x := x + 1]"),
            in_method("    x := 0.\n    c := [x > 3].\n    c whileFalse: [x := x + 1]"),
            in_method(
                "    x := 0.\n    c := [x < 3].\n    c whileTrue: [flag ifTrue: [x := x + 1]]",
            ),
            in_method(
                "    x := 0.\n    flag ifTrue: [\n      c := [x < 3].\n      c whileTrue: [x := x + 1]\n    ]",
            ),
            "x := 0.\nc := [x < 3].\nc whileTrue: [x := x + 1]".to_string(),
        ] {
            let warnings = stored_condition_warnings(&source);
            assert_eq!(warnings.len(), 1, "{source}: {warnings:?}");
            assert!(warnings[0].contains("`c`") && warnings[0].contains("`x`"));
        }
    }

    #[test]
    fn a_condition_that_also_reads_something_live_warns_only_about_the_local() {
        let warnings = stored_condition_warnings(&in_method(
            "    x := 0.\n    c := [x < 3 and: [flag hasNext]].\n    c whileTrue: [x := x + 1]",
        ));
        assert_eq!(warnings.len(), 1, "{warnings:?}");
        assert!(warnings[0].contains("does not change what the condition reads"));
        assert!(!warnings[0].contains("cannot end"), "{warnings:?}");
    }

    #[test]
    fn stored_condition_that_can_end_or_is_unknown_is_silent() {
        for body in [
            // inline
            "    x := 0.\n    [x < 3] whileTrue: [x := x + 1]",
            // the body assigns nothing the condition reads
            "    x := 0.\n    n := 0.\n    c := [x < 3].\n    c whileTrue: [n := n + 1]",
            // the condition variable is reassigned in the body
            "    x := 0.\n    c := [x < 3].\n    c whileTrue: [x := x + 1. c := [x < 3]]",
            // the condition variable holds different things
            "    x := 0.\n    c := [x < 3].\n    flag ifTrue: [c := [false]].\n    c whileTrue: [x := x + 1]",
            // a parameter
            "    x := 0.\n    flag whileTrue: [x := x + 1]",
            // the body leaves the loop
            "    x := 0.\n    c := [x < 3].\n    c whileTrue: [x := x + 1. x > 2 ifTrue: [^x]]",
            // the condition assigns the local itself
            "    x := 0.\n    c := [x := x + 1. x < 3].\n    c whileTrue: [x := x + 1]",
            // the receiver is a block parameter, not the stored block
            "    x := 0.\n    c := [x < 3].\n    #(c) do: [:c | c whileTrue: [x := x + 1]]",
            // a block parameter of the same name
            "    x := 0.\n    c := [#(1) anySatisfy: [:x | x > 3]].\n    c whileTrue: [x := x + 1]",
        ] {
            let warnings = stored_condition_warnings(&in_method(body));
            assert!(warnings.is_empty(), "{body}: {warnings:?}");
        }
    }
}
