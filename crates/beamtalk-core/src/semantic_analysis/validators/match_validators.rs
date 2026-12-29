// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Match exhaustiveness validators.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Validates pattern match exhaustiveness for sealed types.

use super::structural_validators::unresolved_class_diagnostic;
use crate::ast::{
    Expression, ExpressionStatement, Identifier, MatchArm, MessageSelector, MethodDefinition,
    Module, Pattern,
};
use crate::ast::{first_invalid_guard_expr, is_guard_operator};
use crate::ast_walker::{walk_expression, walk_module};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::source_analysis::{Diagnostic, DiagnosticCategory};
use ecow::EcoString;
use std::collections::HashSet;

// ── Match exhaustiveness for sealed types ─────────────────────────────────────

/// Error when a `match:` on a sealed type omits a known constructor
/// variant and has no wildcard arm.
///
/// Only applies to stdlib sealed types with a known complete variant set
/// (Phase 1: `Result`). Wildcard `_` suppresses the check.
///
/// # Design: pattern-based, not type-based
///
/// Beamtalk is dynamically typed — there is no resolved scrutinee type available
/// at compile time. The check is therefore keyed on the *constructor patterns in
/// the arms*, not on the static type of the matched expression:
///
/// - If any arm contains a `Result ok:` or `Result error:` constructor pattern,
///   the programmer has asserted that the value can be a `Result`, and the check
///   requires full coverage (or a wildcard `_` escape hatch).
/// - If the scrutinee happens to be a non-`Result` value, using `Result`
///   constructor patterns on it is already a programmer error (the patterns will
///   never match at runtime). The exhaustiveness error is an additional signal
///   that coverage is incomplete; the wildcard `_` arm is the correct way to opt
///   out of the check.
pub(crate) fn check_match_exhaustiveness(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    walk_module(module, &mut |expr| {
        visit_match_exhaustiveness(expr, diagnostics);
    });
}

/// A `when:` guard compiles to a BEAM guard, which can only hold literals,
/// variables, parentheses and the comparison/arithmetic operators of
/// [`guard_operator_bif`]. Reject anything else here, with the span of the
/// offending sub-expression, so code generation never has to (BT-6659).
pub(crate) fn check_match_guard_expressions(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    walk_module(module, &mut |expr| {
        let Expression::Match { arms, .. } = expr else {
            return;
        };
        for guard in arms.iter().filter_map(|arm| arm.guard.as_ref()) {
            if let Some(diag) = guard_diagnostic(guard) {
                diagnostics.push(diag);
            }
        }
    });
}

/// The diagnostic for the first sub-expression of `expr` a guard cannot hold.
fn guard_diagnostic(expr: &Expression) -> Option<Diagnostic> {
    let bad = first_invalid_guard_expr(expr, is_guard_operator)?;
    Some(match bad {
        Expression::MessageSend {
            selector: MessageSelector::Binary(op),
            span,
            ..
        } => guard_error(
            format!("Operator `{op}` is not allowed in a `when:` guard."),
            *span,
        ),
        Expression::MessageSend { span, .. } => {
            guard_error("A `when:` guard cannot send a message.".to_string(), *span)
        }
        other => guard_error(
            "This expression is not allowed in a `when:` guard.".to_string(),
            other.span(),
        ),
    })
}

fn guard_error(message: String, span: crate::source_analysis::Span) -> Diagnostic {
    Diagnostic::error(message, span).with_hint(
        "A guard compiles to a BEAM guard: only literals, variables and comparison/arithmetic \
         operators (`>`, `<`, `>=`, `<=`, `=:=`, `/=`, `=/=`, `+`, `-`, `*`, `/`) are allowed. \
         Move the test into the arm body, or bind the value before `match:`."
            .to_string(),
    )
}

/// Returns all constructor selectors for a sealed stdlib type, or `None` if the
/// type is not a known sealed type (exhaustiveness check does not apply).
pub(crate) fn sealed_type_all_constructors(class: &str) -> Option<&'static [&'static str]> {
    match class {
        "Result" => Some(&["ok:", "error:"]),
        _ => None,
    }
}

/// Whether an unguarded `_` or variable arm matches every value, which
/// suppresses exhaustiveness checking. A guarded wildcard (`_ when: [cond] ->
/// body`) is conditional and does NOT guarantee coverage of the remaining
/// cases. Shared by every exhaustiveness check (pattern- and type-based).
pub(crate) fn has_unguarded_catch_all(arms: &[MatchArm]) -> bool {
    arms.iter().any(MatchArm::matches_every_value)
}

/// How far a sealed-constructor arm (`Result ok: <sub-pattern>`) covers its
/// variant (BT-5725).
///
/// Shared by the pattern-based [`check_match_exhaustiveness`] validator and the
/// type checker's `Result` coverage check, so both agree on which nested
/// patterns are irrefutable.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ConstructorArmCoverage<'a> {
    /// Every sub-pattern is a variable or `_`: the arm matches every value of
    /// the variant.
    Total,
    /// The single sub-pattern is a type pattern (`n :: Integer`). It covers the
    /// variant only when the scrutinee's type already guarantees that class;
    /// the pattern-based validator cannot see types, so it defers this case to
    /// the type checker.
    IfTypeGuarantees(&'a str),
    /// A literal, tuple, collection, nested constructor or `nil` sub-pattern:
    /// some values of the variant fall through.
    Refutable,
}

/// Classify a sealed-constructor arm's sub-patterns (BT-5725).
pub(crate) fn constructor_arm_coverage(
    keywords: &[(Identifier, Pattern)],
) -> ConstructorArmCoverage<'_> {
    match keywords {
        [(_, Pattern::Type { class, .. })] => {
            ConstructorArmCoverage::IfTypeGuarantees(class.name.as_str())
        }
        _ if keywords
            .iter()
            .all(|(_, p)| matches!(p, Pattern::Wildcard(_) | Pattern::Variable(_))) =>
        {
            ConstructorArmCoverage::Total
        }
        _ => ConstructorArmCoverage::Refutable,
    }
}

/// Visitor for match exhaustiveness.
fn visit_match_exhaustiveness(expr: &Expression, diagnostics: &mut Vec<Diagnostic>) {
    let Expression::Match { arms, span, .. } = expr else {
        return;
    };

    if has_unguarded_catch_all(arms) {
        return;
    }

    // Collect covered constructor selectors by class name.
    // Only unguarded arms count: a guarded constructor arm (`Result ok: v when: [v > 0] -> ...`)
    // is conditional and does not guarantee coverage of that variant.
    //
    // BT-5725: an arm covers its variant only when its nested patterns are
    // irrefutable. `Result ok: 0`, `Result ok: {a, b}` or `Result ok: (Result
    // ok: x)` leave other `ok:` values unmatched. A type pattern
    // (`Result ok: n :: Integer`) is counted here and proven (or reported) by
    // the type checker, which knows the scrutinee's type.
    // Each entry: (selector, arm covers every value of the variant).
    let mut used: std::collections::HashMap<&str, Vec<(String, bool)>> =
        std::collections::HashMap::new();
    for arm in arms {
        if arm.guard.is_some() {
            continue;
        }
        if let Pattern::Constructor {
            class, keywords, ..
        } = &arm.pattern
        {
            let selector: String = keywords.iter().map(|(kw, _)| kw.name.as_str()).collect();
            let covers = constructor_arm_coverage(keywords) != ConstructorArmCoverage::Refutable;
            used.entry(class.name.as_str())
                .or_default()
                .push((selector, covers));
        }
    }

    // For each sealed class with constructor arms, check that all variants are covered.
    let mut classes: Vec<_> = used.into_iter().collect();
    classes.sort_by_key(|(class_name, _)| *class_name);
    for (class_name, used_selectors) in &classes {
        let Some(all_selectors) = sealed_type_all_constructors(class_name) else {
            // Not a known sealed type — codegen already emits an error for unknown classes.
            continue;
        };

        let missing: Vec<&str> = all_selectors
            .iter()
            .copied()
            .filter(|sel| !used_selectors.iter().any(|(u, _)| u == *sel))
            .collect();
        let refutable_only: Vec<&str> = all_selectors
            .iter()
            .copied()
            .filter(|sel| {
                let arms_for: Vec<bool> = used_selectors
                    .iter()
                    .filter(|(u, _)| u == *sel)
                    .map(|(_, covers)| *covers)
                    .collect();
                !arms_for.is_empty() && !arms_for.iter().any(|c| *c)
            })
            .collect();

        if !refutable_only.is_empty() {
            let refutable_str = refutable_only.join(", ");
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Non-exhaustive match: on sealed type `{class_name}` — {refutable_str} \
                         {} only matched by a nested pattern that may not match every value.",
                        if refutable_only.len() == 1 {
                            "is"
                        } else {
                            "are"
                        }
                    ),
                    *span,
                )
                .with_hint(
                    "Add an arm that binds the whole value (e.g. `Result ok: v`), or a \
                     wildcard `_ ->` arm to handle remaining cases."
                        .to_string(),
                ),
            );
        }

        if !missing.is_empty() {
            let missing_str = missing.join(", ");
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Non-exhaustive match: on sealed type `{class_name}` — \
                         missing arm{}: {missing_str}.",
                        if missing.len() == 1 { "" } else { "s" }
                    ),
                    *span,
                )
                .with_hint(
                    "Add the missing arm(s), or add a wildcard `_ ->` arm to handle \
                     remaining cases."
                        .to_string(),
                ),
            );
        }
    }
}

// ── Assignment-in-match-arm footgun warning ─────────────────────────────────

/// Warn when a match arm body is an assignment (`:=`) to a local the method has
/// not bound yet.
///
/// Core Erlang `case` arm bodies are single expressions — `let` bindings
/// inside an arm do not escape to the enclosing scope.  A local assignment
/// like `result := "success"` inside a match arm, to a name nothing bound
/// before, silently evaluates to the RHS value without updating any variable
/// for code after the match.
///
/// The correct pattern is to capture the match result:
/// ```beamtalk
/// result := value match: [
///   #ok -> "success";
///   _ -> "default"
/// ]
/// ```
///
/// # Outer locals are not dead (BT-3947)
///
/// An assignment to a local the method already bound (a parameter, an earlier
/// assignment, a block parameter) writes that outer local, and a `match:` that
/// is a local-threading producer where it sits threads the write back (each arm
/// a `BranchArm` frame, ADR 0131 §2); where it is not one the ADR 0131 check
/// reports `match: arm writes outer local`. Either way this lint stays out of
/// it: "bound" is judged by source order over the method body, a conservative
/// approximation of the scope the ADR 0131 check tracks exactly.
///
/// # Local variables only
///
/// A `self.field := ...` arm body is not a dead assignment and does not
/// belong in this lint: in `Actor` context the mutation threads correctly
/// (codegen routes the arm through the same branch-merge an `ifTrue:`
/// branch's field write uses); in value-type context it reaches codegen and
/// is rejected there as `ValueSelfFieldAssignmentInMatchArm` rather than
/// silently no-op'd.
pub(crate) fn warn_assignment_in_match_arms(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    fn add_method<'a>(
        bodies: &mut Vec<(Vec<EcoString>, &'a [ExpressionStatement])>,
        method: &'a MethodDefinition,
    ) {
        bodies.push((
            method
                .parameters
                .iter()
                .map(|p| p.name.name.clone())
                .collect(),
            method.body.as_slice(),
        ));
    }
    let mut bodies: Vec<(Vec<EcoString>, &[ExpressionStatement])> = Vec::new();
    for method in module.all_methods() {
        add_method(&mut bodies, method);
    }
    bodies.push((Vec::new(), module.expressions.as_slice()));
    for (params, body) in bodies {
        let mut bound: HashSet<EcoString> = params.into_iter().collect();
        for stmt in body {
            walk_expression(&stmt.expression, &mut |expr| {
                visit_assignment_in_match_arm(expr, &mut bound, diagnostics);
            });
        }
    }
}

fn visit_assignment_in_match_arm(
    expr: &Expression,
    bound: &mut HashSet<EcoString>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match expr {
        Expression::Assignment { target, .. } => {
            if let Expression::Identifier(id) = target.as_ref() {
                bound.insert(id.name.clone());
            }
        }
        Expression::Block(block) => {
            bound.extend(block.parameters.iter().map(|p| p.name.clone()));
        }
        Expression::Match { arms, .. } => {
            for arm in arms {
                if let Expression::Assignment { target, span, .. } = &arm.body
                    && let Expression::Identifier(id) = target.as_ref()
                {
                    if bound.contains(&id.name) {
                        continue;
                    }
                    diagnostics.push(
                        Diagnostic::warning(
                            format!(
                                "Assignment to `{}` inside a match arm has no effect — \
                                     the variable is not updated after the match expression.",
                                id.name,
                            ),
                            *span,
                        )
                        .with_hint(format!(
                            "Capture the match result instead: `{} := value match: [...]`",
                            id.name,
                        ))
                        .with_category(DiagnosticCategory::DeadAssignment),
                    );
                }
            }
        }
        _ => {}
    }
}

// ── ADR 0107 Phase A: `Pattern::Type` class validation ──────────────────────

/// Stdlib primitives ADR 0107 Phase A explicitly names as supported
/// `Pattern::Type` classes (Decision §Phase A scope), each with its own
/// dedicated BIF-test codegen strategy once bindings/narrowing codegen lands.
///
/// These are exempted from the general hierarchy-based leaf check below:
/// several of them are *nominally* non-leaf in `ClassHierarchy` for reasons
/// that have nothing to do with runtime dispatch ambiguity — `Boolean` has
/// stdlib subclasses `True`/`False` (`stdlib/src/true.bt`,
/// `stdlib/src/false.bt`) purely to hang `ifTrue:`/`ifFalse:` double-dispatch
/// methods off of, not because a plain `true`/`false` atom carries any
/// distinguishing runtime tag — Phase A's `x :: Boolean` still means exactly
/// "is this value `'true'` or `'false'`", tested as one BIF-style guard, not
/// a class-tag test that could plausibly need Phase B's subclass dispatch.
/// This list is the authority for which primitives get that treatment; it is
/// intentionally not derived from the hierarchy (unlike the general leaf
/// check), because "is a Phase A primitive" and "is a hierarchy leaf" are
/// different questions that happen to coincide for ordinary user classes.
const PHASE_A_PRIMITIVE_CLASSES: &[&str] = &[
    "String",
    "Integer",
    "Float",
    "List",
    "Dictionary",
    "Boolean",
    "Symbol",
];

/// BT-4228: sealed, genuinely non-leaf classes whose entire subclass set is
/// closed and known to codegen, so `x :: Class` compiles to a constant-time
/// *subclass-aware* runtime test (agreeing with `isKindOf: Class`) without
/// ADR 0107 Phase B's general subclass dispatch. `Binary` is `sealed` and
/// `String` is its only subclass: `b :: Binary` matches a bare binary or a
/// `String` (`generate_type_pattern`'s `wrap_binary_test`).
///
/// Accepted by [`validate_type_pattern_class`] but deliberately *not* a
/// concrete leaf for [`is_concrete_leaf_class`]: a `Binary` scrutinee
/// member is conservatively excluded from closed-union exhaustiveness
/// reasoning. A `b :: Binary` arm still covers a `String` scrutinee member
/// there, because the residual `difference` is hierarchy-aware
/// (`String <: Binary`).
const SEALED_CLOSED_HIERARCHY_CLASSES: &[&str] = &["Binary"];

/// BT-4774: sealed leaf classes that exist only statically (BT-4717). At run
/// time a value of one of these types is a raw `Reference`, a `Pid` or a fd
/// tuple, and their routing rows have no class guard, so a `x :: EtsTid` arm
/// can never match. They are legal type-pattern classes but never closed
/// leaves: a `Symbol | EtsTid` scrutinee must not make exhaustiveness ask for
/// an arm that cannot match. Enforced against the routing table (rows that are
/// `dynamic_only` with no guard and a `RawTerm` representation, other than
/// `Character`) by a conformance test in `beamtalk-codegen`.
pub const STATIC_ONLY_HANDLE_CLASSES: &[&str] = &["EtsTid", "IoDevice", "ZlibStream"];

/// ADR 0107 Phase A: is `class_name` a concrete, exhaustively
/// enumerable leaf class in the exact sense `Pattern::Type` patterns already
/// require — the identical leaf check `validate_type_pattern_class`'s
/// "has subclasses" compile error enforces below, factored out so the
/// `Nil`/`Type`-pattern exhaustiveness residual computation in
/// `type_checker::inference` (`is_closed_leaf_type_union`) can never disagree
/// with what a `Type` pattern arm is legally allowed to test: a class this
/// function accepts is always one a `binding :: class_name` arm could
/// legally appear in. The converse does not hold for
/// [`SEALED_CLOSED_HIERARCHY_CLASSES`] (BT-4228): `b :: Binary` is a legal
/// arm, but a `Binary` scrutinee member is not a closed leaf.
///
/// `Character` is excluded (shares `Integer`'s runtime representation, no
/// distinguishing tag — see `validate_type_pattern_class`'s doc), and an
/// unresolved class name is conservatively rejected (an exhaustiveness
/// *gate* must not assume open-world unknowns are closed).
pub(crate) fn is_concrete_leaf_class(class_name: &str, hierarchy: &ClassHierarchy) -> bool {
    if class_name == "Character"
        || SEALED_CLOSED_HIERARCHY_CLASSES.contains(&class_name)
        || STATIC_ONLY_HANDLE_CLASSES.contains(&class_name)
    {
        return false;
    }
    if PHASE_A_PRIMITIVE_CLASSES.contains(&class_name) {
        return true;
    }
    if !hierarchy.has_class(class_name) {
        return false;
    }
    if hierarchy.is_supervisor_subclass(class_name)
        || hierarchy.is_dynamic_supervisor_subclass(class_name)
    {
        return false;
    }
    hierarchy.direct_subclasses(class_name).is_empty()
}

/// ADR 0107 Phase A: validate the class name in every
/// `Pattern::Type` (`binding :: ClassName`) arm of a `match:` expression,
/// including type patterns nested inside container patterns (`Tuple`,
/// `Array`, `List`, `Map`, `Constructor` keywords) — a `Pattern::Type` can
/// appear anywhere a sub-pattern can, not just as an arm's top-level pattern.
///
/// This is a semantic-analysis-stage check; codegen is
/// `generate_type_pattern`. Four checks, in order:
///
/// - **`Character`** is never accepted, known or not: it shares `Integer`'s
///   runtime representation with no distinct tag (ADR 0107 §Phase A scope),
///   so `x :: Character` could never be distinguished from `x :: Integer` at
///   runtime. (Unlike `Boolean`, above, `Character` genuinely cannot be
///   disambiguated from `Integer` by any runtime test — it compiles to a
///   plain Erlang integer, not merely a nominal hierarchy child.)
/// - **Static-only handle class** ([`STATIC_ONLY_HANDLE_CLASSES`], BT-4797) is
///   a `Warning`: no run-time value is tagged with it, so the arm can never
///   match.
/// - **Unknown class name** reuses the existing unresolved-class diagnostic
///   verbatim (ADR 0100) — same `Warning` severity, same
///   [`DiagnosticCategory::UnresolvedClass`] category, and the same
///   open-world gating (`report_unknown_names`) as
///   [`super::structural_validators::check_unresolved_classes`]: unless
///   unknown means undeclared, any class reference might be a not-yet-seen
///   cross-file dependency, so the check stays silent.
/// - **Non-leaf class** (has one or more subclasses) is accepted (BT-4319,
///   ADR 0107 Phase B): codegen emits a runtime `isKindOf:`-equivalent test.
///   An **abstract** class is an `Error` only when no subclass is visible,
///   since then no live instance can carry its tag. Classes in
///   [`PHASE_A_PRIMITIVE_CLASSES`] skip both checks (see its doc).
pub(crate) fn check_type_pattern_classes(
    module: &Module,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    report_unknown_names: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module(module, &mut |expr| {
        visit_type_pattern_classes(
            expr,
            hierarchy,
            protocol_registry,
            report_unknown_names,
            diagnostics,
        );
    });
}

fn visit_type_pattern_classes(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    report_unknown_names: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Expression::Match { arms, .. } = expr else {
        return;
    };

    for arm in arms {
        check_pattern_type_classes(
            &arm.pattern,
            hierarchy,
            protocol_registry,
            report_unknown_names,
            diagnostics,
        );
    }
}

/// Recursively finds every `Pattern::Type` in `pattern` (including ones
/// nested inside container sub-patterns) and validates its class name.
fn check_pattern_type_classes(
    pattern: &Pattern,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    report_unknown_names: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match pattern {
        Pattern::Type { class, .. } => {
            validate_type_pattern_class(
                class,
                hierarchy,
                protocol_registry,
                report_unknown_names,
                diagnostics,
            );
        }
        Pattern::Tuple { elements, .. } => {
            for elem in elements {
                check_pattern_type_classes(
                    elem,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::List { elements, tail, .. } => {
            for elem in elements {
                check_pattern_type_classes(
                    elem,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
            if let Some(tail_pat) = tail {
                check_pattern_type_classes(
                    tail_pat,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::Array { elements, rest, .. } => {
            for elem in elements {
                check_pattern_type_classes(
                    elem,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
            if let Some(rest_pat) = rest {
                check_pattern_type_classes(
                    rest_pat,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::Map { pairs, .. } => {
            for pair in pairs {
                check_pattern_type_classes(
                    &pair.value,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::Binary { segments, .. } => {
            for segment in segments {
                check_pattern_type_classes(
                    &segment.value,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::Constructor { keywords, .. } => {
            for (_, binding) in keywords {
                check_pattern_type_classes(
                    binding,
                    hierarchy,
                    protocol_registry,
                    report_unknown_names,
                    diagnostics,
                );
            }
        }
        Pattern::Wildcard(_) | Pattern::Literal(_, _) | Pattern::Variable(_) | Pattern::Nil(_) => {}
    }
}

fn validate_type_pattern_class(
    class: &Identifier,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    report_unknown_names: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let class_name = class.name.as_str();

    // `Character` shares `Integer`'s runtime representation (no distinct
    // tag) — never valid in a type pattern, regardless of whether it
    // resolves in the hierarchy.
    if class_name == "Character" {
        diagnostics.push(
            Diagnostic::error(
                "`Character` is not supported in a type pattern — it shares `Integer`'s \
                 runtime representation with no distinct tag, so `x :: Character` can never \
                 be distinguished from `x :: Integer` at runtime"
                    .to_string(),
                class.span,
            )
            .with_hint("Use `x :: Integer` instead.".to_string())
            .with_category(DiagnosticCategory::Type),
        );
        return;
    }

    // BT-4797: a static-only handle class (`STATIC_ONLY_HANDLE_CLASSES`) is
    // a legal type-pattern class, but no run-time value is ever tagged with
    // it, so the arm can never match. Advisory only.
    if STATIC_ONLY_HANDLE_CLASSES.contains(&class_name) {
        diagnostics.push(
            Diagnostic::warning(
                format!(
                    "`{class_name}` exists only statically; a `{class_name}` type-pattern arm \
                     can never match"
                ),
                class.span,
            )
            .with_hint(
                "At run time the value is its raw underlying Erlang term, not tagged with \
                 this class. Use a `_` arm, or match on the underlying representation."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type),
        );
        return;
    }

    // Phase A's explicitly-named primitives are always valid — see
    // `PHASE_A_PRIMITIVE_CLASSES`'s doc for why they skip the leaf check.
    // `SEALED_CLOSED_HIERARCHY_CLASSES` (BT-4228) are non-leaf but their
    // closed subclass set compiles to a subclass-aware test.
    if PHASE_A_PRIMITIVE_CLASSES.contains(&class_name)
        || SEALED_CLOSED_HIERARCHY_CLASSES.contains(&class_name)
    {
        return;
    }

    // `Nil` is a legacy alias for the nil class (`UndefinedObject`)
    // recognised in annotation position (`structural_validators`'s
    // `BUILTIN_CLASS_NAMES`), but — unlike `UndefinedObject` itself — it has
    // no entry in `ClassHierarchy` to resolve against, so it would
    // otherwise trip the unresolved-class check below despite being a
    // codegen-supported (`generate_type_pattern`'s exact-atom-match
    // branch), always-valid type-pattern class name.
    if class_name == "Nil" {
        return;
    }

    if !hierarchy.has_class(class_name) {
        // Unknown class — reuse the existing unresolved-class diagnostic
        // (ADR 0100) verbatim, gated the same way as
        // `check_unresolved_classes`: open-world assumption when the
        // whole project is not known. `package@Name` is
        // `check_type_name_packages`'s.
        if report_unknown_names && class.package.is_none() && !hierarchy.is_declared(class_name) {
            diagnostics.push(unresolved_class_diagnostic(
                class_name,
                hierarchy,
                protocol_registry,
                class.span,
            ));
        }
        return;
    }

    // `Supervisor`/`DynamicSupervisor` subclasses reference a
    // supervisor process, tagged `{'beamtalk_supervisor', ClassName, Module,
    // Pid}` at runtime (`beamtalk_supervisor.erl`) — a third shape distinct
    // from both the tagged-map (`Value`/`Object`) and actor-tuple
    // (`'beamtalk_object'`) strategies. `generate_type_pattern`'s
    // `class_arm_test` handles this shape directly for a
    // concrete leaf subclass. The abstract bases themselves (`Supervisor`,
    // `DynamicSupervisor`) are accepted below only when a subclass is visible
    // (they then use the runtime kind-of test); with none, they are rejected
    // since no live instance ever carries the abstract class's own tag.

    // BT-4319 (ADR 0107 Phase B): a class with subclasses is accepted. The
    // arm compiles to a runtime `isKindOf:`-equivalent test
    // (`generate_type_pattern`'s `kind_of_call`), so subclass instances
    // match and the answer tracks the live hierarchy (open world, hot reload).
    // This also covers abstract bases such as `Supervisor` and an abstract
    // `HTTPError`: their subclasses' instances match.
    if !hierarchy.direct_subclasses(class_name).is_empty() {
        return;
    }

    // Abstract class with no visible subclass — no live instance is ever
    // tagged with an abstract class's own name, so this is rejected rather
    // than silently generating a class-tag test that can never match (stdlib's
    // own `Supervisor`/`DynamicSupervisor` have no concrete `subclass:` in
    // `src/`).
    if hierarchy.is_abstract(class_name) {
        diagnostics.push(
            Diagnostic::error(
                format!("`{class_name}` is abstract; type patterns require a concrete subclass"),
                class.span,
            )
            .with_hint(
                "Match on a concrete subclass instead, or use `isKindOf:` guard clauses."
                    .to_string(),
            )
            .with_category(DiagnosticCategory::Type),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn guard_diags(src: &str) -> Vec<Diagnostic> {
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_guard_expressions(&module, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn guard_with_send_is_a_spanned_diagnostic() {
        for guard in ["m type =:= \"b\"", "m isNil", "m at: 1 put: 2", "m foo > 1"] {
            let src = format!("x match: [m when: [{guard}] -> 1; _ -> 0]");
            let diags = guard_diags(&src);
            assert_eq!(diags.len(), 1, "{src}: {diags:?}");
            assert!(diags[0].hint.is_some(), "{src}");
            assert!(diags[0].span.end() > diags[0].span.start(), "{src}");
        }
    }

    #[test]
    fn parse_error_node_in_guard_adds_no_second_diagnostic() {
        let error = Expression::Error {
            message: "bad".into(),
            span: crate::source_analysis::Span::new(0, 1),
        };
        assert!(guard_diagnostic(&error).is_none());
    }

    #[test]
    fn comparison_and_arithmetic_guards_are_accepted() {
        let src = "x match: [n when: [(n + 1) > 2] -> 1; n when: [n =:= 3] -> 2; _ -> 0]";
        assert!(guard_diags(src).is_empty());
    }

    use crate::source_analysis::Severity;
    use crate::source_analysis::lex_with_eof;
    use crate::source_analysis::parse;
    use crate::test_helpers::test_support::parse_ok;

    // ── BT-5725: refutable nested patterns do not cover a `Result` variant ────

    fn exhaustiveness_diags(src: &str) -> Vec<Diagnostic> {
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn result_refutable_nested_pattern_does_not_cover_variant() {
        for ok_pattern in ["0", "\"x\"", "#done", "{a, b}", "{#id, n}", "#{#k => v}"] {
            for keyword in ["match:", "matchExhaustive:"] {
                let src =
                    format!("r {keyword} [Result ok: {ok_pattern} -> [1]; Result error: _ -> [0]]");
                let diags = exhaustiveness_diags(&src);
                assert_eq!(diags.len(), 1, "{src}: {diags:?}");
                assert_eq!(diags[0].severity, Severity::Error, "{src}");
                assert!(
                    diags[0].message.contains("ok:") && diags[0].message.contains("nested pattern"),
                    "{src}: {diags:?}"
                );
            }
        }
    }

    #[test]
    fn result_refutable_arm_plus_irrefutable_arm_covers_variant() {
        let diags = exhaustiveness_diags(
            "r match: [Result ok: 0 -> [1]; Result ok: v -> [v]; Result error: _ -> [0]]",
        );
        assert!(diags.is_empty(), "{diags:?}");
    }

    #[test]
    fn result_refutable_error_arm_and_missing_ok_both_reported() {
        let diags = exhaustiveness_diags("r match: [Result error: #timeout -> [0]]");
        assert_eq!(diags.len(), 2, "{diags:?}");
        assert!(diags.iter().any(|d| d.message.contains("missing arm")));
        assert!(diags.iter().any(|d| d.message.contains("nested pattern")));
    }

    /// A type pattern is proven (or reported) by the type checker, which
    /// knows the scrutinee's type; the pattern validator leaves it alone.
    #[test]
    fn result_type_pattern_is_deferred_to_the_type_checker() {
        let diags = exhaustiveness_diags(
            "r match: [Result ok: n :: Integer -> [n]; Result error: _ -> [0]]",
        );
        assert!(diags.is_empty(), "{diags:?}");
    }

    // ── BT-4797: static-only handle classes in type patterns ──────────────────

    fn type_pattern_diags(src: &str) -> Vec<Diagnostic> {
        let module = parse_ok(src);
        let hierarchy = ClassHierarchy::with_builtins();
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            false,
            &mut diagnostics,
        );
        diagnostics
    }

    /// One warning per static-only handle class, read from the shared list.
    #[test]
    fn static_only_handle_type_pattern_warns_never_matches() {
        for handle in STATIC_ONLY_HANDLE_CLASSES {
            let diags = type_pattern_diags(&format!("x match: [h :: {handle} -> [h]; _ -> [0]]"));
            assert_eq!(diags.len(), 1, "{handle}: {diags:?}");
            assert_eq!(diags[0].severity, Severity::Warning, "{handle}");
            assert!(diags[0].message.contains(handle), "{handle}");
            assert!(diags[0].message.contains("can never match"), "{handle}");
        }
    }

    /// A handle class nested in a container pattern warns too.
    #[test]
    fn static_only_handle_nested_type_pattern_warns() {
        let diags = type_pattern_diags("x match: [{#ok, h :: EtsTid} -> [h]; _ -> [0]]");
        assert_eq!(diags.len(), 1, "{diags:?}");
    }

    /// Other classes stay silent.
    #[test]
    fn non_handle_type_pattern_does_not_warn_never_matches() {
        let diags =
            type_pattern_diags("x match: [n :: Integer -> [n]; s :: String -> [s]; _ -> [0]]");
        assert!(diags.is_empty(), "{diags:?}");
    }

    /// `isKindOf:` is not a type pattern and is not checked.
    #[test]
    fn static_only_handle_is_kind_of_does_not_warn() {
        for handle in STATIC_ONLY_HANDLE_CLASSES {
            let diags = type_pattern_diags(&format!("x isKindOf: {handle}"));
            assert!(diags.is_empty(), "{handle}: {diags:?}");
        }
    }

    // ── Match exhaustiveness for sealed types ─────────────────────────────────

    /// Missing `error:` arm without wildcard → compile error.
    #[test]
    fn match_exhaustiveness_result_missing_error_arm_is_error() {
        let src = "(Result ok: 42) match: [Result ok: v -> [v + 1]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for missing error: arm, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("error:"),
            "Expected 'error:' in message, got: {}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0].message.contains("Result"),
            "Expected 'Result' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Missing `ok:` arm without wildcard → compile error.
    #[test]
    fn match_exhaustiveness_result_missing_ok_arm_is_error() {
        let src = "(Result error: #x) match: [Result error: e -> [e]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for missing ok: arm, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("ok:"),
            "Expected 'ok:' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Both arms present → no error.
    #[test]
    fn match_exhaustiveness_result_both_arms_no_error() {
        let src = "r match: [Result ok: v -> [v]; Result error: e -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error when both Result arms present, got: {diagnostics:?}"
        );
    }

    /// An unguarded variable catch-all (`other -> ...`) also suppresses the check.
    #[test]
    fn match_exhaustiveness_variable_catch_all_suppresses_check() {
        let src = "r match: [Result ok: v -> [v]; other -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// Wildcard arm suppresses exhaustiveness check.
    #[test]
    fn match_exhaustiveness_wildcard_suppresses_check() {
        let src = "r match: [Result ok: v -> [v]; _ -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error when wildcard present, got: {diagnostics:?}"
        );
    }

    /// Non-sealed type match (no constructor patterns) → no error.
    #[test]
    fn match_exhaustiveness_non_constructor_match_no_error() {
        let src = "x match: [1 -> [#one]; 2 -> [#two]; _ -> [#other]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for non-constructor match, got: {diagnostics:?}"
        );
    }

    /// Non-Result scrutinee with a Result constructor arm still triggers the check.
    ///
    /// Using `Result ok:` on a non-Result value is itself a programmer error
    /// (the pattern will never match at runtime). The exhaustiveness error fires
    /// as an additional signal; the programmer should add a wildcard `_` arm
    /// or cover all Result variants.
    ///
    /// This test pins the pattern-based (not type-based) boundary: the check is
    /// keyed on which constructor patterns appear in the arms, not on the static
    /// type of the scrutinee expression.
    #[test]
    fn match_exhaustiveness_non_result_scrutinee_with_result_arm_is_error() {
        let src = "42 match: [Result ok: v -> v]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error when Result constructor arm appears with non-Result scrutinee, \
             got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("error:"),
            "Expected 'error:' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Exhaustiveness check fires inside a method body.
    #[test]
    fn match_exhaustiveness_fires_inside_method() {
        let src = "Object subclass: Foo\n  run: r => r match: [Result ok: v -> [v]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error inside method, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
    }

    /// Guarded wildcard does NOT suppress exhaustiveness — the guard means it
    /// won't always match, so missing variants are still uncovered.
    #[test]
    fn match_exhaustiveness_guarded_wildcard_does_not_suppress() {
        let src = "r match: [Result ok: v -> [v]; _ when: [true] -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error: guarded wildcard should not suppress exhaustiveness, \
             got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("error:"),
            "Expected 'error:' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Guarded constructor arm does NOT count as coverage — the guard means
    /// it won't match when the guard is false.
    #[test]
    fn match_exhaustiveness_guarded_constructor_arm_not_counted() {
        let src = "r match: [Result ok: v when: [v > 0] -> [v]; Result error: e -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error: guarded ok: arm should not count as full ok: coverage, \
             got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("ok:"),
            "Expected 'ok:' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Unguarded wildcard still suppresses exhaustiveness.
    #[test]
    fn match_exhaustiveness_unguarded_wildcard_still_suppresses() {
        let src = "r match: [Result ok: v -> [v]; _ -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error: unguarded wildcard should suppress check, got: {diagnostics:?}"
        );
    }

    /// Unguarded constructor arm still counts as coverage.
    #[test]
    fn match_exhaustiveness_unguarded_constructor_arm_counts() {
        let src = "r match: [Result ok: v -> [v]; Result error: _ -> [0]]";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        check_match_exhaustiveness(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error: both unguarded arms present, got: {diagnostics:?}"
        );
    }

    // ── Assignment-in-match-arm footgun warning ─────────────────────────────

    /// Local assignment inside a match arm body → warning.
    #[test]
    fn assignment_in_match_arm_warns() {
        let src = r#"x match: [#ok -> result := "yes"; _ -> result := "no"]"#;
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        warn_assignment_in_match_arms(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            2,
            "Expected 2 warnings (one per arm), got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert!(
            diagnostics[0].message.contains("result"),
            "Expected variable name in message, got: {}",
            diagnostics[0].message
        );
    }

    /// A `self.field :=` arm body is NOT a dead assignment and must not
    /// warn. In `Actor` context codegen threads it correctly (same
    /// branch-merge an `ifTrue:` branch's field write uses); in value-type
    /// context it is a hard codegen rejection
    /// (`CodeGenError::ValueSelfFieldAssignmentInMatchArm`), not a silent
    /// no-op. Either way this lint would be wrong.
    #[test]
    fn self_field_assignment_in_match_arm_does_not_warn() {
        let src = "Actor subclass: Probe\n  state: total = 0\n\n  bump: v =>\n    v match: [1 -> self.total := self.total + 10; _ -> self.total := self.total + 1]\n    self.total\n";
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        warn_assignment_in_match_arms(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no dead-assignment warning for a `self.field :=` match arm, got: {diagnostics:?}"
        );
    }

    /// No assignment in match arm → no warning.
    #[test]
    fn no_assignment_in_match_arm_no_warning() {
        let src = r#"x match: [#ok -> "yes"; _ -> "no"]"#;
        let module = parse_ok(src);
        let mut diagnostics = Vec::new();
        warn_assignment_in_match_arms(&module, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warnings, got: {diagnostics:?}"
        );
    }

    /// Regression test: referencing a `Pattern::Type` binding in its own arm
    /// body must not raise a spurious "Undefined variable" error. The
    /// binding is registered in `pattern_bindings.rs` even though narrowing
    /// its type to `class` is a separate, later concern.
    #[test]
    fn type_pattern_binding_is_not_undefined_variable() {
        let src = "Object subclass: Foo\n  test: x =>\n    x match: [path :: String -> path; _ -> \"\"]\n";
        let tokens = lex_with_eof(src);
        let (module, parse_diags) = parse(tokens);
        assert!(parse_diags.is_empty(), "parse diags: {parse_diags:?}");
        let result = crate::semantic_analysis::analyse(&module);
        assert!(
            !result
                .diagnostics
                .iter()
                .any(|d| d.message.contains("Undefined variable")),
            "Expected no undefined-variable error for a Pattern::Type binding, got: {:?}",
            result.diagnostics
        );
    }

    // ── ADR 0107 Phase A: `Pattern::Type` class validation ───────────────────

    fn hierarchy_for(src: &str) -> (crate::ast::Module, ClassHierarchy) {
        let module = crate::test_helpers::test_support::parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        (module, hierarchy)
    }

    /// A known leaf stdlib class (`String`) → no diagnostics.
    #[test]
    fn type_pattern_known_leaf_class_no_diagnostics() {
        let (module, hierarchy) = hierarchy_for("x match: [s :: String -> s; _ -> \"\"]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for a known leaf class, got: {diagnostics:?}"
        );
    }

    /// `Integer` is a known Phase A primitive even though `Character` is a
    /// nominal `Integer subclass:` in the stdlib — `PHASE_A_PRIMITIVE_CLASSES`
    /// exempts it from the general hierarchy-based leaf check.
    #[test]
    fn type_pattern_integer_not_flagged_non_leaf() {
        let (module, hierarchy) = hierarchy_for("x match: [n :: Integer -> n; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for Integer, got: {diagnostics:?}"
        );
    }

    /// `Boolean` is an explicitly-named Phase A primitive (ADR 0107 Decision
    /// §Phase A scope) even though it has nominal stdlib subclasses `True`/
    /// `False` (`stdlib/src/true.bt`, `stdlib/src/false.bt`) — those exist to
    /// hang `ifTrue:`/`ifFalse:` double-dispatch methods off of, not because
    /// `true`/`false` atoms carry a distinguishing runtime tag. Regression
    /// test for the bug where a naive hierarchy-only leaf check would wrongly
    /// reject `x :: Boolean` as non-leaf.
    #[test]
    fn type_pattern_boolean_not_flagged_non_leaf() {
        let (module, hierarchy) = hierarchy_for("x match: [b :: Boolean -> b; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for Boolean, got: {diagnostics:?}"
        );
    }

    /// BT-4228: `Binary` has a subclass (`String`) but is sealed with a
    /// closed subclass set, so `b :: Binary` is accepted (subclass-aware
    /// codegen) — yet it is still not a concrete leaf for closed-union
    /// exhaustiveness reasoning.
    #[test]
    fn type_pattern_binary_accepted_but_not_concrete_leaf() {
        let (module, hierarchy) = hierarchy_for("x match: [b :: Binary -> b; _ -> 0]");
        assert!(
            !hierarchy.direct_subclasses("Binary").is_empty(),
            "precondition: Binary has a subclass (String)"
        );
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for Binary, got: {diagnostics:?}"
        );
        assert!(!is_concrete_leaf_class("Binary", &hierarchy));
    }

    /// BT-4228: `wrap_binary_test` lowers `b :: Binary` to exactly two runtime
    /// shapes (a bare binary or the `String` tag). That agrees with
    /// `isKindOf: Binary` only while `Binary` is sealed and its whole subtree
    /// is `{Binary, String}`. A new stdlib subclass must fail here first.
    #[test]
    fn sealed_closed_hierarchy_binary_subtree_is_exactly_string() {
        let (_module, hierarchy) = hierarchy_for("x");
        assert!(
            hierarchy.get_class("Binary").is_some_and(|c| c.is_sealed),
            "Binary must be sealed for `:: Binary` to be a closed two-shape test"
        );
        assert_eq!(
            hierarchy.direct_subclasses("Binary"),
            vec![EcoString::from("String")],
            "`:: Binary` codegen assumes String is Binary's only subclass"
        );
        assert!(
            hierarchy.get_class("String").is_some_and(|c| c.is_sealed),
            "String must be sealed so no package can add a third `:: Binary` shape"
        );
        assert!(
            hierarchy.direct_subclasses("String").is_empty(),
            "`:: Binary` codegen assumes String has no subclasses"
        );
    }

    /// Unknown class name, cross-file metadata loaded → reuses the existing
    /// unresolved-class diagnostic (ADR 0100) verbatim.
    #[test]
    fn type_pattern_unknown_class_warns_when_cross_file_loaded() {
        let (module, hierarchy) = hierarchy_for("x match: [s :: Sting -> s; _ -> \"\"]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 diagnostic for unknown class, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        assert_eq!(
            diagnostics[0].category,
            Some(DiagnosticCategory::UnresolvedClass)
        );
        assert!(diagnostics[0].message.contains("Sting"));
    }

    /// Unknown class name, no cross-file metadata → silent (open-world
    /// policy, same gating as `check_unresolved_classes`).
    #[test]
    fn type_pattern_unknown_class_silent_without_cross_file() {
        let (module, hierarchy) = hierarchy_for("x match: [s :: Sting -> s; _ -> \"\"]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            false,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics without cross-file metadata, got: {diagnostics:?}"
        );
    }

    /// A class with subclasses is accepted (BT-4319, ADR 0107 Phase B): the
    /// arm compiles to a subclass-aware runtime test.
    #[test]
    fn type_pattern_non_leaf_class_is_accepted() {
        let (module, hierarchy) = hierarchy_for(
            "Object subclass: Shape\nShape subclass: Circle\nx match: [s :: Shape -> s; _ -> 0]",
        );
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for a non-leaf class, got: {diagnostics:?}"
        );
    }

    /// An abstract class that has subclasses is accepted too: their
    /// instances match (`Error subclass: HTTPError` style hierarchies).
    #[test]
    fn type_pattern_abstract_non_leaf_class_is_accepted() {
        let (module, hierarchy) = hierarchy_for(
            "abstract Object subclass: Shape\nShape subclass: Circle\nx match: [s :: Shape -> s; _ -> 0]",
        );
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for an abstract non-leaf class, got: {diagnostics:?}"
        );
    }

    /// A leaf class (no subclasses) → no diagnostics.
    #[test]
    fn type_pattern_leaf_user_class_no_diagnostics() {
        let (module, hierarchy) =
            hierarchy_for("Object subclass: Circle\nx match: [s :: Circle -> s; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for a leaf user class, got: {diagnostics:?}"
        );
    }

    /// A leaf `Supervisor subclass:` is a valid type-pattern
    /// class, since `generate_type_pattern` has real codegen support
    /// (`class_arm_test`).
    #[test]
    fn type_pattern_supervisor_subclass_no_diagnostics() {
        let (module, hierarchy) = hierarchy_for(
            "Supervisor subclass: WebApp\n  childSpecs => #()\nx match: [s :: WebApp -> s; _ -> 0]",
        );
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for a leaf Supervisor subclass, got: {diagnostics:?}"
        );
    }

    /// Same as above, for `DynamicSupervisor(C)` subclasses.
    #[test]
    fn type_pattern_dynamic_supervisor_subclass_no_diagnostics() {
        let (module, hierarchy) = hierarchy_for(
            "Object subclass: Widget\nDynamicSupervisor(Widget) subclass: Pool\n  childClass => Widget\nx match: [p :: Pool -> p; _ -> 0]",
        );
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for a leaf DynamicSupervisor subclass, got: {diagnostics:?}"
        );
    }

    /// Matching directly on the abstract
    /// `Supervisor` base (no concrete subclass in this compilation unit, so
    /// the non-leaf check alone would see zero subclasses and pass it) must
    /// still be rejected — no live supervisor reference is ever tagged
    /// `'Supervisor'` itself, only its concrete subclass name.
    #[test]
    fn type_pattern_abstract_supervisor_base_is_error() {
        let (module, hierarchy) = hierarchy_for("x match: [s :: Supervisor -> s; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error rejecting the abstract Supervisor base, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(diagnostics[0].message.contains("Supervisor"));
        assert!(diagnostics[0].message.contains("abstract"));
    }

    /// Same as above, for the abstract
    /// `DynamicSupervisor` base.
    #[test]
    fn type_pattern_abstract_dynamic_supervisor_base_is_error() {
        let (module, hierarchy) = hierarchy_for("x match: [s :: DynamicSupervisor -> s; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error rejecting the abstract DynamicSupervisor base, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(diagnostics[0].message.contains("DynamicSupervisor"));
        assert!(diagnostics[0].message.contains("abstract"));
    }

    /// `Character` is never accepted, even though it resolves in the
    /// hierarchy — it shares `Integer`'s runtime representation.
    #[test]
    fn type_pattern_character_is_rejected() {
        let (module, hierarchy) = hierarchy_for("x match: [c :: Character -> c; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error rejecting Character, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(diagnostics[0].message.contains("Character"));
        assert!(diagnostics[0].message.contains("Integer"));
    }

    /// A `nil` pattern arm alongside a `Constructor` pattern arm must not
    /// trigger the type-pattern validator (no `Pattern::Type` present).
    #[test]
    fn type_pattern_validator_ignores_non_type_patterns() {
        let (module, hierarchy) = hierarchy_for("x match: [nil -> 0; Result ok: v -> v; _ -> 1]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics when no Pattern::Type is present, got: {diagnostics:?}"
        );
    }

    /// A `Pattern::Type` nested inside a tuple sub-pattern is still
    /// validated — the check must recurse into container patterns, not just
    /// inspect the arm's top-level pattern.
    #[test]
    fn type_pattern_nested_in_tuple_is_validated() {
        let (module, hierarchy) = hierarchy_for("x match: [{c :: Character, y} -> y; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected the nested Character type pattern to be flagged, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].message.contains("Character"));
    }

    /// A `Pattern::Type` nested inside an array sub-pattern is still
    /// validated (same recursion path as the tuple case above; `Array`
    /// elements also route through the general `parse_pattern`, unlike
    /// `Constructor` keyword bindings and `Map` values, which don't yet
    /// accept a `::` type pattern at the grammar level).
    #[test]
    fn type_pattern_nested_in_array_is_validated() {
        let (module, hierarchy) = hierarchy_for("x match: [#[c :: Character, y] -> y; _ -> 0]");
        let mut diagnostics = Vec::new();
        check_type_pattern_classes(
            &module,
            &hierarchy,
            &ProtocolRegistry::new(),
            true,
            &mut diagnostics,
        );
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected the nested Character type pattern to be flagged, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].message.contains("Character"));
    }
}
