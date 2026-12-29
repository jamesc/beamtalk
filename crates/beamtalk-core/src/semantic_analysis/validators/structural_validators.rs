// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Compile-time structural validation.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Validators that check structural consistency of class references, FFI
//! module names, and Erlang function arities at compile time:
//! - Unresolved class references — classes not in the hierarchy
//! - Unknown superclasses — a class is then compiled as an actor
//! - Unknown type names — annotation names that are no class, protocol,
//!   alias or type parameter
//! - Unresolved FFI modules — `Erlang <module>` with unknown module
//! - Arity mismatches — known Erlang functions called with wrong argument count

use crate::ast::{
    ClassKind, Expression, ExpressionStatement, Identifier, MessageSelector, MethodDefinition,
    Module, TypeAnnotation,
};
use crate::ast_walker::{
    for_each_expr_type_annotation, for_each_type_child, walk_expression, walk_module,
};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::alias_registry::AliasRegistry;
use crate::semantic_analysis::class_hierarchy::ClassInfo;
use crate::semantic_analysis::near_names::{
    near_names, nearest_name, no_class_message, with_near_names,
};
use crate::semantic_analysis::protocol_registry::ProtocolRegistry;
use crate::semantic_analysis::removed_names::{RemovedClass, removed_class};
use crate::semantic_analysis::type_checker::is_generic_type_param;
use crate::semantic_analysis::type_checker::type_keyword_class;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, Span};
use ecow::EcoString;
use std::collections::HashMap;

// ── Unresolved class references ──────────────────────────────────────────────

/// Warn on class references that don't exist in the hierarchy.
///
/// Walks all expressions looking for `ClassReference` nodes whose name is
/// not found in the `ClassHierarchy` or `ProtocolRegistry`. Skips built-in
/// names (`Erlang`, `Self`, `Nil`, `True`, `False`), type parameters of
/// the enclosing class, and protocol names. A `package@Name` is
/// `check_package_qualifiers`'s.
pub(crate) fn check_unresolved_classes(
    module: &Module,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let empty_params: Vec<&str> = Vec::new();

    // Module-level expressions: no type parameters in scope.
    walk_stmts(
        &module.expressions,
        hierarchy,
        protocol_registry,
        &empty_params,
        diagnostics,
    );

    // Per-class: only that class's type parameters are in scope.
    for class in &module.classes {
        let class_type_params: Vec<&str> = class
            .type_params
            .iter()
            .map(|tp| tp.name.name.as_str())
            .collect();
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            walk_stmts(
                &method.body,
                hierarchy,
                protocol_registry,
                &class_type_params,
                diagnostics,
            );
        }
        // BT-6333: state defaults are class positions too (`state: w = Lsit new`).
        for default in class.state_default_exprs() {
            walk_expr(
                default,
                hierarchy,
                protocol_registry,
                &class_type_params,
                diagnostics,
            );
        }
    }

    // Provided-method bodies no class carries a flattened copy of (a copy is
    // already walked above, with its class's type parameters).
    for (protocol, method) in module.unused_protocol_provided_methods_with_owner() {
        // Only the owning protocol's type parameters are in scope.
        let protocol_type_params: Vec<&str> = protocol
            .type_params
            .iter()
            .map(|tp| tp.name.name.as_str())
            .collect();
        walk_stmts(
            &method.body,
            hierarchy,
            protocol_registry,
            &protocol_type_params,
            diagnostics,
        );
    }

    // Standalone method definitions: no type parameters in scope.
    for standalone in &module.method_definitions {
        walk_stmts(
            &standalone.method.body,
            hierarchy,
            protocol_registry,
            &empty_params,
            diagnostics,
        );
    }
}

/// Walk a slice of expression statements, checking each for unresolved class references.
fn walk_stmts(
    stmts: &[ExpressionStatement],
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    type_param_names: &[&str],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for stmt in stmts {
        walk_expr(
            &stmt.expression,
            hierarchy,
            protocol_registry,
            type_param_names,
            diagnostics,
        );
    }
}

/// Walk one expression tree, checking each node for unresolved class references.
fn walk_expr(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    type_param_names: &[&str],
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_expression(expr, &mut |e| {
        visit_unresolved_class(
            e,
            hierarchy,
            protocol_registry,
            type_param_names,
            diagnostics,
        );
    });
}

/// Names that should never trigger unresolved-class warnings.
///
/// - `Erlang`: The FFI proxy class — always valid, handled by DNU.
/// - `Self`: Refers to the enclosing class.
/// - `Nil`, `True`, `False`: Literal types used in annotations.
const BUILTIN_CLASS_NAMES: &[&str] = &["Erlang", "Self", "Nil", "True", "False"];

fn visit_unresolved_class(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    type_param_names: &[&str],
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Expression::ClassReference {
        name,
        package: None,
        span,
        ..
    } = expr
    {
        let class_name = name.name.as_str();

        // Skip builtins, type parameters, classes, and protocols.
        // Protocols are first-class objects and valid class references.
        if BUILTIN_CLASS_NAMES.contains(&class_name)
            || type_param_names.contains(&class_name)
            || hierarchy.is_declared(class_name)
            || protocol_registry.has_protocol(class_name)
        {
            return;
        }

        diagnostics.push(unresolved_class_diagnostic(
            class_name,
            hierarchy,
            protocol_registry,
            *span,
        ));
    }
}

/// The hint of a warning about an unknown class, when no other name is near.
pub(super) const EXISTS_WHEN_IT_RUNS: &str =
    "If it exists when the code runs, write @expect unresolved_class.";

/// The unresolved-class warning (ADR 0100) for a class name that is neither
/// in the hierarchy nor a protocol. The one place its message and hint are
/// put together; every unresolved-class check builds it here.
pub(super) fn unresolved_class_diagnostic(
    class_name: &str,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    span: Span,
) -> Diagnostic {
    let removed = removed_class(class_name);
    let near = if removed.is_some() {
        Vec::new()
    } else {
        near_names(
            class_name,
            hierarchy
                .class_names()
                .chain(protocol_registry.protocol_names()),
        )
    };
    let message = with_near_names(&no_class_message(class_name), &near);
    let mut diag = Diagnostic::warning(message, span)
        .with_category(DiagnosticCategory::UnresolvedClass)
        .with_subject(DiagnosticSubject::UnresolvedClass(class_name.into()));
    if let Some(removed) = removed {
        diag = diag.with_hint(removed.hint());
    } else if near.is_empty() {
        diag = diag.with_hint(EXISTS_WHEN_IT_RUNS);
    }
    diag
}

// ── Unknown superclasses (BT-7127) ──────────────────────────────────────────

/// Warn when a class is compiled as an actor only because a class above it is
/// unknown ([`ClassHierarchy::compiles_as_actor`]'s default for a chain it
/// cannot follow).
///
/// `loaded` is what the workspace has loaded, each class with its superclass,
/// when the result is loaded there: then the question is whether the class
/// above is loaded, not whether some file declares it. The workspace compiles
/// the class again when that one arrives. `None` for a build,
/// which knows every class of the package and its dependencies.
///
/// `qualified_is_error`: a superclass written `package@Name` that nothing
/// declares is `check_package_qualifiers`'s error, so nothing is said of it
/// here. One that is declared but not loaded is still reported.
pub(crate) fn check_superclass_known(
    module: &Module,
    hierarchy: &ClassHierarchy,
    loaded: Option<&HashMap<String, String>>,
    qualified_is_error: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let class_name = class.name.name.as_str();
        let Some(superclass) = &class.superclass else {
            continue;
        };
        if hierarchy.resolve_class_kind(class_name) != ClassKind::Object {
            continue;
        }
        let Some(unknown) = first_unknown_ancestor(class_name, hierarchy, loaded) else {
            continue;
        };
        if loaded.is_none() && hierarchy.is_declared(&unknown) {
            continue;
        }
        if qualified_is_error
            && class.superclass_package.is_some()
            && unknown == superclass.name
            && !hierarchy.is_declared(&unknown)
        {
            continue;
        }
        let (message, hint) = if loaded.is_some() {
            (
                format!(
                    "Superclass `{unknown}` is not loaded, so `{class_name}` is compiled as an actor"
                ),
                format!("Load `{unknown}`."),
            )
        } else {
            (
                format!(
                    "Unknown superclass `{unknown}`, so `{class_name}` is compiled as an actor"
                ),
                "No class of this name is defined in this package, its dependencies or the \
                 standard library."
                    .to_string(),
            )
        };
        diagnostics.push(
            Diagnostic::warning(message, superclass.span)
                .with_hint(removed_class(&unknown).map_or(hint, RemovedClass::hint))
                .with_category(DiagnosticCategory::UnresolvedClass)
                .with_subject(DiagnosticSubject::UnresolvedClass(unknown)),
        );
    }
}

/// The first class above `class_name` that is unknown. `None` when the chain
/// reaches a root.
fn first_unknown_ancestor(
    class_name: &str,
    hierarchy: &ClassHierarchy,
    loaded: Option<&HashMap<String, String>>,
) -> Option<EcoString> {
    let superclass_of = |name: &str| match hierarchy.get_class(name) {
        Some(info) => Some(info.superclass.clone()),
        None => loaded?.get(name).map(|superclass| Some(superclass.into())),
    };
    let mut seen: Vec<EcoString> = Vec::new();
    let mut current = superclass_of(class_name)??;
    while let Some(superclass) = superclass_of(&current) {
        if current == class_name || seen.contains(&current) {
            return None; // a cycle has its own error
        }
        seen.push(current);
        current = superclass?;
    }
    Some(current)
}

// ── Unresolved type-annotation names (BT-6523) ──────────────────────────────

/// Whether `name` resolves in annotation position without being a class,
/// protocol or alias: the type-position keywords the resolver maps
/// (`nil`, `true`, `false`) and the names it dispatches on itself
/// (`WellKnownClass`: the gradual top `Dynamic`, the bottom `Never`, …).
pub(super) fn is_resolver_known_type_name(name: &str) -> bool {
    type_keyword_class(name).is_some() || WellKnownClass::from_str(name).is_some()
}

/// Warn when a type annotation names something that is not a class,
/// protocol, type alias, builtin or type parameter in scope (BT-6523).
///
/// An unknown name resolves to an unknown type, which `assignable` treats as
/// compatible with everything: a typo in an annotation silently makes the
/// method untyped. This reports "unknown type `X`", with a "did you mean"
/// suggestion drawn from the known classes, protocols and aliases when one is
/// close (ADR 0108's `unknown type RestartStrateg (did you mean
/// RestartStrategy?)` is the alias case of the same check).
///
/// Every annotation position is walked: `type` alias bodies, superclass and
/// `uses:` type arguments, state, method parameters and returns
/// (instance, class-side, standalone and protocol-provided methods, and
/// protocol signatures; a class's flattened copy of a provided method is
/// skipped, its original checked), block parameters and typed locals (`x :: T := …`)
/// anywhere in a body, and every nested position (`List(Nope)`,
/// `Nope | Nil`, `Block(Nope, Integer)`, a generic base, `Nope class`).
///
/// **Callers must gate this the same way as [`check_unresolved_classes`]**
/// (on cross-file metadata being loaded): without it, a class defined in
/// another file of the package, or in a dependency, is not in the hierarchy
/// yet, and every annotation naming it would be a false positive.
pub(crate) fn check_unresolved_type_annotations(
    module: &Module,
    hierarchy: &ClassHierarchy,
    protocol_registry: &ProtocolRegistry,
    alias_registry: &AliasRegistry,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let mut checker = AnnotationChecker {
        hierarchy,
        protocol_registry,
        alias_registry,
        type_params: Vec::new(),
        diagnostics,
    };

    checker.check_stmts(&module.expressions);

    // A `type` alias's right-hand side: a typo there makes every annotation
    // using the alias silently untyped. The alias's own parameters (ADR 0164
    // §1: `type Keyed(Key) = Dictionary(Key, Integer)`) are known names there,
    // as a class's are in its body (an unbound single letter is the alias
    // registry's own error).
    for alias in &module.type_aliases {
        checker.type_params = alias.params.iter().map(|p| p.name.name.clone()).collect();
        checker.check_annotation(&alias.annotation);
    }

    for class in &module.classes {
        checker.type_params = class
            .type_params
            .iter()
            .map(|tp| tp.name.name.clone())
            .collect();
        // `Collection(Strng) subclass: Foo` and `uses: Enumerable(Wrkr)`.
        for ann in class
            .superclass_type_args
            .iter()
            .chain(class.uses.iter().flat_map(|u| u.type_args.iter()))
        {
            checker.check_annotation(ann);
        }
        for state in &class.state {
            if let Some(ann) = &state.type_annotation {
                checker.check_annotation(ann);
            }
        }
        for default in class.state_default_exprs() {
            checker.check_expr(default);
        }
        // A copy trait expansion flattened in from a protocol (its `origin`)
        // is skipped: the protocol's own provided method is checked below, in
        // the protocol's file and scope. Checking the copy would report the
        // protocol's typos once per user, at the protocol's spans (wrong
        // offsets when it lives in another file), and a parameter a short
        // `uses:` left unsubstituted would read as an unknown type.
        let info = hierarchy.get_class(class.name.name.as_str());
        for method in &class.methods {
            if !is_flattened_provision(info, method) {
                checker.check_method(method);
            }
        }
        for method in &class.class_methods {
            checker.check_method(method);
        }
    }

    for protocol in &module.protocols {
        checker.type_params = protocol
            .type_params
            .iter()
            .map(|tp| tp.name.name.clone())
            .collect();
        for sig in protocol
            .method_signatures
            .iter()
            .chain(protocol.class_method_signatures.iter())
        {
            for param in &sig.parameters {
                if let Some(ann) = &param.type_annotation {
                    checker.check_annotation(ann);
                }
            }
            if let Some(ann) = &sig.return_type {
                checker.check_annotation(ann);
            }
        }
        // Every provided method, once, in the protocol's own scope: the
        // class copies flattened from it are skipped above.
        for method in &protocol.provided_methods {
            checker.check_method(method);
        }
    }

    for smd in &module.method_definitions {
        // An extension method sees its target class's type parameters.
        checker.type_params = hierarchy
            .get_class(smd.class_name.name.as_str())
            .map(|info| info.type_params.clone())
            .unwrap_or_default();
        checker.check_method(&smd.method);
    }
}

/// Whether `method` in a class is a copy trait expansion flattened in from
/// a protocol: the hierarchy stamps such a method's `origin` with the
/// providing protocol (`trait_expansion::apply_origins`).
fn is_flattened_provision(info: Option<&ClassInfo>, method: &MethodDefinition) -> bool {
    let selector = method.selector.name();
    info.is_some_and(|info| {
        info.methods
            .iter()
            .any(|m| m.selector == selector && m.origin.is_some())
    })
}

/// The state [`check_unresolved_type_annotations`] threads through its walk:
/// the name stores, the type parameters of the enclosing class or protocol,
/// and the diagnostics sink.
struct AnnotationChecker<'a> {
    hierarchy: &'a ClassHierarchy,
    protocol_registry: &'a ProtocolRegistry,
    alias_registry: &'a AliasRegistry,
    type_params: Vec<EcoString>,
    diagnostics: &'a mut Vec<Diagnostic>,
}

impl AnnotationChecker<'_> {
    fn check_method(&mut self, method: &MethodDefinition) {
        for param in &method.parameters {
            if let Some(ann) = &param.type_annotation {
                self.check_annotation(ann);
            }
        }
        if let Some(ann) = &method.return_type {
            self.check_annotation(ann);
        }
        self.check_stmts(&method.body);
    }

    fn check_stmts(&mut self, stmts: &[ExpressionStatement]) {
        for stmt in stmts {
            self.check_expr(&stmt.expression);
        }
    }

    /// Block-parameter and typed-local annotations anywhere in `expr`.
    fn check_expr(&mut self, expr: &Expression) {
        // `walk_expression` hands out node borrows scoped to the callback,
        // so the (small) annotations are cloned out and checked afterwards.
        let mut found: Vec<TypeAnnotation> = Vec::new();
        walk_expression(expr, &mut |e| {
            for_each_expr_type_annotation(e, &mut |ann| found.push(ann.clone()));
        });
        for ann in &found {
            self.check_annotation(ann);
        }
    }

    /// Walks a type annotation's structure, checking every named position.
    fn check_annotation(&mut self, ann: &TypeAnnotation) {
        match ann {
            TypeAnnotation::Simple(id) => self.check_name(id),
            TypeAnnotation::Generic { base, .. } => {
                self.check_name(base);
            }
            TypeAnnotation::ClassOf { class_name, .. } => {
                self.check_name(class_name);
            }
            _ => {}
        }
        for_each_type_child(ann, &mut |child| self.check_annotation(child));
    }

    fn check_name(&mut self, id: &Identifier) {
        let (name, span) = (id.name.as_str(), id.span);
        // `package@Name` is `check_type_name_packages`'s.
        if id.package.is_some()
            || BUILTIN_CLASS_NAMES.contains(&name)
            || is_resolver_known_type_name(name)
            || is_generic_type_param(name)
            || self.type_params.iter().any(|tp| tp == name)
            || self.hierarchy.is_declared(name)
            || self.protocol_registry.has_protocol(name)
            || self.alias_registry.has_alias(name)
        {
            return;
        }
        let suggestion = match name {
            // What other languages call the gradual top.
            "Any" => Some(WellKnownClass::Dynamic.as_str().into()),
            _ if removed_class(name).is_some() => None,
            _ => nearest_name(
                name,
                self.hierarchy
                    .class_names()
                    .chain(self.protocol_registry.protocol_names())
                    .chain(self.alias_registry.alias_names()),
            ),
        };
        self.diagnostics
            .push(unknown_type_diagnostic(name, suggestion.as_deref(), span));
    }
}

/// The "unknown type" warning for an annotation naming nothing known. Shares
/// the unresolved-class category and subject, so `@expect unresolved_class`
/// suppresses it and a dependency's export gets the same "did you mean …
/// from dependency" hint.
fn unknown_type_diagnostic(name: &str, suggestion: Option<&str>, span: Span) -> Diagnostic {
    let message = match suggestion {
        Some(s) => format!("unknown type `{name}` (did you mean `{s}`?)"),
        None => format!("unknown type `{name}`"),
    };
    Diagnostic::warning(message, span)
        .with_hint(removed_class(name).map_or_else(
            || {
                "No class, protocol, or type alias with this name is defined in the current \
                 compilation unit, its package or its dependencies. Suppress with \
                 @expect unresolved_class if it exists elsewhere."
                    .to_string()
            },
            RemovedClass::hint,
        ))
        .with_category(DiagnosticCategory::UnresolvedClass)
        .with_subject(DiagnosticSubject::UnresolvedClass(name.into()))
}

// ── Unresolved FFI modules ───────────────────────────────────────────────────

/// Warn on unresolved Erlang FFI module references.
///
/// Detects the `Erlang <module> <selector>` FFI call pattern where
/// `<module>` is used as a unary message to `Erlang`.
///
/// `known_modules` is the full known-module set (installed OTP, the runtime's
/// bundled applications, and the package's own dependency/`native/` modules,
/// via [`crate::ffi_type_specs::collect_known_erlang_modules`]) — this layer
/// has no filesystem access itself; the driver supplies the set through
/// [`AnalysisContext`](crate::semantic_analysis::AnalysisContext). When the set
/// reports the check as disabled (OTP discovery unavailable), nothing is
/// reported (BT-4724).
pub(crate) fn check_unresolved_ffi_modules(
    module: &Module,
    known_modules: &crate::ffi_type_specs::KnownErlangModules,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if !known_modules.check_enabled() {
        return;
    }
    walk_module(module, &mut |expr| {
        visit_unresolved_ffi(expr, known_modules, diagnostics);
    });
}

/// Visitor for Erlang FFI module references in expressions.
///
/// Matches `Erlang <module>` — a `MessageSend` whose receiver is
/// `ClassReference("Erlang")` with a `Unary` selector naming the module.
/// This catches both standalone proxy construction (`Erlang typo_mod`)
/// and calls like `Erlang typo_mod reverse: xs` (the inner send).
fn visit_unresolved_ffi(
    expr: &Expression,
    known_modules: &crate::ffi_type_specs::KnownErlangModules,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Expression::MessageSend {
        receiver,
        selector: MessageSelector::Unary(module_name),
        span,
        ..
    } = expr
        && let Expression::ClassReference { name, package, .. } = receiver.as_ref()
    {
        // Skip class-protocol selectors (class, new, methods, etc.) and
        // package-qualified references (`json@Erlang` is not the FFI bridge).
        if package.is_none()
            && name.name == "Erlang"
            && !crate::ffi_receiver::is_class_protocol_selector(module_name.as_str())
            && !is_known_erlang_module(module_name.as_str(), known_modules)
        {
            diagnostics.push(
                    Diagnostic::warning(
                        format!("Unknown Erlang module `{module_name}` in FFI call"),
                        *span,
                    )
                    .with_hint(
                        "This module is not in the installed OTP, the runtime, or the package's dependencies. \
                         Suppress with @expect unresolved_ffi if the module exists at runtime.",
                    )
                    .with_category(DiagnosticCategory::UnresolvedFfi),
                );
        }
    }
}

fn is_known_erlang_module(
    name: &str,
    known_modules: &crate::ffi_type_specs::KnownErlangModules,
) -> bool {
    name.starts_with("beamtalk_") || known_modules.contains(name)
}

// ── FFI arity mismatches ─────────────────────────────────────────────────────

/// Warn when a known Erlang function is called with the wrong arity.
///
/// Only checks functions in the curated [`crate::ffi_exports`] table, which
/// lists every real arity of each listed function — unknown functions
/// are silently accepted (the unresolved-FFI check handles unknown modules).
pub(crate) fn check_ffi_arity(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    walk_module(module, &mut |expr| {
        visit_ffi_arity(expr, diagnostics);
    });
}

/// Derives the Erlang function name from a Beamtalk selector.
///
/// Keyword selectors like `seq:to:` become the first keyword part (`seq`).
/// Unary selectors use the name directly. Binary selectors don't map to
/// Erlang functions (they're Beamtalk operators).
///
/// `pub`, not `pub(crate)`: `queries::ffi_sites_query`
/// (Language Service) reaches this from the standalone
/// `beamtalk-language-service` crate, so `pub(crate)` visibility is not
/// reachable.
pub fn erlang_function_name(selector: &MessageSelector) -> Option<String> {
    match selector {
        MessageSelector::Unary(name) => Some(name.to_string()),
        MessageSelector::Keyword(parts) => parts
            .first()
            .map(|kp| kp.keyword.trim_end_matches(':').to_string()),
        MessageSelector::Binary(_) => None,
    }
}

/// Computes the Erlang arity for a message send.
///
/// For direct Erlang FFI calls, the arity is the number of Beamtalk arguments
/// for keyword messages (e.g. `seq: 1 to: 10` has arity 2), and 0 for unary
/// messages (they lower to zero-argument Erlang function calls).
///
/// `pub`, not `pub(crate)` — same rationale as
/// [`erlang_function_name`] above.
pub fn erlang_arity(selector: &MessageSelector, argument_count: usize) -> usize {
    match selector {
        MessageSelector::Unary(_) => 0,
        _ => argument_count,
    }
}

fn visit_ffi_arity(expr: &Expression, diagnostics: &mut Vec<Diagnostic>) {
    if let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        span,
        ..
    } = expr
        && let Some(module_name) = crate::ffi_receiver::erlang_module_of_receiver(receiver)
        && let Some(function_name) = erlang_function_name(selector)
    {
        let arity = erlang_arity(selector, arguments.len());

        // Check if this function has known arities.
        let known: Vec<usize> = crate::ffi_exports::known_arities(module_name, &function_name)
            .into_iter()
            .map(usize::from)
            .collect();

        if !known.is_empty() && !known.contains(&arity) {
            let expected = if known.len() == 1 {
                format!("{}", known[0])
            } else {
                let strs: Vec<String> = known.iter().map(ToString::to_string).collect();
                strs.join(" or ")
            };

            diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "Arity mismatch: `{module_name}:{function_name}/{arity}` — \
                                 expected arity {expected}"
                    ),
                    *span,
                )
                .with_hint(format!(
                    "The Erlang function `{module_name}:{function_name}` \
                             expects {expected} argument(s), but {arity} provided. \
                             Suppress with @expect arity_mismatch.",
                ))
                .with_category(DiagnosticCategory::ArityMismatch),
            );
        }
    }
}

/// `declare native:` is only valid in a `stubs/` directory.
///
/// The parser accepts `declare native:` anywhere (it has no notion of file
/// paths — see [`crate::ast::NativeDeclaration`]'s doc comment), so the build
/// pipeline, which knows each module's source path, enforces the location
/// rule here. Pass `is_stub_file: true` only for files under a project's,
/// package's, or the distribution's `stubs/` directory; every other file
/// (in particular anything under `src/`) rejects `declare native:` outright.
pub(crate) fn check_native_declaration_location(
    module: &Module,
    is_stub_file: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if is_stub_file {
        return;
    }
    for decl in &module.native_declarations {
        diagnostics.push(
            Diagnostic::error(
                "'declare native:' is only valid in stubs/ directory",
                decl.span,
            )
            .with_hint(
                "Move this declaration into a stubs/ file, or remove it — \
                     'declare native:' populates the Erlang FFI type registry \
                     and never belongs in compiled source.",
            )
            .with_category(DiagnosticCategory::NativeDeclarationLocation),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{
        ClassDefinition, CommentAttachment, ExpressionStatement, Identifier, KeywordPart,
        MethodDefinition, TypeParamDecl,
    };
    use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
    use crate::semantic_analysis::test_helpers::parse_and_build;
    use crate::source_analysis::{Severity, Span};

    fn test_span() -> Span {
        Span::new(0, 10)
    }

    fn ident(name: &str) -> Identifier {
        Identifier::new(name, test_span())
    }

    fn kwpart(keyword: &str) -> KeywordPart {
        KeywordPart {
            keyword: keyword.into(),
            span: test_span(),
            block_receiver: crate::ast::BlockReceiver::default(),
        }
    }

    fn class_ref(name: &str) -> Expression {
        Expression::ClassReference {
            name: ident(name),
            package: None,
            span: test_span(),
        }
    }

    fn empty_module_with_exprs(exprs: Vec<Expression>) -> Module {
        Module::new(
            exprs.into_iter().map(ExpressionStatement::bare).collect(),
            test_span(),
        )
    }

    /// An *enabled* known-module set containing exactly `names`: the check
    /// runs, and only these (plus `beamtalk_*`) are known.
    fn known_modules(names: &[&str]) -> crate::ffi_type_specs::KnownErlangModules {
        crate::ffi_type_specs::KnownErlangModules::enabled(
            names.iter().map(|n| (*n).to_string()).collect(),
        )
    }

    /// Enabled but empty: OTP discovery succeeded and the project adds
    /// nothing, so every non-`beamtalk_*` module is unknown.
    fn empty_known_modules() -> crate::ffi_type_specs::KnownErlangModules {
        known_modules(&[])
    }

    /// A `(Erlang <module>)` FFI proxy: `Erlang <module>` as a unary send
    /// to the `Erlang` class reference.
    fn ffi_proxy(module: &str) -> Expression {
        Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary(module.into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        }
    }

    // ── Unknown superclass tests (BT-7127) ──────────────────────────────────

    /// The warnings for `source`, each with its hint, in a workspace that has
    /// loaded `loaded` (class, superclass), or in a build for `None`.
    fn superclass_warnings(source: &str, loaded: Option<&[(&str, &str)]>) -> Vec<String> {
        let (module, hierarchy) = parse_and_build(source);
        let loaded = loaded.map(|classes| {
            classes
                .iter()
                .map(|(class, superclass)| ((*class).to_string(), (*superclass).to_string()))
                .collect::<HashMap<String, String>>()
        });
        let mut diags = Vec::new();
        check_superclass_known(&module, &hierarchy, loaded.as_ref(), false, &mut diags);
        for diag in &diags {
            assert_eq!(diag.severity, Severity::Warning);
            assert_eq!(diag.category, Some(DiagnosticCategory::UnresolvedClass));
        }
        diags
            .iter()
            .map(|d| format!("{} | {}", d.message, d.hint.as_deref().unwrap_or("")))
            .collect()
    }

    #[test]
    fn a_superclass_that_is_not_loaded_is_reported() {
        assert_eq!(
            superclass_warnings("Top subclass: Kid\n  a => 1\n", Some(&[])),
            [
                "Superclass `Top` is not loaded, so `Kid` is compiled as an actor | \
              Load `Top`."
            ]
        );
    }

    #[test]
    fn a_missing_class_further_up_is_the_one_to_load() {
        let loaded = [("Low", "Mid"), ("Mid", "Top")];
        assert_eq!(
            superclass_warnings("Low subclass: Kid\n  a => 1\n", Some(&loaded)),
            [
                "Superclass `Top` is not loaded, so `Kid` is compiled as an actor | \
              Load `Top`."
            ]
        );
    }

    #[test]
    fn a_loaded_chain_is_not_reported() {
        let loaded = [("Mid", "Top"), ("Top", "Value")];
        for source in [
            "Mid subclass: Kid\n  a => 1\n",
            "Value subclass: Kid\n  a => 1\n",
            "Actor subclass: Kid\n  a => 1\n",
            "Supervisor subclass: Kid\n  childSpecs => #()\n",
            // A loaded chain that goes round has its own error.
            "Kid subclass: Kid\n  a => 1\n",
        ] {
            assert!(
                superclass_warnings(source, Some(&loaded)).is_empty(),
                "{source}"
            );
        }
    }

    #[test]
    fn an_unknown_superclass_in_a_build_is_reported() {
        assert_eq!(
            superclass_warnings("Vlaue subclass: Kid\n  a => 1\n", None),
            [
                "Unknown superclass `Vlaue`, so `Kid` is compiled as an actor | \
              No class of this name is defined in this package, its dependencies or the \
              standard library."
            ]
        );
    }

    /// A file checked by itself says nothing: its superclass can be in any
    /// other file.
    #[test]
    fn a_superclass_is_unknown_only_when_the_whole_package_was_read() {
        use crate::semantic_analysis::{AnalysisContext, KnowledgeScope, analyse_full};
        let (module, _) = parse_and_build("Top subclass: Kid\n  a => 1\n");
        for (knowledge_scope, expected) in [
            (KnowledgeScope::ProjectComplete, 1),
            (KnowledgeScope::ModuleOnly, 0),
            (KnowledgeScope::Incomplete, 0),
        ] {
            let context = AnalysisContext {
                knowledge_scope,
                ..AnalysisContext::default()
            };
            let found = analyse_full(&module, context)
                .diagnostics
                .iter()
                .filter(|d| d.message.starts_with("Unknown superclass"))
                .count();
            assert_eq!(found, expected, "{knowledge_scope:?}");
        }
    }

    // ── Unresolved class tests ──────────────────────────────────────────────

    #[test]
    fn test_unresolved_class_warns_on_unknown() {
        let module = empty_module_with_exprs(vec![class_ref("NonExistent")]);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &ProtocolRegistry::new(), &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(
            diags[0]
                .message
                .contains("No class is called `NonExistent`.")
        );
        assert_eq!(diags[0].category, Some(DiagnosticCategory::UnresolvedClass));
    }

    #[test]
    fn test_unresolved_class_skips_builtins() {
        let module = empty_module_with_exprs(vec![
            class_ref("Erlang"),
            class_ref("Self"),
            class_ref("Nil"),
            class_ref("True"),
            class_ref("False"),
        ]);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &ProtocolRegistry::new(), &mut diags);

        assert!(diags.is_empty(), "Builtins should not trigger warnings");
    }

    #[test]
    fn test_unresolved_class_skips_known_classes() {
        // Object, Integer, String, etc. are builtins in the hierarchy
        let module = empty_module_with_exprs(vec![class_ref("Object"), class_ref("Integer")]);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &ProtocolRegistry::new(), &mut diags);

        assert!(
            diags.is_empty(),
            "Known classes should not trigger warnings"
        );
    }

    #[test]
    fn test_unresolved_class_skips_protocols() {
        // Protocol names like Printable are first-class class objects
        // and should not trigger unresolved class warnings.
        let module = empty_module_with_exprs(vec![class_ref("Printable")]);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut registry = ProtocolRegistry::new();
        registry.register_test_protocol(crate::semantic_analysis::ProtocolInfo {
            name: "Printable".into(),
            type_params: vec![],
            methods: vec![],
            class_methods: vec![],
            package: None,
            span: test_span(),

            provided: vec![],
        });
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &registry, &mut diags);

        assert!(
            diags.is_empty(),
            "Protocol names should not trigger unresolved class warnings"
        );
    }

    // ── Unresolved class in positions other than method bodies (BT-6333) ─────

    /// Run `check_unresolved_classes` over `src` the way the pipeline does,
    /// returning the class names it reports.
    fn unresolved_names(src: &str) -> Vec<String> {
        let (module, hierarchy) = parse_and_build(src);
        let mut registry = ProtocolRegistry::new();
        let _ = registry.register_module(&module, &hierarchy);
        let mut diags = Vec::new();
        check_unresolved_classes(&module, &hierarchy, &registry, &mut diags);
        diags
            .iter()
            .filter(|d| d.message.starts_with("No class is called"))
            .map(|d| d.message.to_string())
            .collect()
    }

    #[test]
    fn unresolved_class_in_state_default_for_every_class_kind() {
        for sup in ["Object", "Value", "Actor"] {
            let src = format!("{sup} subclass: Holder\n  state: items = Lsit new\n");
            assert_eq!(
                unresolved_names(&src),
                vec!["No class is called `Lsit`. Did you mean `List`?".to_string()],
                "{sup} subclass state default"
            );
        }
    }

    #[test]
    fn unresolved_class_in_class_method_and_protocol_provided_method() {
        assert_eq!(
            unresolved_names("Object subclass: Holder\n  class limit => Lsit new\n"),
            vec!["No class is called `Lsit`. Did you mean `List`?".to_string()],
            "class-side constant"
        );
        assert_eq!(
            unresolved_names("Protocol define: Greeter\n  greet => Lsit new\n"),
            vec!["No class is called `Lsit`. Did you mean `List`?".to_string()],
            "unused protocol provided method"
        );
    }

    #[test]
    fn unused_protocol_provided_method_may_name_its_protocol_type_param() {
        let src = "Protocol define: Box(E)\n  get -> Object\n  wrap => E new\n";
        assert!(
            unresolved_names(src).is_empty(),
            "{:?}",
            unresolved_names(src)
        );
    }

    #[test]
    fn unresolved_class_check_covers_every_position_walk_module_visits() {
        // A new expression position added to `walk_module` must reach the
        // check too: every misspelt reference `walk_module` sees is reported.
        let src = "Object subclass: Holder\n  state: a = Aaa new\n  m => Bbb new\n  class k => Ccc new\n\
                   Protocol define: Greeter\n  greet => Ddd new\n\
                   Integer >> ext => Fff new\n";
        let (module, hierarchy) = parse_and_build(src);
        let mut registry = ProtocolRegistry::new();
        let _ = registry.register_module(&module, &hierarchy);
        let mut seen = std::collections::BTreeSet::new();
        crate::ast_walker::walk_module(&module, &mut |e| {
            if let Expression::ClassReference { name, .. } = e {
                let n = name.name.as_str();
                if !hierarchy.has_class(n) && !registry.has_protocol(n) {
                    seen.insert(format!("No class is called `{n}`."));
                }
            }
        });
        assert_eq!(seen.len(), 5, "walk_module should see all five: {seen:?}");
        let reported: std::collections::BTreeSet<String> =
            unresolved_names(src).into_iter().collect();
        assert_eq!(reported, seen);
    }

    // ── Unknown type-annotation name tests (BT-6523, ADR 0108) ───────────────
    //
    // Called directly (like the unresolved-class tests above), not through
    // `analyse_full` — `check_unresolved_type_annotations` has no internal
    // cross-file gate of its own (see its doc: callers are responsible for
    // gating on `report_unknown_names`, exactly like `check_unresolved_classes`).

    fn registered_aliases(
        module: &Module,
        hierarchy: &ClassHierarchy,
        protocol_registry: &ProtocolRegistry,
    ) -> crate::semantic_analysis::AliasRegistry {
        let mut registry = crate::semantic_analysis::AliasRegistry::new();
        let diags = registry.register_module(module, hierarchy, protocol_registry);
        assert!(diags.is_empty(), "unexpected alias diagnostics: {diags:?}");
        registry
    }

    #[test]
    fn test_unresolved_type_alias_suggests_close_match() {
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: RestartStrateg => policy\n";
        let (module, hierarchy) = parse_and_build(source);
        let protocol_registry = ProtocolRegistry::new();
        let alias_registry = registered_aliases(&module, &hierarchy, &protocol_registry);
        let mut diags = Vec::new();

        check_unresolved_type_annotations(
            &module,
            &hierarchy,
            &protocol_registry,
            &alias_registry,
            &mut diags,
        );

        assert_eq!(diags.len(), 1, "expected one diagnostic, got: {diags:?}");
        assert!(
            diags[0]
                .message
                .contains("unknown type `RestartStrateg` (did you mean `RestartStrategy`?)"),
            "got: {}",
            diags[0].message
        );
        assert_eq!(diags[0].category, Some(DiagnosticCategory::UnresolvedClass));
    }

    /// BT-5184: with several aliases at the same edit distance, the
    /// suggestion was whichever the alias `HashMap` yielded first, so it could
    /// change between runs. Ties now go to the alphabetically first name.
    #[test]
    fn test_unresolved_type_alias_suggestion_tie_is_stable() {
        let source = "type PointD = Integer\ntype PointB = Integer\ntype PointE = Integer\n\
                      type PointA = Integer\ntype PointC = Integer\n\n\
                      Object subclass: Foo\n  at: p :: PointX => p\n";
        for _ in 0..20 {
            let (module, hierarchy) = parse_and_build(source);
            let protocol_registry = ProtocolRegistry::new();
            let alias_registry = registered_aliases(&module, &hierarchy, &protocol_registry);
            let mut diags = Vec::new();
            check_unresolved_type_annotations(
                &module,
                &hierarchy,
                &protocol_registry,
                &alias_registry,
                &mut diags,
            );
            assert_eq!(diags.len(), 1, "{diags:?}");
            assert!(
                diags[0].message.contains("(did you mean `PointA`?)"),
                "{}",
                diags[0].message
            );
        }
    }

    /// Runs the annotation check over `source` with every class, protocol and
    /// alias the module declares registered, and answers the messages.
    fn unknown_type_messages(source: &str) -> Vec<String> {
        let (module, hierarchy) = parse_and_build(source);
        let mut protocol_registry = ProtocolRegistry::new();
        let _ = protocol_registry.register_module(&module, &hierarchy);
        let alias_registry = registered_aliases(&module, &hierarchy, &protocol_registry);
        let mut diags = Vec::new();
        check_unresolved_type_annotations(
            &module,
            &hierarchy,
            &protocol_registry,
            &alias_registry,
            &mut diags,
        );
        for d in &diags {
            assert_eq!(d.category, Some(DiagnosticCategory::UnresolvedClass));
            assert!(
                matches!(&d.subject, Some(DiagnosticSubject::UnresolvedClass(_))),
                "{d:?}"
            );
        }
        diags.iter().map(|d| d.message.to_string()).collect()
    }

    /// BT-6523: a name nowhere near any known one is still unknown; it just
    /// gets no suggestion.
    #[test]
    fn test_unknown_type_without_suggestion() {
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: SomeTotallyUnrelatedName => policy\n";
        assert_eq!(
            unknown_type_messages(source),
            vec!["unknown type `SomeTotallyUnrelatedName`".to_string()]
        );
    }

    /// BT-6523: the check no longer depends on the module declaring an
    /// alias, and a near-miss of a *class* name is suggested.
    #[test]
    fn test_unknown_type_suggests_class_without_any_aliases() {
        let source = "typed Value subclass: Bar\n  m: x :: NoSuchClass2 -> Integer => 3\n  \
                      n: y :: Integr -> Integer => 3\n";
        assert_eq!(
            unknown_type_messages(source),
            vec![
                "unknown type `NoSuchClass2`".to_string(),
                "unknown type `Integr` (did you mean `Integer`?)".to_string(),
            ]
        );
    }

    /// BT-7096: the name other languages use for it, too far away for the
    /// edit distance.
    #[test]
    fn test_unknown_type_any_suggests_dynamic() {
        assert_eq!(
            unknown_type_messages("Object subclass: Bar\n  m: x :: Any -> Integer => 3\n"),
            vec!["unknown type `Any` (did you mean `Dynamic`?)".to_string()]
        );
        assert_eq!(
            unknown_type_messages(
                "Value subclass: Any\nObject subclass: Bar\n  m: x :: Any -> Integer => 3\n"
            ),
            Vec::<String>::new()
        );
    }

    /// BT-7096: the name of a removed class says what replaced it, in an
    /// expression and in a type.
    #[test]
    fn test_removed_class_says_what_to_use() {
        let hint = removed_class("Future").unwrap().hint();
        let span = Span::new(0, 6);
        let (hierarchy, protocols) = (ClassHierarchy::with_builtins(), ProtocolRegistry::new());
        for diag in [
            unresolved_class_diagnostic("Future", &hierarchy, &protocols, span),
            unknown_type_diagnostic("Future", None, span),
        ] {
            assert_eq!(diag.hint.as_deref(), Some(hint.as_str()));
        }
        let other = unresolved_class_diagnostic("Futur", &hierarchy, &protocols, span);
        let other = other.hint.unwrap();
        assert!(!other.contains("removed"), "{other}");
    }

    /// BT-6523: state, class-side, return and standalone-method positions.
    #[test]
    fn test_unknown_type_in_every_declaration_position() {
        let source = "Object subclass: Holder\n  state: a :: Aaa = nil\n  \
                      class make -> Bbb => nil\n\
                      Integer >> ext: x :: Ccc => x\n";
        assert_eq!(
            unknown_type_messages(source),
            vec![
                "unknown type `Aaa`".to_string(),
                "unknown type `Bbb`".to_string(),
                "unknown type `Ccc`".to_string(),
            ]
        );
    }

    /// BT-6523: block-parameter and typed-local annotations in a body.
    #[test]
    fn test_unknown_type_in_block_params_and_typed_locals() {
        let source = "Object subclass: Holder\n  \
                      m => [:x :: Aaa | x] value: 1\n  \
                      n =>\n    y :: Bbb := 3\n    y\n";
        assert_eq!(
            unknown_type_messages(source),
            vec![
                "unknown type `Aaa`".to_string(),
                "unknown type `Bbb`".to_string(),
            ]
        );
    }

    /// BT-6523: every nested position of an annotation is checked.
    #[test]
    fn test_unknown_type_in_nested_positions() {
        let source = "Object subclass: Holder\n  \
                      a: x :: List(Aaa) => x\n  \
                      b: x :: Bbb | Nil => x\n  \
                      c: x :: Tuple(Integer, Ccc) => x\n  \
                      d: x :: Block(Ddd, Integer) => x\n  \
                      e: x :: Eee(Integer) => x\n  \
                      f: x :: Fff class => x\n\
                      Protocol define: Bag(E)\n  size -> Integer\n\
                      List(Ggg) subclass: Wrapped\n  uses: Bag(Hhh)\n  size -> Integer => 0\n\
                      type Tag = Iii | Nil\n";
        assert_eq!(
            unknown_type_messages(source),
            [
                "Iii", "Aaa", "Bbb", "Ccc", "Ddd", "Eee", "Fff", "Ggg", "Hhh"
            ]
            .iter()
            .map(|n| format!("unknown type `{n}`"))
            .collect::<Vec<_>>()
        );
    }

    /// BT-6523: builtins, type-only names, protocols, aliases, the class's own
    /// (multi-letter) type parameters and generic single letters all resolve.
    #[test]
    fn test_unknown_type_skips_every_known_kind_of_name() {
        let source = "type Status = #ok | #error\n\
                      Protocol define: Greeter\n  greet -> String\n\
                      Object subclass: Box(Item)\n  \
                      state: s :: Status = #ok\n  \
                      a: x :: Item => x\n  \
                      b: x :: Greeter | Nil => x\n  \
                      c: x :: Dynamic -> Never => x\n  \
                      g: x :: String | nil -> true | false => true\n  \
                      d: x :: T -> Self => self\n  \
                      e: x :: Box(Integer) => x\n";
        assert_eq!(unknown_type_messages(source), Vec::<String>::new());
    }

    #[test]
    fn test_unresolved_type_alias_skips_known_alias_and_class_names() {
        // A correctly-spelled alias reference and an ordinary class
        // reference must never be flagged.
        let source = "type RestartStrategy = #temporary | #transient | #permanent\n\n\
                       Object subclass: Supervisor\n  restart: policy :: RestartStrategy from: origin :: Object => policy\n";
        let (module, hierarchy) = parse_and_build(source);
        let protocol_registry = ProtocolRegistry::new();
        let alias_registry = registered_aliases(&module, &hierarchy, &protocol_registry);
        let mut diags = Vec::new();

        check_unresolved_type_annotations(
            &module,
            &hierarchy,
            &protocol_registry,
            &alias_registry,
            &mut diags,
        );

        assert!(diags.is_empty(), "expected no diagnostics, got: {diags:?}");
    }

    // ── FFI module tests ────────────────────────────────────────────────────

    #[test]
    fn test_discovered_modules_accepted() {
        // BT-4724: membership comes from the supplied (discovered) set, not a
        // hand-written list.
        let known = known_modules(&["lists", "global", "erl_epmd", "telemetry"]);
        for name in ["lists", "global", "erl_epmd", "telemetry"] {
            assert!(is_known_erlang_module(name, &known), "{name}");
        }
        assert!(!is_known_erlang_module("maps", &known));
    }

    /// BT-4724: with OTP discovery unavailable the check is skipped entirely
    /// instead of warning on every module.
    #[test]
    fn test_ffi_check_skipped_when_discovery_unavailable() {
        let module = empty_module_with_exprs(vec![ffi_proxy("lists"), ffi_proxy("typo_mod")]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(
            &module,
            &crate::ffi_type_specs::KnownErlangModules::default(),
            &mut diags,
        );
        assert!(diags.is_empty(), "disabled check must not warn: {diags:?}");

        // An empty-but-enabled set (discovery worked, nothing known) is not
        // the same thing and still warns.
        check_unresolved_ffi_modules(&module, &empty_known_modules(), &mut diags);
        assert_eq!(diags.len(), 2, "{diags:?}");
    }

    #[test]
    fn test_unknown_module_not_accepted() {
        assert!(!is_known_erlang_module(
            "my_custom_module",
            &empty_known_modules()
        ));
        assert!(!is_known_erlang_module(
            "nonexistent",
            &empty_known_modules()
        ));
    }

    #[test]
    fn test_ffi_module_warns_on_unknown() {
        // Build: Erlang custom_mod reverse: x
        // AST: MessageSend(receiver=MessageSend(receiver=ClassRef("Erlang"), sel=Unary("custom_mod")), sel=Keyword(["reverse"]), args=[x])
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("custom_mod".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![kwpart("reverse:")]),
            arguments: vec![Expression::Identifier(ident("x"))],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(&module, &empty_known_modules(), &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("custom_mod"));
        assert_eq!(diags[0].category, Some(DiagnosticCategory::UnresolvedFfi));
    }

    /// `public_key` ships in every standard OTP install and is the
    /// natural companion to `ssl`/`crypto` for certificate/CA-trust work —
    /// it must not trigger `unresolved_ffi`.
    #[test]
    fn test_public_key_module_does_not_warn() {
        // Build: Erlang public_key cacerts_get
        let send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("public_key".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![send]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(&module, &known_modules(&["public_key"]), &mut diags);

        assert!(diags.is_empty());
    }

    #[test]
    fn test_ffi_module_accepts_known() {
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![kwpart("reverse:")]),
            arguments: vec![Expression::Identifier(ident("x"))],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(&module, &known_modules(&["lists"]), &mut diags);

        assert!(diags.is_empty(), "Known OTP modules should not warn");
    }

    /// BT-4022: a module in the project-known set (a hex dep's `.beam` or an
    /// own `native/*.erl`, supplied by the driver) must not warn.
    #[test]
    fn test_ffi_module_accepts_project_known_modules() {
        let module = empty_module_with_exprs(vec![ffi_proxy("jsx"), ffi_proxy("my_nif")]);
        let mut diags = Vec::new();
        let extra = known_modules(&["jsx", "my_nif"]);

        check_unresolved_ffi_modules(&module, &extra, &mut diags);

        assert!(
            diags.is_empty(),
            "Project-known modules should not warn: {diags:?}"
        );
    }

    /// BT-4022: the project-known set suppresses only its own members — a
    /// genuinely unknown module still warns.
    #[test]
    fn test_ffi_module_still_warns_on_unknown_with_project_known_set() {
        let module = empty_module_with_exprs(vec![ffi_proxy("jsx"), ffi_proxy("typo_mod")]);
        let mut diags = Vec::new();
        let extra = known_modules(&["jsx"]);

        check_unresolved_ffi_modules(&module, &extra, &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("typo_mod"));
        assert_eq!(diags[0].category, Some(DiagnosticCategory::UnresolvedFfi));
    }

    // ── Arity mismatch tests ────────────────────────────────────────────────

    #[test]
    fn test_arity_mismatch_warns_on_wrong_count() {
        // Erlang lists flatten: a extra: b extra2: c — arity 3, but lists:flatten
        // has arities 1 and 2 only
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![
                kwpart("flatten:"),
                kwpart("extra:"),
                kwpart("extra2:"),
            ]),
            arguments: vec![
                Expression::Identifier(ident("a")),
                Expression::Identifier(ident("b")),
                Expression::Identifier(ident("c")),
            ],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("lists:flatten/3"));
        assert!(diags[0].message.contains("expected arity 1 or 2"));
        assert_eq!(diags[0].category, Some(DiagnosticCategory::ArityMismatch));
    }

    #[test]
    fn test_arity_match_no_warning() {
        // Erlang lists reverse: x — arity 1, matches lists:reverse/1
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![kwpart("reverse:")]),
            arguments: vec![Expression::Identifier(ident("x"))],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert!(diags.is_empty(), "Correct arity should not warn");
    }

    /// Builds `Erlang erlang <function>: ... with: ...` with `arity` arguments.
    fn erlang_call(function: &str, arity: usize) -> Expression {
        ffi_call("erlang", function, arity)
    }

    /// Builds `Erlang <module> <function>: ... with: ...` with `arity`
    /// arguments (a unary send for arity 0).
    fn ffi_call(module: &str, function: &str, arity: usize) -> Expression {
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary(module.into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let selector = if arity == 0 {
            MessageSelector::Unary(function.into())
        } else {
            let mut parts = vec![kwpart(&format!("{function}:"))];
            parts.extend(std::iter::repeat_with(|| kwpart("with:")).take(arity - 1));
            MessageSelector::Keyword(parts)
        };
        let args = (0..arity)
            .map(|_| Expression::Identifier(ident("x")))
            .collect();
        Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector,
            arguments: args,
            is_cast: false,
            span: test_span(),
        }
    }

    #[test]
    fn test_arity_multi_arity_erlang_bifs_no_warning() {
        // BT-4101: every real arity of a tabled multi-arity erlang BIF must
        // be accepted — integer_to_binary/2 was rejected ("expected arity 1").
        // Arities verified against `erlang:module_info(exports)` on OTP 28
        // (note: binary_to_list/2 does not exist; only /1 and /3).
        let cases: &[(&str, usize)] = &[
            ("integer_to_binary", 1),
            ("integer_to_binary", 2),
            ("atom_to_binary", 2),
            ("binary_to_atom", 2),
            ("binary_to_list", 3),
            ("spawn", 2),
            ("spawn", 4),
        ];
        for (function, arity) in cases {
            let module = empty_module_with_exprs(vec![erlang_call(function, *arity)]);
            let mut diags = Vec::new();

            check_ffi_arity(&module, &mut diags);

            assert!(
                diags.is_empty(),
                "erlang:{function}/{arity} should not warn, got: {diags:?}"
            );
        }
    }

    #[test]
    fn test_arity_real_otp_arities_no_warning() {
        // BT-4371: the arity table listed only some arities of these
        // functions, so valid calls (which LSP completions even offered)
        // were flagged as `arity_mismatch`.
        let cases: &[(&str, &str, usize)] = &[
            ("os", "getenv", 0),
            ("os", "getenv", 2),
            ("string", "trim", 2),
            ("string", "trim", 3),
            ("lists", "flatten", 2),
            ("string", "split", 3),
            ("io", "format", 3),
            ("file", "read_file", 2),
            ("json", "encode", 2),
        ];
        for (module_name, function, arity) in cases {
            let module = empty_module_with_exprs(vec![ffi_call(module_name, function, *arity)]);
            let mut diags = Vec::new();

            check_ffi_arity(&module, &mut diags);

            assert!(
                diags.is_empty(),
                "{module_name}:{function}/{arity} should not warn, got: {diags:?}"
            );
        }
    }

    #[test]
    fn test_every_curated_ffi_module_is_a_known_otp_module() {
        // BT-4371: a module the curated export table (and so LSP completion)
        // offers must not trip the unresolved-FFI lint. BT-4724: checked
        // against the modules discovered from the installed OTP.
        let Ok(otp) = crate::ffi_type_specs::discover_otp_beam_files() else {
            crate::test_helpers::test_support::skip_or_fail("`erl`");
            return;
        };
        if !otp.discovered {
            crate::test_helpers::test_support::skip_or_fail("OTP discovery");
            return;
        }
        let known = crate::ffi_type_specs::KnownErlangModules::enabled(otp.module_names);
        for module_info in crate::ffi_exports::CURATED_MODULES {
            assert!(
                is_known_erlang_module(module_info.name, &known),
                "curated FFI module `{}` is not in the discovered OTP module set",
                module_info.name
            );
        }
    }

    #[test]
    fn test_arity_every_lsp_completion_is_accepted() {
        // BT-4371: completions and the arity lint share one table, so no
        // offered `Erlang <module> <selector>` may trip `arity_mismatch`.
        for module_info in crate::ffi_exports::CURATED_MODULES {
            for &(function, arity) in module_info.exports {
                let module = empty_module_with_exprs(vec![ffi_call(
                    module_info.name,
                    function,
                    usize::from(arity),
                )]);
                let mut diags = Vec::new();

                check_ffi_arity(&module, &mut diags);

                assert!(
                    diags.is_empty(),
                    "{}:{function}/{arity} should not warn, got: {diags:?}",
                    module_info.name
                );
            }
        }
    }

    #[test]
    fn test_arity_integer_to_binary_invalid_arity_still_warns() {
        // BT-4101: completing the table must not silence the check entirely —
        // integer_to_binary/3 does not exist and must still warn.
        let module = empty_module_with_exprs(vec![erlang_call("integer_to_binary", 3)]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("erlang:integer_to_binary/3"));
        assert!(diags[0].message.contains("expected arity 1 or 2"));
        assert_eq!(diags[0].category, Some(DiagnosticCategory::ArityMismatch));
    }

    #[test]
    fn test_arity_unknown_function_no_warning() {
        // Erlang lists some_unknown_function: x — not in known arities table
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![kwpart("some_unknown_function:")]),
            arguments: vec![Expression::Identifier(ident("x"))],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert!(
            diags.is_empty(),
            "Unknown functions should not trigger arity warnings"
        );
    }

    #[test]
    fn test_ffi_standalone_proxy_warns() {
        // `Erlang typo_mod` as a standalone expression should warn
        let proxy = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("typo_mod".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![proxy]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(&module, &empty_known_modules(), &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("typo_mod"));
    }

    #[test]
    fn test_ffi_package_qualified_erlang_not_warned() {
        // `json@Erlang typo_mod` names a package-scoped
        // `Erlang` class, not the compiler's built-in FFI bridge — it must
        // NOT be treated as an unresolved FFI module lookup, even though
        // `typo_mod` is not a known OTP module name.
        let proxy = Expression::MessageSend {
            receiver: Box::new(Expression::ClassReference {
                name: ident("Erlang"),
                package: Some(ident("json")),
                span: test_span(),
            }),
            selector: MessageSelector::Unary("typo_mod".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![proxy]);
        let mut diags = Vec::new();

        check_unresolved_ffi_modules(&module, &empty_known_modules(), &mut diags);

        assert!(
            diags.is_empty(),
            "Package-qualified `Erlang` should not be treated as the FFI bridge. Got: {diags:?}"
        );
    }

    #[test]
    fn test_arity_check_with_parenthesized_receiver() {
        // (Erlang lists) flatten: a extra: b extra2: c — arity 3, but lists:flatten
        // has arities 1 and 2 only
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let parens = Expression::Parenthesized {
            expression: Box::new(inner_send),
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(parens),
            selector: MessageSelector::Keyword(vec![
                kwpart("flatten:"),
                kwpart("extra:"),
                kwpart("extra2:"),
            ]),
            arguments: vec![
                Expression::Identifier(ident("a")),
                Expression::Identifier(ident("b")),
                Expression::Identifier(ident("c")),
            ],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert_eq!(
            diags.len(),
            1,
            "Parenthesized receiver should not bypass arity check"
        );
        assert!(diags[0].message.contains("lists:flatten/3"));
    }

    fn make_method(body_expr: Expression) -> MethodDefinition {
        MethodDefinition {
            body: vec![ExpressionStatement::bare(body_expr)],
            ..MethodDefinition::test_at("test", test_span())
        }
    }

    #[test]
    fn test_unresolved_class_skips_type_params_in_class() {
        // A class Container(T) with a method referencing T should not warn.
        let mut module = empty_module_with_exprs(vec![]);
        let mut class_def = ClassDefinition::new(
            ident("Container"),
            ident("Object"),
            vec![],
            vec![],
            test_span(),
        );
        class_def.type_params.push(TypeParamDecl {
            name: ident("T"),
            span: test_span(),
        });
        class_def.methods.push(make_method(class_ref("T")));
        module.classes.push(class_def);

        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &ProtocolRegistry::new(), &mut diags);

        assert!(
            diags.is_empty(),
            "Type parameters should not trigger unresolved class warnings within their class"
        );
    }

    #[test]
    fn test_unresolved_class_warns_type_param_outside_class() {
        // T referenced at module level should warn even if a class defines T as a type param.
        let mut module = empty_module_with_exprs(vec![class_ref("T")]);
        let mut class_def = ClassDefinition::new(
            ident("Container"),
            ident("Object"),
            vec![],
            vec![],
            test_span(),
        );
        class_def.type_params.push(TypeParamDecl {
            name: ident("T"),
            span: test_span(),
        });
        module.classes.push(class_def);

        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, false);
        let mut diags = Vec::new();

        check_unresolved_classes(&module, &hierarchy, &ProtocolRegistry::new(), &mut diags);

        assert_eq!(
            diags.len(),
            1,
            "Type param T used outside its class should warn"
        );
    }

    #[test]
    fn test_arity_multi_arity_display() {
        // Erlang lists reverse: a extra: b extra2: c — arity 3
        // lists:reverse has arities 1 and 2, so message should say "1 or 2"
        let inner_send = Expression::MessageSend {
            receiver: Box::new(class_ref("Erlang")),
            selector: MessageSelector::Unary("lists".into()),
            arguments: vec![],
            is_cast: false,
            span: test_span(),
        };
        let outer_send = Expression::MessageSend {
            receiver: Box::new(inner_send),
            selector: MessageSelector::Keyword(vec![
                kwpart("reverse:"),
                kwpart("extra:"),
                kwpart("extra2:"),
            ]),
            arguments: vec![
                Expression::Identifier(ident("a")),
                Expression::Identifier(ident("b")),
                Expression::Identifier(ident("c")),
            ],
            is_cast: false,
            span: test_span(),
        };
        let module = empty_module_with_exprs(vec![outer_send]);
        let mut diags = Vec::new();

        check_ffi_arity(&module, &mut diags);

        assert_eq!(diags.len(), 1);
        assert!(diags[0].message.contains("lists:reverse/3"));
        assert!(diags[0].message.contains("1 or 2"));
    }

    #[test]
    fn test_beamtalk_prefix_accepted() {
        assert!(is_known_erlang_module(
            "beamtalk_dispatch",
            &empty_known_modules()
        ));
        assert!(is_known_erlang_module(
            "beamtalk_runtime",
            &empty_known_modules()
        ));
        assert!(!is_known_erlang_module(
            "my_custom_module",
            &empty_known_modules()
        ));
    }

    // ── Native declaration location tests ────────────────────────────────────

    fn native_decl(module_name: &str) -> crate::ast::NativeDeclaration {
        crate::ast::NativeDeclaration {
            module: ident(module_name),
            method_signatures: Vec::new(),
            comments: CommentAttachment::default(),
            doc_comment: None,
            span: test_span(),
        }
    }

    #[test]
    fn native_declaration_in_non_stub_file_errors() {
        let module = Module {
            native_declarations: vec![native_decl("lists")],
            ..empty_module_with_exprs(vec![])
        };
        let mut diags = Vec::new();

        check_native_declaration_location(&module, false, &mut diags);

        assert_eq!(diags.len(), 1);
        assert_eq!(diags[0].severity, Severity::Error);
        assert!(diags[0].message.contains("only valid in stubs/ directory"));
        // Must carry a category, or `beamtalk lint`'s and MCP's
        // `.filter(|d| d.category.is_some())` silently drop it.
        assert_eq!(
            diags[0].category,
            Some(DiagnosticCategory::NativeDeclarationLocation)
        );
    }

    #[test]
    fn native_declaration_in_stub_file_is_allowed() {
        let module = Module {
            native_declarations: vec![native_decl("lists")],
            ..empty_module_with_exprs(vec![])
        };
        let mut diags = Vec::new();

        check_native_declaration_location(&module, true, &mut diags);

        assert!(diags.is_empty());
    }

    #[test]
    fn module_without_native_declarations_is_always_fine() {
        let module = empty_module_with_exprs(vec![]);
        let mut diags = Vec::new();

        check_native_declaration_location(&module, false, &mut diags);

        assert!(diags.is_empty());
    }

    #[test]
    fn multiple_native_declarations_each_produce_an_error() {
        let module = Module {
            native_declarations: vec![native_decl("lists"), native_decl("maps")],
            ..empty_module_with_exprs(vec![])
        };
        let mut diags = Vec::new();

        check_native_declaration_location(&module, false, &mut diags);

        assert_eq!(diags.len(), 2);
    }
}
