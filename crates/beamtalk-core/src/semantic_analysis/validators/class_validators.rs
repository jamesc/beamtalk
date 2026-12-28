// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Class-hierarchy-dependent validation checks.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Validators that require the `ClassHierarchy` to validate class relationships:
//! - Abstract class instantiation
//! - Concrete classes that inherit an abstract (`subclassResponsibility`) method
//! - Actor `new` vs `spawn` usage
//! - Field name validation in `new:` maps
//! - `self.x` in a class method (a class has no slots, ADR 0153)
//! - Stdlib name shadowing
//! - Value type slot assignment
//! - Cast on value types
//! - Value type `-> Nil` return annotations
//! - Data keyword / class-kind mismatch errors
//! - Object-kind `new`/`new:` usage errors
//! - Opaque `native:` `new`/`new:` usage errors

use crate::ast::{
    ClassKind, ConstructorSelectors, DeclaredKeyword, Expression, Identifier, MessageSelector,
    MethodDefinition, Module, migrate_from_v_version,
};
use crate::ast_walker::{for_each_child, later_cascade_sends, walk_expression, walk_module};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::class_hierarchy::DeclaredType;
use crate::semantic_analysis::string_utils::edit_distance;
use crate::semantic_analysis::type_checker::well_known::WellKnownClass;
use crate::source_analysis::{Diagnostic, DiagnosticCategory, DiagnosticSubject, MethodSide, Span};
use ecow::EcoString;

/// Check for attempts to instantiate abstract classes.
///
/// Walks all expressions looking for `MessageSend` where the receiver is an
/// identifier matching an abstract class and the selector is an instantiation
/// method (`spawn`, `spawnWith:`, `new`, or `new:`).
pub(crate) fn check_abstract_instantiation(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module_with_hierarchy(module, hierarchy, diagnostics, visit_abstract_instantiation);
}

/// Check that every concrete class defines the abstract methods it inherits
/// (BT-6635).
///
/// A method whose body is exactly `self subclassResponsibility`
/// (`MethodInfo::is_abstract`) is one every concrete subclass must define,
/// on either side. A class not marked `abstract` that resolves such a method
/// to an ancestor's placeholder gets a warning naming the method and the
/// class that declared it: the send would raise `subclassResponsibility` at
/// run time. Classes whose recorded surface may be incomplete (a parse error
/// in the chain) are skipped, and the walk stops at a cross-file ancestor,
/// so no placeholder past an unknown class is reported.
pub(crate) fn check_inherited_abstract_methods(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let name = class.name.name.as_str();
        if class.is_abstract
            || hierarchy.is_abstract(name)
            || hierarchy.has_incomplete_surface_in_chain(name)
        {
            continue;
        }
        for (side, methods) in [
            (MethodSide::Instance, hierarchy.all_methods(name)),
            (MethodSide::Class, hierarchy.all_class_methods(name)),
        ] {
            for method in methods
                .iter()
                .filter(|m| m.is_abstract && m.defined_in != name)
            {
                diagnostics.push(inherited_abstract_method_diagnostic(
                    name,
                    side,
                    method,
                    class.name.span,
                ));
            }
        }
    }
}

/// Hint at a generic class that extends a generic class without type arguments
/// (`Base subclass: Same(E)`): what it inherits is `Dynamic`, since nothing
/// links its parameters to the superclass's (BT-7030). A class without type
/// parameters of its own usually means to leave the element type open
/// (`Collection subclass: Tuple`) and gets no hint.
pub(crate) fn check_generic_superclass_arguments(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        if class.type_params.is_empty() || !class.superclass_type_args.is_empty() {
            continue;
        }
        let Some(superclass) = &class.superclass else {
            continue;
        };
        let Some(super_info) = hierarchy
            .superclass_link(class)
            .and_then(|link| hierarchy.get_class(&link))
        else {
            continue;
        };
        if super_info.type_params.is_empty() {
            continue;
        }
        let own: Vec<&str> = class
            .type_params
            .iter()
            .map(|param| param.name.name.as_str())
            .collect();
        // An example to adapt: the parameter of the same name, or else the one
        // at the same position if it isn't the name of another.
        let params = &super_info.type_params;
        let arguments: Vec<&str> = params
            .iter()
            .enumerate()
            .map(|(i, param)| {
                let taken = |name: &&&str| params.iter().any(|p| p.as_str() == **name);
                own.iter()
                    .find(|name| **name == param.as_str())
                    .or(own.get(i).filter(|name| !taken(name)))
                    .copied()
                    .unwrap_or("Object")
            })
            .collect();
        let (name, parent) = (&class.name.name, &superclass.name);
        diagnostics.push(
            Diagnostic::hint(
                format!(
                    "`{name}` extends the generic class `{parent}` without type arguments, so \
                     what it inherits is typed `Dynamic`"
                ),
                superclass.span,
            )
            .with_hint(format!(
                "say what `{parent}`'s type parameters are, for example `{parent}({}) subclass: \
                 {name}({})`",
                arguments.join(", "),
                own.join(", ")
            ))
            .with_category(DiagnosticCategory::TypeAnnotation),
        );
    }
}

/// The diagnostic for `class_name` inheriting the abstract `method` on `side`.
fn inherited_abstract_method_diagnostic(
    class_name: &str,
    side: MethodSide,
    method: &crate::semantic_analysis::class_hierarchy::MethodInfo,
    span: Span,
) -> Diagnostic {
    let selector = &method.selector;
    let declared_in = &method.defined_in;
    let shown = match side {
        MethodSide::Class => format!("class {selector}"),
        MethodSide::Instance => selector.to_string(),
    };
    let hint = if side == MethodSide::Class && selector == "withAll:" && declared_in == "Collection"
    {
        format!(
            "define `class withAll:` to build a `{class_name}` from a list, or use `Enumerable` if `{class_name}` only needs iteration"
        )
    } else {
        format!("define `{shown}` in `{class_name}`, or mark `{class_name}` `abstract`")
    };
    Diagnostic::warning(
        format!(
            "`{class_name}` does not define `{shown}`, which `{declared_in}` declares abstract (`self subclassResponsibility`)"
        ),
        span,
    )
    .with_hint(hint)
    .with_category(DiagnosticCategory::Inheritance)
}

/// Returns true if the selector name is an instantiation method (spawn, new, etc.)
fn is_instantiation_selector(name: &str) -> bool {
    ConstructorSelectors::Instantiation.contains(name)
}

/// Creates a diagnostic for attempting to instantiate an abstract class.
fn abstract_class_error(class_name: &str, span: Span) -> Diagnostic {
    Diagnostic::error(
        format!("Cannot instantiate abstract class `{class_name}`. Subclass it first."),
        span,
    )
    .with_hint(format!(
        "Create a concrete subclass of `{class_name}` and instantiate that instead"
    ))
    .with_category(DiagnosticCategory::Type)
}

/// Visitor for abstract class instantiation checks.
///
/// Called by `walk_expression` on each expression node; the walker handles
/// recursive traversal, so this function only inspects the current node.
fn visit_abstract_instantiation(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for_each_class_send(expr, hierarchy, |name, selector, _, span| {
        if is_instantiation_selector(&selector.name()) && hierarchy.is_abstract(name) {
            diagnostics.push(abstract_class_error(name, span));
        }
    });
}

// ── Class-aware diagnostics ───────────────────────────────────────────────────

/// Extracts a class name from a receiver expression (`Identifier` or `ClassReference`).
///
/// `None` for `json@Late` unless the class called `Late` is known to be `json`'s:
/// otherwise what `hierarchy` knows of the bare name may not be about the class
/// meant, and the check of the package at run time reports it (BT-7121, BT-7180).
fn receiver_class_name<'a>(
    receiver: &'a Expression,
    hierarchy: &ClassHierarchy,
) -> Option<&'a str> {
    match receiver {
        Expression::Identifier(Identifier { name, .. }) => Some(name.as_str()),
        Expression::ClassReference { name, package, .. } => {
            let package = package.as_ref().map(|p| p.name.as_str());
            hierarchy
                .describes_reference(&name.name, package)
                .then_some(name.name.as_str())
        }
        _ => None,
    }
}

/// Calls `f(class_name, selector, arguments, span)` for each message `expr`
/// sends to a receiver written as a class name: the plain send `expr` is, or
/// the later messages of the cascade it is (the folded first message is the
/// plain send the walker reaches on its own). `span` is where a diagnostic
/// about that send is reported.
fn for_each_class_send<'a>(
    expr: &'a Expression,
    hierarchy: &ClassHierarchy,
    mut f: impl FnMut(&'a str, &'a MessageSelector, &'a [Expression], Span),
) {
    if let Expression::MessageSend {
        receiver,
        selector,
        arguments,
        span,
        ..
    } = expr
        && let Some(class_name) = receiver_class_name(receiver, hierarchy)
    {
        f(class_name, selector, arguments, *span);
    }
    for send in later_cascade_sends(expr) {
        if let Some(class_name) = receiver_class_name(send.receiver, hierarchy) {
            f(class_name, send.selector, send.arguments, send.span);
        }
    }
}

/// Walks all expressions in a module, calling `visitor` on each node (pre-order).
///
/// This is a thin adapter over [`walk_module`] that threads the `hierarchy`
/// and `diagnostics` through a closure, allowing callers to pass a simple
/// `fn(&Expression, &ClassHierarchy, &mut Vec<Diagnostic>)` visitor.
fn walk_module_with_hierarchy(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
    visitor: fn(&Expression, &ClassHierarchy, &mut Vec<Diagnostic>),
) {
    walk_module(module, &mut |expr| visitor(expr, hierarchy, diagnostics));
}

/// Error when Actor subclasses use `new` or `new:` instead of `spawn`.
///
/// Actors are process-based and must
/// use `spawn`/`spawnWith:` for instantiation. Using `new`/`new:` on an actor
/// class is always a bug.
pub(crate) fn check_actor_new_usage(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module_with_hierarchy(module, hierarchy, diagnostics, visit_actor_new);
}

/// Creates a diagnostic for using `new`/`new:` on an actor subclass.
fn actor_must_spawn_error(class_name: &str, selector: &str, span: Span) -> Diagnostic {
    Diagnostic::error(
        format!("Actor subclass `{class_name}` must use `spawn` instead of `{selector}`"),
        span,
    )
    .with_hint("Actors are processes — use spawn/spawnWith: instead of new/new:")
    .with_category(DiagnosticCategory::ActorNew)
}

/// Hint attached to every Object-kind `new`/`new:` refusal.
const OBJECT_KIND_NEW_HINT: &str = "Object subclasses are not instantiable. For a stateless service, use class-side methods; for data or a scoped query object, use `Value subclass:`.";

/// Creates a diagnostic for using `new`/`new:` on an Object-kind class.
///
/// A class with a `new` of its own (`Reference`) is instantiable, only not with
/// `new:`, so the hint names the constructor it has. Not for a `new` declared
/// `-> Never` (`SystemAnnouncer`), which only raises.
fn object_kind_new_error(
    class_name: &str,
    selector: &str,
    hierarchy: &ClassHierarchy,
    span: Span,
) -> Diagnostic {
    let has_new = selector == "new:"
        && (hierarchy.has_own_class_method(class_name, "new")
            || hierarchy.chain_has_user_new0(class_name))
        && hierarchy
            .find_class_method(class_name, "new")
            .is_none_or(|m| m.return_type != Some(DeclaredType::simple("Never")));
    let hint = if has_new {
        format!("Use `{class_name} new` to make one; it takes no initial values")
    } else {
        OBJECT_KIND_NEW_HINT.to_string()
    };
    Diagnostic::error(
        format!("Object-kind class `{class_name}` cannot be instantiated with `{selector}`"),
        span,
    )
    .with_hint(hint)
    .with_category(DiagnosticCategory::Type)
}

/// Creates a diagnostic for using `new`/`new:` on an opaque `native:` class.
fn opaque_native_new_error(
    class_name: &str,
    selector: &str,
    hierarchy: &ClassHierarchy,
    span: Span,
) -> Diagnostic {
    let constructors = native_constructor_selectors(class_name, selector, hierarchy);
    let hint = if constructors.is_empty() {
        format!("`{class_name}` declares no class-side constructor to use instead")
    } else {
        format!(
            "Use one of: {}",
            constructors
                .iter()
                .map(|sel| format!("{class_name} {sel}"))
                .collect::<Vec<_>>()
                .join(", ")
        )
    };
    Diagnostic::error(
        format!(
            "`native:` class `{class_name}` cannot be instantiated with `{selector}` — its \
             instances live in its backing Erlang module, not in declared fields"
        ),
        span,
    )
    .with_hint(hint)
    .with_category(DiagnosticCategory::Type)
}

/// The class-side selectors that produce an instance of `class_name`,
/// for the hint on the refusal of `rejected`.
///
/// A class method counts when its declared return type mentions the class,
/// either directly (`now -> DateTime`) or nested in a generic
/// (`from: -> Result(Regex, Error)`), which skips the class-side utilities these
/// classes also carry (`DateTime monotonicNow -> Integer`). Only `rejected`
/// itself is filtered out, so `Queue new: …` can point back at `Queue new`.
/// Mirrors the codegen-side list baked into the runtime error, capped for the
/// same reason.
fn native_constructor_selectors(
    class_name: &str,
    rejected: &str,
    hierarchy: &ClassHierarchy,
) -> Vec<EcoString> {
    let Some(info) = hierarchy.get_class(class_name) else {
        return Vec::new();
    };
    info.class_methods
        .iter()
        .filter(|m| m.selector != rejected)
        .filter(|m| {
            m.return_type
                .as_ref()
                .is_some_and(|t| type_names_class(&t.to_string(), class_name))
        })
        .map(|m| m.selector.clone())
        .take(MAX_HINTED_CONSTRUCTORS)
        .collect()
}

/// How many constructors [`opaque_native_new_error`]'s hint names before it
/// stops. Matches the codegen-side cap so both messages read the same.
const MAX_HINTED_CONSTRUCTORS: usize = 6;

/// Whether the rendered return type `type_display` names `class_name` as a whole
/// identifier — so `Result(DateTime, Error)` matches `DateTime`, while
/// `DateTimeRange` does not match `DateTime`.
///
/// `Self` counts as well: in return position on a class method it resolves to
/// the receiver class (`Collection class>>withAll: -> Self`).
///
/// Return types reach the hierarchy as display strings (they cross the BEAM
/// metadata boundary), so this is a token scan rather than an AST walk.
fn type_names_class(type_display: &str, class_name: &str) -> bool {
    type_display
        .split(|c: char| !c.is_alphanumeric() && c != '_')
        .any(|token| token == class_name || token == "Self")
}

fn visit_actor_new(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for_each_class_send(expr, hierarchy, |class_name, selector, _, span| {
        let sel = selector.name();
        if (sel == "new" || sel == "new:")
            && !WellKnownClass::Actor.is(class_name)
            && hierarchy.is_actor_subclass(class_name)
        {
            diagnostics.push(actor_must_spawn_error(class_name, &sel, span));
        }
    });
}

/// Error when a class that cannot build an instance from
/// field defaults is nonetheless sent `new` or `new:`.
///
/// Object-kind classes are class-method namespaces and should not be
/// instantiated at all; `native:` classes with no declared fields keep their
/// representation inside their backing Erlang module, so the inherited
/// `basicNew` would hand back a correctly-tagged but empty map that only fails
/// later, inside an unrelated method. Classes that define their own class-side
/// `new`/`new:` factory (e.g. `AtomicCounter`, `Ets`, `Random`, `Queue`) are
/// exempt in both cases — those are real constructors.
pub(crate) fn check_object_new_usage(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module_with_hierarchy(module, hierarchy, diagnostics, visit_uninstantiable_new);
    check_object_new_in_class_methods(module, hierarchy, diagnostics);
}

/// Rejects `self new` / `super new` (and `new:`) inside a class method of an
/// Object-kind class, whatever the receiver is spelled as (ADR 0129 §6).
///
/// [`visit_uninstantiable_new`] only fires when the receiver is written as a
/// class name, so `class default => self new` slipped past it. Classes that
/// define their own class-side `new`/`new:` are exempt, as there.
fn check_object_new_in_class_methods(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let class_name = class.name.name.as_str();
        // An unresolved ancestor (cross-file parent in a manifest-less build)
        // makes the kind unknowable: `resolve_class_kind` would fall back to
        // Object and wrongly refuse `new:` on a Value/Actor subclass (BT-4747).
        if !hierarchy.has_class(class_name)
            || hierarchy.has_cross_file_parent(class_name)
            || !matches!(hierarchy.resolve_class_kind(class_name), ClassKind::Object)
        {
            continue;
        }
        for method in &class.class_methods {
            for stmt in &method.body {
                walk_expression(&stmt.expression, &mut |expr| {
                    let mut check = |receiver: &Expression, sel: &str, span: Span| {
                        if matches!(sel, "new" | "new:")
                            && (matches!(receiver, Expression::Super(_))
                                || receiver.is_self())
                            && !hierarchy.has_own_class_method(class_name, sel)
                            // BT-4479/BT-4738: `super new` and `self new` both run
                            // an ancestor's user `class new` when this class has
                            // none of its own; `new:` likewise (ADR 0170 §1).
                            && !inherits_user_constructor(class_name, sel, hierarchy)
                        {
                            diagnostics
                                .push(object_kind_new_error(class_name, sel, hierarchy, span));
                        }
                    };
                    match expr {
                        Expression::MessageSend {
                            receiver,
                            selector,
                            span,
                            ..
                        } => check(receiver, &selector.name(), *span),
                        Expression::Cascade { .. } => {
                            for send in later_cascade_sends(expr) {
                                check(send.receiver, &send.selector.name(), send.span);
                            }
                        }
                        _ => {}
                    }
                });
            }
        }
    }
}

/// Whether an ancestor of `class_name` defines a class-side `selector` (`new` or `new:`)
/// that is user code, which a send to `class_name` then runs (ADR 0170 §1).
fn inherits_user_constructor(class_name: &str, selector: &str, hierarchy: &ClassHierarchy) -> bool {
    if selector == "new" {
        hierarchy.chain_has_user_new0(class_name)
    } else {
        hierarchy.chain_has_user_new_init(class_name)
    }
}

/// Why `ClassName new`/`new:` cannot work for a given receiver.
#[derive(Clone, Copy)]
enum UninstantiableNew {
    /// An Object-kind class — a class-method namespace.
    ObjectKind,
    /// A `native:` class whose instances only its backing module builds.
    OpaqueNative,
}

/// Classifies `class_name new`/`new:`, or `None` when the send is fine.
///
/// Only fires for classes known in the hierarchy (unknown classes get DNU instead).
///
/// The `native:` arm needs `ClassInfo::is_native`, which is set when the class
/// is built from an AST (this compilation unit), from the generated stdlib
/// table, or from `__beamtalk_meta`'s `native` key (BT-4930; a `.beam` built
/// before that key existed decodes as non-native). A `native:` class reached
/// across a package boundary from such an old `.beam` degrades to `None` here
/// and is caught by the raising `new/0` codegen emits instead, which is the
/// same guard the REPL and `perform:` rely on.
fn uninstantiable_new(
    class_name: &str,
    selector: &str,
    hierarchy: &ClassHierarchy,
) -> Option<UninstantiableNew> {
    if !matches!(selector, "new" | "new:")
        || matches!(class_name, "self" | "super")
        || !hierarchy.has_class(class_name)
        || hierarchy.has_own_class_method(class_name, selector)
    {
        return None;
    }
    // Unresolved ancestor: the kind is unknowable here, and the Object
    // fallback would misreport a Value/Actor subclass (BT-4747). The
    // `OpaqueNative` check below does not depend on the kind, so it still runs.
    if !hierarchy.has_cross_file_parent(class_name) {
        match hierarchy.resolve_class_kind(class_name) {
            // BT-4479: an inherited user class-side `new` or `new:` is a real constructor.
            ClassKind::Object if inherits_user_constructor(class_name, selector, hierarchy) => {
                return None;
            }
            ClassKind::Object => return Some(UninstantiableNew::ObjectKind),
            // Actor `new`/`new:` is `check_actor_new_usage`'s territory: it already
            // says "must use `spawn`", which is the fix. Falling through would
            // double-report on the actor natives that declare no fields
            // (`Subprocess`, `ReactiveSubprocess`, `TranscriptStream`) and point at
            // `open:args:`-style constructors that don't address the real problem.
            ClassKind::Actor => return None,
            ClassKind::Value => {}
        }
    }
    // `native:` with no fields of its own. A native class that *does*
    // declare fields (`Package`, `SupervisionNode`) has a real default instance.
    let has_own_fields = hierarchy
        .get_class(class_name)
        .is_some_and(|info| !info.state.is_empty());
    if hierarchy.is_native(class_name) && !has_own_fields {
        return Some(UninstantiableNew::OpaqueNative);
    }
    None
}

/// Builds the diagnostic for a classified bad `new`/`new:` send.
fn uninstantiable_new_error(
    kind: UninstantiableNew,
    class_name: &str,
    selector: &str,
    hierarchy: &ClassHierarchy,
    span: Span,
) -> Diagnostic {
    match kind {
        UninstantiableNew::ObjectKind => {
            object_kind_new_error(class_name, selector, hierarchy, span)
        }
        UninstantiableNew::OpaqueNative => {
            opaque_native_new_error(class_name, selector, hierarchy, span)
        }
    }
}

fn visit_uninstantiable_new(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for_each_class_send(expr, hierarchy, |class_name, selector, _, span| {
        let sel = selector.name();
        if let Some(kind) = uninstantiable_new(class_name, &sel, hierarchy) {
            diagnostics.push(uninstantiable_new_error(
                kind, class_name, &sel, hierarchy, span,
            ));
        }
    });
}

/// Validate field names in `ClassName new: #{field => value}`.
pub(crate) fn check_new_field_names(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module_with_hierarchy(module, hierarchy, diagnostics, visit_new_field_names);
}

fn visit_new_field_names(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for_each_class_send(expr, hierarchy, |class_name, selector, arguments, _| {
        let sel = selector.name();
        if (sel == "new:" || sel == "spawn:")
            && let Some(Expression::MapLiteral { pairs, .. }) = arguments.first()
        {
            let declared_state = hierarchy.all_state(class_name);
            if !declared_state.is_empty() {
                validate_map_field_names(pairs, class_name, &declared_state, diagnostics);
            }
        }
    });
}

/// The one wording for a name that is no declared field of the class, in a map
/// given to a constructor and after `self.`.
fn unknown_field_message(field: &str, class_name: &str) -> String {
    format!("unknown field `{field}` on `{class_name}`")
}

/// Checks that symbol keys in a map literal match declared state fields.
fn validate_map_field_names(
    pairs: &[crate::ast::MapPair],
    class_name: &str,
    declared_state: &[EcoString],
    diagnostics: &mut Vec<Diagnostic>,
) {
    for pair in pairs {
        if let Expression::Literal(crate::ast::Literal::Symbol(sym), sym_span) = &pair.key
            && !declared_state.iter().any(|s| s.as_str() == sym.as_str())
        {
            let fields: Vec<&str> = declared_state.iter().map(EcoString::as_str).collect();
            diagnostics.push(
                Diagnostic::warning(unknown_field_message(sym, class_name), *sym_span)
                    .with_hint(format!("Declared fields: {}", fields.join(", ")))
                    .with_category(DiagnosticCategory::Type)
                    .with_subject(DiagnosticSubject::StateKey {
                        class: class_name.into(),
                        key: sym.as_str().into(),
                    }),
            );
        }
    }
}

/// Warn when a user-defined class name matches a stdlib built-in class name.
///
/// Stdlib class names are protected at runtime (via `update_class` in the runtime).
/// This compile-time warning surfaces the conflict earlier, before the BEAM module
/// even loads. Uses `ClassHierarchy::is_runtime_protected_class` which covers
/// only generated stdlib classes (from `lib/*.bt`) that have the `bt@stdlib@`
/// module prefix and are actually protected at runtime.
///
/// This must NOT be called during stdlib compilation (`stdlib_mode = true`).
/// Call it alongside `validate_primitives`, guarded by `!options.stdlib_mode`.
pub fn check_stdlib_name_shadowing(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    for class in &module.classes {
        let name = class.name.name.as_str();
        if ClassHierarchy::is_runtime_protected_class(name) {
            diagnostics.push(
                Diagnostic::warning(
                    format!(
                        "Class name `{name}` conflicts with a stdlib class. \
                         Loading will fail because stdlib class names are protected."
                    ),
                    class.name.span,
                )
                .with_hint(format!(
                    "Choose a different name. `{name}` is a protected stdlib class name."
                )),
            );
        }
        // `Self` is reserved as a return type keyword
        if name == "Self" {
            diagnostics.push(
                Diagnostic::error(
                    "`Self` is reserved as a return type keyword and cannot be used as a class name"
                        .to_string(),
                    class.name.span,
                )
                .with_hint("Choose a different class name — `Self` refers to the current class type in return annotations")
                .with_category(DiagnosticCategory::Type),
            );
        }
    }
}

/// The one diagnostic text for a protocol named like a stdlib protocol
/// (BT-5890), shared by the module check and the dependency check so every
/// surface says the same thing.
pub(crate) fn stdlib_protocol_reservation_diagnostic(
    name: &str,
    span: crate::source_analysis::Span,
) -> Diagnostic {
    Diagnostic::error(
        format!("`{name}` is a stdlib protocol; rename your protocol"),
        span,
    )
    .with_hint(format!(
        "Stdlib protocol names are reserved, like stdlib class names. \
         Choose a different name than `{name}`."
    ))
    .with_category(DiagnosticCategory::Type)
}

/// Error when a module declares a protocol named like a stdlib protocol
/// (`Printable`, `Comparable`, …) (BT-5890, reverses BT-5338).
///
/// Stdlib protocol names are reserved the way stdlib class names are
/// (see [`check_stdlib_name_shadowing`]). Must NOT be called for stdlib
/// compilation (`stdlib_mode = true`): the stdlib declares them.
pub fn check_stdlib_protocol_reservation(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    for protocol in &module.protocols {
        let name = protocol.name.name.as_str();
        if crate::semantic_analysis::stdlib_protocols::is_reserved_stdlib_protocol_name(name) {
            diagnostics.push(stdlib_protocol_reservation_diagnostic(
                name,
                protocol.name.span,
            ));
        }
    }
}

/// ADR 0103: `handleScope:` is only meaningful on `Object`-kind classes, whose
/// instances may wrap a runtime-backed handle. A declaration on a `Value` or
/// `Actor` class is an advisory diagnostic — `Value`s are structurally sendable
/// and `Actor`s are `SendableRef`, so a handle scope is a no-op there.
pub fn check_handle_scope_on_object(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let Some(scope) = class.handle_scope.as_ref() else {
            continue;
        };
        let kind = hierarchy.resolve_class_kind(&class.name.name);
        if kind == ClassKind::Object {
            continue;
        }
        let kind_name = kind.as_str();
        diagnostics.push(
            Diagnostic::warning(
                format!(
                    "`handleScope:` has no effect on {kind_name} class `{}` — \
                     handle scopes only apply to Object-kind classes",
                    class.name.name
                ),
                scope.span,
            )
            .with_hint(
                "Value classes are structurally sendable and Actor classes are \
                 reference-sendable; remove the `handleScope:` declaration",
            )
            .with_category(DiagnosticCategory::Sendability),
        );
    }
}

// ── Value type slot assignment validation ───────────────────────────────────────

/// Reject `self.slot :=` in Value type methods; warn when it bypasses
/// an overridden `withSlot:` method in Actor methods.
///
/// Value types (ADR 0042) are immutable — direct slot assignment is a compile
/// error. Actors allow direct slot assignment but warn when a custom `with*:`
/// method exists in the hierarchy and would be bypassed.
///
/// `TestCase` is a deliberate, permanent exception to the Value immutability
/// rule — see `is_testcase_subclass` below. It is not a migration
/// in progress: sequential `self.field := value` mutation is the ergonomic,
/// idiomatic way to write test fixtures (setUp, then read/write across
/// assertions), the same way every other xUnit-family framework does it, and
/// rewriting that into `self := self withField:` chains buys type-system
/// purity at the cost of harder-to-write, harder-to-read tests for no bug
/// anyone has hit. Real `Value` subclasses still get the hard compile error.
pub(crate) fn check_value_slot_assignment(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // Instance methods only (inline and standalone Tonel-style
    // `Counter >> setX: v => ...`): class methods hold no state (ADR 0153), so
    // value-type immutability rules do not apply to them.
    for (class_name, side, method) in module.methods_with_owner() {
        // TestCase subclasses are permanently exempt from slot
        // assignment checks (see this function's own doc comment) — not a
        // migration in progress.
        if side != MethodSide::Instance || hierarchy.is_testcase_subclass(class_name) {
            continue;
        }
        let is_value = hierarchy.rejects_slot_assignment(class_name);
        let method_selector = method.selector.name();
        for stmt in &method.body {
            walk_with_self_scope(&stmt.expression, false, &mut |e, self_rebound| {
                check_slot_assignment_at(
                    e,
                    class_name,
                    &method_selector,
                    is_value,
                    self_rebound,
                    hierarchy,
                    diagnostics,
                );
            });
        }
    }
}

/// Checks a single `self.slot := value` node and reports diagnostics.
///
/// Reports an error for value-type classes and a warning for actor classes
/// that have an overriding `withSlot:` method in the hierarchy.
fn report_self_slot_assignment(
    slot_name: &str,
    span: crate::source_analysis::Span,
    class_name: &str,
    method_selector: &str,
    is_value: bool,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let with_selector = crate::synthetic_selectors::with_star_selector(slot_name);
    if is_value {
        diagnostics.push(
            Diagnostic::error(
                format!(
                    "Cannot assign to slot `{slot_name}` on value type \
                     — use `self {with_selector} newValue` to create a new instance"
                ),
                span,
            )
            .with_hint(format!(
                "Value types are immutable. \
                 Use `self {with_selector}` to return a new instance with the updated slot."
            ))
            .with_category(DiagnosticCategory::Type),
        );
    } else if method_selector != with_selector
        && hierarchy.find_method(class_name, &with_selector).is_some()
    {
        // Actor: warn only when we are NOT inside the withSlot: method
        // itself, and the method exists in the hierarchy (user-defined).
        diagnostics.push(
            Diagnostic::warning(
                format!(
                    "Direct slot assignment `self.{slot_name} :=` bypasses \
                     the `{with_selector}` method defined in the class hierarchy"
                ),
                span,
            )
            .with_hint(format!(
                "Consider using `self {with_selector} newValue` \
                 to go through the `{with_selector}` method."
            ))
            .with_category(DiagnosticCategory::Type),
        );
    }
}

/// Checks a single expression node for `self.slot :=` patterns.
///
/// Called via [`walk_expression`] from [`check_value_slot_assignment`]; the
/// walker handles recursive traversal, so this function only inspects the
/// current node.
fn check_slot_assignment_at(
    expr: &Expression,
    class_name: &str,
    method_selector: &str,
    is_value: bool,
    self_rebound: bool,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Expression::Assignment { target, span, .. } = expr
        && let Expression::FieldAccess {
            receiver, field, ..
        } = target.as_ref()
        && receiver.is_self()
        // An undeclared field is `check_undeclared_self_fields`' error; this
        // one would point at a `withX:` that does not exist (BT-6644). That
        // check skips a block that rebinds `self`, so it only owns the write
        // outside one.
        && (self_rebound || !is_undeclared_self_field(class_name, &field.name, hierarchy))
    {
        report_self_slot_assignment(
            field.name.as_str(),
            *span,
            class_name,
            method_selector,
            is_value,
            hierarchy,
            diagnostics,
        );
    }
}

/// Error when `!` (cast) is used on a statically-known value type.
///
/// Value types are not actors — they do not have a mailbox and cannot receive
/// asynchronous messages. Using `!` on a value type receiver is always wrong.
pub(crate) fn check_cast_on_value_type(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    walk_module_with_hierarchy(module, hierarchy, diagnostics, visit_cast_on_value_type);
}

fn visit_cast_on_value_type(
    expr: &Expression,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if let Expression::MessageSend {
        receiver,
        is_cast,
        span,
        ..
    } = expr
    {
        if !is_cast {
            return;
        }
        if let Some(class_name) = receiver_class_name(receiver, hierarchy)
            && hierarchy.has_class(class_name)
            && hierarchy.is_value_subclass(class_name)
        {
            diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "Cannot use ! (cast) on value type `{class_name}`. Value types are not actors."
                        ),
                        *span,
                    )
                    .with_hint("Remove the `!` — value types are not actors and cannot be cast to a message target")
                    .with_category(DiagnosticCategory::Type),
                );
        }
    }
}

// ── Value type `-> Nil` return annotation ─────────────────────────────────────

/// Error when an instance method on a Value type has an explicit `-> Nil`
/// return type annotation.
///
/// Value types (ADR 0042) are immutable transformations — methods should return
/// new values, not perform side effects. A `-> Nil` return type signals a
/// side-effecting void method, which contradicts value-type semantics.
///
/// Class-side methods and `subclassResponsibility` placeholders are exempt.
pub(crate) fn check_value_nil_return(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // Instance methods only, inline and standalone (Tonel-style): class-side
    // methods are exempt.
    for (class_name, side, method) in module.methods_with_owner() {
        if side != MethodSide::Instance || !hierarchy.is_value_subclass(class_name) {
            continue;
        }
        // TestCase is a Value subclass whose assertion methods
        // intentionally return Nil (side-effecting by design). Exempt
        // TestCase and its subclasses from the `-> Nil` lint.
        if hierarchy.is_testcase_subclass(class_name) {
            continue;
        }
        check_method_nil_return(method, class_name, diagnostics);
    }
}

/// Returns `true` if the method body contains a `self subclassResponsibility`
/// call anywhere (including inside `^ self subclassResponsibility`, cascades,
/// or other wrapped forms), marking it as an abstract placeholder that should
/// be exempt from the value `-> Nil` lint.
fn is_subclass_responsibility(method: &MethodDefinition) -> bool {
    let mut found = false;
    for stmt in &method.body {
        walk_expression(&stmt.expression, &mut |e| {
            if found {
                return;
            }
            if matches!(
                e,
                Expression::MessageSend {
                    receiver,
                    selector: MessageSelector::Unary(sel),
                    ..
                } if receiver.is_self()
                    && sel.as_str() == "subclassResponsibility"
            ) {
                found = true;
            }
        });
    }
    found
}

/// Check a single method for `-> Nil` on a value type and push an error diagnostic.
fn check_method_nil_return(
    method: &MethodDefinition,
    class_name: &str,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(return_type) = &method.return_type else {
        return;
    };
    let crate::ast::TypeAnnotation::Simple(id) = return_type else {
        return;
    };
    // `UndefinedObject` is the canonical nil class; `Nil` is its alias
    // (BT-5026), so both spellings are `-> Nil`.
    if !WellKnownClass::from_str(id.name.as_str()).is_some_and(WellKnownClass::is_nil_class) {
        return;
    }
    // Exempt abstract placeholder methods.
    if is_subclass_responsibility(method) {
        return;
    }
    // Exempt iteration/callback methods that accept a Block parameter.
    // These methods delegate side-effects to the block rather than performing
    // them directly on the Value — consistent with Value-type semantics.
    // Handles both `:: Block` (Simple) and `:: Block(E, R)` (Generic).
    let has_block_param = method.parameters.iter().any(|p| match &p.type_annotation {
        Some(crate::ast::TypeAnnotation::Simple(id)) => id.name.as_str() == "Block",
        Some(crate::ast::TypeAnnotation::Generic { base, .. }) => base.name.as_str() == "Block",
        _ => false,
    });
    if has_block_param {
        return;
    }
    let selector = method.selector.name();
    diagnostics.push(
        Diagnostic::error(
            format!(
                "method `{selector}` returns Nil on a Value type \
                 — Value types should not have side-effecting void methods; \
                 consider `Object subclass:` instead"
            ),
            method.span,
        )
        .with_hint(format!(
            "Value types (ADR 0042) are immutable transformations. \
             Move `{class_name}` to inherit from `Object` if it needs void methods."
        ))
        .with_category(DiagnosticCategory::Type),
    );
}

/// Enforce data declaration keywords matching the class kind.
///
/// Checks each class's `state:` / `field:` declarations against the resolved
/// `ClassKind` (via hierarchy propagation) and emits hard errors:
///
/// - `state:` on a Value subclass → "use 'field:' instead"
/// - `field:` on an Actor subclass → "use 'state:' instead"
/// - `state:` or `field:` on an Object subclass → "Object cannot have instance data"
pub(crate) fn check_data_keyword_class_kind(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let class_name = class.name.name.as_str();
        let resolved_kind = hierarchy.resolve_class_kind(class_name);

        // For Object kind, only error if the whole superclass chain is known.
        // resolve_class_kind defaults to Object when a class on it is unknown
        // (a cross-file class, or one that ClassBuilder redefined at run time).
        if resolved_kind == ClassKind::Object && hierarchy.has_cross_file_parent(class_name) {
            continue;
        }

        for decl in &class.state {
            check_keyword_for_kind(
                decl.declared_keyword,
                resolved_kind,
                class_name,
                decl.name.name.as_str(),
                decl.name.span,
                diagnostics,
            );
        }
    }
}

/// Checks a single data declaration keyword against the resolved class kind
/// and emits a compile error if they don't match.
fn check_keyword_for_kind(
    keyword: DeclaredKeyword,
    kind: ClassKind,
    class_name: &str,
    field_name: &str,
    span: crate::source_analysis::Span,
    diagnostics: &mut Vec<Diagnostic>,
) {
    match (kind, keyword) {
        // Correct combinations — no error
        (ClassKind::Value, DeclaredKeyword::Field) | (ClassKind::Actor, DeclaredKeyword::State) => {
        }

        // state: on Value → should be field:
        (ClassKind::Value, DeclaredKeyword::State) => {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Use 'field:' for Value subclass `{class_name}` data declarations, \
                         not 'state:' — `{field_name}` is immutable"
                    ),
                    span,
                )
                .with_hint(format!(
                    "Replace 'state: {field_name}' with 'field: {field_name}'"
                ))
                .with_category(DiagnosticCategory::Type),
            );
        }

        // field: on Actor → should be state:
        (ClassKind::Actor, DeclaredKeyword::Field) => {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Use 'state:' for Actor subclass `{class_name}` data declarations, \
                         not 'field:' — `{field_name}` is mutable process state"
                    ),
                    span,
                )
                .with_hint(format!(
                    "Replace 'field: {field_name}' with 'state: {field_name}'"
                ))
                .with_category(DiagnosticCategory::Type),
            );
        }

        // Any data keyword on Object → Object cannot have instance data
        (ClassKind::Object, _) => {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "Object subclass `{class_name}` cannot have instance data declarations; \
                         use 'Value subclass:' for immutable data or 'Actor subclass:' for mutable state"
                    ),
                    span,
                )
                .with_hint("Change the superclass to 'Value subclass:' or 'Actor subclass:' to allow data declarations")
                .with_category(DiagnosticCategory::Type),
            );
        }
    }
}

// ── Value subclass slot with*: selector collisions ──────────────────────────

/// Error when two `Value subclass:` slots collide on the auto-generated
/// `with*:` setter selector.
///
/// `AutoSlotMethods::with_star_selector` (mirrored by
/// [`crate::synthetic_selectors::with_star_selector`]) only uppercases the
/// *first* letter of a field name to build the setter selector, e.g. `x` →
/// `withX:`. Two slots that differ only by the case of their first letter —
/// `field: x` and `field: X` on the same class — both produce `withX:`. Getter
/// selectors stay case-sensitive and don't collide, but the setter collision
/// would silently duplicate a map key in the generated dispatch/doc/signature
/// maps (last-write-wins or a `core_lint` failure). This validator catches the
/// collision at compile time with a clear diagnostic instead.
pub(crate) fn check_value_slot_case_collision(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        if hierarchy.resolve_class_kind(class.name.name.as_str()) != ClassKind::Value {
            continue;
        }
        // Mirror compute_auto_slot_methods's filter (value_type_codegen.rs):
        // a slot whose `with*:` selector is already user-defined never gets an
        // auto-generated setter, so it can't collide at codegen time either.
        let user_instance_selectors: std::collections::HashSet<String> = class
            .methods
            .iter()
            .map(|m| m.selector.name().to_string())
            .collect();
        let mut seen_by_selector: std::collections::HashMap<String, &str> =
            std::collections::HashMap::new();
        for slot in &class.state {
            let slot_name = slot.name.name.as_str();
            let with_sel = crate::synthetic_selectors::with_star_selector(slot_name);
            if user_instance_selectors.contains(&with_sel) {
                continue;
            }
            if let Some(&first_name) = seen_by_selector.get(&with_sel) {
                let reason = if first_name == slot_name {
                    format!("`{slot_name}` is declared more than once")
                } else {
                    "`with*:` selectors only differ by the case of the slot's first letter"
                        .to_string()
                };
                diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "Slots `{first_name}` and `{slot_name}` on Value subclass \
                             `{}` both produce the setter selector `{with_sel}` — {reason}",
                            class.name.name
                        ),
                        slot.name.span,
                    )
                    .with_hint(if first_name == slot_name {
                        format!("Remove the duplicate `field: {slot_name}` declaration")
                    } else {
                        format!(
                            "Rename `{slot_name}` (or `{first_name}`) so their auto-generated \
                             `with*:` setter selectors no longer collide"
                        )
                    })
                    .with_category(DiagnosticCategory::Type),
                );
            } else {
                seen_by_selector.insert(with_sel, slot_name);
            }
        }
    }
}

// ── ADR 0123: `shapeVersion:` / `migrateFromVN:` validation ─────────────────

/// Compile-time checks for `shapeVersion:` and its `migrateFromVN:` chain
/// (ADR 0123 §1–§2). The literal/duplicate rules for `shapeVersion:` itself
/// are enforced by the parser (mirroring `handleScope:`'s own literal
/// check, since the compiler must read the value without evaluating code);
/// this validator covers what needs the class hierarchy or a method-body
/// walk:
///
/// - `native:` classes reject `shapeVersion:`/`migrateFromVN:` outright —
///   they have no generated `init/1`/`code_change/3` (ADR 0056).
/// - A `migrateFromVN:` with `N >= shapeVersion` is an unreachable-migration
///   warning (gaps are fine; only an at-or-past-current step is dead).
/// - `migrateFromVN:`'s return type, when annotated, must be `Dictionary`.
pub(crate) fn check_shape_version_and_migrations(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let is_native = class.backing_module.is_some();

        if is_native && let Some(sv) = &class.shape_version {
            diagnostics.push(native_shape_clause_error(
                &class.name.name,
                "shapeVersion:",
                sv.span,
            ));
        }

        let declared_version = class.effective_shape_version();

        for method in &class.class_methods {
            let selector_text = method.selector.name();
            let Some(n) = migrate_from_v_version(&selector_text) else {
                continue;
            };

            if is_native {
                diagnostics.push(native_shape_clause_error(
                    &class.name.name,
                    &selector_text,
                    method.span,
                ));
                continue;
            }

            if n >= declared_version {
                diagnostics.push(
                    Diagnostic::warning(
                        format!(
                            "`{selector_text}` is unreachable — `{}`'s shapeVersion is {declared_version}",
                            class.name.name
                        ),
                        method.span,
                    )
                    .with_hint(format!(
                        "Remove `{selector_text}` or bump `shapeVersion:` above {n}"
                    ))
                    .with_category(DiagnosticCategory::Type),
                );
            }

            if let Some(rt) = &method.return_type {
                // A map shape (ADR 0147) is a `Dictionary` at runtime, so it satisfies this.
                if rt.type_name() != "Dictionary"
                    && !matches!(rt, crate::ast::TypeAnnotation::Shape { .. })
                {
                    diagnostics.push(
                        Diagnostic::error(
                            format!(
                                "`{selector_text}` must return `Dictionary`, found `{}`",
                                rt.type_name()
                            ),
                            method.span,
                        )
                        .with_category(DiagnosticCategory::Type),
                    );
                }
            }
        }
    }
}

/// A `shapeVersion:`/`migrateFromVN:` clause on a `native:` class — they
/// compile to a facade with no generated `init/1`/`code_change/3` to carry
/// a shape version at all (ADR 0056, ADR 0123 §3).
fn native_shape_clause_error(class_name: &str, clause: &str, span: Span) -> Diagnostic {
    Diagnostic::error(
        format!(
            "`{clause}` is not supported on native class `{class_name}` — native classes have \
             no generated init/1 or code_change/3 (ADR 0056)"
        ),
        span,
    )
    .with_category(DiagnosticCategory::Type)
}

/// ADR 0153: a class has no slots, so `self.x` (read or write) in a class
/// method is a compile error — on every surface, from this one diagnostic.
///
/// Covers `class` methods in a class body and standalone `Foo class >> sel`
/// definitions. Nested blocks are walked; a `self.x` written in an instance
/// method is untouched.
pub(crate) fn check_class_side_self_field_access(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let class_side = module
        .classes
        .iter()
        .flat_map(|c| c.class_methods.iter())
        .chain(
            module
                .method_definitions
                .iter()
                .filter(|m| m.is_class_method)
                .map(|m| &m.method),
        );
    for method in class_side {
        for stmt in &method.body {
            report_class_side_self_fields(&stmt.expression, diagnostics);
        }
    }
}

/// Reports each `self.x` under `expr`. A block that declares its own `self`
/// parameter (`[:self | self.total := 1]`, as `ClassBuilder` method blocks do)
/// rebinds `self`, so its body is the block's own instance side and is skipped.
fn report_class_side_self_fields(expr: &Expression, diagnostics: &mut Vec<Diagnostic>) {
    if let Expression::Block(block) = expr
        && block.parameters.iter().any(|p| p.name == "self")
    {
        return;
    }
    if let Expression::FieldAccess {
        receiver,
        field,
        span,
    } = expr
        && receiver.is_self()
    {
        diagnostics.push(class_side_self_field_error(&field.name, *span));
    }
    for_each_child(expr, &mut |child| {
        report_class_side_self_fields(child, diagnostics);
    });
}

fn class_side_self_field_error(field: &str, span: Span) -> Diagnostic {
    Diagnostic::error(
        format!("`self.{field}` in a class method: a class has no slots."),
        span,
    )
    .with_hint("`self.x` reads an instance's state. Class methods have none.")
    .with_category(DiagnosticCategory::Type)
}

/// Reading or writing `self.x` where `x` is not a declared field of the class
/// or an ancestor is a compile error (BT-6644).
///
/// Without it the read compiles and fails at run time with "key not found",
/// the typical cause being `self.msgId` written for the unary send
/// `self msgId`. Classes whose field set is not fully known here stay exempt:
/// - a chain with a superclass whose definition the compiler cannot see;
/// - a chain recovered from a file with parse errors;
/// - `TestCase` subclasses (fixture fields are set in `setUp`);
/// - `native:` classes;
/// - a chain with a `fieldAt:put:` / `perform:` sender (it can add a field);
/// - classes not in the hierarchy (a standalone method on a class from
///   another file).
///
/// Class-side methods are
/// `check_class_side_self_field_access`'s territory (ADR 0153).
pub(crate) fn check_undeclared_self_fields(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for (class_name, side, method) in module.methods_with_owner() {
        if side != MethodSide::Instance || !fields_fully_known(class_name, hierarchy) {
            continue;
        }
        let declared = hierarchy.all_state(class_name);
        for stmt in &method.body {
            report_undeclared_self_fields(
                &stmt.expression,
                class_name,
                &declared,
                hierarchy,
                diagnostics,
            );
        }
    }
}

/// Whether every field of `class_name` is declared in source this hierarchy has seen.
fn fields_fully_known(class_name: &str, hierarchy: &ClassHierarchy) -> bool {
    hierarchy.has_class(class_name)
        // `TestCase` fixtures set fields in `setUp` with no declaration (the
        // permanent exemption `check_value_slot_assignment` documents).
        && !hierarchy.is_testcase_subclass(class_name)
        && !hierarchy.has_cross_file_parent(class_name)
        && !hierarchy.has_incomplete_surface_in_chain(class_name)
        // `fieldAt:put:` / `perform:` can add a field at run time (ADR 0124 §6),
        // so a chain with such a method has no closed field set.
        && !hierarchy
            .ancestors(class_name)
            .any(|info| info.is_native || info.has_dynamic_field_writer)
}

/// The one rule for "`self.field` names no declared field", shared by
/// [`check_undeclared_self_fields`] (which reports it) and
/// [`check_slot_assignment_at`] (which stands down for it).
fn is_undeclared_self_field(class_name: &str, field: &str, hierarchy: &ClassHierarchy) -> bool {
    fields_fully_known(class_name, hierarchy)
        && !hierarchy
            .all_state(class_name)
            .iter()
            .any(|d| d.as_str() == field)
}

/// Pre-order walk like [`walk_expression`] that also tells `visit` whether the
/// node sits inside a block with its own `self` parameter (`[:self | …]`,
/// which rebinds `self`).
fn walk_with_self_scope(
    expr: &Expression,
    self_rebound: bool,
    visit: &mut dyn FnMut(&Expression, bool),
) {
    visit(expr, self_rebound);
    let rebinds =
        matches!(expr, Expression::Block(b) if b.parameters.iter().any(|p| p.name == "self"));
    for_each_child(expr, &mut |child| {
        walk_with_self_scope(child, self_rebound || rebinds, visit);
    });
}

fn report_undeclared_self_fields(
    expr: &Expression,
    class_name: &str,
    declared: &[EcoString],
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    // A block with its own `self` parameter rebinds `self` (ClassBuilder method blocks).
    if let Expression::Block(block) = expr
        && block.parameters.iter().any(|p| p.name == "self")
    {
        return;
    }
    if let Expression::FieldAccess {
        receiver,
        field,
        span,
    } = expr
        && receiver.is_self()
        && is_undeclared_self_field(class_name, &field.name, hierarchy)
    {
        diagnostics.push(undeclared_self_field_error(
            &field.name,
            class_name,
            declared,
            hierarchy,
            *span,
        ));
    }
    for_each_child(expr, &mut |child| {
        report_undeclared_self_fields(child, class_name, declared, hierarchy, diagnostics);
    });
}

fn undeclared_self_field_error(
    field: &str,
    class_name: &str,
    declared: &[EcoString],
    hierarchy: &ClassHierarchy,
    span: Span,
) -> Diagnostic {
    let hint = if hierarchy.find_method(class_name, field).is_some() {
        format!("did you mean `self {field}`? `{class_name}` has a unary method `{field}`.")
    } else if let Some(close) = declared
        .iter()
        .filter(|d| edit_distance(d, field) <= 2)
        .min_by_key(|d| edit_distance(d, field))
    {
        format!("did you mean `self.{close}`?")
    } else if declared.is_empty() {
        format!("`{class_name}` declares no fields")
    } else {
        let names: Vec<&str> = declared.iter().map(EcoString::as_str).collect();
        format!("Declared fields: {}", names.join(", "))
    };
    Diagnostic::error(unknown_field_message(field, class_name), span)
        .with_hint(hint)
        .with_category(DiagnosticCategory::Type)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::ClassHierarchy;
    use crate::source_analysis::Severity;
    use crate::test_helpers::test_support::parse_ok;

    /// `Future` is no built-in class (BT-6994), so a package may define its own.
    #[test]
    fn future_class_name_is_free() {
        let module = parse_ok("Object subclass: Future\n  value => 1");
        assert_eq!(module.classes.len(), 1);
        let mut diagnostics = Vec::new();
        check_stdlib_name_shadowing(&module, &mut diagnostics);
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// A class named `Integer` (generated stdlib) SHOULD trigger the warning.
    #[test]
    fn stdlib_class_triggers_shadowing_warning() {
        let module = parse_ok("Object subclass: Integer\n  value => 1");
        assert_eq!(module.classes.len(), 1);
        let mut diagnostics = Vec::new();
        check_stdlib_name_shadowing(&module, &mut diagnostics);
        assert_eq!(diagnostics.len(), 1);
        assert!(diagnostics[0].message.contains("Integer"));
    }

    /// A class named `Self` should be rejected.
    #[test]
    fn self_as_class_name_is_error() {
        let module = parse_ok("Object subclass: Self\n  value => 1");
        let mut diagnostics = Vec::new();
        check_stdlib_name_shadowing(&module, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected error for class named Self, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].message.contains("reserved"));
    }

    // ── BT-5890: stdlib protocol names are reserved ────────────────────────────

    /// Every stdlib protocol name is rejected, each with the shared text.
    #[test]
    fn every_stdlib_protocol_name_is_reserved() {
        // The documented reserved set, pinned so the docs cannot drift.
        let mut baked: Vec<&str> =
            crate::semantic_analysis::stdlib_protocols::stdlib_protocol_names()
                .iter()
                .map(EcoString::as_str)
                .collect();
        baked.sort_unstable();
        assert_eq!(
            baked,
            [
                "Comparable",
                "Enumerable",
                "JsonMappable",
                "JsonRepresentable",
                "Printable"
            ]
        );
        for name in baked {
            let module = parse_ok(&format!("Protocol define: {name}\n  size -> Integer"));
            let mut diagnostics = Vec::new();
            check_stdlib_protocol_reservation(&module, &mut diagnostics);
            assert_eq!(diagnostics.len(), 1, "{name}: {diagnostics:?}");
            assert_eq!(diagnostics[0].severity, Severity::Error);
            assert_eq!(
                diagnostics[0].message.as_str(),
                format!("`{name}` is a stdlib protocol; rename your protocol")
            );
        }
    }

    /// A protocol with an unreserved name is accepted.
    #[test]
    fn non_stdlib_protocol_name_is_accepted() {
        let module = parse_ok("Protocol define: Displayable\n  size -> Integer");
        let mut diagnostics = Vec::new();
        check_stdlib_protocol_reservation(&module, &mut diagnostics);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    /// The reservation check does not stop at the first violation.
    #[test]
    fn every_reserved_protocol_in_a_module_is_reported() {
        let module = parse_ok(
            "Protocol define: Printable\n  size -> Integer\n\n\
             Protocol define: Comparable\n  size -> Integer",
        );
        let mut diagnostics = Vec::new();
        check_stdlib_protocol_reservation(&module, &mut diagnostics);
        assert_eq!(diagnostics.len(), 2, "{diagnostics:?}");
    }

    // ── Value type slot assignment tests ───────────────────────────────────────

    /// `self.slot :=` inside a Value subclass method is a compile error.
    #[test]
    fn value_subclass_slot_assign_is_error() {
        let src = "Value subclass: Point\n  state: x = 0\n  setX: v => self.x := v";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for slot assignment in value type, got: {diagnostics:?}"
        );
        assert_eq!(
            diagnostics[0].severity,
            Severity::Error,
            "Expected error severity, got: {:?}",
            diagnostics[0].severity
        );
        assert!(
            diagnostics[0].message.contains("value type"),
            "Expected 'value type' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// `self.slot :=` inside an Actor subclass method is allowed (no diagnostic).
    #[test]
    fn actor_subclass_slot_assign_is_allowed() {
        let src = "Actor subclass: Counter\n  state: value = 0\n  increment => self.value := self.value + 1";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for actor slot assignment, got: {diagnostics:?}"
        );
    }

    /// `self.slot :=` in an Actor method warns when `withSlot:` is overridden in the hierarchy.
    #[test]
    fn actor_slot_assign_warns_when_with_selector_overridden() {
        // The class defines both `withValue:` (custom override) and a method that
        // directly assigns `self.value :=` — the validator should warn.
        let src = "Actor subclass: BankAccount\n  state: value = 0\n  withValue: v => v\n  setDirectly: v => self.value := v";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 bypass warning, got: {diagnostics:?}"
        );
        assert_eq!(
            diagnostics[0].severity,
            Severity::Warning,
            "Expected warning severity"
        );
        assert!(
            diagnostics[0].message.contains("bypasses"),
            "Expected 'bypasses' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Inside `withValue:` itself, `self.value :=` is NOT warned (it's the implementation).
    #[test]
    fn no_bypass_warning_inside_with_selector_method() {
        let src =
            "Actor subclass: BankAccount\n  state: value = 0\n  withValue: v => self.value := v";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no warning inside withValue: implementation, got: {diagnostics:?}"
        );
    }

    /// `self.slot :=` in an Object subclass (neither Value nor Actor) is allowed without warning.
    #[test]
    fn object_subclass_slot_assign_no_diagnostic() {
        let src = "Object subclass: Plain\n  state: x = 0\n  setX: v => self.x := v";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for Object subclass slot assignment, got: {diagnostics:?}"
        );
    }

    /// `self.slot :=` nested inside a block within a Value subclass method is still an error.
    /// `self.slot :=` nested inside a block within a Value subclass method is still an error.
    #[test]
    fn value_slot_assign_inside_block_is_error() {
        let src = "Value subclass: Point\n  state: x = 0\n  setX: v => [self.x := v] value";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for slot assignment inside block in value type, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
    }

    /// Standalone method definition (`Point >> setX: v => self.x := v`) on a Value subclass
    /// must be caught by the `module.method_definitions` path.
    #[test]
    fn value_standalone_method_slot_assign_is_error() {
        // class declared separately; standalone method adds a mutating method to the value type
        let src = "Value subclass: Point\n  state: x = 0\nPoint >> setX: v => self.x := v";
        let module = parse_ok(src);
        assert_eq!(
            module.method_definitions.len(),
            1,
            "Expected 1 standalone method definition"
        );
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_assignment(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for standalone method slot assignment on value type, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
    }

    // Cast (!) on value type tests

    #[test]
    fn cast_on_value_type_is_error() {
        // `Point` is a Value subclass, so `Point foo!` should produce an error
        let src = "Value subclass: Point\n  state: x = 0\n  doStuff => Point foo!";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_cast_on_value_type(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for cast on value type, got: {diagnostics:?}"
        );
        assert!(
            diagnostics[0]
                .message
                .contains("Cannot use ! (cast) on value type"),
            "Expected value-type cast error, got: {}",
            diagnostics[0].message
        );
    }

    #[test]
    fn cast_on_actor_type_is_ok() {
        // Actor subclass should NOT produce an error for cast
        let src = "Actor subclass: Worker\n  doStuff => Worker foo!";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_cast_on_value_type(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no errors for cast on actor type, got: {diagnostics:?}"
        );
    }

    #[test]
    fn value_instance_method_nil_return_is_error() {
        let src = "Value subclass: MyVal\n  doSomething -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for -> Nil on value type, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("doSomething"),
            "Expected selector in message, got: {:?}",
            diagnostics[0].message
        );
    }

    /// Value class-side method with `-> Nil` is exempt.
    #[test]
    fn value_class_method_nil_return_is_exempt() {
        let src = "Value subclass: MyVal\n  class create -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for class-side -> Nil, got: {diagnostics:?}"
        );
    }

    /// Object instance method with `-> Nil` is not flagged.
    #[test]
    fn object_instance_method_nil_return_is_exempt() {
        let src = "Object subclass: MyObj\n  doSomething -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for Object -> Nil, got: {diagnostics:?}"
        );
    }

    /// Actor instance method with `-> Nil` is not flagged.
    #[test]
    fn actor_instance_method_nil_return_is_exempt() {
        let src = "Actor subclass: MyActor\n  doSomething -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for Actor -> Nil, got: {diagnostics:?}"
        );
    }

    /// Value instance method with a Block parameter and `-> Nil` is exempt (iteration pattern).
    #[test]
    fn value_block_param_nil_return_is_exempt() {
        let src = "Value subclass: MyVal\n  each: block :: Block -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for Block-param -> Nil (iteration pattern), got: {diagnostics:?}"
        );
    }

    /// Value instance method WITHOUT a Block parameter and `-> Nil` is still an error.
    #[test]
    fn value_no_block_param_nil_return_is_error() {
        let src = "Value subclass: MyVal\n  sideEffect -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected error for -> Nil without Block param, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
    }

    /// Value instance method with `self subclassResponsibility` is exempt.
    #[test]
    fn value_subclass_responsibility_nil_return_is_exempt() {
        let src = "Value subclass: MyVal\n  doSomething -> Nil => self subclassResponsibility";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for subclassResponsibility placeholder, got: {diagnostics:?}"
        );
    }

    /// `^ self subclassResponsibility` (early-return form) is also exempt.
    #[test]
    fn value_subclass_responsibility_early_return_is_exempt() {
        let src = "Value subclass: MyVal\n  doSomething -> Nil => ^ self subclassResponsibility";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no error for ^ self subclassResponsibility, got: {diagnostics:?}"
        );
    }

    /// Standalone (Tonel-style) Value method with `-> Nil` is also an error.
    #[test]
    fn standalone_value_method_nil_return_is_error() {
        let src = "Value subclass: MyVal\n  doSomething => nil\nMyVal >> doVoid -> Nil => nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_nil_return(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for standalone -> Nil on value type, got: {diagnostics:?}"
        );
        assert!(
            diagnostics[0].message.contains("doVoid"),
            "Expected selector in message, got: {:?}",
            diagnostics[0].message
        );
    }

    // --- Data keyword / class-kind mismatch errors ---

    #[test]
    fn state_on_value_errors() {
        let src = "Value subclass: Point\n  state: x = 0\n  state: y = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            2,
            "Expected 2 errors for state: on Value, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("field:"));
        assert!(diagnostics[0].message.contains("not 'state:'"));
    }

    #[test]
    fn field_on_actor_errors() {
        let src = "Actor subclass: Counter\n  field: count = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for field: on Actor, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("state:"));
        assert!(diagnostics[0].message.contains("not 'field:'"));
    }

    #[test]
    fn state_on_object_errors() {
        let src = "Object subclass: BadObj\n  state: x = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for state: on Object, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("cannot have instance data"));
    }

    /// ADR 0124 B1: `late state:` on an `Object` subclass hits the same
    /// "cannot have instance data" error as an eager one — `late` doesn't
    /// exempt it, since `Object` never holds instance data at all.
    #[test]
    fn late_state_on_object_errors() {
        let src = "Object subclass: BadObj\n  late state: x :: Integer";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for late state: on Object, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("cannot have instance data"));
    }

    #[test]
    fn field_on_object_errors() {
        let src = "Object subclass: BadObj\n  field: x = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for field: on Object, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("cannot have instance data"));
    }

    /// The kind of a class is unknown while any class on its chain is, not
    /// only its direct superclass.
    #[test]
    fn field_below_an_unknown_ancestor_no_error() {
        let src = "Unknown subclass: Middle\n\nMiddle subclass: Low\n  field: x = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no errors below an unknown class, got: {diagnostics:?}"
        );
    }

    #[test]
    fn field_on_value_no_error() {
        let src = "Value subclass: Point\n  field: x = 0\n  field: y = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no errors for field: on Value, got: {diagnostics:?}"
        );
    }

    #[test]
    fn state_on_actor_no_error() {
        let src = "Actor subclass: Counter\n  state: count = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no errors for state: on Actor, got: {diagnostics:?}"
        );
    }

    #[test]
    fn indirect_value_subclass_state_errors() {
        // A class that inherits from a Value subclass should also get errors
        // when using state: instead of field:
        let src = "Value subclass: Shape\n  field: color = \"red\"\n\nShape subclass: Circle\n  state: radius = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for state: on indirect Value subclass, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("Circle"));
        assert!(diagnostics[0].message.contains("field:"));
    }

    #[test]
    fn object_no_state_no_error() {
        // Object subclass with no data declarations should produce no errors
        let src = "Object subclass: Helper\n  class doStuff => 42";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no errors for Object without data, got: {diagnostics:?}"
        );
    }

    #[test]
    fn testcase_subclass_state_errors() {
        // TestCase subclasses are not exempt from this check
        let src = "Value subclass: TestCase\n  field: name = \"\"\n\nTestCase subclass: MyTest\n  state: counter = nil";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_data_keyword_class_kind(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for state: on TestCase subclass, got: {diagnostics:?}"
        );
        assert!(diagnostics[0].severity == Severity::Error);
        assert!(diagnostics[0].message.contains("field:"));
    }

    // ── Value subclass slot with*: selector collision tests ──────────────────

    /// Two slots differing only by the case of their first letter (`x`/`X`) both
    /// produce the `withX:` setter selector — this must be a compile error.
    #[test]
    fn value_subclass_case_insensitive_setter_collision_is_error() {
        let src = "Value subclass: Weird\n  field: x = 0\n  field: X = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_case_collision(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for colliding withX: selector, got: {diagnostics:?}"
        );
        assert_eq!(diagnostics[0].severity, Severity::Error);
        assert!(
            diagnostics[0].message.contains("withX:"),
            "Expected message to mention the colliding selector `withX:`, got: {}",
            diagnostics[0].message
        );
    }

    /// Exact duplicate slot names (same name declared twice) also collide on
    /// the setter selector, but get a "declared more than once" message rather
    /// than the case-collision wording (which would be misleading since the
    /// names don't differ in case at all).
    #[test]
    fn value_subclass_exact_duplicate_slot_name_is_error() {
        let src = "Value subclass: Dup\n  field: x = 0\n  field: x = 1";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_case_collision(&module, &hierarchy, &mut diagnostics);
        assert_eq!(
            diagnostics.len(),
            1,
            "Expected 1 error for duplicate slot name, got: {diagnostics:?}"
        );
        assert!(
            diagnostics[0].message.contains("declared more than once"),
            "Expected 'declared more than once' in message, got: {}",
            diagnostics[0].message
        );
    }

    /// Slots with distinct first letters (`x`/`y`) never collide.
    #[test]
    fn value_subclass_distinct_slots_no_collision() {
        let src = "Value subclass: Point\n  field: x = 0\n  field: y = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_case_collision(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for non-colliding slots, got: {diagnostics:?}"
        );
    }

    /// A user-defined `withX:` method suppresses the auto-generated setter for
    /// *both* colliding slots (mirrors `compute_auto_slot_methods`'s filter in
    /// `value_type_codegen.rs`), so codegen never emits a duplicate map key —
    /// the validator must not flag this as a collision either.
    #[test]
    fn value_subclass_user_defined_setter_suppresses_collision() {
        let src = "Value subclass: Weird\n  field: x = 0\n  field: X = 0\n  withX: v => v";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_case_collision(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics when a user-defined withX: suppresses both \
             auto-generated setters, got: {diagnostics:?}"
        );
    }

    /// Actor subclasses (`state:`) are exempt — the collision check only
    /// applies to Value subclass auto-generated accessors.
    #[test]
    fn actor_subclass_case_insensitive_slots_no_collision_check() {
        let src = "Actor subclass: Weird\n  state: x = 0\n  state: X = 0";
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_value_slot_case_collision(&module, &hierarchy, &mut diagnostics);
        assert!(
            diagnostics.is_empty(),
            "Expected no diagnostics for Actor subclass (auto slot methods are Value-only), got: {diagnostics:?}"
        );
    }

    // ── BT-6635: inherited abstract (`subclassResponsibility`) methods ──

    fn inherited_abstract_diagnostics(src: &str) -> Vec<Diagnostic> {
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build(&module);
        let mut diagnostics = Vec::new();
        check_inherited_abstract_methods(&module, &hierarchy, &mut diagnostics);
        diagnostics
    }

    /// A `Collection` subclass without `class withAll:` gets the warning, with
    /// the `Enumerable` hint.
    #[test]
    fn collection_subclass_without_with_all_warns() {
        let diagnostics = inherited_abstract_diagnostics(
            "Collection subclass: Bag2\n  size => 0\n  do: _b => nil\n  printString => \"Bag2\"",
        );
        assert_eq!(diagnostics.len(), 1, "got: {diagnostics:?}");
        let d = &diagnostics[0];
        assert_eq!(d.severity, Severity::Warning);
        assert_eq!(d.category, Some(DiagnosticCategory::Inheritance));
        assert_eq!(
            d.message,
            "`Bag2` does not define `class withAll:`, which `Collection` declares abstract (`self subclassResponsibility`)"
        );
        assert_eq!(
            d.hint.as_deref(),
            Some(
                "define `class withAll:` to build a `Bag2` from a list, or use `Enumerable` if `Bag2` only needs iteration"
            )
        );
    }

    /// The same class with the builder, and the instance-side abstract methods
    /// it inherits, is clean.
    #[test]
    fn collection_subclass_with_with_all_is_clean() {
        let diagnostics = inherited_abstract_diagnostics(
            "Collection subclass: Bag2\n  class withAll: l => self new\n  size => 0\n  do: _b => nil\n  printString => \"Bag2\"",
        );
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// Leaving out an instance-side abstract method names it.
    #[test]
    fn collection_subclass_without_do_warns() {
        let diagnostics = inherited_abstract_diagnostics(
            "Collection subclass: Bag2\n  class withAll: l => self new\n  size => 0\n  printString => \"Bag2\"",
        );
        assert_eq!(diagnostics.len(), 1, "got: {diagnostics:?}");
        assert!(
            diagnostics[0]
                .message
                .starts_with("`Bag2` does not define `do:`,"),
            "got: {diagnostics:?}"
        );
        assert_eq!(
            diagnostics[0].hint.as_deref(),
            Some("define `do:` in `Bag2`, or mark `Bag2` `abstract`")
        );
    }

    /// A class marked `abstract` is exempt.
    #[test]
    fn abstract_collection_subclass_is_exempt() {
        let diagnostics =
            inherited_abstract_diagnostics("abstract Collection subclass: Bag2\n  size => 0");
        assert!(diagnostics.is_empty(), "got: {diagnostics:?}");
    }

    /// The general rule, for a user hierarchy: an override anywhere between the
    /// declaring class and the concrete class satisfies it; a class-side
    /// abstract method is checked too; `^ self subclassResponsibility` counts.
    #[test]
    fn user_hierarchy_abstract_methods() {
        let src = "abstract Object subclass: Shape\n  area => self subclassResponsibility\n  name => ^ self subclassResponsibility\n  class unit => self subclassResponsibility\n\
                   Shape subclass: Square\n  area => 1\n\
                   Square subclass: Tile\n  name => \"tile\"\n  class unit => #cm";
        let diagnostics = inherited_abstract_diagnostics(src);
        let messages: Vec<&str> = diagnostics.iter().map(|d| d.message.as_str()).collect();
        assert_eq!(
            messages,
            vec![
                "`Square` does not define `name`, which `Shape` declares abstract (`self subclassResponsibility`)",
                "`Square` does not define `class unit`, which `Shape` declares abstract (`self subclassResponsibility`)",
            ],
            "Tile defines `name` and `class unit` and inherits Square's `area`"
        );
    }

    /// Only a body that is exactly `self subclassResponsibility` is abstract:
    /// a method that raises it on one path has a real default.
    #[test]
    fn conditional_subclass_responsibility_is_not_abstract() {
        let src = "abstract Object subclass: Shape\n  area => self isNil ifTrue: [self subclassResponsibility] ifFalse: [0]\n\
                   Shape subclass: Square\n  size => 1";
        assert!(inherited_abstract_diagnostics(src).is_empty());
    }
}
