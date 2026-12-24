// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Reserved internal-namespace name validation.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Beamtalk's codegen reserves a `__`-prefixed map-key namespace inside
//! actor/object state: `__methods__` and `__class_mod__` (dispatch metadata),
//! and `__local__<name>` control-flow threading temporaries. The
//! runtime's `beamtalk_actor:strip_local_temps/1` deletes every
//! `__local__`-prefixed key from committed state on each dispatch, and
//! `changed_state_keys/2` excludes the same prefix from watch notifications.
//!
//! Nothing at the language level guards this namespace — the lexer admits
//! leading-underscore identifiers. A user declaration whose name lands in it
//! (e.g. `state: __local__balance :: Integer = 0`) would be stored under the
//! bare atom `'__local__balance'` and then **silently stripped from persisted
//! state on every commit** — silent data loss. This validator rejects such
//! names at compile time so the collision is impossible by construction.

use crate::ast::{Expression, Identifier, MethodDefinition, Module};
use crate::ast_walker::walk_module;
use crate::semantic_analysis::{ClassHierarchy, extract_pattern_bindings};
use crate::source_analysis::{Diagnostic, Span};

/// The reserved-namespace prefix. Codegen-internal state keys
/// (`__local__<name>`, `__methods__`, `__class_mod__`) all begin with a double
/// underscore; reserving the whole prefix — rather than an explicit blocklist —
/// keeps future internal keys safe by construction.
const RESERVED_PREFIX: &str = "__";

/// Returns `true` if `name` falls in the compiler's reserved internal
/// state-key namespace.
///
/// A single leading underscore (`_unused`) is the conventional "intentionally
/// ignored" marker and stays allowed — only the double-underscore prefix is
/// reserved.
fn is_reserved_internal_name(name: &str) -> bool {
    name.starts_with(RESERVED_PREFIX)
}

/// Reject user-chosen names that collide with the compiler's reserved
/// internal state-key namespace (the `__` prefix).
///
/// Covers every site where a user names a binding that could be packed into
/// actor/object state or a control-flow-threaded local: instance fields,
/// method parameters, block parameters, and local `:=` assignment
/// targets (including destructuring binds).
pub(crate) fn check_reserved_internal_names(module: &Module, diagnostics: &mut Vec<Diagnostic>) {
    for class in &module.classes {
        // Instance fields (`state:` / `field:`).
        for field in &class.state {
            check_declared_name(&field.name, "field", diagnostics);
        }
        // Method parameters (instance- and class-side).
        for method in class.methods.iter().chain(class.class_methods.iter()) {
            for param in &method.parameters {
                check_declared_name(&param.name, "parameter", diagnostics);
            }
        }
    }

    // Standalone (Tonel-style) method parameters: `MyClass >> foo: __x => …`.
    for standalone in &module.method_definitions {
        for param in &standalone.method.parameters {
            check_declared_name(&param.name, "parameter", diagnostics);
        }
    }

    // Block parameters and local `:=` assignment targets, everywhere a body
    // appears (module-level expressions, class methods, standalone methods).
    walk_module(module, &mut |expr| match expr {
        Expression::Block(block) => {
            for param in &block.parameters {
                check_raw_name(
                    param.name.as_str(),
                    param.span,
                    "block parameter",
                    diagnostics,
                );
            }
        }
        Expression::Assignment { target, .. } => {
            if let Expression::Identifier(id) = target.as_ref() {
                check_declared_name(id, "local variable", diagnostics);
            }
        }
        Expression::DestructureAssignment { pattern, .. } => {
            let (bindings, _) = extract_pattern_bindings(pattern);
            for id in &bindings {
                check_declared_name(id, "local variable", diagnostics);
            }
        }
        _ => {}
    });
}

/// The BEAM's predefined module-reflection function. Codegen defines
/// `module_info/0,1` in every generated module (BT-4067,
/// `beamtalk_codegen::core_erlang::module_shell`), so this name is reserved.
pub const MODULE_INFO_FUNCTION: &str = "module_info";

/// The other functions of one argument that codegen defines in the module of
/// every class that is not an actor: the constructor behind `new:`, and the two
/// that answer whether the class has a method (BT-7046). A codegen test checks
/// that the list is complete.
pub const RESERVED_CLASS_MODULE_FUNCTIONS: [&str; 3] = ["new", "has_method", "has_method_local"];

/// Reject a unary instance selector (an explicit method, a protocol-provided
/// method, or a field, whose accessor is one) with the name of a function that
/// the class's module defines.
///
/// Value-type and supervisor instance methods, and `Value subclass:` field
/// getters, compile to an exported function named after the selector, taking
/// `Self`. A unary `module_info` would be a second `module_info/1`, and a unary
/// `new` a second `new/1`. `module_info` is refused for every class kind, so a
/// class does not change meaning when it moves between kinds. The names in
/// [`RESERVED_CLASS_MODULE_FUNCTIONS`] are ordinary selectors of an actor,
/// whose methods are no functions of its module, so they are refused for the
/// other kinds only. A class with an ancestor that the hierarchy does not know
/// counts as an actor here, as it can be one.
pub(crate) fn check_reserved_module_functions(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let can_be_actor =
        |name: &str| hierarchy.is_actor_subclass(name) || hierarchy.has_cross_file_parent(name);
    for class in &module.classes {
        let is_actor = can_be_actor(&class.name.name);
        for method in &class.methods {
            check_method_function(method, is_actor, diagnostics);
        }
        // Only a `Value subclass:` has getters.
        let has_getters = hierarchy.is_value_subclass(&class.name.name);
        for field in &class.state {
            check_module_function(
                "field",
                &field.name.name,
                field.name.span,
                !has_getters,
                diagnostics,
            );
        }
    }
    for standalone in &module.method_definitions {
        if !standalone.is_class_method {
            let is_actor = can_be_actor(&standalone.class_name.name);
            check_method_function(&standalone.method, is_actor, diagnostics);
        }
    }
    // A protocol's provided (default) methods are flattened into every class
    // that `uses:` it, after this check runs on the unflattened module, so they
    // are checked at their definition. Any kind of class can use it.
    for protocol in &module.protocols {
        for method in protocol
            .provided_methods
            .iter()
            .filter(|m| !m.is_class_method)
        {
            check_method_function(method, false, diagnostics);
        }
    }
}

fn check_method_function(
    method: &MethodDefinition,
    is_actor: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    if method.selector.arity() == 0 {
        check_module_function(
            "method",
            &method.selector.name(),
            method.span,
            is_actor,
            diagnostics,
        );
    }
}

/// `is_no_function`: a declaration of this kind compiles to no function named
/// after it.
fn check_module_function(
    kind: &str,
    name: &str,
    span: Span,
    is_no_function: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let (defined_in, hint) = if name == MODULE_INFO_FUNCTION {
        (
            "every compiled module defines",
            "Rename it. `module_info` is the BEAM's predefined module-reflection function \
             (used by profilers, xref and cover), so the compiler reserves the name.",
        )
    } else if is_no_function || !RESERVED_CLASS_MODULE_FUNCTIONS.contains(&name) {
        return;
    } else if name == "new" {
        (
            "that makes the instances of the class",
            "Rename it. To make instances your own way, define a class method with a name \
             of its own, for example `class withDefaults => self new: #{…}`.",
        )
    } else {
        (
            "the compiler defines for the class",
            "Rename it. The compiler reserves the name for the function that says which \
             messages an instance understands.",
        )
    };
    diagnostics.push(
        Diagnostic::error(
            format!("{kind} `{name}` collides with the `{name}` function {defined_in}"),
            span,
        )
        .with_hint(hint.to_string()),
    );
}

/// Emits a diagnostic if `id`'s name is in the reserved namespace.
fn check_declared_name(id: &Identifier, kind: &str, diagnostics: &mut Vec<Diagnostic>) {
    check_raw_name(id.name.as_str(), id.span, kind, diagnostics);
}

/// Emits a diagnostic if `name` is in the reserved namespace, anchored at `span`.
fn check_raw_name(name: &str, span: Span, kind: &str, diagnostics: &mut Vec<Diagnostic>) {
    if is_reserved_internal_name(name) {
        // The hazard depends on where the name appears. Fields land as keys
        // in the actor/object state map; parameters,
        // block parameters, and locals become codegen-generated variables.
        // Emit only the paragraph relevant to this declaration kind.
        let hint = match kind {
            "field" | "class variable" => {
                "Rename it. A field or class variable beginning with `__` (double \
                 underscore) becomes a reserved state-map key: `__local__`-prefixed keys \
                 are silently stripped from persisted state on every dispatch commit, and \
                 a `__methods__` or `__class_mod__` collision would overwrite the \
                 runtime's dispatch metadata and corrupt method lookup."
            }
            "parameter" | "block parameter" | "local variable" => {
                "Rename it. A parameter, block parameter, or local beginning with `__` \
                 (double underscore) collides with the names the compiler generates for \
                 control-flow temporaries."
            }
            // Defensive fallback for any future declaration kind: describe both
            // hazards rather than silently mis-routing to one of the specific
            // paragraphs above.
            _ => {
                "Rename it. Identifiers beginning with `__` (double underscore) are \
                 reserved for the compiler — they collide with reserved state-map keys \
                 or with generated control-flow temporary names."
            }
        };
        diagnostics.push(
            Diagnostic::error(
                format!(
                    "{kind} `{name}` uses the reserved `__` prefix, which the compiler \
                     uses internally for state keys and control-flow temporaries"
                ),
                span,
            )
            .with_hint(hint.to_string()),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_bt;

    fn diagnostics_for(source: &str) -> Vec<Diagnostic> {
        let module = parse_bt(source);
        let mut diagnostics = Vec::new();
        check_reserved_internal_names(&module, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn reserved_prefix_helper() {
        assert!(is_reserved_internal_name("__local__balance"));
        assert!(is_reserved_internal_name("__methods__"));
        assert!(is_reserved_internal_name("__class_mod__"));
        // Single underscore is the "ignore me" convention — allowed.
        assert!(!is_reserved_internal_name("_unused"));
        assert!(!is_reserved_internal_name("balance"));
    }

    #[test]
    fn rejects_reserved_field_name() {
        let diagnostics =
            diagnostics_for("Actor subclass: Counter\n  state: __local__balance :: Integer = 0\n");
        assert_eq!(
            diagnostics.len(),
            1,
            "expected one diagnostic: {diagnostics:?}"
        );
        assert!(diagnostics[0].message.contains("__local__balance"));
        assert!(diagnostics[0].message.contains("field"));
    }

    #[test]
    fn rejects_reserved_parameter_name() {
        let diagnostics =
            diagnostics_for("Object subclass: Widget\n  set: __class_mod__ => ^__class_mod__\n");
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("parameter") && d.message.contains("__class_mod__")),
            "expected a parameter diagnostic: {diagnostics:?}"
        );
    }

    #[test]
    fn rejects_reserved_local_variable_target() {
        let diagnostics = diagnostics_for(
            "Object subclass: Widget\n  run => \n    __local__tmp := 1\n    ^__local__tmp\n",
        );
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("local variable") && d.message.contains("__local__tmp")),
            "expected a local-variable diagnostic: {diagnostics:?}"
        );
    }

    #[test]
    fn rejects_reserved_block_parameter() {
        let diagnostics = diagnostics_for(
            "Object subclass: Widget\n  run => [:__methods__ | __methods__ + 1] value: 1\n",
        );
        assert!(
            diagnostics
                .iter()
                .any(|d| d.message.contains("block parameter") && d.message.contains("__methods__")),
            "expected a block-parameter diagnostic: {diagnostics:?}"
        );
    }

    #[test]
    fn allows_single_underscore_and_ordinary_names() {
        let diagnostics = diagnostics_for(
            "Actor subclass: Counter\n  state: balance :: Integer = 0\n  \
             add: _ignored => \n    total := balance\n    ^total\n",
        );
        assert!(
            diagnostics.is_empty(),
            "unexpected diagnostics: {diagnostics:?}"
        );
    }

    fn module_function_diagnostics_for(source: &str) -> Vec<Diagnostic> {
        let module = parse_bt(source);
        let hierarchy = ClassHierarchy::build(&module).0;
        let mut diagnostics = Vec::new();
        check_reserved_module_functions(&module, &hierarchy, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn rejects_unary_module_info_method_and_field() {
        let diagnostics = module_function_diagnostics_for(
            "Value subclass: Point\n  field: module_info = 0\n  module_info => 1\n",
        );
        assert_eq!(diagnostics.len(), 2, "{diagnostics:?}");
        assert!(
            diagnostics
                .iter()
                .all(|d| d.message.contains("module_info"))
        );
        let standalone = module_function_diagnostics_for(
            "Object subclass: Widget\n  run => 1\n\nWidget >> module_info => 2\n",
        );
        assert_eq!(standalone.len(), 1, "{standalone:?}");
        // A protocol default is flattened into each `uses:` class later.
        let provided = module_function_diagnostics_for(
            "Protocol define: Tagged\n  module_info -> Integer => 1\n",
        );
        assert_eq!(provided.len(), 1, "{provided:?}");
    }

    #[test]
    fn allows_keyword_and_class_side_module_info() {
        let diagnostics = module_function_diagnostics_for(
            "Object subclass: Widget\n  module_info: x => x\n  class module_info => 1\n",
        );
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    #[test]
    fn rejects_unary_new_where_methods_are_functions() {
        for name in RESERVED_CLASS_MODULE_FUNCTIONS {
            for source in [
                format!("Value subclass: Point\n  {name} => 1\n"),
                format!("Object subclass: Widget\n  {name} => 1\n"),
                format!("Object subclass: Widget\n  run => 1\n\nWidget >> {name} => 2\n"),
                format!("Protocol define: Tagged\n  {name} -> Integer => 1\n"),
                // The getter.
                format!("Value subclass: Point\n  field: {name} = 0\n"),
            ] {
                let diagnostics = module_function_diagnostics_for(&source);
                assert_eq!(diagnostics.len(), 1, "{source}: {diagnostics:?}");
                assert!(
                    diagnostics[0]
                        .message
                        .contains(&format!("`{name}` collides")),
                    "{source}: {diagnostics:?}"
                );
            }
        }
    }

    /// A name that compiles to no function of one argument collides with none.
    #[test]
    fn allows_new_where_it_is_no_function() {
        for source in [
            "Actor subclass: Counter\n  state: new = 0\n  new => 1\n",
            "Actor subclass: Counter\n  run => 1\n\nCounter >> new => 2\n",
            "Value subclass: Point\n  new: x => x\n  class new => super new\n",
            "Elsewhere subclass: Child\n  new => 1\n",
            "Elsewhere subclass: Child\n  run => 1\n\nChild >> new => 2\n",
            "Object subclass: Widget\n  state: new = 0\n  spawn => 1\n",
        ] {
            let diagnostics = module_function_diagnostics_for(source);
            assert!(diagnostics.is_empty(), "{source}: {diagnostics:?}");
        }
    }

    /// ADR 0153 decision 7 (BT-5155): a class method named `fieldAt:` (or
    /// `fieldAt:put:`, `hasField:`, `clearField:`) answers on every route, so
    /// the former `class-var-reflection-shadowing` warning is gone.
    #[test]
    fn class_side_reflection_selector_method_is_not_warned() {
        let module = parse_bt(
            "Object subclass: Reg\n  class fieldAt: key => key\n  \
             class fieldAt: key put: v => v\n  class hasField: key => true\n  \
             class clearField: key => self\n",
        );
        let diagnostics = crate::semantic_analysis::analyse(&module)
            .result
            .diagnostics;
        assert!(
            !diagnostics.iter().any(|d| d.message.contains("shadowed")),
            "{diagnostics:?}"
        );
    }

    #[test]
    fn field_hint_describes_state_map_path() {
        let diagnostics =
            diagnostics_for("Actor subclass: Counter\n  state: __local__balance :: Integer = 0\n");
        let hint = diagnostics[0]
            .hint
            .as_ref()
            .expect("field diagnostic should carry a hint");
        assert!(
            hint.contains("state-map key"),
            "field hint should describe the state-map path: {hint}"
        );
        assert!(
            !hint.contains("control-flow temporaries"),
            "field hint should not describe the control-flow path: {hint}"
        );
    }

    #[test]
    fn parameter_hint_describes_control_flow_path() {
        let diagnostics =
            diagnostics_for("Object subclass: Widget\n  set: __class_mod__ => ^__class_mod__\n");
        let param = diagnostics
            .iter()
            .find(|d| d.message.contains("parameter"))
            .expect("expected a parameter diagnostic");
        let hint = param
            .hint
            .as_ref()
            .expect("parameter diagnostic should carry a hint");
        assert!(
            hint.contains("control-flow temporaries"),
            "parameter hint should describe the control-flow path: {hint}"
        );
        assert!(
            !hint.contains("state-map key"),
            "parameter hint should not describe the state-map path: {hint}"
        );
    }
}
