// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Non-overridable operator declaration checks.
//!
//! **DDD Context:** Semantic Analysis
//!
//! Per ADR 0002, Beamtalk's four equality operators — `=:=`, `=/=`, `==` and
//! `/=` — are *not* message sends. Codegen lowers each one straight to the
//! corresponding Erlang BIF (`operators.rs`, `generate_binary_op`) with no
//! class lookup and no runtime dispatch guard, unlike the arithmetic
//! (`+ - * /`) and ordering (`< > <= >=`) operators, which are
//! dispatchable so value types can overload them.
//!
//! The consequence is that a class-level `=:=` method **never runs**. It parses,
//! typechecks, appears in method listings, and is compiled into the class
//! module — but no expression can reach it. `Duration` shipped exactly such a
//! pair of methods and its tests passed only because Duration canonicalises to
//! a single `millis` field, so raw structural equality happened to agree with
//! the override that was never called.
//!
//! This is not a limitation worth lifting. The keyed containers decide identity
//! inside the VM, below anything the language can dispatch: `Dictionary` is
//! backed by Erlang maps, and `Set` compares its elements with `=:=` in
//! `beamtalk_set`. So do `lists:member/2`, `ets`, and receive-pattern
//! matching. An override the compiler honoured would still be invisible to all
//! of them, producing `a =:= b` while a `Set` holding both still reports size 2. Dispatch would also make equality asymmetric (it keys
//! on the left receiver alone) and cost a guard on the language's hottest
//! operator.
//!
//! So the operators stay primitive and this validator makes the dead
//! declaration impossible to write, pointing authors at `equals:` — the
//! overridable, representation-independent equality declared on `Object`.
//!
//! ## What stays legal
//!
//! A body that is a single `@primitive` / `@intrinsic` pragma is *not* an
//! override: it is how the stdlib declares the built-in lowering itself, so
//! that `=:=` shows up in completions and `respondsTo:` with a class-specific
//! signature (`proto_object.bt:50`, `integer.bt:99`, …). Codegen ignores those
//! bodies for the same reason it ignores every other one. They are exempt.
//!
//! ## `hash`, `isNil`, `class`, … (BT-6774, BT-6845)
//!
//! The compiler answers these itself too
//! ([`MessageSelector::is_answered_by_compiler`]): `x hash` is inlined to
//! `erlang:phash2/1`, `x isNil` to a comparison, and so on. A class's own
//! method would only be reached by `perform:`, so one object would give two
//! answers. `beamtalk_sealed_methods` refuses the same selectors where no
//! source file is compiled (`ClassBuilder`).

use crate::ast::{
    ClassDefinition, KeywordPart, MessageSelector, MethodDefinition, Module, WellKnownSelector,
};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, Span, is_equality_operator};
use crate::synthetic_selectors::synthesized_value_methods;

/// Reject method declarations for operators that codegen never
/// dispatches, so they cannot be written as silently-dead code.
///
/// Covers instance- and class-side methods on every class in the module, plus
/// standalone (Tonel-style) `MyClass >> =:= other => …` definitions.
pub(crate) fn check_non_overridable_operator_methods(
    module: &Module,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for method in module.all_methods() {
        check_method(method, diagnostics);
    }
}

/// Reject a method that the compiler answers itself, instance or class side
/// (`error:` on the instance side only: a class may define its own): in
/// a class body, a standalone `Foo >> isNil` (also an extension), a protocol's
/// provided method, or what the fields of a value class define. The equality
/// operators have their own error,
/// [`check_non_overridable_operator_methods`].
///
/// A trait's copy in a using class keeps the protocol's span, so it is reported
/// at the protocol. When the protocol is not in this module (a dependency built
/// before the rule), it is reported at the `uses:` line instead.
///
/// The standard library's own definitions (`Object`, `UndefinedObject`, …) state
/// what the compiler answers, so `stdlib_mode` allows them. `hash` has none but
/// a pragma, and stays refused.
pub(crate) fn check_compiler_answered_methods(
    module: &Module,
    hierarchy: &ClassHierarchy,
    stdlib_mode: bool,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let refused_name = |selector: &MessageSelector| {
        !matches!(selector, MessageSelector::Binary(_))
            && selector.is_answered_by_compiler()
            && (is_hash(selector) || !stdlib_mode)
    };
    let refused =
        |method: &&MethodDefinition| refused_name(&method.selector) && !method.is_primitive_body();
    let refused_in_instances = |method: &&MethodDefinition| {
        refused(method) || (method.selector.is_answered_by_compiler_for_instances() && !stdlib_mode)
    };
    for protocol in &module.protocols {
        for method in protocol
            .provided_methods
            .iter()
            .filter(refused_in_instances)
        {
            let by = DefinedBy::Protocol(&protocol.name.name);
            diagnostics.push(answered_error(&method.selector, method.head_span(), by));
        }
    }
    for class in &module.classes {
        for method in class.methods.iter().filter(refused_in_instances) {
            let Some(origin) = trait_origin(class, method, hierarchy) else {
                diagnostics.push(answered_error(
                    &method.selector,
                    method.head_span(),
                    DefinedBy::Method,
                ));
                continue;
            };
            if module.protocols.iter().any(|p| p.name.name == origin) {
                continue;
            }
            let span = class
                .uses
                .iter()
                .find(|u| u.protocol.name == origin)
                .map_or(class.name.span, |u| u.span);
            diagnostics.push(answered_error(
                &method.selector,
                span,
                DefinedBy::Protocol(origin),
            ));
        }
        for method in class.class_methods.iter().filter(refused) {
            diagnostics.push(answered_error(
                &method.selector,
                method.head_span(),
                DefinedBy::Method,
            ));
        }
        if hierarchy.is_value_subclass(&class.name.name) {
            for (selector, span, by) in methods_of_fields(class) {
                if refused_name(&selector) {
                    diagnostics.push(answered_error(&selector, span, by));
                }
            }
        }
    }
    for definition in &module.method_definitions {
        let method = &definition.method;
        let is_refused = if definition.is_class_method {
            refused(&method)
        } else {
            refused_in_instances(&method)
        };
        if is_refused {
            diagnostics.push(answered_error(
                &method.selector,
                method.head_span(),
                DefinedBy::Method,
            ));
        }
    }
}

/// What the fields of the value class `class` define: a getter each, and the
/// constructor that takes them all ([`synthesized_value_methods`]). The copier
/// `with<Field>:` never has a name that the compiler answers.
fn methods_of_fields(class: &ClassDefinition) -> Vec<(MessageSelector, Span, DefinedBy<'_>)> {
    let defines = |methods: &[MethodDefinition], name: &str| {
        methods.iter().any(|m| m.selector.name() == name)
    };
    let synthesized = synthesized_value_methods(
        class,
        |name| defines(&class.methods, name),
        |name| defines(&class.class_methods, name),
    );
    let mut methods: Vec<_> = class
        .state
        .iter()
        .map(|field| &field.name)
        .filter(|field| {
            synthesized
                .instance
                .iter()
                .any(|m| m.selector == field.name.as_str())
        })
        .map(|field| {
            (
                MessageSelector::Unary(field.name.clone()),
                field.span,
                DefinedBy::Getter,
            )
        })
        .collect();
    if let (Some(_), Some(first)) = (&synthesized.constructor, class.state.first()) {
        let parts = class
            .state
            .iter()
            .map(|f| KeywordPart::new(format!("{}:", f.name.name), f.name.span))
            .collect();
        methods.push((
            MessageSelector::Keyword(parts),
            first.name.span,
            DefinedBy::Constructor,
        ));
    }
    methods
}

/// The protocol that gave `class` its instance-side `method`, if one did.
fn trait_origin<'a>(
    class: &ClassDefinition,
    method: &MethodDefinition,
    hierarchy: &'a ClassHierarchy,
) -> Option<&'a str> {
    let selector = method.selector.name();
    hierarchy
        .get_class(&class.name.name)?
        .methods
        .iter()
        .find(|m| m.selector == selector)?
        .origin
        .as_deref()
}

fn is_hash(selector: &MessageSelector) -> bool {
    matches!(selector.well_known(), Some(WellKnownSelector::Hash))
}

/// What defines a refused method, so that the error names what to change.
#[derive(Clone, Copy)]
enum DefinedBy<'a> {
    /// A method written in the class.
    Method,
    /// The protocol that provides it.
    Protocol(&'a str),
    /// The field of a value class whose getter it is.
    Getter,
    /// The fields of a value class, whose constructor it is.
    Constructor,
}

fn answered_error(selector: &MessageSelector, span: Span, by: DefinedBy) -> Diagnostic {
    let name = selector.name();
    let (source, rename) = match by {
        DefinedBy::Method => (String::new(), "method"),
        DefinedBy::Protocol(protocol) => {
            (format!(" (provided by `{protocol} >> {name}`)"), "method")
        }
        DefinedBy::Getter => (" by a field, whose getter it is".to_string(), "field"),
        DefinedBy::Constructor => (
            " by the fields, whose constructor it is".to_string(),
            "field",
        ),
    };
    let (reason, hint) = if is_hash(selector) {
        (
            "`x hash` is compiled to Erlang's own `phash2`, and `Dictionary`, `Set` and \
             `List>>unique` compare values inside the VM"
                .to_string(),
            format!(
                "Give the {rename} a name of its own, such as `cacheKey`, or store the class's \
                 data in one normal form so that equal values are built the same way."
            ),
        )
    } else if selector.is_answered_by_compiler_for_instances() {
        (
            format!("`{name}` sent to an object always raises, without asking the object"),
            format!(
                "Give the {rename} a name of its own, and send that one instead. Only a class \
                 can answer it: `class {name} …`."
            ),
        )
    } else {
        (
            format!("the compiler answers `{name}` itself, without asking the object"),
            format!("Give the {rename} a name of its own, and send that one instead."),
        )
    };
    Diagnostic::error(
        format!(
            "`{name}` cannot be defined{source} — {reason}, so this method would never be used"
        ),
        span,
    )
    .with_hint(hint)
}

/// Emits a diagnostic if `method` declares a non-dispatchable operator with a
/// real (non-pragma) body.
///
/// "non-dispatchable operator" and "equality/identity comparison
/// operator" (ADR 0002) are the same four-operator set — `=:=`, `=/=`, `==`,
/// `/=` — so this reuses [`is_equality_operator`] rather than a second
/// hardcoded copy. Deliberately excludes `+ - * /` and `< > <= >=`: those
/// *are* dispatchable, which is why value types like
/// `Duration` and `DateTime` can and do override them.
fn check_method(method: &MethodDefinition, diagnostics: &mut Vec<Diagnostic>) {
    let MessageSelector::Binary(op) = &method.selector else {
        return;
    };
    if !is_equality_operator(op) || method.is_primitive_body() {
        return;
    }

    diagnostics.push(
        Diagnostic::error(
            format!(
                "`{op}` cannot be overridden — this method can never be called. \
                 Per ADR 0002 the compiler lowers `{op}` directly to Erlang's `{op}` \
                 operator, with no method dispatch"
            ),
            method.head_span(),
        )
        .with_hint(
            "Rename it to `equals:` (declared on `Object`, defaulting to `=:=`), or to a \
             domain-specific name such as `sameInstant:`. Note that `Dictionary` and \
             `Set` decide key identity in the VM, with `=:=`, so neither \
             an operator nor an `equals:` override can affect them — a class that needs \
             content-based membership must normalise its representation."
                .to_string(),
        ),
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_helpers::test_support::parse_bt;

    fn diagnostics_for(source: &str) -> Vec<Diagnostic> {
        let module = parse_bt(source);
        let mut diagnostics = Vec::new();
        check_non_overridable_operator_methods(&module, &mut diagnostics);
        diagnostics
    }

    #[test]
    fn rejects_strict_equality_override() {
        let diagnostics = diagnostics_for(
            "Value subclass: Money\n  \
             state: cents :: Integer = 0\n  \
             =:= other :: Money -> Boolean => self.cents =:= other.cents\n",
        );
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert!(
            diagnostics[0]
                .message
                .contains("`=:=` cannot be overridden"),
            "{}",
            diagnostics[0].message
        );
        assert!(
            diagnostics[0]
                .hint
                .as_ref()
                .is_some_and(|h| h.contains("equals:")),
            "hint should point at `equals:`"
        );
    }

    #[test]
    fn rejects_all_four_equality_operators() {
        for op in ["=:=", "=/=", "==", "/="] {
            let source = format!(
                "Value subclass: Money\n  \
                 state: cents :: Integer = 0\n  \
                 {op} other :: Money -> Boolean => true\n"
            );
            let diagnostics = diagnostics_for(&source);
            assert_eq!(diagnostics.len(), 1, "expected `{op}` to be rejected");
        }
    }

    #[test]
    fn allows_primitive_and_intrinsic_declarations() {
        // How the stdlib declares the built-in lowering (ProtoObject, Integer, …).
        let diagnostics = diagnostics_for(
            "Value subclass: Money\n  \
             =:= other :: Money -> Boolean => @primitive \"=:=\"\n  \
             =/= other :: Money -> Boolean => @intrinsic \"=/=\"\n",
        );
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    #[test]
    fn allows_dispatchable_operators() {
        // `+ - * /` and `< > <= >=` are message-dispatched, so
        // overriding them is the supported way to write a value type.
        let diagnostics = diagnostics_for(
            "Value subclass: Money\n  \
             state: cents :: Integer = 0\n  \
             + other :: Money -> Money => Money cents: self.cents + other.cents\n  \
             < other :: Money -> Boolean => self.cents < other.cents\n",
        );
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    #[test]
    fn allows_named_equality_methods() {
        let diagnostics = diagnostics_for(
            "Value subclass: Money\n  \
             state: cents :: Integer = 0\n  \
             equals: other :: Money -> Boolean => self.cents =:= other.cents\n",
        );
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    #[test]
    fn rejects_standalone_method_definition() {
        let diagnostics = diagnostics_for(
            "Value subclass: Money\n  \
             state: cents :: Integer = 0\n\n\
             Money >> =:= other :: Money -> Boolean => self.cents =:= other.cents\n",
        );
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    }
}
