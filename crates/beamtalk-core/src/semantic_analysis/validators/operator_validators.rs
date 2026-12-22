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
//! backed by Erlang maps (keys compare with `=:=`), `Set` by `ordsets`
//! (elements compare by term order, i.e. `==`). So do `lists:member/2`, `ets`,
//! and receive-pattern matching. An override the compiler honoured would still
//! be invisible to all of them, producing `a =:= b` while a `Set` holding both
//! still reports size 2. Dispatch would also make equality asymmetric (it keys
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
//! ## `hash` (BT-6774)
//!
//! `hash` is refused for the same reason: a `x hash` send is inlined to
//! `erlang:phash2/1`, and the keyed containers above never ask an object for
//! one. A class's own `hash` would only be reached by `perform:`, so one object
//! would give two answers. `Object>>hash` is also `sealed`, which covers the
//! paths that never compile a source file (`ClassBuilder`, see
//! `beamtalk_sealed_methods`).

use crate::ast::{Expression, MessageSelector, MethodDefinition, Module, WellKnownSelector};
use crate::semantic_analysis::class_hierarchy::ClassHierarchy;
use crate::source_analysis::{Diagnostic, Span, is_equality_operator};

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

/// Reject a method named `hash`, instance or class side: in a class body, a
/// standalone `Foo >> hash` (also an extension), or a protocol's provided
/// method.
///
/// A trait's copy in a using class keeps the protocol's span, so it is reported
/// at the protocol. When the protocol is not in this module (a dependency built
/// before the rule), it is reported at the `uses:` line instead.
pub(crate) fn check_hash_methods(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for protocol in &module.protocols {
        for method in protocol.provided_methods.iter().filter(|m| is_hash(m)) {
            diagnostics.push(hash_error(method.head_span(), Some(&protocol.name.name)));
        }
    }
    for class in &module.classes {
        let trait_of_hash = hierarchy
            .get_class(&class.name.name)
            .and_then(|info| info.methods.iter().find(|m| m.selector == "hash"))
            .and_then(|m| m.origin.as_ref());
        for method in class.methods.iter().filter(|m| is_hash(m)) {
            let Some(origin) = trait_of_hash else {
                diagnostics.push(hash_error(method.head_span(), None));
                continue;
            };
            if module.protocols.iter().any(|p| p.name.name == *origin) {
                continue;
            }
            let span = class
                .uses
                .iter()
                .find(|u| u.protocol.name == *origin)
                .map_or(class.name.span, |u| u.span);
            diagnostics.push(hash_error(span, Some(origin)));
        }
        for method in class.class_methods.iter().filter(|m| is_hash(m)) {
            diagnostics.push(hash_error(method.head_span(), None));
        }
    }
    for standalone in &module.method_definitions {
        if is_hash(&standalone.method) {
            diagnostics.push(hash_error(standalone.method.head_span(), None));
        }
    }
}

/// Whether `method` defines `hash`. A pragma body declares the built-in
/// (`Object>>hash`) and is exempt, as for the operators.
fn is_hash(method: &MethodDefinition) -> bool {
    matches!(method.selector.well_known(), Some(WellKnownSelector::Hash))
        && !is_primitive_declaration(method)
}

/// `provider` is the protocol whose provided method this is, so that the error
/// names the method to change and not only the class that takes it.
fn hash_error(span: Span, provider: Option<&str>) -> Diagnostic {
    let provided = provider
        .map(|protocol| format!(" (provided by `{protocol} >> hash`)"))
        .unwrap_or_default();
    Diagnostic::error(
        format!(
            "`hash` cannot be defined{provided} — `x hash` is compiled to Erlang's own \
             `phash2`, and `Dictionary`, `Set` and `List>>unique` compare values inside \
             the VM, so this method would never be used"
        ),
        span,
    )
    .with_hint(
        "Give the method a name of its own, such as `cacheKey`, or store the class's \
         data in one normal form so that equal values are built the same way.",
    )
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
    if !is_equality_operator(op) || is_primitive_declaration(method) {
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
             `Set` decide key identity in the VM (Erlang maps and `ordsets`), so neither \
             an operator nor an `equals:` override can affect them — a class that needs \
             content-based membership must normalise its representation."
                .to_string(),
        ),
    );
}

/// Whether `method`'s body is a single `@primitive` / `@intrinsic` pragma.
///
/// Such a declaration documents the built-in lowering rather than attempting to
/// replace it, so it is exempt (see the module docs).
fn is_primitive_declaration(method: &MethodDefinition) -> bool {
    matches!(
        method.body.as_slice(),
        [stmt] if matches!(stmt.expression, Expression::Primitive { .. })
    )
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
