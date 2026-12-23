// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor hibernation declaration: `class hibernateAfter` (BT-6858).
//!
//! **DDD Context:** Semantic Analysis
//!
//! An actor class asks for its idle actors to hibernate with a class-side
//! method whose body is a literal `Timeout`:
//!
//! ```beamtalk
//! Actor subclass: Workflow
//!   class hibernateAfter -> Timeout => 5000
//! ```
//!
//! The compiler reads the value here, at compile time, and codegen bakes it
//! into the actor module's `'__beamtalk_hibernate_after'/0`, which every start
//! path reads. So no user code runs while an actor starts.
//!
//! This module is the single reader of the declaration: the validator
//! ([`check_actor_hibernation`]) and codegen both go through
//! [`declared_hibernate_after`].

use super::actor_secrets::find_class_method;
use crate::ast::{ClassDefinition, ConstantValue, Expression, Literal, Module};
use crate::semantic_analysis::ClassHierarchy;
use crate::semantic_analysis::type_checker::NativeTypeRegistry;
use crate::source_analysis::{Diagnostic, Span};

/// Class-side selector naming the idle time before hibernation.
pub const HIBERNATE_AFTER_SELECTOR: &str = "hibernateAfter";

/// What a class itself declares with `class hibernateAfter`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum HibernateAfter {
    /// The class does not define the method itself (it inherits).
    #[default]
    Undeclared,
    /// `#infinity`: never hibernate.
    Infinity,
    /// Hibernate after this many idle milliseconds. `u32` is the range the
    /// BEAM accepts for a `receive` timeout.
    Milliseconds(u32),
    /// The body is not a literal the runtime can use. The span is the body's,
    /// or the method's when the body is not one expression.
    Invalid(Span),
}

/// Reads `class`'s own `hibernateAfter` declaration, from its inline
/// class-side method or a standalone `Class class >> ...` definition in
/// `module`.
#[must_use]
pub fn declared_hibernate_after(module: &Module, class: &ClassDefinition) -> HibernateAfter {
    let Some(method) = find_class_method(module, class, HIBERNATE_AFTER_SELECTOR) else {
        return HibernateAfter::Undeclared;
    };
    let [stmt] = method.body.as_slice() else {
        return HibernateAfter::Invalid(method.span);
    };
    match &stmt.expression {
        Expression::Literal(Literal::Symbol(name), _) if name == "infinity" => {
            HibernateAfter::Infinity
        }
        Expression::Literal(Literal::Integer(ms), span) => {
            u32::try_from(*ms).map_or(HibernateAfter::Invalid(*span), HibernateAfter::Milliseconds)
        }
        other => HibernateAfter::Invalid(other.span()),
    }
}

/// Reports a `class hibernateAfter` of an actor class in `module` whose body
/// is not a literal the runtime can use (an error, since the compiler reads
/// the value at compile time), and a `native:` actor whose backing module
/// cannot be given the option (a warning, see [`check_backing_start_link`]).
pub(crate) fn check_actor_hibernation(
    module: &Module,
    hierarchy: &ClassHierarchy,
    native_types: Option<&NativeTypeRegistry>,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        if !hierarchy.is_actor_subclass(class.name.name.as_str()) {
            continue;
        }
        if let HibernateAfter::Invalid(span) = declared_hibernate_after(module, class) {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "`class {HIBERNATE_AFTER_SELECTOR}` must answer a literal: a whole number \
                         of milliseconds from 0 to {}, or `#infinity`; the compiler reads it at \
                         compile time",
                        u32::MAX
                    ),
                    span,
                )
                .with_hint(format!(
                    "Write it as `class {HIBERNATE_AFTER_SELECTOR} -> Timeout => 5000`"
                )),
            );
        }
        if let Some(native_types) = native_types {
            check_backing_start_link(class, hierarchy, native_types, diagnostics);
        }
    }
}

/// Warns when `class` is a `native:` actor that declares or inherits a finite
/// `hibernateAfter` and its backing module has no `start_link/2` to take the
/// option: every start of it raises `unsupported_operation`. The runtime makes
/// the same decision in `beamtalk_actor_start:safe_start_native_class/5`.
///
/// Silent when the compiler cannot see it: the backing module is unknown (not
/// compiled yet), or the superclass's value is (its metadata carries only the
/// constant a literal body answers).
fn check_backing_start_link(
    class: &ClassDefinition,
    hierarchy: &ClassHierarchy,
    native_types: &NativeTypeRegistry,
    diagnostics: &mut Vec<Diagnostic>,
) {
    let Some(backing) = class.backing_module.as_ref() else {
        return;
    };
    let backing_module = backing.name.as_str();
    // `start_link/1` is required of every backing module (ADR 0056), so a
    // registry that does not list it does not know this module's exports.
    if class.is_abstract
        || !native_types.exports_function(backing_module, "start_link", 1)
        || native_types.exports_function(backing_module, "start_link", 2)
    {
        return;
    }
    let name = class.name.name.as_str();
    let Some(method) = hierarchy.find_class_method(name, HIBERNATE_AFTER_SELECTOR) else {
        return;
    };
    if !matches!(method.constant_value, Some(ConstantValue::Integer(ms)) if u32::try_from(ms).is_ok())
    {
        return;
    }
    let origin = if method.defined_in.as_str() == name {
        format!("declares `class {HIBERNATE_AFTER_SELECTOR}`")
    } else {
        format!(
            "inherits `class {HIBERNATE_AFTER_SELECTOR}` from `{}`",
            method.defined_in
        )
    };
    diagnostics.push(
        Diagnostic::warning(
            format!(
                "`{name}` {origin}, but its backing module `{backing_module}` does not export \
                 `start_link/2`, so starting it will fail"
            ),
            class.name.span,
        )
        .with_hint(format!(
            "Export `start_link/2` from `{backing_module}` and pass its second argument to \
             `gen_server:start_link/3` as the options, or turn hibernation off in `{name}` with \
             `class {HIBERNATE_AFTER_SELECTOR} -> Timeout => #infinity`"
        )),
    );
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::Severity;
    use crate::test_helpers::test_support::parse_ok;

    fn check(src: &str) -> (HibernateAfter, Vec<Diagnostic>) {
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, true);
        let mut diagnostics = Vec::new();
        check_actor_hibernation(&module, &hierarchy, None, &mut diagnostics);
        (
            declared_hibernate_after(&module, &module.classes[0]),
            diagnostics,
        )
    }

    fn check_body(body: &str) -> (HibernateAfter, Vec<Diagnostic>) {
        check(&format!(
            "Actor subclass: Waiter\n  class hibernateAfter -> Timeout => {body}\n  go => nil"
        ))
    }

    #[test]
    fn reads_literals() {
        for (body, expected) in [
            ("5000", HibernateAfter::Milliseconds(5000)),
            ("0", HibernateAfter::Milliseconds(0)),
            ("4294967295", HibernateAfter::Milliseconds(u32::MAX)),
            ("#infinity", HibernateAfter::Infinity),
        ] {
            let (declared, diagnostics) = check_body(body);
            assert_eq!(declared, expected, "{body}");
            assert!(diagnostics.is_empty(), "{body}: {diagnostics:?}");
        }
    }

    #[test]
    fn rejects_everything_else() {
        for body in [
            "-1",
            "4294967296",
            "100000000000000000000",
            "1.5",
            "\"5000\"",
            "#never",
            "nil",
            "60 * 1000",
            "self supervisionPolicy",
        ] {
            let (declared, diagnostics) = check_body(body);
            assert!(matches!(declared, HibernateAfter::Invalid(_)), "{body}");
            assert_eq!(diagnostics.len(), 1, "{body}: {diagnostics:?}");
            assert_eq!(diagnostics[0].severity, Severity::Error, "{body}");
            assert!(
                diagnostics[0].message.contains("0 to 4294967295"),
                "{body}: {}",
                diagnostics[0].message
            );
        }
    }

    #[test]
    fn rejects_a_body_of_several_statements() {
        let (declared, diagnostics) = check(
            "Actor subclass: Waiter\n  class hibernateAfter =>\n    ms := 5000\n    ms\n  go => nil",
        );
        assert!(matches!(declared, HibernateAfter::Invalid(_)));
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    }

    #[test]
    fn reads_a_standalone_declaration() {
        let (declared, diagnostics) = check(
            "Actor subclass: Waiter\n  go => nil\nWaiter class >> hibernateAfter -> Timeout => 250",
        );
        assert_eq!(declared, HibernateAfter::Milliseconds(250));
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    #[test]
    fn native_actor_is_checked_too() {
        let (declared, diagnostics) = check(
            "Actor subclass: Pool native: pool_mod\n  class hibernateAfter => #soon\n  \
             size -> Integer => self delegate",
        );
        assert!(matches!(declared, HibernateAfter::Invalid(_)));
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
    }

    #[test]
    fn undeclared_inherits_and_other_classes_are_ignored() {
        let (declared, diagnostics) = check("Actor subclass: Waiter\n  go => nil");
        assert_eq!(declared, HibernateAfter::Undeclared);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");

        let (_, diagnostics) =
            check("Object subclass: Plain\n  class hibernateAfter => \"x\"\n  go => nil");
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
    }

    /// The diagnostics when the registry knows `pool_mod` with `start_link` of
    /// the given arities.
    fn check_native(src: &str, arities: &[u8]) -> Vec<Diagnostic> {
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, true);
        let mut registry = NativeTypeRegistry::new();
        registry.register_module("pool_mod", Vec::new());
        registry.register_module_exports(
            "pool_mod",
            arities.iter().map(|a| ("start_link".to_string(), *a)),
        );
        let mut diagnostics = Vec::new();
        check_actor_hibernation(&module, &hierarchy, Some(&registry), &mut diagnostics);
        diagnostics
    }

    const NATIVE_HEIR: &str = "Actor subclass: Base\n  class hibernateAfter -> Timeout => 0\n  \
         go => nil\nBase subclass: Pool native: pool_mod\n  size -> Integer => self delegate";

    #[test]
    fn warns_when_the_backing_module_cannot_take_an_inherited_value() {
        let diagnostics = check_native(NATIVE_HEIR, &[1]);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert_eq!(diagnostics[0].severity, Severity::Warning);
        let message = &diagnostics[0].message;
        assert!(
            message.contains("`Pool` inherits `class hibernateAfter` from `Base`"),
            "{message}"
        );
        let hint = diagnostics[0].hint.as_deref().unwrap_or_default();
        assert!(
            hint.contains("pool_mod") && hint.contains("#infinity"),
            "{hint}"
        );
    }

    #[test]
    fn warns_when_the_backing_module_cannot_take_its_own_value() {
        let diagnostics = check_native(
            "Actor subclass: Pool native: pool_mod\n  class hibernateAfter -> Timeout => 5000\n  \
             size -> Integer => self delegate",
            &[1],
        );
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        assert!(
            diagnostics[0]
                .message
                .contains("`Pool` declares `class hibernateAfter`"),
            "{}",
            diagnostics[0].message
        );
    }

    #[test]
    fn no_backing_module_warning_without_a_problem_the_compiler_can_see() {
        // `start_link/2` exists, and nothing is known about the module.
        for arities in [&[1, 2][..], &[][..]] {
            let diagnostics = check_native(NATIVE_HEIR, arities);
            assert!(diagnostics.is_empty(), "{arities:?}: {diagnostics:?}");
        }
        // The class turns the inherited value off, or there is none.
        for src in [
            format!("{NATIVE_HEIR}\n  class hibernateAfter -> Timeout => #infinity"),
            "Actor subclass: Pool native: pool_mod\n  size -> Integer => self delegate".to_string(),
        ] {
            let diagnostics = check_native(&src, &[1]);
            assert!(diagnostics.is_empty(), "{src}: {diagnostics:?}");
        }
    }
}
