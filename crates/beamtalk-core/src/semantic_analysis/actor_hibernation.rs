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
use crate::ast::{ClassDefinition, Expression, Literal, Module};
use crate::semantic_analysis::ClassHierarchy;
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
        Expression::Literal(Literal::Integer(ms), span) => u32::try_from(*ms).map_or(
            HibernateAfter::Invalid(*span),
            HibernateAfter::Milliseconds,
        ),
        other => HibernateAfter::Invalid(other.span()),
    }
}

/// Reports a `class hibernateAfter` of an actor class in `module` whose body
/// is not a literal the runtime can use. It is an error, since the compiler
/// reads the value at compile time.
pub(crate) fn check_actor_hibernation(
    module: &Module,
    hierarchy: &ClassHierarchy,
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
    }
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
        check_actor_hibernation(&module, &hierarchy, &mut diagnostics);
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
}
