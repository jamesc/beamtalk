// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The secret fields of a `Value` class: `class secretFields` (BT-6812).
//!
//! **DDD Context:** Semantic Analysis
//!
//! ```beamtalk
//! Value subclass: ApiKey
//!   field: owner :: String
//!   field: key :: String
//!   class secretFields -> List(Symbol) => #(#key)
//! ```
//!
//! The counterpart of [`actor_secrets`](super::actor_secrets) for values. The
//! compiler reads the literal list, and codegen puts the class's own names in
//! its module's `__beamtalk_meta/0` as `secret_fields`. The runtime
//! (`beamtalk_value_redaction`) reads them there when a value is shown, adding
//! up the superclass chain, so no user code runs on a crash-report path.
//!
//! The validator ([`check_value_secret_declarations`]) and codegen both read
//! the declaration with [`declared_secret_fields`].

use super::actor_secrets::{SECRET_STATE_SELECTOR, SecretList, find_class_method, read_list};
use crate::ast::{ClassDefinition, Module};
use crate::semantic_analysis::ClassHierarchy;
use crate::source_analysis::Diagnostic;

/// Class-side selector naming the secret fields.
pub const SECRET_FIELDS_SELECTOR: &str = "secretFields";

/// The class that defines the default, empty `secretFields`.
const VALUE_CLASS: &str = "Value";

/// Reads `class`'s own `secretFields` declaration (not its superclasses'), from
/// an inline class-side method or a standalone `Class class >> secretFields` in
/// `module`.
#[must_use]
pub fn declared_secret_fields(module: &Module, class: &ClassDefinition) -> SecretList {
    read_list(find_class_method(module, class, SECRET_FIELDS_SELECTOR))
}

/// Validates every `class secretFields` in `module`. Each of these is an error,
/// since the declaration would hide less than its author thinks:
///
/// - the class is not a `Value` (an actor declares `secretState`);
/// - the body is not a literal list of symbols;
/// - a name is not a field of the class, own or inherited.
///
/// A definition outside the file of its class is already an error (ADR 0152).
///
/// The first and third are not checked when the superclass chain is not fully
/// known.
pub(crate) fn check_value_secret_declarations(
    module: &Module,
    hierarchy: &ClassHierarchy,
    diagnostics: &mut Vec<Diagnostic>,
) {
    for class in &module.classes {
        let class_name = class.name.name.as_str();
        let Some(method) = find_class_method(module, class, SECRET_FIELDS_SELECTOR) else {
            continue;
        };
        if class_name == VALUE_CLASS {
            continue;
        }
        let chain_known = !hierarchy.has_cross_file_parent(class_name)
            && !hierarchy.has_incomplete_surface_in_chain(class_name);

        if hierarchy.is_actor_subclass(class_name) {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "`class {SECRET_FIELDS_SELECTOR}` is for `Value` classes, \
                         and `{class_name}` is an actor"
                    ),
                    method.span,
                )
                .with_hint(format!(
                    "Name an actor's secret slots with `class {SECRET_STATE_SELECTOR}`"
                )),
            );
            continue;
        }
        if chain_known && !hierarchy.is_value_subclass(class_name) {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "`class {SECRET_FIELDS_SELECTOR}` is for `Value` classes, \
                         and `{class_name}` is not one"
                    ),
                    method.span,
                )
                .with_hint(format!(
                    "Make `{class_name}` a subclass of `Value`; \
                     for an actor, use `class {SECRET_STATE_SELECTOR}`"
                )),
            );
            continue;
        }

        let list = declared_secret_fields(module, class);
        if let SecretList::NotLiteral(span) = list {
            diagnostics.push(
                Diagnostic::error(
                    format!(
                        "`class {SECRET_FIELDS_SELECTOR}` must answer a literal list of symbols; \
                         the compiler reads it at compile time"
                    ),
                    span,
                )
                .with_hint(format!(
                    "Write it as `class {SECRET_FIELDS_SELECTOR} => #(#name1, #name2)`; \
                     a superclass's list is added by itself"
                )),
            );
        }
        if !chain_known {
            continue;
        }
        let fields = hierarchy.all_state(class_name);
        for secret in list.names() {
            if !fields.contains(&secret.name) {
                diagnostics.push(
                    Diagnostic::error(
                        format!(
                            "`{SECRET_FIELDS_SELECTOR}` names `{}`, \
                             which is not a field of `{class_name}`",
                            secret.name
                        ),
                        secret.span,
                    )
                    .with_hint("Name a field declared with `field:` in this class or a superclass"),
                );
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source_analysis::Severity;
    use crate::test_helpers::test_support::parse_ok;

    fn check(src: &str) -> (Module, Vec<Diagnostic>) {
        let module = parse_ok(src);
        let (hierarchy, _) = ClassHierarchy::build_with_options(&module, true);
        let mut diagnostics = Vec::new();
        check_value_secret_declarations(&module, &hierarchy, &mut diagnostics);
        (module, diagnostics)
    }

    fn names(src: &str) -> Vec<String> {
        let (module, diagnostics) = check(src);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        declared_secret_fields(&module, module.classes.last().unwrap())
            .names()
            .iter()
            .map(|n| n.name.to_string())
            .collect()
    }

    fn one_error(src: &str) -> Diagnostic {
        let (_, mut diagnostics) = check(src);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        let diagnostic = diagnostics.remove(0);
        assert_eq!(diagnostic.severity, Severity::Error);
        diagnostic
    }

    #[test]
    fn reads_an_inline_and_a_standalone_declaration() {
        let inline = "Value subclass: ApiKey\n  field: owner = nil\n  field: key = nil\n  \
                      class secretFields -> List(Symbol) => #(#key)";
        assert_eq!(names(inline), ["key"]);
        let standalone = "Value subclass: ApiKey\n  field: key = nil\n\
                          ApiKey class >> secretFields => #(#key)";
        assert_eq!(names(standalone), ["key"]);
    }

    #[test]
    fn an_empty_list_and_an_inherited_field_are_fine() {
        assert!(names("Value subclass: A\n  field: x = 1\n  class secretFields => #()").is_empty());
        let inherited = "Value subclass: Base\n  field: token = nil\n\
                         Base subclass: Leaf\n  class secretFields => #(#token)";
        assert_eq!(names(inherited), ["token"]);
    }

    #[test]
    fn an_unknown_field_is_an_error() {
        let error = one_error(
            "Value subclass: ApiKey\n  field: key = nil\n  class secretFields => #(#kye)",
        );
        assert!(error.message.contains("`kye`"), "{}", error.message);
        assert!(error.message.contains("not a field of `ApiKey`"));
    }

    #[test]
    fn a_list_that_is_not_literal_is_an_error() {
        for body in ["#(#key) reversed", "super secretFields", "#(\"key\")", "42"] {
            let error = one_error(&format!(
                "Value subclass: ApiKey\n  field: key = nil\n  class secretFields => {body}"
            ));
            assert!(error.message.contains("literal list of symbols"), "{body}");
        }
    }

    #[test]
    fn an_actor_is_pointed_to_secret_state() {
        let error = one_error(
            "Actor subclass: Store\n  state: key = nil\n  class secretFields => #(#key)\n  go => 1",
        );
        assert!(error.message.contains("`Store` is an actor"));
        assert!(error.hint.unwrap().contains("secretState"));
    }

    #[test]
    fn a_plain_object_is_an_error() {
        let error = one_error("Object subclass: Plain\n  class secretFields => #()\n  go => 1");
        assert!(error.message.contains("`Plain` is not one"));
        assert!(error.hint.unwrap().contains("secretState"));
    }

    #[test]
    fn a_value_without_the_declaration_is_fine() {
        assert!(names("Value subclass: Point\n  field: x = 0").is_empty());
    }
}
