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
//!
//! The same sites reject `nil`, `true`, `false`, `self` and `super`
//! (BT-7322, [`fixed_word_error`]): `p: true => true` answers `true`, not the
//! argument. Two uses stay legal. A field may have any of these names, because
//! it is read only as `self.nil`, never bare. A block parameter may be `self`,
//! which is how a method given to a `ClassBuilder` as a block receives its
//! receiver (`[:self | self name]`).

use crate::ast::{Expression, Identifier, Module};
use crate::ast_walker::walk_module;
use crate::semantic_analysis::{extract_match_arm_bindings, extract_pattern_bindings};
use crate::source_analysis::{Diagnostic, Span, fixed_word_error};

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
/// internal state-key namespace (the `__` prefix), or that are a word with a
/// fixed meaning ([`fixed_word_error`]).
///
/// Covers every site where a user names a binding: instance fields, method
/// parameters (protocol signatures included), block parameters, local `:=`
/// assignment targets (including destructuring binds) and `match:` arms.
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

    for protocol in &module.protocols {
        for signature in protocol
            .method_signatures
            .iter()
            .chain(&protocol.class_method_signatures)
        {
            for param in &signature.parameters {
                check_declared_name(&param.name, "parameter", diagnostics);
            }
        }
    }
    // A provided method that a class here uses is checked above, in its copy.
    for method in module.unused_protocol_provided_methods() {
        for param in &method.parameters {
            check_declared_name(&param.name, "parameter", diagnostics);
        }
    }

    // Block parameters, local `:=` assignment targets and `match:` arm
    // bindings, everywhere a body appears (module-level expressions, class
    // methods, standalone methods).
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
        Expression::Match { arms, .. } => {
            for arm in arms {
                let (bindings, _) = extract_match_arm_bindings(&arm.pattern);
                for id in &bindings {
                    check_declared_name(id, "pattern variable", diagnostics);
                }
            }
        }
        _ => {}
    });
}

/// Emits a diagnostic if `id`'s name is reserved.
fn check_declared_name(id: &Identifier, kind: &str, diagnostics: &mut Vec<Diagnostic>) {
    check_raw_name(id.name.as_str(), id.span, kind, diagnostics);
}

/// Emits a diagnostic if `name` is reserved, anchored at `span`.
fn check_raw_name(name: &str, span: Span, kind: &str, diagnostics: &mut Vec<Diagnostic>) {
    let allowed = kind == "field" || (kind == "block parameter" && name == "self");
    if !allowed {
        diagnostics.extend(fixed_word_error(name, kind, span));
    }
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
            "parameter" | "block parameter" | "local variable" | "pattern variable" => {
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

    /// The one diagnostic for `source`, which must be about the name `word`.
    #[track_caller]
    fn assert_fixed_word(source: &str, word: &str, kind: &str) {
        let diagnostics = diagnostics_for(source);
        assert_eq!(diagnostics.len(), 1, "{source}: {diagnostics:?}");
        assert_eq!(
            diagnostics[0].message,
            format!("`{word}` cannot be the name of a {kind}"),
            "{source}"
        );
        let span = diagnostics[0].span;
        assert_eq!(
            &source[span.start() as usize..span.end() as usize],
            word,
            "{source}"
        );
    }

    /// BT-7322: a word with a fixed meaning is no name for a binding.
    #[test]
    fn rejects_words_with_a_fixed_meaning() {
        for word in ["nil", "true", "false", "self", "super"] {
            for source in [
                format!("Object subclass: K\n  m: {word} => 1\n"),
                format!("Object subclass: K\n  m: {word} :: Integer => 1\n"),
                format!("Object subclass: K\n  + {word} => 1\n"),
                format!("Object subclass: K\n  class m: {word} => 1\n"),
                format!("Protocol define: P\n  m: {word} :: Integer -> Integer\n"),
            ] {
                assert_fixed_word(&source, word, "parameter");
            }
        }
        for word in ["nil", "true", "false", "super"] {
            assert_fixed_word(&format!("[:{word} | 1]"), word, "block parameter");
            assert_fixed_word(
                &format!("[:{word} :: Integer | 1]"),
                word,
                "block parameter",
            );
        }
        // The parser refuses `super := 1`, with the same message.
        for word in ["nil", "true", "false", "self"] {
            assert_fixed_word(&format!("{word} := 1"), word, "local variable");
            assert_fixed_word(&format!("{word} :: Integer := 1"), word, "local variable");
        }
        // The parser reads `nil`, `true` and `false` in a pattern (BT-7319).
        assert_fixed_word("{self, b} := x", "self", "local variable");
        assert_fixed_word("#{#h => self} := x", "self", "local variable");
        for word in ["self", "super"] {
            for pattern in ["W", "W :: Integer", "{W, 1}", "#{#h => W}", "Result ok: W"] {
                let pattern = pattern.replace('W', word);
                assert_fixed_word(
                    &format!("x match: [{pattern} -> 1; _ -> 2]"),
                    word,
                    "pattern variable",
                );
            }
        }
    }

    /// The error is the only diagnostic: no "unused" or "shadows" warning
    /// about the same name beside it.
    #[test]
    fn a_fixed_word_is_reported_once() {
        for (source, message) in [
            (
                "Object subclass: K\n  m: nil => 1\n",
                "`nil` cannot be the name of a parameter",
            ),
            (
                "Object subclass: K\n  m => [:true | 1] value: 2\n",
                "`true` cannot be the name of a block parameter",
            ),
            (
                "Object subclass: K\n  m: x => {super, b} := x. b\n",
                "`super` cannot be the name of a local variable",
            ),
            (
                "Protocol define: P\n  m => 1\n  n: false => 1\n",
                "`false` cannot be the name of a parameter",
            ),
            (
                "Protocol define: P\n  m => 1\n  n: false => 1\n\nObject subclass: K\n  uses: P\n",
                "`false` cannot be the name of a parameter",
            ),
        ] {
            let module = parse_bt(source);
            let messages: Vec<String> = crate::semantic_analysis::analyse(&module)
                .result
                .diagnostics
                .iter()
                .map(|d| d.message.to_string())
                // The last case needs both in one source to be checked at once.
                .filter(|m| !m.starts_with("A class and a protocol cannot be in the same file"))
                .collect();
            assert_eq!(messages, [message], "{source}");
        }
    }

    /// Only `nil`, `true`, `false` and `super` are lost; a variable named
    /// `self` could be read, so its hint gives another reason.
    #[test]
    fn hint_gives_the_reason_of_the_word() {
        for (word, reason) in [
            ("nil", "could never be read"),
            ("true", "the Boolean true"),
            ("self", "two different objects"),
        ] {
            let diagnostics = diagnostics_for(&format!("{word} := 1"));
            let hint = diagnostics[0].hint.as_deref().expect("a hint");
            assert!(hint.contains(reason), "{word}: {hint}");
        }
    }

    /// A field is read as `self.nil`, never bare, and a `ClassBuilder` method
    /// block takes its receiver as `:self`.
    #[test]
    fn allows_fixed_words_where_they_can_be_read() {
        for source in [
            "Value subclass: K\n  field: nil = 1\n  field: self = 2\n  m => self.nil + self.self\n",
            "Actor subclass: K\n  state: true = 1\n",
            "[:self | self name]",
            "[:self :n | n * 2]",
        ] {
            let diagnostics = diagnostics_for(source);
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
