// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The words that no variable can have as its name (BT-7322).
//!
//! **DDD Context:** Compilation
//!
//! The lexer reads `nil`, `true`, `false` and `self` as ordinary identifiers,
//! so each place that introduces a name has to refuse them. The parser and
//! semantic analysis both do; the rule and its message live here.

use crate::source_analysis::{Diagnostic, Span};

/// Whether `name` is `nil`, `true` or `false`, a word for one value. A pattern
/// that bound one as a variable would match any value (BT-2883, BT-7319).
pub(crate) fn is_value_word(name: &str) -> bool {
    matches!(name, "nil" | "true" | "false")
}

/// Whether `name` is `nil`, `true`, `false`, `self` or `super`.
pub(crate) fn is_fixed_word(name: &str) -> bool {
    is_value_word(name) || matches!(name, "self" | "super")
}

/// The error for a `kind` of variable (`"local variable"`) named `name`, if
/// `name` is a word with a fixed meaning.
pub(crate) fn fixed_word_error(name: &str, kind: &str, span: Span) -> Option<Diagnostic> {
    let reason = match name {
        "nil" => format!("`nil` always means the absent value, so the {kind} could never be read"),
        "true" | "false" => {
            format!("`{name}` always means the Boolean {name}, so the {kind} could never be read")
        }
        // A binding named `self` can be read, but only a message send sees it:
        // `self.name` still reads a field of the method's receiver.
        "self" => format!(
            "`self` is the receiver of the method: beside a {kind} of that name, `self name` and \
             `self.name` would be about two different objects"
        ),
        "super" => format!(
            "`super` only says where a message send looks for its method, so the {kind} could \
             never be read"
        ),
        _ => return None,
    };
    Some(
        Diagnostic::error(format!("`{name}` cannot be the name of a {kind}"), span)
            .with_hint(format!("{reason}. Use another name")),
    )
}
