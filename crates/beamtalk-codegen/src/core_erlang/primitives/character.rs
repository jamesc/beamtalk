// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Character primitive implementations.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Characters are integers (Unicode codepoints) at the BEAM level.
//! Comparison, `hash` and the predicates are inherited from `Integer` / `Object`
//! (BT-6402); only the Character-specific selectors are lowered here.

use super::{param, wrap_string_result};
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;

/// Character primitive implementations.
pub(crate) fn generate_character_bif(
    selector: &str,
    params: &[String],
) -> Option<Document<'static>> {
    let p0 = param(params, 0, "_Arg0");
    match selector {
        // Conversion
        "asInteger" => Some(Document::Str("Self")),
        "asString" | "displayString" => Some(wrap_string_result(Document::Str(
            "call 'beamtalk_character':'as_string'(Self)",
        ))),
        // Display
        "printString" => Some(wrap_string_result(Document::Str(
            "call 'beamtalk_character':'print_string'(Self)",
        ))),
        // Case conversion
        "uppercase" => Some(Document::Str(
            "call 'beamtalk_character':'to_uppercase'(Self)",
        )),
        "lowercase" => Some(Document::Str(
            "call 'beamtalk_character':'to_lowercase'(Self)",
        )),
        // Factory class method
        "value:" => Some(docvec![
            "call 'beamtalk_character':'value'(",
            leaf::var(p0.to_string()),
            ")"
        ]),
        _ => None,
    }
}
