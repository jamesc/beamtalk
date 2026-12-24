// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk expression synthesis shared by the MCP and LSP tooling surfaces.
//!
//! **DDD Context:** Language Service — Tooling Surface Parity
//!
//! What is left here still has callers that build a Beamtalk expression and
//! submit it through the workspace's `evaluate` REPL op (ADR 0082 "Rationale:
//! why no new REPL ops"): `beamtalk-mcp`'s `precheck_method` tool and
//! `beamtalk-lsp`'s `beamtalk.precheckMethod` command.
//! Every other editing surface sends a structured operation with its names as
//! params instead: `save-method`/`save-class` (BT-5203), `flush` (BT-5204) and
//! `remove-method`/`remove-class`/`rename-class`/`rename-method` (BT-5728;
//! the CLI REPL and LSP callers moved in BT-5802). A builder whose last caller
//! moves to an operation is deleted, not kept.
//!
//! Per `docs/development/architecture-principles.md` § Duplication & the
//! Shared-Leaf-Module Pattern: `beamtalk-mcp` and `beamtalk-lsp` both depend
//! on `beamtalk-core`, so a builder both need has a single home here, below
//! both crates; the unit tests below are this module's conformance suite.
//!
//! # Caller responsibility: `class` and `selector` are not validated here
//!
//! Only the string-*value* argument (`body`) is escaped via
//! [`escape_string_literal`] before being embedded as a Beamtalk string
//! literal. `class` and `selector` are interpolated **unescaped**
//! as bare Beamtalk source tokens (class names, symbol literals) — the correct
//! shape for e.g. `Counter precheckCompile: #increment source: "..."`, where
//! `Counter` must appear as a real identifier, not a quoted string. Passing
//! attacker-controlled or otherwise unvalidated text through as `class` or
//! `selector` lets it inject arbitrary Beamtalk source into the expression
//! that gets evaluated. Both current callers (`beamtalk-mcp`'s tool handlers
//! and `beamtalk-lsp`'s `validate_class_name`/`validate_selector`) validate
//! these arguments before calling in here — any new caller must do the same.

use crate::unparse::escape_string_literal;

/// Build the Beamtalk expression for the `precheck_method` MCP tool / LSP
/// `beamtalk.precheckMethod` command — the pre-save advisory precheck (ADR
/// 0105 Phase 3). Selector is the bare form (no leading `#`).
/// Nothing installs; `Behaviour>>precheckCompile:source:` is read-only.
///
/// `class` and `selector` are interpolated unescaped — see the module docs'
/// "Caller responsibility" note; the caller must validate them first.
pub fn precheck_method_expr(class: &str, selector: &str, body: &str) -> String {
    format!(
        "{} precheckCompile: #{} source: \"{}\"",
        class,
        selector,
        escape_string_literal(body),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    // These golden tests are this module's conformance suite: both
    // `beamtalk-mcp` and `beamtalk-lsp` call these functions directly, so a
    // single passing suite here is enough to guarantee those two surfaces
    // agree with each other.

    #[test]
    fn precheck_method_expr_compiles_precheck_compile_source() {
        // `precheck_method` / `beamtalk.precheckMethod` → `aClass
        // precheckCompile: #selector source: body`.
        assert_eq!(
            precheck_method_expr("Counter", "getCount", "getCount => \"nope\""),
            "Counter precheckCompile: #getCount source: \"getCount => \"\"nope\"\"\"",
        );
    }

    #[test]
    fn precheck_method_expr_preserves_keyword_selectors() {
        assert_eq!(
            precheck_method_expr("Dict", "at:put:", "..."),
            "Dict precheckCompile: #at:put: source: \"...\"",
        );
    }
}
