// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Actor type primitive implementations.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Contains BIF generators for BEAM process and concurrency types:
//! `Pid`, `Port`, `Reference`, `FileHandle`.

use super::{param, wrap_string_result};
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;

/// Generates BIFs for opaque BEAM types (Pid, Port, Reference).
///
/// These types share identical structure: `asString`
/// (which delegates to a type-specific function in `beamtalk_opaque_ops`).
/// Extra selectors (e.g. `isAlive` for Pid) are handled via `extra_selector`.
pub(crate) fn generate_opaque_bif(
    selector: &str,
    params: &[String],
    to_string_fn: &'static str,
    extra_selector: fn(&str, &[String]) -> Option<Document<'static>>,
) -> Option<Document<'static>> {
    match selector {
        "asString" => Some(wrap_string_result(Document::Str(to_string_fn))),
        _ => extra_selector(selector, params),
    }
}

/// Registry entry point for `Pid` primitives.
pub(crate) fn generate_pid_bif(selector: &str, params: &[String]) -> Option<Document<'static>> {
    generate_opaque_bif(
        selector,
        params,
        "call 'beamtalk_opaque_ops':'pid_to_string'(Self)",
        pid_extra,
    )
}

/// Registry entry point for `Port` primitives.
pub(crate) fn generate_port_bif(selector: &str, params: &[String]) -> Option<Document<'static>> {
    generate_opaque_bif(
        selector,
        params,
        "call 'beamtalk_opaque_ops':'port_to_string'(Self)",
        no_extra,
    )
}

/// Registry entry point for `Reference` primitives.
pub(crate) fn generate_reference_bif(
    selector: &str,
    params: &[String],
) -> Option<Document<'static>> {
    generate_opaque_bif(
        selector,
        params,
        "call 'beamtalk_opaque_ops':'ref_to_string'(Self)",
        reference_extra,
    )
}

pub(crate) fn pid_extra(selector: &str, params: &[String]) -> Option<Document<'static>> {
    match selector {
        // Local pids take a guard clause; a pid of another node asks that node.
        "isAlive" => Some(Document::Str("call 'beamtalk_pid':'isAlive'(Self)")),
        // Forced process termination (erlang:exit(Pid, kill))
        "kill" => Some(Document::Str("call 'erlang':'exit'(Self, 'kill')")),
        // Exit with arbitrary reason (erlang:exit(Pid, Reason))
        "exit:" => {
            let p0 = param(params, 0, "_Reason");
            Some(docvec![
                "call 'erlang':'exit'(Self, ",
                leaf::var(p0.to_string()),
                ")"
            ])
        }
        _ => None,
    }
}

pub(crate) fn reference_extra(selector: &str, _params: &[String]) -> Option<Document<'static>> {
    match selector {
        // Ends a monitor of Actor>>monitor, or a watch of Actor>>watch:then:
        // (ADR 0172), whose entry in the actor's table goes with it.
        "demonitor" => Some(Document::Str(
            "call 'beamtalk_actor_waits':'demonitor'(Self)",
        )),
        _ => None,
    }
}

pub(crate) fn no_extra(_selector: &str, _params: &[String]) -> Option<Document<'static>> {
    None
}

#[cfg(test)]
mod tests {
    use super::super::doc_to_string;
    use super::*;

    // Registry wrapper entry points: assert each wrapper threads the
    // correct `to_string_fn` and `extra_selector` through `generate_opaque_bif`.

    #[test]
    fn test_pid_bif_as_string_and_extra() {
        assert_eq!(
            doc_to_string(generate_pid_bif("asString", &[])),
            Some("call 'beamtalk_primitive':'string_from_binary'(call 'beamtalk_opaque_ops':'pid_to_string'(Self))".to_string())
        );
        assert_eq!(
            doc_to_string(generate_pid_bif("isAlive", &[])),
            Some("call 'beamtalk_pid':'isAlive'(Self)".to_string())
        );
    }

    #[test]
    fn test_port_bif_as_string_and_no_extra() {
        assert_eq!(
            doc_to_string(generate_port_bif("asString", &[])),
            Some("call 'beamtalk_primitive':'string_from_binary'(call 'beamtalk_opaque_ops':'port_to_string'(Self))".to_string())
        );
        // Port has no extra selectors.
        assert_eq!(doc_to_string(generate_port_bif("isAlive", &[])), None);
    }

    #[test]
    fn test_reference_bif_as_string_and_extra() {
        assert_eq!(
            doc_to_string(generate_reference_bif("asString", &[])),
            Some("call 'beamtalk_primitive':'string_from_binary'(call 'beamtalk_opaque_ops':'ref_to_string'(Self))".to_string())
        );
        assert_eq!(
            doc_to_string(generate_reference_bif("demonitor", &[])),
            Some("call 'beamtalk_actor_waits':'demonitor'(Self)".to_string())
        );
    }

    // pid_extra tests

    #[test]
    fn test_pid_extra_unknown_returns_none() {
        assert_eq!(doc_to_string(pid_extra("unknown", &[])), None);
    }

    // reference_extra tests

    #[test]
    fn test_reference_demonitor() {
        let result = doc_to_string(reference_extra("demonitor", &[]));
        assert_eq!(
            result,
            Some("call 'beamtalk_actor_waits':'demonitor'(Self)".to_string())
        );
    }

    #[test]
    fn test_reference_extra_unknown_returns_none() {
        assert_eq!(doc_to_string(reference_extra("unknown", &[])), None);
    }

    // no_extra tests

    #[test]
    fn test_no_extra_returns_none() {
        assert_eq!(doc_to_string(no_extra("anything", &[])), None);
    }
}
