// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Dictionary primitive implementations.
//!
//! **DDD Context:** Compilation — Code Generation
//!
//! Dictionaries are Erlang maps — immutable key-value collections.

use super::{at_path_if_absent_call, call_p0_self, call_self_p0, param, wrap_string_result};
use beamtalk_cerl_doc::Document;
use beamtalk_cerl_doc::docvec;
use beamtalk_cerl_doc::leaf;

/// Dictionary primitive implementations.
pub(crate) fn generate_dictionary_bif(
    selector: &str,
    params: &[String],
) -> Option<Document<'static>> {
    match selector {
        "size" => Some(Document::Str("call 'erlang':'map_size'(Self)")),
        "keys" => Some(Document::Str("call 'maps':'keys'(Self)")),
        "values" => Some(Document::Str("call 'maps':'values'(Self)")),
        "at:" => Some(call_p0_self("maps", "get", param(params, 0, "_Key"))),
        "at:ifAbsent:" => {
            let p0 = param(params, 0, "_Key");
            let p1 = param(params, 1, "_Block");
            Some(docvec![
                "call 'beamtalk_map':'at_if_absent'(Self, ",
                leaf::var(p0.to_string()),
                ", ",
                leaf::var(p1.to_string()),
                ")",
            ])
        }
        "at:ifPresent:" => {
            let p0 = param(params, 0, "_Key");
            let p1 = param(params, 1, "_Block");
            Some(docvec![
                "call 'beamtalk_map':'at_if_present'(Self, ",
                leaf::var(p0.to_string()),
                ", ",
                leaf::var(p1.to_string()),
                ")",
            ])
        }
        "at:ifPresent:ifAbsent:" => {
            let p0 = param(params, 0, "_Key");
            let p1 = param(params, 1, "_PresentBlock");
            let p2 = param(params, 2, "_AbsentBlock");
            Some(docvec![
                "call 'beamtalk_map':'at_if_present_if_absent'(Self, ",
                leaf::var(p0.to_string()),
                ", ",
                leaf::var(p1.to_string()),
                ", ",
                leaf::var(p2.to_string()),
                ")",
            ])
        }
        "atPath:ifAbsent:" => Some(at_path_if_absent_call(params)),
        "at:put:" => {
            let p0 = param(params, 0, "_Key");
            let p1 = param(params, 1, "_Value");
            Some(docvec![
                "call 'maps':'put'(",
                leaf::var(p0.to_string()),
                ", ",
                leaf::var(p1.to_string()),
                ", Self)"
            ])
        }
        "includesKey:" => Some(call_p0_self("maps", "is_key", param(params, 0, "_Key"))),
        "removeKey:" => Some(call_p0_self("maps", "remove", param(params, 0, "_Key"))),
        "merge:" => Some(call_self_p0(
            "beamtalk_map",
            "merge",
            param(params, 0, "_Other"),
        )),
        "doWithKey:" => Some(call_self_p0(
            "beamtalk_map",
            "do_with_key",
            param(params, 0, "_Block"),
        )),
        "do:" => Some(call_self_p0(
            "beamtalk_map",
            "do",
            param(params, 0, "_Block"),
        )),
        "includes:" => Some(call_self_p0(
            "beamtalk_map",
            "includes",
            param(params, 0, "_Element"),
        )),
        "printString" => Some(wrap_string_result(Document::Str(
            "call 'beamtalk_map':'print_string'(Self)",
        ))),
        _ => None,
    }
}
