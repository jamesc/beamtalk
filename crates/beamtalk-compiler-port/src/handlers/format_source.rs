// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `format_source` command (BT-7486): the text `beamtalk fmt` would write.

use beamtalk_core::unparse::{FormatError, format_source};
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use eetf::{Map, Term};

use crate::respond::error_response;

/// Handle a `format_source` request: lay out `source`, the text that a class file is
/// about to have, as `beamtalk fmt` does at the line length of the project of
/// `source_path`.
///
/// `was` (optional) is the text that the file has now. If that isn't formatted,
/// `source` comes back as it is: someone who edits one method of such a file gets no
/// changes in the others.
///
/// Response on success: `#{status => ok, source => <<...>>}`. A text that the
/// formatter refuses gives `#{status => error, reason => parse_errors | refused,
/// message => <<...>>}`.
pub(crate) fn handle_format_source(request: &Map) -> Term {
    let Some(source) = map_get(request, "source").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'source' field".to_string()]);
    };
    let was = match map_get(request, "was") {
        None => None,
        Some(term) => match term_to_string(term) {
            Some(was) => Some(was),
            None => return error_response(&["Invalid 'was' field".to_string()]),
        },
    };
    let is_formatted = |text: &str| format_source(text).is_ok_and(|formatted| formatted == text);
    if was.is_some_and(|was| !is_formatted(&was)) {
        return formatted_response(&source);
    }
    match format_source(&source) {
        Ok(formatted) => formatted_response(&formatted),
        Err(refusal) => {
            let reason = match refusal {
                FormatError::ParseErrors => "parse_errors",
                _ => "refused",
            };
            Term::from(Map::from([
                (atom("status"), atom("error")),
                (atom("reason"), atom(reason)),
                (atom("message"), binary(&refusal.reason())),
            ]))
        }
    }
}

fn formatted_response(source: &str) -> Term {
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (atom("source"), binary(source)),
    ]))
}
