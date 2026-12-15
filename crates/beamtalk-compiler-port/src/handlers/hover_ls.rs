// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `hover_ls_send` (BT-6287 spike): the keyword send under the REPL's hover,
//! answered by the language service's own tree lookup
//! (`find_selector_lookup_in_expr`, the lookup behind go-to-definition and
//! rename) over the tolerant parse of `before ++ code ++ suffix`. No token walker.

use beamtalk_core::ast_walker::for_each_root_expr;
use beamtalk_core::source_analysis::{lex_with_eof, parse};
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use beamtalk_language_service::queries::definition_provider::{
    ReceiverHint, find_selector_lookup_in_expr,
};
use eetf::{Map, Term};

use crate::respond::error_response;

/// The receiver text when it is one token (what the REPL's doc lookup takes).
fn receiver_text(hint: &ReceiverHint, src: &str) -> Option<String> {
    match hint {
        ReceiverHint::ClassReference(name) => Some(name.to_string()),
        ReceiverHint::SelfReceiver => Some("self".into()),
        ReceiverHint::SuperReceiver => Some("super".into()),
        ReceiverHint::Expression(span) => {
            let text = src.get(span.start() as usize..span.end() as usize)?;
            (lex_with_eof(text).len() == 2).then(|| text.to_string())
        }
    }
}

/// Handle `hover_ls_send`: `before`/`code`/`suffix` binaries.
pub(crate) fn handle_hover_ls_send(request: &Map) -> Term {
    let field = |k| map_get(request, k).and_then(term_to_string);
    let (Some(before), Some(code), Some(suffix)) =
        (field("before"), field("code"), field("suffix"))
    else {
        return error_response(&["Missing or invalid before/code/suffix".to_string()]);
    };
    let mut reply = vec![(atom("status"), atom("ok"))];
    let end = before.len() + code.len();
    if !(before.ends_with(':') && code.is_empty() || code.ends_with(':')) {
        reply.push((atom("result"), atom("not_keyword")));
        return reply_term(reply);
    }
    let src = format!("{before}{code}{suffix}");
    let (module, _diags) = parse(lex_with_eof(&src));
    let offset = u32::try_from(end - 1).unwrap_or(u32::MAX);
    let mut found = None;
    for_each_root_expr(&module, |e| {
        if found.is_none() {
            found = find_selector_lookup_in_expr(e, offset);
        }
    });
    match found.and_then(|l| receiver_text(&l.receiver_hint, &src).map(|r| (r, l.selector_name))) {
        Some((receiver, selector)) => {
            reply.push((atom("result"), atom("ok")));
            reply.push((atom("receiver"), binary(&receiver)));
            reply.push((atom("selector"), binary(&selector)));
        }
        None => reply.push((atom("result"), atom("none"))),
    }
    reply_term(reply)
}

fn reply_term(reply: Vec<(Term, Term)>) -> Term {
    Term::from(Map::from(
        reply
            .into_iter()
            .collect::<std::collections::HashMap<_, _>>(),
    ))
}
