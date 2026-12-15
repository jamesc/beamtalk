// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `hover_keyword_send` (BT-6275 spike): the keyword send under the editor's
//! hover, scanned with the Rust lexer instead of the Erlang second lexer in
//! `beamtalk_repl_editor_context:keyword_send_at/3`.

use beamtalk_core::source_analysis::{TokenKind, lex};
use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use eetf::{Map, Term};

use crate::respond::error_response;

#[derive(Clone, Copy, PartialEq)]
enum K {
    Keyword,
    Word,
    Param,
    Open,
    Close,
    Sep,
    Newline,
    Other,
}

struct Tok<'s> {
    kind: K,
    text: &'s str,
    end: usize,
}

/// `toks[i]` (ending at `end`) starts an adjacent `ident@Ident`.
fn is_qualified(toks: &[beamtalk_core::source_analysis::Token], i: usize, end: usize) -> bool {
    matches!(toks.get(i + 1), Some(t) if *t.kind() == TokenKind::At && t.span().start() as usize == end)
        && matches!(toks.get(i + 2), Some(t) if matches!(t.kind(), TokenKind::Identifier(_)))
}

/// `None`: an interpolated string never closes (text is unscannable).
fn scan(src: &str) -> Option<Vec<Tok<'_>>> {
    let mut out: Vec<Tok<'_>> = Vec::new();
    let (mut prev_end, mut depth, mut str_start) = (0usize, 0usize, 0usize);
    let toks = lex(src);
    let mut i = 0;
    while i < toks.len() {
        let (s, e) = (
            toks[i].span().start() as usize,
            toks[i].span().end() as usize,
        );
        if depth == 0 {
            for (off, _) in src[prev_end..s].match_indices('\n') {
                out.push(Tok {
                    kind: K::Newline,
                    text: "\n",
                    end: prev_end + off + 1,
                });
            }
        }
        prev_end = e;
        let after_param = out.last().is_some_and(|t| t.kind == K::Param);
        let mut push = |kind, end| {
            out.push(Tok {
                kind,
                text: &src[s..end],
                end,
            });
        };
        match toks[i].kind() {
            TokenKind::StringStart(_) => {
                if depth == 0 {
                    str_start = s;
                }
                depth += 1;
            }
            TokenKind::StringEnd(_) => {
                depth = depth.saturating_sub(1);
                if depth == 0 {
                    out.push(Tok {
                        kind: K::Word,
                        text: &src[str_start..e],
                        end: e,
                    });
                }
            }
            _ if depth > 0 => {}
            TokenKind::Keyword(_) => push(K::Keyword, e),
            TokenKind::LeftParen
            | TokenKind::LeftBracket
            | TokenKind::LeftBrace
            | TokenKind::MapOpen
            | TokenKind::ListOpen
            | TokenKind::ArrayOpen => push(K::Open, e),
            TokenKind::RightParen | TokenKind::RightBracket | TokenKind::RightBrace => {
                push(K::Close, e);
            }
            TokenKind::Assign | TokenKind::Caret | TokenKind::Semicolon => push(K::Sep, e),
            TokenKind::Period => {
                let field = src[e..].starts_with(|c: char| c.is_ascii_alphabetic() || c == '_');
                push(if field { K::Other } else { K::Sep }, e);
            }
            TokenKind::Pipe if after_param => push(K::Sep, e),
            TokenKind::Colon => match toks.get(i + 1).map(|t| (t.kind(), t.span())) {
                Some((TokenKind::Identifier(_), sp)) if sp.start() as usize == e => {
                    i += 1;
                    prev_end = sp.end() as usize;
                    out.push(Tok {
                        kind: K::Param,
                        text: &src[s..prev_end],
                        end: prev_end,
                    });
                }
                _ => push(K::Other, e),
            },
            // `package@Class` is one word.
            TokenKind::Identifier(_) if is_qualified(&toks, i, e) => {
                prev_end = toks[i + 2].span().end() as usize;
                i += 2;
                out.push(Tok {
                    kind: K::Word,
                    text: &src[s..prev_end],
                    end: prev_end,
                });
            }
            TokenKind::Identifier(_)
            | TokenKind::Integer(_)
            | TokenKind::Float(_)
            | TokenKind::String(_)
            | TokenKind::Symbol(_)
            | TokenKind::Character(_) => {
                push(K::Word, e);
            }
            _ => push(K::Other, e),
        }
        i += 1;
    }
    (depth == 0).then_some(out)
}

/// `(receiver, selector)` of the keyword send whose keyword ends at
/// `hover_end`; `Err(())` when the text is unscannable or no keyword is there.
fn send_at(src: &str, hover_end: usize) -> Result<Option<(&str, String)>, ()> {
    let mut toks = scan(src).ok_or(())?;
    // A newline ends a statement unless the next line starts with a keyword.
    let mut i = 0;
    while i < toks.len() {
        let nl = toks[i].kind == K::Newline;
        let next = toks.get(i + 1).map(|t| t.kind);
        if nl && matches!(next, Some(K::Newline | K::Keyword)) {
            toks.remove(i);
        } else {
            if nl {
                toks[i].kind = K::Sep;
            }
            i += 1;
        }
    }
    let h = toks
        .iter()
        .position(|t| t.end == hover_end && t.kind == K::Keyword)
        .ok_or(())?;
    // (depth, token) in source order; brackets carry their outer depth.
    let mut seg: Vec<(usize, &Tok<'_>)> = vec![(0, &toks[h])];
    let mut d = 0;
    for t in toks[..h].iter().rev() {
        match t.kind {
            K::Close => d += 1,
            K::Open | K::Sep if d == 0 => break,
            K::Open => d -= 1,
            _ => {}
        }
        seg.insert(0, (d, t));
    }
    d = 0;
    for t in &toks[h + 1..] {
        match t.kind {
            K::Open => d += 1,
            K::Close | K::Sep if d == 0 => break,
            K::Close => d -= 1,
            _ => {}
        }
        let tag = if t.kind == K::Open { d - 1 } else { d };
        seg.push((tag, t));
    }
    let top_kw = |&&(d, t): &&(usize, &Tok<'_>)| d == 0 && t.kind == K::Keyword;
    let selector: String = seg.iter().filter(top_kw).map(|(_, t)| t.text).collect();
    let before: Vec<_> = seg.iter().take_while(|x| !top_kw(x)).collect();
    Ok(match before.as_slice() {
        [(0, t)] if t.kind == K::Word => Some((t.text, selector)),
        _ => None,
    })
}

/// Handle `hover_keyword_send`: `before`/`code`/`suffix` binaries. Replies
/// `#{status => ok, result => ok | none | not_keyword, receiver, selector}`.
pub(crate) fn handle_hover_keyword_send(request: &Map) -> Term {
    let field = |k| map_get(request, k).and_then(term_to_string);
    let (Some(before), Some(code), Some(suffix)) =
        (field("before"), field("code"), field("suffix"))
    else {
        return error_response(&["Missing or invalid before/code/suffix".to_string()]);
    };
    let src = format!("{before}{code}{suffix}");
    let found = send_at(&src, before.len() + code.len());
    let mut reply = vec![(atom("status"), atom("ok"))];
    match found {
        Ok(Some((receiver, selector))) => {
            reply.push((atom("result"), atom("ok")));
            reply.push((atom("receiver"), binary(receiver)));
            reply.push((atom("selector"), binary(&selector)));
        }
        Ok(None) => reply.push((atom("result"), atom("none"))),
        // Not a keyword token (or unscannable): a hovered `…:` shows nothing.
        Err(()) => {
            let kind = if code.ends_with(':') {
                atom("none")
            } else {
                atom("not_keyword")
            };
            reply.push((atom("result"), kind));
        }
    }
    Term::from(Map::from(
        reply
            .into_iter()
            .collect::<std::collections::HashMap<_, _>>(),
    ))
}
