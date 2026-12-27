// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where the brackets of a token stream close, found in one pass for the
//! type lookaheads, which ask at many tokens (BT-7257).
//!
//! An unclosed bracket is only known to be one at the end of the file, so
//! looking for its closer from each of a run of them takes time quadratic in
//! the length of the run. The table is made when a lookahead first needs it.

use std::collections::HashMap;

use crate::source_analysis::{Token, TokenKind};

/// A map shape `#{ … }` that is closed.
#[derive(Debug)]
pub(super) struct ShapeExtent {
    /// The index of its `}`.
    pub(super) closer: usize,
    /// The tokens directly inside it that start a line and could start a
    /// method header.
    pub(super) lines: Vec<usize>,
}

/// The brackets of a token stream, by token index.
#[derive(Debug)]
pub(super) struct BracketTable {
    closers: Vec<Option<usize>>,
    shapes: HashMap<usize, ShapeExtent>,
}

/// A `{` or `#{` whose `}` has not come yet.
struct OpenBrace {
    index: usize,
    /// How many of the other brackets were open at it.
    others: isize,
    /// Whether a `)` or `]` came that closes a bracket opened before it: it
    /// belongs to an enclosing construct, so this one is unclosed.
    cut_off: bool,
    lines: Vec<usize>,
}

impl BracketTable {
    pub(super) fn new(tokens: &[Token]) -> Self {
        Self {
            closers: closers(tokens),
            shapes: shapes(tokens),
        }
    }

    /// The closing bracket that brings the count back to where it was before
    /// the opening one at `index`, whatever kind of bracket the two are.
    pub(super) fn closer(&self, index: usize) -> Option<usize> {
        self.closers.get(index).copied().flatten()
    }

    /// The shape that the `#{` at `index` opens, if it is closed: by the `}`
    /// that ends as many braces, before a `)` or `]` with no opener inside it.
    pub(super) fn shape(&self, index: usize) -> Option<&ShapeExtent> {
        self.shapes.get(&index)
    }
}

fn closers(tokens: &[Token]) -> Vec<Option<usize>> {
    let mut closers = vec![None; tokens.len()];
    let mut open = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        if token.kind().is_opening_bracket() {
            open.push(index);
        } else if token.kind().is_closing_bracket()
            && let Some(opener) = open.pop()
        {
            closers[opener] = Some(index);
        }
    }
    closers
}

fn shapes(tokens: &[Token]) -> HashMap<usize, ShapeExtent> {
    let mut shapes = HashMap::new();
    let mut open: Vec<OpenBrace> = Vec::new();
    // The positions in `open` of the braces not cut off. Their `others` never
    // decrease, as every brace that a closer cuts off is taken out.
    let mut whole: Vec<usize> = Vec::new();
    let mut others = 0isize;
    for (index, token) in tokens.iter().enumerate() {
        match token.kind() {
            TokenKind::MapOpen | TokenKind::LeftBrace => {
                whole.push(open.len());
                open.push(OpenBrace {
                    index,
                    others,
                    cut_off: false,
                    lines: Vec::new(),
                });
            }
            TokenKind::LeftParen
            | TokenKind::LeftBracket
            | TokenKind::ListOpen
            | TokenKind::ArrayOpen => others += 1,
            TokenKind::RightParen | TokenKind::RightBracket => {
                others -= 1;
                while let Some(&at) = whole.last()
                    && open[at].others > others
                {
                    open[at].cut_off = true;
                    whole.pop();
                }
            }
            TokenKind::RightBrace => {
                if let Some(brace) = open.pop()
                    && !brace.cut_off
                {
                    whole.pop();
                    if *tokens[brace.index].kind() == TokenKind::MapOpen {
                        shapes.insert(
                            brace.index,
                            ShapeExtent {
                                closer: index,
                                lines: brace.lines,
                            },
                        );
                    }
                }
            }
            TokenKind::Identifier(_) | TokenKind::BinarySelector(_) | TokenKind::Keyword(_) => {
                if let Some(brace) = open.last_mut()
                    && brace.others == others
                    && token.has_leading_newline()
                {
                    brace.lines.push(index);
                }
            }
            _ => {}
        }
    }
    shapes
}
