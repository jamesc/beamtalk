// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the type and method-header lookaheads already found out, so none of
//! them reads the same tokens again and again (BT-7257).
//!
//! The lookaheads are recursive (a type's arguments are types, and a map
//! shape asks at each of its lines whether a method header starts there) and
//! they tolerate malformed input, so one that fails is asked again: by the
//! level around it, by the next line, by the next token of a recovery. On
//! unclosed input such as `T(T(T(…` each level asked twice, which doubled the
//! work per level, up to [`super::MAX_NESTING_DEPTH`] levels.
//!
//! An answer depends only on the tokens from its start on and on how deep the
//! lookahead already is (the depth decides where it stops recursing), so both
//! are the key and an answer taken from here is the one a new scan would give.
//! The parser takes a token's kind only when it consumes it, and no lookahead
//! reads behind the current token. It moves trivia between tokens only
//! through [`Parser::edit_current_trivia`], which forgets the answers when that
//! changes whether a token starts a line.

use std::cell::RefCell;
use std::collections::HashMap;

use super::Parser;
use crate::source_analysis::Token;

/// A lookahead whose answers are kept.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Lookahead {
    /// `Parser::skip_paren_type_params`, below the depth limit.
    TypeParams,
    /// `Parser::skip_grouped_type`.
    TypeGroup,
    /// `Parser::skip_shape_type`.
    Shape,
    /// `Parser::is_keyword_method_params_at`: the `=>` side of a method header
    /// after the keyword parts from here on, or `None` where they are none.
    KeywordParams,
    /// `Parser::skip_method_modifiers_at` in a definition.
    DefinitionModifiers,
    /// `Parser::skip_method_modifiers_at` after the `>>` of an extension.
    ExtensionModifiers,
}

/// Which lookahead, from which token (its index), at which lookahead depth.
type Key = (Lookahead, usize, usize);

/// The answers so far: the index of the token after what was skipped, or
/// `None` where the lookahead found no such construct.
#[derive(Debug, Default)]
pub(super) struct LookaheadMemo {
    answers: RefCell<HashMap<Key, Option<usize>>>,
}

impl LookaheadMemo {
    /// The answer kept for `key`, if there is one.
    #[allow(clippy::option_option)] // whether it is known, and then the answer
    pub(super) fn get(&self, key: Key) -> Option<Option<usize>> {
        self.answers.borrow().get(&key).copied()
    }

    /// Keeps `answer` for `key`.
    pub(super) fn set(&self, key: Key, answer: Option<usize>) {
        self.answers.borrow_mut().insert(key, answer);
    }

    /// Forgets every answer.
    pub(super) fn clear(&mut self) {
        self.answers.get_mut().clear();
    }
}

/// What a lookahead over a run of like parts finds at one of them
/// ([`Parser::remembered_run`]).
pub(super) enum RunStep {
    /// Another part starts at this offset.
    Next(usize),
    /// The run ends here, with this answer for every part of it.
    End(Option<usize>),
}

impl Parser {
    /// The answer of `lookahead` from the token at `offset`, asked at lookahead
    /// depth `depth`: the one [`Self::lookaheads`] keeps, or else `scan`'s,
    /// which it then keeps. Every lookahead that can recurse, or that a later
    /// one repeats from the same token, goes through here, so malformed input
    /// cannot multiply the work per nesting level (BT-7257).
    pub(super) fn remembered(
        &self,
        lookahead: Lookahead,
        offset: usize,
        depth: usize,
        scan: impl FnOnce() -> Option<usize>,
    ) -> Option<usize> {
        let key = (lookahead, self.current + offset, depth);
        if let Some(answer) = self.lookaheads.get(key) {
            return answer.map(|index| index - self.current);
        }
        let answer = scan();
        self.lookaheads
            .set(key, answer.map(|after| self.current + after));
        answer
    }

    /// Changes the trivia of the current token by `edit`. The lookaheads ask
    /// whether a token starts a line, so what they found is forgotten if that
    /// changes.
    pub(super) fn edit_current_trivia<T>(&mut self, edit: impl FnOnce(&mut Token) -> T) -> T {
        let token = &mut self.tokens[self.current];
        let started_line = token.has_leading_newline();
        let result = edit(token);
        if token.has_leading_newline() != started_line {
            self.lookaheads.clear();
            self.brackets.take();
        }
        result
    }

    /// [`Self::remembered`] for a lookahead over a run of parts (keyword parts,
    /// modifiers) that is asked again at each of them. `step` reads one part;
    /// the answer is kept for every part passed, so the run is read once
    /// rather than once per part.
    pub(super) fn remembered_run(
        &self,
        lookahead: Lookahead,
        offset: usize,
        step: impl Fn(usize) -> RunStep,
    ) -> Option<usize> {
        let depth = self.lookahead_depth.get();
        let mut part = self.current + offset;
        let mut passed = Vec::new();
        let answer = loop {
            let key = (lookahead, part, depth);
            if let Some(answer) = self.lookaheads.get(key) {
                break answer;
            }
            passed.push(key);
            match step(part - self.current) {
                RunStep::Next(after) => part = self.current + after,
                RunStep::End(answer) => break answer.map(|after| self.current + after),
            }
        };
        // A run of one part, by far the most common, is not worth keeping.
        if passed.len() > 1 {
            for key in passed {
                self.lookaheads.set(key, answer);
            }
        }
        answer.map(|index| index - self.current)
    }
}
