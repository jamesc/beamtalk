// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `|>` re-sugaring record (ADR 0145 § AST representation).
//!
//! **DDD Context:** Source Analysis
//!
//! There is no pipeline node in the tree. The parser builds
//! `recv m1 |> m2 |> m3` directly as the left-nested sends it means,
//! `((recv m1) m2) m3`, so analysis, codegen and `ThreadedIr` see ordinary
//! sends. What the tree cannot say is that the author wrote `|>`. The parser
//! therefore records, for each send whose message followed a `|>` token, that
//! send's span. The unparser prints `|>` before each recorded send, so
//! `beamtalk fmt` and a method's reflected source show the pipeline as
//! written.
//!
//! The record lives on the definition that owns the code: on
//! [`MethodDefinition::pipeline_sends`](super::MethodDefinition) for a method
//! body, and on [`Module::pipeline_sends`](super::Module) for everything
//! outside a method (top-level and REPL expressions, state and class-variable
//! initialisers). Every `unparse_method` / `unparse_module` call sees it
//! without a caller passing it along.
//!
//! Sends are keyed by span. A synthesised send gets the hand-nested span
//! (from its receiver's start to its message's end), so spans in one
//! definition are unique, and normalisation and cloning keep them: the record
//! still matches after the operand-paren peel and restore.
//!
//! # Comments between stages
//!
//! A comment written between two stages attaches to the record entry of the
//! send whose `|>` follows it: an end-of-line comment after the previous
//! stage is that entry's `trailing` comment, and comments on their own lines
//! before the `|>` are its `leading` comments. So in
//!
//! ```text
//! total := orders select: [:o | o isPaid]   // paid only
//!   // sum the amounts
//!   |> collect: [:o | o amount]
//!   |> sum
//! ```
//!
//! both comments belong to the `collect:` send's entry: they sit between the
//! `select:` stage and the `|>` that starts `collect:`. Comments between a
//! trailing `|>` and the stage on a later line (an end-of-line comment after
//! the `|>`, or comments on their own lines before the stage) also belong to
//! that entry, after its other leading comments, so they are printed before
//! the `|>` on their own lines. A comment after the last stage
//! is the statement's own trailing comment, as before.

use std::collections::BTreeMap;

use super::CommentAttachment;
use super::span_table::{entries_within, span_key as key};
use crate::span::Span;

/// The sends of one definition that were written with `|>` (ADR 0145).
///
/// Keyed by the send's span; each entry holds the comments written between
/// the previous stage and the `|>` (see the module docs). Empty for code with
/// no pipeline. Ordered by source position, so its `Debug` form (which tree
/// comparisons in tests read) is deterministic; that form shows each key as a
/// [`Span`], like every other position in the tree.
#[derive(Clone, Default, PartialEq)]
pub struct PipelineSends {
    sends: BTreeMap<(u32, u32), CommentAttachment>,
}

impl std::fmt::Debug for PipelineSends {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_map()
            .entries(
                self.sends
                    .iter()
                    .map(|(&(start, end), comments)| (Span::new(start, end), comments)),
            )
            .finish()
    }
}

impl PipelineSends {
    /// `true` if no send was written with `|>`.
    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.sends.is_empty()
    }

    /// The number of recorded `|>` sends.
    #[must_use]
    pub fn len(&self) -> usize {
        self.sends.len()
    }

    /// Records that the send spanning `span` was written after a `|>`, with
    /// the comments written between the previous stage and that `|>`.
    pub fn record(&mut self, span: Span, comments: CommentAttachment) {
        self.sends.insert(key(span), comments);
    }

    /// `true` if the send spanning `span` was written after a `|>`.
    #[must_use]
    pub fn contains(&self, span: Span) -> bool {
        self.sends.contains_key(&key(span))
    }

    /// The comments written before the `|>` of the send spanning `span`, or
    /// `None` if that send was not written with `|>`.
    #[must_use]
    pub fn comments(&self, span: Span) -> Option<&CommentAttachment> {
        self.sends.get(&key(span))
    }

    /// The recorded send spans, in source order.
    pub fn spans(&self) -> impl Iterator<Item = Span> + '_ {
        self.sends.keys().map(|&(start, end)| Span::new(start, end))
    }

    /// The entries whose sends lie inside `span`, with their comments.
    ///
    /// For a definition rebuilt from part of another one's code, such as a
    /// `ClassBuilder` block method (`#sel => [:self | …]`): the block's `|>`
    /// sends were recorded on the enclosing definition, so the rebuilt one
    /// takes the entries inside the block.
    #[must_use]
    pub fn within(&self, span: Span) -> Self {
        Self {
            sends: entries_within(&self.sends, span),
        }
    }
}

impl FromIterator<(Span, CommentAttachment)> for PipelineSends {
    fn from_iter<I: IntoIterator<Item = (Span, CommentAttachment)>>(iter: I) -> Self {
        Self {
            sends: iter
                .into_iter()
                .map(|(span, comments)| (key(span), comments))
                .collect(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::{Comment, CommentKind};

    fn comment(text: &str, start: u32) -> Comment {
        Comment {
            content: text.into(),
            span: Span::new(start, start + 1),
            kind: CommentKind::Line,
            preceding_blank_line: false,
            glued: false,
        }
    }

    fn leading(text: &str) -> CommentAttachment {
        CommentAttachment {
            leading: vec![comment(text, 0)],
            ..CommentAttachment::default()
        }
    }

    fn sends(spans: &[(u32, u32)]) -> PipelineSends {
        spans
            .iter()
            .map(|&(s, e)| (Span::new(s, e), CommentAttachment::default()))
            .collect()
    }

    fn spans_of(p: &PipelineSends) -> Vec<(u32, u32)> {
        p.spans().map(|s| (s.start(), s.end())).collect()
    }

    #[test]
    fn default_is_empty() {
        let p = PipelineSends::default();
        assert!(p.is_empty());
        assert_eq!(p.len(), 0);
        assert_eq!(p.spans().count(), 0);
        assert!(!p.contains(Span::new(0, 5)));
        assert_eq!(p.comments(Span::new(0, 5)), None);
    }

    #[test]
    fn record_round_trips_span_and_comments() {
        let mut p = PipelineSends::default();
        let attachment = CommentAttachment {
            leading: vec![comment("sum the amounts", 3)],
            trailing: Some(comment("paid only", 9)),
            ..CommentAttachment::default()
        };
        p.record(Span::new(10, 20), attachment.clone());
        assert!(!p.is_empty());
        assert_eq!(p.len(), 1);
        assert!(p.contains(Span::new(10, 20)));
        assert_eq!(p.comments(Span::new(10, 20)), Some(&attachment));
    }

    #[test]
    fn lookup_requires_exact_span() {
        let p = sends(&[(10, 20)]);
        for (s, e) in [(10, 19), (11, 20), (9, 20), (10, 21), (0, 30)] {
            assert!(!p.contains(Span::new(s, e)), "({s}, {e})");
            assert_eq!(p.comments(Span::new(s, e)), None, "({s}, {e})");
        }
    }

    #[test]
    fn re_recording_a_span_replaces_its_entry() {
        let mut p = PipelineSends::default();
        p.record(Span::new(1, 4), leading("first"));
        p.record(Span::new(1, 4), leading("second"));
        assert_eq!(p.len(), 1);
        assert_eq!(p.comments(Span::new(1, 4)), Some(&leading("second")));
    }

    #[test]
    fn spans_are_in_source_order_whatever_the_insertion_order() {
        let p = sends(&[(30, 40), (0, 10), (20, 25), (0, 5)]);
        assert_eq!(spans_of(&p), vec![(0, 5), (0, 10), (20, 25), (30, 40)]);
    }

    #[test]
    fn within_keeps_only_entries_inside_the_span() {
        let p = sends(&[(0, 5), (10, 20), (12, 15), (18, 30), (40, 50)]);
        let inner = p.within(Span::new(10, 25));
        // (10, 20) and (12, 15) are inside; (18, 30) overhangs the end.
        assert_eq!(spans_of(&inner), vec![(10, 20), (12, 15)]);
    }

    #[test]
    fn within_includes_entries_touching_the_boundaries() {
        let p = sends(&[(10, 20), (10, 30), (5, 20)]);
        let inner = p.within(Span::new(10, 20));
        assert_eq!(spans_of(&inner), vec![(10, 20)]);
    }

    #[test]
    fn within_preserves_comments_and_leaves_the_source_untouched() {
        let mut p = PipelineSends::default();
        p.record(Span::new(10, 20), leading("kept"));
        p.record(Span::new(50, 60), leading("dropped"));
        let inner = p.within(Span::new(0, 30));
        assert_eq!(inner.len(), 1);
        assert_eq!(inner.comments(Span::new(10, 20)), Some(&leading("kept")));
        assert_eq!(p.len(), 2);
    }

    #[test]
    fn within_with_no_entries_inside_is_empty() {
        let p = sends(&[(0, 5), (40, 50)]);
        assert!(p.within(Span::new(10, 30)).is_empty());
        assert!(
            PipelineSends::default()
                .within(Span::new(0, 100))
                .is_empty()
        );
    }

    #[test]
    fn from_iterator_matches_repeated_record() {
        let entries = [
            (Span::new(20, 30), leading("b")),
            (Span::new(0, 10), leading("a")),
        ];
        let collected: PipelineSends = entries.iter().cloned().collect();
        let mut recorded = PipelineSends::default();
        for (span, comments) in entries {
            recorded.record(span, comments);
        }
        assert_eq!(collected, recorded);
    }

    #[test]
    fn from_iterator_later_duplicate_wins() {
        let p: PipelineSends = [
            (Span::new(1, 2), leading("old")),
            (Span::new(1, 2), leading("new")),
        ]
        .into_iter()
        .collect();
        assert_eq!(p.len(), 1);
        assert_eq!(p.comments(Span::new(1, 2)), Some(&leading("new")));
    }

    #[test]
    fn equality_compares_entries_and_comments() {
        assert_eq!(sends(&[(0, 1), (2, 3)]), sends(&[(2, 3), (0, 1)]));
        assert_ne!(sends(&[(0, 1)]), sends(&[(0, 2)]));
        let mut with_comment = PipelineSends::default();
        with_comment.record(Span::new(0, 1), leading("x"));
        assert_ne!(with_comment, sends(&[(0, 1)]));
    }

    #[test]
    fn debug_shows_span_keys_in_source_order() {
        let shown = format!("{:?}", sends(&[(30, 40), (0, 10)]));
        let first = shown.find("Span { start: 0, end: 10 }");
        let second = shown.find("Span { start: 30, end: 40 }");
        assert!(first.is_some() && second.is_some(), "{shown}");
        assert!(first < second, "{shown}");
        assert_eq!(format!("{:?}", PipelineSends::default()), "{}");
    }
}
