// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The text that a module's positions are offsets into.
//!
//! **DDD Context:** Compilation — Code Generation

use beamtalk_core::source_analysis::Span;
use std::cell::OnceCell;

/// A source text that answers the line of a position from a table. Code
/// generation asks for a line at each send, and counting the newlines before
/// each took a tenth of its time (BT-7410).
#[derive(Debug, Clone)]
pub(in crate::core_erlang) struct SourceText {
    text: String,
    /// The offset of each newline of `text`, in order.
    newlines: OnceCell<Vec<usize>>,
}

impl SourceText {
    pub(in crate::core_erlang) fn new(text: String) -> Self {
        Self {
            text,
            newlines: OnceCell::new(),
        }
    }

    /// The 1-based line that `span` starts on, as [`Span::line_number`] answers it.
    pub(in crate::core_erlang) fn line_number(&self, span: Span) -> u32 {
        let newlines = self.newlines.get_or_init(|| {
            self.text
                .bytes()
                .enumerate()
                .filter_map(|(offset, byte)| (byte == b'\n').then_some(offset))
                .collect()
        });
        let before = newlines.partition_point(|&newline| newline < span.start() as usize);
        u32::try_from(before).unwrap_or(u32::MAX - 1) + 1
    }
}

impl std::ops::Deref for SourceText {
    type Target = str;

    fn deref(&self) -> &str {
        &self.text
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_table_answers_the_line_that_the_span_counts() {
        for text in ["", "one", "one\n", "\n\none\r\ntwo\n\u{e9}\nthree"] {
            let source = SourceText::new(text.to_string());
            for offset in 0..=u32::try_from(text.len()).unwrap() + 2 {
                let span = Span::new(offset, offset);
                assert_eq!(
                    source.line_number(span),
                    span.line_number(text),
                    "offset {offset} of {text:?}"
                );
            }
        }
    }
}
