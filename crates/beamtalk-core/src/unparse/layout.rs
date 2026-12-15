// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The formatter's internal layout version (BT-6304, epic BT-6303).
//!
//! Every layout change of the formatter series lands behind [`Layout::Next`],
//! so the default output ([`Layout::Current`]) stays byte-identical until the
//! last step of the series flips the default. The switch is internal: the CLI
//! exposes it as a hidden `beamtalk fmt --layout next` option, and it is not
//! part of the user documentation.
//!
//! The unparser is a tree of free functions that carry no context, so the
//! active layout is held in a thread-local that [`with_layout`] sets for the
//! duration of one render and restores afterwards. Code that needs to branch
//! asks [`layout`] — the single place the choice is read.

use std::cell::Cell;

use beamtalk_cerl_doc::{DEFAULT_LINE_WIDTH, Document};

/// Which layout rules the formatter applies.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Layout {
    /// The layout `beamtalk fmt` has always produced. The default.
    #[default]
    Current,
    /// The layout under construction (BT-6303). Equal to [`Layout::Current`]
    /// until a step of the series says otherwise.
    Next,
}

thread_local! {
    static ACTIVE: Cell<Layout> = const { Cell::new(Layout::Current) };
}

/// The layout the current render uses.
pub(crate) fn layout() -> Layout {
    ACTIVE.with(Cell::get)
}

/// The line width of the `next` layout (owner decision, BT-6303): 100
/// columns. `current` keeps [`DEFAULT_LINE_WIDTH`] (80) until the series
/// deletes it.
pub(crate) const NEXT_LINE_WIDTH: isize = 100;

/// The line width the active layout fits lines into. Every fits decision of
/// the unparser, in a group or at a column-0 render, uses this one number.
pub(crate) fn line_width() -> isize {
    match layout() {
        Layout::Current => DEFAULT_LINE_WIDTH,
        Layout::Next => NEXT_LINE_WIDTH,
    }
}

/// `doc` rendered at the active layout's [`line_width`].
pub(crate) fn render(doc: &Document<'_>) -> String {
    doc.to_pretty_string_width(line_width())
}

/// Runs `f` with `layout` active, restoring the previous layout afterwards
/// (also when `f` panics).
pub(crate) fn with_layout<T>(layout: Layout, f: impl FnOnce() -> T) -> T {
    struct Restore(Layout);
    impl Drop for Restore {
        fn drop(&mut self) {
            ACTIVE.with(|active| active.set(self.0));
        }
    }
    let _restore = Restore(ACTIVE.with(|active| active.replace(layout)));
    f()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn default_layout_is_current() {
        assert_eq!(layout(), Layout::Current);
        assert_eq!(Layout::default(), Layout::Current);
    }

    #[test]
    fn each_layout_has_its_own_line_width() {
        assert_eq!(line_width(), 80);
        with_layout(Layout::Next, || assert_eq!(line_width(), 100));
        assert_eq!(line_width(), 80);
    }

    #[test]
    fn with_layout_scopes_and_restores() {
        with_layout(Layout::Next, || {
            assert_eq!(layout(), Layout::Next);
            with_layout(Layout::Current, || assert_eq!(layout(), Layout::Current));
            assert_eq!(layout(), Layout::Next);
        });
        assert_eq!(layout(), Layout::Current);
    }

    #[test]
    fn with_layout_restores_after_a_panic() {
        let result = std::panic::catch_unwind(|| with_layout(Layout::Next, || panic!("boom")));
        assert!(result.is_err());
        assert_eq!(layout(), Layout::Current);
    }
}
