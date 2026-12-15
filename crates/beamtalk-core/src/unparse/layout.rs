// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The formatter's line width (owner decision, BT-6303: 100 columns).
//!
//! Every fits decision of the unparser, in a group or at a column-0 render,
//! uses this one number.

use beamtalk_cerl_doc::Document;

/// The columns a line may fill.
pub(crate) const LINE_WIDTH: isize = 100;

/// `doc` rendered at [`LINE_WIDTH`].
pub(crate) fn render(doc: &Document<'_>) -> String {
    doc.to_pretty_string_width(LINE_WIDTH)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_line_width_is_100() {
        assert_eq!(LINE_WIDTH, 100);
        let long = Document::Str("x");
        assert_eq!(render(&long), "x");
    }
}
