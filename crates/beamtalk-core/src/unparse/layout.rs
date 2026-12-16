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
    use crate::unparse::format_source;

    #[test]
    fn a_send_fits_up_to_100_columns_and_breaks_beyond() {
        assert_eq!(LINE_WIDTH, 100);
        let fits = format!("x foo: {} bar: 1\n", "a".repeat(86));
        assert_eq!(fits.trim_end().len(), 100);
        assert_eq!(format_source(&fits).ok().as_deref(), Some(fits.as_str()));
        let long = format!("x foo: {} bar: 1\n", "a".repeat(87));
        let out = format_source(&long).expect("formats");
        assert!(out.starts_with("x\n  foo: "), "got: {out}");
    }
}
