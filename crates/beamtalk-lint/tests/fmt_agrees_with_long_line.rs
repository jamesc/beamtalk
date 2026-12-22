// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What `beamtalk fmt` writes for a long declaration passes the `long-line`
//! lint (BT-6668, BT-6748), so the two never disagree about it.

use beamtalk_core::unparse::{LineLength, format_source};
use beamtalk_lint::long_line_diagnostics;

const SOURCES: &[&str] = &[
    "Object subclass: C\n  onReload: callback :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object) =>\n    callback\n",
    "Object subclass: C\n  aVeryLongUnarySelectorNameThatGoesOnAndOnForeverAndEver -> Block(ResolvedConfig, String, Object) => nil\n",
    "Protocol define: P\n  onReload: callback :: Block(ResolvedConfig, String, Object) -> Block(ResolvedConfig, String, Object)\n",
    "Object subclass: C\n  state: handlers :: Dictionary(SomeVeryLongKeyTypeName, Block(ResolvedConfig, String, Object)) = #{}\n",
];

#[test]
fn formatted_declarations_have_no_long_line() {
    for source in SOURCES {
        let limit = LineLength::default();
        assert!(
            !long_line_diagnostics(source, limit).is_empty(),
            "the input should be too long: {source}"
        );
        let out = format_source(source).expect("source formats");
        let diagnostics = long_line_diagnostics(&out, limit);
        assert!(diagnostics.is_empty(), "{out}\n{diagnostics:?}");
    }
}
