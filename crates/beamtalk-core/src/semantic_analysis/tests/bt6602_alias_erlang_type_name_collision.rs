// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6602: two aliases of one module whose generated Erlang `-type` names
//! are equal are a compile-time error at the second alias, not an erlc error.

use super::*;
use crate::source_analysis::Severity;

fn errors(src: &str) -> Vec<String> {
    let tokens = crate::source_analysis::lex_with_eof(src);
    let (module, parse_diags) = crate::source_analysis::parse(tokens);
    assert!(parse_diags.is_empty(), "parse diagnostics: {parse_diags:?}");
    analyse(&module)
        .diagnostics
        .iter()
        .filter(|d| d.severity == Severity::Error)
        .map(|d| d.message.to_string())
        .collect()
}

#[test]
fn camel_and_underscore_spellings_collide() {
    let errs = errors("type MyType = Integer\ntype My_type = String\n");
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(
        errs[0].contains("`My_type`")
            && errs[0].contains("`my_type()`")
            && errs[0].contains("`MyType`"),
        "{errs:?}"
    );
}

#[test]
fn mangled_builtin_and_plain_name_collide() {
    let errs = errors("type Timeout = Integer\ntype BT__Timeout = String\n");
    assert_eq!(errs.len(), 1, "{errs:?}");
    assert!(
        errs[0].contains("`BT__Timeout`")
            && errs[0].contains("`bt__timeout()`")
            && errs[0].contains("`Timeout`"),
        "{errs:?}"
    );
}

#[test]
fn distinct_names_do_not_collide() {
    let errs = errors("type MyType = Integer\ntype Timeout = String\ntype Other = Integer\n");
    assert!(errs.is_empty(), "{errs:?}");
}
