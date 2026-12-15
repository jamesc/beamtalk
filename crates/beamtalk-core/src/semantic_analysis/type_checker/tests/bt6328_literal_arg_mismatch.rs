// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6328: the type checker is the one owner of argument type mismatches.
//! The literal-argument validators in `method_validators.rs` were removed; each
//! selector they covered must still be reported, once, by the type checker,
//! except `String includes:`, which takes any `Object` (ADR 0037).

use super::common::*;

/// Diagnostic messages for `expr` as the body of a method. The `reports!` rows
/// below come from the removed validators' selector lists.
fn mismatch_messages(expr: &str) -> Vec<String> {
    diags(&format!("Object subclass: Lit\n  run => {expr}\n"))
        .iter()
        .map(|d| d.message.to_string())
        .collect()
}

macro_rules! reports {
    ($name:ident, $expr:expr) => {
        #[test]
        fn $name() {
            let msgs = mismatch_messages($expr);
            assert_eq!(msgs.len(), 1, "{}: {msgs:#?}", $expr);
        }
    };
}

reports!(list_take_string, r#"#(1, 2, 3) take: "x""#);
reports!(list_drop_string, r#"#(1, 2, 3) drop: "x""#);
reports!(string_repeat_string, r#""hello" repeat: "z""#);
reports!(list_from_to_string, r#"#(1, 2, 3) from: "a" to: 2"#);
reports!(list_from_to_second, r#"#(1, 2, 3) from: 1 to: "b""#);
reports!(list_at_string, r#"#(1, 2, 3) at: "k""#);
reports!(
    array_at_put_string,
    r#"(Array withAll: #(1, 2, 3)) at: "k" put: 1"#
);
reports!(tuple_at_string, r#"{1, 2} at: "k""#);
reports!(string_at_symbol, r#""hello" at: #k"#);
reports!(string_starts_with_int, r#""hello" startsWith: 3"#);
reports!(string_ends_with_int, r#""hello" endsWith: 3"#);
reports!(string_split_on_int, r#""a,b" splitOn: 3"#);
reports!(string_index_of_int, r#""hello" indexOf: 3"#);

/// `String includes:` is `Collection>>includes:` (grapheme membership, ADR
/// 0037) with an `Object` parameter, so `"hello" includes: 3` is a valid send
/// that answers `false`. The removed validator still assumed the pre-ADR-0037
/// substring meaning; the type checker is right to stay silent.
#[test]
fn string_includes_any_object_is_not_a_mismatch() {
    assert!(mismatch_messages(r#""hello" includes: 3"#).is_empty());
    assert!(mismatch_messages(r#""hello" includes: "e""#).is_empty());
}
