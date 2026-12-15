// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6331: a method with its own type parameter, sent to a union receiver,
//! infers that parameter from the arguments exactly as it does on a single
//! receiver.

use super::common::*;

const BOXES: &str = r"
typed Object subclass: BoxA
  sealed pick: aBlock :: Block(R) -> R => aBlock value
typed Object subclass: BoxB
  sealed pick: aBlock :: Block(R) -> R => aBlock value
";

fn mismatch_text(diags: &[Diagnostic]) -> Vec<String> {
    diags
        .iter()
        .filter(|d| d.message.contains("Type mismatch"))
        .map(|d| d.message.to_string())
        .collect()
}

/// Control: on one member `R` binds to `Integer`, so the `:: String` local
/// mismatches.
#[test]
fn single_receiver_binds_method_local_param() {
    let diags = diags_with_expect(&format!(
        r"{BOXES}
typed Object subclass: Use
  run: x :: BoxA -> String =>
    s :: String := x pick: [1]
    s
"
    ));
    assert_eq!(mismatch_text(&diags).len(), 1, "got: {diags:#?}");
}

/// The same send on `BoxA | BoxB` yields the same result type, so the same
/// mismatch is reported (it was `Dynamic` and so silent).
#[test]
fn union_receiver_binds_method_local_param_like_single() {
    let single = diags_with_expect(&format!(
        r"{BOXES}
typed Object subclass: Use
  run: x :: BoxA -> String =>
    s :: String := x pick: [1]
    s
"
    ));
    let union = diags_with_expect(&format!(
        r"{BOXES}
typed Object subclass: Use
  run: x :: BoxA | BoxB -> String =>
    s :: String := x pick: [1]
    s
"
    ));
    assert_eq!(
        mismatch_text(&union),
        mismatch_text(&single),
        "union: {union:#?}\nsingle: {single:#?}"
    );
    assert_eq!(mismatch_text(&union).len(), 1, "got: {union:#?}");
}
