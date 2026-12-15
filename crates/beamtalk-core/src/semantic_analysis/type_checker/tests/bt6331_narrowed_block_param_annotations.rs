// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6331: a block checked under a narrowing honours its own `:: T`
//! parameter annotations, exactly as an un-narrowed block does (BT-4102).

use super::common::*;

fn mentions(diags: &[Diagnostic], needle: &str) -> bool {
    diags.iter().any(|d| d.message.contains(needle))
}

const PT: &str = r"
typed Object subclass: Pt
  x -> Integer => 1
";

/// Control: without a narrowing, the annotation types the parameter.
#[test]
fn annotation_honoured_without_narrowing() {
    let diags = diags_with_expect(&format!(
        r"{PT}
typed Object subclass: H
  check: o :: Pt -> Block(Pt, Object) => [:p :: Pt | p nonexistent]
"
    ));
    assert!(mentions(&diags, "nonexistent"), "got: {diags:#?}");
}

/// The same block as the argument of an `and:` whose receiver narrows `o`
/// is checked under that narrowing and must still see `p :: Pt`.
#[test]
fn annotation_honoured_under_narrowing() {
    let diags = diags_with_expect(&format!(
        r"{PT}
typed Object subclass: H
  check: o :: Pt | Nil -> Object =>
    o notNil and: [:p :: Pt | p nonexistent]
"
    ));
    assert!(mentions(&diags, "nonexistent"), "got: {diags:#?}");
}
