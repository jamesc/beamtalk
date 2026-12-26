// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-7153: a block at the prompt closes over the part of the bindings map that
//! it names, not over the whole map.
//!
//! A stored block that kept the whole map kept every block stored before it, and
//! copying the map between processes doubled the session with each block.
//!
//! **Invariant**: every name a stored block's code looks up in the bindings map
//! is in the part it closes over. A name left out would read as undefined.
//!
//! The answers and the size are checked by
//! `tests/repl-protocol/cases/stored_block_captures.btscript`.

use super::ensure_relay_corpus::compile_repl;
use crate::core_erlang::fault::{self, Fault};
use std::collections::BTreeSet;

/// Bodies that read `x` (some also `y`), one per kind of place a name can stand in.
const BODIES: &[&str] = &[
    "x",
    "(x)",
    "x + y",
    "y foo: x",
    "y foo; bar: x",
    "#[1, x]",
    "#(1, x)",
    "#(1 | x)",
    "{1, x}",
    "#{#k => x}",
    "\"a{x}b\"",
    "<<x:8>>",
    "<<1:x>>",
    "[x]",
    "[:x1 | [:x2 | x + x1 + x2]]",
    "z := x. z + 1",
    "#[a, b] := x. a + b",
    "#(1, 2) do: [:e | z := e + x]. 1",
    "#(1, 2) collect: [:e | e + x]",
    "z := 0. [z < x] whileTrue: [z := z + 1]. z",
    "z := 0. 1 to: x do: [:e | z := z + e]. z",
    "z := 0. x timesRepeat: [z := z + y]. z",
    "x ifTrue: [y] ifFalse: [2]",
    "z := 0. y ifTrue: [z := x]. z",
    "y ifNil: [x]",
    "y and: [x]",
    "[y foo] on: Error do: [:e | x]",
    "[y foo] ensure: [x foo]",
    "1 match: [w when: [w > x] -> y; _ -> 2]",
    "y match: [<<a:x/binary, _/binary>> -> a; _ -> 2]",
    "y match: [1 -> x; _ -> 2]",
    "^x",
];

/// The atoms of the first `maps:with` list of `code`: what the outer block keeps.
fn kept(code: &str) -> Option<BTreeSet<String>> {
    let (_, rest) = code.split_once("call 'maps':'with'([")?;
    let (names, _) = rest.split_once(']')?;
    Some(
        names
            .split(", ")
            .filter(|name| !name.is_empty())
            .map(|name| name.trim_matches('\'').to_string())
            .collect(),
    )
}

/// The names `code` looks up in a bindings map and falls back to the workspace for.
fn looked_up(code: &str) -> BTreeSet<String> {
    code.split("call 'maps':'find'('")
        .skip(1)
        .filter_map(|rest| rest.split_once('\''))
        .map(|(name, _)| name.to_string())
        .collect()
}

#[test]
fn a_stored_block_keeps_every_name_it_looks_up() {
    for body in BODIES {
        let code =
            compile_repl(&format!("f := [{body}]")).unwrap_or_else(|e| panic!("{body}: {e}"));
        let kept = kept(&code).unwrap_or_else(|| panic!("{body}: keeps the whole map\n{code}"));
        assert!(kept.contains("x"), "{body}: keeps {kept:?}\n{code}");
        let missing: Vec<_> = looked_up(&code)
            .into_iter()
            .filter(|name| name != "f" && !kept.contains(name))
            .collect();
        assert!(missing.is_empty(), "{body}: {missing:?} not kept\n{code}");
    }
}

#[test]
fn before_the_fix_a_stored_block_kept_the_whole_map() {
    for body in BODIES {
        let code = fault::with(Fault::ReplBlockKeepsAllBindings, || {
            compile_repl(&format!("f := [{body}]"))
        });
        let code = code.unwrap_or_else(|e| panic!("{body}: {e}"));
        assert_eq!(kept(&code), None, "{body}\n{code}");
    }
}

/// A loop or fold in a block reads the map even when it only touches the block's
/// own variables, so a block that reads nothing of the session gets an empty map.
#[test]
fn a_block_that_reads_no_binding_keeps_none() {
    for input in [
        "f := [1 + 2]",
        "f := [:x | x + 1]",
        "f := [:n | [n < 5] whileTrue: [n := n + 1]. n]",
        "f := [:n | #(1, 2) do: [:e | n := n + 1]. n]",
        "f := [:n | #(1, 2) inject: 0 into: [:a :b | n := a. a]]",
        "f := [:n | true ifTrue: [n := 1]. n]",
    ] {
        let code = compile_repl(input).unwrap_or_else(|e| panic!("{input}: {e}"));
        let kept = kept(&code).unwrap_or_else(|| panic!("{input}: keeps the whole map\n{code}"));
        let session: Vec<_> = kept
            .iter()
            .filter(|name| !["e", "a", "b"].contains(&name.as_str()))
            .collect();
        assert!(session.is_empty(), "{input}: keeps {session:?}\n{code}");
    }
}

/// A block whose `^` ends the input runs in place and hands on every binding.
#[test]
fn a_block_that_ends_the_input_keeps_the_whole_map() {
    let input = "#(1) do: [:e | e > 0 ifTrue: [^x]]. 2";
    let code = compile_repl(input).unwrap_or_else(|e| panic!("{input}: {e}"));
    assert_eq!(kept(&code), None, "{input}\n{code}");
}
