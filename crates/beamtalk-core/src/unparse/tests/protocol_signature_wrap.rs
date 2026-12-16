// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A protocol method signature wraps like a method header (BT-6372).
//!
//! One that fits stays on one line; one over the limit puts each keyword part
//! on its own line, indented two levels (BT-6374), with the return type after the last
//! part.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

const WIDE: &str = "Protocol define: Wide\n  short -> Integer\n  /// Send part of a file.\n  class sendfile: socket :: Object filename: filename :: String offset: offset :: Integer length: length :: Integer -> Result(Integer, Object)\n";

const WRAPPED: &str = "Protocol define: Wide\n  short -> Integer\n  /// Send part of a file.\n  class sendfile: socket :: Object\n      filename: filename :: String\n      offset: offset :: Integer\n      length: length :: Integer -> Result(Integer, Object)\n";

#[test]
fn a_signature_over_the_limit_wraps_one_keyword_part_per_line() {
    assert_eq!(formatted(WIDE), WRAPPED);
}

#[test]
fn a_signature_that_fits_stays_on_one_line() {
    let source = "Protocol define: Narrow\n  recv: ms :: Integer -> Result(Binary, Object)\n  + other :: Number -> Number\n  close -> Nil\n  class send: socket :: Object data: data :: Object -> Result(Nil, Object)\n";
    assert_eq!(formatted(source), source);
}

#[test]
fn a_signature_exactly_at_the_limit_does_not_wrap() {
    // `  class f: a :: Object g: b :: <padding> -> Nil`, 100 columns.
    let head = "  class f: a :: Object g: b :: ";
    let tail = " -> Nil";
    let ty = "T".repeat(100 - head.len() - tail.len());
    let line = format!("{head}{ty}{tail}");
    assert_eq!(line.len(), 100);
    let source = format!("Protocol define: Edge\n{line}\n");
    assert_eq!(formatted(&source), source);
    let over = format!("Protocol define: Edge\n{head}T{ty}{tail}\n");
    assert!(
        formatted(&over).contains("\n      g: b :: T"),
        "one column over wraps: {}",
        formatted(&over)
    );
}

#[test]
fn a_wrapped_signature_is_stable_and_parses_to_the_same_program() {
    let once = formatted(WIDE);
    assert_eq!(formatted(&once), once, "a second pass changes nothing");
    assert_eq!(
        ast_fingerprint(&parse_source(WIDE)),
        ast_fingerprint(&parse_source(&once)),
        "the wrapped text is the same program"
    );
    // A hand-wrapped signature that would fit is joined again.
    let narrow = "Protocol define: Joined\n  class send: socket :: Object\n    data: data :: Object -> Nil\n";
    assert_eq!(
        formatted(narrow),
        "Protocol define: Joined\n  class send: socket :: Object data: data :: Object -> Nil\n"
    );
}
