// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-6375 rule 3, refined: a one-keyword send keeps its keyword beside the
//! receiver only when the first line of that layout fits. When it overflows
//! because the argument can break inside itself, the keyword goes under the
//! receiver instead. Found by the package fmt pass over buccaneer.

use super::super::round_trip::ast_fingerprint;
use super::common::*;

fn formatted(source: &str) -> String {
    format_source(source).expect("source formats")
}

fn assert_round_trips(source: &str) {
    let once = formatted(source);
    assert_eq!(formatted(&once), once, "second pass changed it");
    assert_eq!(
        ast_fingerprint(&parse_source(source)),
        ast_fingerprint(&parse_source(&once)),
        "a different program:\n{once}"
    );
}

fn assert_fits(out: &str) {
    for line in out.lines() {
        assert!(
            line.chars().count() <= 100,
            "over 100 columns: {line}\n{out}"
        );
    }
}

/// buccaneer `src/http2/http2connection.bt:266` (124 columns on the first line).
const PAREN_RECEIVER: &str = "Object subclass: Foo\n\n  withStreamOpened: sid =>\n    send := self remoteSettings initialWindowSize\n    ((self withStreamSendWindows: (self streamSendWindows at: sid put: send)) withStreamRecvWindows: (self streamRecvWindows at: sid put: (self localSettings initialWindowSize)))\n";

/// buccaneer `test/http2/http2protocol_test.bt:77` (102 columns on the first line).
const SEND_RECEIVER: &str = "Object subclass: Foo\n\n  m =>\n    bytes := (H2Frame serialize: (H2Settings new withAck: false) maxFrameSize: 16384) concat: (H2Frame serialize: (H2Ping new withPayload: (Binary fromBytes: #(1, 2, 3, 4, 5, 6, 7, 8))) maxFrameSize: 16384)\n";

#[test]
fn a_paren_receiver_gives_its_keyword_a_line_when_the_first_line_overflows() {
    let out = formatted(PAREN_RECEIVER);
    assert_fits(&out);
    assert!(
        out.contains("\n      withStreamRecvWindows: (self streamRecvWindows"),
        "{out}"
    );
    assert_round_trips(PAREN_RECEIVER);
}

#[test]
fn a_send_receiver_gives_its_keyword_a_line_when_the_first_line_overflows() {
    let out = formatted(SEND_RECEIVER);
    assert_fits(&out);
    assert!(out.contains("\n      concat: (H2Frame"), "{out}");
    assert_round_trips(SEND_RECEIVER);
}

#[test]
fn an_argument_that_cannot_break_still_stays_beside_the_receiver() {
    // Breaking before the keyword would not help: the string is one token.
    let long = "x".repeat(110);
    let src = format!("Object subclass: Foo\n\n  m =>\n    self error: \"{long}\"\n");
    let out = formatted(&src);
    assert!(
        out.contains(&format!("\n    self error: \"{long}\"\n")),
        "{out}"
    );
}

#[test]
fn a_keyword_whose_first_line_fits_beside_the_receiver_stays_there() {
    // The argument breaks inside itself and the first line fits: unchanged.
    let src = "Object subclass: Foo\n\n  m =>\n    acc add: #{#class => aClass, #selector => methodSel, #line => line, #announcementClass => cls, #more => stuff}\n";
    let out = formatted(src);
    assert!(out.contains("\n    acc add: #{\n"), "{out}");
}

/// BT-4531: a one-keyword send offers five layouts of its argument; sharing
/// the argument keeps nested sends linear instead of 5^depth.
#[test]
fn nested_one_keyword_sends_format_in_linear_time() {
    let mut body = String::from("x foo: \"a long enough string to need wrapping here at depth\"");
    for _ in 0..16 {
        body = format!("(self wrap: {body})");
    }
    let src = format!("Object subclass: Foo\n\n  m =>\n    {body}\n");
    let start = std::time::Instant::now();
    let out = formatted(&src);
    assert!(start.elapsed().as_secs() < 20, "took {:?}", start.elapsed());
    assert_eq!(formatted(&out), out, "second pass changed it");
}
