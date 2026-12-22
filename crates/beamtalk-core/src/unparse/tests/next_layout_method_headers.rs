// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, method headers (BT-6288).

use super::common::*;

fn next(source: &str) -> String {
    format_source(source).expect("source formats")
}

/// `fetch: aKey from: aSource timeout: <padding> =>`, exactly `len` columns.
fn header_of_len(len: usize) -> String {
    let fixed = "fetch: aKey from: aSource timeout: t =>".len();
    format!(
        "fetch: aKey from: aSource timeout: t{} =>",
        "x".repeat(len - fixed)
    )
}

fn in_class(header: &str, body: &str) -> String {
    format!("Object subclass: Foo\n\n  {header}\n    {body}\n")
}

/// 99 columns: over the limit at indent 2 (101).
const LONG_HEADER_TAIL: &str = "fetch: aKey from: aSource timeout: aTimeout retries: aCount onFailure: aHandler logging: aLogger =>";

#[test]
fn a_header_that_fits_stays_on_one_line_up_to_the_limit() {
    // The header sits at indent 2, so 98 columns of header fill the 100-column line.
    let src = in_class(&header_of_len(98), "aSource at: aKey");
    assert_eq!(next(&src), src);
}

#[test]
fn a_header_one_column_too_wide_wraps_one_keyword_per_line() {
    let src = in_class(&header_of_len(99), "aSource at: aKey");
    assert_eq!(
        next(&src),
        format!(
            "Object subclass: Foo

  fetch: aKey
      from: aSource
      timeout: tx{} =>
    aSource at: aKey
",
            "x".repeat(98 - "fetch: aKey from: aSource timeout: t =>".len())
        )
    );
}

#[test]
fn a_header_that_fits_keeps_its_line_when_only_the_body_does_not_fit() {
    let src = in_class(
        "fetch: aKey from: aSource =>",
        "aSource at: aKey ifAbsent: [self fallbackFor: aKey source: aSource using: aSource defaults withTail: aSource moreDefaults]",
    );
    let out = next(&src);
    assert!(
        out.contains("\n  fetch: aKey from: aSource =>\n    aSource\n"),
        "{out}"
    );
}

#[test]
fn a_wrapped_header_ends_in_the_arrow_and_indents_two_levels() {
    let src = in_class(LONG_HEADER_TAIL, "aSource at: aKey");
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  fetch: aKey
      from: aSource
      timeout: aTimeout
      retries: aCount
      onFailure: aHandler
      logging: aLogger =>
    aSource at: aKey
"
    );
}

#[test]
fn wrapped_headers_keep_their_prefixes_and_suffixes() {
    for prefix in ["class ", "sealed ", "internal ", "class sealed "] {
        let src = in_class(&format!("{prefix}{LONG_HEADER_TAIL}"), "aSource at: aKey");
        let expected = format!(
            "Object subclass: Foo

  {prefix}fetch: aKey
      from: aSource
      timeout: aTimeout
      retries: aCount
      onFailure: aHandler
      logging: aLogger =>
    aSource at: aKey
"
        );
        assert_eq!(next(&src), expected, "prefix {prefix:?}");
        assert_eq!(next(&next(&src)), expected, "prefix {prefix:?} not stable");
    }
}

#[test]
fn a_wrapped_header_keeps_types_unchecked_markers_and_a_long_return_type() {
    let src = in_class(
        "fetch: aKey :: String from: aSource :: Dictionary timeout: aTimeout :: Integer -> Result(Dictionary, String) @unchecked(aTimeout) =>",
        "aSource at: aKey",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  fetch: aKey :: String
      from: aSource :: Dictionary
      timeout: aTimeout :: Integer -> Result(Dictionary, String) @unchecked(aTimeout) =>
    aSource at: aKey
"
    );
    let src = in_class(
        "fetch: aKey :: String from: aSource :: Dictionary -> Result(Dictionary, String) | Nil @unchecked(aKey) @unchecked(aSource) =>",
        "aSource at: aKey",
    );
    // The last part, its return type and the markers do not fit a line, so the
    // return type takes one of its own (BT-6668).
    let out = next(&src);
    assert!(
        out.contains("  fetch: aKey :: String\n      from: aSource :: Dictionary\n      -> Result(Dictionary, String) | Nil @unchecked(aKey) @unchecked(aSource) =>\n"),
        "{out}"
    );
}

#[test]
fn a_wrapped_header_in_front_of_a_multi_statement_body() {
    let src = in_class(LONG_HEADER_TAIL, "aSource at: aKey\n    aHandler value");
    let out = next(&src);
    assert!(
        out.ends_with("logging: aLogger =>\n    aSource at: aKey\n    aHandler value\n"),
        "{out}"
    );
}

#[test]
fn a_standalone_method_header_measures_from_column_0() {
    // `Foo >> ` is part of the line; there is no class indent.
    let standalone = |len: usize| {
        let base = "Foo >> fetch: aKey from: aSource timeout: t retries: r =>".len();
        format!(
            "Foo >> fetch: aKey from: aSource timeout: t{} retries: r =>\n  aSource at: aKey\n",
            "t".repeat(len - base)
        )
    };
    let fits = standalone(100);
    assert_eq!(fits.lines().next().map(str::len), Some(100));
    assert_eq!(next(&fits), fits);

    let wide = standalone(101);
    assert_eq!(wide.lines().next().map(str::len), Some(101));
    assert_eq!(
        next(&wide),
        format!(
            "Foo >> fetch: aKey
    from: aSource
    timeout: t{}
    retries: r =>
  aSource at: aKey
",
            "t".repeat(101 - "Foo >> fetch: aKey from: aSource timeout: t retries: r =>".len())
        )
    );
}

#[test]
fn headers_with_nothing_to_break_stay_on_one_line() {
    // Longer than the line, and still one line each: there is no keyword part,
    // return type or type argument to break at.
    let binary = "+ anotherVeryLongParameterNameThatKeepsGoingAndGoingAndGoing :: SomeVeryLongTypeNameThatKeepsGoingTooAndTooAndTooAndToo =>";
    let unary = "aVeryLongUnarySelectorNameThatGoesOnAndOnAndOnAndOnAndOnAndOnAndOnAndOnAndOnAndOnAndOnAndOnForever =>";
    for header in [binary, unary] {
        assert!(header.len() > 100);
        let src = in_class(header, "self");
        assert!(
            next(&src).contains(&format!("\n  {header}\n")),
            "{}",
            next(&src)
        );
        assert_eq!(next(&next(&src)), next(&src));
    }
}

#[test]
fn a_wrapped_header_parses_to_the_same_program_as_the_one_line_header() {
    use super::super::round_trip::ast_fingerprint;
    let one_line = in_class(LONG_HEADER_TAIL, "aSource at: aKey");
    let wrapped = next(&one_line);
    assert_ne!(wrapped, one_line);
    assert_eq!(
        ast_fingerprint(&parse_source(&one_line)),
        ast_fingerprint(&parse_source(&wrapped)),
    );
}

#[test]
fn the_display_signature_stays_on_one_line_under_next() {
    let module = parse_source(&in_class(LONG_HEADER_TAIL, "aSource at: aKey"));
    let method = &module.classes[0].methods[0];
    let shown = unparse_method_display_signature(method);
    assert_eq!(
        shown,
        "fetch: aKey from: aSource timeout: aTimeout retries: aCount onFailure: aHandler logging: aLogger"
    );
}

/// BT-6374: the later keyword parts of a wrapped header sit one level deeper
/// than the body, so the header and the body read as separate.
#[test]
fn wrapped_continuation_lines_sit_two_levels_under_the_method() {
    let class_side = in_class(&format!("class {LONG_HEADER_TAIL}"), "aSource at: aKey");
    let out = next(&class_side);
    assert!(
        out.contains("\n  class fetch: aKey\n      from: aSource\n"),
        "{out}"
    );
    assert!(
        out.ends_with("      logging: aLogger =>\n    aSource at: aKey\n"),
        "{out}"
    );
    // A header that fits is unchanged.
    let short = in_class("fetch: aKey from: aSource =>", "aSource at: aKey");
    assert_eq!(
        next(&short),
        "Object subclass: Foo\n\n  fetch: aKey from: aSource => aSource at: aKey\n"
    );
}

#[test]
fn a_wrapped_header_parses_to_the_same_program_and_is_stable() {
    use super::super::round_trip::ast_fingerprint;
    for prefix in ["", "class ", "sealed "] {
        let src = in_class(&format!("{prefix}{LONG_HEADER_TAIL}"), "aSource at: aKey");
        let once = next(&src);
        assert_eq!(
            next(&once),
            once,
            "prefix {prefix:?}: second pass changed it"
        );
        assert_eq!(
            ast_fingerprint(&parse_source(&src)),
            ast_fingerprint(&parse_source(&once)),
            "prefix {prefix:?}: wrapped text is a different program"
        );
    }
}
