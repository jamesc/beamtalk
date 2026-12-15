// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, keyword sends (BT-6306).

use super::common::*;

fn next(source: &str) -> String {
    format_source_with_layout(source, Layout::Next).expect("source formats")
}

fn current(source: &str) -> String {
    format_source_with_layout(source, Layout::Current).expect("source formats")
}

fn method(body: &str) -> String {
    format!("Object subclass: Foo\n\n  run: x =>\n    {body}\n")
}

const EMIT: &str = "self emit: x name: #start measurements: #{} metadata: #{}";
const WIDE_MAPS: &str = "self emit: x name: #start measurements: #{#alpha => 1, #beta => 2} metadata: #{#gamma => 3, #delta => 4} extra: 5";

#[test]
fn a_send_with_three_or_more_keywords_that_fits_stays_on_one_line() {
    let src = method(EMIT);
    assert_eq!(
        next(&src),
        method(EMIT).replace("run: x =>\n    ", "run: x => ")
    );
    // `current` always breaks 3+ keywords.
    assert!(current(&src).contains("self\n      emit: x\n"));
}

#[test]
fn a_send_with_three_or_more_keywords_breaks_one_keyword_per_line_when_it_does_not_fit() {
    assert_eq!(
        next(&method(WIDE_MAPS)),
        "Object subclass: Foo

  run: x =>
    self
      emit: x
      name: #start
      measurements: #{#alpha => 1, #beta => 2}
      metadata: #{#gamma => 3, #delta => 4}
      extra: 5
"
    );
}

#[test]
fn one_and_two_keyword_sends_break_one_keyword_per_line_when_they_do_not_fit() {
    let two = r#"self log: "a long message that goes on and on and on and on and on and on and on and on and on and on and on" level: #info"#;
    assert_eq!(
        next(&method(two)),
        "Object subclass: Foo

  run: x =>
    self
      log: \"a long message that goes on and on and on and on and on and on and on and on and on and on and on\"
      level: #info
"
    );
    // `current` leaves the 2-keyword send on one line, past the limit.
    assert!(current(&method(two)).lines().any(|l| l.len() > 100));

    let one = r#"self items at: "a long key that goes on and on and on and on and on and on and on and on and on and on and on and on and on""#;
    assert_eq!(
        next(&method(one)),
        "Object subclass: Foo

  run: x =>
    self items
      at: \"a long key that goes on and on and on and on and on and on and on and on and on and on and on and on and on\"
"
    );
}

#[test]
fn short_one_and_two_keyword_sends_are_unchanged() {
    for body in [
        "x at: 1",
        "x at: 1 put: 2",
        "x at: 1 ifAbsent: [nil]",
        "self assert: x equals: 3",
    ] {
        assert_eq!(next(&method(body)), current(&method(body)), "{body}");
    }
}

#[test]
fn a_nested_parenthesised_send_breaks_the_outer_send_first() {
    let src = method(
        r#"self assert: (Compression negotiate: (Dictionary new at: #accept put: "gzip, deflate"; yourself) options: #{}) equals: "deflate""#,
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    self
      assert: (Compression
        negotiate: (Dictionary new at: #accept put: \"gzip, deflate\"; yourself)
        options: #{})
      equals: \"deflate\"
"
    );
}

#[test]
fn a_send_decides_by_its_real_column_at_several_depths() {
    // 93 columns on its own: fits at indent 4 and 6 (inside one block), but
    // not at indent 8, two blocks deep.
    let body = r#"self log: "a long message that goes on and on and on and on and on an!" level: #info extra: 1"#;
    assert_eq!(body.len(), 93);
    let nested = |depth: usize| {
        let mut body = body.to_string();
        for _ in 0..depth {
            body = format!("[:a | {body}]");
        }
        next(&method(&body))
    };
    assert!(nested(0).contains(body), "{}", nested(0));
    assert!(nested(1).contains(body), "{}", nested(1));
    let two = nested(2);
    assert!(!two.contains(body), "{two}");
    assert!(two.contains("          log: \"a long message"), "{two}");
    assert!(two.lines().all(|l| l.len() <= 100), "{two}");
}

#[test]
fn a_pipeline_stage_breaks_its_keywords_under_the_first() {
    let src = method(
        r#"x foo |> bar: 1 baz: "a long message that goes on and on and on and on and on and on and on and on and on and on and on" qux: 3"#,
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    x foo
      |> bar: 1
         baz: \"a long message that goes on and on and on and on and on and on and on and on and on and on and on\"
         qux: 3
"
    );
}

#[test]
fn an_argument_that_holds_a_newline_still_breaks_every_keyword() {
    let src = "Object subclass: Foo\n\n  run: a =>\n    a at: 1 ifAbsent: [\n      self log\n      0\n    ]\n";
    assert_eq!(next(src), current(src));
}

#[test]
fn next_sends_are_stable_and_keep_the_program() {
    let mut sources = vec![method(EMIT), method(WIDE_MAPS)];
    for depth in 0..5 {
        let mut body = WIDE_MAPS.to_string();
        for _ in 0..depth {
            body = format!("[:a | {body}]");
        }
        sources.push(method(&body));
    }
    for src in sources {
        let pass1 = next(&src);
        assert_eq!(next(&pass1), pass1, "not idempotent:\n{src}\n{pass1}");
    }
}
