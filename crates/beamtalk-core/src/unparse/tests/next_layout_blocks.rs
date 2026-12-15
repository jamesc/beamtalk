// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `next` layout, block arguments (BT-6307).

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

fn assert_stable(src: &str) {
    let pass1 = next(src);
    assert_eq!(next(&pass1), pass1, "not idempotent:\n{src}\n{pass1}");
}

#[test]
fn a_lone_block_argument_hugs_its_keyword() {
    let src = method(
        r#"xs do: [:x | Transcript show: "an item that is rather long to print out for the user right now: " ++ x printString ++ " and more text here and there and everywhere"]"#,
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    xs do: [:x |
      Transcript
        show: \"an item that is rather long to print out for the user right now: \"
          ++ x printString
          ++ \" and more text here and there and everywhere\"
    ]
"
    );
    // `current` puts the keyword on its own line.
    assert!(current(&src).contains("    xs\n      do: [:x |\n"));
}

#[test]
fn a_lone_block_argument_hugs_at_every_depth() {
    let src = "Object subclass: Foo

  run: xs =>
    xs do: [:a |
      a items do: [:b |
        b parts do: [:c |
          self handle: c in: b of: a with: \"a long enough string to need wrapping here at depth, with a good deal more text\"
        ]
      ]
    ]
";
    assert_eq!(
        next(src),
        "Object subclass: Foo

  run: xs =>
    xs do: [:a |
      a items do: [:b |
        b parts do: [:c |
          self
            handle: c
            in: b
            of: a
            with: \"a long enough string to need wrapping here at depth, with a good deal more text\"
        ]
      ]
    ]
"
    );
}

#[test]
fn a_lone_block_that_fits_stays_on_the_line() {
    for body in [
        "xs do: [:x | x foo]",
        "xs select: [:x | x > 3]",
        "x ifTrue: [self go]",
        "x ifTrue: []",
    ] {
        assert_eq!(next(&method(body)), current(&method(body)), "{body}");
    }
}

#[test]
fn a_paren_receiver_keeps_its_block_and_the_send_breaks_around_it() {
    let src = method(
        "(xs select: [:x | x > 3]) collect: [:x | x * 2 + self offset + self adjustment + self correction + 1000]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    (xs select: [:x | x > 3]) collect: [:x |
      x * 2 + self offset + self adjustment + self correction + 1000
    ]
"
    );
    // The receiver's own block is not broken because the rest of the line
    // follows it.
    let src = method(
        "(a isNotNil and: [b isNotNil and: [a value > b value]]) ifTrue: [self doSomethingWith: a and: b andAlso: aThirdThing andFinally: aFourthThingThatIsLong]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    (a isNotNil and: [b isNotNil and: [a value > b value]]) ifTrue: [
      self doSomethingWith: a and: b andAlso: aThirdThing andFinally: aFourthThingThatIsLong
    ]
"
    );
}

#[test]
fn a_receiver_part_that_does_not_fit_breaks_before_the_keyword() {
    let src = method(
        "self theRegistryOfAllTheThingsThatAreKnownToTheSystem allActiveEntriesInTheRegistry do: [:entry |\n      entry run\n      entry stop\n    ]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    self theRegistryOfAllTheThingsThatAreKnownToTheSystem allActiveEntriesInTheRegistry
      do: [:entry |
        entry run
        entry stop
      ]
"
    );
}

#[test]
fn several_blocks_break_with_each_keyword_on_its_own_line() {
    let src = method(
        "x > 3 ifTrue: [\n      self log: \"big\"\n      self bump\n    ] ifFalse: [#running]",
    );
    let out = next(&src);
    assert_eq!(
        out,
        "Object subclass: Foo

  run: x =>
    x > 3
      ifTrue: [
        self log: \"big\"
        self bump
      ]
      ifFalse: [#running]
"
    );
    // No `] ifFalse: [`: a closing bracket never shares a line with the
    // next keyword.
    assert!(!out.contains("] if"), "{out}");
    // `current` has that shape when only one block is short.
    let short = method(
        r#"x > 3 ifTrue: [#running] ifFalse: [self log: "something went quite wrong here, and then some more" level: #error]"#,
    );
    assert!(current(&short).contains("] ifFalse:"));
    assert!(!next(&short).contains("] if"), "{}", next(&short));
    // When it fits on one line it stays on one line.
    let fits = method("x > 3 ifTrue: [#running] ifFalse: [#stopped]");
    assert_eq!(next(&fits), current(&fits));
}

#[test]
fn a_block_of_one_token_is_never_broken() {
    // The send breaks first, at every width, and the block stays whole.
    for pad in [30, 50, 70, 90] {
        let key = "k".repeat(pad);
        let src = method(&format!(
            "self cache at: {key} ifAbsent: [0] ifPresent: [#found]"
        ));
        let out = next(&src);
        assert!(out.contains("[0]"), "{out}");
        assert!(out.contains("[#found]"), "{out}");
        assert!(!out.lines().any(|l| l.trim() == "0"), "{out}");
        assert_stable(&src);
    }
    let long_key = "k".repeat(86);
    assert_eq!(
        next(&method(&format!("self cache at: {long_key} ifAbsent: [0]"))),
        format!(
            "Object subclass: Foo

  run: x =>
    self cache
      at: {long_key}
      ifAbsent: [0]
"
        )
    );
}

#[test]
fn a_block_that_fits_on_its_keyword_line_is_not_broken() {
    let src = method(
        "self cache at: aVeryLongKeyNameForTheLookupThatKeepsGoing ifAbsent: [dictionaryWithLongName defaultValue valueForTheLookup]",
    );
    assert_eq!(
        next(&src),
        "Object subclass: Foo

  run: x =>
    self cache
      at: aVeryLongKeyNameForTheLookupThatKeepsGoing
      ifAbsent: [dictionaryWithLongName defaultValue valueForTheLookup]
"
    );
}

#[test]
fn a_block_with_comments_still_hugs_or_breaks_cleanly() {
    let src = "Object subclass: Foo\n\n  run: xs =>\n    xs do: [:x |\n      // note\n      x foo\n    ]\n";
    assert_eq!(next(src), src);
    assert_stable(src);
}

#[test]
fn deeply_nested_blocks_format_in_linear_time() {
    // Every level hugs its block argument. A layout that built each block
    // twice would take 2^depth here (BT-4531).
    let mut body = String::from("x foo: \"a long enough string to need wrapping here at depth\"");
    for _ in 0..24 {
        body = format!("xs do: [:a | {body}]");
    }
    let src = method(&body);
    let start = std::time::Instant::now();
    let out = next(&src);
    assert!(start.elapsed().as_secs() < 20, "took {:?}", start.elapsed());
    assert!(out.contains("do: [:a |"));
    assert_stable(&src);
}

#[test]
fn next_blocks_are_stable_and_keep_the_program() {
    for body in [
        "xs do: [:x | x foo]",
        "x ifTrue: [self a] ifFalse: [self b]",
        "xs inject: 0 into: [:acc :each | acc + (each value * each weight) + (each bonus * each multiplier) + each offset]",
        "(xs select: [:x | x > 3]) collect: [:x | x * 2 + self offset + self adjustment + self correction + 1000]",
    ] {
        assert_stable(&method(body));
    }
}
