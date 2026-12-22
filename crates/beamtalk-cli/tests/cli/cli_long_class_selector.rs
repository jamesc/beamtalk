// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Class-side selectors around the atom limit (BT-6797).
//!
//! An atom holds 255 bytes, and a class method's function name is `class_` and
//! the selector. So from 250 bytes on the function name is hashed, and from 256
//! on the selector is too. The sources are generated: no `.bt` file of the
//! repository may have a line this long.

use std::fmt::Write as _;

use predicates::str::contains;

use crate::cli_common;

const HEADER: &str = "// Copyright 2026 James Casey\n// SPDX-License-Identifier: Apache-2.0\n\n";

/// `prefix`, padded to `len` bytes.
fn name(prefix: &str, len: usize) -> String {
    format!("{prefix}{}", "x".repeat(len - prefix.len()))
}

/// Runs, in a package of its own, a test class that sends class-side selectors
/// of `len` bytes to a class literal, through a variable and with `perform:`: a
/// hand-written method and a generated keyword constructor, each own, inherited
/// and overridden.
fn assert_class_selectors_of_length_work(len: usize) {
    let (own, over, missing) = (name("own", len), name("over", len), name("miss", len));
    // Five fields, so that no instance-side selector is long.
    let mut fields: Vec<String> = ["a", "b", "c", "d"].map(|f| name(f, 49)).to_vec();
    fields.push(name("e", len - 4 * 50 - 1));
    let constructor: String = fields.iter().map(|f| format!("{f}:")).collect();
    assert_eq!(constructor.len(), len);
    let keywords = |value: &str| -> String {
        let parts: Vec<String> = fields.iter().map(|f| format!("{f}: {value}")).collect();
        parts.join(" ")
    };
    let declarations: String = fields.iter().fold(String::new(), |mut acc, f| {
        writeln!(acc, "  field: {f} :: Integer = 0").unwrap();
        acc
    });
    let parameters: Vec<String> = fields
        .iter()
        .map(|f| format!("{f}: _{}", &f[..1]))
        .collect();
    let parameters = parameters.join(" ");

    // `perform:` and reflection need the selector as a Symbol, which stops at 255.
    let is_symbol = len <= 255;
    let mut checks: Vec<String> = Vec::new();
    for (class, variable, selector, expected) in [
        ("Base", "base", &own, "#base"),
        ("Kid", "kid", &own, "#base"),
        ("Kid", "kid", &over, "#kid"),
        ("Base", "base", &over, "#base"),
    ] {
        checks.push(format!(
            "self assert: ({class} {selector}) equals: {expected}"
        ));
        checks.push(format!(
            "self assert: ({variable} {selector}) equals: {expected}"
        ));
        if is_symbol {
            checks.push(format!(
                "self assert: ({variable} perform: #{selector}) equals: {expected}"
            ));
        }
    }
    let send = keywords("7");
    for (class, variable, answer, expected) in [
        ("Ctor", "ctor", " class", "Ctor"),
        ("CtorHeir", "ctorHeir", " class", "CtorHeir"),
        ("CtorKid", "ctorKid", "", "#kid"),
    ] {
        checks.push(format!(
            "self assert: ({class} {send}){answer} equals: {expected}"
        ));
        checks.push(format!(
            "self assert: ({variable} {send}){answer} equals: {expected}"
        ));
        if is_symbol {
            checks.push(format!(
                "self assert: ({variable} perform: #{constructor} \
                 withArguments: #(7, 7, 7, 7, 7)){answer} equals: {expected}"
            ));
        }
    }
    if is_symbol {
        checks.push(format!(
            "self assert: (Base class localClassMethods includes: #{own})"
        ));
        checks.push(format!(
            "self assert: (Ctor class localClassMethods includes: #{constructor})"
        ));
        checks.push(format!("self assert: (Kid respondsTo: #{own})"));
        // A miss names the selector, not its hash.
        checks.push(format!(
            "e1 := [base {missing}] on: Error do: [:e | e message]"
        ));
        checks.push(format!(
            "self assert: (e1 includesSubstring: \"{missing}\")"
        ));
        checks.push("@expect dnu".to_string());
        checks.push(format!(
            "e2 := [Base {missing}] on: Error do: [:e | e message]"
        ));
        checks.push(format!(
            "self assert: (e2 includesSubstring: \"{missing}\")"
        ));
    }
    let variables = [
        ("base", "Base"),
        ("kid", "Kid"),
        ("ctor", "Ctor"),
        ("ctorHeir", "CtorHeir"),
        ("ctorKid", "CtorKid"),
    ]
    .map(|(variable, class)| format!("{variable} :: Dynamic := {class}"));
    let body = [variables.as_slice(), checks.as_slice()]
        .concat()
        .join("\n    ");

    let project = cli_common::fixture_project();
    for (path, source) in [
        (
            "src/Base.bt",
            format!("Object subclass: Base\n\n  class {own} => #base\n\n  class {over} => #base\n"),
        ),
        (
            "src/Kid.bt",
            format!("Base subclass: Kid\n\n  class {over} => #kid\n"),
        ),
        (
            "src/Ctor.bt",
            format!("Value subclass: Ctor\n{declarations}"),
        ),
        (
            "src/CtorHeir.bt",
            "Ctor subclass: CtorHeir\n\n  class other => 1\n".to_string(),
        ),
        (
            "src/CtorKid.bt",
            format!("Ctor subclass: CtorKid\n\n  class {parameters} => #kid\n"),
        ),
        (
            "test/LongTest.bt",
            format!("TestCase subclass: LongTest\n\n  testSends =>\n    {body}\n"),
        ),
    ] {
        std::fs::write(project.path().join(path), format!("{HEADER}{source}")).unwrap();
    }

    cli_common::beamtalk()
        .current_dir(project.path())
        .args(["test", "--quiet"])
        .assert()
        .success()
        .stdout(contains("0 failed"))
        .stdout(contains("2 passed"));
}

#[test]
fn selectors_of_249_bytes() {
    assert_class_selectors_of_length_work(249);
}

#[test]
fn selectors_of_250_bytes() {
    assert_class_selectors_of_length_work(250);
}

#[test]
fn selectors_of_255_bytes() {
    assert_class_selectors_of_length_work(255);
}

#[test]
fn selectors_of_256_bytes() {
    assert_class_selectors_of_length_work(256);
}
