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

/// The class-side selectors of one length.
struct Selectors {
    own: String,
    over: String,
    missing: String,
    /// The fields of the class whose generated constructor is [`Self::constructor`].
    fields: Vec<String>,
    constructor: String,
    /// Whether the selectors can be written as a Symbol, which stops at 255 bytes.
    are_symbols: bool,
}

impl Selectors {
    fn of_length(len: usize) -> Self {
        // Five fields, so that no instance-side selector is long.
        let mut fields: Vec<String> = ["a", "b", "c", "d"].map(|f| name(f, 49)).to_vec();
        fields.push(name("e", len - 4 * 50 - 1));
        let constructor = fields.join(":") + ":";
        assert_eq!(constructor.len(), len);
        Self {
            own: name("own", len),
            over: name("over", len),
            missing: name("miss", len),
            fields,
            constructor,
            are_symbols: len <= 255,
        }
    }

    /// `a…: <part> b…: <part> …`, the constructor's keywords with one part each.
    fn keywords(&self, part: impl Fn(&str) -> String) -> String {
        let parts: Vec<String> = self
            .fields
            .iter()
            .map(|f| format!("{f}: {}", part(f)))
            .collect();
        parts.join(" ")
    }

    /// The classes: a hand-written method and a generated keyword constructor,
    /// each own, inherited and overridden.
    fn sources(&self) -> Vec<(&'static str, String)> {
        let Self { own, over, .. } = self;
        let declarations = self.fields.iter().fold(String::new(), |mut acc, f| {
            writeln!(acc, "  field: {f} :: Integer = 0").unwrap();
            acc
        });
        let parameters = self.keywords(|f| format!("_{}", &f[..1]));
        vec![
            (
                "src/Base.bt",
                format!(
                    "Object subclass: Base\n\n  class {own} => #base\n\n  class {over} => #base\n"
                ),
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
        ]
    }

    /// Each send, to a class literal, through a variable and with `perform:`.
    fn send_checks(&self) -> Vec<String> {
        let Self {
            own,
            over,
            constructor,
            ..
        } = self;
        let build = self.keywords(|_| "7".to_string());
        let build_args = format!("{constructor} withArguments: #(7, 7, 7, 7, 7)");
        let mut checks = Vec::new();
        for (class, send, perform, answer, expected) in [
            ("Base", own, own, "", "#base"),
            ("Kid", own, own, "", "#base"),
            ("Kid", over, over, "", "#kid"),
            ("Base", over, over, "", "#base"),
            ("Ctor", &build, &build_args, " class", "Ctor"),
            ("CtorHeir", &build, &build_args, " class", "CtorHeir"),
            ("CtorKid", &build, &build_args, "", "#kid"),
        ] {
            let variable = format!("a{class}");
            for receiver in [class, &variable] {
                checks.push(format!(
                    "self assert: ({receiver} {send}){answer} equals: {expected}"
                ));
            }
            if self.are_symbols {
                checks.push(format!(
                    "self assert: ({variable} perform: #{perform}){answer} equals: {expected}"
                ));
            }
        }
        checks
    }

    /// Reflection answers the selector, and a miss names it, not its hash.
    fn reflection_checks(&self) -> Vec<String> {
        let Self {
            own,
            missing,
            constructor,
            ..
        } = self;
        vec![
            format!("self assert: (Base class localClassMethods includes: #{own})"),
            format!("self assert: (Ctor class localClassMethods includes: #{constructor})"),
            format!("self assert: (Kid respondsTo: #{own})"),
            format!("e1 := [aBase {missing}] on: Error do: [:e | e message]"),
            format!("self assert: (e1 includesSubstring: \"{missing}\")"),
            "@expect dnu".to_string(),
            format!("e2 := [Base {missing}] on: Error do: [:e | e message]"),
            format!("self assert: (e2 includesSubstring: \"{missing}\")"),
        ]
    }
}

/// Runs a test class with the checks for `len` in a package of its own.
fn assert_class_selectors_of_length_work(len: usize) {
    let selectors = Selectors::of_length(len);
    let mut body: Vec<String> = ["Base", "Kid", "Ctor", "CtorHeir", "CtorKid"]
        .map(|class| format!("a{class} :: Dynamic := {class}"))
        .to_vec();
    body.extend(selectors.send_checks());
    if selectors.are_symbols {
        body.extend(selectors.reflection_checks());
    }
    let mut sources = selectors.sources();
    sources.push((
        "test/LongTest.bt",
        format!(
            "TestCase subclass: LongTest\n\n  testSends =>\n    {}\n",
            body.join("\n    ")
        ),
    ));

    let project = cli_common::fixture_project();
    for (path, source) in sources {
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
