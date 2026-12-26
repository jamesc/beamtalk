// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `JUnit` XML for a `BUnit` run (`beamtalk test --junit PATH`, BT-6080).
//!
//! One `testsuite` per test class and one `testcase` per test with its time, the
//! shape `scripts/ci/nextest_slowest.py` reads for the Rust and `EUnit` runs, so
//! CI summarises the slowest `BUnit` tests with the same tool and the same
//! format.
//!
//! **DDD Context:** CLI / Test System

use super::execution::BunitResult;
use std::collections::BTreeMap;
use std::fmt::Write as _;

/// Render the run as `JUnit` XML. Classes are sorted so the file is stable.
pub(super) fn render(result: &BunitResult) -> String {
    let mut by_class: BTreeMap<&str, Vec<&super::execution::TestResultDetail>> = BTreeMap::new();
    for test in &result.tests {
        by_class
            .entry(test.class.as_deref().unwrap_or(&test.name))
            .or_default()
            .push(test);
    }
    let mut out = String::from("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<testsuites>\n");
    for (class, tests) in by_class {
        let failures = tests.iter().filter(|t| t.status == "fail").count();
        let skipped = tests.iter().filter(|t| t.status == "skip").count();
        let _ = writeln!(
            out,
            "  <testsuite name=\"{}\" tests=\"{}\" failures=\"{failures}\" skipped=\"{skipped}\">",
            escape(class),
            tests.len(),
        );
        for test in tests {
            let time = test.duration.unwrap_or(0.0);
            let _ = write!(
                out,
                "    <testcase classname=\"{}\" name=\"{}\" time=\"{time:.3}\"",
                escape(class),
                escape(&test.name),
            );
            match test.status.as_str() {
                "fail" => {
                    let message = test.error.as_deref().unwrap_or("failed");
                    let _ = writeln!(
                        out,
                        "><failure message=\"{}\"/></testcase>",
                        escape(message)
                    );
                }
                "skip" => out.push_str("><skipped/></testcase>\n"),
                _ => out.push_str("/>\n"),
            }
        }
        out.push_str("  </testsuite>\n");
    }
    out.push_str("</testsuites>\n");
    out
}

/// Escape text for an XML attribute value.
fn escape(text: &str) -> String {
    let mut out = String::with_capacity(text.len());
    for c in text.chars() {
        match c {
            '&' => out.push_str("&amp;"),
            '<' => out.push_str("&lt;"),
            '>' => out.push_str("&gt;"),
            '"' => out.push_str("&quot;"),
            '\n' => out.push_str("&#10;"),
            '\r' | '\t' => out.push(' '),
            c if (c as u32) < 0x20 => {}
            c => out.push(c),
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::super::execution::TestResultDetail;
    use super::*;

    fn detail(class: &str, name: &str, status: &str, duration: Option<f64>) -> TestResultDetail {
        TestResultDetail {
            name: name.to_string(),
            class: Some(class.to_string()),
            status: status.to_string(),
            error: (status == "fail").then(|| "a < b & \"c\"".to_string()),
            frames: None,
            property: None,
            duration,
        }
    }

    #[test]
    fn groups_tests_by_class_with_their_times() {
        let result = BunitResult {
            total: 3,
            passed: 2,
            failed: 1,
            tests: vec![
                detail("BTest", "testB", "pass", Some(0.25)),
                detail("ATest", "testA", "pass", Some(1.5)),
                detail("ATest", "testBad", "fail", None),
            ],
            ..BunitResult::default()
        };
        let xml = render(&result);
        let a = xml.find("<testsuite name=\"ATest\"").expect("ATest suite");
        let b = xml.find("<testsuite name=\"BTest\"").expect("BTest suite");
        assert!(a < b, "classes are sorted");
        assert!(xml.contains("name=\"testA\" time=\"1.500\"/>"));
        assert!(xml.contains("name=\"testB\" time=\"0.250\"/>"));
        assert!(xml.contains("tests=\"2\" failures=\"1\" skipped=\"0\""));
        assert!(xml.contains("<failure message=\"a &lt; b &amp; &quot;c&quot;\"/>"));
    }

    /// BT-6453: a property killed at its deadline carries its last case and
    /// replay token in the failure, as in the text output.
    #[test]
    fn a_timed_out_property_failure_carries_its_case_and_token() {
        let mut test = detail("PTest", "testProp", "fail", Some(30.0));
        test.error = Some(
            "property PTest>>testProp#1 timed out at case 37 of 100\n  replay: \
             beamtalk test --property-replay \"PTest>>testProp#1=p1.AB\""
                .to_string(),
        );
        let result = BunitResult {
            total: 1,
            passed: 0,
            failed: 1,
            tests: vec![test],
            ..BunitResult::default()
        };
        let xml = render(&result);
        assert!(xml.contains("timed out at case 37 of 100&#10;"), "{xml}");
        assert!(
            xml.contains("--property-replay &quot;PTest&gt;&gt;testProp#1=p1.AB&quot;"),
            "{xml}"
        );
    }
}
