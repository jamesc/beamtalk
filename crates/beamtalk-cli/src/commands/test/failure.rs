// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! How `beamtalk test` shows a failure, and what of it has a colour (BT-7238).
//!
//! The message and its stack trace come from the test node as one text
//! (`beamtalk_test_case:test_failure/4`), and `frames` says how many `  at ` lines
//! the trace has, so what an error message says is not taken for the trace. A
//! failure without `frames` (in `setUp`, or in a run that ended early) has the lines
//! at its end that look like a trace. Colour is only added: without the codes the
//! text is the same.
//!
//! **DDD Context:** CLI / Test System

use crate::commands::OutputFormat;
use crate::commands::repl::color::{self, Painter};
use beamtalk_cli::env::Env;
use std::io::IsTerminal;

/// The colours of a run's output, by where a line goes.
#[derive(Debug, Clone, Copy)]
pub(super) struct Colors {
    /// The classes and the summary: stdout, or stderr with `--format json`.
    pub(super) report: Painter,
    /// The failures.
    pub(super) stderr: Painter,
}

impl Colors {
    pub(super) const PLAIN: Self = Self {
        report: Painter::PLAIN,
        stderr: Painter::PLAIN,
    };

    /// The colours for this process's streams; none with `--format json`.
    pub(super) fn of_streams(env: &Env, format: OutputFormat) -> Self {
        match format {
            OutputFormat::Json => Self::PLAIN,
            OutputFormat::Text => Self {
                report: Painter::for_stream(env, std::io::stdout().is_terminal()),
                stderr: Painter::for_stream(env, std::io::stderr().is_terminal()),
            },
        }
    }
}

/// A failed test.
#[derive(Debug, Clone, Copy)]
pub(super) struct Failure<'a> {
    pub(super) class: Option<&'a str>,
    pub(super) test: &'a str,
    /// The message, with the stack trace.
    pub(super) error: &'a str,
    /// How many frames the trace has, if the runner told.
    pub(super) frames: Option<usize>,
    /// What the test logged, as `RunLog::take_for_failure` gives it.
    pub(super) log: &'a str,
}

impl Failure<'_> {
    pub(super) fn render(&self, painter: Painter) -> String {
        let bold = |text| painter.paint(color::BOLD, text);
        let mut shown = painter.paint(color::BOLD_RED, "FAIL") + " ";
        if let Some(class) = self.class {
            shown.push_str(&bold(class));
            shown.push(' ');
        }
        shown.push_str(&bold(self.test));
        shown.push_str(": ");

        let lines: Vec<&str> = self.error.split('\n').collect();
        let (message, trace) = lines.split_at(trace_start(&lines, self.frames));
        shown.push_str(&paint_message(painter, &message.join("\n")));
        for (i, line) in trace.iter().enumerate() {
            if i > 0 || !message.is_empty() {
                shown.push('\n');
            }
            shown.push_str(&self.paint_trace_line(painter, line));
        }
        let log = self.log.trim_end();
        if !log.is_empty() {
            shown.push('\n');
            shown.push_str(&paint_log(painter, log));
        }
        shown
    }

    fn paint_trace_line(&self, painter: Painter, line: &str) -> String {
        match TraceLine::of(line) {
            Some(TraceLine::At(place)) if self.is_own(place) => line.to_string(),
            Some(TraceLine::Source { failing: true }) => painter.paint(color::BOLD, line),
            _ => painter.paint(color::DIM, line),
        }
    }

    /// Whether the frame at `place` is of the test's class (either side), or is the test itself
    /// (which a superclass can define).
    fn is_own(&self, place: &str) -> bool {
        let place = place.trim_start_matches("[] in ");
        place.split_once(">>").is_some_and(|(class, selector)| {
            Some(class.strip_suffix(" class").unwrap_or(class)) == self.class
                || selector
                    .strip_prefix(self.test)
                    .is_some_and(|rest| rest.is_empty() || rest.starts_with(' '))
        })
    }
}

/// A line of a stack trace, as `beamtalk_test_case:render_at/1` writes them.
enum TraceLine<'a> {
    /// `  at Class>>selector (file:line)`, without the `  at `.
    At(&'a str),
    /// `    > 12 | source`, the marker only on the line that failed.
    Source { failing: bool },
    /// `  (4 frames hidden; --raw-mfa shows all)`
    Hidden,
}

impl<'a> TraceLine<'a> {
    fn of(line: &'a str) -> Option<Self> {
        if let Some(place) = line.strip_prefix("  at ") {
            return Some(Self::At(place));
        }
        if line.starts_with("  (") && line.ends_with(" hidden; --raw-mfa shows all)") {
            return Some(Self::Hidden);
        }
        let row = line.strip_prefix("    ")?;
        let failing = row.starts_with("> ");
        let (number, _) = row
            .strip_prefix(if failing { "> " } else { "  " })?
            .split_once(" | ")?;
        let number = number.trim_start();
        (!number.is_empty() && number.bytes().all(|b| b.is_ascii_digit()))
            .then_some(Self::Source { failing })
    }
}

/// The index of the first line of the trace that `lines` end with; it has `frames`
/// frames, if that is known.
fn trace_start(lines: &[&str], frames: Option<usize>) -> usize {
    let mut start = lines.len();
    let mut found = 0;
    for (i, line) in lines.iter().enumerate().rev() {
        if frames == Some(found) {
            break;
        }
        match TraceLine::of(line) {
            Some(TraceLine::At(_)) => {
                found += 1;
                start = i;
            }
            Some(_) => {}
            None => break,
        }
    }
    start
}

/// `message`, with the values of `Expected ..., got ...` in green and red. Only if
/// `, got ` is there once: a value can contain it too.
fn paint_message(painter: Painter, message: &str) -> String {
    let values = message
        .strip_prefix("Expected ")
        .filter(|rest| !rest.contains('\n'))
        .and_then(|rest| rest.split_once(", got "))
        .filter(|(_, actual)| !actual.contains(", got "));
    match values {
        Some((expected, actual)) => format!(
            "Expected {}, got {}",
            painter.paint(color::GREEN, expected),
            painter.paint(color::RED, actual)
        ),
        None => message.to_string(),
    }
}

/// What tests logged: dim, with the level of an error in red.
pub(super) fn paint_log(painter: Painter, log: &str) -> String {
    let lines: Vec<String> = log
        .split('\n')
        .map(|line| match error_level(line) {
            Some((before, level, after)) => [
                painter.paint(color::DIM, before),
                painter.paint(color::RED, level),
                painter.paint(color::DIM, after),
            ]
            .concat(),
            None => painter.paint(color::DIM, line),
        })
        .collect();
    lines.join("\n")
}

/// Split `  TIME [error] text` around its level, if that is an error or worse.
fn error_level(line: &str) -> Option<(&str, &str, &str)> {
    let at = line.find(" [")? + 1;
    let (before, rest) = line.split_at(at);
    if before.split_whitespace().count() != 1 {
        return None;
    }
    let (level, after) = rest.split_at(rest.find(']')? + 1);
    matches!(level, "[error]" | "[critical]" | "[alert]" | "[emergency]")
        .then_some((before, level, after))
}

#[cfg(test)]
mod tests {
    use super::*;

    const ERROR: &str = "resource_error in 'checkout:'\nHint: git said\n  at no lock\n  at LocalRunner>>checkout: (src/runner.bt:7)\n  at DiffTest>>prepare: (test/diff_test.bt:9)\n       8 | a\n    >  9 | b | c\n      10 | d\n  at [] in BaseTest>>testDiff (test/base_test.bt:3)\n  (1 frame hidden; --raw-mfa shows all)";
    const LOG: &str = "  log of DiffTest>>testDiff:\n    2026-12-25T10:15:30+00:00 [error] it [error] broke\n    2026-12-25T10:15:31+00:00 [warning] an [error]\n";

    fn failure(error: &'static str, frames: Option<usize>) -> Failure<'static> {
        Failure {
            class: Some("DiffTest"),
            test: "testDiff",
            error,
            frames,
            log: "",
        }
    }

    /// `text` with a name in place of each code.
    fn named(text: &str) -> String {
        [
            (color::BOLD_RED, "<bold red>"),
            (color::BOLD, "<bold>"),
            (color::DIM, "<dim>"),
            (color::RED, "<red>"),
            (color::GREEN, "<green>"),
            (color::RESET, "</>"),
        ]
        .iter()
        .fold(text.to_string(), |text, (code, name)| {
            text.replace(code, name)
        })
    }

    #[test]
    fn a_failure_without_colour() {
        let mut shown = failure("assertion failed", None);
        assert_eq!(
            shown.render(Painter::PLAIN),
            "FAIL DiffTest testDiff: assertion failed"
        );
        shown.log = "  log:\n    a\n";
        assert_eq!(
            shown.render(Painter::PLAIN),
            "FAIL DiffTest testDiff: assertion failed\n  log:\n    a"
        );
        shown.class = None;
        assert_eq!(
            Failure { log: "", ..shown }.render(Painter::PLAIN),
            "FAIL testDiff: assertion failed"
        );
    }

    #[test]
    fn a_failure_with_colour() {
        let mut shown = failure(ERROR, Some(3));
        shown.log = LOG;
        assert_eq!(
            named(&shown.render(Painter::COLOR)),
            "<bold red>FAIL</> <bold>DiffTest</> <bold>testDiff</>: resource_error in 'checkout:'\n\
             Hint: git said\n\
             \x20 at no lock\n\
             <dim>  at LocalRunner>>checkout: (src/runner.bt:7)</>\n\
             \x20 at DiffTest>>prepare: (test/diff_test.bt:9)\n\
             <dim>       8 | a</>\n\
             <bold>    >  9 | b | c</>\n\
             <dim>      10 | d</>\n\
             \x20 at [] in BaseTest>>testDiff (test/base_test.bt:3)\n\
             <dim>  (1 frame hidden; --raw-mfa shows all)</>\n\
             <dim>  log of DiffTest>>testDiff:</>\n\
             <dim>    2026-12-25T10:15:30+00:00 </><red>[error]</><dim> it [error] broke</>\n\
             <dim>    2026-12-25T10:15:31+00:00 [warning] an [error]</>"
        );
    }

    #[test]
    fn the_frames_of_the_test_class_are_its_own_on_either_side() {
        let shown = failure("", None);
        for own in [
            "DiffTest>>prepare: (a.bt:1)",
            "[] in DiffTest class>>helper (a.bt:1)",
            "BaseTest>>testDiff",
        ] {
            assert!(shown.is_own(own), "{own}");
        }
        for other in ["OtherTest class>>helper (a.bt:1)", "BaseTest>>testDiffers"] {
            assert!(!shown.is_own(other), "{other}");
        }
    }

    #[test]
    fn colour_changes_nothing_else() {
        for error in [ERROR, "", "a\n\nb\n", "  at A>>b", "Expected 1, got 2\n"] {
            for frames in [None, Some(0), Some(1), Some(9)] {
                let mut shown = failure(error, frames);
                shown.log = LOG;
                let mut stripped = shown.render(Painter::COLOR);
                for code in [
                    color::BOLD_RED,
                    color::BOLD,
                    color::DIM,
                    color::RED,
                    color::GREEN,
                    color::RESET,
                ] {
                    stripped = stripped.replace(code, "");
                }
                assert_eq!(stripped, shown.render(Painter::PLAIN));
                assert_eq!(
                    stripped,
                    format!("FAIL DiffTest testDiff: {error}\n{}", LOG.trim_end())
                );
            }
        }
    }

    #[test]
    fn the_two_values_have_a_colour_only_if_they_can_be_told_apart() {
        let paint = |message| named(&paint_message(Painter::COLOR, message));
        assert_eq!(
            paint("Expected a, b, got c"),
            "Expected <green>a, b</>, got <red>c</>"
        );
        for unclear in [
            "Expected a, got b, got c",
            "Expected a\nb, got c",
            "Not Expected a, got b",
        ] {
            assert_eq!(paint(unclear), unclear);
        }
    }
}
