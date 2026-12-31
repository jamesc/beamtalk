// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared output formatters for REPL response payloads.
//!
//! **DDD Context:** REPL — Presentation Contract
//!
//! These helpers produce the canonical text rendering of REPL response data
//! (values, diagnostics, trace steps, test results, actor/class summaries) and
//! are consumed by every surface that displays REPL output: `beamtalk-cli`
//! (interactive REPL + `attach`), `beamtalk-mcp` (tool responses), and any
//! future client.
//!
//! # Design
//!
//! Each formatter accepts an [`OutputMode`] that selects the rendering style:
//!
//! * [`OutputMode::Plain`] — no escape sequences, suitable for MCP, logs,
//!   and snapshot tests.
//! * [`OutputMode::Ansi`] — ANSI colour escapes for interactive terminals.
//!
//! In both, the text of a value or a message is as it was sent. The result is a
//! [`Styled`], so that the CLI's console can tell its own colours from control
//! characters in that text.
//!
//! Surface-specific decoration (prompts, leading bullets, trailing newlines)
//! stays at the call site; only the value-shape rendering is shared.
//!
//! # Why not LSP?
//!
//! The LSP server emits structured `lsp_types::Diagnostic` values, not
//! free-form text. The diagnostic-message construction in LSP shares
//! conceptual structure (`message + notes + hint`) with these formatters but
//! operates on a different input type (`beamtalk_language_service::Diagnostic`).
//! Including LSP would force a `beamtalk-language-service` (and transitively
//! `beamtalk-core`) dependency on this crate and is deliberately out of
//! scope here.

use beamtalk_process::styled::Styled;

use crate::response::{ActorInfo, ClassInfo};

// ---------------------------------------------------------------------------
// OutputMode
// ---------------------------------------------------------------------------

/// Selects how formatters decorate their output.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum OutputMode {
    /// No escape sequences. Suitable for MCP responses, logs, and tests.
    #[default]
    Plain,
    /// ANSI colour escapes for interactive terminals.
    Ansi,
}

impl OutputMode {
    /// Returns true when output should include ANSI colour codes.
    #[must_use]
    pub fn is_ansi(self) -> bool {
        matches!(self, Self::Ansi)
    }
}

// ---------------------------------------------------------------------------
// ANSI colour codes (kept private — surfaces use the formatters, not the codes)
// ---------------------------------------------------------------------------

const BOLD: &str = "\x1b[1m";
const RED: &str = "\x1b[31m";
const BOLD_RED: &str = "\x1b[1m\x1b[31m";
const GREEN: &str = "\x1b[32m";
const YELLOW: &str = "\x1b[33m";
const CYAN: &str = "\x1b[36m";
const BOLD_BLUE: &str = "\x1b[1;34m";

fn paint(mode: OutputMode, color: &'static str, text: impl Into<Styled>) -> Styled {
    if mode.is_ansi() {
        Styled::default().paint(color, text)
    } else {
        text.into()
    }
}

/// Strip ANSI SGR escape sequences (`ESC[...m`) from `s`.
///
/// Lets callers compare [`OutputMode::Ansi`] output as plain text. Only
/// handles the colour/style sequences this module emits.
#[must_use]
pub fn strip_ansi(s: &str) -> String {
    let mut out = String::with_capacity(s.len());
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        if c == '\x1b' {
            for ch in chars.by_ref() {
                if ch == 'm' {
                    break;
                }
            }
        } else {
            out.push(c);
        }
    }
    out
}

// ---------------------------------------------------------------------------
// format_value
// ---------------------------------------------------------------------------

/// Format a REPL eval result for display.
///
/// Mirrors the conventions established by the legacy CLI formatter:
///
/// * Strings beginning with `#` and containing `<` (e.g. `"#Actor<0.123.0>"`)
///   or starting with `"Block"` are rendered as cyan opaque values.
/// * Strings that look like floats (contain `.` and parse as `f64`) — sent
///   as strings to preserve trailing zeros — are rendered as numbers.
/// * Plain strings render unquoted in green.
/// * Numbers render in yellow, booleans/`null` in bold-blue.
/// * Arrays render as Beamtalk list literals: `#(a, b, c)`.
/// * Objects render as `{k: v, ...}`.
#[must_use]
pub fn format_value(value: &serde_json::Value, mode: OutputMode) -> Styled {
    format_value_typed(value, None, mode)
}

/// Like [`format_value`], but prefers the server's top-level `value_type`
/// tag (BT-4912) over inspecting the rendered text.
///
/// The tag decides the colour of a top-level `String` value, so a user
/// `printString` that answers `3.14` (tag `object`) is no longer painted as a
/// number. An absent or unrecognised tag, or a tag that does not describe the
/// JSON shape (e.g. `string` on an array), falls back to the heuristic.
/// Elements of an array are always coloured heuristically: the protocol tags
/// only the top-level value.
#[must_use]
pub fn format_value_typed(
    value: &serde_json::Value,
    value_type: Option<&str>,
    mode: OutputMode,
) -> Styled {
    match value {
        serde_json::Value::String(s) => {
            let color = match value_type {
                Some("string" | "symbol" | "character" | "error") => Some(GREEN),
                Some("integer" | "float") => Some(YELLOW),
                Some("boolean" | "nil") => Some(BOLD_BLUE),
                Some("block" | "actor" | "class" | "object") => Some(CYAN),
                _ => None,
            };
            match color {
                Some(color) => paint(mode, color, s),
                None => format_value_heuristic(value, mode),
            }
        }
        _ => format_value_heuristic(value, mode),
    }
}

fn format_value_heuristic(value: &serde_json::Value, mode: OutputMode) -> Styled {
    match value {
        serde_json::Value::String(s) => {
            if (s.starts_with('#') && s.contains('<')) || s == "Block" || s.starts_with("Block/") {
                paint(mode, CYAN, s)
            } else if s.contains('.') && s.parse::<f64>().is_ok() {
                paint(mode, YELLOW, s)
            } else {
                paint(mode, GREEN, s)
            }
        }
        serde_json::Value::Number(n) => paint(mode, YELLOW, n.to_string()),
        serde_json::Value::Bool(b) => paint(mode, BOLD_BLUE, b.to_string()),
        serde_json::Value::Null => paint(mode, BOLD_BLUE, "nil"),
        serde_json::Value::Array(arr) => {
            let items = arr.iter().map(|v| format_value(v, mode));
            Styled::from("#(").then(Styled::join(items, ", ")).then(")")
        }
        serde_json::Value::Object(obj) => {
            let pairs = obj
                .iter()
                .map(|(k, v)| Styled::from(format!("{k}: ")).then(format_value(v, mode)));
            Styled::from("{").then(Styled::join(pairs, ", ")).then("}")
        }
    }
}

// ---------------------------------------------------------------------------
// format_diagnostic
// ---------------------------------------------------------------------------

/// A diagnostic to render. Borrowed from a [`ReplResponse`] (or constructed
/// from a per-file error map inside `errors`).
///
/// [`ReplResponse`]: crate::response::ReplResponse
#[derive(Debug, Clone, Copy)]
pub struct Diagnostic<'a> {
    /// Primary error message (required).
    pub message: &'a str,
    /// Optional 1-based line number in the submitted snippet.
    pub line: Option<u32>,
    /// Optional hint text.
    pub hint: Option<&'a str>,
}

impl<'a> Diagnostic<'a> {
    /// Create a diagnostic with just a message.
    #[must_use]
    pub fn new(message: &'a str) -> Self {
        Self {
            message,
            line: None,
            hint: None,
        }
    }

    /// Attach a line number.
    #[must_use]
    pub fn with_line(mut self, line: u32) -> Self {
        self.line = Some(line);
        self
    }

    /// Attach a hint.
    #[must_use]
    pub fn with_hint(mut self, hint: &'a str) -> Self {
        self.hint = Some(hint);
        self
    }
}

/// Format a diagnostic as `Error: <msg>` with optional `Line:` and `Hint:`
/// continuation lines. The bold-red `Error:` prefix is only emitted in ANSI
/// mode.
///
/// This shape is shared by the CLI REPL (`format_error`) and MCP tool
/// responses (`evaluate` error path).
#[must_use]
pub fn format_diagnostic(diag: &Diagnostic<'_>, mode: OutputMode) -> Styled {
    let mut out = paint(mode, BOLD_RED, "Error:").then(format!(" {}", diag.message));

    if let Some(line) = diag.line {
        out.push(format!("\nLine: {line}"));
    }
    if let Some(hint) = diag.hint {
        out.push(format!("\nHint: {hint}"));
    }

    out
}

/// Format a single per-file diagnostic from a `load-project`/`sync` response.
///
/// Each entry in `ReplResponse::errors` is a JSON map with at least
/// `message`, plus optional `path`, `line`, and `hint` fields. This helper
/// renders the legacy CLI line shape:
///
/// ```text
///   Error: <msg> in <path> at line <N> (<hint>)
/// ```
#[must_use]
pub fn format_file_diagnostic(err: &serde_json::Value, mode: OutputMode) -> Option<Styled> {
    // Non-object entries (raw strings or arbitrary JSON) — surface them rather
    // than silently dropping. They have no path/line/hint to attach.
    if !err.is_object() {
        let raw = err.as_str().map_or_else(|| err.to_string(), str::to_owned);
        return Some(Styled::from("  ").then(paint(mode, RED, format!("Error: {raw}"))));
    }

    let msg = err
        .get("message")
        .and_then(|m| m.as_str())
        .map_or_else(|| err.to_string(), str::to_owned);
    let path = err
        .get("path")
        .and_then(|p| p.as_str())
        .unwrap_or("unknown");
    let line = err.get("line").and_then(serde_json::Value::as_u64);
    let hint = err.get("hint").and_then(serde_json::Value::as_str);

    let painted = paint(mode, RED, format!("Error: {msg}"));
    let suffix = match (line, hint) {
        (Some(ln), Some(h)) => format!(" in {path} at line {ln} ({h})"),
        (Some(ln), None) => format!(" in {path} at line {ln}"),
        (None, Some(h)) => format!(" in {path} ({h})"),
        (None, None) => format!(" in {path}"),
    };
    Some(Styled::from("  ").then(painted).then(suffix))
}

/// Format a compilation warning consistently across surfaces.
///
/// CLI uses `Warning: <msg>` (yellow); MCP/REPL eval uses `⚠ <msg>` for
/// stdout-friendly output. The output style is selected via `style`.
#[must_use]
pub fn format_warning(msg: &str, mode: OutputMode, style: WarningStyle) -> Styled {
    match style {
        WarningStyle::Prefixed => paint(mode, YELLOW, format!("Warning: {msg}")),
        WarningStyle::Bullet => paint(mode, YELLOW, format!("⚠ {msg}")),
    }
}

/// Format a compilation warning together with its hint (BT-4449).
///
/// The hint goes on its own `Hint: <hint>` line, like
/// [`format_diagnostic`]'s error hint, and is unpainted as there. With
/// [`WarningStyle::Bullet`] the line is indented two spaces so it sits under
/// the message text rather than the `⚠`:
///
/// ```text
/// ⚠ Udp class does not conform to Transport class
///   Hint: missing: class defaultPort
/// ```
///
/// Without a hint this is exactly [`format_warning`].
#[must_use]
pub fn format_warning_entry(
    warning: &crate::Warning,
    mode: OutputMode,
    style: WarningStyle,
) -> Styled {
    let mut out = format_warning(&warning.message, mode, style);
    if let Some(hint) = &warning.hint {
        let indent = match style {
            WarningStyle::Prefixed => "",
            WarningStyle::Bullet => "  ",
        };
        out.push(format!("\n{indent}Hint: {hint}"));
    }
    out
}

/// Style of warning rendering.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WarningStyle {
    /// `Warning: <msg>` — used by sync diagnostics, show-codegen, etc.
    Prefixed,
    /// `⚠ <msg>` — used inline in eval response output.
    Bullet,
}

// ---------------------------------------------------------------------------
// format_trace_step
// ---------------------------------------------------------------------------

/// Format one entry from a trace-step list (ADR 0069).
///
/// Each step is a JSON object with `src` (source text) and `value` (evaluated
/// result, may be a JSON string or any other value). Renders as:
///
/// ```text
/// <src> => <value>
/// ```
#[must_use]
pub fn format_trace_step(step: &serde_json::Value, mode: OutputMode) -> Styled {
    let src = step.get("src").and_then(|v| v.as_str()).unwrap_or("?");
    let val = step
        .get("value")
        .map_or_else(|| Styled::from("nil"), |v| format_value(v, mode));
    Styled::from(format!("{src} => ")).then(val)
}

// ---------------------------------------------------------------------------
// format_flush_result
// ---------------------------------------------------------------------------

/// A `flush` result rendered for a person.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FlushReport {
    /// The conflicts, the summary line, the files written if there are conflicts,
    /// and one line per skipped entry.
    /// Then a `Warning:` line per warning.
    pub text: String,
    /// Whether any file was left unwritten for a conflict (an external edit,
    /// or a target that already exists). The caller reports this as a failure
    /// to flush, not a success with a footnote.
    pub has_conflicts: bool,
}

/// Render the `FlushResult` map a `flush` operation answers (`flushed`,
/// `files`, `skipped`, `conflicts`, and `warnings` when it has any).
///
/// A flush that returned conflicts is not a clean success: the report leads
/// with the conflicts, so a surface never shows "Flushed N change(s)" over a
/// file that was not written.
#[must_use]
pub fn format_flush_result(value: &serde_json::Value) -> FlushReport {
    let list = |key: &str| {
        value
            .get(key)
            .and_then(serde_json::Value::as_array)
            .map_or(&[][..], Vec::as_slice)
    };
    let text_of = |entry: &serde_json::Value, key: &str| {
        entry
            .get(key)
            .map(|v| v.as_str().map_or_else(|| v.to_string(), str::to_string))
    };
    let flushed = value
        .get("flushed")
        .and_then(serde_json::Value::as_u64)
        .unwrap_or(0);
    let files = list("files");
    let conflicts = list("conflicts");
    let skipped = list("skipped");

    let mut lines = Vec::new();
    if !conflicts.is_empty() {
        lines.push(format!(
            "{} {} conflict(s); the files below were not written:",
            if files.is_empty() {
                "Flush found"
            } else {
                "Partial flush:"
            },
            conflicts.len()
        ));
        for conflict in conflicts {
            lines.push(format!(
                "  conflict: {} ({})",
                text_of(conflict, "file").unwrap_or_else(|| "?".to_string()),
                text_of(conflict, "reason").unwrap_or_else(|| "unknown".to_string())
            ));
        }
    }
    lines.push(format!(
        "Flushed {flushed} change(s) across {} file(s)",
        files.len()
    ));
    if !conflicts.is_empty() {
        for file in files.iter().filter_map(serde_json::Value::as_str) {
            lines.push(format!("  written: {file}"));
        }
    }
    for entry in skipped {
        lines.push(format!(
            "  skipped: {} ({})",
            text_of(entry, "class").unwrap_or_else(|| "?".to_string()),
            text_of(entry, "reason").unwrap_or_else(|| "unknown".to_string())
        ));
    }
    // BT-5776: a reload the flush ran (a moved class) whose protocol recheck
    // kept the class on the old provisions.
    for warning in list("warnings")
        .iter()
        .filter_map(serde_json::Value::as_str)
    {
        lines.push(format_warning(warning, OutputMode::Plain, WarningStyle::Prefixed).to_string());
    }
    FlushReport {
        text: lines.join("\n"),
        has_conflicts: !conflicts.is_empty(),
    }
}

// ---------------------------------------------------------------------------
// format_test_result
// ---------------------------------------------------------------------------

/// Format the structured `results` payload from a `test`/`test-all` response.
///
/// The wire shape varies (`BUnit` results use one schema, `Workspace test`
/// uses another), so this helper delegates to a pretty-printed JSON
/// rendering with stable key ordering for snapshot tests. Surfaces that
/// want a human summary line should compose it from named fields directly.
#[must_use]
pub fn format_test_result(results: &serde_json::Value, _mode: OutputMode) -> String {
    serde_json::to_string_pretty(results).unwrap_or_else(|_| results.to_string())
}

/// A class name as the actor listings colour it.
pub(crate) fn paint_class(class: &str, mode: OutputMode) -> Styled {
    paint(mode, CYAN, class)
}

// ---------------------------------------------------------------------------
// format_actor_summary
// ---------------------------------------------------------------------------

/// Single-line actor summary in `<Class> (<pid>)` form, with a trailing
/// ` [system]` for an actor the runtime started itself (`ActorInfo::system`,
/// BT-4971). User actors print without a marker. Used by the CLI REPL and
/// `attach` startup banners ("Available actors:"), the MCP `list_actors` tool
/// and the `.btscript` `:actors` harness.
#[must_use]
pub fn format_actor_summary(actor: &ActorInfo, mode: OutputMode) -> Styled {
    let class = paint_class(&actor.class, mode);
    let marker = if actor.system { " [system]" } else { "" };
    class.then(format!(" ({}){marker}", actor.pid))
}

/// Format a list of actors as one summary per line. Returns `"No actors running"`
/// when the list is empty.
#[must_use]
pub fn format_actor_list(actors: &[ActorInfo], mode: OutputMode) -> Styled {
    if actors.is_empty() {
        return "No actors running".into();
    }
    Styled::join(actors.iter().map(|a| format_actor_summary(a, mode)), "\n")
}

// ---------------------------------------------------------------------------
// format_class_summary
// ---------------------------------------------------------------------------

/// Single-line class summary used by `list_classes`.
///
/// Renders as `<Name> < <Super>[ [sealed, abstract]] — <doc>`, with the
/// dash + doc suffix omitted when no documentation is present.
#[must_use]
pub fn format_class_summary(class: &ClassInfo, mode: OutputMode) -> Styled {
    let super_str = class.superclass.as_deref().unwrap_or("(root)");
    let doc_str = class
        .doc
        .as_deref()
        .unwrap_or("")
        .lines()
        .next()
        .unwrap_or("")
        .trim();
    let modifiers = {
        let mut m = Vec::new();
        if class.sealed {
            m.push("sealed");
        }
        if class.is_abstract {
            m.push("abstract");
        }
        if m.is_empty() {
            String::new()
        } else {
            format!(" [{}]", m.join(", "))
        }
    };
    let name = paint(mode, BOLD, &class.name);
    let name = name.then(format!(" < {super_str}{modifiers}"));
    if doc_str.is_empty() {
        name
    } else {
        name.then(format!(" — {doc_str}"))
    }
}

/// Format a class list, returning `"No classes found"` for an empty list.
#[must_use]
pub fn format_class_list(classes: &[ClassInfo], mode: OutputMode) -> Styled {
    if classes.is_empty() {
        return "No classes found".into();
    }
    Styled::join(classes.iter().map(|c| format_class_summary(c, mode)), "\n")
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    #[test]
    fn bignum_wire_string_renders_exactly_bt_6190() {
        // Integers above 2^53 arrive as exact decimal strings tagged `integer`.
        for text in ["100000000000000000001", "-100000000000000000000"] {
            let v = serde_json::Value::String(text.to_string());
            let out = super::format_value_typed(&v, Some("integer"), super::OutputMode::Plain);
            assert_eq!(out, text);
        }
    }

    #[test]
    fn flush_result_leads_with_conflicts_and_is_not_a_success() {
        let value = serde_json::json!({
            "flushed": 1,
            "files": ["src/a.bt"],
            "skipped": [{"seq": 3, "class": "Gone", "reason": "destructive"}],
            "conflicts": [{"file": "src/b.bt", "reason": "external_edit", "seqs": [2]}]
        });
        let report = super::format_flush_result(&value);
        assert!(report.has_conflicts);
        let lines: Vec<&str> = report.text.lines().collect();
        assert_eq!(
            lines,
            [
                "Partial flush: 1 conflict(s); the files below were not written:",
                "  conflict: src/b.bt (external_edit)",
                "Flushed 1 change(s) across 1 file(s)",
                "  written: src/a.bt",
                "  skipped: Gone (destructive)",
            ]
        );
    }

    #[test]
    fn a_flush_that_wrote_nothing_is_not_partial() {
        let value = serde_json::json!({
            "flushed": 0, "files": [], "skipped": [],
            "conflicts": [{"file": "src/b.bt", "reason": "external_edit", "seqs": [2]}]
        });
        let text = super::format_flush_result(&value).text;
        assert!(text.starts_with("Flush found 1 conflict(s)"), "{text}");
    }

    #[test]
    fn flush_result_lists_its_warnings() {
        let value = serde_json::json!({
            "flushed": 1, "files": ["a"], "skipped": [], "conflicts": [],
            "warnings": ["Loaded, but Shape kept the old provisions of Greeting."]
        });
        let report = super::format_flush_result(&value);
        assert!(!report.has_conflicts);
        assert_eq!(
            report.text,
            "Flushed 1 change(s) across 1 file(s)\nWarning: Loaded, but Shape kept the old provisions of Greeting."
        );
    }

    #[test]
    fn clean_flush_result_is_a_summary_line() {
        let value =
            serde_json::json!({"flushed": 2, "files": ["a", "b"], "skipped": [], "conflicts": []});
        let report = super::format_flush_result(&value);
        assert!(!report.has_conflicts);
        assert_eq!(report.text, "Flushed 2 change(s) across 2 file(s)");
        // A missing summary reads as nothing flushed, never a panic.
        assert_eq!(
            super::format_flush_result(&serde_json::json!(null)).text,
            "Flushed 0 change(s) across 0 file(s)"
        );
    }

    use super::*;

    // --- format_value ---

    #[test]
    fn value_string_plain() {
        let v = serde_json::json!("hello");
        assert_eq!(format_value(&v, OutputMode::Plain), "hello");
    }

    #[test]
    fn value_pid_plain() {
        let v = serde_json::json!("#Actor<0.123.0>");
        assert_eq!(format_value(&v, OutputMode::Plain), "#Actor<0.123.0>");
    }

    #[test]
    fn value_block_plain() {
        let v = serde_json::json!("Block/2");
        assert_eq!(format_value(&v, OutputMode::Plain), "Block/2");
    }

    #[test]
    fn value_float_string_plain() {
        // Floats arrive as strings to preserve ".0"
        let v = serde_json::json!("6.0");
        assert_eq!(format_value(&v, OutputMode::Plain), "6.0");
    }

    #[test]
    fn value_number_plain() {
        let v = serde_json::json!(42);
        assert_eq!(format_value(&v, OutputMode::Plain), "42");
    }

    #[test]
    fn value_bool_plain() {
        let v = serde_json::json!(true);
        assert_eq!(format_value(&v, OutputMode::Plain), "true");
    }

    #[test]
    fn value_null_plain() {
        let v = serde_json::json!(null);
        assert_eq!(format_value(&v, OutputMode::Plain), "nil");
    }

    #[test]
    fn value_array_plain() {
        let v = serde_json::json!([1, 2, 3]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(1, 2, 3)");
    }

    #[test]
    fn value_nested_array_plain() {
        let v = serde_json::json!([[1, 2], [3, 4]]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(#(1, 2), #(3, 4))");
    }

    #[test]
    fn value_array_of_printed_elements_plain_bt_6224() {
        // Elements arrive as their printed text, so Strings keep their quotes
        // and Symbols their `#`, inside Lists at any depth.
        let v = serde_json::json!(["\"a\"", "\"b\""]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(\"a\", \"b\")");
        let v = serde_json::json!(["#foo", "#bar"]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(#foo, #bar)");
        let v = serde_json::json!([["\"a\""], []]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(#(\"a\"), #())");
    }

    #[test]
    fn value_array_of_small_integers_stays_a_list_bt_6223() {
        let v = serde_json::json!([72, 105]);
        assert_eq!(format_value(&v, OutputMode::Plain), "#(72, 105)");
        assert_eq!(
            format_value(&serde_json::json!([]), OutputMode::Plain),
            "#()"
        );
    }

    #[test]
    fn value_string_ansi_is_green() {
        let v = serde_json::json!("hello");
        let out = format_value(&v, OutputMode::Ansi).to_string();
        assert!(out.contains(GREEN), "expected GREEN colour, got {out:?}");
        assert_eq!(strip_ansi(&out), "hello");
    }

    // --- format_diagnostic ---

    #[test]
    fn diagnostic_plain_message_only() {
        let d = Diagnostic::new("oops");
        assert_eq!(format_diagnostic(&d, OutputMode::Plain), "Error: oops");
    }

    #[test]
    fn diagnostic_plain_with_line_and_hint() {
        let d = Diagnostic::new("undefined")
            .with_line(3)
            .with_hint("did you mean foo?");
        assert_eq!(
            format_diagnostic(&d, OutputMode::Plain),
            "Error: undefined\nLine: 3\nHint: did you mean foo?"
        );
    }

    #[test]
    fn diagnostic_ansi_includes_red() {
        let d = Diagnostic::new("oops");
        let out = format_diagnostic(&d, OutputMode::Ansi).to_string();
        assert!(out.contains(RED));
        assert_eq!(strip_ansi(&out), "Error: oops");
    }

    #[test]
    fn file_diagnostic_full() {
        let err = serde_json::json!({
            "message": "parse error",
            "path": "src/foo.bt",
            "line": 12,
            "hint": "missing ]"
        });
        let out = format_file_diagnostic(&err, OutputMode::Plain)
            .unwrap()
            .to_string();
        assert_eq!(
            out,
            "  Error: parse error in src/foo.bt at line 12 (missing ])"
        );
    }

    #[test]
    fn file_diagnostic_no_message_falls_back_to_raw_json() {
        let err = serde_json::json!({"path": "x.bt"});
        let out = format_file_diagnostic(&err, OutputMode::Plain)
            .unwrap()
            .to_string();
        assert!(out.contains("x.bt"));
        assert!(out.contains("Error:"));
    }

    #[test]
    fn file_diagnostic_string_entry_surfaces_text() {
        let err = serde_json::json!("disk full");
        let out = format_file_diagnostic(&err, OutputMode::Plain)
            .unwrap()
            .to_string();
        assert_eq!(out, "  Error: disk full");
    }

    #[test]
    fn file_diagnostic_unknown_path() {
        let err = serde_json::json!({"message": "boom"});
        let out = format_file_diagnostic(&err, OutputMode::Plain)
            .unwrap()
            .to_string();
        assert_eq!(out, "  Error: boom in unknown");
    }

    // --- format_warning ---

    #[test]
    fn warning_prefixed_plain() {
        assert_eq!(
            format_warning("deprecated", OutputMode::Plain, WarningStyle::Prefixed),
            "Warning: deprecated"
        );
    }

    #[test]
    fn warning_bullet_plain() {
        assert_eq!(
            format_warning("deprecated", OutputMode::Plain, WarningStyle::Bullet),
            "⚠ deprecated"
        );
    }

    #[test]
    fn warning_entry_bullet_puts_hint_under_message() {
        let w = crate::Warning {
            message: "Udp class does not conform to Transport class".to_string(),
            hint: Some("missing: class defaultPort".to_string()),
        };
        assert_eq!(
            format_warning_entry(&w, OutputMode::Plain, WarningStyle::Bullet),
            "⚠ Udp class does not conform to Transport class\n  Hint: missing: class defaultPort"
        );
    }

    #[test]
    fn warning_entry_prefixed_hint_matches_error_hint_line() {
        let w = crate::Warning {
            message: "m".to_string(),
            hint: Some("h".to_string()),
        };
        assert_eq!(
            format_warning_entry(&w, OutputMode::Plain, WarningStyle::Prefixed),
            "Warning: m\nHint: h"
        );
    }

    #[test]
    fn warning_entry_without_hint_is_format_warning() {
        let w = crate::Warning {
            message: "deprecated".to_string(),
            hint: None,
        };
        for style in [WarningStyle::Bullet, WarningStyle::Prefixed] {
            assert_eq!(
                format_warning_entry(&w, OutputMode::Ansi, style),
                format_warning("deprecated", OutputMode::Ansi, style)
            );
        }
    }

    // --- format_trace_step ---

    #[test]
    fn trace_step_plain() {
        let step = serde_json::json!({"src": "1 + 2", "value": 3});
        assert_eq!(format_trace_step(&step, OutputMode::Plain), "1 + 2 => 3");
    }

    #[test]
    fn trace_step_string_value() {
        let step = serde_json::json!({"src": "Actor", "value": "#Actor<0.1.0>"});
        assert_eq!(
            format_trace_step(&step, OutputMode::Plain),
            "Actor => #Actor<0.1.0>"
        );
    }

    #[test]
    fn trace_step_missing_value_renders_nil() {
        let step = serde_json::json!({"src": "x"});
        assert_eq!(format_trace_step(&step, OutputMode::Plain), "x => nil");
    }

    // --- format_test_result ---

    #[test]
    fn test_result_pretty_json() {
        let r = serde_json::json!({"passed": 3, "failed": 0});
        let out = format_test_result(&r, OutputMode::Plain);
        assert!(out.contains("\"passed\": 3"));
    }

    // --- format_actor_summary ---

    fn make_actor(class: &str, pid: &str) -> ActorInfo {
        ActorInfo {
            pid: pid.to_string(),
            class: class.to_string(),
            module: "m".to_string(),
            spawned_at: Some(0),
            system: false,
        }
    }

    #[test]
    fn actor_summary_plain() {
        let a = make_actor("Counter", "<0.123.0>");
        assert_eq!(
            format_actor_summary(&a, OutputMode::Plain),
            "Counter (<0.123.0>)"
        );
    }

    #[test]
    fn actor_summary_system_plain() {
        let mut a = make_actor("TranscriptStream", "<0.9.0>");
        a.system = true;
        assert_eq!(
            format_actor_summary(&a, OutputMode::Plain),
            "TranscriptStream (<0.9.0>) [system]"
        );
    }

    #[test]
    fn actor_list_marks_only_system_actors() {
        let mut sys = make_actor("TranscriptStream", "<0.9.0>");
        sys.system = true;
        let actors = vec![sys, make_actor("Counter", "<0.1.0>")];
        assert_eq!(
            format_actor_list(&actors, OutputMode::Plain),
            "TranscriptStream (<0.9.0>) [system]\nCounter (<0.1.0>)"
        );
    }

    #[test]
    fn actor_list_empty() {
        assert_eq!(
            format_actor_list(&[], OutputMode::Plain),
            "No actors running"
        );
    }

    #[test]
    fn actor_list_multi() {
        let actors = vec![
            make_actor("Counter", "<0.1.0>"),
            make_actor("Logger", "<0.2.0>"),
        ];
        assert_eq!(
            format_actor_list(&actors, OutputMode::Plain),
            "Counter (<0.1.0>)\nLogger (<0.2.0>)"
        );
    }

    // --- format_class_summary ---

    fn make_class(
        name: &str,
        superclass: Option<&str>,
        doc: Option<&str>,
        sealed: bool,
        is_abstract: bool,
    ) -> ClassInfo {
        ClassInfo {
            name: name.to_string(),
            superclass: superclass.map(String::from),
            doc: doc.map(String::from),
            sealed,
            is_abstract,
            internal: false,
            source_file: None,
            actor_count: None,
            source_origin: None,
        }
    }

    #[test]
    fn class_summary_minimal() {
        let c = make_class("Counter", Some("Actor"), None, false, false);
        assert_eq!(
            format_class_summary(&c, OutputMode::Plain),
            "Counter < Actor"
        );
    }

    #[test]
    fn class_summary_root() {
        let c = make_class("Object", None, None, false, false);
        assert_eq!(
            format_class_summary(&c, OutputMode::Plain),
            "Object < (root)"
        );
    }

    #[test]
    fn class_summary_with_modifiers_and_doc() {
        let c = make_class(
            "String",
            Some("Value"),
            Some("Immutable string.\nMore details."),
            true,
            false,
        );
        assert_eq!(
            format_class_summary(&c, OutputMode::Plain),
            "String < Value [sealed] — Immutable string."
        );
    }

    #[test]
    fn class_summary_sealed_and_abstract() {
        let c = make_class("Base", None, None, true, true);
        assert_eq!(
            format_class_summary(&c, OutputMode::Plain),
            "Base < (root) [sealed, abstract]"
        );
    }

    #[test]
    fn class_list_empty() {
        assert_eq!(
            format_class_list(&[], OutputMode::Plain),
            "No classes found"
        );
    }
}
