// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Response types for the REPL JSON protocol.
//!
//! The canonical `ReplResponse` is a flat "super-struct" with `Option` fields
//! for every possible response payload. Only the fields relevant to a given
//! operation will be populated; the rest will be `None`. This matches the
//! wire format — a single JSON object whose shape varies by op.

use serde::{Deserialize, Deserializer, Serialize};

/// Deserialize a `null` JSON value as an empty `Vec`.
///
/// The REPL backend sometimes sends `"errors": null` instead of `"errors": []`.
/// This custom deserializer normalises both to an empty `Vec<T>`.
fn deserialize_null_as_empty_vec<'de, T, D>(
    deserializer: D,
) -> std::result::Result<Vec<T>, D::Error>
where
    D: Deserializer<'de>,
    T: Deserialize<'de>,
{
    Option::<Vec<T>>::deserialize(deserializer).map(Option::unwrap_or_default)
}

/// The warnings an editing op's `{value, Map}` reply carries in
/// `value.warnings` (`save-method`, `save-class`, `remove-method`,
/// `remove-class`, `rename-class`, `rename-method`): a `ChangeLog` entry that
/// could not be recorded, so a later `flush` will not write it, and for
/// a save the compiler's warnings. Empty when there are none.
#[must_use]
pub fn changelog_warnings(value: Option<&serde_json::Value>) -> Vec<&str> {
    texts(value, "warnings")
}

/// What `beamtalk lint` finds in the code that a `save-method` or `save-class` brought, from
/// `value.lints` of the reply (BT-7491). Each text begins with "Lint". Empty when there is
/// nothing.
#[must_use]
pub fn lint_findings(value: Option<&serde_json::Value>) -> Vec<&str> {
    texts(value, "lints")
}

fn texts<'a>(value: Option<&'a serde_json::Value>, key: &str) -> Vec<&'a str> {
    value
        .and_then(|v| v.get(key))
        .and_then(serde_json::Value::as_array)
        .map(|ws| ws.iter().filter_map(serde_json::Value::as_str).collect())
        .unwrap_or_default()
}

/// The expression an `ifAbsent` fallback evaluates (BT-5802): MCP
/// `remove_method`'s `if_absent` and the LSP `beamtalk.removeMethod`'s third
/// argument, run on their own after a [`ReplResponse::is_selector_not_found`]
/// reply. The code is the body of a block that is sent `value`, as it was
/// the body of the `ifAbsent: [...]` block before: it keeps block scoping and
/// block `^`, and a blank or comment-only body answers `nil` rather than being
/// refused as an empty expression. The block closes on a line of its own so a
/// trailing `//` comment in the code cannot swallow the `]`. The code is the
/// caller's Beamtalk by design; no name is spliced in.
#[must_use]
pub fn if_absent_expression(code: &str) -> String {
    format!("[{code}\n] value")
}

/// JSON response from the REPL backend.
///
/// Supports both the legacy format (`type` field) and the current protocol
/// format (`status` field). Fields are a union of every possible response
/// payload across all operations.
#[derive(Debug, Deserialize, Serialize)]
pub struct ReplResponse {
    // --- Protocol envelope ---
    /// Legacy response type (`result`, `error`, `loaded`, `actors`). The
    /// server no longer sends it (it speaks `status`): the last frame to carry
    /// it, `{"type":"error","message":...}` for a refused `shutdown` or an
    /// undecodable request, was removed in BT-6274. Only a node from before that
    /// still sends it, so a client still reads it, and [`ReplResponse::is_error`]
    /// treats `"error"` as an error: `workspace stop` must take an old node's
    /// refusal for a refusal, not an acknowledgement. The auth handshake's
    /// `type` frames (`auth_ok`, `auth_error`) are not responses and are not
    /// read here.
    #[serde(rename = "type", default, skip_serializing_if = "Option::is_none")]
    pub response_type: Option<String>,

    /// Message correlation ID (echoed from request).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub id: Option<String>,

    /// Session ID (echoed from request).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub session: Option<String>,

    /// Status flags: `["done"]`, `["done", "error"]`, `["done", "test-error"]`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub status: Option<Vec<String>>,

    /// POSIX exit status from a connected-session `Program exit:` (ADR 0099
    /// §3). Present only on the `done` reply that ended the session.
    /// This is the wire contract a connecting client will adopt as its own
    /// process exit code once connected-mode `beamtalk run` dispatch lands;
    /// no consumer reads it yet, so it does not affect any CLI exit code
    /// today. `None` for every other response.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub exit_code: Option<u8>,

    // --- Common payload ---
    /// Result value (eval and the `{value, _}` ops: nav, browse, tracing).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub value: Option<serde_json::Value>,

    /// Optional type tag for `value` on eval results (BT-4912): `string`,
    /// `integer`, `float`, `boolean`, `nil`, `symbol`, `character`, `list`,
    /// `block`, `actor`, `class`, `error` or `object`. Additive:
    /// absent from older servers and from ops that do not classify their
    /// value. Clients that colour a value prefer it over inspecting the
    /// rendered text. Only the top-level value is tagged; list elements are
    /// not.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub value_type: Option<String>,

    /// Captured stdout from evaluation.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub output: Option<String>,

    /// Legacy error message field.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub message: Option<String>,

    /// Error message (current protocol).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error: Option<String>,

    /// The error's kind on an error reply (BT-5802): the `#beamtalk_error{}`
    /// kind, such as `selector_not_found` or `class_not_found`, so a client
    /// can tell refusals apart without matching [`Self::error`]'s text. An
    /// unrecognised reason is the generic `internal_error`. Absent from
    /// servers that predate it. Read it through [`Self::error_kind`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error_kind: Option<String>,

    /// `true` on the `interrupted` reply to a request whose install had
    /// already committed when the `interrupt` arrived (BT-5928, ADR 0157): the
    /// edit landed despite the interrupt. Absent otherwise, and from servers
    /// that predate it. Read it through [`Self::edit_landed`].
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub edit_landed: Option<bool>,

    /// The raised exception's complete stack, innermost first (error
    /// responses, ADR 0139 decision 4). Every frame carries both forms and a
    /// `hidden` flag; hidden frames are present, not removed.
    #[serde(
        default,
        deserialize_with = "deserialize_frames_leniently",
        skip_serializing_if = "Option::is_none"
    )]
    pub frames: Option<Vec<StackFrameInfo>>,

    // --- Load operations ---
    /// Loaded class names (eval/load-file/load-source/load-project).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub classes: Option<Vec<String>>,

    /// Class info list with metadata (list-classes op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub class_list: Option<Vec<ClassInfo>>,

    // --- Actor operations ---
    /// Actor list (actors op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub actors: Option<Vec<ActorInfo>>,

    // --- Session operations ---
    /// Session list (sessions op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub sessions: Option<Vec<SessionInfo>>,

    // --- Completion ---
    /// Completion suggestions (complete op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub completions: Option<Vec<String>>,

    // --- Actor state ---
    /// Actor state (inspect op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub state: Option<serde_json::Value>,

    // --- Diagnostics ---
    /// Compilation warnings — message strings only. Kept as plain strings so
    /// a client that predates [`Self::warning_details`] keeps working; read
    /// warnings through [`Self::warning_entries`] to get their hints too.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub warnings: Option<Vec<String>>,

    /// The same warnings as [`Self::warnings`], in the same order, each with
    /// its diagnostic hint as a separate field (BT-4449). The server sends
    /// this only when at least one warning has a hint.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub warning_details: Option<Vec<Warning>>,

    /// Line number (1-based) of a compile error in the submitted snippet.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub line: Option<u32>,

    /// Hint text for a compile error, where available.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,

    // --- Documentation ---
    /// Documentation text (erlang-help op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub docs: Option<String>,

    // --- Codegen ---
    /// Generated Core Erlang source (show-codegen op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub core_erlang: Option<String>,

    // --- Load-project ---
    /// Per-file load errors (load-project op). Each entry is a structured map
    /// with at least `path`, `kind`, and `message` fields.
    #[serde(
        default,
        deserialize_with = "deserialize_null_as_empty_vec",
        skip_serializing_if = "Vec::is_empty"
    )]
    pub errors: Vec<serde_json::Value>,

    /// Incremental load summary (load-project op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub summary: Option<String>,

    // --- Test operations ---
    /// Test results (test / test-all ops).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub results: Option<serde_json::Value>,

    // --- Tracing (ADR 0069) ---
    /// Per-statement trace steps (eval with trace=true).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub steps: Option<Vec<serde_json::Value>>,

    // --- Server / discovery ---
    /// Supported operations and protocol info (describe op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ops: Option<serde_json::Value>,

    /// What the server offers an `auth` message to opt in to (describe op,
    /// BT-5933): `{"request_jobs": true}` means per-request jobs are available.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub capabilities: Option<serde_json::Value>,

    /// Protocol and language versions (describe op).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub versions: Option<serde_json::Value>,
}

impl ReplResponse {
    /// Every warning in this response, with its hint when it has one:
    /// [`Self::warning_details`] when the server sent it, otherwise
    /// [`Self::warnings`] as hint-less entries.
    #[must_use]
    pub fn warning_entries(&self) -> Vec<Warning> {
        if let Some(details) = &self.warning_details {
            return details.clone();
        }
        self.warnings
            .iter()
            .flatten()
            .map(|message| Warning {
                message: message.clone(),
                hint: None,
            })
            .collect()
    }

    /// Check if this is an error response (either legacy or current format).
    pub fn is_error(&self) -> bool {
        if self.response_type.as_deref() == Some("error") {
            return true;
        }
        if let Some(ref status) = self.status {
            return status.iter().any(|s| s == "error");
        }
        false
    }

    /// Check if the response contains a test failure (`"test-error"` status).
    pub fn has_test_error(&self) -> bool {
        if let Some(ref status) = self.status {
            return status.iter().any(|s| s == "test-error");
        }
        false
    }

    /// Get the error message (either legacy `message` or current `error` field).
    ///
    /// Falls back to the first `errors[].message` entry when neither top-level
    /// field is set — this matches load-project responses which surface
    /// per-file failures only via the `errors` list.
    pub fn error_message(&self) -> Option<&str> {
        if let Some(ref msg) = self.message {
            return Some(msg.as_str());
        }
        if let Some(ref err) = self.error {
            return Some(err.as_str());
        }
        self.errors
            .iter()
            .find_map(|e| e.get("message").and_then(serde_json::Value::as_str))
    }

    /// The kind of the error this reply carries (BT-5802), e.g.
    /// `selector_not_found`: `None` on a success and on an error the server
    /// sent no kind for.
    #[must_use]
    pub fn error_kind(&self) -> Option<&str> {
        if self.is_error() {
            self.error_kind.as_deref()
        } else {
            None
        }
    }

    /// Whether this error reply says the edit landed despite the interrupt
    /// (BT-5928). The `error` text says so too; this is the machine-readable
    /// form for a client that renders the notice itself.
    #[must_use]
    pub fn edit_landed(&self) -> bool {
        self.is_error() && self.edit_landed == Some(true)
    }

    /// Whether this is a `selector_not_found` refusal (BT-5802): the
    /// `remove-method` reply an `ifAbsent:` fallback answers, which MCP's
    /// `remove_method` and the LSP's `beamtalk.removeMethod` both run on it.
    #[must_use]
    pub fn is_selector_not_found(&self) -> bool {
        self.error_kind() == Some("selector_not_found")
    }

    /// Get the result value as a formatted string.
    ///
    /// For JSON string values, returns the string content without quotes.
    /// For other JSON values, returns the JSON serialization.
    /// For `None`, returns an empty string.
    pub fn value_string(&self) -> String {
        match &self.value {
            Some(serde_json::Value::String(s)) => s.clone(),
            Some(v) => v.to_string(),
            None => String::new(),
        }
    }

    /// The value as a JSON document of raw data, for tools whose reply is
    /// parsed by a client (BT-6219).
    ///
    /// A List arrives as a JSON array whose elements are printed text
    /// (`"\"a\""`, `"#foo"`; BT-6224). This undoes the printing: a quoted
    /// String element becomes the String, a Symbol element its bare name, so
    /// `#("stdlib")` is `["stdlib"]` again. An element that is not printed
    /// (a raw name, a number) is left as it is. Every non-List value answers
    /// [`value_string`](Self::value_string); a top-level Symbol (`#foo`,
    /// BT-6228; `#'foo bar'`, BT-6247) answers its raw name.
    #[must_use]
    pub fn value_json_string(&self) -> String {
        match &self.value {
            Some(v @ serde_json::Value::Array(_)) => unprint_elements(v).to_string(),
            // BT-6228: a top-level Symbol arrives as `#foo`; a JSON-document
            // tool wants the raw name.
            Some(serde_json::Value::String(s)) if self.value_type.as_deref() == Some("symbol") => {
                unquote_symbol_name(s.strip_prefix('#').unwrap_or(s))
            }
            _ => self.value_string(),
        }
    }

    /// The value as the REPL displays it (BT-6223, BT-6224).
    ///
    /// Differs from [`value_string`](Self::value_string) only for a List: the
    /// wire carries it as a JSON array whose elements are already their
    /// printed text, so this renders `#(72, 105)` / `#("a", "b")` — the form
    /// that pastes back as a literal — instead of the JSON text.
    #[must_use]
    pub fn display_value(&self) -> String {
        match &self.value {
            Some(v @ serde_json::Value::Array(_)) => crate::format::format_value_typed(
                v,
                self.value_type.as_deref(),
                crate::format::OutputMode::Plain,
            )
            .to_string(),
            _ => self.value_string(),
        }
    }
}

/// The raw name of a Symbol literal's text after its `#` (BT-6247):
/// `foo` stays `foo`; the quoted spelling `'foo bar'` (with `''` for a quote)
/// becomes `foo bar`.
fn unquote_symbol_name(name: &str) -> String {
    match name.strip_prefix('\'').and_then(|r| r.strip_suffix('\'')) {
        Some(inner) => inner.replace("''", "'"),
        None => name.to_string(),
    }
}

/// Reverse the REPL's element printing (ADR 0138 spelling) for one JSON value.
fn unprint_elements(v: &serde_json::Value) -> serde_json::Value {
    match v {
        serde_json::Value::Array(items) => {
            serde_json::Value::Array(items.iter().map(unprint_elements).collect())
        }
        serde_json::Value::String(s) => serde_json::Value::String(unprint_string(s)),
        other => other.clone(),
    }
}

/// `"a""b"` is `a"b`; `#foo` is `foo`; anything else is already raw.
fn unprint_string(s: &str) -> String {
    if let Some(inner) = s.strip_prefix('"').and_then(|r| r.strip_suffix('"')) {
        let mut out = String::with_capacity(inner.len());
        let mut chars = inner.chars().peekable();
        while let Some(c) = chars.next() {
            match (c, chars.peek().copied()) {
                ('"', Some('"')) => {
                    chars.next();
                    out.push('"');
                }
                ('\\', Some(esc @ ('{' | '\\'))) => {
                    chars.next();
                    out.push(esc);
                }
                ('\\', Some('n')) => {
                    chars.next();
                    out.push('\n');
                }
                ('\\', Some('r')) => {
                    chars.next();
                    out.push('\r');
                }
                ('\\', Some('t')) => {
                    chars.next();
                    out.push('\t');
                }
                ('\\', Some('0')) => {
                    chars.next();
                    out.push('\0');
                }
                _ => out.push(c),
            }
        }
        out
    } else if let Some(name) = s.strip_prefix('#')
        && !name.is_empty()
        && !name.starts_with('(')
        && !name.starts_with('{')
    {
        unquote_symbol_name(name)
    } else {
        s.to_string()
    }
}

/// `frames` is diagnostic data: an off-shape frame must not stop the primary
/// error from decoding, so any decode failure yields `None`.
fn deserialize_frames_leniently<'de, D>(d: D) -> Result<Option<Vec<StackFrameInfo>>, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let value = Option::<serde_json::Value>::deserialize(d)?;
    Ok(value.and_then(|v| serde_json::from_value(v).ok()))
}

/// One structured stack frame (ADR 0139, decision 4): the display string and
/// the raw MFA side by side. The key set is pinned to
/// `tests/repl-protocol/frame_fields.json`, which the Erlang
/// `beamtalk_stack_frame:structured_frame/1` is checked against too.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize)]
pub struct StackFrameInfo {
    /// The shared renderer's text, e.g. `Counter>>increment (counter.bt:12)`.
    pub display: String,
    /// Raw Erlang module, `None` when the frame has none.
    pub module: Option<String>,
    /// Raw Erlang function, `None` when the frame has none.
    pub function: Option<String>,
    /// Raw arity.
    pub arity: u32,
    /// Display path of the source file, when known.
    pub file: Option<String>,
    /// Source line, when known.
    pub line: Option<u32>,
    /// `true` when the frame is collapsed out of default traces.
    pub hidden: bool,
}

impl StackFrameInfo {
    /// The raw `module:function/arity`, when the frame has a module and function.
    #[must_use]
    pub fn raw_mfa(&self) -> Option<String> {
        Some(format!(
            "{}:{}/{}",
            self.module.as_deref()?,
            self.function.as_deref()?,
            self.arity
        ))
    }

    /// The raw-output line for this frame: the display name with the raw MFA
    /// beside it, `Counter>>increment (counter.bt:12)  [bt@counter:__method_increment/1]`
    /// (the text the Erlang `beamtalk_stack_frame:format_frame_raw/1` renders;
    /// both are checked against `tests/repl-protocol/raw_frame_lines.json`).
    /// A frame with no raw MFA shows the display name alone.
    #[must_use]
    pub fn display_raw(&self) -> String {
        match self.raw_mfa() {
            Some(raw) => format!("{}  [{raw}]", self.display),
            None => self.display.clone(),
        }
    }
}

/// The `--raw-mfa` listing of an error reply's complete stack: one `  at ` line
/// per frame, hidden ones included. Empty when the reply carries no frames.
#[must_use]
pub fn render_raw_frames(frames: &[StackFrameInfo]) -> Vec<String> {
    frames
        .iter()
        .map(|f| format!("  at {}", f.display_raw()))
        .collect()
}

/// What `beamtalk run --connect` prints after an uncaught error's message, the
/// client-side twin of what the script-mode harness prints
/// (`beamtalk_script_harness:raw_trace/3`): with `raw_mfa`, the complete stack as
/// [`render_raw_frames`] lists it; without, the visible frames in display form
/// and, when some were left out, `(N frames hidden; --raw-mfa shows all)` (the
/// text of `beamtalk_stack_frame:hidden_note/1`). Empty when there are no frames.
#[must_use]
pub fn render_run_error_frames(frames: &[StackFrameInfo], raw_mfa: bool) -> Vec<String> {
    if raw_mfa {
        return render_raw_frames(frames);
    }
    let mut lines: Vec<String> = frames
        .iter()
        .filter(|f| !f.hidden)
        .map(|f| format!("  at {}", f.display))
        .collect();
    let hidden = frames.iter().filter(|f| f.hidden).count();
    if hidden > 0 {
        let noun = if hidden == 1 { "frame" } else { "frames" };
        lines.push(format!("  ({hidden} {noun} hidden; --raw-mfa shows all)"));
    }
    lines
}

/// What a REPL client prints after an error reply that carries frames
/// (`:raw-mfa`, ADR 0139 decision 4): with the session's raw option on, the
/// complete stack as [`render_raw_frames`] lists it; off, a one-line notice that
/// the frames were left out and how to see them. Empty when there are no
/// frames. The one definition, shared by `beamtalk repl` and the REPL-protocol
/// test client, so neither can drift from the other.
#[must_use]
pub fn render_repl_error_frames(frames: &[StackFrameInfo], raw_mfa: bool) -> Vec<String> {
    if raw_mfa {
        return render_raw_frames(frames);
    }
    // The default display lists no frames, so every one of them is left out.
    let n = frames.len();
    if n == 0 {
        return Vec::new();
    }
    let noun = if n == 1 { "frame" } else { "frames" };
    vec![format!("({n} {noun} hidden; :raw-mfa shows all)")]
}

/// One compilation warning with its optional hint (`warning_details` entry).
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize)]
pub struct Warning {
    /// The warning message (also listed in the response's `warnings`).
    pub message: String,
    /// The diagnostic's hint, e.g. `missing: class defaultPort`.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
}

/// Information about a running actor, deserialized from REPL JSON.
#[derive(Debug, Deserialize, Serialize)]
pub struct ActorInfo {
    /// Erlang process identifier string (e.g., `"<0.123.0>"`).
    pub pid: String,
    /// Beamtalk class name of the actor (e.g., `"Counter"`).
    pub class: String,
    /// Source module the actor was compiled from.
    pub module: String,
    /// Unix timestamp (seconds) when the actor was spawned; `None` for an actor
    /// that never recorded a start time (a `native:` actor, e.g. `TranscriptStream`).
    #[serde(default)]
    pub spawned_at: Option<i64>,
    /// `true` for an actor the runtime started itself (e.g. `TranscriptStream`).
    /// The wire omits the key for a user actor.
    #[serde(default)]
    pub system: bool,
}

/// Class information from the list-classes op.
#[derive(Debug, Deserialize, Serialize)]
pub struct ClassInfo {
    /// Class name (e.g., `"String"`).
    pub name: String,
    /// Superclass name (e.g., `"Value"`) or `null` for root classes.
    pub superclass: Option<String>,
    /// One-line class description, or `null` if undocumented.
    pub doc: Option<String>,
    /// Whether the class is sealed (cannot be subclassed).
    pub sealed: bool,
    /// Whether the class is abstract (cannot be instantiated directly).
    #[serde(rename = "abstract")]
    pub is_abstract: bool,
    /// Whether the class is internal to its package (ADR 0071). The server
    /// always sends it; a missing key reads as `false`.
    #[serde(default)]
    pub internal: bool,
    /// Absolute path of the file the class was compiled from, or `None` for a
    /// class with no source file (built at run time, or a bootstrap class).
    #[serde(default)]
    pub source_file: Option<String>,
    /// Number of live actors spawned from this class's module. The server
    /// always sends it; the VS Code Workspace Explorer shows it.
    #[serde(default)]
    pub actor_count: Option<u32>,
    /// Where the class's source comes from: `stdlib`, `project` or
    /// `dependency` (the System Browser's `browse-classes` classifier). `None`
    /// from a server that predates the field.
    #[serde(default)]
    pub source_origin: Option<String>,
}

/// Information about an active REPL session, deserialized from REPL JSON.
#[derive(Debug, Deserialize, Serialize)]
pub struct SessionInfo {
    /// Unique session identifier.
    pub id: String,
    /// How many shells are connected to the session (BT-5768). Absent from a
    /// node that predates joining.
    #[serde(default)]
    pub connections: Option<u64>,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn session_info_reads_the_connection_count() {
        let with: SessionInfo =
            serde_json::from_str(r#"{"id":"session_1_ab","connections":2}"#).unwrap();
        assert_eq!(with.connections, Some(2));
        // A node that predates joining sends no count.
        let without: SessionInfo = serde_json::from_str(r#"{"id":"session_1_ab"}"#).unwrap();
        assert_eq!(without.connections, None);
    }

    #[test]
    fn deserialize_success_response() {
        let json = r#"{"id":"msg-001","value":42,"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(!resp.is_error());
        assert_eq!(resp.value_string(), "42");
        assert_eq!(resp.id.as_deref(), Some("msg-001"));
    }

    #[test]
    fn error_response_decodes_frames_with_both_forms() {
        let json = r#"{"error":"boom","status":["done","error"],"frames":[
            {"display":"Counter>>increment (counter.bt:12)","module":"bt@counter",
             "function":"increment","arity":2,"file":"counter.bt","line":12,"hidden":false},
            {"display":"gen_server:try_handle_call/4","module":"gen_server",
             "function":"try_handle_call","arity":4,"file":null,"line":null,"hidden":true}]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        let frames = resp.frames.expect("frames");
        assert_eq!(frames.len(), 2);
        assert_eq!(frames[0].display, "Counter>>increment (counter.bt:12)");
        assert_eq!(
            frames[0].raw_mfa().as_deref(),
            Some("bt@counter:increment/2")
        );
        assert!(!frames[0].hidden);
        assert!(frames[1].hidden, "hidden frames are kept, flagged");
        assert_eq!(frames[1].line, None);
    }

    #[test]
    fn raw_rendering_puts_the_raw_mfa_beside_the_display_name() {
        let json = r#"{"error":"boom","status":["done","error"],"frames":[
            {"display":"Counter>>increment (counter.bt:12)","module":"bt@counter","function":"increment","arity":1,"file":"counter.bt","line":12,"hidden":false},
            {"display":"gen_server:loop/7","module":"gen_server","function":"loop","arity":7,"file":null,"line":null,"hidden":true},
            {"display":"?","module":null,"function":null,"arity":0,"file":null,"line":null,"hidden":true}
        ]}"#;
        let frames = serde_json::from_str::<ReplResponse>(json)
            .expect("decodes")
            .frames
            .expect("frames");
        assert_eq!(
            render_raw_frames(&frames),
            vec![
                "  at Counter>>increment (counter.bt:12)  [bt@counter:increment/1]",
                "  at gen_server:loop/7  [gen_server:loop/7]",
                "  at ?",
            ]
        );
    }

    /// BT-4835: `run --connect` prints the visible frames by default, naming the
    /// hidden ones with the same notice the script-mode harness prints.
    #[test]
    fn render_run_error_frames_lists_visible_frames_and_notice() {
        let json = r#"{"id":"x","status":["error"],"error":"boom","frames":[
            {"display":"Counter>>increment (counter.bt:12)","module":"bt@counter","function":"increment","arity":1,"file":"counter.bt","line":12,"hidden":false},
            {"display":"gen_server:loop/7","module":"gen_server","function":"loop","arity":7,"file":null,"line":null,"hidden":true},
            {"display":"proc_lib:init_p/3","module":"proc_lib","function":"init_p","arity":3,"file":null,"line":null,"hidden":true}
        ]}"#;
        let frames = serde_json::from_str::<ReplResponse>(json)
            .expect("decodes")
            .frames
            .expect("frames");
        assert_eq!(
            render_run_error_frames(&frames, false),
            vec![
                "  at Counter>>increment (counter.bt:12)",
                "  (2 frames hidden; --raw-mfa shows all)",
            ]
        );
        assert_eq!(
            render_run_error_frames(&frames[..2], false).last().unwrap(),
            "  (1 frame hidden; --raw-mfa shows all)"
        );
        assert_eq!(
            render_run_error_frames(&frames, true),
            render_raw_frames(&frames)
        );
        assert!(render_run_error_frames(&[], false).is_empty());
    }

    #[test]
    fn repl_error_frames_list_everything_raw_or_name_the_switch() {
        let frame = |display: &str, module: &str| StackFrameInfo {
            display: display.to_string(),
            module: Some(module.to_string()),
            function: Some("f".to_string()),
            arity: 1,
            file: None,
            line: None,
            hidden: false,
        };
        let frames = vec![
            frame("Counter>>f", "bt@counter"),
            frame("lists:f/1", "lists"),
        ];
        // Raw on: the same listing as `--raw-mfa`.
        assert_eq!(
            render_repl_error_frames(&frames, true),
            render_raw_frames(&frames)
        );
        // Raw off: one notice, pluralised, and nothing for an empty stack.
        assert_eq!(
            render_repl_error_frames(&frames, false),
            vec!["(2 frames hidden; :raw-mfa shows all)"]
        );
        assert_eq!(
            render_repl_error_frames(&frames[..1], false),
            vec!["(1 frame hidden; :raw-mfa shows all)"]
        );
        assert!(render_repl_error_frames(&[], false).is_empty());
        assert!(render_repl_error_frames(&[], true).is_empty());
    }

    #[test]
    fn off_shape_frames_do_not_lose_the_error() {
        let json = r#"{"error":"boom","status":["done","error"],"frames":[{"display":7}]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.error.as_deref(), Some("boom"));
        assert!(resp.frames.is_none());
    }

    #[test]
    fn error_response_without_frames_decodes() {
        let resp: ReplResponse =
            serde_json::from_str(r#"{"error":"x","status":["done","error"]}"#).unwrap();
        assert!(resp.frames.is_none());
    }

    /// `render_run_error_frames` prints the notice `beamtalk_stack_frame:hidden_note/1`
    /// builds, through `tests/repl-protocol/hidden_note_lines.json`.
    #[test]
    fn hidden_note_matches_shared_fixture() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("tests/repl-protocol/hidden_note_lines.json");
        let raw = std::fs::read_to_string(&path).expect("read hidden_note_lines.json");
        let fixture: serde_json::Value = serde_json::from_str(&raw).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let hidden = usize::try_from(case["hidden"].as_u64().unwrap()).unwrap();
            let frames: Vec<StackFrameInfo> = (0..hidden)
                .map(|_| StackFrameInfo {
                    display: "gen_server:loop/7".into(),
                    module: Some("gen_server".into()),
                    function: Some("loop".into()),
                    arity: 7,
                    file: None,
                    line: None,
                    hidden: true,
                })
                .collect();
            let lines = render_run_error_frames(&frames, false);
            assert_eq!(lines, vec![format!("  {}", case["note"].as_str().unwrap())]);
        }
    }

    /// `display_raw` and `beamtalk_stack_frame:format_frame_raw/1` render the
    /// same lines, through `tests/repl-protocol/raw_frame_lines.json`.
    #[test]
    fn display_raw_matches_shared_fixture() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("tests/repl-protocol/raw_frame_lines.json");
        let raw = std::fs::read_to_string(&path).expect("read raw_frame_lines.json");
        let fixture: serde_json::Value = serde_json::from_str(&raw).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let frame = StackFrameInfo {
                display: case["display"].as_str().unwrap().into(),
                module: Some(case["module"].as_str().unwrap().into()),
                function: Some(case["function"].as_str().unwrap().into()),
                arity: u32::try_from(case["arity"].as_u64().unwrap()).unwrap(),
                file: None,
                line: None,
                hidden: false,
            };
            assert_eq!(frame.display_raw(), case["raw_line"].as_str().unwrap());
        }
    }

    #[test]
    fn changelog_warnings_reads_value_warnings() {
        let value = serde_json::json!({"path": "src/x.bt", "warnings": ["w1", "w2"]});
        assert_eq!(changelog_warnings(Some(&value)), vec!["w1", "w2"]);
        assert!(changelog_warnings(Some(&serde_json::json!({"path": "p"}))).is_empty());
        assert!(changelog_warnings(None).is_empty());
        assert!(lint_findings(Some(&value)).is_empty());
        let value = serde_json::json!({"lints": ["Lint: l1"]});
        assert_eq!(lint_findings(Some(&value)), vec!["Lint: l1"]);
    }

    #[test]
    fn if_absent_expression_is_a_block_closed_on_its_own_line() {
        assert_eq!(if_absent_expression(""), "[\n] value");
        assert_eq!(if_absent_expression("// none"), "[// none\n] value");
        assert_eq!(if_absent_expression("\"gone\""), "[\"gone\"\n] value");
    }

    /// The serialised top-level key set of `ReplResponse` is the `rust_keys`
    /// list in `tests/repl-protocol/response_keys.json`, which the Erlang
    /// encoders are checked against in `beamtalk_repl_protocol_tests`. The
    /// struct literal names every field, so adding one fails to compile here
    /// until the fixture is updated too.
    #[test]
    fn repl_response_keys_match_shared_fixture() {
        let json = serde_json::json!({});
        let response = ReplResponse {
            response_type: Some(String::new()),
            id: Some(String::new()),
            session: Some(String::new()),
            status: Some(vec![]),
            exit_code: Some(0),
            value: Some(json.clone()),
            value_type: Some(String::new()),
            output: Some(String::new()),
            message: Some(String::new()),
            error: Some(String::new()),
            error_kind: Some(String::new()),
            edit_landed: Some(true),
            frames: Some(vec![]),
            classes: Some(vec![]),
            class_list: Some(vec![]),
            actors: Some(vec![]),
            sessions: Some(vec![]),
            completions: Some(vec![]),
            state: Some(json.clone()),
            warnings: Some(vec![]),
            warning_details: Some(vec![]),
            line: Some(0),
            hint: Some(String::new()),
            docs: Some(String::new()),
            core_erlang: Some(String::new()),
            errors: vec![json.clone()],
            summary: Some(String::new()),
            results: Some(json.clone()),
            steps: Some(vec![]),
            ops: Some(json.clone()),
            versions: Some(json.clone()),
            capabilities: Some(json),
        };
        let serialised = serde_json::to_value(&response).unwrap();
        let mut actual: Vec<String> = serialised.as_object().unwrap().keys().cloned().collect();
        actual.sort();

        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("tests/repl-protocol/response_keys.json");
        let raw = std::fs::read_to_string(&path).expect("read response_keys.json");
        let fixture: serde_json::Value = serde_json::from_str(&raw).unwrap();
        let mut expected: Vec<String> = fixture["rust_keys"]
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v.as_str().unwrap().to_owned())
            .collect();
        expected.sort();
        assert_eq!(actual, expected);
    }

    /// The Rust frame type and `beamtalk_stack_frame:structured_frame/1` agree
    /// on the key set through `tests/repl-protocol/frame_fields.json`.
    #[test]
    fn stack_frame_info_keys_match_shared_fixture() {
        let path = beamtalk_workspace::cargo_workspace_root!()
            .join("tests/repl-protocol/frame_fields.json");
        let raw = std::fs::read_to_string(&path).expect("read frame_fields.json");
        let fixture: serde_json::Value = serde_json::from_str(&raw).unwrap();
        let mut expected: Vec<String> = fixture["frame_fields"]
            .as_array()
            .unwrap()
            .iter()
            .map(|v| v.as_str().unwrap().to_owned())
            .collect();
        expected.sort();
        let frame = StackFrameInfo {
            display: "x".into(),
            module: None,
            function: None,
            arity: 0,
            file: None,
            line: None,
            hidden: false,
        };
        let value = serde_json::to_value(&frame).unwrap();
        let mut actual: Vec<String> = value.as_object().unwrap().keys().cloned().collect();
        actual.sort();
        assert_eq!(actual, expected);
    }

    #[test]
    fn warning_entries_fall_back_to_plain_warnings() {
        let json = r#"{"value":1,"warnings":["a","b"],"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(
            resp.warning_entries(),
            vec![
                Warning {
                    message: "a".to_string(),
                    hint: None
                },
                Warning {
                    message: "b".to_string(),
                    hint: None
                },
            ]
        );
    }

    #[test]
    fn warning_entries_prefer_warning_details_with_hints() {
        // BT-4449: `warnings` stays message strings for old clients;
        // `warning_details` carries the hint.
        let json = r#"{"value":1,"warnings":["m","n"],
            "warning_details":[{"message":"m","hint":"h"},{"message":"n"}],
            "status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(
            resp.warnings.as_deref(),
            Some(&["m".to_string(), "n".to_string()][..])
        );
        assert_eq!(
            resp.warning_entries(),
            vec![
                Warning {
                    message: "m".to_string(),
                    hint: Some("h".to_string())
                },
                Warning {
                    message: "n".to_string(),
                    hint: None
                },
            ]
        );
    }

    #[test]
    fn deserialize_error_response() {
        let json =
            r#"{"id":"msg-001","error":"Undefined variable: foo","status":["done","error"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(resp.is_error());
        assert_eq!(resp.error_message(), Some("Undefined variable: foo"));
    }

    #[test]
    fn deserialize_legacy_error() {
        let json = r#"{"type":"error","message":"Something went wrong"}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(resp.is_error());
        assert_eq!(resp.error_message(), Some("Something went wrong"));
    }

    #[test]
    fn deserialize_script_exit_response() {
        // A connected-session `Program exit: 5` — a `done` reply (not an
        // error) carrying the POSIX exit status the CLI adopts.
        let json = r#"{"id":"msg-008","value":null,"status":["done"],"exit_code":5}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(!resp.is_error());
        assert_eq!(resp.exit_code, Some(5));
    }

    #[test]
    fn exit_code_absent_on_ordinary_response() {
        let json = r#"{"id":"msg-009","value":42,"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.exit_code, None);
    }

    #[test]
    fn deserialize_actors() {
        let json = r#"{"id":"msg-003","actors":[{"pid":"<0.123.0>","class":"Counter","module":"counter","spawned_at":1234567890}],"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        let actors = resp.actors.unwrap();
        assert_eq!(actors.len(), 1);
        assert_eq!(actors[0].class, "Counter");
        assert_eq!(actors[0].pid, "<0.123.0>");
        assert_eq!(actors[0].spawned_at, Some(1_234_567_890));
        assert!(!actors[0].system);
    }

    #[test]
    fn deserialize_system_actor_with_null_start_time() {
        let json = r#"{"id":"msg-003","actors":[{"pid":"<0.5.0>","class":"TranscriptStream","module":"beamtalk_transcript_stream","spawned_at":null,"system":true}],"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        let actors = resp.actors.unwrap();
        assert_eq!(actors[0].spawned_at, None);
        assert!(actors[0].system);
    }

    #[test]
    fn deserialize_null_errors_as_empty() {
        let json = r#"{"id":"msg-004","errors":null,"status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(resp.errors.is_empty());
    }

    #[test]
    fn test_error_status() {
        let json = r#"{"id":"msg-005","results":{},"status":["done","test-error"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert!(!resp.is_error());
        assert!(resp.has_test_error());
    }

    #[test]
    fn value_string_for_string_value() {
        let json = r#"{"id":"msg-006","value":"hello","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.value_string(), "hello");
    }

    #[test]
    fn display_value_renders_a_list_as_a_literal_bt_6223_bt_6224() {
        let json = r##"{"id":"m","value":["\"a\"","#foo",72,[105]],"value_type":"list","status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "#(\"a\", #foo, 72, #(105))");
        let json = r#"{"id":"m","value":[72,105],"value_type":"list","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "#(72, 105)");
        let json = r#"{"id":"m","value":[],"value_type":"list","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "#()");
        let json = r#"{"id":"m","value":"\"x\"","value_type":"string","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "\"x\"");
    }

    #[test]
    fn value_json_string_unprints_list_elements_bt_6219() {
        let json = r##"{"id":"m","value":["\"stdlib\"","#foo","raw",1,["\"a\"\"b\""]],"status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(
            resp.value_json_string(),
            r#"["stdlib","foo","raw",1,["a\"b"]]"#
        );
        let json = r#"{"id":"m","value":"hi","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.value_json_string(), "hi");
    }

    #[test]
    fn top_level_symbol_displays_with_hash_but_json_string_is_raw_bt_6228() {
        let json = r##"{"id":"m","value":"#foo","value_type":"symbol","status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "#foo");
        assert_eq!(resp.value_json_string(), "foo");
    }

    #[test]
    fn quoted_symbol_displays_quoted_and_json_string_is_raw_bt_6247() {
        let json = r##"{"id":"m","value":"#'foo bar'","value_type":"symbol","status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        // The display is the source literal; the JSON-document path is the name.
        assert_eq!(resp.display_value(), "#'foo bar'");
        assert_eq!(resp.value_json_string(), "foo bar");
        let json = r##"{"id":"m","value":"#'it''s'","value_type":"symbol","status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.display_value(), "#'it''s'");
        assert_eq!(resp.value_json_string(), "it's");
        // A Symbol inside a List unprints the same way.
        let json = r##"{"id":"m","value":["#'foo bar'","#foo"],"status":["done"]}"##;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.value_json_string(), r#"["foo bar","foo"]"#);
    }

    #[test]
    fn value_string_for_null_value() {
        let json = r#"{"id":"msg-007","status":["done"]}"#;
        let resp: ReplResponse = serde_json::from_str(json).unwrap();
        assert_eq!(resp.value_string(), "");
    }

    #[test]
    fn deserialize_class_info() {
        let json = r#"{"name":"String","superclass":"Value","doc":"A string","sealed":true,"abstract":false}"#;
        let info: ClassInfo = serde_json::from_str(json).unwrap();
        assert_eq!(info.name, "String");
        assert_eq!(info.superclass.as_deref(), Some("Value"));
        assert!(info.sealed);
        assert!(!info.is_abstract);
    }
}
