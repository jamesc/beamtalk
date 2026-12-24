// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `workspace/executeCommand` command identifiers, request-argument
//! validation, and translation of a command invocation into the
//! corresponding beamtalk-core tool expression.

use beamtalk_core::tool_expr::precheck_method_expr;
use beamtalk_repl_protocol::{Author, AuthorKind, FlushScope, RequestBuilder};

/// ADR 0082 Phase 3: LSP `workspace/executeCommand` identifiers
/// surfaced to clients. Most send a structured operation: `beamtalk.flush*` the
/// `flush` op, `beamtalk.saveClass` the `save-class` op (BT-5276) and
/// `beamtalk.removeMethod` the `remove-method` op (BT-5802). The others compile
/// to a Beamtalk expression for the `evaluate` op. Keep the names stable;
/// editors bind to them by string match.
pub(crate) const CMD_FLUSH: &str = "beamtalk.flush";
pub(crate) const CMD_FLUSH_CLASS: &str = "beamtalk.flush.class";
pub(crate) const CMD_FLUSH_FILE: &str = "beamtalk.flush.file";
pub(crate) const CMD_FLUSH_KIND: &str = "beamtalk.flush.kind";
pub(crate) const CMD_SAVE_CLASS: &str = "beamtalk.saveClass";
/// ADR 0105 Phase 3: the editor's "check before save" pre-save
/// advisory hook — compiles a pending method edit and reports would-be-stale
/// dependents without installing it. Non-blocking; the caller decides
/// whether/when to follow up with the real save (`compile:source:` via
/// whichever surface the editor uses for that).
pub(crate) const CMD_PRECHECK_METHOD: &str = "beamtalk.precheckMethod";
/// ADR 0105 Phase 3: the explicit whole-image re-check
/// (`Workspace recheckImage` / REPL `:recheck image`).
pub(crate) const CMD_RECHECK_IMAGE: &str = "beamtalk.recheckImage";
/// ADR 0112 Phase 4: remove a method from a class. Sends the `remove-method`
/// op, as MCP's `remove_method` tool does (BT-5802); an optional `ifAbsent`
/// argument is Beamtalk code evaluated when the reply is `selector_not_found`,
/// as `removeSelector:ifAbsent:` runs its block.
pub(crate) const CMD_REMOVE_METHOD: &str = "beamtalk.removeMethod";
/// All commands surfaced via `executeCommand`. Wired into
/// `ServerCapabilities::execute_command_provider` and used by the LSP→runtime
/// dispatch in [`Backend::execute_command`].
pub(crate) const BEAMTALK_LSP_COMMANDS: &[&str] = &[
    CMD_FLUSH,
    CMD_FLUSH_CLASS,
    CMD_FLUSH_FILE,
    CMD_FLUSH_KIND,
    CMD_SAVE_CLASS,
    CMD_PRECHECK_METHOD,
    CMD_RECHECK_IMAGE,
    CMD_REMOVE_METHOD,
];

/// The `ChangeLog` author of the LSP's editing ops, `beamtalk.saveClass`
/// (BT-5774) and `beamtalk.removeMethod` (BT-5802), so their entries are not
/// recorded as the default `repl`. Like LiveView's `liveview`, the bare surface
/// name, and `human`: the LSP cannot tell a person at an editor from a program
/// driving it.
const LSP_AUTHOR: Author<'static> = Author {
    name: "lsp",
    kind: AuthorKind::Human,
};

/// What an `executeCommand` invocation sends to the workspace: a Beamtalk
/// expression for the `eval` op, or a dedicated structured operation whose
/// parameters travel as values rather than as text spliced into source.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum CommandCall {
    /// Evaluate this Beamtalk expression.
    Eval(String),
    /// The `flush` op: `beamtalk.flush*`. The names travel as text, so a class
    /// that was removed can be named, as in `:flush` and MCP's `flush`. Holds
    /// the request.
    Flush(serde_json::Value),
    /// The `save-class` op (BT-5203, wired to the LSP by BT-5276): `beamtalk.saveClass`.
    SaveClass { source: String, path: String },
    /// The `remove-method` op (BT-5802): `beamtalk.removeMethod`. `if_absent`
    /// is the optional fallback code, evaluated (as a separate [`Self::Eval`])
    /// only when the reply is `selector_not_found`; see [`Self::fallback`].
    RemoveMethod {
        class: String,
        selector: String,
        if_absent: Option<String>,
    },
}

impl CommandCall {
    /// The REPL protocol request this call sends.
    pub(crate) fn request(&self) -> serde_json::Value {
        match self {
            Self::Eval(expr) => RequestBuilder::eval(expr),
            Self::Flush(request) => request.clone(),
            Self::SaveClass { source, path } => {
                RequestBuilder::save_class_by(source, path, LSP_AUTHOR)
            }
            Self::RemoveMethod {
                class, selector, ..
            } => RequestBuilder::remove_method_by(class, selector, LSP_AUTHOR),
        }
    }

    /// The call to send after this one answered `response`, if any: a
    /// `beamtalk.removeMethod` with an `ifAbsent` fallback evaluates it when the
    /// selector was absent. Any other reply, including every other refusal,
    /// stands as the command's result.
    pub(crate) fn fallback(&self, response: &beamtalk_repl_protocol::ReplResponse) -> Option<Self> {
        match self {
            Self::RemoveMethod {
                if_absent: Some(code),
                ..
            } if response.is_selector_not_found() => Some(Self::Eval(
                beamtalk_repl_protocol::if_absent_expression(code),
            )),
            _ => None,
        }
    }

    /// Whether the reply's warnings are in its value, as an operation's are.
    pub(crate) fn warns_in_value(&self) -> bool {
        !matches!(self, Self::Eval(_))
    }

    /// The op name, for error messages.
    pub(crate) fn op(&self) -> &'static str {
        match self {
            Self::Eval(_) => "eval",
            Self::Flush(_) => "flush",
            Self::SaveClass { .. } => "save-class",
            Self::RemoveMethod { .. } => "remove-method",
        }
    }
}

/// Map a `workspace/executeCommand` invocation to the call it sends:
/// `beamtalk.flush*` becomes the `flush` op, `beamtalk.saveClass` the
/// `save-class` op, `beamtalk.removeMethod` the `remove-method` op, every other
/// command the expression from [`build_command_expression`].
pub(crate) fn build_command_call(
    command: &str,
    arguments: &[serde_json::Value],
) -> std::result::Result<CommandCall, String> {
    if command == CMD_SAVE_CLASS {
        let source = expect_string_arg(arguments, 0, "source")?;
        let path = expect_string_arg(arguments, 1, "path")?;
        if source.is_empty() {
            return Err(format!("{CMD_SAVE_CLASS}: 'source' must not be empty"));
        }
        if path.is_empty() {
            return Err(format!("{CMD_SAVE_CLASS}: 'path' must not be empty"));
        }
        return Ok(CommandCall::SaveClass { source, path });
    }
    if command == CMD_REMOVE_METHOD {
        let class = expect_string_arg(arguments, 0, "class")?;
        validate_class_name(&class)?;
        let selector = expect_string_arg(arguments, 1, "selector")?;
        // Accepted with or without a leading '#', mirroring MCP's
        // `remove_method` tool so both surfaces agree on input shape.
        let selector = selector.strip_prefix('#').unwrap_or(&selector);
        beamtalk_core::source_analysis::validate_selector_input(selector)?;
        // Optional third argument: an `ifAbsent` fallback, Beamtalk code run
        // only on `selector_not_found`. Missing and explicit `null` are both
        // "no fallback" — some JSON-RPC clients pad positional arguments with
        // `null` rather than omitting the trailing slot.
        let if_absent = if matches!(arguments.get(2), None | Some(serde_json::Value::Null)) {
            None
        } else {
            Some(expect_string_arg(arguments, 2, "ifAbsent")?)
        };
        return Ok(CommandCall::RemoveMethod {
            class,
            selector: selector.to_string(),
            if_absent,
        });
    }
    if let Some(request) = flush_request(command, arguments)? {
        return Ok(CommandCall::Flush(request));
    }
    build_command_expression(command, arguments).map(CommandCall::Eval)
}

/// The request of a `beamtalk.flush*` command; `None` for another command.
fn flush_request(
    command: &str,
    arguments: &[serde_json::Value],
) -> std::result::Result<Option<serde_json::Value>, String> {
    let request = |scope| Ok(Some(RequestBuilder::flush(scope, false)));
    match command {
        CMD_FLUSH => {
            // No arguments: the whole pending set.
            if !arguments.is_empty() {
                return Err(format!(
                    "{CMD_FLUSH}: expected no arguments, got {}",
                    arguments.len()
                ));
            }
            request(FlushScope::All)
        }
        CMD_FLUSH_CLASS => {
            let class = expect_string_arg(arguments, 0, "class")?;
            validate_class_name(&class)?;
            request(FlushScope::Class(&class))
        }
        CMD_FLUSH_FILE => request(FlushScope::File(&expect_string_arg(arguments, 0, "file")?)),
        CMD_FLUSH_KIND => {
            let kind = expect_string_arg(arguments, 0, "kind")?;
            // Allow either bare `new-class` or `#'new-class'`.
            let bare = kind.strip_prefix('#').unwrap_or(&kind);
            let bare = bare.trim_matches('\'');
            if bare.is_empty()
                || !bare
                    .chars()
                    .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '_')
            {
                return Err(format!(
                    "{CMD_FLUSH_KIND}: 'kind' must be an identifier (letters, digits, '-' or '_'); got '{kind}'"
                ));
            }
            request(FlushScope::Kind(bare))
        }
        _ => Ok(None),
    }
}

/// ADR 0082 Phase 3: map a `workspace/executeCommand` invocation
/// to the Beamtalk expression that compiles to the same effect on the live
/// workspace. Delegates the actual expression construction to
/// `beamtalk_core::tool_expr`, the same shared builders `beamtalk-mcp`'s
/// typed tools call — a single implementation both surfaces call into (see
/// `beamtalk_core::tool_expr`'s module docs and unit tests for the enforcing
/// conformance suite).
///
/// Returns the expression string on success or a human-readable parameter
/// error on failure (which the LSP layer surfaces as `invalid_params`).
pub(crate) fn build_command_expression(
    command: &str,
    arguments: &[serde_json::Value],
) -> std::result::Result<String, String> {
    match command {
        CMD_PRECHECK_METHOD => {
            let class = expect_string_arg(arguments, 0, "class")?;
            validate_class_name(&class)?;
            let selector = expect_string_arg(arguments, 1, "selector")?;
            // Accepted with or without a leading '#', mirroring MCP's
            // `precheck_method` tool so both surfaces agree on input shape.
            let selector = selector.strip_prefix('#').unwrap_or(&selector);
            beamtalk_core::source_analysis::validate_selector_input(selector)?;
            let source = expect_string_arg(arguments, 2, "source")?;
            if source.is_empty() {
                return Err(format!("{CMD_PRECHECK_METHOD}: 'source' must not be empty"));
            }
            Ok(precheck_method_expr(&class, selector, &source))
        }
        CMD_RECHECK_IMAGE => {
            if !arguments.is_empty() {
                return Err(format!(
                    "{CMD_RECHECK_IMAGE}: expected no arguments, got {}",
                    arguments.len()
                ));
            }
            Ok("Workspace recheckImage".to_string())
        }
        _ => Err(format!("unknown LSP command: {command}")),
    }
}
/// Extract the i-th argument from an `executeCommand` invocation as a string.
/// LSP clients pack arguments as a `Vec<Value>`; we accept either a bare
/// JSON string or an object whose `name` field is the value the parameter
/// expects, to be friendly to both raw JSON-RPC callers and editors that wrap
/// arguments in objects.
pub(in crate::server) fn expect_string_arg(
    arguments: &[serde_json::Value],
    index: usize,
    name: &str,
) -> std::result::Result<String, String> {
    let value = arguments
        .get(index)
        .ok_or_else(|| format!("missing argument {index} ({name})"))?;
    match value {
        serde_json::Value::String(s) => Ok(s.clone()),
        serde_json::Value::Object(map) => {
            if let Some(serde_json::Value::String(s)) = map.get(name) {
                Ok(s.clone())
            } else {
                Err(format!(
                    "argument {index} must be a string or an object with a '{name}' string field"
                ))
            }
        }
        _ => Err(format!(
            "argument {index} ({name}) must be a string, got {value}"
        )),
    }
}
/// Validate that a class name argument is a Beamtalk identifier
/// (`PascalCase`, ASCII-only, underscores OK). Prevents an injection-shaped
/// argument like `"X. delete Workspace; X"` from being concatenated into an
/// expression. Tight on purpose — Beamtalk class names are a closed
/// alphabet.
pub(in crate::server) fn validate_class_name(name: &str) -> std::result::Result<(), String> {
    if beamtalk_core::source_analysis::is_valid_class_name(name) {
        return Ok(());
    }
    if name.is_empty() {
        return Err("class name must not be empty".to_string());
    }
    if !name.starts_with(|c: char| c.is_ascii_uppercase()) {
        return Err(format!(
            "class name '{name}' must start with an uppercase letter"
        ));
    }
    // is_valid_class_name returned false, name is non-empty with uppercase start,
    // so there must be at least one disallowed character.
    let c = name
        .chars()
        .find(|c| !(c.is_ascii_alphanumeric() || *c == '_'))
        .expect(
            "invariant: is_valid_class_name=false, non-empty, starts-uppercase → must have bad char",
        );
    Err(format!(
        "class name '{name}' contains invalid character '{c}' (allowed: letters, digits, underscore)"
    ))
}
