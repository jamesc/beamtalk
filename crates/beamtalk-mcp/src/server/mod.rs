// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! MCP server exposing beamtalk REPL operations as tools.
//!
//! **DDD Context:** Language Service / Interactive Development
//!
//! Uses the `rmcp` crate to implement an MCP server that wraps the
//! beamtalk REPL's JSON-over-TCP protocol, allowing any MCP-compatible
//! agent to interact with live beamtalk objects.
//!
//! Tool implementations live under [`tools`], one module per tool family,
//! each contributing an `impl BeamtalkMcp` block wired up via
//! `#[tool_router(router = ...)]`; [`BeamtalkMcp::tool_router`] below sums
//! them into the router `#[tool_handler]` dispatches through. Parameter
//! types live in [`params`]; the offline lint/diagnostic-summary analysis
//! pipeline lives in [`lint`].

use std::sync::Arc;

use rmcp::{
    RoleServer, ServerHandler,
    handler::server::{
        router::tool::{ToolRoute, ToolRouter},
        tool::ToolCallContext,
    },
    model::{
        CallToolRequestParams, CallToolResponse, CallToolResult, ContentBlock, Implementation,
        ServerCapabilities, ServerConfig,
    },
    service::RequestContext,
    tool_handler,
};

use beamtalk_repl_protocol::format::{self as fmt, Diagnostic as FmtDiagnostic, OutputMode};
use beamtalk_repl_protocol::handshake::{other_build_note, versions_of_note};

use crate::client::ReplClient;

mod lint;
mod others_text;
mod outputs;
mod params;
mod starting;
mod tools;

pub use starting::StartingMcp;

#[cfg(test)]
pub(crate) mod tests;

// Re-exported so `server::tests`'s `use super::*;` sees every tool-family
// helper flatly, exactly as it did when this was all one file — tests
// exercise these pure helpers directly, independent of which `tools::*`
// family module or `lint` owns them.
#[cfg(test)]
pub(crate) use beamtalk_core::source_analysis::{lex_with_eof, parse};
#[cfg(test)]
pub(crate) use lint::{compute_diagnostic_summary, run_lint_structured};
#[cfg(test)]
pub(crate) use params::*;
#[cfg(test)]
pub(crate) use rmcp::handler::server::wrapper::Parameters;
#[cfg(test)]
pub(crate) use tools::docs::compute_doc_method_categories;

/// MCP tool responses are plain text (no terminal escapes).
const MCP_OUTPUT_MODE: OutputMode = OutputMode::Plain;

/// Drop guard that logs MCP tool completion with duration and result status.
///
/// Defaults to `error` — callers must explicitly call [`mark_ok`] on the success
/// path so that early returns via `?`, `check_response!`, or `error_result()`
/// are correctly reported as errors.
struct ToolTimer {
    tool: &'static str,
    start: std::time::Instant,
    is_ok: bool,
}

impl ToolTimer {
    /// Start timing a tool call and log `"tool invoked"` with just the tool name.
    fn start(tool: &'static str) -> Self {
        tracing::debug!(tool, "tool invoked");
        Self::start_quiet(tool)
    }

    /// Start timing without logging, for handlers that log `"tool invoked"`
    /// themselves with extra argument fields.
    fn start_quiet(tool: &'static str) -> Self {
        Self {
            tool,
            start: std::time::Instant::now(),
            is_ok: false,
        }
    }

    fn mark_ok(&mut self) {
        self.is_ok = true;
    }

    /// Mark the call successful and return `text` as a single-block result.
    fn ok_text(&mut self, text: impl Into<String>) -> Result<CallToolResult, rmcp::ErrorData> {
        self.ok_parts(vec![ContentBlock::text(text.into())])
    }

    /// Mark the call successful and return `parts` as the result content.
    #[expect(
        clippy::unnecessary_wraps,
        reason = "returned directly from handlers, which return Result"
    )]
    fn ok_parts(&mut self, parts: Vec<ContentBlock>) -> Result<CallToolResult, rmcp::ErrorData> {
        self.mark_ok();
        Ok(CallToolResult::success(parts))
    }
}

/// Map a transport/client error into an MCP internal error.
trait InternalErr<T> {
    fn internal_err(self) -> Result<T, rmcp::ErrorData>;
}

impl<T, E: std::fmt::Display> InternalErr<T> for Result<T, E> {
    fn internal_err(self) -> Result<T, rmcp::ErrorData> {
        self.map_err(|e| rmcp::ErrorData::internal_error(e.to_string(), None))
    }
}

impl Drop for ToolTimer {
    #[allow(clippy::cast_possible_truncation)]
    fn drop(&mut self) {
        let elapsed_ms = self.start.elapsed().as_millis() as u64;
        let status = if self.is_ok { "ok" } else { "error" };
        tracing::debug!(tool = self.tool, elapsed_ms, status, "tool completed");
    }
}

/// MCP server backed by a beamtalk REPL connection.
#[derive(Clone)]
pub struct BeamtalkMcp {
    /// Shared REPL client used by all tool handlers.
    client: Arc<ReplClient>,
    /// The tools that need no workspace, and the path policy of all tools.
    offline: OfflineTools,
    /// The version of the workspace that a call has told of, if it is another one.
    told_version: Arc<std::sync::Mutex<Option<String>>>,
    /// The test runs that end with this server.
    own_runs: tools::test_runs::OwnRuns,
}

/// The tools that work without a workspace: `lint`, `diagnostic_summary`,
/// `search_examples` and `search_classes`. [`StartingMcp`] answers them also while the
/// workspace starts and when it can't, for example because the project doesn't compile.
#[derive(Clone)]
pub(crate) struct OfflineTools {
    /// Which filesystem paths the path-taking tools may name (BT-5070).
    path_policy: PathPolicy,
    /// The workspace, for the unsaved edits that `lint` can ask for. `None` in the copy that
    /// [`StartingMcp`] answers with, which passes such a call on.
    client: Option<Arc<ReplClient>>,
}

impl OfflineTools {
    /// Check a client-supplied path against the path policy, answering the
    /// canonical path or a tool error result to return as-is.
    pub(crate) fn confine_path(&self, path: &str) -> Result<String, CallToolResult> {
        self.path_policy
            .check(path)
            .map(|p| p.to_string_lossy().into_owned())
            .map_err(error_result)
    }

    pub(crate) fn tool_router() -> ToolRouter<Self> {
        Self::diagnostics_tool_router() + Self::search_tool_router()
    }
}

/// Which filesystem paths tool arguments may name (BT-5070).
///
/// `lint`, `diagnostic_summary`, `load_file`, `load_project`, `test` and
/// `export_traces` take paths from the MCP client. By default they must lie
/// inside the project root, so a prompt-injected agent cannot point them at
/// `~/.ssh` or write an export over an arbitrary file. The server is still
/// an authenticated local client running code through `evaluate` (ADR 0020);
/// this closes the gap between the typed file tools and that, not the
/// `evaluate` tool itself. `--allow-outside-project` opts out.
#[derive(Debug, Clone)]
pub enum PathPolicy {
    /// Paths must resolve (symlinks and `..` included) inside this root.
    Confined(std::path::PathBuf),
    /// No confinement.
    Unconfined,
}

impl PathPolicy {
    /// Confine to the project root discovered from the current directory.
    pub fn project_root_of_cwd() -> std::io::Result<Self> {
        let cwd = std::env::current_dir()?;
        match beamtalk_project::find_project_root(&cwd) {
            Some(root) => Self::confine_to_root(&root, dirs::home_dir().as_deref(), true),
            None => Self::confine_to_root(&cwd, dirs::home_dir().as_deref(), false),
        }
    }

    /// Confine to `root`, refusing a root that would expose far more than a
    /// project: the filesystem root or the user's home directory (BT-5174).
    /// `marked` says whether `root` carries a project marker; discovery falls
    /// back to the current directory when none exists, so launching from
    /// `$HOME`, or from a directory above it such as `/home`, `/Users` or
    /// `C:\Users`, would otherwise confine to every home in it (BT-5185). A
    /// real project that happens to contain the home directory (a hermetic
    /// `HOME` inside a checkout) is allowed. `home` is the platform home
    /// directory ([`dirs::home_dir`]: `HOME` on Unix, the profile folder on
    /// Windows), never `HOME` alone.
    fn confine_to_root(
        root: &std::path::Path,
        home: Option<&std::path::Path>,
        marked: bool,
    ) -> std::io::Result<Self> {
        let root = beamtalk_core::paths::canonicalize(root)?;
        let home = home.and_then(|h| beamtalk_core::paths::canonicalize(h).ok());
        let exposes_home = home
            .as_ref()
            .is_some_and(|h| *h == root || (!marked && h.starts_with(&root)));
        if root.parent().is_none() || exposes_home {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidInput,
                format!(
                    "no beamtalk project found: '{}' is the filesystem root, your home \
                     directory or a directory containing it, so file tools would not be \
                     confined to a project. Run beamtalk-mcp from inside a project (a \
                     directory with beamtalk.toml, .beamtalk or .git), or pass \
                     --allow-outside-project.",
                    root.display()
                ),
            ));
        }
        Ok(Self::Confined(root))
    }

    /// Resolve `path` (relative paths against the current directory) to a
    /// canonical path and check it against the policy. A path that does not
    /// exist yet (an export target) is judged by its canonical parent.
    pub fn check(&self, path: &str) -> Result<std::path::PathBuf, String> {
        use std::path::{Path, PathBuf};
        let raw = Path::new(path);
        let abs: PathBuf = if raw.is_absolute() {
            raw.to_path_buf()
        } else {
            std::env::current_dir()
                .map_err(|e| format!("cannot resolve '{path}': {e}"))?
                .join(raw)
        };
        // Canonicalize the longest existing prefix (resolving symlinks and
        // `..`), then append the not-yet-existing tail, which may not contain
        // `..`. So an export target or a mistyped path is judged by where it
        // would land, not refused for not existing.
        let mut existing = abs.as_path();
        let mut tail: Vec<&std::ffi::OsStr> = Vec::new();
        let mut resolved = loop {
            match beamtalk_core::paths::canonicalize(existing) {
                Ok(real) => break real,
                Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
                // ELOOP, EACCES, ...: never guess where the path lands.
                Err(e) => return Err(format!("cannot resolve '{path}': {e}")),
            }
            // `canonicalize` also reports NotFound for a dangling symlink,
            // which a write would follow to its target. Only a component that
            // is genuinely absent may be treated as a not-yet-existing tail.
            if std::fs::symlink_metadata(existing).is_ok() {
                return Err(format!(
                    "cannot resolve '{path}': '{}' is a symlink that does not resolve",
                    existing.display()
                ));
            }
            let name = existing
                .file_name()
                .ok_or_else(|| format!("cannot resolve '{path}'"))?;
            tail.push(name);
            existing = existing
                .parent()
                .ok_or_else(|| format!("cannot resolve '{path}'"))?;
        };
        resolved.extend(tail.iter().rev());
        match self {
            Self::Unconfined => Ok(resolved),
            // Compare plain forms: `paths::canonicalize` never yields a Windows
            // `\\?\` path where a plain one works, so a root supplied in
            // verbatim form must be simplified too or `starts_with` misses.
            Self::Confined(root)
                if resolved.starts_with(beamtalk_core::paths::simplified(root)) =>
            {
                Ok(resolved)
            }
            Self::Confined(root) => Err(format!(
                "path '{path}' is outside the project root ({}). Start beamtalk-mcp with \
                 --allow-outside-project to allow other locations.",
                root.display()
            )),
        }
    }
}

impl BeamtalkMcp {
    /// Create a new MCP server backed by the provided REPL client.
    pub fn new(client: Arc<ReplClient>, path_policy: PathPolicy) -> Self {
        Self {
            offline: OfflineTools {
                path_policy,
                client: Some(Arc::clone(&client)),
            },
            client,
            told_version: Arc::default(),
            own_runs: tools::test_runs::OwnRuns::default(),
        }
    }

    /// Say with the answer of `tool` that the workspace is of another build, if it is
    /// (BT-7416): with the first answer, and with each that isn't the workspace's.
    fn note_other_build(&self, tool: &str, result: &mut CallToolResult) {
        let version = self.client.workspace_version();
        let Some(note) = other_build_note(&version, "beamtalk-mcp") else {
            return;
        };
        let offline = OfflineTools::tool_router();
        if offline.has_route(tool) {
            let versions = versions_of_note(&note);
            let note = format!(
                "Note: {versions} This answer is from beamtalk-mcp, not from the workspace."
            );
            add_note(result, note);
            return;
        }
        let mut told = self
            .told_version
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if told.as_ref() != Some(&version) {
            // One of these may have answered before there was a connection.
            let own: Vec<_> = offline.list_all().into_iter().map(|t| t.name).collect();
            let note = format!(
                "Note: {note} These tools answer from beamtalk-mcp: {}.",
                own.join(", ")
            );
            add_note(result, note);
            *told = Some(version);
        }
    }

    /// A one-line note naming the workspace this server is attached to
    /// (BT-5080), appended to state-changing and discovery tool output so an
    /// agent can see which workspace its call touched.
    pub(crate) fn workspace_note(&self) -> String {
        match self.client.workspace_id() {
            Some(id) => format!("Workspace: {id}"),
            None => "Workspace: (explicit --port)".to_string(),
        }
    }

    /// [`OfflineTools::confine_path`], the one path rule of all tools.
    pub(crate) fn confine_path(&self, path: &str) -> Result<String, CallToolResult> {
        self.offline.confine_path(path)
    }

    /// The combined tool router: every tool family's router, unioned.
    ///
    /// Each family in [`tools`] registers its own `impl BeamtalkMcp` block
    /// under `#[tool_router(router = <family>_tool_router, vis =
    /// "pub(crate)")]`; `ToolRouter` implements `Add`, so summing them here
    /// gives the one router `#[tool_handler]` below dispatches every
    /// incoming call through.
    ///
    /// Every agent reads all schemas before its first question, so what they repeat is
    /// taken out here ([`slim_schema`]). `the_tool_list_stays_small` limits the total.
    pub(crate) fn tool_router() -> ToolRouter<Self> {
        let mut router = Self::evaluate_tool_router()
            + Self::docs_tool_router()
            + Self::editing_tool_router()
            + Self::traces_tool_router()
            + Self::flush_tool_router()
            + Self::test_runs_tool_router();
        for (_, route) in OfflineTools::tool_router().map {
            let call = route.call;
            router.add_route(ToolRoute::new_dyn(
                route.attr,
                move |context: ToolCallContext<'_, Self>| {
                    let mut request = CallToolRequestParams::new(context.name);
                    request.arguments = context.arguments;
                    request.input_responses = context.input_responses;
                    request.request_state = context.request_state;
                    let offline = &context.service.offline;
                    call(ToolCallContext::new(
                        offline,
                        request,
                        context.request_context,
                    ))
                },
            ));
        }
        for route in router.map.values_mut() {
            let input = Arc::make_mut(&mut route.attr.input_schema);
            slim_schema(input, true);
            leave_out_null(input);
            if let Some(output) = route.attr.output_schema.as_mut() {
                slim_schema(Arc::make_mut(output), false);
            }
        }
        router
    }
}

/// Add `note` to an answer, also to its structured content: a client may show only that.
fn add_note(result: &mut CallToolResult, note: String) {
    if let Some(serde_json::Value::Object(answer)) = &mut result.structured_content {
        answer.insert("note".to_string(), note.clone().into());
    }
    result.content.push(ContentBlock::text(note));
}

/// Say of an optional input only what it is, not that `null` stands for leaving it out. A
/// `null` is still taken.
fn leave_out_null(input: &mut serde_json::Map<String, serde_json::Value>) {
    let Some(serde_json::Value::Object(properties)) = input.get_mut("properties") else {
        return;
    };
    for property in properties.values_mut().filter_map(|v| v.as_object_mut()) {
        if let Some(serde_json::Value::Array(values)) = property.get_mut("enum") {
            values.retain(|value| !value.is_null());
        }
        if let Some(kind) = property.get_mut("type")
            && let Some([one, null]) = kind.as_array().map(Vec::as_slice)
            && null == "null"
        {
            *kind = one.clone();
        }
    }
}

/// Take out of a JSON schema what tells a caller nothing: the dialect (MCP's default),
/// Rust's number formats with the bound of an unsigned one, and a `null` or `false`
/// default. An output schema loses its descriptions
/// too: its field names say the same, and `docs/beamtalk-tooling.md` describes them.
fn slim_schema(schema: &mut serde_json::Map<String, serde_json::Value>, descriptions: bool) {
    schema.remove("$schema");
    schema.remove("format");
    if schema.get("minimum").and_then(serde_json::Value::as_u64) == Some(0) {
        schema.remove("minimum");
    }
    if matches!(
        schema.get("default"),
        Some(serde_json::Value::Null | serde_json::Value::Bool(false))
    ) {
        schema.remove("default");
    }
    if !descriptions {
        schema.remove("description");
    }
    for (key, value) in schema.iter_mut() {
        match (key.as_str(), value) {
            // Here the keys are names, not keywords.
            ("properties" | "$defs", serde_json::Value::Object(named)) => {
                for inner in named.values_mut().filter_map(|v| v.as_object_mut()) {
                    slim_schema(inner, descriptions);
                }
            }
            ("items", serde_json::Value::Object(inner)) => slim_schema(inner, descriptions),
            ("anyOf" | "oneOf", serde_json::Value::Array(choices)) => {
                for inner in choices.iter_mut().filter_map(|v| v.as_object_mut()) {
                    slim_schema(inner, descriptions);
                }
            }
            _ => {}
        }
    }
}

/// These declare that they only read, which is right, but need `change` access.
/// `supervision_tree` sends `process-tree-system` with `scope: "system"`; `read_file` always
/// sends `read-file`, as an Observer reads no files (BT-7490).
const READ_WITH_CHANGE_ACCESS: [&str; 2] = ["supervision_tree", "read_file"];

/// The names of the tools that need no more than `read` access whatever their
/// arguments are, sorted. They declare that they only read, and
/// `every_read_only_tool_needs_only_read_access` holds them to the op table.
pub fn read_only_tools() -> Vec<String> {
    let mut names: Vec<String> = BeamtalkMcp::tool_router()
        .list_all()
        .iter()
        .filter(|tool| is_read_only(tool))
        .map(|tool| tool.name.to_string())
        .filter(|name| !READ_WITH_CHANGE_ACCESS.contains(&name.as_str()))
        .collect();
    names.sort_unstable();
    names
}

/// Whether `tool` declares MCP's `readOnlyHint`.
fn is_read_only(tool: &rmcp::model::Tool) -> bool {
    tool.annotations
        .as_ref()
        .is_some_and(|a| a.read_only_hint == Some(true))
}

/// Create an error `CallToolResult` with `is_error` set to true.
fn error_result(msg: impl Into<String>) -> CallToolResult {
    CallToolResult::error(vec![ContentBlock::text(msg.into())])
}

/// Validate that a string is a valid Beamtalk class name (uppercase-starting identifier).
fn validate_class_name(name: &str) -> Result<(), rmcp::ErrorData> {
    if !beamtalk_core::source_analysis::is_valid_class_name(name) {
        return Err(rmcp::ErrorData::invalid_params(
            format!("Invalid class name: '{name}'. Must be an uppercase-starting identifier."),
            None,
        ));
    }
    Ok(())
}

/// Validate the name of a class that is there: `Counter`, or `json@Parser` with its package.
fn validate_class_reference(name: &str) -> Result<(), rmcp::ErrorData> {
    if beamtalk_core::source_analysis::split_class_reference(name).is_none() {
        return Err(rmcp::ErrorData::invalid_params(
            format!(
                "Invalid class name: '{name}'. Must be an uppercase-starting identifier, optionally with a package: 'package@Name'."
            ),
            None,
        ));
    }
    Ok(())
}

/// Validate that a string is a valid Erlang module name.
///
/// Erlang module names are unquoted atoms: start with a lowercase letter,
/// followed by alphanumerics and underscores. Delegates to the canonical definition in
/// `beamtalk_core::source_analysis::is_valid_erlang_module_name`.
fn validate_erlang_module_name(name: &str) -> Result<(), rmcp::ErrorData> {
    if !beamtalk_core::source_analysis::is_valid_erlang_module_name(name) {
        return Err(rmcp::ErrorData::invalid_params(
            format!("Invalid Erlang module name: '{name}'. Must be a lowercase identifier."),
            None,
        ));
    }
    Ok(())
}

/// Validate that a string is a valid Beamtalk selector.
///
/// Accepts keyword/unary selectors (`increment`, `at:put:`) and binary operator
/// selectors (`+`, `>=`, `**`). Delegates to the canonical implementation in
/// `beamtalk_core::source_analysis::validate_selector_input`.
fn validate_selector(sel: &str) -> Result<(), rmcp::ErrorData> {
    beamtalk_core::source_analysis::validate_selector_input(sel)
        .map_err(|e| rmcp::ErrorData::invalid_params(e, None))
}

/// Splits `code` at a client-supplied byte `cursor` for `complete`.
///
/// A missing cursor means "end of code" and one past the end is clamped. A
/// cursor inside a multi-byte UTF-8 character is rejected with
/// `invalid_params` rather than slicing there (which panics).
fn code_up_to_cursor(code: &str, cursor: Option<usize>) -> Result<(&str, usize), rmcp::ErrorData> {
    let cursor = cursor.unwrap_or(code.len()).min(code.len());
    code.get(..cursor)
        .map(|prefix| (prefix, cursor))
        .ok_or_else(|| {
            rmcp::ErrorData::invalid_params(
                format!(
                    "Invalid cursor: {cursor} is not on a character boundary. \
                     The cursor is a byte offset into `code`."
                ),
                None,
            )
        })
}

/// Pretty-print a JSON value, falling back to `Display` on serialization error.
fn pretty_json(value: &serde_json::Value) -> String {
    serde_json::to_string_pretty(value).unwrap_or_else(|_| value.to_string())
}

/// Check a REPL response for errors and return early with a formatted error result.
///
/// The `$fallback` string is used when the response has no error message.
/// Uses the shared `format_diagnostic` helper so MCP error rendering
/// stays in lockstep with CLI output.
macro_rules! check_response {
    ($response:expr, $fallback:expr) => {
        if $response.is_error() {
            let msg = $response.error_message().unwrap_or($fallback);
            return Ok($crate::server::error_result(
                $crate::server::fmt::format_diagnostic(
                    &$crate::server::FmtDiagnostic::new(msg),
                    $crate::server::MCP_OUTPUT_MODE,
                ),
            ));
        }
    };
}
pub(crate) use check_response;

#[tool_handler]
impl ServerHandler for BeamtalkMcp {
    /// What `#[tool_handler]` would write, with the time at which the call began (BT-7372).
    async fn call_tool(
        &self,
        request: CallToolRequestParams,
        context: RequestContext<RoleServer>,
    ) -> Result<CallToolResponse, rmcp::ErrorData> {
        let tool = request.name.to_string();
        let cancelled = context.ct.clone();
        let call = ToolCallContext::new(self, request, context);
        let router = Self::tool_router();
        let call = crate::client::in_tool_call(router.call(call));
        let mut response = if matches!(tool.as_str(), "test" | "test_result") {
            // One that waits for a test run ends here when it is cancelled (BT-7497).
            tokio::select! {
                response = call => response?,
                () = cancelled.cancelled() => {
                    return Ok(CallToolResponse::Complete(error_result("Cancelled")));
                }
            }
        } else {
            call.await?
        };
        if let CallToolResponse::Complete(result) = &mut response {
            self.note_other_build(&tool, result);
        }
        Ok(response)
    }

    fn get_info(&self) -> ServerConfig {
        server_config()
    }
}

/// The server metadata and capabilities advertised to MCP clients.
fn server_config() -> ServerConfig {
    ServerConfig::new(ServerCapabilities::builder().enable_tools().build())
            .with_server_info(Implementation::new(
                "beamtalk-mcp",
                beamtalk_repl_protocol::handshake::build_id(),
            ))
            .with_instructions(
                "The running Beamtalk workspace of this project: its classes, actors, tests and \
                 documentation. Call 'load_project' first. 'evaluate', 'profile' and 'test' run code. \
                 'save_method' and the other editing tools change the running system at once, the \
                 .bt files only with 'flush'. 'lint', 'diagnostic_summary', 'search_examples' and \
                 'search_classes' work without the workspace. More about each tool: \
                 https://www.beamtalk.dev/docs/tooling",
            )
}
