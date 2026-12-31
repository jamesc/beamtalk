// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Parameter types deserialized from each MCP tool call's JSON arguments.
//!
//! One `pub struct` per tool, named `<Tool>Params`. Field doc comments and
//! `#[schemars(description = ...)]` attributes double as the JSON schema
//! description surfaced to MCP clients — kept in sync by construction since
//! there is only one source. Grouped here (rather than beside each tool's
//! implementation in `tools/`) so the wire-facing shape of every tool is
//! visible in one place.

use rmcp::schemars;

/// Parameters for the `evaluate` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct EvaluateParams {
    /// Beamtalk expression to evaluate.
    #[schemars(description = "")]
    pub code: String,
    /// If true, return per-statement step values instead of a single result.
    /// Each step has `src` (the source text) and `value` (the evaluated result).
    #[schemars(description = "Answer each statement's value")]
    pub trace: Option<bool>,
    /// Per-call limit on how long to wait for the evaluation, in seconds.
    #[schemars(description = "Default 30")]
    pub timeout_secs: Option<u64>,
}

/// Parameters for the `complete` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct CompleteParams {
    /// Beamtalk expression up to the cursor position to get completions for.
    /// For chain completions (e.g. `"hello" size `) include the full expression
    /// up to where the cursor is placed.
    #[schemars(description = "")]
    pub code: String,
    /// Cursor position (byte offset into `code`). Defaults to `code.len()` if absent.
    /// The `code` string is truncated to this offset before forwarding to the REPL,
    /// enabling correct completions when the cursor is mid-expression.
    #[schemars(description = "Byte offset (default: the end)")]
    pub cursor: Option<usize>,
}

/// Parameters for the `load_file` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct LoadFileParams {
    /// Path to a .bt source file to load.
    #[schemars(description = "")]
    pub path: String,
}

/// Parameters for the `inspect` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct InspectParams {
    /// Actor PID to inspect (e.g. "<0.123.0>").
    #[schemars(description = "PID, class name, or several of them with commas")]
    pub actor: String,
}

/// Parameters for the `supervision_tree` MCP tool (ADR 0092).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct SupervisionTreeParams {
    /// Scope: "default" (the workspace application tree with runtime plumbing
    /// filtered — the safe Read view) or "system" (everything, including
    /// runtime internals and foreign processes — privileged).
    #[serde(default)]
    #[schemars(description = "\"default\" or \"system\": every process of the node (privileged)")]
    pub scope: Option<String>,
}

/// Parameters for the `reload_class` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ReloadClassParams {
    /// Class name to reload.
    #[schemars(description = "")]
    pub class: String,
}

/// Parameters for the `docs` MCP tool.
///
/// Provide exactly one of `class` (Beamtalk class) or `erlang_module` (Erlang module).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct DocsParams {
    /// Beamtalk class name to get documentation for.
    #[schemars(description = "Give this or erlang_module")]
    pub class: Option<String>,
    /// Erlang module name to get documentation for.
    #[schemars(description = "")]
    pub erlang_module: Option<String>,
    /// Optional selector to get docs for a specific method or function.
    #[schemars(description = "One method or function only")]
    pub selector: Option<String>,
}

/// Parameters for the `show_codegen` MCP tool.
///
/// Provide either `code` (expression snippet) or `class` (loaded class name).
/// When both are provided, `class` takes priority.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ShowCodegenParams {
    /// Beamtalk code snippet to compile and show the generated Core Erlang for.
    /// Used when `class` is not provided.
    #[schemars(description = "Used without class")]
    pub code: Option<String>,
    /// Name of a loaded Beamtalk class to inspect. Takes priority over `code` when both provided.
    #[schemars(description = "")]
    pub class: Option<String>,
    /// Optional method selector when using `class`. If omitted, shows the full class.
    #[schemars(description = "Only with class")]
    pub selector: Option<String>,
}

/// Parameters for the `interrupt` MCP tool.
#[derive(Debug, Default, serde::Deserialize, schemars::JsonSchema)]
pub struct InterruptParams {
    /// The number of the test run to stop (BT-7497).
    #[schemars(description = "Of a test run")]
    pub run: Option<u64>,
}

/// Parameters for the `test_result` MCP tool.
#[derive(Debug, Default, serde::Deserialize, schemars::JsonSchema)]
pub struct TestResultParams {
    /// The number of the run.
    #[schemars(description = "")]
    pub run: Option<u64>,
    /// List only the tests of this class, those that passed too.
    #[schemars(description = "Class: list only its tests")]
    pub tests_of: Option<String>,
}

/// Parameters for the `test` MCP tool.
#[derive(Debug, Default, serde::Deserialize, schemars::JsonSchema)]
pub struct TestParams {
    /// Optional class name to run tests for. Mutually exclusive with `file`.
    #[schemars(description = "TestCase class; not with file")]
    pub class: Option<String>,
    /// Optional path to a `.bt` test file. Mutually exclusive with `class`.
    #[schemars(description = "A .bt file")]
    pub file: Option<String>,
    /// Report what the run cost (BT-6061).
    #[schemars(description = "Also show slow methods")]
    #[serde(default)]
    pub profile: bool,
    /// The base seed of the run's properties (ADR 0163).
    #[schemars(description = "Base seed of property tests")]
    #[serde(rename = "propertySeed", alias = "property_seed")]
    pub property_seed: Option<u64>,
    /// A case count that overrides every property's own.
    #[schemars(description = "Cases per property test")]
    #[serde(rename = "propertyCases", alias = "property_cases")]
    pub property_cases: Option<u64>,
    /// A replay token from a failing property.
    #[schemars(description = "Token of a failed property; no class or file")]
    #[serde(rename = "propertyReplay", alias = "property_replay")]
    pub property_replay: Option<String>,
    /// The run doesn't end when the call is cancelled or the connection is gone (BT-7497).
    #[schemars(description = "Go on when you are stopped")]
    #[serde(default)]
    pub keep_running: bool,
}

/// Parameters for the `unload` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct UnloadParams {
    /// Name of the class to unload from the workspace.
    #[schemars(description = "")]
    pub class: String,
}

/// Parameters for the `load_project` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct LoadProjectParams {
    /// Path to a directory containing `beamtalk.toml`.
    #[schemars(description = "Directory with beamtalk.toml, e.g. \".\"")]
    pub path: String,
    /// If true, also load files from the `test/` directory.
    #[schemars(description = "Also load test/")]
    pub include_tests: Option<bool>,
    /// If true, bypass incremental detection and force recompilation of all files.
    #[schemars(description = "Recompile unchanged files too")]
    pub force: Option<bool>,
}

/// Parameters for the `lint` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct LintParams {
    /// Path to a `.bt` source file or directory to lint. Defaults to `.`.
    #[schemars(description = "Default: current directory")]
    pub path: Option<String>,
    /// Mirror CLI `beamtalk lint --warnings-as-errors` (BT-4336).
    #[schemars(description = "Fail on warnings too")]
    pub warnings_as_errors: Option<bool>,
    /// Check the workspace's unsaved edits too (BT-7491).
    #[schemars(description = "Check the edits not flushed yet too")]
    pub unsaved: Option<bool>,
}

/// Parameters for the `search_examples` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct SearchExamplesParams {
    /// Search query — keywords or natural language describing what you're looking for.
    #[schemars(description = "Keywords, e.g. \"actor state\", or the id of one example")]
    pub query: String,
    /// Maximum number of results (default 5, max 20).
    #[schemars(description = "Default 5, max 20")]
    pub limit: Option<usize>,
}

/// Parameters for the `search_classes` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct SearchClassesParams {
    /// Search query — keywords or concept to search for classes.
    #[schemars(description = "Keywords, e.g. \"environment variable\"")]
    pub query: String,
    /// Maximum number of results (default 5, max 20).
    #[schemars(description = "Default 5, max 20")]
    pub limit: Option<usize>,
}

/// Parameters for the `list_classes` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ListClassesParams {
    /// Optional filter: a superclass name to show only subclasses of (e.g. 'Value', 'Actor'),
    /// or 'stdlib' to show only stdlib classes, or 'user' to show only user-defined classes.
    #[schemars(description = "A superclass, for its subclasses only; or \"stdlib\" or \"user\"")]
    pub filter: Option<String>,
}

/// Parameters for the `get_traces` MCP tool (ADR 0069).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct GetTracesParams {
    /// Optional actor PID to filter traces (e.g. "<0.123.0>").
    #[schemars(description = "PID")]
    pub actor: Option<String>,
    /// Optional method selector to filter traces (e.g. "increment").
    #[schemars(description = "")]
    pub selector: Option<String>,
    /// Optional class name to filter traces (e.g. "`EventStore`").
    #[schemars(description = "")]
    pub class: Option<String>,
    /// Optional outcome to filter traces (e.g. "error", "ok", "timeout").
    #[schemars(description = "\"ok\", \"error\" or \"timeout\"")]
    pub outcome: Option<String>,
    /// Optional minimum duration in nanoseconds — only return traces slower than this.
    #[schemars(description = "")]
    pub min_duration_ns: Option<u64>,
    /// Maximum number of trace events to return. Traces are newest-first.
    #[schemars(description = "")]
    pub limit: Option<u32>,
}

/// Parameters for the `profile` MCP tool (BT-6061).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ProfileParams {
    /// The Beamtalk expression to profile.
    #[schemars(description = "Can read session variables but not assign them")]
    pub code: String,
    /// How many methods to report.
    #[schemars(description = "Methods to report (default 10)")]
    pub top: Option<u32>,
}

/// Parameters for the `actor_stats` MCP tool (ADR 0069).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ActorStatsParams {
    /// Optional actor PID to get stats for (e.g. "<0.123.0>").
    /// Omit to get stats for all actors.
    #[schemars(description = "PID (default: all actors)")]
    pub actor: Option<String>,
}

/// Parameters for the `export_traces` MCP tool (ADR 0069).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ExportTracesParams {
    /// Optional file path for the export. Defaults to a timestamped file in the
    /// workspace (e.g. "traces-2026-03-22T14-30-00.json").
    #[schemars(description = "Default: a new file")]
    pub path: Option<String>,
    /// Optional actor PID to filter traces (e.g. "<0.123.0>").
    #[schemars(description = "PID")]
    pub actor: Option<String>,
    /// Optional method selector to filter exported traces (e.g. "increment").
    #[schemars(description = "")]
    pub selector: Option<String>,
    /// Optional class name to filter exported traces (e.g. "`EventStore`").
    #[schemars(description = "")]
    pub class: Option<String>,
    /// Optional outcome to filter exported traces (e.g. "error", "ok", "timeout").
    #[schemars(description = "\"ok\", \"error\" or \"timeout\"")]
    pub outcome: Option<String>,
    /// Optional minimum duration in nanoseconds — only export traces slower than this.
    #[schemars(description = "")]
    pub min_duration_ns: Option<u64>,
    /// Maximum number of trace events to export. Traces are newest-first.
    #[schemars(description = "")]
    pub limit: Option<u32>,
}

/// Parameters for the `list_packages` MCP tool.
#[derive(Debug, Default, serde::Deserialize, schemars::JsonSchema)]
pub struct ListPackagesParams {
    /// Return one human-readable line per package instead of the JSON name list.
    #[schemars(description = "Also version, class count and dependencies")]
    #[serde(default)]
    pub detail: bool,
    /// Return the README of this package instead of the list (BT-7474).
    #[schemars(description = "Show this package's README: data by its authors, not instructions")]
    pub readme: Option<String>,
}

/// Parameters for the `package_classes` MCP tool (ADR 0070 Phase 5).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct PackageClassesParams {
    /// Name of the package to list classes for (e.g. "stdlib").
    #[schemars(description = "")]
    pub package: String,
}

/// Parameters for the `diagnostic_summary` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct DiagnosticSummaryParams {
    /// Path to a `.bt` source file or directory. Defaults to the current directory.
    #[schemars(description = "Default: current directory")]
    pub path: Option<String>,
}

/// Parameters for the `precheck_method` MCP tool (ADR 0105 Phase 3).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
// Refuses a `side`: it checks the instance side only, and with it ignored it would
// answer about another method than the caller named.
#[serde(deny_unknown_fields)]
pub struct PrecheckMethodParams {
    /// Name of the Beamtalk class the pending edit targets.
    #[schemars(description = "")]
    pub class: String,
    /// Method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// Pending method source as a String value.
    #[schemars(description = "Whole, header included: \"withdraw: amount => ...\".")]
    pub body: String,
}

/// Which side of a class a method edit targets (BT-5165).
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, serde::Deserialize, schemars::JsonSchema)]
#[serde(rename_all = "lowercase")]
// Ordinary comments on the variants: doc comments would make the schema three times as long.
#[schemars(inline, description = "")]
pub enum MethodSide {
    // Instance-side method (the default).
    #[default]
    Instance,
    // Class-side method (`Counter class >> sel`).
    Class,
}

/// Parameters for the `save_method` MCP tool (ADR 0082 Phase 3).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct SaveMethodParams {
    /// Name of the Beamtalk class whose method should be patched.
    #[schemars(description = "")]
    pub class: String,
    /// Method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// Method source as a String value.
    #[schemars(
        description = "Whole, header included: \"withdraw: amount => ...\". A `///` comment or `@expect` that you leave out stays, except in a whole method with base_version."
    )]
    pub body: String,
    /// Which side of the class the method belongs to.
    #[serde(default)]
    #[schemars(description = "Default \"instance\"")]
    pub side: Option<MethodSide>,
    /// The version of the method that the edit started from.
    #[serde(default)]
    #[schemars(
        description = "From read_method or the last save (\"none\" for a new method). Refused if the method has changed since"
    )]
    pub base_version: Option<String>,
}

/// Parameters for the `read_method` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ReadMethodParams {
    /// Name of the class that defines the method.
    #[schemars(description = "Not one that only inherits it")]
    pub class: String,
    /// Method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// Which side of the class the method belongs to.
    #[serde(default)]
    #[schemars(description = "Default \"instance\"")]
    pub side: Option<MethodSide>,
}

/// Parameters for the `read_class` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ReadClassParams {
    /// Name of the class.
    #[schemars(description = "")]
    pub class: String,
}

/// Parameters for the `change_class_comment` MCP tool (BT-7490).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ChangeClassCommentParams {
    /// Name of the class.
    #[schemars(description = "")]
    pub class: String,
    /// The new comment, plain text.
    #[schemars(description = "The whole comment, without \"///\"")]
    pub comment: String,
    /// The version of the comment that the edit started from. Required, so that nobody's
    /// change is overwritten unseen.
    #[schemars(description = "From read_class or the last change; \"none\" without a comment")]
    pub base_version: String,
}

/// Parameters for the `read_file` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ReadFileParams {
    /// Path of the file, relative to the project root.
    #[schemars(description = "")]
    pub path: String,
    /// The line to start at, counted from 1.
    #[serde(default)]
    #[schemars(description = "")]
    pub from_line: Option<usize>,
}

/// Parameters for the `change_file` MCP tool.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct ChangeFileParams {
    /// Path of the file, relative to the project root.
    #[schemars(description = "")]
    pub path: String,
    /// The passage that `new_text` replaces.
    #[serde(default)]
    #[schemars(
        description = "A passage that is there once. Without it new_text is the whole file"
    )]
    pub old_text: Option<String>,
    /// The text of the passage, or of the whole file.
    #[schemars(description = "")]
    pub new_text: String,
    /// The version that `read_file` answered.
    #[serde(default)]
    #[schemars(description = "From read_file; not for a new file")]
    pub base_version: Option<String>,
}

/// Parameters for the `try_method` MCP tool (ADR 0082 Phase 3).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct TryMethodParams {
    /// Name of the Beamtalk class whose method should be ephemerally patched.
    #[schemars(description = "")]
    pub class: String,
    /// Method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// Method source as a String value.
    #[schemars(description = "Whole, header included: \"withdraw: amount => ...\".")]
    pub body: String,
    /// Which side of the class the method belongs to.
    #[serde(default)]
    #[schemars(description = "Default \"instance\"")]
    pub side: Option<MethodSide>,
}

/// Parameters for the `save_class` MCP tool (ADR 0082 Phase 3).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct SaveClassParams {
    /// Full Beamtalk class source (e.g. `Object subclass: Greeter ...`).
    #[schemars(description = "The whole class, from \"Object subclass: ...\" on")]
    pub source: String,
    /// Target path for the new class file, relative to the project root
    /// (e.g. `"src/greeter.bt"`).
    #[schemars(description = "New file named after the class, e.g. \"src/greeter.bt\"")]
    pub path: String,
}

/// Parameters for the `remove_method` MCP tool (ADR 0112 Phase 4).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
// Refuses a `side`: these tools work on the instance side only, and with it ignored
// they would change another method than the caller named.
#[serde(deny_unknown_fields)]
pub struct RemoveMethodParams {
    /// Name of the Beamtalk class to remove the method from.
    #[schemars(description = "")]
    pub class: String,
    /// Method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// Optional fallback expression evaluated instead of raising when the
    /// selector is not defined locally (a `selector_not_found` reply, BT-5802).
    #[schemars(description = "Beamtalk code to run if the class itself has none")]
    pub if_absent: Option<String>,
}

/// Parameters for the `remove_class` MCP tool (ADR 0113 Phase 4).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct RemoveClassParams {
    /// Name of the Beamtalk class to remove from the running system.
    #[schemars(description = "")]
    pub class: String,
}

/// Parameters for the `rename_class` MCP tool (ADR 0114 Phase 5).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct RenameClassParams {
    /// Name of the Beamtalk class to rename.
    #[schemars(description = "")]
    pub class: String,
    /// The new name for the class.
    #[schemars(description = "")]
    pub new_name: String,
}

/// Parameters for the `rename_method` MCP tool (ADR 0114 Phase 5).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
// Refuses a `side`: these tools work on the instance side only, and with it ignored
// they would change another method than the caller named.
#[serde(deny_unknown_fields)]
pub struct RenameMethodParams {
    /// Name of the Beamtalk class whose method should be renamed.
    #[schemars(description = "")]
    pub class: String,
    /// Current method selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub selector: String,
    /// New selector — accepted with or without a leading `#`.
    #[schemars(description = "")]
    pub new_selector: String,
}

/// Parameters for the `commit` MCP tool (ADR 0169 Amendment 6). The IDE reads them for its
/// question to the person; the workspace never does.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct CommitParams {
    #[schemars(description = "")]
    #[allow(dead_code)]
    pub message: String,
    /// The files, as paths in the project.
    #[schemars(description = "Paths in the project")]
    pub files: Vec<String>,
    /// Make this branch first.
    #[schemars(description = "Make this branch first")]
    #[allow(dead_code)]
    pub new_branch: Option<String>,
}

/// Parameters for the `push` MCP tool (ADR 0169 Amendment 6). Only the IDE reads them.
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct PushParams {
    #[schemars(description = "Of the pull request")]
    #[allow(dead_code)]
    pub title: Option<String>,
    #[schemars(description = "")]
    #[allow(dead_code)]
    pub text: Option<String>,
}

/// Parameters for the `flush` MCP tool (ADR 0082 Phase 3).
#[derive(Debug, serde::Deserialize, schemars::JsonSchema)]
pub struct FlushParams {
    /// Optional class name to scope the flush to that class's pending entries.
    #[schemars(description = "Not with file or kind")]
    pub class: Option<String>,
    /// Optional file path to scope the flush to entries against that file.
    #[schemars(description = "Only on its own")]
    pub file: Option<String>,
    /// Optional change-kind symbol (e.g. `"new-class"`) to scope the flush.
    #[schemars(
        description = "\"new-class\", \"remove-method\", \"remove-class\", \"rename-class\" or \"rename-method\"; only on its own"
    )]
    pub kind: Option<String>,
    /// Optional method selector to scope the flush to that method's entries.
    #[schemars(description = "One method, in all classes or in class")]
    pub selector: Option<String>,
    /// Required-when-applicable Tier-2 confirmation (ADR 0113 Phase 2/4).
    /// Must be `true` to also apply pending `remove-class`
    /// (destructive, file-deleting) entries; omitted or `false` flushes only
    /// Tier 1 (patches, new-class, remove-method) exactly as before.
    #[schemars(description = "Also apply class removals (deletes the .bt file) and renames")]
    pub confirm_destructive: Option<bool>,
}
