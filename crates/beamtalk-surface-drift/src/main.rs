// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Surface parity drift checker.
//!
//! Compares the inventory of REPL ops (Erlang), MCP tools (`#[tool(...)]`
//! attributes), REPL meta-commands (`:cmd` literals in the CLI dispatcher),
//! and LSP `ServerCapabilities` fields against the contract recorded in
//! `docs/development/surface-parity.md`.
//!
//! The check fails when any of the following drift conditions hold:
//!
//! * A REPL op exists in the runtime that is not listed in the parity doc.
//! * The parity doc lists a non–`surface-specific` binding for a REPL op
//!   on a surface where the corresponding code artifact is missing.
//! * An MCP tool is implemented in `crates/beamtalk-mcp/src/server/tools/` but
//!   is not referenced anywhere in the parity doc.
//! * A REPL meta-command is dispatched in
//!   `crates/beamtalk-cli/src/commands/repl/handlers.rs` but is not referenced
//!   in the parity doc.
//! * An LSP capability is enabled in `crates/beamtalk-lsp/src/server/`
//!   but is not referenced in the parity doc.
//!
//! Every op in the REPL op table must also have a sender: a client in this
//! repo that builds a request for it, or a row in the doc's "Op Senders Not
//! Found by the Scanner" table (BT-5199, see `senders.rs`).
//!
//! Two user-documentation tables are checked the same way (BT-5088):
//!
//! * The MCP tool table in `docs/beamtalk-tooling.md` lists exactly the
//!   `#[tool(...)]` functions the server implements.
//! * The settings table in `editors/vscode/README.md` lists exactly the
//!   `contributes.configuration` properties of `editors/vscode/package.json`,
//!   with the same defaults.
//!
//! Run via `just check-surface-drift` — the binary discovers the repo
//! root by walking up from `CARGO_MANIFEST_DIR`, so it can be invoked
//! from any working directory.

use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

mod senders;

/// Path fragments (relative to repo root) that the checker reads.
const PARITY_DOC: &str = "docs/development/surface-parity.md";
/// The REPL op table, as pinned by `beamtalk_repl_op_table_tests` (BT-4673):
/// a JSON snapshot of `beamtalk_repl_op_table:ops/0`, the one Erlang source of
/// every op the REPL protocol routes. Read as data — never scraped from source.
const REPL_OP_TABLE: &str = "runtime/apps/beamtalk_workspace/test/fixtures/repl_op_table.json";
const MCP_SERVER: &str = "crates/beamtalk-mcp/src/server/tools/";
/// User doc whose MCP tool table must match the server's tool list.
const TOOLING_DOC: &str = "docs/beamtalk-tooling.md";
/// VS Code extension README (settings table) and the manifest it documents.
const VSCODE_README: &str = "editors/vscode/README.md";
const VSCODE_PACKAGE_JSON: &str = "editors/vscode/package.json";
const REPL_DISPATCH: &str = "crates/beamtalk-cli/src/commands/repl/handlers.rs";
/// The single source of the REPL meta-command vocabulary — every
/// `":cmd"` name/alias tab-completion offers lives in this table
/// (`commands::REPL_COMMAND_TABLE`), and `REPL_DISPATCH`'s `classify_command`
/// resolves against it by referencing each table constant (`commands::EXIT`,
/// `commands::HELP`, …). Scanning this file (rather than `REPL_DISPATCH`'s
/// match arms, which no longer contain the alias string literals) is what
/// makes `code.repl_meta` reflect "the completion list" side of the parity
/// doc check and the dispatch-coverage check (`check_drift` rule 4b) below.
const REPL_COMMANDS_TABLE: &str = "crates/beamtalk-cli/src/commands/repl/commands.rs";
/// Display-only: where an LSP capability lives, for error messages. The
/// `ServerCapabilities { .. }` literal and the `BEAMTALK_LSP_COMMANDS` array
/// it references now live in two different files under this tree — see
/// `LSP_SERVER_CAPABILITIES` and `LSP_SERVER_COMMANDS`, which `scan_lsp_caps`
/// reads and concatenates before scanning.
const LSP_SERVER: &str = "crates/beamtalk-lsp/src/server/";
const LSP_SERVER_CAPABILITIES: &str = "crates/beamtalk-lsp/src/server/handlers/lifecycle.rs";
const LSP_SERVER_COMMANDS: &str = "crates/beamtalk-lsp/src/server/commands.rs";

fn main() -> ExitCode {
    match run() {
        Ok(()) => {
            println!("surface-drift: OK");
            ExitCode::SUCCESS
        }
        Err(errors) => {
            eprintln!("surface-drift: {} drift error(s) detected\n", errors.len());
            for e in &errors {
                eprintln!("  - {e}");
            }
            eprintln!(
                "\nUpdate `docs/development/surface-parity.md` (the parity contract) \
                 or fix the surface bindings, then re-run `just check-surface-drift`."
            );
            ExitCode::FAILURE
        }
    }
}

fn run() -> Result<(), Vec<String>> {
    let repo_root = find_repo_root().map_err(|e| vec![e])?;
    let doc = ParityDoc::load(&repo_root.join(PARITY_DOC)).map_err(|e| vec![e])?;
    let code = CodeInventory::scan(&repo_root).map_err(|e| vec![e])?;
    let mut errors = Vec::new();
    check_drift(&doc, &code, &mut errors);
    let op_senders = senders::scan(&repo_root).map_err(|e| vec![e])?;
    senders::check(
        &code.repl_ops,
        &op_senders,
        &doc.external_senders,
        PARITY_DOC,
        &mut errors,
    );
    check_user_docs(&repo_root, &code, &mut errors);
    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors)
    }
}

/// Walk upwards from `CARGO_MANIFEST_DIR` until we find a `VERSION` file.
fn find_repo_root() -> Result<PathBuf, String> {
    let manifest_dir = env_var("CARGO_MANIFEST_DIR")?;
    let mut dir: PathBuf = PathBuf::from(manifest_dir);
    loop {
        if dir.join("VERSION").exists() && dir.join("Cargo.toml").exists() {
            return Ok(dir);
        }
        if !dir.pop() {
            return Err("could not locate beamtalk repo root (no VERSION file found)".into());
        }
    }
}

fn env_var(name: &str) -> Result<String, String> {
    std::env::var(name).map_err(|_| format!("environment variable {name} not set"))
}

/// Parsed view of `docs/development/surface-parity.md`.
#[derive(Debug, Default)]
struct ParityDoc {
    /// Per-REPL-op binding map.
    ops: BTreeMap<String, OpBindings>,
    /// CLI subcommands referenced anywhere in the doc.
    cli_subcommands: BTreeSet<String>,
    /// REPL meta-commands referenced anywhere in the doc (e.g. `:test`).
    repl_meta: BTreeSet<String>,
    /// MCP tool names referenced anywhere in the doc.
    mcp_tools: BTreeSet<String>,
    /// LSP capabilities referenced anywhere in the doc (e.g. `textDocument/hover`).
    lsp_caps: BTreeSet<String>,
    /// Ops listed in the "Op Senders Not Found by the Scanner" table.
    external_senders: BTreeSet<String>,
}

#[derive(Debug, Default, Clone)]
struct OpBindings {
    cli: CellState,
    repl_meta: CellState,
    mcp: CellState,
    lsp: CellState,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
enum CellState {
    /// `--`: not applicable (no binding required).
    #[default]
    NotApplicable,
    /// Binding name expected to exist in the corresponding source file.
    Bound(String),
    /// `surface-specific: …` or italics like `*(implicit: …)*` — accept whatever code does.
    SurfaceSpecific,
}

impl ParityDoc {
    fn load(path: &Path) -> Result<Self, String> {
        let raw = fs::read_to_string(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let mut doc = ParityDoc::default();
        let mut current_section = Section::Other;
        for line in raw.lines() {
            if let Some(rest) = line.strip_prefix("## ") {
                current_section = Section::classify(rest.trim());
                continue;
            }
            if !line.trim_start().starts_with('|') {
                continue;
            }
            // Skip the table delimiter row (|---|---|...).
            if line.contains("---") {
                continue;
            }
            let cells = split_table_row(line);
            // Header rows contain literal "REPL op" / "CLI subcommand" / etc.
            if cells.first().is_some_and(|c| {
                let lower = c.to_ascii_lowercase();
                lower == "repl op"
                    || lower == "cli subcommand"
                    || lower == "mcp tool"
                    || lower == "lsp capability"
                    || lower == "meta-command"
            }) {
                continue;
            }
            doc.ingest_row(current_section, &cells);
        }
        Ok(doc)
    }

    fn ingest_row(&mut self, section: Section, cells: &[String]) {
        match section {
            Section::OpTable => {
                // Columns: REPL op | CLI | REPL meta | MCP | LSP | Notes
                if cells.len() < 5 {
                    return;
                }
                let Some(op) = parse_code_or_skip(&cells[0]) else {
                    return;
                };
                let bindings = OpBindings {
                    cli: parse_cell(&cells[1]),
                    repl_meta: parse_meta_cell(&cells[2]),
                    mcp: parse_cell(&cells[3]),
                    lsp: parse_cell(&cells[4]),
                };
                if let CellState::Bound(ref name) = bindings.cli {
                    self.cli_subcommands.insert(name.clone());
                }
                if let CellState::Bound(ref name) = bindings.repl_meta {
                    // The primary binding is already extracted sans backticks,
                    // so insert it directly. Also parse the raw cell for
                    // backtick-delimited aliases (`:cmd` / `:alias`).
                    self.repl_meta.insert(name.clone());
                    for meta in split_meta_aliases(&cells[2]) {
                        self.repl_meta.insert(meta);
                    }
                }
                if let CellState::Bound(ref name) = bindings.mcp {
                    self.mcp_tools.insert(name.clone());
                }
                if let CellState::Bound(ref name) = bindings.lsp {
                    self.lsp_caps.insert(name.clone());
                }
                // ADR 0082 Phase 3: an `executeCommand:` LSP cell may
                // list more than one command name (e.g. the `flush` row enumerates
                // `beamtalk.flush` / `beamtalk.flush.class` / `beamtalk.flush.file`
                // / `beamtalk.flush.kind`). Harvest every backtick-delimited code
                // span that starts with `executeCommand:` so the matching against
                // the code-side `BEAMTALK_LSP_COMMANDS` array is exhaustive.
                //
                // A single LSP cell may also list multiple
                // `textDocument/*`, `workspace/*`, or `callHierarchy/*`
                // capabilities separated by ` / ` (e.g. the `nav-query` row
                // enumerates `textDocument/references`,
                // `textDocument/implementation`,
                // `textDocument/prepareCallHierarchy`,
                // `callHierarchy/incomingCalls`, and
                // `callHierarchy/outgoingCalls`, because they all go through
                // the same `Backend::delegate_nav_query` helper). Harvest
                // every such code span so the reverse drift check (code-side
                // capability → doc) sees the full set; without it only the
                // first code span would be picked up via `parse_cell`, and
                // the later spans would silently drift out of sync with the
                // capabilities advertised in `crates/beamtalk-lsp/src/server/`.
                for code in extract_all_code(&cells[4]) {
                    let trimmed = code.trim_start();
                    if trimmed.starts_with("executeCommand:")
                        || trimmed.starts_with("textDocument/")
                        || trimmed.starts_with("workspace/")
                        || trimmed.starts_with("callHierarchy/")
                        || trimmed.starts_with("typeHierarchy/")
                    {
                        // Store the canonicalised value so set comparisons
                        // against code-derived capabilities don't mismatch
                        // on stray leading whitespace. `typeHierarchy/*` and
                        // `callHierarchy/*` both follow
                        // the same enumerate-per-row convention as
                        // `textDocument/*`.
                        self.lsp_caps.insert(trimmed.to_string());
                    }
                }
                self.ops.insert(op, bindings);
            }
            Section::CliOnly => {
                // Columns: CLI subcommand | MCP tool | LSP capability | Notes
                if cells.len() < 3 {
                    return;
                }
                if let Some(name) = parse_code_or_skip(&cells[0]) {
                    self.cli_subcommands.insert(name);
                }
                if let CellState::Bound(name) = parse_cell(&cells[1]) {
                    self.mcp_tools.insert(name);
                }
                if let CellState::Bound(name) = parse_cell(&cells[2]) {
                    self.lsp_caps.insert(name);
                }
            }
            Section::McpOnly => {
                // Columns: MCP tool | Notes
                if let Some(name) = cells.first().and_then(|c| parse_code_or_skip(c)) {
                    self.mcp_tools.insert(name);
                }
            }
            Section::LspOnly => {
                if let Some(name) = cells.first().and_then(|c| parse_code_or_skip(c)) {
                    self.lsp_caps.insert(name);
                }
            }
            Section::MetaCommandRef => {
                // Columns: Meta-command | Aliases | REPL op
                for cell in cells.iter().take(2) {
                    for alias in split_meta_aliases(cell) {
                        self.repl_meta.insert(alias);
                    }
                }
            }
            Section::ExternalSenders => {
                if let Some(op) = cells.first().and_then(|c| parse_code_or_skip(c)) {
                    self.external_senders.insert(op);
                }
            }
            Section::Other => {}
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Section {
    OpTable,
    CliOnly,
    McpOnly,
    LspOnly,
    MetaCommandRef,
    ExternalSenders,
    Other,
}

impl Section {
    fn classify(heading: &str) -> Self {
        let lower = heading.to_ascii_lowercase();
        if lower.starts_with("cli-only") {
            Section::CliOnly
        } else if lower.starts_with("mcp-only") {
            Section::McpOnly
        } else if lower.starts_with("lsp-only") {
            Section::LspOnly
        } else if lower.starts_with("op senders") {
            Section::ExternalSenders
        } else if lower.contains("meta-command reference") {
            Section::MetaCommandRef
        } else if lower.contains("operations") {
            Section::OpTable
        } else {
            Section::Other
        }
    }
}

/// Split a markdown table row into its cells, trimming whitespace and the
/// leading/trailing `|` characters.
fn split_table_row(line: &str) -> Vec<String> {
    let trimmed = line.trim();
    let inner = trimmed.trim_start_matches('|').trim_end_matches('|');
    inner.split('|').map(|c| c.trim().to_string()).collect()
}

/// Extract the first ``code`` span from a cell, or `None` if the cell is
/// `--`, italic-only, or otherwise has no code span.
fn parse_code_or_skip(cell: &str) -> Option<String> {
    let trimmed = cell.trim();
    if trimmed == "--" || trimmed.is_empty() {
        return None;
    }
    extract_first_code(trimmed)
}

fn parse_cell(cell: &str) -> CellState {
    let trimmed = cell.trim();
    if trimmed == "--" || trimmed.is_empty() {
        return CellState::NotApplicable;
    }
    if trimmed.contains("surface-specific") || trimmed.starts_with("*(") {
        return CellState::SurfaceSpecific;
    }
    if let Some(code) = extract_first_code(trimmed) {
        if is_non_binding_code(&code) {
            return CellState::SurfaceSpecific;
        }
        CellState::Bound(code)
    } else {
        CellState::NotApplicable
    }
}

/// Code spans that document the cell rather than naming a code artifact.
/// `via X` (e.g. `via Workspace classes`) means the capability is reached
/// as a message-send on `X`, not via a meta-cmd / tool. `MISSING (BT-…)`
/// flags an intentionally unbound cell with a tracking issue. Both are
/// treated as `SurfaceSpecific` for drift purposes — there is no code
/// artifact to verify here.
fn is_non_binding_code(code: &str) -> bool {
    let lower = code.trim().to_ascii_lowercase();
    lower.starts_with("via ") || lower.starts_with("missing (") || lower.starts_with("missing(")
}

/// REPL meta-cells often list aliases (e.g. ``:test`` / ``:t``) and
/// occasionally include a placeholder argument like ``:unload <class>``.
/// We collapse to the first whitespace-delimited token of the first code
/// span so parity-required checking matches the literal in the dispatcher.
fn parse_meta_cell(cell: &str) -> CellState {
    let trimmed = cell.trim();
    if trimmed == "--" || trimmed.is_empty() {
        return CellState::NotApplicable;
    }
    if trimmed.contains("surface-specific") || trimmed.starts_with("*(") {
        return CellState::SurfaceSpecific;
    }
    if let Some(first) = extract_first_code(trimmed) {
        if is_non_binding_code(&first) {
            return CellState::SurfaceSpecific;
        }
        let token = first.split_whitespace().next().unwrap_or("").to_string();
        if token.is_empty() {
            CellState::NotApplicable
        } else {
            CellState::Bound(token)
        }
    } else {
        CellState::NotApplicable
    }
}

/// Find every backtick-delimited token in `s`.
fn extract_all_code(s: &str) -> Vec<String> {
    let mut out = Vec::new();
    let mut chars = s.char_indices();
    while let Some((i, c)) = chars.next() {
        if c != '`' {
            continue;
        }
        let start = i + 1;
        let rest = &s[start..];
        if let Some(end) = rest.find('`') {
            out.push(rest[..end].to_string());
            // Advance past closing backtick.
            for _ in 0..=end {
                chars.next();
            }
        }
    }
    out
}

fn extract_first_code(s: &str) -> Option<String> {
    extract_all_code(s).into_iter().next()
}

fn split_meta_aliases(cell: &str) -> Vec<String> {
    extract_all_code(cell)
        .into_iter()
        .filter(|s| s.starts_with(':'))
        .map(|s| {
            // Strip placeholder argument (e.g. `:unload <class>`).
            s.split_whitespace().next().unwrap_or("").to_string()
        })
        .filter(|s| !s.is_empty())
        .collect()
}

/// Inventory of artifacts present in the codebase.
#[derive(Debug, Default)]
struct CodeInventory {
    /// REPL op names in the op table (`beamtalk_repl_op_table`).
    repl_ops: BTreeSet<String>,
    /// MCP tool function names from `#[tool(...)]` attributes.
    mcp_tools: BTreeSet<String>,
    /// REPL meta-command name/alias literals from `commands::REPL_COMMAND_TABLE`
    /// — the tab-completion vocabulary.
    repl_meta: BTreeSet<String>,
    /// `ReplCommandSpec` constant identifiers declared in `REPL_COMMANDS_TABLE`
    /// (e.g. `EXIT`, `HELP`) — used with `repl_command_dispatch_refs` to check
    /// the completion table against the dispatcher.
    repl_command_consts: BTreeSet<String>,
    /// `commands::IDENT` identifiers referenced anywhere in `REPL_DISPATCH`
    /// (`classify_command`'s recognition step).
    repl_command_dispatch_refs: BTreeSet<String>,
    /// LSP capabilities (e.g. `textDocument/hover`) wired into
    /// `ServerCapabilities`.
    lsp_caps: BTreeSet<String>,
}

impl CodeInventory {
    fn scan(repo_root: &Path) -> Result<Self, String> {
        let mut inv = CodeInventory::default();
        inv.scan_repl_ops(&repo_root.join(REPL_OP_TABLE))?;
        inv.scan_mcp_tools(&repo_root.join(MCP_SERVER))?;
        inv.scan_repl_meta(&repo_root.join(REPL_COMMANDS_TABLE))?;
        inv.scan_repl_command_dispatch(&repo_root.join(REPL_DISPATCH))?;
        inv.scan_lsp_caps(
            &repo_root.join(LSP_SERVER_CAPABILITIES),
            &repo_root.join(LSP_SERVER_COMMANDS),
        )?;
        // Sanity-check: if any scanner found zero items, the heuristic may
        // have broken. Fail loudly rather than producing false-positive drift
        // errors for every op/tool.
        if inv.repl_ops.is_empty() {
            return Err("found 0 REPL ops in the op table fixture — the \
                 repl_op_table.json format may have changed. Update beamtalk-surface-drift."
                .into());
        }
        if inv.mcp_tools.is_empty() {
            return Err("scanner found 0 MCP tools — the #[tool(...)] pattern \
                 may have changed. Update the MCP scanner in beamtalk-surface-drift."
                .into());
        }
        if inv.repl_meta.is_empty() {
            return Err(
                "scanner found 0 REPL meta-commands — the commands::REPL_COMMAND_TABLE \
                 pattern may have changed. Update the REPL scanner in beamtalk-surface-drift."
                    .into(),
            );
        }
        if inv.repl_command_consts.is_empty() || inv.repl_command_dispatch_refs.is_empty() {
            return Err(
                "scanner found 0 REPL command consts or dispatch references — the \
                 `pub(crate) const IDENT: ReplCommandSpec` / `commands::IDENT` patterns \
                 may have changed. Update the REPL scanner in beamtalk-surface-drift."
                    .into(),
            );
        }
        if inv.lsp_caps.is_empty() {
            return Err(
                "scanner found 0 LSP capabilities — the ServerCapabilities pattern \
                 may have changed. Update the LSP scanner in beamtalk-surface-drift."
                    .into(),
            );
        }
        Ok(inv)
    }

    fn scan_repl_ops(&mut self, table: &Path) -> Result<(), String> {
        let text = fs::read_to_string(table)
            .map_err(|e| format!("failed to read {}: {e}", table.display()))?;
        let ops = repl_ops_from_table(&text)?;
        self.repl_ops.extend(ops);
        Ok(())
    }

    fn scan_mcp_tools(&mut self, dir: &Path) -> Result<(), String> {
        let entries =
            fs::read_dir(dir).map_err(|e| format!("failed to read {}: {e}", dir.display()))?;
        for entry in entries {
            let entry = entry.map_err(|e| format!("dir entry error: {e}"))?;
            let path = entry.path();
            let is_rs = path
                .extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("rs"));
            if !is_rs {
                continue;
            }
            let text = fs::read_to_string(&path)
                .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
            extract_mcp_tools(&text, &mut self.mcp_tools);
        }
        Ok(())
    }

    fn scan_repl_meta(&mut self, path: &Path) -> Result<(), String> {
        let text = fs::read_to_string(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        extract_repl_meta(&text, &mut self.repl_meta);
        extract_repl_command_consts(&text, &mut self.repl_command_consts);
        Ok(())
    }

    /// Scans `REPL_DISPATCH` for `commands::IDENT` references — the set of
    /// `ReplCommandSpec` constants `classify_command` actually consults.
    /// Paired with `repl_command_consts` (from `REPL_COMMANDS_TABLE`) in
    /// `check_drift` to catch a completion-table entry with no dispatch
    /// reference (the shape of a real past regression: a `:actors`/`:kill`/
    /// `:inspect`/`:sessions` completion offered with no dispatch arm).
    /// Excludes every `#[cfg(test)] mod { .. }` block — otherwise a stray
    /// `commands::IDENT` reference in one of `mod.rs`'s test modules (e.g. a
    /// test helper building an expression from a table constant) can mask a
    /// real dispatch-arm removal in `classify_command`, defeating this exact
    /// drift check. `mod.rs` interleaves several small `#[cfg(test)] mod`
    /// blocks among production code rather than trailing it all in one
    /// block, so `production_portion`'s find-first-occurrence split (correct
    /// for `commands.rs`) isn't used here — it would also cut off
    /// `classify_command` itself.
    fn scan_repl_command_dispatch(&mut self, path: &Path) -> Result<(), String> {
        let text = fs::read_to_string(path)
            .map_err(|e| format!("failed to read {}: {e}", path.display()))?;
        let production = strip_cfg_test_mod_blocks(&text);
        extract_repl_command_dispatch_refs(&production, &mut self.repl_command_dispatch_refs);
        Ok(())
    }

    /// `extract_lsp_caps` expects one text blob containing both the
    /// `ServerCapabilities { .. }` literal and the `BEAMTALK_LSP_COMMANDS`
    /// array it resolves `executeCommand:` entries against. Those two now
    /// live in separate files (`caps_path`, `commands_path`), so read and
    /// concatenate them before scanning.
    fn scan_lsp_caps(&mut self, caps_path: &Path, commands_path: &Path) -> Result<(), String> {
        let caps_text = fs::read_to_string(caps_path)
            .map_err(|e| format!("failed to read {}: {e}", caps_path.display()))?;
        let commands_text = fs::read_to_string(commands_path)
            .map_err(|e| format!("failed to read {}: {e}", commands_path.display()))?;
        let combined = format!("{caps_text}\n{commands_text}");
        extract_lsp_caps(&combined, &mut self.lsp_caps);
        Ok(())
    }
}

/// Read the REPL op names from the op-table fixture: a JSON array of
/// objects, each with an `op` string (see `beamtalk_repl_op_table:to_json_term/0`).
fn repl_ops_from_table(text: &str) -> Result<Vec<String>, String> {
    let entries: Vec<serde_json::Value> = serde_json::from_str(text)
        .map_err(|e| format!("{REPL_OP_TABLE} is not a JSON array: {e}"))?;
    entries
        .iter()
        .map(|entry| {
            entry["op"]
                .as_str()
                .map(str::to_owned)
                .ok_or_else(|| format!("{REPL_OP_TABLE}: entry without an `op` string: {entry}"))
        })
        .collect()
}

/// MCP scanner — every `#[tool(...)]` attribute is followed within a few
/// lines by `(pub )?async fn <name>(...)`. We capture the next `async fn`
/// after each `#[tool` occurrence.
fn extract_mcp_tools(text: &str, out: &mut BTreeSet<String>) {
    let lines: Vec<&str> = text.lines().collect();
    let mut i = 0;
    while i < lines.len() {
        if lines[i].trim_start().starts_with("#[tool(") {
            // Advance until we find the function signature.
            let mut j = i + 1;
            while j < lines.len() && j - i < 30 {
                if let Some(name) = extract_async_fn_name(lines[j]) {
                    out.insert(name);
                    break;
                }
                j += 1;
            }
            i = j + 1;
        } else {
            i += 1;
        }
    }
}

fn extract_async_fn_name(line: &str) -> Option<String> {
    let trimmed = line.trim_start();
    // Skip an optional visibility modifier: `pub `, or `pub(crate) `/
    // `pub(super) `/`pub(in ...) ` — a tool fn's minimal-visibility
    // widening (e.g. bare `async fn` to `pub(crate) async fn` when a split
    // moves it out of its original file) must not blind this scanner.
    let rest = if let Some(after_pub) = trimmed.strip_prefix("pub") {
        let after_paren = if let Some(open) = after_pub.strip_prefix('(') {
            let close = open.find(')')?;
            &open[close + 1..]
        } else {
            after_pub
        };
        after_paren.trim_start()
    } else {
        trimmed
    };
    let rest = rest.strip_prefix("async fn ")?;
    let end = rest
        .find(|c: char| !c.is_ascii_alphanumeric() && c != '_')
        .unwrap_or(rest.len());
    let name = &rest[..end];
    if name.is_empty() {
        None
    } else {
        Some(name.to_string())
    }
}

/// Removes every `#[cfg(test)] mod <name> { .. }` block from `text`,
/// brace-balanced so a nested `{`/`}` inside the module doesn't truncate the
/// strip early. A `#[cfg(test)]` attribute on something other than a `mod`
/// item (e.g. a single `use`) is left untouched — there's no block to strip.
///
/// Unlike `production_portion` (a single find-first-occurrence split, which
/// only works when a file's test code is one trailing module), this handles
/// files like `repl/mod.rs` that interleave several small `#[cfg(test)] mod`
/// blocks among production code — cutting at the first occurrence there
/// would remove production code (e.g. `classify_command`) that follows it.
fn strip_cfg_test_mod_blocks(text: &str) -> String {
    let marker = "#[cfg(test)]";
    let mut out = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(idx) = rest.find(marker) {
        let after_marker = idx + marker.len();
        let Some(brace_offset) = rest[after_marker..].find('{') else {
            out.push_str(&rest[..after_marker]);
            rest = &rest[after_marker..];
            continue;
        };
        let between = &rest[after_marker..after_marker + brace_offset];
        if !between.trim_start().starts_with("mod ") {
            out.push_str(&rest[..after_marker]);
            rest = &rest[after_marker..];
            continue;
        }
        out.push_str(&rest[..idx]);
        let block_start = after_marker + brace_offset;
        let mut depth = 0usize;
        let mut block_end = rest.len();
        for (i, c) in rest[block_start..].char_indices() {
            match c {
                '{' => depth += 1,
                '}' => {
                    depth -= 1;
                    if depth == 0 {
                        block_end = block_start + i + 1;
                        break;
                    }
                }
                _ => {}
            }
        }
        rest = &rest[block_end..];
    }
    out.push_str(rest);
    out
}

/// Truncates `REPL_COMMANDS_TABLE`'s (`commands.rs`) source at its first
/// `#[cfg(test)]` module, so the scanners below only see the declarative
/// `ReplCommandSpec` table — not the deliberately-absent-command strings
/// (`":actors"`, …) or arbitrary probe strings (`":testXYZ"`, …) its own
/// unit tests construct as literals.
fn production_portion(text: &str) -> &str {
    text.find("#[cfg(test)]").map_or(text, |idx| &text[..idx])
}

/// CLI scanner — match `":<word>"` literals in `REPL_COMMANDS_TABLE`'s
/// production portion (`commands.rs`). This is a whole-file scan up
/// to the test module: the file is a small, declarative `ReplCommandSpec`
/// table with no unrelated `"<colon-word>"` string literals there (its
/// `help:` doc strings never *start* with `:`, so they don't false-match
/// `extract_meta_literals`'s "quote immediately followed by colon" rule).
fn extract_repl_meta(text: &str, out: &mut BTreeSet<String>) {
    for line in production_portion(text).lines() {
        let trimmed = line.trim_start();
        if trimmed.starts_with("//") {
            continue;
        }
        for cmd in extract_meta_literals(line) {
            out.insert(cmd);
        }
    }
}

/// Collect `pub(crate) const IDENT: ReplCommandSpec = ...` identifiers from
/// `REPL_COMMANDS_TABLE` (`commands.rs`) — excludes `REPL_COMMAND_TABLE`
/// itself, which is a `&[&ReplCommandSpec]`, not a `ReplCommandSpec`.
fn extract_repl_command_consts(text: &str, out: &mut BTreeSet<String>) {
    for line in production_portion(text).lines() {
        let trimmed = line.trim();
        let Some(rest) = trimmed.strip_prefix("pub(crate) const ") else {
            continue;
        };
        let Some(colon_idx) = rest.find(':') else {
            continue;
        };
        let ident = rest[..colon_idx].trim();
        if rest[colon_idx + 1..]
            .trim_start()
            .starts_with("ReplCommandSpec")
        {
            out.insert(ident.to_string());
        }
    }
}

/// Collect every `commands::IDENT` reference in `REPL_DISPATCH`
/// (`crates/beamtalk-cli/src/commands/repl/handlers.rs`) — the set of
/// `ReplCommandSpec` table constants `classify_command` actually consults
/// when recognising a line.
fn extract_repl_command_dispatch_refs(text: &str, out: &mut BTreeSet<String>) {
    let needle = "commands::";
    let mut rest = text;
    while let Some(idx) = rest.find(needle) {
        let after = &rest[idx + needle.len()..];
        let ident_len = after
            .find(|c: char| !(c.is_ascii_alphanumeric() || c == '_'))
            .unwrap_or(after.len());
        let ident = &after[..ident_len];
        // Only uppercase-leading identifiers are table constants (module
        // functions like `commands::all_forms` are lowercase and irrelevant
        // here).
        if ident.chars().next().is_some_and(|c| c.is_ascii_uppercase()) {
            out.insert(ident.to_string());
        }
        rest = &after[ident_len..];
    }
}

/// Find `":word"` and `":word "` (with-arg) literals.
fn extract_meta_literals(line: &str) -> Vec<String> {
    let mut out = Vec::new();
    let bytes = line.as_bytes();
    let mut i = 0;
    while i + 2 < bytes.len() {
        if bytes[i] == b'"' && bytes[i + 1] == b':' {
            let start = i + 1;
            let rest = &line[start..];
            if let Some(end_off) = rest.find('"') {
                let token = &rest[..end_off];
                let core = token.split_whitespace().next().unwrap_or("");
                let valid = !core.is_empty()
                    && core
                        .chars()
                        .skip(1)
                        .all(|c| c.is_ascii_alphanumeric() || c == '-' || c == '?');
                if valid {
                    out.push(core.to_string());
                }
                i = start + end_off + 1;
                continue;
            }
        }
        i += 1;
    }
    out
}

/// LSP scanner — collect `*_provider:` field assignments inside the
/// `ServerCapabilities { ... }` literal and translate to `textDocument/<x>`
/// (or `workspace/<x>`) names matching the parity doc convention.
fn extract_lsp_caps(text: &str, out: &mut BTreeSet<String>) {
    let Some(start) = text.find("ServerCapabilities {") else {
        return;
    };
    let body = &text[start..];
    let Some(open_idx) = body.find('{') else {
        return;
    };
    let after_open = &body[open_idx..];
    let mut depth: i32 = 0;
    let mut end: usize = after_open.len();
    for (idx, c) in after_open.char_indices() {
        match c {
            '{' => depth += 1,
            '}' => {
                depth -= 1;
                if depth == 0 {
                    end = idx + 1;
                    break;
                }
            }
            _ => {}
        }
    }
    let block = &after_open[..end];
    for line in block.lines() {
        let trimmed = line.trim_start();
        if trimmed.starts_with("//") {
            continue;
        }
        if let Some(name) = parse_capability_field(trimmed) {
            for canonical in capability_to_doc_names(&name) {
                out.insert(canonical);
            }
        }
    }
    // `textDocument/didOpen`/`didChange`/`didClose`/`didSave` are implicit
    // when text_document_sync is configured with `open_close: Some(true)` /
    // `change: …` / `save: …`. The doc tracks them individually, so when we
    // see a `text_document_sync` entry, mark them present.
    if block.contains("text_document_sync:") && block.contains("Some(") {
        if block.contains("open_close: Some(true)") {
            out.insert("textDocument/didOpen".into());
            out.insert("textDocument/didClose".into());
        }
        if block.contains("change:") {
            out.insert("textDocument/didChange".into());
        }
        if block.contains("save:") {
            out.insert("textDocument/didSave".into());
        }
    }
    // ADR 0082 Phase 3: `execute_command_provider` is enabled in
    // the capabilities literal, but the individual command identifiers live
    // outside it in the `BEAMTALK_LSP_COMMANDS` array. Surface the array's
    // contents as `executeCommand: <command>` entries so the doc's per-row
    // bindings (e.g. `executeCommand: beamtalk.flush`) verify against real
    // commands the server claims.
    if block.contains("execute_command_provider:") {
        for cmd in extract_beamtalk_lsp_commands(text) {
            out.insert(format!("executeCommand: {cmd}"));
        }
    }
    // Type-hierarchy support is advertised via the typed
    // `experimental` JSON value because lsp-types 0.94.1 does not yet
    // expose a `type_hierarchy_provider` field on `ServerCapabilities`.
    // Detect the well-known `"typeHierarchyProvider": true` shape inside
    // the `experimental:` literal and surface the three textDocument /
    // typeHierarchy capabilities the LSP backend implements on top of it.
    if block.contains("experimental:")
        && (block.contains("\"typeHierarchyProvider\": true")
            || block.contains("\"typeHierarchyProvider\":true"))
    {
        out.insert("textDocument/prepareTypeHierarchy".into());
        out.insert("typeHierarchy/supertypes".into());
        out.insert("typeHierarchy/subtypes".into());
    }
}

/// Parse the `BEAMTALK_LSP_COMMANDS` array literal from the LSP server source
/// and return the list of command identifiers it exposes. Each identifier is
/// matched against a `CMD_*` `const` definition (`pub(crate) const CMD_X:
/// &str = "..."` in the same file). Robust to layout variations because we
/// resolve each token through its `const` declaration rather than parsing
/// inside the array literal.
fn extract_beamtalk_lsp_commands(text: &str) -> Vec<String> {
    // Anchor on the full `= &[` to skip past the `&[&str]` type annotation so
    // the array body extraction lands inside the literal, not inside the type.
    let Some(array_start) = text.find("BEAMTALK_LSP_COMMANDS: &[&str] = &[") else {
        return Vec::new();
    };
    let rest = &text[array_start..];
    let Some(eq_arrow) = rest.find("= &[") else {
        return Vec::new();
    };
    let after_open = &rest[eq_arrow + "= &[".len()..];
    let Some(close) = after_open.find(']') else {
        return Vec::new();
    };
    let array_body = &after_open[..close];

    // Map of `CMD_FOO` -> the string literal it expands to.
    let mut cmd_consts = std::collections::HashMap::new();
    for (line_idx, line) in text.lines().enumerate() {
        let trimmed = line.trim();
        if let Some(rest) = trimmed.strip_prefix("pub(crate) const CMD_")
            && let Some(eq_idx) = rest.find('=')
        {
            let name_part = rest[..eq_idx].trim();
            // Strip the `: &str` type annotation, leaving the bare ident.
            let ident = name_part.split(':').next().unwrap_or("").trim();
            if ident.is_empty() {
                continue;
            }
            let after_eq = &rest[eq_idx + 1..];
            if let Some(first_quote) = after_eq.find('"') {
                let from_quote = &after_eq[first_quote + 1..];
                if let Some(end_quote) = from_quote.find('"') {
                    cmd_consts.insert(format!("CMD_{ident}"), from_quote[..end_quote].to_string());
                    // Silence unused-variable warning in release builds.
                    let _ = line_idx;
                }
            }
        }
    }

    let mut out = Vec::new();
    for tok in array_body.split(',') {
        let tok = tok.trim();
        if tok.is_empty() {
            continue;
        }
        if let Some(value) = cmd_consts.get(tok) {
            out.push(value.clone());
        }
    }
    out
}

fn parse_capability_field(line: &str) -> Option<String> {
    let colon = line.find(':')?;
    let name = &line[..colon];
    if name.is_empty() {
        return None;
    }
    let valid = name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
    if !valid {
        return None;
    }
    let after = line[colon + 1..].trim_start();
    if !after.starts_with("Some(") {
        return None;
    }
    Some(name.to_string())
}

fn capability_to_doc_names(field: &str) -> Vec<String> {
    match field {
        "completion_provider" => vec!["completion".into()],
        "hover_provider" => vec!["textDocument/hover".into()],
        "signature_help_provider" => vec!["textDocument/signatureHelp".into()],
        "definition_provider" => vec!["textDocument/definition".into()],
        "references_provider" => vec!["textDocument/references".into()],
        "implementation_provider" => vec!["textDocument/implementation".into()],
        // One capability advertises both RPCs (`prepare_provider: true`).
        "rename_provider" => vec![
            "textDocument/rename".into(),
            "textDocument/prepareRename".into(),
        ],
        "document_symbol_provider" => vec!["textDocument/documentSymbol".into()],
        // AST-only, no REPL-op binding — documented as an
        // `LSP-Only Capabilities` row instead of an `Operations` table cell.
        "folding_range_provider" => vec!["textDocument/foldingRange".into()],
        "semantic_tokens_provider" => vec!["textDocument/semanticTokens/full".into()],
        "workspace_symbol_provider" => vec!["workspace/symbol".into()],
        "document_formatting_provider" => vec!["textDocument/formatting".into()],
        "document_range_formatting_provider" => vec!["textDocument/rangeFormatting".into()],
        "code_action_provider" => vec!["textDocument/codeAction".into()],
        // Per the LSP spec, the three call-hierarchy RPCs are
        // `textDocument/prepareCallHierarchy` (the prepare step lives
        // under `textDocument/` because it takes a text-document
        // position) plus `callHierarchy/{incomingCalls,outgoingCalls}`
        // (the follow-ups live under `callHierarchy/` because they take
        // a `CallHierarchyItem` rather than a position). All three are
        // wired by the same `call_hierarchy_provider` capability — the
        // LSP server has no per-RPC opt-in.
        "call_hierarchy_provider" => vec![
            "textDocument/prepareCallHierarchy".into(),
            "callHierarchy/incomingCalls".into(),
            "callHierarchy/outgoingCalls".into(),
        ],
        // `publishDiagnostics` is server→client, never declared in the
        // capabilities literal — handled outside this map.
        _ => Vec::new(),
    }
}

/// Run the actual drift checks and append any issues to `errors`.
/// Run the two user-doc table checks, reading the files under `repo_root`.
fn check_user_docs(repo_root: &Path, code: &CodeInventory, errors: &mut Vec<String>) {
    match fs::read_to_string(repo_root.join(TOOLING_DOC)) {
        Ok(text) => check_mcp_tool_table(&text, &code.mcp_tools, errors),
        Err(e) => errors.push(format!("cannot read {TOOLING_DOC}: {e}")),
    }
    let readme = fs::read_to_string(repo_root.join(VSCODE_README));
    let manifest = fs::read_to_string(repo_root.join(VSCODE_PACKAGE_JSON));
    match (readme, manifest) {
        (Ok(readme), Ok(manifest)) => check_vscode_settings(&readme, &manifest, errors),
        (Err(e), _) => errors.push(format!("cannot read {VSCODE_README}: {e}")),
        (_, Err(e)) => errors.push(format!("cannot read {VSCODE_PACKAGE_JSON}: {e}")),
    }
}

/// Backticked first cell of a markdown table row, e.g. `` | `evaluate` | x | ``
/// gives `evaluate`. `None` for rows whose first cell is not a single code span.
fn first_code_cell(line: &str) -> Option<(String, Vec<String>)> {
    let cells = split_table_row(line);
    let first = cells.first()?.trim();
    let name = first.strip_prefix('`')?.strip_suffix('`')?;
    if name.is_empty() || name.contains('`') {
        return None;
    }
    Some((name.to_string(), cells))
}

/// The names in the "| MCP Tool | Description |" table of the tooling doc.
fn mcp_tool_table_names(doc: &str) -> Option<BTreeSet<String>> {
    let mut lines = doc.lines();
    lines.find(|l| {
        let cells = split_table_row(l);
        cells.first().is_some_and(|c| c.trim() == "MCP Tool")
    })?;
    let mut names = BTreeSet::new();
    for line in lines {
        if !line.trim_start().starts_with('|') {
            break;
        }
        if let Some((name, _)) = first_code_cell(line) {
            names.insert(name);
        }
    }
    Some(names)
}

fn check_mcp_tool_table(doc: &str, tools: &BTreeSet<String>, errors: &mut Vec<String>) {
    let Some(documented) = mcp_tool_table_names(doc) else {
        errors.push(format!(
            "{TOOLING_DOC} has no `| MCP Tool | Description |` table — the MCP tool table \
             moved; update beamtalk-surface-drift."
        ));
        return;
    };
    for t in tools.difference(&documented) {
        errors.push(format!(
            "MCP tool `{t}` is implemented in {MCP_SERVER} but missing from the MCP tool table in {TOOLING_DOC}."
        ));
    }
    for t in documented.difference(tools) {
        errors.push(format!(
            "{TOOLING_DOC} documents MCP tool `{t}` but the server implements no such tool \
             (tool names are the `#[tool]` function names, with underscores)."
        ));
    }
}

/// Settings (name -> default as compact JSON) from `contributes.configuration`.
fn manifest_settings(manifest: &str) -> Result<BTreeMap<String, String>, String> {
    let json: serde_json::Value =
        serde_json::from_str(manifest).map_err(|e| format!("{VSCODE_PACKAGE_JSON}: {e}"))?;
    let config = json
        .pointer("/contributes/configuration")
        .ok_or_else(|| format!("{VSCODE_PACKAGE_JSON} has no contributes.configuration"))?;
    let sections: Vec<&serde_json::Value> = match config {
        serde_json::Value::Array(a) => a.iter().collect(),
        other => vec![other],
    };
    let mut out = BTreeMap::new();
    for section in sections {
        if let Some(props) = section.get("properties").and_then(|p| p.as_object()) {
            for (name, def) in props {
                let default = def
                    .get("default")
                    .map_or_else(|| "null".to_string(), ToString::to_string);
                out.insert(name.clone(), default);
            }
        }
    }
    Ok(out)
}

/// Settings rows (name -> default cell text) of the README's "| Setting | Default |" table.
fn readme_settings(readme: &str) -> Option<BTreeMap<String, String>> {
    let mut lines = readme.lines();
    lines.find(|l| {
        let cells = split_table_row(l);
        cells.first().is_some_and(|c| c.trim() == "Setting")
    })?;
    let mut out = BTreeMap::new();
    for line in lines {
        if !line.trim_start().starts_with('|') {
            break;
        }
        if let Some((name, cells)) = first_code_cell(line) {
            let default = cells
                .get(1)
                .map(|c| c.trim().trim_matches('`').to_string())
                .unwrap_or_default();
            out.insert(name, default);
        }
    }
    Some(out)
}

fn check_vscode_settings(readme: &str, manifest: &str, errors: &mut Vec<String>) {
    let declared = match manifest_settings(manifest) {
        Ok(d) => d,
        Err(e) => {
            errors.push(e);
            return;
        }
    };
    let Some(documented) = readme_settings(readme) else {
        errors.push(format!(
            "{VSCODE_README} has no `| Setting | Default | ... |` table — update beamtalk-surface-drift."
        ));
        return;
    };
    for (name, default) in &declared {
        match documented.get(name) {
            None => errors.push(format!(
                "VS Code setting `{name}` is declared in {VSCODE_PACKAGE_JSON} but missing from the settings table in {VSCODE_README}."
            )),
            Some(doc_default) if doc_default != default => errors.push(format!(
                "VS Code setting `{name}` defaults to `{default}` in {VSCODE_PACKAGE_JSON} but {VSCODE_README} says `{doc_default}`."
            )),
            Some(_) => {}
        }
    }
    for name in documented.keys().filter(|n| !declared.contains_key(*n)) {
        errors.push(format!(
            "{VSCODE_README} documents VS Code setting `{name}` but {VSCODE_PACKAGE_JSON} does not declare it."
        ));
    }
}

fn check_drift(doc: &ParityDoc, code: &CodeInventory, errors: &mut Vec<String>) {
    // 1) Every REPL op present in code must be documented.
    for op in &code.repl_ops {
        if !doc.ops.contains_key(op) {
            errors.push(format!(
                "REPL op `{op}` is in the REPL op table (beamtalk_repl_op_table.erl) \
                 but missing from {PARITY_DOC}. Add a row to the matching table."
            ));
        }
    }

    // 2) For each documented op, every `Bound` cell must point at a real artifact.
    //    (CLI subcommand presence is not cross-checked against the `Command`
    //    enum yet; the doc's `CLI-Only Commands` table is the source of truth
    //    for those, and any binding that maps to an op also has to be wired
    //    on the REPL/MCP/LSP side, which is what we verify below.)
    for (op, bindings) in &doc.ops {
        if let CellState::Bound(name) = &bindings.repl_meta
            && !code.repl_meta.contains(name)
        {
            errors.push(format!(
                "REPL op `{op}` is documented as bound to REPL meta-command `{name}`, \
                 but `{name}` is not dispatched in {REPL_DISPATCH}."
            ));
        }
        if let CellState::Bound(name) = &bindings.mcp
            && !code.mcp_tools.contains(name)
        {
            errors.push(format!(
                "REPL op `{op}` is documented as bound to MCP tool `{name}`, \
                 but no `#[tool(...)]` `async fn {name}` exists in {MCP_SERVER}."
            ));
        }
        if let CellState::Bound(name) = &bindings.lsp
            && !code.lsp_caps.contains(name)
        {
            errors.push(format!(
                "REPL op `{op}` is documented as bound to LSP capability `{name}`, \
                 but it is not enabled in {LSP_SERVER}."
            ));
        }
    }

    // 3) MCP tools in code must appear somewhere in the doc.
    for tool in &code.mcp_tools {
        if !doc.mcp_tools.contains(tool) {
            errors.push(format!(
                "MCP tool `{tool}` is implemented in {MCP_SERVER} but missing from {PARITY_DOC}. \
                 Add it to the matching op row, or to the `MCP-Only Tools` section if surface-specific."
            ));
        }
    }

    // 4) REPL meta-commands in code must appear in the doc.
    for cmd in &code.repl_meta {
        if !doc.repl_meta.contains(cmd) {
            errors.push(format!(
                "REPL meta-command `{cmd}` is declared in {REPL_COMMANDS_TABLE} but missing from {PARITY_DOC}. \
                 Add it to the matching op row or to the `REPL Meta-Command Reference` table."
            ));
        }
    }

    // 4b) Every ReplCommandSpec table constant (the completion
    // vocabulary) must be referenced by classify_command in REPL_DISPATCH —
    // catches a tab-completable command with no dispatch path, the exact bug
    // that let `:actors`/`:kill`/`:inspect`/`:sessions` complete with no
    // dispatch arm behind them.
    for ident in &code.repl_command_consts {
        if !code.repl_command_dispatch_refs.contains(ident) {
            errors.push(format!(
                "REPL command `commands::{ident}` is declared in {REPL_COMMANDS_TABLE} \
                 (tab-completable) but classify_command in {REPL_DISPATCH} never references \
                 `commands::{ident}` — it would tab-complete with no dispatch path."
            ));
        }
    }

    // 5) LSP capabilities in code must appear in the doc.
    for cap in &code.lsp_caps {
        if !doc.lsp_caps.contains(cap) {
            errors.push(format!(
                "LSP capability `{cap}` is enabled in {LSP_SERVER} but missing from {PARITY_DOC}. \
                 Add it to the `LSP-Only Capabilities` section (or the matching op row)."
            ));
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // -----------------------------------------------------------------------
    // User-doc table checks (BT-5088).
    // -----------------------------------------------------------------------

    fn set(names: &[&str]) -> BTreeSet<String> {
        names.iter().map(|s| (*s).to_string()).collect()
    }

    #[test]
    fn mcp_table_matching_tool_list_is_clean() {
        let doc = "intro\n\n| MCP Tool | Description |\n|---|---|\n| `evaluate` | x |\n| `list_actors` | y |\n\nafter | `not_a_tool` |\n";
        let mut errors = Vec::new();
        check_mcp_tool_table(doc, &set(&["evaluate", "list_actors"]), &mut errors);
        assert!(errors.is_empty(), "{errors:?}");
    }

    #[test]
    fn mcp_table_reports_missing_and_phantom_tools() {
        let doc =
            "| MCP Tool | Description |\n|---|---|\n| `evaluate` | x |\n| `list_modules` | y |\n";
        let mut errors = Vec::new();
        check_mcp_tool_table(doc, &set(&["evaluate", "lint"]), &mut errors);
        assert_eq!(errors.len(), 2, "{errors:?}");
        assert!(
            errors
                .iter()
                .any(|e| e.contains("`lint`") && e.contains("missing"))
        );
        assert!(errors.iter().any(|e| e.contains("`list_modules`")));
    }

    #[test]
    fn mcp_table_missing_header_is_an_error() {
        let mut errors = Vec::new();
        check_mcp_tool_table("no table here", &set(&["evaluate"]), &mut errors);
        assert_eq!(errors.len(), 1);
    }

    const MANIFEST: &str = r#"{"contributes":{"configuration":{"properties":{
        "beamtalk.stdlibSourceDir":{"type":"string","default":""},
        "beamtalk.trace.server":{"type":"string","default":"off"},
        "beamtalk.workspace.autoConnect":{"type":"boolean","default":true}}}}}"#;

    #[test]
    fn vscode_settings_in_step_are_clean() {
        let readme = "| Setting | Default | Description |\n|---|---|---|\n| `beamtalk.stdlibSourceDir` | `\"\"` | a |\n| `beamtalk.trace.server` | `\"off\"` | b |\n| `beamtalk.workspace.autoConnect` | `true` | c |\n";
        let mut errors = Vec::new();
        check_vscode_settings(readme, MANIFEST, &mut errors);
        assert!(errors.is_empty(), "{errors:?}");
    }

    #[test]
    fn vscode_settings_drift_is_reported() {
        let readme = "| Setting | Default | Description |\n|---|---|---|\n| `beamtalk.stdlib.sourceDir` | `\"\"` | a |\n| `beamtalk.trace.server` | `\"verbose\"` | b |\n";
        let mut errors = Vec::new();
        check_vscode_settings(readme, MANIFEST, &mut errors);
        // renamed setting (one missing + one phantom), one wrong default, one missing
        assert_eq!(errors.len(), 4, "{errors:?}");
        assert!(
            errors.iter().any(
                |e| e.contains("`beamtalk.stdlib.sourceDir`") && e.contains("does not declare")
            )
        );
        assert!(
            errors
                .iter()
                .any(|e| e.contains("`beamtalk.trace.server`") && e.contains("defaults to"))
        );
    }

    #[test]
    fn repo_docs_match_code() {
        // The real files in this checkout: the same check `just check-surface-drift` runs.
        let root = find_repo_root().expect("repo root");
        let code = CodeInventory::scan(&root).expect("scan");
        let mut errors = Vec::new();
        check_user_docs(&root, &code, &mut errors);
        assert!(errors.is_empty(), "{errors:?}");
    }

    // -----------------------------------------------------------------------
    // REPL command table <-> dispatch cross-check scanners.
    // -----------------------------------------------------------------------

    #[test]
    fn production_portion_stops_at_test_module() {
        let src = "const A: u8 = 1;\n#[cfg(test)]\nmod tests {\n    const B: u8 = 2;\n}\n";
        assert_eq!(production_portion(src), "const A: u8 = 1;\n");
    }

    /// Regression for the `scan_repl_command_dispatch` bug: a stray
    /// `commands::IDENT` reference inside a `#[cfg(test)] mod` block sitting
    /// *between* two pieces of production code must not survive the strip —
    /// even though it isn't a single trailing test module the way
    /// `production_portion` assumes.
    #[test]
    fn strip_cfg_test_mod_blocks_removes_every_interleaved_test_module() {
        let src = "fn before() {}\n\
             #[cfg(test)]\n\
             mod first_tests {\n\
                 fn nested() { let x = commands::DECOY; }\n\
             }\n\
             fn classify_command() { let _ = commands::HELP; }\n\
             #[cfg(test)]\n\
             mod tests {\n\
                 fn helper() { let _ = commands::FLUSH; }\n\
             }\n";
        let stripped = strip_cfg_test_mod_blocks(src);
        assert!(stripped.contains("fn before()"));
        assert!(stripped.contains("commands::HELP"));
        assert!(!stripped.contains("commands::DECOY"));
        assert!(!stripped.contains("commands::FLUSH"));
    }

    #[test]
    fn strip_cfg_test_mod_blocks_leaves_non_mod_attributes_untouched() {
        let src = "#[cfg(test)]\nuse foo::Bar;\nfn prod() { let _ = commands::HELP; }\n";
        assert_eq!(strip_cfg_test_mod_blocks(src), src);
    }

    #[test]
    fn extract_repl_command_consts_finds_spec_constants_only() {
        let src = r#"
pub(crate) const HELP: ReplCommandSpec = ReplCommandSpec {
    name: ":help",
    aliases: &[":h", ":?"],
    help: "docs",
    takes_class_expr_arg: true,
};

pub(crate) const REPL_COMMAND_TABLE: &[&ReplCommandSpec] = &[&HELP];
"#;
        let mut out = BTreeSet::new();
        extract_repl_command_consts(src, &mut out);
        assert!(out.contains("HELP"));
        // The table slice itself is not a ReplCommandSpec — must be excluded.
        assert!(!out.contains("REPL_COMMAND_TABLE"));
    }

    #[test]
    fn extract_repl_command_consts_ignores_test_module_constants() {
        let src = "pub(crate) const HELP: ReplCommandSpec = ReplCommandSpec { name: \":help\", aliases: &[], help: \"\", takes_class_expr_arg: false };\n\
                   #[cfg(test)]\nmod tests {\n    const NOT_A_COMMAND: ReplCommandSpec = HELP;\n}\n";
        let mut out = BTreeSet::new();
        extract_repl_command_consts(src, &mut out);
        assert!(out.contains("HELP"));
        assert!(!out.contains("NOT_A_COMMAND"));
    }

    #[test]
    fn extract_repl_command_dispatch_refs_finds_uppercase_idents() {
        let src = "if commands::EXIT.is_form(word) { }\nif commands::HELP.is_form(word) { }\nfor f in commands::all_forms() {}\n";
        let mut out = BTreeSet::new();
        extract_repl_command_dispatch_refs(src, &mut out);
        assert!(out.contains("EXIT"));
        assert!(out.contains("HELP"));
        // Lowercase module functions (not table constants) must be excluded.
        assert!(!out.contains("all_forms"));
    }

    #[test]
    fn drift_flags_repl_command_with_no_dispatch_reference() {
        let doc = ParityDoc::default();
        let mut code = CodeInventory::default();
        code.repl_command_consts.insert("GHOST".into());
        // No matching entry in repl_command_dispatch_refs.
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(
            errors
                .iter()
                .any(|e| e.contains("commands::GHOST") && e.contains("never references"))
        );
    }

    #[test]
    fn drift_clean_when_repl_command_const_is_dispatched() {
        let doc = ParityDoc::default();
        let mut code = CodeInventory::default();
        code.repl_command_consts.insert("EXIT".into());
        code.repl_command_dispatch_refs.insert("EXIT".into());
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(
            !errors.iter().any(|e| e.contains("EXIT")),
            "unexpected errors: {errors:?}"
        );
    }

    #[test]
    fn parse_cell_treats_via_and_missing_as_surface_specific() {
        assert!(matches!(
            parse_cell("`via Workspace classes`"),
            CellState::SurfaceSpecific
        ));
        assert!(matches!(
            parse_cell("`MISSING (BT-2090)`"),
            CellState::SurfaceSpecific
        ));
    }

    #[test]
    fn parse_meta_cell_treats_via_and_missing_as_surface_specific() {
        assert!(matches!(
            parse_meta_cell("`via Workspace test`"),
            CellState::SurfaceSpecific
        ));
        assert!(matches!(
            parse_meta_cell("`MISSING (BT-2090)`"),
            CellState::SurfaceSpecific
        ));
    }

    #[test]
    fn is_non_binding_code_does_not_match_legitimate_names() {
        assert!(!is_non_binding_code("missingPlugin"));
        assert!(!is_non_binding_code("missingness"));
        assert!(!is_non_binding_code("viable"));
        assert!(is_non_binding_code("via Workspace classes"));
        assert!(is_non_binding_code("MISSING (BT-2090)"));
        assert!(is_non_binding_code("missing(BT-1)"));
    }

    #[test]
    fn reads_repl_ops_from_table_fixture() {
        let src = r#"[
  {"op":"eval","params":["code"],"optional":["trace"]},
  {"op":"health","params":[],"optional":[]}
]"#;
        let ops = repl_ops_from_table(src).unwrap();
        assert_eq!(ops, vec!["eval", "health"]);
        // Param names are not ops.
        assert!(!ops.contains(&"code".to_string()));
        assert!(repl_ops_from_table("{}").is_err());
        assert!(repl_ops_from_table(r#"[{"params":[]}]"#).is_err());
    }

    #[test]
    fn real_op_table_fixture_lists_ops() {
        let root = find_repo_root().expect("repo root");
        let text = fs::read_to_string(root.join(REPL_OP_TABLE)).expect("fixture");
        let ops = repl_ops_from_table(&text).unwrap();
        assert!(ops.contains(&"eval".to_string()));
        assert!(ops.contains(&"save-section".to_string()));
    }

    #[test]
    fn extracts_meta_literals() {
        let line = r#"        ":exit" | ":quit" | ":q" => return CommandResult::Exit,"#;
        let mut got = extract_meta_literals(line);
        got.sort();
        assert_eq!(got, vec![":exit", ":q", ":quit"]);
    }

    #[test]
    fn meta_literals_skip_non_command_strings() {
        let line = r#"            eprintln!("{e}");"#;
        assert!(extract_meta_literals(line).is_empty());
    }

    #[test]
    fn extracts_async_fn_name() {
        assert_eq!(
            extract_async_fn_name("    async fn evaluate("),
            Some("evaluate".into())
        );
        assert_eq!(
            extract_async_fn_name("    pub async fn complete<'a>("),
            Some("complete".into())
        );
        assert_eq!(
            extract_async_fn_name("    pub(crate) async fn evaluate("),
            Some("evaluate".into())
        );
        assert_eq!(
            extract_async_fn_name("    pub(super) async fn flush("),
            Some("flush".into())
        );
        assert!(extract_async_fn_name("fn not_async() {").is_none());
    }

    #[test]
    fn parses_capability_field() {
        assert_eq!(
            parse_capability_field("hover_provider: Some(HoverProviderCapability::Simple(true)),"),
            Some("hover_provider".to_string())
        );
        assert!(parse_capability_field("..Default::default()").is_none());
    }

    #[test]
    fn parses_meta_aliases() {
        let aliases = split_meta_aliases("`:exit` | `:quit`, `:q`");
        assert_eq!(aliases, vec![":exit", ":quit", ":q"]);
    }

    #[test]
    fn parses_unload_with_argument() {
        let aliases = split_meta_aliases("`:unload <class>`");
        assert_eq!(aliases, vec![":unload"]);
    }

    #[test]
    fn parse_cell_handles_surface_specific() {
        assert!(matches!(
            parse_cell("`surface-specific: offline compiler, no workspace`"),
            CellState::SurfaceSpecific
        ));
        assert!(matches!(parse_cell("--"), CellState::NotApplicable));
        assert!(matches!(
            parse_cell("`evaluate`"),
            CellState::Bound(ref s) if s == "evaluate"
        ));
        assert!(matches!(
            parse_cell("*(implicit: any expression)*"),
            CellState::SurfaceSpecific
        ));
    }

    fn make_doc(op: &str, mcp: &CellState) -> ParityDoc {
        let mut doc = ParityDoc::default();
        let bindings = OpBindings {
            cli: CellState::NotApplicable,
            repl_meta: CellState::NotApplicable,
            mcp: mcp.clone(),
            lsp: CellState::NotApplicable,
        };
        if let CellState::Bound(ref name) = bindings.mcp {
            doc.mcp_tools.insert(name.clone());
        }
        doc.ops.insert(op.to_string(), bindings);
        doc
    }

    #[test]
    fn drift_flags_undocumented_repl_op() {
        let doc = ParityDoc::default();
        let mut code = CodeInventory::default();
        code.repl_ops.insert("brand-new-op".into());
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(errors.iter().any(|e| e.contains("brand-new-op")));
    }

    #[test]
    fn drift_flags_undocumented_mcp_tool() {
        let doc = ParityDoc::default();
        let mut code = CodeInventory::default();
        code.mcp_tools.insert("undocumented_tool".into());
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(errors.iter().any(|e| e.contains("undocumented_tool")));
    }

    #[test]
    fn drift_flags_missing_mcp_binding() {
        let doc = make_doc("eval", &CellState::Bound("evaluate".into()));
        let mut code = CodeInventory::default();
        code.repl_ops.insert("eval".into());
        // No `evaluate` MCP tool wired in code → should error.
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(errors.iter().any(|e| e.contains("evaluate")));
    }

    #[test]
    fn drift_clean_when_doc_matches_code() {
        let doc = make_doc("eval", &CellState::Bound("evaluate".into()));
        let mut code = CodeInventory::default();
        code.repl_ops.insert("eval".into());
        code.mcp_tools.insert("evaluate".into());
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    }

    #[test]
    fn drift_accepts_surface_specific_without_binding() {
        let doc = make_doc("eval", &CellState::SurfaceSpecific);
        let mut code = CodeInventory::default();
        code.repl_ops.insert("eval".into());
        // Even without an MCP tool, `surface-specific` must not error.
        let mut errors = Vec::new();
        check_drift(&doc, &code, &mut errors);
        assert!(errors.is_empty(), "unexpected errors: {errors:?}");
    }

    #[test]
    fn parity_doc_loads_real_inventory() {
        let manifest_dir = env!("CARGO_MANIFEST_DIR");
        let path = Path::new(manifest_dir)
            .parent()
            .and_then(|p| p.parent())
            .map(|p| p.join("docs/development/surface-parity.md"))
            .expect("repo root");
        if !path.exists() {
            // Allow the test to be a no-op when run from a packaged crate.
            return;
        }
        let doc = ParityDoc::load(&path).expect("load parity doc");
        // Spot-check a handful of well-known entries that must always exist.
        assert!(doc.ops.contains_key("eval"), "eval op missing from doc");
        assert!(doc.mcp_tools.contains("evaluate"));
        assert!(doc.repl_meta.contains(":exit"));
        assert!(doc.lsp_caps.contains("textDocument/hover"));
    }

    // ADR 0082 Phase 3: LSP `executeCommand` registration
    // discovery + multi-binding cell harvesting.

    #[test]
    fn extract_beamtalk_lsp_commands_resolves_consts_from_array() {
        // Mock LSP server source containing both the CMD_* consts and the
        // BEAMTALK_LSP_COMMANDS array. The extractor should resolve each
        // identifier through its const and return the literal string value.
        let src = r#"
pub(crate) const CMD_FLUSH: &str = "beamtalk.flush";
pub(crate) const CMD_FLUSH_CLASS: &str = "beamtalk.flush.class";
pub(crate) const CMD_FLUSH_FILE: &str = "beamtalk.flush.file";
pub(crate) const CMD_FLUSH_KIND: &str = "beamtalk.flush.kind";
pub(crate) const CMD_SAVE_CLASS: &str = "beamtalk.saveClass";

pub(crate) const BEAMTALK_LSP_COMMANDS: &[&str] = &[
    CMD_FLUSH,
    CMD_FLUSH_CLASS,
    CMD_FLUSH_FILE,
    CMD_FLUSH_KIND,
    CMD_SAVE_CLASS,
];
"#;
        let mut commands = extract_beamtalk_lsp_commands(src);
        commands.sort();
        assert_eq!(
            commands,
            vec![
                "beamtalk.flush".to_string(),
                "beamtalk.flush.class".to_string(),
                "beamtalk.flush.file".to_string(),
                "beamtalk.flush.kind".to_string(),
                "beamtalk.saveClass".to_string(),
            ]
        );
    }

    #[test]
    fn extract_beamtalk_lsp_commands_returns_empty_when_array_absent() {
        // No `BEAMTALK_LSP_COMMANDS` array → no commands.
        let src = "pub(crate) const CMD_FLUSH: &str = \"beamtalk.flush\";";
        assert!(extract_beamtalk_lsp_commands(src).is_empty());
    }

    #[test]
    fn extract_beamtalk_lsp_commands_skips_unknown_const_tokens() {
        // A token in the array that has no matching const is silently
        // dropped — defensive against partial edits during refactors.
        let src = r#"
pub(crate) const CMD_FLUSH: &str = "beamtalk.flush";

pub(crate) const BEAMTALK_LSP_COMMANDS: &[&str] = &[
    CMD_FLUSH,
    CMD_GHOST,
];
"#;
        let commands = extract_beamtalk_lsp_commands(src);
        assert_eq!(commands, vec!["beamtalk.flush".to_string()]);
    }

    #[test]
    fn extract_lsp_caps_includes_execute_commands_when_provider_enabled() {
        let src = r#"
pub(crate) const CMD_FLUSH: &str = "beamtalk.flush";
pub(crate) const CMD_FLUSH_CLASS: &str = "beamtalk.flush.class";

pub(crate) const BEAMTALK_LSP_COMMANDS: &[&str] = &[
    CMD_FLUSH,
    CMD_FLUSH_CLASS,
];

fn _stub() -> () {
    let _caps = ServerCapabilities {
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        execute_command_provider: Some(ExecuteCommandOptions {
            commands: BEAMTALK_LSP_COMMANDS.iter().map(|s| (*s).to_string()).collect(),
        }),
    };
}
"#;
        let mut caps = BTreeSet::new();
        extract_lsp_caps(src, &mut caps);
        assert!(caps.contains("textDocument/hover"));
        assert!(caps.contains("executeCommand: beamtalk.flush"));
        assert!(caps.contains("executeCommand: beamtalk.flush.class"));
    }

    #[test]
    fn extract_lsp_caps_emits_three_call_hierarchy_names_for_one_provider() {
        // `call_hierarchy_provider` covers prepareCallHierarchy +
        // incomingCalls + outgoingCalls. The drift checker must emit all
        // three doc-side names so the parity row's enumerated set verifies.
        let src = r"
fn _stub() -> () {
    let _caps = ServerCapabilities {
        call_hierarchy_provider: Some(CallHierarchyServerCapability::Options(
            CallHierarchyOptions::default(),
        )),
    };
}
";
        let mut caps = BTreeSet::new();
        extract_lsp_caps(src, &mut caps);
        // Per the LSP spec, prepare lives under `textDocument/` because it
        // takes a text-document position; the follow-up RPCs live under
        // `callHierarchy/` because they take a `CallHierarchyItem`.
        assert!(caps.contains("textDocument/prepareCallHierarchy"));
        assert!(caps.contains("callHierarchy/incomingCalls"));
        assert!(caps.contains("callHierarchy/outgoingCalls"));
    }

    #[test]
    fn parity_doc_harvests_multiple_lsp_caps_from_one_cell() {
        // An LSP cell may list several capabilities (e.g. nav-query
        // wires textDocument/references and callHierarchy/*). `parse_cell`
        // captures only the first; the loop in `ingest_row` harvests the
        // rest. Verify the rest reach the inventory.
        let raw = "## Foo Operations\n\
                   | REPL op | CLI | Meta | MCP | LSP | Notes |\n\
                   |---|---|---|---|---|---|\n\
                   | `myop` | -- | -- | -- | `textDocument/references` / \
                   `callHierarchy/incomingCalls` / `callHierarchy/outgoingCalls` | foo |\n";
        // No /tmp hardcoding (AGENTS.md): use the OS temp dir + a
        // process-unique name so concurrent CI shards don't collide. This
        // crate has no dep on beamtalk-core::test_helpers, so we roll our
        // own minimal helper here.
        let tmp = std::env::temp_dir().join(format!(
            "beamtalk_drift_parity_lsp_{}_{}",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .map_or(0, |d| d.as_nanos()),
        ));
        std::fs::create_dir_all(&tmp).expect("create temp dir");
        let p = tmp.join("parity.md");
        std::fs::write(&p, raw).expect("write temp parity doc");
        let doc = ParityDoc::load(&p).expect("load");
        assert!(doc.lsp_caps.contains("textDocument/references"));
        assert!(doc.lsp_caps.contains("callHierarchy/incomingCalls"));
        assert!(doc.lsp_caps.contains("callHierarchy/outgoingCalls"));
        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[test]
    fn extract_lsp_caps_omits_execute_commands_when_provider_disabled() {
        // Provider not enabled → executeCommand entries should not appear
        // in the inventory, even if a BEAMTALK_LSP_COMMANDS array is
        // accidentally left behind.
        let src = r#"
pub(crate) const CMD_FLUSH: &str = "beamtalk.flush";

pub(crate) const BEAMTALK_LSP_COMMANDS: &[&str] = &[CMD_FLUSH];

fn _stub() -> () {
    let _caps = ServerCapabilities {
        hover_provider: Some(HoverProviderCapability::Simple(true)),
    };
}
"#;
        let mut caps = BTreeSet::new();
        extract_lsp_caps(src, &mut caps);
        assert!(caps.contains("textDocument/hover"));
        for cap in &caps {
            assert!(
                !cap.starts_with("executeCommand:"),
                "unexpected executeCommand entry: {cap}"
            );
        }
    }
}
