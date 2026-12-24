// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! LSP server implementation.
//!
//! **DDD Context:** Language Service
//!
//! Delegates all IDE operations to `SimpleLanguageService` + `ProjectIndex`.
//! Maps between LSP protocol types and beamtalk language service types.
//!
//! `Backend`'s own support methods live in [`core`]; the `LanguageServer`
//! trait impl below is dispatch only — larger handler bodies are inherent
//! `impl Backend` methods grouped by capability under [`handlers`], and the
//! reload listener, flush listener, command, config, hover, and conversion
//! helpers each have their own submodule.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::PathBuf;
use std::sync::{Arc, Mutex, RwLock};

use serde::{Deserialize, Serialize};

use crate::runtime::RuntimeClient;

use beamtalk_language_service::{CompletionKind, LanguageService, SimpleLanguageService};
use camino::Utf8PathBuf;
use tower_lsp::jsonrpc::Result;
use tower_lsp::lsp_types::notification::Notification as LspNotification;
use tower_lsp::lsp_types::{
    CallHierarchyIncomingCall, CallHierarchyIncomingCallsParams, CallHierarchyItem,
    CallHierarchyOutgoingCall, CallHierarchyOutgoingCallsParams, CallHierarchyPrepareParams,
    CodeAction, CodeActionKind, CodeActionOrCommand, CodeActionParams, CodeActionResponse,
    CompletionItem, CompletionItemKind, CompletionParams, CompletionResponse,
    DidChangeTextDocumentParams, DidChangeWatchedFilesParams, DidCloseTextDocumentParams,
    DidOpenTextDocumentParams, DidSaveTextDocumentParams, DocumentFormattingParams,
    DocumentRangeFormattingParams, DocumentSymbolParams, DocumentSymbolResponse, Documentation,
    ExecuteCommandParams, FoldingRange, FoldingRangeParams, GotoDefinitionParams,
    GotoDefinitionResponse, Hover, HoverContents, HoverParams, InitializeParams, InitializeResult,
    InitializedParams, MarkupContent, MarkupKind, MessageType, ParameterInformation,
    ParameterLabel, Range, ReferenceParams, SemanticTokensParams, SemanticTokensResult,
    SignatureHelp, SignatureHelpParams, SignatureInformation, SymbolInformation, TextEdit,
    TypeHierarchyItem, TypeHierarchyPrepareParams, TypeHierarchySubtypesParams,
    TypeHierarchySupertypesParams, Url, WorkspaceEdit, WorkspaceSymbolParams,
};
use tower_lsp::{Client, LanguageServer};

mod commands;
mod config;
mod convert;
mod core;
mod flush;
mod guard;
mod handlers;
mod hover;
mod listeners;
mod lock;
mod nav;
mod publish;
mod range_format;
mod reload;

pub(crate) use commands::CommandCall;
#[cfg(test)]
pub(in crate::server) use commands::build_command_expression;
pub(in crate::server) use commands::{
    CMD_FLUSH, CMD_FLUSH_CLASS, CMD_FLUSH_FILE, CMD_FLUSH_KIND, build_command_call,
};
pub(in crate::server) use config::PreloadConfig;
pub(in crate::server) use convert::{
    offset_to_position, position_to_offset, span_to_range, to_bt_position,
};
pub(in crate::server) use guard::{guard_notification, guard_request};
pub(in crate::server) use hover::{format_hover_documentation, stdlib_hover_policy_note};
#[cfg(test)]
pub(in crate::server) use lock::LockRecover;
pub(in crate::server) use lock::{RwLockRecover, read_service};

// The rest of this file's own code never names these — they exist purely so
// `tests/`'s `use super::*;` chain (through `tests/mod.rs`'s own
// `pub use super::*;`) keeps seeing the same flat namespace the pre-split
// `server.rs` gave every test module. Each glob overlaps an explicit import
// above (e.g. `commands::build_command_expression`); Rust resolves that in
// the explicit import's favor without a conflict.
#[cfg(test)]
pub(in crate::server) use crate::runtime::FlushFileKind;
#[cfg(test)]
pub(in crate::server) use beamtalk_core::source_analysis::Severity;
#[cfg(test)]
pub(in crate::server) use beamtalk_core::unparse::format_source;
#[cfg(test)]
pub(in crate::server) use beamtalk_language_service::{CallHierarchyTarget, DocumentSymbolKind};
#[cfg(test)]
pub(in crate::server) use commands::*;
#[cfg(test)]
pub(in crate::server) use config::*;
#[cfg(test)]
pub(in crate::server) use convert::*;
#[cfg(test)]
pub(in crate::server) use ecow::EcoString;
#[cfg(test)]
pub(in crate::server) use flush::*;
#[cfg(test)]
pub(in crate::server) use nav::*;
#[cfg(test)]
pub(in crate::server) use reload::*;
#[cfg(test)]
pub(in crate::server) use std::path::Path;
#[cfg(test)]
pub(in crate::server) use tower_lsp::lsp_types::{
    DiagnosticSeverity, DocumentChangeOperation, DocumentChanges, ImplementationProviderCapability,
    OneOf, Position, ResourceOp, SymbolKind,
};

/// Live reload-induced diagnostics (ADR 0105 Phase 1), double-keyed
/// by document URI and then by `(owner class name, changed class name)`.
/// Both levels of keying are load-bearing, not cosmetic:
///
/// * **Owner**: Beamtalk supports multiple classes defined in one `.bt` file
///   (e.g. `behaviour.bt`, `workspace.bt`), so two different caller
///   classes' reload-induced diagnostics can legitimately share a URI. A
///   flat `HashMap<Url, Vec<Diagnostic>>` would have one owner's `put`/clear
///   silently clobber a sibling owner's diagnostics in the same file.
/// * **Changed class**: a single caller can be broken by two *independently
///   reloading* classes (`Dashboard` calls both `Counter>>getCount` and
///   `Widget>>size`; each can go stale and get fixed on its own schedule).
///   Keying only by owner would have a later reload's `insert`/`remove`
///   clobber an earlier, still-valid finding from a *different* changed
///   class — mirrors `beamtalk_workspace_findings_store`'s `origin_key()`
///   (`{Owner, ChangedClass}`) server-side.
type ReloadDiagnosticsByUriAndOrigin =
    HashMap<Url, HashMap<(String, String), Vec<tower_lsp::lsp_types::Diagnostic>>>;

/// Params for the `beamtalk-lsp/fetchContent` custom request.
#[derive(Deserialize)]
pub struct FetchContentParams {
    /// A `beamtalk-stdlib:///ClassName.bt` URI identifying the file to fetch.
    pub uri: String,
}

/// Response for the `beamtalk-lsp/fetchContent` custom request.
#[derive(Debug, Serialize)]
pub struct FetchContentResult {
    /// The source content of the requested file.
    pub content: String,
}

/// Params for the `beamtalk-lsp/documentMoved` custom notification (ADR 0114
/// LSP follow-up) — see [`DocumentMoved`] for why it exists.
/// `#[serde(rename_all = "camelCase")]` matches every other LSP payload
/// (e.g. `lsp_types::RenameFile`'s `oldUri`/`newUri`), even though this type
/// isn't itself part of the upstream `lsp_types` crate.
#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct DocumentMovedParams {
    /// The `file://` URI the class's declaration lived at before the
    /// `renameTo:`/`moveClass:to:` flush moved it. Already gone from disk by
    /// the time this notification is sent — see [`apply_rename_class_move`].
    pub old_uri: Url,
    /// The `file://` URI the class's declaration now lives at.
    pub new_uri: Url,
}

/// A custom server-to-client LSP notification (ADR 0114 LSP follow-up):
/// `beamtalk-lsp/documentMoved`, `{oldUri, newUri}`.
///
/// **Why this exists:** a `renameTo:`/`moveClass:to:` flush's
/// `workspace/applyEdit` used to include a typed `RenameFile` resource
/// operation (`old_uri -> new_uri`), so an open editor tab would follow the
/// move. By the time that edit reaches the client, though, the runtime has
/// already renamed the file on disk and unlinked `old_uri` — and VS Code's
/// own `RenameOperation.perform()` treats "target already exists, source
/// already gone" as "nothing to do" and silently skips the move step
/// entirely (no error, but no editor-state retargeting either). See
/// docs/ADR/0114-class-and-method-rename.md's LSP section for the
/// resulting design.
///
/// This notification is this project's first-party VS Code extension's
/// replacement mechanism: it doesn't ask the client to perform a filesystem
/// rename at all (there is nothing left to rename by the time it fires),
/// just tells a listening client which editor URI to retarget. The
/// extension (`editors/vscode/src/extension.ts`'s `handleDocumentMoved`,
/// mirroring the existing `beamtalk-lsp/fetchContent` custom-request
/// precedent used by `StdlibContentProvider`) closes any open tab at
/// `old_uri` and reopens `new_uri` in its place. Any other LSP client
/// ignores an unrecognised notification per the LSP spec, so it sees the
/// documented degraded (no-crash, no-retarget) outcome — the same one the
/// dropped `RenameFile` op silently produced in VS Code, just without the
/// misleading implication that a real filesystem rename request was made.
enum DocumentMoved {}

impl LspNotification for DocumentMoved {
    type Params = DocumentMovedParams;

    const METHOD: &'static str = "beamtalk-lsp/documentMoved";
}

/// LSP backend wrapping `SimpleLanguageService`.
pub struct Backend {
    /// LSP client handle for sending notifications and responses.
    client: Client,
    /// The underlying language service, behind a `RwLock` (BT-6042): queries
    /// take a shared read lock (on the blocking pool, via
    /// [`lock::read_service`]) and run concurrently; only mutators
    /// (`update_file`, preload, config) take the write lock. No guard is held
    /// across an `.await`. `Arc`-wrapped (ADR 0105 Phase 1) so the detached
    /// reload-check listener task (spawned once, outlives any single
    /// request handler's `&self` borrow) can recompute *static* diagnostics
    /// and merge them with reload-induced ones when it republishes — the
    /// same reason [`Self::versions`] is
    /// `Arc`-wrapped.
    service: Arc<RwLock<SimpleLanguageService>>,
    /// Last known LSP document version by file path.
    versions: Arc<Mutex<HashMap<Utf8PathBuf, i32>>>,
    /// Per-path generation, bumped only by `did_open` (never by `did_change`)
    /// and read by `did_close` to detect a same-path reopen racing its own
    /// (I/O-bearing) disk re-index. Deliberately *not* `versions`: an
    /// ordinary `did_change` also bumps that map's value, and a version
    /// snapshot/recheck against it can't tell "this path was reopened —
    /// back off" apart from "this path was merely edited while its close was
    /// in flight — proceed, the edit is moot, we're closing regardless". A
    /// dedicated counter that only a genuine reopen touches makes that
    /// distinction unambiguous. See `did_close`'s doc for the full race.
    open_generation: Mutex<HashMap<Utf8PathBuf, u64>>,
    /// Serialises "apply editor text + record its version" (`did_open`,
    /// `did_change`) so a `did_open` that awaited a registry load cannot
    /// write its older text over a newer `did_change` (BT-5078). Never held
    /// across an `.await`; taken before `service`/`versions`.
    text_sync: Mutex<()>,
    /// Serialises sending `publishDiagnostics` against `did_close`'s clearing
    /// publish, so a publish racing a close cannot leave ghost diagnostics on
    /// a closed tab (BT-5078).
    publish_lock: Arc<tokio::sync::Mutex<()>>,
    /// Source for `open_generation`'s values — monotonic and global (not
    /// per-path) is sufficient: `did_close` only ever compares one path's
    /// before/after value against itself, never across paths.
    next_open_generation: std::sync::atomic::AtomicU64,
    /// Paths of documents that have received `didChange` notifications since
    /// their last `didSave` / `didOpen`. The editor's in-memory copy is the
    /// source of truth for these — the on-disk bytes are stale and so is the
    /// runtime's class registry (which only sees compiled / flushed source).
    /// Used by [`Backend::document_symbol`] to bypass the runtime path when
    /// answering the outline for an unsaved buffer.
    dirty_files: Mutex<HashSet<Utf8PathBuf>>,
    /// Monotonic generation counter used to debounce `didChange` diagnostics per URI.
    diagnostic_generation: Arc<Mutex<HashMap<Url, u64>>>,
    /// Each open file's interface as other files were last re-checked
    /// against, recorded at `did_open` and whenever a parse-error-free edit
    /// changed it (BT-5188). A debounced
    /// edit compares against this, not against the previous keystroke, so a
    /// superseded rename is not lost (BT-5078) and recovery from a
    /// mid-typing parse error does not count as a change.
    interface_baselines: Arc<Mutex<HashMap<Utf8PathBuf, handlers::InterfaceBaseline>>>,
    /// The state a diagnostics publish reads, shared with the cross-file
    /// republish worker (BT-5188).
    publisher: publish::Publisher,
    /// Coalesces "re-check the other open files" requests (BT-5188).
    cross_file_republish: Arc<publish::CrossFileRepublish>,
    /// Deferred preload config captured at initialize and consumed after handshake.
    /// A startup preload that panicked puts it back for a retry (BT-5188).
    preload_config: Mutex<Option<PreloadConfig>>,
    /// Startup preload attempts that panicked (BT-5188); bounds the retries.
    startup_preload_failures: std::sync::atomic::AtomicU32,
    /// Failed loads per package root discovered from an open file (BT-5731);
    /// bounds the retries as `startup_preload_failures` does for the startup
    /// preload.
    root_preload_failures: Mutex<core::RootPreloadFailures>,
    /// Paths of stdlib files loaded during preload; used to emit `beamtalk-stdlib://` URIs.
    stdlib_paths: Arc<Mutex<HashSet<Utf8PathBuf>>>,
    /// What the client declared about `WorkspaceEdit` support (for rename).
    rename_caps: Mutex<handlers::RenameClientCaps>,
    /// Workspace roots discovered at initialization, plus any package root
    /// registered later by `did_open`'s per-file discovery (BT-4158); used
    /// for native delegate `.erl` lookup, `did_close`'s preload coverage
    /// check, and per-root manifest / type-cache loading.
    workspace_roots: Mutex<Vec<PathBuf>>,
    /// Serializes the root-loading sequences — the startup one in
    /// `initialized` and each per-file package root `did_open` registers —
    /// so their whole-session `set_root_packages` / `set_native_types` /
    /// `set_diagnostics_overrides` writes cannot interleave and drop a root.
    root_load_lock: tokio::sync::Mutex<()>,
    /// Per-root accumulated Erlang FFI type cache (BT-4383): which roots
    /// have been extracted, and the union of their registries and
    /// project-known Erlang modules. `load_type_cache` extracts only roots
    /// not yet in here and merges, so opening the Nth package root under a
    /// parent folder costs one root's extraction rather than N.
    type_cache: Mutex<LoadedTypeCache>,
    /// Session-wide preload file budget still available (BT-4383). Starts at
    /// `PRELOAD_MAX_FILES`; the startup preload and every per-root load
    /// `did_open` triggers draw from it, so the total number of preloaded
    /// files stays bounded however many package roots get opened.
    preload_budget_remaining: Mutex<usize>,
    /// Sticky "some preload walk had only partial coverage" flag (BT-4383).
    /// Once any root load exhausts the budget, no later load — notably the
    /// startup preload over `config.roots`, which may run after a
    /// `did_open` root load — may claim project completeness (ADR 0100
    /// Rule 2).
    preload_coverage_partial: std::sync::atomic::AtomicBool,
    /// Test seam (BT-4383): make the next per-root preload walk task fail,
    /// exercising the unregister-and-retry path.
    #[cfg(test)]
    fail_next_root_walk: std::sync::atomic::AtomicBool,
    /// Test seam (BT-5188): panic inside the next startup or package-root
    /// preload, after its guards are armed.
    #[cfg(test)]
    panic_next_preload: std::sync::atomic::AtomicBool,
    /// Test seam (BT-5188, BT-5774): make this many of the next
    /// watched-files batch tasks fail.
    #[cfg(test)]
    fail_watched_batches: std::sync::atomic::AtomicUsize,
    /// Test seam (BT-4383): every root `load_type_cache` actually extracted,
    /// in order, so tests can assert each root is extracted once.
    #[cfg(test)]
    type_cache_extractions: Mutex<Vec<PathBuf>>,
    /// Test seam (BT-4383): when set, what `load_type_cache` reads for every
    /// root, so tests don't depend on the machine's OTP type data.
    #[cfg(test)]
    type_cache_outcome: Mutex<Option<beamtalk_core::ffi_type_specs::ExtractedTypeSpecs>>,
    /// Cached OTP lib directory (e.g., `/usr/lib/erlang/lib`); resolved once at startup.
    otp_lib_dir: Mutex<Option<PathBuf>>,
    /// ADR 0082 Phase 3: lazy-attached WebSocket client to the
    /// running workspace, used for `workspace/executeCommand` dispatch and
    /// `flush_completed` push subscription. Lives behind a `tokio` mutex so
    /// async `executeCommand` handlers can attach on demand without blocking
    /// the LSP service thread.
    runtime: tokio::sync::Mutex<Option<RuntimeClient>>,
    /// ADR 0082 Phase 3: handle to the flush-event listener task
    /// that consumes `FlushEvent`s from the runtime client and emits
    /// `workspace/applyEdit` per touched file.
    flush_listener: tokio::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// handle to the class-changed-event listener task that
    /// drains `ClassChangedEvent`s (debug-logged; nothing caches nav results).
    class_changed_listener: tokio::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// feature flag — when true and a runtime is attached, the
    /// LSP delegates navigation queries (find-references / implementation
    /// / call-hierarchy / type-hierarchy) to the workspace via
    /// `nav-query`. When false (the default), all nav queries use the
    /// in-process AST walker. Read once from the `initialize` params'
    /// `initializationOptions.delegateToRuntime` field and never mutated
    /// after that — atomic for cheap concurrent reads from nav handlers.
    delegate_to_runtime: std::sync::atomic::AtomicBool,
    /// ADR 0105 Phase 1: handle to the reload-check-event listener
    /// task that consumes `ReloadCheckEvent`s and publishes/clears
    /// reload-induced diagnostics.
    reload_check_listener: tokio::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
    /// ADR 0105 Phase 1: currently-live reload-induced diagnostics,
    /// keyed by document URI and then by owner class name (see
    /// [`ReloadDiagnosticsByUriAndOrigin`] for why the owner keying matters).
    /// Populated/replaced wholesale per owner by [`reload_check_listener`]
    /// (clearing-by-replacement — an owner with no current findings has its
    /// entry removed, not left stale), and merged into every
    /// [`Backend::publish_diagnostics`] call so a subsequent
    /// `didChange`-triggered republish doesn't silently drop them.
    reload_diagnostics: Arc<std::sync::Mutex<ReloadDiagnosticsByUriAndOrigin>>,
}

/// The Erlang FFI type cache accumulated across the workspace roots loaded
/// so far (BT-4383). `NativeTypeRegistry::merge` (keep-on-collision) and the
/// known-modules set are unions, so a newly registered root can be extracted
/// alone and merged in — earlier-loaded roots win a module collision.
#[derive(Default)]
pub(in crate::server) struct LoadedTypeCache {
    /// Roots whose types were all read and merged into `registry`.
    roots: HashSet<PathBuf>,
    registry: beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry,
    /// What could be read of each root that is read again on the next load.
    /// Not in `registry`, whose entries win over later ones: a module of which
    /// only the project's stubs are known would hide the module read in full.
    incomplete:
        BTreeMap<PathBuf, beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry>,
    known_erlang_modules: beamtalk_core::ffi_type_specs::KnownErlangModules,
    /// What the user was told about missing types, so that a retry that fails
    /// in the same way is silent.
    announced: HashSet<String>,
}

impl LoadedTypeCache {
    /// Every type read so far; a root read in full wins over the incomplete ones.
    fn all_types(&self) -> beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry {
        let mut all = self.registry.clone();
        for incomplete in self.incomplete.values() {
            all.merge(incomplete.clone());
        }
        all
    }
}

#[tower_lsp::async_trait]
impl LanguageServer for Backend {
    async fn initialize(&self, params: InitializeParams) -> Result<InitializeResult> {
        guard_request(
            "initialize",
            async move { self.handle_initialize(params).await },
        )
        .await
    }

    async fn initialized(&self, params: InitializedParams) {
        guard_notification("initialized", async move {
            self.handle_initialized(params).await;
        })
        .await;
    }

    async fn shutdown(&self) -> Result<()> {
        guard_request("shutdown", async move { self.handle_shutdown().await }).await
    }

    async fn did_open(&self, params: DidOpenTextDocumentParams) {
        guard_notification("did_open", async move {
            self.handle_did_open(params).await;
        })
        .await;
    }

    async fn did_change(&self, params: DidChangeTextDocumentParams) {
        guard_notification("did_change", async move {
            self.handle_did_change(params).await;
        })
        .await;
    }

    async fn did_close(&self, params: DidCloseTextDocumentParams) {
        guard_notification("did_close", async move {
            self.handle_did_close(params).await;
        })
        .await;
    }

    async fn did_save(&self, params: DidSaveTextDocumentParams) {
        guard_notification("did_save", async move {
            self.handle_did_save(params).await;
        })
        .await;
    }

    async fn did_change_watched_files(&self, params: DidChangeWatchedFilesParams) {
        guard_notification("did_change_watched_files", async move {
            self.handle_did_change_watched_files(params).await;
        })
        .await;
    }

    /// Returns completion items for the cursor position.
    async fn completion(&self, params: CompletionParams) -> Result<Option<CompletionResponse>> {
        guard_request("completion", async move {
            let uri = &params.text_document_position.text_document.uri;
            let Some(path) = self.resolve_path_for_uri(uri) else {
                return Ok(None);
            };

            let position = params.text_document_position.position;
            // BT-6042: analysis on the blocking pool, under a read lock.
            let Some(items) = read_service(&self.service, move |svc| {
                let source = svc.file_source(&path)?;
                let pos = to_bt_position(position, &source);
                let items: Vec<CompletionItem> = svc
                    .completions(&path, pos)
                    .into_iter()
                    .map(|c| CompletionItem {
                        label: c.label.to_string(),
                        kind: Some(match c.kind {
                            CompletionKind::Function => CompletionItemKind::FUNCTION,
                            CompletionKind::Variable => CompletionItemKind::VARIABLE,
                            CompletionKind::Class => CompletionItemKind::CLASS,
                            CompletionKind::Module => CompletionItemKind::MODULE,
                            CompletionKind::Keyword => CompletionItemKind::KEYWORD,
                            CompletionKind::Field => CompletionItemKind::FIELD,
                        }),
                        detail: c.detail.map(|d| d.to_string()),
                        documentation: c.documentation.map(|d| {
                            Documentation::MarkupContent(MarkupContent {
                                kind: MarkupKind::Markdown,
                                value: d.to_string(),
                            })
                        }),
                        ..Default::default()
                    })
                    .collect();
                Some(items)
            })
            .await
            else {
                return Ok(None);
            };

            if items.is_empty() {
                Ok(None)
            } else {
                Ok(Some(CompletionResponse::Array(items)))
            }
        })
        .await
    }

    /// Returns hover information (type/docs) for the symbol at the cursor.
    async fn hover(&self, params: HoverParams) -> Result<Option<Hover>> {
        guard_request("hover", async move {
            let uri = &params.text_document_position_params.text_document.uri;
            let Some(path) = self.resolve_path_for_uri(uri) else {
                return Ok(None);
            };

            let position = params.text_document_position_params.position;
            // BT-6042: analysis on the blocking pool, under a read lock.
            let result = read_service(&self.service, move |svc| {
                let source = svc.file_source(&path);
                let src = source.as_deref()?;
                let pos = to_bt_position(position, src);
                let h = svc.hover(&path, pos)?;
                let mut value = h.contents.to_string();
                if let Some(doc) = h.documentation.as_deref() {
                    value.push_str("\n\n");
                    value.push_str(&format_hover_documentation(doc));
                }
                if let Some(stdlib_note) = stdlib_hover_policy_note(svc, &h) {
                    value.push_str("\n\n");
                    value.push_str(&stdlib_note);
                }
                Some(Hover {
                    contents: HoverContents::Markup(MarkupContent {
                        kind: MarkupKind::Markdown,
                        value,
                    }),
                    range: Some(span_to_range(h.span, src)),
                })
            })
            .await;
            Ok(result)
        })
        .await
    }

    /// Returns signature help for the method being called at the cursor.
    async fn signature_help(&self, params: SignatureHelpParams) -> Result<Option<SignatureHelp>> {
        guard_request("signature_help", async move {
            let uri = &params.text_document_position_params.text_document.uri;
            let Some(path) = self.resolve_path_for_uri(uri) else {
                return Ok(None);
            };

            let position = params.text_document_position_params.position;
            // BT-6042: analysis on the blocking pool, under a read lock.
            let Some(help) = read_service(&self.service, move |svc| {
                let source = svc.file_source(&path)?;
                let pos = to_bt_position(position, &source);
                Some(svc.signature_help(&path, pos))
            })
            .await
            else {
                return Ok(None);
            };

            Ok(help.map(|h| {
                let signatures = h
                    .signatures
                    .into_iter()
                    .map(|sig| {
                        let parameters = Some(
                            sig.parameters
                                .into_iter()
                                .map(|p| ParameterInformation {
                                    label: ParameterLabel::Simple(p.label.to_string()),
                                    documentation: p.documentation.map(|d| {
                                        Documentation::MarkupContent(MarkupContent {
                                            kind: MarkupKind::Markdown,
                                            value: d.to_string(),
                                        })
                                    }),
                                })
                                .collect(),
                        );
                        SignatureInformation {
                            label: sig.label.to_string(),
                            documentation: sig.documentation.map(|d| {
                                Documentation::MarkupContent(MarkupContent {
                                    kind: MarkupKind::Markdown,
                                    value: d.to_string(),
                                })
                            }),
                            parameters,
                            active_parameter: None,
                        }
                    })
                    .collect();
                SignatureHelp {
                    signatures,
                    active_signature: Some(h.active_signature),
                    active_parameter: Some(h.active_parameter),
                }
            }))
        })
        .await
    }

    async fn goto_definition(
        &self,
        params: GotoDefinitionParams,
    ) -> Result<Option<GotoDefinitionResponse>> {
        guard_request("goto_definition", async move {
            self.handle_goto_definition(params).await
        })
        .await
    }

    async fn references(
        &self,
        params: ReferenceParams,
    ) -> Result<Option<Vec<tower_lsp::lsp_types::Location>>> {
        guard_request(
            "references",
            async move { self.handle_references(params).await },
        )
        .await
    }

    async fn prepare_rename(
        &self,
        params: tower_lsp::lsp_types::TextDocumentPositionParams,
    ) -> Result<Option<tower_lsp::lsp_types::PrepareRenameResponse>> {
        guard_request("prepare_rename", async move {
            self.handle_prepare_rename(params).await
        })
        .await
    }

    async fn rename(
        &self,
        params: tower_lsp::lsp_types::RenameParams,
    ) -> Result<Option<WorkspaceEdit>> {
        guard_request("rename", async move { self.handle_rename(params).await }).await
    }

    async fn goto_implementation(
        &self,
        params: tower_lsp::lsp_types::request::GotoImplementationParams,
    ) -> Result<Option<tower_lsp::lsp_types::request::GotoImplementationResponse>> {
        guard_request("goto_implementation", async move {
            self.handle_goto_implementation(params).await
        })
        .await
    }

    async fn prepare_call_hierarchy(
        &self,
        params: CallHierarchyPrepareParams,
    ) -> Result<Option<Vec<CallHierarchyItem>>> {
        guard_request("prepare_call_hierarchy", async move {
            self.handle_prepare_call_hierarchy(params).await
        })
        .await
    }

    async fn prepare_type_hierarchy(
        &self,
        params: TypeHierarchyPrepareParams,
    ) -> Result<Option<Vec<TypeHierarchyItem>>> {
        guard_request("prepare_type_hierarchy", async move {
            self.handle_prepare_type_hierarchy(params).await
        })
        .await
    }

    async fn incoming_calls(
        &self,
        params: CallHierarchyIncomingCallsParams,
    ) -> Result<Option<Vec<CallHierarchyIncomingCall>>> {
        guard_request("incoming_calls", async move {
            self.handle_incoming_calls(params).await
        })
        .await
    }

    async fn outgoing_calls(
        &self,
        params: CallHierarchyOutgoingCallsParams,
    ) -> Result<Option<Vec<CallHierarchyOutgoingCall>>> {
        guard_request("outgoing_calls", async move {
            self.handle_outgoing_calls(params).await
        })
        .await
    }

    async fn supertypes(
        &self,
        params: TypeHierarchySupertypesParams,
    ) -> Result<Option<Vec<TypeHierarchyItem>>> {
        guard_request(
            "supertypes",
            async move { self.handle_supertypes(params).await },
        )
        .await
    }

    async fn subtypes(
        &self,
        params: TypeHierarchySubtypesParams,
    ) -> Result<Option<Vec<TypeHierarchyItem>>> {
        guard_request(
            "subtypes",
            async move { self.handle_subtypes(params).await },
        )
        .await
    }

    async fn document_symbol(
        &self,
        params: DocumentSymbolParams,
    ) -> Result<Option<DocumentSymbolResponse>> {
        guard_request("document_symbol", async move {
            self.handle_document_symbol(params).await
        })
        .await
    }

    async fn folding_range(&self, params: FoldingRangeParams) -> Result<Option<Vec<FoldingRange>>> {
        guard_request("folding_range", async move {
            self.handle_folding_range(params).await
        })
        .await
    }

    async fn semantic_tokens_full(
        &self,
        params: SemanticTokensParams,
    ) -> Result<Option<SemanticTokensResult>> {
        guard_request("semantic_tokens_full", async move {
            self.handle_semantic_tokens_full(params).await
        })
        .await
    }

    async fn symbol(
        &self,
        params: WorkspaceSymbolParams,
    ) -> Result<Option<Vec<SymbolInformation>>> {
        guard_request("symbol", async move { self.handle_symbol(params).await }).await
    }

    /// Formats the entire document using the Beamtalk unparser.
    ///
    /// `FormattingOptions` (tab size, `insertSpaces`, trim/final-newline flags)
    /// are deliberately ignored (BT-5109): Beamtalk has one canonical style,
    /// the same one `beamtalk fmt` and the MCP formatter produce, so an editor
    /// setting must not make the LSP disagree with them.
    async fn formatting(&self, params: DocumentFormattingParams) -> Result<Option<Vec<TextEdit>>> {
        guard_request("formatting", async move {
            Ok(self.format_document(&params.text_document.uri))
        })
        .await
    }

    /// Formats the document for a selected range.
    ///
    /// The unparser is a whole-module operation, so the document is formatted
    /// as a whole and only the edits inside the top-level constructs
    /// overlapping the selected range are returned; text outside them is left
    /// untouched (BT-5080).
    async fn range_formatting(
        &self,
        params: DocumentRangeFormattingParams,
    ) -> Result<Option<Vec<TextEdit>>> {
        guard_request("range_formatting", async move {
            let Some((edits, unapplied)) =
                self.format_document_range(&params.text_document.uri, params.range)
            else {
                return Ok(None);
            };
            if unapplied > 0 {
                // BT-5188: never leave the selection silently unformatted.
                self.client
                    .show_message(
                        tower_lsp::lsp_types::MessageType::WARNING,
                        format!(
                            "{unapplied} formatting change(s) in the selection could not be \
                             applied without also changing the code next to it. Format the \
                             whole document to apply them."
                        ),
                    )
                    .await;
            }
            Ok(Some(edits))
        })
        .await
    }

    /// Returns code actions available at the requested range.
    ///
    /// Surfaces "Add annotation: -> `ClassName`" quick-fixes for
    /// unannotated methods whose return type the `TypeChecker` can infer
    /// (ADR 0045 Phase 1b), and the ADR 0133 "return the value instead" fix
    /// on the escaping-block diagnostic (BT-3914). Each action's edits are
    /// sent as one `WorkspaceEdit`.
    #[expect(
        clippy::cast_possible_truncation,
        reason = "source files over 4GB are not supported"
    )]
    async fn code_action(&self, params: CodeActionParams) -> Result<Option<CodeActionResponse>> {
        guard_request("code_action", async move {
            let uri = &params.text_document.uri;
            let Some(path) = self.resolve_path_for_uri(uri) else {
                return Ok(None);
            };
            // Stdlib files are read-only; no code actions.
            if uri.scheme() == "beamtalk-stdlib" {
                return Ok(None);
            }

            let (source, actions) = {
                let svc = self.service.read_recover();
                let Some(source) = svc.file_source(&path) else {
                    return Ok(None);
                };
                let range = &params.range;
                let start_offset = position_to_offset(range.start, &source) as u32;
                let end_offset = position_to_offset(range.end, &source) as u32;
                let actions = svc.code_actions(&path, start_offset, end_offset);
                (source, actions)
            };

            if actions.is_empty() {
                return Ok(Some(vec![]));
            }

            let lsp_actions: CodeActionResponse = actions
                .into_iter()
                .map(|action| {
                    let text_edits = action
                        .edits
                        .iter()
                        .map(|edit| TextEdit {
                            range: Range {
                                start: offset_to_position(edit.span.start() as usize, &source),
                                end: offset_to_position(edit.span.end() as usize, &source),
                            },
                            new_text: edit.new_text.to_string(),
                        })
                        .collect();
                    let mut changes = HashMap::new();
                    changes.insert(uri.clone(), text_edits);
                    let lsp_action = CodeAction {
                        title: action.title.to_string(),
                        kind: Some(CodeActionKind::QUICKFIX),
                        edit: Some(WorkspaceEdit {
                            changes: Some(changes),
                            ..Default::default()
                        }),
                        // Never preferred: the ADR 0133 "assign the result"
                        // fix is right only when the callee answers its block's
                        // value, which the user must check (no auto-apply).
                        is_preferred: Some(false),
                        ..Default::default()
                    };
                    CodeActionOrCommand::CodeAction(lsp_action)
                })
                .collect();

            Ok(Some(lsp_actions))
        })
        .await
    }

    /// ADR 0082 Phase 3: dispatch `workspace/executeCommand`.
    ///
    /// Each LSP command compiles to a Beamtalk expression submitted via the
    /// existing `evaluate` REPL op on the attached workspace. Per ADR 0082
    /// the language is the API — there are no new workspace-side ops. This
    /// handler:
    ///
    /// 1. Looks up the command and builds the Beamtalk expression (see
    ///    [`build_command_expression`]).
    /// 2. Attaches to a running workspace lazily if not already attached (see
    ///    [`Backend::ensure_runtime_attached`]).
    /// 3. Submits the expression and returns the result value to the editor.
    ///
    /// A missing workspace (`beamtalk run .` not active) surfaces a friendly
    /// `MessageType::WARNING` log to the client and an `internal_error`
    /// JSON-RPC response so the editor's progress UI ends cleanly. Structured
    /// runtime errors (`#beamtalk_error{}`) come back through `ReplResponse`
    /// and are forwarded as the command result so editors can surface the
    /// detail to the user.
    async fn execute_command(
        &self,
        params: ExecuteCommandParams,
    ) -> Result<Option<serde_json::Value>> {
        guard_request("execute_command", async move {
            let call = match build_command_call(&params.command, &params.arguments) {
                Ok(call) => call,
                Err(msg) => {
                    self.client
                        .log_message(
                            MessageType::WARNING,
                            format!("executeCommand {}: {msg}", params.command),
                        )
                        .await;
                    return Err(tower_lsp::jsonrpc::Error::invalid_params(msg));
                }
            };

            let runtime = match self.ensure_runtime_attached().await {
                Ok(client) => client,
                Err(e) => {
                    let detail = format!(
                        "Beamtalk LSP could not reach a running workspace for executeCommand `{}`. \
                     Start `beamtalk run .` (or `beamtalk repl`) against this project and retry. \
                     ({e})",
                        params.command
                    );
                    self.client.log_message(MessageType::WARNING, &detail).await;
                    let mut err = tower_lsp::jsonrpc::Error::internal_error();
                    err.message = detail.into();
                    return Err(err);
                }
            };

            // `beamtalk.removeMethod`'s `ifAbsent` fallback is a second call,
            // sent only when the first reply says the selector was absent.
            // `answered` is the call whose reply this is, so a fallback's eval
            // value is never read for `ChangeLog` warnings.
            let (answered, sent) = match runtime.send_call(&call).await {
                Ok(response) => match call.fallback(&response) {
                    Some(next) => {
                        let reply = runtime.send_call(&next).await;
                        (next, reply)
                    }
                    None => (call, Ok(response)),
                },
                Err(e) => (call, Err(e)),
            };
            match sent {
                Ok(response) => {
                    if response.is_error() {
                        let msg = response
                            .error_message()
                            .unwrap_or("workspace evaluator returned an error");
                        self.client
                            .log_message(
                                MessageType::WARNING,
                                format!("executeCommand {}: {msg}", params.command),
                            )
                            .await;
                        // Forward structured Beamtalk evaluator errors as the
                        // command result so editors can surface the rich payload
                        // (matches the docstring above). Reserve JSON-RPC errors
                        // for transport/parameter failures.
                        let value = response.value.clone().unwrap_or_else(|| {
                            serde_json::json!({
                                "error": msg,
                                "status": response.status,
                            })
                        });
                        return Ok(Some(value));
                    }
                    // Log each warning, as MCP and LiveView surface theirs: a
                    // ChangeLog entry that could not be recorded (so `flush`
                    // will not write the file), or a class load whose protocol
                    // recheck kept the old provisions (BT-5776). The value
                    // keeps `warnings` too.
                    let mut warnings = command_warnings(&answered, &response);
                    warnings.extend(flush_conflicts(&params.command, &response));
                    for warning in &warnings {
                        self.client
                            .log_message(
                                MessageType::WARNING,
                                format!("executeCommand {}: {warning}", params.command),
                            )
                            .await;
                    }
                    let pretty = response.value_json_string();
                    let value = response.value.unwrap_or(serde_json::Value::Null);
                    // The INFO line would repeat a ChangeLog-recording value's
                    // warnings, already logged above.
                    let has_warnings = answered.records_change() && !warnings.is_empty();
                    if !pretty.is_empty() && !has_warnings {
                        self.client
                            .log_message(
                                MessageType::INFO,
                                format!("executeCommand {}: {pretty}", params.command),
                            )
                            .await;
                    }
                    Ok(Some(value))
                }
                Err(e) => {
                    let detail = format!("executeCommand {}: runtime error: {e}", params.command);
                    self.client.log_message(MessageType::WARNING, &detail).await;
                    let mut err = tower_lsp::jsonrpc::Error::internal_error();
                    err.message = detail.into();
                    Err(err)
                }
            }
        })
        .await
    }
}

/// The files a flush did not write, as `:flush` shows them. Nothing for a flush without
/// conflicts or another command.
fn flush_conflicts(
    command: &str,
    response: &beamtalk_repl_protocol::ReplResponse,
) -> Option<String> {
    if !matches!(
        command,
        CMD_FLUSH | CMD_FLUSH_CLASS | CMD_FLUSH_FILE | CMD_FLUSH_KIND
    ) {
        return None;
    }
    let report = beamtalk_repl_protocol::format::format_flush_result(response.value.as_ref()?);
    report.has_conflicts.then_some(report.text)
}

/// The warnings a command's reply carries, one log line each: an editing op's
/// reply value `warnings` (`save-class`, `remove-method`: a `ChangeLog` entry
/// that could not be recorded), or an eval reply's warnings (a class load's
/// protocol recheck that kept the old provisions, BT-5776, or a compile
/// warning of the command's expression). `call` is the call that produced
/// `response`, so an `ifAbsent` fallback's eval reply is read as an eval.
fn command_warnings(
    call: &CommandCall,
    response: &beamtalk_repl_protocol::ReplResponse,
) -> Vec<String> {
    if call.records_change() {
        return beamtalk_repl_protocol::changelog_warnings(response.value.as_ref())
            .into_iter()
            .map(str::to_string)
            .collect();
    }
    response
        .warning_entries()
        .iter()
        .map(|w| {
            beamtalk_repl_protocol::format::format_warning_entry(
                w,
                beamtalk_repl_protocol::format::OutputMode::Plain,
                beamtalk_repl_protocol::format::WarningStyle::Prefixed,
            )
        })
        .collect()
}

#[cfg(test)]
mod tests;
