// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `Backend`'s core support methods: construction, dirty-file tracking,
//! runtime attachment, diagnostics publication, and the reload/flush
//! listener lifecycle.

use super::config::{
    PRELOAD_MAX_FILES, PreloadConfig, PreloadedFiles, collect_preload_files_within,
};
use super::convert::{offset_to_position, position_to_offset, uri_to_path};
use super::flush::flush_event_listener;
use super::handlers::MAX_PRELOAD_FAILURES;
use super::nav::{bt_locations_to_lsp, runtime_site_to_lsp_location};
use super::range_format::{format_range_edits, log_format_refusal};
use super::reload::{
    OpenPathsHandle, class_changed_listener, reload_check_listener, seed_reload_diagnostics,
};
use super::{Backend, FetchContentParams, FetchContentResult, LoadedTypeCache};
use crate::server::lock::{LockRecover, RwLockRecover};
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex, RwLock};

use crate::runtime::{
    ClassChangedEvent, FlushEvent, ReloadCheckEvent, RuntimeClient, RuntimeError,
};

use beamtalk_core::unparse::{LineLength, format_source, with_line_length};
use beamtalk_language_service::{
    LanguageService, NavQuery, NavSite, NavSymbolClass, SimpleLanguageService,
};
use camino::Utf8PathBuf;
use ecow::EcoString;
use tower_lsp::Client;
use tower_lsp::lsp_types::{Range, TextEdit, Url};
use tracing::debug;

impl Backend {
    /// Creates a new `Backend` with the given LSP client handle.
    pub fn new(client: Client) -> Self {
        let publisher = super::publish::Publisher {
            client: client.clone(),
            service: Arc::new(RwLock::new(SimpleLanguageService::new())),
            versions: Arc::new(Mutex::new(HashMap::new())),
            stdlib_paths: Arc::new(Mutex::new(HashSet::new())),
            reload_diagnostics: Arc::new(std::sync::Mutex::new(HashMap::new())),
            publish_lock: Arc::new(tokio::sync::Mutex::new(())),
            panicked_files: Arc::default(),
            semantic_tokens_refresh: Arc::default(),
            #[cfg(test)]
            analysis_probe: Arc::default(),
        };
        Self {
            client,
            service: Arc::clone(&publisher.service),
            versions: Arc::clone(&publisher.versions),
            open_generation: Mutex::new(HashMap::new()),
            text_sync: Mutex::new(()),
            publish_lock: Arc::clone(&publisher.publish_lock),
            next_open_generation: std::sync::atomic::AtomicU64::new(0),
            dirty_files: Mutex::new(HashSet::new()),
            diagnostic_generation: Arc::new(Mutex::new(HashMap::new())),
            interface_baselines: Arc::new(Mutex::new(HashMap::new())),
            preload_config: Mutex::new(None),
            startup_preload_failures: std::sync::atomic::AtomicU32::new(0),
            root_preload_failures: Mutex::new(RootPreloadFailures::default()),
            stdlib_paths: Arc::clone(&publisher.stdlib_paths),
            rename_caps: Mutex::new(super::handlers::RenameClientCaps::default()),
            workspace_roots: Mutex::new(Vec::new()),
            root_load_lock: tokio::sync::Mutex::new(()),
            type_cache: Mutex::new(LoadedTypeCache::default()),
            preload_budget_remaining: Mutex::new(PRELOAD_MAX_FILES),
            preload_coverage_partial: std::sync::atomic::AtomicBool::new(false),
            #[cfg(test)]
            fail_next_root_walk: std::sync::atomic::AtomicBool::new(false),
            #[cfg(test)]
            panic_next_preload: std::sync::atomic::AtomicBool::new(false),
            #[cfg(test)]
            fail_watched_batches: std::sync::atomic::AtomicUsize::new(0),
            #[cfg(test)]
            type_cache_extractions: Mutex::new(Vec::new()),
            #[cfg(test)]
            type_cache_outcome: Mutex::new(None),
            otp_lib_dir: Mutex::new(None),
            runtime: tokio::sync::Mutex::new(None),
            flush_listener: tokio::sync::Mutex::new(None),
            class_changed_listener: tokio::sync::Mutex::new(None),
            delegate_to_runtime: std::sync::atomic::AtomicBool::new(false),
            reload_check_listener: tokio::sync::Mutex::new(None),
            reload_diagnostics: Arc::clone(&publisher.reload_diagnostics),
            cross_file_republish: Arc::default(),
            publisher,
        }
    }

    /// two-mode dispatch seam for navigation queries.
    ///
    /// When the `delegateToRuntime` flag is on **and** a runtime is
    /// reachable (the workspace is running), forwards `query` to the
    /// attached runtime via [`RuntimeClient::nav_query`] and converts the
    /// resulting [`NavSite`]s to LSP `Location`s through the per-call
    /// `to_lsp` mapper. Otherwise — flag off, no running workspace,
    /// runtime error, or empty runtime result — falls back to
    /// `ast_fallback`.
    ///
    /// Per-method children implement one nav query each
    /// by calling this helper with:
    ///
    /// * `query` — a [`NavQuery`] built from the cursor symbol
    /// * `to_lsp` — turns a `NavSite` into the LSP type the caller needs
    ///   (`Location` for references / implementation, `CallHierarchyItem`
    ///   for call hierarchy, etc.)
    /// * `ast_fallback` — a sync closure that runs the in-process AST
    ///   walker (current behaviour)
    ///
    /// The helper keeps two contracts the issue's acceptance criteria
    /// require:
    /// 1. **No behaviour change when the flag is off.** The runtime path
    ///    is never taken, no eval is submitted, no cache is consulted.
    ///    Per-method children rely on this for byte-for-byte parity with
    ///    today.
    /// 2. **Strict cold-file fallback.** A runtime path that returns an
    ///    error (workspace disconnected, malformed reply) falls through
    ///    to `ast_fallback` rather than surfacing the error to the
    ///    editor. The runtime-attached mode is a *better* answer, not a
    ///    *different* one.
    pub(crate) async fn delegate_nav_query<T, F, A>(
        &self,
        query: NavQuery,
        to_lsp: F,
        ast_fallback: A,
    ) -> Vec<T>
    where
        F: Fn(&NavSite, &[PathBuf]) -> Option<T> + Send + Sync,
        A: FnOnce() -> Vec<T>,
    {
        if !self.delegate_to_runtime() {
            return ast_fallback();
        }
        let runtime = match self.ensure_runtime_attached().await {
            Ok(client) => client,
            Err(e) => {
                tracing::debug!(
                    %e,
                    kind = query.kind(),
                    "delegate_nav_query: runtime unreachable, falling back to AST"
                );
                return ast_fallback();
            }
        };
        let sites = match runtime.nav_query(&query).await {
            Ok(sites) => sites,
            Err(e) => {
                tracing::warn!(
                    %e,
                    kind = query.kind(),
                    "delegate_nav_query: runtime error, falling back to AST"
                );
                return ast_fallback();
            }
        };
        if sites.is_empty() {
            // The runtime knows the query but has no matches. Trust the
            // runtime — it sees live patches and stdlib classes the AST
            // walker can't index — and return an empty result. (Falling
            // back to AST here would mask legitimate "no matches" with
            // stale results.)
            return Vec::new();
        }
        let roots = {
            let guard = self.workspace_roots.lock_recover();
            guard.clone()
        };
        sites
            .iter()
            .filter_map(|site| to_lsp(site, &roots))
            .collect()
    }

    /// two-mode dispatch seam for the **bulk symbol outline**
    /// (`textDocument/documentSymbol`, `workspace/symbol`).
    ///
    /// Sibling of [`Self::delegate_nav_query`]. Both follow the same
    /// flag/runtime contract — runtime path wins when the flag is on **and**
    /// a runtime is reachable; otherwise falls back to `ast_fallback`.
    /// The difference is the payload shape: `nav-symbols` returns a list of
    /// classes-with-methods instead of a flat list of sites, so the helper
    /// hands the typed `Vec<NavSymbolClass>` to the caller's `to_lsp`
    /// mapper rather than a per-row converter.
    ///
    /// * `scope` — `Some("user")` for source-backed only (LSP
    ///   `documentSymbol`), `Some("all")` / `None` for every loaded class
    ///   (LSP `workspace/symbol`)
    /// * `to_lsp` — converts the typed payload to the LSP result shape; sees
    ///   the workspace roots so it can resolve `source_file` paths the same
    ///   way [`runtime_site_to_lsp_location`] does for nav queries
    /// * `ast_fallback` — sync closure that runs today's AST/glob path; the
    ///   sole code path when the flag is off, the runtime is unreachable,
    ///   or the runtime returns an error
    ///
    /// Contracts match [`Self::delegate_nav_query`]:
    /// 1. **No behaviour change when the flag is off.**
    /// 2. **Strict cold-file fallback on runtime error** — a transport or
    ///    decoding failure falls through to AST, never surfaces to the
    ///    editor.
    /// 3. **Trust an empty runtime answer.** When the runtime returns zero
    ///    classes (a *valid* "no symbols" answer — e.g. a project with no
    ///    user classes loaded yet) the helper does **not** fall back; an
    ///    empty list is what the editor wants.
    pub(crate) async fn delegate_nav_symbols<T, F, A>(
        &self,
        scope: Option<&'static str>,
        to_lsp: F,
        ast_fallback: A,
    ) -> Vec<T>
    where
        F: FnOnce(Vec<NavSymbolClass>, &[PathBuf]) -> Vec<T>,
        A: FnOnce() -> Vec<T>,
    {
        if !self.delegate_to_runtime() {
            return ast_fallback();
        }
        let runtime = match self.ensure_runtime_attached().await {
            Ok(client) => client,
            Err(e) => {
                tracing::debug!(
                    %e,
                    "delegate_nav_symbols: runtime unreachable, falling back to AST"
                );
                return ast_fallback();
            }
        };
        let classes = match runtime.nav_symbols(scope).await {
            Ok(classes) => classes,
            Err(e) => {
                tracing::warn!(
                    %e,
                    "delegate_nav_symbols: runtime error, falling back to AST"
                );
                return ast_fallback();
            }
        };
        let roots = {
            let guard = self.workspace_roots.lock_recover();
            guard.clone()
        };
        to_lsp(classes, &roots)
    }

    /// Resolve the **declaration sites** (LSP `Location`s) for a
    /// [`NavQuery`].
    ///
    /// * [`NavQuery::SendersOf`] (selector) → runtime
    ///   `SystemNavigation implementorsOf:` via [`Self::delegate_nav_query`]
    ///   when the flag is on; falls back to the in-process
    ///   [`SimpleLanguageService::find_selector_declarations`] walker
    ///   otherwise. The runtime path picks up live-edited methods (ADR
    ///   0082, `ChangeLog` patches) that the AST walker can't see.
    /// * [`NavQuery::ReferencesTo`] (class) → always the AST
    ///   [`SimpleLanguageService::find_class_declarations`] walker.
    ///   `beamtalk_xref` does not currently expose a "declaration site for
    ///   class `Foo`" query — class declarations come from cold-file
    ///   indexing, which is always available for indexed files.
    /// * [`NavQuery::ImplementorsOf`] — not used by `textDocument/references`;
    ///   callers should not pass it. Returns an empty vector if they do.
    ///
    /// Used by the `textDocument/references` handler to overlay declaration
    /// sites onto runtime-attached results when `includeDeclaration = true`.
    pub(in crate::server) async fn declaration_sites_for_query(
        &self,
        query: &NavQuery,
    ) -> Vec<tower_lsp::lsp_types::Location> {
        match query {
            NavQuery::SendersOf(selector) => {
                let selector_name = selector.clone();
                let ast_fallback = || -> Vec<tower_lsp::lsp_types::Location> {
                    let svc = self.service.read_recover();
                    let locs = svc.find_selector_declarations(selector_name.as_str());
                    bt_locations_to_lsp(&svc, locs)
                };
                let implementors_query = NavQuery::ImplementorsOf(selector.clone());
                self.delegate_nav_query(
                    implementors_query,
                    runtime_site_to_lsp_location,
                    ast_fallback,
                )
                .await
            }
            NavQuery::ReferencesTo(class_name) => {
                let svc = self.service.read_recover();
                let locs = svc.find_class_declarations(class_name.as_str());
                bt_locations_to_lsp(&svc, locs)
            }
            NavQuery::ImplementorsOf(_) => Vec::new(),
        }
    }

    /// Read the `delegateToRuntime` flag.
    pub(crate) fn delegate_to_runtime(&self) -> bool {
        self.delegate_to_runtime
            .load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Set the `delegateToRuntime` flag from `initialize` params.
    pub(crate) fn set_delegate_to_runtime(&self, value: bool) {
        self.delegate_to_runtime
            .store(value, std::sync::atomic::Ordering::Relaxed);
    }

    /// Returns true if `path` has unsaved edits in the editor — i.e. a
    /// `didChange` arrived since the last `didOpen` / `didSave`. The
    /// runtime's view of this file (on-disk bytes / last compiled module)
    /// is stale for as long as this flag is set, so any query that needs
    /// per-file source ordering (notably `document_symbol`) must use the
    /// LSP-side AST for dirty files.
    pub(crate) fn is_dirty(&self, path: &Utf8PathBuf) -> bool {
        let guard = self.dirty_files.lock_recover();
        guard.contains(path)
    }

    /// Mark `path` as having unsaved edits. Called from `did_change`.
    pub(in crate::server) fn mark_dirty(&self, path: Utf8PathBuf) {
        let mut guard = self.dirty_files.lock_recover();
        guard.insert(path);
    }

    /// Clear the dirty bit for `path`. Called from `did_save` and
    /// `did_close` — `did_save` because the on-disk bytes now match the
    /// editor buffer, `did_close` because the editor no longer owns a
    /// modified copy.
    pub(in crate::server) fn clear_dirty(&self, path: &Utf8PathBuf) {
        let mut guard = self.dirty_files.lock_recover();
        guard.remove(path);
    }

    /// Resolves a URI to an internal path key used by the language service
    /// (see [`super::publish::Publisher::resolve_path_for_uri`]).
    pub(in crate::server) fn resolve_path_for_uri(&self, uri: &Url) -> Option<Utf8PathBuf> {
        self.publisher.resolve_path_for_uri(uri)
    }

    /// Searches workspace roots, OTP lib dirs, and dependency paths for an Erlang
    /// source file matching a module name.
    ///
    /// Search order:
    /// 1. `runtime/apps/*/src/<module>.erl` (project runtime)
    /// 2. `src/<module>.erl` (flat project layout)
    /// 3. `runtime/_build/default/lib/*/src/<module>.erl` (rebar3 dependencies)
    /// 4. `<otp_lib_dir>/*/src/<module>.erl` (OTP installation)
    pub(in crate::server) fn find_erlang_source_file(&self, module_name: &str) -> Option<PathBuf> {
        // Reject module names containing path separators to prevent directory traversal.
        if module_name.contains('/') || module_name.contains('\\') || module_name.contains("..") {
            return None;
        }
        let filename = format!("{module_name}.erl");
        let roots = self.workspace_roots.lock_recover().clone();
        for root in &roots {
            // Check runtime/apps/*/src/<module>.erl (OTP app layout)
            let runtime_apps = root.join("runtime").join("apps");
            if let Ok(entries) = std::fs::read_dir(&runtime_apps) {
                for entry in entries.flatten() {
                    let candidate = entry.path().join("src").join(&filename);
                    if candidate.is_file() {
                        return Some(candidate);
                    }
                }
            }
            // Check src/<module>.erl (flat layout)
            let flat = root.join("src").join(&filename);
            if flat.is_file() {
                return Some(flat);
            }
            // Check _build/default/lib/*/src/<module>.erl (rebar3 hex dependencies)
            let rebar3_lib = root
                .join("runtime")
                .join("_build")
                .join("default")
                .join("lib");
            if let Ok(entries) = std::fs::read_dir(&rebar3_lib) {
                for entry in entries.flatten() {
                    let candidate = entry.path().join("src").join(&filename);
                    if candidate.is_file() {
                        return Some(candidate);
                    }
                }
            }
        }

        // Check OTP lib dir (e.g., /usr/lib/erlang/lib/stdlib-6.2/src/lists.erl)
        let otp_dir = self.otp_lib_dir.lock_recover().clone();
        if let Some(lib_dir) = otp_dir
            && let Ok(entries) = std::fs::read_dir(&lib_dir)
        {
            for entry in entries.flatten() {
                let candidate = entry.path().join("src").join(&filename);
                if candidate.is_file() {
                    return Some(candidate);
                }
            }
        }

        None
    }

    /// Resolves and caches the OTP lib directory.
    ///
    /// Runs `erl -noshell -eval 'io:format("~ts", [code:lib_dir()]), halt().'`
    /// once and stores the result. Subsequent calls return the cached value.
    pub(in crate::server) async fn resolve_otp_lib_dir(&self) {
        // `kill_on_drop` makes the timeout actually stop `erl`: dropping the
        // timed-out future kills the child instead of leaving a blocked
        // thread and a running process behind (BT-5029).
        let mut cmd = tokio::process::Command::from(
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_process::erl::Env::from_process())
                .into_command(),
        );
        cmd.args([
            "-noshell",
            "-eval",
            "io:format(\"~ts\", [code:lib_dir()]), halt().",
        ])
        .kill_on_drop(true)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped());
        // Through the spawn gate: nothing starts once the server is shutting
        // down, so shutdown's kill of the tree is final (BT-5629).
        let spawned = beamtalk_process::spawn_gate::enter().and_then(|_permit| cmd.spawn());
        let result = match spawned {
            Ok(child) => match tokio::time::timeout(
                std::time::Duration::from_secs(5),
                child.wait_with_output(),
            )
            .await
            {
                Ok(Ok(output)) if output.status.success() => {
                    String::from_utf8(output.stdout).ok().map(PathBuf::from)
                }
                _ => None,
            },
            Err(_) => None,
        };

        if let Some(ref dir) = result {
            debug!("Resolved OTP lib dir: {}", dir.display());
        }
        *self.otp_lib_dir.lock_recover() = result;
    }

    /// dynamically register the type-hierarchy capability so
    /// clients that ignore the `experimental` channel still pick it up.
    ///
    /// `lsp-types` 0.94.1 doesn't expose a typed
    /// `ServerCapabilities::type_hierarchy_provider` field (added upstream
    /// in 0.95+), so static advertisement falls back to the typed
    /// `experimental` blob set in [`Self::initialize`]. Some clients —
    /// notably older `VSCode` + a strict tower-lsp install — read only the
    /// typed fields and ignore `experimental`. Dynamic registration via
    /// `client/registerCapability` is the LSP-3.17 way of telling those
    /// clients about the three methods regardless of the typed-field
    /// availability.
    ///
    /// Errors here are logged at debug level and otherwise swallowed:
    /// pre-3.17 clients reject dynamic registration entirely, and we don't
    /// want to gate startup on a non-essential feature.
    pub(in crate::server) async fn register_type_hierarchy_capability(&self) {
        use tower_lsp::lsp_types::{Registration, TextDocumentRegistrationOptions};
        let opts = TextDocumentRegistrationOptions {
            document_selector: None,
        };
        let registrations = vec![Registration {
            id: "beamtalk-type-hierarchy".to_string(),
            method: "textDocument/prepareTypeHierarchy".to_string(),
            register_options: serde_json::to_value(&opts).ok(),
        }];
        if let Err(e) = self.client.register_capability(registrations).await {
            debug!(
                "type-hierarchy dynamic capability registration rejected: {e}; clients that read `experimental.typeHierarchyProvider` still pick it up"
            );
        }
    }

    /// Loads Erlang FFI type specs for each workspace root, live-extracting
    /// from OTP/dependency `.beam` files when `_build/type_cache/` is
    /// missing or stale rather than only reading whatever it happens to
    /// hold.
    ///
    /// ADR 0075 Phase 1: Calls `beamtalk_core::ffi_type_specs::
    /// extract_type_specs` — the same single source of truth `beamtalk
    /// build`/`beamtalk lint` and the MCP `lint`/`diagnostic_summary` tools
    /// use — instead of hand-parsing whatever JSON cache entries
    /// happen to be on disk. Before this, a workspace opened before any
    /// `beamtalk build` had run (or after `beamtalk clean`) got an
    /// empty `NativeTypeRegistry` for the rest of the session: no FFI
    /// argument-type diagnostics, and any `@expect type` suppressing one
    /// shown as stale. Runs on a blocking task since it may spawn a
    /// `beamtalk_build_worker` BEAM node on a cold/stale cache.
    ///
    /// BT-4022: the same per-root walk also collects the project-known
    /// Erlang modules for the `unresolved_ffi` check (cheap directory
    /// scan, no BEAM node) and installs them via `set_known_erlang_modules`.
    ///
    /// BT-4383: incremental. Only roots not already extracted this session
    /// are walked; their registries and modules are merged into the
    /// accumulated [`LoadedTypeCache`] and the union is installed. Opening
    /// a file in the Nth package root under a parent folder therefore
    /// extracts that root alone (and may spawn at most one build-worker
    /// node), not all N — as long as extraction succeeds. Callers may still
    /// pass every known root. A root is marked loaded only once all its types
    /// were read: one with a failure (e.g. opened before the runtime was
    /// built, which the user is told) or whose
    /// extraction task failed is retried on the next call, as the
    /// pre-incremental full re-extraction used to do. So while extraction
    /// keeps failing for a machine-wide reason (no OTP type data, a build
    /// worker that won't start), each new-root load re-attempts every root
    /// that has not yet succeeded, which can spawn one node per such root.
    pub(in crate::server) async fn load_type_cache(&self, roots: &[PathBuf]) {
        let pending: Vec<PathBuf> = {
            let cache = self.type_cache.lock_recover();
            let mut seen = HashSet::new();
            roots
                .iter()
                .filter(|root| !cache.roots.contains(*root) && seen.insert((*root).clone()))
                .cloned()
                .collect()
        };
        if pending.is_empty() {
            return;
        }
        #[cfg(test)]
        self.type_cache_extractions
            .lock_recover()
            .extend(pending.iter().cloned());

        #[cfg(test)]
        let outcome_override = self.type_cache_outcome.lock_recover().clone();
        #[cfg(not(test))]
        let outcome_override: Option<beamtalk_core::ffi_type_specs::ExtractedTypeSpecs> = None;

        let pending_owned = pending.clone();
        let Ok(RootTypes {
            registry,
            incomplete,
            known_erlang_modules,
            test_helpers,
            extracted,
            failures,
        }) = tokio::task::spawn_blocking(move || {
            RootTypes::of(&pending_owned, outcome_override.as_ref())
        })
        .await
        else {
            tracing::warn!(
                roots = ?pending,
                "type-cache extraction task failed; will retry on the next root load"
            );
            return;
        };
        self.announce_missing_types(failures).await;

        {
            let mut svc = self.service.write_recover();
            for (root, helpers) in test_helpers {
                svc.set_test_helper_modules(root, helpers);
            }
        }
        let (registry, known_erlang_modules) = {
            let mut cache = self.type_cache.lock_recover();
            for root in &extracted {
                cache.incomplete.remove(root);
            }
            cache.roots.extend(extracted);
            cache.registry.merge(registry);
            cache.incomplete.extend(incomplete);
            if known_erlang_modules.check_enabled() && !cache.known_erlang_modules.check_enabled() {
                // An earlier probe failed (e.g. `erl` was not on PATH yet);
                // this root's succeeded, so let it re-enable the check.
                let mut merged = known_erlang_modules.clone();
                merged.extend_modules(cache.known_erlang_modules.modules().clone());
                cache.known_erlang_modules = merged;
            } else {
                cache.known_erlang_modules.extend(&known_erlang_modules);
            }
            (cache.all_types(), cache.known_erlang_modules.clone())
        };

        if registry.module_count() > 0 {
            debug!("Loaded {} modules from type cache", registry.module_count());
            let mut svc = self.service.write_recover();
            svc.set_native_types(registry);
        }
        if !known_erlang_modules.modules().is_empty() {
            debug!(
                count = known_erlang_modules.modules().len(),
                "Loaded project-known Erlang modules for unresolved_ffi"
            );
            let mut svc = self.service.write_recover();
            svc.set_known_erlang_modules(known_erlang_modules);
        }
    }

    /// Loads each workspace root's `beamtalk.toml` `[diagnostics]`
    /// severity-override table (ADR 0100 Rule 3) and installs it in
    /// the language service so `beamtalk build` and the LSP agree on
    /// diagnostic severity.
    ///
    /// Before this, the LSP's diagnostics path never consulted the table at
    /// all — a package with `dnu = "error"` failed `beamtalk build` while the
    /// editor kept showing the same site as a soft `Hint`. Parsing lives in
    /// `beamtalk-core` (`beamtalk_core::compilation::diagnostics_policy`),
    /// not `beamtalk-cli`, specifically so the LSP can read `beamtalk.toml`
    /// without a `beamtalk-lsp -> beamtalk-cli` dependency (forbidden — see
    /// `docs/development/architecture-principles.md`).
    ///
    /// Lenient by design: a root with no `beamtalk.toml`, an I/O error reading
    /// it (permissions, EISDIR, etc.), or one that fails to parse, contributes
    /// an empty table for that root (Rule 1 defaults) rather than blocking
    /// diagnostics entirely — a malformed manifest already fails loudly at
    /// `beamtalk build` time, and the LSP must keep publishing diagnostics for
    /// open files regardless. Non-`NotFound` I/O errors and parse failures are
    /// logged as `WARN` so the mismatch is discoverable. A multi-root workspace merges
    /// every root's table into one (later roots win on category collisions);
    /// this is a whole-session simplification, not a per-file lookup.
    ///
    /// Loaded once at startup (mirrors [`Self::load_type_cache`]) —
    /// `beamtalk.toml` edits made while the server is running require an LSP
    /// restart to take effect.
    pub(in crate::server) async fn load_diagnostics_table(&self, roots: &[PathBuf]) {
        let roots_owned: Vec<PathBuf> = roots.to_vec();
        let table = tokio::task::spawn_blocking(move || {
            let mut merged = beamtalk_core::compilation::DiagnosticsTable::new();
            for root in &roots_owned {
                // Missing or unreadable manifest → empty table → no-op merge.
                // Parse errors are logged inside load_diagnostics_table_for_root.
                let root_table = beamtalk_core::compilation::load_diagnostics_table_for_root(root);
                for (category, severity) in root_table {
                    if let Some(previous) = merged.get(&category)
                        && *previous != severity
                    {
                        tracing::warn!(
                            root = %root.display(),
                            category = ?category,
                            previous = ?previous,
                            new = ?severity,
                            "[diagnostics] category set differently by multiple \
                             workspace roots; this root's value wins for the \
                             whole session"
                        );
                    }
                    merged.insert(category, severity);
                }
            }
            merged
        })
        .await
        .unwrap_or_default();

        if !table.is_empty() {
            debug!(
                "Loaded {} [diagnostics] severity override(s) from beamtalk.toml",
                table.len()
            );
        }
        let mut svc = self.service.write_recover();
        svc.set_diagnostics_overrides(table);
    }

    /// Reads each workspace root's real `beamtalk.toml` `[package] name` —
    /// and each of its dependencies' (BT-4611) — and registers it with the
    /// `ProjectIndex`, so two distinct real
    /// packages opened as sibling workspace roots get distinct alias-package
    /// stamps instead of colliding on the same-project marker.
    ///
    /// A root with no manifest, an unparseable manifest, or no `[package]
    /// name` is simply omitted — [`ProjectIndex::package_for_alias_stamping`]
    /// falls back to the same-project marker for any file under an
    /// unregistered root, matching prior behavior for that root.
    ///
    /// Runs *before* [`Self::preload_workspace_source_files`] so preloaded
    /// files stamp correctly on first indexing, but the ordering is a
    /// fast-path optimisation, not a correctness requirement:
    /// `set_root_packages` re-stamps any already-indexed file's aliases, so
    /// a `didOpen`/`didChange` notification that races this call (tower-lsp
    /// does not serialize `initialized()` against notification handlers)
    /// is corrected here instead of keeping a stale same-project stamp
    /// until its next edit.
    pub(in crate::server) async fn load_root_packages(&self, roots: &[PathBuf]) {
        let roots_owned: Vec<PathBuf> = roots.to_vec();
        let (root_packages, qualifier_packages, package_roots): (Vec<_>, Vec<_>, Vec<_>) =
            tokio::task::spawn_blocking(move || {
                // Each root's dependency checkouts too (BT-4611): a path
                // dependency lives outside `_build/deps/<name>/`, so the path
                // convention cannot name its package and its files would
                // otherwise be stamped as the consumer's own.
                let with_dependencies: Vec<PathBuf> = roots_owned
                    .iter()
                    .flat_map(|root| {
                        std::iter::once(root.clone()).chain(
                            super::config::root_dependencies(root)
                                .into_iter()
                                .map(|dep| dep.root.into_std_path_buf()),
                        )
                    })
                    .collect();
                let names: Vec<(Utf8PathBuf, EcoString)> = with_dependencies
                    .iter()
                    .filter_map(|root| {
                        let name = beamtalk_project::package::read_package_name(root)?;
                        let utf8_root = Utf8PathBuf::from_path_buf(root.clone()).ok()?;
                        Some((utf8_root, EcoString::from(name)))
                    })
                    .collect();
                // ADR 0070 Phase 2 (BT-4928): the `pkg@Class` qualifier set of
                // each root, read by the CLI's own rule
                // (`PackageCheckerScope::known_packages`). A missing or
                // unreadable manifest yields no set, so its files are not checked.
                let qualifiers: Vec<(Utf8PathBuf, std::collections::HashSet<String>)> =
                    with_dependencies
                        .iter()
                        .filter_map(|root| {
                            let utf8_root = Utf8PathBuf::from_path_buf(root.clone()).ok()?;
                            let known =
                                beamtalk_package::manifest::package_checker_scope(Some(&utf8_root))
                                    .known_packages?;
                            Some((utf8_root, known))
                        })
                        .collect();
                // Each of those packages, with whether all its dependencies are
                // there to be indexed. A manifest that does not parse still
                // marks a package, and nobody knows its dependencies.
                let package_roots: Vec<(Utf8PathBuf, bool)> = with_dependencies
                    .iter()
                    .filter_map(|root| {
                        let root = Utf8PathBuf::from_path_buf(root.clone()).ok()?;
                        if !root.join("beamtalk.toml").is_file() {
                            return None;
                        }
                        let layout = beamtalk_package::dependency_classes::dependency_layout(&root);
                        Some((root, layout.all_found))
                    })
                    .collect();
                (names, qualifiers, package_roots)
            })
            .await
            .unwrap_or_default();

        if !root_packages.is_empty() {
            debug!(
                "Loaded {} workspace root package name(s) from beamtalk.toml",
                root_packages.len()
            );
        }
        let mut svc = self.service.write_recover();
        svc.set_root_packages(root_packages);
        svc.set_root_qualifier_packages(qualifier_packages);
        svc.set_package_roots(package_roots);
    }

    /// Startup source-file preload over `config.roots` and the stdlib dirs.
    ///
    /// Draws from the session-wide preload budget (BT-4383) — whatever a
    /// `did_open` root load that won `root_load_lock` first already spent is
    /// not available here — and claims project completeness only if no
    /// preload walk this session (this one or an earlier per-root load) was
    /// partial.
    pub(in crate::server) async fn preload_workspace_source_files(&self, config: PreloadConfig) {
        let budget = self.preload_budget_remaining();
        let loaded =
            match tokio::task::spawn_blocking(move || collect_preload_files_within(config, budget))
                .await
            {
                Ok(loaded) => loaded,
                Err(e) => {
                    // Nothing was indexed: that is partial coverage, never a
                    // licence to claim completeness.
                    tracing::warn!(%e, "startup preload walk task failed");
                    PreloadedFiles {
                        partial: true,
                        ..PreloadedFiles::default()
                    }
                }
            };
        self.spend_preload_budget(loaded.budget_used, loaded.partial)
            .await;

        // Register stdlib paths before indexing so they are available immediately.
        let stdlib_utf8: Vec<Utf8PathBuf> = loaded
            .stdlib_files
            .iter()
            .filter_map(|(p, _)| Utf8PathBuf::from_path_buf(p.clone()).ok())
            .collect();
        {
            let mut stdlib_paths = self.stdlib_paths.lock_recover();
            for path in &stdlib_utf8 {
                stdlib_paths.insert(path.clone());
            }
        }

        let mut svc = self.service.write_recover();
        // One batch, so a large dependency's package-wide alias expansion
        // runs once, not once per file (BT-4778 review).
        svc.update_files(
            loaded.user_files.into_iter().filter_map(|(path, content)| {
                Some((Utf8PathBuf::from_path_buf(path).ok()?, content))
            }),
        );
        // stdlib files must be marked in the ProjectIndex before
        // indexing, not chained into the same loop as user_files above —
        // otherwise `is_stdlib_file` never returns true for them in the real
        // running LSP (only `ProjectIndex::with_stdlib`, a separate
        // constructor used by beamtalk-cli's build pipeline, did this), and
        // package stamping otherwise mis-tags stdlib aliases as same-project.
        for (path, content) in loaded.stdlib_files {
            let Ok(utf8_path) = Utf8PathBuf::from_path_buf(path) else {
                continue;
            };
            svc.mark_stdlib_file(utf8_path.clone());
            svc.update_file(utf8_path, content);
        }
        // With every workspace source file indexed, the ProjectIndex
        // is project-complete and diagnostics may say so (ADR 0100 Rule 2
        // sequencing guard). A preload that ran out of budget or could not
        // read something has partial coverage and must keep the conservative ModuleOnly default.
        //
        // "Complete" here means the conventional source layout (`src/`,
        // `test/`, dependency sources, stdlib) was fully walked. Files
        // outside those directories are not preloaded and are only indexed
        // when opened — same coverage the ProjectIndex has always had for
        // classes. Scope claims must stay tied to this walk; do not claim
        // completeness from any weaker signal.
        //
        // BT-4383: partial coverage is sticky — a `did_open` root load that
        // ran first and exhausted the budget must not be overwritten to
        // complete by this walk over `config.roots` alone.
        svc.set_project_complete(!self.preload_coverage_is_partial());
    }

    /// Per-open-file package root discovery (BT-4158).
    ///
    /// Startup resolves roots once per workspace folder, so an editor that
    /// opened a *parent* of the package root (e.g. `~/source` holding several
    /// checkouts) leaves every package's manifest, sources and fetched
    /// dependencies unloaded — dependency classes then show up as falsely
    /// unresolved. This resolves `path`'s own package root (nearest
    /// `beamtalk.toml` ancestor) and, when it is not yet a known root,
    /// registers it in `workspace_roots` and runs the same per-root loading
    /// the startup sequence does: `[package]` name, the root's `src/`,
    /// `test/` and dependency sources, type cache and
    /// `[diagnostics]` table. Open diagnostics are republished afterwards.
    ///
    /// A no-op (beyond the ancestor walk) when `path` already lies under a
    /// known root's preloaded directories — the common package-root-opened
    /// case — or has no package root at all.
    ///
    /// BT-4383:
    /// * The root's walk draws from the session-wide preload budget; a walk
    ///   that exhausts it marks coverage partial for the rest of the session.
    /// * Only the new root's type cache is extracted (see
    ///   [`Self::load_type_cache`]).
    /// * If the walk task fails (or the load panics), the root is
    ///   unregistered again so the next `did_open` of one of its files
    ///   retries the load — up to [`MAX_PRELOAD_FAILURES`] times; then not
    ///   until a file under it changes (see [`RootPreloadFailures`]).
    /// * `did_open` awaits this inline. Spawning it would need `Backend` to
    ///   be `'static`/`Arc`-shared, which tower-lsp's `LspService` ownership
    ///   does not give us; with the incremental type cache the wait is one
    ///   root's walk plus at most one root's type-cache extraction (plus any
    ///   load already holding `root_load_lock`). The elapsed time is logged
    ///   at debug level.
    pub(in crate::server) async fn ensure_package_root_loaded(&self, path: &Utf8PathBuf) {
        use super::config::{package_root_for_file, preload_covers};

        let known_roots = self.workspace_roots_snapshot();
        if preload_covers(path.as_std_path(), &known_roots) {
            return;
        }
        let Some(root) = package_root_for_file(path.as_std_path()) else {
            return;
        };
        if self.root_preload_failures.lock_recover().gave_up_on(&root) {
            // BT-5731: a file under it changing on disk lifts this.
            return;
        }
        {
            // Check-and-insert under one lock so concurrent `did_open`s for
            // files of the same package load it exactly once. A second opener
            // does not wait for that load: it returns here and may publish
            // against a half-loaded index; the `republish_open_diagnostics`
            // at the end of this load corrects it.
            let mut roots = self.workspace_roots.lock_recover();
            if roots.contains(&root) {
                return;
            }
            roots.push(root.clone());
            roots.sort_unstable();
        }
        debug!(root = %root.display(), "Registering package root discovered from open file");
        let started = std::time::Instant::now();

        let root_load_guard = self.root_load_lock.lock().await;
        // Clears the flag on every exit, including a panic caught by
        // `guard_notification` (BT-5131), and unregisters the root unless the
        // load completes so the next `did_open` retries it.
        let mut preload_guard = PreloadGuard::begin(&self.service);
        let mut unregister = UnregisterRootOnDrop {
            roots: &self.workspace_roots,
            failures: &self.root_preload_failures,
            root: Some(root.clone()),
        };
        let all_roots = self.workspace_roots_snapshot();
        self.load_root_packages(&all_roots).await;
        self.inject_preload_panic();

        let loaded = match self.walk_package_root(root.clone()).await {
            Ok(loaded) => loaded,
            Err(e) => {
                // Unregister the root so the next `did_open` under it
                // retries (within the failure cap), rather than finding it
                // "known" with nothing indexed. (Its `[package]` name stays registered — harmless,
                // and re-set on the retry.)
                tracing::warn!(
                    %e,
                    root = %root.display(),
                    "package root preload walk failed; unregistering it"
                );
                drop(unregister); // unregisters the root for retry
                preload_guard.finish();
                drop(root_load_guard);
                self.republish_open_diagnostics().await;
                return;
            }
        };
        self.spend_preload_budget(loaded.budget_used, loaded.partial)
            .await;
        {
            let stdlib_paths = self.stdlib_paths.lock_recover().clone();
            let mut svc = self.service.write_recover();
            // (Lock order service → versions matches `did_close`.)
            let versions = self.versions.lock_recover();
            // A stdlib file keeps its stdlib classification (as in
            // `collect_preload_files`), and an open buffer is the source
            // of truth for its file — the on-disk bytes may be stale.
            svc.update_files(loaded.user_files.into_iter().filter_map(|(path, content)| {
                let utf8_path = Utf8PathBuf::from_path_buf(path).ok()?;
                (!versions.contains_key(&utf8_path) && !stdlib_paths.contains(&utf8_path))
                    .then_some((utf8_path, content))
            }));
            drop(versions);
            // A partial walk of this root means the index can no longer
            // claim project completeness (and, via the sticky flag, a later
            // startup preload cannot reclaim it); a full one leaves the
            // startup verdict for the other roots untouched.
            if loaded.partial {
                svc.set_project_complete(false);
            }
        }
        self.load_type_cache(&all_roots).await;
        self.load_diagnostics_table(&all_roots).await;
        unregister.root = None; // load succeeded: keep the root registered
        self.root_preload_failures.lock_recover().forget(&root);
        preload_guard.finish();
        drop(root_load_guard);
        debug!(
            root = %root.display(),
            elapsed_ms = started.elapsed().as_millis(),
            files = loaded.budget_used,
            "Loaded package root discovered from open file"
        );
        self.republish_open_diagnostics().await;
    }

    /// Walks one package root's `src/`, `test/` and dependency
    /// sources on a blocking task, within the session's remaining preload
    /// budget. `Err` when the task fails (panics or is cancelled).
    async fn walk_package_root(
        &self,
        root: PathBuf,
    ) -> Result<PreloadedFiles, tokio::task::JoinError> {
        let budget = self.preload_budget_remaining();
        #[cfg(test)]
        let inject_failure = self
            .fail_next_root_walk
            .swap(false, std::sync::atomic::Ordering::SeqCst);
        tokio::task::spawn_blocking(move || {
            #[cfg(test)]
            assert!(!inject_failure, "injected per-root preload walk failure");
            collect_preload_files_within(
                PreloadConfig {
                    roots: vec![root],
                    stdlib_dirs: Vec::new(),
                },
                budget,
            )
        })
        .await
    }

    /// Test seam (BT-5188): panics once when `panic_next_preload` is set.
    #[cfg(test)]
    pub(in crate::server) fn inject_preload_panic(&self) {
        if self
            .panic_next_preload
            .swap(false, std::sync::atomic::Ordering::SeqCst)
        {
            panic!("injected preload panic");
        }
    }

    #[cfg(not(test))]
    #[allow(clippy::unused_self, reason = "test seam; a no-op in production")]
    pub(in crate::server) fn inject_preload_panic(&self) {}

    /// The session-wide preload file budget still unspent (BT-4383).
    ///
    /// A walk reads this, runs, then [`Self::spend_preload_budget`]s what it
    /// used — not atomic as a whole, so the server's two walkers (the
    /// startup preload and [`Self::ensure_package_root_loaded`]) both do it
    /// while holding `root_load_lock`.
    pub(in crate::server) fn preload_budget_remaining(&self) -> usize {
        *self.preload_budget_remaining.lock_recover()
    }

    /// Records a preload walk against the session-wide budget: subtracts the
    /// files it drew and, if some file may be missing, marks coverage partial
    /// for the rest of the session (BT-4383). The walk that uses the last of
    /// the budget tells the user, who would otherwise find classes missing
    /// from completion and navigation with nothing to say why (BT-7151).
    async fn spend_preload_budget(&self, used: usize, partial: bool) {
        let exhausted = {
            let mut remaining = self.preload_budget_remaining.lock_recover();
            let before = *remaining;
            *remaining = before.saturating_sub(used);
            before > 0 && *remaining == 0
        };
        if partial {
            self.preload_coverage_partial
                .store(true, std::sync::atomic::Ordering::SeqCst);
        }
        if exhausted {
            let message = format!(
                "Beamtalk: the language server has reached its limit of {PRELOAD_MAX_FILES} \
                 source files (project, dependencies and standard library). Any files beyond it \
                 are not indexed until they are opened or changed."
            );
            tracing::warn!("{message}");
            self.client
                .show_message(tower_lsp::lsp_types::MessageType::WARNING, message)
                .await;
        }
    }

    /// Whether any preload walk this session had only partial coverage — the
    /// sticky verdict that keeps `project_complete` false (BT-4383).
    pub(in crate::server) fn preload_coverage_is_partial(&self) -> bool {
        self.preload_coverage_partial
            .load(std::sync::atomic::Ordering::SeqCst)
    }

    /// Clones the current workspace root list (initial roots plus any
    /// package roots registered since by [`Self::ensure_package_root_loaded`]).
    pub(in crate::server) fn workspace_roots_snapshot(&self) -> Vec<PathBuf> {
        self.workspace_roots.lock_recover().clone()
    }

    /// Handles the `beamtalk-lsp/fetchContent` custom request.
    ///
    /// Returns the source content for a `beamtalk-stdlib:///ClassName.bt` virtual URI.
    /// Responds with an error if the URI scheme is unsupported or the file is not available.
    #[expect(
        clippy::unused_async,
        reason = "tower-lsp custom_method requires async fn signature"
    )]
    pub async fn fetch_content(
        &self,
        params: FetchContentParams,
    ) -> tower_lsp::jsonrpc::Result<FetchContentResult> {
        let uri = Url::parse(&params.uri).map_err(|_| {
            tower_lsp::jsonrpc::Error::invalid_params(format!("invalid URI: {}", params.uri))
        })?;

        if uri.scheme() != "beamtalk-stdlib" {
            return Err(tower_lsp::jsonrpc::Error::invalid_params(format!(
                "unsupported URI scheme: {}",
                uri.scheme()
            )));
        }

        // Only the canonical form `beamtalk-stdlib:///ClassName.bt` (empty authority, no query/fragment) is accepted.
        if uri.host().is_some() || uri.query().is_some() || uri.fragment().is_some() {
            return Err(tower_lsp::jsonrpc::Error::invalid_params(format!(
                "invalid stdlib URI `{}` (expected beamtalk-stdlib:///ClassName.bt)",
                params.uri
            )));
        }

        let path = uri.path().trim_start_matches('/');
        if path.is_empty()
            || path.contains('/')
            || !std::path::Path::new(path)
                .extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("bt"))
        {
            return Err(tower_lsp::jsonrpc::Error::invalid_params(format!(
                "invalid stdlib URI path `{}` (expected beamtalk-stdlib:///ClassName.bt)",
                params.uri
            )));
        }
        let filename = path.to_string();

        let matching_paths: Vec<Utf8PathBuf> = {
            let stdlib_paths = self.stdlib_paths.lock_recover();
            stdlib_paths
                .iter()
                .filter(|p| p.file_name() == Some(filename.as_str()))
                .cloned()
                .collect()
        };

        let path = match matching_paths.as_slice() {
            [single] => single.clone(),
            [] => {
                return Err(tower_lsp::jsonrpc::Error {
                    code: tower_lsp::jsonrpc::ErrorCode::ServerError(-32_001),
                    message: format!("stdlib source not available: {filename}").into(),
                    data: None,
                });
            }
            _ => {
                return Err(tower_lsp::jsonrpc::Error::invalid_params(format!(
                    "ambiguous stdlib URI `{}`: multiple files named `{filename}`",
                    params.uri
                )));
            }
        };

        let content = {
            let svc = self.service.read_recover();
            svc.file_source(&path)
        };

        content
            .map(|c| FetchContentResult { content: c })
            .ok_or_else(|| tower_lsp::jsonrpc::Error {
                code: tower_lsp::jsonrpc::ErrorCode::ServerError(-32_001),
                message: format!("stdlib source not available: {filename}").into(),
                data: None,
            })
    }

    /// Formats a document identified by URI, returning whole-document edits.
    pub(in crate::server) fn format_document(&self, uri: &Url) -> Option<Vec<TextEdit>> {
        // Stdlib virtual documents are read-only; return no edits.
        if uri.scheme() == "beamtalk-stdlib" {
            return None;
        }
        let path = uri_to_path(uri)?;
        let source = {
            let svc = self.service.read_recover();
            svc.file_source(&path)?
        };

        // A parse error or a failed round-trip check (BT-5183) yields no edits.
        let formatted = with_line_length(line_length_for(&path), || format_source(&source))
            .inspect_err(log_format_refusal)
            .ok()?;

        if formatted == source {
            return Some(vec![]);
        }

        let end = offset_to_position(source.len(), &source);
        Some(vec![TextEdit {
            range: Range {
                start: tower_lsp::lsp_types::Position::new(0, 0),
                end,
            },
            new_text: formatted,
        }])
    }

    /// Formats only the top-level constructs overlapping `range` (BT-5080).
    ///
    /// Also returns how many changes inside those constructs could not be
    /// applied on their own (BT-5188, see [`super::range_format::RangeEdits`]).
    pub(in crate::server) fn format_document_range(
        &self,
        uri: &Url,
        range: Range,
    ) -> Option<(Vec<TextEdit>, usize)> {
        if uri.scheme() == "beamtalk-stdlib" {
            return None;
        }
        let path = self.resolve_path_for_uri(uri)?;
        let source = {
            let svc = self.service.read_recover();
            svc.file_source(&path)?
        };
        let start = position_to_offset(range.start, &source);
        let end = position_to_offset(range.end, &source);
        let formatted = with_line_length(line_length_for(&path), || {
            format_range_edits(&source, start, end)
        })?;
        let edits = formatted
            .edits
            .into_iter()
            .map(|e| TextEdit {
                range: Range {
                    start: offset_to_position(e.start, &source),
                    end: offset_to_position(e.end, &source),
                },
                new_text: e.new_text,
            })
            .collect();
        Some((edits, formatted.unapplied))
    }

    /// Republishes diagnostics for every currently-open file.
    ///
    /// Called once preload completes so that any file opened before
    /// the project index was fully populated has its diagnostics recomputed
    /// against the complete hierarchy. Stale `unresolved_class` warnings
    /// against now-indexed classes self-heal without user intervention.
    ///
    /// `versions` is keyed by the internal path returned by
    /// `resolve_path_for_uri`, so paths may represent `file://`, `untitled:`
    /// (via the `__untitled__/` prefix), or `beamtalk-stdlib://` virtual docs
    /// (real stdlib paths stored in `stdlib_paths`). The URI reconstructed
    /// here must match the original scheme so `publish_diagnostics` routes
    /// correctly — in particular, stdlib docs must not be republished under
    /// `file://`, which would bypass the stdlib early-return and leak
    /// diagnostics for sources the user never opened.
    ///
    /// Every caller runs this because the index changed behind the editor
    /// (preload, a package root load, a disk change), so a file whose
    /// analysis panicked is tried again (BT-5774).
    pub(in crate::server) async fn republish_open_diagnostics(&self) {
        self.publisher.forget_panicked_files();
        self.publisher.republish_open().await;
    }

    /// Asks for every open file to be re-checked soon (BT-5078, BT-5188):
    /// after a file's interface changes, its dependents elsewhere must be
    /// re-checked without waiting for them to be edited. Requests are
    /// coalesced, so a burst of them costs one pass over the open files.
    pub(in crate::server) fn request_cross_file_republish(&self) {
        self.cross_file_republish.request(&self.publisher);
    }

    /// Publishes diagnostics for a file after every change.
    /// ADR 0082 Phase 3: Attach to a running workspace lazily.
    ///
    /// Returns a cloneable [`RuntimeClient`] handle on success. The handle
    /// is cached on `Backend::runtime`; subsequent calls reuse it. A
    /// background task is spawned the first time to consume `FlushEvent`s
    /// from the runtime and emit `workspace/applyEdit` per flushed file.
    ///
    /// Discovery uses the first workspace root captured at `initialize` —
    /// this matches the LSP convention "the editor told us which project to
    /// attach to" and avoids guessing across multi-root workspaces. If the
    /// workspace is not running this returns `RuntimeError::WorkspaceNotFound`
    /// and the LSP layer surfaces a friendly message to the editor.
    ///
    /// Concurrency: two parallel `executeCommand` calls may both pass the
    /// initial cache check before either finishes connecting. Both will run
    /// `RuntimeClient::connect` in parallel; whichever finishes first wins
    /// (stored in the cache + its listener spawned). The loser's client is
    /// dropped (its background tasks abort on drop via `JoinHandle::abort`
    /// when the `RuntimeInner` is freed) — no leaked tasks, but the loser's
    /// WebSocket session counts against the workspace until OS cleanup.
    /// This is acceptable for the LSP's low call rate; if it ever matters,
    /// switch to `tokio::sync::OnceCell`-style single-flight.
    pub(in crate::server) async fn ensure_runtime_attached(
        &self,
    ) -> std::result::Result<RuntimeClient, RuntimeError> {
        {
            let guard = self.runtime.lock().await;
            if let Some(client) = guard.as_ref() {
                return Ok(client.clone());
            }
        }

        let project_root = {
            let roots = self.workspace_roots.lock_recover();
            roots
                .first()
                .cloned()
                .ok_or_else(|| RuntimeError::WorkspaceNotFound {
                    project_path: "<no workspace root>".to_string(),
                    reason: "LSP initialize did not provide a workspace folder".to_string(),
                })?
        };

        // Unbounded so a slow `applyEdit` task can't backpressure the runtime
        // listener — flushes are infrequent and small relative to typical
        // LSP traffic.
        let (flush_tx, flush_rx) = tokio::sync::mpsc::unbounded_channel::<FlushEvent>();
        // class-loaded / method-installed push frames so the LSP
        // can invalidate runtime-attached nav caches. Today the listener
        // just logs and drops — the per-method children
        // attach the real cache to it.
        let (class_changed_tx, class_changed_rx) =
            tokio::sync::mpsc::unbounded_channel::<ClassChangedEvent>();
        // ADR 0105 Phase 1: reload-induced re-check outcomes, so
        // the LSP can publish/clear diagnostics on the affected callers.
        let (reload_check_tx, reload_check_rx) =
            tokio::sync::mpsc::unbounded_channel::<ReloadCheckEvent>();
        let client =
            RuntimeClient::connect(&project_root, flush_tx, class_changed_tx, reload_check_tx)
                .await?;

        // Re-check the cache under the lock before installing. If a parallel
        // call beat us to it, drop our freshly-connected client (its
        // listener/writer tasks will be aborted on drop since the only
        // strong refs are inside the soon-to-be-dropped `RuntimeInner`) and
        // return the winner's client. This narrows the race window from
        // "always leak on parallel attach" to "rare, OS-cleaned" — see the
        // doc comment above for the trade-off rationale.
        let runtime_guard_first = self.runtime.lock().await;
        if let Some(existing) = runtime_guard_first.as_ref() {
            let existing = existing.clone();
            drop(runtime_guard_first);
            // Explicit close on the loser so the workspace doesn't see a
            // dangling authenticated WS session until the OS reclaims it.
            client.close().await;
            return Ok(existing);
        }
        drop(runtime_guard_first);

        // Spawn the listener that consumes FlushEvents and emits
        // workspace/applyEdit per touched file. The listener queries the
        // *live* `versions` map on each event so files opened after attach
        // get refreshed too; we still gather the roots once because
        // workspace roots are fixed at `initialize` and never change.
        let listener_client = self.client.clone();
        let listener_roots = {
            let roots = self.workspace_roots.lock_recover();
            roots.clone()
        };
        let open_paths_handle = OpenPathsHandle {
            versions: Arc::clone(&self.versions),
            publish_lock: Arc::clone(&self.publish_lock),
        };
        // BT-5188: supervised, so a panic restarts the listener (with
        // backoff) instead of ending it for the rest of the session.
        let flush_rx = super::listeners::shared(flush_rx);
        let listener_open_paths = open_paths_handle.clone();
        let listener_handle = tokio::spawn(super::listeners::supervise(
            "flush_event_listener",
            move || {
                flush_event_listener(
                    listener_client.clone(),
                    listener_roots.clone(),
                    listener_open_paths.clone(),
                    Arc::clone(&flush_rx),
                )
            },
        ));

        // Drains class-loaded / method-installed push events so the runtime
        // client's channel stays open (BT-5080: the former nav cache that
        // consumed them cached nothing and was removed).
        let class_changed_rx = super::listeners::shared(class_changed_rx);
        let class_changed_handle = tokio::spawn(super::listeners::supervise(
            "class_changed_listener",
            move || class_changed_listener(Arc::clone(&class_changed_rx)),
        ));

        let reload_check_handle = self.spawn_reload_check_listener(
            client.clone(),
            reload_check_rx,
            open_paths_handle.clone(),
        );

        {
            let mut runtime_guard = self.runtime.lock().await;
            *runtime_guard = Some(client.clone());
        }
        self.announce_other_build(&client).await;
        // Cancel each prior listener (shouldn't happen, but be defensive)
        // before storing its replacement.
        Self::store_listener_handle(&self.flush_listener, listener_handle).await;
        Self::store_listener_handle(&self.class_changed_listener, class_changed_handle).await;
        Self::store_listener_handle(&self.reload_check_listener, reload_check_handle).await;

        // ADR 0105 surface-parity gap: seed `reload_diagnostics`
        // with any findings that already existed in
        // `beamtalk_workspace_findings_store` before this attach — the
        // `reload_check_handle` listener above only ever delivers *new*
        // outcomes, so without this a fresh LSP session (or one reconnecting
        // after a crash) would show nothing for a caller until the next
        // reload happens to touch it again. Best-effort; see
        // `seed_reload_diagnostics`'s doc for the accepted narrow race with
        // a concurrently-arriving push. Re-reads `workspace_roots` (rather
        // than reusing `listener_roots`, moved into `flush_event_listener`
        // above) — same pattern as `spawn_reload_check_listener`'s own
        // fresh clone.
        let seed_roots = {
            let roots = self.workspace_roots.lock_recover();
            roots.clone()
        };
        seed_reload_diagnostics(
            &self.client,
            &client,
            &seed_roots,
            &self.service,
            &self.reload_diagnostics,
            &open_paths_handle,
        )
        .await;

        Ok(client)
    }

    /// Spawn the reload-check listener task (ADR 0105 Phase 1).
    /// Extracted out of `ensure_runtime_attached` purely to keep that
    /// function under the lint's line-count limit — needs a `RuntimeClient`
    /// clone (to resolve owner class -> URI via `nav-symbols`) plus `Arc`
    /// clones of `service` and `reload_diagnostics` so it can
    /// merge-and-republish, mirroring the flush listener's pattern of
    /// holding only the specific pieces it needs rather than a `Backend`
    /// back-reference.
    pub(in crate::server) fn spawn_reload_check_listener(
        &self,
        runtime_client: RuntimeClient,
        reload_check_rx: tokio::sync::mpsc::UnboundedReceiver<ReloadCheckEvent>,
        open_paths: OpenPathsHandle,
    ) -> tokio::task::JoinHandle<()> {
        let roots = {
            let roots = self.workspace_roots.lock_recover();
            roots.clone()
        };
        let client = self.client.clone();
        let service = Arc::clone(&self.service);
        let reload_diagnostics = Arc::clone(&self.reload_diagnostics);
        let reload_check_rx = super::listeners::shared(reload_check_rx);
        // BT-5188: supervised like the other listeners (each event also runs
        // under its own guard, BT-5131).
        tokio::spawn(super::listeners::supervise(
            "reload_check_listener",
            move || {
                reload_check_listener(
                    client.clone(),
                    runtime_client.clone(),
                    roots.clone(),
                    Arc::clone(&service),
                    Arc::clone(&reload_diagnostics),
                    Arc::clone(&reload_check_rx),
                    open_paths.clone(),
                )
            },
        ))
    }

    /// Abort a previous listener task, if any, and store its replacement.
    /// Extracted out of `ensure_runtime_attached` (which repeats this for
    /// three listeners) purely to keep that function under the lint's
    /// line-count limit.
    pub(in crate::server) async fn store_listener_handle(
        guard: &tokio::sync::Mutex<Option<tokio::task::JoinHandle<()>>>,
        handle: tokio::task::JoinHandle<()>,
    ) {
        let mut guard = guard.lock().await;
        if let Some(prev) = guard.take() {
            prev.abort();
        }
        *guard = Some(handle);
    }

    /// Gives `path` the FFI registry `build`, `test` and `lint` give it when it
    /// is part of the beamtalk repo's `stdlib/` tree (BT-4967).
    ///
    /// The decision is the shared
    /// [`beamtalk_package::ffi_type_registry::lint_type_registry`] with no
    /// package root, not a copy of its rule. A file inside a package (nearest
    /// `beamtalk.toml`) is left to its root's registry: that is how a user
    /// project that merely has a folder named `stdlib` is told apart from the
    /// beamtalk repo, whose stdlib tree has no manifest.
    pub(in crate::server) async fn load_stdlib_file_registry(&self, path: &Utf8PathBuf) {
        let in_package = beamtalk_project::package::find_package_root(path.as_std_path()).is_some();
        let file = path.clone();
        let resolved = if in_package {
            beamtalk_package::ffi_type_registry::ResolvedTypeRegistry::default()
        } else {
            tokio::task::spawn_blocking(move || {
                beamtalk_package::ffi_type_registry::lint_type_registry(
                    None,
                    std::slice::from_ref(&file),
                    &[],
                )
            })
            .await
            .unwrap_or_default()
        };
        self.announce_missing_types(resolved.failures).await;
        let mut svc = self.service.write_recover();
        svc.set_file_native_types(path, resolved.registry);
    }

    /// Tells the user which types are missing: the diagnostics shown without
    /// them can be wrong. The same text is shown once per session.
    async fn announce_missing_types(&self, mut failures: Vec<String>) {
        failures.sort();
        failures.dedup();
        if let Some(message) = beamtalk_core::ffi_type_specs::missing_types_message(&failures) {
            self.announce_once(tower_lsp::lsp_types::MessageType::WARNING, message)
                .await;
        }
    }

    /// Say that the workspace of `runtime` is of another build, if it is
    /// (BT-7416): what the editor shows comes from this server's compiler.
    async fn announce_other_build(&self, runtime: &RuntimeClient) {
        if let Some(note) = beamtalk_repl_protocol::handshake::other_build_note(
            runtime.workspace_version(),
            "the editor's language server",
        ) {
            let message = format!(
                "{note} The problems shown while you type come from the language server, so \
                 they can differ."
            );
            self.announce_once(tower_lsp::lsp_types::MessageType::INFO, message)
                .await;
        }
    }

    /// Show `message` unless this session has shown it.
    async fn announce_once(&self, kind: tower_lsp::lsp_types::MessageType, message: String) {
        if self
            .type_cache
            .lock_recover()
            .announced
            .insert(message.clone())
        {
            self.client
                .show_message(kind, format!("Beamtalk: {message}"))
                .await;
        }
    }

    /// Publishes diagnostics for an open document (see
    /// [`super::publish::Publisher::publish`]).
    pub(in crate::server) async fn publish_diagnostics(&self, uri: &Url) {
        self.publisher.publish(uri).await;
    }
}

/// What a type-cache load reads for the package roots it walks.
struct RootTypes {
    /// The types of the `extracted` roots.
    registry: beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry,
    /// What could be read of each other root.
    incomplete: Vec<(
        PathBuf,
        beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry,
    )>,
    known_erlang_modules: beamtalk_core::ffi_type_specs::KnownErlangModules,
    /// Each root's `native/test/` helper modules.
    test_helpers: Vec<(Utf8PathBuf, HashSet<String>)>,
    /// The roots that need no retry.
    extracted: Vec<PathBuf>,
    /// The types that are missing, over all roots.
    failures: Vec<String>,
}

impl RootTypes {
    fn of(
        roots: &[PathBuf],
        outcome_override: Option<&beamtalk_core::ffi_type_specs::ExtractedTypeSpecs>,
    ) -> Self {
        use beamtalk_core::semantic_analysis::type_checker::NativeTypeRegistry;

        let mut registry = NativeTypeRegistry::new();
        let mut incomplete = Vec::new();
        let mut known_erlang_modules = beamtalk_core::ffi_type_specs::KnownErlangModules::default();
        // BT-5251: per-root `native/test/` helpers, for test files only
        // (loaded once per session, like the set above: helpers added
        // later need an LSP restart).
        let mut test_helpers = Vec::new();
        // Roots whose specs were extracted; only these are marked loaded.
        let mut extracted = Vec::new();
        let mut failures = Vec::new();
        for root_path in roots {
            let Ok(root) = Utf8PathBuf::from_path_buf(root_path.clone()) else {
                // A non-UTF-8 root can never be extracted; don't retry it.
                extracted.push(root_path.clone());
                continue;
            };
            let resolved = root_type_registry(&root, outcome_override);
            let root_registry = resolved.registry.unwrap_or_default();
            if resolved.failures.is_empty() {
                extracted.push(root_path.clone());
                registry.merge(root_registry);
            } else {
                incomplete.push((root_path.clone(), root_registry));
            }
            failures.extend(resolved.failures);
            // BT-4022: project-known Erlang modules for the
            // `unresolved_ffi` check — same per-root walk, unioned
            // across roots (a whole-session simplification, like
            // `set_native_types` below — modules added by a later
            // `beamtalk build` need an LSP restart).
            known_erlang_modules
                .extend(&beamtalk_core::ffi_type_specs::collect_known_erlang_modules(&root));
            test_helpers.push((
                root.clone(),
                beamtalk_core::ffi_type_specs::collect_project_test_helper_modules(&root),
            ));
        }
        RootTypes {
            registry,
            incomplete,
            known_erlang_modules,
            test_helpers,
            extracted,
            failures,
        }
    }
}

/// The FFI type registry for the package at `root`: the one `beamtalk lint`
/// and MCP build (BT-4777) — auto-extracted specs, then the distribution,
/// dependency and project stub tiers on top
/// ([`beamtalk_package::ffi_type_registry::resolve_package_type_registry`]).
/// The root is loaded again on the next load while it has `failures`.
/// `outcome_override` is the test hook standing in for extraction.
fn root_type_registry(
    root: &Utf8PathBuf,
    outcome_override: Option<&beamtalk_core::ffi_type_specs::ExtractedTypeSpecs>,
) -> beamtalk_package::ffi_type_registry::ResolvedTypeRegistry {
    let extracted = outcome_override.cloned().unwrap_or_else(|| {
        beamtalk_package::native_type_specs::extract_project_type_specs(
            &beamtalk_core::build_layout::BuildLayout::new(root),
        )
    });
    let dependency_stubs =
        beamtalk_package::dependency_classes::dependency_layout(root).stub_dirs();
    beamtalk_package::ffi_type_registry::resolve_package_type_registry(
        root,
        extracted,
        &dependency_stubs,
    )
}

/// Clears `preload_in_progress` when dropped, so a panic (caught by
/// `guard_notification`) or early return mid-preload cannot leave
/// diagnostics suppressed for the rest of the session (BT-5131).
pub(in crate::server) struct PreloadGuard {
    service: Arc<RwLock<SimpleLanguageService>>,
    /// Set by `finish()`: after it, `Drop` must not touch the flag, which a
    /// later load (holding `root_load_lock` once ours is released) may own.
    finished: bool,
}

impl PreloadGuard {
    pub(in crate::server) fn begin(service: &Arc<RwLock<SimpleLanguageService>>) -> Self {
        service.write_recover().set_preload_in_progress(true);
        Self {
            service: Arc::clone(service),
            finished: false,
        }
    }

    /// Clears the flag now (so a following republish can send). Idempotent;
    /// `Drop` clears only if this never ran (early return or unwind).
    pub(in crate::server) fn finish(&mut self) {
        if !self.finished {
            self.finished = true;
            self.service.write_recover().set_preload_in_progress(false);
        }
    }
}

impl Drop for PreloadGuard {
    fn drop(&mut self) {
        self.finish();
    }
}

/// Removes a speculatively registered package root on drop unless disarmed
/// (`root = None`), so a failed or panicked load is retried on the next open.
struct UnregisterRootOnDrop<'a> {
    roots: &'a Mutex<Vec<PathBuf>>,
    /// Where an unfinished load (a failed walk or a panic) is counted.
    failures: &'a Mutex<RootPreloadFailures>,
    root: Option<PathBuf>,
}

impl Drop for UnregisterRootOnDrop<'_> {
    fn drop(&mut self) {
        if let Some(root) = self.root.take() {
            self.roots.lock_recover().retain(|r| r != &root);
            self.failures.lock_recover().record_failure(root);
        }
    }
}

/// Failed loads of package roots discovered from open files (BT-5731).
///
/// A root whose load fails is retried on the next `did_open` under it until
/// it has failed [`MAX_PRELOAD_FAILURES`] times — the startup preload's cap.
/// After that the server gives up on it until a source file under it is
/// saved or changes on disk ([`Self::forget_under`]) or a manifest changes
/// ([`Self::note_disk_change`]), so a deterministic failure does not redo the
/// whole-root walk and republish every open file on every open.
#[derive(Debug, Default)]
pub(in crate::server) struct RootPreloadFailures {
    counts: HashMap<PathBuf, u32>,
    /// Roots given up on whose notice has not been shown yet.
    unannounced: Vec<PathBuf>,
}

impl RootPreloadFailures {
    pub(in crate::server) fn record_failure(&mut self, root: PathBuf) {
        let count = self.counts.entry(root.clone()).or_insert(0);
        *count += 1;
        if *count == MAX_PRELOAD_FAILURES {
            tracing::error!(
                root = %root.display(),
                failures = *count,
                "package root could not be indexed; not retrying until a file under it changes"
            );
            self.unannounced.push(root);
        }
    }

    pub(in crate::server) fn gave_up_on(&self, root: &Path) -> bool {
        self.counts
            .get(root)
            .is_some_and(|&n| n >= MAX_PRELOAD_FAILURES)
    }

    fn forget(&mut self, root: &Path) {
        self.counts.remove(root);
    }

    /// Clears the failure count of every root containing `path`, so the next
    /// `did_open` under it tries again.
    pub(in crate::server) fn forget_under(&mut self, path: &Path) {
        self.counts.retain(|root, _| !path.starts_with(root));
    }

    /// A watched path changed on disk. A source file clears the roots
    /// containing it (build output under `_build` does not); a manifest
    /// clears every root, since a root's path dependencies may live outside
    /// it.
    pub(in crate::server) fn note_disk_change(&mut self, path: &camino::Utf8Path) {
        if path.file_name() == Some("beamtalk.toml") {
            self.counts.clear();
        } else if path.extension() == Some("bt") {
            self.forget_under(path.as_std_path());
        }
    }

    /// The roots given up on since the last call.
    pub(in crate::server) fn take_unannounced(&mut self) -> Vec<PathBuf> {
        std::mem::take(&mut self.unannounced)
    }
}

/// The `[format] line-length` of the package `path` belongs to (BT-6344), read
/// from its `beamtalk.toml` at the request, so an edit to it applies to the next
/// format without a restart. The default outside a package or with an invalid
/// section (logged): an editor format must still work.
fn line_length_for(path: &camino::Utf8Path) -> LineLength {
    beamtalk_package::lint_pipeline::find_package_root(path).map_or_else(
        LineLength::default,
        |root| {
            beamtalk_core::compilation::format_settings::load_line_length_for_root(
                root.as_std_path(),
            )
        },
    )
}
