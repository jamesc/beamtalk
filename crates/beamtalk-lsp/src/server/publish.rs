// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Diagnostics publication for open documents, and the cross-file republish
//! worker (BT-5188).
//!
//! [`Publisher`] holds, by `Arc`, exactly the state a publish reads, so the
//! [`Backend`](super::Backend) and a background task share one
//! implementation. [`CrossFileRepublish`] coalesces "a file's interface
//! changed, re-check the other open files" requests into one pass per burst:
//! a client restoring N tabs costs O(N) analyses rather than one full pass
//! per opened file (O(N²)).

use super::ReloadDiagnosticsByUriAndOrigin;
use super::convert::{path_to_stdlib_uri, path_to_uri, uri_to_path};
use super::reload::compute_publish_diagnostics;
use crate::server::lock::{LockRecover, RwLockRecover};
use beamtalk_language_service::SimpleLanguageService;
use camino::Utf8PathBuf;
use std::collections::{HashMap, HashSet};
use std::sync::{Arc, Mutex, OnceLock, RwLock};
use tower_lsp::Client;
use tower_lsp::lsp_types::Url;

/// How long the worker waits after a request before re-checking, so a burst
/// of requests (tabs restored on startup, a quick series of edits) is one
/// pass. Matches the `did_change` debounce.
const CROSS_FILE_REPUBLISH_DELAY: std::time::Duration = std::time::Duration::from_millis(150);

/// The state a diagnostics publish reads (see the module doc).
#[derive(Clone)]
pub(in crate::server) struct Publisher {
    pub(in crate::server) client: Client,
    pub(in crate::server) service: Arc<RwLock<SimpleLanguageService>>,
    pub(in crate::server) versions: Arc<Mutex<HashMap<Utf8PathBuf, i32>>>,
    pub(in crate::server) stdlib_paths: Arc<Mutex<HashSet<Utf8PathBuf>>>,
    pub(in crate::server) reload_diagnostics: Arc<Mutex<ReloadDiagnosticsByUriAndOrigin>>,
    pub(in crate::server) publish_lock: Arc<tokio::sync::Mutex<()>>,
    /// Open files whose analysis panicked during a republish pass (BT-5774).
    pub(in crate::server) panicked_files: Arc<Mutex<PanickedFiles>>,
    /// The client re-requests semantic tokens on
    /// `workspace/semanticTokens/refresh`.
    pub(in crate::server) semantic_tokens_refresh: Arc<std::sync::atomic::AtomicBool>,
    /// Test seam: observes, and can fail, each file's analysis.
    #[cfg(test)]
    pub(in crate::server) analysis_probe: Arc<AnalysisProbe>,
}

/// Test seam for [`Publisher::publish`]: records each URI analysed and
/// panics for the URIs in `panic_on`.
#[cfg(test)]
#[derive(Default)]
pub(in crate::server) struct AnalysisProbe {
    pub(in crate::server) panic_on: Mutex<HashSet<Url>>,
    pub(in crate::server) analysed: Mutex<Vec<Url>>,
}

#[cfg(test)]
impl AnalysisProbe {
    fn before_analysis(&self, uri: &Url) {
        self.analysed.lock_recover().push(uri.clone());
        let fail = self.panic_on.lock_recover().contains(uri);
        assert!(!fail, "injected analysis panic for {uri}");
    }

    pub(in crate::server) fn count(&self, uri: &Url) -> usize {
        self.analysed
            .lock_recover()
            .iter()
            .filter(|u| *u == uri)
            .count()
    }
}

impl Publisher {
    /// Resolves a URI to the internal path key used by the language service.
    ///
    /// - For `file://` URIs: returns the real filesystem path.
    /// - For `untitled:` URIs: returns a synthetic `__untitled__/` path key.
    /// - For `beamtalk-stdlib:///ClassName.bt` URIs: looks up the real path
    ///   from `stdlib_paths`. Returns `None` for unknown class names, invalid
    ///   URI form, or ambiguous filenames.
    pub(in crate::server) fn resolve_path_for_uri(&self, uri: &Url) -> Option<Utf8PathBuf> {
        if uri.scheme() == "beamtalk-stdlib" {
            self.stdlib_uri_to_path(uri)
        } else {
            uri_to_path(uri)
        }
    }

    /// Looks up the real filesystem path for a `beamtalk-stdlib:///ClassName.bt` URI.
    ///
    /// Returns `None` for invalid URI form, unknown class names, or ambiguous filenames.
    fn stdlib_uri_to_path(&self, uri: &Url) -> Option<Utf8PathBuf> {
        // Only canonical form: no host, no query, no fragment.
        if uri.host().is_some() || uri.query().is_some() || uri.fragment().is_some() {
            return None;
        }
        let path = uri.path().trim_start_matches('/');
        // Require non-empty, no sub-paths, .bt extension only.
        if path.is_empty()
            || path.contains('/')
            || !std::path::Path::new(path)
                .extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("bt"))
        {
            return None;
        }

        let stdlib_paths = self.stdlib_paths.lock_recover();
        let mut matches = stdlib_paths.iter().filter(|p| p.file_name() == Some(path));
        let first = matches.next()?.clone();
        // Ambiguous: multiple files with the same name → None.
        if matches.next().is_some() {
            return None;
        }
        Some(first)
    }

    fn file_version_for_uri(&self, uri: &Url) -> Option<i32> {
        let path = self.resolve_path_for_uri(uri)?;
        let versions = self.versions.lock_recover();
        versions.get(&path).copied()
    }

    /// True while the editor has `uri` open (it has a recorded version).
    fn is_open_uri(&self, uri: &Url) -> bool {
        self.resolve_path_for_uri(uri)
            .is_some_and(|path| self.versions.lock_recover().contains_key(&path))
    }

    /// Publishes diagnostics for an open document (see
    /// [`Backend::publish_diagnostics`](super::Backend::publish_diagnostics)).
    pub(in crate::server) async fn publish(&self, uri: &Url) {
        // a didOpen/didChange/didSave racing the LSP's startup
        // workspace preload can compute diagnostics against a partially-
        // populated `ProjectIndex` (e.g. a sibling class not yet indexed),
        // producing a false `Unresolved class` warning. Sending it would
        // race `republish_open_diagnostics` — the self-healing pass the
        // startup sequence runs once preload completes — to be the last
        // `publishDiagnostics` notification the client sees for this URI,
        // and that race is not guaranteed to resolve in the correct
        // notification's favor. Skip the send entirely: every caller of
        // this method (`did_open`/`did_change`/`did_save`, plus
        // `republish_open_diagnostics` itself) has already recorded this
        // path as open (in `Backend::versions`) before calling here, so
        // `republish_open_diagnostics` is guaranteed to (re)publish it
        // once, correctly, after preload finishes — see
        // `is_preload_in_progress`'s doc for why this check and that
        // recording never race each other.
        //
        // This check lives here, not in the shared `publish_diagnostics_impl`,
        // precisely because that invariant does *not* unconditionally
        // hold for its other two callers, `reload_check_listener` and
        // `seed_reload_diagnostics` — both target URIs that need not be open
        // in the editor (see their own comments), and unconditionally gating
        // their sends here would silently and permanently drop a
        // reload-induced diagnostic for a *closed* file, with nothing left to
        // resend it. Those two callers instead gate themselves conditionally
        // via `should_defer_reload_publish_for_preload`: deferring only when
        // the target URI is *also* open, so the same
        // guarantee this method relies on — `republish_open_diagnostics`
        // resends every open path once preload completes — covers them too.
        {
            let svc = self.service.read_recover();
            if svc.is_preload_in_progress() {
                return;
            }
        }
        let version = self.file_version_for_uri(uri);
        #[cfg(test)]
        self.analysis_probe.before_analysis(uri);
        // BT-5078/BT-6042: analysis runs on the blocking pool under a shared read
        // lock (never across an `.await`); only the open-check plus
        // the send is serialised with `did_close`'s clearing publish, so a
        // publish that raced a close can't resurrect diagnostics on the
        // closed tab, and a slow analysis never blocks a close.
        let Some(diagnostics) =
            compute_publish_diagnostics(&self.service, &self.reload_diagnostics, uri).await
        else {
            return;
        };
        let _publishing = self.publish_lock.lock().await;
        // The document may have closed, or moved to a newer version (whose own
        // publish is now ahead of or behind us), while we analysed. Sending
        // this older result could overwrite newer diagnostics for a client
        // that ignores versions, so drop it; the newer edit publishes its own.
        if !self.is_open_uri(uri) || self.file_version_for_uri(uri) != version {
            return;
        }
        self.client
            .publish_diagnostics(uri.clone(), diagnostics, version)
            .await;
    }

    /// Replaces `uri`'s diagnostics with one saying its analysis failed
    /// (BT-5774), so a file the republish pass skips does not keep showing
    /// stale diagnostics with nothing to say why.
    async fn publish_analysis_failed(&self, uri: &Url, version: i32) {
        let _publishing = self.publish_lock.lock().await;
        if !self.is_open_uri(uri) || self.file_version_for_uri(uri) != Some(version) {
            return;
        }
        let diagnostic = tower_lsp::lsp_types::Diagnostic {
            range: tower_lsp::lsp_types::Range::default(),
            severity: Some(tower_lsp::lsp_types::DiagnosticSeverity::ERROR),
            source: Some("beamtalk".to_string()),
            message: "Internal error: analysing this file failed, so its diagnostics are \
                      not shown. It is checked again when you edit it. Please report this \
                      with the server log."
                .to_string(),
            ..Default::default()
        };
        self.client
            .publish_diagnostics(uri.clone(), vec![diagnostic], Some(version))
            .await;
    }

    /// Tries every file whose analysis panicked again on the next pass.
    pub(in crate::server) fn forget_panicked_files(&self) {
        self.panicked_files.lock_recover().versions.clear();
    }

    /// Re-publishes diagnostics for every open file.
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
    /// BT-5774: a file whose analysis panics is recorded in
    /// [`PanickedFiles`], shown an "analysis failed" diagnostic, and the pass
    /// goes on to the rest. Later passes skip it until it is edited, reopened,
    /// or something outside the editor changes the index
    /// ([`Self::forget_panicked_files`]): a deterministic panic used to abort
    /// every pass at the same file, so the files after it were never
    /// republished.
    pub(in crate::server) async fn republish_open(&self) {
        self.refresh_semantic_tokens();
        let open: Vec<(Utf8PathBuf, i32)> = self
            .versions
            .lock_recover()
            .iter()
            .map(|(p, v)| (p.clone(), *v))
            .collect();
        self.panicked_files
            .lock_recover()
            .retain_open(open.iter().map(|(p, _)| p));
        for (path, version) in open {
            if self.panicked_files.lock_recover().skips(&path, version) {
                continue;
            }
            let is_stdlib = self.stdlib_paths.lock_recover().contains(&path);
            let uri = if is_stdlib {
                path_to_stdlib_uri(&path)
            } else {
                path_to_uri(&path)
            };
            if let Some(uri) = uri
                && let Err(panic) = super::guard::catch_panic(self.publish(&uri)).await
            {
                tracing::error!(
                    path = %path,
                    version,
                    %panic,
                    "analysis panicked while republishing; skipping this file until it changes"
                );
                self.panicked_files.lock_recover().record(path, version);
                self.publish_analysis_failed(&uri, version).await;
            }
        }
    }
}

impl Publisher {
    /// Asks the client to request the open files' semantic tokens again: they
    /// depend on the other indexed files, like diagnostics, but only the
    /// client can start the request. Does not wait for the answer.
    fn refresh_semantic_tokens(&self) {
        if self
            .semantic_tokens_refresh
            .load(std::sync::atomic::Ordering::SeqCst)
        {
            let client = self.client.clone();
            tokio::spawn(async move {
                if let Err(error) = client.semantic_tokens_refresh().await {
                    tracing::warn!(%error, "client refused to refresh semantic tokens");
                }
            });
        }
    }
}

/// Open files whose analysis panicked in a republish pass, with the version
/// that panicked (BT-5774). Like `RootPreloadFailures`, a deterministic
/// failure is not retried until its input changes: here, until the editor
/// sends a new version, the file is closed or reopened, or the index changes
/// behind the editor (preload, a package root load, a disk change).
#[derive(Debug, Default)]
pub(in crate::server) struct PanickedFiles {
    versions: HashMap<Utf8PathBuf, i32>,
}

impl PanickedFiles {
    /// Tries `path` again on the next pass (it was reopened).
    pub(in crate::server) fn forget(&mut self, path: &Utf8PathBuf) {
        self.versions.remove(path);
    }

    fn record(&mut self, path: Utf8PathBuf, version: i32) {
        self.versions.insert(path, version);
    }

    /// True while `path` is still at the version whose analysis panicked.
    fn skips(&self, path: &Utf8PathBuf, version: i32) -> bool {
        self.versions.get(path) == Some(&version)
    }

    /// Forgets files no longer open, so a reopened file is tried again.
    fn retain_open<'a>(&mut self, open: impl Iterator<Item = &'a Utf8PathBuf>) {
        let open: HashSet<&Utf8PathBuf> = open.collect();
        self.versions.retain(|p, _| open.contains(p));
    }
}

/// Aborts a task when dropped, so the worker ends with its `Backend`.
struct AbortOnDrop(tokio::task::AbortHandle);

impl Drop for AbortOnDrop {
    fn drop(&mut self) {
        self.0.abort();
    }
}

/// Coalesces cross-file republish requests (see the module doc).
///
/// A pass re-checks every open file, including the ones whose edits asked
/// for it. Those published their own diagnostics already, but a later
/// request in the same burst may have changed what they resolve, so they are
/// not skipped: one extra analysis per triggering file, in exchange for never
/// leaving one stale.
#[derive(Default)]
pub(in crate::server) struct CrossFileRepublish {
    wake: Arc<tokio::sync::Notify>,
    /// Requests so far; the worker waits until this stops moving.
    requests: Arc<std::sync::atomic::AtomicU64>,
    /// Started on the first request (a tokio runtime is running by then).
    worker: OnceLock<AbortOnDrop>,
}

impl CrossFileRepublish {
    /// Asks for every open file to be re-checked soon. The pass runs once
    /// requests have been quiet for [`CROSS_FILE_REPUBLISH_DELAY`] (or after
    /// [`CROSS_FILE_REPUBLISH_MAX_WAIT`] of continuous requests), so a burst
    /// is served by one pass; a request during a pass schedules one more.
    pub(in crate::server) fn request(&self, publisher: &Publisher) {
        self.worker.get_or_init(|| {
            let wake = Arc::clone(&self.wake);
            let requests = Arc::clone(&self.requests);
            let publisher = publisher.clone();
            let task = tokio::spawn(super::listeners::supervise(
                "cross_file_republish",
                move || {
                    let (wake, requests, publisher) =
                        (Arc::clone(&wake), Arc::clone(&requests), publisher.clone());
                    async move {
                        // Requests covered by a finished pass. A fresh run
                        // (first start, or a restart after a panic mid-pass)
                        // starts at 0, so requests the interrupted pass did
                        // not finish are served without waiting for a new
                        // wake-up; a wake-up left over from requests a pass
                        // already covered is spent without another pass.
                        let mut served = 0;
                        loop {
                            if requests.load(std::sync::atomic::Ordering::SeqCst) == served {
                                wake.notified().await;
                                continue;
                            }
                            settle(&requests).await;
                            let covered = requests.load(std::sync::atomic::Ordering::SeqCst);
                            publisher.republish_open().await;
                            served = covered;
                        }
                    }
                },
            ));
            AbortOnDrop(task.abort_handle())
        });
        self.requests
            .fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        self.wake.notify_one();
    }
}

/// Upper bound on how long continuous requests can postpone a pass.
const CROSS_FILE_REPUBLISH_MAX_WAIT: std::time::Duration = std::time::Duration::from_secs(2);

/// Waits until no request has arrived for [`CROSS_FILE_REPUBLISH_DELAY`],
/// or [`CROSS_FILE_REPUBLISH_MAX_WAIT`] has passed.
async fn settle(requests: &std::sync::atomic::AtomicU64) {
    let started = tokio::time::Instant::now();
    loop {
        let seen = requests.load(std::sync::atomic::Ordering::SeqCst);
        tokio::time::sleep(CROSS_FILE_REPUBLISH_DELAY).await;
        if requests.load(std::sync::atomic::Ordering::SeqCst) == seen
            || started.elapsed() >= CROSS_FILE_REPUBLISH_MAX_WAIT
        {
            return;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::server::Backend;

    /// Waits (up to 10 s) until `uri` has been analysed `n` times.
    async fn analysed(publisher: &Publisher, uri: &Url, n: usize) {
        let deadline = tokio::time::Instant::now() + std::time::Duration::from_secs(10);
        while publisher.analysis_probe.count(uri) < n {
            assert!(
                tokio::time::Instant::now() < deadline,
                "{uri} analysed {} times, expected {n}",
                publisher.analysis_probe.count(uri)
            );
            // sleep: poll for the background republish worker.
            tokio::time::sleep(std::time::Duration::from_millis(20)).await;
        }
    }

    /// BT-5774: a file whose analysis panics is skipped by the cross-file
    /// republish pass; the files after it are still republished, and it is
    /// not analysed again until its version changes.
    #[tokio::test]
    async fn republish_skips_a_panicking_file_until_it_changes() {
        let (service, _socket) = tower_lsp::LspService::new(Backend::new);
        let backend: &Backend = service.inner();
        let publisher = backend.publisher.clone();
        let dir = std::env::temp_dir().join("bt-5774-republish-panic");
        let paths: Vec<Utf8PathBuf> = (0..8)
            .map(|i| Utf8PathBuf::from_path_buf(dir.join(format!("f{i}.bt"))).expect("utf8"))
            .collect();
        for p in &paths {
            publisher.versions.lock_recover().insert(p.clone(), 1);
        }
        // Fail the file the pass visits first, so every other file comes
        // after it.
        let order: Vec<Utf8PathBuf> = publisher.versions.lock_recover().keys().cloned().collect();
        let bad = path_to_uri(&order[0]).expect("uri");
        let last = path_to_uri(&order[7]).expect("uri");
        publisher
            .analysis_probe
            .panic_on
            .lock_recover()
            .insert(bad.clone());

        backend.request_cross_file_republish();
        analysed(&publisher, &last, 1).await;
        for p in &order[1..] {
            let uri = path_to_uri(p).expect("uri");
            assert_eq!(
                publisher.analysis_probe.count(&uri),
                1,
                "{uri} after the panicking file is republished once"
            );
        }

        // A second pass does not retry the unchanged file. (Before the fix
        // the worker restarted after the panic and re-ran the pass, which
        // the 1 s wait would also catch.)
        tokio::time::sleep(std::time::Duration::from_secs(1)).await;
        backend.request_cross_file_republish();
        analysed(&publisher, &last, 2).await;
        assert_eq!(
            publisher.analysis_probe.count(&bad),
            1,
            "the panicking file is not retried while unchanged"
        );

        // Once it changes, it is analysed again.
        publisher.analysis_probe.panic_on.lock_recover().clear();
        publisher
            .versions
            .lock_recover()
            .insert(order[0].clone(), 2);
        backend.request_cross_file_republish();
        analysed(&publisher, &bad, 2).await;
    }
}
