// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Persistent metadata cache for incremental Pass 1 builds.
//!
//! Serialises the class indexes and `ClassInfo` vectors that Pass 1 produces so
//! that unchanged files can be skipped on the next build. The cache stores
//! per-file metadata keyed by source path, together with a SHA-256 hash of the
//! file's contents so staleness can be detected correctly — mtime is
//! not used for this decision because it lies under git operations (branch
//! switches restore old content under a fresh mtime) and under tools that
//! preserve or backdate mtimes on write, either of which can make an
//! mtime-keyed cache serve stale (incorrect) results.
//!
//! The cache is invalidated entirely when `beamtalk.toml` changes (mtime check
//! — the manifest itself isn't content-hashed, only source files are) or when
//! `--force` is used.
//!
//! This module also owns the sibling "beam hash" sidecar
//! ([`load_beam_hash_cache`]/[`save_beam_hash_cache`]) that backs
//! `build.rs`'s `detect_changes`: the content hash of each source file as of
//! its last successful `.beam` compilation. It's a separate cache from
//! [`Pass1Cache`] because `detect_changes` runs for every build — including
//! manifest-less single-file builds, where `Pass1Cache` never applies.

use beamtalk_core::semantic_analysis::class_hierarchy::{ClassHierarchy, ClassInfo};
use beamtalk_process::errln;
use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use miette::{Context, IntoDiagnostic, Result};
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::fs;
use std::time::SystemTime;
use tracing::{debug, info, warn};

use super::build::{FileIndex, Pass1Index, scan_source_file};
use super::util::{beam_file_is_well_formed, content_hash_of, content_hashes_of, mtime_of};

/// Name of the cache file stored inside the build directory.
pub(crate) const CACHE_FILENAME: &str = ".beamtalk-pass1-cache.json";

/// Current cache format version. Bump when the serialised layout changes.
/// v2: `ClassInfo` gained `surface_incomplete`; entries gained
/// per-file extension definitions.
/// v3: `CacheEntry.mtime` replaced by `CacheEntry.content_hash` — staleness
/// is now keyed on file content, not filesystem mtime.
/// v4: entries gained `protocol_uses` (ADR 0127 §10a; BT-3591) — a file's
/// `uses:` protocol names, persisted so they survive a fresh-file cache hit
/// instead of only being known for files re-scanned this build. Bumped
/// (rather than relying on `#[serde(default)]`) so every project gets one
/// clean rebuild that populates it, instead of silently treating every
/// already-cached file as using no protocols until it next goes stale.
/// v5: `protocol_uses` entries are `protocol_use_key`s — `pkg@Name` for a
/// package-qualified `uses:` — so a qualified use is hashed against the
/// protocol of that package, not of a same-named one (BT-3684).
/// v6: an entry records *every* class its file declares, not only those that
/// win a cross-file duplicate, so the winner can be re-picked when another
/// file changes (BT-3686).
/// v7: `ClassInfo` gained `in_caller_new1` (BT-4501).
/// v8: Pass 1 infos carry the real `in_caller_new1` body shape (it was always
/// `false` there), so v7 entries would hide it from cross-file callers
/// (BT-4640).
/// v9: entries no longer carry per-file extension definitions (ADR 0152).
/// v10: `MethodInfo` dropped its single-variant `kind` field (BT-5220).
/// v11: `ClassInfo` replaced `in_caller_new1` with `in_caller_constructors`
/// (ADR 0167 §4).
/// v12: the cache records the rule those verdicts were made by
/// (`constructor_rule`).
/// v13: `ClassInfo` gained `slot_getters` (BT-7120).
/// v14: `ClassInfo` gained `resource_methods` (BT-7199).
const CACHE_VERSION: u32 = 14;

/// On-disk representation of the Pass 1 metadata cache.
///
/// File paths are stored as `String` keys (not `Utf8PathBuf`) because camino
/// does not have serde enabled in the workspace, and adding it for just this
/// cache would be an unnecessarily broad change.
#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct Pass1Cache {
    /// Format version — if this doesn't match `CACHE_VERSION` the cache is
    /// discarded silently.
    version: u32,

    /// Modification time of `beamtalk.toml` when the cache was written.
    /// If the manifest has changed since, the entire cache is invalidated.
    #[serde(with = "system_time_serde")]
    manifest_mtime: Option<SystemTime>,

    /// The list of functions the entries' `in_caller_constructors` verdicts
    /// were judged by (`ClassHierarchy::in_caller_constructor_rule_key`). If
    /// this compiler's list differs, everything is recompiled: the verdicts are
    /// also in the compiled classes and in their callers.
    constructor_rule: String,

    /// Per-file metadata entries, keyed by the canonical source path (as string).
    entries: HashMap<String, CacheEntry>,
}

/// Cached metadata for a single source file.
#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct CacheEntry {
    /// SHA-256 content hash of the source file when this entry was recorded.
    /// The source of truth for staleness — see the module doc for
    /// why mtime isn't used.
    content_hash: String,

    /// Everything the file contributes to Pass 1 — *every* class it declares,
    /// not only those that win a cross-file duplicate (BT-3686), so the winner
    /// can be re-picked from the files' order when another file changes.
    #[serde(flatten)]
    index: FileIndex,

    /// Names of every protocol this file's classes declare via `uses:`
    /// (ADR 0127 §10a; BT-3591) — persisted so a cache-fresh file (skipped
    /// by Pass 1's re-scan) still reports its protocol uses to
    /// `detect_changes`'s cache-key derivation. See this field's consumer,
    /// `IncrementalPass1Result.file_protocol_uses`, for why deriving this
    /// only from freshly re-scanned files silently breaks protocol-driven
    /// incremental rebuilds after the first transitional build.
    protocol_uses: Vec<EcoString>,
}

/// Result of loading the cache and merging with fresh data.
pub(crate) struct IncrementalPass1Result {
    /// Merged class → module index (cached + freshly-scanned).
    pub class_module_index: HashMap<String, String>,
    /// Merged class → superclass index.
    pub class_superclass_index: HashMap<String, String>,
    /// Merged `ClassInfo` vector.
    pub all_class_infos: Vec<ClassInfo>,
    /// Cached ASTs for files that were re-scanned in this build.
    pub cached_asts: HashMap<Utf8PathBuf, super::build::CachedAst>,
    /// Whether the manifest changed and forced a full cache invalidation.
    /// When true, Pass 2 should also force-recompile all files.
    pub manifest_invalidated: bool,
    /// Content hash of every file in `source_files`, keyed by path string —
    /// computed once for this Pass 1 pass and handed back so
    /// Pass 2's `detect_changes` can reuse them instead of re-hashing every
    /// file's content a second time. See [`super::util::content_hashes_of`].
    pub source_hashes: HashMap<String, String>,
    /// Every class's `uses:` protocol names, keyed by the declaring file
    /// (ADR 0127 §10a; BT-3591) — covers *every* file in `source_files`,
    /// not just the ones re-scanned this build: a cache-fresh file's uses
    /// come from its persisted `CacheEntry.protocol_uses`, a re-scanned
    /// file's from its freshly-parsed `cached_asts` entry. Feeds
    /// `detect_changes`'s cache-key derivation (`build.rs`), so an
    /// unchanged file whose used protocol's *content* changed is still
    /// correctly detected as needing recompilation on every build, not
    /// just the first one after the file itself was last re-scanned.
    pub file_protocol_uses: HashMap<Utf8PathBuf, Vec<EcoString>>,
}

/// A versioned JSON sidecar stored in the build directory.
///
/// All four sidecars (Pass 1 cache, beam hashes, diagnostics, and the
/// native-outputs digests, which live in the native build directory rather
/// than the build directory) share one load/save protocol: best-effort I/O, a
/// format-version gate, and the same atomic write. [`load_sidecar`] /
/// [`save_sidecar`] implement it once.
trait Sidecar: Serialize + serde::de::DeserializeOwned {
    /// File name inside the build directory.
    const FILENAME: &'static str;
    /// Human-readable name used in log messages.
    const LABEL: &'static str;
    /// Current format version; a stored `version()` that differs is a miss.
    const VERSION: u32;
    /// What a corrupt or version-mismatched sidecar costs, for the log line.
    const MISS_EFFECT: &'static str;

    /// The format version recorded in the file.
    fn version(&self) -> u32;
    /// Number of entries, for the debug log line.
    fn entry_count(&self) -> usize;
    /// Replace every per-file key with `f(key)`, dropping the entries `f`
    /// maps to `None` (see [`stored_key`] / [`loaded_key`]).
    fn rekey(&mut self, f: &dyn Fn(&str) -> Option<String>);
}

/// Rebuild `map` with each key replaced by `f(key)`; `None` drops the entry.
fn rekey_map<V>(map: &mut HashMap<String, V>, f: &dyn Fn(&str) -> Option<String>) {
    *map = map
        .drain()
        .filter_map(|(key, value)| f(&key).map(|key| (key, value)))
        .collect();
}

/// Marks a sidecar key stored relative to the sidecar's own directory
/// (BT-5391). No real path starts with `\0`.
const RELATIVE_KEY_MARKER: char = '\0';

/// The on-disk form of the per-file key `key` (a source path, possibly with a
/// `\0own`-style suffix) in a sidecar under `build_dir` (BT-5391).
///
/// Source paths are spelled however the build was asked for: `beamtalk build`
/// gives `./src/a.bt`, `beamtalk run .` an absolute `/home/u/app/src/a.bt`.
/// Both name the same file, and `build_dir` is spelled with the same prefix
/// (`./_build/dev/ebin`, `/home/u/app/_build/dev/ebin`), so storing the key
/// relative to `build_dir` (`\0../../../src/a.bt`) gives one entry whichever
/// command built last. A key that shares no such prefix with `build_dir` is
/// stored as it is.
fn stored_key(build_dir: &Utf8Path, key: &str) -> String {
    use camino::Utf8Component;
    let key_path = Utf8Path::new(key);
    if key_path.is_absolute() != build_dir.is_absolute() {
        return key.to_string();
    }
    let base: Vec<Utf8Component<'_>> = build_dir.components().collect();
    let parts: Vec<Utf8Component<'_>> = key_path.components().collect();
    let common = base.iter().zip(&parts).take_while(|(a, b)| a == b).count();
    let ups = &base[common..];
    let rest = &parts[common..];
    // Only plain names on both sides: a `..` in `ups` cannot be climbed back
    // out of, and one in `rest` would read as another climb on load.
    let plain = |c: &Utf8Component<'_>| matches!(c, Utf8Component::Normal(_));
    if rest.is_empty() || !ups.iter().all(plain) || !rest.iter().all(plain) {
        return key.to_string();
    }
    let mut relative = String::new();
    relative.push(RELATIVE_KEY_MARKER);
    for _ in ups {
        relative.push_str("../");
    }
    relative.push_str(rest.iter().collect::<Utf8PathBuf>().as_str());
    relative
}

/// The inverse of [`stored_key`]: the in-memory key for the stored `key`,
/// spelled with `build_dir`'s prefix. `None` (the entry is dropped, a cache
/// miss) when the relative key climbs above all of `build_dir`.
fn loaded_key(build_dir: &Utf8Path, key: &str) -> Option<String> {
    let Some(mut relative) = key.strip_prefix(RELATIVE_KEY_MARKER) else {
        return Some(key.to_string());
    };
    let mut base = build_dir.to_path_buf();
    while let Some(rest) = relative.strip_prefix("../") {
        if !base.pop() {
            return None;
        }
        relative = rest;
    }
    Some(base.join(relative).into_string())
}

/// Load sidecar `S` from `build_dir`; `None` on no file, corrupt JSON, or a
/// version mismatch (each logged with `S::MISS_EFFECT`).
fn load_sidecar<S: Sidecar>(build_dir: &Utf8Path) -> Option<S> {
    let path = build_dir.join(S::FILENAME);
    let Ok(data) = fs::read_to_string(&path) else {
        debug!("No {} found at {path}", S::LABEL);
        return None;
    };

    let Ok(mut sidecar) = serde_json::from_str::<S>(&data) else {
        warn!("{} is corrupt or unreadable — {}", S::LABEL, S::MISS_EFFECT);
        return None;
    };

    if sidecar.version() != S::VERSION {
        info!(
            cached = sidecar.version(),
            current = S::VERSION,
            "{} version mismatch — {}",
            S::LABEL,
            S::MISS_EFFECT
        );
        return None;
    }

    sidecar.rekey(&|key| loaded_key(build_dir, key));
    debug!(
        entries = sidecar.entry_count(),
        "Loaded {} from {path}",
        S::LABEL
    );
    Some(sidecar)
}

/// Save sidecar `S` to `build_dir`, its keys in their stored form
/// ([`stored_key`]). Best-effort — serialisation or I/O failures are logged
/// as warnings but never fail the build.
fn save_sidecar<S: Sidecar>(build_dir: &Utf8Path, mut sidecar: S) {
    sidecar.rekey(&|key| Some(stored_key(build_dir, key)));
    let path = build_dir.join(S::FILENAME);
    let data = match serde_json::to_string(&sidecar) {
        Ok(d) => d,
        Err(e) => {
            warn!(error = %e, "Failed to serialise {}", S::LABEL);
            return;
        }
    };

    if let Err(e) = crate::commands::util::write_atomic_if_changed(&path, &data, ".beamtalk-cache.")
    {
        warn!(error = %e, "Failed to write {} to {path}", S::LABEL);
        return;
    }

    debug!(
        entries = sidecar.entry_count(),
        "Saved {} to {path}",
        S::LABEL
    );
}

impl Sidecar for Pass1Cache {
    const FILENAME: &'static str = CACHE_FILENAME;
    const LABEL: &'static str = "Pass 1 cache";
    const VERSION: u32 = CACHE_VERSION;
    const MISS_EFFECT: &'static str = "rebuilding";
    fn version(&self) -> u32 {
        self.version
    }
    fn entry_count(&self) -> usize {
        self.entries.len()
    }
    fn rekey(&mut self, f: &dyn Fn(&str) -> Option<String>) {
        rekey_map(&mut self.entries, f);
    }
}

impl Sidecar for BeamHashCache {
    const FILENAME: &'static str = BEAM_HASH_CACHE_FILENAME;
    const LABEL: &'static str = "beam-hash cache";
    const VERSION: u32 = BEAM_HASH_CACHE_VERSION;
    const MISS_EFFECT: &'static str = "treating all files as changed";
    fn version(&self) -> u32 {
        self.version
    }
    fn entry_count(&self) -> usize {
        self.hashes.len()
    }
    fn rekey(&mut self, f: &dyn Fn(&str) -> Option<String>) {
        rekey_map(&mut self.hashes, f);
    }
}

impl Sidecar for DiagnosticsCache {
    const FILENAME: &'static str = DIAGNOSTICS_CACHE_FILENAME;
    const LABEL: &'static str = "diagnostics cache";
    const VERSION: u32 = DIAGNOSTICS_CACHE_VERSION;
    const MISS_EFFECT: &'static str = "recompiling unchanged files";
    fn version(&self) -> u32 {
        self.version
    }
    fn entry_count(&self) -> usize {
        self.diagnostics.len()
    }
    fn rekey(&mut self, f: &dyn Fn(&str) -> Option<String>) {
        rekey_map(&mut self.diagnostics, f);
    }
}

/// Result of loading the cache — distinguishes "no cache" from "manifest invalidated".
enum CacheLoadResult {
    /// Cache loaded successfully.
    Hit(Pass1Cache),
    /// No cache found, or cache was corrupt/version-mismatched.
    Miss,
    /// Cache existed but the manifest, or the rule in
    /// [`Pass1Cache::constructor_rule`], changed — all files must be recompiled.
    ManifestInvalidated,
}

/// Load the Pass 1 cache from `build_dir`, if it exists and is valid.
///
/// Returns `Miss` if the cache doesn't exist, has a version mismatch,
/// or is corrupt. Returns `ManifestInvalidated` if the manifest or the
/// constructor rule has changed.
fn load_cache(build_dir: &Utf8Path, manifest_path: Option<&Utf8Path>) -> CacheLoadResult {
    let Some(cache) = load_sidecar::<Pass1Cache>(build_dir) else {
        return CacheLoadResult::Miss;
    };

    if cache.constructor_rule != ClassHierarchy::in_caller_constructor_rule_key() {
        info!("The rule for constructors that run in the caller has changed — rebuilding");
        return CacheLoadResult::ManifestInvalidated;
    }

    // Manifest mtime check: if beamtalk.toml has changed, invalidate everything
    if let Some(mp) = manifest_path {
        let current_mtime = mtime_of(mp);
        if current_mtime != cache.manifest_mtime {
            info!("beamtalk.toml has changed — invalidating Pass 1 cache");
            return CacheLoadResult::ManifestInvalidated;
        }
    } else if cache.manifest_mtime.is_some() {
        // Cache was written with a manifest that no longer exists
        info!("beamtalk.toml removed — invalidating Pass 1 cache");
        return CacheLoadResult::ManifestInvalidated;
    }

    CacheLoadResult::Hit(cache)
}

/// Save the Pass 1 cache to `build_dir`.
///
/// Cache persistence is best-effort — serialization or I/O failures are logged
/// as warnings but never fail the build.
fn save_cache(
    build_dir: &Utf8Path,
    manifest_path: Option<&Utf8Path>,
    file_entries: HashMap<String, CacheEntry>,
) {
    let manifest_mtime = manifest_path.and_then(mtime_of);

    let cache = Pass1Cache {
        version: CACHE_VERSION,
        constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
        manifest_mtime,
        entries: file_entries,
    };

    save_sidecar(build_dir, cache);
}

/// Discard the Pass 1 metadata cache from `build_dir` (ADR 0098).
///
/// Called on a project-scope provenance miss. A forced rebuild already ignores
/// and overwrites the cache, but the cached `ClassInfo` / class-index entries
/// are compiler-*derived* from the source AST and just as version-sensitive as
/// the `.beam` output, so we remove the stale file outright rather than trust
/// that the rebuild reaches every entry. Best-effort: a removal failure is
/// logged, never fatal.
pub(crate) fn discard_pass1_cache(build_dir: &Utf8Path) {
    let cache_path = build_dir.join(CACHE_FILENAME);
    match fs::remove_file(&cache_path) {
        Ok(()) => debug!("Discarded Pass 1 cache at {cache_path} (provenance miss)"),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => warn!(error = %e, "Failed to discard Pass 1 cache at {cache_path}"),
    }
}

/// Name of the sidecar file recording, for each source file, the content
/// hash that produced its currently-compiled `.beam`.
const BEAM_HASH_CACHE_FILENAME: &str = ".beamtalk-beam-hashes.json";

/// Format version for the beam-hash sidecar. Bump when the layout changes or
/// the meaning of a stored key does (2: a file keys on the slice of the
/// cross-file surface it consulted, BT-4690).
const BEAM_HASH_CACHE_VERSION: u32 = 2;

/// On-disk representation of the beam-hash sidecar.
#[derive(Debug, Default, Serialize, Deserialize)]
struct BeamHashCache {
    /// Format version — if this doesn't match `BEAM_HASH_CACHE_VERSION` the
    /// cache is discarded silently (every file is then treated as changed
    /// until the next successful build repopulates it).
    version: u32,
    /// Source path (as string) → content hash of the source that produced
    /// the `.beam` currently on disk for it.
    hashes: HashMap<String, String>,
}

/// Load the beam-hash sidecar for `build_dir`.
///
/// Returns an empty map on any miss — no file, corrupt JSON, or a version
/// mismatch. `detect_changes` treats a file with no recorded hash as changed,
/// so a miss just costs one extra rebuild per affected file, never a stale
/// skip.
pub(crate) fn load_beam_hash_cache(build_dir: &Utf8Path) -> HashMap<String, String> {
    load_sidecar::<BeamHashCache>(build_dir).map_or_else(HashMap::new, |cache| cache.hashes)
}

/// BT-5074: forget the recorded hash of each of `sources` before an erlc
/// batch compiles them. The worker writes beams one module at a time, so a
/// batch that fails part-way (or a build killed mid-batch) can leave a new
/// beam on disk for a file whose stored hash still describes the *previous*
/// content. Editing such a file back to that content
/// would otherwise look unchanged while the beam on disk is the failed
/// edit's. A dropped entry makes the next build recompile the file.
pub(crate) fn invalidate_beam_hashes<'a>(
    build_dir: &Utf8Path,
    sources: impl IntoIterator<Item = &'a str>,
) {
    let mut hashes = load_beam_hash_cache(build_dir);
    for source in sources {
        hashes.remove(source);
    }
    save_beam_hash_cache(build_dir, &hashes);
}

/// Save the beam-hash sidecar to `build_dir`.
///
/// Call only after a successful `.beam` compile — the saved hashes assert
/// "this content produced the `.beam` now on disk". Best-effort like
/// [`save_cache`]: serialization or I/O failures are logged, never fatal.
pub(crate) fn save_beam_hash_cache(build_dir: &Utf8Path, hashes: &HashMap<String, String>) {
    let cache = BeamHashCache {
        version: BEAM_HASH_CACHE_VERSION,
        hashes: hashes.clone(),
    };

    save_sidecar(build_dir, cache);
}

/// Name of the sidecar recording the digest of every file rebar3 left in
/// its dependencies' `ebin` directories (BT-5730).
const NATIVE_OUTPUTS_FILENAME: &str = ".beamtalk-native-outputs.json";

/// Format version for the native-outputs sidecar.
const NATIVE_OUTPUTS_VERSION: u32 = 1;

/// On-disk form of the native-outputs sidecar. Keys are names, not paths
/// (`<app>/<file>` and `<app>`), so they mean the same thing however the
/// project root was spelled and on every platform.
#[derive(Debug, Default, Serialize, Deserialize)]
struct NativeOutputDigests {
    version: u32,
    /// `<app>/<output file name>` → content hash.
    hashes: HashMap<String, String>,
    /// App name → the locked source its outputs were built from.
    sources: HashMap<String, String>,
}

impl Sidecar for NativeOutputDigests {
    const FILENAME: &'static str = NATIVE_OUTPUTS_FILENAME;
    const LABEL: &'static str = "native-outputs digests";
    const VERSION: u32 = NATIVE_OUTPUTS_VERSION;
    const MISS_EFFECT: &'static str = "checking each native beam's structure instead";
    fn version(&self) -> u32 {
        self.version
    }
    fn entry_count(&self) -> usize {
        self.hashes.len()
    }
    /// The keys are names, not paths: nothing to re-spell.
    fn rekey(&mut self, _f: &dyn Fn(&str) -> Option<String>) {}
}

/// One rebar3 app whose outputs a native build reuses (BT-5730).
#[derive(Debug, Clone)]
pub(crate) struct NativeApp {
    /// The app's directory under rebar3's lib dir (`<lib>/<app>`); its
    /// outputs are the files in `ebin/`.
    pub(crate) dir: Utf8PathBuf,
    /// The locked source it was fetched from (empty when unlocked). When it
    /// changes, the checkout was replaced, so the recorded digests no longer
    /// describe it.
    pub(crate) source: String,
}

impl NativeApp {
    /// The app's name: its directory's name under rebar3's lib dir.
    fn name(&self) -> &str {
        self.dir.file_name().unwrap_or_default()
    }

    /// The sidecar key for `output`, one of this app's outputs.
    fn output_key(&self, output: &Utf8Path) -> String {
        format!("{}/{}", self.name(), output.file_name().unwrap_or_default())
    }
}

/// Whether `path` is a plain BEAM container the structural check applies
/// to. A dependency built with `+compressed` ships gzip-wrapped beams, which
/// only their recorded digest can vouch for.
fn checkable_beam(path: &Utf8Path) -> bool {
    use std::io::Read as _;
    let mut magic = [0u8; 4];
    fs::File::open(path)
        .and_then(|mut f| f.read_exact(&mut magic))
        .map_or(true, |()| &magic == b"FOR1")
}

/// The regular files in `app`'s `ebin/`.
fn app_output_files(app: &NativeApp) -> Vec<Utf8PathBuf> {
    let mut files: Vec<Utf8PathBuf> = fs::read_dir(app.dir.join("ebin"))
        .into_iter()
        .flatten()
        .flatten()
        .filter(|entry| entry.file_type().is_ok_and(|t| t.is_file()))
        .filter_map(|entry| Utf8PathBuf::from_path_buf(entry.path()).ok())
        .collect();
    files.sort();
    files
}

/// Whether rebar3 can build `output` again from a source in `app_dir`: a
/// `.beam` from its `.erl`, an `.app` from its `.app.src`. A dependency can
/// ship prebuilt files in `ebin/` (an erlang.mk package's `.app`, say), and
/// removing one of those would lose it for good.
fn rebuildable(app_dir: &Utf8Path, output: &Utf8Path) -> bool {
    let wanted = match (output.file_stem(), output.extension()) {
        (Some(stem), Some("beam")) => format!("{stem}.erl"),
        (Some(stem), Some("app")) => format!("{stem}.app.src"),
        _ => return false,
    };
    find_file(app_dir, &wanted, 6)
}

/// Whether a file named `name` is under `dir`, skipping `ebin`, hidden
/// directories and anything deeper than `depth`.
fn find_file(dir: &Utf8Path, name: &str, depth: usize) -> bool {
    let Ok(entries) = fs::read_dir(dir) else {
        return false;
    };
    entries.flatten().any(|entry| {
        let file_name = entry.file_name();
        let file_name = file_name.to_string_lossy();
        match entry.file_type() {
            Ok(t) if t.is_file() => file_name == name,
            Ok(t) if t.is_dir() && depth > 0 => {
                file_name != "ebin"
                    && !file_name.starts_with('.')
                    && Utf8PathBuf::from_path_buf(entry.path())
                        .is_ok_and(|sub| find_file(&sub, name, depth - 1))
            }
            _ => false,
        }
    })
}

/// BT-5730: before rebar3 runs, remove each output of `apps` that is no
/// longer what the last successful native build left there, so rebar3 builds
/// it again rather than reusing it (rebar3 rebuilds a missing target, but
/// trusts any target newer than its source).
///
/// A file with a recorded digest is checked against it. A file with none (no
/// sidecar yet, one written by an older version, or an app whose locked
/// source changed since, so its checkout was replaced) gets one verification
/// pass: a `.beam` that is not a well-formed BEAM file fails it. Only an
/// output rebar3 can rebuild is removed; a damaged prebuilt one is reported.
/// Returns the files removed.
///
/// # Errors
///
/// Fails if a damaged output cannot be removed: rebar3 would then reuse it.
pub(crate) fn discard_changed_native_outputs(
    sidecar_dir: &Utf8Path,
    apps: &[NativeApp],
) -> Result<Vec<Utf8PathBuf>> {
    let recorded = load_sidecar::<NativeOutputDigests>(sidecar_dir).unwrap_or_default();
    let mut removed = Vec::new();
    for app in apps {
        let same_source = recorded.sources.get(app.name()) == Some(&app.source);
        for path in app_output_files(app) {
            let intact = match recorded
                .hashes
                .get(&app.output_key(&path))
                .filter(|_| same_source)
            {
                Some(hash) => content_hash_of(&path).as_ref() == Some(hash),
                None => {
                    path.extension() != Some("beam")
                        || !checkable_beam(&path)
                        || beam_file_is_well_formed(&path)
                }
            };
            if intact {
                continue;
            }
            if !rebuildable(&app.dir, &path) {
                warn!(file = %path, "Native build output changed and has no source to rebuild it from");
                errln!(
                    "warning: '{path}' changed since it was built and cannot be rebuilt; \
                     delete '{}' to fetch it again",
                    app.dir
                );
                continue;
            }
            warn!(file = %path, "Native build output changed since it was built; rebuilding it");
            errln!("Rebuilding '{path}': it changed since it was built");
            fs::remove_file(&path)
                .into_diagnostic()
                .wrap_err_with(|| {
                    format!("Cannot remove the damaged build output '{path}' so it can be rebuilt")
                })
                .map_err(|e| {
                    crate::diagnostic::with_help(e, format!("delete '{}' and build again", app.dir))
                })?;
            removed.push(path);
        }
    }
    Ok(removed)
}

/// BT-5730: record the digest of every output of `apps`, and the source each
/// was built from. Call right after a successful native build, when each
/// output is what that build left.
pub(crate) fn record_native_outputs(sidecar_dir: &Utf8Path, apps: &[NativeApp]) {
    let hashes = apps
        .iter()
        .flat_map(|app| {
            app_output_files(app)
                .into_iter()
                .filter_map(|path| content_hash_of(&path).map(|hash| (app.output_key(&path), hash)))
        })
        .collect();
    let sources = apps
        .iter()
        .map(|app| (app.name().to_string(), app.source.clone()))
        .collect();
    save_sidecar(
        sidecar_dir,
        NativeOutputDigests {
            version: NATIVE_OUTPUTS_VERSION,
            hashes,
            sources,
        },
    );
}

/// Name of the sidecar recording what each beam that `erlc` compiled from a
/// `native/` source was built from (BT-6808). It lies next to the `ebin` it
/// describes.
const NATIVE_BEAMS_FILENAME: &str = ".beamtalk-native-beams.json";

/// Format version for the native-beams sidecar. Bump when the layout or the
/// meaning of `inputs` changes.
const NATIVE_BEAMS_VERSION: u32 = 1;

/// What one native beam was built from (BT-6808).
#[derive(Debug, Serialize, Deserialize)]
pub(crate) struct NativeBeamRecord {
    /// The source and every file it includes.
    pub(crate) files: Vec<String>,
    /// Digest of the contents of `files` and of the compiler's options.
    pub(crate) inputs: String,
    /// Content hash of the beam.
    pub(crate) output: String,
}

/// Module name to what its beam was built from.
pub(crate) type NativeBeamRecords = HashMap<String, NativeBeamRecord>;

#[derive(Debug, Default, Serialize, Deserialize)]
struct NativeBeams {
    version: u32,
    modules: NativeBeamRecords,
}

impl Sidecar for NativeBeams {
    const FILENAME: &'static str = NATIVE_BEAMS_FILENAME;
    const LABEL: &'static str = "native-beams record";
    const VERSION: u32 = NATIVE_BEAMS_VERSION;
    const MISS_EFFECT: &'static str = "compiling every native module";
    fn version(&self) -> u32 {
        self.version
    }
    fn entry_count(&self) -> usize {
        self.modules.len()
    }
    /// The keys are module names, not paths: nothing to re-spell.
    fn rekey(&mut self, _f: &dyn Fn(&str) -> Option<String>) {}
}

/// The record of the native beams next to `sidecar_dir`; empty on any miss, which
/// compiles every module again.
pub(crate) fn load_native_beam_records(sidecar_dir: &Utf8Path) -> NativeBeamRecords {
    load_sidecar::<NativeBeams>(sidecar_dir)
        .unwrap_or_default()
        .modules
}

/// Save the record. Call only after the beams it describes are in place.
pub(crate) fn save_native_beam_records(sidecar_dir: &Utf8Path, modules: NativeBeamRecords) {
    save_sidecar(
        sidecar_dir,
        NativeBeams {
            version: NATIVE_BEAMS_VERSION,
            modules,
        },
    );
}

/// Forget the record, so the next build compiles every native module again
/// (`--force`, or another toolchain). The beams stay until then.
pub(crate) fn discard_native_beam_records(sidecar_dir: &Utf8Path) {
    let path = sidecar_dir.join(NATIVE_BEAMS_FILENAME);
    match fs::remove_file(&path) {
        Err(e) if e.kind() != std::io::ErrorKind::NotFound => {
            warn!(error = %e, "Failed to discard the native-beams record at {path}");
        }
        _ => {}
    }
}

/// Name of the sidecar file recording, for each source file, the diagnostics
/// produced the last time it was actually compiled.
const DIAGNOSTICS_CACHE_FILENAME: &str = ".beamtalk-diagnostics-cache.json";

/// Format version for the diagnostics sidecar. Bump when the layout changes
/// (2: entries record the compiler that produced them, BT-5788). A compiler
/// change that changes diagnostics needs no bump: `compiler` covers it.
const DIAGNOSTICS_CACHE_VERSION: u32 = 2;

/// On-disk representation of the diagnostics sidecar.
#[derive(Debug, Default, Serialize, Deserialize)]
struct DiagnosticsCache {
    /// Format version — if this doesn't match `DIAGNOSTICS_CACHE_VERSION` the
    /// cache is discarded silently (every unchanged file then has no cache
    /// entry, which `build.rs`'s incremental-skip path treats as a signal to
    /// recompile it this build — see `load_diagnostics_cache`'s doc).
    version: u32,
    /// The compiler that produced the diagnostics
    /// ([`build_stamp::compiler_identity`](crate::commands::build_stamp::compiler_identity)).
    /// A cache another compiler wrote is a miss (BT-5788): its diagnostics
    /// can predate a lexer, parser or checker change. Every build already
    /// recompiles everything on a provenance miss (BT-5794 gave manifest-less
    /// builds a stamp too); this check stays as a backstop that guards the
    /// sidecar file itself, e.g. one copied in from another build tree.
    /// Defaulted so a version-1 sidecar, which has no such field, reaches the
    /// quiet version check instead of the corrupt-file warning.
    #[serde(default)]
    compiler: String,
    /// Source path (as string) → the diagnostics produced compiling it, as of
    /// the content hash recorded for it in the beam-hash sidecar. Kept as a
    /// separate file (rather than folded into `BeamHashCache`) so a build
    /// that only touches hashes never has to rewrite every file's
    /// diagnostics, and vice versa.
    diagnostics: HashMap<String, Vec<beamtalk_core::source_analysis::Diagnostic>>,
}

/// Load the diagnostics sidecar for `build_dir`.
///
/// Returns an empty map on any miss — no file, corrupt JSON, a version
/// mismatch, or a cache another compiler wrote. Unlike the beam-hash sidecar (where a miss means "assume
/// changed"), a missing diagnostics entry for an otherwise-unchanged file is
/// not silently treated as "no diagnostics": `build.rs`'s incremental-skip
/// path looks the file up in this map, and on a miss falls back to actually
/// recompiling that one file this build (its `.beam` is untouched — only its
/// diagnostics were unknown) rather than reporting nothing for it. So a
/// version bump, corruption, or a fresh sidecar right after upgrading to
/// this feature self-heals within the *same* build, not a later one — every
/// file's diagnostics are known by the time this build finishes, and the
/// sidecar it writes back out (rebuilt from scratch, never mutated in
/// place) reflects that.
pub(crate) fn load_diagnostics_cache(
    build_dir: &Utf8Path,
) -> HashMap<String, Vec<beamtalk_core::source_analysis::Diagnostic>> {
    let current = crate::commands::build_stamp::compiler_identity();
    match load_sidecar::<DiagnosticsCache>(build_dir) {
        Some(cache) if cache.compiler == current => cache.diagnostics,
        Some(cache) => {
            info!(
                cached = %cache.compiler,
                current = %current,
                "diagnostics cache written by another compiler — recompiling unchanged files"
            );
            HashMap::new()
        }
        None => HashMap::new(),
    }
}

/// Save the diagnostics sidecar to `build_dir`.
///
/// Call with the diagnostics for every file in this build's `file_module_pairs`
/// (both freshly compiled and unchanged-and-replayed) so a file removed from
/// the project — or one that stops producing a diagnostic — doesn't leave a
/// stale entry behind. Best-effort like [`save_beam_hash_cache`]:
/// serialization or I/O failures are logged, never fatal.
pub(crate) fn save_diagnostics_cache(
    build_dir: &Utf8Path,
    diagnostics: &HashMap<String, Vec<beamtalk_core::source_analysis::Diagnostic>>,
) {
    let cache = DiagnosticsCache {
        version: DIAGNOSTICS_CACHE_VERSION,
        compiler: crate::commands::build_stamp::compiler_identity(),
        diagnostics: diagnostics.clone(),
    };

    save_sidecar(build_dir, cache);
}

/// A file's `uses:` protocol keys
/// ([`trait_expansion::protocol_use_key`](beamtalk_core::semantic_analysis::trait_expansion::protocol_use_key):
/// `pkg@Name` for a qualified use, the bare name otherwise) from its
/// freshly-parsed AST (ADR 0127 §10a; BT-3591). Used for every file Pass 1
/// scans — a fresh (cache-hit) file's uses instead come straight from its
/// persisted `CacheEntry.protocol_uses`, never re-derived.
pub(crate) fn protocol_uses_of(module: &beamtalk_core::ast::Module) -> Vec<EcoString> {
    module
        .classes
        .iter()
        .flat_map(|c| {
            c.uses
                .iter()
                .map(beamtalk_core::semantic_analysis::trait_expansion::protocol_use_key)
        })
        .collect()
}

/// Perform an incremental Pass 1 scan.
///
/// Loads the existing cache (if any), determines which files are stale,
/// re-scans only those, and merges the results. Returns the merged indexes
/// and the set of files that were actually re-scanned.
///
/// Every file — a cache-fresh one through its cached [`FileIndex`], a stale one
/// through a fresh scan — is folded into the package-wide indexes in the order
/// of `source_files`, exactly as a clean scan folds them
/// ([`Pass1Index::add_file`]). A class declared in several files therefore
/// resolves to the same declaration whatever the cache state, including after
/// the file that won it drops the class or is deleted (BT-3686).
///
/// When `force` is true, the cache is ignored entirely.
pub(crate) fn incremental_build_class_module_index(
    source_files: &[Utf8PathBuf],
    source_root: Option<&Utf8Path>,
    pkg_name: &str,
    build_dir: &Utf8Path,
    manifest_path: Option<&Utf8Path>,
    force: bool,
) -> Result<IncrementalPass1Result> {
    // Hash every source file's content exactly once for this Pass 1
    // pass. `partition_files` (staleness) and the updated cache entries both
    // need every file's hash; computing it once here — instead of each calling
    // `content_hash_of` independently — halves Pass 1's own content-hashing
    // work, and the result is handed back to the caller so Pass 2 doesn't hash
    // a third time. See `content_hashes_of`'s doc for why this matters.
    let source_hashes = content_hashes_of(source_files);

    let mut manifest_invalidated = false;
    let mut cache = if force {
        info!("Force build — ignoring Pass 1 cache");
        None
    } else {
        match load_cache(build_dir, manifest_path) {
            CacheLoadResult::Hit(c) => Some(c),
            CacheLoadResult::ManifestInvalidated => {
                manifest_invalidated = true;
                None
            }
            CacheLoadResult::Miss => None,
        }
    };

    // Determine which files need re-scanning
    let (stale_files, fresh_files) = match &cache {
        Some(c) => partition_files(source_files, c, &source_hashes),
        None => (source_files.to_vec(), Vec::new()),
    };
    if !force {
        if stale_files.is_empty() {
            info!(
                "Pass 1 cache hit — all {} files up-to-date",
                source_files.len()
            );
        } else {
            info!(
                stale = stale_files.len(),
                cached = fresh_files.len(),
                "Incremental Pass 1: re-scanning {} of {} files",
                stale_files.len(),
                source_files.len()
            );
        }
    }
    let fresh_files: std::collections::HashSet<&Utf8PathBuf> = fresh_files.iter().collect();

    let mut index = Pass1Index::default();
    let mut cached_asts = HashMap::new();
    // ADR 0127 §10a (BT-3591): a fresh file's `uses:` protocol names come
    // straight from its persisted cache entry — the whole point of
    // persisting `protocol_uses` in the first place is that a file skipped
    // by this build's re-scan must still report them, not just files this
    // build actually touched. See `IncrementalPass1Result.file_protocol_uses`.
    let mut file_protocol_uses: HashMap<Utf8PathBuf, Vec<EcoString>> = HashMap::new();
    let mut file_entries = HashMap::new();

    for file in source_files {
        let fresh_entry = if fresh_files.contains(file) {
            cache.as_mut().and_then(|c| c.entries.remove(file.as_str()))
        } else {
            None
        };
        if let Some(entry) = fresh_entry {
            index.add_file(&entry.index);
            file_protocol_uses.insert(file.clone(), entry.protocol_uses.clone());
            file_entries.insert(file.as_str().to_string(), entry);
            continue;
        }

        let Some(scanned) = scan_source_file(file, source_root, pkg_name)? else {
            continue;
        };
        index.add_file(&scanned.index);
        let protocol_uses = protocol_uses_of(&scanned.ast.module);
        file_protocol_uses.insert(file.clone(), protocol_uses.clone());
        if let Some(content_hash) = source_hashes.get(file.as_str()) {
            file_entries.insert(
                file.as_str().to_string(),
                CacheEntry {
                    content_hash: content_hash.clone(),
                    index: scanned.index,
                    protocol_uses,
                },
            );
        }
        cached_asts.insert(file.clone(), scanned.ast);
    }

    save_cache(build_dir, manifest_path, file_entries);

    Ok(IncrementalPass1Result {
        class_module_index: index.class_module_index,
        class_superclass_index: index.class_superclass_index,
        all_class_infos: index.all_class_infos,
        cached_asts,
        manifest_invalidated,
        source_hashes,
        file_protocol_uses,
    })
}

/// Partition source files into stale (need re-scan) and fresh (cache hit).
///
/// `hashes` is `source_files`' content hashes, keyed by path string —
/// precomputed once by the caller via [`content_hashes_of`] rather than
/// hashed again per file here.
///
/// A file is considered stale if:
/// - It has no cache entry
/// - Its content hash differs from the cached content hash
/// - Its content cannot be read (err on the side of re-scanning)
fn partition_files(
    source_files: &[Utf8PathBuf],
    cache: &Pass1Cache,
    hashes: &HashMap<String, String>,
) -> (Vec<Utf8PathBuf>, Vec<Utf8PathBuf>) {
    let mut stale = Vec::new();
    let mut fresh = Vec::new();

    for file in source_files {
        if let Some(entry) = cache.entries.get(file.as_str()) {
            match hashes.get(file.as_str()) {
                Some(hash) if *hash == entry.content_hash => fresh.push(file.clone()),
                Some(_) => {
                    debug!(file = %file, "Cache stale — content changed");
                    stale.push(file.clone());
                }
                None => {
                    debug!(file = %file, "Cannot read file content — treating as stale");
                    stale.push(file.clone());
                }
            }
        } else {
            debug!(file = %file, "No cache entry — new file");
            stale.push(file.clone());
        }
    }

    // Also check for files that were in the cache but no longer exist in source_files.
    // These represent deleted files whose classes should NOT appear in the merged result.
    // Since we only iterate source_files above, deleted files are naturally excluded from
    // both stale and fresh, so their cached data won't be merged. No extra handling needed.

    (stale, fresh)
}

/// Serde support for `Option<SystemTime>` via duration-since-epoch.
///
/// `SystemTime` does not implement `Serialize`/`Deserialize` by default,
/// so we convert to/from seconds + nanos since `UNIX_EPOCH`.
#[allow(clippy::ref_option)] // serde `with` attribute requires `&Option<T>` signature
mod system_time_serde {
    use serde::{Deserialize, Deserializer, Serialize, Serializer};
    use std::time::{Duration, SystemTime, UNIX_EPOCH};

    #[derive(Serialize, Deserialize)]
    struct Epoch {
        secs: u64,
        nanos: u32,
    }

    pub fn serialize<S: Serializer>(
        time: &Option<SystemTime>,
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        match time {
            Some(t) => {
                let dur = t.duration_since(UNIX_EPOCH).unwrap_or(Duration::ZERO);
                let epoch = Epoch {
                    secs: dur.as_secs(),
                    nanos: dur.subsec_nanos(),
                };
                Some(epoch).serialize(serializer)
            }
            None => Option::<Epoch>::None.serialize(serializer),
        }
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(
        deserializer: D,
    ) -> Result<Option<SystemTime>, D::Error> {
        let opt: Option<Epoch> = Option::deserialize(deserializer)?;
        Ok(opt.map(|e| UNIX_EPOCH + Duration::new(e.secs, e.nanos)))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::TempDir;

    /// BT-5391: a key is stored relative to the sidecar's directory, so the
    /// relative and absolute spellings of one project share it, and loading
    /// gives it back in the loader's own spelling.
    #[cfg(unix)] // the expected strings use `/`
    #[test]
    fn stored_keys_are_spelling_independent() {
        let rel_dir = Utf8Path::new("./_build/dev/ebin");
        let abs_dir = Utf8Path::new("/home/u/app/_build/dev/ebin");
        for suffix in ["", "\u{0}own", "\u{0}consulted"] {
            let rel = stored_key(rel_dir, &format!("./src/a.bt{suffix}"));
            let abs = stored_key(abs_dir, &format!("/home/u/app/src/a.bt{suffix}"));
            assert_eq!(rel, abs);
            assert_eq!(
                loaded_key(rel_dir, &abs).unwrap(),
                format!("./src/a.bt{suffix}")
            );
            assert_eq!(
                loaded_key(abs_dir, &rel).unwrap(),
                format!("/home/u/app/src/a.bt{suffix}")
            );
        }
        // A manifest-less single-file build: `build/` beside `a.bt`.
        let key = stored_key(Utf8Path::new("build"), "a.bt");
        assert_eq!(loaded_key(Utf8Path::new("build"), &key).unwrap(), "a.bt");
        // Keys with no shared prefix, and keys from before BT-5391, load as
        // they are.
        assert_eq!(stored_key(abs_dir, "src/a.bt"), "src/a.bt");
        let outside = stored_key(Utf8Path::new("./_build/dev/ebin"), "./../lib/a.bt");
        assert_eq!(
            outside, "./../lib/a.bt",
            "a `..` below the prefix is kept as is"
        );
        assert_eq!(loaded_key(abs_dir, "./src/a.bt").unwrap(), "./src/a.bt");
        // A key that climbs above the directory is a miss, not a wrong path.
        assert_eq!(loaded_key(Utf8Path::new("ebin"), "\u{0}../../a.bt"), None);
    }

    /// BT-5391: the diagnostics sidecar written under one spelling is read
    /// back under the other.
    #[cfg(unix)] // the expected key uses `/`
    #[test]
    fn diagnostics_cache_survives_a_respelled_project_root() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let abs_dir = root.join("_build/dev/ebin");
        fs::create_dir_all(&abs_dir).unwrap();
        fs::create_dir_all(root.join("src")).unwrap();
        let mut diagnostics = HashMap::new();
        diagnostics.insert(root.join("src/a.bt").into_string(), Vec::new());
        save_diagnostics_cache(&abs_dir, &diagnostics);

        let respelled = root.join("src/../_build/dev/ebin");
        let loaded = load_diagnostics_cache(&respelled);
        let keys: Vec<&String> = loaded.keys().collect();
        assert_eq!(keys, [&root.join("src/../src/a.bt").into_string()]);
    }

    /// A diagnostic for the stale-cache fixtures below.
    fn sample_diagnostic() -> beamtalk_core::source_analysis::Diagnostic {
        beamtalk_core::source_analysis::Diagnostic::warning(
            "stale",
            beamtalk_core::source_analysis::Span::new(0, 1),
        )
    }

    /// Writes a diagnostics sidecar as `version` / `compiler` (when `Some`)
    /// with one entry for `a.bt`, bypassing `save_diagnostics_cache`.
    fn write_raw_diagnostics_cache(build_dir: &Utf8Path, version: u32, compiler: Option<&str>) {
        let mut cache = serde_json::json!({
            "version": version,
            "diagnostics": { "a.bt": [sample_diagnostic()] },
        });
        if let Some(compiler) = compiler {
            cache["compiler"] = serde_json::Value::from(compiler);
        }
        fs::write(
            build_dir.join(DIAGNOSTICS_CACHE_FILENAME),
            serde_json::to_string(&cache).unwrap(),
        )
        .unwrap();
    }

    /// BT-5788: a sidecar from before entries recorded their compiler can
    /// hold diagnostics an older lexer produced; it is a miss.
    #[test]
    fn diagnostics_cache_from_before_compiler_identity_is_a_miss() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        write_raw_diagnostics_cache(&build_dir, 1, None);
        assert!(load_diagnostics_cache(&build_dir).is_empty());
    }

    /// BT-5788: a sidecar another compiler wrote is a miss, so a build
    /// recompiles instead of replaying its diagnostics.
    #[test]
    fn diagnostics_cache_from_another_compiler_is_a_miss() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        write_raw_diagnostics_cache(&build_dir, DIAGNOSTICS_CACHE_VERSION, Some("0.0.1 "));
        assert!(load_diagnostics_cache(&build_dir).is_empty());

        let current = crate::commands::build_stamp::compiler_identity();
        write_raw_diagnostics_cache(&build_dir, DIAGNOSTICS_CACHE_VERSION, Some(&current));
        let loaded = load_diagnostics_cache(&build_dir);
        assert_eq!(
            loaded.get("a.bt").map(Vec::len),
            Some(1),
            "own cache is a hit"
        );
    }

    #[test]
    fn test_cache_round_trip() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let mut entries = HashMap::new();
        let mut cmi = HashMap::new();
        cmi.insert("Counter".to_string(), "bt@app@counter".to_string());
        let mut csi = HashMap::new();
        csi.insert("Counter".to_string(), "Object".to_string());

        entries.insert(
            "/src/counter.bt".to_string(),
            CacheEntry {
                content_hash: "deadbeef".to_string(),
                index: FileIndex {
                    class_module_index: cmi,
                    class_superclass_index: csi,
                    ..FileIndex::default()
                },
                protocol_uses: Vec::new(),
            },
        );

        save_cache(&build_dir, None, entries);

        let loaded = load_cache(&build_dir, None);
        let CacheLoadResult::Hit(loaded) = loaded else {
            panic!("expected cache hit");
        };
        assert_eq!(loaded.version, CACHE_VERSION);
        assert_eq!(loaded.entries.len(), 1);
        assert!(loaded.entries.contains_key("/src/counter.bt"));
    }

    #[test]
    fn test_cache_version_mismatch_returns_none() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let cache = Pass1Cache {
            version: 999,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries: HashMap::new(),
        };
        let data = serde_json::to_string(&cache).unwrap();
        fs::write(build_dir.join(CACHE_FILENAME), data).unwrap();

        assert!(matches!(
            load_cache(&build_dir, None),
            CacheLoadResult::Miss
        ));
    }

    /// The entries store which constructors run in the caller, so a cache judged
    /// by another list of safe functions is not reused.
    #[test]
    fn test_cache_invalidated_when_the_constructor_rule_changes() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let rule = ClassHierarchy::in_caller_constructor_rule_key();
        assert!(rule.contains("erlang:make_ref"));
        let cache = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: rule.replace("erlang:make_ref", "ets:new"),
            manifest_mtime: None,
            entries: HashMap::new(),
        };
        let data = serde_json::to_string(&cache).unwrap();
        fs::write(build_dir.join(CACHE_FILENAME), data).unwrap();

        assert!(matches!(
            load_cache(&build_dir, None),
            CacheLoadResult::ManifestInvalidated
        ));
    }

    #[test]
    fn test_cache_invalidated_when_manifest_changes() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let manifest_path = build_dir.join("beamtalk.toml");
        fs::write(&manifest_path, "initial").unwrap();

        // Save cache with initial manifest mtime
        save_cache(&build_dir, Some(&manifest_path), HashMap::new());

        // Verify cache loads OK with same manifest
        assert!(matches!(
            load_cache(&build_dir, Some(&manifest_path)),
            CacheLoadResult::Hit(_)
        ));

        // Touch the manifest until the filesystem reports a different mtime.
        // Some filesystems have 1-second mtime granularity, so we retry.
        let original_mtime = mtime_of(&manifest_path);
        for attempt in 0..20 {
            std::thread::sleep(std::time::Duration::from_millis(100));
            fs::write(&manifest_path, format!("changed-{attempt}")).unwrap();
            if mtime_of(&manifest_path) != original_mtime {
                break;
            }
        }
        assert_ne!(
            mtime_of(&manifest_path),
            original_mtime,
            "filesystem mtime did not change after retries"
        );

        // Cache should now be invalidated due to manifest change
        assert!(matches!(
            load_cache(&build_dir, Some(&manifest_path)),
            CacheLoadResult::ManifestInvalidated
        ));
    }

    #[test]
    fn test_partition_files_detects_new_and_stale() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Create two source files
        let file_a = dir.join("a.bt");
        let file_b = dir.join("b.bt");
        let file_c = dir.join("c.bt");
        fs::write(&file_a, "a").unwrap();
        fs::write(&file_b, "b").unwrap();
        fs::write(&file_c, "c").unwrap();

        let hash_a = content_hash_of(&file_a).unwrap();
        let hash_b = content_hash_of(&file_b).unwrap();

        // Build a cache with a and b (but not c)
        let mut entries = HashMap::new();
        entries.insert(
            file_a.as_str().to_string(),
            CacheEntry {
                content_hash: hash_a,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );
        entries.insert(
            file_b.as_str().to_string(),
            CacheEntry {
                content_hash: hash_b,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );

        let cache = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries,
        };

        // file_a: fresh, file_b: fresh, file_c: new (stale)
        let source_files = vec![file_a.clone(), file_b.clone(), file_c.clone()];
        let hashes = content_hashes_of(&source_files);
        let (stale, fresh) = partition_files(&source_files, &cache, &hashes);
        assert_eq!(fresh, vec![file_a, file_b]);
        assert_eq!(stale, vec![file_c]);
    }

    /// A file whose content changed but whose mtime was backdated
    /// (or preserved) by the writing tool must still be detected as stale —
    /// staleness comes from the content hash, never from mtime.
    #[test]
    fn test_partition_files_stale_on_content_change_with_backdated_mtime() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("a.bt");

        fs::write(&file, "counter := [0].").unwrap();
        let old_hash = content_hash_of(&file).unwrap();
        let old_mtime = mtime_of(&file).unwrap();

        let mut entries = HashMap::new();
        entries.insert(
            file.as_str().to_string(),
            CacheEntry {
                content_hash: old_hash,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );
        let cache = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries,
        };

        // Change the content, then force the mtime back to what it was
        // before — simulating a tool that preserves or backdates mtime on
        // write (or a same-second write on a coarse-grained filesystem).
        fs::write(&file, "counter := [1].").unwrap();
        fs::OpenOptions::new()
            .write(true)
            .open(&file)
            .unwrap()
            .set_modified(old_mtime)
            .unwrap();
        assert_eq!(
            mtime_of(&file),
            Some(old_mtime),
            "mtime must be back to its old value for this test to be meaningful"
        );

        let hashes = content_hashes_of(std::slice::from_ref(&file));
        let (stale, fresh) = partition_files(std::slice::from_ref(&file), &cache, &hashes);
        assert_eq!(
            stale,
            vec![file],
            "content changed under an unchanged mtime must still be detected as stale"
        );
        assert!(fresh.is_empty());
    }

    /// Rewriting identical content (e.g. a `touch`, or a build tool
    /// that always rewrites its output) bumps mtime but must not be treated
    /// as stale — only a content change should trigger re-scanning.
    #[test]
    fn test_partition_files_fresh_on_touch_without_content_change() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("a.bt");

        fs::write(&file, "counter := [0].").unwrap();
        let hash = content_hash_of(&file).unwrap();

        let mut entries = HashMap::new();
        entries.insert(
            file.as_str().to_string(),
            CacheEntry {
                content_hash: hash,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );
        let cache = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries,
        };

        // Rewrite the exact same content — this changes mtime but not bytes.
        std::thread::sleep(std::time::Duration::from_millis(10));
        fs::write(&file, "counter := [0].").unwrap();

        let hashes = content_hashes_of(std::slice::from_ref(&file));
        let (stale, fresh) = partition_files(std::slice::from_ref(&file), &cache, &hashes);
        assert_eq!(
            fresh,
            vec![file],
            "touch-without-change must not be treated as stale"
        );
        assert!(stale.is_empty());
    }

    /// Acceptance criterion: build with content A, then simulate a
    /// `git checkout` that restores older content B under a *newer* mtime
    /// (git always sets mtime to the checkout time, regardless of the
    /// content's age) — the cache must still detect the content change and
    /// mark the file stale. A subsequent touch-without-change (mtime bump,
    /// same content) must not cause another rebuild.
    #[test]
    fn test_partition_files_branch_switch_scenario() {
        let temp = TempDir::new().unwrap();
        let dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let file = dir.join("a.bt");

        // "main" branch content, built once.
        fs::write(&file, "counter := [0].").unwrap();
        let hash_main = content_hash_of(&file).unwrap();
        let mut entries = HashMap::new();
        entries.insert(
            file.as_str().to_string(),
            CacheEntry {
                content_hash: hash_main,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );
        let cache = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries,
        };

        // `git checkout old-branch`: older (different) content, fresh mtime.
        std::thread::sleep(std::time::Duration::from_millis(10));
        fs::write(&file, "counter := [-1]. \"older branch content\"").unwrap();

        let hashes = content_hashes_of(std::slice::from_ref(&file));
        let (stale, fresh) = partition_files(std::slice::from_ref(&file), &cache, &hashes);
        assert_eq!(
            stale,
            vec![file.clone()],
            "checked-out content differs from the cached hash — must rebuild"
        );
        assert!(fresh.is_empty());

        // Re-cache as if the rebuild happened, then touch without changing
        // content (e.g. a second `git checkout` back to the same content, or
        // an editor save-without-edit).
        let hash_old_branch = content_hash_of(&file).unwrap();
        let mut entries2 = HashMap::new();
        entries2.insert(
            file.as_str().to_string(),
            CacheEntry {
                content_hash: hash_old_branch,
                index: FileIndex::default(),
                protocol_uses: Vec::new(),
            },
        );
        let cache2 = Pass1Cache {
            version: CACHE_VERSION,
            constructor_rule: ClassHierarchy::in_caller_constructor_rule_key(),
            manifest_mtime: None,
            entries: entries2,
        };

        std::thread::sleep(std::time::Duration::from_millis(10));
        fs::write(&file, "counter := [-1]. \"older branch content\"").unwrap();

        let hashes2 = content_hashes_of(std::slice::from_ref(&file));
        let (stale2, fresh2) = partition_files(std::slice::from_ref(&file), &cache2, &hashes2);
        assert_eq!(
            fresh2,
            vec![file],
            "touch-without-change after the rebuild must not recompile"
        );
        assert!(stale2.is_empty());
    }

    #[test]
    fn test_no_cache_file_returns_miss() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        assert!(matches!(
            load_cache(&build_dir, None),
            CacheLoadResult::Miss
        ));
    }

    #[test]
    fn test_discard_pass1_cache_removes_file() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Write a cache, then discard it.
        save_cache(&build_dir, None, HashMap::new());
        assert!(build_dir.join(CACHE_FILENAME).exists());

        discard_pass1_cache(&build_dir);
        assert!(!build_dir.join(CACHE_FILENAME).exists());

        // Discarding a missing cache is a no-op, not an error.
        discard_pass1_cache(&build_dir);
    }

    #[test]
    fn test_corrupt_cache_file_returns_miss() {
        let temp = TempDir::new().unwrap();
        let build_dir = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        fs::write(build_dir.join(CACHE_FILENAME), "not valid json!!!").unwrap();

        assert!(matches!(
            load_cache(&build_dir, None),
            CacheLoadResult::Miss
        ));
    }
}

#[cfg(test)]
mod incremental_cache_round_trip_tests {
    use super::*;
    use tempfile::TempDir;

    /// A class and the content hashes of its file must survive the Pass 1
    /// cache round-trip — the first build scans and saves them; a second
    /// build with unchanged files restores them from the cache alone, and a
    /// deleted file's cached class must disappear.
    #[test]
    fn classes_and_hashes_survive_incremental_cache_round_trip() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src = root.join("src");
        std::fs::create_dir_all(&src).unwrap();
        let build_dir = root.join("build");
        std::fs::create_dir_all(&build_dir).unwrap();

        let first_file = src.join("widget.bt");
        std::fs::write(&first_file, "Object subclass: Widget\n  m => 1\n").unwrap();
        let plain_file = src.join("plain.bt");
        std::fs::write(&plain_file, "Object subclass: Plain\n  m => 1\n").unwrap();

        let source_files = vec![first_file.clone(), plain_file.clone()];

        // First build: cache miss, everything scanned.
        let first = incremental_build_class_module_index(
            &source_files,
            Some(&src),
            "pkg",
            &build_dir,
            None,
            false,
        )
        .unwrap();
        assert!(first.class_module_index.contains_key("Widget"));
        // Pass 1 hands back every scanned file's content hash so
        // Pass 2 (`detect_changes`) can reuse it instead of re-hashing.
        assert_eq!(
            first.source_hashes.len(),
            2,
            "source_hashes covers every source file, not just stale ones"
        );
        assert_eq!(
            first.source_hashes.get(first_file.as_str()),
            content_hash_of(&first_file).as_ref(),
            "returned hash must match the file's actual content hash"
        );

        // Second build: all files fresh — classes must come from the cache.
        let second = incremental_build_class_module_index(
            &source_files,
            Some(&src),
            "pkg",
            &build_dir,
            None,
            false,
        )
        .unwrap();
        assert!(
            second.class_module_index.contains_key("Widget"),
            "class restored from cache on a fully-fresh build"
        );
        // Even on an all-fresh (cache-hit) build, every file is
        // still hashed once so `source_hashes` stays complete for Pass 2 —
        // the fresh/stale split only affects re-scanning, not hashing.
        assert_eq!(
            second.source_hashes.len(),
            2,
            "source_hashes stays complete on an all-fresh build"
        );

        // Third build: the defining file is deleted — its cached class must
        // not linger.
        std::fs::remove_file(&first_file).unwrap();
        let remaining = vec![plain_file];
        let third = incremental_build_class_module_index(
            &remaining,
            Some(&src),
            "pkg",
            &build_dir,
            None,
            false,
        )
        .unwrap();
        assert!(
            !third.class_module_index.contains_key("Widget"),
            "deleted file's cached class must disappear"
        );
    }

    // --- native outputs (BT-5730) ---

    /// A rebar3 lib dir with one app `foo`: `src/foo.erl`, `src/foo.app.src`,
    /// and their outputs in `ebin/`.
    fn native_lib(temp: &TempDir) -> (Utf8PathBuf, Vec<NativeApp>, Utf8PathBuf, Utf8PathBuf) {
        let native = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let dir = native.join("default/lib/foo");
        fs::create_dir_all(dir.join("ebin")).unwrap();
        fs::create_dir_all(dir.join("src")).unwrap();
        fs::write(dir.join("src/foo.erl"), "-module(foo).\n").unwrap();
        fs::write(dir.join("src/foo.app.src"), "{application, foo, []}.\n").unwrap();
        let beam = dir.join("ebin/foo.beam");
        let app = dir.join("ebin/foo.app");
        fs::write(&beam, crate::commands::util::tests::minimal_beam()).unwrap();
        fs::write(&app, "{application, foo, []}.\n").unwrap();
        let apps = vec![NativeApp {
            dir,
            source: "git v1".to_string(),
        }];
        (native, apps, beam, app)
    }

    fn other_beam() -> Vec<u8> {
        let mut other = crate::commands::util::tests::minimal_beam();
        let last = other.len() - 1;
        other[last] = 1;
        other
    }

    #[test]
    fn changed_native_outputs_are_removed_so_rebar3_rebuilds_them() {
        let temp = TempDir::new().unwrap();
        let (native, apps, beam, app) = native_lib(&temp);
        record_native_outputs(&native, &apps);
        assert!(
            discard_changed_native_outputs(&native, &apps)
                .unwrap()
                .is_empty()
        );

        // A well-formed but different beam, and a changed .app.
        fs::write(&beam, other_beam()).unwrap();
        fs::write(&app, "{application, foo, [garbage").unwrap();
        let mut removed: Vec<_> = discard_changed_native_outputs(&native, &apps)
            .unwrap()
            .iter()
            .map(|p| p.file_name().unwrap().to_string())
            .collect();
        removed.sort();
        assert_eq!(removed, vec!["foo.app", "foo.beam"]);
        assert!(!beam.exists() && !app.exists());
    }

    /// With no record (the first build after upgrading), each beam gets one
    /// structural check: a truncated one with an intact header is removed.
    #[test]
    fn unrecorded_native_beams_get_one_verification_pass() {
        let temp = TempDir::new().unwrap();
        let (native, apps, beam, app) = native_lib(&temp);
        assert!(
            discard_changed_native_outputs(&native, &apps)
                .unwrap()
                .is_empty()
        );

        let whole = fs::read(&beam).unwrap();
        fs::write(&beam, &whole[..whole.len() - 4]).unwrap();
        let removed = discard_changed_native_outputs(&native, &apps).unwrap();
        assert_eq!(removed.len(), 1);
        assert_eq!(removed[0].file_name(), Some("foo.beam"));
        assert!(app.exists(), "an unrecorded .app is left to rebar3");
    }

    /// A gzip-compressed beam (`+compressed`) is not a plain container: with
    /// no record it is left to its digest, not failed by the structural check.
    #[test]
    fn an_unrecorded_compressed_beam_is_not_removed() {
        let temp = TempDir::new().unwrap();
        let (native, apps, beam, _app) = native_lib(&temp);
        fs::write(&beam, [0x1f, 0x8b, 0x08, 0x00, 0x00]).unwrap();
        assert!(
            discard_changed_native_outputs(&native, &apps)
                .unwrap()
                .is_empty()
        );
        assert!(beam.exists());
    }

    /// A dependency moved to another version replaces its checkout: its new
    /// files are not damage, so the old digests are not applied to them.
    #[test]
    fn an_upgraded_dependency_is_not_treated_as_damaged() {
        let temp = TempDir::new().unwrap();
        let (native, mut apps, beam, app) = native_lib(&temp);
        record_native_outputs(&native, &apps);

        apps[0].source = "git v2".to_string();
        fs::write(&beam, other_beam()).unwrap();
        fs::write(&app, "{application, foo, [{vsn, \"2\"}]}.\n").unwrap();
        assert!(
            discard_changed_native_outputs(&native, &apps)
                .unwrap()
                .is_empty()
        );
        assert!(beam.exists() && app.exists());
    }

    /// A prebuilt output with no source to rebuild it from (an erlang.mk
    /// package's shipped `.app`) is reported, never removed.
    #[test]
    fn a_damaged_prebuilt_output_is_not_removed() {
        let temp = TempDir::new().unwrap();
        let (native, apps, _beam, app) = native_lib(&temp);
        fs::remove_file(apps[0].dir.join("src/foo.app.src")).unwrap();
        record_native_outputs(&native, &apps);

        fs::write(&app, "{application, foo, [garbage").unwrap();
        assert!(
            discard_changed_native_outputs(&native, &apps)
                .unwrap()
                .is_empty()
        );
        assert!(app.exists());
    }

    /// An output that cannot be removed fails the build: rebar3 would reuse
    /// it, and this build would then record it as good.
    #[cfg(unix)]
    #[test]
    fn a_damaged_output_that_cannot_be_removed_fails_the_build() {
        use std::os::unix::fs::PermissionsExt as _;
        let temp = TempDir::new().unwrap();
        let (native, apps, beam, _app) = native_lib(&temp);
        record_native_outputs(&native, &apps);
        fs::write(&beam, other_beam()).unwrap();
        let ebin = beam.parent().unwrap();
        fs::set_permissions(ebin, fs::Permissions::from_mode(0o555)).unwrap();
        if fs::File::create(ebin.join("probe")).is_ok() {
            // Running as root: the directory mode does not stop the removal.
            fs::set_permissions(ebin, fs::Permissions::from_mode(0o755)).unwrap();
            return;
        }
        let result = discard_changed_native_outputs(&native, &apps);
        fs::set_permissions(ebin, fs::Permissions::from_mode(0o755)).unwrap();
        let err = result.unwrap_err();
        assert!(format!("{err:?}").contains("foo.beam"), "{err:?}");
    }
}
