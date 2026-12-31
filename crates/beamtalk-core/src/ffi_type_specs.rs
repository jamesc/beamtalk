// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Beamtalk runtime discovery and Erlang FFI type-spec extraction.
//!
//! **DDD Context:** Compilation — Runtime Discovery & Native Type Extraction
//!
//! Locates the compiled `beamtalk_runtime` OTP release (dev checkout or
//! installed layout) and, from it, extracts `-spec` attributes from OTP and
//! dependency `.beam` files into a [`NativeTypeRegistry`](crate::semantic_analysis::type_checker::NativeTypeRegistry)
//! via a `beamtalk_build_worker` BEAM node (ADR 0075).
//!
//! This lives in `beamtalk-core` — not `beamtalk-cli` — specifically
//! so `beamtalk-lsp` can call the same single source of truth `beamtalk
//! build`/`beamtalk lint` (via `beamtalk-cli`) and the MCP `lint`/
//! `diagnostic_summary` tools (via `beamtalk-cli`'s
//! `native_type_specs` module, now a thin wrapper around this one) already
//! share, without a `beamtalk-lsp -> beamtalk-cli` dependency (forbidden —
//! see `docs/development/architecture-principles.md`, and the identical
//! rationale for `beamtalk.toml` `[diagnostics]` table parsing living here,
//! ADR 0100 Rule 3).
//!
//! [`extract_type_specs`] is deliberately layout-agnostic — it takes an
//! explicit cache directory and dependency ebin directories rather than a
//! `beamtalk-cli`-specific `BuildLayout`. Callers use
//! [`collect_project_dependency_ebin_dirs`] to resolve those directories from
//! a project root; `beamtalk-cli` additionally wraps this via `BuildLayout`.

use crate::build_layout::BuildLayout;
use crate::build_worker_protocol::{self, RuntimeMismatch};
use crate::semantic_analysis::type_checker::{
    NativeTypeRegistry, is_specs_line, is_specs_result_error, is_specs_result_ok, parse_specs_line,
};
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result, miette};
use serde::{Deserialize, Serialize};
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::thread;
use std::time::SystemTime;
use tracing::{debug, info, instrument, warn};

/// OTP kernel logger configuration that redirects the default handler to stderr.
///
/// Used as `-kernel logger <this>` VM arg across REPL, workspace, and compilation
/// nodes. Ensures early boot OTP logger events go to stderr instead of
/// stdout, preventing them from being lost (detached nodes) or mixed into protocol
/// output (REPL/compilation nodes).
pub const KERNEL_LOGGER_STDERR: &str =
    "[{handler, default, logger_std_h, #{config => #{type => standard_error}}}]";

/// Whether the runtime was found in a development checkout or an installed layout.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RuntimeLayout {
    /// Development: `runtime/_build/default/lib/<app>/ebin/`
    Dev,
    /// Installed: `PREFIX/lib/beamtalk/lib/<app>/ebin/`
    Installed,
}

/// Directories that must be on the BEAM code path (`-pa`) for the REPL to work.
#[derive(Debug, Clone)]
pub struct BeamPaths {
    /// Path to the `beamtalk_runtime` application's `ebin/` directory.
    pub runtime_ebin: PathBuf,
    /// Path to the `beamtalk_workspace` application's `ebin/` directory.
    pub workspace_ebin: PathBuf,
    /// Path to the `beamtalk_compiler` application's `ebin/` directory.
    pub compiler_ebin: PathBuf,
    /// Path to the `beamtalk_stdlib` application's `ebin/` directory.
    /// In Dev layout this is `apps/beamtalk_stdlib/ebin/` (Beamtalk-compiled class beams).
    pub stdlib_ebin: PathBuf,
    /// Path to the rebar3-compiled Erlang modules for `beamtalk_stdlib`.
    /// In Dev layout this is `_build/default/lib/beamtalk_stdlib/ebin/`
    /// (contains `beamtalk_json.beam`, `beamtalk_regex.beam`, etc.).
    /// In Installed layout this equals `stdlib_ebin`.
    pub stdlib_erlang_ebin: PathBuf,
    /// Path to the `cowboy` HTTP server's `ebin/` directory (ADR 0020).
    pub cowboy_ebin: PathBuf,
    /// Path to the `cowlib` library's `ebin/` directory (cowboy dependency).
    pub cowlib_ebin: PathBuf,
    /// Path to the `ranch` acceptor pool's `ebin/` directory (cowboy dependency).
    pub ranch_ebin: PathBuf,
    /// Path to the `telemetry` event bus's `ebin/` directory (ADR 0069).
    pub telemetry_ebin: PathBuf,
    /// Path to the `telemetry_poller` periodic VM stats `ebin/` directory (ADR 0069).
    pub telemetry_poller_ebin: PathBuf,
}

/// Compute the standard `-pa` directories from a runtime root.
///
/// For development layout (`runtime/` dir), paths are under `_build/default/lib/`.
/// For installed layout (`PREFIX/lib/beamtalk/`), paths are under `lib/`.
pub fn beam_paths(runtime_dir: &Path) -> BeamPaths {
    beam_paths_for_layout(runtime_dir, RuntimeLayout::Dev)
}

/// Compute `-pa` directories for a specific layout.
pub fn beam_paths_for_layout(runtime_dir: &Path, layout: RuntimeLayout) -> BeamPaths {
    match layout {
        RuntimeLayout::Dev => {
            let build_lib_dir = runtime_dir.join("_build/default/lib");
            BeamPaths {
                runtime_ebin: build_lib_dir.join("beamtalk_runtime/ebin"),
                workspace_ebin: build_lib_dir.join("beamtalk_workspace/ebin"),
                compiler_ebin: build_lib_dir.join("beamtalk_compiler/ebin"),
                cowboy_ebin: build_lib_dir.join("cowboy/ebin"),
                cowlib_ebin: build_lib_dir.join("cowlib/ebin"),
                ranch_ebin: build_lib_dir.join("ranch/ebin"),
                telemetry_ebin: build_lib_dir.join("telemetry/ebin"),
                telemetry_poller_ebin: build_lib_dir.join("telemetry_poller/ebin"),
                // Stdlib class beams are produced by `beamtalk build-stdlib` under apps/, not _build/
                stdlib_ebin: runtime_dir.join("apps/beamtalk_stdlib/ebin"),
                // Stdlib Erlang module beams are rebar3-compiled to _build/
                stdlib_erlang_ebin: build_lib_dir.join("beamtalk_stdlib/ebin"),
            }
        }
        RuntimeLayout::Installed => {
            let lib_dir = runtime_dir.join("lib");
            BeamPaths {
                runtime_ebin: lib_dir.join("beamtalk_runtime/ebin"),
                workspace_ebin: lib_dir.join("beamtalk_workspace/ebin"),
                compiler_ebin: lib_dir.join("beamtalk_compiler/ebin"),
                cowboy_ebin: lib_dir.join("cowboy/ebin"),
                cowlib_ebin: lib_dir.join("cowlib/ebin"),
                ranch_ebin: lib_dir.join("ranch/ebin"),
                telemetry_ebin: lib_dir.join("telemetry/ebin"),
                telemetry_poller_ebin: lib_dir.join("telemetry_poller/ebin"),
                stdlib_ebin: lib_dir.join("beamtalk_stdlib/ebin"),
                // In installed layout, Erlang modules and class beams are in the same dir
                stdlib_erlang_ebin: lib_dir.join("beamtalk_stdlib/ebin"),
            }
        }
    }
}
// ── Runtime Discovery ──────────────────────────────────────────────

/// Find the runtime directory by checking multiple locations.
///
/// Delegates to [`find_runtime_dir_with_layout`]; see that function for
/// layout detection and resolution order.
///
/// # Errors
///
/// Returns an error if no valid runtime directory is found, or if
/// `BEAMTALK_RUNTIME_DIR` is set but doesn't contain a valid runtime.
pub fn find_runtime_dir() -> Result<PathBuf> {
    let (path, _layout) = find_runtime_dir_with_layout()?;
    Ok(path)
}

/// Like [`find_runtime_dir`] but also returns the detected [`RuntimeLayout`].
///
/// A command that was installed with a runtime of its own (`<prefix>/bin` beside
/// `<prefix>/lib/beamtalk`) uses that one, wherever it runs and even if the
/// prefix is a checkout's `dist/`: the runtime of a checkout may be of another
/// version, which refuses this command (BT-7352). `BEAMTALK_RUNTIME_DIR` still
/// goes first.
///
/// For an installed layout this also removes the modules an older version left
/// there ([`crate::install_modules`]), so no caller can put them on a code path.
///
/// # Errors
///
/// Returns an error if no valid runtime directory is found, if
/// `BEAMTALK_RUNTIME_DIR` is set but doesn't contain a valid runtime, or if an
/// old module that would load in place of a current one cannot be removed.
pub fn find_runtime_dir_with_layout() -> Result<(PathBuf, RuntimeLayout)> {
    // Check explicit env var first
    if let Ok(dir) = std::env::var("BEAMTALK_RUNTIME_DIR") {
        // BT-3624: absolutize a relative override too — a caller that pairs
        // this with `Command::current_dir` (e.g. `rebar3_path()`) would
        // otherwise resolve a `/`-containing program path against the wrong
        // directory once it chdirs.
        let path = crate::paths::absolutize(&PathBuf::from(dir))
            .into_diagnostic()
            .wrap_err("Failed to resolve BEAMTALK_RUNTIME_DIR")?;
        if path.join("rebar.config").exists() {
            return Ok((path, RuntimeLayout::Dev));
        }
        return Err(miette!(
            "BEAMTALK_RUNTIME_DIR is set but does not contain a valid runtime (no rebar.config)"
        ));
    }

    // The runtime this command was installed with
    if let Some(installed_root) = std::env::current_exe()
        .ok()
        .as_deref()
        .and_then(installed_runtime_of)
    {
        crate::install_modules::ensure_no_leftovers(&installed_root)?;
        return Ok((installed_root, RuntimeLayout::Installed));
    }

    // Dev-mode candidates (checked via rebar.config)
    let dev_candidates = [
        // 1. CARGO_MANIFEST_DIR (when running via cargo run)
        std::env::var("CARGO_MANIFEST_DIR")
            .ok()
            .map(|d| PathBuf::from(d).join("../../runtime")),
        // 2. Current working directory (running from repo root)
        Some(PathBuf::from("runtime")),
        // 3. Executable's grandparent (target/debug/beamtalk -> repo root)
        std::env::current_exe().ok().and_then(|exe| {
            exe.parent()
                .and_then(|p| p.parent())
                .and_then(|p| p.parent())
                .map(|p| p.join("runtime"))
        }),
    ];

    // BT-3624: absolutize every candidate before returning it. Candidate 2
    // is relative by construction ("running from repo root"); returning it
    // unresolved broke `rebar3_path()`/`compile_with_rebar3()` in
    // `beamtalk-cli`, which spawn the bundled rebar3 with
    // `Command::current_dir(<project>/_build/dev/native)` — on Unix, a
    // program path containing `/` resolves *after* the chdir, so
    // `runtime/tools/rebar3` was looked up under the wrong directory.
    // Candidates 1 and 3 are already absolute in practice, but absolutizing
    // them too is a harmless no-op (beyond lexical normalization) and keeps
    // every candidate on the same, easy-to-reason-about footing.
    for candidate in dev_candidates.into_iter().flatten() {
        let Ok(candidate) = crate::paths::absolutize(&candidate) else {
            continue;
        };
        if candidate.join("rebar.config").exists() {
            return Ok((candidate, RuntimeLayout::Dev));
        }
    }

    Err(miette!(
        "Could not find Beamtalk runtime directory.\n\
        Please run from the repository root or set BEAMTALK_RUNTIME_DIR."
    ))
}

/// The runtime that was installed with the command `exe`,
/// `{exe_dir}/../lib/beamtalk/`, if there is one: its `beamtalk_runtime` has
/// compiled modules.
#[must_use]
pub fn installed_runtime_of(exe: &Path) -> Option<PathBuf> {
    let root = crate::paths::canonicalize(exe.parent()?.join("../lib/beamtalk")).ok()?;
    has_beam_files(&root.join("lib/beamtalk_runtime/ebin")).then_some(root)
}

/// The checkout whose `dist/` (made by `just dist`) the command `exe` is in.
#[must_use]
pub fn dist_checkout(exe: &Path) -> Option<PathBuf> {
    let runtime = installed_runtime_of(exe)?;
    // <checkout>/dist/lib/beamtalk
    let prefix = runtime.ancestors().nth(2)?;
    let checkout = prefix.parent()?;
    (prefix.ends_with("dist") && checkout.join("runtime/rebar.config").exists())
        .then(|| checkout.to_path_buf())
}

/// Check whether a directory contains compiled `.beam` files.
pub fn has_beam_files(dir: &Path) -> bool {
    dir.is_dir()
        && std::fs::read_dir(dir).is_ok_and(|entries| {
            entries
                .flatten()
                .any(|e| e.path().extension().is_some_and(|ext| ext == "beam"))
        })
}
// ---------------------------------------------------------------------------
// Type cache: persists spec extraction results per Erlang module (ADR 0075)
// ---------------------------------------------------------------------------

/// Cache entry for a single Erlang module's spec extraction result.
///
/// Stores the raw protocol line (as emitted by `beamtalk_build_worker`) alongside
/// the `.beam` file's modification time. On subsequent builds, the cache is hit
/// when the `.beam` mtime matches — avoiding a round-trip to the BEAM node.
#[derive(Debug, Clone, Serialize, Deserialize)]
struct TypeCacheEntry {
    /// Unix timestamp (seconds since epoch) of the `.beam` file when specs were extracted.
    beam_mtime_secs: u64,
    /// Sub-second nanoseconds of the `.beam` file's modification time.
    /// Combined with `beam_mtime_secs` to avoid cache collisions on rapid rewrites.
    #[serde(default)]
    beam_mtime_nanos: u32,
    /// Absolute path to the `.beam` file at the time specs were extracted —
    /// canonicalised when possible, otherwise resolved against the build's
    /// cwd. Used by [`load_type_cache_registry`] to re-stat the file and
    /// skip the entry if the live mtime no longer matches what was cached.
    /// Persisting an absolute path means `beamtalk lint` can validate the
    /// cache regardless of which cwd it is invoked from. Empty only for
    /// legacy entries that predate this field — those are tolerated as fresh
    /// until the next build rewrites them with a path.
    #[serde(default)]
    beam_path: String,
    /// The producing compiler's Erlang→Beamtalk type-mapping stamp — a
    /// content hash of `beamtalk_spec_reader.erl` baked in at compile time
    /// via `BEAMTALK_SPEC_MAPPING_STAMP`. Compared against
    /// [`current_spec_mapping_stamp`] on read; a mismatch (including the
    /// empty default for entries that predate this field) is a cache miss, so
    /// a compiler upgrade that changes how Erlang types map to Beamtalk types
    /// invalidates stale FFI signatures instead of waiting for an unrelated
    /// `.beam` mtime or OTP-version change that may never happen.
    #[serde(default)]
    mapping_stamp: String,
    /// The raw `beamtalk-specs-module:...` protocol line (without newline).
    /// Empty string if the module had no specs or an error occurred.
    specs_line: String,
}

/// The current compiler's Erlang→Beamtalk type-mapping stamp — see
/// [`TypeCacheEntry::mapping_stamp`]. Baked in at compile time by
/// `beamtalk-cli/build.rs` via `beamtalk_build::emit_spec_mapping_stamp`, so
/// comparing it is a cheap `&str` comparison, not a per-build filesystem hash.
///
/// `pub` so the CLI binary's `commands::lint` tests (and `beamtalk-mcp`) can
/// stamp/compare fixture cache entries against the running compiler's value.
pub fn current_spec_mapping_stamp() -> &'static str {
    env!("BEAMTALK_SPEC_MAPPING_STAMP")
}

/// Manages the type-spec cache for incremental spec extraction.
///
/// Each Erlang module gets a JSON file `<module>_<pathhash>.json` containing
/// the cached protocol line and the `.beam` file's mtime. On cache hit
/// (matching mtime), the protocol line is replayed into the
/// `NativeTypeRegistry` without spawning a BEAM node.
///
/// # Tiers
///
/// The cache has two tiers:
///
/// * `local_dir` — the project-local `_build/type_cache/`. Always written, so
///   on-disk consumers ([`load_type_cache_registry`] for `beamtalk lint`, and
///   the LSP's `load_type_cache`) keep finding every module's specs unchanged.
/// * `shared_dir` — an optional shared, OTP-version-keyed tier (see
///   [`shared_otp_cache_dir`]). It survives `_build/` wipes and is reused
///   across projects and sessions, so a freshly cloned workspace does not pay
///   the cost of re-extracting hundreds of OTP modules. Only used for OTP
///   extraction; dependency extraction passes `None`.
///
/// On a `local` miss the `shared` tier is consulted; a shared hit is mirrored
/// back into the `local` tier so the on-disk consumers above see it. Writes go
/// to both tiers.
#[derive(Debug)]
struct TypeCache {
    local_dir: Utf8PathBuf,
    shared_dir: Option<Utf8PathBuf>,
}

impl TypeCache {
    /// Creates a single-tier type cache rooted at the given (project-local)
    /// directory. The directory is created lazily on first write.
    pub fn new(local_dir: Utf8PathBuf) -> Self {
        Self {
            local_dir,
            shared_dir: None,
        }
    }

    /// Creates a two-tier cache: a project-local tier plus a shared,
    /// OTP-version-keyed tier.
    pub fn with_shared(local_dir: Utf8PathBuf, shared_dir: Utf8PathBuf) -> Self {
        Self {
            local_dir,
            shared_dir: Some(shared_dir),
        }
    }

    /// Returns the cache file path for a given Erlang module name and beam path
    /// within `base`.
    ///
    /// The cache key incorporates a hash of the beam file's absolute path to
    /// prevent collisions when different projects have same-named `.beam` files
    /// (e.g., two projects both containing `my_app.beam` in the global stub cache).
    fn entry_path(base: &Utf8Path, module_name: &str, beam_path: &Utf8Path) -> Utf8PathBuf {
        use std::hash::{Hash, Hasher};
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        beam_path.as_str().hash(&mut hasher);
        let path_hash = hasher.finish();
        base.join(format!("{module_name}_{path_hash:016x}.json"))
    }

    /// Checks if the cache entry for `module_name` at `beam_path` is still valid.
    ///
    /// Returns `Some(specs_line)` if the cache is fresh (`.beam` mtime matches),
    /// or `None` if the cache is stale or missing. The local tier is checked
    /// first; on a miss the shared tier is consulted and any shared hit is
    /// mirrored back into the local tier.
    fn lookup(
        &self,
        module_name: &str,
        beam_path: &Utf8Path,
        beam_mtime_secs: u64,
        beam_mtime_nanos: u32,
    ) -> Option<String> {
        if let Some(line) = Self::read_fresh(
            &self.local_dir,
            module_name,
            beam_path,
            beam_mtime_secs,
            beam_mtime_nanos,
        ) {
            return Some(line);
        }
        if let Some(shared) = &self.shared_dir
            && let Some(line) = Self::read_fresh(
                shared,
                module_name,
                beam_path,
                beam_mtime_secs,
                beam_mtime_nanos,
            )
        {
            // Mirror into the local tier so on-disk consumers (LSP, lint)
            // find OTP specs in `_build/type_cache/` exactly as before.
            self.write_local(
                module_name,
                beam_path,
                beam_mtime_secs,
                beam_mtime_nanos,
                &line,
            );
            return Some(line);
        }
        None
    }

    /// Writes a cache entry for the given module to both tiers.
    fn store(
        &self,
        module_name: &str,
        beam_path: &Utf8Path,
        beam_mtime_secs: u64,
        beam_mtime_nanos: u32,
        specs_line: &str,
    ) {
        self.write_local(
            module_name,
            beam_path,
            beam_mtime_secs,
            beam_mtime_nanos,
            specs_line,
        );
        if let Some(shared) = &self.shared_dir {
            Self::write_entry(
                shared,
                module_name,
                beam_path,
                beam_mtime_secs,
                beam_mtime_nanos,
                specs_line,
            );
        }
    }

    /// Writes to the project's own tier, but not through a link: a project can come with
    /// one, and an editor's server reads it without a build that would refuse it.
    fn write_local(
        &self,
        module_name: &str,
        beam_path: &Utf8Path,
        beam_mtime_secs: u64,
        beam_mtime_nanos: u32,
        specs_line: &str,
    ) {
        if self.local_dir.is_symlink() {
            return;
        }
        Self::write_entry(
            &self.local_dir,
            module_name,
            beam_path,
            beam_mtime_secs,
            beam_mtime_nanos,
            specs_line,
        );
    }

    /// Reads a fresh cache entry from `base`, or `None` if missing/stale.
    ///
    /// Freshness requires both the `.beam` mtime to match *and* the entry's
    /// mapping stamp to match the running compiler's — an entry
    /// that predates this field carries the empty default stamp, which never
    /// matches a real hash, so it is a miss rather than a crash.
    fn read_fresh(
        base: &Utf8Path,
        module_name: &str,
        beam_path: &Utf8Path,
        beam_mtime_secs: u64,
        beam_mtime_nanos: u32,
    ) -> Option<String> {
        let path = Self::entry_path(base, module_name, beam_path);
        let content = std::fs::read_to_string(path.as_std_path()).ok()?;
        let entry: TypeCacheEntry = serde_json::from_str(&content).ok()?;
        if entry.beam_mtime_secs == beam_mtime_secs
            && entry.beam_mtime_nanos == beam_mtime_nanos
            && entry.mapping_stamp == current_spec_mapping_stamp()
        {
            Some(entry.specs_line)
        } else {
            None
        }
    }

    /// Writes a single cache entry into `base`, creating the directory if
    /// needed. The write is atomic (temp file + rename) so concurrent builds
    /// sharing the OTP tier never observe a half-written entry.
    fn write_entry(
        base: &Utf8Path,
        module_name: &str,
        beam_path: &Utf8Path,
        beam_mtime_secs: u64,
        beam_mtime_nanos: u32,
        specs_line: &str,
    ) {
        if let Err(e) = std::fs::create_dir_all(base.as_std_path()) {
            debug!("Failed to create type cache dir {base}: {e}");
            return;
        }
        let entry = TypeCacheEntry {
            beam_mtime_secs,
            beam_mtime_nanos,
            beam_path: absolute_beam_path(beam_path).into_string(),
            mapping_stamp: current_spec_mapping_stamp().to_string(),
            specs_line: specs_line.to_string(),
        };
        let path = Self::entry_path(base, module_name, beam_path);
        let json = match serde_json::to_string(&entry) {
            Ok(json) => json,
            Err(e) => {
                debug!("Failed to serialize type cache for {module_name}: {e}");
                return;
            }
        };
        // Atomic publish: write to a unique temp file then rename into place.
        // The temp name includes the pid so concurrent writers don't clash.
        let tmp = base.join(format!(
            "{module_name}_{:016x}.{}.tmp",
            {
                use std::hash::{Hash, Hasher};
                let mut h = std::collections::hash_map::DefaultHasher::new();
                beam_path.as_str().hash(&mut h);
                h.finish()
            },
            std::process::id()
        ));
        // Exclusive create (`create_new`): never write through a pre-created
        // file or symlink at the predictable temp name (BT-5135). A stale
        // leftover from a crashed run with a recycled pid is removed once.
        // Owner-only (BT-5185): the shared tier lives outside the project. A
        // failed write removes the half-written temp file rather than leaving
        // it in the cache directory.
        let write_exclusive = || -> std::io::Result<()> {
            use std::io::Write;
            let mut options = std::fs::OpenOptions::new();
            options.write(true).create_new(true);
            #[cfg(unix)]
            {
                use std::os::unix::fs::OpenOptionsExt as _;
                options.mode(0o600);
            }
            let mut f = options.open(tmp.as_std_path())?;
            f.write_all(json.as_bytes()).inspect_err(|_| {
                drop(f);
                let _ = std::fs::remove_file(tmp.as_std_path());
            })
        };
        let written = write_exclusive().or_else(|e| {
            if e.kind() == std::io::ErrorKind::AlreadyExists {
                let _ = std::fs::remove_file(tmp.as_std_path());
                write_exclusive()
            } else {
                Err(e)
            }
        });
        if let Err(e) = written {
            debug!("Failed to write type cache temp for {module_name}: {e}");
            return;
        }
        if let Err(e) = std::fs::rename(tmp.as_std_path(), path.as_std_path()) {
            // On Windows, rename can fail with "Access denied" if the destination
            // is open without delete-sharing (a concurrent reader). Fall back to a
            // copy so the cache update isn't silently dropped, then always clean up
            // the temp file regardless of which path succeeded.
            debug!(
                "Failed to publish type cache for {module_name} via rename: {e}; falling back to copy"
            );
            if let Err(e2) = std::fs::copy(tmp.as_std_path(), path.as_std_path()) {
                debug!("Failed to publish type cache for {module_name} via copy: {e2}");
            }
            let _ = std::fs::remove_file(tmp.as_std_path());
        }
    }
}

/// Returns the shared, OTP-version-keyed type-spec cache directory for the
/// given OTP version string, or `None` if no suitable base directory can be
/// determined.
///
/// The OTP portion of the FFI type cache (stdlib, kernel, erts, crypto, …)
/// only changes when the OTP/ERTS version changes — it is not project-specific.
/// Caching it outside `_build/` lets a freshly cloned workspace (where
/// `_build/type_cache/` does not yet exist) reuse a previous extraction instead
/// of re-reading hundreds of `.beam` files on startup.
///
/// Base directory resolution, in priority order:
/// 1. `BEAMTALK_CACHE_DIR` environment variable (explicit override, used by
///    tests and CI cache mounts).
/// 2. The platform cache directory ([`dirs::cache_dir`], which honours
///    `XDG_CACHE_HOME` on Linux).
///
/// The version string is sanitised for filesystem safety, so an OTP upgrade
/// (new version key) lands in a fresh sub-directory and never reuses
/// stale-version entries.
pub fn shared_otp_cache_dir(otp_version: &str) -> Option<Utf8PathBuf> {
    let base = std::env::var_os("BEAMTALK_CACHE_DIR")
        .map(std::path::PathBuf::from)
        .or_else(dirs::cache_dir)?;
    let base = Utf8PathBuf::from_path_buf(base).ok()?;
    let version_key: String = otp_version
        .chars()
        .map(|c| {
            if c.is_alphanumeric() || c == '.' || c == '-' || c == '_' {
                c
            } else {
                '-'
            }
        })
        .collect();
    if version_key.is_empty() {
        return None;
    }
    Some(base.join("beamtalk").join("otp-specs").join(version_key))
}

/// Extracts type specs from `.beam` files and populates a `NativeTypeRegistry`.
///
/// Uses the `beamtalk_build_worker` `{read_specs, ...}` protocol to extract
/// `-spec` attributes from `.beam` files in batch. Results are cached in
/// `cache_dir` (typically `_build/type_cache/`) keyed by module name and
/// `.beam` mtime — incremental builds read zero `.beam` files on cache hit.
///
/// # Protocol
///
/// Sends `{read_specs, [BeamFile1, BeamFile2, ...]}` with the protocol's version
/// ([`build_worker_protocol`]) to the build worker. Reads the worker's version,
/// `beamtalk-specs-module:<module>:<erlang_term>` lines and a final
/// `beamtalk-specs-result-ok` or `beamtalk-specs-result-error`.
///
/// # Arguments
///
/// * `beam_files` - List of `.beam` file paths to extract specs from
/// * `cache_dir` - Directory for caching results (e.g., `_build/type_cache/`)
///
/// # Returns
///
/// A populated `NativeTypeRegistry` on success.
///
/// # Errors
///
/// Returns an error if the build worker cannot be started (runtime not compiled).
pub fn extract_beam_specs(
    beam_files: &[Utf8PathBuf],
    cache_dir: &Utf8Path,
) -> Result<NativeTypeRegistry> {
    extract_beam_specs_with_cache(beam_files, &TypeCache::new(cache_dir.to_path_buf()))
}

/// Like [`extract_beam_specs`], but adds a shared, OTP-version-keyed cache tier
/// in front of the project-local `local_cache_dir`.
///
/// On a fresh `_build/` (e.g. a newly cloned workspace) the local tier misses
/// for every OTP module, but a warm shared tier — populated by a previous build
/// in any project — supplies the specs without re-reading hundreds of `.beam`
/// files. Shared hits are mirrored into the local tier so the LSP and
/// `beamtalk lint` keep loading OTP specs from `_build/type_cache/` unchanged.
///
/// Passing `shared_cache_dir = None` is equivalent to [`extract_beam_specs`].
///
/// # Errors
///
/// Returns an error if the build worker cannot be started (runtime not compiled).
pub fn extract_beam_specs_tiered(
    beam_files: &[Utf8PathBuf],
    local_cache_dir: &Utf8Path,
    shared_cache_dir: Option<&Utf8Path>,
) -> Result<NativeTypeRegistry> {
    let cache = match shared_cache_dir {
        Some(shared) => TypeCache::with_shared(local_cache_dir.to_path_buf(), shared.to_path_buf()),
        None => TypeCache::new(local_cache_dir.to_path_buf()),
    };
    extract_beam_specs_with_cache(beam_files, &cache)
}

#[instrument(skip_all, fields(beam_count = beam_files.len()))]
fn extract_beam_specs_with_cache(
    beam_files: &[Utf8PathBuf],
    cache: &TypeCache,
) -> Result<NativeTypeRegistry> {
    if beam_files.is_empty() {
        return Ok(NativeTypeRegistry::new());
    }

    let mut registry = NativeTypeRegistry::new();

    // Phase 1: Check cache, partition into hits and misses.
    let mut cache_misses = Vec::new();
    let mut cache_hit_count = 0;

    for beam_file in beam_files {
        let module_name = sanitize_module_name(beam_file.file_stem().unwrap_or(beam_file.as_str()));
        let (mtime_secs, mtime_nanos) = beam_mtime(beam_file);

        if let Some(specs_line) = cache.lookup(module_name, beam_file, mtime_secs, mtime_nanos) {
            if !specs_line.is_empty() {
                parse_specs_line(&specs_line, &mut registry);
            }
            cache_hit_count += 1;
        } else {
            cache_misses.push(beam_file.clone());
        }
    }

    if cache_hit_count > 0 {
        debug!(
            cache_hits = cache_hit_count,
            cache_misses = cache_misses.len(),
            "Type cache results"
        );
    }

    if cache_misses.is_empty() {
        info!(
            modules = registry.module_count(),
            "Type specs loaded from cache (zero .beam files read)"
        );
        return Ok(registry);
    }

    // Phase 2: Extract specs from cache misses via build worker.
    let new_lines = extract_specs_via_build_worker(&cache_misses)?;

    // Phase 3: Parse results and update cache.
    // Build a set of modules that produced output to identify negative-cache candidates.
    let mut seen_modules: std::collections::HashSet<String> = std::collections::HashSet::new();
    for (module_name, specs_line) in &new_lines {
        seen_modules.insert(module_name.clone());
        // Find the beam file for caching (need path + mtime).
        let beam_file = cache_misses.iter().find(|f| {
            f.file_stem()
                .is_some_and(|stem| stem == module_name.as_str())
        });
        if !specs_line.is_empty() {
            parse_specs_line(specs_line, &mut registry);
        }
        if let Some(beam_file) = beam_file {
            let (mtime_secs, mtime_nanos) = beam_mtime(beam_file);
            cache.store(module_name, beam_file, mtime_secs, mtime_nanos, specs_line);
        }
    }

    // Negative cache: modules that were sent for extraction but produced no output
    // (e.g., no debug_info, no specs). Cache them with empty specs_line to avoid
    // re-extracting on every build.
    for beam_file in &cache_misses {
        let module_name = sanitize_module_name(beam_file.file_stem().unwrap_or(beam_file.as_str()));
        if !seen_modules.contains(module_name) {
            let (mtime_secs, mtime_nanos) = beam_mtime(beam_file);
            cache.store(module_name, beam_file, mtime_secs, mtime_nanos, "");
        }
    }

    info!(
        modules = registry.module_count(),
        cache_hits = cache_hit_count,
        extracted = new_lines.len(),
        "Type spec extraction complete"
    );

    Ok(registry)
}

/// Reads `<module>_<hash>.json` files from `cache_dir` and replays the
/// freshest cached `specs_line` per module into a new [`NativeTypeRegistry`].
///
/// Used by `beamtalk lint` to populate the same FFI type registry
/// `beamtalk build` uses, so the type checker's "Dynamic in typed class"
/// warning agrees with build on whether an FFI call is typed. Without this,
/// lint sees every `(Erlang m) f:` call as `Dynamic(UntypedFfi)` even when
/// the build cache has typed signatures.
///
/// `TypeCache::cache_path` keys filenames by the BEAM path hash, so multiple
/// `<module>_<hash>.json` entries can accumulate after dependency upgrades or
/// BEAM path changes. Replaying every file would let `read_dir` order pick a
/// stale signature, reintroducing the lint/build disagreement this dedup avoids.
/// Instead, group by module name and pick the entry with the latest file
/// mtime — that's the one the most recent build wrote, and it matches what
/// build's `extract_beam_specs` resolved for the current BEAM set.
///
/// Each entry's `beam_path` is re-stat'd against the live filesystem.
/// If the underlying `.beam` has changed since the build wrote the cache —
/// e.g. `cargo build` rebuilt a NIF module, or an OTP upgrade replaced
/// `gen_tcp.beam` — the entry is skipped so lint does not warn off stale FFI
/// signatures. Legacy entries that predate `beam_path` carry an empty value;
/// those are pessimistically accepted as fresh until the next build rewrites
/// them with a path.
///
/// Returns `None` if `cache_dir` is not a directory or contains no entries.
pub fn load_type_cache_registry(cache_dir: &Utf8Path) -> Option<NativeTypeRegistry> {
    if !cache_dir.is_dir() {
        return None;
    }

    // Group cache files by module name, keeping the latest-mtime entry per
    // module so a stale `<module>_<old_hash>.json` doesn't shadow the fresh
    // one when `read_dir` happens to yield it second.
    let entries = std::fs::read_dir(cache_dir.as_std_path()).ok()?;
    let mut latest_by_module: std::collections::HashMap<String, (SystemTime, std::path::PathBuf)> =
        std::collections::HashMap::new();
    for entry in entries.flatten() {
        let path = entry.path();
        let Some(filename) = path.file_name().and_then(|s| s.to_str()) else {
            continue;
        };
        let Some(stem) = filename.strip_suffix(".json") else {
            continue;
        };
        // Cache filenames are exactly `<module>_<16-hex>`. Anything else is
        // foreign and must be ignored, including `<module>_socket_<hash>`
        // (where the module name itself ends in an underscore segment).
        let Some((module, hash)) = stem.rsplit_once('_') else {
            continue;
        };
        if hash.len() != 16 || !hash.chars().all(|c| c.is_ascii_hexdigit()) {
            continue;
        }
        let mtime = entry
            .metadata()
            .and_then(|m| m.modified())
            .unwrap_or(SystemTime::UNIX_EPOCH);
        latest_by_module
            .entry(module.to_string())
            .and_modify(|(prev_mtime, prev_path)| {
                if mtime > *prev_mtime {
                    *prev_mtime = mtime;
                    prev_path.clone_from(&path);
                }
            })
            .or_insert((mtime, path));
    }

    // The same split as [`extract_type_specs`]: OTP's and the package's own
    // specs may prove a direct FFI call, a dependency's never (BT-4507).
    let otp_beams = otp_beam_paths();
    let mut trusted = NativeTypeRegistry::new();
    let mut untrusted = NativeTypeRegistry::new();
    for (_, path) in latest_by_module.values() {
        let Ok(content) = std::fs::read_to_string(path) else {
            continue;
        };
        let Ok(entry) = serde_json::from_str::<TypeCacheEntry>(&content) else {
            continue;
        };
        if !is_cache_entry_fresh(&entry) {
            continue;
        }
        if !entry.specs_line.is_empty() {
            let beam = Utf8Path::new(&entry.beam_path);
            let registry =
                if otp_beams.contains(beam) || beam.parent().is_some_and(is_own_native_ebin) {
                    &mut trusted
                } else {
                    &mut untrusted
                };
            parse_specs_line(&entry.specs_line, registry);
        }
    }
    trusted.trust_all_modules();
    let mut registry = trusted;
    registry.merge(untrusted);

    if registry.module_count() == 0 {
        None
    } else {
        Some(registry)
    }
}

/// `beam_path` as a cache entry records it: absolute (canonicalised), so
/// freshness validation in [`load_type_cache_registry`] works when `beamtalk lint`
/// runs from a different working directory than the build that wrote the cache.
///
/// If canonicalising fails (typically because the `.beam` vanished or moved
/// mid-build), an absolute `beam_path` stands as it is and another is resolved
/// against the current working directory. It is intentionally *not* left empty:
/// that would make [`is_cache_entry_fresh`] treat the entry as legacy/fresh, so
/// lint would keep replaying stale specs instead of detecting that the
/// underlying `.beam` is gone.
fn absolute_beam_path(beam_path: &Utf8Path) -> Utf8PathBuf {
    if let Ok(canonical) = crate::paths::canonicalize_utf8(beam_path) {
        return canonical;
    }
    if beam_path.is_absolute() {
        return beam_path.to_path_buf();
    }
    std::env::current_dir()
        .ok()
        .and_then(|cwd| Utf8PathBuf::from_path_buf(cwd).ok())
        .map(|cwd| cwd.join(beam_path))
        .unwrap_or_default()
}

/// The paths a cache entry ([`TypeCacheEntry::beam_path`]) can have for OTP's
/// modules; empty when the installation is not found.
fn otp_beam_paths() -> std::collections::HashSet<Utf8PathBuf> {
    discover_otp_beam_files()
        .map(|otp| otp.beam_files)
        .unwrap_or_default()
        .iter()
        .map(|beam| absolute_beam_path(beam))
        .collect()
}

/// Sanitizes a module name derived from a beam file path by stripping any
/// directory components (path separators). This prevents path traversal when
/// the module name is used in cache filenames.
fn sanitize_module_name(name: &str) -> &str {
    // Take only the final component after any path separator.
    let after_slash = name.rfind('/').map_or(name, |i| &name[i + 1..]);
    after_slash
        .rfind('\\')
        .map_or(after_slash, |i| &after_slash[i + 1..])
}

/// Returns `true` if the cache entry still describes the live `.beam` file —
/// i.e. the file at `beam_path` exists and its mtime matches what was cached
/// — *and* the entry's type-mapping stamp matches the running compiler's.
///
/// The mapping-stamp check is evaluated first: an entry that predates this
/// field carries the empty default stamp, which never matches a real hash,
/// so every such entry is a miss (cache rebuild), never a crash —
/// including legacy entries with an empty `beam_path` that the check below
/// would otherwise pessimistically accept.
///
/// Legacy entries that predate `beam_path` carry an empty value; we have
/// no way to validate them, so — once the mapping stamp matches — they are
/// pessimistically accepted as fresh. The next `beamtalk build` rewrites them
/// with a path, which then enables validation on subsequent lint runs.
fn is_cache_entry_fresh(entry: &TypeCacheEntry) -> bool {
    if entry.mapping_stamp != current_spec_mapping_stamp() {
        return false;
    }
    if entry.beam_path.is_empty() {
        return true;
    }
    let path = Utf8Path::new(&entry.beam_path);
    if !path.exists() {
        return false;
    }
    let (secs, nanos) = beam_mtime(path);
    secs == entry.beam_mtime_secs && nanos == entry.beam_mtime_nanos
}

/// Returns the modification time of a `.beam` file as `(seconds, nanoseconds)`
/// since Unix epoch. Sub-second precision avoids cache collisions on rapid rewrites.
fn beam_mtime(path: &Utf8Path) -> (u64, u32) {
    std::fs::metadata(path.as_std_path())
        .ok()
        .and_then(|m| m.modified().ok())
        .and_then(|t| t.duration_since(SystemTime::UNIX_EPOCH).ok())
        .map_or((0, 0), |d| (d.as_secs(), d.subsec_nanos()))
}

/// Extracts specs from `.beam` files by spawning a `beamtalk_build_worker` BEAM
/// node and sending the `{read_specs, [...]}` command.
///
/// Returns a list of `(module_name, specs_line)` pairs. The `specs_line` is the
/// raw protocol line for successful modules, or an empty string for modules that
/// had errors (`no_debug_info`, etc.).
fn extract_specs_via_build_worker(beam_files: &[Utf8PathBuf]) -> Result<Vec<(String, String)>> {
    let mut child = spawn_build_worker_for_specs(beam_files)?;

    let result = extract_specs_from_child(&mut child, beam_files);

    // Always wait/kill the child process to prevent zombies, even on error.
    if result.is_err() {
        let _ = child.kill();
    }
    let _ = child.wait();

    result
}

/// Inner helper for `extract_specs_via_build_worker`. Separated so that the
/// caller can guarantee `child.wait()` / `child.kill()` on all exit paths,
/// including early `?` returns from stdin/stdout/stderr capture or write errors.
fn extract_specs_from_child(
    child: &mut std::process::Child,
    beam_files: &[Utf8PathBuf],
) -> Result<Vec<(String, String)>> {
    let mut stdin = child
        .stdin
        .take()
        .ok_or_else(|| miette::miette!("Failed to capture spec extraction stdin"))?;
    let stdout = child
        .stdout
        .take()
        .ok_or_else(|| miette::miette!("Failed to capture spec extraction stdout"))?;
    let stderr = child
        .stderr
        .take()
        .ok_or_else(|| miette::miette!("Failed to capture spec extraction stderr"))?;

    let files: Vec<String> = beam_files
        .iter()
        .map(|p| {
            let abs = crate::paths::canonicalize(p.as_std_path())
                .unwrap_or_else(|_| p.as_std_path().to_path_buf());
            abs.to_string_lossy().into_owned()
        })
        .collect();
    let input = build_worker_protocol::read_specs_request(&files);

    stdin
        .write_all(input.as_bytes())
        .into_diagnostic()
        .wrap_err("Failed to write to spec extraction stdin")?;

    read_specs_protocol(stdin, stdout, stderr)
}

/// Spawns a `beamtalk_build_worker` BEAM node with the given `-pa` path arguments.
///
/// Applies the standard boot flags (`-noshell -mode minimal -boot no_dot_erlang`) and
/// the kernel logger redirect. Callers supply the variable `-pa` paths and
/// add a context-specific `wrap_err` message on the returned `Result`.
///
/// # Errors
///
/// Returns an error if the `erl` process fails to spawn.
pub fn spawn_build_worker_node(pa_args: &[String]) -> Result<std::process::Child> {
    // The pinned `erl` and the worker's flags come from the one builder (BT-6055).
    let env = beamtalk_process::erl::Env::from_process();
    let mut cmd =
        beamtalk_process::erl::ErlCommand::build_worker(&env, KERNEL_LOGGER_STDERR, pa_args);
    // Through the spawn gate: nothing starts once the server is shutting down (BT-5629).
    beamtalk_process::spawn_gate::spawn(&mut cmd)
        .map_err(|e| miette::miette!("{}", beamtalk_process::erl::spawn_failure(&env, "erl", &e)))
}

/// Spawns a `beamtalk_build_worker` BEAM node for spec extraction.
///
/// `beam_files` are the `.beam` files about to be read for specs; their parent
/// directories are added to the `-pa` list alongside the runtime's own ebin
/// dirs so that sibling modules (e.g. a package's own `native/` ebin dir, per
/// ADR 0075 "package-bundled native code") can be resolved by `code:which/1`
/// when a `-spec` references one of their remote types.
fn spawn_build_worker_for_specs(beam_files: &[Utf8PathBuf]) -> Result<std::process::Child> {
    let (runtime_dir, layout) = find_runtime_dir_with_layout().map_err(|e| {
        if e.is::<crate::install_modules::ShadowingModules>() {
            return e;
        }
        miette::miette!(
            "Spec extraction requires the Beamtalk runtime.\n\
             Build the runtime first: cd runtime && rebar3 compile"
        )
    })?;

    let runtime_dir = crate::paths::canonicalize(&runtime_dir)
        .into_diagnostic()
        .wrap_err("Failed to resolve runtime directory for spec extraction")?;

    let paths = beam_paths_for_layout(&runtime_dir, layout);

    if !paths
        .compiler_ebin
        .join("beamtalk_build_worker.beam")
        .exists()
    {
        return Err(miette::miette!(
            "Spec extraction requires beamtalk_build_worker module.\n\
             Rebuild: cd runtime && rebar3 compile"
        ));
    }

    // Add all runtime ebin directories to the code path so the spec reader
    // can resolve remote types (e.g., `beamtalk_result:t()` needs the
    // beamtalk_stdlib ebin on the path for `code:which/1` to find it).
    let mut ebin_dirs: Vec<std::path::PathBuf> = vec![
        paths.compiler_ebin.clone(),
        paths.runtime_ebin.clone(),
        paths.stdlib_erlang_ebin.clone(),
        paths.workspace_ebin.clone(),
    ];

    // Also add the ebin directories the beam files themselves live in.
    // A package's own native/ ebin dir isn't one of the runtime dirs above, so
    // without this a module's `-spec` referencing a sibling native module's
    // type (e.g. `beamtalk_http_response:t()`) can't be resolved by
    // `code:which/1`, and falls back to `Dynamic`. Canonicalize first: the
    // worker node runs with its cwd set to the system temp dir
    // (`spawn_build_worker_node`), so a relative `beam_file` path (e.g. from
    // a CLI arg given as a relative path) would resolve against the wrong
    // directory if passed to `-pa` as-is.
    let mut seen_dirs: std::collections::HashSet<std::path::PathBuf> =
        ebin_dirs.iter().cloned().collect();
    for beam_file in beam_files {
        let absolute = match crate::paths::canonicalize(beam_file.as_std_path()) {
            Ok(abs) => abs,
            Err(e) => {
                warn!("Failed to canonicalize '{beam_file}': {e}. Using path as-is.");
                beam_file.as_std_path().to_path_buf()
            }
        };
        if let Some(parent) = absolute.parent() {
            let parent = parent.to_path_buf();
            if seen_dirs.insert(parent.clone()) {
                ebin_dirs.push(parent);
            }
        }
    }

    let mut pa_args = Vec::new();
    for ebin in &ebin_dirs {
        if ebin.exists() {
            pa_args.push("-pa".to_string());
            #[cfg(windows)]
            pa_args.push(ebin.to_string_lossy().replace('\\', "/"));
            #[cfg(not(windows))]
            pa_args.push(ebin.display().to_string());
        }
    }
    spawn_build_worker_node(&pa_args).wrap_err("Failed to start BEAM node for spec extraction")
}

/// Reads the `beamtalk-specs-module:` protocol lines from the build worker's stdout.
///
/// Returns `(module_name, raw_protocol_line)` pairs for each module. Closes
/// `stdin` on the result line, not before: until then the worker takes a closed
/// stdin for a dead parent and halts (BT-7019).
///
/// Anything but a complete run is an error: the caller caches a module without
/// a line as one that has no specs, so the lines of a worker that stopped
/// early would hide the types of every module after them until its `.beam`
/// changes.
fn read_specs_protocol(
    stdin: std::process::ChildStdin,
    stdout: std::process::ChildStdout,
    stderr: std::process::ChildStderr,
) -> Result<Vec<(String, String)>> {
    /// How much of the worker's stderr an error quotes: the cause is at the
    /// end, after a warning for each module it could not read.
    const STDERR_TAIL_LINES: usize = 20;

    // Read stderr in background to avoid deadlock
    let stderr_thread = thread::spawn(move || {
        let reader = BufReader::new(stderr);
        let mut lines = Vec::new();
        for line in reader.lines().map_while(Result::ok) {
            if !line.is_empty() {
                debug!(target: "spec_reader_stderr", "{}", line);
                lines.push(line);
            }
        }
        lines
    });

    let mut reader = BufReader::new(stdout);
    build_worker_protocol::check_version(&mut reader)?;
    let mut results = Vec::new();
    let mut complete = false;
    let mut stdin = Some(stdin);

    for line in reader.lines() {
        let line = line.into_diagnostic()?;
        if is_specs_line(&line) {
            if let Some(rest) = line.strip_prefix("beamtalk-specs-module:")
                && let Some(colon_pos) = rest.find(':')
            {
                let module_name = rest[..colon_pos].to_string();
                results.push((module_name, line.clone()));
            }
        } else if is_specs_result_ok(&line) {
            complete = true;
            drop(stdin.take());
        } else if is_specs_result_error(&line) || line == build_worker_protocol::COMPILE_ERROR {
            // The second one refuses the request. The worker waits for the end of stdin.
            drop(stdin.take());
        }
    }

    let messages = stderr_thread.join().unwrap_or_default();

    if !complete {
        return Err(miette::miette!(
            "the Erlang process that reads the types stopped before it was done: {}",
            messages[messages.len().saturating_sub(STDERR_TAIL_LINES)..].join("\n")
        ));
    }

    Ok(results)
}

/// Result of probing the OTP installation for spec extraction.
#[derive(Debug, Default, Clone)]
pub struct OtpDiscovery {
    /// Module names (`.beam` file stems) of **every** installed OTP
    /// application under `code:lib_dir()` plus `erts` (BT-4724) — a superset
    /// of the spec-extraction subset in `beam_files`. Feeds the
    /// `unresolved_ffi` known-module set.
    pub module_names: std::collections::HashSet<String>,
    /// Whether the `erl` probe succeeded. `false` means "OTP discovery is
    /// unavailable" (no `erl` on `PATH`, or the probe failed); the
    /// `unresolved_ffi` check is then skipped rather than warning on every
    /// module. An explicit flag, never inferred from an empty set.
    pub discovered: bool,
    /// OTP version key (`<otp_release>-<erts_version>`, e.g. `27-15.0.1`) used
    /// to key the shared type-spec cache. `None` if the probe could not report
    /// it, in which case the shared cache tier is skipped.
    pub version: Option<String>,
    /// Absolute paths to all `.beam` files in the common OTP library ebins.
    pub beam_files: Vec<Utf8PathBuf>,
}

/// The Erlang modules the `unresolved_ffi` check treats as known (BT-4724).
///
/// Carries an explicit [`check_enabled`](Self::check_enabled) signal so
/// "OTP discovery unavailable" (no `erl`, or a context with no filesystem such
/// as a REPL session) is never confused with "a project with no dependencies"
/// (a legitimately small set). The default is *disabled*: callers that cannot
/// enumerate the installed OTP get no unresolved-module warnings instead of a
/// wall of false positives.
///
/// Cloning is cheap (the set is shared behind an `Arc`).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct KnownErlangModules {
    modules: std::sync::Arc<std::collections::HashSet<String>>,
    /// `None` is the merge identity ("unset", e.g. a fresh accumulator or the
    /// `Default`); it behaves as disabled, but merging it with either `Some`
    /// yields that `Some`, so [`extend`](Self::extend) is order-independent.
    check_enabled: Option<bool>,
}

impl KnownErlangModules {
    /// A known-module set for which the unresolved-module check is enabled.
    #[must_use]
    pub fn enabled(modules: std::collections::HashSet<String>) -> Self {
        Self {
            modules: std::sync::Arc::new(modules),
            check_enabled: Some(true),
        }
    }

    /// A set that carries modules but leaves the check disabled (OTP
    /// discovery was unavailable). Modules are kept so other consumers (e.g.
    /// the LSP) can still see project modules.
    #[must_use]
    pub fn disabled(modules: std::collections::HashSet<String>) -> Self {
        Self {
            modules: std::sync::Arc::new(modules),
            check_enabled: Some(false),
        }
    }

    /// Whether the `unresolved_ffi` check should run at all.
    #[must_use]
    pub fn check_enabled(&self) -> bool {
        self.check_enabled == Some(true)
    }

    /// Whether `name` is a known module.
    #[must_use]
    pub fn contains(&self, name: &str) -> bool {
        self.modules.contains(name)
    }

    /// The known module names.
    #[must_use]
    pub fn modules(&self) -> &std::collections::HashSet<String> {
        &self.modules
    }

    /// Add project modules without touching enablement (which is decided by
    /// the OTP probe, not the project).
    pub fn extend_modules(&mut self, modules: std::collections::HashSet<String>) {
        std::sync::Arc::make_mut(&mut self.modules).extend(modules);
    }

    /// Union `other` into `self`. Enablement is the AND of the *set* sides
    /// (an unset side, e.g. a fresh accumulator, is the identity), so one
    /// unavailable package disables the merged set regardless of order.
    pub fn extend(&mut self, other: &KnownErlangModules) {
        std::sync::Arc::make_mut(&mut self.modules).extend(other.modules.iter().cloned());
        self.check_enabled = match (self.check_enabled, other.check_enabled) {
            (None, x) | (x, None) => x,
            (Some(a), Some(b)) => Some(a && b),
        };
    }
}

/// Probes the running OTP installation for its compound version key
/// (`<otp_release>-<erts>`, e.g. `27-15.0.1`) without enumerating any `.beam`
/// files.
///
/// This is the **same** key [`discover_otp_beam_files`] reports and the same one
/// that keys the shared type-spec cache. ADR 0098 provenance stamps
/// must use this compound — not bare `erlang:system_info(otp_release)`, which
/// returns only `"27"` — so a minor OTP/ERTS bump still invalidates artifacts.
///
/// Returns `None` if `erl` cannot be invoked or did not report a version; the
/// caller then compares provenance on `beamtalk_version` alone.
pub fn discover_otp_version() -> Option<String> {
    // BT-5990: no VM boot when the OTP tree can be read from disk, or when the
    // full discovery below has already run.
    if let Some(cached) = cached_discovery().and_then(|d| d.version) {
        return Some(cached);
    }
    if let Some(key) = crate::otp_layout::locate_erl_root()
        .and_then(|root| crate::otp_layout::version_key_from_root(&root))
    {
        return Some(key);
    }
    // Fall back to the one full probe (memoized), so a later
    // `discover_otp_beam_files` reuses it: one `erl` start in total, not two.
    if let Ok(d) = discover_otp_beam_files()
        && let Some(v) = d.version
    {
        return Some(v);
    }
    probe_otp_version()
}

/// The `erl` probe for the version key alone (fallback for
/// [`discover_otp_version`]).
fn probe_otp_version() -> Option<String> {
    // Prefix the value with a sentinel (mirroring `discover_otp_beam_files`) and
    // scan for it, rather than trusting the whole of stdout: some OTP/platform
    // combinations emit ERTS startup lines before `io:format`, and a value
    // polluted by that noise would never match a recorded stamp — turning every
    // build into a full rebuild.
    let probe = "io:format(\"otp-version:~ts-~ts~n\", [erlang:system_info(otp_release), erlang:system_info(version)]), halt().";
    let mut cmd = beamtalk_process::erl::ErlCommand::eval_probe(
        &beamtalk_process::erl::Env::from_process(),
        probe,
    );
    // Through the spawn gate: nothing starts once the server is shutting down (BT-5629).
    let output = beamtalk_process::spawn_gate::output(&mut cmd).ok()?;

    if !output.status.success() {
        return None;
    }

    let stdout = String::from_utf8_lossy(&output.stdout);
    stdout
        .lines()
        .find_map(|line| line.trim().strip_prefix("otp-version:"))
        // A bare "-" means both probes returned empty; treat as unknown.
        .filter(|version| !version.is_empty() && *version != "-")
        .map(str::to_string)
}

/// Discovers `.beam` files on the OTP code path and the OTP version.
///
/// Returns absolute paths to all `.beam` files in common OTP library ebin
/// directories (`stdlib`, `kernel`, etc.) plus an OTP/ERTS version key. Used to
/// find modules available for spec extraction and to key the shared type-spec
/// cache.
///
/// The result of a *successful* probe is memoized for the life of the process
/// (BT-4724): spec extraction and the `unresolved_ffi` known-module set both
/// read it, so a build or lint starts `erl` once. Failures are not cached, so
/// a later call can still succeed once `erl` becomes available.
///
/// # Errors
///
/// Returns an error if `erl` cannot be invoked to discover the OTP lib directory.
pub fn discover_otp_beam_files() -> Result<OtpDiscovery> {
    if let Some(cached) = cached_discovery() {
        return Ok(cached);
    }
    // BT-5990: read the OTP tree from disk; boot `erl` only when that cannot
    // be done with confidence (an unusual layout).
    let discovery = match discover_from_filesystem() {
        Some(d) => d,
        None => probe_otp_installation()?,
    };
    if discovery.discovered
        && let Ok(mut guard) = discovery_cache().lock()
    {
        *guard = Some(discovery.clone());
    }
    Ok(discovery)
}

fn discovery_cache() -> &'static std::sync::Mutex<Option<OtpDiscovery>> {
    static CACHE: std::sync::Mutex<Option<OtpDiscovery>> = std::sync::Mutex::new(None);
    &CACHE
}

fn cached_discovery() -> Option<OtpDiscovery> {
    discovery_cache().lock().ok().and_then(|g| g.clone())
}

fn discover_from_filesystem() -> Option<OtpDiscovery> {
    let root = crate::otp_layout::locate_erl_root()?;
    discovery_from_root(&root)
}

/// [`OtpDiscovery`] read from the OTP tree at `root`, without starting `erl`.
fn discovery_from_root(root: &std::path::Path) -> Option<OtpDiscovery> {
    let fs = crate::otp_layout::discover_from_root(root)?;
    let beam_files = fs
        .beam_files
        .into_iter()
        .filter_map(|p| Utf8PathBuf::from_path_buf(p).ok())
        .collect();
    Some(OtpDiscovery {
        discovered: !fs.module_names.is_empty(),
        module_names: fs.module_names,
        version: Some(fs.version),
        beam_files,
    })
}

/// What to tell a user whose `program` (`erl`) starts but fails: which one it
/// is, what it said, and what to do.
fn erl_failure_message(program: &str, output: &std::process::Output) -> String {
    let said = [&output.stderr, &output.stdout]
        .map(|bytes| String::from_utf8_lossy(bytes).trim().to_string())
        .into_iter()
        .find(|text| !text.is_empty())
        .unwrap_or_else(|| "(it printed nothing)".to_string());
    format!(
        "`{program}` failed ({}):\n  {}\n  `erl` must start in this directory. If a version \
         manager provides it, the directory's configuration may not be trusted (mise: run `mise \
         trust`) or its Erlang not installed (`mise install`, `asdf install`).",
        output.status,
        said.replace('\n', "\n  ")
    )
}

fn probe_otp_installation() -> Result<OtpDiscovery> {
    // Apps we want type specs from (`erts` included for BIF specs): the one
    // list shared with the no-VM path, `otp_layout::COMMON_APPS`.
    //
    // We probe `code:lib_dir(App)` per app rather than globbing `<lib_dir>/<app>-*`
    // because OTP layouts differ: upstream/kerl/brew put `erts-<vsn>` directly
    // under the OTP root, while Debian also mirrors it under `lib/`. `code:lib_dir/1`
    // is Erlang's canonical resolution and handles both.
    let apps_atom_list = crate::otp_layout::COMMON_APPS.join(",");
    // The probe prints one `otp-version:<release>-<erts>` line (the shared
    // cache key) followed by one ebin directory per discovered app.
    //
    // BT-4724: the same probe also prints a `known-ebin:<dir>` line for every
    // `<lib_dir>/*/ebin`, so the known-module set covers *all* installed OTP
    // applications (`public_key`, `syntax_tools`, `runtime_tools`, ...) with
    // no second `erl` start.
    let probe = format!(
        "io:format(\"otp-version:~ts-~ts~n\", [erlang:system_info(otp_release), erlang:system_info(version)]), \
         lists:foreach(fun(App) -> case code:lib_dir(App) of {{error,_}} -> ok; Dir -> io:format(\"~ts~n\", [filename:join(Dir, \"ebin\")]) end end, [{apps_atom_list}]), \
         lists:foreach(fun(Dir) -> io:format(\"known-ebin:~ts~n\", [Dir]) end, filelib:wildcard(filename:join(code:lib_dir(), \"*/ebin\"))), \
         lists:foreach(fun(M) -> io:format(\"known-mod:~ts~n\", [M]) end, erlang:pre_loaded()), halt()."
    );

    let env = beamtalk_process::erl::Env::from_process();
    let mut cmd = beamtalk_process::erl::ErlCommand::eval_probe(&env, &probe);
    // Through the spawn gate: nothing starts once the server is shutting down (BT-5629).
    let output = beamtalk_process::spawn_gate::output(&mut cmd).map_err(|e| {
        miette::miette!("{}", beamtalk_process::erl::spawn_failure(&env, "erl", &e))
    })?;

    if !output.status.success() {
        let program = beamtalk_process::erl::which(&env, "erl")
            .map_or_else(|| "erl".to_string(), |path| path.display().to_string());
        return Err(miette::miette!(
            "{}",
            erl_failure_message(&program, &output)
        ));
    }

    let stdout = String::from_utf8_lossy(&output.stdout);
    let mut version = None;
    let mut beam_files = Vec::new();
    let mut module_names = std::collections::HashSet::new();
    for line in stdout.lines() {
        let line = line.trim();
        if let Some(v) = line.strip_prefix("otp-version:") {
            if !v.is_empty() {
                version = Some(v.to_string());
            }
            continue;
        }
        if let Some(m) = line.strip_prefix("known-mod:") {
            // Preloaded modules (`erlang`, `atomics`, ...) need not have a
            // `.beam` on disk.
            module_names.insert(m.to_string());
            continue;
        }
        if let Some(dir) = line.strip_prefix("known-ebin:") {
            collect_beam_stems(std::path::Path::new(dir), &mut module_names);
            continue;
        }
        let ebin_dir = std::path::Path::new(line);
        if !ebin_dir.is_dir() {
            continue;
        }
        if let Ok(entries) = std::fs::read_dir(ebin_dir) {
            for file in entries.flatten() {
                let path = file.path();
                if path.extension().is_some_and(|e| e == "beam") {
                    if let Some(stem) = path.file_stem().and_then(|s| s.to_str()) {
                        module_names.insert(stem.to_string());
                    }
                    if let Ok(utf8) = Utf8PathBuf::from_path_buf(path) {
                        beam_files.push(utf8);
                    }
                }
            }
        }
    }

    debug!(
        count = beam_files.len(),
        modules = module_names.len(),
        version = ?version,
        "Discovered OTP .beam files"
    );
    Ok(OtpDiscovery {
        // A probe that printed a version and at least one module is a usable
        // discovery; anything else is "unavailable" (BT-4724).
        discovered: version.is_some() && !module_names.is_empty(),
        module_names,
        version,
        beam_files,
    })
}

/// Insert the stems of the `.erl` files directly in `dir` (non-recursive) into
/// `out` — the one `native/*.erl` / `native/test/*.erl` source scan.
fn collect_erl_stems(dir: &Utf8Path, out: &mut std::collections::HashSet<String>) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        if path.is_file()
            && path.extension().is_some_and(|ext| ext == "erl")
            && let Some(stem) = path.file_stem().and_then(|s| s.to_str())
        {
            out.insert(stem.to_string());
        }
    }
}

/// Insert the `.beam` file stems of `ebin_dir` into `out`.
fn collect_beam_stems(ebin_dir: &std::path::Path, out: &mut std::collections::HashSet<String>) {
    let Ok(entries) = std::fs::read_dir(ebin_dir) else {
        return;
    };
    for file in entries.flatten() {
        let path = file.path();
        if path.extension().is_some_and(|e| e == "beam")
            && let Some(stem) = path.file_stem().and_then(|s| s.to_str())
        {
            out.insert(stem.to_string());
        }
    }
}

/// The compiled `native/test/` helper ebin of the package at `project_root`
/// (`_build/dev/native_test/ebin`, BT-5186), when the package still has a
/// `native/test/` directory and the ebin exists — the one rule for which
/// helper modules a package's tests may call and be typed against. A package
/// that dropped `native/test/` gets `None`, so stale helper beams are never
/// treated as known modules (specs already extracted from them stay in the
/// shared type cache until it is cleaned). The LSP and `lint` reach the helpers
/// through [`collect_project_test_helper_modules`] (BT-5251).
#[must_use]
pub fn project_test_helper_ebin_dir(project_root: &Utf8Path) -> Option<Utf8PathBuf> {
    let helpers = BuildLayout::new(project_root).native_test_ebin_dir();
    (project_root.join("native").join("test").is_dir() && helpers.is_dir()).then_some(helpers)
}

/// The Erlang modules only a package's *tests* may call: the `native/test/`
/// helpers (BT-5251).
///
/// The union of the `native/test/*.erl` file stems (known before any build,
/// non-recursive like `native/*.erl`) and the `.beam` stems of
/// [`project_test_helper_ebin_dir`]. Deliberately not part of
/// [`collect_project_known_erlang_modules`]: a `src/` call to a test helper
/// must stay unresolved, so surfaces add this set only for files under
/// `test/` ([`is_project_test_file`]).
#[must_use]
pub fn collect_project_test_helper_modules(
    project_root: &Utf8Path,
) -> std::collections::HashSet<String> {
    let mut modules = std::collections::HashSet::new();
    collect_erl_stems(&project_root.join("native").join("test"), &mut modules);
    if let Some(ebin) = project_test_helper_ebin_dir(project_root) {
        collect_beam_stems(ebin.as_std_path(), &mut modules);
    }
    modules
}

/// Whether `file` is a test source of the package at `project_root`, i.e.
/// lives under `<root>/test/` — the files that may call `native/test/`
/// helpers (BT-5251).
///
/// Both paths are canonicalised, `file` even when it does not exist (falling back to the spelling given), so a
/// relative `lint test/x.bt`, a symlinked checkout or macOS `/var` vs
/// `/private/var` all compare equal, as `is_under_stubs_dir` does.
#[must_use]
pub fn is_project_test_file(project_root: &Utf8Path, file: &Utf8Path) -> bool {
    // Lenient: a test file the editor has open may not exist on disk yet, and
    // its spelling must still match the canonical root (Windows 8.3 short names
    // in a temp dir, macOS `/var` vs `/private/var`).
    let canon = |p: &Utf8Path| {
        crate::paths::canonicalize_lenient(p.as_std_path())
            .unwrap_or_else(|| p.as_std_path().to_path_buf())
    };
    canon(file).starts_with(canon(project_root).join("test"))
}

/// Collect the ebin directories for a project's native and path dependencies.
///
/// Not the package's `native/test/` helpers: those are added only for its
/// tests, via [`project_test_helper_ebin_dir`]. (Their extracted specs do land
/// in the shared project type cache, which [`load_type_cache_registry`] reads
/// whole, as they did when the helpers lived in the native ebin.)
///
/// Scans the standard `_build/` layout for a project rooted at `project_root`:
/// - `_build/deps/*/ebin/` — Beamtalk path-dependency ebin dirs
/// - `_build/dev/native/ebin/` — the project's own compiled native Erlang
/// - `_build/dev/native/default/lib/*/ebin/` — rebar3 hex/git dependency ebins
///
/// The returned list is sorted and deduplicated. Missing directories are silently
/// skipped (no build yet → empty list rather than an error).
///
/// Pass the result to [`extract_type_specs`] as `dependency_ebin_dirs`. Both
/// `beamtalk-cli` (via `BuildLayout`) and `beamtalk-lsp` call this function —
/// it is the single source of truth for project-dependency ebin discovery.
pub fn collect_project_dependency_ebin_dirs(project_root: &Utf8Path) -> Vec<Utf8PathBuf> {
    let layout = BuildLayout::new(project_root);
    let mut dirs = Vec::new();

    // Path dependencies: `_build/deps/*/ebin/`.
    if let Ok(entries) = std::fs::read_dir(layout.deps_dir()) {
        for entry in entries.flatten() {
            let ebin = entry.path().join("ebin");
            if ebin.is_dir()
                && let Ok(utf8) = Utf8PathBuf::from_path_buf(ebin)
            {
                dirs.push(utf8);
            }
        }
    }

    // The project's own native/ code, compiled to `_build/dev/native/ebin/`.
    let native_ebin = layout.native_ebin_dir();
    if native_ebin.is_dir() {
        dirs.push(native_ebin);
    }

    // rebar3 hex/git deps: `_build/dev/native/default/lib/*/ebin/`.
    if let Ok(entries) = std::fs::read_dir(layout.rebar_lib_dir()) {
        for entry in entries.flatten() {
            let path = entry.path();
            if !path.is_dir() {
                continue;
            }
            let ebin = path.join("ebin");
            if ebin.is_dir()
                && let Ok(utf8) = Utf8PathBuf::from_path_buf(ebin)
            {
                dirs.push(utf8);
            }
        }
    }

    dirs.sort();
    dirs.dedup();
    dirs
}

/// Discover `.beam` files from project dependency directories.
///
/// Collects beams from:
/// - Path dependency ebin directories (`_build/deps/*/ebin/`)
/// - Native Erlang ebin (`_build/dev/native/ebin/`)
/// - Rebar3 hex dep ebins (`_build/dev/native/default/lib/*/ebin/`)
///
/// The caller combines these with OTP beams before passing the full set to
/// [`extract_beam_specs`], so the [`NativeTypeRegistry`] covers both OTP and
/// project dependencies.
pub fn discover_dependency_beam_files(ebin_dirs: &[Utf8PathBuf]) -> Vec<Utf8PathBuf> {
    let mut beam_files = Vec::new();

    for ebin_dir in ebin_dirs {
        if !ebin_dir.exists() {
            continue;
        }
        let Ok(entries) = std::fs::read_dir(ebin_dir) else {
            warn!(ebin = %ebin_dir, "Failed to read dependency ebin directory");
            continue;
        };
        for file in entries.flatten() {
            let path = file.path();
            if path.extension().is_some_and(|e| e == "beam")
                && let Ok(utf8) = Utf8PathBuf::from_path_buf(path)
            {
                beam_files.push(utf8);
            }
        }
    }

    debug!(
        count = beam_files.len(),
        "Discovered dependency .beam files"
    );
    beam_files
}

/// Collect the Erlang module names a project's `unresolved_ffi` check treats
/// as known (BT-4022).
///
/// The union of two tiers:
/// - `.beam` file stems in [`collect_project_dependency_ebin_dirs`]:
///   the package's own compiled `native/` output, rebar3 hex/git dependency
///   ebins (`_build/dev/native/default/lib/*/ebin/`), and path-dependency
///   ebins (`_build/deps/*/ebin/`);
/// - `native/*.erl` file stems under `project_root` (non-recursive, mirroring
///   `beamtalk-cli`'s `collect_erl_files`): the package's own native sources
///   are known even before any build, when no ebin dir exists yet.
///
/// The `.erl` tier assumes the near-universal `-module(foo)` in `foo.erl`
/// convention rather than parsing each file; after any build the ebin tier
/// reports the true compiled module names and any mismatch self-corrects.
///
/// Missing directories are silently skipped (a fresh checkout with no
/// `native/` and no `_build/` yields an empty set, not an error).
///
/// This is the single source of truth for project-known FFI modules, shared
/// by `beamtalk build`/`test`/`lint` (via `beamtalk-cli`), `beamtalk-lsp`,
/// and the MCP `lint`/`diagnostic_summary` tools: every surface funnels the
/// result into [`CompilerOptions::known_erlang_modules`](crate::CompilerOptions::known_erlang_modules),
/// which [`AnalysisContext::with_options`](crate::semantic_analysis::AnalysisContext::with_options)
/// threads into the `check_unresolved_ffi_modules` check — like
/// [`extract_type_specs`], it lives in `beamtalk-core` so the
/// LSP can share it without a `beamtalk-lsp -> beamtalk-cli` dependency
/// (forbidden — see `docs/development/architecture-principles.md`).
pub fn collect_project_known_erlang_modules(
    project_root: &Utf8Path,
) -> std::collections::HashSet<String> {
    let mut known = std::collections::HashSet::new();

    // Tier 1: compiled `.beam` files (own native output, hex/git deps, path deps).
    let ebin_dirs = collect_project_dependency_ebin_dirs(project_root);
    for beam_file in discover_dependency_beam_files(&ebin_dirs) {
        if let Some(stem) = beam_file.file_stem() {
            known.insert(stem.to_string());
        }
    }

    // Tier 2: the package's own `native/*.erl` sources (pre-build fallback).
    collect_erl_stems(&project_root.join("native"), &mut known);

    debug!(
        count = known.len(),
        "Collected project-known Erlang modules"
    );
    known
}

/// The complete known-module set for the `unresolved_ffi` check (BT-4724):
/// the project tier ([`collect_project_known_erlang_modules`]) unioned with
/// every module of the installed OTP and the runtime's bundled applications
/// (`telemetry`, `cowboy`, ... — ADR 0069, not OTP).
///
/// OTP names come from the memoized [`discover_otp_beam_files`] probe — the
/// same one spec extraction uses — so this starts no extra `erl`. When OTP
/// discovery is unavailable the returned set has
/// [`check_enabled`](KnownErlangModules::check_enabled) `false`, which makes
/// the check skip rather than warn on every module.
///
/// This is the entry point every surface (CLI, LSP, compiler port, MCP) uses.
pub fn collect_known_erlang_modules(project_root: &Utf8Path) -> KnownErlangModules {
    let mut known = collect_installed_erlang_modules();
    let project = collect_project_known_erlang_modules(project_root);
    known.extend_modules(project);
    known
}

/// The root-less part of [`collect_known_erlang_modules`]: every installed OTP
/// module plus the runtime's bundled applications, with enablement taken from
/// the OTP probe. Needs no project, so it is also the fallback for surfaces
/// with no package on disk (`lint foo.bt`, loose test files).
pub fn collect_installed_erlang_modules() -> KnownErlangModules {
    let mut modules = std::collections::HashSet::new();
    let otp = discover_otp_beam_files().unwrap_or_else(|e| {
        warn!("The installed Erlang modules are not known: {e}");
        OtpDiscovery::default()
    });
    modules.extend(otp.module_names.iter().cloned());
    let runtime = find_runtime_dir_with_layout();
    if let Err(e) = &runtime {
        warn!("Beamtalk runtime modules are missing from the known Erlang module set: {e}");
    }
    if let Ok((runtime_dir, layout)) = runtime {
        let paths = beam_paths_for_layout(&runtime_dir, layout);
        for ebin in [
            paths.runtime_ebin,
            paths.workspace_ebin,
            paths.compiler_ebin,
            paths.stdlib_ebin,
            paths.stdlib_erlang_ebin,
            paths.cowboy_ebin,
            paths.cowlib_ebin,
            paths.ranch_ebin,
            paths.telemetry_ebin,
            paths.telemetry_poller_ebin,
        ] {
            collect_beam_stems(&ebin, &mut modules);
        }
    }
    if otp.discovered {
        KnownErlangModules::enabled(modules)
    } else {
        KnownErlangModules::disabled(modules)
    }
}

/// Whether `dir` is the package's own compiled native output — its `native/`
/// ebin (`_build/dev/native/ebin`) or, under `beamtalk test`, its
/// `native/test/` helper ebin (`_build/dev/native_test/ebin`, BT-5186) — as
/// opposed to a path/git dependency
/// (`_build/deps/*/ebin`) or a hex/rebar3 dependency
/// (`_build/dev/native/default/lib/*/ebin`). Only the former may prove
/// result-coercion-free FFI calls (BT-4507).
#[must_use]
pub fn is_own_native_ebin(dir: &Utf8Path) -> bool {
    BuildLayout::is_native_ebin_dir(dir)
}

/// The types of the Erlang functions a check can see, and which ones it cannot.
#[derive(Debug, Clone, Default)]
pub struct ExtractedTypeSpecs {
    /// `None` when no module was read.
    pub registry: Option<NativeTypeRegistry>,
    /// One text per group of modules whose types could not be read, with the
    /// reason. Calls to them are untyped, so a check gives other diagnostics
    /// than it should: it must say so, or stop (see
    /// [`missing_types_message`]).
    pub failures: Vec<String>,
    /// Set if the cause is a runtime from another build than this program. It is
    /// in `failures` too; a build stops on it, since nothing can be compiled.
    pub runtime_mismatch: Option<RuntimeMismatch>,
}

impl ExtractedTypeSpecs {
    /// The types of the modules `what` from `beam_files`, or none, with the
    /// reason in `failures`. Starts no worker once the runtime is known to be of
    /// another build.
    pub fn read_group(
        &mut self,
        what: &str,
        beam_files: &[Utf8PathBuf],
        cache_dir: &Utf8Path,
        shared_cache_dir: Option<&Utf8Path>,
    ) -> NativeTypeRegistry {
        if self.runtime_mismatch.is_some() {
            return NativeTypeRegistry::new();
        }
        extract_beam_specs_tiered(beam_files, cache_dir, shared_cache_dir).unwrap_or_else(|e| {
            self.failures.push(format!("{what}: {e}"));
            self.runtime_mismatch = e.downcast_ref::<RuntimeMismatch>().cloned();
            NativeTypeRegistry::new()
        })
    }
}

/// What to tell a user when `failures` ([`ExtractedTypeSpecs::failures`]) is
/// not empty, `None` otherwise.
#[must_use]
pub fn missing_types_message(failures: &[String]) -> Option<String> {
    (!failures.is_empty()).then(|| {
        format!(
            "The types of some Erlang functions could not be read, so calls to them are not \
             checked:\n  {}",
            failures.join("\n  ")
        )
    })
}

/// ADR 0075 Phase 1: Extract type specs from OTP and
/// dependency `.beam` files and cache them.
///
/// This is the single source of truth for populating a [`NativeTypeRegistry`]
/// from `.beam` files, shared by `beamtalk build`/`beamtalk lint` (via
/// `beamtalk-cli`'s `native_type_specs::extract_project_type_specs`, which
/// resolves `cache_dir`/`dependency_ebin_dirs` from a `BuildLayout`),
/// `beamtalk-mcp`'s `lint`/`diagnostic_summary` tools (same path),
/// and `beamtalk-lsp`. All callers obtain `dependency_ebin_dirs`
/// via [`collect_project_dependency_ebin_dirs`].
///
/// `dependency_ebin_dirs` should include the project's path-dependency ebin
/// dirs (`_build/deps/*/ebin/`), its own compiled `native/` ebin dir, and any
/// rebar3 hex-dependency ebin dirs — use [`collect_project_dependency_ebin_dirs`]
/// to obtain them from a project root path.
///
/// What could not be read is in [`ExtractedTypeSpecs::failures`]: the caller
/// tells its user, since a check without those types reports other problems.
pub fn extract_type_specs(
    cache_dir: &Utf8Path,
    dependency_ebin_dirs: &[Utf8PathBuf],
) -> ExtractedTypeSpecs {
    let mut specs = ExtractedTypeSpecs::default();

    // Discover OTP .beam files and the OTP version (for the shared cache key).
    let otp = discover_otp_beam_files().unwrap_or_else(|e| {
        specs.failures.push(format!("Erlang/OTP: {e}"));
        OtpDiscovery::default()
    });
    if specs.failures.is_empty() && otp.beam_files.is_empty() {
        specs
            .failures
            .push("Erlang/OTP: `erl` names no directory with .beam files".to_string());
    }

    // De-duplicate OTP beams by module name (file stem); first occurrence wins.
    let mut seen_modules = std::collections::HashSet::new();
    let mut otp_beams = otp.beam_files;
    otp_beams.retain(|beam_file| match beam_file.file_stem() {
        Some(stem) => seen_modules.insert(stem.to_owned()),
        None => true,
    });

    // De-duplicate dep beams, and drop any module already covered by OTP so the
    // OTP-first precedence (and a single .beam per module) is preserved.
    let mut dep_beams = discover_dependency_beam_files(dependency_ebin_dirs);
    dep_beams.retain(|beam_file| match beam_file.file_stem() {
        Some(stem) => seen_modules.insert(stem.to_owned()),
        None => true,
    });

    // BT-4507: only the package's own `native/` specs may prove a direct FFI
    // call; path/git and hex dependency specs never do (specs are not
    // enforced, so a wrong third-party `-spec` would change a call's result).
    let (native_beams, dep_beams): (Vec<_>, Vec<_>) = dep_beams
        .into_iter()
        .partition(|beam| beam.parent().is_some_and(is_own_native_ebin));

    // OTP specs go through the shared, version-keyed cache tier (which
    // survives a wiped `_build/`); dependency/native specs stay project-local.
    let shared_dir = otp.version.as_deref().and_then(shared_otp_cache_dir);
    if let Some(shared) = &shared_dir {
        debug!(dir = %shared, "Using shared OTP type-spec cache");
    }

    let mut otp_registry =
        specs.read_group("Erlang/OTP", &otp_beams, cache_dir, shared_dir.as_deref());
    otp_registry.trust_all_modules();
    let mut native_registry = specs.read_group(
        "the package's own Erlang modules",
        &native_beams,
        cache_dir,
        None,
    );
    native_registry.trust_all_modules();
    let dep_registry = specs.read_group("the dependencies", &dep_beams, cache_dir, None);

    // Merge in order OTP, own native, dependencies; earlier wins on collision.
    let mut registry = otp_registry;
    registry.merge(native_registry);
    registry.merge(dep_registry);
    info!(
        modules = registry.module_count(),
        "Extracted Erlang FFI type specs"
    );

    specs.registry = (registry.module_count() > 0).then_some(registry);
    specs
}

/// `base` (typically [`extract_type_specs`] over OTP alone) extended with
/// the specs of the `.beam` files in exactly `ebin_dirs`, cached in
/// `cache_dir`; on a module collision `base` wins, as OTP does in
/// [`extract_type_specs`].
///
/// For callers that must not depend on whatever else happens to be in
/// `_build/` — a dependency compiled for a downstream package types its FFI
/// calls against OTP and the dependencies compiled before it, the same set on
/// a clean build and a rebuild (BT-4311) — where [`extract_type_specs`] with
/// [`collect_project_dependency_ebin_dirs`] reads every ebin on disk.
///
/// A failed extraction leaves `base` as it is and is in the result's
/// `failures`, without those of `base`, which its caller has reported.
#[must_use]
pub fn extend_with_ebin_type_specs(
    base: Option<&NativeTypeRegistry>,
    ebin_dirs: &[Utf8PathBuf],
    cache_dir: &Utf8Path,
) -> ExtractedTypeSpecs {
    let mut registry = base.cloned().unwrap_or_default();
    let mut specs = ExtractedTypeSpecs::default();
    let beams = discover_dependency_beam_files(ebin_dirs);
    registry.merge(specs.read_group("the dependencies", &beams, cache_dir, None));
    specs.registry = (registry.module_count() > 0).then_some(registry);
    specs
}

#[cfg(test)]
mod tests {
    use super::*;

    use std::fs;
    use tempfile::TempDir;

    /// BT-7296: a workspace reads the cache that the build wrote, and trusts the
    /// specs that the build trusts, so both compile an FFI call the same way.
    #[test]
    fn the_cache_trusts_what_the_build_trusts() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        let layout = BuildLayout::new(&root);
        let cache = TypeCache::new(layout.type_cache_dir());
        let store = |module: &str, beam: &Utf8Path| {
            let (secs, nanos) = beam_mtime(beam);
            let entry = format!(
                "beamtalk-specs-module:{module}:[#{{name => <<\"size\">>,arity => 0,params => [],return_type => <<\"Integer\">>}}]"
            );
            cache.store(module, beam, secs, nanos, &entry);
        };
        for (module, ebin) in [
            ("own", layout.native_ebin_dir()),
            ("path_dependency", layout.dep_ebin_dir("other")),
            ("hex_dependency", layout.rebar_lib_dir().join("hex/ebin")),
        ] {
            fs::create_dir_all(&ebin).unwrap();
            let beam = ebin.join(format!("{module}.beam"));
            fs::write(&beam, module).unwrap();
            store(module, &beam);
        }
        let otp = discover_otp_beam_files().unwrap().beam_files;
        let lists = otp.iter().find(|b| b.file_stem() == Some("lists")).unwrap();
        store("lists", lists);

        let registry = load_type_cache_registry(&layout.type_cache_dir()).unwrap();
        let mut trusted = Vec::new();
        for module in ["own", "path_dependency", "hex_dependency", "lists"] {
            assert!(registry.lookup(module, "size", 0).is_some(), "{module}");
            if registry.is_result_trusted(module) {
                trusted.push(module);
            }
        }
        assert_eq!(trusted, ["own", "lists"]);
    }

    /// BT-5186: helper beams count only while the package has `native/test/`.
    #[test]
    fn test_helper_ebin_is_only_known_while_native_test_exists() {
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        let helpers = BuildLayout::new(&root).native_test_ebin_dir();
        std::fs::create_dir_all(&helpers).unwrap();
        assert_eq!(project_test_helper_ebin_dir(&root), None, "no native/test/");
        std::fs::create_dir_all(root.join("native/test")).unwrap();
        assert_eq!(project_test_helper_ebin_dir(&root), Some(helpers.clone()));
        assert!(
            !collect_project_dependency_ebin_dirs(&root).contains(&helpers),
            "build, lint and the LSP do not scan the test helper ebin"
        );
    }

    // -----------------------------------------------------------------------
    // Runtime discovery (moved from beamtalk-cli's repl_startup)
    // -----------------------------------------------------------------------

    #[test]
    fn beam_paths_uses_correct_layout() {
        let paths = beam_paths(Path::new("/rt"));
        assert_eq!(
            paths.runtime_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_runtime/ebin")
        );
        assert_eq!(
            paths.workspace_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_workspace/ebin")
        );
        assert_eq!(
            paths.compiler_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_compiler/ebin")
        );
        assert_eq!(
            paths.cowboy_ebin,
            PathBuf::from("/rt/_build/default/lib/cowboy/ebin")
        );
        assert_eq!(
            paths.cowlib_ebin,
            PathBuf::from("/rt/_build/default/lib/cowlib/ebin")
        );
        assert_eq!(
            paths.ranch_ebin,
            PathBuf::from("/rt/_build/default/lib/ranch/ebin")
        );
        assert_eq!(
            paths.telemetry_ebin,
            PathBuf::from("/rt/_build/default/lib/telemetry/ebin")
        );
        assert_eq!(
            paths.telemetry_poller_ebin,
            PathBuf::from("/rt/_build/default/lib/telemetry_poller/ebin")
        );
        assert_eq!(
            paths.stdlib_ebin,
            PathBuf::from("/rt/apps/beamtalk_stdlib/ebin")
        );
        assert_eq!(
            paths.stdlib_erlang_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_stdlib/ebin")
        );
    }

    #[test]
    fn beam_paths_installed_layout() {
        let paths = beam_paths_for_layout(
            Path::new("/usr/local/lib/beamtalk"),
            RuntimeLayout::Installed,
        );
        assert_eq!(
            paths.runtime_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/beamtalk_runtime/ebin")
        );
        assert_eq!(
            paths.workspace_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/beamtalk_workspace/ebin")
        );
        assert_eq!(
            paths.compiler_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/beamtalk_compiler/ebin")
        );
        assert_eq!(
            paths.cowboy_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/cowboy/ebin")
        );
        assert_eq!(
            paths.cowlib_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/cowlib/ebin")
        );
        assert_eq!(
            paths.ranch_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/ranch/ebin")
        );
        assert_eq!(
            paths.telemetry_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/telemetry/ebin")
        );
        assert_eq!(
            paths.telemetry_poller_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/telemetry_poller/ebin")
        );
        assert_eq!(
            paths.stdlib_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/beamtalk_stdlib/ebin")
        );
        assert_eq!(
            paths.stdlib_erlang_ebin,
            PathBuf::from("/usr/local/lib/beamtalk/lib/beamtalk_stdlib/ebin")
        );
    }

    #[test]
    fn beam_paths_dev_uses_build_dir() {
        let paths = beam_paths_for_layout(Path::new("/rt"), RuntimeLayout::Dev);
        // Dev layout uses _build/default/lib/ for runtime/workspace/etc.
        assert_eq!(
            paths.runtime_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_runtime/ebin")
        );
        // Class beams are under apps/
        assert_eq!(
            paths.stdlib_ebin,
            PathBuf::from("/rt/apps/beamtalk_stdlib/ebin")
        );
        // Erlang module beams are under _build/
        assert_eq!(
            paths.stdlib_erlang_ebin,
            PathBuf::from("/rt/_build/default/lib/beamtalk_stdlib/ebin")
        );
    }

    /// BT-3624 regression: dev candidate 2 ("running from repo root") is
    /// built as the *relative* `PathBuf::from("runtime")`. Returning it
    /// unresolved broke `rebar3_path()`/`compile_with_rebar3()` in
    /// `beamtalk-cli`, which spawn the bundled rebar3 with
    /// `Command::current_dir(<project>/_build/dev/native)` — on Unix, a
    /// program path containing `/` resolves *after* the chdir, so
    /// `runtime/tools/rebar3` was looked up under the wrong directory. Every
    /// candidate `find_runtime_dir_with_layout` returns must be absolute.
    ///
    /// Hermetic: chdirs into a temp dir containing `runtime/rebar.config`
    /// (dev candidate 2's shape) and clears `CARGO_MANIFEST_DIR` /
    /// `BEAMTALK_RUNTIME_DIR` so candidates 1 and the env-var override (both
    /// already absolute in a `cargo test` process) can't shadow the
    /// candidate under test. Uses `#[serial(cwd)]` — same convention as
    /// `beamtalk-cli`'s `test_find_package_root_relative_path_does_not_return_empty`
    /// — to avoid racing the process-global CWD against other tests.
    #[test]
    #[serial_test::serial(cwd)]
    fn find_runtime_dir_with_layout_absolutizes_the_cwd_candidate() {
        let saved_manifest_dir = std::env::var("CARGO_MANIFEST_DIR").ok();
        // SAFETY: serialized against other `cwd`-group tests by `#[serial]`;
        // no other test in this binary reads/writes this env var.
        unsafe { std::env::remove_var("CARGO_MANIFEST_DIR") };
        // SAFETY: serialized against other `cwd`-group tests by `#[serial]`;
        // no other test in this binary reads/writes this env var.
        unsafe { std::env::remove_var("BEAMTALK_RUNTIME_DIR") };

        let temp = TempDir::new().unwrap();
        let runtime_dir = temp.path().join("runtime");
        fs::create_dir_all(&runtime_dir).unwrap();
        fs::write(runtime_dir.join("rebar.config"), "{deps, []}.").unwrap();

        let _cwd_guard = beamtalk_workspace::test_cwd::CwdGuard::enter(temp.path());
        // Read back via the OS rather than reusing `temp.path()` verbatim —
        // the two can differ when the platform's temp directory is itself a
        // symlink (e.g. macOS's `/tmp` -> `/private/tmp`).
        let expected = std::env::current_dir().unwrap().join("runtime");

        let result = find_runtime_dir_with_layout();

        if let Some(dir) = saved_manifest_dir {
            // SAFETY: restoring what was cleared above, before the guard drops.
            unsafe { std::env::set_var("CARGO_MANIFEST_DIR", dir) };
        }

        let (found, layout) = result.expect("runtime dir with rebar.config should be found");
        assert!(
            found.is_absolute(),
            "find_runtime_dir_with_layout returned a relative path: {found:?}"
        );
        assert_eq!(found, expected);
        assert_eq!(layout, RuntimeLayout::Dev);
    }

    // -----------------------------------------------------------------------
    // extract_type_specs
    // -----------------------------------------------------------------------

    #[test]
    fn is_own_native_ebin_distinguishes_native_from_dependencies() {
        assert!(is_own_native_ebin(Utf8Path::new(
            "/p/_build/dev/native/ebin"
        )));
        assert!(!is_own_native_ebin(Utf8Path::new("/p/_build/deps/x/ebin")));
        assert!(!is_own_native_ebin(Utf8Path::new(
            "/p/_build/dev/native/default/lib/x/ebin"
        )));
    }

    #[test]
    fn collected_dirs_have_exactly_the_native_ebin_as_own() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let build = root.join("_build");
        let native = build.join("dev").join("native").join("ebin");
        let path_dep = build.join("deps").join("x").join("ebin");
        let hex_dep = build
            .join("dev")
            .join("native")
            .join("default")
            .join("lib")
            .join("y")
            .join("ebin");
        for d in [&native, &path_dep, &hex_dep] {
            std::fs::create_dir_all(d).unwrap();
        }

        let dirs = collect_project_dependency_ebin_dirs(&root);
        assert_eq!(dirs.len(), 3, "all three ebin dirs collected: {dirs:?}");
        let own: Vec<_> = dirs.iter().filter(|d| is_own_native_ebin(d)).collect();
        assert_eq!(own, vec![&native], "exactly the native ebin is own");
    }

    #[test]
    fn extract_type_specs_extracts_live_on_cold_cache() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        assert!(!cache_dir.exists());

        let Some(registry) = extract_type_specs(&cache_dir, &[]).registry else {
            crate::test_helpers::test_support::skip_or_fail("OTP .beam files");
            return;
        };
        assert!(
            registry.lookup("lists", "reverse", 1).is_some(),
            "live extraction with no prior build must still find lists:reverse/1"
        );
        assert!(cache_dir.exists());
    }

    /// The specs of two modules from a shell script in place of the build worker,
    /// which runs `answer` once it has the request.
    #[cfg(unix)]
    fn specs_from_stand_in(answer: &str) -> Result<Vec<(String, String)>> {
        let mut child = std::process::Command::new("sh")
            .args(["-c", &format!("read _; {answer}")])
            .stdin(std::process::Stdio::piped())
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .expect("sh");
        let read = extract_specs_from_child(&mut child, &["a.beam".into(), "b.beam".into()]);
        child.wait().expect("wait");
        read
    }

    /// BT-7337: an older worker answers a request that it doesn't know with the
    /// error line of a compile, which this reader used to skip. Both then waited
    /// for the other for ever: the stand-ins end when their stdin closes.
    #[cfg(unix)]
    #[test]
    fn a_worker_of_another_build_is_a_runtime_mismatch() {
        for answer in [
            "echo beamtalk-compile-result-error; cat",
            "echo beamtalk-worker-protocol:2; cat",
        ] {
            let error = specs_from_stand_in(answer).expect_err(answer);
            assert!(error.is::<RuntimeMismatch>(), "{answer}: {error}");
        }
    }

    /// A reader that stops after the first module: its lines are not the whole
    /// answer. As `Ok` they made the caller cache every module after them as
    /// one without specs.
    #[cfg(unix)]
    #[test]
    fn a_reader_that_stops_early_is_an_error() {
        let stops = |end: &str| {
            specs_from_stand_in(&format!(
                "echo beamtalk-worker-protocol:1; echo 'beamtalk-specs-module:a:[]'; {end}"
            ))
        };

        let error = stops("echo 'out of memory' >&2; exit 1").expect_err("no result line");
        assert!(error.to_string().contains("out of memory"), "{error}");
        stops("echo beamtalk-specs-result-error").expect_err("the reader reported an error");
        let read = stops("echo beamtalk-specs-result-ok").expect("complete");
        assert_eq!(read.len(), 1);
    }

    /// A worker of this build refuses input that is no request to it with the error
    /// line of a compile. The stand-in ends only when its stdin closes.
    #[cfg(unix)]
    #[test]
    fn a_refused_request_is_an_error_with_its_cause() {
        let error = specs_from_stand_in(
            "echo beamtalk-worker-protocol:1; echo 'Invalid input format' >&2; \
             echo beamtalk-compile-result-error; cat",
        )
        .expect_err("refused");
        assert!(!error.is::<RuntimeMismatch>(), "{error}");
        assert!(error.to_string().contains("Invalid input"), "{error}");
    }

    #[test]
    fn extract_type_specs_no_ebin_dirs_and_no_otp_returns_none_gracefully() {
        // With no dependency ebin dirs the result depends only on OTP
        // discovery: `Some` exactly when OTP `.beam` files are found, `None`
        // (not a panic) otherwise (BT-5034).
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let otp_beams_found = discover_otp_beam_files().is_ok_and(|d| !d.beam_files.is_empty());
        let specs = extract_type_specs(&cache_dir, &[]);
        assert_eq!(specs.registry.is_some(), otp_beams_found);
        assert_eq!(specs.failures.is_empty(), otp_beams_found);
    }

    // -----------------------------------------------------------------------
    // collect_project_dependency_ebin_dirs tests
    // -----------------------------------------------------------------------

    #[test]
    fn collect_project_dependency_ebin_dirs_empty_project() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dirs = collect_project_dependency_ebin_dirs(&root);
        assert!(dirs.is_empty(), "fresh project has no dependency ebin dirs");
    }

    #[test]
    fn collect_project_dependency_ebin_dirs_finds_path_dep_ebin() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let dep_ebin = root.join("_build").join("deps").join("json").join("ebin");
        std::fs::create_dir_all(&dep_ebin).unwrap();

        let dirs = collect_project_dependency_ebin_dirs(&root);
        assert!(
            dirs.contains(&dep_ebin),
            "should find the path dependency's ebin dir: {dirs:?}"
        );
    }

    // -----------------------------------------------------------------------
    // collect_project_known_erlang_modules tests (BT-4022)
    // -----------------------------------------------------------------------

    #[test]
    fn known_erlang_modules_default_has_check_disabled() {
        let k = KnownErlangModules::default();
        assert!(!k.check_enabled());
        assert!(k.modules().is_empty());
    }

    #[test]
    fn known_erlang_modules_extend_unions_and_keeps_enablement() {
        let mut acc = KnownErlangModules::default();
        acc.extend(&KnownErlangModules::enabled(["a".to_string()].into()));
        acc.extend(&KnownErlangModules::enabled(["b".to_string()].into()));
        assert!(acc.check_enabled() && acc.contains("a") && acc.contains("b"));
        // One unavailable package disables the whole merged set.
        acc.extend(&KnownErlangModules::disabled(
            std::collections::HashSet::new(),
        ));
        assert!(!acc.check_enabled());
    }

    #[test]
    fn known_erlang_modules_extend_is_order_independent() {
        let on = KnownErlangModules::enabled(["a".to_string()].into());
        let off = KnownErlangModules::disabled(std::collections::HashSet::new());
        let mut x = KnownErlangModules::default();
        x.extend(&off);
        x.extend(&on);
        let mut y = KnownErlangModules::default();
        y.extend(&on);
        y.extend(&off);
        assert!(!x.check_enabled() && !y.check_enabled());
        assert_eq!(x, y);
    }

    /// BT-4724: every installed OTP app is covered, not just the
    /// spec-extraction subset; a project with no deps is enabled-and-small,
    /// never confused with "discovery unavailable".
    #[test]
    fn collect_known_erlang_modules_covers_installed_otp() {
        let otp = discover_otp_beam_files().unwrap_or_default();
        if !otp.discovered {
            crate::test_helpers::test_support::skip_or_fail("OTP discovery");
            return;
        }
        let dir = tempfile::tempdir().unwrap();
        let root = Utf8PathBuf::from_path_buf(dir.path().to_path_buf()).unwrap();
        let known = collect_known_erlang_modules(&root);
        assert!(known.check_enabled());
        // Only modules every OTP install has (kernel/stdlib/preloaded): split
        // distro packages may omit e.g. `public_key` or `syntax_tools`.
        for m in ["lists", "erlang", "atomics", "global", "erl_epmd", "pg"] {
            assert!(known.contains(m), "{m} should be known");
        }
        assert!(!known.contains("definitely_unknown_xyz"));
    }

    #[test]
    fn known_erlang_modules_empty_project_yields_empty_set() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        let known = collect_project_known_erlang_modules(&root);
        assert!(known.is_empty(), "fresh project knows no extra modules");
    }

    #[test]
    fn known_erlang_modules_covers_hex_dep_beams_and_native_sources() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // A rebar3 hex-dep ebin dir with a compiled `.beam` (content is
        // irrelevant — only the stem is collected, never parsed).
        let hex_ebin = root
            .join("_build")
            .join("dev")
            .join("native")
            .join("default")
            .join("lib")
            .join("telemetry")
            .join("ebin");
        std::fs::create_dir_all(&hex_ebin).unwrap();
        std::fs::write(hex_ebin.join("telemetry.beam"), b"fake beam").unwrap();
        // Non-`.beam` files in an ebin dir are ignored.
        std::fs::write(hex_ebin.join("telemetry.app"), b"{}").unwrap();

        // The package's own `native/*.erl` sources (pre-build: no ebin yet).
        let native_dir = root.join("native");
        std::fs::create_dir_all(&native_dir).unwrap();
        std::fs::write(native_dir.join("my_nif.erl"), b"-module(my_nif).").unwrap();
        // Non-`.erl` files under `native/` are ignored.
        std::fs::write(native_dir.join("notes.txt"), b"not a module").unwrap();

        let known = collect_project_known_erlang_modules(&root);
        assert!(
            known.contains("telemetry"),
            "hex-dep .beam stem should be known: {known:?}"
        );
        assert!(
            known.contains("my_nif"),
            "own native/*.erl stem should be known: {known:?}"
        );
        assert_eq!(known.len(), 2, "nothing else should be known: {known:?}");
    }

    #[test]
    fn known_erlang_modules_covers_own_compiled_native_ebin() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

        // Post-build, the package's own native code lives compiled in
        // `_build/dev/native/ebin/` — its true module names are known even
        // when the `native/` source dir is gone.
        let native_ebin = root.join("_build").join("dev").join("native").join("ebin");
        std::fs::create_dir_all(&native_ebin).unwrap();
        std::fs::write(native_ebin.join("my_nif.beam"), b"fake beam").unwrap();

        let known = collect_project_known_erlang_modules(&root);
        assert!(
            known.contains("my_nif"),
            "compiled own-native .beam stem should be known: {known:?}"
        );
    }

    #[test]
    fn test_helper_modules_cover_sources_and_ebin_but_not_project_set() {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        let src_dir = root.join("native").join("test");
        std::fs::create_dir_all(&src_dir).unwrap();
        std::fs::write(src_dir.join("src_helper.erl"), b"-module(src_helper).").unwrap();
        let ebin = root
            .join("_build")
            .join("dev")
            .join("native_test")
            .join("ebin");
        std::fs::create_dir_all(&ebin).unwrap();
        std::fs::write(ebin.join("beam_helper.beam"), b"fake beam").unwrap();

        let helpers = collect_project_test_helper_modules(&root);
        assert!(helpers.contains("src_helper") && helpers.contains("beam_helper"));
        let project = collect_project_known_erlang_modules(&root);
        assert!(
            !project.contains("src_helper") && !project.contains("beam_helper"),
            "src/ must not see test helpers: {project:?}"
        );
    }

    #[test]
    fn is_project_test_file_only_under_test_dir() {
        let root = Utf8PathBuf::from("/p");
        assert!(is_project_test_file(
            &root,
            Utf8Path::new("/p/test/a_test.bt")
        ));
        assert!(!is_project_test_file(&root, Utf8Path::new("/p/src/a.bt")));
        assert!(!is_project_test_file(
            &root,
            Utf8Path::new("/p/testing/a.bt")
        ));
    }

    #[cfg(unix)]
    #[test]
    fn is_project_test_file_resolves_symlinks() {
        let temp = TempDir::new().unwrap();
        let real = Utf8PathBuf::from_path_buf(temp.path().join("pkg")).unwrap();
        std::fs::create_dir_all(real.join("test")).unwrap();
        std::fs::write(real.join("test").join("a.bt"), b"").unwrap();
        let link = Utf8PathBuf::from_path_buf(temp.path().join("link")).unwrap();
        std::os::unix::fs::symlink(real.as_std_path(), link.as_std_path()).unwrap();
        // Root canonical, file spelled through the symlink (and vice versa).
        assert!(is_project_test_file(&real, &link.join("test").join("a.bt")));
        assert!(is_project_test_file(&link, &real.join("test").join("a.bt")));
    }

    // -----------------------------------------------------------------------
    // TypeCache tests (ADR 0075)
    // -----------------------------------------------------------------------

    /// BT-5185: a cache entry is created owner-only, and no staging file is
    /// left beside it.
    #[cfg(unix)]
    #[test]
    fn type_cache_entry_is_private_and_leaves_no_temp() {
        use std::os::unix::fs::PermissionsExt as _;
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir.clone());
        cache.store("lists", Utf8Path::new("/x/lists.beam"), 1, 0, "line");
        let entries: Vec<_> = std::fs::read_dir(&cache_dir)
            .unwrap()
            .map(|e| e.unwrap().path())
            .collect();
        assert_eq!(entries.len(), 1, "{entries:?}");
        let mode = std::fs::metadata(&entries[0]).unwrap().permissions().mode();
        assert_eq!(mode & 0o077, 0, "mode {mode:o}");
    }

    #[test]
    fn type_cache_store_and_lookup() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir);
        let beam_path = Utf8Path::new("/usr/lib/erlang/lib/stdlib/ebin/lists.beam");

        let specs_line = "beamtalk-specs-module:lists:[#{arity => 1,name => <<\"reverse\">>,params => [#{name => <<\"list\">>,type => <<\"List\">>}],return_type => <<\"List\">>}]";
        cache.store("lists", beam_path, 12345, 0, specs_line);

        // Cache hit with matching mtime
        let result = cache.lookup("lists", beam_path, 12345, 0);
        assert_eq!(result, Some(specs_line.to_string()));

        // Cache miss with different mtime (seconds)
        let result = cache.lookup("lists", beam_path, 99999, 0);
        assert!(result.is_none(), "Different mtime should be a cache miss");

        // Cache miss with different mtime (nanos only)
        let result = cache.lookup("lists", beam_path, 12345, 1);
        assert!(result.is_none(), "Different nanos should be a cache miss");

        // Cache miss for unknown module
        let maps_path = Utf8Path::new("/usr/lib/erlang/lib/stdlib/ebin/maps.beam");
        let result = cache.lookup("maps", maps_path, 12345, 0);
        assert!(result.is_none(), "Unknown module should be a cache miss");
    }

    #[test]
    fn type_cache_invalidates_on_mtime_change() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir);
        let beam_path = Utf8Path::new("/usr/lib/erlang/lib/stdlib/ebin/lists.beam");

        cache.store("lists", beam_path, 100, 0, "line1");
        assert_eq!(
            cache.lookup("lists", beam_path, 100, 0),
            Some("line1".to_string())
        );

        // Overwrite with new mtime
        cache.store("lists", beam_path, 200, 0, "line2");
        assert!(cache.lookup("lists", beam_path, 100, 0).is_none());
        assert_eq!(
            cache.lookup("lists", beam_path, 200, 0),
            Some("line2".to_string())
        );
    }

    /// A cache entry written by a *different* compiler build — same
    /// module, same `.beam` mtime, same path, but a different
    /// `mapping_stamp` — must be treated as a miss. This is the exact warm-cache
    /// scenario that matters: a `beamtalk_spec_reader.erl` mapping-logic
    /// change (e.g. widening `string()` to `String | List`) must
    /// invalidate previously-cached specs even though nothing about the
    /// `.beam` file itself changed.
    #[test]
    fn type_cache_invalidates_on_mapping_stamp_change() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir.clone());
        let beam_path = Utf8Path::new("/usr/lib/erlang/lib/stdlib/ebin/lists.beam");

        cache.store("lists", beam_path, 100, 0, "specs_line_v1");
        assert_eq!(
            cache.lookup("lists", beam_path, 100, 0),
            Some("specs_line_v1".to_string()),
            "freshly stored entry should be a hit"
        );

        // Simulate an older-build entry: rewrite the on-disk JSON with a
        // different `mapping_stamp`, keeping module/mtime/path identical —
        // i.e. everything the *old* cache key compared stays the same.
        let entry_path = TypeCache::entry_path(&cache_dir, "lists", beam_path);
        let content = std::fs::read_to_string(entry_path.as_std_path()).unwrap();
        let mut entry: serde_json::Value = serde_json::from_str(&content).unwrap();
        entry["mapping_stamp"] =
            serde_json::Value::String("an-older-compiler-builds-stamp".to_string());
        std::fs::write(entry_path.as_std_path(), entry.to_string()).unwrap();

        assert!(
            cache.lookup("lists", beam_path, 100, 0).is_none(),
            "a stale mapping_stamp must invalidate an otherwise-fresh (matching mtime) entry"
        );
    }

    #[test]
    fn type_cache_handles_empty_specs_line() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir);
        let beam_path = Utf8Path::new("/some/path/no_specs.beam");

        cache.store("no_specs", beam_path, 100, 0, "");
        assert_eq!(
            cache.lookup("no_specs", beam_path, 100, 0),
            Some(String::new())
        );
    }

    #[test]
    fn type_cache_different_paths_do_not_collide() {
        let temp = TempDir::new().unwrap();
        let cache_dir = Utf8PathBuf::from_path_buf(temp.path().join("type_cache")).unwrap();
        let cache = TypeCache::new(cache_dir);

        let path_a = Utf8Path::new("/project_a/_build/my_app.beam");
        let path_b = Utf8Path::new("/project_b/_build/my_app.beam");

        cache.store("my_app", path_a, 100, 0, "specs_from_a");
        cache.store("my_app", path_b, 100, 0, "specs_from_b");

        // Each path returns its own cached specs
        assert_eq!(
            cache.lookup("my_app", path_a, 100, 0),
            Some("specs_from_a".to_string()),
            "Path A should return its own cached specs"
        );
        assert_eq!(
            cache.lookup("my_app", path_b, 100, 0),
            Some("specs_from_b".to_string()),
            "Path B should return its own cached specs"
        );
    }

    /// A fresh project (empty local tier) resolves OTP specs via the
    /// shared tier, and the shared hit is mirrored into the local tier so the
    /// LSP and `beamtalk lint` keep finding specs in `_build/type_cache/`.
    #[test]
    fn type_cache_shared_tier_serves_and_mirrors_to_local() {
        let temp = TempDir::new().unwrap();
        let shared = Utf8PathBuf::from_path_buf(temp.path().join("shared")).unwrap();
        let beam = Utf8Path::new("/usr/lib/erlang/lib/stdlib/ebin/lists.beam");

        // A prior build in some project populates both its local tier and the
        // shared tier.
        let producer_local = Utf8PathBuf::from_path_buf(temp.path().join("producer")).unwrap();
        let producer = TypeCache::with_shared(producer_local, shared.clone());
        producer.store("lists", beam, 200, 5, "specs_for_lists");

        // A freshly cloned workspace has an empty local tier but the same shared
        // tier — the lookup still succeeds.
        let fresh_local = Utf8PathBuf::from_path_buf(temp.path().join("fresh")).unwrap();
        let consumer = TypeCache::with_shared(fresh_local.clone(), shared);
        assert_eq!(
            consumer.lookup("lists", beam, 200, 5),
            Some("specs_for_lists".to_string()),
            "shared tier should serve a fresh project's local miss"
        );

        // The shared hit was mirrored into the fresh local tier: a local-only
        // cache (no shared tier) now finds it too.
        let local_only = TypeCache::new(fresh_local);
        assert_eq!(
            local_only.lookup("lists", beam, 200, 5),
            Some("specs_for_lists".to_string()),
            "shared hit should be mirrored into the local tier for the LSP/lint"
        );
    }

    #[test]
    #[serial_test::serial(beamtalk_cache_env)]
    fn shared_otp_cache_dir_uses_env_override_and_sanitises_version() {
        let temp = TempDir::new().unwrap();
        let base = temp.path().to_string_lossy().to_string();
        // SAFETY: serialised via #[serial]; the var is removed before returning.
        unsafe {
            std::env::set_var("BEAMTALK_CACHE_DIR", &base);
        }
        let dir = shared_otp_cache_dir("27/15.0:weird");
        // SAFETY: serialised via #[serial]; restores the unset state.
        unsafe {
            std::env::remove_var("BEAMTALK_CACHE_DIR");
        }
        let dir = dir.expect("shared cache dir should resolve under the override");
        assert!(
            dir.starts_with(&base),
            "shared cache dir should honour BEAMTALK_CACHE_DIR: {dir}"
        );
        // Compare on path components, not a slash-joined string, so the
        // assertion holds on Windows (where `join` uses `\`) as well as Unix.
        let tail: Vec<&str> = dir.components().rev().take(3).map(|c| c.as_str()).collect();
        assert_eq!(
            tail,
            vec!["27-15.0-weird", "otp-specs", "beamtalk"],
            "version key should be filesystem-sanitised: {dir}"
        );
    }

    #[test]
    #[serial_test::serial(beamtalk_cache_env)]
    fn shared_otp_cache_dir_rejects_empty_version() {
        let temp = TempDir::new().unwrap();
        // SAFETY: serialised via #[serial]; the var is removed before returning.
        unsafe {
            std::env::set_var("BEAMTALK_CACHE_DIR", temp.path());
        }
        let dir = shared_otp_cache_dir("");
        // SAFETY: serialised via #[serial]; restores the unset state.
        unsafe {
            std::env::remove_var("BEAMTALK_CACHE_DIR");
        }
        assert!(dir.is_none(), "empty version must not yield a cache dir");
    }

    /// The `code:root_dir()` of the `erl` on `PATH`, via one probe — a stand-in
    /// for root location that also works behind a version-manager shim.
    fn probe_root_dir() -> Option<std::path::PathBuf> {
        let mut cmd = beamtalk_process::erl::ErlCommand::eval_probe(
            &beamtalk_process::erl::Env::from_process(),
            "io:format(\"root:~ts~n\", [code:root_dir()]), halt().",
        );
        let out = beamtalk_process::spawn_gate::output(&mut cmd).ok()?;
        let stdout = String::from_utf8_lossy(&out.stdout);
        stdout
            .lines()
            .find_map(|l| l.trim().strip_prefix("root:").map(std::path::PathBuf::from))
    }

    /// BT-5990: reading the OTP tree from disk must give exactly what the
    /// `erl` probe reports — the version key (type-spec cache key and ADR 0098
    /// provenance stamp), the known-module set and the extraction beams.
    #[test]
    fn filesystem_discovery_matches_erl_probe() {
        let Some(root) = probe_root_dir() else {
            return; // no Erlang in this test environment
        };
        // The root found without starting `erl` is the one `erl` reports, behind a
        // version manager's shim too.
        if let Some(located) = crate::otp_layout::locate_erl_root() {
            assert_eq!(
                std::fs::canonicalize(located).unwrap(),
                std::fs::canonicalize(&root).unwrap()
            );
        }
        let probed = probe_otp_installation().unwrap();
        assert!(probed.discovered, "probe must succeed when erl runs");
        let fast = discovery_from_root(&root)
            .unwrap_or_else(|| panic!("standard OTP layout not read from disk: {root:?}"));
        assert_eq!(fast.version, probed.version, "version key (cache key)");
        assert_eq!(fast.module_names, probed.module_names, "known modules");
        let sorted = |d: &OtpDiscovery| {
            let mut b = d.beam_files.clone();
            b.sort();
            b
        };
        assert_eq!(sorted(&fast), sorted(&probed), "spec-extraction beams");
        assert_eq!(probe_otp_version(), probed.version, "version-only probe");
    }

    /// `erts` must be in the OTP discovery set so `erlang.beam`
    /// (BIFs like `whereis/1`, `spawn/3`, `self/0`) gets spec extraction.
    /// `code:which(erlang)` returns `preloaded`, but the `.beam` exists in
    /// `<erts-app>/ebin/erlang.beam` with full abstract code.
    #[test]
    fn discover_otp_beam_files_includes_erts() {
        let Ok(discovery) = discover_otp_beam_files() else {
            // Skip only when `erl` cannot be spawned (test env without Erlang).
            // A successful probe that returns zero beams is a real failure and
            // is caught by the assert below.
            return;
        };
        let beams = &discovery.beam_files;
        let has_erlang = beams
            .iter()
            .any(|p| p.file_stem().is_some_and(|s| s == "erlang"));
        assert!(
            has_erlang,
            "discover_otp_beam_files must include erts/ebin/erlang.beam so BIF specs reach NativeTypeRegistry (BT-2159). Got {} beams: {:?}",
            beams.len(),
            beams
        );
        // A successful probe must also report the OTP version key
        // used to scope the shared type-spec cache.
        assert!(
            discovery.version.is_some(),
            "discover_otp_beam_files must report an OTP version key for the shared cache"
        );
    }

    #[test]
    fn extract_beam_specs_empty_input() {
        let result = extract_beam_specs(&[], Utf8Path::new("/tmp/nonexistent"));
        assert!(result.is_ok());
        let registry = result.unwrap();
        assert_eq!(registry.module_count(), 0);
    }

    #[test]
    fn beam_mtime_nonexistent() {
        let (secs, nanos) = beam_mtime(Utf8Path::new("/nonexistent/foo.beam"));
        assert_eq!(secs, 0, "Nonexistent file should return 0 seconds");
        assert_eq!(nanos, 0, "Nonexistent file should return 0 nanos");
    }

    #[test]
    fn sanitize_module_name_plain() {
        assert_eq!(sanitize_module_name("lists"), "lists");
    }

    #[test]
    fn sanitize_module_name_strips_unix_path() {
        assert_eq!(sanitize_module_name("/usr/lib/erlang/lists"), "lists");
    }

    #[test]
    fn sanitize_module_name_strips_windows_path() {
        assert_eq!(sanitize_module_name("C:\\otp\\lib\\lists"), "lists");
    }

    #[test]
    fn sanitize_module_name_strips_mixed_separators() {
        assert_eq!(sanitize_module_name("/usr/lib\\erlang/lists"), "lists");
    }

    #[test]
    fn sanitize_module_name_empty_string() {
        assert_eq!(sanitize_module_name(""), "");
    }

    #[test]
    fn discover_dependency_beam_files_empty_dirs() {
        let result = discover_dependency_beam_files(&[]);
        assert!(result.is_empty());
    }

    #[test]
    fn discover_dependency_beam_files_finds_beams() {
        let temp = TempDir::new().unwrap();
        let ebin = temp.path().join("ebin");
        fs::create_dir_all(&ebin).unwrap();
        fs::write(ebin.join("my_mod.beam"), b"fake beam").unwrap();
        fs::write(ebin.join("other.erl"), b"not a beam").unwrap();

        let ebin_path = Utf8PathBuf::from_path_buf(ebin).unwrap();
        let result = discover_dependency_beam_files(&[ebin_path]);
        assert_eq!(result.len(), 1);
        assert!(result[0].as_str().ends_with("my_mod.beam"));
    }

    #[test]
    fn discover_dependency_beam_files_skips_missing_dirs() {
        let temp = TempDir::new().unwrap();
        let nonexistent = Utf8PathBuf::from_path_buf(temp.path().join("missing")).unwrap();
        let result = discover_dependency_beam_files(&[nonexistent]);
        assert!(result.is_empty());
    }
}
