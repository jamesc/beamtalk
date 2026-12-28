// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared helpers for CLI commands.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::Env;
use beamtalk_core::file_walker::FileWalker;
use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};
use std::fs;
use std::time::SystemTime;

pub(crate) use beamtalk_cli::path_util::to_forward_slash;

/// Escape HTML special characters.
///
/// Shared by `commands/doc` and `commands/registry` — both render third-party
/// or user-supplied text into HTML and must escape the same four characters.
/// Centralised here (the shared-helpers leaf) so the two renderer modules
/// import a single definition rather than each carrying a private copy.
pub(crate) fn html_escape(s: &str) -> String {
    s.replace('&', "&amp;")
        .replace('<', "&lt;")
        .replace('>', "&gt;")
        .replace('"', "&quot;")
}

/// Collect BEAM module names from `.beam` files in a directory.
///
/// Each `.beam` file's stem is returned as a module name (e.g. `bt@my_app@counter`).
/// Only `.beam` files are considered; `.core`, `.app`, and other files are skipped.
pub(crate) fn collect_beam_module_names(ebin_dir: &Utf8Path) -> Result<Vec<String>> {
    let mut modules = Vec::new();

    if !ebin_dir.exists() {
        return Ok(modules);
    }

    for entry in fs::read_dir(ebin_dir)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to read ebin directory '{ebin_dir}'"))?
    {
        let entry = entry.into_diagnostic()?;
        let path = Utf8PathBuf::from_path_buf(entry.path())
            .map_err(|p| miette::miette!(beamtalk_process::utf8_path::not_utf8(&p)))?;

        if path.extension() == Some("beam")
            && let Some(stem) = path.file_stem()
        {
            modules.push(stem.to_string());
        }
    }

    modules.sort();
    Ok(modules)
}

/// Build the BEAM module name for a user-code file stem (`bt@<normalised-stem>`).
///
/// ADR 0016: all user-code modules use the `bt@` prefix. The stem is normalised
/// via [`beamtalk_core::ast::to_module_name`] so that e.g.
/// `my-class.bt` → `bt@my_class`.
pub(crate) fn bt_module_name_from_stem(stem: &str) -> String {
    format!("bt@{}", beamtalk_core::ast::to_module_name(stem))
}

/// Format a sorted, single-quoted Erlang atom list (`'a', 'b', …`).
///
/// Shared by `app_file` (module list in `.app` files) and `build_stdlib`
/// (module and protocol-module lists in `beamtalk_stdlib.app`). Extracted
/// here so the two call sites share one canonical definition rather than
/// carrying identical private copies (architecture-principles §6).
pub(crate) fn format_sorted_atom_list(names: &[String]) -> String {
    let mut sorted = names.to_vec();
    sorted.sort();
    sorted
        .iter()
        .map(|m| format!("'{m}'"))
        .collect::<Vec<_>>()
        .join(", ")
}

/// Build the package-qualified BEAM module name (`bt@<pkg>@<rel>`).
///
/// ADR 0026: package-mode modules use the `bt@<package>@<relative-path>` naming
/// convention, where `rel` is the `snake_case` module path relative to the package
/// source root (e.g. `"http@server"` for `src/http/server.bt`). This helper
/// centralises the format string so all three build-phase callers agree on the
/// exact shape — change one, change all.
pub(crate) fn bt_qualified_module_name(pkg: &str, rel: &str) -> String {
    format!("bt@{pkg}@{rel}")
}

/// The first two sources that derive the same Erlang module (BT-5074), as
/// `(first, second, module)`, or `None` when every module is unique.
///
/// Module names are a lossy function of the path (snake-cased and
/// case-folded), so `src/FooBar.bt` and `src/foo_bar.bt` both become
/// `bt@pkg@foo_bar`; the second compile would silently overwrite the first
/// and a class would vanish. The package build, the dependency build and the
/// stdlib build each word their own error from this one detection.
pub(crate) fn find_module_collision<'a>(
    sources: impl IntoIterator<Item = (&'a Utf8Path, &'a str)>,
) -> Option<(&'a Utf8Path, &'a Utf8Path, &'a str)> {
    let mut seen: std::collections::HashMap<&str, &Utf8Path> = std::collections::HashMap::new();
    for (file, module) in sources {
        if let Some(first) = seen.insert(module, file) {
            return Some((first, file, module));
        }
    }
    None
}

/// What a test assertion expects: a value or an error.
///
/// Shared between stdlib tests (`test_stdlib`) and doc tests (`doc_tests`).
#[derive(Debug, Clone, PartialEq)]
pub(crate) enum Expected {
    /// Match formatted result string (`_` for wildcard).
    Value(String),
    /// Match `#beamtalk_error{kind = Kind}` on error.
    Error { kind: String },
}

/// Read the modification time of a file, returning `None` on any error.
pub(super) fn mtime_of(path: &Utf8Path) -> Option<SystemTime> {
    fs::metadata(path).ok()?.modified().ok()
}

/// SHA-256 content hash of a file, as a lowercase hex string, or `None` if
/// the file cannot be read.
///
/// The source of truth for batch-build staleness checks
/// (`Pass1Cache` and `detect_changes`'s `.bt`-vs-`.beam` decision). Unlike
/// mtime, a content hash cannot be fooled by git branch switches (which
/// restore old content under a fresh mtime) or by tools that preserve or
/// backdate mtimes on write — both of which make mtime-only staleness checks
/// either spuriously rebuild (benign) or, worse, incorrectly skip a rebuild
/// (a stale `.beam`). Hashes through the shared
/// [`beamtalk_package::content_hash::sha256_hex`] leaf (itself built on
/// [`beamtalk_workspace::hex_encode`]) — no second copy of the hash or the
/// hex-encoding loop lives in this crate.
pub(super) fn content_hash_of(path: &Utf8Path) -> Option<String> {
    let bytes = fs::read(path).ok()?;
    Some(sha256_hex(&bytes))
}

/// Whether `bytes` is a whole, well-formed BEAM file (BT-5730): an IFF
/// container (`FOR1`, a 4-byte big-endian length that covers exactly the
/// rest of the file, then `BEAM`) whose chunks (4-byte id, 4-byte length,
/// data padded to 4 bytes) tile the body exactly, and which has the chunks a
/// loader needs (`Code`, and `AtU8` or `Atom`).
///
/// Used where a build would trust an output it has no recorded digest for: a
/// truncated or overwritten beam fails it even when its first 12 bytes are
/// intact. It is a structural check, not a load: a well-formed beam whose
/// code is wrong still passes, which is why recorded digests come first.
pub(crate) fn beam_is_well_formed(bytes: &[u8]) -> bool {
    // u64 throughout: a chunk length near u32::MAX must not overflow on a
    // 32-bit target.
    let be32 = |b: &[u8]| u64::from(u32::from_be_bytes([b[0], b[1], b[2], b[3]]));
    let total = bytes.len() as u64;
    if bytes.len() < 12 || &bytes[0..4] != b"FOR1" || &bytes[8..12] != b"BEAM" {
        return false;
    }
    if be32(&bytes[4..8]) != total - 8 {
        return false;
    }
    let (mut has_code, mut has_atoms) = (false, false);
    let mut pos: u64 = 12;
    while pos < total {
        if total - pos < 8 {
            return false;
        }
        // `pos + 8 <= total`, which fits in usize.
        let at = usize::try_from(pos).unwrap_or(usize::MAX);
        let id = &bytes[at..at + 4];
        let len = be32(&bytes[at + 4..at + 8]);
        let end = pos + 8 + len.div_ceil(4) * 4;
        // The last chunk's padding may be left off.
        if end > total && pos + 8 + len != total {
            return false;
        }
        has_code |= id == b"Code";
        has_atoms |= id == b"AtU8" || id == b"Atom";
        pos = end;
    }
    has_code && has_atoms
}

/// [`beam_is_well_formed`] for the file at `path`; `false` if it cannot be
/// read.
pub(crate) fn beam_file_is_well_formed(path: &Utf8Path) -> bool {
    fs::read(path).is_ok_and(|bytes| beam_is_well_formed(&bytes))
}

/// Read the beam at `path` over and over while `builds` runs, and fail with what
/// a read found instead of a whole beam (BT-7325).
#[cfg(test)]
pub(crate) fn assert_always_a_whole_beam(path: &Utf8Path, builds: impl FnOnce()) {
    use std::sync::atomic::{AtomicBool, Ordering};

    struct SetOnDrop<'a>(&'a AtomicBool);

    impl Drop for SetOnDrop<'_> {
        fn drop(&mut self) {
            self.0.store(true, Ordering::Relaxed);
        }
    }

    let read = || match fs::read(path) {
        Err(e) => Err(format!("{e:?}")),
        Ok(bytes) if beam_is_well_formed(&bytes) => Ok(()),
        Ok(bytes) => Err(format!(
            "{} bytes that are no whole beam and start with {:?}",
            bytes.len(),
            &bytes[..bytes.len().min(12)]
        )),
    };
    let done = AtomicBool::new(false);
    std::thread::scope(|scope| {
        let reader = scope.spawn(|| {
            let mut reads = 0;
            while !done.load(Ordering::Relaxed) {
                if let Err(found) = read() {
                    // Whether it is over at once tells a moment from a lost file.
                    return Err(format!(
                        "read {reads}: {found}; the next read: {:?}",
                        read()
                    ));
                }
                reads += 1;
            }
            Ok(reads)
        });
        // Stops the reader also when an assertion in `builds` fails: the scope
        // joins it before the failure can be reported.
        let stop = SetOnDrop(&done);
        builds();
        drop(stop);
        let reads = reader.join().unwrap();
        assert!(reads.expect("a read found no whole beam") > 0);
    });
}

// `beamtalk_package::content_hash::sha256_hex` is the shared leaf
// [`content_hash_of`] and [`protocol_content_hash`] both hash through (the FFI
// stub-tier fingerprint in `beamtalk_package::ffi_type_registry` uses it too).
use beamtalk_package::content_hash::sha256_hex;

/// Content hash of a protocol's *own* AST, independent of which file it came
/// from (ADR 0127 §10a; BT-3591) — used to build a class's build-graph edge
/// to each protocol its `uses:` lines name (`detect_changes`'s combined
/// cache key) and, eventually, the `uses => [{Name, Hash}]` `__beamtalk_meta`
/// entry (BT-3590/BT-3625's codegen work; not produced by this crate).
///
/// Re-unparses `protocol` into canonical source text via
/// [`beamtalk_core::unparse::unparse_module`] (wrapped in a throwaway,
/// otherwise-empty `Module`) rather than hashing the *defining file's* raw
/// content: a protocol's hash must depend only on that protocol's own
/// definition, not on unrelated content sharing its file (a doc comment
/// edit elsewhere in the file, a second protocol in the same file changing)
/// — hashing the whole file would force every one of its users to rebuild
/// on any edit to that file, not just an edit to the protocol they actually
/// use. Canonical unparse output (rather than the original source slice)
/// also means two byte-identical protocols defined with different
/// formatting/whitespace hash the same, matching this hash's only real job:
/// detecting a *semantic* change to what `uses:` would flatten in.
#[must_use]
pub(crate) fn protocol_content_hash(protocol: &beamtalk_core::ast::ProtocolDefinition) -> String {
    #[cfg(test)]
    PROTOCOL_HASHES_COMPUTED.with(|n| n.set(n.get() + 1));
    let wrapper = beamtalk_core::ast::Module {
        protocols: vec![protocol.clone()],
        ..beamtalk_core::ast::Module::new(Vec::new(), protocol.span)
    };
    sha256_hex(beamtalk_core::unparse::unparse_module(&wrapper).as_bytes())
}

// How many times `protocol_content_hash` ran on this thread, for tests that
// check a protocol is hashed once however many files use it.
#[cfg(test)]
thread_local! {
    static PROTOCOL_HASHES_COMPUTED: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// [`protocol_content_hash`] of the protocol each of `used_keys` — a file's
/// `uses:` keys
/// ([`protocol_use_key`](beamtalk_core::semantic_analysis::trait_expansion::protocol_use_key))
/// — flattens, keyed by that `uses:` key (BT-3684). The protocol is the one
/// `trait_expansion` resolves the key to
/// ([`resolve_protocol_key`](beamtalk_core::semantic_analysis::trait_expansion::resolve_protocol_key)
/// over `defs`, project first, then dependencies), including a qualifier
/// naming the current package, whose unstamped protocol has no `pkg@Name`
/// entry of its own. A key that resolves to no provision-bearing protocol has
/// nothing flattened in and gets no entry (an unknown or body-less protocol is
/// diagnosed at compile time). `current_package` is the package being built,
/// which the resolution rule needs for a qualifier naming it. `used_keys`
/// repeats a key once per file that uses it; each distinct key is hashed once.
#[must_use]
pub(crate) fn protocol_hashes<'a, D>(
    defs: &[D],
    used_keys: impl IntoIterator<Item = &'a ecow::EcoString>,
    current_package: Option<&str>,
) -> std::collections::HashMap<ecow::EcoString, String>
where
    D: Clone + Into<std::sync::Arc<beamtalk_core::ast::ProtocolDefinition>>,
{
    use beamtalk_core::semantic_analysis::trait_expansion::{
        first_wins_protocol_map, resolve_protocol_key,
    };
    let protocols = first_wins_protocol_map(defs.iter().cloned());
    used_keys
        .into_iter()
        .fold(std::collections::HashMap::new(), |mut hashes, key| {
            if !hashes.contains_key(key)
                && let Some(protocol) = resolve_protocol_key(&protocols, key, current_package)
            {
                hashes.insert(key.clone(), protocol_content_hash(protocol));
            }
            hashes
        })
}

/// Hash of the cross-file analysis surface every Pass 2 file type-checks
/// against (BT-3674, generalised in BT-4336): every pre-loaded `ClassInfo`
/// (the project's own — trait provisions already flattened in — and every
/// dependency's), and every pre-loaded `ProtocolInfo` and `AliasInfo`.
///
/// A file's diagnostics depend on these signatures, but its own source does
/// not change when a class it calls changes a return type, drops a method,
/// or stops conforming to a protocol in another file or package — so
/// `detect_changes` folds this into every file's cache key, and a
/// byte-identical dependent is re-checked instead of replaying the
/// diagnostics it had against the old signature. Method doc comments and
/// source spans are left out, so a doc edit or a line shift above a
/// declaration rebuilds just its own file. The body-derived `ClassInfo`
/// summaries (`initialize_assigns`, `has_dynamic_field_writer`, a method's
/// `primitive`/`constant_value`) stay in: other files' diagnostics and
/// codegen read them, so an edit that changes one is a signature change.
///
/// `serde_json::to_value` yields key-sorted maps (the workspace does not
/// enable `preserve_order`), so the `HashMap` fields of `ClassInfo` hash
/// deterministically; each list is sorted by `(package, name)` so input
/// order does not matter either. Empty string when there is nothing
/// cross-file to check against, which leaves every file's key untouched.
#[must_use]
pub(crate) fn analysis_surface_hash(
    class_infos: &[beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo],
    protocol_infos: &[beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo],
    alias_infos: &[beamtalk_core::semantic_analysis::AliasInfo],
) -> String {
    if class_infos.is_empty() && protocol_infos.is_empty() && alias_infos.is_empty() {
        return String::new();
    }
    let mut classes: Vec<_> = class_infos.iter().map(signature_only_class_info).collect();
    classes.sort_by(|a, b| (&a.package, &a.name).cmp(&(&b.package, &b.name)));
    let mut protocols: Vec<_> = protocol_infos.iter().map(protocol_surface_value).collect();
    protocols.sort_by_key(|p| (p["package"].to_string(), p["name"].to_string()));
    let mut aliases: Vec<_> = alias_infos.iter().map(alias_surface_value).collect();
    aliases.sort_by_key(ToString::to_string);
    surface_hash_of(serde_json::to_value(&classes).map(|classes| {
        serde_json::json!({
            "classes": classes,
            "protocols": protocols,
            "aliases": aliases,
        })
    }))
}

/// A `ClassInfo` as the analysis surface sees it: method doc comments dropped
/// (spans are not part of `ClassInfo`).
pub(crate) fn signature_only_class_info(
    info: &beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo,
) -> beamtalk_core::semantic_analysis::class_hierarchy::ClassInfo {
    let mut info = info.clone();
    for method in info.methods.iter_mut().chain(info.class_methods.iter_mut()) {
        method.doc = None;
    }
    info
}

/// The surface-relevant shape of one protocol, shared by the package-wide
/// [`analysis_surface_hash`] and the per-name hashes of `build::surface_key`.
pub(crate) fn protocol_surface_value(
    p: &beamtalk_core::semantic_analysis::protocol_registry::ProtocolInfo,
) -> serde_json::Value {
    let requirements = |reqs: &[beamtalk_core::semantic_analysis::protocol_registry::ProtocolMethodRequirement]| {
        reqs.iter()
            .map(|r| {
                let text = |t: &Option<beamtalk_core::semantic_analysis::class_hierarchy::DeclaredType>| t.as_ref().map(ToString::to_string);
                let param_types: Vec<Option<String>> = r.param_types.iter().map(text).collect();
                serde_json::json!([r.selector.as_str(), r.arity, text(&r.return_type), param_types])
            })
            .collect::<Vec<_>>()
    };
    serde_json::json!({
        "package": p.package.as_deref(),
        "name": p.name.as_str(),
        "type_params": p.type_params,
        "methods": requirements(&p.methods),
        "class_methods": requirements(&p.class_methods),
        "provided": requirements(&p.provided),
    })
}

/// The surface-relevant shape of one type alias (see [`protocol_surface_value`]).
pub(crate) fn alias_surface_value(
    a: &beamtalk_core::semantic_analysis::AliasInfo,
) -> serde_json::Value {
    serde_json::json!([
        a.package.as_deref(),
        a.name.as_str(),
        a.annotation.type_name().as_str(),
        a.is_internal,
    ])
}

/// Hash a serialized class surface. A serialization failure must not collapse
/// to a constant hash (that would silently disable invalidation), so it falls
/// back to a per-call-unique value that forces every file to rebuild.
fn surface_hash_of(value: serde_json::Result<serde_json::Value>) -> String {
    match value {
        Ok(v) => sha256_hex(v.to_string().as_bytes()),
        Err(e) => {
            tracing::warn!(
                "could not serialize the cross-file analysis surface ({e}); \
                 rebuilding all files this build"
            );
            let nanos = SystemTime::now()
                .duration_since(SystemTime::UNIX_EPOCH)
                .map_or(0, |d| d.as_nanos());
            sha256_hex(format!("unserializable-surface-{nanos}").as_bytes())
        }
    }
}

/// [`content_hash_of`] for every file in `paths`, keyed by path string.
///
/// A single build hashes each source file's content in more than
/// one place — Pass 1's staleness check and cache-entry rebuild
/// (`build_cache::partition_files` / the entries `incremental_build_class_module_index` writes),
/// and Pass 2's `.beam` staleness check (`detect_changes`). Computing every
/// file's hash once here and threading the map through those call sites
/// (rather than each calling [`content_hash_of`] independently) keeps a
/// build to one content-hash pass per file instead of two or three — the
/// difference between a `stat()` and hashing full file contents is real, and
/// The acceptance criteria specifically call out "no measurable
/// regression in warm no-op build time". Files that can't be read are
/// omitted, matching [`content_hash_of`]'s `None`-on-error behaviour —
/// callers already treat a missing hash as "must recompute".
pub(super) fn content_hashes_of(
    paths: &[Utf8PathBuf],
) -> std::collections::HashMap<String, String> {
    paths
        .iter()
        .filter_map(|p| content_hash_of(p).map(|h| (p.as_str().to_string(), h)))
        .collect()
}

/// Set the Unix executable bit (mode `0o755`) on `path`.
///
/// No-op on non-Unix platforms, which have no POSIX executable bit.
#[cfg(unix)]
pub(crate) fn set_executable_bit(path: &std::path::Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let mut perms = fs::metadata(path)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to stat '{}'", path.display()))?
        .permissions();
    perms.set_mode(0o755);
    fs::set_permissions(path, perms)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to set the executable bit on '{}'", path.display()))
}

/// Set the Unix executable bit; no-op on non-Unix platforms.
#[cfg(not(unix))]
#[allow(clippy::unnecessary_wraps)] // shares its signature with the `unix` fallible variant
pub(crate) fn set_executable_bit(_path: &std::path::Path) -> Result<()> {
    Ok(())
}

/// Find the project root by requiring a `beamtalk.toml` in the current directory.
///
/// Returns the current working directory as a [`Utf8PathBuf`] if a manifest is
/// present, or an error telling the user to run from a Beamtalk project root.
pub(crate) fn find_project_root() -> Result<Utf8PathBuf> {
    let cwd = std::env::current_dir()
        .into_diagnostic()
        .wrap_err("Failed to determine current directory")?;

    let project_root = Utf8PathBuf::from_path_buf(cwd)
        .map_err(|p| miette::miette!(beamtalk_process::utf8_path::not_utf8(&p)))?;

    let manifest_path = project_root.join("beamtalk.toml");
    if !manifest_path.exists() {
        miette::bail!(
            "No beamtalk.toml found in current directory.\n  \
             Run this command from a Beamtalk project root, or create one with `beamtalk new`."
        );
    }

    Ok(project_root)
}

/// Write `contents` to `path` atomically: stage in a sibling temp file keyed
/// by `tmp_prefix`, then rename into place (atomic on the same filesystem).
/// Creates the parent directory if it is missing. Not private: the file keeps
/// the mode of the one it replaces. See [`write_atomic_file`].
///
/// Shared by `commands/build_stamp` and `commands/deps/snapshot` — both use
/// the same two-step stage-then-rename pattern and differ only in the prefix
/// string they pass (`.beamtalk-stamp.` vs `.beamtalk-dep-graph.`), which
/// keeps temp files identifiable by domain when debugging a partial build.
/// Also the writer for source files and manifests (`beamtalk fmt`,
/// `beamtalk.toml`, the lockfile).
pub(crate) fn write_atomic(
    path: &Utf8Path,
    contents: &str,
    tmp_prefix: &str,
) -> std::io::Result<()> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    write_atomic_file(path.as_std_path(), contents.as_bytes(), tmp_prefix, false)
}

/// Atomic (temp file + rename, no `fsync`) write of a regenerable build output
/// (cache sidecar, `.app`, corpus file), skipped when `path` already holds
/// exactly `contents`. A concurrent reader sees the whole old or new file; after
/// a power loss the next build simply regenerates it, so the two `fsync`s
/// [`write_atomic`] pays would only slow every build (BT-5075).
pub(crate) fn write_atomic_if_changed(
    path: &Utf8Path,
    contents: &str,
    tmp_prefix: &str,
) -> std::io::Result<()> {
    if fs::read(path).is_ok_and(|existing| existing == contents.as_bytes()) {
        return Ok(());
    }
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }
    write_atomic_impl(
        path.as_std_path(),
        contents.as_bytes(),
        tmp_prefix,
        false,
        false,
    )
}

/// The one atomic file write for the CLI (BT-5017): stage the bytes in a
/// unique sibling temp file, `fsync` it, rename it over `path`, then
/// best-effort `fsync` the directory so the rename itself survives a power
/// loss. A crash or a concurrent reader therefore sees the whole old file or
/// the whole new one, never a truncated or empty file, and the temp file is
/// removed on any failure. A symlink at `path` is written through: its target
/// is replaced and the link stays.
///
/// The temp name carries the pid and a per-process counter, so concurrent
/// builders and two writers in one process never share a staging file. The
/// final rename is the accepted last-write-wins race (ADR 0098 §1).
///
/// `private` creates the file owner-only (0600 on Unix, tightening a more
/// permissive file it replaces) for workspace files that hold secrets or are
/// read by sibling tools; otherwise the new file takes the mode of the one it
/// replaces, so a script's executable bit survives a rewrite. The parent
/// directory must exist: callers that want it created use [`write_atomic`].
/// The fsyncs cost a few milliseconds, which is fine for these one-shot CLI
/// writes (none is on a per-keystroke path).
pub(crate) fn write_atomic_file(
    path: &std::path::Path,
    contents: &[u8],
    tmp_prefix: &str,
    private: bool,
) -> std::io::Result<()> {
    write_atomic_impl(path, contents, tmp_prefix, private, true)
}

/// Name of the staging file [`write_atomic_file`] renames into place.
fn atomic_temp_name(tmp_prefix: &str, pid: u32, counter: u64) -> String {
    format!("{tmp_prefix}{pid}.{counter}.tmp")
}

/// The pid in a name made by [`atomic_temp_name`] with a `.beamtalk-<what>.`
/// prefix, the form every build output uses; `None` for any other name.
pub(crate) fn atomic_temp_writer(name: &str) -> Option<u32> {
    let (rest, counter) = name.strip_suffix(".tmp")?.rsplit_once('.')?;
    let (prefix, pid) = rest.rsplit_once('.')?;
    if !prefix.starts_with(".beamtalk-") || !is_decimal(counter) || !is_decimal(pid) {
        return None;
    }
    pid.parse().ok()
}

/// Whether `text` is one or more ASCII digits (`parse` also takes a sign).
pub(crate) fn is_decimal(text: &str) -> bool {
    !text.is_empty() && text.bytes().all(|b| b.is_ascii_digit())
}

/// [`write_atomic_file`] with `durable` choosing whether to `fsync` the file
/// and its directory. Without it a reader still sees the whole old or new file,
/// but a power loss may leave the old content or an empty file.
fn write_atomic_impl(
    path: &std::path::Path,
    contents: &[u8],
    tmp_prefix: &str,
    private: bool,
    durable: bool,
) -> std::io::Result<()> {
    use std::io::Write as _;
    use std::sync::atomic::{AtomicU64, Ordering};
    static COUNTER: AtomicU64 = AtomicU64::new(0);

    let target = if fs::symlink_metadata(path).is_ok_and(|m| m.file_type().is_symlink()) {
        fs::canonicalize(path)?
    } else {
        path.to_path_buf()
    };
    let tmp = target.with_file_name(atomic_temp_name(
        tmp_prefix,
        std::process::id(),
        COUNTER.fetch_add(1, Ordering::Relaxed),
    ));

    let staged = (|| {
        let mut options = fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        if private {
            use std::os::unix::fs::OpenOptionsExt as _;
            options.mode(0o600);
        }
        let mut file = options.open(&tmp)?;
        file.write_all(contents)?;
        if !private && let Ok(existing) = fs::metadata(&target) {
            file.set_permissions(existing.permissions())?;
        }
        if durable {
            file.sync_all()?;
        }
        drop(file);
        fs::rename(&tmp, &target)
    })();
    if let Err(e) = staged {
        let _ = fs::remove_file(&tmp);
        return Err(e);
    }
    #[cfg(unix)]
    if durable && let Some(dir) = target.parent() {
        // Best effort: the data is already durable; this only persists the rename.
        let _ = fs::File::open(dir).and_then(|d| d.sync_all());
    }
    Ok(())
}

/// Where a corpus-compiling command (`build-stdlib`, `test-stdlib`, `test`)
/// should write its `.core` files, and how to clean that directory up
/// afterwards.
///
/// Normally these commands only need `.core` files as a throwaway
/// intermediate on the way to `.beam`, so the default is an auto-cleaned
/// temp directory. BT-3509's corpus `.core` diff harness (`just core-diff`;
/// see `docs/development/testing-strategy.md` § Corpus `.core` diff
/// harness) is the only consumer that needs them to outlive the compiling
/// process, and it asks for that via `BEAMTALK_CORE_SNAPSHOT_DIR` — sharing
/// this one resolver rather than each of the three call sites growing its
/// own copy of the "check the env var, else make a tempdir" branch
/// (AGENTS.md's no-duplicate-implementations rule).
///
/// The same harness can also ask for *snapshot-only* mode via
/// `BEAMTALK_CORE_SNAPSHOT_ONLY=1` (BT-3887): it only ever reads the
/// `.core` files, so once every one of them is written the command returns
/// early instead of going on to compile `.beam`, write `.app`/generated
/// sources, and run the compiled tests — see [`CoreOutputDir::snapshot_only`].
pub(crate) enum CoreOutputDir {
    /// Deleted when dropped. Never read — held only for its `Drop` impl, so
    /// every caller binds it (`let (dir, _guard) = ...`) rather than letting
    /// it drop immediately.
    Temp(#[allow(dead_code)] tempfile::TempDir),
    /// Left on disk for the harness to read after this process exits.
    Persistent {
        /// `BEAMTALK_CORE_SNAPSHOT_ONLY=1` was set alongside the directory.
        snapshot_only: bool,
    },
}

impl CoreOutputDir {
    /// Whether the caller should stop as soon as every `.core` file is
    /// written (`BEAMTALK_CORE_SNAPSHOT_ONLY=1`, BT-3887).
    ///
    /// Each corpus-compiling command checks this right after its last
    /// `.core` write and before its first `.beam`/test-execution step, so
    /// the set of `.core` files a snapshot-only run leaves behind is
    /// identical to a full run's (the `core-diff-snapshot` recipe's `MODE`
    /// parameter exists to re-verify that). Only ever `true` for
    /// [`CoreOutputDir::Persistent`]: the resolver rejects the flag without
    /// a snapshot directory, since there'd be nothing to keep.
    pub(crate) fn snapshot_only(&self) -> bool {
        match self {
            Self::Temp(_) => false,
            Self::Persistent { snapshot_only } => *snapshot_only,
        }
    }
}

/// Name of the snapshot-only opt-in env var, read by [`core_output_dir`].
const CORE_SNAPSHOT_ONLY_VAR: &str = "BEAMTALK_CORE_SNAPSHOT_ONLY";

/// Parses `BEAMTALK_CORE_SNAPSHOT_ONLY`'s raw value (`None` = unset).
///
/// Only `1` opts in; unset, empty and `0` opt out; anything else is an error
/// rather than a silent "off", and so is opting in without
/// `BEAMTALK_CORE_SNAPSHOT_DIR` (`have_snapshot_dir`) — a snapshot-only run
/// whose `.core` files then land in an auto-deleted tempdir would be a
/// no-op that *looks* like it worked. Pure (takes the value rather than
/// reading the environment) so it can be unit-tested without mutating
/// process-wide env state under a parallel test runner.
fn parse_snapshot_only(value: Option<&std::ffi::OsStr>, have_snapshot_dir: bool) -> Result<bool> {
    let snapshot_only = match value.map(std::ffi::OsStr::to_str) {
        None | Some(Some("" | "0")) => false,
        Some(Some("1")) => true,
        Some(other) => miette::bail!(
            "{CORE_SNAPSHOT_ONLY_VAR} must be `1` (on) or `0`/unset (off), got {}",
            other.map_or_else(|| "a non-UTF-8 value".to_owned(), |s| format!("`{s}`"))
        ),
    };
    if snapshot_only && !have_snapshot_dir {
        miette::bail!(
            "{CORE_SNAPSHOT_ONLY_VAR}=1 requires BEAMTALK_CORE_SNAPSHOT_DIR: snapshot-only mode \
             stops once the .core files are written, so they must be kept somewhere"
        );
    }
    Ok(snapshot_only)
}

/// Resolves a [`CoreOutputDir`] and its path.
///
/// Bind the returned guard even where its value is never read directly
/// (`let (dir, _guard) = core_output_dir()?;`) — dropping it early deletes a
/// temp directory a caller is still writing into.
pub(crate) fn core_output_dir(env: &Env) -> Result<(Utf8PathBuf, CoreOutputDir)> {
    let snapshot_dir = env.var_os("BEAMTALK_CORE_SNAPSHOT_DIR");
    let snapshot_only =
        parse_snapshot_only(env.var_os(CORE_SNAPSHOT_ONLY_VAR), snapshot_dir.is_some())?;
    if let Some(dir) = snapshot_dir {
        // `var_os`, checked for presence the same way `build_stdlib.rs`'s
        // `want_core_snapshot` does — and, unlike `env::var`, one that
        // fails loudly (not a silent fall-through to the temp-dir branch
        // below) if the value isn't valid UTF-8, so the two checks can
        // never disagree about whether a snapshot was requested.
        let path = Utf8PathBuf::from_path_buf(std::path::PathBuf::from(dir)).map_err(|p| {
            miette::miette!(
                "BEAMTALK_CORE_SNAPSHOT_DIR is not valid UTF-8: {}",
                p.display()
            )
        })?;
        fs::create_dir_all(&path)
            .into_diagnostic()
            .wrap_err_with(|| format!("Failed to create '{path}'"))?;
        return Ok((path, CoreOutputDir::Persistent { snapshot_only }));
    }

    let temp_dir = tempfile::tempdir()
        .into_diagnostic()
        .wrap_err("Failed to create temporary directory")?;
    let path = Utf8PathBuf::from_path_buf(temp_dir.path().to_path_buf())
        .map_err(|p| miette::miette!(beamtalk_process::utf8_path::not_utf8(&p)))?;
    Ok((path, CoreOutputDir::Temp(temp_dir)))
}

/// Find the byte position of `// =>` in `line`, skipping occurrences inside
/// double-quoted string literals.
///
/// Returns `None` if no unquoted `// =>` is present.
///
/// Shared between `doc_tests` (inline-assertion splitting) and `test_docs`
/// (normalize-inline-assertions pre-processing) — both need string-aware
/// `// =>` detection on the same family of Beamtalk source lines.
pub(crate) fn find_assertion_marker_pos(line: &str) -> Option<usize> {
    let bytes = line.as_bytes();
    let len = bytes.len();
    let marker = b"// =>";
    let marker_len = marker.len();
    let mut i = 0;
    let mut in_string = false;

    while i < len {
        if in_string {
            if bytes[i] == b'\\' {
                i += 2; // skip escaped character (e.g. \" inside a string)
                continue;
            } else if bytes[i] == b'"' {
                in_string = false;
            }
            i += 1;
        } else if bytes[i] == b'"' {
            in_string = true;
            i += 1;
        } else if i + marker_len <= len && &bytes[i..i + marker_len] == marker {
            return Some(i);
        } else {
            i += 1;
        }
    }
    None
}

/// Find files matching the given extensions in a path.
///
/// - If `path` is a file, validates it has one of the given extensions and returns it.
/// - If `path` is a directory, returns all matching files directly inside it (sorted).
/// - If `path` does not exist, returns an error.
///
/// This is a **non-recursive** scan. For recursive directory walking, use
/// [`FileWalker`](beamtalk_core::file_walker::FileWalker) directly.
pub fn find_files(path: &Utf8Path, extensions: &[&str]) -> Result<Vec<Utf8PathBuf>> {
    FileWalker::new()
        .extensions(extensions)
        .recursive(false)
        .walk(path)
}

/// Register a SIGINT handler that sets the returned flag, alongside any other
/// handler already installed (e.g. rustyline's). Callers poll and reset the
/// flag to interrupt a running evaluation.
///
/// On Windows the console's own Ctrl-C event sets the flag too (BT-5971): signal-hook
/// reaches it only through the C runtime's `signal`, which the release `beamtalk.exe`
/// never saw fire on a pseudo console.
pub(crate) fn sigint_flag() -> std::sync::Arc<std::sync::atomic::AtomicBool> {
    let flag = std::sync::Arc::new(std::sync::atomic::AtomicBool::new(false));
    #[cfg(windows)]
    console_ctrl_c::register(&flag);
    let _ = signal_hook::flag::register(signal_hook::consts::SIGINT, std::sync::Arc::clone(&flag));
    flag
}

/// The Windows console's Ctrl-C event, taken directly with `SetConsoleCtrlHandler`.
#[cfg(windows)]
mod console_ctrl_c {
    use std::sync::atomic::{AtomicBool, Ordering};
    use std::sync::{Arc, Mutex, Once, PoisonError};

    use windows_sys::Win32::System::Console::{CTRL_C_EVENT, SetConsoleCtrlHandler};

    /// Every flag [`register`] was given; the handler sets them all.
    static FLAGS: Mutex<Vec<Arc<AtomicBool>>> = Mutex::new(Vec::new());
    static INSTALL: Once = Once::new();

    /// Runs on a thread the system starts for the event.
    unsafe extern "system" fn on_ctrl(ctrl_type: u32) -> i32 {
        if ctrl_type != CTRL_C_EVENT {
            return 0;
        }
        for flag in FLAGS.lock().unwrap_or_else(PoisonError::into_inner).iter() {
            flag.store(true, Ordering::SeqCst);
        }
        1
    }

    pub(super) fn register(flag: &Arc<AtomicBool>) {
        FLAGS
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(Arc::clone(flag));
        INSTALL.call_once(|| {
            // SAFETY: plain Win32 calls with a handler that has the required signature.
            // `(None, 0)` clears an "ignore Ctrl-C" setting inherited from the parent.
            unsafe {
                SetConsoleCtrlHandler(None, 0);
                SetConsoleCtrlHandler(Some(on_ctrl), 1);
            }
        });
    }
}

#[cfg(test)]
pub(crate) mod tests {
    use super::*;
    use std::ffi::OsStr;
    use std::fs;

    // --- beam_is_well_formed (BT-5730) ---

    /// The smallest container [`beam_is_well_formed`] accepts: an `AtU8`
    /// chunk (5 bytes, so padded) and a `Code` chunk.
    pub(crate) fn minimal_beam() -> Vec<u8> {
        let mut body = b"BEAM".to_vec();
        for (id, data) in [(b"AtU8", &b"\0\0\0\x01m"[..]), (b"Code", &[0u8; 8][..])] {
            body.extend_from_slice(id);
            body.extend_from_slice(&u32::try_from(data.len()).unwrap().to_be_bytes());
            body.extend_from_slice(data);
            body.resize(body.len().div_ceil(4) * 4, 0);
        }
        let mut beam = b"FOR1".to_vec();
        beam.extend_from_slice(&u32::try_from(body.len()).unwrap().to_be_bytes());
        beam.extend_from_slice(&body);
        beam
    }

    #[test]
    fn beam_is_well_formed_accepts_a_whole_container() {
        assert!(beam_is_well_formed(&minimal_beam()));
    }

    #[test]
    fn beam_is_well_formed_rejects_truncation_and_damage() {
        let beam = minimal_beam();
        // Truncated anywhere, header intact.
        for cut in 12..beam.len() {
            assert!(!beam_is_well_formed(&beam[..cut]), "cut at {cut}");
        }
        // Extended past the length the header records.
        let mut longer = beam.clone();
        longer.extend_from_slice(&[0; 4]);
        assert!(!beam_is_well_formed(&longer));
        // A chunk length that runs past the end.
        let mut overrun = beam.clone();
        overrun[16..20].copy_from_slice(&u32::MAX.to_be_bytes());
        assert!(!beam_is_well_formed(&overrun));
        // No Code chunk.
        let mut no_code = beam.clone();
        let code = no_code.windows(4).position(|w| w == b"Code").unwrap();
        no_code[code..code + 4].copy_from_slice(b"Junk");
        assert!(!beam_is_well_formed(&no_code));
        assert!(!beam_is_well_formed(b"garbage"));
    }

    /// A real beam from the installed OTP passes, and fails once truncated.
    /// `parallel(cwd)`: `erl` does not boot in a directory that a
    /// `#[serial(cwd)]` test has deleted, and this test would then check nothing.
    #[test]
    #[serial_test::parallel(cwd)]
    fn beam_is_well_formed_accepts_a_real_otp_beam() {
        let Ok(out) =
            beamtalk_process::erl::ErlCommand::probe(&beamtalk_cli::env::Env::from_process())
                .args([
                    "-noshell",
                    "-eval",
                    "io:format(\"~s\", [code:which(lists)]), halt().",
                ])
                .output()
        else {
            return;
        };
        let path = String::from_utf8_lossy(&out.stdout).into_owned();
        let Ok(bytes) = fs::read(&path) else {
            return;
        };
        assert!(beam_is_well_formed(&bytes), "{path}");
        assert!(!beam_is_well_formed(&bytes[..bytes.len() - 100]));
    }

    #[test]
    fn atomic_temp_writer_reads_back_the_pid_of_a_staging_name() {
        assert_eq!(
            atomic_temp_writer(&atomic_temp_name(".beamtalk-dep-graph.", 4711, 12)),
            Some(4711)
        );
        for other in [
            ".beamtalk-stamp.json",
            ".beamtalk-stamp.4711.tmp",
            ".beamtalk-stamp.+4711.0.tmp",
            ".beamtalk-stamp.4711.x.tmp",
            "notes.4711.0.tmp",
        ] {
            assert_eq!(atomic_temp_writer(other), None, "{other}");
        }
    }

    // --- write_atomic_file (BT-5017) ---

    #[test]
    fn write_atomic_file_replaces_content_and_leaves_no_temp() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("out.txt");
        fs::write(&path, "old").unwrap();
        write_atomic_file(&path, b"new", ".t.", false).unwrap();
        assert_eq!(fs::read_to_string(&path).unwrap(), "new");
        let names: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .collect();
        assert_eq!(names, [OsStr::new("out.txt")]);
    }

    /// The old in-place `fs::write` truncated the file first, so a crash
    /// mid-write left it empty or short. A staged write swaps in a new inode
    /// and never touches the old one until the rename.
    #[cfg(unix)]
    #[test]
    fn write_atomic_file_swaps_inode_instead_of_truncating_in_place() {
        use std::os::unix::fs::MetadataExt;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("out.txt");
        fs::write(&path, "old").unwrap();
        let before = fs::metadata(&path).unwrap().ino();
        write_atomic_file(&path, b"new", ".t.", false).unwrap();
        assert_ne!(fs::metadata(&path).unwrap().ino(), before);
    }

    #[test]
    fn write_atomic_file_failure_keeps_old_file_and_cleans_temp() {
        let dir = tempfile::tempdir().unwrap();
        // The target is a non-empty directory, so the final rename fails.
        let path = dir.path().join("target");
        fs::create_dir(&path).unwrap();
        fs::write(path.join("child"), "x").unwrap();
        assert!(write_atomic_file(&path, b"new", ".t.", false).is_err());
        assert!(path.join("child").exists());
        let leftovers: Vec<_> = fs::read_dir(dir.path())
            .unwrap()
            .map(|e| e.unwrap().file_name())
            .filter(|n| n != "target")
            .collect();
        assert!(leftovers.is_empty(), "temp file left behind: {leftovers:?}");
    }

    #[cfg(unix)]
    #[test]
    fn write_atomic_file_keeps_existing_mode_and_private_forces_0600() {
        use std::os::unix::fs::PermissionsExt;
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("script.sh");
        fs::write(&path, "old").unwrap();
        fs::set_permissions(&path, fs::Permissions::from_mode(0o755)).unwrap();
        write_atomic_file(&path, b"new", ".t.", false).unwrap();
        assert_eq!(
            fs::metadata(&path).unwrap().permissions().mode() & 0o777,
            0o755
        );

        // Private: tightens an over-permissive existing file.
        let secret = dir.path().join("secret");
        fs::write(&secret, "old").unwrap();
        fs::set_permissions(&secret, fs::Permissions::from_mode(0o644)).unwrap();
        write_atomic_file(&secret, b"new", ".t.", true).unwrap();
        assert_eq!(
            fs::metadata(&secret).unwrap().permissions().mode() & 0o777,
            0o600
        );
    }

    #[cfg(unix)]
    #[test]
    fn write_atomic_file_writes_through_a_symlink() {
        let dir = tempfile::tempdir().unwrap();
        let real = dir.path().join("real.bt");
        let link = dir.path().join("link.bt");
        fs::write(&real, "old").unwrap();
        std::os::unix::fs::symlink(&real, &link).unwrap();
        write_atomic_file(&link, b"new", ".t.", false).unwrap();
        assert!(
            fs::symlink_metadata(&link)
                .unwrap()
                .file_type()
                .is_symlink()
        );
        assert_eq!(fs::read_to_string(&real).unwrap(), "new");
    }

    #[test]
    fn write_atomic_file_does_not_create_missing_parent() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("missing").join("out.txt");
        assert!(write_atomic_file(&path, b"x", ".t.", true).is_err());
        assert!(!dir.path().join("missing").exists());
    }

    #[test]
    fn snapshot_only_is_off_when_unset_empty_or_zero() {
        for value in [None, Some(""), Some("0")] {
            let value = value.map(OsStr::new);
            assert!(!parse_snapshot_only(value, true).unwrap());
            assert!(!parse_snapshot_only(value, false).unwrap());
        }
    }

    #[test]
    fn snapshot_only_is_on_for_one_with_a_snapshot_dir() {
        assert!(parse_snapshot_only(Some(OsStr::new("1")), true).unwrap());
    }

    #[test]
    fn snapshot_only_without_a_snapshot_dir_is_an_error() {
        let err = parse_snapshot_only(Some(OsStr::new("1")), false).unwrap_err();
        assert!(
            err.to_string()
                .contains("requires BEAMTALK_CORE_SNAPSHOT_DIR"),
            "{err}"
        );
    }

    #[test]
    fn snapshot_only_rejects_any_other_value_rather_than_ignoring_it() {
        for value in ["true", "yes", "2"] {
            let err = parse_snapshot_only(Some(OsStr::new(value)), true).unwrap_err();
            assert!(err.to_string().contains(value), "{err}");
        }
    }

    #[test]
    fn temp_core_output_dir_is_never_snapshot_only() {
        let temp = tempfile::tempdir().unwrap();
        assert!(!CoreOutputDir::Temp(temp).snapshot_only());
        assert!(
            CoreOutputDir::Persistent {
                snapshot_only: true
            }
            .snapshot_only()
        );
    }

    #[test]
    fn protocol_hashes_hashes_a_protocol_used_by_many_files_once() {
        let (module, _) =
            beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(
                "Protocol define: Greetable\n  name -> String\n\n  greet -> String => self name\n",
            ));
        let used: Vec<ecow::EcoString> = ["Greetable", "my_app@Greetable", "Greetable", "Unknown"]
            .into_iter()
            .cycle()
            .take(40)
            .map(Into::into)
            .collect();
        let before = PROTOCOL_HASHES_COMPUTED.with(std::cell::Cell::get);

        let hashes = protocol_hashes(&module.protocols, &used, None);

        let computed = PROTOCOL_HASHES_COMPUTED.with(std::cell::Cell::get) - before;
        assert_eq!(computed, 2, "one hash per distinct resolvable key");
        assert_eq!(hashes.len(), 2, "`Unknown` resolves to no protocol");
        assert_eq!(hashes["Greetable"], hashes["my_app@Greetable"]);
    }

    #[test]
    fn protocol_hashes_follows_the_flatteners_rule_for_a_qualifier_naming_another_package() {
        let (module, _) =
            beamtalk_core::source_analysis::parse(beamtalk_core::source_analysis::lex_with_eof(
                "Protocol define: Greetable\n  name -> String\n\n  greet -> String => self name\n",
            ));
        let used: Vec<ecow::EcoString> =
            vec!["my_app@Greetable".into(), "gretable@Greetable".into()];

        let hashes = protocol_hashes(&module.protocols, &used, Some("my_app"));

        assert!(hashes.contains_key("my_app@Greetable"));
        assert!(
            !hashes.contains_key("gretable@Greetable"),
            "a qualifier naming another package must not hash the project's own protocol"
        );
    }

    #[test]
    fn surface_hash_of_error_is_not_constant_null_hash() {
        let err = serde_json::from_str::<serde_json::Value>("{").unwrap_err();
        let h = super::surface_hash_of(Err(err));
        assert_ne!(h, super::sha256_hex(b"null"));
        assert!(!h.is_empty());
    }

    #[test]
    fn test_content_hash_of_stable_for_same_content() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("a.bt");
        fs::write(&file, "counter := [0].").unwrap();

        let hash1 = content_hash_of(&file).unwrap();
        let hash2 = content_hash_of(&file).unwrap();
        assert_eq!(
            hash1, hash2,
            "hashing the same content must be deterministic"
        );
        assert_eq!(hash1.len(), 64, "SHA-256 hex digest is 64 chars");
    }

    #[test]
    fn test_content_hash_of_changes_with_content() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("a.bt");

        fs::write(&file, "counter := [0].").unwrap();
        let hash_a = content_hash_of(&file).unwrap();

        fs::write(&file, "counter := [1].").unwrap();
        let hash_b = content_hash_of(&file).unwrap();

        assert_ne!(hash_a, hash_b, "different content must hash differently");
    }

    #[test]
    fn test_content_hash_of_same_content_different_mtime() {
        // The hash must depend only on bytes, not on filesystem
        // metadata — rewriting identical content (which bumps mtime) must
        // produce the same hash.
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("a.bt");

        fs::write(&file, "counter := [0].").unwrap();
        let hash_a = content_hash_of(&file).unwrap();

        std::thread::sleep(std::time::Duration::from_millis(10));
        fs::write(&file, "counter := [0].").unwrap();
        let hash_b = content_hash_of(&file).unwrap();

        assert_eq!(
            hash_a, hash_b,
            "identical content must hash the same regardless of mtime"
        );
    }

    #[test]
    fn test_content_hash_of_missing_file_returns_none() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let missing = dir_path.join("does-not-exist.bt");
        assert!(content_hash_of(&missing).is_none());
    }

    /// ADR 0127 §10a / BT-3591: parses `source` and returns its single
    /// protocol definition, for exercising [`protocol_content_hash`] without
    /// a file on disk.
    fn parse_one_protocol(source: &str) -> beamtalk_core::ast::ProtocolDefinition {
        let tokens = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module, diagnostics) = beamtalk_core::source_analysis::parse(tokens);
        assert!(diagnostics.is_empty(), "{diagnostics:?}");
        assert_eq!(module.protocols.len(), 1);
        module.protocols.into_iter().next().unwrap()
    }

    #[test]
    fn test_protocol_content_hash_stable_for_same_definition() {
        let protocol = parse_one_protocol(
            "Protocol define: Comparable\n  \
             < other :: Self -> Boolean\n\n  \
             max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]\n",
        );
        let hash1 = protocol_content_hash(&protocol);
        let hash2 = protocol_content_hash(&protocol);
        assert_eq!(hash1, hash2);
        assert_eq!(hash1.len(), 64, "SHA-256 hex digest is 64 chars");
    }

    #[test]
    fn test_protocol_content_hash_changes_with_provision_body() {
        let a = parse_one_protocol(
            "Protocol define: Comparable\n  \
             < other :: Self -> Boolean\n\n  \
             max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]\n",
        );
        let b = parse_one_protocol(
            "Protocol define: Comparable\n  \
             < other :: Self -> Boolean\n\n  \
             max: other :: Self -> Self => (self < other) ifTrue: [self] ifFalse: [other]\n",
        );
        assert_ne!(
            protocol_content_hash(&a),
            protocol_content_hash(&b),
            "a changed provision body must change the hash"
        );
    }

    #[test]
    fn test_protocol_content_hash_independent_of_defining_file() {
        // Two byte-identical protocol definitions, one parsed alone and one
        // parsed alongside an unrelated class in the same file, must hash
        // identically — the hash is a property of the protocol's own AST,
        // not of whatever else happens to share its file.
        let source = "Protocol define: Printable\n  asString -> String\n";
        let tokens_a = beamtalk_core::source_analysis::lex_with_eof(source);
        let (module_a, diags_a) = beamtalk_core::source_analysis::parse(tokens_a);
        assert!(diags_a.is_empty());
        let a = module_a.protocols.into_iter().next().unwrap();

        let combined = format!("Object subclass: Unrelated\n  m => 1\n\n{source}");
        let tokens_b = beamtalk_core::source_analysis::lex_with_eof(&combined);
        let (module_b, diags_b) = beamtalk_core::source_analysis::parse(tokens_b);
        assert!(diags_b.is_empty());
        let b = module_b.protocols.into_iter().next().unwrap();

        assert_eq!(
            protocol_content_hash(&a),
            protocol_content_hash(&b),
            "the same protocol definition must hash the same regardless of \
             unrelated content in its file"
        );
    }

    #[test]
    fn test_find_files_single_file() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("test.bt");
        fs::write(&file, "").unwrap();

        let files = find_files(&file, &["bt"]).unwrap();
        assert_eq!(files, vec![file]);
    }

    #[test]
    fn test_find_files_wrong_extension() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        let file = dir_path.join("test.txt");
        fs::write(&file, "").unwrap();

        let result = find_files(&file, &["bt"]);
        assert!(result.is_err());
    }

    #[test]
    fn test_find_files_directory() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(dir_path.join("b.bt"), "").unwrap();
        fs::write(dir_path.join("c.txt"), "").unwrap();

        let files = find_files(dir_path, &["bt"]).unwrap();
        assert_eq!(files.len(), 2);
        assert!(files[0].file_name() == Some("a.bt"));
        assert!(files[1].file_name() == Some("b.bt"));
    }

    #[test]
    fn test_find_files_nonexistent() {
        let result = find_files(Utf8Path::new("/nonexistent"), &["bt"]);
        assert!(result.is_err());
    }

    #[test]
    fn test_find_files_multiple_extensions() {
        let dir = tempfile::tempdir().unwrap();
        let dir_path = Utf8Path::from_path(dir.path()).unwrap();
        fs::write(dir_path.join("a.bt"), "").unwrap();
        fs::write(dir_path.join("b.btscript"), "").unwrap();
        fs::write(dir_path.join("c.txt"), "").unwrap();

        let files = find_files(dir_path, &["bt", "btscript"]).unwrap();
        assert_eq!(files.len(), 2);
    }

    // ── find_assertion_marker_pos ──────────────────────────────────────────

    #[test]
    fn test_find_marker_not_in_string() {
        assert_eq!(find_assertion_marker_pos("x + 1  // => 2"), Some(7));
    }

    #[test]
    fn test_find_marker_inside_string_returns_none() {
        assert_eq!(
            find_assertion_marker_pos("Transcript show: \"literal // => text\""),
            None
        );
    }

    #[test]
    fn test_find_marker_after_string() {
        let line = "\"hello\" size  // => 5";
        let pos = find_assertion_marker_pos(line).expect("marker should be found");
        assert!(pos > 0);
        assert_eq!(&line[pos..], "// => 5");
    }

    #[test]
    fn test_find_marker_escaped_quote_does_not_end_string() {
        let line = "x := \"say \\\"// => nope\\\"\"";
        assert_eq!(find_assertion_marker_pos(line), None);
    }

    #[test]
    fn test_find_marker_string_with_real_assertion_after() {
        let line = "x greet: \"hi // => bye\"  // => ok";
        let pos = find_assertion_marker_pos(line).expect("marker should be found");
        assert_eq!(&line[pos..], "// => ok");
    }

    /// BT-4336: the analysis surface hash moves with every signature a
    /// dependent file type-checks against — a class method's return type,
    /// a protocol requirement, a type alias — and stays put for edits that
    /// cannot change a dependent's diagnostics: doc comments, and line
    /// shifts that move the declarations' source spans.
    #[test]
    fn analysis_surface_hash_tracks_signatures_not_docs_or_spans() {
        use beamtalk_core::semantic_analysis::alias_registry::AliasRegistry;
        use beamtalk_core::semantic_analysis::class_hierarchy::ClassHierarchy;
        use beamtalk_core::semantic_analysis::protocol_registry::ProtocolRegistry;
        use beamtalk_core::source_analysis::{lex_with_eof, parse};

        let hash = |source: &str| {
            let (module, diags) = parse(lex_with_eof(source));
            assert!(diags.is_empty(), "{diags:?}");
            analysis_surface_hash(
                &ClassHierarchy::extract_class_infos(&module),
                &ProtocolRegistry::extract_protocol_infos(&module),
                &AliasRegistry::extract_alias_infos(&module),
            )
        };
        let source = |pad: &str, doc: &str, ret: &str, req: &str, alias: &str| {
            format!(
                "{pad}type Mode = {alias}\n\n\
                 Protocol define: Labelled\n  label -> {req}\n\n\
                 Value subclass: Lib\n\n  /// {doc}\n  label -> {ret} => \"x\"\n"
            )
        };
        let base = hash(&source("", "Doc.", "String", "String", "#a | #b"));
        assert!(!base.is_empty());
        assert_eq!(
            base,
            hash(&source("", "Doc.", "String", "String", "#a | #b"))
        );
        assert_eq!(
            base,
            hash(&source("", "Reworded doc.", "String", "String", "#a | #b")),
            "a doc-comment edit must not move the hash"
        );
        assert_eq!(
            base,
            hash(&source("\n\n", "Doc.", "String", "String", "#a | #b")),
            "shifted spans must not move the hash"
        );
        for (what, changed) in [
            (
                "class method return type",
                source("", "Doc.", "Object", "String", "#a | #b"),
            ),
            (
                "protocol requirement",
                source("", "Doc.", "String", "Object", "#a | #b"),
            ),
            (
                "type alias",
                source("", "Doc.", "String", "String", "#a | #c"),
            ),
        ] {
            assert_ne!(base, hash(&changed), "a {what} change must move the hash");
        }
        assert_eq!(analysis_surface_hash(&[], &[], &[]), "");
    }

    /// BT-4586: every `ClassInfo` / `MethodInfo` field is classified as part of
    /// the analysis surface (**signature**) or excluded from it
    /// (**non-signature**, with a reason), and the classification is checked
    /// against what `analysis_surface_hash` actually does. The exhaustive
    /// destructurings (no `..`) make adding a field a compile error here, so a
    /// new field cannot silently skip the classification.
    #[test]
    #[allow(
        clippy::too_many_lines,
        clippy::items_after_statements,
        clippy::semicolon_if_nothing_returned
    )]
    fn class_info_fields_are_classified_against_the_surface_hash() {
        use beamtalk_core::ast::{ConstantValue, SlotKind};
        use beamtalk_core::semantic_analysis::class_hierarchy::{
            AutoConstructors, ClassHierarchy, ClassInfo, DeclaredType, MethodInfo, ResourceMethod,
            SuperclassTypeArg,
        };
        use beamtalk_core::source_analysis::{lex_with_eof, parse};

        #[derive(Clone, Copy, PartialEq, Debug)]
        enum Class {
            Signature,
            /// Excluded from the hash, for the stated reason.
            NonSignature(&'static str),
        }
        use Class::{NonSignature, Signature};

        let (module, diags) = parse(lex_with_eof(
            "Value subclass: Lib\n  state: n :: Integer = 0\n  label -> String => \"x\"\n  class make -> Lib => 1\n",
        ));
        assert!(diags.is_empty(), "{diags:?}");
        let mut base = ClassHierarchy::extract_class_infos(&module).remove(0);
        assert!(!base.methods.is_empty() && !base.class_methods.is_empty());
        base.methods[0].doc = Some("Doc.".into());
        let hash = |info: &ClassInfo| analysis_surface_hash(std::slice::from_ref(info), &[], &[]);
        let base_hash = hash(&base);

        // Exhaustive: a new `ClassInfo` field fails to compile until classified below.
        let ClassInfo {
            name: _,
            superclass: _,
            is_sealed: _,
            is_abstract: _,
            is_typed: _,
            is_internal: _,
            package: _,
            is_value: _,
            is_native: _,
            auto_ctors: _,
            handle_scope: _,
            surface_incomplete: _,
            resource_methods: _,
            slot_getters: _,
            is_module_less: _,
            state: _,
            state_types: _,
            state_has_default: _,
            state_kinds: _,
            initialize_assigns: _,
            has_dynamic_field_writer: _,
            methods: _,
            class_methods: _,
            type_params: _,
            superclass_type_args: _,
        } = base.clone();
        type ClassMutator = fn(&mut ClassInfo);
        let class_fields: Vec<(&str, Class, ClassMutator)> = vec![
            ("name", Signature, |c| c.name = "Other".into()),
            ("superclass", Signature, |c| {
                c.superclass = Some("Other".into())
            }),
            ("is_sealed", Signature, |c| c.is_sealed = !c.is_sealed),
            ("is_abstract", Signature, |c| c.is_abstract = !c.is_abstract),
            ("is_typed", Signature, |c| c.is_typed = !c.is_typed),
            ("is_internal", Signature, |c| c.is_internal = !c.is_internal),
            ("package", Signature, |c| c.package = Some("pkg".into())),
            ("is_value", Signature, |c| c.is_value = !c.is_value),
            ("is_native", Signature, |c| c.is_native = !c.is_native),
            ("auto_ctors", Signature, |c| {
                c.auto_ctors = Some(AutoConstructors {
                    keyword_constructor: Some("x:".into()),
                });
            }),
            ("handle_scope", Signature, |c| {
                c.handle_scope = Some("scope".into())
            }),
            ("surface_incomplete", Signature, |c| {
                c.surface_incomplete = !c.surface_incomplete;
            }),
            ("resource_methods", Signature, |c| {
                c.resource_methods.push(ResourceMethod {
                    selector: "open".into(),
                    is_class_side: false,
                    calls: vec!["ets:new/2".into()],
                    through: Vec::new(),
                });
            }),
            // Generated and written getters have the same signature; codegen tells them apart.
            ("slot_getters", Signature, |c| {
                c.slot_getters.push("extra".into());
            }),
            ("is_module_less", Signature, |c| {
                c.is_module_less = !c.is_module_less
            }),
            ("state", Signature, |c| c.state.push("extra".into())),
            ("state_types", Signature, |c| {
                c.state_types
                    .insert("extra".into(), DeclaredType::simple("Integer"));
            }),
            ("state_has_default", Signature, |c| {
                c.state_has_default.insert("extra".into(), true);
            }),
            ("state_kinds", Signature, |c| {
                c.state_kinds.insert("extra".into(), SlotKind::Eager);
            }),
            // Body-derived summaries stay in the key: other files' diagnostics
            // and codegen read them.
            ("initialize_assigns", Signature, |c| {
                c.initialize_assigns.insert("extra".into());
            }),
            ("has_dynamic_field_writer", Signature, |c| {
                c.has_dynamic_field_writer = !c.has_dynamic_field_writer;
            }),
            ("methods", Signature, |c| {
                c.methods[0].selector = "renamed".into()
            }),
            ("class_methods", Signature, |c| {
                c.class_methods[0].selector = "renamed".into();
            }),
            ("type_params", Signature, |c| c.type_params.push("T".into())),
            ("superclass_type_args", Signature, |c| {
                c.superclass_type_args
                    .push(SuperclassTypeArg::ParamRef { param_index: 0 });
            }),
        ];
        for (field, class, mutate) in &class_fields {
            let mut changed = base.clone();
            mutate(&mut changed);
            match class {
                Signature => assert_ne!(
                    hash(&changed),
                    base_hash,
                    "ClassInfo.{field} is a signature field: it must move the hash"
                ),
                NonSignature(reason) => assert_eq!(
                    hash(&changed),
                    base_hash,
                    "ClassInfo.{field} is excluded ({reason}): it must not move the hash"
                ),
            }
        }

        // Same for the fields of each method.
        let MethodInfo {
            selector: _,
            arity: _,
            defined_in: _,
            is_sealed: _,
            is_internal: _,
            spawns_block: _,
            return_type: _,
            param_types: _,
            param_names: _,
            unchecked_params: _,
            doc: _,
            origin: _,
            primitive: _,
            constant_value: _,
            answers_receiver: _,
            is_abstract: _,
        } = base.methods[0].clone();
        type MethodMutator = fn(&mut MethodInfo);
        let method_fields: Vec<(&str, Class, MethodMutator)> = vec![
            ("selector", Signature, |m| m.selector = "renamed".into()),
            ("arity", Signature, |m| m.arity += 1),
            ("defined_in", Signature, |m| m.defined_in = "Other".into()),
            ("is_sealed", Signature, |m| m.is_sealed = !m.is_sealed),
            ("is_internal", Signature, |m| m.is_internal = !m.is_internal),
            ("spawns_block", Signature, |m| {
                m.spawns_block = !m.spawns_block
            }),
            ("return_type", Signature, |m| {
                m.return_type = Some(DeclaredType::simple("Object"));
            }),
            ("param_types", Signature, |m| m.param_types.push(None)),
            // ADR 0160: call-site emitters in other files read both.
            ("param_names", Signature, |m| m.param_names.push("p".into())),
            ("unchecked_params", Signature, |m| {
                m.unchecked_params.insert("p".into());
            }),
            (
                "doc",
                NonSignature("doc comments cannot change a dependent's diagnostics"),
                |m| m.doc = Some("Reworded doc.".into()),
            ),
            ("origin", Signature, |m| m.origin = Some("Proto".into())),
            // Body-derived: codegen of other files reads it.
            ("primitive", Signature, |m| {
                m.primitive = Some("prim".into())
            }),
            ("constant_value", Signature, |m| {
                m.constant_value = Some(ConstantValue::Integer(7));
            }),
            // Body-derived: the `discarded-update` lint in other files reads it.
            ("answers_receiver", Signature, |m| {
                m.answers_receiver = !m.answers_receiver
            }),
            // Body-derived: the inherited-abstract-method check in other
            // files reads it (BT-6635).
            ("is_abstract", Signature, |m| m.is_abstract = !m.is_abstract),
        ];
        for (field, class, mutate) in &method_fields {
            for class_side in [false, true] {
                let mut changed = base.clone();
                let methods = if class_side {
                    &mut changed.class_methods
                } else {
                    &mut changed.methods
                };
                mutate(&mut methods[0]);
                match class {
                    Signature => assert_ne!(
                        hash(&changed),
                        base_hash,
                        "MethodInfo.{field} is a signature field: it must move the hash"
                    ),
                    NonSignature(reason) => assert_eq!(
                        hash(&changed),
                        base_hash,
                        "MethodInfo.{field} is excluded ({reason}): it must not move the hash"
                    ),
                }
            }
        }
    }

    /// The analysis surface hash serializes `ClassInfo`'s `HashMap` fields
    /// through `serde_json`, and is only deterministic while its objects are
    /// key-sorted (no `preserve_order` feature unified into the build). If a
    /// dependency ever enables it, every build would silently rebuild every
    /// file — fail here instead.
    #[test]
    fn serde_json_objects_serialize_key_sorted() {
        let forward: std::collections::HashMap<String, u32> =
            (0..64).map(|i| (format!("k{i:02}"), i)).collect();
        let backward: std::collections::HashMap<String, u32> =
            (0..64).rev().map(|i| (format!("k{i:02}"), i)).collect();
        let a = serde_json::to_value(&forward).unwrap().to_string();
        let b = serde_json::to_value(&backward).unwrap().to_string();
        assert_eq!(a, b);
        assert!(a.starts_with("{\"k00\":0,\"k01\":1"), "{a}");
    }
}
