// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Build artifact provenance stamp (ADR 0098).
//!
//! Records the toolchain that produced a build scope — the `beamtalk_version`
//! (`BEAMTALK_VERSION`, verbatim) and the compound OTP version
//! (`<otp_release>-<erts>`) — so artifacts left over from a *different*
//! toolchain are rebuilt rather than silently reused. mtime cannot detect a
//! toolchain change: mtimes are unreliable across git checkouts, worktrees, and
//! clock skew, and they say nothing about the compiler version that produced the
//! bytes.
//!
//! Provenance is a coarse gate *ahead of* the mtime fast paths: within one
//! toolchain version builds are exactly as incremental as before; across a
//! toolchain change the whole scope rebuilds once and the stamp is rewritten.
//!
//! The stamp lives under `_build/` (gitignored), so a fresh clone or new
//! worktree starts with no stamp → a provenance miss → a clean rebuild.

use camino::Utf8Path;
use serde::{Deserialize, Serialize};
use std::fs;
use std::sync::OnceLock;
use std::time::{SystemTime, UNIX_EPOCH};
use tracing::{debug, warn};

use crate::commands::util::write_atomic;

/// Current provenance-stamp schema. Bump when the meaning of the invalidation
/// fields changes; an unrecognised schema is treated as a miss (rebuild), so a
/// newer toolchain's stamp never causes an older binary to reuse foreign bytes.
const STAMP_SCHEMA: u32 = 1;

/// The current toolchain's Beamtalk version: `BEAMTALK_VERSION`, verbatim — e.g.
/// `0.4.0` for a release tag, `0.4.0-dev+<sha>` otherwise. The `-dev+<sha>`
/// suffix is *intentionally* part of the invalidation key (ADR 0098 §2): two
/// compiler commits sharing `0.4.0-dev` must still invalidate each other's
/// artifacts.
pub(crate) fn current_beamtalk_version() -> &'static str {
    env!("BEAMTALK_VERSION")
}

/// BT-5074: names the uncommitted compiler edits this binary was built from
/// (`dirty.<diff hash>`), or is empty for a clean tree. `BEAMTALK_VERSION` is
/// the exact-match identity shared with the handshake and release provenance
/// and carries no such marker, so without this two different uncommitted
/// compilers would share one provenance and reuse each other's artifacts.
fn current_dirty_tag() -> &'static str {
    env!("BEAMTALK_DIRTY_TAG")
}

/// BT-5788: the compiler that produced a cached result: the Beamtalk version
/// and the dirty tag, the two compiler fields the provenance stamp compares.
/// A cache whose entries a different compiler wrote must not be replayed,
/// even if the cache file was copied in from a scope whose stamp still
/// matches.
pub(crate) fn compiler_identity() -> String {
    format!("{} {}", current_beamtalk_version(), current_dirty_tag())
}

/// BT-5074: the build-mode flags that change what the compiler emits or
/// rejects, in a canonical form for the stamp. Empty for a default build, so
/// stamps written before this field existed still match a default build.
pub(crate) fn build_flags(
    stdlib_mode: bool,
    allow_primitives: bool,
    optimize_beam: bool,
) -> String {
    let mut flags = Vec::new();
    if allow_primitives {
        flags.push("allow-primitives");
    }
    if stdlib_mode {
        flags.push("stdlib-mode");
    }
    // A default build adds the constructor check (ADR 0167 §4), an optimised one
    // does not. Only the latter is named, so a default build keeps an empty flag
    // string.
    if optimize_beam {
        flags.push("optimize-beam");
    }
    flags.join(",")
}

/// The running toolchain's compound OTP version (`<release>-<erts>`), probed
/// once per process.
///
/// A single `beamtalk` invocation stamps many scopes (the project plus every
/// dependency), so memoizing the `erl` probe avoids re-spawning it for each.
/// `None` if OTP could not be probed; callers then compare provenance on
/// `beamtalk_version` alone.
pub(crate) fn current_otp_version() -> Option<&'static str> {
    static OTP: OnceLock<Option<String>> = OnceLock::new();
    OTP.get_or_init(beamtalk_package::native_type_specs::discover_otp_version)
        .as_deref()
}

/// ADR 0125 §3.1: fail fast when the running OTP major is below the support
/// window's floor (`otp-support.toml` `min-major`).
///
/// The toolchain's `.beam` files are built on `min-major`, and BEAM bytecode
/// never loads on an older release, so booting a node on the toolchain's code
/// below the floor dies with ERTS's `requires a more recent Erlang/OTP
/// version` crash. The paths that must boot such a node (`build`, `check`,
/// `BeamCompiler::compile_batch`, the workspace node and the foreground REPL
/// node) call this first, so the user gets the same "unsupported, need N+"
/// line `beamtalk doctor` prints instead. Fails open (`Ok`) when the OTP
/// major cannot be probed, matching every other consumer of
/// [`current_otp_version`]; above the window is only a warning
/// (`build::warn_if_otp_out_of_window`), since newer releases load older code.
///
/// The same paths must not start on an install whose old modules cannot be
/// removed (BT-5877), so that error is raised here too: later steps of a build
/// treat a runtime they cannot find as optional and would hide it.
pub(crate) fn require_usable_toolchain() -> miette::Result<()> {
    match super::build::current_otp_major().and_then(beamtalk_cli::otp_support::below_floor_message)
    {
        Some(msg) => Err(miette::miette!(
            "{msg}\n\n  Install a supported Erlang/OTP and run `beamtalk doctor` to check."
        )),
        None => match beamtalk_cli::repl_startup::find_runtime_dir() {
            Err(e) if e.is::<beamtalk_core::install_modules::ShadowingModules>() => Err(e),
            _ => Ok(()),
        },
    }
}

/// The build major from a compound OTP version string
/// (`<otp_release>-<erts_version>`, e.g. `"27-15.0.1"` giving `27`) — the
/// same string [`current_otp_version`] returns, split at its first `-` and
/// the leading integer parsed from the `otp_release` half.
///
/// Used by `beamtalk release`'s provenance writer (ADR 0125 §1.8/§3.2:
/// `required_otp` is `{min: build_major, max: build_major + 2}`) — never
/// re-derived from `erlang:system_info(otp_release)` at runtime, which
/// would bake a bare major with no ERTS component and drift from what this
/// same compound string already encodes elsewhere (ADR 0075's shared
/// type-spec cache key, ADR 0098's provenance stamp).
///
/// `None` if `compound` has no `-` separator or its `otp_release` half is not
/// a plain integer — both indicate a compound string that doesn't match
/// [`current_otp_version`]'s own `<release>-<erts>` shape.
pub(crate) fn otp_build_major(compound: &str) -> Option<u32> {
    let (release, _erts) = compound.split_once('-')?;
    release.parse().ok()
}

/// On-disk provenance stamp written into a build scope after a successful build.
///
/// `beamtalk_version`, `otp_release`, `compiler_dirty` and `build_flags` are the
/// invalidation inputs; `built_at`
/// is diagnostic and never compared.
#[derive(Debug, Serialize, Deserialize)]
struct ProvenanceStamp {
    /// Stamp schema version. An unrecognised value is a provenance miss.
    schema: u32,
    /// Producing `BEAMTALK_VERSION`, verbatim.
    beamtalk_version: String,
    /// Producing compound OTP version (`<otp_release>-<erts>`, e.g. `27-15.0.1`).
    /// `None` if OTP could not be probed when the stamp was written — which a
    /// later build with a known OTP version treats as a miss (fail toward
    /// rebuild).
    otp_release: Option<String>,
    /// ISO-8601 (UTC) build timestamp. Informational only — never an
    /// invalidation input.
    built_at: String,
    /// `dirty.<hash>` of an uncommitted compiler (BT-5074); empty when clean.
    #[serde(default)]
    compiler_dirty: String,
    /// Canonical build-mode flags (BT-5074); see [`build_flags`].
    #[serde(default)]
    build_flags: String,
}

/// Result of checking a build scope's stamp against the current toolchain.
pub(crate) enum StampStatus {
    /// Stamp present and both `beamtalk_version` and OTP version match — reuse
    /// the scope's artifacts (fall through to the mtime fast paths).
    Fresh,
    /// Stamp absent, corrupt, an unknown schema, or a version mismatch — the
    /// scope is stale and must be fully rebuilt. Carries a human-readable reason
    /// for the build log.
    Stale(String),
}

/// Read the stamp at `stamp_path` and decide whether the scope is fresh.
///
/// `current_otp` is the running toolchain's compound OTP version (the same key
/// [`beamtalk_package::native_type_specs::discover_otp_version`] reports). When it is `None`
/// (OTP could not be probed) the OTP axis is skipped and only `beamtalk_version`
/// is compared — an inability to probe never forces a rebuild on its own.
#[cfg(test)]
pub(crate) fn read_stamp_status(stamp_path: &Utf8Path, current_otp: Option<&str>) -> StampStatus {
    read_stamp_status_with_flags(stamp_path, current_otp, "")
}

/// [`read_stamp_status`] for a build with non-default mode flags
/// ([`build_flags`]): a stamp written under different flags is stale.
pub(crate) fn read_stamp_status_with_flags(
    stamp_path: &Utf8Path,
    current_otp: Option<&str>,
    flags: &str,
) -> StampStatus {
    let current_version = current_beamtalk_version();

    let Ok(data) = fs::read_to_string(stamp_path) else {
        return StampStatus::Stale("no provenance stamp".to_string());
    };

    let stamp: ProvenanceStamp = match serde_json::from_str(&data) {
        Ok(s) => s,
        Err(_) => return StampStatus::Stale("corrupt provenance stamp".to_string()),
    };

    if stamp.schema != STAMP_SCHEMA {
        return StampStatus::Stale(format!(
            "unrecognised provenance schema {} (current {STAMP_SCHEMA})",
            stamp.schema
        ));
    }

    if stamp.beamtalk_version != current_version {
        return StampStatus::Stale(format!(
            "built by beamtalk {}, current is {current_version}",
            stamp.beamtalk_version
        ));
    }

    if stamp.compiler_dirty != current_dirty_tag() {
        return StampStatus::Stale(format!(
            "built by a different uncommitted compiler ('{}' vs '{}')",
            stamp.compiler_dirty,
            current_dirty_tag()
        ));
    }

    if stamp.build_flags != flags {
        return StampStatus::Stale(format!(
            "built with flags [{}], current flags are [{flags}]",
            stamp.build_flags
        ));
    }

    // OTP axis: only meaningful when we know the running version. Any
    // disagreement — including a stamp with no OTP version against a known
    // current one — is a miss (fail toward rebuild).
    if let Some(current) = current_otp {
        match stamp.otp_release.as_deref() {
            Some(stamped) if stamped == current => {}
            Some(stamped) => {
                return StampStatus::Stale(format!(
                    "built with OTP {stamped}, current is OTP {current}"
                ));
            }
            None => {
                return StampStatus::Stale(format!(
                    "stamp records no OTP version, current is OTP {current}"
                ));
            }
        }
    }

    StampStatus::Fresh
}

/// Write the provenance stamp for a build scope.
///
/// Called **last**, after every artifact in the scope has landed, via
/// temp-write-then-rename so a crash mid-build never leaves a stamp claiming
/// freshness for incomplete output. Best-effort: an I/O failure is logged but
/// never fails the build (the next build simply sees a missing stamp and
/// rebuilds).
#[cfg(test)]
pub(crate) fn write_stamp(stamp_path: &Utf8Path, otp_release: Option<&str>) {
    write_stamp_with_flags(stamp_path, otp_release, "");
}

/// [`write_stamp`] recording the build-mode flags ([`build_flags`]).
pub(crate) fn write_stamp_with_flags(
    stamp_path: &Utf8Path,
    otp_release: Option<&str>,
    flags: &str,
) {
    let stamp = ProvenanceStamp {
        schema: STAMP_SCHEMA,
        beamtalk_version: current_beamtalk_version().to_string(),
        otp_release: otp_release.map(str::to_string),
        built_at: format_rfc3339_utc(SystemTime::now()),
        compiler_dirty: current_dirty_tag().to_string(),
        build_flags: flags.to_string(),
    };

    let data = match serde_json::to_string_pretty(&stamp) {
        Ok(d) => d,
        Err(e) => {
            warn!(error = %e, "Failed to serialise provenance stamp");
            return;
        }
    };

    match write_atomic(stamp_path, &data, ".beamtalk-stamp.") {
        Ok(()) => debug!("Wrote provenance stamp to {stamp_path}"),
        Err(e) => warn!(error = %e, "Failed to write provenance stamp to {stamp_path}"),
    }
}

/// Format a `SystemTime` as a UTC RFC 3339 timestamp (`2026-06-23T10:04:11Z`).
/// `built_at` is informational, so second precision is plenty and no timezone
/// crate is needed. `pub(crate)` (not private) so `release::provenance`'s
/// own `built_at` field can reuse this instead of a second copy of the same
/// no-timezone-crate algorithm (AGENTS.md's no-duplicate-implementations rule).
//
// `secs / 86_400` is the post-epoch day count: it stays well within `i64`
// (millions of years), so the `u64 → i64` cast cannot wrap.
#[allow(clippy::cast_possible_wrap)]
pub(crate) fn format_rfc3339_utc(time: SystemTime) -> String {
    let secs = time.duration_since(UNIX_EPOCH).map_or(0, |d| d.as_secs());
    let days = (secs / 86_400) as i64;
    let tod = secs % 86_400;
    let (hour, min, sec) = (tod / 3600, (tod % 3600) / 60, tod % 60);
    let (year, month, day) = civil_from_days(days);
    format!("{year:04}-{month:02}-{day:02}T{hour:02}:{min:02}:{sec:02}Z")
}

/// Convert a count of days since the Unix epoch to a `(year, month, day)` civil
/// date. Howard Hinnant's `civil_from_days` algorithm (proleptic Gregorian).
//
// The intermediate casts are intrinsic to the algorithm and provably in range:
// `z + 719_468 ≥ 0` for any post-epoch day, so `z - era * 146_097 ∈ [0, 146_096]`
// (`u64` is safe); `yoe ∈ [0, 399]` and `era` fit `i64` trivially; and `day`
// (`[1, 31]`) / `month` (`[1, 12]`) fit `u32`. None can wrap, truncate, or lose
// a sign in practice.
#[allow(
    clippy::cast_sign_loss,
    clippy::cast_possible_wrap,
    clippy::cast_possible_truncation
)]
fn civil_from_days(z: i64) -> (i64, u32, u32) {
    let z = z + 719_468;
    let era = if z >= 0 { z } else { z - 146_096 } / 146_097;
    let doe = (z - era * 146_097) as u64; // [0, 146096]
    let yoe = (doe - doe / 1460 + doe / 36_524 - doe / 146_096) / 365; // [0, 399]
    let year = yoe as i64 + era * 400;
    let doy = doe - (365 * yoe + yoe / 4 - yoe / 100); // [0, 365]
    let mp = (5 * doy + 2) / 153; // [0, 11]
    let day = (doy - (153 * mp + 2) / 5 + 1) as u32; // [1, 31]
    let month = if mp < 10 { mp + 3 } else { mp - 9 } as u32; // [1, 12]
    (if month <= 2 { year + 1 } else { year }, month, day)
}

#[cfg(test)]
mod tests {
    use super::*;
    use camino::Utf8PathBuf;
    use tempfile::TempDir;

    fn scratch() -> (TempDir, Utf8PathBuf) {
        let temp = TempDir::new().unwrap();
        let path = Utf8PathBuf::from_path_buf(temp.path().join(".beamtalk-stamp.json")).unwrap();
        (temp, path)
    }

    /// Manually write a stamp with arbitrary fields (bypassing `write_stamp` so
    /// tests can forge a different toolchain version).
    fn write_raw(path: &Utf8Path, schema: u32, version: &str, otp: Option<&str>) {
        let stamp = ProvenanceStamp {
            schema,
            beamtalk_version: version.to_string(),
            otp_release: otp.map(str::to_string),
            built_at: "2026-01-01T00:00:00Z".to_string(),
            compiler_dirty: current_dirty_tag().to_string(),
            build_flags: String::new(),
        };
        fs::write(path, serde_json::to_string_pretty(&stamp).unwrap()).unwrap();
    }

    #[test]
    fn write_then_read_is_fresh() {
        let (_t, path) = scratch();
        write_stamp(&path, Some("27-15.0.1"));
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Fresh
        ));
    }

    #[test]
    fn build_flags_are_canonical_and_empty_by_default() {
        assert_eq!(build_flags(false, false, false), "");
        assert_eq!(build_flags(false, true, false), "allow-primitives");
        assert_eq!(
            build_flags(true, true, false),
            "allow-primitives,stdlib-mode"
        );
        assert_eq!(build_flags(false, false, true), "optimize-beam");
        assert_eq!(
            build_flags(true, true, true),
            "allow-primitives,stdlib-mode,optimize-beam"
        );
    }

    #[test]
    fn flag_change_is_stale_in_both_directions() {
        let (_t, path) = scratch();
        write_stamp_with_flags(&path, Some("27-15.0.1"), "allow-primitives");
        assert!(matches!(
            read_stamp_status_with_flags(&path, Some("27-15.0.1"), "allow-primitives"),
            StampStatus::Fresh
        ));
        assert!(matches!(
            read_stamp_status_with_flags(&path, Some("27-15.0.1"), ""),
            StampStatus::Stale(_)
        ));
        write_stamp_with_flags(&path, Some("27-15.0.1"), "");
        assert!(matches!(
            read_stamp_status_with_flags(&path, Some("27-15.0.1"), "stdlib-mode"),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn stamp_from_a_different_uncommitted_compiler_is_stale() {
        let (_t, path) = scratch();
        write_stamp(&path, Some("27-15.0.1"));
        let data = fs::read_to_string(&path).unwrap();
        let mut stamp: ProvenanceStamp = serde_json::from_str(&data).unwrap();
        stamp.compiler_dirty = "dirty.0000000000000000-other".to_string();
        fs::write(&path, serde_json::to_string(&stamp).unwrap()).unwrap();
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn missing_stamp_is_stale() {
        let (_t, path) = scratch();
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn corrupt_stamp_is_stale() {
        let (_t, path) = scratch();
        fs::write(&path, "{ not valid json").unwrap();
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn unknown_schema_is_stale() {
        let (_t, path) = scratch();
        write_raw(&path, 999, current_beamtalk_version(), Some("27-15.0.1"));
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn version_mismatch_is_stale() {
        let (_t, path) = scratch();
        write_raw(&path, STAMP_SCHEMA, "0.0.0-ancient", Some("27-15.0.1"));
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn otp_mismatch_is_stale() {
        let (_t, path) = scratch();
        write_raw(
            &path,
            STAMP_SCHEMA,
            current_beamtalk_version(),
            Some("26-14.0.0"),
        );
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn stamp_without_otp_is_stale_against_known_otp() {
        let (_t, path) = scratch();
        write_raw(&path, STAMP_SCHEMA, current_beamtalk_version(), None);
        assert!(matches!(
            read_stamp_status(&path, Some("27-15.0.1")),
            StampStatus::Stale(_)
        ));
    }

    #[test]
    fn unprobeable_otp_compares_version_only() {
        // current_otp = None: matching version is Fresh even though the stamp
        // records an OTP version we can't currently verify.
        let (_t, path) = scratch();
        write_raw(
            &path,
            STAMP_SCHEMA,
            current_beamtalk_version(),
            Some("27-15.0.1"),
        );
        assert!(matches!(read_stamp_status(&path, None), StampStatus::Fresh));
    }

    #[test]
    fn rfc3339_epoch_is_unix_zero() {
        assert_eq!(format_rfc3339_utc(UNIX_EPOCH), "1970-01-01T00:00:00Z");
    }

    #[test]
    fn otp_build_major_parses_compound_version() {
        assert_eq!(otp_build_major("27-15.0.1"), Some(27));
        assert_eq!(otp_build_major("28-16.0.2"), Some(28));
    }

    #[test]
    fn otp_build_major_rejects_malformed_input() {
        assert_eq!(otp_build_major(""), None);
        assert_eq!(otp_build_major("no-dash-here-either"), None);
        assert_eq!(otp_build_major("27"), None);
    }

    #[test]
    fn rfc3339_known_timestamp() {
        // 2026-06-23T10:04:11Z == 1_782_209_051 seconds since the epoch.
        let t = UNIX_EPOCH + std::time::Duration::from_secs(1_782_209_051);
        assert_eq!(format_rfc3339_utc(t), "2026-06-23T10:04:11Z");
    }
}
