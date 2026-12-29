// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one digest-to-hex-string routine shared by the CLI binary (build
//! cache keys), the compiler port (which reads those, [`crate::build_record`])
//! and the FFI stub-tier fingerprint in `beamtalk_package::ffi_type_registry`. The digest lives
//! in `beamtalk-workspace`, which the desktop app links too.

pub use beamtalk_workspace::sha256_hex;
use camino::Utf8Path;

/// SHA-256 hash of the content of the file at `path`, as a lowercase hex
/// string. Returns `None` if the file cannot be read.
///
/// The source of truth for batch-build staleness checks
/// (the CLI's `Pass1Cache` and `detect_changes`'s `.bt`-vs-`.beam` decision). Unlike
/// mtime, a content hash cannot be fooled by git branch switches (which
/// restore old content under a fresh mtime) or by tools that preserve or
/// backdate mtimes on write — both of which make mtime-only staleness checks
/// either spuriously rebuild (benign) or, worse, incorrectly skip a rebuild
/// (a stale `.beam`).
#[must_use]
pub fn content_hash_of(path: &Utf8Path) -> Option<String> {
    std::fs::read(path).ok().map(|bytes| sha256_hex(&bytes))
}
