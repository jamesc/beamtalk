// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Which actor-state mode built the beams in a directory (ADR 0156 Phase 1,
//! BT-5948).
//!
//! For the stdlib `ebin`, which has no provenance stamp; a project build carries the
//! mode in `build_stamp::build_flags`.
//!
//! The build caches decide "up to date" from source content and mtimes, and the
//! temporary compile-wide flag (`BEAMTALK_ACTOR_CELL_MODE=1`) changes the
//! generated code without touching either. Without a stamp a build in one mode
//! is reused by a run in the other, and the agreement oracle would compare a
//! build with itself. A directory with no stamp was built with the flag off.
//! Removed with the flag in Phase 2 (BT-5949).
//!
//! **DDD Context:** Compilation

use camino::Utf8Path;
use miette::{Context, IntoDiagnostic, Result};
use std::fs;

/// The stamp file inside a build or `ebin` directory.
const STAMP_FILE: &str = ".actor-cell-mode";

/// The stamp's content for a build in the current process's mode.
fn current() -> &'static str {
    if beamtalk_codegen::core_erlang::actor_cell_mode_from_env() {
        "on"
    } else {
        "off"
    }
}

/// Whether the beams in `dir` were built in the mode this process runs in.
pub(crate) fn matches(dir: &Utf8Path) -> bool {
    let recorded =
        fs::read_to_string(dir.join(STAMP_FILE).as_std_path()).unwrap_or_else(|_| "off".into());
    recorded.trim() == current()
}

/// Marks the beams in `dir` as built in neither mode, until [`write`] records the
/// mode of a build that finished.
pub(crate) fn invalidate(dir: &Utf8Path) -> Result<()> {
    fs::write(dir.join(STAMP_FILE).as_std_path(), "building")
        .into_diagnostic()
        .wrap_err("Failed to invalidate the actor cell-mode stamp")
}

/// Records the mode the beams in `dir` were just built in.
pub(crate) fn write(dir: &Utf8Path) -> Result<()> {
    fs::write(dir.join(STAMP_FILE).as_std_path(), current())
        .into_diagnostic()
        .wrap_err("Failed to write the actor cell-mode stamp")
}
