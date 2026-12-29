// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared leaf: Beamtalk environment resolution.
//!
//! **DDD Context:** Infrastructure (shared leaf, no domain logic)
//!
//! One leaf crate for the two small, dependency-free environment lookups that
//! several crates must agree on without depending on each other — the
//! "shared-leaf-module pattern" from
//! `docs/development/architecture-principles.md` §6:
//!
//! - [`home`]: the home directory ([`home_dir`]) and the global config
//!   directory (`~/.beamtalk`, [`beamtalk_root_dir`]), used by
//!   `beamtalk-project`, `beamtalk-workspace` and `beamtalk-cli`.
//! - [`sysroot`]: the installation sysroot derived from the running
//!   executable path, used by `beamtalk-cli`, `beamtalk-lsp`,
//!   `beamtalk-package` and `beamtalk-examples`.
//! - [`sibling`]: a binary of the same install, next to the running
//!   executable, used by `beamtalk-mcp` (to start `beamtalk`) and
//!   `beamtalk-cli` (to find `beamtalk-compiler-port`).

pub mod chdir;
pub mod environment;
pub mod home;
pub mod sibling;
pub mod sysroot;

pub use chdir::{ChdirError, change_dir, expand_tilde};
pub use environment::Env;
pub use home::{beamtalk_root_dir, beamtalk_root_dir_from, home_dir, home_dir_from};
pub use sibling::{binary_file_name, binary_in, sibling_binary};
pub use sysroot::{current_sysroot, source_tree_from_exe_path, sysroot_from_exe_path};

/// Environment variable that turns the `min-beamtalk` check's error into a
/// warning when set to `1` (BT-6837). It lives here because the check
/// (`beamtalk_project::min_beamtalk`) reads it and `beamtalk-process` forwards
/// it to a detached workspace node, whose compiler port runs the same check.
pub const ALLOW_OLDER_TOOLCHAIN_ENV: &str = "BEAMTALK_ALLOW_OLDER_TOOLCHAIN";
