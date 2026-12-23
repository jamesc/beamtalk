// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Shared library for the Beamtalk CLI.
//!
//! Contains only CLI-owned code shared between the CLI binary and its
//! integration tests / library target. Modules that live in other crates
//! (`build_layout`, `manifest`, `lint_pipeline`, `pid_liveness`, …) are
//! imported from their owning crate directly — there is no re-export layer.
//!
//! - [`assertion_pattern`] — `// =>` wildcard matching shared by the REPL-protocol harness and `test-docs`
//! - [`erlc`] — builder for `erlc` command invocations
//! - [`repl_startup`] — canonical BEAM node startup configuration
//! - [`compiler_port`] — `beamtalk-compiler-port` binary lookup (BT-4674)
//! - [`otp_support`] — OTP version support window (ADR 0125 §3.1), the
//!   single reader of `otp-support.toml`
//! - [`path_util`] — CLI path helpers (forward-slash rendering, symlink checks)
//! - [`repl_meta_commands`] — REPL meta-command argument parsing (the ops they send),
//!   shared with `tests/repl_protocol.rs`

// BT-6953: `println!` and `eprintln!` panic when the reader has gone away.
// Write through `beamtalk_process::console` instead.
#![warn(clippy::print_stdout, clippy::print_stderr)]

pub mod assertion_pattern;
pub mod compiler_port;
pub mod env;
pub mod erlc;
pub mod otp_support;
pub mod path_util;
pub mod repl_meta_commands;
pub mod repl_startup;
