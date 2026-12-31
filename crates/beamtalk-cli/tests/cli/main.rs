// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Single integration-test binary for the `beamtalk-cli` subprocess test
//! suite. Consolidating what used to be 11 separate `tests/*.rs`
//! binaries into modules of one binary avoids re-linking the full
//! dependency graph (clap, miette, `assert_cmd`, ...) once per file, which
//! was the dominant contributor to `target/debug` size.
//!
//! `repl_protocol.rs` and `spec_validation.rs` stay as their own binaries:
//! `repl_protocol` is invoked by name in the Justfile; `spec_validation`
//! is referenced in `docs/development/common-tasks.md`.
//!
//! Unlike before, these modules' tests now run as threads of one process
//! rather than as separate processes, so a test must never mutate
//! process-global state (`std::env::set_var`, `std::env::set_current_dir`)
//! directly — use `Command::env`/`Command::current_dir` on the child
//! `beamtalk` process instead, as every existing test here already does.

#[path = "../cli_common/mod.rs"]
mod cli_common;

mod cli_adr0131_statement_measure;
mod cli_attach;
mod cli_build;
mod cli_build_lock;
mod cli_build_outputs;
mod cli_chdir;
mod cli_check_alias_deps;
mod cli_closed_pipe;
mod cli_compiler_missing;
mod cli_console_terminal;
mod cli_contract;
mod cli_control_characters;
mod cli_dep_without_sources;
mod cli_deps_add;
mod cli_deps_build;
mod cli_deps_outdated;
mod cli_deps_overrides;
mod cli_deps_raised;
mod cli_deps_upgrade;
mod cli_doc;
mod cli_doctor;
mod cli_escript;
mod cli_expect_loose_file;
mod cli_flags;
mod cli_fmt;
mod cli_ide;
mod cli_install_over;
mod cli_json_output;
mod cli_killed;
mod cli_lint;
mod cli_logs;
mod cli_long_class_selector;
mod cli_mcp_start;
mod cli_min_beamtalk;
mod cli_native_deps;
mod cli_new;
mod cli_null_stdin;
mod cli_other_build;
mod cli_otp_matrix;
mod cli_package_addresses;
mod cli_package_readme;
mod cli_path_dep_priv;
mod cli_publish_warnings;
mod cli_release;
mod cli_repl_console;
mod cli_repl_piped;
mod cli_repl_project_dir;
mod cli_run;
mod cli_runtime_mismatch;
mod cli_slow_start;
mod cli_ssh;
mod cli_stop_a_start;
mod cli_test;
mod cli_test_color;
mod cli_test_docs_package;
mod cli_test_fixture_cache;
mod cli_test_log;
mod cli_test_metamorphic;
mod cli_transcript;
mod cli_utf8_locale;
mod cli_verbose;
mod cli_version;
mod cli_version_mismatch;
mod cli_workspace;
mod cli_workspace_corrupt_metadata;
mod cli_workspace_home;
mod gen_native;
mod native_type_extraction;
