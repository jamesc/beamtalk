// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! OTP Port binary for the Beamtalk compiler (ADR 0022).
//!
//! **DDD Context:** Compilation (Anti-Corruption Layer boundary)
//!
//! Reads ETF-encoded requests from stdin ({packet, 4} framing),
//! calls beamtalk-core compile functions, and writes ETF-encoded
//! responses to stdout.
//!
//! Supports commands: `compile_expression`, `compile`, `diagnostics`, `version`.

// A write to a closed stderr is dropped, not a panic: `beamtalk_process::errln!`.
#![warn(clippy::print_stdout, clippy::print_stderr)]

mod batch;
mod decode;
mod diagnostics;
mod handlers;
mod project_context;
mod registry;
mod respond;

use std::io;

use beamtalk_core::compilation::format_settings::load_line_length_for_root;
use beamtalk_core::unparse::{LineLength, with_line_length};
use beamtalk_etf::{self as etf, map_get, term_to_bool, term_to_bytes, term_to_string};
use clap::{ArgAction, Parser};
use tracing_subscriber::{self, EnvFilter};

use eetf::{Map, Term};

use handlers::{
    handle_batch_interfaces, handle_batch_known, handle_build_class_module_index_in_source,
    handle_categorize_methods, handle_check_min_beamtalk, handle_class_definition_source,
    handle_compile, handle_compile_expression, handle_compile_expression_trace,
    handle_compile_method, handle_complete_method_source, handle_dependency_state,
    handle_diagnostics, handle_find_all_sends_in_source, handle_find_announce_sites_in_source,
    handle_find_class_reference_spans, handle_find_declaration_uses,
    handle_find_definition_selector_spans, handle_find_ffi_sites_in_source,
    handle_find_field_readers_in_source, handle_find_field_writers_in_source,
    handle_find_names_in_source, handle_find_selector_send_spans, handle_find_uses_outside_classes,
    handle_format_source, handle_input_finished, handle_is_method_of_source,
    handle_leading_class_definition, handle_lint_source, handle_module_name_for_path,
    handle_outline_source, handle_parse_errors, handle_project_alias_declarations,
    handle_reindent_method_source, handle_replace_class_definition, handle_reshape_method_source,
    handle_resolve_class_span, handle_resolve_completion_type, handle_resolve_method_insertion,
    handle_resolve_method_span, handle_scan_source_dependencies, handle_statement_texts,
    handle_unaffected_files, handle_version,
};
use respond::error_response;

/// Handle a single request and return a response Term.
fn handle_request(request_term: &Term) -> Term {
    let Term::Map(map) = request_term else {
        return error_response(&["Request must be a map".to_string()]);
    };

    // Extract command atom
    let command = match map_get(map, "command") {
        Some(Term::Atom(a)) => a.name.as_str(),
        _ => return error_response(&["Missing or invalid 'command' field".to_string()]),
    };

    if let Err(problem) = decode::keep_class_hierarchy(map) {
        return error_response(&[problem]);
    }

    if let Err(response) = check_text_fields(map) {
        return response;
    }

    // This match arm's string literals are the Rust half of the
    // compiler-port wire vocabulary; `beamtalk_compiler.erl` (fanning out
    // through `beamtalk_compiler_server`/`beamtalk_compiler_port`) is the
    // Erlang half, sending each `command => <atom>` from separate call
    // sites. The two lists cannot literally share code (different
    // languages/processes either side of the OTP port), so a command
    // added to one side and not the other is a silent drift whose only
    // symptom is a runtime "Unknown command" error wherever it's invoked.
    // A shared corpus fixture
    // (`runtime/apps/beamtalk_compiler/test/fixtures/compiler_port_command_vocabulary_corpus.json`)
    // pins both sides to the same command list end-to-end: the Rust test
    // below dispatches each corpus command through `handle_request` and
    // checks it isn't the catch-all arm, while
    // `beamtalk_compiler_tests:command_vocabulary_corpus_is_recognized_test/0`
    // drives the real compiled binary through `beamtalk_compiler`'s public
    // API (one command per corpus entry) and asserts each one dispatches
    // successfully — so a command missing on either side fails a build-time
    // test instead of surfacing only at runtime.
    // BT-6344: every unparse underneath this request (the recorded method
    // source, the merged class source, the reindented body, codegen's
    // reflected source) lays out to the `[format] line-length` of the project
    // of the request's `source_path`, so it matches what `beamtalk fmt`
    // writes to that file. A request with no path (a REPL expression, a
    // scratch buffer) and a stdlib compile use the default.
    with_line_length(request_line_length(map), || dispatch_command(command, map))
}

/// Refuses a `module_name` or `source_path` that is not text. The handlers read
/// both as optional, so one of another type would count as absent and the module
/// get its default name (BT-6971). A path may be any bytes, a module name not.
fn check_text_fields(request: &Map) -> Result<(), Term> {
    let is_name = |term| term_to_string(term).is_some();
    let is_path = |term| term_to_bytes(term).is_some();
    let bad = if !map_get(request, "module_name").is_none_or(is_name) {
        "module_name"
    } else if !map_get(request, "source_path").is_none_or(is_path) {
        "source_path"
    } else {
        return Ok(());
    };
    Err(error_response(&[format!(
        "Invalid '{bad}': expected a Binary (binary() in Erlang)"
    )]))
}

/// The line length for a request: its `source_path`'s project's `[format]
/// line-length`, the default when it names no project or is a stdlib compile.
fn request_line_length(request: &Map) -> LineLength {
    let stdlib_mode = map_get(request, "stdlib_mode")
        .and_then(term_to_bool)
        .unwrap_or(false);
    map_get(request, "source_path")
        .and_then(term_to_string)
        .filter(|_| !stdlib_mode)
        .and_then(|path| beamtalk_project::package::find_package_root(std::path::Path::new(&path)))
        .map_or_else(LineLength::default, |root| load_line_length_for_root(&root))
}

fn dispatch_command(command: &str, map: &Map) -> Term {
    match command {
        "compile_expression" => handle_compile_expression(map),
        "compile_expression_trace" => handle_compile_expression_trace(map),
        "compile" => handle_compile(map),
        "compile_method" => handle_compile_method(map),
        "complete_method_source" => handle_complete_method_source(map),
        "diagnostics" => handle_diagnostics(map),
        "version" => handle_version(),
        "resolve_completion_type" => handle_resolve_completion_type(map),
        "find_all_sends_in_source" => handle_find_all_sends_in_source(map),
        "find_names_in_source" => handle_find_names_in_source(map),
        "statement_texts" => handle_statement_texts(map),
        "input_finished" => handle_input_finished(map),
        "find_field_readers_in_source" => handle_find_field_readers_in_source(map),
        "find_field_writers_in_source" => handle_find_field_writers_in_source(map),
        "find_ffi_sites_in_source" => handle_find_ffi_sites_in_source(map),
        "find_announce_sites_in_source" => handle_find_announce_sites_in_source(map),
        "resolve_method_span" => handle_resolve_method_span(map),
        "reindent_method_source" => handle_reindent_method_source(map),
        "reshape_method_source" => handle_reshape_method_source(map),
        "resolve_method_insertion" => handle_resolve_method_insertion(map),
        "parse_errors" => handle_parse_errors(map),
        "format_source" => handle_format_source(map),
        "lint_source" => handle_lint_source(map),
        "resolve_class_span" => handle_resolve_class_span(map),
        "class_definition_source" => handle_class_definition_source(map),
        "is_method_of_source" => handle_is_method_of_source(map),
        "find_selector_send_spans" => handle_find_selector_send_spans(map),
        "find_class_reference_spans" => handle_find_class_reference_spans(map),
        "find_declaration_uses" => handle_find_declaration_uses(map),
        "find_uses_outside_classes" => handle_find_uses_outside_classes(map),
        "find_definition_selector_spans" => handle_find_definition_selector_spans(map),
        "categorize_methods" => handle_categorize_methods(map),
        "leading_class_definition" => handle_leading_class_definition(map),
        "replace_class_definition" => handle_replace_class_definition(map),
        "build_class_module_index_in_source" => handle_build_class_module_index_in_source(map),
        "module_name_for_path" => handle_module_name_for_path(map),
        "outline_source" => handle_outline_source(map),
        "scan_source_dependencies" => handle_scan_source_dependencies(map),
        "check_min_beamtalk" => handle_check_min_beamtalk(map),
        "dependency_state" => handle_dependency_state(map),
        "batch_interfaces" => handle_batch_interfaces(map),
        "batch_known" => handle_batch_known(map),
        "unaffected_files" => handle_unaffected_files(map),
        "project_alias_declarations" => handle_project_alias_declarations(map),
        _ => error_response(&[format!("Unknown command: {command}")]),
    }
}

#[derive(Debug, Parser)]
#[command(
    name = "beamtalk-compiler-port",
    about = "Beamtalk compiler port",
    version = env!("BEAMTALK_BUILD_ID")
)]
struct Cli {
    /// Increase logging verbosity (-v: debug, -vv+: trace)
    #[arg(short, long, action = ArgAction::Count)]
    verbose: u8,
}

/// Match the CLI's 8 MB stack so deeply-nested source files don't overflow
/// the default Windows 1 MB thread stack.
const STACK_SIZE: usize = 8 * 1024 * 1024;

fn main() {
    // Spawn the real entry point on a thread with a larger stack.
    // On Windows the default is 1 MB, which overflows on non-trivial
    // Beamtalk source files. Linux defaults to 8 MB so it rarely hits
    // this, but the explicit size makes behaviour consistent everywhere.
    std::thread::Builder::new()
        .stack_size(STACK_SIZE)
        .spawn(run)
        .expect("failed to spawn main thread")
        .join()
        .expect("main thread panicked");
}

fn run() {
    let cli = Cli::parse();

    // Only initialize tracing when explicitly requested.
    // The compiler port is spawned by the Erlang runtime without args, so
    // default (verbose=0) must produce no stderr output to avoid interfering
    // with the OTP port protocol.
    let has_rust_log = std::env::var("RUST_LOG").is_ok();
    if has_rust_log || cli.verbose > 0 {
        let env_filter = if has_rust_log {
            EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("warn"))
        } else {
            EnvFilter::new(directive_for_verbosity(cli.verbose))
        };
        let _ = tracing_subscriber::fmt()
            .with_env_filter(env_filter)
            .with_writer(std::io::stderr)
            // Its report of a failed write is an `eprintln!` (BT-6953).
            .log_internal_errors(false)
            .with_ansi(false)
            .try_init();
    }

    let mut stdin = io::stdin().lock();
    let mut stdout = io::stdout().lock();

    loop {
        // Read next request
        let packet = match etf::read_packet(&mut stdin) {
            Ok(Some(data)) => data,
            Ok(None) => break, // EOF — port closed
            Err(e) => {
                beamtalk_process::errln!("Failed to read packet: {e}");
                break;
            }
        };

        // Decode ETF
        let term = match Term::decode(io::Cursor::new(&packet)) {
            Ok(t) => t,
            Err(e) => {
                // Send error response for decode failures
                let response = error_response(&[format!("ETF decode error: {e}")]);
                let mut buf = Vec::new();
                if response.encode(&mut buf).is_ok() {
                    let _ = etf::write_packet(&mut stdout, &buf);
                }
                continue;
            }
        };

        // Handle the request
        let response = handle_request(&term);

        // Encode and send response
        let mut buf = Vec::new();
        match response.encode(&mut buf) {
            Ok(()) => {
                if let Err(e) = etf::write_packet(&mut stdout, &buf) {
                    beamtalk_process::errln!("Failed to write response: {e}");
                    break;
                }
            }
            Err(e) => {
                beamtalk_process::errln!("Failed to encode response: {e}");
                break;
            }
        }
    }
}

fn directive_for_verbosity(v: u8) -> &'static str {
    // Target must match Rust module paths (`beamtalk_compiler_port`, `beamtalk_core`).
    // `beamtalk=…` only matches `beamtalk::*`, not `beamtalk_compiler_port`.
    match v {
        0 => "beamtalk_compiler_port=info,beamtalk_core=info",
        1 => "beamtalk_compiler_port=debug,beamtalk_core=debug",
        _ => "beamtalk_compiler_port=trace,beamtalk_core=trace",
    }
}

#[cfg(test)]
mod tests;
