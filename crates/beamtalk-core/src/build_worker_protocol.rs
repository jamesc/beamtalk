// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The version check between this program and the `beamtalk_build_worker` of its
//! runtime (BT-7337).
//!
//! **DDD Context:** Compilation (Anti-Corruption Layer)
//!
//! A checkout can hold a program and a runtime from different builds, and so can
//! an install that was only half replaced. If one of them then reads a line in
//! another form than the other wrote it, the user gets an error that names
//! neither the cause nor the repair. So every request carries [`VERSION`], and
//! the worker answers with its own version before it does anything else.
//!
//! A worker from before this check refuses a request with a version, without
//! compiling, so its first line is another one. The shape of the request and of
//! that first line must never change; the rest may, with a new [`VERSION`].
//! Pinned to `tests/conformance/build_worker_protocol_conformance.json`.

use crate::ffi_type_specs::{RuntimeLayout, dist_checkout, find_runtime_dir_with_layout};
use beamtalk_cerl_doc::escape::escape_erlang_string;
use miette::IntoDiagnostic;
use std::io::BufRead;
use std::path::{Path, PathBuf};

/// The form of the requests and lines that this program knows.
const VERSION: u32 = 1;

/// The last line of a compile that succeeded.
pub const COMPILE_OK: &str = "beamtalk-compile-result-ok";
/// The last line of a compile that failed, and of input that the worker took for
/// no request at all.
pub const COMPILE_ERROR: &str = "beamtalk-compile-result-error";

/// The request to compile `core_files` into `output_dir`.
#[must_use]
pub fn compile_request(output_dir: &str, core_files: &[String]) -> String {
    request(&quoted(output_dir), core_files)
}

/// The request for the specs of `beam_files`.
#[must_use]
pub fn read_specs_request(beam_files: &[String]) -> String {
    request("read_specs", beam_files)
}

fn request(target: &str, files: &[String]) -> String {
    let files: Vec<String> = files.iter().map(|file| quoted(file)).collect();
    format!(
        "{{build_worker,{VERSION},{{{target},[{}]}}}}.\n",
        files.join(",")
    )
}

fn quoted(text: &str) -> String {
    format!("\"{}\"", escape_erlang_string(text))
}

/// Read the worker's `output` up to its version. Call it before anything else is
/// read. Output that ends without a line of the protocol is no mismatch: the
/// worker could not start or crashed, and its stderr says why.
///
/// # Errors
///
/// [`RuntimeMismatch`] if the worker speaks another version, or a failed read.
pub fn check_version(output: &mut impl BufRead) -> miette::Result<()> {
    let own_line = format!("beamtalk-worker-protocol:{VERSION}");
    let mut line = String::new();
    loop {
        line.clear();
        if output.read_line(&mut line).into_diagnostic()? == 0 {
            return Ok(());
        }
        let line = line.trim_end();
        if line == own_line {
            return Ok(());
        }
        // Anything else on stdout is not from the worker itself.
        if line.starts_with("beamtalk-") {
            return Err(RuntimeMismatch::of_this_program());
        }
    }
}

/// This program and its runtime are from different builds. The repair is part of
/// the message, not a miette `help`: several callers show only an error's text.
#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error, miette::Diagnostic)]
#[error(
    "This Beamtalk program and its runtime are from different builds, so they can't work \
     together:\n  program: {}\n  runtime: {}\n{}",
    .program.display(), .runtime.display(), repair(.program, .runtime, *.layout)
)]
pub struct RuntimeMismatch {
    pub program: PathBuf,
    pub runtime: PathBuf,
    pub layout: RuntimeLayout,
}

impl RuntimeMismatch {
    /// The error for the running program and the runtime it uses.
    fn of_this_program() -> miette::Report {
        let program = std::env::current_exe().into_diagnostic();
        match program.and_then(|program| Ok((program, find_runtime_dir_with_layout()?))) {
            Ok((program, (runtime, layout))) => Self {
                program,
                runtime,
                layout,
            }
            .into(),
            Err(e) => e,
        }
    }
}

fn repair(program: &Path, runtime: &Path, layout: RuntimeLayout) -> String {
    let (RuntimeLayout::Dev, Some(checkout)) = (layout, runtime.parent()) else {
        return match dist_checkout(program) {
            // The runtime beside the program, not one that the environment names.
            Some(checkout) if is_under(runtime, &checkout.join("dist")) => {
                format!("Run `just dist` in {}.", checkout.display())
            }
            _ => "Install Beamtalk again.".to_string(),
        };
    };
    // The program in `dist/` has no runtime beside it, or the environment names
    // the checkout's. `just build` makes that one and leaves `dist/` alone.
    if is_under(program, &checkout.join("dist")) {
        return format!(
            "Run `just build` and `just dist` in {}.",
            checkout.display()
        );
    }
    let built = checkout.join("target").join("debug");
    if is_under(program, &built) {
        return format!("Run `just build` in {}.", checkout.display());
    }
    format!(
        "Run `just build` in {}, and use the program that it builds in {}.",
        checkout.display(),
        built.display()
    )
}

/// Whether `path` is in `dir`, also when only one of them is spelled through a
/// symlink.
fn is_under(path: &Path, dir: &Path) -> bool {
    let real = |p: &Path| crate::paths::canonicalize(p).unwrap_or_else(|_| p.to_path_buf());
    path.starts_with(dir) || real(path).starts_with(real(dir))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::semantic_analysis::type_checker::{
        NativeTypeRegistry, is_specs_result_error, is_specs_result_ok, parse_specs_line,
    };

    fn fixture() -> serde_json::Value {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/build_worker_protocol_conformance.json");
        serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap()
    }

    fn check(output: &str) -> miette::Result<()> {
        check_version(&mut output.as_bytes())
    }

    fn is_mismatch(output: &str) -> bool {
        check(output).is_err_and(|e| e.is::<RuntimeMismatch>())
    }

    #[test]
    fn the_protocol_matches_the_shared_conformance_fixture() {
        let fixture = fixture();
        let files = |of: &str| -> Vec<String> {
            serde_json::from_value(fixture[of]["files"].clone()).unwrap()
        };
        assert_eq!(fixture["version"], VERSION);
        let output_dir = fixture["compile"]["output_dir"].as_str().unwrap();
        assert_eq!(
            fixture["compile"]["request"],
            compile_request(output_dir, &files("compile"))
        );
        assert_eq!(
            fixture["read_specs"]["request"],
            read_specs_request(&files("read_specs"))
        );
        check(fixture["first_line"].as_str().unwrap()).unwrap();

        let results = &fixture["results"];
        assert_eq!(results["compile"]["ok"], COMPILE_OK);
        assert_eq!(results["compile"]["error"], COMPILE_ERROR);
        let specs_result = |of: &str| results["read_specs"][of].as_str().unwrap();
        assert!(is_specs_result_ok(specs_result("ok")));
        assert!(is_specs_result_error(specs_result("error")));
        let specs = &fixture["specs_module"];
        let mut registry = NativeTypeRegistry::new();
        assert_eq!(
            parse_specs_line(specs["line"].as_str().unwrap(), &mut registry).as_deref(),
            specs["name"].as_str()
        );
    }

    #[test]
    fn a_worker_of_the_same_version_is_read_on_after_its_first_line() {
        let mut output = "a stray line\nbeamtalk-worker-protocol:1\nnext\n".as_bytes();
        check_version(&mut output).unwrap();
        assert_eq!(output, b"next\n");
        // Windows line ends.
        check("beamtalk-worker-protocol:1\r\n").unwrap();
    }

    #[test]
    fn a_worker_of_another_version_is_a_mismatch() {
        for output in [
            // From before the version.
            "beamtalk-compile-result-error\n",
            "a stray line\nbeamtalk-compile-result-error\n",
            "beamtalk-worker-protocol:2\n",
            "beamtalk-worker-protocol:11\n",
        ] {
            assert!(is_mismatch(output), "{output}");
        }
    }

    /// Its stderr has the cause, which the caller shows.
    #[test]
    fn a_worker_that_ends_without_a_line_is_no_mismatch() {
        check("").unwrap();
        check("a stray line\n").unwrap();
    }

    #[test]
    fn the_message_has_both_paths_and_the_repair_that_fits() {
        let message = |program: &str, runtime: &str, layout| {
            RuntimeMismatch {
                program: program.into(),
                runtime: runtime.into(),
                layout,
            }
            .to_string()
        };
        let checkout = Path::new("/src/bt");
        let built = checkout.join("target").join("debug");
        let cases = [
            (
                "/src/bt/target/debug/beamtalk",
                "Run `just build` in /src/bt.".to_string(),
            ),
            (
                "/src/bt/dist/bin/beamtalk",
                "Run `just build` and `just dist` in /src/bt.".to_string(),
            ),
            (
                "/usr/local/bin/beamtalk",
                format!(
                    "Run `just build` in /src/bt, and use the program that it builds in {}.",
                    built.display()
                ),
            ),
        ];
        for (program, repair) in cases {
            let text = message(program, "/src/bt/runtime", RuntimeLayout::Dev);
            assert!(text.contains("are from different builds"), "{text}");
            assert!(text.contains(&format!("program: {program}\n")), "{text}");
            assert!(text.contains("runtime: /src/bt/runtime\n"), "{text}");
            assert!(text.ends_with(&repair), "{text}");
        }
        let installed = message(
            "/opt/bin/beamtalk",
            "/opt/lib/beamtalk",
            RuntimeLayout::Installed,
        );
        assert!(installed.contains("runtime: /opt/lib/beamtalk\n"));
        assert!(
            installed.ends_with("Install Beamtalk again."),
            "{installed}"
        );
    }

    /// A program in a checkout's `dist/` uses the runtime beside it (BT-7352),
    /// which no installer put there.
    #[test]
    fn a_dist_copy_with_its_own_runtime_is_built_again_by_just_dist() {
        let dir = tempfile::tempdir().unwrap();
        let checkout = crate::paths::canonicalize(dir.path()).unwrap();
        let runtime = checkout.join("dist/lib/beamtalk");
        let ebin = runtime.join("lib/beamtalk_runtime/ebin");
        for dir in [&ebin, &checkout.join("dist/bin"), &checkout.join("runtime")] {
            std::fs::create_dir_all(dir).unwrap();
        }
        std::fs::write(ebin.join("beamtalk.beam"), "").unwrap();
        std::fs::write(checkout.join("runtime/rebar.config"), "").unwrap();
        let program = checkout.join("dist/bin/beamtalk");
        assert_eq!(
            repair(&program, &runtime, RuntimeLayout::Installed),
            format!("Run `just dist` in {}.", checkout.display())
        );
        // Another install, named by BEAMTALK_RUNTIME_DIR.
        assert_eq!(
            repair(
                &program,
                Path::new("/opt/lib/beamtalk"),
                RuntimeLayout::Installed
            ),
            "Install Beamtalk again."
        );
    }
}
