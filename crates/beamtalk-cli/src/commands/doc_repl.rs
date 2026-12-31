// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Evaluate documentation examples in a real REPL session (BT-6175).
//!
//! **DDD Context:** CLI / Test System
//!
//! `beamtalk test-docs` checks `// =>` against what the REPL prints, so the
//! examples are evaluated the way a reader would: on a workspace node, over
//! the REPL protocol, and the reply is rendered by the same formatter the
//! interactive REPL uses ([`beamtalk_repl_protocol::format::format_value_typed`]).
//! There is no second renderer to drift from it. Each Markdown page gets its
//! own session (fresh bindings); the node is shared.

use crate::commands::doc_blocks::{Expect, Unit};
use crate::commands::protocol::ProtocolClient;
use crate::commands::repl::process::{BeamChildGuard, read_port_from_child};
use beamtalk_cli::assertion_pattern::matches_pattern;
use beamtalk_cli::env::Env;
use beamtalk_cli::repl_startup;
use beamtalk_repl_protocol::format::{OutputMode, format_value_typed};
use beamtalk_repl_protocol::{ReplResponse, RequestBuilder};
use miette::{IntoDiagnostic, Result, WrapErr};
use std::process::Stdio;
use std::time::Duration;

/// How long one evaluation may take before it is a failure.
const EVAL_TIMEOUT: Duration = Duration::from_mins(1);

/// Makes each node of this run distinct (node name, cookie).
static NODE_SERIAL: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// A built package whose classes a docs run's examples use.
pub(crate) struct DocPackage {
    pub(crate) name: String,
    pub(crate) built: crate::commands::test::BuiltPackage,
}

fn scratch_utf8(dir: &tempfile::TempDir) -> Result<&camino::Utf8Path> {
    camino::Utf8Path::from_path(dir.path())
        .ok_or_else(|| miette::miette!(beamtalk_process::utf8_path::not_utf8(dir.path())))
}

/// A workspace node started for a docs run; killed on drop, or with this process.
pub(crate) struct DocNode {
    _guard: BeamChildGuard,
    port: u16,
    cookie: String,
    /// Holds the (empty) project dir and workspaces root; removed on drop.
    scratch: tempfile::TempDir,
}

impl DocNode {
    /// Start a node with the REPL backend on an OS-assigned port.
    /// With `package`, the node also has that built package's classes loaded.
    pub(crate) fn start(env: &Env, package: Option<&DocPackage>) -> Result<Self> {
        crate::commands::build_stamp::require_usable_toolchain()?;
        let repl_startup::DiscoveredRuntime { paths, .. } = repl_startup::discover_beam_paths()?;
        if !repl_startup::has_beam_files(&paths.stdlib_ebin) {
            miette::bail!("stdlib is not compiled — run `beamtalk build-stdlib` first");
        }
        let scratch = tempfile::tempdir()
            .into_diagnostic()
            .wrap_err("Failed to create scratch directory")?;
        let serial = NODE_SERIAL.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let cookie = format!("btdocs{}x{serial}", std::process::id());
        let sname = format!("btdocs_{}_{serial}", std::process::id());

        let mut args = repl_startup::beam_pa_args(&paths);
        let (root_package, hex_dep_names, load) = match package {
            Some(package) => {
                args.extend(repl_startup::pa_args(&package.built.code_paths));
                let load = crate::commands::test::load_modules_fragment(
                    &scratch_utf8(&scratch)?.join("package_modules.terms"),
                    package.built.modules.iter().map(String::as_str),
                )?;
                (
                    Some(package.name.as_str()),
                    package.built.otp_apps.as_slice(),
                    load,
                )
            }
            None => (None, [].as_slice(), String::new()),
        };
        args.push("-eval".into());
        args.push(
            repl_startup::build_eval_cmd_loading(
                0,
                None,
                "info",
                root_package,
                repl_startup::ApplicationBoot {
                    app: None,
                    needs: hex_dep_names,
                    start: repl_startup::ApplicationStart::Required,
                    log: None,
                },
                &load,
            )
            .into(),
        );

        let mut cmd = beamtalk_process::erl::ErlCommand::probe(env);
        cmd.arg("-noshell")
            .arg("-sname")
            .arg(format!("{sname}@localhost"))
            .arg("-setcookie")
            .arg(&cookie)
            .args(&args)
            .env("BEAMTALK_WORKSPACE", &sname)
            .env("BEAMTALK_NO_FILE_LOG", "1")
            .env("BEAMTALK_NO_FOREGROUND_PRUNE", "1")
            .env("BEAMTALK_WORKSPACE_PROJECT_PATH", scratch.path())
            .env("TMPDIR", scratch.path())
            // As in a REPL: an example that reads input gets the end of it.
            .stdin(Stdio::null())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        beamtalk_cli::compiler_port::pin_node_binaries(&mut cmd, env);
        let (child, tether) = beamtalk_process::tether::spawn_node(&mut cmd)
            .into_diagnostic()
            .wrap_err("Failed to start the BEAM node for doc examples")?;

        let mut guard = BeamChildGuard {
            child,
            _tether: tether,
        };
        let port = read_port_from_child(&mut guard.child, &cookie)?;
        Ok(Self {
            _guard: guard,
            port,
            cookie,
            scratch,
        })
    }

    /// Open a fresh session (fresh bindings) on the node.
    pub(crate) fn session(&self) -> Result<ProtocolClient> {
        let workspaces_root = self.scratch.path().join("workspaces");
        let mut client = ProtocolClient::connect(
            &workspaces_root,
            "127.0.0.1",
            self.port,
            &self.cookie,
            Some(EVAL_TIMEOUT),
        )?;
        // Transcript output is not an example's value; keep it out of the report.
        client.set_print_transcript(false);
        Ok(client)
    }
}

/// Load a `.bt` file into the session (`Workspace load:`).
pub(crate) fn load_file(client: &mut ProtocolClient, path: &str) -> Result<()> {
    let escaped = beamtalk_core::unparse::escape_string_literal(path);
    let response: ReplResponse = client.send_request(&RequestBuilder::eval(&format!(
        "Workspace load: \"{escaped}\""
    )))?;
    if response.is_error() {
        miette::bail!(
            "failed to load fixture {path}: {}",
            response.error_message().unwrap_or("unknown error")
        );
    }
    Ok(())
}

/// The REPL's display of a successful reply.
fn display(response: &ReplResponse) -> String {
    match &response.value {
        Some(v) => {
            format_value_typed(v, response.value_type.as_deref(), OutputMode::Plain).to_string()
        }
        None => "nil".to_string(),
    }
}

/// Outcome of running one page's units.
#[derive(Debug, Default)]
pub(crate) struct UnitResults {
    /// Units that passed.
    pub passed: usize,
    /// One message per failed unit.
    pub failures: Vec<String>,
}

/// Evaluate `units` in order in `client`'s session, checking each assertion.
pub(crate) fn run_units(client: &mut ProtocolClient, file: &str, units: &[Unit]) -> UnitResults {
    let mut results = UnitResults::default();
    for unit in units {
        let here = format!("{file}:{}", unit.line);
        let response: ReplResponse = match client.send_request(&RequestBuilder::eval(&unit.source))
        {
            Ok(r) => r,
            Err(e) => {
                results.failures.push(format!(
                    "{here}: `{}`\n    transport error: {e}",
                    one_line(&unit.source)
                ));
                continue;
            }
        };
        match check(unit, &response) {
            Ok(()) => results.passed += 1,
            Err(why) => results
                .failures
                .push(format!("{here}: `{}`\n    {why}", one_line(&unit.source))),
        }
    }
    results
}

/// Compare one reply with its unit's expectation.
fn check(unit: &Unit, response: &ReplResponse) -> std::result::Result<(), String> {
    if response.is_error() {
        let message = response.error_message().unwrap_or("unknown error");
        return match &unit.expect {
            Expect::Error(want)
                if message.contains(want.as_str())
                    || response.error_kind() == Some(want.as_str()) =>
            {
                Ok(())
            }
            Expect::Error(want) => Err(format!(
                "expected an error containing `{want}`, got error: {message}"
            )),
            _ => Err(format!("failed with error: {message}")),
        };
    }
    match &unit.expect {
        Expect::Runs => Ok(()),
        Expect::Error(want) => Err(format!(
            "expected an error containing `{want}`, but it returned {}",
            display(response)
        )),
        Expect::Value(want) => {
            let got = display(response);
            if matches_pattern(want, &got) {
                Ok(())
            } else {
                let raw = response
                    .value
                    .as_ref()
                    .map_or_else(|| "no value".to_string(), ToString::to_string);
                Err(format!(
                    "expected: {want}\n    got:      {got}\n    raw reply: {raw} ({})",
                    response.value_type.as_deref().unwrap_or("untyped")
                ))
            }
        }
    }
}

fn one_line(source: &str) -> String {
    let first = source.lines().next().unwrap_or("");
    if source.lines().count() > 1 {
        format!("{first} …")
    } else {
        first.to_string()
    }
}
