// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Whether this command and the runtime it is about to start are of one
//! version, and what puts it right if they are not (BT-7352).
//!
//! **DDD Context:** CLI
//!
//! A command may use a running workspace of another build (BT-7416), but starts
//! none: its build and the node would be of two compilers and libraries. The
//! versions are compared before the start.

use std::ffi::OsStr;
use std::path::Path;

use beamtalk_cli::env::Env;
use beamtalk_cli::repl_startup::{self, BeamPaths};
use beamtalk_repl_protocol::handshake;
use miette::{Result, miette};

/// Fails if a node started from `runtime` would be of another build.
///
/// Reads the version that the node says it is of:
/// the `vsn` of its `beamtalk_workspace` application. A runtime that does not say
/// is asked once it has started (`wait_for_tcp_ready`, and `repl --foreground`
/// when it connects).
///
/// # Errors
/// The two versions differ. The message names both and the command that helps.
pub(crate) fn require_matching_runtime(env: &Env, runtime: &BeamPaths) -> Result<()> {
    let app_file = runtime.workspace_ebin.join("beamtalk_workspace.app");
    let Some(version) = std::fs::read_to_string(app_file)
        .ok()
        .and_then(|app| super::release::closure::extract_erlang_string_field(&app, "vsn"))
    else {
        return Ok(());
    };
    let command = handshake::beamtalk_version();
    if version == command {
        return Ok(());
    }
    let exe = std::env::current_exe().unwrap_or_else(|_| "beamtalk".into());
    // <lib>/beamtalk_workspace/ebin
    let ebin = &runtime.workspace_ebin;
    let lib = ebin.ancestors().nth(2).unwrap_or(ebin);
    Err(miette!(
        "Version mismatch: this command is beamtalk {command}, but its runtime is beamtalk \
         {version}. No node was started.\n  \
         Command: {}\n  \
         Runtime: {}\n\
         {}",
        exe.display(),
        lib.display(),
        remedy(env)
    ))
}

/// How to get a command and a runtime of one version.
pub(crate) fn remedy(env: &Env) -> String {
    remedy_for(
        std::env::current_exe().ok().as_deref(),
        env.var_os("BEAMTALK_RUNTIME_DIR"),
    )
}

fn remedy_for(exe: Option<&Path>, runtime_override: Option<&OsStr>) -> String {
    let rebuild = if let Some(checkout) = exe.and_then(repl_startup::dist_checkout) {
        format!(
            "Run `just dist` in {} to build both again (`just build` leaves dist/ as it is).",
            checkout.display()
        )
    } else if let Some(runtime) = exe.and_then(repl_startup::installed_runtime_of) {
        reinstall(&runtime)
    } else if exe.is_some_and(is_release_build) {
        "Run `just build-release` in the Beamtalk checkout to build both again.".to_string()
    } else {
        "Run `just build` in the Beamtalk checkout to build both again.".to_string()
    };
    match runtime_override {
        Some(dir) => format!(
            "BEAMTALK_RUNTIME_DIR is set to {}: unset it to use this command's own runtime. {rebuild}",
            dir.display()
        ),
        None => rebuild,
    }
}

/// Whether `exe` is a `cargo build --release` build, which `just build` leaves as it is.
fn is_release_build(exe: &Path) -> bool {
    exe.parent()
        .is_some_and(|dir| dir.ends_with("target/release"))
}

fn reinstall(runtime: &Path) -> String {
    if cfg!(windows) {
        // <prefix>/lib/beamtalk
        let prefix = runtime.ancestors().nth(2).unwrap_or(runtime);
        format!(
            "Install Beamtalk again: delete the folder {} and extract the release archive.",
            prefix.display()
        )
    } else {
        "Install Beamtalk again with the installer, with the options you used before: \
         `curl -fsSL https://beamtalk.dev/install.sh | sh`"
            .to_string()
    }
}

/// `error`, a failed connection's message, with what to do if it is a version
/// mismatch and this command is a copy in a checkout's `dist/`: the node can
/// only advise `just build`, which leaves that copy as it is.
pub(crate) fn with_dist_advice(error: String) -> String {
    let exe = std::env::current_exe().ok();
    with_dist_advice_for(error, exe.as_deref())
}

fn with_dist_advice_for(error: String, exe: Option<&Path>) -> String {
    if handshake::version_mismatch(&error).is_none() {
        return error;
    }
    match exe.and_then(repl_startup::dist_checkout) {
        Some(checkout) => format!(
            "{error}\nThis command is the copy in {}, which `just dist` builds and `just build` \
             leaves as it is.",
            checkout.join("dist").display()
        ),
        None => error,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    /// `<dir>/<prefix>/bin/beamtalk` with a runtime of its own.
    fn installed(dir: &Path, prefix: &str) -> PathBuf {
        let prefix = dir.join(prefix);
        let ebin = prefix.join("lib/beamtalk/lib/beamtalk_runtime/ebin");
        std::fs::create_dir_all(&ebin).unwrap();
        std::fs::write(ebin.join("beamtalk.beam"), "").unwrap();
        std::fs::create_dir_all(prefix.join("bin")).unwrap();
        let exe = prefix.join("bin/beamtalk");
        std::fs::write(&exe, "").unwrap();
        exe
    }

    fn checkout() -> tempfile::TempDir {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir(dir.path().join("runtime")).unwrap();
        std::fs::write(dir.path().join("runtime/rebar.config"), "").unwrap();
        dir
    }

    #[test]
    fn the_remedy_is_the_command_that_builds_this_copy() {
        let checkout = checkout();
        let root = checkout.path();
        let of = |exe: &Path| remedy_for(Some(exe), None);
        assert!(of(&installed(root, "dist")).contains("`just dist`"));
        assert!(of(&root.join("target/debug/beamtalk")).contains("`just build`"));
        assert!(of(&root.join("target/release/beamtalk")).contains("`just build-release`"));
        // Not a checkout's `dist`, whatever its name.
        for prefix in ["elsewhere", "elsewhere/dist"] {
            let said = of(&installed(root, prefix));
            assert!(said.contains("Install Beamtalk again"), "{said}");
            assert!(!said.contains("just "), "{said}");
        }
    }

    #[test]
    fn a_runtime_named_by_the_environment_is_said() {
        let said = remedy_for(None, Some(OsStr::new("/elsewhere/runtime")));
        assert!(
            said.contains("BEAMTALK_RUNTIME_DIR is set to /elsewhere/runtime"),
            "{said}"
        );
        assert!(said.contains("`just build`"), "{said}");
    }

    #[test]
    fn only_a_mismatch_in_a_dist_copy_gains_the_advice() {
        let checkout = checkout();
        let dist = installed(checkout.path(), "dist");
        let mismatch = "Version mismatch: client is beamtalk 1 protocol 2, this workspace node is \
                        beamtalk 3 protocol 2.";
        let said = with_dist_advice_for(mismatch.to_string(), Some(&dist));
        assert!(
            said.starts_with(mismatch) && said.contains("`just dist`"),
            "{said}"
        );
        let debug = checkout.path().join("target/debug/beamtalk");
        assert_eq!(
            with_dist_advice_for(mismatch.to_string(), Some(&debug)),
            mismatch
        );
        assert_eq!(
            with_dist_advice_for("no answer".to_string(), Some(&dist)),
            "no answer"
        );
    }

    #[test]
    fn a_runtime_is_refused_only_for_another_version() {
        let dir = tempfile::tempdir().unwrap();
        let env = Env::from_pairs(std::iter::empty::<(&str, &str)>());
        let runtime = repl_startup::beam_paths(dir.path());
        assert!(
            require_matching_runtime(&env, &runtime).is_ok(),
            "it does not say"
        );

        std::fs::create_dir_all(&runtime.workspace_ebin).unwrap();
        let app = runtime.workspace_ebin.join("beamtalk_workspace.app");
        let write = |version: &str| {
            let app_term =
                format!("{{application, beamtalk_workspace, [{{vsn, \"{version}\"}}]}}.");
            std::fs::write(&app, app_term).unwrap();
        };
        write(handshake::beamtalk_version());
        assert!(require_matching_runtime(&env, &runtime).is_ok());
        write("0.0.0-stale");
        let said = require_matching_runtime(&env, &runtime)
            .unwrap_err()
            .to_string();
        let first = said.lines().next().unwrap();
        assert!(first.contains(handshake::beamtalk_version()), "{said}");
        assert!(first.contains("0.0.0-stale"), "{said}");
        assert!(said.contains("`just build`"), "{said}");
    }
}
