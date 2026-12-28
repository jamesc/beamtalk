// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Locating the `beamtalk-compiler-port` binary (BT-4674).
//!
//! One rule for every site that hands the binary to a BEAM node (`run`,
//! `repl`, `test`, `test-script`, `test-docs`, workspace startup): a
//! user-provided `BEAMTALK_COMPILER_PORT_BIN` wins, otherwise the binary next to
//! the running `beamtalk` executable, with the platform's executable suffix. A
//! release prefers the latter ([`release_compiler_port_binary`]).

use crate::env::Env;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Environment variable naming the compiler port binary.
pub const COMPILER_PORT_BIN_ENV: &str = "BEAMTALK_COMPILER_PORT_BIN";

/// Environment variable naming the `beamtalk` command, which a workspace node runs
/// to build a changed dependency (`beamtalk deps build`).
pub const CLI_BIN_ENV: &str = "BEAMTALK_CLI_BIN";

/// File name of the compiler port binary on this platform.
#[must_use]
pub fn compiler_port_file_name() -> String {
    beamtalk_env::binary_file_name(COMPILER_PORT_NAME)
}

/// The compiler port binary's name, without the platform suffix.
const COMPILER_PORT_NAME: &str = "beamtalk-compiler-port";

/// The compiler port binary sitting in `bin_dir`, if it is a file.
#[must_use]
pub fn compiler_port_in(bin_dir: &Path) -> Option<PathBuf> {
    beamtalk_env::binary_in(bin_dir, COMPILER_PORT_NAME)
}

/// Resolve the compiler port binary: the `BEAMTALK_COMPILER_PORT_BIN`
/// override (taken as given, e.g. a Nix/Homebrew wrapper), else the binary
/// next to the current executable. `None` when neither exists.
#[must_use]
pub fn compiler_port_binary(env: &Env) -> Option<PathBuf> {
    resolve(
        env.var_os(COMPILER_PORT_BIN_ENV).map(PathBuf::from),
        std::env::current_exe().ok().as_deref(),
    )
}

/// The compiler port binary for a release: the one next to the current
/// executable, and the `BEAMTALK_COMPILER_PORT_BIN` override only when there is
/// none. Every node the CLI starts has the variable set ([`pin_node_binaries`]), so
/// a release built from such a node by another installation would else pack a
/// compiler that is not its own (BT-7278).
#[must_use]
pub fn release_compiler_port_binary(env: &Env) -> Option<PathBuf> {
    beamtalk_env::sibling_binary(COMPILER_PORT_NAME).or_else(|| compiler_port_binary(env))
}

/// Hand a node the compiler port and the `beamtalk` command of this toolchain.
///
/// Every node that may compile gets them (BT-7333): one that is not told looks in
/// a Cargo project's `target` and then on `PATH`, where another toolchain's may be.
/// Call it after any `env_clear()`.
pub fn pin_node_binaries(cmd: &mut Command, env: &Env) {
    cmd.envs(node_binaries(env));
}

/// The binaries a node runs, each with the variable that names it to the node.
fn node_binaries(env: &Env) -> Vec<(&'static str, PathBuf)> {
    let cli = env.var_os(CLI_BIN_ENV).map(PathBuf::from).or_else(|| {
        let exe = std::env::current_exe().ok()?;
        beamtalk_env::binary_in(exe.parent()?, "beamtalk")
    });
    [
        (COMPILER_PORT_BIN_ENV, compiler_port_binary(env)),
        (CLI_BIN_ENV, cli),
    ]
    .into_iter()
    .filter_map(|(name, binary)| Some((name, binary?)))
    .collect()
}

fn resolve(override_path: Option<PathBuf>, current_exe: Option<&Path>) -> Option<PathBuf> {
    override_path.or_else(|| compiler_port_in(current_exe?.parent()?))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn file_name_carries_platform_suffix() {
        let name = compiler_port_file_name();
        assert!(name.starts_with("beamtalk-compiler-port"));
        assert_eq!(
            Path::new(&name)
                .extension()
                .is_some_and(|ext| ext.eq_ignore_ascii_case("exe")),
            cfg!(windows),
            "`.exe` suffix iff Windows: {name}"
        );
    }

    #[test]
    fn finds_sibling_with_platform_suffix() {
        let dir = tempfile::tempdir().unwrap();
        let exe = dir
            .path()
            .join(format!("beamtalk{}", std::env::consts::EXE_SUFFIX));
        assert_eq!(resolve(None, Some(&exe)), None, "absent binary");
        let port = dir.path().join(compiler_port_file_name());
        std::fs::write(&port, b"").unwrap();
        assert_eq!(resolve(None, Some(&exe)), Some(port));
    }

    #[test]
    fn override_wins_over_sibling() {
        let dir = tempfile::tempdir().unwrap();
        let exe = dir.path().join("beamtalk");
        std::fs::write(dir.path().join(compiler_port_file_name()), b"").unwrap();
        let wrapper = PathBuf::from("/nix/store/wrapper/compiler-port");
        assert_eq!(resolve(Some(wrapper.clone()), Some(&exe)), Some(wrapper));
    }
}
