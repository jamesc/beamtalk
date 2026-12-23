// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Tell a node on Windows that its stdin is not a console (BT-7004).
//!
//! Erlang/OTP takes the null device (`prog < NUL`, a service, a CI step) for a
//! console, and its first read of stdin then ends the node's stdout too. The
//! node cannot tell the two apart, but whoever starts it can. The node's side,
//! and why it is needed, is `beamtalk_null_stdin.erl`.
//!
//! Each launcher decides anew, so a node never goes by what an outer launcher
//! found about another stdin.

use std::process::{Command, Stdio};

/// Set to `1` for a node whose stdin is not a console. Windows only.
pub const STDIN_REDIRECTED_ENV: &str = "BEAMTALK_STDIN_REDIRECTED";

/// Set [`STDIN_REDIRECTED_ENV`] on a node that inherits this process's stdin.
pub fn mark_redirected_stdin(cmd: &mut Command) {
    #[cfg(windows)]
    if std::io::IsTerminal::is_terminal(&std::io::stdin()) {
        cmd.env_remove(STDIN_REDIRECTED_ENV);
    } else {
        cmd.env(STDIN_REDIRECTED_ENV, "1");
    }
    #[cfg(not(windows))]
    let _ = cmd;
}

/// Start a node with the null device as its stdin, and say so. The runtime ends
/// the input when it starts; a node that runs code of the user before that must
/// begin its first `-eval` with [`END_NULL_STDIN_FRAGMENT`].
pub fn null_stdin(cmd: &mut Command) {
    cmd.stdin(Stdio::null());
    #[cfg(windows)]
    cmd.env(STDIN_REDIRECTED_ENV, "1");
}

/// The node's side of [`null_stdin`], for the start of an `-eval`. `beamtalk
/// run`, an escript and a release call the same function from their entry code.
pub const END_NULL_STDIN_FRAGMENT: &str = "ok = beamtalk_null_stdin:end_input_if_null(), ";

/// The same as [`mark_redirected_stdin`] for a `.cmd` launcher, as lines to put before the node's start.
/// `timeout /t 0` reads nothing and returns at once; it fails when stdin is not
/// a console. Without `timeout.exe` (Nano Server) nothing is known, and stdin
/// is left as it is.
pub const PROBE_STDIN_CMD: &str = r#"set "BEAMTALK_STDIN_REDIRECTED="
if exist "%SystemRoot%\System32\timeout.exe" (
    "%SystemRoot%\System32\timeout.exe" /t 0 >nul 2>nul || set "BEAMTALK_STDIN_REDIRECTED=1"
)"#;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_cmd_probe_sets_the_variable_the_node_reads() {
        assert!(PROBE_STDIN_CMD.starts_with(&format!("set \"{STDIN_REDIRECTED_ENV}=\"")));
        assert!(PROBE_STDIN_CMD.contains(&format!("|| set \"{STDIN_REDIRECTED_ENV}=1\"")));
    }
}
