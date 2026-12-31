// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What a person sees who runs `beamtalk` on a terminal.

use portable_pty::{CommandBuilder, PtySize, native_pty_system};
use std::io::Read;
use std::path::Path;

/// What a terminal shows of the shell command `script`, in which `"$0"` is
/// `beamtalk`.
pub fn shown(project: &Path, script: &str, env: &[(&str, &str)]) -> String {
    let pair = native_pty_system()
        .openpty(PtySize {
            rows: 40,
            cols: 200,
            pixel_width: 0,
            pixel_height: 0,
        })
        .expect("open a pseudo terminal");
    let mut cmd = CommandBuilder::new("sh");
    cmd.args(["-c", script]);
    cmd.arg(super::beamtalk_binary());
    cmd.cwd(project);
    cmd.env_remove("NO_COLOR");
    cmd.env_remove("RUST_LOG");
    cmd.env("TERM", "xterm");
    for (key, value) in super::test_env() {
        if key != "NO_COLOR" {
            cmd.env(key, value);
        }
    }
    for (key, value) in env {
        cmd.env(key, value);
    }
    let mut child = pair.slave.spawn_command(cmd).expect("start the shell");
    drop(pair.slave);
    let mut reader = pair.master.try_clone_reader().expect("terminal reader");
    let mut shown = Vec::new();
    let mut chunk = [0u8; 4096];
    // Linux ends the output of a closed terminal with an error.
    while let Ok(read @ 1..) = reader.read(&mut chunk) {
        shown.extend_from_slice(&chunk[..read]);
    }
    child.wait().expect("wait for the shell");
    String::from_utf8_lossy(&shown).replace("\r\n", "\n")
}
