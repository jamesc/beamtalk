// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! BT-5413: `beamtalk-lsp` exits on the `exit` notification after
//! `shutdown`, with code 0, while its stdin is still open. The steps are
//! beamtalk-uat's J6 "the LSP exits on the exit notification after shutdown,
//! as the protocol says". Before the fix the process ran until the client
//! closed stdin.

mod support;

use std::process::Command;
use std::time::Duration;

#[test]
fn exits_with_code_0_on_exit_after_shutdown_with_stdin_open_bt_5413() {
    let project = tempfile::tempdir().expect("tempdir");
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_beamtalk-lsp"));
    cmd.current_dir(project.path());
    let (mut child, mut stdin, rx) = support::start_initialized(cmd, Some(project.path()));
    support::shutdown_and_exit(&mut stdin, &rx);

    // stdin stays open (held in `stdin`) while we wait for the process.
    let status = support::wait_exit(&mut child, Duration::from_secs(10));
    drop(stdin);
    assert_eq!(status.code(), Some(0), "exit status after shutdown + exit");
}
