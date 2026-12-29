// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Scripts that tests write and then run.

use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};
use std::process::Command;

/// Write the program `dir/name`, which can be run at once.
///
/// It is produced by an out-of-process `cp` rather than by writing it directly,
/// to avoid `ETXTBSY` ("Text file busy") when it is `exec`'d. A file *this*
/// process has open for writing is inherited by any concurrent `fork()` — every
/// other test in this binary that calls `Command::spawn` forks — and the forked
/// child keeps that descriptor open until it `exec`s. The kernel refuses to
/// `exec` a file any process holds open for writing, so a sibling fork landing
/// inside the write window here makes our own spawn fail. Copying via a child
/// process means the program's inode is never write-open in this process, so no
/// sibling fork can ever inherit a writer for it (`chmod` below opens nothing).
pub(crate) fn write(dir: &Path, name: &str, content: &str) -> PathBuf {
    std::fs::create_dir_all(dir).unwrap();
    let source = dir.join(format!("{name}.source"));
    std::fs::write(&source, content).unwrap();

    let path = dir.join(name);
    let status = Command::new("cp")
        .arg(&source)
        .arg(&path)
        .status()
        .expect("cp should be runnable");
    assert!(
        status.success(),
        "cp {} -> {} failed: {status}",
        source.display(),
        path.display()
    );
    std::fs::remove_file(source).unwrap();

    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    path
}
