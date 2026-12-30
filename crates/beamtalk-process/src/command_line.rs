// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Find running processes by their command line (BT-7478).
//!
//! `erl -detached` forks twice, so whoever spawns a node doesn't learn its PID. What the
//! node was started with stays the same through that, and can hold a name of its own.

use std::io;

/// The command line of the running process `pid`, its arguments separated by spaces.
/// `None` if it has ended or can't be read.
#[must_use]
pub fn of(pid: u32) -> Option<String> {
    #[cfg(target_os = "linux")]
    {
        let raw = std::fs::read(format!("/proc/{pid}/cmdline")).ok()?;
        let text = String::from_utf8_lossy(&raw).replace('\0', " ");
        // A process that has ended but still is in the table has none.
        (!text.is_empty()).then_some(text)
    }
    #[cfg(all(unix, not(target_os = "linux")))]
    {
        let table = ps(&["-p", &pid.to_string()]).ok()?;
        table
            .into_iter()
            .find(|(of, _)| *of == pid)
            .map(|(_, line)| line)
    }
    #[cfg(windows)]
    {
        crate::winproc::command_line(pid)
    }
}

/// The running processes, other than this one, with `text` in their command line. One of
/// another user may be missing.
///
/// A process that is just being given its program counts with that one's command line. On
/// systems other than Linux and Windows it can be missing.
///
/// This looks at one process after the other, so one that is forked meanwhile can be
/// missing too, if the one that forks it ends before its turn comes.
///
/// # Errors
///
/// The processes can't be listed.
pub fn running_with(text: &str) -> io::Result<Vec<u32>> {
    let mut found = table()?;
    found.retain(|(pid, line)| *pid != std::process::id() && line.contains(text));
    Ok(found.into_iter().map(|(pid, _)| pid).collect())
}

#[cfg(target_os = "linux")]
fn table() -> io::Result<Vec<(u32, String)>> {
    let mut found = Vec::new();
    for entry in std::fs::read_dir("/proc")?.flatten() {
        let Some(pid) = entry
            .file_name()
            .to_str()
            .and_then(|name| name.parse().ok())
        else {
            continue;
        };
        if let Some(line) = of_once_started(pid)? {
            found.push((pid, line));
        }
    }
    Ok(found)
}

/// [`of`], and for a process that is just being given another program what it has then.
#[cfg(target_os = "linux")]
fn of_once_started(pid: u32) -> io::Result<Option<String>> {
    const LIMIT: std::time::Duration = std::time::Duration::from_secs(10);
    let deadline = std::time::Instant::now() + LIMIT;
    loop {
        let line = of(pid);
        let starts = line.is_none()
            && std::fs::read_to_string(format!("/proc/{pid}/stat"))
                .is_ok_and(|stat| is_in_exec(&stat))
            && is_own(pid);
        // It may have got its command line between the two.
        if !starts {
            return Ok(line.or_else(|| of(pid)));
        }
        if std::time::Instant::now() >= deadline {
            return Err(io::Error::new(
                io::ErrorKind::TimedOut,
                format!(
                    "process {pid} has had no command line for {} s",
                    LIMIT.as_secs()
                ),
            ));
        }
        std::thread::sleep(std::time::Duration::from_millis(1));
    }
}

/// Whether a `/proc/<pid>/stat` line is of a process in the middle of `execve`: it has its
/// new memory (field 23), but not yet the end of its arguments there (field 49, set after
/// their start). Whoever spawned it can go on already. One that has ended, and a thread of
/// the kernel, have no memory.
#[cfg(any(target_os = "linux", all(unix, test)))]
fn is_in_exec(stat: &str) -> bool {
    use crate::proc_stat::field;
    field(stat, 23).is_some_and(|size| size != "0") && field(stat, 49) == Some("0")
}

/// Whether the process is of this user. For one of another, `stat` hides field 49.
#[cfg(target_os = "linux")]
fn is_own(pid: u32) -> bool {
    use std::os::unix::fs::MetadataExt as _;
    // SAFETY: `geteuid` has no preconditions and can't fail.
    let own = unsafe { libc::geteuid() };
    std::fs::metadata(format!("/proc/{pid}")).is_ok_and(|dir| dir.uid() == own)
}

#[cfg(all(unix, not(target_os = "linux")))]
fn table() -> io::Result<Vec<(u32, String)>> {
    ps(&["-A"])
}

#[cfg(windows)]
fn table() -> io::Result<Vec<(u32, String)>> {
    let processes = crate::winproc::processes();
    if processes.is_empty() {
        return Err(io::Error::other("no process table"));
    }
    Ok(processes
        .into_iter()
        .filter_map(|process| Some((process.pid, of(process.pid)?)))
        .collect())
}

/// The PIDs and command lines from `ps`, of the processes that `which` selects. Used where
/// there is no `/proc`; compiled on every Unix so that its test runs on Linux too.
#[cfg(unix)]
#[cfg_attr(target_os = "linux", allow(dead_code, reason = "tests only on Linux"))]
fn ps(which: &[&str]) -> io::Result<Vec<(u32, String)>> {
    let output = std::process::Command::new("ps")
        .args(which)
        .args(["-ww", "-o", "pid=", "-o", "args="])
        .stdin(std::process::Stdio::null())
        .output()?;
    // With `-p` it also fails when there is no such process.
    if !output.status.success() && which == ["-A"] {
        return Err(io::Error::other(format!("ps: {}", output.status)));
    }
    Ok(String::from_utf8_lossy(&output.stdout)
        .lines()
        .filter_map(|line| {
            let (pid, line) = line.trim_start().split_once(' ')?;
            Some((pid.parse().ok()?, line.to_owned()))
        })
        .collect())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_process_is_found_by_its_arguments_until_it_has_ended() {
        let name = format!("bt7478-{}-once", std::process::id());
        // Waits for input that never comes.
        let search = if cfg!(windows) { "findstr" } else { "grep" };
        let mut child = std::process::Command::new(search)
            .arg(&name)
            .stdin(std::process::Stdio::piped())
            .spawn()
            .unwrap();

        assert_eq!(running_with(&name).unwrap(), [child.id()]);
        assert!(of(child.id()).unwrap().contains(&name));
        #[cfg(unix)]
        {
            let from_ps = ps(&["-A"]).unwrap();
            assert!(
                from_ps
                    .iter()
                    .any(|(pid, line)| *pid == child.id() && line.contains(&name))
            );
        }
        child.kill().unwrap();
        // Also before anyone has collected its exit status.
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(30);
        while !running_with(&name).unwrap().is_empty() {
            assert!(std::time::Instant::now() < deadline, "it is still found");
        }
        child.wait().unwrap();
        assert_eq!(of(child.id()), None);
    }

    /// `spawn` returns while the child is still in `execve`, now and then.
    #[test]
    fn a_process_is_found_as_soon_as_it_is_spawned() {
        for turn in 0..200 {
            let name = format!("bt7478-{}-turn-{turn}", std::process::id());
            let search = if cfg!(windows) { "findstr" } else { "grep" };
            let mut child = std::process::Command::new(search)
                .arg(&name)
                .stdin(std::process::Stdio::piped())
                .spawn()
                .unwrap();
            let found = running_with(&name);
            child.kill().unwrap();
            child.wait().unwrap();
            assert_eq!(found.unwrap(), [child.id()], "turn {turn}");
        }
    }

    #[cfg(unix)]
    #[test]
    fn only_a_process_with_memory_but_no_arguments_is_in_exec() {
        let stat = |size: &str, arguments: &str| {
            let mut fields = vec!["1"; 52];
            (fields[1], fields[2]) = ("(a b)", "R");
            (fields[22], fields[48]) = (size, arguments);
            fields.join(" ")
        };
        assert!(is_in_exec(&stat("4096", "0")));
        assert!(
            !is_in_exec(&stat("4096", "140000")),
            "it has none, or cleared them"
        );
        assert!(!is_in_exec(&stat("0", "0")), "it has ended");
    }

    #[test]
    fn this_process_is_not_among_those_found() {
        let own = of(std::process::id()).unwrap();
        assert!(
            !running_with(own.trim())
                .unwrap()
                .contains(&std::process::id())
        );
    }
}
