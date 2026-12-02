// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Explaining an output directory that an epmd still holds (BT-5381).
//!
//! **DDD Context:** Build System — Packaging
//!
//! epmd outlives the node that started it. A release built before BT-5381
//! started epmd from its own bundled ERTS (`<dir>\erts-*\bin\epmd.exe`), and
//! in the launcher's working directory (often `<dir>`). Windows will not move
//! a directory while a process runs an executable from it or works in it.
//! So `beamtalk release --output <dir>` could not set the previous release
//! aside after `stop`, and failed with a bare "os error 32". The launcher now
//! starts epmd from outside the release directory, in epmd's own directory.
//! This module covers a directory that an epmd still holds: it names the
//! process and says how to stop it, instead of the bare OS error.

use camino::{Utf8Path, Utf8PathBuf};

/// A running epmd process that may hold a release directory.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct EpmdHolder {
    pub pid: u32,
    pub exe: Utf8PathBuf,
    /// Its executable lies inside the release directory. Otherwise it may
    /// still hold it as its working directory, which this cannot see.
    pub inside: bool,
    pub state: EpmdState,
}

/// What the holder's own epmd port reports.
// Built only by the Windows process walk (and the tests).
#[cfg_attr(not(windows), allow(dead_code))]
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum EpmdState {
    /// It listens on `port` and answers with these registered nodes (none:
    /// it is idle and safe to stop).
    Answering { port: u16, names: Vec<String> },
    /// Its port could not be found, or it did not answer there.
    Unknown,
}

/// The errors Windows reports for a rename of a directory that a running
/// executable is in: `ERROR_SHARING_VIOLATION` ("The process cannot access the
/// file because it is being used by another process", os error 32), and on
/// some paths through the rename API `ERROR_ACCESS_DENIED` (5).
const LOCKED_DIR_ERRORS: [i32; 2] = [32, 5];

/// If `err`, from moving `release_dir` aside, is the error a running program
/// inside it causes and an epmd is running, the message that explains it:
/// the epmd processes that run from inside `release_dir`, or, when none
/// does, every running epmd (one started with its working directory inside
/// `release_dir` holds it just the same). `None` otherwise: the caller
/// reports `err` as before.
pub(super) fn explain_move_failure(release_dir: &Utf8Path, err: &std::io::Error) -> Option<String> {
    if !cfg!(windows) || !is_locked_dir_error(err) {
        return None;
    }
    explain_with(release_dir, &running_epmds(release_dir))
}

/// Whether `err` is one Windows reports for a directory something holds.
fn is_locked_dir_error(err: &std::io::Error) -> bool {
    err.raw_os_error()
        .is_some_and(|c| LOCKED_DIR_ERRORS.contains(&c))
}

/// The message for `epmds`, or `None` when no epmd is running.
fn explain_with(release_dir: &Utf8Path, epmds: &[EpmdHolder]) -> Option<String> {
    (!epmds.is_empty()).then(|| locked_by_epmd_message(release_dir, epmds))
}

/// The explanation for an output directory that `holders` keep from moving.
pub(super) fn locked_by_epmd_message(release_dir: &Utf8Path, holders: &[EpmdHolder]) -> String {
    use std::fmt::Write;

    let inside: Vec<&EpmdHolder> = holders.iter().filter(|h| h.inside).collect();
    let (mut msg, shown) = if inside.is_empty() {
        (
            format!(
                "Failed to move the existing '{release_dir}' aside: a program still has it \
                 open. epmd (the Erlang port mapper) keeps running after its nodes stop, and \
                 one started with its working directory inside this directory keeps Windows \
                 from moving it. These epmd processes are running:"
            ),
            holders.iter().collect::<Vec<_>>(),
        )
    } else {
        (
            format!(
                "Failed to move the existing '{release_dir}' aside: epmd (the Erlang port \
                 mapper) is still running from inside it, and Windows does not move a \
                 directory while a program runs from it."
            ),
            inside,
        )
    };
    for h in shown {
        let _ = write!(msg, "\n\n  pid {}: {}\n  ", h.pid, h.exe);
        match &h.state {
            EpmdState::Answering { port, names } if names.is_empty() => {
                let _ = write!(
                    msg,
                    "It listens on port {port} and no node is registered with it, so it is \
                     safe to stop. Run:\n    set ERL_EPMD_PORT={port}\n    \"{}\" -kill",
                    h.exe
                );
            }
            EpmdState::Answering { port, names } => {
                let _ = write!(
                    msg,
                    "It listens on port {port}, and these nodes are still registered with it: \
                     {}. Stop them first (`bin\\<name>.cmd stop`), then run:\n    set \
                     ERL_EPMD_PORT={port}\n    \"{}\" -kill",
                    names.join(", "),
                    h.exe
                );
            }
            EpmdState::Unknown => {
                let _ = write!(
                    msg,
                    "Its port could not be determined. Stop the nodes that use it, then end it \
                     with:\n    taskkill /PID {}",
                    h.pid
                );
            }
        }
    }
    msg.push_str(
        "\n\nThen run `beamtalk release` again. A release built by this beamtalk starts epmd \
         from outside the release directory, so this happens at most once per directory.",
    );
    msg
}

/// Every running `epmd.exe`, whether its executable lies inside `dir`, and
/// what its own port reports.
#[cfg(windows)]
fn running_epmds(dir: &Utf8Path) -> Vec<EpmdHolder> {
    use beamtalk_process::winproc;

    let Ok(dir) = std::fs::canonicalize(dir.as_std_path()) else {
        return Vec::new();
    };
    winproc::processes()
        .into_iter()
        .filter(|p| p.exe_name.eq_ignore_ascii_case("epmd.exe"))
        .filter_map(|p| {
            let exe = winproc::image_path(p.pid)?;
            let inside = std::fs::canonicalize(&exe).is_ok_and(|e| e.starts_with(&dir));
            // epmd listens on one port; ask it there, not on this process's
            // ERL_EPMD_PORT, which may name a different epmd.
            let state = match winproc::listening_tcp_ports(p.pid).as_slice() {
                [port] => match beamtalk_workspace::epmd::query_epmd_names_at(*port) {
                    Ok(Some(names)) => EpmdState::Answering { port: *port, names },
                    _ => EpmdState::Unknown,
                },
                _ => EpmdState::Unknown,
            };
            Some(EpmdHolder {
                pid: p.pid,
                exe: Utf8PathBuf::from(exe),
                inside,
                state,
            })
        })
        .collect()
}

/// Only Windows refuses to move a directory a running program is in.
#[cfg(not(windows))]
fn running_epmds(_dir: &Utf8Path) -> Vec<EpmdHolder> {
    Vec::new()
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXE: &str = r"C:\work\deploy\erts-17.1.2\bin\epmd.exe";

    fn holder(state: EpmdState) -> EpmdHolder {
        EpmdHolder {
            pid: 2240,
            exe: Utf8PathBuf::from(EXE),
            inside: true,
            state,
        }
    }

    #[test]
    fn idle_epmd_message_names_the_process_and_the_kill_command() {
        let msg = locked_by_epmd_message(
            Utf8Path::new(r"C:\work\deploy"),
            &[holder(EpmdState::Answering {
                port: 53501,
                names: vec![],
            })],
        );
        assert!(
            msg.contains(r"Failed to move the existing 'C:\work\deploy' aside"),
            "{msg}"
        );
        assert!(msg.contains("epmd (the Erlang port mapper)"), "{msg}");
        assert!(msg.contains(&format!("pid 2240: {EXE}")), "{msg}");
        assert!(
            msg.contains("listens on port 53501 and no node is registered"),
            "{msg}"
        );
        assert!(msg.contains("safe to stop"), "{msg}");
        assert!(msg.contains("set ERL_EPMD_PORT=53501"), "{msg}");
        assert!(msg.contains(&format!("\"{EXE}\" -kill")), "{msg}");
        assert!(msg.contains("run `beamtalk release` again"), "{msg}");
        assert!(!msg.contains("os error"), "{msg}");
    }

    #[test]
    fn busy_epmd_message_says_to_stop_the_nodes_first() {
        let msg = locked_by_epmd_message(
            Utf8Path::new(r"C:\work\deploy"),
            &[holder(EpmdState::Answering {
                port: 4369,
                names: vec!["hello_release".into()],
            })],
        );
        assert!(
            msg.contains("these nodes are still registered with it: hello_release"),
            "{msg}"
        );
        assert!(msg.contains("Stop them first"), "{msg}");
        assert!(msg.contains("set ERL_EPMD_PORT=4369"), "{msg}");
        assert!(!msg.contains("safe to stop"), "{msg}");
    }

    #[test]
    fn epmd_with_unknown_port_message_offers_taskkill_only() {
        let msg = locked_by_epmd_message(
            Utf8Path::new(r"C:\work\deploy"),
            &[holder(EpmdState::Unknown)],
        );
        assert!(msg.contains("taskkill /PID 2240"), "{msg}");
        assert!(!msg.contains("ERL_EPMD_PORT"), "{msg}");
        assert!(!msg.contains("safe to stop"), "{msg}");
    }

    /// No epmd runs from inside: every running one is listed, since one
    /// whose working directory is inside holds the directory just the same.
    #[test]
    fn epmd_outside_the_dir_is_listed_as_a_possible_holder() {
        let host = EpmdHolder {
            pid: 3100,
            exe: Utf8PathBuf::from(r"C:\Program Files\Erlang OTP\erts-16.4\bin\epmd.exe"),
            inside: false,
            state: EpmdState::Answering {
                port: 53501,
                names: vec![],
            },
        };
        let msg = locked_by_epmd_message(Utf8Path::new(r"C:\work\deploy"), &[host]);
        assert!(msg.contains("a program still has it open"), "{msg}");
        assert!(
            msg.contains("working directory inside this directory"),
            "{msg}"
        );
        assert!(msg.contains("pid 3100"), "{msg}");
        assert!(msg.contains("set ERL_EPMD_PORT=53501"), "{msg}");
        assert!(!msg.contains("still running from inside it"), "{msg}");

        // With one inside, only that one is named.
        let outside = EpmdHolder {
            inside: false,
            pid: 3100,
            ..holder(EpmdState::Unknown)
        };
        let msg = locked_by_epmd_message(
            Utf8Path::new(r"C:\work\deploy"),
            &[outside, holder(EpmdState::Unknown)],
        );
        assert!(msg.contains("still running from inside it"), "{msg}");
        assert!(msg.contains("pid 2240"), "{msg}");
        assert!(!msg.contains("pid 3100"), "{msg}");
    }

    /// Only the errors a held directory causes are explained, and only
    /// while an epmd runs. (The live process walk is not used here: a CI
    /// runner may have a host epmd running.)
    #[test]
    fn other_move_errors_are_left_alone() {
        for code in LOCKED_DIR_ERRORS {
            assert!(is_locked_dir_error(&std::io::Error::from_raw_os_error(
                code
            )));
        }
        assert!(!is_locked_dir_error(&std::io::Error::from(
            std::io::ErrorKind::NotFound
        )));
        let dir = Utf8Path::new(r"C:\work\deploy");
        assert_eq!(explain_with(dir, &[]), None);
        assert!(explain_with(dir, &[holder(EpmdState::Unknown)]).is_some());
        // Off Windows a rename never fails this way, so nothing is explained.
        if !cfg!(windows) {
            let err = std::io::Error::from_raw_os_error(32);
            assert_eq!(explain_move_failure(dir, &err), None);
        }
    }
}
