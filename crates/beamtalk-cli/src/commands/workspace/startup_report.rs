// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! How a detached node's start-up ended (BT-6761).
//!
//! **DDD Context:** Workspace Management
//!
//! The node is detached: it has no stderr of ours and its exit status cannot
//! be collected. `beamtalk_boot_report` (Erlang) therefore writes
//! `startup.status` (`ok`, `exit N` or `crash`) and, on failure, a report
//! block into `startup.log`.

use beamtalk_process::errln;
use std::fmt;
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant};

use miette::Result;

/// The status file the node writes into its workspace directory.
pub(super) const STATUS_FILE: &str = "startup.status";

const REPORT_START: &str = "=== startup report ===";
const REPORT_END: &str = "=== end report ===";
/// Lines of `startup.log` shown when the node left no report.
const TAIL_LINES: usize = 20;
const POLL_INTERVAL: Duration = Duration::from_millis(50);

/// How a node that did not start ended.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Ending {
    /// `Program exit: N` escaped the start.
    Exited(u8),
    /// An error stopped the start.
    Crashed,
    /// The node is gone and said nothing (`erlang:halt`, a kill).
    Unknown,
}

/// The error for a node that ended during start-up.
#[derive(Debug)]
pub struct StartupEnded {
    /// How it ended.
    pub ending: Ending,
    /// What it reported, or the end of its log. Empty when there is neither.
    pub report: String,
    /// Its `startup.log`.
    pub log_path: PathBuf,
}

impl StartupEnded {
    /// The message for the user, naming `subject` as what ended.
    pub fn message(&self, subject: &str) -> String {
        let headline = match self.ending {
            // A status of 0 is not a failure; one line says it all.
            Ending::Exited(0) => {
                return format!(
                    "{subject} exited with status 0 during startup, so it is not running."
                );
            }
            Ending::Exited(status) => {
                format!("{subject} exited with status {status} during startup.")
            }
            Ending::Crashed => format!("{subject} crashed during startup."),
            Ending::Unknown => format!("{subject} ended during startup without saying why."),
        };
        let report = if self.report.is_empty() {
            String::new()
        } else {
            format!("\n{}", self.report)
        };
        format!(
            "{headline}{report}\nStartup log: {}",
            self.log_path.display()
        )
    }
}

impl fmt::Display for StartupEnded {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message("The node"))
    }
}

impl std::error::Error for StartupEnded {}
impl miette::Diagnostic for StartupEnded {}

/// Whether the node in `ws_dir` has said that it started, its application included.
pub(super) fn has_started(ws_dir: &Path) -> bool {
    matches!(read_status(ws_dir), Some(Status::Started))
}

/// Whether the node in `ws_dir` has said that its start failed.
pub(super) fn has_failed(ws_dir: &Path) -> bool {
    matches!(read_status(ws_dir), Some(Status::Ended(_)))
}

/// Wait until the node in `ws_dir` says it started.
///
/// Fails with [`StartupEnded`] when it says it did not, or is gone. A node
/// still starting after `budget` is left to the caller's readiness checks.
/// `while_waiting` is called again and again until then.
pub(super) fn wait_for_boot(
    ws_dir: &Path,
    budget: Duration,
    is_alive: impl Fn() -> bool,
    mut while_waiting: impl FnMut(),
) -> Result<()> {
    let deadline = Instant::now() + budget;
    loop {
        // Liveness first: a node writes its status before it halts, so one
        // that was already gone has written all it ever will.
        let alive = is_alive();
        let ending = match read_status(ws_dir) {
            Some(Status::Started) => return Ok(()),
            Some(Status::Ended(ending)) => ending,
            None if !alive => Ending::Unknown,
            None if Instant::now() >= deadline => {
                errln!(
                    "Warning: the node has not finished starting after {} s.",
                    budget.as_secs()
                );
                return Ok(());
            }
            None => {
                while_waiting();
                std::thread::sleep(POLL_INTERVAL);
                continue;
            }
        };
        let log_path = ws_dir.join("startup.log");
        let log = std::fs::read(&log_path)
            .map(|bytes| String::from_utf8_lossy(&bytes).into_owned())
            .unwrap_or_default();
        return Err(miette::Report::new(StartupEnded {
            ending,
            report: report_from_log(&log),
            log_path,
        }));
    }
}

#[derive(Debug, PartialEq, Eq)]
enum Status {
    Started,
    Ended(Ending),
}

fn read_status(ws_dir: &Path) -> Option<Status> {
    let content = std::fs::read_to_string(ws_dir.join(STATUS_FILE)).ok()?;
    match content.trim() {
        "ok" => Some(Status::Started),
        "crash" => Some(Status::Ended(Ending::Crashed)),
        other => other
            .strip_prefix("exit ")?
            .parse()
            .ok()
            .map(|status| Status::Ended(Ending::Exited(status))),
    }
}

/// The node's report block, or the last lines of a log without one.
fn report_from_log(log: &str) -> String {
    let lines: Vec<&str> = log.lines().collect();
    if let Some(start) = lines.iter().rposition(|line| *line == REPORT_START) {
        return lines[start + 1..]
            .iter()
            .take_while(|line| **line != REPORT_END)
            .copied()
            .collect::<Vec<_>>()
            .join("\n");
    }
    lines[lines.len().saturating_sub(TAIL_LINES)..].join("\n")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn ended(ws: &Path, alive: bool) -> StartupEnded {
        wait_for_boot(ws, Duration::from_secs(5), || alive, || ())
            .expect_err("the node did not start")
            .downcast::<StartupEnded>()
            .expect("a StartupEnded error")
    }

    #[test]
    fn a_started_node_is_ok() {
        let ws = tempfile::tempdir().unwrap();
        std::fs::write(ws.path().join(STATUS_FILE), "ok").unwrap();
        wait_for_boot(ws.path(), Duration::from_secs(5), || true, || ()).unwrap();
    }

    #[test]
    fn a_deliberate_exit_carries_its_status_and_report() {
        let ws = tempfile::tempdir().unwrap();
        std::fs::write(ws.path().join(STATUS_FILE), "exit 3").unwrap();
        std::fs::write(
            ws.path().join("startup.log"),
            "boot noise\n=== startup report ===\n  X is not set\n=== end report ===\nafter\n",
        )
        .unwrap();
        let error = ended(ws.path(), false);
        assert_eq!(error.ending, Ending::Exited(3));
        assert_eq!(error.report, "  X is not set");
        let message = error.message("app");
        assert!(message.starts_with("app exited with status 3 during startup.\n  X is not set\n"));
        assert!(message.contains("startup.log"));
    }

    #[test]
    fn exit_status_zero_is_one_line() {
        let ws = tempfile::tempdir().unwrap();
        std::fs::write(ws.path().join(STATUS_FILE), "exit 0").unwrap();
        assert_eq!(ended(ws.path(), false).message("app").lines().count(), 1);
    }

    #[test]
    fn a_node_gone_without_a_status_shows_the_end_of_its_log() {
        let ws = tempfile::tempdir().unwrap();
        let log = (1..=30)
            .map(|n| format!("line {n}"))
            .collect::<Vec<_>>()
            .join("\n");
        std::fs::write(ws.path().join("startup.log"), log).unwrap();
        let error = ended(ws.path(), false);
        assert_eq!(error.ending, Ending::Unknown);
        assert!(error.report.starts_with("line 11\n"));
        assert!(error.report.ends_with("line 30"));
    }

    #[test]
    fn a_node_still_starting_after_the_budget_is_left_to_the_caller() {
        let ws = tempfile::tempdir().unwrap();
        wait_for_boot(ws.path(), Duration::ZERO, || true, || ()).unwrap();
    }
}
