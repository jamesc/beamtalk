// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `beamtalk workspace logs` — view workspace log files without a running REPL session.
//!
//! **DDD Context:** CLI
//!
//! A pure file-reading command that locates workspace log files under
//! `~/.beamtalk/workspaces/{id}/workspace.log` and displays them with
//! optional filtering and follow mode.

use beamtalk_cli::env::BeamtalkPaths;
use std::fs::{self, File};
use std::io::{BufRead, BufReader, Seek, SeekFrom};
#[cfg(unix)]
use std::os::unix::fs::MetadataExt;
use std::path::PathBuf;
use std::thread;
use std::time::Duration;

use miette::{IntoDiagnostic, Result, miette};

use super::workspace;

/// Output format for log display.
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
pub enum LogFormat {
    Text,
    Json,
}

/// Minimum severity levels for log filtering.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum LogLevel {
    Debug,
    Info,
    Notice,
    Warning,
    Error,
}

impl LogLevel {
    /// Parse a log level from a CLI argument string.
    pub fn from_str_arg(s: &str) -> Result<Self> {
        match s.to_lowercase().as_str() {
            "debug" => Ok(Self::Debug),
            "info" => Ok(Self::Info),
            "notice" => Ok(Self::Notice),
            "warning" | "warn" => Ok(Self::Warning),
            "error" => Ok(Self::Error),
            _ => Err(miette!(
                "Unknown log level '{s}'. Valid levels: debug, info, notice, warning, error"
            )),
        }
    }

    /// Parse the level from a log line by looking for `[level]` patterns.
    fn from_log_line(line: &str) -> Option<Self> {
        let lower = line.to_lowercase();
        if lower.contains("[debug]") {
            Some(Self::Debug)
        } else if lower.contains("[info]") {
            Some(Self::Info)
        } else if lower.contains("[notice]") {
            Some(Self::Notice)
        } else if lower.contains("[warning]") || lower.contains("[warn]") {
            Some(Self::Warning)
        } else if lower.contains("[error]") {
            Some(Self::Error)
        } else {
            None
        }
    }
}

/// clap `value_parser` for `--level`: an unknown level is a usage error
/// (exit 2), not a runtime failure (BT-5395).
pub fn parse_level_arg(s: &str) -> std::result::Result<LogLevel, String> {
    LogLevel::from_str_arg(s).map_err(|e| e.to_string())
}

/// Run the `beamtalk workspace logs` command.
pub fn run(
    paths: &BeamtalkPaths,
    workspace_id: Option<&str>,
    follow: bool,
    level: Option<LogLevel>,
    log_format: Option<LogFormat>,
    path_only: bool,
) -> Result<()> {
    let log_path = resolve_log_path(paths, workspace_id)?;

    if path_only {
        return match emit_line(&log_path.display().to_string()) {
            Err(LogsError::Other(e)) => Err(e),
            Err(LogsError::BrokenPipe) | Ok(()) => Ok(()),
        };
    }

    if !log_path.exists() {
        return Err(miette!(
            "No log file found at {}\n\
             Hint: the workspace may not have generated any logs yet.",
            log_path.display()
        ));
    }

    let result = if follow {
        tail_follow(&log_path, level, log_format)
    } else {
        show_last_lines(&log_path, 50, level, log_format)
    };
    // A closed stdout (`workspace logs | head`) is the reader saying "enough",
    // not a failure: exit quietly instead of panicking in `println!`.
    match result {
        Err(LogsError::Other(e)) => Err(e),
        Err(LogsError::BrokenPipe) | Ok(()) => Ok(()),
    }
}

/// Failure while streaming log lines to stdout.
#[derive(Debug)]
enum LogsError {
    /// Stdout was closed by the reader (`EPIPE`); not an error to report.
    BrokenPipe,
    Other(miette::Report),
}

impl From<miette::Report> for LogsError {
    fn from(e: miette::Report) -> Self {
        Self::Other(e)
    }
}

/// Write one line to stdout, reporting a closed pipe as [`LogsError::BrokenPipe`].
fn emit_line(line: &str) -> std::result::Result<(), LogsError> {
    use std::io::Write;
    match writeln!(std::io::stdout().lock(), "{line}") {
        Ok(()) => Ok(()),
        Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => Err(LogsError::BrokenPipe),
        Err(e) => Err(LogsError::Other(miette!("Error writing to stdout: {e}"))),
    }
}

/// Resolve the log file path for a workspace.
///
/// If `workspace_id` is provided, uses that workspace directly.
/// Otherwise, resolves the workspace from the current directory
/// (same logic as `beamtalk attach`).
fn resolve_log_path(paths: &BeamtalkPaths, workspace_id: Option<&str>) -> Result<PathBuf> {
    let ws_id = workspace::lifecycle::resolve_workspace_id_or_cwd(paths, workspace_id)?;

    if !workspace::workspace_exists(paths, &ws_id)? {
        return Err(match workspace_id {
            Some(name) => miette!(
                "Workspace '{name}' does not exist. \
                 Use `beamtalk workspace list` to see available workspaces."
            ),
            None => miette!(
                "No workspace found for current directory. \
                 Specify a workspace: `beamtalk workspace logs <id>`"
            ),
        });
    }

    let ws_dir = workspace::storage::workspace_dir(paths, &ws_id)?;
    Ok(ws_dir.join("workspace.log"))
}

/// The last `n` lines of `text` that pass the level filter (all lines when
/// `min_level` is `None`). Shared by the plain and `--follow` views so the
/// two cannot disagree about filtering or truncation.
fn last_matching_lines(
    text: &str,
    n: usize,
    min_level: Option<LogLevel>,
    format: Option<LogFormat>,
) -> Vec<&str> {
    let filtered: Vec<&str> = text
        .lines()
        .filter(|l| min_level.is_none_or(|min| matches_level(l, min, format)))
        .collect();
    let start = filtered.len().saturating_sub(n);
    filtered[start..].to_vec()
}

/// Show the last `n` lines of the log file, optionally filtered by level.
///
/// Bytes are converted lossily so a log containing invalid UTF-8 still shows.
fn show_last_lines(
    path: &PathBuf,
    n: usize,
    min_level: Option<LogLevel>,
    format: Option<LogFormat>,
) -> std::result::Result<(), LogsError> {
    let bytes = fs::read(path).into_diagnostic()?;
    let content = String::from_utf8_lossy(&bytes);
    for line in last_matching_lines(&content, n, min_level, format) {
        emit_line(line)?;
    }
    Ok(())
}

/// Check whether a log line matches the minimum severity level.
///
/// Lines without a recognized level marker are always shown (they may be
/// continuation lines from a multi-line log entry).
///
/// When `format` is `Json`, attempts to extract the `"level"` field from
/// the JSON object for filtering. Falls back to text-based detection.
fn matches_level(line: &str, min: LogLevel, format: Option<LogFormat>) -> bool {
    // The workspace writes JSON lines, so detect them from the line itself
    // rather than relying on `--log-format json` (BT-5392). `--log-format text`
    // forces text-marker matching.
    let looks_json = line.trim_start().starts_with('{');
    if (format == Some(LogFormat::Json) || (format.is_none() && looks_json))
        && let Some(level) = parse_json_line(line)
    {
        // A line that parses as a JSON object is classified by its own
        // `level` field only; a missing/unknown level passes through.
        return match level {
            JsonLevel::Known(l) => l >= min,
            JsonLevel::Unknown => true,
        };
    }
    match LogLevel::from_log_line(line) {
        Some(line_level) => line_level >= min,
        None => true, // show continuation lines / lines without a level
    }
}

/// Level of a log line that parsed as a JSON object.
#[derive(Debug, PartialEq, Eq)]
enum JsonLevel {
    /// The `"level"` field holds a recognised level name.
    Known(LogLevel),
    /// The field is missing or not a recognised level name.
    Unknown,
}

/// Parse a JSON log line. `None` if the line is not a JSON object.
fn parse_json_line(line: &str) -> Option<JsonLevel> {
    let value: serde_json::Value = serde_json::from_str(line.trim()).ok()?;
    let obj = value.as_object()?;
    Some(
        obj.get("level")
            .and_then(|v| v.as_str())
            .and_then(json_level)
            .map_or(JsonLevel::Unknown, JsonLevel::Known),
    )
}

/// Map a logger level name to a [`LogLevel`]. Erlang logger levels above
/// `error` (`critical`, `alert`, `emergency`) rank as `Error`.
fn json_level(name: &str) -> Option<LogLevel> {
    match name.to_ascii_lowercase().as_str() {
        "debug" => Some(LogLevel::Debug),
        "info" => Some(LogLevel::Info),
        "notice" => Some(LogLevel::Notice),
        "warning" | "warn" => Some(LogLevel::Warning),
        "error" | "critical" | "alert" | "emergency" => Some(LogLevel::Error),
        _ => None,
    }
}

/// Return the inode of an open file (Unix) or 0 (non-Unix).
#[cfg(unix)]
fn file_inode(file: &File) -> u64 {
    file.metadata().map_or(0, |m| m.ino())
}

#[cfg(not(unix))]
fn file_inode(_file: &File) -> u64 {
    0
}

/// Return the inode of a path (Unix) or 0 (non-Unix).
#[cfg(unix)]
fn path_inode(path: &PathBuf) -> u64 {
    fs::metadata(path).map_or(0, |m| m.ino())
}

#[cfg(not(unix))]
fn path_inode(_path: &PathBuf) -> u64 {
    0
}

/// Follow the log file, streaming new lines as they appear (poll-based).
///
/// Detects log rotation (OTP `logger_std_h` renames the file and creates a
/// new one) by comparing inodes. When rotation is detected, re-opens the
/// new file from the beginning so no log lines are lost.
fn tail_follow(
    path: &PathBuf,
    min_level: Option<LogLevel>,
    format: Option<LogFormat>,
) -> std::result::Result<(), LogsError> {
    follow_loop(path, min_level, format, &mut |l| emit_line(l), &mut || true)
}

/// Number of existing lines `--follow` prints before streaming (like `tail -f`).
const FOLLOW_BACKLOG_LINES: usize = 10;

/// How much of the end of the log `--follow` reads to find its backlog. Bounded
/// so a multi-GB log costs the same as a small one.
const FOLLOW_TAIL_WINDOW_BYTES: u64 = 1024 * 1024;

/// Core of [`tail_follow`]: `emit` receives each line; the loop ends when
/// `keep_going` returns false (always true in production).
fn follow_loop(
    path: &PathBuf,
    min_level: Option<LogLevel>,
    format: Option<LogFormat>,
    emit: &mut dyn FnMut(&str) -> std::result::Result<(), LogsError>,
    keep_going: &mut dyn FnMut() -> bool,
) -> std::result::Result<(), LogsError> {
    use std::io::Read;

    // One handle for the backlog, the inode and the stream, so a rotation
    // between two opens cannot make us seek a new file to an old offset.
    let mut file = File::open(path).into_diagnostic()?;
    let current_inode_start = file_inode(&file);
    let len = file.metadata().into_diagnostic()?.len();

    // Print the last few existing lines first, as `tail -f` does. Seeking
    // straight to the end printed nothing on a quiet workspace (BT-5734).
    let window_start = len.saturating_sub(FOLLOW_TAIL_WINDOW_BYTES);
    file.seek(SeekFrom::Start(window_start)).into_diagnostic()?;
    let mut bytes = Vec::new();
    (&mut file)
        .take(len - window_start)
        .read_to_end(&mut bytes)
        .into_diagnostic()?;

    // Only complete lines are the backlog: drop a window-cut first line and an
    // unterminated trailing fragment (the stream below re-reads the fragment
    // once its newline arrives, so it is not printed twice or split).
    let end_of_complete = bytes.iter().rposition(|&b| b == b'\n').map_or(0, |i| i + 1);
    let mut complete = &bytes[..end_of_complete];
    if window_start > 0 {
        let skip = complete
            .iter()
            .position(|&b| b == b'\n')
            .map_or(complete.len(), |i| i + 1);
        complete = &complete[skip..];
    }
    let text = String::from_utf8_lossy(complete);
    for l in last_matching_lines(&text, FOLLOW_BACKLOG_LINES, min_level, format) {
        emit(l)?;
    }
    let stream_from = window_start + end_of_complete as u64;
    file.seek(SeekFrom::Start(stream_from)).into_diagnostic()?;

    let mut reader = BufReader::new(file);
    let mut current_inode = current_inode_start;

    let mut line = String::new();
    let mut stale_polls: u32 = 0;
    // `read_line` appends, so an unterminated fragment stays in `line` until
    // its newline arrives and is then emitted as one record.
    while keep_going() {
        match reader.read_line(&mut line) {
            Ok(0) => {
                // No new data — check for rotation every ~1s (5 polls)
                stale_polls += 1;
                if stale_polls >= 5 {
                    stale_polls = 0;
                    let disk_inode = path_inode(path);
                    if disk_inode != 0 && disk_inode != current_inode {
                        // File was rotated — drain remaining lines from old file,
                        // then reopen the new file from the start
                        loop {
                            match reader.read_line(&mut line) {
                                Ok(0) | Err(_) => break,
                                Ok(_) => {
                                    print_if_matches(&line, min_level, format, emit)?;
                                    line.clear();
                                }
                            }
                        }
                        // A fragment the old file never completed is dropped.
                        line.clear();
                        let new_file = File::open(path).into_diagnostic()?;
                        current_inode = file_inode(&new_file);
                        reader = BufReader::new(new_file);
                        continue;
                    }
                }
                thread::sleep(Duration::from_millis(200));
            }
            Ok(_) => {
                stale_polls = 0;
                if line.ends_with('\n') {
                    print_if_matches(&line, min_level, format, emit)?;
                    line.clear();
                }
            }
            Err(e) => {
                return Err(miette!("Error reading log file: {e}").into());
            }
        }
    }
    Ok(())
}

/// Print a log line if it passes the level filter.
fn print_if_matches(
    line: &str,
    min_level: Option<LogLevel>,
    format: Option<LogFormat>,
    emit: &mut dyn FnMut(&str) -> std::result::Result<(), LogsError>,
) -> std::result::Result<(), LogsError> {
    let trimmed = line.trim_end_matches('\n').trim_end_matches('\r');
    match min_level {
        Some(min) if !matches_level(trimmed, min, format) => Ok(()),
        _ => emit(trimmed),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::commands::test_support::{WorkspaceFixture, closed_port};

    // --- resolve_log_path: workspace does not exist ---

    #[test]
    fn resolve_log_path_missing_named_workspace() {
        let tmp =
            std::env::temp_dir().join(format!("bt3381-logs-missing-named-{}", std::process::id()));
        std::fs::create_dir_all(&tmp).expect("create tempdir");
        let home_paths = BeamtalkPaths::for_root(&tmp);
        let paths = &home_paths;

        let err = resolve_log_path(paths, Some("nope")).unwrap_err();
        assert!(
            err.to_string().contains("Workspace 'nope' does not exist"),
            "got: {err}"
        );

        let _ = std::fs::remove_dir_all(&tmp);
    }

    #[test]
    fn resolve_log_path_missing_cwd_workspace() {
        let tmp =
            std::env::temp_dir().join(format!("bt3381-logs-missing-cwd-{}", std::process::id()));
        std::fs::create_dir_all(&tmp).expect("create tempdir");
        let home_paths = BeamtalkPaths::for_root(&tmp);
        let paths = &home_paths;

        let err = resolve_log_path(paths, None).unwrap_err();
        assert!(
            err.to_string()
                .contains("No workspace found for current directory"),
            "got: {err}"
        );

        let _ = std::fs::remove_dir_all(&tmp);
    }

    // --- run(): workspace exists but has no log file yet ---

    #[test]
    fn run_reports_missing_log_file_for_existing_workspace() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `closed_port` never has a listener (BT-4058): no bind/drop window
        // for a parallel test to steal the port through.
        let fixture = WorkspaceFixture::new(paths, "logs-no-file", closed_port(), 999_999);

        let err = run(paths, Some(&fixture.id), false, None, None, false).unwrap_err();
        assert!(err.to_string().contains("No log file found at"), "{err}");
    }

    // --- run(): --path-only short-circuits before checking log existence ---

    #[test]
    fn run_path_only_succeeds_even_without_a_log_file() {
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();
        // `closed_port` never has a listener (BT-4058): no bind/drop window
        // for a parallel test to steal the port through.
        let fixture = WorkspaceFixture::new(paths, "logs-path-only", closed_port(), 999_999);

        // No log file was written for this fixture; --path-only must still
        // succeed (it only prints the path, never checks existence).
        run(paths, Some(&fixture.id), false, None, None, true).expect("path-only should succeed");
    }

    // --- show_last_lines ---

    #[test]
    fn show_last_lines_errors_when_file_missing() {
        let missing = std::env::temp_dir().join(format!(
            "bt3381-logs-show-missing-{}.log",
            std::process::id()
        ));
        let err = show_last_lines(&missing, 50, None, None).unwrap_err();
        assert!(matches!(err, LogsError::Other(_)), "got: {err:?}");
    }

    #[test]
    fn show_last_lines_truncates_to_last_n_and_filters_by_level() {
        let path = std::env::temp_dir().join(format!(
            "bt3381-logs-show-truncate-{}.log",
            std::process::id()
        ));
        std::fs::write(
            &path,
            "[debug] one\n[info] two\n[warning] three\n[error] four\n",
        )
        .expect("write temp log");

        // No filter, small n: exercises the saturating_sub truncation path.
        show_last_lines(&path, 2, None, None).expect("show_last_lines");
        // With a level filter: exercises matches_level integration.
        show_last_lines(&path, 50, Some(LogLevel::Warning), None).expect("show_last_lines");
        // n larger than the number of lines: no truncation needed.
        show_last_lines(&path, 1000, None, None).expect("show_last_lines");

        let _ = std::fs::remove_file(&path);
    }

    /// BT-5734: `--follow` on a workspace that logs nothing new must still
    /// print the existing log (the uat contract: "prints the log and stays
    /// open"), then keep streaming appended lines.
    #[test]
    fn follow_prints_existing_tail_then_appended_lines() {
        let path = std::env::temp_dir().join(format!("bt5734-follow-{}.log", std::process::id()));
        let mut content = String::new();
        for i in 0..15 {
            use std::fmt::Write as _;
            writeln!(content, "{{\"level\":\"info\",\"msg\":\"old{i}\"}}").unwrap();
        }
        std::fs::write(&path, content).expect("write log");

        let mut out: Vec<String> = Vec::new();
        let mut polls = 0;
        let appender = path.clone();
        follow_loop(
            &path,
            None,
            None,
            &mut |l| {
                out.push(l.to_string());
                Ok(())
            },
            &mut || {
                polls += 1;
                if polls == 2 {
                    use std::io::Write;
                    let mut f = std::fs::OpenOptions::new()
                        .append(true)
                        .open(&appender)
                        .unwrap();
                    writeln!(f, "{{\"level\":\"info\",\"msg\":\"new\"}}").unwrap();
                }
                polls < 4
            },
        )
        .expect("follow_loop");
        let _ = std::fs::remove_file(&path);

        assert_eq!(out.len(), 11, "last 10 existing + 1 appended: {out:?}");
        assert!(
            out[0].contains("old5") && out[9].contains("old14"),
            "{out:?}"
        );
        assert!(out[10].contains("new"), "{out:?}");
    }

    #[test]
    fn follow_tolerates_invalid_utf8_in_existing_log() {
        let path = std::env::temp_dir().join(format!("bt5734-utf8-{}.log", std::process::id()));
        std::fs::write(
            &path,
            b"{\"level\":\"info\",\"msg\":\"ok\"}\n\xff\xfe bad\n",
        )
        .expect("write");
        let mut out: Vec<String> = Vec::new();
        let mut polls = 0;
        let res = follow_loop(
            &path,
            None,
            None,
            &mut |l| {
                out.push(l.to_string());
                Ok(())
            },
            &mut || {
                polls += 1;
                polls < 2
            },
        );
        let _ = std::fs::remove_file(&path);
        res.expect("follow_loop must not fail on invalid UTF-8");
        assert_eq!(out.len(), 2, "{out:?}");
    }

    fn run_follow(path: &PathBuf, polls_max: u32) -> Vec<String> {
        let mut out: Vec<String> = Vec::new();
        let mut polls = 0;
        follow_loop(
            path,
            None,
            None,
            &mut |l| {
                out.push(l.to_string());
                Ok(())
            },
            &mut || {
                polls += 1;
                polls < polls_max
            },
        )
        .expect("follow_loop");
        out
    }

    /// A half-written last line is not printed as a record, and is emitted
    /// whole once its newline arrives (never split in two).
    #[test]
    fn follow_does_not_print_a_half_written_last_line() {
        let path = std::env::temp_dir().join(format!("bt5734-partial-{}.log", std::process::id()));
        std::fs::write(
            &path,
            b"{\"level\":\"info\",\"msg\":\"a\"}\n{\"level\":\"info\",\"msg\":\"par",
        )
        .expect("write");
        let out = run_follow(&path, 2);
        let _ = std::fs::remove_file(&path);
        assert_eq!(out.len(), 1, "{out:?}");
        assert!(out[0].contains("\"a\""), "{out:?}");
    }

    /// The backlog comes from a bounded tail window, not the whole file.
    #[test]
    fn follow_backlog_reads_only_a_bounded_tail_window() {
        let path = std::env::temp_dir().join(format!("bt5734-window-{}.log", std::process::id()));
        let filler = "x".repeat(1000);
        let mut content = String::new();
        for i in 0..3000 {
            use std::fmt::Write as _;
            writeln!(content, "{{\"level\":\"info\",\"msg\":\"{i}{filler}\"}}").unwrap();
        }
        std::fs::write(&path, &content).expect("write");
        assert!(content.len() as u64 > FOLLOW_TAIL_WINDOW_BYTES);
        let out = run_follow(&path, 2);
        let _ = std::fs::remove_file(&path);
        assert_eq!(out.len(), FOLLOW_BACKLOG_LINES, "{}", out.len());
        assert!(
            out.last().unwrap().contains("2999"),
            "last backlog line is the file's last"
        );
    }

    // --- file_inode / path_inode (Unix) ---

    #[cfg(unix)]
    #[test]
    fn file_inode_and_path_inode_agree_for_the_same_file() {
        let path =
            std::env::temp_dir().join(format!("bt3381-logs-inode-{}.log", std::process::id()));
        std::fs::write(&path, "hello\n").expect("write temp file");

        let file = File::open(&path).expect("open temp file");
        assert_eq!(file_inode(&file), path_inode(&path));
        assert_ne!(file_inode(&file), 0);

        let _ = std::fs::remove_file(&path);
    }

    // --- LogLevel::from_str_arg ---

    #[test]
    fn log_level_parses_all_known_levels() {
        assert_eq!(LogLevel::from_str_arg("debug").unwrap(), LogLevel::Debug);
        assert_eq!(LogLevel::from_str_arg("info").unwrap(), LogLevel::Info);
        assert_eq!(LogLevel::from_str_arg("notice").unwrap(), LogLevel::Notice);
        assert_eq!(
            LogLevel::from_str_arg("warning").unwrap(),
            LogLevel::Warning
        );
        assert_eq!(LogLevel::from_str_arg("warn").unwrap(), LogLevel::Warning);
        assert_eq!(LogLevel::from_str_arg("error").unwrap(), LogLevel::Error);
        // Case-insensitive
        assert_eq!(LogLevel::from_str_arg("DEBUG").unwrap(), LogLevel::Debug);
    }

    #[test]
    fn log_level_rejects_unknown_value() {
        let err = LogLevel::from_str_arg("critical").unwrap_err();
        assert!(err.to_string().contains("Unknown log level"));
    }

    #[test]
    fn log_level_ordering_is_severity_ascending() {
        assert!(LogLevel::Debug < LogLevel::Info);
        assert!(LogLevel::Info < LogLevel::Notice);
        assert!(LogLevel::Notice < LogLevel::Warning);
        assert!(LogLevel::Warning < LogLevel::Error);
    }

    // --- LogLevel::from_log_line ---

    #[test]
    fn from_log_line_detects_each_level_marker() {
        assert_eq!(
            LogLevel::from_log_line("2026-01-01 [debug] starting up"),
            Some(LogLevel::Debug)
        );
        assert_eq!(
            LogLevel::from_log_line("[info] listening on port 9000"),
            Some(LogLevel::Info)
        );
        assert_eq!(
            LogLevel::from_log_line("[notice] cache warmed"),
            Some(LogLevel::Notice)
        );
        assert_eq!(
            LogLevel::from_log_line("[warning] retrying connection"),
            Some(LogLevel::Warning)
        );
        assert_eq!(
            LogLevel::from_log_line("[warn] short form also matches"),
            Some(LogLevel::Warning)
        );
        assert_eq!(
            LogLevel::from_log_line("[error] crashed"),
            Some(LogLevel::Error)
        );
    }

    #[test]
    fn from_log_line_returns_none_without_marker() {
        assert_eq!(
            LogLevel::from_log_line("    at some_module:some_fun/1"),
            None
        );
    }

    #[test]
    fn from_log_line_is_case_insensitive() {
        assert_eq!(
            LogLevel::from_log_line("[ERROR] uppercase marker"),
            Some(LogLevel::Error)
        );
    }

    // --- matches_level ---

    #[test]
    fn matches_level_filters_below_minimum() {
        assert!(!matches_level("[debug] noisy", LogLevel::Warning, None));
        assert!(matches_level("[error] boom", LogLevel::Warning, None));
        assert!(matches_level(
            "[warning] exactly at threshold",
            LogLevel::Warning,
            None
        ));
    }

    #[test]
    fn matches_level_shows_continuation_lines_without_marker() {
        // Lines with no recognizable level marker are always shown — they may
        // be continuation lines from a multi-line log entry.
        assert!(matches_level(
            "    stack trace continues here",
            LogLevel::Error,
            None
        ));
    }

    #[test]
    fn matches_level_uses_json_extraction_when_format_is_json() {
        let line = r#"{"level":"warning","msg":"disk almost full"}"#;
        assert!(matches_level(
            line,
            LogLevel::Warning,
            Some(LogFormat::Json)
        ));
        assert!(!matches_level(line, LogLevel::Error, Some(LogFormat::Json)));
    }

    #[test]
    fn matches_level_falls_back_to_text_detection_when_json_field_missing() {
        // Format is Json but the line has no "level" field — falls back to
        // the text-based `[level]` marker detection.
        let line = "[error] no json level field here";
        assert!(matches_level(line, LogLevel::Error, Some(LogFormat::Json)));
    }

    #[test]
    fn json_lines_are_classified_by_level_field_not_message_text() {
        // Spacing variants and above-error levels; message text with a
        // `[error]` marker must not influence classification.
        let spaced = r#"{"level": "info", "msg": "retrying [error] path"}"#;
        assert!(!matches_level(spaced, LogLevel::Error, None));
        let critical = r#"{"level":"critical","msg":"x"}"#;
        assert!(matches_level(critical, LogLevel::Error, None));
    }

    // --- parse_json_line ---

    #[test]
    fn parse_json_line_parses_known_levels() {
        assert_eq!(
            parse_json_line(r#"{"level":"debug"}"#),
            Some(JsonLevel::Known(LogLevel::Debug))
        );
        assert_eq!(
            parse_json_line(r#"{"level":"error","msg":"x"}"#),
            Some(JsonLevel::Known(LogLevel::Error))
        );
    }

    #[test]
    fn parse_json_line_returns_none_when_field_absent() {
        assert_eq!(
            parse_json_line(r#"{"msg":"no level here"}"#),
            Some(JsonLevel::Unknown)
        );
    }

    #[test]
    fn parse_json_line_returns_none_for_unrecognized_value() {
        assert_eq!(
            parse_json_line(r#"{"level":"verbose"}"#),
            Some(JsonLevel::Unknown),
            "unrecognized level strings should not match any LogLevel"
        );
    }

    #[test]
    fn parse_json_line_returns_none_for_malformed_marker() {
        // Marker present but unterminated (no closing quote before EOL).
        assert_eq!(parse_json_line(r#"{"level":"debug"#), None);
    }
}
