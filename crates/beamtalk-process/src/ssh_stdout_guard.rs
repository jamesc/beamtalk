// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Guard for the remote's stdout before its first MCP message (ADR 0165).
//!
//! **DDD Context:** Shared Infrastructure
//!
//! `beamtalk-mcp --remote` speaks JSON-RPC over `ssh`'s stdout. A remote
//! login script (`~/.zshenv`, `~/.bashrc`, `~/.profile`, a banner) that
//! writes to stdout puts bytes in front of the server's first message. With
//! a trailing newline the junk is a whole line of its own; without one
//! (`printf hello`) it is glued to the front of the first JSON-RPC message,
//! which then never parses, and the MCP client waits forever.
//!
//! [`StdoutGuard`] sits between `ssh` and the MCP client until the first
//! message starts, then gets out of the way:
//!
//! - a **whole junk line** (ends in a newline, is not a JSON object and holds
//!   no `{"jsonrpc"`) is **skipped with a warning**: MCP clients differ in how
//!   they treat a non-JSON line, so the guard removes it rather than relying
//!   on that;
//! - junk **glued to the front of a message** (the line holds `{"jsonrpc"`
//!   but does not start with `{`) is an error: the first message is
//!   corrupted, so it is not forwarded;
//! - junk with **no newline and nothing after it** for [`JUNK_TIMEOUT`] is an
//!   error, rather than a hang;
//! - the first `{` at the start of a line commits: everything from there on
//!   is forwarded untouched.
//!
//! Silence is not junk: a remote that has sent nothing (a slow `--start`)
//! is never failed here.

use std::time::{Duration, Instant};

/// How long junk without a newline may sit unfinished before it is an error.
pub const JUNK_TIMEOUT: Duration = Duration::from_secs(10);

/// The most junk held before the first message starts.
const MAX_PENDING: usize = 64 * 1024;

/// How many characters of the first bytes seen an error shows.
const SHOWN_CHARS: usize = 64;

/// The marker of a JSON-RPC message, which junk glued to a message's start
/// does not hide.
const MESSAGE_MARKER: &[u8] = b"{\"jsonrpc\"";

/// The first of JSON-RPC's implementation-defined server error codes.
const JSONRPC_SERVER_ERROR: i32 = -32000;

/// Finds the id of the MCP client's `initialize` request in the bytes it
/// sends, so a failed connection can be answered (BT-6655).
#[derive(Debug, Default)]
pub struct InitializeWatch {
    line: Vec<u8>,
}

impl InitializeWatch {
    /// Take the next bytes from the client: the id, when they complete the
    /// line of an `initialize` request.
    pub fn feed(&mut self, bytes: &[u8]) -> Option<serde_json::Value> {
        for piece in bytes.split_inclusive(|&b| b == b'\n') {
            self.line.extend_from_slice(piece);
            if !piece.ends_with(b"\n") {
                // Not a message a client sends: stop holding it.
                if self.line.len() > MAX_PENDING {
                    self.line.clear();
                }
                break;
            }
            let message = serde_json::from_slice::<serde_json::Value>(&self.line).ok();
            self.line.clear();
            if let Some(mut message) = message
                && message["method"] == "initialize"
                && !message["id"].is_null()
            {
                return Some(message["id"].take());
            }
        }
        None
    }
}

/// Remote login output that must not reach the MCP client.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LoginOutput {
    /// What was wrong, in a clause that follows "the remote login printed to
    /// stdout" in the error.
    pub reason: Reason,
    /// The first bytes seen, escaped and truncated for display.
    pub first_bytes: String,
}

/// Why the guard stopped the connection.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Reason {
    /// Junk was glued to the front of the first message.
    GluedToMessage,
    /// Junk with no newline, and nothing after it within the timeout.
    Unterminated,
    /// More junk than is worth holding.
    TooMuch,
}

impl LoginOutput {
    /// The JSON-RPC error that answers the client's request `id` with
    /// [`LoginOutput::message`], one line.
    #[must_use]
    pub fn jsonrpc_reply(&self, id: &serde_json::Value) -> String {
        let reply = serde_json::json!({
            "jsonrpc": "2.0",
            "id": id,
            "error": { "code": JSONRPC_SERVER_ERROR, "message": self.message() },
        });
        format!("{reply}\n")
    }

    /// The multi-line text for stderr: what happened, the first bytes seen,
    /// the likely files and the doc.
    #[must_use]
    pub fn message(&self) -> String {
        let what = match self.reason {
            Reason::GluedToMessage => {
                "the remote login printed to stdout without a trailing newline, in front of the \
                 server's first message, which can no longer be read"
            }
            Reason::Unterminated => {
                "the remote login printed to stdout without a trailing newline, and no MCP \
                 message followed"
            }
            Reason::TooMuch => "the remote login printed a large amount of text to stdout",
        };
        format!(
            "Error: {what}.\n  First bytes seen: \"{}\"\nHint: a remote login script must not \
             write to stdout. Check ~/.zshenv, ~/.zprofile, ~/.bashrc, ~/.profile and any ssh \
             banner script on the remote host: send such output to stderr, or only when the \
             shell is interactive. See docs/development/remote-access.md (\"Login scripts must \
             not print to stdout\").",
            self.first_bytes
        )
    }
}

/// What to do with bytes the remote wrote.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Fed {
    /// Bytes to forward to the MCP client (empty while junk is held).
    pub forward: Vec<u8>,
    /// A warning for stderr for each whole junk line skipped.
    pub warnings: Vec<String>,
}

/// The guard's state: still looking for the first message, or done.
#[derive(Debug)]
pub struct StdoutGuard {
    pending: Vec<u8>,
    pending_since: Option<Instant>,
    committed: bool,
}

impl Default for StdoutGuard {
    fn default() -> Self {
        Self::new()
    }
}

impl StdoutGuard {
    /// A guard that has seen nothing.
    #[must_use]
    pub fn new() -> Self {
        Self {
            pending: Vec::new(),
            pending_since: None,
            committed: false,
        }
    }

    /// Whether the first message has started, so everything passes.
    #[must_use]
    pub fn is_committed(&self) -> bool {
        self.committed
    }

    /// Take the next bytes from the remote.
    ///
    /// # Errors
    ///
    /// [`LoginOutput`] when the first message cannot be read.
    pub fn feed(&mut self, bytes: &[u8], now: Instant) -> Result<Fed, LoginOutput> {
        if self.committed {
            return Ok(Fed {
                forward: bytes.to_vec(),
                warnings: Vec::new(),
            });
        }
        self.pending.extend_from_slice(bytes);
        let mut warnings = Vec::new();
        loop {
            let newline = self.pending.iter().position(|&b| b == b'\n');
            let line = &self.pending[..newline.unwrap_or(self.pending.len())];
            let first = line.iter().find(|b| !b.is_ascii_whitespace()).copied();
            if first == Some(b'{') {
                self.committed = true;
                self.pending_since = None;
                return Ok(Fed {
                    forward: std::mem::take(&mut self.pending),
                    warnings,
                });
            }
            if first.is_some() && contains(line, MESSAGE_MARKER) {
                return Err(self.failure(Reason::GluedToMessage));
            }
            if let Some(n) = newline {
                // A whole line that is blank or junk: drop it, and look at
                // the next one.
                if first.is_some() {
                    warnings.push(skipped_warning(&self.pending[..=n]));
                }
                self.pending.drain(..=n);
                // What follows is new junk (or nothing): it waits from now.
                self.pending_since = None;
            } else if first.is_none() {
                self.pending.clear();
                self.pending_since = None;
                break;
            } else if self.pending.len() > MAX_PENDING {
                return Err(self.failure(Reason::TooMuch));
            } else {
                self.pending_since.get_or_insert(now);
                break;
            }
        }
        Ok(Fed {
            forward: Vec::new(),
            warnings,
        })
    }

    /// Check for junk that has waited too long for a message to follow it.
    ///
    /// # Errors
    ///
    /// [`LoginOutput`] when unterminated junk has been held for `timeout`.
    pub fn check_timeout(&self, now: Instant, timeout: Duration) -> Result<(), LoginOutput> {
        match self.pending_since {
            Some(since) if !self.committed && now.duration_since(since) >= timeout => {
                Err(self.failure(Reason::Unterminated))
            }
            _ => Ok(()),
        }
    }

    fn failure(&self, reason: Reason) -> LoginOutput {
        LoginOutput {
            reason,
            first_bytes: display_bytes(&self.pending),
        }
    }
}

fn contains(haystack: &[u8], needle: &[u8]) -> bool {
    haystack.windows(needle.len()).any(|w| w == needle)
}

/// `bytes` as text with control characters escaped, cut at [`SHOWN_CHARS`].
fn display_bytes(bytes: &[u8]) -> String {
    let text = String::from_utf8_lossy(bytes);
    let mut out = String::new();
    for (shown, c) in text.chars().enumerate() {
        if shown == SHOWN_CHARS {
            out.push_str("...");
            break;
        }
        out.extend(c.escape_debug());
    }
    out
}

fn skipped_warning(line: &[u8]) -> String {
    format!(
        "Warning: skipped a line the remote login printed to stdout: \"{}\". A login script \
         must not write to stdout (see docs/development/remote-access.md).",
        display_bytes(line)
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    const MSG: &str = "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{}}\n";

    fn feed(guard: &mut StdoutGuard, s: &str) -> Result<Fed, LoginOutput> {
        guard.feed(s.as_bytes(), Instant::now())
    }

    #[test]
    fn a_clean_stream_passes_untouched() {
        let mut g = StdoutGuard::new();
        let fed = feed(&mut g, MSG).unwrap();
        assert_eq!(fed.forward, MSG.as_bytes());
        assert!(fed.warnings.is_empty());
        assert!(g.is_committed());
        // After the first message everything passes, junk-looking or not.
        let fed = feed(&mut g, "not json\n").unwrap();
        assert_eq!(fed.forward, b"not json\n");
    }

    #[test]
    fn a_message_split_across_reads_passes() {
        let mut g = StdoutGuard::new();
        let fed = feed(&mut g, "{\"jsonrpc\"").unwrap();
        assert_eq!(fed.forward, b"{\"jsonrpc\"");
        assert_eq!(feed(&mut g, ":\"2.0\"}\n").unwrap().forward, b":\"2.0\"}\n");
    }

    #[test]
    fn a_whole_junk_line_is_skipped_with_a_warning() {
        let mut g = StdoutGuard::new();
        let fed = feed(&mut g, &format!("hello\n{MSG}")).unwrap();
        assert_eq!(fed.forward, MSG.as_bytes());
        assert_eq!(fed.warnings.len(), 1);
        assert!(
            fed.warnings[0].contains("\"hello\\n\""),
            "{:?}",
            fed.warnings
        );
    }

    #[test]
    fn junk_lines_and_blank_lines_before_a_message_are_skipped() {
        let mut g = StdoutGuard::new();
        let fed = feed(&mut g, &format!("Welcome\r\n\nMOTD\n{MSG}")).unwrap();
        assert_eq!(fed.forward, MSG.as_bytes());
        assert_eq!(fed.warnings.len(), 2);
    }

    #[test]
    fn junk_without_a_newline_glued_to_a_message_is_an_error() {
        let mut g = StdoutGuard::new();
        let err = feed(&mut g, &format!("hello{MSG}")).unwrap_err();
        assert_eq!(err.reason, Reason::GluedToMessage);
        assert!(err.first_bytes.starts_with("hello{"), "{}", err.first_bytes);
    }

    #[test]
    fn glued_junk_is_found_when_the_message_arrives_in_a_later_read() {
        let mut g = StdoutGuard::new();
        assert!(feed(&mut g, "hello").unwrap().forward.is_empty());
        let err = feed(&mut g, MSG).unwrap_err();
        assert_eq!(err.reason, Reason::GluedToMessage);
    }

    #[test]
    fn unterminated_junk_with_nothing_after_it_times_out() {
        let mut g = StdoutGuard::new();
        let t0 = Instant::now();
        g.feed(b"hello", t0).unwrap();
        assert!(g.check_timeout(t0, JUNK_TIMEOUT).is_ok());
        let err = g
            .check_timeout(t0 + JUNK_TIMEOUT, JUNK_TIMEOUT)
            .unwrap_err();
        assert_eq!(err.reason, Reason::Unterminated);
        assert_eq!(err.first_bytes, "hello");
    }

    #[test]
    fn a_new_partial_line_after_a_skipped_one_has_the_whole_timeout() {
        let mut g = StdoutGuard::new();
        let t0 = Instant::now();
        g.feed(b"hel", t0).unwrap();
        let later = t0 + Duration::from_secs(9);
        g.feed(b"lo\nwor", later).unwrap();
        assert!(g.check_timeout(t0 + JUNK_TIMEOUT, JUNK_TIMEOUT).is_ok());
        let err = g
            .check_timeout(later + JUNK_TIMEOUT, JUNK_TIMEOUT)
            .unwrap_err();
        assert_eq!(err.first_bytes, "wor");
    }

    #[test]
    fn silence_is_not_junk() {
        let g = StdoutGuard::new();
        let t0 = Instant::now();
        assert!(
            g.check_timeout(t0 + Duration::from_hours(1), JUNK_TIMEOUT)
                .is_ok()
        );
    }

    #[test]
    fn too_much_unterminated_junk_is_an_error() {
        let mut g = StdoutGuard::new();
        let err = g
            .feed(&vec![b'x'; MAX_PENDING + 1], Instant::now())
            .unwrap_err();
        assert_eq!(err.reason, Reason::TooMuch);
        assert!(err.first_bytes.ends_with("..."), "{}", err.first_bytes);
    }

    #[test]
    fn the_initialize_id_is_found_across_reads() {
        let mut watch = InitializeWatch::default();
        assert_eq!(watch.feed(b"{\"jsonrpc\":\"2.0\",\"id\":7,"), None);
        assert_eq!(
            watch.feed(b"\"method\":\"initialize\"}\n"),
            Some(serde_json::json!(7))
        );
        assert_eq!(watch.feed(b"{\"id\":8,\"method\":\"ping\"}\n"), None);
    }

    #[test]
    fn the_message_names_the_files_and_the_doc() {
        let mut g = StdoutGuard::new();
        let err = feed(&mut g, &format!("he\"llo\u{1b}[0m{MSG}")).unwrap_err();
        let text = err.message();
        assert!(text.contains("~/.zshenv"), "{text}");
        assert!(text.contains("~/.bashrc"), "{text}");
        assert!(text.contains("~/.profile"), "{text}");
        assert!(text.contains("docs/development/remote-access.md"), "{text}");
        // Escaped: no raw control character in the report.
        assert!(!text.contains('\u{1b}'), "{text}");
    }
}
