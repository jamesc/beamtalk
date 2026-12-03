// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Where the REPL loop reads its input lines from (BT-5562).
//!
//! An interactive terminal gets rustyline: line editing, completion and
//! history. Any other stdin (a pipe, a file, the null device) gets a plain
//! line reader instead. rustyline is never pointed at a redirected stdin: on
//! Windows it reads through the console API and never sees end of input on a
//! pipe, so the REPL would hang. Skipping the loop altogether for a
//! non-terminal stdin (the old behaviour) avoided the hang but evaluated
//! nothing, so piped input such as `echo 1 + 1 | beamtalk repl`, or a driver
//! without a pty (Windows has none), got only the banner.

use std::io::{BufRead, Write};
use std::path::PathBuf;

use rustyline::error::ReadlineError;
use rustyline::history::FileHistory;
use rustyline::{CompletionType, Config, Editor};

use super::helper::ReplHelper;

/// The REPL's input: rustyline on a terminal, a plain line reader otherwise.
pub(super) enum LineSource {
    /// An interactive terminal.
    Editor {
        rl: Box<Editor<ReplHelper, FileHistory>>,
        history_file: PathBuf,
    },
    /// Any non-terminal stdin.
    Piped(PipedLines<std::io::StdinLock<'static>>),
}

impl LineSource {
    /// rustyline, with completion against the workspace and the history in
    /// `history_file`, for an interactive terminal.
    pub(super) fn editor(helper: ReplHelper, history_file: PathBuf) -> miette::Result<Self> {
        let config = Config::builder()
            .completion_type(CompletionType::List)
            .build();
        let mut rl: Editor<ReplHelper, FileHistory> =
            miette::IntoDiagnostic::into_diagnostic(Editor::with_config(config))?;
        rl.set_helper(Some(helper));
        let _ = rl.load_history(&history_file);
        Ok(Self::Editor {
            rl: Box::new(rl),
            history_file,
        })
    }

    /// A plain reader of stdin, for any non-terminal stdin.
    pub(super) fn piped() -> Self {
        Self::Piped(PipedLines::new(std::io::stdin().lock()))
    }

    /// The next line, after showing `prompt`. `Err(ReadlineError::Eof)` at
    /// end of input (Ctrl-D on a terminal).
    pub(super) fn readline(&mut self, prompt: &str) -> Result<String, ReadlineError> {
        match self {
            Self::Editor { rl, .. } => rl.readline(prompt),
            Self::Piped(lines) => lines.readline(prompt, &mut std::io::stdout()),
        }
    }

    /// Record `entry` in the history (terminal only; piped input keeps none).
    pub(super) fn add_history_entry(&mut self, entry: &str) {
        if let Self::Editor { rl, .. } = self {
            let _ = rl.add_history_entry(entry);
        }
    }

    /// Keep the completion helper on the session the client now holds.
    pub(super) fn update_session_id(&self, session_id: Option<&str>) {
        if let Self::Editor { rl, .. } = self
            && let Some(h) = rl.helper()
        {
            h.update_session_id(session_id);
        }
    }

    /// Save the history (terminal only).
    pub(super) fn save_history(&mut self) {
        if let Self::Editor { rl, history_file } = self {
            let _ = rl.save_history(history_file);
        }
    }
}

/// Lines of a non-terminal input. A line ends at `\n`, `\r\n` or a lone `\r`
/// (what a terminal's Enter sends, and what a driver typing into a pipe
/// sends), or at end of input.
pub(super) struct PipedLines<R> {
    reader: R,
}

impl<R: BufRead> PipedLines<R> {
    pub(super) fn new(reader: R) -> Self {
        Self { reader }
    }

    /// Write `prompt` to `out` (flushed, so a driver waiting for it sees it
    /// before the REPL blocks on input), then read one line without its
    /// terminator. `Err(ReadlineError::Eof)` when the input is exhausted.
    pub(super) fn readline(
        &mut self,
        prompt: &str,
        out: &mut impl Write,
    ) -> Result<String, ReadlineError> {
        write!(out, "{prompt}")?;
        out.flush()?;
        let mut line = Vec::new();
        let mut saw_any = false;
        loop {
            let buf = match self.reader.fill_buf() {
                Ok(buf) => buf,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e.into()),
            };
            if buf.is_empty() {
                break; // end of input
            }
            saw_any = true;
            if let Some(i) = buf.iter().position(|&b| b == b'\n' || b == b'\r') {
                let was_cr = buf[i] == b'\r';
                line.extend_from_slice(&buf[..i]);
                self.reader.consume(i + 1);
                if was_cr {
                    self.skip_lf_after_cr()?;
                }
                return Ok(String::from_utf8_lossy(&line).into_owned());
            }
            line.extend_from_slice(buf);
            let n = buf.len();
            self.reader.consume(n);
        }
        if saw_any {
            Ok(String::from_utf8_lossy(&line).into_owned())
        } else {
            Err(ReadlineError::Eof)
        }
    }

    /// After a `\r`, a following `\n` belongs to the same line end.
    fn skip_lf_after_cr(&mut self) -> std::io::Result<()> {
        loop {
            match self.reader.fill_buf() {
                Ok(buf) => {
                    if buf.first() == Some(&b'\n') {
                        self.reader.consume(1);
                    }
                    return Ok(());
                }
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {}
                Err(e) => return Err(e),
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lines(input: &[u8]) -> (Vec<String>, String) {
        let mut src = PipedLines::new(input);
        let mut out = Vec::new();
        let mut got = Vec::new();
        loop {
            match src.readline("> ", &mut out) {
                Ok(l) => got.push(l),
                Err(ReadlineError::Eof) => break,
                Err(e) => panic!("unexpected error: {e}"),
            }
        }
        (got, String::from_utf8(out).unwrap())
    }

    #[test]
    fn splits_on_lf_crlf_and_lone_cr() {
        let (got, _) = lines(b"a\nb\r\nc\rd");
        assert_eq!(got, ["a", "b", "c", "d"]);
    }

    /// What uat's Windows driver sends: keystrokes with Enter as `\r`, then
    /// end of input for Ctrl-D (BT-5562).
    #[test]
    fn a_cr_terminated_line_then_eof() {
        let (got, out) = lines(b"1 + 1\r");
        assert_eq!(got, ["1 + 1"]);
        // A prompt before the line, and another before end of input.
        assert_eq!(out, "> > ");
    }

    #[test]
    fn empty_input_is_eof_after_one_prompt() {
        let (got, out) = lines(b"");
        assert!(got.is_empty());
        assert_eq!(out, "> ");
    }

    #[test]
    fn blank_lines_are_kept() {
        let (got, _) = lines(b"a\n\nb\n");
        assert_eq!(got, ["a", "", "b"]);
    }

    #[test]
    fn invalid_utf8_is_replaced_not_an_error() {
        let (got, _) = lines(b"a\xffb\n");
        assert_eq!(got, ["a\u{fffd}b"]);
    }
}
