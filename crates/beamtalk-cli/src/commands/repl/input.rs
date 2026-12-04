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
use std::sync::{Mutex, PoisonError};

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
    /// Any non-terminal stdin, read through [`read_piped_stdin`], which the
    /// confirmation prompt and the server's request for input share
    /// (BT-5764).
    Piped,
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
        Self::Piped
    }

    /// Whether this reads a non-terminal stdin.
    pub(super) fn is_piped(&self) -> bool {
        matches!(self, Self::Piped)
    }

    /// The next line, after showing `prompt`. `Err(ReadlineError::Eof)` at
    /// end of input (Ctrl-D on a terminal).
    pub(super) fn readline(&mut self, prompt: &str) -> Result<String, ReadlineError> {
        match self {
            Self::Editor { rl, .. } => rl.readline(prompt),
            Self::Piped => read_piped_stdin(prompt),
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

/// The line state of this process's stdin when it is not a terminal.
///
/// Stdin is one stream for the whole process, and every prompt that reads it
/// (the REPL's `> `, the `[y/N]` confirmation, the server's request for input)
/// must split it the same way and carry the same `\r` state: a `\n` left over
/// from the `\r\n` that ended a command is not an empty answer to the prompt
/// that command raised (BT-5764). So the state lives with stdin, not with one
/// of its readers.
static STDIN_LINES: Mutex<PipedLines> = Mutex::new(PipedLines { after_cr: false });

/// Show `prompt` and read one line of a non-terminal stdin, as
/// [`PipedLines::readline`] does, through the process's one [`STDIN_LINES`].
fn read_piped_stdin(prompt: &str) -> Result<String, ReadlineError> {
    STDIN_LINES
        .lock()
        .unwrap_or_else(PoisonError::into_inner)
        .readline(&mut std::io::stdin().lock(), prompt, &mut std::io::stdout())
}

/// Show `prompt` and read the answer to it from stdin, for a prompt other than
/// the REPL's own (a `[y/N]` confirmation, the server's request for input).
/// The line comes without its terminator; `Ok(None)` at end of input.
///
/// A terminal reads in cooked mode, where its echo of Enter ends the prompt's
/// line. Any other stdin goes through the same line reader as the REPL's
/// prompt (BT-5764): a line also ends at a lone `\r`, the `\n` of a `\r\n`
/// that ended the previous line is not read as an empty answer, and the
/// prompt's line is ended once the answer is in.
pub(super) fn read_answer(prompt: &str) -> std::io::Result<Option<String>> {
    if std::io::IsTerminal::is_terminal(&std::io::stdin()) {
        let mut out = std::io::stdout();
        let _ = write!(out, "{prompt}").and_then(|()| out.flush());
        let mut line = String::new();
        let read = std::io::stdin().lock().read_line(&mut line);
        if !matches!(read, Ok(n) if n > 0) {
            // Ctrl-D or a read error: nothing echoed an Enter, so end the
            // prompt's line here.
            let _ = writeln!(out).and_then(|()| out.flush());
            return read.map(|_| None);
        }
        let end = line.trim_end_matches(['\n', '\r']).len();
        line.truncate(end);
        return Ok(Some(line));
    }
    match read_piped_stdin(prompt) {
        Ok(line) => Ok(Some(line)),
        Err(ReadlineError::Eof) => Ok(None),
        Err(ReadlineError::Io(e)) => Err(e),
        Err(e) => Err(std::io::Error::other(e)),
    }
}

/// Lines of a non-terminal input. A line ends at `\n`, `\r\n` or a lone `\r`
/// (what a terminal's Enter sends, and what a driver typing into a pipe
/// sends), or at end of input.
///
/// A `\r` ends its line at once: the REPL never waits for the next byte to
/// see whether it is the `\n` of a `\r\n` (a driver that typed `1 + 1\r` is
/// waiting for the answer). A `\n` that turns out to follow it is dropped at
/// the start of the next line.
#[derive(Default)]
struct PipedLines {
    after_cr: bool,
}

impl PipedLines {
    /// Write `prompt` to `out` (flushed, so a driver waiting for it sees it
    /// before the REPL blocks on input), then read one line of `reader`
    /// without its terminator. `Err(ReadlineError::Eof)` when the input is
    /// exhausted. A prompt that cannot be written (stdout closed, as when
    /// `beamtalk-mcp --start` has read the port and gone) is not an error.
    ///
    /// Once the line, end of input or a read error has come, the prompt's
    /// line is ended with a newline, as a terminal's echo of Enter would end it.
    /// Nothing echoes piped input, so without it the answer would be printed
    /// on the prompt's line (`> 2`) rather than on a line of its own (BT-5753).
    /// An empty prompt (the server's request for input often has none) or one
    /// that already ends its line leaves no line open, so nothing is added.
    fn readline(
        &mut self,
        reader: &mut impl BufRead,
        prompt: &str,
        out: &mut impl Write,
    ) -> Result<String, ReadlineError> {
        let _ = write!(out, "{prompt}").and_then(|()| out.flush());
        let read = self.read_line(reader);
        if !prompt.is_empty() && !prompt.ends_with('\n') {
            let _ = writeln!(out).and_then(|()| out.flush());
        }
        read
    }

    /// One line of `reader` without its terminator; see [`Self::readline`].
    fn read_line(&mut self, reader: &mut impl BufRead) -> Result<String, ReadlineError> {
        let mut line = Vec::new();
        let mut saw_any = false;
        loop {
            let buf = match reader.fill_buf() {
                Ok(buf) => buf,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e.into()),
            };
            if buf.is_empty() {
                break; // end of input
            }
            if std::mem::take(&mut self.after_cr) && buf[0] == b'\n' {
                reader.consume(1);
                continue;
            }
            saw_any = true;
            if let Some(i) = buf.iter().position(|&b| b == b'\n' || b == b'\r') {
                self.after_cr = buf[i] == b'\r';
                line.extend_from_slice(&buf[..i]);
                reader.consume(i + 1);
                return Ok(String::from_utf8_lossy(&line).into_owned());
            }
            line.extend_from_slice(buf);
            let n = buf.len();
            reader.consume(n);
        }
        if saw_any {
            Ok(String::from_utf8_lossy(&line).into_owned())
        } else {
            Err(ReadlineError::Eof)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lines(mut input: &[u8]) -> (Vec<String>, String) {
        let mut src = PipedLines::default();
        let mut out = Vec::new();
        let mut got = Vec::new();
        loop {
            match src.readline(&mut input, "> ", &mut out) {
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
        // A prompt before the line, and another before end of input, each
        // ended once its input was read, so the answer gets a line of its
        // own (BT-5753).
        assert_eq!(out, "> \n> \n");
    }

    /// Every prompt, the `..> ` continuation one included, is ended once its
    /// line has been read, so what is printed next starts a line (BT-5753).
    #[test]
    fn each_prompt_is_ended_once_its_line_is_read() {
        let mut src = PipedLines::default();
        let mut out = Vec::new();
        let mut input: &[u8] = b"a\nb\n";
        src.readline(&mut input, "> ", &mut out).unwrap();
        out.extend_from_slice(b"value-a\n");
        src.readline(&mut input, "..> ", &mut out).unwrap();
        assert_eq!(String::from_utf8(out).unwrap(), "> \nvalue-a\n..> \n");
    }

    /// A read error still ends the prompt's line, so the error message that
    /// follows does not join it.
    #[test]
    fn a_read_error_ends_the_prompt_line() {
        struct Broken;
        impl std::io::Read for Broken {
            fn read(&mut self, _: &mut [u8]) -> std::io::Result<usize> {
                Err(std::io::Error::other("broken pipe"))
            }
        }
        let mut src = PipedLines::default();
        let mut out = Vec::new();
        let mut reader = std::io::BufReader::new(Broken);
        assert!(matches!(
            src.readline(&mut reader, "> ", &mut out),
            Err(ReadlineError::Io(_))
        ));
        assert_eq!(String::from_utf8(out).unwrap(), "> \n");
    }

    /// A prompt that leaves no line open, such as the empty prompt of
    /// `Console readLine`, gets no newline after its answer: it would print
    /// as a blank line (BT-5764).
    #[test]
    fn a_prompt_with_no_open_line_is_not_ended() {
        let mut src = PipedLines::default();
        let mut out = Vec::new();
        let mut input: &[u8] = b"a\nb\n";
        src.readline(&mut input, "", &mut out).unwrap();
        src.readline(&mut input, "Name?\n", &mut out).unwrap();
        assert_eq!(String::from_utf8(out).unwrap(), "Name?\n");
    }

    #[test]
    fn empty_input_is_eof_after_one_prompt() {
        let (got, out) = lines(b"");
        assert!(got.is_empty());
        assert_eq!(out, "> \n");
    }

    /// A `\r` returns its line without waiting for another byte: the reader
    /// below fails if it is asked for more than the first line.
    #[test]
    fn a_lone_cr_does_not_wait_for_the_next_byte() {
        struct OneLineThenBlock(Option<&'static [u8]>);
        impl std::io::Read for OneLineThenBlock {
            fn read(&mut self, _: &mut [u8]) -> std::io::Result<usize> {
                unreachable!("BufRead only")
            }
        }
        impl BufRead for OneLineThenBlock {
            fn fill_buf(&mut self) -> std::io::Result<&[u8]> {
                self.0
                    .ok_or_else(|| panic!("asked for input after the \\r: it would block"))
            }
            fn consume(&mut self, n: usize) {
                let rest = &self.0.unwrap()[n..];
                self.0 = (!rest.is_empty()).then_some(rest);
            }
        }
        let mut src = PipedLines::default();
        let mut reader = OneLineThenBlock(Some(b"1 + 1\r"));
        let line = src.readline(&mut reader, "> ", &mut Vec::new()).unwrap();
        assert_eq!(line, "1 + 1");
    }

    #[test]
    fn a_crlf_split_across_reads_is_one_line_end() {
        let mut src = PipedLines::default();
        let mut out = Vec::new();
        let mut first: &[u8] = b"a\r";
        assert_eq!(src.readline(&mut first, "> ", &mut out).unwrap(), "a");
        let mut second: &[u8] = b"\nb\n";
        assert_eq!(src.readline(&mut second, "> ", &mut out).unwrap(), "b");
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
