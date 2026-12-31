// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one way the command-line binaries write to their own stdout and stderr
//! (BT-6953).
//!
//! `println!` and `eprintln!` panic when the write fails, so a reader that
//! hangs up (`beamtalk run … 2>&1 | head -1`) turned a status line into a
//! panic and exit 101. [`outln!`](crate::outln), [`out!`](crate::out),
//! [`errln!`](crate::errln) and [`err!`](crate::err) never panic: the command
//! goes on. A closed stdout pipe means nobody wants the text, so the status is
//! the one the command would have had with a reader. Any other stdout failure
//! (a full disk) loses output somebody does want: it is reported on stderr and
//! [`exit`] turns a successful status into 1. A failure on stderr has nowhere
//! to be reported and is dropped. A command that writes until it is
//! interrupted must notice either, and uses [`try_out`].
//!
//! What is written to a terminal, and all that is written to stderr, has its control
//! characters as escapes unless the program marked them as its own
//! ([`styled`](crate::styled)): names, paths and messages come from other people. A
//! stdout that is a pipe or a file gets the text as it is, because a program reads it.
//!
//! `clippy::print_stdout` and `clippy::print_stderr` are on in the crates that
//! use this module, so a new `println!` fails `just clippy`.

use std::fmt;
use std::io::{self, IsTerminal, Write};
use std::sync::LazyLock;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::styled::visible;

/// Set once text somebody wanted could not be written to stdout.
static OUTPUT_LOST: AtomicBool = AtomicBool::new(false);

static STDOUT_IS_TERMINAL: LazyLock<bool> = LazyLock::new(|| io::stdout().is_terminal());

/// Writes `args` to stdout. A failure other than a closed pipe is reported,
/// and remembered for [`exit`].
pub fn out(args: fmt::Arguments<'_>) {
    if let Err(e) = try_out(args) {
        note_lost(&e);
    }
}

/// Reports and remembers a stdout failure that lost wanted output.
fn note_lost(e: &io::Error) {
    if !matches!(
        e.kind(),
        io::ErrorKind::BrokenPipe | io::ErrorKind::Interrupted
    ) && !OUTPUT_LOST.swap(true, Ordering::Relaxed)
    {
        err(format_args!("error: failed to write to stdout: {e}\n"));
    }
}

/// Ends the process with `code`, or with 1 where `code` is success but output
/// was lost (see [`out`]).
pub fn exit(code: i32) -> ! {
    std::process::exit(exit_status(code, OUTPUT_LOST.load(Ordering::Relaxed)))
}

fn exit_status(code: i32, output_lost: bool) -> i32 {
    if code == 0 && output_lost { 1 } else { code }
}

/// Writes `args` to stderr; a failed write (a closed pipe) is dropped.
pub fn err(args: fmt::Arguments<'_>) {
    let _ = io::stderr().lock().write_all(visible(args).as_bytes());
}

/// Writes `args` to stdout and flushes, returning the failure. For output with
/// no end of its own (a followed log), where a failed write means stop.
///
/// # Errors
///
/// The error of the write or the flush.
pub fn try_out(args: fmt::Arguments<'_>) -> io::Result<()> {
    let mut stdout = io::stdout().lock();
    if *STDOUT_IS_TERMINAL {
        stdout.write_all(visible(args).as_bytes())?;
    } else {
        stdout.write_fmt(args)?;
    }
    stdout.flush()
}

/// Stdout for code that takes a [`Write`]: once the reader has gone, writes
/// report success, so finishing a report is not an error. Any other failure is
/// returned, and recorded for [`exit`] in case the caller only warns.
///
/// The bytes are written as they are, to a terminal too: it is for JSON and for what a
/// user's program printed.
#[derive(Debug, Default, Clone, Copy)]
pub struct Stdout;

impl Write for Stdout {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        let written = io::stdout().write(buf).inspect_err(note_lost);
        ignore_closed_pipe(written, buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        let flushed = io::stdout().flush().inspect_err(note_lost);
        ignore_closed_pipe(flushed, ())
    }
}

fn ignore_closed_pipe<T>(result: io::Result<T>, when_closed: T) -> io::Result<T> {
    match result {
        Err(e) if e.kind() == io::ErrorKind::BrokenPipe => Ok(when_closed),
        other => other,
    }
}

/// `print!` that never panics; see [`console`](crate::console).
#[macro_export]
macro_rules! out {
    ($($arg:tt)*) => {
        $crate::console::out(::std::format_args!($($arg)*))
    };
}

/// `println!` that never panics; see [`console`](crate::console).
#[macro_export]
macro_rules! outln {
    () => {
        $crate::console::out(::std::format_args!("\n"))
    };
    ($($arg:tt)*) => {
        $crate::console::out(::std::format_args!("{}\n", ::std::format_args!($($arg)*)))
    };
}

/// `eprint!` that never panics; see [`console`](crate::console).
#[macro_export]
macro_rules! err {
    ($($arg:tt)*) => {
        $crate::console::err(::std::format_args!($($arg)*))
    };
}

/// `eprintln!` that never panics; see [`console`](crate::console).
#[macro_export]
macro_rules! errln {
    () => {
        $crate::console::err(::std::format_args!("\n"))
    };
    ($($arg:tt)*) => {
        $crate::console::err(::std::format_args!("{}\n", ::std::format_args!($($arg)*)))
    };
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_closed_pipe_is_success_and_other_errors_are_not() {
        let closed = Err::<(), _>(io::Error::from(io::ErrorKind::BrokenPipe));
        assert!(ignore_closed_pipe(closed, ()).is_ok());
        let full = Err::<(), _>(io::Error::from(io::ErrorKind::StorageFull));
        assert!(ignore_closed_pipe(full, ()).is_err());
    }

    #[test]
    fn lost_output_fails_only_a_success() {
        assert_eq!(exit_status(0, false), 0);
        assert_eq!(exit_status(0, true), 1);
        assert_eq!(exit_status(3, true), 3);
    }
}
