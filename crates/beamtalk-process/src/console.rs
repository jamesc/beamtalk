// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The one way the command-line binaries write to their own stdout and stderr
//! (BT-6953).
//!
//! `println!` and `eprintln!` panic when the write fails, so a reader that
//! hangs up (`beamtalk run … 2>&1 | head -1`) turned a status line into a
//! panic and exit 101. [`outln!`](crate::outln), [`out!`](crate::out),
//! [`errln!`](crate::errln) and [`err!`](crate::err) drop the text instead:
//! the command goes on and exits with the status it would have had with a
//! reader. A command that writes until it is interrupted must notice that the
//! reader has gone, and uses [`try_out`].
//!
//! `clippy::print_stdout` and `clippy::print_stderr` are on in the crates that
//! use this module, so a new `println!` fails `just clippy`.

use std::fmt;
use std::io::{self, Write};

/// Writes `args` to stdout; a failed write (a closed pipe) is dropped.
pub fn out(args: fmt::Arguments<'_>) {
    let _ = try_out(args);
}

/// Writes `args` to stderr; a failed write (a closed pipe) is dropped.
pub fn err(args: fmt::Arguments<'_>) {
    let _ = io::stderr().lock().write_fmt(args);
}

/// Writes `args` to stdout and flushes, returning the failure. For output with
/// no end of its own (a followed log), where a closed pipe means stop.
///
/// # Errors
///
/// The error of the write or the flush.
pub fn try_out(args: fmt::Arguments<'_>) -> io::Result<()> {
    let mut stdout = io::stdout().lock();
    stdout.write_fmt(args)?;
    stdout.flush()
}

/// Stdout for code that takes a [`Write`]: once the reader has gone, writes
/// report success, so finishing a report is not an error.
#[derive(Debug, Default, Clone, Copy)]
pub struct Stdout;

impl Write for Stdout {
    fn write(&mut self, buf: &[u8]) -> io::Result<usize> {
        ignore_closed_pipe(io::stdout().write(buf), buf.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        ignore_closed_pipe(io::stdout().flush(), ())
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
}
