// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! ANSI color support for the Beamtalk REPL.
//!
//! **DDD Context:** REPL — Presentation
//!
//! Provides ANSI color codes and a global color-enabled flag that respects
//! the `NO_COLOR` environment variable and `--no-color` CLI flag.

use beamtalk_cli::env::Env;
pub use beamtalk_process::styled::RESET;
use beamtalk_process::styled::Styled;
use std::sync::atomic::{AtomicBool, Ordering};

/// Global flag controlling whether color output is enabled.
/// Kept `pub(crate)` for use across the CLI crate (`color::init` is called by attach command) and in tests.
pub(crate) static COLOR_ENABLED: AtomicBool = AtomicBool::new(true);

/// Initialize color support based on CLI flag and environment.
///
/// Color is disabled if:
/// - `no_color_flag` is true (`--no-color` CLI argument)
/// - `NO_COLOR` environment variable is set (per <https://no-color.org/>)
/// - `TERM` environment variable is `dumb` (minimal terminal)
/// - stdout is not a terminal (piped output)
/// - stderr is not a terminal (error output is piped)
pub fn init(env: &Env, no_color_flag: bool) {
    let enabled = !no_color_flag
        && allowed(env)
        && std::io::IsTerminal::is_terminal(&std::io::stdout())
        && std::io::IsTerminal::is_terminal(&std::io::stderr());
    COLOR_ENABLED.store(enabled, Ordering::Relaxed);
}

/// Whether the environment leaves color on: `NO_COLOR` is not set and `TERM` is
/// not `dumb`.
fn allowed(env: &Env) -> bool {
    !env.is_set("NO_COLOR") && env.var("TERM").is_none_or(|v| v != "dumb")
}

/// Returns whether color output is currently enabled.
#[must_use]
pub fn is_enabled() -> bool {
    COLOR_ENABLED.load(Ordering::Relaxed)
}

// ANSI color codes

/// ANSI escape sequence for bold text.
pub const BOLD: &str = "\x1b[1m";
/// ANSI escape sequence for dim (faint) text.
pub const DIM: &str = "\x1b[2m";

/// ANSI escape sequence for red foreground text.
pub const RED: &str = "\x1b[31m";
/// ANSI escape sequence for green foreground text.
pub const GREEN: &str = "\x1b[32m";
/// ANSI escape sequence for yellow foreground text.
pub const YELLOW: &str = "\x1b[33m";
/// ANSI escape sequence for magenta foreground text.
pub const MAGENTA: &str = "\x1b[35m";
/// ANSI escape sequence for cyan foreground text.
pub const CYAN: &str = "\x1b[36m";
/// ANSI escape sequence for gray (bright black) foreground text.
pub const GRAY: &str = "\x1b[90m";

/// ANSI escape sequence for bold blue foreground text.
pub const BOLD_BLUE: &str = "\x1b[1;34m";
/// ANSI escape sequence for bold red foreground text.
pub const BOLD_RED: &str = "\x1b[1;31m";
/// ANSI escape sequence for bold cyan foreground text.
pub const BOLD_CYAN: &str = "\x1b[1;36m";

/// Wrap text with color codes if color is enabled.
#[must_use]
pub fn paint(color: &'static str, text: impl Into<Styled>) -> Styled {
    Painter(is_enabled()).paint(color, text)
}

/// Colors text for one output stream, for a command that writes to a terminal and
/// to a pipe in the same run. The REPL has the global flag ([`paint`]).
#[derive(Debug, Clone, Copy)]
pub struct Painter(bool);

impl Painter {
    /// Leaves text as it is.
    pub const PLAIN: Self = Self(false);
    #[cfg(test)]
    pub(crate) const COLOR: Self = Self(true);

    /// Colors if the stream is a terminal and `env` does not turn color off, by the
    /// rules of [`init`].
    #[must_use]
    pub fn for_stream(env: &Env, is_terminal: bool) -> Self {
        Self(is_terminal && allowed(env))
    }

    /// Wrap `text` in `color`; empty text stays empty.
    #[must_use]
    pub fn paint(self, color: &'static str, text: impl Into<Styled>) -> Styled {
        let text = text.into();
        if self.0 && !text.is_empty() {
            Styled::default().paint(color, text)
        } else {
            text
        }
    }
}

/// RAII guard that saves and restores `COLOR_ENABLED` on drop.
/// Defined here (not in `mod tests`) so `mod.rs` tests can import it via `super::color::ColorGuard`.
#[cfg(test)]
pub(super) struct ColorGuard {
    prev: bool,
}

#[cfg(test)]
impl ColorGuard {
    pub(super) fn disabled() -> Self {
        let prev = COLOR_ENABLED.load(Ordering::Relaxed);
        COLOR_ENABLED.store(false, Ordering::Relaxed);
        Self { prev }
    }

    pub(super) fn enabled() -> Self {
        let prev = COLOR_ENABLED.load(Ordering::Relaxed);
        COLOR_ENABLED.store(true, Ordering::Relaxed);
        Self { prev }
    }
}

#[cfg(test)]
impl Drop for ColorGuard {
    fn drop(&mut self) {
        COLOR_ENABLED.store(self.prev, Ordering::Relaxed);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serial_test::serial;

    #[test]
    #[serial(color)]
    fn paint_with_color_disabled() {
        let _guard = ColorGuard::disabled();
        assert_eq!(paint(RED, "hello"), "hello");
    }

    #[test]
    fn a_painter_follows_its_stream_and_the_environment() {
        let painted = |env: &[(&str, &str)], is_terminal| {
            let env = Env::from_pairs(env.iter().copied());
            Painter::for_stream(&env, is_terminal).paint(RED, "x") != "x"
        };
        assert!(painted(&[], true));
        assert!(painted(&[("TERM", "xterm")], true));
        assert!(!painted(&[], false));
        assert!(!painted(&[("NO_COLOR", "1")], true));
        assert!(!painted(&[("TERM", "dumb")], true));
    }

    #[test]
    #[serial(color)]
    fn paint_with_color_enabled() {
        let _guard = ColorGuard::enabled();
        assert_eq!(paint(RED, "hello"), "\x1b[31mhello\x1b[0m");
    }
}
