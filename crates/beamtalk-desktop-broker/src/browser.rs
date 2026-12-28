// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Open an address in the person's own browser: `beamtalk ide` opens the IDE
//! there, the desktop app the links that lead out of it.
//!
//! **DDD Context:** Desktop Shell

use std::io;
use std::process::{Command, Stdio};

use beamtalk_process::erl::Env;

/// The program that opens an address in the browser of `os`, with the
/// arguments before the address; `None` where there is no screen to open it on.
fn browser_command(os: &str, env: &Env) -> Option<(&'static str, &'static [&'static str])> {
    let set = |name| env.var_os(name).is_some_and(|value| !value.is_empty());
    match os {
        "macos" => Some(("open", &[])),
        "windows" => Some(("rundll32", &["url.dll,FileProtocolHandler"])),
        _ => (set("DISPLAY") || set("WAYLAND_DISPLAY")).then_some(("xdg-open", &[])),
    }
}

/// Open `address` in the browser; does nothing where there is no screen.
///
/// The operating system picks the program by what `address` is, so the caller
/// passes only addresses it means to open, never a path or a scheme it doesn't
/// know.
///
/// # Errors
///
/// If the program that opens it can't be started. The error names it.
pub fn open_browser(env: &Env, address: &str) -> io::Result<()> {
    let Some((program, args)) = browser_command(std::env::consts::OS, env) else {
        return Ok(());
    };
    let mut command = Command::new(program);
    command
        .args(args)
        .arg(address)
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());
    // A browser started here must not end with this command's Ctrl+C.
    #[cfg(unix)]
    std::os::unix::process::CommandExt::process_group(&mut command, 0);
    let mut child = command
        .spawn()
        .map_err(|e| io::Error::new(e.kind(), format!("{program}: {e}")))?;
    std::thread::spawn(move || child.wait());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_browser_is_opened_only_where_there_is_a_screen() {
        let none = Env::default();
        let x11 = Env::from_pairs([("DISPLAY", ":0")]);
        let wayland = Env::from_pairs([("WAYLAND_DISPLAY", "wayland-0")]);
        assert_eq!(browser_command("linux", &none), None);
        assert_eq!(browser_command("linux", &x11).unwrap().0, "xdg-open");
        assert_eq!(browser_command("linux", &wayland).unwrap().0, "xdg-open");
        assert_eq!(browser_command("macos", &none).unwrap().0, "open");
        assert_eq!(browser_command("windows", &none).unwrap().0, "rundll32");
    }
}
