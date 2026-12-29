// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Open an address in the person's own browser: `beamtalk ide` opens the IDE
//! there, the desktop app the links that lead out of it. Also a folder in the
//! file manager and a log in the program for text.
//!
//! **DDD Context:** Desktop Shell

use std::io;
use std::path::Path;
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

/// Whether there is a screen to open anything on.
#[must_use]
pub fn has_screen(env: &Env) -> bool {
    browser_command(std::env::consts::OS, env).is_some()
}

/// Start the installed `program`, which goes on by itself.
///
/// # Errors
///
/// If it can't be started. The error names it.
pub fn start_program(program: &Path, args: &[&str]) -> io::Result<()> {
    let mut command = Command::new(program);
    command.args(args);
    start(command, &program.to_string_lossy())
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
    command.args(args).arg(address);
    start(command, program)
}

/// Show `folder` in the system's file manager; does nothing where there is no
/// screen.
///
/// # Errors
///
/// If `folder` is not there, or the program can't be started.
pub fn open_folder(env: &Env, folder: &Path) -> io::Result<()> {
    if !folder.is_dir() {
        return Err(io::Error::new(
            io::ErrorKind::NotFound,
            format!("there is no folder {}", folder.display()),
        ));
    }
    let os = std::env::consts::OS;
    let Some((program, _)) = browser_command(os, env) else {
        return Ok(());
    };
    let mut command = folder_command(os, program);
    command.arg(folder);
    start(command, program)
}

/// The command that shows a folder. It names the file manager where it can:
/// macOS starts a folder called `x.app` as a program otherwise.
fn folder_command(os: &str, browser: &str) -> Command {
    match os {
        "macos" => {
            let mut open = Command::new("open");
            open.args(["-a", "Finder"]);
            open
        }
        "windows" => Command::new("explorer"),
        _ => Command::new(browser),
    }
}

/// Open the log `file` in the program for text; does nothing where there is no
/// screen.
///
/// # Errors
///
/// If the program can't be started.
pub fn open_log(env: &Env, file: &Path) -> io::Result<()> {
    let os = std::env::consts::OS;
    let Some((program, args)) = browser_command(os, env) else {
        return Ok(());
    };
    let mut command = Command::new(program);
    command
        .args(if os == "macos" { &["-t"] } else { args })
        .arg(file);
    start(command, program)
}

fn start(mut command: Command, program: &str) -> io::Result<()> {
    command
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
    fn a_folder_is_never_started_as_a_program() {
        let mac = folder_command("macos", "open");
        assert_eq!(mac.get_args().collect::<Vec<_>>(), ["-a", "Finder"]);
        assert_eq!(
            folder_command("windows", "rundll32").get_program(),
            "explorer"
        );
        assert_eq!(
            folder_command("linux", "xdg-open").get_program(),
            "xdg-open"
        );
        assert!(open_folder(&Env::default(), Path::new("/no/such/folder")).is_err());
    }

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
