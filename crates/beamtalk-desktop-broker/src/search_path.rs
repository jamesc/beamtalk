// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The `PATH` on which a desktop app finds the person's programs.
//!
//! An app started from the Dock or a menu gets the system's short `PATH`, not
//! the one the person's shell sets up, so it doesn't find `beamtalk`, `erl` or
//! `claude`, above all when a version manager such as mise puts them in place.
//! The only thing that knows is the login shell, so it is asked, once and with
//! a time limit. Only `PATH` is taken from its answer: whatever else a profile
//! sets (keys, tokens) stays in that shell.
//!
//! **DDD Context:** Desktop Shell

use std::ffi::OsString;
use std::path::{Path, PathBuf};
#[cfg(unix)]
use std::time::Duration;

use beamtalk_process::erl::Env;

use crate::cli_ops::exe_name;

/// Where programs are usually installed below a person's home: Beamtalk's own
/// installer, `cargo install`, user-local packages, mise.
pub const USER_BIN_DIRS: &[&str] = &[
    ".beamtalk/bin",
    ".cargo/bin",
    ".local/bin",
    ".local/share/mise/shims",
];

/// The same for the whole computer; the second is Homebrew on Apple silicon.
pub const SYSTEM_BIN_DIRS: &[&str] = &["/usr/local/bin", "/opt/homebrew/bin"];

/// How long the login shell gets. Its start files may do a lot, and a person
/// who opens the app waits for the first workspace this long at worst.
#[cfg(unix)]
const SHELL_LIMIT: Duration = Duration::from_secs(5);

/// The usual places for programs, for a person whose home is `home`.
#[must_use]
pub fn usual_dirs(home: Option<&Path>) -> Vec<PathBuf> {
    let user = home
        .into_iter()
        .flat_map(|home| USER_BIN_DIRS.iter().map(|dir| home.join(dir)));
    user.chain(SYSTEM_BIN_DIRS.iter().map(PathBuf::from))
        .collect()
}

/// The programs a person works with, as they are called here.
fn wanted() -> [&'static str; 3] {
    if cfg!(windows) {
        [exe_name(), "erl.exe", "claude.exe"]
    } else {
        [exe_name(), "erl", "claude"]
    }
}

/// The `PATH` for the person's programs: that of `env` if they are all on it,
/// else with the directories of the login shell before it (after it if it has
/// `beamtalk`) and the usual places last. A directory that is in several of them
/// keeps its first place, so that the person's own order holds, on macOS as on
/// Linux.
///
/// May take [`SHELL_LIMIT`]; call it once, and not on a thread that draws.
#[must_use]
pub fn resolve(env: &Env, home: Option<&Path>) -> OsString {
    let own = env.var_os("PATH").unwrap_or_default().to_os_string();
    let own_dirs = dirs_of(&own);
    if wanted().iter().all(|name| find(&own_dirs, name).is_some()) {
        return own;
    }
    #[cfg(unix)]
    let shell_dirs = shell_path(env, home, SHELL_LIMIT)
        .map(|path| dirs_of(&path))
        .unwrap_or_default();
    // Windows gives an app from the Start menu the person's PATH already.
    #[cfg(not(unix))]
    let shell_dirs = Vec::new();
    // Started from a terminal, the app's own PATH is the one that was meant.
    let order = if find(&own_dirs, exe_name()).is_some() {
        [own_dirs, shell_dirs]
    } else {
        [shell_dirs, own_dirs]
    };
    join(order.concat().into_iter().chain(usual_dirs(home))).unwrap_or(own)
}

fn dirs_of(path: &std::ffi::OsStr) -> Vec<PathBuf> {
    // Relative ones would depend on the folder the app was started in.
    std::env::split_paths(path)
        .filter(|dir| dir.is_absolute())
        .collect()
}

fn join(dirs: impl Iterator<Item = PathBuf>) -> Option<OsString> {
    let mut unique: Vec<PathBuf> = Vec::new();
    for dir in dirs {
        if !unique.contains(&dir) {
            unique.push(dir);
        }
    }
    std::env::join_paths(unique).ok()
}

fn find(dirs: &[PathBuf], name: &str) -> Option<PathBuf> {
    dirs.iter()
        .map(|dir| dir.join(name))
        .find(|program| program.is_file())
}

/// Whether the program `name` (without an extension) is on `path`.
#[must_use]
pub fn has_program(path: &std::ffi::OsStr, name: &str) -> bool {
    let name = format!("{name}{}", std::env::consts::EXE_SUFFIX);
    find(&dirs_of(path), &name).is_some()
}

/// Stands around the answer: a profile may print something of its own.
#[cfg(unix)]
const MARK: &str = "__beamtalk_path__";

/// The `PATH` in the person's interactive login shell, where version managers
/// are set up; `None` if the shell doesn't answer within `limit`.
#[cfg(unix)]
fn shell_path(env: &Env, home: Option<&Path>, limit: Duration) -> Option<OsString> {
    use std::os::unix::ffi::OsStringExt;
    use std::os::unix::process::CommandExt;

    let default = if cfg!(target_os = "macos") {
        "/bin/zsh"
    } else {
        "/bin/sh"
    };
    let shell = env
        .var_os("SHELL")
        .filter(|shell| Path::new(shell).is_absolute())
        .unwrap_or_else(|| default.as_ref());
    let mut command = std::process::Command::new(shell);
    command
        // `printenv`, as shells differ in how they show the variable.
        .args(["-ilc"])
        .arg(format!("echo {MARK}; /usr/bin/printenv PATH; echo {MARK}"))
        .env("TERM", "dumb");
    // What the start files add to is the PATH of `env`, as `SHELL` is its shell.
    if let Some(path) = env.var_os("PATH") {
        command.env("PATH", path);
    }
    if let Some(home) = home {
        command.current_dir(home);
    }
    // SAFETY: `setsid` is async-signal-safe and takes nothing from this process.
    // Without a terminal of its own the shell can't stop itself waiting for the
    // one the app was started from.
    unsafe {
        command.pre_exec(|| {
            libc::setsid();
            Ok(())
        });
    }
    let output = match beamtalk_process::bounded_output::output_within(&mut command, limit) {
        Ok(output) => output,
        Err(error) => {
            tracing::warn!(%error, shell = %shell.display(), "could not ask the login shell for PATH");
            return None;
        }
    };
    let answer = between_marks(&output.stdout);
    if answer.is_none() {
        tracing::warn!(shell = %shell.display(), "the login shell did not say its PATH in time");
    }
    answer.map(|path| OsString::from_vec(path.to_vec()))
}

/// The line between two [`MARK`] lines, if it is there and not empty.
#[cfg(unix)]
fn between_marks(output: &[u8]) -> Option<&[u8]> {
    let mut lines = output.split(|byte| *byte == b'\n');
    lines.find(|line| line.ends_with(MARK.as_bytes()))?;
    let answer = lines.next()?;
    (!answer.is_empty() && lines.next()? == MARK.as_bytes()).then_some(answer)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The IDE looks in the same places when it starts the agent's programs.
    #[test]
    fn the_usual_places_are_those_of_the_ide() {
        let source = include_str!("../../../editors/liveview/lib/bt_attach/agent/environment.ex");
        for places in [USER_BIN_DIRS, SYSTEM_BIN_DIRS] {
            let list = format!("~w({})", places.join(" "));
            assert!(source.contains(&list), "environment.ex has no {list}");
        }
    }

    #[cfg(unix)]
    mod unix {
        use super::*;
        use std::os::unix::fs::PermissionsExt;

        fn program(dir: &Path, name: &str, content: &str) -> PathBuf {
            std::fs::create_dir_all(dir).unwrap();
            let path = dir.join(name);
            std::fs::write(&path, content).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            path
        }

        /// A home with a shell that prints a greeting and then runs its
        /// command with `tools` before its PATH.
        fn home_with_shell(tail: &str) -> (tempfile::TempDir, Env) {
            let home = tempfile::TempDir::new().unwrap();
            let tools = home.path().join("tools");
            let shell = program(
                home.path(),
                "shell",
                &format!(
                    "#!/bin/sh\necho hello\nexport TOKEN=secret\n\
                     PATH={}:$PATH\nexport PATH\n{tail}\n",
                    tools.display()
                ),
            );
            let env = Env::from_pairs([
                ("PATH", "/usr/bin:/bin"),
                ("SHELL", shell.to_str().unwrap()),
            ]);
            (home, env)
        }

        #[test]
        fn the_shells_directories_come_first_then_the_own_then_the_usual_ones() {
            // The shell has `/opt/homebrew/bin` itself, as on a Mac with Homebrew:
            // it keeps the place that the shell gives it.
            let (home, env) = home_with_shell("PATH=/opt/homebrew/bin:$PATH\n/bin/sh -c \"$2\"");
            let path = resolve(&env, Some(home.path()));
            let of_home = |dir: &str| home.path().join(dir);
            assert_eq!(
                dirs_of(&path),
                [
                    PathBuf::from("/opt/homebrew/bin"),
                    of_home("tools"),
                    PathBuf::from("/usr/bin"),
                    PathBuf::from("/bin"),
                    of_home(".beamtalk/bin"),
                    of_home(".cargo/bin"),
                    of_home(".local/bin"),
                    of_home(".local/share/mise/shims"),
                    PathBuf::from("/usr/local/bin"),
                ]
            );
            assert!(!path.to_string_lossy().contains("secret"));
        }

        #[test]
        fn a_shell_that_does_not_answer_is_given_up() {
            let (home, env) = home_with_shell("sleep 60");
            let start = std::time::Instant::now();
            let limit = Duration::from_millis(300);
            assert_eq!(shell_path(&env, Some(home.path()), limit), None);
            assert!(start.elapsed() < Duration::from_secs(10));
        }

        #[test]
        fn the_shell_is_not_asked_when_everything_is_there() {
            let (home, _) = home_with_shell("exit 1");
            let bin = home.path().join("bin");
            for name in wanted() {
                program(&bin, name, "");
            }
            let own = bin.to_str().unwrap();
            let env = Env::from_pairs([("PATH", own), ("SHELL", "/nonexistent/shell")]);
            assert_eq!(resolve(&env, Some(home.path())), own);
            assert!(has_program(own.as_ref(), "erl"));
            assert!(!has_program("/nonexistent".as_ref(), "erl"));
        }

        #[test]
        fn a_path_with_beamtalk_on_it_stays_in_front() {
            let (home, env) = home_with_shell(r#"/bin/sh -c "$2""#);
            let bin = home.path().join("bin");
            program(&bin, "beamtalk", "");
            let shell = env.var_os("SHELL").unwrap();
            let env = Env::from_pairs([
                ("PATH", bin.to_str().unwrap()),
                ("SHELL", shell.to_str().unwrap()),
            ]);
            let dirs = dirs_of(&resolve(&env, Some(home.path())));
            assert_eq!(dirs[..2], [bin, home.path().join("tools")]);
        }

        #[test]
        fn an_answer_that_is_cut_off_is_none() {
            let whole = format!("motd\n{MARK}\n/a:/b\n{MARK}\n");
            assert_eq!(between_marks(whole.as_bytes()), Some(&b"/a:/b"[..]));
            for bad in ["", "/a:/b\n", &whole[..12], &format!("{MARK}\n\n{MARK}\n")] {
                assert_eq!(between_marks(bad.as_bytes()), None, "{bad:?}");
            }
        }
    }
}
