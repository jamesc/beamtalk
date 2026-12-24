// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Finding programs on `PATH` and resolving the real `erl` launcher.
//!
//! The one `PATH` finder ([`find_on_path`], [`which`]) lives here; the CLI's
//! `doctor` and the version-manager lookup both use it (BT-6055). `HOME` also
//! tells version-manager shims (mise, asdf) where their own configuration is,
//! so an `erl` shim started with a private cookie home cannot find its
//! Erlang. [`erl_program`] therefore resolves the real `erl` script
//! (`<code:root_dir()>/bin/erl`, with the caller's own environment), which
//! needs no `HOME`. Behind a shim it first asks the manager (`mise which
//! erl`, `asdf which erl`) and boots a VM to ask only if that gives no usable
//! answer (BT-5243).
//!
//! **DDD Context:** Shared Infrastructure

use beamtalk_env::Env;
use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::process::Command;

/// `name` as the first executable on `env`'s `PATH`.
#[must_use]
pub fn which(env: &Env, name: &str) -> Option<PathBuf> {
    find_on_path(env.var_os("PATH")?, name)
}

/// The real `erl` launcher for `env`'s `PATH`, or plain `erl` if it cannot be
/// resolved. Resolved once per distinct `PATH`: the answer for a path never
/// changes within a process, and the slow cases (a version manager's answer, a
/// booted VM) are worth keeping.
pub fn erl_program(env: &Env) -> OsString {
    static RESOLVED: std::sync::Mutex<Vec<(OsString, OsString)>> =
        std::sync::Mutex::new(Vec::new());
    let cached = |path: &OsStr| {
        RESOLVED
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .iter()
            .find(|(p, _)| p == path)
            .map(|(_, program)| program.clone())
    };
    let Some(path) = env.var_os("PATH") else {
        tracing::warn!(
            "could not resolve the real `erl` (no PATH); starting `erl` from PATH. A version \
             manager's shim may not find its Erlang while a node boots with a private \
             cookie home (BT-5185)"
        );
        return OsString::from("erl");
    };
    if let Some(program) = cached(path) {
        return program;
    }
    let program = resolve_erl_in(path, || resolve_erl_program(env)).unwrap_or_else(|| {
        tracing::warn!(
            "could not resolve the real `erl`; starting `erl` from PATH. A version \
             manager's shim may not find its Erlang while a node boots with a private \
             cookie home (BT-5185)"
        );
        OsString::from("erl")
    });
    RESOLVED
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
        .push((path.to_os_string(), program.clone()));
    program
}

/// Resolve the real `erl` for `path`, cheapest source first: an installed
/// `erl` on `PATH` (no shim), then the version manager's own answer
/// ([`managed_erl`], BT-5243), and only then `probe`, which boots a VM.
fn resolve_erl_in(path: &OsStr, probe: impl FnOnce() -> Option<OsString>) -> Option<OsString> {
    installed_erl_in(path)
        .or_else(|| managed_erl(path).map(PathBuf::into_os_string))
        .or_else(probe)
}

/// How long a version manager gets to answer `which erl`.
const SHIM_HINT_TIMEOUT: std::time::Duration = std::time::Duration::from_secs(3);

/// The `erl` that a version manager's shim runs here, by the manager's own answer to
/// `which erl`, without booting a VM (BT-5243). `None` unless the first `erl` on `path`
/// is a shim that says which manager it belongs to.
pub fn erl_behind_shim(path: &OsStr) -> Option<PathBuf> {
    which_erl(&shim_owner(&find_on_path(path, "erl")?)?)
}

/// [`erl_behind_shim`], or what the managers on `path` answer if the `erl` there does
/// not say whose it is.
fn managed_erl(path: &OsStr) -> Option<PathBuf> {
    match find_on_path(path, "erl").and_then(|erl| shim_owner(&erl)) {
        Some(owner) => which_erl(&owner),
        None => ["mise", "asdf"]
            .into_iter()
            .filter_map(|manager| find_on_path(path, manager))
            .find_map(|manager| which_erl(&manager)),
    }
}

/// The version manager that runs the shim `erl`, if the shim says so: a mise shim
/// is a link to mise itself, and an asdf shim is a script that ends in
/// `exec <asdf> exec "erl" "$@"`.
fn shim_owner(erl: &Path) -> Option<PathBuf> {
    let real = std::fs::canonicalize(erl).ok()?;
    if real.file_stem()? == "mise" {
        return Some(real);
    }
    small_script(erl)?.lines().find_map(|line| {
        let (asdf, rest) = line.trim().strip_prefix("exec ")?.split_once(" exec ")?;
        let asdf = PathBuf::from(asdf.trim_matches('"'));
        let runs_erl = rest.split_whitespace().next()?.trim_matches('"') == "erl";
        (runs_erl && asdf.is_absolute() && asdf.file_name()? == "asdf").then_some(asdf)
    })
}

/// The text of a launcher script. It is small; never read a native binary whole.
#[must_use]
pub fn small_script(path: &Path) -> Option<String> {
    if std::fs::metadata(path).ok()?.len() > 64 * 1024 {
        return None;
    }
    std::fs::read_to_string(path).ok()
}

/// What `manager` answers to `which erl`.
///
/// The answer depends on the directory, the environment and the manager's
/// configuration, so it is kept for this process only. `None` is kept too: a
/// manager that gave no usable answer is not asked, or waited for, again.
fn which_erl(manager: &Path) -> Option<PathBuf> {
    static ANSWERS: std::sync::Mutex<Vec<(PathBuf, Option<PathBuf>)>> =
        std::sync::Mutex::new(Vec::new());
    // Held while the manager is asked, so that it is asked once.
    let mut answers = ANSWERS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some((_, answer)) = answers.iter().find(|(asked, _)| asked == manager) {
        return answer.clone();
    }
    let answer = ask_which_erl(manager);
    answers.push((manager.to_path_buf(), answer.clone()));
    answer
}

/// The answer is trusted only when it is an absolute, existing, executable file
/// named `erl` under a `bin/` directory. Any failure (non-zero exit, timeout, bad
/// path) is `None`, so the caller falls back to the boot probe.
fn ask_which_erl(manager: &Path) -> Option<PathBuf> {
    let mut cmd = Command::new(manager);
    cmd.args(["which", "erl"]);
    // Bounded: a grandchild holding the pipe must not stall us either.
    let out = crate::bounded_output::output_within(&mut cmd, SHIM_HINT_TIMEOUT).ok()?;
    if !(out.is_complete() && out.status.is_some_and(|s| s.success())) {
        return None;
    }
    let answer = String::from_utf8_lossy(&out.stdout)
        .lines()
        .next()
        .map(|line| PathBuf::from(line.trim()))?;
    valid_erl_hint(&answer).then_some(answer)
}

/// Why starting `program` failed, for the user (BT-6617).
///
/// A missing program (`ErrorKind::NotFound`) names the program and the `PATH`
/// that was searched, because "Is Erlang/OTP installed?" sends the user the
/// wrong way when OTP is installed but this process's `PATH` does not reach
/// it. Under ssh without a terminal (`SSH_CONNECTION` or `SSH_CLIENT` set, and
/// `terminal` false) it adds why: a non-interactive ssh login does not read
/// the files that set `PATH` in an interactive shell. Any other error keeps
/// the OS error text.
#[must_use]
pub fn spawn_failure_message(
    env: &Env,
    program: &str,
    err: &std::io::Error,
    terminal: bool,
) -> String {
    if err.kind() != std::io::ErrorKind::NotFound {
        return format!("Failed to start `{program}`: {err}");
    }
    let searched = env.var_os("PATH").map_or_else(
        || "(PATH is not set)".to_owned(),
        |p| p.to_string_lossy().into_owned(),
    );
    let mut msg = format!("`{program}` was not found on PATH.\nPATH searched: {searched}");
    let under_ssh = env.var_os("SSH_CONNECTION").is_some() || env.var_os("SSH_CLIENT").is_some();
    if under_ssh && !terminal {
        msg.push_str(
            "\nThis is a non-interactive ssh login: it does not read ~/.zshrc (or the part of \
             ~/.bashrc after its interactive check). Set PATH in ~/.zshenv (zsh) or at the top \
             of ~/.bashrc (bash). See docs/development/remote-access.md.",
        );
    } else {
        msg.push_str("\nInstall Erlang/OTP, or add its bin directory to PATH.");
    }
    msg
}

/// [`spawn_failure_message`] for the current process: `terminal` is whether
/// stdin is a terminal.
#[must_use]
pub fn spawn_failure(env: &Env, program: &str, err: &std::io::Error) -> String {
    use std::io::IsTerminal as _;
    spawn_failure_message(env, program, err, std::io::stdin().is_terminal())
}

/// `name` (with `.exe` on Windows) as the first executable on `path`.
pub fn find_on_path(path: &OsStr, name: &str) -> Option<PathBuf> {
    let file = if cfg!(windows) {
        format!("{name}.exe")
    } else {
        name.to_owned()
    };
    std::env::split_paths(path)
        .map(|dir| dir.join(&file))
        .find(|candidate| is_executable(candidate))
}

/// An absolute, existing, executable file named `erl` in a `bin` directory.
fn valid_erl_hint(path: &Path) -> bool {
    let name = if cfg!(windows) { "erl.exe" } else { "erl" };
    path.is_absolute()
        && path.file_name() == Some(OsStr::new(name))
        && path
            .parent()
            .and_then(Path::file_name)
            .is_some_and(|dir| dir == "bin")
        && is_executable(path)
}

/// The `erl` on `PATH`, when it already is an installation's own launcher
/// (its canonical path is `<root>/bin/erl` with a `<root>/releases`
/// directory): no shim, so no probe is needed.
fn installed_erl_in(path: &OsStr) -> Option<OsString> {
    let name = if cfg!(windows) { "erl.exe" } else { "erl" };
    // The first entry the OS itself would run: it skips non-executables.
    let found = std::env::split_paths(path)
        .map(|dir| dir.join(name))
        .find(|candidate| is_executable(candidate))?;
    let real = std::fs::canonicalize(&found).ok()?;
    // A shim symlinked to another binary (mise's are links to `mise`) is not
    // the launcher, whatever directory it lands in.
    if real.file_name() != Some(OsStr::new(name)) {
        return None;
    }
    let root = real.parent()?.parent()?;
    // Windows: keep the PATH hit; `canonicalize` gives a `\\?\` path.
    let program = if cfg!(windows) {
        std::path::absolute(&found).unwrap_or(found)
    } else {
        real.clone()
    };
    root.join("releases")
        .is_dir()
        .then(|| program.into_os_string())
}

/// A regular file the OS would run (on Unix: with an execute bit set).
pub fn is_executable(path: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt as _;
        std::fs::metadata(path).is_ok_and(|m| m.is_file() && m.permissions().mode() & 0o111 != 0)
    }
    #[cfg(not(unix))]
    {
        path.is_file()
    }
}

/// Ask `erl` (through any shim, with this process's environment) where its
/// installation is, and return that installation's own `bin/erl`.
fn resolve_erl_program(env: &Env) -> Option<OsString> {
    // `~ts`: the root may hold characters above U+00FF.
    let probe = "io:format(\"erl-root:~ts~n\", [code:root_dir()]), halt().";
    let output = super::ErlCommand::eval_probe(env, probe).output().ok()?;
    let stdout = String::from_utf8_lossy(&output.stdout);
    let root = stdout
        .lines()
        .find_map(|line| line.trim().strip_prefix("erl-root:"))?;
    let program = Path::new(root)
        .join("bin")
        .join(if cfg!(windows) { "erl.exe" } else { "erl" });
    program.is_file().then(|| program.into_os_string())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn not_found() -> std::io::Error {
        std::io::Error::from(std::io::ErrorKind::NotFound)
    }

    #[test]
    fn not_found_names_program_and_path() {
        let env = Env::from_pairs([("PATH", "/usr/bin:/bin")]);
        let m = spawn_failure_message(&env, "erl", &not_found(), false);
        assert!(m.contains("`erl` was not found on PATH"), "{m}");
        assert!(m.contains("PATH searched: /usr/bin:/bin"), "{m}");
        assert!(!m.contains("Is Erlang/OTP installed?"), "{m}");
        assert!(!m.contains("~/.zshenv"), "no ssh hint off ssh: {m}");
    }

    #[test]
    fn not_found_under_ssh_without_terminal_adds_hint() {
        for var in ["SSH_CONNECTION", "SSH_CLIENT"] {
            let env = Env::from_pairs([("PATH", "/usr/bin"), (var, "1.2.3.4 1 5.6.7.8 22")]);
            let m = spawn_failure_message(&env, "erlc", &not_found(), false);
            assert!(m.contains("`erlc` was not found"), "{m}");
            assert!(m.contains("~/.zshenv"), "{m}");
            assert!(m.contains("docs/development/remote-access.md"), "{m}");
        }
    }

    #[test]
    fn not_found_under_ssh_with_terminal_has_no_ssh_hint() {
        let env = Env::from_pairs([("PATH", "/usr/bin"), ("SSH_CONNECTION", "a b c d")]);
        let m = spawn_failure_message(&env, "erl", &not_found(), true);
        assert!(!m.contains("~/.zshenv"), "{m}");
    }

    #[test]
    fn unset_path_is_said() {
        let env = Env::from_pairs::<[(&str, &str); 0], _, _>([]);
        let m = spawn_failure_message(&env, "erl", &not_found(), false);
        assert!(m.contains("PATH is not set"), "{m}");
    }

    #[test]
    fn other_errors_keep_os_text() {
        let env = Env::from_pairs([("PATH", "/usr/bin")]);
        let err = std::io::Error::from(std::io::ErrorKind::PermissionDenied);
        let m = spawn_failure_message(&env, "erl", &err, false);
        assert!(m.starts_with("Failed to start `erl`"), "{m}");
        assert!(!m.contains("PATH searched"), "{m}");
    }

    /// A non-executable `erl` earlier on `PATH` is skipped, as the OS skips
    /// it when running a bare `erl`, so both pick the same installation.
    #[cfg(unix)]
    #[test]
    fn installed_erl_skips_a_non_executable_erl() {
        use std::os::unix::fs::PermissionsExt as _;
        let install = |mode: u32| {
            let root = tempfile::tempdir().unwrap();
            std::fs::create_dir_all(root.path().join("bin")).unwrap();
            std::fs::create_dir_all(root.path().join("releases")).unwrap();
            let erl = root.path().join("bin").join("erl");
            std::fs::write(&erl, "").unwrap();
            std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(mode)).unwrap();
            root
        };
        let not_runnable = install(0o644);
        let runnable = install(0o755);
        let path =
            std::env::join_paths([not_runnable.path().join("bin"), runnable.path().join("bin")])
                .unwrap();
        let expected = std::fs::canonicalize(runnable.path().join("bin").join("erl")).unwrap();
        assert_eq!(installed_erl_in(&path), Some(expected.into_os_string()));
    }

    /// A fake version-manager layout in a temp dir: `shims/erl` is a plain
    /// executable (not an install), and `<manager>` prints `answer`.
    #[cfg(unix)]
    struct FakeShim {
        _dir: tempfile::TempDir,
        path: OsString,
        real_erl: PathBuf,
    }

    #[cfg(unix)]
    fn fake_shim(manager: &str, script_body: &str) -> FakeShim {
        use std::os::unix::fs::PermissionsExt as _;
        let dir = tempfile::tempdir().unwrap();
        let exec = |p: &Path, body: &str| {
            std::fs::write(p, body).unwrap();
            std::fs::set_permissions(p, std::fs::Permissions::from_mode(0o755)).unwrap();
        };
        let real_bin = dir.path().join("install").join("bin");
        std::fs::create_dir_all(&real_bin).unwrap();
        let real_erl = real_bin.join("erl");
        exec(&real_erl, "#!/bin/sh\n");
        let shims = dir.path().join("shims");
        std::fs::create_dir_all(&shims).unwrap();
        exec(&shims.join("erl"), "#!/bin/sh\n"); // a shim: no `releases` dir
        let body = script_body.replace("@ERL@", real_erl.to_str().unwrap());
        exec(&shims.join(manager), &format!("#!/bin/sh\n{body}\n"));
        FakeShim {
            path: std::env::join_paths([&shims]).unwrap(),
            real_erl,
            _dir: dir,
        }
    }

    /// BT-5243: the manager's answer is used and no VM is booted.
    #[cfg(unix)]
    #[test]
    fn shim_hint_is_used_without_booting_a_vm() {
        let shim = fake_shim("mise", r#"[ "$1 $2" = "which erl" ] && echo "@ERL@""#);
        let resolved = resolve_erl_in(&shim.path, || panic!("probe must not run"));
        assert_eq!(resolved, Some(shim.real_erl.clone().into_os_string()));
    }

    #[cfg(unix)]
    #[test]
    fn asdf_hint_is_used_too() {
        let shim = fake_shim("asdf", r#"echo "@ERL@""#);
        let resolved = resolve_erl_in(&shim.path, || panic!("probe must not run"));
        assert_eq!(resolved, Some(shim.real_erl.clone().into_os_string()));
    }

    /// Bad answers fall back to the boot probe.
    #[cfg(unix)]
    #[test]
    fn bad_shim_hint_falls_back_to_the_probe() {
        for body in [
            "echo /nonexistent/bin/erl", // missing file
            "echo @ERL@.txt",            // wrong name
            "echo erl",                  // relative
            "echo @ERL@; exit 1",        // non-zero exit
            "echo ''",                   // empty
            "echo /bin/sh",              // executable, not `erl`
            "exec sleep 30",             // timeout
        ] {
            let shim = fake_shim("mise", body);
            let started = std::time::Instant::now();
            let resolved = resolve_erl_in(&shim.path, || Some(OsString::from("probed")));
            assert_eq!(resolved, Some(OsString::from("probed")), "{body}");
            assert!(started.elapsed() < SHIM_HINT_TIMEOUT * 3, "{body}");
        }
    }

    /// With both managers on `PATH`, the one whose shim is found is asked: the
    /// other one may have another Erlang.
    #[cfg(unix)]
    #[test]
    fn the_manager_that_owns_the_shim_is_asked() {
        use std::os::unix::fs::PermissionsExt as _;
        let mise = fake_shim("mise", r#"echo "@ERL@""#);
        let asdf = fake_shim("asdf", r#"echo "@ERL@""#);
        let program = |shim: &FakeShim, name: &str| Path::new(&shim.path).join(name);
        let path_with = |shims: &Path| {
            std::env::join_paths([shims, Path::new(&mise.path), Path::new(&asdf.path)]).unwrap()
        };

        let mise_shims = tempfile::tempdir().unwrap();
        std::os::unix::fs::symlink(program(&mise, "mise"), mise_shims.path().join("erl")).unwrap();
        assert_eq!(
            erl_behind_shim(&path_with(mise_shims.path())),
            Some(mise.real_erl.clone())
        );

        let asdf_shims = tempfile::tempdir().unwrap();
        let shim = asdf_shims.path().join("erl");
        let script = format!(
            "#!/usr/bin/env bash\n# asdf-plugin: erlang 28.0\n\
             exec {} exec \"erl\" \"$@\" # asdf_allow: ' asdf '\n",
            program(&asdf, "asdf").display()
        );
        std::fs::write(&shim, script).unwrap();
        std::fs::set_permissions(&shim, std::fs::Permissions::from_mode(0o755)).unwrap();
        assert_eq!(
            erl_behind_shim(&path_with(asdf_shims.path())),
            Some(asdf.real_erl.clone())
        );
    }

    /// A build needs the answer several times; the manager is asked once, also when
    /// its answer is of no use.
    #[cfg(unix)]
    #[test]
    fn a_manager_is_asked_once() {
        for (answer, usable) in [("@ERL@", true), ("nothing", false)] {
            let shim = fake_shim("mise", &format!("echo asked >> \"$0.log\"\necho {answer}"));
            for _ in 0..2 {
                assert_eq!(managed_erl(&shim.path).is_some(), usable);
            }
            let log = std::fs::read_to_string(Path::new(&shim.path).join("mise.log")).unwrap();
            assert_eq!(log, "asked\n");
        }
    }

    /// An `erl` outside a `bin/` directory is not trusted.
    #[cfg(unix)]
    #[test]
    fn hint_outside_bin_is_rejected() {
        use std::os::unix::fs::PermissionsExt as _;
        let dir = tempfile::tempdir().unwrap();
        let erl = dir.path().join("erl");
        std::fs::write(&erl, "").unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        assert!(!valid_erl_hint(&erl));
    }

    /// No manager on `PATH`: straight to the probe.
    #[cfg(unix)]
    #[test]
    fn missing_manager_falls_back_to_the_probe() {
        let empty = tempfile::tempdir().unwrap();
        let resolved = resolve_erl_in(empty.path().as_os_str(), || Some(OsString::from("probed")));
        assert_eq!(resolved, Some(OsString::from("probed")));
    }

    /// The resolved `erl` is a real file (not a bare name left for `PATH`),
    /// so a version-manager shim never sees the private `HOME`.
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    fn erl_program_is_the_installations_own_launcher() {
        let program = std::path::PathBuf::from(erl_program(&Env::from_process()));
        assert!(program.is_absolute() && program.is_file(), "{program:?}");
    }
}
