// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! How the CLI hands an Erlang cookie to an `erl` it starts (BT-5126,
//! BT-5185).
//!
//! `-setcookie`, `ERL_AFLAGS` and `-args_file` all expand into the emulator's
//! argv, so any local user can read them from `ps` or `/proc/<pid>/cmdline`,
//! and a node must never be reachable with a cookie that appears there. Nor
//! may there be a window, while the node boots, in which it holds some other
//! cookie: a connection made then stays authenticated after the cookie
//! changes. So the node boots with the real cookie already in place:
//!
//! 1. [`CookieHome::new`] writes the cookie to `.erlang.cookie` (0400) in a
//!    fresh private (0700) directory;
//! 2. [`CookieHome::apply`] makes that directory the child's home for
//!    `erlexec` (`HOME` on Unix, `HOMEDRIVE` + `HOMEPATH` on Windows: the only
//!    variables it derives `-home` from), records the values it replaced, and
//!    leaves no cookie in argv or the environment. OTP's `auth` reads the
//!    file as the kernel boots, before distribution accepts a connection;
//! 3. the node's first `-eval` runs [`RESTORE_HOME_EVAL`]
//!    (`beamtalk_cookie_home:restore/0`), which puts the home variables back
//!    and removes the file and directory. A release node does the same at the
//!    start of `beamtalk_runtime_app:start/2`.
//!
//! `HOME` also tells version-manager shims (mise, asdf) where their own
//! configuration is, so an `erl` shim started with the private home cannot
//! find its Erlang. `beamtalk_process::erl::ErlCommand::node` therefore starts
//! the real `erl` script (`<code:root_dir()>/bin/erl`, resolved once with the
//! caller's own environment), which needs no `HOME` (BT-5185, BT-5243;
//! `beamtalk_process::erl::program`).
//!
//! The generated release launchers follow the same recipe; their scripts are
//! generated from [`COOKIE_HOME_ENV`], [`ORIG_PREFIX`] and
//! [`RESTORE_HOME_EVAL`], so the names cannot drift.
//!
//! **DDD Context:** CLI

use beamtalk_cli::env::Env;
use std::ffi::{OsStr, OsString};
use std::io::Write as _;
use std::path::Path;
use std::process::Command;

/// Environment variable naming the private cookie home (Erlang:
/// `beamtalk_cookie_home:home_env/0`; a conformance test compares them).
pub(crate) const COOKIE_HOME_ENV: &str = "BEAMTALK_COOKIE_HOME";

/// Prefix of the variables recording each replaced home variable, as
/// `set:<value>` or `unset` (Erlang: `beamtalk_cookie_home:orig_prefix/0`).
pub(crate) const ORIG_PREFIX: &str = "BEAMTALK_ORIG_";

/// Name prefix of every private cookie home, from the CLI and both release
/// launchers. `beamtalk_cookie_home:restore/0` deletes nothing in a directory
/// without it (Erlang: `beamtalk_cookie_home:cookie_dir_prefix/0`;
/// `names_match_the_erlang_restore_module` checks they agree).
pub(crate) const COOKIE_DIR_PREFIX: &str = "beamtalk-cookie-";

/// Erlang expression, first in a node's `-eval`, that undoes the private home.
pub(crate) const RESTORE_HOME_EVAL: &str = "beamtalk_cookie_home:restore()";

/// The home variables `erlexec` reads on this platform.
#[cfg(not(windows))]
const HOME_VARS: &[&str] = &["HOME"];
#[cfg(windows)]
const HOME_VARS: &[&str] = &["HOMEDRIVE", "HOMEPATH"];

/// A private directory holding the cookie a child `erl` boots with. Keep it
/// alive until the node has booted (its first `-eval` has run); the node
/// removes it itself, and dropping this removes whatever is left.
pub(crate) struct CookieHome {
    dir: tempfile::TempDir,
}

impl CookieHome {
    /// Write `cookie` to `.erlang.cookie` (owner read-only) in a fresh
    /// private directory.
    pub(crate) fn new(cookie: &str) -> std::io::Result<Self> {
        // Owner-only on Unix (set explicitly: the umask decides `tempfile`'s
        // mode); on Windows it sits in the per-user temp directory, whose ACL
        // admits only its owner.
        let dir = tempfile::Builder::new()
            .prefix(COOKIE_DIR_PREFIX)
            .tempdir()?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt as _;
            std::fs::set_permissions(dir.path(), std::fs::Permissions::from_mode(0o700))?;
        }
        let mut options = std::fs::OpenOptions::new();
        options.write(true).create_new(true);
        #[cfg(unix)]
        {
            use std::os::unix::fs::OpenOptionsExt as _;
            options.mode(0o400);
        }
        let mut file = options.open(dir.path().join(".erlang.cookie"))?;
        file.write_all(cookie.as_bytes())?;
        Ok(Self { dir })
    }

    /// The private directory.
    pub(crate) fn path(&self) -> &Path {
        self.dir.path()
    }

    /// Make the private directory `cmd`'s home for `erlexec`, recording the
    /// values replaced so [`RESTORE_HOME_EVAL`] can put them back. Call it
    /// after anything else that sets a home variable on `cmd`. For a `cmd`
    /// that inherits this process's environment.
    pub(crate) fn apply(&self, cmd: &mut Command, env: &Env) {
        self.apply_with(cmd, Some(env));
    }

    /// [`CookieHome::apply`] for a `cmd` whose environment was cleared
    /// (`env_clear()`): a home variable it does not set itself is recorded as
    /// unset, never taken from this process.
    pub(crate) fn apply_cleared(&self, cmd: &mut Command) {
        self.apply_with(cmd, None);
    }

    fn apply_with(&self, cmd: &mut Command, inherits: Option<&Env>) {
        for var in HOME_VARS {
            let explicit = cmd
                .get_envs()
                .find(|(k, _)| *k == OsStr::new(var))
                .map(|(_, v)| v.map(OsStr::to_os_string));
            let original = match explicit {
                Some(value) => value,
                None => inherits
                    .and_then(|env| env.var_os(var))
                    .map(OsStr::to_os_string),
            };
            let mut recorded = OsString::new();
            match original {
                Some(value) => {
                    recorded.push("set:");
                    recorded.push(value);
                }
                None => recorded.push("unset"),
            }
            cmd.env(format!("{ORIG_PREFIX}{var}"), recorded);
        }
        set_home_vars(cmd, self.path());
        cmd.env(COOKIE_HOME_ENV, self.path());
    }
}

#[cfg(not(windows))]
fn set_home_vars(cmd: &mut Command, dir: &Path) {
    cmd.env("HOME", dir);
}

/// `erlexec` joins `HOMEDRIVE` and `HOMEPATH`; split a `C:\...` path there,
/// or put the whole path in `HOMEPATH` (a UNC path has no drive letter).
#[cfg(windows)]
fn set_home_vars(cmd: &mut Command, dir: &Path) {
    let text = dir.as_os_str().to_string_lossy().into_owned();
    let has_drive = text.len() >= 2 && text.as_bytes()[1] == b':';
    if has_drive {
        cmd.env("HOMEDRIVE", &text[..2]).env("HOMEPATH", &text[2..]);
    } else {
        cmd.env("HOMEDRIVE", "").env("HOMEPATH", text);
    }
}

/// Remove the private home of a node that never got to do it, nor its CLI. Nothing that
/// isn't one, and nothing else in it.
pub(crate) fn remove_left_behind(home: &Path) {
    let is_one = home
        .file_name()
        .is_some_and(|name| name.to_string_lossy().starts_with(COOKIE_DIR_PREFIX));
    if home.is_absolute() && is_one {
        let _ = std::fs::remove_file(home.join(".erlang.cookie"));
        let _ = std::fs::remove_dir(home);
    }
}

/// Prefix `eval` with [`RESTORE_HOME_EVAL`] (both are comma-separated
/// expression sequences ending in `.` or not; this only prepends).
pub(crate) fn restore_then(eval: &str) -> String {
    format!("{RESTORE_HOME_EVAL}, {eval}")
}

#[cfg(test)]
mod tests {
    use super::*;
    use beamtalk_cli::env::BeamtalkPaths;
    use std::path::PathBuf;

    fn beamtalk_home_of(cmd: &Command) -> Option<PathBuf> {
        cmd.get_envs()
            .find(|(k, _)| *k == OsStr::new("BEAMTALK_HOME"))
            .and_then(|(_, v)| v)
            .map(PathBuf::from)
    }

    /// BT-5658: every cookie-home node is handed the root the CLI resolved,
    /// as an absolute path, so a node whose own resolution differs (Windows:
    /// Erlang reads `HOME`, Rust the profile folder) or whose working
    /// directory differs still writes where the CLI reads.
    #[test]
    fn erl_node_hands_the_node_the_absolute_cli_root() {
        let node_for = |env: &Env| {
            let paths = BeamtalkPaths::resolve(env);
            beamtalk_process::erl::ErlCommand::node(env, paths.root().ok()).into_command()
        };

        // No override: the node gets `<home>/.beamtalk`, which the CLI itself
        // resolves from the same environment.
        let unset_env = Env::from_pairs([("HOME", "/the/home")]);
        let unset = node_for(&unset_env);
        let expected = BeamtalkPaths::resolve(&unset_env)
            .root()
            .unwrap()
            .to_path_buf();
        assert_eq!(
            beamtalk_home_of(&unset),
            Some(std::path::absolute(&expected).unwrap())
        );
        assert_eq!(expected, Path::new("/the/home/.beamtalk"));

        // A relative override is made absolute against the CLI's working
        // directory, not left for the node to resolve against its own.
        let relative = node_for(&Env::from_pairs([("BEAMTALK_HOME", "rel-bt-home")]));
        let got = beamtalk_home_of(&relative).expect("BEAMTALK_HOME set");
        assert!(got.is_absolute(), "relative override kept: {got:?}");
        assert_eq!(got, std::env::current_dir().unwrap().join("rel-bt-home"));
    }

    #[cfg(unix)]
    #[test]
    fn cookie_home_is_private_and_holds_the_cookie() {
        use std::os::unix::fs::PermissionsExt as _;
        let home = CookieHome::new("s3cr3t").unwrap();
        let file = home.path().join(".erlang.cookie");
        assert_eq!(std::fs::read_to_string(&file).unwrap(), "s3cr3t");
        let mode = |p: &Path| std::fs::metadata(p).unwrap().permissions().mode() & 0o777;
        assert_eq!(mode(home.path()), 0o700);
        assert_eq!(mode(&file), 0o400);
        let dir = home.path().to_path_buf();
        drop(home);
        assert!(!dir.exists(), "dropping it removes what the node left");
    }

    #[cfg(unix)]
    #[test]
    fn apply_points_home_at_it_and_records_the_original() {
        let home = CookieHome::new("s3cr3t").unwrap();
        let mut cmd = Command::new("not-spawned");
        cmd.env_clear().env("HOME", "/real/home");
        home.apply(&mut cmd, &Env::default());
        let env = |k: &str| {
            cmd.get_envs()
                .find(|(n, _)| *n == OsStr::new(k))
                .and_then(|(_, v)| v)
                .map(|v| v.to_string_lossy().into_owned())
        };
        assert_eq!(env("HOME").as_deref(), home.path().to_str());
        assert_eq!(env(COOKIE_HOME_ENV).as_deref(), home.path().to_str());
        assert_eq!(
            env(&format!("{ORIG_PREFIX}HOME")).as_deref(),
            Some("set:/real/home")
        );
        assert!(cmd.get_args().all(|a| a != "-setcookie"));

        // A cleared environment records an unset home as unset, not this
        // process's value.
        let mut cleared = Command::new("not-spawned");
        cleared.env_clear();
        home.apply_cleared(&mut cleared);
        let orig = cleared
            .get_envs()
            .find(|(n, _)| *n == OsStr::new(&format!("{ORIG_PREFIX}HOME")))
            .and_then(|(_, v)| v);
        assert_eq!(orig, Some(OsStr::new("unset")));
        assert!(cmd.get_envs().all(|(_, v)| v.is_none_or(|v| v != "s3cr3t")));
    }

    /// The Rust names and the Erlang side are one contract; there is no
    /// shared code across the boundary, so pin both ends to the source.
    #[test]
    fn names_match_the_erlang_restore_module() {
        let src = std::fs::read_to_string(
            beamtalk_workspace::cargo_workspace_root!()
                .join("runtime/apps/beamtalk_runtime/src/beamtalk_cookie_home.erl"),
        )
        .unwrap();
        assert!(
            src.contains(&format!("-define(HOME_ENV, \"{COOKIE_HOME_ENV}\").")),
            "beamtalk_cookie_home.erl must read {COOKIE_HOME_ENV}"
        );
        assert!(
            src.contains(&format!("-define(ORIG_PREFIX, \"{ORIG_PREFIX}\").")),
            "beamtalk_cookie_home.erl must read {ORIG_PREFIX}*"
        );
        assert!(
            src.contains(&format!(
                "-define(COOKIE_DIR_PREFIX, \"{COOKIE_DIR_PREFIX}\")."
            )),
            "beamtalk_cookie_home.erl must only clean {COOKIE_DIR_PREFIX}* directories"
        );
        for var in HOME_VARS {
            assert!(
                src.contains(&format!("\"{var}\"")),
                "restore must cover {var}"
            );
        }
        let (module, rest) = RESTORE_HOME_EVAL.split_once(':').unwrap();
        let function = rest.strip_suffix("()").unwrap();
        assert_eq!(module, "beamtalk_cookie_home");
        assert!(
            src.contains(&format!("{function}/0")),
            "beamtalk_cookie_home must export {function}/0"
        );
    }

    #[test]
    fn restore_then_prepends() {
        assert_eq!(
            restore_then("halt()."),
            "beamtalk_cookie_home:restore(), halt()."
        );
    }

    /// BT-5126 / BT-5185, real node: started the way every CLI path starts
    /// one (private cookie home, restoring `-eval`), the node has the real
    /// cookie while neither `ps` nor `/proc/<pid>/cmdline` shows it, its `HOME`
    /// is the original again, and the private home is gone.
    #[cfg(unix)]
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    fn real_node_boots_with_cookie_and_restores_home() {
        use std::io::{BufRead, BufReader};
        use std::process::Stdio;
        let env = Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let runtime = beamtalk_cli::repl_startup::discover_beam_paths().unwrap();
        let cookie = crate::commands::workspace::storage::generate_cookie();
        let name = format!("bt5126_cookie_{}", std::process::id());
        let eval = restore_then(&format!(
            "io:format(\"COOKIE:~s~nHOME:~s~nENV:~p~n\", \
             [atom_to_list(erlang:get_cookie()), os:getenv(\"HOME\"), \
              os:getenv(\"{COOKIE_HOME_ENV}\")]), \
             timer:sleep(60000), halt()."
        ));
        let home = CookieHome::new(&cookie).unwrap();
        let private = home.path().to_path_buf();
        let mut cmd =
            beamtalk_process::erl::ErlCommand::node(&env, paths.root().ok()).into_command();
        cmd.args(["-noshell", "-sname", &name])
            .args(beamtalk_process::erl::loopback_dist_args(&env))
            .args(beamtalk_cli::repl_startup::beam_pa_args(&runtime.paths))
            .arg("-eval")
            .arg(eval)
            .env("HOME", "/the/real/home")
            .stdout(Stdio::piped())
            .stderr(Stdio::null());
        home.apply(&mut cmd, &Env::from_process());
        let mut child = cmd.spawn().expect("spawn erl");
        let mut lines = BufReader::new(child.stdout.take().unwrap()).lines();
        let reported = lines.next().and_then(Result::ok).unwrap_or_default();
        let home_line = lines.next().and_then(Result::ok).unwrap_or_default();
        let env_line = lines.next().and_then(Result::ok).unwrap_or_default();
        let pid = child.id();
        let checked = std::panic::catch_unwind(|| {
            beamtalk_workspace::test_argv::assert_not_in_argv(pid, &cookie);
        });
        let _ = child.kill();
        let _ = child.wait();
        checked.unwrap();
        assert_eq!(reported, format!("COOKIE:{cookie}"));
        assert_eq!(home_line, "HOME:/the/real/home");
        assert_eq!(env_line, "ENV:false", "the variable must be unset");
        assert!(!private.exists(), "the node removes its private home");
    }

    /// The `-setcookie` values on `pid`'s command line (Linux `/proc`).
    #[cfg(target_os = "linux")]
    fn argv_cookies(pid: u32) -> Vec<String> {
        let raw = std::fs::read(format!("/proc/{pid}/cmdline")).expect("read cmdline");
        let args: Vec<String> = raw
            .split(|b| *b == 0)
            .map(|a| String::from_utf8_lossy(a).into_owned())
            .collect();
        args.windows(2)
            .filter(|w| w[0] == "-setcookie")
            .map(|w| w[1].clone())
            .collect()
    }

    /// Ping `node` from a throwaway hidden node holding `cookie`.
    #[cfg(target_os = "linux")]
    fn ping_with(node: &str, cookie: &str) -> String {
        let env = Env::from_process();
        let probe = format!(
            "bt5185_probe_{}_{}",
            std::process::id(),
            rand::random::<u32>()
        );
        let out = beamtalk_process::erl::ErlCommand::probe(&env)
            .args([
                "-noshell",
                "-hidden",
                "-sname",
                &probe,
                "-setcookie",
                cookie,
            ])
            .args(beamtalk_process::erl::loopback_dist_args(&env))
            .arg("-eval")
            .arg(format!(
                "io:format(\"~p\", [net_adm:ping('{node}')]), halt()."
            ))
            .output()
            .expect("run probe erl");
        String::from_utf8_lossy(&out.stdout).trim().to_string()
    }

    /// BT-5185, real node: while a node started the CLI way is still booting
    /// (its first `-eval` has not run), nobody can connect to it with a cookie
    /// read from its command line; the real cookie works, so distribution is
    /// up and the check is not vacuous.
    #[cfg(target_os = "linux")]
    #[test]
    #[ignore = "integration test — requires Erlang/OTP runtime"]
    fn argv_cookie_never_reaches_a_booting_node() {
        use std::process::Stdio;
        let env = Env::from_process();
        let home = crate::commands::test_support::TestHome::new();
        let paths = home.paths();

        let runtime = beamtalk_cli::repl_startup::discover_beam_paths().unwrap();
        let cookie = crate::commands::workspace::storage::generate_cookie();
        let name = format!("bt5185_boot_{}", std::process::id());
        let node = format!("{name}@localhost");
        // Hold the node in its boot window until the test kills it: the
        // restoring step comes after an unbounded `receive`. The node first
        // writes `ready`, so the probe starts on a real signal (BT-5252): the
        // first `-eval` only runs once the kernel (and so distribution) is up.
        // Before, the test polled for a pong in a fixed 10 s window and held
        // the node with a fixed 20 s sleep; on a loaded CI runner the probe
        // VMs (one erl boot per poll) overran both and "never answered".
        let ready = std::env::temp_dir().join(format!("bt5185_ready_{}", std::process::id()));
        let _ = std::fs::remove_file(&ready);
        let eval = format!(
            "file:write_file(\"{}\", <<\"up\">>), receive stop -> ok end, {RESTORE_HOME_EVAL}, halt().",
            ready.display().to_string().replace('\\', "/")
        );
        let home = CookieHome::new(&cookie).unwrap();
        let mut cmd =
            beamtalk_process::erl::ErlCommand::node(&env, paths.root().ok()).into_command();
        cmd.args(["-noshell", "-sname", &node])
            .args(beamtalk_process::erl::loopback_dist_args(&env))
            .args(beamtalk_cli::repl_startup::beam_pa_args(&runtime.paths))
            .arg("-eval")
            .arg(eval)
            .stdout(Stdio::null())
            .stderr(Stdio::null());
        home.apply(&mut cmd, &Env::from_process());
        let mut child = cmd.spawn().expect("spawn erl");
        let checked = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            // Readiness: the node is up and parked in its first `-eval`.
            let deadline = std::time::Instant::now() + std::time::Duration::from_mins(2);
            while !ready.exists() {
                assert!(
                    child.try_wait().expect("poll erl").is_none(),
                    "erl exited before reaching its first -eval"
                );
                assert!(
                    std::time::Instant::now() < deadline,
                    "the node never reached its first -eval"
                );
                std::thread::sleep(std::time::Duration::from_millis(50));
            }
            // The node has exec'd into the VM by now, so its argv is final.
            let argv = argv_cookies(child.id());
            // The real cookie must answer: retry it, since `ready` only says
            // the first -eval is running, not that epmd registration is
            // visible to a probe yet. Only a positive result is retried; a
            // wrong cookie must never answer, so each argv cookie is probed
            // once, after the node is known to accept connections.
            let mut real_answers = false;
            for _ in 0..60 {
                if ping_with(&node, &cookie) == "pong" {
                    real_answers = true;
                    break;
                }
                std::thread::sleep(std::time::Duration::from_millis(200));
            }
            let mut answered: Vec<String> = Vec::new();
            if real_answers {
                answered.push(cookie.clone());
            }
            answered.extend(
                argv.iter()
                    .filter(|c| ping_with(&node, c) == "pong")
                    .cloned(),
            );
            for argv_cookie in &argv {
                assert!(
                    !answered.contains(argv_cookie),
                    "connected with the argv cookie {argv_cookie} during boot"
                );
            }
            assert!(
                answered.contains(&cookie),
                "the booting node never answered to the real cookie"
            );
        }));
        let _ = child.kill();
        let _ = child.wait();
        let _ = std::fs::remove_file(&ready);
        checked.unwrap();
    }
}
