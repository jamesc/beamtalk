// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `bin/<name>` (POSIX `sh`) and `bin/<name>.cmd` (Windows) — the release's
//! operator interface (ADR 0125 §1.6/§1.7, BT-3573).
//!
//! Generated from the static templates in `templates/launcher.sh` and
//! `templates/launcher.cmd` by substituting the handful of values only
//! `beamtalk release` knows at build time (`__RELEASE_NAME__`,
//! `__RELEASE_VSN__`, `__ERTS_VERSION__`, `__INCLUDE_ERTS__`) — every other
//! path in the templates is resolved by the script itself, relative to its
//! own location, so neither template hardcodes an absolute path.
//!
//! The verbs (`foreground`/`stop`/`ping`/`remote_console`/`eval`/`rpc`/
//! `version`) dispatch into `beamtalk_release_launcher` (in
//! `beamtalk_workspace`) for everything that touches Beamtalk code — the
//! shared `beamtalk_repl_eval:dispatch_sync/3` core the WebSocket
//! `run-entry` op also runs — so the scripts themselves do only
//! process/argument wiring.

use camino::{Utf8Path, Utf8PathBuf};
use miette::{Context, IntoDiagnostic, Result};

use crate::commands::cookie_env;

const LAUNCHER_SH_TEMPLATE: &str = include_str!("templates/launcher.sh");
const LAUNCHER_CMD_TEMPLATE: &str = include_str!("templates/launcher.cmd");

/// Write `bin/<name>` and `bin/<name>.cmd` into `release_dir`, returning
/// their paths. `erts_version` is only substituted, never read, when
/// `include_erts` is `false` — the script probes for a bundled ERTS at
/// runtime and falls back to the host `erl`/`erl.exe` either way, so a stale
/// `erts_version` in a `--no-include-erts` build is harmless.
///
/// # Errors
///
/// Returns an error if the `bin/` directory or either script cannot be
/// written, or (POSIX only) if the executable bit cannot be set.
pub fn write_launcher_scripts(
    release_dir: &Utf8Path,
    release_name: &str,
    release_vsn: &str,
    erts_version: &str,
    include_erts: bool,
) -> Result<(Utf8PathBuf, Utf8PathBuf)> {
    let bin_dir = release_dir.join("bin");
    std::fs::create_dir_all(bin_dir.as_std_path())
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to create '{bin_dir}'"))?;

    let sh_content = render_template(
        LAUNCHER_SH_TEMPLATE,
        release_name,
        release_vsn,
        erts_version,
        include_erts,
    );
    let cmd_content = render_template(
        LAUNCHER_CMD_TEMPLATE,
        release_name,
        release_vsn,
        erts_version,
        include_erts,
    );

    let sh_path = bin_dir.join(release_name);
    std::fs::write(sh_path.as_std_path(), sh_content)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write '{sh_path}'"))?;
    // Windows has no POSIX executable bit; `bin/<name>.cmd` is directly runnable
    // and `bin/<name>` is only ever invoked on a POSIX host.
    crate::commands::util::set_executable_bit(sh_path.as_std_path())?;

    let cmd_path = bin_dir.join(format!("{release_name}.cmd"));
    // `\r\n` line endings: the `.cmd` template embeds Windows batch escape
    // sequences (`^`) that are line-ending sensitive under `cmd.exe`, and
    // this file is only ever read by `cmd.exe`.
    let cmd_content_crlf = to_crlf(&cmd_content);
    std::fs::write(cmd_path.as_std_path(), cmd_content_crlf)
        .into_diagnostic()
        .wrap_err_with(|| format!("Failed to write '{cmd_path}'"))?;

    Ok((sh_path, cmd_path))
}

fn render_template(
    template: &str,
    release_name: &str,
    release_vsn: &str,
    erts_version: &str,
    include_erts: bool,
) -> String {
    // A single left-to-right pass over `template`, substituting each
    // placeholder as it's found and resuming the scan *after* the
    // substituted value — never chained `.replace()` calls, each of which
    // would re-scan the *whole* string (including text a previous call just
    // substituted in). `[release] name`/`[package] version` are validated
    // (`validate_release_path_component`) but that only rejects path
    // separators/whitespace/control characters — a value that happens to
    // spell another placeholder verbatim (e.g. `[release] name =
    // "__RELEASE_VSN__"`) would otherwise have its own already-substituted
    // occurrence corrupted by a later `.replace()` in the chain.
    let utf8_flags = beamtalk_process::erl::utf8_boot_flags();
    let halt_flush_flags = beamtalk_process::erl::HALT_FLUSH_ARGS.join(" ");
    let placeholders: [(&str, &str); 12] = [
        // A literal TAB for `launcher.cmd`'s `RELEASE_COOKIE` check (BT-5107).
        ("__TAB__", "\t"),
        // The cookie handoff names come from `cookie_env`, the one source
        // for the CLI's own nodes too (BT-5126, BT-5185).
        ("__COOKIE_HOME_ENV__", cookie_env::COOKIE_HOME_ENV),
        ("__ORIG_PREFIX__", cookie_env::ORIG_PREFIX),
        ("__RESTORE_HOME_EVAL__", cookie_env::RESTORE_HOME_EVAL),
        ("__COOKIE_DIR_PREFIX__", cookie_env::COOKIE_DIR_PREFIX),
        // UTF-8 arguments, names and output for the client verbs, which do
        // not load `vm.args` (BT-6926).
        ("__UTF8_FLAGS__", &utf8_flags),
        // The limit on the final halt, for the same reason (BT-6907).
        ("__HALT_FLUSH_FLAGS__", &halt_flush_flags),
        // `launcher.cmd`'s `eval` and `rpc` run an entry that may read stdin (BT-7004).
        ("__PROBE_STDIN__", beamtalk_process::erl::PROBE_STDIN_CMD),
        ("__RELEASE_NAME__", release_name),
        ("__RELEASE_VSN__", release_vsn),
        ("__ERTS_VERSION__", erts_version),
        (
            "__INCLUDE_ERTS__",
            if include_erts { "true" } else { "false" },
        ),
    ];

    let mut out = String::with_capacity(template.len());
    let mut rest = template;
    'scan: while !rest.is_empty() {
        for (placeholder, value) in &placeholders {
            if let Some(after) = rest.strip_prefix(placeholder) {
                out.push_str(value);
                rest = after;
                continue 'scan;
            }
        }
        // No placeholder matches at this position — copy one char forward.
        // `char_indices` gives the byte length of the char at position 0 so
        // this stays UTF-8-safe (`vm.args`/error text can carry non-ASCII).
        let ch_len = rest.chars().next().map_or(1, char::len_utf8);
        out.push_str(&rest[..ch_len]);
        rest = &rest[ch_len..];
    }
    out
}

/// Normalise `content` to `\r\n` line endings — first strip any `\r` that
/// might already be present (so this is idempotent regardless of how the
/// template file itself is checked out / line-ending-normalised by git),
/// then re-insert `\r` before every `\n`.
fn to_crlf(content: &str) -> String {
    content.replace("\r\n", "\n").replace('\n', "\r\n")
}

#[cfg(test)]
mod tests {
    use super::*;
    use tempfile::TempDir;

    /// A `sh`/`bash` command for running a launcher, with its working directory
    /// pinned to this crate. `cargo test` runs every test in one process, and a
    /// `#[serial(cwd)]` test (`with_cwd`) can hold the process cwd in a temp
    /// directory it is about to delete; a shell spawned then inherits it and
    /// reports `getcwd() failed` on stderr (BT-5780, seen in
    /// `test-hermetic-home`; BT-5813; BT-5820). The one helper every launcher
    /// test spawns its shell through; `launcher_tests_ignore_a_deleted_process_cwd`
    /// fails if a shell inherits the cwd.
    #[cfg(unix)]
    fn shell(program: &str) -> std::process::Command {
        let mut cmd = std::process::Command::new(program);
        cmd.current_dir(crate::commands::test_support::stable_project_dir());
        cmd
    }

    fn write_scripts(include_erts: bool) -> (Utf8PathBuf, TempDir) {
        let temp = TempDir::new().unwrap();
        let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();
        write_launcher_scripts(&root, "orders", "1.4.0", "16.0.2", include_erts).unwrap();
        (root, temp)
    }

    #[test]
    fn write_launcher_scripts_creates_both_files() {
        let (root, _temp) = write_scripts(true);
        assert!(root.join("bin/orders").is_file());
        assert!(root.join("bin/orders.cmd").is_file());
    }

    #[test]
    fn write_launcher_scripts_substitutes_placeholders() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(sh.contains("RELEASE_NAME=\"orders\""), "{sh}");
        assert!(sh.contains("RELEASE_VSN=\"1.4.0\""), "{sh}");
        assert!(sh.contains("ERTS_VSN=\"16.0.2\""), "{sh}");
        assert!(sh.contains("INCLUDE_ERTS=\"true\""), "{sh}");
        assert!(!sh.contains("__RELEASE_NAME__"), "{sh}");
        assert!(!sh.contains("__RELEASE_VSN__"), "{sh}");
        assert!(!sh.contains("__ERTS_VERSION__"), "{sh}");
        assert!(!sh.contains("__INCLUDE_ERTS__"), "{sh}");

        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(cmd.contains("RELEASE_NAME=orders"), "{cmd}");
        assert!(!cmd.contains("__RELEASE_NAME__"), "{cmd}");
    }

    /// A `[release] name`/`[package] version` value that happens to spell
    /// another placeholder verbatim must not have its own already-substituted
    /// occurrence corrupted by a later substitution — see `render_template`'s
    /// single-pass-scan doc comment for why chained `.replace()` calls were
    /// unsafe here.
    #[test]
    fn render_template_is_safe_when_a_value_spells_another_placeholder() {
        let sh = render_template(
            LAUNCHER_SH_TEMPLATE,
            "__RELEASE_VSN__",
            "1.4.0",
            "16.0.2",
            true,
        );
        assert!(
            sh.contains("RELEASE_NAME=\"__RELEASE_VSN__\""),
            "the release name's literal value must survive verbatim: {sh}"
        );
        assert!(
            sh.contains("RELEASE_VSN=\"1.4.0\""),
            "the actual version placeholder must still substitute correctly: {sh}"
        );
    }

    /// BT-7004: `eval` and `rpc` each ask about stdin right before their node
    /// starts, on whatever system the release is built.
    #[test]
    fn the_cmd_probes_stdin_before_eval_and_before_rpc() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path())
            .unwrap()
            .replace("\r\n", "\n");
        assert!(!cmd.contains("__PROBE_STDIN__"), "{cmd}");
        let probe = format!("{}\n\"%ERL%\"", beamtalk_process::erl::PROBE_STDIN_CMD);
        let starts: Vec<&str> = cmd.split(&probe).skip(1).collect();
        assert_eq!(starts.len(), 2, "{cmd}");
        for (start, entry) in starts.iter().zip(["eval_main()", "rpc_client_main()"]) {
            let node = start.split("-extra").next().unwrap();
            assert!(node.contains(entry), "{node}");
        }
    }

    #[test]
    fn write_launcher_scripts_no_include_erts_substitutes_false() {
        let (root, _temp) = write_scripts(false);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(sh.contains("INCLUDE_ERTS=\"false\""), "{sh}");
    }

    #[test]
    fn write_launcher_scripts_no_hardcoded_absolute_paths() {
        // Neither script may embed the *host build machine's* absolute
        // release directory — everything resolves relative to the script's
        // own location at runtime (ADR 0125's own acceptance criterion).
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(
            !sh.contains(root.as_str()),
            "launcher.sh must not embed the build-time release dir: {sh}"
        );
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(
            !cmd.contains(root.as_str()),
            "launcher.cmd must not embed the build-time release dir: {cmd}"
        );
    }

    /// BT-5127: every client verb that starts a distributed node pins its
    /// listener to loopback (the foreground node gets it from `vm.args`).
    #[test]
    fn write_launcher_scripts_pin_client_nodes_to_loopback() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert_eq!(sh.matches("-hidden -sname").count(), 4);
        assert_eq!(
            sh.matches(
                "-hidden -sname \\\"\\$SNAME\\\" -kernel inet_dist_use_interface '{127,0,0,1}'"
            )
            .count(),
            4,
            "launcher.sh client verbs must pin loopback: {sh}"
        );
        assert_eq!(cmd.matches("-hidden -sname").count(), 4);
        assert_eq!(
            cmd.matches("-kernel inet_dist_use_interface \"{127,0,0,1}\"")
                .count(),
            4,
            "launcher.cmd client verbs must pin loopback: {cmd}"
        );
    }

    /// BT-5233 (ADR 0126 amendment D2): under `RELEASE_DISTRIBUTION=tls`
    /// every verb that starts a distributed node runs the Erlang-side check
    /// first, then uses `-name`, `-proto_dist`, the option file and the
    /// checked interface, in both launchers.
    #[test]
    fn write_launcher_scripts_follow_the_tls_opt_in() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        for (name, script) in [("launcher.sh", &sh), ("launcher.cmd", &cmd)] {
            assert!(
                script.contains("RELEASE_DISTRIBUTION")
                    && script.contains("beamtalk_release_launcher:tls_preflight_main()"),
                "{name} must check the TLS opt-in: {script}"
            );
            assert!(
                script.contains("plain TCP off-host is not offered"),
                "{name}: {script}"
            );
        }
        // foreground + stop/ping/remote_console/rpc
        assert_eq!(
            sh.matches("\n        select_distribution\n").count(),
            5,
            "launcher.sh: every distributed verb runs the check: {sh}"
        );
        assert_eq!(
            cmd.matches("call :select_distribution\r\nif errorlevel 1 exit /b !errorlevel!")
                .count(),
            5,
            "launcher.cmd: every distributed verb runs the check: {cmd}"
        );
        assert_eq!(
            cmd.matches(
                "-hidden -name \"%SNAME%@!TLS_HOST!\" -proto_dist !TLS_PROTO! \
                 -ssl_dist_optfile \"!TLS_OPTFILE!\" -kernel inet_dist_use_interface \"!TLS_INTERFACE!\""
            )
            .count(),
            4,
            "launcher.cmd client verbs must follow the TLS opt-in: {cmd}"
        );
        assert!(
            cmd.contains(
                "-name \"%THIS_NODE%\" -proto_dist !TLS_PROTO! -ssl_dist_optfile \"!TLS_OPTFILE!\""
            ),
            "launcher.cmd foreground must follow the TLS opt-in: {cmd}"
        );
        assert!(
            cmd.contains("set \"ERL_EPMD_ADDRESS=!TLS_EPMD!\""),
            "launcher.cmd: epmd follows the interface: {cmd}"
        );
    }

    #[test]
    fn write_launcher_scripts_lists_every_verb() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        for verb in [
            "foreground",
            "stop",
            "ping",
            "remote_console",
            "eval",
            "rpc",
            "version",
        ] {
            assert!(sh.contains(verb), "launcher.sh missing verb '{verb}': {sh}");
        }
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        for verb in [
            "foreground",
            "stop",
            "ping",
            "remote_console",
            "eval",
            "rpc",
            "version",
        ] {
            assert!(
                cmd.contains(verb),
                "launcher.cmd missing verb '{verb}': {cmd}"
            );
        }
    }

    /// The exact bug this guards against: `-sname` used to be baked into
    /// `vm.args` at build time — `erl` keeps the *first* `-sname` it sees
    /// and warns on a duplicate, so nothing the launcher passed afterwards
    /// could ever override it, making it impossible to run two instances
    /// of the same release on one host (ADR 0126 §9's "development,
    /// testing" same-host clustering). Both launchers must compute
    /// `-sname` themselves from `RELEASE_NODE` (falling back to the
    /// release name), and `foreground` must actually pass it on the `erl`
    /// command line — not just the client verbs.
    #[test]
    fn write_launcher_scripts_support_release_node_override() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(
            sh.contains("RELEASE_NODE"),
            "launcher.sh must read RELEASE_NODE: {sh}"
        );
        assert!(
            sh.contains("-sname \"$(node_sname)\""),
            "launcher.sh's foreground verb must pass -sname on the erl command line: {sh}"
        );

        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(
            cmd.contains("RELEASE_NODE"),
            "launcher.cmd must read RELEASE_NODE: {cmd}"
        );
        assert!(
            cmd.contains("-sname \"%THIS_NODE%\""),
            "launcher.cmd's foreground verb must pass -sname on the erl command line: {cmd}"
        );
    }

    /// The exact bug this guards against: a malformed `RELEASE_NODE`
    /// (verified live to contain e.g. `/`) reached `erl` unvalidated and
    /// crashed the whole node with a raw kernel crash dump ("Invalid node
    /// name!") instead of a clean, actionable error. Both launchers must
    /// reject it up front, before ever invoking `erl`/`erl.exe`.
    #[test]
    fn write_launcher_scripts_validate_release_node_before_invoking_erl() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(
            sh.contains("RELEASE_NODE") && sh.contains("not a valid instance name"),
            "launcher.sh must validate RELEASE_NODE: {sh}"
        );
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(
            cmd.contains("RELEASE_NODE") && cmd.contains("not a valid instance name"),
            "launcher.cmd must validate RELEASE_NODE: {cmd}"
        );
    }

    /// Text-substring assertions (the test above) pass regardless of
    /// whether the validation logic actually *works* — exactly the false
    /// confidence that let a command-injection bug ship in `launcher.cmd`'s
    /// first version of this check (an unquoted `%RELEASE_NODE%` piped
    /// through `findstr`, exploitable via `RELEASE_NODE=x & calc.exe`).
    /// This test actually executes the generated `launcher.sh` with a
    /// malicious `RELEASE_NODE` and asserts it is rejected cleanly —
    /// `#[cfg(unix)]`, like its sibling `write_launcher_scripts_sh_is_executable`
    /// just below: `sh` isn't reliably resolvable the same way on the
    /// Windows CI runner `just test-rust` also runs on. There is no way to
    /// execute `.cmd` from this (POSIX) suite either, which is exactly why
    /// the injection bug lived in the `.cmd`-specific code path unexercised
    /// until manual review.
    #[cfg(unix)]
    #[test]
    fn write_launcher_scripts_sh_rejects_malicious_release_node_at_runtime() {
        let (root, _temp) = write_scripts(true);
        let sh_path = root.join("bin/orders");
        let marker_dir = TempDir::new().unwrap();
        let marker_path = marker_dir.path().join("beamtalk_launcher_test_pwned");

        let output = shell("sh")
            .arg(sh_path.as_std_path())
            .arg("foreground")
            .env(
                "RELEASE_NODE",
                format!("x; touch {}", marker_path.display()),
            )
            .env("RELEASE_COOKIE", "test-cookie")
            .output()
            .expect("failed to execute launcher.sh");

        assert_eq!(
            output.status.code(),
            Some(2),
            "malicious RELEASE_NODE must be rejected with exit code 2: stdout={} stderr={}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            stderr.contains("not a valid instance name"),
            "stderr: {stderr}"
        );
        assert!(
            !marker_path.exists(),
            "shell metacharacters in RELEASE_NODE must never be executed"
        );
    }

    /// BT-5077: `launcher.cmd` must reject a `RELEASE_COOKIE` containing
    /// whitespace, quotes or backslashes, like `launcher.sh` does — otherwise
    /// a cookie with a space is split into two words. Text
    /// inspection only: there is no Windows runner for this test, so the
    /// check itself is exercised only by reading the script.
    #[test]
    fn write_launcher_cmd_rejects_unsafe_cookie_characters() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        for stripped in [
            r#"set "CK_CHECK=!CK_CHECK: =!""#,
            r#"set "CK_CHECK=!CK_CHECK:"=!""#,
            r#"set "CK_CHECK=!CK_CHECK:'=!""#,
            r#"set "CK_CHECK=!CK_CHECK:\=!""#,
        ] {
            assert!(cmd.contains(stripped), "launcher.cmd must strip {stripped}");
        }
        // `export_cookie` writes it with `set /p "=..."`, which writes nothing
        // for a leading `=`: reject that up front with a clear message.
        assert!(
            cmd.contains(r#"if "!RELEASE_COOKIE:~0,1!"=="=" goto :cookie_equals"#),
            "launcher.cmd must reject a leading '='"
        );
        let reject = cmd
            .find("RELEASE_COOKIE must not contain whitespace, quotes or backslashes")
            .expect("launcher.cmd must print a cookie rejection");
        let verb = cmd.find("set \"VERB=%~1\"").unwrap();
        let export = cmd.find("\n:export_cookie").unwrap();
        assert!(
            reject < verb && verb < export,
            "the cookie check must run before any verb dispatches"
        );
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(sh.contains("RELEASE_COOKIE must not contain whitespace, quotes or backslashes"));
    }

    /// BT-5432: both launchers start their nodes without crash dumps.
    #[test]
    fn write_launcher_scripts_disable_the_crash_dump() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(sh.contains("ERL_CRASH_DUMP_SECONDS=0"), "{sh}");
        assert!(cmd.contains("\"ERL_CRASH_DUMP_SECONDS=0\""), "{cmd}");
    }

    /// BT-7460: the `.cmd` records `PATH` with delayed expansion only, as a
    /// `PATH` with `&` or `)` would otherwise be parsed. The `sh` one is run in
    /// `write_launcher_scripts_sh_handles_spaced_root_and_hides_cookie`, and both
    /// in `cli_release.rs`.
    #[test]
    fn write_launcher_cmd_records_the_original_path() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(
            cmd.contains("set \"BEAMTALK_ORIG_PATH=set:!PATH!\""),
            "{cmd}"
        );
        assert!(!cmd.contains("%PATH%"), "{cmd}");
    }

    /// BT-5126 / BT-5185: no verb may put a cookie on the `erl` command line,
    /// in `ERL_AFLAGS` or in an `-args_file` (all of them expand into the
    /// BEAM's argv): not the real one and not a placeholder. The cookie goes
    /// in a private cookie home; text inspection of the scripts here, a real
    /// node's `/proc/<pid>/cmdline` in `tests/cli/cli_release.rs`.
    #[test]
    fn write_launcher_scripts_boot_erl_from_a_private_cookie_home() {
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        for (name, script) in [("launcher.sh", &sh), ("launcher.cmd", &cmd)] {
            assert!(
                !script.contains("-setcookie"),
                "{name} must not put any cookie in argv"
            );
            assert!(
                !script.contains("ERL_AFLAGS="),
                "{name} must not put the cookie in ERL_AFLAGS"
            );
            for needed in [
                cookie_env::COOKIE_HOME_ENV,
                cookie_env::ORIG_PREFIX,
                cookie_env::RESTORE_HOME_EVAL,
                cookie_env::COOKIE_DIR_PREFIX,
            ] {
                assert!(script.contains(needed), "{name} must use {needed}");
            }
            for placeholder in [
                "__COOKIE_HOME_ENV__",
                "__ORIG_PREFIX__",
                "__RESTORE_HOME_EVAL__",
                "__COOKIE_DIR_PREFIX__",
            ] {
                assert!(!script.contains(placeholder), "{name}: {placeholder}");
            }
        }
        assert!(
            cmd.contains("set \"RELEASE_COOKIE=\""),
            "launcher.cmd must clear it"
        );
        assert!(
            sh.contains("unset RELEASE_COOKIE"),
            "launcher.sh must clear it"
        );
    }

    /// BT-5067 / BT-5126 / BT-5185: run each client verb against a fake `erl`
    /// from a release root containing a space. Every `-pa` path survives as
    /// one argument; no cookie is an argument, in `ERL_AFLAGS` or in the
    /// environment (`RELEASE_COOKIE` is cleared, so epmd and every other child
    /// inherits nothing); `erl` boots with `HOME` set to a private (0700)
    /// directory whose `.erlang.cookie` (0400) holds the cookie, and the
    /// original `HOME` is recorded for the node to restore.
    #[cfg(unix)]
    #[test]
    fn write_launcher_scripts_sh_handles_spaced_root_and_hides_cookie() {
        use std::os::unix::fs::PermissionsExt;
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("My App")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        std::fs::create_dir_all(base.join("lib/dep one/ebin").as_std_path()).unwrap();
        let fake = temp.path().join("fakebin");
        std::fs::create_dir_all(&fake).unwrap();
        let erl = fake.join("erl");
        std::fs::write(
            &erl,
            "#!/bin/sh\nfor a; do echo \"ARG[$a]\"; done\necho \"AFLAGS=$ERL_AFLAGS\"\n\
             echo \"RELEASECOOKIE=$RELEASE_COOKIE\"\necho \"HOME=$HOME\"\n\
             echo \"COOKIEHOME=$BEAMTALK_COOKIE_HOME\"\necho \"ORIG=$BEAMTALK_ORIG_HOME\"\n\
             echo \"ORIGPATH=$BEAMTALK_ORIG_PATH\"\n\
             echo \"FILE=$(cat \"$HOME/.erlang.cookie\")\"\n\
             echo \"DIRMODE=$(stat -c %a \"$HOME\" 2>/dev/null || stat -f %Lp \"$HOME\")\"\n\
             echo \"FILEMODE=$(stat -c %a \"$HOME/.erlang.cookie\" 2>/dev/null || stat -f %Lp \"$HOME/.erlang.cookie\")\"\n",
        )
        .unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = format!("{}:{}", fake.display(), std::env::var("PATH").unwrap());
        let tmpdir = temp.path().join("tmp");
        std::fs::create_dir_all(&tmpdir).unwrap();

        for verb in ["ping", "stop"] {
            let out = shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .arg(verb)
                .env("PATH", &path)
                .env("HOME", "/the/real/home")
                .env("TMPDIR", &tmpdir)
                .env("RELEASE_COOKIE", "s3cr3t-cookie")
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&out.stdout);
            assert!(out.status.success(), "{verb}: {stdout}");
            assert!(
                stdout.contains("ARG[-pa]\nARG[") && stdout.contains("My App/lib/dep one/ebin]"),
                "{verb}: -pa path split on space: {stdout}"
            );
            let args: String = stdout
                .lines()
                .filter(|l| l.starts_with("ARG["))
                .collect::<Vec<_>>()
                .join("\n");
            assert!(!args.contains("s3cr3t"), "{verb}: {args}");
            assert!(!args.contains("-setcookie"), "{verb}: {args}");
            assert!(stdout.contains("AFLAGS=\n"), "{verb}: {stdout}");
            assert!(stdout.contains("RELEASECOOKIE=\n"), "{verb}: {stdout}");
            assert!(stdout.contains("FILE=s3cr3t-cookie\n"), "{verb}: {stdout}");
            assert!(
                stdout.contains("ORIG=set:/the/real/home\n"),
                "{verb}: {stdout}"
            );
            assert!(
                stdout.contains(&format!("ORIGPATH=set:{path}\n")),
                "{verb}: {stdout}"
            );
            let home = stdout
                .lines()
                .find_map(|l| l.strip_prefix("HOME="))
                .unwrap()
                .to_string();
            assert!(
                stdout.contains(&format!("COOKIEHOME={home}\n")),
                "{verb}: {stdout}"
            );
            assert!(stdout.contains("DIRMODE=700\n"), "{verb}: {stdout}");
            assert!(stdout.contains("FILEMODE=400\n"), "{verb}: {stdout}");
            // The launcher removes the private home once erl exits, even
            // though this fake erl never ran the node's restore step.
            assert!(
                !std::path::Path::new(&home).exists(),
                "{verb}: private cookie home left behind"
            );
        }
    }

    #[test]
    fn write_launcher_scripts_cmd_uses_crlf_line_endings() {
        let (root, _temp) = write_scripts(true);
        let cmd_bytes = std::fs::read(root.join("bin/orders.cmd").as_std_path()).unwrap();
        let cmd = String::from_utf8(cmd_bytes).unwrap();
        assert!(cmd.contains("\r\n"), "expected CRLF line endings");
        // Every `\n` must be preceded by `\r` — no bare `\n` slipped through.
        assert!(
            !cmd.replace("\r\n", "").contains('\n'),
            "found a bare \\n not preceded by \\r"
        );
    }

    /// BT-5107: `launcher.cmd` rejects a TAB in `RELEASE_COOKIE` like
    /// `launcher.sh` does — the generated script carries a real TAB (never
    /// the placeholder) and strips it in the cookie check. Not executed on
    /// Windows from this suite (no `cmd.exe` here); the text is asserted.
    #[test]
    fn write_launcher_scripts_cmd_checks_tab_in_cookie() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(!cmd.contains("__TAB__"), "placeholder must be substituted");
        assert!(
            cmd.contains("set \"TAB=\t\"\r\n"),
            "TAB variable holds a real TAB"
        );
        assert!(cmd.contains("set \"CK_CHECK=!CK_CHECK:%TAB%=!\""));
        assert!(
            !LAUNCHER_CMD_TEMPLATE.contains('\t'),
            "the template itself must not contain a literal TAB"
        );
    }

    #[cfg(unix)]
    #[test]
    fn write_launcher_scripts_sh_is_executable() {
        use std::os::unix::fs::PermissionsExt;
        let (root, _temp) = write_scripts(true);
        let mode = std::fs::metadata(root.join("bin/orders").as_std_path())
            .unwrap()
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o755);
    }

    #[test]
    fn write_launcher_scripts_boot_check_gated_on_host_erts_only() {
        // ADR 0125 §3.2: the OTP-major boot check only applies when running
        // on a host ERTS, never when the release bundles its own.
        let (root, _temp) = write_scripts(true);
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        assert!(sh.contains("USING_HOST_ERTS"), "{sh}");
        assert!(
            sh.contains("required_otp") || sh.contains("check_otp_window"),
            "{sh}"
        );
    }

    /// BT-5134: a cookie starting with `-`/`+` is rejected, and a symlinked
    /// `bin/<name>` still finds its release root.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_rejects_dash_cookie_and_follows_symlinked_bin() {
        use std::os::unix::fs::PermissionsExt;
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        std::fs::create_dir_all(base.join("lib/dep/ebin").as_std_path()).unwrap();
        let fake = temp.path().join("fakebin");
        std::fs::create_dir_all(&fake).unwrap();
        let erl = fake.join("erl");
        std::fs::write(&erl, "#!/bin/sh\nfor a; do echo \"ARG[$a]\"; done\n").unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = format!("{}:{}", fake.display(), std::env::var("PATH").unwrap());

        for bad in ["-sname", "+x"] {
            let out = shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .arg("ping")
                .env("PATH", &path)
                .env("RELEASE_COOKIE", bad)
                .output()
                .unwrap();
            assert_eq!(out.status.code(), Some(2), "{bad}");
            assert!(String::from_utf8_lossy(&out.stderr).contains("must not start with"));
        }

        let links = temp.path().join("links");
        std::fs::create_dir_all(&links).unwrap();
        let link = links.join("orders");
        std::os::unix::fs::symlink(base.join("bin/orders").as_std_path(), &link).unwrap();
        let out = shell("sh")
            .arg(&link)
            .arg("ping")
            .env("PATH", &path)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(
            out.status.success(),
            "{stdout}{}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(
            stdout.contains("/rel/"),
            "root must resolve through the symlink: {stdout}"
        );
    }

    /// BT-5744: a cookie longer than 255 characters (OTP's atom limit; a
    /// longer one crashes the node at boot and prints the cookie) is refused
    /// before erl runs; 255 is accepted.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_rejects_an_over_long_cookie() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_echo_erl(&temp);
        let run = |cookie: &str| {
            shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .arg("ping")
                .env("PATH", &path)
                .env("TMPDIR", &tmpdir)
                .env("RELEASE_COOKIE", cookie)
                .output()
                .unwrap()
        };
        let out = run(&"a".repeat(256));
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{stderr}");
        assert!(stderr.contains("at most 255 characters"), "{stderr}");
        assert!(!String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"));
        let out = run(&"a".repeat(255));
        assert!(
            out.status.success() && String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    /// BT-5744: `launcher.cmd` makes the same length check, before any verb
    /// dispatches (text inspection; the Windows runtime check is below).
    #[test]
    fn launcher_cmd_rejects_an_over_long_cookie() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        let check = cmd
            .find(r#"if not "!RELEASE_COOKIE:~255,1!"=="" goto :cookie_long"#)
            .expect("launcher.cmd must check the cookie length");
        let verb = cmd.find("set \"VERB=%~1\"").unwrap();
        assert!(check < verb, "the length check must run before any verb");
        assert!(cmd.contains("RELEASE_COOKIE must be at most 255 characters"));
    }

    /// BT-5744: the same, run for real on Windows: `version` needs no erl,
    /// and the cookie checks run before any verb.
    #[test]
    #[cfg(windows)]
    fn launcher_cmd_refuses_an_over_long_cookie_at_runtime() {
        let (root, _temp) = write_scripts(false);
        let run = |cookie: &str| {
            std::process::Command::new("cmd")
                .arg("/c")
                .arg(root.join("bin/orders.cmd").as_std_path())
                .arg("version")
                .env("RELEASE_COOKIE", cookie)
                .output()
                .unwrap()
        };
        let out = run(&"a".repeat(256));
        let stderr = String::from_utf8_lossy(&out.stderr);
        assert_eq!(out.status.code(), Some(2), "{stderr}");
        assert!(stderr.contains("at most 255 characters"), "{stderr}");
        let out = run(&"a".repeat(255));
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    /// A release in `temp/rel` whose `erl` (on the returned `PATH`) prints
    /// `ERL-RAN` and exits 0, and whose `epmd` answers nothing; plus a private
    /// `TMPDIR`. For the launcher.sh cookie tests (BT-5769).
    #[cfg(unix)]
    fn sh_release_with_echo_erl(temp: &TempDir) -> (Utf8PathBuf, String, std::path::PathBuf) {
        use std::os::unix::fs::PermissionsExt;
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let fake = temp.path().join("fakebin");
        std::fs::create_dir_all(&fake).unwrap();
        let erl = fake.join("erl");
        std::fs::write(&erl, "#!/bin/sh\necho ERL-RAN\n").unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        let epmd = fake.join("epmd");
        std::fs::write(&epmd, "#!/bin/sh\nexit 1\n").unwrap();
        std::fs::set_permissions(&epmd, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = format!("{}:{}", fake.display(), std::env::var("PATH").unwrap());
        let tmpdir = temp.path().join("tmp");
        std::fs::create_dir_all(&tmpdir).unwrap();
        (base, path, tmpdir)
    }

    /// A release in `temp/rel` whose `erl` records its pid in
    /// `$FAKE_ERL_PID` and then becomes a long `sleep` (same pid); the
    /// host-ERTS root probe in `export_cookie` answers at once instead. Plus
    /// an `epmd` that answers nothing and a private `TMPDIR`. For the signal
    /// tests (BT-5744, BT-5769).
    #[cfg(unix)]
    fn sh_release_with_sleeping_erl(temp: &TempDir) -> (Utf8PathBuf, String, std::path::PathBuf) {
        sh_release_with_fake_erl(temp, "echo $$ > \"$FAKE_ERL_PID\"\nexec sleep 60\n")
    }

    /// Like [`sh_release_with_sleeping_erl`], but the fake `erl` ignores the
    /// first TERM it gets, as erl does when the TERM reached its forked
    /// child before the child had reset the launcher's traps (bash before
    /// 5.2, macOS's `/bin/sh`: the signal is lost at `exec`, BT-5792).
    #[cfg(unix)]
    fn sh_release_with_erl_missing_first_term(
        temp: &TempDir,
    ) -> (Utf8PathBuf, String, std::path::PathBuf) {
        sh_release_with_fake_erl(
            temp,
            "trap 'trap - TERM' TERM\necho $$ > \"$FAKE_ERL_PID\"\n\
             while :; do sleep 0.1; done\n",
        )
    }

    /// A release in `temp/rel` whose `erl` answers the host-ERTS root probe
    /// in `export_cookie` at once and otherwise runs `body` (a `sh` script
    /// that writes its pid to `$FAKE_ERL_PID`), plus an `epmd` that answers
    /// nothing and a private `TMPDIR`.
    #[cfg(unix)]
    fn sh_release_with_fake_erl(
        temp: &TempDir,
        body: &str,
    ) -> (Utf8PathBuf, String, std::path::PathBuf) {
        use std::os::unix::fs::PermissionsExt;
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let fake = temp.path().join("fakebin");
        std::fs::create_dir_all(&fake).unwrap();
        let erl = fake.join("erl");
        std::fs::write(
            &erl,
            format!("#!/bin/sh\ncase \"$*\" in *erl-root*) exit 0 ;; esac\n{body}"),
        )
        .unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        let epmd = fake.join("epmd");
        std::fs::write(&epmd, "#!/bin/sh\nexit 1\n").unwrap();
        std::fs::set_permissions(&epmd, std::fs::Permissions::from_mode(0o755)).unwrap();
        let path = format!("{}:{}", fake.display(), std::env::var("PATH").unwrap());
        let tmpdir = temp.path().join("tmp");
        std::fs::create_dir_all(&tmpdir).unwrap();
        (base, path, tmpdir)
    }

    /// Running, and not a zombie waiting for its new parent to reap it.
    #[cfg(unix)]
    fn process_alive(pid: &str) -> bool {
        let out = std::process::Command::new("ps")
            .args(["-o", "stat=", "-p", pid])
            .output()
            .unwrap();
        let stat = String::from_utf8_lossy(&out.stdout);
        let stat = stat.trim();
        !stat.is_empty() && !stat.starts_with('Z')
    }

    /// Waits up to `deadline` for `pid` to stop; kills it and panics if not.
    #[cfg(unix)]
    fn assert_stops(pid: &str, deadline: std::time::Instant, what: &str) {
        while process_alive(pid) {
            if std::time::Instant::now() >= deadline {
                let _ = std::process::Command::new("kill")
                    .args(["-KILL", pid])
                    .status();
                panic!("{what}: erl left running");
            }
            // sleep: polling for the forwarded signal to stop erl.
            std::thread::sleep(std::time::Duration::from_millis(20));
        }
    }

    /// BT-5769: every verb applies the same cookie rules. Before the fix the
    /// checks lived in `export_cookie`, which `version` and `eval` never call,
    /// so they ran (exit 0) with any cookie.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_every_verb_applies_the_cookie_rules() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_echo_erl(&temp);
        let long = "a".repeat(256);
        let bad: [(&str, &str); 4] = [
            ("-sname", "must not start with"),
            ("a b", "must not contain whitespace"),
            (&long, "at most 255 characters"),
            ("caf\u{e9}", "only printable ASCII"),
        ];
        let verbs: [&[&str]; 5] = [
            &["version"],
            &["eval", "Foo bar"],
            &["ping"],
            &["stop"],
            &["rpc", "Foo bar"],
        ];
        for verb in verbs {
            for (cookie, message) in bad {
                let out = shell("sh")
                    .arg(base.join("bin/orders").as_std_path())
                    .args(verb)
                    .env("PATH", &path)
                    .env("TMPDIR", &tmpdir)
                    .env("RELEASE_COOKIE", cookie)
                    .output()
                    .unwrap();
                let stderr = String::from_utf8_lossy(&out.stderr);
                assert_eq!(out.status.code(), Some(2), "{verb:?} {cookie:?}: {stderr}");
                assert!(stderr.contains(message), "{verb:?} {cookie:?}: {stderr}");
                assert!(
                    !String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"),
                    "{verb:?} {cookie:?}: erl ran"
                );
            }
        }
    }

    /// BT-5769: OTP accepts only printable ASCII in a cookie (`auth`'s
    /// `check_cookie/2`), so launcher.sh refuses anything else before erl
    /// runs: a UTF-8 letter, a control character or a stray byte that is not
    /// UTF-8, whatever the caller's locale. Every printable ASCII character
    /// the other rules allow still reaches erl.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_rejects_a_non_ascii_cookie() {
        use std::ffi::OsStr;
        use std::os::unix::ffi::OsStrExt;
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_echo_erl(&temp);
        let run = |cookie: &OsStr, locale: &str| {
            shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .arg("ping")
                .env("PATH", &path)
                .env("TMPDIR", &tmpdir)
                .env("LC_ALL", locale)
                .env("RELEASE_COOKIE", cookie)
                .output()
                .unwrap()
        };
        let bad: [&[u8]; 5] = [
            "caf\u{e9}".as_bytes(),
            "\u{131}".as_bytes(),
            "secret\u{2603}".as_bytes(),
            b"ab\x01cd",
            b"ab\xffcd",
        ];
        for locale in ["C", "C.UTF-8", "en_US.UTF-8"] {
            for cookie in bad {
                let out = run(OsStr::from_bytes(cookie), locale);
                let stderr = String::from_utf8_lossy(&out.stderr);
                assert_eq!(
                    out.status.code(),
                    Some(2),
                    "{cookie:?} ({locale}): {stderr}"
                );
                assert!(
                    stderr.contains("RELEASE_COOKIE must contain only printable ASCII characters"),
                    "{cookie:?} ({locale}): {stderr}"
                );
                assert!(!String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"));
            }
        }
        let punctuation = "!#$%&()*+,-./:;<=>?@[]^_`{|}~AZaz09";
        let out = run(OsStr::new(punctuation), "C");
        assert!(
            out.status.success() && String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }

    /// BT-5769: `launcher.cmd` makes the same ASCII check, with the other
    /// cookie checks, before any verb dispatches (text inspection; the Windows
    /// runtime check is below).
    #[test]
    fn launcher_cmd_rejects_a_non_ascii_cookie() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        let check = cmd
            .find("if defined CK_BAD goto :cookie_not_ascii")
            .expect("launcher.cmd must check the cookie is printable ASCII");
        let verb = cmd.find("set \"VERB=%~1\"").unwrap();
        assert!(check < verb, "the ASCII check must run before any verb");
        assert!(cmd.contains("RELEASE_COOKIE must contain only printable ASCII characters"));
    }

    /// BT-5769: the cookie checks copy the cookie into `CK_CHECK`;
    /// `:export_cookie` unsets only `RELEASE_COOKIE`, so the copy (and the
    /// other `CK_*` helpers) must be cleared before any verb runs, or erl and
    /// every process it starts inherits the cookie.
    #[test]
    fn launcher_cmd_clears_its_cookie_copies_before_any_verb() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        let ok = cmd.find("\n:cookie_ok").unwrap();
        let verb = cmd.find("set \"VERB=%~1\"").unwrap();
        let between = &cmd[ok..verb];
        for var in ["CK_CHECK", "CK_ALLOWED", "CK_BAD"] {
            assert!(
                between.contains(&format!("set \"{var}=\"")),
                "{var} must be cleared at :cookie_ok: {between}"
            );
        }
        let last_set = cmd[..verb].rfind("set \"CK_CHECK=!").unwrap();
        assert!(
            last_set < ok,
            "no copy of the cookie may be made after it is cleared"
        );
    }

    /// BT-5769: the same, run for real on Windows (`version` needs no erl).
    /// U+0131 is the case-folding trap: a case-insensitive `!VAR:i=!`
    /// substitution can treat it as `i`, which `==` does not.
    #[test]
    #[cfg(windows)]
    fn launcher_cmd_refuses_a_non_ascii_cookie_at_runtime() {
        let (root, _temp) = write_scripts(false);
        let run = |cookie: &str| {
            std::process::Command::new("cmd")
                .arg("/c")
                .arg(root.join("bin/orders.cmd").as_std_path())
                .arg("version")
                .env("RELEASE_COOKIE", cookie)
                .output()
                .unwrap()
        };
        for cookie in ["caf\u{e9}", "\u{131}", "secret\u{2603}", "ab\u{1}cd"] {
            let out = run(cookie);
            let stderr = String::from_utf8_lossy(&out.stderr);
            assert_eq!(out.status.code(), Some(2), "{cookie:?}: {stderr}");
            assert!(
                stderr.contains("RELEASE_COOKIE must contain only printable ASCII characters"),
                "{cookie:?}: {stderr}"
            );
        }
        // Every printable ASCII character the other rules allow, `!`, `%`
        // and `^` (the ones cmd.exe treats specially) included.
        for cookie in ["!#$%&()*+,-./:;<=>?@[]^_`{|}~AZaz09", "a!b", "a%b%c", "a^b"] {
            let out = run(cookie);
            assert!(
                out.status.success(),
                "{cookie:?}: {}",
                String::from_utf8_lossy(&out.stderr)
            );
        }
    }

    /// BT-5769: a signal that arrives after the `&` has started erl but
    /// before `erl_pid=$!` must still stop erl. The window is a single
    /// command wide, so this hits it deterministically instead of by timing:
    /// `bash` reads `BASH_ENV` first, whose DEBUG trap (inherited by
    /// functions under `set -T`) records `$!` and sends the signal just
    /// before `erl_pid=$!` runs. Before the fix the trap then ran with no
    /// pid, so the launcher died and erl kept running.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_signal_while_erl_starts_still_stops_it() {
        use std::time::{Duration, Instant};
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_sleeping_erl(&temp);
        for (signal, signo) in [("INT", 2), ("TERM", 15), ("HUP", 1)] {
            for cookie in [None, Some("s3cr3t-cookie")] {
                let what = format!("{signal} (cookie {cookie:?})");
                let hook = temp.path().join(format!("hook-{signal}.sh"));
                std::fs::write(
                    &hook,
                    format!(
                        "set -T\ntrap '[ \"$BASH_COMMAND\" != \"erl_pid=\\$!\" ] || \
                         {{ echo $! > \"$HOOK_ERL_PID\"; kill -{signal} $$; }}' DEBUG\n"
                    ),
                )
                .unwrap();
                let hook_pid = temp
                    .path()
                    .join(format!("hook-{signal}-{}.pid", cookie.is_some()));
                let mut cmd = shell("bash");
                cmd.arg(base.join("bin/orders").as_std_path())
                    .arg("rpc")
                    .arg("Foo bar")
                    .env("BASH_ENV", &hook)
                    .env("HOOK_ERL_PID", &hook_pid)
                    .env("PATH", &path)
                    .env("TMPDIR", &tmpdir)
                    .env("FAKE_ERL_PID", temp.path().join("unused.pid"))
                    .env_remove("RELEASE_COOKIE")
                    .stdout(std::process::Stdio::null())
                    .stderr(std::process::Stdio::null());
                if let Some(c) = cookie {
                    cmd.env("RELEASE_COOKIE", c);
                }
                let mut launcher = cmd.spawn().unwrap();
                let deadline = Instant::now() + Duration::from_secs(20);
                let exit = loop {
                    if let Some(exit) = launcher.try_wait().unwrap() {
                        break exit;
                    }
                    if Instant::now() >= deadline {
                        let _ = launcher.kill();
                        panic!("{what}: the hook's signal never ended the launcher");
                    }
                    // sleep: polling for the launcher to exit.
                    std::thread::sleep(Duration::from_millis(20));
                };
                assert_eq!(
                    std::os::unix::process::ExitStatusExt::signal(&exit),
                    Some(signo),
                    "{what}: {exit:?}"
                );
                let erl_pid = std::fs::read_to_string(&hook_pid)
                    .unwrap_or_else(|e| panic!("{what}: the hook never fired: {e}"));
                assert_stops(erl_pid.trim(), deadline, &what);
                let leftover: Vec<_> = std::fs::read_dir(&tmpdir).unwrap().collect();
                assert!(
                    leftover.is_empty(),
                    "{what}: cookie home left behind: {leftover:?}"
                );
            }
        }
    }

    /// BT-5769: a signal just after `export_cookie` makes the private cookie
    /// directory must still remove it. The same `BASH_ENV` DEBUG trap sends
    /// TERM before the first command that runs once the directory exists.
    /// Before the fix the traps were installed two commands after `mktemp`,
    /// so the launcher died of the default action and left the directory.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_signal_right_after_mktemp_removes_the_cookie_home() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_echo_erl(&temp);
        let hook = temp.path().join("hook.sh");
        std::fs::write(
            &hook,
            "set -T\ntrap 'if [ -z \"${hook_fired:-}\" ]; then for f in \"$TMPDIR\"/*; do \
             if [ -e \"$f\" ]; then hook_fired=1; kill -TERM $$; fi; break; done; fi' DEBUG\n",
        )
        .unwrap();
        let out = shell("bash")
            .arg(base.join("bin/orders").as_std_path())
            .arg("ping")
            .env("BASH_ENV", &hook)
            .env("PATH", &path)
            .env("TMPDIR", &tmpdir)
            .env("RELEASE_COOKIE", "s3cr3t-cookie")
            .output()
            .unwrap();
        assert_eq!(
            std::os::unix::process::ExitStatusExt::signal(&out.status),
            Some(15),
            "the hook must stop the launcher: {:?} {}",
            out.status,
            String::from_utf8_lossy(&out.stderr)
        );
        assert!(!String::from_utf8_lossy(&out.stdout).contains("ERL-RAN"));
        let leftover: Vec<_> = std::fs::read_dir(&tmpdir).unwrap().collect();
        assert!(leftover.is_empty(), "cookie home left behind: {leftover:?}");
    }

    /// BT-5744: a client verb forwards Ctrl-C (SIGINT) and TERM to its erl
    /// and then dies of the same signal (so a calling shell stops too), with
    /// or without `RELEASE_COOKIE`.
    /// Before the fix the traps were installed only by `export_cookie`, so
    /// with no cookie the launcher died on the signal and left erl (started
    /// in the background with SIGINT ignored) running.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_client_verbs_forward_signals_to_erl() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_sleeping_erl(&temp);
        assert_client_verbs_forward_signals(
            &temp,
            &base,
            &path,
            &tmpdir,
            "",
            &[("INT", 2), ("TERM", 15)],
        );
    }

    /// BT-5820: the launcher tests must not depend on the test process's
    /// cwd. `#[serial(cwd)]` tests elsewhere in this binary move the process
    /// cwd into a temp directory and delete it, and they run while these
    /// (unserialised) tests spawn `sh`. A `sh` started in a deleted directory
    /// prints `sh: 0: getcwd() failed` (dash), which the signal tests'
    /// no-stderr check caught as a flake. This re-runs every other test in
    /// this module in a child copy of this test binary whose cwd has been
    /// deleted, so the cwd of this process is never touched, and fails if
    /// any of them starts a shell that inherits the cwd.
    #[test]
    #[cfg(unix)]
    fn launcher_tests_ignore_a_deleted_process_cwd() {
        let temp = TempDir::new().unwrap();
        let doomed = temp.path().join("doomed-cwd");
        std::fs::create_dir(&doomed).unwrap();
        // Test paths are relative to the crate root: drop the crate name.
        let module = module_path!().split_once("::").unwrap().1;
        // `sh` enters the directory, removes it and then execs the test
        // binary, which therefore starts with a deleted cwd.
        let out = shell("sh")
            .arg("-c")
            .arg("cd \"$1\" && rmdir \"$1\" && shift && exec \"$@\"")
            .arg("sh")
            .arg(&doomed)
            .arg(std::env::current_exe().unwrap())
            .arg(format!("{module}::"))
            .args(["--skip", "launcher_tests_ignore_a_deleted_process_cwd"])
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        let passed = stdout
            .lines()
            .find_map(|l| l.strip_prefix("test result: ok. "))
            .and_then(|l| l.split_once(" passed"))
            .and_then(|(n, _)| n.parse::<usize>().ok())
            .unwrap_or(0);
        assert!(
            out.status.success() && passed >= 10,
            "the launcher tests failed with a deleted cwd: {:?}\n{stdout}{}",
            out.status,
            String::from_utf8_lossy(&out.stderr)
        );
    }

    /// BT-5792: the launcher keeps sending TERM until erl has gone. A TERM
    /// that reaches erl's forked child before the child has reset the
    /// launcher's traps is lost at `exec` under bash before 5.2 (macOS's
    /// `/bin/sh` and `/bin/bash`), so a signal just after the `&` left erl
    /// running there. The fake erl here ignores its first TERM the same way,
    /// so this fails on every platform if the launcher sends TERM only once.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_signal_stops_an_erl_that_missed_the_first_term() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_erl_missing_first_term(&temp);
        assert_client_verbs_forward_signals(
            &temp,
            &base,
            &path,
            &tmpdir,
            "missed TERM ",
            &[("INT", 2), ("TERM", 15)],
        );
    }

    /// BT-5792: an erl that never stops on TERM gets KILL after about 5 s,
    /// so the launcher still stops it and exits in bounded time instead of
    /// waiting forever. One signal only: each case waits out the 5 s.
    #[test]
    #[cfg(unix)]
    fn launcher_sh_signal_kills_an_erl_that_ignores_term() {
        let temp = TempDir::new().unwrap();
        let (base, path, tmpdir) = sh_release_with_fake_erl(
            &temp,
            "trap '' TERM\necho $$ > \"$FAKE_ERL_PID\"\nexec sleep 60\n",
        );
        assert_client_verbs_forward_signals(
            &temp,
            &base,
            &path,
            &tmpdir,
            "TERM ignored ",
            &[("TERM", 15)],
        );
    }

    /// Starts `bin/orders rpc` under `sh` with and without a cookie, sends
    /// each of `signals` to the launcher once the fake erl is up, and checks that
    /// the launcher dies of that signal, erl stops, no cookie home is left
    /// and nothing is written to stderr. `label` prefixes the failure messages.
    #[cfg(unix)]
    fn assert_client_verbs_forward_signals(
        temp: &TempDir,
        base: &Utf8PathBuf,
        path: &str,
        tmpdir: &std::path::Path,
        label: &str,
        signals: &[(&str, i32)],
    ) {
        use std::time::{Duration, Instant};
        for &(signal, signo) in signals {
            for cookie in [None, Some("s3cr3t-cookie")] {
                let pid_file = temp
                    .path()
                    .join(format!("erl-{signal}-{}.pid", cookie.is_some()));
                let stderr_file = temp
                    .path()
                    .join(format!("stderr-{signal}-{}.txt", cookie.is_some()));
                let mut cmd = shell("sh");
                cmd.arg(base.join("bin/orders").as_std_path())
                    .arg("rpc")
                    .arg("Foo bar")
                    .env("PATH", path)
                    .env("TMPDIR", tmpdir)
                    .env("FAKE_ERL_PID", &pid_file)
                    .env_remove("RELEASE_COOKIE")
                    .stdout(std::process::Stdio::null())
                    .stderr(std::fs::File::create(&stderr_file).unwrap());
                if let Some(c) = cookie {
                    cmd.env("RELEASE_COOKIE", c);
                }
                let mut launcher = cmd.spawn().unwrap();
                let deadline = Instant::now() + Duration::from_secs(20);
                let erl_pid = loop {
                    if let Ok(pid) = std::fs::read_to_string(&pid_file)
                        && !pid.trim().is_empty()
                    {
                        break pid.trim().to_string();
                    }
                    assert!(Instant::now() < deadline, "{label}fake erl never started");
                    // sleep: polling for the fake erl's pid file.
                    std::thread::sleep(Duration::from_millis(20));
                };
                let status = std::process::Command::new("kill")
                    .args([format!("-{signal}"), launcher.id().to_string()])
                    .status()
                    .unwrap();
                assert!(status.success());
                let exit = loop {
                    if let Some(exit) = launcher.try_wait().unwrap() {
                        break exit;
                    }
                    assert!(
                        Instant::now() < deadline,
                        "{label}{signal} (cookie {cookie:?}): launcher did not exit"
                    );
                    // sleep: polling for the launcher to exit.
                    std::thread::sleep(Duration::from_millis(20));
                };
                assert_eq!(
                    std::os::unix::process::ExitStatusExt::signal(&exit),
                    Some(signo),
                    "{label}{signal} (cookie {cookie:?}): {exit:?}"
                );
                assert_stops(
                    &erl_pid,
                    deadline,
                    &format!("{label}{signal} (cookie {cookie:?})"),
                );
                let leftover: Vec<_> = std::fs::read_dir(tmpdir).unwrap().collect();
                assert!(
                    leftover.is_empty(),
                    "{label}cookie home left behind: {leftover:?}"
                );
                // No shell job reports ("Killed", "Terminated", the
                // watchdog's source) from stopping erl.
                let stderr = std::fs::read_to_string(&stderr_file).unwrap();
                assert!(
                    stderr.is_empty(),
                    "{label}{signal} (cookie {cookie:?}): stderr: {stderr}"
                );
            }
        }
    }

    /// A fake `erl` for the TLS opt-in tests: prints each argument and the
    /// `ERL_EPMD_ADDRESS` it was started with, and answers the
    /// `tls_preflight_main` check with `$FAKE_PREFLIGHT` (exit
    /// `$FAKE_PREFLIGHT_RC`).
    #[cfg(unix)]
    fn fake_tls_erl(dir: &std::path::Path) -> String {
        use std::os::unix::fs::PermissionsExt;
        let fake = dir.join("fakebin");
        std::fs::create_dir_all(&fake).unwrap();
        let erl = fake.join("erl");
        std::fs::write(
            &erl,
            "#!/bin/sh\n\
             case \"$*\" in *tls_preflight_main*)\n\
               printf '%s' \"$FAKE_PREFLIGHT\"; echo 'refused: details' >&2; exit \"${FAKE_PREFLIGHT_RC:-0}\" ;;\n\
             esac\n\
             for a; do echo \"ARG[$a]\"; done\necho \"EPMD=$ERL_EPMD_ADDRESS\"\n",
        )
        .unwrap();
        std::fs::set_permissions(&erl, std::fs::Permissions::from_mode(0o755)).unwrap();
        // A fake `epmd` beside it, so no test asks the host's real one
        // (`launcher.sh` probes with `epmd -names`; BT-5264).
        let epmd = fake.join("epmd");
        std::fs::write(
            &epmd,
            "#!/bin/sh\n[ \"$1\" = -names ] || exit 3\nexit \"${FAKE_EPMD_RC:-1}\"\n",
        )
        .unwrap();
        std::fs::set_permissions(&epmd, std::fs::Permissions::from_mode(0o755)).unwrap();
        format!("{}:{}", fake.display(), std::env::var("PATH").unwrap())
    }

    /// BT-5233: with `RELEASE_DISTRIBUTION=tls`, the command lines `launcher.sh`
    /// generates for the node and every client verb carry `-name
    /// <instance>@RELEASE_HOST`, `-proto_dist`, the option file and the
    /// checked interface, never the loopback `-sname`, and epmd follows the
    /// interface. The values come from the Erlang-side check, faked here.
    #[cfg(unix)]
    #[test]
    fn launcher_sh_tls_opt_in_command_lines() {
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        std::fs::create_dir_all(base.join("lib/dep/ebin").as_std_path()).unwrap();
        let path = fake_tls_erl(temp.path());
        let preflight = "tls-proto=inet_tls\ntls-interface={10,0,0,5}\ntls-epmd=10.0.0.5\n\
                         tls-host=node1.example.com\ntls-optfile=/etc/my app/ssl_dist.conf\n";
        let run = |verb: &str| {
            let out = shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .args([verb, "Smoke run"])
                .env("PATH", &path)
                .env("RELEASE_DISTRIBUTION", "tls")
                .env("RELEASE_NODE", "web1")
                .env("FAKE_PREFLIGHT", preflight)
                .env_remove("RELEASE_COOKIE")
                .output()
                .unwrap();
            let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
            assert!(
                out.status.success(),
                "{verb}: {stdout}{}",
                String::from_utf8_lossy(&out.stderr)
            );
            stdout
        };
        for verb in ["foreground", "stop", "ping", "remote_console", "rpc"] {
            let out = run(verb);
            let args: Vec<&str> = out
                .lines()
                .filter_map(|l| l.strip_prefix("ARG[")?.strip_suffix(']'))
                .collect();
            let after = |flag: &str| {
                args.iter()
                    .position(|a| *a == flag)
                    .and_then(|i| args.get(i + 1).copied())
                    .unwrap_or_else(|| panic!("{verb}: no {flag} in {args:?}"))
            };
            assert!(!args.contains(&"-sname"), "{verb}: {args:?}");
            assert_eq!(after("-proto_dist"), "inet_tls", "{verb}");
            assert_eq!(
                after("-ssl_dist_optfile"),
                "/etc/my app/ssl_dist.conf",
                "{verb}"
            );
            assert_eq!(after("inet_dist_use_interface"), "{10,0,0,5}", "{verb}");
            assert!(out.contains("EPMD=10.0.0.5\n"), "{verb}: {out}");
            let name = after("-name");
            if verb == "foreground" {
                assert_eq!(name, "web1@node1.example.com");
                // Ahead of `-args_file`: `-kernel` flags are first-wins.
                let iface = args.iter().position(|a| *a == "{10,0,0,5}").unwrap();
                let args_file = args.iter().position(|a| *a == "-args_file").unwrap();
                assert!(iface < args_file, "{args:?}");
            } else {
                assert!(args.contains(&"-hidden"), "{verb}: {args:?}");
                assert!(
                    name.starts_with("orders_") && name.ends_with("@node1.example.com"),
                    "{verb}: {name}"
                );
            }
            if verb == "remote_console" {
                assert!(
                    args.iter()
                        .any(|a| a.contains("{'web1@node1.example.com', {shell, start, []}}")),
                    "{args:?}"
                );
            } else if verb != "foreground" {
                assert!(args.contains(&"web1@node1.example.com"), "{verb}: {args:?}");
            }
        }
    }

    /// BT-5264: a client verb must not start an epmd while one already
    /// answers on the port (on macOS a second, loopback epmd would shadow a
    /// wildcard TLS node's). `launcher.sh` asks `epmd -names`, faked here
    /// beside the fake `erl`, and passes `-start_epmd false` only on an
    /// answer. Linux cannot show the shadowing itself (it refuses the second
    /// bind), so this checks the argument; the macOS end-to-end test in
    /// `cli_release.rs` shows the effect.
    #[cfg(unix)]
    #[test]
    fn launcher_sh_client_verbs_do_not_start_epmd_when_one_answers() {
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let path = fake_tls_erl(temp.path());
        let run = |verb: &str, epmd_rc: &str| {
            let out = shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .args([verb, "Smoke run"])
                .env("PATH", &path)
                .env("FAKE_EPMD_RC", epmd_rc)
                .env_remove("RELEASE_DISTRIBUTION")
                .env_remove("RELEASE_COOKIE")
                .output()
                .unwrap();
            assert!(out.status.success(), "{verb}: {out:?}");
            String::from_utf8_lossy(&out.stdout).into_owned()
        };
        for verb in ["stop", "ping", "remote_console", "rpc"] {
            let answering = run(verb, "0");
            let args: Vec<&str> = answering
                .lines()
                .filter_map(|l| l.strip_prefix("ARG[")?.strip_suffix(']'))
                .collect();
            let at = args.iter().position(|a| *a == "-start_epmd");
            assert_eq!(
                at.and_then(|i| args.get(i + 1)),
                Some(&"false"),
                "{verb}: an answering epmd must not be started again: {args:?}"
            );
            let silent = run(verb, "1");
            assert!(
                !silent.contains("-start_epmd"),
                "{verb}: with no epmd answering, erl must start one: {silent}"
            );
        }
        // `foreground` is the node itself: it starts epmd for the others.
        assert!(!run("foreground", "0").contains("-start_epmd"));
    }

    /// BT-7008: `foreground` gives the node an empty stdin, with and without
    /// TLS. Under `-noinput` the first read would end its stdout.
    /// `cli_release::release_foreground_actor_program_exit_and_system_halt_test`
    /// runs the first.
    #[test]
    fn foreground_starts_the_node_with_an_empty_stdin() {
        let (root, _temp) = write_scripts(true);
        for (script, start, empty) in [
            (
                "bin/orders",
                "-noshell -boot \"$CONFIG_DIR/start\"",
                "vm.args\" </dev/null",
            ),
            (
                "bin/orders.cmd",
                "-noshell -boot \"%CONFIG_DIR%\\start\"",
                "vm.args\" <nul",
            ),
        ] {
            let text = std::fs::read_to_string(root.join(script).as_std_path()).unwrap();
            assert_eq!(text.matches(start).count(), 2, "{text}");
            assert_eq!(text.matches(empty).count(), 2, "{text}");
        }
    }

    /// BT-5264: `launcher.cmd` makes the same check for the same four verbs.
    /// Text inspection only: there is no Windows runner in this suite.
    #[test]
    fn launcher_cmd_client_verbs_do_not_start_epmd_when_one_answers() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        let sh = std::fs::read_to_string(root.join("bin/orders").as_std_path()).unwrap();
        let sh_verbs = sh.matches("$(client_epmd_args)").count();
        assert_eq!(sh_verbs, 4, "{sh}");
        assert_eq!(
            cmd.matches("call :client_epmd_args").count(),
            sh_verbs,
            "launcher.cmd must guard the same verbs as launcher.sh: {cmd}"
        );
        assert_eq!(
            cmd.matches("\"%ERL%\" -noshell %DIST_ARGS%!EPMD_ARGS! ")
                .count(),
            4,
            "{cmd}"
        );
        assert!(cmd.contains("-start_epmd false"), "{cmd}");
        assert!(cmd.contains("-names"), "{cmd}");
    }

    /// BT-5381: `launcher.cmd` has erl start epmd from outside the release
    /// directory (`-epmd "<program>"`): the host's epmd.exe on PATH unless it
    /// belongs to a beamtalk release, else a per-user copy of the bundled
    /// one. `foreground` and every client verb pass it. Text inspection only;
    /// the Windows leg of
    /// `cli_release::release_output_in_place_after_stop_test` runs it.
    #[test]
    fn launcher_cmd_starts_epmd_outside_the_release_dir() {
        let (root, _temp) = write_scripts(true);
        let cmd = std::fs::read_to_string(root.join("bin/orders.cmd").as_std_path()).unwrap();
        assert!(
            cmd.contains(
                r#"set "EPMD_ARGS= -epmd "\"!EPMD_CMD!\" /d /c start \"\" /d \"!EPMD_CWD!\" /b \"!EPMD_EXE!\" -daemon"""#
            ),
            "{cmd}"
        );
        assert!(
            cmd.contains(r#"if exist "%%~dpE..\..\.beamtalk-release" set "EPMD_EXE=""#),
            "a PATH epmd inside a beamtalk release is refused: {cmd}"
        );
        assert!(
            cmd.contains(r#"set "EPMD_DIR=!EPMD_BASE!\beamtalk\epmd\erts-%ERTS_VSN%""#),
            "{cmd}"
        );
        assert!(cmd.contains(r#"set "EPMD_BASE=%LOCALAPPDATA%""#), "{cmd}");
        // Both the host-ERTS and the bundled branch filter what they find.
        assert_eq!(
            cmd.matches("call :epmd_drop_if_in_release").count(),
            3,
            "{cmd}"
        );
        // The copy goes through a directory this launcher made, and a failed
        // copy is reported rather than silently falling back.
        assert!(
            cmd.contains(r#"mkdir "!EPMD_TRY!" >nul 2>&1 && set "EPMD_TMP_DIR=!EPMD_TRY!""#),
            "{cmd}"
        );
        assert!(
            cmd.contains("warning: could not copy epmd.exe out of the release"),
            "{cmd}"
        );
        // epmd's working directory is its own, never %ROOT%.
        assert!(
            cmd.contains(r#"for %%I in ("!EPMD_EXE!") do set "EPMD_CWD=%%~dpI.""#),
            "{cmd}"
        );
        // Nothing starts an epmd by hand: erl runs the command it is given.
        assert!(!cmd.contains("-daemon <nul"), "{cmd}");
        assert!(cmd.contains(r#"-sname "%THIS_NODE%"!EPMD_ARGS!"#), "{cmd}");
        assert!(
            cmd.contains(r#"-ssl_dist_optfile "!TLS_OPTFILE!"!EPMD_ARGS!"#),
            "{cmd}"
        );
        assert_eq!(cmd.matches("call :epmd_args").count(), 2, "{cmd}");
    }

    /// BT-5233: for interface `0.0.0.0`/`::` the check prints `tls-epmd=all`
    /// and `launcher.sh` leaves `ERL_EPMD_ADDRESS` unset (epmd's own default),
    /// because naming `0.0.0.0` makes a freshly started epmd exit.
    #[cfg(unix)]
    #[test]
    fn launcher_sh_tls_wildcard_interface_leaves_epmd_address_unset() {
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let path = fake_tls_erl(temp.path());
        let preflight = "tls-proto=inet_tls\ntls-interface={0,0,0,0}\ntls-epmd=all\n\
                         tls-host=node1.example.com\ntls-optfile=/etc/ssl_dist.conf\n";
        let out = shell("sh")
            .arg(base.join("bin/orders").as_std_path())
            .arg("ping")
            .env("PATH", &path)
            .env("RELEASE_DISTRIBUTION", "tls")
            .env("ERL_EPMD_ADDRESS", "10.9.9.9")
            .env("FAKE_PREFLIGHT", preflight)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(out.status.success(), "{stdout}");
        assert!(stdout.contains("EPMD=\n"), "{stdout}");
        assert!(stdout.contains("ARG[{0,0,0,0}]"), "{stdout}");
    }

    /// BT-5233: when the Erlang-side check refuses the opt-in, `launcher.sh`
    /// stops with its exit code before starting any node, and passes its
    /// explanation through; an unknown `RELEASE_DISTRIBUTION` is refused up
    /// front; and with no opt-in the check never runs.
    #[cfg(unix)]
    #[test]
    fn launcher_sh_refuses_a_rejected_tls_opt_in() {
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let path = fake_tls_erl(temp.path());
        for verb in ["foreground", "stop", "ping", "remote_console", "rpc"] {
            let out = shell("sh")
                .arg(base.join("bin/orders").as_std_path())
                .args([verb, "Smoke run"])
                .env("PATH", &path)
                .env("RELEASE_DISTRIBUTION", "tls")
                .env("FAKE_PREFLIGHT", "")
                .env("FAKE_PREFLIGHT_RC", "2")
                .output()
                .unwrap();
            assert_eq!(out.status.code(), Some(2), "{verb}");
            assert!(
                !String::from_utf8_lossy(&out.stdout).contains("ARG["),
                "{verb}: no node may start"
            );
            assert!(String::from_utf8_lossy(&out.stderr).contains("refused: details"));
        }

        let out = shell("sh")
            .arg(base.join("bin/orders").as_std_path())
            .arg("ping")
            .env("PATH", &path)
            .env("RELEASE_DISTRIBUTION", "tcp")
            .output()
            .unwrap();
        assert_eq!(out.status.code(), Some(2));
        assert!(String::from_utf8_lossy(&out.stderr).contains("plain TCP off-host is not offered"));
        assert!(!String::from_utf8_lossy(&out.stdout).contains("ARG["));
        // `version` starts no distribution, so it does not care.
        let out = shell("sh")
            .arg(base.join("bin/orders").as_std_path())
            .arg("version")
            .env("PATH", &path)
            .env("RELEASE_DISTRIBUTION", "tcp")
            .output()
            .unwrap();
        assert!(
            out.status.success(),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );

        // No opt-in: loopback, as before, and the check never runs.
        let out = shell("sh")
            .arg(base.join("bin/orders").as_std_path())
            .arg("ping")
            .env("PATH", &path)
            .env_remove("RELEASE_DISTRIBUTION")
            .env("FAKE_PREFLIGHT_RC", "2")
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout);
        assert!(out.status.success(), "{stdout}");
        assert!(stdout.contains("ARG[-sname]"), "{stdout}");
        assert!(stdout.contains("ARG[{127,0,0,1}]"), "{stdout}");
        assert!(stdout.contains("EPMD=127.0.0.1\n"), "{stdout}");
        assert!(!stdout.contains("ARG[-proto_dist]"), "{stdout}");
    }

    /// BT-5187: a symlink cycle in `$0` ends with an error instead of
    /// looping forever. (`sh -c '. script' <name>` sets `$0` to the cycle;
    /// executing the cycle directly fails in the kernel before the script
    /// runs.)
    #[test]
    #[cfg(unix)]
    fn launcher_sh_symlink_resolution_is_bounded() {
        let temp = TempDir::new().unwrap();
        let base = Utf8PathBuf::from_path_buf(temp.path().join("rel")).unwrap();
        write_launcher_scripts(&base, "orders", "1.0.0", "14.0", false).unwrap();
        let a = temp.path().join("a");
        let b = temp.path().join("b");
        std::os::unix::fs::symlink(&b, &a).unwrap();
        std::os::unix::fs::symlink(&a, &b).unwrap();
        let mut child = shell("sh")
            .arg("-c")
            .arg(format!(". '{}'", base.join("bin/orders")))
            .arg(&a)
            .arg("version")
            .stdout(std::process::Stdio::piped())
            .stderr(std::process::Stdio::piped())
            .spawn()
            .unwrap();
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(20);
        while child.try_wait().unwrap().is_none() {
            if std::time::Instant::now() > deadline {
                let _ = child.kill();
                let _ = child.wait();
                panic!("launcher.sh looped on a symlink cycle");
            }
            // sleep: polling a child process with a deadline.
            std::thread::sleep(std::time::Duration::from_millis(50));
        }
        let out = child.wait_with_output().unwrap();
        assert_eq!(out.status.code(), Some(1));
        assert!(
            String::from_utf8_lossy(&out.stderr).contains("too many levels"),
            "{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
}
