// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The epmd / crash-dump / loopback-distribution policy for every `erl` this
//! tooling starts (ADR 0091 Decision 5; BT-3987, BT-5067, BT-5396, BT-5432).
//!
//! Moved here from `beamtalk-workspace` (BT-6055) so the one `erl` builder
//! ([`super::ErlCommand`]) can apply it from `beamtalk-core` and
//! `beamtalk-lsp`, which cannot depend on `beamtalk-workspace`.
//!
//! **DDD Context:** Shared Infrastructure

/// epmd's default TCP port.
pub const DEFAULT_EPMD_PORT: u16 = 4369;

/// Environment variable Erlang tooling uses to point at a non-default epmd port.
pub const EPMD_PORT_ENV_VAR: &str = "ERL_EPMD_PORT";

/// Parse an `ERL_EPMD_PORT` value, falling back to [`DEFAULT_EPMD_PORT`] when
/// it is unset or not a valid non-zero port.
#[must_use]
pub fn parse_epmd_port(value: Option<&str>) -> u16 {
    value
        .and_then(|v| v.trim().parse::<u16>().ok())
        .filter(|p| *p != 0)
        .unwrap_or(DEFAULT_EPMD_PORT)
}

/// Resolve the address epmd should bind/contact: `ERL_EPMD_ADDRESS` if the
/// operator has set one (e.g. a trusted private network's interface), else
/// loopback (`127.0.0.1`) — the default posture for every Beamtalk-spawned
/// BEAM node (ADR 0091 Decision 5), so a node that *starts* epmd (there is
/// only one epmd per machine; whoever gets there first sets its bind
/// address for as long as it keeps running) never exposes the port mapper
/// on `0.0.0.0`. Shared by every `erl` spawn (via
/// [`pin_epmd_loopback`], applied by [`super::ErlCommand`]) and `beamtalk-desktop-broker`'s
/// front spawn (`spawn::build_env`) — both set `ERL_EPMD_ADDRESS` in the
/// child process env from this same resolution, rather than each
/// re-deriving the "does the operator want to override loopback" policy
/// independently.
///
/// An empty or whitespace-only value counts as unset: epmd reads an empty
/// address list as "every interface", so passing it through would produce
/// exactly the wildcard epmd this rule exists to prevent (BT-3987). Never
/// returns `"0.0.0.0"` on its own — an operator who explicitly exports that
/// anyway is making their own informed choice, not something this function
/// should second-guess.
#[must_use]
pub fn resolve_epmd_address() -> String {
    std::env::var(EPMD_ADDRESS_VAR)
        .ok()
        .filter(|v| !v.trim().is_empty())
        .unwrap_or_else(|| DEFAULT_EPMD_ADDRESS.to_string())
}

/// The environment variable `erl`/`epmd` read for epmd's bind address.
pub const EPMD_ADDRESS_VAR: &str = "ERL_EPMD_ADDRESS";

/// Erlang variable that bounds how long the VM may take to write
/// `erl_crash.dump`; `0` means no dump is written (BT-5432).
pub const CRASH_DUMP_SECONDS_VAR: &str = "ERL_CRASH_DUMP_SECONDS";

/// Run the node without writing `erl_crash.dump`. A dump lands in the node's
/// working directory (the project) with the default file mode and holds the
/// node's heap contents, so nodes this tooling starts do not write one.
/// Applied by [`pin_epmd_loopback`], so every node spawn gets it.
pub fn disable_crash_dump(cmd: &mut std::process::Command) {
    cmd.env(CRASH_DUMP_SECONDS_VAR, "0");
}

/// Loopback: the address epmd binds when the operator hasn't chosen one.
pub const DEFAULT_EPMD_ADDRESS: &str = "127.0.0.1";

/// Apply the [`resolve_epmd_address`] rule to an `erl` command (BT-3987).
///
/// A distributed node (`-sname`/`-name`, which can also arrive via
/// `ERL_FLAGS`/`ERL_AFLAGS`/`ERL_ZFLAGS` or an `-args_file`) runs
/// `epmd -daemon` if none is running, and that daemon binds every interface
/// unless `ERL_EPMD_ADDRESS` is set, keeping that posture until killed. A
/// node that never starts distribution ignores the variable, so
/// [`super::ErlCommand`] pins it on **every** `erl` it builds rather than
/// trying to tell named spawns from unnamed ones; the `bare-erl-command`
/// banned pattern fails on a spawn that skips the builder. Call it *after* any
/// `cmd.env_clear()`, which would otherwise wipe the pin.
///
/// The value the child sees is decided in this order:
///
/// 1. The command already sets a non-empty `ERL_EPMD_ADDRESS` (`cmd.env(..)`):
///    left untouched, that caller's value wins.
/// 2. The command sets it empty, or removes it (`cmd.env_remove(..)`): the
///    caller has said "no operator value here", so loopback.
/// 3. Otherwise [`resolve_epmd_address`]: the operator's `ERL_EPMD_ADDRESS`
///    from this process's environment, else loopback. This also holds after
///    `cmd.env_clear()`, so an env-allowlisted spawn still passes an
///    operator-set value through.
///
/// It also carries the operator's `ERL_EPMD_PORT` (BT-5396): the epmd a
/// node registers with is chosen by that port, and every client in this
/// process (`epmd::epmd_port`, the deregistration wait, `epmd -names`)
/// already reads it. An env-allowlisted spawn that dropped it registered
/// the node with the default epmd on 4369, so two users or CI jobs that
/// isolate themselves with `ERL_EPMD_PORT` still collided on the node
/// name. A value the command already sets (or removes) wins.
pub fn pin_epmd_loopback(cmd: &mut std::process::Command) {
    // Every spawn that pins epmd also runs without crash dumps (BT-5432).
    disable_crash_dump(cmd);
    let explicit = cmd
        .get_envs()
        .find(|(k, _)| *k == std::ffi::OsStr::new(EPMD_ADDRESS_VAR))
        .map(|(_, v)| v.is_some_and(|v| !v.to_string_lossy().trim().is_empty()));
    match explicit {
        Some(true) => {}
        Some(false) => {
            cmd.env(EPMD_ADDRESS_VAR, DEFAULT_EPMD_ADDRESS);
        }
        None => {
            cmd.env(EPMD_ADDRESS_VAR, resolve_epmd_address());
        }
    }
    forward_epmd_port(cmd);
}

/// Pass this process's `ERL_EPMD_PORT` to `cmd` unless `cmd` already sets
/// or removes it.
///
/// Only a value `beamtalk_workspace::epmd::epmd_port` accepts is forwarded, normalised (so
/// `" 4370"` becomes `4370`); an empty or invalid one is dropped. Either
/// way the node then talks to the same epmd as this process's own queries,
/// which fall back to the default port for a value they cannot parse.
fn forward_epmd_port(cmd: &mut std::process::Command) {
    let port_var = std::ffi::OsStr::new(EPMD_PORT_ENV_VAR);
    if cmd.get_envs().any(|(k, _)| k == port_var) {
        return;
    }
    let Ok(raw) = std::env::var(port_var) else {
        return;
    };
    let port = parse_epmd_port(Some(&raw));
    if raw.trim().parse::<u16>().is_ok_and(|p| p == port) {
        cmd.env(port_var, port.to_string());
    }
}

/// The environment variables `erlexec` expands into the emulator's argv
/// (`ERL_FLAGS`, `ERL_AFLAGS`, `ERL_ZFLAGS`): read for `-proto_dist` by
/// [`loopback_dist_args`], and kept from a `beamtalk run .` service node,
/// whose cookie and name the CLI sets (BT-5389).
pub const ERL_ARGV_ENV_VARS: [&str; 3] = ["ERL_FLAGS", "ERL_AFLAGS", "ERL_ZFLAGS"];

/// `erl` flags that bind this node's Erlang distribution listener to
/// loopback (BT-5067; ADR 0125 / ADR 0126 state loopback as the posture).
///
/// See also [`ERL_ARGV_ENV_VARS`].
///
/// [`pin_epmd_loopback`] only governs epmd; without this the node's own
/// distribution port listens on every interface, protected by the cookie
/// alone. Mirrors the release `vm.args` line. Returns no flags only when the
/// operator's `ERL_EPMD_ADDRESS` names a non-loopback address
/// ([`loopback_dist_for`]): pinning the listener to loopback would silently
/// defeat that private-network choice.
///
/// The pinned address is IPv4 loopback, or IPv6 loopback when the node's
/// distribution runs over IPv6 (`-proto_dist inet6_tcp`/`inet6_tls` in
/// `ERL_FLAGS`, `ERL_AFLAGS` or `ERL_ZFLAGS`), since an IPv4 interface cannot
/// bind an IPv6 listener.
#[must_use]
pub fn loopback_dist_args() -> Vec<&'static str> {
    if loopback_dist_for(std::env::var(EPMD_ADDRESS_VAR).ok().as_deref()) {
        let flags: Vec<String> = ERL_ARGV_ENV_VARS
            .iter()
            .filter_map(|var| std::env::var(var).ok())
            .collect();
        let protos: Vec<&str> = flags
            .iter()
            .flat_map(|f| {
                let words: Vec<&str> = f.split_whitespace().collect();
                words
                    .windows(2)
                    .filter(|w| w[0] == "-proto_dist")
                    .map(|w| w[1])
                    .collect::<Vec<_>>()
            })
            .collect();
        vec![
            "-kernel",
            "inet_dist_use_interface",
            loopback_interface_for(&protos),
        ]
    } else {
        Vec::new()
    }
}

/// The `inet_dist_use_interface` tuple for a pinned listener, given the node's
/// `-proto_dist` values: IPv6 loopback for an IPv6 distribution (`inet6_*`),
/// else IPv4 loopback. Pinned to the `interface_cases` of
/// `tests/conformance/loopback_dist_conformance.json`, which the Elixir
/// front's `BtAttach.Workspace.loopback_interface/1` reads too.
#[must_use]
pub fn loopback_interface_for(proto_dist: &[&str]) -> &'static str {
    if proto_dist.iter().any(|p| p.starts_with("inet6_")) {
        "{0,0,0,0,0,0,0,1}"
    } else {
        "{127,0,0,1}"
    }
}

/// Whether the distribution listener stays pinned to loopback, given the
/// operator's `ERL_EPMD_ADDRESS` (BT-5127, BT-5185).
///
/// The value is epmd's comma-separated address list. Each entry is trimmed
/// and blank entries are skipped. The pin is dropped only when some entry
/// parses as an IP address that is not loopback (strictly: an IPv6 `%zone`
/// suffix is ignored and an IPv4-mapped address counts as its IPv4 address);
/// unset, blank, loopback
/// (`127.0.0.0/8`, `::1`, `localhost`) and unparseable values all pin, so a
/// typo fails closed rather than opening every interface. Pinned to
/// `tests/conformance/loopback_dist_conformance.json`, which the Elixir front's
/// `BtAttach.Workspace.loopback_dist?/1` and the release launcher's Erlang
/// `beamtalk_dist_address:loopback_dist/1` (BT-5233) read too.
#[must_use]
pub fn loopback_dist_for(epmd_address: Option<&str>) -> bool {
    !epmd_address.unwrap_or("").split(',').any(|entry| {
        let entry = entry.trim();
        let address = entry
            .split_once('%')
            .map_or(entry, |(address, _zone)| address);
        address
            .parse::<std::net::IpAddr>()
            .is_ok_and(|ip| !ip.to_canonical().is_loopback())
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::fs;

    #[test]
    fn loopback_interface_matches_the_shared_conformance_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/loopback_dist_conformance.json");
        let fixture: serde_json::Value =
            serde_json::from_str(&fs::read_to_string(path).unwrap()).unwrap();
        let cases = fixture["interface_cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        for case in cases {
            let protos: Vec<&str> = case["proto_dist"]
                .as_array()
                .unwrap()
                .iter()
                .map(|p| p.as_str().unwrap())
                .collect();
            let expected = match case["interface"].as_str().unwrap() {
                "ipv6" => "{0,0,0,0,0,0,0,1}",
                _ => "{127,0,0,1}",
            };
            assert_eq!(
                loopback_interface_for(&protos),
                expected,
                "{}",
                case["name"]
            );
        }
    }

    /// BT-5185: an IPv6 distribution is pinned to IPv6 loopback; an IPv4
    /// interface could not bind its listener.
    #[test]
    fn loopback_dist_args_pin_ipv6_distribution_to_ipv6_loopback() {
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe {
            std::env::set_var(EPMD_ADDRESS_VAR, "::1");
            std::env::set_var("ERL_AFLAGS", "-proto_dist inet6_tcp");
        }
        let ipv6 = loopback_dist_args();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var("ERL_AFLAGS") };
        let ipv4 = loopback_dist_args();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var(EPMD_ADDRESS_VAR) };
        assert_eq!(ipv6.last(), Some(&"{0,0,0,0,0,0,0,1}"));
        assert_eq!(ipv4.last(), Some(&"{127,0,0,1}"));
    }

    /// BT-5185: the loopback decision is the shared fixture's table, read
    /// through the environment exactly as a spawn reads it. Shared with the
    /// Elixir front (`BtAttach.Workspace.loopback_dist?/1`).
    #[test]
    fn loopback_dist_args_match_the_shared_conformance_fixture() {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/loopback_dist_conformance.json");
        let raw = fs::read_to_string(path).unwrap();
        let fixture: serde_json::Value = serde_json::from_str(&raw).unwrap();
        let cases = fixture["cases"].as_array().unwrap();
        assert!(!cases.is_empty());
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        let mut wrong = Vec::new();
        for case in cases {
            let name = case["name"].as_str().unwrap();
            let pin = case["pin"].as_bool().unwrap();
            // SAFETY: guarded by EPMD_ENV_LOCK above.
            unsafe {
                match case["value"].as_str() {
                    Some(v) => std::env::set_var(EPMD_ADDRESS_VAR, v),
                    None => std::env::remove_var(EPMD_ADDRESS_VAR),
                }
            }
            if loopback_dist_args().is_empty() == pin {
                wrong.push(name.to_string());
            }
        }
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var(EPMD_ADDRESS_VAR) };
        assert!(wrong.is_empty(), "wrong decision for: {wrong:?}");
    }

    // Guards every test below that reads/mutates `ERL_EPMD_ADDRESS` — Rust
    // runs tests in this binary concurrently by default, and
    // `std::env::set_var`/`remove_var` racing a concurrent `env::var` read
    // in another thread is a real hazard, not a theoretical one (mirrors
    // `beamtalk-desktop-broker::test_support::ENV_LOCK`'s same discipline).
    static EPMD_ENV_LOCK: std::sync::Mutex<()> = std::sync::Mutex::new(());

    #[test]
    fn resolve_epmd_address_defaults_to_loopback() {
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var("ERL_EPMD_ADDRESS") };
        assert_eq!(resolve_epmd_address(), "127.0.0.1");
    }

    #[test]
    fn resolve_epmd_address_respects_an_operator_override() {
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var("ERL_EPMD_ADDRESS", "10.0.0.5") };
        let result = resolve_epmd_address();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var("ERL_EPMD_ADDRESS") };
        assert_eq!(result, "10.0.0.5");
    }

    /// The `ERL_EPMD_ADDRESS` value `cmd` will hand its child, if it sets one.
    fn epmd_env(cmd: &std::process::Command) -> Option<String> {
        cmd.get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(EPMD_ADDRESS_VAR))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned())
    }

    #[test]
    fn pin_epmd_loopback_also_disables_the_crash_dump() {
        // BT-5432: an env-cleared spawn still gets the crash-dump switch.
        let mut cmd = std::process::Command::new("erl");
        cmd.env_clear();
        pin_epmd_loopback(&mut cmd);
        let v = cmd
            .get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(CRASH_DUMP_SECONDS_VAR))
            .and_then(|(_, v)| v);
        assert_eq!(v, Some(std::ffi::OsStr::new("0")));
    }

    #[test]
    fn pin_epmd_loopback_defaults_to_loopback_when_unset() {
        // Remove the variable in the *command's* env, not this process's, so
        // the default path runs even on a host whose shell exports
        // ERL_EPMD_ADDRESS globally.
        let mut cmd = std::process::Command::new("erl");
        cmd.env_remove(EPMD_ADDRESS_VAR);
        pin_epmd_loopback(&mut cmd);
        assert_eq!(epmd_env(&cmd).as_deref(), Some("127.0.0.1"));
    }

    #[test]
    fn pin_epmd_loopback_passes_through_an_operator_set_value() {
        let mut cmd = std::process::Command::new("erl");
        cmd.env(EPMD_ADDRESS_VAR, "10.0.0.5");
        pin_epmd_loopback(&mut cmd);
        assert_eq!(epmd_env(&cmd).as_deref(), Some("10.0.0.5"));
    }

    #[test]
    fn pin_epmd_loopback_treats_an_empty_command_value_as_unset() {
        let mut cmd = std::process::Command::new("erl");
        cmd.env(EPMD_ADDRESS_VAR, " ");
        pin_epmd_loopback(&mut cmd);
        assert_eq!(epmd_env(&cmd).as_deref(), Some("127.0.0.1"));
    }

    #[test]
    fn pin_epmd_loopback_passes_the_operator_value_through_env_clear() {
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var(EPMD_ADDRESS_VAR, "10.0.0.5") };
        let mut operator_set = std::process::Command::new("erl");
        operator_set.env_clear();
        pin_epmd_loopback(&mut operator_set);
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var(EPMD_ADDRESS_VAR) };
        let mut unset = std::process::Command::new("erl");
        unset.env_clear();
        pin_epmd_loopback(&mut unset);
        assert_eq!(epmd_env(&operator_set).as_deref(), Some("10.0.0.5"));
        assert_eq!(epmd_env(&unset).as_deref(), Some("127.0.0.1"));
    }

    /// The `ERL_EPMD_PORT` value `cmd` will hand its child, if it sets one.
    fn epmd_port_env(cmd: &std::process::Command) -> Option<String> {
        cmd.get_envs()
            .find(|(k, _)| *k == std::ffi::OsStr::new(EPMD_PORT_ENV_VAR))
            .and_then(|(_, v)| v)
            .map(|v| v.to_string_lossy().into_owned())
    }

    #[test]
    fn bt5396_pin_epmd_loopback_forwards_erl_epmd_port_through_env_clear() {
        // BT-5396: a detached workspace node is spawned with `env_clear()`
        // and an allowlist; without this it registered with the default
        // epmd even when the operator pointed everything at another port.
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var(EPMD_PORT_ENV_VAR, "24455") };
        let mut forwarded = std::process::Command::new("erl");
        forwarded.env_clear();
        pin_epmd_loopback(&mut forwarded);
        let mut caller_wins = std::process::Command::new("erl");
        caller_wins.env_clear().env(EPMD_PORT_ENV_VAR, "5555");
        pin_epmd_loopback(&mut caller_wins);
        // Normalised the way the CLI's own epmd queries read it; a value
        // they reject (and so fall back to 4369 for) is not forwarded.
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var(EPMD_PORT_ENV_VAR, " 4370 ") };
        let mut trimmed = std::process::Command::new("erl");
        trimmed.env_clear();
        pin_epmd_loopback(&mut trimmed);
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var(EPMD_PORT_ENV_VAR, "abc") };
        let mut invalid = std::process::Command::new("erl");
        invalid.env_clear();
        pin_epmd_loopback(&mut invalid);
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var(EPMD_PORT_ENV_VAR) };
        let mut unset = std::process::Command::new("erl");
        unset.env_clear();
        pin_epmd_loopback(&mut unset);
        assert_eq!(epmd_port_env(&forwarded).as_deref(), Some("24455"));
        assert_eq!(epmd_port_env(&caller_wins).as_deref(), Some("5555"));
        assert_eq!(epmd_port_env(&trimmed).as_deref(), Some("4370"));
        assert_eq!(epmd_port_env(&invalid), None);
        assert_eq!(epmd_port_env(&unset), None);
    }

    #[test]
    fn resolve_epmd_address_treats_an_empty_value_as_unset() {
        let _guard = EPMD_ENV_LOCK.lock().unwrap();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::set_var(EPMD_ADDRESS_VAR, "") };
        let result = resolve_epmd_address();
        // SAFETY: guarded by EPMD_ENV_LOCK above.
        unsafe { std::env::remove_var(EPMD_ADDRESS_VAR) };
        assert_eq!(result, "127.0.0.1");
    }
}
