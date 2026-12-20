// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `ssh://` addresses and the one builder for the `ssh` command line that
//! reaches a remote workspace (ADR 0165, Decision §1-§3).
//!
//! **DDD Context:** Shared Infrastructure
//!
//! Everything that turns an address into an `ssh` argument vector lives here,
//! so the security-sensitive parts are written and tested once:
//!
//! - [`SshAddress::parse`]: `ssh://[user@]host[:port]/<path>`, refusing a user
//!   or host that `ssh` could read as an option or that `ProxyCommand`'s `%h`
//!   could carry into a shell.
//! - [`authority_is_option_like`]: the check that a user or host does not
//!   begin with `-` (or `%2d`). Shared with git dependency URLs
//!   (`beamtalk-package`'s `git_url.rs`, BT-5425, CVE-2017-1000117).
//! - [`ssh_argv`]: the local `ssh` program ([`SSH_COMMAND_VAR`] split into
//!   words without a shell, else `ssh`), the mode's options, `--`, the
//!   destination, and one remote command string in which every argument is
//!   single-quoted for a POSIX shell.
//! - [`RemoteProgram`]: the remote `beamtalk` (`--remote-command`,
//!   [`REMOTE_COMMAND_VAR`], else the default name), with a leading `~/`
//!   sent as `"$HOME"/`.
//! - [`exit_status_hint`]: the hint after ssh exits 127 or 255. It keys on
//!   the status alone: the 127 message differs by remote shell, and a remote
//!   255 cannot be told apart from ssh's own failure (ADR 0165 phase 0
//!   evidence, §5).
//!
//! Nothing here touches the network or spawns a process. The rules are pinned
//! by `tests/conformance/ssh_address_conformance.json`.

use beamtalk_env::Env;
use std::ffi::OsString;
use std::fmt;

/// Environment variable that replaces the local `ssh` program. Split into
/// words with POSIX-style quoting and no shell, so it behaves the same on
/// every OS (git hands `GIT_SSH_COMMAND` to `sh`; Beamtalk does not).
pub const SSH_COMMAND_VAR: &str = "BEAMTALK_SSH_COMMAND";

/// Environment variable naming the remote `beamtalk` program, like
/// `--remote-command`. The flag wins over it.
pub const REMOTE_COMMAND_VAR: &str = "BEAMTALK_REMOTE_COMMAND";

/// `ServerAliveInterval` for every mode: the local side notices a dead link
/// in under a minute (ADR 0165 §2; about 57 s in the phase 0 evidence).
const SERVER_ALIVE_INTERVAL: &str = "ServerAliveInterval=15";

/// The `[userinfo@]host[:port]` part of a URL after its `scheme://`: up to the
/// first `/`, `?` or `#`.
#[must_use]
pub fn authority_of(rest: &str) -> &str {
    &rest[..rest.find(['/', '?', '#']).unwrap_or(rest.len())]
}

/// Whether one user or host part begins with '-', so that `ssh` would read it
/// as an option. A leading `[` (a bracketed IPv6 host) is skipped, and an
/// encoded `%2d` counts as a '-': git percent-decodes a `scheme://` URL before
/// taking its host.
#[must_use]
pub fn is_option_like(part: &str) -> bool {
    let part = part.trim_start_matches('[');
    part.starts_with('-') || part.get(..3).is_some_and(|p| p.eq_ignore_ascii_case("%2d"))
}

/// Whether the user or host of an authority (`[user@]host[:port]`, or a
/// bracketed `[host]`) is option-like (see [`is_option_like`]).
///
/// The one check for every place an address reaches `ssh`: `ssh://` workspace
/// addresses here and git dependency URLs (BT-5425).
#[must_use]
pub fn authority_is_option_like(authority: &str) -> bool {
    match authority.rsplit_once('@') {
        Some((user, host)) => is_option_like(user) || is_option_like(host),
        None => is_option_like(authority),
    }
}

/// Why an address, a remote program or [`SSH_COMMAND_VAR`] was refused.
///
/// [`SshError::code`] is the stable name the conformance fixture uses.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SshError {
    /// The address does not start with `ssh://`.
    NotSsh,
    /// The address contains a control character (a newline, a tab, NUL…).
    ControlCharacter,
    /// The user or host contains whitespace.
    Whitespace,
    /// The user begins with `-` or `%2d`.
    OptionLikeUser,
    /// The host begins with `-` or `%2d`.
    OptionLikeHost,
    /// The address has no host.
    EmptyHost,
    /// The host has a character outside a DNS name or an IPv6 literal.
    InvalidHost,
    /// The user is empty or has a character outside `[A-Za-z0-9._-]`.
    InvalidUser,
    /// The port is not a number from 1 to 65535.
    InvalidPort,
    /// The path starts with `~user`; only `~` and `~/` are accepted.
    TildeUserPath,
    /// The remote program is empty.
    EmptyRemoteProgram,
    /// The remote program starts with `~user`; only `~/` is expanded.
    TildeUserRemoteProgram,
    /// A remote argument contains NUL, which no command line can carry.
    NulInArgument,
    /// [`SSH_COMMAND_VAR`] has an unterminated quote.
    SshCommandUnterminatedQuote,
    /// [`SSH_COMMAND_VAR`] is not valid Unicode.
    SshCommandNotUnicode,
}

impl SshError {
    /// The stable name of this error, as `tests/conformance/ssh_address_conformance.json`
    /// writes it.
    #[must_use]
    pub fn code(&self) -> &'static str {
        match self {
            Self::NotSsh => "not_ssh",
            Self::ControlCharacter => "control_character",
            Self::Whitespace => "whitespace",
            Self::OptionLikeUser => "option_like_user",
            Self::OptionLikeHost => "option_like_host",
            Self::EmptyHost => "empty_host",
            Self::InvalidHost => "invalid_host",
            Self::InvalidUser => "invalid_user",
            Self::InvalidPort => "invalid_port",
            Self::TildeUserPath => "tilde_user_path",
            Self::EmptyRemoteProgram => "empty_remote_program",
            Self::TildeUserRemoteProgram => "tilde_user_remote_program",
            Self::NulInArgument => "nul_in_argument",
            Self::SshCommandUnterminatedQuote => "ssh_command_unterminated_quote",
            Self::SshCommandNotUnicode => "ssh_command_not_unicode",
        }
    }
}

impl fmt::Display for SshError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let address = "not a valid ssh address";
        match self {
            Self::NotSsh => write!(f, "{address}: it must start with ssh://"),
            Self::ControlCharacter => write!(f, "{address}: it contains a control character"),
            Self::Whitespace => {
                write!(f, "{address}: the user and host may not contain whitespace")
            }
            Self::OptionLikeUser => write!(f, "{address}: user may not start with '-'"),
            Self::OptionLikeHost => write!(f, "{address}: host may not start with '-'"),
            Self::EmptyHost => write!(f, "{address}: it has no host"),
            Self::InvalidHost => write!(
                f,
                "{address}: a host is a name of letters, digits, '.', '-' and '_', \
                 or an IPv6 address in brackets"
            ),
            Self::InvalidUser => {
                write!(f, "{address}: a user is letters, digits, '.', '-' and '_'")
            }
            Self::InvalidPort => write!(f, "{address}: the port must be a number from 1 to 65535"),
            Self::TildeUserPath => write!(
                f,
                "{address}: a path may start with '~/' but not '~user'; \
                 write the path from the home directory or as an absolute //path"
            ),
            Self::EmptyRemoteProgram => write!(f, "the remote command is empty"),
            Self::TildeUserRemoteProgram => write!(
                f,
                "the remote command may start with '~/' but not '~user'; give an absolute path"
            ),
            Self::NulInArgument => write!(f, "a remote argument contains a NUL character"),
            Self::SshCommandUnterminatedQuote => {
                write!(f, "{SSH_COMMAND_VAR} has an unterminated quote")
            }
            Self::SshCommandNotUnicode => write!(f, "{SSH_COMMAND_VAR} is not valid Unicode"),
        }
    }
}

impl std::error::Error for SshError {}

/// A parsed `ssh://[user@]host[:port]/<path>` address.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SshAddress {
    user: Option<String>,
    host: String,
    port: Option<u16>,
    path: Option<String>,
}

impl SshAddress {
    /// Parse an `ssh://` address.
    ///
    /// `<path>` follows Mercurial's rule: `ssh://h/src/x` and `ssh://h/~/src/x`
    /// are `src/x` under the remote home directory, `ssh://h//srv/x` is the
    /// absolute `/srv/x`, and an empty path (or `~`) is the home directory
    /// itself. The path is taken literally (no percent-decoding).
    ///
    /// # Errors
    ///
    /// An [`SshError`] when the address is not `ssh://`, has a control
    /// character, or has a user or host that `ssh` could read as an option or
    /// that is not a plain name.
    pub fn parse(address: &str) -> Result<Self, SshError> {
        let rest = address
            .get(..6)
            .filter(|scheme| scheme.eq_ignore_ascii_case("ssh://"))
            .map(|_| &address[6..])
            .ok_or(SshError::NotSsh)?;
        if address.chars().any(char::is_control) {
            return Err(SshError::ControlCharacter);
        }
        let (authority, path) = match rest.find('/') {
            Some(slash) => (&rest[..slash], &rest[slash + 1..]),
            None => (rest, ""),
        };
        if authority_is_option_like(authority) {
            let user_is = authority
                .rsplit_once('@')
                .is_some_and(|(user, _)| is_option_like(user));
            return Err(if user_is {
                SshError::OptionLikeUser
            } else {
                SshError::OptionLikeHost
            });
        }
        if authority.chars().any(char::is_whitespace) {
            return Err(SshError::Whitespace);
        }
        let (user, host_port) = match authority.rsplit_once('@') {
            Some((user, host_port)) => (Some(user), host_port),
            None => (None, authority),
        };
        if let Some(user) = user {
            let user_char = |c: char| c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '-');
            if user.is_empty() || !user.chars().all(user_char) {
                return Err(SshError::InvalidUser);
            }
        }
        let (host, port) = split_host_port(host_port)?;
        Ok(Self {
            user: user.map(str::to_string),
            host: host.to_string(),
            port,
            path: remote_path(path)?,
        })
    }

    /// The user, if the address names one.
    #[must_use]
    pub fn user(&self) -> Option<&str> {
        self.user.as_deref()
    }

    /// The host, without the brackets of an IPv6 literal.
    #[must_use]
    pub fn host(&self) -> &str {
        &self.host
    }

    /// The port, if the address names one.
    #[must_use]
    pub fn port(&self) -> Option<u16> {
        self.port
    }

    /// The remote path: relative to the home directory, or absolute when it
    /// starts with `/`. `None` is the home directory itself.
    #[must_use]
    pub fn path(&self) -> Option<&str> {
        self.path.as_deref()
    }

    /// The `[user@]host` destination `ssh` is given after `--`.
    #[must_use]
    pub fn destination(&self) -> String {
        match &self.user {
            Some(user) => format!("{user}@{}", self.host),
            None => self.host.clone(),
        }
    }

    /// The plain `ssh` command a person runs to check this host by hand,
    /// for hints: `ssh [-p PORT] [user@]host`.
    #[must_use]
    pub fn manual_ssh_command(&self) -> String {
        match self.port {
            Some(port) => format!("ssh -p {port} {}", self.destination()),
            None => format!("ssh {}", self.destination()),
        }
    }
}

/// Split `host[:port]` or `[ipv6][:port]`, checking the host's characters
/// and the port's range.
fn split_host_port(host_port: &str) -> Result<(&str, Option<u16>), SshError> {
    if let Some(bracketed) = host_port.strip_prefix('[') {
        let (host, after) = bracketed.split_once(']').ok_or(SshError::InvalidHost)?;
        let ipv6_char = |c: char| c.is_ascii_hexdigit() || matches!(c, ':' | '.');
        if !host.contains(':') || !host.chars().all(ipv6_char) {
            return Err(SshError::InvalidHost);
        }
        let port = match after {
            "" => None,
            _ => Some(parse_port(
                after.strip_prefix(':').ok_or(SshError::InvalidHost)?,
            )?),
        };
        return Ok((host, port));
    }
    let (host, port) = match host_port.split_once(':') {
        Some((host, port)) => (host, Some(port)),
        None => (host_port, None),
    };
    if host.is_empty() {
        return Err(SshError::EmptyHost);
    }
    // A DNS name. Shell metacharacters stay out even though no local shell sees
    // the destination: `ProxyCommand` substitutes the host into `sh -c`
    // through `%h` (CVE-2023-51385).
    let name_char = |c: char| c.is_ascii_alphanumeric() || matches!(c, '.' | '_' | '-');
    if !host.chars().all(name_char) {
        return Err(SshError::InvalidHost);
    }
    Ok((host, port.map(parse_port).transpose()?))
}

/// A port from 1 to 65535, written in decimal digits only.
fn parse_port(port: &str) -> Result<u16, SshError> {
    if port.is_empty() || !port.bytes().all(|b| b.is_ascii_digit()) {
        return Err(SshError::InvalidPort);
    }
    port.parse::<u16>()
        .ok()
        .filter(|p| *p != 0)
        .ok_or(SshError::InvalidPort)
}

/// The remote path for the part of the address after the authority's `/`:
/// `None` for the home directory, a home-relative path, or (after a second
/// `/`) an absolute one.
fn remote_path(path: &str) -> Result<Option<String>, SshError> {
    if path.starts_with('/') {
        return Ok(Some(path.to_string()));
    }
    let relative = if path == "~" {
        ""
    } else if let Some(after) = path.strip_prefix("~/") {
        after
    } else if path.starts_with('~') {
        return Err(SshError::TildeUserPath);
    } else {
        path
    };
    Ok((!relative.is_empty()).then(|| relative.to_string()))
}

/// The remote program a remote command starts with.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RemoteProgram {
    program: String,
    explicit: bool,
}

impl RemoteProgram {
    /// The remote program: `flag` (`--remote-command`) if given, else
    /// [`REMOTE_COMMAND_VAR`] if set and non-empty, else `default_name`
    /// (`beamtalk` or `beamtalk-mcp`) as found on the remote `PATH`.
    ///
    /// # Errors
    ///
    /// An [`SshError`] when the chosen program is empty or starts with
    /// `~user` (only `~/` is expanded, as `"$HOME"/`).
    pub fn resolve(env: &Env, flag: Option<&str>, default_name: &str) -> Result<Self, SshError> {
        let from_env = env.var(REMOTE_COMMAND_VAR).filter(|v| !v.is_empty());
        let (program, explicit) = match flag.or(from_env) {
            Some(program) => (program, true),
            None => (default_name, false),
        };
        let resolved = Self {
            program: program.to_string(),
            explicit,
        };
        resolved.shell_word()?;
        Ok(resolved)
    }

    /// The program as the user named it.
    #[must_use]
    pub fn as_str(&self) -> &str {
        &self.program
    }

    /// Whether it came from `--remote-command` or [`REMOTE_COMMAND_VAR`]
    /// rather than the default name.
    #[must_use]
    pub fn is_explicit(&self) -> bool {
        self.explicit
    }

    /// The program as one remote shell word: single-quoted, except that a
    /// leading `~/` is sent as `"$HOME"/` so only `$HOME` is expanded.
    fn shell_word(&self) -> Result<String, SshError> {
        let program = self.program.as_str();
        if program.contains('\0') {
            return Err(SshError::NulInArgument);
        }
        if let Some(rest) = program.strip_prefix("~/") {
            if rest.is_empty() {
                return Err(SshError::EmptyRemoteProgram);
            }
            return Ok(format!("\"$HOME\"/{}", sh_quote(rest)));
        }
        if program.starts_with('~') {
            return Err(SshError::TildeUserRemoteProgram);
        }
        if program.is_empty() {
            return Err(SshError::EmptyRemoteProgram);
        }
        Ok(sh_quote(program))
    }
}

/// How `ssh` carries the remote program's input and output.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SshMode {
    /// A person at a terminal (`beamtalk repl`, `workspace attach`): `-t`
    /// when the local stdin is a terminal, `-T` otherwise, as plain ssh would.
    Interactive {
        /// Whether the local stdin is a terminal.
        stdin_is_terminal: bool,
    },
    /// A program speaking over stdio (`beamtalk-mcp --remote`): `-T` and
    /// `BatchMode=yes`, so a passphrase or host-key prompt fails at once
    /// instead of hanging with nobody to answer it.
    Stdio,
}

impl SshMode {
    /// [`SshMode::Interactive`] for this process's stdin.
    #[must_use]
    pub fn interactive_for_stdin() -> Self {
        use std::io::IsTerminal;
        Self::Interactive {
            stdin_is_terminal: std::io::stdin().is_terminal(),
        }
    }
}

/// `s` single-quoted for a POSIX shell, with `'` written as `'\''`.
#[must_use]
pub fn sh_quote(s: &str) -> String {
    format!("'{}'", s.replace('\'', r"'\''"))
}

/// The remote command string: the program, then every argument single-quoted.
///
/// # Errors
///
/// [`SshError::NulInArgument`] when an argument contains NUL.
pub fn remote_command_line(program: &RemoteProgram, args: &[&str]) -> Result<String, SshError> {
    let mut line = program.shell_word()?;
    for arg in args {
        if arg.contains('\0') {
            return Err(SshError::NulInArgument);
        }
        line.push(' ');
        line.push_str(&sh_quote(arg));
    }
    Ok(line)
}

/// The local `ssh` program and its leading words: [`SSH_COMMAND_VAR`] split
/// into words, or `ssh` when it is unset or blank.
///
/// # Errors
///
/// An [`SshError`] when the variable is not Unicode or has an unterminated
/// quote.
pub fn ssh_program_words(env: &Env) -> Result<Vec<String>, SshError> {
    let Some(raw) = env.var_os(SSH_COMMAND_VAR) else {
        return Ok(vec!["ssh".to_string()]);
    };
    let raw = raw.to_str().ok_or(SshError::SshCommandNotUnicode)?;
    let words = split_words(raw)?;
    Ok(if words.is_empty() {
        vec!["ssh".to_string()]
    } else {
        words
    })
}

/// Split `s` into words as a POSIX shell would, without expanding anything:
/// whitespace separates words, `'…'` is literal, `"…"` is literal except that
/// `\` escapes `$`, `` ` ``, `"`, `\` and a newline, and a `\` outside quotes
/// escapes the next character. A backslash-newline is removed.
///
/// # Errors
///
/// [`SshError::SshCommandUnterminatedQuote`] for an unterminated quote.
pub fn split_words(s: &str) -> Result<Vec<String>, SshError> {
    let mut words = Vec::new();
    let mut word: Option<String> = None;
    let mut chars = s.chars();
    while let Some(c) = chars.next() {
        match c {
            c if c.is_whitespace() => {
                if let Some(w) = word.take() {
                    words.push(w);
                }
            }
            '\'' => {
                let w = word.get_or_insert_with(String::new);
                loop {
                    match chars.next() {
                        Some('\'') => break,
                        Some(c) => w.push(c),
                        None => return Err(SshError::SshCommandUnterminatedQuote),
                    }
                }
            }
            '"' => {
                let w = word.get_or_insert_with(String::new);
                loop {
                    match chars.next() {
                        Some('"') => break,
                        Some('\\') => match chars.next() {
                            Some('\n') => {}
                            Some(c @ ('$' | '`' | '"' | '\\')) => w.push(c),
                            Some(c) => {
                                w.push('\\');
                                w.push(c);
                            }
                            None => return Err(SshError::SshCommandUnterminatedQuote),
                        },
                        Some(c) => w.push(c),
                        None => return Err(SshError::SshCommandUnterminatedQuote),
                    }
                }
            }
            '\\' => match chars.next() {
                Some('\n') => {}
                Some(c) => word.get_or_insert_with(String::new).push(c),
                None => word.get_or_insert_with(String::new).push('\\'),
            },
            c => word.get_or_insert_with(String::new).push(c),
        }
    }
    words.extend(word);
    Ok(words)
}

/// The full `ssh` argument vector, program first, for running `program` with
/// `args` at `address` in `mode`:
///
/// ```text
/// <ssh words…> (-t | -T | -T -o BatchMode=yes) [-p PORT] -o ServerAliveInterval=15 -- [user@]host '<program>' '<arg>'…
/// ```
///
/// The words of [`SSH_COMMAND_VAR`] come first, so options in it win (ssh
/// takes the first value it sees for a key). The destination follows `--`,
/// and the remote command is one string with every argument single-quoted.
///
/// # Errors
///
/// An [`SshError`] when [`SSH_COMMAND_VAR`] cannot be split or an argument
/// contains NUL.
pub fn ssh_argv(
    env: &Env,
    address: &SshAddress,
    program: &RemoteProgram,
    args: &[&str],
    mode: SshMode,
) -> Result<Vec<OsString>, SshError> {
    let mut words: Vec<String> = ssh_program_words(env)?;
    match mode {
        SshMode::Interactive {
            stdin_is_terminal: true,
        } => words.push("-t".into()),
        SshMode::Interactive {
            stdin_is_terminal: false,
        } => words.push("-T".into()),
        SshMode::Stdio => words.extend(["-T".into(), "-o".into(), "BatchMode=yes".into()]),
    }
    if let Some(port) = address.port() {
        words.extend(["-p".to_string(), port.to_string()]);
    }
    words.extend(["-o".into(), SERVER_ALIVE_INTERVAL.into(), "--".into()]);
    words.push(address.destination());
    words.push(remote_command_line(program, args)?);
    Ok(words.into_iter().map(OsString::from).collect())
}

/// The hint to print after `ssh` exited with `status`, if there is one
/// (ADR 0165, Errors). ssh's or the remote shell's own message has already
/// gone to stderr; this only adds what to do.
///
/// - 127: the remote shell did not find the program.
/// - 255: ssh itself failed (host key, authentication, connection). A remote
///   program that exits 255 looks the same; Beamtalk's own tools never do.
#[must_use]
pub fn exit_status_hint(
    status: i32,
    address: &SshAddress,
    program: &RemoteProgram,
    mode: SshMode,
) -> Option<String> {
    let host = address.host();
    match status {
        127 if program.is_explicit() => Some(format!(
            "`{}` was not found on {host} (exit 127); check the --remote-command or \
             {REMOTE_COMMAND_VAR} path",
            program.as_str()
        )),
        127 => Some(format!(
            "`{name}` is not on the PATH of a non-interactive ssh login on {host} (exit 127); \
             pass --remote-command /path/to/{name}, or set {REMOTE_COMMAND_VAR}",
            name = program.as_str()
        )),
        255 => Some(match mode {
            SshMode::Stdio => format!(
                "ssh to {host} failed (exit 255). MCP runs ssh with BatchMode=yes, so connect \
                 once with `{}` to accept the host key or unlock your key",
                address.manual_ssh_command()
            ),
            SshMode::Interactive { .. } => format!(
                "ssh to {host} failed (exit 255). Check that `{}` connects on its own",
                address.manual_ssh_command()
            ),
        }),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::Value;

    fn fixture() -> Value {
        let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../tests/conformance/ssh_address_conformance.json");
        serde_json::from_str(&std::fs::read_to_string(path).unwrap()).unwrap()
    }

    fn cases<'a>(fixture: &'a Value, key: &str) -> &'a Vec<Value> {
        let cases = fixture[key].as_array().unwrap();
        assert!(!cases.is_empty(), "{key} is empty");
        cases
    }

    fn str_list(v: &Value) -> Vec<&str> {
        v.as_array()
            .map(|a| a.iter().map(|s| s.as_str().unwrap()).collect())
            .unwrap_or_default()
    }

    fn env_of(case: &Value) -> Env {
        let mut env = Env::default();
        for (var, key) in [
            (SSH_COMMAND_VAR, "ssh_command"),
            (REMOTE_COMMAND_VAR, "remote_command_env"),
        ] {
            if let Some(value) = case[key].as_str() {
                env = env.with(var, value);
            }
        }
        env
    }

    fn mode_of(case: &Value) -> SshMode {
        match case["mode"].as_str().unwrap() {
            "stdio" => SshMode::Stdio,
            "interactive" => SshMode::Interactive {
                stdin_is_terminal: case["stdin_is_terminal"].as_bool().unwrap(),
            },
            other => panic!("unknown mode {other}"),
        }
    }

    #[test]
    fn parse_matches_the_shared_conformance_fixture() {
        let fixture = fixture();
        for case in cases(&fixture, "parse_cases") {
            let name = case["name"].as_str().unwrap();
            let parsed = SshAddress::parse(case["address"].as_str().unwrap());
            if let Some(code) = case["error"].as_str() {
                assert_eq!(parsed.as_ref().map_err(SshError::code), Err(code), "{name}");
            } else {
                let address = parsed.unwrap_or_else(|e| panic!("{name}: {e}"));
                assert_eq!(address.user(), case["user"].as_str(), "{name}: user");
                assert_eq!(
                    address.host(),
                    case["host"].as_str().unwrap(),
                    "{name}: host"
                );
                assert_eq!(
                    address.port().map(u64::from),
                    case["port"].as_u64(),
                    "{name}: port"
                );
                assert_eq!(address.path(), case["path"].as_str(), "{name}: path");
            }
        }
    }

    #[test]
    fn argv_matches_the_shared_conformance_fixture() {
        let fixture = fixture();
        for case in cases(&fixture, "argv_cases") {
            let name = case["name"].as_str().unwrap();
            let env = env_of(case);
            let remote_args = str_list(&case["args"]);
            let result = SshAddress::parse(case["address"].as_str().unwrap()).and_then(|address| {
                let program = RemoteProgram::resolve(
                    &env,
                    case["remote_command"].as_str(),
                    case["default_program"].as_str().unwrap(),
                )?;
                ssh_argv(&env, &address, &program, &remote_args, mode_of(case))
            });
            if let Some(code) = case["error"].as_str() {
                assert_eq!(result.as_ref().map_err(SshError::code), Err(code), "{name}");
            } else {
                let built = result.unwrap_or_else(|e| panic!("{name}: {e}"));
                let built: Vec<&str> = built.iter().map(|a| a.to_str().unwrap()).collect();
                assert_eq!(built, str_list(&case["argv"]), "{name}");
            }
        }
    }

    #[test]
    fn hints_match_the_shared_conformance_fixture() {
        let fixture = fixture();
        for case in cases(&fixture, "hint_cases") {
            let name = case["name"].as_str().unwrap();
            let env = env_of(case);
            let address = SshAddress::parse(case["address"].as_str().unwrap()).unwrap();
            let program = RemoteProgram::resolve(
                &env,
                case["remote_command"].as_str(),
                case["default_program"].as_str().unwrap(),
            )
            .unwrap();
            let status = i32::try_from(case["status"].as_i64().unwrap()).unwrap();
            assert_eq!(
                exit_status_hint(status, &address, &program, mode_of(case)).as_deref(),
                case["hint"].as_str(),
                "{name}"
            );
        }
    }

    /// A quoted word survives a real POSIX shell unchanged, whatever it holds.
    #[cfg(unix)]
    #[test]
    fn sh_quote_round_trips_through_sh() {
        for word in [
            "plain",
            "it's",
            "$(touch owned)",
            "`id`",
            "a;b",
            "a\nb",
            "'",
            "''",
            "\\",
            "",
        ] {
            let out = std::process::Command::new("sh")
                .arg("-c")
                .arg(format!("printf %s {}", sh_quote(word)))
                .output()
                .unwrap();
            assert_eq!(String::from_utf8(out.stdout).unwrap(), word, "{word:?}");
        }
    }

    /// The `~/` remote program expands `$HOME` and nothing else.
    #[cfg(unix)]
    #[test]
    fn home_relative_remote_program_expands_only_home() {
        let program =
            RemoteProgram::resolve(&Env::default(), Some("~/bin/$(id)"), "beamtalk").unwrap();
        let out = std::process::Command::new("sh")
            .arg("-c")
            .arg(format!("printf %s {}", program.shell_word().unwrap()))
            .env("HOME", "/home/u")
            .output()
            .unwrap();
        assert_eq!(String::from_utf8(out.stdout).unwrap(), "/home/u/bin/$(id)");
    }

    #[test]
    fn option_like_parts() {
        for part in ["-o", "%2do", "%2Do", "[-o", "[%2d"] {
            assert!(is_option_like(part), "{part}");
        }
        for part in ["host", "a-b", "%2e", "[::1]", ""] {
            assert!(!is_option_like(part), "{part}");
        }
        assert!(authority_is_option_like("-u@host"));
        assert!(authority_is_option_like("u@-host"));
        assert!(!authority_is_option_like("u-x@host-y:22"));
    }

    #[test]
    fn split_words_rejects_unterminated_quotes() {
        for raw in ["ssh 'a", "ssh \"a", "ssh \"a\\"] {
            assert_eq!(
                split_words(raw),
                Err(SshError::SshCommandUnterminatedQuote),
                "{raw}"
            );
        }
    }

    #[test]
    fn blank_ssh_command_falls_back_to_ssh() {
        let env = Env::default().with(SSH_COMMAND_VAR, "  ");
        assert_eq!(ssh_program_words(&env).unwrap(), ["ssh"]);
        assert_eq!(ssh_program_words(&Env::default()).unwrap(), ["ssh"]);
    }

    #[test]
    fn nul_in_a_remote_argument_is_refused() {
        let program = RemoteProgram::resolve(&Env::default(), None, "beamtalk").unwrap();
        assert_eq!(
            remote_command_line(&program, &["a\0b"]),
            Err(SshError::NulInArgument)
        );
    }

    #[test]
    fn error_messages_name_the_problem() {
        assert_eq!(
            SshAddress::parse("ssh://-oProxyCommand=x/a")
                .unwrap_err()
                .to_string(),
            "not a valid ssh address: host may not start with '-'"
        );
    }
}
