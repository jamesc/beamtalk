// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The addresses a package names for people: `[package] repository` and
//! `documentation` (BT-7367).
//!
//! **DDD Context:** Build System
//!
//! They are only shown, as links. What is fetched is decided by the registry
//! and the lock file alone, so nothing here may feed a clone.

use beamtalk_process::ssh::authority_of;
use miette::Result;

/// Check that `address` can be shown as a link: `https`, with a host, without
/// a user name or password, and only characters that a URL may have.
///
/// `key` names the manifest key in the message. The address itself is not
/// repeated there, since it can carry a password.
///
/// # Errors
///
/// Returns an error that says what is wrong with the address.
pub fn validate_web_address(key: &str, address: &str) -> Result<()> {
    let reason = if !address.starts_with("https://") {
        "it does not start with https://"
    } else if !address.bytes().all(is_url_byte) {
        "it has a character that a URL cannot have, such as a space; write it percent-encoded"
    } else {
        let authority = authority_of(&address["https://".len()..]);
        if authority.contains('@') {
            "it has a user name or password in it; everybody who gets the package could read that"
        } else if !is_host_and_port(authority) {
            "it has no valid host name"
        } else {
            return Ok(());
        }
    };
    miette::bail!(
        "Invalid [package] {key}: {reason}.\n\n  \
         Use a plain https address, e.g.: {key} = \"https://github.com/someone/my_package\""
    )
}

/// The page a browser can open for the Git remote `url`, if it has one:
/// `git@github.com:me/x.git` is `https://github.com/me/x`.
///
/// `None` for a remote without such a page: a local path, a plaintext
/// transport, or a host without a dot, which is an alias of somebody's ssh
/// configuration or a machine in their network.
#[must_use]
pub fn web_address_of_remote(url: &str) -> Option<String> {
    let (authority, path) = if let Some(rest) = url.strip_prefix("https://") {
        let authority = authority_of(rest);
        (authority, &rest[authority.len()..])
    } else if let Some(rest) = url.strip_prefix("ssh://") {
        let authority = authority_of(rest);
        // The port is ssh's, not the web server's.
        let host = authority.rsplit_once(':').map_or(authority, |(h, _)| h);
        // A password can hold the last colon: `user:password@host`.
        let host = if authority.contains('@') && !host.contains('@') {
            authority
        } else {
            host
        };
        (host, &rest[authority.len()..])
    } else if url.contains("://") || url.contains("::") {
        return None;
    } else {
        url.split_once(':')?
    };
    let host = authority.rsplit('@').next().unwrap_or(authority);
    let path = path.trim_matches('/');
    let path = path.strip_suffix(".git").unwrap_or(path);
    if path.is_empty() || !host.contains('.') {
        return None;
    }
    let address = format!("https://{host}/{path}");
    validate_web_address("repository", &address)
        .is_ok()
        .then_some(address)
}

/// Whether `address` is the page of the Git remote `remote`, however either
/// is written (`.git`, a slash at the end, ssh or https).
#[must_use]
pub fn is_page_of_remote(address: &str, remote: &str) -> bool {
    match (
        web_address_of_remote(address),
        web_address_of_remote(remote),
    ) {
        (Some(address), Some(remote)) => address.eq_ignore_ascii_case(&remote),
        _ => false,
    }
}

/// The characters of RFC 3986, and `%`.
fn is_url_byte(byte: u8) -> bool {
    byte.is_ascii_graphic()
        && !matches!(
            byte,
            b'"' | b'<' | b'>' | b'\\' | b'^' | b'`' | b'{' | b'|' | b'}'
        )
}

fn is_host_and_port(authority: &str) -> bool {
    let (host, port) = authority.split_once(':').unwrap_or((authority, "443"));
    !host.is_empty()
        && host.split('.').all(|label| {
            !label.is_empty()
                && !label.starts_with('-')
                && !label.ends_with('-')
                && label
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'-')
        })
        && port.parse::<u16>().is_ok_and(|port| port != 0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plain_https_addresses_are_accepted() {
        for address in [
            "https://github.com/jamesc/beamtalk-http",
            "https://example.test",
            "https://example.test:8443/a/b?c=d&e=%20#f",
            "https://example.test/~someone/@scope/x",
        ] {
            validate_web_address("repository", address)
                .unwrap_or_else(|e| panic!("{address}: {e}"));
        }
    }

    #[test]
    fn other_addresses_are_refused_with_the_reason() {
        for (address, reason) in [
            ("", "does not start with https://"),
            ("http://github.com/jamesc/x", "does not start with https://"),
            ("javascript:alert(1)", "does not start with https://"),
            (
                "git@github.com:jamesc/x.git",
                "does not start with https://",
            ),
            ("https://", "no valid host name"),
            ("https:///x", "no valid host name"),
            ("https://-x.test/", "no valid host name"),
            ("https://a..test/", "no valid host name"),
            ("https://x.test:0/", "no valid host name"),
            ("https://x.test:http/", "no valid host name"),
            ("https://x.test/a b", "a character that a URL cannot have"),
            (
                "https://x.test/\"onclick",
                "a character that a URL cannot have",
            ),
            (
                "https://x.test\\@y.test/",
                "a character that a URL cannot have",
            ),
            ("https://x.test/ü", "a character that a URL cannot have"),
            ("https://me:s3cret@x.test/", "a user name or password"),
            ("https://s3cret@x.test/", "a user name or password"),
        ] {
            let message = validate_web_address("documentation", address)
                .expect_err(address)
                .to_string();
            assert!(message.contains(reason), "{address}: {message}");
            assert!(message.contains("[package] documentation"), "{message}");
            assert!(!message.contains("s3cret"), "{message}");
        }
    }

    #[test]
    fn a_remote_has_the_page_a_browser_opens() {
        let page = "https://github.com/jamesc/beamtalk-http";
        for remote in [
            "https://github.com/jamesc/beamtalk-http",
            "https://github.com/jamesc/beamtalk-http.git",
            "https://github.com/jamesc/beamtalk-http/",
            "https://token@github.com/jamesc/beamtalk-http",
            "git@github.com:jamesc/beamtalk-http.git",
            "ssh://git@github.com/jamesc/beamtalk-http.git",
            "ssh://git@github.com:22/jamesc/beamtalk-http.git",
            "ssh://git:secret@github.com/jamesc/beamtalk-http.git",
        ] {
            assert_eq!(web_address_of_remote(remote).as_deref(), Some(page));
            assert!(is_page_of_remote(page, remote), "{remote}");
        }
        assert!(is_page_of_remote(
            "https://GitHub.com/JamesC/beamtalk-http/",
            "git@github.com:jamesc/beamtalk-http.git"
        ));
    }

    #[test]
    fn a_remote_without_a_page_has_none() {
        for remote in [
            "file:///srv/x.git",
            "/srv/x.git",
            "../x",
            "http://github.com/jamesc/x",
            "git://github.com/jamesc/x",
            "ext::sh -c x.y",
            "git@github-work:jamesc/x.git",
            "https://github.com/",
            "git@github.com:a b",
        ] {
            assert_eq!(web_address_of_remote(remote), None, "{remote}");
        }
        assert!(!is_page_of_remote(
            "https://github.com/jamesc/other",
            "git@github.com:jamesc/x.git"
        ));
        assert!(!is_page_of_remote("https://x.test/x", "file:///srv/x"));
    }
}
