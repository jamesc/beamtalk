// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! A snapshot of the process environment, taken once (BT-6056).
//!
//! `main` reads the process environment into one [`Env`] and hands it to the
//! code that needs a variable, so nothing deep inside a command reads global
//! state and tests build the environment they want from a list of pairs. It
//! lives in this leaf crate so `beamtalk-process`'s `erl` builder (which
//! gives a child node its environment) and `beamtalk-cli` share the one type.

use std::ffi::{OsStr, OsString};

/// A snapshot of the process environment, taken once.
///
/// Windows environment names are case-insensitive (`Path` is `PATH`), so
/// lookups there ignore ASCII case, as `std::env::var_os` does.
#[derive(Debug, Clone, Default)]
pub struct Env {
    vars: Vec<(OsString, OsString)>,
}

impl Env {
    /// The current process environment. Call it once, in `main`.
    #[must_use]
    pub fn from_process() -> Self {
        Self {
            vars: std::env::vars_os().collect(),
        }
    }

    /// An environment of exactly these variables (tests).
    pub fn from_pairs<I, K, V>(pairs: I) -> Self
    where
        I: IntoIterator<Item = (K, V)>,
        K: Into<OsString>,
        V: Into<OsString>,
    {
        Self {
            vars: pairs
                .into_iter()
                .map(|(k, v)| (k.into(), v.into()))
                .collect(),
        }
    }

    /// This environment with `name` set to `value` (replacing any earlier
    /// value).
    #[must_use]
    pub fn with(mut self, name: impl Into<OsString>, value: impl Into<OsString>) -> Self {
        let name = name.into();
        self.vars.retain(|(k, _)| !same_name(k, &name));
        self.vars.push((name, value.into()));
        self
    }

    /// `name` as raw bytes, if set.
    #[must_use]
    pub fn var_os(&self, name: &str) -> Option<&OsStr> {
        self.vars
            .iter()
            .find(|(k, _)| same_name(k, OsStr::new(name)))
            .map(|(_, v)| v.as_os_str())
    }

    /// `name` as text, if set and valid Unicode (`std::env::var(..).ok()`).
    #[must_use]
    pub fn var(&self, name: &str) -> Option<&str> {
        self.var_os(name).and_then(OsStr::to_str)
    }

    /// Whether `name` is set at all, empty or not.
    #[must_use]
    pub fn is_set(&self, name: &str) -> bool {
        self.var_os(name).is_some()
    }

    /// Every variable, in the order the process listed them.
    pub fn vars_os(&self) -> impl Iterator<Item = (&OsStr, &OsStr)> {
        self.vars
            .iter()
            .map(|(k, v)| (k.as_os_str(), v.as_os_str()))
    }
}

fn same_name(a: &OsStr, b: &OsStr) -> bool {
    if cfg!(windows) {
        a.to_string_lossy()
            .eq_ignore_ascii_case(&b.to_string_lossy())
    } else {
        a == b
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn env_reads_text_and_raw_values() {
        let env = Env::from_pairs([("A", "1"), ("E", "")]);
        assert_eq!(env.var("A"), Some("1"));
        assert_eq!(env.var("E"), Some(""));
        assert!(env.is_set("E"));
        assert_eq!(env.var("M"), None);
        assert_eq!(env.var_os("A"), Some(OsStr::new("1")));
    }

    #[test]
    fn with_replaces_an_earlier_value() {
        let env = Env::from_pairs([("A", "1")]).with("A", "2").with("B", "3");
        assert_eq!(env.var("A"), Some("2"));
        assert_eq!(env.var("B"), Some("3"));
        assert_eq!(env.vars_os().count(), 2);
    }
}
