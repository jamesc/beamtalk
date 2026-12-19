// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! The property options of `beamtalk test` (ADR 0163 decision 3, BT-6454).
//!
//! | Flag | Variable | Effect |
//! |---|---|---|
//! | `--property-seed N\|random` | `BEAMTALK_PROPERTY_SEED` | The base seed. `random` draws one and prints it first. Default 0 |
//! | `--property-cases N` | `BEAMTALK_PROPERTY_CASES` | Overrides every property's case count |
//! | `--property-replay TOKEN` | | Runs exactly the case a failure's token names, and no other test |
//! | `--property-timeout-cap S` | | The most a property test's deadline may be extended to, in seconds. Default 30 |
//!
//! A flag beats its variable. [`PropertyFlags::resolve`] reads both once, from
//! the [`Env`] that `main` built, into a [`PropertyRun`]; the runner node gets
//! the result as application env of `beamtalk_stdlib`
//! ([`PropertyRun::erlang_fragment`]), the same options the REPL protocol's
//! `test` op takes as `propertySeed`, `propertyCases` and `propertyReplay`.
//!
//! **DDD Context:** CLI / Test System

use beamtalk_cli::env::Env;
use miette::{Result, miette};

/// The variable that holds the base seed (`N` or `random`).
pub(super) const SEED_VAR: &str = "BEAMTALK_PROPERTY_SEED";
/// The variable that holds the case count override.
pub(super) const CASES_VAR: &str = "BEAMTALK_PROPERTY_CASES";

/// `beamtalk test`'s property flags, as typed.
#[expect(
    clippy::struct_field_names,
    reason = "the fields are the flags `--property-seed` and its kin"
)]
#[derive(Debug, Clone, Default, clap::Args)]
pub struct PropertyFlags {
    /// Base seed of the property tests: `N`, or `random` to draw one and print
    /// it first. Default 0, so a pull request runs the same cases every time.
    /// Also read from `BEAMTALK_PROPERTY_SEED`
    #[arg(long, value_name = "N|random", conflicts_with = "property_replay")]
    pub property_seed: Option<String>,

    /// Run this many cases of every property, overriding each property's own
    /// count (a soak). Also read from `BEAMTALK_PROPERTY_CASES`
    #[arg(long, value_name = "N", conflicts_with = "property_replay")]
    pub property_cases: Option<u64>,

    /// Run exactly the one case a failing property's replay token names, once,
    /// and no other test
    #[arg(long, value_name = "TOKEN")]
    pub property_replay: Option<String>,

    /// The most a property test's deadline may be extended to, in seconds.
    /// Default 30, the ordinary test timeout; a soak raises it
    #[arg(long, value_name = "S")]
    pub property_timeout_cap: Option<u64>,
}

/// The property options of one run, resolved from the flags and the environment.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct PropertyRun {
    /// The base seed (0 unless asked).
    pub seed: u64,
    /// Whether `random` drew the seed: the run prints it first.
    pub seed_drawn: bool,
    /// A case count that overrides every property's own.
    pub cases: Option<u64>,
    /// A replay token: the run is that one case.
    pub replay: Option<String>,
    /// The property deadline cap in seconds, when given.
    pub timeout_cap_secs: Option<u64>,
}

impl PropertyFlags {
    /// Resolve the options: a flag, then its variable, then the default.
    ///
    /// `draw` answers the seed `random` stands for; the CLI passes
    /// [`draw_seed`], a test passes a fixed one.
    pub fn resolve_with(&self, env: &Env, draw: impl FnOnce() -> u64) -> Result<PropertyRun> {
        let seed_text = self
            .property_seed
            .as_deref()
            .map(|s| (s, "--property-seed"))
            .or_else(|| env.var(SEED_VAR).map(|s| (s, SEED_VAR)));
        let (seed, seed_drawn) = match seed_text {
            None => (0, false),
            Some(("random", _)) => (draw(), true),
            Some((text, origin)) => (parse_count(text, origin, "a base seed or `random`")?, false),
        };
        let cases = match (self.property_cases, env.var(CASES_VAR)) {
            (Some(n), _) => Some(n),
            (None, Some(text)) => Some(parse_count(text, CASES_VAR, "a case count")?),
            (None, None) => None,
        };
        if cases == Some(0) {
            return Err(miette!(
                "a property case count must be at least 1 (from `--property-cases` or `{CASES_VAR}`)"
            ));
        }
        if self.property_timeout_cap == Some(0) {
            return Err(miette!(
                "`--property-timeout-cap` must be at least 1 second"
            ));
        }
        Ok(PropertyRun {
            seed,
            seed_drawn,
            cases,
            replay: self.property_replay.clone(),
            timeout_cap_secs: self.property_timeout_cap,
        })
    }

    /// [`resolve_with`](Self::resolve_with), drawing `random` from the OS.
    pub fn resolve(&self, env: &Env) -> Result<PropertyRun> {
        self.resolve_with(env, draw_seed)
    }
}

/// A random base seed: 32 bits, so it is short to print, to copy into
/// `--property-seed` and to carry through JSON.
pub fn draw_seed() -> u64 {
    u64::from(rand::random::<u32>())
}

fn parse_count(text: &str, origin: &str, what: &str) -> Result<u64> {
    text.trim()
        .parse::<u64>()
        .map_err(|_| miette!("{origin}: expected {what}, got `{text}`"))
}

impl PropertyRun {
    /// The line a `random` seed is printed in, first.
    pub fn seed_line(&self) -> String {
        format!("property base seed: {}", self.seed)
    }

    /// Erlang for the runner node: sets the `beamtalk_stdlib` application env
    /// the runner reads (`beamtalk_test_case:property_options/0`). Ends with a
    /// separator, so it splices into the eval command.
    ///
    /// The token is written as its bytes: whatever the user typed is data, never
    /// Erlang source.
    pub fn erlang_fragment(&self) -> String {
        use std::fmt::Write as _;
        let mut out = format!(
            "application:set_env(beamtalk_stdlib, property_seed, {}), ",
            self.seed
        );
        if let Some(cases) = self.cases {
            let _ = write!(
                out,
                "application:set_env(beamtalk_stdlib, property_cases, {cases}), "
            );
        }
        if let Some(token) = &self.replay {
            let _ = write!(
                out,
                "application:set_env(beamtalk_stdlib, property_replay, {}), ",
                erlang_binary(token)
            );
        }
        if let Some(secs) = self.timeout_cap_secs {
            let _ = write!(
                out,
                "application:set_env(beamtalk_stdlib, property_timeout_cap_ms, {}), ",
                secs.saturating_mul(1000)
            );
        }
        out
    }

    /// The Erlang expression that runs the tests: every class of the run, or
    /// the one test a replay token names.
    pub fn run_expression(&self, jobs: usize) -> String {
        match &self.replay {
            Some(token) => format!(
                "beamtalk_test_runner:run_replay_for_cli({})",
                erlang_binary(token)
            ),
            None => format!("beamtalk_test_runner:run_classes(TestClasses, {jobs})"),
        }
    }
}

/// `text` as an Erlang binary of its bytes, e.g. `<<84,62>>`.
fn erlang_binary(text: &str) -> String {
    let bytes: Vec<String> = text.bytes().map(|b| b.to_string()).collect();
    format!("<<{}>>", bytes.join(","))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn flags() -> PropertyFlags {
        PropertyFlags::default()
    }

    fn resolve(flags: &PropertyFlags, env: &Env) -> Result<PropertyRun> {
        flags.resolve_with(env, || 8_412_093)
    }

    #[test]
    fn defaults_are_a_pull_requests_run() {
        let run = resolve(&flags(), &Env::from_pairs(Vec::<(&str, &str)>::new())).unwrap();
        assert_eq!(run, PropertyRun::default());
        assert_eq!(run.seed, 0);
        assert!(!run.seed_drawn);
    }

    #[test]
    fn a_flag_beats_its_variable() {
        let env = Env::from_pairs([(SEED_VAR, "5"), (CASES_VAR, "7")]);
        let flags = PropertyFlags {
            property_seed: Some("9".into()),
            property_cases: Some(11),
            ..flags()
        };
        let run = resolve(&flags, &env).unwrap();
        assert_eq!((run.seed, run.cases), (9, Some(11)));
    }

    #[test]
    fn the_variables_apply_without_flags() {
        let env = Env::from_pairs([(SEED_VAR, "5"), (CASES_VAR, "7")]);
        let run = resolve(&flags(), &env).unwrap();
        assert_eq!((run.seed, run.cases), (5, Some(7)));
    }

    #[test]
    fn random_draws_the_seed_and_says_so() {
        let flags = PropertyFlags {
            property_seed: Some("random".into()),
            ..flags()
        };
        let run = resolve(&flags, &Env::from_pairs(Vec::<(&str, &str)>::new())).unwrap();
        assert_eq!((run.seed, run.seed_drawn), (8_412_093, true));
        assert_eq!(run.seed_line(), "property base seed: 8412093");

        // `random` also works from the variable.
        let env = Env::from_pairs([(SEED_VAR, "random")]);
        let run = resolve(&self::flags(), &env).unwrap();
        assert!(run.seed_drawn);
    }

    #[test]
    fn the_random_draw_is_a_seed_a_flag_accepts() {
        let drawn = draw_seed();
        assert!(u32::try_from(drawn).is_ok());
        let flags = PropertyFlags {
            property_seed: Some(drawn.to_string()),
            ..self::flags()
        };
        let run = resolve(&flags, &Env::from_pairs(Vec::<(&str, &str)>::new())).unwrap();
        assert_eq!(run.seed, drawn);
    }

    #[test]
    fn bad_values_name_where_they_came_from() {
        let env = Env::from_pairs([(CASES_VAR, "many")]);
        let err = resolve(&flags(), &env).unwrap_err().to_string();
        assert!(err.contains(CASES_VAR) && err.contains("many"), "{err}");

        let flags = PropertyFlags {
            property_seed: Some("-1".into()),
            ..self::flags()
        };
        let err = resolve(&flags, &Env::from_pairs(Vec::<(&str, &str)>::new()))
            .unwrap_err()
            .to_string();
        assert!(err.contains("--property-seed"), "{err}");

        for bad in [
            PropertyFlags {
                property_cases: Some(0),
                ..self::flags()
            },
            PropertyFlags {
                property_timeout_cap: Some(0),
                ..self::flags()
            },
        ] {
            assert!(resolve(&bad, &Env::from_pairs(Vec::<(&str, &str)>::new())).is_err());
        }
    }

    #[test]
    fn the_fragment_sets_only_what_was_asked() {
        let run = PropertyRun::default();
        assert_eq!(
            run.erlang_fragment(),
            "application:set_env(beamtalk_stdlib, property_seed, 0), "
        );
        let run = PropertyRun {
            seed: 3,
            cases: Some(10_000),
            timeout_cap_secs: Some(300),
            ..PropertyRun::default()
        };
        let fragment = run.erlang_fragment();
        assert!(fragment.contains("property_seed, 3)"), "{fragment}");
        assert!(fragment.contains("property_cases, 10000)"), "{fragment}");
        assert!(
            fragment.contains("property_timeout_cap_ms, 300000)"),
            "{fragment}"
        );
        assert!(!fragment.contains("property_replay"), "{fragment}");
    }

    #[test]
    fn a_token_is_data_never_erlang_source() {
        let run = PropertyRun {
            replay: Some("A>>b#1=\"); halt().".into()),
            ..PropertyRun::default()
        };
        let fragment = run.erlang_fragment();
        assert!(!fragment.contains("halt"), "{fragment}");
        assert!(
            fragment.contains("<<65,62,62,98,35,49,61,34,41,59,"),
            "{fragment}"
        );
        assert!(
            run.run_expression(0)
                .starts_with("beamtalk_test_runner:run_replay_for_cli(<<65,"),
        );
    }

    #[test]
    fn without_a_token_every_class_runs() {
        assert_eq!(
            PropertyRun::default().run_expression(4),
            "beamtalk_test_runner:run_classes(TestClasses, 4)"
        );
    }
}
