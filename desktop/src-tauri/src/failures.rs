// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the app says when a project does not open: what happened and what one can
//! do, for the person. How it came to that is in the log.

use beamtalk_desktop_broker::error::BrokerError;
use beamtalk_desktop_broker::readiness::FailureReason;

use crate::dto::{Failure, Help};

/// The project's IDE failed: only that starts again first, and then the project too.
/// Not the browser, which would get the same IDE.
const AGAIN: &[Help] = &[Help::Retry, Help::Restart, Help::Log];

pub fn did_not_open(why: &str, helps: &[Help]) -> Failure {
    Failure::new(format!("Did not open: {why}"), helps)
}

/// The IDE did not start.
pub fn of_the_start(error: &BrokerError) -> Failure {
    match error {
        BrokerError::FrontExitedBeforeReportingPort { .. } => {
            did_not_open("the IDE stopped while it was starting.", AGAIN)
        }
        BrokerError::PortReportTimedOut { .. } => {
            did_not_open("the IDE took too long to start.", AGAIN)
        }
        // The browser gets the IDE of the installed Beamtalk.
        BrokerError::LauncherNotFound(_) | BrokerError::LauncherPlatformMismatch(..) => {
            did_not_open(
                "the app's own IDE is missing or damaged. Install the app again.",
                &[Help::Browser],
            )
        }
        BrokerError::OidcConfigured(setting) => did_not_open(
            &format!(
                "a sign-in is set up for the IDE ({setting}), and this app works only without \
                 one. Remove that setting, and try again."
            ),
            &[Help::Retry],
        ),
        BrokerError::UnknownWorkspace(_) => {
            did_not_open("it is not on this computer any more.", &[])
        }
        BrokerError::MissingCookie(_) | BrokerError::MissingNodeName(_) => did_not_open(
            "it has not started completely.",
            &[Help::Restart, Help::Log],
        ),
        BrokerError::Cancelled => did_not_open("the app is quitting.", &[]),
        _ => did_not_open("the IDE could not be started.", AGAIN),
    }
}

/// The IDE started, but did not reach the project. Another version is told apart
/// by [`crate::dto::refusal`].
pub fn of_the_connection(reason: &FailureReason) -> Failure {
    match reason {
        FailureReason::BadCookie | FailureReason::CookieUnreadable => did_not_open(
            "the project does not accept the IDE: their keys differ. Stopping and starting it \
             makes a new one.",
            &[Help::Restart, Help::Log],
        ),
        FailureReason::DeadWorkspace => {
            did_not_open("the project stopped meanwhile.", &[Help::Retry, Help::Log])
        }
        FailureReason::LongNameTarget => did_not_open(
            "it runs as a release with a long node name. The app opens only projects with a \
             short one.",
            &[Help::Log],
        ),
        _ => did_not_open("the IDE could not connect to the project.", AGAIN),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;

    /// Every sentence can stand in the window: no path, no placeholder, none of the
    /// words that are ours, and a way on.
    #[test]
    fn what_failed_is_said_for_the_person() {
        let id = || "3f2a".to_string();
        let starts = [
            BrokerError::FrontExitedBeforeReportingPort { exit_status: id() },
            BrokerError::PortReportTimedOut {
                timeout: Duration::from_secs(30),
            },
            BrokerError::LauncherNotFound("/a/bin/server".to_string()),
            BrokerError::LauncherPlatformMismatch("/a/bin/server".to_string(), "why"),
            BrokerError::OidcConfigured("BT_OIDC_ISSUER".to_string()),
            BrokerError::MissingCookie(id()),
            BrokerError::MissingNodeName(id()),
            BrokerError::InvalidPortFile {
                path: "/a/port".to_string(),
                content: "x".to_string(),
            },
            BrokerError::Io(std::io::Error::other("os error 13")),
        ];
        let connections = [
            FailureReason::EpmdAbsent,
            FailureReason::BadCookie,
            FailureReason::DeadWorkspace,
            FailureReason::CookieUnreadable,
            FailureReason::LongNameTarget,
            FailureReason::Unknown("nodistribution".to_string()),
        ];
        let failures = starts
            .iter()
            .map(of_the_start)
            .chain(connections.iter().map(of_the_connection));
        for failure in failures {
            let said = &failure.message;
            assert!(
                said.starts_with("Did not open: ") && said.ends_with('.'),
                "{said}"
            );
            for ours in [
                "/", "<", "front", "port", "exit", "epmd", "cookie", "error", "3f2a",
            ] {
                assert!(!said.contains(ours), "`{ours}` in: {said}");
            }
            assert!(!failure.helps.is_empty(), "{said}");
        }
    }

    #[test]
    fn a_failed_ide_starts_again_before_the_project_does() {
        let failed = of_the_start(&BrokerError::FrontExitedBeforeReportingPort {
            exit_status: "exit status: 1".to_string(),
        });
        assert_eq!(failed.helps, [Help::Retry, Help::Restart, Help::Log]);
    }
}
