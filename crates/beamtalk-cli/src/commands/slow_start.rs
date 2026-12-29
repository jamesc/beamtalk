// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! Says what a node's start waits for, once it takes long (BT-7352).
//!
//! **DDD Context:** CLI

use std::io::IsTerminal as _;
use std::time::{Duration, Instant};

use beamtalk_process::errln;
use tracing::debug;

/// How long a start may take before the person is told what it waits for.
const SAY_AFTER: Duration = Duration::from_secs(5);

/// The start of one node, as the person waiting for it sees it: nothing for
/// [`SAY_AFTER`], then one line for each step that it waits in.
///
/// The lines are for a person who waits at a terminal. A program that reads
/// stderr gets none, since the start may well succeed; `-v` logs them (BT-7375).
pub(crate) struct SlowStart {
    began: Instant,
    said: Option<&'static str>,
}

impl SlowStart {
    pub(crate) fn new() -> Self {
        Self {
            began: Instant::now(),
            said: None,
        }
    }

    /// To be called while the start waits for `step`. `detail` says more about it.
    pub(crate) fn waiting_for(&mut self, step: &'static str, detail: Option<&str>) {
        if let Some(line) = self.line(step, detail, self.began.elapsed()) {
            if std::io::stderr().is_terminal() {
                errln!("{line}");
            } else {
                // `-v` turns on the library's target, not that of this binary's modules.
                debug!(target: "beamtalk_cli", "{line}");
            }
        }
    }

    /// The time until [`Self::waiting_for`] has something to say, if it does not yet.
    pub(crate) fn quiet_for(&self) -> Option<Duration> {
        SAY_AFTER
            .checked_sub(self.began.elapsed())
            .filter(|left| !left.is_zero())
    }

    fn line(
        &mut self,
        step: &'static str,
        detail: Option<&str>,
        elapsed: Duration,
    ) -> Option<String> {
        if elapsed < SAY_AFTER || self.said == Some(step) {
            return None;
        }
        self.said = Some(step);
        let detail = detail.map_or_else(String::new, |detail| format!(" ({detail})"));
        Some(format!(
            "Still starting after {} s: waiting for {step}{detail}",
            elapsed.as_secs()
        ))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_long_start_says_each_step_once() {
        let mut start = SlowStart::new();
        let mut at = |step, detail, secs| start.line(step, detail, Duration::from_secs(secs));
        assert_eq!(at("the node", None, 4), None);
        assert_eq!(
            at("the node", None, 5).as_deref(),
            Some("Still starting after 5 s: waiting for the node")
        );
        assert_eq!(at("the node", None, 6), None);
        assert_eq!(
            at("an answer", Some("refused"), 9).as_deref(),
            Some("Still starting after 9 s: waiting for an answer (refused)")
        );
        assert_eq!(at("an answer", Some("closed"), 10), None);
    }
}
