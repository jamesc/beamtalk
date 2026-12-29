// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! What the `command` op answers: the meaning of a `:` line (BT-7358).
//!
//! **DDD Context:** REPL
//!
//! The workspace says what a command asks for and never does it, so each of
//! the [`CommandRequest`]s is sent by the client as the op that it is.

use serde::Deserialize;

/// The meaning of a `:` line, by the reply's `kind`.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub enum CommandAnswer {
    /// Send `requests` in order and show what they answer.
    Run {
        /// The command's full name, `:test` for `:t`.
        command: String,
        /// What to send.
        requests: Vec<CommandRequest>,
    },
    /// The command takes other arguments.
    Usage {
        /// What to tell the person.
        message: String,
    },
    /// Nothing to send: a list, an unknown command, or one of the client.
    #[serde(other)]
    Other,
}

/// One op of a command. The client adds what only it knows, such as the
/// project's `path`.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize)]
#[serde(tag = "op", rename_all = "kebab-case")]
pub enum CommandRequest {
    /// Evaluate `code` in the session.
    Eval {
        /// Beamtalk source.
        code: String,
    },
    /// Sync the project.
    LoadProject {
        /// Whether the files of `test/` are loaded too.
        #[serde(default)]
        include_tests: bool,
    },
    /// The documentation of an Erlang module, or of one function.
    ErlangHelp {
        /// The module.
        module: String,
        /// The function, by name.
        #[serde(default)]
        function: Option<String>,
    },
    /// An op that this client does not know.
    #[serde(other)]
    Unknown,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn answers_decode_by_kind() {
        let fixture: serde_json::Value = serde_json::from_str(include_str!(
            "../../../runtime/apps/beamtalk_workspace/test/fixtures/repl_commands.json"
        ))
        .unwrap();
        for case in fixture["cases"].as_array().unwrap() {
            let answer: CommandAnswer = serde_json::from_value(case["answer"].clone()).unwrap();
            let kind = case["answer"]["kind"].as_str().unwrap();
            assert_eq!(matches!(answer, CommandAnswer::Run { .. }), kind == "run");
            assert_eq!(
                matches!(answer, CommandAnswer::Usage { .. }),
                kind == "usage"
            );
            if let CommandAnswer::Run { requests, .. } = answer {
                assert!(!requests.contains(&CommandRequest::Unknown), "{case}");
            }
        }
        // A newer workspace.
        let request: CommandRequest = serde_json::from_str(r#"{"op":"later","x":1}"#).unwrap();
        assert_eq!(request, CommandRequest::Unknown);
    }
}
