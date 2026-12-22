// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

//! `check_min_beamtalk` request handler.

use beamtalk_etf::{atom, binary_from_str as binary, map_get, term_to_string};
use beamtalk_project::min_beamtalk;
use eetf::{Map, Term};

use crate::respond::error_response;

/// Handle a `check_min_beamtalk` request (BT-6837): whether this toolchain
/// supports the project at `project_root` and its dependencies on disk, asked
/// by the workspace before it loads a project for the REPL or MCP.
///
/// Request fields:
/// - `project_root` (binary): the package root (the directory of `beamtalk.toml`)
///
/// Response: `#{status => ok, verdict => supported}`, or `verdict => refused |
/// allowed` with `packages => Message`, the text `beamtalk build` gives, less
/// the registry's alternative versions, which only the CLI looks up. `allowed`
/// means the user accepted the risk with `BEAMTALK_ALLOW_OLDER_TOOLCHAIN=1`,
/// read from the workspace node's environment.
pub(crate) fn handle_check_min_beamtalk(request: &Map) -> Term {
    let allow = std::env::var(beamtalk_env::ALLOW_OLDER_TOOLCHAIN_ENV).ok();
    check(request, min_beamtalk::allowed_by(allow.as_deref()))
}

fn check(request: &Map, allowed: bool) -> Term {
    let Some(root) = map_get(request, "project_root").and_then(term_to_string) else {
        return error_response(&["Missing or invalid 'project_root' field".to_string()]);
    };
    let running = env!("BEAMTALK_VERSION");
    let packages = min_beamtalk::too_new_on_disk(running, camino::Utf8Path::new(&root));
    if packages.is_empty() {
        return Term::from(Map::from([
            (atom("status"), atom("ok")),
            (atom("verdict"), atom("supported")),
        ]));
    }
    Term::from(Map::from([
        (atom("status"), atom("ok")),
        (
            atom("verdict"),
            atom(if allowed { "allowed" } else { "refused" }),
        ),
        (
            atom("packages"),
            binary(&min_beamtalk::message(running, &packages)),
        ),
    ]))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn verdict(min: &str, allowed: bool) -> (Option<Term>, Option<String>) {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(
            dir.path().join("beamtalk.toml"),
            format!("[package]\nname = \"p\"\nversion = \"0.1.0\"\nmin-beamtalk = \"{min}\"\n"),
        )
        .unwrap();
        let request = Map::from([(atom("project_root"), binary(&dir.path().to_string_lossy()))]);
        let Term::Map(response) = check(&request, allowed) else {
            panic!("expected a map");
        };
        (
            map_get(&response, "verdict").cloned(),
            map_get(&response, "packages").and_then(term_to_string),
        )
    }

    #[test]
    fn answers_supported_refused_or_allowed() {
        assert_eq!(verdict("0.1.0", false), (Some(atom("supported")), None));
        // This build's own release: a development build counts as it.
        let release = env!("BEAMTALK_VERSION").split('-').next().unwrap();
        assert_eq!(verdict(release, false), (Some(atom("supported")), None));

        for (allowed, expected) in [(false, "refused"), (true, "allowed")] {
            let (verdict, message) = verdict("999.0.0", allowed);
            assert_eq!(verdict, Some(atom(expected)));
            let message = message.unwrap();
            assert!(
                message.contains("p 0.1.0 (this project) needs Beamtalk 999.0.0 or newer"),
                "{message}"
            );
        }
    }
}
