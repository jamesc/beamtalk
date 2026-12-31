# Copilot Instructions for Beamtalk

This file is a short, agent-focused quick reference. For full development guidelines, workflows, and detailed rules see [AGENTS.md](../AGENTS.md) and the guides that its last table names.

Quick reference

- **Issues:** Where they are, labels, blocking relationships and what an issue contains are in [issues.md](../docs/development/issues.md).
- **Syntax verification:** Always verify any Beamtalk syntax before using it (language spec, `examples/`, or `tests/`). See "Verify Beamtalk syntax" in [AGENTS.md](../AGENTS.md).
- **Allowed commands (agent shortcuts):** `just`, `cargo`, `rustc`, `rustfmt`, `git` — use these without asking.
- **Common CI commands:** `just ci`, `just build`, `just test`, `just test-stdlib`, `just test-repl-protocol`.
- **PR / comments:** When scripting GitHub interactions prefer `gh api` with `--paginate`.
- **Docs in PRs:** When adding documentation notes to a PR, include which sections helped, what could improve, and one short actionable suggestion.
