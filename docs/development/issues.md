# Issues in Linear

Work is tracked in **Linear**, project prefix `BT`. Put the issue's number into commits and the title of the pull request, for example `Implement lexer tokens BT-123`.

## States

| State | Meaning |
|-------|---------|
| **Backlog** | Idea captured, not yet specified |
| **Ready** | Fully specified with acceptance criteria; an agent can pick it up |
| **In Progress** | Someone is working on it |
| **In Review** | Code complete, needs human verification |
| **Done** | Merged and verified |

## Labels

Every issue has one label of each of these four groups.

### Agent State

- `agent-ready` - fully specified, an agent can start at once
- `needs-spec` - a human has to clarify the requirements first
- `blocked` - waits for something external or for another issue
- `deferred` - decided not now; look again when there is a concrete need
- `human-review` - an agent has finished, a human has to verify
- `done` - a human has verified the work, the issue can be closed

A new issue gets `agent-ready` or `needs-spec`.

### Item Area

| Label | What | Main directories |
|-------|------|------------------|
| `class-system` | Class definition, parsing, codegen and runtime | `crates/beamtalk-core/src/ast/mod.rs`, `crates/beamtalk-core/src/source_analysis/` |
| `stdlib` | Standard library: collections, primitives, strings ([ADR 0007](../ADR/0007-compilable-stdlib-with-primitive-injection.md)) | `stdlib/src/` |
| `repl` | REPL backend and its command line | `runtime/apps/beamtalk_workspace/src/beamtalk_repl_eval.erl`, `crates/beamtalk-cli/src/commands/repl/` |
| `cli` | Command line and build tooling | `crates/beamtalk-cli/` |
| `codegen` | Generation of Core Erlang | `crates/beamtalk-codegen/src/core_erlang/mod.rs` |
| `runtime` | Erlang runtime: actors, OTP | `runtime/apps/` |
| `parser` | Lexer, parser, AST | `crates/beamtalk-core/src/source_analysis/`, `crates/beamtalk-core/src/ast/mod.rs` |
| `lsp` | Language server | `crates/beamtalk-lsp/`, `crates/beamtalk-language-service/` |

### Issue Type

- `Epic` - a set of issues that share one goal
- `Feature` - a piece of work that customers can see
- `Bug` - bugs, broken tests, broken code
- `Improvement` - work on top of an existing feature
- `Documentation` - words that explain things
- `Infra` - tools, CI, development environment
- `Language Feature` - new syntax or semantics of Beamtalk
- `Refactor` - cleaning up code
- `Research` - research, code spikes
- `Samples` - code and examples that help people to get started

### Item Size

`S`, `M`, `L` or `XL`.

## Epics

An epic is a set of issues that share one goal; there is no smallest number. It has the prefix `Epic:` in the title, the label `Epic` and the size L or XL. Its description has an overview, the goals, a summary of the status and the list of its issues. Link the issues with "blocks" relationships. To see how epics stand, list the issues with the label `Epic` that are In Progress.

## What an agent-ready issue contains

1. **Context** - why the work matters, and the background
2. **Acceptance criteria** - specific and testable, as checkboxes
3. **Files to modify** - paths
4. **Dependencies** - issues that must be complete first
5. **References** - specifications, examples, related code

```text
Title: Implement basic lexer token types

Context:
The lexer is the first phase of compilation. It has to split message
syntax into identifiers, numbers and keywords.

Acceptance Criteria:
- [ ] Tokenize identifiers (letters, digits, underscores)
- [ ] Tokenize integers and floats
- [ ] All tokens include their source span

Files to Modify:
- crates/beamtalk-core/src/source_analysis/token.rs
- crates/beamtalk-core/src/source_analysis/lexer.rs

Dependencies: None

References:
- Gleam's lexer: github.com/gleam-lang/gleam/blob/main/compiler-core/src/parse/lexer.rs
```

## Blocking relationships

If issue A must be complete before issue B can start, then A blocks B. Whenever a dependency is mentioned, set the relationship in Linear too (the Linear tools take it as `blocks` or `blockedBy`), not only in the text. For example, the API definitions of a stdlib class block each issue that implements a part of it.
