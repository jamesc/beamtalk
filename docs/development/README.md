# Development Documentation

This directory contains documentation for **contributors and AI agents** working on the Beamtalk compiler, runtime, and tooling.

**Audience:** Developers, maintainers, and AI coding agents contributing to the Beamtalk project.

---

## Quick Links

### Core Development Guides

| Guide | Description |
|-------|-------------|
| [Architecture Principles](architecture-principles.md) | Core development principles: layered architecture, error recovery, testing, security, dependencies |
| [Rust Guidelines](rust-guidelines.md) | Rust coding standards: naming, traits, error handling, testing, compiler patterns |
| [Erlang Guidelines](erlang-guidelines.md) | Erlang/OTP patterns: code generation, BEAM interop, testing |
| [Common Tasks](common-tasks.md) | Step-by-step guides: adding AST nodes, CLI commands, stdlib features |
| [Testing Strategy](testing-strategy.md) | Test organization, fixtures, E2E tests, coverage requirements |
| [Stdlib API Consistency](stdlib-api-consistency.md) | Rules for selector spelling, `Array`/`List` parity, `Duration` parameters and `Enumerable` provisions, and the test that enforces them |
| [Environment Variables](environment-variables.md) | Every environment variable the code reads, with a check that keeps the list complete |
| [Lint and check tools](lint-tools.md) | The lint and check scripts in `scripts/ci/`: language, what each checks, and its allowlist file |
| [CLI: `beamtalk workspace`](../cli-workspace.md) | Subcommand and flag reference, generated from clap help |
| [Profiling Real Programs](profiling-real-programs.md) | Where time goes in the examples, a BUnit slice and two real packages (eprof/cprof, call-traced callers), the toolchain profile, the BT-3690 verdict and the ranked follow-ups |
| [Type Compatibility on a Structured Type](type-compatibility-structured-spec.md) | BT-6064 spec: the string compatibility rules versus the structured type, a differential test, the disagreements grouped by cause, the migration plan and the measured cost; [ADR 0161](../ADR/0161-type-compatibility-on-structured-types.md) |
| [Surface Parity](surface-parity.md) | Which operations each surface (CLI, REPL, MCP, LSP) offers; update it when adding or changing one |
| [REPL Op Term Contract](repl-op-term-contract.md) | The `op_result()` terms the REPL op layer returns, and the subscription facade |
| [Native Actor Facade Protocol](native-actor-protocol.md) | The facade and wire protocol a native Erlang-backed actor implements (ADR 0056) |
| [How the Language Is Built](language-internals.md) | What the compiler and runtime do behind each page of the language guide |
| [Actor State Cell](actor-state-cell.md) | How ADR 0137 keeps actor closures on live state: the sync-around-calls mechanism, `call_foreign/3`, verifier rules, costs and phase detail |
| [AGENTS.md](../../AGENTS.md) | Complete guide for AI agents contributing to the codebase |

### Language Documentation

| Document | Description |
|----------|-------------|
| [Language Features](../beamtalk-language-features.md) | Full Beamtalk syntax specification |
| [Syntax Rationale](../beamtalk-syntax-rationale.md) | Design decisions: why we keep/change Smalltalk conventions |

### Operational Guides

| Guide | Description |
|-------|-------------|
| [Versioning & Releases](releasing.md) | `VERSION`, cutting a release, release candidates, promotion and the uat gate (ADR 0154) |
| [Deploying](deploying.md) | `beamtalk release`, the `bin/<name>` launcher, Docker/systemd examples, console + reverse proxy, upgrades (ADR 0125) |
| [Remote Access](remote-access.md) | Tailscale, reverse proxy (Caddy/nginx), SSH tunneling for remote REPL access |
| [Remote Session Setup](remote-sessions.md) | What the `SessionStart` hook does in Claude-Code-on-the-web sandboxes (toolchain bootstrap, hex bridge, OTP type-spec cache warming) |
| [Image of the tools](dev-image.md) | `ghcr.io/jamesc/beamtalk-dev`: everything `just ci-changed` needs in a container, how to use it by hand, and how it is renewed |
| [Beamtalk's factory](factory.md) | Let beamtalk-willow work on issues of this repository with the definition in `factory/`: start it, what it can't do, change it |
| [Debugging](debugging.md) | Step-by-step debugging for compiler, runtime, and test failures |
| [Upstream Reports](upstream-reports/) | Reproducers and drafted reports for OTP/upstream bugs we have hit (owner files them); includes the outcome for non-total `case` in Core Erlang (not a bug, erlang/otp#9030) |

### Related Documentation

| Document | Description |
|----------|-------------|
| [DDD Model](../beamtalk-ddd-model.md) | Domain-driven design: bounded contexts, ubiquitous language |
| [Architecture Overview](../beamtalk-architecture.md) | High-level compiler and runtime architecture |
| [Internal Docs](../internal/) | Implementation details, design documents, internals |

---

## Development Principles Summary

The Beamtalk codebase follows **7 core architectural principles**:

1. **Layered Architecture** - Dependencies flow down only (core never depends on CLI)
2. **Error Recovery** - Return partial results + diagnostics (don't stop at first error)
3. **Testing Pyramid** - Unit 60-70%, Integration 20-30%, E2E 10%
4. **Security-First** - Input validation at boundaries, no unsafe without justification
5. **Minimal Dependencies** - Prefer std library, document why each dependency exists
6. **No Duplicate Implementations** - Extract a shared leaf module below both callers instead of copying a rule
7. **Consistency-Test Disposition** - Keep agreement tests across a boundary you cannot delete; delete the duplicate otherwise

See [Architecture Principles](architecture-principles.md) for full details.

---

## Domain Driven Design

Beamtalk's architecture is driven by **Domain Driven Design (DDD)** principles:

- **Ubiquitous Language** - Code uses domain terms consistently (e.g., `CompletionProvider`, not `completions`)
- **Bounded Contexts** - Language Service, Compilation, Runtime, REPL
- **Domain Services** - Stateless operations on domain objects
- **Value Objects** - Immutable types like `Span`, `Position`, `Token`

See [DDD Model](../beamtalk-ddd-model.md) for the complete domain model.

---

## Testing Organization

Beamtalk has **3 layers of tests**:

1. **Unit Tests** (`#[cfg(test)]` in Rust files)
   - Fast, isolated, 60-70% of test suite
   - Test individual functions and modules

2. **Integration Tests** (`runtime/apps/*/test/*.erl`)
   - Medium speed, 20-30% of test suite
   - Test codegen + runtime interaction

3. **REPL-Protocol Tests** (`tests/repl-protocol/cases/*.btscript`)
   - Slow, 10% of test suite
   - Full pipeline: source → BEAM execution

See [Testing Strategy](testing-strategy.md) for detailed guidance.

---

## Getting Started

### For AI Agents

1. Read [AGENTS.md](../../AGENTS.md) - Complete guide for AI agents
2. Review [Architecture Principles](architecture-principles.md) - Core development rules
3. Check [DDD Model](../beamtalk-ddd-model.md) - Understand bounded contexts

### For Human Contributors

1. Read [Architecture Overview](../beamtalk-architecture.md) - High-level design
2. Review [Architecture Principles](architecture-principles.md) - Development standards
3. Check [Testing Strategy](testing-strategy.md) - How to write tests
4. Browse [Internal Docs](../internal/) - Implementation details

---

## Critical Rules

**❌ NEVER:**
- `beamtalk-core` importing `beamtalk-cli`, `beamtalk-lsp`, `beamtalk-codegen` or `beamtalk-language-service`
- Panic on user input (malformed source, invalid args)
- Add dependencies without justification in commit message
- Use `unwrap()` on user input

**✅ ALWAYS:**
- Return `(Result, Vec<Diagnostic>)` for user-facing operations
- Validate file paths and buffer boundaries
- Document unsafe code with `// SAFETY:` comments
- Run `cargo audit` before releases

---

## Documentation Structure

```
docs/
├── development/                 # ← YOU ARE HERE
│   ├── README.md               # This file
│   ├── architecture-principles.md
│   └── testing-strategy.md
│
├── beamtalk-*.md               # Language design & architecture
├── internal/                   # Implementation details
└── README.md                   # Overall docs index
```

---

## Questions or Feedback?

- **For architecture decisions:** Open Linear issue with `Documentation` label
- **For DDD clarifications:** Reference [beamtalk-ddd-model.md](../beamtalk-ddd-model.md)
- **For testing questions:** See [testing-strategy.md](testing-strategy.md)

**Last updated:** 2026-02-03
