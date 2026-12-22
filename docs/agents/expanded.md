<!-- Full expanded AGENTS.md backup. Use this for detailed guidance. -->
# AGENTS.md - Beamtalk Development Guidelines (Expanded)

This document provides guidance for AI coding agents working on the beamtalk compiler and ecosystem.

## Repository Information

**Always use these values for GitHub API calls:**

| Property | Value |
|----------|-------|
| Owner | `jamesc` |
| Repository | `beamtalk` |
| Full name | `jamesc/beamtalk` |
| URL | `https://github.com/jamesc/beamtalk` |

Example `gh` CLI usage:
```bash
gh api repos/jamesc/beamtalk/pulls
gh pr create --repo jamesc/beamtalk
```

## Project Overview

Beamtalk is a Smalltalk/Newspeak-inspired programming language that compiles to the BEAM virtual machine. The compiler is written in Rust and generates Core Erlang, which is then compiled to BEAM bytecode via erlc.

**Key principle:** Beamtalk is an **interactive-first** language. The live environment and hot code reloading are core to the design, not afterthoughts.

**Important:** While heavily inspired by Smalltalk, Beamtalk makes pragmatic departures from Smalltalk syntax and semantics to work well with BEAM and modern development practices. We're "Smalltalk-like," not Smalltalk-compatible. See [beamtalk-syntax-rationale.md](../beamtalk-syntax-rationale.md) for specific differences, [beamtalk-principles.md](../beamtalk-principles.md) for design philosophy, and [beamtalk-language-features.md](../beamtalk-language-features.md) for full language specification.

---

## Syntax Verification - Preventing Hallucinations 🚨

**CRITICAL:** AI agents must **verify all Beamtalk syntax** before using it in code, tests, or examples. Do not invent or assume syntax patterns exist.

### Common Hallucination Patterns

| Pattern | Example | Reality |
|---------|---------|---------|
| **Inline class syntax** | `Counter := Actor [...]` | Only `Actor subclass: Counter` works |
| **Ruby/Python-style** | `Point.new(x: 3)` | Beamtalk uses `Point new: #{x => 3}` |
| **Compound assignment** | `self.value += 1` | Use `self.value := self.value + 1` (ADR 0001) |
| **Missing constraints** | `Counter new` on Actor | Error — actors use `spawn`, not `new` |
| **Sealed subclassing** | `Integer subclass: MyInt` | Primitives are sealed, cannot subclass |
| **Smalltalk verbatim** | `Object subclass: #Counter` | Beamtalk uses identifiers, not symbols |
| **Load syntax confusion** | `@load` in REPL | Use `:load` in REPL, `@load` only in test files |
| **Pragma confusion** | `@primitive blockValue` | Structural intrinsics use `@intrinsic`; `@primitive` is for quoted selectors only |

### Test File Rules

In test files (`stdlib/bootstrap-test/*.btscript` and `tests/repl-protocol/cases/*.btscript`):
- **Every expression MUST have a `// =>` assertion** (even `// => _` for wildcard)
- **No assertion = no execution** — expressions are silently skipped
- **Missing assertions fail CI** (BT-249)
- **Pattern matching in assertions:** `_` within a pattern is a wildcard segment (e.g., `Actor(Counter, _)`)
- `@load` is a test directive; `:load` is a REPL command — don't mix them up
- These rules are for `.btscript` files only. In a `TestCase` method (`stdlib/test/*.bt`) `// =>` is an ordinary comment that asserts nothing, and the compiler warns: use `self assert: actual equals: expected` and friends

**⚠️ Dangerous pattern — this looks fine but DOESN'T RUN:**
```beamtalk
x := 0
3 timesRepeat: [x := x + 1]   // No assertion → SKIPPED, never executes!
x
// => 3                        // Fails! x was never set
```

**Safe pattern — always add assertions:**
```beamtalk
x := 0
// => _
3 timesRepeat: [x := x + 1]
// => nil
x
// => 3
```

### Verification Before Using Syntax

Before using ANY Beamtalk syntax, verify it exists in at least one of:
1. **Language spec:** [docs/beamtalk-language-features.md](../beamtalk-language-features.md)
2. **Examples:** `examples/*.bt`
3. **Tests:** `stdlib/bootstrap-test/*.btscript`, `tests/repl-protocol/cases/*.btscript`
4. **Parser tests:** `crates/beamtalk-core/src/source_analysis/parser/`

**If it doesn't appear in any of these → it's likely hallucinated. Search the codebase or ask.**

### Pattern Lookup Protocol — Required Before Any New Implementation

**Before writing new `.bt` code or Erlang FFI, run these searches and review 3+ hits:**

```bash
# Find existing examples of a class/method pattern in Beamtalk source
grep -r "subclass:" stdlib/test/ stdlib/src/ examples/ --include="*.bt" -l
grep -r "state:.*::" stdlib/src/ --include="*.bt" | head -10   # type annotations
grep -r "ifTrue:\|ifFalse:\|whileTrue:" stdlib/test/ --include="*.bt" | head -10

# Find Erlang FFI primitives for a domain area
grep -r "beamtalk_\|@primitive\|(Erlang " stdlib/src/ --include="*.bt" | head -10
grep -r "beamtalk_http\|beamtalk_system\|beamtalk_file" runtime/apps/ --include="*.erl" -l

# Confirm type annotation syntax (always ::, never :)
grep -r " :: " stdlib/src/ --include="*.bt" | head -5

# Confirm ^ usage (early return only, never on last expression)
grep -rn "\^" stdlib/src/ stdlib/test/ --include="*.bt" | grep -v "// =>" | head -10
```

**Do this lookup before proposing an approach.** Show the examples found, identify the pattern they follow, then implement consistently with them. If no examples exist, check the language spec before writing any code.

---

## Duplication & Drift Prevention

The 2026-08 duplication audit (BT-3078) found ~20 cases of the same rule implemented N times across the codebase. All three root causes are process-shaped — catch them at write time, not at audit time.

### Before implementing a helper, list, or table

**Grep for an existing implementation of the same rule before writing a new one.** If one exists:
- **Same layer / same language:** import it directly.
- **Different layer, "but the lower layer can't depend on the higher one":** that is not a license to duplicate. Extract a shared leaf module that sits *below* both consumers and have both import it. See `crates/beamtalk-core/src/semantic_analysis/type_checker/type_resolver.rs`'s `split_generic_base` vs. `class_hierarchy/declared_type.rs`'s duplicate of the same function (kept apart today only by a "mirrors" comment) — the correct fix is a shared leaf module under both `type_checker` and `class_hierarchy`, not two copies.

### "Keep in sync" comments are not enforcement

A comment reading "mirrors X" or "must stay in sync with Y" is a promise with no one holding it. Grep the repo for the phrase before adding one — chances are several already exist and have already drifted:
```bash
grep -ri "keep.*in sync\|mirrors " crates/ runtime/
```
**Never add a "keep in sync"/"mirrors" comment without a test that fails when the pair disagrees.** If the two copies can be deleted in favor of one, do that instead of adding a comment — see the consistency-test disposition rule below.

### Rust/Erlang boundary conventions

Naming rules (camelCase↔snake_case, `with*:` selectors), vocabularies (builtin class lists, error tuple shapes, spec type strings), and constants (protocol version) that get hand-retyped on the other side of the Rust/Erlang boundary will drift silently — a boundary comment is not enough because the two sides are compiled and reviewed independently. These need either:
- a **shared conformance fixture** — a test that reads the same golden data (or generates it) on both sides and asserts they agree, or
- **code generation** — one side is generated from the other at build time (e.g. `build_stdlib.rs` generating `beamtalk_stdlib.app.src`).

Existing examples of sanctioned conformance fixtures: `beamtalk-surface-drift` (CLI/REPL/MCP/LSP surface parity), `beamtalk-parity-tests` (cross-process behavior parity), and the fixtures added for BT-3080/BT-3081/BT-3085/BT-3090 (type resolution, class/module naming, builtin class list, and mechanical Erlang-side dedups respectively).

### Consistency-test disposition rule

This governs what happens to a "check these two implementations agree" test as consolidation work proceeds:

> **A consistency test across a boundary you cannot delete is enforcement — keep it and extend it. A consistency test between two copies you can delete is a smell — delete the copy; the test becomes an ordinary unit/golden test of the single implementation.**

When you find a pair-test during a consolidation PR:
- **Keep:** the two things it compares are genuinely on opposite sides of a permanent boundary (different processes, different languages, different surfaces). Extend it as the boundary grows.
- **Convert:** the two things it compares are two implementations of the same rule that you are about to delete one of. Once only one implementation remains, the "do these two agree" assertions collapse into ordinary input→output assertions on that one implementation — rewrite the test as a golden test, not a dual-simulation.
- **Migrate:** one side is a hand-maintained simulation of what the other side (a compiler/codegen) produces. Replace the simulated fixture with a compiled one so drift fails at compile/build time rather than needing a human to update the simulation.

See `docs/development/architecture-principles.md` § Duplication & the Shared-Leaf-Module Pattern and § Consistency-Test Disposition Rule for the worked example and full text.

---

## Domain-Driven Design (DDD)

The beamtalk architecture follows **Domain-Driven Design**. Use domain terms consistently (e.g., `CompletionProvider` not `completions`). The codebase has four bounded contexts: **Language Service** (IDE features), **Compilation** (lexer→codegen), **Runtime** (actors, OTP), and **REPL** (interactive dev).

All new modules should include a DDD Context header near the top of the file. Use the correct comment style for the language:
- **Rust**: `//! **DDD Context:** ContextName`
- **Erlang**: `%%% **DDD Context:** ContextName` (triple `%` — module-level doc style)

See [docs/beamtalk-ddd-model.md](../beamtalk-ddd-model.md) for the full domain model.

### Erlang Documentation — EEP-59 Attributes

All Erlang modules use EEP-59 structured doc attributes (not EDoc comments):

```erlang
-moduledoc "Module summary here.".

-doc "Function purpose here.".
-spec my_function(Arg) -> Result.
my_function(Arg) -> ....
```

- `-moduledoc "..."` replaces `%%% @doc` at module level
- `-doc "..."` before each exported function replaces `%%% @doc` before functions
- Do **not** use `-doc false` for internal helpers — keep docs visible for developers and tooling
- DDD Context stays as a regular `%%%` comment (not part of EEP-59)
- These attributes compile directly into EEP-48 doc chunks in `.beam` files (OTP 27+), making docs available via `:h Erlang <module>`

See [erlang-guidelines.md](../development/erlang-guidelines.md) for full details.

---

## Development Architecture Principles

The beamtalk codebase follows strict architectural principles for code organization, error handling, testing, security, and dependencies. Full details in [docs/development/architecture-principles.md](../development/architecture-principles.md).

**Core principles:**
1. **Layered Architecture** - Dependencies flow down only (core never depends on CLI)
2. **Error Recovery** - Return partial results + diagnostics (don't stop at first error)
3. **Testing Pyramid** - Unit 60-70%, Integration 20-30%, E2E 10%
4. **Security-First** - Input validation at boundaries, no unsafe without justification
5. **Minimal Dependencies** - Prefer std library, document why each dependency exists

**Critical rules:**

❌ **NEVER:**
- `beamtalk-core` importing `beamtalk-cli` or `beamtalk-lsp`
- Panic on user input (malformed source, invalid args, missing files)
- Add dependencies without security review and commit message justification
- Use `unwrap()` on user input
- **Use bare tuple errors in user-facing code** - Public API errors MUST use `#beamtalk_error{}` records (internal runtime helpers may use `{ok, Value} | {error, Reason}` if translated at boundaries)

✅ **ALWAYS:**
- Return `(Result, Vec<Diagnostic>)` or equivalent for user-facing operations
- Validate file paths and buffer boundaries
- Document unsafe code with `// SAFETY:` comment explaining invariants
- Run `cargo audit` before releases
- **Use structured errors at public API boundaries** - `beamtalk_error:new/3` + `with_hint`/`with_details` for all user-facing error paths

See full guide: [docs/development/architecture-principles.md](../development/architecture-principles.md)

---

## Error Handling - CRITICAL RULES

All **user-facing/public API errors** MUST use the structured `#beamtalk_error{}` system. Internal runtime helpers (in `runtime/**/*.erl`) may use bare `{ok, Value} | {error, Reason}` tuples, but these MUST be translated to `#beamtalk_error{}` at public API boundaries before reaching user code.

### Structured Error System

All errors use `#beamtalk_error{}` records defined in `runtime/apps/beamtalk_runtime/include/beamtalk.hrl`:

```erlang
-record(beamtalk_error, {
    kind    :: atom(),              % does_not_understand | immutable_value | type_error | instantiation_error | ...
    class   :: atom(),              % 'Integer', 'Counter', 'Actor'  
    selector:: atom() | undefined,  % method that failed
    message :: {beamtalk_string, binary()},            % human-readable explanation
    hint    :: {beamtalk_string, binary()} | undefined,% actionable suggestion
    details :: map()                % additional context
}).
```

### In Runtime Erlang Code

Use `beamtalk_error` module helpers:

```erlang
Error0 = beamtalk_error:new(does_not_understand, 'Integer', 'foo'),
Error1 = beamtalk_error:with_hint(Error0, <<"Check spelling">>),
error(Error1)
```

### In Generated Core Erlang Code

Codegen MUST use `beamtalk_error` calls:

```erlang
%% ❌ WRONG - bare tuple (never do this!)
call 'erlang':'error'({'some_error', 'message'})

%% ✅ RIGHT - structured error
let Error0 = call 'beamtalk_error':'new'('instantiation_error', 'Actor', 'new') in
let Error1 = call 'beamtalk_error':'with_hint'(Error0, <<"Use spawn instead">>) in
call 'erlang':'error'(Error1)
```

### Error Kinds

| Kind | When | Example |
|------|------|---------|
| `does_not_understand` | Unknown method | `42 foo` |
| `immutable_value` | Mutation on primitive | `42 fieldAt:put:` |
| `type_error` | Wrong argument type | `"hello" + 42` |
| `arity_mismatch` | Wrong argument count | Missing/extra args |
| `instantiation_error` | Wrong instantiation | `Actor new` (use `spawn`) |
| `future_not_awaited` | Message to Future | `(future) size` |
| `future_expired` | Future process exited or orphaned | `await` on a settled-and-discarded future |
| `timeout` | Operation timeout | Await exceeds deadline |

### Benefits of Structured Errors

1. **Consistent tooling** - Pattern match on kind/class/selector
2. **Better UX** - Actionable hints guide users
3. **Rich context** - Details map for debugging
4. **Future-proof** - Easy to add metadata without breaking changes

See full error taxonomy: [docs/internal/design-self-as-object.md](../internal/design-self-as-object.md#38-error-handling-taxonomy)

---

## Logging - CRITICAL RULES

**Erlang runtime:** Use OTP logger **macros** (`?LOG_ERROR`, `?LOG_WARNING`, `?LOG_INFO`, `?LOG_DEBUG`), never `io:format` or `logger:error()` function calls. Macros auto-include caller MFA metadata. Every `.erl` file that logs must include `-include_lib("kernel/include/logger.hrl")`. Always use structured metadata maps, not format strings.

**Rust CLI:** Use the `tracing` crate (`trace!`, `debug!`, `info!`, `warn!`, `error!`). Use `println!` for user-facing output, tracing for diagnostics. Enable with `RUST_LOG=beamtalk_cli=debug`.

See [docs/development/erlang-guidelines.md](../development/erlang-guidelines.md#logging-with-otp-logger) for full logging guidelines.

---

## User Experience & Developer Experience (DevEx) First

**A feature is not done until the user can interact with it in the REPL.** Building internal infrastructure is necessary but insufficient — always complete the loop to user-facing integration.

Before marking any feature complete, verify:
- [ ] Feature works in the REPL — can demonstrate in 1-2 lines
- [ ] Error messages are user-friendly and actionable (use `self` not `Self`)
- [ ] Examples in `examples/` or docs show real usage
- [ ] Failure modes tested and produce helpful output

🚩 **Red flags:** "Infrastructure is done" but no user sees it. "Tests pass" but no examples. "Error handling works" but messages are raw tuples.

---

## Scope Control

**Fix inline:** formatting/typos in files you're modifying, test failures from your changes, clippy warnings in your code, docs for features you just added.

**Create follow-up issue:** bugs in unrelated code, performance optimization opportunities, missing tests in other modules, refactoring not required for current issue.

🚩 **Scope creep red flags:** PR grows beyond 10 files, "just one more thing", acceptance criteria met but still coding.

---

## Debugging

See [docs/development/debugging.md](../development/debugging.md) for step-by-step debugging guides covering compiler crashes, runtime errors, test failures, E2E failures, codegen debugging, and performance profiling.

**If stuck for >30 minutes:** Stop and ask. Summarize what you tried, share the error, ask for direction.

---

## Work Tracking

We use **Linear** for task management. Project prefix: `BT`

### Referencing Issues

Include the Linear issue ID in commits and PR titles:
```
git commit -m "Implement lexer tokens BT-123"
```

### Issue Lifecycle

| State | Meaning |
|-------|---------|
| **Backlog** | Idea captured, not yet specified |
| **Ready** | Fully specified with acceptance criteria; agent can pick up |
| **In Progress** | Actively being worked on |
| **In Review** | Code complete, needs human verification |
| **Done** | Merged and verified |

### Labels

We use several label groups to categorize issues:

#### Agent State

Tracks workflow status:

- `agent-ready` - Task is fully specified, agent can start immediately
- `needs-spec` - Requires human to clarify requirements before work begins
- `blocked` - Waiting on external dependency or another issue
- `human-review` - Agent completed work, needs human verification
- `done` - Issue is complete and closed

#### Item Area

Identifies which component of the codebase the issue affects:

| Label | Description | Key Directories |
|-------|-------------|----------------|
| `class-system` | Class definition, parsing, codegen, and runtime | `crates/beamtalk-core/src/ast/mod.rs`, `crates/beamtalk-core/src/source_analysis/` |
| `stdlib` | Standard library: collections, primitives, strings (compiled from `stdlib/src/*.bt` via pragmas — see [ADR 0007](../ADR/0007-compilable-stdlib-with-primitive-injection.md)) | `stdlib/src/` |
| `repl` | REPL backend and CLI interaction | `runtime/apps/beamtalk_workspace/src/beamtalk_repl_eval.erl`, `crates/beamtalk-cli/src/commands/repl/` |
| `cli` | Command-line interface and build tooling | `crates/beamtalk-cli/` |
| `codegen` | Code generation to Core Erlang/BEAM | `crates/beamtalk-codegen/src/core_erlang/mod.rs` |
| `runtime` | Erlang runtime: actors, futures, OTP integration | `runtime/apps/` |
| `parser` | Lexer, parser, AST | `crates/beamtalk-core/src/source_analysis/`, `crates/beamtalk-core/src/ast/mod.rs` |

#### Issue Type

Categorizes the kind of work:

- `Epic` - **Large initiatives that group related issues (5+ child issues)**
- `Feature` - A chunk of customer visible work
- `Bug` - Bugs, broken tests, broken code
- `Improvement` - Incremental work on top of a feature
- `Documentation` - Words that explain things
- `Infra` - Tools, CI, dev environment configuration
- `Language Feature` - New Beamtalk language syntax/semantics
- `Refactor` - Code cleanups, tech debt
- `Research` - Research projects, code spikes
- `Samples` - Code, examples, things to help devs get started

#### Item Size

T-shirt sizing for estimates: `S`, `M`, `L`, `XL`

**When creating issues:** Always set:
1. An **Agent State** label (`agent-ready` or `needs-spec`)
2. An **Item Area** label (what part of codebase)
3. An **Issue Type** label (what kind of work)
4. An **Item Size** label (how big)

### Epics

**Epics** group 5+ related issues for large initiatives. Use `Epic:` title prefix, `Epic` label, and size XL or L. Link child issues with "blocks" relationships. Include overview, goals, status summary, and child issue list in description.

Query Linear for epic status with the Linear MCP tools (e.g. `list_issues` filtered to the `Epic` label and `In Progress` state).

### Writing Agent-Ready Issues

For an issue to be `agent-ready`, include:

1. **Context** - Why this work matters, background info
2. **Acceptance Criteria** - Specific, testable requirements (checkboxes)
3. **Files to Modify** - Explicit paths to relevant files
4. **Dependencies** - Other issues that must complete first
5. **References** - Links to specs, examples, or related code
6. **Blocking Relationships** - Use Linear's "blocks" relationship for dependencies

Example:
```
Title: Implement basic lexer token types

Context:
The lexer is the first phase of compilation. It needs to tokenize
Smalltalk-style message syntax including identifiers, numbers, and keywords.

Acceptance Criteria:
- [ ] Tokenize identifiers (letters, digits, underscores)
- [ ] Tokenize integers and floats
- [ ] Tokenize single and double quoted strings
- [ ] Tokenize message keywords ending in `:`
- [ ] Tokenize block delimiters `[` `]`
- [ ] All tokens include source span

Files to Modify:
- crates/beamtalk-core/src/source_analysis/token.rs
- crates/beamtalk-core/src/source_analysis/lexer.rs

Dependencies: None

References:
- See Gleam lexer: github.com/gleam-lang/gleam/blob/main/compiler-core/src/parse/lexer.rs
```

### Creating Issue Blocking Relationships

When creating issues with dependencies, **always** set up Linear's "blocks" relationships:

```typescript
// After creating issues BT-X and BT-Y, where BT-X blocks BT-Y:
mutation {
  issueRelationCreate(input: {
    issueId: "<BT-X issue ID>"
    relatedIssueId: "<BT-Y issue ID>"
    type: blocks
  }) {
    success
  }
}
```

**Rules:**
- If issue A must be completed before issue B can start, then A "blocks" B
- Always create blocking relationships when dependencies are mentioned
- Linear automatically shows blocked/blocking status in the UI
- Use GraphQL to create relationships after issue creation
- **Set agent-state label** when creating issues:
  - `agent-ready` if fully specified with all acceptance criteria
  - `needs-spec` if human clarification needed first

**Example:** For stdlib implementation issues:
- BT-21 (API definitions) blocks BT-32, BT-33, BT-34, BT-35, BT-36, BT-37
- BT-32 (block evaluation) blocks BT-35 (iteration uses blocks) and BT-37 (collections use blocks)
- All new issues marked with `agent-ready` label

---

## Architecture Decision Records (ADRs)

Significant design decisions are documented as ADRs in `docs/ADR/`. Create an ADR when a decision affects language design, core architecture, interoperability, or user-facing behavior.

**Format:** `docs/ADR/NNNN-kebab-case-title.md` with Status, Context, Decision, Consequences, References sections. Number sequentially, update `docs/ADR/README.md` index. See existing ADRs for format examples.

---

## Agent Skills

Agent skills are defined as personal skills in `~/.claude/skills/` (Claude Code) or `~/.copilot/skills/` (Copilot). They are not stored in the repository.

Available skills include: `pick-issue`, `done`, `resolve-pr`, `resolve-merge`, `create-issue`, `refresh-issue`, `update-issues`, `whats-next`, `draft-adr`, `plan-adr`, `plan-refactor`, `do-refactor`, `review-code`, `review-adr`.

---

## Repository Structure

```
runtime/
├── rebar.config            # Umbrella project config (ADR 0007, 0009)
├── apps/
│   ├── beamtalk_runtime/   # Core runtime OTP application (ADR 0009)
│   │   ├── src/            # Runtime source (primitives, object system, actors, futures)
│   │   ├── include/        # Header files (beamtalk.hrl)
│   │   ├── test/           # Runtime unit tests (*.erl)
│   │   ├── config/         # OTP sys.config
│   │   └── test_fixtures/  # Fixtures for runtime tests (BT-239)
│   │       ├── logging_counter.bt
│   │       ├── compile_fixtures.escript  # Auto-compiles fixtures via rebar3 pre-hook
│   │       └── README.md
│   ├── beamtalk_workspace/  # Workspace and interactive development OTP application (ADR 0009) — NEW
│   │   ├── src/            # REPL source (repl eval, server, workspace supervision, session management)
│   │   └── test/           # REPL unit tests (*.erl)
│   └── beamtalk_stdlib/    # Standard library OTP application (ADR 0007)
│       ├── src/            # Application metadata (beamtalk_stdlib.app.src)
│       └── ebin/           # Generated .beam files (Actor, Block, Integer, etc.) created by build-stdlib

stdlib/
├── bootstrap-test/        # Bootstrap expression tests (ADR 0014)
│   ├── arithmetic.btscript  # 12 test files — run via `just test-stdlib`
│   ├── booleans.btscript
│   └── ...
└── test/                  # BUnit TestCase tests
    ├── actor_test.bt        # BUnit test files — run via `just test-bunit`
    ├── array_test.bt
    └── ...

tests/
└── repl-protocol/
    ├── cases/             # REPL integration tests (.btscript files)
    └── fixtures/          # Shared test fixtures
        └── counter.bt     # CANONICAL counter implementation (BT-239)

examples/
├── getting-started/       # Beginner tutorial project
├── bank/                  # Banking example with actors
├── chat-room/             # Multi-actor chat example
├── otp-tree/              # Supervision tree example
└── repl-tutorial.md       # REPL tutorial (BT-239)
```

**Dependency direction (ADR 0009):**
```
beamtalk_workspace (interactive dev)
    ↓ depends on
beamtalk_runtime (core language runtime)
    ↓ depends on
beamtalk_stdlib (compiled stdlib)
```

### Test Organization - CRITICAL DISTINCTION

**IMPORTANT:** The test suite has multiple layers. Be precise about which tests you're referring to:

#### 1. Runtime Unit Tests
**Location:** `runtime/apps/beamtalk_runtime/test/*_tests.erl` (e.g., `beamtalk_actor_tests.erl`)
- Tests individual runtime modules in isolation
- Uses hand-written test fixtures (e.g., `test_counter.erl`)
- Calls `gen_server` protocol directly with raw pids
- Appropriate for testing low-level runtime behavior

#### 2. REPL Unit Tests
**Location:** `runtime/apps/beamtalk_workspace/test/*_tests.erl` (ADR 0009)
- Tests REPL evaluation, protocol, server, workspace management
- Includes session supervision and idle monitoring tests
- Moved from `beamtalk_runtime/test/` in BT-351

#### 3. Codegen Simulation Tests
**Location:** `runtime/apps/beamtalk_runtime/test/beamtalk_codegen_simulation_tests.erl`
- Tests using **real compiled Beamtalk code** from `tests/repl-protocol/fixtures/counter.bt` (unified fixture - BT-239)
- The `spawn/0` and `spawn/1` tests use `counter:spawn()` from compiled module
- Other tests use simulated state structures for complex scenarios
- **Test fixtures compile automatically** via rebar3 pre-hook (no manual step needed)
- Fixtures: `logging_counter.bt` stored in `runtime/apps/beamtalk_runtime/test_fixtures/`, `counter.bt` sourced from REPL-protocol fixtures
- Compiled by `runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript` (rebar3 pre-hook)
- See `docs/development/testing-strategy.md` for compilation workflow details

#### 4. Stdlib Tests (Compiled Expression Tests) — ADR 0014
**Location:** `stdlib/bootstrap-test/*.btscript` (12 files)
- **Pure language feature tests** compiled directly to EUnit (no REPL needed)
- Uses same `// =>` assertion format as REPL-protocol tests
- Runs via `just test-stdlib` (fast, ~14s vs ~50s for REPL-protocol)
- Tests arithmetic, strings, blocks, closures, collections, object protocol, etc.
- Supports `@load` directives for fixture-dependent tests (actors, sealed classes)
- **Use this for any new test that doesn't need REPL/workspace features**

#### 5. BUnit Tests (TestCase Classes) — ADR 0014 Phase 2
**Location:** `stdlib/test/*.bt` (project test directory)
- **SUnit-style test classes** that subclass `TestCase`
- Methods starting with `test` are auto-discovered and run with fresh instances
- `setUp`/`tearDown` lifecycle methods for test fixtures
- Assertion methods: `assert:`, `assert:equals:`, `deny:`, `should:raise:`, `fail:`
- Runs via `beamtalk test` (compiles to EUnit, fast)
- Can also run interactively in REPL: `CounterTest runAll` or `CounterTest run: #testName`
- **Use this for stateful tests, complex actor interactions, multi-assertion scenarios**

#### 6. REPL-Protocol Tests (REPL Integration)
**Location:** `tests/repl-protocol/cases/*.btscript`
- Require a running REPL daemon (started automatically by test harness)
- Test workspace bindings, REPL commands, variable persistence, auto-await
- Test `ERROR:` assertion patterns and `@load-error` directives
- Runs via `just test-repl-protocol` (~50s)
- **Only use for tests that genuinely need the REPL**

**When choosing between stdlib, BUnit, and REPL-protocol tests:**

| Test needs... | Where |
|---|---|
| Pure language features (arithmetic, strings, blocks) | `stdlib/bootstrap-test/` |
| Collections (List, Dictionary, Set, Tuple) | `stdlib/bootstrap-test/` |
| Actor spawn + messaging (with `@load`) | `stdlib/bootstrap-test/` |
| Stateful tests with setUp/tearDown | `stdlib/test/*.bt` (BUnit) |
| Complex actor interactions, multiple assertions | `stdlib/test/*.bt` (BUnit) |
| Workspace bindings (Transcript, Beamtalk) | `tests/repl-protocol/cases/` |
| REPL commands, variable persistence | `tests/repl-protocol/cases/` |
| Auto-await, `ERROR:` assertions | `tests/repl-protocol/cases/` |

#### Test Fixture Organization (BT-239)

**Runtime fixtures:** `runtime/apps/beamtalk_runtime/test_fixtures/`
- Colocated with runtime tests for better locality
- Compiled by `apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript` (rebar3 pre-hook)
- Currently: `logging_counter.bt` (super keyword tests)
- Note: `counter.bt` consolidated to REPL-protocol fixture

**REPL-protocol fixtures:** `tests/repl-protocol/fixtures/`
- Used by REPL-protocol test cases
- `counter.bt` is the canonical Counter implementation
- Also used by runtime tests (unified fixture)

---

## Development Guidelines

Detailed coding standards are in `docs/development/`:

| Guide | Description |
|-------|-------------|
| [Rust Guidelines](../development/rust-guidelines.md) | Naming, traits, error handling, testing, compiler patterns |
| [Erlang Guidelines](../development/erlang-guidelines.md) | Code generation, OTP patterns, BEAM interop |
| [Common Tasks](../development/common-tasks.md) | Adding AST nodes, CLI commands, stdlib features |
| [Debugging](../development/debugging.md) | Step-by-step debugging for all failure types |
| [Language Features](../beamtalk-language-features.md) | Full Beamtalk syntax specification |

### CI Commands

```bash
just ci                      # Run everything ci.yml runs (groups in parallel; the table of jobs, shards and path gates is scripts/ci/ci-table.toml, the CI-only list scripts/ci/ci-recipes.toml)
just build                   # Build Rust + Erlang runtime
just test                    # Rust + stdlib + BUnit + runtime tests
just test-stdlib             # Compiled language feature tests (~14s)
just test-bunit              # BUnit TestCase tests
just test-repl-protocol      # Run REPL TCP-protocol tests (~50s)
just fmt                     # Format all code
just clippy                  # Lints (warnings = errors)
just dialyzer                # Erlang type checking
```

### License Headers

All source **code** files (`.rs`, `.erl`, `.bt`, `.hrl`) must include:
```text
// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
```

Do **not** add license headers to `.md` files. The repo `LICENSE` file covers all documentation content.

### Beamtalk Style

- **Implicit returns**: Use `^` ONLY for early returns, never on last expression
- **Prefer newlines** to separate statements (`.` is accepted but not idiomatic)
- **Comments**: Use `//` (there are no block comments), not Smalltalk's `"..."`

### Blocks Passed Into Class Methods

A class method runs in the caller's process, and so does a block passed into it, unless the selector is process-bound (`new`, `new:`, `startLink`, …). A class has no state of its own (ADR 0153), so nothing else decides it (a class method installed as a runtime fun, e.g. from `ClassBuilder classMethods:`, follows the same rule), and sealing plays no part (ADR 0142). In the caller, `self()`, the process dictionary, links, monitors and any resource the method creates are the caller's, and calls are not serialised.

A user-written constructor (`new`, `new:`, `startLink`, `startLink:`) that is not proven to run in the caller runs in the class's constructor owner (`beamtalk_constructor_owner`, ADR 0167 §4), and the other process-bound selectors in the class process. A block passed in runs there, not where it was written. Values and non-local returns (`^`) cross that boundary fine; **process-local side effects do not** — a block that writes the process dictionary or reads `self()` affects that process. In a constructor, a nested constructor of the same class runs in place and removing the class raises `dispatch_error`; in the class process, a block that messages the same class back raises `dispatch_error` rather than deadlocking (BT-3022).

See [Passing Blocks Through Class Methods](../beamtalk-language-features.md#passing-blocks-through-class-methods). For state a class method needs, use an Actor, `AtomicCounter`, `Ets` or `PersistentTerm`; see the [CHANGELOG](../../CHANGELOG.md) migration table.

### Code Generation — Document API Only

All Core Erlang codegen MUST use `Document` / `docvec!` API. Never use `format!()` or string concatenation. If you see existing string-based patterns, convert them.

### State-Threading Codegen — ThreadedIr + Verifier (ADR 0111)

State threading — the `Bindings` scratch map (actor instance methods' locals, REPL bindings; actor *fields* live in the cell, not here), value-type `Self`, loop-local threading, and non-local-return (NLR) relay across loops, conditionals, exception handling (`on:do:`/`ensure:`), list-op accumulators, and gen_server actor-state routing — now lowers through `crates/beamtalk-codegen/src/core_erlang/threaded_ir/mod.rs`'s `ThreadedIr` type **as the emission input** (the real `Bind`/`Threaded`/`NlrCatch`/`Return` nodes built for a construct's mutation sequence are what `verify()` checks and `render()` turns into the `Document` emitted — not a side-channel fixture checked alongside a separately hand-rolled `Document`), and is checked by its `verify()` pass. General expression codegen stays AST-directed and unaffected. The `on:do:` catch boundary, `ThreadedStmt::OnDoCatch`, is a plain `try`/`catch`: `VerifyError::CatchNlrNotPassedThrough` checks that both `$bt_nlr` arms precede the non-NLR arm, `CatchWithoutStateRestore` its actor-cell restore and `CatchFilterNotClosed` its class filter. Actor fields live in the `'$bt_actor_state'` cell for the whole of a method (ADR 0156): a method stores the incoming state in the cell on entry, field reads and writes go to the cell, and the reply takes it back out, so no call that may run user code needs a store/reload bracket and there is no `State` threading for actor fields (the bracket machinery of ADR 0137 is deleted; see [actor-state-cell.md](../development/actor-state-cell.md) for the mechanism). When touching any of these constructs, build the matching `ThreadedIr` fragment and call `verify()` (via the shared `report_threaded_ir_verify_errors` helper in `control_flow/mod.rs`) rather than adding a new ad-hoc `debug_assert!` — see [docs/development/debugging.md](../development/debugging.md#threadedir-verifier-adr-0111-bt-3129-bt-3165-bt-3164-bt-3166-bt-3170-bt-3447) for the `VerifyError` variants and `just verify-threaded-ir` for the CI gate that runs `verify()` over the full stdlib/bootstrap-test corpus.

#### The typed value carrier (BT-5913)

A construct that threads state answers a `{Value, State}` (or `{Value, State, Self}`) tuple. The builders that make one (`generate_*_with_mutations`, the conditional `*_tuple` builders, `exception_producer_tuple_doc`, `generate_lookup_tuple`) return a `ThreadedCarrier` (`core_erlang/carrier.rs`), never a bare `Document`. A carrier bound to a variable is read through `CarrierRef` (`value()`, `state()`, `self_slot()`, `family_slot(n)`): do not spell `form::element(2, leaf::var(..))` for a carrier in new code. The raw reads that remain are non-carrier tuples (`{reply, Result, State}` dispatch results, `ClassSelf`, the IR's `render_carrier_read`) or computed-index reads.

Lowering an expression answers a `Lowered` (`Value` or `Carrier`). The handler table (`HANDLERS`) and the list/dict/loop/conditional/`on:do:`/`ensure:` entry points return it; `generate_expression` is `lower_expression(..)?.into_value(..)`, so a construct that answers a carrier where a value is read is a codegen error (`Internal`), not a tuple in a value position. A position that unpacks a carrier asks `generate_carrier_expression` (a plain value there is the error). `Lowered::into_doc` is the explicit either-shape escape for a caller that already decided the shape with its own predicate (`rg 'Lowered::into_doc|lower_expression\(.*into_doc' crates/beamtalk-codegen` lists the callers). BT-5922 (slices BT-5958 to BT-5961) typed what could be typed without changing generated code: `generate_match` answers a `Lowered` (a carrier exactly when its arms are threaded), and the sites that only ever receive a carrier ask `generate_carrier_expression` (the assignment-RHS unwrap in `inline_control_flow.rs`, the counted-loop open chain in `value_type_codegen/open_chains.rs`), as the plain `^` arm asks `generate_expression`. The sites that remain are of three kinds, and a measurement of the shape each receives over the suites (log the shape in `into_doc`, run `beamtalk-codegen` and `beamtalk-repl`) is how to tell them apart before touching one: (1) **actor-`State`-only carriers** (the `[...] value` Tier 2 statement, `gen_server/methods.rs`, `threaded_expr.rs` `ThreadingBoundary::Actor`), which ADR 0156 Phase 2 deletes (BT-5949 only made cell mode the default; the bracket machinery goes with BT-5982), so they are not typed; (2) **sites that receive both shapes for one predicate** (the statement walkers in `conditional_arms.rs`, `exception_bodies.rs`, `control_flow/body.rs`, `local_assign.rs`, tracked in BT-5974, and the fold receivers and nested REPL `match:` arm body of BT-5972), where typing either shape changes generated code; (3) **generic walkers** (`sequencing.rs`, `threaded_prelude.rs`, `threaded_producers.rs`, `util.rs` REPL tracking, the Assignment pass-through and the generic `Expression::Match` arm of `generate_expression_inner`), which lower "whatever expression is here" and need their result to carry a `Lowered` through a `ThreadedValue` to the consumer. A measurement is not a proof: a stateful `match:` reached a site that looked carrier-only because no test had the shape, so pin the shape with a test before converting a site. BT-5961 (slice 4) measured the three files it names (`Lowered::into_doc` logged per caller over the `beamtalk-codegen` lib suite). The `value_type_codegen/open_chains.rs` sites already ask `generate_carrier_expression` and splice `ThreadedCarrier::into_doc`, the one place a carrier is bound. Three value-type sites in `value_type_codegen/body.rs` (`emit_vt_last_expr` fallthrough, the non-last local-assignment RHS, the non-last `Pure` statement) receive **both** shapes for one predicate, so typing either changes generated code; they are kind (2) and stay on `Lowered::into_doc`. In `gen_server/methods.rs` the `ControlFlowWithMutations` reply sites, the destructure RHS and the `[...] value` / non-producer statement sites hold the actor `{Value, State}` carrier and are kind (1), tied to BT-5982. `Lowered::into_doc` therefore stays; its callers are the sites listed in this section. Never type a mixed-shape site by reading its shape from a measurement: split its predicate first. The `VerifyError`s that guard these sites (`ConstructCarrierInPlace`, `UnthreadedEvaluatedBlock`, `ConstructLocalsNotRebound`) stay: they remain reachable through the sites above, and `UnthreadedEvaluatedBlock` guards an actor-`State`-only shape. BT-5974 (measured again after BT-5949, with the shape and the test name logged per caller) split the kind-(2) statement walkers by what each does with the answer: the four that unpack a carrier (`conditional_arms.rs` last and non-last statement, the fold body in `control_flow/body.rs`, the handler body in `exception_bodies.rs`) now ask `Lowered::into_carrier`, because no accepted program reaches them with a plain value (the only plain values came from fault-injection corpora and from REPL cells the analyzer rejects); the sites that bind or discard the answer use `Lowered::into_unwrapped_value` (a local bound to a conditional whose arm threads only its own scratch used to bind the `{Value, StateAcc}` tuple itself: a loop-body `r := c ifTrue: [m := 1. m] ifFalse: [0]` answered `{1, #{}}`) and `Lowered::into_discarded`. `Lowered::into_doc` keeps `emit_vt_last_expr` in `value_type_codegen/body.rs`. `ConstructCarrierInPlace` and `ConstructLocalsNotRebound` stay: the operand-position and evaluated-block corpora (`arm_operand_carrier_corpus`, `evaluated_block_grid_corpus`) still reach them without going through these sites.

#### Outer locals are a threading family (ADR 0131)

An outer-local write inside a construct's block is carried out by the construct as a **`ThreadedValue` prelude** in one lowering pass, the same mechanism as ADR 0118's `State`/`SelfVt` preludes, not by a per-position write-back. A construct that threads locals is a *producer*: `ThreadedExpr::local_threading_producer` (`threaded_expr.rs`) lowers it to a prelude plus a value, and the frame the construct runs in (a statement, an assignment RHS, a `^` value, a sequenced operand, a loop/fold body, a conditional arm) splices that prelude in. Which sites are producers is decided structurally in core (`block_facts.rs`), not by a per-construct list: every statement is accepted, and at every other position only a producer site threads the write.

- **One recognizer.** `threaded_locals_of` (`threading_analysis.rs`) answers the set of outer locals a construct threads, transitively closed over nested constructs and REPL-aware (in the REPL the set is the bindings the construct writes). Loops, folds, conditionals and `on:do:` call its kernel `threaded_locals_of_blocks` with the blocks they lower, so packing and unpacking agree by construction. `reachable_threaded_locals` adds the constructs nested in a send's operands (the ADR 0131 §1a sibling-read rule). Never add a second walk.
- **One set of rules in core.** The rules that decide *which sites are producers* live in `beamtalk-core`'s `semantic_analysis/block_facts.rs` (`local_threading_construct`, `threaded_block_writes`, `conditional_arms_lower_as_producer`, `exception_arms_lower_as_producer`, `literal_block_value_arm` (an evaluated literal block `[...] value` is a conditional whose one arm always runs; `conditional_arm_blocks` returns it, so every conditional rule covers it), `is_loop_body_producer_site`, `root_producer_writes`, the `*_operand_sites` functions). Both the position check (`validators/local_threading.rs`, which produces the compile errors) and codegen read them, and agreement tests in `beamtalk-codegen` assert every site core accepts lowers to a producer and every site it rejects does not. A change to a producer shape changes `block_facts.rs` and codegen together.
- **A Block-intrinsic send records what is known of its receiver (BT-6640, BT-6664).** `on:do:`, `ensure:`, `whileTrue:` and `whileFalse:` may also be a user class's own methods. After type checking, `ordinary_block_sends.rs` records one `BlockReceiver` fact on the send: a known `Block` keeps the plain intrinsic; a receiver that can never be one is an ordinary send (`MessageSelector::is_ordinary_send`, which every classifier reads); any other receiver (untyped, `Object`) is classified as the intrinsic and lowered behind `is_function(Receiver, 0)` (`needs_block_guard`), with the operands bound once ahead of the guard and the ordinary message in the other arm. A loop that threads a write has no such arm: a receiver that is not a block raises through `writing_loop_guard_doc`, as a writing counted loop does.
- **IR nodes** (`threaded_ir/ir.rs`): `ConstructTuple { carrier, threads, families, scratch_base }` binds the construct's `{Value, StateAcc}` tuple and names the locals it carries (`scratch_base` is the `State` version a producer's scratch seed read, BT-4206); `LocalRebind { local, carrier, slot, frame, lowering }` takes a local's new value from the carrier; `DiscardLocals` is the one legitimate drop, a method-body frame's last expression; `BranchArm { threads, body }` is a conditional or handler arm as a frame (used by `conditionals.rs`); `MethodBody { threads, body }` is the root frame node; its builder `build_method_body` is test-only, and the non-REPL root of every method stays the implicit frame (`RebindFrame::implicit_root`).
- **The per-local lowering rule.** A `LocalRebind`'s shape is decided by the enclosing frame's mode and the local's membership in that frame's `threads`, never by the producer: `RebindShape::for_frame` is the one place the ADR 0131 §2 table is written. A member of a `StateAcc` frame or a branch arm is a `MapPut` into the frame's map (`__local__t` key); a member of a `DirectParams`/`TupleAcc` loop is a `LoopParam` (a gensym entry in the loop's identity chain); a non-member is always a plain `Let`, because forcing it into a map would persist a stray `__local__` key into an actor's `gen_server` state (BT-2717). A `MapPut` whose read already goes through the frame's own current map (the actor ordering rule's `state_first`) would write the map's own entry back, so it lowers to `MapHeld` (bind the value, no `Put`, no version step); `RebindLowering::held_in_frame_map` is the one place that rule is written (BT-3835).
- **Families come from context.** `eligible_families` (ADR 0122) gives `[Bindings]` (the `StateAcc` scratch map of locals; the family was `State` before ADR 0156 Phase 4 renamed it, and the Core Erlang name is still `State`) in an actor instance method, `[SelfVt]` in a value-type method that writes a field, and no family in a class method or a value-type method that writes no field; the scratch slot is then the local `StateAcc` map. `ScopeKind::ValueType` extends BT-3725's `ActorStateInClassMethod` to value-type methods.
- **The class-method threaded entry (ADR 0132 Phase 1c, BT-3871): removed.** ADR 0133 Phase 2 (BT-3904) deleted the `'__t2_class_<sel>'` entries, their exports, `-spec`s and `'tier2_methods'`/`'tier2_class_methods'` metadata keys, the plain-entry sentinel, the Tier 2 fun mark (`letrec 'BtTier2Block'`) and the generated `beamtalk_threading_abi.hrl`: nothing in Beamtalk called the entries. A class method compiles to its one `'class_<sel>'` function again. ADR 0132's fourth storage family `Acc`, `ScopeKind::Threaded` and the threaded-body producer went with them (BT-3905), so `ThreadedIr` has three families again (`Bindings`, `SelfVt`, `Local`; `Bindings` was `State` until ADR 0156 Phase 4). BT-3907 removed the runtime floor that served the entries (`beamtalk_dispatch:send_threaded/4`, `call_threaded/3`, `is_tier2_block/1`, the `beamtalk_class_dispatch` threaded lookups and the `beamtalk_class_metadata` tier2 cache). A module compiled before that still loads: the runtime ignores its two tier2 metadata keys.
- **The escaping-block rule (ADR 0133, BT-3902).** A block may assign a captured local only where the compiler lowers it in place: as the block literal written directly as the argument (or, for `value` and the loops, the receiver) of a control construct or a compiler-known collection message, the one list in `beamtalk-core`'s `state_threading_selectors.rs`. A block that escapes (stored in a local, returned, stored in a field, placed in a collection literal, answered by a collection operation's block, or passed to any other method, an actor's own `sealed` methods and the REPL root included) may read captured variables but not assign them: `validators/local_threading.rs` reports the assignment (`Tier2BlockNoReturnChannel`, "`t` is assigned in a block stored in `f`" / "returned from `m`" / "passed to `sel:`, which is not a construct the compiler threads it through" / "passed to a class method (`sel:`); it would run in another process"), once per assignment and for the outermost escaping block, with a note listing the threading constructs generated from `assignment_threading_constructs()`. A writing block literal passed as an Erlang FFI argument is an escaping block too (BT-3917, `Escape::Ffi`: Erlang calls it as a plain fun and drops the write). A `sort:` comparator that assigns a captured local is a compile error in every scope (BT-6034, `Escape::SortComparator`): `lists:sort/2` controls the call order and needs a plain boolean back, so the write cannot be threaded and would be order-dependent; the old process-dictionary lowering (`generate_list_sort_with_mutations`) is deleted, `sort:` is not in `assignment_threading_constructs()`, and codegen refuses (`UnsupportedFeature`) a comparator that writes a variable bound in its own scope. A write to a REPL session binding is left to semantic analysis (which knows the session's variables); were it to reach codegen, the comparator is a plain closure that raises `stateful_block_dispatch` when called, never a silent drop. The rejected shapes are the `stdlib/test/fixtures/bt6034sort_comparator_*.bt.rejected` fixtures. Codegen never sees an escaping writing block from source, so do not add a lowering, a threaded entry or a runtime protocol for one: ADR 0132's callee-side threaded entries are superseded and their removal is ADR 0133 Phase 2. ADR 0128's opaque-callable fold and ADR 0132 Phase 0b's stored-block `value` inline producer (I5) are already gone (BT-3908): a non-literal callable passed to a collection message compiles to the plain list op in every context, actor instance methods included. The rejected shapes are pinned by the `stdlib/test/fixtures/*.bt.rejected` fixtures (`adr0133_rejected_fixtures_report_the_escaping_assignment`).
- **A loop that carries nothing is a plain loop (BT-3834).** Every loop and fold gate, and `control_flow_has_mutations` for a loop or fold's block arguments, reads `loop_body_has_carried_mutations` (`threading_analysis.rs`): the body's mutation analysis counts only when the threaded set is non-empty or the scope has a carrier (actor `State`, REPL bindings, a `SelfVt` family the body threads). Never gate a loop on `block_arg_needs_threading` alone; a locals-less `StateAcc` loop in a class method seeds from an unbound `State`. A `whileTrue:`/`whileFalse:` condition's state effect obeys the same rule (BT-3999): `condition_has_state_effects` reads `while_condition_has_carried_effects`, which counts a condition self-send or field write only when the loop threads a local or the condition or body has a carrier, so `[self done] whileTrue: [nil]` in a value-type or `TestCase` method is a plain loop. A loop carries the union of what its condition and its body produce (BT-4002). `letrec_loop_threads_value_self(condition, body)` runs the body detector on the condition too. A field-writing condition's closure answers `{Bool, StateAcc, SelfN}`, and the `ConditionalLoop` binds `SelfN` with a real `Bind` in its condition slot. A threaded local the condition writes is re-read by the body from the condition's `StateAcc`. `VerifyError::ConditionFamilyNotCarried` checks the hand-back. A binding written in a REPL condition is not carried yet (BT-4015).
- **A conditional's state-advancing receiver is sequenced ahead (BT-4000, ADR 0118 amendment).** In an actor instance method, `(self done) ifTrue: [...]` and the other receiver shapes (keyword or binary self-send, a self-send as the operand of `and:`/`or:`) have their receiver's `Bind`s spliced into the frame the statement runs in, by `threaded_expression`'s receiver-prelude splice (`conditional_receiver_operand`). `conditional_receiver_is_sequenced` is the one predicate. The frame can be the root, an arm, a `Letrec` or fold body, or an `on:do:`/`ensure:` arm. Never render a receiver prelude into the conditional's tuple document. An arm statement that is such a conditional goes through `threaded_expression` (`arm_statement_is_producer`), never through the raw-tuple unpack. A fold body statement for which `thread_ahead_unwraps` holds goes through `thread_ahead` and has its value read back (`fold_statement_threads_ahead`, BT-4017), in every fold kind: with a non-literal block argument the conditional is a plain send, and the raw `element(2, ...)` unpack raised `badarg`. The verifier cannot see a run-time value's shape, so `loop_body_conditional_receiver_corpus.rs` checks the generated code for the raw unpack instead.
- **Catch boundaries.** `Result tryDo:` with a literal `Result` receiver and a writing block lowers to `beamtalk_result:tryDo/2`, which shares `protect/1` with the arity-1 clause; a raise inside the block returns the `StateAcc` the caller passed in, so the block's local writes are discarded (the protected-region rule in `beamtalk-language-features.md`).
- **Every arm is a frame (ADR 0133 Phase 3, BT-3911).** The arm of a conditional, an `on:do:`/`ensure:` block, and a `detect:ifNone:` handler is a registered `BranchArm` frame whether or not its construct is a producer: `generate_conditional_arm` (producer arms, with producer sites) and `generate_plain_arm` / `generate_exception_body_with_threading` (every other arm, no sites), so the frame an arm runs in always has a `RebindFrame` and a scratch map of its own. It carries the outer locals its construct threads; a local bound in the arm is a plain `let` and is never written into the scratch map (`local_has_scratch_slot`, checked by `ArmLocalPutNotCarried`). A `whileTrue:`/`whileFalse:` condition closure of a direct-params loop is a frame too (`ThreadingPlan::condition_rebind_frame`: the loop's mode, carrying nothing), so a conditional nested in it uses the closure's private scratch map (BT-3891). Never read `current_state_var()` or pick a scratch start in a frame that is not registered: take it from `conditional_scratch(frame)`. A construct whose lowering ends in a `case` must give it an explicit fallback (`case_clause_fallback`): every emitted `case` must be total, because OTP treats a non-total Core Erlang `case` as invalid code (erlang/otp#9030, closed as not a bug). Without one the back end fails, e.g. `ambiguous_catch_try_state` inside a `try` body. This is a validity requirement, not an OTP workaround.
- **Per-body generator state is owned by the frame stack (BT-3911).** The generator fields that only mean something while one body is lowered (the `State`/`Self` version counters, `in_loop_body`, the active branch frame, the loop mode, `precompiled_subexprs`, the producer sites, the frame registry, the fold the body unpacks and the block depth) are one `BodyState` (`generator/body_state.rs`). `MethodFrame::enter` and `enter_body_scope` park the enclosing body's state and start the nested body from the default; the enclosing state is back on every exit path. A body lowered inside another one (a `ClassBuilder` `classMethods:` fun whose cascade sits in a loop body, the REPL's per-expression body) therefore inherits nothing, so a new per-body field belongs in `BodyState`, not as a free generator field.
- **Verifier.** `ThreadedLocalDropped`, `LocalRebindModeMismatch`, `LocalRebindFrameMismatch`, `LocalReadAfterSiblingRebind`, `RebindNotVisible`, `ConstructFamilyDropped`, `ArmLocalPutNotCarried`, `HeldRebindNotIdentity` and `StaleConstructSeed` are the outer-local checks; see [debugging.md](../development/debugging.md#threadedir-verifier-adr-0111-bt-3129-bt-3165-bt-3164-bt-3166-bt-3170-bt-3447) for what trips each.
- **Known limitations (do not extend a legacy path to cover them).** The Phase 0 position diagnostic is retired (BT-3913): every statement is accepted, and the 733-shape oracle reports zero silent drops and zero `erlc` failures. A construct at an operand position no producer lowers keeps the position-check error (`UnthreadedLocalWrite`), as does a `detect:ifNone:` with a stored search block and a lookup that is not a producer; a guard or body write of a `match:` that is not a producer keeps the arm error. A block that escapes keeps the §6 error.

#### A state-threading fix is general or it is not a fix

The BT-3666 → BT-3696 chain (late-bound class-side self-sends, 2026-09-30 to
2026-10-02) is the cautionary case: every fix passed its repro and `verify()`,
landed, and the next control-flow shape broke, because each fix added a
site-specific reconciliation step (a pre-call sync, a post-scope refresh, a
scope token, a three-way merge) instead of changing what the scope's lowering
guarantees. ADR 0130 deleted that machinery by moving class variables to a single
home, and ADR 0153 removed class variables altogether; the rule still governs the families that remain. When a change touches any state-threading lowering —
`threaded_ir/`, `generator/version.rs`, `control_flow/*`, `gen_server/methods.rs`,
`exception_handling.rs`, or the catch-boundary paths (`dispatch_codegen.rs`) — the
PR must show all of the following, and a reviewer should reject it if any is
missing:

1. **The invariant, stated for every scope kind.** Write, in the PR and in the
   governing ADR's amendment, what the change guarantees about the versioned
   variable (`State` or `Self`) after each of: a top-level
   statement, a conditional arm, a `Letrec` loop body
   (`whileTrue:`/`timesRepeat:`/`to:do:`), a `Foldl` loop body
   (`do:`/`collect:`/`inject:into:`/…), an `on:do:`/`ensure:` arm, a bare
   block, a stored closure invoked later, and an NLR boundary. If the
   invariant cannot be stated for one of them, the fix is shape-specific and
   is not mergeable as a fix; file the general design instead.
2. **Fixed at the node, not the shape.** The change lives in the lowering of
   the `ThreadedIr` node that owns the scope (`ConditionalLoop`, the merged
   fold `Threaded` node, the arm, `NlrCatch`), so every construct of that
   kind gets it. A new per-call-site sync, refresh, commit, or merge, or a
   new runtime reconciliation mechanism (a process-dictionary key, a token,
   a shadow), needs an ADR amendment that names the single source of truth
   it serves, and is not acceptable as a bug fix on its own.
3. **The verifier catches the original bug.** `verify()` passing is
   necessary, not sufficient. If the bug being fixed reached `main` without a
   `VerifyError`, add the variant or strengthen the check so it fails on the
   repro *before* the fix, and keep that as the regression test. A bug the
   verifier cannot express (right Core Erlang, wrong value) needs an
   execution-level property instead (point 4).
4. **Proved over a generated corpus, not the repro.** Extend `arb_program`
   (`crates/beamtalk-core/src/test_helpers.rs`, the proptest program
   generator) so it produces the shape family in question — today it
   generates only an instance method of sends, `ifTrue:ifFalse:`,
   self-invoking blocks and `whileTrue:`/`whileFalse:` loops with self-send
   conditions (BT-3999; `draw_programs` draws a fixed corpus, and
   `draw_programs_with_field_writing_conditions` the same corpus with a field
   write first in every loop condition, BT-4002), no class
   state, counted loops, folds, `on:do:` or late-bound sends — and run the generated programs through debug codegen (verifier
   on), `erlc`, and execution against an oracle (equivalent
   spellings of one program must agree). Extend the existing generators
   (`arb_program` in `test_helpers.rs`, the corpus families) with the new shape
   rather than writing a second generator. Cite the run in the PR.
   A differential run against `main` only shows the PR changed nothing; it
   cannot find a pre-existing bug, so it does not satisfy this point.
5. **Known-wrong pins are debts, not documentation.** A test that pins a
   known-wrong answer is marked `PIN-BUG BT-NNNN` and cites an open issue;
   a fix in the area flips every pin for that issue rather than adding a
   sibling. Never add a "known limit" to an ADR without both a compile-time
   diagnostic for the shape and a `PIN-BUG` test.
6. **Measured on the self-send path.** Anything on the class-side or actor
   self-send path reports `runtime/perf/self_send_bench` before and after,
   interleaved rounds, with the method from `docs/development/benchmarks.md`.
   An issue whose acceptance criterion is a target number is not closed by
   a merged PR that does not meet it; record the gap in a follow-up issue.

### Clippy Discipline

Never suppress clippy warnings without a comment explaining why. Split long functions, remove dead code, fix return types. Goal: under 30 suppressions codebase-wide.

---

## File Conventions

| Extension | Description |
|-----------|-------------|
| `.bt` | Beamtalk source files |
| `.core` | Generated Core Erlang |
| `.beam` | Compiled BEAM bytecode |
| `.erl` | Erlang source (helpers, tests) |
| `.hrl` | Erlang header files |

---

## Resources

### Beamtalk Design
- [Design Principles](../beamtalk-principles.md) - Core philosophy guiding all decisions
- [Language Features](../beamtalk-language-features.md) - Language reference
- [Syntax Rationale](../beamtalk-syntax-rationale.md) - Why we keep/change Smalltalk conventions
- [Architecture](../beamtalk-architecture.md) - Compiler, runtime, and live development flow
- [Agent-Native Development](../beamtalk-agent-native-development.md) - AI agents as developers and live actor systems

### Rust Guidelines
- [Microsoft Rust Guidelines](https://microsoft.github.io/rust-guidelines/) - Pragmatic patterns for safety and maintainability
- [Rust API Guidelines](https://rust-lang.github.io/api-guidelines/checklist.html) - Naming, traits, documentation standards
- [Rust Style Guide](https://doc.rust-lang.org/nightly/style-guide/) - Formatting conventions
- [Rust Design Patterns](https://rust-unofficial.github.io/patterns/) - Common patterns and idioms

### BEAM/Erlang
- [Core Erlang specification](https://www.it.uu.se/research/group/hipe/cerl/)
- [BEAM VM internals](https://blog.stenmans.org/theBeamBook/)

### Reference Implementations
- [Gleam compiler](https://github.com/gleam-lang/gleam) - Rust-to-BEAM reference
- [Newspeak language](https://newspeaklanguage.org/) - Module system inspiration
- [TypeScript compiler](https://github.com/microsoft/TypeScript/wiki/Architectural-Overview) - Tooling-first architecture
